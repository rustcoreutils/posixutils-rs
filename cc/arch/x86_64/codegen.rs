//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// x86-64 Code Generator
// Converts IR to x86-64 assembly (AT&T syntax)
//
// Uses chordal graph-coloring register allocation and System V AMD64 ABI; an
// `ms_abi` function, and a call to one, use the Microsoft x64 convention (win64.rs).
//

use crate::arch::codegen::SelectOperands;
use crate::arch::codegen::{AsmModifierError, AsmOperandSlot, AsmOperandValue};
use crate::arch::codegen::{BswapSize, CodeGenBase, CodeGenerator, UnaryOp};
use crate::arch::lir::{CondCode, Directive, FpFormat, Label, OperandSize};
use crate::arch::x86_64::lir::{GpOperand, MemAddr, X86Inst, XmmOperand};
use crate::arch::x86_64::regalloc::{FrameBase, Loc, Reg, X87ControlWords, X87Scratch, XmmReg};
use crate::arch::x86_64::x87::{is_x87_float_to_int, is_x87_fp_cvt, is_x87_int_to_float};
use crate::ir::{Instruction, Module, NanCompare, Opcode, PseudoId, PseudoKind};
use crate::target::{Os, Target};
use crate::types::TypeTable;
use crate::units::Bits;
use std::collections::{HashMap, HashSet};

// x86-64 Code Generator

/// x86-64 code generator
pub struct X86_64CodeGen {
    /// Common code generation infrastructure
    pub(super) base: CodeGenBase<X86Inst>,
    /// Current function's register allocation. Every PseudoId → Loc
    /// lookup goes through `LocationMap`, so codegen never derives an
    /// alternative location from `PseudoKind`. The intrinsic-result and
    /// inline-asm sites that write into the map are the only post-
    /// allocate writers and remain visible as `.set` calls.
    pub(super) locations: crate::arch::regalloc::LocationMap<Loc>,
    /// Current function's pseudos (for looking up values)
    pub(super) pseudos: crate::arch::codegen::PseudoTable,
    /// Callee-saved registers used in current function (for epilogue)
    pub(super) callee_saved_regs: Vec<Reg>,
    /// Unified layout of the current function's stack frame.
    pub(super) frame_layout: super::frame::FrameLayout,
    /// The stack-protector canary's slot, when this function has one.
    pub(super) stack_guard: Option<i64>,
    /// GP argument registers the named parameters consumed, for `va_start`'s
    /// `gp_offset` (variadic functions only).
    pub(super) named_gp_regs: usize,
    /// The same for SSE registers, for `fp_offset`.
    pub(super) named_fp_regs: usize,
    /// The `%rbp` displacement where the variadic arguments begin, which is
    /// `va_start`'s `overflow_arg_area`.
    ///
    /// A displacement and not a slot count: a named `long double` or a named
    /// MEMORY-class aggregate occupies bytes in the incoming area without
    /// consuming a register, and `IncomingOff::take` may insert alignment
    /// padding, so no multiple of eight derived from register overflow can
    /// express where the area actually ends.
    pub(super) named_incoming_end: i64,
    /// Counter for generating unique internal labels
    pub(super) unique_label_counter: u32,
    /// External symbols (need GOT access on macOS)
    pub(super) extern_symbols: HashSet<String>,
    /// The registers the unit's file-scope register variables are, which no
    /// function may allocate; see `Module::global_registers`.
    pub(super) global_registers: Vec<crate::arch::x86_64::regalloc::Reg>,
    /// Thread-local storage symbols (need TLS access via FS segment)
    pub(super) tls_symbols: HashSet<String>,
    /// Position-independent code mode (for shared libraries and PIE)
    pub(super) pic_mode: bool,
    /// `-pg`, and the shape of its call.
    pub(super) profiling: Option<crate::target::Profiling>,
    /// Long double constants to emit (label_bits -> value_bits).
    /// BTreeMap so the .rodata emission order in `emit_ld_constants`
    /// is deterministic (HashMap iteration would vary the layout
    /// across runs, breaking reproducible builds).
    pub(super) ld_constants: std::collections::BTreeMap<u128, [u8; 16]>,
    /// Double constants to emit (label_bits -> f64 value).
    /// BTreeMap for reproducible order, as `ld_constants`.
    pub(super) double_constants: std::collections::BTreeMap<u64, f64>,
    /// binary128 constants to emit (pool key -> the 16-byte image).
    /// BTreeMap for reproducible order, as `ld_constants`.
    pub(super) quad_constants: std::collections::BTreeMap<u128, [u8; 16]>,
    /// Sym pseudo ID → what its stack slot holds, for [`SymSlot`].
    pub(super) sym_slots: HashMap<PseudoId, crate::arch::codegen::SymSlot>,
    /// How this function's locals are addressed.
    pub(super) frame_base: FrameBase,
    /// Maximum local alignment (for andq in prologue)
    pub(super) max_local_align: i32,
    /// Pseudos that are 128-bit integers (need full 16-byte copies)
    pub(super) int128_pseudos: HashSet<PseudoId>,
    /// Where the allocator put the x87 scratch, when this function stages a
    /// value through it.
    pub(super) x87_scratch: Option<X87Scratch>,
    /// Where the allocator put the x87 control words, when this function
    /// converts a long double to an integer.
    pub(super) x87_control_words: Option<X87ControlWords>,
    /// The current function's calling convention.
    pub(super) func_conv: crate::abi::CallingConv,
    /// The XMM registers an `ms_abi` function saves in its prologue, in
    /// save-slot order. Empty for any other function.
    pub(super) win64_xmm_saves: Vec<XmmReg>,
    /// The `Arg` pseudos whose parameter is a pointer. An incoming slot of
    /// one holds the pointer, where the slot of a by-value aggregate *is*
    /// the object -- [`Self::address_of_pseudo`] loads the one and takes the
    /// address of the other.
    pub(super) incoming_pointers: HashSet<PseudoId>,
    /// Under `-fstack-clash-protection`, the most the current function's
    /// stack pointer stands below its last probe once the prologue is done:
    /// the part of the frame the prologue leaves unprobed. See
    /// `X86_64CodeGen::emit_frame_allocation`.
    pub(super) unprobed_frame: i64,
    /// The register the current function reaches displacements past 32
    /// bits through, when its frame may have any; see `super::legalize`.
    pub(super) far_scratch: Option<Reg>,
    /// Free GP registers available as temps at each `Opcode::Asm` flat
    /// instruction position, computed by `RegAlloc::compute_asm_free_regs`.
    pub(super) asm_free_regs: HashMap<usize, Vec<Reg>>,
    /// Flat linear index of the instruction currently being emitted in the
    /// current function (matches `func.blocks.iter().flat_map(|b| &b.insns)`).
    pub(super) insn_pos: usize,
    /// Active retpoline mode for indirect branches in the current function
    /// (resolved from function attribute or command-line `-mindirect-branch=`).
    pub(super) current_indirect_branch: crate::machine::Thunk,
    /// Active retpoline mode for returns in the current function
    /// (resolved from function attribute or command-line `-mfunction-return=`).
    pub(super) current_function_return: crate::machine::Thunk,
}

impl X86_64CodeGen {
    pub fn new(target: Target, opts: crate::arch::codegen::CodegenOptions) -> Self {
        let current_indirect_branch = target.x86.indirect_branch;
        let current_function_return = target.x86.function_return;
        let mut base = CodeGenBase::new(target);
        base.apply_options(&opts);
        Self {
            base,
            locations: crate::arch::regalloc::LocationMap::new(),
            pseudos: Default::default(),
            callee_saved_regs: Vec::new(),
            frame_layout: super::frame::FrameLayout::default(),
            stack_guard: None,
            named_gp_regs: 0,
            named_fp_regs: 0,
            named_incoming_end: 16,
            unique_label_counter: 0,
            extern_symbols: HashSet::new(),
            global_registers: Vec::new(),
            tls_symbols: HashSet::new(),
            pic_mode: opts.pic,
            profiling: opts.profiling,
            ld_constants: std::collections::BTreeMap::new(),
            double_constants: std::collections::BTreeMap::new(),
            quad_constants: std::collections::BTreeMap::new(),
            sym_slots: HashMap::new(),
            frame_base: FrameBase::Rbp,
            max_local_align: 16,
            int128_pseudos: HashSet::new(),
            x87_scratch: None,
            x87_control_words: None,
            func_conv: crate::abi::CallingConv::C,
            win64_xmm_saves: Vec::new(),
            incoming_pointers: HashSet::new(),
            unprobed_frame: 0,
            far_scratch: None,
            asm_free_regs: HashMap::new(),
            insn_pos: 0,
            current_indirect_branch,
            current_function_return,
        }
    }

    /// `-pg`'s call, when `func` makes one: `before_prologue` asks for
    /// `-mfentry`'s, the other for `mcount`'s, which follows it.
    pub(super) fn emit_profile_call(&mut self, func: &crate::ir::Function, before_prologue: bool) {
        let Some(profiling) = self.profiling else {
            return;
        };
        if func.no_instrument || profiling.fentry != before_prologue {
            return;
        }
        self.push_lir(X86Inst::ProfileCall {
            routine: profiling.routine(&self.base.target),
            via_got: self.pic_mode,
            nop: profiling.nop,
            record: profiling.record,
        });
    }

    /// Push a LIR instruction to the buffer (deferred emission), through
    /// [`super::legalize::legalize`]: one whose displacement or immediate is
    /// past 32 bits goes through the function's far scratch.
    pub(super) fn push_lir(&mut self, inst: X86Inst) {
        super::legalize::legalize(inst, self.far_scratch, &mut self.base.lir_buffer);
    }

    /// Save `reg` on the stack in the body, for a [`Self::pop_saved`] to
    /// restore: the push moves `%rsp`, which `-fstack-usage` counts.
    pub(super) fn push_saved(&mut self, reg: Reg) {
        self.push_lir(X86Inst::Push {
            src: GpOperand::Reg(reg),
        });
        self.base.sp_lowered(8);
    }

    /// Restore `reg` from a [`Self::push_saved`].
    pub(super) fn pop_saved(&mut self, reg: Reg) {
        self.push_lir(X86Inst::Pop { dst: reg });
        self.base.sp_raised(8);
    }

    /// Compute the memory address for a stack offset via [`FrameLayout`].
    pub(super) fn stack_mem(&self, offset: i64) -> MemAddr {
        self.frame_layout.slot_addr(offset)
    }

    /// The address of byte `byte` of the object in stack slot `slot`.
    ///
    /// A slot index is not an `%rbp` displacement: [`Self::stack_mem`] turns it
    /// into `-(slot + callee_saved_offset)`, which is where the object starts,
    /// and the bytes above that run *downwards* in slot-index terms. Writing
    /// `%rbp + slot + byte` by hand -- as several emitters did -- addresses the
    /// caller's incoming-argument area instead, which is a different frame
    /// entirely.
    pub(super) fn stack_field(&self, slot: i64, byte: i64) -> MemAddr {
        self.stack_mem(slot - byte)
    }

    /// Convert a Loc to a GpOperand for LIR
    /// `v` as an immediate operand of an instruction `size` bits wide, or
    /// `None` when the encoding has no room for it.
    ///
    /// x86-64 takes at most a sign-extended 32-bit immediate everywhere but
    /// `movabs` to a register: a 64-bit instruction cannot add, compare or
    /// store anything wider. A 32-bit instruction takes any 32-bit pattern.
    /// The one statement of that rule; three emitters checked it themselves
    /// and the x87 conversion did not, storing `$9223372036854775807` to
    /// memory, which the assembler rejects.
    pub(super) fn imm_operand(v: i128, size: Bits) -> Option<GpOperand> {
        let fits = if size <= Bits::new(32) {
            i32::try_from(v).is_ok() || u32::try_from(v).is_ok()
        } else {
            i32::try_from(v).is_ok()
        };
        fits.then_some(GpOperand::Imm(v as i64))
    }

    /// The operand for `src`, at location `loc`, of an instruction `size`
    /// bits wide: what `loc_to_gp_operand` gives, except that an immediate the
    /// encoding cannot take is materialized into `scratch` first.
    pub(super) fn gp_operand_via(
        &mut self,
        src: PseudoId,
        loc: &Loc,
        size: Bits,
        scratch: Reg,
    ) -> GpOperand {
        match loc {
            Loc::Imm(v) if Self::imm_operand(*v, size).is_none() => {
                self.emit_move(src, scratch, size);
                GpOperand::Reg(scratch)
            }
            _ => self.loc_to_gp_operand(loc),
        }
    }

    pub(super) fn loc_to_gp_operand(&self, loc: &Loc) -> GpOperand {
        match loc {
            Loc::Reg(r) => GpOperand::Reg(*r),
            Loc::Stack(offset) => GpOperand::Mem(self.stack_mem(*offset)),
            Loc::IncomingArg(offset) => {
                // Incoming stack argument: at [rbp + offset] (positive offset)
                // No callee_saved_offset adjustment needed - these are above the return address
                GpOperand::Mem(MemAddr::BaseOffset {
                    base: Reg::Rbp,
                    offset: *offset,
                })
            }
            Loc::Imm(v) => GpOperand::Imm(*v as i64),
            Loc::FImm(_, _) | Loc::Xmm(_) => panic!(
                "internal compiler error: non-GP location {loc:?} in loc_to_gp_operand in `{}`",
                self.base.current_fn
            ),
            Loc::Global(name) => {
                // Note: For GOT access (PIC mode/external symbols), special handling
                // is needed - see emit_global_load* and emit_global_store* functions
                // which generate the two-instruction GOT sequence
                self.reject_tls_operand(name);
                GpOperand::Mem(MemAddr::RipRelative(self.base.named_sym(name.clone())))
            }
        }
    }

    /// Report `name` as an internal error if it is a thread-local. For the
    /// paths that print a global operand without asking the TLS model.
    ///
    /// A thread-local reaches the backend as a symbol only under the static
    /// ELF models, and then only through the paths that choose Local or
    /// Initial Exec for it -- `global_mem`, the load and store paths, an
    /// inline-asm memory operand. A register operand arrives already loaded.
    /// So nothing brings one to a model-blind path, and any operand such a
    /// path could print -- `%fs:sym@TPOFF`, `sym(%rip)` -- would be wrong for
    /// an `extern` or shared-mode thread-local.
    pub(super) fn reject_tls_operand(&self, name: &str) {
        if self.is_tls_symbol(name) {
            crate::arch::codegen::report_tls_operand(self.base.func_pos, name);
        }
    }

    /// Whether `name` is a thread-local this backend must access through the
    /// FS segment: an ELF thread-local, on Linux or FreeBSD alike. On Darwin a
    /// thread-local never reaches here as a symbol -- `ir::tls` turns every
    /// reference into a `TlsAddr` -- so it is not one of these.
    ///
    /// This used to ask for Linux alone, which sent every FreeBSD
    /// thread-local through ordinary global access: one copy for all threads.
    pub(super) fn is_tls_symbol(&self, name: &str) -> bool {
        self.tls_symbols.contains(name) && self.base.target.os != Os::MacOS
    }

    /// Whether accessing the thread-local `name` needs the Initial Exec model
    /// rather than Local Exec. See [`CodeGenBase::use_tls_ie`].
    pub(super) fn use_tls_ie(&self, name: &str) -> bool {
        self.base.use_tls_ie(name)
    }

    /// Compute the *address* of a thread-local into `dst`.
    ///
    /// Loading a thread-local's value takes one instruction, because the FS
    /// segment override does the addition. Taking its address does not: the
    /// thread pointer has to be materialized first, since `%fs:sym@TPOFF` is a
    /// memory operand, not a value. Getting this wrong is invisible on a read
    /// -- the bad address often still points at something mapped -- and
    /// segfaults on a write.
    fn emit_tls_addr(&mut self, name: &str, dst: Reg) {
        let symbol = self.base.global_sym(name.to_string());
        if self.base.tls_access(name) == crate::target::TlsAccess::MachOTlv {
            // Mach-O thread-local variable descriptor (clang's sequence):
            //   movq _v@TLVP(%rip), %rdi    ; the descriptor
            //   call *(%rdi)                ; its getter: the ADDRESS in %rax
            //
            // The getter preserves the callee-saved registers plus %rcx,
            // %rdx, %rsi and %r8-%r11 (LLVM's `CSR_64_TLS_Darwin`), so %rax
            // and %rdi are the general registers it clobbers, which
            // `get_constraint_info` declares -- and no XMM register, which
            // `RegAlloc::fp_call_positions` accounts for. ld64 relaxes the
            // `movq` to a `leaq` of the descriptor when it is local, so it
            // has to stay a `movq` from `@TLVP`.
            //
            // Reached only through a `TlsAddr`: `ir::tls` rewrites every
            // Darwin thread-local reference into one.
            self.push_lir(X86Inst::Mov {
                size: OperandSize::B64,
                src: GpOperand::Mem(MemAddr::Tlvp(symbol)),
                dst: GpOperand::Reg(Reg::Rdi),
            });
            self.push_lir(X86Inst::TlvCall);
            if dst != Reg::Rax {
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Reg(Reg::Rax),
                    dst: GpOperand::Reg(dst),
                });
            }
            return;
        }
        if self.base.tls_access(name) == crate::target::TlsAccess::ElfDescriptor {
            // TLS descriptor, the dynamic model:
            //   leaq sym@TLSDESC(%rip), %rax
            //   call *sym@TLSCALL(%rax)      ; returns an OFFSET in %rax
            //   addq %fs:0, %rax             ; plus the thread pointer
            //
            // The resolver returns the offset from the thread pointer, not an
            // address -- the same convention Initial Exec uses. gcc hides this
            // by folding the addition into the access as `%fs:(%rax)`; here
            // the whole point is to produce a plain pointer, so the thread
            // pointer is added explicitly.
            //
            // `%rax` is not a choice -- the `@TLSCALL` relocation names it,
            // and the linker matches the `leaq`/`call` pair when relaxing to a
            // static model, so nothing may come between them.
            self.push_lir(X86Inst::Lea {
                addr: MemAddr::TlsDesc(symbol.clone()),
                dst: Reg::Rax,
            });
            self.push_lir(X86Inst::TlsDescCall { sym: symbol });
            self.push_lir(X86Inst::Add {
                size: OperandSize::B64,
                src: GpOperand::Mem(MemAddr::FsAbsolute(0)),
                dst: Reg::Rax,
            });
            if dst != Reg::Rax {
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Reg(Reg::Rax),
                    dst: GpOperand::Reg(dst),
                });
            }
            return;
        }

        // Initial Exec for a symbol defined elsewhere, matching what the load
        // and store paths choose.
        if self.use_tls_ie(name) {
            // movq sym@GOTTPOFF(%rip), %dst   ; the offset from the thread pointer
            // addq %fs:0, %dst                ; plus the thread pointer itself
            self.push_lir(X86Inst::Mov {
                size: OperandSize::B64,
                src: GpOperand::Mem(MemAddr::TlsGottpoff(symbol)),
                dst: GpOperand::Reg(dst),
            });
            self.push_lir(X86Inst::Add {
                size: OperandSize::B64,
                src: GpOperand::Mem(MemAddr::FsAbsolute(0)),
                dst,
            });
        } else {
            // movq %fs:0, %dst                ; the thread pointer
            // leaq sym@TPOFF(%dst), %dst      ; plus the link-time offset
            self.push_lir(X86Inst::Mov {
                size: OperandSize::B64,
                src: GpOperand::Mem(MemAddr::FsAbsolute(0)),
                dst: GpOperand::Reg(dst),
            });
            self.push_lir(X86Inst::Lea {
                addr: MemAddr::TlsTpoffBase {
                    sym: symbol,
                    base: dst,
                },
                dst,
            });
        }
    }

    /// Check if a symbol needs GOT access
    /// - In PIC mode: all symbols that may bind outside the output do
    /// - On macOS: external symbols always need GOT access (even without PIC)
    pub(super) fn needs_got_access(&self, name: &str) -> bool {
        // In PIC mode, a global symbol needs GOT access because it could be
        // interposed at runtime, or defined in another module. A name c17
        // made up, and a symbol that binds within the output, cannot.
        if self.base.pic_needs_got(name, self.pic_mode) {
            return true;
        }
        // External symbols need GOT access on macOS for dynamic linking.
        if self.base.target.os == Os::MacOS {
            return self.extern_symbols.contains(name);
        }
        false
    }

    /// Load the address of `name + offset` into `dst`, honouring TLS (Local
    /// Exec / Initial Exec / TLSDESC / Mach-O TLV), GOT, and RIP-relative
    /// addressing models.
    pub(super) fn emit_global_addr(&mut self, name: &str, offset: i64, dst: Reg) {
        if self.is_tls_symbol(name) {
            self.emit_tls_addr(name, dst);
        } else if self.needs_got_access(name) {
            self.push_lir(X86Inst::Mov {
                size: OperandSize::B64,
                src: GpOperand::Mem(MemAddr::GotPcrel(self.base.extern_sym(name.to_string()))),
                dst: GpOperand::Reg(dst),
            });
        } else {
            self.push_lir(X86Inst::Lea {
                addr: MemAddr::RipRelative(self.base.named_sym(name.to_string())),
                dst,
            });
        }
        if offset != 0 {
            self.push_lir(X86Inst::Add {
                size: OperandSize::B64,
                src: GpOperand::Imm(offset),
                dst,
            });
        }
    }

    /// The memory operand for byte `offset` of the global `name`, for an access
    /// emitted immediately after. Any setup it needs is emitted now, through
    /// `scratch`, which must stay untouched until that access.
    ///
    /// One implementation of "how to reach a global" for the floating-point
    /// and x87 load and store paths, which each used to build their own
    /// operand and knew only RIP-relative and GOT access. A thread-local came
    /// out as `movsd tv(%rip)`: the variable's initialization image rather
    /// than this thread's copy, and for an `extern` one a non-TLS reference
    /// the linker rejects. And the RIP-relative form dropped `offset`.
    pub(super) fn global_mem(&mut self, name: &str, offset: i64, scratch: Reg) -> MemAddr {
        if self.is_tls_symbol(name) {
            let symbol = self.base.global_sym(name.to_string());
            if offset == 0 {
                if !self.use_tls_ie(name) {
                    return MemAddr::TlsLocalExec(symbol);
                }
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Mem(MemAddr::TlsGottpoff(symbol)),
                    dst: GpOperand::Reg(scratch),
                });
                return MemAddr::FsBase(scratch);
            }
            self.emit_tls_addr(name, scratch);
            return MemAddr::BaseOffset {
                base: scratch,
                offset,
            };
        }
        if self.needs_got_access(name) {
            self.push_lir(X86Inst::Mov {
                size: OperandSize::B64,
                src: GpOperand::Mem(MemAddr::GotPcrel(self.base.extern_sym(name.to_string()))),
                dst: GpOperand::Reg(scratch),
            });
            return MemAddr::BaseOffset {
                base: scratch,
                offset,
            };
        }
        let symbol = self.base.named_sym(name.to_string());
        if offset == 0 {
            return MemAddr::RipRelative(symbol);
        }
        self.push_lir(X86Inst::Lea {
            addr: MemAddr::RipRelative(symbol),
            dst: scratch,
        });
        MemAddr::BaseOffset {
            base: scratch,
            offset,
        }
    }

    /// Emit .loc directive for source line tracking (delegates to base)
    fn emit_loc(&mut self, insn: &Instruction) {
        self.base.emit_loc(insn);
    }

    /// Emit file header (delegates to base)
    fn emit_header(&mut self) {
        self.base.emit_header();
    }

    /// Emit a global variable (delegates to base)
    fn emit_global(&mut self, global: &crate::ir::GlobalDef, types: &TypeTable) {
        // Skip extern symbols - they're defined elsewhere
        if self.extern_symbols.contains(&global.name) {
            return;
        }
        self.base.emit_global(global, types);
    }

    /// Emit long double constants collected during codegen
    fn emit_ld_constants(&mut self) {
        if self.ld_constants.is_empty() {
            return;
        }

        // Emit in rodata section
        self.base.push_directive(Directive::Rodata);

        // Emit each constant
        for (label_bits, bytes) in &self.ld_constants {
            let label = crate::arch::lir::internal_label("ld_const", label_bits);
            // Align to 16 bytes (power of 2: 4 means 2^4 = 16)
            self.base.push_directive(Directive::Align(4));
            self.base.push_directive(Directive::local_label(&label));

            self.base.push_directive(Directive::Bytes(bytes.to_vec()));
        }
    }

    /// Emit the binary128 constant pool.
    ///
    /// A `__float128` has no immediate form and cannot be built in a general
    /// register — it is 16 bytes — so every constant is loaded from `.rodata`.
    fn emit_quad_constants(&mut self) {
        if self.quad_constants.is_empty() {
            return;
        }
        self.base.push_directive(Directive::Rodata);
        for (key, bytes) in &self.quad_constants {
            let label = crate::arch::lir::internal_label("quad_const", key);
            self.base.push_directive(Directive::Align(4));
            self.base.push_directive(Directive::local_label(&label));
            self.base.push_directive(Directive::Bytes(bytes.to_vec()));
        }
        self.base.push_directive(Directive::Text);
    }

    /// Emit double constants collected during codegen (for x87 conversions)
    fn emit_double_constants(&mut self) {
        if self.double_constants.is_empty() {
            return;
        }

        // Emit in rodata section
        self.base.push_directive(Directive::Rodata);

        // Emit each constant
        for (label_bits, value) in &self.double_constants {
            let label = crate::arch::lir::internal_label("dbl_const", label_bits);
            // Align to 8 bytes (power of 2: 3 means 2^3 = 8)
            self.base.push_directive(Directive::Align(3));
            self.base.push_directive(Directive::local_label(&label));

            // Emit as .quad (8 bytes)
            let bits = value.to_bits();
            self.base.push_directive(Directive::Quad(bits as i64));
        }
    }

    fn load_operand(
        &self,
        insns: &[Instruction],
        single: &HashSet<PseudoId>,
        types: &TypeTable,
    ) -> Option<X86Inst> {
        let [a, b, ..] = insns else { return None };
        if a.op != Opcode::Load
            || !matches!(a.size.get(), 32 | 64)
            || a.is_volatile_access()
            || a.offset() != 0
            || !types.is_integer(a.typ()?)
        {
            return None;
        }
        let size = OperandSize::from_bits(a.size);
        let Loc::Reg(base) = self.get_location(a.src[0]) else {
            return None;
        };
        // Read memory in the consuming instruction when no copy is needed.
        let tmp = a.target()?;
        if b.op != Opcode::Add || b.size != a.size || !single.contains(&tmp) {
            return None;
        }
        let other = if b.src[0] == tmp {
            b.src[1]
        } else if b.src[1] == tmp {
            b.src[0]
        } else {
            return None;
        };
        let Loc::Reg(dst) = self.get_location(other) else {
            return None;
        };
        if !matches!(self.get_location(b.target()?),Loc::Reg(r) if r==dst) {
            return None;
        }
        Some(X86Inst::Add {
            size,
            src: GpOperand::Mem(MemAddr::BaseOffset { base, offset: 0 }),
            dst,
        })
    }
    pub(super) fn emit_block(
        &mut self,
        block: &crate::ir::BasicBlock,
        types: &TypeTable,
        single_use: &HashSet<PseudoId>,
    ) {
        self.base.start_block(block.id.0);
        if self
            .base
            .branch_targets
            .label(&block.id.label_symbol(&self.base.current_fn))
        {
            self.push_lir(X86Inst::Endbr64);
        }

        // Emit instructions, fusing a single-use integer compare with an
        // immediately following `Cbr` directly into `cmp; jcc; jmp` (ISEL-6).
        let insns = &block.insns;
        let mut i = 0;
        while i < insns.len() {
            let insn = &insns[i];
            if self.base.optimizing && matches!(insn.op, Opcode::DivU | Opcode::DivS) {
                if let Some(ids) = crate::arch::codegen::div_rem(&insns[i..], types) {
                    if let [Loc::Reg(a), Loc::Reg(b), Loc::Reg(q), Loc::Reg(dst)] =
                        ids.map(|p| self.get_location(p))
                    {
                        if q != a && q != b && q != Reg::Rdx {
                            self.emit_loc(insn);
                            self.emit_div(insn, types);
                            self.emit_move_to_loc(Reg::Rdx, &Loc::Reg(dst), insn.size);
                            self.insn_pos += 2;
                            i += 2;
                            continue;
                        }
                    }
                }
            }
            if self.base.optimizing && insn.op == Opcode::Load {
                if let Some(inst) = self.load_operand(&insns[i..], single_use, types) {
                    self.emit_loc(insn);
                    self.push_lir(inst);
                    self.insn_pos += 2;
                    i += 2;
                    continue;
                }
            }
            if self.base.optimizing && insn.op == Opcode::Shl {
                if let Some(ids) =
                    crate::arch::codegen::indexed_load(&insns[i..], single_use, types)
                {
                    if let [Loc::Reg(base), Loc::Reg(index), Loc::Imm(k), Loc::Reg(dst)] =
                        ids.map(|p| self.get_location(p))
                    {
                        let load = &insns[i + 2];
                        let size = OperandSize::from_bits(load.size);
                        let shift = (size.bits() / 8).ilog2();
                        if k == i128::from(shift) {
                            self.emit_loc(load);
                            let addr = MemAddr::Scaled(base, index, shift);
                            self.push_lir(X86Inst::Mov {
                                size,
                                src: GpOperand::Mem(addr),
                                dst: GpOperand::Reg(dst),
                            });
                            self.insn_pos += 3;
                            i += 3;
                            continue;
                        }
                    }
                }
            }
            if i + 1 < insns.len()
                && crate::arch::codegen::is_int_compare_op(insn.op)
                && insn.target().is_some_and(|t| {
                    single_use.contains(&t)
                        && insns[i + 1].op == Opcode::Cbr
                        && insns[i + 1].src.first() == Some(&t)
                })
            {
                let cbr = &insns[i + 1];
                self.emit_loc(insn);
                if self.base.verbose_asm {
                    if let Some(text) =
                        crate::arch::codegen::verbose_annotation(insn, &self.pseudos)
                    {
                        self.base.annotate_next(text);
                    }
                }
                if let Some(cc) = self.emit_compare_flags(insn, types, Reg::R11, Reg::R10) {
                    self.emit_loc(cbr);
                    if let Some(target) = cbr.bb_true() {
                        self.push_lir(X86Inst::Jcc {
                            cc,
                            target: Label::block(&self.base.current_fn, target.0),
                        });
                    }
                    if let Some(target) = cbr.bb_false() {
                        self.push_lir(X86Inst::Jmp {
                            target: Label::block(&self.base.current_fn, target.0),
                        });
                    }
                    i += 2;
                    self.insn_pos += 2;
                    continue;
                }
            }
            self.emit_insn(insn, types);
            self.insn_pos += 1;
            i += 1;
        }
    }

    /// Emit conditional branch: test condition and branch accordingly
    /// Returns true if an early return was taken (for constant conditions)
    /// Set the flags for `cond != 0`, reading `cond` at the width its value
    /// is held at -- see [`crate::arch::codegen::ValueWidths`] -- through
    /// `scratch` where it is neither in a register nor in the frame. The one
    /// test `Cbr` and `Select` both make.
    fn emit_condition_test(&mut self, cond: PseudoId, scratch: Reg) {
        let bits = self
            .base
            .value_widths
            .bits(cond)
            .clamp(Bits::new(8), Bits::new(64));
        let size = OperandSize::from_bits(bits);
        match self.get_location(cond) {
            Loc::Reg(r) => self.push_lir(X86Inst::Test {
                size,
                src: GpOperand::Reg(r),
                dst: GpOperand::Reg(r),
            }),
            Loc::Stack(offset) => self.push_lir(X86Inst::Cmp {
                size,
                src: GpOperand::Imm(0),
                dst: GpOperand::Mem(self.stack_mem(offset)),
            }),
            Loc::IncomingArg(offset) => self.push_lir(X86Inst::Cmp {
                size,
                src: GpOperand::Imm(0),
                dst: GpOperand::Mem(MemAddr::BaseOffset {
                    base: Reg::Rbp,
                    offset,
                }),
            }),
            _ => {
                self.emit_move(cond, scratch, bits);
                self.push_lir(X86Inst::Test {
                    size,
                    src: GpOperand::Reg(scratch),
                    dst: GpOperand::Reg(scratch),
                });
            }
        }
    }

    fn emit_cbr(&mut self, insn: &Instruction) -> bool {
        let Some(&cond) = insn.src.first() else {
            return false;
        };

        let loc = self.get_location(cond);
        let size = self.base.value_widths.bits(cond);

        // Handle 128-bit integer stack values: OR both halves together and test
        if self.int128_pseudos.contains(&insn.src[0]) {
            if let Loc::Stack(_) | Loc::IncomingArg(_) = &loc {
                let lo_mem = self.int128_lo_mem_loc(&loc);
                let hi_mem = self.int128_hi_mem_loc(&loc);
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Mem(lo_mem),
                    dst: GpOperand::Reg(Reg::R10),
                });
                self.push_lir(X86Inst::Or {
                    size: OperandSize::B64,
                    src: GpOperand::Mem(hi_mem),
                    dst: Reg::R10,
                });
                // Test result: NE if nonzero
                if let Some(target) = insn.bb_true() {
                    self.push_lir(X86Inst::Jcc {
                        cc: CondCode::Ne,
                        target: Label::block(&self.base.current_fn, target.0),
                    });
                }
                if let Some(target) = insn.bb_false() {
                    self.push_lir(X86Inst::Jmp {
                        target: Label::block(&self.base.current_fn, target.0),
                    });
                }
                return false;
            }
        }

        match &loc {
            Loc::Reg(_) | Loc::Stack(_) | Loc::IncomingArg(_) | Loc::Global(_) => {
                self.emit_condition_test(cond, Reg::R10);
            }
            Loc::Imm(v) => {
                let target = if *v != 0 {
                    insn.bb_true()
                } else {
                    insn.bb_false()
                };
                if let Some(target) = target {
                    self.push_lir(X86Inst::Jmp {
                        target: Label::block(&self.base.current_fn, target.0),
                    });
                }
                return true;
            }
            Loc::Xmm(x) => {
                let fp_size = if size <= Bits::new(32) {
                    FpFormat::Binary32
                } else {
                    FpFormat::Binary64
                };
                self.push_lir(X86Inst::XorpsSelf { reg: XmmReg::Xmm15 });
                self.push_lir(X86Inst::ComiFp {
                    nan: NanCompare::Quiet,
                    size: fp_size,
                    src: XmmOperand::Reg(*x),
                    dst: XmmReg::Xmm15,
                });
            }
            Loc::FImm(v, _) => {
                let target = if !v.is_zero() {
                    insn.bb_true()
                } else {
                    insn.bb_false()
                };
                if let Some(target) = target {
                    self.push_lir(X86Inst::Jmp {
                        target: Label::block(&self.base.current_fn, target.0),
                    });
                }
                return true;
            }
        }

        if let Some(target) = insn.bb_true() {
            self.push_lir(X86Inst::Jcc {
                cc: CondCode::Ne,
                target: Label::block(&self.base.current_fn, target.0),
            });
        }
        if let Some(target) = insn.bb_false() {
            self.push_lir(X86Inst::Jmp {
                target: Label::block(&self.base.current_fn, target.0),
            });
        }
        false
    }

    /// Lower a `switch` to a balanced binary-search tree (when large) or a
    /// linear compare chain (when small) (ISEL-7).
    fn emit_switch(&mut self, insn: &Instruction, types: &TypeTable) {
        let Some(&val) = insn.src.first() else {
            return;
        };
        let switch_size = insn.op_width(types);
        self.emit_move(val, Reg::R10, switch_size);
        let op_size = if switch_size > Bits::new(32) {
            OperandSize::B64
        } else {
            OperandSize::B32
        };

        if self.base.optimizing {
            if let Some((mask, hit, miss)) = crate::arch::codegen::switch_mask(insn) {
                let hit = Label::block(&self.base.current_fn, hit.0);
                let miss = Label::block(&self.base.current_fn, miss.0);
                self.emit_switch_cmp(op_size, 32);
                self.push_lir(X86Inst::Jcc {
                    cc: CondCode::Uge,
                    target: miss.clone(),
                });
                self.push_lir(X86Inst::Mov {
                    size: op_size,
                    src: GpOperand::Imm(mask),
                    dst: GpOperand::Reg(Reg::R11),
                });
                self.push_lir(X86Inst::Bt32(Reg::R10, Reg::R11));
                self.push_lir(X86Inst::Jcc {
                    cc: CondCode::Ult,
                    target: hit,
                });
                self.push_lir(X86Inst::Jmp { target: miss });
                return;
            }
        }
        if self.base.optimizing
            && !self.base.cf_protection.branch
            && self.current_indirect_branch == crate::machine::Thunk::Keep
        {
            if let Some((table, miss)) =
                crate::arch::codegen::jump_table(insn, &self.base.current_fn)
            {
                self.emit_switch_cmp(op_size, table.len() as i64);
                self.push_lir(X86Inst::Jcc {
                    cc: CondCode::Uge,
                    target: miss,
                });
                let base = Label::internal("jt", self.unique_label_counter);
                self.unique_label_counter += 1;
                self.push_lir(X86Inst::JumpTable(base, table));
                return;
            }
        }
        let cases = insn.extra().switch_cases.clone();
        let default_bb = insn.extra().switch_default;
        let unsigned = insn.typ().map(|t| types.is_unsigned(t));
        match crate::arch::codegen::plan_switch(&cases, switch_size, unsigned, default_bb.is_some())
        {
            crate::arch::codegen::SwitchPlan::Linear(list) => {
                self.emit_switch_linear(val, switch_size, op_size, &list, default_bb);
            }
            crate::arch::codegen::SwitchPlan::Tree { unsigned, root } => {
                let lt_cc = if unsigned {
                    CondCode::Ult
                } else {
                    CondCode::Slt
                };
                self.emit_switch_node(val, switch_size, op_size, lt_cc, &root, default_bb);
            }
        }
    }

    fn emit_switch_linear(
        &mut self,
        val: PseudoId,
        switch_size: Bits,
        op_size: OperandSize,
        cases: &[(i64, i64, crate::ir::BasicBlockId)],
        default_bb: Option<crate::ir::BasicBlockId>,
    ) {
        for &(lo, hi, target_bb) in cases {
            let target = Label::block(&self.base.current_fn, target_bb.0);
            if lo == hi {
                self.emit_switch_cmp(op_size, lo);
                self.push_lir(X86Inst::Jcc {
                    cc: CondCode::Eq,
                    target,
                });
                continue;
            }
            self.emit_switch_range(val, switch_size, op_size, lo, hi, target);
        }

        if let Some(default_bb) = default_bb {
            self.push_lir(X86Inst::Jmp {
                target: Label::block(&self.base.current_fn, default_bb.0),
            });
        }
    }

    fn emit_switch_node(
        &mut self,
        val: PseudoId,
        switch_size: Bits,
        op_size: OperandSize,
        lt_cc: CondCode,
        node: &crate::arch::codegen::SwitchNode,
        default_bb: Option<crate::ir::BasicBlockId>,
    ) {
        match node {
            crate::arch::codegen::SwitchNode::Leaf(cases) => {
                self.emit_switch_linear(val, switch_size, op_size, cases, default_bb);
            }
            crate::arch::codegen::SwitchNode::Pivot {
                pivot,
                eq_target,
                left,
                right,
            } => {
                self.emit_switch_cmp(op_size, *pivot);
                if let Some(eq_bb) = eq_target {
                    self.push_lir(X86Inst::Jcc {
                        cc: CondCode::Eq,
                        target: Label::block(&self.base.current_fn, eq_bb.0),
                    });
                }
                let id = self.unique_label_counter;
                self.unique_label_counter += 1;
                let left_label = Label::internal("sw_lt", id);
                self.push_lir(X86Inst::Jcc {
                    cc: lt_cc,
                    target: left_label.clone(),
                });
                self.emit_switch_node(val, switch_size, op_size, lt_cc, right, default_bb);
                self.push_lir(X86Inst::Directive(Directive::BlockLabel(left_label)));
                self.emit_switch_node(val, switch_size, op_size, lt_cc, left, default_bb);
            }
        }
    }

    /// Compare the switch value in R10 against `v`, using R11 when a 64-bit
    /// constant does not fit a sign-extended 32-bit immediate.
    fn emit_switch_cmp(&mut self, op_size: OperandSize, v: i64) {
        let fits_in_simm32 = v >= i32::MIN as i64 && v <= i32::MAX as i64;
        if op_size == OperandSize::B64 && !fits_in_simm32 {
            self.push_lir(X86Inst::Mov {
                size: OperandSize::B64,
                src: GpOperand::Imm(v),
                dst: GpOperand::Reg(Reg::R11),
            });
            self.push_lir(X86Inst::Cmp {
                size: op_size,
                src: GpOperand::Reg(Reg::R11),
                dst: GpOperand::Reg(Reg::R10),
            });
        } else {
            self.push_lir(X86Inst::Cmp {
                size: op_size,
                src: GpOperand::Imm(v),
                dst: GpOperand::Reg(Reg::R10),
            });
        }
    }

    /// A GNU range `case lo ... hi:`. Tested as
    /// `(x - lo) <=unsigned (hi - lo)`: subtracting the low endpoint makes
    /// everything below it wrap to a large unsigned value, so one unsigned
    /// comparison decides both ends. Expanding the range into one compare per
    /// value is not an option -- `case 0 ... 1000000:` is legal C.
    ///
    /// R10 holds the switch value and is reused by later cases, so the
    /// subtraction goes to R11.
    fn emit_switch_range(
        &mut self,
        val: PseudoId,
        switch_size: Bits,
        op_size: OperandSize,
        lo: i64,
        hi: i64,
        target: Label,
    ) {
        self.emit_move(val, Reg::R11, switch_size);
        let span = hi.wrapping_sub(lo);
        let fits = |v: i64| v >= i32::MIN as i64 && v <= i32::MAX as i64;
        if op_size == OperandSize::B64 && !fits(lo) {
            // No scratch left for a wide immediate, so build it
            // in R10 and restore R10 afterwards.
            self.push_saved(Reg::R10);
            self.push_lir(X86Inst::Mov {
                size: OperandSize::B64,
                src: GpOperand::Imm(lo),
                dst: GpOperand::Reg(Reg::R10),
            });
            self.push_lir(X86Inst::Sub {
                size: op_size,
                src: GpOperand::Reg(Reg::R10),
                dst: Reg::R11,
            });
            self.pop_saved(Reg::R10);
        } else {
            self.push_lir(X86Inst::Sub {
                size: op_size,
                src: GpOperand::Imm(lo),
                dst: Reg::R11,
            });
        }
        if op_size == OperandSize::B64 && !fits(span) {
            self.push_saved(Reg::R10);
            self.push_lir(X86Inst::Mov {
                size: OperandSize::B64,
                src: GpOperand::Imm(span),
                dst: GpOperand::Reg(Reg::R10),
            });
            self.push_lir(X86Inst::Cmp {
                size: op_size,
                src: GpOperand::Reg(Reg::R10),
                dst: GpOperand::Reg(Reg::R11),
            });
            self.pop_saved(Reg::R10);
        } else {
            self.push_lir(X86Inst::Cmp {
                size: op_size,
                src: GpOperand::Imm(span),
                dst: GpOperand::Reg(Reg::R11),
            });
        }
        self.push_lir(X86Inst::Jcc {
            cc: CondCode::Ule,
            target,
        });
    }

    fn emit_set_val(&mut self, insn: &Instruction, types: &TypeTable) {
        if let Some(target) = insn.target() {
            if let Some(pseudo) = self.pseudos.get(target) {
                let target_loc = self.locations.get(target);
                match &pseudo.kind {
                    PseudoKind::Val(v) => match target_loc {
                        Some(Loc::Reg(r)) => {
                            self.push_lir(X86Inst::Mov {
                                size: OperandSize::from_bits(insn.size),
                                src: GpOperand::Imm(*v as i64),
                                dst: GpOperand::Reg(r),
                            });
                        }
                        // A 128-bit constant lives in a sixteen-byte
                        // slot, since that is the only place its
                        // consumers can address it. Without this the
                        // slot was allocated and never written, so the
                        // constant read back as zero.
                        Some(loc @ (Loc::Stack(_) | Loc::IncomingArg(_))) => {
                            let (v, loc) = (*v, loc.clone());
                            self.store_int128_imm(v, &loc);
                        }
                        _ => {}
                    },
                    PseudoKind::FVal(v) => {
                        // Only emit code if the target is in an XMM register
                        // FImm locations are materialized inline at use sites
                        if let Some(Loc::Xmm(_)) = target_loc {
                            let fmt = self.fp_format(insn.typ(), insn.size, types);
                            self.emit_fp_const_load(target, *v, fmt);
                        }
                        // For FImm locations, do nothing - the value will be
                        // loaded inline when used in operations
                    }
                    _ => {}
                }
            }
        }
    }

    fn emit_sym_addr(&mut self, insn: &Instruction) {
        if let (Some(target), Some(&src)) = (insn.target(), insn.src.first()) {
            let dst_loc = self.get_location(target);
            // Use R10 as scratch to avoid clobbering live values in Rax
            let dst_reg = match &dst_loc {
                Loc::Reg(r) => *r,
                _ => Reg::R10,
            };
            let src_loc = self.get_location(src);
            match src_loc {
                Loc::Global(name) if self.is_tls_symbol(&name) => {
                    self.emit_tls_addr(&name, dst_reg);
                }
                Loc::Global(name) => {
                    if self.needs_got_access(&name) {
                        // External symbols on macOS need GOT access
                        self.push_lir(X86Inst::Mov {
                            size: OperandSize::B64,
                            src: GpOperand::Mem(MemAddr::GotPcrel(
                                self.base.extern_sym(name.clone()),
                            )),
                            dst: GpOperand::Reg(dst_reg),
                        });
                    } else if !self.pic_mode
                        && self.base.target.os != Os::MacOS
                        && !self
                            .base
                            .named_sym(name.as_str())
                            .format_for_target(&self.base.target)
                            .starts_with('"')
                    {
                        self.push_lir(X86Inst::MovSymAddr {
                            sym: self.base.named_sym(name),
                            dst: dst_reg,
                        });
                    } else {
                        self.push_lir(X86Inst::Lea {
                            addr: MemAddr::RipRelative(self.base.named_sym(name)),
                            dst: dst_reg,
                        });
                    }
                }
                Loc::Stack(offset) => {
                    // Get address of stack location
                    self.push_lir(X86Inst::Lea {
                        addr: self.stack_mem(offset),
                        dst: dst_reg,
                    });
                }
                Loc::IncomingArg(offset) => {
                    // Get address of incoming stack argument (e.g., large struct param)
                    self.push_lir(X86Inst::Lea {
                        addr: MemAddr::BaseOffset {
                            base: Reg::Rbp,
                            offset,
                        },
                        dst: dst_reg,
                    });
                }
                _ => {}
            }
            // Move to final destination if needed
            if !matches!(&dst_loc, Loc::Reg(r) if *r == dst_reg) {
                self.emit_move_to_loc(dst_reg, &dst_loc, Bits::new(64));
            }
        }
    }

    fn emit_tls_addr_insn(&mut self, insn: &Instruction) {
        if let (Some(target), Some(&src)) = (insn.target(), insn.src.first()) {
            let dst_loc = self.get_location(target);
            // R10 is reserved scratch, so it is safe when the result
            // lives on the stack.
            let dst_reg = match &dst_loc {
                Loc::Reg(r) => *r,
                _ => Reg::R10,
            };
            if let Loc::Global(name) = self.get_location(src) {
                self.emit_tls_addr(&name, dst_reg);
                if !matches!(dst_loc, Loc::Reg(_)) {
                    self.emit_move_to_loc(dst_reg, &dst_loc, Bits::new(64));
                }
            }
        }
    }

    fn emit_insn(&mut self, insn: &Instruction, types: &TypeTable) {
        // Emit .loc directive for debug info
        self.emit_loc(insn);
        // `-fverbose-asm`: hang the source-level names off the first
        // instruction this one produces. Recorded before emission, since
        // the index is the position the next push will take.
        if self.base.verbose_asm {
            if let Some(text) = crate::arch::codegen::verbose_annotation(insn, &self.pseudos) {
                self.base.annotate_next(text);
            }
        }

        match insn.op {
            Opcode::Entry => {
                // Already handled in function prologue
            }

            Opcode::Ret => {
                self.emit_ret(insn, types);
            }

            Opcode::Br => {
                if let Some(target) = insn.bb_true() {
                    self.push_lir(X86Inst::Jmp {
                        target: Label::block(&self.base.current_fn, target.0),
                    });
                }
            }

            Opcode::Cbr => if self.emit_cbr(insn) {},

            // GNU computed goto: jump through the address in src[0]. The
            // CFG edges to every address-taken label are recorded on the
            // block, so liveness and DCE already see the real successors.
            Opcode::IndirectBr => {
                if let Some(&val) = insn.src.first() {
                    self.emit_move(val, Reg::R10, Bits::new(64));
                    self.push_lir(X86Inst::JmpIndirect {
                        reg: Reg::R10,
                        via: self.current_indirect_branch,
                    });
                }
            }

            Opcode::Switch => self.emit_switch(insn, types),

            Opcode::Add
            | Opcode::Sub
            | Opcode::And
            | Opcode::Or
            | Opcode::Xor
            | Opcode::Shl
            | Opcode::Ror
            | Opcode::Lsr
            | Opcode::Asr => {
                self.emit_binop(insn, types);
            }

            Opcode::Mul => {
                self.emit_mul(insn, types);
            }

            Opcode::DivS | Opcode::DivU | Opcode::ModS | Opcode::ModU => {
                self.emit_div(insn, types);
            }

            // Floating-point arithmetic operations
            Opcode::FAdd | Opcode::FSub | Opcode::FMul | Opcode::FDiv => {
                if self.is_longdouble_op(insn, types) {
                    self.emit_x87_binop(insn);
                } else {
                    self.emit_fp_binop(insn, types);
                }
            }

            Opcode::FNeg => {
                if self.is_longdouble_op(insn, types) {
                    self.emit_x87_neg(insn);
                } else {
                    self.emit_fp_neg(insn, types);
                }
            }

            Opcode::Fabs => {
                if self.is_longdouble_op(insn, types) {
                    self.emit_x87_abs(insn);
                } else {
                    self.emit_fp_abs(insn, types);
                }
            }

            Opcode::CopySign => {
                if self.is_longdouble_op(insn, types) {
                    self.emit_x87_copysign(insn);
                } else {
                    self.emit_fp_copysign(insn, types);
                }
            }

            // A binary128 root never gets here: it is a call by now (see
            // `arch::mapping::call_library_fallbacks`).
            Opcode::Sqrt => {
                if self.is_longdouble_op(insn, types) {
                    self.emit_x87_sqrt(insn);
                } else {
                    self.emit_fp_sqrt(insn, types);
                }
            }

            // Only a `float` or `double` `floor`, `ceil`, `trunc` or `rint`
            // gets here; the rest are calls by now.
            Opcode::RoundToIntegral(how) => self.emit_fp_round_to_integral(insn, how, types),
            // Only where the function's ISA has a fused multiply-add.
            Opcode::Fma => self.emit_fp_fma(insn, types),
            Opcode::FMin | Opcode::FMax => {
                unreachable!("{:?} is a call on x86-64 (see computes_in_place)", insn.op)
            }

            // The operand's format is its `src_typ`: `typ` is the `int`.
            Opcode::Signbit => {
                if self.fp_format(insn.src_typ(), insn.src_size(), types) == FpFormat::X87Extended {
                    self.emit_x87_signbit(insn);
                } else {
                    self.emit_fp_signbit(insn, types);
                }
            }

            // Floating-point comparisons
            Opcode::FCmpOEq
            | Opcode::FCmpONe
            | Opcode::FCmpOLt
            | Opcode::FCmpOLe
            | Opcode::FCmpOGt
            | Opcode::FCmpOGe
            | Opcode::FCmpsOLt
            | Opcode::FCmpsOLe
            | Opcode::FCmpsOGt
            | Opcode::FCmpsOGe => {
                if self.is_longdouble_op(insn, types) {
                    self.emit_x87_compare(insn);
                } else {
                    self.emit_fp_compare(insn, types);
                }
            }

            // Integer to float conversions
            Opcode::UCvtF | Opcode::SCvtF => {
                if is_x87_int_to_float(insn, types) {
                    self.emit_x87_int_to_float(insn);
                } else {
                    self.emit_int_to_float(insn, types);
                }
            }

            // Float to integer conversions; `lrint` reaches here only for a
            // `float` or `double`, the mapping having made any other a call.
            Opcode::RoundToInteger(_) => self.emit_float_to_int(insn, types),
            Opcode::FCvtU | Opcode::FCvtS => {
                if is_x87_float_to_int(insn, types) {
                    self.emit_x87_float_to_int(insn);
                } else {
                    self.emit_float_to_int(insn, types);
                }
            }

            // Float to float conversions (e.g., float to double)
            Opcode::FCvtF => {
                if is_x87_fp_cvt(insn, types) {
                    self.emit_x87_fp_cvt(insn, types);
                } else {
                    self.emit_float_to_float(insn, types);
                }
            }

            Opcode::SetEq
            | Opcode::SetNe
            | Opcode::SetLt
            | Opcode::SetLe
            | Opcode::SetGt
            | Opcode::SetGe
            | Opcode::SetB
            | Opcode::SetBe
            | Opcode::SetA
            | Opcode::SetAe => {
                self.emit_compare(insn, types);
            }

            Opcode::Simd(op) => self.emit_simd(insn, op, types),

            Opcode::Neg => self.emit_unary_op(insn, UnaryOp::Neg, types),
            Opcode::Not => self.emit_unary_op(insn, UnaryOp::Not, types),

            Opcode::Load => {
                self.emit_load(insn, types);
            }

            Opcode::Store => {
                self.emit_store(insn, types);
            }

            Opcode::Call => {
                self.emit_call(insn, types);
            }

            Opcode::SetVal => self.emit_set_val(insn, types),

            Opcode::Copy => {
                if let (Some(target), Some(&src)) = (insn.target(), insn.src.first()) {
                    // Pass the type to emit_copy for proper sign/zero extension
                    self.emit_copy_with_type(src, target, insn.size, insn.typ(), types);
                }
            }

            Opcode::TlsAddr => self.emit_tls_addr_insn(insn),

            Opcode::SymAddr => self.emit_sym_addr(insn),

            Opcode::Select => {
                self.emit_select(insn, types);
            }

            Opcode::Zext | Opcode::Sext | Opcode::Trunc => {
                self.emit_extend(insn, types);
            }

            // Variadic function support (va_* builtins)
            Opcode::VaStart if self.func_conv == crate::abi::CallingConv::Win64 => {
                self.emit_win64_va_start(insn);
            }
            Opcode::VaStart => {
                self.emit_va_start(insn);
            }

            Opcode::VaArg => {
                self.emit_va_arg(insn, types);
            }

            Opcode::VaEnd => {
                // va_end is a no-op on all platforms
            }

            Opcode::VaCopy => {
                self.emit_va_copy(insn);
            }

            // Byte-swapping builtins
            Opcode::Bswap16 => self.emit_bswap(insn, BswapSize::B16),
            Opcode::Bswap32 => self.emit_bswap(insn, BswapSize::B32),
            Opcode::Bswap64 => self.emit_bswap(insn, BswapSize::B64),

            // ================================================================
            // Count trailing zeros builtins
            Opcode::Ctz32 => self.emit_ctz(insn, OperandSize::B32),
            Opcode::Ctz64 => self.emit_ctz(insn, OperandSize::B64),
            // Count leading zeros builtins
            Opcode::Clz32 => self.emit_clz(insn, OperandSize::B32),
            Opcode::Clz64 => self.emit_clz(insn, OperandSize::B64),
            // Population count builtins
            Opcode::Popcount32 => self.emit_popcount(insn, OperandSize::B32),
            Opcode::Popcount64 => self.emit_popcount(insn, OperandSize::B64),

            Opcode::Alloca => {
                self.emit_alloca(insn);
            }

            Opcode::StackSave => self.emit_stack_save(insn),
            Opcode::StackRestore => self.emit_stack_restore(insn),
            Opcode::LandingPad => self.emit_landing_pad(insn),

            Opcode::Memset => {
                self.emit_memset(insn);
            }

            Opcode::Memcpy => {
                self.emit_memcpy(insn);
            }

            Opcode::Memmove => {
                self.emit_memmove(insn);
            }

            Opcode::Unreachable => {
                // Emit ud2 instruction - undefined instruction that traps
                // This is used for __builtin_unreachable() to indicate code
                // that should never be reached. If it is reached, the CPU
                // will generate a SIGILL.
                self.push_lir(X86Inst::Ud2);
            }

            // gcc's `__builtin_trap` too: SIGILL.
            Opcode::Trap => self.push_lir(X86Inst::Ud2),

            Opcode::FrameAddress => {
                // __builtin_frame_address(level)
                self.emit_frame_address(insn);
            }

            Opcode::ReturnAddress => {
                // __builtin_return_address(level)
                self.emit_return_address(insn);
            }

            // gcc's non-local goto
            Opcode::Setjmp => self.emit_builtin_setjmp(insn),
            Opcode::Longjmp => self.emit_builtin_longjmp(insn),

            Opcode::Asm => {
                self.emit_inline_asm(insn);
            }

            // Atomic Operations (C11 _Atomic support)
            Opcode::AtomicLoad => {
                self.emit_atomic_load(insn, types);
            }

            Opcode::AtomicStore => {
                self.emit_atomic_store(insn, types);
            }

            Opcode::AtomicSwap => {
                self.emit_atomic_swap(insn, types);
            }

            Opcode::AtomicCas => {
                self.emit_atomic_cas(insn, types);
            }

            Opcode::AtomicFetchAdd => {
                self.emit_atomic_fetch_add(insn, types);
            }

            Opcode::AtomicFetchSub => {
                self.emit_atomic_fetch_sub(insn, types);
            }

            Opcode::AtomicFetchAnd => {
                self.emit_atomic_fetch_and(insn, types);
            }

            Opcode::AtomicFetchOr => {
                self.emit_atomic_fetch_or(insn, types);
            }

            Opcode::AtomicFetchXor => {
                self.emit_atomic_fetch_xor(insn, types);
            }

            Opcode::Fence => {
                self.emit_fence(insn);
            }

            // Int128 decomposition ops (from mapping pass expansion)
            Opcode::Lo64 => self.emit_lo64(insn),
            Opcode::Hi64 => self.emit_hi64(insn),
            Opcode::Pair64 => self.emit_pair64(insn),
            Opcode::UMulHi => self.emit_umulhi(insn),

            // Legitimate no-ops that emit no instructions
            Opcode::Nop | Opcode::LifetimeEnd => {}

            // Must be lowered or eliminated before instruction selection
            Opcode::Phi
            | Opcode::PhiSource
            | Opcode::ConstantP
            | Opcode::ObjectSize(_)
            | Opcode::VaArgPackLen => {
                panic!(
                    "internal compiler error: unlowered opcode {:?} reached x86-64 codegen in `{}`",
                    insn.op, self.base.current_fn
                );
            }
        }
    }

    pub(super) fn get_location(&self, pseudo: PseudoId) -> Loc {
        self.locations.get(pseudo).unwrap_or_else(|| {
            panic!(
                "internal compiler error: missing register-allocation location for {pseudo:?} in `{}`",
                self.base.current_fn
            )
        })
    }

    fn emit_call(&mut self, insn: &Instruction, types: &TypeTable) {
        // Get function name (or placeholder for indirect calls)
        let func_name = if insn.extra().indirect_target.is_some() {
            "<indirect>".to_string()
        } else {
            match &insn.extra().func_name {
                Some(n) => n.clone(),
                None => return,
            }
        };

        let conv = insn.extra().abi_info.as_ref().map(|ai| ai.conv);
        if conv == Some(crate::abi::CallingConv::Win64) {
            self.emit_win64_call(insn, &func_name, types);
            return;
        }

        // Classify arguments into register vs stack
        let info = self.classify_call_args(insn, types);

        // Push stack arguments
        let stack_args = self.push_stack_args(insn, &info, types);

        // Save registers that would be clobbered by argument setup
        let saved_arg_regs = self.save_clobbered_arg_regs(insn, &info, types);

        // Set up register arguments
        let fp_arg_count = self.setup_register_args(insn, &info, &saved_arg_regs, types);

        // For variadic and unprototyped calls, set AL to number of XMM registers used
        // (System V AMD64 psABI 3.5.7).
        if insn.extra().variadic_arg_start.is_some() || insn.extra().unprototyped_call {
            self.set_variadic_fp_count(fp_arg_count);
        }

        // For an indirect call, load the function pointer into R11 *after*
        // the arguments are in place. R10 and R11 are the argument setup's
        // own scratch registers -- `save_clobbered_arg_regs` shuttles through
        // them and the complex-argument path addresses its value through R11 --
        // so a target parked there before the setup was overwritten, and the
        // `call *%r11` jumped into whatever the last argument had addressed.
        if let Some(func_addr) = insn.extra().indirect_target {
            self.emit_move(func_addr, Reg::R11, Bits::new(64));
        }

        // Emit the call instruction
        self.emit_call_instruction(insn, &func_name, stack_args);

        // Clean up stack
        self.cleanup_call_stack(stack_args);

        // Handle return value
        self.handle_call_return_value(insn, types);
    }

    /// Emit a select (ternary) instruction using CMOVcc (integers) or
    /// conditional branch (floats, since CMov only works on GP registers).
    fn emit_select(&mut self, insn: &Instruction, types: &TypeTable) {
        let Some(ops) = SelectOperands::of(insn, types) else {
            return;
        };
        let (then_val, else_val, size) = (ops.then_val, ops.else_val, ops.width);

        // Check if this is a floating-point select
        let is_fp = insn.typ().is_some_and(|t| types.is_float(t))
            || matches!(self.get_location(then_val), Loc::Xmm(_) | Loc::FImm(..))
            || matches!(self.get_location(else_val), Loc::Xmm(_) | Loc::FImm(..));

        if is_fp {
            let fmt = self.fp_format(insn.typ(), size, types);
            if fmt == FpFormat::X87Extended {
                self.emit_x87_select(ops);
            } else {
                self.emit_select_fp(ops, fmt);
            }
        } else {
            self.emit_select_int(ops);
        }
    }

    /// Emit FP select using conditional branch (CMov doesn't work on XMM regs).
    ///
    /// Uses XMM15 as scratch for the merged value. XMM15 is documented as
    /// codegen-reserved (see `XmmReg::allocatable` — it returns xmm0–xmm13,
    /// leaving xmm14 and xmm15 out of the allocator's palette specifically
    /// so codegen helpers like this one can use them without coordinating
    /// with the allocator. Using xmm0 here clobbers any live xmm0-allocated
    /// pseudo (chordal coloring may legitimately assign xmm0 to a pseudo
    /// whose interval doesn't cross a call) and is the classic
    /// silent-corruption case: the value-loss only manifests in
    /// downstream computations, often as infinite loops or wrong results.
    fn emit_select_fp(&mut self, ops: SelectOperands, size: FpFormat) {
        let SelectOperands {
            cond,
            then_val,
            else_val,
            target,
            ..
        } = ops;
        let dst_loc = self.get_location(target);

        // Load condition to R11. FP value computation (fneg, fadd, etc.)
        // may clobber GP registers like RAX for immediate loading. We must
        // reload the condition from its STACK slot, not trust the register.
        let cond_loc = self.get_location(cond);
        match &cond_loc {
            Loc::Imm(v) => {
                let val = if *v != 0 { then_val } else { else_val };
                self.emit_fp_move(val, XmmReg::Xmm15, size);
                self.emit_fp_move_from_xmm(XmmReg::Xmm15, &dst_loc, size);
                return;
            }
            _ => self.emit_condition_test(cond, Reg::R11),
        }

        // Branch: load else_val, skip over then_val load if condition is false
        let then_suffix = self.unique_label_counter;
        self.unique_label_counter += 1;
        let done_suffix = self.unique_label_counter;
        self.unique_label_counter += 1;
        let then_label = Label::internal("sel_then", then_suffix);
        let done_label = Label::internal("sel_done", done_suffix);
        self.push_lir(X86Inst::Jcc {
            cc: CondCode::Ne,
            target: then_label.clone(),
        });
        // Else branch: load else_val into the reserved scratch xmm15.
        self.emit_fp_move(else_val, XmmReg::Xmm15, size);
        self.push_lir(X86Inst::Jmp {
            target: done_label.clone(),
        });
        // Then branch: load then_val into xmm15.
        self.push_lir(X86Inst::Directive(Directive::BlockLabel(then_label)));
        self.emit_fp_move(then_val, XmmReg::Xmm15, size);
        // Done: move xmm15 → dst.
        self.push_lir(X86Inst::Directive(Directive::BlockLabel(done_label)));
        self.emit_fp_move_from_xmm(XmmReg::Xmm15, &dst_loc, size);
    }

    /// Emit a `long double` select: the chosen operand is `fldt`-loaded on
    /// either side of a branch and `fstpt`-stored once. An x87 value lives in
    /// memory and has no XMM form, so the XMM path's `movt` was no
    /// instruction at all: bash's `seq` builtin, `if (ret == -0.0) ret =
    /// 0.0;` if-converted, failed to assemble. `fldt` changes no flags, so
    /// the one test serves the branch.
    fn emit_x87_select(&mut self, ops: SelectOperands) {
        let SelectOperands {
            cond,
            then_val,
            else_val,
            target,
            ..
        } = ops;
        let dst = self.get_x87_mem_addr(target);
        if let Loc::Imm(v) = self.get_location(cond) {
            let src = self.get_x87_mem_addr(if v != 0 { then_val } else { else_val });
            self.push_lir(X86Inst::X87Load { addr: src });
            self.push_lir(X86Inst::X87Store { addr: dst });
            return;
        }
        self.emit_condition_test(cond, Reg::R11);
        let then_label = Label::internal("sel_then", self.unique_label_counter);
        let done_label = Label::internal("sel_done", self.unique_label_counter + 1);
        self.unique_label_counter += 2;
        self.push_lir(X86Inst::Jcc {
            cc: CondCode::Ne,
            target: then_label.clone(),
        });
        let else_addr = self.get_x87_mem_addr(else_val);
        self.push_lir(X86Inst::X87Load { addr: else_addr });
        self.push_lir(X86Inst::Jmp {
            target: done_label.clone(),
        });
        self.push_lir(X86Inst::Directive(Directive::BlockLabel(then_label)));
        let then_addr = self.get_x87_mem_addr(then_val);
        self.push_lir(X86Inst::X87Load { addr: then_addr });
        self.push_lir(X86Inst::Directive(Directive::BlockLabel(done_label)));
        self.push_lir(X86Inst::X87Store { addr: dst });
    }

    /// Emit integer select using CMOVcc
    fn emit_select_int(&mut self, ops: SelectOperands) {
        let SelectOperands {
            cond,
            then_val,
            else_val,
            target,
            width: size,
        } = ops;
        let op_size = OperandSize::from_bits(size);
        let dst_loc = self.get_location(target);
        let dst_reg = match &dst_loc {
            Loc::Reg(r) => *r,
            _ => Reg::R10, // Use scratch register R10
        };

        // Move else value into destination first (default if condition is false)
        self.emit_move(else_val, dst_reg, size);

        // Test condition
        let cond_loc = self.get_location(cond);
        match &cond_loc {
            Loc::Imm(v) => {
                if *v != 0 {
                    self.emit_move(then_val, dst_reg, size);
                    if !matches!(&dst_loc, Loc::Reg(r) if *r == dst_reg) {
                        self.emit_move_to_loc(dst_reg, &dst_loc, size);
                    }
                    return;
                }
                if !matches!(&dst_loc, Loc::Reg(r) if *r == dst_reg) {
                    self.emit_move_to_loc(dst_reg, &dst_loc, size);
                }
                return;
            }
            _ => self.emit_condition_test(cond, Reg::R11),
        }

        let then_reg = if dst_reg == Reg::R10 {
            Reg::R11
        } else {
            Reg::R10
        };
        self.emit_move(then_val, then_reg, size);
        self.push_lir(X86Inst::CMov {
            cc: CondCode::Ne,
            size: op_size,
            src: GpOperand::Reg(then_reg),
            dst: dst_reg,
        });

        if !matches!(&dst_loc, Loc::Reg(r) if *r == dst_reg) {
            self.emit_move_to_loc(dst_reg, &dst_loc, size);
        }
    }

    // Inline Assembly Support

    // Atomic Operations (C11 _Atomic support)
}

// AsmOperandFormatter trait implementation

impl crate::arch::AsmOperandFormatter for X86_64CodeGen {
    type Reg = Reg;

    /// gcc's x86 operand modifiers, those real code uses: the register widths
    /// `b`/`w`/`k`/`q` and the high byte `h`; `c`, `P` and `p`, a constant or
    /// symbol without its `$`; `a`, an operand as an address; `V`, a register
    /// without its `%`; `z`, the instruction suffix for the operand's size
    /// (`mov%z0`); and `x`/`t`/`g`, a vector register named as its XMM, YMM
    /// or ZMM form. A width or `P` leaves anything that is not a general
    /// register as a bare `%0` prints it, as gcc does.
    fn format_operand(
        &self,
        slot: &AsmOperandSlot<Reg>,
        modifier: Option<char>,
    ) -> Result<String, AsmModifierError> {
        use AsmOperandValue as V;
        Ok(match (modifier, &slot.value) {
            (Some(m @ ('b' | 'w' | 'k' | 'q')), V::Reg(r)) => {
                format!("%{}", self.sized_reg_name(*r, m))
            }
            (Some('h'), V::Reg(r)) => match r {
                Reg::Rax => "%ah".to_string(),
                Reg::Rbx => "%bh".to_string(),
                Reg::Rcx => "%ch".to_string(),
                Reg::Rdx => "%dh".to_string(),
                // No high byte: left for the assembler to reject, as gcc
                // rejects it.
                _ => format!("%{}h", self.reg_name_64(*r)),
            },
            (Some('P' | 'p'), V::Int(v)) => v.to_string(),
            (Some('P' | 'p'), V::Symbol(sym)) => sym.clone(),
            (Some('z'), _) => match slot.size.get() {
                8 => "b",
                16 => "w",
                32 => "l",
                64 => "q",
                _ => return Err(AsmModifierError::Inapplicable),
            }
            .to_string(),
            (Some(m @ ('x' | 't' | 'g')), V::RegName(text)) => {
                let width = match m {
                    'x' => "xmm",
                    't' => "ymm",
                    _ => "zmm",
                };
                match ["%xmm", "%ymm", "%zmm"]
                    .iter()
                    .find_map(|prefix| text.strip_prefix(prefix))
                {
                    Some(number) => format!("%{width}{number}"),
                    None => return Err(AsmModifierError::Inapplicable),
                }
            }
            (Some('x' | 't' | 'g'), _) => return Err(AsmModifierError::Inapplicable),
            (Some('a'), V::Reg(r)) => format!("(%{})", self.reg_name_64(*r)),
            (Some('a'), V::Int(v)) => v.to_string(),
            (Some('a'), V::Symbol(sym)) => format!("{sym}(%rip)"),
            (Some('V'), V::Reg(r)) => self.asm_default_reg(*r, slot.size),
            (Some('a'), _) | (Some('V'), V::RegName(_)) => {
                return Err(AsmModifierError::Inapplicable)
            }
            (None | Some('b' | 'w' | 'k' | 'q' | 'h' | 'P' | 'p' | 'V'), value) => match value {
                V::Reg(r) => format!("%{}", self.asm_default_reg(*r, slot.size)),
                V::RegName(text) | V::Mem(text) => text.clone(),
                V::Int(v) => format!("${v}"),
                V::Float(v, bits) => format!("${}", v.to_bits_at_width(*bits)),
                V::Symbol(sym) => format!("${sym}"),
                V::Flag => return Err(AsmModifierError::Inapplicable),
            },
            _ => return Err(AsmModifierError::Unsupported),
        })
    }

    fn asm_dialects(&self) -> bool {
        crate::arch::asm_dialects(self.base.target.arch)
    }
}

impl X86_64CodeGen {
    /// A general register at the operand's width, without the `%`.
    fn asm_default_reg(&self, reg: Reg, size_bits: Bits) -> String {
        let size_mod = match size_bits.get() {
            8 => 'b',
            16 => 'w',
            64 => 'q',
            _ => 'k', // 32-bit default
        };
        self.sized_reg_name(reg, size_mod).to_string()
    }
}

// CodeGenerator trait implementation

impl X86_64CodeGen {
    /// The retpoline thunks the unit's code branches through and must
    /// define itself, under `-mindirect-branch=thunk` and
    /// `-mfunction-return=thunk`: one comdat section each, which the
    /// linker keeps one copy of, as gcc writes them.
    fn emit_retpoline_thunks(&mut self) {
        use crate::machine::Thunk;
        let mut regs: Vec<Reg> = Vec::new();
        let mut returns = false;
        for inst in &self.base.lir_buffer {
            let reg = match inst {
                X86Inst::CallIndirect { reg, via, .. } | X86Inst::JmpIndirect { reg, via }
                    if *via == Thunk::Thunk =>
                {
                    Some(*reg)
                }
                X86Inst::CallGot { via, .. } if *via == Thunk::Thunk => Some(Reg::R11),
                X86Inst::Ret { via } => {
                    returns |= *via == Thunk::Thunk;
                    None
                }
                _ => None,
            };
            if let Some(reg) = reg.filter(|r| !regs.contains(r)) {
                regs.push(reg);
            }
        }
        regs.sort_by_key(|r| r.name64());
        let mut text: String = regs
            .into_iter()
            .map(|reg| super::lir::retpoline_thunk_definition(Some(reg)))
            .collect();
        if returns {
            text.push_str(&super::lir::retpoline_thunk_definition(None));
        }
        if !text.is_empty() {
            self.base.push_directive(Directive::RetpolineThunks(text));
        }
    }
}

impl crate::arch::codegen::UnitBackend<X86Inst> for X86_64CodeGen {
    fn base(&self) -> &CodeGenBase<X86Inst> {
        &self.base
    }

    fn base_mut(&mut self) -> &mut CodeGenBase<X86Inst> {
        &mut self.base
    }

    fn pic_mode(&self) -> bool {
        self.pic_mode
    }

    fn prepare_unit(&mut self, module: &Module, _types: &TypeTable) {
        self.extern_symbols = module.extern_symbols.clone();
        self.global_registers = module
            .global_registers
            .iter()
            .filter_map(|r| r.x86_64())
            .collect();
        self.tls_symbols = self.base.tls_models.keys().cloned().collect();
    }

    fn wants_branch_target(&self, _func: &crate::ir::Function) -> bool {
        self.base.cf_protection.branch
    }

    fn emit_header(&mut self) {
        X86_64CodeGen::emit_header(self);
    }

    fn emit_global(&mut self, global: &crate::ir::GlobalDef, types: &TypeTable) {
        X86_64CodeGen::emit_global(self, global, types);
    }

    fn emit_function(&mut self, func: &crate::ir::Function, types: &TypeTable) {
        X86_64CodeGen::emit_function(self, func, types);
    }

    fn emit_constant_pools(&mut self) {
        if !self.ld_constants.is_empty() {
            self.emit_ld_constants();
        }
        if !self.quad_constants.is_empty() {
            self.emit_quad_constants();
        }
        if !self.double_constants.is_empty() {
            self.emit_double_constants();
        }
    }

    fn emit_unit_trailer(&mut self) {
        self.emit_retpoline_thunks();
    }

    fn feature_bits(&self) -> Option<u32> {
        self.base.cf_protection.feature_bits()
    }
}

impl CodeGenerator for X86_64CodeGen {
    fn generate(
        &mut self,
        module: &Module,
        types: &TypeTable,
        strings: &crate::strings::StringTable,
    ) -> String {
        crate::arch::codegen::generate_unit(self, module, types, strings)
    }

    fn stack_usage(&self) -> &[crate::arch::stack_usage::StackUsage] {
        &self.base.stack_usage
    }
}
