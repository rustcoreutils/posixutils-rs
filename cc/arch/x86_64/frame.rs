//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// x86-64 function entry and exit: prologue, epilogue, frame layout,
// incoming-argument marshalling and return-value lowering
//

use crate::abi::{complex_fp_info, complex_sse_regs};
use crate::abi::{get_abi, ArgClass, RegClass};
use crate::arch::codegen::is_variadic_function;
use crate::arch::lir::{
    plan_pair_move, CondCode, Directive, FpFormat, Label, OperandSize, PairMove, Symbol,
};
use crate::arch::x86_64::codegen::X86_64CodeGen;
use crate::arch::x86_64::lir::{GpOperand, MemAddr, ShiftCount, X86Inst, XmmOperand};
use crate::arch::x86_64::regalloc::{FrameBase, Loc, Reg, RegAlloc, XmmReg};
use crate::ir::{Function, Instruction, PseudoId, PseudoKind};
use crate::types::{TypeId, TypeKind, TypeTable};
use crate::units::{Bits, ByteSize};
use std::collections::HashSet;

/// Complete layout of an x86-64 function's stack frame, owned by one value
/// (mirroring AArch64's `FrameLayout::of`).
///
/// Regions from `%rbp` downwards:
/// - `[rbp - gp_saves_bytes .. rbp)`: pushed callee-saved GP registers
/// - `[rbp - locals_top_from_rbp .. rbp - gp_saves_padded)`: Win64 saved XMMs
/// - Locals & spill slots: slot indices `1..=locals_bytes`
/// - SysV variadic register save area (176B): slot indices
///   `(locals_bytes + 1)..=(locals_bytes + va_area_bytes)`
///
/// Every address in the frame (`stack_mem`, Win64 XMM saves/restores, SysV
/// variadic register save area, `-fstack-usage`, and `__builtin_longjmp` base
/// latch) is derived from this single struct so no two regions can silently
/// overlap.
#[derive(Debug, Clone, Copy)]
pub(super) struct FrameLayout {
    pub gp_saves_padded: i64,
    pub win64_xmm_area: i64,
    pub locals_top_from_rbp: i64,
    pub pushed_bytes: i64,
    /// Slot index for the bottom of the SysV variadic save area (in `slot_addr`
    /// coordinates), or `0` when the function has no SysV variadic save area.
    pub va_area_slot: i64,
    /// Immediate for `subq $alloc_size, %rsp` in the prologue (also the base
    /// offset for over-aligned frames: `[base + alloc_size - slot]`).
    pub alloc_size: i64,
    pub frame_base: FrameBase,
}

impl Default for FrameLayout {
    fn default() -> Self {
        Self::of(0, 0, 0, 0, FrameBase::Rbp)
    }
}

impl FrameLayout {
    pub fn of(
        gp_saves: usize,
        win64_xmm_saves: usize,
        locals: i64,
        va_area: i64,
        frame_base: FrameBase,
    ) -> Self {
        let gp_saves_bytes = gp_saves as i64 * 8;
        let gp_saves_padded = (gp_saves_bytes + 15) & !15;
        let win64_xmm_area = if win64_xmm_saves == 0 {
            0
        } else {
            (gp_saves_padded - gp_saves_bytes) + 16 * win64_xmm_saves as i64
        };
        let locals_top_from_rbp = gp_saves_padded + 16 * win64_xmm_saves as i64;
        let pushed_bytes = gp_saves_bytes + win64_xmm_area;
        let va_area_slot = if va_area > 0 { locals + va_area } else { 0 };

        let total_stack = locals + locals_top_from_rbp + va_area;
        let aligned_stack = (total_stack + 15) & !15;
        let raw_alloc = aligned_stack - pushed_bytes;
        let alloc_size = match frame_base {
            FrameBase::Aligned { align, .. } => {
                let a = i64::from(align);
                (raw_alloc + a - 1) & !(a - 1)
            }
            FrameBase::Rbp => raw_alloc,
        };
        // Disjointness invariant: the allocated area below `pushed_bytes`
        // covers all locals and the variadic register save area.
        debug_assert!(
            pushed_bytes + alloc_size >= locals_top_from_rbp + locals + va_area,
            "x86-64 frame regions overlap"
        );
        Self {
            gp_saves_padded,
            win64_xmm_area,
            locals_top_from_rbp,
            pushed_bytes,
            va_area_slot,
            alloc_size,
            frame_base,
        }
    }

    /// Address of local/spill slot index `slot` (1-based downward index).
    pub fn slot_addr(&self, slot: i64) -> MemAddr {
        match self.frame_base {
            FrameBase::Aligned { reg, .. } => MemAddr::BaseOffset {
                base: reg,
                offset: self.alloc_size - slot,
            },
            FrameBase::Rbp => MemAddr::BaseOffset {
                base: Reg::Rbp,
                offset: -(slot + self.locals_top_from_rbp),
            },
        }
    }

    /// `%rbp` displacement of the `k`th Win64 saved XMM register (16B aligned).
    pub fn win64_xmm_slot(&self, k: usize) -> i64 {
        -(self.gp_saves_padded + 16 * (k as i64 + 1))
    }

    /// `%rbp` displacement of `%rsp` immediately after `subq $alloc_size, %rsp`
    /// (for re-establishing an over-aligned base register after `longjmp`).
    pub fn latch_from_rbp_offset(&self) -> i64 {
        -(self.pushed_bytes + self.alloc_size)
    }

    /// Total frame bytes reported by `-fstack-usage` (matching gcc).
    pub fn prologue_bytes(&self, incoming_align: i32) -> i64 {
        let below_rbp = self.pushed_bytes + self.alloc_size;
        let realign = match self.frame_base {
            FrameBase::Aligned { align, .. } => {
                let entry = i64::from(incoming_align);
                let known = 1i64 << (below_rbp | entry).trailing_zeros();
                i64::from(align) - known
            }
            FrameBase::Rbp => 0,
        };
        16 + below_rbp + realign.max(0)
    }
}

impl X86_64CodeGen {
    /// Store a register-passed aggregate or complex-integer parameter into its
    /// local slot using the exact register pieces computed by [`CallLayout`].
    fn store_pieces_to_local(
        &mut self,
        func: &Function,
        param_idx: usize,
        pieces: &[crate::abi::RegPiece],
    ) {
        let param_name = &func.params[param_idx].0;
        let Some(local) = func.locals.get(param_name) else {
            return;
        };
        let Some(&Loc::Stack(offset)) = self.locations.get_ref(local.sym) else {
            return;
        };
        let int_arg_regs = Reg::arg_regs();
        let fp_arg_regs = XmmReg::arg_regs();
        for piece in pieces {
            let bytes = ByteSize::new(u64::from(piece.bytes));
            if bytes.is_zero() {
                continue;
            }
            let at = i64::from(piece.byte_offset);
            match piece.reg {
                crate::abi::ArgReg::Fp(r) => {
                    self.store_sse_bytes_to_local(fp_arg_regs[r as usize], offset, at, bytes);
                }
                crate::abi::ArgReg::Gp(r) => {
                    self.store_reg_bytes_to_local(int_arg_regs[r as usize], offset, at, bytes);
                }
            }
        }
    }

    /// Store the low `bytes` bytes of `src` into the local at `local`,
    /// starting at the object's byte `at`, writing nothing past them.
    ///
    /// An eightbyte of a composite parameter arrives in a whole register, but
    /// the last eightbyte of one that is not a multiple of eight holds fewer
    /// bytes than the register does: `struct { int a, b, c; }` is twelve, and
    /// storing the second register's eight wrote four bytes past a local that
    /// `grow_frame` rounds up only to the type's own alignment -- four here.
    ///
    /// The pieces are `block_chunks`'s, so the rule is stated once, and the
    /// value is shifted down as each leaves. The shifting is done in R10 --
    /// this file's scratch -- so the incoming argument register survives; a
    /// natural width needs no shift and stores straight out of it.
    fn store_reg_bytes_to_local(&mut self, src: Reg, local: i64, at: i64, bytes: ByteSize) {
        let mut shifted = 0;
        for (off, chunk) in crate::ir::memexpand::block_chunks(bytes) {
            if off != 0 {
                if shifted == 0 && src != Reg::R10 {
                    self.push_lir(X86Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Reg(src),
                        dst: GpOperand::Reg(Reg::R10),
                    });
                }
                self.push_lir(X86Inst::Shr {
                    size: OperandSize::B64,
                    count: ShiftCount::Imm(((off - shifted) * 8) as u8),
                    dst: Reg::R10,
                });
                shifted = off;
            }
            let from = if off == 0 { src } else { Reg::R10 };
            let addr = self.stack_field(local, at + off);
            self.push_lir(X86Inst::Mov {
                size: OperandSize::from_bits(chunk.bits()),
                src: GpOperand::Reg(from),
                dst: GpOperand::Mem(addr),
            });
        }
    }

    /// Store the low `bytes` bytes of the SSE register `src` into the local at
    /// `local`, starting at the object's byte `at`.
    ///
    /// 2, 4, 8 and 16 bytes are one floating-point store. Any other width is
    /// moved into a general register and stored from there, because there is
    /// no SSE store of it: the second eightbyte of
    /// `struct { float a, b, c; _Float16 d; }` is six bytes, and all of SSE
    /// class.
    fn store_sse_bytes_to_local(&mut self, src: XmmReg, local: i64, at: i64, bytes: ByteSize) {
        if let Some(size) = FpFormat::exact_sse_store(bytes) {
            let addr = self.stack_field(local, at);
            self.push_lir(X86Inst::MovFp {
                size,
                src: XmmOperand::Reg(src),
                dst: XmmOperand::Mem(addr),
            });
            return;
        }
        self.push_lir(X86Inst::MovXmmGp {
            size: OperandSize::B64,
            src,
            dst: Reg::R10,
        });
        self.store_reg_bytes_to_local(Reg::R10, local, at, bytes);
    }

    /// Copy a spilled parameter of `bytes` bytes out of the incoming argument
    /// area into the local the body reads.
    ///
    /// Both sides move `block_chunks`'s widths. Stepping eight regardless --
    /// which this did -- wrote four bytes past a twelve-byte local, whose slot
    /// is rounded up only to the type's own alignment; the incoming area is
    /// eightbyte-granular so the *read* was safe, but the read is what the
    /// store's width came from.
    fn copy_incoming_arg_to_local(
        &mut self,
        func: &crate::ir::Function,
        param_name: &str,
        arg_pseudo: crate::ir::PseudoId,
        bytes: ByteSize,
    ) {
        let Some(Loc::IncomingArg(src_offset)) = self.locations.get(arg_pseudo) else {
            return;
        };
        let Some(local) = func.locals.get(param_name) else {
            return;
        };
        let Some(Loc::Stack(dst_offset)) = self.locations.get_ref(local.sym) else {
            return;
        };
        let dst_offset = *dst_offset;
        for (at, chunk) in crate::ir::memexpand::block_chunks(bytes) {
            let size = OperandSize::from_bits(chunk.bits());
            self.push_lir(X86Inst::Mov {
                size,
                src: GpOperand::Mem(MemAddr::BaseOffset {
                    base: Reg::Rbp,
                    offset: src_offset + at,
                }),
                dst: GpOperand::Reg(Reg::R10),
            });
            // Locals grow downward from `dst_offset`, so later bytes sit at a
            // smaller offset — the same convention `stack_field` encodes.
            let addr = self.stack_field(dst_offset, at);
            self.push_lir(X86Inst::Mov {
                size,
                src: GpOperand::Reg(Reg::R10),
                dst: GpOperand::Mem(addr),
            });
        }
    }

    pub(super) fn emit_function(&mut self, func: &Function, types: &TypeTable) {
        // Save current function name for unique label generation
        self.base.current_fn = func.name.clone();
        self.base.func_pos = crate::arch::func_pos(func);
        self.base.isa = func.isa;
        self.base.fn_shape = self.base.shape_of(func);

        // Check if this function uses varargs
        let is_variadic = is_variadic_function(func);

        let called = self.base.called_thread_locals();
        if !called.is_empty() {
            crate::arch::codegen::check_tls_reached_only_by_address(
                func,
                &called,
                self.base.func_pos,
            );
        }

        // Register allocation
        let guarded = crate::arch::stack_protect::protects(
            func,
            types,
            self.base.stack_protector,
            self.base.optimizing,
        );
        let mut alloc = RegAlloc::new()
            .with_global_registers(&self.global_registers)
            .with_incoming_stack_align(self.base.target.x86.incoming_stack_align())
            .with_tls_access(self.base.tls_call_access())
            .with_stack_guard(guarded);
        self.locations = alloc.allocate(func, types);
        self.asm_free_regs = alloc.asm_free_regs().clone();
        self.insn_pos = 0;
        self.stack_guard = alloc.stack_guard_slot();
        self.int128_pseudos = alloc.int128_pseudos().clone();
        self.pseudos = crate::arch::codegen::PseudoTable::new(&func.pseudos);

        self.sym_slots = crate::arch::codegen::sym_slots(func, types);
        self.base.value_widths = crate::arch::codegen::ValueWidths::of(func, types);

        let stack_size = alloc.stack_size();
        self.func_conv = func.conv;
        let win64 = func.conv == crate::abi::CallingConv::Win64;
        self.win64_xmm_saves = alloc.win64_xmm_saves().to_vec();
        self.incoming_pointers = Self::incoming_pointers(func, types);
        self.callee_saved_regs = alloc.callee_saved_used().to_vec();
        if func.saves_all_registers {
            self.callee_saved_regs
                .extend(Self::call_clobbered_to_preserve(func, types));
        }
        self.max_local_align = alloc.max_local_align();
        self.frame_base = alloc.frame_base();
        self.far_scratch = alloc.far_scratch();
        self.x87_scratch = alloc.x87_scratch();
        self.x87_control_words = alloc.x87_control_words();
        // Reset per-function frame fields before emitting the prologue so
        // values from a previous function can never leak.
        self.named_gp_regs = 0;
        self.named_fp_regs = 0;
        self.named_incoming_end = 16;

        // For SysV variadic functions, reserve the 176-byte register save area
        // (6 GP regs * 8B + 8 XMM regs * 16B). Win64 homes register args into
        // the caller's shadow space instead.
        let sysv_variadic = is_variadic && !win64;
        let reg_save_area_size: i64 = if sysv_variadic { 176 } else { 0 };
        self.frame_layout = FrameLayout::of(
            self.callee_saved_regs.len(),
            self.win64_xmm_saves.len(),
            stack_size,
            reg_save_area_size,
            self.frame_base,
        );

        // Emit function header (directives, label, CFI start)
        let first = self.base.lir_buffer.len();
        let x86 = &self.base.target.x86;
        self.current_indirect_branch = func.branches.indirect.unwrap_or(x86.indirect_branch);
        self.current_function_return = func.branches.ret.unwrap_or(x86.function_return);
        self.base
            .emit_function_header(func, 0, false, self.pic_mode);

        // Emit prologue (push rbp, callee-saved regs, allocate stack)
        let homes = if win64 {
            crate::arch::x86_64::win64::homed_positions(func, types, is_variadic)
        } else {
            Vec::new()
        };
        self.base.branch_targets.enter(&func.name);
        if self.base.branch_targets.entry(&func.name) {
            self.push_lir(X86Inst::Endbr64);
        }
        for directive in self.base.patchable_entry(func, false) {
            self.push_lir(X86Inst::Directive(directive));
        }
        self.emit_profile_call(func, true);
        self.base.frameless = !win64
            && !is_variadic
            && !guarded
            && self.profiling.is_none()
            && !self.base.fn_shape.zero_regs.on
            && self.current_function_return == crate::machine::Thunk::Keep
            && stack_size == 0
            && self.callee_saved_regs.is_empty()
            && matches!(self.frame_base, FrameBase::Rbp)
            && self.base.register_leaf(func, types);
        if !self.base.frameless {
            self.emit_prologue(&homes);
        }
        self.emit_profile_call(func, false);
        self.base.check_frame_size(stack_size + reg_save_area_size);
        let frame_bytes = self
            .frame_layout
            .prologue_bytes(self.base.target.x86.incoming_stack_align());
        self.emit_stack_guard_set();

        // Store spilled arguments before any calls can clobber them
        self.store_spilled_args(&alloc);

        // For variadic functions, save argument registers to the register save area
        if sysv_variadic {
            self.emit_variadic_save_area();
        }

        // Move arguments from registers to their allocated stack locations.
        // An `ms_abi` function's are in memory already: the prologue homed
        // them.
        if !win64 {
            self.store_args_to_stack(func, types, &alloc);
        }

        // What `va_start` will need. Taken from the allocator, which is the
        // only place that applies the full psABI argument dispatch; a second
        // tally here drifted from it and put `overflow_arg_area` inside the
        // named arguments whenever one of them was X87 or MEMORY class.
        if is_variadic {
            self.named_gp_regs = alloc.named_gp_regs();
            self.named_fp_regs = alloc.named_fp_regs();
            self.named_incoming_end = alloc.named_incoming_end();
        }

        // Emit basic blocks
        let single_use = crate::arch::codegen::single_use_pseudos(func);
        for block in &func.blocks {
            self.emit_block(block, types, &single_use);
        }
        self.base
            .record_stack_usage(func, if self.base.frameless { 8 } else { frame_bytes });

        // CFI: End procedure
        if self.base.cfi.emitted() {
            self.push_lir(X86Inst::Directive(Directive::CfiEndProc));
        }
        self.base.eh_end_function();

        // The label `DW_AT_high_pc` names, before `.size` so it marks the end
        // of the code rather than a point after the directive.
        if self.base.emit_debug {
            let end = format!(".L.func_end.{}", self.base.current_fn);
            self.push_lir(X86Inst::Directive(Directive::local_label(&end)));
            self.collect_fn_die(func, types, end);
        }

        // `.size f, .-f`: without it the symbol records st_size = 0 and a
        // debugger cannot tell which function owns an address inside it.
        let sym = self.base.global_sym(&func.name);
        self.push_lir(X86Inst::Directive(Directive::SizeToHere { sym }));
        self.fill_cleared_regs(func, types, first);
    }

    /// Record what `-g` has to say about this function via shared `dwarf::collect_fn_die`.
    fn collect_fn_die(&mut self, func: &Function, types: &TypeTable, end_label: String) {
        let locations = &self.locations;
        let layout = self.frame_layout;
        crate::arch::dwarf::collect_fn_die(&mut self.base, func, types, end_label, |sym| {
            match locations.get_ref(sym) {
                Some(Loc::Stack(off)) => match layout.slot_addr(*off) {
                    MemAddr::BaseOffset { base, offset } => Some(crate::arch::dwarf::VarLocation {
                        reg: base.dwarf_number(),
                        offset,
                    }),
                    _ => None,
                },
                _ => None,
            }
        });
    }

    /// The call-clobbered general registers a `no_caller_saved_registers`
    /// function saves and restores besides the callee-saved ones it uses:
    /// every one but those its value is returned in -- `%rax`, and `%rdx`
    /// too for a value of two eightbytes. Every one, not only those its own
    /// code names, as what it calls may change any of them; gcc 13 saves
    /// only those, which preserves the same registers.
    fn call_clobbered_to_preserve(func: &Function, types: &TypeTable) -> Vec<Reg> {
        let returned = if types.kind(func.return_type) == crate::types::TypeKind::Void {
            &[][..]
        } else if (ByteSize::new(9)..=ByteSize::new(16))
            .contains(&types.byte_size(func.return_type))
        {
            &[Reg::Rax, Reg::Rdx][..]
        } else {
            &[Reg::Rax][..]
        };
        // System V lets a callee change these too; Microsoft x64 does not.
        let argument_regs = match func.conv {
            crate::abi::CallingConv::Win64 => &[][..],
            crate::abi::CallingConv::C => &[Reg::Rsi, Reg::Rdi][..],
        };
        [
            Reg::Rax,
            Reg::Rcx,
            Reg::Rdx,
            Reg::R8,
            Reg::R9,
            Reg::R10,
            Reg::R11,
        ]
        .iter()
        .chain(argument_regs)
        .filter(|r| !returned.contains(r))
        .copied()
        .collect()
    }

    /// The `Arg` pseudos whose parameter is a pointer; see
    /// [`X86_64CodeGen::incoming_pointers`].
    fn incoming_pointers(func: &Function, types: &TypeTable) -> HashSet<PseudoId> {
        let args = func.arg_types();
        func.pseudos
            .iter()
            .filter(|p| match p.kind {
                PseudoKind::Arg(n) => args
                    .of(n)
                    .is_some_and(|t| types.kind(t) == TypeKind::Pointer),
                _ => false,
            })
            .map(|p| p.id)
            .collect()
    }

    /// Push a CFI rule, when unwind tables are on.
    ///
    /// The rules are what lets anything walk out of the function --
    /// `backtrace()`, a debugger, a profiler, the C++ runtime -- so they come
    /// with `.cfi_startproc`, as gcc's `-fasynchronous-unwind-tables` does,
    /// not with `-g`. Each follows the instruction that makes it true, so the
    /// CFA and every saved register are described at every instruction.
    pub(super) fn push_cfi(&mut self, rule: Directive) {
        if self.base.cfi.emitted() {
            self.push_lir(X86Inst::Directive(rule));
        }
    }

    /// Emit function prologue: push rbp, save callee-saved registers, allocate stack.
    ///
    /// `homes` are the register positions an `ms_abi` function spills to its
    /// shadow area, first of all. All frame sizes come from `self.frame_layout`.
    fn emit_prologue(&mut self, homes: &[(usize, crate::arch::x86_64::win64::PositionReg)]) {
        let bp = Reg::bp();
        let sp = Reg::sp();

        // Push frame pointer
        self.push_lir(X86Inst::Push {
            src: GpOperand::Reg(bp),
        });
        // After pushq %rbp: CFA is now at %rsp+16, and %rbp is saved at CFA-16
        self.push_cfi(Directive::CfiDefCfaOffset(16));
        self.push_cfi(Directive::cfi_offset("%rbp", -16));

        // Set up frame pointer
        self.push_lir(X86Inst::Mov {
            size: OperandSize::B64,
            src: GpOperand::Reg(sp),
            dst: GpOperand::Reg(bp),
        });
        // After movq %rsp, %rbp: CFA is now tracked by %rbp+16
        self.push_cfi(Directive::cfi_def_cfa_register("%rbp"));
        self.emit_win64_homing(homes);

        // Save callee-saved registers
        let mut cfi_offset = -24i64; // First callee-saved is at -24 (after rbp at -16)
        for reg in &self.callee_saved_regs.clone() {
            self.push_lir(X86Inst::Push {
                src: GpOperand::Reg(*reg),
            });
            self.push_cfi(Directive::cfi_offset(reg.name64(), cfi_offset));
            cfi_offset -= 8;
        }
        self.emit_win64_xmm_saves();

        let alloc_size = self.frame_layout.alloc_size;
        let probing = self.base.stack_clash.is_some();
        if let (true, FrameBase::Aligned { align, .. }) = (probing, self.frame_base) {
            self.emit_probed_realignment(align);
        }
        self.emit_frame_allocation(alloc_size);

        if let FrameBase::Aligned { reg, align } = self.frame_base {
            if !probing {
                self.push_lir(X86Inst::And {
                    size: OperandSize::B64,
                    src: GpOperand::Imm(-(align as i64)),
                    dst: Reg::Rsp,
                });
            }
            self.push_lir(X86Inst::Mov {
                size: OperandSize::B64,
                src: GpOperand::Reg(Reg::Rsp),
                dst: GpOperand::Reg(reg),
            });
        }
    }

    /// Re-establish an over-aligned frame's base register from `%rbp` alone,
    /// where a `__builtin_longjmp` resumes and nothing but `%rbp` and `%rsp`
    /// is restored.
    pub(super) fn emit_frame_base_latch_from_rbp(&mut self) {
        let FrameBase::Aligned { reg, align } = self.frame_base else {
            return;
        };
        self.push_lir(X86Inst::Lea {
            addr: MemAddr::BaseOffset {
                base: Reg::Rbp,
                offset: self.frame_layout.latch_from_rbp_offset(),
            },
            dst: reg,
        });
        self.push_lir(X86Inst::And {
            size: OperandSize::B64,
            src: GpOperand::Imm(-(align as i64)),
            dst: reg,
        });
    }

    /// Emit stores for arguments spilled from caller-saved registers to stack
    fn store_spilled_args(&mut self, alloc: &RegAlloc) {
        for spilled in alloc.spilled_args() {
            self.push_lir(X86Inst::Mov {
                size: OperandSize::B64,
                src: GpOperand::Reg(spilled.from_reg),
                dst: GpOperand::Mem(self.stack_mem(spilled.to_stack_offset)),
            });
        }
        // Spill XMM function parameters to stack
        for spilled in alloc.spilled_xmm_args() {
            self.push_lir(X86Inst::MovFp {
                size: spilled.size,
                src: XmmOperand::Reg(spilled.from_xmm),
                dst: XmmOperand::Mem(self.stack_mem(spilled.to_stack_offset)),
            });
        }
    }

    /// Save argument registers to the register save area for variadic functions
    fn emit_variadic_save_area(&mut self) {
        let va_slot = self.frame_layout.va_area_slot;
        // AMD64 ABI: rdi at offset 0, rsi at offset 8, rdx at offset 16, etc.
        let int_arg_regs = Reg::arg_regs();
        for (i, reg) in int_arg_regs.iter().enumerate() {
            let addr = self.stack_field(va_slot, i as i64 * 8);
            self.push_lir(X86Inst::Mov {
                size: OperandSize::B64,
                src: GpOperand::Reg(*reg),
                dst: GpOperand::Mem(addr),
            });
        }

        // Without SSE there is no XMM register to save, nor may one be
        // touched: gcc's `-mno-sse` prologue saves the general registers
        // alone, and `va_arg` of a floating type is refused (`fp_regs`).
        if !self.base.isa.has_sse() {
            return;
        }
        // Save XMM0-XMM7 at offsets 48-175 from register save area base
        // AMD64 ABI: XMM regs start at offset 48 from reg_save_area base
        // Each XMM slot is 16 bytes (128-bit aligned)
        let xmm_arg_regs = XmmReg::arg_regs();
        for (i, xmm) in xmm_arg_regs.iter().enumerate() {
            let addr = self.stack_field(va_slot, 48 + i as i64 * 16);
            self.push_lir(X86Inst::MovFp {
                // The whole register, not its low double. The slot is sixteen
                // bytes and the ABI says the register is saved into it; an
                // eight-byte store leaves the upper half of every slot
                // untouched, which `va_arg` then reads back as whatever the
                // frame happened to hold. A `double` never noticed, and
                // neither did a struct of two doubles -- those arrive in two
                // registers, so each one's low half is all there is. A lone
                // `__float128` is SSE+SSEUP: one register carrying all sixteen
                // bytes, and it came back with its top half missing.
                size: FpFormat::Binary128,
                src: XmmOperand::Reg(*xmm),
                dst: XmmOperand::Mem(addr),
            });
        }
    }

    /// Move arguments from registers (or incoming stack slots) to their
    /// allocated local stack slots, driven directly by [`crate::abi::CallLayout`].
    fn store_args_to_stack(&mut self, func: &Function, types: &TypeTable, alloc: &RegAlloc) {
        use crate::abi::{ArgLoc, ArgReg, CallLayout};

        let int_arg_regs = Reg::arg_regs();
        let fp_arg_regs = XmmReg::arg_regs();

        // Track which pseudos were already spilled via spill_args_across_calls
        // to avoid double-storing them here.
        let spilled_pseudos: HashSet<PseudoId> = alloc
            .spilled_args()
            .iter()
            .map(|s| s.pseudo)
            .chain(alloc.spilled_xmm_args().iter().map(|s| s.pseudo))
            .collect();

        let args = func.arg_types();
        let arg_pseudos = func.arg_pseudos();
        let param_types: Vec<TypeId> = func.params.iter().map(|(_, typ)| *typ).collect();
        let layout = CallLayout::sysv_amd64(
            &param_types,
            func.return_type,
            args.sret.is_some(),
            types,
            &self.base.target,
            self.base.func_pos,
        );

        for (i, ((param_name, typ), loc)) in func.params.iter().zip(&layout.args).enumerate() {
            if matches!(loc, ArgLoc::Ignored) {
                continue;
            }
            let Some(pseudo) = arg_pseudos.get(&args.arg_of_param(i)) else {
                continue;
            };
            if spilled_pseudos.contains(&pseudo.id) {
                continue;
            }

            let type_size = types.byte_size(*typ);
            let is_complex = types.is_complex_float(*typ);
            let is_wide_or_complex_int_agg = types.is_complex_integer(*typ)
                || (!types.is_complex(*typ)
                    && matches!(types.kind(*typ), TypeKind::Struct | TypeKind::Union)
                    && type_size > ByteSize::new(8));

            match loc {
                ArgLoc::Ignored => {}
                ArgLoc::Stack { .. } => {
                    if types.kind(*typ) == TypeKind::Int128 {
                        let incoming_stack_offset = alloc
                            .int128_incoming(pseudo.id)
                            .expect("stack-passed __int128 has an incoming offset");
                        if let Some(dst_loc) = self.locations.get(pseudo.id) {
                            self.push_lir(X86Inst::Mov {
                                size: OperandSize::B64,
                                src: GpOperand::Mem(MemAddr::BaseOffset {
                                    base: Reg::Rbp,
                                    offset: incoming_stack_offset,
                                }),
                                dst: GpOperand::Reg(Reg::R10),
                            });
                            self.push_lir(X86Inst::Mov {
                                size: OperandSize::B64,
                                src: GpOperand::Reg(Reg::R10),
                                dst: GpOperand::Mem(self.int128_lo_mem_loc(&dst_loc)),
                            });
                            self.push_lir(X86Inst::Mov {
                                size: OperandSize::B64,
                                src: GpOperand::Mem(MemAddr::BaseOffset {
                                    base: Reg::Rbp,
                                    offset: incoming_stack_offset + 8,
                                }),
                                dst: GpOperand::Reg(Reg::R10),
                            });
                            self.push_lir(X86Inst::Mov {
                                size: OperandSize::B64,
                                src: GpOperand::Reg(Reg::R10),
                                dst: GpOperand::Mem(self.int128_hi_mem_loc(&dst_loc)),
                            });
                        }
                    } else if (is_complex && complex_sse_regs(types, *typ) > 0)
                        || (is_wide_or_complex_int_agg
                            && !crate::abi::param_is_memory_class(*typ, types))
                    {
                        // Register-classified complex or 9..=16B aggregate that
                        // spilled to memory because registers ran out: copy its
                        // bytes from the incoming area into the local.
                        self.copy_incoming_arg_to_local(func, param_name, pseudo.id, type_size);
                    }
                }
                ArgLoc::Regs { pieces, .. } => {
                    if is_wide_or_complex_int_agg {
                        self.store_pieces_to_local(func, i, pieces);
                    } else if is_complex {
                        if let Some(local) = func.locals.get(param_name) {
                            if let Some(&Loc::Stack(offset)) = self.locations.get_ref(local.sym) {
                                let (fp_size, imag_offset) =
                                    complex_fp_info(types, &self.base.target, *typ);
                                if pieces.len() == 1 {
                                    if let ArgReg::Fp(r0) = pieces[0].reg {
                                        self.push_lir(X86Inst::MovFp {
                                            size: FpFormat::Binary64,
                                            src: XmmOperand::Reg(fp_arg_regs[r0 as usize]),
                                            dst: XmmOperand::Mem(self.stack_mem(offset)),
                                        });
                                    }
                                } else if pieces.len() >= 2 {
                                    if let (ArgReg::Fp(r0), ArgReg::Fp(r1)) =
                                        (pieces[0].reg, pieces[1].reg)
                                    {
                                        self.push_lir(X86Inst::MovFp {
                                            size: fp_size,
                                            src: XmmOperand::Reg(fp_arg_regs[r0 as usize]),
                                            dst: XmmOperand::Mem(self.stack_mem(offset)),
                                        });
                                        self.push_lir(X86Inst::MovFp {
                                            size: fp_size,
                                            src: XmmOperand::Reg(fp_arg_regs[r1 as usize]),
                                            dst: XmmOperand::Mem(
                                                self.stack_mem(offset - imag_offset),
                                            ),
                                        });
                                    }
                                }
                            }
                        }
                    } else if types.kind(*typ) == TypeKind::Int128 {
                        if let (Some(dst_loc), Some(p0), Some(p1)) =
                            (self.locations.get(pseudo.id), pieces.first(), pieces.get(1))
                        {
                            if let (ArgReg::Gp(r0), ArgReg::Gp(r1)) = (p0.reg, p1.reg) {
                                self.push_lir(X86Inst::Mov {
                                    size: OperandSize::B64,
                                    src: GpOperand::Reg(int_arg_regs[r0 as usize]),
                                    dst: GpOperand::Mem(self.int128_lo_mem_loc(&dst_loc)),
                                });
                                self.push_lir(X86Inst::Mov {
                                    size: OperandSize::B64,
                                    src: GpOperand::Reg(int_arg_regs[r1 as usize]),
                                    dst: GpOperand::Mem(self.int128_hi_mem_loc(&dst_loc)),
                                });
                            }
                        }
                    } else if let Some(first_piece) = pieces.first() {
                        if let Some(&Loc::Stack(offset)) = self.locations.get_ref(pseudo.id) {
                            match first_piece.reg {
                                ArgReg::Fp(r) => {
                                    let fp_size = if types.is_float(*typ) {
                                        self.fp_format(Some(*typ), types.value_bits(*typ), types)
                                    } else {
                                        FpFormat::for_sse_aggregate(types.value_bits(*typ))
                                    };
                                    self.push_lir(X86Inst::MovFp {
                                        size: fp_size,
                                        src: XmmOperand::Reg(fp_arg_regs[r as usize]),
                                        dst: XmmOperand::Mem(self.stack_mem(offset)),
                                    });
                                }
                                ArgReg::Gp(r) => {
                                    self.push_lir(X86Inst::Mov {
                                        size: OperandSize::B64,
                                        src: GpOperand::Reg(int_arg_regs[r as usize]),
                                        dst: GpOperand::Mem(self.stack_mem(offset)),
                                    });
                                }
                            }
                        }
                    }
                }
                ArgLoc::ByRef { .. } => {
                    unreachable!("System V AMD64 never uses ByRef parameters")
                }
            }
        }
    }

    /// Write two values into two distinct general registers at once.
    ///
    /// See `arch::lir::plan_pair_move` for the three cases. The exchange goes
    /// through R10 rather than `xchg`, which on x86-64 carries an implicit
    /// LOCK prefix against memory and is the atomic instruction, not a move;
    /// R10 is caller-saved and already this back end's scratch at a return.
    fn emit_gp_pair_move(&mut self, (s0, d0): (PseudoId, Reg), (s1, d1): (PseudoId, Reg)) {
        let plan = plan_pair_move(
            self.get_location(s1) == Loc::Reg(d0),
            self.get_location(s0) == Loc::Reg(d1),
        );
        match plan {
            PairMove::InOrder => {
                self.emit_move(s0, d0, Bits::new(64));
                self.emit_move(s1, d1, Bits::new(64));
            }
            PairMove::Reversed => {
                self.emit_move(s1, d1, Bits::new(64));
                self.emit_move(s0, d0, Bits::new(64));
            }
            PairMove::Swap => {
                self.emit_move(s0, Reg::R10, Bits::new(64));
                self.emit_move(s1, d1, Bits::new(64));
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Reg(Reg::R10),
                    dst: GpOperand::Reg(d0),
                });
            }
        }
    }

    /// Emit return instruction: move return value to registers and emit epilogue
    pub(super) fn emit_ret(&mut self, insn: &Instruction, types: &TypeTable) {
        if self.func_conv == crate::abi::CallingConv::Win64 {
            self.emit_win64_ret_value(insn, types);
        } else {
            self.emit_sysv_ret_value(insn, types);
        }
        if self.base.frameless {
            self.coalesce_result();
        }
        self.emit_epilogue();
    }

    // A final add and destructive operation can both target the return
    // register. LEA reads the original inputs without clobbering either.
    // The second operation sets flags and writes the exact result width.
    fn coalesce_result(&mut self) {
        use GpOperand::Reg as R;
        use X86Inst::*;
        let code = &mut self.base.lir_buffer;
        let [.., first, last, Mov {
            size,
            src: R(value),
            dst: R(Reg::Rax),
        }] = code.as_mut_slice()
        else {
            return;
        };
        let Add {
            size: width,
            src: R(index),
            dst: base,
        } = first
        else {
            return;
        };
        let (op, src, dst) = match last {
            Add {
                size,
                src: R(s),
                dst,
            }
            | Sub {
                size,
                src: R(s),
                dst,
            }
            | Xor {
                size,
                src: R(s),
                dst,
            }
            | And {
                size,
                src: R(s),
                dst,
            }
            | Or {
                size,
                src: R(s),
                dst,
            } => (size, s, dst),
            _ => return,
        };
        if *size != *width
            || *op != *width
            || !matches!(width, OperandSize::B32 | OperandSize::B64)
            || *value != *dst
            || *dst != *base
            || *src == Reg::Rax
            || *src == *base
            || *index == Reg::Rsp
            || *base == Reg::Rsp
        {
            return;
        }
        *first = Lea {
            addr: MemAddr::BaseIndex {
                base: *base,
                index: *index,
            },
            dst: Reg::Rax,
        };
        *dst = Reg::Rax;
        code.pop();
    }

    /// Put the return value where a System V caller looks for it.
    fn emit_sysv_ret_value(&mut self, insn: &Instruction, types: &TypeTable) {
        // Move return value to appropriate register if present
        // System V AMD64 ABI: integers in RAX, floats in XMM0, complex in XMM0+XMM1
        // Struct returns depend on ABI classification (SSE for all-float structs)
        if let Some(src) = insn.src.first() {
            let src_loc = self.get_location(*src);
            // Only a complex value the ABI returns in SSE registers takes this
            // arm: `long double _Complex` is COMPLEX_X87 (st(0)/st(1), below)
            // and `_Float128 _Complex` is MEMORY. Giving either an XMM form is
            // what emitted `movt %xmm0`.
            let is_complex = insn
                .typ()
                .is_some_and(|t| types.is_complex_float(t) && complex_sse_regs(types, t) > 0);
            // `long double _Complex` is COMPLEX_X87: st(0) and st(1), never
            // XMM. It needs its own arm — `is_float` deliberately excludes
            // complex types, so it never reaches the FP path below. Asked of
            // the classification: "no SSE registers" is also what a MEMORY
            // `_Float128 _Complex` answers, and it is returned through the
            // hidden pointer, not the FPU.
            let is_complex_x87 = insn.typ().is_some_and(|t| {
                types.is_complex_float(t)
                    && matches!(
                        get_abi(&self.base.target).classify_return(t, types),
                        ArgClass::X87 { .. }
                    )
            });
            let is_fp = matches!(src_loc, Loc::Xmm(_) | Loc::FImm(..))
                || insn.typ().is_some_and(|t| types.is_float(t));

            // Check if return type is a struct/union
            let ret_typ = insn.typ();
            let is_struct_or_union = ret_typ.is_some_and(|t| {
                let kind = types.kind(t);
                kind == TypeKind::Struct || kind == TypeKind::Union
            });

            // Derive return size from type to avoid 32-bit truncation. An
            // aggregate too large to have a value width goes back through
            // the hidden pointer, and RAX returns that: a pointer's width.
            let ret_size = ret_typ
                .map_or(Some(insn.size), |t| types.checked_value_bits(t))
                .unwrap_or(Bits::new(64))
                .max(Bits::new(32));

            let one_sse_ret = matches!(
                insn.ret_class(),
                Some(ArgClass::Direct { classes, .. }) if classes.as_slice() == [RegClass::Sse]
            );
            if one_sse_ret && is_struct_or_union && !is_complex {
                // One SSE register holding the whole aggregate. The `Ret`
                // carries its address, so move every byte at once: a lone
                // binary128 is SSE+SSEUP, and two eight-byte moves into two
                // registers is what a gcc-compiled caller does not expect.
                let base = self.address_of_pseudo(*src);
                self.push_lir(X86Inst::MovFp {
                    size: FpFormat::for_sse_aggregate(ret_size),
                    src: XmmOperand::Mem(MemAddr::BaseOffset { base, offset: 0 }),
                    dst: XmmOperand::Reg(XmmReg::Xmm0),
                });
            } else if insn.returns_via_x87() && is_struct_or_union {
                // An aggregate that is nothing but a `long double` comes back
                // in st(0). The `Ret` carries its address, so load it onto the
                // FPU stack the way the bare scalar is returned.
                let base = self.address_of_pseudo(*src);
                self.push_lir(X86Inst::X87Load {
                    addr: MemAddr::BaseOffset { base, offset: 0 },
                });
            } else if insn.returns_two_regs() {
                // Two-register struct return: check ABI for SSE vs INTEGER
                if is_struct_or_union {
                    if let Some(typ) = ret_typ {
                        let abi = get_abi(&self.base.target);
                        if let ArgClass::Direct { classes, .. } = abi.classify_return(typ, types) {
                            // Handle two-register struct returns per ABI classification.
                            // Must solve the parallel-move problem: if src[1] is in
                            // Rax, moving src[0]→Rax first would clobber it.
                            let srcs: Vec<Option<PseudoId>> =
                                vec![Some(*src), insn.src.get(1).copied()];

                            // Collect (src, dst_reg) pairs
                            let mut gp_moves: Vec<(PseudoId, Reg)> = Vec::new();
                            let mut xmm_idx = 0;
                            let mut gp_idx = 0;
                            for (i, &class) in classes.iter().enumerate() {
                                if let Some(s) = srcs.get(i).copied().flatten() {
                                    match class {
                                        RegClass::Sse => {
                                            let xmm = if xmm_idx == 0 {
                                                XmmReg::Xmm0
                                            } else {
                                                XmmReg::Xmm1
                                            };
                                            self.emit_fp_move(s, xmm, FpFormat::Binary64);
                                            xmm_idx += 1;
                                        }
                                        _ => {
                                            let gp = if gp_idx == 0 { Reg::Rax } else { Reg::Rdx };
                                            gp_moves.push((s, gp));
                                            gp_idx += 1;
                                        }
                                    }
                                }
                            }

                            if gp_moves.len() == 2 {
                                self.emit_gp_pair_move(gp_moves[0], gp_moves[1]);
                            } else {
                                for (s, gp) in &gp_moves {
                                    self.emit_move(*s, *gp, Bits::new(64));
                                }
                            }
                        } else {
                            self.emit_move(*src, Reg::Rax, Bits::new(64));
                            if let Some(&src2) = insn.src.get(1) {
                                self.emit_move(src2, Reg::Rdx, Bits::new(64));
                            }
                        }
                    } else {
                        self.emit_move(*src, Reg::Rax, Bits::new(64));
                        if let Some(&src2) = insn.src.get(1) {
                            self.emit_move(src2, Reg::Rdx, Bits::new(64));
                        }
                    }
                } else {
                    self.emit_move(*src, Reg::Rax, Bits::new(64));
                    if let Some(&src2) = insn.src.get(1) {
                        self.emit_move(src2, Reg::Rdx, Bits::new(64));
                    }
                }
            } else if is_struct_or_union && !is_complex {
                // Single-register struct return: use ABI classification
                if let Some(typ) = ret_typ {
                    let abi = get_abi(&self.base.target);
                    if let ArgClass::Direct { classes, size_bits } = abi.classify_return(typ, types)
                    {
                        if classes.iter().all(|c| *c == RegClass::Sse) {
                            if classes.len() == 2 {
                                // Two SSE regs for 9-16 byte float struct
                                match src_loc {
                                    Loc::Stack(offset) => {
                                        self.push_lir(X86Inst::MovFp {
                                            size: FpFormat::Binary64,
                                            src: XmmOperand::Mem(self.stack_mem(offset)),
                                            dst: XmmOperand::Reg(XmmReg::Xmm0),
                                        });
                                        self.push_lir(X86Inst::MovFp {
                                            size: FpFormat::Binary64,
                                            src: XmmOperand::Mem(self.stack_mem(offset - 8)),
                                            dst: XmmOperand::Reg(XmmReg::Xmm1),
                                        });
                                    }
                                    Loc::Reg(r) => {
                                        self.push_lir(X86Inst::MovFp {
                                            size: FpFormat::Binary64,
                                            src: XmmOperand::Mem(MemAddr::BaseOffset {
                                                base: r,
                                                offset: 0,
                                            }),
                                            dst: XmmOperand::Reg(XmmReg::Xmm0),
                                        });
                                        self.push_lir(X86Inst::MovFp {
                                            size: FpFormat::Binary64,
                                            src: XmmOperand::Mem(MemAddr::BaseOffset {
                                                base: r,
                                                offset: 8,
                                            }),
                                            dst: XmmOperand::Reg(XmmReg::Xmm1),
                                        });
                                    }
                                    _ => {}
                                }
                            } else {
                                // One SSE register carrying the aggregate. The
                                // width comes from the class's size: a struct's
                                // own type answers `Double` whatever it holds,
                                // which is two bytes too wide for a `_Float16`
                                // and half as wide as a binary128 needs.
                                let fp_size = FpFormat::for_sse_aggregate(size_bits);
                                match src_loc {
                                    Loc::Stack(offset) => {
                                        self.push_lir(X86Inst::MovFp {
                                            size: fp_size,
                                            src: XmmOperand::Mem(self.stack_mem(offset)),
                                            dst: XmmOperand::Reg(XmmReg::Xmm0),
                                        });
                                    }
                                    Loc::Reg(r) => {
                                        // GP reg contains struct value, move to XMM
                                        self.push_lir(X86Inst::MovGpXmm {
                                            size: OperandSize::B64,
                                            src: r,
                                            dst: XmmReg::Xmm0,
                                        });
                                    }
                                    _ => self.emit_move(*src, Reg::Rax, ret_size),
                                }
                            }
                        } else {
                            // INTEGER class - return in RAX
                            self.emit_move(*src, Reg::Rax, ret_size);
                        }
                    } else {
                        self.emit_move(*src, Reg::Rax, ret_size);
                    }
                } else {
                    self.emit_move(*src, Reg::Rax, ret_size);
                }
            } else if let Some(classes) = insn
                .typ()
                .filter(|t| types.is_complex_integer(*t))
                .and_then(|t| crate::abi::struct_param_classes(t, types))
            {
                // A GNU complex integer comes back in general registers, one
                // per eightbyte: `_Complex int` in RAX, `_Complex long` in
                // RAX+RDX. The `Ret` carries the value's *address*, as every
                // complex return does, so the halves are loaded from it --
                // returning the pointer in RAX is what the generic integer arm
                // below did.
                // Through R11, the reserved scratch: `address_of_pseudo`
                // may hand back RAX, and the first load would then overwrite
                // the base before the second one reads it.
                let addr = self.address_of_pseudo(*src);
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Reg(addr),
                    dst: GpOperand::Reg(Reg::R11),
                });
                let base = Reg::R11;
                let ret_regs = [Reg::Rax, Reg::Rdx];
                for (i, reg) in ret_regs.iter().take(classes.len()).enumerate() {
                    self.push_lir(X86Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Mem(MemAddr::BaseOffset {
                            base,
                            offset: (i * 8) as i64,
                        }),
                        dst: GpOperand::Reg(*reg),
                    });
                }
            } else if is_complex {
                // Complex return value handling:
                // - float _Complex (8 bytes): packed in XMM0 (real in low 32, imag in high 32)
                // - double _Complex (16 bytes): real in XMM0, imag in XMM1
                let (fp_size, imag_offset) =
                    complex_fp_info(types, &self.base.target, insn.typ().unwrap());
                let is_float_complex = fp_size == FpFormat::Binary32;

                match src_loc {
                    Loc::Stack(offset) => {
                        self.push_lir(X86Inst::Mov {
                            size: OperandSize::B64,
                            src: GpOperand::Mem(self.stack_mem(offset)),
                            dst: GpOperand::Reg(Reg::Rax),
                        });
                        if is_float_complex {
                            // Load entire 64-bit packed value into XMM0
                            self.push_lir(X86Inst::MovFp {
                                size: FpFormat::Binary64, // 64-bit movq
                                src: XmmOperand::Mem(MemAddr::BaseOffset {
                                    base: Reg::Rax,
                                    offset: 0,
                                }),
                                dst: XmmOperand::Reg(XmmReg::Xmm0),
                            });
                        } else {
                            // Load real into XMM0, imag into XMM1
                            self.push_lir(X86Inst::MovFp {
                                size: fp_size,
                                src: XmmOperand::Mem(MemAddr::BaseOffset {
                                    base: Reg::Rax,
                                    offset: 0,
                                }),
                                dst: XmmOperand::Reg(XmmReg::Xmm0),
                            });
                            self.push_lir(X86Inst::MovFp {
                                size: fp_size,
                                src: XmmOperand::Mem(MemAddr::BaseOffset {
                                    base: Reg::Rax,
                                    offset: imag_offset,
                                }),
                                dst: XmmOperand::Reg(XmmReg::Xmm1),
                            });
                        }
                    }
                    Loc::Reg(r) => {
                        if is_float_complex {
                            // Load entire 64-bit packed value into XMM0
                            self.push_lir(X86Inst::MovFp {
                                size: FpFormat::Binary64, // 64-bit movq
                                src: XmmOperand::Mem(MemAddr::BaseOffset { base: r, offset: 0 }),
                                dst: XmmOperand::Reg(XmmReg::Xmm0),
                            });
                        } else {
                            // Load real into XMM0, imag into XMM1
                            self.push_lir(X86Inst::MovFp {
                                size: fp_size,
                                src: XmmOperand::Mem(MemAddr::BaseOffset { base: r, offset: 0 }),
                                dst: XmmOperand::Reg(XmmReg::Xmm0),
                            });
                            self.push_lir(X86Inst::MovFp {
                                size: fp_size,
                                src: XmmOperand::Mem(MemAddr::BaseOffset {
                                    base: r,
                                    offset: imag_offset,
                                }),
                                dst: XmmOperand::Reg(XmmReg::Xmm1),
                            });
                        }
                    }
                    _ => {}
                }
            } else if is_complex_x87 {
                // Real in st(0), imaginary in st(1). The x87 register file is
                // a stack, so push the imaginary part first and the real part
                // second to leave them in that order.
                let base = types.complex_base(insn.typ().unwrap());
                let imag_off = types.value_bits(base).bytes_exact() as i64;
                let base_addr = self.address_of_pseudo(*src);
                self.push_lir(X86Inst::X87Load {
                    addr: MemAddr::BaseOffset {
                        base: base_addr,
                        offset: imag_off,
                    },
                });
                self.push_lir(X86Inst::X87Load {
                    addr: MemAddr::BaseOffset {
                        base: base_addr,
                        offset: 0,
                    },
                });
            } else if is_fp {
                // Check for long double - return in ST(0) per x86-64 ABI
                let is_longdouble = insn
                    .typ()
                    .is_some_and(|t| types.kind(t) == TypeKind::LongDouble);
                if is_longdouble {
                    // Load long double to x87 ST(0) for return
                    let src_addr = self.get_x87_mem_addr(*src);
                    self.push_lir(X86Inst::X87Load { addr: src_addr });
                } else {
                    // Use type-aware size for FP return
                    let fp_typ = insn.typ().expect("FP return must have type");
                    let fp_size = types.value_bits(fp_typ).max(Bits::new(32));
                    let fp_fmt = self.fp_format(Some(fp_typ), fp_size, types);
                    self.emit_fp_move(*src, XmmReg::Xmm0, fp_fmt);
                }
            } else if ret_typ.is_some_and(|t| types.kind(t) == TypeKind::Int128) {
                // __int128 return: lo half → RAX, hi half → RDX
                let loc = self.get_location(*src).clone();
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Mem(self.int128_lo_mem_loc(&loc)),
                    dst: GpOperand::Reg(Reg::Rax),
                });
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Mem(self.int128_hi_mem_loc(&loc)),
                    dst: GpOperand::Reg(Reg::Rdx),
                });
            } else {
                self.emit_move(*src, Reg::Rax, ret_size);
                self.extend_narrow_int_reg(Reg::Rax, ret_typ, types);
            }
        }
    }

    /// Restore what the prologue saved, and return.
    ///
    /// An epilogue can sit mid-function, with more of the body after it, so
    /// its rules are bracketed: the body's come back after the `ret`.
    fn emit_epilogue(&mut self) {
        if self.base.frameless {
            self.push_lir(X86Inst::Ret {
                via: self.current_function_return,
            });
            return;
        }
        self.emit_stack_guard_check();
        self.push_cfi(Directive::CfiRememberState);
        self.emit_win64_xmm_restores();
        let bp = Reg::bp();
        let num_callee_saved = self.callee_saved_regs.len();
        if num_callee_saved > 0 {
            let offset = num_callee_saved * 8;
            self.push_lir(X86Inst::Lea {
                addr: MemAddr::BaseOffset {
                    base: Reg::Rbp,
                    offset: -(offset as i64),
                },
                dst: Reg::Rsp,
            });
            let callee_saved: Vec<Reg> = self.callee_saved_regs.iter().rev().copied().collect();
            for reg in callee_saved {
                self.push_lir(X86Inst::Pop { dst: reg });
                // Its slot is below %rsp now, where a signal frame may land.
                self.push_cfi(Directive::cfi_restore(reg.name64()));
            }
        } else {
            self.push_lir(X86Inst::Mov {
                size: OperandSize::B64,
                src: GpOperand::Reg(Reg::Rbp),
                dst: GpOperand::Reg(Reg::Rsp),
            });
        }
        self.push_lir(X86Inst::Pop { dst: bp });
        // %rbp is the caller's again, so the CFA follows %rsp.
        self.push_cfi(Directive::cfi_def_cfa("%rsp", 8));
        self.push_cfi(Directive::cfi_restore("%rbp"));
        if self.base.fn_shape.zero_regs.on {
            self.push_lir(X86Inst::ClearRegs { regs: Vec::new() });
        }
        self.push_lir(X86Inst::Ret {
            via: self.current_function_return,
        });
        self.push_cfi(Directive::CfiRestoreState);
    }

    /// Fill in what `-fzero-call-used-regs` clears at each of the
    /// function's returns -- its LIR from `first` on -- as gcc decides it:
    /// the call-clobbered registers, or only the argument registers
    /// (`-arg`), of the general file alone (`-gpr`) or with the SSE and x87
    /// files too, that the function uses (`used`) or every one (`all`);
    /// never one that carries the return value. In gcc's register order:
    /// the x87 stack, then `%rax`, `%rdx`, `%rcx`, `%rsi`, `%rdi`, `%xmm0`
    /// to `%xmm7`, `%r8` to `%r11` and `%xmm8` to `%xmm15`.
    fn fill_cleared_regs(&mut self, func: &Function, types: &TypeTable, first: usize) {
        use crate::arch::x86_64::lir::{ClearedReg, X86Reg};
        let zero = self.base.fn_shape.zero_regs;
        if !zero.on {
            return;
        }
        // Collect registers touched by the function's typed LIR instructions
        // (including implicit operands like %rdx on cqto/idivq), plus any
        // registers named in raw inline-asm text or declared as asm clobbers.
        let mut used_gp: HashSet<Reg> = HashSet::new();
        let mut used_xmm: HashSet<XmmReg> = HashSet::new();
        let mut x87_used = false;
        let mut named: HashSet<String> = HashSet::new();
        for inst in &self.base.lir_buffer[first..] {
            match inst {
                X86Inst::ClearRegs { .. } => continue,
                X86Inst::Directive(Directive::Raw(text) | Directive::Verbatim(text)) => {
                    let mut rest = text.as_str();
                    while let Some(at) = rest.find('%') {
                        rest = &rest[at + 1..];
                        let end = rest
                            .find(|c: char| !c.is_ascii_alphanumeric())
                            .unwrap_or(rest.len());
                        named.insert(rest[..end].to_string());
                        rest = &rest[end..];
                    }
                }
                _ => {
                    inst.visit_regs(|reg, _| match reg {
                        X86Reg::Gp(r) => {
                            used_gp.insert(r);
                        }
                        X86Reg::Xmm(x) => {
                            used_xmm.insert(x);
                        }
                        X86Reg::X87 => x87_used = true,
                    });
                }
            }
        }
        // And what its inline assembly clobbers, which no instruction c17
        // writes need name: the assembly may leave a value there all the
        // same, and gcc counts the register as used.
        for asm in func
            .blocks
            .iter()
            .flat_map(|b| b.insns.iter())
            .filter_map(|insn| insn.extra().asm_data.as_deref())
        {
            named.extend(
                asm.clobbers
                    .iter()
                    .map(|c| c.trim_start_matches('%').to_string()),
            );
        }
        let gp_used = |r: Reg| {
            if used_gp.contains(&r) {
                return true;
            }
            // `%al`'s high twin `%ah`, for the four registers that have one.
            let low = &r.name8()[1..];
            let high = (low.len() == 2).then(|| format!("{}h", &low[..1]));
            [r.name64(), r.name32(), r.name16(), r.name8()]
                .iter()
                .any(|n| named.contains(&n[1..]))
                || high.is_some_and(|h| named.contains(&h))
        };
        let xmm_used = |x: XmmReg| used_xmm.contains(&x) || named.contains(&x.name()[1..]);
        let x87_used = x87_used || named.iter().any(|n| n.starts_with("st"));

        // The registers the return value comes back in.
        let abi = get_abi(&self.base.target);
        let (mut gp_ret, mut sse_ret, mut x87_ret) = (Vec::new(), Vec::new(), false);
        match abi.classify_return(func.return_type, types) {
            ArgClass::Direct { classes, .. } => {
                for class in classes {
                    match class {
                        RegClass::Integer => gp_ret.push([Reg::Rax, Reg::Rdx][gp_ret.len().min(1)]),
                        RegClass::Sse => {
                            sse_ret.push([XmmReg::Xmm0, XmmReg::Xmm1][sse_ret.len().min(1)])
                        }
                        _ => {}
                    }
                }
            }
            ArgClass::Extend { .. } => gp_ret.push(Reg::Rax),
            // The hidden pointer comes back in %rax.
            ArgClass::Indirect { .. } => gp_ret.push(Reg::Rax),
            ArgClass::X87 { .. } => x87_ret = true,
            _ => {}
        }

        let isa = self.base.isa;
        let mut regs = Vec::new();
        let gp = |r: Reg, regs: &mut Vec<ClearedReg>| {
            let arg = r != Reg::R10 && r != Reg::R11;
            if !gp_ret.contains(&r) && (!zero.arg_only || arg) && (zero.all || gp_used(r)) {
                regs.push(ClearedReg::Gp(r));
            }
        };
        let xmm = |x: XmmReg, regs: &mut Vec<ClearedReg>| {
            let arg = XmmReg::arg_regs().contains(&x);
            if !zero.gpr_only
                && isa.has_sse()
                && !sse_ret.contains(&x)
                && (!zero.arg_only || arg)
                && (zero.all || xmm_used(x))
            {
                regs.push(ClearedReg::Xmm(x));
            }
        };
        if !zero.gpr_only && !zero.arg_only && isa.has_x87() && !x87_ret && (zero.all || x87_used) {
            regs.push(ClearedReg::X87);
        }
        for r in [Reg::Rax, Reg::Rdx, Reg::Rcx, Reg::Rsi, Reg::Rdi] {
            gp(r, &mut regs);
        }
        for &x in XmmReg::arg_regs() {
            xmm(x, &mut regs);
        }
        for r in [Reg::R8, Reg::R9, Reg::R10, Reg::R11] {
            gp(r, &mut regs);
        }
        for x in [
            XmmReg::Xmm8,
            XmmReg::Xmm9,
            XmmReg::Xmm10,
            XmmReg::Xmm11,
            XmmReg::Xmm12,
            XmmReg::Xmm13,
            XmmReg::Xmm14,
            XmmReg::Xmm15,
        ] {
            xmm(x, &mut regs);
        }
        for inst in &mut self.base.lir_buffer[first..] {
            if let X86Inst::ClearRegs { regs: slot } = inst {
                slot.clone_from(&regs);
            }
        }
    }

    /// The stack-protector guard as an operand, reached through `scratch`
    /// when it has to be. glibc keeps it in the thread control block at
    /// `%fs:40`, as gcc reads it; a kernel (`-mcmodel=kernel`) at `%gs:40`;
    /// elsewhere it is the global `__stack_chk_guard`. The
    /// `-mstack-protector-guard` options move it, as gcc's do: to another
    /// register or offset, to a symbol read through the segment register
    /// (gcc 13's `%gs:sym(%rip)`), or to the global.
    fn stack_guard_operand(&mut self, scratch: Reg) -> GpOperand {
        use crate::machine::StackGuard;
        let tls_default = self.base.target.os == crate::target::Os::Linux;
        match self.base.target.x86.stack_guard(tls_default) {
            StackGuard::Tls { seg, offset } => GpOperand::Mem(MemAddr::SegOffset { seg, offset }),
            StackGuard::TlsSymbol { seg, symbol } => {
                if !tls_default || self.needs_got_access(&symbol) {
                    self.push_lir(X86Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Mem(MemAddr::GotPcrel(Symbol::extern_sym(symbol))),
                        dst: GpOperand::Reg(scratch),
                    });
                    GpOperand::Mem(MemAddr::SegBase { seg, base: scratch })
                } else {
                    GpOperand::Mem(MemAddr::SegRip {
                        seg,
                        sym: Symbol::extern_sym(symbol),
                    })
                }
            }
            StackGuard::Global => {
                let name = crate::arch::stack_protect::GUARD_SYMBOL;
                let sym = Symbol::extern_sym(name);
                // Darwin's and FreeBSD's guard is libc's, in another module.
                if tls_default && !self.needs_got_access(name) {
                    return GpOperand::Mem(MemAddr::RipRelative(sym));
                }
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Mem(MemAddr::GotPcrel(sym)),
                    dst: GpOperand::Reg(scratch),
                });
                GpOperand::Mem(MemAddr::BaseOffset {
                    base: scratch,
                    offset: 0,
                })
            }
        }
    }

    /// Copy the guard into the canary slot, after the prologue: R11 is the
    /// reserved scratch, and is cleared after so the guard is not left in a
    /// register the body might spill.
    fn emit_stack_guard_set(&mut self) {
        let Some(slot) = self.stack_guard else {
            return;
        };
        let guard = self.stack_guard_operand(Reg::R11);
        self.push_lir(X86Inst::Mov {
            size: OperandSize::B64,
            src: guard,
            dst: GpOperand::Reg(Reg::R11),
        });
        self.push_lir(X86Inst::Mov {
            size: OperandSize::B64,
            src: GpOperand::Reg(Reg::R11),
            dst: GpOperand::Mem(self.stack_mem(slot)),
        });
        self.push_lir(X86Inst::Xor {
            size: OperandSize::B32,
            src: GpOperand::Reg(Reg::R11),
            dst: Reg::R11,
        });
    }

    /// Compare the canary with the guard before an epilogue, and call
    /// `__stack_chk_fail` -- which does not return -- when they differ. The
    /// return value is already in its registers, so only the scratch R10
    /// and R11 and the flags are written.
    fn emit_stack_guard_check(&mut self) {
        let Some(slot) = self.stack_guard else {
            return;
        };
        let guard = self.stack_guard_operand(Reg::R10);
        self.push_lir(X86Inst::Mov {
            size: OperandSize::B64,
            src: GpOperand::Mem(self.stack_mem(slot)),
            dst: GpOperand::Reg(Reg::R11),
        });
        self.push_lir(X86Inst::Cmp {
            size: OperandSize::B64,
            src: guard,
            dst: GpOperand::Reg(Reg::R11),
        });
        let intact = Label::internal("ssp_ok", self.unique_label_counter);
        self.unique_label_counter += 1;
        self.push_lir(X86Inst::Jcc {
            cc: CondCode::Eq,
            target: intact.clone(),
        });
        self.push_lir(X86Inst::Call {
            target: Symbol::global(crate::arch::stack_protect::FAIL_SYMBOL),
        });
        self.push_lir(X86Inst::Directive(Directive::BlockLabel(intact)));
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn frame_layout_regions_are_disjoint_across_frame_shapes() {
        // 1. Plain frame with odd GP saves and locals.
        let f = FrameLayout::of(3, 0, 24, 0, FrameBase::Rbp);
        assert_eq!(f.gp_saves_padded, 32);
        assert_eq!(f.locals_top_from_rbp, 32);
        assert_eq!(f.pushed_bytes, 24);
        assert_eq!(f.alloc_size, 40); // aligned_stack(64) - pushed(24)
        assert_eq!(
            f.slot_addr(8),
            MemAddr::BaseOffset {
                base: Reg::Rbp,
                offset: -40
            }
        );

        // 2. Win64 frame with 1 GP save + 2 XMM saves + 16B locals.
        let w = FrameLayout::of(1, 2, 16, 0, FrameBase::Rbp);
        assert_eq!(w.gp_saves_padded, 16);
        assert_eq!(w.win64_xmm_area, 8 + 32);
        assert_eq!(w.win64_xmm_slot(0), -32);
        assert_eq!(w.win64_xmm_slot(1), -48);
        assert_eq!(w.locals_top_from_rbp, 48);
        // Locals sit strictly below the last Win64 XMM slot (-48).
        assert_eq!(
            w.slot_addr(16),
            MemAddr::BaseOffset {
                base: Reg::Rbp,
                offset: -64
            }
        );

        // 3. Over-aligned SysV variadic frame (`_Alignas(32)`): locals and the
        //    176B variadic save area are disjoint and addressed via the base reg.
        let va = FrameLayout::of(
            1,
            0,
            64,
            176,
            FrameBase::Aligned {
                reg: Reg::Rbx,
                align: 32,
            },
        );
        assert_eq!(va.alloc_size % 32, 0);
        assert_eq!(va.va_area_slot, 64 + 176);
        // Lowest local (slot 64) sits above top of variadic area (slot 65..=240).
        let MemAddr::BaseOffset {
            base: lb,
            offset: loff,
        } = va.slot_addr(64)
        else {
            panic!("expected BaseOffset");
        };
        let MemAddr::BaseOffset {
            base: vb,
            offset: voff,
        } = va.slot_addr(va.va_area_slot - 168)
        else {
            panic!("expected BaseOffset");
        };
        assert_eq!(lb, Reg::Rbx);
        assert_eq!(vb, Reg::Rbx);
        assert!(
            loff >= voff + 8,
            "locals ({loff}) must not overlap VA area ({voff})"
        );
    }
}
