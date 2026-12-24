//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// AArch64 function entry and exit: prologue, epilogue, frame layout,
// callee-saved registers, incoming-argument marshalling and return-value
// lowering
//

use crate::abi::aapcs64::StackedArgs;
use crate::abi::{get_abi_for_conv, ArgClass, CallingConv};
use crate::arch::aarch64::codegen::Aarch64CodeGen;
use crate::arch::aarch64::features::{VA_GR_SAVE_BYTES, VA_VR_SAVE_BYTES};
use crate::arch::aarch64::lir::{Aarch64Inst, GpOperand, Hint, MemAddr};
use crate::arch::aarch64::regalloc::{FrameBase, IncomingOff, Loc, Reg, RegAlloc, VReg};
use crate::arch::codegen::is_variadic_function;
use crate::arch::lir::{
    complex_fp_info, plan_pair_move, CondCode, Directive, FpSize, OperandSize, PairMove, Symbol,
};
use crate::ir::{Function, Instruction, PseudoId};
use crate::types::{TypeId, TypeKind, TypeTable};
use crate::units::{Bits, ByteSize};
use std::collections::HashSet;

/// The most bytes this back end moves with unrolled loads and stores; past it,
/// [`Aarch64CodeGen::emit_block_copy_loop`]. It is the bound the IR puts on an
/// expanded `memcpy`, for the same reason: the instruction count of an unrolled
/// copy is linear in the object.
pub(super) const UNROLL_LIMIT_BYTES: ByteSize = crate::ir::memexpand::INLINE_LIMIT_BYTES;

/// Where a frame's areas lie, as displacements up from x29, which points at
/// the frame record at the bottom of the frame.
///
/// The ordinary layout is `[fp/lr][callee-saved][locals][va save area]`.
/// A function with a stack-protector canary moves the callee-saved
/// registers to the top and adds a second copy of the frame record above
/// them, `[fp/lr][locals][va save area][callee-saved][fp/lr copy]`, which
/// the epilogue reloads x29 and x30 from: the area `alloca` carves lies
/// right under the bottom record, so an overrun of it would otherwise reach
/// the return address and the saved registers without crossing the canary
/// at the top of the locals -- what gcc fixed for CVE-2023-4039 by moving
/// its record above the locals. The bottom record stays for the frame
/// chain, which `__builtin_frame_address` and debuggers walk.
#[derive(Debug, Clone, Copy, Default)]
pub(super) struct FrameLayout {
    /// The callee-saved registers' area.
    pub saves_at: i64,
    /// Where the locals begin; an over-aligned frame's base register is
    /// rounded up from here.
    pub locals_base: i64,
    /// Where the locals end: a slot's displacement is measured down from it.
    pub locals_top: i64,
    /// A protected function's copy of the frame record.
    pub record_copy: Option<i64>,
}

impl FrameLayout {
    /// The layout of a frame with `saves` bytes of callee-saved registers,
    /// `locals` bytes of locals and a `va_area`-byte variadic save area,
    /// with the variadic area's displacement and the frame's size.
    ///
    /// The variadic area's displacement is rounded to 16, which is not
    /// cosmetic: the SIMD half is written with `str q`, and that
    /// instruction's immediate is either scaled by 16 or unscaled within
    /// +/-256. An offset that is neither -- which is what an odd `locals`
    /// produces -- has no encoding at all, and the assembler rejects the
    /// function outright ("immediate offset out of range"). `x29` is
    /// 16-aligned at any public interface, so a 16-aligned displacement
    /// from it keeps every slot 16-aligned too.
    pub fn of(guarded: bool, saves: i64, locals: i64, va_area: i64) -> (Self, i64, i64) {
        let round = |n: i64| (n + 15) & !15;
        if guarded {
            let locals_top = round(16 + locals);
            let saves_at = locals_top + va_area;
            let record = saves_at + saves;
            let layout = FrameLayout {
                saves_at,
                locals_base: 16,
                locals_top,
                record_copy: Some(record),
            };
            return (layout, locals_top, record + 16);
        }
        let save_area_base = round(16 + saves + locals);
        // The padding the rounding introduces has to be inside the frame.
        let total = round(save_area_base + va_area);
        let layout = FrameLayout {
            saves_at: 16,
            locals_base: 16 + saves,
            locals_top: total - va_area,
            record_copy: None,
        };
        (layout, save_area_base, total)
    }
}

impl Aarch64CodeGen {
    pub(super) fn emit_function(&mut self, func: &Function, types: &TypeTable) {
        self.base.func_pos = crate::arch::func_pos(func);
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
        let mut alloc = RegAlloc::new(StackedArgs::of(&self.base.target))
            .with_global_registers(&self.global_registers)
            .with_tls_access(self.base.tls_call_access())
            .with_stack_guard(guarded);
        self.locations = alloc.allocate(func, types);
        self.asm_free_regs = alloc.asm_free_regs().clone();
        self.insn_pos = 0;
        self.stack_guard = alloc.stack_guard_slot();
        self.pseudos = crate::arch::codegen::PseudoTable::new(&func.pseudos);

        self.sym_slots = crate::arch::codegen::sym_slots(func, types);
        self.base.value_widths = crate::arch::codegen::ValueWidths::of(func, types);

        let stack_size = alloc.stack_size();
        self.frame_base = alloc.frame_base();
        let mut callee_saved = alloc.callee_saved_used().to_vec();
        let callee_saved_fp = alloc.callee_saved_fp_used().to_vec();
        // A vector-PCS function keeps all 128 bits of each of v8-v23; the
        // allocator has listed every one it may change.
        self.fp_save_size = if func.vector_pcs {
            FpSize::Quad
        } else {
            FpSize::Double
        };

        // When using aligned base, x19 must be callee-saved
        if let Some(base) = self.frame_base.reg() {
            if !callee_saved.contains(&base) {
                callee_saved.push(base);
            }
        }

        // For variadic functions on Linux/FreeBSD, we need extra space for the register save area.
        // AAPCS64 va_list reads unnamed arguments out of *two* save areas: the
        // GP one (x0-x7, 8 bytes each = 64) and the SIMD/FP one (q0-q7, 16
        // bytes each = 128).
        // On Darwin (macOS/iOS), variadic args are passed on the stack by the caller,
        // so we don't need a register save area.
        let is_darwin = self.base.target.os == crate::target::Os::MacOS;
        let reg_save_area_size: i64 = if is_variadic && !is_darwin {
            VA_GR_SAVE_BYTES + VA_VR_SAVE_BYTES
        } else {
            0
        };

        // Calculate total frame size
        // Need space for: fp/lr (16 bytes) + GP callee-saved + FP callee-saved + local vars + reg save area
        // Round up callee-saved counts to even for 16-byte alignment
        // Note: AAPCS64 only requires the lower 64 bits of V8-V15 to be
        // preserved (d8-d15); the vector standard all of V8-V23 (q8-q23).
        let callee_saved_gp_pairs = callee_saved.len().div_ceil(2);
        let callee_saved_gp_size = callee_saved_gp_pairs as i64 * 16;
        let callee_saved_fp_pairs = callee_saved_fp.len().div_ceil(2);
        let callee_saved_fp_size = callee_saved_fp_pairs as i64 * self.fp_save_pair_bytes();
        let callee_saved_size = callee_saved_gp_size + callee_saved_fp_size;

        let (layout, save_area_base, total_frame) = FrameLayout::of(
            self.stack_guard.is_some(),
            callee_saved_size,
            stack_size,
            reg_save_area_size,
        );
        // On Darwin a frame the protection probes stores a record of its own
        // at its top before the probes run (`emit_record_first`), sixteen
        // more bytes above everything `layout` placed.
        let record_first = is_darwin && self.base.frame_probe_plan(total_frame + 16).is_some();
        let total_frame = if record_first {
            total_frame + 16
        } else {
            total_frame
        };
        self.layout = layout;
        self.reg_save_area_offset = if is_variadic { save_area_base } else { 0 };

        // Save function name, frame size, and callee-saved size for label generation and offset calculation
        // Local labels are derived from this and are compiler-internal, so
        // they take the plain name: a verbatim asm-label marker belongs only
        // on the symbol the assembler is asked for.
        self.base.current_fn = crate::arch::lir::undecorated(&func.name).to_string();
        self.base.func_pos = crate::arch::func_pos(func);
        self.base.branch_protection = func.branch_protection;
        self.base.landing_pads.enter(&func.name);
        self.frame_size = total_frame;
        self.stack_alloc_size = stack_size;

        // Emit function header (directives, label, CFI start)
        self.emit_function_header(func);
        // The function's code begins here, after the header's section and
        // symbol directives; branch relaxation measures from this point.
        let first_inst = self.base.lir_buffer.len();

        // Emit prologue (save fp/lr, callee-saved regs, allocate stack)
        self.emit_entry_protection(func);
        for directive in self.base.patchable_entry(func, false) {
            self.push_lir(Aarch64Inst::Directive(directive));
        }
        self.emit_prologue(total_frame, record_first, &callee_saved, &callee_saved_fp);
        self.base.check_frame_size(stack_size + reg_save_area_size);

        self.emit_frame_base_latch();
        self.emit_stack_guard_set();

        // For variadic functions on Linux/FreeBSD, save argument registers
        if is_variadic && !is_darwin {
            self.emit_variadic_save_area();
        }

        // Measure what the named parameters consumed, for va_start: the same
        // layout `allocate_arguments` bound them by.
        if is_variadic {
            let layout = crate::arch::aarch64::regalloc::param_layout(
                &func.params,
                types,
                StackedArgs::of(&self.base.target),
            );
            self.num_fixed_gp_params = layout.ngrn;
            self.num_fixed_fp_params = layout.nsrn;
            self.named_stack_param_bytes =
                layout.stack_end.displacement() - IncomingOff::FIRST.displacement();
        }

        // Store spilled arguments before any calls can clobber them
        self.store_spilled_args(&alloc);

        // Move arguments from registers to their allocated stack locations
        self.store_args_to_stack(func, types, &alloc);

        // Store frame size for epilogue
        let frame_info = (total_frame, callee_saved.clone(), callee_saved_fp.clone());

        // Emit basic blocks
        for block in &func.blocks {
            self.emit_block(block, &frame_info, types);
        }
        // The frame the prologue allocates, frame record and saved
        // registers included: gcc's measure here, the return address being
        // in a register.
        self.base.record_stack_usage(func, total_frame);

        // The landings of calls whose argument area was realigned: `sp`
        // back from where the call saved it, then the pad (`arch::eh`).
        for detour in self.base.take_eh_detours() {
            self.push_lir(Aarch64Inst::Directive(Directive::BlockLabel(detour.label)));
            self.push_lir(Aarch64Inst::Ldr {
                size: OperandSize::B64,
                addr: MemAddr::BaseOffset {
                    base: Reg::SP,
                    offset: detour.saved_sp,
                },
                dst: Reg::X16,
            });
            self.push_lir(Aarch64Inst::Add {
                size: OperandSize::B64,
                src1: Reg::X16,
                src2: GpOperand::Imm(0),
                dst: Reg::sp(),
            });
            self.push_lir(Aarch64Inst::B { target: detour.pad });
        }

        // CFI: End procedure
        if self.base.cfi.emitted() {
            self.push_lir(Aarch64Inst::Directive(Directive::CfiEndProc));
        }
        self.base.eh_end_function();

        // The label `DW_AT_high_pc` names, before `.size` so it marks the end
        // of the code rather than a point after the directive.
        if self.base.emit_debug {
            let end = format!(".Lfunc_end_{}", self.base.current_fn);
            self.push_lir(Aarch64Inst::Directive(Directive::local_label(&end)));
            self.collect_fn_die(func, types, end);
        }

        // `.size f, .-f`: without it the symbol records st_size = 0 and a
        // debugger cannot tell which function owns an address inside it.
        self.push_lir(Aarch64Inst::Directive(Directive::size_to_here(&func.name)));

        // Only now is every branch and label of the function in place.
        let base = &mut self.base;
        super::relax::relax_branches(&mut base.lir_buffer[first_inst..], &base.target);
    }

    /// Compute an over-aligned frame's base register (x19) from x29.
    ///
    /// Once in the prologue, and again wherever a `__builtin_longjmp`
    /// resumes, which restores x29 and sp and nothing else.
    pub(super) fn emit_frame_base_latch(&mut self) {
        let FrameBase::Aligned {
            reg: base,
            align: max_align,
        } = self.frame_base
        else {
            return;
        };
        let base_offset = self.layout.locals_base;
        // base = (FP + base_offset + max_align - 1) & ~(max_align - 1)
        self.push_lir(Aarch64Inst::Add {
            size: OperandSize::B64,
            dst: base,
            src1: Reg::X29,
            src2: GpOperand::Imm(base_offset + i64::from(max_align) - 1),
        });
        // AND with bitmask: aarch64 AND (immediate) encodes bitmasks
        self.push_lir(Aarch64Inst::And {
            size: OperandSize::B64,
            dst: base,
            src1: base,
            src2: GpOperand::Imm(-(max_align as i64)),
        });
    }

    /// Record what `-g` has to say about this function.
    ///
    /// Only here can it be said: a variable's home is the register allocator's
    /// answer for *this* function, and `self.locations` is overwritten by the
    /// next one. A local with no stack slot -- promoted to a register, or gone
    /// entirely -- gets no location rather than a made-up one.
    fn collect_fn_die(&mut self, func: &Function, types: &TypeTable, end_label: String) {
        let local_loc = |cg: &Self, sym: PseudoId| {
            cg.locations
                .get(sym)
                .and_then(|l| cg.loc_addr_parts(&l))
                .map(|(reg, off)| crate::arch::dwarf::VarLocation {
                    reg: reg.dwarf_number(),
                    offset: off,
                })
        };

        let mut vars = Vec::new();
        // Emit formal parameters first in exact declaration order, including
        // parameters whose stack slot was promoted away (ARCH-7).
        let mut param_names: std::collections::HashSet<&str> = std::collections::HashSet::new();
        for (param_name, param_typ) in &func.params {
            if param_name.is_empty() || param_name == "__sret" || param_name.starts_with('.') {
                continue;
            }
            param_names.insert(param_name.as_str());
            let loc = func
                .locals
                .get(param_name)
                .and_then(|local| local_loc(self, local.sym));
            vars.push(crate::arch::dwarf::VarDie {
                name: param_name.clone(),
                typ: *param_typ,
                decl_line: 0,
                is_param: true,
                loc,
            });
        }

        // Emit non-parameter user locals (preserving `__`-prefixed user names
        // while excluding compiler-synthetic temporaries and inlined `.inl.*`).
        let mut names: Vec<&String> = func.locals.keys().collect();
        names.sort();
        for name in names {
            if param_names.contains(name.as_str()) {
                continue;
            }
            let local = &func.locals[name];
            if local.synthetic || name.starts_with('.') {
                continue;
            }
            vars.push(crate::arch::dwarf::VarDie {
                name: name.clone(),
                typ: local.typ,
                decl_line: 0,
                is_param: false,
                loc: local_loc(self, local.sym),
            });
        }

        let ret_typ = (types.kind(func.return_type) != TypeKind::Void).then_some(func.return_type);
        // Declared where its first instruction is; a function made in no
        // file (a synthetic stream) names none.
        let (eff_stream, eff_line, _) = crate::diag::resolve_position(self.base.func_pos);

        self.base.fn_dies.push(crate::arch::dwarf::FnDie {
            name: func.name.clone(),
            external: !func.is_static,
            decl_file: self.base.source_files.file_of(eff_stream).unwrap_or(0),
            decl_line: eff_line,
            end_label,
            ret_typ,
            vars,
        });
    }

    /// Emit function header directives (text section, visibility, alignment, label, CFI start)
    fn emit_function_header(&mut self, func: &Function) {
        let (is_static, name) = (func.is_static, func.name.as_str());
        self.push_lir(Aarch64Inst::Directive(Directive::Blank));
        self.push_lir(Aarch64Inst::Directive(Directive::Text));

        // A named section replaces .text for this function.
        if let Some(section) = self.base.function_section(func) {
            self.push_lir(Aarch64Inst::Directive(section));
        }

        // Skip .globl for static functions (internal linkage)
        if !is_static {
            if func.symbol_attrs.weak {
                self.push_lir(Aarch64Inst::Directive(Directive::Weak(
                    Symbol::global(name),
                    crate::arch::lir::WeakKind::Definition,
                )));
            } else {
                self.push_lir(Aarch64Inst::Directive(Directive::global(name)));
            }
        }
        if let Some(how) = &func.symbol_attrs.visibility {
            self.push_lir(Aarch64Inst::Directive(Directive::Visibility(
                Symbol::global(name),
                how.clone(),
            )));
        }

        // A vector-PCS function says so, as gcc's does (ELF only).
        if func.vector_pcs {
            self.push_lir(Aarch64Inst::Directive(Directive::VariantPcs(
                Symbol::global(name),
            )));
        }

        // ELF-only type (handled by Directive::emit which skips on macOS)
        self.push_lir(Aarch64Inst::Directive(Directive::type_func(name)));

        // An instruction is four bytes, so that is the least; `aligned(N)`
        // and the `-f` alignment options raise it.
        for directive in self.base.function_alignment(func, 2) {
            self.push_lir(Aarch64Inst::Directive(directive));
        }
        for directive in self.base.patchable_entry(func, true) {
            self.push_lir(Aarch64Inst::Directive(directive));
        }

        // Function label
        self.push_lir(Aarch64Inst::Directive(Directive::global_label(name)));

        // The line the prologue belongs to, before the procedure starts --
        // otherwise the function's entry address has no row in the line table
        // and a debugger cannot place a breakpoint on the function at all.
        self.base.emit_function_entry_loc(func);

        // CFI: Start procedure (enables stack unwinding for this function)
        if self.base.cfi.emitted() {
            self.push_lir(Aarch64Inst::Directive(Directive::CfiStartProc));
        }
        self.base.eh_begin_function(func, self.pic_mode);
    }

    /// What `-mbranch-protection` puts at a function's entry, before its
    /// prologue saves x30. Under `pac-ret`, x30 signed, and the CFI saying
    /// so: gcc signs in every function that saves x30, and every c17 frame
    /// does, so `leaf` changes nothing. `paciasp` is a landing pad for an
    /// indirect call too, so it is all a signing function needs; otherwise,
    /// under `bti`, a function an indirect call may reach starts with
    /// `bti c`.
    fn emit_entry_protection(&mut self, func: &Function) {
        match self.base.branch_protection.pac_ret {
            Some(pac) => {
                if pac.b_key {
                    self.push_cfi(Directive::CfiBKeyFrame);
                }
                let sign = if pac.b_key {
                    Hint::Pacibsp
                } else {
                    Hint::Paciasp
                };
                self.push_lir(Aarch64Inst::Hint(sign));
                self.push_cfi(Directive::CfiWindowSave);
            }
            None if self.base.landing_pads.entry(&func.name) => {
                self.push_lir(Aarch64Inst::Hint(Hint::BtiC));
            }
            None => {}
        }
    }

    /// Under `pac-ret`, authenticate x30, reloaded by the epilogue, just
    /// before the `ret` that branches to it, as gcc does.
    fn emit_return_authentication(&mut self) {
        if let Some(pac) = self.base.branch_protection.pac_ret {
            let auth = if pac.b_key {
                Hint::Autibsp
            } else {
                Hint::Autiasp
            };
            self.push_lir(Aarch64Inst::Hint(auth));
            self.push_cfi(Directive::CfiWindowSave);
        }
    }

    /// Under `bti`, the landing pad of a place an indirect jump reaches: the
    /// return of a call that returns twice, an exception landing pad,
    /// `__builtin_setjmp`'s resume point, a label a computed goto may take.
    pub(super) fn emit_jump_landing_pad(&mut self) {
        if self.base.landing_pads.active() {
            self.push_lir(Aarch64Inst::Hint(Hint::BtiJ));
        }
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
            self.push_lir(Aarch64Inst::Directive(rule));
        }
    }

    /// Move SP by `delta` bytes (negative allocates), the CFA being `cfa`
    /// bytes above SP beforehand, describing the CFA after each instruction.
    ///
    /// The legalizer would split an immediate past 4095 into two
    /// instructions behind one LIR entry, leaving the CFA wrong between them,
    /// so the split is made here: the shifted part, then the rest.
    pub(super) fn emit_sp_adjust(&mut self, delta: i64, mut cfa: i64) {
        let bytes = delta.abs();
        let hi = bytes & !0xFFF;
        let parts = if hi != 0 && hi != bytes && bytes < 1 << 24 {
            vec![hi, bytes - hi]
        } else {
            vec![bytes]
        };
        for part in parts {
            let (src1, src2, dst) = (Reg::SP, GpOperand::Imm(part), Reg::SP);
            let size = OperandSize::B64;
            if delta < 0 {
                self.push_lir(Aarch64Inst::Sub {
                    size,
                    src1,
                    src2,
                    dst,
                });
                cfa += part;
            } else {
                self.push_lir(Aarch64Inst::Add {
                    size,
                    src1,
                    src2,
                    dst,
                });
                cfa -= part;
            }
            self.push_cfi(Directive::CfiDefCfaOffset(cfa));
        }
    }

    /// Emit prologue: save fp/lr, allocate stack, save callee-saved registers
    ///
    /// The frame record sits at the bottom of the frame, so once X29 points at
    /// it the CFA is X29 + `total_frame` for the rest of the function, however
    /// `alloca` moves SP.
    fn emit_prologue(
        &mut self,
        total_frame: i64,
        record_first: bool,
        callee_saved: &[Reg],
        callee_saved_fp: &[VReg],
    ) {
        let fp = Reg::fp();
        let lr = Reg::lr();

        // AArch64 stp/ldp pre/post-indexed addressing has a limited offset range: [-512, 504]
        // For large frames, we must use separate sub/add and stp/ldp instructions
        const MAX_STP_OFFSET: i64 = 504;

        if total_frame <= MAX_STP_OFFSET {
            // Combined push and allocate: stp x29, x30, [sp, #-N]!
            self.push_lir(Aarch64Inst::Stp {
                size: OperandSize::B64,
                src1: fp,
                src2: lr,
                addr: MemAddr::PreIndex {
                    base: Reg::SP,
                    offset: -total_frame,
                },
            });
            self.push_cfi(Directive::CfiDefCfaOffset(total_frame));
        } else if record_first {
            self.emit_record_first(total_frame);
        } else {
            // Large frame: separate sub and stp, the sub probed under
            // `-fstack-clash-protection` once the frame could jump the guard
            self.emit_frame_allocation(total_frame);
            // stp x29, x30, [sp]
            self.push_lir(Aarch64Inst::Stp {
                size: OperandSize::B64,
                src1: fp,
                src2: lr,
                addr: MemAddr::Base(Reg::SP),
            });
        }
        // x29 (fp) is saved at [sp+0], x30 (lr) is saved at [sp+8]
        self.push_cfi(Directive::cfi_offset("x29", -total_frame));
        self.push_cfi(Directive::cfi_offset("x30", -(total_frame - 8)));
        // A protected function's copy, which the epilogue reloads, and so
        // the unwinder too.
        if let Some(copy) = self.layout.record_copy {
            self.push_lir(Aarch64Inst::Stp {
                size: OperandSize::B64,
                src1: fp,
                src2: lr,
                addr: MemAddr::BaseOffset {
                    base: Reg::SP,
                    offset: copy,
                },
            });
            self.push_cfi(Directive::cfi_offset("x29", -(total_frame - copy)));
            self.push_cfi(Directive::cfi_offset("x30", -(total_frame - copy - 8)));
        }
        // Set up frame pointer: mov x29, sp
        self.push_lir(Aarch64Inst::Mov {
            size: OperandSize::B64,
            src: GpOperand::Reg(Reg::SP),
            dst: fp,
        });
        if record_first {
            // The CFA was x29 + 16 while x29 named the record at the top.
            self.push_cfi(Directive::cfi_def_cfa("x29", total_frame));
        } else {
            self.push_cfi(Directive::cfi_def_cfa_register("x29"));
        }

        // Save callee-saved GP registers in pairs
        self.save_callee_saved_gp_regs(total_frame, callee_saved);

        // Save callee-saved FP registers in pairs
        let gp_offset = self.layout.saves_at + (callee_saved.len().div_ceil(2) as i64 * 16);
        self.save_callee_saved_fp_regs(total_frame, callee_saved_fp, gp_offset);
    }

    /// The prologue of a Darwin frame the protection probes, up to the
    /// frame record at its bottom: a record of its own at the top first,
    /// with x29 at it, then the probed allocation, then the bottom record,
    /// stored from the caller's x29 the top one keeps.
    ///
    /// Darwin's `backtrace()`, its crash reports and its samplers walk the
    /// frame-pointer chain, not the CFI. gcc's order -- probe, then store
    /// the record -- leaves x29 at the caller's record while the probes run,
    /// with this function's return address only in x30: a fault on the guard
    /// there is walked from this function straight to its caller's caller.
    /// clang stores the record before it calls `___chkstk_darwin` for the
    /// same reason. The top record costs sixteen bytes, and `total_frame`
    /// counts them.
    fn emit_record_first(&mut self, total_frame: i64) {
        let fp = Reg::fp();
        let lr = Reg::lr();
        self.push_lir(Aarch64Inst::Stp {
            size: OperandSize::B64,
            src1: fp,
            src2: lr,
            addr: MemAddr::PreIndex {
                base: Reg::SP,
                offset: -16,
            },
        });
        self.push_cfi(Directive::CfiDefCfaOffset(16));
        self.push_cfi(Directive::cfi_offset("x29", -16));
        self.push_cfi(Directive::cfi_offset("x30", -8));
        self.push_lir(Aarch64Inst::Mov {
            size: OperandSize::B64,
            src: GpOperand::Reg(Reg::SP),
            dst: fp,
        });
        self.push_cfi(Directive::cfi_def_cfa_register("x29"));
        // The CFA is x29-based now, so the probed moves of `sp` need no rule.
        self.emit_frame_body_allocation(total_frame - 16);
        // stp <caller's x29>, x30, [sp]: the record the frame keeps.
        self.push_lir(Aarch64Inst::Ldr {
            size: OperandSize::B64,
            addr: MemAddr::Base(fp),
            dst: Reg::X16,
        });
        self.push_lir(Aarch64Inst::Stp {
            size: OperandSize::B64,
            src1: Reg::X16,
            src2: lr,
            addr: MemAddr::Base(Reg::SP),
        });
    }

    /// Copy `bytes` bytes from `[src]` to `[dst]`, in a counted loop over the
    /// whole sixteen-byte pairs and `block_chunks` for what is left.
    ///
    /// This is the back end's bulk block move. It cannot synthesize a call to
    /// `memcpy` -- it is past the point where a call can be built -- and one
    /// load/store pair per chunk is linear in the object: 4 KB of `va_arg`
    /// aggregate cost about 1100 instructions, and 256 KB would be the
    /// compile-time explosion the IR's own
    /// [`crate::ir::memexpand::INLINE_LIMIT_BYTES`] exists to prevent. A
    /// counted loop is the answer [`Self::emit_zero_loop`] gives the frame.
    ///
    /// Sixteen bytes an iteration through V16, which is reserved codegen
    /// scratch: it keeps the loop to three general registers, which is all the
    /// `va_arg` sequence has free. Both `src` and `dst` are cursors and are
    /// left past the object, so the caller must be finished with them; X17
    /// holds the end of the paired part and then shuttles the tail.
    pub(super) fn emit_block_copy_loop(&mut self, dst: Reg, src: Reg, bytes: ByteSize) {
        let pairs = ByteSize::new(bytes.get() & !15);
        let tail = ByteSize::new(bytes.get() & 15);
        if !pairs.is_zero() {
            self.push_lir(Aarch64Inst::Add {
                size: OperandSize::B64,
                src1: src,
                src2: GpOperand::Imm(pairs.to_i64()),
                dst: Reg::X17,
            });
            let top = self.next_unique_label("block_copy");
            self.push_lir(Aarch64Inst::Directive(Directive::BlockLabel(top.clone())));
            self.push_lir(Aarch64Inst::LdrFp {
                size: FpSize::Quad,
                addr: MemAddr::PostIndex {
                    base: src,
                    offset: 16,
                },
                dst: VReg::V16,
            });
            self.push_lir(Aarch64Inst::StrFp {
                size: FpSize::Quad,
                src: VReg::V16,
                addr: MemAddr::PostIndex {
                    base: dst,
                    offset: 16,
                },
            });
            self.push_lir(Aarch64Inst::Cmp {
                size: OperandSize::B64,
                src1: src,
                src2: GpOperand::Reg(Reg::X17),
            });
            self.push_lir(Aarch64Inst::BCond {
                cond: CondCode::Ult,
                target: top,
            });
        }
        // The cursors point at the tail, so its pieces are offsets from them.
        for (off, chunk) in crate::ir::memexpand::block_chunks(tail) {
            let size = OperandSize::from_bits(chunk.bits());
            self.push_lir(Aarch64Inst::Ldr {
                size,
                addr: MemAddr::BaseOffset {
                    base: src,
                    offset: off,
                },
                dst: Reg::X17,
            });
            self.push_lir(Aarch64Inst::Str {
                size,
                src: Reg::X17,
                addr: MemAddr::BaseOffset {
                    base: dst,
                    offset: off,
                },
            });
        }
    }

    /// Save callee-saved GP registers in pairs (or single if odd count)
    fn save_callee_saved_gp_regs(&mut self, total_frame: i64, callee_saved: &[Reg]) {
        let mut offset = self.layout.saves_at;
        let mut i = 0;
        while i < callee_saved.len() {
            if i + 1 < callee_saved.len() {
                self.push_lir(Aarch64Inst::Stp {
                    size: OperandSize::B64,
                    src1: callee_saved[i],
                    src2: callee_saved[i + 1],
                    addr: MemAddr::BaseOffset {
                        base: Reg::X29, // fp
                        offset,
                    },
                });
                self.push_cfi(Directive::cfi_offset(
                    callee_saved[i].name64(),
                    -(total_frame - offset),
                ));
                self.push_cfi(Directive::cfi_offset(
                    callee_saved[i + 1].name64(),
                    -(total_frame - offset - 8),
                ));
                i += 2;
            } else {
                self.push_lir(Aarch64Inst::Str {
                    size: OperandSize::B64,
                    src: callee_saved[i],
                    addr: MemAddr::BaseOffset {
                        base: Reg::X29, // fp
                        offset,
                    },
                });
                self.push_cfi(Directive::cfi_offset(
                    callee_saved[i].name64(),
                    -(total_frame - offset),
                ));
                i += 1;
            }
            offset += 16;
        }
    }

    /// The bytes a pair of callee-saved V registers takes in the frame:
    /// two `d` halves, or two whole `q` registers in a vector-PCS function.
    pub(super) fn fp_save_pair_bytes(&self) -> i64 {
        2 * if self.fp_save_size == FpSize::Quad {
            16
        } else {
            8
        }
    }

    /// Save callee-saved FP registers in pairs: d8-d15, or in a vector-PCS
    /// function those of q8-q23 it changes. The CFI names the D view, which
    /// is the register's low half and where its slot starts either way.
    fn save_callee_saved_fp_regs(
        &mut self,
        total_frame: i64,
        callee_saved_fp: &[VReg],
        start_offset: i64,
    ) {
        let size = self.fp_save_size;
        let reg_bytes = self.fp_save_pair_bytes() / 2;
        let mut offset = start_offset;
        let mut i = 0;
        while i < callee_saved_fp.len() {
            if i + 1 < callee_saved_fp.len() {
                self.push_lir(Aarch64Inst::StpFp {
                    size,
                    src1: callee_saved_fp[i],
                    src2: callee_saved_fp[i + 1],
                    addr: MemAddr::BaseOffset {
                        base: Reg::X29, // fp
                        offset,
                    },
                });
                self.push_cfi(Directive::cfi_offset(
                    callee_saved_fp[i].name_d(),
                    -(total_frame - offset),
                ));
                self.push_cfi(Directive::cfi_offset(
                    callee_saved_fp[i + 1].name_d(),
                    -(total_frame - offset - reg_bytes),
                ));
                i += 2;
            } else {
                self.push_lir(Aarch64Inst::StrFp {
                    size,
                    src: callee_saved_fp[i],
                    addr: MemAddr::BaseOffset {
                        base: Reg::X29, // fp
                        offset,
                    },
                });
                self.push_cfi(Directive::cfi_offset(
                    callee_saved_fp[i].name_d(),
                    -(total_frame - offset),
                ));
                i += 1;
            }
            offset += 2 * reg_bytes;
        }
    }

    /// Save argument registers to the register save area for variadic functions (Linux/FreeBSD)
    ///
    /// Layout, from `reg_save_area_offset`: x0-x7 (8 bytes each), then q0-q7
    /// (16 bytes each). `va_start` derives `__gr_top` / `__vr_top` from the
    /// ends of the two halves, and `__gr_offs` / `__vr_offs` count backwards
    /// from there, so the order here is what those offsets mean.
    fn emit_variadic_save_area(&mut self) {
        let arg_regs = Reg::arg_regs();
        for (i, reg) in arg_regs.iter().enumerate() {
            let offset = self.reg_save_area_offset + (i as i64 * 8);
            self.push_lir(Aarch64Inst::Str {
                size: OperandSize::B64,
                src: *reg,
                addr: MemAddr::BaseOffset {
                    base: Reg::X29, // fp
                    offset,
                },
            });
        }

        // The SIMD half stores whole q registers: a `long double` unnamed
        // argument is binary128 and occupies the full 16-byte slot.
        for (i, vreg) in VReg::arg_regs().iter().enumerate() {
            let offset = self.reg_save_area_offset + VA_GR_SAVE_BYTES + (i as i64 * 16);
            self.push_lir(Aarch64Inst::StrFp {
                size: FpSize::Quad,
                src: *vreg,
                addr: MemAddr::BaseOffset {
                    base: Reg::X29,
                    offset,
                },
            });
        }
    }

    /// Emit stores for arguments spilled from caller-saved registers to stack
    fn store_spilled_args(&mut self, alloc: &RegAlloc) {
        for spilled in alloc.spilled_args() {
            if let Some(gp_reg) = spilled.from_gp_reg {
                self.push_lir(Aarch64Inst::Str {
                    size: OperandSize::B64,
                    src: gp_reg,
                    addr: self.stack_mem(spilled.to_stack_offset),
                });
            } else if let Some(fp_reg) = spilled.from_fp_reg {
                // The recorded width, not a fixed eight bytes: `long double` is
                // binary128 here, and half of one was left behind.
                self.push_lir(Aarch64Inst::StrFp {
                    size: if spilled.bytes > 8 {
                        FpSize::Quad
                    } else {
                        FpSize::Double
                    },
                    src: fp_reg,
                    addr: self.stack_mem(spilled.to_stack_offset),
                });
            }
        }
    }

    /// Element size and FP width for a two-element floating-point argument.
    ///
    /// A `_Complex` and a two-element HFA are both passed in a V-register pair
    /// but their element sizes come from different places: the complex base
    /// type, or the ABI's HFA classification. `complex_fp_info` answers
    /// `(Double, 8)` for anything that is not complex -- including a
    /// `struct { float x, y; }`, whose elements are 4 bytes -- so using it for
    /// both copied HFAs at twice their stride, reading and writing 8 bytes
    /// past each end.
    fn two_element_fp_info(&self, typ: TypeId, types: &TypeTable) -> (FpSize, i64) {
        if types.is_complex_float(typ) {
            return complex_fp_info(types, &self.base.target, typ);
        }
        use crate::abi::HfaBase;
        let abi = get_abi_for_conv(CallingConv::C, &self.base.target);
        match abi.classify_param(typ, types) {
            ArgClass::Hfa { base, .. } => match base {
                HfaBase::Float16 => (FpSize::Half, 2),
                HfaBase::Float32 => (FpSize::Single, 4),
                HfaBase::Float64 | HfaBase::ShortVector64 => (FpSize::Double, 8),
                HfaBase::Float128 | HfaBase::ShortVector128 => (FpSize::Quad, 16),
            },
            _ => (FpSize::Double, 8),
        }
    }

    /// Copy an `elems`-element floating-point parameter that the caller laid
    /// on the stack into the local the body reads.
    fn copy_stacked_fp_elems_to_local(
        &mut self,
        func: &Function,
        param_idx: usize,
        typ: TypeId,
        types: &TypeTable,
        pseudo: PseudoId,
        elems: i64,
    ) {
        let param_name = &func.params[param_idx].0;
        let Some(local) = func.locals.get(param_name) else {
            return;
        };
        let Some(&Loc::Stack(local_off)) = self.locations.get_ref(local.sym) else {
            return;
        };
        // The incoming argument's slot, as assigned by allocate_arguments.
        // `IncomingArg`, not `Stack`: this one lives in the *caller's* frame,
        // and matching the wrong variant makes this return without emitting
        // the copy at all, leaving the parameter uninitialized.
        let Some(&Loc::IncomingArg(incoming_off)) = self.locations.get_ref(pseudo) else {
            return;
        };

        let (fp_size, elem_bytes) = self.two_element_fp_info(typ, types);

        for step in 0..elems {
            let delta = step * elem_bytes;
            self.push_lir(Aarch64Inst::LdrFp {
                size: fp_size,
                dst: VReg::V16,
                addr: self.incoming_mem_plus(incoming_off, delta),
            });
            self.push_lir(Aarch64Inst::StrFp {
                size: fp_size,
                src: VReg::V16,
                addr: self.stack_mem_plus(local_off, delta),
            });
        }
    }

    /// The register holding the address a complex `Ret` carries.
    ///
    /// X9 rather than X0: the caller-side helper can use X0 freely, but here
    /// X0 and X1 are the values being returned, and loading the address into
    /// X0 first would have the second load read its own result.
    fn complex_ret_address(&mut self, src: PseudoId) -> Reg {
        match self.get_location(src) {
            // Not returned as-is: the address often *is* in X0, and the first
            // load would then overwrite the base before the second read it.
            Loc::Reg(r) => {
                self.push_lir(Aarch64Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Reg(r),
                    dst: Reg::X9,
                });
                Reg::X9
            }
            ref l @ (Loc::Stack(_) | Loc::IncomingArg(_)) => {
                let mem = self.loc_mem(l).expect("complex return slot has an address");
                self.push_lir(Aarch64Inst::Ldr {
                    size: OperandSize::B64,
                    dst: Reg::X9,
                    addr: mem,
                });
                Reg::X9
            }
            _ => {
                self.emit_move(src, Reg::X9, Bits::new(64));
                Reg::X9
            }
        }
    }

    fn store_args_to_stack(&mut self, func: &Function, types: &TypeTable, alloc: &RegAlloc) {
        // AAPCS64: integer args in X0-X7, FP args in D0-D7 (separate counters)
        // Note: sret uses X8, so regular args still start at X0
        // Complex parameters use two consecutive FP registers (D0+D1, D2+D3, etc.)
        let arg_regs = Reg::arg_regs();
        let fp_arg_regs = VReg::arg_regs();
        let mut int_arg_idx = 0;
        let mut fp_arg_idx = 0;

        // Track which pseudos were already spilled via spill_args_across_calls
        let spilled_pseudos: HashSet<PseudoId> =
            alloc.spilled_args().iter().map(|s| s.pseudo).collect();

        let args = func.arg_types();
        let arg_pseudos = func.arg_pseudos();

        for (i, (_name, typ)) in func.params.iter().enumerate() {
            let is_complex = types.is_complex_float(*typ);
            let is_fp = types.is_float(*typ);
            // A composite of at most sixteen bytes that is not an HFA arrives
            // in consecutive X registers, and the prologue writes them into
            // the parameter's local -- the same arrangement the HFA arm below
            // uses. A GNU complex integer is such a composite, and joins this
            // path at *one* register as well as two: unlike a struct that
            // small, a complex value is always addressed rather than held, so
            // the single-register form needs the store too.
            let gp_regs: Option<usize> = if is_complex || is_fp {
                None
            } else if types.is_complex_integer(*typ)
                || matches!(types.kind(*typ), TypeKind::Struct | TypeKind::Union)
            {
                let abi = get_abi_for_conv(CallingConv::C, &self.base.target);
                match abi.classify_param(*typ, types) {
                    ArgClass::Direct { ref classes, .. }
                        if !classes.is_empty()
                            && classes.iter().all(|c| *c == crate::abi::RegClass::Integer)
                            && (classes.len() == 2 || types.is_complex_integer(*typ)) =>
                    {
                        Some(classes.len())
                    }
                    _ => None,
                }
            } else {
                None
            };
            // How many consecutive V registers this parameter arrives in, if
            // it arrives in V registers at all. A `_Complex` is two by
            // definition; a struct is whatever the ABI's HFA classification
            // says, which is one through four.
            let fp_reg_count: Option<usize> = if is_complex {
                Some(2)
            } else if !is_fp && matches!(types.kind(*typ), TypeKind::Struct | TypeKind::Union) {
                let abi = get_abi_for_conv(CallingConv::C, &self.base.target);
                match abi.classify_param(*typ, types) {
                    ArgClass::Hfa { count, .. } => Some(count as usize),
                    _ => None,
                }
            } else {
                None
            };

            // On the stack whatever registers are left, taking the general
            // registers with it; the body reads its pseudo where it lies.
            if self.stacked_arg_bytes(*typ, types).is_some() {
                int_arg_idx = arg_regs.len();
                continue;
            }

            // The pseudo for this argument; each early exit leaves the block.
            // With sret, params have arg_idx = i + 1, but still use arg_regs[i].
            'arg: {
                let Some(pseudo) = arg_pseudos.get(&args.arg_of_param(i)) else {
                    break 'arg;
                };
                // Skip pseudos already stored via spilled_args
                if spilled_pseudos.contains(&pseudo.id) {
                    // Still need to count this arg for register
                    // assignment tracking -- including stage C.10's
                    // rounding, which a run of general registers is
                    // subject to whether or not there is a store to
                    // emit for it.
                    if let Some(count) = fp_reg_count {
                        fp_arg_idx += count;
                    } else if is_fp {
                        fp_arg_idx += 1;
                    } else {
                        let n = gp_regs.unwrap_or(if types.is_plain_int128(*typ) { 2 } else { 1 });
                        int_arg_idx = match crate::abi::aapcs64::gr_run_start(
                            types,
                            *typ,
                            int_arg_idx,
                            n,
                            arg_regs.len(),
                        ) {
                            Some(start) => start + n,
                            None => arg_regs.len(),
                        };
                    }
                    break 'arg;
                }
                if let Some(gp_n) = gp_regs {
                    let param_name = &func.params[i].0;
                    let local_off = func
                        .locals
                        .get(param_name)
                        .and_then(|local| self.locations.get_ref(local.sym))
                        .and_then(|loc| match loc {
                            Loc::Stack(off) => Some(*off),
                            _ => None,
                        });
                    // Stage C.10 decides where the run starts: a
                    // 16-aligned composite skips an odd NGRN. Asking
                    // only whether `gp_n` registers were left made the
                    // prologue read a different pair than the caller
                    // wrote.
                    let run = crate::abi::aapcs64::gr_run_start(
                        types,
                        *typ,
                        int_arg_idx,
                        gp_n,
                        arg_regs.len(),
                    );
                    if let Some(start) = run {
                        int_arg_idx = start;
                    }
                    if let Some(local_off) = local_off {
                        if run.is_some() {
                            if gp_n == 2 {
                                self.push_lir(Aarch64Inst::Stp {
                                    size: OperandSize::B64,
                                    src1: arg_regs[int_arg_idx],
                                    src2: arg_regs[int_arg_idx + 1],
                                    addr: self.stack_mem(local_off),
                                });
                            } else {
                                // One register holding the whole value:
                                // `_Complex int` is eight bytes.
                                self.push_lir(Aarch64Inst::Str {
                                    size: OperandSize::B64,
                                    src: arg_regs[int_arg_idx],
                                    addr: self.stack_mem(local_off),
                                });
                            }
                        } else if let Some(&Loc::IncomingArg(incoming)) =
                            self.locations.get_ref(pseudo.id)
                        {
                            // Out of registers, so the caller laid the
                            // composite in its own frame. The prologue
                            // still has to copy it into the local the
                            // body reads, exactly as the spilled-HFA
                            // case does; without this the parameter was
                            // left uninitialized.
                            let bytes = crate::abi::checked_slot_size(
                                types.byte_size(*typ),
                                crate::arch::func_pos(func),
                                "a stacked parameter",
                            );
                            // A composite that reaches here is at most two
                            // eightbytes, so the run is bounded by the ABI;
                            // the widths are `block_chunks`'s so the tail of
                            // one that is not a multiple of eight is moved as
                            // wide as it is and no wider.
                            for (done, chunk) in crate::ir::memexpand::block_chunks(bytes) {
                                let size = OperandSize::from_bits(chunk.bits());
                                self.push_lir(Aarch64Inst::Ldr {
                                    size,
                                    addr: self.incoming_mem_plus(incoming, done),
                                    dst: Reg::X16,
                                });
                                self.push_lir(Aarch64Inst::Str {
                                    size,
                                    src: Reg::X16,
                                    addr: self.stack_mem_plus(local_off, done),
                                });
                            }
                        }
                    }
                    // Stage C.11: an argument that did not fit sets
                    // NGRN to 8, so nothing after it takes a register.
                    int_arg_idx = match run {
                        Some(start) => start + gp_n,
                        None => arg_regs.len(),
                    };
                } else if let Some(count) = fp_reg_count {
                    // Complex or HFA argument — `count` consecutive V registers
                    if fp_arg_idx + count <= fp_arg_regs.len() {
                        let param_name = &func.params[i].0;
                        if let Some(local) = func.locals.get(param_name) {
                            if let Some(&Loc::Stack(offset)) = self.locations.get_ref(local.sym) {
                                let (fp_size, elem_bytes) = self.two_element_fp_info(*typ, types);
                                for elem in 0..count {
                                    self.push_lir(Aarch64Inst::StrFp {
                                        size: fp_size,
                                        src: fp_arg_regs[fp_arg_idx + elem],
                                        addr: self.stack_mem_plus(offset, elem as i64 * elem_bytes),
                                    });
                                }
                            }
                        }
                    } else {
                        // AAPCS64 §6.4.2: the argument did not fit in
                        // the V registers, so the caller laid it on the
                        // stack. The prologue still has to copy it into
                        // the parameter's local, which is what the body
                        // reads. regalloc has already assigned the
                        // incoming slot; find it and shuttle both
                        // elements through V16.
                        self.copy_stacked_fp_elems_to_local(
                            func,
                            i,
                            *typ,
                            types,
                            pseudo.id,
                            count as i64,
                        );
                    }
                    fp_arg_idx += count;
                } else if is_fp {
                    // FP argument
                    if fp_arg_idx < fp_arg_regs.len() {
                        // From the type, not a `32 or else`
                        // guess: `long double` is binary128
                        // here, and storing it as a double
                        // dropped its top eight bytes, so the
                        // *second* such parameter came back
                        // truncated while the first, stored
                        // elsewhere, was whole. And from this
                        // target's width of it: binary128 on Linux,
                        // a double on Darwin, never x87's format.
                        let fp_size =
                            self.fp_size_from_type(Some(*typ), types.value_bits(*typ), types);
                        let from = fp_arg_regs[fp_arg_idx];
                        match self.locations.get_ref(pseudo.id) {
                            Some(Loc::Stack(offset)) => {
                                self.push_lir(Aarch64Inst::StrFp {
                                    size: fp_size,
                                    src: from,
                                    addr: self.stack_mem(*offset),
                                });
                            }
                            // Colored away from the register it arrived in,
                            // which a call it crosses overwrites: into one of
                            // V8-V15, never another argument's register.
                            // Moved as a double unless it is wider: `fmov` of
                            // a half register needs FEAT_FP16.
                            Some(&Loc::VReg(to)) if to != from => {
                                debug_assert!(!fp_arg_regs.contains(&to));
                                let size = if fp_size == FpSize::Quad {
                                    FpSize::Quad
                                } else {
                                    FpSize::Double
                                };
                                self.push_lir(Aarch64Inst::FmovReg {
                                    size,
                                    src: from,
                                    dst: to,
                                });
                            }
                            _ => {}
                        }
                    }
                    fp_arg_idx += 1;
                } else if types.is_plain_int128(*typ) {
                    // __int128 argument — uses TWO consecutive GP registers,
                    // even-aligned per AAPCS64 stage C.10, so an odd NGRN
                    // skips one. Asked through the same helper the caller
                    // and the allocator use: computing the pair here
                    // independently is how the prologue came to read a
                    // different pair than the caller wrote.
                    //
                    // Store to the arg pseudo's stack slot (allocated in
                    // allocate_arguments). The IR will Copy from arg
                    // pseudo → local variable.
                    if let Some(start) = crate::abi::aapcs64::gr_run_start(
                        types,
                        *typ,
                        int_arg_idx,
                        2,
                        arg_regs.len(),
                    ) {
                        int_arg_idx = start;
                        if let Some(Loc::Stack(offset)) = self.locations.get_ref(pseudo.id) {
                            self.push_lir(Aarch64Inst::Stp {
                                size: OperandSize::B64,
                                src1: arg_regs[int_arg_idx],
                                src2: arg_regs[int_arg_idx + 1],
                                addr: self.stack_mem(*offset),
                            });
                        }
                        int_arg_idx += 2;
                    } else {
                        // Stage C.11: NGRN becomes 8.
                        int_arg_idx = arg_regs.len();
                    }
                } else {
                    // GP argument
                    if int_arg_idx < arg_regs.len() {
                        if let Some(Loc::Stack(offset)) = self.locations.get_ref(pseudo.id) {
                            // Move from arg register to stack
                            self.push_lir(Aarch64Inst::Str {
                                size: OperandSize::B64,
                                src: arg_regs[int_arg_idx],
                                addr: self.stack_mem(*offset),
                            });
                        }
                    }
                    int_arg_idx += 1;
                }
            }
        }
    }

    /// Write two values into two distinct general registers at once.
    ///
    /// See `arch::lir::plan_pair_move` for the three cases. X9 is the
    /// scratch: it is caller-saved and the rest of this file already uses it
    /// to stage a return value.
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
                self.emit_move(s0, Reg::X9, Bits::new(64));
                self.emit_move(s1, d1, Bits::new(64));
                self.push_lir(Aarch64Inst::Mov {
                    size: OperandSize::B64,
                    dst: d0,
                    src: GpOperand::Reg(Reg::X9),
                });
            }
        }
    }

    /// Emit return instruction: move return value and emit epilogue
    pub(super) fn emit_ret(
        &mut self,
        insn: &Instruction,
        callee_saved: &[Reg],
        callee_saved_fp: &[VReg],
        types: &TypeTable,
    ) {
        // Move return value to x0 (integer), v0 (float), v0+v1 (complex/HFA-2) if present
        if let Some(&src) = insn.src.first() {
            let src_loc = self.get_location(src);
            let is_complex = insn.typ.is_some_and(|t| types.is_complex_float(t));
            // Decide by *type* first, not only by where the value happens to
            // sit. A `long double` produced by an rtlib call lands on the
            // stack, so a location-only test sent it out through emit_move and
            // returned it in x0 instead of q0.
            let is_fp = insn.typ.is_some_and(|t| types.is_float(t))
                || matches!(src_loc, Loc::VReg(_) | Loc::FImm(..));
            // Check for HFA-2 struct return (e.g., {double, double}).
            // Compute the HFA FP size once; None means not an HFA-2.
            let hfa_ret: Option<(FpSize, u8)> = if !is_complex {
                insn.typ.and_then(|t| {
                    let k = types.kind(t);
                    // No lower bound: a struct holding one `float`, `double`
                    // or `_Float16` is a one-element HFA and comes back in V0.
                    // Requiring more than eight bytes sent all three out
                    // through a general register, while the *caller* read the
                    // FP one -- so the two sides disagreed inside one
                    // translation unit.
                    // No size bound in either direction. A struct holding
                    // one `float`, `double` or `_Float16` is a one-element HFA
                    // and comes back in V0; four `double`s is a valid
                    // four-element HFA at thirty-two bytes, and capping this at
                    // sixteen sent it back as an address instead. The
                    // classifier is what decides -- it already applies the
                    // four-element limit.
                    if k == TypeKind::Struct || k == TypeKind::Union {
                        let abi = get_abi_for_conv(CallingConv::C, &self.base.target);
                        match abi.classify_return(t, types) {
                            ArgClass::Hfa { base, count } => {
                                use crate::abi::HfaBase;
                                Some((
                                    match base {
                                        HfaBase::Float16 => FpSize::Half,
                                        HfaBase::Float32 => FpSize::Single,
                                        HfaBase::Float64 | HfaBase::ShortVector64 => FpSize::Double,
                                        HfaBase::Float128 | HfaBase::ShortVector128 => FpSize::Quad,
                                    },
                                    count,
                                ))
                            }
                            _ => None,
                        }
                    } else {
                        None
                    }
                })
            } else {
                None
            };
            // A one-element HFA is one register holding the whole value, not a
            // pair. `struct { long double v; }` is that on aarch64 Linux, where
            // `long double` is binary128: moving it out of a general register
            // hit `a binary128 value does not fit one X register` and killed
            // the compiler.
            // Two elements through four: one V register each. Only the
            // two-element case was handled, so a three- or four-element HFA
            // fell through to the general-register return below and came back
            // as the address of the callee's own frame slot.
            let hfa_multi: Option<(FpSize, u8)> = hfa_ret.filter(|&(_, count)| count >= 2);

            // Derive return size from type to avoid 32-bit truncation
            let ret_typ = insn.typ;
            let ret_size = ret_typ
                .map_or(insn.size, |t| types.value_bits(t))
                .max(Bits::new(32));

            if let Some((fp_size, 1)) = hfa_ret {
                // One V register carries all of it. The linearizer hands the
                // two halves over as general registers, which is how a
                // sixteen-byte value reaches here; assemble them into the
                // register's two lanes, exactly as gcc does.
                if insn.src.len() == 2 {
                    self.emit_move(src, Reg::X9, Bits::new(64));
                    if fp_size == FpSize::Quad {
                        self.push_lir(Aarch64Inst::FmovFromGp {
                            size: FpSize::Double,
                            src: Reg::X9,
                            dst: VReg::V0,
                        });
                        if let Some(&src2) = insn.src.get(1) {
                            self.emit_move(src2, Reg::X9, Bits::new(64));
                            self.push_lir(Aarch64Inst::InsGpToVecD {
                                lane: 1,
                                src: Reg::X9,
                                dst: VReg::V0,
                            });
                        }
                    } else {
                        self.push_lir(Aarch64Inst::FmovFromGp {
                            size: fp_size,
                            src: Reg::X9,
                            dst: VReg::V0,
                        });
                    }
                } else {
                    let hfa_bits = insn.typ.map_or(Bits::ZERO, |t| types.value_bits(t));
                    match src_loc {
                        // Eight bytes or fewer, already loaded into a general
                        // register: move it across. This is the common shape --
                        // the linearizer loads a small struct's value rather
                        // than handing over its address -- and leaving it in
                        // `x0` is what made the callee and the caller, which
                        // reads `s0`/`d0`, disagree inside one program.
                        Loc::Reg(r) if hfa_bits <= Bits::new(64) => {
                            self.push_lir(Aarch64Inst::FmovFromGp {
                                size: fp_size,
                                src: r,
                                dst: VReg::V0,
                            });
                        }
                        // Eight bytes or fewer: the slot holds the value.
                        Loc::Stack(offset) if hfa_bits <= Bits::new(64) => {
                            self.push_lir(Aarch64Inst::LdrFp {
                                size: fp_size,
                                dst: VReg::V0,
                                addr: self.stack_mem(offset),
                            });
                        }
                        // Wider than a register, with its address already in
                        // one: load the value straight out of it.
                        Loc::Reg(r) => {
                            self.push_lir(Aarch64Inst::LdrFp {
                                size: fp_size,
                                dst: VReg::V0,
                                addr: MemAddr::BaseOffset { base: r, offset: 0 },
                            });
                        }
                        // Wider than a register: the slot holds its address.
                        Loc::Stack(offset) => {
                            self.push_lir(Aarch64Inst::Ldr {
                                size: OperandSize::B64,
                                dst: Reg::X9,
                                addr: self.stack_mem(offset),
                            });
                            self.push_lir(Aarch64Inst::LdrFp {
                                size: fp_size,
                                dst: VReg::V0,
                                addr: MemAddr::BaseOffset {
                                    base: Reg::X9,
                                    offset: 0,
                                },
                            });
                        }
                        _ => self.emit_move(src, Reg::X0, ret_size),
                    }
                }
            } else if let Some((fp_size, count)) = hfa_multi {
                let count = count as usize;
                let elem_offset = match fp_size {
                    FpSize::Half => 2,
                    FpSize::Single => 4,
                    FpSize::Quad => 16,
                    _ => 8,
                };
                let ret_regs = [VReg::V0, VReg::V1, VReg::V2, VReg::V3];
                if insn.src.len() == 2 && count == 2 {
                    // Two-source path: linearizer pre-loaded struct halves as integers.
                    // Move from GP registers to V0/V1 via FmovFromGp.
                    self.emit_move(src, Reg::X9, Bits::new(64));
                    self.push_lir(Aarch64Inst::FmovFromGp {
                        size: fp_size,
                        src: Reg::X9,
                        dst: VReg::V0,
                    });
                    if let Some(&src2) = insn.src.get(1) {
                        self.emit_move(src2, Reg::X9, Bits::new(64));
                        self.push_lir(Aarch64Inst::FmovFromGp {
                            size: fp_size,
                            src: Reg::X9,
                            dst: VReg::V1,
                        });
                    }
                } else {
                    // Single-source path: `src` locates the aggregate.
                    //
                    // Eight bytes or fewer, so the slot holds the value rather
                    // than a pointer to it -- `struct { _Float16 a, b; }` is
                    // four. Dereferencing the value's own bytes is what a
                    // two-element half-precision HFA started doing the moment
                    // it became an HFA at all.
                    let hfa_bits = insn.typ.map_or(Bits::ZERO, |t| types.value_bits(t));
                    match src_loc {
                        Loc::Stack(offset) if hfa_bits <= Bits::new(64) => {
                            for (i, &dst) in ret_regs[..count].iter().enumerate() {
                                self.push_lir(Aarch64Inst::LdrFp {
                                    size: fp_size,
                                    dst,
                                    addr: self.stack_field(offset, i as i64 * elem_offset),
                                });
                            }
                        }
                        Loc::Stack(offset) => {
                            self.push_lir(Aarch64Inst::Ldr {
                                size: OperandSize::B64,
                                dst: Reg::X9,
                                addr: self.stack_mem(offset),
                            });
                            for (i, &dst) in ret_regs[..count].iter().enumerate() {
                                self.push_lir(Aarch64Inst::LdrFp {
                                    size: fp_size,
                                    dst,
                                    addr: MemAddr::BaseOffset {
                                        base: Reg::X9,
                                        offset: i as i64 * elem_offset,
                                    },
                                });
                            }
                        }
                        // Eight bytes or fewer: the register holds the packed
                        // value, not a pointer to it, so the elements come out
                        // of it by shifting rather than by loading. Treating it
                        // as an address dereferenced the value's own bits.
                        Loc::Reg(r) if hfa_bits <= Bits::new(64) => {
                            for (i, &dst) in ret_regs[..count].iter().enumerate() {
                                let gp = if i == 0 {
                                    r
                                } else {
                                    self.push_lir(Aarch64Inst::Lsr {
                                        size: OperandSize::B64,
                                        src: r,
                                        amount: GpOperand::Imm(i as i64 * elem_offset * 8),
                                        dst: Reg::X9,
                                    });
                                    Reg::X9
                                };
                                self.push_lir(Aarch64Inst::FmovFromGp {
                                    size: fp_size,
                                    src: gp,
                                    dst,
                                });
                            }
                        }
                        Loc::Reg(r) => {
                            for (i, &dst) in ret_regs[..count].iter().enumerate() {
                                self.push_lir(Aarch64Inst::LdrFp {
                                    size: fp_size,
                                    dst,
                                    addr: MemAddr::BaseOffset {
                                        base: r,
                                        offset: i as i64 * elem_offset,
                                    },
                                });
                            }
                        }
                        _ => {}
                    }
                }
            } else if insn.returns_two_regs() {
                match insn.src.get(1).copied() {
                    Some(src2) => self.emit_gp_pair_move((src, Reg::X0), (src2, Reg::X1)),
                    None => self.emit_move(src, Reg::X0, Bits::new(64)),
                }
            } else if let Some(gp_n) =
                insn.typ
                    .filter(|t| types.is_complex_integer(*t))
                    .and_then(|t| {
                        let abi = get_abi_for_conv(CallingConv::C, &self.base.target);
                        match abi.classify_return(t, types) {
                            ArgClass::Direct { classes, .. } => Some(classes.len()),
                            _ => None,
                        }
                    })
            {
                // A GNU complex integer comes back in X0, or X0+X1 at sixteen
                // bytes. The `Ret` carries the value's address, as every
                // complex return does, so the halves are loaded out of it --
                // the integer arm below returned the pointer itself.
                let base = self.complex_ret_address(src);
                let ret_regs = [Reg::X0, Reg::X1];
                for (k, reg) in ret_regs.iter().take(gp_n).enumerate() {
                    self.push_lir(Aarch64Inst::Ldr {
                        size: OperandSize::B64,
                        dst: *reg,
                        addr: MemAddr::BaseOffset {
                            base,
                            offset: (k * 8) as i64,
                        },
                    });
                }
            } else if is_complex {
                let (fp_size, imag_offset) =
                    complex_fp_info(types, &self.base.target, insn.typ.unwrap());
                match src_loc {
                    Loc::Stack(offset) => {
                        self.push_lir(Aarch64Inst::Ldr {
                            size: OperandSize::B64,
                            dst: Reg::X9,
                            addr: self.stack_mem(offset),
                        });
                        self.push_lir(Aarch64Inst::LdrFp {
                            size: fp_size,
                            dst: VReg::V0,
                            addr: MemAddr::BaseOffset {
                                base: Reg::X9,
                                offset: 0,
                            },
                        });
                        self.push_lir(Aarch64Inst::LdrFp {
                            size: fp_size,
                            dst: VReg::V1,
                            addr: MemAddr::BaseOffset {
                                base: Reg::X9,
                                offset: imag_offset,
                            },
                        });
                    }
                    Loc::Reg(r) => {
                        self.push_lir(Aarch64Inst::LdrFp {
                            size: fp_size,
                            dst: VReg::V0,
                            addr: MemAddr::BaseOffset { base: r, offset: 0 },
                        });
                        self.push_lir(Aarch64Inst::LdrFp {
                            size: fp_size,
                            dst: VReg::V1,
                            addr: MemAddr::BaseOffset {
                                base: r,
                                offset: imag_offset,
                            },
                        });
                    }
                    _ => {}
                }
            // A *complex* `__int128` does not return this way: it is
            // thirty-two bytes, `classify_return` answers `Indirect`, and the
            // sret path has already written it through X8. Narrowed all the
            // same, so that no reader has to re-derive which of the two
            // `kind()` means here.
            } else if insn.typ.is_some_and(|t| types.is_plain_int128(t)) {
                // __int128 return: lo half → X0, hi half → X1
                let loc = self.get_location(src);
                if let Loc::Stack(offset) = loc {
                    let mem = self.stack_mem(offset);
                    self.push_lir(Aarch64Inst::Ldp {
                        size: OperandSize::B64,
                        addr: mem,
                        dst1: Reg::X0,
                        dst2: Reg::X1,
                    });
                } else if let Loc::Imm(v) = loc {
                    // A constant: both halves. The fallback below zeroed the
                    // high one, so `return (i128)1 << 100;` returned 0.
                    self.emit_mov_imm(Reg::X0, v as u64 as i64, Bits::new(64));
                    self.emit_mov_imm(Reg::X1, (v >> 64) as u64 as i64, Bits::new(64));
                } else {
                    // Fallback: load lo half to X0, zero X1
                    self.emit_move(src, Reg::X0, Bits::new(64));
                    self.push_lir(Aarch64Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Reg(Reg::Xzr),
                        dst: Reg::X1,
                    });
                }
            } else if is_fp {
                self.emit_fp_move(src, VReg::V0, insn.typ, ret_size, types);
            } else {
                self.emit_move(src, Reg::X0, ret_size);
            }
        }

        self.emit_stack_guard_check();

        // An epilogue can sit mid-function, with more of the body after it,
        // so its rules are bracketed: the body's come back after the `ret`.
        self.push_cfi(Directive::CfiRememberState);

        // Epilogue: reset SP to FP
        self.push_lir(Aarch64Inst::Mov {
            size: OperandSize::B64,
            src: GpOperand::Reg(Reg::X29),
            dst: Reg::SP,
        });
        // From here the CFA follows SP, since X29 is about to be reloaded.
        self.push_cfi(Directive::cfi_def_cfa("sp", self.frame_size));

        // Restore callee-saved registers. Each is described as restored once
        // reloaded: its slot is about to fall below SP, where a signal frame
        // may overwrite it.
        if self.frame_size > 16 {
            let mut offset = self.layout.saves_at;
            let mut i = 0;
            while i < callee_saved.len() {
                if i + 1 < callee_saved.len() {
                    self.push_lir(Aarch64Inst::Ldp {
                        size: OperandSize::B64,
                        addr: MemAddr::BaseOffset {
                            base: Reg::sp(),
                            offset,
                        },
                        dst1: callee_saved[i],
                        dst2: callee_saved[i + 1],
                    });
                    self.push_cfi(Directive::cfi_restore(callee_saved[i].name64()));
                    self.push_cfi(Directive::cfi_restore(callee_saved[i + 1].name64()));
                    i += 2;
                } else {
                    self.push_lir(Aarch64Inst::Ldr {
                        size: OperandSize::B64,
                        addr: MemAddr::BaseOffset {
                            base: Reg::sp(),
                            offset,
                        },
                        dst: callee_saved[i],
                    });
                    self.push_cfi(Directive::cfi_restore(callee_saved[i].name64()));
                    i += 1;
                }
                offset += 16;
            }

            // Restore FP callee-saved registers: d8-d15, or in a
            // vector-PCS function the q registers it saved.
            let size = self.fp_save_size;
            let pair_bytes = self.fp_save_pair_bytes();
            let mut i = 0;
            while i < callee_saved_fp.len() {
                if i + 1 < callee_saved_fp.len() {
                    self.push_lir(Aarch64Inst::LdpFp {
                        size,
                        addr: MemAddr::BaseOffset {
                            base: Reg::sp(),
                            offset,
                        },
                        dst1: callee_saved_fp[i],
                        dst2: callee_saved_fp[i + 1],
                    });
                    self.push_cfi(Directive::cfi_restore(callee_saved_fp[i].name_d()));
                    self.push_cfi(Directive::cfi_restore(callee_saved_fp[i + 1].name_d()));
                    i += 2;
                } else {
                    self.push_lir(Aarch64Inst::LdrFp {
                        size,
                        addr: MemAddr::BaseOffset {
                            base: Reg::sp(),
                            offset,
                        },
                        dst: callee_saved_fp[i],
                    });
                    self.push_cfi(Directive::cfi_restore(callee_saved_fp[i].name_d()));
                    i += 1;
                }
                offset += pair_bytes;
            }
        }

        // Restore fp/lr and deallocate stack
        // AArch64 ldp post-indexed addressing has a limited offset range: [-512, 504]
        const MAX_LDP_OFFSET: i64 = 504;
        let dealloc = self.frame_size;

        if let Some(copy) = self.layout.record_copy {
            // A protected function's copy, above the canary.
            self.push_lir(Aarch64Inst::Ldp {
                size: OperandSize::B64,
                addr: MemAddr::BaseOffset {
                    base: Reg::sp(),
                    offset: copy,
                },
                dst1: Reg::fp(),
                dst2: Reg::lr(),
            });
            self.push_cfi(Directive::cfi_restore("x30"));
            self.push_cfi(Directive::cfi_restore("x29"));
            self.emit_sp_adjust(dealloc, dealloc);
        } else if dealloc <= MAX_LDP_OFFSET {
            // Combined restore and deallocate: ldp x29, x30, [sp], #N
            self.push_lir(Aarch64Inst::Ldp {
                size: OperandSize::B64,
                addr: MemAddr::PostIndex {
                    base: Reg::sp(),
                    offset: dealloc,
                },
                dst1: Reg::fp(),
                dst2: Reg::lr(),
            });
            self.push_cfi(Directive::cfi_restore("x30"));
            self.push_cfi(Directive::cfi_restore("x29"));
            self.push_cfi(Directive::CfiDefCfaOffset(0));
        } else {
            // Large frame: separate ldp and add
            // ldp x29, x30, [sp]
            self.push_lir(Aarch64Inst::Ldp {
                size: OperandSize::B64,
                addr: MemAddr::Base(Reg::sp()),
                dst1: Reg::fp(),
                dst2: Reg::lr(),
            });
            self.push_cfi(Directive::cfi_restore("x30"));
            self.push_cfi(Directive::cfi_restore("x29"));
            self.emit_sp_adjust(dealloc, dealloc);
        }
        self.emit_return_authentication();
        self.push_lir(Aarch64Inst::Ret);
        self.push_cfi(Directive::CfiRestoreState);
    }

    /// Load the stack-protector guard into `dst`: the global
    /// `__stack_chk_guard`, through the GOT on every OS. glibc defines it
    /// in the dynamic loader, where only the GOT reaches it, and gcc's
    /// PIC sequence is this one.
    fn emit_load_stack_guard(&mut self, dst: Reg) {
        let sym = Symbol::extern_sym(crate::arch::stack_protect::GUARD_SYMBOL);
        self.push_lir(Aarch64Inst::AdrpGotPage {
            sym: sym.clone(),
            dst,
        });
        self.push_lir(Aarch64Inst::LdrSymGotPageOff {
            sym,
            base: dst,
            dst,
        });
        self.push_lir(Aarch64Inst::Ldr {
            size: OperandSize::B64,
            addr: MemAddr::Base(dst),
            dst,
        });
    }

    /// Copy the guard into the canary slot, after the prologue, through the
    /// scratch X16, which is cleared after.
    fn emit_stack_guard_set(&mut self) {
        let Some(slot) = self.stack_guard else {
            return;
        };
        self.emit_load_stack_guard(Reg::X16);
        self.push_lir(Aarch64Inst::Str {
            size: OperandSize::B64,
            src: Reg::X16,
            addr: self.stack_mem(slot),
        });
        self.push_lir(Aarch64Inst::Mov {
            size: OperandSize::B64,
            src: GpOperand::Reg(Reg::Xzr),
            dst: Reg::X16,
        });
    }

    /// Compare the canary with the guard before an epilogue, and call
    /// `__stack_chk_fail` -- which does not return -- when they differ. The
    /// return value is already in its registers, so only the scratch X16
    /// and X17 and the flags are written.
    fn emit_stack_guard_check(&mut self) {
        let Some(slot) = self.stack_guard else {
            return;
        };
        self.push_lir(Aarch64Inst::Ldr {
            size: OperandSize::B64,
            addr: self.stack_mem(slot),
            dst: Reg::X16,
        });
        self.emit_load_stack_guard(Reg::X17);
        self.push_lir(Aarch64Inst::Cmp {
            size: OperandSize::B64,
            src1: Reg::X16,
            src2: GpOperand::Reg(Reg::X17),
        });
        let intact = self.next_unique_label("ssp_ok");
        self.push_lir(Aarch64Inst::BCond {
            cond: CondCode::Eq,
            target: intact.clone(),
        });
        self.push_lir(Aarch64Inst::Bl {
            target: crate::arch::lir::CallTarget::Direct(Symbol::global(
                crate::arch::stack_protect::FAIL_SYMBOL,
            )),
        });
        self.push_lir(Aarch64Inst::Directive(Directive::BlockLabel(intact)));
    }
}

#[cfg(test)]
mod tests {
    use super::FrameLayout;

    /// Without a canary the layout is the ordinary one: record, saves,
    /// locals, variadic area.
    #[test]
    fn frame_layout_unguarded() {
        let (l, va, total) = FrameLayout::of(false, 32, 40, 192);
        assert_eq!((l.saves_at, l.locals_base, l.record_copy), (16, 48, None));
        assert_eq!((va, total), (96, 288));
        assert_eq!(l.locals_top, 96);
        let (l, _, total) = FrameLayout::of(false, 16, 8, 0);
        assert_eq!((total, l.locals_top), (48, 48));
    }

    /// With one, the locals sit right over the bottom record and everything
    /// the epilogue reloads lies above them and the variadic area.
    #[test]
    fn frame_layout_guarded() {
        let (l, va, total) = FrameLayout::of(true, 32, 40, 192);
        assert_eq!((l.locals_base, l.locals_top), (16, 64));
        assert_eq!(va, 64);
        assert_eq!(l.saves_at, 64 + 192);
        assert_eq!(l.record_copy, Some(64 + 192 + 32));
        assert_eq!(total, 64 + 192 + 32 + 16);
        assert_eq!(total % 16, 0);
    }
}
