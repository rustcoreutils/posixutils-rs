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

use crate::abi::{get_abi, Abi, ArgClass, RegClass};
use crate::arch::codegen::is_variadic_function;
use crate::arch::lir::{
    complex_fp_info, complex_sse_regs, eightbyte_bytes, plan_pair_move, CallTarget, CondCode,
    Directive, FpSize, Label, OperandSize, PairMove, Symbol,
};
use crate::arch::x86_64::codegen::X86_64CodeGen;
use crate::arch::x86_64::lir::{GpOperand, MemAddr, ShiftCount, X86Inst, XmmOperand};
use crate::arch::x86_64::regalloc::{spend_arg_regs, FrameBase, Loc, Reg, RegAlloc, XmmReg};
use crate::ir::{Function, Instruction, PseudoId, PseudoKind};
use crate::types::{TypeId, TypeKind, TypeTable};
use crate::units::{Bits, ByteSize};
use std::collections::HashSet;

impl X86_64CodeGen {
    /// Store a register-pair struct parameter into its local.
    ///
    /// Two eightbytes arrive in two registers -- both general, or one of each,
    /// in the order the ABI class vector gives. The parameter's local is the
    /// storage the body reads, so the prologue writes them there; the
    /// linearizer deliberately emits no copy for these.
    #[allow(clippy::too_many_arguments)]
    fn store_reg_pair_param_to_local(
        &mut self,
        func: &Function,
        param_idx: usize,
        pseudo: PseudoId,
        classes: &[crate::abi::RegClass],
        int_arg_idx: &mut usize,
        fp_arg_idx: &mut usize,
        int_arg_regs: &[Reg],
        fp_arg_regs: &[XmmReg],
        type_size: ByteSize,
    ) {
        let gp_needed = classes
            .iter()
            .filter(|c| **c != crate::abi::RegClass::Sse)
            .count();
        let sse_needed = classes.len() - gp_needed;
        // Out of registers: the caller left the bytes in the incoming argument
        // area instead, so copy them from there.
        if *int_arg_idx + gp_needed > int_arg_regs.len()
            || *fp_arg_idx + sse_needed > fp_arg_regs.len()
        {
            self.copy_incoming_arg_to_local(func, &func.params[param_idx].0, pseudo, type_size);
            return;
        }

        // Spend the registers first. The argument occupies them whether or
        // not there is anywhere left to put it: at -O an unread parameter has
        // no local, and returning here without charging for it made the next
        // floating-point argument read the register this one arrived in.
        let pair_start_int = *int_arg_idx;
        let pair_start_fp = *fp_arg_idx;
        spend_arg_regs(int_arg_idx, gp_needed, int_arg_regs.len());
        spend_arg_regs(fp_arg_idx, sse_needed, fp_arg_regs.len());

        let param_name = &func.params[param_idx].0;
        let Some(local) = func.locals.get(param_name) else {
            return;
        };
        let Some(&Loc::Stack(offset)) = self.locations.get_ref(local.sym) else {
            return;
        };

        // The last eightbyte of a composite whose size is not a multiple of
        // eight holds fewer bytes than the register carrying it.
        let mut next_int = pair_start_int;
        let mut next_fp = pair_start_fp;
        for (i, class) in classes.iter().enumerate() {
            let at = ByteSize::from_usize(i * 8);
            let bytes = eightbyte_bytes(type_size, at);
            if bytes.is_zero() {
                continue;
            }
            let at = at.to_i64();
            if *class == crate::abi::RegClass::Sse {
                let src = fp_arg_regs[next_fp];
                next_fp += 1;
                self.store_sse_bytes_to_local(src, offset, at, bytes);
            } else {
                let src = int_arg_regs[next_int];
                next_int += 1;
                self.store_reg_bytes_to_local(src, offset, at, bytes);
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
        if let Some(size) = FpSize::exact_sse_store(bytes) {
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
        // Local labels are derived from this and are compiler-internal, so
        // they take the plain name: a verbatim asm-label marker belongs only
        // on the symbol the assembler is asked for.
        self.base.current_fn = crate::arch::lir::undecorated(&func.name).to_string();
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
        // values from a previous function can never leak (X86-8).
        self.stack_alloc_size = 0;
        self.named_gp_regs = 0;
        self.named_fp_regs = 0;
        self.named_incoming_end = 16;
        // Pad callee_saved_offset to multiple of 16 so that 16-byte-aligned
        // stack_offset values produce 16-byte-aligned final addresses.
        // rbp is 16-aligned (ABI), so -(padded_offset + aligned_stack_offset) is also aligned.
        // An `ms_abi` function's XMM save area sits below the pushes, in
        // the same region, so the locals start below it.
        self.callee_saved_offset = ((self.callee_saved_regs.len() as i64 * 8) + 15) & !15;
        if !self.win64_xmm_saves.is_empty() {
            self.callee_saved_offset += 16 * self.win64_xmm_saves.len() as i64;
        }

        // For variadic functions, we need extra space for the register save area
        // 6 GP regs * 8 bytes = 48 bytes for GP registers
        // 8 XMM regs * 16 bytes = 128 bytes for FP registers
        // Total = 176 bytes
        //
        // Not for an `ms_abi` one, whose variadic arguments are all in
        // memory once its prologue homes the register positions.
        let sysv_variadic = is_variadic && !win64;
        let reg_save_area_size: i64 = if sysv_variadic { 176 } else { 0 };
        self.reg_save_area_offset = if sysv_variadic {
            // The register save area will be at the end of the stack frame
            self.callee_saved_offset + stack_size + reg_save_area_size
        } else {
            0
        };

        // Emit function header (directives, label, CFI start)
        let first = self.base.lir_buffer.len();
        let x86 = &self.base.target.x86;
        self.push_lir(X86Inst::BranchModes {
            indirect: func.branches.indirect.unwrap_or(x86.indirect_branch),
            ret: func.branches.ret.unwrap_or(x86.function_return),
        });
        self.emit_function_header(func);

        // Emit prologue (push rbp, callee-saved regs, allocate stack)
        let homes = if win64 {
            crate::arch::x86_64::win64::homed_positions(func, types, is_variadic)
        } else {
            Vec::new()
        };
        self.base.landing_pads.enter(&func.name);
        if self.base.landing_pads.entry(&func.name) {
            self.push_lir(X86Inst::Endbr64);
        }
        for directive in self.base.patchable_entry(func, false) {
            self.push_lir(X86Inst::Directive(directive));
        }
        self.emit_profile_call(func, true);
        self.emit_prologue(stack_size, reg_save_area_size, &homes);
        self.emit_profile_call(func, false);
        self.base.check_frame_size(stack_size + reg_save_area_size);
        let frame_bytes = self.prologue_bytes();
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
        for block in &func.blocks {
            self.emit_block(block, types);
        }
        self.base.record_stack_usage(func, frame_bytes);

        // CFI: End procedure
        if self.base.cfi.emitted() {
            self.push_lir(X86Inst::Directive(Directive::CfiEndProc));
        }
        self.base.eh_end_function();

        // The label `DW_AT_high_pc` names, before `.size` so it marks the end
        // of the code rather than a point after the directive.
        if self.base.emit_debug {
            let end = format!(".Lfunc_end_{}", self.base.current_fn);
            self.push_lir(X86Inst::Directive(Directive::local_label(&end)));
            self.collect_fn_die(func, types, end);
        }

        // `.size f, .-f`: without it the symbol records st_size = 0 and a
        // debugger cannot tell which function owns an address inside it.
        self.push_lir(X86Inst::Directive(Directive::size_to_here(&func.name)));
        self.fill_cleared_regs(func, types, first);
    }

    /// Record what `-g` has to say about this function.
    ///
    /// Only here can it be said: a variable's home is the register allocator's
    /// answer for *this* function, and `self.locations` is overwritten by the
    /// next one. A local with no stack slot -- promoted to a register, or gone
    /// entirely -- gets no location rather than a made-up one.
    fn collect_fn_die(&mut self, func: &Function, types: &TypeTable, end_label: String) {
        let local_loc = |cg: &Self, sym: PseudoId| match cg.locations.get_ref(sym) {
            Some(Loc::Stack(off)) => match cg.stack_mem(*off) {
                MemAddr::BaseOffset { base, offset } => Some(crate::arch::dwarf::VarLocation {
                    reg: base.dwarf_number(),
                    offset,
                }),
                _ => None,
            },
            _ => None,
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

    /// Emit function header directives (text section, visibility, type, label, CFI start)
    fn emit_function_header(&mut self, func: &Function) {
        let (is_static, name) = (func.is_static, func.name.as_str());
        self.push_lir(X86Inst::Directive(Directive::Blank));
        self.push_lir(X86Inst::Directive(Directive::Text));

        // A named section replaces .text for this function.
        if let Some(section) = self.base.function_section(func) {
            self.push_lir(X86Inst::Directive(section));
        }

        // Skip .globl for static functions (internal linkage)
        if !is_static {
            if func.symbol_attrs.weak {
                self.push_lir(X86Inst::Directive(Directive::Weak(
                    Symbol::global(name),
                    crate::arch::lir::WeakKind::Definition,
                )));
            } else {
                self.push_lir(X86Inst::Directive(Directive::global(name)));
            }
        }
        if let Some(how) = &func.symbol_attrs.visibility {
            self.push_lir(X86Inst::Directive(Directive::Visibility(
                Symbol::global(name),
                how.clone(),
            )));
        }

        // ELF-only type (handled by Directive::emit which skips on macOS)
        self.push_lir(X86Inst::Directive(Directive::type_func(name)));

        // x86-64 code has no alignment of its own; `aligned(N)` and the
        // `-f` alignment options ask for one.
        for directive in self.base.function_alignment(func, 0) {
            self.push_lir(X86Inst::Directive(directive));
        }
        for directive in self.base.patchable_entry(func, true) {
            self.push_lir(X86Inst::Directive(directive));
        }

        // Function label
        self.push_lir(X86Inst::Directive(Directive::global_label(name)));

        // The line the prologue belongs to, before the procedure starts --
        // otherwise the function's entry address has no row in the line table
        // and a debugger cannot place a breakpoint on the function at all.
        self.base.emit_function_entry_loc(func);

        // CFI: Start procedure (enables stack unwinding for this function)
        if self.base.cfi.emitted() {
            self.push_lir(X86Inst::Directive(Directive::CfiStartProc));
        }
        self.base.eh_begin_function(func, self.pic_mode);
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

    /// Emit function prologue: push rbp, save callee-saved registers, allocate stack
    ///
    /// `homes` are the register positions an `ms_abi` function spills to its
    /// shadow area, first of all.
    fn emit_prologue(
        &mut self,
        stack_size: i64,
        reg_save_area_size: i64,
        homes: &[(usize, crate::arch::x86_64::win64::PositionReg)],
    ) {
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

        // Allocate stack space for locals + callee-saved padding + register save area
        // callee_saved_offset is already padded to 16; use it instead of raw pushed bytes
        let total_stack = stack_size + self.callee_saved_offset + reg_save_area_size;
        // Ensure 16-byte alignment
        let aligned_stack = (total_stack + 15) & !15;
        // Subtract only what `%rsp` has already moved by: the pushes, and an
        // `ms_abi` function's XMM save area below them.
        let pushed = self.callee_saved_regs.len() as i64 * 8 + self.win64_xmm_area_bytes();
        let alloc_size = aligned_stack - pushed;
        // An over-aligned frame addresses each local as `%rsp + (alloc_size -
        // slot)`. The `andq` below makes `%rsp` itself a multiple of the
        // alignment and the allocator makes each slot one, so the address is
        // aligned only if `alloc_size` is too -- and it is a 16-byte-rounded
        // total less eight bytes per pushed register, so an odd number of
        // callee-saved pushes left every over-aligned local off by eight.
        let alloc_size = if let FrameBase::Aligned { align, .. } = self.frame_base {
            let align = i64::from(align);
            (alloc_size + align - 1) & !(align - 1)
        } else {
            alloc_size
        };
        // Under `-fstack-clash-protection` an over-aligned frame rounds
        // `%rsp` first, probed, and then allocates, so that the allocation
        // starts from a probed stack pointer. `alloc_size` is a multiple of
        // the alignment, so the order leaves `%rsp` where it would be.
        let probing = self.base.stack_clash.is_some();
        if let (true, FrameBase::Aligned { align, .. }) = (probing, self.frame_base) {
            self.emit_probed_realignment(align);
        }
        self.emit_frame_allocation(alloc_size);

        // Dynamic stack alignment for locals with alignment > 16.
        // After sub, emit andq to force RSP to the required alignment, then
        // latch that value into the frame base register.
        //
        // The latch is the point. `%rsp` holds the right address only until
        // something moves it -- `alloca`, which the inliner can splice into a
        // caller that has none -- and every local was measured from it. The
        // base register is written once here and read for the rest of the
        // function, so a moving `%rsp` no longer reaches the locals. The
        // epilogue restores `%rsp` from `%rbp` and pops the base back, so
        // nothing else has to know.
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

        // What a dynamically aligned frame addresses its locals from.
        self.stack_alloc_size = alloc_size;
    }

    /// How far below the caller's stack pointer the prologue leaves `%rsp`,
    /// by gcc's `-fstack-usage` measure: the return address, the saved
    /// `%rbp`, the pushed registers and an `ms_abi` XMM save area, the
    /// `subq`, and the most an over-aligned frame's `andq` can take -- the
    /// alignment less what `%rsp` is already known to be aligned to, `%rbp`
    /// being aligned as the stack is on entry.
    fn prologue_bytes(&self) -> i64 {
        let pushed = self.callee_saved_regs.len() as i64 * 8 + self.win64_xmm_area_bytes();
        let below_rbp = pushed + self.stack_alloc_size;
        let realign = match self.frame_base {
            FrameBase::Aligned { align, .. } => {
                let entry = i64::from(self.base.target.x86.incoming_stack_align());
                // The largest power of two dividing both.
                let known = 1i64 << (below_rbp | entry).trailing_zeros();
                i64::from(align) - known
            }
            _ => 0,
        };
        16 + below_rbp + realign.max(0)
    }

    /// Re-establish an over-aligned frame's base register from `%rbp` alone,
    /// where a `__builtin_longjmp` resumes and nothing but `%rbp` and `%rsp`
    /// is restored. The value is the one the prologue latched: `%rsp` just
    /// after its `subq` is `%rbp` less what was pushed and what was
    /// allocated, and the `andq` rounds that down.
    pub(super) fn emit_frame_base_latch_from_rbp(&mut self) {
        let FrameBase::Aligned { reg, align } = self.frame_base else {
            return;
        };
        let pushed = self.callee_saved_regs.len() as i64 * 8 + self.win64_xmm_area_bytes();
        self.push_lir(X86Inst::Lea {
            addr: MemAddr::BaseOffset {
                base: Reg::Rbp,
                offset: -(pushed + self.stack_alloc_size),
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
        // AMD64 ABI: rdi at offset 0, rsi at offset 8, rdx at offset 16, etc.
        let int_arg_regs = Reg::arg_regs();
        // Save all 6 GP argument registers at their ABI-specified offsets
        for (i, reg) in int_arg_regs.iter().enumerate() {
            // offset from rbp = reg_save_area_offset - (i * 8)
            // reg at ABI offset i*8 relative to reg_save_area base
            let offset = self.reg_save_area_offset - (i as i64 * 8);
            self.push_lir(X86Inst::Mov {
                size: OperandSize::B64,
                src: GpOperand::Reg(*reg),
                dst: GpOperand::Mem(MemAddr::BaseOffset {
                    base: Reg::Rbp,
                    offset: -offset,
                }),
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
            // XMM save area starts at offset 48 from reg_save_area base
            // Each slot is 16 bytes: base_offset = reg_save_area_offset - 48 - (i * 16)
            let offset = self.reg_save_area_offset - 48 - (i as i64 * 16);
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
                size: FpSize::Quad,
                src: XmmOperand::Reg(*xmm),
                dst: XmmOperand::Mem(MemAddr::BaseOffset {
                    base: Reg::Rbp,
                    offset: -offset,
                }),
            });
        }
    }

    /// Charge one parameter against the argument registers, emitting nothing.
    ///
    /// Which register an argument arrives in is a property of the *signature*:
    /// every parameter ahead of it spends its registers whether or not the
    /// body ever reads it. So this has to be applied to a parameter the
    /// prologue has no store to make for -- one spilled elsewhere, or one
    /// optimised away entirely -- or every floating-point argument behind it
    /// is read from a register one too low.
    fn advance_arg_regs(
        typ: TypeId,
        types: &TypeTable,
        int_arg_idx: &mut usize,
        fp_arg_idx: &mut usize,
        int_arg_reg_count: usize,
        fp_arg_reg_count: usize,
    ) {
        // See `param_is_ignored`: nothing to advance for a zero-sized type.
        if crate::abi::param_is_ignored(typ, types) {
            return;
        }
        let is_complex = types.is_complex_float(typ);
        let kind = types.kind(typ);
        let is_aggregate = !is_complex
            && (kind == crate::types::TypeKind::Struct || kind == crate::types::TypeKind::Union);

        if is_complex {
            spend_arg_regs(fp_arg_idx, complex_sse_regs(types, typ), fp_arg_reg_count);
        } else if types.is_plain_int128(typ) {
            // Only when it actually took the pair: 3.2.3 step 5 leaves the
            // registers it did not fit in available to later arguments.
            if *int_arg_idx + 1 < int_arg_reg_count {
                spend_arg_regs(int_arg_idx, 2, int_arg_reg_count);
            }
        } else if is_aggregate {
            // The class, not the size. Asking whether the aggregate was
            // larger than eight bytes sent `struct { float a, b; }` -- one
            // whole XMM by its class -- to the general-register tally.
            let abi = crate::abi::SysVAmd64Abi;
            match abi.classify_param(typ, types) {
                crate::abi::ArgClass::Direct { ref classes, .. } => {
                    let sse = classes
                        .iter()
                        .filter(|c| **c == crate::abi::RegClass::Sse)
                        .count();
                    let gp = classes
                        .iter()
                        .filter(|c| **c == crate::abi::RegClass::Integer)
                        .count();
                    spend_arg_regs(fp_arg_idx, sse, fp_arg_reg_count);
                    spend_arg_regs(int_arg_idx, gp, int_arg_reg_count);
                }
                _ => spend_arg_regs(int_arg_idx, 1, int_arg_reg_count),
            }
        } else if kind == crate::types::TypeKind::LongDouble {
            // Passed in memory; spends no XMM register.
        } else if types.is_float(typ) {
            spend_arg_regs(fp_arg_idx, 1, fp_arg_reg_count);
        } else {
            spend_arg_regs(int_arg_idx, 1, int_arg_reg_count);
        }
    }

    /// Move arguments from registers to their allocated stack locations
    fn store_args_to_stack(&mut self, func: &Function, types: &TypeTable, alloc: &RegAlloc) {
        // System V AMD64 ABI: integer args in RDI, RSI, RDX, RCX, R8, R9
        //                     FP args in XMM0-XMM7 (separate counters)
        let int_arg_regs = Reg::arg_regs();
        let fp_arg_regs = XmmReg::arg_regs();
        let mut int_arg_idx = 0;
        let mut fp_arg_idx = 0;
        // Track incoming stack arg position (after saved RBP + return addr = 16)

        // Track which pseudos were already spilled via spill_args_across_calls
        // to avoid double-storing them here
        let spilled_pseudos: HashSet<PseudoId> = alloc
            .spilled_args()
            .iter()
            .map(|s| s.pseudo)
            .chain(alloc.spilled_xmm_args().iter().map(|s| s.pseudo))
            .collect();

        // A hidden return pointer (for functions returning large structs) is
        // `Arg(0)` and shifts every declared parameter one `Arg` along.
        let args = func.arg_types();
        let arg_pseudos = func.arg_pseudos();

        // If there's a hidden return pointer, it takes RDI, so params start from RSI
        if args.sret.is_some() {
            int_arg_idx = 1;
        }

        for (i, (_name, typ)) in func.params.iter().enumerate() {
            // An unread parameter still spends its registers. At -O its pseudo
            // is gone, and walking only the surviving pseudos charged nothing
            // for it, so `g(MIX unused, D2 f)` read `f` from the pair the
            // dead argument was still occupying.
            if crate::abi::param_is_memory_class(*typ, types) {
                continue;
            }
            if !arg_pseudos.contains_key(&args.arg_of_param(i)) {
                Self::advance_arg_regs(
                    *typ,
                    types,
                    &mut int_arg_idx,
                    &mut fp_arg_idx,
                    int_arg_regs.len(),
                    fp_arg_regs.len(),
                );
                continue;
            }
            // The pseudo for this argument; each early exit leaves the block.
            'arg: {
                let Some(pseudo) = arg_pseudos.get(&args.arg_of_param(i)) else {
                    break 'arg;
                };
                // A MEMORY-class struct arrives on the stack by
                // value and uses no GP register — skip it entirely.
                let type_size = types.byte_size(*typ);
                let is_large_struct_param = crate::abi::param_is_memory_class(*typ, types);
                if is_large_struct_param {
                    break 'arg;
                }

                // Skip pseudos already stored via spilled_args
                if spilled_pseudos.contains(&pseudo.id) {
                    // Still need to count this arg for register
                    // assignment tracking.
                    Self::advance_arg_regs(
                        *typ,
                        types,
                        &mut int_arg_idx,
                        &mut fp_arg_idx,
                        int_arg_regs.len(),
                        fp_arg_regs.len(),
                    );
                    break 'arg;
                }
                let is_fp = types.is_float(*typ);
                let is_complex = types.is_complex_float(*typ);
                // An all-SSE struct, and the number of registers it
                // takes: two doubles take two, a lone binary128 takes
                // one whole register for all sixteen bytes.
                let sse_struct = crate::abi::sse_struct_regs(*typ, types);
                let is_two_sse_struct = sse_struct.is_some();
                // How many SSE registers this argument actually occupies.
                // A complex type depends on its base (see
                // `complex_sse_regs`).
                let sse_regs = if let Some(n) = sse_struct {
                    n
                } else if is_complex {
                    complex_sse_regs(types, *typ)
                } else {
                    0
                };

                // Two eightbytes in two registers, at least one of
                // them general. The all-SSE shapes are handled by the
                // block below; this is the integer and mixed remainder.
                if let Some(classes) = crate::abi::struct_param_classes(*typ, types) {
                    if !is_two_sse_struct {
                        self.store_reg_pair_param_to_local(
                            func,
                            i,
                            pseudo.id,
                            &classes,
                            &mut int_arg_idx,
                            &mut fp_arg_idx,
                            int_arg_regs,
                            fp_arg_regs,
                            type_size,
                        );
                        break 'arg;
                    }
                }

                if (is_complex || is_two_sse_struct) && sse_regs > 0 {
                    // Look up the local variable (same name as param) for stack location
                    if fp_arg_idx + sse_regs > fp_arg_regs.len() {
                        // Spilled: the caller wrote the value into the
                        // incoming argument area, so copy it into the
                        // local rather than reading registers that hold
                        // something else.
                        self.copy_incoming_arg_to_local(
                            func,
                            &func.params[i].0,
                            pseudo.id,
                            type_size,
                        );
                        // A memory-class argument consumes no XMM
                        // registers; the ones it did not fit in stay
                        // available to the arguments that follow.
                        break 'arg;
                    }
                    {
                        // Find the local for this parameter by name
                        let param_name = &func.params[i].0;
                        if let Some(local) = func.locals.get(param_name) {
                            if let Some(Loc::Stack(offset)) = self.locations.get_ref(local.sym) {
                                let offset = *offset;
                                let total = type_size;
                                if sse_struct.is_some() {
                                    // An all-SSE aggregate: each register
                                    // holds the eightbyte it was classified
                                    // for, and the last one holds only what
                                    // is left of the object. `sse_regs` is
                                    // one for a lone binary128 -- SSE+SSEUP,
                                    // sixteen bytes in one register -- and
                                    // two for a pair of eightbytes, whose
                                    // second is four bytes of a twelve-byte
                                    // struct and not eight. Giving both the
                                    // same width wrote four bytes past it.
                                    for reg in 0..sse_regs {
                                        let at = ByteSize::from_usize(reg * 8);
                                        let bytes = if sse_regs == 1 {
                                            total.min(ByteSize::new(16))
                                        } else {
                                            eightbyte_bytes(total, at)
                                        };
                                        if bytes.is_zero() {
                                            continue;
                                        }
                                        self.store_sse_bytes_to_local(
                                            fp_arg_regs[fp_arg_idx + reg],
                                            offset,
                                            at.to_i64(),
                                            bytes,
                                        );
                                    }
                                } else {
                                    // A complex value: two elements of the
                                    // same width at the base type's stride.
                                    // `float _Complex` is one eightbyte with
                                    // both halves in it, so a 64-bit store
                                    // writes all of it.
                                    let (fp_size, imag_offset) =
                                        complex_fp_info(types, &self.base.target, *typ);
                                    if sse_regs == 1 {
                                        self.push_lir(X86Inst::MovFp {
                                            size: FpSize::Double,
                                            src: XmmOperand::Reg(fp_arg_regs[fp_arg_idx]),
                                            dst: XmmOperand::Mem(self.stack_mem(offset)),
                                        });
                                    } else {
                                        // Store real part from first XMM register
                                        self.push_lir(X86Inst::MovFp {
                                            size: fp_size,
                                            src: XmmOperand::Reg(fp_arg_regs[fp_arg_idx]),
                                            dst: XmmOperand::Mem(self.stack_mem(offset)),
                                        });
                                        // Store imag part from second XMM register
                                        self.push_lir(X86Inst::MovFp {
                                            size: fp_size,
                                            src: XmmOperand::Reg(fp_arg_regs[fp_arg_idx + 1]),
                                            dst: XmmOperand::Mem(
                                                self.stack_mem(offset - imag_offset),
                                            ),
                                        });
                                    }
                                }
                            }
                        }
                    }
                    spend_arg_regs(&mut fp_arg_idx, sse_regs, fp_arg_regs.len());
                } else if types.kind(*typ) == crate::types::TypeKind::LongDouble {
                    // Long double is passed on the stack per System V AMD64 ABI
                    // No XMM register move needed - already at IncomingArg offset
                    // Don't increment fp_arg_idx - long double doesn't use XMM
                } else if is_fp {
                    // FP argument (float/double)
                    if fp_arg_idx < fp_arg_regs.len() {
                        if let Some(Loc::Stack(offset)) = self.locations.get_ref(pseudo.id) {
                            // Move from FP arg register to stack
                            // From the type: a `__float128` argument
                            // arrives as a whole XMM, and storing it
                            // as a `double` dropped its top half.
                            let fp_size = self.fp_format(Some(*typ), types.value_bits(*typ), types);
                            self.push_lir(X86Inst::MovFp {
                                size: fp_size,
                                src: XmmOperand::Reg(fp_arg_regs[fp_arg_idx]),
                                dst: XmmOperand::Mem(self.stack_mem(*offset)),
                            });
                        }
                    }
                    spend_arg_regs(&mut fp_arg_idx, 1, fp_arg_regs.len());
                } else if types.is_plain_int128(*typ) {
                    // __int128 argument — uses TWO consecutive GP registers
                    // Store to the arg pseudo's stack slot (allocated by regalloc)
                    let int128_in_regs = int_arg_idx + 1 < int_arg_regs.len();
                    let pair_start = int_arg_idx;
                    if int128_in_regs {
                        spend_arg_regs(&mut int_arg_idx, 2, int_arg_regs.len());
                        if let Some(loc) = self.locations.get(pseudo.id) {
                            // Store lo half from first GP register
                            self.push_lir(X86Inst::Mov {
                                size: OperandSize::B64,
                                src: GpOperand::Reg(int_arg_regs[pair_start]),
                                dst: GpOperand::Mem(self.int128_lo_mem_loc(&loc)),
                            });
                            // Store hi half from second GP register
                            self.push_lir(X86Inst::Mov {
                                size: OperandSize::B64,
                                src: GpOperand::Reg(int_arg_regs[pair_start + 1]),
                                dst: GpOperand::Mem(self.int128_hi_mem_loc(&loc)),
                            });
                        }
                    } else {
                        // Stack-passed int128: copy from incoming arg area
                        // to the local stack slot. The allocator laid the
                        // incoming area out and recorded where this one
                        // landed; recomputing it here with a second
                        // counter -- which only this arm advanced -- read
                        // the preceding argument as soon as anything else
                        // was stacked.
                        let incoming_stack_offset = alloc
                            .int128_incoming(pseudo.id)
                            .expect("stack-passed __int128 has an incoming offset");
                        if let Some(loc) = self.locations.get(pseudo.id) {
                            // Load lo from incoming, store to local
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
                                dst: GpOperand::Mem(self.int128_lo_mem_loc(&loc)),
                            });
                            // Load hi from incoming, store to local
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
                                dst: GpOperand::Mem(self.int128_hi_mem_loc(&loc)),
                            });
                        }
                        // No advance here: 3.2.3 step 5 sends an
                        // argument that does not fit to memory *whole*,
                        // consuming no registers, so the ones it did
                        // not fit in remain for later arguments. The
                        // allocator applies the same rule, and the two
                        // have to agree on which register a following
                        // argument arrives in.
                    }
                } else {
                    // Integer argument
                    if int_arg_idx < int_arg_regs.len() {
                        if let Some(Loc::Stack(offset)) = self.locations.get_ref(pseudo.id) {
                            // Move from arg register to stack
                            self.push_lir(X86Inst::Mov {
                                size: OperandSize::B64,
                                src: GpOperand::Reg(int_arg_regs[int_arg_idx]),
                                dst: GpOperand::Mem(self.stack_mem(*offset)),
                            });
                        }
                    }
                    spend_arg_regs(&mut int_arg_idx, 1, int_arg_regs.len());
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
        self.emit_epilogue();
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
            let is_complex = insn.typ.is_some_and(|t| {
                types.is_complex_float(t) && crate::arch::lir::complex_sse_regs(types, t) > 0
            });
            // `long double _Complex` is COMPLEX_X87: st(0) and st(1), never
            // XMM. It needs its own arm — `is_float` deliberately excludes
            // complex types, so it never reaches the FP path below. Asked of
            // the classification: "no SSE registers" is also what a MEMORY
            // `_Float128 _Complex` answers, and it is returned through the
            // hidden pointer, not the FPU.
            let is_complex_x87 = insn.typ.is_some_and(|t| {
                types.is_complex_float(t)
                    && matches!(
                        get_abi(&self.base.target).classify_return(t, types),
                        ArgClass::X87 { .. }
                    )
            });
            let is_fp = matches!(src_loc, Loc::Xmm(_) | Loc::FImm(..))
                || insn.typ.is_some_and(|t| types.is_float(t));

            // Check if return type is a struct/union
            let ret_typ = insn.typ;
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
                    size: FpSize::for_sse_aggregate(ret_size),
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
                                            self.emit_fp_move(s, xmm, FpSize::Double);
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
                                            size: FpSize::Double,
                                            src: XmmOperand::Mem(self.stack_mem(offset)),
                                            dst: XmmOperand::Reg(XmmReg::Xmm0),
                                        });
                                        self.push_lir(X86Inst::MovFp {
                                            size: FpSize::Double,
                                            src: XmmOperand::Mem(self.stack_mem(offset - 8)),
                                            dst: XmmOperand::Reg(XmmReg::Xmm1),
                                        });
                                    }
                                    Loc::Reg(r) => {
                                        self.push_lir(X86Inst::MovFp {
                                            size: FpSize::Double,
                                            src: XmmOperand::Mem(MemAddr::BaseOffset {
                                                base: r,
                                                offset: 0,
                                            }),
                                            dst: XmmOperand::Reg(XmmReg::Xmm0),
                                        });
                                        self.push_lir(X86Inst::MovFp {
                                            size: FpSize::Double,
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
                                let fp_size = FpSize::for_sse_aggregate(size_bits);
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
                .typ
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
                    complex_fp_info(types, &self.base.target, insn.typ.unwrap());
                let is_float_complex = fp_size == FpSize::Single;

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
                                size: FpSize::Double, // 64-bit movq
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
                                size: FpSize::Double, // 64-bit movq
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
                let base = types.complex_base(insn.typ.unwrap());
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
                    .typ
                    .is_some_and(|t| types.kind(t) == TypeKind::LongDouble);
                if is_longdouble {
                    // Load long double to x87 ST(0) for return
                    let src_addr = self.get_x87_mem_addr(*src);
                    self.push_lir(X86Inst::X87Load { addr: src_addr });
                } else {
                    // Use type-aware size for FP return
                    let fp_typ = insn.typ.expect("FP return must have type");
                    let fp_size = types.value_bits(fp_typ).max(Bits::new(32));
                    let fp_fmt = self.fp_format(Some(fp_typ), fp_size, types);
                    self.emit_fp_move(*src, XmmReg::Xmm0, fp_fmt);
                }
            } else if ret_typ.is_some_and(|t| types.is_plain_int128(t)) {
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
            }
        }
    }

    /// Restore what the prologue saved, and return.
    ///
    /// An epilogue can sit mid-function, with more of the body after it, so
    /// its rules are bracketed: the body's come back after the `ret`.
    fn emit_epilogue(&mut self) {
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
        self.push_lir(X86Inst::Ret);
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
        use crate::arch::lir::EmitAsm;
        use crate::arch::x86_64::lir::ClearedReg;
        let zero = self.base.fn_shape.zero_regs;
        if !zero.on {
            return;
        }
        // What the function's code names, read off its assembly.
        let mut named: HashSet<String> = HashSet::new();
        let mut text = String::new();
        for inst in &self.base.lir_buffer[first..] {
            if !matches!(inst, X86Inst::ClearRegs { .. }) {
                inst.emit(&self.base.target, &mut text);
            }
        }
        let mut rest = text.as_str();
        while let Some(at) = rest.find('%') {
            rest = &rest[at + 1..];
            let end = rest
                .find(|c: char| !c.is_ascii_alphanumeric())
                .unwrap_or(rest.len());
            named.insert(rest[..end].to_string());
            rest = &rest[end..];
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
            // `%al`'s high twin `%ah`, for the four registers that have one.
            let low = &r.name8()[1..];
            let high = (low.len() == 2).then(|| format!("{}h", &low[..1]));
            [r.name64(), r.name32(), r.name16(), r.name8()]
                .iter()
                .any(|n| named.contains(&n[1..]))
                || high.is_some_and(|h| named.contains(&h))
        };
        let xmm_used = |x: XmmReg| named.contains(&x.name()[1..]);
        let x87_used = named.iter().any(|n| n.starts_with("st"));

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
            target: CallTarget::Direct(Symbol::global(crate::arch::stack_protect::FAIL_SYMBOL)),
        });
        self.push_lir(X86Inst::Directive(Directive::BlockLabel(intact)));
    }
}
