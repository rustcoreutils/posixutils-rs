//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// x86-64 inline assembly: operand substitution, constraint classification
// and the moves that place operands where a constraint demands
//

use crate::arch::asm_constraints::{
    canonical_int, AsmOperandClass, AsmRegClass, FlagCondition, X87Slot,
};
use crate::arch::codegen::{impossible_constant, AsmOperandValue};
use crate::arch::lir::{plan_parallel_moves, Directive, FpFormat, Label, MoveStep, OperandSize};
use crate::arch::x86_64::codegen::X86_64CodeGen;
use crate::arch::x86_64::lir::{GpOperand, MemAddr, X86Inst};
use crate::arch::x86_64::regalloc::{asm_pinned_regs, Loc, Reg, XmmReg};
use crate::ir::{AsmConstraint, AsmData, Instruction, PseudoId};
use crate::units::Bits;

/// Everything the two operand-building passes accumulate before any code is
/// emitted, bundled because both passes touch nearly all of it: as separate
/// locals they were fourteen of them, and threading those through a helper
/// meant a fourteen-parameter signature.
struct AsmOperandBuild {
    slots: Vec<crate::arch::AsmOperandSlot<Reg>>,
    /// Outputs to move out of a specific register once the template has run:
    /// (output index, specific register, actual location, size in bits).
    output_moves: Vec<(usize, Reg, Loc, Bits)>,
    /// Inputs to move into a specific register before the template runs:
    /// (specific register, actual location, size in bits).
    input_moves: Vec<(Reg, Loc, Bits)>,
    /// Allocated registers that collided with a reserved one, and the temp
    /// standing in for them: (original, temp, location to restore, size).
    remap_setup: Vec<(Reg, Reg, Loc, Bits)>,
    remap_restore: Vec<(Reg, Reg, Loc, Bits)>,
    /// Pseudos already given a temp register, so a `"+r"` operand whose input
    /// and output share a pseudo reuses one rather than taking two.
    pseudo_to_temp: std::collections::HashMap<PseudoId, Reg>,
    /// Free general registers computed by the allocator for this `Opcode::Asm`
    /// instruction (neither live across nor holding any operand).
    free_regs: Vec<Reg>,
    used_regs: std::collections::HashSet<Reg>,
    /// The XMM registers this statement may spend on SSE-class operands,
    /// most-preferred last so `pop` hands them out in order.  Shared by both
    /// passes so an in-and-out pair cannot hand the same register to both.
    sse_scratch: Vec<XmmReg>,
    /// SSE outputs to copy back once the template has run:
    /// (scratch register, destination, operand size in bits).
    sse_output_moves: Vec<(XmmReg, Loc, Bits)>,
    /// SSE read-write (`"+x"`) operands whose current value must reach the
    /// scratch before the template runs: (scratch, source pseudo, size).
    sse_input_moves: Vec<(XmmReg, PseudoId, Bits)>,
    /// Pseudos already given an SSE scratch, so a tied `"+x"` input reuses its
    /// output's register rather than taking a second one.
    pseudo_to_xmm: std::collections::HashMap<PseudoId, XmmReg>,
    /// x87 operands live on the FP stack rather than in a register, so they
    /// are not given one: each is pushed before the template and the result
    /// popped back after, and the template names them `%st` and `%st(1)`.
    ///
    /// `t` is st(0) and `u` is st(1), so the deepest is pushed first for `t`
    /// to end up on top. Collected in operand order -- where a tied input
    /// comes after the inputs it sits above -- and ordered at emit time.
    x87_pushes: Vec<X87Operand>,
    /// Set only when there is an output to write back to, so a template that
    /// consumes its operand (`fistpl` on a `"t"` input) leaves nothing to
    /// store. A pure `"=t"` output is not pushed -- the template supplies the
    /// value, as `fldz` does; a tied input (`"+t"`, or a `"0"` naming it) is.
    /// Carries the output's index, which a tied input names.
    x87_store: Option<(usize, X87Operand)>,
    x87_slots: usize,
    /// Flag outputs, read off the flags once the template has run:
    /// (condition, destination, operand size in bits).
    flag_outputs: Vec<(FlagCondition, Loc, Bits)>,
    /// Tied non-memory outputs placed in memory (e.g. spilled `"+rm"`):
    /// `(output_loc, input_loc, size)` copied before the template runs.
    mem_input_moves: Vec<(Loc, Loc, Bits)>,
    /// Where the statement's frame operands past 32 bits are addressed
    /// from, if it has any.
    far_anchor: Option<FarAnchor>,
}

/// The frame address the function's far scratch holds while the template
/// runs: `disp` bytes from `base`. A memory operand in the frame whose
/// displacement no 32-bit field holds -- a far local, or a value spilled to
/// a far slot and handed to a constraint that takes memory -- is written
/// `d(%scratch)`, `d` its distance from this address, which fits for every
/// operand within two gigabytes of the first.
///
/// The far scratch is the one register free to hold it: the allocator gives
/// it to no value, and picks it from registers the statement neither
/// clobbers nor pins (`far_scratch_of`). It is loaded after every input is
/// in place, since an input moved from a far slot goes through it too.
#[derive(Clone, Copy)]
struct FarAnchor {
    base: Reg,
    disp: i64,
}

/// One operand on the x87 register stack.
#[derive(Clone, Copy)]
struct X87Operand {
    /// Depth on the stack while the template runs: 0 is `%st`.
    depth: usize,
    pseudo: PseudoId,
    /// Operand width in bits: 32 and 64 are `float` and `double`, anything
    /// wider an x87 `long double`.
    size: Bits,
}

/// The x87 stack slot an operand's class asks for: `f` any of it, `t` its
/// top and `u` the register below. On x86 these are not SSE classes.
///
/// The register allocator asks the same question, so that an x87 operand
/// gets a floating-point home -- and a `long double` one a stack slot, the
/// only place an 80-bit value can live -- rather than a general register.
fn x87_slot(class: &AsmOperandClass) -> Option<X87Slot> {
    match class.reg {
        Some(AsmRegClass::X87(slot)) => Some(slot),
        _ => None,
    }
}

/// The class a template substitution follows: a tied input's is the output's
/// it names.
fn effective_class<'a>(asm: &'a AsmData, c: &'a AsmConstraint) -> &'a AsmOperandClass {
    match c.matching_output {
        Some(i) if i < asm.outputs.len() => &asm.outputs[i].class,
        _ => &c.class,
    }
}

/// The operands of an `asm` that live on the x87 stack: not in memory, and
/// with an x87 constraint -- a tied input's being the output it names.
pub(super) fn x87_operands(asm: &AsmData) -> impl Iterator<Item = &AsmConstraint> {
    asm.outputs
        .iter()
        .chain(&asm.inputs)
        .filter(|c| !c.is_memory() && x87_slot(effective_class(asm, c)).is_some())
}

/// The operands of `asm` that sit in an SSE register: an `"x"` one, or one
/// tied to such an output.
pub(super) fn sse_operands(asm: &AsmData) -> impl Iterator<Item = &AsmConstraint> {
    asm.outputs
        .iter()
        .chain(&asm.inputs)
        .filter(|c| !c.is_memory() && requires_sse(effective_class(asm, c)))
}

/// The memory operand `mem` of asm operand `c`, through the segment of the
/// address space its object is in: `%gs:var(%rip)`.
fn through_segment(c: &AsmConstraint, mem: String) -> String {
    match c.addr_space {
        crate::types::AddressSpace::Generic => mem,
        crate::types::AddressSpace::SegFs => format!("%fs:{mem}"),
        crate::types::AddressSpace::SegGs => format!("%gs:{mem}"),
    }
}

/// Whether the class offers a general register.
fn takes_gp_register(class: &AsmOperandClass) -> bool {
    matches!(
        class.reg,
        Some(AsmRegClass::General | AsmRegClass::Pinned(_) | AsmRegClass::HighByte)
    )
}

/// Whether the class asks for a general register and offers no memory: a
/// value that lives in memory must be loaded into one.
fn requires_gp_register(class: &AsmOperandClass) -> bool {
    takes_gp_register(class) && class.mem.is_none()
}

/// Whether the class asks for an SSE register specifically.
///
/// Separate from `requires_gp_register`, which is about the general
/// registers: an operand can be spilled to the stack and still satisfy
/// `"x"`, but it cannot be handed over as a general register.
fn requires_sse(class: &AsmOperandClass) -> bool {
    class.reg == Some(AsmRegClass::Vector)
}

impl AsmOperandBuild {
    fn new(
        asm_data: &AsmData,
        reserved_regs: &std::collections::HashSet<Reg>,
        free_regs: Vec<Reg>,
        operand_regs: impl IntoIterator<Item = Reg>,
    ) -> Self {
        let operand_count = asm_data.outputs.len() + asm_data.inputs.len();
        Self {
            slots: Vec::with_capacity(operand_count),
            output_moves: Vec::with_capacity(asm_data.outputs.len()),
            input_moves: Vec::with_capacity(asm_data.inputs.len()),
            remap_setup: Vec::with_capacity(operand_count),
            remap_restore: Vec::with_capacity(operand_count),
            pseudo_to_temp: std::collections::HashMap::new(),
            free_regs,
            // A register the statement clobbers or an operand already lives
            // in is no temp: the template would destroy what it holds.
            used_regs: reserved_regs
                .iter()
                .copied()
                .chain(operand_regs)
                .chain(
                    asm_data
                        .clobbers
                        .iter()
                        .filter_map(|c| crate::arch::x86_64::regalloc::parse_gp_clobber_name(c)),
                )
                .collect(),
            // Xmm15 is the primary scratch and Xmm14 the secondary, the same
            // pair `float.rs` uses for its own scratch needs.
            sse_scratch: vec![XmmReg::Xmm14, XmmReg::Xmm15],
            sse_output_moves: Vec::new(),
            sse_input_moves: Vec::new(),
            pseudo_to_xmm: std::collections::HashMap::new(),
            x87_pushes: Vec::new(),
            x87_store: None,
            x87_slots: 0,
            flag_outputs: Vec::new(),
            mem_input_moves: Vec::new(),
            far_anchor: None,
        }
    }
}

/// A temp register for an operand the allocator gave no register of its own,
/// drawn from the registers the allocator proved free at this `Opcode::Asm`
/// instruction (not live across, not holding any operand, not pinned or
/// clobbered, and not an unsaved callee-saved register). Running out is an
/// error, not a guess.
fn find_temp_reg(
    free_regs: &[Reg],
    reserved: &std::collections::HashSet<Reg>,
    used: &std::collections::HashSet<Reg>,
    pos: Option<crate::diag::Position>,
) -> Reg {
    for &r in free_regs {
        if !reserved.contains(&r) && !used.contains(&r) {
            return r;
        }
    }
    crate::arch::codegen::report_asm_registers_exhausted(pos);
    Reg::R10
}

impl X86_64CodeGen {
    /// Emit inline assembly. A statement is reported on once for each thing
    /// wrong with it, as gcc does, however many of its operands run into it.
    pub(super) fn emit_inline_asm(&mut self, insn: &Instruction) {
        crate::diag::each_once(|| self.emit_inline_asm_statement(insn));
    }

    fn emit_inline_asm_statement(&mut self, insn: &Instruction) {
        let asm_data = match &insn.extra().asm_data {
            Some(data) => data.as_ref(),
            None => return,
        };

        let pins = asm_pinned_regs(asm_data);
        Self::check_high_byte_pins(insn, asm_data, &pins);
        let reserved_regs: std::collections::HashSet<Reg> =
            pins.iter().flatten().copied().collect();
        let free_regs = self
            .asm_free_regs
            .get(&self.insn_pos)
            .cloned()
            .unwrap_or_else(|| vec![Reg::R10, Reg::R11]);
        let operand_regs: Vec<Reg> = asm_data
            .outputs
            .iter()
            .chain(&asm_data.inputs)
            .filter_map(|c| match self.get_location(c.pseudo) {
                Loc::Reg(r) => Some(r),
                _ => None,
            })
            .collect();
        let mut build = AsmOperandBuild::new(asm_data, &reserved_regs, free_regs, operand_regs);
        self.build_output_slots(insn, asm_data, &pins, &reserved_regs, &mut build);
        self.build_input_slots(insn, asm_data, &pins, &reserved_regs, &mut build);
        self.emit_asm_prologue_moves(&mut build);
        let trampolines = self.asm_goto_trampolines(asm_data, &build);
        self.emit_asm_template(insn, asm_data, &build, &trampolines);
        self.emit_asm_epilogue_moves(insn, asm_data, &build, &trampolines);
    }

    /// For an `asm goto` that needs post-template epilogue work (moved
    /// outputs, SSE/x87 write-backs, or flag outputs), create a private
    /// trampoline label per goto target: the template jumps to the trampoline,
    /// which performs the same output moves and flag reads as the fall-through
    /// before jumping to the target block. Outputs are valid on every path out
    /// of an `asm goto` (gcc's rule since gcc 11). Empty when no epilogue work
    /// is needed.
    fn asm_goto_trampolines(
        &mut self,
        asm_data: &AsmData,
        build: &AsmOperandBuild,
    ) -> Vec<(Label, Label)> {
        if asm_data.goto_labels.is_empty() || !Self::asm_has_epilogue_work(build) {
            return Vec::new();
        }
        asm_data
            .goto_labels
            .iter()
            .map(|(bb, _)| {
                let id = self.unique_label_counter;
                self.unique_label_counter += 1;
                (
                    Label::internal("asm_goto_tramp", id),
                    Label::block(&self.base.current_fn, bb.0),
                )
            })
            .collect()
    }

    fn asm_has_epilogue_work(build: &AsmOperandBuild) -> bool {
        let moved = build
            .output_moves
            .iter()
            .any(|(_, r, loc, _)| *loc != Loc::Reg(*r))
            || !build.remap_restore.is_empty()
            || !build.sse_output_moves.is_empty()
            || build.x87_store.is_some();
        moved || !build.flag_outputs.is_empty()
    }

    /// A `Q` operand left without a register: the statement pins or
    /// clobbers all four with a high byte. gcc reports the same.
    fn check_high_byte_pins(insn: &Instruction, asm_data: &AsmData, pins: &[Option<Reg>]) {
        let operands = asm_data.outputs.iter().chain(&asm_data.inputs);
        if operands
            .zip(pins)
            .any(|(c, pin)| c.class.reg == Some(AsmRegClass::HighByte) && pin.is_none())
        {
            crate::diag::error(
                insn.pos.unwrap_or_default(),
                "no register with a high byte is left for a `Q` asm operand",
            );
        }
    }

    /// Build the substitution slot for each output operand, recording the
    /// moves that have to run after the template.
    fn build_output_slots(
        &mut self,
        insn: &Instruction,
        asm_data: &AsmData,
        pins: &[Option<Reg>],
        reserved_regs: &std::collections::HashSet<Reg>,
        build: &mut AsmOperandBuild,
    ) {
        let AsmOperandBuild {
            slots,
            output_moves,
            input_moves,
            remap_restore,
            pseudo_to_temp,
            free_regs,
            used_regs,
            sse_scratch,
            sse_output_moves,
            x87_store,
            x87_slots,
            pseudo_to_xmm,
            flag_outputs,
            far_anchor,
            ..
        } = build;
        // Process output operands (they go first: %0, %1, etc.)
        for (idx, output) in asm_data.outputs.iter().enumerate() {
            let loc = self.get_location(output.pseudo);
            let op_size = output.size;
            let op_name = output.name.clone();
            // Helper to build the slot with the shared per-operand
            // context already filled in. Each branch supplies the
            // (reg, mem) pair appropriate for its outcome.
            let mk = |value: AsmOperandValue<Reg>| crate::arch::AsmOperandSlot {
                value,
                size: op_size,
                name: op_name.clone(),
            };

            // A flag output takes no register: its value is read off the
            // flags once the template has run.
            if let Some(cond) = output.class.flag {
                slots.push(mk(AsmOperandValue::Flag));
                flag_outputs.push((cond, loc, op_size));
                continue;
            }

            // An operand pinned to one register
            if let Some(specific_reg) = pins[idx] {
                // Output goes to specific register, then we'll move to actual loc after asm
                slots.push(mk(AsmOperandValue::Reg(specific_reg)));
                // Only need to move if actual loc is different from specific reg
                if loc != Loc::Reg(specific_reg) {
                    output_moves.push((idx, specific_reg, loc, op_size));
                }
            } else {
                let requires_reg = requires_gp_register(&output.class);
                let requires_mem = output.is_memory();
                // An x87-class output. Written back off the FP stack once
                // the template has run; a read-write `"+t"` is also pushed
                // before it, by its tied input, while a pure `"=t"` takes
                // its value from the template.
                if let Some(slot) = x87_slot(&output.class) {
                    let depth = Self::x87_depth(slot, x87_slots);
                    let operand = X87Operand {
                        depth,
                        pseudo: output.pseudo,
                        size: op_size,
                    };
                    if x87_store.is_some() {
                        // `x87_store` holds one operand. A second output
                        // would overwrite it and the first result would be
                        // dropped on the floor, with the stack depth no
                        // longer matching what the template left.
                        crate::diag::error(
                            insn.pos.unwrap_or_default(),
                            "only one x87 asm output is supported in one asm \
                             statement",
                        );
                    } else if Self::x87_output_home(&loc, op_size) {
                        *x87_store = Some((idx, operand));
                    } else {
                        crate::diag::error(
                            insn.pos.unwrap_or_default(),
                            "an x87 asm output cannot be written back to this \
                             location",
                        );
                    }
                    slots.push(mk(AsmOperandValue::RegName(Self::x87_slot_name(depth))));
                    continue;
                }
                // No specific register - use allocated location
                match loc {
                    // Memory-class output (`"=m"(x)`/`"+m"(*p)`). Without
                    // this arm the template substitutes `%eax` for an address
                    // held in a register, and `addl $1, %0` increments the
                    // address bits instead of the value at that address.
                    _ if requires_mem => {
                        let mem_str = self.asm_memory_slot(
                            output.pseudo,
                            output.offset,
                            &loc,
                            free_regs,
                            reserved_regs,
                            used_regs,
                            input_moves,
                            far_anchor,
                            insn.pos,
                        );
                        slots.push(mk(AsmOperandValue::Mem(through_segment(output, mem_str))));
                    }
                    _ if requires_sse(&output.class) => {
                        match sse_scratch.pop() {
                            Some(xmm) => {
                                slots.push(mk(AsmOperandValue::RegName(xmm.name().to_string())));
                                pseudo_to_xmm.insert(output.pseudo, xmm);
                                // Copied back once the template has run. A
                                // `Loc::Xmm` destination would already be the
                                // right place, but the pseudo is only ever
                                // given one by accident today, so the move is
                                // unconditional and `emit_fp_move_from_xmm`
                                // makes a same-register copy a no-op.
                                sse_output_moves.push((xmm, loc.clone(), op_size));
                            }
                            None => {
                                crate::diag::error(
                                    insn.pos.unwrap_or_default(),
                                    "too many SSE register constraints in one asm \
                                     statement; c17 has two scratch registers to \
                                     give",
                                );
                                slots.push(mk(AsmOperandValue::RegName(
                                    XmmReg::Xmm15.name().to_string(),
                                )));
                            }
                        }
                    }
                    Loc::Reg(r) => {
                        // Check if allocated reg conflicts with reserved
                        if reserved_regs.contains(&r) {
                            // Use a temp register instead
                            let temp = find_temp_reg(free_regs, reserved_regs, used_regs, insn.pos);
                            used_regs.insert(temp);
                            slots.push(mk(AsmOperandValue::Reg(temp)));
                            // For outputs, move from temp to actual loc after asm
                            remap_restore.push((temp, r, loc.clone(), op_size));
                            // Track this pseudo -> temp mapping for +r inputs
                            pseudo_to_temp.insert(output.pseudo, temp);
                        } else {
                            slots.push(mk(AsmOperandValue::Reg(r)));
                            used_regs.insert(r);
                        }
                    }
                    Loc::Imm(_) if requires_reg => {
                        // Dead/unplaced output (live outputs are always placed
                        // in a GP reg or stack slot by `RegAlloc`). Give the
                        // template a dead temp register without mutating
                        // `self.locations`.
                        let temp = find_temp_reg(free_regs, reserved_regs, used_regs, insn.pos);
                        used_regs.insert(temp);
                        slots.push(mk(AsmOperandValue::Reg(temp)));
                        pseudo_to_temp.insert(output.pseudo, temp);
                    }
                    _ if requires_reg => {
                        // Constraint requires register but value is on stack/memory.
                        // Allocate a temp register; move from temp to actual loc after asm.
                        let temp = find_temp_reg(free_regs, reserved_regs, used_regs, insn.pos);
                        used_regs.insert(temp);
                        slots.push(mk(AsmOperandValue::Reg(temp)));
                        output_moves.push((idx, temp, loc.clone(), op_size));
                        pseudo_to_temp.insert(output.pseudo, temp);
                    }
                    Loc::Stack(slot) => {
                        // A spill slot, under a constraint that takes memory.
                        let addr = self.stack_mem(slot);
                        let mem = self.asm_frame_operand(
                            addr,
                            far_anchor,
                            free_regs,
                            reserved_regs,
                            used_regs,
                            insn.pos,
                        );
                        slots.push(mk(AsmOperandValue::Mem(mem)));
                    }
                    _ => {
                        // Memory or other location - emit as memory operand
                        slots.push(mk(self.loc_to_asm_operand(&loc, op_size)));
                    }
                }
            }
        }
    }

    /// Build the substitution slot for each input operand, recording the moves
    /// that have to run before the template.
    fn build_input_slots(
        &mut self,
        insn: &Instruction,
        asm_data: &AsmData,
        pins: &[Option<Reg>],
        reserved_regs: &std::collections::HashSet<Reg>,
        build: &mut AsmOperandBuild,
    ) {
        let AsmOperandBuild {
            slots,
            input_moves,
            remap_setup,
            pseudo_to_temp,
            free_regs,
            used_regs,
            sse_scratch,
            sse_input_moves,
            x87_pushes,
            x87_store,
            x87_slots,
            pseudo_to_xmm,
            mem_input_moves,
            far_anchor,
            ..
        } = build;
        let num_outputs = asm_data.outputs.len();
        // Deduplicate prologue tied-input setup per output index so repeated
        // ties (`"0"(a), "0"(b)`) never emit duplicate loads or x87 pushes.
        let mut tied_loaded = vec![false; num_outputs];
        // The hidden inputs of `"+"` outputs, numbered after every explicit
        // input -- see `AsmConstraint::is_hidden_readwrite_input`.
        let mut hidden: Vec<usize> = Vec::new();
        // Process input operands
        for (input_idx, input) in asm_data.inputs.iter().enumerate() {
            let op_size = input.size;

            // Always read the input's own pseudo (in strict SSA form, tied
            // inputs carry their own input pseudo distinct from the output).
            let loc = self.get_location(input.pseudo);
            let class = effective_class(asm_data, input);

            // A tied input names the output's register, so its value is
            // loaded there before the template. An explicit `"0"` is an
            // operand of its own, `%N` in input order; the hidden input of a
            // `"+"` output is numbered after all of them. Skipping every tied
            // input numbered the ones after an explicit `"0"` one short, so
            // `addq %2, %0` with `"0"(a), "r"(b)` named nothing.
            if let Some(match_idx) = input.matching_output {
                if match_idx < num_outputs {
                    let out = &asm_data.outputs[match_idx];
                    if !out.is_memory() && !tied_loaded[match_idx] {
                        tied_loaded[match_idx] = true;
                        if let Some(reg) = slots[match_idx].reg() {
                            // Load initial value into the output's register before asm.
                            if loc != Loc::Reg(reg) {
                                input_moves.push((reg, loc, op_size));
                            }
                        } else if let Some(&xmm) = pseudo_to_xmm.get(&out.pseudo) {
                            // An SSE `"+x"` or `"=x":"0"` operand.
                            sse_input_moves.push((xmm, input.pseudo, op_size));
                        } else if let Some((_, x87_out)) =
                            x87_store.filter(|(i, _)| *i == match_idx)
                        {
                            // An x87 output's initial value, pushed to the
                            // output's own depth at the *input's* own width
                            // (e.g. a 64-bit `double` in XMM tied via `"0"` to
                            // a 128-bit `long double` `"=t"` output).
                            if Self::x87_input_home(&loc, input.size) {
                                x87_pushes.push(X87Operand {
                                    pseudo: input.pseudo,
                                    size: input.size,
                                    ..x87_out
                                });
                            } else {
                                crate::diag::error(
                                    insn.pos.unwrap_or_default(),
                                    "a long double x87 asm operand must live somewhere \
                                     addressable; c17 cannot spill one here",
                                );
                            }
                        } else {
                            let out_loc = self.get_location(out.pseudo);
                            match out_loc {
                                Loc::Xmm(xmm) if out_loc != loc => {
                                    sse_input_moves.push((xmm, input.pseudo, op_size));
                                }
                                Loc::Imm(_) => {}
                                _ if out_loc != loc => {
                                    // Spilled non-memory tied output (e.g. `"+rm"` in a stack slot):
                                    // copy the input value into the output's memory slot before asm.
                                    mem_input_moves.push((out_loc, loc, op_size));
                                }
                                _ => {}
                            }
                        }
                    }
                    if input.is_hidden_readwrite_input() {
                        hidden.push(match_idx);
                    } else {
                        let mut slot = slots[match_idx].clone();
                        slot.name = input.name.clone();
                        slots.push(slot);
                    }
                    continue;
                }
            }

            let op_name = input.name.clone();
            let mk = |value: AsmOperandValue<Reg>| crate::arch::AsmOperandSlot {
                value,
                size: op_size,
                name: op_name.clone(),
            };

            // An operand pinned to one register
            if let Some(specific_reg) = pins[num_outputs + input_idx] {
                // Input must go to specific register
                slots.push(mk(AsmOperandValue::Reg(specific_reg)));
                // Only need to move if actual loc is different from specific reg
                if loc != Loc::Reg(specific_reg) {
                    input_moves.push((specific_reg, loc, op_size));
                }
            } else {
                // Check if this input shares a pseudo with an output that was remapped
                // This happens with +r constraints where input and output share the same pseudo
                if let Some(&temp) = pseudo_to_temp.get(&input.pseudo) {
                    // Reuse the same temp register as the output
                    slots.push(mk(AsmOperandValue::Reg(temp)));
                    // Add setup move to load value into temp
                    remap_setup.push((temp, temp, loc.clone(), op_size));
                } else {
                    let requires_reg = requires_gp_register(class);
                    let requires_mem = class.is_memory_only();
                    // An x87-class input: pushed onto the FP stack before the
                    // template, which then names it `%st`/`%st(1)`. Without
                    // this arm an x87 input fell through to the general path
                    // and the template ran on whatever happened to be on the
                    // stack -- `__asm__("fmulp" : "+t"(a) : "u"(b))` answered
                    // -nan.
                    if let Some(slot) = x87_slot(class) {
                        let depth = Self::x87_depth(slot, x87_slots);
                        let name = Self::x87_slot_name(depth);
                        if Self::x87_input_home(&loc, input.size) {
                            x87_pushes.push(X87Operand {
                                depth,
                                pseudo: input.pseudo,
                                size: input.size,
                            });
                        } else {
                            crate::diag::error(
                                insn.pos.unwrap_or_default(),
                                "a long double x87 asm operand must live somewhere \
                                 addressable; c17 cannot spill one here",
                            );
                        }
                        slots.push(mk(AsmOperandValue::RegName(name)));
                        continue;
                    }
                    // No specific register - use allocated location
                    match loc {
                        Loc::FImm(..) if requires_mem => {
                            crate::diag::error(
                                insn.pos.unwrap_or_default(),
                                &format!(
                                    "memory input {} is not directly addressable",
                                    slots.len()
                                ),
                            );
                            slots.push(mk(AsmOperandValue::Mem("(%rip)".to_string())));
                        }
                        // An SSE-class constraint wants the value in an XMM
                        // register, and a constant is never allocated one.
                        // Materialize it into the reserved scratch: nothing
                        // else is live there across the asm.
                        Loc::FImm(v, imm_size) if requires_sse(class) => {
                            // Only the scratch registers are free across the
                            // asm body, and there are two. Say so rather than
                            // hand the same one to two operands and emit wrong
                            // code; naming a variable instead always works.
                            match sse_scratch.pop() {
                                Some(xmm) => {
                                    self.emit_fp_imm_to_xmm(v, xmm, imm_size);
                                    slots
                                        .push(mk(AsmOperandValue::RegName(xmm.name().to_string())));
                                }
                                None => {
                                    crate::diag::error(
                                        insn.pos.unwrap_or_default(),
                                        "too many SSE register constraints in one asm \
                                         statement; c17 has two scratch registers to \
                                         give",
                                    );
                                    slots.push(mk(AsmOperandValue::RegName(
                                        XmmReg::Xmm15.name().to_string(),
                                    )));
                                }
                            }
                        }
                        Loc::Imm(_) if requires_mem => {
                            // Memory constraint with constant address (may be dead code
                            // from unoptimized switch on constant ORDER in atomic macros).
                            // Load address into temp reg and emit as indirect memory ref.
                            let temp = find_temp_reg(free_regs, reserved_regs, used_regs, insn.pos);
                            used_regs.insert(temp);
                            input_moves.push((temp, loc.clone(), op_size));
                            let mem_str = format!("(%{})", self.reg_name_64(temp));
                            slots.push(mk(AsmOperandValue::Mem(through_segment(input, mem_str))));
                        }
                        _ if requires_mem => {
                            let mem_str = self.asm_memory_slot(
                                input.pseudo,
                                input.offset,
                                &loc,
                                free_regs,
                                reserved_regs,
                                used_regs,
                                input_moves,
                                far_anchor,
                                insn.pos,
                            );
                            slots.push(mk(AsmOperandValue::Mem(through_segment(input, mem_str))));
                        }
                        // A symbolic constant: the global's address, written
                        // into the template as an immediate. The operand
                        // names the global's `Sym`, with any offset on it --
                        // see `ir::asm_operand::resolve_immediates`.
                        Loc::Global(name) if class.is_immediate_only() => {
                            let sym = self.format_symbol_name(&name);
                            slots.push(mk(AsmOperandValue::Symbol(
                                crate::arch::codegen::asm_symbol_constant(&sym, input.offset),
                            )));
                        }
                        Loc::Reg(r) => {
                            // Check if allocated reg conflicts with reserved
                            if reserved_regs.contains(&r) {
                                // Use a temp register instead
                                let temp =
                                    find_temp_reg(free_regs, reserved_regs, used_regs, insn.pos);
                                used_regs.insert(temp);
                                slots.push(mk(AsmOperandValue::Reg(temp)));
                                // For inputs, move from actual loc to temp before asm
                                remap_setup.push((r, temp, loc.clone(), op_size));
                            } else {
                                slots.push(mk(AsmOperandValue::Reg(r)));
                                used_regs.insert(r);
                            }
                        }
                        // A constant under a register-only constraint still goes
                        // in a register: the template may use it where no
                        // immediate is allowed (`leaq 8($100), %rax`).
                        // So does one no immediate alternative takes, when
                        // a register is offered: `"rI"(100)`, `"rm"(5)`.
                        Loc::Imm(v)
                            if takes_gp_register(class)
                                && !class.imm.int.admits(canonical_int(v, op_size)) =>
                        {
                            let temp = find_temp_reg(free_regs, reserved_regs, used_regs, insn.pos);
                            used_regs.insert(temp);
                            slots.push(mk(AsmOperandValue::Reg(temp)));
                            input_moves.push((temp, loc.clone(), op_size));
                        }
                        Loc::Imm(v)
                            if !class.imm.int.is_empty()
                                && !class.imm.int.admits(canonical_int(v, op_size)) =>
                        {
                            crate::diag::error(
                                insn.pos.unwrap_or_default(),
                                &impossible_constant(slots.len(), v, &input.constraint),
                            );
                            slots.push(mk(AsmOperandValue::Int(0)));
                        }
                        Loc::Imm(v) => {
                            // Immediate value
                            slots.push(mk(AsmOperandValue::Int(canonical_int(v, op_size))));
                        }
                        _ if requires_reg => {
                            // Constraint requires register but value is on stack/memory.
                            // Allocate a temp register and load value before asm.
                            let temp = find_temp_reg(free_regs, reserved_regs, used_regs, insn.pos);
                            used_regs.insert(temp);
                            slots.push(mk(AsmOperandValue::Reg(temp)));
                            input_moves.push((temp, loc.clone(), op_size));
                        }
                        Loc::Stack(slot) => {
                            // A spill slot, under a constraint that takes
                            // memory.
                            let addr = self.stack_mem(slot);
                            let mem = self.asm_frame_operand(
                                addr,
                                far_anchor,
                                free_regs,
                                reserved_regs,
                                used_regs,
                                insn.pos,
                            );
                            slots.push(mk(AsmOperandValue::Mem(mem)));
                        }
                        _ => {
                            // Memory or other location
                            slots.push(mk(self.loc_to_asm_operand(&loc, op_size)));
                        }
                    }
                }
            }
        }
        for idx in hidden {
            let slot = slots[idx].clone();
            slots.push(slot);
        }
    }

    /// Everything that must be in place before the template runs.
    fn emit_asm_prologue_moves(&mut self, build: &mut AsmOperandBuild) {
        let AsmOperandBuild {
            input_moves,
            remap_setup,
            sse_input_moves,
            x87_pushes,
            mem_input_moves,
            free_regs,
            used_regs,
            far_anchor,
            ..
        } = build;
        let mut x87_pushes = std::mem::take(x87_pushes);
        // Push the x87 operands, deepest first so that `t` ends on top of the
        // stack where `%st` names it and `u` at `%st(1)`. Before anything
        // else: a float or double is staged through the reserved XMM scratch,
        // which the SSE operands below are about to be given, and may borrow
        // a scratch general register the remapped operands are about to take.
        x87_pushes.sort_by_key(|op| std::cmp::Reverse(op.depth));
        for op in x87_pushes {
            self.emit_x87_asm_push(op.pseudo, op.size);
        }

        // Copy tied inputs whose output lives in a memory slot (e.g. spilled
        // `+rm`) BEFORE `remap_setup`, picking a scratch not claimed by any
        // remapped operand (`used_regs`) or falling back to a saved scratch
        // avoiding both `src_loc` and `dst_loc`.
        for (dst_loc, src_loc, size) in mem_input_moves.iter() {
            let src_reg = Self::loc_reg(src_loc);
            let dst_reg = Self::loc_reg(dst_loc);
            if let Some(&scratch) = free_regs
                .iter()
                .find(|&&r| !used_regs.contains(&r) && Some(r) != src_reg && Some(r) != dst_reg)
            {
                self.emit_raw_mov_from_loc(src_loc, scratch, *size);
                self.emit_raw_mov_to_loc(scratch, dst_loc, *size);
            } else {
                let scratch = [Reg::R11, Reg::R10, Reg::R9]
                    .into_iter()
                    .find(|&r| Some(r) != src_reg && Some(r) != dst_reg)
                    .unwrap_or(Reg::R11);
                let s64 = self.reg_name_64(scratch);
                self.push_lir(X86Inst::Directive(Directive::Raw(format!("pushq %{s64}"))));
                self.emit_raw_mov_from_loc(src_loc, scratch, *size);
                self.emit_raw_mov_to_loc(scratch, dst_loc, *size);
                self.push_lir(X86Inst::Directive(Directive::Raw(format!("popq %{s64}"))));
            }
        }

        // Load `"+x"` operands into their XMM registers BEFORE `remap_setup`:
        // `emit_fp_move` for `FImm`/`Imm` uses GP scratch `R10`, which
        // `remap_setup` may assign as a temporary register from `free_regs`.
        // Emit register-sourced moves first in case a GP input resides in
        // `R10` before immediate/constant-pool loads clobber it.
        // An SSE register operand: sixteen bytes is the whole register, never
        // x87's extended format, which `from_bits` would pick for 128 bits.
        for &(xmm, pseudo, size) in sse_input_moves.iter() {
            if matches!(self.get_location(pseudo), Loc::Reg(_) | Loc::Xmm(_)) {
                let fp_size = FpFormat::for_sse_aggregate(size);
                self.emit_fp_move(pseudo, xmm, fp_size);
            }
        }
        for &(xmm, pseudo, size) in sse_input_moves.iter() {
            if !matches!(self.get_location(pseudo), Loc::Reg(_) | Loc::Xmm(_)) {
                let fp_size = FpFormat::for_sse_aggregate(size);
                self.emit_fp_move(pseudo, xmm, fp_size);
            }
        }

        // Emit remap setup moves (for inputs that conflicted with reserved regs)
        for (_orig, temp, actual_loc, size) in remap_setup.iter() {
            self.emit_raw_mov_from_loc(actual_loc, *temp, *size);
        }

        // As though all at once: one operand's register may be another's
        // source, as when two register variables want each other's
        // registers.
        let planned: Vec<(Option<Reg>, Option<Reg>)> = input_moves
            .iter()
            .map(|(dst, loc, _)| (Some(*dst), Self::loc_reg(loc)))
            .collect();
        for step in plan_parallel_moves(&planned) {
            match step {
                MoveStep::Move { index, from } => {
                    let (dst, loc, size) = &input_moves[index];
                    let src = from.map_or_else(|| loc.clone(), Loc::Reg);
                    self.emit_raw_mov_from_loc(&src, *dst, *size);
                }
                MoveStep::Swap(a, b) => self.emit_reg_swap(a, b),
            }
        }

        // Last: an input loaded from a far slot went through the far
        // scratch.
        if let Some(FarAnchor { base, disp }) = *far_anchor {
            let scratch = self.far_scratch_for_asm();
            self.push_lir(X86Inst::MovAbs {
                imm: disp,
                dst: scratch,
            });
            self.push_lir(X86Inst::Lea {
                addr: MemAddr::BaseIndex {
                    base,
                    index: scratch,
                },
                dst: scratch,
            });
        }
    }

    /// The register `loc` is, if it is one.
    fn loc_reg(loc: &Loc) -> Option<Reg> {
        match loc {
            Loc::Reg(r) => Some(*r),
            _ => None,
        }
    }

    /// Exchange two general registers, for a cycle of operand moves.
    fn emit_reg_swap(&mut self, a: Reg, b: Reg) {
        let text = format!("xchgq %{}, %{}", self.reg_name_64(a), self.reg_name_64(b));
        self.push_lir(X86Inst::Directive(Directive::Raw(text)));
    }

    /// Substitute the operands into the template and emit it as raw text.
    fn emit_asm_template(
        &mut self,
        insn: &Instruction,
        asm_data: &AsmData,
        build: &AsmOperandBuild,
        trampolines: &[(Label, Label)],
    ) {
        let slots = &build.slots;
        // Convert goto_labels from (BasicBlockId, String) to (label_string, label_name)
        let goto_labels_formatted: Vec<(String, String)> = asm_data
            .goto_labels
            .iter()
            .enumerate()
            .map(|(k, (bb_id, name))| {
                // Through `Label` rather than a second spelling of the same
                // format, so the quoting cannot be missed here.
                let label = match trampolines.get(k) {
                    Some((trampoline, _)) => trampoline.clone(),
                    None => Label::block(&self.base.current_fn, bb_id.0),
                };
                (label.name(&self.base.target), name.clone())
            })
            .collect();

        let instance = self.base.next_asm_instance();
        let asm_output = match crate::arch::substitute_asm_operands(
            self,
            &asm_data.template,
            slots,
            &goto_labels_formatted,
            instance,
        ) {
            Ok(text) => text,
            Err(msg) => {
                crate::diag::error(insn.pos.unwrap_or_default(), &msg);
                return;
            }
        };

        // Emit the inline assembly as raw text
        // Split by newlines and emit each line
        for line in asm_output.lines() {
            let trimmed = line.trim();
            if !trimmed.is_empty() {
                self.push_lir(X86Inst::Directive(Directive::Raw(trimmed.to_string())));
            }
        }
    }

    /// Everything that must run once the template has finished: results copied
    /// Emit the post-template output write-backs and flag reads on one exit
    /// path (either the fall-through or an `asm goto` trampoline).
    fn emit_asm_epilogue_body(&mut self, insn: &Instruction, build: &AsmOperandBuild) {
        let AsmOperandBuild {
            output_moves,
            remap_restore,
            sse_output_moves,
            x87_store,
            flag_outputs,
            free_regs,
            ..
        } = build;
        // Copy SSE outputs out of the scratch register into where the
        // operand actually lives. `emit_raw_mov_to_loc` below cannot do this
        // -- its source is a general register.
        for (xmm, actual_loc, size) in sse_output_moves.iter() {
            // `emit_fp_move_from_xmm` silently does nothing for a destination
            // it does not handle, which would lose the value. Say so instead.
            if matches!(actual_loc, Loc::Global(_) | Loc::IncomingArg(_)) {
                crate::diag::error(
                    insn.pos.unwrap_or_default(),
                    "an SSE asm output cannot be written back to this location",
                );
                continue;
            }
            let fp_size = FpFormat::for_sse_aggregate(*size);
            self.emit_fp_move_from_xmm(*xmm, actual_loc, fp_size);
        }

        // Pop the x87 result back into the operand's home. Only an output has
        // somewhere to go; a template that consumed its input -- `fistpl` on a
        // `"t"` operand -- leaves nothing here. After the SSE outputs, whose
        // scratch a float or double result is staged through.
        if let Some((_, op)) = x87_store {
            self.emit_x87_asm_pop(op.pseudo, op.size);
        }

        // Move outputs out of the registers the template wrote -- a pinned
        // one, or a temp standing in for a reserved one -- to where they
        // live, as though all at once: one output's home may be the register
        // another was pinned to.
        let outs: Vec<(Reg, &Loc, Bits)> = output_moves
            .iter()
            .map(|(_, reg, loc, size)| (*reg, loc, *size))
            .chain(
                remap_restore
                    .iter()
                    .map(|(temp, _, loc, size)| (*temp, loc, *size)),
            )
            .collect();
        let planned: Vec<(Option<Reg>, Option<Reg>)> = outs
            .iter()
            .map(|(src, loc, _)| (Self::loc_reg(loc), Some(*src)))
            .collect();
        for step in plan_parallel_moves(&planned) {
            match step {
                MoveStep::Move { index, from } => {
                    let (src, loc, size) = outs[index];
                    self.emit_raw_mov_to_loc(from.unwrap_or(src), loc, size);
                }
                MoveStep::Swap(a, b) => self.emit_reg_swap(a, b),
            }
        }

        // Flag outputs last: every move above is a `mov`, `xchg` or an
        // x87 or SSE store, none of which touches the flags, and by now the
        // temps in `free_regs` are free to stage a spilled flag output.
        let flag_temp = free_regs.first().copied();
        for (cond, loc, size) in flag_outputs.iter() {
            self.emit_flag_output(*cond, loc, *size, flag_temp, insn.pos);
        }
    }

    /// Emit the post-template epilogue moves on the fall-through path and, for
    /// `asm goto` with trampolines, on each jumped-to label path as well.
    fn emit_asm_epilogue_moves(
        &mut self,
        insn: &Instruction,
        _asm_data: &AsmData,
        build: &AsmOperandBuild,
        trampolines: &[(Label, Label)],
    ) {
        self.emit_asm_epilogue_body(insn, build);

        if !trampolines.is_empty() {
            let id = self.unique_label_counter;
            self.unique_label_counter += 1;
            let done = Label::internal("asm_goto_done", id);
            self.push_lir(X86Inst::Jmp {
                target: done.clone(),
            });
            for (trampoline, target) in trampolines {
                self.push_lir(X86Inst::Directive(Directive::BlockLabel(
                    trampoline.clone(),
                )));
                self.emit_asm_epilogue_body(insn, build);
                self.push_lir(X86Inst::Jmp {
                    target: target.clone(),
                });
            }
            self.push_lir(X86Inst::Directive(Directive::BlockLabel(done)));
        }

        // Clobbers emit nothing here. A register clobber is a constraint the
        // allocator honours (`regalloc::get_constraint_info`), and a `"memory"`
        // clobber makes the asm a memory barrier in `ir::memloc`.
    }

    /// Write a flag output: `set<cond>` and a zero-extension, as gcc reads
    /// one, into the operand's own register, or through `flag_temp` into its
    /// slot.
    fn emit_flag_output(
        &mut self,
        cond: FlagCondition,
        loc: &Loc,
        size: Bits,
        flag_temp: Option<Reg>,
        pos: Option<crate::diag::Position>,
    ) {
        let reg = match Self::loc_reg(loc) {
            Some(r) => r,
            None => match flag_temp {
                Some(r) => r,
                None => {
                    crate::arch::codegen::report_asm_registers_exhausted(pos);
                    Reg::R10
                }
            },
        };
        for text in [
            format!("set{} {}", cond.suffix(), reg.name8()),
            format!("movzbl {}, {}", reg.name8(), reg.name32()),
        ] {
            self.push_lir(X86Inst::Directive(Directive::Raw(text)));
        }
        if Self::loc_reg(loc).is_none() {
            self.emit_raw_mov_to_loc(reg, loc, size);
        }
    }

    /// Get the mov suffix and register size modifier for a given bit size
    fn asm_mov_info(size_bits: Bits) -> (&'static str, char) {
        match size_bits.get() {
            0..=8 => ("movb", 'b'),
            9..=16 => ("movw", 'w'),
            17..=32 => ("movl", 'k'),
            _ => ("movq", 'q'),
        }
    }

    /// Emit a raw mov instruction from a location to a register (for asm input setup)
    fn emit_raw_mov_from_loc(&mut self, loc: &Loc, dest_reg: Reg, size_bits: Bits) {
        let (mov, sz) = Self::asm_mov_info(size_bits);
        let dest_name = if sz == 'q' {
            self.reg_name_64(dest_reg)
        } else {
            self.sized_reg_name(dest_reg, sz)
        };
        match loc {
            Loc::Reg(src_reg) => {
                let src_name = if sz == 'q' {
                    self.reg_name_64(*src_reg)
                } else {
                    self.sized_reg_name(*src_reg, sz)
                };
                self.push_lir(X86Inst::Directive(Directive::Raw(format!(
                    "{} %{}, %{}",
                    mov, src_name, dest_name
                ))));
            }
            // Through the legalizer, which reaches a far slot.
            Loc::Stack(offset) => self.push_lir(X86Inst::Mov {
                size: OperandSize::from_bits(size_bits),
                src: GpOperand::Mem(self.stack_mem(*offset)),
                dst: GpOperand::Reg(dest_reg),
            }),
            Loc::Imm(v) => {
                let imm = *v as i64;
                if sz == 'q' && i32::try_from(imm).is_err() {
                    self.push_lir(X86Inst::MovAbs { imm, dst: dest_reg });
                } else {
                    self.push_lir(X86Inst::Directive(Directive::Raw(format!(
                        "{} ${}, %{}",
                        mov, imm, dest_name
                    ))));
                }
            }
            Loc::Xmm(xmm) => {
                let (fp_mov, dst) = if size_bits.get() <= 32 {
                    ("movd", self.sized_reg_name(dest_reg, 'k'))
                } else {
                    ("movq", self.reg_name_64(dest_reg))
                };
                self.push_lir(X86Inst::Directive(Directive::Raw(format!(
                    "{} {}, %{}",
                    fp_mov,
                    xmm.name(),
                    dst
                ))));
            }
            // A general register holding a floating constant holds its bits,
            // which is what gcc materializes for `"r"(1.0)`. A `double`'s
            // pattern does not fit a 32-bit immediate, so the load is always
            // 64-bit -- `movl $0x3ff0000000000000` would be truncated.
            Loc::FImm(v, fp_size) => {
                let bits = v.to_bits_at_width(*fp_size);
                let (wide_mov, wide_name) = ("movabsq", self.reg_name_64(dest_reg));
                self.push_lir(X86Inst::Directive(Directive::Raw(format!(
                    "{} ${}, %{}",
                    wide_mov, bits, wide_name
                ))));
            }
            Loc::Global(name) => {
                self.reject_tls_operand(name);
                if self.needs_got_access(name) {
                    // Load GOT address into `dest_reg` itself so no live
                    // scratch register (like `%r11`) is clobbered.
                    let dest64 = self.reg_name_64(dest_reg);
                    self.push_lir(X86Inst::Directive(Directive::Raw(format!(
                        "movq {}@GOTPCREL(%rip), %{}",
                        self.format_symbol_name(name),
                        dest64
                    ))));
                    self.push_lir(X86Inst::Directive(Directive::Raw(format!(
                        "{} (%{}), %{}",
                        mov, dest64, dest_name
                    ))));
                } else {
                    self.push_lir(X86Inst::Directive(Directive::Raw(format!(
                        "{} {}(%rip), %{}",
                        mov,
                        self.format_symbol_name(name),
                        dest_name
                    ))));
                }
            }
            _ => {
                let loc_str = self.loc_to_asm_string(loc);
                self.push_lir(X86Inst::Directive(Directive::Raw(format!(
                    "{} {}, %{}",
                    mov, loc_str, dest_name
                ))));
            }
        }
    }

    /// Emit a raw mov instruction from a register to a location (for asm output store)
    fn emit_raw_mov_to_loc(&mut self, src_reg: Reg, loc: &Loc, size_bits: Bits) {
        let (mov, sz) = Self::asm_mov_info(size_bits);
        let src_name = if sz == 'q' {
            self.reg_name_64(src_reg)
        } else {
            self.sized_reg_name(src_reg, sz)
        };
        match loc {
            Loc::Reg(dest_reg) => {
                let dest_name = if sz == 'q' {
                    self.reg_name_64(*dest_reg)
                } else {
                    self.sized_reg_name(*dest_reg, sz)
                };
                self.push_lir(X86Inst::Directive(Directive::Raw(format!(
                    "{} %{}, %{}",
                    mov, src_name, dest_name
                ))));
            }
            // Through the legalizer, which reaches a far slot.
            Loc::Stack(offset) => self.push_lir(X86Inst::Mov {
                size: OperandSize::from_bits(size_bits),
                src: GpOperand::Reg(src_reg),
                dst: GpOperand::Mem(self.stack_mem(*offset)),
            }),
            Loc::Global(name) => {
                self.reject_tls_operand(name);
                if self.needs_got_access(name) {
                    // Pick a register known free at this asm statement rather
                    // than blindly clobbering `%r11`, preserving it on the
                    // stack if none is free.
                    let free_scratch = self
                        .asm_free_regs
                        .get(&self.insn_pos)
                        .and_then(|regs| regs.iter().copied().find(|&r| r != src_reg));
                    if let Some(scratch) = free_scratch {
                        let s64 = self.reg_name_64(scratch);
                        self.push_lir(X86Inst::Directive(Directive::Raw(format!(
                            "movq {}@GOTPCREL(%rip), %{}",
                            self.format_symbol_name(name),
                            s64
                        ))));
                        self.push_lir(X86Inst::Directive(Directive::Raw(format!(
                            "{} %{}, (%{})",
                            mov, src_name, s64
                        ))));
                    } else {
                        let tmp = if src_reg == Reg::R11 {
                            Reg::R10
                        } else {
                            Reg::R11
                        };
                        let t64 = self.reg_name_64(tmp);
                        self.push_lir(X86Inst::Directive(Directive::Raw(format!(
                            "pushq %{}",
                            t64
                        ))));
                        self.push_lir(X86Inst::Directive(Directive::Raw(format!(
                            "movq {}@GOTPCREL(%rip), %{}",
                            self.format_symbol_name(name),
                            t64
                        ))));
                        self.push_lir(X86Inst::Directive(Directive::Raw(format!(
                            "{} %{}, (%{})",
                            mov, src_name, t64
                        ))));
                        self.push_lir(X86Inst::Directive(Directive::Raw(format!("popq %{}", t64))));
                    }
                } else {
                    self.push_lir(X86Inst::Directive(Directive::Raw(format!(
                        "{} %{}, {}(%rip)",
                        mov,
                        src_name,
                        self.format_symbol_name(name)
                    ))));
                }
            }
            Loc::Xmm(xmm) => {
                let (fp_mov, src) = if size_bits.get() <= 32 {
                    ("movd", self.sized_reg_name(src_reg, 'k'))
                } else {
                    ("movq", self.reg_name_64(src_reg))
                };
                self.push_lir(X86Inst::Directive(Directive::Raw(format!(
                    "{} %{}, {}",
                    fp_mov,
                    src,
                    xmm.name()
                ))));
            }
            Loc::Imm(_) => {
                // Can't store to an immediate — dead code. Skip.
            }
            _ => {
                let loc_str = self.loc_to_asm_string(loc);
                self.push_lir(X86Inst::Directive(Directive::Raw(format!(
                    "{} %{}, {}",
                    mov, src_name, loc_str
                ))));
            }
        }
    }

    /// The text of a memory-class operand.
    ///
    /// The linearizer hands over one of two things. A named object at a
    /// constant offset arrives as its own `Sym`, and is addressed where it
    /// lives -- frame slot, incoming-argument slot or symbol -- with no
    /// register spent on it. Anything else is an address *value*: in a
    /// register it is used as the base; spilled, it is loaded into a scratch
    /// register first. Substituting the spill slot itself, as this used to,
    /// handed the template the saved pointer rather than the object -- a
    /// statement with more operands than registers read and wrote the wrong
    /// memory.
    #[allow(clippy::too_many_arguments)]
    fn asm_memory_slot(
        &mut self,
        pseudo: PseudoId,
        offset: i64,
        loc: &Loc,
        free_regs: &[Reg],
        reserved: &std::collections::HashSet<Reg>,
        used: &mut std::collections::HashSet<Reg>,
        input_moves: &mut Vec<(Reg, Loc, Bits)>,
        far_anchor: &mut Option<FarAnchor>,
        pos: Option<crate::diag::Position>,
    ) -> String {
        let target = self.base.target.clone();
        if self.pseudos.is_sym(pseudo) {
            let Ok(offset) = i32::try_from(offset) else {
                crate::diag::error(
                    pos.unwrap_or_default(),
                    "an asm memory operand lies past the displacement an instruction can hold",
                );
                return "0".to_string();
            };
            return match loc {
                Loc::Stack(slot) => {
                    let addr = self.stack_field(*slot, offset.into());
                    self.asm_frame_operand(addr, far_anchor, free_regs, reserved, used, pos)
                }
                Loc::IncomingArg(off) => {
                    let addr = MemAddr::BaseOffset {
                        base: Reg::Rbp,
                        offset: off + i64::from(offset),
                    };
                    self.asm_frame_operand(addr, far_anchor, free_regs, reserved, used, pos)
                }
                Loc::Global(name) => {
                    if self.is_tls_symbol(name) || self.needs_got_access(name) {
                        let temp = find_temp_reg(free_regs, reserved, used, pos);
                        used.insert(temp);
                        let name = name.clone();
                        self.global_mem(&name, offset.into(), temp).format(&target)
                    } else if offset == 0 {
                        format!("{}(%rip)", self.format_symbol_name(name))
                    } else {
                        format!("{}{:+}(%rip)", self.format_symbol_name(name), offset)
                    }
                }
                other => self.loc_to_asm_string(other),
            };
        }
        match loc {
            Loc::Reg(r) => format!("(%{})", self.reg_name_64(*r)),
            Loc::Stack(_) | Loc::IncomingArg(_) | Loc::Global(_) => {
                let temp = find_temp_reg(free_regs, reserved, used, pos);
                used.insert(temp);
                input_moves.push((temp, loc.clone(), Bits::new(64)));
                format!("(%{})", self.reg_name_64(temp))
            }
            other => self.loc_to_asm_string(other),
        }
    }

    /// The template text of a memory operand in the frame at `addr`: the
    /// address itself while its displacement fits the instruction, and past
    /// 32 bits an offset from the statement's [`FarAnchor`]. An operand more
    /// than two gigabytes from the anchor -- in a frame past four -- takes a
    /// temp register holding its address instead, as the global operands
    /// above take one for an address the template cannot spell.
    fn asm_frame_operand(
        &mut self,
        addr: MemAddr,
        far_anchor: &mut Option<FarAnchor>,
        free_regs: &[Reg],
        reserved: &std::collections::HashSet<Reg>,
        used: &mut std::collections::HashSet<Reg>,
        pos: Option<crate::diag::Position>,
    ) -> String {
        let MemAddr::BaseOffset { base, offset } = addr else {
            return addr.format(&self.base.target);
        };
        if super::legalize::fits_i32(offset) {
            return addr.format(&self.base.target);
        }
        let anchor = *far_anchor.get_or_insert(FarAnchor { base, disp: offset });
        if anchor.base == base && super::legalize::fits_i32(offset - anchor.disp) {
            let near = MemAddr::BaseOffset {
                base: self.far_scratch_for_asm(),
                offset: offset - anchor.disp,
            };
            return near.format(&self.base.target);
        }
        let temp = find_temp_reg(free_regs, reserved, used, pos);
        used.insert(temp);
        self.push_lir(X86Inst::Lea { addr, dst: temp });
        format!("({})", temp.name64())
    }

    /// The far scratch of a function with a frame operand past 32 bits,
    /// which every such function has (`far_scratch_of`).
    fn far_scratch_for_asm(&self) -> Reg {
        self.far_scratch.expect(
            "internal compiler error: a far frame operand in a function given no far scratch",
        )
    }

    /// The text of frame slot `offset`, which is near: every operand that
    /// can be a far one goes through [`Self::asm_frame_operand`], and every
    /// move through the legalizer.
    fn near_frame_text(&self, offset: i64) -> String {
        let addr = self.stack_mem(offset);
        debug_assert!(
            matches!(addr, MemAddr::BaseOffset { offset, .. } if super::legalize::fits_i32(offset)),
            "a far frame slot reached asm operand text: {addr:?}"
        );
        addr.format(&self.base.target)
    }

    /// Convert a location to an asm operand string
    fn loc_to_asm_string(&self, loc: &Loc) -> String {
        match loc {
            Loc::Reg(r) => format!("%{}", self.reg_name_64(*r)),
            Loc::Stack(offset) => self.near_frame_text(*offset),
            Loc::IncomingArg(offset) => {
                format!("{}(%rbp)", offset)
            }
            Loc::Imm(v) => format!("${}", *v as i64),
            Loc::Xmm(xmm) => xmm.name().to_string(),
            Loc::FImm(v, fp_size) => format!("${}", v.to_bits_at_width(*fp_size)),
            Loc::Global(name) => self.global_asm_text(name),
        }
    }

    /// A location as the template substitutes it, for an operand of
    /// `size_bits`.
    fn loc_to_asm_operand(&self, loc: &Loc, size_bits: Bits) -> AsmOperandValue<Reg> {
        match loc {
            Loc::Reg(r) => AsmOperandValue::Reg(*r),
            Loc::Stack(offset) => AsmOperandValue::Mem(self.near_frame_text(*offset)),
            Loc::IncomingArg(offset) => AsmOperandValue::Mem(format!("{}(%rbp)", offset)),
            Loc::Imm(v) => AsmOperandValue::Int(canonical_int(*v, size_bits)),
            Loc::Xmm(xmm) => AsmOperandValue::RegName(xmm.name().to_string()),
            // An immediate-class constraint takes the constant's bit pattern,
            // which is what gcc substitutes: `"i"(1.0)` gives
            // `$0x3ff0000000000000`. The register and memory classes never
            // reach here; `emit_inline_asm` materializes or diagnoses them
            // first.
            Loc::FImm(v, fp_size) => AsmOperandValue::Float(*v, *fp_size),
            Loc::Global(name) => AsmOperandValue::Mem(self.global_asm_text(name)),
        }
    }

    /// A global's own storage as an operand: `sym(%rip)`. Never a
    /// thread-local's, which is only reached through `global_mem`.
    fn global_asm_text(&self, name: &str) -> String {
        self.reject_tls_operand(name);
        format!("{}(%rip)", self.format_symbol_name(name))
    }

    /// Format a symbol name with platform-specific decoration: the one rule,
    /// [`Symbol::format_for_target`], on the symbol [`Symbol::named`] says
    /// the bare name is.
    pub(super) fn format_symbol_name(&self, name: &str) -> String {
        self.base
            .named_sym(name)
            .format_for_target(&self.base.target)
    }

    /// Get the 64-bit register name
    pub(super) fn reg_name_64(&self, reg: Reg) -> &'static str {
        match reg {
            Reg::Rax => "rax",
            Reg::Rbx => "rbx",
            Reg::Rcx => "rcx",
            Reg::Rdx => "rdx",
            Reg::Rsi => "rsi",
            Reg::Rdi => "rdi",
            Reg::Rbp => "rbp",
            Reg::Rsp => "rsp",
            Reg::R8 => "r8",
            Reg::R9 => "r9",
            Reg::R10 => "r10",
            Reg::R11 => "r11",
            Reg::R12 => "r12",
            Reg::R13 => "r13",
            Reg::R14 => "r14",
            Reg::R15 => "r15",
        }
    }

    /// Whether an x87 input at `loc` can be pushed; see `emit_x87_asm_push`.
    ///
    /// A `float` or `double` is staged through the x87 scratch from wherever
    /// it is. A `long double` is loaded from memory by `get_x87_mem_addr`,
    /// which has no arm for `Loc::Xmm` and falls back to `[rbp+0]` -- the
    /// saved frame pointer -- so anything it cannot address is refused.
    fn x87_input_home(loc: &Loc, size: Bits) -> bool {
        size <= Bits::new(64)
            || matches!(
                loc,
                Loc::Stack(_) | Loc::IncomingArg(_) | Loc::Global(_) | Loc::Reg(_) | Loc::FImm(..)
            )
    }

    /// Whether an x87 output at `loc` can be popped into; see
    /// `emit_x87_asm_pop`.
    ///
    /// A `long double` needs memory of its own, which the allocator gives
    /// every x87 operand of that type. A `float` or `double` is staged through
    /// the x87 scratch into a register or its slot -- where the allocator puts
    /// one, and at -O1 and above that is usually an XMM register.
    fn x87_output_home(loc: &Loc, size: Bits) -> bool {
        if size > Bits::new(64) {
            matches!(loc, Loc::Stack(_) | Loc::IncomingArg(_))
        } else {
            matches!(loc, Loc::Stack(_) | Loc::Xmm(_) | Loc::Reg(_))
        }
    }

    /// The stack depth an x87 operand occupies while the template runs,
    /// taking the next operand number from `count`.
    ///
    /// `t` is the top of the stack and `u` the one below it, whatever order
    /// the operands are written in; `f` takes its operand number.
    fn x87_depth(slot: X87Slot, count: &mut usize) -> usize {
        let n = *count;
        *count += 1;
        match slot {
            X87Slot::Top => 0,
            X87Slot::Second => 1,
            X87Slot::Any => n,
        }
    }

    /// How the template names the x87 operand at stack depth `n`.
    fn x87_slot_name(n: usize) -> String {
        if n == 0 {
            "%st".to_string()
        } else {
            format!("%st({n})")
        }
    }

    /// Get a sized register name based on modifier
    pub(super) fn sized_reg_name(&self, reg: Reg, size_mod: char) -> &'static str {
        match (reg, size_mod) {
            // 8-bit (b)
            (Reg::Rax, 'b') => "al",
            (Reg::Rbx, 'b') => "bl",
            (Reg::Rcx, 'b') => "cl",
            (Reg::Rdx, 'b') => "dl",
            (Reg::Rsi, 'b') => "sil",
            (Reg::Rdi, 'b') => "dil",
            (Reg::R8, 'b') => "r8b",
            (Reg::R9, 'b') => "r9b",
            (Reg::R10, 'b') => "r10b",
            (Reg::R11, 'b') => "r11b",
            (Reg::R12, 'b') => "r12b",
            (Reg::R13, 'b') => "r13b",
            (Reg::R14, 'b') => "r14b",
            (Reg::R15, 'b') => "r15b",
            // 16-bit (w)
            (Reg::Rax, 'w') => "ax",
            (Reg::Rbx, 'w') => "bx",
            (Reg::Rcx, 'w') => "cx",
            (Reg::Rdx, 'w') => "dx",
            (Reg::Rsi, 'w') => "si",
            (Reg::Rdi, 'w') => "di",
            (Reg::R8, 'w') => "r8w",
            (Reg::R9, 'w') => "r9w",
            (Reg::R10, 'w') => "r10w",
            (Reg::R11, 'w') => "r11w",
            (Reg::R12, 'w') => "r12w",
            (Reg::R13, 'w') => "r13w",
            (Reg::R14, 'w') => "r14w",
            (Reg::R15, 'w') => "r15w",
            // 32-bit (k or l)
            (Reg::Rax, 'k' | 'l') => "eax",
            (Reg::Rbx, 'k' | 'l') => "ebx",
            (Reg::Rcx, 'k' | 'l') => "ecx",
            (Reg::Rdx, 'k' | 'l') => "edx",
            (Reg::Rsi, 'k' | 'l') => "esi",
            (Reg::Rdi, 'k' | 'l') => "edi",
            (Reg::R8, 'k' | 'l') => "r8d",
            (Reg::R9, 'k' | 'l') => "r9d",
            (Reg::R10, 'k' | 'l') => "r10d",
            (Reg::R11, 'k' | 'l') => "r11d",
            (Reg::R12, 'k' | 'l') => "r12d",
            (Reg::R13, 'k' | 'l') => "r13d",
            (Reg::R14, 'k' | 'l') => "r14d",
            (Reg::R15, 'k' | 'l') => "r15d",
            // 64-bit (q) - default
            _ => self.reg_name_64(reg),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::arch::x86_64::lir::{GpOperand, MemAddr};
    use crate::diag;
    use crate::target::{Arch, Os, Target};

    /// A Linux code generator for which `t` is a thread-local and `g` an
    /// ordinary global, with diagnostics captured.
    fn codegen() -> X86_64CodeGen {
        let mut cg = X86_64CodeGen::new(
            Target::new(Arch::X86_64, Os::Linux),
            crate::arch::codegen::CodegenOptions::default(),
        );
        cg.tls_symbols.insert("t".to_string());
        diag::clear_streams();
        cg.base.func_pos = diag::Position::new(diag::init_stream("tls.c"), 3, 1);
        diag::reset_counts();
        diag::capture_diagnostics();
        cg
    }

    /// The diagnostics captured since `codegen`, of which exactly `errors`
    /// are errors.
    fn captured(errors: u32) -> Vec<String> {
        let lines = diag::take_captured_diagnostics();
        assert_eq!(diag::error_count(), errors, "{lines:?}");
        lines
    }

    type Site = fn(&mut X86_64CodeGen, &Loc) -> String;

    /// Every path that prints a global without asking the TLS model reports a
    /// thread-local as an internal error instead of printing it as Local Exec
    /// (`%fs:t@TPOFF`) or as a plain `t(%rip)`.
    #[test]
    fn model_blind_operand_paths_reject_a_thread_local() {
        let tls = Loc::Global("t".into());
        let sites: [(&str, Site); 5] = [
            ("loc_to_gp_operand", |cg, loc| {
                format!("{:?}", cg.loc_to_gp_operand(loc))
            }),
            ("emit_raw_mov_from_loc", |cg, loc| {
                cg.emit_raw_mov_from_loc(loc, Reg::Rax, Bits::new(32));
                format!("{:?}", cg.base.lir_buffer)
            }),
            ("emit_raw_mov_to_loc", |cg, loc| {
                cg.emit_raw_mov_to_loc(Reg::Rax, loc, Bits::new(32));
                format!("{:?}", cg.base.lir_buffer)
            }),
            ("loc_to_asm_string", |cg, loc| cg.loc_to_asm_string(loc)),
            ("loc_to_asm_operand", |cg, loc| {
                format!("{:?}", cg.loc_to_asm_operand(loc, Bits::new(32)))
            }),
        ];
        for (site, emit) in sites {
            let mut cg = codegen();
            let text = emit(&mut cg, &tls);
            let lines = captured(1);
            assert!(
                lines.len() == 1
                    && lines[0]
                        .contains("internal error: the thread-local 't' reached code generation"),
                "{site}: {lines:?}"
            );
            assert!(!text.contains("TPOFF"), "{site} printed Local Exec: {text}");
        }
    }

    /// An ordinary global through the same paths is no error, and is its
    /// RIP-relative symbol.
    #[test]
    fn model_blind_operand_paths_accept_an_ordinary_global() {
        let g = Loc::Global("g".into());
        let mut cg = codegen();
        assert!(matches!(
            cg.loc_to_gp_operand(&g),
            GpOperand::Mem(MemAddr::RipRelative(_))
        ));
        cg.emit_raw_mov_from_loc(&g, Reg::Rax, Bits::new(32));
        cg.emit_raw_mov_to_loc(Reg::Rax, &g, Bits::new(32));
        assert_eq!(cg.loc_to_asm_string(&g), "g(%rip)");
        assert!(matches!(
            cg.loc_to_asm_operand(&g, Bits::new(32)),
            AsmOperandValue::Mem(m) if m == "g(%rip)"
        ));
        captured(0);
        let text = format!("{:?}", cg.base.lir_buffer);
        assert!(
            text.contains("movl g(%rip), %eax") && text.contains("movl %eax, g(%rip)"),
            "{text}"
        );
    }
}
