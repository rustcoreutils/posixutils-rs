//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// If-conversion of a short-circuit diamond.
//
// `a && b` and `a || b` lower to a two-block diamond with a phi at the merge,
// because C requires `b` not to be evaluated when `a` already decides the
// answer. When evaluating `b` anyway cannot be observed -- no memory, no call,
// nothing that can trap -- the branch buys nothing and costs the optimizer
// everything: two relationals in two blocks are two facts nothing can compare,
// while side by side they are a peephole.
//
//     if ((x == y) && (x != y)) boom();
//
// is the shape that motivates it. Proving the merge is 0 across the branch
// needs a dominating-predicate inference that plain constant propagation does
// not have; collapsed into `select(x == y, x != y, 0)` it is a question about
// two comparisons over one operand pair, which `instcombine` can answer.
//
// The result is an `Opcode::Select` rather than an `And`/`Or`, which would
// also need both arms to be known 0-or-1. `Select` is the exact meaning of the
// diamond whatever the operands are, and `sccp` already folds one whose
// condition is constant.
//
// Apart from selecting between identical loads (see select_address),
// the only instructions this moves are ones
// `is_speculatable` accepts, which excludes every memory op, call, barrier and
// anything that can trap. So no memory operation is reordered with respect to
// any other, which is what `Instruction::is_memory_barrier()` requires.
//

use super::facts::{CmpFacts, ConstMap};
use super::{BasicBlockId, Function, InsnEffect, Instruction, NanCompare, Opcode, PseudoId};
use crate::arch::mapping::has_quiet_relational;
use crate::types::TypeTable;
use crate::units::Bits;
use std::collections::{HashSet, VecDeque};

/// Whether `insn` may be executed on a path that would not have run it.
///
/// Derived from [`Instruction::effect`] so speculation shares one side-effect
/// classification with DCE and constant folding: only `InsnEffect::Pure`
/// instructions (no memory access, no trap, no FP exception) may be hoisted,
/// excluding structural SSA instructions, deferred placeholders, and `TlsAddr`
/// (which may lower to a `__tls_get_addr` call under PIC).
fn is_speculatable(insn: &Instruction, types: &TypeTable) -> bool {
    insn.effect(Some(types)) == InsnEffect::Pure
        && !matches!(
            insn.op,
            Opcode::Phi
                | Opcode::PhiSource
                | Opcode::ConstantP
                | Opcode::ObjectSize(_)
                | Opcode::VaArgPackLen
                | Opcode::TlsAddr
        )
}

/// What is known while diamonds are collapsed: enough to tell when a
/// signaling comparison may be speculated as its quiet twin.
struct Speculation<'a> {
    types: &'a TypeTable,
    consts: ConstMap,
    cmps: CmpFacts,
}

impl Speculation<'_> {
    /// Whether `insn`, a signaling float comparison in an arm reached when
    /// `cond` is `arm_on_true`, may run unconditionally as its quiet twin.
    ///
    /// The two give the same answer always, and raise the same exceptions
    /// for ordered operands; they differ only on an unordered pair. So when
    /// reaching the arm proves the pair ordered -- `isunordered(x, y) ||
    /// x < y`, `(x < y) && (x > y)` -- the quiet one stands in for the
    /// signaling one where the arm ran, and raises nothing where it did not.
    /// Speculating the signaling one would raise invalid for
    /// `isunordered(x, y) || x < y` with a NaN, which never evaluates
    /// `x < y`. `isnan(x) || x < y` proves nothing about `y`, and keeps its
    /// branch.
    ///
    /// Not for a format with no quiet relational of its own (binary128),
    /// whose guarded form `emit_compare` built on purpose.
    fn relaxes(&self, insn: &Instruction, cond: PseudoId, arm_on_true: bool) -> bool {
        let (Some(cmp), Some(operand), [lhs, rhs]) = (
            insn.op.float_cmp(),
            insn.operand_type(),
            insn.src.as_slice(),
        ) else {
            return false;
        };
        cmp.nan() == NanCompare::Signaling
            && has_quiet_relational(self.types, operand)
            && self.cmps.proves_ordered(
                &self.consts,
                cond,
                arm_on_true,
                (*lhs, *rhs),
                insn.operand_width().get(),
            )
    }
}

/// One recognized diamond: either a one-armed short-circuit triangle
/// (`pred -> arm -> merge` + `pred -> merge`) or a two-armed `if/else`
/// diamond (`pred -> arm_true -> merge` + `pred -> arm_false -> merge`).
struct Diamond {
    /// The block ending in the conditional branch.
    pred: BasicBlockId,
    /// True-edge arm block (present for true-arm triangles and two-armed diamonds).
    arm_true: Option<BasicBlockId>,
    /// False-edge arm block (present for false-arm triangles and two-armed diamonds).
    arm_false: Option<BasicBlockId>,
    /// Where both paths meet.
    merge: BasicBlockId,
    /// The branch condition.
    cond: PseudoId,
    /// Each phi at the merge, by position, with the values it takes when the
    /// branch goes true and when it goes false: the select it becomes.
    selects: Vec<(usize, PseudoId, PseudoId)>,
}

impl Diamond {
    fn arms(&self) -> impl Iterator<Item = BasicBlockId> {
        self.arm_true.into_iter().chain(self.arm_false)
    }
}

/// Collapse every short-circuit triangle and two-armed diamond whose arm(s)
/// are safe to speculate.
///
/// A worklist in block order. Collapsing the inner diamond of `a && b && c`
/// turns its predecessor into a straight-line arm, which is what makes the
/// outer diamond recognizable -- so after a collapse only the blocks that
/// branch to that predecessor are looked at again. Dead arms are removed
/// once at the end through `cfg::remove_unreachable_blocks`.
pub fn run(func: &mut Function, types: &TypeTable) -> bool {
    let consts = ConstMap::new(func);
    let cmps = CmpFacts::new(func, &consts);
    let mut known = Speculation {
        types,
        consts,
        cmps,
    };
    let mut queue: VecDeque<BasicBlockId> = func.blocks.iter().map(|b| b.id).collect();
    let mut queued: HashSet<BasicBlockId> = queue.iter().copied().collect();
    let mut dead: HashSet<BasicBlockId> = HashSet::new();
    let mut collapsed = false;
    while let Some(b) = queue.pop_front() {
        queued.remove(&b);
        if dead.contains(&b) {
            continue;
        }
        select_address(func, b, types);
        let Some(d) = recognize(func, b, &known) else {
            continue;
        };
        collapse(func, &d, &mut known);
        collapsed = true;
        for arm in d.arms() {
            dead.insert(arm);
        }
        let outer: Vec<BasicBlockId> = func
            .get_block(d.pred)
            .map(|p| p.parents.to_vec())
            .unwrap_or_default();
        for p in outer {
            if !dead.contains(&p) && queued.insert(p) {
                queue.push_back(p);
            }
        }
    }
    if !collapsed {
        return false;
    }
    func.remove_unreachable_blocks();
    true
}

/// Speculation budget for the arm(s) collapsed into a predecessor.
/// Short-circuit diamonds (`a && b`, `(a || b) && (c || d)`) and small
/// `if (c) x = a; else x = b;` diamonds have only a few cheap operations;
/// larger or multiply-heavy arms stay behind their branch.
// Sink matching loads into the join. Each arm consists entirely of
// one read and its phi source, so no memory operation is crossed.
// Only the selected argument is dereferenced, even if the other is null.
fn select_address(f: &mut Function, p: BasicBlockId, t: &TypeTable) -> Option<()> {
    let pred = f.get_block(p)?;
    if pred.has_mid_block_edge() {
        return None;
    }
    let term = pred.insns.last()?;
    if term.op != Opcode::Cbr {
        return None;
    }
    let (a, b) = (term.bb_true()?, term.bb_false()?);
    let arm = |id| {
        let block = f.get_block(id)?;
        let [load, source, br] = block.insns.as_slice() else {
            return None;
        };
        if block.parents.as_slice() != [p]
            || block.addr_taken
            || (load.op, source.op, br.op) != (Opcode::Load, Opcode::PhiSource, Opcode::Br)
            || load.is_volatile_access()
            || source.src[0] != load.target()?
            || !matches!(f.get_pseudo(load.src[0])?.kind, super::PseudoKind::Arg(_))
        {
            return None;
        }
        Some((br.bb_true()?, load, source.target()?))
    };
    let (join, x, sx) = arm(a)?;
    let (other, y, sy) = arm(b)?;
    if join != other
        || join == p
        || a == b
        || x.typ() != y.typ()
        || x.size != y.size
        || x.offset() != y.offset()
        || !t.is_integer(x.typ()?)
    {
        return None;
    }
    let block = f.get_block(join)?;
    let phi = block.insns.first()?;
    if block.parents.len() != 2
        || block.addr_taken
        || phi.op != Opcode::Phi
        || !phi.phi_list().contains(&(a, sx))
        || !phi.phi_list().contains(&(b, sy))
        || block.insns[1..].iter().any(|i| i.op == Opcode::Phi)
    {
        return None;
    }
    let mut read = x.clone();
    read.set_target(phi.target());
    let addr = f.create_reg_pseudo();
    read.src[0] = addr;
    for id in [a, b] {
        let [load, source, ..] = f.get_block_mut(id)?.insns.as_mut_slice() else {
            unreachable!()
        };
        *source.phi_list_mut() = vec![(join, addr)];
        source.src[0] = load.src[0];
        source.set_typ(Some(t.void_ptr_id));
        source.size = Bits::new(64);
        load.kill();
    }
    let join = &mut f.get_block_mut(join)?.insns;
    join[0].set_typ(Some(t.void_ptr_id));
    join[0].size = Bits::new(64);
    join[0].set_target(Some(addr));
    join.insert(1, read);
    Some(())
}

const MAX_ARM_INSNS: usize = 6;
const MAX_ARM_COST: usize = 8;
const MAX_MERGE_SELECTS: usize = 4;

fn spec_cost(op: Opcode) -> usize {
    match op {
        Opcode::Nop | Opcode::PhiSource => 0,
        Opcode::Mul => 3,
        _ => 1,
    }
}

#[derive(Default)]
struct ArmBudget {
    insns: usize,
    cost: usize,
}

/// Check that `arm` is a valid straight-line arm (`parents == [pred]`, ends
/// in `Br merge`, non-`addr_taken`, no mid-block edges, all instructions
/// speculatable or relaxable) and accumulate its instruction count and cost.
fn check_arm(
    func: &Function,
    (pred, arm, merge): (BasicBlockId, BasicBlockId, BasicBlockId),
    (cond, arm_on_true): (PseudoId, bool),
    known: &Speculation,
    budget: &mut ArmBudget,
) -> bool {
    let Some(a) = func.get_block(arm) else {
        return false;
    };
    if a.parents.as_slice() != [pred] || a.addr_taken || a.has_mid_block_edge() {
        return false;
    }
    match a.insns.last() {
        Some(last) if last.op == Opcode::Br && last.bb_true() == Some(merge) => {}
        _ => return false,
    }
    for i in &a.insns[..a.insns.len() - 1] {
        if i.op == Opcode::PhiSource || i.op == Opcode::Nop {
            continue;
        }
        if !(is_speculatable(i, known.types) || known.relaxes(i, cond, arm_on_true)) {
            return false;
        }
        budget.insns += 1;
        budget.cost += spec_cost(i.op);
        if budget.insns > MAX_ARM_INSNS || budget.cost > MAX_ARM_COST {
            return false;
        }
    }
    true
}

/// Whether `pred` ends a one-armed triangle or two-armed diamond this pass
/// can collapse.
fn recognize(func: &Function, pred: BasicBlockId, known: &Speculation) -> Option<Diamond> {
    let p = func.get_block(pred)?;
    if p.has_mid_block_edge() {
        return None;
    }
    let term = p.insns.last()?;
    if term.op != Opcode::Cbr {
        return None;
    }
    let (t, f) = (term.bb_true()?, term.bb_false()?);
    let cond = *term.src.first()?;
    if t == f {
        return None;
    }

    // Case 1: One-armed triangle (one edge jumps straight to `merge`, the
    // other goes through `arm -> merge`).
    for (arm, merge, arm_on_true) in [(t, f, true), (f, t, false)] {
        if merge == pred {
            continue;
        }
        let mut budget = ArmBudget::default();
        if !check_arm(
            func,
            (pred, arm, merge),
            (cond, arm_on_true),
            known,
            &mut budget,
        ) {
            continue;
        }
        let m = func.get_block(merge)?;
        if m.parents.len() != 2 || !m.parents.contains(&pred) || !m.parents.contains(&arm) {
            continue;
        }
        let (true_edge, false_edge) = if arm_on_true {
            (arm, pred)
        } else {
            (pred, arm)
        };
        let Some(selects) = merge_selects(func, known.types, merge, true_edge, false_edge) else {
            continue;
        };
        if selects.len() > MAX_MERGE_SELECTS {
            continue;
        }
        return Some(Diamond {
            pred,
            arm_true: arm_on_true.then_some(arm),
            arm_false: (!arm_on_true).then_some(arm),
            merge,
            cond,
            selects,
        });
    }

    // Case 2: Two-armed diamond (`pred -> t -> merge` and `pred -> f -> merge`).
    let t_block = func.get_block(t)?;
    let f_block = func.get_block(f)?;
    let merge = match (t_block.insns.last(), f_block.insns.last()) {
        (Some(lt), Some(lf))
            if lt.op == Opcode::Br && lf.op == Opcode::Br && lt.bb_true() == lf.bb_true() =>
        {
            lt.bb_true()?
        }
        _ => return None,
    };
    if merge == pred || merge == t || merge == f {
        return None;
    }
    let mut budget = ArmBudget::default();
    if !check_arm(func, (pred, t, merge), (cond, true), known, &mut budget)
        || !check_arm(func, (pred, f, merge), (cond, false), known, &mut budget)
    {
        return None;
    }
    let m = func.get_block(merge)?;
    if m.parents.len() != 2 || !m.parents.contains(&t) || !m.parents.contains(&f) {
        return None;
    }
    let selects = merge_selects(func, known.types, merge, t, f)?;
    if selects.len() > MAX_MERGE_SELECTS {
        return None;
    }
    Some(Diamond {
        pred,
        arm_true: Some(t),
        arm_false: Some(f),
        merge,
        cond,
        selects,
    })
}

/// The value a `PhiSource` targeting `psrc` carries, if it is in `bb`.
fn phi_source_value(func: &Function, bb: BasicBlockId, psrc: PseudoId) -> Option<PseudoId> {
    func.get_block(bb)?
        .insns
        .iter()
        .find(|i| i.op == Opcode::PhiSource && i.target() == Some(psrc))
        .and_then(|i| i.src.first().copied())
}

/// The select each phi at `merge` becomes, taking the value along
/// `true_edge` when `cond` is true and along `false_edge` when false, or
/// `None` if any phi's value along either edge is missing or its type/width
/// is not supported by `Opcode::Select` (`<= 64`-bit non-complex, non-vector
/// scalar, matching `Linearizer`'s `Select` admission rule).
fn merge_selects(
    func: &Function,
    types: &TypeTable,
    merge: BasicBlockId,
    true_edge: BasicBlockId,
    false_edge: BasicBlockId,
) -> Option<Vec<(usize, PseudoId, PseudoId)>> {
    let m = func.get_block(merge)?;
    let mut selects = Vec::new();
    for (i, insn) in m.insns.iter().enumerate() {
        if insn.op != Opcode::Phi {
            continue;
        }
        let typ = insn.typ()?;
        if insn.size > Bits::new(64)
            || !types.is_scalar(typ)
            || types.is_complex(typ)
            || types.is_vector(typ)
        {
            return None;
        }
        let from = |b: BasicBlockId| -> Option<PseudoId> {
            insn.phi_list()
                .iter()
                .find(|(pb, _)| *pb == b)
                .and_then(|(_, ps)| phi_source_value(func, b, *ps))
        };
        let (v_true, v_false) = (from(true_edge)?, from(false_edge)?);
        selects.push((i, v_true, v_false));
    }
    Some(selects)
}

fn collapse(func: &mut Function, d: &Diamond, known: &mut Speculation) {
    let merge_idx = func.block_index(d.merge).expect("merge exists");
    let two_armed = d.arm_true.is_some() && d.arm_false.is_some();

    // Move each arm's computation into the predecessor, ahead of its branch.
    // `PhiSource` does not come with it: the phi it fed is about to stop
    // existing. A signaling comparison goes as its quiet twin (`recognize`
    // admitted it only where `Speculation::relaxes` proved them equivalent).
    let mut body: Vec<Instruction> = Vec::new();
    for arm in d.arms() {
        let arm_idx = func.block_index(arm).expect("arm exists");
        let insns = &func.blocks[arm_idx].insns;
        body.extend(
            insns[..insns.len() - 1]
                .iter()
                .filter(|i| i.op != Opcode::PhiSource && i.op != Opcode::Nop)
                .map(|i| {
                    let mut i = i.clone();
                    if let Some(cmp) = i.op.float_cmp() {
                        i.op = cmp.quiet().into();
                    }
                    i
                }),
        );
    }
    let pred_idx = func.block_index(d.pred).expect("pred exists");
    let at = func.blocks[pred_idx].insns.len() - 1;
    for (n, insn) in body.into_iter().enumerate() {
        func.blocks[pred_idx].insns.insert(at + n, insn);
    }

    // Kill any `PhiSource` in `pred` feeding `merge` (present in one-armed
    // triangles).
    for insn in &mut func.blocks[pred_idx].insns {
        if insn.op == Opcode::PhiSource {
            insn.kill();
        }
    }

    // The branch goes straight to the merge now.
    let last = func.blocks[pred_idx].insns.len() - 1;
    let pos = func.blocks[pred_idx].insns[last].pos;
    func.blocks[pred_idx].insns[last] = Instruction::br(d.merge);
    func.blocks[pred_idx].insns[last].pos = pos;

    // Replace each phi with the select it turned out to be.
    for &(i, v_true, v_false) in &d.selects {
        let insn = &mut func.blocks[merge_idx].insns[i];
        let (target, typ, size) = (insn.target(), insn.typ(), insn.size);
        *insn = Instruction::select(
            target.expect("a phi defines a value"),
            d.cond,
            v_true,
            v_false,
            typ.expect("a phi carries its type"),
            size,
        );
        // An outer diamond may branch on it: `a || b || c`.
        known.cmps.record(&known.consts, insn);
    }

    // CFG: unlink the collapsed arm(s); for a two-armed diamond, link
    // `pred -> merge` directly.
    for arm in d.arms() {
        func.remove_edge(d.pred, arm);
        func.remove_edge(arm, d.merge);
    }
    if two_armed {
        func.add_edge(d.pred, d.merge);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::{BasicBlock, Pseudo, PseudoId};
    use crate::target::Target;
    use crate::types::TypeTable;
    use crate::units::Bits;

    /// The pass, for the host's types.
    fn run(func: &mut Function) -> bool {
        super::run(func, &TypeTable::new(&Target::host()))
    }

    /// `cond ? <arm> : 0` as the front end builds it: a two-block diamond
    /// whose arm computes one instruction and feeds a phi at the merge.
    ///
    /// `arm_body` is the instruction placed in the arm, which is what decides
    /// whether the diamond may be collapsed at all.
    fn diamond(arm_body: Instruction) -> Function {
        let types = TypeTable::new(&Target::host());
        let mut func = Function::new("test", types.int_id);
        let int = types.int_id;

        func.add_pseudo(Pseudo::arg(PseudoId(0), 0));
        func.add_pseudo(Pseudo::val(PseudoId(1), 0)); // the short-circuit 0
        func.add_pseudo(Pseudo::reg(PseudoId(2), 2)); // the arm's value
        func.add_pseudo(Pseudo::reg(PseudoId(3), 3)); // pred's PhiSource
        func.add_pseudo(Pseudo::reg(PseudoId(4), 4)); // arm's PhiSource
        func.add_pseudo(Pseudo::reg(PseudoId(5), 5)); // the phi
        func.next_pseudo = 10;

        let (pred, arm, merge) = (BasicBlockId(0), BasicBlockId(1), BasicBlockId(2));

        let mut b0 = BasicBlock::new(pred);
        b0.add_insn(Instruction::new(Opcode::Entry));
        let mut ps0 = Instruction::phi_source(PseudoId(3), PseudoId(1), int, Bits::new(32));
        *ps0.phi_list_mut() = vec![(merge, PseudoId(5))];
        b0.add_insn(ps0);
        b0.add_insn(Instruction::cbr(PseudoId(0), arm, merge));
        b0.children = (vec![arm, merge]).into();

        let mut b1 = BasicBlock::new(arm);
        b1.add_insn(arm_body);
        let mut ps1 = Instruction::phi_source(PseudoId(4), PseudoId(2), int, Bits::new(32));
        *ps1.phi_list_mut() = vec![(merge, PseudoId(5))];
        b1.add_insn(ps1);
        b1.add_insn(Instruction::br(merge));
        b1.parents = (vec![pred]).into();
        b1.children = (vec![merge]).into();

        let mut b2 = BasicBlock::new(merge);
        let mut phi = Instruction::phi(PseudoId(5), int, Bits::new(32));
        *phi.phi_list_mut() = vec![(pred, PseudoId(3)), (arm, PseudoId(4))];
        b2.add_insn(phi);
        b2.add_insn(Instruction::ret(Some(PseudoId(5))));
        b2.parents = (vec![pred, arm]).into();

        for bb in [b0, b1, b2] {
            func.add_block(bb);
        }
        func.entry = pred;
        func
    }

    fn pure_arm() -> Instruction {
        let types = TypeTable::new(&Target::host());
        Instruction::compare(
            Opcode::SetNe,
            PseudoId(2),
            (PseudoId(0), PseudoId(1)),
            (types.int_id, Bits::new(32)),
            (types.int_id, Bits::new(32)),
        )
    }

    #[test]
    fn ifconv_collapses_a_pure_diamond_into_a_select() {
        let mut func = diamond(pure_arm());
        assert!(run(&mut func));
        assert_eq!(func.blocks.len(), 2, "the arm is gone");
        let merge = func.get_block(BasicBlockId(2)).expect("merge survives");
        assert_eq!(merge.insns[0].op, Opcode::Select);
        // `cbr cond, arm, merge`: the arm is the *true* edge, so its value is
        // the true arm of the select.
        assert_eq!(
            merge.insns[0].src,
            vec![PseudoId(0), PseudoId(2), PseudoId(1)]
        );
        assert_eq!(merge.parents.as_slice(), &[BasicBlockId(0)]);
        let pred = func.get_block(BasicBlockId(0)).expect("pred survives");
        assert_eq!(pred.children.as_slice(), &[BasicBlockId(2)]);
        assert_eq!(pred.insns.last().unwrap().op, Opcode::Br);
        assert_eq!(
            pred.insns.last().unwrap().bb_false(),
            None,
            "a folded branch must not keep a stale target"
        );
    }

    /// A quiet float comparison raises nothing for a quiet NaN, so it is
    /// speculated like an integer one. A signaling one -- C's `<` -- is not,
    /// behind a condition that says nothing about its operands. Float
    /// arithmetic is not either: a division can raise divide-by-zero.
    #[test]
    fn ifconv_speculates_a_quiet_float_comparison_but_not_float_arithmetic() {
        let types = TypeTable::new(&Target::host());
        for op in [
            Opcode::FCmpOEq,
            Opcode::FCmpONe,
            Opcode::FCmpOLt,
            Opcode::FCmpOLe,
            Opcode::FCmpOGt,
            Opcode::FCmpOGe,
        ] {
            let arm = Instruction::test_binary(
                op,
                PseudoId(2),
                (PseudoId(0), PseudoId(1)),
                types.double_id,
                Bits::new(64),
            );
            let mut func = diamond(arm);
            assert!(run(&mut func), "{op:?} must be speculated");
            let merge = func.get_block(BasicBlockId(2)).expect("merge survives");
            assert_eq!(merge.insns[0].op, Opcode::Select, "{op:?}");
        }
        for op in [
            Opcode::FCmpsOLt,
            Opcode::FCmpsOLe,
            Opcode::FCmpsOGt,
            Opcode::FCmpsOGe,
        ] {
            let mut arm = Instruction::test_binary(
                op,
                PseudoId(2),
                (PseudoId(0), PseudoId(1)),
                types.double_id,
                Bits::new(64),
            );
            arm.set_src_typ(Some(types.double_id));
            let mut func = diamond(arm);
            assert!(!run(&mut func), "{op:?} must not be speculated");
        }
        let fdiv = Instruction::binop(
            Opcode::FDiv,
            PseudoId(2),
            PseudoId(0),
            PseudoId(1),
            types.double_id,
            Bits::new(64),
        );
        let mut func = diamond(fdiv);
        assert!(!run(&mut func), "a float division must not be speculated");
        // Nor anything else that rounds: a product can overflow, a
        // narrowing conversion too, and `(int)x` is invalid for a NaN.
        for op in [Opcode::FAdd, Opcode::FSub, Opcode::FMul] {
            let arm = Instruction::binop(
                op,
                PseudoId(2),
                PseudoId(0),
                PseudoId(1),
                types.double_id,
                Bits::new(64),
            );
            let mut func = diamond(arm);
            assert!(!run(&mut func), "{op:?} must not be speculated");
        }
        for (op, from, to) in [
            (Opcode::FCvtF, types.double_id, types.float_id),
            (Opcode::FCvtS, types.double_id, types.int_id),
            (Opcode::SCvtF, types.long_id, types.double_id),
        ] {
            let mut arm = Instruction::unop(op, PseudoId(2), PseudoId(0), to, types.value_bits(to));
            arm.set_src_typ(Some(from));
            arm.set_src_size(Bits::new(64));
            assert!(arm.may_raise_fp_exception(&types), "{op:?}");
            let mut func = diamond(arm);
            assert!(!run(&mut func), "{op:?} must not be speculated");
        }
    }

    /// `f(a, b)` from `src` after one run of the pass: how many branches it
    /// still has, and the float comparisons it computes.
    fn after_ifconv(src: &str, target: &Target) -> (usize, Vec<Opcode>) {
        let (mut module, types) =
            crate::ir::linearize::test_linearize::linearize_source_with_types(src, target);
        let func = module
            .functions
            .iter_mut()
            .find(|f| f.name == "f")
            .expect("f");
        super::run(func, &types);
        let ops: Vec<Opcode> = func
            .blocks
            .iter()
            .flat_map(|b| b.insns.iter())
            .map(|i| i.op)
            .collect();
        let branches = ops.iter().filter(|op| **op == Opcode::Cbr).count();
        (
            branches,
            ops.into_iter()
                .filter(|op| op.is_float_comparison())
                .collect(),
        )
    }

    /// A signaling comparison is speculated only as its quiet twin, and only
    /// where reaching the arm proves its operands ordered: there the two
    /// raise the same, and off the arm the quiet one raises nothing. With a
    /// NaN `a`, `isnan(a) || a < b` never evaluates `a < b`, and must not
    /// raise invalid; `(a < b) && (a > b)` evaluates `a > b` only once
    /// `a < b` has held, which no NaN does.
    #[test]
    fn ifconv_speculates_a_signaling_comparison_only_where_its_operands_are_ordered() {
        use Opcode::*;
        let host = Target::host();
        let fold = |cond: &str| {
            let src = format!("int f(double a, double b, double c, int k) {{ return {cond}; }}");
            after_ifconv(&src, &host)
        };
        for (cond, want) in [
            ("(a < b) && (a > b)", vec![FCmpsOLt, FCmpOGt]),
            ("(a < b) && (b < a)", vec![FCmpsOLt, FCmpOLt]),
            (
                "__builtin_isunordered(a, b) || a >= b",
                vec![FCmpONe, FCmpONe, FCmpOGe],
            ),
            (
                "!__builtin_isunordered(b, a) && a <= b",
                vec![FCmpONe, FCmpONe, FCmpOLe],
            ),
        ] {
            assert_eq!(fold(cond), (0, want), "{cond}");
        }
        for (cond, want) in [
            // The arm runs when `a < b` failed, which a NaN does.
            ("(a < b) || (a > b)", vec![FCmpsOLt, FCmpsOGt]),
            // Only `a` is known not to be a NaN.
            ("__builtin_isnan(a) || a < b", vec![FCmpONe, FCmpsOLt]),
            ("k && a < b", vec![FCmpsOLt]),
            // Another pair.
            ("(a < c) && (a > b)", vec![FCmpsOLt, FCmpsOGt]),
        ] {
            assert_eq!(fold(cond), (1, want), "{cond}");
        }
        // binary128 keeps the signaling call behind its branch: it has no
        // quiet relational to relax to.
        let a64 = Target::new(crate::target::Arch::Aarch64, crate::target::Os::Linux);
        let src = "int f(long double a, long double b) \
                   { return __builtin_isunordered(a, b) || a >= b; }";
        assert_eq!(
            after_ifconv(src, &a64),
            (1, vec![FCmpONe, FCmpONe, FCmpsOGe])
        );
    }

    /// The guarantee C makes: the right operand of `&&` does not run when the
    /// left has already decided. Speculating one that calls, touches memory,
    /// or can trap breaks exactly the guard someone wrote it for.
    #[test]
    fn ifconv_refuses_an_arm_that_cannot_be_speculated() {
        let types = TypeTable::new(&Target::host());
        let unsafe_arms = [
            (
                "call",
                Instruction::call(
                    Some(PseudoId(2)),
                    "f",
                    vec![],
                    vec![],
                    types.int_id,
                    Bits::new(32),
                ),
            ),
            (
                "load",
                Instruction::load(PseudoId(2), PseudoId(0), 0, types.int_id, Bits::new(32)),
            ),
            (
                "divide",
                Instruction::binop(
                    Opcode::DivS,
                    PseudoId(2),
                    PseudoId(0),
                    PseudoId(1),
                    types.int_id,
                    Bits::new(32),
                ),
            ),
            (
                "shift",
                Instruction::binop(
                    Opcode::Asr,
                    PseudoId(2),
                    PseudoId(0),
                    PseudoId(1),
                    types.int_id,
                    Bits::new(32),
                ),
            ),
        ];
        for (what, insn) in unsafe_arms {
            let mut func = diamond(insn);
            assert!(!run(&mut func), "a {what} must not be speculated");
            assert_eq!(func.blocks.len(), 3, "{what}: the diamond must survive");
        }
    }

    #[test]
    fn ifconv_leaves_the_ir_valid() {
        let mut func = diamond(pure_arm());
        run(&mut func);
        assert!(
            crate::ir::validate::validate_function(&func).is_ok(),
            "{:?}",
            crate::ir::validate::validate_function(&func).err()
        );
    }

    /// A merge reached from somewhere else as well is not this diamond's
    /// join, and collapsing it would disturb a phi that has nothing to do
    /// with the branch.
    #[test]
    fn ifconv_refuses_a_merge_with_another_predecessor() {
        let mut func = diamond(pure_arm());
        let outside = BasicBlockId(9);
        let mut bb = BasicBlock::new(outside);
        bb.add_insn(Instruction::br(BasicBlockId(2)));
        bb.children = (vec![BasicBlockId(2)]).into();
        func.add_block(bb);
        func.get_block_mut(BasicBlockId(2))
            .unwrap()
            .parents
            .push(outside);

        assert!(!run(&mut func));
    }

    /// Collapsing removes the predecessor's `PhiSource`s and the arm's edge
    /// into the merge, which takes every merge phi's operands with them. A
    /// phi whose incoming values cannot both be found where the edges say
    /// they are has no select to become, so the whole diamond stays: turning
    /// the phis it can find into selects would leave this one reading a
    /// value nothing supplies any more.
    #[test]
    fn ifconv_refuses_a_merge_phi_it_cannot_collapse() {
        let types = TypeTable::new(&Target::host());
        let int = types.int_id;
        let mut func = diamond(pure_arm());
        let (pred, arm, merge) = (BasicBlockId(0), BasicBlockId(1), BasicBlockId(2));
        // A second phi, whose operand along `pred` names a pseudo no
        // `PhiSource` in `pred` defines.
        for id in 6..=8 {
            func.add_pseudo(Pseudo::reg(PseudoId(id), id));
        }
        let mut ps = Instruction::phi_source(PseudoId(8), PseudoId(0), int, Bits::new(32));
        *ps.phi_list_mut() = vec![(merge, PseudoId(6))];
        func.get_block_mut(arm)
            .unwrap()
            .insert_before_terminator(ps);
        let mut phi = Instruction::phi(PseudoId(6), int, Bits::new(32));
        *phi.phi_list_mut() = vec![(pred, PseudoId(7)), (arm, PseudoId(8))];
        func.get_block_mut(merge).unwrap().insns.insert(1, phi);

        assert!(!run(&mut func), "the diamond must not be collapsed");
        assert_eq!(func.blocks.len(), 3, "the arm must survive");
        let merge = func.get_block(merge).unwrap();
        assert!(
            merge.insns[..2].iter().all(|i| i.op == Opcode::Phi),
            "neither phi may become a select"
        );
        assert_eq!(
            func.get_block(pred).unwrap().insns[1].op,
            Opcode::PhiSource,
            "the predecessor keeps its PhiSource"
        );
    }

    /// Every phi at the merge becomes a select, each over its own pair of
    /// incoming values, and every `PhiSource` that fed them goes.
    #[test]
    fn ifconv_collapses_every_merge_phi() {
        let types = TypeTable::new(&Target::host());
        let int = types.int_id;
        let mut func = diamond(pure_arm());
        let (pred, arm, merge) = (BasicBlockId(0), BasicBlockId(1), BasicBlockId(2));
        for id in 6..=8 {
            func.add_pseudo(Pseudo::reg(PseudoId(id), id));
        }
        let mut ps_pred = Instruction::phi_source(PseudoId(7), PseudoId(0), int, Bits::new(32));
        *ps_pred.phi_list_mut() = vec![(merge, PseudoId(6))];
        func.get_block_mut(pred)
            .unwrap()
            .insert_before_terminator(ps_pred);
        let mut ps_arm = Instruction::phi_source(PseudoId(8), PseudoId(1), int, Bits::new(32));
        *ps_arm.phi_list_mut() = vec![(merge, PseudoId(6))];
        func.get_block_mut(arm)
            .unwrap()
            .insert_before_terminator(ps_arm);
        let mut phi = Instruction::phi(PseudoId(6), int, Bits::new(32));
        *phi.phi_list_mut() = vec![(pred, PseudoId(7)), (arm, PseudoId(8))];
        func.get_block_mut(merge).unwrap().insns.insert(1, phi);

        assert!(run(&mut func));
        let m = func.get_block(merge).unwrap();
        assert_eq!(m.insns[0].op, Opcode::Select);
        assert_eq!(m.insns[0].src, vec![PseudoId(0), PseudoId(2), PseudoId(1)]);
        assert_eq!(m.insns[1].op, Opcode::Select);
        assert_eq!(m.insns[1].src, vec![PseudoId(0), PseudoId(1), PseudoId(0)]);
        assert!(func
            .blocks
            .iter()
            .flat_map(|b| &b.insns)
            .all(|i| i.op != Opcode::PhiSource));
        assert!(crate::ir::validate::validate_function(&func).is_ok());
    }

    #[test]
    fn ifconv_is_idempotent() {
        let mut func = diamond(pure_arm());
        assert!(run(&mut func));
        assert!(!run(&mut func), "a second run must find nothing");
    }

    /// An arm that exceeds the speculation cost cap (e.g. many multiplies)
    /// stays behind its branch instead of running unconditionally.
    #[test]
    fn ifconv_refuses_expensive_arm() {
        let types = TypeTable::new(&Target::host());
        let int = types.int_id;
        let mut func = diamond(pure_arm());
        let arm = func.get_block_mut(BasicBlockId(1)).unwrap();
        // Replace the single cheap op with 4 multiplies (cost 12 > MAX_ARM_COST).
        arm.insns.remove(0);
        let mut cur = PseudoId(0);
        for k in 0..4u32 {
            let dst = PseudoId(20 + k);
            func.add_pseudo(Pseudo::reg(dst, 20 + k));
            let mul = Instruction::binop(Opcode::Mul, dst, cur, PseudoId(1), int, Bits::new(32));
            func.get_block_mut(BasicBlockId(1))
                .unwrap()
                .insns
                .insert(k as usize, mul);
            cur = dst;
        }
        func.next_pseudo = 30;
        assert!(!run(&mut func), "expensive multiply arm must keep branch");
        assert_eq!(func.blocks.len(), 3);
    }

    /// A predecessor with a mid-block edge (`asm goto`) must never be collapsed.
    #[test]
    fn ifconv_refuses_mid_block_edge_predecessor() {
        let mut func = diamond(pure_arm());
        let mut asm = Instruction::new(Opcode::Asm);
        asm.extra_mut().asm_data = Some(Box::new(crate::ir::AsmData {
            template: "jmp %l[out]".to_string(),
            outputs: vec![],
            inputs: vec![],
            clobbers: vec![],
            goto_labels: vec![(BasicBlockId(2), "out".to_string())],
        }));
        func.get_block_mut(BasicBlockId(0))
            .unwrap()
            .insns
            .insert(1, asm);
        assert!(
            !run(&mut func),
            "predecessor with asm goto mid-block edge must not be collapsed"
        );
    }

    /// Two-armed diamond: `if (c) x = a + 1; else x = a + 2;` collapses to
    /// straight-line code with a `Select` and both arms deleted.
    #[test]
    fn ifconv_collapses_two_armed_diamond() {
        let types = TypeTable::new(&Target::host());
        let int = types.int_id;
        let mut func = Function::new("two_arm", int);
        func.add_pseudo(Pseudo::arg(PseudoId(0), 0)); // cond
        func.add_pseudo(Pseudo::arg(PseudoId(1), 1)); // a
        func.add_pseudo(Pseudo::val(PseudoId(2), 1));
        func.add_pseudo(Pseudo::val(PseudoId(3), 2));
        for id in 4..=8 {
            func.add_pseudo(Pseudo::reg(PseudoId(id), id));
        }
        func.next_pseudo = 10;

        let mut b0 = BasicBlock::new(BasicBlockId(0));
        b0.add_insn(Instruction::new(Opcode::Entry));
        b0.add_insn(Instruction::cbr(
            PseudoId(0),
            BasicBlockId(1),
            BasicBlockId(2),
        ));

        let mut b1 = BasicBlock::new(BasicBlockId(1));
        b1.add_insn(Instruction::binop(
            Opcode::Add,
            PseudoId(4),
            PseudoId(1),
            PseudoId(2),
            int,
            Bits::new(32),
        ));
        let mut ps1 = Instruction::phi_source(PseudoId(6), PseudoId(4), int, Bits::new(32));
        *ps1.phi_list_mut() = vec![(BasicBlockId(3), PseudoId(8))];
        b1.add_insn(ps1);
        b1.add_insn(Instruction::br(BasicBlockId(3)));

        let mut b2 = BasicBlock::new(BasicBlockId(2));
        b2.add_insn(Instruction::binop(
            Opcode::Add,
            PseudoId(5),
            PseudoId(1),
            PseudoId(3),
            int,
            Bits::new(32),
        ));
        let mut ps2 = Instruction::phi_source(PseudoId(7), PseudoId(5), int, Bits::new(32));
        *ps2.phi_list_mut() = vec![(BasicBlockId(3), PseudoId(8))];
        b2.add_insn(ps2);
        b2.add_insn(Instruction::br(BasicBlockId(3)));

        let mut b3 = BasicBlock::new(BasicBlockId(3));
        let mut phi = Instruction::phi(PseudoId(8), int, Bits::new(32));
        *phi.phi_list_mut() = vec![
            (BasicBlockId(1), PseudoId(6)),
            (BasicBlockId(2), PseudoId(7)),
        ];
        b3.add_insn(phi);
        b3.add_insn(Instruction::ret(Some(PseudoId(8))));

        for b in [b0, b1, b2, b3] {
            func.add_block(b);
        }
        func.entry = BasicBlockId(0);
        func.add_edge(BasicBlockId(0), BasicBlockId(1));
        func.add_edge(BasicBlockId(0), BasicBlockId(2));
        func.add_edge(BasicBlockId(1), BasicBlockId(3));
        func.add_edge(BasicBlockId(2), BasicBlockId(3));

        assert!(crate::ir::validate::validate_function(&func).is_ok());
        assert!(run(&mut func));
        assert!(crate::ir::validate::validate_function(&func).is_ok());
        assert_eq!(func.blocks.len(), 2);
        let merge = func.get_block(BasicBlockId(3)).unwrap();
        assert_eq!(merge.insns[0].op, Opcode::Select);
        assert_eq!(
            merge.insns[0].src,
            vec![PseudoId(0), PseudoId(4), PseudoId(5)]
        );
    }

    /// Two-armed diamond on a 128-bit `__int128` phi must NOT collapse into
    /// `Opcode::Select`, because backend `emit_select_int` only handles
    /// widths up to 64 bits.
    #[test]
    fn ifconv_refuses_int128_phi_select() {
        let types = TypeTable::new(&Target::host());
        let i128t = types.int128_id;
        let mut func = Function::new("two_arm_128", i128t);
        func.add_pseudo(Pseudo::arg(PseudoId(0), 0));
        func.add_pseudo(Pseudo::arg(PseudoId(1), 1));
        func.add_pseudo(Pseudo::arg(PseudoId(2), 2));
        for id in 3..=5 {
            func.add_pseudo(Pseudo::reg(PseudoId(id), id));
        }
        func.next_pseudo = 10;

        let mut b0 = BasicBlock::new(BasicBlockId(0));
        b0.add_insn(Instruction::new(Opcode::Entry));
        b0.add_insn(Instruction::cbr(
            PseudoId(0),
            BasicBlockId(1),
            BasicBlockId(2),
        ));

        let mut b1 = BasicBlock::new(BasicBlockId(1));
        let mut ps1 = Instruction::phi_source(PseudoId(3), PseudoId(1), i128t, Bits::new(128));
        *ps1.phi_list_mut() = vec![(BasicBlockId(3), PseudoId(5))];
        b1.add_insn(ps1);
        b1.add_insn(Instruction::br(BasicBlockId(3)));

        let mut b2 = BasicBlock::new(BasicBlockId(2));
        let mut ps2 = Instruction::phi_source(PseudoId(4), PseudoId(2), i128t, Bits::new(128));
        *ps2.phi_list_mut() = vec![(BasicBlockId(3), PseudoId(5))];
        b2.add_insn(ps2);
        b2.add_insn(Instruction::br(BasicBlockId(3)));

        let mut b3 = BasicBlock::new(BasicBlockId(3));
        let mut phi = Instruction::phi(PseudoId(5), i128t, Bits::new(128));
        *phi.phi_list_mut() = vec![
            (BasicBlockId(1), PseudoId(3)),
            (BasicBlockId(2), PseudoId(4)),
        ];
        b3.add_insn(phi);
        b3.add_insn(Instruction::ret(Some(PseudoId(5))));

        for b in [b0, b1, b2, b3] {
            func.add_block(b);
        }
        func.entry = BasicBlockId(0);
        func.add_edge(BasicBlockId(0), BasicBlockId(1));
        func.add_edge(BasicBlockId(0), BasicBlockId(2));
        func.add_edge(BasicBlockId(1), BasicBlockId(3));
        func.add_edge(BasicBlockId(2), BasicBlockId(3));

        assert!(!run(&mut func));
        assert_eq!(func.blocks.len(), 4);
    }
}
