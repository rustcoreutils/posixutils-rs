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
// Memory-ordering contract: the only instructions this moves are ones
// `is_speculatable` accepts, which excludes every memory op, call, barrier and
// anything that can trap. So no memory operation is reordered with respect to
// any other, which is what `Instruction::is_memory_barrier()` requires.
//

use super::facts::{CmpFacts, ConstMap};
use super::{BasicBlockId, Function, Instruction, NanCompare, Opcode, PseudoId};
use crate::arch::mapping::has_quiet_relational;
use crate::types::TypeTable;
use std::collections::{HashSet, VecDeque};

/// Whether `insn` may be executed on a path that would not have run it.
///
/// An allowlist, not a denylist: an opcode is speculatable when someone has
/// established that it cannot trap, cannot touch memory and cannot be
/// observed. Anything unlisted is assumed unsafe, so a new opcode is
/// conservative by default rather than silently hoisted.
///
/// Division and remainder are deliberately absent -- they trap on a zero
/// divisor -- and so are the shifts, whose behaviour past the operand width is
/// undefined. Neither is needed for the shape this pass exists for.
///
/// A float comparison is listed where it raises nothing
/// ([`Instruction::may_raise_fp_exception`], the one rule every pass that
/// speculates asks): a *quiet* one raises nothing for a quiet NaN, so
/// evaluating one on a path that would not have cannot set a flag the
/// program could observe. A signaling one -- C's `<` -- raises invalid for a
/// NaN and is not; see [`Speculation::relaxes`] for when it may go anyway.
/// Float arithmetic and conversions are not listed at all: most can raise
/// (an overflow, an inexact result, invalid), and the exact ones are not
/// needed for the shape this pass exists for.
fn is_speculatable(insn: &Instruction, types: &TypeTable) -> bool {
    matches!(
        insn.op,
        Opcode::Nop
            | Opcode::Copy
            | Opcode::SetVal
            | Opcode::Add
            | Opcode::Sub
            | Opcode::Mul
            | Opcode::And
            | Opcode::Or
            | Opcode::Xor
            | Opcode::Neg
            | Opcode::Not
            | Opcode::Trunc
            | Opcode::Zext
            | Opcode::Sext
            | Opcode::Select
    ) || insn.op.is_int_comparison()
        || (insn.op.is_float_comparison() && !insn.may_raise_fp_exception(types))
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

/// One recognized diamond.
struct Diamond {
    /// The block ending in the conditional branch.
    pred: BasicBlockId,
    /// The block evaluated only when the branch is taken that way.
    arm: BasicBlockId,
    /// Where both paths meet.
    merge: BasicBlockId,
    /// The branch condition.
    cond: PseudoId,
    /// Each phi at the merge, by position, with the values it takes when the
    /// branch goes true and when it goes false: the select it becomes.
    selects: Vec<(usize, PseudoId, PseudoId)>,
}

/// Collapse every short-circuit diamond whose arm is safe to speculate.
///
/// A worklist in block order. Collapsing the inner diamond of `a && b && c`
/// turns its predecessor into a straight-line arm, which is what makes the
/// outer diamond recognizable -- so after a collapse only the blocks that
/// branch to that predecessor are looked at again. Rescanning the whole
/// function after every collapse, and removing each arm as it went, made a
/// function of n `if` statements n^2. The dead arms are removed once, at the
/// end.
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
    while let Some(b) = queue.pop_front() {
        queued.remove(&b);
        if dead.contains(&b) {
            continue;
        }
        let Some(d) = recognize(func, b, &known) else {
            continue;
        };
        collapse(func, &d, &mut known);
        dead.insert(d.arm);
        let outer: Vec<BasicBlockId> = func
            .get_block(d.pred)
            .map(|p| p.parents.clone())
            .unwrap_or_default();
        for p in outer {
            if !dead.contains(&p) && queued.insert(p) {
                queue.push_back(p);
            }
        }
    }
    if dead.is_empty() {
        return false;
    }
    func.blocks.retain(|b| !dead.contains(&b.id));
    func.rebuild_block_idx();
    true
}

/// Speculation budget for an arm collapsed into its predecessor (OPTS-7).
/// Short-circuit diamonds (`a && b`, `(a || b) && (c || d)`) have only a few
/// cheap operations; larger or multiply-heavy arms stay behind their branch.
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

/// Whether `pred` ends a diamond this pass can collapse.
fn recognize(func: &Function, pred: BasicBlockId, known: &Speculation) -> Option<Diamond> {
    let p = func.get_block(pred)?;
    if p.has_mid_block_edge() {
        return None;
    }
    let term = p.insns.last()?;
    if term.op != Opcode::Cbr {
        return None;
    }
    let (t, f) = (term.bb_true?, term.bb_false?);
    let cond = *term.src.first()?;
    if t == f {
        return None;
    }

    // Exactly one side is the arm: reached only from here, falling straight
    // through to the other side.
    for (arm, merge, arm_on_true) in [(t, f, true), (f, t, false)] {
        let a = match func.get_block(arm) {
            Some(a) => a,
            None => continue,
        };
        if a.parents != [pred] || a.addr_taken || a.has_mid_block_edge() {
            continue;
        }
        match a.insns.last() {
            Some(last) if last.op == Opcode::Br && last.bb_true == Some(merge) => {}
            _ => continue,
        }
        // Everything but the terminator has to be safe to run unconditionally
        // and cheap enough that speculating it does not pessimize cold arms.
        let mut arm_insns = 0usize;
        let mut arm_cost = 0usize;
        let mut body_ok = true;
        for i in &a.insns[..a.insns.len() - 1] {
            if i.op == Opcode::PhiSource || i.op == Opcode::Nop {
                continue;
            }
            if !(is_speculatable(i, known.types) || known.relaxes(i, cond, arm_on_true)) {
                body_ok = false;
                break;
            }
            arm_insns += 1;
            arm_cost += spec_cost(i.op);
            if arm_insns > MAX_ARM_INSNS || arm_cost > MAX_ARM_COST {
                body_ok = false;
                break;
            }
        }
        if !body_ok {
            continue;
        }
        // The merge must be exactly this diamond's join, or removing the two
        // edges would disturb a phi that has nothing to do with it.
        let m = func.get_block(merge)?;
        if m.parents.len() != 2 || !m.parents.contains(&pred) || !m.parents.contains(&arm) {
            continue;
        }
        let Some(selects) = merge_selects(func, pred, arm, merge, arm_on_true) else {
            continue;
        };
        if selects.len() > MAX_MERGE_SELECTS {
            continue;
        }
        return Some(Diamond {
            pred,
            arm,
            merge,
            cond,
            selects,
        });
    }
    None
}

/// The value a `PhiSource` targeting `psrc` carries, if it is in `bb`.
fn phi_source_value(func: &Function, bb: BasicBlockId, psrc: PseudoId) -> Option<PseudoId> {
    func.get_block(bb)?
        .insns
        .iter()
        .find(|i| i.op == Opcode::PhiSource && i.target == Some(psrc))
        .and_then(|i| i.src.first().copied())
}

/// The select each phi at `merge` becomes, or `None` if any phi's value
/// along either edge is not where the edge says it is.
///
/// All or nothing, because collapsing removes every `PhiSource` in `pred`
/// and the arm's edge into the merge, and with them every merge phi's
/// operands: a phi left behind would read a value nothing supplies.
fn merge_selects(
    func: &Function,
    pred: BasicBlockId,
    arm: BasicBlockId,
    merge: BasicBlockId,
    arm_on_true: bool,
) -> Option<Vec<(usize, PseudoId, PseudoId)>> {
    let m = func.get_block(merge)?;
    let mut selects = Vec::new();
    for (i, insn) in m.insns.iter().enumerate() {
        if insn.op != Opcode::Phi {
            continue;
        }
        let from = |b: BasicBlockId| -> Option<PseudoId> {
            insn.phi_list
                .iter()
                .find(|(pb, _)| *pb == b)
                .and_then(|(_, ps)| phi_source_value(func, b, *ps))
        };
        let (v_pred, v_arm) = (from(pred)?, from(arm)?);
        // The arm runs on the branch's `arm_on_true` edge, so the *other*
        // value is the one reaching the merge directly from `pred`.
        selects.push(if arm_on_true {
            (i, v_arm, v_pred)
        } else {
            (i, v_pred, v_arm)
        });
    }
    Some(selects)
}

fn collapse(func: &mut Function, d: &Diamond, known: &mut Speculation) {
    let merge_idx = func.block_index(d.merge).expect("merge exists");

    // Move the arm's computation into the predecessor, ahead of its branch.
    // `PhiSource` does not come with it: the phi it fed is about to stop
    // existing.
    let arm_idx = func.block_index(d.arm).expect("arm exists");
    // A signaling comparison goes as its quiet twin: `recognize` admitted
    // it only where `Speculation::relaxes` says they are interchangeable.
    let body: Vec<Instruction> = {
        let insns = &func.blocks[arm_idx].insns;
        insns[..insns.len() - 1]
            .iter()
            .filter(|i| i.op != Opcode::PhiSource && i.op != Opcode::Nop)
            .map(|i| {
                let mut i = i.clone();
                if let Some(cmp) = i.op.float_cmp() {
                    i.op = cmp.quiet().into();
                }
                i
            })
            .collect()
    };
    let pred_idx = func.block_index(d.pred).expect("pred exists");
    let at = func.blocks[pred_idx].insns.len() - 1;
    for (n, insn) in body.into_iter().enumerate() {
        func.blocks[pred_idx].insns.insert(at + n, insn);
    }

    // The predecessor's own `PhiSource` instructions go too: every phi they
    // fed is one of `selects`.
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
        let (target, typ, size) = (insn.target, insn.typ, insn.size);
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

    // CFG: the arm is gone, and the merge is reached only from the
    // predecessor now.
    func.remove_edge(d.pred, d.arm);
    func.remove_edge(d.arm, d.merge);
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
        ps0.phi_list = vec![(merge, PseudoId(5))];
        b0.add_insn(ps0);
        b0.add_insn(Instruction::cbr(PseudoId(0), arm, merge));
        b0.children = vec![arm, merge];

        let mut b1 = BasicBlock::new(arm);
        b1.add_insn(arm_body);
        let mut ps1 = Instruction::phi_source(PseudoId(4), PseudoId(2), int, Bits::new(32));
        ps1.phi_list = vec![(merge, PseudoId(5))];
        b1.add_insn(ps1);
        b1.add_insn(Instruction::br(merge));
        b1.parents = vec![pred];
        b1.children = vec![merge];

        let mut b2 = BasicBlock::new(merge);
        let mut phi = Instruction::phi(PseudoId(5), int, Bits::new(32));
        phi.phi_list = vec![(pred, PseudoId(3)), (arm, PseudoId(4))];
        b2.add_insn(phi);
        b2.add_insn(Instruction::ret(Some(PseudoId(5))));
        b2.parents = vec![pred, arm];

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
        assert_eq!(merge.parents, vec![BasicBlockId(0)]);
        let pred = func.get_block(BasicBlockId(0)).expect("pred survives");
        assert_eq!(pred.children, vec![BasicBlockId(2)]);
        assert_eq!(pred.insns.last().unwrap().op, Opcode::Br);
        assert_eq!(
            pred.insns.last().unwrap().bb_false,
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
            arm.src_typ = Some(types.double_id);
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
            arm.src_typ = Some(from);
            arm.src_size = Bits::new(64);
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
        bb.children = vec![BasicBlockId(2)];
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
        ps.phi_list = vec![(merge, PseudoId(6))];
        func.get_block_mut(arm)
            .unwrap()
            .insert_before_terminator(ps);
        let mut phi = Instruction::phi(PseudoId(6), int, Bits::new(32));
        phi.phi_list = vec![(pred, PseudoId(7)), (arm, PseudoId(8))];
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
        ps_pred.phi_list = vec![(merge, PseudoId(6))];
        func.get_block_mut(pred)
            .unwrap()
            .insert_before_terminator(ps_pred);
        let mut ps_arm = Instruction::phi_source(PseudoId(8), PseudoId(1), int, Bits::new(32));
        ps_arm.phi_list = vec![(merge, PseudoId(6))];
        func.get_block_mut(arm)
            .unwrap()
            .insert_before_terminator(ps_arm);
        let mut phi = Instruction::phi(PseudoId(6), int, Bits::new(32));
        phi.phi_list = vec![(pred, PseudoId(7)), (arm, PseudoId(8))];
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
    /// stays behind its branch instead of running unconditionally (OPTS-7).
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

    /// A predecessor with a mid-block edge (`asm goto`) must never be collapsed
    /// (OPTS-12).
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
}
