//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// IR-to-IR passes that lower high-level constructs to a form the code
// generator accepts: `__builtin_constant_p` placeholders resolved to 0,
// critical edges split, and SSA phi nodes converted to copy instructions.
//

use super::{BasicBlockId, Function, Instruction, Module, Opcode, PseudoKind};
use crate::types::TypeId;
use crate::units::Bits;
use std::collections::HashMap;

const DEFAULT_COPY_CAPACITY: usize = 8;

// Phi Elimination

/// Eliminate phi nodes by converting PhiSource instructions to Copy.
///
/// With PhiSource, every phi operand has an explicit PhiSource instruction
/// in its predecessor block. This pass:
/// 1. Scans PhiSource instructions and groups copies by block
/// 2. Sequentializes parallel copies (handles the "lost copy" problem)
/// 3. Replaces PhiSource instructions with Nop
/// 4. Inserts sequentialized Copy instructions before block terminators
/// 5. Converts Phi instructions to Nop
pub fn eliminate_phi_nodes(func: &mut Function) {
    let mut copies_to_insert: HashMap<BasicBlockId, Vec<CopyInfo>> =
        HashMap::with_capacity(DEFAULT_COPY_CAPACITY);
    let mut phisource_positions: Vec<(BasicBlockId, usize)> =
        Vec::with_capacity(DEFAULT_COPY_CAPACITY);
    let mut phi_positions: Vec<(BasicBlockId, usize)> = Vec::with_capacity(DEFAULT_COPY_CAPACITY);

    // A phi reached along an edge `split_critical_edges` could not split --
    // out of a computed `goto`, whose source jumps to an address rather
    // than to a block it names -- cannot have its copy placed on that edge
    // alone: the copy at the end of the dispatch block runs whichever label
    // is taken. So that phi takes its operands in a temporary of its own,
    // and the phi itself becomes the one copy out of it at the head of its
    // block (Sreedhar's method I). A temporary written on a path that does
    // not reach the phi is harmless, because every path that does reach it
    // writes it first.
    let routed = route_unsplit_phis(func);

    // Scan all blocks for PhiSource and Phi instructions
    for bb in &func.blocks {
        for (insn_idx, insn) in bb.insns.iter().enumerate() {
            match insn.op {
                Opcode::PhiSource => {
                    // PhiSource: target=phisrc_pseudo, src[0]=value,
                    //            phi_list[0]=(phi_bb, phi_target)
                    if let (Some((_phi_bb, phi_target)), Some(&source)) =
                        (insn.phi_source_dest(), insn.src.first())
                    {
                        debug_assert_eq!(
                            insn.phi_list().len(),
                            1,
                            "PhiSource must have exactly one back-pointer"
                        );
                        let phi_target = routed.get(&phi_target).copied().unwrap_or(phi_target);

                        // Skip copies from undef sources
                        let is_undef = func
                            .get_pseudo(source)
                            .is_some_and(|p| matches!(p.kind, PseudoKind::Undef));

                        if !is_undef {
                            copies_to_insert.entry(bb.id).or_default().push(CopyInfo {
                                target: phi_target,
                                source,
                                size: insn.size,
                                typ: insn.typ(),
                            });
                        }
                    }
                    phisource_positions.push((bb.id, insn_idx));
                }
                Opcode::Phi => {
                    phi_positions.push((bb.id, insn_idx));
                }
                _ => {}
            }
        }
    }

    // Sequentialize parallel copies per block. Process blocks in id
    // order — sequentialize_copies allocates temp pseudos via
    // `func.create_reg_pseudo()` when it encounters a copy cycle, and
    // iterating the HashMap in random order would assign different
    // temp pseudo IDs across runs, producing non-deterministic IR
    // (and downstream non-deterministic register allocation).
    let mut sequenced_copies: HashMap<BasicBlockId, Vec<CopyInfo>> =
        HashMap::with_capacity(DEFAULT_COPY_CAPACITY);
    let mut sorted_bb_ids: Vec<BasicBlockId> = copies_to_insert.keys().copied().collect();
    sorted_bb_ids.sort();
    for bb_id in sorted_bb_ids {
        let copies = copies_to_insert.remove(&bb_id).unwrap();
        let sequenced = sequentialize_copies(&copies, func);
        sequenced_copies.insert(bb_id, sequenced);
    }

    // Nop all PhiSource instructions
    for (bb_id, insn_idx) in &phisource_positions {
        if let Some(bb) = func.get_block_mut(*bb_id) {
            if *insn_idx < bb.insns.len() {
                bb.insns[*insn_idx].kill();
            }
        }
    }

    // Insert sequentialized Copy instructions before terminator. Sort
    // by bb_id for determinism (within a block, copies are inserted in
    // their original sequenced order).
    let mut sorted_bb_ids: Vec<BasicBlockId> = sequenced_copies.keys().copied().collect();
    sorted_bb_ids.sort();
    for bb_id in sorted_bb_ids {
        let copies = sequenced_copies.remove(&bb_id).unwrap();
        if let Some(bb) = func.get_block_mut(bb_id) {
            for copy_info in copies {
                let mut copy_insn = Instruction::new(Opcode::Copy)
                    .with_target(copy_info.target)
                    .with_src(copy_info.source)
                    .with_size(copy_info.size);
                copy_insn.set_typ(copy_info.typ);

                bb.insert_before_terminator(copy_insn);
            }
        }
    }

    // Convert Phi instructions to Nop (PhiSource is the source of truth now),
    // or, for a routed one, to the copy out of its temporary.
    for (bb_id, insn_idx) in phi_positions {
        if let Some(bb) = func.get_block_mut(bb_id) {
            if insn_idx < bb.insns.len() {
                let phi = &mut bb.insns[insn_idx];
                match phi
                    .target()
                    .and_then(|t| routed.get(&t).map(|tmp| (t, *tmp)))
                {
                    Some((target, tmp)) => {
                        let mut copy = Instruction::new(Opcode::Copy)
                            .with_target(target)
                            .with_src(tmp)
                            .with_size(phi.size);
                        copy.set_typ(phi.typ());
                        copy.pos = phi.pos;
                        *phi = copy;
                    }
                    None => phi.kill(),
                }
            }
        }
    }
}

/// The phis that must take their operands through a temporary, each mapped
/// to its temporary: every phi in a block reached along an edge out of a
/// computed `goto` that has other edges too. See `eliminate_phi_nodes`.
fn route_unsplit_phis(func: &mut Function) -> HashMap<crate::ir::PseudoId, crate::ir::PseudoId> {
    let mut targets = Vec::new();
    for bb in &func.blocks {
        let unsplit = bb.parents.iter().any(|p| {
            func.get_block(*p)
                .is_some_and(|pb| pb.ends_in_computed_goto() && pb.children.len() > 1)
        });
        if !unsplit {
            continue;
        }
        for insn in &bb.insns {
            if insn.op == Opcode::Phi {
                targets.extend(insn.target());
            }
        }
    }
    targets
        .into_iter()
        .map(|t| (t, func.create_reg_pseudo()))
        .collect()
}

/// Information needed to insert a copy instruction
#[derive(Debug, Clone)]
struct CopyInfo {
    target: crate::ir::PseudoId,
    source: crate::ir::PseudoId,
    size: Bits,
    typ: Option<TypeId>,
}

/// Sequentialize parallel copies to handle the "lost copy" problem.
///
/// A block's phi copies are parallel: overwriting a target that another
/// pending copy still reads as a source destroys that value. A copy whose
/// target no other pending copy currently reads is ready to emit; emitting it
/// decrements the use-count of its source and may unblock the copy writing
/// that source. When the ready queue empties while unemitted copies remain,
/// every remaining copy's target is still read by some other unemitted copy
/// (a cycle); saving that target into a fresh temporary and redirecting all
/// unemitted readers to the temporary immediately unblocks its writer.
///
/// Runs in O(N) time and space (Boissinot et al. / Sreedhar et al.).
fn sequentialize_copies(copies: &[CopyInfo], func: &mut Function) -> Vec<CopyInfo> {
    use std::collections::{HashMap, VecDeque};

    // Self-copies (`x <- x`) are no-ops in a parallel copy set.
    let mut pending: Vec<CopyInfo> = copies
        .iter()
        .filter(|c| c.target != c.source)
        .cloned()
        .collect();
    if pending.is_empty() {
        return Vec::new();
    }

    let n = pending.len();
    let mut use_count: HashMap<crate::ir::PseudoId, usize> = HashMap::with_capacity(n);
    let mut readers: HashMap<crate::ir::PseudoId, Vec<usize>> = HashMap::with_capacity(n);
    let mut writers: HashMap<crate::ir::PseudoId, Vec<usize>> = HashMap::with_capacity(n);

    for (idx, copy) in pending.iter().enumerate() {
        *use_count.entry(copy.source).or_insert(0) += 1;
        readers.entry(copy.source).or_default().push(idx);
        writers.entry(copy.target).or_default().push(idx);
    }

    let mut ready: VecDeque<usize> = VecDeque::with_capacity(n);
    for (idx, copy) in pending.iter().enumerate() {
        if use_count.get(&copy.target).copied().unwrap_or(0) == 0 {
            ready.push_back(idx);
        }
    }

    let mut emitted = vec![false; n];
    let mut remaining = n;
    let mut scan = 0usize;
    let mut result = Vec::with_capacity(n + 1);

    while remaining > 0 {
        if let Some(idx) = ready.pop_front() {
            if emitted[idx] {
                continue;
            }
            emitted[idx] = true;
            remaining -= 1;

            let copy = pending[idx].clone();
            let src = copy.source;
            result.push(copy);

            if let Some(count) = use_count.get_mut(&src) {
                *count -= 1;
                if *count == 0 {
                    if let Some(ws) = writers.get(&src) {
                        for &w in ws {
                            if !emitted[w] {
                                ready.push_back(w);
                            }
                        }
                    }
                }
            }
        } else {
            // Every remaining copy's target is still read by some other
            // unemitted copy. Advance the cursor to the next unemitted copy
            // and save its target into a fresh temporary so it can be
            // overwritten safely.
            while emitted[scan] {
                scan += 1;
            }
            let saved = pending[scan].target;
            let temp_id = func.create_reg_pseudo();

            // Prefer the size/type of an active reader of `saved` (which in
            // valid SSA matches `pending[scan]`).
            let active_readers = readers.remove(&saved).unwrap_or_default();
            let (temp_size, temp_typ) = active_readers
                .iter()
                .find(|&&r| !emitted[r] && pending[r].source == saved)
                .map(|&r| (pending[r].size, pending[r].typ))
                .unwrap_or((pending[scan].size, pending[scan].typ));

            result.push(CopyInfo {
                target: temp_id,
                source: saved,
                size: temp_size,
                typ: temp_typ,
            });

            let mut moved = 0usize;
            for r in active_readers {
                if !emitted[r] && pending[r].source == saved {
                    pending[r].source = temp_id;
                    readers.entry(temp_id).or_default().push(r);
                    moved += 1;
                }
            }
            if moved > 0 {
                *use_count.entry(temp_id).or_insert(0) += moved;
            }
            use_count.insert(saved, 0);

            if let Some(ws) = writers.get(&saved) {
                for &w in ws {
                    if !emitted[w] {
                        ready.push_back(w);
                    }
                }
            }
        }
    }

    result
}

// Module-level lowering

/// Lower all functions in a module.
///
/// This runs all lowering passes to prepare the IR for code generation.
pub fn lower_module(module: &mut Module) {
    for func in &mut module.functions {
        lower_function(func);
    }
    super::validate::verify(module, super::validate::Stage::Lowered, "lowering");
}

/// Lower a single function.
///
/// Runs:
/// 1. `__builtin_constant_p` and `__builtin_object_size` placeholders
///    answered as nothing more is known
/// 2. Critical-edge splitting, which phi elimination depends on -- see
///    `ir::cfg` for why, and for why nothing may merge blocks after it
/// 3. Phi elimination
pub fn lower_function(func: &mut Function) {
    resolve_placeholders(func);
    func.split_critical_edges();
    eliminate_phi_nodes(func);
    func.form = super::IrForm::Lowered;
}

/// Answer every `ConstantP` and `ObjectSize` this far down the pipeline as
/// nothing more is known: 0, and the unknown object's size.
///
/// `sccp` and `objsize` resolve the ones they can prove, and `objsize`
/// answers the rest itself once the optimizer has converged. What reaches
/// here is everything they never looked at -- which is every `ConstantP`
/// at `-O0`, where `opt::optimize_module` returns before the per-function
/// passes run.
///
/// This runs unconditionally, and it has to: both backends end their opcode
/// match in a catch-all that emits nothing, so a survivor would leave its
/// target undefined rather than fail.
fn resolve_placeholders(func: &mut Function) {
    let sites: Vec<(usize, usize, i128)> = func
        .blocks
        .iter()
        .enumerate()
        .flat_map(|(b, bb)| {
            bb.insns
                .iter()
                .enumerate()
                .filter_map(move |(i, insn)| settled_answer(insn.op).map(|v| (b, i, v)))
        })
        .collect();
    for (b, i, v) in sites {
        let c = func.create_const_pseudo(v);
        let insn = &mut func.blocks[b].insns[i];
        insn.op = Opcode::Copy;
        insn.src = super::SmallOps::from([c]);
        insn.clear_payload();
    }
}

/// What a placeholder `op` answers when nothing more is known about its
/// operand; `None` for any other opcode.
fn settled_answer(op: Opcode) -> Option<i128> {
    match op {
        Opcode::ConstantP => Some(0),
        Opcode::ObjectSize(query) => Some(super::objsize::size_constant(query.otype().unknown())),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::validate::{validate_function_at, Invariant, Stage};
    use crate::ir::{BasicBlock, Instruction, Opcode, Pseudo, PseudoId};
    use crate::target::Target;
    use crate::types::TypeTable;

    fn make_loop_cfg() -> Function {
        // Create a simple loop CFG with PhiSource instructions:

        let types = TypeTable::new(&Target::host());
        let int_type = types.int_id;
        let mut func = Function::new("test", int_type);

        // PhiSource pseudos
        let phisrc1_id = PseudoId(5);
        let phisrc2_id = PseudoId(6);

        // Entry block
        let mut entry = BasicBlock::new(BasicBlockId(0));
        entry.children = (vec![BasicBlockId(1)]).into();
        entry.add_insn(Instruction::new(Opcode::Entry));
        // %1 = setval 0 (initial value)
        entry.add_insn(Instruction::set_val(PseudoId(1), int_type, Bits::new(32)));
        // PhiSource: %5 = phisrc %1 (-> .L1:%3)
        let mut phisrc1 = Instruction::phi_source(phisrc1_id, PseudoId(1), int_type, Bits::new(32));
        *phisrc1.phi_list_mut() = vec![(BasicBlockId(1), PseudoId(3))];
        entry.add_insn(phisrc1);
        entry.add_insn(Instruction::br(BasicBlockId(1)));

        // Condition block with phi (references PhiSource targets)
        let mut cond = BasicBlock::new(BasicBlockId(1));
        cond.parents = (vec![BasicBlockId(0), BasicBlockId(2)]).into();
        cond.children = (vec![BasicBlockId(2), BasicBlockId(3)]).into();

        // Phi node: %3 = phi [.L0: %5], [.L2: %6]
        let mut phi = Instruction::phi(PseudoId(3), int_type, Bits::new(32));
        *phi.phi_list_mut() = vec![(BasicBlockId(0), phisrc1_id), (BasicBlockId(2), phisrc2_id)];
        cond.add_insn(phi);
        cond.add_insn(Instruction::cbr(
            PseudoId(3),
            BasicBlockId(2),
            BasicBlockId(3),
        ));

        // Body block
        let mut body = BasicBlock::new(BasicBlockId(2));
        body.parents = (vec![BasicBlockId(1)]).into();
        body.children = (vec![BasicBlockId(1)]).into();
        // %2 = add %3, 1
        let add = Instruction::binop(
            Opcode::Add,
            PseudoId(2),
            PseudoId(3),
            PseudoId(4), // constant 1
            int_type,
            Bits::new(32),
        );
        body.add_insn(add);
        // PhiSource: %6 = phisrc %2 (-> .L1:%3)
        let mut phisrc2 = Instruction::phi_source(phisrc2_id, PseudoId(2), int_type, Bits::new(32));
        *phisrc2.phi_list_mut() = vec![(BasicBlockId(1), PseudoId(3))];
        body.add_insn(phisrc2);
        body.add_insn(Instruction::br(BasicBlockId(1)));

        // Exit block
        let mut exit = BasicBlock::new(BasicBlockId(3));
        exit.parents = (vec![BasicBlockId(1)]).into();
        exit.add_insn(Instruction::ret(Some(PseudoId(3))));

        func.entry = BasicBlockId(0);
        func.blocks = vec![entry, cond, body, exit];
        func.rebuild_block_idx();

        // Add pseudos
        func.add_pseudo(Pseudo::reg(PseudoId(1), 1));
        func.add_pseudo(Pseudo::reg(PseudoId(2), 2));
        func.add_pseudo(Pseudo::phi(PseudoId(3), 3));
        func.add_pseudo(Pseudo::val(PseudoId(4), 1)); // constant 1
        func.add_pseudo(Pseudo::phi(phisrc1_id, 5));
        func.add_pseudo(Pseudo::phi(phisrc2_id, 6));

        func
    }

    #[test]
    fn test_phi_elimination() {
        let mut func = make_loop_cfg();

        // Verify phi and phisource exist before elimination
        let cond_before = func.get_block(BasicBlockId(1)).unwrap();
        assert!(
            cond_before.insns.iter().any(|i| i.op == Opcode::Phi),
            "Should have phi before elimination"
        );
        let entry_before = func.get_block(BasicBlockId(0)).unwrap();
        assert!(
            entry_before.insns.iter().any(|i| i.op == Opcode::PhiSource),
            "Entry should have PhiSource before elimination"
        );

        // Run phi elimination
        eliminate_phi_nodes(&mut func);

        // Verify phi is now Nop
        let cond_after = func.get_block(BasicBlockId(1)).unwrap();
        assert!(
            !cond_after.insns.iter().any(|i| i.op == Opcode::Phi),
            "Should not have phi after elimination"
        );
        assert!(
            cond_after.insns.iter().any(|i| i.op == Opcode::Nop),
            "Should have Nop where phi was"
        );

        // Verify PhiSource instructions are now Nop
        let entry_after = func.get_block(BasicBlockId(0)).unwrap();
        assert!(
            !entry_after.insns.iter().any(|i| i.op == Opcode::PhiSource),
            "PhiSource should be Nop after elimination"
        );

        // Verify copies were inserted in predecessor blocks
        let entry = func.get_block(BasicBlockId(0)).unwrap();
        let entry_copies: Vec<_> = entry
            .insns
            .iter()
            .filter(|i| i.op == Opcode::Copy)
            .collect();
        assert_eq!(entry_copies.len(), 1, "Entry should have 1 copy");
        assert_eq!(entry_copies[0].target(), Some(PseudoId(3)));
        assert_eq!(entry_copies[0].src, vec![PseudoId(1)]);

        let body = func.get_block(BasicBlockId(2)).unwrap();
        let body_copies: Vec<_> = body.insns.iter().filter(|i| i.op == Opcode::Copy).collect();
        assert_eq!(body_copies.len(), 1, "Body should have 1 copy");
        assert_eq!(body_copies[0].target(), Some(PseudoId(3)));
        assert_eq!(body_copies[0].src, vec![PseudoId(2)]);
    }

    #[test]
    fn test_copy_before_terminator() {
        let mut func = make_loop_cfg();
        eliminate_phi_nodes(&mut func);

        // In entry block, copy should be before the branch
        let entry = func.get_block(BasicBlockId(0)).unwrap();
        let last_idx = entry.insns.len() - 1;
        assert_eq!(
            entry.insns[last_idx].op,
            Opcode::Br,
            "Last instruction should be branch"
        );
        assert_eq!(
            entry.insns[last_idx - 1].op,
            Opcode::Copy,
            "Copy should be before branch"
        );

        // In body block, copy should be before the branch
        let body = func.get_block(BasicBlockId(2)).unwrap();
        let last_idx = body.insns.len() - 1;
        assert_eq!(
            body.insns[last_idx].op,
            Opcode::Br,
            "Last instruction should be branch"
        );
        assert_eq!(
            body.insns[last_idx - 1].op,
            Opcode::Copy,
            "Copy should be before branch"
        );
    }

    // Tests for sequentialize_copies (parallel copy sequentialization)

    fn make_minimal_func() -> Function {
        let types = TypeTable::new(&Target::host());
        let int_type = types.int_id;
        let mut func = Function::new("test", int_type);
        func.next_pseudo = 100; // Start high to avoid conflicts
        func
    }

    #[test]
    fn test_sequentialize_no_overlap() {
        // No overlapping targets/sources - should return copies unchanged
        // a = x, b = y (completely independent)
        let mut func = make_minimal_func();
        let copies = vec![
            CopyInfo {
                target: PseudoId(1),
                source: PseudoId(10),
                size: Bits::new(32),
                typ: None,
            },
            CopyInfo {
                target: PseudoId(2),
                source: PseudoId(20),
                size: Bits::new(32),
                typ: None,
            },
        ];

        let result = sequentialize_copies(&copies, &mut func);

        assert_eq!(result.len(), 2);
        // Order preserved, no temporaries created
        assert_eq!(result[0].target, PseudoId(1));
        assert_eq!(result[0].source, PseudoId(10));
        assert_eq!(result[1].target, PseudoId(2));
        assert_eq!(result[1].source, PseudoId(20));
    }

    #[test]
    fn test_sequentialize_simple_reorder() {
        // Needs reordering but no cycle: a = b, c = d, b = x
        // b is a target and a source, but there's no cycle
        // Safe order: a = b first (reads b), then b = x (writes b)
        let mut func = make_minimal_func();
        let copies = vec![
            CopyInfo {
                target: PseudoId(1), // a
                source: PseudoId(2), // b
                size: Bits::new(32),
                typ: None,
            },
            CopyInfo {
                target: PseudoId(2),  // b
                source: PseudoId(10), // x
                size: Bits::new(32),
                typ: None,
            },
        ];

        let result = sequentialize_copies(&copies, &mut func);

        assert_eq!(result.len(), 2);
        // a = b must come before b = x
        assert_eq!(result[0].target, PseudoId(1)); // a = b
        assert_eq!(result[0].source, PseudoId(2));
        assert_eq!(result[1].target, PseudoId(2)); // b = x
        assert_eq!(result[1].source, PseudoId(10));
    }

    #[test]
    fn test_sequentialize_simple_cycle() {
        // Simple 2-node cycle: a = b, b = a
        // Requires temporary: temp = a, a = b, b = temp
        let mut func = make_minimal_func();
        let copies = vec![
            CopyInfo {
                target: PseudoId(1), // a
                source: PseudoId(2), // b
                size: Bits::new(32),
                typ: None,
            },
            CopyInfo {
                target: PseudoId(2), // b
                source: PseudoId(1), // a
                size: Bits::new(32),
                typ: None,
            },
        ];

        let result = sequentialize_copies(&copies, &mut func);

        // Should have 3 copies: temp = source, then the two original copies
        assert_eq!(result.len(), 3, "Cycle requires temporary variable");

        // First copy should save one of the sources to a temp
        let temp_id = result[0].target;
        assert!(temp_id.0 >= 100, "Temp should be a new pseudo (id >= 100)");

        // Verify the cycle is broken: we can now execute sequentially
        // The exact order depends on which source was saved first
        let targets: Vec<_> = result.iter().map(|c| c.target).collect();
        assert!(targets.contains(&PseudoId(1)), "Must write to a");
        assert!(targets.contains(&PseudoId(2)), "Must write to b");
    }

    #[test]
    fn test_sequentialize_three_node_cycle() {
        // 3-node cycle: a = b, b = c, c = a
        let mut func = make_minimal_func();
        let copies = vec![
            CopyInfo {
                target: PseudoId(1), // a
                source: PseudoId(2), // b
                size: Bits::new(32),
                typ: None,
            },
            CopyInfo {
                target: PseudoId(2), // b
                source: PseudoId(3), // c
                size: Bits::new(32),
                typ: None,
            },
            CopyInfo {
                target: PseudoId(3), // c
                source: PseudoId(1), // a
                size: Bits::new(32),
                typ: None,
            },
        ];

        let result = sequentialize_copies(&copies, &mut func);

        // Should have 4 copies: one temp save + 3 original
        assert_eq!(result.len(), 4, "3-node cycle requires one temporary");

        // Verify all original targets are written
        let targets: Vec<_> = result.iter().map(|c| c.target).collect();
        assert!(targets.contains(&PseudoId(1)));
        assert!(targets.contains(&PseudoId(2)));
        assert!(targets.contains(&PseudoId(3)));
    }

    #[test]
    fn test_sequentialize_empty() {
        let mut func = make_minimal_func();
        let copies: Vec<CopyInfo> = vec![];

        let result = sequentialize_copies(&copies, &mut func);

        assert!(result.is_empty());
    }

    #[test]
    fn test_sequentialize_two_disjoint_cycles() {
        // Two independent 2-node cycles in one parallel-copy block:
        //   a = b, b = a    (cycle 1)
        //   c = d, d = c    (cycle 2)
        // Each cycle requires its own temporary; the algorithm must
        // break them independently and emit all four destination
        // writes. Validates that the cycle-break loop terminates and
        // produces a correct sequenced result when the parallel-copy
        // graph has multiple disjoint strongly-connected components.
        let mut func = make_minimal_func();
        let copies = vec![
            CopyInfo {
                target: PseudoId(1), // a
                source: PseudoId(2), // b
                size: Bits::new(32),
                typ: None,
            },
            CopyInfo {
                target: PseudoId(2), // b
                source: PseudoId(1), // a
                size: Bits::new(32),
                typ: None,
            },
            CopyInfo {
                target: PseudoId(3), // c
                source: PseudoId(4), // d
                size: Bits::new(32),
                typ: None,
            },
            CopyInfo {
                target: PseudoId(4), // d
                source: PseudoId(3), // c
                size: Bits::new(32),
                typ: None,
            },
        ];

        let result = sequentialize_copies(&copies, &mut func);

        // 4 originals + 1 temp per cycle = 6 copies total.
        assert_eq!(result.len(), 6, "two disjoint 2-cycles need two temps");

        // All four original destinations must be written.
        let targets: Vec<_> = result.iter().map(|c| c.target).collect();
        assert!(targets.contains(&PseudoId(1)));
        assert!(targets.contains(&PseudoId(2)));
        assert!(targets.contains(&PseudoId(3)));
        assert!(targets.contains(&PseudoId(4)));

        // Both temps are fresh pseudos.
        let temps: Vec<_> = targets.iter().filter(|t| t.0 >= 100).collect();
        assert_eq!(temps.len(), 2, "exactly one temp per cycle");
    }

    #[test]
    fn test_sequentialize_fp_cycle_propagates_type() {
        // A 2-cycle on float-typed copies. The sequentializer creates
        // a temp pseudo that carries the source's type through the
        // emitted Copy instruction. Downstream `identify_fp_pseudos`
        // walks instruction types to mark FP pseudos for the FP
        // allocator bank — so the temp's Copy MUST carry the float
        // type forward, otherwise the temp would be misallocated as
        // a GP register and corrupt the FP cycle's values.
        let types = TypeTable::new(&Target::host());
        let float_type = types.float_id;
        let mut func = Function::new("test", float_type);
        func.next_pseudo = 100;

        let copies = vec![
            CopyInfo {
                target: PseudoId(1),
                source: PseudoId(2),
                size: Bits::new(32),
                typ: Some(float_type),
            },
            CopyInfo {
                target: PseudoId(2),
                source: PseudoId(1),
                size: Bits::new(32),
                typ: Some(float_type),
            },
        ];

        let result = sequentialize_copies(&copies, &mut func);

        assert_eq!(result.len(), 3, "FP 2-cycle needs one temp");
        // Every emitted Copy must carry the float type so the
        // identify_fp_pseudos scan picks up the temp.
        for c in &result {
            assert_eq!(
                c.typ,
                Some(float_type),
                "FP cycle copy must propagate float type to temp"
            );
        }
    }

    #[test]
    fn test_phisource_swap_problem() {
        // Two phis that swap values: %a = phi %b, %b = phi %a
        // PhiSource instructions in predecessor should produce correct copies
        // after sequentialization (requires a temporary).
        let types = TypeTable::new(&Target::host());
        let int_type = types.int_id;
        let mut func = Function::new("test", int_type);

        // PhiSource pseudos
        let phisrc1_id = PseudoId(10);
        let phisrc2_id = PseudoId(11);
        let phisrc3_id = PseudoId(12);
        let phisrc4_id = PseudoId(13);

        // entry(0): set %1, %2; phisrc for both phis; br cond(1)
        let mut entry = BasicBlock::new(BasicBlockId(0));
        entry.children = (vec![BasicBlockId(1)]).into();
        entry.add_insn(Instruction::new(Opcode::Entry));
        entry.add_insn(Instruction::set_val(PseudoId(1), int_type, Bits::new(32)));
        entry.add_insn(Instruction::set_val(PseudoId(2), int_type, Bits::new(32)));
        // PhiSource for phi_a (%3): src=%1
        let mut ps1 = Instruction::phi_source(phisrc1_id, PseudoId(1), int_type, Bits::new(32));
        *ps1.phi_list_mut() = vec![(BasicBlockId(1), PseudoId(3))];
        entry.add_insn(ps1);
        // PhiSource for phi_b (%4): src=%2
        let mut ps2 = Instruction::phi_source(phisrc2_id, PseudoId(2), int_type, Bits::new(32));
        *ps2.phi_list_mut() = vec![(BasicBlockId(1), PseudoId(4))];
        entry.add_insn(ps2);
        entry.add_insn(Instruction::br(BasicBlockId(1)));

        // cond(1): %3=phi(swap a), %4=phi(swap b), cbr
        let mut cond = BasicBlock::new(BasicBlockId(1));
        cond.parents = (vec![BasicBlockId(0), BasicBlockId(2)]).into();
        cond.children = (vec![BasicBlockId(2), BasicBlockId(3)]).into();
        let mut phi_a = Instruction::phi(PseudoId(3), int_type, Bits::new(32));
        *phi_a.phi_list_mut() = vec![
            (BasicBlockId(0), phisrc1_id),
            (BasicBlockId(2), phisrc3_id), // from body: was %4
        ];
        cond.add_insn(phi_a);
        let mut phi_b = Instruction::phi(PseudoId(4), int_type, Bits::new(32));
        *phi_b.phi_list_mut() = vec![
            (BasicBlockId(0), phisrc2_id),
            (BasicBlockId(2), phisrc4_id), // from body: was %3
        ];
        cond.add_insn(phi_b);
        cond.add_insn(Instruction::cbr(
            PseudoId(3),
            BasicBlockId(2),
            BasicBlockId(3),
        ));

        // body(2): swap - phisrc for %3 from %4, phisrc for %4 from %3
        let mut body = BasicBlock::new(BasicBlockId(2));
        body.parents = (vec![BasicBlockId(1)]).into();
        body.children = (vec![BasicBlockId(1)]).into();
        // PhiSource for phi_a (%3): src=%4 (the swap!)
        let mut ps3 = Instruction::phi_source(phisrc3_id, PseudoId(4), int_type, Bits::new(32));
        *ps3.phi_list_mut() = vec![(BasicBlockId(1), PseudoId(3))];
        body.add_insn(ps3);
        // PhiSource for phi_b (%4): src=%3 (the swap!)
        let mut ps4 = Instruction::phi_source(phisrc4_id, PseudoId(3), int_type, Bits::new(32));
        *ps4.phi_list_mut() = vec![(BasicBlockId(1), PseudoId(4))];
        body.add_insn(ps4);
        body.add_insn(Instruction::br(BasicBlockId(1)));

        // exit(3)
        let mut exit = BasicBlock::new(BasicBlockId(3));
        exit.parents = (vec![BasicBlockId(1)]).into();
        exit.add_insn(Instruction::ret(Some(PseudoId(3))));

        func.entry = BasicBlockId(0);
        func.blocks = vec![entry, cond, body, exit];
        func.rebuild_block_idx();

        // Add pseudos
        func.add_pseudo(Pseudo::reg(PseudoId(1), 1));
        func.add_pseudo(Pseudo::reg(PseudoId(2), 2));
        func.add_pseudo(Pseudo::phi(PseudoId(3), 3));
        func.add_pseudo(Pseudo::phi(PseudoId(4), 4));
        func.add_pseudo(Pseudo::phi(phisrc1_id, 10));
        func.add_pseudo(Pseudo::phi(phisrc2_id, 11));
        func.add_pseudo(Pseudo::phi(phisrc3_id, 12));
        func.add_pseudo(Pseudo::phi(phisrc4_id, 13));

        eliminate_phi_nodes(&mut func);

        // In body(2), the swap requires a temporary:
        // The body block should have 3 copies (temp save + 2 actual copies)
        let body_after = func.get_block(BasicBlockId(2)).unwrap();
        let body_copies: Vec<_> = body_after
            .insns
            .iter()
            .filter(|i| i.op == Opcode::Copy)
            .collect();
        assert_eq!(
            body_copies.len(),
            3,
            "Swap requires 3 copies (temp + 2 actual)"
        );

        // Verify both phi targets are written to
        let copy_targets: Vec<_> = body_copies.iter().filter_map(|c| c.target()).collect();
        assert!(copy_targets.contains(&PseudoId(3)), "Must write to %3");
        assert!(copy_targets.contains(&PseudoId(4)), "Must write to %4");
    }

    /// Whatever `sccp` never looked at has to be answered here -- which is
    /// every placeholder at `-O0`, where the optimizer does not run. Both
    /// backends end their opcode match in a catch-all that emits nothing,
    /// so a survivor would leave its target undefined rather than fail.
    #[test]
    fn lowering_answers_a_leftover_constant_p_with_zero() {
        let types = TypeTable::new(&Target::host());
        let mut func = Function::new("t", types.int_id);
        func.add_pseudo(Pseudo::arg(PseudoId(0), 0));
        func.add_pseudo(Pseudo::reg(PseudoId(1), 1));
        func.next_pseudo = 8;

        let mut b0 = BasicBlock::new(BasicBlockId(0));
        b0.add_insn(Instruction::new(Opcode::Entry));
        b0.add_insn(
            Instruction::new(Opcode::ConstantP)
                .with_target(PseudoId(1))
                .with_src(PseudoId(0))
                .with_type_and_size(types.int_id, Bits::new(32)),
        );
        b0.add_insn(Instruction::ret(Some(PseudoId(1))));
        func.add_block(b0);
        func.entry = BasicBlockId(0);

        let errors = validate_function_at(&func, Stage::Lowered).unwrap_err();
        assert!(errors
            .iter()
            .all(|e| e.kind == Invariant::UnresolvedPlaceholder));
        lower_function(&mut func);

        let insn = &func.blocks[0].insns[1];
        assert_eq!(insn.op, Opcode::Copy);
        assert_eq!(func.const_val(insn.src[0]), Some(0));
        assert!(validate_function_at(&func, Stage::Lowered).is_ok());
    }

    /// A leftover `__builtin_object_size` is answered as an unknown object
    /// is: `(size_t)-1` for a maximum, 0 for a minimum.
    #[test]
    fn lowering_answers_a_leftover_object_size_as_unknown() {
        use crate::parse::ast::ObjectSizeType;
        let types = TypeTable::new(&Target::host());
        let ulong = types.ulong_id;
        let mut func = Function::new("t", ulong);
        func.add_pseudo(Pseudo::arg(PseudoId(0), 0));
        func.add_pseudo(Pseudo::reg(PseudoId(1), 1));
        func.add_pseudo(Pseudo::reg(PseudoId(2), 2));
        func.next_pseudo = 8;
        let mut b0 = BasicBlock::new(BasicBlockId(0));
        b0.add_insn(Instruction::new(Opcode::Entry));
        for (t, bits) in [(1, 0), (2, 2)] {
            b0.add_insn(
                Instruction::new(Opcode::ObjectSize(crate::ir::ObjectSizeQuery::new(
                    ObjectSizeType::from_bits(bits),
                    crate::parse::ast::ObjectSizeForm::Static,
                )))
                .with_target(PseudoId(t))
                .with_src(PseudoId(0))
                .with_type_and_size(ulong, Bits::new(64)),
            );
        }
        b0.add_insn(Instruction::ret(Some(PseudoId(1))));
        func.add_block(b0);
        func.entry = BasicBlockId(0);

        assert!(validate_function_at(&func, Stage::Lowered).is_err());
        lower_function(&mut func);
        for (at, want) in [(1, -1), (2, 0)] {
            let insn = &func.blocks[0].insns[at];
            assert_eq!(insn.op, Opcode::Copy);
            assert_eq!(func.const_val(insn.src[0]), Some(want));
        }
        assert!(validate_function_at(&func, Stage::Lowered).is_ok());
    }

    /// The lost-copy shape: a loop whose header is also its own latch, with
    /// the phi's value used after the loop.
    ///
    /// `.L1: x = phi(.L0: a, .L1: y); y = x + 1; cbr c, .L1, .L2` and
    /// `.L2: ret x`. The back edge `.L1 -> .L1` is critical -- `.L1` has two
    /// successors and two predecessors -- so the copy `x = y` placed at the
    /// end of `.L1` also runs on the way out, and `.L2` returns `y`. Splitting
    /// gives the back edge a block of its own, and the copy lands there.
    #[test]
    fn lower_splits_a_critical_edge_before_placing_its_copy() {
        let types = TypeTable::new(&Target::host());
        let int = types.int_id;
        let mut f = Function::new("lost_copy", int);
        for i in 0..8 {
            f.add_pseudo(Pseudo::reg(PseudoId(i), i));
        }
        f.next_pseudo = 8;
        let mut b0 = BasicBlock::new(BasicBlockId(0));
        b0.add_insn(Instruction::new(Opcode::Entry));
        let mut s0 = Instruction::phi_source(PseudoId(5), PseudoId(1), int, Bits::new(32));
        *s0.phi_list_mut() = vec![(BasicBlockId(1), PseudoId(3))];
        b0.add_insn(s0);
        b0.add_insn(Instruction::br(BasicBlockId(1)));
        let mut b1 = BasicBlock::new(BasicBlockId(1));
        let mut phi = Instruction::phi(PseudoId(3), int, Bits::new(32));
        *phi.phi_list_mut() = vec![
            (BasicBlockId(0), PseudoId(5)),
            (BasicBlockId(1), PseudoId(6)),
        ];
        b1.add_insn(phi);
        b1.add_insn(Instruction::binop(
            Opcode::Add,
            PseudoId(2),
            PseudoId(3),
            PseudoId(4),
            int,
            Bits::new(32),
        ));
        let mut s1 = Instruction::phi_source(PseudoId(6), PseudoId(2), int, Bits::new(32));
        *s1.phi_list_mut() = vec![(BasicBlockId(1), PseudoId(3))];
        b1.add_insn(s1);
        b1.add_insn(Instruction::cbr(
            PseudoId(7),
            BasicBlockId(1),
            BasicBlockId(2),
        ));
        let mut b2 = BasicBlock::new(BasicBlockId(2));
        b2.add_insn(Instruction::ret(Some(PseudoId(3))));
        f.entry = BasicBlockId(0);
        for b in [b0, b1, b2] {
            f.add_block(b);
        }
        for (a, b) in [(0, 1), (1, 1), (1, 2)] {
            f.add_edge(BasicBlockId(a), BasicBlockId(b));
        }
        assert!(crate::ir::validate::validate_function(&f).is_ok());

        lower_function(&mut f);

        let copies_into_x = |b: &BasicBlock| {
            b.insns
                .iter()
                .filter(|i| i.op == Opcode::Copy && i.target() == Some(PseudoId(3)))
                .count()
        };
        // The header copies nothing into `x`: the exit edge must see it intact.
        let header = f.get_block(BasicBlockId(1)).unwrap();
        assert_eq!(
            copies_into_x(header),
            0,
            "the copy would run on the exit edge too"
        );
        // The back edge now goes through a block of its own, which holds it.
        let latch = header
            .children
            .iter()
            .find(|c| **c != BasicBlockId(2))
            .copied()
            .unwrap();
        assert_ne!(latch, BasicBlockId(1));
        let latch = f.get_block(latch).unwrap();
        assert_eq!(copies_into_x(latch), 1);
        assert_eq!(latch.children.as_slice(), &[BasicBlockId(1)]);
        assert!(
            crate::ir::validate::validate_function_at(&f, crate::ir::validate::Stage::Lowered)
                .is_ok()
        );
    }

    /// An edge out of a computed `goto` cannot be split, so a phi reached
    /// along one takes its operands through a temporary of its own and
    /// becomes the copy out of it at the head of its block. Written straight
    /// into the phi's target, the copy at the end of the dispatch block would
    /// run whichever label the jump chose.
    #[test]
    fn lower_routes_a_phi_behind_an_unsplittable_edge_through_a_temporary() {
        let types = TypeTable::new(&Target::host());
        let int = types.int_id;
        let mut f = Function::new("dispatch", int);
        for i in 0..8 {
            f.add_pseudo(Pseudo::reg(PseudoId(i), i));
        }
        f.next_pseudo = 8;
        // .L0 -> .L1 (label) directly, and to .L3 (dispatch); .L3 jumps to
        // .L1 or .L2 by address. .L1 merges a value from .L0 and from .L3.
        let mut b0 = BasicBlock::new(BasicBlockId(0));
        b0.add_insn(Instruction::new(Opcode::Entry));
        let mut s0 = Instruction::phi_source(PseudoId(5), PseudoId(1), int, Bits::new(32));
        *s0.phi_list_mut() = vec![(BasicBlockId(1), PseudoId(3))];
        b0.add_insn(s0);
        b0.add_insn(Instruction::cbr(
            PseudoId(7),
            BasicBlockId(1),
            BasicBlockId(3),
        ));
        let mut b3 = BasicBlock::new(BasicBlockId(3));
        let mut s3 = Instruction::phi_source(PseudoId(6), PseudoId(2), int, Bits::new(32));
        *s3.phi_list_mut() = vec![(BasicBlockId(1), PseudoId(3))];
        b3.add_insn(s3);
        b3.add_insn(Instruction::indirect_br(PseudoId(4)));
        let mut b1 = BasicBlock::new(BasicBlockId(1));
        b1.addr_taken = true;
        let mut phi = Instruction::phi(PseudoId(3), int, Bits::new(32));
        *phi.phi_list_mut() = vec![
            (BasicBlockId(0), PseudoId(5)),
            (BasicBlockId(3), PseudoId(6)),
        ];
        b1.add_insn(phi);
        b1.add_insn(Instruction::ret(Some(PseudoId(3))));
        let mut b2 = BasicBlock::new(BasicBlockId(2));
        b2.addr_taken = true;
        b2.add_insn(Instruction::ret(Some(PseudoId(1))));
        f.entry = BasicBlockId(0);
        for b in [b0, b3, b1, b2] {
            f.add_block(b);
        }
        for (a, b) in [(0, 1), (0, 3), (3, 1), (3, 2)] {
            f.add_edge(BasicBlockId(a), BasicBlockId(b));
        }
        assert!(crate::ir::validate::validate_function(&f).is_ok());

        lower_function(&mut f);

        // The dispatch block writes a temporary, never `x` itself.
        let dispatch = f.get_block(BasicBlockId(3)).unwrap();
        let written: Vec<PseudoId> = dispatch
            .insns
            .iter()
            .filter(|i| i.op == Opcode::Copy)
            .filter_map(|i| i.target())
            .collect();
        assert_eq!(written.len(), 1);
        assert_ne!(
            written[0],
            PseudoId(3),
            "the dispatch block must not write the phi"
        );
        // And the label's head copies it into `x`.
        let head = &f.get_block(BasicBlockId(1)).unwrap().insns[0];
        assert_eq!(head.op, Opcode::Copy);
        assert_eq!(head.target(), Some(PseudoId(3)));
        assert_eq!(head.src, written);
    }

    /// An `asm goto` edge into a block with a phi must be split even when it
    /// is the source's only outgoing edge and the target's only predecessor;
    /// otherwise the phi copy would be inserted after the `asm goto` and never
    /// execute when the jump is taken.
    #[test]
    fn asm_goto_single_edge_to_phi_is_split_before_copy() {
        let target = crate::target::Target::host();
        let types = crate::types::TypeTable::new(&target);
        let int = types.int_id;
        let mut f = Function::new("f", int);
        f.add_pseudo(Pseudo::arg(PseudoId(0), 0));
        f.add_pseudo(Pseudo::val(PseudoId(1), -1));
        f.add_pseudo(Pseudo::reg(PseudoId(2), 2));
        f.add_pseudo(Pseudo::reg(PseudoId(3), 3));
        f.next_pseudo = 4;

        let mut b0 = BasicBlock::new(BasicBlockId(0));
        b0.add_insn(Instruction::new(Opcode::Entry));
        let mut asm = Instruction::new(Opcode::Asm);
        asm.extra_mut().asm_data = Some(Box::new(crate::ir::AsmData {
            template: "jmp %l0".into(),
            outputs: Vec::new(),
            inputs: Vec::new(),
            clobbers: Vec::new(),
            goto_labels: vec![(BasicBlockId(1), "L".into())],
        }));
        b0.add_insn(asm);
        let mut ps = Instruction::phi_source(PseudoId(2), PseudoId(0), int, Bits::new(32));
        *ps.phi_list_mut() = vec![(BasicBlockId(1), PseudoId(3))];
        b0.add_insn(ps);
        b0.add_insn(Instruction::ret(Some(PseudoId(1))));

        let mut b1 = BasicBlock::new(BasicBlockId(1));
        let mut phi = Instruction::phi(PseudoId(3), int, Bits::new(32));
        *phi.phi_list_mut() = vec![(BasicBlockId(0), PseudoId(2))];
        b1.add_insn(phi);
        b1.add_insn(Instruction::ret(Some(PseudoId(3))));

        f.entry = BasicBlockId(0);
        f.add_block(b0);
        f.add_block(b1);
        f.add_edge(BasicBlockId(0), BasicBlockId(1));
        assert!(crate::ir::validate::validate_function(&f).is_ok());

        lower_function(&mut f);

        // `b0` must not contain the copy after `asm goto`: `asm goto` must now
        // target a split edge block that executes the copy before branching to
        // `b1`.
        let b0 = f.get_block(BasicBlockId(0)).unwrap();
        assert!(
            !b0.insns.iter().any(|i| i.op == Opcode::Copy),
            "phi copy must not remain after asm goto in b0"
        );
        let asm_target = b0
            .insns
            .iter()
            .find(|i| i.op == Opcode::Asm)
            .unwrap()
            .extra()
            .asm_data
            .as_ref()
            .unwrap()
            .goto_labels[0]
            .0;
        assert_ne!(asm_target, BasicBlockId(1));
        let split = f.get_block(asm_target).unwrap();
        assert!(
            split
                .insns
                .iter()
                .any(|i| i.op == Opcode::Copy && i.target() == Some(PseudoId(3))),
            "split block must carry the phi copy"
        );
    }

    /// Execute a sequentialized copy list on an abstract register file and
    /// check that every parallel target receives its original source's value.
    fn check_parallel_copy_semantics(copies: &[CopyInfo], sequenced: &[CopyInfo]) {
        let mut init: HashMap<crate::ir::PseudoId, u32> = HashMap::new();
        for c in copies {
            init.entry(c.source).or_insert(c.source.0 + 1000);
            init.entry(c.target).or_insert(c.target.0 + 1000);
        }
        let mut state = init.clone();
        for c in sequenced {
            let val = state[&c.source];
            state.insert(c.target, val);
        }
        for c in copies {
            assert_eq!(
                state[&c.target], init[&c.source],
                "target {:?} did not receive original value of {:?}",
                c.target, c.source
            );
        }
    }

    #[test]
    fn sequentialize_copies_large_shift_and_cycle_is_linear() {
        let target = crate::target::Target::host();
        let types = crate::types::TypeTable::new(&target);
        let int = types.int_id;
        let mut f = Function::new("f", int);
        let n = 4000u32;
        f.next_pseudo = n + 10;

        // 4,000-element shift register (acyclic chain): p[i] <- p[i+1]
        let shift: Vec<CopyInfo> = (0..n)
            .map(|i| CopyInfo {
                target: PseudoId(i),
                source: PseudoId(i + 1),
                size: Bits::new(32),
                typ: Some(int),
            })
            .collect();
        let seq_shift = sequentialize_copies(&shift, &mut f);
        assert_eq!(seq_shift.len(), n as usize);
        check_parallel_copy_semantics(&shift, &seq_shift);

        // 4,000-element cycle: p[i] <- p[(i+1) % n], plus a fan-out reader and self-copy.
        let mut cycle: Vec<CopyInfo> = (0..n)
            .map(|i| CopyInfo {
                target: PseudoId(i),
                source: PseudoId((i + 1) % n),
                size: Bits::new(32),
                typ: Some(int),
            })
            .collect();
        cycle.push(CopyInfo {
            target: PseudoId(n + 1),
            source: PseudoId(0),
            size: Bits::new(32),
            typ: Some(int),
        });
        cycle.push(CopyInfo {
            target: PseudoId(n + 2),
            source: PseudoId(n + 2),
            size: Bits::new(32),
            typ: Some(int),
        });
        let seq_cycle = sequentialize_copies(&cycle, &mut f);
        // n cycle copies + 1 temp to break the cycle + 1 fan-out copy (self-copy dropped).
        assert_eq!(seq_cycle.len(), n as usize + 2);
        check_parallel_copy_semantics(&cycle, &seq_cycle);
    }
}
