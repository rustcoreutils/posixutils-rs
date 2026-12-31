//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Dominator tree and dominance frontiers.
//
// - Dominator tree: "A Fast Algorithm for Finding Dominators in a Flowgraph"
//   by Lengauer and Tarjan, in its simple form
// - Dominance frontiers: "A Simple, Fast Dominance Algorithm" by Cooper,
//   Harvey and Kennedy, computed once per function; each iterated dominance
//   frontier is then a worklist over them
//

use super::{BasicBlockId, Function};
use std::collections::HashSet;

/// Sentinel for a block ID absent from the dense slot table.
const ABSENT_SLOT: u32 = u32::MAX;

/// The dominator tree of one function, cached on [`Function`] by `cfg_epoch`
/// or returned fresh by [`domtree_build`].
///
/// Uses dense `BasicBlockId`-indexed lookup (`slot_by_id`) and iterative DFS
/// entry/exit timestamps (`tin`/`tout`) so `idom`, `level`, `children`, and
/// `dominates` are all O(1) with zero hashing.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct DomTree {
    /// `slot_by_id[id.0]` holds the position of `id` in the parallel vectors
    /// below, or `ABSENT_SLOT` if `id` is not a block in the function.
    slot_by_id: Vec<u32>,
    idom: Vec<Option<BasicBlockId>>,
    level: Vec<u32>,
    children: Vec<Vec<BasicBlockId>>,
    /// DFS preorder entry timestamp (1-based; 0 for unreachable blocks).
    tin: Vec<u32>,
    /// DFS preorder subtree maximum timestamp (0 for unreachable blocks).
    tout: Vec<u32>,
}

impl DomTree {
    #[inline]
    fn slot(&self, id: BasicBlockId) -> Option<usize> {
        self.slot_by_id
            .get(id.0 as usize)
            .copied()
            .filter(|&s| s != ABSENT_SLOT)
            .map(|s| s as usize)
    }

    /// The closest strict dominator of `id`, or `None` for the entry block and
    /// for anything unreachable.
    #[inline]
    pub fn idom(&self, id: BasicBlockId) -> Option<BasicBlockId> {
        self.slot(id).and_then(|i| self.idom[i])
    }

    /// Depth of `id` in the dominator tree; the entry block is 0.
    #[inline]
    pub fn level(&self, id: BasicBlockId) -> u32 {
        self.slot(id).map(|i| self.level[i]).unwrap_or(0)
    }

    /// The blocks `id` immediately dominates.
    #[inline]
    pub fn children(&self, id: BasicBlockId) -> &[BasicBlockId] {
        match self.slot(id) {
            Some(i) => &self.children[i],
            None => &[],
        }
    }

    /// Whether `a` dominates `b`: every path from entry to `b` passes
    /// through `a`. Reflexive.
    ///
    /// Answered in O(1) via the dominator tree's DFS `[tin, tout]` interval.
    #[inline]
    pub fn dominates(&self, a: BasicBlockId, b: BasicBlockId) -> bool {
        if a == b {
            return true;
        }
        let (Some(sa), Some(sb)) = (self.slot(a), self.slot(b)) else {
            return false;
        };
        let tin_a = self.tin[sa];
        let tin_b = self.tin[sb];
        tin_a != 0 && tin_b != 0 && tin_a <= tin_b && self.tout[sb] <= self.tout[sa]
    }
}

/// Populate `tin`/`tout` via an iterative preorder DFS over `dom.children`
/// rooted at `entry`.
fn compute_dfs_intervals(dom: &mut DomTree, entry: BasicBlockId) {
    let Some(root) = dom.slot(entry) else {
        return;
    };
    let mut timer = 1u32;
    dom.tin[root] = timer;
    let mut stack: Vec<(usize, usize)> = Vec::with_capacity(dom.idom.len().min(64));
    stack.push((root, 0));
    while let Some((slot, next)) = stack.last_mut() {
        let s = *slot;
        let i = *next;
        if let Some(&child_id) = dom.children[s].get(i) {
            *next = i + 1;
            if let Some(cs) = dom.slot(child_id) {
                timer += 1;
                dom.tin[cs] = timer;
                stack.push((cs, 0));
            }
        } else {
            dom.tout[s] = timer;
            stack.pop();
        }
    }
}

// Dominator Tree Construction (Lengauer-Tarjan)

/// A DFS index with no node behind it: the root's parent and ancestor.
const NONE: usize = usize::MAX;

/// The depth-first spanning tree from the entry.
struct Numbering {
    /// Dense map `number[bb_id.0]` -> DFS number (`NONE` if unreached).
    number: Vec<usize>,
    /// The block numbered `n`.
    vertex: Vec<BasicBlockId>,
    /// The node `n` was first reached from; `NONE` for the entry.
    parent: Vec<usize>,
}

/// Number the blocks reachable from the entry in depth-first preorder.
///
/// Iterative, because a function of a few hundred thousand blocks in a chain
/// is a legal input, and recursion would spend one host stack frame per block.
fn dfs_numbering(func: &Function, max_id: usize) -> Numbering {
    let cap = func.blocks.len();
    let mut t = Numbering {
        number: vec![NONE; max_id + 1],
        vertex: Vec::with_capacity(cap),
        parent: Vec::with_capacity(cap),
    };
    // (node, index of the next successor to try)
    let mut stack: Vec<(usize, usize)> = Vec::with_capacity(cap.min(64));
    let visit = |t: &mut Numbering, id: BasicBlockId, from: usize| {
        let n = t.vertex.len();
        t.number[id.0 as usize] = n;
        t.vertex.push(id);
        t.parent.push(from);
        n
    };
    stack.push((visit(&mut t, func.entry, NONE), 0));
    while let Some(&(n, next)) = stack.last() {
        let succ = func
            .get_block(t.vertex[n])
            .and_then(|b| b.children.get(next))
            .copied();
        match succ {
            Some(s) => {
                stack.last_mut().unwrap().1 += 1;
                if t.number[s.0 as usize] == NONE {
                    stack.push((visit(&mut t, s, n), 0));
                }
            }
            None => {
                stack.pop();
            }
        }
    }
    t
}

/// Build the dominator tree for a function.
///
/// Lengauer and Tarjan, "A Fast Algorithm for Finding Dominators in a
/// Flowgraph" (1979), in its simple form: semidominators computed over a
/// depth-first spanning tree with a path-compressing `eval`, then immediate
/// dominators from the semidominator buckets. O(E log V), whatever the shape.
///
/// The graph is the one `children` records -- which the validator holds to
/// what the instructions name, `asm goto` labels included -- and nothing
/// else: a block the walk from the entry never reaches has no immediate
/// dominator. The result depends only on the graph, so the tree is the one
/// any correct algorithm computes; `children` are listed in `func.blocks`
/// order.
pub fn domtree_build(func: &Function) -> DomTree {
    let nblocks = func.blocks.len();
    if nblocks == 0 {
        return DomTree::default();
    }

    let mut max_id = func.entry.0 as usize;
    for bb in &func.blocks {
        max_id = max_id.max(bb.id.0 as usize);
        for &c in &bb.children {
            max_id = max_id.max(c.0 as usize);
        }
    }

    let mut slot_by_id = vec![ABSENT_SLOT; max_id + 1];
    for (i, bb) in func.blocks.iter().enumerate() {
        slot_by_id[bb.id.0 as usize] = u32::try_from(i).expect("block count exceeds u32::MAX");
    }

    let mut dom = DomTree {
        slot_by_id,
        idom: vec![None; nblocks],
        level: vec![0; nblocks],
        children: vec![Vec::new(); nblocks],
        tin: vec![0; nblocks],
        tout: vec![0; nblocks],
    };

    let Numbering {
        number,
        vertex,
        parent,
    } = dfs_numbering(func, max_id);
    let size = vertex.len();

    // Predecessors, by DFS number, of every reached node. An edge from a block
    // the walk never reached is not in the graph.
    let mut preds: Vec<Vec<usize>> = vec![Vec::new(); size];
    for (v, &id) in vertex.iter().enumerate() {
        if let Some(bb) = func.get_block(id) {
            for &s in &bb.children {
                preds[number[s.0 as usize]].push(v);
            }
        }
    }

    // `semi[w]` is w's semidominator's number; `label`/`ancestor` are the
    // link-eval forest, compressed as it is walked.
    let mut semi: Vec<usize> = (0..size).collect();
    let mut label: Vec<usize> = (0..size).collect();
    let mut ancestor: Vec<usize> = vec![NONE; size];
    let mut idom: Vec<usize> = vec![NONE; size];
    let mut bucket: Vec<Vec<usize>> = vec![Vec::new(); size];
    let mut path: Vec<usize> = Vec::new();

    // The node with the least semidominator on the forest path above `v`.
    let eval = |v: usize,
                semi: &[usize],
                label: &mut [usize],
                ancestor: &mut [usize],
                path: &mut Vec<usize>|
     -> usize {
        if ancestor[v] == NONE {
            return v;
        }
        // Compress the path, root end first, as the recursive form would.
        let mut x = v;
        while ancestor[ancestor[x]] != NONE {
            path.push(x);
            x = ancestor[x];
        }
        while let Some(y) = path.pop() {
            let a = ancestor[y];
            if semi[label[a]] < semi[label[y]] {
                label[y] = label[a];
            }
            ancestor[y] = ancestor[a];
        }
        label[v]
    };

    for w in (1..size).rev() {
        for &v in &preds[w] {
            let u = eval(v, &semi, &mut label, &mut ancestor, &mut path);
            if semi[u] < semi[w] {
                semi[w] = semi[u];
            }
        }
        bucket[semi[w]].push(w);
        let p = parent[w];
        ancestor[w] = p;
        for v in std::mem::take(&mut bucket[p]) {
            let u = eval(v, &semi, &mut label, &mut ancestor, &mut path);
            idom[v] = if semi[u] < semi[v] { u } else { p };
        }
    }
    for w in 1..size {
        if idom[w] != semi[w] {
            idom[w] = idom[idom[w]];
        }
    }

    // Record, and level by DFS number: a node's immediate dominator is a DFS
    // ancestor, so it is numbered, and levelled, first.
    // A successor id with no block behind it is a node of the graph -- the
    // walk reaches it -- but has no slot to record.
    let mut level: Vec<u32> = vec![0; size];
    for w in 1..size {
        level[w] = level[idom[w]] + 1;
        if let Some(slot) = dom.slot(vertex[w]) {
            dom.idom[slot] = Some(vertex[idom[w]]);
            dom.level[slot] = level[w];
        }
    }

    // Children in `func.blocks` order.
    for (i, bb) in func.blocks.iter().enumerate() {
        if let Some(idom_id) = dom.idom[i] {
            if let Some(slot) = dom.slot(idom_id) {
                dom.children[slot].push(bb.id);
            }
        }
    }

    compute_dfs_intervals(&mut dom, func.entry);
    dom
}

// Dominance Frontiers

/// The dominance frontier of every block of one function: for a block `x`,
/// each block `y` with a predecessor `x` dominates, where `x` does not
/// strictly dominate `y` itself -- where `x`'s dominance ends.
///
/// A snapshot like [`DomTree`], computed from one, and good only for the CFG
/// both were built from.
#[derive(Debug, Clone, Default)]
pub struct DomFrontiers {
    /// Dense lookup: `slot_by_id[id.0]` -> slot in `frontiers` (`ABSENT_SLOT` if absent).
    slot_by_id: Vec<u32>,
    /// Each block's frontier, listed in `func.blocks` order.
    frontiers: Vec<Vec<BasicBlockId>>,
}

impl DomFrontiers {
    /// Compute every block's frontier.
    ///
    /// Cooper, Harvey and Kennedy, "A Simple, Fast Dominance Algorithm"
    /// (2001), figure 5: `y` is in the frontier of each block on the
    /// immediate-dominator chain from each predecessor of `y` up to, but not
    /// including, `idom(y)`. A walk stops early at a block that already has
    /// `y`: an earlier walk for `y` passed it and went on up to `idom(y)`, so
    /// every block above has `y` too. Each step then adds one frontier entry,
    /// and the cost is the edges plus the total frontier size -- never
    /// predecessors x depth, for a join with thousands of predecessors under
    /// a deep chain.
    ///
    /// The graph is the one `children` records, as for [`domtree_build`].
    /// The entry and unreachable blocks have no immediate dominator, so a
    /// walk into one of them runs off the top of the chain. A walk from an
    /// unreachable predecessor is taken only into such a block: an unreachable
    /// block dominates nothing reachable.
    pub fn build(func: &Function, dom: &DomTree) -> Self {
        let n = func.blocks.len();
        let mut preds: Vec<Vec<BasicBlockId>> = vec![Vec::new(); n];
        for bb in &func.blocks {
            for &s in &bb.children {
                if let Some(slot) = dom.slot(s) {
                    preds[slot].push(bb.id);
                }
            }
        }
        let reachable = |id: BasicBlockId| id == func.entry || dom.idom(id).is_some();

        let mut frontiers: Vec<Vec<BasicBlockId>> = vec![Vec::new(); n];
        for (yi, bb) in func.blocks.iter().enumerate() {
            let y = bb.id;
            let target = dom.idom[yi];
            for &p in &preds[yi] {
                if target.is_some() && !reachable(p) {
                    continue;
                }
                let mut runner = Some(p);
                while let Some(r) = runner {
                    if Some(r) == target {
                        break;
                    }
                    let Some(rs) = dom.slot(r) else {
                        break;
                    };
                    let df = &mut frontiers[rs];
                    if df.last() == Some(&y) {
                        break;
                    }
                    df.push(y);
                    runner = dom.idom[rs];
                }
            }
        }
        DomFrontiers {
            slot_by_id: dom.slot_by_id.clone(),
            frontiers,
        }
    }

    /// The dominance frontier of `id`.
    #[inline]
    pub fn frontier(&self, id: BasicBlockId) -> &[BasicBlockId] {
        match self
            .slot_by_id
            .get(id.0 as usize)
            .copied()
            .filter(|&s| s != ABSENT_SLOT)
        {
            Some(i) => &self.frontiers[i as usize],
            None => &[],
        }
    }

    /// The iterated dominance frontier of a set of blocks: the limit of
    /// DF(S), DF(S U DF(S)), ... -- the blocks that need a phi for a variable
    /// defined in each block of S.
    ///
    /// A worklist over the frontiers, so the cost is the frontier entries it
    /// reads, not the size of the function. The result is in discovery order,
    /// which depends only on `alpha` and the CFG.
    pub fn idf(&self, alpha: &[BasicBlockId]) -> Vec<BasicBlockId> {
        let mut queued: HashSet<BasicBlockId> = HashSet::with_capacity(alpha.len());
        let mut work: Vec<BasicBlockId> = alpha
            .iter()
            .rev()
            .copied()
            .filter(|&a| queued.insert(a))
            .collect();
        let mut in_idf: HashSet<BasicBlockId> = HashSet::new();
        let mut idf = Vec::new();
        while let Some(x) = work.pop() {
            for &y in self.frontier(x) {
                if in_idf.insert(y) {
                    idf.push(y);
                    if queued.insert(y) {
                        work.push(y);
                    }
                }
            }
        }
        idf
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::{BasicBlock, Instruction, Opcode};
    use crate::target::Target;
    use crate::types::TypeTable;

    fn make_test_cfg() -> Function {
        // Create a simple CFG:

        let types = TypeTable::new(&Target::host());
        let mut func = Function::new("test", types.void_id);

        let mut entry = BasicBlock::new(BasicBlockId(0));
        entry.children = (vec![BasicBlockId(1), BasicBlockId(2)]).into();
        entry.add_insn(Instruction::new(Opcode::Entry));
        entry.add_insn(Instruction::cbr(
            crate::ir::PseudoId(0),
            BasicBlockId(1),
            BasicBlockId(2),
        ));

        let mut bb1 = BasicBlock::new(BasicBlockId(1));
        bb1.parents = (vec![BasicBlockId(0)]).into();
        bb1.children = (vec![BasicBlockId(3)]).into();
        bb1.add_insn(Instruction::br(BasicBlockId(3)));

        let mut bb2 = BasicBlock::new(BasicBlockId(2));
        bb2.parents = (vec![BasicBlockId(0)]).into();
        bb2.children = (vec![BasicBlockId(3)]).into();
        bb2.add_insn(Instruction::br(BasicBlockId(3)));

        let mut merge = BasicBlock::new(BasicBlockId(3));
        merge.parents = (vec![BasicBlockId(1), BasicBlockId(2)]).into();
        merge.children = (vec![BasicBlockId(4)]).into();
        merge.add_insn(Instruction::br(BasicBlockId(4)));

        let mut exit = BasicBlock::new(BasicBlockId(4));
        exit.parents = (vec![BasicBlockId(3)]).into();
        exit.add_insn(Instruction::ret(None));

        func.entry = BasicBlockId(0);
        func.blocks = vec![entry, bb1, bb2, merge, exit];
        func.rebuild_block_idx();
        func
    }

    /// The dominator tree follows `children`, never `parents`.
    ///
    /// `dce::fold_branches_to_unreachable` removes an edge from `children`
    /// and leaves it in `parents`, so the two fields disagree in any function
    /// where a branch was folded. Reading the stale one made the postorder
    /// walk and the fixed point analyze two different graphs.
    #[test]
    fn test_domtree_ignores_stale_parents() {
        let mut func = make_test_cfg();
        // The shape `dce` leaves behind: bb2 no longer reaches the merge,
        // but the merge still lists it as a parent.
        func.get_block_mut(BasicBlockId(2))
            .unwrap()
            .children
            .clear();
        let dom = domtree_build(&func);
        assert_eq!(
            dom.idom(BasicBlockId(3)),
            Some(BasicBlockId(1)),
            "with bb2's edge gone, bb1 is the merge's only predecessor"
        );
    }

    /// An `asm goto` target is a CFG edge like any other: recorded in
    /// `children` alongside the terminator's, which the validator holds it
    /// to, and so seen by both halves of the computation.
    #[test]
    fn test_domtree_sees_asm_goto_edges() {
        let mut func = make_test_cfg();
        let mut asm = Instruction::new(Opcode::Asm);
        asm.extra_mut().asm_data = Some(Box::new(crate::ir::AsmData {
            template: String::new(),
            outputs: vec![],
            inputs: vec![],
            clobbers: vec![],
            goto_labels: vec![(BasicBlockId(4), "l".into())],
        }));
        let bb0 = func.get_block_mut(BasicBlockId(0)).unwrap();
        bb0.insns.insert(0, asm);
        func.add_edge(BasicBlockId(0), BasicBlockId(4));
        let dom = domtree_build(&func);
        assert_eq!(
            dom.idom(BasicBlockId(4)),
            Some(BasicBlockId(0)),
            "the entry can jump straight to the exit, so the merge no longer dominates it"
        );
    }

    #[test]
    fn test_domtree_build() {
        let func = make_test_cfg();
        let dom = domtree_build(&func);

        // Entry should have no idom
        assert!(dom.idom(BasicBlockId(0)).is_none());
        assert_eq!(dom.level(BasicBlockId(0)), 0);

        // bb1 and bb2 should have entry as idom
        assert_eq!(dom.idom(BasicBlockId(1)), Some(BasicBlockId(0)));
        assert_eq!(dom.level(BasicBlockId(1)), 1);

        assert_eq!(dom.idom(BasicBlockId(2)), Some(BasicBlockId(0)));
        assert_eq!(dom.level(BasicBlockId(2)), 1);

        // merge should have entry as idom (not bb1 or bb2)
        assert_eq!(dom.idom(BasicBlockId(3)), Some(BasicBlockId(0)));
        assert_eq!(dom.level(BasicBlockId(3)), 1);

        // exit should have merge as idom
        assert_eq!(dom.idom(BasicBlockId(4)), Some(BasicBlockId(3)));
        assert_eq!(dom.level(BasicBlockId(4)), 2);
    }

    #[test]
    fn test_idf_compute() {
        let func = make_test_cfg();
        let dom = domtree_build(&func);
        let df = DomFrontiers::build(&func, &dom);

        // IDF of {bb1} should be {merge}
        let idf = df.idf(&[BasicBlockId(1)]);
        assert_eq!(idf, [BasicBlockId(3)]);

        // IDF of {bb1, bb2} should be {merge}
        let idf2 = df.idf(&[BasicBlockId(1), BasicBlockId(2)]);
        assert_eq!(idf2, [BasicBlockId(3)]);
    }

    fn sorted(mut v: Vec<BasicBlockId>) -> Vec<BasicBlockId> {
        v.sort_by_key(|b| b.0);
        v
    }

    fn ids(v: &[u32]) -> Vec<BasicBlockId> {
        v.iter().map(|&i| BasicBlockId(i)).collect()
    }

    /// A loop whose body is a diamond with a second diamond nested in its
    /// `then` arm. A definition deep in the inner diamond needs a phi at the
    /// inner join (its frontier), at the outer join (the inner join's
    /// frontier, reached only through it) and at the loop header (the outer
    /// join's frontier, through the back edge).
    #[test]
    fn test_idf_loop_and_nested_diamonds() {
        let func = cfg(&[
            &[1],    // 0: entry
            &[2, 9], // 1: loop header
            &[3, 7], // 2: outer diamond
            &[4, 5], // 3: inner diamond
            &[6],    // 4
            &[6],    // 5
            &[8],    // 6: inner join
            &[8],    // 7
            &[1],    // 8: outer join, back edge
            &[],     // 9: exit
        ]);
        let dom = domtree_build(&func);
        let df = DomFrontiers::build(&func, &dom);

        assert_eq!(df.frontier(BasicBlockId(4)), ids(&[6]));
        assert_eq!(df.frontier(BasicBlockId(6)), ids(&[8]));
        assert_eq!(df.frontier(BasicBlockId(8)), ids(&[1]));
        assert_eq!(df.frontier(BasicBlockId(1)), ids(&[1]));
        assert_eq!(df.frontier(BasicBlockId(2)), ids(&[1]));
        assert!(df.frontier(BasicBlockId(0)).is_empty());
        assert!(df.frontier(BasicBlockId(9)).is_empty());

        assert_eq!(sorted(df.idf(&ids(&[4]))), ids(&[1, 6, 8]));
        assert_eq!(sorted(df.idf(&ids(&[0, 7]))), ids(&[1, 8]));
        assert_eq!(sorted(df.idf(&ids(&[4, 5]))), ids(&[1, 6, 8]));
        assert_eq!(sorted(df.idf(&ids(&[0]))), ids(&[]));
        assert_eq!(sorted(df.idf(&ids(&[9]))), ids(&[]));
    }

    /// The iterated frontier of `alpha`, by definition, over the oracle's
    /// tree: `y` is in DF(x) when `x` dominates a predecessor of `y` but
    /// does not strictly dominate `y`, iterated to the fixed point.
    fn idf_by_definition(func: &Function, alpha: &[BasicBlockId]) -> Vec<BasicBlockId> {
        let dom = oracle(func);
        let reachable = |b: BasicBlockId| b == func.entry || dom.idom(b).is_some();
        let df = |x: BasicBlockId| -> Vec<BasicBlockId> {
            let mut out = Vec::new();
            for bb in &func.blocks {
                let y = bb.id;
                let strictly = x != y && dom.dominates(x, y);
                let pred_dominated = func
                    .blocks
                    .iter()
                    .any(|p| reachable(p.id) && p.children.contains(&y) && dom.dominates(x, p.id));
                if pred_dominated && !strictly {
                    out.push(y);
                }
            }
            out
        };
        let mut set: Vec<BasicBlockId> = Vec::new();
        let mut from: Vec<BasicBlockId> = alpha.to_vec();
        loop {
            let mut grown = false;
            for x in from.clone() {
                for y in df(x) {
                    if !set.contains(&y) {
                        set.push(y);
                        from.push(y);
                        grown = true;
                    }
                }
            }
            if !grown {
                return sorted(set);
            }
        }
    }

    /// The worklist agrees with the definition on many random graphs --
    /// irreducible ones, self loops, repeated edges, unreachable blocks --
    /// for definitions in reachable blocks.
    #[test]
    fn test_idf_matches_definition_on_random_graphs() {
        let mut seed: u64 = 0x9E37_79B9_7F4A_7C15;
        let mut next = |bound: u32| {
            seed ^= seed << 13;
            seed ^= seed >> 7;
            seed ^= seed << 17;
            (seed % u64::from(bound)) as u32
        };
        for case in 0..1000 {
            let n = 1 + next(16);
            let edges: Vec<Vec<u32>> = (0..n)
                .map(|_| (0..next(4)).map(|_| next(n)).collect())
                .collect();
            let edges: Vec<&[u32]> = edges.iter().map(Vec::as_slice).collect();
            let func = cfg(&edges);
            let dom = domtree_build(&func);
            let df = DomFrontiers::build(&func, &dom);
            let reachable: Vec<BasicBlockId> = func
                .blocks
                .iter()
                .map(|bb| bb.id)
                .filter(|&b| b == func.entry || dom.idom(b).is_some())
                .collect();
            for _ in 0..4 {
                let alpha: Vec<BasicBlockId> = (0..1 + next(3))
                    .map(|_| reachable[next(reachable.len() as u32) as usize])
                    .collect();
                assert_eq!(
                    sorted(df.idf(&alpha)),
                    idf_by_definition(&func, &alpha),
                    "random graph {case}: {edges:?}, alpha {alpha:?}"
                );
            }
        }
    }

    #[test]
    fn test_dominates() {
        let func = make_test_cfg();
        let dom = domtree_build(&func);

        // Entry dominates everything
        assert!(dom.dominates(BasicBlockId(0), BasicBlockId(0)));
        assert!(dom.dominates(BasicBlockId(0), BasicBlockId(1)));
        assert!(dom.dominates(BasicBlockId(0), BasicBlockId(2)));
        assert!(dom.dominates(BasicBlockId(0), BasicBlockId(3)));
        assert!(dom.dominates(BasicBlockId(0), BasicBlockId(4)));

        // bb1 dominates only itself
        assert!(dom.dominates(BasicBlockId(1), BasicBlockId(1)));
        assert!(!dom.dominates(BasicBlockId(1), BasicBlockId(3)));
        assert!(!dom.dominates(BasicBlockId(1), BasicBlockId(4)));

        // merge dominates exit
        assert!(dom.dominates(BasicBlockId(3), BasicBlockId(4)));
        assert!(!dom.dominates(BasicBlockId(3), BasicBlockId(1)));
    }

    // ------------------------------------------------------------------
    // Oracle: dominators by their definition -- the iterative dataflow
    // `Dom(n) = {n} U intersection of Dom(p)` over the same graph -- with
    // the immediate dominator read off as the strict dominator whose own
    // set is largest. Obviously correct, cubic, and independent of both the
    // builder and the algorithm it replaced.
    // ------------------------------------------------------------------

    fn oracle(func: &Function) -> DomTree {
        use std::collections::{BTreeSet, HashMap};
        // Nodes: everything the walk from the entry reaches, including a
        // successor id with no block behind it.
        let mut nodes: Vec<BasicBlockId> = vec![func.entry];
        let mut seen: HashSet<BasicBlockId> = [func.entry].into();
        let mut i = 0;
        while i < nodes.len() {
            if let Some(bb) = func.get_block(nodes[i]) {
                for &s in &bb.children {
                    if seen.insert(s) {
                        nodes.push(s);
                    }
                }
            }
            i += 1;
        }
        let mut preds: HashMap<BasicBlockId, Vec<BasicBlockId>> = HashMap::new();
        for &n in &nodes {
            if let Some(bb) = func.get_block(n) {
                for &s in &bb.children {
                    preds.entry(s).or_default().push(n);
                }
            }
        }
        let all: BTreeSet<BasicBlockId> = nodes.iter().copied().collect();
        let mut dom: HashMap<BasicBlockId, BTreeSet<BasicBlockId>> =
            nodes.iter().map(|&n| (n, all.clone())).collect();
        dom.insert(func.entry, [func.entry].into());
        let mut changed = true;
        while changed {
            changed = false;
            for &n in nodes.iter().skip(1) {
                let mut new: Option<BTreeSet<BasicBlockId>> = None;
                for p in preds.get(&n).into_iter().flatten() {
                    let d = &dom[p];
                    new = Some(match new {
                        None => d.clone(),
                        Some(acc) => acc.intersection(d).copied().collect(),
                    });
                }
                let mut new = new.unwrap_or_default();
                new.insert(n);
                if new != dom[&n] {
                    dom.insert(n, new);
                    changed = true;
                }
            }
        }

        let max_id = func
            .blocks
            .iter()
            .map(|b| b.id.0 as usize)
            .chain(std::iter::once(func.entry.0 as usize))
            .max()
            .unwrap_or(0);
        let mut slot_by_id = vec![ABSENT_SLOT; max_id + 1];
        for (i, bb) in func.blocks.iter().enumerate() {
            slot_by_id[bb.id.0 as usize] = i as u32;
        }
        let mut tree = DomTree {
            slot_by_id,
            idom: vec![None; func.blocks.len()],
            level: vec![0; func.blocks.len()],
            children: vec![Vec::new(); func.blocks.len()],
            tin: vec![0; func.blocks.len()],
            tout: vec![0; func.blocks.len()],
        };
        for &n in nodes.iter().skip(1) {
            let d = &dom[&n];
            let idom = d
                .iter()
                .filter(|&&x| x != n)
                .max_by_key(|x| dom[*x].len())
                .copied();
            let level = (d.len() - 1) as u32;
            if let Some(slot) = tree.slot(n) {
                tree.idom[slot] = idom;
                tree.level[slot] = level;
            }
        }
        for (i, bb) in func.blocks.iter().enumerate() {
            if let Some(p) = tree.idom[i] {
                if let Some(slot) = tree.slot(p) {
                    tree.children[slot].push(bb.id);
                }
            }
        }
        compute_dfs_intervals(&mut tree, func.entry);
        tree
    }

    /// The builder's tree, compared with the oracle's field by field.
    fn assert_matches_oracle(func: &Function, what: &str) {
        let got = domtree_build(func);
        let want = oracle(func);
        for bb in &func.blocks {
            assert_eq!(
                got.idom(bb.id),
                want.idom(bb.id),
                "{what}: idom of {:?}",
                bb.id
            );
            assert_eq!(
                got.level(bb.id),
                want.level(bb.id),
                "{what}: level of {:?}",
                bb.id
            );
            assert_eq!(
                got.children(bb.id),
                want.children(bb.id),
                "{what}: children of {:?}",
                bb.id
            );
        }
        // Verify O(1) DFS interval dominance agrees with an idom-chain walk for
        // every pair of blocks (including unreachable ones).
        if func.blocks.len() <= 32 {
            let walk_dom = |a: BasicBlockId, b: BasicBlockId| -> bool {
                if a == b {
                    return true;
                }
                let mut cur = b;
                while let Some(p) = want.idom(cur) {
                    if p == a {
                        return true;
                    }
                    cur = p;
                }
                false
            };
            for a in &func.blocks {
                for b in &func.blocks {
                    assert_eq!(
                        got.dominates(a.id, b.id),
                        walk_dom(a.id, b.id),
                        "{what}: dominates({:?}, {:?})",
                        a.id,
                        b.id
                    );
                }
            }
        }
    }

    /// A function whose blocks `0..n` have the given successor lists; block 0
    /// is the entry. A successor id past `n` names no block.
    fn cfg(edges: &[&[u32]]) -> Function {
        let types = TypeTable::new(&Target::host());
        let mut func = Function::new("t", types.void_id);
        func.blocks = edges
            .iter()
            .enumerate()
            .map(|(i, out)| {
                let mut bb = BasicBlock::new(BasicBlockId(i as u32));
                bb.children = out.iter().map(|&c| BasicBlockId(c)).collect();
                bb
            })
            .collect();
        func.entry = BasicBlockId(0);
        func.rebuild_block_idx();
        func
    }

    #[test]
    fn test_domtree_matches_oracle_on_shapes() {
        let wide: Vec<Vec<u32>> = {
            // A deep chain every link of which also jumps to one join -- the
            // shape that made the old algorithm quadratic.
            let n = 300u32;
            let mut e: Vec<Vec<u32>> = (0..n).map(|i| vec![i + 1, n + 1]).collect();
            e.push(vec![n + 1]);
            e.push(vec![]);
            e
        };
        let wide: Vec<&[u32]> = wide.iter().map(Vec::as_slice).collect();
        let shapes: &[(&str, &[&[u32]])] = &[
            ("single block", &[&[]]),
            ("diamond", &[&[1, 2], &[3], &[3], &[]]),
            ("loop", &[&[1], &[2, 3], &[1], &[]]),
            ("self loop", &[&[1], &[1, 2], &[]]),
            ("nested loops", &[&[1], &[2, 5], &[3], &[2, 4], &[1], &[]]),
            // Irreducible: two entries into the 2<->3 cycle.
            ("irreducible", &[&[1, 2], &[3], &[3, 4], &[2, 4], &[]]),
            ("unreachable block", &[&[1], &[], &[1]]),
            ("unreachable cycle", &[&[1], &[], &[3], &[2, 1]]),
            ("edge to no block", &[&[1, 9], &[]]),
            ("duplicate edge", &[&[1, 1], &[]]),
            ("wide join", &wide),
        ];
        for (what, edges) in shapes {
            assert_matches_oracle(&cfg(edges), what);
        }
    }

    /// Many random graphs, from a fixed seed: reducible or not, with
    /// unreachable blocks, self loops and repeated edges.
    #[test]
    fn test_domtree_matches_oracle_on_random_graphs() {
        let mut seed: u64 = 0x2545_F491_4F6C_DD1D;
        let mut next = |bound: u32| {
            seed ^= seed << 13;
            seed ^= seed >> 7;
            seed ^= seed << 17;
            (seed % u64::from(bound)) as u32
        };
        for case in 0..2000 {
            let n = 1 + next(24);
            let edges: Vec<Vec<u32>> = (0..n)
                .map(|_| (0..next(4)).map(|_| next(n)).collect())
                .collect();
            let edges: Vec<&[u32]> = edges.iter().map(Vec::as_slice).collect();
            assert_matches_oracle(&cfg(&edges), &format!("random graph {case}: {edges:?}"));
        }
    }

    /// A chain far deeper than any recursion could walk on a host stack.
    #[test]
    fn test_domtree_handles_a_deep_chain() {
        let n = 200_000u32;
        let edges: Vec<Vec<u32>> = (0..n)
            .map(|i| if i + 1 < n { vec![i + 1] } else { vec![] })
            .collect();
        let edges: Vec<&[u32]> = edges.iter().map(Vec::as_slice).collect();
        let dom = domtree_build(&cfg(&edges));
        assert_eq!(dom.idom(BasicBlockId(n - 1)), Some(BasicBlockId(n - 2)));
        assert_eq!(dom.level(BasicBlockId(n - 1)), n - 1);
        assert!(dom.dominates(BasicBlockId(0), BasicBlockId(n - 1)));
        assert!(!dom.dominates(BasicBlockId(n - 1), BasicBlockId(0)));
    }

    /// A tree is a snapshot: it describes the CFG it was built from.
    ///
    /// This is the property the old design could not have. The dominator data
    /// lived on the blocks, was computed once during linearization, and was
    /// never recomputed -- so after inlining spliced a CFG in or DCE deleted a
    /// block, every reader got an answer about a graph that no longer existed.
    /// Now the answer is a value, and asking again after the change is the
    /// only way to get one.
    #[test]
    fn test_domtree_is_a_snapshot_of_the_cfg_it_was_built_from() {
        let mut func = make_test_cfg();
        let before = domtree_build(&func);
        assert_eq!(before.idom(BasicBlockId(4)), Some(BasicBlockId(3)));

        // Re-route the exit so entry reaches it directly: exit's immediate
        // dominator is now the entry, not the merge.
        func.get_block_mut(BasicBlockId(0)).unwrap().children = (vec![BasicBlockId(4)]).into();
        func.get_block_mut(BasicBlockId(4)).unwrap().parents = (vec![BasicBlockId(0)]).into();

        let after = domtree_build(&func);
        assert_eq!(after.idom(BasicBlockId(4)), Some(BasicBlockId(0)));

        // The old tree still answers about the old graph -- it is a value, not
        // a view, so nothing about it silently changed underneath.
        assert_eq!(before.idom(BasicBlockId(4)), Some(BasicBlockId(3)));
    }

    #[test]
    fn test_cfg_epoch_caches_and_invalidates_domtree() {
        let mut func = make_test_cfg();
        assert!(func.cached_domtree().is_none());

        let epoch1 = func.cfg_epoch();
        let dom1 = func.ensure_domtree().clone();
        assert_eq!(dom1.idom(BasicBlockId(4)), Some(BasicBlockId(3)));
        assert_eq!(func.cfg_epoch(), epoch1);
        assert_eq!(func.cached_domtree(), Some(&dom1));

        // CFG edit via cfg.rs bumps cfg_epoch and drops the stale cache.
        func.add_edge(BasicBlockId(0), BasicBlockId(4));
        assert_ne!(func.cfg_epoch(), epoch1);
        assert!(func.cached_domtree().is_none());

        let dom2 = func.ensure_domtree();
        assert_eq!(dom2.idom(BasicBlockId(4)), Some(BasicBlockId(0)));
        assert!(!dom2.dominates(BasicBlockId(3), BasicBlockId(4)));
    }
}
