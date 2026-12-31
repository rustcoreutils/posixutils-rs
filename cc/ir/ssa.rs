//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Converts memory-based local variables to SSA form: phi nodes at dominance
// frontiers, then renaming to complete the construction.
//

use super::dominate::{domtree_build, DomFrontiers, DomTree};
use super::memloc::{AddrMap, MemBase};
use super::{BasicBlockId, Function, Instruction, Opcode, Pseudo, PseudoId, Site};
use crate::types::{TypeId, TypeTable};
use crate::units::Bits;
use std::collections::{HashMap, HashSet};

const DEFAULT_SSA_RENAME_CAPACITY: usize = 32;
const DEFAULT_SSA_PHI_CAPACITY: usize = 16;

// SSA Conversion State

/// One local variable selected for SSA promotion, indexed densely (`0..vars.len()`).
struct PromotedVar {
    #[cfg(test)]
    name: String,
    typ: TypeId,
    size: Bits,
}

/// State for linear-time SSA conversion (Cytron et al.).
struct SsaConverter<'a> {
    func: &'a mut Function,

    /// The dominator tree of `func`, as of the start of conversion.
    dom: DomTree,

    /// The dominance frontiers of `func`, from `dom`.
    frontiers: DomFrontiers,

    /// Promoted variables in deterministic (sorted-name) order.
    vars: Vec<PromotedVar>,

    /// Every address pseudo (the local's `Sym`, plus any non-escaping
    /// `SymAddr`/copy aliases during post-inlining promotion) mapped to its
    /// dense index in `vars`.
    addr_to_var: HashMap<PseudoId, usize>,

    /// Newly inserted phis per block: `(insn_idx, var_idx)` in ascending
    /// `insn_idx` (and `var_idx`) order.
    block_phis: HashMap<BasicBlockId, Vec<(usize, usize)>>,

    /// Stores to remove after conversion.
    dead_stores: Vec<Site>,
}

impl<'a> SsaConverter<'a> {
    fn new(func: &'a mut Function, dom: DomTree) -> Self {
        let frontiers = DomFrontiers::build(func, &dom);
        Self {
            func,
            dom,
            frontiers,
            vars: Vec::with_capacity(DEFAULT_SSA_RENAME_CAPACITY),
            addr_to_var: HashMap::with_capacity(DEFAULT_SSA_RENAME_CAPACITY),
            block_phis: HashMap::new(),
            dead_stores: Vec::with_capacity(DEFAULT_SSA_PHI_CAPACITY),
        }
    }

    /// Allocate a new phi pseudo
    fn alloc_phi(&mut self) -> PseudoId {
        let id = self.func.alloc_pseudo();
        self.func.add_pseudo(Pseudo::phi(id, id.0));
        id
    }

    fn undef_pseudo(&mut self) -> PseudoId {
        let id = self.func.alloc_pseudo();
        self.func.add_pseudo(Pseudo::undef(id));
        id
    }
}

// Phase 1: Variable Analysis and Phi Placement

/// Information about a local variable during SSA conversion
#[derive(Default)]
struct VarInfo {
    /// Type of the variable
    typ: TypeId,
    /// Size of the type in bits
    size: Bits,
    /// Blocks that store to this variable
    def_blocks: Vec<BasicBlockId>,
    /// Total number of stores
    store_count: usize,
    /// Total number of uses (loads + stores)
    use_count: usize,
    /// Is the address of this variable taken?
    addr_taken: bool,
}

/// Analyze every local at once, answering which can be promoted to SSA.
///
/// One pass over the instructions for all of them. Asking per variable made
/// the pass variables x instructions: a function of 100,000 parameters, each
/// stored to its local, took minutes here and nowhere else.
fn analyze_variables(
    func: &Function,
    types: &TypeTable,
    keep_user_locals: bool,
) -> HashMap<String, VarInfo> {
    // Candidates by their symbol pseudo, which is what an instruction names.
    // `None` once something has ruled the variable out.
    let mut by_sym: HashMap<PseudoId, (&str, Option<VarInfo>)> = func
        .locals
        .iter()
        .map(|(name, local)| {
            // Only scalars can be promoted, and a volatile or atomic variable
            // must go through memory. At `-g -O0` or `-g -Og` (`keep_user_locals`), keep
            // named user variables and parameters in their stack homes so a
            // debugger can inspect every one of them.
            let debug_pinned = keep_user_locals && !local.synthetic && !name.starts_with('.');
            let promotable = !debug_pinned
                && local.is_ordinary(types)
                && types.is_scalar(local.typ)
                && !types.is_complex(local.typ);
            let info = promotable.then(|| VarInfo {
                typ: local.typ,
                size: types.value_bits(local.typ),
                ..Default::default()
            });
            (local.sym, (name.as_str(), info))
        })
        .collect();

    for bb in &func.blocks {
        for insn in &bb.insns {
            // A Load or Store naming the variable as its *address* is an
            // access to it; anywhere else the pseudo appears, it is the
            // address itself being handed to something that will keep it.
            let accessed = (matches!(insn.op, Opcode::Store | Opcode::Load)
                && !insn.src.is_empty())
            .then(|| insn.src[0]);

            // Fail closed. This used to recognize only `SymAddr` and ignore
            // every other opcode, which made promotability a whitelist: an
            // opcode that took the symbol directly -- a `Call` returning a
            // complex value into `__cret_N`, an asm operand -- was neither
            // counted as a use nor treated as an escape, so its store could
            // be deleted out from under it.
            for p in insn.mentioned() {
                if Some(p) == accessed {
                    continue;
                }
                if let Some((_, Some(info))) = by_sym.get_mut(&p) {
                    info.addr_taken = true;
                }
            }

            let Some((_, slot @ Some(_))) = accessed.and_then(|sym| by_sym.get_mut(&sym)) else {
                continue;
            };
            let sym = insn.src[0];
            let info = slot.as_mut().unwrap();

            // A volatile access must reach memory (C17 5.1.2.3p6), and
            // promotion rewrites it into a `Copy` between registers. The
            // variable itself need not be volatile for this to happen:
            // `int a; *(volatile int *)&a;` qualifies the access alone, and
            // `LocalVar::is_ordinary` -- the test above -- answers yes.
            if insn.is_volatile_access() {
                *slot = None;
                continue;
            }

            // Promotion replaces the whole variable with one SSA value, so
            // every access has to be the whole variable. A `_Complex` local
            // is stored as two halves at offsets 0 and 8 and read back by a
            // single 128-bit load at offset 0; forwarding the last store into
            // that load hands over the imaginary half alone.
            if insn.offset() != 0 || insn.size != info.size {
                *slot = None;
                continue;
            }

            // The address may not also appear as a value operand -- that
            // stores the variable's own address somewhere.
            if insn.src[1..].contains(&sym) {
                info.addr_taken = true;
                continue;
            }

            info.use_count += 1;

            if insn.op == Opcode::Store {
                info.store_count += 1;
                // Blocks are visited in order, so one block's stores are
                // consecutive and only the last entry can repeat.
                if info.def_blocks.last() != Some(&bb.id) {
                    info.def_blocks.push(bb.id);
                }
            }
        }
    }

    by_sym
        .into_values()
        .filter_map(|(name, info)| {
            let info = info.filter(|info| !info.addr_taken)?;
            Some((name.to_string(), info))
        })
        .collect()
}

/// Insert phi nodes for variable `var_idx` at its iterated dominance frontier.
fn insert_phi_nodes(converter: &mut SsaConverter, var_idx: usize, var_info: &VarInfo) {
    // Compute IDF of definition blocks
    let idf = converter.frontiers.idf(&var_info.def_blocks);

    // Insert phi node at each IDF block.
    for bb_id in idf {
        let target = converter.alloc_phi();
        let phi = Instruction::phi(target, var_info.typ, var_info.size);

        // Insert at beginning of block (after any Entry instruction and existing phis)
        if let Some(bb) = converter.func.get_block_mut(bb_id) {
            let mut insert_pos = 0;
            for insn in &bb.insns {
                if insn.op == Opcode::Entry || insn.op == Opcode::Phi {
                    insert_pos += 1;
                } else {
                    break;
                }
            }

            bb.insns.insert(insert_pos, phi);

            // Phis are appended after any pre-existing ones in ascending
            // `var_idx` order, so `block_phis[bb_id]` stays sorted by `insn_idx`.
            converter
                .block_phis
                .entry(bb_id)
                .or_default()
                .push((insert_pos, var_idx));
        }
    }
}

/// Each block's inserted phis, by the variable each is for (used by unit tests).
#[cfg(test)]
type Phis = HashMap<BasicBlockId, HashMap<String, usize>>;

// Phase 2: Linear-Time Variable Renaming & Successor Phi Filling

/// Dense definition stack for variable renaming, indexed by `var_idx`.
struct DefStack {
    /// `stacks[var_idx]` holds the active SSA definitions of variable `var_idx`.
    stacks: Vec<Vec<PseudoId>>,
    /// Every push, in order, so a block's definitions are undone in O(defs)
    /// without scanning every variable.
    pushed: Vec<usize>,
}

impl DefStack {
    fn new(num_vars: usize) -> Self {
        Self {
            stacks: vec![Vec::new(); num_vars],
            pushed: Vec::new(),
        }
    }

    #[inline]
    fn push(&mut self, var: usize, val: PseudoId) {
        self.stacks[var].push(val);
        self.pushed.push(var);
    }

    #[inline]
    fn current(&self, var: usize) -> Option<PseudoId> {
        self.stacks[var].last().copied()
    }

    #[inline]
    fn mark(&self) -> usize {
        self.pushed.len()
    }

    fn unwind(&mut self, mark: usize) {
        for var in self.pushed.drain(mark..).rev() {
            self.stacks[var].pop();
        }
    }
}

/// Rename variables in `bb_id` and fill the phi operands of every successor
/// edge leaving `bb_id`, using `def_stack` in O(block_size + succ_phis) time.
fn rename_one_block(converter: &mut SsaConverter, bb_id: BasicBlockId, def_stack: &mut DefStack) {
    let Some(bb_idx) = converter.func.block_index(bb_id) else {
        return;
    };
    let insn_count = converter.func.blocks[bb_idx].insns.len();

    // Advance an O(1) cursor over this block's newly inserted phis (which are
    // sorted by `insn_idx`).
    let mut phi_cursor = 0usize;
    let phi_count = converter.block_phis.get(&bb_id).map_or(0, Vec::len);

    for insn_idx in 0..insn_count {
        if phi_cursor < phi_count {
            let (p_idx, var_idx) = converter.block_phis[&bb_id][phi_cursor];
            if p_idx == insn_idx {
                phi_cursor += 1;
                if let Some(target) = converter.func.blocks[bb_idx].insns[insn_idx].target() {
                    def_stack.push(var_idx, target);
                }
                continue;
            }
        }

        let op = converter.func.blocks[bb_idx].insns[insn_idx].op;
        match op {
            Opcode::Store => {
                let insn = &converter.func.blocks[bb_idx].insns[insn_idx];
                if insn.src.len() >= 2 && insn.offset() == 0 && !insn.is_volatile_access() {
                    let addr = insn.src[0];
                    if let Some(&var_idx) = converter.addr_to_var.get(&addr) {
                        if insn.size == converter.vars[var_idx].size {
                            let val = insn.src[1];
                            def_stack.push(var_idx, val);
                            converter.dead_stores.push((bb_idx, insn_idx));
                        }
                    }
                }
            }
            Opcode::Load => {
                let maybe_var = {
                    let insn = &converter.func.blocks[bb_idx].insns[insn_idx];
                    if !insn.src.is_empty()
                        && insn.offset() == 0
                        && !insn.is_volatile_access()
                        && insn.target().is_some()
                    {
                        converter
                            .addr_to_var
                            .get(&insn.src[0])
                            .copied()
                            .filter(|&v| insn.size == converter.vars[v].size)
                    } else {
                        None
                    }
                };
                if let Some(var_idx) = maybe_var {
                    let val = def_stack
                        .current(var_idx)
                        .unwrap_or_else(|| converter.undef_pseudo());
                    let load_insn = &mut converter.func.blocks[bb_idx].insns[insn_idx];
                    load_insn.op = Opcode::Copy;
                    load_insn.src = super::SmallOps::from([val]);
                    load_insn.clear_payload();
                }
            }
            _ => {}
        }
    }

    // Textbook Cytron successor phi filling: each outgoing edge `bb_id -> succ_id`
    // supplies the top of `def_stack[var_idx]` directly in O(1), with no
    // dominator walk.
    let children = converter.func.blocks[bb_idx].children.clone();
    for succ_id in children {
        let Some(succ_phis) = converter.block_phis.get(&succ_id).cloned() else {
            continue;
        };
        let Some(succ_idx) = converter.func.block_index(succ_id) else {
            continue;
        };
        for (phi_idx, var_idx) in succ_phis {
            let Some(phi_target) = converter.func.blocks[succ_idx]
                .insns
                .get(phi_idx)
                .and_then(|i| i.target())
            else {
                continue;
            };
            let val = def_stack
                .current(var_idx)
                .unwrap_or_else(|| converter.undef_pseudo());
            let phisrc_pseudo = converter.alloc_phi();
            let mut phisrc = Instruction::phi_source(
                phisrc_pseudo,
                val,
                converter.vars[var_idx].typ,
                converter.vars[var_idx].size,
            );
            *phisrc.phi_list_mut() = vec![(succ_id, phi_target)];
            converter.func.blocks[bb_idx].insert_before_terminator(phisrc);
            converter.func.blocks[succ_idx].insns[phi_idx]
                .phi_list_mut()
                .push((bb_id, phisrc_pseudo));
        }
    }
}

/// Rename variables in a block and its dominated children via an explicit
/// pre-order dominator-tree walk, returning the set of visited blocks.
fn rename_block(
    converter: &mut SsaConverter,
    entry: BasicBlockId,
    def_stack: &mut DefStack,
) -> HashSet<BasicBlockId> {
    struct Frame {
        mark: usize,
        children: Vec<BasicBlockId>,
        next: usize,
    }

    let mut visited = HashSet::with_capacity(converter.func.blocks.len());

    fn enter(
        converter: &mut SsaConverter,
        bb_id: BasicBlockId,
        def_stack: &mut DefStack,
        visited: &mut HashSet<BasicBlockId>,
    ) -> Frame {
        visited.insert(bb_id);
        let mark = def_stack.mark();
        rename_one_block(converter, bb_id, def_stack);
        Frame {
            mark,
            children: converter.dom.children(bb_id).to_vec(),
            next: 0,
        }
    }

    let mut stack = vec![enter(converter, entry, def_stack, &mut visited)];
    while let Some(top) = stack.last_mut() {
        if let Some(&child) = top.children.get(top.next) {
            top.next += 1;
            let frame = enter(converter, child, def_stack, &mut visited);
            stack.push(frame);
        } else {
            let done = stack.pop().expect("the loop saw a frame");
            def_stack.unwind(done.mark);
        }
    }
    visited
}

/// Supply `Undef` phi operands for any CFG predecessor edge coming from a block
/// unreachable from `entry` (not visited by the dominator-tree walk), so
/// invariant I9 still holds on functions with dead predecessors before DCE.
fn fill_unreachable_phi_operands(converter: &mut SsaConverter, visited: &HashSet<BasicBlockId>) {
    let block_ids: Vec<BasicBlockId> = converter.func.blocks.iter().map(|b| b.id).collect();
    for bb_id in block_ids {
        let Some(phis) = converter.block_phis.get(&bb_id).cloned() else {
            continue;
        };
        let Some(bb_idx) = converter.func.block_index(bb_id) else {
            continue;
        };
        let unvisited_preds: Vec<BasicBlockId> = converter.func.blocks[bb_idx]
            .parents
            .iter()
            .copied()
            .filter(|p| !visited.contains(p))
            .collect();
        if unvisited_preds.is_empty() {
            continue;
        }
        for pred_id in unvisited_preds {
            let Some(pred_idx) = converter.func.block_index(pred_id) else {
                continue;
            };
            for &(phi_idx, var_idx) in &phis {
                let Some(phi_target) = converter.func.blocks[bb_idx]
                    .insns
                    .get(phi_idx)
                    .and_then(|i| i.target())
                else {
                    continue;
                };
                let val = converter.undef_pseudo();
                let phisrc_pseudo = converter.alloc_phi();
                let mut phisrc = Instruction::phi_source(
                    phisrc_pseudo,
                    val,
                    converter.vars[var_idx].typ,
                    converter.vars[var_idx].size,
                );
                *phisrc.phi_list_mut() = vec![(bb_id, phi_target)];
                converter.func.blocks[pred_idx].insert_before_terminator(phisrc);
                converter.func.blocks[bb_idx].insns[phi_idx]
                    .phi_list_mut()
                    .push((pred_id, phisrc_pseudo));
            }
        }
    }
}

// Phase 3: Cleanup

/// Remove dead stores that were converted to SSA.
fn remove_dead_stores(func: &mut Function, dead_stores: &[Site]) {
    // Converting to Nop is index-stable so iteration order doesn't matter.
    for &(b, i) in dead_stores {
        if let Some(insn) = func.blocks.get_mut(b).and_then(|bb| bb.insns.get_mut(i)) {
            // Convert to Nop instead of removing to preserve indices
            insn.kill();
        }
    }
}

// Main Entry Point

/// Convert a function to SSA form.
///
/// This promotes eligible local variables from memory to SSA registers,
/// inserting phi nodes at each variable's iterated dominance frontier. The
/// phases are marked in the body.
///
/// New pseudos come from `func.alloc_pseudo`, so `func.next_pseudo` must
/// already be above every id the function names (validator I13).
pub fn ssa_convert(func: &mut Function, types: &TypeTable) {
    let _ = convert_impl(func, types, false);
}

/// Convert a function to SSA form, optionally keeping non-synthetic user
/// locals and parameters in their stack slots (`keep_user_locals` for `-g -O0` or `-g -Og`).
pub fn ssa_convert_with_options(func: &mut Function, types: &TypeTable, keep_user_locals: bool) {
    let _ = convert_impl(func, types, keep_user_locals);
}

/// Promote scalar locals whose addresses became non-escaping after inlining
/// (e.g. `static inline void inc(int *p) { (*p)++; }` called as `inc(&x)`).
///
/// Resolves `SymAddr` / `Copy` / zero-offset address chains through `AddrMap`
/// and fails closed if any alias pseudo reaches any instruction other than a
/// whole-variable, same-register-class, non-observable `Load`/`Store` or
/// another alias-forwarding instruction. Returns whether any local was
/// promoted.
pub fn promote_after_inlining(func: &mut Function, types: &TypeTable) -> bool {
    if func.blocks.is_empty()
        || func.receives_nonlocal_goto()
        || func
            .blocks
            .iter()
            .any(|b| b.addr_taken || b.insns.first().is_some_and(|i| i.op == Opcode::LandingPad))
    {
        return false;
    }

    let addrs = AddrMap::build(func);

    // Seed eligible scalar locals by their `Sym` pseudo.
    let mut by_sym: HashMap<PseudoId, (String, Option<VarInfo>)> = func
        .locals
        .iter()
        .filter_map(|(name, local)| {
            if !local.is_ordinary(types)
                || !types.is_scalar(local.typ)
                || types.is_complex(local.typ)
            {
                return None;
            }
            Some((
                local.sym,
                (
                    name.clone(),
                    Some(VarInfo {
                        typ: local.typ,
                        size: types.value_bits(local.typ),
                        ..Default::default()
                    }),
                ),
            ))
        })
        .collect();
    if by_sym.is_empty() {
        return false;
    }

    // Map every pseudo that resolves to `(Local(sym), offset == 0)` back to `sym`.
    let mut alias_of: HashMap<PseudoId, PseudoId> = HashMap::new();
    for &sym in by_sym.keys() {
        alias_of.insert(sym, sym);
    }
    for bb in &func.blocks {
        for insn in &bb.insns {
            let Some(target) = insn.target() else {
                continue;
            };
            if matches!(
                insn.op,
                Opcode::SymAddr | Opcode::Copy | Opcode::Add | Opcode::Sub
            ) {
                let loc = addrs.object_of(func, target);
                if let (MemBase::Local(sym), Some(0)) = (loc.base, loc.offset) {
                    if by_sym.contains_key(&sym) {
                        alias_of.insert(target, sym);
                    }
                }
            }
        }
    }

    // Fail-closed scan over every instruction: any mention of a local or its
    // address alias outside an alias-propagating op or an exact whole-variable,
    // same-register-class, non-observable Load/Store disqualifies the local.
    for bb in &func.blocks {
        for insn in &bb.insns {
            if insn.op == Opcode::Nop {
                continue;
            }
            let accessed = (matches!(insn.op, Opcode::Store | Opcode::Load)
                && !insn.src.is_empty())
            .then(|| insn.src[0]);

            // A pure address-forwarding instruction (`SymAddr`, `Copy`,
            // `Add/Sub` by 0) whose target stays an alias of the same local
            // does not escape that local.
            let forwarding_sym = insn.target().and_then(|t| {
                matches!(
                    insn.op,
                    Opcode::SymAddr | Opcode::Copy | Opcode::Add | Opcode::Sub
                )
                .then(|| alias_of.get(&t).copied())
                .flatten()
            });

            for p in insn.mentioned() {
                if Some(p) == accessed {
                    continue;
                }
                if let Some(&sym) = alias_of.get(&p) {
                    if forwarding_sym == Some(sym) {
                        continue;
                    }
                    if let Some((_, slot)) = by_sym.get_mut(&sym) {
                        *slot = None;
                    }
                }
            }

            let Some(addr) = accessed else {
                continue;
            };
            let Some(&sym) = alias_of.get(&addr) else {
                continue;
            };
            let Some((_, slot @ Some(_))) = by_sym.get_mut(&sym) else {
                continue;
            };
            let info = slot.as_mut().unwrap();

            // Must be a non-observable whole-variable access in the same
            // register file (no float/int type-punning).
            let same_class = insn
                .typ()
                .is_some_and(|t| types.is_float(t) == types.is_float(info.typ));
            if insn.is_volatile_access()
                || insn.access().observable()
                || insn.offset() != 0
                || insn.size != info.size
                || !same_class
                || insn.src[1..].contains(&addr)
            {
                *slot = None;
                continue;
            }

            info.use_count += 1;
            if insn.op == Opcode::Store {
                info.store_count += 1;
                if info.def_blocks.last() != Some(&bb.id) {
                    info.def_blocks.push(bb.id);
                }
            }
        }
    }

    // Collect surviving candidates in sorted-name order for determinism.
    let mut candidates: Vec<(String, PseudoId, VarInfo)> = by_sym
        .into_iter()
        .filter_map(|(sym, (name, info))| {
            let info = info.filter(|i| !i.addr_taken && i.store_count > 0)?;
            Some((name, sym, info))
        })
        .collect();
    if candidates.is_empty() {
        return false;
    }
    candidates.sort_by(|a, b| a.0.cmp(&b.0));

    // Group aliases per surviving `sym`.
    let mut aliases_by_sym: HashMap<PseudoId, Vec<PseudoId>> = HashMap::new();
    for (alias, sym) in alias_of {
        aliases_by_sym.entry(sym).or_default().push(alias);
    }

    let dom_epoch = func.cfg_epoch();
    let dom = func
        .cached_domtree()
        .cloned()
        .unwrap_or_else(|| domtree_build(func));
    let mut converter = SsaConverter::new(func, dom);

    for (name, sym, var_info) in candidates {
        let var_idx = converter.vars.len();
        converter.vars.push(PromotedVar {
            #[cfg(test)]
            name,
            typ: var_info.typ,
            size: var_info.size,
        });
        if let Some(aliases) = aliases_by_sym.get(&sym) {
            for &alias in aliases {
                converter.addr_to_var.insert(alias, var_idx);
            }
        } else {
            converter.addr_to_var.insert(sym, var_idx);
        }
        #[cfg(not(test))]
        let _ = name;
        insert_phi_nodes(&mut converter, var_idx, &var_info);
    }

    let mut def_stack = DefStack::new(converter.vars.len());
    let entry = converter.func.entry;
    let visited = rename_block(&mut converter, entry, &mut def_stack);
    fill_unreachable_phi_operands(&mut converter, &visited);

    let dead_stores = std::mem::take(&mut converter.dead_stores);
    remove_dead_stores(converter.func, &dead_stores);
    converter.func.remove_nops();
    converter.func.form = super::IrForm::Ssa;
    let dom = converter.dom;
    converter.func.store_domtree(dom_epoch, dom);
    true
}

/// [`ssa_convert`], handing back the phi each variable got in each block (for tests).
#[cfg(test)]
fn convert(func: &mut Function, types: &TypeTable, keep_user_locals: bool) -> Phis {
    convert_impl(func, types, keep_user_locals)
}

fn convert_impl(
    func: &mut Function,
    types: &TypeTable,
    keep_user_locals: bool,
) -> HashMap<BasicBlockId, HashMap<String, usize>> {
    // A `__builtin_longjmp` comes back to a `__builtin_setjmp` from any call
    // after it, an edge the CFG does not have, and gcc's contract is that
    // the receiver sees what the function stored before that call -- not
    // only `volatile` objects: gcc models the edges, so `a = 1; bar();`
    // with `bar` jumping back reads 1. Promoted to SSA, a local would read
    // its value at the setjmp instead. In memory, every call is a barrier
    // that the store precedes and the receiver's load follows.
    if func.blocks.is_empty() || func.receives_nonlocal_goto() {
        func.form = super::IrForm::Ssa;
        return HashMap::new();
    }

    // Phase 0: Build the dominator tree, and from it every block's dominance
    // frontier, once for the function (`SsaConverter::new`).
    let dom_epoch = func.cfg_epoch();
    let dom = func
        .cached_domtree()
        .cloned()
        .unwrap_or_else(|| domtree_build(func));
    let mut converter = SsaConverter::new(func, dom);

    // Phase 1: Analyze variables and insert phi nodes. Process local
    // names in sorted order so phi pseudo IDs are stable across runs.
    let mut analyzed = analyze_variables(converter.func, types, keep_user_locals);
    let mut local_names: Vec<String> = analyzed.keys().cloned().collect();
    local_names.sort();

    for var_name in local_names {
        let Some(var_info) = analyzed.remove(&var_name) else {
            continue;
        };
        if var_info.store_count == 0 {
            continue;
        }
        let Some(local) = converter.func.get_local(&var_name) else {
            continue;
        };
        let sym = local.sym;
        let var_idx = converter.vars.len();
        converter.vars.push(PromotedVar {
            #[cfg(test)]
            name: var_name,
            typ: var_info.typ,
            size: var_info.size,
        });
        converter.addr_to_var.insert(sym, var_idx);

        // Insert phi nodes at IDF
        insert_phi_nodes(&mut converter, var_idx, &var_info);
    }

    // Phase 2: Rename variables and fill successor phi operands in one
    // linear-time pre-order walk of the dominator tree.
    let mut def_stack = DefStack::new(converter.vars.len());
    let entry = converter.func.entry;
    let visited = rename_block(&mut converter, entry, &mut def_stack);
    fill_unreachable_phi_operands(&mut converter, &visited);

    // Phase 3: Remove dead stores
    let dead_stores = std::mem::take(&mut converter.dead_stores);
    remove_dead_stores(converter.func, &dead_stores);

    converter.func.form = super::IrForm::Ssa;
    let dom = converter.dom;
    converter.func.store_domtree(dom_epoch, dom);

    #[cfg(test)]
    {
        let mut out: Phis = HashMap::new();
        for (bb_id, entries) in &converter.block_phis {
            let map = out.entry(*bb_id).or_default();
            for &(insn_idx, var_idx) in entries {
                map.insert(converter.vars[var_idx].name.clone(), insn_idx);
            }
        }
        out
    }
    #[cfg(not(test))]
    {
        HashMap::new()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::BasicBlock;
    use crate::target::Target;

    /// Above every id a fixture here names, as the linearizer leaves
    /// `next_pseudo` above every id it handed out.
    const FIXTURE_NEXT_PSEUDO: u32 = 100;

    /// The phi conversion gave `var` in block `bb`, if it gave one.
    fn phi_of<'f>(
        func: &'f Function,
        phis: &Phis,
        bb: BasicBlockId,
        var: &str,
    ) -> Option<&'f Instruction> {
        let idx = *phis.get(&bb)?.get(var)?;
        func.get_block(bb)?.insns.get(idx)
    }

    fn make_simple_if_cfg(types: &TypeTable) -> Function {
        // Create a CFG with a simple if-then-else:
        //
        // int x = 1;
        // if (cond) x = 2;
        // return x;

        let int_id = types.int_id;
        let mut func = Function::new("test", int_id);
        func.next_pseudo = FIXTURE_NEXT_PSEUDO;

        // Create symbol pseudo for local variable 'x'
        let x_sym = PseudoId(0);
        func.add_pseudo(Pseudo::sym(x_sym, "x".to_string()));
        // Variable x is declared in entry block (BasicBlockId(0))
        func.add_local(
            "x",
            x_sym,
            int_id,
            Some(BasicBlockId(0)),
            None, // no explicit alignment
        );

        // Value pseudos
        let val1 = PseudoId(1);
        func.add_pseudo(Pseudo::val(val1, 1));
        let val2 = PseudoId(2);
        func.add_pseudo(Pseudo::val(val2, 2));
        let cond = PseudoId(3);
        func.add_pseudo(Pseudo::val(cond, 1)); // Non-zero condition

        // Entry block: x = 1; if (cond) goto then else goto else
        let mut entry = BasicBlock::new(BasicBlockId(0));
        entry.children = (vec![BasicBlockId(1), BasicBlockId(2)]).into();
        entry.add_insn(Instruction::new(Opcode::Entry));
        // Store x = 1
        entry.add_insn(Instruction::store(val1, x_sym, 0, int_id, Bits::new(32)));
        // Conditional branch
        entry.add_insn(Instruction::cbr(cond, BasicBlockId(1), BasicBlockId(2)));

        // Then block: x = 2
        let mut then_bb = BasicBlock::new(BasicBlockId(1));
        then_bb.parents = (vec![BasicBlockId(0)]).into();
        then_bb.children = (vec![BasicBlockId(3)]).into();
        then_bb.add_insn(Instruction::store(val2, x_sym, 0, int_id, Bits::new(32)));
        then_bb.add_insn(Instruction::br(BasicBlockId(3)));

        // Else block: (no assignment)
        let mut else_bb = BasicBlock::new(BasicBlockId(2));
        else_bb.parents = (vec![BasicBlockId(0)]).into();
        else_bb.children = (vec![BasicBlockId(3)]).into();
        else_bb.add_insn(Instruction::br(BasicBlockId(3)));

        // Merge block: return x
        let mut merge = BasicBlock::new(BasicBlockId(3));
        merge.parents = (vec![BasicBlockId(1), BasicBlockId(2)]).into();
        let result = PseudoId(4);
        func.add_pseudo(Pseudo::reg(result, 0));
        // Load x
        merge.add_insn(Instruction::load(result, x_sym, 0, int_id, Bits::new(32)));
        merge.add_insn(Instruction::ret(Some(result)));

        func.entry = BasicBlockId(0);
        func.blocks = vec![entry, then_bb, else_bb, merge];
        func.rebuild_block_idx();
        func
    }

    #[test]
    fn test_analyze_variable() {
        let types = TypeTable::new(&Target::host());
        let func = make_simple_if_cfg(&types);

        let info = analyze_variables(&func, &types, false).remove("x").unwrap();
        assert_eq!(info.store_count, 2); // One in entry, one in then
        assert_eq!(info.def_blocks.len(), 2);
        assert!(!info.addr_taken);
    }

    #[test]
    fn test_ssa_convert_creates_phi() {
        let types = TypeTable::new(&Target::host());
        let mut func = make_simple_if_cfg(&types);
        ssa_convert(&mut func, &types);

        // After SSA conversion, merge block should have a phi node
        let merge = func.get_block(BasicBlockId(3)).unwrap();

        let has_phi = merge.insns.iter().any(|i| i.op == Opcode::Phi);
        assert!(has_phi, "Merge block should have a phi node");
    }

    #[test]
    fn test_domtree_built() {
        let types = TypeTable::new(&Target::host());
        let func = make_simple_if_cfg(&types);
        let dom = domtree_build(&func);

        // Entry should be the root (no idom)
        assert!(dom.idom(BasicBlockId(0)).is_none());

        // Then, else, and merge should all have entry as idom
        assert_eq!(dom.idom(BasicBlockId(1)), Some(BasicBlockId(0)));
        assert_eq!(dom.idom(BasicBlockId(2)), Some(BasicBlockId(0)));
        assert_eq!(dom.idom(BasicBlockId(3)), Some(BasicBlockId(0)));
    }

    /// Conversion allocates through the function: the phi, and the
    /// `PhiSource` on each incoming edge, take the ids from `next_pseudo` on,
    /// and the counter moves past them.
    #[test]
    fn test_new_ids_come_from_next_pseudo() {
        let types = TypeTable::new(&Target::host());
        let mut func = make_simple_if_cfg(&types);
        func.next_pseudo = 50;
        let before: Vec<PseudoId> = func.pseudos.iter().map(|p| p.id).collect();

        ssa_convert(&mut func, &types);

        let mut new: Vec<u32> = func
            .pseudos
            .iter()
            .map(|p| p.id)
            .filter(|id| !before.contains(id))
            .map(|id| id.0)
            .collect();
        new.sort_unstable();
        assert_eq!(new, vec![50, 51, 52]);
        assert_eq!(func.next_pseudo, 53);
        assert!(crate::ir::validate::validate_function(&func).is_ok());
    }

    // Regression test: phi insertion in goto-dispatch CFG

    fn make_goto_dispatch_cfg(types: &TypeTable) -> Function {
        // Create a CFG mimicking CPython's ceval.c goto-dispatch pattern:
        //
        //   int x = 0;
        //   int opcode = get_opcode(); // simulated
        //   goto dispatch;
        //
        // dispatch:
        //   switch(opcode) {
        //     case 0: goto handler0;
        //     case 1: goto handler1;
        //     default: goto done;
        //   }
        //
        // handler0:
        //   x = 10;
        //   opcode = 1; // next opcode
        //   goto dispatch;
        //
        // handler1:
        //   x = 20;
        //   goto done;
        //
        // done:
        //   return x;

        let int_id = types.int_id;
        let mut func = Function::new("test_dispatch", int_id);
        func.next_pseudo = FIXTURE_NEXT_PSEUDO;

        // Symbol pseudo for local variable 'x' (declared at function scope = entry block)
        let x_sym = PseudoId(0);
        func.add_pseudo(Pseudo::sym(x_sym, "x".to_string()));
        func.add_local(
            "x",
            x_sym,
            int_id,
            Some(BasicBlockId(0)), // declared in entry
            None,
        );

        // Value pseudos
        let val0 = PseudoId(1);
        func.add_pseudo(Pseudo::val(val0, 0));
        let val10 = PseudoId(2);
        func.add_pseudo(Pseudo::val(val10, 10));
        let val20 = PseudoId(3);
        func.add_pseudo(Pseudo::val(val20, 20));
        let val1 = PseudoId(4);
        func.add_pseudo(Pseudo::val(val1, 1));

        // Pseudo for switch value (simulated opcode)
        let opcode_sym = PseudoId(5);
        func.add_pseudo(Pseudo::sym(opcode_sym, "opcode".to_string()));
        func.add_local("opcode", opcode_sym, int_id, Some(BasicBlockId(0)), None);

        // Reg pseudos for loads
        let load_result = PseudoId(6);
        func.add_pseudo(Pseudo::reg(load_result, 0));
        let load_x_done = PseudoId(7);
        func.add_pseudo(Pseudo::reg(load_x_done, 1));

        // entry(0): x = 0; opcode = 0; goto dispatch
        let mut entry = BasicBlock::new(BasicBlockId(0));
        entry.children = (vec![BasicBlockId(1)]).into();
        entry.add_insn(Instruction::new(Opcode::Entry));
        entry.add_insn(Instruction::store(val0, x_sym, 0, int_id, Bits::new(32)));
        entry.add_insn(Instruction::store(
            val0,
            opcode_sym,
            0,
            int_id,
            Bits::new(32),
        ));
        entry.add_insn(Instruction::br(BasicBlockId(1)));

        // dispatch(1): load opcode; switch(opcode) { 0->handler0, 1->handler1, default->done }
        let mut dispatch = BasicBlock::new(BasicBlockId(1));
        dispatch.parents = (vec![BasicBlockId(0), BasicBlockId(2)]).into(); // entry + handler0 back-edge
        dispatch.children = (vec![BasicBlockId(2), BasicBlockId(3), BasicBlockId(4)]).into();
        dispatch.add_insn(Instruction::load(
            load_result,
            opcode_sym,
            0,
            int_id,
            Bits::new(32),
        ));
        dispatch.add_insn(Instruction::switch_insn(
            load_result,
            vec![
                (0, 0, BasicBlockId(2)), // case 0 -> handler0
                (1, 1, BasicBlockId(3)), // case 1 -> handler1
            ],
            Some(BasicBlockId(4)), // default -> done
            Bits::new(32),
        ));

        // handler0(2): x = 10; opcode = 1; goto dispatch (back-edge)
        let mut handler0 = BasicBlock::new(BasicBlockId(2));
        handler0.parents = (vec![BasicBlockId(1)]).into();
        handler0.children = (vec![BasicBlockId(1)]).into(); // back-edge to dispatch
        handler0.add_insn(Instruction::store(val10, x_sym, 0, int_id, Bits::new(32)));
        handler0.add_insn(Instruction::store(
            val1,
            opcode_sym,
            0,
            int_id,
            Bits::new(32),
        ));
        handler0.add_insn(Instruction::br(BasicBlockId(1)));

        // handler1(3): x = 20; goto done
        let mut handler1 = BasicBlock::new(BasicBlockId(3));
        handler1.parents = (vec![BasicBlockId(1)]).into();
        handler1.children = (vec![BasicBlockId(4)]).into();
        handler1.add_insn(Instruction::store(val20, x_sym, 0, int_id, Bits::new(32)));
        handler1.add_insn(Instruction::br(BasicBlockId(4)));

        // done(4): return x
        let mut done = BasicBlock::new(BasicBlockId(4));
        done.parents = (vec![BasicBlockId(1), BasicBlockId(3)]).into();
        done.add_insn(Instruction::load(
            load_x_done,
            x_sym,
            0,
            int_id,
            Bits::new(32),
        ));
        done.add_insn(Instruction::ret(Some(load_x_done)));

        func.entry = BasicBlockId(0);
        func.blocks = vec![entry, dispatch, handler0, handler1, done];
        func.rebuild_block_idx();
        func
    }

    #[test]
    fn test_goto_dispatch_phi_insertion() {
        // In a goto-dispatch CFG, variable 'x' is:
        //   - defined in entry(0), handler0(2), handler1(3)
        //   - read in done(4)
        //   - the dispatch(1) block is a merge point on the back-edge from handler0
        //
        // The IDF of def_blocks {0, 2, 3} should include dispatch(1) and done(4).
        let types = TypeTable::new(&Target::host());
        let mut func = make_goto_dispatch_cfg(&types);

        let phis = convert(&mut func, &types, false);

        // dispatch(1) must have a phi for 'x' because it's a merge point
        // where the value of x from entry (x=0) meets the value from handler0 (x=10)
        let dispatch_has_phi_x = phi_of(&func, &phis, BasicBlockId(1), "x").is_some();
        assert!(
            dispatch_has_phi_x,
            "dispatch block (bb1) must have a phi node for 'x' - \
             this is the goto-dispatch pattern regression"
        );

        // done(4) should also have a phi for 'x' because it merges values
        // from dispatch(1) (default case) and handler1(3)
        let done_has_phi_x = phi_of(&func, &phis, BasicBlockId(4), "x").is_some();
        assert!(
            done_has_phi_x,
            "done block (bb4) must have a phi node for 'x'"
        );

        // Verify the phi in dispatch has the correct predecessors (entry and handler0)
        let phi_insn = phi_of(&func, &phis, BasicBlockId(1), "x").unwrap();
        assert_eq!(phi_insn.op, Opcode::Phi);
        assert_eq!(
            phi_insn.phi_list().len(),
            2,
            "dispatch phi for 'x' should have 2 operands (from entry and handler0)"
        );

        // Check predecessor block IDs in the phi_list
        let phi_preds: Vec<BasicBlockId> = phi_insn.phi_list().iter().map(|(bb, _)| *bb).collect();
        assert!(
            phi_preds.contains(&BasicBlockId(0)),
            "dispatch phi should have entry(0) as predecessor"
        );
        assert!(
            phi_preds.contains(&BasicBlockId(2)),
            "dispatch phi should have handler0(2) as predecessor"
        );
    }

    #[test]
    fn test_goto_dispatch_loads_replaced() {
        // Verify that after SSA conversion, loads of 'x' are replaced
        // with SSA values (Copy instructions), not left as memory loads.
        let types = TypeTable::new(&Target::host());
        let mut func = make_goto_dispatch_cfg(&types);

        ssa_convert(&mut func, &types);

        // The load of x in done(4) should have been converted to a Copy
        let done = func.get_block(BasicBlockId(4)).unwrap();
        let has_load = done.insns.iter().any(|i| i.op == Opcode::Load);
        assert!(
            !has_load,
            "done block should not have any Load instructions after SSA conversion \
             (they should be converted to Copy)"
        );

        let has_copy = done.insns.iter().any(|i| i.op == Opcode::Copy);
        assert!(
            has_copy,
            "done block should have a Copy instruction (the promoted load of x)"
        );
    }

    // PhiSource tests: verify SSA conversion emits PhiSource instructions

    #[test]
    fn test_phisource_in_predecessors() {
        // After SSA conversion, predecessor blocks should have PhiSource instructions
        let types = TypeTable::new(&Target::host());
        let mut func = make_simple_if_cfg(&types);

        let phis = convert(&mut func, &types, false);

        // merge(3) has phi for 'x' with predecessors then(1) and else(2)
        let phi_insn = phi_of(&func, &phis, BasicBlockId(3), "x").expect("a phi for x");
        assert_eq!(phi_insn.op, Opcode::Phi);

        // Check that predecessor blocks have PhiSource instructions
        let then_bb = func.get_block(BasicBlockId(1)).unwrap();
        let then_has_phisrc = then_bb.insns.iter().any(|i| i.op == Opcode::PhiSource);
        assert!(
            then_has_phisrc,
            "then block should have PhiSource instruction"
        );

        // else(2) should also have PhiSource (for the reaching def from entry)
        let else_bb = func.get_block(BasicBlockId(2)).unwrap();
        let else_has_phisrc = else_bb.insns.iter().any(|i| i.op == Opcode::PhiSource);
        assert!(
            else_has_phisrc,
            "else block should have PhiSource instruction"
        );
    }

    #[test]
    fn test_phisource_has_backpointer() {
        // Each PhiSource should have a back-pointer to its owning Phi
        let types = TypeTable::new(&Target::host());
        let mut func = make_simple_if_cfg(&types);

        let phis = convert(&mut func, &types, false);

        let phi_target = phi_of(&func, &phis, BasicBlockId(3), "x")
            .unwrap()
            .target()
            .unwrap();

        // Find PhiSource instructions in predecessor blocks
        for bb in &func.blocks {
            for insn in &bb.insns {
                if insn.op == Opcode::PhiSource {
                    let (phi_bb, phi_pseudo) = insn
                        .phi_source_dest()
                        .expect("PhiSource must have a back-pointer");
                    // Back-pointer should reference the merge block's phi
                    assert_eq!(phi_bb, BasicBlockId(3));
                    assert_eq!(phi_pseudo, phi_target);
                }
            }
        }
    }

    #[test]
    fn test_phisource_targets_match_phi_list() {
        // The phi_list entries on the Phi should reference PhiSource targets
        let types = TypeTable::new(&Target::host());
        let mut func = make_goto_dispatch_cfg(&types);

        let phis = convert(&mut func, &types, false);

        let phi_insn =
            phi_of(&func, &phis, BasicBlockId(1), "x").expect("dispatch has a phi for x");
        for (pred_bb, phisrc_pseudo) in phi_insn.phi_list() {
            // Find the PhiSource instruction in the predecessor block
            let pred = func.get_block(*pred_bb).unwrap();
            let phisrc = pred
                .insns
                .iter()
                .find(|i| i.op == Opcode::PhiSource && i.target() == Some(*phisrc_pseudo));
            assert!(
                phisrc.is_some(),
                "PhiSource for pseudo {:?} not found in predecessor block {:?}",
                phisrc_pseudo,
                pred_bb
            );
        }
    }

    #[test]
    fn test_goto_dispatch_phisource_instructions() {
        // Verify PhiSource instructions exist in predecessor blocks of the dispatch phi
        let types = TypeTable::new(&Target::host());
        let mut func = make_goto_dispatch_cfg(&types);

        ssa_convert(&mut func, &types);

        // entry(0) should have PhiSource before its terminator
        let entry = func.get_block(BasicBlockId(0)).unwrap();
        let entry_phisrcs: Vec<_> = entry
            .insns
            .iter()
            .filter(|i| i.op == Opcode::PhiSource)
            .collect();
        assert!(
            !entry_phisrcs.is_empty(),
            "entry block should have PhiSource instructions"
        );

        // handler0(2) should have PhiSource for the back-edge
        let handler0 = func.get_block(BasicBlockId(2)).unwrap();
        let handler0_phisrcs: Vec<_> = handler0
            .insns
            .iter()
            .filter(|i| i.op == Opcode::PhiSource)
            .collect();
        assert!(
            !handler0_phisrcs.is_empty(),
            "handler0 block should have PhiSource instructions"
        );
    }

    // Single-block promotion
    //
    // `ssa_convert` used to decline any variable whose uses all sat in one
    // block, which left every scalar in straight-line code in memory. These
    // cover the promotion and the four guards that make it safe.

    /// `int x = 1; int y = x; return y;` -- one block, no phi needed.
    fn make_straight_line_cfg(types: &TypeTable) -> Function {
        let int_id = types.int_id;
        let mut func = Function::new("test", int_id);
        func.next_pseudo = FIXTURE_NEXT_PSEUDO;

        let x_sym = PseudoId(0);
        func.add_pseudo(Pseudo::sym(x_sym, "x".to_string()));
        func.add_local("x", x_sym, int_id, Some(BasicBlockId(0)), None);

        let val1 = PseudoId(1);
        func.add_pseudo(Pseudo::val(val1, 1));
        let loaded = PseudoId(2);
        func.add_pseudo(Pseudo::reg(loaded, 0));

        let mut entry = BasicBlock::new(BasicBlockId(0));
        entry.add_insn(Instruction::new(Opcode::Entry));
        entry.add_insn(Instruction::store(val1, x_sym, 0, int_id, Bits::new(32)));
        entry.add_insn(Instruction::load(loaded, x_sym, 0, int_id, Bits::new(32)));
        entry.add_insn(Instruction::ret(Some(loaded)));

        func.entry = BasicBlockId(0);
        func.blocks = vec![entry];
        func.rebuild_block_idx();
        func
    }

    #[test]
    fn test_single_block_local_is_promoted() {
        let types = TypeTable::new(&Target::host());
        let mut func = make_straight_line_cfg(&types);
        ssa_convert(&mut func, &types);

        let entry = func.get_block(BasicBlockId(0)).unwrap();
        assert!(
            entry.insns.iter().all(|i| i.op != Opcode::Load),
            "the load should have become a copy: {:?}",
            entry.insns.iter().map(|i| i.op).collect::<Vec<_>>()
        );
        assert!(
            entry.insns.iter().all(|i| i.op != Opcode::Store),
            "the store should have been killed"
        );
        // No phi is needed, and none should be paid for.
        assert!(
            entry.insns.iter().all(|i| i.op != Opcode::Phi),
            "a straight-line block needs no phi"
        );

        // The copy must carry the stored value, not an undef.
        let copy = entry.insns.iter().find(|i| i.op == Opcode::Copy).unwrap();
        assert_eq!(copy.src, vec![PseudoId(1)]);
    }

    /// The same local is left in memory in a function that receives a
    /// non-local goto: the `__builtin_longjmp` edges into it are not in the
    /// CFG, so only memory carries a store made before the jumping call to
    /// the receiver.
    #[test]
    fn test_local_stays_in_memory_under_builtin_setjmp() {
        let types = TypeTable::new(&Target::host());
        let mut func = make_straight_line_cfg(&types);
        func.blocks[0]
            .insns
            .insert(1, Instruction::new(Opcode::Setjmp));
        ssa_convert(&mut func, &types);
        let ops: Vec<Opcode> = func.blocks[0].insns.iter().map(|i| i.op).collect();
        assert!(ops.contains(&Opcode::Store), "store was promoted: {ops:?}");
        assert!(ops.contains(&Opcode::Load), "load was promoted: {ops:?}");
    }

    #[test]
    fn test_promoted_single_block_local_loses_its_stack_slot() {
        let types = TypeTable::new(&Target::host());
        let mut func = make_straight_line_cfg(&types);
        ssa_convert(&mut func, &types);
        crate::ir::prune_locals::prune_locals(&mut func);

        assert!(
            func.get_local("x").is_none(),
            "a promoted local must leave func.locals so no slot is allocated"
        );
        // The orphaned Sym pseudo goes too: the inliner treats a Sym that is
        // not in the callee's locals as a global.
        assert!(
            func.get_pseudo(PseudoId(0)).is_none(),
            "the promoted local's Sym pseudo must be pruned"
        );
    }

    /// A `_Complex` local is written as two halves at offsets 0 and 8 and
    /// read back by one 128-bit load at offset 0. Promoting it would forward
    /// the last store -- the imaginary half -- into that load.
    #[test]
    fn test_split_width_access_is_not_promoted() {
        let types = TypeTable::new(&Target::host());
        let int_id = types.int_id;
        let mut func = Function::new("test", int_id);
        func.next_pseudo = FIXTURE_NEXT_PSEUDO;

        let z_sym = PseudoId(0);
        func.add_pseudo(Pseudo::sym(z_sym, "z".to_string()));
        // Declared 64 bits wide, but accessed at 32 and at an offset.
        let wide = types.long_id;
        func.add_local("z", z_sym, wide, Some(BasicBlockId(0)), None);

        let lo = PseudoId(1);
        func.add_pseudo(Pseudo::val(lo, 3));
        let hi = PseudoId(2);
        func.add_pseudo(Pseudo::val(hi, 0));
        let out = PseudoId(3);
        func.add_pseudo(Pseudo::reg(out, 0));

        let mut entry = BasicBlock::new(BasicBlockId(0));
        entry.add_insn(Instruction::new(Opcode::Entry));
        entry.add_insn(Instruction::store(lo, z_sym, 0, int_id, Bits::new(32)));
        entry.add_insn(Instruction::store(hi, z_sym, 8, int_id, Bits::new(32)));
        entry.add_insn(Instruction::load(out, z_sym, 0, wide, Bits::new(64)));
        entry.add_insn(Instruction::ret(Some(out)));
        func.entry = BasicBlockId(0);
        func.blocks = vec![entry];
        func.rebuild_block_idx();

        assert!(
            !analyze_variables(&func, &types, false).contains_key("z"),
            "a variable accessed at a width other than its own must not promote"
        );

        ssa_convert(&mut func, &types);
        let entry = func.get_block(BasicBlockId(0)).unwrap();
        assert_eq!(
            entry.insns.iter().filter(|i| i.op == Opcode::Store).count(),
            2,
            "neither half-store may be killed"
        );
        assert!(
            entry.insns.iter().any(|i| i.op == Opcode::Load),
            "the wide load must still read memory"
        );
    }

    /// The use scan used to recognize only Store/Load/SymAddr and ignore
    /// every other opcode, so a symbol handed to something else was neither
    /// a use nor an escape -- and its store could be deleted underneath it.
    #[test]
    fn test_symbol_reaching_an_unmodelled_opcode_is_an_escape() {
        let types = TypeTable::new(&Target::host());
        let int_id = types.int_id;
        let mut func = Function::new("test", int_id);
        func.next_pseudo = FIXTURE_NEXT_PSEUDO;

        let x_sym = PseudoId(0);
        func.add_pseudo(Pseudo::sym(x_sym, "x".to_string()));
        func.add_local("x", x_sym, int_id, Some(BasicBlockId(0)), None);
        let val1 = PseudoId(1);
        func.add_pseudo(Pseudo::val(val1, 1));
        let ret = PseudoId(2);
        func.add_pseudo(Pseudo::reg(ret, 0));

        let mut entry = BasicBlock::new(BasicBlockId(0));
        entry.add_insn(Instruction::new(Opcode::Entry));
        entry.add_insn(Instruction::store(val1, x_sym, 0, int_id, Bits::new(32)));
        // A call taking the symbol directly as an argument.
        let mut call = Instruction::new(Opcode::Call);
        call.set_target(Some(ret));
        call.src = (vec![x_sym]).into();
        call.extra_mut().func_name = Some("g".to_string());
        entry.add_insn(call);
        entry.add_insn(Instruction::ret(Some(ret)));
        func.entry = BasicBlockId(0);
        func.blocks = vec![entry];
        func.rebuild_block_idx();

        assert!(
            !analyze_variables(&func, &types, false).contains_key("x"),
            "a symbol reaching an unmodelled opcode must count as address-taken"
        );
    }

    /// All locals are judged in one pass, and one variable's escape or
    /// partial access must not leak into another's verdict: `a` escapes into
    /// a call that also stores `b`'s value, `c` has its address stored into
    /// `b`, and only `b` is promotable. Its two stores in one block count as
    /// one defining block.
    #[test]
    fn test_locals_are_judged_independently_in_one_pass() {
        let types = TypeTable::new(&Target::host());
        let int_id = types.int_id;
        let ptr_id = types.void_ptr_id;
        let mut func = Function::new("test", int_id);
        func.next_pseudo = FIXTURE_NEXT_PSEUDO;

        let (a, b, c) = (PseudoId(0), PseudoId(1), PseudoId(2));
        for (id, name, typ) in [(a, "a", int_id), (b, "b", ptr_id), (c, "c", int_id)] {
            func.add_pseudo(Pseudo::sym(id, name.to_string()));
            func.add_local(name, id, typ, Some(BasicBlockId(0)), None);
        }
        let one = PseudoId(3);
        func.add_pseudo(Pseudo::val(one, 1));
        let ret = PseudoId(4);
        func.add_pseudo(Pseudo::reg(ret, 0));

        let mut entry = BasicBlock::new(BasicBlockId(0));
        entry.add_insn(Instruction::new(Opcode::Entry));
        entry.add_insn(Instruction::store(one, a, 0, int_id, Bits::new(32)));
        entry.add_insn(Instruction::store(c, b, 0, ptr_id, Bits::new(64)));
        entry.add_insn(Instruction::store(one, b, 0, ptr_id, Bits::new(64)));
        let mut call = Instruction::new(Opcode::Call);
        call.set_target(Some(ret));
        call.src = (vec![a]).into();
        call.extra_mut().func_name = Some("g".to_string());
        entry.add_insn(call);
        entry.add_insn(Instruction::ret(Some(ret)));
        func.entry = BasicBlockId(0);
        func.blocks = vec![entry];
        func.rebuild_block_idx();

        let analyzed = analyze_variables(&func, &types, false);
        assert!(!analyzed.contains_key("a"), "a escapes into the call");
        assert!(!analyzed.contains_key("c"), "c's address is stored into b");
        let b_info = analyzed.get("b").expect("b is promotable");
        assert_eq!(b_info.store_count, 2);
        assert_eq!(b_info.def_blocks, vec![BasicBlockId(0)]);
    }

    /// A parameter is registered under its bare name; a global reached
    /// through a block-scoped `extern` gets its own pseudo with the *same*
    /// name. Renaming on the name alone would capture the global's store.
    #[test]
    fn test_same_named_global_is_not_captured() {
        let types = TypeTable::new(&Target::host());
        let int_id = types.int_id;
        let mut func = Function::new("test", int_id);
        func.next_pseudo = FIXTURE_NEXT_PSEUDO;

        let local_sym = PseudoId(0);
        func.add_pseudo(Pseudo::sym(local_sym, "v".to_string()));
        func.add_local("v", local_sym, int_id, Some(BasicBlockId(0)), None);

        // A distinct pseudo, same name: the global.
        let global_sym = PseudoId(1);
        func.add_pseudo(Pseudo::sym(global_sym, "v".to_string()));

        let one = PseudoId(2);
        func.add_pseudo(Pseudo::val(one, 1));
        let two = PseudoId(3);
        func.add_pseudo(Pseudo::val(two, 2));
        let out = PseudoId(4);
        func.add_pseudo(Pseudo::reg(out, 0));

        let mut entry = BasicBlock::new(BasicBlockId(0));
        entry.add_insn(Instruction::new(Opcode::Entry));
        entry.add_insn(Instruction::store(one, local_sym, 0, int_id, Bits::new(32)));
        entry.add_insn(Instruction::store(
            two,
            global_sym,
            0,
            int_id,
            Bits::new(32),
        ));
        entry.add_insn(Instruction::load(out, local_sym, 0, int_id, Bits::new(32)));
        entry.add_insn(Instruction::ret(Some(out)));
        func.entry = BasicBlockId(0);
        func.blocks = vec![entry];
        func.rebuild_block_idx();

        ssa_convert(&mut func, &types);

        let entry = func.get_block(BasicBlockId(0)).unwrap();
        // The global's store must survive untouched.
        let global_stores = entry
            .insns
            .iter()
            .filter(|i| i.op == Opcode::Store && i.src.first() == Some(&global_sym))
            .count();
        assert_eq!(global_stores, 1, "the global's store must not be killed");

        // And the local must read back 1, not the global's 2.
        let copy = entry.insns.iter().find(|i| i.op == Opcode::Copy).unwrap();
        assert_eq!(
            copy.src,
            vec![one],
            "the load must take the local's value, not the same-named global's"
        );
    }

    /// A local declared inside a loop body has all its uses in one block,
    /// but reading it before writing it reads the previous iteration -- so
    /// the phi at the loop header is not optional.
    #[test]
    fn test_loop_body_local_gets_a_header_phi() {
        let types = TypeTable::new(&Target::host());
        let int_id = types.int_id;
        let mut func = Function::new("test", int_id);
        func.next_pseudo = FIXTURE_NEXT_PSEUDO;

        let t_sym = PseudoId(0);
        func.add_pseudo(Pseudo::sym(t_sym, "t".to_string()));
        func.add_local("t", t_sym, int_id, Some(BasicBlockId(1)), None);
        let cond = PseudoId(1);
        func.add_pseudo(Pseudo::val(cond, 1));
        let loaded = PseudoId(2);
        func.add_pseudo(Pseudo::reg(loaded, 0));
        let stored = PseudoId(3);
        func.add_pseudo(Pseudo::val(stored, 7));

        // entry -> header -> body -> header, header -> exit
        let mut entry = BasicBlock::new(BasicBlockId(0));
        entry.children = (vec![BasicBlockId(1)]).into();
        entry.add_insn(Instruction::new(Opcode::Entry));
        entry.add_insn(Instruction::br(BasicBlockId(1)));

        let mut header = BasicBlock::new(BasicBlockId(1));
        header.parents = (vec![BasicBlockId(0), BasicBlockId(2)]).into();
        header.children = (vec![BasicBlockId(2), BasicBlockId(3)]).into();
        header.add_insn(Instruction::cbr(cond, BasicBlockId(2), BasicBlockId(3)));

        // Body reads t before writing it: the previous iteration's value.
        let mut body = BasicBlock::new(BasicBlockId(2));
        body.parents = (vec![BasicBlockId(1)]).into();
        body.children = (vec![BasicBlockId(1)]).into();
        body.add_insn(Instruction::load(loaded, t_sym, 0, int_id, Bits::new(32)));
        body.add_insn(Instruction::store(stored, t_sym, 0, int_id, Bits::new(32)));
        body.add_insn(Instruction::br(BasicBlockId(1)));

        let mut exit = BasicBlock::new(BasicBlockId(3));
        exit.parents = (vec![BasicBlockId(1)]).into();
        exit.add_insn(Instruction::ret(Some(cond)));

        func.entry = BasicBlockId(0);
        func.blocks = vec![entry, header, body, exit];
        func.rebuild_block_idx();

        ssa_convert(&mut func, &types);

        let header = func.get_block(BasicBlockId(1)).unwrap();
        assert!(
            header.insns.iter().any(|i| i.op == Opcode::Phi),
            "a loop-body local read before written needs a phi at the header"
        );

        // The body's load must resolve to that phi, not to the store that
        // follows it and not to an undef.
        let phi_target = header
            .insns
            .iter()
            .find(|i| i.op == Opcode::Phi)
            .and_then(|i| i.target())
            .unwrap();
        let body = func.get_block(BasicBlockId(2)).unwrap();
        let copy = body.insns.iter().find(|i| i.op == Opcode::Copy).unwrap();
        assert_eq!(
            copy.src,
            vec![phi_target],
            "the read-before-write must take the header phi"
        );
    }

    /// Post-inlining SSA promotion (`IRCORE-5`): a local passed by pointer to
    /// an inlined helper (`static inline void inc(int *p) { (*p)++; }`) stops
    /// escaping after inlining and promotes cleanly to a loop phi in registers.
    #[test]
    fn promote_after_inlining_promotes_non_escaping_inlined_pointer_local() {
        let src = r#"
static inline void inc(int *p) { (*p)++; }
int sum(int n) {
    int x = 0;
    for (int i = 0; i < n; i++) {
        inc(&x);
    }
    return x;
}
"#;
        let target = Target::host();
        let (mut module, types) =
            crate::ir::linearize::test_linearize::linearize_source_with_types(src, &target);
        let opt = crate::opt::Optimization::from_flag("2").unwrap();
        crate::opt::optimize_module(&mut module, &types, opt, &target);
        let f = module.functions.iter().find(|f| f.name == "sum").unwrap();
        let has_mem_ops = f
            .blocks
            .iter()
            .flat_map(|b| &b.insns)
            .any(|i| matches!(i.op, Opcode::Load | Opcode::Store));
        assert!(
            !has_mem_ops,
            "x should be promoted out of memory after inlining inc(&x):\n{}",
            f.display(&types)
        );
    }
}
