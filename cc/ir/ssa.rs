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
use super::{BasicBlockId, Function, Instruction, Opcode, Pseudo, PseudoId, Site};
use crate::types::{TypeId, TypeTable};
use crate::units::Bits;
use std::collections::HashMap;

const DEFAULT_SSA_RENAME_CAPACITY: usize = 32;
const DEFAULT_SSA_PHI_CAPACITY: usize = 16;

// SSA Conversion State

/// State for SSA conversion
struct SsaConverter<'a> {
    func: &'a mut Function,

    /// The dominator tree of `func`, as of the start of conversion.
    ///
    /// Held here rather than on the blocks so it cannot outlive the CFG it
    /// describes -- see [`DomTree`]. Conversion inserts phis but does not add
    /// or remove blocks or edges, so one snapshot is good for the whole run.
    dom: DomTree,

    /// The dominance frontiers of `func`, from `dom`: computed once, then
    /// read by each variable's iterated-frontier worklist.
    frontiers: DomFrontiers,

    /// Variables marked for renaming, name -> the local's `Sym` pseudo.
    ///
    /// Keyed by name because `phis` and `DefStack` are, but carrying the
    /// pseudo so a use can be matched by identity. A parameter is registered
    /// in `func.locals` under its bare name while a global reached through a
    /// block-scoped `extern` gets its own pseudo with the *same* name, so a
    /// name alone does not identify the variable being renamed.
    to_rename: HashMap<String, PseudoId>,

    /// Each block's inserted phis: variable name -> the phi's index in the
    /// block. Conversion state, not a property of the block: nothing after
    /// conversion asks which variable a phi was for.
    phis: Phis,

    /// Stores to remove after conversion
    dead_stores: Vec<Site>,
}

impl<'a> SsaConverter<'a> {
    fn new(func: &'a mut Function, dom: DomTree) -> Self {
        let frontiers = DomFrontiers::build(func, &dom);
        Self {
            func,
            dom,
            frontiers,
            to_rename: HashMap::with_capacity(DEFAULT_SSA_RENAME_CAPACITY),
            phis: HashMap::new(),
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
            // must go through memory. At `-g -O0` (`keep_user_locals`), keep
            // named user variables and parameters in their stack homes so a
            // debugger can inspect every one of them (CALL-10).
            let debug_pinned = keep_user_locals && !local.synthetic && !name.starts_with('.');
            let promotable =
                !debug_pinned && local.is_ordinary(types) && types.is_scalar(local.typ);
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
            if insn.offset != 0 || insn.size != info.size {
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

/// Insert phi nodes for a variable at its iterated dominance frontier.
fn insert_phi_nodes(converter: &mut SsaConverter, var_name: &str, var_info: &VarInfo) {
    // Compute IDF of definition blocks
    let idf = converter.frontiers.idf(&var_info.def_blocks);

    // Insert phi node at each IDF block.
    for bb_id in idf {
        let target = converter.alloc_phi();

        // Create phi instruction
        let phi = Instruction::phi(target, var_info.typ, var_info.size);

        // Store the variable name for later phi renaming
        // We'll use the phi_list field to store this temporarily
        // (the actual phi sources will be added during renaming)

        // Insert at beginning of block (after any entry instruction and existing phis)
        if let Some(bb) = converter.func.get_block_mut(bb_id) {
            // Find insertion point: after Entry (if present) and after existing phis
            let mut insert_pos = 0;
            for insn in &bb.insns {
                if insn.op == Opcode::Entry || insn.op == Opcode::Phi {
                    insert_pos += 1;
                } else {
                    break;
                }
            }

            bb.insns.insert(insert_pos, phi);

            // The position is stable: phis go in after the existing ones.
            converter
                .phis
                .entry(bb_id)
                .or_default()
                .insert(var_name.to_string(), insert_pos);
        }
    }
}

/// Each block's inserted phis, by the variable each is for.
type Phis = HashMap<BasicBlockId, HashMap<String, usize>>;

// Phase 2: Variable Renaming

/// Definition stack for variable renaming
struct DefStack {
    /// Variable name -> stack of defining pseudos
    stacks: HashMap<String, Vec<PseudoId>>,
    /// Every push, in order, so a block's definitions are undone by
    /// unwinding to where the block began rather than by visiting every
    /// variable's stack once per block.
    pushed: Vec<String>,
}

impl DefStack {
    fn new() -> Self {
        Self {
            stacks: HashMap::with_capacity(DEFAULT_SSA_RENAME_CAPACITY),
            pushed: Vec::new(),
        }
    }

    /// Push a new definition
    fn push(&mut self, var: &str, val: PseudoId) {
        self.stacks.entry(var.to_string()).or_default().push(val);
        self.pushed.push(var.to_string());
    }

    /// Get current definition (from top of stack)
    fn current(&self, var: &str) -> Option<PseudoId> {
        self.stacks.get(var).and_then(|s| s.last().copied())
    }

    /// Where a block's definitions begin, for [`DefStack::unwind`].
    fn mark(&self) -> usize {
        self.pushed.len()
    }

    /// Pop every definition pushed since `mark`.
    fn unwind(&mut self, mark: usize) {
        for var in self.pushed.drain(mark..).rev() {
            if let Some(stack) = self.stacks.get_mut(&var) {
                stack.pop();
            }
        }
    }
}

/// Lookup the current definition of a variable, walking up the dominator tree.
fn lookup_var(
    func: &Function,
    dom: &DomTree,
    phis: &Phis,
    bb_id: BasicBlockId,
    var: &str,
    def_stack: &DefStack,
) -> Option<PseudoId> {
    // First check if there's a definition from processing this block
    if let Some(val) = def_stack.current(var) {
        return Some(val);
    }

    // Walk up dominator tree looking for a phi or store
    let mut current = bb_id;
    while let Some(bb) = func.get_block(current) {
        // Check if there's a phi for this variable in this block
        if let Some(&phi_idx) = phis.get(&bb.id).and_then(|m| m.get(var)) {
            if let Some(phi_insn) = bb.insns.get(phi_idx) {
                return phi_insn.target;
            }
        }

        // Move to immediate dominator
        if let Some(idom) = dom.idom(bb.id) {
            current = idom;
        } else {
            break;
        }
    }

    None
}

/// Rename variables in a single instruction.
fn rename_insn(
    converter: &mut SsaConverter,
    bb_id: BasicBlockId,
    insn_idx: usize,
    def_stack: &mut DefStack,
) {
    let insn = if let Some(bb) = converter.func.get_block(bb_id) {
        bb.insns.get(insn_idx).cloned()
    } else {
        return;
    };

    let insn = match insn {
        Some(i) => i,
        None => return,
    };

    match insn.op {
        Opcode::Store => {
            // Check if this is a store to a promotable variable
            if insn.src.len() >= 2 {
                let addr = insn.src[0];

                // Look up what variable this address corresponds to
                let var_name = converter.func.sym_name_of(addr);

                if let Some(name) = var_name {
                    if converter.to_rename.get(name) == Some(&addr) {
                        // Get the value being stored
                        let val = insn.src[1];

                        // Push as new definition
                        def_stack.push(name, val);

                        // Mark store for removal
                        if let Some(b) = converter.func.block_index(bb_id) {
                            converter.dead_stores.push((b, insn_idx));
                        }
                    }
                }
            }
        }

        Opcode::Load => {
            // Check if this is a load from a promotable variable
            if !insn.src.is_empty() {
                let addr = insn.src[0];

                let var_name = converter.func.sym_name_of(addr);

                if let Some(name) = var_name {
                    if converter.to_rename.get(name) == Some(&addr) {
                        // Get the reaching definition
                        let val = lookup_var(
                            converter.func,
                            &converter.dom,
                            &converter.phis,
                            bb_id,
                            name,
                            def_stack,
                        )
                        .unwrap_or_else(|| converter.undef_pseudo());

                        // Replace load with the value
                        if insn.target.is_some() {
                            if let Some(bb) = converter.func.get_block_mut(bb_id) {
                                if let Some(load_insn) = bb.insns.get_mut(insn_idx) {
                                    // Convert to a copy
                                    load_insn.op = Opcode::Copy;
                                    load_insn.src = vec![val];
                                }
                            }
                        }
                    }
                }
            }
        }

        Opcode::Phi => {
            // Record phi as a definition
            if let Some(target) = insn.target {
                // Find which variable this phi is for.
                if let Some(phis) = converter.phis.get(&bb_id) {
                    for (name, &idx) in phis {
                        if idx == insn_idx {
                            def_stack.push(name, target);
                            break;
                        }
                    }
                }
            }
        }

        _ => {}
    }
}

/// Rename variables in a block and its dominated children.
///
/// The walk is a pre-order over the dominator tree -- a block's instructions,
/// then each dominated child's subtree in order, then the block's definitions
/// are unwound -- kept on an explicit stack rather than the call stack. A
/// function of n sequential `if` statements has a dominator tree n levels
/// deep, and recursing once per level put the compiler's stack, not the
/// program, in charge of how long a function may be.
fn rename_block(converter: &mut SsaConverter, entry: BasicBlockId, def_stack: &mut DefStack) {
    /// A block whose instructions are renamed and whose children are being
    /// visited.
    struct Frame {
        mark: usize,
        children: Vec<BasicBlockId>,
        next: usize,
    }

    fn enter(converter: &mut SsaConverter, bb_id: BasicBlockId, def_stack: &mut DefStack) -> Frame {
        let mark = def_stack.mark();
        let insn_count = converter
            .func
            .get_block(bb_id)
            .map(|bb| bb.insns.len())
            .unwrap_or(0);
        for i in 0..insn_count {
            rename_insn(converter, bb_id, i, def_stack);
        }
        Frame {
            mark,
            children: converter.dom.children(bb_id).to_vec(),
            next: 0,
        }
    }

    let mut stack = vec![enter(converter, entry, def_stack)];
    while let Some(top) = stack.last_mut() {
        if let Some(&child) = top.children.get(top.next) {
            top.next += 1;
            let frame = enter(converter, child, def_stack);
            stack.push(frame);
        } else {
            // Pop definitions made in this block
            let done = stack.pop().expect("the loop saw a frame");
            def_stack.unwind(done.mark);
        }
    }
}

/// Fill in phi operands from predecessor blocks.
/// Creates PhiSource instructions in each predecessor block that feed
/// into the phi nodes, following sparse's OP_PHISOURCE design.
fn fill_phi_operands(converter: &mut SsaConverter) {
    // Collect phi info first. Within each block, sort by variable
    // name so the per-variable order of PhiSource allocation is
    // deterministic across runs — `alloc_phi` and the undef-pseudo
    // path both bump `func.next_pseudo`, and HashMap iteration of
    // the phi table would otherwise vary that ordering.
    let phi_info: Vec<(BasicBlockId, usize, String)> = converter
        .func
        .blocks
        .iter()
        .flat_map(|bb| {
            let mut entries: Vec<(BasicBlockId, usize, String)> = converter
                .phis
                .get(&bb.id)
                .into_iter()
                .flatten()
                .map(|(name, &idx)| (bb.id, idx, name.clone()))
                .collect();
            entries.sort_by(|a, b| a.2.cmp(&b.2));
            entries
        })
        .collect();

    for (bb_id, phi_idx, var_name) in phi_info {
        // Get predecessor blocks
        let preds: Vec<BasicBlockId> = converter
            .func
            .get_block(bb_id)
            .map(|bb| bb.parents.clone())
            .unwrap_or_default();

        // Get phi target and type info
        let (phi_target, phi_typ, phi_size) = {
            let bb = match converter.func.get_block(bb_id) {
                Some(bb) => bb,
                None => continue,
            };
            let phi_insn = match bb.insns.get(phi_idx) {
                Some(insn) => insn,
                None => continue,
            };
            let phi_target = match phi_insn.target {
                Some(t) => t,
                None => continue,
            };
            let phi_typ = match phi_insn.typ {
                Some(t) => t,
                None => continue,
            };
            (phi_target, phi_typ, phi_insn.size)
        };

        // For each predecessor, find the reaching definition and create PhiSource
        for pred_id in preds {
            let sym = match converter.to_rename.get(&var_name) {
                Some(&s) => s,
                None => continue,
            };
            let val = lookup_var_in_pred(
                converter.func,
                &converter.dom,
                &converter.phis,
                pred_id,
                &var_name,
                sym,
            )
            .unwrap_or_else(|| converter.undef_pseudo());

            // Allocate PhiSource target pseudo
            let phisrc_pseudo = converter.alloc_phi();

            // Create PhiSource instruction with back-pointer to owning phi
            let mut phisrc = Instruction::phi_source(phisrc_pseudo, val, phi_typ, phi_size);
            phisrc.phi_list = vec![(bb_id, phi_target)];

            // Insert into predecessor block before terminator
            if let Some(pred_bb) = converter.func.get_block_mut(pred_id) {
                pred_bb.insert_before_terminator(phisrc);
            }

            // Add PhiSource target to phi's phi_list
            if let Some(bb) = converter.func.get_block_mut(bb_id) {
                if let Some(phi_insn) = bb.insns.get_mut(phi_idx) {
                    phi_insn.phi_list.push((pred_id, phisrc_pseudo));
                }
            }
        }
    }
}

/// Find the reaching definition of a variable in a predecessor block.
///
/// For phi operand filling, we need to find the LAST definition of a variable
/// that reaches a predecessor block. This is tricky for back-edges in loops:
///
/// In a loop like:
///   .L1: phi %x = [.L0: %init], [.L2: ???]
///        ... use %x ...
///        %new = %x + 1
///        store %x, %new
///        br .L2
///   .L2: cbr .L1, .L3
///
/// When filling the phi operand from .L2, we need %new (the stored value),
/// not the phi target. So we check stores BEFORE checking phis.
fn lookup_var_in_pred(
    func: &Function,
    dom: &DomTree,
    phis: &Phis,
    bb_id: BasicBlockId,
    var: &str,
    sym: PseudoId,
) -> Option<PseudoId> {
    // Walk up the dominator tree from this predecessor looking for a definition
    let mut current = bb_id;

    loop {
        let bb = func.get_block(current)?;

        // Check for store in this block (walking backwards) FIRST
        // This is important for back-edges: the store happens after the phi
        for insn in bb.insns.iter().rev() {
            // Matched by pseudo identity, not by name: a global reached
            // through a block-scoped `extern` carries the same name as a
            // parameter that shadows it, and its store is not ours.
            if insn.op == Opcode::Store && insn.src.len() >= 2 && insn.src[0] == sym {
                return Some(insn.src[1]);
            }
        }

        // Check for phi in this block (only if no store found)
        if let Some(&phi_idx) = phis.get(&bb.id).and_then(|m| m.get(var)) {
            if let Some(phi_insn) = bb.insns.get(phi_idx) {
                return phi_insn.target;
            }
        }

        // Move to immediate dominator
        current = dom.idom(bb.id)?;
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
    convert(func, types, false);
}

/// Convert a function to SSA form, optionally keeping non-synthetic user
/// locals and parameters in their stack slots (`keep_user_locals` for `-g -O0`).
pub fn ssa_convert_with_options(func: &mut Function, types: &TypeTable, keep_user_locals: bool) {
    convert(func, types, keep_user_locals);
}

/// [`ssa_convert`], handing back the phi each variable got in each block.
fn convert(func: &mut Function, types: &TypeTable, keep_user_locals: bool) -> Phis {
    // A `__builtin_longjmp` comes back to a `__builtin_setjmp` from any call
    // after it, an edge the CFG does not have, and gcc's contract is that
    // the receiver sees what the function stored before that call -- not
    // only `volatile` objects: gcc models the edges, so `a = 1; bar();`
    // with `bar` jumping back reads 1. Promoted to SSA, a local would read
    // its value at the setjmp instead. In memory, every call is a barrier
    // that the store precedes and the receiver's load follows.
    if func.blocks.is_empty() || func.receives_nonlocal_goto() {
        func.form = super::IrForm::Ssa;
        return Phis::new();
    }

    // Phase 0: Build the dominator tree, and from it every block's dominance
    // frontier, once for the function (`SsaConverter::new`). Each variable's
    // iterated frontier is then a worklist over the frontiers of its
    // definition blocks, costing what it reads rather than a walk of the
    // dominator subtree below every definition -- which, in a function of
    // many locals, each in a block scope dominating the rest of the
    // function, was quadratic.
    let dom = domtree_build(func);

    let mut converter = SsaConverter::new(func, dom);

    // Phase 1: Analyze variables and insert phi nodes. Process local
    // names in sorted order so phi pseudo IDs are stable across runs
    // (HashMap iteration order is randomized by RandomState and would
    // otherwise produce non-deterministic IR).
    let mut analyzed = analyze_variables(converter.func, types, keep_user_locals);
    let mut local_names: Vec<String> = analyzed.keys().cloned().collect();
    local_names.sort();

    for var_name in &local_names {
        if let Some(var_info) = analyzed.remove(var_name) {
            // Skip if no stores
            if var_info.store_count == 0 {
                continue;
            }

            // A variable used entirely within one block takes this same path
            // rather than a fast path of its own. For straight-line code the
            // iterated dominance frontier is empty, so `insert_phi_nodes`
            // inserts nothing and `DefStack` alone carries the reaching
            // definition down the block. For a local declared inside a loop
            // body the frontier is *not* empty, and the phi is not optional:
            // reading the variable before writing it reads the previous
            // iteration. A linear single-block rewrite would have to detect
            // that case and decline it; the general algorithm just places the
            // phi at the loop header and is right by construction.

            // Mark for renaming
            let sym = match converter.func.get_local(var_name) {
                Some(local) => local.sym,
                None => continue,
            };
            converter.to_rename.insert(var_name.clone(), sym);

            // Insert phi nodes at IDF
            insert_phi_nodes(&mut converter, var_name, &var_info);
        }
    }

    // Phase 2: Rename variables
    let mut def_stack = DefStack::new();
    let entry = converter.func.entry;
    rename_block(&mut converter, entry, &mut def_stack);

    // Fill in phi operands
    fill_phi_operands(&mut converter);

    // Phase 3: Remove dead stores
    let dead_stores = std::mem::take(&mut converter.dead_stores);
    remove_dead_stores(converter.func, &dead_stores);

    converter.func.form = super::IrForm::Ssa;
    converter.phis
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
        entry.children = vec![BasicBlockId(1), BasicBlockId(2)];
        entry.add_insn(Instruction::new(Opcode::Entry));
        // Store x = 1
        entry.add_insn(Instruction::store(val1, x_sym, 0, int_id, Bits::new(32)));
        // Conditional branch
        entry.add_insn(Instruction::cbr(cond, BasicBlockId(1), BasicBlockId(2)));

        // Then block: x = 2
        let mut then_bb = BasicBlock::new(BasicBlockId(1));
        then_bb.parents = vec![BasicBlockId(0)];
        then_bb.children = vec![BasicBlockId(3)];
        then_bb.add_insn(Instruction::store(val2, x_sym, 0, int_id, Bits::new(32)));
        then_bb.add_insn(Instruction::br(BasicBlockId(3)));

        // Else block: (no assignment)
        let mut else_bb = BasicBlock::new(BasicBlockId(2));
        else_bb.parents = vec![BasicBlockId(0)];
        else_bb.children = vec![BasicBlockId(3)];
        else_bb.add_insn(Instruction::br(BasicBlockId(3)));

        // Merge block: return x
        let mut merge = BasicBlock::new(BasicBlockId(3));
        merge.parents = vec![BasicBlockId(1), BasicBlockId(2)];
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
        entry.children = vec![BasicBlockId(1)];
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
        dispatch.parents = vec![BasicBlockId(0), BasicBlockId(2)]; // entry + handler0 back-edge
        dispatch.children = vec![BasicBlockId(2), BasicBlockId(3), BasicBlockId(4)];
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
        handler0.parents = vec![BasicBlockId(1)];
        handler0.children = vec![BasicBlockId(1)]; // back-edge to dispatch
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
        handler1.parents = vec![BasicBlockId(1)];
        handler1.children = vec![BasicBlockId(4)];
        handler1.add_insn(Instruction::store(val20, x_sym, 0, int_id, Bits::new(32)));
        handler1.add_insn(Instruction::br(BasicBlockId(4)));

        // done(4): return x
        let mut done = BasicBlock::new(BasicBlockId(4));
        done.parents = vec![BasicBlockId(1), BasicBlockId(3)];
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
            phi_insn.phi_list.len(),
            2,
            "dispatch phi for 'x' should have 2 operands (from entry and handler0)"
        );

        // Check predecessor block IDs in the phi_list
        let phi_preds: Vec<BasicBlockId> = phi_insn.phi_list.iter().map(|(bb, _)| *bb).collect();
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
            .target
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
        for (pred_bb, phisrc_pseudo) in &phi_insn.phi_list {
            // Find the PhiSource instruction in the predecessor block
            let pred = func.get_block(*pred_bb).unwrap();
            let phisrc = pred
                .insns
                .iter()
                .find(|i| i.op == Opcode::PhiSource && i.target == Some(*phisrc_pseudo));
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
        crate::ir::mem2reg::mem2reg(&mut func);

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
        call.target = Some(ret);
        call.src = vec![x_sym];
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
        call.target = Some(ret);
        call.src = vec![a];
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
        entry.children = vec![BasicBlockId(1)];
        entry.add_insn(Instruction::new(Opcode::Entry));
        entry.add_insn(Instruction::br(BasicBlockId(1)));

        let mut header = BasicBlock::new(BasicBlockId(1));
        header.parents = vec![BasicBlockId(0), BasicBlockId(2)];
        header.children = vec![BasicBlockId(2), BasicBlockId(3)];
        header.add_insn(Instruction::cbr(cond, BasicBlockId(2), BasicBlockId(3)));

        // Body reads t before writing it: the previous iteration's value.
        let mut body = BasicBlock::new(BasicBlockId(2));
        body.parents = vec![BasicBlockId(1)];
        body.children = vec![BasicBlockId(1)];
        body.add_insn(Instruction::load(loaded, t_sym, 0, int_id, Bits::new(32)));
        body.add_insn(Instruction::store(stored, t_sym, 0, int_id, Bits::new(32)));
        body.add_insn(Instruction::br(BasicBlockId(1)));

        let mut exit = BasicBlock::new(BasicBlockId(3));
        exit.parents = vec![BasicBlockId(1)];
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
            .and_then(|i| i.target)
            .unwrap();
        let body = func.get_block(BasicBlockId(2)).unwrap();
        let copy = body.insns.iter().find(|i| i.op == Opcode::Copy).unwrap();
        assert_eq!(
            copy.src,
            vec![phi_target],
            "the read-before-write must take the header phi"
        );
    }
}
