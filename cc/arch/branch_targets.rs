//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Where an indirect branch may land, which branch protection marks: x86-64's
// `endbr64` under `-fcf-protection=branch`, aarch64's `bti` under
// `-mbranch-protection=bti`. One rule for both targets, gcc's.
//

use crate::ir::{Function, Module};
use std::collections::HashSet;

/// The indirect-branch target sites of a unit built for branch protection.
///
/// Each backend marks four kinds of place, each of which an indirect branch
/// reaches: the entries this plans ([`Self::entry`]) and the labels it plans
/// ([`Self::label`]); and, whenever the function being emitted is protected
/// ([`Self::active`]), the return of a call that returns twice, an exception
/// landing pad, and the resume point of `__builtin_setjmp`, which the
/// backends find as they emit them.
#[derive(Debug, Default)]
pub struct BranchTargets {
    /// The functions built for branch protection.
    protected: HashSet<String>,
    /// Whether the function being emitted is one ([`Self::enter`]).
    active: bool,
    entries: HashSet<String>,
    labels: HashSet<String>,
}

impl BranchTargets {
    /// Where an indirect branch may land in `module`, as gcc decides: the
    /// entry of every function but a static one only ever called directly --
    /// which gcc knows only when `optimizing`, so at -O0 every function is
    /// one -- and every label whose address is taken. A static function's
    /// address may be taken in code, in an initializer or by an alias; one
    /// that runs from `.init_array` or `.fini_array`, or that `used` keeps
    /// for whoever names it, is reached indirectly too. A function whose type
    /// is `nocf_check` asked for no target marker. Nothing at all in a function
    /// that `protect` does not answer for: on x86-64 the unit's
    /// `-fcf-protection` decides for all, on aarch64 each function's own
    /// branch protection.
    pub fn plan(module: &Module, optimizing: bool, protect: impl Fn(&Function) -> bool) -> Self {
        let protected: HashSet<String> = module
            .functions
            .iter()
            .filter(|f| protect(f))
            .map(|f| f.name.clone())
            .collect();
        if protected.is_empty() {
            return Self::default();
        }
        let statics: HashSet<String> = module
            .functions
            .iter()
            .filter(|f| f.is_static)
            .map(|f| f.name.clone())
            .collect();
        let taken = module.address_taken(&statics);
        let entries = module
            .functions
            .iter()
            .filter(|f| {
                protected.contains(&f.name)
                    && !f.nocf_check
                    && (!optimizing
                        || !f.is_static
                        || taken.contains(&f.name)
                        || f.symbol_attrs.used
                        || f.constructor.is_some()
                        || f.destructor.is_some())
            })
            .map(|f| f.name.clone())
            .collect();
        let labels: HashSet<String> = module
            .functions
            .iter()
            .filter(|f| protected.contains(&f.name))
            .filter(|f| f.takes_label_addr || f.saves_label_in_static)
            .flat_map(|f| f.blocks.iter().map(|bb| bb.id.label_symbol(&f.name)))
            .collect();
        Self {
            protected,
            active: false,
            entries,
            labels: module.referenced_in_output(&labels),
        }
    }

    /// Begin emitting the function `name`.
    pub fn enter(&mut self, name: &str) {
        self.active = self.protected.contains(name);
    }

    /// Whether the function being emitted is built for branch protection.
    pub fn active(&self) -> bool {
        self.active
    }

    /// Whether function `name` starts with an indirect-branch target marker.
    pub fn entry(&self, name: &str) -> bool {
        self.entries.contains(name)
    }

    /// Whether the block labelled `symbol` starts with one.
    pub fn label(&self, symbol: &str) -> bool {
        self.labels.contains(symbol)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::{BasicBlock, BasicBlockId, Initializer, Instruction, Opcode, Pseudo, PseudoId};
    use crate::target::Target;
    use crate::types::TypeTable;

    fn make_fn(name: &str, types: &TypeTable, is_static: bool) -> Function {
        let mut f = Function::new(name, types.void_id);
        f.is_static = is_static;
        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.add_insn(Instruction::new(Opcode::Entry));
        bb.add_insn(Instruction::ret(None));
        f.add_block(bb);
        f.entry = BasicBlockId(0);
        f
    }

    #[test]
    fn unprotected_module_produces_empty_plan() {
        let types = TypeTable::new(&Target::host());
        let mut m = Module::default();
        m.add_function(make_fn("pub_fn", &types, false));
        let mut bt = BranchTargets::plan(&m, false, |_| false);
        bt.enter("pub_fn");
        assert!(!bt.active());
        assert!(!bt.entry("pub_fn"));
    }

    #[test]
    fn unoptimized_marks_all_protected_entries_except_nocf_check() {
        let types = TypeTable::new(&Target::host());
        let mut m = Module::default();
        m.add_function(make_fn("ext_fn", &types, false));
        m.add_function(make_fn("priv_fn", &types, true));
        let mut nocf = make_fn("nocf_fn", &types, false);
        nocf.nocf_check = true;
        m.add_function(nocf);

        let mut bt = BranchTargets::plan(&m, false, |_| true);
        assert!(bt.entry("ext_fn"));
        assert!(bt.entry("priv_fn"), "at -O0 static functions stay marked");
        assert!(!bt.entry("nocf_fn"), "nocf_check suppresses entry marker");
        bt.enter("nocf_fn");
        assert!(bt.active(), "nocf_check still belongs to protected set");
        bt.enter("unknown");
        assert!(!bt.active());
    }

    #[test]
    fn optimized_omits_direct_only_static_but_keeps_indirectly_reachable_statics() {
        let types = TypeTable::new(&Target::host());
        let ptr_t = types.void_ptr_id;
        let mut m = Module::default();
        m.add_function(make_fn("ext_fn", &types, false));
        m.add_function(make_fn("direct_only", &types, true));
        m.add_function(make_fn("taken_in_init", &types, true));
        let mut used_fn = make_fn("used_static", &types, true);
        used_fn.symbol_attrs.used = true;
        m.add_function(used_fn);
        let mut ctor = make_fn("ctor_static", &types, true);
        ctor.constructor = Some(None);
        m.add_function(ctor);
        let mut dtor = make_fn("dtor_static", &types, true);
        dtor.destructor = Some(None);
        m.add_function(dtor);

        m.add_global(
            "fn_table",
            ptr_t,
            Initializer::SymAddr("taken_in_init".to_string()),
        );

        let bt = BranchTargets::plan(&m, true, |_| true);
        assert!(bt.entry("ext_fn"));
        assert!(!bt.entry("direct_only"));
        assert!(bt.entry("taken_in_init"));
        assert!(bt.entry("used_static"));
        assert!(bt.entry("ctor_static"));
        assert!(bt.entry("dtor_static"));
    }

    #[test]
    fn per_function_protect_predicate_isolates_unprotected_functions() {
        let types = TypeTable::new(&Target::host());
        let mut m = Module::default();
        m.add_function(make_fn("prot", &types, false));
        m.add_function(make_fn("unprot", &types, false));

        let mut bt = BranchTargets::plan(&m, true, |f| f.name == "prot");
        assert!(bt.entry("prot"));
        assert!(!bt.entry("unprot"));
        bt.enter("prot");
        assert!(bt.active());
        bt.enter("unprot");
        assert!(!bt.active());
    }

    #[test]
    fn label_targets_include_only_address_taken_blocks() {
        let types = TypeTable::new(&Target::host());
        let mut m = Module::default();
        let mut f = Function::new("dispatch", types.void_id);
        f.takes_label_addr = true;
        let b1_sym = BasicBlockId(1).label_symbol("dispatch");
        let b2_sym = BasicBlockId(2).label_symbol("dispatch");
        f.add_pseudo(Pseudo::sym(PseudoId(1), b1_sym.clone()));

        let mut b0 = BasicBlock::new(BasicBlockId(0));
        b0.add_insn(Instruction::new(Opcode::Entry));
        b0.add_insn(Instruction::sym_addr(
            PseudoId(2),
            PseudoId(1),
            types.void_ptr_id,
        ));
        b0.add_insn(Instruction::ret(None));
        let mut b1 = BasicBlock::new(BasicBlockId(1));
        b1.add_insn(Instruction::ret(None));
        let mut b2 = BasicBlock::new(BasicBlockId(2));
        b2.add_insn(Instruction::ret(None));
        f.add_block(b0);
        f.add_block(b1);
        f.add_block(b2);
        f.entry = BasicBlockId(0);
        m.add_function(f);

        let bt = BranchTargets::plan(&m, true, |_| true);
        assert!(bt.label(&b1_sym), "referenced label block must be marked");
        assert!(
            !bt.label(&b2_sym),
            "unreferenced label block must not be marked"
        );
    }
}
