//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// prune_locals — drop stack slots for promoted locals.
//
// Backend regalloc allocates a stack slot per Sym in `func.locals`, so a
// local whose Sym pseudo has no remaining references in the IR is removed
// here. Volatile, atomic and addr-taken locals are protected: their Sym is
// still referenced by a surviving Load/Store or SymAddr, so the retain
// check leaves them in place.

use super::{Function, Opcode, PseudoId};
use std::collections::HashSet;

/// Drop `func.locals` entries whose `Sym` pseudo has no remaining
/// users in the IR. Run after `ssa_convert`, and again once the optimizer
/// has forwarded and deleted the accesses that kept a local alive -- each
/// local dropped is a frame slot the backend never reserves.
pub fn prune_locals(func: &mut Function) {
    let mut referenced: HashSet<PseudoId> = HashSet::new();
    for block in &func.blocks {
        for insn in &block.insns {
            // Every role a pseudo can play, through the one enumeration of
            // them. Scanning `src` alone missed two ways a local's storage is
            // named. A call returning a struct in registers names the
            // receiving `__2reg_N` local's `Sym` as its *target*, and nothing
            // reads it when the result is discarded -- `one();` on its own
            // line. And an inline-asm memory operand names the object's `Sym`
            // in `asm_data` when it is addressed in place. Either way the
            // slot was dropped and the backend stored through an unset
            // register. A `target` that defines a value is never a local's
            // `Sym`, so counting targets costs nothing.
            referenced.extend(insn.mentioned());
        }
    }
    let mut dropped: HashSet<PseudoId> = HashSet::new();
    func.locals.retain(|_, local| {
        let keep = referenced.contains(&local.sym);
        if !keep {
            dropped.insert(local.sym);
        }
        keep
    });

    if dropped.is_empty() {
        return;
    }

    // Drop the orphaned `Sym` pseudos too. Nothing refers to them, but they
    // are still named: the inliner treats a `Sym` that is not in the callee's
    // locals as a *global* and clones it into the caller under its original,
    // unmangled name (`i`, `t`, ...), and `arch/*/regalloc.rs` resolves a
    // `Sym` by looking its name up in `func.locals`. Leaving a promoted
    // local's pseudo behind puts a plausible-looking global in both paths.
    func.pseudos.retain(|p| !dropped.contains(&p.id));
    func.rebuild_pseudo_idx();

    // A parameter the backend prologue fills from registers has nothing in
    // the IR writing it, so nothing reading it means nothing uses it at all:
    // the prologue finds no local and stores nothing, and the inliner must
    // find no copy to make either.
    func.implicit_param_copies
        .retain(|c| !dropped.contains(&c.local_sym));

    // So does the end of its lifetime: a marker names its local out of band,
    // which is why it never kept one alive.
    for insn in func.blocks.iter_mut().flat_map(|b| &mut b.insns) {
        if insn.op == Opcode::LifetimeEnd
            && insn
                .extra()
                .lifetime_of
                .is_some_and(|l| dropped.contains(&l))
        {
            insn.kill();
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::{
        AsmConstraint, AsmData, BasicBlock, BasicBlockId, Instruction, Opcode, Pseudo,
    };
    use crate::target::Target;
    use crate::types::TypeTable;
    use crate::units::Bits;
    use crate::units::ByteSize;

    /// A local named only by an inline-asm memory operand is still storage
    /// the program uses. Dropping it left the operand with no stack slot and
    /// the backend addressing it through an unset register.
    #[test]
    fn a_local_named_only_by_an_asm_operand_is_kept() {
        let types = TypeTable::new(&Target::host());
        let mut func = Function::new("f", types.void_id);
        func.add_pseudo(Pseudo::sym(PseudoId(0), "x.0".into()));
        func.add_local("x.0", PseudoId(0), types.long_id, None, None);

        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.add_insn(Instruction::new(Opcode::Entry));
        let mut asm = Instruction::new(Opcode::Asm);
        asm.extra_mut().asm_data = Some(Box::new(AsmData {
            template: String::new(),
            outputs: vec![AsmConstraint::new(
                PseudoId(0),
                "=m",
                crate::target::Arch::X86_64,
                Bits::new(64),
            )],
            inputs: vec![],
            clobbers: vec![],
            goto_labels: vec![],
        }));
        bb.add_insn(asm);
        bb.add_insn(Instruction::ret(None));
        func.blocks.push(bb);
        func.entry = BasicBlockId(0);

        prune_locals(&mut func);
        assert!(func.locals.contains_key("x.0"));
        assert!(func.get_pseudo(PseudoId(0)).is_some());
    }
    /// A parameter local the prologue fills from registers that nothing in
    /// the IR reads any more is dropped, and its copy record with it: the
    /// record would name a local the function no longer has.
    #[test]
    fn an_unread_register_parameter_local_drops_its_copy_record() {
        let types = TypeTable::new(&Target::host());
        let mut func = Function::new("f", types.void_id);
        for (id, name) in [(0, "z.0"), (1, "w.1")] {
            func.add_pseudo(Pseudo::sym(PseudoId(id), name.into()));
            func.add_local(name, PseudoId(id), types.double_id, None, None);
            func.implicit_param_copies
                .push(crate::ir::ImplicitParamCopy {
                    arg_index: id,
                    local_sym: PseudoId(id),
                    size_bytes: ByteSize::new(16),
                    qword_type: types.long_id,
                    arg_is_address: true,
                });
        }
        func.add_pseudo(Pseudo::reg(PseudoId(2), 2));
        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.add_insn(Instruction::new(Opcode::Entry));
        // Only `w.1` is still read.
        bb.add_insn(Instruction::load(
            PseudoId(2),
            PseudoId(1),
            0,
            types.double_id,
            Bits::new(64),
        ));
        bb.add_insn(Instruction::ret(None));
        func.blocks.push(bb);
        func.entry = BasicBlockId(0);

        prune_locals(&mut func);
        assert!(!func.locals.contains_key("z.0"));
        assert!(func.locals.contains_key("w.1"));
        let kept: Vec<PseudoId> = func
            .implicit_param_copies
            .iter()
            .map(|c| c.local_sym)
            .collect();
        assert_eq!(kept, vec![PseudoId(1)]);
    }
    /// A dropped local takes the markers of its lifetime with it; a kept
    /// one keeps its own.
    #[test]
    fn a_dropped_local_loses_its_lifetime_marker() {
        let types = TypeTable::new(&Target::host());
        let mut func = Function::new("f", types.void_id);
        for (id, name) in [(0, "gone.0"), (1, "kept.1")] {
            func.add_pseudo(Pseudo::sym(PseudoId(id), name.into()));
            func.add_local(name, PseudoId(id), types.int_id, None, None);
        }
        func.add_pseudo(Pseudo::reg(PseudoId(2), 2));
        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.add_insn(Instruction::new(Opcode::Entry));
        bb.add_insn(Instruction::load(
            PseudoId(2),
            PseudoId(1),
            0,
            types.int_id,
            Bits::new(32),
        ));
        bb.add_insn(Instruction::lifetime_end(PseudoId(0)));
        bb.add_insn(Instruction::lifetime_end(PseudoId(1)));
        bb.add_insn(Instruction::ret(None));
        func.blocks.push(bb);
        func.entry = BasicBlockId(0);

        prune_locals(&mut func);
        let ops: Vec<Opcode> = func.blocks[0].insns.iter().map(|i| i.op).collect();
        assert_eq!(ops[2], Opcode::Nop, "the dropped local's marker goes");
        assert_eq!(ops[3], Opcode::LifetimeEnd, "the kept one stays");
    }

    #[test]
    fn unreferenced_local_drops_both_local_and_sym_pseudo_and_rebuilds_index() {
        for target in Target::all_supported() {
            let types = TypeTable::new(&target);
            let mut func = Function::new("f", types.int_id);
            func.add_pseudo(Pseudo::sym(PseudoId(0), "dead.0".into()));
            func.add_local("dead.0", PseudoId(0), types.int_id, None, None);
            func.add_pseudo(Pseudo::sym(PseudoId(1), "live.1".into()));
            func.add_local("live.1", PseudoId(1), types.int_id, None, None);
            func.add_pseudo(Pseudo::reg(PseudoId(2), 2));

            let mut bb = BasicBlock::new(BasicBlockId(0));
            bb.add_insn(Instruction::new(Opcode::Entry));
            bb.add_insn(Instruction::load(
                PseudoId(2),
                PseudoId(1),
                0,
                types.int_id,
                Bits::new(32),
            ));
            bb.add_insn(Instruction::ret(Some(PseudoId(2))));
            func.blocks.push(bb);
            func.entry = BasicBlockId(0);

            prune_locals(&mut func);
            assert!(!func.locals.contains_key("dead.0"));
            assert!(func.get_pseudo(PseudoId(0)).is_none());
            assert!(func.locals.contains_key("live.1"));
            assert!(func.get_pseudo(PseudoId(1)).is_some());
            assert!(func.get_pseudo(PseudoId(2)).is_some());
        }
    }

    #[test]
    fn address_taken_local_via_symaddr_is_kept() {
        let types = TypeTable::new(&Target::host());
        let mut func = Function::new("f", types.void_ptr_id);
        func.add_pseudo(Pseudo::sym(PseudoId(0), "escaped.0".into()));
        func.add_local("escaped.0", PseudoId(0), types.int_id, None, None);
        func.add_pseudo(Pseudo::reg(PseudoId(1), 1));

        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.add_insn(Instruction::new(Opcode::Entry));
        bb.add_insn(Instruction::sym_addr(
            PseudoId(1),
            PseudoId(0),
            types.void_ptr_id,
        ));
        bb.add_insn(Instruction::ret(Some(PseudoId(1))));
        func.blocks.push(bb);
        func.entry = BasicBlockId(0);

        prune_locals(&mut func);
        assert!(func.locals.contains_key("escaped.0"));
        assert!(func.get_pseudo(PseudoId(0)).is_some());
    }

    #[test]
    fn call_target_receiving_struct_return_keeps_its_local() {
        let types = TypeTable::new(&Target::host());
        let mut func = Function::new("f", types.void_id);
        func.add_pseudo(Pseudo::sym(PseudoId(0), "__2reg_0".into()));
        func.add_local("__2reg_0", PseudoId(0), types.long_id, None, None);

        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.add_insn(Instruction::new(Opcode::Entry));
        let mut call = Instruction::new(Opcode::Call);
        call.set_target(Some(PseudoId(0)));
        call.extra_mut().func_name = Some("callee".into());
        bb.add_insn(call);
        bb.add_insn(Instruction::ret(None));
        func.blocks.push(bb);
        func.entry = BasicBlockId(0);

        prune_locals(&mut func);
        assert!(func.locals.contains_key("__2reg_0"));
        assert!(func.get_pseudo(PseudoId(0)).is_some());
    }

    #[test]
    fn multi_block_liveness_keeps_secondary_block_user_and_drops_dead() {
        let types = TypeTable::new(&Target::host());
        let mut func = Function::new("f", types.void_id);
        func.add_pseudo(Pseudo::sym(PseudoId(0), "used_later.0".into()));
        func.add_local("used_later.0", PseudoId(0), types.int_id, None, None);
        func.add_pseudo(Pseudo::sym(PseudoId(1), "never_used.1".into()));
        func.add_local("never_used.1", PseudoId(1), types.int_id, None, None);
        func.add_pseudo(Pseudo::val(PseudoId(2), 42));

        let mut b0 = BasicBlock::new(BasicBlockId(0));
        b0.add_insn(Instruction::new(Opcode::Entry));
        b0.add_insn(Instruction::br(BasicBlockId(1)));
        let mut b1 = BasicBlock::new(BasicBlockId(1));
        let mut st = Instruction::store(PseudoId(2), PseudoId(0), 0, types.int_id, Bits::new(32));
        st.is_volatile = true;
        b1.add_insn(st);
        b1.add_insn(Instruction::ret(None));
        func.blocks.push(b0);
        func.blocks.push(b1);
        func.entry = BasicBlockId(0);

        prune_locals(&mut func);
        assert!(func.locals.contains_key("used_later.0"));
        assert!(!func.locals.contains_key("never_used.1"));
    }
}
