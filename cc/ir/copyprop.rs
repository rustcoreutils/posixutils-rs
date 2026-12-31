//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Copy propagation: a use of `x` where `x = copy y` becomes a use of `y`.
//
// Promotion out of memory gives every read of a local its own `Copy`, and
// phi elimination, inlining and folding add more; nothing removed them, so
// each became a register-to-register move -- close to half of what a small
// function emitted. This rewrites the uses and leaves the copies, now unused,
// for `dce`.
//
// A copy is followed only when it changes nothing about the value:
//
// * Of the same width as its source's definition, and of the same register
//   class. A *narrowing* copy is not a no-op here, because the backends extend
//   a narrow copy when they perform it (`copy.8` sign- or zero-extends), and
//   they compare at no less than 32 bits. `x = copy.8 y` with `y` a 32-bit
//   value, then `x == 0` at 8 bits: substituting `y` compares all 32 of its
//   bits. So `ConstMap::root`, which follows any copy at least as wide as the
//   use, is the right question for "are these the same value" and the wrong
//   one for "may this operand be replaced".
// * Of a constant, only where the constant reads the same at the copy's
//   width however it is read (`constfold::unambiguous_at`); a float constant
//   is left alone.
//
// Safe in SSA form because every pseudo has one definition, so the copy's
// source holds the same value wherever the copy's result is used -- and the
// critical-edge splitting `lower` does before phi elimination is what keeps
// the copies that elimination introduces from overwriting a value a
// propagated use still needs (see `ir/cfg.rs`).
//

use super::constfold::unambiguous_at;
use super::{Function, Opcode, PseudoId, PseudoKind};
use crate::types::TypeTable;
use crate::units::Bits;
use std::collections::HashMap;

/// What a pseudo's definition produces: its width, and whether it lives in
/// a floating-point register.
#[derive(Clone, Copy, PartialEq, Eq)]
struct Shape {
    width: Bits,
    float: bool,
}

/// Rewrite every use of a no-op copy's result to its source. Returns whether
/// anything changed.
pub fn run(func: &mut Function, types: &TypeTable) -> bool {
    let forward = forwarding(func, types);
    if forward.is_empty() {
        return false;
    }
    let resolve = |mut p: PseudoId| {
        // Bounded by the chain's length: SSA has no copy cycles, but a
        // bound costs nothing and makes that an assumption rather than a hang.
        for _ in 0..=forward.len() {
            match forward.get(&p) {
                Some(&next) => p = next,
                None => break,
            }
        }
        p
    };

    let mut changed = false;
    for bb in &mut func.blocks {
        for insn in &mut bb.insns {
            // An `asm`'s operands name registers by constraint, and a `Phi`
            // names the `PhiSource`s feeding it rather than values.
            if matches!(insn.op, Opcode::Asm | Opcode::Phi | Opcode::Nop) {
                continue;
            }
            insn.for_each_use_mut(|s| {
                let r = resolve(*s);
                if r != *s {
                    *s = r;
                    changed = true;
                }
            });
        }
    }
    changed
}

/// Each copy whose result may be replaced by its source, mapped to that
/// source.
fn forwarding(func: &Function, types: &TypeTable) -> HashMap<PseudoId, PseudoId> {
    let mut shape: HashMap<PseudoId, Shape> = HashMap::new();
    let args = func.arg_types();
    for p in &func.pseudos {
        if let PseudoKind::Arg(n) = p.kind {
            let typ = if args.sret == Some(p.id) {
                Some(types.void_ptr_id)
            } else {
                args.of(n)
            };
            // An aggregate too large to have a value width arrives by
            // address and is no copy's source.
            if let Some((t, width)) = typ.and_then(|t| Some((t, types.checked_value_bits(t)?))) {
                shape.insert(
                    p.id,
                    Shape {
                        width,
                        float: types.is_float(t),
                    },
                );
            }
        }
    }
    for insn in func.blocks.iter().flat_map(|b| &b.insns) {
        if let (Some(t), Some(typ)) = (insn.target(), insn.typ()) {
            shape.insert(
                t,
                Shape {
                    width: insn.size,
                    float: types.is_float(typ),
                },
            );
        }
    }

    let mut forward = HashMap::new();
    for insn in func.blocks.iter().flat_map(|b| &b.insns) {
        if insn.op != Opcode::Copy || insn.src.len() != 1 {
            continue;
        }
        let (Some(target), Some(typ)) = (insn.target(), insn.typ()) else {
            continue;
        };
        // A `Sym` target names storage, and uses of it are addresses, not
        // the value copied in.
        if !func.is_plain_temp(target) {
            continue;
        }
        let src = insn.src[0];
        let copy = Shape {
            width: insn.size,
            float: types.is_float(typ),
        };
        let same = match func.get_pseudo(src).map(|p| &p.kind) {
            Some(PseudoKind::Val(v)) => !copy.float && unambiguous_at(*v, copy.width.get().max(1)),
            Some(PseudoKind::Reg(_) | PseudoKind::Arg(_) | PseudoKind::Phi(_)) | None => {
                shape.get(&src) == Some(&copy)
            }
            _ => false,
        };
        if same {
            forward.insert(target, src);
        }
    }
    forward
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::{BasicBlock, BasicBlockId, Instruction, Pseudo};
    use crate::target::Target;

    fn func_of(insns: Vec<Instruction>, pseudos: Vec<Pseudo>) -> Function {
        let types = TypeTable::new(&Target::host());
        let mut f = Function::new("f", types.int_id);
        for p in pseudos {
            f.add_pseudo(p);
        }
        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.add_insn(Instruction::new(Opcode::Entry));
        for i in insns {
            bb.add_insn(i);
        }
        f.add_block(bb);
        f.entry = BasicBlockId(0);
        f
    }

    /// `%2 = copy.32 %1; %3 = add.32 %2, %2` reads `%1` directly.
    #[test]
    fn copyprop_forwards_an_exact_copy() {
        let types = TypeTable::new(&Target::host());
        let int = types.int_id;
        let mut f = func_of(
            vec![
                Instruction::binop(
                    Opcode::Add,
                    PseudoId(1),
                    PseudoId(0),
                    PseudoId(0),
                    int,
                    Bits::new(32),
                ),
                Instruction::unop(Opcode::Copy, PseudoId(2), PseudoId(1), int, Bits::new(32)),
                Instruction::binop(
                    Opcode::Add,
                    PseudoId(3),
                    PseudoId(2),
                    PseudoId(2),
                    int,
                    Bits::new(32),
                ),
            ],
            (0..4).map(|i| Pseudo::reg(PseudoId(i), i)).collect(),
        );
        assert!(run(&mut f, &types));
        assert_eq!(f.blocks[0].insns[3].src, vec![PseudoId(1), PseudoId(1)]);
        assert!(!run(&mut f, &types), "a second run has nothing left to do");
    }

    /// A narrowing copy is not a no-op: the backends extend it, and a use of
    /// the narrow value must keep reading the extended one.
    #[test]
    fn copyprop_keeps_a_narrowing_copy() {
        let types = TypeTable::new(&Target::host());
        let (int, ch) = (types.int_id, types.char_id);
        let mut f = func_of(
            vec![
                Instruction::binop(
                    Opcode::Add,
                    PseudoId(1),
                    PseudoId(0),
                    PseudoId(0),
                    int,
                    Bits::new(32),
                ),
                Instruction::unop(Opcode::Copy, PseudoId(2), PseudoId(1), ch, Bits::new(8)),
                Instruction::compare(
                    Opcode::SetEq,
                    PseudoId(3),
                    (PseudoId(2), PseudoId(0)),
                    (ch, Bits::new(8)),
                    (int, Bits::new(32)),
                ),
            ],
            (0..4).map(|i| Pseudo::reg(PseudoId(i), i)).collect(),
        );
        assert!(!run(&mut f, &types));
        assert_eq!(f.blocks[0].insns[3].src[0], PseudoId(2));
    }

    /// A copy between register classes is a move between register files.
    #[test]
    fn copyprop_keeps_a_copy_that_changes_register_class() {
        let types = TypeTable::new(&Target::host());
        let (long, dbl) = (types.long_id, types.double_id);
        let mut f = func_of(
            vec![
                Instruction::binop(
                    Opcode::Add,
                    PseudoId(1),
                    PseudoId(0),
                    PseudoId(0),
                    long,
                    Bits::new(64),
                ),
                Instruction::unop(Opcode::Copy, PseudoId(2), PseudoId(1), dbl, Bits::new(64)),
                Instruction::binop(
                    Opcode::FAdd,
                    PseudoId(3),
                    PseudoId(2),
                    PseudoId(2),
                    dbl,
                    Bits::new(64),
                ),
            ],
            (0..4).map(|i| Pseudo::reg(PseudoId(i), i)).collect(),
        );
        assert!(!run(&mut f, &types));
    }

    /// A constant is forwarded where it reads the same at the copy's width,
    /// and not where it would change meaning: 200 in eight bits is -56 or
    /// 200, depending on who reads it.
    #[test]
    fn copyprop_forwards_only_an_unambiguous_constant() {
        let types = TypeTable::new(&Target::host());
        let ch = types.char_id;
        for (v, forwarded) in [(0, true), (100, true), (200, false)] {
            let mut f = func_of(
                vec![
                    Instruction::unop(Opcode::Copy, PseudoId(2), PseudoId(1), ch, Bits::new(8)),
                    Instruction::store(PseudoId(2), PseudoId(0), 0, ch, Bits::new(8)),
                ],
                vec![
                    Pseudo::reg(PseudoId(0), 0),
                    Pseudo::val(PseudoId(1), v),
                    Pseudo::reg(PseudoId(2), 2),
                ],
            );
            assert_eq!(run(&mut f, &types), forwarded, "{v}");
        }
    }

    #[test]
    fn copyprop_resolves_chained_copies_across_all_targets() {
        for target in Target::all_supported() {
            let types = TypeTable::new(&target);
            let int = types.int_id;
            let mut f = func_of(
                vec![
                    Instruction::binop(
                        Opcode::Add,
                        PseudoId(1),
                        PseudoId(0),
                        PseudoId(0),
                        int,
                        Bits::new(32),
                    ),
                    Instruction::unop(Opcode::Copy, PseudoId(2), PseudoId(1), int, Bits::new(32)),
                    Instruction::unop(Opcode::Copy, PseudoId(3), PseudoId(2), int, Bits::new(32)),
                    Instruction::ret(Some(PseudoId(3))),
                ],
                (0..4).map(|i| Pseudo::reg(PseudoId(i), i)).collect(),
            );
            assert!(run(&mut f, &types));
            assert_eq!(f.blocks[0].insns[4].src, vec![PseudoId(1)]);
            assert!(!run(&mut f, &types));
        }
    }

    #[test]
    fn copyprop_does_not_forward_sym_target_copies() {
        let types = TypeTable::new(&Target::host());
        let int = types.int_id;
        let mut f = func_of(
            vec![
                Instruction::binop(
                    Opcode::Add,
                    PseudoId(1),
                    PseudoId(0),
                    PseudoId(0),
                    int,
                    Bits::new(32),
                ),
                Instruction::unop(Opcode::Copy, PseudoId(2), PseudoId(1), int, Bits::new(32)),
                Instruction::ret(Some(PseudoId(2))),
            ],
            vec![
                Pseudo::reg(PseudoId(0), 0),
                Pseudo::reg(PseudoId(1), 1),
                Pseudo::sym(PseudoId(2), "slot.0".into()),
            ],
        );
        assert!(!run(&mut f, &types));
        assert_eq!(f.blocks[0].insns[3].src, vec![PseudoId(2)]);
    }

    #[test]
    fn copyprop_leaves_asm_and_phi_uses_untouched() {
        let types = TypeTable::new(&Target::host());
        let int = types.int_id;
        let mut asm = Instruction::new(Opcode::Asm);
        asm.extra_mut().asm_data = Some(Box::new(crate::ir::AsmData {
            template: String::new(),
            outputs: vec![],
            inputs: vec![crate::ir::AsmConstraint::new(
                PseudoId(2),
                "r",
                crate::target::Arch::X86_64,
                Bits::new(32),
            )],
            clobbers: vec![],
            goto_labels: vec![],
        }));
        let mut phi = Instruction::new(Opcode::Phi);
        phi.set_target(Some(PseudoId(3)));
        phi.phi_list_mut().push((BasicBlockId(0), PseudoId(2)));
        let mut f = func_of(
            vec![
                Instruction::binop(
                    Opcode::Add,
                    PseudoId(1),
                    PseudoId(0),
                    PseudoId(0),
                    int,
                    Bits::new(32),
                ),
                Instruction::unop(Opcode::Copy, PseudoId(2), PseudoId(1), int, Bits::new(32)),
                asm,
                phi,
            ],
            (0..4).map(|i| Pseudo::reg(PseudoId(i), i)).collect(),
        );
        assert!(!run(&mut f, &types));
        assert_eq!(
            f.blocks[0].insns[3]
                .extra()
                .asm_data
                .as_ref()
                .unwrap()
                .inputs[0]
                .pseudo,
            PseudoId(2)
        );
        assert_eq!(f.blocks[0].insns[4].phi_list()[0].1, PseudoId(2));
    }

    #[test]
    fn copyprop_forwards_arg_copy_but_not_float_constant() {
        let types = TypeTable::new(&Target::host());
        let (int, dbl) = (types.int_id, types.double_id);

        // Exact-width copy of PseudoKind::Arg(0) forwards.
        let mut f = Function::new("f", int);
        f.params.push(("a".into(), int));
        f.add_pseudo(Pseudo::arg(PseudoId(0), 0));
        f.add_pseudo(Pseudo::reg(PseudoId(1), 1));
        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.add_insn(Instruction::new(Opcode::Entry));
        bb.add_insn(Instruction::unop(
            Opcode::Copy,
            PseudoId(1),
            PseudoId(0),
            int,
            Bits::new(32),
        ));
        bb.add_insn(Instruction::ret(Some(PseudoId(1))));
        f.add_block(bb);
        f.entry = BasicBlockId(0);
        assert!(run(&mut f, &types));
        assert_eq!(f.blocks[0].insns[2].src, vec![PseudoId(0)]);

        // Float-typed copy of a constant value is NOT forwarded.
        let mut f2 = func_of(
            vec![
                Instruction::unop(Opcode::Copy, PseudoId(2), PseudoId(1), dbl, Bits::new(64)),
                Instruction::ret(Some(PseudoId(2))),
            ],
            vec![
                Pseudo::reg(PseudoId(0), 0),
                Pseudo::val(PseudoId(1), 0),
                Pseudo::reg(PseudoId(2), 2),
            ],
        );
        assert!(!run(&mut f2, &types));
    }
}
