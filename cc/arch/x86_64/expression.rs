//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// x86-64 Expression Code Generation (Binary and Unary Operations)
//

use super::codegen::X86_64CodeGen;
use super::lir::{GpOperand, MemAddr, ShiftCount, X86Inst};
use super::regalloc::{Loc, Reg};
use crate::arch::codegen::UnaryOp;
use crate::arch::lir::{CondCode, OperandSize};
use crate::ir::{Instruction, Opcode, PseudoId};
use crate::types::{TypeKind, TypeTable};
use crate::units::Bits;

impl X86_64CodeGen {
    pub(super) fn emit_binop(&mut self, insn: &Instruction, types: &TypeTable) {
        let size = insn
            .typ()
            .map_or(insn.size, |t| types.value_bits(t))
            .max(Bits::new(32));
        debug_assert!(
            !insn
                .typ()
                .is_some_and(|t| types.kind(t) == TypeKind::Int128),
            "128-bit {:?} must be lowered by arch::mapping before instruction selection",
            insn.op
        );
        let op_size = OperandSize::from_bits(size);
        let (src1, src2) = match (insn.src.first(), insn.src.get(1)) {
            (Some(&s1), Some(&s2)) => (s1, s2),
            _ => return,
        };
        let target = match insn.target() {
            Some(t) => t,
            None => return,
        };
        let dst_loc = self.get_location(target);
        // Use R10 (reserved scratch register, never allocated) when dst is on stack
        let work_reg = match &dst_loc {
            Loc::Reg(r) => *r,
            _ => Reg::R10,
        };

        if matches!(
            insn.op,
            Opcode::Shl | Opcode::Ror | Opcode::Lsr | Opcode::Asr
        ) {
            let src2_loc = self.get_location(src2);
            match src2_loc {
                Loc::Imm(v) => {
                    // Immediate shift - can use work_reg directly
                    self.emit_move(src1, work_reg, size);
                    // LIR: shift by immediate
                    let shift_count = ShiftCount::Imm(v as u8);
                    match insn.op {
                        Opcode::Shl => self.push_lir(X86Inst::Shl {
                            size: op_size,
                            count: shift_count,
                            dst: work_reg,
                        }),
                        Opcode::Lsr => self.push_lir(X86Inst::Shr {
                            size: op_size,
                            count: shift_count,
                            dst: work_reg,
                        }),
                        Opcode::Ror => self.push_lir(X86Inst::Ror {
                            size: op_size,
                            count: shift_count,
                            dst: work_reg,
                        }),
                        Opcode::Asr => self.push_lir(X86Inst::Sar {
                            size: op_size,
                            count: shift_count,
                            dst: work_reg,
                        }),
                        _ => {}
                    }
                }
                _ => {
                    // Variable shift - shift count goes in Rcx/Cl
                    // IMPORTANT: If work_reg is Rcx, we can't use it for the value
                    // because emit_move(src2, Rcx) will clobber it. Use R10 instead.
                    let shift_reg = if work_reg == Reg::Rcx {
                        Reg::R10
                    } else {
                        work_reg
                    };
                    self.emit_move(src1, shift_reg, size);
                    self.emit_move(src2, Reg::Rcx, Bits::new(8));
                    // LIR: shift by %cl
                    let shift_count = ShiftCount::Cl;
                    match insn.op {
                        Opcode::Shl => self.push_lir(X86Inst::Shl {
                            size: op_size,
                            count: shift_count,
                            dst: shift_reg,
                        }),
                        Opcode::Lsr => self.push_lir(X86Inst::Shr {
                            size: op_size,
                            count: shift_count,
                            dst: shift_reg,
                        }),
                        Opcode::Ror => self.push_lir(X86Inst::Ror {
                            size: op_size,
                            count: shift_count,
                            dst: shift_reg,
                        }),
                        Opcode::Asr => self.push_lir(X86Inst::Sar {
                            size: op_size,
                            count: shift_count,
                            dst: shift_reg,
                        }),
                        _ => {}
                    }
                    // If we used R10, move result back to work_reg (Rcx)
                    if shift_reg != work_reg {
                        self.push_lir(X86Inst::Mov {
                            size: op_size,
                            src: GpOperand::Reg(shift_reg),
                            dst: GpOperand::Reg(work_reg),
                        });
                    }
                }
            }
        } else {
            // Non-shift binary ops: move src1 into work_reg first
            self.emit_move(src1, work_reg, size);
            let src2_loc = self.get_location(src2);
            let src2_gp = self.gp_operand_via(src2, &src2_loc, size, Reg::R11);
            // LIR: binary operation (add, sub, and, or, xor)
            match insn.op {
                Opcode::Add => self.push_lir(X86Inst::Add {
                    size: op_size,
                    src: src2_gp,
                    dst: work_reg,
                }),
                Opcode::Sub => self.push_lir(X86Inst::Sub {
                    size: op_size,
                    src: src2_gp,
                    dst: work_reg,
                }),
                Opcode::And => self.push_lir(X86Inst::And {
                    size: op_size,
                    src: src2_gp,
                    dst: work_reg,
                }),
                Opcode::Or => self.push_lir(X86Inst::Or {
                    size: op_size,
                    src: src2_gp,
                    dst: work_reg,
                }),
                Opcode::Xor => self.push_lir(X86Inst::Xor {
                    size: op_size,
                    src: src2_gp,
                    dst: work_reg,
                }),
                _ => {}
            }
        }
        if !matches!(&dst_loc, Loc::Reg(r) if *r == work_reg) {
            self.emit_move_to_loc(work_reg, &dst_loc, size);
        }
    }

    pub(super) fn emit_unary_op(&mut self, insn: &Instruction, op: UnaryOp, types: &TypeTable) {
        let size = insn
            .typ()
            .map_or(insn.size, |t| types.value_bits(t))
            .max(Bits::new(32));
        let op_size = OperandSize::from_bits(size);
        let src = match insn.src.first() {
            Some(&s) => s,
            None => return,
        };
        let target = match insn.target() {
            Some(t) => t,
            None => return,
        };
        let dst_loc = self.get_location(target);
        let work_reg = match &dst_loc {
            Loc::Reg(r) => *r,
            _ => Reg::R10, // Use scratch register R10
        };
        self.emit_move(src, work_reg, size);
        self.push_lir(match op {
            UnaryOp::Neg => X86Inst::Neg {
                size: op_size,
                dst: work_reg,
            },
            UnaryOp::Not => X86Inst::Not {
                size: op_size,
                dst: work_reg,
            },
        });
        if !matches!(&dst_loc, Loc::Reg(r) if *r == work_reg) {
            self.emit_move_to_loc(work_reg, &dst_loc, size);
        }
    }

    pub(super) fn emit_mul(&mut self, insn: &Instruction, types: &TypeTable) {
        let size = insn
            .typ()
            .map_or(insn.size, |t| types.value_bits(t))
            .max(Bits::new(32));
        // The register allocator declares no fixed-register clobber for a
        // `Mul` (`opcode_constraints`), which holds because this is only
        // ever the two-operand `imul`: a 128-bit product is expanded by the
        // mapping pass, its high half into `UMulHi`.
        debug_assert!(
            size <= Bits::new(64),
            "a {}-bit Mul reached the x86-64 backend unexpanded",
            size.get()
        );
        let op_size = OperandSize::from_bits(size);
        let (src1, src2) = match (insn.src.first(), insn.src.get(1)) {
            (Some(&s1), Some(&s2)) => (s1, s2),
            _ => return,
        };
        let target = match insn.target() {
            Some(t) => t,
            None => return,
        };
        let dst_loc = self.get_location(target);
        let dst_reg = match &dst_loc {
            Loc::Reg(r) => *r,
            _ => Reg::R10, // Use scratch register R10
        };
        if self.base.optimizing {
            if let (Loc::Reg(src), Loc::Imm(k @ (3 | 5 | 9)))
            | (Loc::Imm(k @ (3 | 5 | 9)), Loc::Reg(src)) =
                (self.get_location(src1), self.get_location(src2))
            {
                self.push_lir(X86Inst::ScaleAdd {
                    size: op_size,
                    src,
                    shift: (k - 1).trailing_zeros() as u8,
                    dst: dst_reg,
                });
                self.emit_move_to_loc(dst_reg, &dst_loc, size);
                return;
            }
        }
        self.emit_move(src1, dst_reg, size);
        let src2_loc = self.get_location(src2);

        let src2_gp = self.gp_operand_via(src2, &src2_loc, size, Reg::R11);

        // LIR: 2-operand imul instruction
        self.push_lir(X86Inst::IMul2 {
            size: op_size,
            src: src2_gp,
            dst: dst_reg,
        });
        if !matches!(&dst_loc, Loc::Reg(r) if *r == dst_reg) {
            self.emit_move_to_loc(dst_reg, &dst_loc, size);
        }
    }

    pub(super) fn emit_div(&mut self, insn: &Instruction, types: &TypeTable) {
        let size = insn
            .typ()
            .map_or(insn.size, |t| types.value_bits(t))
            .max(Bits::new(32));
        let op_size = OperandSize::from_bits(size);
        let (src1, src2) = match (insn.src.first(), insn.src.get(1)) {
            (Some(&s1), Some(&s2)) => (s1, s2),
            _ => return,
        };
        let target = match insn.target() {
            Some(t) => t,
            None => return,
        };
        if self.base.optimizing
            && insn.op == Opcode::DivU
            && insn.size.get() == 32
            && size.get() == 32
        {
            if let Loc::Imm(d) = self.get_location(src2) {
                if let Some((m, shift)) = crate::arch::codegen::reciprocal32(d) {
                    let wide = OperandSize::B64;
                    self.emit_move(src1, Reg::R10, size);
                    self.push_lir(X86Inst::Mov {
                        size: op_size,
                        src: GpOperand::Imm(m),
                        dst: GpOperand::Reg(Reg::R11),
                    });
                    self.push_lir(X86Inst::IMul2 {
                        size: wide,
                        src: GpOperand::Reg(Reg::R11),
                        dst: Reg::R10,
                    });
                    self.push_lir(X86Inst::Shr {
                        size: wide,
                        count: ShiftCount::Imm(shift),
                        dst: Reg::R10,
                    });
                    self.emit_move_to_loc(Reg::R10, &self.get_location(target), size);
                    return;
                }
            }
        }

        // IMPORTANT: Check divisor location BEFORE cltd/cqto clobbers RDX!
        // If divisor is in Rax or Rdx, we must save it to R10 first.
        let src2_loc = self.get_location(src2);
        let divisor_reg = match &src2_loc {
            Loc::Reg(r) if *r != Reg::Rax && *r != Reg::Rdx => *r,
            _ => {
                // Divisor is in Rax, Rdx, stack, or immediate - move to R10 first
                // This MUST happen before emit_move(src1, Rax) in case src2 is in Rax
                self.emit_move(src2, Reg::R10, size);
                Reg::R10
            }
        };

        // Now safe to move dividend to Rax
        self.emit_move(src1, Reg::Rax, size);

        // Sign-extend or zero-extend for division (this clobbers RDX)
        match insn.op {
            Opcode::DivS | Opcode::ModS => {
                if size == Bits::new(64) {
                    // LIR: sign-extend RAX to RDX:RAX
                    self.push_lir(X86Inst::Cqto);
                } else {
                    // LIR: sign-extend EAX to EDX:EAX
                    self.push_lir(X86Inst::Cltd);
                }
            }
            Opcode::DivU | Opcode::ModU => {
                // LIR: zero RDX for unsigned division
                self.push_lir(X86Inst::Xor {
                    size: OperandSize::B32,
                    src: GpOperand::Reg(Reg::Rdx),
                    dst: Reg::Rdx,
                });
            }
            _ => {}
        }
        // LIR: division instruction
        match insn.op {
            Opcode::DivS | Opcode::ModS => {
                self.push_lir(X86Inst::IDiv {
                    size: op_size,
                    divisor: GpOperand::Reg(divisor_reg),
                });
            }
            _ => {
                self.push_lir(X86Inst::Div {
                    size: op_size,
                    divisor: GpOperand::Reg(divisor_reg),
                });
            }
        }
        let dst_loc = self.get_location(target);
        let result_reg = match insn.op {
            Opcode::DivS | Opcode::DivU => Reg::Rax,
            Opcode::ModS | Opcode::ModU => Reg::Rdx,
            _ => Reg::Rax,
        };
        self.emit_move_to_loc(result_reg, &dst_loc, size);
    }

    /// Emit only the comparison (`cmp`) for an integer compare instruction,
    /// leaving CPU flags set and returning its `CondCode`. Used both by
    /// [`Self::emit_compare`] and by fused compare+`Cbr` lowering (ISEL-6).
    ///
    /// Uses `work_reg` and `scratch` (only scratch registers when fused) so
    /// no allocatable register is overwritten.
    pub(super) fn emit_compare_flags(
        &mut self,
        insn: &Instruction,
        types: &TypeTable,
        work_reg: Reg,
        scratch: Reg,
    ) -> Option<CondCode> {
        // Compared at the operands' width; the result is an `int`.
        let size = insn
            .operand_type()
            .map_or(insn.operand_width(), |t| types.value_bits(t))
            .max(Bits::new(32));
        let op_size = OperandSize::from_bits(size);
        let (src1, src2) = match (insn.src.first(), insn.src.get(1)) {
            (Some(&s1), Some(&s2)) => (s1, s2),
            _ => return None,
        };

        let cc = match insn.op {
            Opcode::SetEq => CondCode::Eq,
            Opcode::SetNe => CondCode::Ne,
            Opcode::SetLt => CondCode::Slt,
            Opcode::SetLe => CondCode::Sle,
            Opcode::SetGt => CondCode::Sgt,
            Opcode::SetGe => CondCode::Sge,
            Opcode::SetB => CondCode::Ult,
            Opcode::SetBe => CondCode::Ule,
            Opcode::SetA => CondCode::Ugt,
            Opcode::SetAe => CondCode::Uge,
            _ => return None,
        };

        // Only equality consumes just the zero flag. Do not look past
        // another instruction, label, or directive.
        if self.base.optimizing
            && matches!(insn.op, Opcode::SetEq | Opcode::SetNe)
            && insn.operand_width().get() >= 32
        {
            if let (Loc::Reg(r), Loc::Imm(0)) = (self.get_location(src1), self.get_location(src2)) {
                if let Some(
                    X86Inst::Sub { size, dst, .. }
                    | X86Inst::Add { size, dst, .. }
                    | X86Inst::And { size, dst, .. }
                    | X86Inst::Or { size, dst, .. }
                    | X86Inst::Xor { size, dst, .. },
                ) = self.base.lir_buffer.last()
                {
                    if *size == op_size && *dst == r {
                        return Some(cc);
                    }
                }
            }
        }
        // The IR does not say how a narrow operand is extended in its
        // register or slot -- that is the consumer's decision -- so an
        // operand narrower than 32 bits is extended here, the way the
        // comparison reads it: signed for a signed one, zero otherwise.
        let narrow = insn
            .operand_type()
            .map_or(insn.operand_width(), |t| types.value_bits(t));
        if narrow < Bits::new(32) {
            let signed = matches!(
                cc,
                CondCode::Slt | CondCode::Sle | CondCode::Sgt | CondCode::Sge
            );
            let from = OperandSize::from_bits(narrow);
            // The second operand first, into a scratch no pseudo is
            // allocated to: the work register may be the one it is in.
            for (src, reg) in [(src2, scratch), (src1, work_reg)] {
                self.emit_move(src, reg, Bits::new(32));
                let src = GpOperand::Reg(reg);
                let dst_size = OperandSize::B32;
                self.push_lir(if signed {
                    X86Inst::Movsx {
                        src_size: from,
                        dst_size,
                        src,
                        dst: reg,
                    }
                } else {
                    X86Inst::Movzx {
                        src_size: from,
                        dst_size,
                        src,
                        dst: reg,
                    }
                });
            }
            self.push_lir(X86Inst::Cmp {
                size: OperandSize::B32,
                src: GpOperand::Reg(scratch),
                dst: GpOperand::Reg(work_reg),
            });
        } else {
            let src1_loc = self.get_location(src1);
            let cmp_reg = match &src1_loc {
                Loc::Reg(r) => *r,
                _ => {
                    self.emit_move(src1, work_reg, size);
                    work_reg
                }
            };
            let src2_loc = self.get_location(src2);
            let src2_gp = self.gp_operand_via(src2, &src2_loc, size, scratch);
            self.push_lir(X86Inst::Cmp {
                size: op_size,
                src: src2_gp,
                dst: GpOperand::Reg(cmp_reg),
            });
        }
        Some(cc)
    }

    pub(super) fn emit_compare(&mut self, insn: &Instruction, types: &TypeTable) {
        let Some(target) = insn.target() else {
            return;
        };
        let dst_loc = self.get_location(target);
        let work_reg = match &dst_loc {
            Loc::Reg(r) => *r,
            _ => Reg::R11,
        };
        let scratch = if work_reg == Reg::R10 {
            Reg::R11
        } else {
            Reg::R10
        };
        let Some(cc) = self.emit_compare_flags(insn, types, work_reg, scratch) else {
            return;
        };

        // LIR: setCC instruction - use work_reg for the result
        self.push_lir(X86Inst::SetCC { cc, dst: work_reg });
        // LIR: zero extend low byte to 32-bit
        self.push_lir(X86Inst::Movzx {
            src_size: OperandSize::B8,
            dst_size: OperandSize::B32,
            src: GpOperand::Reg(work_reg),
            dst: work_reg,
        });

        // Move to final destination if not already there
        if !matches!(&dst_loc, Loc::Reg(r) if *r == work_reg) {
            self.emit_move_to_loc(work_reg, &dst_loc, Bits::new(32));
        }
    }

    pub(super) fn emit_extend(&mut self, insn: &Instruction, types: &TypeTable) {
        // Handle conversions to/from 128-bit integers
        // Check if target or source is an int128 pseudo
        let target_is_int128 = insn
            .target()
            .is_some_and(|t| self.int128_pseudos.contains(&t));
        let src_is_int128 = insn
            .src
            .first()
            .is_some_and(|s| self.int128_pseudos.contains(s));
        if target_is_int128 || src_is_int128 {
            self.emit_int128_extend(insn);
            return;
        }
        let src = match insn.src.first() {
            Some(&s) => s,
            None => return,
        };
        let target = match insn.target() {
            Some(t) => t,
            None => return,
        };
        let dst_loc = self.get_location(target);
        let dst_reg = match &dst_loc {
            Loc::Reg(r) => *r,
            _ => Reg::R10, // Use scratch register R10
        };
        match insn.op {
            Opcode::Zext => {
                // Load the source value, then ensure zero extension.
                // The source may have been sign-extended by a prior load
                // (e.g., load.8 of a 'char' produces movsbl), so we must
                // mask to the actual source width to get the unsigned value.
                let same_reg = matches!(self.get_location(src), Loc::Reg(r) if r == dst_reg);
                self.emit_move(src, dst_reg, insn.src_size().max(Bits::new(32)));
                if insn.src_size() < Bits::new(32) {
                    // Mask to source width: AND with (1 << src_size) - 1
                    let mask = (1i64 << insn.src_size().get()) - 1;
                    self.push_lir(X86Inst::And {
                        size: OperandSize::B32,
                        src: GpOperand::Imm(mask),
                        dst: dst_reg,
                    });
                } else if insn.src_size() == Bits::new(32) && insn.size > Bits::new(32) && same_reg
                {
                    // `emit_move` elides a same-register move, but a 32-bit
                    // source may hold non-zero upper bits in the 64-bit GP
                    // register. A 32-bit self-move zeroes bits 32..63.
                    self.push_lir(X86Inst::Mov {
                        size: OperandSize::B32,
                        src: GpOperand::Reg(dst_reg),
                        dst: GpOperand::Reg(dst_reg),
                    });
                }
            }
            Opcode::Sext => {
                // Move source at its original size, then sign-extend to the
                // target width (`B32` for 32-bit results so bits 32..63 are
                // zeroed rather than sign-extended; `B64` for 64-bit results).
                self.emit_move(src, dst_reg, insn.src_size().max(Bits::new(32)));
                let dst_op_size = if insn.size <= Bits::new(32) {
                    OperandSize::B32
                } else {
                    OperandSize::B64
                };
                match insn.src_size().get() {
                    8 => {
                        self.push_lir(X86Inst::Movsx {
                            src_size: OperandSize::B8,
                            dst_size: dst_op_size,
                            src: GpOperand::Reg(dst_reg),
                            dst: dst_reg,
                        });
                    }
                    16 => {
                        self.push_lir(X86Inst::Movsx {
                            src_size: OperandSize::B16,
                            dst_size: dst_op_size,
                            src: GpOperand::Reg(dst_reg),
                            dst: dst_reg,
                        });
                    }
                    32 => {
                        // LIR: sign-extend dword to qword
                        self.push_lir(X86Inst::Movsx {
                            src_size: OperandSize::B32,
                            dst_size: OperandSize::B64,
                            src: GpOperand::Reg(dst_reg),
                            dst: dst_reg,
                        });
                    }
                    _ => {}
                }
            }
            Opcode::Trunc => {
                // Move source value to register, then narrow it to the target
                // size, extending by the destination type's own signedness --
                // `movsbl` for a signed type, `movzbl` for an unsigned one --
                // exactly as gcc and clang do. Masking unconditionally is
                // self-consistent, because a consumer re-extends before it
                // uses the value, but an optimized clang callee does not:
                // `int take(signed char)` compiles to a bare `movl %edi, %eax`
                // and reads whatever the caller left above the byte.
                self.emit_move(src, dst_reg, Bits::new(64));
                let signed = insn.typ().is_some_and(|t| !types.is_unsigned(t));
                match insn.size.get() {
                    8 | 16 if signed => {
                        // LIR: sign-extend byte/word to dword
                        self.push_lir(X86Inst::Movsx {
                            src_size: if insn.size == Bits::new(8) {
                                OperandSize::B8
                            } else {
                                OperandSize::B16
                            },
                            dst_size: OperandSize::B32,
                            src: GpOperand::Reg(dst_reg),
                            dst: dst_reg,
                        });
                    }
                    8 => {
                        // LIR: zero-extend byte to dword (masks to 8 bits)
                        self.push_lir(X86Inst::Movzx {
                            src_size: OperandSize::B8,
                            dst_size: OperandSize::B32,
                            src: GpOperand::Reg(dst_reg),
                            dst: dst_reg,
                        });
                    }
                    16 => {
                        // LIR: zero-extend word to dword (masks to 16 bits)
                        self.push_lir(X86Inst::Movzx {
                            src_size: OperandSize::B16,
                            dst_size: OperandSize::B32,
                            src: GpOperand::Reg(dst_reg),
                            dst: dst_reg,
                        });
                    }
                    32 => {
                        // LIR: mov dword to self (32-bit ops zero upper 32 bits)
                        self.push_lir(X86Inst::Mov {
                            size: OperandSize::B32,
                            src: GpOperand::Reg(dst_reg),
                            dst: GpOperand::Reg(dst_reg),
                        });
                    }
                    _ => {}
                }
            }
            _ => {}
        }
        if !matches!(&dst_loc, Loc::Reg(r) if *r == dst_reg) {
            self.emit_move_to_loc(dst_reg, &dst_loc, insn.size);
        }
    }

    // ========================================================================
    // 128-bit Integer (__int128) Operations
    // ========================================================================
    //
    // All __int128 values live on the stack (16 bytes, never in GP registers).
    // Layout: lo 64 bits at offset, hi 64 bits at offset+8 (little-endian).
    // We use R10 and R11 as scratch registers (reserved, never allocated).

    /// Get the stack memory address for the lo half of a 128-bit operand.
    fn int128_lo_mem(&self, loc: &Loc) -> MemAddr {
        match loc {
            Loc::Stack(offset) => self.stack_mem(*offset),
            Loc::IncomingArg(offset) => MemAddr::BaseOffset {
                base: Reg::Rbp,
                offset: *offset,
            },
            _ => panic!("int128 operand must be on stack, got {:?}", loc),
        }
    }

    /// Get the stack memory address for the hi half of a 128-bit operand.
    fn int128_hi_mem(&self, loc: &Loc) -> MemAddr {
        match loc {
            Loc::Stack(offset) => self.stack_mem(*offset - 8),
            Loc::IncomingArg(offset) => MemAddr::BaseOffset {
                base: Reg::Rbp,
                offset: *offset + 8,
            },
            _ => panic!("int128 operand must be on stack, got {:?}", loc),
        }
    }

    /// Load the lo half of a 128-bit operand into a register.
    fn int128_load_lo(&mut self, pseudo: PseudoId, dst: Reg) {
        let loc = self.get_location(pseudo);
        match &loc {
            Loc::Imm(v) => {
                let lo = *v as i64;
                if lo > i32::MAX as i64 || lo < i32::MIN as i64 {
                    self.push_lir(X86Inst::MovAbs { imm: lo, dst });
                } else {
                    self.push_lir(X86Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Imm(lo),
                        dst: GpOperand::Reg(dst),
                    });
                }
            }
            Loc::Stack(_) | Loc::IncomingArg(_) => {
                let mem = self.int128_lo_mem(&loc);
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Mem(mem),
                    dst: GpOperand::Reg(dst),
                });
            }
            Loc::Reg(r) => {
                // After optimization, a 64-bit value feeding Pair64 may be
                // register-allocated. Lo64 of such a value is the register itself.
                if *r != dst {
                    self.push_lir(X86Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Reg(*r),
                        dst: GpOperand::Reg(dst),
                    });
                }
            }
            _ => panic!("int128_load_lo: unexpected loc {:?}", loc),
        }
    }

    /// Load the hi half of a 128-bit operand into a register.
    fn int128_load_hi(&mut self, pseudo: PseudoId, dst: Reg) {
        let loc = self.get_location(pseudo);
        match &loc {
            Loc::Imm(v) => {
                let hi = (*v >> 64) as u64 as i64;
                if hi > i32::MAX as i64 || hi < i32::MIN as i64 {
                    self.push_lir(X86Inst::MovAbs { imm: hi, dst });
                } else {
                    self.push_lir(X86Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Imm(hi),
                        dst: GpOperand::Reg(dst),
                    });
                }
            }
            Loc::Stack(_) | Loc::IncomingArg(_) => {
                let mem = self.int128_hi_mem(&loc);
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Mem(mem),
                    dst: GpOperand::Reg(dst),
                });
            }
            Loc::Reg(_) => {
                // After optimization, a 64-bit value feeding Pair64 may be
                // register-allocated. Hi64 of such a value is always 0.
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Imm(0),
                    dst: GpOperand::Reg(dst),
                });
            }
            _ => panic!("int128_load_hi: unexpected loc {:?}", loc),
        }
    }

    /// Store a register to the lo half of a 128-bit destination.
    fn int128_store_lo(&mut self, src: Reg, dst_loc: &Loc) {
        let mem = self.int128_lo_mem(dst_loc);
        self.push_lir(X86Inst::Mov {
            size: OperandSize::B64,
            src: GpOperand::Reg(src),
            dst: GpOperand::Mem(mem),
        });
    }

    /// Store a register to the hi half of a 128-bit destination.
    fn int128_store_hi(&mut self, src: Reg, dst_loc: &Loc) {
        let mem = self.int128_hi_mem(dst_loc);
        self.push_lir(X86Inst::Mov {
            size: OperandSize::B64,
            src: GpOperand::Reg(src),
            dst: GpOperand::Mem(mem),
        });
    }

    /// Emit 128-bit extend/truncate operations.
    fn emit_int128_extend(&mut self, insn: &Instruction) {
        let src = match insn.src.first() {
            Some(&s) => s,
            None => return,
        };
        let target = match insn.target() {
            Some(t) => t,
            None => return,
        };

        // Truncating FROM 128-bit (insn.src_size == 128)
        // Just load the lo half and truncate
        let dst_loc = self.get_location(target);
        let dst_reg = match &dst_loc {
            Loc::Reg(r) => *r,
            _ => Reg::R10,
        };
        self.int128_load_lo(src, dst_reg);
        // Truncate to target size
        match insn.size.get() {
            8 => {
                self.push_lir(X86Inst::Movzx {
                    src_size: OperandSize::B8,
                    dst_size: OperandSize::B32,
                    src: GpOperand::Reg(dst_reg),
                    dst: dst_reg,
                });
            }
            16 => {
                self.push_lir(X86Inst::Movzx {
                    src_size: OperandSize::B16,
                    dst_size: OperandSize::B32,
                    src: GpOperand::Reg(dst_reg),
                    dst: dst_reg,
                });
            }
            32 => {
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::B32,
                    src: GpOperand::Reg(dst_reg),
                    dst: GpOperand::Reg(dst_reg),
                });
            }
            _ => {} // 64-bit: lo half is the result
        }
        if !matches!(&dst_loc, Loc::Reg(r) if *r == dst_reg) {
            self.emit_move_to_loc(dst_reg, &dst_loc, insn.size);
        }
    }

    // Int128 decomposition ops (Lo64, Hi64, Pair64)

    /// Lo64: extract low 64 bits from 128-bit pseudo.
    /// target(64) = lo64(src(128))
    pub(super) fn emit_lo64(&mut self, insn: &Instruction) {
        let src = insn.src[0];
        let target = insn.target().expect("Lo64 must have target");
        let dst_loc = self.get_location(target);
        let dst_reg = match &dst_loc {
            Loc::Reg(r) => *r,
            _ => Reg::R10,
        };
        self.int128_load_lo(src, dst_reg);
        if !matches!(&dst_loc, Loc::Reg(r) if *r == dst_reg) {
            self.emit_move_to_loc(dst_reg, &dst_loc, Bits::new(64));
        }
    }

    /// Hi64: extract high 64 bits from 128-bit pseudo.
    /// target(64) = hi64(src(128))
    pub(super) fn emit_hi64(&mut self, insn: &Instruction) {
        let src = insn.src[0];
        let target = insn.target().expect("Hi64 must have target");
        let dst_loc = self.get_location(target);
        let dst_reg = match &dst_loc {
            Loc::Reg(r) => *r,
            _ => Reg::R10,
        };
        self.int128_load_hi(src, dst_reg);
        if !matches!(&dst_loc, Loc::Reg(r) if *r == dst_reg) {
            self.emit_move_to_loc(dst_reg, &dst_loc, Bits::new(64));
        }
    }

    /// Pair64: combine two 64-bit pseudos into 128-bit.
    /// target(128) = pair64(lo(64), hi(64))
    pub(super) fn emit_pair64(&mut self, insn: &Instruction) {
        let src_lo = insn.src[0];
        let src_hi = insn.src[1];
        let target = insn.target().expect("Pair64 must have target");
        let dst_loc = self.get_location(target);

        // Store lo half
        self.emit_move(src_lo, Reg::R10, Bits::new(64));
        self.int128_store_lo(Reg::R10, &dst_loc);

        // Store hi half
        self.emit_move(src_hi, Reg::R10, Bits::new(64));
        self.int128_store_hi(Reg::R10, &dst_loc);
    }

    /// UMulHi: upper 64 bits of 64×64 unsigned multiply.
    /// Uses mul instruction which puts result in RDX:RAX.
    pub(super) fn emit_umulhi(&mut self, insn: &Instruction) {
        let target = insn.target().expect("UMulHi must have target");
        // An operand that dies here may sit in RAX (`operand_survives`), and
        // moving the other one into RAX first would destroy it. The product
        // commutes, so the one already in RAX stays there.
        let (src1, src2) = if matches!(self.get_location(insn.src[1]), Loc::Reg(Reg::Rax)) {
            (insn.src[1], insn.src[0])
        } else {
            (insn.src[0], insn.src[1])
        };
        let dst_loc = self.get_location(target);

        // mul uses RAX as implicit first operand, result in RDX:RAX
        self.emit_move(src1, Reg::Rax, Bits::new(64));
        let src2_loc = self.get_location(src2);
        let src2_op = match &src2_loc {
            Loc::Reg(r) => GpOperand::Reg(*r),
            _ => {
                self.emit_move(src2, Reg::R11, Bits::new(64));
                GpOperand::Reg(Reg::R11)
            }
        };

        self.push_lir(X86Inst::Mul1 {
            size: OperandSize::B64,
            src: src2_op,
        });

        // High result is in RDX
        if !matches!(&dst_loc, Loc::Reg(r) if *r == Reg::Rdx) {
            self.emit_move_to_loc(Reg::Rdx, &dst_loc, Bits::new(64));
        }
    }
}
