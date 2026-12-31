//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// AArch64 Expression Code Generation (Binary and Unary Operations)
//

use super::codegen::Aarch64CodeGen;
use super::lir::{Aarch64Inst, GpOperand};
use super::regalloc::{Loc, Reg};
use crate::arch::codegen::UnaryOp;
use crate::arch::lir::{CondCode, OperandSize};
use crate::ir::{Instruction, Opcode, PseudoId};
use crate::types::TypeTable;
use crate::units::Bits;

impl Aarch64CodeGen {
    pub(super) fn emit_binop(&mut self, insn: &Instruction, types: &TypeTable) {
        let size = insn.op_width(types);

        debug_assert!(
            size != Bits::new(128),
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
        let work_reg = match &dst_loc {
            Loc::Reg(r) => *r,
            _ => Reg::X16,
        };

        // AArch64 is a three-address machine: read register operands in place
        // instead of copying into `work_reg` / scratch first (ISEL-6).
        let src1_reg = match self.get_location(src1) {
            Loc::Reg(r) => r,
            _ => {
                self.emit_move(src1, Reg::X9, size);
                Reg::X9
            }
        };

        // Delegate add/sub/logical immediate encoding to `legalize` (ISEL-9);
        // shifts require an immediate strictly below the operand width.
        let src2_loc = self.get_location(src2);
        let src2_operand = match &src2_loc {
            Loc::Reg(r) => GpOperand::Reg(*r),
            Loc::Imm(v) if immediate_fits(insn.op, *v, size) => {
                let imm = if size <= Bits::new(32) && matches!(insn.op, Opcode::Add | Opcode::Sub) {
                    *v as i32 as i64
                } else {
                    *v as i64
                };
                GpOperand::Imm(imm)
            }
            _ => {
                self.emit_move(src2, Reg::X10, size);
                GpOperand::Reg(Reg::X10)
            }
        };

        // Emit the appropriate LIR instruction
        match insn.op {
            Opcode::Add => self.push_lir(Aarch64Inst::Add {
                size: op_size,
                src1: src1_reg,
                src2: src2_operand,
                dst: work_reg,
            }),
            Opcode::Sub => self.push_lir(Aarch64Inst::Sub {
                size: op_size,
                src1: src1_reg,
                src2: src2_operand,
                dst: work_reg,
            }),
            Opcode::And => self.push_lir(Aarch64Inst::And {
                size: op_size,
                src1: src1_reg,
                src2: src2_operand,
                dst: work_reg,
            }),
            Opcode::Or => self.push_lir(Aarch64Inst::Orr {
                size: op_size,
                src1: src1_reg,
                src2: src2_operand,
                dst: work_reg,
            }),
            Opcode::Xor => self.push_lir(Aarch64Inst::Eor {
                size: op_size,
                src1: src1_reg,
                src2: src2_operand,
                dst: work_reg,
            }),
            Opcode::Shl => self.push_lir(Aarch64Inst::Lsl {
                size: op_size,
                src: src1_reg,
                amount: src2_operand,
                dst: work_reg,
            }),
            Opcode::Lsr => self.push_lir(Aarch64Inst::Lsr {
                size: op_size,
                src: src1_reg,
                amount: src2_operand,
                dst: work_reg,
            }),
            Opcode::Ror => self.push_lir(Aarch64Inst::Ror {
                size: op_size,
                src: src1_reg,
                amount: src2_operand,
                dst: work_reg,
            }),
            Opcode::Asr => self.push_lir(Aarch64Inst::Asr {
                size: op_size,
                src: src1_reg,
                amount: src2_operand,
                dst: work_reg,
            }),
            _ => return,
        }

        if !matches!(&dst_loc, Loc::Reg(r) if *r == work_reg) {
            self.emit_move_to_loc(work_reg, &dst_loc, size);
        }
    }

    pub(super) fn emit_unary_op(&mut self, insn: &Instruction, op: UnaryOp, types: &TypeTable) {
        let size = insn.op_width(types);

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
            _ => Reg::X16,
        };

        let src_reg = match self.get_location(src) {
            Loc::Reg(r) => r,
            _ => {
                self.emit_move(src, Reg::X9, size);
                Reg::X9
            }
        };
        self.push_lir(match op {
            UnaryOp::Neg => Aarch64Inst::Neg {
                size: op_size,
                src: src_reg,
                dst: work_reg,
            },
            UnaryOp::Not => Aarch64Inst::Mvn {
                size: op_size,
                src: src_reg,
                dst: work_reg,
            },
        });

        if !matches!(&dst_loc, Loc::Reg(r) if *r == work_reg) {
            self.emit_move_to_loc(work_reg, &dst_loc, size);
        }
    }

    pub(super) fn emit_mul(&mut self, insn: &Instruction, types: &TypeTable) {
        let size = insn.op_width(types);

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
            _ => Reg::X16,
        };

        if self.base.optimizing {
            if let (Loc::Reg(src), Loc::Imm(k @ (3 | 5 | 9)))
            | (Loc::Imm(k @ (3 | 5 | 9)), Loc::Reg(src)) =
                (self.get_location(src1), self.get_location(src2))
            {
                self.push_lir(Aarch64Inst::ScaleAdd {
                    size: op_size,
                    src,
                    shift: (k - 1).trailing_zeros() as u8,
                    dst: dst_reg,
                });
                self.emit_move_to_loc(dst_reg, &dst_loc, size);
                return;
            }
        }
        let src1_reg = match self.get_location(src1) {
            Loc::Reg(r) => r,
            _ => {
                self.emit_move(src1, Reg::X10, size);
                Reg::X10
            }
        };
        let src2_reg = match self.get_location(src2) {
            Loc::Reg(r) => r,
            _ => {
                self.emit_move(src2, Reg::X11, size);
                Reg::X11
            }
        };

        self.push_lir(Aarch64Inst::Mul {
            size: op_size,
            src1: src1_reg,
            src2: src2_reg,
            dst: dst_reg,
        });

        if !matches!(&dst_loc, Loc::Reg(r) if *r == dst_reg) {
            self.emit_move_to_loc(dst_reg, &dst_loc, size);
        }
    }

    pub(super) fn emit_div(&mut self, insn: &Instruction, types: &TypeTable) {
        let size = insn.op_width(types);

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
                    self.emit_move(src1, Reg::X10, size);
                    self.emit_mov_imm(Reg::X11, m, size);
                    self.push_lir(Aarch64Inst::Mul {
                        size: wide,
                        src1: Reg::X10,
                        src2: Reg::X11,
                        dst: Reg::X10,
                    });
                    self.push_lir(Aarch64Inst::Lsr {
                        size: wide,
                        src: Reg::X10,
                        amount: GpOperand::Imm(shift.into()),
                        dst: Reg::X10,
                    });
                    self.emit_move_to_loc(Reg::X10, &self.get_location(target), size);
                    return;
                }
            }
        }

        let src1_reg = match self.get_location(src1) {
            Loc::Reg(r) => r,
            _ => {
                self.emit_move(src1, Reg::X10, size);
                Reg::X10
            }
        };
        let src2_reg = match self.get_location(src2) {
            Loc::Reg(r) => r,
            _ => {
                self.emit_move(src2, Reg::X11, size);
                Reg::X11
            }
        };

        let dst_loc = self.get_location(target);
        let dst_reg = match &dst_loc {
            Loc::Reg(r) => *r,
            _ => Reg::X16,
        };
        let is_mod = matches!(insn.op, Opcode::ModS | Opcode::ModU);
        // For modulo, keep quotient in scratch X16 so `msub` still reads
        // `src1_reg` and `src2_reg` untouched.
        let quot_reg = if is_mod { Reg::X16 } else { dst_reg };

        match insn.op {
            Opcode::DivS | Opcode::ModS => self.push_lir(Aarch64Inst::Sdiv {
                size: op_size,
                src1: src1_reg,
                src2: src2_reg,
                dst: quot_reg,
            }),
            Opcode::DivU | Opcode::ModU => self.push_lir(Aarch64Inst::Udiv {
                size: op_size,
                src1: src1_reg,
                src2: src2_reg,
                dst: quot_reg,
            }),
            _ => return,
        }

        if is_mod {
            self.push_lir(Aarch64Inst::Msub {
                size: op_size,
                mul1: quot_reg,
                mul2: src2_reg,
                sub: src1_reg,
                dst: dst_reg,
            });
        }

        if !matches!(&dst_loc, Loc::Reg(r) if *r == dst_reg) {
            self.emit_move_to_loc(dst_reg, &dst_loc, size);
        }
    }

    /// Emit only the comparison (`cmp`) for an integer compare instruction,
    /// leaving flags set and returning its `CondCode`. Shared by
    /// [`Self::emit_compare`] and fused compare+`Cbr` lowering (ISEL-6).
    pub(super) fn emit_compare_flags(
        &mut self,
        insn: &Instruction,
        types: &TypeTable,
    ) -> Option<CondCode> {
        let cond = match insn.op {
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
        // Compared at the operands' width; the result is an `int`.
        let raw_size = insn
            .operand_type()
            .map_or(insn.operand_width(), |t| types.value_bits(t));
        let size = raw_size.max(Bits::new(32));
        let op_size = OperandSize::from_bits(size);
        let (src1, src2) = match (insn.src.first(), insn.src.get(1)) {
            (Some(&s1), Some(&s2)) => (s1, s2),
            _ => return None,
        };

        // Only equality consumes just the zero flag. Do not look past
        // another instruction, label, or directive.
        if self.base.optimizing
            && matches!(insn.op, Opcode::SetEq | Opcode::SetNe)
            && insn.operand_width().get() >= 32
        {
            if let (Loc::Reg(r), Loc::Imm(0)) = (self.get_location(src1), self.get_location(src2)) {
                if let Some(last) = self.base.lir_buffer.last_mut() {
                    if let Aarch64Inst::Sub {
                        size,
                        src1,
                        src2,
                        dst,
                    } = last
                    {
                        if *size == op_size && *dst == r {
                            *last = Aarch64Inst::Subs {
                                size: *size,
                                src1: *src1,
                                src2: src2.clone(),
                                dst: *dst,
                            };
                            return Some(cond);
                        }
                    }
                }
            }
        }
        let is_narrow = raw_size < Bits::new(32) && raw_size.get() != 0;
        let narrow_signed = matches!(
            insn.op,
            Opcode::SetLt | Opcode::SetLe | Opcode::SetGt | Opcode::SetGe
        );
        let extend_narrow = |cg: &mut Self, reg: Reg| {
            if !is_narrow {
                return;
            }
            cg.push_lir(match (raw_size.get(), narrow_signed) {
                (1..=8, true) => Aarch64Inst::Sxtb {
                    dst_size: OperandSize::B32,
                    src: reg,
                    dst: reg,
                },
                (1..=8, false) => Aarch64Inst::Uxtb { src: reg, dst: reg },
                (_, true) => Aarch64Inst::Sxth {
                    dst_size: OperandSize::B32,
                    src: reg,
                    dst: reg,
                },
                (_, false) => Aarch64Inst::Uxth { src: reg, dst: reg },
            });
        };

        let src1_reg = match self.get_location(src1) {
            Loc::Reg(r) if !is_narrow => r,
            _ => {
                self.emit_move(src1, Reg::X10, raw_size);
                extend_narrow(self, Reg::X10);
                Reg::X10
            }
        };

        // Delegate 32/64-bit immediates directly to `legalize` (which handles
        // 12-bit, shifted, negative `cmn`, and X15 materialization). For
        // narrow operands, extend non-zero immediates through X11 so upper
        // bits agree with X10.
        let src2_loc = self.get_location(src2);
        let src2_operand = match &src2_loc {
            Loc::Reg(r) if !is_narrow => GpOperand::Reg(*r),
            Loc::Imm(v) if !is_narrow => {
                let imm = if size <= Bits::new(32) {
                    *v as i32 as i64
                } else {
                    *v as i64
                };
                GpOperand::Imm(imm)
            }
            Loc::Imm(v)
                if *v >= 0
                    && *v <= 4095
                    && (*v == 0 || (!narrow_signed && *v < (1i128 << raw_size.get()))) =>
            {
                GpOperand::Imm(*v as i64)
            }
            _ => {
                self.emit_move(src2, Reg::X11, raw_size);
                extend_narrow(self, Reg::X11);
                GpOperand::Reg(Reg::X11)
            }
        };

        self.push_lir(Aarch64Inst::Cmp {
            size: op_size,
            src1: src1_reg,
            src2: src2_operand,
        });
        Some(cond)
    }

    pub(super) fn emit_compare(&mut self, insn: &Instruction, types: &TypeTable) {
        let Some(target) = insn.target() else {
            return;
        };
        let Some(cond) = self.emit_compare_flags(insn, types) else {
            return;
        };

        let dst_loc = self.get_location(target);
        let dst_reg = match &dst_loc {
            Loc::Reg(r) => *r,
            _ => Reg::X16,
        };

        self.push_lir(Aarch64Inst::Cset { cond, dst: dst_reg });

        // Store as 64-bit so that CBR's 64-bit load doesn't read stack garbage
        // in the upper 32 bits. cset produces 0 or 1 in a 64-bit register
        // (upper 32 bits are already zero), so str x__ is correct.
        if !matches!(&dst_loc, Loc::Reg(r) if *r == dst_reg) {
            self.emit_move_to_loc(dst_reg, &dst_loc, Bits::new(64));
        }
    }

    pub(super) fn emit_extend(&mut self, insn: &Instruction, types: &TypeTable) {
        let src = match insn.src.first() {
            Some(&s) => s,
            None => return,
        };
        let target = match insn.target() {
            Some(t) => t,
            None => return,
        };

        // Handle truncation FROM 128-bit (Zext/Sext TO 128 handled by mapping pass)
        if insn.src_size() == Bits::new(128) && insn.op == Opcode::Trunc {
            self.emit_int128_trunc(insn);
            return;
        }

        let dst_loc = self.get_location(target);
        let dst_reg = match &dst_loc {
            Loc::Reg(r) => *r,
            _ => Reg::X16,
        };

        match insn.op {
            Opcode::Zext => {
                // Zero extend: use uxtb, uxth, or just mov for 32->64
                self.emit_move(src, dst_reg, Bits::new(64));
                match insn.src_size().get() {
                    8 => {
                        self.push_lir(Aarch64Inst::Uxtb {
                            src: dst_reg,
                            dst: dst_reg,
                        });
                    }
                    16 => {
                        self.push_lir(Aarch64Inst::Uxth {
                            src: dst_reg,
                            dst: dst_reg,
                        });
                    }
                    32 => {
                        // Writing a W register zeroes the upper half, but the
                        // move above is 64 bits wide and carries whatever the
                        // source register holds there. A 32-bit value is not
                        // kept zero-extended -- a `Sext` to 32 bits writes the
                        // whole X register -- so `(unsigned long long)(unsigned
                        // int)(short)-1` came out 0xffffffffffffffff. The
                        // self-move is what makes the upper half zero.
                        self.push_lir(Aarch64Inst::Mov {
                            size: OperandSize::B32,
                            src: GpOperand::Reg(dst_reg),
                            dst: dst_reg,
                        });
                    }
                    _ => {}
                }
            }
            Opcode::Sext => {
                // Sign extend: use sxtb, sxth, sxtw based on source size
                self.emit_move(src, dst_reg, Bits::new(64));
                match insn.src_size().get() {
                    8 => {
                        self.push_lir(Aarch64Inst::Sxtb {
                            dst_size: OperandSize::B64,
                            src: dst_reg,
                            dst: dst_reg,
                        });
                    }
                    16 => {
                        self.push_lir(Aarch64Inst::Sxth {
                            dst_size: OperandSize::B64,
                            src: dst_reg,
                            dst: dst_reg,
                        });
                    }
                    32 => {
                        self.push_lir(Aarch64Inst::Sxtw {
                            src: dst_reg,
                            dst: dst_reg,
                        });
                    }
                    _ => {}
                }
            }
            Opcode::Trunc => {
                // Truncate, then extend the result to the register by the
                // destination type's own signedness -- `sxtb` for a signed
                // type, `and` for an unsigned one -- exactly as gcc and clang
                // do. Masking unconditionally is self-consistent, because a
                // consumer re-extends before it uses the value, but it is not
                // what a *calling convention* means by the value: Apple's
                // arm64 ABI has the producer extend a narrow argument or
                // return value and lets the other side assume it, so a
                // zero-extended `(char)0xC3` reached Apple clang as 195 where
                // it reads -61.
                self.emit_move(src, dst_reg, Bits::new(64));
                let signed = insn.typ().is_some_and(|t| !types.is_unsigned(t));
                match insn.size.get() {
                    8 if signed => {
                        self.push_lir(Aarch64Inst::Sxtb {
                            dst_size: OperandSize::B32,
                            src: dst_reg,
                            dst: dst_reg,
                        });
                    }
                    16 if signed => {
                        self.push_lir(Aarch64Inst::Sxth {
                            dst_size: OperandSize::B32,
                            src: dst_reg,
                            dst: dst_reg,
                        });
                    }
                    8 => {
                        self.push_lir(Aarch64Inst::And {
                            size: OperandSize::B32,
                            src1: dst_reg,
                            src2: GpOperand::Imm(0xff),
                            dst: dst_reg,
                        });
                    }
                    16 => {
                        self.push_lir(Aarch64Inst::And {
                            size: OperandSize::B32,
                            src1: dst_reg,
                            src2: GpOperand::Imm(0xffff),
                            dst: dst_reg,
                        });
                    }
                    32 => {
                        // Writing a W register zeros the upper half, but the
                        // move above is 64 bits wide, so the truncation has to
                        // be materialized here: a later widening would
                        // otherwise read bits it is supposed to drop. x86-64
                        // emits the same self-move for the same reason.
                        self.push_lir(Aarch64Inst::Mov {
                            size: OperandSize::B32,
                            src: GpOperand::Reg(dst_reg),
                            dst: dst_reg,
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
    // 128-bit Integer (Int128) Operations
    // ========================================================================
    //
    // All __int128 values live on the stack (16 bytes, never in registers).
    // Operations: load lo/hi 64-bit halves into scratch registers, operate, store back.
    //
    // Scratch register allocation for Int128:
    //   X9, X10  = first operand (lo, hi)
    //   X11, X16 = second operand (lo, hi)
    //   X17      = extra scratch for shifts/mul
    //
    // STP/LDP pair format: stp/ldp reg_lo, reg_hi, [base, #offset]
    // stores reg_lo at [base+offset] and reg_hi at [base+offset+8]

    /// Load a 128-bit value from a pseudo into (lo_reg, hi_reg).
    fn load_int128(&mut self, src: PseudoId, lo_reg: Reg, hi_reg: Reg) {
        let loc = self.get_location(src);
        match loc {
            ref l @ (Loc::Stack(_) | Loc::IncomingArg(_)) => {
                // Either frame: a `__int128` parameter that overflowed the
                // register file arrives in the caller's. Without its arm this
                // fell to the fallback below, which loads 64 bits and zeroes
                // the top half -- a silent wrong answer, not a crash.
                let mem = self.loc_mem(l).unwrap();
                self.push_lir(Aarch64Inst::Ldp {
                    size: OperandSize::B64,
                    addr: mem,
                    dst1: lo_reg,
                    dst2: hi_reg,
                });
            }
            Loc::Imm(v) => {
                let lo = v as u64 as i64;
                let hi = (v >> 64) as u64 as i64;
                self.emit_mov_imm(lo_reg, lo, Bits::new(64));
                self.emit_mov_imm(hi_reg, hi, Bits::new(64));
            }
            _ => {
                // Fallback: load as 64-bit, zero hi
                self.emit_move(src, lo_reg, Bits::new(64));
                self.push_lir(Aarch64Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Reg(Reg::Xzr),
                    dst: hi_reg,
                });
            }
        }
    }

    /// Store a 128-bit result from (lo_reg, hi_reg) to the target pseudo.
    fn store_int128(&mut self, lo_reg: Reg, hi_reg: Reg, target: PseudoId) {
        let dst_loc = self.get_location(target);
        if let Loc::Stack(offset) = dst_loc {
            let mem = self.stack_mem(offset);
            self.push_lir(Aarch64Inst::Stp {
                size: OperandSize::B64,
                src1: lo_reg,
                src2: hi_reg,
                addr: mem,
            });
        }
    }

    /// Emit truncation from 128-bit to a smaller type
    fn emit_int128_trunc(&mut self, insn: &Instruction) {
        let src = match insn.src.first() {
            Some(&s) => s,
            None => return,
        };
        let target = match insn.target() {
            Some(t) => t,
            None => return,
        };

        // Truncate from 128: just take lo half (or part of it)
        self.load_int128(src, Reg::X9, Reg::X10);
        // X9 has lo half, which is what we want
        let target_size = insn.size;
        let dst_loc = self.get_location(target);
        let dst_reg = match &dst_loc {
            Loc::Reg(r) => *r,
            _ => Reg::X9, // already in X9
        };
        if dst_reg != Reg::X9 {
            self.push_lir(Aarch64Inst::Mov {
                size: OperandSize::B64,
                src: GpOperand::Reg(Reg::X9),
                dst: dst_reg,
            });
        }
        // Mask to target size if needed
        match target_size.get() {
            8 => {
                self.push_lir(Aarch64Inst::And {
                    size: OperandSize::B32,
                    src1: dst_reg,
                    src2: GpOperand::Imm(0xff),
                    dst: dst_reg,
                });
            }
            16 => {
                self.push_lir(Aarch64Inst::And {
                    size: OperandSize::B32,
                    src1: dst_reg,
                    src2: GpOperand::Imm(0xffff),
                    dst: dst_reg,
                });
            }
            32 => {
                // The low half arrived in a whole X register, so "already the
                // right width" was only true of the *store* that usually
                // follows. Anything that read the pseudo directly -- widening
                // it back, in `__builtin_add_overflow` -- saw the bits the
                // truncation was supposed to drop, and the builtin compared
                // its result against an untruncated copy of itself.
                self.push_lir(Aarch64Inst::Mov {
                    size: OperandSize::B32,
                    src: GpOperand::Reg(dst_reg),
                    dst: dst_reg,
                });
            }
            64 => {
                // Already the whole register.
            }
            _ => {}
        }
        if !matches!(&dst_loc, Loc::Reg(r) if *r == dst_reg) {
            self.emit_move_to_loc(dst_reg, &dst_loc, target_size);
        }
    }

    // Int128 decomposition ops (Lo64, Hi64, Pair64)

    /// Lo64: extract low 64 bits from 128-bit pseudo.
    pub(super) fn emit_lo64(&mut self, insn: &Instruction) {
        let src = insn.src[0];
        let target = insn.target().expect("Lo64 must have target");
        // Load both halves, use lo
        self.load_int128(src, Reg::X9, Reg::X10);
        let dst_loc = self.get_location(target);
        match dst_loc {
            Loc::Reg(r) => {
                if r != Reg::X9 {
                    self.push_lir(Aarch64Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Reg(Reg::X9),
                        dst: r,
                    });
                }
            }
            _ => self.emit_move_to_loc(Reg::X9, &dst_loc, Bits::new(64)),
        }
    }

    /// Hi64: extract high 64 bits from 128-bit pseudo.
    pub(super) fn emit_hi64(&mut self, insn: &Instruction) {
        let src = insn.src[0];
        let target = insn.target().expect("Hi64 must have target");
        // Load both halves, use hi
        self.load_int128(src, Reg::X9, Reg::X10);
        let dst_loc = self.get_location(target);
        match dst_loc {
            Loc::Reg(r) => {
                if r != Reg::X10 {
                    self.push_lir(Aarch64Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Reg(Reg::X10),
                        dst: r,
                    });
                }
            }
            _ => self.emit_move_to_loc(Reg::X10, &dst_loc, Bits::new(64)),
        }
    }

    /// Pair64: combine two 64-bit pseudos into 128-bit.
    pub(super) fn emit_pair64(&mut self, insn: &Instruction) {
        let src_lo = insn.src[0];
        let src_hi = insn.src[1];
        let target = insn.target().expect("Pair64 must have target");

        self.emit_move(src_lo, Reg::X9, Bits::new(64));
        self.emit_move(src_hi, Reg::X10, Bits::new(64));
        self.store_int128(Reg::X9, Reg::X10, target);
    }

    /// UMulHi: upper 64 bits of 64×64 unsigned multiply.
    pub(super) fn emit_umulhi(&mut self, insn: &Instruction) {
        let target = insn.target().expect("UMulHi must have target");
        let src1 = insn.src[0];
        let src2 = insn.src[1];
        let dst_loc = self.get_location(target);
        let dst_reg = match &dst_loc {
            Loc::Reg(r) => *r,
            _ => Reg::X16,
        };

        let src1_reg = match self.get_location(src1) {
            Loc::Reg(r) => r,
            _ => {
                self.emit_move(src1, Reg::X9, Bits::new(64));
                Reg::X9
            }
        };
        let src2_reg = match self.get_location(src2) {
            Loc::Reg(r) => r,
            _ => {
                self.emit_move(src2, Reg::X10, Bits::new(64));
                Reg::X10
            }
        };

        self.push_lir(Aarch64Inst::Umulh {
            src1: src1_reg,
            src2: src2_reg,
            dst: dst_reg,
        });

        if !matches!(&dst_loc, Loc::Reg(r) if *r == dst_reg) {
            self.emit_move_to_loc(dst_reg, &dst_loc, Bits::new(64));
        }
    }
}

/// Whether `value` can be handed to `op` at `size` bits as an immediate,
/// rather than having to be moved into a register first.
///
/// - `add` / `sub` / `and` / `orr` / `eor`: any 64-bit value may be passed;
///   `legalize.rs` keeps encodable forms (12-bit, shifted-by-12, negated,
///   24-bit split, or bitmask immediate) and materializes the rest via X15
///   (ISEL-9).
/// - `lsl` / `lsr` / `asr` take a shift amount strictly below the operand width.
fn immediate_fits(op: Opcode, value: i128, size: Bits) -> bool {
    match op {
        Opcode::Add | Opcode::Sub | Opcode::And | Opcode::Or | Opcode::Xor => {
            i64::try_from(value).is_ok() || u64::try_from(value).is_ok()
        }
        Opcode::Shl | Opcode::Ror | Opcode::Lsr | Opcode::Asr => {
            let width = if size > Bits::new(32) { 64 } else { 32 } as i128;
            (0..width).contains(&value)
        }
        // Anything else reaching this operand builder takes a register.
        _ => false,
    }
}

#[cfg(test)]
mod immediate_tests {
    use super::*;

    #[test]
    fn each_opcode_family_has_its_own_immediate_range() {
        // add/sub and logical: any 64-bit value; the legalizer decides encoding.
        assert!(immediate_fits(Opcode::Add, 4095, Bits::new(32)));
        assert!(immediate_fits(Opcode::Add, 4096, Bits::new(32)));
        assert!(immediate_fits(Opcode::Sub, -1, Bits::new(32)));
        assert!(immediate_fits(Opcode::And, 4095, Bits::new(32)));
        assert!(immediate_fits(Opcode::And, 1000, Bits::new(32)));
        assert!(immediate_fits(Opcode::Or, 0, Bits::new(32)));
        assert!(immediate_fits(Opcode::Xor, -17, Bits::new(64)));

        // shifts: below the operand width.
        assert!(immediate_fits(Opcode::Shl, 31, Bits::new(32)));
        assert!(!immediate_fits(Opcode::Shl, 32, Bits::new(32)));
        assert!(immediate_fits(Opcode::Lsr, 63, Bits::new(64)));
        assert!(!immediate_fits(Opcode::Asr, 64, Bits::new(64)));
        assert!(!immediate_fits(Opcode::Shl, -1, Bits::new(32)));
    }
}
