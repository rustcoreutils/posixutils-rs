//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// AArch64 Floating-Point Code Generation
//

use super::codegen::Aarch64CodeGen;
use super::lir::{Aarch64Inst, GpOperand, MemAddr};
use super::regalloc::{Loc, Reg, VReg};
use crate::arch::lir::{CondCode, FpFormat, OperandSize};
use crate::float::{IntegerRounding, IntegralRounding};
use crate::ir::{FloatCmp, Instruction, Opcode, PseudoId};
use crate::types::{TypeId, TypeKind, TypeTable};
use crate::units::Bits;

impl Aarch64CodeGen {
    /// Get FP size from type on aarch64.
    ///
    /// `long double` is the interesting one: Apple makes it a 64-bit `double`,
    /// while the AAPCS64 base standard makes it IEEE binary128 in a whole Q
    /// register. Deciding from the type table's width rather than from
    /// `target.os` keeps one source of truth.
    pub(super) fn fp_size_from_type(
        &self,
        typ: Option<TypeId>,
        size: Bits,
        types: &TypeTable,
    ) -> FpFormat {
        typ.map(|t| match types.kind(t) {
            TypeKind::Float16 => FpFormat::Binary16,
            TypeKind::Float => FpFormat::Binary32,
            TypeKind::Double => FpFormat::Binary64,
            TypeKind::LongDouble => {
                if types.value_bits(t) > Bits::new(64) {
                    FpFormat::Binary128
                } else {
                    FpFormat::Binary64
                }
            }
            TypeKind::Float128 => FpFormat::Binary128,
            _ => FpFormat::from_bits(size.max(Bits::new(32)), &self.base.target),
        })
        .unwrap_or_else(|| FpFormat::from_bits(size.max(Bits::new(32)), &self.base.target))
    }

    /// Get size in bits from type, with fallback to provided size.
    fn size_from_type(typ: Option<TypeId>, size: Bits, types: &TypeTable) -> Bits {
        typ.map_or(size, |t| types.value_bits(t)).max(Bits::new(32))
    }
    /// Emit a floating-point load instruction
    pub(super) fn emit_fp_load(&mut self, insn: &Instruction, types: &TypeTable) {
        let size = Self::size_from_type(insn.typ(), insn.size, types);
        let addr = match insn.src.first() {
            Some(&s) => s,
            None => return,
        };
        let target = match insn.target() {
            Some(t) => t,
            None => return,
        };
        let dst_loc = self.get_location(target);
        let dst_vreg = match dst_loc {
            Loc::VReg(v) => v,
            _ => VReg::V17,
        };
        let addr_loc = self.get_location(addr);

        let fp_size = self.fp_size_from_type(insn.typ(), insn.size, types);

        match addr_loc {
            Loc::Reg(r) => {
                self.push_lir(Aarch64Inst::LdrFp {
                    size: fp_size,
                    addr: MemAddr::BaseOffset {
                        base: r,
                        offset: insn.displacement(),
                    },
                    dst: dst_vreg,
                });
            }
            Loc::Stack(offset) => {
                // Check if the address operand is a symbol (local variable) or a temp (spilled address)
                let is_symbol = self.pseudos.is_sym(addr);

                if is_symbol {
                    self.push_lir(Aarch64Inst::LdrFp {
                        size: fp_size,
                        addr: self.stack_mem_plus(offset, insn.displacement()),
                        dst: dst_vreg,
                    });
                } else {
                    self.push_lir(Aarch64Inst::Ldr {
                        size: OperandSize::B64,
                        addr: self.stack_mem(offset),
                        dst: Reg::X16,
                    });
                    self.push_lir(Aarch64Inst::LdrFp {
                        size: fp_size,
                        addr: MemAddr::BaseOffset {
                            base: Reg::X16,
                            offset: insn.displacement(),
                        },
                        dst: dst_vreg,
                    });
                }
            }
            Loc::Global(name) => {
                let (scratch0, _, _) = Reg::scratch_regs();
                let bytes = match fp_size {
                    FpFormat::Binary16 => 2,
                    FpFormat::Binary32 => 4,
                    FpFormat::Binary64 => 8,
                    FpFormat::Binary128 | FpFormat::X87Extended => 16,
                };
                if insn.offset() == 0
                    && !self.is_elf_tls(&name)
                    && !self.needs_got_access(&name)
                    && self.lo12_folds(&name, bytes)
                {
                    // A global defined here, at its own address: ADRP + LDR.
                    let sym = self.base.named_sym(&name);
                    self.push_lir(Aarch64Inst::Adrp {
                        sym: sym.clone(),
                        dst: scratch0,
                    });
                    self.push_lir(Aarch64Inst::LdrFpSymOffset {
                        size: fp_size,
                        sym,
                        base: scratch0,
                        dst: dst_vreg,
                    });
                } else {
                    // Everything else takes its address from `emit_load_addr`,
                    // the one place that knows every way to reach a global. This
                    // arm used to build its own ADRP sequences and knew two of
                    // them: a thread-local came out as `adrp x9, td; ldr d0,
                    // [x9, :lo12:td]`, which reads the initialization image
                    // rather than this thread's copy -- every `double` or
                    // `float` thread-local read the same, never-updated value --
                    // and `insn.offset` was dropped outside the GOT case.
                    self.emit_load_addr(&name, scratch0);
                    self.push_lir(Aarch64Inst::LdrFp {
                        size: fp_size,
                        addr: MemAddr::BaseOffset {
                            base: scratch0,
                            offset: insn.displacement(),
                        },
                        dst: dst_vreg,
                    });
                }
            }
            _ => {
                self.emit_move(addr, Reg::X16, Bits::new(64));
                self.push_lir(Aarch64Inst::LdrFp {
                    size: fp_size,
                    addr: MemAddr::BaseOffset {
                        base: Reg::X16,
                        offset: insn.displacement(),
                    },
                    dst: dst_vreg,
                });
            }
        }

        // Move to final destination if needed
        if !matches!(&dst_loc, Loc::VReg(v) if *v == dst_vreg) {
            self.emit_fp_move_to_loc(dst_vreg, &dst_loc, insn.typ(), size, types);
        }
    }

    /// Put a floating-point bit pattern in `dst` at `fp_size`: `lo` alone for
    /// the narrower sizes, `hi:lo` for binary128.
    ///
    /// One implementation for every constant that reaches a V register. A
    /// binary128 does not fit a general register, so it is built in halves:
    /// `fmov d` writes the low 64 bits and clears the rest, and the high half,
    /// when it is not zero, is inserted into lane 1.
    pub(super) fn emit_fp_bits(&mut self, lo: u64, hi: u64, fp_size: FpFormat, dst: VReg) {
        let (scratch0, scratch1, _) = Reg::scratch_regs();
        self.emit_mov_imm(scratch0, lo as i64, Bits::new(64));
        if fp_size != FpFormat::Binary128 {
            self.push_lir(Aarch64Inst::FmovFromGp {
                size: fp_size,
                src: scratch0,
                dst,
            });
            return;
        }
        self.push_lir(Aarch64Inst::FmovFromGp {
            size: FpFormat::Binary64,
            src: scratch0,
            dst,
        });
        if hi != 0 {
            self.emit_mov_imm(scratch1, hi as i64, Bits::new(64));
            self.push_lir(Aarch64Inst::InsGpToVecD {
                lane: 1,
                src: scratch1,
                dst,
            });
        }
    }

    /// Move FP value to a VReg
    pub(super) fn emit_fp_move(
        &mut self,
        src: PseudoId,
        dst: VReg,
        typ: Option<TypeId>,
        size: Bits,
        types: &TypeTable,
    ) {
        let loc = self.get_location(src);
        let fp_size = self.fp_size_from_type(typ, size, types);

        match loc {
            Loc::VReg(v) if v == dst => {}
            Loc::VReg(v) => {
                self.push_lir(Aarch64Inst::FmovReg {
                    size: fp_size,
                    src: v,
                    dst,
                });
            }
            ref l @ (Loc::Stack(_) | Loc::IncomingArg(_)) => {
                // FP-relative for alloca safety. A floating-point argument
                // that overflowed the register file arrives in the caller's
                // frame and is loaded the same way.
                self.push_lir(Aarch64Inst::LdrFp {
                    size: fp_size,
                    addr: self.loc_mem(l).unwrap(),
                    dst,
                });
            }
            Loc::FImm(f, imm_size) => {
                // The constant's own width, unless the value is headed for a
                // binary128 register, which takes it at that precision.
                let const_size = match (fp_size, imm_size.get()) {
                    (FpFormat::Binary128, _) => FpFormat::Binary128,
                    (_, 16) => FpFormat::Binary16,
                    (_, 32) => FpFormat::Binary32,
                    _ => FpFormat::Binary64,
                };
                let (lo, hi) = fp_const_bits(f, const_size);
                self.emit_fp_bits(lo, hi, fp_size, dst);
            }
            Loc::Reg(r) => {
                // Move from integer register to FP register
                self.push_lir(Aarch64Inst::FmovFromGp {
                    size: fp_size,
                    src: r,
                    dst,
                });
            }
            Loc::Imm(v) => {
                // An integer immediate is a bit pattern here. The implicit
                // `return 0` of a function that can fall off its end is one,
                // and for a `long double` result it used to reach a GP-to-Q
                // `fmov`, which does not exist: the printer panicked.
                self.emit_fp_bits(v as u64, (v >> 64) as u64, fp_size, dst);
            }
            Loc::Global(name) => {
                // A binary128 does not fit a general-purpose register, so it
                // cannot be shuttled through one the way the narrower sizes
                // are. Materialize the symbol's address and load the Q
                // register straight from it.
                if fp_size == FpFormat::Binary128 {
                    let (scratch0, _, _) = Reg::scratch_regs();
                    self.emit_load_addr(&name, scratch0);
                    self.push_lir(Aarch64Inst::LdrFp {
                        size: fp_size,
                        dst,
                        addr: MemAddr::BaseOffset {
                            base: scratch0,
                            offset: 0,
                        },
                    });
                    return;
                }
                // Load from global - use size matching FP precision
                let (scratch0, _, _) = Reg::scratch_regs();
                let load_size = match fp_size {
                    FpFormat::Binary16 => OperandSize::B16,
                    FpFormat::Binary32 => OperandSize::B32,
                    FpFormat::Binary64 => OperandSize::B64,
                    FpFormat::Binary128 => unreachable!("handled above"),
                    FpFormat::X87Extended => unreachable!("x87 extended not available on AArch64"),
                };
                self.emit_load_global(&name, scratch0, load_size);
                self.push_lir(Aarch64Inst::FmovFromGp {
                    size: fp_size,
                    src: scratch0,
                    dst,
                });
            }
        }
    }

    /// Move FP register value to a location
    pub(super) fn emit_fp_move_to_loc(
        &mut self,
        src: VReg,
        dst: &Loc,
        typ: Option<TypeId>,
        size: Bits,
        types: &TypeTable,
    ) {
        let fp_size = self.fp_size_from_type(typ, size, types);

        match dst {
            Loc::VReg(v) if *v == src => {}
            Loc::VReg(v) => {
                self.push_lir(Aarch64Inst::FmovReg {
                    size: fp_size,
                    src,
                    dst: *v,
                });
            }
            Loc::Stack(offset) => {
                // FP-relative for alloca safety
                self.push_lir(Aarch64Inst::StrFp {
                    size: fp_size,
                    src,
                    addr: self.stack_mem(*offset),
                });
            }
            Loc::Reg(r) => {
                // Move from FP register to integer register
                self.push_lir(Aarch64Inst::FmovToGp {
                    size: fp_size,
                    src,
                    dst: *r,
                });
            }
            _ => {}
        }
    }

    /// Emit FP binary operation (fadd, fsub, fmul, fdiv)
    pub(super) fn emit_fp_binop(&mut self, insn: &Instruction, types: &TypeTable) {
        let size = Self::size_from_type(insn.typ(), insn.size, types);
        let fp_size = self.fp_size_from_type(insn.typ(), insn.size, types);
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
            Loc::VReg(v) => *v,
            _ => VReg::V16,
        };

        // Load operands
        self.emit_fp_move(src1, VReg::V17, insn.typ(), size, types);
        self.emit_fp_move(src2, VReg::V18, insn.typ(), size, types);

        match insn.op {
            Opcode::FAdd => {
                self.push_lir(Aarch64Inst::Fadd {
                    size: fp_size,
                    src1: VReg::V17,
                    src2: VReg::V18,
                    dst: work_reg,
                });
            }
            Opcode::FSub => {
                self.push_lir(Aarch64Inst::Fsub {
                    size: fp_size,
                    src1: VReg::V17,
                    src2: VReg::V18,
                    dst: work_reg,
                });
            }
            Opcode::FMul => {
                self.push_lir(Aarch64Inst::Fmul {
                    size: fp_size,
                    src1: VReg::V17,
                    src2: VReg::V18,
                    dst: work_reg,
                });
            }
            Opcode::FDiv => {
                self.push_lir(Aarch64Inst::Fdiv {
                    size: fp_size,
                    src1: VReg::V17,
                    src2: VReg::V18,
                    dst: work_reg,
                });
            }
            // `fmin` and `fmax`: the `nm` forms, which answer the number for
            // a quiet NaN operand, as C asks. A binary128 one is a call by
            // now (see `arch::mapping::call_library_fallbacks`).
            Opcode::FMin => {
                self.push_lir(Aarch64Inst::Fminnm {
                    size: fp_size,
                    src1: VReg::V17,
                    src2: VReg::V18,
                    dst: work_reg,
                });
            }
            Opcode::FMax => {
                self.push_lir(Aarch64Inst::Fmaxnm {
                    size: fp_size,
                    src1: VReg::V17,
                    src2: VReg::V18,
                    dst: work_reg,
                });
            }
            _ => return,
        }

        if !matches!(&dst_loc, Loc::VReg(v) if *v == work_reg) {
            self.emit_fp_move_to_loc(work_reg, &dst_loc, insn.typ(), size, types);
        }
    }

    /// Emit FP negation
    pub(super) fn emit_fp_neg(&mut self, insn: &Instruction, types: &TypeTable) {
        self.emit_fp_unop(insn, types, |cg, size, src, dst| {
            cg.push_lir(Aarch64Inst::Fneg { size, src, dst })
        });
    }

    /// Emit `Fabs`: clear the sign bit and nothing else, so `-0.0` becomes
    /// `+0.0` and a NaN keeps its payload.
    ///
    /// `fabs` for the scalar sizes. A binary128 has no FP instruction, and
    /// its arithmetic is in libgcc, but this is not arithmetic: bit 127 is
    /// bit 63 of lane 1, cleared through a general register.
    pub(super) fn emit_fp_abs(&mut self, insn: &Instruction, types: &TypeTable) {
        self.emit_fp_unop(insn, types, |cg, size, src, dst| {
            if size != FpFormat::Binary128 {
                cg.push_lir(Aarch64Inst::Fabs { size, src, dst });
                return;
            }
            let (scratch0, _, _) = Reg::scratch_regs();
            cg.push_lir(Aarch64Inst::FmovReg { size, src, dst });
            cg.push_lir(Aarch64Inst::UmovVecDToGp {
                lane: 1,
                src: dst,
                dst: scratch0,
            });
            cg.push_lir(Aarch64Inst::And {
                size: OperandSize::B64,
                src1: scratch0,
                src2: GpOperand::Imm(i64::MAX),
                dst: scratch0,
            });
            cg.push_lir(Aarch64Inst::InsGpToVecD {
                lane: 1,
                src: scratch0,
                dst,
            });
        });
    }

    /// Emit `Sqrt` of a `float` or `double`: `fsqrt`. A binary128 root is a
    /// call to `sqrtl` by the time code is generated (see
    /// `arch::mapping::call_library_fallbacks`).
    pub(super) fn emit_fp_sqrt(&mut self, insn: &Instruction, types: &TypeTable) {
        self.emit_fp_unop(insn, types, |cg, size, src, dst| {
            debug_assert!(size != FpFormat::Binary128, "binary128 sqrt is a call");
            cg.push_lir(Aarch64Inst::Fsqrt { size, src, dst });
        });
    }

    /// Emit `Fma` of `float` or `double` operands: `fmadd`, rounded once.
    /// The three are staged in the scratch registers before the destination,
    /// which may be one of their registers, is written. A binary128 one is a
    /// call by now, as for `Sqrt`.
    pub(super) fn emit_fp_fma(&mut self, insn: &Instruction, types: &TypeTable) {
        let (Some(target), [x, y, z]) = (insn.target(), insn.src.as_slice()) else {
            return;
        };
        let size = Self::size_from_type(insn.typ(), insn.size, types);
        let fp_size = self.fp_size_from_type(insn.typ(), insn.size, types);
        debug_assert!(fp_size != FpFormat::Binary128, "a binary128 fma is a call");
        let dst_loc = self.get_location(target);
        let work_reg = match &dst_loc {
            Loc::VReg(v) => *v,
            _ => VReg::V16,
        };
        self.emit_fp_move(*x, VReg::V17, insn.typ(), size, types);
        self.emit_fp_move(*y, VReg::V18, insn.typ(), size, types);
        self.emit_fp_move(*z, VReg::V16, insn.typ(), size, types);
        self.push_lir(Aarch64Inst::Fmadd {
            size: fp_size,
            src1: VReg::V17,
            src2: VReg::V18,
            addend: VReg::V16,
            dst: work_reg,
        });
        if !matches!(&dst_loc, Loc::VReg(v) if *v == work_reg) {
            self.emit_fp_move_to_loc(work_reg, &dst_loc, insn.typ(), size, types);
        }
    }

    /// Emit `RoundToIntegral` of a `float` or `double`: the `frint`
    /// instruction for its direction. Binary128 is a call by now, as for
    /// `Sqrt`.
    pub(super) fn emit_fp_round_to_integral(
        &mut self,
        insn: &Instruction,
        how: IntegralRounding,
        types: &TypeTable,
    ) {
        self.emit_fp_unop(insn, types, |cg, size, src, dst| {
            debug_assert!(
                size != FpFormat::Binary128,
                "a binary128 rounding is a call"
            );
            cg.push_lir(Aarch64Inst::Frint {
                how,
                size,
                src,
                dst,
            });
        });
    }

    /// The bits of the value in `src` that hold its sign, into `dst`: the
    /// whole of a `float` or `double`, or the high lane of a binary128. The
    /// sign is the top bit of the returned width.
    fn emit_fp_sign_half_to_gp(&mut self, size: FpFormat, src: VReg, dst: Reg) -> OperandSize {
        if size == FpFormat::Binary128 {
            self.push_lir(Aarch64Inst::UmovVecDToGp { lane: 1, src, dst });
            return OperandSize::B64;
        }
        self.push_lir(Aarch64Inst::FmovToGp { size, src, dst });
        if size == FpFormat::Binary32 {
            OperandSize::B32
        } else {
            OperandSize::B64
        }
    }

    /// Shift `reg` in place by `amount`, to the left or the right.
    fn emit_gp_shift(&mut self, left: bool, size: OperandSize, reg: Reg, amount: u32) {
        let amount = GpOperand::Imm(i64::from(amount));
        self.push_lir(if left {
            Aarch64Inst::Lsl {
                size,
                src: reg,
                amount,
                dst: reg,
            }
        } else {
            Aarch64Inst::Lsr {
                size,
                src: reg,
                amount,
                dst: reg,
            }
        });
    }

    /// Emit `Signbit`: the operand's sign bit, shifted down to be the whole
    /// answer, 0 or 1. The operand's type is `src_typ`; `typ` is the `int`.
    pub(super) fn emit_fp_signbit(&mut self, insn: &Instruction, types: &TypeTable) {
        let (Some(&src), Some(target)) = (insn.src.first(), insn.target()) else {
            return;
        };
        let size = Self::size_from_type(insn.src_typ(), insn.src_size(), types);
        let fp_size = self.fp_size_from_type(insn.src_typ(), insn.src_size(), types);
        let (scratch0, _, _) = Reg::scratch_regs();
        self.emit_fp_move(src, VReg::V17, insn.src_typ(), size, types);
        let width = self.emit_fp_sign_half_to_gp(fp_size, VReg::V17, scratch0);
        self.emit_gp_shift(false, width, scratch0, width.bits() - 1);
        let dst_loc = self.get_location(target);
        self.emit_move_to_loc(scratch0, &dst_loc, Bits::new(32));
    }

    /// Emit `CopySign`: the first operand with the sign bit of the second,
    /// merged in general registers and nothing computed, so a NaN keeps its
    /// payload and nothing raises. A binary128 takes the merged high lane
    /// back into a copy of the first operand, as `Fabs` does.
    ///
    /// Both operands are loaded before the general registers are written,
    /// since loading one may itself go through a scratch register.
    pub(super) fn emit_fp_copysign(&mut self, insn: &Instruction, types: &TypeTable) {
        let (Some(&x), Some(&y), Some(target)) = (insn.src.first(), insn.src.get(1), insn.target())
        else {
            return;
        };
        let size = Self::size_from_type(insn.typ(), insn.size, types);
        let fp_size = self.fp_size_from_type(insn.typ(), insn.size, types);
        let dst_loc = self.get_location(target);
        let work_reg = match &dst_loc {
            Loc::VReg(v) => *v,
            _ => VReg::V16,
        };
        let (magnitude, sign, _) = Reg::scratch_regs();

        self.emit_fp_move(x, VReg::V17, insn.typ(), size, types);
        self.emit_fp_move(y, VReg::V18, insn.typ(), size, types);
        let width = self.emit_fp_sign_half_to_gp(fp_size, VReg::V17, magnitude);
        self.emit_fp_sign_half_to_gp(fp_size, VReg::V18, sign);
        let top = width.bits() - 1;
        self.emit_gp_shift(true, width, magnitude, 1);
        self.emit_gp_shift(false, width, magnitude, 1);
        self.emit_gp_shift(false, width, sign, top);
        self.emit_gp_shift(true, width, sign, top);
        self.push_lir(Aarch64Inst::Orr {
            size: width,
            src1: magnitude,
            src2: GpOperand::Reg(sign),
            dst: magnitude,
        });
        if fp_size == FpFormat::Binary128 {
            self.push_lir(Aarch64Inst::FmovReg {
                size: fp_size,
                src: VReg::V17,
                dst: work_reg,
            });
            self.push_lir(Aarch64Inst::InsGpToVecD {
                lane: 1,
                src: magnitude,
                dst: work_reg,
            });
        } else {
            self.push_lir(Aarch64Inst::FmovFromGp {
                size: fp_size,
                src: magnitude,
                dst: work_reg,
            });
        }

        if !matches!(&dst_loc, Loc::VReg(v) if *v == work_reg) {
            self.emit_fp_move_to_loc(work_reg, &dst_loc, insn.typ(), size, types);
        }
    }

    /// A one-operand FP operation, pushed by `emit` given its size and its
    /// source and destination registers (which differ).
    fn emit_fp_unop(
        &mut self,
        insn: &Instruction,
        types: &TypeTable,
        emit: impl FnOnce(&mut Self, FpFormat, VReg, VReg),
    ) {
        let size = Self::size_from_type(insn.typ(), insn.size, types);
        let fp_size = self.fp_size_from_type(insn.typ(), insn.size, types);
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
            Loc::VReg(v) => *v,
            _ => VReg::V16,
        };

        self.emit_fp_move(src, VReg::V17, insn.typ(), size, types);

        emit(self, fp_size, VReg::V17, work_reg);

        if !matches!(&dst_loc, Loc::VReg(v) if *v == work_reg) {
            self.emit_fp_move_to_loc(work_reg, &dst_loc, insn.typ(), size, types);
        }
    }

    /// Emit FP comparison
    pub(super) fn emit_fp_compare(&mut self, insn: &Instruction, types: &TypeTable) {
        // The operands' format; the result is an `int`.
        let (operand, width) = (insn.operand_type(), insn.operand_width());
        let size = Self::size_from_type(operand, width, types);
        let fp_size = self.fp_size_from_type(operand, width, types);
        let (src1, src2) = match (insn.src.first(), insn.src.get(1)) {
            (Some(&s1), Some(&s2)) => (s1, s2),
            _ => return,
        };
        let target = match insn.target() {
            Some(t) => t,
            None => return,
        };
        let Some(cmp) = insn.op.float_cmp() else {
            return;
        };

        // Load operands to FP registers
        self.emit_fp_move(src1, VReg::V17, operand, size, types);
        self.emit_fp_move(src2, VReg::V18, operand, size, types);

        // `fcmpe` for C's relational operators, `fcmp` for the rest: NZCV
        // is the same, only a quiet NaN's invalid differs.
        self.push_lir(Aarch64Inst::Fcmp {
            nan: cmp.nan(),
            size: fp_size,
            src1: VReg::V17,
            src2: VReg::V18,
        });

        // Get result location
        let dst_loc = self.get_location(target);
        let dst_reg = match &dst_loc {
            Loc::Reg(r) => *r,
            _ => Reg::X16,
        };

        // Set result based on condition.
        // AArch64 fcmp sets NZCV: Equal(0100), Less(1000), Greater(0010), NaN(0011).
        // Ordered comparisons must return false for NaN:
        //   OLt: use 'lo' (C=0) — NaN has C=1 → false ✓
        //   OLe: use 'ls' (C=0 OR Z=1) — NaN has C=1,Z=0 → false ✓
        //   OGt: use 'gt' (Z=0 AND N=V) — NaN has N≠V → false ✓
        //   OGe: use 'ge' (N=V) — NaN has N≠V → false ✓
        //   OEq: use 'eq' (Z=1) — NaN has Z=0 → false ✓
        //   ONe: use 'ne' (Z=0) — NaN has Z=0 → true ✓ (correct for unordered not-equal)
        let cond = match cmp {
            FloatCmp::Eq => CondCode::Eq,
            FloatCmp::Ne => CondCode::Ne,
            FloatCmp::Lt(_) => CondCode::Ult, // 'lo' = C clear, NaN-safe
            FloatCmp::Le(_) => CondCode::Ule, // 'ls' = C=0 OR Z=1, NaN-safe
            FloatCmp::Gt(_) => CondCode::Sgt, // 'gt' = Z=0 AND N=V, NaN-safe
            FloatCmp::Ge(_) => CondCode::Sge, // 'ge' = N=V, NaN-safe
        };

        self.push_lir(Aarch64Inst::Cset { cond, dst: dst_reg });

        if !matches!(&dst_loc, Loc::Reg(r) if *r == dst_reg) {
            self.emit_move_to_loc(dst_reg, &dst_loc, Bits::new(32));
        }
    }

    /// Emit integer to float conversion
    pub(super) fn emit_int_to_float(&mut self, insn: &Instruction, types: &TypeTable) {
        let src = match insn.src.first() {
            Some(&s) => s,
            None => return,
        };
        let target = match insn.target() {
            Some(t) => t,
            None => return,
        };

        let raw_src_size = insn
            .src_typ()
            .map_or(insn.src_size(), |t| types.value_bits(t));
        let src_size = Self::size_from_type(insn.src_typ(), insn.src_size(), types);
        let dst_size = Self::size_from_type(insn.typ(), insn.size, types);
        let fp_size = self.fp_size_from_type(insn.typ(), insn.size, types);
        let int_size = OperandSize::from_bits(src_size);

        let dst_loc = self.get_location(target);
        let dst_vreg = match &dst_loc {
            Loc::VReg(v) => *v,
            _ => VReg::V16,
        };

        // Load source to integer register and explicitly extend narrow
        // (<32-bit) operands so unspecified upper bits from foreign callees
        // or parameters never reach `scvtf`/`ucvtf`.
        let (scratch0, _, _) = Reg::scratch_regs();
        self.emit_move(src, scratch0, raw_src_size);
        if raw_src_size < Bits::new(32) && raw_src_size.get() > 0 {
            let signed = insn.op == Opcode::SCvtF;
            self.push_lir(match (raw_src_size.get(), signed) {
                (1..=8, true) => Aarch64Inst::Sxtb {
                    dst_size: OperandSize::B32,
                    src: scratch0,
                    dst: scratch0,
                },
                (1..=8, false) => Aarch64Inst::Uxtb {
                    src: scratch0,
                    dst: scratch0,
                },
                (_, true) => Aarch64Inst::Sxth {
                    dst_size: OperandSize::B32,
                    src: scratch0,
                    dst: scratch0,
                },
                (_, false) => Aarch64Inst::Uxth {
                    src: scratch0,
                    dst: scratch0,
                },
            });
        }

        // Convert integer to float
        // scvtf/ucvtf: signed/unsigned int to float
        match insn.op {
            Opcode::SCvtF => {
                self.push_lir(Aarch64Inst::Scvtf {
                    int_size,
                    fp_size,
                    src: scratch0,
                    dst: dst_vreg,
                });
            }
            Opcode::UCvtF => {
                self.push_lir(Aarch64Inst::Ucvtf {
                    int_size,
                    fp_size,
                    src: scratch0,
                    dst: dst_vreg,
                });
            }
            _ => return,
        }

        if !matches!(&dst_loc, Loc::VReg(v) if *v == dst_vreg) {
            self.emit_fp_move_to_loc(dst_vreg, &dst_loc, insn.typ(), dst_size, types);
        }
    }

    /// Emit float to integer conversion
    pub(super) fn emit_float_to_int(&mut self, insn: &Instruction, types: &TypeTable) {
        let src = match insn.src.first() {
            Some(&s) => s,
            None => return,
        };
        let target = match insn.target() {
            Some(t) => t,
            None => return,
        };

        let src_size = Self::size_from_type(insn.src_typ(), insn.src_size(), types);
        let dst_size = Self::size_from_type(insn.typ(), insn.size, types);
        let fp_size = self.fp_size_from_type(insn.src_typ(), insn.src_size(), types);
        let int_size = OperandSize::from_bits(dst_size);

        let dst_loc = self.get_location(target);
        let dst_reg = match &dst_loc {
            Loc::Reg(r) => *r,
            _ => Reg::X16,
        };

        // Load source to FP register
        self.emit_fp_move(src, VReg::V17, insn.src_typ(), src_size, types);

        // Convert float to integer using truncation toward zero
        // fcvtzu/fcvtzs: float to unsigned/signed int with truncation
        match insn.op {
            Opcode::FCvtU => {
                self.push_lir(Aarch64Inst::Fcvtzu {
                    fp_size,
                    int_size,
                    src: VReg::V17,
                    dst: dst_reg,
                });
            }
            Opcode::FCvtS => {
                self.push_lir(Aarch64Inst::Fcvtzs {
                    fp_size,
                    int_size,
                    src: VReg::V17,
                    dst: dst_reg,
                });
            }
            // `lrint`: rounded in the current direction, then converted
            // exactly, as gcc does it.
            Opcode::RoundToInteger(IntegerRounding::Rint) => {
                self.push_lir(Aarch64Inst::Frint {
                    how: IntegralRounding::Rint,
                    size: fp_size,
                    src: VReg::V17,
                    dst: VReg::V17,
                });
                self.push_lir(Aarch64Inst::Fcvtzs {
                    fp_size,
                    int_size,
                    src: VReg::V17,
                    dst: dst_reg,
                });
            }
            Opcode::RoundToInteger(IntegerRounding::Round) => {
                self.push_lir(Aarch64Inst::Fcvtas {
                    fp_size,
                    int_size,
                    src: VReg::V17,
                    dst: dst_reg,
                });
            }
            _ => return,
        }

        if !matches!(&dst_loc, Loc::Reg(r) if *r == dst_reg) {
            self.emit_move_to_loc(dst_reg, &dst_loc, dst_size);
        }
    }

    /// Emit float to float conversion (size change)
    pub(super) fn emit_float_to_float(&mut self, insn: &Instruction, types: &TypeTable) {
        let src = match insn.src.first() {
            Some(&s) => s,
            None => return,
        };
        let target = match insn.target() {
            Some(t) => t,
            None => return,
        };

        let src_size = Self::size_from_type(insn.src_typ(), insn.src_size(), types);
        let dst_size = Self::size_from_type(insn.typ(), insn.size, types);
        let src_fp_size = self.fp_size_from_type(insn.src_typ(), insn.src_size(), types);
        let dst_fp_size = self.fp_size_from_type(insn.typ(), insn.size, types);

        let dst_loc = self.get_location(target);
        let dst_vreg = match &dst_loc {
            Loc::VReg(v) => *v,
            _ => VReg::V16,
        };

        // Load source to FP register
        self.emit_fp_move(src, VReg::V17, insn.src_typ(), src_size, types);

        // Convert between float sizes if types differ
        // fcvt: convert between single and double precision
        // Check types directly rather than FpSizes to properly distinguish conversions
        let src_kind = insn.src_typ().map(|t| types.kind(t));
        let dst_kind = insn.typ().map(|t| types.kind(t));
        let needs_convert = match (src_kind, dst_kind) {
            (
                Some(TypeKind::Float16),
                Some(TypeKind::Float | TypeKind::Double | TypeKind::LongDouble),
            ) => true,
            (
                Some(TypeKind::Float | TypeKind::Double | TypeKind::LongDouble),
                Some(TypeKind::Float16),
            ) => true,
            (Some(TypeKind::Float), Some(TypeKind::Double | TypeKind::LongDouble)) => true,
            (Some(TypeKind::Double | TypeKind::LongDouble), Some(TypeKind::Float)) => true,
            // On aarch64, Double and LongDouble are the same, no conversion needed
            _ => false,
        };

        if needs_convert {
            self.push_lir(Aarch64Inst::Fcvt {
                src_size: src_fp_size,
                dst_size: dst_fp_size,
                src: VReg::V17,
                dst: dst_vreg,
            });
        } else if dst_vreg != VReg::V17 {
            // Same type (or types unknown), just move if needed
            self.push_lir(Aarch64Inst::FmovReg {
                size: dst_fp_size,
                src: VReg::V17,
                dst: dst_vreg,
            });
        }

        if !matches!(&dst_loc, Loc::VReg(v) if *v == dst_vreg) {
            self.emit_fp_move_to_loc(dst_vreg, &dst_loc, insn.typ(), dst_size, types);
        }
    }
}

impl Aarch64CodeGen {
    /// Store a floating-point value through an address operand.
    ///
    /// This is `emit_store`'s floating-point dispatch, mirroring
    /// `emit_fp_load`. Without it a `long double` store reaches
    /// `emit_struct_store`, which rejects V registers with an ICE.
    pub(super) fn emit_fp_store(&mut self, insn: &Instruction, types: &TypeTable) {
        let (addr, value) = match (insn.src.first(), insn.src.get(1)) {
            (Some(&a), Some(&v)) => (a, v),
            _ => return,
        };

        let fp_size = self.fp_size_from_type(insn.typ(), insn.size, types);

        // Get the value into a V register. V17 is a scratch V register.
        let value_loc = self.get_location(value);
        let src_vreg = match value_loc {
            Loc::VReg(v) => v,
            _ => {
                self.emit_fp_move(value, VReg::V17, insn.typ(), insn.size, types);
                VReg::V17
            }
        };

        let addr_loc = self.get_location(addr);
        match addr_loc {
            Loc::Reg(r) => {
                self.push_lir(Aarch64Inst::StrFp {
                    size: fp_size,
                    src: src_vreg,
                    addr: MemAddr::BaseOffset {
                        base: r,
                        offset: insn.displacement(),
                    },
                });
            }
            Loc::Stack(offset) => {
                let is_symbol = self.pseudos.is_sym(addr);

                if is_symbol {
                    self.push_lir(Aarch64Inst::StrFp {
                        size: fp_size,
                        src: src_vreg,
                        addr: self.stack_mem_plus(offset, insn.displacement()),
                    });
                } else {
                    // The slot holds the address, so load it and store through.
                    let (scratch0, _, _) = Reg::scratch_regs();
                    self.push_lir(Aarch64Inst::Ldr {
                        size: OperandSize::B64,
                        dst: scratch0,
                        addr: self.stack_mem(offset),
                    });
                    self.push_lir(Aarch64Inst::StrFp {
                        size: fp_size,
                        src: src_vreg,
                        addr: MemAddr::BaseOffset {
                            base: scratch0,
                            offset: insn.displacement(),
                        },
                    });
                }
            }
            Loc::Global(name) => {
                let (scratch0, _, _) = Reg::scratch_regs();
                self.emit_load_addr(&name, scratch0);
                self.push_lir(Aarch64Inst::StrFp {
                    size: fp_size,
                    src: src_vreg,
                    addr: MemAddr::BaseOffset {
                        base: scratch0,
                        offset: insn.displacement(),
                    },
                });
            }
            _ => {
                let (scratch0, _, _) = Reg::scratch_regs();
                self.emit_move(addr, scratch0, Bits::new(64));
                self.push_lir(Aarch64Inst::StrFp {
                    size: fp_size,
                    src: src_vreg,
                    addr: MemAddr::BaseOffset {
                        base: scratch0,
                        offset: insn.displacement(),
                    },
                });
            }
        }
    }
}

/// The bit pattern of the floating constant `f` at `size`, as `(lo, hi)`;
/// `hi` is zero for everything narrower than binary128.
pub(super) fn fp_const_bits(f: crate::float::FloatVal, size: FpFormat) -> (u64, u64) {
    match size {
        FpFormat::Binary16 => (f.to_bits_at_width(Bits::new(16)) as u64, 0),
        FpFormat::Binary32 => (f.to_bits_at_width(Bits::new(32)) as u64, 0),
        FpFormat::Binary128 => f.to_f128_bits(),
        FpFormat::Binary64 | FpFormat::X87Extended => (f.to_bits_at_width(Bits::new(64)) as u64, 0),
    }
}
