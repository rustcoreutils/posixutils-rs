//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// AArch64 Low-level Intermediate Representation (LIR)
//
// Strongly-typed representation of AArch64 assembly instructions.
// Each instruction variant encodes all operands in typed fields,
// enabling peephole optimizations before final assembly emission.
//

use super::regalloc::{Reg, VReg};
use crate::arch::lir::{
    CallTarget, CondCode, Directive, EmitAsm, FpFormat, Label, OperandSize, Symbol,
};
use crate::float::IntegralRounding;
use crate::ir::NanCompare;
use crate::target::{Os, Target};
use crate::units::Bits;
use std::fmt::Write;

// Memory Addressing Modes

/// AArch64 memory addressing mode
#[derive(Debug, Clone, PartialEq)]
pub enum MemAddr {
    /// Base, index and log2 scale.
    Scaled(Reg, Reg, u32),
    /// [base] - Register indirect
    Base(Reg),

    /// [base, #offset] - Register indirect with immediate offset
    BaseOffset { base: Reg, offset: i64 },

    /// [base, #offset]! - Pre-indexed (base updated before access)
    PreIndex { base: Reg, offset: i64 },

    /// [base], #offset - Post-indexed (base updated after access)
    PostIndex { base: Reg, offset: i64 },
}

impl MemAddr {
    pub fn format(&self) -> String {
        match self {
            MemAddr::Scaled(base, index, shift) => {
                format!("[{}, {}, lsl #{shift}]", base.name64(), index.name64())
            }
            MemAddr::Base(base) => format!("[{}]", base.name64()),
            MemAddr::BaseOffset { base, offset } => {
                if *offset == 0 {
                    format!("[{}]", base.name64())
                } else {
                    format!("[{}, #{}]", base.name64(), offset)
                }
            }
            MemAddr::PreIndex { base, offset } => {
                format!("[{}, #{}]!", base.name64(), offset)
            }
            MemAddr::PostIndex { base, offset } => {
                format!("[{}], #{}", base.name64(), offset)
            }
        }
    }
}

// General-Purpose Operands

/// AArch64 general-purpose operand (register or immediate)
#[derive(Debug, Clone, PartialEq)]
pub enum GpOperand {
    /// Register operand
    Reg(Reg),
    /// Immediate integer value (12-bit for most ALU ops)
    Imm(i64),
}

impl GpOperand {
    /// Format operand in AArch64 syntax for given size
    pub fn format(&self, size: OperandSize) -> String {
        match self {
            GpOperand::Reg(r) => r.name_for_size(size.bits()).to_string(),
            GpOperand::Imm(v) => format!("#{}", v),
        }
    }
}

// AArch64 LIR Instructions

/// A vector register's arrangement: how many lanes of what width, the
/// `.4s` of `add v0.4s, v1.4s, v2.4s`. `D1`, one 64-bit lane, is written as
/// the scalar `d` register: NEON's integer `add`/`sub`/`neg` and floating
/// arithmetic have no `.1d` vector form, only the scalar one.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Arrangement {
    B8,
    B16,
    H4,
    H8,
    S2,
    S4,
    D1,
    D2,
}

impl Arrangement {
    /// The arrangement of lanes of `lane_bytes` filling `total_bytes`
    /// (eight or sixteen).
    pub fn of(lane_bytes: usize, total_bytes: usize) -> Self {
        match (lane_bytes, total_bytes) {
            (1, 8) => Arrangement::B8,
            (1, 16) => Arrangement::B16,
            (2, 8) => Arrangement::H4,
            (2, 16) => Arrangement::H8,
            (4, 8) => Arrangement::S2,
            (4, 16) => Arrangement::S4,
            (8, 8) => Arrangement::D1,
            (8, 16) => Arrangement::D2,
            _ => panic!("no arrangement of {lane_bytes}-byte lanes in {total_bytes} bytes"),
        }
    }

    /// The width of each lane, in bytes.
    pub fn lane_bytes(self) -> u32 {
        match self {
            Arrangement::B8 | Arrangement::B16 => 1,
            Arrangement::H4 | Arrangement::H8 => 2,
            Arrangement::S2 | Arrangement::S4 => 4,
            Arrangement::D1 | Arrangement::D2 => 8,
        }
    }

    /// The element letter of a lane, the `s` of `v1.s[0]`.
    fn element(self) -> &'static str {
        match self.lane_bytes() {
            1 => "b",
            2 => "h",
            4 => "s",
            _ => "d",
        }
    }

    /// Register `r` at this arrangement, as an operand.
    fn operand(self, r: VReg) -> String {
        let suffix = match self {
            Arrangement::D1 => return r.name_d().to_string(),
            Arrangement::B8 => "8b",
            Arrangement::B16 => "16b",
            Arrangement::H4 => "4h",
            Arrangement::H8 => "8h",
            Arrangement::S2 => "2s",
            Arrangement::S4 => "4s",
            Arrangement::D2 => "2d",
        };
        format!("{}.{suffix}", r.name_v())
    }
}

/// A lane-wise NEON operation ([`Aarch64Inst::Neon`]). The bitwise ones
/// take a byte arrangement, `.8b` or `.16b`, whatever the lanes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NeonOp {
    Add,
    Sub,
    And,
    Orr,
    Eor,
    Not,
    Neg,
    Fadd,
    Fsub,
    Fmul,
    Fdiv,
    Fneg,
    Mul,
    /// Shift each lane left by the signed count in the same lane of the
    /// second operand, logically (`ushl`) or arithmetically (`sshl`): a
    /// negative count shifts right.
    Ushl,
    Sshl,
    /// Compares, each lane all ones where it holds: equal, signed greater
    /// (or equal), unsigned higher (or same), and their floating forms.
    Cmeq,
    Cmgt,
    Cmge,
    Cmhi,
    Cmhs,
    Fcmeq,
    Fcmgt,
    Fcmge,
    /// Conversions at one width: signed or unsigned integer to floating,
    /// and floating to signed or unsigned integer toward zero.
    Scvtf,
    Ucvtf,
    Fcvtzs,
    Fcvtzu,
}

impl NeonOp {
    fn mnemonic(self) -> &'static str {
        match self {
            NeonOp::Add => "add",
            NeonOp::Sub => "sub",
            NeonOp::And => "and",
            NeonOp::Orr => "orr",
            NeonOp::Eor => "eor",
            NeonOp::Not => "not",
            NeonOp::Neg => "neg",
            NeonOp::Fadd => "fadd",
            NeonOp::Fsub => "fsub",
            NeonOp::Fmul => "fmul",
            NeonOp::Fdiv => "fdiv",
            NeonOp::Fneg => "fneg",
            NeonOp::Mul => "mul",
            NeonOp::Ushl => "ushl",
            NeonOp::Sshl => "sshl",
            NeonOp::Cmeq => "cmeq",
            NeonOp::Cmgt => "cmgt",
            NeonOp::Cmge => "cmge",
            NeonOp::Cmhi => "cmhi",
            NeonOp::Cmhs => "cmhs",
            NeonOp::Fcmeq => "fcmeq",
            NeonOp::Fcmgt => "fcmgt",
            NeonOp::Fcmge => "fcmge",
            NeonOp::Scvtf => "scvtf",
            NeonOp::Ucvtf => "ucvtf",
            NeonOp::Fcvtzs => "fcvtzs",
            NeonOp::Fcvtzu => "fcvtzu",
        }
    }

    /// Whether the operation is bitwise, and so takes a byte arrangement.
    pub fn is_bitwise(self) -> bool {
        matches!(self, NeonOp::And | NeonOp::Orr | NeonOp::Eor | NeonOp::Not)
    }
}

/// The branch-protection instructions of `-mbranch-protection`, each a
/// `hint` that ARMv8.0 runs as a `nop`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Hint {
    /// `bti c`: an indirect call (`blr`, or `br` through x16 or x17) may
    /// land here.
    BtiC,
    /// `bti j`: an indirect jump (`br`) may land here.
    BtiJ,
    /// `paciasp`: sign x30 with the A key, the stack pointer the modifier.
    /// Also a landing pad for an indirect call.
    Paciasp,
    /// `pacibsp`: the same with the B key.
    Pacibsp,
    /// `autiasp`: authenticate x30 signed by `paciasp`.
    Autiasp,
    /// `autibsp`: authenticate x30 signed by `pacibsp`.
    Autibsp,
    /// `xpaclri`: strip the signature from x30.
    Xpaclri,
}

impl Hint {
    /// The `hint` immediate.
    fn number(self) -> u8 {
        match self {
            Hint::Xpaclri => 7,
            Hint::Paciasp => 25,
            Hint::Pacibsp => 27,
            Hint::Autiasp => 29,
            Hint::Autibsp => 31,
            Hint::BtiC => 34,
            Hint::BtiJ => 36,
        }
    }

    /// The instruction's own name.
    fn name(self) -> &'static str {
        match self {
            Hint::BtiC => "bti c",
            Hint::BtiJ => "bti j",
            Hint::Paciasp => "paciasp",
            Hint::Pacibsp => "pacibsp",
            Hint::Autiasp => "autiasp",
            Hint::Autibsp => "autibsp",
            Hint::Xpaclri => "xpaclri",
        }
    }
}

/// AArch64 Low-level IR instruction
#[derive(Debug, Clone)]
pub enum Aarch64Inst {
    Madd {
        size: OperandSize,
        dst: Reg,
        src: Reg,
        factor: Reg,
        addend: Reg,
    },
    Ubfx {
        size: OperandSize,
        dst: Reg,
        src: Reg,
        lsb: u32,
        width: u32,
    },
    /// x + (x << shift), with no intermediate register.
    ScaleAdd {
        size: OperandSize,
        src: Reg,
        shift: u8,
        dst: Reg,
    },
    // ========================================================================
    // Data Movement
    // ========================================================================
    /// MOV - Move register or immediate
    Mov {
        size: OperandSize,
        src: GpOperand,
        dst: Reg,
    },

    /// LDR - Load register
    Ldr {
        size: OperandSize,
        addr: MemAddr,
        dst: Reg,
    },

    /// LDRSB/LDRSH/LDRSW - Load register with sign extension
    Ldrs {
        src_size: OperandSize,
        dst_size: OperandSize,
        addr: MemAddr,
        dst: Reg,
    },

    /// STR - Store register
    Str {
        size: OperandSize,
        src: Reg,
        addr: MemAddr,
    },

    /// LDP - Load pair of registers
    Ldp {
        size: OperandSize,
        addr: MemAddr,
        dst1: Reg,
        dst2: Reg,
    },

    /// STP - Store pair of registers
    Stp {
        size: OperandSize,
        src1: Reg,
        src2: Reg,
        addr: MemAddr,
    },

    /// ADRP - Form PC-relative address to 4KB page
    Adrp {
        sym: Symbol,
        dst: Reg,
    },

    /// ADRP for GOT access (macOS only)
    /// Emits: adrp dst, sym@GOTPAGE
    AdrpGotPage {
        sym: Symbol,
        dst: Reg,
    },

    /// ADD with symbol page offset (used with ADRP)
    /// macOS: add dst, base, symbol@PAGEOFF
    /// Linux: add dst, base, :lo12:symbol
    AddSymOffset {
        sym: Symbol,
        base: Reg,
        dst: Reg,
    },

    /// LDR with symbol page offset (used with ADRP)
    /// macOS: ldr dst, [base, symbol@PAGEOFF]
    /// Linux: ldr dst, [base, :lo12:symbol]
    LdrSymOffset {
        size: OperandSize,
        sym: Symbol,
        base: Reg,
        dst: Reg,
    },

    /// LDR with GOT page offset (macOS only, for external symbols)
    /// Emits: ldr dst, [base, sym@GOTPAGEOFF]
    LdrSymGotPageOff {
        sym: Symbol,
        base: Reg,
        dst: Reg,
    },

    /// MRS - Move system register to general-purpose register
    /// Used for TLS: mrs dst, tpidr_el0
    Mrs {
        sysreg: &'static str,
        dst: Reg,
    },

    /// TLS Local Exec: add dst, base, :tprel_hi12:sym
    AddTprelHi12 {
        sym: Symbol,
        base: Reg,
        dst: Reg,
    },

    /// TLS Local Exec: add dst, base, :tprel_lo12_nc:sym
    AddTprelLo12Nc {
        sym: Symbol,
        base: Reg,
        dst: Reg,
    },

    /// TLS descriptor (dynamic model): adrp dst, :tlsdesc:sym
    AdrpTlsdesc {
        sym: Symbol,
        dst: Reg,
    },

    /// TLS descriptor: ldr dst, [base, #:tlsdesc_lo12:sym] -- the resolver
    /// entry point held in the descriptor.
    LdrTlsdescLo12 {
        sym: Symbol,
        base: Reg,
        dst: Reg,
    },

    /// TLS descriptor: add dst, base, :tlsdesc_lo12:sym -- completes the
    /// descriptor address, which the resolver takes in x0.
    AddTlsdescLo12 {
        sym: Symbol,
        base: Reg,
        dst: Reg,
    },

    /// `.tlsdesccall sym` -- marks the `blr` that follows, which the linker
    /// needs in order to relax the sequence to a static model.
    TlsdescCall {
        sym: Symbol,
    },

    /// `blr reg` -- indirect call. Used here to invoke a TLS descriptor
    /// resolver, which preserves every register but x0 and the link register.
    Blr {
        reg: Reg,
    },

    /// TLS Initial Exec: `adrp dst, :gottprel:sym` -- the page of the GOT entry
    /// holding `sym`'s offset from the thread pointer. (`gottpoff` is x86-64's
    /// name for the same thing; GNU as rejects it here.)
    AdrpGottprel {
        sym: Symbol,
        dst: Reg,
    },

    /// TLS Initial Exec: `ldr dst, [base, #:gottprel_lo12:sym]` -- the offset
    /// itself, from that GOT entry.
    LdrGottprelLo12 {
        sym: Symbol,
        base: Reg,
        dst: Reg,
    },

    /// Mach-O thread-local variable: `adrp dst, sym@TLVPPAGE` -- the page of
    /// the pointer to `sym`'s TLV descriptor.
    AdrpTlvpPage {
        sym: Symbol,
        dst: Reg,
    },

    /// Mach-O thread-local variable: `ldr dst, [base, sym@TLVPPAGEOFF]` --
    /// the descriptor's address, which the getter takes in x0.
    LdrTlvpPageOff {
        sym: Symbol,
        base: Reg,
        dst: Reg,
    },

    // ========================================================================
    // Integer Arithmetic
    // ========================================================================
    /// ADD - Add
    Add {
        size: OperandSize,
        src1: Reg,
        src2: GpOperand,
        dst: Reg,
    },

    /// SUB - Subtract
    Sub {
        size: OperandSize,
        src1: Reg,
        src2: GpOperand,
        dst: Reg,
    },

    /// MUL - Multiply
    Mul {
        size: OperandSize,
        src1: Reg,
        src2: Reg,
        dst: Reg,
    },

    /// SDIV - Signed divide
    Sdiv {
        size: OperandSize,
        src1: Reg,
        src2: Reg,
        dst: Reg,
    },

    /// UDIV - Unsigned divide
    Udiv {
        size: OperandSize,
        src1: Reg,
        src2: Reg,
        dst: Reg,
    },

    /// MSUB - Multiply-subtract (for modulo: r = a - (a/b)*b)
    Msub {
        size: OperandSize,
        mul1: Reg,
        mul2: Reg,
        sub: Reg,
        dst: Reg,
    },

    /// NEG - Negate
    Neg {
        size: OperandSize,
        src: Reg,
        dst: Reg,
    },

    // ========================================================================
    // Bitwise Operations
    // ========================================================================
    /// AND - Bitwise AND
    And {
        size: OperandSize,
        src1: Reg,
        src2: GpOperand,
        dst: Reg,
    },

    /// ORR - Bitwise OR
    Orr {
        size: OperandSize,
        src1: Reg,
        src2: GpOperand,
        dst: Reg,
    },

    /// EOR - Bitwise exclusive OR
    Eor {
        size: OperandSize,
        src1: Reg,
        src2: GpOperand,
        dst: Reg,
    },

    /// MVN - Bitwise NOT (move NOT)
    Mvn {
        size: OperandSize,
        src: Reg,
        dst: Reg,
    },

    /// LSL - Logical shift left
    Lsl {
        size: OperandSize,
        src: Reg,
        amount: GpOperand,
        dst: Reg,
    },

    /// LSR - Logical shift right
    Lsr {
        size: OperandSize,
        src: Reg,
        amount: GpOperand,
        dst: Reg,
    },
    Ror {
        size: OperandSize,
        src: Reg,
        amount: GpOperand,
        dst: Reg,
    },

    /// ASR - Arithmetic shift right
    Asr {
        size: OperandSize,
        src: Reg,
        amount: GpOperand,
        dst: Reg,
    },

    /// REV - Reverse bytes (byte swap)
    Rev {
        size: OperandSize,
        src: Reg,
        dst: Reg,
    },

    /// REV16 - Reverse bytes in halfwords
    Rev16 {
        size: OperandSize,
        src: Reg,
        dst: Reg,
    },

    /// RBIT - Reverse bits in register
    Rbit {
        size: OperandSize,
        src: Reg,
        dst: Reg,
    },

    /// CLZ - Count leading zeros
    Clz {
        size: OperandSize,
        src: Reg,
        dst: Reg,
    },

    // ========================================================================
    // Comparison and Conditional
    // ========================================================================
    /// CMP - Compare (sets flags based on dst - src)
    Cmp {
        size: OperandSize,
        src1: Reg,
        src2: GpOperand,
    },

    /// CSET - Conditional set (set to 1 if condition true, else 0)
    Cset {
        cond: CondCode,
        dst: Reg,
    },

    /// CSEL - Conditional select
    Csel {
        size: OperandSize,
        cond: CondCode,
        src_true: Reg,
        src_false: Reg,
        dst: Reg,
    },

    // ========================================================================
    // Sign/Zero Extension
    // ========================================================================
    /// SXTB - Sign extend byte to word/doubleword
    Sxtb {
        dst_size: OperandSize,
        src: Reg,
        dst: Reg,
    },

    /// SXTH - Sign extend halfword to word/doubleword
    Sxth {
        dst_size: OperandSize,
        src: Reg,
        dst: Reg,
    },

    /// SXTW - Sign extend word to doubleword
    Sxtw {
        src: Reg,
        dst: Reg,
    },

    /// UXTB - Zero extend byte (AND with 0xFF)
    Uxtb {
        src: Reg,
        dst: Reg,
    },

    /// UXTH - Zero extend halfword (AND with 0xFFFF)
    Uxth {
        src: Reg,
        dst: Reg,
    },

    // ========================================================================
    // Control Flow
    // ========================================================================
    /// Range-checked dispatch to one local block per index.
    JumpTable(Label, Vec<Label>, Reg),
    /// B - Unconditional branch
    B {
        target: Label,
    },

    /// BR - indirect branch through a register (GNU computed goto)
    BrReg {
        reg: Reg,
    },

    /// B.cond - Conditional branch
    BCond {
        cond: CondCode,
        target: Label,
    },

    /// CBNZ - Compare and Branch if Not Zero
    /// Used for atomic LL/SC retry loops
    Cbnz {
        size: OperandSize,
        src: Reg,
        target: Label,
    },

    /// A `BCond` whose target is past the +-1 MiB `b.cond` reaches: the
    /// inverse condition skips an unconditional `b`, which reaches +-128 MiB.
    /// Only `relax.rs` builds it, in place of the `BCond` it replaces.
    BCondFar {
        cond: CondCode,
        target: Label,
    },

    /// A `Cbnz` past its +-1 MiB range, relaxed the same way: `cbz` over `b`.
    CbnzFar {
        size: OperandSize,
        src: Reg,
        target: Label,
    },

    /// BL - Branch with link (function call)
    Bl {
        target: CallTarget<Reg>,
    },

    /// RET - Return from subroutine
    Ret,

    /// A branch-protection instruction, in the hint space so that a
    /// processor without the feature runs it as a `nop`.
    Hint(Hint),

    /// BRK - Software breakpoint (trap)
    /// Used for __builtin_unreachable() to signal unreachable code
    Brk {
        imm: u16,
    },

    // ========================================================================
    // Floating-Point (Scalar)
    // ========================================================================
    /// FMOV - FP move (between FP regs or GP<->FP)
    FmovReg {
        size: FpFormat,
        src: VReg,
        dst: VReg,
    },

    /// FMOV - Move from GP to FP register
    FmovFromGp {
        size: FpFormat,
        src: Reg,
        dst: VReg,
    },

    /// FMOV - Move from FP to GP register
    /// INS Vd.D[lane], Xn — insert a 64-bit GP value into a vector lane.
    ///
    /// The only way to build a 128-bit value in a V register from general
    /// registers: `fmov` covers lane 0, this covers lane 1.
    InsGpToVecD {
        lane: u8,
        src: Reg,
        dst: VReg,
    },

    /// UMOV Xd, Vn.D[lane] — read a 64-bit vector lane into a GP register,
    /// the inverse of `InsGpToVecD`.
    UmovVecDToGp {
        lane: u8,
        src: VReg,
        dst: Reg,
    },

    FmovToGp {
        size: FpFormat,
        src: VReg,
        dst: Reg,
    },

    /// LDR (FP) - Load FP register
    LdrFp {
        size: FpFormat,
        addr: MemAddr,
        dst: VReg,
    },

    /// LDR (FP) with symbol page offset (used with ADRP for global FP loads)
    /// macOS: ldr dst, [base, symbol@PAGEOFF]
    /// Linux: ldr dst, [base, :lo12:symbol]
    LdrFpSymOffset {
        size: FpFormat,
        sym: Symbol,
        base: Reg,
        dst: VReg,
    },

    /// STR (FP) - Store FP register
    StrFp {
        size: FpFormat,
        src: VReg,
        addr: MemAddr,
    },

    /// STP (FP) - Store pair of FP registers (for callee-saved register saves)
    StpFp {
        size: FpFormat,
        src1: VReg,
        src2: VReg,
        addr: MemAddr,
    },

    /// LDP (FP) - Load pair of FP registers (for callee-saved register restores)
    LdpFp {
        size: FpFormat,
        addr: MemAddr,
        dst1: VReg,
        dst2: VReg,
    },

    /// FADD - FP add
    Fadd {
        size: FpFormat,
        src1: VReg,
        src2: VReg,
        dst: VReg,
    },

    /// FSUB - FP subtract
    Fsub {
        size: FpFormat,
        src1: VReg,
        src2: VReg,
        dst: VReg,
    },

    /// FMUL - FP multiply
    Fmul {
        size: FpFormat,
        src1: VReg,
        src2: VReg,
        dst: VReg,
    },

    /// FDIV - FP divide
    Fdiv {
        size: FpFormat,
        src1: VReg,
        src2: VReg,
        dst: VReg,
    },

    /// FMINNM - FP minimum, a quiet NaN operand ignored for the other
    Fminnm {
        size: FpFormat,
        src1: VReg,
        src2: VReg,
        dst: VReg,
    },

    /// FMAXNM - FP maximum, a quiet NaN operand ignored for the other
    Fmaxnm {
        size: FpFormat,
        src1: VReg,
        src2: VReg,
        dst: VReg,
    },

    /// FMADD - fused multiply-add: dst = src1 * src2 + addend, rounded once
    Fmadd {
        size: FpFormat,
        src1: VReg,
        src2: VReg,
        addend: VReg,
        dst: VReg,
    },

    /// FNEG - FP negate
    Fneg {
        size: FpFormat,
        src: VReg,
        dst: VReg,
    },

    /// FABS - FP absolute value
    Fabs {
        size: FpFormat,
        src: VReg,
        dst: VReg,
    },

    /// FSQRT - FP square root
    Fsqrt {
        size: FpFormat,
        src: VReg,
        dst: VReg,
    },

    /// FRINTM/FRINTP/FRINTZ/FRINTA/FRINTX/FRINTI - round to an integral
    /// value, in the direction `how` names
    Frint {
        how: IntegralRounding,
        size: FpFormat,
        src: VReg,
        dst: VReg,
    },

    /// FCMPE or FCMP - FP compare, raising invalid for a quiet NaN or not,
    /// as `nan` says. NZCV is the same either way.
    Fcmp {
        nan: NanCompare,
        size: FpFormat,
        src1: VReg,
        src2: VReg,
    },

    /// FCMP with zero
    FcmpZero {
        size: FpFormat,
        src: VReg,
    },

    /// SCVTF - Signed int to FP
    Scvtf {
        int_size: OperandSize,
        fp_size: FpFormat,
        src: Reg,
        dst: VReg,
    },

    /// UCVTF - Unsigned int to FP
    Ucvtf {
        int_size: OperandSize,
        fp_size: FpFormat,
        src: Reg,
        dst: VReg,
    },

    /// FCVTZS - FP to signed int (truncate toward zero)
    Fcvtzs {
        fp_size: FpFormat,
        int_size: OperandSize,
        src: VReg,
        dst: Reg,
    },

    /// FCVTAS - FP to signed int, to nearest with ties away from zero:
    /// `lround`
    Fcvtas {
        fp_size: FpFormat,
        int_size: OperandSize,
        src: VReg,
        dst: Reg,
    },

    /// FCVTZU - FP to unsigned int (truncate toward zero)
    Fcvtzu {
        fp_size: FpFormat,
        int_size: OperandSize,
        src: VReg,
        dst: Reg,
    },

    /// FCVT - FP to FP (size conversion)
    Fcvt {
        src_size: FpFormat,
        dst_size: FpFormat,
        src: VReg,
        dst: VReg,
    },

    // ========================================================================
    // SIMD/NEON Instructions for population count
    // ========================================================================
    /// A lane-wise NEON operation on whole vector registers:
    /// `op dst, src1[, src2]`, every register at the arrangement `arr`.
    Neon {
        op: NeonOp,
        arr: Arrangement,
        src1: VReg,
        src2: Option<VReg>,
        dst: VReg,
    },

    /// TBL: each byte of `dst` the byte of the table -- `table`, then
    /// `second` (the register after it) when there is one -- that the same
    /// byte of `index` numbers, or zero for an index past the table. `wide`
    /// is the sixteen-byte form, else eight.
    NeonTbl {
        table: VReg,
        second: Option<VReg>,
        index: VReg,
        dst: VReg,
        wide: bool,
    },

    /// DUP from a general register: every lane of `dst` the low bits of
    /// `src`.
    NeonDupGp {
        arr: Arrangement,
        src: Reg,
        dst: VReg,
    },

    /// DUP from an element: every lane of `dst` lane 0 of `src`.
    NeonDupLane {
        arr: Arrangement,
        src: VReg,
        dst: VReg,
    },

    /// CNT - Count set bits per byte in vector
    /// Used for __builtin_popcount: counts 1-bits in each byte of a vector
    Cnt {
        /// Source vector register
        src: VReg,
        /// Destination vector register
        dst: VReg,
    },

    /// ADDV - Add across vector
    /// Sums all elements in a vector and places result in scalar
    /// For popcount: sums the per-byte bit counts from CNT
    Addv {
        /// Source vector register
        src: VReg,
        /// Destination (scalar in vector register)
        dst: VReg,
    },

    // ========================================================================
    // Atomic Operations (ARMv8.1 LSE - Large System Extensions)
    // ========================================================================
    /// LDAR - Load-Acquire Register
    /// Atomic load with acquire semantics
    Ldar {
        size: OperandSize,
        addr: MemAddr,
        dst: Reg,
    },

    /// STLR - Store-Release Register
    /// Atomic store with release semantics
    Stlr {
        size: OperandSize,
        src: Reg,
        addr: MemAddr,
    },

    /// LDXR, or LDAXR when `acquire` - Load Exclusive Register (LL/SC
    /// baseline ARMv8.0). Used for atomic read-modify-write operations
    Ldxr {
        acquire: bool,
        size: OperandSize,
        addr: MemAddr,
        dst: Reg,
    },

    /// STXR, or STLXR when `release` - Store Exclusive Register (LL/SC
    /// baseline ARMv8.0). Returns 0 on success, 1 on failure (exclusive
    /// monitor lost)
    Stxr {
        release: bool,
        size: OperandSize,
        src: Reg,
        addr: MemAddr,
        status: Reg, // W register for status (0=success, 1=fail)
    },

    /// DMB - Data Memory Barrier
    /// Ensures ordering of memory accesses
    Dmb {
        /// Barrier option: ish (inner shareable), ishld, ishst, sy, etc.
        option: DmbOption,
    },

    // ========================================================================
    // 128-bit Integer (Int128) Operations
    // ========================================================================
    /// ADDS - Add and set flags (used for 128-bit add: lo half)
    Adds {
        size: OperandSize,
        src1: Reg,
        src2: GpOperand,
        dst: Reg,
    },

    /// ADC - Add with carry (used for 128-bit add: hi half)
    Adc {
        size: OperandSize,
        src1: Reg,
        src2: Reg,
        dst: Reg,
    },

    /// SUBS - Subtract and set flags (used for 128-bit sub: lo half)
    Subs {
        size: OperandSize,
        src1: Reg,
        src2: GpOperand,
        dst: Reg,
    },

    /// SBC - Subtract with carry (used for 128-bit sub: hi half)
    Sbc {
        size: OperandSize,
        src1: Reg,
        src2: Reg,
        dst: Reg,
    },

    /// UMULH - Unsigned multiply high (upper 64 bits of 64x64->128 multiply)
    Umulh {
        src1: Reg,
        src2: Reg,
        dst: Reg,
    },

    // ========================================================================
    // Directives (Architecture-Independent)
    // ========================================================================
    /// Assembler directives (labels, sections, CFI, .loc, data, etc.)
    Directive(Directive),
}

/// DMB (Data Memory Barrier) options
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DmbOption {
    /// Inner Shareable full barrier
    Ish,
    /// Inner Shareable load barrier
    Ishld,
}

// LirInst Implementation

crate::arch::lir::impl_lir!(Aarch64Inst, B, BCond, cond);

/// How an AArch64 immediate materialization (`Mov { src: Imm(..) }`) is
/// encoded. Shared between instruction counting (branch relaxation) and
/// assembly emission so the two can never disagree.
#[derive(Clone, Copy)]
enum MovImmPlan {
    Zero,
    MovZ(u16, u8),
    MovN(u16, u8),
    Bitmask(u64),
    Chain {
        use_movn: bool,
        first_imm: u16,
        first_shift: u8,
        movks: [(u16, u8); 3],
        movk_len: usize,
    },
}

impl MovImmPlan {
    fn insn_count(self) -> u32 {
        match self {
            MovImmPlan::Zero
            | MovImmPlan::MovZ(_, _)
            | MovImmPlan::MovN(_, _)
            | MovImmPlan::Bitmask(_) => 1,
            MovImmPlan::Chain { movk_len, .. } => 1 + movk_len as u32,
        }
    }
}

impl Aarch64Inst {
    /// If this instruction is a range-limited conditional branch (`b.cond` or
    /// `cbnz`) subject to branch relaxation, return its target label.
    ///
    /// Exhaustive over all `Aarch64Inst` variants so any new PC-relative
    /// conditional branch cannot silently bypass range relaxation.
    pub fn cond_branch_target(&self) -> Option<&Label> {
        match self {
            Aarch64Inst::BCond { target, .. } | Aarch64Inst::Cbnz { target, .. } => Some(target),
            Aarch64Inst::Mov { .. }
            | Aarch64Inst::Ldr { .. }
            | Aarch64Inst::Ldrs { .. }
            | Aarch64Inst::Str { .. }
            | Aarch64Inst::Ldp { .. }
            | Aarch64Inst::Stp { .. }
            | Aarch64Inst::Adrp { .. }
            | Aarch64Inst::AdrpGotPage { .. }
            | Aarch64Inst::AddSymOffset { .. }
            | Aarch64Inst::LdrSymOffset { .. }
            | Aarch64Inst::LdrSymGotPageOff { .. }
            | Aarch64Inst::Mrs { .. }
            | Aarch64Inst::AddTprelHi12 { .. }
            | Aarch64Inst::AddTprelLo12Nc { .. }
            | Aarch64Inst::AdrpTlsdesc { .. }
            | Aarch64Inst::LdrTlsdescLo12 { .. }
            | Aarch64Inst::AddTlsdescLo12 { .. }
            | Aarch64Inst::TlsdescCall { .. }
            | Aarch64Inst::Blr { .. }
            | Aarch64Inst::AdrpGottprel { .. }
            | Aarch64Inst::LdrGottprelLo12 { .. }
            | Aarch64Inst::AdrpTlvpPage { .. }
            | Aarch64Inst::LdrTlvpPageOff { .. }
            | Aarch64Inst::Add { .. }
            | Aarch64Inst::Sub { .. }
            | Aarch64Inst::Ubfx { .. }
            | Aarch64Inst::Madd { .. }
            | Aarch64Inst::ScaleAdd { .. }
            | Aarch64Inst::Mul { .. }
            | Aarch64Inst::Sdiv { .. }
            | Aarch64Inst::Udiv { .. }
            | Aarch64Inst::Msub { .. }
            | Aarch64Inst::Neg { .. }
            | Aarch64Inst::And { .. }
            | Aarch64Inst::Orr { .. }
            | Aarch64Inst::Eor { .. }
            | Aarch64Inst::Mvn { .. }
            | Aarch64Inst::Lsl { .. }
            | Aarch64Inst::Lsr { .. }
            | Aarch64Inst::Ror { .. }
            | Aarch64Inst::Asr { .. }
            | Aarch64Inst::Rev { .. }
            | Aarch64Inst::Rev16 { .. }
            | Aarch64Inst::Rbit { .. }
            | Aarch64Inst::Clz { .. }
            | Aarch64Inst::Cmp { .. }
            | Aarch64Inst::Cset { .. }
            | Aarch64Inst::Csel { .. }
            | Aarch64Inst::Sxtb { .. }
            | Aarch64Inst::Sxth { .. }
            | Aarch64Inst::Sxtw { .. }
            | Aarch64Inst::Uxtb { .. }
            | Aarch64Inst::Uxth { .. }
            | Aarch64Inst::JumpTable(..)
            | Aarch64Inst::B { .. }
            | Aarch64Inst::BrReg { .. }
            | Aarch64Inst::BCondFar { .. }
            | Aarch64Inst::CbnzFar { .. }
            | Aarch64Inst::Bl { .. }
            | Aarch64Inst::Ret
            | Aarch64Inst::Hint(_)
            | Aarch64Inst::Brk { .. }
            | Aarch64Inst::FmovReg { .. }
            | Aarch64Inst::FmovFromGp { .. }
            | Aarch64Inst::InsGpToVecD { .. }
            | Aarch64Inst::UmovVecDToGp { .. }
            | Aarch64Inst::FmovToGp { .. }
            | Aarch64Inst::LdrFp { .. }
            | Aarch64Inst::LdrFpSymOffset { .. }
            | Aarch64Inst::StrFp { .. }
            | Aarch64Inst::StpFp { .. }
            | Aarch64Inst::LdpFp { .. }
            | Aarch64Inst::Fadd { .. }
            | Aarch64Inst::Fsub { .. }
            | Aarch64Inst::Fmul { .. }
            | Aarch64Inst::Fdiv { .. }
            | Aarch64Inst::Fminnm { .. }
            | Aarch64Inst::Fmaxnm { .. }
            | Aarch64Inst::Fmadd { .. }
            | Aarch64Inst::Fneg { .. }
            | Aarch64Inst::Fabs { .. }
            | Aarch64Inst::Fsqrt { .. }
            | Aarch64Inst::Frint { .. }
            | Aarch64Inst::Fcmp { .. }
            | Aarch64Inst::FcmpZero { .. }
            | Aarch64Inst::Scvtf { .. }
            | Aarch64Inst::Ucvtf { .. }
            | Aarch64Inst::Fcvtzs { .. }
            | Aarch64Inst::Fcvtas { .. }
            | Aarch64Inst::Fcvtzu { .. }
            | Aarch64Inst::Fcvt { .. }
            | Aarch64Inst::Neon { .. }
            | Aarch64Inst::NeonTbl { .. }
            | Aarch64Inst::NeonDupGp { .. }
            | Aarch64Inst::NeonDupLane { .. }
            | Aarch64Inst::Cnt { .. }
            | Aarch64Inst::Addv { .. }
            | Aarch64Inst::Ldar { .. }
            | Aarch64Inst::Stlr { .. }
            | Aarch64Inst::Ldxr { .. }
            | Aarch64Inst::Stxr { .. }
            | Aarch64Inst::Dmb { .. }
            | Aarch64Inst::Adds { .. }
            | Aarch64Inst::Adc { .. }
            | Aarch64Inst::Subs { .. }
            | Aarch64Inst::Sbc { .. }
            | Aarch64Inst::Umulh { .. }
            | Aarch64Inst::Directive(_) => None,
        }
    }

    /// Exact byte length of this instruction in the text section, without
    /// formatting it to assembly text. Only raw inline-asm directives return
    /// [`crate::arch::lir::EncodedLen::AsmText`].
    pub fn encoded_len(&self, target: &Target) -> crate::arch::lir::EncodedLen<'_> {
        use crate::arch::lir::EncodedLen;
        match self {
            Aarch64Inst::Directive(dir) => dir.encoded_len(target),
            // `.tlsdesccall sym` is an assembler relocation hint (0 bytes).
            Aarch64Inst::TlsdescCall { .. } => EncodedLen::Exact(0),
            // Far conditional branches emit two instructions (`b.<inv> .+8; b L`).
            Aarch64Inst::BCondFar { .. } | Aarch64Inst::CbnzFar { .. } => EncodedLen::Exact(8),
            // Immediate `Mov` expands to 1..=4 `movz`/`movk` instructions.
            Aarch64Inst::Mov {
                size,
                src: GpOperand::Imm(v),
                ..
            } => EncodedLen::Exact(4 * Self::mov_imm_insn_count(size.bits().max(32), *v as u64)),
            // ADR, ADD, BR and one branch instruction per table entry.
            Aarch64Inst::JumpTable(_, entries, _) => {
                EncodedLen::Exact(4 * (3 + entries.len() as u32))
            }
            // Every other typed AArch64 instruction is a single 4-byte word.
            Aarch64Inst::Mov { .. }
            | Aarch64Inst::Ldr { .. }
            | Aarch64Inst::Ldrs { .. }
            | Aarch64Inst::Str { .. }
            | Aarch64Inst::Ldp { .. }
            | Aarch64Inst::Stp { .. }
            | Aarch64Inst::Adrp { .. }
            | Aarch64Inst::AdrpGotPage { .. }
            | Aarch64Inst::AddSymOffset { .. }
            | Aarch64Inst::LdrSymOffset { .. }
            | Aarch64Inst::LdrSymGotPageOff { .. }
            | Aarch64Inst::Mrs { .. }
            | Aarch64Inst::AddTprelHi12 { .. }
            | Aarch64Inst::AddTprelLo12Nc { .. }
            | Aarch64Inst::AdrpTlsdesc { .. }
            | Aarch64Inst::LdrTlsdescLo12 { .. }
            | Aarch64Inst::AddTlsdescLo12 { .. }
            | Aarch64Inst::Blr { .. }
            | Aarch64Inst::AdrpGottprel { .. }
            | Aarch64Inst::LdrGottprelLo12 { .. }
            | Aarch64Inst::AdrpTlvpPage { .. }
            | Aarch64Inst::LdrTlvpPageOff { .. }
            | Aarch64Inst::Add { .. }
            | Aarch64Inst::Sub { .. }
            | Aarch64Inst::Ubfx { .. }
            | Aarch64Inst::Madd { .. }
            | Aarch64Inst::ScaleAdd { .. }
            | Aarch64Inst::Mul { .. }
            | Aarch64Inst::Sdiv { .. }
            | Aarch64Inst::Udiv { .. }
            | Aarch64Inst::Msub { .. }
            | Aarch64Inst::Neg { .. }
            | Aarch64Inst::And { .. }
            | Aarch64Inst::Orr { .. }
            | Aarch64Inst::Eor { .. }
            | Aarch64Inst::Mvn { .. }
            | Aarch64Inst::Lsl { .. }
            | Aarch64Inst::Lsr { .. }
            | Aarch64Inst::Ror { .. }
            | Aarch64Inst::Asr { .. }
            | Aarch64Inst::Rev { .. }
            | Aarch64Inst::Rev16 { .. }
            | Aarch64Inst::Rbit { .. }
            | Aarch64Inst::Clz { .. }
            | Aarch64Inst::Cmp { .. }
            | Aarch64Inst::Cset { .. }
            | Aarch64Inst::Csel { .. }
            | Aarch64Inst::Sxtb { .. }
            | Aarch64Inst::Sxth { .. }
            | Aarch64Inst::Sxtw { .. }
            | Aarch64Inst::Uxtb { .. }
            | Aarch64Inst::Uxth { .. }
            | Aarch64Inst::B { .. }
            | Aarch64Inst::BrReg { .. }
            | Aarch64Inst::BCond { .. }
            | Aarch64Inst::Cbnz { .. }
            | Aarch64Inst::Bl { .. }
            | Aarch64Inst::Ret
            | Aarch64Inst::Hint(_)
            | Aarch64Inst::Brk { .. }
            | Aarch64Inst::FmovReg { .. }
            | Aarch64Inst::FmovFromGp { .. }
            | Aarch64Inst::InsGpToVecD { .. }
            | Aarch64Inst::UmovVecDToGp { .. }
            | Aarch64Inst::FmovToGp { .. }
            | Aarch64Inst::LdrFp { .. }
            | Aarch64Inst::LdrFpSymOffset { .. }
            | Aarch64Inst::StrFp { .. }
            | Aarch64Inst::StpFp { .. }
            | Aarch64Inst::LdpFp { .. }
            | Aarch64Inst::Fadd { .. }
            | Aarch64Inst::Fsub { .. }
            | Aarch64Inst::Fmul { .. }
            | Aarch64Inst::Fdiv { .. }
            | Aarch64Inst::Fminnm { .. }
            | Aarch64Inst::Fmaxnm { .. }
            | Aarch64Inst::Fmadd { .. }
            | Aarch64Inst::Fneg { .. }
            | Aarch64Inst::Fabs { .. }
            | Aarch64Inst::Fsqrt { .. }
            | Aarch64Inst::Frint { .. }
            | Aarch64Inst::Fcmp { .. }
            | Aarch64Inst::FcmpZero { .. }
            | Aarch64Inst::Scvtf { .. }
            | Aarch64Inst::Ucvtf { .. }
            | Aarch64Inst::Fcvtzs { .. }
            | Aarch64Inst::Fcvtas { .. }
            | Aarch64Inst::Fcvtzu { .. }
            | Aarch64Inst::Fcvt { .. }
            | Aarch64Inst::Neon { .. }
            | Aarch64Inst::NeonTbl { .. }
            | Aarch64Inst::NeonDupGp { .. }
            | Aarch64Inst::NeonDupLane { .. }
            | Aarch64Inst::Cnt { .. }
            | Aarch64Inst::Addv { .. }
            | Aarch64Inst::Ldar { .. }
            | Aarch64Inst::Stlr { .. }
            | Aarch64Inst::Ldxr { .. }
            | Aarch64Inst::Stxr { .. }
            | Aarch64Inst::Dmb { .. }
            | Aarch64Inst::Adds { .. }
            | Aarch64Inst::Adc { .. }
            | Aarch64Inst::Subs { .. }
            | Aarch64Inst::Sbc { .. }
            | Aarch64Inst::Umulh { .. } => EncodedLen::Exact(4),
        }
    }

    /// Number of 4-byte instructions [`Self::emit_mov_imm`] emits for `(sz, v)`.
    fn mov_imm_insn_count(sz: u32, v: u64) -> u32 {
        Self::plan_mov_imm(sz, v).insn_count()
    }
}

// EmitAsm Implementation

impl EmitAsm for Aarch64Inst {
    fn emit(&self, target: &Target, out: &mut String) {
        match self {
            // Data Movement
            Aarch64Inst::Mov { size, src, dst } => Self::emit_mov(size, src, dst, out),

            Aarch64Inst::Ldr { size, addr, dst } => {
                let insn = match size {
                    OperandSize::B8 => "ldrb",
                    OperandSize::B16 => "ldrh",
                    _ => "ldr",
                };
                let reg = dst.name_for_size(size.bits().max(32));
                let _ = writeln!(out, "    {} {}, {}", insn, reg, addr.format());
            }

            Aarch64Inst::Ldrs {
                src_size,
                dst_size,
                addr,
                dst,
            } => Self::emit_ldrs(src_size, dst_size, addr, dst, out),
            Aarch64Inst::Str { size, src, addr } => {
                let insn = match size {
                    OperandSize::B8 => "strb",
                    OperandSize::B16 => "strh",
                    _ => "str",
                };
                let reg = src.name_for_size(size.bits().max(32));
                let _ = writeln!(out, "    {} {}, {}", insn, reg, addr.format());
            }

            Aarch64Inst::Ldp {
                size,
                addr,
                dst1,
                dst2,
            } => {
                let sz = size.bits().max(32);
                let _ = writeln!(
                    out,
                    "    ldp {}, {}, {}",
                    dst1.name_for_size(sz),
                    dst2.name_for_size(sz),
                    addr.format()
                );
            }

            Aarch64Inst::Stp {
                size,
                src1,
                src2,
                addr,
            } => {
                let sz = size.bits().max(32);
                let _ = writeln!(
                    out,
                    "    stp {}, {}, {}",
                    src1.name_for_size(sz),
                    src2.name_for_size(sz),
                    addr.format()
                );
            }

            Aarch64Inst::Adrp { sym, dst } => Self::emit_adrp(sym, dst, target, out),
            Aarch64Inst::AdrpGotPage { sym, dst } => {
                Self::emit_adrp_got_page(sym, dst, target, out)
            }
            Aarch64Inst::AddSymOffset { sym, base, dst } => {
                Self::emit_add_sym_offset(sym, base, dst, target, out)
            }
            Aarch64Inst::LdrSymOffset {
                size,
                sym,
                base,
                dst,
            } => Self::emit_ldr_sym_offset(size, sym, base, dst, target, out),
            Aarch64Inst::LdrSymGotPageOff { sym, base, dst } => {
                Self::emit_ldr_sym_got_page_off(sym, base, dst, target, out)
            }
            // TLS Instructions
            Aarch64Inst::Mrs { sysreg, dst } => {
                let _ = writeln!(out, "    mrs {}, {}", dst.name64(), sysreg);
            }

            Aarch64Inst::AddTprelHi12 { sym, base, dst } => {
                let sym_name = sym.format_for_target(target);
                let _ = writeln!(
                    out,
                    "    add {}, {}, :tprel_hi12:{}",
                    dst.name64(),
                    base.name64(),
                    sym_name
                );
            }

            Aarch64Inst::AddTprelLo12Nc { sym, base, dst } => {
                let sym_name = sym.format_for_target(target);
                let _ = writeln!(
                    out,
                    "    add {}, {}, :tprel_lo12_nc:{}",
                    dst.name64(),
                    base.name64(),
                    sym_name
                );
            }

            Aarch64Inst::AdrpTlsdesc { sym, dst } => {
                let _ = writeln!(out, "    adrp {}, :tlsdesc:{}", dst.name64(), sym.name);
            }
            Aarch64Inst::LdrTlsdescLo12 { sym, base, dst } => {
                let _ = writeln!(
                    out,
                    "    ldr {}, [{}, #:tlsdesc_lo12:{}]",
                    dst.name64(),
                    base.name64(),
                    sym.name
                );
            }
            Aarch64Inst::AddTlsdescLo12 { sym, base, dst } => {
                let _ = writeln!(
                    out,
                    "    add {}, {}, :tlsdesc_lo12:{}",
                    dst.name64(),
                    base.name64(),
                    sym.name
                );
            }
            Aarch64Inst::TlsdescCall { sym } => {
                let _ = writeln!(out, "    .tlsdesccall {}", sym.name);
            }
            Aarch64Inst::Blr { reg } => Self::emit_branch_reg("blr", reg, out),
            Aarch64Inst::BrReg { reg } => Self::emit_branch_reg("br", reg, out),
            Aarch64Inst::AdrpGottprel { sym, dst } => {
                let sym_name = sym.format_for_target(target);
                let _ = writeln!(out, "    adrp {}, :gottprel:{}", dst.name64(), sym_name);
            }

            Aarch64Inst::AdrpTlvpPage { sym, dst } => {
                let _ = writeln!(
                    out,
                    "    adrp {}, {}@TLVPPAGE",
                    dst.name64(),
                    sym.format_for_target(target)
                );
            }
            Aarch64Inst::LdrTlvpPageOff { sym, base, dst } => {
                let _ = writeln!(
                    out,
                    "    ldr {}, [{}, {}@TLVPPAGEOFF]",
                    dst.name64(),
                    base.name64(),
                    sym.format_for_target(target)
                );
            }
            Aarch64Inst::LdrGottprelLo12 { sym, base, dst } => {
                let sym_name = sym.format_for_target(target);
                let _ = writeln!(
                    out,
                    "    ldr {}, [{}, #:gottprel_lo12:{}]",
                    dst.name64(),
                    base.name64(),
                    sym_name
                );
            }

            // Integer Arithmetic
            Aarch64Inst::Add {
                size,
                src1,
                src2,
                dst,
            } => Self::emit_alu3("add", size, src1, src2, dst, out),
            Aarch64Inst::Sub {
                size,
                src1,
                src2,
                dst,
            } => Self::emit_alu3("sub", size, src1, src2, dst, out),
            Aarch64Inst::Ubfx {
                size,
                dst,
                src,
                lsb,
                width,
            } => {
                let bits = size.bits();
                let _ = writeln!(
                    out,
                    "    ubfx {}, {}, #{lsb}, #{width}",
                    dst.name_for_size(bits),
                    src.name_for_size(bits)
                );
            }
            Aarch64Inst::Madd {
                size,
                dst,
                src,
                factor,
                addend,
            } => {
                let bits = size.bits();
                let _ = writeln!(
                    out,
                    "    madd {}, {}, {}, {}",
                    dst.name_for_size(bits),
                    src.name_for_size(bits),
                    factor.name_for_size(bits),
                    addend.name_for_size(bits)
                );
            }
            Aarch64Inst::ScaleAdd {
                size,
                src,
                shift,
                dst,
            } => {
                let bits = size.bits().max(32);
                let _ = writeln!(
                    out,
                    "    add {0}, {1}, {1}, lsl #{shift}",
                    dst.name_for_size(bits),
                    src.name_for_size(bits)
                );
            }
            Aarch64Inst::Mul {
                size,
                src1,
                src2,
                dst,
            } => Self::emit_alu3_reg("mul", size, src1, src2, dst, out),
            Aarch64Inst::Sdiv {
                size,
                src1,
                src2,
                dst,
            } => Self::emit_alu3_reg("sdiv", size, src1, src2, dst, out),
            Aarch64Inst::Udiv {
                size,
                src1,
                src2,
                dst,
            } => Self::emit_alu3_reg("udiv", size, src1, src2, dst, out),
            Aarch64Inst::Msub {
                size,
                mul1,
                mul2,
                sub,
                dst,
            } => Self::emit_msub(size, mul1, mul2, sub, dst, out),
            Aarch64Inst::Neg { size, src, dst } => Self::emit_alu2("neg", size, src, dst, out),
            // Bitwise Operations
            Aarch64Inst::And {
                size,
                src1,
                src2,
                dst,
            } => Self::emit_alu3("and", size, src1, src2, dst, out),
            Aarch64Inst::Orr {
                size,
                src1,
                src2,
                dst,
            } => Self::emit_alu3("orr", size, src1, src2, dst, out),
            Aarch64Inst::Eor {
                size,
                src1,
                src2,
                dst,
            } => Self::emit_alu3("eor", size, src1, src2, dst, out),
            Aarch64Inst::Mvn { size, src, dst } => Self::emit_alu2("mvn", size, src, dst, out),
            Aarch64Inst::Lsl {
                size,
                src,
                amount,
                dst,
            } => Self::emit_shift("lsl", size, src, amount, dst, out),
            Aarch64Inst::Lsr {
                size,
                src,
                amount,
                dst,
            } => Self::emit_shift("lsr", size, src, amount, dst, out),
            Aarch64Inst::Ror {
                size,
                src,
                amount,
                dst,
            } => Self::emit_shift("ror", size, src, amount, dst, out),
            Aarch64Inst::Asr {
                size,
                src,
                amount,
                dst,
            } => Self::emit_shift("asr", size, src, amount, dst, out),
            Aarch64Inst::Rev { size, src, dst } => Self::emit_alu2("rev", size, src, dst, out),
            Aarch64Inst::Rev16 { size, src, dst } => Self::emit_alu2("rev16", size, src, dst, out),
            Aarch64Inst::Rbit { size, src, dst } => Self::emit_alu2("rbit", size, src, dst, out),
            Aarch64Inst::Clz { size, src, dst } => Self::emit_alu2("clz", size, src, dst, out),
            // Comparison and Conditional
            Aarch64Inst::Cmp { size, src1, src2 } => {
                let sz = size.bits().max(32);
                let _ = writeln!(
                    out,
                    "    cmp {}, {}",
                    src1.name_for_size(sz),
                    src2.format(OperandSize::from_bits(size.width().max(Bits::new(32))))
                );
            }

            Aarch64Inst::Cset { cond, dst } => {
                let _ = writeln!(out, "    cset {}, {}", dst.name64(), cond.aarch64_suffix());
            }

            Aarch64Inst::Csel {
                size,
                cond,
                src_true,
                src_false,
                dst,
            } => Self::emit_csel(size, cond, src_true, src_false, dst, out),
            // Sign/Zero Extension
            Aarch64Inst::Sxtb { dst_size, src, dst } => {
                Self::emit_sxt("sxtb", dst_size, src, dst, out)
            }
            Aarch64Inst::Sxth { dst_size, src, dst } => {
                Self::emit_sxt("sxth", dst_size, src, dst, out)
            }
            Aarch64Inst::Sxtw { src, dst } => {
                let _ = writeln!(out, "    sxtw {}, {}", dst.name64(), src.name32());
            }

            Aarch64Inst::Uxtb { src, dst } => Self::emit_uxt("uxtb", src, dst, out),
            Aarch64Inst::Uxth { src, dst } => Self::emit_uxt("uxth", src, dst, out),
            // Control Flow
            Aarch64Inst::JumpTable(base, table, index) => {
                let base = base.name(target);
                let _ = writeln!(
                    out,
                    "    adr x11, {base}\n    add x11, x11, {}, uxtw #2\n    br x11\n{base}:",
                    index.name_for_size(32)
                );
                for dst in table {
                    let _ = writeln!(out, "    b {}", dst.name(target));
                }
            }
            Aarch64Inst::B { target: lbl } => {
                let _ = writeln!(out, "    b {}", lbl.name(target));
            }

            Aarch64Inst::BCond { cond, target: lbl } => {
                let _ = writeln!(out, "    b.{} {}", cond.aarch64_suffix(), lbl.name(target));
            }

            Aarch64Inst::Cbnz {
                size,
                src,
                target: lbl,
            } => {
                let sz = size.bits().max(32);
                let _ = writeln!(
                    out,
                    "    cbnz {}, {}",
                    src.name_for_size(sz),
                    lbl.name(target)
                );
            }

            // `.+8` is the instruction after the `b`: the skip needs no label
            // of its own, and both GNU as and Apple's assembler accept it.
            Aarch64Inst::BCondFar { cond, target: lbl } => {
                let inverse = cond.inverse().aarch64_suffix();
                let _ = writeln!(out, "    b.{} .+8", inverse);
                let _ = writeln!(out, "    b {}", lbl.name(target));
            }

            Aarch64Inst::CbnzFar {
                size,
                src,
                target: lbl,
            } => {
                let sz = size.bits().max(32);
                let _ = writeln!(out, "    cbz {}, .+8", src.name_for_size(sz));
                let _ = writeln!(out, "    b {}", lbl.name(target));
            }

            Aarch64Inst::Bl {
                target: call_target,
            } => match call_target {
                CallTarget::Direct(sym) => {
                    let sym_name = sym.format_for_target(target);
                    let _ = writeln!(out, "    bl {}", sym_name);
                }
                CallTarget::Indirect(reg) => {
                    // Branch with link to register (indirect call)
                    let _ = writeln!(out, "    blr {}", reg.name64());
                }
            },

            Aarch64Inst::Ret => {
                let _ = writeln!(out, "    ret");
            }

            Aarch64Inst::Hint(hint) => {
                // gcc's spelling, which every assembler takes whatever
                // architecture it is told the code is for.
                let _ = writeln!(out, "    hint {} // {}", hint.number(), hint.name());
            }

            Aarch64Inst::Brk { imm } => {
                let _ = writeln!(out, "    brk #{}", imm);
            }

            // Floating-Point
            Aarch64Inst::FmovReg { size, src, dst } => {
                Self::emit_fmov_reg(size, src, dst, target, out)
            }
            Aarch64Inst::FmovFromGp { size, src, dst } => {
                Self::emit_fmov_from_gp(size, src, dst, target, out)
            }
            Aarch64Inst::InsGpToVecD { lane, src, dst } => {
                let _ = writeln!(
                    out,
                    "    mov {}.d[{}], {}",
                    dst.name_v(),
                    lane,
                    src.name64()
                );
            }
            Aarch64Inst::UmovVecDToGp { lane, src, dst } => {
                let _ = writeln!(
                    out,
                    "    mov {}, {}.d[{}]",
                    dst.name64(),
                    src.name_v(),
                    lane
                );
            }

            Aarch64Inst::FmovToGp { size, src, dst } => {
                Self::emit_fmov_to_gp(size, src, dst, target, out)
            }
            Aarch64Inst::LdrFp { size, addr, dst } => Self::emit_ldr_fp(size, addr, dst, out),
            Aarch64Inst::StrFp { size, src, addr } => {
                let name = match size {
                    FpFormat::Binary16 => src.name_h(),
                    FpFormat::Binary32 => src.name_s(),
                    FpFormat::Binary64 => src.name_d(),
                    FpFormat::Binary128 => src.name_q(),
                    FpFormat::X87Extended => unreachable!("x87 extended not available on AArch64"),
                };
                let _ = writeln!(out, "    str {}, {}", name, addr.format());
            }

            Aarch64Inst::StpFp {
                size,
                src1,
                src2,
                addr,
            } => {
                let (name1, name2) = match size {
                    FpFormat::Binary16 => (src1.name_h(), src2.name_h()),
                    FpFormat::Binary32 => (src1.name_s(), src2.name_s()),
                    FpFormat::Binary64 => (src1.name_d(), src2.name_d()),
                    FpFormat::Binary128 => (src1.name_q(), src2.name_q()),
                    FpFormat::X87Extended => unreachable!("x87 extended not available on AArch64"),
                };
                let _ = writeln!(out, "    stp {}, {}, {}", name1, name2, addr.format());
            }

            Aarch64Inst::LdpFp {
                size,
                addr,
                dst1,
                dst2,
            } => {
                let (name1, name2) = match size {
                    FpFormat::Binary16 => (dst1.name_h(), dst2.name_h()),
                    FpFormat::Binary32 => (dst1.name_s(), dst2.name_s()),
                    FpFormat::Binary64 => (dst1.name_d(), dst2.name_d()),
                    FpFormat::Binary128 => (dst1.name_q(), dst2.name_q()),
                    FpFormat::X87Extended => unreachable!("x87 extended not available on AArch64"),
                };
                let _ = writeln!(out, "    ldp {}, {}, {}", name1, name2, addr.format());
            }

            Aarch64Inst::LdrFpSymOffset {
                size,
                sym,
                base,
                dst,
            } => Self::emit_ldr_fp_sym_offset(size, sym, base, dst, target, out),
            Aarch64Inst::Fadd {
                size,
                src1,
                src2,
                dst,
            } => Self::emit_fp3("fadd", size, src1, src2, dst, out),
            Aarch64Inst::Fsub {
                size,
                src1,
                src2,
                dst,
            } => Self::emit_fp3("fsub", size, src1, src2, dst, out),
            Aarch64Inst::Fmul {
                size,
                src1,
                src2,
                dst,
            } => Self::emit_fp3("fmul", size, src1, src2, dst, out),
            Aarch64Inst::Fdiv {
                size,
                src1,
                src2,
                dst,
            } => Self::emit_fp3("fdiv", size, src1, src2, dst, out),
            Aarch64Inst::Fminnm {
                size,
                src1,
                src2,
                dst,
            } => Self::emit_fp3("fminnm", size, src1, src2, dst, out),
            Aarch64Inst::Fmaxnm {
                size,
                src1,
                src2,
                dst,
            } => Self::emit_fp3("fmaxnm", size, src1, src2, dst, out),
            Aarch64Inst::Fmadd {
                size,
                src1,
                src2,
                addend,
                dst,
            } => {
                let reg = |r: &VReg| r.name_for_size(size_bits(*size));
                let _ = writeln!(
                    out,
                    "    fmadd {}, {}, {}, {}",
                    reg(dst),
                    reg(src1),
                    reg(src2),
                    reg(addend)
                );
            }
            Aarch64Inst::Fneg { size, src, dst } => {
                let _ = writeln!(
                    out,
                    "    fneg {}, {}",
                    dst.name_for_size(size_bits(*size)),
                    src.name_for_size(size_bits(*size))
                );
            }
            Aarch64Inst::Fabs { size, src, dst } => {
                let _ = writeln!(
                    out,
                    "    fabs {}, {}",
                    dst.name_for_size(size_bits(*size)),
                    src.name_for_size(size_bits(*size))
                );
            }
            Aarch64Inst::Fsqrt { size, src, dst } => {
                let _ = writeln!(
                    out,
                    "    fsqrt {}, {}",
                    dst.name_for_size(size_bits(*size)),
                    src.name_for_size(size_bits(*size))
                );
            }
            Aarch64Inst::Frint {
                how,
                size,
                src,
                dst,
            } => {
                // `frintx` raises inexact and `frinti` does not: `rint`
                // against `nearbyint`, both in the current direction.
                let mnemonic = match how {
                    IntegralRounding::Floor => "frintm",
                    IntegralRounding::Ceil => "frintp",
                    IntegralRounding::Trunc => "frintz",
                    IntegralRounding::Round => "frinta",
                    IntegralRounding::Rint => "frintx",
                    IntegralRounding::NearbyInt => "frinti",
                    // To nearest with ties to even, whatever FPCR says.
                    IntegralRounding::RoundEven => "frintn",
                };
                let _ = writeln!(
                    out,
                    "    {mnemonic} {}, {}",
                    dst.name_for_size(size_bits(*size)),
                    src.name_for_size(size_bits(*size))
                );
            }

            Aarch64Inst::Fcmp {
                nan,
                size,
                src1,
                src2,
            } => {
                let op = match nan {
                    NanCompare::Quiet => "fcmp",
                    NanCompare::Signaling => "fcmpe",
                };
                let _ = writeln!(
                    out,
                    "    {op} {}, {}",
                    src1.name_for_size(size_bits(*size)),
                    src2.name_for_size(size_bits(*size))
                );
            }

            Aarch64Inst::FcmpZero { size, src } => {
                let _ = writeln!(
                    out,
                    "    fcmp {}, #0.0",
                    src.name_for_size(size_bits(*size))
                );
            }

            Aarch64Inst::Scvtf {
                int_size,
                fp_size,
                src,
                dst,
            } => Self::emit_int_to_fp("scvtf", int_size, fp_size, src, dst, out),
            Aarch64Inst::Ucvtf {
                int_size,
                fp_size,
                src,
                dst,
            } => Self::emit_int_to_fp("ucvtf", int_size, fp_size, src, dst, out),
            Aarch64Inst::Fcvtzs {
                fp_size,
                int_size,
                src,
                dst,
            } => Self::emit_fp_to_int("fcvtzs", fp_size, int_size, src, dst, out),
            Aarch64Inst::Fcvtzu {
                fp_size,
                int_size,
                src,
                dst,
            } => Self::emit_fp_to_int("fcvtzu", fp_size, int_size, src, dst, out),
            Aarch64Inst::Fcvtas {
                fp_size,
                int_size,
                src,
                dst,
            } => Self::emit_fp_to_int("fcvtas", fp_size, int_size, src, dst, out),
            Aarch64Inst::Fcvt {
                src_size,
                dst_size,
                src,
                dst,
            } => {
                let _ = writeln!(
                    out,
                    "    fcvt {}, {}",
                    dst.name_for_size(size_bits(*dst_size)),
                    src.name_for_size(size_bits(*src_size))
                );
            }

            // SIMD/NEON Instructions
            Aarch64Inst::Neon {
                op,
                arr,
                src1,
                src2,
                dst,
            } => {
                let _ = write!(
                    out,
                    "    {} {}, {}",
                    op.mnemonic(),
                    arr.operand(*dst),
                    arr.operand(*src1)
                );
                if let Some(src2) = src2 {
                    let _ = write!(out, ", {}", arr.operand(*src2));
                }
                let _ = writeln!(out);
            }

            Aarch64Inst::NeonTbl {
                table,
                second,
                index,
                dst,
                wide,
            } => {
                let arr = if *wide { "16b" } else { "8b" };
                let table = match second {
                    Some(second) => {
                        format!("{{{}.16b, {}.16b}}", table.name_v(), second.name_v())
                    }
                    None => format!("{{{}.16b}}", table.name_v()),
                };
                let _ = writeln!(
                    out,
                    "    tbl {}.{arr}, {table}, {}.{arr}",
                    dst.name_v(),
                    index.name_v()
                );
            }

            Aarch64Inst::NeonDupGp { arr, src, dst } => {
                let lane_bits = arr.lane_bytes() * 8;
                let src = src.name_for_size(lane_bits.max(32));
                let _ = writeln!(out, "    dup {}, {}", arr.operand(*dst), src);
            }

            Aarch64Inst::NeonDupLane { arr, src, dst } => {
                let _ = writeln!(
                    out,
                    "    dup {}, {}.{}[0]",
                    arr.operand(*dst),
                    src.name_v(),
                    arr.element()
                );
            }

            Aarch64Inst::Cnt { src, dst } => {
                // CNT counts set bits per byte in a vector
                // Use .8b arrangement for both 32-bit and 64-bit popcount
                let _ = writeln!(out, "    cnt {}.8b, {}.8b", dst.name_v(), src.name_v());
            }

            Aarch64Inst::Addv { src, dst } => {
                // ADDV adds across vector, result in scalar
                // Use .8b arrangement (sum of 8 bytes)
                let _ = writeln!(out, "    addv {}, {}.8b", dst.name_b(), src.name_v());
            }

            // Atomic Operations (ARMv8.1 LSE)
            Aarch64Inst::Ldar { size, addr, dst } => Self::emit_ldar(size, addr, dst, out),
            Aarch64Inst::Stlr { size, src, addr } => Self::emit_stlr(size, src, addr, out),
            // Atomic LL/SC Operations (baseline ARMv8.0)
            Aarch64Inst::Ldxr {
                acquire,
                size,
                addr,
                dst,
            } => Self::emit_ldxr(*acquire, size, addr, dst, out),
            Aarch64Inst::Stxr {
                release,
                size,
                src,
                addr,
                status,
            } => Self::emit_stxr(*release, size, src, addr, status, out),
            Aarch64Inst::Dmb { option } => {
                let opt = match option {
                    DmbOption::Ish => "ish",
                    DmbOption::Ishld => "ishld",
                };
                let _ = writeln!(out, "    dmb {}", opt);
            }

            // 128-bit Integer (Int128) Operations
            Aarch64Inst::Adds {
                size,
                src1,
                src2,
                dst,
            } => Self::emit_alu3("adds", size, src1, src2, dst, out),
            Aarch64Inst::Adc {
                size,
                src1,
                src2,
                dst,
            } => Self::emit_alu3_reg("adc", size, src1, src2, dst, out),
            Aarch64Inst::Subs {
                size,
                src1,
                src2,
                dst,
            } => Self::emit_alu3("subs", size, src1, src2, dst, out),
            Aarch64Inst::Sbc {
                size,
                src1,
                src2,
                dst,
            } => Self::emit_alu3_reg("sbc", size, src1, src2, dst, out),
            Aarch64Inst::Umulh { src1, src2, dst } => {
                let _ = writeln!(
                    out,
                    "    umulh {}, {}, {}",
                    dst.name_for_size(64),
                    src1.name_for_size(64),
                    src2.name_for_size(64)
                );
            }

            // Directives - delegate to shared implementation
            Aarch64Inst::Directive(dir) => {
                dir.emit(target, out);
            }
        }
    }
}

impl Aarch64Inst {
    /// `op reg` -- an indirect branch through a register.
    fn emit_branch_reg(op: &str, reg: &Reg, out: &mut String) {
        let _ = writeln!(out, "    {op} {}", reg.name64());
    }

    /// `op dst, src1, src2`, where src2 may be a register or an immediate.
    fn emit_alu3(
        op: &str,
        size: &OperandSize,
        src1: &Reg,
        src2: &GpOperand,
        dst: &Reg,
        out: &mut String,
    ) {
        let sz = size.bits().max(32);
        let _ = writeln!(
            out,
            "    {op} {}, {}, {}",
            dst.name_for_size(sz),
            src1.name_for_size(sz),
            src2.format(OperandSize::from_bits(size.width().max(Bits::new(32))))
        );
    }

    /// `op dst, src1, src2`, where src2 is always a register.
    fn emit_alu3_reg(
        op: &str,
        size: &OperandSize,
        src1: &Reg,
        src2: &Reg,
        dst: &Reg,
        out: &mut String,
    ) {
        let sz = size.bits().max(32);
        let _ = writeln!(
            out,
            "    {op} {}, {}, {}",
            dst.name_for_size(sz),
            src1.name_for_size(sz),
            src2.name_for_size(sz)
        );
    }

    /// `op dst, src` -- one source register, both operands at the same size.
    fn emit_alu2(op: &str, size: &OperandSize, src: &Reg, dst: &Reg, out: &mut String) {
        let sz = size.bits().max(32);
        let _ = writeln!(
            out,
            "    {op} {}, {}",
            dst.name_for_size(sz),
            src.name_for_size(sz)
        );
    }

    /// `op dst, src, amount` -- a shift by register or immediate.
    fn emit_shift(
        op: &str,
        size: &OperandSize,
        src: &Reg,
        amount: &GpOperand,
        dst: &Reg,
        out: &mut String,
    ) {
        let sz = size.bits().max(32);
        let _ = writeln!(
            out,
            "    {op} {}, {}, {}",
            dst.name_for_size(sz),
            src.name_for_size(sz),
            amount.format(OperandSize::from_bits(size.width().max(Bits::new(32))))
        );
    }

    /// `op dst, src` -- sign-extend a narrow value into dst_size.
    fn emit_sxt(op: &str, dst_size: &OperandSize, src: &Reg, dst: &Reg, out: &mut String) {
        let sz = dst_size.bits().max(32);
        let _ = writeln!(out, "    {op} {}, {}", dst.name_for_size(sz), src.name32());
    }

    /// `op dst, src` -- zero-extend a narrow value into w-sized dst.
    fn emit_uxt(op: &str, src: &Reg, dst: &Reg, out: &mut String) {
        let _ = writeln!(out, "    {op} {}, {}", dst.name32(), src.name32());
    }

    /// `op dst, src1, src2` on the floating-point registers.
    fn emit_fp3(op: &str, size: &FpFormat, src1: &VReg, src2: &VReg, dst: &VReg, out: &mut String) {
        let _ = writeln!(
            out,
            "    {op} {}, {}, {}",
            dst.name_for_size(size_bits(*size)),
            src1.name_for_size(size_bits(*size)),
            src2.name_for_size(size_bits(*size))
        );
    }

    /// `op fp_dst, gp_src` -- integer to floating-point.
    fn emit_int_to_fp(
        op: &str,
        int_size: &OperandSize,
        fp_size: &FpFormat,
        src: &Reg,
        dst: &VReg,
        out: &mut String,
    ) {
        let fp_name = dst.name_for_size(size_bits(*fp_size));
        let gp_name = src.name_for_size(int_size.bits().max(32));
        let _ = writeln!(out, "    {op} {}, {}", fp_name, gp_name);
    }

    /// `op gp_dst, fp_src` -- floating-point to integer, truncating.
    fn emit_fp_to_int(
        op: &str,
        fp_size: &FpFormat,
        int_size: &OperandSize,
        src: &VReg,
        dst: &Reg,
        out: &mut String,
    ) {
        let fp_name = src.name_for_size(size_bits(*fp_size));
        let gp_name = dst.name_for_size(int_size.bits().max(32));
        let _ = writeln!(out, "    {op} {}, {}", gp_name, fp_name);
    }

    // Data Movement
    fn emit_mov(size: &OperandSize, src: &GpOperand, dst: &Reg, out: &mut String) {
        let sz = size.bits().max(32);
        match src {
            GpOperand::Reg(_) => {
                let _ = writeln!(
                    out,
                    "    mov {}, {}",
                    dst.name_for_size(sz),
                    src.format(OperandSize::from_bits(size.width().max(Bits::new(32))))
                );
            }
            GpOperand::Imm(v) => Self::emit_mov_imm(sz, *v as u64, dst, out),
        }
    }

    /// Pick the shortest AArch64 immediate-materialization sequence:
    /// `mov #0`, single `movz`, single `movn`, single `orr` bitmask immediate,
    /// or the shorter of a `movz`+`movk` / `movn`+`movk` chain.
    ///
    /// Shared by [`Self::mov_imm_insn_count`] and [`Self::emit_mov_imm`] so
    /// branch relaxation sizing and assembly emission cannot diverge.
    fn plan_mov_imm(sz: u32, v: u64) -> MovImmPlan {
        let is32 = sz <= 32;
        let masked = if is32 { v as u32 as u64 } else { v };
        if masked == 0 {
            return MovImmPlan::Zero;
        }
        let halfwords = if is32 { 2 } else { 4 };
        let parts = [
            (masked & 0xFFFF) as u16,
            ((masked >> 16) & 0xFFFF) as u16,
            ((masked >> 32) & 0xFFFF) as u16,
            ((masked >> 48) & 0xFFFF) as u16,
        ];
        let active = &parts[..halfwords];
        let non_zero = active.iter().filter(|&&p| p != 0).count();
        let non_ones = active.iter().filter(|&&p| p != 0xFFFF).count();

        // 1. Single `movz` (one non-zero 16-bit chunk).
        if non_zero == 1 {
            let idx = active.iter().position(|&p| p != 0).unwrap();
            return MovImmPlan::MovZ(active[idx], (idx * 16) as u8);
        }
        // 2. Single `movn` (all-ones or one non-0xFFFF 16-bit chunk, e.g. -1, -4096).
        if non_ones == 0 {
            return MovImmPlan::MovN(0, 0);
        }
        if non_ones == 1 {
            let idx = active.iter().position(|&p| p != 0xFFFF).unwrap();
            return MovImmPlan::MovN(!active[idx], (idx * 16) as u8);
        }
        // 3. Single `orr dst, xzr/wzr, #imm` bitmask immediate.
        let width = if is32 { 32 } else { 64 };
        if super::legalize::is_logical_immediate(masked, width) {
            return MovImmPlan::Bitmask(masked);
        }
        // 4. Shortest multi-instruction chain: `movn`+`movk` if fewer non-0xFFFF
        // halfwords than non-zero halfwords, otherwise `movz`+`movk`.
        let use_movn = non_ones < non_zero;
        let skip = if use_movn { 0xFFFF } else { 0x0000 };
        let mut first: Option<(u16, u8)> = None;
        let mut movks = [(0u16, 0u8); 3];
        let mut movk_len = 0usize;
        for (i, &part) in active.iter().enumerate() {
            if part != skip {
                let shift = (i * 16) as u8;
                if first.is_none() {
                    let imm = if use_movn { !part } else { part };
                    first = Some((imm, shift));
                } else {
                    movks[movk_len] = (part, shift);
                    movk_len += 1;
                }
            }
        }
        let (first_imm, first_shift) = first.unwrap_or((0, 0));
        MovImmPlan::Chain {
            use_movn,
            first_imm,
            first_shift,
            movks,
            movk_len,
        }
    }

    /// Materialise an immediate into a register using [`Self::plan_mov_imm`].
    fn emit_mov_imm(sz: u32, v: u64, dst: &Reg, out: &mut String) {
        let reg = dst.name_for_size(sz);
        match Self::plan_mov_imm(sz, v) {
            MovImmPlan::Zero => {
                let _ = writeln!(out, "    mov {reg}, #0");
            }
            MovImmPlan::MovZ(imm, 0) => {
                let _ = writeln!(out, "    movz {reg}, #{imm}");
            }
            MovImmPlan::MovZ(imm, shift) => {
                let _ = writeln!(out, "    movz {reg}, #{imm}, lsl #{shift}");
            }
            MovImmPlan::MovN(imm, 0) => {
                let _ = writeln!(out, "    movn {reg}, #{imm}");
            }
            MovImmPlan::MovN(imm, shift) => {
                let _ = writeln!(out, "    movn {reg}, #{imm}, lsl #{shift}");
            }
            MovImmPlan::Bitmask(imm) => {
                let zero_reg = if sz <= 32 { "wzr" } else { "xzr" };
                let _ = writeln!(out, "    orr {reg}, {zero_reg}, #{imm:#x}");
            }
            MovImmPlan::Chain {
                use_movn,
                first_imm,
                first_shift,
                movks,
                movk_len,
            } => {
                let mnem = if use_movn { "movn" } else { "movz" };
                if first_shift == 0 {
                    let _ = writeln!(out, "    {mnem} {reg}, #{first_imm}");
                } else {
                    let _ = writeln!(out, "    {mnem} {reg}, #{first_imm}, lsl #{first_shift}");
                }
                for &(imm, shift) in &movks[..movk_len] {
                    let _ = writeln!(out, "    movk {reg}, #{imm}, lsl #{shift}");
                }
            }
        }
    }

    fn emit_ldrs(
        src_size: &OperandSize,
        dst_size: &OperandSize,
        addr: &MemAddr,
        dst: &Reg,
        out: &mut String,
    ) {
        let insn = match (src_size, dst_size) {
            (OperandSize::B8, OperandSize::B32) => "ldrsb",
            (OperandSize::B8, OperandSize::B64) => "ldrsb",
            (OperandSize::B16, OperandSize::B32) => "ldrsh",
            (OperandSize::B16, OperandSize::B64) => "ldrsh",
            (OperandSize::B32, OperandSize::B64) => "ldrsw",
            _ => "ldr",
        };
        let reg = dst.name_for_size(dst_size.bits());
        let _ = writeln!(out, "    {} {}, {}", insn, reg, addr.format());
    }

    fn emit_adrp(sym: &Symbol, dst: &Reg, target: &Target, out: &mut String) {
        let sym_name = sym.format_for_target(target);
        match target.os {
            Os::MacOS => {
                let _ = writeln!(out, "    adrp {}, {}@PAGE", dst.name64(), sym_name);
            }
            Os::Linux | Os::FreeBSD => {
                let _ = writeln!(out, "    adrp {}, {}", dst.name64(), sym_name);
            }
        }
    }

    fn emit_adrp_got_page(sym: &Symbol, dst: &Reg, target: &Target, out: &mut String) {
        let sym_name = sym.format_for_target(target);
        // The GOT relocation spelling is per object format. `@GOTPAGE`
        // is Mach-O; ELF writes `:got:`. This emitted the Mach-O form
        // unconditionally -- its comment even said "macOS only" -- but
        // needs_got_access fires for every extern symbol on every
        // target, so GNU as saw `adrp x0, stdout@GOTPAGE` and rejected
        // it as "unexpected characters following instruction".
        match target.os {
            Os::MacOS => {
                let _ = writeln!(out, "    adrp {}, {}@GOTPAGE", dst.name64(), sym_name);
            }
            _ => {
                let _ = writeln!(out, "    adrp {}, :got:{}", dst.name64(), sym_name);
            }
        }
    }

    fn emit_add_sym_offset(sym: &Symbol, base: &Reg, dst: &Reg, target: &Target, out: &mut String) {
        let sym_name = sym.format_for_target(target);
        match target.os {
            Os::MacOS => {
                let _ = writeln!(
                    out,
                    "    add {}, {}, {}@PAGEOFF",
                    dst.name64(),
                    base.name64(),
                    sym_name
                );
            }
            Os::Linux | Os::FreeBSD => {
                let _ = writeln!(
                    out,
                    "    add {}, {}, :lo12:{}",
                    dst.name64(),
                    base.name64(),
                    sym_name
                );
            }
        }
    }

    fn emit_ldr_sym_offset(
        size: &OperandSize,
        sym: &Symbol,
        base: &Reg,
        dst: &Reg,
        target: &Target,
        out: &mut String,
    ) {
        let sym_name = sym.format_for_target(target);
        let sz = size.bits().max(32);
        let ldr_insn = match size {
            OperandSize::B8 => "ldrb",
            OperandSize::B16 => "ldrh",
            OperandSize::B32 => "ldr",
            OperandSize::B64 => "ldr",
        };
        match target.os {
            Os::MacOS => {
                let _ = writeln!(
                    out,
                    "    {} {}, [{}, {}@PAGEOFF]",
                    ldr_insn,
                    dst.name_for_size(sz),
                    base.name64(),
                    sym_name
                );
            }
            Os::Linux | Os::FreeBSD => {
                let _ = writeln!(
                    out,
                    "    {} {}, [{}, :lo12:{}]",
                    ldr_insn,
                    dst.name_for_size(sz),
                    base.name64(),
                    sym_name
                );
            }
        }
    }

    fn emit_ldr_sym_got_page_off(
        sym: &Symbol,
        base: &Reg,
        dst: &Reg,
        target: &Target,
        out: &mut String,
    ) {
        let sym_name = sym.format_for_target(target);
        // As above: `@GOTPAGEOFF` is Mach-O, `:got_lo12:` is ELF.
        match target.os {
            Os::MacOS => {
                let _ = writeln!(
                    out,
                    "    ldr {}, [{}, {}@GOTPAGEOFF]",
                    dst.name64(),
                    base.name64(),
                    sym_name
                );
            }
            _ => {
                let _ = writeln!(
                    out,
                    "    ldr {}, [{}, :got_lo12:{}]",
                    dst.name64(),
                    base.name64(),
                    sym_name
                );
            }
        }
    }

    fn emit_msub(
        size: &OperandSize,
        mul1: &Reg,
        mul2: &Reg,
        sub: &Reg,
        dst: &Reg,
        out: &mut String,
    ) {
        let sz = size.bits().max(32);
        let _ = writeln!(
            out,
            "    msub {}, {}, {}, {}",
            dst.name_for_size(sz),
            mul1.name_for_size(sz),
            mul2.name_for_size(sz),
            sub.name_for_size(sz)
        );
    }

    fn emit_csel(
        size: &OperandSize,
        cond: &CondCode,
        src_true: &Reg,
        src_false: &Reg,
        dst: &Reg,
        out: &mut String,
    ) {
        let sz = size.bits().max(32);
        let _ = writeln!(
            out,
            "    csel {}, {}, {}, {}",
            dst.name_for_size(sz),
            src_true.name_for_size(sz),
            src_false.name_for_size(sz),
            cond.aarch64_suffix()
        );
    }

    // Floating-Point
    fn emit_fmov_reg(size: &FpFormat, src: &VReg, dst: &VReg, target: &Target, out: &mut String) {
        // `fmov` has no 128-bit form. A whole-register copy is the
        // vector move, which is what gcc emits for `long double`.
        if *size == FpFormat::Binary128 {
            let _ = writeln!(out, "    mov {}.16b, {}.16b", dst.name_v(), src.name_v());
            return;
        }
        // `fmov hD, hS` requires FEAT_FP16; `mov hD, vS.h[0]` is ARMv8.0.
        if *size == FpFormat::Binary16 && !target.aarch64_isa.fp16 {
            let _ = writeln!(out, "    mov {}, {}.h[0]", dst.name_h(), src.name_v());
            return;
        }
        let name = match size {
            FpFormat::Binary16 => (src.name_h(), dst.name_h()),
            FpFormat::Binary32 => (src.name_s(), dst.name_s()),
            FpFormat::Binary64 => (src.name_d(), dst.name_d()),
            FpFormat::Binary128 => unreachable!("handled above"),
            FpFormat::X87Extended => unreachable!("x87 extended not available on AArch64"),
        };
        let _ = writeln!(out, "    fmov {}, {}", name.1, name.0);
    }

    fn emit_fmov_from_gp(
        size: &FpFormat,
        src: &Reg,
        dst: &VReg,
        target: &Target,
        out: &mut String,
    ) {
        // `fmov hD, wS` requires FEAT_FP16; `fmov sD, wS` is ARMv8.0 and places
        // the low 16 bits into `hD`.
        if *size == FpFormat::Binary16 && !target.aarch64_isa.fp16 {
            let _ = writeln!(out, "    fmov {}, {}", dst.name_s(), src.name32());
            return;
        }
        let fp_name = match size {
            FpFormat::Binary16 => dst.name_h(),
            FpFormat::Binary32 => dst.name_s(),
            FpFormat::Binary64 => dst.name_d(),
            FpFormat::Binary128 => dst.name_q(),
            FpFormat::X87Extended => unreachable!("x87 extended not available on AArch64"),
        };
        let gp_name = match size {
            FpFormat::Binary16 => src.name32(), // half is moved via 32-bit GP
            FpFormat::Binary32 => src.name32(),
            FpFormat::Binary64 => src.name64(),
            FpFormat::Binary128 => unreachable!("a binary128 value does not fit one X register"),
            FpFormat::X87Extended => unreachable!("x87 extended not available on AArch64"),
        };
        let _ = writeln!(out, "    fmov {}, {}", fp_name, gp_name);
    }

    fn emit_fmov_to_gp(size: &FpFormat, src: &VReg, dst: &Reg, target: &Target, out: &mut String) {
        // `fmov wD, hS` requires FEAT_FP16; `umov wD, vS.h[0]` is ARMv8.0 and
        // zero-extends the low 16-bit lane cleanly.
        if *size == FpFormat::Binary16 && !target.aarch64_isa.fp16 {
            let _ = writeln!(out, "    umov {}, {}.h[0]", dst.name32(), src.name_v());
            return;
        }
        let fp_name = match size {
            FpFormat::Binary16 => src.name_h(),
            FpFormat::Binary32 => src.name_s(),
            FpFormat::Binary64 => src.name_d(),
            FpFormat::Binary128 => unreachable!("a binary128 value does not fit one X register"),
            FpFormat::X87Extended => unreachable!("x87 extended not available on AArch64"),
        };
        let gp_name = match size {
            FpFormat::Binary16 => dst.name32(), // half is moved via 32-bit GP
            FpFormat::Binary32 => dst.name32(),
            FpFormat::Binary64 => dst.name64(),
            FpFormat::Binary128 => unreachable!("a binary128 value does not fit one X register"),
            FpFormat::X87Extended => unreachable!("x87 extended not available on AArch64"),
        };
        let _ = writeln!(out, "    fmov {}, {}", gp_name, fp_name);
    }

    fn emit_ldr_fp(size: &FpFormat, addr: &MemAddr, dst: &VReg, out: &mut String) {
        let name = match size {
            FpFormat::Binary16 => dst.name_h(),
            FpFormat::Binary32 => dst.name_s(),
            FpFormat::Binary64 => dst.name_d(),
            // AAPCS64 keeps binary128 in a whole Q register.
            FpFormat::Binary128 => dst.name_q(),
            FpFormat::X87Extended => unreachable!("x87 extended not available on AArch64"),
        };
        let _ = writeln!(out, "    ldr {}, {}", name, addr.format());
    }

    fn emit_ldr_fp_sym_offset(
        size: &FpFormat,
        sym: &Symbol,
        base: &Reg,
        dst: &VReg,
        target: &Target,
        out: &mut String,
    ) {
        let sym_name = sym.format_for_target(target);
        let fp_name = match size {
            FpFormat::Binary16 => dst.name_h(),
            FpFormat::Binary32 => dst.name_s(),
            FpFormat::Binary64 => dst.name_d(),
            FpFormat::Binary128 => dst.name_q(),
            FpFormat::X87Extended => unreachable!("x87 extended not available on AArch64"),
        };
        match target.os {
            Os::MacOS => {
                let _ = writeln!(
                    out,
                    "    ldr {}, [{}, {}@PAGEOFF]",
                    fp_name,
                    base.name64(),
                    sym_name
                );
            }
            Os::Linux | Os::FreeBSD => {
                let _ = writeln!(
                    out,
                    "    ldr {}, [{}, :lo12:{}]",
                    fp_name,
                    base.name64(),
                    sym_name
                );
            }
        }
    }

    // Atomic Operations (ARMv8.1 LSE)
    fn emit_ldar(size: &OperandSize, addr: &MemAddr, dst: &Reg, out: &mut String) {
        let insn = match size {
            OperandSize::B8 => "ldarb",
            OperandSize::B16 => "ldarh",
            OperandSize::B32 | OperandSize::B64 => "ldar",
        };
        let sz = size.bits().max(32);
        let _ = writeln!(
            out,
            "    {} {}, {}",
            insn,
            dst.name_for_size(sz),
            addr.format()
        );
    }

    fn emit_stlr(size: &OperandSize, src: &Reg, addr: &MemAddr, out: &mut String) {
        let insn = match size {
            OperandSize::B8 => "stlrb",
            OperandSize::B16 => "stlrh",
            OperandSize::B32 | OperandSize::B64 => "stlr",
        };
        let sz = size.bits().max(32);
        let _ = writeln!(
            out,
            "    {} {}, {}",
            insn,
            src.name_for_size(sz),
            addr.format()
        );
    }

    // Atomic LL/SC Operations (baseline ARMv8.0)
    fn emit_ldxr(acquire: bool, size: &OperandSize, addr: &MemAddr, dst: &Reg, out: &mut String) {
        let insn = if acquire { "ldaxr" } else { "ldxr" };
        let sz = size.bits().max(32);
        let _ = writeln!(
            out,
            "    {}{} {}, {}",
            insn,
            exclusive_width_suffix(size),
            dst.name_for_size(sz),
            addr.format()
        );
    }

    fn emit_stxr(
        release: bool,
        size: &OperandSize,
        src: &Reg,
        addr: &MemAddr,
        status: &Reg,
        out: &mut String,
    ) {
        let insn = if release { "stlxr" } else { "stxr" };
        let sz = size.bits().max(32);
        // Status is always W register
        let _ = writeln!(
            out,
            "    {}{} {}, {}, {}",
            insn,
            exclusive_width_suffix(size),
            status.name_for_size(32),
            src.name_for_size(sz),
            addr.format()
        );
    }
}

/// The `b`/`h` suffix an exclusive access of `size` carries.
fn exclusive_width_suffix(size: &OperandSize) -> &'static str {
    match size {
        OperandSize::B8 => "b",
        OperandSize::B16 => "h",
        OperandSize::B32 | OperandSize::B64 => "",
    }
}

/// Helper to convert FpFormat to bits
fn size_bits(size: FpFormat) -> u32 {
    match size {
        FpFormat::Binary16 => 16,
        FpFormat::Binary32 => 32,
        FpFormat::Binary64 => 64,
        FpFormat::Binary128 => 128,
        FpFormat::X87Extended => 80, // x87 not used on AArch64, but provide size
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::target::{Arch, Os};

    fn linux_target() -> Target {
        Target::new(Arch::Aarch64, Os::Linux)
    }

    fn macos_target() -> Target {
        Target::new(Arch::Aarch64, Os::MacOS)
    }

    #[test]
    fn test_mov_emit() {
        let target = linux_target();
        let mut out = String::new();

        let inst = Aarch64Inst::Mov {
            size: OperandSize::B64,
            src: GpOperand::Reg(Reg::X1),
            dst: Reg::X0,
        };
        inst.emit(&target, &mut out);
        assert_eq!(out.trim(), "mov x0, x1");
    }

    /// Each rounding is its own `frint`, and the square root `fsqrt`, at
    /// the operand's width.
    #[test]
    fn test_frint_and_fsqrt_emit() {
        use IntegralRounding::*;
        let target = linux_target();
        let emitted = |inst: Aarch64Inst| {
            let mut out = String::new();
            inst.emit(&target, &mut out);
            out.trim().to_string()
        };
        for (how, want) in [
            (Floor, "frintm d1, d2"),
            (Ceil, "frintp d1, d2"),
            (Trunc, "frintz d1, d2"),
            (Round, "frinta d1, d2"),
            (Rint, "frintx d1, d2"),
            (NearbyInt, "frinti d1, d2"),
            (RoundEven, "frintn d1, d2"),
        ] {
            let inst = Aarch64Inst::Frint {
                how,
                size: FpFormat::Binary64,
                src: VReg::V2,
                dst: VReg::V1,
            };
            assert_eq!(emitted(inst), want);
        }
        let inst = Aarch64Inst::Frint {
            how: Floor,
            size: FpFormat::Binary32,
            src: VReg::V2,
            dst: VReg::V1,
        };
        assert_eq!(emitted(inst), "frintm s1, s2");
        let inst = Aarch64Inst::Fsqrt {
            size: FpFormat::Binary32,
            src: VReg::V0,
            dst: VReg::V3,
        };
        assert_eq!(emitted(inst), "fsqrt s3, s0");
        let inst = Aarch64Inst::Fminnm {
            size: FpFormat::Binary64,
            src1: VReg::V1,
            src2: VReg::V2,
            dst: VReg::V0,
        };
        assert_eq!(emitted(inst), "fminnm d0, d1, d2");
        let inst = Aarch64Inst::Fmaxnm {
            size: FpFormat::Binary32,
            src1: VReg::V1,
            src2: VReg::V2,
            dst: VReg::V0,
        };
        assert_eq!(emitted(inst), "fmaxnm s0, s1, s2");
        let inst = Aarch64Inst::Fmadd {
            size: FpFormat::Binary64,
            src1: VReg::V17,
            src2: VReg::V18,
            addend: VReg::V16,
            dst: VReg::V3,
        };
        assert_eq!(emitted(inst), "fmadd d3, d17, d18, d16");
    }

    #[test]
    fn test_mov_imm() {
        let target = linux_target();
        let mut out = String::new();

        let inst = Aarch64Inst::Mov {
            size: OperandSize::B32,
            src: GpOperand::Imm(42),
            dst: Reg::X0,
        };
        inst.emit(&target, &mut out);
        assert_eq!(out.trim(), "movz w0, #42");

        // negative constants use `movn` (1 insn) and logical
        // bitmask immediates use `orr` (1 insn), matching `encoded_len`.
        for (size, imm, expected) in [
            (OperandSize::B64, -1i64, "movn x0, #0"),
            (OperandSize::B32, -1i64, "movn w0, #0"),
            (OperandSize::B64, -4096i64, "movn x0, #4095"),
            (
                OperandSize::B64,
                0x5555_5555_5555_5555u64 as i64,
                "orr x0, xzr, #0x5555555555555555",
            ),
        ] {
            let mut s = String::new();
            let insn = Aarch64Inst::Mov {
                size,
                src: GpOperand::Imm(imm),
                dst: Reg::X0,
            };
            insn.emit(&target, &mut s);
            assert_eq!(s.trim(), expected);
            assert_eq!(
                insn.encoded_len(&target),
                crate::arch::lir::EncodedLen::Exact(4)
            );
        }

        // Narrow `B8`/`B16` immediate moves clamp to 32-bit registers in `emit_mov`,
        // so `encoded_len` must agree with the emitted instruction count.
        for size in [OperandSize::B8, OperandSize::B16] {
            for imm in [0x1234_5678_9abc_def0u64 as i64, -1i64, 0x00ff_00ff] {
                let mut s = String::new();
                let insn = Aarch64Inst::Mov {
                    size,
                    src: GpOperand::Imm(imm),
                    dst: Reg::X0,
                };
                insn.emit(&target, &mut s);
                let emitted_insns = s.lines().filter(|l| !l.trim().is_empty()).count() as u32;
                assert_eq!(
                    insn.encoded_len(&target),
                    crate::arch::lir::EncodedLen::Exact(4 * emitted_insns),
                    "{size:?} imm={imm:#x} emitted:\n{s}"
                );
            }
        }
    }

    #[test]
    fn test_ldr_str() {
        let target = linux_target();

        let mut out = String::new();
        let inst = Aarch64Inst::Ldr {
            size: OperandSize::B64,
            addr: MemAddr::BaseOffset {
                base: Reg::X29,
                offset: -8,
            },
            dst: Reg::X0,
        };
        inst.emit(&target, &mut out);
        assert_eq!(out.trim(), "ldr x0, [x29, #-8]");

        let mut out = String::new();
        let inst = Aarch64Inst::Str {
            size: OperandSize::B8,
            src: Reg::X1,
            addr: MemAddr::BaseOffset {
                base: Reg::X29,
                offset: 0,
            },
        };
        inst.emit(&target, &mut out);
        assert_eq!(out.trim(), "strb w1, [x29]");
    }

    #[test]
    fn test_stp_ldp() {
        let target = linux_target();

        // Test stp with SP as base (valid prologue pattern)
        let mut out = String::new();
        let inst = Aarch64Inst::Stp {
            size: OperandSize::B64,
            src1: Reg::X29,
            src2: Reg::X30,
            addr: MemAddr::PreIndex {
                base: Reg::SP,
                offset: -16,
            },
        };
        inst.emit(&target, &mut out);
        assert!(out.contains("stp x29, x30, [sp, #-16]!"));
    }

    #[test]
    fn test_arithmetic() {
        let target = linux_target();

        let mut out = String::new();
        let inst = Aarch64Inst::Add {
            size: OperandSize::B64,
            src1: Reg::X0,
            src2: GpOperand::Imm(100),
            dst: Reg::X0,
        };
        inst.emit(&target, &mut out);
        assert_eq!(out.trim(), "add x0, x0, #100");

        let mut out = String::new();
        let inst = Aarch64Inst::Mul {
            size: OperandSize::B32,
            src1: Reg::X0,
            src2: Reg::X1,
            dst: Reg::X2,
        };
        inst.emit(&target, &mut out);
        assert_eq!(out.trim(), "mul w2, w0, w1");
    }

    #[test]
    fn test_cmp_cset() {
        let target = linux_target();

        let mut out = String::new();
        let inst = Aarch64Inst::Cmp {
            size: OperandSize::B64,
            src1: Reg::X0,
            src2: GpOperand::Imm(0),
        };
        inst.emit(&target, &mut out);
        assert_eq!(out.trim(), "cmp x0, #0");

        let mut out = String::new();
        let inst = Aarch64Inst::Cset {
            cond: CondCode::Eq,
            dst: Reg::X0,
        };
        inst.emit(&target, &mut out);
        assert_eq!(out.trim(), "cset x0, eq");
    }

    #[test]
    fn jump_table_size_includes_all_inline_branches() {
        let target = linux_target();
        let jt = Aarch64Inst::JumpTable(
            Label::internal("jt", 0),
            vec![Label::block("f", 1); 256],
            Reg::X1,
        );
        let mut code = String::new();
        jt.emit(&target, &mut code);
        let instructions = code.lines().filter(|line| !line.ends_with(':')).count();
        assert_eq!(instructions, 259);
        assert_eq!(
            jt.encoded_len(&target),
            crate::arch::lir::EncodedLen::Exact(4 * instructions as u32)
        );
    }

    #[test]
    fn test_branches() {
        let target = linux_target();

        let mut out = String::new();
        let inst = Aarch64Inst::B {
            target: Label::block("main", 1),
        };
        inst.emit(&target, &mut out);
        assert_eq!(out.trim(), "b .Lmain_1");

        let mut out = String::new();
        let inst = Aarch64Inst::BCond {
            cond: CondCode::Ne,
            target: Label::block("main", 2),
        };
        inst.emit(&target, &mut out);
        assert_eq!(out.trim(), "b.ne .Lmain_2");
    }

    #[test]
    fn test_neon_instructions() {
        let target = linux_target();
        for (op, arr, src2, want) in [
            (
                NeonOp::Add,
                Arrangement::S4,
                Some(VReg::V1),
                "add v2.4s, v0.4s, v1.4s",
            ),
            (
                NeonOp::Eor,
                Arrangement::B8,
                Some(VReg::V1),
                "eor v2.8b, v0.8b, v1.8b",
            ),
            (NeonOp::Fneg, Arrangement::D2, None, "fneg v2.2d, v0.2d"),
            // One 64-bit lane is the scalar form.
            (NeonOp::Neg, Arrangement::D1, None, "neg d2, d0"),
        ] {
            let mut out = String::new();
            Aarch64Inst::Neon {
                op,
                arr,
                src1: VReg::V0,
                src2,
                dst: VReg::V2,
            }
            .emit(&target, &mut out);
            assert_eq!(out.trim(), want);
        }
    }

    #[test]
    fn test_fp_instructions() {
        let target = linux_target();

        let mut out = String::new();
        let inst = Aarch64Inst::Fadd {
            size: FpFormat::Binary64,
            src1: VReg::V0,
            src2: VReg::V1,
            dst: VReg::V2,
        };
        inst.emit(&target, &mut out);
        assert_eq!(out.trim(), "fadd d2, d0, d1");

        let mut out = String::new();
        let inst = Aarch64Inst::Scvtf {
            int_size: OperandSize::B32,
            fp_size: FpFormat::Binary64,
            src: Reg::X0,
            dst: VReg::V0,
        };
        inst.emit(&target, &mut out);
        assert_eq!(out.trim(), "scvtf d0, w0");
    }

    #[test]
    fn test_symbol_macos_prefix() {
        let linux = linux_target();
        let macos = macos_target();

        // Test BL with symbol
        let mut out = String::new();
        let inst = Aarch64Inst::Bl {
            target: CallTarget::Direct(Symbol::global("printf")),
        };
        inst.emit(&linux, &mut out);
        assert!(out.contains("bl printf"));

        let mut out = String::new();
        inst.emit(&macos, &mut out);
        assert!(out.contains("bl _printf"));
    }
}
