//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// x86-64 Low-level Intermediate Representation (LIR)
//
// Strongly-typed representation of x86-64 assembly instructions.
// Each instruction variant encodes all operands in typed fields,
// enabling peephole optimizations before final assembly emission.
//

use super::regalloc::{Reg, XmmReg};
use crate::arch::lir::{CondCode, Directive, EmitAsm, FpFormat, Label, OperandSize, Symbol};
use crate::ir::NanCompare;
use crate::machine::{CodeModel, SegReg, Thunk};
use crate::target::{Os, Target};
use std::fmt::Write;

// Memory Addressing Modes

/// x86-64 memory addressing mode
#[derive(Debug, Clone, PartialEq)]
pub enum MemAddr {
    /// Base, index and log2 scale.
    Scaled(Reg, Reg, u32),
    /// [base + offset] - Register indirect with displacement
    BaseOffset { base: Reg, offset: i64 },

    /// `(%base,%index)`: base plus index, unscaled. Only the legalizer builds
    /// one, for a displacement no 32-bit field holds: `movabsq` puts the
    /// displacement in `index` first (see `super::legalize`).
    BaseIndex { base: Reg, index: Reg },

    /// [rip + symbol] - PC-relative addressing for position-independent code
    RipRelative(Symbol),

    /// symbol@GOTPCREL(%rip) - GOT-relative addressing for external symbols on macOS
    GotPcrel(Symbol),

    /// `%fs:symbol@TPOFF` - thread-local storage, **Local Exec** model
    /// (Linux x86-64). The offset from the thread pointer is fixed at link
    /// time, so this is only valid for a thread-local defined in the main
    /// executable.
    ///
    /// Named `TlsIE` until it was noticed that it emits Local Exec, not
    /// Initial Exec -- the Initial Exec spelling is `TlsGottpoff` below.
    TlsLocalExec(Symbol),

    /// `symbol@TLSDESC(%rip)` - thread-local storage descriptor, the dynamic
    /// model. `leaq` this into a register, then call through
    /// [`MemAddr::TlsCall`]; the resolver returns the address in `%rax`.
    ///
    /// Unlike the older `@tlsgd` sequence, this needs no `data16`/`rex64`
    /// padding: the linker relaxes it to Initial or Local Exec from its
    /// natural form. Stripping the padding off an `@tlsgd` sequence, by
    /// contrast, is a hard link error.
    TlsDesc(Symbol),

    /// `symbol@TLVP(%rip)` - the Mach-O pointer to `symbol`'s thread-local
    /// variable descriptor. `movq` it into %rdi, then call through the
    /// descriptor's first word with [`X86Inst::TlvCall`].
    Tlvp(Symbol),

    /// symbol@GOTTPOFF(%rip) - Thread-local storage Initial Exec model (Linux x86-64)
    /// For external TLS variables: load offset from GOT, then access %fs:(offset)
    TlsGottpoff(Symbol),

    /// %fs:(base) - Thread-local storage access through base register
    /// Used with @GOTTPOFF: first load offset into register, then access %fs:(reg)
    FsBase(Reg),

    /// %fs:offset - absolute offset from the thread pointer.
    /// `%fs:0` reads the thread pointer itself, which is the first step of
    /// computing the *address* of a thread-local (as opposed to loading its
    /// value, which the segment override can do in one instruction).
    FsAbsolute(i32),

    /// `%gs:40`: a fixed offset from a segment base, where
    /// `-mstack-protector-guard-reg=` and `-offset=` put the guard.
    SegOffset { seg: SegReg, offset: i32 },

    /// `%gs:sym(%rip)`: gcc 13's spelling of a guard at a symbol,
    /// `-mstack-protector-guard-symbol=`.
    SegRip { seg: SegReg, sym: Symbol },

    /// `%gs:(%reg)`: a guard symbol's address loaded from the GOT.
    SegBase { seg: SegReg, base: Reg },

    /// symbol@TPOFF(base) - Local Exec offset added to a base register.
    /// Pairs with `FsAbsolute(0)` to form a thread-local address:
    /// `movq %fs:0, %r` then `leaq sym@TPOFF(%r), %r`.
    TlsTpoffBase { sym: Symbol, base: Reg },

    /// `%gs:8(%rax)`, `%gs:sym(%rip)`: an object in one of gcc's named
    /// address spaces, reached at `addr` from the segment's base.
    Seg { seg: SegReg, addr: Box<MemAddr> },
}

impl MemAddr {
    pub fn format(&self, target: &Target) -> String {
        match self {
            MemAddr::BaseOffset { base, offset } => {
                if *offset == 0 {
                    format!("({})", base.name64())
                } else {
                    format!("{}({})", offset, base.name64())
                }
            }
            MemAddr::Scaled(base, index, shift) => {
                format!("({},{},{})", base.name64(), index.name64(), 1 << shift)
            }
            MemAddr::BaseIndex { base, index } => {
                format!("({},{})", base.name64(), index.name64())
            }
            MemAddr::RipRelative(sym) => {
                format!("{}(%rip)", sym.format_for_target(target))
            }
            MemAddr::GotPcrel(sym) => {
                format!("{}@GOTPCREL(%rip)", sym.format_for_target(target))
            }
            MemAddr::TlsLocalExec(sym) => {
                // Thread-local storage Local Exec model: %fs:symbol@TPOFF
                format!("%fs:{}@TPOFF", sym.format_for_target(target))
            }
            MemAddr::TlsDesc(sym) => {
                format!("{}@TLSDESC(%rip)", sym.format_for_target(target))
            }
            MemAddr::Tlvp(sym) => {
                format!("{}@TLVP(%rip)", sym.format_for_target(target))
            }
            MemAddr::TlsGottpoff(sym) => {
                // Thread-local storage Initial Exec model: symbol@GOTTPOFF(%rip)
                // This loads the TLS offset into a register; actual access is %fs:(reg)
                format!("{}@GOTTPOFF(%rip)", sym.format_for_target(target))
            }
            MemAddr::FsBase(base) => {
                // Thread-local storage access through base register: %fs:(reg)
                format!("%fs:({})", base.name64())
            }
            MemAddr::FsAbsolute(offset) => {
                // Absolute offset from the thread pointer: %fs:0 reads it.
                format!("%fs:{}", offset)
            }
            MemAddr::SegOffset { seg, offset } => format!("{seg}:{offset}"),
            MemAddr::SegRip { seg, sym } => {
                format!("{seg}:{}(%rip)", sym.format_for_target(target))
            }
            MemAddr::SegBase { seg, base } => format!("{seg}:({})", base.name64()),
            MemAddr::TlsTpoffBase { sym, base } => {
                format!("{}@TPOFF({})", sym.format_for_target(target), base.name64())
            }
            MemAddr::Seg { seg, addr } => format!("{seg}:{}", addr.format(target)),
        }
    }
}

/// A register `-fzero-call-used-regs` clears before a return.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ClearedReg {
    Gp(Reg),
    Xmm(XmmReg),
    /// The whole x87 stack.
    X87,
}

// Spectre and Straight-Line Speculation Mitigations

/// The two kinds of indirect branch.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Branch {
    Call,
    Jmp,
}

impl Branch {
    fn mnemonic(self) -> &'static str {
        match self {
            Branch::Call => "call",
            Branch::Jmp => "jmp",
        }
    }
}

/// The retpoline thunk for an indirect branch through `reg`, as gcc names
/// it.
pub fn indirect_thunk_name(reg: Reg) -> String {
    format!("__x86_indirect_thunk_{}", &reg.name64()[1..])
}

/// The return thunk's name.
pub const RETURN_THUNK: &str = "__x86_return_thunk";

/// The speculation trap of a retpoline: a `call` to `done` leaves a return
/// address the processor predicts its `ret` to, where it spins.
fn emit_speculation_trap(out: &mut String) {
    let _ = writeln!(out, "    call 9093f");
    let _ = writeln!(out, "9092:");
    let _ = writeln!(out, "    pause");
    let _ = writeln!(out, "    lfence");
    let _ = writeln!(out, "    jmp 9092b");
    let _ = writeln!(out, "9093:");
}

/// A `call` or `jmp` through `reg`, as `-mindirect-branch=` has it made:
/// directly (`notrack` for a `nocf_check` callee), through the retpoline
/// thunk -- with `-mindirect-branch-cs-prefix` a `cs` prefix for
/// `%r8`..`%r15`, which makes the instruction six bytes, as long as the
/// `lfence; call *%r11` a kernel patches over it -- or through a retpoline
/// written out in place, as gcc's `thunk-inline` writes it, with numeric
/// labels that are its own. `-mharden-sls=indirect-jmp` stops speculation
/// past a `jmp *%reg` with an `int3`.
fn emit_indirect_branch(
    out: &mut String,
    target: &Target,
    via: Thunk,
    branch: Branch,
    reg: Reg,
    notrack: bool,
) {
    let x86 = &target.x86;
    let op = branch.mnemonic();
    match via {
        Thunk::Keep => {
            let prefix = if notrack { "notrack " } else { "" };
            let _ = writeln!(out, "    {prefix}{op} *{}", reg.name64());
            if branch == Branch::Jmp && x86.sls.indirect_jmp {
                let _ = writeln!(out, "    int3");
            }
        }
        Thunk::Thunk | Thunk::Extern => {
            let high = !matches!(
                reg,
                Reg::Rax
                    | Reg::Rbx
                    | Reg::Rcx
                    | Reg::Rdx
                    | Reg::Rsi
                    | Reg::Rdi
                    | Reg::Rbp
                    | Reg::Rsp
            );
            // On a line of its own, as gcc writes it: gas drops a `cs`
            // written before a `call`.
            if x86.indirect_branch_cs_prefix && high {
                let _ = writeln!(out, "    cs");
            }
            let _ = writeln!(out, "    {op} {}", indirect_thunk_name(reg));
            // Still an indirect jump, which gcc stops speculation past.
            if branch == Branch::Jmp && x86.sls.indirect_jmp {
                let _ = writeln!(out, "    int3");
            }
        }
        Thunk::Inline => {
            if branch == Branch::Call {
                let _ = writeln!(out, "    jmp 9094f");
                let _ = writeln!(out, "9091:");
            }
            emit_speculation_trap(out);
            let _ = writeln!(out, "    mov {}, (%rsp)", reg.name64());
            let _ = writeln!(out, "    ret");
            if branch == Branch::Call {
                let _ = writeln!(out, "9094:");
                let _ = writeln!(out, "    call 9091b");
            }
        }
    }
}

/// A return, as `-mfunction-return=` has it made: `ret`, followed by an
/// `int3` under `-mharden-sls=return`; a jump to the return thunk; or the
/// thunk written out in place.
fn emit_return(out: &mut String, target: &Target, via: Thunk) {
    let x86 = &target.x86;
    match via {
        Thunk::Keep => {
            let _ = writeln!(out, "    ret");
            if x86.sls.ret {
                let _ = writeln!(out, "    int3");
            }
        }
        Thunk::Thunk | Thunk::Extern => {
            let _ = writeln!(out, "    jmp {RETURN_THUNK}");
        }
        Thunk::Inline => {
            emit_speculation_trap(out);
            let _ = writeln!(out, "    lea 8(%rsp), %rsp");
            let _ = writeln!(out, "    ret");
        }
    }
}

/// The comdat definition of a retpoline thunk the unit writes itself
/// (`-mindirect-branch=thunk`, `-mfunction-return=thunk`), as gcc writes
/// it: `reg`'s indirect-branch thunk, or with `None` the return thunk.
pub fn retpoline_thunk_definition(reg: Option<Reg>) -> String {
    let name = reg.map_or(RETURN_THUNK.to_string(), indirect_thunk_name);
    let mut out = String::new();
    let _ = writeln!(
        out,
        "    .section .text.{name},\"axG\",@progbits,{name},comdat"
    );
    let _ = writeln!(out, "    .globl {name}");
    let _ = writeln!(out, "    .hidden {name}");
    let _ = writeln!(out, "    .type {name}, @function");
    let _ = writeln!(out, "{name}:");
    emit_speculation_trap(&mut out);
    match reg {
        Some(reg) => {
            let _ = writeln!(out, "    mov {}, (%rsp)", reg.name64());
        }
        None => {
            let _ = writeln!(out, "    lea 8(%rsp), %rsp");
        }
    }
    let _ = writeln!(out, "    ret");
    let _ = writeln!(out, "    .size {name}, .-{name}");
    out
}

// General-Purpose Operands

/// x86-64 general-purpose operand (register, memory, or immediate)
#[derive(Debug, Clone, PartialEq)]
pub enum GpOperand {
    /// Register operand
    Reg(Reg),
    /// Memory operand
    Mem(MemAddr),
    /// Immediate integer value
    Imm(i64),
}

impl GpOperand {
    /// Format operand in AT&T syntax for given size
    pub fn format(&self, size: OperandSize, target: &Target) -> String {
        match self {
            GpOperand::Reg(r) => r.name_for_size(size.bits()).to_string(),
            GpOperand::Mem(addr) => addr.format(target),
            GpOperand::Imm(v) => format!("${}", v),
        }
    }
}

// XMM (Floating-Point) Operands

/// x86-64 XMM operand (register or memory)
#[derive(Debug, Clone, PartialEq)]
pub enum XmmOperand {
    /// XMM register operand
    Reg(XmmReg),
    /// Memory operand
    Mem(MemAddr),
}

impl XmmOperand {
    pub fn format(&self, target: &Target) -> String {
        match self {
            XmmOperand::Reg(r) => r.name().to_string(),
            XmmOperand::Mem(addr) => addr.format(target),
        }
    }
}

// Shift Count

/// Shift/rotate count specifier
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ShiftCount {
    /// Immediate shift count (0-63)
    Imm(u8),
    /// Use %cl register for count
    Cl,
}

// x87 FPU Binary Operations

/// x87 FPU binary operation type
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum X87BinOp {
    /// FADDP - Add ST(1) + ST(0), pop
    Add,
    /// FSUBRP - Subtract ST(1) - ST(0), pop (reverse for correct operand order)
    Sub,
    /// FMULP - Multiply ST(1) * ST(0), pop
    Mul,
    /// FDIVRP - Divide ST(1) / ST(0), pop (reverse for correct operand order)
    Div,
}

/// The integer width an x87 `fistp` stores.
///
/// `fistp` has a 16-, a 32- and a 64-bit form and nothing narrower, so a
/// conversion to `char` goes through the 16-bit one; the type keeps a width
/// the instruction does not have from being asked for.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum X87IntWidth {
    W16,
    W32,
    W64,
}

impl X87IntWidth {
    /// The AT&T mnemonic that stores this width and pops.
    fn fistp(self) -> &'static str {
        match self {
            X87IntWidth::W16 => "fistps",
            X87IntWidth::W32 => "fistpl",
            X87IntWidth::W64 => "fistpq",
        }
    }
}

// x86-64 LIR Instructions

/// The width of a packed integer lane: the `b`, `w`, `d` or `q` of
/// `paddd`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum IntLane {
    B,
    W,
    D,
    Q,
}

impl IntLane {
    /// The lane of `bytes` bytes.
    pub fn of_bytes(bytes: usize) -> Self {
        match bytes {
            1 => IntLane::B,
            2 => IntLane::W,
            4 => IntLane::D,
            8 => IntLane::Q,
            _ => panic!("no packed integer lane of {bytes} bytes"),
        }
    }

    pub fn suffix(self) -> &'static str {
        match self {
            IntLane::B => "b",
            IntLane::W => "w",
            IntLane::D => "d",
            IntLane::Q => "q",
        }
    }
}

/// The width of a packed floating lane: the `s` or `d` of `addps`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FloatLane {
    S,
    D,
}

impl FloatLane {
    /// The lane of `bytes` bytes.
    pub fn of_bytes(bytes: usize) -> Self {
        match bytes {
            4 => FloatLane::S,
            8 => FloatLane::D,
            _ => panic!("no packed floating lane of {bytes} bytes"),
        }
    }

    fn suffix(self) -> &'static str {
        match self {
            FloatLane::S => "ps",
            FloatLane::D => "pd",
        }
    }
}

/// A packed SSE2 operation of two XMM registers ([`X86Inst::Packed`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PackedOp {
    /// PADDB/W/D/Q
    Add(IntLane),
    /// PSUBB/W/D/Q
    Sub(IntLane),
    /// PAND
    And,
    /// POR
    Or,
    /// PXOR
    Xor,
    /// PCMPEQB/W/D: all ones in each lane that is equal.
    CmpEq(IntLane),
    /// ADDPS/PD
    FAdd(FloatLane),
    /// SUBPS/PD
    FSub(FloatLane),
    /// MULPS/PD
    FMul(FloatLane),
    /// DIVPS/PD
    FDiv(FloatLane),
    /// XORPS/PD
    FXor(FloatLane),
    /// PMULLW: the low half of each product. SSE2 has only the word form.
    MulLow(IntLane),
    /// PMULUDQ: each qword the unsigned 64-bit product of the two
    /// operands' low dwords in it -- the even dword lanes.
    MulEvenDwords,
    /// PUNPCKLBW/WD/DQ/QDQ: interleave the low halves' lanes.
    UnpackLow(IntLane),
    /// UNPCKLPD (and PS): interleave the low halves' floating lanes.
    FUnpackLow(FloatLane),
    /// PSLL/PSRL/PSRA by the count in the low 64 bits of `src`.
    Shift(PackedShift, IntLane),
    /// PCMPGTB/W/D: all ones in each lane where `dst`'s is greater, signed.
    CmpGt(IntLane),
    /// CMPccPS/PD: all ones in each lane where `dst` pred `src` holds.
    FCmp(FloatCompare, FloatLane),
    /// PMINUB (SSE2), PMINUW/PMINUD (SSE4.1): the unsigned minimum.
    MinU(IntLane),
    /// PSHUFB (SSSE3): each byte of `dst` the byte of `dst` the same byte
    /// of `src` names, or zero where its top bit is set.
    ShuffleBytes,
    /// CVTDQ2PS: each signed dword of `src` to a float in `dst`.
    CvtDwordsToFloats,
    /// CVTTPS2DQ: each float of `src` to a signed dword in `dst`, truncated.
    CvtFloatsToDwords,
}

/// The predicate of a packed floating compare: `cmpltps` and the rest.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FloatCompare {
    /// Ordered and equal.
    Eq,
    /// Ordered and less.
    Lt,
    /// Ordered and less or equal.
    Le,
    /// Unordered or not equal.
    Neq,
}

/// The direction and kind of a packed shift.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PackedShift {
    Left,
    LogicalRight,
    ArithmeticRight,
}

impl PackedShift {
    fn prefix(self) -> &'static str {
        match self {
            PackedShift::Left => "psll",
            PackedShift::LogicalRight => "psrl",
            PackedShift::ArithmeticRight => "psra",
        }
    }
}

/// A shuffle by an immediate selector ([`X86Inst::PackedShuffle`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PackedShuffleOp {
    /// PSHUFD: each dword of `dst` is the dword of `src` its two bits pick.
    Pshufd,
    /// PSHUFLW: the same for the low four words; the high ones are copied.
    Pshuflw,
    /// SHUFPS: two floats of `dst`, then two of `src`, by the selector.
    Shufps,
    /// SHUFPD: a double of `dst`, then one of `src`, by the selector.
    Shufpd,
}

impl PackedShuffleOp {
    fn mnemonic(self) -> &'static str {
        match self {
            PackedShuffleOp::Pshufd => "pshufd",
            PackedShuffleOp::Pshuflw => "pshuflw",
            PackedShuffleOp::Shufps => "shufps",
            PackedShuffleOp::Shufpd => "shufpd",
        }
    }
}

impl PackedOp {
    /// The instruction's name.
    pub fn mnemonic(self) -> String {
        match self {
            PackedOp::Add(l) => format!("padd{}", l.suffix()),
            PackedOp::Sub(l) => format!("psub{}", l.suffix()),
            PackedOp::And => "pand".into(),
            PackedOp::Or => "por".into(),
            PackedOp::Xor => "pxor".into(),
            PackedOp::CmpEq(l) => format!("pcmpeq{}", l.suffix()),
            PackedOp::FAdd(l) => format!("add{}", l.suffix()),
            PackedOp::FSub(l) => format!("sub{}", l.suffix()),
            PackedOp::FMul(l) => format!("mul{}", l.suffix()),
            PackedOp::FDiv(l) => format!("div{}", l.suffix()),
            PackedOp::FXor(l) => format!("xor{}", l.suffix()),
            PackedOp::MulLow(l) => format!("pmull{}", l.suffix()),
            PackedOp::MulEvenDwords => "pmuludq".into(),
            PackedOp::UnpackLow(l) => format!(
                "punpckl{}",
                match l {
                    IntLane::B => "bw",
                    IntLane::W => "wd",
                    IntLane::D => "dq",
                    IntLane::Q => "qdq",
                }
            ),
            PackedOp::FUnpackLow(l) => format!("unpckl{}", l.suffix()),
            PackedOp::Shift(shift, l) => format!("{}{}", shift.prefix(), l.suffix()),
            PackedOp::CmpGt(l) => format!("pcmpgt{}", l.suffix()),
            PackedOp::FCmp(pred, l) => {
                let pred = match pred {
                    FloatCompare::Eq => "eq",
                    FloatCompare::Lt => "lt",
                    FloatCompare::Le => "le",
                    FloatCompare::Neq => "neq",
                };
                format!("cmp{pred}{}", l.suffix())
            }
            PackedOp::MinU(l) => format!("pminu{}", l.suffix()),
            PackedOp::ShuffleBytes => "pshufb".into(),
            PackedOp::CvtDwordsToFloats => "cvtdq2ps".into(),
            PackedOp::CvtFloatsToDwords => "cvttps2dq".into(),
        }
    }
}

/// x86-64 Low-level IR instruction
#[derive(Debug, Clone, PartialEq)]
pub enum X86Inst {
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
    /// MOV - Move data between registers/memory
    Mov {
        size: OperandSize,
        src: GpOperand,
        dst: GpOperand,
    },

    /// MOVABS - Move 64-bit immediate to register
    MovAbs { imm: i64, dst: Reg },

    /// MOVZX - Move with zero extension
    Movzx {
        src_size: OperandSize,
        dst_size: OperandSize,
        src: GpOperand,
        dst: Reg,
    },

    /// MOVSX - Move with sign extension
    Movsx {
        src_size: OperandSize,
        dst_size: OperandSize,
        src: GpOperand,
        dst: Reg,
    },

    /// LEA - Load effective address
    Lea { addr: MemAddr, dst: Reg },

    /// `call *sym@GOTPCREL(%rip)`: a call through the function's GOT entry,
    /// `-fno-plt`'s, lowered according to `via`.
    CallGot { sym: Symbol, via: Thunk },

    /// A symbol's address as an absolute 32-bit immediate --
    /// position-dependent code's spelling, which gcc uses: `movl $sym,
    /// %dst32`, zero-extended (`R_X86_64_32`), in the small code model, and
    /// `movq $sym, %dst`, sign-extended (`R_X86_64_32S`), in the kernel's,
    /// whose addresses are the top 2 GB.
    MovSymAddr { sym: Symbol, dst: Reg },

    /// PUSH - Push value onto stack
    Push { src: GpOperand },

    /// POP - Pop value from stack
    Pop { dst: Reg },

    // ========================================================================
    // Integer Arithmetic
    // ========================================================================
    /// ADD - Integer addition
    Add {
        size: OperandSize,
        src: GpOperand,
        dst: Reg,
    },

    /// SUB - Integer subtraction
    Sub {
        size: OperandSize,
        src: GpOperand,
        dst: Reg,
    },

    /// IMUL - Signed multiply (2-operand form: dst *= src)
    IMul2 {
        size: OperandSize,
        src: GpOperand,
        dst: Reg,
    },

    /// IDIV - Signed divide (RDX:RAX / src -> RAX quotient, RDX remainder)
    IDiv {
        size: OperandSize,
        divisor: GpOperand,
    },

    /// DIV - Unsigned divide (RDX:RAX / src -> RAX quotient, RDX remainder)
    Div {
        size: OperandSize,
        divisor: GpOperand,
    },

    /// NEG - Two's complement negation
    Neg { size: OperandSize, dst: Reg },

    /// ADC - Add with carry (dst += src + CF)
    Adc {
        size: OperandSize,
        src: GpOperand,
        dst: Reg,
    },

    /// SBB - Subtract with borrow (dst -= src + CF)
    Sbb {
        size: OperandSize,
        src: GpOperand,
        dst: Reg,
    },

    /// MUL - Unsigned multiply (1-operand form: RDX:RAX = RAX * src)
    Mul1 { size: OperandSize, src: GpOperand },

    // ========================================================================
    // Bitwise Operations
    // ========================================================================
    /// NOT - One's complement (bitwise NOT)
    Not { size: OperandSize, dst: Reg },

    /// AND - Bitwise AND
    And {
        size: OperandSize,
        src: GpOperand,
        dst: Reg,
    },

    /// OR - Bitwise OR
    Or {
        size: OperandSize,
        src: GpOperand,
        dst: Reg,
    },

    /// XOR - Bitwise exclusive OR
    Xor {
        size: OperandSize,
        src: GpOperand,
        dst: Reg,
    },

    /// SHL/SAL - Shift left
    Shl {
        size: OperandSize,
        count: ShiftCount,
        dst: Reg,
    },

    /// SHR - Logical shift right
    Shr {
        size: OperandSize,
        count: ShiftCount,
        dst: Reg,
    },

    /// SAR - Arithmetic shift right
    Sar {
        size: OperandSize,
        count: ShiftCount,
        dst: Reg,
    },

    /// SHLD - Double-precision shift left (dst = (dst:src) << count)
    Shld {
        size: OperandSize,
        count: ShiftCount,
        src: Reg,
        dst: Reg,
    },

    /// SHRD - Double-precision shift right (dst = (src:dst) >> count)
    Shrd {
        size: OperandSize,
        count: ShiftCount,
        src: Reg,
        dst: Reg,
    },

    /// ROR - Rotate right
    Ror {
        size: OperandSize,
        count: ShiftCount,
        dst: Reg,
    },

    // ========================================================================
    // Comparison and Conditional
    // ========================================================================
    /// CMP - Compare (sets flags based on dst - src)
    Cmp {
        size: OperandSize,
        src: GpOperand,
        dst: GpOperand,
    },

    /// TEST - Test (sets flags based on dst AND src)
    Test {
        size: OperandSize,
        src: GpOperand,
        dst: GpOperand,
    },

    /// SETcc - Set byte based on condition
    SetCC { cc: CondCode, dst: Reg },

    /// CMOVcc - Conditional move
    CMov {
        cc: CondCode,
        size: OperandSize,
        src: GpOperand,
        dst: Reg,
    },

    // ========================================================================
    // Control Flow
    // ========================================================================
    /// Range-checked dispatch to one local block per index.
    JumpTable(Label, Vec<Label>),
    /// JMP - Unconditional jump
    Jmp { target: Label },

    /// JMP *reg - indirect jump through a register (GNU computed goto)
    JmpIndirect { reg: Reg, via: Thunk },

    /// Jcc - Conditional jump
    Jcc { cc: CondCode, target: Label },

    /// CALL - Direct function call
    Call { target: Symbol },

    /// Indirect function call through `reg`, with retpoline `via` mode and
    /// optional CET `notrack` prefix (`nocf_check`).
    CallIndirect { reg: Reg, via: Thunk, notrack: bool },

    /// `call *sym@TLSCALL(%rax)` - invoke a TLS descriptor resolver.
    ///
    /// Its own instruction rather than a `CallTarget`, because the operand is
    /// a relocated memory reference tied to `%rax` and to the `leaq
    /// sym@TLSDESC(%rip), %rax` that must immediately precede it -- the
    /// linker matches the pair when relaxing to a static model.
    ///
    /// Not a `Call` for register allocation either: the resolver preserves
    /// every register but `%rax`, so treating it as call-like would spill
    /// floating-point values and argument registers for nothing.
    TlsDescCall { sym: Symbol },

    /// `call *(%rdi)` -- the Mach-O thread-local variable getter, called
    /// through the first word of the descriptor %rdi holds; it returns the
    /// variable's address in %rax. Its own instruction for the same reason as
    /// `TlsDescCall`: it is not a `Call` for register allocation, since the
    /// getter preserves every general register but %rax and %rdi.
    TlvCall,

    /// RET - Return from function, lowered according to `via`.
    Ret { via: Thunk },

    /// REP STOSQ - Store RAX to [RDI], repeat RCX times, advancing RDI
    /// Used for zero-initializing stack frames
    RepStosq,

    /// REP MOVSQ - Copy RCX qwords from [RSI] to [RDI], advancing both
    /// Used for large stacked aggregate arguments
    RepMovsq,

    /// UD2 - Undefined instruction (trap)
    /// Used for __builtin_unreachable() to signal unreachable code
    Ud2,

    /// ENDBR64 - the landing pad an indirect branch needs under CET's
    /// indirect-branch tracking; a NOP otherwise.
    Endbr64,

    /// `-fzero-call-used-regs`: the registers cleared before a return, in
    /// order. Pushed empty at each return and filled once the function is
    /// whole, when what it used is known.
    ClearRegs { regs: Vec<ClearedReg> },

    /// `-pg`'s call to the profiler at a function's entry, in gcc's text: a
    /// `1:` label for `-mrecord-mcount` to name, then `call routine` --
    /// through the GOT in position-independent code -- or, under
    /// `-mnop-mcount`, a five-byte nop in its place. Not a `Call` for
    /// register allocation: `mcount` preserves the argument registers, and
    /// `__fentry__` runs before the function has any state.
    ProfileCall {
        routine: &'static str,
        via_got: bool,
        nop: bool,
        record: bool,
    },

    /// RDSSPQ - read the shadow-stack pointer. A NOP when the shadow stack
    /// is off, leaving `dst` as it was.
    Rdssp { dst: Reg },

    /// INCSSPQ - pop `count`'s low eight bits' worth of entries off the
    /// shadow stack. Faults when the shadow stack is off.
    Incssp { count: Reg },

    /// `orq $0, addr` - a stack probe: a write to the stack that changes
    /// nothing, made to touch the page (`-fstack-clash-protection`).
    StackProbe { addr: MemAddr },

    // ========================================================================
    // Floating-Point (SSE)
    // ========================================================================
    /// MOVSS/MOVSD - Move scalar floating-point
    MovFp {
        size: FpFormat,
        src: XmmOperand,
        dst: XmmOperand,
    },

    /// MOVD/MOVQ - Move between GP and XMM registers
    MovGpXmm {
        size: OperandSize,
        src: Reg,
        dst: XmmReg,
    },

    /// MOVD/MOVQ - Move from XMM to GP register
    MovXmmGp {
        size: OperandSize,
        src: XmmReg,
        dst: Reg,
    },

    /// ADDSS/ADDSD - Add scalar floating-point
    AddFp {
        size: FpFormat,
        src: XmmOperand,
        dst: XmmReg,
    },

    /// SUBSS/SUBSD - Subtract scalar floating-point
    SubFp {
        size: FpFormat,
        src: XmmOperand,
        dst: XmmReg,
    },

    /// MULSS/MULSD - Multiply scalar floating-point
    MulFp {
        size: FpFormat,
        src: XmmOperand,
        dst: XmmReg,
    },

    /// DIVSS/DIVSD - Divide scalar floating-point
    DivFp {
        size: FpFormat,
        src: XmmOperand,
        dst: XmmReg,
    },

    /// SQRTSS/SQRTSD - Square root of scalar floating-point
    SqrtFp {
        size: FpFormat,
        src: XmmOperand,
        dst: XmmReg,
    },

    /// SSE4.1's `rounds{s,d} $imm, src, dst`: `src` rounded to an integer
    /// as `imm` says, into `dst`.
    RoundFp {
        size: FpFormat,
        imm: u8,
        src: XmmOperand,
        dst: XmmReg,
    },

    /// FMA's `vfmadd213s{s,d} addend, mul, dst`: `dst = mul * dst + addend`,
    /// rounded once.
    FmaAddend {
        size: FpFormat,
        addend: XmmOperand,
        mul: XmmReg,
        dst: XmmReg,
    },

    /// FMA's `vfmadd231s{s,d} mul, acc_mul, acc`:
    /// `acc = acc_mul * mul + acc`, rounded once.
    FmaAccumulate {
        size: FpFormat,
        mul: XmmOperand,
        acc_mul: XmmReg,
        acc: XmmReg,
    },

    /// FMA4's `vfmadds{s,d} add, mul, a, dst`: `dst = a * mul + add`,
    /// rounded once. At most one of `add` and `mul` is in memory.
    Fma4 {
        size: FpFormat,
        add: XmmOperand,
        mul: XmmOperand,
        a: XmmReg,
        dst: XmmReg,
    },

    /// XORPS/XORPD - XOR packed floating-point (used for zeroing/negation)
    XorFp {
        size: FpFormat,
        src: XmmReg,
        dst: XmmReg,
    },

    /// ANDPS/ANDPD - AND packed floating-point (used for absolute value)
    AndFp {
        size: FpFormat,
        src: XmmReg,
        dst: XmmReg,
    },

    /// COMISS/COMISD or UCOMISS/UCOMISD - Compare scalar floating-point,
    /// raising invalid for a quiet NaN or not, as `nan` says. The flags are
    /// the same either way.
    ComiFp {
        nan: NanCompare,
        size: FpFormat,
        src: XmmOperand,
        dst: XmmReg,
    },

    /// CVTSI2SS/CVTSI2SD - Convert integer to scalar floating-point
    CvtIntToFp {
        int_size: OperandSize,
        fp_size: FpFormat,
        src: GpOperand,
        dst: XmmReg,
    },

    /// CVTTSS2SI/CVTTSD2SI - Convert scalar FP to integer, truncating toward
    /// zero; or, unless `truncate`, CVTSS2SI/CVTSD2SI, in the current
    /// rounding direction (MXCSR's)
    CvtFpToInt {
        truncate: bool,
        fp_size: FpFormat,
        int_size: OperandSize,
        src: XmmOperand,
        dst: Reg,
    },

    /// CVTSS2SD/CVTSD2SS - Convert between FP sizes
    CvtFpFp {
        src_size: FpFormat,
        dst_size: FpFormat,
        src: XmmReg,
        dst: XmmReg,
    },

    // ========================================================================
    // x87 FPU (Long Double / 80-bit Extended Precision)
    // ========================================================================
    /// FLDT - Load 80-bit extended precision to x87 ST(0)
    X87Load { addr: MemAddr },

    /// FSTPT - Store ST(0) to 80-bit memory and pop
    X87Store { addr: MemAddr },

    /// x87 binary operation with pop (faddp, fsubrp, fmulp, fdivrp)
    /// Computes ST(1) op ST(0), pops, result in ST(0)
    X87BinOp { op: X87BinOp },

    /// FCHS - Negate ST(0)
    X87Neg,

    /// FABS - Clear the sign of ST(0)
    X87Abs,

    /// FSQRT - Replace ST(0) by its square root
    X87Sqrt,

    /// FCOMIP or FUCOMIP - Compare ST(0) with ST(1), set EFLAGS, pop ST(0),
    /// raising invalid for a quiet NaN or not, as `nan` says.
    X87CmpPop { nan: NanCompare },

    /// FSTP %st(0) - Pop and discard top of x87 stack
    X87Pop,

    /// FLDS - Load 32-bit float to x87 ST(0)
    X87LoadFloat { addr: MemAddr },

    /// FLDL - Load 64-bit double to x87 ST(0)
    X87LoadDouble { addr: MemAddr },

    /// FSTPS - Store ST(0) as 32-bit float and pop
    X87StoreFloat { addr: MemAddr },

    /// FSTPL - Store ST(0) as 64-bit double and pop
    X87StoreDouble { addr: MemAddr },

    /// FILDL - Load 32-bit integer to x87 ST(0), converting to extended precision
    X87LoadInt32 { addr: MemAddr },

    /// FILDQ - Load 64-bit integer to x87 ST(0), converting to extended precision
    X87LoadInt64 { addr: MemAddr },

    /// FISTP{S,L,Q} - Convert ST(0) to an integer of `width`, rounding as the
    /// control word's rounding-control field says, and pop.
    ///
    /// Not `fisttp`, which always truncates but is SSE3 and so not part of
    /// the x86-64 baseline. C's truncation is had by switching the control
    /// word around this; see `X86_64CodeGen::emit_x87_truncating_store`.
    X87StoreInt { width: X87IntWidth, addr: MemAddr },

    /// FNSTCW - Store the x87 control word (16 bits) to memory
    X87StoreControlWord { addr: MemAddr },

    /// FLDCW - Load the x87 control word (16 bits) from memory
    X87LoadControlWord { addr: MemAddr },

    // ========================================================================
    // Special Instructions
    // ========================================================================
    /// CLTD/CDQ - Sign extend EAX into EDX:EAX (32-bit)
    Cltd,

    /// CQTO/CQO - Sign extend RAX into RDX:RAX (64-bit)
    Cqto,

    /// BSWAP - Byte swap
    Bswap { size: OperandSize, reg: Reg },
    /// Test an indexed bit of a 32-bit mask.
    Bt32(Reg, Reg),

    /// BSF - Bit scan forward (find lowest set bit)
    /// Returns index of least significant set bit
    /// Result is undefined if src is 0
    Bsf {
        size: OperandSize,
        src: GpOperand,
        dst: Reg,
    },

    /// BSR - Bit scan reverse (find highest set bit)
    /// Returns index of most significant set bit
    /// Result is undefined if src is 0
    Bsr {
        size: OperandSize,
        src: GpOperand,
        dst: Reg,
    },

    /// XORPS with same register - Fast zero XMM register
    XorpsSelf { reg: XmmReg },

    /// A packed operation on whole XMM registers, `op src, dst`: `dst` is
    /// both the first operand and the result.
    Packed {
        op: PackedOp,
        src: XmmReg,
        dst: XmmReg,
    },

    /// PSLL/PSRL/PSRA by an immediate: shift each lane of `dst`.
    PackedShiftImm {
        shift: PackedShift,
        lane: IntLane,
        count: u8,
        dst: XmmReg,
    },

    /// A lane shuffle by an immediate selector, `op $imm, src, dst`.
    PackedShuffle {
        op: PackedShuffleOp,
        imm: u8,
        src: XmmReg,
        dst: XmmReg,
    },

    // ========================================================================
    // Atomic Instructions (C11 _Atomic support)
    // ========================================================================
    /// XCHG - atomic exchange (implicitly has LOCK prefix)
    Xchg {
        size: OperandSize,
        reg: Reg,
        mem: MemAddr,
    },

    /// LOCK CMPXCHG - atomic compare and swap
    /// Compares RAX with mem, if equal sets mem to src and ZF=1, else RAX=mem and ZF=0
    LockCmpxchg {
        size: OperandSize,
        src: Reg,
        mem: MemAddr,
    },

    /// LOCK XADD - atomic exchange and add
    /// Returns old value in reg, adds reg to mem atomically
    LockXadd {
        size: OperandSize,
        reg: Reg,
        mem: MemAddr,
    },

    /// MFENCE - full memory fence (SeqCst)
    Mfence,

    // ========================================================================
    // Directives (Architecture-Independent)
    // ========================================================================
    /// Assembler directives (labels, sections, CFI, .loc, data, etc.)
    /// These are architecture-independent and use the shared Directive type.
    Directive(Directive),
}

// LirInst Implementation

crate::arch::lir::impl_lir!(X86Inst, Jmp, Jcc, cc);

/// How an instruction accesses a machine register.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RegAccess {
    Read,
    Write,
    ReadWrite,
}

/// A physical register bank touched by an [`X86Inst`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum X86Reg {
    Gp(Reg),
    Xmm(XmmReg),
    X87,
}

impl MemAddr {
    /// Visit every general-purpose register read to compute this address.
    pub fn visit_regs(&self, f: &mut impl FnMut(X86Reg, RegAccess)) {
        match self {
            MemAddr::BaseOffset { base, .. }
            | MemAddr::FsBase(base)
            | MemAddr::SegBase { base, .. }
            | MemAddr::TlsTpoffBase { base, .. } => f(X86Reg::Gp(*base), RegAccess::Read),
            MemAddr::Scaled(base, index, _) | MemAddr::BaseIndex { base, index } => {
                f(X86Reg::Gp(*base), RegAccess::Read);
                f(X86Reg::Gp(*index), RegAccess::Read);
            }
            MemAddr::Seg { addr, .. } => addr.visit_regs(f),
            MemAddr::RipRelative(_)
            | MemAddr::GotPcrel(_)
            | MemAddr::TlsLocalExec(_)
            | MemAddr::TlsDesc(_)
            | MemAddr::Tlvp(_)
            | MemAddr::TlsGottpoff(_)
            | MemAddr::FsAbsolute(_)
            | MemAddr::SegOffset { .. }
            | MemAddr::SegRip { .. } => {}
        }
    }
}

impl GpOperand {
    fn visit_regs(&self, reg_access: RegAccess, f: &mut impl FnMut(X86Reg, RegAccess)) {
        match self {
            GpOperand::Reg(r) => f(X86Reg::Gp(*r), reg_access),
            GpOperand::Mem(addr) => addr.visit_regs(f),
            GpOperand::Imm(_) => {}
        }
    }
}

impl XmmOperand {
    fn visit_regs(&self, reg_access: RegAccess, f: &mut impl FnMut(X86Reg, RegAccess)) {
        match self {
            XmmOperand::Reg(r) => f(X86Reg::Xmm(*r), reg_access),
            XmmOperand::Mem(addr) => addr.visit_regs(f),
        }
    }
}

impl X86Inst {
    /// Visit every physical register read or written (explicitly or implicitly)
    /// by this instruction. Exhaustive over all `X86Inst` variants so new
    /// instructions must declare their register effects.
    pub fn visit_regs(&self, mut f: impl FnMut(X86Reg, RegAccess)) {
        match self {
            X86Inst::Mov { src, dst, .. } => {
                src.visit_regs(RegAccess::Read, &mut f);
                dst.visit_regs(RegAccess::Write, &mut f);
            }
            X86Inst::MovAbs { dst, .. }
            | X86Inst::MovSymAddr { dst, .. }
            | X86Inst::Rdssp { dst } => {
                f(X86Reg::Gp(*dst), RegAccess::Write);
            }
            X86Inst::Movzx { src, dst, .. }
            | X86Inst::Movsx { src, dst, .. }
            | X86Inst::Bsf { src, dst, .. }
            | X86Inst::Bsr { src, dst, .. } => {
                src.visit_regs(RegAccess::Read, &mut f);
                f(X86Reg::Gp(*dst), RegAccess::Write);
            }
            X86Inst::ScaleAdd { src, dst, .. } => {
                f(X86Reg::Gp(*src), RegAccess::Read);
                f(X86Reg::Gp(*dst), RegAccess::Write);
            }
            X86Inst::Lea { addr, dst } => {
                addr.visit_regs(&mut f);
                f(X86Reg::Gp(*dst), RegAccess::Write);
            }
            X86Inst::CallGot { via, .. } => {
                if *via != Thunk::Keep {
                    f(X86Reg::Gp(Reg::R11), RegAccess::ReadWrite);
                }
            }
            X86Inst::Push { src } => {
                src.visit_regs(RegAccess::Read, &mut f);
                f(X86Reg::Gp(Reg::Rsp), RegAccess::ReadWrite);
            }
            X86Inst::Pop { dst } => {
                f(X86Reg::Gp(*dst), RegAccess::Write);
                f(X86Reg::Gp(Reg::Rsp), RegAccess::ReadWrite);
            }
            X86Inst::Add { src, dst, .. }
            | X86Inst::Sub { src, dst, .. }
            | X86Inst::IMul2 { src, dst, .. }
            | X86Inst::Adc { src, dst, .. }
            | X86Inst::Sbb { src, dst, .. }
            | X86Inst::And { src, dst, .. }
            | X86Inst::Or { src, dst, .. }
            | X86Inst::Xor { src, dst, .. } => {
                src.visit_regs(RegAccess::Read, &mut f);
                f(X86Reg::Gp(*dst), RegAccess::ReadWrite);
            }
            X86Inst::IDiv { divisor, .. } | X86Inst::Div { divisor, .. } => {
                divisor.visit_regs(RegAccess::Read, &mut f);
                f(X86Reg::Gp(Reg::Rax), RegAccess::ReadWrite);
                f(X86Reg::Gp(Reg::Rdx), RegAccess::ReadWrite);
            }
            X86Inst::Mul1 { src, .. } => {
                src.visit_regs(RegAccess::Read, &mut f);
                f(X86Reg::Gp(Reg::Rax), RegAccess::ReadWrite);
                f(X86Reg::Gp(Reg::Rdx), RegAccess::Write);
            }
            X86Inst::Neg { dst, .. }
            | X86Inst::Not { dst, .. }
            | X86Inst::Bswap { reg: dst, .. } => {
                f(X86Reg::Gp(*dst), RegAccess::ReadWrite);
            }
            X86Inst::Bt32(index, mask) => {
                f(X86Reg::Gp(*index), RegAccess::Read);
                f(X86Reg::Gp(*mask), RegAccess::Read);
            }
            X86Inst::Shl { count, dst, .. }
            | X86Inst::Shr { count, dst, .. }
            | X86Inst::Sar { count, dst, .. }
            | X86Inst::Ror { count, dst, .. } => {
                if *count == ShiftCount::Cl {
                    f(X86Reg::Gp(Reg::Rcx), RegAccess::Read);
                }
                f(X86Reg::Gp(*dst), RegAccess::ReadWrite);
            }
            X86Inst::Shld {
                count, src, dst, ..
            }
            | X86Inst::Shrd {
                count, src, dst, ..
            } => {
                if *count == ShiftCount::Cl {
                    f(X86Reg::Gp(Reg::Rcx), RegAccess::Read);
                }
                f(X86Reg::Gp(*src), RegAccess::Read);
                f(X86Reg::Gp(*dst), RegAccess::ReadWrite);
            }
            X86Inst::Cmp { src, dst, .. } | X86Inst::Test { src, dst, .. } => {
                src.visit_regs(RegAccess::Read, &mut f);
                dst.visit_regs(RegAccess::Read, &mut f);
            }
            X86Inst::SetCC { dst, .. } => {
                f(X86Reg::Gp(*dst), RegAccess::Write);
            }
            X86Inst::CMov { src, dst, .. } => {
                src.visit_regs(RegAccess::Read, &mut f);
                f(X86Reg::Gp(*dst), RegAccess::ReadWrite);
            }
            X86Inst::JmpIndirect { reg, .. } | X86Inst::CallIndirect { reg, .. } => {
                f(X86Reg::Gp(*reg), RegAccess::Read);
            }
            X86Inst::TlsDescCall { .. } => {
                f(X86Reg::Gp(Reg::Rax), RegAccess::ReadWrite);
            }
            X86Inst::TlvCall => {
                f(X86Reg::Gp(Reg::Rdi), RegAccess::ReadWrite);
                f(X86Reg::Gp(Reg::Rax), RegAccess::Write);
            }
            X86Inst::RepStosq => {
                f(X86Reg::Gp(Reg::Rax), RegAccess::Read);
                f(X86Reg::Gp(Reg::Rcx), RegAccess::ReadWrite);
                f(X86Reg::Gp(Reg::Rdi), RegAccess::ReadWrite);
            }
            X86Inst::RepMovsq => {
                f(X86Reg::Gp(Reg::Rcx), RegAccess::ReadWrite);
                f(X86Reg::Gp(Reg::Rsi), RegAccess::ReadWrite);
                f(X86Reg::Gp(Reg::Rdi), RegAccess::ReadWrite);
            }
            X86Inst::Incssp { count } => {
                f(X86Reg::Gp(*count), RegAccess::Read);
            }
            X86Inst::StackProbe { addr } => {
                addr.visit_regs(&mut f);
            }
            X86Inst::MovFp { src, dst, .. } => {
                src.visit_regs(RegAccess::Read, &mut f);
                dst.visit_regs(RegAccess::Write, &mut f);
            }
            X86Inst::MovGpXmm { src, dst, .. } => {
                f(X86Reg::Gp(*src), RegAccess::Read);
                f(X86Reg::Xmm(*dst), RegAccess::Write);
            }
            X86Inst::MovXmmGp { src, dst, .. } => {
                f(X86Reg::Xmm(*src), RegAccess::Read);
                f(X86Reg::Gp(*dst), RegAccess::Write);
            }
            X86Inst::AddFp { src, dst, .. }
            | X86Inst::SubFp { src, dst, .. }
            | X86Inst::MulFp { src, dst, .. }
            | X86Inst::DivFp { src, dst, .. } => {
                src.visit_regs(RegAccess::Read, &mut f);
                f(X86Reg::Xmm(*dst), RegAccess::ReadWrite);
            }
            X86Inst::SqrtFp { src, dst, .. } | X86Inst::RoundFp { src, dst, .. } => {
                src.visit_regs(RegAccess::Read, &mut f);
                f(X86Reg::Xmm(*dst), RegAccess::Write);
            }
            X86Inst::FmaAddend {
                addend, mul, dst, ..
            } => {
                addend.visit_regs(RegAccess::Read, &mut f);
                f(X86Reg::Xmm(*mul), RegAccess::Read);
                f(X86Reg::Xmm(*dst), RegAccess::ReadWrite);
            }
            X86Inst::FmaAccumulate {
                mul, acc_mul, acc, ..
            } => {
                mul.visit_regs(RegAccess::Read, &mut f);
                f(X86Reg::Xmm(*acc_mul), RegAccess::Read);
                f(X86Reg::Xmm(*acc), RegAccess::ReadWrite);
            }
            X86Inst::Fma4 {
                add, mul, a, dst, ..
            } => {
                add.visit_regs(RegAccess::Read, &mut f);
                mul.visit_regs(RegAccess::Read, &mut f);
                f(X86Reg::Xmm(*a), RegAccess::Read);
                f(X86Reg::Xmm(*dst), RegAccess::Write);
            }
            X86Inst::XorFp { src, dst, .. }
            | X86Inst::AndFp { src, dst, .. }
            | X86Inst::Packed { src, dst, .. } => {
                f(X86Reg::Xmm(*src), RegAccess::Read);
                f(X86Reg::Xmm(*dst), RegAccess::ReadWrite);
            }
            X86Inst::ComiFp { src, dst, .. } => {
                src.visit_regs(RegAccess::Read, &mut f);
                f(X86Reg::Xmm(*dst), RegAccess::Read);
            }
            X86Inst::CvtIntToFp { src, dst, .. } => {
                src.visit_regs(RegAccess::Read, &mut f);
                f(X86Reg::Xmm(*dst), RegAccess::Write);
            }
            X86Inst::CvtFpToInt { src, dst, .. } => {
                src.visit_regs(RegAccess::Read, &mut f);
                f(X86Reg::Gp(*dst), RegAccess::Write);
            }
            X86Inst::CvtFpFp { src, dst, .. } | X86Inst::PackedShuffle { src, dst, .. } => {
                f(X86Reg::Xmm(*src), RegAccess::Read);
                f(X86Reg::Xmm(*dst), RegAccess::Write);
            }
            X86Inst::XorpsSelf { reg } => {
                f(X86Reg::Xmm(*reg), RegAccess::Write);
            }
            X86Inst::PackedShiftImm { dst, .. } => {
                f(X86Reg::Xmm(*dst), RegAccess::ReadWrite);
            }
            X86Inst::X87Load { addr }
            | X86Inst::X87Store { addr }
            | X86Inst::X87LoadFloat { addr }
            | X86Inst::X87LoadDouble { addr }
            | X86Inst::X87StoreFloat { addr }
            | X86Inst::X87StoreDouble { addr }
            | X86Inst::X87LoadInt32 { addr }
            | X86Inst::X87LoadInt64 { addr }
            | X86Inst::X87StoreInt { addr, .. } => {
                addr.visit_regs(&mut f);
                f(X86Reg::X87, RegAccess::ReadWrite);
            }
            X86Inst::X87StoreControlWord { addr } | X86Inst::X87LoadControlWord { addr } => {
                addr.visit_regs(&mut f);
            }
            X86Inst::X87BinOp { .. }
            | X86Inst::X87Neg
            | X86Inst::X87Abs
            | X86Inst::X87Sqrt
            | X86Inst::X87CmpPop { .. }
            | X86Inst::X87Pop => {
                f(X86Reg::X87, RegAccess::ReadWrite);
            }
            X86Inst::Cltd | X86Inst::Cqto => {
                f(X86Reg::Gp(Reg::Rax), RegAccess::Read);
                f(X86Reg::Gp(Reg::Rdx), RegAccess::Write);
            }
            X86Inst::Xchg { reg, mem, .. } | X86Inst::LockXadd { reg, mem, .. } => {
                mem.visit_regs(&mut f);
                f(X86Reg::Gp(*reg), RegAccess::ReadWrite);
            }
            X86Inst::LockCmpxchg { src, mem, .. } => {
                mem.visit_regs(&mut f);
                f(X86Reg::Gp(*src), RegAccess::Read);
                f(X86Reg::Gp(Reg::Rax), RegAccess::ReadWrite);
            }
            X86Inst::ClearRegs { regs } => {
                for reg in regs {
                    match reg {
                        ClearedReg::Gp(r) => f(X86Reg::Gp(*r), RegAccess::Write),
                        ClearedReg::Xmm(x) => f(X86Reg::Xmm(*x), RegAccess::Write),
                        ClearedReg::X87 => f(X86Reg::X87, RegAccess::Write),
                    }
                }
            }
            X86Inst::JumpTable(..) => {
                f(X86Reg::Gp(Reg::R10), RegAccess::ReadWrite);
                f(X86Reg::Gp(Reg::R11), RegAccess::Write);
            }
            X86Inst::Jmp { .. }
            | X86Inst::Jcc { .. }
            | X86Inst::Call { .. }
            | X86Inst::Ret { .. }
            | X86Inst::Ud2
            | X86Inst::Endbr64
            | X86Inst::ProfileCall { .. }
            | X86Inst::Mfence
            | X86Inst::Directive(_) => {}
        }
    }
}

// EmitAsm Implementation

impl EmitAsm for X86Inst {
    fn emit(&self, target: &Target, out: &mut String) {
        match self {
            // Data Movement
            X86Inst::Mov { size, src, dst } => {
                Self::emit_alu2_to_operand("mov", size, src, dst, target, out)
            }
            X86Inst::MovAbs { imm, dst } => {
                let _ = writeln!(out, "    movabsq ${}, {}", imm, dst.name64());
            }

            X86Inst::Movzx {
                src_size,
                dst_size,
                src,
                dst,
            } => Self::emit_movzx(src_size, dst_size, src, dst, target, out),
            X86Inst::Movsx {
                src_size,
                dst_size,
                src,
                dst,
            } => Self::emit_movsx(src_size, dst_size, src, dst, target, out),
            X86Inst::ScaleAdd {
                size,
                src,
                shift,
                dst,
            } => {
                let _ = writeln!(
                    out,
                    "    lea{} ({1},{1},{2}), {3}",
                    size.x86_suffix(),
                    src.name64(),
                    1u8 << shift,
                    dst.name_for_size(size.bits())
                );
            }
            X86Inst::Lea { addr, dst } => {
                let _ = writeln!(out, "    leaq {}, {}", addr.format(target), dst.name64());
            }
            X86Inst::CallGot { sym, via } => {
                let sym = sym.format_for_target(target);
                if *via == Thunk::Keep {
                    let _ = writeln!(out, "    call *{sym}@GOTPCREL(%rip)");
                } else {
                    // A thunk takes its target in a register: %r11, which
                    // no argument travels in.
                    let _ = writeln!(out, "    movq {sym}@GOTPCREL(%rip), %r11");
                    emit_indirect_branch(out, target, *via, Branch::Call, Reg::R11, false);
                }
            }
            X86Inst::MovSymAddr { sym, dst } => {
                let sym = sym.format_for_target(target);
                let _ = match target.x86.code_model {
                    CodeModel::Small => writeln!(out, "    movl ${sym}, {}", dst.name32()),
                    CodeModel::Kernel => writeln!(out, "    movq ${sym}, {}", dst.name64()),
                };
            }

            X86Inst::Push { src } => {
                let _ = writeln!(out, "    pushq {}", src.format(OperandSize::B64, target));
            }

            X86Inst::Pop { dst } => {
                let _ = writeln!(out, "    popq {}", dst.name64());
            }

            // Integer Arithmetic
            X86Inst::Add { size, src, dst } => {
                Self::emit_alu2_to_reg("add", size, src, dst, target, out)
            }
            X86Inst::Sub { size, src, dst } => {
                Self::emit_alu2_to_reg("sub", size, src, dst, target, out)
            }
            X86Inst::IMul2 { size, src, dst } => {
                Self::emit_alu2_to_reg("imul", size, src, dst, target, out)
            }
            X86Inst::IDiv { size, divisor } => {
                Self::emit_divide("idiv", size, divisor, target, out)
            }
            X86Inst::Div { size, divisor } => Self::emit_divide("div", size, divisor, target, out),
            X86Inst::Neg { size, dst } => {
                let _ = writeln!(
                    out,
                    "    neg{} {}",
                    size.x86_suffix(),
                    dst.name_for_size(size.bits())
                );
            }

            X86Inst::Adc { size, src, dst } => {
                Self::emit_alu2_to_reg("adc", size, src, dst, target, out)
            }
            X86Inst::Sbb { size, src, dst } => {
                Self::emit_alu2_to_reg("sbb", size, src, dst, target, out)
            }
            X86Inst::Mul1 { size, src } => {
                let _ = writeln!(
                    out,
                    "    mul{} {}",
                    size.x86_suffix(),
                    src.format(*size, target)
                );
            }

            // Bitwise Operations
            X86Inst::Not { size, dst } => {
                let _ = writeln!(
                    out,
                    "    not{} {}",
                    size.x86_suffix(),
                    dst.name_for_size(size.bits())
                );
            }

            X86Inst::And { size, src, dst } => {
                Self::emit_alu2_to_reg("and", size, src, dst, target, out)
            }
            X86Inst::Or { size, src, dst } => {
                Self::emit_alu2_to_reg("or", size, src, dst, target, out)
            }
            X86Inst::Xor { size, src, dst } => {
                Self::emit_alu2_to_reg("xor", size, src, dst, target, out)
            }
            X86Inst::Shl { size, count, dst } => Self::emit_shift("shl", size, count, dst, out),
            X86Inst::Shr { size, count, dst } => Self::emit_shift("shr", size, count, dst, out),
            X86Inst::Sar { size, count, dst } => Self::emit_shift("sar", size, count, dst, out),
            X86Inst::Shld {
                size,
                count,
                src,
                dst,
            } => Self::emit_double_shift("shld", size, count, src, dst, out),
            X86Inst::Shrd {
                size,
                count,
                src,
                dst,
            } => Self::emit_double_shift("shrd", size, count, src, dst, out),
            X86Inst::Ror { size, count, dst } => Self::emit_shift("ror", size, count, dst, out),
            // Comparison and Conditional
            X86Inst::Cmp { size, src, dst } => {
                Self::emit_alu2_to_operand("cmp", size, src, dst, target, out)
            }
            X86Inst::Test { size, src, dst } => {
                Self::emit_alu2_to_operand("test", size, src, dst, target, out)
            }
            X86Inst::SetCC { cc, dst } => {
                let _ = writeln!(out, "    set{} {}", cc.x86_suffix(), dst.name8());
            }

            X86Inst::CMov { cc, size, src, dst } => {
                let _ = writeln!(
                    out,
                    "    cmov{}{} {}, {}",
                    cc.x86_suffix(),
                    size.x86_suffix(),
                    src.format(*size, target),
                    dst.name_for_size(size.bits())
                );
            }

            // Control Flow
            X86Inst::JumpTable(base, table) => {
                let base = base.name(target);
                let _=writeln!(out,"    leaq {base}(%rip), %r11\n    movslq (%r11,%r10,4), %r10\n    addq %r11, %r10\n    jmp *%r10\n    .p2align 2\n{base}:");
                for dst in table {
                    let _ = writeln!(out, "    .long {}-{base}", dst.name(target));
                }
            }
            X86Inst::Jmp { target: lbl } => {
                let _ = writeln!(out, "    jmp {}", lbl.name(target));
            }
            X86Inst::JmpIndirect { reg, via } => {
                emit_indirect_branch(out, target, *via, Branch::Jmp, *reg, false);
            }

            X86Inst::Jcc { cc, target: lbl } => {
                let _ = writeln!(out, "    j{} {}", cc.x86_suffix(), lbl.name(target));
            }

            X86Inst::TlvCall => {
                let _ = writeln!(out, "    call *(%rdi)");
            }
            X86Inst::TlsDescCall { sym } => {
                let _ = writeln!(
                    out,
                    "    call *{}@TLSCALL(%rax)",
                    sym.format_for_target(target)
                );
            }

            X86Inst::Call { target: sym } => {
                // On Linux/FreeBSD, external symbols need @PLT for PIC
                let sym_name = sym.format_for_target(target);
                match target.os {
                    Os::Linux | Os::FreeBSD if !sym.is_local => {
                        let _ = writeln!(out, "    call {}@PLT", sym_name);
                    }
                    _ => {
                        let _ = writeln!(out, "    call {}", sym_name);
                    }
                }
            }

            X86Inst::CallIndirect { reg, via, notrack } => {
                emit_indirect_branch(out, target, *via, Branch::Call, *reg, *notrack);
            }

            X86Inst::Ret { via } => emit_return(out, target, *via),

            X86Inst::RepStosq => {
                let _ = writeln!(out, "    rep stosq");
            }

            X86Inst::RepMovsq => {
                let _ = writeln!(out, "    rep movsq");
            }

            X86Inst::Ud2 => {
                let _ = writeln!(out, "    ud2");
            }

            X86Inst::Endbr64 => {
                let _ = writeln!(out, "    endbr64");
            }

            X86Inst::ClearRegs { regs } => {
                for reg in regs {
                    match reg {
                        ClearedReg::Gp(r) => {
                            let _ = writeln!(out, "    xorl {0}, {0}", r.name32());
                        }
                        ClearedReg::Xmm(x) => {
                            let _ = writeln!(out, "    pxor {0}, {0}", x.name());
                        }
                        // The x87 stack, emptied: eight zeros pushed and
                        // popped overwrite all eight registers.
                        ClearedReg::X87 => {
                            for _ in 0..8 {
                                let _ = writeln!(out, "    fldz");
                            }
                            for _ in 0..8 {
                                let _ = writeln!(out, "    fstp %st(0)");
                            }
                        }
                    }
                }
            }

            X86Inst::ProfileCall {
                routine,
                via_got,
                nop,
                record,
            } => {
                let _ = writeln!(out, "1:");
                if *nop {
                    let _ = writeln!(out, "    .byte 0x0f, 0x1f, 0x44, 0x00, 0x00");
                } else if *via_got {
                    let _ = writeln!(out, "    call *{routine}@GOTPCREL(%rip)");
                } else {
                    let _ = writeln!(out, "    call {routine}");
                }
                if *record {
                    let _ = writeln!(out, "    .section __mcount_loc, \"a\",@progbits");
                    let _ = writeln!(out, "    .quad 1b");
                    let _ = writeln!(out, "    .previous");
                }
            }

            X86Inst::Rdssp { dst } => {
                let _ = writeln!(out, "    rdsspq {}", dst.name64());
            }

            X86Inst::Incssp { count } => {
                let _ = writeln!(out, "    incsspq {}", count.name64());
            }

            X86Inst::StackProbe { addr } => {
                let _ = writeln!(out, "    orq $0, {}", addr.format(target));
            }

            // Floating-Point
            X86Inst::MovFp { size, src, dst } => Self::emit_mov_fp(size, src, dst, target, out),
            X86Inst::MovGpXmm { size, src, dst } => {
                let op = if size.bits() <= 32 { "movd" } else { "movq" };
                let _ = writeln!(
                    out,
                    "    {} {}, {}",
                    op,
                    src.name_for_size(size.bits()),
                    dst.name()
                );
            }

            X86Inst::MovXmmGp { size, src, dst } => {
                let op = if size.bits() <= 32 { "movd" } else { "movq" };
                let _ = writeln!(
                    out,
                    "    {} {}, {}",
                    op,
                    src.name(),
                    dst.name_for_size(size.bits())
                );
            }

            X86Inst::AddFp { size, src, dst } => {
                Self::emit_fp_alu("add", size, src, dst, target, out)
            }
            X86Inst::SubFp { size, src, dst } => {
                Self::emit_fp_alu("sub", size, src, dst, target, out)
            }
            X86Inst::MulFp { size, src, dst } => {
                Self::emit_fp_alu("mul", size, src, dst, target, out)
            }
            X86Inst::DivFp { size, src, dst } => {
                Self::emit_fp_alu("div", size, src, dst, target, out)
            }
            X86Inst::SqrtFp { size, src, dst } => {
                Self::emit_fp_alu("sqrt", size, src, dst, target, out)
            }
            X86Inst::RoundFp {
                size,
                imm,
                src,
                dst,
            } => {
                let _ = writeln!(
                    out,
                    "    round{} ${imm}, {}, {}",
                    size.x86_suffix(),
                    src.format(target),
                    dst.name()
                );
            }
            X86Inst::FmaAddend {
                size,
                addend,
                mul,
                dst,
            } => {
                let _ = writeln!(
                    out,
                    "    vfmadd213{} {}, {}, {}",
                    size.x86_suffix(),
                    addend.format(target),
                    mul.name(),
                    dst.name()
                );
            }
            X86Inst::FmaAccumulate {
                size,
                mul,
                acc_mul,
                acc,
            } => {
                let _ = writeln!(
                    out,
                    "    vfmadd231{} {}, {}, {}",
                    size.x86_suffix(),
                    mul.format(target),
                    acc_mul.name(),
                    acc.name()
                );
            }
            X86Inst::Fma4 {
                size,
                add,
                mul,
                a,
                dst,
            } => {
                let _ = writeln!(
                    out,
                    "    vfmadd{} {}, {}, {}, {}",
                    size.x86_suffix(),
                    add.format(target),
                    mul.format(target),
                    a.name(),
                    dst.name()
                );
            }
            X86Inst::XorFp { size, src, dst } => {
                let _ = writeln!(
                    out,
                    "    xor{} {}, {}",
                    size.x86_packed_suffix(),
                    src.name(),
                    dst.name()
                );
            }
            X86Inst::AndFp { size, src, dst } => {
                let _ = writeln!(
                    out,
                    "    and{} {}, {}",
                    size.x86_packed_suffix(),
                    src.name(),
                    dst.name()
                );
            }

            X86Inst::ComiFp {
                nan,
                size,
                src,
                dst,
            } => {
                let op = match nan {
                    NanCompare::Quiet => "ucomi",
                    NanCompare::Signaling => "comi",
                };
                Self::emit_fp_alu(op, size, src, dst, target, out)
            }
            X86Inst::CvtIntToFp {
                int_size,
                fp_size,
                src,
                dst,
            } => Self::emit_cvt_int_to_fp(int_size, fp_size, src, dst, target, out),
            X86Inst::CvtFpToInt {
                truncate,
                fp_size,
                int_size,
                src,
                dst,
            } => Self::emit_cvt_fp_to_int(*truncate, fp_size, int_size, src, dst, target, out),
            X86Inst::CvtFpFp {
                src_size,
                dst_size,
                src,
                dst,
            } => {
                let _ = writeln!(
                    out,
                    "    cvt{}2{} {}, {}",
                    src_size.x86_suffix(),
                    dst_size.x86_suffix(),
                    src.name(),
                    dst.name()
                );
            }

            // x87 FPU Instructions
            X86Inst::X87Load { addr } => Self::emit_x87_mem("fldt", addr, target, out),
            X86Inst::X87Store { addr } => Self::emit_x87_mem("fstpt", addr, target, out),
            X86Inst::X87BinOp { op } => {
                let mnemonic = match op {
                    X87BinOp::Add => "faddp",
                    X87BinOp::Sub => "fsubrp", // ST(1) = ST(1) - ST(0)
                    X87BinOp::Mul => "fmulp",
                    X87BinOp::Div => "fdivrp", // ST(1) = ST(1) / ST(0)
                };
                let _ = writeln!(out, "    {} %st, %st(1)", mnemonic);
            }

            X86Inst::X87Neg => {
                let _ = writeln!(out, "    fchs");
            }

            X86Inst::X87Abs => {
                let _ = writeln!(out, "    fabs");
            }

            X86Inst::X87Sqrt => {
                let _ = writeln!(out, "    fsqrt");
            }

            X86Inst::X87CmpPop { nan } => {
                let op = match nan {
                    NanCompare::Quiet => "fucomip",
                    NanCompare::Signaling => "fcomip",
                };
                let _ = writeln!(out, "    {op} %st(1), %st");
            }

            X86Inst::X87Pop => {
                let _ = writeln!(out, "    fstp %st(0)");
            }

            X86Inst::X87LoadFloat { addr } => Self::emit_x87_mem("flds", addr, target, out),
            X86Inst::X87LoadDouble { addr } => Self::emit_x87_mem("fldl", addr, target, out),
            X86Inst::X87StoreFloat { addr } => Self::emit_x87_mem("fstps", addr, target, out),
            X86Inst::X87StoreDouble { addr } => Self::emit_x87_mem("fstpl", addr, target, out),
            X86Inst::X87LoadInt32 { addr } => Self::emit_x87_mem("fildl", addr, target, out),
            X86Inst::X87LoadInt64 { addr } => Self::emit_x87_mem("fildq", addr, target, out),
            X86Inst::X87StoreInt { width, addr } => {
                Self::emit_x87_mem(width.fistp(), addr, target, out)
            }
            X86Inst::X87StoreControlWord { addr } => {
                Self::emit_x87_mem("fnstcw", addr, target, out)
            }
            X86Inst::X87LoadControlWord { addr } => Self::emit_x87_mem("fldcw", addr, target, out),
            // Special Instructions
            X86Inst::Cltd => {
                let _ = writeln!(out, "    cltd");
            }

            X86Inst::Cqto => {
                let _ = writeln!(out, "    cqto");
            }

            X86Inst::Bt32(index, mask) => {
                let _ = writeln!(out, "    btl {}, {}", index.name32(), mask.name32());
            }
            X86Inst::Bswap { size, reg } => Self::emit_bswap(size, reg, out),
            X86Inst::Bsf { size, src, dst } => {
                Self::emit_alu2_to_reg("bsf", size, src, dst, target, out)
            }
            X86Inst::Bsr { size, src, dst } => {
                Self::emit_alu2_to_reg("bsr", size, src, dst, target, out)
            }
            X86Inst::XorpsSelf { reg } => {
                let _ = writeln!(out, "    xorps {}, {}", reg.name(), reg.name());
            }
            X86Inst::Packed { op, src, dst } => {
                let _ = writeln!(out, "    {} {}, {}", op.mnemonic(), src.name(), dst.name());
            }
            X86Inst::PackedShiftImm {
                shift,
                lane,
                count,
                dst,
            } => {
                let _ = writeln!(
                    out,
                    "    {}{} ${}, {}",
                    shift.prefix(),
                    lane.suffix(),
                    count,
                    dst.name()
                );
            }
            X86Inst::PackedShuffle { op, imm, src, dst } => {
                let _ = writeln!(
                    out,
                    "    {} ${}, {}, {}",
                    op.mnemonic(),
                    imm,
                    src.name(),
                    dst.name()
                );
            }

            // Atomic Instructions
            X86Inst::Xchg { size, reg, mem } => {
                // XCHG implicitly has LOCK semantics
                let _ = writeln!(
                    out,
                    "    xchg{} {}, {}",
                    size.x86_suffix(),
                    reg.name_for_size(size.bits()),
                    mem.format(target)
                );
            }

            X86Inst::LockCmpxchg { size, src, mem } => {
                let _ = writeln!(
                    out,
                    "    lock cmpxchg{} {}, {}",
                    size.x86_suffix(),
                    src.name_for_size(size.bits()),
                    mem.format(target)
                );
            }

            X86Inst::LockXadd { size, reg, mem } => {
                let _ = writeln!(
                    out,
                    "    lock xadd{} {}, {}",
                    size.x86_suffix(),
                    reg.name_for_size(size.bits()),
                    mem.format(target)
                );
            }

            X86Inst::Mfence => {
                let _ = writeln!(out, "    mfence");
            }

            // Directives - delegate to shared implementation
            X86Inst::Directive(dir) => {
                dir.emit(target, out);
            }
        }
    }
}

impl X86Inst {
    /// `op{suffix} src, dst` where either operand may be memory.
    fn emit_alu2_to_operand(
        op: &str,
        size: &OperandSize,
        src: &GpOperand,
        dst: &GpOperand,
        target: &Target,
        out: &mut String,
    ) {
        let _ = writeln!(
            out,
            "    {op}{} {}, {}",
            size.x86_suffix(),
            src.format(*size, target),
            dst.format(*size, target)
        );
    }

    /// `op{suffix} src, dst` where dst is a register.
    fn emit_alu2_to_reg(
        op: &str,
        size: &OperandSize,
        src: &GpOperand,
        dst: &Reg,
        target: &Target,
        out: &mut String,
    ) {
        let _ = writeln!(
            out,
            "    {op}{} {}, {}",
            size.x86_suffix(),
            src.format(*size, target),
            dst.name_for_size(size.bits())
        );
    }

    /// `op{suffix} divisor` -- unsigned or signed division.
    fn emit_divide(
        op: &str,
        size: &OperandSize,
        divisor: &GpOperand,
        target: &Target,
        out: &mut String,
    ) {
        let _ = writeln!(
            out,
            "    {op}{} {}",
            size.x86_suffix(),
            divisor.format(*size, target)
        );
    }

    /// `op{suffix} count, dst` -- a shift or rotate by an immediate or by %cl.
    fn emit_shift(op: &str, size: &OperandSize, count: &ShiftCount, dst: &Reg, out: &mut String) {
        let count_str = match count {
            ShiftCount::Imm(n) => format!("${}", n),
            ShiftCount::Cl => "%cl".to_string(),
        };
        let _ = writeln!(
            out,
            "    {op}{} {}, {}",
            size.x86_suffix(),
            count_str,
            dst.name_for_size(size.bits())
        );
    }

    /// `op{suffix} count, src, dst` -- a double-precision shift.
    fn emit_double_shift(
        op: &str,
        size: &OperandSize,
        count: &ShiftCount,
        src: &Reg,
        dst: &Reg,
        out: &mut String,
    ) {
        let count_str = match count {
            ShiftCount::Imm(n) => format!("${}", n),
            ShiftCount::Cl => "%cl".to_string(),
        };
        let _ = writeln!(
            out,
            "    {op}{} {}, {}, {}",
            size.x86_suffix(),
            count_str,
            src.name_for_size(size.bits()),
            dst.name_for_size(size.bits())
        );
    }

    /// `op{suffix} src, xmm_dst` -- a two-operand SSE instruction.
    fn emit_fp_alu(
        op: &str,
        size: &FpFormat,
        src: &XmmOperand,
        dst: &XmmReg,
        target: &Target,
        out: &mut String,
    ) {
        let _ = writeln!(
            out,
            "    {op}{} {}, {}",
            size.x86_suffix(),
            src.format(target),
            dst.name()
        );
    }

    /// `op addr` -- an x87 load or store naming its own operand width.
    fn emit_x87_mem(op: &str, addr: &MemAddr, target: &Target, out: &mut String) {
        let _ = writeln!(out, "    {op} {}", addr.format(target));
    }

    fn emit_movzx(
        src_size: &OperandSize,
        dst_size: &OperandSize,
        src: &GpOperand,
        dst: &Reg,
        target: &Target,
        out: &mut String,
    ) {
        let op = match (src_size, dst_size) {
            (OperandSize::B8, OperandSize::B16) => "movzbw",
            (OperandSize::B8, OperandSize::B32) => "movzbl",
            (OperandSize::B8, OperandSize::B64) => "movzbq",
            (OperandSize::B16, OperandSize::B32) => "movzwl",
            (OperandSize::B16, OperandSize::B64) => "movzwq",
            // `movz` extends from a byte or a word only; a 32-bit
            // source is already zero-extended by an ordinary `movl`.
            // Anything else is a malformed instruction, so panic
            // rather than emit a silently-narrower load.
            (s, d) => panic!("no movz encoding from {s:?} to {d:?}"),
        };
        let _ = writeln!(
            out,
            "    {} {}, {}",
            op,
            src.format(*src_size, target),
            dst.name_for_size(dst_size.bits())
        );
    }

    fn emit_movsx(
        src_size: &OperandSize,
        dst_size: &OperandSize,
        src: &GpOperand,
        dst: &Reg,
        target: &Target,
        out: &mut String,
    ) {
        let op = match (src_size, dst_size) {
            (OperandSize::B8, OperandSize::B16) => "movsbw",
            (OperandSize::B8, OperandSize::B32) => "movsbl",
            (OperandSize::B8, OperandSize::B64) => "movsbq",
            (OperandSize::B16, OperandSize::B32) => "movswl",
            (OperandSize::B16, OperandSize::B64) => "movswq",
            (OperandSize::B32, OperandSize::B64) => "movslq",
            _ => "movsbl", // fallback
        };
        let _ = writeln!(
            out,
            "    {} {}, {}",
            op,
            src.format(*src_size, target),
            dst.name_for_size(dst_size.bits())
        );
    }

    // Floating-Point
    fn emit_mov_fp(
        size: &FpFormat,
        src: &XmmOperand,
        dst: &XmmOperand,
        target: &Target,
        out: &mut String,
    ) {
        // A binary128 occupies the whole register, so it moves as a
        // packed 16-byte quantity rather than as a scalar: there is no
        // `movsq`. `movaps` between registers; `movups` whenever
        // memory is involved, because a 16-byte stack slot is not
        // guaranteed to be 16-byte aligned.
        if *size == FpFormat::Binary128 {
            let both_regs = matches!((src, dst), (XmmOperand::Reg(_), XmmOperand::Reg(_)));
            let op = if both_regs { "movaps" } else { "movups" };
            let _ = writeln!(
                out,
                "    {} {}, {}",
                op,
                src.format(target),
                dst.format(target)
            );
        } else {
            let _ = writeln!(
                out,
                "    mov{} {}, {}",
                size.x86_suffix(),
                src.format(target),
                dst.format(target)
            );
        }
    }

    fn emit_cvt_int_to_fp(
        int_size: &OperandSize,
        fp_size: &FpFormat,
        src: &GpOperand,
        dst: &XmmReg,
        target: &Target,
        out: &mut String,
    ) {
        let int_suffix = if int_size.bits() <= 32 { "l" } else { "q" };
        let _ = writeln!(
            out,
            "    cvtsi2{}{} {}, {}",
            fp_size.x86_suffix(),
            int_suffix,
            src.format(*int_size, target),
            dst.name()
        );
    }

    fn emit_cvt_fp_to_int(
        truncate: bool,
        fp_size: &FpFormat,
        int_size: &OperandSize,
        src: &XmmOperand,
        dst: &Reg,
        target: &Target,
        out: &mut String,
    ) {
        let int_suffix = if int_size.bits() <= 32 { "l" } else { "q" };
        let _ = writeln!(
            out,
            "    cvt{}{}2si{} {}, {}",
            if truncate { "t" } else { "" },
            fp_size.x86_suffix(),
            int_suffix,
            src.format(target),
            dst.name_for_size(int_size.bits())
        );
    }

    fn emit_bswap(size: &OperandSize, reg: &Reg, out: &mut String) {
        if size.bits() == 16 {
            // x86 bswap doesn't work for 16-bit, use xchg or rol
            let _ = writeln!(out, "    rolw $8, {}", reg.name16());
        } else {
            let _ = writeln!(
                out,
                "    bswap{}",
                if size.bits() == 32 {
                    format!(" {}", reg.name32())
                } else {
                    format!(" {}", reg.name64())
                }
            );
        }
    }
}

/// Count the set bits of `x` in place, at the width of `size`, using only
/// baseline x86-64 instructions.
///
/// c17 targets the x86-64 baseline (x86-64-v1), and POPCNT is not in it:
/// emitting `popcnt` raises SIGILL on a processor without the extension.
/// This is the standard branch-free SWAR count instead:
///
/// ```text
/// x = x - ((x & 0xAA..) >> 1)          // 2-bit field counts
/// x = (x & 0x33..) + ((x & 0xCC..) >> 2) // 4-bit field counts
/// x = (x + (x >> 4)) & 0x0F..          // byte counts
/// x = (x * 0x0101..) >> (width - 8)    // sum of the bytes
/// ```
///
/// Masking before shifting (`(x & 0xAA..) >> 1` rather than
/// `(x >> 1) & 0x55..`) is the same value, and it is what lets the whole
/// sequence run in two registers: every 64-bit mask needs a register of its
/// own, since `and` takes at most a 32-bit immediate, and each mask is
/// consumed by the one instruction after it is loaded into `tmp`. The
/// second step takes `x & 0x33..` as `x - (x & 0xCC..)`, for the same reason.
///
/// `x` must hold the value zero-extended to `size`; `tmp` is clobbered. The
/// count is left in `x`, and fits in its low byte. `__builtin_parity*`
/// is the low bit of this same count (see `parse/builtin_expr.rs`), so it
/// has no sequence of its own.
pub fn popcount_sequence(size: OperandSize, x: Reg, tmp: Reg) -> Vec<X86Inst> {
    let bits = size.bits();
    debug_assert!(bits == 32 || bits == 64, "popcount of a {bits}-bit value");
    let load_mask = |byte: u8| {
        let pattern = u64::from_ne_bytes([byte; 8]);
        if bits == 64 {
            X86Inst::MovAbs {
                imm: pattern as i64,
                dst: tmp,
            }
        } else {
            X86Inst::Mov {
                size,
                src: GpOperand::Imm(i64::from(pattern as u32)),
                dst: GpOperand::Reg(tmp),
            }
        }
    };
    let shr = |count: u8, dst: Reg| X86Inst::Shr {
        size,
        count: ShiftCount::Imm(count),
        dst,
    };
    let and_x_into_tmp = X86Inst::And {
        size,
        src: GpOperand::Reg(x),
        dst: tmp,
    };
    let sub_tmp = X86Inst::Sub {
        size,
        src: GpOperand::Reg(tmp),
        dst: x,
    };
    let add_tmp = X86Inst::Add {
        size,
        src: GpOperand::Reg(tmp),
        dst: x,
    };
    vec![
        // x -= (x & 0xAA..) >> 1
        load_mask(0xAA),
        and_x_into_tmp.clone(),
        shr(1, tmp),
        sub_tmp.clone(),
        // x = (x - (x & 0xCC..)) + ((x & 0xCC..) >> 2)
        load_mask(0xCC),
        and_x_into_tmp,
        sub_tmp,
        shr(2, tmp),
        add_tmp.clone(),
        // x = (x + (x >> 4)) & 0x0F..
        X86Inst::Mov {
            size,
            src: GpOperand::Reg(x),
            dst: GpOperand::Reg(tmp),
        },
        shr(4, tmp),
        add_tmp,
        load_mask(0x0F),
        X86Inst::And {
            size,
            src: GpOperand::Reg(tmp),
            dst: x,
        },
        // x = (x * 0x0101..) >> (width - 8)
        load_mask(0x01),
        X86Inst::IMul2 {
            size,
            src: GpOperand::Reg(tmp),
            dst: x,
        },
        shr((bits - 8) as u8, x),
    ]
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::target::{Arch, Os};

    fn linux_target() -> Target {
        Target::new(Arch::X86_64, Os::Linux)
    }

    fn macos_target() -> Target {
        Target::new(Arch::X86_64, Os::MacOS)
    }

    #[test]
    fn test_mov_emit() {
        let target = linux_target();
        let mut out = String::new();

        let inst = X86Inst::Mov {
            size: OperandSize::B64,
            src: GpOperand::Reg(Reg::Rax),
            dst: GpOperand::Reg(Reg::Rbx),
        };
        inst.emit(&target, &mut out);
        assert_eq!(out.trim(), "movq %rax, %rbx");
    }

    #[test]
    fn test_mov_sizes() {
        let target = linux_target();

        // Test all sizes
        for (size, expected_suffix) in [
            (OperandSize::B8, "b"),
            (OperandSize::B16, "w"),
            (OperandSize::B32, "l"),
            (OperandSize::B64, "q"),
        ] {
            let mut out = String::new();
            let inst = X86Inst::Mov {
                size,
                src: GpOperand::Imm(42),
                dst: GpOperand::Reg(Reg::Rax),
            };
            inst.emit(&target, &mut out);
            assert!(
                out.contains(&format!("mov{}", expected_suffix)),
                "Expected mov{}, got: {}",
                expected_suffix,
                out
            );
        }
    }

    /// The conversion stores are the baseline `fistp` at each width, never
    /// the SSE3 `fisttp`; the control-word pair brackets them.
    #[test]
    fn test_x87_integer_store_and_control_word_emit() {
        let target = linux_target();
        let addr = MemAddr::BaseOffset {
            base: Reg::Rbp,
            offset: -24,
        };
        for (width, expected) in [
            (X87IntWidth::W16, "fistps -24(%rbp)"),
            (X87IntWidth::W32, "fistpl -24(%rbp)"),
            (X87IntWidth::W64, "fistpq -24(%rbp)"),
        ] {
            let mut out = String::new();
            X86Inst::X87StoreInt {
                width,
                addr: addr.clone(),
            }
            .emit(&target, &mut out);
            assert_eq!(out.trim(), expected);
        }
        let mut out = String::new();
        X86Inst::X87StoreControlWord { addr: addr.clone() }.emit(&target, &mut out);
        X86Inst::X87LoadControlWord { addr }.emit(&target, &mut out);
        assert_eq!(out, "    fnstcw -24(%rbp)\n    fldcw -24(%rbp)\n");
    }

    #[test]
    fn test_mem_addr_format() {
        let target = linux_target();

        let addr = MemAddr::BaseOffset {
            base: Reg::Rbp,
            offset: -8,
        };
        assert_eq!(addr.format(&target), "-8(%rbp)");

        let addr = MemAddr::BaseOffset {
            base: Reg::Rsp,
            offset: 0,
        };
        assert_eq!(addr.format(&target), "(%rsp)");

        let addr = MemAddr::RipRelative(Symbol::global("printf"));
        assert_eq!(addr.format(&target), "printf(%rip)");
    }

    #[test]
    fn test_symbol_macos_prefix() {
        let linux = linux_target();
        let macos = macos_target();

        let sym = Symbol::global("main");
        assert_eq!(sym.format_for_target(&linux), "main");
        assert_eq!(sym.format_for_target(&macos), "_main");

        let mut out = String::new();
        let inst = X86Inst::Call {
            target: Symbol::global("printf"),
        };
        inst.emit(&macos, &mut out);
        assert!(out.contains("_printf"));
    }

    #[test]
    fn test_conditional_jump() {
        let target = linux_target();

        for (cc, expected) in [
            (CondCode::Eq, "je"),
            (CondCode::Ne, "jne"),
            (CondCode::Slt, "jl"),
            (CondCode::Sgt, "jg"),
            (CondCode::Ult, "jb"),
            (CondCode::Ugt, "ja"),
        ] {
            let mut out = String::new();
            let inst = X86Inst::Jcc {
                cc,
                target: Label::block("test", 1),
            };
            inst.emit(&target, &mut out);
            assert!(
                out.contains(expected),
                "Expected {}, got: {}",
                expected,
                out
            );
        }
    }

    fn emit_all(insts: &[X86Inst]) -> String {
        let target = linux_target();
        let mut out = String::new();
        for inst in insts {
            inst.emit(&target, &mut out);
        }
        out
    }

    /// The population count is the baseline SWAR sequence, never `popcnt`,
    /// which is not in x86-64-v1 and raises SIGILL where it is missing.
    #[test]
    fn test_popcount_sequence_is_baseline() {
        let expected64 = [
            "movabsq $-6148914691236517206, %r11",
            "andq %r10, %r11",
            "shrq $1, %r11",
            "subq %r11, %r10",
            "movabsq $-3689348814741910324, %r11",
            "andq %r10, %r11",
            "subq %r11, %r10",
            "shrq $2, %r11",
            "addq %r11, %r10",
            "movq %r10, %r11",
            "shrq $4, %r11",
            "addq %r11, %r10",
            "movabsq $1085102592571150095, %r11",
            "andq %r11, %r10",
            "movabsq $72340172838076673, %r11",
            "imulq %r11, %r10",
            "shrq $56, %r10",
        ];
        let out = emit_all(&popcount_sequence(OperandSize::B64, Reg::R10, Reg::R11));
        let out64: Vec<&str> = out.lines().map(str::trim).collect();
        assert_eq!(out64, expected64);

        // The 32-bit count is the same sequence at 32 bits: the masks are
        // plain immediates and the byte sum is in the top byte of 32.
        let out = emit_all(&popcount_sequence(OperandSize::B32, Reg::R10, Reg::R11));
        assert!(out.contains("movl $2863311530, %r11d"), "{out}");
        assert!(out.contains("imull %r11d, %r10d"), "{out}");
        assert!(out.ends_with("shrl $24, %r10d\n"), "{out}");
        assert!(!out.contains("movabs"), "{out}");
        assert_eq!(out.lines().count(), expected64.len());
        assert!(!out.contains("popcnt"), "{out}");
    }

    #[test]
    fn test_fp_instructions() {
        let target = linux_target();

        let mut out = String::new();
        let inst = X86Inst::AddFp {
            size: FpFormat::Binary64,
            src: XmmOperand::Reg(XmmReg::Xmm1),
            dst: XmmReg::Xmm0,
        };
        inst.emit(&target, &mut out);
        assert!(out.contains("addsd"));

        let mut out = String::new();
        let inst = X86Inst::AddFp {
            size: FpFormat::Binary32,
            src: XmmOperand::Reg(XmmReg::Xmm1),
            dst: XmmReg::Xmm0,
        };
        inst.emit(&target, &mut out);
        assert!(out.contains("addss"));
    }
}
