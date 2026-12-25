//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Low-level Intermediate Representation (LIR) - Shared Types
//
// Common types used across architecture-specific LIR implementations.
// Each architecture (x86-64, AArch64) has its own LIR instruction enum
// that uses these shared operand and size types.
//

use crate::target::{Arch, Os, Target};
use crate::types::{TypeId, TypeKind, TypeTable};
use crate::units::{Align, Bits, ByteSize};
use std::fmt::{self, Write};

// Operand Size

/// Size specifier for operations (in bits)
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum OperandSize {
    /// 8-bit (byte)
    B8,
    /// 16-bit (word on x86, halfword on ARM)
    B16,
    /// 32-bit (dword on x86, word on ARM)
    B32,
    /// 64-bit (qword on x86, doubleword on ARM)
    B64,
}

impl OperandSize {
    /// The narrowest general-register width that holds a value of `width`.
    ///
    /// Clamped at both ends, deliberately: no width answers B8, and anything
    /// past 64 bits answers B64. A value wider than a register -- an
    /// `__int128`, or an aggregate -- is moved a register at a time, or
    /// through its address, and what its callers ask this for is the
    /// register that does it.
    pub fn from_bits(width: Bits) -> Self {
        match width.get() {
            0..=8 => OperandSize::B8,
            9..=16 => OperandSize::B16,
            17..=32 => OperandSize::B32,
            _ => OperandSize::B64,
        }
    }

    /// Exact register width for operations whose hardware encoding requires an
    /// exact power-of-two byte width (1, 2, 4, or 8 bytes), such as atomics.
    pub fn try_from_exact_bits(width: Bits) -> Option<Self> {
        match width.get() {
            8 => Some(OperandSize::B8),
            16 => Some(OperandSize::B16),
            32 => Some(OperandSize::B32),
            64 => Some(OperandSize::B64),
            _ => None,
        }
    }

    /// Like [`Self::try_from_exact_bits`], panicking with an ICE on any width
    /// that is not 8, 16, 32, or 64 bits.
    pub fn from_bits_exact(width: Bits) -> Self {
        Self::try_from_exact_bits(width).unwrap_or_else(|| {
            panic!(
                "internal compiler error: unsupported exact operand width {} bits",
                width.get()
            )
        })
    }
}

impl From<crate::target::AtomicWidth> for OperandSize {
    fn from(width: crate::target::AtomicWidth) -> Self {
        match width {
            crate::target::AtomicWidth::B1 => Self::B8,
            crate::target::AtomicWidth::B2 => Self::B16,
            crate::target::AtomicWidth::B4 => Self::B32,
            crate::target::AtomicWidth::B8 => Self::B64,
        }
    }
}

impl OperandSize {
    /// The register width, as a value width.
    pub fn width(&self) -> Bits {
        Bits::new(self.bits())
    }

    /// The register width as a raw bit count: what a register name or a
    /// shift count is spelled in.
    pub fn bits(&self) -> u32 {
        match self {
            OperandSize::B8 => 8,
            OperandSize::B16 => 16,
            OperandSize::B32 => 32,
            OperandSize::B64 => 64,
        }
    }

    /// The data directive that emits a value of this size: `.byte`,
    /// `.short`, `.long` or `.quad`. Every target c17 has reads these.
    pub fn data_directive(&self) -> &'static str {
        match self {
            OperandSize::B8 => ".byte",
            OperandSize::B16 => ".short",
            OperandSize::B32 => ".long",
            OperandSize::B64 => ".quad",
        }
    }

    /// x86-64 AT&T syntax suffix (b, w, l, q)
    pub fn x86_suffix(&self) -> &'static str {
        match self {
            OperandSize::B8 => "b",
            OperandSize::B16 => "w",
            OperandSize::B32 => "l",
            OperandSize::B64 => "q",
        }
    }
}

impl fmt::Display for OperandSize {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.bits())
    }
}

/// How many of a composite's `total` bytes the eightbyte starting at `at`
/// carries.
///
/// An eightbyte of a composite parameter travels in a whole register, but the
/// last eightbyte of a composite whose size is not a multiple of eight holds
/// fewer bytes than the register does -- four of `struct { int a, b, c; }`,
/// five of a thirteen-byte one. Storing the register's eight regardless is
/// what wrote past the object's local, whose slot is rounded up only to the
/// type's own alignment.
///
/// Zero for an eightbyte past the end, which a class vector longer than the
/// object cannot produce but a caller need not prove.
pub fn eightbyte_bytes(total: ByteSize, at: ByteSize) -> ByteSize {
    let eight = ByteSize::new(8);
    total
        .checked_sub(at)
        .map_or(ByteSize::ZERO, |rest| rest.min(eight))
}

// Floating-Point Size

/// Floating-point size specifier
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum FpSize {
    /// 16-bit half precision (_Float16, IEEE 754 binary16)
    Half,
    /// 32-bit single precision (float)
    Single,
    /// 64-bit double precision (double)
    Double,
    /// 80-bit x87 extended precision (long double on x86-64)
    /// Stored in 128-bit (16-byte) slots per ABI
    Extended,
    /// 128-bit IEEE 754 binary128 (long double on aarch64/Linux).
    ///
    /// Deliberately distinct from `Extended`: they are the same *slot* size
    /// and nothing else. x87 extended has a 64-bit mantissa and its own
    /// instruction set; binary128 has 113 bits and, on aarch64, lives in a
    /// whole Q register with its arithmetic in libgcc. Conflating them is what
    /// made `from_bits(128)` answer `Extended` on aarch64 and route quad loads
    /// through x87 paths that do not exist there.
    Quad,
}

impl FpSize {
    /// The floating-point format of a value of `width`, for a given target.
    ///
    /// The target is required because 128 bits is ambiguous on its own: it is
    /// x87 extended on x86-64 and IEEE binary128 on aarch64. Asking without
    /// saying which machine is how quad-precision loads ended up on the x87
    /// path.
    ///
    /// Clamped like [`OperandSize::from_bits`]: every width past 64 bits is
    /// the target's wide format -- a complex value's whole width included,
    /// whose callers move it a part at a time.
    pub fn from_bits(width: Bits, target: &Target) -> Self {
        match width.get() {
            0..=16 => FpSize::Half,
            17..=32 => FpSize::Single,
            33..=64 => FpSize::Double,
            _ => match target.arch {
                Arch::Aarch64 => FpSize::Quad,
                Arch::X86_64 => FpSize::Extended,
            },
        }
    }

    /// The move width for an aggregate carried in a single SSE register.
    ///
    /// An aggregate's *type* cannot answer this -- `from_type_kind` sees a
    /// struct and falls back to `Double` -- so the ABI class's size decides.
    /// Unlike [`FpSize::from_bits`], sixteen bytes here means `Quad` on every
    /// architecture: a single SSE register holding sixteen bytes is SSE+SSEUP,
    /// and x87's `Extended`, which `from_bits` picks on x86-64, is MEMORY
    /// class and never travels in a register at all.
    pub fn for_sse_aggregate(width: Bits) -> Self {
        match width.get() {
            0..=16 => FpSize::Half,
            17..=32 => FpSize::Single,
            33..=64 => FpSize::Double,
            _ => FpSize::Quad,
        }
    }

    /// The one x86-64 SSE floating-point move that accesses exactly `bytes`
    /// bytes, if there is one.
    ///
    /// On x86-64, exact-width SSE memory moves exist only for 4 (`movss`),
    /// 8 (`movsd`), and 16 (`movups`) bytes: `FpSize::Half` lowers to 4-byte
    /// `movss`, so 2 bytes must also go through the general-register byte
    /// chunking path (`movzwq`/`movw`) to avoid a 2-byte over-read/over-write
    /// on 10-byte `_Float16` aggregates.
    pub fn exact_sse_store(bytes: ByteSize) -> Option<FpSize> {
        match bytes.get() {
            4 => Some(FpSize::Single),
            8 => Some(FpSize::Double),
            16 => Some(FpSize::Quad),
            _ => None,
        }
    }

    /// Create from TypeKind. This is the preferred way to determine FP size
    /// when type information is available, rather than inferring from bit size.
    ///
    /// Note: LongDouble maps to Extended for x86-64. On aarch64, call sites
    /// should handle LongDouble specially since it maps to Double on macOS
    /// and quad precision on Linux.
    pub fn from_type_kind(kind: TypeKind) -> Self {
        match kind {
            TypeKind::Float16 => FpSize::Half,
            TypeKind::Float => FpSize::Single,
            TypeKind::Double => FpSize::Double,
            TypeKind::LongDouble => FpSize::Extended,
            TypeKind::Float128 => FpSize::Quad,
            _ => FpSize::Double, // Non-FP types default to double
        }
    }

    /// Create from type with fallback to size-based detection.
    /// Preferred method when both type and size information are available.
    pub fn from_type_or_bits(
        typ: Option<TypeId>,
        size: Bits,
        types: &TypeTable,
        target: &Target,
    ) -> Self {
        typ.map(|t| Self::from_type_kind(types.kind(t)))
            .unwrap_or_else(|| Self::from_bits(size.max(Bits::new(32)), target))
    }

    /// The width of a value of this format.
    pub fn width(&self) -> Bits {
        Bits::new(self.bits())
    }

    /// Width in bits of a value of this format, as a raw bit count.
    ///
    /// `Extended` reports 80 — the significant width of x87's format, not the
    /// 16 bytes it is stored in — because callers use this to choose between
    /// register-sized moves.
    pub fn bits(&self) -> u32 {
        match self {
            FpSize::Half => 16,
            FpSize::Single => 32,
            FpSize::Double => 64,
            FpSize::Extended => 80,
            FpSize::Quad => 128,
        }
    }

    /// x86-64 SSE instruction suffix (ss for single, sd for double)
    /// Note: Half uses runtime library calls, not direct SSE instructions.
    /// Note: Extended uses x87 instructions, not SSE - use x87_suffix() instead
    pub fn x86_suffix(&self) -> &'static str {
        match self {
            FpSize::Half => "ss", // Half uses single-precision for storage/move
            FpSize::Single => "ss",
            FpSize::Double => "sd",
            FpSize::Extended => "t", // x87 uses 't' suffix (fldt, fstpt)
            FpSize::Quad => {
                unreachable!("binary128 has no SSE form; x86-64 long double is x87 Extended")
            }
        }
    }

    /// x86-64 packed suffix (ps for single, pd for double)
    pub fn x86_packed_suffix(&self) -> &'static str {
        match self {
            FpSize::Half => "ps", // Use single-precision packed
            FpSize::Single => "ps",
            FpSize::Double => "pd",
            FpSize::Extended => "pd", // x87 doesn't have packed ops, fallback
            FpSize::Quad => {
                unreachable!("binary128 has no SSE form; x86-64 long double is x87 Extended")
            }
        }
    }
}

impl fmt::Display for FpSize {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            FpSize::Half => write!(f, "f16"),
            FpSize::Single => write!(f, "f32"),
            FpSize::Double => write!(f, "f64"),
            FpSize::Extended => write!(f, "f80"),
            FpSize::Quad => write!(f, "f128"),
        }
    }
}

// Condition Codes (Architecture-Independent)

/// Unified condition code for comparisons (architecture-independent semantics).
/// Each architecture translates these to its specific condition suffixes.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum CondCode {
    /// Equal (ZF=1)
    Eq,
    /// Not Equal (ZF=0)
    Ne,
    /// Signed Less Than
    Slt,
    /// Signed Less or Equal
    Sle,
    /// Signed Greater Than
    Sgt,
    /// Signed Greater or Equal
    Sge,
    /// Unsigned Less Than (Below)
    Ult,
    /// Unsigned Less or Equal (Below or Equal)
    Ule,
    /// Unsigned Greater Than (Above)
    Ugt,
    /// Unsigned Greater or Equal (Above or Equal)
    Uge,
    /// Not Parity (PF=0) — used for IEEE 754 ordered FP comparisons
    Np,
    /// Parity (PF=1) — used for IEEE 754 unordered FP comparisons
    P,
}

impl CondCode {
    /// The condition that holds exactly when this one does not.
    ///
    /// Each pair tests complementary flag states on both targets -- `lt` is
    /// N!=V and `ge` is N==V, `vs` is V set and `vc` V clear -- so the
    /// inverse is correct after a floating compare too, where an unordered
    /// result satisfies one of each pair and never both.
    pub fn inverse(self) -> CondCode {
        match self {
            CondCode::Eq => CondCode::Ne,
            CondCode::Ne => CondCode::Eq,
            CondCode::Slt => CondCode::Sge,
            CondCode::Sge => CondCode::Slt,
            CondCode::Sle => CondCode::Sgt,
            CondCode::Sgt => CondCode::Sle,
            CondCode::Ult => CondCode::Uge,
            CondCode::Uge => CondCode::Ult,
            CondCode::Ule => CondCode::Ugt,
            CondCode::Ugt => CondCode::Ule,
            CondCode::Np => CondCode::P,
            CondCode::P => CondCode::Np,
        }
    }

    /// x86-64 condition suffix (e, ne, l, le, g, ge, b, be, a, ae)
    pub fn x86_suffix(&self) -> &'static str {
        match self {
            CondCode::Eq => "e",
            CondCode::Ne => "ne",
            CondCode::Slt => "l",
            CondCode::Sle => "le",
            CondCode::Sgt => "g",
            CondCode::Sge => "ge",
            CondCode::Ult => "b",
            CondCode::Ule => "be",
            CondCode::Ugt => "a",
            CondCode::Uge => "ae",
            CondCode::Np => "np",
            CondCode::P => "p",
        }
    }

    /// AArch64 condition suffix (eq, ne, lt, le, gt, ge, lo, ls, hi, hs)
    pub fn aarch64_suffix(&self) -> &'static str {
        match self {
            CondCode::Eq => "eq",
            CondCode::Ne => "ne",
            CondCode::Slt => "lt",
            CondCode::Sle => "le",
            CondCode::Sgt => "gt",
            CondCode::Sge => "ge",
            CondCode::Ult => "lo",
            CondCode::Ule => "ls",
            CondCode::Ugt => "hi",
            CondCode::Uge => "hs",
            CondCode::Np => "vc", // V clear = no overflow/parity
            CondCode::P => "vs",  // V set = overflow/parity
        }
    }
}

impl fmt::Display for CondCode {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let name = match self {
            CondCode::Eq => "eq",
            CondCode::Ne => "ne",
            CondCode::Slt => "slt",
            CondCode::Sle => "sle",
            CondCode::Sgt => "sgt",
            CondCode::Sge => "sge",
            CondCode::Ult => "ult",
            CondCode::Ule => "ule",
            CondCode::Ugt => "ugt",
            CondCode::Uge => "uge",
            CondCode::Np => "np",
            CondCode::P => "p",
        };
        write!(f, "{}", name)
    }
}

// Call Target (Architecture-Independent)

/// Call target - either direct (symbol) or indirect (register).
/// Generic over register type R to support different architectures.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum CallTarget<R> {
    /// Direct call to a named symbol
    Direct(Symbol),
    /// Indirect call through a register
    Indirect(R),
}

// Parallel Moves

/// How to sequence a two-element parallel move into two *distinct*
/// registers.
///
/// Both halves of a two-register return are live at the same instant, so the
/// destinations have to be written as though simultaneously. There are three
/// cases and it is tempting to notice only one of them: writing the first
/// destination may destroy the second's source, writing the second may
/// destroy the first's, and when **both** hold there is no order at all --
/// the two values have to be exchanged. The third case is unreachable while
/// both halves are loaded out of memory, which is why it stayed hidden until
/// a value could reach a return already in a register.
///
/// The decision is about locations only, so it is stated once here and each
/// back end supplies its own moves and its own scratch register.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum PairMove {
    /// Write the first destination, then the second.
    InOrder,
    /// Write the second destination first.
    Reversed,
    /// Neither order preserves both values; exchange them.
    Swap,
}

/// `first_clobbers_second`: the second move's source lives in the first
/// move's destination. `second_clobbers_first`: the mirror image.
pub fn plan_pair_move(first_clobbers_second: bool, second_clobbers_first: bool) -> PairMove {
    match (first_clobbers_second, second_clobbers_first) {
        (true, true) => PairMove::Swap,
        (true, false) => PairMove::Reversed,
        (false, _) => PairMove::InOrder,
    }
}

/// One step of a parallel move, in the order [`plan_parallel_moves`] gives.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum MoveStep<R> {
    /// Perform move `index`. `from` is the register its value is in now --
    /// not necessarily the one it was planned from, once a swap has moved it
    /// -- or `None` for a source no move writes.
    Move { index: usize, from: Option<R> },
    /// Exchange the contents of two registers.
    Swap(R, R),
}

/// Order moves that must happen as though all at once -- the operands an
/// inline asm wants in named registers, each of which may be another's
/// source.
///
/// `moves[i]` is `(destination, source)`: the destination register, or
/// `None` for memory, which no other move reads; the source register, or
/// `None` for a source no move can overwrite (memory, a constant). Moved in
/// the order written, `mov %rsi, %rdi; mov %rdi, %rsi` handed both operands
/// the same value. A move is made only once nothing still pending reads its
/// destination, a move whose source is its destination is dropped, and a
/// cycle, which has no such order, is broken with a swap.
pub fn plan_parallel_moves<R: Copy + Eq>(moves: &[(Option<R>, Option<R>)]) -> Vec<MoveStep<R>> {
    let mut pending: Vec<(usize, Option<R>, Option<R>)> = moves
        .iter()
        .enumerate()
        .map(|(i, &(dst, src))| (i, dst, src))
        .collect();
    let mut steps = Vec::with_capacity(moves.len());
    loop {
        pending.retain(|&(_, dst, src)| dst.is_none() || dst != src);
        if pending.is_empty() {
            return steps;
        }
        let read_by_another = |k: usize, pending: &[(usize, Option<R>, Option<R>)]| {
            let dst = pending[k].1;
            dst.is_some()
                && pending
                    .iter()
                    .enumerate()
                    .any(|(j, m)| j != k && m.2 == dst)
        };
        if let Some(k) = (0..pending.len()).find(|&k| !read_by_another(k, &pending)) {
            let (index, _, from) = pending.remove(k);
            steps.push(MoveStep::Move { index, from });
            continue;
        }
        // Every destination is still to be read: the moves form at least
        // one cycle. Walk from any move to a move reading its destination
        // until one repeats; that one is on a cycle, and every move on a
        // cycle reads a register.
        let mut seen = vec![false; pending.len()];
        let mut k = 0;
        while !seen[k] {
            seen[k] = true;
            let dst = pending[k].1;
            k = (0..pending.len())
                .find(|&j| j != k && pending[j].2 == dst)
                .expect("every pending destination is read");
        }
        let (_, dst, src) = pending.remove(k);
        let (Some(d), Some(s)) = (dst, src) else {
            unreachable!("a move on a cycle is register to register")
        };
        steps.push(MoveStep::Swap(d, s));
        // The swap made this move, and left what `d` held in `s`.
        for m in &mut pending {
            if m.2 == Some(d) {
                m.2 = Some(s);
            } else if m.2 == Some(s) {
                m.2 = Some(d);
            }
        }
    }
}

// Complex Type Helpers

/// How many SSE registers a complex argument occupies under System V AMD64.
///
/// §3.2.3 classifies the three complex types differently, and only
/// `double _Complex` is the familiar register pair:
///
/// - `float _Complex` is 8 bytes: **one** eightbyte, so one XMM holds both
///   halves packed into its low 64 bits.
/// - `double _Complex` is 16 bytes: two eightbytes, two XMMs.
/// - `long double _Complex` is COMPLEX_X87 and passed in memory, so it takes
///   **no** SSE register. An x87 value has no XMM form at all — trying to move
///   one through an XMM is what produced the invalid `movt %xmm0` mnemonic.
pub fn complex_sse_regs(types: &TypeTable, complex_typ: TypeId) -> usize {
    let base = types.complex_base(complex_typ);
    // GNU `_Complex int` and friends occupy general registers, not SSE ones.
    if types.is_integer(base) {
        return 0;
    }
    match types.kind(base) {
        TypeKind::LongDouble => 0,
        // Two binary128 halves are 32 bytes, over the two-eightbyte limit that
        // makes a value register-passable at all.
        TypeKind::Float128 => 0,
        _ if types.value_bits(complex_typ) <= Bits::new(64) => 1,
        _ => 2,
    }
}

/// Bytes this type occupies when it is passed in memory (MEMORY class), or
/// `None` when it is passed in registers.
///
/// Two kinds qualify: an aggregate the ABI classifies MEMORY, and
/// `long double _Complex`, which System V classifies COMPLEX_X87. Both are
/// copied onto the stack by value, so they share one code path.
///
/// The aggregate half asks the classifier rather than testing the size: an
/// aggregate of two eightbytes or fewer is MEMORY too when one of them holds a
/// `long double`, and a size test cannot see that.
///
/// Only the x86-64 backend calls this, which is why it may ask System V
/// directly.
pub fn memory_class_bytes(types: &TypeTable, typ: TypeId) -> Option<ByteSize> {
    if crate::abi::param_is_memory_class(typ, types)
        || (types.is_complex_float(typ) && complex_sse_regs(types, typ) == 0)
    {
        return Some(types.byte_size(typ));
    }
    None
}

/// Get FpSize and element offset for a complex type's components.
/// Returns (FpSize for each component, byte offset to imaginary part).
///
/// For long double _Complex, the offset depends on the target:
/// - x86-64: 80-bit extended precision, padded to 16 bytes per element
/// - AArch64/Linux: 128-bit IEEE quad precision, 16 bytes per element
/// - AArch64/macOS: 64-bit (same as double), 8 bytes per element
pub fn complex_fp_info(types: &TypeTable, target: &Target, complex_typ: TypeId) -> (FpSize, i64) {
    let base = types.complex_base(complex_typ);
    match types.kind(base) {
        TypeKind::Float16 => (FpSize::Half, 2),
        TypeKind::Float => (FpSize::Single, 4),
        TypeKind::Double => (FpSize::Double, 8),
        // binary128 is a whole vector register on every target that has it.
        TypeKind::Float128 => (FpSize::Quad, 16),
        TypeKind::LongDouble => {
            // On macOS AArch64, long double == double
            if target.os == Os::MacOS && target.arch == Arch::Aarch64 {
                (FpSize::Double, 8)
            } else if target.arch == Arch::Aarch64 {
                // AArch64 base standard: IEEE binary128 in a whole Q register.
                // Returning Extended here sent quad loads and stores down the
                // x87 path, which does not exist on this target.
                (FpSize::Quad, 16)
            } else {
                // x86-64: 80-bit extended precision, padded to 16 bytes.
                (FpSize::Extended, 16)
            }
        }
        _ => (FpSize::Double, 8), // fallback
    }
}

// Labels and Symbols

/// Label for local jumps (basic block targets within a function)
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Label {
    /// The function's name for a block label, the sequence's prefix for an
    /// internal one.
    pub func_name: String,
    /// The basic block's ID, or the internal label's unique number.
    pub block_id: u32,
    /// A label the backend made for its own branch sequence rather than for
    /// a basic block. See [`Label::internal`].
    pub internal: bool,
}

impl Label {
    /// The label of basic block `block_id` of function `func_name`.
    pub fn block(func_name: impl Into<String>, block_id: u32) -> Self {
        Self {
            func_name: func_name.into(),
            block_id,
            internal: false,
        }
    }

    /// A label a backend emits inside its own instruction sequence -- an
    /// int128 shift's branches, a `va_arg` overflow path, a CAS loop.
    ///
    /// Spelled `.L.<prefix>.<n>`, which no block label can equal: a block
    /// label is `.L<function>_<n>` and a C identifier cannot contain a dot.
    /// Both used to share `.L<name>_<n>`, so a function named after a
    /// prefix -- `i128`, `sel_then`, `va_done` -- defined its block 0 under
    /// the same name as the backend's first such label, and the assembler
    /// rejected the output ("symbol `.Li128_0' is already defined").
    pub fn internal(prefix: impl Into<String>, id: u32) -> Self {
        Self {
            func_name: prefix.into(),
            block_id: id,
            internal: true,
        }
    }

    /// The label's assembly spelling, quoted when it has to be.
    ///
    /// A label carries the function's name, so a function whose identifier
    /// holds an extended character produces `.Lmüller_0`. Only the *definition*
    /// went out raw: `&&label` builds this same spelling as a local
    /// [`Symbol`], which is quoted downstream, so one label reached the
    /// assembler spelled two different ways -- `.Lmüller_1:` defined,
    /// `".Lmüller_1"(%rip)` referenced. GNU as resolves both to one symbol;
    /// Mach-O's assembler rejects the raw bytes, which is what the quoting is
    /// for. Both go through [`Symbol::format_for_target`], which also
    /// gives the name `target`'s private prefix.
    pub fn name(&self, target: &Target) -> String {
        self.symbol().format_for_target(target)
    }

    /// The label as a symbol, for an instruction that takes its address --
    /// a `__builtin_setjmp` storing where to resume.
    pub fn symbol(&self) -> Symbol {
        let name = if self.internal {
            internal_label(&self.func_name, self.block_id)
        } else {
            crate::ir::BasicBlockId(self.block_id).label_symbol(&self.func_name)
        };
        Symbol::local(name)
    }
}

/// How c17 spells the name of an assembler-private label -- a block label, a
/// string literal, a constant-pool entry, a DWARF anchor -- from the IR to the
/// LIR. It is the ELF spelling, and only that: the prefix the assembler reads
/// is the target's ([`Target::private_label_prefix`]), substituted by
/// [`private_spelling`] when the name is written out.
pub const PRIVATE_PREFIX: &str = ".L";

/// Whether `name` is one c17 made up rather than a C identifier: it starts
/// with a `.`, which no identifier can. Such a symbol is local to the
/// translation unit and gets no C-level decoration.
pub fn is_private_name(name: &str) -> bool {
    name.starts_with('.')
}

/// The spelling `target`'s assembler reads for the private name `name`.
///
/// ELF takes c17's own spelling. Mach-O's assembler keeps out of the symbol
/// table only what starts with its prefix, so [`PRIVATE_PREFIX`] is swapped
/// for it -- `.Lf_1` is `Lf_1`, as clang's `LBB0_1` -- and a name made up
/// without it, a file-scope compound literal's `.CL0`, is prefixed whole.
fn private_spelling(name: &str, target: &Target) -> String {
    let prefix = target.private_label_prefix();
    if prefix == PRIVATE_PREFIX || !is_private_name(name) {
        return name.to_string();
    }
    let rest = name.strip_prefix(PRIVATE_PREFIX).unwrap_or(name);
    format!("{prefix}{rest}")
}

/// The spelling of a label a backend makes for itself -- a branch target
/// inside its own sequence ([`Label::internal`]), a constant-pool entry.
///
/// `.L.<prefix>.<key>`: a C identifier cannot contain a dot, so this can never
/// equal a block label, `.L<function>_<n>`. The constant pools used
/// `.Ldbl_const_<bits>`, which a function named `dbl_const` defines as its
/// block 0 whenever the constant is `0.0`.
pub fn internal_label(prefix: &str, key: impl fmt::Display) -> String {
    format!("{PRIVATE_PREFIX}.{prefix}.{key}")
}

/// Global symbol reference (function, global variable, string literal)
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Symbol {
    /// Symbol name
    pub name: String,
    /// Is this a name c17 made up ([`is_private_name`]), spelled with the
    /// target's private prefix rather than as a C symbol
    pub is_local: bool,
    /// Is this an external symbol (declared extern, needs GOT on macOS)
    pub is_extern: bool,
}

impl Symbol {
    pub fn local(name: impl Into<String>) -> Self {
        Self {
            name: name.into(),
            is_local: true,
            is_extern: false,
        }
    }

    pub fn global(name: impl Into<String>) -> Self {
        Self {
            name: name.into(),
            is_local: false,
            is_extern: false,
        }
    }

    /// The symbol an IR name refers to: local when c17 made the name up
    /// ([`is_private_name`]: a string literal, a block label, a compound
    /// literal), a C-level global otherwise.
    pub fn named(name: impl Into<String>) -> Self {
        let name = name.into();
        if is_private_name(&name) {
            Self::local(name)
        } else {
            Self::global(name)
        }
    }

    pub fn extern_sym(name: impl Into<String>) -> Self {
        Self {
            name: name.into(),
            is_local: false,
            is_extern: true,
        }
    }

    /// Format symbol name for the target OS
    /// macOS prepends underscore to external symbols
    pub fn format_for_target(&self, target: &Target) -> String {
        if let Some(verbatim) = strip_verbatim(&self.name) {
            return quote_symbol_if_needed(verbatim);
        }
        let decorated = if self.is_local {
            // A made-up name takes the target's private prefix, not the
            // C-level underscore.
            private_spelling(&self.name, target)
        } else {
            match target.os {
                Os::MacOS => format!("_{}", self.name),
                Os::Linux | Os::FreeBSD => self.name.clone(),
            }
        };
        quote_symbol_if_needed(&decorated)
    }
}

/// Whether `b` may appear in a symbol name the assembler reads unquoted.
///
/// LLVM's `MCAsmInfo::isAcceptableChar`, minus the cases it makes conditional
/// on a target c17 does not have (`[`/`]` on AIX, `#` on HLASM). `@` is
/// deliberately absent: it introduces a relocation suffix -- `sym@PLT`,
/// `sym@PAGE` -- which is appended *after* this, so a name containing one
/// would have to be quoted rather than silently spliced.
fn is_bare_symbol_byte(b: u8) -> bool {
    b.is_ascii_alphanumeric() || matches!(b, b'_' | b'.' | b'$')
}

/// Render `name` so an assembler will read it as one symbol.
///
/// Assemblers take a limited character set bare and require anything else to
/// be quoted. GNU as tolerates a raw non-ASCII byte; Mach-O's assembler does
/// not, and an identifier holding one produced `_café: error: invalid
/// operand` and `adrp x0, _café@PAGE: error: unexpected token`. That is not a
/// niche case -- C17 6.4.2.1 admits extended characters in identifiers, by
/// UCN since C99 and written directly.
///
/// LLVM does exactly this in `MCSymbol::print`, and quoting is accepted
/// everywhere c17 emits a name: bare, in `.globl`/`.type`/`.size`, as a call
/// target, and with a relocation suffix attached (`"café"@PLT`, `"café"@PAGE`)
/// -- verified against GNU as on both x86-64 and aarch64.
pub fn quote_symbol_if_needed(name: &str) -> String {
    if !name.is_empty() && name.bytes().all(is_bare_symbol_byte) {
        return name.to_string();
    }
    let mut out = String::with_capacity(name.len() + 2);
    out.push('"');
    for ch in name.chars() {
        if ch == '"' || ch == '\\' {
            out.push('\\');
        }
        out.push(ch);
    }
    out.push('"');
    out
}

/// Marks an assembler name that must reach the assembler exactly as written.
///
/// A GCC asm label *is* the final symbol name -- `__asm__("realfn")` asks for
/// `realfn`, not for whatever the target would decorate `realfn` into. That
/// distinction is invisible on ELF, where nothing is added, and decisive on
/// Mach-O, where every C identifier picks up a leading underscore: Apple's
/// headers spell the label with the underscore already in it
/// (`__DARWIN_ALIAS(fputs)` is `__asm("_fputs")`), so decorating it again
/// asked the linker for `__fputs` and no such symbol exists.
///
/// The marker byte, and the trick of carrying this in the name rather than
/// alongside it, are LLVM's -- a name is passed through a dozen maps and sets
/// on its way to the assembler, and a flag would have to survive all of them.
pub const VERBATIM_MARKER: char = '\u{1}';

/// Prefix `label` so it survives target decoration. See [`VERBATIM_MARKER`].
pub fn verbatim(label: &str) -> String {
    format!("{VERBATIM_MARKER}{label}")
}

/// The name inside a verbatim marker, if `name` carries one.
pub fn strip_verbatim(name: &str) -> Option<&str> {
    name.strip_prefix(VERBATIM_MARKER)
}

/// `name` with any verbatim marker removed, for composing a derived name --
/// which is decorated as a whole, so the marker must not survive inside it.
pub fn undecorated(name: &str) -> &str {
    strip_verbatim(name).unwrap_or(name)
}

impl fmt::Display for Symbol {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", undecorated(&self.name))
    }
}

// Symbol Type (for ELF .type directive)

/// Symbol type for ELF .type directive
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum SymbolType {
    /// @function
    Function,
    /// @object
    Object,
    /// @tls_object (ELF TLS symbol)
    TlsObject,
    /// @gnu_indirect_function (`__attribute__((ifunc))`)
    GnuIndirectFunction,
}

impl SymbolType {
    pub fn as_str(&self) -> &'static str {
        match self {
            SymbolType::Function => "@function",
            SymbolType::Object => "@object",
            SymbolType::TlsObject => "@tls_object",
            SymbolType::GnuIndirectFunction => "@gnu_indirect_function",
        }
    }
}

// EmitAsm Trait

/// Trait for LIR instructions that can be emitted to assembly text
pub trait EmitAsm {
    /// Emit assembly text for this instruction
    fn emit(&self, target: &Target, out: &mut String);
}

// LirInst Trait (Architecture-Generic LIR Instructions)

/// Trait for architecture-specific LIR instruction types.
/// This enables generic code generation infrastructure while preserving
/// type safety for each architecture's instruction set.
pub trait LirInst: Clone + std::fmt::Debug {
    /// Wrap an assembler directive as an LIR instruction.
    /// All architectures support directives the same way.
    fn from_directive(dir: Directive) -> Self;
}

// Assembler Directives (Architecture-Independent)

/// Which side of a weak symbol a directive names. ELF does not distinguish
/// them; Mach-O has a separate directive for each.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum WeakKind {
    /// A definition here that another definition may override.
    Definition,
    /// A reference to a symbol that may not exist, resolving to null.
    Reference,
}

/// The ELF flags of a section the program named, as one unit's definitions
/// in it decide them together (see `CodeGenBase::plan_named_sections`).
/// Ordered by what a section shared by several must give way to.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum SectionFlags {
    /// `"a"`: read-only data.
    ReadOnly,
    /// `"aw"`: data, or read-only data the loader must relocate first.
    Writable,
    /// `"awT"`: thread-local data.
    ThreadLocal,
    /// `"ax"`: code.
    Code,
}

/// Whether an ELF section carries initialized bytes (`@progbits`), zero-fill
/// storage (`@nobits`, e.g. `.bss.*` / `.tbss.*`), or user-supplied verbatim
/// section flags (from `__attribute__((section("name,\"flags\"...")))`).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum SectionKind {
    #[default]
    Progbits,
    Nobits,
    VerbatimFlags,
}

/// Assembler directives that are common across architectures.
/// These control the assembler behavior, emit data, or provide metadata.
#[derive(Debug, Clone, PartialEq)]
pub enum Directive {
    // ========================================================================
    // Labels
    // ========================================================================
    /// Local label for basic blocks within a function
    BlockLabel(Label),

    /// Global/function label (emits "name:" or "_name:" on macOS)
    GlobalLabel(Symbol),

    // ========================================================================
    // Sections
    // ========================================================================
    /// Switch to text section (.text or .section __TEXT,__text)
    Text,

    /// Switch to data section (.data or .section __DATA,__data)
    Data,

    /// Switch to read-only data section (.section .rodata or __TEXT,__const)
    Rodata,

    /// Switch to read-only-after-relocations data section
    /// (`.section .data.rel.ro` on ELF, `.section __DATA,__const` on Mach-O).
    /// Used for `const`-qualified globals whose initializer contains symbol
    /// addresses that need dynamic-linker fixups.
    DataRelRo,

    /// Switch to a section the program named with
    /// `__attribute__((section("...")))`, instead of the one the object's
    /// contents would have chosen.
    ///
    /// `flags` says what is going there, because ELF needs the flags spelled
    /// out and they differ: `"ax"` against `"aw"`. Getting it wrong is not
    /// cosmetic -- a function in a non-executable section segfaults when
    /// called. `retain` adds `SHF_GNU_RETAIN`, `R`, which `ld --gc-sections`
    /// never drops: the `retain` attribute.
    NamedSection {
        name: String,
        flags: SectionFlags,
        kind: SectionKind,
        retain: bool,
    },

    /// Mark a symbol weak: another definition overrides it, and an
    /// unresolved reference is null rather than a link error.
    ///
    /// ELF spells both with `.weak`; Mach-O has two directives and rejects
    /// `.weak` outright, so which of the two this is has to be carried here.
    Weak(Symbol, WeakKind),

    /// Symbol visibility from `__attribute__((visibility("...")))` or
    /// `-fvisibility=` / `#pragma GCC visibility`. Mach-O has only
    /// `.private_extern`, which corresponds to `Hidden`/`Internal`.
    Visibility(Symbol, crate::token::preprocess::SymbolVisibility),

    /// Switch to thread-local data section (.section .tdata or __DATA,__thread_data)
    Tdata,

    /// Switch to thread-local BSS section (.section .tbss or __DATA,__thread_bss)
    Tbss,

    /// Mach-O only: switch to `__DATA,__thread_vars`, which holds the
    /// thread-local variable descriptors a program's references name.
    ThreadVars,

    /// Mach-O only: `.tbss sym, size, log2(align)` -- zero-fill in
    /// `__DATA,__thread_bss` for a thread-local's initial image.
    ThreadZerofill {
        sym: Symbol,
        size: ByteSize,
        align_log2: u32,
    },

    /// Switch to the section holding pointers to `constructor` functions
    /// (`.init_array` on ELF, `__DATA,__mod_init_func` on Mach-O).
    ///
    /// A priority becomes an ELF section-name suffix of five zero-padded
    /// digits; the linker sorts those ahead of the plain `.init_array`, which
    /// is what makes a prioritized constructor run first. Mach-O has no such
    /// ordering, so the priority is dropped there.
    InitArray(Option<u16>),

    /// The `destructor` counterpart of [`Directive::InitArray`]
    /// (`.fini_array` on ELF, `__DATA,__mod_term_func` on Mach-O).
    FiniArray(Option<u16>),

    /// Switch to the section of the LSDAs, which the personality routine
    /// reads (`.gcc_except_table` on ELF, `__TEXT,__gcc_except_tab` on
    /// Mach-O).
    GccExceptTable,

    /// ELF only: switch to the writable section of the COMDAT group named
    /// for `sym`, which holds `sym` alone, so that the linker keeps one copy
    /// of it for every object that defines it (`.data.rel.local.<sym>`, as
    /// gcc names the one for `DW.ref.__gcc_personality_v0`).
    ComdatData(Symbol),

    // ========================================================================
    // Symbol Visibility and Attributes
    // ========================================================================
    /// .globl symbol - mark symbol as globally visible
    Global(Symbol),

    /// `.set sym, value` -- define `sym` as another name for `value`'s
    /// address, from `__attribute__((alias))`; or, after a `.type` of
    /// `@gnu_indirect_function`, as the indirect function `value` resolves.
    /// The assembler gives `sym` the section, type and size of `value`; its
    /// binding is whatever `.globl`, `.weak` or neither says.
    SymbolAlias { sym: Symbol, value: Symbol },

    /// .type symbol, @function/@object (ELF only)
    Type { sym: Symbol, kind: SymbolType },

    /// `.variant_pcs symbol` (aarch64 ELF only): the function follows a
    /// variant of the procedure call standard -- `aarch64_vector_pcs`'s,
    /// which preserves more registers -- so neither the linker nor the
    /// dynamic loader may send a call to it through code that keeps only
    /// the base standard's, as a lazily bound PLT entry does.
    VariantPcs(Symbol),

    /// .size symbol, size (ELF only)
    Size { sym: Symbol, size: ByteSize },

    /// Allocate file-scope, internal-linkage BSS storage for a single symbol.
    /// Emitted as `.local sym` + `.comm sym, size, align` on ELF (which routes
    /// the symbol to `.bss` with local visibility) and as
    /// `.zerofill __DATA,__bss,sym,size,log2(align)` on Mach-O. The alignment
    /// is written in bytes on ELF and as its log2 on Mach-O.
    BssLocal {
        sym: Symbol,
        size: ByteSize,
        align: Align,
    },

    /// An exported object with no initialized bytes, as a *definition*.
    ///
    /// Distinct from `Comm`, which declares a **common symbol**: those merge
    /// across translation units, so two definitions of one object link
    /// silently where C17 6.9p5 allows one and gcc reports
    /// `multiple definition`. gcc has defaulted to `-fno-common` since 10,
    /// and emits no common symbols at all.
    BssGlobal {
        sym: Symbol,
        size: ByteSize,
        align: Align,
    },

    /// `.comm sym,size,align`: a common symbol, `-fcommon`'s tentative
    /// definition, which the linker merges with every other definition of
    /// the name. ELF only; the alignment is in bytes.
    Comm {
        sym: Symbol,
        size: ByteSize,
        align: Align,
    },

    // ========================================================================
    // Alignment
    // ========================================================================
    /// .p2align power (macOS) or .align bytes (Linux)
    /// Stores power of 2, emits appropriately for platform
    Align(u32),

    /// `.p2align log,,max_skip`: align to `1 << log` unless that takes more
    /// than `max_skip` bytes of padding -- gcc's `-falign-functions=N:M`.
    AlignMax { log: u32, max_skip: u32 },

    // ========================================================================
    // Data Emission
    // ========================================================================
    /// .zero N - emit N zero bytes
    Zero(ByteSize),

    /// .byte value - emit 8-bit value
    Byte(i64),

    /// .short/.value value - emit 16-bit value
    Short(i64),

    /// .long value - emit 32-bit value
    Long(i64),

    /// .quad value - emit 64-bit value
    Quad(i64),

    /// .asciz "string" - emit null-terminated string
    Asciz(String),

    /// .ascii "string" - emit string without null terminator
    Ascii(String),

    /// .quad symbol - emit 64-bit symbol address (for relocations)
    QuadSym(Symbol),
    /// A relocatable four-byte symbol reference: `.long sym`.
    ///
    /// Needed for DWARF section offsets, which are 32-bit even on a 64-bit
    /// target -- `DW_AT_stmt_list` names this unit's line program, and the
    /// linker has to relocate it as the units are combined.
    LongSym(Symbol),

    /// `.long end - start + addend`, at `size`: the distance between two
    /// labels, which the assembler resolves -- a DWARF unit's length, a
    /// CU-relative DIE reference, or a GNU `&&a - &&b` table entry.
    SymDifference {
        size: OperandSize,
        end: Symbol,
        start: Symbol,
        addend: i64,
    },

    /// .quad symbol+offset - emit 64-bit symbol address with offset (for member pointers)
    QuadSymOffset(Symbol, i64),

    // ========================================================================
    // CFI (Call Frame Information) Directives
    // ========================================================================
    /// .cfi_startproc - begin procedure CFI
    CfiStartProc,

    /// .cfi_endproc - end procedure CFI
    CfiEndProc,
    /// `.size sym, .-sym` -- see [`Directive::size_to_here`].
    SizeToHere { sym: Symbol },

    /// .cfi_def_cfa register, offset - set CFA to register + offset
    CfiDefCfa { reg: String, offset: i64 },

    /// .cfi_def_cfa_offset offset - set CFA offset from current register
    CfiDefCfaOffset(i64),

    /// .cfi_offset register, offset - register saved at CFA+offset
    CfiOffset { reg: String, offset: i64 },

    /// .cfi_def_cfa_register register - CFA is now based on this register
    CfiDefCfaRegister(String),

    /// .cfi_restore register - register holds its value from entry again
    CfiRestore(String),

    /// .cfi_remember_state - push the current rules
    CfiRememberState,

    /// .cfi_restore_state - pop the rules the last remember pushed
    CfiRestoreState,

    /// `.cfi_window_save`, which on aarch64 is
    /// `DW_CFA_AARCH64_negate_ra_state`: the return address in x30 has just
    /// been signed, or authenticated. gcc's spelling of it.
    CfiWindowSave,

    /// `.cfi_b_key_frame`: the procedure signs its return address with the
    /// B key, which the unwinder must use to authenticate it.
    CfiBKeyFrame,

    /// `.cfi_personality encoding, sym`: the routine the unwinder calls for
    /// the procedure's frames, encoded as `encoding` says (`arch::eh`).
    CfiPersonality { encoding: u8, sym: Symbol },

    /// `.cfi_lsda encoding, sym`: the procedure's LSDA, which the personality
    /// routine reads.
    CfiLsda { encoding: u8, sym: Symbol },

    /// `DW_CFA_GNU_args_size` (0x2e) via `.cfi_escape`: from here, the stack
    /// pointer sits `n` bytes of outgoing arguments below where a landing pad
    /// expects it. Emitted as `.cfi_escape 0x2e,<uleb128>` so GNU `as` and
    /// LLVM's integrated assembler both accept it on every target.
    CfiGnuArgsSize(i64),

    // ========================================================================
    // Debug Information
    // ========================================================================
    /// .file index ["dir"] "path" - declare source file for debug info.
    /// `path` is the file's name as text; emission escapes it. A `dir` is
    /// written as its own operand: entry 0, the compilation directory and
    /// primary source, takes that form.
    File {
        index: u32,
        dir: Option<String>,
        path: String,
    },

    /// .loc file line column - source location for debug info
    Loc { file: u32, line: u32, col: u32 },

    // ========================================================================
    // DWARF Debug Sections
    // ========================================================================
    /// .section .debug_info (ELF) or __DWARF,__debug_info (Mach-O)
    DebugInfo,

    /// .section .debug_abbrev (ELF) or __DWARF,__debug_abbrev (Mach-O)
    DebugAbbrev,
    /// The `.debug_line` section. Only ever entered to place the label that
    /// `DW_AT_stmt_list` names -- the line program itself is built by the
    /// assembler from the `.loc` directives.
    DebugLine,

    /// .uleb128 value - unsigned LEB128 encoding for DWARF
    Uleb128(u64),
    /// `.uleb128 end-start`: the distance between two labels, which the
    /// assembler resolves -- an LSDA call-site entry.
    Uleb128Diff { end: Symbol, start: Symbol },
    /// A signed LEB128 -- DWARF location expressions take frame offsets this way.
    Sleb128(i64),

    /// .2byte value - 16-bit value (for DWARF version)
    TwoBytes(u16),

    // ========================================================================
    // Misc
    // ========================================================================
    /// Assembly comment (prefixed with #)
    Comment(String),

    /// Blank line for readability
    Blank,

    /// Raw assembly string (emitted verbatim) - used for inline asm
    Raw(String),

    /// The unit's last line. On ELF, the empty `.note.GNU-stack` section
    /// that marks the stack non-executable (without it the linker warns and
    /// makes the stack executable). On Mach-O, `.subsections_via_symbols`,
    /// as clang ends every unit: it lets Apple's linker split each section
    /// at every non-private symbol, so a weak definition can yield to a
    /// strong one in another object (otherwise `duplicate symbol`) and
    /// `-dead_strip` can drop one function. Sound only because nothing c17
    /// emits falls through or reaches by fixed offset from one non-private
    /// symbol into the next: every label it invents is `L`-private.
    UnitEnd,

    /// The ELF `.note.gnu.property` of a unit built for branch or return
    /// protection, in gcc's layout: one property, the architecture's
    /// `FEATURE_1_AND` -- x86-64's for CET (IBT 1, SHSTK 2), aarch64's for
    /// BTI (1) and PAC (2) -- holding these bits. The linker keeps a bit in
    /// the output only if every object has it, and the loader enables only
    /// what the output says.
    FeatureNote(u32),

    /// A single architecture `nop` instruction (used by
    /// `-fpatchable-function-entry=`).
    Nop,

    /// One `__patchable_function_entries` table entry pointing at `label`
    /// (ELF only; immediately followed by restoring the function's section).
    PatchableEntryRecord { label: String },

    /// `.byte b0, b1, ...` — emit a contiguous sequence of raw bytes (used for
    /// floating-point constant pools and coalesced byte data).
    Bytes(Vec<u8>),

    /// `.cfi_sections .debug_frame` — route CFI records to `.debug_frame`.
    CfiSectionsDebugFrame,

    /// Architecture/ISA header directive (e.g. `.arch armv8-a+fp16` on AArch64 ELF).
    ArchDirective(String),

    /// Comdat retpoline thunk definitions emitted at unit end on x86-64.
    RetpolineThunks(String),

    /// A file-scope asm's text, written exactly as the source gave it and
    /// ended with a newline, as gcc writes it.
    Verbatim(String),
}

/// Encoded byte length of a [`Directive`] (or an instruction delegating to it)
/// within the active text section, used by AArch64 branch relaxation.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum EncodedLen<'a> {
    /// Exact (or safe upper-bound) byte length in the active section.
    Exact(u32),
    /// Unstructured assembler text (user inline asm) that must be sized by the
    /// asm-text estimator.
    AsmText(&'a str),
    /// Size cannot be bounded (e.g. > `u32::MAX` bytes).
    Unsizable,
}

/// Emit the section directive for an `.init_array` / `.fini_array` entry.
///
/// `elf` names the ELF section and `macho` the Mach-O one, whose section type
/// is spelled `<name minus its leading underscores>s`. `priority`, when
/// present, becomes an ELF section-name suffix; GCC pads it to five digits so
/// that plain string sorting by the linker matches numeric order.
fn emit_init_array_section(
    out: &mut String,
    target: &Target,
    elf: &str,
    macho: &str,
    priority: Option<u16>,
) {
    match target.os {
        Os::MacOS => {
            // Mach-O keeps no priority in the section name; the loader runs
            // the pointers in the order they appear.
            let kind = macho.trim_start_matches('_');
            let _ = writeln!(out, ".section __DATA,{macho},{kind}s");
        }
        Os::Linux | Os::FreeBSD => match priority {
            Some(p) => {
                let _ = writeln!(out, ".section {elf}.{p:05},\"aw\"");
            }
            None => {
                let _ = writeln!(out, ".section {elf},\"aw\"");
            }
        },
    }
}

impl Directive {
    // Convenience constructors

    pub fn global_label(name: impl Into<String>) -> Self {
        Directive::GlobalLabel(Symbol::global(name))
    }

    pub fn local_label(name: impl Into<String>) -> Self {
        Directive::GlobalLabel(Symbol::local(name))
    }

    pub fn loc(file: u32, line: u32, col: u32) -> Self {
        Directive::Loc { file, line, col }
    }

    pub fn global(name: impl Into<String>) -> Self {
        Directive::Global(Symbol::global(name))
    }

    pub fn type_func(name: impl Into<String>) -> Self {
        Directive::Type {
            sym: Symbol::global(name),
            kind: SymbolType::Function,
        }
    }

    pub fn type_object(name: impl Into<String>) -> Self {
        Directive::Type {
            sym: Symbol::global(name),
            kind: SymbolType::Object,
        }
    }

    pub fn type_tls_object(name: impl Into<String>) -> Self {
        Directive::Type {
            sym: Symbol::global(name),
            kind: SymbolType::TlsObject,
        }
    }

    pub fn size(name: impl Into<String>, size: ByteSize) -> Self {
        Directive::Size {
            sym: Symbol::global(name),
            size,
        }
    }

    /// `.size sym, .-sym`: the symbol runs from its label to here.
    ///
    /// A function's size is not known when its label is emitted, so it is
    /// spelled as the distance to the current position rather than a number.
    /// Without it the symbol records `st_size = 0`, and a debugger asked about
    /// an address inside the function cannot tell which function owns it.
    pub fn size_to_here(name: impl Into<String>) -> Self {
        Directive::SizeToHere {
            sym: Symbol::global(name),
        }
    }

    pub fn bss_local(name: impl Into<String>, size: ByteSize, align: Align) -> Self {
        Directive::BssLocal {
            sym: Symbol::global(name),
            size,
            align,
        }
    }

    pub fn bss_global(name: impl Into<String>, size: ByteSize, align: Align) -> Self {
        Directive::BssGlobal {
            sym: Symbol::global(name),
            size,
            align,
        }
    }

    pub fn file(index: u32, path: impl Into<String>) -> Self {
        Directive::File {
            index,
            dir: None,
            path: path.into(),
        }
    }

    pub fn cfi_offset(reg: impl Into<String>, offset: i64) -> Self {
        Directive::CfiOffset {
            reg: reg.into(),
            offset,
        }
    }

    pub fn cfi_def_cfa_register(reg: impl Into<String>) -> Self {
        Directive::CfiDefCfaRegister(reg.into())
    }

    pub fn cfi_restore(reg: impl Into<String>) -> Self {
        Directive::CfiRestore(reg.into())
    }

    pub fn cfi_def_cfa(reg: impl Into<String>, offset: i64) -> Self {
        Directive::CfiDefCfa {
            reg: reg.into(),
            offset,
        }
    }
}

impl EmitAsm for Directive {
    fn emit(&self, target: &Target, out: &mut String) {
        match self {
            // Labels
            Directive::BlockLabel(lbl) => {
                let _ = writeln!(out, "{}:", lbl.name(target));
            }
            Directive::GlobalLabel(sym) => {
                let _ = writeln!(out, "{}:", sym.format_for_target(target));
            }

            // Sections
            Directive::Text => match target.os {
                Os::MacOS => {
                    let _ = writeln!(out, ".section __TEXT,__text");
                }
                Os::Linux | Os::FreeBSD => {
                    let _ = writeln!(out, ".text");
                }
            },
            Directive::NamedSection {
                name,
                flags,
                kind,
                retain,
            } => match target.os {
                // Mach-O names a segment and a section together, and the
                // program supplies both -- `section("__DATA,__mine")`.
                Os::MacOS => {
                    let _ = writeln!(out, ".section {}", name);
                }
                // ELF needs the flags, or the section is neither allocated nor
                // writable and the object never reaches memory at run time.
                _ => {
                    if *kind == SectionKind::VerbatimFlags {
                        let _ = writeln!(out, ".section {}", name);
                    } else {
                        let r = if *retain { "R" } else { "" };
                        let flag_str = match flags {
                            SectionFlags::Code => format!("\"ax{r}\""),
                            SectionFlags::ReadOnly => format!("\"a{r}\""),
                            SectionFlags::Writable => format!("\"aw{r}\""),
                            // Without `T` a thread-local symbol in it is
                            // an assembler error.
                            SectionFlags::ThreadLocal => format!("\"awT{r}\""),
                        };
                        match (kind, flags) {
                            (SectionKind::Nobits, _) => {
                                let _ = writeln!(out, ".section {},{},@nobits", name, flag_str);
                            }
                            (SectionKind::Progbits, SectionFlags::ThreadLocal) => {
                                let _ = writeln!(out, ".section {},{},@progbits", name, flag_str);
                            }
                            (SectionKind::Progbits, _) => {
                                let _ = writeln!(out, ".section {},{}", name, flag_str);
                            }
                            (SectionKind::VerbatimFlags, _) => unreachable!(),
                        }
                    }
                }
            },
            Directive::Weak(sym, kind) => {
                let name = sym.format_for_target(target);
                match target.os {
                    // `.weak` is not a Mach-O directive at all -- the
                    // assembler rejects it as unknown. Mach-O separates the
                    // definition from the reference.
                    Os::MacOS => match kind {
                        // `.weak_definition` marks the definition weak but
                        // does not export it, so the `.globl` that `.weak`
                        // stands in for on ELF still has to be emitted.
                        WeakKind::Definition => {
                            let _ = writeln!(out, ".globl {}", name);
                            let _ = writeln!(out, ".weak_definition {}", name);
                        }
                        WeakKind::Reference => {
                            let _ = writeln!(out, ".weak_reference {}", name);
                        }
                    },
                    _ => {
                        let _ = writeln!(out, ".weak {}", name);
                    }
                }
            }
            Directive::Visibility(sym, how) => match target.os {
                // Mach-O expresses only "not exported from this image".
                Os::MacOS => {
                    if how.binds_locally() {
                        let _ = writeln!(out, ".private_extern {}", sym.format_for_target(target));
                    }
                }
                // ELF has a directive for each visibility *except* the default
                // one, which is the absence of them -- `.default` is not a
                // pseudo-op, and emitting it fails the assembler.
                _ => {
                    if let Some(dir) = how.elf_directive() {
                        let _ = writeln!(out, ".{} {}", dir, sym.format_for_target(target));
                    }
                }
            },
            Directive::Data => match target.os {
                Os::MacOS => {
                    let _ = writeln!(out, ".section __DATA,__data");
                }
                Os::Linux | Os::FreeBSD => {
                    let _ = writeln!(out, ".data");
                }
            },
            Directive::Rodata => match target.os {
                Os::MacOS => {
                    let _ = writeln!(out, ".section __TEXT,__const");
                }
                Os::Linux | Os::FreeBSD => {
                    let _ = writeln!(out, ".section .rodata");
                }
            },
            Directive::DataRelRo => match target.os {
                // Mach-O has no separate ".data.rel.ro" — the linker handles
                // relocations inside __DATA,__const transparently. Mirror what
                // clang emits for `const T * const arr[]`.
                Os::MacOS => {
                    let _ = writeln!(out, ".section __DATA,__const");
                }
                Os::Linux | Os::FreeBSD => {
                    let _ = writeln!(out, ".section .data.rel.ro,\"aw\",@progbits");
                }
            },
            Directive::Tdata => match target.os {
                Os::MacOS => {
                    let _ = writeln!(out, ".section __DATA,__thread_data,thread_local_regular");
                }
                Os::Linux | Os::FreeBSD => {
                    let _ = writeln!(out, ".section .tdata,\"awT\",@progbits");
                }
            },
            Directive::ThreadVars => {
                let _ = writeln!(out, ".section __DATA,__thread_vars,thread_local_variables");
            }
            Directive::ThreadZerofill {
                sym,
                size,
                align_log2,
            } => {
                let _ = writeln!(
                    out,
                    ".tbss {}, {}, {}",
                    sym.format_for_target(target),
                    size,
                    align_log2
                );
            }
            Directive::Tbss => match target.os {
                Os::MacOS => {
                    let _ = writeln!(out, ".section __DATA,__thread_bss,thread_local_zerofill");
                }
                Os::Linux | Os::FreeBSD => {
                    let _ = writeln!(out, ".section .tbss,\"awT\",@nobits");
                }
            },
            Directive::InitArray(priority) => {
                emit_init_array_section(out, target, ".init_array", "__mod_init_func", *priority)
            }
            Directive::FiniArray(priority) => {
                emit_init_array_section(out, target, ".fini_array", "__mod_term_func", *priority)
            }
            Directive::GccExceptTable => match target.os {
                Os::MacOS => {
                    let _ = writeln!(out, ".section __TEXT,__gcc_except_tab");
                }
                Os::Linux | Os::FreeBSD => {
                    let _ = writeln!(out, ".section .gcc_except_table,\"a\",@progbits");
                }
            },
            Directive::ComdatData(sym) => {
                let name = sym.format_for_target(target);
                let _ = writeln!(
                    out,
                    ".section .data.rel.local.{name},\"awG\",@progbits,{name},comdat"
                );
            }

            // Symbol visibility
            Directive::Global(sym) => {
                let _ = writeln!(out, ".globl {}", sym.format_for_target(target));
            }
            Directive::SymbolAlias { sym, value } => {
                let _ = writeln!(
                    out,
                    ".set {}, {}",
                    sym.format_for_target(target),
                    value.format_for_target(target)
                );
            }
            Directive::Type { sym, kind } => {
                // ELF only - skip on macOS
                if !matches!(target.os, Os::MacOS) {
                    let _ = writeln!(
                        out,
                        ".type {}, {}",
                        sym.format_for_target(target),
                        kind.as_str()
                    );
                }
            }
            Directive::VariantPcs(sym) => {
                // ELF only: Mach-O marks no such thing.
                if !matches!(target.os, Os::MacOS) {
                    let _ = writeln!(out, ".variant_pcs {}", sym.format_for_target(target));
                }
            }
            Directive::Size { sym, size } => {
                // ELF only - skip on macOS
                if !matches!(target.os, Os::MacOS) {
                    let _ = writeln!(out, ".size {}, {}", sym.format_for_target(target), size);
                }
            }
            Directive::SizeToHere { sym } => {
                // ELF only - Mach-O has no .size
                if !matches!(target.os, Os::MacOS) {
                    let name = sym.format_for_target(target);
                    let _ = writeln!(out, ".size {}, .-{}", name, name);
                }
            }
            Directive::BssGlobal { sym, size, align } => {
                let name = sym.format_for_target(target);
                let _ = writeln!(out, ".globl {name}");
                match target.os {
                    Os::MacOS => {
                        // `.zerofill` names the symbol itself, so there is no
                        // label-then-data shape to follow here.
                        let align_log2 = align.log2();
                        let _ = writeln!(out, ".zerofill __DATA,__bss,{name},{size},{align_log2}");
                    }
                    Os::Linux | Os::FreeBSD => {
                        let _ = writeln!(out, ".bss");
                        if *align > Align::ONE {
                            // `.p2align`, as everything else here spells it:
                            // GAS reads a bare `.align` on x86 ELF as a byte
                            // count, so the log2 would be a different and
                            // often invalid alignment.
                            let _ = writeln!(out, ".p2align {}", align.log2());
                        }
                        let _ = writeln!(out, ".type {name},@object");
                        let _ = writeln!(out, ".size {name},{size}");
                        let _ = writeln!(out, "{name}:");
                        let _ = writeln!(out, ".zero {size}");
                    }
                }
            }
            Directive::Comm { sym, size, align } => {
                let _ = writeln!(
                    out,
                    ".comm {},{},{}",
                    sym.format_for_target(target),
                    size,
                    align
                );
            }
            Directive::BssLocal { sym, size, align } => match target.os {
                Os::MacOS => {
                    // .zerofill SEG,SECT,name,size,align_log2
                    let align_log2 = align.log2();
                    let _ = writeln!(
                        out,
                        ".zerofill __DATA,__bss,{},{},{}",
                        sym.format_for_target(target),
                        size,
                        align_log2
                    );
                }
                Os::Linux | Os::FreeBSD => {
                    // GAS pattern for static (internal-linkage) BSS:
                    //   .local <sym>; .comm <sym>, size, align
                    // The `.local` makes the symbol non-exported; `.comm`
                    // places it in `.bss` without occupying file bytes.
                    let _ = writeln!(out, ".local {}", sym.format_for_target(target));
                    let _ = writeln!(
                        out,
                        ".comm {},{},{}",
                        sym.format_for_target(target),
                        size,
                        align
                    );
                }
            },

            // Alignment.
            //
            // `.p2align` on every target, because `.align` does not mean the
            // same thing on all of them: gas reads its argument as a byte
            // count on x86 but as a power of two on AArch64 and ARM. Writing
            // `.align 8` for eight-byte alignment therefore asked for 256
            // bytes on AArch64 -- and in `.init_array`, where the padding is
            // read back as function pointers, the runtime called 31 null
            // pointers before reaching the second constructor.
            //
            // `.p2align` is a power of two everywhere, which is what this
            // directive has always carried.
            Directive::Align(power) => {
                let _ = writeln!(out, ".p2align {}", power);
            }
            Directive::AlignMax { log, max_skip } => {
                let _ = writeln!(out, ".p2align {log},,{max_skip}");
            }

            // Data emission
            Directive::Zero(n) => {
                let _ = writeln!(out, "    .zero {}", n);
            }
            Directive::Byte(v) => {
                let _ = writeln!(out, "    .byte {}", v);
            }
            Directive::Short(v) => {
                let _ = writeln!(out, "    .short {}", v);
            }
            Directive::Long(v) => {
                let _ = writeln!(out, "    .long {}", v);
            }
            Directive::Quad(v) => {
                let _ = writeln!(out, "    .quad {}", v);
            }
            Directive::Asciz(s) => {
                let _ = writeln!(out, "    .asciz \"{}\"", s);
            }
            Directive::Ascii(s) => {
                let _ = writeln!(out, "    .ascii \"{}\"", s);
            }
            Directive::QuadSym(sym) => {
                let _ = writeln!(out, "    .quad {}", sym.format_for_target(target));
            }
            Directive::LongSym(sym) => {
                let _ = writeln!(out, "    .long {}", sym.format_for_target(target));
            }
            Directive::SymDifference {
                size,
                end,
                start,
                addend,
            } => {
                let _ = write!(
                    out,
                    "    {} {} - {}",
                    size.data_directive(),
                    end.format_for_target(target),
                    start.format_for_target(target)
                );
                match addend.cmp(&0) {
                    std::cmp::Ordering::Greater => {
                        let _ = write!(out, " + {}", addend);
                    }
                    std::cmp::Ordering::Less => {
                        let _ = write!(out, " - {}", addend.unsigned_abs());
                    }
                    std::cmp::Ordering::Equal => {}
                }
                let _ = writeln!(out);
            }
            Directive::QuadSymOffset(sym, offset) => {
                if *offset >= 0 {
                    let _ = writeln!(
                        out,
                        "    .quad {}+{}",
                        sym.format_for_target(target),
                        offset
                    );
                } else {
                    let _ = writeln!(out, "    .quad {}{}", sym.format_for_target(target), offset);
                }
            }

            // CFI directives
            Directive::CfiStartProc => {
                let _ = writeln!(out, "    .cfi_startproc");
            }
            Directive::CfiEndProc => {
                let _ = writeln!(out, "    .cfi_endproc");
            }
            Directive::CfiDefCfa { reg, offset } => {
                let _ = writeln!(out, "    .cfi_def_cfa {}, {}", reg, offset);
            }
            Directive::CfiDefCfaOffset(offset) => {
                let _ = writeln!(out, "    .cfi_def_cfa_offset {}", offset);
            }
            Directive::CfiOffset { reg, offset } => {
                let _ = writeln!(out, "    .cfi_offset {}, {}", reg, offset);
            }
            Directive::CfiDefCfaRegister(reg) => {
                let _ = writeln!(out, "    .cfi_def_cfa_register {}", reg);
            }
            Directive::CfiRestore(reg) => {
                let _ = writeln!(out, "    .cfi_restore {}", reg);
            }
            Directive::CfiRememberState => {
                let _ = writeln!(out, "    .cfi_remember_state");
            }
            Directive::CfiRestoreState => {
                let _ = writeln!(out, "    .cfi_restore_state");
            }
            Directive::CfiWindowSave => {
                let _ = writeln!(out, "    .cfi_window_save");
            }
            Directive::CfiBKeyFrame => {
                let _ = writeln!(out, "    .cfi_b_key_frame");
            }
            Directive::CfiPersonality { encoding, sym } => {
                let name = sym.format_for_target(target);
                let _ = writeln!(out, "    .cfi_personality {encoding:#x},{name}");
            }
            Directive::CfiLsda { encoding, sym } => {
                let name = sym.format_for_target(target);
                let _ = writeln!(out, "    .cfi_lsda {encoding:#x},{name}");
            }
            Directive::CfiGnuArgsSize(n) => {
                // Emit DW_CFA_GNU_args_size (0x2e) + ULEB128(n) via .cfi_escape
                // rather than .cfi_GNU_args_size, which GNU as does not recognize.
                let mut v = u64::try_from(*n).expect("CfiGnuArgsSize must be non-negative");
                let _ = write!(out, "    .cfi_escape 0x2e");
                loop {
                    let mut byte = (v & 0x7f) as u8;
                    v >>= 7;
                    if v != 0 {
                        byte |= 0x80;
                    }
                    let _ = write!(out, ",{byte:#x}");
                    if v == 0 {
                        break;
                    }
                }
                let _ = writeln!(out);
            }

            // Debug info
            Directive::File { index, dir, path } => {
                let _ = write!(out, "    .file {}", index);
                if let Some(dir) = dir {
                    let _ = write!(out, " \"{}\"", super::codegen::escape_path(dir));
                }
                let _ = writeln!(out, " \"{}\"", super::codegen::escape_path(path));
            }
            Directive::Loc { file, line, col } => {
                let _ = writeln!(out, "    .loc {} {} {}", file, line, col);
            }

            // DWARF debug sections
            Directive::DebugInfo => match target.os {
                Os::MacOS => {
                    let _ = writeln!(out, ".section __DWARF,__debug_info,regular,debug");
                }
                _ => {
                    // ELF format (Linux, FreeBSD, OpenBSD, NetBSD, etc.)
                    let _ = writeln!(out, ".section .debug_info,\"\",@progbits");
                }
            },
            Directive::DebugAbbrev => match target.os {
                Os::MacOS => {
                    let _ = writeln!(out, ".section __DWARF,__debug_abbrev,regular,debug");
                }
                _ => {
                    // ELF format
                    let _ = writeln!(out, ".section .debug_abbrev,\"\",@progbits");
                }
            },
            Directive::DebugLine => match target.os {
                Os::MacOS => {
                    let _ = writeln!(out, ".section __DWARF,__debug_line,regular,debug");
                }
                _ => {
                    // ELF format
                    let _ = writeln!(out, ".section .debug_line,\"\",@progbits");
                }
            },
            Directive::Uleb128(v) => {
                let _ = writeln!(out, "    .uleb128 {}", v);
            }
            Directive::Uleb128Diff { end, start } => {
                let _ = writeln!(
                    out,
                    "    .uleb128 {}-{}",
                    end.format_for_target(target),
                    start.format_for_target(target)
                );
            }
            Directive::Sleb128(v) => {
                let _ = writeln!(out, "    .sleb128 {}", v);
            }
            Directive::TwoBytes(v) => {
                let _ = writeln!(out, "    .2byte {}", v);
            }

            // Misc
            Directive::Comment(text) => {
                let prefix = super::codegen::asm_comment_prefix(target);
                let _ = writeln!(out, "{} {}", prefix, text);
            }
            Directive::Blank => {
                let _ = writeln!(out);
            }
            Directive::Raw(text) => {
                let _ = writeln!(out, "    {}", text);
            }
            Directive::UnitEnd => match target.os {
                Os::MacOS => {
                    let _ = writeln!(out, ".subsections_via_symbols");
                }
                _ => {
                    let _ = writeln!(out, "    .section .note.GNU-stack,\"\",@progbits");
                }
            },
            Directive::FeatureNote(bits) => {
                // Eight-byte alignment, which aarch64's `.align` would read
                // as a power of two; and the architecture's property.
                let (align, property) = match target.arch {
                    Arch::X86_64 => (".align 8", "0xc0000002"), // GNU_PROPERTY_X86_FEATURE_1_AND
                    Arch::Aarch64 => (".p2align 3", "0xc0000000"), // GNU_PROPERTY_AARCH64_FEATURE_1_AND
                };
                let _ = writeln!(out, "    .section .note.gnu.property,\"a\"");
                let _ = writeln!(out, "    {align}");
                let _ = writeln!(out, "    .long 1f - 0f");
                let _ = writeln!(out, "    .long 4f - 1f");
                // NT_GNU_PROPERTY_TYPE_0
                let _ = writeln!(out, "    .long 5");
                let _ = writeln!(out, "0:");
                let _ = writeln!(out, "    .string \"GNU\"");
                let _ = writeln!(out, "1:");
                let _ = writeln!(out, "    {align}");
                let _ = writeln!(out, "    .long {property}");
                let _ = writeln!(out, "    .long 3f - 2f");
                let _ = writeln!(out, "2:");
                let _ = writeln!(out, "    .long {bits:#x}");
                let _ = writeln!(out, "3:");
                let _ = writeln!(out, "    {align}");
                let _ = writeln!(out, "4:");
            }
            Directive::Nop => {
                let _ = writeln!(out, "    nop");
            }
            Directive::PatchableEntryRecord { label } => {
                let word = match target.arch {
                    Arch::X86_64 => ".quad",
                    Arch::Aarch64 => ".8byte",
                };
                let _ = writeln!(
                    out,
                    "\t.section\t__patchable_function_entries,\"awo\",@progbits,{label}\n\
                     \t.p2align 3\n\t{word}\t{label}"
                );
            }
            Directive::Bytes(bytes) => {
                if !bytes.is_empty() {
                    let _ = write!(out, "    .byte ");
                    for (i, b) in bytes.iter().enumerate() {
                        if i > 0 {
                            let _ = write!(out, ", ");
                        }
                        let _ = write!(out, "0x{:02x}", b);
                    }
                    let _ = writeln!(out);
                }
            }
            Directive::CfiSectionsDebugFrame => {
                let _ = writeln!(out, "    .cfi_sections .debug_frame");
            }
            Directive::ArchDirective(text) => {
                let _ = writeln!(out, "    {}", text);
            }
            Directive::RetpolineThunks(text) | Directive::Verbatim(text) => {
                let _ = writeln!(out, "{}", text);
            }
        }
    }
}

impl Directive {
    /// Byte length (or upper bound) this directive contributes to the active
    /// section, without formatting it to text.
    pub fn encoded_len(&self, target: &Target) -> EncodedLen<'_> {
        match self {
            Directive::Nop => EncodedLen::Exact(match target.arch {
                Arch::Aarch64 => 4,
                Arch::X86_64 => 1,
            }),
            Directive::Byte(_) => EncodedLen::Exact(1),
            Directive::Bytes(bytes) => match u32::try_from(bytes.len()) {
                Ok(n) => EncodedLen::Exact(n),
                Err(_) => EncodedLen::Unsizable,
            },
            Directive::Short(_) | Directive::TwoBytes(_) => EncodedLen::Exact(2),
            Directive::Long(_) | Directive::LongSym(_) => EncodedLen::Exact(4),
            Directive::Quad(_) | Directive::QuadSym(_) | Directive::QuadSymOffset(_, _) => {
                EncodedLen::Exact(8)
            }
            Directive::SymDifference { size, .. } => EncodedLen::Exact(size.bits() / 8),
            Directive::Zero(sz) => match u32::try_from(sz.get()) {
                Ok(n) => EncodedLen::Exact(n),
                Err(_) => EncodedLen::Unsizable,
            },
            Directive::Ascii(s) => match u32::try_from(s.len()) {
                Ok(n) => EncodedLen::Exact(n),
                Err(_) => EncodedLen::Unsizable,
            },
            Directive::Asciz(s) => match u32::try_from(s.len().saturating_add(1)) {
                Ok(n) => EncodedLen::Exact(n),
                Err(_) => EncodedLen::Unsizable,
            },
            Directive::Align(log) => EncodedLen::Exact((1u32 << (*log).min(30)) - 1),
            Directive::AlignMax { log, max_skip } => {
                EncodedLen::Exact(((1u32 << (*log).min(30)) - 1).min(*max_skip))
            }
            Directive::Uleb128(_) | Directive::Uleb128Diff { .. } | Directive::Sleb128(_) => {
                EncodedLen::Exact(10)
            }
            Directive::Raw(text) | Directive::Verbatim(text) => EncodedLen::AsmText(text),
            Directive::BlockLabel(_)
            | Directive::GlobalLabel(_)
            | Directive::Text
            | Directive::Data
            | Directive::Rodata
            | Directive::DataRelRo
            | Directive::NamedSection { .. }
            | Directive::Weak(_, _)
            | Directive::Visibility(_, _)
            | Directive::Tdata
            | Directive::Tbss
            | Directive::ThreadVars
            | Directive::ThreadZerofill { .. }
            | Directive::InitArray(_)
            | Directive::FiniArray(_)
            | Directive::GccExceptTable
            | Directive::ComdatData(_)
            | Directive::Global(_)
            | Directive::SymbolAlias { .. }
            | Directive::Type { .. }
            | Directive::VariantPcs(_)
            | Directive::Size { .. }
            | Directive::BssLocal { .. }
            | Directive::BssGlobal { .. }
            | Directive::Comm { .. }
            | Directive::CfiStartProc
            | Directive::CfiEndProc
            | Directive::SizeToHere { .. }
            | Directive::CfiDefCfa { .. }
            | Directive::CfiDefCfaOffset(_)
            | Directive::CfiOffset { .. }
            | Directive::CfiDefCfaRegister(_)
            | Directive::CfiRestore(_)
            | Directive::CfiRememberState
            | Directive::CfiRestoreState
            | Directive::CfiWindowSave
            | Directive::CfiBKeyFrame
            | Directive::CfiPersonality { .. }
            | Directive::CfiLsda { .. }
            | Directive::CfiGnuArgsSize(_)
            | Directive::File { .. }
            | Directive::Loc { .. }
            | Directive::DebugInfo
            | Directive::DebugAbbrev
            | Directive::DebugLine
            | Directive::Comment(_)
            | Directive::Blank
            | Directive::UnitEnd
            | Directive::FeatureNote(_)
            | Directive::PatchableEntryRecord { .. }
            | Directive::CfiSectionsDebugFrame
            | Directive::ArchDirective(_)
            | Directive::RetpolineThunks(_) => EncodedLen::Exact(0),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::target::Arch;

    /// Run a plan over registers 0..8 holding their own numbers, with memory
    /// sources holding 100 + the move's index, and answer what each
    /// destination ended up with.
    fn run_parallel_moves(moves: &[(Option<u8>, Option<u8>)]) -> Vec<u32> {
        let mut regs: Vec<u32> = (0..8).collect();
        let mut mem = vec![0u32; moves.len()];
        for step in plan_parallel_moves(moves) {
            match step {
                MoveStep::Move { index, from } => {
                    let v = from.map_or(100 + index as u32, |r| regs[r as usize]);
                    match moves[index].0 {
                        Some(d) => regs[d as usize] = v,
                        None => mem[index] = v,
                    }
                }
                MoveStep::Swap(a, b) => regs.swap(a as usize, b as usize),
            }
        }
        moves
            .iter()
            .enumerate()
            .map(|(i, &(dst, _))| dst.map_or(mem[i], |d| regs[d as usize]))
            .collect()
    }

    /// Every destination receives what its source held before any move, as
    /// though the moves were simultaneous: chains in either order, a value
    /// read twice, a two- and a three-register cycle, a cycle with a chain
    /// hanging off it, and memory on either side.
    #[test]
    fn parallel_moves_read_every_source_before_it_is_written() {
        let cases: &[&[(Option<u8>, Option<u8>)]] = &[
            &[(Some(0), Some(7)), (Some(7), Some(6)), (Some(6), Some(5))],
            &[(Some(6), Some(5)), (Some(7), Some(6)), (Some(0), Some(7))],
            &[(Some(1), Some(2)), (Some(2), Some(1))],
            &[(Some(1), Some(2)), (Some(2), Some(3)), (Some(3), Some(1))],
            &[
                (Some(1), Some(2)),
                (Some(2), Some(1)),
                (Some(4), Some(1)),
                (Some(5), Some(2)),
            ],
            &[
                (Some(3), Some(3)),
                (Some(4), Some(3)),
                (Some(5), None),
                (None, Some(4)),
            ],
            &[(None, Some(1)), (Some(1), Some(2)), (Some(2), Some(1))],
        ];
        for moves in cases {
            let want: Vec<u32> = moves
                .iter()
                .enumerate()
                .map(|(i, &(_, src))| src.map_or(100 + i as u32, u32::from))
                .collect();
            assert_eq!(run_parallel_moves(moves), want, "{moves:?}");
        }
    }

    /// The last register of a composite parameter carries what is left of the
    /// object, not a whole eightbyte.
    ///
    /// The prologue stores each eightbyte from the register it arrived in, and
    /// a slot is rounded up only to the type's own alignment -- four for
    /// `struct { int a, b, c; }` -- so a store as wide as the register writes
    /// four bytes past a twelve-byte local.
    #[test]
    fn test_eightbyte_bytes_stops_at_the_end_of_the_object() {
        let at =
            |total: u64, at: u64| eightbyte_bytes(ByteSize::new(total), ByteSize::new(at)).get();
        // A multiple of eight fills every register it takes.
        assert_eq!(at(16, 0), 8);
        assert_eq!(at(16, 8), 8);
        // Twelve and thirteen do not: the second register holds four and five.
        assert_eq!(at(12, 0), 8);
        assert_eq!(at(12, 8), 4);
        assert_eq!(at(13, 8), 5);
        // Under a register's worth the one register holds the whole object.
        assert_eq!(at(3, 0), 3);
        // Past the end is nothing at all, never a negative width.
        assert_eq!(at(12, 16), 0);
        assert_eq!(at(0, 0), 0);

        // The eightbytes of any size account for it exactly.
        for total in 1..=64u64 {
            let sum: u64 = (0..8).map(|i| at(total, i * 8)).sum();
            assert_eq!(sum, total, "the eightbytes of {total} must cover it");
        }
    }

    /// An SSE eightbyte is stored at its own width, and a width no
    /// floating-point store has is refused rather than rounded up to one.
    #[test]
    fn test_exact_sse_store_refuses_a_width_it_cannot_write() {
        let store = |bytes| FpSize::exact_sse_store(ByteSize::new(bytes));
        assert_eq!(store(4), Some(FpSize::Single));
        assert_eq!(store(8), Some(FpSize::Double));
        assert_eq!(store(16), Some(FpSize::Quad));
        // `for_sse_aggregate` answers every one of these (including 2 bytes,
        // where x86-64 `FpSize::Half` emits a 4-byte `movss`) with a *wider*
        // access; here they have no exact SSE move and the caller moves the
        // exact bytes through a general register instead.
        for ragged in [0, 1, 2, 3, 5, 6, 7, 9, 12, 15, 17] {
            assert_eq!(store(ragged), None, "{ragged} bytes is not one SSE store");
        }
    }

    /// A symbol whose name an assembler will not take bare has to be quoted.
    /// Mach-O's assembler rejects a raw non-ASCII byte outright -- `_café:` is
    /// "invalid operand" -- and C17 6.4.2.1 admits extended characters in
    /// identifiers, so this is reachable from ordinary source.
    #[test]
    fn test_quote_symbol_if_needed() {
        // Everything an assembler takes bare stays byte-identical. This half
        // matters most: quoting a name that did not need it would rewrite
        // every line of every .s file c17 emits.
        for name in [
            "main",
            "_start",
            "x",
            "L0",
            ".LC0",
            "__libc_start_main",
            "foo.bar.1",
            "$dollar",
            "a$b.c_d9",
            "_ZN3fooE",
        ] {
            assert_eq!(quote_symbol_if_needed(name), name, "{name} must stay bare");
        }

        // Anything else is quoted.
        assert_eq!(quote_symbol_if_needed("caf\u{e9}"), "\"caf\u{e9}\"");
        assert_eq!(
            quote_symbol_if_needed("\u{4e2d}\u{6587}"),
            "\"\u{4e2d}\u{6587}\""
        );
        assert_eq!(quote_symbol_if_needed("_caf\u{e9}"), "\"_caf\u{e9}\"");
        assert_eq!(quote_symbol_if_needed("a-b"), "\"a-b\"");
        assert_eq!(quote_symbol_if_needed("with space"), "\"with space\"");
        // `@` introduces a relocation suffix, appended after this; a name
        // holding one must be quoted rather than silently spliced.
        assert_eq!(quote_symbol_if_needed("a@b"), "\"a@b\"");

        // The two characters that would end the quoted form are escaped.
        assert_eq!(quote_symbol_if_needed("a\"b"), "\"a\\\"b\"");
        assert_eq!(quote_symbol_if_needed("a\\b"), "\"a\\\\b\"");

        // An empty name is not a valid bare symbol either.
        assert_eq!(quote_symbol_if_needed(""), "\"\"");
    }

    /// The decorated name is what gets quoted, so the quotes wrap the
    /// underscore Mach-O adds rather than sitting inside it; and an asm label,
    /// which is the final name and takes no decoration, is quoted too.
    #[test]
    fn test_format_for_target_quotes_after_decorating() {
        let linux = Target::new(Arch::X86_64, Os::Linux);
        let macos = Target::new(Arch::Aarch64, Os::MacOS);

        assert_eq!(Symbol::global("plain").format_for_target(&linux), "plain");
        assert_eq!(Symbol::global("plain").format_for_target(&macos), "_plain");

        assert_eq!(
            Symbol::global("caf\u{e9}").format_for_target(&linux),
            "\"caf\u{e9}\""
        );
        assert_eq!(
            Symbol::global("caf\u{e9}").format_for_target(&macos),
            "\"_caf\u{e9}\""
        );

        // A local symbol takes no underscore, on either target.
        assert_eq!(
            Symbol::local("caf\u{e9}").format_for_target(&macos),
            "\"caf\u{e9}\""
        );
        // A private one takes the target's private prefix, then the quotes.
        assert_eq!(
            Symbol::local(".Lcaf\u{e9}").format_for_target(&macos),
            "\"Lcaf\u{e9}\""
        );

        // An asm label is the final name: no underscore, but still quoted.
        let label = Symbol::global(verbatim("caf\u{e9}"));
        assert_eq!(label.format_for_target(&macos), "\"caf\u{e9}\"");
        assert_eq!(
            Symbol::global(verbatim("plain")).format_for_target(&macos),
            "plain"
        );
    }

    #[test]
    fn test_operand_size() {
        assert_eq!(OperandSize::from_bits(Bits::new(1)), OperandSize::B8);
        assert_eq!(OperandSize::from_bits(Bits::new(8)), OperandSize::B8);
        assert_eq!(OperandSize::from_bits(Bits::new(16)), OperandSize::B16);
        assert_eq!(OperandSize::from_bits(Bits::new(32)), OperandSize::B32);
        assert_eq!(OperandSize::from_bits(Bits::new(64)), OperandSize::B64);
        // Clamped at both ends: no width is a byte, and anything wider than a
        // register is moved a register at a time.
        assert_eq!(OperandSize::from_bits(Bits::ZERO), OperandSize::B8);
        assert_eq!(OperandSize::from_bits(Bits::new(128)), OperandSize::B64);
        assert_eq!(
            OperandSize::from_bits(Bits::new(u32::MAX)),
            OperandSize::B64
        );
        assert_eq!(OperandSize::B32.width(), Bits::new(32));

        assert_eq!(OperandSize::B8.bits(), 8);

        assert_eq!(OperandSize::B8.x86_suffix(), "b");
        assert_eq!(OperandSize::B16.x86_suffix(), "w");
        assert_eq!(OperandSize::B32.x86_suffix(), "l");
        assert_eq!(OperandSize::B64.x86_suffix(), "q");
    }

    #[test]
    fn test_fp_size() {
        use crate::target::Os;
        let x86 = Target::new(Arch::X86_64, Os::Linux);
        let arm = Target::new(Arch::Aarch64, Os::Linux);

        // The narrow sizes are target-independent.
        for t in [&x86, &arm] {
            assert_eq!(FpSize::from_bits(Bits::new(16), t), FpSize::Half);
            assert_eq!(FpSize::from_bits(Bits::new(32), t), FpSize::Single);
            assert_eq!(FpSize::from_bits(Bits::new(64), t), FpSize::Double);
        }

        // 128 bits is the whole reason from_bits needs a target: it is x87
        // extended on x86-64 and IEEE binary128 on aarch64, and answering
        // Extended for both is what sent quad loads down the x87 path.
        assert_eq!(FpSize::from_bits(Bits::new(80), &x86), FpSize::Extended);
        assert_eq!(FpSize::from_bits(Bits::new(128), &x86), FpSize::Extended);
        assert_eq!(FpSize::from_bits(Bits::new(128), &arm), FpSize::Quad);
        // Wider still is the wide format too: a complex value's whole width.
        assert_eq!(FpSize::from_bits(Bits::new(256), &x86), FpSize::Extended);
        assert_eq!(FpSize::from_bits(Bits::new(256), &arm), FpSize::Quad);
        assert_eq!(FpSize::for_sse_aggregate(Bits::new(128)), FpSize::Quad);
        assert_eq!(FpSize::Extended.width(), Bits::new(80));

        assert_eq!(FpSize::Half.x86_suffix(), "ss");
        assert_eq!(FpSize::Single.x86_suffix(), "ss");
        assert_eq!(FpSize::Double.x86_suffix(), "sd");
        assert_eq!(FpSize::Extended.x86_suffix(), "t");
    }

    #[test]
    fn test_label() {
        let label = Label::block("main", 5);
        let linux = Target::new(Arch::X86_64, Os::Linux);
        let macos = Target::new(Arch::Aarch64, Os::MacOS);
        assert_eq!(label.name(&linux), ".Lmain_5");
        // Mach-O's assembler keeps only `L` names out of the symbol table.
        assert_eq!(label.name(&macos), "Lmain_5");
        let internal = Label::internal("i128", 2);
        assert_eq!(internal.name(&linux), ".L.i128.2");
        assert_eq!(internal.name(&macos), "L.i128.2");
    }

    #[test]
    fn test_symbol_formatting() {
        let sym = Symbol::global("printf");

        let linux = Target::new(Arch::X86_64, Os::Linux);
        let macos = Target::new(Arch::X86_64, Os::MacOS);

        assert_eq!(sym.format_for_target(&linux), "printf");
        assert_eq!(sym.format_for_target(&macos), "_printf");

        // Local symbols don't get underscore
        let local = Symbol::local(".LC0");
        assert_eq!(local.format_for_target(&linux), ".LC0");
        assert_eq!(local.format_for_target(&macos), "LC0");

        // A made-up name without the private prefix is prefixed whole.
        let cl = Symbol::named(".CL0");
        assert_eq!(cl.format_for_target(&linux), ".CL0");
        assert_eq!(cl.format_for_target(&macos), "L.CL0");
        assert_eq!(Symbol::named("g").format_for_target(&macos), "_g");
    }

    #[test]
    fn test_directive_loc() {
        let target = Target::new(Arch::X86_64, Os::Linux);
        let dir = Directive::loc(1, 42, 5);
        let mut out = String::new();
        dir.emit(&target, &mut out);
        assert_eq!(out, "    .loc 1 42 5\n");
    }

    /// A file-scope asm's text goes out exactly as written, unindented, on
    /// every target, with one newline after it.
    #[test]
    fn test_directive_verbatim() {
        for os in [Os::Linux, Os::MacOS] {
            let mut out = String::new();
            Directive::Verbatim(".symver a,b@@V\n\t.globl c".into())
                .emit(&Target::new(Arch::X86_64, os), &mut out);
            assert_eq!(out, ".symver a,b@@V\n\t.globl c\n");
        }
    }

    /// A `.file` path is escaped as any assembler string is: an unescaped
    /// `"` ended the operand early. Non-ASCII bytes go out as their UTF-8.
    #[test]
    fn test_directive_file_escapes_the_path() {
        for (arch, os) in [
            (Arch::X86_64, Os::Linux),
            (Arch::Aarch64, Os::Linux),
            (Arch::Aarch64, Os::MacOS),
        ] {
            let mut out = String::new();
            Directive::file(3, "q\"d\\e/caf\u{e9}.c").emit(&Target::new(arch, os), &mut out);
            assert_eq!(out, "    .file 3 \"q\\\"d\\\\e/caf\\303\\251.c\"\n");
        }
    }

    #[test]
    fn test_directive_global_label() {
        let linux = Target::new(Arch::X86_64, Os::Linux);
        let macos = Target::new(Arch::X86_64, Os::MacOS);
        let dir = Directive::global_label("my_func");

        let mut out = String::new();
        dir.emit(&linux, &mut out);
        assert_eq!(out, "my_func:\n");

        let mut out = String::new();
        dir.emit(&macos, &mut out);
        assert_eq!(out, "_my_func:\n");
    }

    #[test]
    fn test_directive_sections() {
        let linux = Target::new(Arch::X86_64, Os::Linux);
        let macos = Target::new(Arch::X86_64, Os::MacOS);

        // Text section
        let mut out = String::new();
        Directive::Text.emit(&linux, &mut out);
        assert_eq!(out, ".text\n");

        let mut out = String::new();
        Directive::Text.emit(&macos, &mut out);
        assert_eq!(out, ".section __TEXT,__text\n");

        // Data section
        let mut out = String::new();
        Directive::Data.emit(&linux, &mut out);
        assert_eq!(out, ".data\n");

        let mut out = String::new();
        Directive::Data.emit(&macos, &mut out);
        assert_eq!(out, ".section __DATA,__data\n");
    }

    #[test]
    fn test_directive_global() {
        let linux = Target::new(Arch::X86_64, Os::Linux);
        let macos = Target::new(Arch::X86_64, Os::MacOS);

        let mut out = String::new();
        Directive::global("main").emit(&linux, &mut out);
        assert_eq!(out, ".globl main\n");

        let mut out = String::new();
        Directive::global("main").emit(&macos, &mut out);
        assert_eq!(out, ".globl _main\n");
    }

    #[test]
    fn test_directive_type_elf_only() {
        let linux = Target::new(Arch::X86_64, Os::Linux);
        let macos = Target::new(Arch::X86_64, Os::MacOS);

        let mut out = String::new();
        Directive::type_func("main").emit(&linux, &mut out);
        assert_eq!(out, ".type main, @function\n");

        // Should be empty on macOS
        let mut out = String::new();
        Directive::type_func("main").emit(&macos, &mut out);
        assert_eq!(out, "");
    }

    /// The argument is a power of two on every target.
    ///
    /// `.align` would not be: gas reads it as a byte count on x86 and as a
    /// power of two on AArch64, so one spelling cannot mean one thing.
    #[test]
    fn test_directive_align() {
        // Align to 16 bytes (power=4, 2^4=16)
        for arch in [Arch::X86_64, Arch::Aarch64] {
            for os in [Os::Linux, Os::MacOS, Os::FreeBSD] {
                let mut out = String::new();
                Directive::Align(4).emit(&Target::new(arch, os), &mut out);
                assert_eq!(out, ".p2align 4\n", "{arch:?} {os:?}");
            }
        }
    }

    #[test]
    fn test_directive_data_emission() {
        let target = Target::new(Arch::X86_64, Os::Linux);

        let mut out = String::new();
        Directive::Zero(ByteSize::new(16)).emit(&target, &mut out);
        assert_eq!(out, "    .zero 16\n");

        let mut out = String::new();
        Directive::Byte(42).emit(&target, &mut out);
        assert_eq!(out, "    .byte 42\n");

        let mut out = String::new();
        Directive::Long(0x12345678).emit(&target, &mut out);
        assert_eq!(out, "    .long 305419896\n");
    }

    #[test]
    fn test_directive_cfi() {
        let target = Target::new(Arch::X86_64, Os::Linux);

        let mut out = String::new();
        Directive::CfiStartProc.emit(&target, &mut out);
        assert_eq!(out, "    .cfi_startproc\n");

        let mut out = String::new();
        Directive::CfiDefCfaOffset(16).emit(&target, &mut out);
        assert_eq!(out, "    .cfi_def_cfa_offset 16\n");

        let mut out = String::new();
        Directive::cfi_offset("%rbp", -16).emit(&target, &mut out);
        assert_eq!(out, "    .cfi_offset %rbp, -16\n");

        let mut out = String::new();
        Directive::CfiRememberState.emit(&target, &mut out);
        Directive::cfi_restore("%rbp").emit(&target, &mut out);
        Directive::CfiRestoreState.emit(&target, &mut out);
        assert_eq!(
            out,
            "    .cfi_remember_state\n    .cfi_restore %rbp\n    .cfi_restore_state\n"
        );
    }

    /// `.bss` storage as a *definition*, which is the whole point: a common
    /// symbol would merge with another translation unit's definition of the
    /// same object, and gcc emits none.
    #[test]
    fn test_directive_bss_global() {
        let linux = Target::new(Arch::X86_64, Os::Linux);
        let macos = Target::new(Arch::X86_64, Os::MacOS);

        let mut out = String::new();
        Directive::bss_global("my_var", ByteSize::new(8), Align::of_bytes(8))
            .emit(&linux, &mut out);
        assert_eq!(
            out,
            ".globl my_var\n.bss\n.p2align 3\n.type my_var,@object\n.size my_var,8\nmy_var:\n.zero 8\n"
        );
        assert!(
            !out.contains(".comm"),
            "a definition, not a common symbol: {out}"
        );

        // Mach-O has no label-then-data shape here: `.zerofill` names the
        // symbol, and takes log2 of the alignment.
        let mut out = String::new();
        Directive::bss_global("my_var", ByteSize::new(8), Align::of_bytes(8))
            .emit(&macos, &mut out);
        assert_eq!(out, ".globl _my_var\n.zerofill __DATA,__bss,_my_var,8,3\n");

        // Alignment 1 emits no directive at all.
        let mut out = String::new();
        Directive::bss_global("byte_var", ByteSize::new(1), Align::of_bytes(1))
            .emit(&linux, &mut out);
        assert!(!out.contains("p2align"), "{out}");
    }

    #[test]
    fn test_directive_rodata_per_os() {
        let linux = Target::new(Arch::X86_64, Os::Linux);
        let macos = Target::new(Arch::X86_64, Os::MacOS);

        let mut out = String::new();
        Directive::Rodata.emit(&linux, &mut out);
        assert_eq!(out, ".section .rodata\n");

        let mut out = String::new();
        Directive::Rodata.emit(&macos, &mut out);
        assert_eq!(out, ".section __TEXT,__const\n");
    }

    #[test]
    fn test_directive_data_rel_ro_per_os() {
        let linux = Target::new(Arch::X86_64, Os::Linux);
        let macos = Target::new(Arch::X86_64, Os::MacOS);
        let aarch64_linux = Target::new(Arch::Aarch64, Os::Linux);
        let aarch64_macos = Target::new(Arch::Aarch64, Os::MacOS);

        let mut out = String::new();
        Directive::DataRelRo.emit(&linux, &mut out);
        assert_eq!(out, ".section .data.rel.ro,\"aw\",@progbits\n");

        let mut out = String::new();
        Directive::DataRelRo.emit(&aarch64_linux, &mut out);
        assert_eq!(out, ".section .data.rel.ro,\"aw\",@progbits\n");

        let mut out = String::new();
        Directive::DataRelRo.emit(&macos, &mut out);
        assert_eq!(out, ".section __DATA,__const\n");

        let mut out = String::new();
        Directive::DataRelRo.emit(&aarch64_macos, &mut out);
        assert_eq!(out, ".section __DATA,__const\n");
    }

    #[test]
    fn test_directive_bss_local_per_os() {
        let linux = Target::new(Arch::X86_64, Os::Linux);
        let macos = Target::new(Arch::X86_64, Os::MacOS);
        let aarch64_macos = Target::new(Arch::Aarch64, Os::MacOS);

        // Linux: `.local name` + `.comm name,size,align(bytes)`
        let mut out = String::new();
        Directive::bss_local("zerobuf", ByteSize::new(4096), Align::of_bytes(16))
            .emit(&linux, &mut out);
        assert_eq!(out, ".local zerobuf\n.comm zerobuf,4096,16\n");

        // macOS x86_64: `.zerofill __DATA,__bss,_name,size,align_log2`
        let mut out = String::new();
        Directive::bss_local("zerobuf", ByteSize::new(4096), Align::of_bytes(16))
            .emit(&macos, &mut out);
        assert_eq!(out, ".zerofill __DATA,__bss,_zerobuf,4096,4\n");

        // macOS aarch64: same form with leading underscore
        let mut out = String::new();
        Directive::bss_local("z", ByteSize::new(8), Align::of_bytes(8))
            .emit(&aarch64_macos, &mut out);
        assert_eq!(out, ".zerofill __DATA,__bss,_z,8,3\n");

        // Sub-page alignment: 1 byte → log2 = 0 on macOS
        let mut out = String::new();
        Directive::bss_local("b", ByteSize::new(1), Align::of_bytes(1)).emit(&macos, &mut out);
        assert_eq!(out, ".zerofill __DATA,__bss,_b,1,0\n");
    }

    #[test]
    fn test_condcode_suffixes() {
        // x86 suffixes
        assert_eq!(CondCode::Eq.x86_suffix(), "e");
        assert_eq!(CondCode::Ne.x86_suffix(), "ne");
        assert_eq!(CondCode::Slt.x86_suffix(), "l");
        assert_eq!(CondCode::Sle.x86_suffix(), "le");
        assert_eq!(CondCode::Sgt.x86_suffix(), "g");
        assert_eq!(CondCode::Sge.x86_suffix(), "ge");
        assert_eq!(CondCode::Ult.x86_suffix(), "b");
        assert_eq!(CondCode::Ule.x86_suffix(), "be");
        assert_eq!(CondCode::Ugt.x86_suffix(), "a");
        assert_eq!(CondCode::Uge.x86_suffix(), "ae");
        assert_eq!(CondCode::Np.x86_suffix(), "np");
        assert_eq!(CondCode::P.x86_suffix(), "p");

        // Display
        assert_eq!(format!("{}", CondCode::Np), "np");
        assert_eq!(format!("{}", CondCode::P), "p");
    }
}
