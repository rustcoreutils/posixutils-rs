//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Platform-specific calling-convention classification for function parameters
// and return values: the contract between the frontend (linearizer) and the
// backend (code generator).
//
// - System V AMD64 (x86-64 Linux/BSD/macOS)
// - Microsoft x64 (x86-64, `__attribute__((ms_abi))`)
// - AAPCS64 (AArch64 Linux/macOS)
//

// Crate-visible rather than `pub`: the aarch64 backend reaches this module's
// layout helpers by path, so it cannot be private like `sysv_amd64` beside it,
// but nothing outside the crate has any business with them. What leaves the
// crate is the `pub use` below.
pub(crate) mod aapcs64;
pub mod layout;
mod sysv_amd64;
mod win64;

pub use aapcs64::Aapcs64Abi;
pub use layout::{ArgLoc, ArgReg, CallLayout, RegPiece, RetLoc};
pub use sysv_amd64::{param_is_memory_class, sse_struct_regs, struct_param_classes, SysVAmd64Abi};
pub use win64::{Win64Abi, WIN64_POSITION_BYTES, WIN64_REG_POSITIONS, WIN64_SHADOW_BYTES};

use crate::target::{Arch, Target};
use crate::types::{TypeId, TypeKind, TypeTable};
use crate::units::{Align, Bits, ByteSize};

/// An object's byte count as the backends' frame arithmetic needs it.
///
/// Every frame quantity in both backends is an `i64`, so a size has to
/// become one before that arithmetic runs. Fifteen sites used to spell the
/// conversion `as i32`, when the arithmetic was 32 bits wide, which wraps:
/// 3000000000 came out as -1294967296, the `size.max(8)` that follows gave
/// the object an eight-byte slot, and the function's whole frame was
/// `subq $32, %rsp` with the array laid over it.
///
/// [`TypeTable::MAX_FRAME_BYTES`] is the bound, and
/// `Parser::check_stack_object_size` refuses a *declaration* that passes it.
/// This is the backstop for the objects that check cannot see, and each one is
/// reachable from C source:
///
/// - the `__sret` local a call to a function returning a large aggregate
///   allocates -- a by-value *return* type is not a declared object;
/// - a compound literal's anonymous local.
///
/// Reachable is why the message is the user's and carries no `internal error:`
/// prefix: a programmer can write either, and a bug report is not what either
/// one wants. A diagnostic and not `.expect()`, because an ICE is not a
/// diagnostic. No function in `arch/` or `abi/` returns `Result`, so
/// [`crate::diag::error_args`] is the channel -- the same shape `FrameBase::of`
/// uses in both backends.
///
/// The placeholder is one eightbyte: non-zero, so the `& !(align - 1)`
/// roundings and the `while done < bytes` copy loops that consume it still
/// terminate, and small enough that nothing it feeds overflows in turn.
pub fn slot_bytes(bytes: ByteSize, pos: crate::diag::Position, what: &str) -> i64 {
    checked_slot_size(bytes, pos, what).to_i64()
}

/// [`slot_bytes`] kept as a size: `bytes` itself when a frame slot can hold
/// it, and otherwise the one-eightbyte placeholder, after the diagnostic.
pub fn checked_slot_size(bytes: ByteSize, pos: crate::diag::Position, what: &str) -> ByteSize {
    let max = ByteSize::new(TypeTable::MAX_FRAME_BYTES.unsigned_abs());
    if bytes <= max {
        return bytes;
    }
    crate::diag::error_args(
        pos,
        "size of {0} is {1} bytes, past the {2} bytes a stack frame slot can address",
        &[what, &bytes.to_string(), &max.to_string()],
    );
    ByteSize::new(8)
}

/// An alignment as the backends' frame arithmetic needs it: an `i32`. No
/// alignment c17 accepts is past 2^28, so one that does not fit is an
/// internal compiler error.
pub fn slot_align(align: Align) -> i32 {
    match i32::try_from(align.bytes()) {
        Ok(bytes) => bytes,
        Err(_) => panic!("internal compiler error: an alignment of {align} does not fit a frame"),
    }
}

// Register Classification

/// Classification of a single eightbyte (x86-64) or register slot.
///
/// Based on AMD64 ABI Section 3.2.3 classification classes.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default)]
pub enum RegClass {
    /// No data or padding (zero-sized type)
    #[default]
    NoClass,
    /// Integer or pointer type - uses GP register
    Integer,
    /// Floating-point type - uses SSE/FP register
    Sse,
    /// Must be passed on stack (too large, unaligned, or register exhausted)
    Memory,
}

impl RegClass {
    /// Merge two register classes according to AMD64-ABI 3.2.3p2 rules.
    ///
    /// The merging is used when determining the classification of struct
    /// fields that overlap the same eightbyte.
    pub fn merge(self, other: RegClass) -> RegClass {
        use RegClass::*;
        match (self, other) {
            // (a) If both classes are equal, this is the resulting class
            (a, b) if a == b => a,
            // (b) If one is NO_CLASS, the other is the result
            (NoClass, b) => b,
            (a, NoClass) => a,
            // (c) If one is MEMORY, the result is MEMORY
            (Memory, _) | (_, Memory) => Memory,
            // (d) If one is INTEGER, the result is INTEGER
            (Integer, _) | (_, Integer) => Integer,
            // (e) X87/X87UP/COMPLEX_X87 -> MEMORY (we don't support X87)
            // (f) Otherwise, SSE
            _ => Sse,
        }
    }
}

// Argument Classification

/// Base type for Homogeneous Floating-Point Aggregate (HFA) on AAPCS64.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum HfaBase {
    /// 16-bit half precision (`_Float16`).
    Float16,
    /// 32-bit float
    Float32,
    /// 64-bit double
    Float64,
    /// 128-bit IEEE binary128 (`long double` on aarch64/Linux).
    ///
    /// AAPCS64 treats a homogeneous aggregate of these like any other, one
    /// element per Q register -- so `long double _Complex` goes in q0/q1
    /// rather than indirectly, which is what gcc does.
    Float128,
    /// An eight-byte GNU vector: AAPCS64's 64-bit short vector, one D
    /// register. A Homogeneous Short-Vector Aggregate of these is passed as
    /// an HFA is, and is homogeneous only with other short vectors of its
    /// size -- never with a `double` of the same width.
    ShortVector64,
    /// A sixteen-byte GNU vector: AAPCS64's 128-bit short vector, one Q
    /// register.
    ShortVector128,
}

impl HfaBase {
    /// The size of one element.
    pub fn bytes(self) -> ByteSize {
        ByteSize::new(match self {
            HfaBase::Float16 => 2,
            HfaBase::Float32 => 4,
            HfaBase::Float64 | HfaBase::ShortVector64 => 8,
            HfaBase::Float128 | HfaBase::ShortVector128 => 16,
        })
    }
}

/// How an argument or return value should be passed.
///
/// This is the primary classification result used by the backend to
/// determine register/stack allocation.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ArgClass {
    /// Pass directly in register(s).
    /// For x86-64: classification per eightbyte determines GP vs SSE.
    /// For AArch64: simple scalars and small composites.
    Direct {
        /// Classification per eightbyte/slot (usually 1-2 elements)
        classes: Vec<RegClass>,
        /// The value's width
        size_bits: Bits,
    },
    /// The argument travels in memory rather than in registers.
    ///
    /// Used for large structs that don't fit in registers. On SysV amd64 the
    /// MEMORY class means the caller pushes the object *by value*, so the
    /// payload below is the object's own size.
    Indirect {
        /// Alignment requirement
        align: Align,
        /// The object's size: not a value width, since an object passed this
        /// way can be larger than any value is wide.
        size_bytes: ByteSize,
    },
    /// Homogeneous Floating-Point Aggregate (AAPCS64 specific).
    /// Struct with 1-4 identical float/double members passed in FP registers.
    Hfa {
        /// Base type (float or double)
        base: HfaBase,
        /// Number of elements (1-4)
        count: u8,
    },
    /// Extend small integer to register width.
    /// Used for char, short, etc.
    Extend {
        /// True for signed extension, false for zero extension
        signed: bool,
        /// The value's own width, before extension
        size_bits: Bits,
    },
    /// On the stack by value, in the next stacked-argument slot, whatever
    /// registers remain -- and with it every later argument that would have
    /// taken a general register, as when stage C.11 sets NGRN to 8. The V
    /// registers stay available.
    ///
    /// AAPCS64 only, and only for the carrier of a floating vector of four
    /// bytes or fewer ([`crate::types::TypeTable::vector_stack_carrier`]):
    /// gcc gives such a vector neither register class and lays it on the
    /// stack, like no C type.
    Stacked {
        /// The value's size.
        size_bytes: ByteSize,
    },
    /// x87 FPU return (long double returned in ST(0)).
    /// Only used for return values on x86-64.
    X87 {
        /// The value's width: 128 for `long double`, whose 80 bits are
        /// stored in a 128-bit slot
        size_bits: Bits,
    },
    /// Zero-sized type, ignored in parameter passing.
    Ignore,
}

impl ArgClass {
    /// For returns this means a hidden pointer. Size alone misses both
    /// large register returns (HFA, complex x87) and small memory returns.
    pub fn is_indirect(&self) -> bool {
        matches!(self, Self::Indirect { .. })
    }

    /// Whether an aggregate of this class travels in registers that the
    /// backend fills from, or spills to, the aggregate's memory: any all-SSE
    /// classification (two eightbytes, or one of sixteen), an HFA, or two
    /// eightbytes of any classes -- AAPCS64 C.10 and System V AMD64 3.2.3
    /// agree on the pair.
    ///
    /// The one statement both ends of a call read: the caller keeps such an
    /// argument's aggregate type, and the callee stores the registers into
    /// its parameter's local.
    pub fn is_register_aggregate(&self) -> bool {
        match self {
            ArgClass::Direct { classes, .. } => !classes.is_empty(),
            ArgClass::Hfa { .. } => true,
            _ => false,
        }
    }
}

// Calling Convention

/// The calling convention of a function type.
///
/// A property of the *type*, as gcc has it: a call through a pointer, a call
/// to a prototype and a definition are each classified by the convention of
/// the function type they name, and two function types that differ only in
/// convention are incompatible. `__attribute__((ms_abi))` sets it on an x86-64
/// target; `sysv_abi` names the x86-64 default, which is [`CallingConv::C`].
/// On aarch64 both attributes are ignored, as gcc ignores them there, so a
/// function type is never anything but `C`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default)]
pub enum CallingConv {
    /// The target's own convention: System V AMD64 or AAPCS64.
    #[default]
    C,
    /// The Microsoft x64 convention (`__attribute__((ms_abi))`).
    Win64,
}

impl CallingConv {
    /// The convention a call through `callee` uses: the function type's, or
    /// the pointed-to function type's for a call through a pointer.
    ///
    /// The one place a call site decides its convention. A callee of any other
    /// type -- an implicit declaration, a diagnosed expression -- is called
    /// with the target's own.
    pub fn of_callee(callee: TypeId, types: &TypeTable) -> CallingConv {
        types
            .callee_function_type(callee)
            .and_then(|func| types.fn_type(func))
            .map_or(CallingConv::C, |ft| ft.conv)
    }
}

// ABI Trait

/// Trait for platform-specific ABI classification.
///
/// Implementations provide the rules for classifying C types according
/// to the platform's calling convention.
pub trait Abi {
    /// Classify a parameter type.
    fn classify_param(&self, ty: TypeId, types: &TypeTable) -> ArgClass;

    /// Classify a return type.
    fn classify_return(&self, ty: TypeId, types: &TypeTable) -> ArgClass;

    /// What an `ArgClass::Indirect` *parameter* travels as.
    ///
    /// The class means "not in registers", and the two ABIs mean different
    /// things by it. System V AMD64 MEMORY class puts the argument's bytes in
    /// the outgoing argument area, so the callee's parameter is the caller's
    /// copy by construction. AAPCS64 stage B.4 instead passes a *pointer*,
    /// and the memory it points to must be a copy the caller made: the callee
    /// owns it and may write to it.
    fn indirect_param_is_reference(&self) -> bool;

    /// The type a GNU vector of type `vec` travels as under this
    /// convention: one whose own passing and returning are gcc's for the
    /// vector, so every path built for that type -- in the linearizer, both
    /// backends and `va_arg` -- serves the vector unchanged. Every vector
    /// has one: the declaration admits only a power-of-two lane count, so
    /// every size is a register width or travels as an aggregate.
    fn vector_carrier(&self, vec: TypeId, types: &TypeTable) -> TypeId;

    /// The type a GNU vector of type `vec` is *returned* as: its carrier
    /// ([`Self::vector_carrier`]), unless the convention returns it some
    /// other way than it passes it -- then the carrier of the vector it is
    /// widened to ([`Self::vector_return_widened`]), or a type of its own.
    fn vector_return_carrier(&self, vec: TypeId, types: &TypeTable) -> TypeId {
        match self.vector_return_widened(vec, types) {
            Some(widened) => self.vector_carrier(widened, types),
            None => self.vector_carrier(vec, types),
        }
    }

    /// The vector a GNU vector of type `vec` is converted to, lane by lane,
    /// to be returned as that vector's carrier; `None` where it is returned
    /// as its own bits.
    fn vector_return_widened(&self, _vec: TypeId, _types: &TypeTable) -> Option<TypeId> {
        None
    }
}

/// gcc's vector convention on System V AMD64 and AAPCS64, which agree:
///
/// - sixteen bytes in one SSE (V) register, as binary128 travels;
/// - eight bytes in one, as `double` travels -- integer lanes too;
/// - four bytes or fewer of integer lanes in a general register, as the
///   unsigned integer of that size travels;
/// - more than sixteen as an aggregate of that size: in memory, or by
///   reference, and returned through a hidden pointer.
///
/// Four bytes or fewer of floating lanes are where they part
/// ([`TypeTable::is_small_float_vector`]), so each convention answers for
/// those before it asks this.
pub(crate) fn native_vector_carrier(vec: TypeId, types: &TypeTable) -> TypeId {
    let bytes = types.byte_size(vec);
    match bytes.get() {
        17.. => types.vector_memory_carrier(vec),
        16 => types.float128_id,
        8 => types.double_id,
        _ => small_vector_bits(bytes, types),
    }
}

/// The unsigned integer a vector of `bytes`, four or fewer, travels as: a
/// lane count that is a power of two makes the width one, two or four.
pub(crate) fn small_vector_bits(bytes: ByteSize, types: &TypeTable) -> TypeId {
    types
        .unsigned_of_size(bytes.to_usize())
        .expect("a vector's size is a power of two")
}

// ABI Factory

/// Value-typed ABI dispatcher (zero heap allocation, `Copy`, static dispatch).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TargetAbi {
    SysVAmd64(SysVAmd64Abi),
    Win64(Win64Abi),
    Aapcs64(Aapcs64Abi),
}

impl TargetAbi {
    pub fn classify_param(&self, ty: TypeId, types: &TypeTable) -> ArgClass {
        match self {
            TargetAbi::SysVAmd64(a) => a.classify_param(ty, types),
            TargetAbi::Win64(a) => a.classify_param(ty, types),
            TargetAbi::Aapcs64(a) => a.classify_param(ty, types),
        }
    }

    pub fn classify_return(&self, ty: TypeId, types: &TypeTable) -> ArgClass {
        match self {
            TargetAbi::SysVAmd64(a) => a.classify_return(ty, types),
            TargetAbi::Win64(a) => a.classify_return(ty, types),
            TargetAbi::Aapcs64(a) => a.classify_return(ty, types),
        }
    }

    pub fn indirect_param_is_reference(&self) -> bool {
        match self {
            TargetAbi::SysVAmd64(a) => a.indirect_param_is_reference(),
            TargetAbi::Win64(a) => a.indirect_param_is_reference(),
            TargetAbi::Aapcs64(a) => a.indirect_param_is_reference(),
        }
    }

    pub fn vector_carrier(&self, vec: TypeId, types: &TypeTable) -> TypeId {
        match self {
            TargetAbi::SysVAmd64(a) => a.vector_carrier(vec, types),
            TargetAbi::Win64(a) => a.vector_carrier(vec, types),
            TargetAbi::Aapcs64(a) => a.vector_carrier(vec, types),
        }
    }

    pub fn vector_return_carrier(&self, vec: TypeId, types: &TypeTable) -> TypeId {
        match self {
            TargetAbi::SysVAmd64(a) => a.vector_return_carrier(vec, types),
            TargetAbi::Win64(a) => a.vector_return_carrier(vec, types),
            TargetAbi::Aapcs64(a) => a.vector_return_carrier(vec, types),
        }
    }

    pub fn vector_return_widened(&self, vec: TypeId, types: &TypeTable) -> Option<TypeId> {
        match self {
            TargetAbi::SysVAmd64(a) => a.vector_return_widened(vec, types),
            TargetAbi::Win64(a) => a.vector_return_widened(vec, types),
            TargetAbi::Aapcs64(a) => a.vector_return_widened(vec, types),
        }
    }
}

impl Abi for TargetAbi {
    fn classify_param(&self, ty: TypeId, types: &TypeTable) -> ArgClass {
        Self::classify_param(self, ty, types)
    }

    fn classify_return(&self, ty: TypeId, types: &TypeTable) -> ArgClass {
        Self::classify_return(self, ty, types)
    }

    fn indirect_param_is_reference(&self) -> bool {
        Self::indirect_param_is_reference(self)
    }

    fn vector_carrier(&self, vec: TypeId, types: &TypeTable) -> TypeId {
        Self::vector_carrier(self, vec, types)
    }

    fn vector_return_carrier(&self, vec: TypeId, types: &TypeTable) -> TypeId {
        Self::vector_return_carrier(self, vec, types)
    }

    fn vector_return_widened(&self, vec: TypeId, types: &TypeTable) -> Option<TypeId> {
        Self::vector_return_widened(self, vec, types)
    }
}

/// Get the appropriate ABI implementation for a target.
pub fn get_abi(target: &Target) -> TargetAbi {
    match target.arch {
        Arch::X86_64 => TargetAbi::SysVAmd64(SysVAmd64Abi::new()),
        Arch::Aarch64 => TargetAbi::Aapcs64(Aapcs64Abi::for_os(target.os)),
    }
}

/// The classifier for a function type's calling convention.
///
/// `Win64` exists only on x86-64: the parser records it nowhere else, and
/// the AAPCS64 classifier answers for any convention on aarch64.
pub fn get_abi_for_conv(conv: CallingConv, target: &Target) -> TargetAbi {
    match (conv, target.arch) {
        (CallingConv::Win64, Arch::X86_64) => TargetAbi::Win64(Win64Abi::new()),
        _ => get_abi(target),
    }
}

// Helper Functions

/// Check if a type is a struct or union.
fn is_aggregate(kind: TypeKind) -> bool {
    matches!(kind, TypeKind::Struct | TypeKind::Union)
}

/// Check if a type is a floating-point type.
///
/// `_Float16` belongs here for the same reason the others do: System V puts it
/// in an SSE register. Leaving it out sent every eightbyte holding one to the
/// default arm, which answers MEMORY, so `struct { _Float16 h; }` was returned
/// through a hidden pointer that nobody ever wrote -- it read back as zero.
/// A scalar `_Float16` fell to the size-based default and was classified
/// INTEGER, so the argument accounting charged it a general register while the
/// backend put it in an SSE one.
fn is_float(kind: TypeKind) -> bool {
    matches!(
        kind,
        TypeKind::Float
            | TypeKind::Double
            | TypeKind::LongDouble
            | TypeKind::Float16
            | TypeKind::Float128
    )
}

/// Check if a type is an integer type (including char, bool, enums).
/// Note: signedness is tracked via TypeModifiers::UNSIGNED, not separate TypeKind variants.
fn is_integer(kind: TypeKind) -> bool {
    matches!(
        kind,
        TypeKind::Char
            | TypeKind::Short
            | TypeKind::Int
            | TypeKind::Long
            | TypeKind::LongLong
            | TypeKind::Int128
            | TypeKind::Bool
            | TypeKind::Enum
    )
}

/// Check if a type is a pointer type.
fn is_pointer(kind: TypeKind) -> bool {
    kind == TypeKind::Pointer
}

/// Bytes of an object of size `total` that lie in the eightbyte starting at
/// `at` (at most eight, and zero past the end).
pub fn eightbyte_bytes(total: ByteSize, at: ByteSize) -> ByteSize {
    let eight = ByteSize::new(8);
    total
        .checked_sub(at)
        .map_or(ByteSize::ZERO, |rest| rest.min(eight))
}

/// How many SSE registers a complex argument occupies under System V AMD64.
///
/// - `float _Complex` is 8 bytes: one XMM holding both halves packed.
/// - `double _Complex` is 16 bytes: two XMMs.
/// - `long double _Complex` (`COMPLEX_X87`) and `_Float128 _Complex` (32 bytes)
///   travel in memory: zero SSE registers.
pub fn complex_sse_regs(types: &TypeTable, complex_typ: TypeId) -> usize {
    let base = types.complex_base(complex_typ);
    if types.is_integer(base) {
        return 0;
    }
    match types.kind(base) {
        TypeKind::LongDouble | TypeKind::Float128 => 0,
        _ if types.value_bits(complex_typ) <= Bits::new(64) => 1,
        _ => 2,
    }
}

/// Bytes this type occupies when passed in memory (System V MEMORY class or
/// `COMPLEX_X87`), or `None` when passed in registers.
pub fn memory_class_bytes(types: &TypeTable, typ: TypeId) -> Option<ByteSize> {
    if param_is_memory_class(typ, types)
        || (types.is_complex_float(typ) && complex_sse_regs(types, typ) == 0)
    {
        return Some(types.byte_size(typ));
    }
    None
}

/// Component [`crate::float::FpFormat`] and byte offset to the imaginary part
/// for a complex floating-point type on `target`.
pub fn complex_fp_info(
    types: &TypeTable,
    target: &Target,
    complex_typ: TypeId,
) -> (crate::float::FpFormat, i64) {
    use crate::float::FpFormat;
    let base = types.complex_base(complex_typ);
    match types.kind(base) {
        TypeKind::Float16 => (FpFormat::Binary16, 2),
        TypeKind::Float => (FpFormat::Binary32, 4),
        TypeKind::Double => (FpFormat::Binary64, 8),
        TypeKind::Float128 => (FpFormat::Binary128, 16),
        TypeKind::LongDouble => {
            if target.os == crate::target::Os::MacOS && target.arch == Arch::Aarch64 {
                (FpFormat::Binary64, 8)
            } else if target.arch == Arch::Aarch64 {
                (FpFormat::Binary128, 16)
            } else {
                (FpFormat::X87Extended, 16)
            }
        }
        _ => (FpFormat::Binary64, 8),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_eightbyte_bytes_stops_at_the_end_of_the_object() {
        let at =
            |total: u64, at: u64| eightbyte_bytes(ByteSize::new(total), ByteSize::new(at)).get();
        assert_eq!(at(16, 0), 8);
        assert_eq!(at(16, 8), 8);
        assert_eq!(at(12, 0), 8);
        assert_eq!(at(12, 8), 4);
        assert_eq!(at(13, 8), 5);
        assert_eq!(at(3, 0), 3);
        assert_eq!(at(12, 16), 0);
        assert_eq!(at(0, 0), 0);
        for total in 1..=64u64 {
            let sum: u64 = (0..8).map(|i| at(total, i * 8)).sum();
            assert_eq!(sum, total, "the eightbytes of {total} must cover it");
        }
    }

    #[test]
    fn test_regclass_merge() {
        use RegClass::*;
        // Same class returns that class
        assert_eq!(Integer.merge(Integer), Integer);
        assert_eq!(Sse.merge(Sse), Sse);

        // NoClass with anything returns the other
        assert_eq!(NoClass.merge(Integer), Integer);
        assert_eq!(Sse.merge(NoClass), Sse);

        // Memory dominates
        assert_eq!(Memory.merge(Integer), Memory);
        assert_eq!(Sse.merge(Memory), Memory);

        // Integer dominates over SSE
        assert_eq!(Integer.merge(Sse), Integer);
        assert_eq!(Sse.merge(Integer), Integer);
    }

    #[test]
    fn test_sysv_amd64_basic_types() {
        use crate::types::TypeTable;

        let types = TypeTable::new(&Target::host());
        let abi = SysVAmd64Abi::new();

        // Integer types -> INTEGER class
        let int_class = abi.classify_param(types.int_id, &types);
        assert!(
            matches!(int_class, ArgClass::Direct { classes, .. } if classes == vec![RegClass::Integer])
        );

        let long_class = abi.classify_param(types.long_id, &types);
        assert!(
            matches!(long_class, ArgClass::Direct { classes, .. } if classes == vec![RegClass::Integer])
        );

        // Pointer -> INTEGER class
        let ptr_id = types.pointer_to(types.int_id).unwrap();
        let ptr_class = abi.classify_param(ptr_id, &types);
        assert!(
            matches!(ptr_class, ArgClass::Direct { classes, .. } if classes == vec![RegClass::Integer])
        );

        // Float/double -> SSE class
        let float_class = abi.classify_param(types.float_id, &types);
        assert!(
            matches!(float_class, ArgClass::Direct { classes, .. } if classes == vec![RegClass::Sse])
        );

        let double_class = abi.classify_param(types.double_id, &types);
        assert!(
            matches!(double_class, ArgClass::Direct { classes, .. } if classes == vec![RegClass::Sse])
        );

        // Void -> Ignore
        let void_class = abi.classify_param(types.void_id, &types);
        assert!(matches!(void_class, ArgClass::Ignore));
    }

    /// Each complex type as psABI 3.2.3 classifies it for a parameter, which
    /// is what `va_arg` now reads it by. `_Float128 _Complex` is four
    /// eightbytes (SSE, SSEUP, SSE, SSEUP) that the post-merger cleanup makes
    /// MEMORY, as gcc passes it and as c17's own call lowering
    /// (`complex_sse_regs`) already did.
    #[test]
    fn test_sysv_amd64_complex_params() {
        use crate::types::TypeTable;

        let types = TypeTable::new(&Target::new(
            crate::target::Arch::X86_64,
            crate::target::Os::Linux,
        ));
        let abi = SysVAmd64Abi::new();
        let sse = |n| vec![RegClass::Sse; n];
        for (base, want) in [
            (types.float16_id, Some(sse(1))),
            (types.float_id, Some(sse(1))),
            (types.double_id, Some(sse(2))),
            (types.longdouble_id, None),
            (types.float128_id, None),
        ] {
            let got = abi.classify_param(types.make_complex(base).unwrap(), &types);
            match want {
                Some(classes) => assert!(
                    matches!(&got, ArgClass::Direct { classes: c, .. } if *c == classes),
                    "{base:?}: {got:?}"
                ),
                None => assert!(
                    got == ArgClass::Indirect {
                        align: Align::of_bytes(16),
                        size_bytes: ByteSize::new(32)
                    },
                    "{base:?}: {got:?}"
                ),
            }
        }
    }

    #[test]
    fn test_sysv_amd64_small_integers() {
        use crate::types::TypeTable;

        let types = TypeTable::new(&Target::host());
        let abi = SysVAmd64Abi::new();

        // char (8 bits) needs extension
        let char_class = abi.classify_param(types.char_id, &types);
        assert!(
            matches!(char_class, ArgClass::Extend { size_bits, .. } if size_bits == Bits::new(8))
        );

        // short (16 bits) needs extension
        let short_class = abi.classify_param(types.short_id, &types);
        assert!(matches!(
            short_class,
            ArgClass::Extend { size_bits, .. } if size_bits == Bits::new(16)
        ));
    }

    #[test]
    fn test_sysv_amd64_return_values() {
        use crate::types::TypeTable;

        let types = TypeTable::new(&Target::host());
        let abi = SysVAmd64Abi::new();

        // Integer return -> INTEGER
        let int_ret = abi.classify_return(types.int_id, &types);
        assert!(
            matches!(int_ret, ArgClass::Direct { classes, .. } if classes == vec![RegClass::Integer])
        );

        // Float return -> SSE
        let float_ret = abi.classify_return(types.float_id, &types);
        assert!(
            matches!(float_ret, ArgClass::Direct { classes, .. } if classes == vec![RegClass::Sse])
        );

        // Void return -> Ignore
        let void_ret = abi.classify_return(types.void_id, &types);
        assert!(matches!(void_ret, ArgClass::Ignore));
    }

    #[test]
    fn test_aapcs64_basic_types() {
        use crate::types::TypeTable;

        let types = TypeTable::new(&Target::host());
        let abi = Aapcs64Abi::new();

        // Integer types -> INTEGER class (in X registers)
        let int_class = abi.classify_param(types.int_id, &types);
        assert!(
            matches!(int_class, ArgClass::Direct { classes, .. } if classes == vec![RegClass::Integer])
        );

        // Float/double -> SSE class (in V registers)
        let float_class = abi.classify_param(types.float_id, &types);
        assert!(
            matches!(float_class, ArgClass::Direct { classes, .. } if classes == vec![RegClass::Sse])
        );

        let double_class = abi.classify_param(types.double_id, &types);
        assert!(
            matches!(double_class, ArgClass::Direct { classes, .. } if classes == vec![RegClass::Sse])
        );
    }

    #[test]
    fn test_get_abi_factory() {
        use crate::target::{Arch, Os, Target};

        // x86-64 should get SysV ABI (MEMORY class is by-value on stack, not by-ref)
        let x86_target = Target::new(Arch::X86_64, Os::Linux);
        let x86_abi = get_abi(&x86_target);
        assert!(!x86_abi.indirect_param_is_reference());

        // AArch64 Linux should get AAPCS64 (large aggregates passed by reference)
        let aarch64_target = Target::new(Arch::Aarch64, Os::Linux);
        let aarch64_abi = get_abi(&aarch64_target);
        assert!(aarch64_abi.indirect_param_is_reference());

        // AArch64 macOS also gets AAPCS64
        let darwin_target = Target::new(Arch::Aarch64, Os::MacOS);
        let darwin_abi = get_abi(&darwin_target);
        assert!(darwin_abi.indirect_param_is_reference());
    }

    /// The register aggregates: all-SSE, any two eightbytes, an HFA.
    #[test]
    fn test_is_register_aggregate() {
        use RegClass::*;
        let direct = |classes: Vec<RegClass>| ArgClass::Direct {
            classes,
            size_bits: Bits::new(128),
        };
        assert!(direct(vec![Sse]).is_register_aggregate());
        assert!(direct(vec![Sse, Sse]).is_register_aggregate());
        assert!(direct(vec![Integer, Integer]).is_register_aggregate());
        assert!(direct(vec![Integer, Sse]).is_register_aggregate());
        assert!(ArgClass::Hfa {
            base: HfaBase::Float32,
            count: 1
        }
        .is_register_aggregate());
        assert!(direct(vec![Integer]).is_register_aggregate());
        assert!(!direct(vec![]).is_register_aggregate());
        assert!(!ArgClass::Indirect {
            align: Align::of_bytes(8),
            size_bytes: ByteSize::new(16)
        }
        .is_register_aggregate());
        assert!(!ArgClass::Ignore.is_register_aggregate());
    }

    /// A vector travels as its carrier: sixteen bytes in one SSE (V)
    /// register, eight in one, small integer lanes in a general register,
    /// more than sixteen bytes in memory or by reference -- and a struct
    /// holding one is classified by it.
    #[test]
    fn test_vector_classification() {
        use crate::target::Os;
        use crate::types::{StructMember, TypeTable};
        for arch in [Arch::X86_64, Arch::Aarch64] {
            let target = Target::new(arch, Os::Linux);
            let mut types = TypeTable::new(&target);
            let v4si = types.vector_of(types.int_id, 4, None);
            let v2si = types.vector_of(types.int_id, 2, None);
            let v2hi = types.vector_of(types.short_id, 2, None);
            let v8si = types.vector_of(types.int_id, 8, None);
            let v1sf = types.vector_of(types.float_id, 1, None);
            let abi = get_abi(&target);
            assert_eq!(abi.vector_carrier(v4si, &types), types.float128_id);
            assert_eq!(abi.vector_carrier(v2si, &types), types.double_id);
            assert_eq!(abi.vector_carrier(v2hi, &types), types.uint_id);
            // A one-lane floating vector: in memory on System V, as a struct
            // holding it; on the stack on AAPCS64, as a type of its own.
            let v1df = types.vector_of(types.double_id, 1, None);
            match arch {
                Arch::X86_64 => {
                    let wrapper = types.vector_wrapper_carrier(v1sf).unwrap();
                    assert_eq!(abi.vector_carrier(v1sf, &types), wrapper);
                    assert!(matches!(
                        abi.classify_param(v1sf, &types),
                        ArgClass::Indirect { .. }
                    ));
                    assert!(matches!(
                        abi.classify_return(v1df, &types),
                        ArgClass::Indirect { .. }
                    ));
                }
                Arch::Aarch64 => {
                    let stacked = types.vector_stack_carrier(v1sf);
                    assert_eq!(abi.vector_carrier(v1sf, &types), stacked);
                    assert_eq!(abi.vector_carrier(v1df, &types), types.double_id);
                }
            }
            let carrier = types.vector_memory_carrier(v8si);
            assert_eq!(abi.vector_carrier(v8si, &types), carrier);
            assert_eq!(types.byte_size(carrier), ByteSize::new(32));
            assert_eq!(types.align(carrier), types.align(v8si));
            // A written alignment, raised or lowered, moves no argument: gcc
            // passes the main variant.
            for align in [16, 64] {
                let written = types.vector_of(types.int_id, 8, Some(align));
                assert_eq!(types.align(written), Align::of_bytes(u64::from(align)));
                assert_eq!(abi.vector_carrier(written, &types), carrier);
                let one = types.vector_of(types.float_id, 1, Some(align));
                assert_eq!(
                    abi.vector_carrier(one, &types),
                    abi.vector_carrier(v1sf, &types)
                );
            }
            // Classified as the carrier is, and in agreement with it.
            for v in [v4si, v2si, v2hi, v8si] {
                let c = abi.vector_carrier(v, &types);
                assert_eq!(abi.classify_param(v, &types), abi.classify_param(c, &types));
                assert_eq!(
                    abi.classify_return(v, &types),
                    abi.classify_return(c, &types)
                );
            }
            // A struct holding one sixteen-byte vector is one register.
            let member = StructMember {
                name: crate::strings::StringId::EMPTY,
                typ: v4si,
                offset: crate::units::ByteSize::ZERO,
                bitfield: None,
                align: crate::types::MemberAlign::NATURAL,
            };
            let s = types.intern_struct(crate::types::RecordDef {
                tag: None,
                members: vec![member],
                size: crate::units::ByteSize::new(16),
                align: crate::units::Align::of_bytes(16),
                member_align: crate::units::Align::of_bytes(16),
                user_align: None,
                is_complete: true,
                transparent: false,
                reverse_order: false,
            });
            let class = abi.classify_param(s, &types);
            match arch {
                Arch::X86_64 => assert_eq!(
                    class,
                    ArgClass::Direct {
                        classes: vec![RegClass::Sse],
                        size_bits: Bits::new(128)
                    }
                ),
                Arch::Aarch64 => assert_eq!(
                    class,
                    ArgClass::Hfa {
                        base: HfaBase::ShortVector128,
                        count: 1
                    }
                ),
            }
        }
    }

    /// Darwin's compiler is clang, which passes an integer vector of four
    /// bytes or fewer in a general register as gcc does -- but as `i32`
    /// whatever its size, where gcc uses its own size -- and returns it in
    /// V0: one lane in its low bits, several widened to fill eight bytes.
    /// Linux keeps gcc's general register both ways.
    #[test]
    fn test_darwin_small_integer_vector_return() {
        use crate::target::Os;
        use crate::types::TypeTable;
        for os in [Os::Linux, Os::MacOS] {
            let target = Target::new(Arch::Aarch64, os);
            let mut types = TypeTable::new(&target);
            let v2hi = types.vector_of(types.short_id, 2, None);
            let v2qi = types.vector_of(types.char_id, 2, None);
            let v4qi = types.vector_of(types.uchar_id, 4, None);
            let v1si = types.vector_of(types.int_id, 1, None);
            let v1qi = types.vector_of(types.char_id, 1, None);
            let v2si = types.vector_of(types.int_id, 2, None);
            let abi = get_abi(&target);
            for v in [v2hi, v2qi, v4qi, v1si, v1qi] {
                let param = abi.vector_carrier(v, &types);
                assert!(types.is_integer(param), "{os:?}: passed in a GPR");
                // clang's `i32`, whatever the vector's size; gcc's integer
                // of its own size.
                let want = match os {
                    Os::MacOS => types.uint_id,
                    _ => types
                        .unsigned_of_size(types.byte_size(v).to_usize())
                        .unwrap(),
                };
                assert_eq!(param, want, "{os:?}");
                let ret = abi.vector_return_carrier(v, &types);
                assert_eq!(types.is_float(ret), os == Os::MacOS, "{os:?}");
                assert_eq!(
                    abi.classify_return(v, &types),
                    abi.classify_return(ret, &types)
                );
            }
            let widened = |v| abi.vector_return_widened(v, &types);
            if os == Os::MacOS {
                for (v, lane_bytes) in [(v2hi, 4), (v2qi, 4), (v4qi, 2)] {
                    let w = widened(v).expect("widened");
                    let (lane, count) = types.vector_lanes(w).unwrap();
                    assert_eq!(count, types.vector_lanes(v).unwrap().1);
                    assert_eq!(types.byte_size(lane), ByteSize::new(lane_bytes));
                    assert_eq!(abi.vector_return_carrier(v, &types), types.double_id);
                }
                assert_eq!(widened(v1si), None);
                assert_eq!(abi.vector_return_carrier(v1qi, &types), types.float_id);
            } else {
                assert_eq!(widened(v2hi), None);
            }
            assert_eq!(widened(v2si), None);
            assert_eq!(abi.vector_return_carrier(v2si, &types), types.double_id);
        }
    }

    /// A floating vector of four bytes or fewer, by each compiler's rule:
    /// gcc's AAPCS64 stacks it and returns it in W0, clang on Darwin passes
    /// it in a general register and returns it in V0, and gcc's System V
    /// carries `v2hf` in XMM0 -- the one-lane shapes go in memory there.
    #[test]
    fn test_small_float_vector_classification() {
        use crate::target::Os;
        use crate::types::TypeTable;
        for (arch, os) in [
            (Arch::Aarch64, Os::Linux),
            (Arch::Aarch64, Os::MacOS),
            (Arch::X86_64, Os::Linux),
        ] {
            let target = Target::new(arch, os);
            let mut types = TypeTable::new(&target);
            let v1sf = types.vector_of(types.float_id, 1, None);
            let v2hf = types.vector_of(types.float16_id, 2, None);
            let v1hf = types.vector_of(types.float16_id, 1, None);
            let abi = get_abi(&target);
            for v in [v1sf, v2hf, v1hf] {
                assert!(types.is_small_float_vector(v));
                let bytes = types.byte_size(v);
                let param = abi.vector_carrier(v, &types);
                let ret = abi.vector_return_carrier(v, &types);
                match (arch, os) {
                    (Arch::Aarch64, Os::Linux) => {
                        assert_eq!(param, types.vector_stack_carrier(v));
                        assert!(types.is_vector_stack_carrier(param));
                        assert_eq!(
                            abi.classify_param(v, &types),
                            ArgClass::Stacked { size_bytes: bytes }
                        );
                        assert_eq!(Some(ret), types.unsigned_of_size(bytes.to_usize()));
                    }
                    (Arch::Aarch64, _) => {
                        assert_eq!(param, types.uint_id);
                        let want = if bytes == ByteSize::new(2) {
                            types.float16_id
                        } else {
                            types.float_id
                        };
                        assert_eq!(ret, want);
                    }
                    _ => {
                        if v == v2hf {
                            assert_eq!(param, types.float_id);
                            assert_eq!(ret, types.float_id);
                        } else {
                            assert_eq!(Some(param), types.vector_wrapper_carrier(v));
                            assert!(matches!(
                                abi.classify_param(v, &types),
                                ArgClass::Indirect { .. }
                            ));
                        }
                    }
                }
                assert_eq!(
                    abi.classify_return(v, &types),
                    abi.classify_return(ret, &types)
                );
            }
            // An integer vector that small is untouched by any of it.
            let v2hi = types.vector_of(types.short_id, 2, None);
            assert!(!types.is_small_float_vector(v2hi));
            assert_eq!(abi.vector_carrier(v2hi, &types), types.uint_id);
        }
    }

    /// Win64 passes a vector by its size: a general register up to eight
    /// bytes, by reference at sixteen -- returned in XMM0, as `__int128` is.
    #[test]
    fn test_win64_vector_classification() {
        use crate::types::TypeTable;
        let target = Target::new(Arch::X86_64, crate::target::Os::Linux);
        let mut types = TypeTable::new(&target);
        let v4si = types.vector_of(types.int_id, 4, None);
        let v2sf = types.vector_of(types.float_id, 2, None);
        let abi = get_abi_for_conv(CallingConv::Win64, &target);
        assert_eq!(abi.vector_carrier(v4si, &types), types.int128_id);
        assert_eq!(abi.vector_carrier(v2sf, &types), types.ulong_id);
        assert_eq!(
            abi.classify_return(v4si, &types),
            ArgClass::Direct {
                classes: vec![RegClass::Sse],
                size_bits: Bits::new(128)
            }
        );
        // gcc passes a one-lane floating vector by reference whatever its
        // size, and returns it by its size: RAX up to eight bytes, the
        // hidden pointer at sixteen.
        let integer = |bits| ArgClass::Direct {
            classes: vec![RegClass::Integer],
            size_bits: Bits::new(bits),
        };
        for (lane, bits) in [
            (types.float16_id, 16),
            (types.float_id, 32),
            (types.double_id, 64),
            (types.float128_id, 128),
        ] {
            let v = types.vector_of(lane, 1, None);
            let bytes = Bits::new(bits).byte_size().unwrap();
            let by_reference = ArgClass::Indirect {
                align: Align::of_bytes(bytes.get()),
                size_bytes: bytes,
            };
            assert_eq!(abi.classify_param(v, &types), by_reference, "{bits}");
            let ret = abi.classify_return(v, &types);
            match types.unsigned_of_size(bytes.to_usize()) {
                Some(bits_of) => {
                    assert_eq!(ret, abi.classify_return(bits_of, &types), "{bits}");
                }
                None => assert_eq!(ret, by_reference),
            }
        }
        // Several floating lanes, or integer ones, travel by value.
        let v2hf = types.vector_of(types.float16_id, 2, None);
        let v1si = types.vector_of(types.int_id, 1, None);
        for v in [v2hf, v1si] {
            assert_eq!(abi.classify_param(v, &types), integer(32));
            assert_eq!(abi.classify_return(v, &types), integer(32));
        }
    }
}
