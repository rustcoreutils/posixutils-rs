//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Compositional type model with interning for efficient comparison.
//

use crate::abi::CallingConv;
use crate::float::{ComplexRoutineFormat, FpFormat};
use crate::strings::{StringId, StringTable as IdentTable};
use crate::target::{Arch, CharSignedness, IntType, Target};
use crate::units::{Align, Bits, ByteSize, ElemCount};
use std::collections::HashMap;
use std::fmt;

// Type ID - Unique identifier for interned types

/// A unique identifier for an interned type (like IdentTable for strings)
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default)]
pub struct TypeId(pub u32);

impl TypeId {
    /// Invalid/uninitialized type ID
    pub const INVALID: TypeId = TypeId(u32::MAX);

    /// Check if this is a valid type ID
    #[cfg(test)]
    pub fn is_valid(&self) -> bool {
        self.0 != u32::MAX
    }
}

// Composite Type Components

/// A struct/union member
#[derive(Debug, Clone, PartialEq)]
pub struct StructMember {
    /// Member name (StringId::EMPTY for unnamed bitfields)
    pub name: StringId,
    /// Member type (interned TypeId)
    pub typ: TypeId,
    /// Byte offset within struct (0 for unions, offset of storage unit for bitfields)
    pub offset: ByteSize,
    /// For a bit-field: bit offset within its access span (0 = LSB)
    pub bit_offset: Option<u32>,
    /// For bitfields: bit width
    pub bit_width: Option<u32>,
    /// For a bit-field: how many bytes of the **access span** beginning at
    /// `offset` the field is read and written through. The field occupies bits
    /// `[bit_offset, bit_offset + bit_width)` of that span, and two invariants
    /// hold: `bit_offset + bit_width <= access_bytes * 8`, and
    /// `offset + access_bytes <= sizeof(the enclosing aggregate)`.
    ///
    /// Unpacked, the span is the naturally-aligned `sizeof(T)` window the field
    /// provably sits inside and `offset` is that window's base. Packed, it is
    /// exactly the bytes the field's own bits touch, `offset` is the first of
    /// them and `bit_offset < 8` -- a span that need not be a power of two, and
    /// need not be aligned. The name was `storage_unit_size`, which was only
    /// ever true of the unpacked case.
    pub access_bytes: Option<u32>,
    /// What the member's own declaration says about its alignment. See
    /// [`TypeTable::member_alignment`] for how it combines with the type's.
    pub align: MemberAlign,
}

/// What a member's declaration says about its alignment, apart from what its
/// type says.
///
/// Both halves are written on the member -- in its specifiers, which give them
/// to every declarator of the declaration, or after one declarator, which
/// gives them to that one -- and a struct-level `packed` is `packed` on every
/// member, which is how gcc defines it.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct MemberAlign {
    /// `_Alignas(n)` or `__attribute__((aligned(n)))`: raises the member's
    /// alignment, and never lowers it.
    pub written: Option<u32>,
    /// `__attribute__((packed))`: drops the alignment the member's type
    /// demands to one byte, and packs a bit-field to the bit.
    pub packed: bool,
}

impl MemberAlign {
    /// No alignment written and not packed: the type's own alignment.
    pub const NATURAL: MemberAlign = MemberAlign {
        written: None,
        packed: false,
    };

    /// Both declarations' alignments at once: the larger written alignment,
    /// and packed if either is.
    pub fn merge(self, other: MemberAlign) -> MemberAlign {
        MemberAlign {
            written: self.written.max(other.written),
            packed: self.packed || other.packed,
        }
    }
}

/// Where a bit-field lies: the access span its bits are read and written
/// through, and the bits within it. See [`StructMember::access_bytes`] for
/// the span's contract.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Bitfield {
    /// Byte offset of the access span from the base of the object.
    pub offset: ByteSize,
    /// The field's first bit within the span.
    pub bit_offset: u32,
    /// The field's width in bits.
    pub bit_width: u32,
    /// The span's length in bytes.
    pub access_bytes: u32,
}

impl Bitfield {
    /// The placement the three member fields describe, when they describe
    /// one: a bit-field of non-zero width.
    pub fn from_parts(
        offset: ByteSize,
        bit_offset: Option<u32>,
        bit_width: Option<u32>,
        access_bytes: Option<u32>,
    ) -> Option<Bitfield> {
        Some(Bitfield {
            offset,
            bit_offset: bit_offset?,
            bit_width: bit_width.filter(|&w| w > 0)?,
            access_bytes: access_bytes?,
        })
    }

    /// The bytes the field's own bits occupy, from the object's base --
    /// narrower than the access span, which covers bytes other members own:
    /// what decides whether two initializers describe overlapping storage.
    pub fn own_bytes(&self) -> std::ops::Range<u64> {
        own_bit_bytes(self.offset, self.bit_offset, self.bit_width)
    }
}

/// An alignment counted in bits, as struct layout measures offsets.
fn align_bits(align: Align) -> u128 {
    u128::from(align.bytes()) * 8
}

/// The size of an array of `count` elements of `elem` bytes each.
///
/// Every array type is refused past [`TypeTable::max_object_bytes`] before it
/// is made, so a size that overflows a `u64` is an internal compiler error.
fn array_bytes(elem: ByteSize, count: ElemCount) -> ByteSize {
    match elem.checked_mul(count.get()) {
        Some(size) => size,
        None => panic!(
            "internal compiler error: an array of {count} elements of {elem} bytes each \
             is larger than any object"
        ),
    }
}

/// The bytes bits `[bit_offset, bit_offset + bit_width)` of the span at
/// `offset` occupy: at least one, so that a zero-width field still names a
/// place.
pub fn own_bit_bytes(offset: ByteSize, bit_offset: u32, bit_width: u32) -> std::ops::Range<u64> {
    let offset = offset.get();
    let start = offset + u64::from(bit_offset / 8);
    let end = offset + u64::from((bit_offset + bit_width).div_ceil(8));
    start..end.max(start + 1)
}

impl StructMember {
    /// This member's placement, if it is a bit-field of non-zero width.
    pub fn bitfield(&self) -> Option<Bitfield> {
        Bitfield::from_parts(
            self.offset,
            self.bit_offset,
            self.bit_width,
            self.access_bytes,
        )
    }

    /// Does an initializer reach this member?
    ///
    /// Everything but an unnamed bit-field, which is padding rather than a
    /// member (C17 6.7.2.1p12) and is skipped by positional initialization
    /// (6.7.9p9). An anonymous structure or union *is* reached: it is the
    /// member its own members live in (6.7.2.1p13).
    pub fn is_initializable(&self) -> bool {
        !self.is_unnamed_bitfield()
    }

    /// An unnamed bit-field, zero-width or not: padding that lays out the
    /// members around it (C17 6.7.2.1p12).
    pub fn is_unnamed_bitfield(&self) -> bool {
        self.name == StringId::EMPTY && self.bit_width.is_some()
    }
}

/// Information about a struct/union member lookup
#[derive(Debug, Clone, Copy)]
pub struct MemberInfo {
    /// Byte offset within struct
    pub offset: ByteSize,
    /// Member type (interned TypeId)
    pub typ: TypeId,
    /// For a bit-field: bit offset within the access span
    pub bit_offset: Option<u32>,
    /// For a bit-field: bit width
    pub bit_width: Option<u32>,
    /// For a bit-field: the access span in bytes. See [`StructMember`] for the
    /// contract -- it is not always a storage unit, and not always a power of
    /// two.
    pub access_bytes: Option<u32>,
    /// The qualifiers of the anonymous structures and unions the lookup
    /// passed through to reach the member, as [`Type::MEMBER_QUALIFIERS`]
    /// selects them.
    ///
    /// `struct { volatile struct { int a; }; } s;` makes `s.a` a member of a
    /// volatile object (C17 6.7.2.1p13 makes it a member of `s`, and it lives
    /// inside the anonymous one), so `s.a` is volatile although neither `s`
    /// nor `a` was declared so. `typ` is still the declared type; apply these
    /// through [`TypeTable::subobject_type`].
    pub quals: TypeModifiers,
}

impl MemberInfo {
    /// This member's placement, if it is a bit-field of non-zero width.
    pub fn bitfield(&self) -> Option<Bitfield> {
        Bitfield::from_parts(
            self.offset,
            self.bit_offset,
            self.bit_width,
            self.access_bytes,
        )
    }

    /// A stand-in for a member lookup that failed, occupying the whole object
    /// at offset 0 with type `typ`.
    ///
    /// Only reachable once the parser has already reported the unknown
    /// member, so what it answers never reaches an object file; it exists so
    /// the linearizer can keep walking rather than panic.
    pub fn standing_in(typ: TypeId) -> MemberInfo {
        MemberInfo {
            offset: ByteSize::ZERO,
            typ,
            bit_offset: None,
            bit_width: None,
            access_bytes: None,
            quals: TypeModifiers::empty(),
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct EnumConstant {
    /// Constant name (interned StringId)
    pub name: StringId,
    /// Constant value.
    ///
    /// Held at 128 bits so nothing wraps on the way in: an enumerator may
    /// need `unsigned long`, whose upper half does not fit a signed 64-bit
    /// slot, and truncating here is the defect this width exists to prevent.
    pub value: i128,
}

/// Composite type definition (struct, union, or enum)
#[derive(Debug, Clone, PartialEq)]
pub struct CompositeType {
    /// Tag name (e.g., "point" in "struct point") - None for anonymous
    pub tag: Option<StringId>,
    /// Members for struct/union
    pub members: Vec<StructMember>,
    /// Constants for enum
    pub enum_constants: Vec<EnumConstant>,
    /// Total size in bytes
    pub size: ByteSize,
    /// Alignment requirement in bytes
    pub align: Align,
    /// The alignment the **members** require, before a struct-level
    /// `__attribute__((aligned(N)))` raises `align` above it.
    ///
    /// Not "natural alignment": `natural_align()` answers `align` for a
    /// composite and so cannot tell an over-aligned struct from a naturally
    /// aligned one. This can, and AAPCS64 needs it -- that ABI derives an
    /// argument's alignment from the members and ignores the type's own
    /// attribute, so passing a 32-byte-aligned struct must not pad the
    /// argument area to 32.
    ///
    /// Recorded rather than recomputed because `__attribute__((packed))` is
    /// consumed at parse time as a pack cap and never stored: walking the
    /// members of a packed struct would answer 16 where the truth is 1.
    /// `compute_struct_layout` already returns exactly this number.
    pub member_align: Align,
    /// Alignment explicitly written on the struct/union definition via
    /// `__attribute__((aligned(N)))`, if any (used by `_Alignof` to distinguish
    /// user-requested over-alignment from unwritten vector alignment).
    pub user_align: Option<u32>,
    /// False for forward declarations
    pub is_complete: bool,
    /// `__attribute__((transparent_union))`: an argument matching **any**
    /// member's type may be passed to a parameter of this union, and the
    /// union is passed as its first member would be. Unions only; gcc's
    /// attribute governs calls, so assignment and `return` stay strict.
    pub transparent: bool,
    /// Whether this struct or union stores its scalars in the reverse of the
    /// target's byte order (gcc's `scalar_storage_order`). The member types
    /// say it for the scalars themselves; this says it of the aggregate, which
    /// a member gcc does not reverse -- a pointer -- still answers to: an
    /// address constant cannot initialize one statically.
    pub reverse_order: bool,
    /// Which definition a tagless struct, union or enum came from; `None` for
    /// a tagged or synthesized one.
    ///
    /// C17 6.7.2.3p5: each struct-or-union specifier with a member list
    /// declares a *distinct* type, so two tagless definitions with the same
    /// members are still two incompatible types. With nothing but the members
    /// to compare, `struct { long a, b; } x; struct { long a, b; } y; x = y;`
    /// was accepted, where gcc rejects it. A qualified variant of the type
    /// clones the composite, and so keeps the identity.
    pub anon_id: Option<u32>,
    /// For a tagged struct, union or enum: the tag's own `TypeId`, the type
    /// its first declaration created and its definition completes in place.
    ///
    /// The type's identity, carried by every copy of the composite. A
    /// qualified reference -- `const enum E`, `volatile struct S` -- is a
    /// separate `TypeId` holding a clone of this composite, and so is the
    /// `Type` a typedef name or `typeof` hands a declaration; each says which
    /// tag it is through this, never through its tag's *name*, which an
    /// inner scope may have given to a different type. [`TypeTable::intern`]
    /// records every copy of an incomplete tag, and the definition completes
    /// the copies with the tag: a `typedef const enum E CE;` ahead of the
    /// list has the enum's size and signedness, and a `const enum E *`
    /// parameter declared before it is the same type as one declared after.
    /// Set by `intern`; `None` for a tagless composite, whose identity is
    /// [`Self::anon_id`].
    pub tag_type: Option<TypeId>,
}

impl CompositeType {
    /// Create a new empty composite type (forward declaration)
    pub fn incomplete(tag: Option<StringId>) -> Self {
        Self {
            tag,
            members: Vec::new(),
            enum_constants: Vec::new(),
            size: ByteSize::ZERO,
            align: Align::ONE,
            member_align: Align::ONE,
            user_align: None,
            is_complete: false,
            transparent: false,
            reverse_order: false,
            anon_id: None,
            tag_type: None,
        }
    }

    // NOTE: compute_struct_layout and compute_union_layout have been moved to TypeTable
    // since they require access to member type sizes via TypeId lookup.
}

// Type Modifiers

bitflags::bitflags! {
    /// Type modifiers (storage class, qualifiers, signedness)
    #[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
    pub struct TypeModifiers: u32 {
        // Storage class specifiers
        const STATIC   = 1 << 0;
        const EXTERN   = 1 << 1;
        const REGISTER = 1 << 2;
        const AUTO     = 1 << 3;
        const TYPEDEF  = 1 << 13;  // Not a storage class semantically, but syntactically

        // Type qualifiers
        const CONST    = 1 << 4;
        const VOLATILE = 1 << 5;
        const RESTRICT = 1 << 6;

        // Signedness
        const SIGNED   = 1 << 7;
        const UNSIGNED = 1 << 8;

        // Size modifiers
        const SHORT    = 1 << 9;
        const LONG     = 1 << 10;
        const LONGLONG = 1 << 11;

        // Inline
        const INLINE   = 1 << 12;

        // Function specifier: noreturn (_Noreturn keyword, C11)
        const NORETURN = 1 << 14;

        // C11 atomic type qualifier
        const ATOMIC = 1 << 16;

        // C11 thread-local storage specifier
        const THREAD_LOCAL = 1 << 17;

        // `__builtin_ms_va_list`: a `char *` that `__builtin_va_arg` walks
        // by the Microsoft x64 convention. gcc makes it a variant of `char *`
        // -- assignable to and from one without a diagnostic -- that is
        // still the one pointer `va_arg` walks as a list, and this bit is
        // that variant.
        const MS_VA_LIST = 1 << 19;

        // The result of a vector comparison. gcc makes it "opaque": the
        // signed integer vector of its shape to everything but assignment,
        // where any vector of integer lanes of that shape takes it -- so
        // `unsigned_v = a < b` is valid where `unsigned_v = signed_v` is not.
        const VECTOR_MASK = 1 << 20;

        // A scalar stored in the byte order opposite to the target's: a
        // member, or an element of an array member, of a struct or union
        // whose `scalar_storage_order` differs from the target's. Every load
        // of such an object swaps its bytes after reading them and every
        // store swaps them before writing (see `Linearizer::emit`). Not part
        // of what makes two types compatible, and dropped by lvalue
        // conversion: only an *object* is stored in an order, never a value.
        const REVERSE_ORDER = 1 << 21;

        // gcc's x86-64 named address spaces (ISO/IEC TR 18037): an object
        // of a type so qualified is reached through the `%fs` or `%gs`
        // segment, and a pointer to one is an offset from the segment's
        // base. Qualifiers like the others -- they make pointees differ and
        // travel to members -- but each space is disjoint from the generic
        // one; see `AddressSpace`.
        const SEG_FS = 1 << 22;
        const SEG_GS = 1 << 23;

        // One of gcc's AdvSIMD builtin vector types on aarch64, such as
        // `__Float32x4_t`: laid out and operated on as the GNU vector of its
        // lanes, but a distinct type -- gcc calls `__Float32x4_t` and
        // `float __attribute__((vector_size(16)))` incompatible, so a pointer
        // to one does not convert to a pointer to the other, while a value
        // converts as between any two vectors of the same lanes (see
        // `TypeTable::advsimd_vector`).
        const ADVSIMD = 1 << 24;
    }
}

/// The address space an object is in: the generic one, or one of gcc's
/// x86-64 named spaces, which an access reaches through a segment register.
/// Every pair of distinct spaces is disjoint, as gcc has them: no pointer
/// converts from one to another without a cast.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum AddressSpace {
    #[default]
    Generic,
    SegFs,
    SegGs,
}

impl AddressSpace {
    /// The space the qualifiers `mods` name. Both segments at once is an
    /// error the parser reports; `%gs` is then taken.
    pub fn of(mods: TypeModifiers) -> Self {
        if mods.contains(TypeModifiers::SEG_GS) {
            AddressSpace::SegGs
        } else if mods.contains(TypeModifiers::SEG_FS) {
            AddressSpace::SegFs
        } else {
            AddressSpace::Generic
        }
    }

    /// The qualifier keyword, as gcc names the space in diagnostics.
    pub fn keyword(self) -> Option<&'static str> {
        match self {
            AddressSpace::Generic => None,
            AddressSpace::SegFs => Some("__seg_fs"),
            AddressSpace::SegGs => Some("__seg_gs"),
        }
    }

    /// gcc's name for the space in a cast warning: `'__seg_gs'`, or
    /// `generic`.
    pub fn quoted(self) -> String {
        match self.keyword() {
            Some(k) => format!("'{k}'"),
            None => "generic".to_string(),
        }
    }
}

// Type Kinds

/// Basic type kinds for C99 types
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum TypeKind {
    // Basic types
    Void,
    Bool,
    Char,
    Short,
    Int,
    Long,
    LongLong,
    /// __int128 / __uint128_t - 128-bit integer (GCC/Clang extension)
    Int128,
    Float,
    Double,
    LongDouble,
    /// _Float16 - IEEE 754 binary16 (half precision)
    /// TS 18661-3 / C23 interchange type
    Float16,
    /// __float128 / _Float128 - IEEE 754 binary128 (quad precision).
    ///
    /// Distinct from `LongDouble` even where the two share a format: on
    /// aarch64 Linux `long double` *is* binary128, but on x86-64 it is the
    /// x87 80-bit format and binary128 is a separate type with its own ABI.
    /// Keeping them apart is what lets one lowering serve both.
    Float128,

    // Derived types
    Pointer,
    Array,
    Function,
    /// C99 `_Complex` type (real or GNU integer base type stored in `base`).
    Complex,
    /// GNU `vector_size` / AdvSIMD vector type (element type in `base`,
    /// lane count in `extent`).
    Vector,

    // Composite types (for future expansion)
    Struct,
    Union,
    Enum,

    // Compiler builtin types
    /// __builtin_va_list - platform-specific variadic argument list type
    /// x86-64: 24-byte struct (1 element array of struct with 4 fields)
    /// aarch64-linux: 32-byte struct
    /// aarch64-macos: char* (8 bytes, same as pointer)
    VaList,
}

impl fmt::Display for TypeKind {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            TypeKind::Void => write!(f, "void"),
            TypeKind::Bool => write!(f, "_Bool"),
            TypeKind::Char => write!(f, "char"),
            TypeKind::Short => write!(f, "short"),
            TypeKind::Int => write!(f, "int"),
            TypeKind::Long => write!(f, "long"),
            TypeKind::LongLong => write!(f, "long long"),
            TypeKind::Int128 => write!(f, "__int128"),
            TypeKind::Float => write!(f, "float"),
            TypeKind::Double => write!(f, "double"),
            TypeKind::LongDouble => write!(f, "long double"),
            TypeKind::Float16 => write!(f, "_Float16"),
            TypeKind::Float128 => write!(f, "__float128"),
            TypeKind::Pointer => write!(f, "pointer"),
            TypeKind::Array => write!(f, "array"),
            TypeKind::Function => write!(f, "function"),
            TypeKind::Complex => write!(f, "_Complex"),
            TypeKind::Vector => write!(f, "vector"),
            TypeKind::Struct => write!(f, "struct"),
            TypeKind::Union => write!(f, "union"),
            TypeKind::Enum => write!(f, "enum"),
            TypeKind::VaList => write!(f, "__builtin_va_list"),
        }
    }
}

/// Which of C23's families of binary floating types (TS 18661-3) a
/// floating type of kind `Float`, `Double` or `LongDouble` belongs to.
///
/// `_Float32` has `float`'s format and is still a different type: not
/// compatible with it, a separate `_Generic` association, never promoted
/// through `...`. glibc's <math.h> lists `float:` and `_Float32:` in one
/// `_Generic` once the compiler claims gcc 7, so treating the names as
/// aliases rejects the header. The kind stays the format's, so everything
/// below the type system -- layout, ABI, code generation -- sees one type.
/// `_Float16` and `_Float128` have kinds of their own and stay `Standard`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default)]
pub enum FloatClass {
    /// `float`, `double`, `long double`.
    #[default]
    Standard,
    /// `_Float32` and `_Float64`.
    Interchange,
    /// `_Float32x` and `_Float64x`.
    Extended,
}

impl FloatClass {
    /// The `_FloatN`/`_FloatNx` keyword for a type of this class and `kind`,
    /// or `None` for the standard types, which their kind spells.
    pub fn keyword(self, kind: TypeKind) -> Option<&'static str> {
        match (self, kind) {
            (FloatClass::Interchange, TypeKind::Float) => Some("_Float32"),
            (FloatClass::Interchange, TypeKind::Double) => Some("_Float64"),
            (FloatClass::Extended, TypeKind::Double) => Some("_Float32x"),
            (FloatClass::Extended, TypeKind::LongDouble) => Some("_Float64x"),
            _ => None,
        }
    }

    /// C23 6.3.1.8p1: of two types with the same format, an interchange type
    /// wins over a standard one, which wins over an extended one -- gcc's
    /// reading: `_Float32 + float` is `_Float32`, `_Float32x + double` is
    /// `double`.
    fn preference(self) -> u8 {
        match self {
            FloatClass::Interchange => 2,
            FloatClass::Standard => 1,
            FloatClass::Extended => 0,
        }
    }
}

/// The class of machine mode gcc gives a type, as far as
/// [`TypeTable::integer_mode_bits`] needs it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum MachineMode {
    /// An integer mode of this many bits: QImode to TImode.
    Int(u32),
    /// A floating, complex or vector mode.
    Other,
    /// No mode: BLKmode.
    Blk,
}

// Type Representation

/// How many elements an array type has (C17 6.7.6.2p4): a number the
/// declaration fixed, a number fixed only at run time, or none at all.
///
/// The last two were once a single `None`, so `int[n]` and `int[]` interned
/// to one type and nothing that held only a `TypeId` could say whether
/// `sizeof` of it was a run-time value or a constraint violation.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ArrayExtent {
    /// `int[3]`: an array of known constant size, complete.
    Known(ElemCount),
    /// `int[n]` or a prototype's `int[*]`: a variable length array. Complete,
    /// but its size is an expression the declaration evaluates, so the type
    /// does not hold it; the declaration's extents are recorded elsewhere.
    Variable,
    /// `int[]`: an array of unknown size, incomplete until a later
    /// declaration or an initializer gives it one.
    Unknown,
}

impl ArrayExtent {
    /// The element count, when the type itself knows it.
    pub fn known(self) -> Option<ElemCount> {
        match self {
            ArrayExtent::Known(n) => Some(n),
            ArrayExtent::Variable | ArrayExtent::Unknown => None,
        }
    }
}

/// A C type (compositional structure)
///
/// Types are built compositionally using TypeId references:
/// - `int *p` -> Pointer { base: TypeId(int) }
/// - `int arr[10]` -> Array { base: TypeId(int), size: 10 }
/// - `int (*fp)(int)` -> Pointer { base: Function { return: TypeId(int), params: [TypeId(int)] } }
///
/// All nested types are referenced by TypeId, which are looked up in a TypeTable.
#[derive(Debug, Clone, PartialEq)]
pub struct Type {
    /// The kind of type
    pub kind: TypeKind,

    /// Type modifiers (const, volatile, signed, unsigned, etc.)
    pub modifiers: TypeModifiers,

    /// Base type for pointers, arrays, and function return types (interned TypeId)
    pub base: Option<TypeId>,

    /// The number of elements, for an array; [`ArrayExtent::Unknown`] for
    /// every other kind, which has none.
    pub extent: ArrayExtent,

    /// Function parameter types (interned TypeIds)
    pub params: Option<Vec<TypeId>>,

    /// Is this function variadic? (for functions)
    pub variadic: bool,

    /// Is this function noreturn? (for functions)
    /// Set via __attribute__((noreturn)) or _Noreturn keyword
    pub noreturn: bool,

    /// Does a call of this function return twice, as `setjmp` does? Set by
    /// `__attribute__((returns_twice))` on a function's declaration, never
    /// on a typedef or a pointer: gcc ignores it there, so only a direct
    /// call of the declared function sees it.
    pub returns_twice: bool,
    /// Does a call to this function never throw? (for functions) Set by
    /// `__attribute__((nothrow))`, which glibc's `__THROW` puts on most of
    /// libc. Under `-fexceptions` such a call needs no landing pad.
    pub nothrow: bool,

    /// The calling convention of a function type: `__attribute__((ms_abi))`
    /// makes it [`CallingConv::Win64`]. Part of the type, so two function
    /// types differing only here are distinct and incompatible.
    pub conv: CallingConv,

    /// `__attribute__((nocf_check))` under `-fcf-protection=branch`: the
    /// function has no `endbr64` at its entry, and an indirect call through
    /// a pointer to it is `notrack`. Part of the type, as `conv` is: gcc
    /// calls two function types differing only here incompatible.
    pub nocf_check: bool,

    /// `__attribute__((aarch64_vector_pcs))`: the function follows the
    /// AAPCS64 vector procedure call standard, which preserves q8-q23 in
    /// full across a call. Part of the type, as `conv` is: gcc calls two
    /// function types differing only here incompatible. A call through it
    /// uses the base convention (see `Parser::merge_fn_type_attrs`).
    pub vector_pcs: bool,

    /// Composite type data (for struct, union, enum)
    pub composite: Option<Box<CompositeType>>,

    /// Explicit alignment from __attribute__((aligned(N))) on typedef.
    /// When set, overrides the natural alignment returned by alignment().
    pub explicit_align: Option<u32>,

    /// For a floating kind, which `_FloatN`/`_FloatNx` name, if any, this
    /// type is; see [`FloatClass`].
    pub float_class: FloatClass,
}

impl Default for Type {
    fn default() -> Self {
        Self {
            kind: TypeKind::Int,
            modifiers: TypeModifiers::empty(),
            base: None,
            extent: ArrayExtent::Unknown,
            params: None,
            variadic: false,
            noreturn: false,
            returns_twice: false,
            nothrow: false,
            conv: CallingConv::C,
            nocf_check: false,
            vector_pcs: false,
            composite: None,
            explicit_align: None,
            float_class: FloatClass::Standard,
        }
    }
}

impl Type {
    pub fn basic(kind: TypeKind) -> Self {
        Self {
            kind,
            ..Default::default()
        }
    }

    pub fn with_modifiers(kind: TypeKind, modifiers: TypeModifiers) -> Self {
        Self {
            kind,
            modifiers,
            ..Default::default()
        }
    }

    /// Create a pointer type (base type is a TypeId)
    pub fn pointer(base: TypeId) -> Self {
        Self {
            kind: TypeKind::Pointer,
            base: Some(base),
            ..Default::default()
        }
    }

    /// Create an array of a known number of elements (element type is a
    /// TypeId)
    pub fn array(base: TypeId, size: usize) -> Self {
        Self::array_of(base, ArrayExtent::Known(ElemCount::from_usize(size)))
    }

    /// Create an array of a known [`ElemCount`] (element type is a TypeId)
    pub fn array_count(base: TypeId, count: ElemCount) -> Self {
        Self::array_of(base, ArrayExtent::Known(count))
    }

    /// Create a `_Complex` type whose real/imaginary halves have type `base`.
    pub fn complex(base: TypeId) -> Self {
        Self {
            kind: TypeKind::Complex,
            base: Some(base),
            ..Default::default()
        }
    }

    /// Create a GNU vector type of `count` lanes of type `base`.
    pub fn vector(base: TypeId, count: ElemCount) -> Self {
        Self {
            kind: TypeKind::Vector,
            base: Some(base),
            extent: ArrayExtent::Known(count),
            ..Default::default()
        }
    }

    /// Create an array type of any extent
    pub fn array_of(base: TypeId, extent: ArrayExtent) -> Self {
        Self {
            kind: TypeKind::Array,
            base: Some(base),
            extent,
            ..Default::default()
        }
    }

    /// Create a function type (return type and param types are TypeIds)
    pub fn function(
        return_type: TypeId,
        params: Vec<TypeId>,
        variadic: bool,
        noreturn: bool,
    ) -> Self {
        Self {
            kind: TypeKind::Function,
            base: Some(return_type),
            params: Some(params),
            variadic,
            noreturn,
            ..Default::default()
        }
    }

    /// Create a function type whose declarator supplied no prototype: `int
    /// f();`, or a K&R identifier list.
    ///
    /// C17 6.7.6.3p14 draws the line here, not at "zero parameters": an empty
    /// identifier list says nothing about the parameters, while `(void)` says
    /// there are none. `params: None` is that distinction, and callers must
    /// read it as "unknown" rather than "empty" -- no arity check is permitted
    /// against it (6.5.2.2p1), and one against `(void)` is required.
    pub fn function_no_prototype(return_type: TypeId, noreturn: bool) -> Self {
        Self {
            kind: TypeKind::Function,
            base: Some(return_type),
            params: None,
            variadic: false,
            noreturn,
            ..Default::default()
        }
    }

    pub fn struct_type(composite: CompositeType) -> Self {
        Self {
            kind: TypeKind::Struct,
            composite: Some(Box::new(composite)),
            ..Default::default()
        }
    }

    pub fn union_type(composite: CompositeType) -> Self {
        Self {
            kind: TypeKind::Union,
            composite: Some(Box::new(composite)),
            ..Default::default()
        }
    }

    pub fn enum_type(composite: CompositeType) -> Self {
        Self {
            kind: TypeKind::Enum,
            composite: Some(Box::new(composite)),
            ..Default::default()
        }
    }

    /// Create an incomplete (forward-declared) struct type
    pub fn incomplete_struct(tag: StringId) -> Self {
        Self::struct_type(CompositeType::incomplete(Some(tag)))
    }

    /// Create an incomplete (forward-declared) union type
    pub fn incomplete_union(tag: StringId) -> Self {
        Self::union_type(CompositeType::incomplete(Some(tag)))
    }

    /// Create an incomplete (forward-declared) enum type
    pub fn incomplete_enum(tag: StringId) -> Self {
        Self::enum_type(CompositeType::incomplete(Some(tag)))
    }

    /// Modifiers that describe a *declaration* rather than a type.
    ///
    /// C17 6.7.1p1 keeps storage-class specifiers out of the type, and the
    /// function specifiers of 6.7.4 likewise qualify the declaration. They ride
    /// along on `Type` because the parser collects all specifiers into one bag,
    /// and they leak into places that only ever wanted the type: the return
    /// type of `static int f(void)` carried `STATIC`, so a call to it was not
    /// compatible with `int`. Invisible to `sizeof`, fatal to any comparison.
    pub const DECL_SPECIFIERS: TypeModifiers = Self::STORAGE_CLASS.union(TypeModifiers::NORETURN);

    /// The type qualifiers of C17 6.7.3p1, and gcc's x86-64 address spaces.
    ///
    /// These are the bits a *type* carries at its top level, as opposed to the
    /// declaration specifiers above: `const int` and `int` are two types, while
    /// `static int` and `int` are one. Four copies of this list had been
    /// spelled out inline -- in `compatible_ignoring_base`, in `compatible`, in
    /// `assign_fault`'s pointer rule and in the parser's
    /// `lvalue_converted_type` -- which is three chances for the set to drift.
    pub const QUALIFIERS: TypeModifiers = TypeModifiers::CONST
        .union(TypeModifiers::VOLATILE)
        .union(TypeModifiers::RESTRICT)
        .union(TypeModifiers::ATOMIC)
        .union(Type::ADDRESS_SPACES);

    /// gcc's x86-64 named address space qualifiers; see [`AddressSpace`].
    pub const ADDRESS_SPACES: TypeModifiers = TypeModifiers::SEG_FS.union(TypeModifiers::SEG_GS);

    /// The qualifiers a member inherits from the object that holds it.
    ///
    /// C17 6.5.2.3p3/p4 gives `s.m` the "so-qualified version" of the member's
    /// type, which is the member's type plus the qualifiers of `s`. An
    /// address space travels -- a member of an object in `%gs` is in `%gs`
    /// -- but not every qualifier does:
    ///
    /// * `_Atomic` does not. A member of an `_Atomic` struct is not itself
    ///   atomic -- there is no lock-free way to read one out of an atomic
    ///   object -- and gcc does not make it so. Reaching into one at all is
    ///   what `Parser::warn_atomic_member_access` already reports.
    /// * `restrict` cannot: 6.7.3p2 admits it only on a pointer to an object
    ///   type, so a composite never carries it in the first place.
    pub const MEMBER_QUALIFIERS: TypeModifiers = TypeModifiers::CONST
        .union(TypeModifiers::VOLATILE)
        .union(Type::ADDRESS_SPACES);

    /// The storage-class specifiers of C17 6.7.1, and `inline`.
    ///
    /// What a declaration records as its storage class, and what a declarator
    /// carries from its specifiers onto the type it derives. `inline` is a
    /// function specifier rather than a storage class, but it travels with
    /// them, into `FunctionDef::storage_class` among the rest.
    pub const STORAGE_CLASS: TypeModifiers = TypeModifiers::STATIC
        .union(TypeModifiers::EXTERN)
        .union(TypeModifiers::REGISTER)
        .union(TypeModifiers::AUTO)
        .union(TypeModifiers::TYPEDEF)
        .union(TypeModifiers::THREAD_LOCAL)
        .union(TypeModifiers::INLINE);

    /// Check if two types are compatible (for __builtin_types_compatible_p)
    /// This ignores top-level qualifiers (const, volatile, restrict) and the
    /// declaration specifiers above, but otherwise requires types to be
    /// identical.
    /// Note: Different enum types are NOT compatible, even if they have
    /// the same underlying integer type.
    ///
    /// With TypeId interning, base types are compared by TypeId equality.
    /// For full recursive comparison, use TypeTable::types_compatible().
    fn compatible_ignoring_base(&self, other: &Type) -> bool {
        // Compare kinds first, and `float` is not `_Float32`.
        if self.kind != other.kind || self.float_class != other.float_class {
            return false;
        }

        // `signed` is redundant on every integer type except char, where
        // `signed char`, `unsigned char` and plain `char` really are three
        // distinct types (C17 6.2.5p15). Elsewhere `signed short` and `short`
        // name the same type, and treating the bit as significant made two
        // spellings of int16_t look incompatible.
        let redundant_signed = if self.kind == TypeKind::Char {
            TypeModifiers::empty()
        } else {
            TypeModifiers::SIGNED
        };
        // `short`, `long` and `long long` are redundant for the same reason,
        // and one step further: the size they name is already the `kind` this
        // function compared first. Two types with the same kind cannot differ
        // in size, so the bits distinguish nothing -- while the canonical
        // interned types carry none of them and a parsed specifier list
        // carries all of them. That mismatch is why `_Generic(1L, long: ...)`
        // matched no association and why a diagnostic could print both sides
        // as `long` while calling them incompatible.
        const REDUNDANT_SIZE: TypeModifiers = TypeModifiers::SHORT
            .union(TypeModifiers::LONG)
            .union(TypeModifiers::LONGLONG);
        // `__builtin_ms_va_list` is a `char *` to everything but `va_arg`,
        // and a vector comparison's mask the vector of its shape.
        let ignored = Self::QUALIFIERS
            .union(redundant_signed)
            .union(REDUNDANT_SIZE)
            .union(Self::DECL_SPECIFIERS)
            .union(TypeModifiers::MS_VA_LIST)
            .union(TypeModifiers::VECTOR_MASK)
            .union(TypeModifiers::REVERSE_ORDER);

        // Compare modifiers (ignoring top-level qualifiers)
        let self_mods = self.modifiers.difference(ignored);
        let other_mods = other.modifiers.difference(ignored);
        if self_mods != other_mods {
            return false;
        }

        // Compare array sizes.
        //
        // C17 6.7.6.2p6: two array types are compatible if their element types
        // are, and *both* have a constant size, in which case the sizes must
        // agree. A side with no extent -- an incomplete `int[]`, or a variably
        // modified `int[n]`, which are the same thing to the type table --
        // imposes no size requirement, so it is compatible with either.
        //
        // Requiring equality made a legal call diagnosed: `int a[n][m]` as a
        // parameter decays to `int (*)[m]`, whose pointee has no extent, and
        // passing an ordinary `int m[2][2]` gave "passing argument 3 as
        // 'int[]*' from 'int[2]*' incompatible pointer type" where gcc is
        // silent even under -Wall.
        if let (ArrayExtent::Known(a), ArrayExtent::Known(b)) = (self.extent, other.extent) {
            if a != b {
                return false;
            }
        }

        // Compare variadic flag. A function type without a prototype says
        // nothing about its parameters, so the caller settles one against a
        // prototype.
        if self.params.is_some() && other.params.is_some() && self.variadic != other.variadic {
            return false;
        }

        // A function type's calling convention is part of it: gcc calls
        // `long (*)(long)` and `long (__attribute__((ms_abi)) *)(long)`
        // incompatible, and a redeclaration that changes it conflicting.
        if self.conv != other.conv {
            return false;
        }
        // So are `nocf_check` and `aarch64_vector_pcs`, for the same reason.
        if self.nocf_check != other.nocf_check || self.vector_pcs != other.vector_pcs {
            return false;
        }

        // The base is compared by the caller, which can recurse. Comparing it
        // here by TypeId called two structurally identical types different
        // whenever a declaration specifier had settled on an inner type:
        // `static char *x[]` records STATIC on the element, so assigning it to
        // a plain `char **` field reported "'char**' from 'char**'" -- a
        // complaint about two spellings of one type. Storage class is a
        // property of a declaration, never of a type.

        // Only the *shape* of two prototypes is settled here: how many
        // parameters each has. The parameter types themselves are compared by
        // the caller, which can recurse -- comparing them by TypeId called two
        // identical `void *(Parser *)` different whenever a declaration
        // specifier had settled on an inner type, which is 19 lines of
        // CPython's generated parser. So is a prototype against a function
        // type without one.
        if let (Some(a), Some(b)) = (&self.params, &other.params) {
            if a.len() != b.len() {
                return false;
            }
        }

        // Compare composite types (struct, union, enum)
        match (&self.composite, &other.composite) {
            (Some(a), Some(b)) => {
                // Every interned tagged struct/union/enum carries the canonical
                // TypeId of the tag declaration in its scope (`tag_type`).
                // Comparing `tag_type` tells two distinct declarations of the
                // same tag name in different scopes apart (C17 6.2.7p1) while
                // still matching an incomplete forward declaration with its
                // completion and with its qualified copies.
                if let (Some(ta), Some(tb)) = (a.tag_type, b.tag_type) {
                    return ta == tb;
                }
                match (a.tag, b.tag) {
                    (Some(x), Some(y)) if !a.is_complete || !b.is_complete => x == y,
                    (Some(x), Some(y)) => x == y && a == b,
                    _ => a == b,
                }
            }
            (None, None) => true,
            _ => false,
        }
    }
}

impl fmt::Display for Type {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        // Print modifiers
        if self.modifiers.contains(TypeModifiers::CONST) {
            write!(f, "const ")?;
        }
        if self.modifiers.contains(TypeModifiers::VOLATILE) {
            write!(f, "volatile ")?;
        }
        if self.modifiers.contains(TypeModifiers::ATOMIC) {
            write!(f, "_Atomic ")?;
        }
        if self.modifiers.contains(TypeModifiers::UNSIGNED) {
            write!(f, "unsigned ")?;
        } else if self.modifiers.contains(TypeModifiers::SIGNED) && self.kind == TypeKind::Char {
            write!(f, "signed ")?;
        }

        // Note: With TypeId, we can't recursively print base types without TypeTable access
        // For debugging, we just show the TypeId value
        match self.kind {
            TypeKind::Pointer => {
                if let Some(base) = self.base {
                    write!(f, "T{}*", base.0)
                } else {
                    write!(f, "*")
                }
            }
            TypeKind::Array => {
                if let Some(base) = self.base {
                    match self.extent {
                        ArrayExtent::Known(size) => write!(f, "T{}[{}]", base.0, size),
                        ArrayExtent::Variable => write!(f, "T{}[*]", base.0),
                        ArrayExtent::Unknown => write!(f, "T{}[]", base.0),
                    }
                } else {
                    write!(f, "[]")
                }
            }
            TypeKind::Complex => {
                if let Some(base) = self.base {
                    write!(f, "T{} _Complex", base.0)
                } else {
                    write!(f, "_Complex")
                }
            }
            TypeKind::Vector => {
                if let Some(base) = self.base {
                    write!(
                        f,
                        "__vector({}) T{}",
                        self.extent.known().unwrap_or(ElemCount::ZERO),
                        base.0
                    )
                } else {
                    write!(f, "vector")
                }
            }
            TypeKind::Function => {
                if let Some(ret) = self.base {
                    write!(f, "T{}(", ret.0)?;
                    if let Some(params) = &self.params {
                        for (i, param) in params.iter().enumerate() {
                            if i > 0 {
                                write!(f, ", ")?;
                            }
                            write!(f, "T{}", param.0)?;
                        }
                        if self.variadic {
                            if !params.is_empty() {
                                write!(f, ", ")?;
                            }
                            write!(f, "...")?;
                        }
                    }
                    write!(f, ")")
                } else {
                    write!(f, "()")
                }
            }
            _ => write!(f, "{}", self.kind),
        }
    }
}

// Type Table - Interned type storage and query methods

/// Key for type lookup/deduplication (hashable representation)
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
enum TypeKey {
    /// Basic type: kind + modifiers + floating class
    Basic(TypeKind, u32, FloatClass),
    /// Pointer to interned type
    Pointer(TypeId, u32), // base_id, modifiers
    /// Array of interned type
    Array(TypeId, ArrayExtent, u32), // base_id, extent, modifiers
    /// Complex type: base_id + modifiers
    Complex(TypeId, u32),
    /// Vector type: elem_id + lane count + modifiers
    Vector(TypeId, ArrayExtent, u32),
    /// Function type
    Function {
        ret: TypeId,
        /// `None` for a declarator with no prototype, which is a *different*
        /// type from one taking no parameters (C17 6.7.6.3p14). Flattening the
        /// two with `unwrap_or_default` interned `int f()` and `int f(void)`
        /// as the same `TypeId`, so no later pass could tell them apart.
        params: Option<Vec<TypeId>>,
        variadic: bool,
        noreturn: bool,
        returns_twice: bool,
        nothrow: bool,
        conv: CallingConv,
        nocf_check: bool,
        vector_pcs: bool,
        modifiers: u32,
    },
}

/// Why a pair of operands fails the simple-assignment constraints of C17
/// 6.5.16.1p1.
///
/// The split into fatal and non-fatal follows gcc: a conversion that does not
/// exist at all is an error, while one that exists but is almost certainly a
/// mistake is a warning. Matching that split is what lets code which builds
/// today keep building.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AssignFault {
    /// No conversion exists: a pointer against a floating type, an aggregate
    /// against anything but a compatible aggregate, or a `void` value.
    Incompatible,
    /// A pointer where an integer belongs, with no cast.
    IntegerFromPointer,
    /// An integer where a pointer belongs, with no cast. Kept apart from
    /// `IntegerFromPointer` because the two read in opposite directions and a
    /// single message for both names the wrong conversion half the time.
    PointerFromInteger,
    /// Two pointers whose referenced types are not compatible.
    PointerMismatch,
    /// Two pointers whose referenced types are the same integer type but
    /// for its signedness (`char *` against `unsigned char *`): gcc's
    /// `-Wpointer-sign`, which it keeps apart from [`Self::PointerMismatch`]
    /// and gives only under `-Wall` or `-Wpedantic`.
    PointerSign,
    /// The target's referenced type drops a qualifier the source's had.
    QualifierDiscard,
    /// Two pointers to arrays whose elements differ only in qualifiers, the
    /// target's having every one the source's has. C2x makes the arrays so
    /// qualified, and gcc converts as between differently qualified
    /// pointers; C17 calls the arrays different types, which only
    /// `-pedantic` reports.
    ArrayQualifiers,
    /// [`Self::ArrayQualifiers`], the target's elements dropping a qualifier
    /// the source's had: gcc's `-Wdiscarded-array-qualifiers`, after the
    /// pedantic report.
    ArrayQualifierDiscard,
    /// A function pointer against `void *`. The 6.5.16.1p1 carve-out is for a
    /// pointer to an *object* type, so this is a constraint violation -- but
    /// one POSIX requires to work, since `dlsym` returns `void *` and every
    /// caller assigns it to a function pointer.
    FunctionPointerVoid,
    /// Two pointers into different address spaces -- the generic one and
    /// one of x86-64's segments, or both segments -- which gcc's disjoint
    /// spaces make an error: only a cast converts between them.
    AddressSpace,
}

impl AssignFault {
    /// Whether this fault is fatal. Only a missing conversion is: the one
    /// with no warning group.
    pub fn is_error(self) -> bool {
        self.group().is_none()
    }

    /// The warning group of a fault that is a warning, as gcc names it:
    /// the one `-Wno-<name>` silences and `-Werror=<name>` makes an error.
    /// `None` for the one that is an error.
    pub fn group(self) -> Option<&'static str> {
        match self {
            AssignFault::Incompatible | AssignFault::AddressSpace => None,
            AssignFault::FunctionPointerVoid | AssignFault::ArrayQualifiers => Some("pedantic"),
            AssignFault::ArrayQualifierDiscard => Some("discarded-array-qualifiers"),
            AssignFault::IntegerFromPointer | AssignFault::PointerFromInteger => {
                Some("int-conversion")
            }
            AssignFault::PointerMismatch => Some("incompatible-pointer-types"),
            AssignFault::PointerSign => Some("pointer-sign"),
            AssignFault::QualifierDiscard => Some("discarded-qualifiers"),
        }
    }
}

/// Whether a comparison treats the outermost `const`/`volatile`/`restrict`/
/// `_Atomic` as part of the type.
///
/// They are not part of it for a whole object -- `const int` and `int` are the
/// same type to `__builtin_types_compatible_p` -- but they are for anything a
/// pointer or array refers to (C17 6.7.6.1p2), and are not for a parameter
/// (6.7.6.3p15).
#[derive(Clone, Copy, PartialEq, Eq)]
enum TopLevelQualifiers {
    Ignored,
    Significant,
}

/// Whether a comparison lets an enumerated type match its integer type.
///
/// For compatibility it does: C17 6.7.2.2p4 makes every enumerated type
/// compatible with one integer type. A typedef, though, may be redefined only
/// to denote the *same* type (6.7p3), and an enum is not the same type as the
/// integer it is compatible with -- gcc rejects `typedef enum E T; typedef
/// unsigned T;`.
#[derive(Clone, Copy, PartialEq, Eq)]
enum EnumMatch {
    Integer,
    Distinct,
}

const DEFAULT_TYPE_TABLE_CAPACITY: usize = 65536;

/// Type table - stores all types and provides ID-based lookup
/// Pattern follows IdentTable in token/lexer.rs
pub struct TypeTable {
    /// All interned types (indexed by TypeId)
    types: Vec<Type>,
    /// Lookup map for deduplication
    lookup: HashMap<TypeKey, TypeId>,
    /// The last identity [`TypeTable::fresh_anon_id`] handed out.
    next_anon_id: u32,
    /// All qualified copies of each tagged type, by the tag's own `TypeId`;
    /// updated on tag completion and `transparent_union` attachment.
    tag_copies: HashMap<TypeId, Vec<TypeId>>,
    /// Cache mapping `(canonical_tag_type, modifiers_bits)` to its interned
    /// `TypeId`, so repeated `const struct S` references do not clone the
    /// member list into fresh `TypeId`s.
    qualified_tag_cache: HashMap<(TypeId, u32), TypeId>,
    /// The real `Target` this table was constructed for (preserving options
    /// such as ISA, `plain_char`, `short_wchar`, and `branch_protection`).
    target: Target,

    // Pre-computed common type IDs for fast access
    pub void_id: TypeId,
    pub bool_id: TypeId,
    pub char_id: TypeId,
    pub schar_id: TypeId,
    pub uchar_id: TypeId,
    pub short_id: TypeId,
    pub ushort_id: TypeId,
    pub int_id: TypeId,
    pub uint_id: TypeId,
    pub long_id: TypeId,
    pub ulong_id: TypeId,
    pub longlong_id: TypeId,
    pub ulonglong_id: TypeId,
    pub int128_id: TypeId,
    pub uint128_id: TypeId,
    pub float_id: TypeId,
    pub double_id: TypeId,
    pub longdouble_id: TypeId,
    pub float16_id: TypeId,
    pub float128_id: TypeId,
    /// `wchar_t`, `char16_t` and `char32_t`: the types of the `L`, `u` and
    /// `U` prefixed literals, as [`Target`] decides them. Each is one of the
    /// integer types above, not a type of its own.
    pub wchar_id: TypeId,
    pub char16_id: TypeId,
    pub char32_id: TypeId,
    /// Every arithmetic base type paired with its `_Complex` counterpart.
    ///
    /// [`Self::make_complex`] takes `&self`, so it cannot intern on demand,
    /// and the named `complex_*_id` fields cover only the five floating bases.
    /// GNU complex integers need thirteen more, and naming each of them would
    /// spread the same lookup over eighteen fields.
    complex_of: std::collections::HashMap<TypeId, TypeId>,
    /// For each (size, alignment) of a vector over sixteen bytes, a struct
    /// of that size and alignment holding nothing but bytes: what the
    /// calling conventions pass and return such a vector as. See
    /// [`Self::vector_memory_carrier`].
    vector_memory_carriers: std::collections::HashMap<(ByteSize, u32), TypeId>,
    /// For each one-lane floating vector, a struct holding nothing but it:
    /// what System V passes such a vector as. See
    /// [`Self::vector_wrapper_carrier`].
    vector_wrapper_carriers: std::collections::HashMap<(TypeId, u32), TypeId>,
    /// For each (size, alignment) of a floating vector of four bytes or
    /// fewer, a struct of that size and alignment holding nothing but
    /// bytes: what gcc's AAPCS64 passes such a vector as. See
    /// [`Self::vector_stack_carrier`].
    vector_stack_carriers: std::collections::HashMap<(ByteSize, u32), TypeId>,
    /// For each integer vector of several lanes and four bytes or fewer, the
    /// vector of as many lanes widened to fill eight bytes: what clang
    /// returns it as on Darwin, by lane count. See [`Self::vector_widened`].
    vector_widened: std::collections::HashMap<usize, TypeId>,
    pub complex_float_id: TypeId,
    pub complex_double_id: TypeId,
    pub complex_longdouble_id: TypeId,
    pub complex_float16_id: TypeId,
    pub complex_float128_id: TypeId,
    pub void_ptr_id: TypeId,
    /// `const void *`, the source operand of `memcpy` and `memmove`.
    pub const_void_ptr_id: TypeId,
    pub char_ptr_id: TypeId,
    /// `const char *`, the string operand of `<string.h>` and `<stdio.h>`.
    pub const_char_ptr_id: TypeId,
    /// `volatile void *`, the flag operand of `__atomic_test_and_set`.
    pub volatile_void_ptr_id: TypeId,
    /// `const volatile void *`, the object operand of the lock-free queries.
    pub const_volatile_void_ptr_id: TypeId,
    /// `int *`, `float *`, `double *` and `long double *`: the out
    /// parameters of `frexp` and `modf`.
    pub int_ptr_id: TypeId,
    pub float_ptr_id: TypeId,
    pub double_ptr_id: TypeId,
    pub longdouble_ptr_id: TypeId,
    /// `__builtin_va_list`, the last parameter of `vprintf` and its siblings.
    pub va_list_id: TypeId,
    /// `__builtin_ms_va_list`: the `char *` variant
    /// [`TypeModifiers::MS_VA_LIST`] marks.
    pub ms_va_list_id: TypeId,
    /// gcc's SVE builtin types made so far: each name, its type, and the
    /// [`CompositeType::anon_id`] every qualified copy of it carries too.
    /// See [`Self::sve_type`].
    sve_types: Vec<(&'static str, TypeId, u32)>,
}

/// Parenthesize a declarator that has reached a `*` before an array or
/// function suffix is appended, because a pointer binds looser than either.
/// `int (*)[8]` is a pointer to an array; `int *[8]` is an array of pointers.
/// Whose conventions [`TypeTable::format_declarator`] spells a type by.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Spelling {
    /// c17's diagnostics: the spelling a declaration would most likely use.
    Diagnostic,
    /// gcc's `-aux-info`: integer types by gcc's full name (`long int`), a
    /// space before each parameter list, and `/* ??? */` for parameters a
    /// declaration does not give.
    Gcc,
}

/// The type qualifiers among `modifiers`, in the order gcc names a type
/// with them: `_Atomic const volatile int`, `int * const restrict`.
fn qualifier_words(modifiers: TypeModifiers) -> impl Iterator<Item = &'static str> {
    [
        (TypeModifiers::ATOMIC, "_Atomic"),
        (TypeModifiers::CONST, "const"),
        (TypeModifiers::VOLATILE, "volatile"),
        (TypeModifiers::RESTRICT, "restrict"),
    ]
    .into_iter()
    .filter(move |&(bit, _)| modifiers.contains(bit))
    .map(|(_, word)| word)
}

fn parenthesize_if_pointer(decl: String) -> String {
    if decl.contains('*') {
        format!("({})", decl)
    } else {
        decl
    }
}

impl TypeTable {
    /// Create a new type table with common types pre-interned
    pub fn new(target: &Target) -> Self {
        let mut table = Self {
            types: Vec::with_capacity(DEFAULT_TYPE_TABLE_CAPACITY),
            lookup: HashMap::with_capacity(DEFAULT_TYPE_TABLE_CAPACITY),
            next_anon_id: 0,
            tag_copies: HashMap::new(),
            qualified_tag_cache: HashMap::new(),
            target: target.clone(),
            void_id: TypeId::INVALID,
            bool_id: TypeId::INVALID,
            char_id: TypeId::INVALID,
            schar_id: TypeId::INVALID,
            uchar_id: TypeId::INVALID,
            short_id: TypeId::INVALID,
            ushort_id: TypeId::INVALID,
            int_id: TypeId::INVALID,
            uint_id: TypeId::INVALID,
            long_id: TypeId::INVALID,
            ulong_id: TypeId::INVALID,
            longlong_id: TypeId::INVALID,
            ulonglong_id: TypeId::INVALID,
            int128_id: TypeId::INVALID,
            uint128_id: TypeId::INVALID,
            float_id: TypeId::INVALID,
            double_id: TypeId::INVALID,
            longdouble_id: TypeId::INVALID,
            float16_id: TypeId::INVALID,
            float128_id: TypeId::INVALID,
            wchar_id: TypeId::INVALID,
            char16_id: TypeId::INVALID,
            char32_id: TypeId::INVALID,
            complex_of: std::collections::HashMap::new(),
            vector_memory_carriers: std::collections::HashMap::new(),
            vector_wrapper_carriers: std::collections::HashMap::new(),
            vector_stack_carriers: std::collections::HashMap::new(),
            vector_widened: std::collections::HashMap::new(),
            complex_float_id: TypeId::INVALID,
            complex_double_id: TypeId::INVALID,
            complex_longdouble_id: TypeId::INVALID,
            complex_float16_id: TypeId::INVALID,
            complex_float128_id: TypeId::INVALID,
            void_ptr_id: TypeId::INVALID,
            const_void_ptr_id: TypeId::INVALID,
            char_ptr_id: TypeId::INVALID,
            const_char_ptr_id: TypeId::INVALID,
            volatile_void_ptr_id: TypeId::INVALID,
            const_volatile_void_ptr_id: TypeId::INVALID,
            int_ptr_id: TypeId::INVALID,
            float_ptr_id: TypeId::INVALID,
            double_ptr_id: TypeId::INVALID,
            longdouble_ptr_id: TypeId::INVALID,
            va_list_id: TypeId::INVALID,
            ms_va_list_id: TypeId::INVALID,
            sve_types: Vec::new(),
        };

        // Pre-intern common basic types
        table.void_id = table.intern(Type::basic(TypeKind::Void));
        table.bool_id = table.intern(Type::basic(TypeKind::Bool));
        table.char_id = table.intern(Type::basic(TypeKind::Char));
        table.schar_id = table.intern(Type::with_modifiers(TypeKind::Char, TypeModifiers::SIGNED));
        table.uchar_id = table.intern(Type::with_modifiers(
            TypeKind::Char,
            TypeModifiers::UNSIGNED,
        ));
        table.short_id = table.intern(Type::basic(TypeKind::Short));
        table.ushort_id = table.intern(Type::with_modifiers(
            TypeKind::Short,
            TypeModifiers::UNSIGNED,
        ));
        table.int_id = table.intern(Type::basic(TypeKind::Int));
        table.uint_id = table.intern(Type::with_modifiers(TypeKind::Int, TypeModifiers::UNSIGNED));
        table.long_id = table.intern(Type::basic(TypeKind::Long));
        table.ulong_id = table.intern(Type::with_modifiers(
            TypeKind::Long,
            TypeModifiers::UNSIGNED,
        ));
        table.longlong_id = table.intern(Type::basic(TypeKind::LongLong));
        table.ulonglong_id = table.intern(Type::with_modifiers(
            TypeKind::LongLong,
            TypeModifiers::UNSIGNED,
        ));
        table.int128_id = table.intern(Type::basic(TypeKind::Int128));
        table.uint128_id = table.intern(Type::with_modifiers(
            TypeKind::Int128,
            TypeModifiers::UNSIGNED,
        ));
        table.float_id = table.intern(Type::basic(TypeKind::Float));
        table.double_id = table.intern(Type::basic(TypeKind::Double));
        table.longdouble_id = table.intern(Type::basic(TypeKind::LongDouble));
        table.float16_id = table.intern(Type::basic(TypeKind::Float16));
        table.float128_id = table.intern(Type::basic(TypeKind::Float128));
        table.wchar_id = table.int_type_id(target.wchar_type());
        table.char16_id = table.int_type_id(target.char16_type());
        table.char32_id = table.int_type_id(target.char32_type());

        // Pre-intern complex types
        table.complex_float_id = table.intern(Type::complex(table.float_id));
        table.complex_double_id = table.intern(Type::complex(table.double_id));
        table.complex_longdouble_id = table.intern(Type::complex(table.longdouble_id));
        table.complex_float16_id = table.intern(Type::complex(table.float16_id));
        table.complex_float128_id = table.intern(Type::complex(table.float128_id));

        // Pre-intern the GNU complex integer types and record every
        // base/complex pair, so `make_complex` and `complex_base` are exact
        // inverses for both families.
        let bases = [
            table.char_id,
            table.schar_id,
            table.uchar_id,
            table.short_id,
            table.ushort_id,
            table.int_id,
            table.uint_id,
            table.long_id,
            table.ulong_id,
            table.longlong_id,
            table.ulonglong_id,
            table.int128_id,
            table.uint128_id,
        ];
        for base in bases {
            let cplx = table.intern(Type::complex(base));
            table.complex_of.insert(base, cplx);
        }
        // `_Float32`, `_Float64`, `_Float32x` and `_Float64x`, real and
        // complex, so `floating` can answer through `&self`.
        for (kind, class) in [
            (TypeKind::Float, FloatClass::Interchange),
            (TypeKind::Double, FloatClass::Interchange),
            (TypeKind::Double, FloatClass::Extended),
            (TypeKind::LongDouble, FloatClass::Extended),
        ] {
            let real = table.intern(Type {
                float_class: class,
                ..Type::basic(kind)
            });
            let cplx = table.intern(Type::complex(real));
            table.complex_of.insert(real, cplx);
        }
        for (real, cplx) in [
            (table.float_id, table.complex_float_id),
            (table.double_id, table.complex_double_id),
            (table.longdouble_id, table.complex_longdouble_id),
            (table.float16_id, table.complex_float16_id),
            (table.float128_id, table.complex_float128_id),
        ] {
            table.complex_of.insert(real, cplx);
        }

        // Pre-intern common pointer types
        table.void_ptr_id = table.intern(Type::pointer(table.void_id));
        let const_void = table.intern(Type::with_modifiers(TypeKind::Void, TypeModifiers::CONST));
        table.const_void_ptr_id = table.intern(Type::pointer(const_void));
        table.char_ptr_id = table.intern(Type::pointer(table.char_id));
        let const_char = table.intern(Type::with_modifiers(TypeKind::Char, TypeModifiers::CONST));
        table.const_char_ptr_id = table.intern(Type::pointer(const_char));
        let volatile_void = table.intern(Type::with_modifiers(
            TypeKind::Void,
            TypeModifiers::VOLATILE,
        ));
        table.volatile_void_ptr_id = table.intern(Type::pointer(volatile_void));
        let const_volatile_void = table.intern(Type::with_modifiers(
            TypeKind::Void,
            TypeModifiers::CONST | TypeModifiers::VOLATILE,
        ));
        table.const_volatile_void_ptr_id = table.intern(Type::pointer(const_volatile_void));
        table.int_ptr_id = table.intern(Type::pointer(table.int_id));
        table.float_ptr_id = table.intern(Type::pointer(table.float_id));
        table.double_ptr_id = table.intern(Type::pointer(table.double_id));
        table.longdouble_ptr_id = table.intern(Type::pointer(table.longdouble_id));
        // `modf`'s pointers for the `_FloatN` and `_FloatNx` types, which
        // `pointer_to` finds here.
        for (kind, class) in [
            (TypeKind::Float, FloatClass::Interchange),
            (TypeKind::Double, FloatClass::Interchange),
            (TypeKind::Double, FloatClass::Extended),
            (TypeKind::LongDouble, FloatClass::Extended),
        ] {
            let real = table.floating(kind, class);
            table.intern(Type::pointer(real));
        }
        table.intern(Type::pointer(table.float128_id));
        table.va_list_id = table.intern(Type::basic(TypeKind::VaList));
        table.ms_va_list_id = table.intern(Type {
            modifiers: TypeModifiers::MS_VA_LIST,
            ..Type::pointer(table.char_id)
        });

        table
    }

    /// The type a [`Target`]'s ABI choice names.
    pub fn int_type_id(&self, t: IntType) -> TypeId {
        match t {
            IntType::SChar => self.schar_id,
            IntType::UChar => self.uchar_id,
            IntType::Short => self.short_id,
            IntType::UShort => self.ushort_id,
            IntType::Int => self.int_id,
            IntType::UInt => self.uint_id,
            IntType::Long => self.long_id,
            IntType::ULong => self.ulong_id,
            IntType::LongLong => self.longlong_id,
            IntType::ULongLong => self.ulonglong_id,
        }
    }

    /// The target's `size_t` type (`Target::size_type()`).
    pub fn size_t_id(&self) -> TypeId {
        self.int_type_id(self.target.size_type())
    }

    /// The unsigned integer type `bytes` wide, for moving an object's bits
    /// as a value; `None` for a width with no such type.
    pub fn unsigned_of_size(&self, bytes: usize) -> Option<TypeId> {
        let want = Bits::new(u32::try_from(bytes.checked_mul(8)?).ok()?);
        [
            self.uchar_id,
            self.ushort_id,
            self.uint_id,
            self.ulong_id,
            self.ulonglong_id,
        ]
        .into_iter()
        .find(|&id| self.value_bits(id) == want)
    }

    /// A fresh identity for a tagless composite definition; see
    /// [`CompositeType::anon_id`].
    pub fn fresh_anon_id(&mut self) -> u32 {
        self.next_anon_id += 1;
        self.next_anon_id
    }

    /// Intern a type, returning its unique ID.
    /// Deduplicates equivalent types (same ID for equivalent types).
    pub fn intern(&mut self, mut typ: Type) -> TypeId {
        // Try to create a key for deduplication
        if let Some(key) = self.make_key(&typ) {
            if let Some(&existing_id) = self.lookup.get(&key) {
                return existing_id;
            }
            let id = TypeId(self.types.len() as u32);
            self.types.push(typ);
            self.lookup.insert(key, id);
            id
        } else {
            // Deduplicate qualified references to an already-interned tagged
            // struct/union/enum so `const struct S` does not clone the member
            // list on every reference.
            if typ.explicit_align.is_none() {
                if let Some(tag_id) = typ.composite.as_deref().and_then(|c| c.tag_type) {
                    let mods = typ.modifiers.bits();
                    if let Some(&existing_id) = self.qualified_tag_cache.get(&(tag_id, mods)) {
                        return existing_id;
                    }
                    let id = TypeId(self.types.len() as u32);
                    self.qualified_tag_cache.insert((tag_id, mods), id);
                    if tag_id != id {
                        self.tag_copies.entry(tag_id).or_default().push(id);
                    }
                    self.types.push(typ);
                    return id;
                }
            }
            let id = TypeId(self.types.len() as u32);
            self.note_tag_type(&mut typ, id);
            self.types.push(typ);
            id
        }
    }

    /// Tie a tagged type being interned as `id` to the tag it stands for:
    /// the first one interned is the tag's own type, and every later one is a
    /// copy of it. Every copy is recorded so tag completion and
    /// `transparent_union` updates reach all qualified views of the tag.
    fn note_tag_type(&mut self, typ: &mut Type, id: TypeId) {
        let Some(composite) = typ.composite.as_deref_mut() else {
            return;
        };
        if composite.tag.is_none() {
            return;
        }
        let tag_type = *composite.tag_type.get_or_insert(id);
        if typ.explicit_align.is_none() {
            self.qualified_tag_cache
                .entry((tag_type, typ.modifiers.bits()))
                .or_insert(id);
        }
        if tag_type != id {
            self.tag_copies.entry(tag_type).or_default().push(id);
        }
    }

    /// Create lookup key for deduplication (None for non-deduplicatable types)
    fn make_key(&self, typ: &Type) -> Option<TypeKey> {
        // Don't deduplicate types with composite data (structs/unions/enums have identity)
        if typ.composite.is_some() {
            return None;
        }
        // Don't deduplicate types with explicit alignment (typedef aligned types are unique)
        if typ.explicit_align.is_some() {
            return None;
        }

        match typ.kind {
            TypeKind::Pointer => {
                let base = typ.base?;
                Some(TypeKey::Pointer(base, typ.modifiers.bits()))
            }
            TypeKind::Array => {
                let base = typ.base?;
                Some(TypeKey::Array(base, typ.extent, typ.modifiers.bits()))
            }
            TypeKind::Complex => {
                let base = typ.base?;
                Some(TypeKey::Complex(base, typ.modifiers.bits()))
            }
            TypeKind::Vector => {
                let base = typ.base?;
                Some(TypeKey::Vector(base, typ.extent, typ.modifiers.bits()))
            }
            TypeKind::Function => {
                let ret = typ.base?;
                Some(TypeKey::Function {
                    ret,
                    params: typ.params.clone(),
                    variadic: typ.variadic,
                    noreturn: typ.noreturn,
                    returns_twice: typ.returns_twice,
                    nothrow: typ.nothrow,
                    conv: typ.conv,
                    nocf_check: typ.nocf_check,
                    vector_pcs: typ.vector_pcs,
                    modifiers: typ.modifiers.bits(),
                })
            }
            _ => Some(TypeKey::Basic(
                typ.kind,
                typ.modifiers.bits(),
                typ.float_class,
            )),
        }
    }

    /// Get a type by ID (returns reference)
    pub fn get(&self, id: TypeId) -> &Type {
        &self.types[id.0 as usize]
    }

    /// Complete an incomplete struct/union type with its full definition.
    /// This updates the type in place so that all existing pointers to
    /// the incomplete type will now see the complete type.
    pub fn complete_struct(&mut self, id: TypeId, composite: CompositeType) {
        debug_assert!(
            matches!(self.kind(id), TypeKind::Struct | TypeKind::Union),
            "complete_struct called on non-struct/union type"
        );
        self.complete_tag(id, composite, TypeModifiers::empty());
    }

    /// Complete a forward-declared enum with its definition, in place, as
    /// [`Self::complete_struct`] does a struct: every typedef, member and
    /// pointee declared through the forward reference sees the enum's size,
    /// and its signedness when the underlying type is unsigned.
    pub fn complete_enum(&mut self, id: TypeId, composite: CompositeType, unsigned: bool) {
        debug_assert!(
            self.kind(id) == TypeKind::Enum,
            "complete_enum called on a non-enum type"
        );
        let sign = if unsigned {
            TypeModifiers::UNSIGNED
        } else {
            TypeModifiers::empty()
        };
        self.complete_tag(id, composite, sign);
    }

    /// Give the tag's type `id`, and every qualified copy of it, the
    /// definition's composite and `added` modifiers. Each copy keeps its own
    /// qualifiers.
    fn complete_tag(&mut self, id: TypeId, composite: CompositeType, added: TypeModifiers) {
        let tag_type = self.composite(id).and_then(|c| c.tag_type).unwrap_or(id);
        let copies = self.tag_copies.get(&tag_type).cloned().unwrap_or_default();
        let composite = CompositeType {
            tag_type: Some(tag_type),
            ..composite
        };
        for copy in std::iter::once(tag_type).chain(copies) {
            let typ = &mut self.types[copy.0 as usize];
            typ.composite = Some(Box::new(composite.clone()));
            typ.modifiers |= added;
        }
    }

    // Type query methods (moved from Type to TypeTable)

    pub fn kind(&self, id: TypeId) -> TypeKind {
        self.get(id).kind
    }

    pub fn modifiers(&self, id: TypeId) -> TypeModifiers {
        self.get(id).modifiers
    }

    /// Get the base type ID (for pointers, arrays, functions)
    pub fn base_type(&self, id: TypeId) -> Option<TypeId> {
        self.get(id).base
    }

    /// The type `id` denotes, without the [`Type::DECL_SPECIFIERS`] of the
    /// declaration it was read from.
    ///
    /// The parser records a declaration's storage class on its base type and
    /// copies it onto the declarator's derived type, so `static int *p` is a
    /// `static` pointer to a `static int`, and the bits sit at every level a
    /// later derivation can reach: an element (`a[i]`), a pointee (`*p`), a
    /// return type. Anything that takes the type of an existing declaration
    /// -- `typeof`, a redeclaration check -- must come through here, or it
    /// inherits the other declaration's storage class along with its type.
    pub fn without_decl_specifiers(&mut self, id: TypeId) -> TypeId {
        let t = self.get(id);
        let base = t.base;
        let params = t.params.clone();
        let new_base = base.map(|b| self.without_decl_specifiers(b));
        let new_params = params.as_ref().map(|ps| {
            ps.iter()
                .map(|&p| self.without_decl_specifiers(p))
                .collect::<Vec<_>>()
        });
        let t = self.get(id);
        if !t.modifiers.intersects(Type::DECL_SPECIFIERS)
            && new_base == base
            && new_params == params
        {
            return id;
        }
        let mut stripped = t.clone();
        stripped.modifiers.remove(Type::DECL_SPECIFIERS);
        stripped.base = new_base;
        stripped.params = new_params;
        self.intern(stripped)
    }

    /// `id` as `__typeof__` gives it: without what a function's
    /// *declaration* says about its calls, which c17 records on the declared
    /// function's type and gcc on the declaration. `returns_twice` and
    /// `nothrow` go wherever a function type appears in `id`. `noreturn`,
    /// which gcc also writes into a pointer to the function (as a `volatile`
    /// function type), goes only from a function type `id` itself, and only
    /// when `of_name` -- when the operand is the function's name, as in
    /// `__typeof__(f)`; `__typeof__(*f)` and `__typeof__(&f)` keep it.
    pub fn without_function_decl_attrs(&mut self, id: TypeId, of_name: bool) -> TypeId {
        let t = self.get(id);
        let (base, params) = (t.base, t.params.clone());
        let new_base = base.map(|b| self.without_function_decl_attrs(b, false));
        let new_params = params.as_ref().map(|ps| {
            ps.iter()
                .map(|&p| self.without_function_decl_attrs(p, false))
                .collect::<Vec<_>>()
        });
        let t = self.get(id);
        let is_fn = t.kind == TypeKind::Function;
        let drops_noreturn = is_fn && of_name && t.noreturn;
        if !(is_fn && (t.returns_twice || t.nothrow) || drops_noreturn)
            && new_base == base
            && new_params == params
        {
            return id;
        }
        let mut bare = t.clone();
        bare.base = new_base;
        bare.params = new_params;
        bare.returns_twice = false;
        bare.nothrow = false;
        bare.noreturn &= !drops_noreturn;
        self.intern(bare)
    }

    /// Look up an existing pointer type to the given base type
    /// Returns void_ptr_id if not found (since all pointers are same size)
    pub fn pointer_to(&self, base: TypeId) -> TypeId {
        // Look for an existing pointer to this base type
        let key = TypeKey::Pointer(base, 0); // No modifiers
        if let Some(&id) = self.lookup.get(&key) {
            return id;
        }
        // All pointers are same size, so void* works as fallback
        self.void_ptr_id
    }

    // Type-shape accessors

    /// The extent of an array type; [`ArrayExtent::Unknown`] for any other.
    pub fn array_extent(&self, id: TypeId) -> ArrayExtent {
        self.get(id).extent
    }

    /// Has this struct or union been defined, as opposed to merely declared?
    ///
    /// A forward declaration interns a composite marked incomplete, so a
    /// `struct U;` never followed by a definition answers false here and its
    /// size may not be taken. Any other kind answers true: the question is
    /// only meaningful for a composite.
    pub fn is_composite_complete(&self, id: TypeId) -> bool {
        self.get(id)
            .composite
            .as_deref()
            .is_none_or(|c| c.is_complete)
    }

    /// Whether `member` is a flexible array member: an array with no bound,
    /// which C17 6.7.2.1p18 allows only as the last member of a structure.
    pub fn is_flexible_array_member(&self, member: &StructMember) -> bool {
        member.bit_width.is_none() && self.is_incomplete_array(member.typ)
    }

    /// Whether `id` is an array of unknown size (C17 6.2.5p22) -- `int[]`,
    /// not `int[n]`, which is complete.
    pub fn is_incomplete_array(&self, id: TypeId) -> bool {
        let typ = self.get(id);
        typ.kind == TypeKind::Array && typ.extent == ArrayExtent::Unknown
    }

    /// Whether an object of type `id` ends in storage with no bound: it is an
    /// array of unknown size, or a structure whose flexible array member is
    /// last.
    pub fn has_unbounded_tail(&self, id: TypeId) -> bool {
        match self.kind(id) {
            TypeKind::Array => self.get(id).extent == ArrayExtent::Unknown,
            TypeKind::Struct => self
                .get(id)
                .composite
                .as_ref()
                .and_then(|c| c.members.last())
                .is_some_and(|m| self.is_flexible_array_member(m)),
            _ => false,
        }
    }

    /// How many array levels of `id`, outermost-first, are variable length:
    /// the levels whose extent a declaration's size expression supplies, so
    /// exactly what `record_vm_extents` consumes one expression for -- and
    /// therefore also the count that says whether a given list of
    /// expressions describes the whole type or only part of it. An unknown
    /// `[]` level is not one: it has no expression.
    ///
    /// Stops at the first non-array level, so a pointer to a variably-modified
    /// array counts zero: its size is the pointer's.
    pub fn variable_array_levels(&self, id: TypeId) -> usize {
        let mut levels = 0;
        let mut cur = id;
        while self.kind(cur) == TypeKind::Array {
            let typ = self.get(cur);
            if typ.extent == ArrayExtent::Variable {
                levels += 1;
            }
            match typ.base {
                Some(base) => cur = base,
                None => break,
            }
        }
        levels
    }

    /// Count all `ArrayExtent::Variable` array levels reachable along `id`'s
    /// alternating `Array`/`Pointer` chain (e.g. `2` for `int (*p[n])[m]`,
    /// `1` for `int (*a[3])[n]` and `int (**p)[n]`).
    pub fn total_vm_variable_levels(&self, id: TypeId) -> usize {
        let mut total = 0;
        let mut cur = id;
        loop {
            match self.kind(cur) {
                TypeKind::Array => {
                    let typ = self.get(cur);
                    if typ.extent == ArrayExtent::Variable {
                        total += 1;
                    }
                    let Some(base) = typ.base else {
                        break;
                    };
                    cur = base;
                }
                TypeKind::Pointer => {
                    let Some(base) = self.get(cur).base else {
                        break;
                    };
                    cur = base;
                }
                _ => break,
            }
        }
        total
    }

    // The two below are read by `parse::test_parser` and by nothing in the
    // compiler, which reaches a signature through `Type::func_params` and
    // `Type::variadic` directly. They stay gated so that stays visible.

    /// Get function parameters
    #[cfg(test)]
    pub fn params(&self, id: TypeId) -> Option<&Vec<TypeId>> {
        self.get(id).params.as_ref()
    }

    #[cfg(test)]
    pub fn is_variadic(&self, id: TypeId) -> bool {
        self.get(id).variadic
    }

    /// Get composite type data (for struct/union/enum)
    pub fn composite(&self, id: TypeId) -> Option<&CompositeType> {
        self.get(id).composite.as_deref()
    }

    /// Mark a union `__attribute__((transparent_union))`.
    ///
    /// In place, like `complete_struct`: glibc spells the attribute on a
    /// typedef of an *anonymous* union, so re-interning a clone would hand
    /// back a fresh `TypeId` that every existing reference would then have to
    /// match structurally. Composites are never deduplicated, so the identity
    /// this preserves is the one the rest of the compiler already relies on.
    pub fn set_transparent_union(&mut self, id: TypeId) {
        let tag_type = self.composite(id).and_then(|c| c.tag_type);
        if let Some(c) = self.types[id.0 as usize].composite.as_deref_mut() {
            c.transparent = true;
        }
        if let Some(tag_id) = tag_type {
            let copies = self.tag_copies.get(&tag_id).cloned().unwrap_or_default();
            for copy in std::iter::once(tag_id).chain(copies) {
                if let Some(c) = self.types[copy.0 as usize].composite.as_deref_mut() {
                    c.transparent = true;
                }
            }
        }
    }

    /// The type an argument to a `transparent_union` parameter is really
    /// passed as: its **first declared member**.
    ///
    /// `None` for anything that is not a transparent union, which is what
    /// makes this usable as the guard at every call site.
    ///
    /// Unnamed zero-width bit-fields are skipped. They are not declared
    /// members in the sense gcc's rule means, and `CompositeType::members` is
    /// unfiltered, so one would otherwise decide the whole ABI of the union.
    pub fn transparent_union_first_member(&self, id: TypeId) -> Option<TypeId> {
        if self.kind(id) != TypeKind::Union {
            return None;
        }
        let comp = self.composite(id)?;
        if !comp.transparent {
            return None;
        }
        comp.members
            .iter()
            .find(|m| m.bit_width != Some(0))
            .map(|m| m.typ)
    }

    /// The member a GNU cast to union type `id` initializes from an operand
    /// of type `operand`, which the caller has already lvalue-converted.
    ///
    /// gcc selects the first member whose type is compatible with the
    /// operand's, qualifiers ignored. Nothing converts the operand to find a
    /// match: a `long` selects no `int` member. A bit-field never matches,
    /// and neither can an unnamed member, which no designator could name.
    /// `None` when nothing matches, or `id` is not a union.
    pub fn union_member_for_cast(&self, id: TypeId, operand: TypeId) -> Option<StringId> {
        if self.kind(id) != TypeKind::Union {
            return None;
        }
        self.composite(id)?
            .members
            .iter()
            .filter(|m| m.bit_width.is_none() && m.name != StringId::EMPTY)
            .find(|m| self.types_compatible(m.typ, operand))
            .map(|m| m.name)
    }

    /// Format a type for display (with recursive base type printing).
    ///
    /// Used by diagnostics that have to name the types they are complaining
    /// about -- an assignment constraint violation is unreadable without them.
    pub fn format_type(&self, id: TypeId, idents: Option<&IdentTable>) -> String {
        self.format_declarator(id, String::new(), idents, Spelling::Diagnostic)
    }

    /// A declaration of `name` with type `id` as gcc's `-aux-info` writes
    /// one: `char *subst (const char *)`, integer types by gcc's full
    /// spelling (`long int`), a space before every parameter list. An empty
    /// `name` spells the type alone, as a parameter's is.
    pub fn format_gcc_declaration(
        &self,
        id: TypeId,
        name: &str,
        idents: Option<&IdentTable>,
    ) -> String {
        self.format_declarator(id, name.to_string(), idents, Spelling::Gcc)
    }

    /// `id` as gcc's conversion warnings name it: an integer type by gcc's
    /// full spelling -- `short int`, `long unsigned int`, `__int128 unsigned`
    /// -- where [`Self::format_type`] gives the spelling a declaration would
    /// most likely use. Any other type is [`Self::format_type`]'s.
    pub fn gcc_type_name(&self, id: TypeId, idents: Option<&IdentTable>) -> String {
        match self.gcc_integer_name(id) {
            Some(name) => name.to_string(),
            None => self.format_type(id, idents),
        }
    }

    /// gcc's full spelling of `id` when it is a (non-complex) integer type
    /// other than `_Bool` or an enum, qualifiers aside.
    fn gcc_integer_name(&self, id: TypeId) -> Option<&'static str> {
        let typ = self.get(id);
        let unsigned = self.spelled_unsigned(id);
        let pick = |s: IntType| if unsigned { s.to_unsigned() } else { s };
        let int = match typ.kind {
            TypeKind::Char if unsigned => Some(IntType::UChar),
            TypeKind::Char if typ.modifiers.contains(TypeModifiers::SIGNED) => Some(IntType::SChar),
            TypeKind::Char => return Some("char"),
            TypeKind::Short => Some(pick(IntType::Short)),
            TypeKind::Int => Some(pick(IntType::Int)),
            TypeKind::Long => Some(pick(IntType::Long)),
            TypeKind::LongLong => Some(pick(IntType::LongLong)),
            TypeKind::Int128 if unsigned => return Some("__int128 unsigned"),
            TypeKind::Int128 => return Some("__int128"),
            _ => None,
        };
        int.map(IntType::spelling)
    }

    /// The type gcc names a bit-field of `bits` bits by in a diagnostic:
    /// the narrowest standard integer type that holds it, of the field's
    /// signedness, and the width -- `signed char:3`, `short unsigned int:10`.
    pub fn gcc_bitfield_type_name(&self, bits: u32, unsigned: bool) -> String {
        let target = self.target();
        let narrowest = [IntType::SChar, IntType::Short, IntType::Int, IntType::Long]
            .into_iter()
            .find(|&t| target.int_width(t) >= bits)
            .unwrap_or(IntType::LongLong);
        let t = if unsigned {
            narrowest.to_unsigned()
        } else {
            narrowest
        };
        format!("{}:{bits}", t.spelling())
    }

    /// Format a pointer to `id` for display, whether or not the table holds
    /// that pointer type: `int (*)(int)` for a function `int (int)`.
    pub fn format_pointer_to(&self, id: TypeId) -> String {
        self.format_declarator(id, String::from("*"), None, Spelling::Diagnostic)
    }

    /// Spell `id` in declarator form, wrapping `decl` -- the declarator built
    /// so far, read outward from where the name would stand.
    ///
    /// A C type reads inside-out, so a pointer binds looser than an array or
    /// function suffix: a declarator that has reached a `*` is parenthesized
    /// before a suffix is appended to it. gcc spells a pointer to `int[8]` as
    /// `int (*)[8]`; built left to right it would come out `int[8] *`, which
    /// reads as "array of pointers" -- the other type entirely.
    ///
    /// `decl` may begin with the declared name, which the type specifier is
    /// then written apart from: `int f(void)`.
    fn format_declarator(
        &self,
        id: TypeId,
        decl: String,
        idents: Option<&IdentTable>,
        style: Spelling,
    ) -> String {
        let typ = self.get(id);

        match typ.kind {
            TypeKind::Pointer if typ.modifiers.contains(TypeModifiers::MS_VA_LIST) => {
                let mut name = String::from("__builtin_ms_va_list");
                if !decl.is_empty() {
                    name.push(' ');
                    name.push_str(&decl);
                }
                name
            }

            TypeKind::Pointer => {
                // Qualifiers on the pointer belong after the star -- the
                // `const` in `char *const` qualifies the pointer, not the char.
                let mut inner = String::from("*");
                for word in qualifier_words(typ.modifiers) {
                    inner.push(' ');
                    inner.push_str(word);
                }
                if let Some(space) = AddressSpace::of(typ.modifiers).keyword() {
                    inner.push(' ');
                    inner.push_str(space);
                }
                if !decl.is_empty() {
                    // `**`, never `* *`; but `*const p` needs its space.
                    if !inner.ends_with('*') {
                        inner.push(' ');
                    }
                    inner.push_str(&decl);
                }
                match typ.base {
                    Some(base) => self.format_declarator(base, inner, idents, style),
                    None => inner,
                }
            }

            // gcc's spelling, which names what the type is rather than how
            // it is laid out.
            TypeKind::Vector => {
                let mut name = String::new();
                for word in qualifier_words(typ.modifiers) {
                    name.push_str(word);
                    name.push(' ');
                }
                if let Some(space) = AddressSpace::of(typ.modifiers).keyword() {
                    name.push_str(space);
                    name.push(' ');
                }
                if let Some(advsimd) = self.advsimd_name(id) {
                    name.push_str(&advsimd);
                } else {
                    let elem = typ
                        .base
                        .map(|b| self.format_declarator(b, String::new(), idents, style));
                    name.push_str(&format!(
                        "__vector({}) {}",
                        typ.extent.known().unwrap_or(ElemCount::ZERO),
                        elem.unwrap_or_default()
                    ));
                }
                if !decl.is_empty() {
                    let named = decl.starts_with(|c: char| c.is_alphabetic() || c == '_');
                    if named || decl.contains('*') {
                        name.push(' ');
                    }
                    name.push_str(&decl);
                }
                name
            }

            TypeKind::Complex => {
                let mut result = String::new();
                for word in qualifier_words(typ.modifiers) {
                    result.push_str(word);
                    result.push(' ');
                }
                if let Some(space) = AddressSpace::of(typ.modifiers).keyword() {
                    result.push_str(space);
                    result.push(' ');
                }
                if let Some(base) = typ.base {
                    result.push_str(&self.format_declarator(base, String::new(), idents, style));
                    result.push_str(" _Complex");
                } else {
                    result.push_str("_Complex");
                }
                if !decl.is_empty() {
                    let named = decl.starts_with(|c: char| c.is_alphabetic() || c == '_');
                    if named || decl.contains('*') {
                        result.push(' ');
                    }
                    result.push_str(&decl);
                }
                result
            }

            TypeKind::Array => {
                let mut extents = parenthesize_if_pointer(decl);
                let mut cur = id;
                let element = loop {
                    let t = self.get(cur);
                    if t.kind != TypeKind::Array {
                        break Some(cur);
                    }
                    // Outermost extent first, as the declaration writes it.
                    // gcc names a variable extent by its expression, which
                    // the type does not hold; `[]` is what it would print
                    // for none.
                    match t.extent {
                        ArrayExtent::Known(size) => extents.push_str(&format!("[{}]", size)),
                        ArrayExtent::Variable | ArrayExtent::Unknown => extents.push_str("[]"),
                    }
                    match t.base {
                        Some(base) => cur = base,
                        None => break None,
                    }
                };
                match element {
                    Some(element) => self.format_declarator(element, extents, idents, style),
                    None => extents,
                }
            }

            TypeKind::Function => {
                // gcc's spelling of a convention other than the default,
                // inside the declarator: `long (__attribute__((ms_abi)) *)(long)`.
                let decl = match typ.conv {
                    CallingConv::C => decl,
                    CallingConv::Win64 if decl.is_empty() => " __attribute__((ms_abi))".to_string(),
                    CallingConv::Win64 => format!("__attribute__((ms_abi)) {decl}"),
                };
                // And `nocf_check`, which gcc spells only inside a declarator:
                // `void (__attribute__((nocf_check)) *)(void)`, but the
                // function type itself as `void(void)`.
                let decl = if typ.nocf_check && !decl.is_empty() {
                    format!("__attribute__((nocf_check)) {}", decl.trim_start())
                } else {
                    decl
                };
                // `aarch64_vector_pcs` likewise.
                let decl = if typ.vector_pcs && !decl.is_empty() {
                    format!("__attribute__((aarch64_vector_pcs)) {}", decl.trim_start())
                } else {
                    decl
                };
                let mut sig = parenthesize_if_pointer(decl);
                if style == Spelling::Gcc && !sig.is_empty() {
                    sig.push(' ');
                }
                sig.push('(');
                match &typ.params {
                    // 6.7.6.3p14 puts the line at "prototype or not", not at
                    // "zero parameters": `(void)` says there are none, an empty
                    // identifier list says nothing at all. They are distinct
                    // types, so a diagnostic must spell them apart.
                    Some(params) if params.is_empty() && !typ.variadic => {
                        sig.push_str("void");
                    }
                    Some(params) => {
                        for (i, &param) in params.iter().enumerate() {
                            if i > 0 {
                                sig.push_str(", ");
                            }
                            sig.push_str(&self.format_declarator(
                                param,
                                String::new(),
                                idents,
                                style,
                            ));
                        }
                        if typ.variadic {
                            if !params.is_empty() {
                                sig.push_str(", ");
                            }
                            sig.push_str("...");
                        }
                    }
                    // gcc's -aux-info marks the parameters it was not told.
                    None if style == Spelling::Gcc => sig.push_str("/* ??? */"),
                    None => {}
                }
                sig.push(')');
                match typ.base {
                    Some(ret) => self.format_declarator(ret, sig, idents, style),
                    None => sig,
                }
            }

            _ => {
                let mut result = String::new();
                for word in qualifier_words(typ.modifiers) {
                    result.push_str(word);
                    result.push(' ');
                }
                if let Some(space) = AddressSpace::of(typ.modifiers).keyword() {
                    result.push_str(space);
                    result.push(' ');
                }
                let gcc_int = match style {
                    Spelling::Gcc => self.gcc_integer_name(id),
                    Spelling::Diagnostic => None,
                };
                if let Some(name) = gcc_int {
                    result.push_str(name);
                } else if self.spelled_unsigned(id) {
                    // Spelling, not signedness: a diagnostic must name the type
                    // the source wrote. Plain `char` is an unsigned type on
                    // aarch64 Linux and is still `char` here.
                    result.push_str("unsigned ");
                } else if typ.modifiers.contains(TypeModifiers::SIGNED)
                    && typ.kind == TypeKind::Char
                {
                    result.push_str("signed ");
                }

                match typ.kind {
                    _ if gcc_int.is_some() => {}
                    TypeKind::Struct if self.sve_name(id).is_some() => {
                        result.push_str(self.sve_name(id).unwrap_or_default());
                    }
                    TypeKind::Struct | TypeKind::Union | TypeKind::Enum => {
                        result.push_str(&typ.kind.to_string());
                        // The tag is what tells one struct from another, and an
                        // assignment diagnostic naming neither is unreadable.
                        if let (Some(comp), Some(idents)) = (typ.composite.as_deref(), idents) {
                            if let Some(tag) = comp.tag {
                                result.push(' ');
                                result.push_str(idents.get(tag));
                            }
                        }
                    }
                    _ => match typ.float_class.keyword(typ.kind) {
                        Some(keyword) => result.push_str(keyword),
                        None => result.push_str(&typ.kind.to_string()),
                    },
                }

                if !decl.is_empty() {
                    // A space only where a pointer is involved: gcc writes
                    // `int *`, `int (*)[8]` and `int (*)(void)` with one, and
                    // `int[4][8]` and `int()` without. The latter is also what
                    // cflow's worked EXAMPLE in POSIX prints. A declarator
                    // that starts with its name is always set apart.
                    let named = decl.starts_with(|c: char| c.is_alphabetic() || c == '_');
                    if named || decl.contains('*') {
                        result.push(' ');
                    }
                    result.push_str(&decl);
                }
                result
            }
        }
    }

    // Production methods (used by compiler proper)

    /// Check if type is an integer type (not complex)
    pub fn is_integer(&self, id: TypeId) -> bool {
        matches!(
            self.get(id).kind,
            TypeKind::Bool
                | TypeKind::Char
                | TypeKind::Short
                | TypeKind::Int
                | TypeKind::Long
                | TypeKind::LongLong
                | TypeKind::Int128
                | TypeKind::Enum
        )
    }

    /// Check if type is a floating point type (not complex)
    pub fn is_float(&self, id: TypeId) -> bool {
        matches!(
            self.get(id).kind,
            TypeKind::Float
                | TypeKind::Double
                | TypeKind::LongDouble
                | TypeKind::Float16
                | TypeKind::Float128
        )
    }

    /// What `_Alignof` answers for `id`: its alignment, matching GCC's rule
    /// where unwritten vector alignment (and any array, struct, or union
    /// alignment derived only from unwritten vector members) is capped at the
    /// target's `__BIGGEST_ALIGNMENT__`, while any user-written `aligned(N)`
    /// or `_Alignas(N)` is reported verbatim.
    pub fn alignof_value(&self, id: TypeId) -> Align {
        let typ = self.get(id);
        if let Some(explicit) = typ.explicit_align {
            return Align::of_bytes(u64::from(explicit));
        }
        let cap = Align::of_bytes(u64::from(self.biggest_alignment()));
        match typ.kind {
            TypeKind::Vector => self.align(id).min(cap),
            TypeKind::Array => typ.base.map_or(Align::ONE, |b| self.alignof_value(b)),
            TypeKind::Struct | TypeKind::Union => {
                let Some(comp) = typ.composite.as_deref() else {
                    return self.align(id);
                };
                let mut result = comp
                    .user_align
                    .map_or(Align::ONE, |a| Align::of_bytes(u64::from(a)));
                let mut zero_width_align = Align::ONE;
                for m in &comp.members {
                    if m.bit_width == Some(0) {
                        if self.unnamed_bitfields_align_aggregate() {
                            let written = m
                                .align
                                .written
                                .map_or(Align::ONE, |w| Align::of_bytes(u64::from(w)));
                            zero_width_align =
                                zero_width_align.max(self.alignof_value(m.typ).max(written));
                        }
                        continue;
                    }
                    let shapes =
                        !m.is_unnamed_bitfield() || self.unnamed_bitfields_align_aggregate();
                    if !shapes {
                        continue;
                    }
                    let base = if m.align.packed {
                        Align::ONE
                    } else {
                        self.alignof_value(m.typ)
                    };
                    let m_align = m
                        .align
                        .written
                        .map_or(base, |w| base.max(Align::of_bytes(u64::from(w))));
                    result = result.max(m_align);
                }
                // Respect `#pragma pack` capping `comp.align` while keeping
                // zero-width bit-field alignment on AAPCS64.
                let mut agg = result.min(comp.align).max(zero_width_align);
                if typ.modifiers.contains(TypeModifiers::ATOMIC) {
                    if let Some(own) =
                        Align::from_bytes(self.byte_size(id).get()).filter(|a| a.bytes() <= 16)
                    {
                        agg = agg.max(own);
                    }
                }
                agg
            }
            _ => self.align(id),
        }
    }

    /// The alignment a vector of `id`'s size has when none is written.
    ///
    /// It also keys the vector's carriers, whatever a written `aligned` made
    /// of the type: gcc passes a vector as its main variant, so a raised or
    /// lowered alignment moves no argument -- a `typedef v8si w
    /// __attribute__((aligned(64)))` starts where a `v8si` would, on a
    /// 32-byte boundary.
    fn natural_vector_align(&self, id: TypeId) -> u32 {
        self.natural_vector_align_of_size(self.byte_size(id))
    }

    /// The alignment a vector of `bytes` has when none is written: its
    /// width rounded up to a power of two, capped by the target.
    fn natural_vector_align_of_size(&self, bytes: ByteSize) -> u32 {
        bytes.get().next_power_of_two().min(self.vector_align_cap()) as u32
    }

    /// The most a vector aligns to when none is written; see
    /// [`Self::vector_of`]. On x86-64 that is the object-file maximum, 2^28
    /// bytes, where gcc stops too.
    fn vector_align_cap(&self) -> u64 {
        self.target.data_model().vector_align_cap
    }

    /// Is this a GNU `vector_size` type?
    pub fn is_vector(&self, id: TypeId) -> bool {
        self.kind(id) == TypeKind::Vector
    }

    /// A GNU vector of `count` elements of type `elem`.
    ///
    /// Its natural alignment is its width rounded up to a power of two --
    /// capped at sixteen on aarch64, and only at 2^28 on x86-64, where gcc
    /// lays a 32-byte vector out on a 32-byte boundary in a struct and
    /// realigns the stack to pass one, while `_Alignof` answers 16 for it
    /// (see [`Self::alignof_value`]). `explicit_align` is left `None` unless
    /// `aligned(n)` was actually written (`align: Some(n)`), so `_Alignof`
    /// can always tell a user-written `aligned(32)` from natural alignment.
    pub fn vector_of(&mut self, elem: TypeId, count: usize, align: Option<u32>) -> TypeId {
        let elem_count = ElemCount::from_usize(count);
        let natural =
            self.natural_vector_align_of_size(array_bytes(self.byte_size(elem), elem_count));
        let plain = self.intern(Type::vector(elem, elem_count));
        self.intern_vector_carriers(plain, elem, count, natural);
        match align {
            Some(written) => self.intern(Type {
                explicit_align: Some(written),
                ..Type::vector(elem, elem_count)
            }),
            None => plain,
        }
    }

    /// Make the carriers of the vector `vector` -- `count` lanes of `elem`,
    /// at its natural alignment `align` -- once.
    fn intern_vector_carriers(&mut self, vector: TypeId, elem: TypeId, count: usize, align: u32) {
        let bytes = self.byte_size(vector);
        if bytes.get() > 16 {
            self.intern_vector_memory_carrier(bytes, align);
        }
        if count == 1 && self.is_float(elem) {
            self.intern_vector_wrapper_carrier(vector, elem, align);
        }
        if bytes.get() <= 4 && self.is_float(elem) {
            self.intern_vector_stack_carrier(bytes, align);
        }
        if count > 1
            && bytes.get() <= 4
            && self.is_integer(elem)
            && !self.vector_widened.contains_key(&count)
        {
            let lane = self.unsigned_of_size(8 / count).unwrap_or(self.ulong_id);
            let widened = self.vector_of(lane, count, None);
            self.vector_widened.insert(count, widened);
        }
    }

    /// The vector of `vec`'s lane count whose lanes are widened to fill
    /// eight bytes -- `v2hi` as two `unsigned int`, `v4qi` as four `unsigned
    /// short` -- when `vec` is an integer vector of several lanes and four
    /// bytes or fewer: the shape clang returns such a vector in, in D0, on
    /// Darwin ([`crate::abi::Abi::vector_return_widened`]).
    pub fn vector_widened(&self, vec: TypeId) -> Option<TypeId> {
        let (elem, count) = self.vector_lanes(vec)?;
        if count < 2 || self.byte_size(vec).get() > 4 || !self.is_integer(elem) {
            return None;
        }
        self.vector_widened.get(&count).copied()
    }

    /// Make the wrapper carrier for one-lane floating vectors of `elem`,
    /// once; `vector` is one of them.
    fn intern_vector_wrapper_carrier(&mut self, vector: TypeId, elem: TypeId, align: u32) {
        let key = (self.float_lane_key(elem), align);
        if self.vector_wrapper_carriers.contains_key(&key) {
            return;
        }
        let bytes = self.byte_size(vector);
        let member = StructMember {
            name: StringId::EMPTY,
            typ: vector,
            offset: ByteSize::ZERO,
            bit_offset: None,
            bit_width: None,
            access_bytes: None,
            align: MemberAlign::NATURAL,
        };
        let composite = CompositeType {
            tag: None,
            members: vec![member],
            enum_constants: Vec::new(),
            size: bytes,
            align: Align::of_bytes(u64::from(align)),
            member_align: Align::of_bytes(u64::from(align)),
            user_align: None,
            is_complete: true,
            transparent: false,
            reverse_order: false,
            anon_id: None,
            tag_type: None,
        };
        let id = self.intern(Type {
            kind: TypeKind::Struct,
            composite: Some(Box::new(composite)),
            ..Default::default()
        });
        self.vector_wrapper_carriers.insert(key, id);
    }

    /// The struct holding nothing but a vector of type `vec`, when `vec` has
    /// one floating lane: System V classes such a vector MEMORY, as it does
    /// a struct holding one, and no scalar C type travels that way.
    pub fn vector_wrapper_carrier(&self, vec: TypeId) -> Option<TypeId> {
        let (elem, count) = self.vector_lanes(vec)?;
        if count != 1 || !self.is_float(elem) {
            return None;
        }
        let key = (self.float_lane_key(elem), self.natural_vector_align(vec));
        Some(self.vector_wrapper_carriers[&key])
    }

    /// Whether `id` is a carrier of [`Self::vector_wrapper_carrier`]. A
    /// struct the program declares holding such a vector is an ordinary
    /// composite.
    pub fn is_vector_wrapper_carrier(&self, id: TypeId) -> bool {
        self.vector_wrapper_carriers.values().any(|&c| c == id)
    }

    /// The floating kind and class of `elem`, as a stable key: one-lane
    /// vectors of `float` and of `_Float32` carry differently typed lanes.
    fn float_lane_key(&self, elem: TypeId) -> TypeId {
        let typ = self.get(elem);
        self.floating(typ.kind, typ.float_class)
    }

    /// Make the memory carrier for vectors of `bytes` and `align`, once.
    fn intern_vector_memory_carrier(&mut self, bytes: ByteSize, align: u32) {
        if !self.vector_memory_carriers.contains_key(&(bytes, align)) {
            let id = self.intern_byte_struct(bytes, align);
            self.vector_memory_carriers.insert((bytes, align), id);
        }
    }

    /// Make the stack carrier for floating vectors of `bytes` and `align`,
    /// once.
    fn intern_vector_stack_carrier(&mut self, bytes: ByteSize, align: u32) {
        if !self.vector_stack_carriers.contains_key(&(bytes, align)) {
            let id = self.intern_byte_struct(bytes, align);
            self.vector_stack_carriers.insert((bytes, align), id);
        }
    }

    /// A fresh struct of `bytes` and `align` holding nothing but bytes.
    fn intern_byte_struct(&mut self, bytes: ByteSize, align: u32) -> TypeId {
        let array = self.intern(Type::array(self.uchar_id, bytes.to_usize()));
        let member = StructMember {
            name: StringId::EMPTY,
            typ: array,
            offset: ByteSize::ZERO,
            bit_offset: None,
            bit_width: None,
            access_bytes: None,
            align: MemberAlign::NATURAL,
        };
        let composite = CompositeType {
            tag: None,
            members: vec![member],
            enum_constants: Vec::new(),
            size: bytes,
            align: Align::of_bytes(u64::from(align)),
            member_align: Align::of_bytes(u64::from(align)),
            user_align: None,
            is_complete: true,
            transparent: false,
            reverse_order: false,
            anon_id: None,
            tag_type: None,
        };
        self.intern(Type {
            kind: TypeKind::Struct,
            composite: Some(Box::new(composite)),
            ..Default::default()
        })
    }

    /// The struct a floating vector of type `vec`, four bytes or fewer, is
    /// passed as under gcc's AAPCS64: on the stack whatever registers are
    /// left, with every later general-register argument after it
    /// ([`crate::abi::ArgClass::Stacked`]) -- like no C type, so the
    /// carrier is a type of its own, recognised by identity
    /// ([`Self::is_vector_stack_carrier`]). A struct the program declares
    /// holding such a vector is an ordinary composite.
    pub fn vector_stack_carrier(&self, vec: TypeId) -> TypeId {
        self.vector_stack_carriers[&(self.byte_size(vec), self.natural_vector_align(vec))]
    }

    /// Whether `id` is a carrier of [`Self::vector_stack_carrier`].
    pub fn is_vector_stack_carrier(&self, id: TypeId) -> bool {
        self.vector_stack_carriers.values().any(|&c| c == id)
    }

    /// Whether `vec` is a floating vector of four bytes or fewer: the one
    /// shape no machine register width describes, so each convention has a
    /// rule of its own for it.
    pub fn is_small_float_vector(&self, vec: TypeId) -> bool {
        self.vector_lanes(vec)
            .is_some_and(|(lane, _)| self.is_float(lane) && self.byte_size(vec).get() <= 4)
    }

    /// The struct a vector of type `vec`, over sixteen bytes, is passed and
    /// returned as: gcc's conventions treat such a vector exactly as an
    /// aggregate of its size and alignment -- MEMORY class on System V, by
    /// reference on AAPCS64 and Win64, returned through a hidden pointer.
    pub fn vector_memory_carrier(&self, vec: TypeId) -> TypeId {
        self.vector_memory_carriers[&(self.byte_size(vec), self.natural_vector_align(vec))]
    }

    /// The element type and the number of elements of a vector type, or
    /// `None` for any other type.
    pub fn vector_lanes(&self, id: TypeId) -> Option<(TypeId, usize)> {
        if !self.is_vector(id) {
            return None;
        }
        let typ = self.get(id);
        Some((typ.base?, typ.extent.known()?.to_usize()))
    }

    /// The type of a comparison of two vectors of type `id`: as many lanes,
    /// each a signed integer as wide as `id`'s, holding -1 for true and 0 for
    /// false -- gcc's, which names an eight-byte lane `long`.
    pub fn vector_mask_type(&mut self, id: TypeId) -> TypeId {
        let Some((elem, count)) = self.vector_lanes(id) else {
            return self.int_id;
        };
        let lane = match self.byte_size(elem).get() {
            1 => self.schar_id,
            2 => self.short_id,
            4 => self.int_id,
            8 => self.long_id,
            _ => self.int128_id,
        };
        let mask = self.vector_of(lane, count, None);
        let mut typ = self.get(mask).clone();
        typ.modifiers |= TypeModifiers::VECTOR_MASK;
        self.intern(typ)
    }

    /// Is this the result type of a vector comparison? See
    /// [`TypeModifiers::VECTOR_MASK`].
    pub fn is_vector_mask(&self, id: TypeId) -> bool {
        self.get(id).modifiers.contains(TypeModifiers::VECTOR_MASK)
    }

    /// gcc's AdvSIMD builtin vector of `count` lanes of `lane` -- the type
    /// of `__Float32x4_t` for `float` and 4. The GNU vector of those lanes,
    /// marked [`TypeModifiers::ADVSIMD`]: the same layout, alignment and
    /// calling convention, and the same operators, but a type of its own.
    pub fn advsimd_vector(&mut self, lane: TypeId, count: usize) -> TypeId {
        let vector = self.vector_of(lane, count, None);
        let mut typ = self.get(vector).clone();
        typ.modifiers |= TypeModifiers::ADVSIMD;
        self.intern(typ)
    }

    /// The name gcc gives `id` when it is one of its AdvSIMD builtin vector
    /// types: `__Float32x4_t`, `__Uint8x16_t`. The name says what the lanes
    /// are -- signed or unsigned integers or floating -- how wide, and how
    /// many.
    pub fn advsimd_name(&self, id: TypeId) -> Option<String> {
        if !self.get(id).modifiers.contains(TypeModifiers::ADVSIMD) {
            return None;
        }
        let (lane, count) = self.vector_lanes(id)?;
        let family = if self.is_float(lane) {
            "Float"
        } else if self.is_unsigned(lane) {
            "Uint"
        } else {
            "Int"
        };
        let bits = self.byte_size(lane).get() * 8;
        Some(format!("__{family}{bits}x{count}_t"))
    }

    /// The type of gcc's SVE builtin type `name` (`__SVFloat32_t`), made on
    /// first use.
    ///
    /// An SVE vector's size is a run-time quantity, and c17 generates no
    /// SVE code, so the type is an incomplete structure no definition can
    /// complete: a declaration may name it -- glibc's `<math.h>` declares
    /// its SVE functions with it on aarch64 -- and anything needing its size
    /// is refused, by the incomplete-type rules or, where gcc words the
    /// fault for SVE, by [`Self::sve_name`]'s callers in gcc's words. Each
    /// name is a type of its own, as in gcc.
    pub fn sve_type(&mut self, name: &'static str) -> TypeId {
        if let Some(&(_, id, _)) = self.sve_types.iter().find(|(n, ..)| *n == name) {
            return id;
        }
        let anon = self.fresh_anon_id();
        let mut composite = CompositeType::incomplete(None);
        composite.anon_id = Some(anon);
        let id = self.intern(Type {
            kind: TypeKind::Struct,
            composite: Some(Box::new(composite)),
            ..Default::default()
        });
        self.sve_types.push((name, id, anon));
        id
    }

    /// The name of the SVE builtin type `id` is, qualifiers aside; `None`
    /// for any other type. See [`Self::sve_type`].
    pub fn sve_name(&self, id: TypeId) -> Option<&'static str> {
        let anon = self.get(id).composite.as_ref()?.anon_id?;
        self.sve_types
            .iter()
            .find(|&&(.., a)| a == anon)
            .map(|&(name, ..)| name)
    }

    /// Whether a vector comparison's mask of type `mask` assigns to the
    /// vector type `target`: integer lanes, as many and as wide.
    fn mask_assigns_to(&self, mask: TypeId, target: TypeId) -> bool {
        let (Some((ml, mn)), Some((tl, tn))) = (self.vector_lanes(mask), self.vector_lanes(target))
        else {
            return false;
        };
        self.is_vector_mask(mask)
            && mn == tn
            && self.is_integer(tl)
            && self.value_bits(ml) == self.value_bits(tl)
    }

    /// Whether the vectors `a` and `b` have as many lanes, of compatible
    /// types: gcc converts a value between two such vectors as by
    /// assignment even when they are distinct types -- an AdvSIMD builtin
    /// vector and the GNU vector of its lanes.
    fn vector_lanes_match(&self, a: TypeId, b: TypeId) -> bool {
        match (self.vector_lanes(a), self.vector_lanes(b)) {
            (Some((la, na)), Some((lb, nb))) => na == nb && self.types_compatible(la, lb),
            _ => false,
        }
    }

    /// Is this `__builtin_ms_va_list`, the one pointer `__builtin_va_arg`
    /// walks by the Microsoft x64 convention?
    pub fn is_ms_va_list(&self, id: TypeId) -> bool {
        let typ = self.get(id);
        typ.kind == TypeKind::Pointer && typ.modifiers.contains(TypeModifiers::MS_VA_LIST)
    }

    /// Check if type is a complex type (`_Complex` float or GNU `_Complex` int).
    pub fn is_complex(&self, id: TypeId) -> bool {
        self.kind(id) == TypeKind::Complex
    }

    /// Get the base element type for a complex type (e.g., `double` for
    /// `double _Complex`, `int` for `int _Complex`).
    /// Returns `id` unchanged if not complex.
    pub fn complex_base(&self, id: TypeId) -> TypeId {
        if self.kind(id) == TypeKind::Complex {
            self.base_type(id).unwrap_or(id)
        } else {
            id
        }
    }

    /// The pre-interned, unqualified type of the same kind and signedness, or
    /// `None` for a kind that has no such counterpart.
    ///
    /// Keyed on the *kind*, not on the id: `const long double` and a
    /// `long double` reached through a typedef are different `TypeId`s than
    /// `longdouble_id`, and an exact-id lookup misses both. That is how
    /// `__builtin_complex(7.0L, 8.0L)` came out `_Complex double` -- the
    /// lookup missed and took the fallback -- and built a 16-byte value for a
    /// 32-byte type.
    fn canonical_arithmetic_base(&self, id: TypeId) -> Option<TypeId> {
        let unsigned = self.is_unsigned(id);
        let typ = self.get(id);
        Some(match typ.kind {
            TypeKind::Float | TypeKind::Double | TypeKind::LongDouble => {
                self.floating(typ.kind, typ.float_class)
            }
            TypeKind::Float16 => self.float16_id,
            TypeKind::Float128 => self.float128_id,
            // GNU complex integers. Answering `id` here -- the complex type
            // itself -- made the base twice as wide as the half it describes,
            // so the two halves were read from the same address and the
            // imaginary store overran the object.
            // `char` asks the *modifiers*, not `is_unsigned`: plain `char` is
            // a third type distinct from both `signed char` and
            // `unsigned char`, and its signedness is the target's choice. On
            // a target where it is unsigned, `is_unsigned` would send plain
            // `char` to `uchar_id` and the round trip would no longer land
            // back where it started.
            TypeKind::Char => {
                let mods = self.get(id).modifiers;
                if mods.contains(TypeModifiers::UNSIGNED) {
                    self.uchar_id
                } else if mods.contains(TypeModifiers::SIGNED) {
                    self.schar_id
                } else {
                    self.char_id
                }
            }
            TypeKind::Short if unsigned => self.ushort_id,
            TypeKind::Short => self.short_id,
            TypeKind::Int if unsigned => self.uint_id,
            TypeKind::Int => self.int_id,
            TypeKind::Long if unsigned => self.ulong_id,
            TypeKind::Long => self.long_id,
            TypeKind::LongLong if unsigned => self.ulonglong_id,
            TypeKind::LongLong => self.longlong_id,
            TypeKind::Int128 if unsigned => self.uint128_id,
            TypeKind::Int128 => self.int128_id,
            _ => return None,
        })
    }

    /// Whether this is a complex type whose halves are floating-point.
    ///
    /// The backends want this, not [`Self::is_complex`]: what they mean by
    /// "complex" is "arrives in SSE registers", and a GNU `_Complex int`
    /// arrives in general ones. The linearizer wants `is_complex`, because
    /// what *it* means is "two halves at offsets, addressed rather than held",
    /// which is true of both families.
    pub fn is_complex_float(&self, id: TypeId) -> bool {
        self.is_complex(id) && !self.is_integer(self.complex_base(id))
    }

    /// Whether a complex type's two halves are integers rather than floats.
    ///
    /// The complex emit paths are written once and pick their opcodes from
    /// this: `_Complex int` addition is `Add`, not `FAdd`. Asking
    /// `is_complex` alone cannot tell them apart, and asking the base's kind
    /// at each site invited the two to disagree.
    pub fn is_complex_integer(&self, id: TypeId) -> bool {
        self.is_complex(id) && self.is_integer(self.complex_base(id))
    }

    /// The binary format a floating type is held and computed in on this
    /// target, or `None` if the type is not a floating one.
    ///
    /// `long double` is three different formats across the supported targets
    /// and two of them are 128 bits wide, so this is the only sound way to ask
    /// -- the width does not distinguish x87's 80-bit format from binary128.
    /// A complex type answers for its base, which is the format each of its
    /// two halves has.
    pub fn fp_format(&self, id: TypeId) -> Option<FpFormat> {
        Some(match self.get(id).kind {
            TypeKind::Float16 => FpFormat::Binary16,
            TypeKind::Float => FpFormat::Binary32,
            TypeKind::Double => FpFormat::Binary64,
            TypeKind::Float128 => FpFormat::Binary128,
            TypeKind::LongDouble => self.target.data_model().longdouble_format,
            TypeKind::Complex => return self.base_type(id).and_then(|b| self.fp_format(b)),
            _ => return None,
        })
    }

    /// The width of the integer machine mode gcc gives `id` -- QImode to
    /// TImode, 8 to 128 bits -- or `None` where gcc gives it a floating,
    /// complex or vector mode, or none (BLKmode). What gcc asks of a flag
    /// output's operand, which may therefore be an `__int128` or a small
    /// struct, union or array laid out as an integer.
    ///
    /// gcc's layout rules (`stor-layout.cc`): a struct whose one member fills
    /// it takes that member's mode (`struct { double d; }` is DFmode), a
    /// union only an integer one, and otherwise each is the integer mode of
    /// its size, unless a member has no mode; an array of one element takes
    /// the element's, and of more the integer mode of its size; a vector has
    /// a vector mode where the target has one -- x86-64 down to two bytes,
    /// aarch64 at eight and sixteen -- and is otherwise an integer.
    pub fn integer_mode_bits(&self, id: TypeId) -> Option<u32> {
        match self.machine_mode(id) {
            MachineMode::Int(bits) => Some(bits),
            MachineMode::Other | MachineMode::Blk => None,
        }
    }

    /// gcc's machine mode for `id`, as far as [`Self::integer_mode_bits`]
    /// needs it.
    fn machine_mode(&self, id: TypeId) -> MachineMode {
        let bits_of = |bytes: u64| match bytes {
            1 | 2 | 4 | 8 | 16 => MachineMode::Int(bytes as u32 * 8),
            _ => MachineMode::Blk,
        };
        if self.is_complex(id) || self.is_float(id) {
            return MachineMode::Other;
        }
        let bytes = self.byte_size(id).get();
        if self.is_vector(id) {
            let vector_mode = match self.target.arch {
                Arch::X86_64 => (2..=16).contains(&bytes),
                Arch::Aarch64 => bytes == 8 || bytes == 16,
            };
            return if vector_mode {
                MachineMode::Other
            } else {
                bits_of(bytes)
            };
        }
        match self.kind(id) {
            TypeKind::Array => {
                let elem = self.base_type(id).unwrap_or(id);
                match (self.array_extent(id), self.machine_mode(elem)) {
                    (ArrayExtent::Known(_), MachineMode::Blk) => MachineMode::Blk,
                    (ArrayExtent::Known(_), m) if bytes == self.byte_size(elem).get() => m,
                    (ArrayExtent::Known(_), _) => bits_of(bytes),
                    _ => MachineMode::Blk,
                }
            }
            TypeKind::Struct | TypeKind::Union => {
                let Some(comp) = self.composite(id).filter(|c| c.is_complete) else {
                    return MachineMode::Blk;
                };
                let mut whole = None;
                for m in &comp.members {
                    let size = self.byte_size(m.typ).get();
                    // A flexible array member has no size, and gcc then gives
                    // the struct no mode.
                    let flexible = self.kind(m.typ) == TypeKind::Array
                        && self.array_extent(m.typ) == ArrayExtent::Unknown;
                    let mode = self.machine_mode(m.typ);
                    if flexible || (mode == MachineMode::Blk && size != 0) {
                        return MachineMode::Blk;
                    }
                    if m.bit_width.is_none() && size == bytes {
                        whole = Some(mode);
                    }
                }
                let is_struct = self.kind(id) == TypeKind::Struct;
                match whole {
                    Some(m) if is_struct => m,
                    Some(m @ MachineMode::Int(_)) => m,
                    _ => bits_of(bytes),
                }
            }
            _ if self.is_integer(id)
                || matches!(self.kind(id), TypeKind::Pointer | TypeKind::Bool) =>
            {
                bits_of(bytes)
            }
            _ => MachineMode::Blk,
        }
    }

    /// The real type a floating complex `*` or `/` whose halves have type
    /// `base` is computed in, and the libgcc routine format that computes it;
    /// `None` if `base` is not a floating type.
    ///
    /// The type is `base` itself wherever `base`'s format has a routine, and
    /// otherwise the type the operands are widened to: `float`, for a
    /// `_Float16` base (see [`FpFormat::complex_routine_format`]).
    pub fn complex_routine_type(&self, base: TypeId) -> Option<(TypeId, ComplexRoutineFormat)> {
        let fmt = self.fp_format(base)?;
        let routine = fmt.complex_routine_format();
        let typ = if routine.format() == fmt {
            base
        } else {
            match routine {
                ComplexRoutineFormat::Binary32 => self.float_id,
                ComplexRoutineFormat::Binary64 => self.double_id,
                ComplexRoutineFormat::X87Extended => self.longdouble_id,
                ComplexRoutineFormat::Binary128 => self.float128_id,
            }
        };
        Some((typ, routine))
    }

    /// Get the complex type for a float base type (e.g., double → double _Complex)
    pub fn make_complex(&self, id: TypeId) -> TypeId {
        if self.is_complex(id) {
            return id;
        }
        // Through the canonical base, so a qualified or typedef'd type finds
        // its counterpart: the table is keyed by the pre-interned ids. The
        // fallback is for the non-arithmetic types that have no complex
        // counterpart at all and should never be asked.
        self.canonical_arithmetic_base(id)
            .and_then(|canon| self.complex_of.get(&canon).copied())
            .unwrap_or(self.complex_double_id)
    }

    /// Check if type is an arithmetic type (integer, float, or complex)
    pub fn is_arithmetic(&self, id: TypeId) -> bool {
        self.is_integer(id) || self.is_float(id) || self.is_complex(id)
    }

    /// How a type participates in an assignment.
    ///
    /// C17 6.3.2.1p3-4 converts an array to a pointer to its element and a
    /// function to a pointer to itself before anything else looks at it.
    /// Reported as a kind plus the referenced type rather than by interning a
    /// pointer, so a caller holding the table immutably can still ask.
    fn as_assigned(&self, id: TypeId) -> (TypeKind, Option<TypeId>) {
        if let Some(pointee) = self.decay_pointee(id) {
            return (TypeKind::Pointer, Some(pointee));
        }
        match self.kind(id) {
            TypeKind::Pointer => (TypeKind::Pointer, self.base_type(id)),
            other => (other, None),
        }
    }

    /// Whether two pointees, qualifiers aside, are `void` and a function
    /// type, in either order: the pairing outside the `void *` carve-out of
    /// 6.5.16.1p1, 6.5.9p2 and 6.5.15p3, which reach only object pointers.
    ///
    /// gcc accepts it in assignment, comparison and the conditional operator
    /// alike as an extension, objecting only under `-pedantic`, and POSIX
    /// needs it (`fp f = dlsym(h, "x");`), so every context asks this one
    /// question and reports through `diag::pedwarn`.
    pub fn pointees_pair_function_with_void(&self, a: TypeId, b: TypeId) -> bool {
        let (a, b) = (self.kind(a), self.kind(b));
        (a == TypeKind::Void && b == TypeKind::Function)
            || (a == TypeKind::Function && b == TypeKind::Void)
    }

    /// Check a value against the type it is being assigned to (C17
    /// 6.5.16.1p1). `None` means the assignment is allowed.
    ///
    /// The same constraints govern `return` and argument passing, which the
    /// standard defines as conversion "as if by assignment", so all three
    /// contexts ask this and differ only in how they word the answer.
    pub fn assignment_fault(
        &self,
        target: TypeId,
        value: TypeId,
        value_is_null_constant: bool,
    ) -> Option<AssignFault> {
        let (t_kind, t_pointee) = self.as_assigned(target);
        let (v_kind, v_pointee) = self.as_assigned(value);

        // A `void` expression has no value to assign.
        if v_kind == TypeKind::Void {
            return Some(AssignFault::Incompatible);
        }
        // Nothing is known about the target -- an earlier diagnostic already
        // fired, or this is a context the checker does not model.
        if t_kind == TypeKind::Void {
            return None;
        }

        let t_ptr = t_kind == TypeKind::Pointer;
        let v_ptr = v_kind == TypeKind::Pointer;
        let t_agg = matches!(t_kind, TypeKind::Struct | TypeKind::Union) || self.is_vector(target);
        let v_agg = matches!(v_kind, TypeKind::Struct | TypeKind::Union) || self.is_vector(value);

        // An aggregate assigns only from a compatible aggregate. Compared
        // through `types_compatible` rather than by TypeId, because struct and
        // union types are deliberately not deduplicated -- they have identity.
        if t_agg || v_agg {
            let ok = t_agg
                && v_agg
                && (self.types_compatible(target, value)
                    || self.mask_assigns_to(value, target)
                    || self.vector_lanes_match(target, value));
            return (!ok).then_some(AssignFault::Incompatible);
        }

        // A null pointer constant assigns to any pointer (6.5.16.1p1), and
        // `(void *)0` is one (6.3.2.3p3) -- so this has to be asked before the
        // pointer-to-pointer rules, not after them. It was read only in the
        // `t_ptr && !v_ptr` branch below, which a null constant that had
        // already decayed to `void *` never reaches. With glibc's
        // `#define NULL ((void *)0)` that made every `fp = NULL` on a function
        // pointer a "ISO C forbids ... function pointer and 'void *'"
        // diagnostic, and broke any -Werror build using function pointers.
        if value_is_null_constant && t_ptr {
            return None;
        }

        if t_ptr && v_ptr {
            let (Some(t_pointee), Some(v_pointee)) = (t_pointee, v_pointee) else {
                return None;
            };
            if self.address_space(t_pointee) != self.address_space(v_pointee) {
                return Some(AssignFault::AddressSpace);
            }
            // `void *` converts to and from any object pointer (6.5.16.1p1).
            //
            // "Object" is the whole of it: the carve-out does not reach a
            // function pointer, which is why `FP fp = dlsym(h, "x");` is a
            // constraint violation. It is only a pedantic warning because POSIX
            // requires that exact line to work (XSH `dlsym`) and gcc accepts
            // it in silence, objecting only under `-pedantic`.
            if self.pointees_pair_function_with_void(t_pointee, v_pointee) {
                return Some(AssignFault::FunctionPointerVoid);
            }
            if self.arrays_differ_in_qualifiers_only(t_pointee, v_pointee) {
                let t_quals = self.qualifiers_through_arrays(t_pointee);
                let v_quals = self.qualifiers_through_arrays(v_pointee);
                return Some(if t_quals.contains(v_quals) {
                    AssignFault::ArrayQualifiers
                } else {
                    AssignFault::ArrayQualifierDiscard
                });
            }
            let (t_void, v_void) = (
                self.kind(t_pointee) == TypeKind::Void,
                self.kind(v_pointee) == TypeKind::Void,
            );
            let mismatched = !(t_void || v_void) && !self.types_compatible(t_pointee, v_pointee);
            let sign_only = mismatched && self.differ_only_in_signedness(t_pointee, v_pointee);
            if mismatched && !sign_only {
                return Some(AssignFault::PointerMismatch);
            }
            // Compatible targets, or one of them `void`, but the assignment
            // must not silently gain write access: the target's qualifiers
            // have to include the source's (6.5.16.1p1 says so of both
            // cases), so `void *v = (const int *)p` is diagnosed too. gcc
            // asks this before signedness, and reports only the qualifier.
            let t_quals = self.qualifiers(t_pointee);
            let v_quals = self.qualifiers(v_pointee);
            if !t_quals.contains(v_quals) {
                return Some(AssignFault::QualifierDiscard);
            }
            return sign_only.then_some(AssignFault::PointerSign);
        }

        if t_ptr {
            // A null pointer constant is spelled as an integer, and is allowed.
            if value_is_null_constant {
                return None;
            }
            return Some(if self.is_integer(value) {
                AssignFault::PointerFromInteger
            } else {
                AssignFault::Incompatible
            });
        }

        if v_ptr {
            // `_Bool b = p` is explicitly permitted: it asks whether the
            // pointer is null.
            if t_kind == TypeKind::Bool {
                return None;
            }
            return Some(if self.is_integer(target) {
                AssignFault::IntegerFromPointer
            } else {
                AssignFault::Incompatible
            });
        }

        None
    }

    /// Are `a` and `b` one integer type but for signedness -- `char`,
    /// `signed char` and `unsigned char`, or `int` and `unsigned int`? gcc
    /// asks this of two incompatible pointer targets to tell its
    /// `-Wpointer-sign` from an incompatible pointer, comparing the
    /// unqualified types' signed and unsigned versions and their atomicity.
    /// An enumerated type and `_Bool` have no such counterpart here, as in
    /// gcc, and a pointer one level further down is incompatible outright.
    fn differ_only_in_signedness(&self, a: TypeId, b: TypeId) -> bool {
        let kind = self.kind(a);
        matches!(
            kind,
            TypeKind::Char
                | TypeKind::Short
                | TypeKind::Int
                | TypeKind::Long
                | TypeKind::LongLong
                | TypeKind::Int128
        ) && kind == self.kind(b)
            && self.is_atomic(a) == self.is_atomic(b)
    }

    /// The type an array or function has in an expression: C17 6.3.2.1p3-4
    /// converts an array to a pointer to its first element and a function to a
    /// pointer to itself. Every other type is its own.
    pub fn decayed(&mut self, typ: TypeId) -> TypeId {
        match self.decay_pointee(typ) {
            Some(pointee) => self.intern(Type::pointer(pointee)),
            None => typ,
        }
    }

    /// [`Self::decayed`] for a caller holding the table immutably, as the
    /// linearizer does: the pointer type when it has been interned, `void *`
    /// otherwise. Either has the kind, width and signedness of the pointer,
    /// which is everything a conversion of the value reads.
    ///
    /// Typed as itself, a function has no width and an array has its whole
    /// size, so a value converted from that type was converted from the
    /// wrong width -- `(long)f` kept 32 bits of the address.
    pub fn decayed_value(&self, typ: TypeId) -> TypeId {
        match self.decay_pointee(typ) {
            Some(pointee) => self.pointer_to(pointee),
            None => typ,
        }
    }

    /// Whether a value of this type is the address it decays to: an array or
    /// a function.
    pub fn decays(&self, typ: TypeId) -> bool {
        self.decay_pointee(typ).is_some()
    }

    /// What one step of pointer arithmetic on a value of type `typ` spans
    /// (C17 6.5.6p8-9): the type a pointer references, or the one an array or
    /// a function decays to a pointer to. `None` for a type that is not a
    /// pointer once decayed.
    ///
    /// Not [`Self::base_type`], which answers a function type's *return*
    /// type: `f + 1` stepped by `sizeof(int)` in a static initializer.
    pub fn arithmetic_pointee(&self, typ: TypeId) -> Option<TypeId> {
        match self.kind(typ) {
            TypeKind::Pointer => self.base_type(typ),
            _ => self.decay_pointee(typ),
        }
    }

    /// The function type a call through a callee of type `typ` calls: `typ`
    /// itself, or the pointed-to type for a call through a pointer (C17
    /// 6.5.2.2p1 allows either). `None` when that is not a function type --
    /// an implicit declaration, a diagnosed expression.
    pub fn callee_function_type(&self, typ: TypeId) -> Option<TypeId> {
        let func = match self.kind(typ) {
            TypeKind::Pointer => self.base_type(typ).unwrap_or(typ),
            _ => typ,
        };
        (self.kind(func) == TypeKind::Function).then_some(func)
    }

    /// What an array or a function decays to a pointer *to*: the element
    /// type, or the function type itself. `None` for a type that does not
    /// decay. The one statement of C17 6.3.2.1p3-4 that the decays above
    /// and assignment checking all read.
    fn decay_pointee(&self, typ: TypeId) -> Option<TypeId> {
        match self.kind(typ) {
            TypeKind::Array => Some(self.base_type(typ).unwrap_or(self.char_id)),
            TypeKind::Function => Some(typ),
            _ => None,
        }
    }

    /// Whether a value of this type is made of members/lanes/halves at offsets:
    /// a struct, union, array, vector, or complex number.
    pub fn is_aggregate_or_complex(&self, id: TypeId) -> bool {
        matches!(
            self.kind(id),
            TypeKind::Struct
                | TypeKind::Union
                | TypeKind::Array
                | TypeKind::Complex
                | TypeKind::Vector
        )
    }

    /// Check if type is a scalar type (arithmetic or pointer)
    pub fn is_scalar(&self, id: TypeId) -> bool {
        self.is_arithmetic(id) || self.get(id).kind == TypeKind::Pointer
    }

    /// Does this type, or anything inside it, carry `volatile`?
    ///
    /// A qualifier on a *member* makes that member's storage volatile (C17
    /// 6.7.3p7), but the object holding it is not itself volatile-qualified:
    /// `struct { volatile int v; int n; } s;` answers no to
    /// `modifiers(id).contains(VOLATILE)`, because that reports what was
    /// written on the struct. An optimizer asking whether it may move or drop
    /// an access to `s` has to ask this instead -- `loadfwd` forwarded a load
    /// of such a struct across a second copy of it, and `dse` would delete a
    /// store to one.
    ///
    /// A pointer is not followed: `volatile int *p` makes `*p` volatile, not
    /// `p`, and stopping there is also what keeps this finite, since a type
    /// can only contain itself through a pointer. An incomplete composite has
    /// no members to prove otherwise and answers yes, which is the answer
    /// that forbids rather than permits.
    pub fn contains_volatile(&self, id: TypeId) -> bool {
        if self.modifiers(id).contains(TypeModifiers::VOLATILE) {
            return true;
        }
        match self.kind(id) {
            TypeKind::Array | TypeKind::Vector | TypeKind::Complex => self
                .base_type(id)
                .is_some_and(|elem| self.contains_volatile(elem)),
            TypeKind::Struct | TypeKind::Union => match self.composite(id) {
                Some(c) if c.is_complete => c.members.iter().any(|m| self.contains_volatile(m.typ)),
                // An incomplete composite lists no members, which is not the
                // same as having none.
                _ => true,
            },
            _ => false,
        }
    }

    /// Is `id` `_Atomic`-qualified (C17 6.7.3)?
    pub fn is_atomic(&self, id: TypeId) -> bool {
        self.modifiers(id).contains(TypeModifiers::ATOMIC)
    }

    /// The top-level type qualifiers of `id` (C17 6.7.3p1).
    ///
    /// Only the qualifiers: `modifiers` answers with the declaration
    /// specifiers and the size and sign spellings mixed in, and every caller
    /// that wanted "is this `const`?" had to mask them off itself.
    pub fn qualifiers(&self, id: TypeId) -> TypeModifiers {
        self.modifiers(id) & Type::QUALIFIERS
    }

    /// The qualifiers of what `value` points to that what `target` points
    /// to lacks -- what an [`AssignFault::QualifierDiscard`] discards, or an
    /// [`AssignFault::ArrayQualifierDiscard`] of an array's elements --
    /// spelled as gcc spells them: `const volatile`.
    pub fn discarded_qualifiers(&self, target: TypeId, value: TypeId) -> String {
        let pointee_quals = |t: TypeId| {
            self.base_type(t).map_or(TypeModifiers::empty(), |p| {
                self.qualifiers_through_arrays(p)
            })
        };
        let lost = pointee_quals(value) - pointee_quals(target);
        [
            (TypeModifiers::CONST, "const"),
            (TypeModifiers::VOLATILE, "volatile"),
            (TypeModifiers::RESTRICT, "restrict"),
            (TypeModifiers::ATOMIC, "_Atomic"),
        ]
        .iter()
        .filter(|(bit, _)| lost.contains(*bit))
        .map(|&(_, word)| word)
        .collect::<Vec<_>>()
        .join(" ")
    }

    /// The version of `id` qualified with `quals` -- the "so-qualified
    /// version" of C17 6.5.2.3p3/p4.
    ///
    /// This is what a member access yields: `s.m` has the member's type plus
    /// the qualifiers of `s`, so a member of a `volatile` object is volatile
    /// and a member of a `const` object is not assignable. Without it a
    /// `volatile struct` read as an ordinary struct and DCE deleted the load.
    ///
    /// Qualifiers outside [`Type::QUALIFIERS`] are ignored, and a type that
    /// already carries all of them is returned unchanged -- so the common case
    /// of an unqualified object interns nothing. A composite is not
    /// deduplicated by [`Self::intern`] (it has identity), so qualifying one
    /// hands back a fresh `TypeId` each time; that is sound because
    /// compatibility of composites is decided by tag and members rather than
    /// by id, and it is rare enough not to matter -- only an access to a
    /// member of aggregate type, through a qualified object, reaches it.
    pub fn qualified_with(&mut self, id: TypeId, quals: TypeModifiers) -> TypeId {
        let add = quals & Type::QUALIFIERS;
        if add.is_empty() {
            return id;
        }
        // C17 6.7.3p10: where an array type is qualified, the *element type* is
        // so-qualified and the array is not. That is also how a declaration
        // records it -- `const int a[4]` puts the `const` on the element -- so
        // qualifying the array instead would leave `cs.arr[0]` an ordinary
        // `int`, which the subscript reads from the element type, and a write
        // to it would be accepted.
        // A vector is no array here: it is qualified itself, as gcc does.
        if self.kind(id) == TypeKind::Array {
            let Some(elem) = self.base_type(id) else {
                return id;
            };
            let qualified_elem = self.qualified_with(elem, add);
            if qualified_elem == elem {
                return id;
            }
            let mut array = self.get(id).clone();
            array.base = Some(qualified_elem);
            return self.intern(array);
        }
        if self.modifiers(id).contains(add) {
            return id;
        }
        let mut qualified = self.get(id).clone();
        qualified.modifiers |= add;
        self.intern(qualified)
    }

    /// The unqualified version of `id` (C17 6.3.2.1p2).
    ///
    /// Lvalue conversion drops the qualifiers, so this is the type of the
    /// *value* an lvalue yields: `volatile int v; v + 0` has type `int`, and
    /// nothing downstream may conclude from the sum's type that the addition
    /// touched a volatile object.
    ///
    /// The storage order goes with them: a value read out of a big-endian
    /// member is an ordinary number, and an rvalue that kept the order would
    /// make `__auto_type v = s.m;` a local stored back to front.
    pub fn unqualified(&mut self, id: TypeId) -> TypeId {
        let dropped = Type::QUALIFIERS.union(TypeModifiers::REVERSE_ORDER);
        if !self.modifiers(id).intersects(dropped) {
            return id;
        }
        let mut unqualified = self.get(id).clone();
        unqualified.modifiers.remove(dropped);
        self.intern(unqualified)
    }

    /// The version of `id` without its top-level qualifiers, if the table
    /// already holds one -- for a reader with the table shared, which
    /// cannot intern. The scalars, `int` and the rest, are always there --
    /// spelled `short` or `short int`, `signed` or not, a scalar met only
    /// qualified answers with the table's own; a tagged struct, union or
    /// enum answers with its tag's own type when that is unqualified. `None`
    /// otherwise: a type only ever met qualified.
    ///
    /// Unlike [`Self::unqualified`] this drops only the qualifiers, not the
    /// storage order.
    pub fn existing_unqualified(&self, id: TypeId) -> Option<TypeId> {
        if self.qualifiers(id).is_empty() {
            return Some(id);
        }
        let typ = self.get(id);
        if let Some(composite) = typ.composite.as_deref() {
            return composite
                .tag_type
                .filter(|&t| self.qualifiers(t).is_empty());
        }
        let find = |drop: TypeModifiers| {
            let mut plain = typ.clone();
            plain.modifiers.remove(drop);
            self.make_key(&plain)
                .and_then(|key| self.lookup.get(&key).copied())
        };
        // The size words only spell the kind, and `signed` is the default
        // for every integer but `char`.
        let mut spelling = TypeModifiers::SHORT | TypeModifiers::LONG | TypeModifiers::LONGLONG;
        if typ.kind != TypeKind::Char {
            spelling |= TypeModifiers::SIGNED;
        }
        find(Type::QUALIFIERS).or_else(|| find(Type::QUALIFIERS | spelling))
    }

    /// Is an object of type `id` stored in the byte order opposite to the
    /// target's? See [`TypeModifiers::REVERSE_ORDER`].
    pub fn reverses_storage(&self, id: TypeId) -> bool {
        self.modifiers(id).contains(TypeModifiers::REVERSE_ORDER)
    }

    /// The type a member declared as `id` has in a struct or union whose
    /// scalars are stored in the reverse of the target's byte order.
    ///
    /// gcc's rule: the order reaches the scalar members -- integers, enums,
    /// floating and complex types -- and the elements of an array of them,
    /// at any depth. It does not reach a pointer or a vector, which gcc does
    /// not count as scalars here, nor a struct or union, which has the order
    /// its own type was defined with.
    pub fn in_reverse_storage(&mut self, id: TypeId) -> TypeId {
        if self.kind(id) == TypeKind::Array {
            let Some(elem) = self.base_type(id) else {
                return id;
            };
            let reversed = self.in_reverse_storage(elem);
            if reversed == elem {
                return id;
            }
            let mut array = self.get(id).clone();
            array.base = Some(reversed);
            return self.intern(array);
        }
        if !self.is_arithmetic(id) || self.reverses_storage(id) {
            return id;
        }
        let mut reversed = self.get(id).clone();
        reversed.modifiers |= TypeModifiers::REVERSE_ORDER;
        self.intern(reversed)
    }

    /// `id` stored in the target's own byte order, through arrays: the
    /// inverse of [`Self::in_reverse_storage`]. An object declared from the
    /// type of a member -- `typeof (s.m) v;` -- is an ordinary object.
    pub fn in_native_storage(&mut self, id: TypeId) -> TypeId {
        if self.kind(id) == TypeKind::Array {
            let Some(elem) = self.base_type(id) else {
                return id;
            };
            let native = self.in_native_storage(elem);
            if native == elem {
                return id;
            }
            let mut array = self.get(id).clone();
            array.base = Some(native);
            return self.intern(array);
        }
        if !self.reverses_storage(id) {
            return id;
        }
        let mut native = self.get(id).clone();
        native.modifiers.remove(TypeModifiers::REVERSE_ORDER);
        self.intern(native)
    }

    /// The innermost element of an array type, or `id` itself.
    pub fn innermost_element(&self, id: TypeId) -> TypeId {
        match self.base_type(id) {
            Some(elem) if self.kind(id) == TypeKind::Array => self.innermost_element(elem),
            _ => id,
        }
    }

    /// Whether `id` is an unsigned integer type.
    ///
    /// Not the same question as "was the keyword `unsigned` written" -- see
    /// [`Self::spelled_unsigned`]. Two integer types carry no `UNSIGNED`
    /// modifier and are unsigned anyway:
    ///
    /// - `_Bool`: C17 6.2.5p6 lists it among the standard unsigned integer
    ///   types, and 6.3.1.2 confines its values to 0 and 1. It carries no
    ///   modifier because there is no `signed _Bool` to tell it apart from.
    /// - Plain `char`, where 6.2.5p15's implementation-defined choice is
    ///   unsigned. The modifier cannot be stamped on at intern time: `char`,
    ///   `signed char` and `unsigned char` are three distinct types, and the
    ///   modifier is what `TypeKey::Basic` deduplicates on, so that would
    ///   collapse two of them into one.
    pub fn is_unsigned(&self, id: TypeId) -> bool {
        let typ = self.get(id);
        match typ.kind {
            TypeKind::Bool => true,
            TypeKind::Char
                if !typ
                    .modifiers
                    .intersects(TypeModifiers::SIGNED | TypeModifiers::UNSIGNED) =>
            {
                self.target.plain_char == CharSignedness::Unsigned
            }
            _ => typ.modifiers.contains(TypeModifiers::UNSIGNED),
        }
    }

    /// Plain `char`'s signedness on the target this table describes.
    pub fn plain_char(&self) -> CharSignedness {
        self.target.plain_char
    }

    /// Whether the declaration of `id` spelled the keyword `unsigned`.
    ///
    /// A question about source text rather than about values, and the only one
    /// a caller that *reprints* a type should ask: plain `char` is an unsigned
    /// type on aarch64 Linux and is still written `char`, and `_Bool` is
    /// unsigned and is written neither way. Using [`Self::is_unsigned`] here would make
    /// a type printer say `unsigned char` for a declaration that says `char`.
    pub fn spelled_unsigned(&self, id: TypeId) -> bool {
        // An enum's `UNSIGNED` records the signedness of its integer type;
        // nothing spelled it, and `unsigned enum E` is not a type.
        let typ = self.get(id);
        typ.kind != TypeKind::Enum && typ.modifiers.contains(TypeModifiers::UNSIGNED)
    }

    /// The common type of two operands under the usual arithmetic conversions
    /// (C17 6.3.1.8) -- the type C converts both to before operating.
    ///
    /// It lives on the table rather than on one of its callers because four of
    /// them need it and only this one has no other state: the parser typing an
    /// expression, the linearizer lowering one, and the constant folder, which
    /// reaches a `&TypeTable` and nothing else.
    ///
    /// The ladder is by conversion **rank**, not by width: on LP64 `long` and
    /// `long long` are both 64 bits, so comparing `value_bits` would answer
    /// with whichever operand stood on the left, letting `l + ll` disagree
    /// with `ll + l`.
    pub fn common_type(&self, left: TypeId, right: TypeId) -> TypeId {
        // Pointers and the like reach here from comparisons, where there is
        // nothing to convert: the operands already have a common type. The
        // rules below are about arithmetic operands only.
        if !self.is_arithmetic(left) || !self.is_arithmetic(right) {
            // An operand with no value width -- an aggregate past 512 MiB --
            // counts as the wider. Only the order is asked, never a size.
            let left_wider = match (
                self.checked_value_bits(left),
                self.checked_value_bits(right),
            ) {
                (Some(l), Some(r)) => l >= r,
                (l, _) => l.is_none(),
            };
            return if left_wider { left } else { right };
        }

        // Complex is contagious: if either operand is complex the result is,
        // at the common type of the two real parts (C17 6.3.1.8p1).
        let complex = self.is_complex(left) || self.is_complex(right);

        // Ask about the real parts from here on. A complex type carries its
        // base's kind, so the floating tests below cannot tell `_Complex int`
        // from `int` -- and calling it floating, which is what asking
        // `is_complex` did, matched none of the floating kinds and fell
        // through to the `_Float16` default. `_Complex int * _Complex int`
        // came out `_Complex _Float16`: both operands were converted to half
        // precision and multiplied by `__muldc3`.
        let (left, right) = (self.complex_base(left), self.complex_base(right));

        let left_float = self.is_float(left);
        let right_float = self.is_float(right);
        if left_float || right_float {
            let (l, r) = (self.kind(left), self.kind(right));
            let either = |k| l == k || r == k;
            // Widest first. binary128 outranks x87 extended: equal in range,
            // wider in the significand. Both are _Float16 if nothing else,
            // which C23 keeps as itself.
            let kind = [
                TypeKind::Float128,
                TypeKind::LongDouble,
                TypeKind::Double,
                TypeKind::Float,
            ]
            .into_iter()
            .find(|&k| either(k))
            .unwrap_or(TypeKind::Float16);
            // Then, between two names for that format, the preferred one.
            let class = [left, right]
                .into_iter()
                .filter(|&t| self.kind(t) == kind)
                .map(|t| self.get(t).float_class)
                .max_by_key(|c| c.preference())
                .unwrap_or_default();
            let real = match kind {
                TypeKind::Float128 => self.float128_id,
                TypeKind::Float16 => self.float16_id,
                _ => self.floating(kind, class),
            };
            return if complex {
                self.complex_of.get(&real).copied().unwrap_or(real)
            } else {
                real
            };
        }

        // Integers -- including the halves of a GNU complex integer, whose
        // common type is complex-of-whatever the halves agree on. Every
        // `return` below goes through `pick_complex` for that reason.
        //
        // The promotions run first (C17 6.3.1.8p1) -- without them two
        // sub-`int` operands match none of the rules below and fall to the
        // unsigned case, so `unsigned char` arithmetic came out unsigned.
        let left = self.integer_promote(left);
        let right = self.integer_promote(right);
        let (left_unsigned, right_unsigned) = (self.is_unsigned(left), self.is_unsigned(right));

        // Same signedness: the higher rank, and nothing else to decide.
        if left_unsigned == right_unsigned {
            let real = if self.integer_rank(left) >= self.integer_rank(right) {
                left
            } else {
                right
            };
            return self.pick_complex(complex, real, self.make_complex(real));
        }

        // Mixed. C17 6.3.1.8 takes three more steps, and they need rank *and*
        // width, which are different questions: `long` and `long long` rank
        // apart at the same width, and that is what decides `unsigned long`
        // against `long long`.
        let (signed, unsigned) = if left_unsigned {
            (right, left)
        } else {
            (left, right)
        };
        if self.integer_rank(unsigned) >= self.integer_rank(signed) {
            // The unsigned type ranks at least as high, so everything converts
            // to it: `unsigned long` against `long` is `unsigned long`.
            return self.pick_complex(complex, unsigned, self.make_complex(unsigned));
        }
        if self.value_bits(signed) > self.value_bits(unsigned) {
            // The signed type holds every value of the unsigned one, so it
            // survives with its sign: `-1L / 2u` is `long`, not `unsigned
            // long`, and really is negative.
            return self.pick_complex(complex, signed, self.make_complex(signed));
        }
        // Lower rank but no room to spare -- `unsigned long` against `long
        // long`, both 64 bits. Neither can represent the other, so the answer
        // is the unsigned counterpart of the signed type.
        let real = self.unsigned_version(signed);
        self.pick_complex(complex, real, self.make_complex(real))
    }

    /// The integer conversion rank (C17 6.3.1.1p1), as an ordinal.
    ///
    /// Rank is not width. `long` and `long long` are both 64 bits on every
    /// target here and yet rank apart, which is exactly the case that made
    /// comparing `value_bits` return whichever operand came first.
    fn integer_rank(&self, id: TypeId) -> u8 {
        match self.kind(id) {
            TypeKind::Bool => 0,
            TypeKind::Char => 1,
            TypeKind::Short => 2,
            TypeKind::Int => 3,
            // An enumerated type has the rank of its compatible type
            // (6.3.1.1p1); one not yet completed has no other to go on.
            TypeKind::Enum => self
                .enum_compatible_type(id)
                .map_or(3, |int| self.integer_rank(int)),
            TypeKind::Long => 4,
            TypeKind::LongLong => 5,
            TypeKind::Int128 => 6,
            _ => 3,
        }
    }

    /// The unsigned type corresponding to a signed integer type.
    fn unsigned_version(&self, id: TypeId) -> TypeId {
        match self.kind(id) {
            TypeKind::Char => self.uchar_id,
            TypeKind::Short => self.ushort_id,
            TypeKind::Int => self.uint_id,
            TypeKind::Long => self.ulong_id,
            TypeKind::LongLong => self.ulonglong_id,
            TypeKind::Int128 => self.uint128_id,
            _ => id,
        }
    }

    /// One of a real/complex pair, by whether the result is complex.
    fn pick_complex(&self, complex: bool, real: TypeId, cplx: TypeId) -> TypeId {
        if complex {
            cplx
        } else {
            real
        }
    }

    /// Apply the integer promotions (C17 6.3.1.1p2).
    ///
    /// `_Bool`, `char` and `short` -- signed or unsigned -- all become `int`,
    /// which can represent every value of each of them. Every other type is
    /// returned unchanged.
    ///
    /// This lives on the type table rather than on one consumer because the
    /// promotions are a prerequisite of the usual arithmetic conversions
    /// (6.3.1.8p1), and both the parser and the linearizer compute those.
    pub fn integer_promote(&self, id: TypeId) -> TypeId {
        match self.kind(id) {
            TypeKind::Bool | TypeKind::Char | TypeKind::Short => self.int_id,
            // An enumerated type computes as the integer type it is
            // compatible with, as gcc's does: `e + 1` for an enum whose
            // members are all non-negative is `unsigned int`, not the enum.
            TypeKind::Enum => self
                .enum_compatible_type(id)
                .map_or(id, |int| self.integer_promote(int)),
            _ => id,
        }
    }

    /// The default argument promotions (C17 6.5.2.2p6): the type an argument
    /// with no parameter type to convert it to is passed as -- a variadic
    /// one, or any argument of a call without a prototype -- and so the type
    /// a definition with an identifier list receives each parameter as.
    ///
    /// The integer promotions, and `float` (with `_Float16`, as gcc passes
    /// it) to `double`. A complex type is left alone: `kind` answers its
    /// base's kind, and `float _Complex` is not a `float`.
    pub fn default_argument_promote(&self, id: TypeId) -> TypeId {
        // `_Float32` is not `float` and goes as itself (C23 6.5.2.2p6).
        // `TypeKind::Complex` falls through to `integer_promote`, which returns it unchanged.
        match self.kind(id) {
            TypeKind::Float if self.get(id).float_class == FloatClass::Standard => self.double_id,
            TypeKind::Float16 => self.double_id,
            _ => self.integer_promote(id),
        }
    }

    /// The width of a value of type `id`, when it has one: what an
    /// instruction operand or a register holding it is.
    ///
    /// `None` only for an aggregate past `u32::MAX` bits -- 512 MiB -- which
    /// has no value width: an object that large is only ever copied, and by a
    /// byte count, so ask [`Self::byte_size`] for its size. A function type
    /// has width zero; `void` has eight bits, as gcc's `void *` arithmetic
    /// steps by one byte.
    pub fn checked_value_bits(&self, id: TypeId) -> Option<Bits> {
        let typ = self.get(id);
        match typ.kind {
            // An aggregate's width is its object size, when that is small
            // enough to be one. An enumeration is as wide as the integer type
            // it was found to be compatible with (C17 6.7.2.2p4), which its
            // composite records as a size.
            TypeKind::Array
            | TypeKind::Vector
            | TypeKind::Struct
            | TypeKind::Union
            | TypeKind::Enum => self.byte_size(id).bits(),
            // A function has no value width, though `sizeof` gives it a byte.
            TypeKind::Function => Some(Bits::ZERO),
            _ => Some(Bits::new(self.scalar_bits(typ))),
        }
    }

    /// The width of a value of type `id`: [`Self::checked_value_bits`], for a
    /// type that has a value width -- every scalar, and every aggregate small
    /// enough to be held as a value. Asking it of a larger aggregate is an
    /// internal compiler error, rather than an answer that saturates and so
    /// gives a wrong byte count to whatever divides it.
    pub fn value_bits(&self, id: TypeId) -> Bits {
        match self.checked_value_bits(id) {
            Some(bits) => bits,
            None => panic!(
                "internal compiler error: an object of {} bytes has no value width",
                self.byte_size(id)
            ),
        }
    }

    /// The width in bits of a type that is neither an aggregate nor a
    /// function.
    fn scalar_bits(&self, typ: &Type) -> u32 {
        match typ.kind {
            // GCC extension: sizeof(void) = 1 for pointer arithmetic on void*.
            // Standard C leaves sizeof(void) undefined, but GCC and most code
            // assumes void* arithmetic works like char* (1 byte per unit).
            TypeKind::Void => 8,
            TypeKind::Bool => 8,
            TypeKind::Char => 8,
            TypeKind::Short => 16,
            TypeKind::Int => 32,
            TypeKind::Long => self.target.long_width,
            TypeKind::LongLong => 64,
            TypeKind::Int128 => 128,
            TypeKind::Float => 32,
            TypeKind::Double => 64,
            TypeKind::LongDouble => self.longdouble_size_bits(),
            TypeKind::Float16 => 16,
            TypeKind::Float128 => 128,
            TypeKind::Complex => {
                let base = typ
                    .base
                    .expect("internal compiler error: Complex type missing base");
                self.scalar_bits(self.get(base)) * 2
            }
            TypeKind::Pointer => self.target.pointer_width,
            TypeKind::VaList => self.va_list_size_bits(),
            TypeKind::Array
            | TypeKind::Vector
            | TypeKind::Struct
            | TypeKind::Union
            | TypeKind::Enum
            | TypeKind::Function => {
                panic!("internal compiler error: a {:?} is not a scalar", typ.kind)
            }
        }
    }

    /// The largest object c17 can describe: `PTRDIFF_MAX` bytes.
    ///
    /// An object is addressed by pointer arithmetic, and C17 6.5.6p9 makes the
    /// difference of two pointers into one object a `ptrdiff_t`, so an object
    /// larger than that cannot be indexed from end to end. It is gcc's bound
    /// too, and gcc accepts an object of exactly this size. `ptrdiff_t` is
    /// `long` on every target (`__PTRDIFF_TYPE__` in `arch/mod.rs`, and the
    /// type `p - q` is given), so the bound is read from that type's width
    /// rather than written down.
    ///
    /// Nothing inside the compiler is tighter. Struct layout runs in bits,
    /// because a bit-field's position is only expressible there, and it
    /// accumulates them in a `u128`, which no member list whose members are
    /// each describable can overflow; an array is sized in bytes directly.
    pub fn max_object_bytes(&self) -> ByteSize {
        let width = self.value_bits(self.long_id).get();
        ByteSize::new(u64::MAX >> (64 - (width - 1)))
    }

    /// The most bytes a stack frame -- one object in it, or all of them
    /// together -- can span: [`Self::max_object_bytes`], `PTRDIFF_MAX` on
    /// every target c17 has, less [`Self::FRAME_HEADROOM_BYTES`], rounded
    /// down to the sixteen bytes a frame is kept a multiple of.
    ///
    /// Both backends compute every frame quantity in `i64` and reach a
    /// displacement past 32 bits through a register (`movabsq` on x86-64,
    /// `movz`/`movk` on aarch64), as gcc does, so C's own bound is the
    /// frame's too; the headroom is what the prologue adds after the locals
    /// are laid out, reserved so that the sums after it cannot overflow. A
    /// constant rather than a method of the table, because the frame
    /// arithmetic that checks it has no table; a test asserts the agreement.
    /// gcc refuses a frame past `PTRDIFF_MAX` less 511 the same way.
    pub const MAX_FRAME_BYTES: i64 = (i64::MAX - Self::FRAME_HEADROOM_BYTES) & !15;

    /// What a prologue adds to a frame beyond its locals, bounded generously:
    /// the saved frame pointer and link register, every callee-saved general
    /// and floating-point register (at most 160 bytes on aarch64, 48 on
    /// x86-64), the variadic register save area (192 and 176), and the
    /// sixteen-byte roundings between them. The frame's over-alignment is not
    /// in here: it depends on the frame, and `arch::regalloc::grow_frame`
    /// reserves it separately.
    ///
    /// Reserving it once, where a frame is admitted, is what lets every sum
    /// after that stay in `i64` without a check of its own.
    pub const FRAME_HEADROOM_BYTES: i64 = 4096;

    /// The size of an object of type `id`: the answer `sizeof` gives.
    ///
    /// Counted in bytes throughout, never derived from a value width: a width
    /// stops at 512 MiB in a `u32`, and going through one made `sizeof` of a
    /// larger object answer that cap rather than its size.
    ///
    /// An array whose size overflows a `u64` is an internal compiler error:
    /// every array type is meant to be refused past
    /// [`Self::max_object_bytes`] before it is made.
    pub fn byte_size(&self, id: TypeId) -> ByteSize {
        let typ = self.get(id);
        match typ.kind {
            TypeKind::Struct | TypeKind::Union => {
                typ.composite.as_ref().map_or(ByteSize::ZERO, |c| c.size)
            }
            TypeKind::Enum => typ.composite.as_ref().map_or(ByteSize::new(4), |c| c.size),
            // GCC extension: a function type is 1 byte, as `void` is, so
            // `sizeof(f)` is 1 and a pointer to a function steps by one byte
            // -- `fp + 1`, `fp++`, and `fp - fq` dividing by this size. It is
            // an object size only: a function has no value width, and
            // `value_bits` still answers 0 for it.
            TypeKind::Function => ByteSize::new(1),
            TypeKind::Array | TypeKind::Vector => {
                let elem = typ.base.map_or(ByteSize::ZERO, |b| self.byte_size(b));
                // A variable or unknown extent has no size the type knows.
                array_bytes(elem, typ.extent.known().unwrap_or(ElemCount::ZERO))
            }
            _ => ByteSize::new(u64::from(Bits::new(self.scalar_bits(typ)).bytes_exact())),
        }
    }

    /// The alignment of type `id`.
    ///
    /// If the type has an explicit alignment (from typedef
    /// `__attribute__((aligned(N)))`), that takes precedence over the natural
    /// alignment.
    pub fn align(&self, id: TypeId) -> Align {
        let typ = self.get(id);
        // Explicit alignment from typedef __attribute__((aligned(N))) overrides natural
        if let Some(explicit) = typ.explicit_align {
            return Align::of_bytes(u64::from(explicit));
        }
        // C17 6.2.5p27 lets an atomic type have a different alignment from its
        // unqualified version, and it must: the hardware's atomic access at
        // width N requires N-byte alignment. At the struct's natural 4,
        // `_Atomic struct S8 { int a, b; }` gives aarch64 SIGBUS on the 8-byte
        // access, and x86-64 one that is not atomic across a cache line.
        //
        // gcc's rule, measured on both targets: a power-of-two size up to 16
        // aligns to its own size, anything else keeps its natural alignment.
        // The odd sizes are the ones with no lock-free access to align for.
        if typ.modifiers.contains(TypeModifiers::ATOMIC) {
            let own = Align::from_bytes(self.byte_size(id).get()).filter(|a| a.bytes() <= 16);
            if let Some(own) = own {
                return own.max(self.natural_align(id));
            }
        }
        self.natural_align(id)
    }

    /// The alignment a type inherently requires, ignoring any `explicit_align`
    /// already recorded on it and ignoring `_Atomic`.
    ///
    /// This is what an explicit alignment may not go below. Asking
    /// `align()` instead compares against whatever a *previous* attribute
    /// set, so a type carrying a derived alignment -- a `vector_size` array,
    /// which aligns to its own width -- could not then be given the smaller
    /// alignment the source asked for, though nothing inherent required the
    /// larger one.
    pub fn natural_align(&self, id: TypeId) -> Align {
        let typ = self.get(id);
        let bytes = match typ.kind {
            TypeKind::Void => 1,
            TypeKind::Bool | TypeKind::Char => 1,
            TypeKind::Short => 2,
            TypeKind::Int | TypeKind::Float => 4,
            TypeKind::Long => u64::from(self.target.long_width / 8),
            TypeKind::LongLong | TypeKind::Double => 8,
            TypeKind::Pointer => u64::from(self.target.pointer_width / 8),
            TypeKind::Int128 => 16,
            TypeKind::LongDouble => return self.longdouble_alignment(),
            TypeKind::Float16 => 2,
            TypeKind::Float128 => 16,
            TypeKind::Struct | TypeKind::Union => {
                return typ.composite.as_ref().map_or(Align::ONE, |c| c.align)
            }
            TypeKind::Enum => {
                return typ
                    .composite
                    .as_ref()
                    .map_or(Align::of_bytes(4), |c| c.align)
            }
            TypeKind::Array => return typ.base.map_or(Align::ONE, |b| self.align(b)),
            TypeKind::Complex => return typ.base.map_or(Align::ONE, |b| self.natural_align(b)),
            TypeKind::Vector => return Align::of_bytes(u64::from(self.natural_vector_align(id))),
            TypeKind::Function => 1,
            TypeKind::VaList => return self.va_list_alignment(),
        };
        Align::of_bytes(bytes)
    }

    // Target-dependent type size helpers

    /// The target these types were built for.
    pub fn target(&self) -> &Target {
        &self.target
    }

    /// The target's `__BIGGEST_ALIGNMENT__`; see
    /// [`Target::biggest_alignment`].
    pub fn biggest_alignment(&self) -> u32 {
        self.target.biggest_alignment()
    }

    /// The unqualified real floating type of `kind` and `class`: `float`,
    /// `_Float32x`, ... A class `kind` has no member of falls back to the
    /// standard type of that kind.
    pub fn floating(&self, kind: TypeKind, class: FloatClass) -> TypeId {
        let key = TypeKey::Basic(kind, 0, class);
        let standard = TypeKey::Basic(kind, 0, FloatClass::Standard);
        self.lookup
            .get(&key)
            .or_else(|| self.lookup.get(&standard))
            .copied()
            .expect("the real floating types are pre-interned")
    }

    /// Whether `_Float64x` exists here; see `arch::has_float64x`.
    pub fn has_float64x(&self) -> bool {
        crate::arch::has_float64x(&self.target)
    }

    /// The signed integer type matching `id`'s rank (for mixed-sign wide
    /// bit-field usual arithmetic conversions where the signed operand is
    /// strictly wider than the unsigned operand).
    pub fn signed_counterpart(&self, id: TypeId) -> TypeId {
        match self.kind(id) {
            TypeKind::Char => self.schar_id,
            TypeKind::Short => self.short_id,
            TypeKind::Int => self.int_id,
            TypeKind::Long => self.long_id,
            TypeKind::LongLong => self.longlong_id,
            TypeKind::Int128 => self.int128_id,
            _ => id,
        }
    }

    /// Whether `_Float128` (IEEE binary128) is available on this target.
    pub fn has_float128(&self) -> bool {
        crate::arch::has_float128(&self.target)
    }

    /// Whether GCC's `__float128` keyword and `__SIZEOF_FLOAT128__` exist on
    /// this target (x86-64 non-macOS only; on AArch64 use `_Float128`).
    pub fn has_gnu_float128(&self) -> bool {
        crate::arch::has_gnu_float128(&self.target)
    }

    /// Get long double size in bits from the target data model.
    fn longdouble_size_bits(&self) -> u32 {
        self.target.data_model().longdouble_bits
    }

    /// Get long double alignment in bytes from the target data model.
    fn longdouble_alignment(&self) -> Align {
        self.target.data_model().longdouble_align
    }

    /// Get va_list size in bits from the target data model.
    fn va_list_size_bits(&self) -> u32 {
        self.target.data_model().va_list_bits
    }

    /// Is `va_list` a plain pointer on this target, rather than an aggregate?
    pub fn va_list_is_pointer(&self) -> bool {
        self.target.data_model().va_list_is_pointer
    }

    /// Get va_list alignment in bytes from the target data model.
    fn va_list_alignment(&self) -> Align {
        self.target.data_model().va_list_align
    }

    /// The type an access to `name` yields, in an object of type `object`.
    ///
    /// C17 6.5.2.3p3/p4: the result of `s.m` and of `p->m` has the
    /// *so-qualified* version of the member's type, so a member of a
    /// `volatile` object is volatile and a member of a `const` object is not
    /// assignable. [`Self::find_member`] answers with the member's *declared*
    /// type, which is what every other caller of it wants -- an offset, a size,
    /// a bit-field's width -- so the rule lives here, beside it, rather than in
    /// each of the two expression forms that need it.
    ///
    /// For `p->m` the object is the pointee: `struct S *volatile p` qualifies
    /// the pointer, not what it points at.
    pub fn member_access_type(&mut self, object: TypeId, name: StringId) -> Option<TypeId> {
        let info = self.find_member(object, name)?;
        Some(self.subobject_type(info.typ, self.qualifiers(object) | info.quals))
    }

    /// The type of a subobject reached inside an object qualified with
    /// `inherited`: the declared type `declared`, so-qualified (C17
    /// 6.5.2.3p3/p4).
    ///
    /// The one place the rule is written. A member access, an initializer
    /// storing into a member of a `volatile` object, and a lookup through an
    /// anonymous `volatile` structure all reach a subobject the same way, and
    /// only [`Type::MEMBER_QUALIFIERS`] of what they pass through travel.
    pub fn subobject_type(&mut self, declared: TypeId, inherited: TypeModifiers) -> TypeId {
        self.qualified_with(declared, inherited & Type::MEMBER_QUALIFIERS)
    }

    /// Is `member` an anonymous structure or union (C17 6.7.2.1p13) -- one
    /// whose members are members of the containing aggregate?
    ///
    /// An unnamed member of structure or union type *with no tag*. An unnamed
    /// bit-field is padding, not an anonymous member.
    pub fn is_anonymous_aggregate(&self, member: &StructMember) -> bool {
        if member.name != StringId::EMPTY || member.bit_width.is_some() {
            return false;
        }
        let t = self.get(member.typ);
        matches!(t.kind, TypeKind::Struct | TypeKind::Union)
            && t.composite.as_ref().is_some_and(|c| c.tag.is_none())
    }

    /// Find a member in a struct/union type, including anonymous struct/union members
    /// C11 6.7.2.1p13: "An unnamed member of structure type with no tag is called an
    /// anonymous structure; an unnamed member of union type with no tag is called an
    /// anonymous union. The members of an anonymous structure or union are considered
    /// to be members of the containing structure or union."
    ///
    /// The `typ` this answers with is the member's *declared* type. An
    /// expression that accesses the member has the so-qualified version of it
    /// instead (C17 6.5.2.3p3/p4) -- see [`Self::member_access_type`], which is
    /// what the `.` and `->` operators go through.
    pub fn find_member(&self, id: TypeId, name: StringId) -> Option<MemberInfo> {
        self.find_member_recursive(id, name, ByteSize::ZERO)
    }

    /// Recursive helper for find_member that tracks base offset for anonymous members
    fn find_member_recursive(
        &self,
        id: TypeId,
        name: StringId,
        base_offset: ByteSize,
    ) -> Option<MemberInfo> {
        let composite = self.get(id).composite.as_ref()?;
        for member in &composite.members {
            if member.name == name {
                return Some(MemberInfo {
                    offset: base_offset.offset_by(member.offset),
                    typ: member.typ,
                    bit_offset: member.bit_offset,
                    bit_width: member.bit_width,
                    access_bytes: member.access_bytes,
                    quals: TypeModifiers::empty(),
                });
            }
            if self.is_anonymous_aggregate(member) {
                if let Some(mut found) = self.find_member_recursive(
                    member.typ,
                    name,
                    base_offset.offset_by(member.offset),
                ) {
                    found.quals |= self.qualifiers(member.typ) & Type::MEMBER_QUALIFIERS;
                    return Some(found);
                }
            }
        }
        None
    }

    /// Check if two types are compatible (for __builtin_types_compatible_p)
    ///
    /// Top-level qualifiers are ignored, which is what
    /// `__builtin_types_compatible_p` documents and what "compatible type"
    /// means of a whole object. They are *not* ignored below the top level:
    /// C17 6.7.6.1p2 requires two pointers to be identically qualified as well
    /// as to point at compatible types, so `char *` and `const char *` are
    /// different types.
    pub fn types_compatible(&self, id1: TypeId, id2: TypeId) -> bool {
        self.compatible(id1, id2, TopLevelQualifiers::Ignored, EnumMatch::Integer)
    }

    /// Do these two types denote the same type, as a typedef redefinition
    /// requires (C17 6.7p3)?
    ///
    /// Compatibility, minus the two allowances that make different types
    /// compatible: top-level qualifiers count, and an enumerated type is not
    /// its integer type. gcc rejects both `typedef int T; typedef const int T;`
    /// and `typedef enum E T; typedef unsigned T;`.
    pub fn types_same(&self, id1: TypeId, id2: TypeId) -> bool {
        self.compatible(
            id1,
            id2,
            TopLevelQualifiers::Significant,
            EnumMatch::Distinct,
        )
    }

    fn compatible(
        &self,
        id1: TypeId,
        id2: TypeId,
        quals: TopLevelQualifiers,
        enums: EnumMatch,
    ) -> bool {
        // Quick check: same TypeId means same type
        if id1 == id2 {
            return true;
        }
        if quals == TopLevelQualifiers::Significant && self.qualifiers(id1) != self.qualifiers(id2)
        {
            return false;
        }
        // C17 6.7.2.2p4: an enumerated type is compatible with its integer
        // type. The qualifiers have been settled above, so what is left is a
        // comparison of two unqualified integer types.
        if enums == EnumMatch::Integer {
            if let Some((a, b)) = self.enum_as_integer(id1, id2) {
                return self.compatible(a, b, TopLevelQualifiers::Ignored, enums);
            }
        }
        if !self.get(id1).compatible_ignoring_base(self.get(id2)) {
            return false;
        }
        // Then the referenced type and the parameter types, structurally
        // rather than by identity. Recursion terminates: `base` and parameter
        // chains shorten by one derivation at a time, and a struct's members
        // are compared as ids inside its composite rather than followed.
        //
        // The referenced type carries its qualifiers into the comparison --
        // that is the whole of 6.7.6.1p2 -- while a *parameter* does not:
        // 6.7.6.3p15 takes each parameter as having the unqualified version of
        // its declared type, so `void f(const int)` and `void f(int)` are one
        // type.
        let base_ok = match (self.get(id1).base, self.get(id2).base) {
            (Some(a), Some(b)) => self.compatible(a, b, TopLevelQualifiers::Significant, enums),
            (None, None) => true,
            _ => false,
        };
        if !base_ok {
            return false;
        }
        match (&self.get(id1).params, &self.get(id2).params) {
            (Some(a), Some(b)) => a
                .iter()
                .zip(b.iter())
                .all(|(&x, &y)| self.parameters_compatible(x, y, enums)),
            (Some(_), None) => self.prototype_matches_unprototyped(id1, enums),
            (None, Some(_)) => self.prototype_matches_unprototyped(id2, enums),
            (None, None) => true,
        }
    }

    /// Is the function type `proto`, which has a prototype, compatible with
    /// one of the same return type that has none (C17 6.2.7p3)?
    ///
    /// Only when a call through either would pass the same arguments: no
    /// ellipsis, and every parameter of a type the default argument
    /// promotions leave alone. `int (void)` and `int (double)` match `int ()`,
    /// while `int (char)` and `int (float)` -- whose arguments a call without
    /// a prototype passes as `int` and `double` -- do not.
    fn prototype_matches_unprototyped(&self, proto: TypeId, enums: EnumMatch) -> bool {
        let typ = self.get(proto);
        !typ.variadic
            && typ.params.iter().flatten().all(|&p| {
                let promoted = self.default_argument_promote(p);
                self.compatible(p, promoted, TopLevelQualifiers::Ignored, enums)
            })
    }

    /// An enumerated type meeting a type that is not one, with the enum
    /// replaced by the integer type it is compatible with; `None` for any
    /// other pairing.
    ///
    /// Two enums are left alone: different enumerated types are not
    /// compatible even when their integer types agree, and an enum meeting
    /// its own forward declaration is decided by its tag.
    fn enum_as_integer(&self, id1: TypeId, id2: TypeId) -> Option<(TypeId, TypeId)> {
        let is_enum = |id| self.kind(id) == TypeKind::Enum;
        match (is_enum(id1), is_enum(id2)) {
            (true, false) => Some((self.enum_compatible_type(id1)?, id2)),
            (false, true) => Some((id1, self.enum_compatible_type(id2)?)),
            _ => None,
        }
    }

    /// The integer type an enumerated type is compatible with (C17
    /// 6.7.2.2p4), or `None` for any other type and for an enum whose list
    /// has not been seen yet.
    ///
    /// The parser's `enum_underlying_type` makes the choice when the list
    /// closes, and records it as the enum's size and its `UNSIGNED` modifier
    /// -- the two things layout and arithmetic read. This reads them back. An
    /// eight-byte enum is `long`, as it is for gcc on LP64.
    pub fn enum_compatible_type(&self, id: TypeId) -> Option<TypeId> {
        let typ = self.get(id);
        if typ.kind != TypeKind::Enum {
            return None;
        }
        let composite = typ.composite.as_deref().filter(|c| c.is_complete)?;
        let unsigned = typ.modifiers.contains(TypeModifiers::UNSIGNED);
        let int = match (composite.size.get(), unsigned) {
            (1, false) => IntType::SChar,
            (1, true) => IntType::UChar,
            (2, false) => IntType::Short,
            (2, true) => IntType::UShort,
            (4, false) => IntType::Int,
            (4, true) => IntType::UInt,
            (8, false) => IntType::Long,
            (8, true) => IntType::ULong,
            _ => return None,
        };
        Some(self.int_type_id(int))
    }

    /// Are these two parameter types compatible?
    ///
    /// Ordinary compatibility, plus gcc's `transparent_union` rule: a
    /// parameter of a transparent union is passed as its first member, so a
    /// declaration using the union and one using that member describe the same
    /// function. glibc's own socket calls are written that way -- `sendto` is
    /// declared with `__CONST_SOCKADDR_ARG` and defined with
    /// `const struct sockaddr *` -- and refusing the pair reported
    /// "conflicting types" for a header and a source file that agree.
    fn parameters_compatible(&self, a: TypeId, b: TypeId, enums: EnumMatch) -> bool {
        if self.compatible(a, b, TopLevelQualifiers::Ignored, enums) {
            return true;
        }
        for (union_side, other) in [(a, b), (b, a)] {
            if let Some(member) = self.transparent_union_first_member(union_side) {
                if self.compatible(member, other, TopLevelQualifiers::Ignored, enums) {
                    return true;
                }
            }
        }
        false
    }

    /// Check if two types are compatible *and* identically qualified.
    ///
    /// `types_compatible` deliberately ignores top-level qualifiers, which is
    /// what `__builtin_types_compatible_p` documents. C17 6.7.3p10 is stricter:
    /// "for two qualified types to be compatible, both shall have the
    /// identically qualified version of a compatible type". `_Generic` needs
    /// the strict rule in both directions -- `int` and `const int` may coexist
    /// as associations because they are *not* compatible, and the `const int`
    /// association can never be selected because the controlling expression has
    /// been lvalue-converted to an unqualified type.
    pub fn types_compatible_qualified(&self, id1: TypeId, id2: TypeId) -> bool {
        self.compatible(
            id1,
            id2,
            TopLevelQualifiers::Significant,
            EnumMatch::Integer,
        )
    }

    /// The composite type of two compatible types (C17 6.2.7p3), carrying
    /// `a`'s qualifiers at every level where the two may differ only in
    /// derivation.
    ///
    /// An array of known size beats one of unknown size, a function with a
    /// prototype beats one without, and the referenced type, element type,
    /// return type and parameter types are composed in turn. Any other pair
    /// of compatible types has nothing to choose between, and is `a`.
    pub fn composite_type(&mut self, a: TypeId, b: TypeId) -> TypeId {
        if a == b || self.kind(a) != self.kind(b) {
            return a;
        }
        let mut composite = self.get(a).clone();
        let other = self.get(b).clone();
        match composite.kind {
            TypeKind::Pointer | TypeKind::Array | TypeKind::Function => {}
            _ => return a,
        }
        if let (Some(x), Some(y)) = (composite.base, other.base) {
            composite.base = Some(self.composite_type(x, y));
        }
        match composite.kind {
            // A known size wins, then a variable one (6.2.7p3).
            TypeKind::Array => {
                composite.extent = match (composite.extent, other.extent) {
                    (known @ ArrayExtent::Known(_), _) => known,
                    (_, known @ ArrayExtent::Known(_)) => known,
                    (ArrayExtent::Variable, _) | (_, ArrayExtent::Variable) => {
                        ArrayExtent::Variable
                    }
                    (ArrayExtent::Unknown, ArrayExtent::Unknown) => ArrayExtent::Unknown,
                };
            }
            TypeKind::Function => match (&composite.params, &other.params) {
                (None, Some(_)) => {
                    composite.params = other.params.clone();
                    composite.variadic = other.variadic;
                }
                (Some(x), Some(y)) if x.len() == y.len() => {
                    let (x, y) = (x.clone(), y.clone());
                    composite.params = Some(
                        x.iter()
                            .zip(&y)
                            .map(|(&p, &q)| self.composite_type(p, q))
                            .collect(),
                    );
                }
                _ => {}
            },
            _ => {}
        }
        self.intern(composite)
    }

    /// The address space an object of type `id` is in -- an array's is its
    /// elements'.
    pub fn address_space(&self, id: TypeId) -> AddressSpace {
        AddressSpace::of(self.qualifiers_through_arrays(id))
    }

    /// The address space the pointer type `id` points into; generic for
    /// anything that is not a pointer.
    pub fn pointee_address_space(&self, id: TypeId) -> AddressSpace {
        match self.kind(id) {
            TypeKind::Pointer => self
                .base_type(id)
                .map_or(AddressSpace::Generic, |p| self.address_space(p)),
            _ => AddressSpace::Generic,
        }
    }

    /// The qualifiers of `id`, where those of an array type are its element
    /// type's (C17 6.7.3p10): `const int[3]` is as `const` as `const int`.
    pub fn qualifiers_through_arrays(&self, id: TypeId) -> TypeModifiers {
        match self.kind(id) {
            TypeKind::Array => self
                .base_type(id)
                .map_or_else(TypeModifiers::empty, |e| self.qualifiers_through_arrays(e)),
            _ => self.qualifiers(id),
        }
    }

    /// Are `a` and `b` -- the targets of two pointers -- array types that are
    /// compatible but for the qualifiers of their elements? C2x makes an
    /// array exactly as qualified as its element type (6.2.5p28), so gcc
    /// takes `char (*)[19]` and `const char (*)[19]` as pointers to
    /// differently qualified versions of one type: they subtract and compare,
    /// and only `-pedantic` objects, since C17 calls the arrays different
    /// types.
    pub fn arrays_differ_in_qualifiers_only(&self, a: TypeId, b: TypeId) -> bool {
        self.kind(a) == TypeKind::Array
            && self.kind(b) == TypeKind::Array
            && !self.types_compatible(a, b)
            && self.compatible_through_array_qualifiers(a, b)
    }

    /// [`Self::types_compatible`], with the qualifiers of array elements set
    /// aside at every level of array derivation -- but not `_Atomic`, which
    /// gcc does not count among them: an `_Atomic int` element is of another
    /// type than an `int` one, its size and alignment free to differ.
    fn compatible_through_array_qualifiers(&self, a: TypeId, b: TypeId) -> bool {
        if self.kind(a) != TypeKind::Array || self.kind(b) != TypeKind::Array {
            return self.types_compatible(a, b) && self.is_atomic(a) == self.is_atomic(b);
        }
        self.get(a).compatible_ignoring_base(self.get(b))
            && match (self.base_type(a), self.base_type(b)) {
                (Some(x), Some(y)) => self.compatible_through_array_qualifiers(x, y),
                _ => false,
            }
    }

    /// The unqualified version of `id`, where an array's qualifiers are its
    /// element type's: the inverse of [`Self::qualified_with`], which puts a
    /// qualifier of an array on its elements.
    pub fn unqualified_through_arrays(&mut self, id: TypeId) -> TypeId {
        if self.kind(id) != TypeKind::Array {
            return self.unqualified(id);
        }
        let Some(elem) = self.base_type(id) else {
            return id;
        };
        let bare = self.unqualified_through_arrays(elem);
        if bare == elem {
            return id;
        }
        let mut array = self.get(id).clone();
        array.base = Some(bare);
        self.intern(array)
    }

    /// Compute struct layout with natural alignment
    /// Updates member offsets in place and returns (total_size, alignment),
    /// or `None` for a member list too large for its offsets and size to be
    /// counted in bytes -- one the caller refuses as too large.
    ///
    /// The System V ABI allocates every member from a running *bit* offset
    /// measured from the start of the struct. A bitfield takes the next free
    /// bits; its declared type contributes the size of the window the field
    /// may not straddle and the struct's alignment, but never an allocation of
    /// its own. An unnamed bit-field contributes the alignment, and reserves
    /// the window, only where [`Self::unnamed_bitfields_align_aggregate`]
    /// says so. So two bitfields of different declared types share a unit
    /// freely, and a bitfield reuses the padding left by the plain member
    /// before it.
    /// `pack_cap` is the `#pragma pack(n)` in force, if any. A struct-level
    /// `packed` is not a cap but a property of every member, so it arrives in
    /// each member's [`MemberAlign`]; [`Self::member_alignment`] is the one
    /// rule that combines the two.
    pub fn compute_struct_layout(
        &self,
        members: &mut [StructMember],
        pack_cap: Option<u32>,
    ) -> Option<(ByteSize, Align)> {
        // In bits, and in a `u128`: every member is at most `u64::MAX`
        // bytes, and no member list that fits in memory can overflow it, so
        // the layout of any member list is exact. A byte count derived from
        // it goes through `bytes_of`, which answers `None` past a `u64` --
        // and so does the layout, which the caller refuses as too large.
        let mut bit_offset = 0u128;
        let bytes_of = |bits: u128| u64::try_from(bits / 8).ok().map(ByteSize::new);
        let mut max_align = Align::ONE;
        // Alignment demanded by a zero-width bitfield, on the ABIs where one
        // demands any. Kept separate because packing does not reduce it.
        let mut zero_width_align = Align::ONE;
        // The furthest bit any access window reaches. Ordinary members never
        // reach past the running offset, but a window is a power-of-two span
        // that can, and the struct has to be large enough to hold it.
        let mut window_end = 0u128;

        for member in members.iter_mut() {
            let Some(bit_width) = member.bit_width else {
                let align = self.member_alignment(member, pack_cap);
                max_align = max_align.max(align);

                bit_offset = bit_offset.next_multiple_of(align_bits(align));
                member.offset = bytes_of(bit_offset)?;
                member.bit_offset = None;
                member.access_bytes = None;

                bit_offset += self.byte_size(member.typ).bit_count();
                continue;
            };

            let unit_bytes = self.byte_size(member.typ);
            let unit_bits = unit_bytes.bit_count();

            if bit_width == 0 {
                // C17 6.7.2.1p12: a zero-width bitfield forces the *next*
                // member to the next boundary of its declared type's storage
                // unit. Whether it also raises the enclosing struct's
                // alignment is the one point the two ABIs disagree on, and
                // 6.7.2.1p12 leaves it to them.
                //
                // The x86-64 psABI says it does not: `struct { char c;
                // int :0; char d; }` is 5 bytes, alignment 1. AAPCS64 says it
                // contributes its declared type's alignment, making the same
                // struct 8 bytes with alignment 4 -- and unlike an ordinary
                // member's, that contribution survives packing, so it is kept
                // out of `max_align` and applied afterwards. Both are gcc's
                // answers on the respective target; Apple arm64 gives the
                // x86-64 one (see `unnamed_bitfields_align_aggregate`).
                let align = self.zero_width_alignment(member);
                if self.unnamed_bitfields_align_aggregate() {
                    zero_width_align = zero_width_align.max(align);
                }
                bit_offset = bit_offset.next_multiple_of(unit_bits.max(align_bits(align)));
                member.offset = bytes_of(bit_offset)?;
                member.bit_offset = None;
                member.access_bytes = None;
                continue;
            }

            let align = self.member_alignment(member, pack_cap);
            // An unnamed field, on an ABI where its type does not shape the
            // aggregate, is placed by the same rules as any bit-field but is
            // padding as far as the aggregate is concerned: it neither aligns
            // it nor reserves a window -- nothing ever accesses the field --
            // so the size need only cover the bytes its bits touch. gcc makes
            // `struct { char a; long :3; char b; }` 3 bytes on x86-64.
            let shapes_aggregate =
                !member.is_unnamed_bitfield() || self.unnamed_bitfields_align_aggregate();
            if shapes_aggregate {
                max_align = max_align.max(align);
            }
            // An alignment written on the field places it, as it places any
            // member: `int b:3 __attribute__((aligned(8)))` starts at the
            // next 8-byte boundary, packed or not. So does one its type
            // carries from a typedef's `aligned`, unless packing drops it:
            // gcc puts `ai8 b:3` at 8 too. Without either, the rules below
            // place it.
            if member.align.written.is_some()
                || self.align(member.typ) > self.natural_align(member.typ)
            {
                bit_offset = bit_offset.next_multiple_of(align_bits(align));
            }

            let bit_width = u128::from(bit_width);
            if Self::packs_bitfield(member, pack_cap) {
                // Packed -- by `packed` on the field or its aggregate, or by
                // any pack cap -- the unit rule is switched off entirely, not
                // narrowed to the cap. `#pragma pack(2)` lets a 16-bit
                // field starting at bit 1 straddle both the 2- and the 4-byte
                // boundary, which is gcc's answer and the measurement that
                // rules out the narrowing reading. So the field takes the next
                // free bit, and its access span is exactly the bytes its own
                // bits touch: never wider than the object, so `window_end`
                // takes no contribution here.
                Self::place_in_own_bytes(member, bit_offset, bit_width)?;
            } else {
                // Advance only when the field would otherwise straddle a unit
                // boundary measured at the declared type's alignment (capped at
                // `sizeof(T)`). When an under-aligned typedef lowers alignment
                // below `sizeof(T)`, GCC checks straddling modulo `align(T)`
                // against `sizeof(T)` and accesses only the field's own bytes
                // without inflating the aggregate to a `sizeof(T)` window.
                let boundary_bits = align_bits(self.align(member.typ)).min(unit_bits);
                if bit_offset % boundary_bits + bit_width > unit_bits {
                    bit_offset = bit_offset.next_multiple_of(boundary_bits);
                }
                if shapes_aggregate && boundary_bits == unit_bits {
                    let offset_bits = bit_offset / unit_bits * unit_bits;
                    member.offset = bytes_of(offset_bits)?;
                    member.bit_offset = Some((bit_offset - offset_bits) as u32);
                    member.access_bytes = Some(unit_bytes.get() as u32);
                    window_end = window_end.max(offset_bits + unit_bits);
                } else {
                    Self::place_in_own_bytes(member, bit_offset, bit_width)?;
                }
            }

            bit_offset += bit_width;
        }

        let final_align = max_align.max(zero_width_align);
        // `window_end` is a multiple of 8, so rounding the larger of the two
        // up to the alignment is the byte round-up and the padding at once.
        let size_bits = bit_offset
            .max(window_end)
            .next_multiple_of(align_bits(final_align));
        Some((bytes_of(size_bits)?, final_align))
    }

    /// The alignment a struct or union member is laid out at, and contributes
    /// to its aggregate's: the one rule for `packed` (on the member or the
    /// whole aggregate), `_Alignas`/`aligned` written on the member, and
    /// `#pragma pack(n)`, in gcc's order.
    ///
    /// `packed` drops the type's alignment to 1 -- including an alignment the
    /// type itself carries from a typedef's `aligned`. An alignment written on
    /// the member then raises it, and never lowers it, so `aligned(1)` on an
    /// `int` member leaves it at 4. A pack cap lowers the result last, written
    /// alignment included, and never raises it: `#pragma pack(8)` leaves an
    /// int at 4. Every answer here is gcc's, the same on x86-64 and aarch64.
    pub fn member_alignment(&self, member: &StructMember, pack_cap: Option<u32>) -> Align {
        let base = if member.align.packed {
            Align::ONE
        } else {
            self.align(member.typ)
        };
        let raised = member
            .align
            .written
            .map_or(base, |w| base.max(Align::of_bytes(u64::from(w))));
        pack_cap.map_or(raised, |cap| raised.min(Align::of_bytes(u64::from(cap))))
    }

    /// Record a bit-field at `bit_offset` as spanning exactly the bytes its
    /// own bits touch: the first of them is its offset, and its bit offset
    /// within that byte is below 8.
    ///
    /// `None` when the offset does not fit a `u64` byte count, as
    /// [`Self::compute_struct_layout`] answers for the whole member list.
    fn place_in_own_bytes(
        member: &mut StructMember,
        bit_offset: u128,
        bit_width: u128,
    ) -> Option<()> {
        let within = bit_offset % 8;
        member.offset = ByteSize::from_bit_count(bit_offset - within)?;
        member.bit_offset = Some(within as u32);
        member.access_bytes = Some((within + bit_width).div_ceil(8) as u32);
        Some(())
    }

    /// The boundary a zero-width bit-field forces the next member to, in
    /// bytes, beyond its storage unit: its type's alignment, raised by any
    /// alignment written on it. Packing lowers neither -- gcc leaves
    /// `int :0 __attribute__((aligned(8)))` at an 8-byte boundary under
    /// `#pragma pack(1)` -- and it is also what the field contributes to its
    /// aggregate's alignment where [`Self::unnamed_bitfields_align_aggregate`].
    fn zero_width_alignment(&self, member: &StructMember) -> Align {
        let written = member
            .align
            .written
            .map_or(Align::ONE, |w| Align::of_bytes(u64::from(w)));
        self.align(member.typ).max(written)
    }

    /// Whether an unnamed bit-field's declared type shapes its aggregate:
    /// raises the struct's or union's alignment to its own -- zero-width or
    /// not, and through packing for a zero-width one -- and reserves the
    /// `sizeof(T)` window a named field would be accessed through.
    ///
    /// The x86-64 psABI says it does not ("unnamed bit-fields' types do not
    /// affect the alignment of a structure or union"), on Linux and Darwin
    /// alike. AAPCS64 says it does, and gcc follows it on aarch64 Linux.
    /// Apple arm64 does not: clang's `DarwinAArch64TargetInfo` turns
    /// `UseZeroLengthBitfieldAlignment` off, and with it off
    /// `ItaniumRecordLayoutBuilder::LayoutBitField` drops an anonymous
    /// bit-field's alignment from the record -- the x86-64 answer.
    pub fn unnamed_bitfields_align_aggregate(&self) -> bool {
        self.target.data_model().unnamed_bitfields_align_aggregate
    }

    /// Whether a bit-field is laid out packed -- at the next free bit, through
    /// an access span of exactly the bytes it touches -- rather than by the
    /// unit rule. Any packing does it, `#pragma pack(n)` at any `n` included.
    fn packs_bitfield(member: &StructMember, pack_cap: Option<u32>) -> bool {
        member.align.packed || pack_cap.is_some()
    }

    /// Get the number of interned types
    #[allow(clippy::len_without_is_empty)]
    pub fn len(&self) -> usize {
        self.types.len()
    }

    /// Compute union layout (all members at offset 0)
    /// Returns (total_size, alignment), or `None` for a size that does not
    /// fit a `u64` byte count.
    /// Members are aligned by [`Self::member_alignment`], as in a struct. A
    /// union's size still follows its widest member; only the alignment, and
    /// so the trailing padding, can change.
    pub fn compute_union_layout(
        &self,
        members: &mut [StructMember],
        pack_cap: Option<u32>,
    ) -> Option<(ByteSize, Align)> {
        let mut max_size = ByteSize::ZERO;
        let mut max_align = Align::ONE;
        // As in a struct: a zero-width bitfield's alignment demand, where the
        // ABI makes one, is not capped by packing.
        let mut zero_width_align = Align::ONE;

        for member in members.iter_mut() {
            member.offset = ByteSize::ZERO;
            // Every union member starts at bit zero, but a bitfield still has
            // to be recorded as one: without a width the accessors read and
            // write the whole declared type, so `union { int a:4; unsigned b; }`
            // with `b` set to 15 read `a` back as 15 rather than -1.
            //
            // A member that is not a bitfield is stated to have no bit offset
            // and no storage unit, rather than left as it was found: this
            // computes a layout, so every field of it is an output, and
            // `compute_struct_layout` clears the same two for the same reason.
            // An unnamed bit-field, where the ABI ignores its type, is
            // padding: as in a struct it spans only the bytes its bits touch
            // and adds no alignment, so gcc makes `union { int :20; char c; }`
            // three bytes on x86-64.
            let shapes_aggregate =
                !member.is_unnamed_bitfield() || self.unnamed_bitfields_align_aggregate();
            let own_bytes = !shapes_aggregate || Self::packs_bitfield(member, pack_cap);
            if let Some(w) = member.bit_width.filter(|w| *w > 0) {
                member.bit_offset = Some(0);
                // Packed, the span is the bytes the field's own bits touch, as
                // in a struct: `packed union { unsigned a:20; char c; }` is 3
                // bytes under gcc, not 4. Unpacked the two spellings coincide
                // on both targets, and gating on the cap keeps that output
                // bit-identical.
                member.access_bytes = Some(if own_bytes {
                    w.div_ceil(8)
                } else {
                    self.byte_size(member.typ).get() as u32
                });
            } else {
                member.bit_offset = None;
                member.access_bytes = None;
            }

            // A zero-width bitfield is not an object: it occupies no storage
            // and so contributes neither size nor alignment to the union --
            // gcc makes `union { char c; int :0; }` one byte. The boundary it
            // forces in a struct has no meaning in a union, where every member
            // starts at bit zero.
            if member.bit_width == Some(0) {
                // Except on AAPCS64, where it still demands its type's
                // alignment -- and, as in a struct, packing does not suppress
                // that. The union's size follows from the rounding.
                if self.unnamed_bitfields_align_aggregate() {
                    zero_width_align = zero_width_align.max(self.zero_width_alignment(member));
                }
                continue;
            }

            // A packed bit-field contributes only the bytes it occupies, which
            // is what makes `packed union { unsigned a:20; char c; }` three
            // bytes rather than four.
            let member_size = match member.bit_width {
                Some(w) if own_bytes => ByteSize::new(u64::from(w.div_ceil(8))),
                _ => self.byte_size(member.typ),
            };
            max_size = max_size.max(member_size);
            if shapes_aggregate {
                max_align = max_align.max(self.member_alignment(member, pack_cap));
            }
        }

        let max_align = max_align.max(zero_width_align);
        // `None` past a `u64`, as for a struct: the caller refuses the union
        // as too large, and rounding must not wrap it small first.
        Some((max_size.align_up(max_align)?, max_align))
    }
}

#[cfg(test)]
mod tests {
    use super::{Align, ByteSize, ElemCount};
    use crate::target::Os;

    /// A layout's size and alignment as raw byte counts, for a member list
    /// small enough to have one.
    fn raw_layout(layout: Option<(ByteSize, Align)>) -> (u64, u64) {
        let (size, align) = layout.expect("a describable member list");
        (size.get(), align.bytes())
    }

    /// A bit-field's own bytes: from the byte its first bit is in to the
    /// byte its last bit is in, never empty -- narrower than the access span,
    /// which covers bytes other members own.
    #[test]
    fn a_bitfield_owns_the_bytes_its_bits_reach() {
        use super::{own_bit_bytes, Bitfield};
        assert_eq!(own_bit_bytes(ByteSize::new(4), 0, 1), 4..5);
        assert_eq!(
            own_bit_bytes(ByteSize::new(4), 7, 2),
            4..6,
            "straddles a byte boundary"
        );
        assert_eq!(own_bit_bytes(ByteSize::new(4), 8, 8), 5..6);
        assert_eq!(
            own_bit_bytes(ByteSize::ZERO, 3, 0),
            0..1,
            "zero width still names a byte"
        );
        let bf = Bitfield::from_parts(ByteSize::new(8), Some(12), Some(4), Some(4)).unwrap();
        assert_eq!(bf.own_bytes(), 9..10);
        assert_eq!(
            Bitfield::from_parts(ByteSize::new(8), Some(0), Some(0), Some(4)),
            None,
            "zero width"
        );
        assert_eq!(
            Bitfield::from_parts(ByteSize::new(8), None, None, None),
            None,
            "not a bit-field"
        );
    }

    /// `_Complex __int128` has `TypeKind::Complex`, never `TypeKind::Int128`,
    /// so `kind(t) == TypeKind::Int128` is exclusively plain 128-bit integers.
    #[test]
    fn complex_int128_has_complex_kind() {
        let mut types = TypeTable::new(&crate::target::Target::host());
        let plain = types.int128_id;
        let complex = types.intern(Type::complex(types.int128_id));
        assert_eq!(types.kind(plain), TypeKind::Int128);
        assert_eq!(types.kind(complex), TypeKind::Complex);
        assert_eq!(types.complex_base(complex), plain);
        assert!(!types.is_integer(complex));
        assert!(!types.is_float(types.complex_double_id));
        assert_eq!(types.kind(types.complex_double_id), TypeKind::Complex);
    }

    /// `volatile` anywhere inside, and nothing through a pointer.
    ///
    /// The qualifier on a member is recorded on `StructMember::typ`, not on
    /// the aggregate, so `modifiers()` of the struct cannot see it -- which is
    /// how `loadfwd` came to forward a load of such a struct across a second
    /// copy of it.
    #[test]
    fn contains_volatile_looks_inside_but_not_through_a_pointer() {
        let mut types = TypeTable::new(&crate::target::Target::host());
        let int = types.int_id;
        let vol_int = types.intern(Type::with_modifiers(TypeKind::Int, TypeModifiers::VOLATILE));
        let member = |typ| StructMember {
            name: StringId::EMPTY,
            typ,
            offset: ByteSize::ZERO,
            bit_offset: None,
            bit_width: None,
            access_bytes: None,
            align: MemberAlign::NATURAL,
        };
        let composite = |members| CompositeType {
            tag: None,
            members,
            enum_constants: Vec::new(),
            size: ByteSize::new(8),
            align: Align::of_bytes(4),
            member_align: Align::of_bytes(4),
            user_align: None,
            is_complete: true,
            transparent: false,
            reverse_order: false,
            anon_id: None,
            tag_type: None,
        };

        // The plain scalars.
        assert!(!types.contains_volatile(int));
        assert!(types.contains_volatile(vol_int));

        // A member carries it to the aggregate, in a struct and in a union.
        let plain_struct = types.intern(Type::struct_type(composite(vec![member(int)])));
        let vol_struct = types.intern(Type::struct_type(composite(vec![
            member(int),
            member(vol_int),
        ])));
        assert!(!types.contains_volatile(plain_struct));
        assert!(types.contains_volatile(vol_struct));
        let vol_union = types.intern(Type::union_type(composite(vec![member(vol_int)])));
        assert!(types.contains_volatile(vol_union));

        // Through another level of nesting, and through an array of them.
        let nested = types.intern(Type::struct_type(composite(vec![member(vol_struct)])));
        assert!(types.contains_volatile(nested));
        let arr = types.intern(Type::array(vol_struct, 4));
        assert!(types.contains_volatile(arr));
        let plain_arr = types.intern(Type::array(plain_struct, 4));
        assert!(!types.contains_volatile(plain_arr));

        // But not through a pointer: `volatile int *p` makes `*p` volatile,
        // not `p`, and a pointer is the only way a type reaches itself.
        let ptr = types.intern(Type::pointer(vol_struct));
        assert!(!types.contains_volatile(ptr));
        let ptr_to_vol_int = types.intern(Type::pointer(vol_int));
        assert!(!types.contains_volatile(ptr_to_vol_int));

        // An incomplete composite has nothing to prove itself with, and
        // answers the way that forbids an optimization.
        let opaque = types.intern(Type::struct_type(CompositeType::incomplete(None)));
        assert!(types.contains_volatile(opaque));
    }

    /// `qualifiers`, `qualified_with` and `unqualified` on the same type.
    ///
    /// The pair has to be exact inverses on the top-level qualifiers and to
    /// leave everything else -- the kind, the size spellings, the storage
    /// class -- alone, because they are what forms and unforms the
    /// so-qualified type of a member access.
    #[test]
    fn qualifying_a_type_adds_and_removes_only_the_qualifiers() {
        let mut types = TypeTable::new(&crate::target::Target::host());
        let int = types.int_id;
        assert!(types.qualifiers(int).is_empty());

        // Adding, one qualifier at a time and then both.
        let vol = types.qualified_with(int, TypeModifiers::VOLATILE);
        assert_eq!(types.qualifiers(vol), TypeModifiers::VOLATILE);
        assert_eq!(types.kind(vol), TypeKind::Int);
        assert_eq!(types.value_bits(vol).get(), types.value_bits(int).get());
        let cv = types.qualified_with(vol, TypeModifiers::CONST);
        assert_eq!(
            types.qualifiers(cv),
            TypeModifiers::CONST | TypeModifiers::VOLATILE
        );

        // Interned, so the same request answers with the same id -- and a type
        // that already carries the qualifier is returned untouched.
        assert_eq!(types.qualified_with(int, TypeModifiers::VOLATILE), vol);
        assert_eq!(types.qualified_with(vol, TypeModifiers::VOLATILE), vol);
        assert_eq!(types.qualified_with(int, TypeModifiers::empty()), int);

        // Nothing outside `Type::QUALIFIERS` travels: a storage class is a
        // property of a declaration, not of a type.
        assert_eq!(types.qualified_with(int, TypeModifiers::STATIC), int);

        // And back down again.
        assert_eq!(types.unqualified(cv), int);
        assert_eq!(types.unqualified(vol), int);
        assert_eq!(types.unqualified(int), int);

        // A qualifier below the top level is not a top-level qualifier:
        // `volatile int *` is an ordinary pointer.
        let ptr_to_vol = types.intern(Type::pointer(vol));
        assert!(types.qualifiers(ptr_to_vol).is_empty());
        assert_eq!(types.unqualified(ptr_to_vol), ptr_to_vol);

        // Qualifying an array qualifies its element type (C17 6.7.3p10), at
        // every level, and the array itself stays unqualified -- which is what
        // a subscript of it then reads.
        let arr = types.intern(Type::array(int, 4));
        let const_arr = types.qualified_with(arr, TypeModifiers::CONST);
        assert!(types.qualifiers(const_arr).is_empty());
        let elem = types.base_type(const_arr).expect("element type");
        assert_eq!(types.qualifiers(elem), TypeModifiers::CONST);
        let rows = types.intern(Type::array(arr, 2));
        let vol_rows = types.qualified_with(rows, TypeModifiers::VOLATILE);
        let row = types.base_type(vol_rows).expect("row type");
        let cell = types.base_type(row).expect("cell type");
        assert_eq!(types.qualifiers(cell), TypeModifiers::VOLATILE);
        assert!(types.contains_volatile(vol_rows));
    }

    /// C17 6.5.2.3p3/p4: a member access has the *so-qualified* version of the
    /// member's type.
    ///
    /// `find_member` answers with the declared type, which is what an offset or
    /// a width is read from; the access has the object's qualifiers as well,
    /// which is what makes a member of a `volatile` object volatile and a
    /// member of a `const` object unassignable.
    #[test]
    fn a_member_access_is_qualified_by_the_object() {
        let mut types = TypeTable::new(&crate::target::Target::host());
        let mut idents = crate::strings::StringTable::new();
        let a = idents.intern("a");
        let v = idents.intern("v");
        let int = types.int_id;
        let vol_int = types.intern(Type::with_modifiers(TypeKind::Int, TypeModifiers::VOLATILE));
        let member = |name, typ| StructMember {
            name,
            typ,
            offset: ByteSize::ZERO,
            bit_offset: None,
            bit_width: None,
            access_bytes: None,
            align: MemberAlign::NATURAL,
        };
        let tag = idents.intern("S");
        let composite = CompositeType {
            tag: Some(tag),
            members: vec![member(a, int), member(v, vol_int)],
            enum_constants: Vec::new(),
            size: ByteSize::new(8),
            align: Align::of_bytes(4),
            member_align: Align::of_bytes(4),
            user_align: None,
            is_complete: true,
            transparent: false,
            reverse_order: false,
            anon_id: None,
            tag_type: None,
        };
        let plain = types.intern(Type::struct_type(composite));

        // An unqualified object: the declared types, unchanged.
        assert_eq!(types.member_access_type(plain, a), Some(int));
        assert_eq!(types.member_access_type(plain, v), Some(vol_int));
        assert_eq!(types.member_access_type(plain, tag), None);

        // A `volatile` object makes every member volatile, and a `const` one
        // makes every member `const`.
        let vol_obj = types.qualified_with(plain, TypeModifiers::VOLATILE);
        let from_vol = types.member_access_type(vol_obj, a).unwrap();
        assert_eq!(types.qualifiers(from_vol), TypeModifiers::VOLATILE);
        assert!(types.contains_volatile(from_vol));
        let const_obj = types.qualified_with(plain, TypeModifiers::CONST);
        let from_const = types.member_access_type(const_obj, a).unwrap();
        assert_eq!(types.qualifiers(from_const), TypeModifiers::CONST);

        // `_Atomic` does not travel: a member of an `_Atomic` struct cannot be
        // read atomically, and gcc does not claim it can.
        let atomic_obj = types.qualified_with(plain, TypeModifiers::ATOMIC);
        assert_eq!(types.member_access_type(atomic_obj, a), Some(int));

        // A `volatile struct S` written before the definition is a copy of
        // the tag that the definition completes, and keeps its `volatile`:
        // the members come from the copy itself, not from the tag found by
        // name, and the qualifiers with them.
        let incomplete = types.intern(Type::struct_type(CompositeType::incomplete(Some(tag))));
        let vol_incomplete = types.qualified_with(incomplete, TypeModifiers::VOLATILE);
        assert_eq!(types.member_access_type(vol_incomplete, a), None);
        let definition = types.get(plain).composite.as_deref().unwrap().clone();
        types.complete_struct(incomplete, definition);
        assert_eq!(types.member_access_type(vol_incomplete, a), Some(vol_int));
    }

    use super::*;

    /// `make_complex` and `complex_base` must be exact inverses, for every
    /// arithmetic base and whatever qualifiers the type carries.
    ///
    /// Each half of them had its own bug. `complex_base` answered with the
    /// complex type *itself* for an integer base, so both halves of a
    /// `_Complex int` were read from the same address and the imaginary store
    /// overran the object. `make_complex` looked the base up by exact
    /// `TypeId`, so a qualified or typedef'd `long double` missed and took the
    /// `_Complex double` fallback -- `__builtin_complex(7.0L, 8.0L)` built a
    /// 16-byte value for a 32-byte type.
    #[test]
    fn test_complex_base_and_make_complex_are_inverses() {
        // Every target, not just the host: plain `char` is signed on x86-64
        // and Apple arm64 and unsigned on aarch64 Linux, and canonicalizing
        // it by `is_unsigned` rather than by its modifiers sent plain `char`
        // to `unsigned char` on one of them -- so the round trip held here
        // and broke on CI.
        for target in [
            Target::new(Arch::X86_64, Os::Linux),
            Target::new(Arch::Aarch64, Os::Linux),
            Target::new(Arch::Aarch64, Os::MacOS),
        ] {
            check_complex_round_trip(&target);
        }
    }

    /// A complex type is a composite of its two halves even though `kind()`
    /// answers its base's kind -- the reason the predicate exists.
    #[test]
    fn test_is_aggregate_or_complex() {
        let mut types = TypeTable::new(&Target::new(Arch::X86_64, Os::Linux));
        let complex_int = types.make_complex(types.int_id);
        let array = types.intern(Type::array(types.int_id, 4));
        for id in [
            types.complex_float_id,
            types.complex_double_id,
            complex_int,
            array,
        ] {
            assert!(types.is_aggregate_or_complex(id), "{id:?}");
        }
        let ptr = types.pointer_to(types.int_id);
        for id in [
            types.double_id,
            types.int_id,
            types.longdouble_id,
            types.int128_id,
            ptr,
        ] {
            assert!(!types.is_aggregate_or_complex(id), "{id:?}");
        }
    }

    fn check_complex_round_trip(target: &Target) {
        let mut types = TypeTable::new(target);
        let bases = [
            types.char_id,
            types.schar_id,
            types.uchar_id,
            types.short_id,
            types.ushort_id,
            types.int_id,
            types.uint_id,
            types.long_id,
            types.ulong_id,
            types.longlong_id,
            types.ulonglong_id,
            types.int128_id,
            types.uint128_id,
            types.float_id,
            types.double_id,
            types.longdouble_id,
            types.float16_id,
            types.float128_id,
        ];
        for base in bases {
            let cplx = types.make_complex(base);
            assert!(types.is_complex(cplx), "make_complex gave a real type");
            assert_eq!(
                types.complex_base(cplx),
                base,
                "round trip failed for kind {:?}",
                types.kind(base)
            );
            // Two halves, never one.
            assert_eq!(
                types.value_bits(cplx).get(),
                2 * types.value_bits(base).get(),
                "size of complex-of-{:?} is not twice its base",
                types.kind(base)
            );
            // Alignment is the base's, not the pair's.
            assert_eq!(types.align(cplx).bytes(), types.align(base).bytes());
            // And the two families are told apart.
            assert_eq!(types.is_complex_integer(cplx), types.is_integer(base));
            assert_eq!(types.is_complex_float(cplx), !types.is_integer(base));
            // Already complex: idempotent.
            assert_eq!(types.make_complex(cplx), cplx);
        }

        // Keyed on the kind, so a qualifier cannot make it miss. This is the
        // case that produced a `_Complex double` for a `long double`.
        for base in [types.longdouble_id, types.int_id, types.uint_id] {
            let mut qualified = types.get(base).clone();
            qualified.modifiers |= TypeModifiers::CONST;
            let qualified = types.intern(qualified);
            assert_ne!(qualified, base, "the qualified type should be distinct");
            assert_eq!(
                types.make_complex(qualified),
                types.make_complex(base),
                "a qualified {:?} found a different complex type",
                types.kind(base)
            );
        }
    }

    /// The usual arithmetic conversions run on the *real parts* (C17
    /// 6.3.1.8p1), and re-complexify the answer.
    ///
    /// A complex type carries its base's kind, so calling it floating -- which
    /// is what asking `is_complex` did -- matched none of the floating kinds
    /// and fell through to the `_Float16` default. `_Complex int * _Complex
    /// int` came out `_Complex _Float16`: both operands were rounded to half
    /// precision and multiplied by `__muldc3`.
    #[test]
    fn test_common_type_of_complex_operands() {
        let types = TypeTable::new(&Target::host());
        let c = |t| types.make_complex(t);
        let cases = [
            // Both complex integers: complex of the common integer type.
            (c(types.int_id), c(types.int_id), c(types.int_id)),
            (c(types.int_id), c(types.long_id), c(types.long_id)),
            (c(types.int_id), c(types.uint_id), c(types.uint_id)),
            // A complex integer against a real one: still complex.
            (c(types.int_id), types.int_id, c(types.int_id)),
            (c(types.int_id), types.long_id, c(types.long_id)),
            // Sub-`int` halves promote before ranking, as real ones do.
            (c(types.schar_id), c(types.schar_id), c(types.int_id)),
            (c(types.short_id), types.int_id, c(types.int_id)),
            // Complex is contagious across the families, at the wider base.
            (c(types.int_id), types.double_id, c(types.double_id)),
            (c(types.int_id), c(types.double_id), c(types.double_id)),
            (c(types.float_id), c(types.int_id), c(types.float_id)),
            // And the floating cases are unchanged.
            (c(types.double_id), c(types.double_id), c(types.double_id)),
            (
                c(types.double_id),
                types.longdouble_id,
                c(types.longdouble_id),
            ),
            (c(types.float_id), types.double_id, c(types.double_id)),
            // Two real operands stay real.
            (types.int_id, types.long_id, types.long_id),
            (types.float_id, types.double_id, types.double_id),
        ];
        for (l, r, want) in cases {
            for (a, b) in [(l, r), (r, l)] {
                let got = types.common_type(a, b);
                assert_eq!(
                    (
                        types.kind(got),
                        types.value_bits(got).get(),
                        types.is_complex(got)
                    ),
                    (
                        types.kind(want),
                        types.value_bits(want).get(),
                        types.is_complex(want)
                    ),
                    "common_type({:?}{}, {:?}{})",
                    types.kind(a),
                    if types.is_complex(a) { " complex" } else { "" },
                    types.kind(b),
                    if types.is_complex(b) { " complex" } else { "" },
                );
            }
        }
    }

    #[test]
    fn test_basic_types() {
        let types = TypeTable::new(&Target::host());
        assert!(types.is_integer(types.int_id));
        assert!(types.is_arithmetic(types.int_id));
        assert!(types.is_scalar(types.int_id));
        assert!(!types.is_float(types.int_id));
    }

    /// `transparent_union_first_member` is the guard every call site uses, so
    /// it must answer `None` for everything that is not a transparent union --
    /// an ordinary union most of all.
    #[test]
    fn test_transparent_union_first_member() {
        let mut types = TypeTable::new(&Target::host());
        let int_ptr = types.intern(Type::pointer(types.int_id));
        let char_ptr = types.intern(Type::pointer(types.char_id));
        let member = |typ, bit_width| StructMember {
            name: StringId::EMPTY,
            typ,
            offset: ByteSize::ZERO,
            bit_offset: None,
            bit_width,
            access_bytes: None,
            align: MemberAlign::NATURAL,
        };
        let composite = |members| CompositeType {
            tag: None,
            members,
            enum_constants: Vec::new(),
            size: ByteSize::new(8),
            align: Align::of_bytes(8),
            member_align: Align::of_bytes(8),
            user_align: None,
            is_complete: true,
            transparent: false,
            reverse_order: false,
            anon_id: None,
            tag_type: None,
        };

        // An ordinary union answers None even though it has members.
        let plain = types.intern(Type::union_type(composite(vec![
            member(int_ptr, None),
            member(char_ptr, None),
        ])));
        assert_eq!(types.transparent_union_first_member(plain), None);

        // Marked, it answers its first member.
        types.set_transparent_union(plain);
        assert_eq!(types.transparent_union_first_member(plain), Some(int_ptr));

        // A struct is never transparent, whatever the flag says.
        let st = types.intern(Type::struct_type(composite(vec![member(int_ptr, None)])));
        types.set_transparent_union(st);
        assert_eq!(types.transparent_union_first_member(st), None);

        // A zero-width bit-field is not a declared member for this purpose.
        // `members` is unfiltered, so one sitting first would otherwise decide
        // the whole ABI of the union.
        let zw = types.intern(Type::union_type(composite(vec![
            member(types.int_id, Some(0)),
            member(char_ptr, None),
        ])));
        types.set_transparent_union(zw);
        assert_eq!(types.transparent_union_first_member(zw), Some(char_ptr));
    }

    /// A cast to union selects a member by type compatibility alone: the
    /// first named, non-bit-field member whose type matches, a qualified
    /// member included, and nothing a conversion would reach.
    #[test]
    fn test_union_member_for_cast() {
        let mut types = TypeTable::new(&Target::host());
        let mut idents = crate::strings::StringTable::new();
        let (bf, ci, l, d, d2) = (
            idents.intern("bf"),
            idents.intern("ci"),
            idents.intern("l"),
            idents.intern("d"),
            idents.intern("d2"),
        );
        let const_int = types.qualified_with(types.int_id, TypeModifiers::CONST);
        let member = |name, typ, bit_width| StructMember {
            name,
            typ,
            offset: ByteSize::ZERO,
            bit_offset: None,
            bit_width,
            access_bytes: None,
            align: MemberAlign::NATURAL,
        };
        let composite = |members| CompositeType {
            tag: None,
            members,
            enum_constants: Vec::new(),
            size: ByteSize::new(8),
            align: Align::of_bytes(8),
            member_align: Align::of_bytes(8),
            user_align: None,
            is_complete: true,
            transparent: false,
            reverse_order: false,
            anon_id: None,
            tag_type: None,
        };
        let members = vec![
            member(bf, types.int_id, Some(3)),
            member(StringId::EMPTY, types.char_id, None),
            member(ci, const_int, None),
            member(l, types.long_id, None),
            member(d, types.double_id, None),
            member(d2, types.double_id, None),
        ];
        let u = types.intern(Type::union_type(composite(members.clone())));

        // The bit-field is skipped; the const member matches a plain `int`.
        assert_eq!(types.union_member_for_cast(u, types.int_id), Some(ci));
        assert_eq!(types.union_member_for_cast(u, types.long_id), Some(l));
        // The first of two matching members.
        assert_eq!(types.union_member_for_cast(u, types.double_id), Some(d));
        // No conversion: neither `float` nor `short` matches, and the
        // unnamed `char` member cannot be designated.
        assert_eq!(types.union_member_for_cast(u, types.float_id), None);
        assert_eq!(types.union_member_for_cast(u, types.short_id), None);
        assert_eq!(types.union_member_for_cast(u, types.char_id), None);

        // A struct is not cast to by member.
        let st = types.intern(Type::struct_type(composite(members)));
        assert_eq!(types.union_member_for_cast(st, types.long_id), None);
    }

    #[test]
    fn test_pointer_type() {
        let mut types = TypeTable::new(&Target::host());
        let int_ptr_id = types.intern(Type::pointer(types.int_id));
        assert_eq!(types.kind(int_ptr_id), TypeKind::Pointer);
        assert!(types.is_scalar(int_ptr_id));
        assert!(!types.is_integer(int_ptr_id));

        let base_id = types.base_type(int_ptr_id).unwrap();
        assert_eq!(types.kind(base_id), TypeKind::Int);
    }

    #[test]
    fn test_array_type() {
        let mut types = TypeTable::new(&Target::host());
        let int_arr_id = types.intern(Type::array(types.int_id, 10));
        assert_eq!(types.kind(int_arr_id), TypeKind::Array);
        assert_eq!(
            types.array_extent(int_arr_id),
            ArrayExtent::Known(ElemCount::new(10))
        );

        let base_id = types.base_type(int_arr_id).unwrap();
        assert_eq!(types.kind(base_id), TypeKind::Int);
    }

    #[test]
    fn test_function_type() {
        let mut types = TypeTable::new(&Target::host());
        let func_id = types.intern(Type::function(
            types.int_id,
            vec![types.int_id, types.char_id],
            false,
            false,
        ));
        assert_eq!(types.kind(func_id), TypeKind::Function);
        assert!(!types.is_variadic(func_id));

        let params = types.params(func_id).unwrap();
        assert_eq!(params.len(), 2);
        assert_eq!(types.kind(params[0]), TypeKind::Int);
        assert_eq!(types.kind(params[1]), TypeKind::Char);
    }

    /// An array and a function decay to a pointer; the immutable lookup gives
    /// the interned pointer when there is one and `void *` otherwise, and
    /// either is a full-width pointer.
    #[test]
    fn test_decayed_value_is_an_address() {
        let mut types = TypeTable::new(&Target::host());
        let arr = types.intern(Type::array(types.int_id, 10));
        let func = types.intern(Type::function(types.long_id, vec![], false, false));
        let ptr_bits = types.value_bits(types.void_ptr_id).get();
        for t in [arr, func] {
            assert!(types.decays(t));
            let v = types.decayed_value(t);
            assert_eq!(types.kind(v), TypeKind::Pointer);
            assert_eq!(types.value_bits(v).get(), ptr_bits);
        }
        let int_ptr = types.decayed(arr);
        assert_eq!(types.decayed_value(arr), int_ptr);
        let fn_ptr = types.decayed(func);
        assert_eq!(types.decayed_value(func), fn_ptr);
        assert!(!types.decays(types.long_id));
        assert_eq!(types.decayed_value(types.long_id), types.long_id);
        assert!(!types.decays(int_ptr));
    }

    /// gcc's `sizeof` of a function type is 1, as `void`'s is, and it is
    /// what arithmetic on a pointer to one steps by; the type still has no
    /// value width. `arithmetic_pointee` answers the function itself for a
    /// function and a pointer to one, where `base_type` answers its return
    /// type.
    #[test]
    fn test_function_type_steps_by_one_byte() {
        let mut types = TypeTable::new(&Target::host());
        let func = types.intern(Type::function(types.long_id, vec![], false, false));
        let fn_ptr = types.decayed(func);
        let arr = types.intern(Type::array(types.int_id, 10));
        assert_eq!(types.byte_size(func).get(), 1);
        assert_eq!(types.value_bits(func).get(), 0);
        assert_eq!(types.arithmetic_pointee(func), Some(func));
        assert_eq!(types.arithmetic_pointee(fn_ptr), Some(func));
        assert_eq!(types.base_type(func), Some(types.long_id));
        assert_eq!(types.arithmetic_pointee(arr), Some(types.int_id));
        assert_eq!(
            types.arithmetic_pointee(types.void_ptr_id),
            Some(types.void_id)
        );
        assert_eq!(types.arithmetic_pointee(types.long_id), None);
    }

    #[test]
    fn test_unsigned_modifier() {
        let types = TypeTable::new(&Target::host());
        assert!(types.is_unsigned(types.uint_id));
        assert!(!types.is_unsigned(types.int_id));
    }

    #[test]
    fn test_unsigned_of_size() {
        let types = TypeTable::new(&Target::host());
        assert_eq!(types.unsigned_of_size(1), Some(types.uchar_id));
        assert_eq!(types.unsigned_of_size(2), Some(types.ushort_id));
        assert_eq!(types.unsigned_of_size(4), Some(types.uint_id));
        assert_eq!(types.unsigned_of_size(8), Some(types.ulong_id));
        assert_eq!(types.unsigned_of_size(3), None);
        assert_eq!(types.unsigned_of_size(16), None);
    }

    /// Plain `char`'s signedness is the target's (C17 6.2.5p15), and it is a
    /// different question from how the type is spelled. `signed char` and
    /// `unsigned char` say what they are on every target; only bare `char`
    /// moves.
    /// C17 6.5.2.2p6: the integer promotions, and `float` to `double`; a
    /// complex type is not a `float` although `kind` answers `Float` for it.
    #[test]
    fn test_default_argument_promotions() {
        let types = TypeTable::new(&Target::new(Arch::Aarch64, Os::MacOS));
        for (from, to) in [
            (types.bool_id, types.int_id),
            (types.char_id, types.int_id),
            (types.uchar_id, types.int_id),
            (types.short_id, types.int_id),
            (types.ushort_id, types.int_id),
            (types.int_id, types.int_id),
            (types.long_id, types.long_id),
            (types.float_id, types.double_id),
            (types.float16_id, types.double_id),
            (types.double_id, types.double_id),
            (types.longdouble_id, types.longdouble_id),
            (types.complex_float_id, types.complex_float_id),
            (types.void_ptr_id, types.void_ptr_id),
        ] {
            assert_eq!(types.default_argument_promote(from), to, "{from:?}");
        }
    }

    #[test]
    fn test_plain_char_signedness_follows_the_target() {
        // The x86-64 psABI makes plain char signed on Linux and Darwin alike;
        // AAPCS64 makes it unsigned, and Apple arm64 overrides that to signed.
        let tables: Vec<_> = [
            (Arch::X86_64, Os::Linux, false),
            (Arch::X86_64, Os::MacOS, false),
            (Arch::Aarch64, Os::Linux, true),
            (Arch::Aarch64, Os::MacOS, false),
        ]
        .into_iter()
        .map(|(arch, os, unsigned)| {
            let t = TypeTable::new(&Target::new(arch, os));
            assert_eq!(t.is_unsigned(t.char_id), unsigned, "{arch}-{os}");
            assert_eq!(
                t.plain_char() == CharSignedness::Unsigned,
                unsigned,
                "{arch}-{os}"
            );
            t
        })
        .collect();
        let arm = &tables[2];

        // The explicit spellings do not move with the target.
        for t in &tables {
            assert!(!t.is_unsigned(t.schar_id), "signed char is always signed");
            assert!(
                t.is_unsigned(t.uchar_id),
                "unsigned char is always unsigned"
            );
            assert!(t.is_unsigned(t.bool_id), "_Bool is always unsigned");
            assert!(!t.is_unsigned(t.int_id));
        }

        // Spelling is target-independent, and is what a type printer asks.
        // Plain `char` is unsigned on aarch64 Linux and is still written `char`.
        for t in &tables {
            assert!(!t.spelled_unsigned(t.char_id));
            assert!(!t.spelled_unsigned(t.schar_id));
            assert!(t.spelled_unsigned(t.uchar_id));
            assert!(!t.spelled_unsigned(t.bool_id));
        }
        assert_eq!(arm.format_type(arm.char_id, None), "char");
        assert_eq!(arm.format_type(arm.uchar_id, None), "unsigned char");
    }

    /// C17 6.3.1.1p2: everything of lesser rank than `int` becomes `int`,
    /// including the unsigned spellings -- `int` represents every value of
    /// `unsigned char` and `unsigned short`, so neither promotes to
    /// `unsigned int`.
    #[test]
    fn test_integer_promote() {
        let types = TypeTable::new(&Target::host());

        for narrow in [
            types.bool_id,
            types.char_id,
            types.schar_id,
            types.uchar_id,
            types.short_id,
            types.ushort_id,
        ] {
            assert_eq!(
                types.integer_promote(narrow),
                types.int_id,
                "{} should promote to int",
                types.format_type(narrow, None)
            );
        }

        // int and everything wider is returned unchanged.
        for wide in [
            types.int_id,
            types.uint_id,
            types.long_id,
            types.ulong_id,
            types.longlong_id,
            types.double_id,
        ] {
            assert_eq!(types.integer_promote(wide), wide);
        }
    }

    /// `variable_array_levels` counts the array levels that need a size
    /// expression supplied from outside. It is what says whether a list of
    /// such expressions describes the whole type or only part of it, and an
    /// unknown `[]` level is not among them.
    #[test]
    fn test_variable_array_levels() {
        let target = Target::new(crate::target::Arch::X86_64, crate::target::Os::Linux);
        let mut types = TypeTable::new(&target);
        let int_id = types.int_id;

        // Not an array at all.
        assert_eq!(types.variable_array_levels(int_id), 0);

        // Fully sized arrays need nothing.
        let a4 = types.intern(Type::array(int_id, 4));
        assert_eq!(types.variable_array_levels(a4), 0);
        let a3x4 = types.intern(Type::array(a4, 3));
        assert_eq!(types.variable_array_levels(a3x4), 0);

        // A variable extent counts once, at whichever level it sits.
        let an = types.intern(Type::array_of(int_id, ArrayExtent::Variable));
        assert_eq!(types.variable_array_levels(an), 1);

        // `int[3][n]`: outer sized, inner not.
        let a3xn = types.intern(Type::array(an, 3));
        assert_eq!(types.variable_array_levels(a3xn), 1);

        // `int[n][m]`: both variable.
        let anxm = types.intern(Type::array_of(an, ArrayExtent::Variable));
        assert_eq!(types.variable_array_levels(anxm), 2);

        // `int[][n]`: the unknown level has no expression.
        let unknown_xn = types.intern(Type::array_of(an, ArrayExtent::Unknown));
        assert_eq!(types.variable_array_levels(unknown_xn), 1);
        let unknown = types.intern(Type::array_of(int_id, ArrayExtent::Unknown));
        assert_eq!(types.variable_array_levels(unknown), 0);

        // A pointer to a variably-modified array stops at the pointer: its
        // size is the pointer's, and nothing about its extent is needed.
        let ptr = types.intern(Type::pointer(an));
        assert_eq!(types.variable_array_levels(ptr), 0);
    }

    /// `int[]` and `int[n]` are two types: the first is incomplete, the
    /// second a complete variable length array. They intern apart, and
    /// neither is the same as `int[3]`, though all three are compatible.
    #[test]
    fn array_extents_are_distinct_types() {
        let target = Target::new(crate::target::Arch::Aarch64, crate::target::Os::Linux);
        let mut types = TypeTable::new(&target);
        let int_id = types.int_id;
        let unknown = types.intern(Type::array_of(int_id, ArrayExtent::Unknown));
        let variable = types.intern(Type::array_of(int_id, ArrayExtent::Variable));
        let three = types.intern(Type::array(int_id, 3));
        let four = types.intern(Type::array(int_id, 4));

        assert_ne!(unknown, variable);
        assert_eq!(types.array_extent(unknown), ArrayExtent::Unknown);
        assert_eq!(types.array_extent(variable), ArrayExtent::Variable);
        assert_eq!(
            types.array_extent(three),
            ArrayExtent::Known(ElemCount::new(3))
        );
        assert_eq!(types.array_extent(int_id), ArrayExtent::Unknown);
        assert_eq!(
            ArrayExtent::Known(ElemCount::new(3)).known(),
            Some(ElemCount::new(3))
        );
        assert_eq!(ArrayExtent::Variable.known(), None);
        assert_eq!(ArrayExtent::Unknown.known(), None);

        // Interning the same extent twice gives the same type.
        assert_eq!(
            types.intern(Type::array_of(int_id, ArrayExtent::Variable)),
            variable
        );

        // Only the unknown extent is incomplete; a flexible array member is
        // one, a variable length array is not.
        assert!(types.is_incomplete_array(unknown));
        assert!(!types.is_incomplete_array(variable));
        assert!(!types.is_incomplete_array(three));
        assert!(!types.is_incomplete_array(int_id));
        assert!(types.has_unbounded_tail(unknown));
        assert!(!types.has_unbounded_tail(variable));

        // C17 6.7.6.2p6: only two constant sizes can disagree.
        assert!(types.types_compatible(unknown, variable));
        assert!(types.types_compatible(unknown, three));
        assert!(types.types_compatible(variable, three));
        assert!(!types.types_compatible(three, four));

        // C17 6.2.7p3: the composite takes a known size, else a variable one.
        assert_eq!(types.composite_type(unknown, three), three);
        assert_eq!(types.composite_type(variable, three), three);
        assert_eq!(types.composite_type(three, variable), three);
        assert_eq!(types.composite_type(unknown, variable), variable);
        assert_eq!(types.composite_type(variable, unknown), variable);

        // Neither has a size the type knows.
        assert_eq!(types.byte_size(unknown).get(), 0);
        assert_eq!(types.byte_size(variable).get(), 0);
        assert_eq!(types.byte_size(three).get(), 12);

        // A variable extent is spelled as gcc spells a missing one, since the
        // type does not hold the expression.
        assert_eq!(types.format_type(variable, None), "int[]");
        assert_eq!(types.format_type(unknown, None), "int[]");
    }

    /// A zero-width bit-field forces the next member to a boundary on every
    /// target, but whether it also raises the *aggregate's* alignment is
    /// ABI-specific (C17 6.7.2.1p12 leaves it open): the x86-64 psABI says no,
    /// AAPCS64 says it contributes its declared type's alignment. Both answers
    /// are gcc's on the respective target.
    ///
    /// Asserted here for both targets from one host, which the end-to-end test
    /// cannot do -- it only ever compiles for the machine it runs on.
    #[test]
    fn test_zero_width_bitfield_alignment_is_abi_specific() {
        fn layout(target: &Target, pack: Option<u32>, union_: bool) -> (u64, u64) {
            let types = TypeTable::new(target);
            // { char c; int :0; char d; }
            let mut members = vec![
                StructMember {
                    name: StringId::EMPTY,
                    typ: types.char_id,
                    offset: ByteSize::ZERO,
                    bit_offset: None,
                    bit_width: None,
                    access_bytes: None,
                    align: MemberAlign::NATURAL,
                },
                StructMember {
                    name: StringId::EMPTY,
                    typ: types.int_id,
                    offset: ByteSize::ZERO,
                    bit_offset: None,
                    bit_width: Some(0),
                    access_bytes: None,
                    align: MemberAlign::NATURAL,
                },
                StructMember {
                    name: StringId::EMPTY,
                    typ: types.char_id,
                    offset: ByteSize::ZERO,
                    bit_offset: None,
                    bit_width: None,
                    access_bytes: None,
                    align: MemberAlign::NATURAL,
                },
            ];
            raw_layout(if union_ {
                members.truncate(2);
                types.compute_union_layout(&mut members, pack)
            } else {
                types.compute_struct_layout(&mut members, pack)
            })
        }

        let arm = Target::new(Arch::Aarch64, Os::Linux);
        // Apple arm64 takes the x86-64 answer: clang turns AAPCS64's
        // zero-length bit-field alignment off for it.
        for x86 in [
            Target::new(Arch::X86_64, Os::Linux),
            Target::new(Arch::X86_64, Os::MacOS),
            Target::new(Arch::Aarch64, Os::MacOS),
        ] {
            // Struct: the boundary applies everywhere, the alignment does not.
            assert_eq!(layout(&x86, None, false), (5, 1));
            // Packing caps an ordinary member's alignment but not this one.
            assert_eq!(layout(&x86, Some(1), false), (5, 1));
            // Union: a zero-width bitfield occupies no storage, so it cannot
            // widen the union.
            assert_eq!(layout(&x86, None, true), (1, 1));
            assert_eq!(layout(&x86, Some(1), true), (1, 1));
        }
        assert_eq!(layout(&arm, None, false), (8, 4));
        assert_eq!(layout(&arm, Some(1), false), (8, 4));
        assert_eq!(layout(&arm, None, true), (4, 4));
        assert_eq!(layout(&arm, Some(1), true), (4, 4));
    }

    /// An unnamed bit-field of non-zero width is placed as any bit-field is
    /// on every target; whether its declared type also aligns the aggregate,
    /// and widens it to the `sizeof(T)` window, is the ABI's call. The x86-64
    /// psABI (Linux and Darwin) and Apple arm64 say no; AAPCS64 says yes.
    /// Each row is gcc's on x86-64 and aarch64 Linux, measured, and clang's
    /// record-layout rule for Apple arm64.
    #[test]
    fn test_unnamed_bitfield_alignment_is_abi_specific() {
        #[derive(Clone, Copy)]
        enum T {
            Char,
            Short,
            Int,
            Long,
            LongLong,
            Int128,
        }
        // (type, width, named); a width of None is an ordinary member.
        type Shape = &'static [(T, Option<u32>, bool)];
        fn layout(target: &Target, shape: Shape, union_: bool, pack: Option<u32>) -> Vec<u64> {
            let types = TypeTable::new(target);
            let mut idents = crate::strings::StringTable::new();
            let name = idents.intern("m");
            let mut members: Vec<_> = shape
                .iter()
                .map(|&(t, bit_width, named)| StructMember {
                    name: if named { name } else { StringId::EMPTY },
                    typ: match t {
                        T::Char => types.char_id,
                        T::Short => types.short_id,
                        T::Int => types.int_id,
                        T::Long => types.long_id,
                        T::LongLong => types.longlong_id,
                        T::Int128 => types.uint128_id,
                    },
                    offset: ByteSize::ZERO,
                    bit_offset: None,
                    bit_width,
                    access_bytes: None,
                    align: MemberAlign::NATURAL,
                })
                .collect();
            let (size, align) = raw_layout(if union_ {
                types.compute_union_layout(&mut members, pack)
            } else {
                types.compute_struct_layout(&mut members, pack)
            });
            // The span invariant: no member is accessed past the aggregate.
            for m in &members {
                if let Some(access) = m.access_bytes {
                    assert!(m.offset.get() + u64::from(access) <= size, "{target:?}");
                }
            }
            // Size, alignment, then the offset of every named member.
            let named = members.iter().filter(|m| m.name != StringId::EMPTY);
            [size, align]
                .into_iter()
                .chain(named.map(|m| m.offset.get()))
                .collect()
        }
        use T::*;
        const C: (T, Option<u32>, bool) = (Char, None, true);
        const SH: (T, Option<u32>, bool) = (Short, None, true);
        // (shape, union, pack, x86-64 and Apple arm64, aarch64 Linux)
        type Row = (Shape, bool, Option<u32>, &'static [u64], &'static [u64]);
        #[rustfmt::skip]
        let rows: &[Row] = &[
            // { char a; int :5; char b; }
            (&[C, (Int, Some(5), false), C], false, None, &[3, 1, 0, 2], &[4, 4, 0, 2]),
            // { char a; long :3; char b; }
            (&[C, (Long, Some(3), false), C], false, None, &[3, 1, 0, 2], &[8, 8, 0, 2]),
            // { int :20; char c; }
            (&[(Int, Some(20), false), C], false, None, &[4, 1, 3], &[4, 4, 3]),
            // { char a; int :5; int :7; char b; }
            (&[C, (Int, Some(5), false), (Int, Some(7), false), C], false, None,
             &[4, 1, 0, 3], &[4, 4, 0, 3]),
            // { short a; int :31; char b; }
            (&[SH, (Int, Some(31), false), C], false, None, &[10, 2, 0, 8], &[12, 4, 0, 8]),
            // { unsigned __int128 :96; } -- never accessed, so no carrier
            (&[(Int128, Some(96), false)], false, None, &[12, 1], &[16, 16]),
            // { char a; long long :40; char b; }
            (&[C, (LongLong, Some(40), false), C], false, None, &[7, 1, 0, 6], &[8, 8, 0, 6]),
            // { char a; long :33; } -- trailing: the size covers its bits
            (&[C, (Long, Some(33), false)], false, None, &[6, 1, 0], &[8, 8, 0]),
            // { char a; long :3; int b; } -- a named member still aligns
            (&[C, (Long, Some(3), false), (Int, None, true)], false, None,
             &[8, 4, 0, 4], &[8, 8, 0, 4]),
            // { char a; int b:5; char c; } -- named: the same everywhere
            (&[C, (Int, Some(5), true), C], false, None, &[4, 4, 0, 0, 2], &[4, 4, 0, 0, 2]),
            // #pragma pack(2) { char a; int :5; char b; }
            (&[C, (Int, Some(5), false), C], false, Some(2), &[3, 1, 0, 2], &[4, 2, 0, 2]),
            // union { int :20; char c; }
            (&[(Int, Some(20), false), C], true, None, &[3, 1, 0], &[4, 4, 0]),
            // union { char c; long :33; }
            (&[C, (Long, Some(33), false)], true, None, &[5, 1, 0], &[8, 8, 0]),
            // union { short s; long :17; }
            (&[SH, (Long, Some(17), false)], true, None, &[4, 2, 0], &[8, 8, 0]),
        ];
        let aapcs64 = Target::new(Arch::Aarch64, Os::Linux);
        for (i, &(shape, union_, pack, psabi, aapcs)) in rows.iter().enumerate() {
            for target in [
                Target::new(Arch::X86_64, Os::Linux),
                Target::new(Arch::X86_64, Os::MacOS),
                Target::new(Arch::Aarch64, Os::MacOS),
            ] {
                assert_eq!(
                    layout(&target, shape, union_, pack),
                    psabi,
                    "row {i} {target:?}"
                );
            }
            assert_eq!(
                layout(&aapcs64, shape, union_, pack),
                aapcs,
                "row {i} aarch64 Linux"
            );
        }
    }

    /// An alignment written on a bit-field, or carried by its typedef'd type,
    /// places the field at that boundary on every target; whether it also
    /// aligns the aggregate follows the same per-ABI rule as the field's type
    /// does. A zero-width field's boundary is raised by it too, and packing
    /// does not lower that. Every row is gcc's on x86-64 and aarch64 Linux.
    #[test]
    fn test_bitfield_alignment_attributes_place_the_field() {
        // { char a; <T> :<w> [aligned(8)]; char b; } -> (size, align, offsetof b)
        fn layout(
            target: &Target,
            ai8: bool,
            written: Option<u32>,
            width: u32,
            named: bool,
            pack: Option<u32>,
        ) -> (u64, u64, u64) {
            let mut types = TypeTable::new(target);
            let mut idents = crate::strings::StringTable::new();
            let name = idents.intern("m");
            let int = types.int_id;
            let typ = if ai8 {
                types.intern(Type {
                    explicit_align: Some(8),
                    ..types.get(int).clone()
                })
            } else {
                int
            };
            let member = |typ, bit_width, written, name| StructMember {
                name,
                typ,
                offset: ByteSize::ZERO,
                bit_offset: None,
                bit_width,
                access_bytes: None,
                align: MemberAlign {
                    written,
                    packed: false,
                },
            };
            let char_id = types.char_id;
            let mut members = vec![
                member(char_id, None, None, name),
                member(
                    typ,
                    Some(width),
                    written,
                    if named { name } else { StringId::EMPTY },
                ),
                member(char_id, None, None, name),
            ];
            let (size, align) = raw_layout(types.compute_struct_layout(&mut members, pack));
            (size, align, members[2].offset.get())
        }
        let psabi = [
            Target::new(Arch::X86_64, Os::Linux),
            Target::new(Arch::X86_64, Os::MacOS),
            Target::new(Arch::Aarch64, Os::MacOS),
        ];
        let aapcs64 = Target::new(Arch::Aarch64, Os::Linux);
        // (typedef aligned(8), written, width, named, pack, psABI, AAPCS64)
        type Layout = (u64, u64, u64);
        type Row = (bool, Option<u32>, u32, bool, Option<u32>, Layout, Layout);
        let rows: &[Row] = &[
            // int :5 __attribute__((aligned(8)))
            (false, Some(8), 5, false, None, (10, 1, 9), (16, 8, 9)),
            // int :0 __attribute__((aligned(8))), with and without pack(1)
            (false, Some(8), 0, false, None, (9, 1, 8), (16, 8, 8)),
            (false, Some(8), 0, false, Some(1), (9, 1, 8), (16, 8, 8)),
            // ai8 :5 and ai8 :0
            (true, None, 5, false, None, (10, 1, 9), (16, 8, 9)),
            (true, None, 0, false, None, (9, 1, 8), (16, 8, 8)),
            // ai8 x:5 -- named, so the aggregate is aligned everywhere
            (true, None, 5, true, None, (16, 8, 9), (16, 8, 9)),
            // ai8 :5 under pack(1): the cap drops the typedef's alignment
            (true, None, 5, false, Some(1), (3, 1, 2), (3, 1, 2)),
        ];
        for (i, &(ai8, written, width, named, pack, sysv, aapcs)) in rows.iter().enumerate() {
            for target in &psabi {
                assert_eq!(
                    layout(target, ai8, written, width, named, pack),
                    sysv,
                    "row {i} {target:?}"
                );
            }
            assert_eq!(
                layout(&aapcs64, ai8, written, width, named, pack),
                aapcs,
                "row {i} aarch64 Linux"
            );
        }
    }

    /// One rule aligns a member: `packed` (on it, or on its whole aggregate)
    /// drops its type's alignment to 1, an alignment written on it raises
    /// that, and a `#pragma pack` cap lowers the result last. Every row is
    /// gcc's, and gcc gives the same on x86-64 and aarch64.
    #[test]
    fn test_member_alignment_rule() {
        fn member(typ: TypeId, written: Option<u32>, packed: bool) -> StructMember {
            StructMember {
                name: StringId::EMPTY,
                typ,
                offset: ByteSize::ZERO,
                bit_offset: None,
                bit_width: None,
                access_bytes: None,
                align: MemberAlign { written, packed },
            }
        }
        for arch in [Arch::X86_64, Arch::Aarch64] {
            let mut types = TypeTable::new(&Target::new(arch, Os::Linux));
            let int = types.int_id;
            // `typedef int ai8 __attribute__((aligned(8)));`
            let ai8 = types.intern(Type {
                explicit_align: Some(8),
                ..types.get(int).clone()
            });
            for (m, cap, want) in [
                (member(int, None, false), None, 4),
                (member(int, None, true), None, 1),
                // `aligned(1)` alone cannot lower an int.
                (member(int, Some(1), false), None, 4),
                (member(int, Some(2), true), None, 2),
                (member(int, Some(8), true), None, 8),
                // `packed` drops a typedef's alignment too.
                (member(ai8, None, true), None, 1),
                (member(ai8, None, false), Some(2), 2),
                // The cap lowers a written alignment, and raises nothing.
                (member(int, Some(8), false), Some(1), 1),
                (member(int, Some(8), true), Some(2), 2),
                (member(int, None, false), Some(8), 4),
            ] {
                assert_eq!(
                    types.member_alignment(&m, cap),
                    Align::of_bytes(want),
                    "{arch:?} {:?} cap {cap:?}",
                    m.align
                );
            }
        }
    }

    /// `packed` on one member moves only that member, and the aggregate's
    /// alignment is the largest of what its members then demand. Offsets
    /// and sizes are gcc's, on both targets.
    #[test]
    fn test_packed_member_layout() {
        let member = |typ, bit_width, packed| StructMember {
            name: StringId::EMPTY,
            typ,
            offset: ByteSize::ZERO,
            bit_offset: None,
            bit_width,
            access_bytes: None,
            align: MemberAlign {
                written: None,
                packed,
            },
        };
        for arch in [Arch::X86_64, Arch::Aarch64] {
            let types = TypeTable::new(&Target::new(arch, Os::Linux));
            let (c, i, l) = (types.char_id, types.int_id, types.long_id);

            // struct { char a; long b __attribute__((packed)); int c; }
            let mut m = vec![
                member(c, None, false),
                member(l, None, true),
                member(i, None, false),
            ];
            assert_eq!(
                raw_layout(types.compute_struct_layout(&mut m, None)),
                (16, 4)
            );
            assert_eq!((m[1].offset.get(), m[2].offset.get()), (1, 12));

            // struct { char a; int b:12 __attribute__((packed)); char c; }:
            // the field takes the next free bit and adds no alignment.
            let mut m = vec![
                member(c, None, false),
                member(i, Some(12), true),
                member(c, None, false),
            ];
            assert_eq!(
                raw_layout(types.compute_struct_layout(&mut m, None)),
                (4, 1)
            );
            assert_eq!((m[1].offset.get(), m[1].bit_offset), (1, Some(0)));
            assert_eq!(m[1].access_bytes, Some(2));
            assert_eq!(m[2].offset, ByteSize::new(3));

            // #pragma pack(2): struct { char a; int b __attribute__((packed)); int c; }
            let mut m = vec![
                member(c, None, false),
                member(i, None, true),
                member(i, None, false),
            ];
            assert_eq!(
                raw_layout(types.compute_struct_layout(&mut m, Some(2))),
                (10, 2)
            );
            assert_eq!((m[1].offset.get(), m[2].offset.get()), (1, 6));

            // union { char a; int b:20 __attribute__((packed)); }
            let mut m = vec![member(c, None, false), member(i, Some(20), true)];
            assert_eq!(raw_layout(types.compute_union_layout(&mut m, None)), (3, 1));

            // union { char a; int b __attribute__((packed)); int c; }
            let mut m = vec![
                member(c, None, false),
                member(i, None, true),
                member(i, None, false),
            ];
            assert_eq!(raw_layout(types.compute_union_layout(&mut m, None)), (4, 4));
        }
    }

    #[test]
    fn test_type_format() {
        let types = TypeTable::new(&Target::host());
        assert_eq!(types.format_type(types.int_id, None), "int");
        assert_eq!(types.format_type(types.uint_id, None), "unsigned int");
    }

    /// A C type reads inside-out: spelled left to right it names a
    /// *different* type -- `int[8] *` reads as "array of pointers", not as
    /// `int (*)[8]`. Every row here was taken from `gcc -std=c17`'s own
    /// diagnostics.
    #[test]
    fn format_type_spells_a_declarator_not_a_suffix_chain() {
        let mut t = TypeTable::new(&Target::host());

        let arr8 = t.intern(Type::array(t.int_id, 8));
        let ptr_to_arr = t.intern(Type::pointer(arr8));
        assert_eq!(t.format_type(ptr_to_arr, None), "int (*)[8]");

        let int_ptr = t.intern(Type::pointer(t.int_id));
        let arr_of_ptr = t.intern(Type::array(int_ptr, 8));
        assert_eq!(t.format_type(arr_of_ptr, None), "int *[8]");

        // The two are different types and must not share a spelling.
        assert_ne!(
            t.format_type(ptr_to_arr, None),
            t.format_type(arr_of_ptr, None)
        );

        // Outermost extent first.
        let arr48 = t.intern(Type::array(arr8, 4));
        assert_eq!(t.format_type(arr48, None), "int[4][8]");
        let ptr_to_arr48 = t.intern(Type::pointer(arr48));
        assert_eq!(t.format_type(ptr_to_arr48, None), "int (*)[4][8]");

        // Pointers chain without spaces between the stars.
        let ptr_ptr = t.intern(Type::pointer(int_ptr));
        assert_eq!(t.format_type(ptr_ptr, None), "int **");

        // A pointer the table never interned spells as if it had.
        let f_int = t.intern(Type::function(t.int_id, vec![t.int_id], false, false));
        assert_eq!(t.format_pointer_to(f_int), "int (*)(int)");
        assert_eq!(t.format_pointer_to(arr8), "int (*)[8]");

        // A function, and a pointer to one.
        let f_void = t.intern(Type::function(t.int_id, vec![], false, false));
        assert_eq!(t.format_type(f_void, None), "int(void)");
        let ptr_to_f = t.intern(Type::pointer(f_void));
        assert_eq!(t.format_type(ptr_to_f, None), "int (*)(void)");

        // 6.7.6.3p14: no prototype is not the same type as `(void)`, so the
        // two must not print the same either.
        let f_noproto = t.intern(Type::function_no_prototype(t.int_id, false));
        assert_eq!(t.format_type(f_noproto, None), "int()");
        assert_ne!(t.format_type(f_void, None), t.format_type(f_noproto, None));

        // An array of pointers to functions -- both suffixes and a pointer.
        let arr_of_fptr = t.intern(Type::array(ptr_to_f, 4));
        assert_eq!(t.format_type(arr_of_fptr, None), "int (*[4])(void)");

        // A qualifier on the pointer goes after the star, where the
        // declaration writes it.
        let mut cptr = Type::pointer(t.char_id);
        cptr.modifiers |= TypeModifiers::CONST;
        let const_ptr = t.intern(cptr);
        assert_eq!(t.format_type(const_ptr, None), "char * const");
    }

    #[test]
    fn test_nested_pointer() {
        let mut types = TypeTable::new(&Target::host());
        // int **pp
        let int_ptr_id = types.intern(Type::pointer(types.int_id));
        let int_ptr_ptr_id = types.intern(Type::pointer(int_ptr_id));
        assert_eq!(types.kind(int_ptr_ptr_id), TypeKind::Pointer);

        let inner_id = types.base_type(int_ptr_ptr_id).unwrap();
        assert_eq!(types.kind(inner_id), TypeKind::Pointer);

        let innermost_id = types.base_type(inner_id).unwrap();
        assert_eq!(types.kind(innermost_id), TypeKind::Int);
    }

    #[test]
    fn test_pointer_to_array() {
        let mut types = TypeTable::new(&Target::host());
        // int (*p)[10] - pointer to array of 10 ints
        let arr_id = types.intern(Type::array(types.int_id, 10));
        let ptr_to_arr_id = types.intern(Type::pointer(arr_id));

        assert_eq!(types.kind(ptr_to_arr_id), TypeKind::Pointer);
        let base_id = types.base_type(ptr_to_arr_id).unwrap();
        assert_eq!(types.kind(base_id), TypeKind::Array);
        assert_eq!(
            types.array_extent(base_id),
            ArrayExtent::Known(ElemCount::new(10))
        );
    }

    #[test]
    fn test_types_compatible_same_type() {
        let mut types = TypeTable::new(&Target::host());
        let int1 = types.intern(Type::basic(TypeKind::Int));
        let int2 = types.intern(Type::basic(TypeKind::Int));
        assert!(types.types_compatible(int1, int2));

        let char1 = types.intern(Type::basic(TypeKind::Char));
        let char2 = types.intern(Type::basic(TypeKind::Char));
        assert!(types.types_compatible(char1, char2));
    }

    #[test]
    fn test_types_compatible_different_types() {
        let mut types = TypeTable::new(&Target::host());
        let int_type = types.intern(Type::basic(TypeKind::Int));
        let char_type = types.intern(Type::basic(TypeKind::Char));
        assert!(!types.types_compatible(int_type, char_type));

        let long_type = types.intern(Type::basic(TypeKind::Long));
        assert!(!types.types_compatible(int_type, long_type));
    }

    #[test]
    fn test_types_compatible_qualifiers_ignored() {
        let mut types = TypeTable::new(&Target::host());
        let int_type = types.intern(Type::basic(TypeKind::Int));
        let const_int = types.intern(Type::with_modifiers(TypeKind::Int, TypeModifiers::CONST));
        let volatile_int =
            types.intern(Type::with_modifiers(TypeKind::Int, TypeModifiers::VOLATILE));
        let cv_int = types.intern(Type::with_modifiers(
            TypeKind::Int,
            TypeModifiers::CONST | TypeModifiers::VOLATILE,
        ));

        // All should be compatible with plain int
        assert!(types.types_compatible(int_type, const_int));
        assert!(types.types_compatible(int_type, volatile_int));
        assert!(types.types_compatible(int_type, cv_int));
        assert!(types.types_compatible(const_int, volatile_int));
    }

    #[test]
    fn test_types_compatible_signedness_matters() {
        let mut types = TypeTable::new(&Target::host());
        let int_type = types.intern(Type::basic(TypeKind::Int));
        let uint_type = types.intern(Type::with_modifiers(TypeKind::Int, TypeModifiers::UNSIGNED));
        // Signedness is NOT a qualifier, so these are NOT compatible
        assert!(!types.types_compatible(int_type, uint_type));
    }

    /// Pointer compatibility is a question about the *referenced* types, so
    /// it is asked through the table, which recurses. The `Type`-level
    /// comparison deliberately stops before the base.
    #[test]
    fn test_types_compatible_pointers() {
        let mut types = TypeTable::new(&Target::host());
        let int_ptr = types.intern(Type::pointer(types.int_id));
        let int_ptr2 = types.intern(Type::pointer(types.int_id));
        assert!(types.types_compatible(int_ptr, int_ptr2));

        let char_ptr = types.intern(Type::pointer(types.char_id));
        assert!(!types.types_compatible(int_ptr, char_ptr));
    }

    /// A complete enumerated type of `size` bytes, as the parser records one
    /// whose integer type has that size and signedness.
    fn enum_of(
        types: &mut TypeTable,
        idents: &mut crate::strings::StringTable,
        tag: &str,
        size: usize,
        unsigned: bool,
    ) -> TypeId {
        let composite = CompositeType {
            tag: Some(idents.intern(tag)),
            members: Vec::new(),
            enum_constants: Vec::new(),
            size: ByteSize::from_usize(size),
            align: Align::of_bytes(size as u64),
            member_align: Align::of_bytes(size as u64),
            user_align: None,
            is_complete: true,
            transparent: false,
            reverse_order: false,
            anon_id: None,
            tag_type: None,
        };
        let mut typ = Type::enum_type(composite);
        if unsigned {
            typ.modifiers |= TypeModifiers::UNSIGNED;
        }
        types.intern(typ)
    }

    /// C17 6.7.2.2p4: an enum is compatible with the one integer type it was
    /// given -- not with the other signedness, not with another type of the
    /// same width, and not with a different enum.
    #[test]
    fn test_types_compatible_enum_and_its_integer_type() {
        let mut types = TypeTable::new(&Target::host());
        let mut idents = crate::strings::StringTable::new();
        let e_uint = enum_of(&mut types, &mut idents, "U", 4, true);
        let e_int = enum_of(&mut types, &mut idents, "S", 4, false);
        let e_ulong = enum_of(&mut types, &mut idents, "UL", 8, true);
        let e_long = enum_of(&mut types, &mut idents, "L", 8, false);

        assert!(types.types_compatible(e_uint, types.uint_id));
        assert!(types.types_compatible(types.uint_id, e_uint));
        assert!(!types.types_compatible(e_uint, types.int_id));
        assert!(types.types_compatible(e_int, types.int_id));
        assert!(!types.types_compatible(e_int, types.uint_id));
        assert!(types.types_compatible(e_ulong, types.ulong_id));
        assert!(!types.types_compatible(e_ulong, types.ulonglong_id));
        assert!(types.types_compatible(e_long, types.long_id));
        assert!(!types.types_compatible(e_long, types.longlong_id));

        // Two enums with the same integer type are still two types.
        let e_uint2 = enum_of(&mut types, &mut idents, "U2", 4, true);
        assert!(!types.types_compatible(e_uint, e_uint2));

        // A forward reference has no integer type yet.
        let fwd = types.intern(Type::incomplete_enum(idents.intern("F")));
        assert_eq!(types.enum_compatible_type(fwd), None);
        assert!(!types.types_compatible(fwd, types.int_id));
        assert_eq!(types.enum_compatible_type(types.int_id), None);
    }

    /// Below a pointer the qualifiers count, the enum rule still applies, and
    /// the signedness still has to agree.
    #[test]
    fn test_types_compatible_pointer_to_enum() {
        let mut types = TypeTable::new(&Target::host());
        let mut idents = crate::strings::StringTable::new();
        let e_uint = enum_of(&mut types, &mut idents, "U", 4, true);
        let e_int = enum_of(&mut types, &mut idents, "S", 4, false);
        let p_e_uint = types.intern(Type::pointer(e_uint));
        let p_e_int = types.intern(Type::pointer(e_int));
        let p_uint = types.intern(Type::pointer(types.uint_id));
        let p_int = types.intern(Type::pointer(types.int_id));
        let const_uint = types.qualified_with(types.uint_id, TypeModifiers::CONST);
        let p_const_uint = types.intern(Type::pointer(const_uint));

        assert!(types.types_compatible(p_e_uint, p_uint));
        assert!(!types.types_compatible(p_e_uint, p_int));
        assert!(types.types_compatible(p_e_int, p_int));
        assert!(!types.types_compatible(p_e_int, p_uint));
        assert!(!types.types_compatible(p_e_uint, p_const_uint));
        assert!(!types.types_compatible(p_e_uint, p_e_int));

        // `_Generic` compares top-level qualifiers too.
        let const_e_uint = types.qualified_with(e_uint, TypeModifiers::CONST);
        assert!(types.types_compatible_qualified(const_e_uint, const_uint));
        assert!(!types.types_compatible_qualified(const_e_uint, types.uint_id));
    }

    /// A typedef redefinition needs the same type: neither an enum's integer
    /// type nor a differently qualified one will do, at any level.
    #[test]
    fn test_types_same_keeps_enums_and_qualifiers_distinct() {
        let mut types = TypeTable::new(&Target::host());
        let mut idents = crate::strings::StringTable::new();
        let e_uint = enum_of(&mut types, &mut idents, "U", 4, true);
        let p_e_uint = types.intern(Type::pointer(e_uint));
        let p_uint = types.intern(Type::pointer(types.uint_id));
        let const_int = types.qualified_with(types.int_id, TypeModifiers::CONST);

        assert!(!types.types_same(e_uint, types.uint_id));
        assert!(!types.types_same(p_e_uint, p_uint));
        assert!(!types.types_same(const_int, types.int_id));
        assert!(types.types_same(e_uint, e_uint));
        let p_uint2 = types.intern(Type::pointer(types.uint_id));
        assert!(types.types_same(p_uint, p_uint2));
    }

    /// An enum computes as its integer type: the promotions and the usual
    /// arithmetic conversions replace it, at the integer type's rank.
    #[test]
    fn test_enum_promotes_to_its_integer_type() {
        let mut types = TypeTable::new(&Target::host());
        let mut idents = crate::strings::StringTable::new();
        let e_uint = enum_of(&mut types, &mut idents, "U", 4, true);
        let e_long = enum_of(&mut types, &mut idents, "L", 8, false);
        let e_ulong = enum_of(&mut types, &mut idents, "UL", 8, true);

        assert_eq!(types.integer_promote(e_uint), types.uint_id);
        assert_eq!(types.integer_promote(e_long), types.long_id);
        assert_eq!(types.common_type(e_uint, types.int_id), types.uint_id);
        assert_eq!(types.common_type(e_long, types.uint_id), types.long_id);
        assert_eq!(types.common_type(e_ulong, e_long), types.ulong_id);
        assert_eq!(
            types.common_type(e_ulong, types.longlong_id),
            types.ulonglong_id
        );
    }

    /// 6.5.16.1p1 keeps the pointee's qualifiers when one side is `void *`
    /// just as when the pointees are compatible: dropping `const` or
    /// `volatile` on the way to or from `void *` is a qualifier discard.
    #[test]
    fn test_void_pointer_assignment_keeps_qualifiers() {
        let mut types = TypeTable::new(&Target::host());
        let const_int = types.qualified_with(types.int_id, TypeModifiers::CONST);
        let volatile_int = types.qualified_with(types.int_id, TypeModifiers::VOLATILE);
        let const_int_ptr = types.intern(Type::pointer(const_int));
        let volatile_int_ptr = types.intern(Type::pointer(volatile_int));
        let int_ptr = types.intern(Type::pointer(types.int_id));
        let (void_ptr, const_void_ptr) = (types.void_ptr_id, types.const_void_ptr_id);
        let discard = Some(AssignFault::QualifierDiscard);
        // (target, value, fault)
        for (target, value, fault) in [
            (void_ptr, const_int_ptr, discard),
            (const_void_ptr, volatile_int_ptr, discard),
            (int_ptr, const_void_ptr, discard),
            (const_void_ptr, const_int_ptr, None),
            (const_int_ptr, const_void_ptr, None),
            (void_ptr, int_ptr, None),
            (int_ptr, void_ptr, None),
        ] {
            assert_eq!(types.assignment_fault(target, value, false), fault);
        }
    }

    #[test]
    fn test_types_compatible_arrays() {
        let mut types = TypeTable::new(&Target::host());
        let arr10 = types.intern(Type::array(types.int_id, 10));
        let arr10_2 = types.intern(Type::array(types.int_id, 10));
        assert!(types.types_compatible(arr10, arr10_2));

        let arr20 = types.intern(Type::array(types.int_id, 20));
        assert!(!types.types_compatible(arr10, arr20));
    }

    #[test]
    fn test_type_deduplication() {
        let mut types = TypeTable::new(&Target::host());
        // Interning the same type should return the same ID
        let int_ptr1 = types.intern(Type::pointer(types.int_id));
        let int_ptr2 = types.intern(Type::pointer(types.int_id));
        assert_eq!(int_ptr1, int_ptr2);

        // Different types should have different IDs
        let char_ptr = types.intern(Type::pointer(types.char_id));
        assert_ne!(int_ptr1, char_ptr);
    }

    #[test]
    fn test_type_table_pre_interned() {
        let types = TypeTable::new(&Target::host());
        // Pre-interned types should be valid
        assert!(types.int_id.is_valid());
        assert!(types.char_id.is_valid());
        assert!(types.void_id.is_valid());
        assert!(types.void_ptr_id.is_valid());

        // And have correct kinds
        assert_eq!(types.kind(types.int_id), TypeKind::Int);
        assert_eq!(types.kind(types.void_ptr_id), TypeKind::Pointer);
    }

    #[test]
    fn test_array_with_modifiers_deduplication() {
        let mut types = TypeTable::new(&Target::host());

        // Create a plain array type: int arr[10]
        let plain_arr = types.intern(Type::array(types.int_id, 10));

        // Create an array type with TYPEDEF modifier: typedef int arr[10]
        let mut typedef_arr_type = Type::array(types.int_id, 10);
        typedef_arr_type.modifiers = TypeModifiers::TYPEDEF;
        let typedef_arr = types.intern(typedef_arr_type);

        // These should be DIFFERENT TypeIds because modifiers are now part of TypeKey
        assert_ne!(
            plain_arr, typedef_arr,
            "Arrays with different modifiers should have different TypeIds"
        );

        // Plain arrays should still deduplicate with each other
        let plain_arr2 = types.intern(Type::array(types.int_id, 10));
        assert_eq!(
            plain_arr, plain_arr2,
            "Same plain arrays should have same TypeId"
        );

        // Typedef arrays should still deduplicate with each other
        let mut typedef_arr_type2 = Type::array(types.int_id, 10);
        typedef_arr_type2.modifiers = TypeModifiers::TYPEDEF;
        let typedef_arr2 = types.intern(typedef_arr_type2);
        assert_eq!(
            typedef_arr, typedef_arr2,
            "Same typedef arrays should have same TypeId"
        );
    }

    /// `TypeKind` already carries the size, so the `SHORT`/`LONG`/`LONGLONG`
    /// modifier bits that a specifier list sets alongside it distinguish
    /// nothing. Comparing them made the canonical interned `long` -- built as
    /// `Type::basic(TypeKind::Long)`, with no modifiers -- incompatible with
    /// the `long` a declaration produces, which carries the bit.
    #[test]
    fn test_size_modifier_bits_do_not_distinguish_types() {
        let mut types = TypeTable::new(&Target::host());

        for (kind, bit) in [
            (TypeKind::Short, TypeModifiers::SHORT),
            (TypeKind::Long, TypeModifiers::LONG),
            (
                TypeKind::LongLong,
                TypeModifiers::LONG | TypeModifiers::LONGLONG,
            ),
            (TypeKind::LongDouble, TypeModifiers::LONG),
        ] {
            let bare = types.intern(Type::basic(kind));
            let mut spelled_type = Type::basic(kind);
            spelled_type.modifiers = bit;
            let spelled = types.intern(spelled_type);
            assert_ne!(bare, spelled, "the two spellings are distinct ids");
            assert!(
                types.types_compatible(bare, spelled),
                "{kind:?} with and without its size bit must be one type"
            );
        }
    }

    /// The same relaxation must not merge types that really are distinct.
    /// Every size lives in its own `TypeKind`, and signedness is carried by a
    /// bit that stays significant.
    #[test]
    fn test_distinct_arithmetic_types_stay_incompatible() {
        let types = TypeTable::new(&Target::host());

        let distinct = [
            types.int_id,
            types.long_id,
            types.uint_id,
            types.ulong_id,
            types.char_id,
            types.double_id,
        ];
        for (i, &a) in distinct.iter().enumerate() {
            for (j, &b) in distinct.iter().enumerate() {
                if i == j {
                    continue;
                }
                assert!(
                    !types.types_compatible(a, b),
                    "{} and {} must stay distinct",
                    types.get(a),
                    types.get(b)
                );
            }
        }
    }

    /// The largest object is `PTRDIFF_MAX`, read off the target's `long`.
    #[test]
    fn test_max_object_bytes_is_ptrdiff_max() {
        let types = TypeTable::new(&Target::host());
        assert_eq!(types.max_object_bytes(), ByteSize::new(i64::MAX as u64));
    }

    /// Struct layout is exact however far past `u64::MAX` *bits* it runs.
    ///
    /// It accumulated its bits in a `usize`, so a struct past 2^61 bytes had
    /// no layout, and c17 refused one below `PTRDIFF_MAX` that gcc accepts
    /// (gcc.c-torture `991014-1`). The member offsets and sizes here are
    /// gcc's.
    #[test]
    fn test_struct_layout_past_u64_bits() {
        let mut types = TypeTable::new(&Target::host());
        // Named: an unnamed bit-field is padding, laid out by its own rule.
        let name = crate::strings::StringTable::new().intern("m");
        let member = |typ, bit_width| StructMember {
            name,
            typ,
            offset: ByteSize::ZERO,
            bit_offset: None,
            bit_width,
            access_bytes: None,
            align: MemberAlign::NATURAL,
        };
        let shorts = types.intern(Type::array(types.short_id, (1 << 62) - 256));
        let chars_max = types.intern(Type::array(types.char_id, i64::MAX as usize));
        let chars_5g = types.intern(Type::array(types.char_id, 5_000_000_000));

        // 991014-1's `struct huge_struct`: 2^63 - 512 bytes, then four ints.
        let int = types.int_id;
        let mut m = vec![
            member(shorts, None),
            member(int, None),
            member(int, None),
            member(int, None),
            member(int, None),
        ];
        let (size, align) = raw_layout(types.compute_struct_layout(&mut m, None));
        assert_eq!((size, align), ((1u64 << 63) - 496, 4));
        assert_eq!(m[1].offset, ByteSize::new((1 << 63) - 512));
        assert_eq!(m[4].offset, ByteSize::new((1 << 63) - 500));

        // Two members of `PTRDIFF_MAX` bytes each: past `u64::MAX` bits,
        // exact in bytes, and so measurably past the bound.
        let mut m = vec![member(chars_max, None), member(chars_max, None)];
        let (size, _) = raw_layout(types.compute_struct_layout(&mut m, None));
        assert_eq!(m[1].offset, ByteSize::new(i64::MAX as u64));
        assert_eq!(size, u64::MAX - 1);

        // Three are past `u64::MAX` bytes: no layout, never wrapped small.
        let mut m = vec![
            member(chars_max, None),
            member(chars_max, None),
            member(chars_max, None),
            member(int, None),
        ];
        assert_eq!(types.compute_struct_layout(&mut m, None), None);

        // A bit-field past 2^32 bytes keeps its byte offset and bit position,
        // packed or not.
        for pack in [None, Some(1)] {
            let mut m = vec![
                member(chars_5g, None),
                member(types.uint_id, Some(3)),
                member(types.uint_id, Some(5)),
            ];
            let (size, _) = raw_layout(types.compute_struct_layout(&mut m, pack));
            assert_eq!(m[1].offset, ByteSize::new(5_000_000_000));
            assert_eq!(m[2].offset, ByteSize::new(5_000_000_000));
            assert_eq!((m[1].bit_offset, m[2].bit_offset), (Some(0), Some(3)));
            assert_eq!(
                size,
                if pack.is_some() {
                    5_000_000_001
                } else {
                    5_000_000_004
                }
            );
        }
    }

    /// A union's rounding saturates rather than wrapping, like a struct's.
    #[test]
    fn test_union_layout_near_the_bound() {
        let mut types = TypeTable::new(&Target::host());
        let member = |typ| StructMember {
            name: StringId::EMPTY,
            typ,
            offset: ByteSize::ZERO,
            bit_offset: None,
            bit_width: None,
            access_bytes: None,
            align: MemberAlign::NATURAL,
        };
        let chars = types.intern(Type::array(types.char_id, (1 << 62) - 256));
        let mut m = vec![member(types.int_id), member(chars)];
        assert_eq!(
            raw_layout(types.compute_union_layout(&mut m, None)),
            ((1 << 62) - 256, 4)
        );

        // One byte under `u64::MAX`, rounded to 4: past a `u64`, so no
        // layout -- never wrapped small.
        let chars = types.intern(Type::array(types.char_id, usize::MAX - 1));
        let mut m = vec![member(types.int_id), member(chars)];
        assert_eq!(types.compute_union_layout(&mut m, None), None);
    }

    /// C17 6.2.7p3: a prototype is compatible with no prototype exactly when
    /// it has no ellipsis and no parameter the default argument promotions
    /// change.
    #[test]
    fn prototype_against_no_prototype() {
        let mut t = TypeTable::new(&Target::host());
        let none = t.intern(Type::function_no_prototype(t.int_id, false));
        let proto = |t: &mut TypeTable, params: Vec<TypeId>, variadic: bool| {
            let int = t.int_id;
            t.intern(Type::function(int, params, variadic, false))
        };
        let (int, double, char, float) = (t.int_id, t.double_id, t.char_id, t.float_id);
        let void_args = proto(&mut t, vec![], false);
        let int_double = proto(&mut t, vec![int, double], false);
        let char_arg = proto(&mut t, vec![char], false);
        let float_arg = proto(&mut t, vec![float], false);
        let variadic = proto(&mut t, vec![int], true);
        for f in [void_args, int_double] {
            assert!(t.types_compatible(none, f));
            assert!(t.types_compatible(f, none));
        }
        for f in [char_arg, float_arg, variadic] {
            assert!(!t.types_compatible(none, f));
            assert!(!t.types_compatible(f, none));
        }
        let long_none = t.intern(Type::function_no_prototype(t.long_id, false));
        assert!(!t.types_compatible(long_none, void_args));
    }

    /// A call's function type is the callee's own, or the one a pointer
    /// callee points to; anything else names none.
    #[test]
    fn callee_function_type_looks_through_one_pointer() {
        let mut t = TypeTable::new(&Target::host());
        let f = t.intern(Type::function(t.int_id, vec![], false, false));
        let pf = t.intern(Type::pointer(f));
        let ppf = t.intern(Type::pointer(pf));
        assert_eq!(t.callee_function_type(f), Some(f));
        assert_eq!(t.callee_function_type(pf), Some(f));
        assert_eq!(t.callee_function_type(ppf), None);
        assert_eq!(t.callee_function_type(t.int_id), None);
        assert_eq!(t.callee_function_type(t.void_ptr_id), None);
    }

    /// The composite type takes the known array extent and the prototype,
    /// at any depth, and keeps the first type's qualifiers.
    #[test]
    fn composite_type_of_compatible_types() {
        let mut t = TypeTable::new(&Target::host());
        let unknown = t.intern(Type::array_of(t.int_id, ArrayExtent::Unknown));
        let three = t.intern(Type::array(t.int_id, 3));
        assert_eq!(t.composite_type(unknown, three), three);
        assert_eq!(t.composite_type(three, unknown), three);

        let p_unknown = t.intern(Type::pointer(unknown));
        let p_three = t.intern(Type::pointer(three));
        assert_eq!(t.composite_type(p_unknown, p_three), p_three);

        let none = t.intern(Type::function_no_prototype(t.int_id, false));
        let void_args = t.intern(Type::function(t.int_id, vec![], false, false));
        assert_eq!(t.composite_type(none, void_args), void_args);
        assert_eq!(t.composite_type(void_args, none), void_args);

        // A parameter of pointer-to-array type composes too.
        let takes_unknown = t.intern(Type::function(t.int_id, vec![p_unknown], false, false));
        let takes_three = t.intern(Type::function(t.int_id, vec![p_three], false, false));
        assert_eq!(t.composite_type(takes_unknown, takes_three), takes_three);

        let const_unknown = t.qualified_with(p_unknown, TypeModifiers::CONST);
        let composite = t.composite_type(const_unknown, p_three);
        assert_eq!(t.qualifiers(composite), TypeModifiers::CONST);
        assert_eq!(t.base_type(composite), Some(three));
    }

    /// An array's qualifiers are its element type's, in both directions.
    #[test]
    fn qualifiers_through_arrays() {
        let mut t = TypeTable::new(&Target::host());
        let const_int = t.qualified_with(t.int_id, TypeModifiers::CONST);
        let arr = t.intern(Type::array(const_int, 3));
        let grid = t.intern(Type::array(arr, 2));
        assert_eq!(t.qualifiers(grid), TypeModifiers::empty());
        assert_eq!(t.qualifiers_through_arrays(grid), TypeModifiers::CONST);

        let bare = t.unqualified_through_arrays(grid);
        assert_eq!(t.qualifiers_through_arrays(bare), TypeModifiers::empty());
        let plain = t.intern(Type::array(t.int_id, 3));
        assert_eq!(t.base_type(bare), Some(plain));
        assert_eq!(t.qualified_with(bare, TypeModifiers::CONST), grid);
    }

    /// The storage order reaches the scalars a struct stores -- through
    /// arrays of them -- and nothing else; it is not part of compatibility,
    /// and an rvalue never carries it.
    #[test]
    fn reverse_storage_reaches_scalars_only() {
        use crate::target::{Arch, Os};
        let mut t = TypeTable::new(&Target::new(Arch::X86_64, Os::Linux));
        let int = t.int_id;
        let rev_int = t.in_reverse_storage(int);
        assert!(t.reverses_storage(rev_int));
        assert!(!t.reverses_storage(int));
        assert_eq!(t.in_reverse_storage(rev_int), rev_int, "idempotent");
        assert!(t.types_compatible(int, rev_int));
        assert_eq!(t.byte_size(rev_int).get(), 4);

        // Not a pointer, and not a struct.
        let ptr = t.intern(Type::pointer(int));
        assert_eq!(t.in_reverse_storage(ptr), ptr);
        let s = t.intern(Type::struct_type(CompositeType::incomplete(None)));
        assert_eq!(t.in_reverse_storage(s), s);

        // An array's elements, at every depth.
        let row = t.intern(Type::array(int, 3));
        let grid = t.intern(Type::array(row, 2));
        let rev_grid = t.in_reverse_storage(grid);
        assert!(!t.reverses_storage(rev_grid));
        assert_eq!(t.innermost_element(rev_grid), rev_int);
        assert_eq!(t.in_native_storage(rev_grid), grid);

        // Floating and complex types are scalars too.
        let dbl = t.double_id;
        let rev_dbl = t.in_reverse_storage(dbl);
        assert!(t.reverses_storage(rev_dbl));
        let cplx = t.make_complex(dbl);
        let rev_cplx = t.in_reverse_storage(cplx);
        assert!(t.reverses_storage(rev_cplx));

        // Lvalue conversion drops the order along with the qualifiers.
        let const_rev = t.qualified_with(rev_int, TypeModifiers::CONST);
        assert!(t.reverses_storage(const_rev));
        assert_eq!(t.unqualified(const_rev), int);
        assert_eq!(t.unqualified(rev_int), int);
    }
}
