//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// AAPCS64 (Procedure Call Standard for the ARM 64-bit Architecture) implementation
//
// Reference: ARM IHI 0055 - Procedure Call Standard for the Arm 64-bit Architecture
// (https://github.com/ARM-software/abi-aa/blob/main/aapcs64/aapcs64.rst)
//
// Key rules:
// - Arguments passed in X0-X7 (INTEGER) and V0-V7 (FP/SIMD)
// - Return values in X0, X1 or V0-V3
// - Structs > 16 bytes use sret (hidden pointer in X8, NOT X0!)
// - HFA (Homogeneous Floating-Point Aggregate) up to 4 elements in V0-V3
// - Structs 9-16 bytes use X0+X1
//

use super::{is_aggregate, is_float, is_integer, is_pointer, Abi, ArgClass, HfaBase, RegClass};
use crate::types::{TypeId, TypeKind, TypeTable};
use crate::units::{Align, Bits, ByteSize};

/// The alignment AAPCS64 gives an argument of this type.
///
/// **Not `TypeTable::align`.** AAPCS64 has no notion of over-alignment: a
/// type's own `__attribute__((aligned(N)))` does not change how it is passed,
/// while alignment contributed by a *field* does. Measured against gcc, which
/// implements the same rule in `aarch64_function_arg_alignment`:
///
/// | type | `_Alignof` | stacked at |
/// |---|---|---|
/// | `struct { double a,b,c,d; }` | 8 | 8 |
/// | the same, `aligned(32)` | 32 | **8** -- own attribute ignored |
/// | `aligned(16) struct { long long a,b; }` | 16 | **8** -- ignored |
/// | `struct { long long a __attribute__((aligned(16))); long long b; }` | 16 | **16** -- member honoured |
/// | `struct { G16 g; }`, `G16` the `aligned(16)` struct above | 16 | **16** -- honoured as a field |
/// | `struct __attribute__((packed)) { __int128 x; }` | 1 | **8** -- packing honoured, floored at 8 |
/// | `typedef long long L32 __attribute__((aligned(32)))` | 32 | **8** -- attributed typedef ignored |
/// | `struct { __int128 x; }`, scalar `__int128` | 16 | 16 |
///
/// This governs both the stacked-argument offset (stage C.12-C.14) and the
/// even-register pairing (stage C.10), so every aarch64 site that lays out an
/// argument asks *this* and not `align()`.
///
/// The clamp to 16 is unobservable through natural alignment alone -- gcc
/// reports `_Alignof <= 16` for every non-attributed type on this target,
/// including a 32-byte vector -- but it is what gcc's own code does, so it is
/// written as a clamp rather than left implicit.
pub(crate) fn argument_alignment(types: &TypeTable, ty: TypeId) -> Align {
    let raw = match types.kind(ty) {
        // `composite.align` would carry the struct's own attribute; the
        // member-derived value is recorded separately for exactly this.
        TypeKind::Struct | TypeKind::Union => {
            types.composite(ty).map_or(Align::ONE, |c| c.member_align)
        }
        // An array is passed as its element type repeated, so it aligns as
        // one element does.
        TypeKind::Array => types
            .base_type(ty)
            .map(|elem| argument_alignment(types, elem))
            .unwrap_or(Align::ONE),
        // `natural_align` already ignores `explicit_align`, which is where
        // an attributed *typedef* records itself.
        _ => types.natural_align(ty),
    };
    raw.clamp(Align::of_bytes(8), Align::of_bytes(16))
}

/// The alignment of the stack slot an argument of type `ty` occupies.
///
/// [`argument_alignment`] for an argument passed by value; eight for a
/// composite over sixteen bytes, which stage C.4 replaces by a pointer to a
/// copy -- the slot holds that pointer, however aligned the composite's
/// members are. Both sides asked `argument_alignment` of the composite
/// instead, so a `struct { long a; long double b; }` argument's pointer was
/// placed on a sixteen-byte boundary where gcc puts it on eight: a gcc caller
/// crashed a c17 callee, and a gcc callee read a c17 caller's wrong slot.
pub(crate) fn stacked_argument_alignment(types: &TypeTable, ty: TypeId) -> Align {
    match Aapcs64Abi::new().classify_param(ty, types) {
        ArgClass::Indirect { .. } => Align::of_bytes(8),
        _ => argument_alignment(types, ty),
    }
}

/// Stage C.10: where an argument's run of `n` general registers starts.
///
/// Under base AAPCS64 (`StackedArgs::Granules`), an argument whose AAPCS64
/// alignment is 16 -- see [`argument_alignment`] -- begins at an *even* NGRN,
/// so an odd one skips a register and leaves it unused. That is the whole of
/// the rule: it is the alignment that decides, not the type, so a scalar
/// `__int128`, a `struct { __int128 x; }` and a struct whose first member
/// carries `aligned(16)` all round, while the same struct carrying
/// `aligned(16)` on *itself* does not.
///
/// Under Apple's ARM64 PCS (`StackedArgs::Natural`, "Writing ARM64 Code for
/// Apple Platforms"), 16-byte-aligned register arguments are **not** rounded
/// up to an even register number: `__int128` after one scalar in `x0` takes
/// `(x1, x2)` rather than `(x2, x3)`.
///
/// `None` means the run does not fit. Stage C.11 then sets NGRN to
/// `num_regs`, so every later argument is on the stack as well -- unlike
/// System V, which leaves the registers it did not fit in available.
pub(crate) fn gr_run_start(
    types: &TypeTable,
    ty: TypeId,
    ngrn: usize,
    n: usize,
    num_regs: usize,
    stacked: StackedArgs,
) -> Option<usize> {
    let start = if stacked == StackedArgs::Granules
        && argument_alignment(types, ty) == Align::of_bytes(16)
    {
        (ngrn + 1) & !1
    } else {
        ngrn
    };
    (start + n <= num_regs).then_some(start)
}

/// The stack slot a variadic argument of type `ty` occupies on Apple targets.
///
/// Apple's arm64 convention puts *every* variadic
/// argument on the stack, one eight-byte granule at a time, and a type whose
/// alignment is 16 starts on a sixteen-byte boundary. The size is rounded up
/// to the granule, so a `__int128` occupies sixteen bytes rather than the one
/// slot every scalar used to get -- the caller wrote half of it and the
/// reader took half of it, which agreed with itself and with nothing else.
///
/// An aggregate too large to pass directly travels as a pointer to the
/// caller's copy, so that slot is eight bytes however aligned the object is.
///
/// **The type's full alignment, uncapped.** Above sixteen this is where clang
/// contradicts itself: its *caller* lowers an over-aligned aggregate through
/// LLVM's Darwin vararg convention, which stacks it a legalized element at a
/// time in eight-byte granules and never looks at the attribute, while its
/// `va_arg` rounds the cursor up to the type's own alignment. c17 follows
/// `va_arg` -- which means the caller has to realign its outgoing area to
/// match, since `%sp` is only guaranteed to sixteen.
pub(crate) fn darwin_va_slot(
    pos: crate::diag::Position,
    types: &TypeTable,
    ty: TypeId,
    target: &crate::target::Target,
) -> StackSlot {
    let abi = crate::abi::get_abi_for_conv(crate::abi::CallingConv::C, target);
    if matches!(abi.classify_param(ty, types), ArgClass::Indirect { .. }) {
        return StackSlot::POINTER;
    }
    let eight = Align::of_bytes(8);
    let size = types.byte_size(ty).max(ByteSize::new(1));
    let size = crate::abi::checked_slot_size(size, pos, "a variadic argument");
    StackSlot {
        bytes: size
            .align_up(eight)
            .expect("a frame slot rounded to an eightbyte still fits"),
        align: types.align(ty).max(eight),
    }
}

/// Where the first variadic argument of a Darwin call sits, given where the
/// named arguments that overflowed their registers end.
///
/// Named arguments pack at their natural size ([`StackedArgs::Natural`]), so
/// they can end on any byte; every variadic slot starts on at least an
/// eight-byte boundary ([`darwin_va_slot`]). The caller lays the first one
/// out from here, and the callee's `va_start` points here.
pub(crate) fn darwin_va_area_start(named_end: i64) -> i64 {
    (named_end + 7) & !7
}

/// How a platform lays out the *named* arguments that did not fit in
/// registers.
///
/// This is the one rule both sides of a call ask: the caller's outgoing
/// argument area and the callee's incoming parameter offsets are laid out by
/// [`StackedArgs::slot`] and [`StackSlot::place`] and nothing else, so the two
/// cannot drift apart the way they could when each counted slots for itself.
/// Variadic arguments on Apple targets follow [`darwin_va_slot`] instead.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum StackedArgs {
    /// AAPCS64 §6.4.2 stages C.12-C.16: the next stacked-argument address is
    /// rounded up to `max(8, alignment)` and the argument's size to a
    /// multiple of eight, so every argument takes whole eight-byte granules.
    /// A `char` occupies eight bytes.
    Granules,
    /// Apple arm64 ("Writing ARM64 code for Apple platforms"): a scalar takes
    /// its natural size at its natural alignment -- a `char` one byte, a
    /// `short` two at an even offset -- and an HFA packs its elements at the
    /// element's alignment. A composite that is not an HFA is still rounded
    /// to eight-byte granules, because clang coerces it to an array of
    /// `i64` (or an `i128`) before it is placed, exactly as AAPCS64 does.
    Natural,
}

impl StackedArgs {
    /// The rule `target` lays its stacked named arguments out by.
    pub fn of(target: &crate::target::Target) -> Self {
        if target.os == crate::target::Os::MacOS {
            StackedArgs::Natural
        } else {
            StackedArgs::Granules
        }
    }

    /// The slot a named argument of type `ty` occupies once it is on the
    /// stack.
    ///
    /// Only asked of an argument that is passed at all: a zero-sized type
    /// (`ArgClass::Ignore`) never reaches the stack.
    pub fn slot(self, types: &TypeTable, ty: TypeId) -> StackSlot {
        let class = Aapcs64Abi::new().classify_param(ty, types);
        // An argument replaced by a pointer to a copy (stage C.4) is that
        // pointer on the stack, whatever the object is.
        let eight = Align::of_bytes(8);
        if matches!(class, ArgClass::Indirect { .. }) {
            return StackSlot::POINTER;
        }
        // An HFA is at most four elements of at most sixteen bytes, and any
        // other class that reaches the stack by value at most sixteen bytes.
        let bytes = match class {
            ArgClass::Hfa { base, count } => ByteSize::new(base.bytes().get() * u64::from(count)),
            _ => types.byte_size(ty),
        };
        match self {
            StackedArgs::Natural => match class {
                ArgClass::Hfa { base, .. } => StackSlot {
                    bytes,
                    align: Align::of_bytes(base.bytes().get()),
                },
                _ if types.is_aggregate_or_complex(ty) => StackedArgs::Granules.slot(types, ty),
                _ => StackSlot {
                    bytes,
                    align: types.natural_align(ty),
                },
            },
            StackedArgs::Granules => StackSlot {
                bytes: bytes
                    .align_up(eight)
                    .expect("a stacked argument passed by value is at most sixteen bytes"),
                align: stacked_argument_alignment(types, ty),
            },
        }
    }
}

/// The bytes a stacked argument occupies and the alignment its start needs,
/// both relative to the base of the argument area.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct StackSlot {
    pub bytes: ByteSize,
    pub align: Align,
}

impl StackSlot {
    /// One pointer's slot: what an argument replaced by a pointer to a copy
    /// occupies, however large the copy is.
    pub const POINTER: StackSlot = StackSlot {
        bytes: ByteSize::new(8),
        align: Align::EIGHT,
    };

    /// Place this slot at the first suitably aligned offset at or after `at`,
    /// returning where it starts and where the next argument may begin.
    ///
    /// The rounding applies to the offset within the argument area -- the
    /// NSAA of stage C -- not to any frame displacement the area happens to
    /// sit at.
    pub fn place(self, at: i64) -> (i64, i64) {
        let align = ByteSize::new(self.align.bytes()).to_i64();
        let start = at.saturating_add(align - 1) & !(align - 1);
        (start, start.saturating_add(self.bytes.to_i64()))
    }
}

/// Maximum aggregate size that can be passed in registers.
/// Structs larger than 16 bytes must use sret (unless HFA).
const MAX_AGGREGATE_BYTES: ByteSize = ByteSize::new(16);

/// The size one X register carries.
const EIGHTBYTE: ByteSize = ByteSize::new(8);

/// Maximum number of HFA/HVA elements.
const MAX_HFA_ELEMENTS: u8 = 4;

/// The HFA element type for a complex value, or `None` if it cannot be passed
/// in V registers.
///
/// A `_Complex` is a two-member homogeneous aggregate, so the only question is
/// how wide a member is — and that is a question about *width*, not about how
/// the type is spelled. Apple makes `long double` a 64-bit double, so
/// `long double _Complex` is an ordinary pair of doubles there, as clang
/// passes it.
///
/// On aarch64 Linux `long double` is IEEE binary128, which occupies a whole Q
/// register -- so `long double _Complex` is a two-element HVA in q0/q1, the
/// same shape as the narrower complex types, not an indirect return.
fn complex_hfa_base(ty: TypeId, types: &TypeTable) -> Option<HfaBase> {
    match types.value_bits(types.complex_base(ty)).get() {
        16 => Some(HfaBase::Float16),
        32 => Some(HfaBase::Float32),
        64 => Some(HfaBase::Float64),
        128 => Some(HfaBase::Float128),
        _ => None,
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub struct Aapcs64Abi {
    /// Apple's variant: clang, Darwin's compiler, returns small integer
    /// vectors in V0 where gcc returns them in a general register.
    darwin: bool,
}

/// A GNU complex integer's argument or return class under AAPCS64.
///
/// It is a composite type with no floating members, so it is never an HFA:
/// §5.4.2 stage C.10 puts a composite of sixteen bytes or fewer in one X
/// register per eightbyte, and anything larger travels by reference. That
/// makes `_Complex int` X(n), `_Complex long` X(n)+X(n+1), and
/// `_Complex __int128` -- thirty-two bytes -- indirect.
///
/// Asked before every integer path, because a complex type carries its base's
/// kind: `_Complex long` satisfied `is_integer` and was handed a single X
/// register for a sixteen-byte value.
fn classify_complex_integer(types: &TypeTable, ty: TypeId) -> ArgClass {
    let size_bytes = types.byte_size(ty);
    if size_bytes > MAX_AGGREGATE_BYTES {
        return ArgClass::Indirect {
            align: types.align(ty),
            size_bytes,
        };
    }
    let size_bits = types.value_bits(ty);
    ArgClass::Direct {
        classes: vec![RegClass::Integer; size_bits.get().div_ceil(64) as usize],
        size_bits,
    }
}

impl Aapcs64Abi {
    /// Create a new AAPCS64 ABI classifier.
    pub fn new() -> Self {
        Self { darwin: false }
    }

    /// The classifier for `os`'s variant of AAPCS64.
    pub fn for_os(os: crate::target::Os) -> Self {
        Self {
            darwin: os == crate::target::Os::MacOS,
        }
    }

    /// Check if a type is a potential HFA base type (scalar float or double).
    /// Keyed on the member's *width* rather than its kind, so Darwin's 64-bit
    /// `long double` still answers Float64 while the base standard's 128-bit
    /// one answers Float128. Complex types are NOT single scalar HFA elements
    /// (a complex float flattens to two elements in `try_classify_hfa`).
    fn is_hfa_base_type(&self, kind: TypeKind, typ: TypeId, types: &TypeTable) -> Option<HfaBase> {
        if types.is_complex(typ) {
            return None;
        }
        match kind {
            // AAPCS64 admits half precision as a base type.
            TypeKind::Float16 => Some(HfaBase::Float16),
            TypeKind::Float => Some(HfaBase::Float32),
            TypeKind::Double => Some(HfaBase::Float64),
            TypeKind::Float128 => Some(HfaBase::Float128),
            TypeKind::LongDouble => match types.value_bits(typ).get() {
                64 => Some(HfaBase::Float64),
                128 => Some(HfaBase::Float128),
                _ => None,
            },
            _ => None,
        }
    }

    /// Try to classify an aggregate as an HFA (Homogeneous Floating-Point Aggregate).
    ///
    /// Returns Some(base, count) if the type is an HFA with 1..=4 identical
    /// floating-point or short-vector fundamental members and no padding
    /// (total byte size equals `count * base.bytes()`).
    fn try_classify_hfa(&self, ty: TypeId, types: &TypeTable) -> Option<(HfaBase, u8)> {
        let kind = types.kind(ty);
        let typ = types.get(ty);

        // A complex floating-point type flattens to two fundamental elements of
        // its real base; complex integers are never HFAs.
        if types.is_complex(ty) {
            if types.is_complex_float(ty) {
                return complex_hfa_base(ty, types).map(|b| (b, 2));
            }
            return None;
        }

        // A vector member is one short vector (AAPCS64 4.1.2), whatever its
        // lanes: an aggregate of up to four of one size is a Homogeneous
        // Short-Vector Aggregate, passed as an HFA is.
        if types.is_vector(ty) {
            return match types.byte_size(ty).get() {
                8 => Some((HfaBase::ShortVector64, 1)),
                16 => Some((HfaBase::ShortVector128, 1)),
                _ => None,
            };
        }

        // Only structs, unions, and arrays can be HFAs
        if !is_aggregate(kind) && kind != TypeKind::Array {
            return None;
        }

        // For arrays, the element contributes however many members it has.
        if kind == TypeKind::Array {
            let elem_ty = typ.base?;
            let len = typ.extent.known()?;
            let elem_kind = types.kind(elem_ty);
            let (base, per_element) = match self.is_hfa_base_type(elem_kind, elem_ty, types) {
                Some(base) => (base, 1u8),
                None => self.try_classify_hfa(elem_ty, types)?,
            };
            let total = len.get().checked_mul(u64::from(per_element))?;
            if (1..=u64::from(MAX_HFA_ELEMENTS)).contains(&total)
                && base.bytes().get().checked_mul(total) == Some(types.byte_size(ty).get())
            {
                return Some((base, total as u8));
            }
            return None;
        }

        // For structs and unions, check all non-empty members.
        let composite = typ.composite.as_ref()?;
        let mut base_type: Option<HfaBase> = None;
        let mut count: u8 = 0;
        let overlaps = kind == TypeKind::Union;
        let add = |count: &mut u8, n: u8| {
            *count = if overlaps {
                (*count).max(n)
            } else {
                count.saturating_add(n)
            };
        };

        for member in &composite.members {
            // Zero-width bit-fields allocate nothing (C17 6.7.2.1p12).
            if member.bit_width == Some(0) {
                continue;
            }
            let field_ty = member.typ;
            let field_kind = types.kind(field_ty);

            // Zero-sized aggregate or array members (e.g. `struct {} e;` or
            // `int a[0];`) contribute no fundamental members.
            if types.byte_size(field_ty).is_zero()
                && (is_aggregate(field_kind) || field_kind == TypeKind::Array)
            {
                continue;
            }

            if let Some(field_base) = self.is_hfa_base_type(field_kind, field_ty, types) {
                if let Some(existing_base) = base_type {
                    if existing_base != field_base {
                        return None;
                    }
                } else {
                    base_type = Some(field_base);
                }
                add(&mut count, 1);
            } else if types.is_complex(field_ty)
                || is_aggregate(field_kind)
                || matches!(field_kind, TypeKind::Array | TypeKind::Vector)
            {
                let (nested_base, nested_count) = self.try_classify_hfa(field_ty, types)?;
                if let Some(existing_base) = base_type {
                    if existing_base != nested_base {
                        return None;
                    }
                } else {
                    base_type = Some(nested_base);
                }
                add(&mut count, nested_count);
            } else {
                return None;
            }

            if count > MAX_HFA_ELEMENTS {
                return None;
            }
        }

        // AAPCS64 5.9.5: an HFA/HVA has 1..=4 fundamental elements and no
        // internal or trailing padding (total size == count * element size).
        let base = base_type?;
        if (1..=MAX_HFA_ELEMENTS).contains(&count)
            && base.bytes().get().checked_mul(u64::from(count)) == Some(types.byte_size(ty).get())
        {
            Some((base, count))
        } else {
            None
        }
    }

    /// Classify an aggregate type.
    fn classify_aggregate(&self, ty: TypeId, types: &TypeTable) -> ArgClass {
        let size_bytes = types.byte_size(ty);

        // Empty struct
        if size_bytes.is_zero() {
            return ArgClass::Ignore;
        }

        // Try HFA classification first
        if let Some((base, count)) = self.try_classify_hfa(ty, types) {
            return ArgClass::Hfa { base, count };
        }

        // Non-HFA aggregates: check size
        if size_bytes > MAX_AGGREGATE_BYTES {
            // Large aggregate - pass by reference
            return ArgClass::Indirect {
                align: types.align(ty),
                size_bytes,
            };
        }

        // Small aggregate (≤16 bytes) - pass in X registers
        let size_bits = types.value_bits(ty);
        if size_bytes <= EIGHTBYTE {
            ArgClass::Direct {
                classes: vec![RegClass::Integer],
                size_bits,
            }
        } else {
            // 9-16 bytes: use two registers
            ArgClass::Direct {
                classes: vec![RegClass::Integer, RegClass::Integer],
                size_bits,
            }
        }
    }
}

impl Abi for Aapcs64Abi {
    /// Stage B.4: a composite over sixteen bytes is replaced by a pointer to
    /// a caller-made copy.
    fn indirect_param_is_reference(&self) -> bool {
        true
    }

    /// gcc's convention ([`super::native_vector_carrier`]), but for a
    /// vector of four bytes or fewer, where each compiler has its own:
    ///
    /// - clang on Darwin coerces any one -- integer or floating lanes -- to
    ///   `i32`: a general register, or four bytes of the stack once those
    ///   run out, whatever its size. So the one- and two-byte `v1qi`,
    ///   `v2qi`, `v1hi` and `v1hf` travel as an `unsigned int` too; as the
    ///   integer of their own size they took one or two bytes of the stack,
    ///   and every stacked argument after them was misplaced.
    /// - gcc gives a floating one neither register class: it lays it on the
    ///   stack in an eight-byte slot and sends every later general-register
    ///   argument there too, leaving the V registers alone. Its carrier is a
    ///   type of its own, classed [`ArgClass::Stacked`]. An integer one is
    ///   the unsigned integer of its size.
    fn vector_carrier(&self, vec: TypeId, types: &TypeTable) -> TypeId {
        if self.darwin && types.byte_size(vec) <= ByteSize::new(4) {
            return types.uint_id;
        }
        if types.is_small_float_vector(vec) {
            return types.vector_stack_carrier(vec);
        }
        super::native_vector_carrier(vec, types)
    }

    /// A vector of four bytes or fewer is returned other than it is passed.
    ///
    /// gcc returns a floating one in a general register, as the unsigned
    /// integer of its size is -- W0, zero-extended at two bytes.
    ///
    /// clang on Darwin returns any one in V0: a single lane in its low bits
    /// -- as a `float` carrying those bits travels, or a `_Float16` for the
    /// two-byte `v1hf`, which LLVM returns in H0 -- and integer lanes, when
    /// there are several, widened to fill D0
    /// ([`Self::vector_return_widened`]). Floating lanes are not widened:
    /// LLVM legalizes `<2 x half>` by adding lanes, so `v2hf` is the low
    /// four bytes of D0, as a `float` carrying them is.
    fn vector_return_carrier(&self, vec: TypeId, types: &TypeTable) -> TypeId {
        if let Some(widened) = self.vector_return_widened(vec, types) {
            return self.vector_carrier(widened, types);
        }
        let bytes = types.byte_size(vec);
        let small = types.vector_lanes(vec).is_some() && bytes <= ByteSize::new(4);
        if self.darwin && small {
            return if types.is_small_float_vector(vec) && bytes == ByteSize::new(2) {
                types.float16_id
            } else {
                types.float_id
            };
        }
        if types.is_small_float_vector(vec) {
            return super::small_vector_bits(bytes, types);
        }
        self.vector_carrier(vec, types)
    }

    /// On Darwin, an integer vector of several lanes and four bytes or fewer
    /// is returned with its lanes widened to fill D0: `v2hi` as two 32-bit
    /// lanes, `v4qi` as four 16-bit ones, as LLVM legalizes the type.
    fn vector_return_widened(&self, vec: TypeId, types: &TypeTable) -> Option<TypeId> {
        self.darwin.then(|| types.vector_widened(vec)).flatten()
    }

    fn classify_param(&self, ty: TypeId, types: &TypeTable) -> ArgClass {
        if types.is_vector(ty) {
            return self.classify_param(self.vector_carrier(ty, types), types);
        }
        if types.is_vector_stack_carrier(ty) {
            return ArgClass::Stacked {
                size_bytes: types.byte_size(ty),
            };
        }
        let kind = types.kind(ty);

        // `__attribute__((transparent_union))` passes the union exactly as its
        // first member would be passed. Substituted here rather than on the
        // declared type, so the front end still sees a union and can check an
        // argument against every member. Without this, `RegClass::merge` folds
        // the members together and rule (d) makes `union { float f; int i; }`
        // INTEGER where gcc hands it over in SSE.
        if let Some(first) = types.transparent_union_first_member(ty) {
            return self.classify_param(first, types);
        }

        // Void type - ignore
        if kind == TypeKind::Void {
            return ArgClass::Ignore;
        }

        // Complex integers, before any integer path: see
        // `classify_complex_integer`. The sub-32-bit path below would have
        // sign-extended `_Complex short` as a scalar, overwriting the
        // imaginary half.
        if types.is_complex_integer(ty) {
            return classify_complex_integer(types, ty);
        }

        // Integer types smaller than 32 bits need extension
        // AAPCS64: "the size of the argument is rounded up to 4 bytes"
        if is_integer(kind) && types.value_bits(ty) < Bits::new(32) {
            let signed = !types.is_unsigned(ty);
            return ArgClass::Extend {
                signed,
                size_bits: types.value_bits(ty),
            };
        }

        // 128-bit integer types: two consecutive GP registers, 16-byte aligned
        if kind == TypeKind::Int128 {
            return ArgClass::Direct {
                classes: vec![RegClass::Integer, RegClass::Integer],
                size_bits: types.value_bits(ty),
            };
        }

        // Integer and pointer types - pass in X registers
        if is_integer(kind) || is_pointer(kind) {
            return ArgClass::Direct {
                classes: vec![RegClass::Integer],
                size_bits: types.value_bits(ty),
            };
        }

        // Complex types: a two-member HFA, in V registers.
        //
        // Must be tested BEFORE `is_float`, because a complex type carries its
        // *base's* kind — `float _Complex` answers `TypeKind::Float`. Testing
        // the other way round classified every complex parameter as a single
        // scalar V register, so the imaginary half was never passed and every
        // later floating-point argument sat one register too high.
        // `classify_return` already had the order right.
        if types.is_complex_float(ty) {
            if let Some(base) = complex_hfa_base(ty, types) {
                return ArgClass::Hfa { base, count: 2 };
            }
            return ArgClass::Indirect {
                align: Align::of_bytes(16),
                size_bytes: types.byte_size(ty),
            };
        }

        // Floating-point types - pass in V registers
        if is_float(kind) {
            return ArgClass::Direct {
                classes: vec![RegClass::Sse], // Using Sse for FP registers
                size_bits: types.value_bits(ty),
            };
        }

        // Aggregate types (struct, union)
        if is_aggregate(kind) {
            return self.classify_aggregate(ty, types);
        }

        // Arrays - in parameter context, usually decay to pointers
        // but if passed by value, classify as aggregate
        if kind == TypeKind::Array {
            return self.classify_aggregate(ty, types);
        }

        // Function types (function pointers)
        if kind == TypeKind::Function {
            return ArgClass::Direct {
                classes: vec![RegClass::Integer],
                size_bits: Bits::new(64),
            };
        }

        // Default: small values in registers, large by reference
        let size_bytes = types.byte_size(ty);
        if size_bytes <= EIGHTBYTE {
            ArgClass::Direct {
                classes: vec![RegClass::Integer],
                size_bits: types.value_bits(ty),
            }
        } else if size_bytes <= MAX_AGGREGATE_BYTES {
            ArgClass::Direct {
                classes: vec![RegClass::Integer, RegClass::Integer],
                size_bits: types.value_bits(ty),
            }
        } else {
            ArgClass::Indirect {
                align: types.align(ty),
                size_bytes,
            }
        }
    }

    fn classify_return(&self, ty: TypeId, types: &TypeTable) -> ArgClass {
        if types.is_vector(ty) {
            return self.classify_return(self.vector_return_carrier(ty, types), types);
        }
        let kind = types.kind(ty);

        // Void return
        if kind == TypeKind::Void {
            return ArgClass::Ignore;
        }

        // Complex integers, before any integer path: see
        // `classify_complex_integer`.
        if types.is_complex_integer(ty) {
            return classify_complex_integer(types, ty);
        }

        // 128-bit integer types: return in X0+X1
        if kind == TypeKind::Int128 {
            return ArgClass::Direct {
                classes: vec![RegClass::Integer, RegClass::Integer],
                size_bits: types.value_bits(ty),
            };
        }

        // Integer and pointer types - return in X0
        if is_integer(kind) || is_pointer(kind) {
            return ArgClass::Direct {
                classes: vec![RegClass::Integer],
                size_bits: types.value_bits(ty),
            };
        }

        // Complex types - return as HFA (must check BEFORE is_float since complex
        // types have TypeKind::Float/Double/LongDouble)
        if types.is_complex_float(ty) {
            if let Some(base) = complex_hfa_base(ty, types) {
                return ArgClass::Hfa { base, count: 2 };
            }
            return ArgClass::Indirect {
                align: Align::of_bytes(16),
                size_bytes: types.byte_size(ty),
            };
        }

        // Floating-point types (non-complex) - return in V0
        if is_float(kind) {
            return ArgClass::Direct {
                classes: vec![RegClass::Sse],
                size_bits: types.value_bits(ty),
            };
        }

        let size_bytes = types.byte_size(ty);

        // Aggregate types (shared with `classify_param` so empty structs and
        // HFAs follow one rule in both directions).
        if is_aggregate(kind) {
            return self.classify_aggregate(ty, types);
        }

        // Default
        if size_bytes <= EIGHTBYTE {
            ArgClass::Direct {
                classes: vec![RegClass::Integer],
                size_bits: types.value_bits(ty),
            }
        } else {
            ArgClass::Indirect {
                align: types.align(ty),
                size_bytes,
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::target::{Arch, Os, Target};
    use crate::types::{CompositeType, MemberAlign, StructMember, Type};

    /// `argument_alignment` follows the members, not the type's own attribute.
    ///
    /// Every row here was read off gcc's own aarch64 output; the doc comment on
    /// the function records the offsets. The two that a naive "walk the
    /// members" implementation gets wrong are the packed struct (whose `#pragma pack`
    /// cap is recorded nowhere but `member_align`) and the attributed typedef
    /// (whose attribute lives in `explicit_align`, not in a composite).
    #[test]
    fn argument_alignment_follows_the_members() {
        fn member(typ: TypeId, written: Option<u32>) -> StructMember {
            StructMember {
                name: crate::strings::StringId::default(),
                typ,
                offset: crate::units::ByteSize::ZERO,
                bit_width: None,
                bit_offset: None,
                access_bytes: None,
                align: MemberAlign {
                    written,
                    packed: false,
                },
            }
        }
        // `align` is what the type reports to the language; `member_align` is
        // what the members require. An `aligned(N)` attribute raises only the
        // first, which is the whole distinction being tested.
        fn composite(
            types: &mut TypeTable,
            members: Vec<StructMember>,
            size: usize,
            align: usize,
            member_align: usize,
        ) -> TypeId {
            types.intern(Type::struct_type(CompositeType {
                tag: None,
                members,
                enum_constants: vec![],
                size: crate::units::ByteSize::from_usize(size),
                align: crate::units::Align::of_bytes(align as u64),
                member_align: crate::units::Align::of_bytes(member_align as u64),
                user_align: None,
                is_complete: true,
                transparent: false,
                reverse_order: false,
                anon_id: None,
                tag_type: None,
            }))
        }

        let mut types = TypeTable::new(&Target::new(Arch::Aarch64, Os::Linux));
        let d = types.double_id;
        let ll = types.longlong_id;
        let i128 = types.int128_id;

        // Four doubles: the members want 8, and an `aligned(32)` attribute on
        // the struct does not change what the ABI passes.
        let plain = composite(&mut types, vec![member(d, None); 4], 32, 8, 8);
        let over = composite(&mut types, vec![member(d, None); 4], 32, 32, 8);
        // A member's own alignment does count.
        let member_aligned = composite(
            &mut types,
            vec![member(ll, Some(16)), member(ll, None)],
            16,
            16,
            16,
        );
        // Packed: `member_align` is the only record that the pack cap ever
        // applied, and the result floors at 8 rather than at 1.
        let packed = composite(&mut types, vec![member(ll, None)], 8, 1, 1);
        // Naturally 16-aligned composite.
        let nat16 = composite(&mut types, vec![member(i128, None)], 16, 16, 16);
        // An attributed typedef records itself in `explicit_align`, which
        // `natural_alignment` already ignores.
        let mut attributed = types.get(ll).clone();
        attributed.explicit_align = Some(32);
        let attributed = types.intern(attributed);

        let a = |bytes| Align::of_bytes(bytes);
        assert_eq!(argument_alignment(&types, plain), a(8));
        assert_eq!(
            argument_alignment(&types, over),
            a(8),
            "a struct's own aligned(32) must not reach the argument area"
        );
        assert_eq!(argument_alignment(&types, member_aligned), a(16));
        assert_eq!(argument_alignment(&types, packed), a(8));
        assert_eq!(argument_alignment(&types, nat16), a(16));
        assert_eq!(argument_alignment(&types, i128), a(16));
        assert_eq!(
            argument_alignment(&types, attributed),
            a(8),
            "an attributed typedef must not reach the argument area either"
        );
    }

    /// A union's members overlap, so it is an HFA of its *largest* member, not
    /// of all of them put together.
    ///
    /// Summing them made `union { double v; double d; }` -- eight bytes -- a
    /// two-element HFA: the callee read sixteen bytes out of it and the caller
    /// wrote sixteen back into an eight-byte slot, over whatever followed. On
    /// Apple arm64, where `long double` is `double`, that is exactly what
    /// `union { long double v; double d; }` is, and it corrupted the frame.
    #[test]
    fn a_union_is_an_hfa_of_its_largest_member() {
        let abi = Aapcs64Abi::new();
        let mut types = TypeTable::new(&Target::new(Arch::Aarch64, Os::Linux));
        let d = types.double_id;
        let member = |t| StructMember {
            name: crate::strings::StringId::default(),
            typ: t,
            offset: crate::units::ByteSize::ZERO,
            bit_width: None,
            bit_offset: None,
            access_bytes: None,
            align: MemberAlign::NATURAL,
        };
        let m0 = member(d);
        let m1 = member(d);
        let u = types.intern(Type::union_type(CompositeType {
            tag: None,
            members: vec![m0, m1],
            enum_constants: vec![],
            size: crate::units::ByteSize::new(8),
            align: crate::units::Align::of_bytes(8),
            member_align: crate::units::Align::of_bytes(8),
            user_align: None,
            is_complete: true,
            transparent: false,
            reverse_order: false,
            anon_id: None,
            tag_type: None,
        }));
        assert!(
            matches!(
                abi.classify_return(u, &types),
                ArgClass::Hfa { count: 1, .. }
            ),
            "a union of two doubles is one element, got {:?}",
            abi.classify_return(u, &types)
        );

        // A *struct* of two doubles really is two elements.
        let s0 = member(d);
        let mut s1 = member(d);
        s1.offset = crate::units::ByteSize::new(8);
        let st = types.intern(Type::struct_type(CompositeType {
            tag: None,
            members: vec![s0, s1],
            enum_constants: vec![],
            size: crate::units::ByteSize::new(16),
            align: crate::units::Align::of_bytes(8),
            member_align: crate::units::Align::of_bytes(8),
            user_align: None,
            is_complete: true,
            transparent: false,
            reverse_order: false,
            anon_id: None,
            tag_type: None,
        }));
        assert!(
            matches!(
                abi.classify_return(st, &types),
                ArgClass::Hfa { count: 2, .. }
            ),
            "a struct of two doubles is two elements, got {:?}",
            abi.classify_return(st, &types)
        );
    }

    /// A struct of `members` at the given offsets, sized and aligned as C
    /// lays it out.
    fn record(types: &mut TypeTable, members: &[(TypeId, usize)], size: usize) -> TypeId {
        let align = members
            .iter()
            .map(|(t, _)| types.align(*t))
            .max()
            .unwrap_or(Align::ONE);
        types.intern(Type::struct_type(CompositeType {
            tag: None,
            members: members
                .iter()
                .map(|&(typ, offset)| StructMember {
                    name: crate::strings::StringId::default(),
                    typ,
                    offset: crate::units::ByteSize::from_usize(offset),
                    bit_width: None,
                    bit_offset: None,
                    access_bytes: None,
                    align: MemberAlign::NATURAL,
                })
                .collect(),
            enum_constants: vec![],
            size: crate::units::ByteSize::from_usize(size),
            align,
            member_align: align,
            user_align: None,
            is_complete: true,
            transparent: false,
            reverse_order: false,
            anon_id: None,
            tag_type: None,
        }))
    }

    /// The slot each kind of named argument takes once it is on the stack,
    /// under AAPCS64's granules and under Apple's natural packing.
    ///
    /// Apple's rule ("Writing ARM64 code for Apple platforms"): a scalar at
    /// its own size and alignment, an HFA at its element's, and a composite
    /// that is not an HFA in eight-byte granules -- clang coerces it to
    /// `i64`s before it is placed. Anything over sixteen bytes is a pointer.
    #[test]
    fn stacked_argument_slots_per_platform() {
        for os in [Os::Linux, Os::MacOS] {
            let target = Target::new(Arch::Aarch64, os);
            let mut types = TypeTable::new(&target);
            let (c, sh, f, d, h, l) = (
                types.char_id,
                types.short_id,
                types.float_id,
                types.double_id,
                types.float16_id,
                types.long_id,
            );
            let s3 = record(&mut types, &[(c, 0), (c, 1), (c, 2)], 3);
            let s5 = record(&mut types, &[(c, 0), (c, 1), (c, 2), (c, 3), (c, 4)], 5);
            let s6 = record(&mut types, &[(sh, 0), (sh, 2), (sh, 4)], 6);
            let s16 = record(&mut types, &[(l, 0), (l, 8)], 16);
            let big = record(&mut types, &[(l, 0), (l, 8), (l, 16)], 24);
            let f1 = record(&mut types, &[(f, 0)], 4);
            let f3 = record(&mut types, &[(f, 0), (f, 4), (f, 8)], 12);
            let d2 = record(&mut types, &[(d, 0), (d, 8)], 16);
            let h3 = record(&mut types, &[(h, 0), (h, 2), (h, 4)], 6);
            let ptr = types.void_ptr_id;

            let slot = |bytes, align| StackSlot {
                bytes: ByteSize::new(bytes),
                align: Align::of_bytes(align),
            };
            let darwin = os == Os::MacOS;
            // (type, what, Apple's slot); AAPCS64 rounds each up to granules.
            let rows = [
                (types.bool_id, "_Bool", slot(1, 1)),
                (c, "char", slot(1, 1)),
                (sh, "short", slot(2, 2)),
                (types.int_id, "int", slot(4, 4)),
                (l, "long", slot(8, 8)),
                (ptr, "void *", slot(8, 8)),
                (h, "_Float16", slot(2, 2)),
                (f, "float", slot(4, 4)),
                (d, "double", slot(8, 8)),
                (types.int128_id, "__int128", slot(16, 16)),
                (s3, "struct of 3 chars", slot(8, 8)),
                (s5, "struct of 5 chars", slot(8, 8)),
                (s6, "struct of 3 shorts", slot(8, 8)),
                (s16, "struct of 2 longs", slot(16, 8)),
                (big, "24-byte struct (by reference)", slot(8, 8)),
                (f1, "struct { float; }", slot(4, 4)),
                (f3, "HFA of 3 floats", slot(12, 4)),
                (d2, "HFA of 2 doubles", slot(16, 8)),
                (h3, "HFA of 3 _Float16", slot(6, 2)),
                (types.complex_float_id, "float _Complex", slot(8, 4)),
                (types.complex_double_id, "double _Complex", slot(16, 8)),
            ];
            let stacked = StackedArgs::of(&target);
            for (ty, what, apple) in rows {
                let want = if darwin {
                    apple
                } else {
                    StackSlot {
                        bytes: apple.bytes.align_up(Align::of_bytes(8)).unwrap(),
                        align: apple.align.clamp(Align::of_bytes(8), Align::of_bytes(16)),
                    }
                };
                assert_eq!(stacked.slot(&types, ty), want, "{what} on {os:?}");
            }

            // `long double` is binary128 on Linux and a double on Apple.
            let ld = stacked.slot(&types, types.longdouble_id);
            assert_eq!(ld, if darwin { slot(8, 8) } else { slot(16, 16) });

            // Placed one after another from the area's base.
            let mut at = 0;
            let offsets: Vec<i64> = [c, f3, c, s3, sh, d]
                .into_iter()
                .map(|t| {
                    let (start, end) = stacked.slot(&types, t).place(at);
                    at = end;
                    start
                })
                .collect();
            if darwin {
                assert_eq!(offsets, [0, 4, 16, 24, 32, 40]);
                assert_eq!(at, 48);
            } else {
                assert_eq!(offsets, [0, 8, 24, 32, 40, 48]);
                assert_eq!(at, 56);
            }
        }
    }

    /// A Darwin callee's `va_list` starts where its caller began laying the
    /// variadic arguments out: past the packed named ones, on a granule.
    #[test]
    fn darwin_variadics_start_on_a_granule() {
        assert_eq!(darwin_va_area_start(0), 0);
        assert_eq!(darwin_va_area_start(1), 8);
        assert_eq!(darwin_va_area_start(8), 8);
        assert_eq!(darwin_va_area_start(25), 32);
    }

    #[test]
    fn gr_run_start_skips_even_rounding_on_darwin() {
        let target = Target::new(Arch::Aarch64, Os::Linux);
        let types = TypeTable::new(&target);
        // Base AAPCS64 rounds 16-byte aligned __int128 from odd NGRN to even.
        assert_eq!(
            gr_run_start(&types, types.int128_id, 1, 2, 8, StackedArgs::Granules),
            Some(2)
        );
        assert_eq!(
            gr_run_start(&types, types.int128_id, 7, 2, 8, StackedArgs::Granules),
            None
        );
        // Apple Darwin PCS does NOT round to even register numbers.
        assert_eq!(
            gr_run_start(&types, types.int128_id, 1, 2, 8, StackedArgs::Natural),
            Some(1)
        );
        assert_eq!(
            gr_run_start(&types, types.int128_id, 5, 2, 8, StackedArgs::Natural),
            Some(5)
        );
        assert_eq!(
            gr_run_start(&types, types.int128_id, 7, 2, 8, StackedArgs::Natural),
            None
        );
    }

    #[test]
    fn test_abi_creation() {
        assert!(!Aapcs64Abi::new().darwin);
        assert!(!Aapcs64Abi::for_os(Os::Linux).darwin);
        assert!(Aapcs64Abi::for_os(Os::MacOS).darwin);
    }

    /// A complex value is a two-member HFA whose element width — not whose
    /// type *name* — decides the register class. Apple's `long double` is a
    /// 64-bit double, so `long double _Complex` belongs in two D registers
    /// like any other pair of doubles, which is what clang does.
    #[test]
    fn complex_is_classified_by_element_width() {
        use crate::target::{Arch, Os, Target};

        let abi = Aapcs64Abi::new();
        let two_f32 = ArgClass::Hfa {
            base: HfaBase::Float32,
            count: 2,
        };
        let two_f64 = ArgClass::Hfa {
            base: HfaBase::Float64,
            count: 2,
        };

        // A two-element HVA either way -- only the element width differs.
        // Apple makes `long double` a 64-bit double; the base standard makes it
        // IEEE binary128, which occupies a whole Q register.
        //
        // This asserted `Indirect` on Linux while `HfaBase` had no 128-bit
        // form. gcc disagrees: for `long double _Complex g(void)` it emits no
        // x8 indirect-result pointer and reads the real part straight out of
        // q0, which is only possible if the value came back in q0/q1.
        let two_f128 = ArgClass::Hfa {
            base: HfaBase::Float128,
            count: 2,
        };

        for (os, long_double) in [(Os::MacOS, two_f64.clone()), (Os::Linux, two_f128)] {
            let target = Target::new(Arch::Aarch64, os);
            let types = TypeTable::new(&target);

            for classify in [
                Aapcs64Abi::classify_param as fn(&Aapcs64Abi, TypeId, &TypeTable) -> ArgClass,
                Aapcs64Abi::classify_return,
            ] {
                assert_eq!(
                    classify(&abi, types.complex_float_id, &types),
                    two_f32,
                    "float _Complex on {:?}",
                    os
                );
                assert_eq!(
                    classify(&abi, types.complex_double_id, &types),
                    two_f64,
                    "double _Complex on {:?}",
                    os
                );
                assert_eq!(
                    classify(&abi, types.complex_longdouble_id, &types),
                    long_double,
                    "long double _Complex on {:?}",
                    os
                );
            }
        }
    }

    /// A union with more than four overlapping `float` members is still a
    /// 1-element HFA under AAPCS64 5.9.5, and an empty struct returns
    /// `Ignore` just as it is passed (ARCH-1).
    #[test]
    fn five_member_float_union_is_hfa_and_empty_struct_returns_ignore() {
        use crate::types::{CompositeType, MemberAlign, StructMember, Type};

        let abi = Aapcs64Abi::new();
        let target = Target::new(Arch::Aarch64, Os::Linux);
        let mut types = TypeTable::new(&target);

        let mut u5 = CompositeType::incomplete(None);
        for _ in 0..5 {
            u5.members.push(StructMember {
                name: crate::strings::StringId::default(),
                typ: types.float_id,
                offset: ByteSize::ZERO,
                bit_width: None,
                bit_offset: None,
                access_bytes: None,
                align: MemberAlign::NATURAL,
            });
        }
        u5.size = ByteSize::new(4);
        u5.align = Align::of_bytes(4);
        u5.member_align = Align::of_bytes(4);
        u5.is_complete = true;
        let u5_ty = types.intern(Type::union_type(u5));
        let want = ArgClass::Hfa {
            base: HfaBase::Float32,
            count: 1,
        };
        assert_eq!(abi.classify_param(u5_ty, &types), want);
        assert_eq!(abi.classify_return(u5_ty, &types), want);

        let mut empty = CompositeType::incomplete(None);
        empty.size = ByteSize::ZERO;
        empty.align = Align::of_bytes(1);
        empty.member_align = Align::of_bytes(1);
        empty.is_complete = true;
        let empty_ty = types.intern(Type::struct_type(empty));
        assert_eq!(abi.classify_param(empty_ty, &types), ArgClass::Ignore);
        assert_eq!(abi.classify_return(empty_ty, &types), ArgClass::Ignore);
    }

    #[test]
    fn hfa_handles_complex_members_trailing_padding_and_empty_members() {
        use crate::types::{CompositeType, MemberAlign, StructMember, Type};

        let abi = Aapcs64Abi::new();
        let target = Target::new(Arch::Aarch64, Os::Linux);
        let mut types = TypeTable::new(&target);

        let complex_double = types.make_complex(types.double_id);
        let mut sc = CompositeType::incomplete(None);
        sc.members.push(StructMember {
            name: crate::strings::StringId::default(),
            typ: complex_double,
            offset: ByteSize::ZERO,
            bit_width: None,
            bit_offset: None,
            access_bytes: None,
            align: MemberAlign::NATURAL,
        });
        sc.size = ByteSize::new(16);
        sc.align = Align::of_bytes(8);
        sc.member_align = Align::of_bytes(8);
        sc.is_complete = true;
        let sc_ty = types.intern(Type::struct_type(sc));
        assert_eq!(
            abi.classify_param(sc_ty, &types),
            ArgClass::Hfa {
                base: HfaBase::Float64,
                count: 2
            }
        );

        // Over-aligned single-float struct (16 bytes with trailing padding): not an HFA.
        let mut padded = CompositeType::incomplete(None);
        padded.members.push(StructMember {
            name: crate::strings::StringId::default(),
            typ: types.float_id,
            offset: ByteSize::ZERO,
            bit_width: None,
            bit_offset: None,
            access_bytes: None,
            align: MemberAlign::NATURAL,
        });
        padded.size = ByteSize::new(16);
        padded.align = Align::of_bytes(16);
        padded.member_align = Align::of_bytes(4);
        padded.is_complete = true;
        let padded_ty = types.intern(Type::struct_type(padded));
        assert!(matches!(
            abi.classify_param(padded_ty, &types),
            ArgClass::Direct { .. }
        ));

        // Struct with an empty struct member between two floats: still a 2-float HFA.
        let mut empty = CompositeType::incomplete(None);
        empty.size = ByteSize::ZERO;
        empty.align = Align::of_bytes(1);
        empty.member_align = Align::of_bytes(1);
        empty.is_complete = true;
        let empty_ty = types.intern(Type::struct_type(empty));

        let mut hfa_empty = CompositeType::incomplete(None);
        hfa_empty.members.push(StructMember {
            name: crate::strings::StringId::default(),
            typ: types.float_id,
            offset: ByteSize::ZERO,
            bit_width: None,
            bit_offset: None,
            access_bytes: None,
            align: MemberAlign::NATURAL,
        });
        hfa_empty.members.push(StructMember {
            name: crate::strings::StringId::default(),
            typ: empty_ty,
            offset: ByteSize::new(4),
            bit_width: None,
            bit_offset: None,
            access_bytes: None,
            align: MemberAlign::NATURAL,
        });
        hfa_empty.members.push(StructMember {
            name: crate::strings::StringId::default(),
            typ: types.float_id,
            offset: ByteSize::new(4),
            bit_width: None,
            bit_offset: None,
            access_bytes: None,
            align: MemberAlign::NATURAL,
        });
        hfa_empty.size = ByteSize::new(8);
        hfa_empty.align = Align::of_bytes(4);
        hfa_empty.member_align = Align::of_bytes(4);
        hfa_empty.is_complete = true;
        let hfa_empty_ty = types.intern(Type::struct_type(hfa_empty));
        assert_eq!(
            abi.classify_param(hfa_empty_ty, &types),
            ArgClass::Hfa {
                base: HfaBase::Float32,
                count: 2
            }
        );
    }
}
