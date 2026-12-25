//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// System V AMD64 ABI implementation
//
// Reference: System V Application Binary Interface AMD64 Architecture
// Processor Supplement (https://refspecs.linuxbase.org/elf/x86_64-abi-0.99.pdf)
//
// Key rules:
// - Arguments passed in RDI, RSI, RDX, RCX, R8, R9 (INTEGER) and XMM0-XMM7 (SSE)
// - Return values in RAX, RDX (INTEGER) or XMM0, XMM1 (SSE)
// - Structs > 16 bytes: returned via sret (hidden pointer in RDI), passed by value on stack
// - Structs 9-16 bytes may use two registers
// - Each eightbyte is classified independently, then merged
//

use super::{is_aggregate, is_float, is_integer, is_pointer, Abi, ArgClass, RegClass};
use crate::types::{TypeId, TypeKind, TypeTable};
use crate::units::{Align, Bits, ByteSize};

/// Maximum aggregate size that can be passed in registers.
/// Structs larger than 16 bytes must use sret.
const MAX_AGGREGATE_BYTES: ByteSize = ByteSize::new(16);

/// The size of an eightbyte.
const EIGHTBYTE: ByteSize = ByteSize::new(8);

/// Size of an eightbyte in bits.
const EIGHTBYTE_BITS: u32 = 64;

/// System V AMD64 ABI implementation.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub struct SysVAmd64Abi;

/// True when an aggregate parameter of this type is System V MEMORY class:
/// its bytes travel on the stack by value rather than as a pointer in a
/// register.
///
/// Over two eightbytes that is every aggregate. At or below, it is one whose
/// eightbyte holds a `long double` -- directly, or merged with something else.
/// The backend needs the same answer in three places (the incoming location,
/// the prologue, and the caller's copy), and spelling it as `size > 128` in
/// each is what let the small cases pass a pointer where gcc passes bytes.
pub fn param_is_memory_class(typ: TypeId, types: &TypeTable) -> bool {
    let kind = types.kind(typ);
    // A GNU complex integer wider than two eightbytes -- `_Complex __int128`
    // is thirty-two bytes -- is MEMORY class like any other oversized object.
    // The kind test alone cannot see it, because a complex type carries its
    // base's kind, and it was then given a general register holding its
    // address.
    if types.is_complex_integer(typ) {
        return matches!(
            SysVAmd64Abi::new().classify_param(typ, types),
            ArgClass::Indirect { .. }
        );
    }
    (kind == TypeKind::Struct || kind == TypeKind::Union)
        && matches!(
            SysVAmd64Abi::new().classify_param(typ, types),
            ArgClass::Indirect { .. }
        )
}

/// Whether the ABI ignores this parameter entirely.
///
/// A zero-sized type -- `struct { char x[0]; }`, a GNU extension -- occupies
/// neither a register nor a stack slot, so both the caller and the callee must
/// step over it *without* charging a register. They did not agree: the call
/// site's layout skipped it while the register setup and the callee's
/// prologue each gave it one, so every later argument was read from the wrong
/// register, and nine arguments past a zero-sized one ran the index off the
/// end of the file and panicked the compiler.
pub fn param_is_ignored(typ: TypeId, types: &TypeTable) -> bool {
    matches!(
        SysVAmd64Abi::new().classify_param(typ, types),
        ArgClass::Ignore
    )
}

/// The register classes a nine-to-sixteen-byte aggregate parameter arrives in,
/// or `None` if it does not arrive in registers.
///
/// Two eightbytes, in order: `[Integer, Integer]` for `struct { long a, b; }`,
/// `[Sse, Integer]` for `struct { double a; int b; }`, and so on. The order is
/// load-bearing -- it says which eightbyte goes to a general register and which
/// to an SSE one, and the caller and the prologue must walk it the same way.
///
/// MEMORY-class aggregates answer `None` here; they are
/// [`param_is_memory_class`]. So does an all-SSE one of a single register,
/// which [`sse_struct_regs`] already describes.
pub fn struct_param_classes(typ: TypeId, types: &TypeTable) -> Option<Vec<RegClass>> {
    let kind = types.kind(typ);
    let bytes = types.byte_size(typ);
    // A GNU complex integer answers here at *every* register-passable size,
    // including eight bytes and under. A struct that small holds its value in
    // the argument pseudo and moves with an ordinary register move, but a
    // complex value is always addressed, so even the one-register form needs
    // the load-from-address walk this describes.
    if types.is_complex_integer(typ) {
        return match SysVAmd64Abi::new().classify_param(typ, types) {
            ArgClass::Direct { classes, .. } => Some(classes),
            _ => None,
        };
    }
    if (kind != TypeKind::Struct && kind != TypeKind::Union)
        || types.is_complex(typ)
        || bytes <= EIGHTBYTE
        || bytes > MAX_AGGREGATE_BYTES
    {
        return None;
    }
    match SysVAmd64Abi::new().classify_param(typ, types) {
        ArgClass::Direct { classes, .. } if !classes.is_empty() => Some(classes),
        _ => None,
    }
}

/// How many SSE registers an all-SSE aggregate of nine to sixteen bytes
/// occupies, or `None` if it is not one.
///
/// A struct of two doubles takes two. One holding nothing but a `__float128`
/// takes **one**: SSE+SSEUP is a single register carrying all sixteen bytes,
/// and `classes` counts registers rather than eightbytes. Spelling this as
/// `classes.len() == 2` split a binary128 across xmm0 and xmm1, where a
/// gcc-compiled peer reads only the first.
pub fn sse_struct_regs(typ: TypeId, types: &TypeTable) -> Option<usize> {
    let kind = types.kind(typ);
    let bytes = types.byte_size(typ);
    // No lower bound: a struct of eight bytes or fewer whose eightbyte is SSE
    // travels in an XMM register too. Excluding those sent `struct { float v; }`
    // and `struct { _Float16 a, b; }` down the general-register path as
    // arguments, while the *return* side -- which asks the class rather than
    // the size -- had them right, so the two disagreed with each other and with
    // gcc.
    if (kind != TypeKind::Struct && kind != TypeKind::Union)
        || types.is_complex(typ)
        || bytes.is_zero()
        || bytes > MAX_AGGREGATE_BYTES
    {
        return None;
    }
    match SysVAmd64Abi::new().classify_param(typ, types) {
        ArgClass::Direct { classes, .. }
            if !classes.is_empty() && classes.iter().all(|c| *c == RegClass::Sse) =>
        {
            Some(classes.len())
        }
        _ => None,
    }
}

/// Internal AMD64 psABI 3.2.3 eightbyte classes used while classifying an
/// aggregate before projecting to `ArgClass`. Keeping `SseUp`, `X87`, and
/// `X87Up` through the field-merge step implements the exact psABI merge and
/// post-merge rules (e.g., `INTEGER` overriding `X87`/`X87UP`, and `SSE` +
/// `SSEUP` collapsing into a single 128-bit XMM register).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum SysVClass {
    NoClass,
    Integer,
    Sse,
    SseUp,
    X87,
    X87Up,
    Memory,
}

impl SysVClass {
    /// Merge two eightbyte classes per AMD64 psABI 3.2.3p2.
    fn merge(self, other: Self) -> Self {
        use SysVClass::*;
        match (self, other) {
            (a, b) if a == b => a,
            (NoClass, b) => b,
            (a, NoClass) => a,
            (Memory, _) | (_, Memory) => Memory,
            (Integer, _) | (_, Integer) => Integer,
            (X87 | X87Up, _) | (_, X87 | X87Up) => Memory,
            _ => Sse,
        }
    }
}

/// A floating complex type's argument class.
///
/// §3.2.3 classifies the four differently, and it is not "two SSE eightbytes"
/// for any of them but `double _Complex`:
///
/// ```text
///   float _Complex        8 bytes  -> ONE eightbyte, class SSE. Both floats
///                                     are packed into the low 64 bits of a
///                                     single XMM.
///   double _Complex      16 bytes  -> two eightbytes, both SSE.
///   long double _Complex 32 bytes  -> COMPLEX_X87, which is passed in
///                                     MEMORY. There is no XMM form; a value
///                                     in an x87 slot cannot be moved through
///                                     one.
///   _Float128 _Complex   32 bytes  -> SSE, SSEUP, SSE, SSEUP, which the
///                                     post-merger cleanup makes MEMORY: over
///                                     sixteen bytes only a single SSE+SSEUP
///                                     run survives. The backend's
///                                     `complex_sse_regs` already answered no
///                                     registers; answering two here had
///                                     `va_arg` read it from the save area.
/// ```
///
/// The return class is the same but for COMPLEX_X87; see `classify_return`.
fn classify_complex_float(ty: TypeId, types: &TypeTable) -> ArgClass {
    let base_ty = types.complex_base(ty);
    if matches!(
        types.kind(base_ty),
        TypeKind::LongDouble | TypeKind::Float128
    ) {
        return ArgClass::Indirect {
            align: Align::of_bytes(16),
            size_bytes: types.byte_size(ty),
        };
    }
    let total_bits = types.value_bits(ty);
    let classes = if total_bits <= Bits::new(64) {
        vec![RegClass::Sse]
    } else {
        vec![RegClass::Sse, RegClass::Sse]
    };
    ArgClass::Direct {
        classes,
        size_bits: total_bits,
    }
}

/// A GNU complex integer's argument or return class.
///
/// §3.2.3 has no special case for these: the object is classified by its
/// eightbytes like any other, and every eightbyte of an integer pair is
/// INTEGER. So `_Complex int` (8 bytes) travels in one general register,
/// `_Complex long` (16 bytes) in two, and `_Complex __int128` (32 bytes) in
/// memory.
///
/// This has to be asked *before* the plain-integer paths, because a complex
/// type carries the `Int`/`Long` kind of its base: `_Complex long` reached
/// `is_integer` and was given a single register for a sixteen-byte value, and
/// `_Complex char` reached the sub-32-bit path and was sign-extended, which
/// overwrites the imaginary half with a copy of the real one's sign.
fn classify_complex_integer(ty: TypeId, types: &TypeTable) -> ArgClass {
    let size_bytes = types.byte_size(ty);
    if size_bytes > MAX_AGGREGATE_BYTES {
        return ArgClass::Indirect {
            align: Align::of_bytes(16),
            size_bytes,
        };
    }
    let size_bits = types.value_bits(ty);
    let regs = size_bits.get().div_ceil(64) as usize;
    ArgClass::Direct {
        classes: vec![RegClass::Integer; regs],
        size_bits,
    }
}

impl SysVAmd64Abi {
    /// Create a new System V AMD64 ABI classifier.
    pub fn new() -> Self {
        Self
    }

    /// A type no rule above names, in either direction: one general
    /// register when it fits an eightbyte, memory otherwise.
    fn classify_default(&self, ty: TypeId, types: &TypeTable) -> ArgClass {
        let size_bytes = types.byte_size(ty);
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

    /// Merge `cls` into every eightbyte overlapped by `[start_bit, end_bit)`.
    fn merge_bit_range(classes: &mut [SysVClass], start_bit: u32, end_bit: u32, cls: SysVClass) {
        if end_bit <= start_bit {
            return;
        }
        let first_eb = (start_bit / EIGHTBYTE_BITS) as usize;
        let last_eb = ((end_bit - 1) / EIGHTBYTE_BITS) as usize;
        for eb in first_eb..=last_eb {
            if let Some(slot) = classes.get_mut(eb) {
                *slot = slot.merge(cls);
            }
        }
    }

    /// Walk `ty` placed at absolute bit offset `base_bit_offset` within the
    /// enclosing aggregate, merging each leaf's class into the eightbytes it
    /// overlaps. Returns `false` if any leaf forces MEMORY classification
    /// (psABI 3.2.3: one-lane float vector wrapper, `long double _Complex`, or
    /// an unaligned scalar/vector/complex field).
    fn collect_eightbyte_classes(
        &self,
        ty: TypeId,
        base_bit_offset: u32,
        classes: &mut [SysVClass],
        types: &TypeTable,
    ) -> bool {
        // Complex types must be checked before `is_float`/`is_integer` because
        // a complex type carries its base element's `TypeKind`.
        if types.is_complex(ty) {
            let align_bits = (types.align(ty).bytes() as u32) * 8;
            if align_bits > 8 && !base_bit_offset.is_multiple_of(align_bits) {
                return false;
            }
            let base_kind = types.kind(types.complex_base(ty));
            if base_kind == TypeKind::LongDouble {
                return false;
            }
            let cls = if is_float(base_kind) {
                SysVClass::Sse
            } else {
                SysVClass::Integer
            };
            let bits = types.value_bits(ty).get();
            Self::merge_bit_range(classes, base_bit_offset, base_bit_offset + bits, cls);
            return true;
        }

        // Vector members are classified via their ABI carrier; one-lane float
        // wrapper vectors force MEMORY.
        if types.is_vector(ty) {
            if types.vector_wrapper_carrier(ty).is_some() {
                return false;
            }
            let align_bits = (types.align(ty).bytes() as u32) * 8;
            if align_bits > 8 && !base_bit_offset.is_multiple_of(align_bits) {
                return false;
            }
            let carrier = self.vector_carrier(ty, types);
            return self.collect_eightbyte_classes(carrier, base_bit_offset, classes, types);
        }

        let kind = types.kind(ty);

        if kind == TypeKind::Array {
            let typ = types.get(ty);
            let Some(elem_ty) = typ.base else {
                return true;
            };
            let Some(len) = typ.extent.known() else {
                // Flexible array member contributes no bytes when passed by value.
                return true;
            };
            let elem_bits = types.value_bits(elem_ty).get();
            if elem_bits == 0 {
                // Zero-sized element contributes no bytes regardless of array extent.
                return true;
            }
            for idx in 0..len.get() {
                let elem_off = base_bit_offset + (idx as u32) * elem_bits;
                if !self.collect_eightbyte_classes(elem_ty, elem_off, classes, types) {
                    return false;
                }
            }
            return true;
        }

        if is_aggregate(kind) {
            let typ = types.get(ty);
            if let Some(ref composite) = typ.composite {
                for member in &composite.members {
                    match (member.bit_width, member.bit_offset) {
                        // Zero-width bit-field allocates nothing (C17 6.7.2.1p12).
                        (Some(0), _) => continue,
                        // Non-zero bit-field occupies only its allocated bits and
                        // does not trigger the unaligned-field MEMORY rule.
                        (Some(width), Some(bit_offset)) => {
                            let start =
                                base_bit_offset + member.offset.get() as u32 * 8 + bit_offset;
                            Self::merge_bit_range(
                                classes,
                                start,
                                start + width,
                                SysVClass::Integer,
                            );
                        }
                        _ => {
                            let field_off = base_bit_offset + member.offset.get() as u32 * 8;
                            if !self
                                .collect_eightbyte_classes(member.typ, field_off, classes, types)
                            {
                                return false;
                            }
                        }
                    }
                }
            }
            return true;
        }

        if is_integer(kind) || is_pointer(kind) || kind == TypeKind::Function {
            let align_bits = (types.align(ty).bytes() as u32) * 8;
            if align_bits > 8 && !base_bit_offset.is_multiple_of(align_bits) {
                return false;
            }
            let bits = types.value_bits(ty).get();
            Self::merge_bit_range(
                classes,
                base_bit_offset,
                base_bit_offset + bits,
                SysVClass::Integer,
            );
            return true;
        }

        if is_float(kind) {
            let align_bits = (types.align(ty).bytes() as u32) * 8;
            if align_bits > 8 && !base_bit_offset.is_multiple_of(align_bits) {
                return false;
            }
            if kind == TypeKind::LongDouble {
                // psABI 3.2.3: x87 80-bit long double occupies two eightbytes:
                // low 8 bytes are X87, upper bytes are X87UP.
                Self::merge_bit_range(
                    classes,
                    base_bit_offset,
                    base_bit_offset + EIGHTBYTE_BITS,
                    SysVClass::X87,
                );
                Self::merge_bit_range(
                    classes,
                    base_bit_offset + EIGHTBYTE_BITS,
                    base_bit_offset + 2 * EIGHTBYTE_BITS,
                    SysVClass::X87Up,
                );
                return true;
            }
            if kind == TypeKind::Float128 {
                // psABI 3.2.3: __float128 and 16-byte SSE vectors occupy two
                // eightbytes: low 8 bytes are SSE, upper 8 bytes are SSEUP.
                Self::merge_bit_range(
                    classes,
                    base_bit_offset,
                    base_bit_offset + EIGHTBYTE_BITS,
                    SysVClass::Sse,
                );
                Self::merge_bit_range(
                    classes,
                    base_bit_offset + EIGHTBYTE_BITS,
                    base_bit_offset + 2 * EIGHTBYTE_BITS,
                    SysVClass::SseUp,
                );
                return true;
            }
            let bits = types.value_bits(ty).get();
            Self::merge_bit_range(
                classes,
                base_bit_offset,
                base_bit_offset + bits,
                SysVClass::Sse,
            );
            return true;
        }

        false
    }

    /// Classify a complete aggregate type into ArgClass.
    fn classify_aggregate(&self, ty: TypeId, types: &TypeTable, is_return: bool) -> ArgClass {
        let size_bytes = types.byte_size(ty);

        // Rule: Aggregates larger than 2 eightbytes (16 bytes) go to MEMORY
        if size_bytes > MAX_AGGREGATE_BYTES {
            return ArgClass::Indirect {
                align: types.align(ty),
                size_bytes,
            };
        }

        // Empty struct
        if size_bytes.is_zero() {
            return ArgClass::Ignore;
        }

        // Flatten every leaf at its absolute bit offset into eightbytes.
        let size_bits = types.value_bits(ty);
        let num_eightbytes = size_bits.get().div_ceil(EIGHTBYTE_BITS) as usize;
        let mut classes = vec![SysVClass::NoClass; num_eightbytes];
        if !self.collect_eightbyte_classes(ty, 0, &mut classes, types) {
            return ArgClass::Indirect {
                align: types.align(ty),
                size_bytes,
            };
        }

        // Post-merge cleanup per AMD64 psABI 3.2.3p2 step 5:
        // (a) If one of the classes is MEMORY, the whole argument is MEMORY.
        if classes.contains(&SysVClass::Memory) {
            return ArgClass::Indirect {
                align: types.align(ty),
                size_bytes,
            };
        }
        // (b) If X87UP is not preceded by X87, the whole argument is MEMORY.
        for i in 0..classes.len() {
            if classes[i] == SysVClass::X87Up && (i == 0 || classes[i - 1] != SysVClass::X87) {
                return ArgClass::Indirect {
                    align: types.align(ty),
                    size_bytes,
                };
            }
        }
        // (d) If SSEUP is not preceded by SSE or SSEUP, convert it to SSE.
        for i in 0..classes.len() {
            if classes[i] == SysVClass::SseUp
                && (i == 0 || !matches!(classes[i - 1], SysVClass::Sse | SysVClass::SseUp))
            {
                classes[i] = SysVClass::Sse;
            }
        }

        // Remove trailing NO_CLASS.
        while classes.last() == Some(&SysVClass::NoClass) {
            classes.pop();
        }

        if classes.is_empty() {
            return ArgClass::Ignore;
        }

        // X87 + X87UP returns in st(0), and as a parameter is passed in MEMORY.
        if classes == [SysVClass::X87, SysVClass::X87Up] {
            return if is_return {
                ArgClass::X87 { size_bits }
            } else {
                ArgClass::Indirect {
                    align: types.align(ty),
                    size_bytes,
                }
            };
        }
        if classes
            .iter()
            .any(|c| matches!(c, SysVClass::X87 | SysVClass::X87Up))
        {
            return ArgClass::Indirect {
                align: types.align(ty),
                size_bytes,
            };
        }

        // SSE + SSEUP is a single 128-bit XMM register, not two eightbyte regs.
        if classes == [SysVClass::Sse, SysVClass::SseUp] {
            return ArgClass::Direct {
                classes: vec![RegClass::Sse],
                size_bits,
            };
        }

        let reg_classes: Vec<RegClass> = classes
            .into_iter()
            .map(|c| match c {
                SysVClass::Integer => RegClass::Integer,
                SysVClass::Sse => RegClass::Sse,
                other => unreachable!("unexpected SysVClass after post-merge cleanup: {other:?}"),
            })
            .collect();
        ArgClass::Direct {
            classes: reg_classes,
            size_bits,
        }
    }
}

impl Abi for SysVAmd64Abi {
    /// MEMORY class: the bytes themselves go in the argument area.
    fn indirect_param_is_reference(&self) -> bool {
        false
    }

    /// gcc's System V convention, but for one-lane floating vectors --
    /// `float` or `double` -- which it passes in memory and returns through a
    /// hidden pointer: those travel as a struct holding the vector, which is
    /// classed MEMORY just as gcc classes them. A floating vector of four
    /// bytes and several lanes -- `v2hf` -- is SSE class, the low four bytes
    /// of XMM0 both ways, as a `float` carrying them is.
    fn vector_carrier(&self, vec: TypeId, types: &TypeTable) -> TypeId {
        if let Some(wrapper) = types.vector_wrapper_carrier(vec) {
            return wrapper;
        }
        if types.is_small_float_vector(vec) {
            return types.float_id;
        }
        super::native_vector_carrier(vec, types)
    }

    fn classify_param(&self, ty: TypeId, types: &TypeTable) -> ArgClass {
        if types.is_vector(ty) {
            return self.classify_param(self.vector_carrier(ty, types), types);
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
        // `classify_complex_integer`.
        if types.is_complex_integer(ty) {
            return classify_complex_integer(ty, types);
        }

        // Integer types smaller than 32 bits need extension
        if is_integer(kind) && types.value_bits(ty) < Bits::new(32) {
            // Check if type is unsigned
            let signed = !types.is_unsigned(ty);
            return ArgClass::Extend {
                signed,
                size_bits: types.value_bits(ty),
            };
        }

        // 128-bit integer types: two GP registers
        if kind == TypeKind::Int128 {
            return ArgClass::Direct {
                classes: vec![RegClass::Integer, RegClass::Integer],
                size_bits: types.value_bits(ty),
            };
        }

        // Integer and pointer types
        if is_integer(kind) || is_pointer(kind) {
            return ArgClass::Direct {
                classes: vec![RegClass::Integer],
                size_bits: types.value_bits(ty),
            };
        }

        // Complex types - check BEFORE is_float, since a complex type carries
        // the Float/Double/LongDouble kind of its base.
        if types.is_complex(ty) {
            return classify_complex_float(ty, types);
        }

        // Floating-point types (non-complex)
        if is_float(kind) {
            if kind == TypeKind::LongDouble {
                // Long double uses x87, passed on stack
                return ArgClass::Indirect {
                    align: Align::of_bytes(16),
                    size_bytes: types.byte_size(ty),
                };
            }
            return ArgClass::Direct {
                classes: vec![RegClass::Sse],
                size_bits: types.value_bits(ty),
            };
        }

        // Aggregate types (struct, union, array)
        if is_aggregate(kind) {
            return self.classify_aggregate(ty, types, false);
        }

        // Arrays decay to pointers in parameter context. On System V AMD64,
        // `__builtin_va_list` is `struct __va_list_tag[1]`, so as a parameter
        // it also decays to a pointer in one GP register.
        if kind == TypeKind::Array || kind == TypeKind::VaList {
            return ArgClass::Direct {
                classes: vec![RegClass::Integer],
                size_bits: Bits::new(64), // Pointer size
            };
        }

        // Function types (function pointers)
        if kind == TypeKind::Function {
            return ArgClass::Direct {
                classes: vec![RegClass::Integer],
                size_bits: Bits::new(64),
            };
        }

        // Default: pass by value if small enough
        self.classify_default(ty, types)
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
            return classify_complex_integer(ty, types);
        }

        // 128-bit integer types: return in RAX+RDX
        if kind == TypeKind::Int128 {
            return ArgClass::Direct {
                classes: vec![RegClass::Integer, RegClass::Integer],
                size_bits: types.value_bits(ty),
            };
        }

        // Integer and pointer types - return in RAX
        if is_integer(kind) || is_pointer(kind) {
            return ArgClass::Direct {
                classes: vec![RegClass::Integer],
                size_bits: types.value_bits(ty),
            };
        }

        // Complex types - check BEFORE is_float, as in `classify_param`.
        //
        // §3.2.3 returns a value by the class it is passed by, with one
        // exception: COMPLEX_X87 is passed in memory and returned in st(0)
        // (real) and st(1) (imaginary). Everything else is the argument's
        // class -- `_Float128 _Complex` included, which is MEMORY and so
        // comes back through the hidden pointer. Answering two SSE registers
        // for it had the callee load its halves with `fldt`.
        if types.is_complex(ty) {
            if types.kind(types.complex_base(ty)) == TypeKind::LongDouble {
                return ArgClass::X87 {
                    size_bits: types.value_bits(ty),
                };
            }
            return classify_complex_float(ty, types);
        }

        // Floating-point types - return in XMM0 (non-complex)
        if is_float(kind) {
            if kind == TypeKind::LongDouble {
                // Long double returned in ST(0) per System V AMD64 ABI
                return ArgClass::X87 {
                    size_bits: types.value_bits(ty),
                };
            }
            return ArgClass::Direct {
                classes: vec![RegClass::Sse],
                size_bits: types.value_bits(ty),
            };
        }

        // Aggregate types
        if is_aggregate(kind) {
            return self.classify_aggregate(ty, types, true);
        }

        // Default
        self.classify_default(ty, types)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    use crate::target::{Arch, Os, Target};
    use crate::types::{CompositeType, MemberAlign, StructMember, Type};

    #[test]
    fn test_abi_creation() {
        let abi = SysVAmd64Abi::new();
        // Basic sanity - just ensure it constructs
        assert_eq!(format!("{:?}", abi), "SysVAmd64Abi");
    }

    /// A `TypeTable` for the x86-64 System V target these rules describe.
    fn x86_types() -> TypeTable {
        TypeTable::new(&Target::new(Arch::X86_64, Os::Linux))
    }

    /// A one-member struct wrapping `member`.
    fn wrap(types: &mut TypeTable, member: TypeId) -> TypeId {
        let size = types.byte_size(member);
        let align = types.align(member);
        types.intern(Type::struct_type(CompositeType {
            tag: None,
            members: vec![StructMember {
                name: crate::strings::StringId::default(),
                typ: member,
                offset: crate::units::ByteSize::ZERO,
                bit_width: None,
                bit_offset: None,
                access_bytes: None,
                align: MemberAlign::NATURAL,
            }],
            enum_constants: vec![],
            size,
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

    /// `_Float16` is a floating type, scalar or wrapped.
    ///
    /// It was missing from the classifier's `is_float`, so an eightbyte
    /// holding one reached the default arm and answered MEMORY: a
    /// `struct { _Float16 h; }` was returned through a hidden pointer that
    /// nothing ever wrote, and read back as zero. A scalar one fell to the
    /// size-based default and was classified INTEGER, so the argument
    /// accounting charged it a general register while the backend used an SSE
    /// one.
    #[test]
    fn float16_is_classified_as_a_floating_type() {
        let abi = SysVAmd64Abi::new();
        let mut types = x86_types();
        let half = types.float16_id;

        assert!(
            matches!(abi.classify_return(half, &types),
                     ArgClass::Direct { ref classes, .. } if classes == &[RegClass::Sse]),
            "scalar _Float16 returns in an SSE register, got {:?}",
            abi.classify_return(half, &types)
        );
        assert!(
            matches!(abi.classify_param(half, &types),
                     ArgClass::Direct { ref classes, .. } if classes == &[RegClass::Sse]),
            "scalar _Float16 is passed in an SSE register"
        );

        let wrapped = wrap(&mut types, half);
        assert!(
            matches!(abi.classify_return(wrapped, &types),
                     ArgClass::Direct { ref classes, size_bits }
                         if classes == &[RegClass::Sse] && size_bits == Bits::new(16)),
            "struct {{ _Float16 }} returns in one SSE register, got {:?}",
            abi.classify_return(wrapped, &types)
        );
        assert!(
            !matches!(
                abi.classify_return(wrapped, &types),
                ArgClass::Indirect { .. }
            ),
            "struct {{ _Float16 }} must not be returned through a hidden pointer"
        );
    }

    /// An aggregate that is nothing but a `long double` is returned in st(0),
    /// and one that merges it with anything else is MEMORY.
    ///
    /// System V classifies the two eightbytes X87 and X87UP, and X87UP is
    /// preceded by X87, so the merge-to-MEMORY rule does not fire -- gcc emits
    /// `fld1; ret` for `struct R { long double v; } f(void)`. As an *argument*
    /// the class really is MEMORY, which is why only the return arm asks.
    #[test]
    fn a_lone_long_double_aggregate_returns_in_st0() {
        let abi = SysVAmd64Abi::new();
        let mut types = x86_types();
        let ld = types.longdouble_id;

        // Directly, and through the wrappers `sole_scalar_content` sees past.
        let plain = wrap(&mut types, ld);
        let nested = wrap(&mut types, plain);
        let arr1 = types.intern(Type::array(ld, 1));
        let wrapped_arr = wrap(&mut types, arr1);
        for (name, ty) in [
            ("struct { long double }", plain),
            ("struct { struct { long double } }", nested),
            ("struct { long double[1] }", wrapped_arr),
        ] {
            assert!(
                matches!(abi.classify_return(ty, &types), ArgClass::X87 { .. }),
                "{name} returns in st(0), got {:?}",
                abi.classify_return(ty, &types)
            );
            assert!(
                matches!(abi.classify_param(ty, &types), ArgClass::Indirect { .. }),
                "{name} is MEMORY class as an argument"
            );
        }

        // Two elements is not a lone scalar, and neither is a longer array.
        let arr2 = types.intern(Type::array(ld, 2));
        let wrapped_arr2 = wrap(&mut types, arr2);
        assert!(
            matches!(
                abi.classify_return(wrapped_arr2, &types),
                ArgClass::Indirect { .. }
            ),
            "two long doubles are over two eightbytes and go in memory"
        );
    }

    /// An aggregate that is nothing but a `__float128` travels in one SSE
    /// register, not two.
    ///
    /// System V classifies binary128 SSE + SSEUP, and SSEUP never travels on
    /// its own: the pair is one register carrying all sixteen bytes, which is
    /// what a scalar `__float128` has always answered. Counting the eightbytes
    /// instead split the value across xmm0 and xmm1, where a gcc-compiled peer
    /// reads only the first half.
    #[test]
    fn a_lone_binary128_aggregate_travels_in_one_register() {
        let abi = SysVAmd64Abi::new();
        let mut types = x86_types();
        let q = types.float128_id;

        let plain = wrap(&mut types, q);
        let nested = wrap(&mut types, plain);
        for (name, ty) in [
            ("struct { __float128 }", plain),
            ("struct { struct { __float128 } }", nested),
        ] {
            for class in [
                abi.classify_return(ty, &types),
                abi.classify_param(ty, &types),
            ] {
                assert!(
                    matches!(class, ArgClass::Direct { ref classes, size_bits }
                             if classes == &[RegClass::Sse] && size_bits == Bits::new(128)),
                    "{name} takes one SSE register of sixteen bytes, got {class:?}"
                );
            }
        }

        // Merged with anything else it really is two registers, which is the
        // edge that makes the "sole content" restriction load-bearing.
        let d = types.double_id;
        let arr2 = types.intern(Type::array(d, 2));
        let mixed = types.intern(Type::union_type(CompositeType {
            tag: None,
            members: vec![
                StructMember {
                    name: crate::strings::StringId::default(),
                    typ: q,
                    offset: crate::units::ByteSize::ZERO,
                    bit_width: None,
                    bit_offset: None,
                    access_bytes: None,
                    align: MemberAlign::NATURAL,
                },
                StructMember {
                    name: crate::strings::StringId::default(),
                    typ: arr2,
                    offset: crate::units::ByteSize::ZERO,
                    bit_width: None,
                    bit_offset: None,
                    access_bytes: None,
                    align: MemberAlign::NATURAL,
                },
            ],
            enum_constants: vec![],
            size: crate::units::ByteSize::new(16),
            align: crate::units::Align::of_bytes(16),
            member_align: crate::units::Align::of_bytes(16),
            user_align: None,
            is_complete: true,
            transparent: false,
            reverse_order: false,
            anon_id: None,
            tag_type: None,
        }));
        assert!(
            matches!(abi.classify_param(mixed, &types),
                     ArgClass::Direct { ref classes, .. } if classes.len() == 2),
            "a binary128 merged with two doubles is two registers, got {:?}",
            abi.classify_param(mixed, &types)
        );
    }

    /// The other floating types keep the classification they had.
    #[test]
    fn the_other_floating_types_are_unchanged() {
        let abi = SysVAmd64Abi::new();
        let mut types = x86_types();

        for (name, id) in [("float", types.float_id), ("double", types.double_id)] {
            assert!(
                matches!(abi.classify_return(id, &types),
                         ArgClass::Direct { ref classes, .. } if classes == &[RegClass::Sse]),
                "{name} returns in an SSE register"
            );
        }
        // `long double` is x87 and its wrapper is MEMORY as an argument.
        assert!(matches!(
            abi.classify_return(types.longdouble_id, &types),
            ArgClass::X87 { .. }
        ));
        let ld = types.longdouble_id;
        let wrapped_ld = wrap(&mut types, ld);
        assert!(
            matches!(
                abi.classify_param(wrapped_ld, &types),
                ArgClass::Indirect { .. }
            ),
            "a struct holding a long double is MEMORY class as an argument"
        );
    }

    /// A floating complex value comes back by the class it is passed by,
    /// except COMPLEX_X87, which is passed in memory and returned in st(0)
    /// and st(1). `_Float128 _Complex` is MEMORY both ways: it was answered
    /// two SSE eightbytes on return, and the callee loaded its halves with
    /// `fldt` while a gcc caller waited for them through the hidden pointer.
    #[test]
    fn complex_float_returns_by_its_argument_class_but_complex_x87() {
        let abi = SysVAmd64Abi::new();
        let types = x86_types();
        for base in [types.float_id, types.double_id, types.float128_id] {
            let c = types.make_complex(base);
            assert_eq!(
                abi.classify_return(c, &types),
                abi.classify_param(c, &types),
                "{:?}",
                types.kind(base)
            );
        }
        let q = types.make_complex(types.float128_id);
        assert_eq!(
            abi.classify_return(q, &types),
            ArgClass::Indirect {
                align: Align::of_bytes(16),
                size_bytes: ByteSize::new(32)
            }
        );
        let ld = types.make_complex(types.longdouble_id);
        assert!(matches!(
            abi.classify_param(ld, &types),
            ArgClass::Indirect { .. }
        ));
        assert_eq!(
            abi.classify_return(ld, &types),
            ArgClass::X87 {
                size_bits: Bits::new(256)
            }
        );
    }

    /// Bit-offset flattening classifies arrays of mixed-class structs, nested
    /// structs straddling eightbyte boundaries, and packed structs with
    /// unaligned fields per System V psABI 3.2.3 (ARCH-1).
    #[test]
    fn nested_array_and_packed_aggregates_match_sysv_psabi() {
        let abi = SysVAmd64Abi::new();
        let mut types = x86_types();
        let field = |typ, offset| StructMember {
            name: crate::strings::StringId::default(),
            typ,
            offset: ByteSize::new(offset),
            bit_width: None,
            bit_offset: None,
            access_bytes: None,
            align: MemberAlign::NATURAL,
        };
        let make_struct = |types: &mut TypeTable, members, size, align| {
            let mut c = CompositeType::incomplete(None);
            c.members = members;
            c.size = ByteSize::new(size);
            c.align = Align::of_bytes(align);
            c.member_align = c.align;
            c.is_complete = true;
            types.intern(Type::struct_type(c))
        };

        let (char_id, int_id, long_id, float_id, double_id) = (
            types.char_id,
            types.int_id,
            types.long_id,
            types.float_id,
            types.double_id,
        );

        // struct In { double d; long l; }; struct ArrS { struct In a[1]; };
        let inner_ty = make_struct(
            &mut types,
            vec![field(double_id, 0), field(long_id, 8)],
            16,
            8,
        );
        let arr_ty = types.intern(Type::array(inner_ty, 1));
        let arr_s_ty = make_struct(&mut types, vec![field(arr_ty, 0)], 16, 8);
        assert_eq!(
            abi.classify_param(arr_s_ty, &types),
            ArgClass::Direct {
                classes: vec![RegClass::Sse, RegClass::Integer],
                size_bits: Bits::new(128),
            }
        );

        // struct Nest { float a; struct { float b; int c; } s; };
        let sub_ty = make_struct(&mut types, vec![field(float_id, 0), field(int_id, 4)], 8, 4);
        let nest_ty = make_struct(
            &mut types,
            vec![field(float_id, 0), field(sub_ty, 4)],
            12,
            4,
        );
        assert_eq!(
            abi.classify_param(nest_ty, &types),
            ArgClass::Direct {
                classes: vec![RegClass::Sse, RegClass::Integer],
                size_bits: Bits::new(96),
            }
        );

        // struct __attribute__((packed)) Pk { char c; double d; };
        let pk_ty = make_struct(
            &mut types,
            vec![field(char_id, 0), field(double_id, 1)],
            9,
            1,
        );
        assert_eq!(
            abi.classify_param(pk_ty, &types),
            ArgClass::Indirect {
                align: Align::of_bytes(1),
                size_bytes: ByteSize::new(9),
            }
        );

        // CALL-13: struct S { int x; struct E {} a[3_000_000_000UL]; };
        // Classifying an array of zero-sized elements must not iterate `len`
        // times (would take minutes on 3e9 elements).
        let empty_ty = make_struct(&mut types, vec![], 0, 1);
        let huge_zero_arr = types.intern(Type::array(empty_ty, 3_000_000_000));
        let with_zero_arr = make_struct(
            &mut types,
            vec![field(int_id, 0), field(huge_zero_arr, 4)],
            4,
            4,
        );
        assert_eq!(
            abi.classify_param(with_zero_arr, &types),
            ArgClass::Direct {
                classes: vec![RegClass::Integer],
                size_bits: Bits::new(32),
            }
        );
    }
}
