//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Library functions c17 knows by prototype, and calls to them
//
// C17 7.1.4p1 lets an implementation evaluate a library function in place,
// but what the program wrote is still a call: its arguments are checked and
// converted against the prototype (6.5.2.2p2, p7) and its result is a value
// (6.5.2.2p5). So a call to one of these is parsed as a call -- the ordinary
// argument list, the ordinary checks -- and only then handed to the lowering
// the table names for it.
//

use super::ast::{
    Expr, ExprKind, InlineLibraryFn, LibFn, MathErrno, MemoryFn, NarrowedLibraryCall,
};
use super::builtin_args::BuiltinArgs;
use super::parser::{ParseResult, Parser};
use crate::constexpr::ConstScope;
use crate::float::{IntegerRounding, IntegralRounding};
use crate::kw;
use crate::strings::StringId;
use crate::symbol::SymbolId;
use crate::token::lexer::Position;
use crate::types::{FloatClass, TypeId, TypeKind, TypeTable};

/// What the command line says about evaluating library calls in place.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct LibraryCallPolicy {
    /// `-O1` and above. At `-O0` gcc calls the library for a libm function
    /// named by its own spelling, and computes in place only one named
    /// `__builtin_*`; c17 does the same. It also answers
    /// `__builtin_constant_p` of anything it cannot fold with 0 at once,
    /// since no optimizer will run to prove it constant.
    pub optimizing: bool,
    /// `-fmath-errno`, gcc's default: a domain error sets `errno`, so a
    /// function that has one keeps a call for the arguments that raise it.
    pub math_errno: bool,
}

impl Default for LibraryCallPolicy {
    /// gcc's defaults once optimizing: in place, with `errno` kept.
    fn default() -> Self {
        LibraryCallPolicy {
            optimizing: true,
            math_errno: true,
        }
    }
}

impl LibraryCallPolicy {
    /// `func` as the table names it, with `-fno-math-errno` applied: a
    /// function that would report a domain error through `errno` does not.
    fn applied_to(self, func: InlineLibraryFn) -> InlineLibraryFn {
        match func {
            InlineLibraryFn::Sqrt(MathErrno::Set) if !self.math_errno => {
                InlineLibraryFn::Sqrt(MathErrno::Ignored)
            }
            _ => func,
        }
    }

    /// Whether a call to `func`, written with `spelling`, is computed in
    /// place rather than called.
    ///
    /// Always once optimizing. At `-O0` gcc calls the library for the bare
    /// spelling of a libm function, and for any spelling of one that must
    /// set `errno`, since only its optimizer can split a call off for the
    /// arguments that set it. The magnitudes, `copysign` and the complex
    /// accessors are bit operations and moves, and are in place at every
    /// level -- as `abs` and `fabs` are in gcc, which turns them into
    /// operators before anything else sees them. The block memory functions
    /// are their IR operation at every level too: whether one becomes loads
    /// and stores or the library call is decided on the IR
    /// (`ir::memexpand`), where a length that only inlining makes constant
    /// can still be seen.
    ///
    /// `lrint` and `lround` are computed in place only under
    /// `-fno-math-errno`: they have no instruction that sets `errno` for an
    /// argument out of range, and gcc then calls them at every level.
    fn in_place(self, func: InlineLibraryFn, spelling: Spelling) -> bool {
        if matches!(func, InlineLibraryFn::RoundToInteger(_)) && self.math_errno {
            return false;
        }
        if self.optimizing {
            return true;
        }
        match func {
            InlineLibraryFn::IntAbs
            | InlineLibraryFn::Fabs
            | InlineLibraryFn::CopySign
            | InlineLibraryFn::ComplexReal
            | InlineLibraryFn::ComplexImag
            | InlineLibraryFn::Conjugate
            | InlineLibraryFn::Memory(_) => true,
            InlineLibraryFn::Sqrt(MathErrno::Set) => false,
            InlineLibraryFn::Sqrt(MathErrno::Ignored)
            | InlineLibraryFn::RoundToIntegral(_)
            | InlineLibraryFn::RoundToInteger(_)
            | InlineLibraryFn::FMin
            | InlineLibraryFn::FMax
            | InlineLibraryFn::Fma => spelling == Spelling::Reserved,
        }
    }
}

/// A type in one of the prototypes below, or in the bit builtins'
/// (`bit_builtin.rs`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum ProtoType {
    Void,
    Bool,
    Int,
    Long,
    LongLong,
    UShort,
    UInt,
    ULong,
    ULongLong,
    Float,
    Double,
    LongDouble,
    /// `_Float16`.
    Float16,
    /// `_Float128`, where the target has it.
    Float128,
    /// `_Float32`, `_Float64`, `_Float32x` and `_Float64x`: distinct from
    /// the standard types that share their formats.
    Float32,
    Float64,
    Float32x,
    Float64x,
    ComplexFloat,
    ComplexDouble,
    ComplexLongDouble,
    VoidPtr,
    ConstVoidPtr,
    CharPtr,
    ConstCharPtr,
    /// `volatile void *`.
    VolatileVoidPtr,
    /// `const volatile void *`.
    ConstVolatileVoidPtr,
    IntPtr,
    FloatPtr,
    DoublePtr,
    LongDoublePtr,
    /// Pointers to the `_FloatN` and `_FloatNx` types, `modf`'s.
    Float32Ptr,
    Float64Ptr,
    Float32xPtr,
    Float64xPtr,
    Float128Ptr,
    /// `FILE *`. c17 has no `FILE` of its own, so any pointer to an object
    /// stands for it in a declaration; one this synthesizes says `void *`,
    /// which every ABI passes the same way.
    ObjPtr,
    /// `va_list`.
    VaList,
    /// `size_t`, which is `unsigned long` on every target c17 has.
    SizeT,
}

impl ProtoType {
    pub(super) fn id(self, t: &TypeTable) -> TypeId {
        match self {
            ProtoType::Void => t.void_id,
            ProtoType::Bool => t.bool_id,
            ProtoType::Int => t.int_id,
            ProtoType::Long => t.long_id,
            ProtoType::LongLong => t.longlong_id,
            ProtoType::UShort => t.ushort_id,
            ProtoType::UInt => t.uint_id,
            ProtoType::ULong => t.ulong_id,
            ProtoType::ULongLong => t.ulonglong_id,
            ProtoType::Float => t.float_id,
            ProtoType::Double => t.double_id,
            ProtoType::LongDouble => t.longdouble_id,
            ProtoType::Float16 => t.float16_id,
            ProtoType::Float128 => t.float128_id,
            ProtoType::Float32 => t.floating(TypeKind::Float, FloatClass::Interchange),
            ProtoType::Float64 => t.floating(TypeKind::Double, FloatClass::Interchange),
            ProtoType::Float32x => t.floating(TypeKind::Double, FloatClass::Extended),
            ProtoType::Float64x => t.floating(TypeKind::LongDouble, FloatClass::Extended),
            ProtoType::ComplexFloat => t.complex_float_id,
            ProtoType::ComplexDouble => t.complex_double_id,
            ProtoType::ComplexLongDouble => t.complex_longdouble_id,
            ProtoType::VoidPtr | ProtoType::ObjPtr => t.void_ptr_id,
            ProtoType::ConstVoidPtr => t.const_void_ptr_id,
            ProtoType::CharPtr => t.char_ptr_id,
            ProtoType::ConstCharPtr => t.const_char_ptr_id,
            ProtoType::VolatileVoidPtr => t.volatile_void_ptr_id,
            ProtoType::ConstVolatileVoidPtr => t.const_volatile_void_ptr_id,
            ProtoType::IntPtr => t.int_ptr_id,
            ProtoType::FloatPtr => t.float_ptr_id,
            ProtoType::DoublePtr => t.double_ptr_id,
            ProtoType::LongDoublePtr => t.longdouble_ptr_id,
            // Interned with the table: see `TypeTable::new`.
            ProtoType::Float32Ptr => t
                .pointer_to(ProtoType::Float32.id(t))
                .expect("pre-interned _Float32 *"),
            ProtoType::Float64Ptr => t
                .pointer_to(ProtoType::Float64.id(t))
                .expect("pre-interned _Float64 *"),
            ProtoType::Float32xPtr => t
                .pointer_to(ProtoType::Float32x.id(t))
                .expect("pre-interned _Float32x *"),
            ProtoType::Float64xPtr => t
                .pointer_to(ProtoType::Float64x.id(t))
                .expect("pre-interned _Float64x *"),
            ProtoType::Float128Ptr => t
                .pointer_to(t.float128_id)
                .expect("pre-interned _Float128 *"),
            ProtoType::VaList => t.va_list_id,
            ProtoType::SizeT => t.ulong_id,
        }
    }

    /// Whether a declaration's `declared` type is this one.
    fn accepts(self, declared: TypeId, t: &TypeTable) -> bool {
        let pointee = || {
            (t.kind(declared) == TypeKind::Pointer)
                .then(|| t.base_type(declared))
                .flatten()
                .map(|b| t.kind(b))
        };
        match self {
            ProtoType::ObjPtr => pointee().is_some_and(|k| k != TypeKind::Function),
            // However the declaration spells it: the builtin type, or the
            // pointer an array-typed one adjusts to as a parameter.
            ProtoType::VaList => {
                t.kind(declared) == TypeKind::VaList || pointee() == Some(TypeKind::VaList)
            }
            _ => t.types_compatible(declared, self.id(t)),
        }
    }
}

/// Which spelling of a library builtin named it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Spelling {
    /// The library's own name (`abs`): the program's to displace, and a
    /// builtin only where it is being called.
    Bare,
    /// The `__builtin_` name, reserved to the implementation in every scope.
    Reserved,
}

/// What a call to a library function c17 knows becomes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Evaluation {
    /// Computed in place: an [`ExprKind::InlineLibraryCall`].
    InPlace(InlineLibraryFn),
    /// An ordinary call, tagged with what it calls so that the optimizer
    /// may fold it (`ir::libcall_fold`).
    Call(LibFn),
    /// An ordinary call the optimizer knows nothing more about.
    Plain,
}

/// A library function c17 knows by prototype.
#[derive(Debug)]
pub(super) struct LibraryBuiltin {
    /// The library's name for the function, which is also its bare keyword.
    bare: StringId,
    /// The `__builtin_` spelling this table parses, for a function computed
    /// in place. A called function's `__builtin_` spelling is an ordinary
    /// call to the library (`parse_library_builtin`), which finds its row
    /// here by the bare name.
    reserved: Option<StringId>,
    ret: ProtoType,
    params: &'static [ProtoType],
    /// Whether `...` follows `params`.
    variadic: bool,
    /// What a call computes, once its arguments have been checked.
    eval: Evaluation,
}

/// A function computed in place.
const fn entry(
    bare: StringId,
    reserved: StringId,
    ret: ProtoType,
    params: &'static [ProtoType],
    func: InlineLibraryFn,
) -> LibraryBuiltin {
    LibraryBuiltin {
        bare,
        reserved: Some(reserved),
        ret,
        params,
        variadic: false,
        eval: Evaluation::InPlace(func),
    }
}

/// A function called, whose result the optimizer may know.
const fn known(
    bare: StringId,
    ret: ProtoType,
    params: &'static [ProtoType],
    variadic: bool,
    func: LibFn,
) -> LibraryBuiltin {
    LibraryBuiltin {
        bare,
        reserved: None,
        ret,
        params,
        variadic,
        eval: Evaluation::Call(func),
    }
}

/// A function called, of which nothing is known but its prototype: what a
/// `__builtin_` spelling of it calls, and what an implicit declaration of
/// it under `-fpermissive` returns.
const fn plain(
    bare: StringId,
    ret: ProtoType,
    params: &'static [ProtoType],
    variadic: bool,
) -> LibraryBuiltin {
    LibraryBuiltin {
        bare,
        reserved: None,
        ret,
        params,
        variadic,
        eval: Evaluation::Plain,
    }
}

/// Every library builtin, with its prototype and how it is evaluated.
///
/// `intmax_t` is `long` on every target c17 has. The `_chk` rows are glibc's
/// declarations, so a header that declares one after a call has declared it
/// from here agrees with it.
#[rustfmt::skip]
static LIBRARY_BUILTINS: &[LibraryBuiltin] = {
    use InlineLibraryFn as F;
    use IntegerRounding as I;
    use IntegralRounding as R;
    use LibFn as L;
    use MemoryFn as M;
    use ProtoType::*;
    const SQRT: F = F::Sqrt(MathErrno::Set);
    const FIXED: bool = false;
    const VARIADIC: bool = true;
    &[
        //    bare            reserved                 returns            parameters                        computes
        entry(kw::ABS,        kw::BUILTIN_ABS,         Int,               &[Int],                           F::IntAbs),
        entry(kw::LABS,       kw::BUILTIN_LABS,        Long,              &[Long],                          F::IntAbs),
        entry(kw::LLABS,      kw::BUILTIN_LLABS,       LongLong,          &[LongLong],                      F::IntAbs),
        entry(kw::IMAXABS,    kw::BUILTIN_IMAXABS,     Long,              &[Long],                          F::IntAbs),
        entry(kw::FABS,       kw::BUILTIN_FABS,        Double,            &[Double],                        F::Fabs),
        entry(kw::FABSF,      kw::BUILTIN_FABSF,       Float,             &[Float],                         F::Fabs),
        entry(kw::FABSL,      kw::BUILTIN_FABSL,       LongDouble,        &[LongDouble],                    F::Fabs),
        entry(kw::COPYSIGN,   kw::BUILTIN_COPYSIGN,    Double,            &[Double, Double],                F::CopySign),
        entry(kw::COPYSIGNF,  kw::BUILTIN_COPYSIGNF,   Float,             &[Float, Float],                  F::CopySign),
        entry(kw::COPYSIGNL,  kw::BUILTIN_COPYSIGNL,   LongDouble,        &[LongDouble, LongDouble],        F::CopySign),
        entry(kw::FABSF32,    kw::BUILTIN_FABSF32,     Float32,           &[Float32],                       F::Fabs),
        entry(kw::FABSF64,    kw::BUILTIN_FABSF64,     Float64,           &[Float64],                       F::Fabs),
        entry(kw::FABSF32X,   kw::BUILTIN_FABSF32X,    Float32x,          &[Float32x],                      F::Fabs),
        entry(kw::FABSF64X,   kw::BUILTIN_FABSF64X,    Float64x,          &[Float64x],                      F::Fabs),
        entry(kw::FABSF128,   kw::BUILTIN_FABSF128,    Float128,          &[Float128],                      F::Fabs),
        entry(kw::FABSQ,      kw::BUILTIN_FABSQ,       Float128,          &[Float128],                      F::Fabs),
        entry(kw::COPYSIGNF32,  kw::BUILTIN_COPYSIGNF32,  Float32,        &[Float32, Float32],              F::CopySign),
        entry(kw::COPYSIGNF64,  kw::BUILTIN_COPYSIGNF64,  Float64,        &[Float64, Float64],              F::CopySign),
        entry(kw::COPYSIGNF32X, kw::BUILTIN_COPYSIGNF32X, Float32x,       &[Float32x, Float32x],            F::CopySign),
        entry(kw::COPYSIGNF64X, kw::BUILTIN_COPYSIGNF64X, Float64x,       &[Float64x, Float64x],            F::CopySign),
        entry(kw::COPYSIGNF128, kw::BUILTIN_COPYSIGNF128, Float128,       &[Float128, Float128],            F::CopySign),
        entry(kw::COPYSIGNQ,    kw::BUILTIN_COPYSIGNQ,    Float128,       &[Float128, Float128],            F::CopySign),
        entry(kw::SQRT,       kw::BUILTIN_SQRT,        Double,            &[Double],                        SQRT),
        entry(kw::SQRTF,      kw::BUILTIN_SQRTF,       Float,             &[Float],                         SQRT),
        entry(kw::SQRTL,      kw::BUILTIN_SQRTL,       LongDouble,        &[LongDouble],                    SQRT),
        entry(kw::FLOOR,      kw::BUILTIN_FLOOR,       Double,            &[Double],                        F::RoundToIntegral(R::Floor)),
        entry(kw::FLOORF,     kw::BUILTIN_FLOORF,      Float,             &[Float],                         F::RoundToIntegral(R::Floor)),
        entry(kw::CEIL,       kw::BUILTIN_CEIL,        Double,            &[Double],                        F::RoundToIntegral(R::Ceil)),
        entry(kw::CEILF,      kw::BUILTIN_CEILF,       Float,             &[Float],                         F::RoundToIntegral(R::Ceil)),
        entry(kw::TRUNC,      kw::BUILTIN_TRUNC,       Double,            &[Double],                        F::RoundToIntegral(R::Trunc)),
        entry(kw::TRUNCF,     kw::BUILTIN_TRUNCF,      Float,             &[Float],                         F::RoundToIntegral(R::Trunc)),
        entry(kw::ROUND,      kw::BUILTIN_ROUND,       Double,            &[Double],                        F::RoundToIntegral(R::Round)),
        entry(kw::ROUNDF,     kw::BUILTIN_ROUNDF,      Float,             &[Float],                         F::RoundToIntegral(R::Round)),
        entry(kw::RINT,       kw::BUILTIN_RINT,        Double,            &[Double],                        F::RoundToIntegral(R::Rint)),
        entry(kw::RINTF,      kw::BUILTIN_RINTF,       Float,             &[Float],                         F::RoundToIntegral(R::Rint)),
        entry(kw::NEARBYINT,  kw::BUILTIN_NEARBYINT,   Double,            &[Double],                        F::RoundToIntegral(R::NearbyInt)),
        entry(kw::NEARBYINTF, kw::BUILTIN_NEARBYINTF,  Float,             &[Float],                         F::RoundToIntegral(R::NearbyInt)),
        entry(kw::FMIN,       kw::BUILTIN_FMIN,        Double,            &[Double, Double],                F::FMin),
        entry(kw::FMINF,      kw::BUILTIN_FMINF,       Float,             &[Float, Float],                  F::FMin),
        entry(kw::FMAX,       kw::BUILTIN_FMAX,        Double,            &[Double, Double],                F::FMax),
        entry(kw::FMAXF,      kw::BUILTIN_FMAXF,       Float,             &[Float, Float],                  F::FMax),
        entry(kw::FMA,        kw::BUILTIN_FMA,         Double,            &[Double, Double, Double],        F::Fma),
        entry(kw::FMAF,       kw::BUILTIN_FMAF,        Float,             &[Float, Float, Float],           F::Fma),
        entry(kw::CREAL,      kw::BUILTIN_CREAL,       Double,            &[ComplexDouble],                 F::ComplexReal),
        entry(kw::CREALF,     kw::BUILTIN_CREALF,      Float,             &[ComplexFloat],                  F::ComplexReal),
        entry(kw::CREALL,     kw::BUILTIN_CREALL,      LongDouble,        &[ComplexLongDouble],             F::ComplexReal),
        entry(kw::CIMAG,      kw::BUILTIN_CIMAG,       Double,            &[ComplexDouble],                 F::ComplexImag),
        entry(kw::CIMAGF,     kw::BUILTIN_CIMAGF,      Float,             &[ComplexFloat],                  F::ComplexImag),
        entry(kw::CIMAGL,     kw::BUILTIN_CIMAGL,      LongDouble,        &[ComplexLongDouble],             F::ComplexImag),
        entry(kw::CONJ,       kw::BUILTIN_CONJ,        ComplexDouble,     &[ComplexDouble],                 F::Conjugate),
        entry(kw::CONJF,      kw::BUILTIN_CONJF,       ComplexFloat,      &[ComplexFloat],                  F::Conjugate),
        entry(kw::CONJL,      kw::BUILTIN_CONJL,       ComplexLongDouble, &[ComplexLongDouble],             F::Conjugate),
        entry(kw::MEMCPY,     kw::BUILTIN_MEMCPY,      VoidPtr,           &[VoidPtr, ConstVoidPtr, SizeT],  F::Memory(M::Copy)),
        entry(kw::MEMSET,     kw::BUILTIN_MEMSET,      VoidPtr,           &[VoidPtr, Int, SizeT],           F::Memory(M::Set)),
        entry(kw::MEMMOVE,    kw::BUILTIN_MEMMOVE,     VoidPtr,           &[VoidPtr, ConstVoidPtr, SizeT],  F::Memory(M::Move)),
        entry(kw::MEMPCPY,    kw::BUILTIN_MEMPCPY,     VoidPtr,           &[VoidPtr, ConstVoidPtr, SizeT],  F::Memory(M::CopyToEnd)),
        entry(kw::BCOPY,      kw::BUILTIN_BCOPY,       Void,              &[ConstVoidPtr, VoidPtr, SizeT],  F::Memory(M::MoveSourceFirst)),
        //    name                   returns       parameters                                  `...`     calls
        known(kw::STRLEN,            SizeT,        &[ConstCharPtr],                            FIXED,    L::Strlen),
        known(kw::STRNLEN,           SizeT,        &[ConstCharPtr, SizeT],                     FIXED,    L::Strnlen),
        known(kw::STRCMP,            Int,          &[ConstCharPtr, ConstCharPtr],              FIXED,    L::Strcmp),
        known(kw::STRNCMP,           Int,          &[ConstCharPtr, ConstCharPtr, SizeT],       FIXED,    L::Strncmp),
        known(kw::MEMCMP,            Int,          &[ConstVoidPtr, ConstVoidPtr, SizeT],       FIXED,    L::Memcmp),
        known(kw::STRCHR,            CharPtr,      &[ConstCharPtr, Int],                       FIXED,    L::Strchr),
        known(kw::INDEX,             CharPtr,      &[ConstCharPtr, Int],                       FIXED,    L::Strchr),
        known(kw::STRRCHR,           CharPtr,      &[ConstCharPtr, Int],                       FIXED,    L::Strrchr),
        known(kw::RINDEX,            CharPtr,      &[ConstCharPtr, Int],                       FIXED,    L::Strrchr),
        known(kw::MEMCHR,            VoidPtr,      &[ConstVoidPtr, Int, SizeT],                FIXED,    L::Memchr),
        known(kw::STRSTR,            CharPtr,      &[ConstCharPtr, ConstCharPtr],              FIXED,    L::Strstr),
        known(kw::STRPBRK,           CharPtr,      &[ConstCharPtr, ConstCharPtr],              FIXED,    L::Strpbrk),
        known(kw::STRCSPN,           SizeT,        &[ConstCharPtr, ConstCharPtr],              FIXED,    L::Strcspn),
        known(kw::STRCPY,            CharPtr,      &[CharPtr, ConstCharPtr],                   FIXED,    L::Strcpy),
        known(kw::STPCPY,            CharPtr,      &[CharPtr, ConstCharPtr],                   FIXED,    L::Stpcpy),
        known(kw::STRNCPY,           CharPtr,      &[CharPtr, ConstCharPtr, SizeT],            FIXED,    L::Strncpy),
        known(kw::STRCAT,            CharPtr,      &[CharPtr, ConstCharPtr],                   FIXED,    L::Strcat),
        known(kw::STRNCAT,           CharPtr,      &[CharPtr, ConstCharPtr, SizeT],            FIXED,    L::Strncat),
        known(kw::SPRINTF,           Int,          &[CharPtr, ConstCharPtr],                   VARIADIC, L::Sprintf),
        known(kw::PRINTF,            Int,          &[ConstCharPtr],                            VARIADIC, L::Printf),
        known(kw::PRINTF_UNLOCKED,   Int,          &[ConstCharPtr],                            VARIADIC, L::PrintfUnlocked),
        known(kw::VPRINTF,           Int,          &[ConstCharPtr, VaList],                    FIXED,    L::Vprintf),
        known(kw::PRINTF_CHK,        Int,          &[Int, ConstCharPtr],                       VARIADIC, L::PrintfChk),
        known(kw::VPRINTF_CHK,       Int,          &[Int, ConstCharPtr, VaList],               FIXED,    L::VprintfChk),
        known(kw::FPRINTF,           Int,          &[ObjPtr, ConstCharPtr],                    VARIADIC, L::Fprintf),
        known(kw::FPRINTF_UNLOCKED,  Int,          &[ObjPtr, ConstCharPtr],                    VARIADIC, L::FprintfUnlocked),
        known(kw::VFPRINTF,          Int,          &[ObjPtr, ConstCharPtr, VaList],            FIXED,    L::Vfprintf),
        known(kw::FPRINTF_CHK,       Int,          &[ObjPtr, Int, ConstCharPtr],               VARIADIC, L::FprintfChk),
        known(kw::VFPRINTF_CHK,      Int,          &[ObjPtr, Int, ConstCharPtr, VaList],       FIXED,    L::VfprintfChk),
        known(kw::FPUTS,             Int,          &[ConstCharPtr, ObjPtr],                    FIXED,    L::Fputs),
        known(kw::FPUTS_UNLOCKED,    Int,          &[ConstCharPtr, ObjPtr],                    FIXED,    L::FputsUnlocked),
        known(kw::PUTS,              Int,          &[ConstCharPtr],                            FIXED,    L::Puts),
        known(kw::PUTCHAR,           Int,          &[Int],                                     FIXED,    L::Putchar),
        known(kw::FPUTC,             Int,          &[Int, ObjPtr],                             FIXED,    L::Fputc),
        known(kw::FWRITE,            SizeT,        &[ConstVoidPtr, SizeT, SizeT, ObjPtr],      FIXED,    L::Fwrite),
        known(kw::STRDUP,            CharPtr,      &[ConstCharPtr],                            FIXED,    L::Strdup),
        known(kw::STRNDUP,           CharPtr,      &[ConstCharPtr, SizeT],                     FIXED,    L::Strndup),
        known(kw::MALLOC,            VoidPtr,      &[SizeT],                                   FIXED,    L::Malloc),
        known(kw::CALLOC,            VoidPtr,      &[SizeT, SizeT],                            FIXED,    L::Calloc),
        known(kw::REALLOC,           VoidPtr,      &[VoidPtr, SizeT],                          FIXED,    L::Realloc),
        //    name               returns           parameters                                   `...`
        plain(kw::CBRT,             Double,            &[Double],                FIXED),
        plain(kw::CBRTF,            Float,             &[Float],                 FIXED),
        plain(kw::CBRTL,            LongDouble,        &[LongDouble],            FIXED),
        plain(kw::SIN,              Double,            &[Double],                FIXED),
        plain(kw::SINF,             Float,             &[Float],                 FIXED),
        plain(kw::SINL,             LongDouble,        &[LongDouble],            FIXED),
        plain(kw::COS,              Double,            &[Double],                FIXED),
        plain(kw::COSF,             Float,             &[Float],                 FIXED),
        plain(kw::COSL,             LongDouble,        &[LongDouble],            FIXED),
        plain(kw::TAN,              Double,            &[Double],                FIXED),
        plain(kw::TANF,             Float,             &[Float],                 FIXED),
        plain(kw::TANL,             LongDouble,        &[LongDouble],            FIXED),
        plain(kw::ASIN,             Double,            &[Double],                FIXED),
        plain(kw::ASINF,            Float,             &[Float],                 FIXED),
        plain(kw::ASINL,            LongDouble,        &[LongDouble],            FIXED),
        plain(kw::ACOS,             Double,            &[Double],                FIXED),
        plain(kw::ACOSF,            Float,             &[Float],                 FIXED),
        plain(kw::ACOSL,            LongDouble,        &[LongDouble],            FIXED),
        plain(kw::ATAN,             Double,            &[Double],                FIXED),
        plain(kw::ATANF,            Float,             &[Float],                 FIXED),
        plain(kw::ATANL,            LongDouble,        &[LongDouble],            FIXED),
        plain(kw::SINH,             Double,            &[Double],                FIXED),
        plain(kw::SINHF,            Float,             &[Float],                 FIXED),
        plain(kw::SINHL,            LongDouble,        &[LongDouble],            FIXED),
        plain(kw::COSH,             Double,            &[Double],                FIXED),
        plain(kw::COSHF,            Float,             &[Float],                 FIXED),
        plain(kw::COSHL,            LongDouble,        &[LongDouble],            FIXED),
        plain(kw::TANH,             Double,            &[Double],                FIXED),
        plain(kw::TANHF,            Float,             &[Float],                 FIXED),
        plain(kw::TANHL,            LongDouble,        &[LongDouble],            FIXED),
        plain(kw::ASINH,            Double,            &[Double],                FIXED),
        plain(kw::ASINHF,           Float,             &[Float],                 FIXED),
        plain(kw::ASINHL,           LongDouble,        &[LongDouble],            FIXED),
        plain(kw::ACOSH,            Double,            &[Double],                FIXED),
        plain(kw::ACOSHF,           Float,             &[Float],                 FIXED),
        plain(kw::ACOSHL,           LongDouble,        &[LongDouble],            FIXED),
        plain(kw::ATANH,            Double,            &[Double],                FIXED),
        plain(kw::ATANHF,           Float,             &[Float],                 FIXED),
        plain(kw::ATANHL,           LongDouble,        &[LongDouble],            FIXED),
        plain(kw::EXP,              Double,            &[Double],                FIXED),
        plain(kw::EXPF,             Float,             &[Float],                 FIXED),
        plain(kw::EXPL,             LongDouble,        &[LongDouble],            FIXED),
        plain(kw::EXP2,             Double,            &[Double],                FIXED),
        plain(kw::EXP2F,            Float,             &[Float],                 FIXED),
        plain(kw::EXP2L,            LongDouble,        &[LongDouble],            FIXED),
        plain(kw::EXPM1,            Double,            &[Double],                FIXED),
        plain(kw::EXPM1F,           Float,             &[Float],                 FIXED),
        plain(kw::EXPM1L,           LongDouble,        &[LongDouble],            FIXED),
        plain(kw::LOG,              Double,            &[Double],                FIXED),
        plain(kw::LOGF,             Float,             &[Float],                 FIXED),
        plain(kw::LOGL,             LongDouble,        &[LongDouble],            FIXED),
        plain(kw::LOG2,             Double,            &[Double],                FIXED),
        plain(kw::LOG2F,            Float,             &[Float],                 FIXED),
        plain(kw::LOG2L,            LongDouble,        &[LongDouble],            FIXED),
        plain(kw::LOG10,            Double,            &[Double],                FIXED),
        plain(kw::LOG10F,           Float,             &[Float],                 FIXED),
        plain(kw::LOG10L,           LongDouble,        &[LongDouble],            FIXED),
        plain(kw::LOG1P,            Double,            &[Double],                FIXED),
        plain(kw::LOG1PF,           Float,             &[Float],                 FIXED),
        plain(kw::LOG1PL,           LongDouble,        &[LongDouble],            FIXED),
        plain(kw::LOGB,             Double,            &[Double],                FIXED),
        plain(kw::ILOGB,            Int,               &[Double],                FIXED),
        plain(kw::ILOGBF,           Int,               &[Float],                 FIXED),
        plain(kw::ILOGBL,           Int,               &[LongDouble],            FIXED),
        plain(kw::LOGBF,            Float,             &[Float],                 FIXED),
        plain(kw::LOGBL,            LongDouble,        &[LongDouble],            FIXED),
        plain(kw::TGAMMA,           Double,            &[Double],                FIXED),
        plain(kw::TGAMMAF,          Float,             &[Float],                 FIXED),
        plain(kw::TGAMMAL,          LongDouble,        &[LongDouble],            FIXED),
        plain(kw::LGAMMA,           Double,            &[Double],                FIXED),
        plain(kw::LGAMMAF,          Float,             &[Float],                 FIXED),
        plain(kw::LGAMMAL,          LongDouble,        &[LongDouble],            FIXED),
        plain(kw::ERF,              Double,            &[Double],                FIXED),
        plain(kw::ERFF,             Float,             &[Float],                 FIXED),
        plain(kw::ERFL,             LongDouble,        &[LongDouble],            FIXED),
        plain(kw::ERFC,             Double,            &[Double],                FIXED),
        plain(kw::ERFCF,            Float,             &[Float],                 FIXED),
        plain(kw::ERFCL,            LongDouble,        &[LongDouble],            FIXED),
        plain(kw::CEILL,            LongDouble,        &[LongDouble],            FIXED),
        plain(kw::FLOORL,           LongDouble,        &[LongDouble],            FIXED),
        plain(kw::TRUNCL,           LongDouble,        &[LongDouble],            FIXED),
        plain(kw::ROUNDL,           LongDouble,        &[LongDouble],            FIXED),
        plain(kw::RINTL,            LongDouble,        &[LongDouble],            FIXED),
        plain(kw::NEARBYINTL,       LongDouble,        &[LongDouble],            FIXED),
        plain(kw::POW,              Double,            &[Double, Double],        FIXED),
        plain(kw::POWF,             Float,             &[Float, Float],          FIXED),
        plain(kw::POWL,             LongDouble,        &[LongDouble, LongDouble], FIXED),
        plain(kw::CPOW,             ComplexDouble,     &[ComplexDouble, ComplexDouble], FIXED),
        plain(kw::CPOWF,            ComplexFloat,      &[ComplexFloat, ComplexFloat], FIXED),
        plain(kw::CPOWL,            ComplexLongDouble, &[ComplexLongDouble, ComplexLongDouble], FIXED),
        plain(kw::FMOD,             Double,            &[Double, Double],        FIXED),
        plain(kw::FMODF,            Float,             &[Float, Float],          FIXED),
        plain(kw::FMODL,            LongDouble,        &[LongDouble, LongDouble], FIXED),
        plain(kw::ATAN2,            Double,            &[Double, Double],        FIXED),
        plain(kw::ATAN2F,           Float,             &[Float, Float],          FIXED),
        plain(kw::ATAN2L,           LongDouble,        &[LongDouble, LongDouble], FIXED),
        plain(kw::HYPOT,            Double,            &[Double, Double],        FIXED),
        plain(kw::HYPOTF,           Float,             &[Float, Float],          FIXED),
        plain(kw::HYPOTL,           LongDouble,        &[LongDouble, LongDouble], FIXED),
        plain(kw::FDIM,             Double,            &[Double, Double],        FIXED),
        plain(kw::FDIMF,            Float,             &[Float, Float],          FIXED),
        plain(kw::FDIML,            LongDouble,        &[LongDouble, LongDouble], FIXED),
        plain(kw::REMAINDER,        Double,            &[Double, Double],        FIXED),
        plain(kw::REMAINDERF,       Float,             &[Float, Float],          FIXED),
        plain(kw::REMAINDERL,       LongDouble,        &[LongDouble, LongDouble], FIXED),
        plain(kw::NEXTAFTER,        Double,            &[Double, Double],        FIXED),
        plain(kw::NEXTAFTERF,       Float,             &[Float, Float],          FIXED),
        plain(kw::NEXTAFTERL,       LongDouble,        &[LongDouble, LongDouble], FIXED),
        plain(kw::FMAXL,            LongDouble,        &[LongDouble, LongDouble], FIXED),
        plain(kw::FMINL,            LongDouble,        &[LongDouble, LongDouble], FIXED),
        plain(kw::FMAL,             LongDouble,        &[LongDouble, LongDouble, LongDouble], FIXED),
        plain(kw::MODF,             Double,            &[Double, DoublePtr],     FIXED),
        plain(kw::MODFF,            Float,             &[Float, FloatPtr],       FIXED),
        plain(kw::MODFL,            LongDouble,        &[LongDouble, LongDoublePtr], FIXED),
        plain(kw::FREXP,            Double,            &[Double, IntPtr],        FIXED),
        plain(kw::FREXPF,           Float,             &[Float, IntPtr],         FIXED),
        plain(kw::FREXPL,           LongDouble,        &[LongDouble, IntPtr],    FIXED),
        plain(kw::LDEXP,            Double,            &[Double, Int],           FIXED),
        plain(kw::LDEXPF,           Float,             &[Float, Int],            FIXED),
        plain(kw::LDEXPL,           LongDouble,        &[LongDouble, Int],       FIXED),
        plain(kw::NAN,              Double,            &[ConstCharPtr],          FIXED),
        plain(kw::NANF,             Float,             &[ConstCharPtr],          FIXED),
        plain(kw::NANL,             LongDouble,        &[ConstCharPtr],          FIXED),
        plain(kw::NANF16,           Float16,           &[ConstCharPtr],          FIXED),
        plain(kw::NANF32,           Float32,           &[ConstCharPtr],          FIXED),
        plain(kw::NANF64,           Float64,           &[ConstCharPtr],          FIXED),
        plain(kw::NANF32X,          Float32x,          &[ConstCharPtr],          FIXED),
        plain(kw::NANF64X,          Float64x,          &[ConstCharPtr],          FIXED),
        plain(kw::NANF128,          Float128,          &[ConstCharPtr],          FIXED),
        plain(kw::SQRTF128,         Float128,          &[Float128],              FIXED),
        plain(kw::FMAF128,          Float128,          &[Float128, Float128, Float128], FIXED),
        // roundeven, lrint, lround, scalbn in every type, and the _FloatN
        // forms of the libm functions glibc's sources name: computed in
        // place as their standard-typed siblings are, or called.
        entry(kw::ROUNDEVEN, kw::BUILTIN_ROUNDEVEN, Double, &[Double], F::RoundToIntegral(R::RoundEven)),
        entry(kw::ROUNDEVENF, kw::BUILTIN_ROUNDEVENF, Float, &[Float], F::RoundToIntegral(R::RoundEven)),
        plain(kw::ROUNDEVENL, LongDouble, &[LongDouble], FIXED),
        entry(kw::ROUNDEVENF32, kw::BUILTIN_ROUNDEVENF32, Float32, &[Float32], F::RoundToIntegral(R::RoundEven)),
        entry(kw::ROUNDEVENF64, kw::BUILTIN_ROUNDEVENF64, Float64, &[Float64], F::RoundToIntegral(R::RoundEven)),
        entry(kw::ROUNDEVENF32X, kw::BUILTIN_ROUNDEVENF32X, Float32x, &[Float32x], F::RoundToIntegral(R::RoundEven)),
        plain(kw::ROUNDEVENF64X, Float64x, &[Float64x], FIXED),
        plain(kw::ROUNDEVENF128, Float128, &[Float128], FIXED),
        entry(kw::LRINT, kw::BUILTIN_LRINT, Long, &[Double], F::RoundToInteger(I::Rint)),
        entry(kw::LRINTF, kw::BUILTIN_LRINTF, Long, &[Float], F::RoundToInteger(I::Rint)),
        plain(kw::LRINTL, Long, &[LongDouble], FIXED),
        plain(kw::LRINTF32, Long, &[Float32], FIXED),
        plain(kw::LRINTF64, Long, &[Float64], FIXED),
        plain(kw::LRINTF32X, Long, &[Float32x], FIXED),
        plain(kw::LRINTF64X, Long, &[Float64x], FIXED),
        plain(kw::LRINTF128, Long, &[Float128], FIXED),
        entry(kw::LLRINT, kw::BUILTIN_LLRINT, LongLong, &[Double], F::RoundToInteger(I::Rint)),
        entry(kw::LLRINTF, kw::BUILTIN_LLRINTF, LongLong, &[Float], F::RoundToInteger(I::Rint)),
        plain(kw::LLRINTL, LongLong, &[LongDouble], FIXED),
        plain(kw::LLRINTF32, LongLong, &[Float32], FIXED),
        plain(kw::LLRINTF64, LongLong, &[Float64], FIXED),
        plain(kw::LLRINTF32X, LongLong, &[Float32x], FIXED),
        plain(kw::LLRINTF64X, LongLong, &[Float64x], FIXED),
        plain(kw::LLRINTF128, LongLong, &[Float128], FIXED),
        entry(kw::LROUND, kw::BUILTIN_LROUND, Long, &[Double], F::RoundToInteger(I::Round)),
        entry(kw::LROUNDF, kw::BUILTIN_LROUNDF, Long, &[Float], F::RoundToInteger(I::Round)),
        plain(kw::LROUNDL, Long, &[LongDouble], FIXED),
        plain(kw::LROUNDF32, Long, &[Float32], FIXED),
        plain(kw::LROUNDF64, Long, &[Float64], FIXED),
        plain(kw::LROUNDF32X, Long, &[Float32x], FIXED),
        plain(kw::LROUNDF64X, Long, &[Float64x], FIXED),
        plain(kw::LROUNDF128, Long, &[Float128], FIXED),
        entry(kw::LLROUND, kw::BUILTIN_LLROUND, LongLong, &[Double], F::RoundToInteger(I::Round)),
        entry(kw::LLROUNDF, kw::BUILTIN_LLROUNDF, LongLong, &[Float], F::RoundToInteger(I::Round)),
        plain(kw::LLROUNDL, LongLong, &[LongDouble], FIXED),
        plain(kw::LLROUNDF32, LongLong, &[Float32], FIXED),
        plain(kw::LLROUNDF64, LongLong, &[Float64], FIXED),
        plain(kw::LLROUNDF32X, LongLong, &[Float32x], FIXED),
        plain(kw::LLROUNDF64X, LongLong, &[Float64x], FIXED),
        plain(kw::LLROUNDF128, LongLong, &[Float128], FIXED),
        plain(kw::SCALBN, Double, &[Double, Int], FIXED),
        plain(kw::SCALBNF, Float, &[Float, Int], FIXED),
        plain(kw::SCALBNL, LongDouble, &[LongDouble, Int], FIXED),
        plain(kw::SCALBNF32, Float32, &[Float32, Int], FIXED),
        plain(kw::SCALBNF64, Float64, &[Float64, Int], FIXED),
        plain(kw::SCALBNF32X, Float32x, &[Float32x, Int], FIXED),
        plain(kw::SCALBNF64X, Float64x, &[Float64x, Int], FIXED),
        plain(kw::SCALBNF128, Float128, &[Float128, Int], FIXED),
        plain(kw::SCALBLN, Double, &[Double, Long], FIXED),
        plain(kw::SCALBLNF, Float, &[Float, Long], FIXED),
        plain(kw::SCALBLNL, LongDouble, &[LongDouble, Long], FIXED),
        plain(kw::SCALBLNF32, Float32, &[Float32, Long], FIXED),
        plain(kw::SCALBLNF64, Float64, &[Float64, Long], FIXED),
        plain(kw::SCALBLNF32X, Float32x, &[Float32x, Long], FIXED),
        plain(kw::SCALBLNF64X, Float64x, &[Float64x, Long], FIXED),
        plain(kw::SCALBLNF128, Float128, &[Float128, Long], FIXED),
        entry(kw::ROUNDF32, kw::BUILTIN_ROUNDF32, Float32, &[Float32], F::RoundToIntegral(R::Round)),
        entry(kw::ROUNDF64, kw::BUILTIN_ROUNDF64, Float64, &[Float64], F::RoundToIntegral(R::Round)),
        entry(kw::ROUNDF32X, kw::BUILTIN_ROUNDF32X, Float32x, &[Float32x], F::RoundToIntegral(R::Round)),
        plain(kw::ROUNDF64X, Float64x, &[Float64x], FIXED),
        plain(kw::ROUNDF128, Float128, &[Float128], FIXED),
        entry(kw::RINTF32, kw::BUILTIN_RINTF32, Float32, &[Float32], F::RoundToIntegral(R::Rint)),
        entry(kw::RINTF64, kw::BUILTIN_RINTF64, Float64, &[Float64], F::RoundToIntegral(R::Rint)),
        entry(kw::RINTF32X, kw::BUILTIN_RINTF32X, Float32x, &[Float32x], F::RoundToIntegral(R::Rint)),
        plain(kw::RINTF64X, Float64x, &[Float64x], FIXED),
        plain(kw::RINTF128, Float128, &[Float128], FIXED),
        entry(kw::NEARBYINTF32, kw::BUILTIN_NEARBYINTF32, Float32, &[Float32], F::RoundToIntegral(R::NearbyInt)),
        entry(kw::NEARBYINTF64, kw::BUILTIN_NEARBYINTF64, Float64, &[Float64], F::RoundToIntegral(R::NearbyInt)),
        entry(kw::NEARBYINTF32X, kw::BUILTIN_NEARBYINTF32X, Float32x, &[Float32x], F::RoundToIntegral(R::NearbyInt)),
        plain(kw::NEARBYINTF64X, Float64x, &[Float64x], FIXED),
        plain(kw::NEARBYINTF128, Float128, &[Float128], FIXED),
        entry(kw::TRUNCF32, kw::BUILTIN_TRUNCF32, Float32, &[Float32], F::RoundToIntegral(R::Trunc)),
        entry(kw::TRUNCF64, kw::BUILTIN_TRUNCF64, Float64, &[Float64], F::RoundToIntegral(R::Trunc)),
        entry(kw::TRUNCF32X, kw::BUILTIN_TRUNCF32X, Float32x, &[Float32x], F::RoundToIntegral(R::Trunc)),
        plain(kw::TRUNCF64X, Float64x, &[Float64x], FIXED),
        plain(kw::TRUNCF128, Float128, &[Float128], FIXED),
        entry(kw::FLOORF32, kw::BUILTIN_FLOORF32, Float32, &[Float32], F::RoundToIntegral(R::Floor)),
        entry(kw::FLOORF64, kw::BUILTIN_FLOORF64, Float64, &[Float64], F::RoundToIntegral(R::Floor)),
        entry(kw::FLOORF32X, kw::BUILTIN_FLOORF32X, Float32x, &[Float32x], F::RoundToIntegral(R::Floor)),
        plain(kw::FLOORF64X, Float64x, &[Float64x], FIXED),
        plain(kw::FLOORF128, Float128, &[Float128], FIXED),
        entry(kw::CEILF32, kw::BUILTIN_CEILF32, Float32, &[Float32], F::RoundToIntegral(R::Ceil)),
        entry(kw::CEILF64, kw::BUILTIN_CEILF64, Float64, &[Float64], F::RoundToIntegral(R::Ceil)),
        entry(kw::CEILF32X, kw::BUILTIN_CEILF32X, Float32x, &[Float32x], F::RoundToIntegral(R::Ceil)),
        plain(kw::CEILF64X, Float64x, &[Float64x], FIXED),
        plain(kw::CEILF128, Float128, &[Float128], FIXED),
        plain(kw::LOGBF32, Float32, &[Float32], FIXED),
        plain(kw::LOGBF64, Float64, &[Float64], FIXED),
        plain(kw::LOGBF32X, Float32x, &[Float32x], FIXED),
        plain(kw::LOGBF64X, Float64x, &[Float64x], FIXED),
        plain(kw::LOGBF128, Float128, &[Float128], FIXED),
        entry(kw::SQRTF32, kw::BUILTIN_SQRTF32, Float32, &[Float32], SQRT),
        entry(kw::SQRTF64, kw::BUILTIN_SQRTF64, Float64, &[Float64], SQRT),
        entry(kw::SQRTF32X, kw::BUILTIN_SQRTF32X, Float32x, &[Float32x], SQRT),
        entry(kw::SQRTF64X, kw::BUILTIN_SQRTF64X, Float64x, &[Float64x], SQRT),
        plain(kw::CBRTF32, Float32, &[Float32], FIXED),
        plain(kw::CBRTF64, Float64, &[Float64], FIXED),
        plain(kw::CBRTF32X, Float32x, &[Float32x], FIXED),
        plain(kw::CBRTF64X, Float64x, &[Float64x], FIXED),
        plain(kw::CBRTF128, Float128, &[Float128], FIXED),
        entry(kw::FMINF32, kw::BUILTIN_FMINF32, Float32, &[Float32, Float32], F::FMin),
        entry(kw::FMINF64, kw::BUILTIN_FMINF64, Float64, &[Float64, Float64], F::FMin),
        entry(kw::FMINF32X, kw::BUILTIN_FMINF32X, Float32x, &[Float32x, Float32x], F::FMin),
        plain(kw::FMINF64X, Float64x, &[Float64x, Float64x], FIXED),
        plain(kw::FMINF128, Float128, &[Float128, Float128], FIXED),
        entry(kw::FMAXF32, kw::BUILTIN_FMAXF32, Float32, &[Float32, Float32], F::FMax),
        entry(kw::FMAXF64, kw::BUILTIN_FMAXF64, Float64, &[Float64, Float64], F::FMax),
        entry(kw::FMAXF32X, kw::BUILTIN_FMAXF32X, Float32x, &[Float32x, Float32x], F::FMax),
        plain(kw::FMAXF64X, Float64x, &[Float64x, Float64x], FIXED),
        plain(kw::FMAXF128, Float128, &[Float128, Float128], FIXED),
        entry(kw::FMAF32, kw::BUILTIN_FMAF32, Float32, &[Float32, Float32, Float32], F::Fma),
        entry(kw::FMAF64, kw::BUILTIN_FMAF64, Float64, &[Float64, Float64, Float64], F::Fma),
        entry(kw::FMAF32X, kw::BUILTIN_FMAF32X, Float32x, &[Float32x, Float32x, Float32x], F::Fma),
        plain(kw::FMAF64X, Float64x, &[Float64x, Float64x, Float64x], FIXED),
        plain(kw::ILOGBF32, Int, &[Float32], FIXED),
        plain(kw::ILOGBF64, Int, &[Float64], FIXED),
        plain(kw::ILOGBF32X, Int, &[Float32x], FIXED),
        plain(kw::ILOGBF64X, Int, &[Float64x], FIXED),
        plain(kw::ILOGBF128, Int, &[Float128], FIXED),
        plain(kw::LDEXPF32, Float32, &[Float32, Int], FIXED),
        plain(kw::LDEXPF64, Float64, &[Float64, Int], FIXED),
        plain(kw::LDEXPF32X, Float32x, &[Float32x, Int], FIXED),
        plain(kw::LDEXPF64X, Float64x, &[Float64x, Int], FIXED),
        plain(kw::LDEXPF128, Float128, &[Float128, Int], FIXED),
        plain(kw::FREXPF32, Float32, &[Float32, IntPtr], FIXED),
        plain(kw::FREXPF64, Float64, &[Float64, IntPtr], FIXED),
        plain(kw::FREXPF32X, Float32x, &[Float32x, IntPtr], FIXED),
        plain(kw::FREXPF64X, Float64x, &[Float64x, IntPtr], FIXED),
        plain(kw::FREXPF128, Float128, &[Float128, IntPtr], FIXED),
        plain(kw::MODFF32, Float32, &[Float32, Float32Ptr], FIXED),
        plain(kw::MODFF64, Float64, &[Float64, Float64Ptr], FIXED),
        plain(kw::MODFF32X, Float32x, &[Float32x, Float32xPtr], FIXED),
        plain(kw::MODFF64X, Float64x, &[Float64x, Float64xPtr], FIXED),
        plain(kw::MODFF128, Float128, &[Float128, Float128Ptr], FIXED),
        plain(kw::NEXTAFTERF32, Float32, &[Float32, Float32], FIXED),
        plain(kw::NEXTAFTERF64, Float64, &[Float64, Float64], FIXED),
        plain(kw::NEXTAFTERF32X, Float32x, &[Float32x, Float32x], FIXED),
        plain(kw::NEXTAFTERF64X, Float64x, &[Float64x, Float64x], FIXED),
        plain(kw::NEXTAFTERF128, Float128, &[Float128, Float128], FIXED),
        plain(kw::FDIMF32, Float32, &[Float32, Float32], FIXED),
        plain(kw::FDIMF64, Float64, &[Float64, Float64], FIXED),
        plain(kw::FDIMF32X, Float32x, &[Float32x, Float32x], FIXED),
        plain(kw::FDIMF64X, Float64x, &[Float64x, Float64x], FIXED),
        plain(kw::FDIMF128, Float128, &[Float128, Float128], FIXED),
        plain(kw::HYPOTF32, Float32, &[Float32, Float32], FIXED),
        plain(kw::HYPOTF64, Float64, &[Float64, Float64], FIXED),
        plain(kw::HYPOTF32X, Float32x, &[Float32x, Float32x], FIXED),
        plain(kw::HYPOTF64X, Float64x, &[Float64x, Float64x], FIXED),
        plain(kw::HYPOTF128, Float128, &[Float128, Float128], FIXED),
        //    name               returns      parameters                                            `...`     calls
        known(kw::MEMCPY_CHK,    VoidPtr,     &[VoidPtr, ConstVoidPtr, SizeT, SizeT],               FIXED,    L::MemcpyChk),
        known(kw::MEMMOVE_CHK,   VoidPtr,     &[VoidPtr, ConstVoidPtr, SizeT, SizeT],               FIXED,    L::MemmoveChk),
        known(kw::MEMPCPY_CHK,   VoidPtr,     &[VoidPtr, ConstVoidPtr, SizeT, SizeT],               FIXED,    L::MempcpyChk),
        known(kw::MEMSET_CHK,    VoidPtr,     &[VoidPtr, Int, SizeT, SizeT],                        FIXED,    L::MemsetChk),
        known(kw::STRCPY_CHK,    CharPtr,     &[CharPtr, ConstCharPtr, SizeT],                      FIXED,    L::StrcpyChk),
        known(kw::STPCPY_CHK,    CharPtr,     &[CharPtr, ConstCharPtr, SizeT],                      FIXED,    L::StpcpyChk),
        known(kw::STRCAT_CHK,    CharPtr,     &[CharPtr, ConstCharPtr, SizeT],                      FIXED,    L::StrcatChk),
        known(kw::STRNCPY_CHK,   CharPtr,     &[CharPtr, ConstCharPtr, SizeT, SizeT],               FIXED,    L::StrncpyChk),
        known(kw::STPNCPY_CHK,   CharPtr,     &[CharPtr, ConstCharPtr, SizeT, SizeT],               FIXED,    L::StpncpyChk),
        known(kw::STRNCAT_CHK,   CharPtr,     &[CharPtr, ConstCharPtr, SizeT, SizeT],               FIXED,    L::StrncatChk),
        known(kw::SPRINTF_CHK,   Int,         &[CharPtr, Int, SizeT, ConstCharPtr],                 VARIADIC, L::SprintfChk),
        known(kw::SNPRINTF_CHK,  Int,         &[CharPtr, SizeT, Int, SizeT, ConstCharPtr],          VARIADIC, L::SnprintfChk),
        known(kw::VSPRINTF_CHK,  Int,         &[CharPtr, Int, SizeT, ConstCharPtr, VaList],         FIXED,    L::VsprintfChk),
        known(kw::VSNPRINTF_CHK, Int,         &[CharPtr, SizeT, Int, SizeT, ConstCharPtr, VaList],  FIXED,    L::VsnprintfChk),
        //    name               returns           parameters                                   `...`
        plain(kw::MEMCCPY_CHK,      VoidPtr,           &[VoidPtr, ConstVoidPtr, Int, SizeT, SizeT], FIXED),
        plain(kw::STRLCPY_CHK,      SizeT,             &[CharPtr, ConstCharPtr, SizeT, SizeT], FIXED),
        plain(kw::STRLCAT_CHK,      SizeT,             &[CharPtr, ConstCharPtr, SizeT, SizeT], FIXED),
        plain(kw::SNPRINTF,         Int,               &[CharPtr, SizeT, ConstCharPtr], VARIADIC),
        plain(kw::BCMP,             Int,               &[ConstVoidPtr, ConstVoidPtr, SizeT], FIXED),
        plain(kw::BZERO,            Void,              &[VoidPtr, SizeT],        FIXED),
        plain(kw::STPNCPY,          CharPtr,           &[CharPtr, ConstCharPtr, SizeT], FIXED),
        plain(kw::STRCASECMP,       Int,               &[ConstCharPtr, ConstCharPtr], FIXED),
        plain(kw::STRNCASECMP,      Int,               &[ConstCharPtr, ConstCharPtr, SizeT], FIXED),
        plain(kw::STRSPN,           SizeT,             &[ConstCharPtr, ConstCharPtr], FIXED),
        plain(kw::ABORT,            Void,              &[],                      FIXED),
        plain(kw::EXIT,             Void,              &[Int],                   FIXED),
        plain(kw::FREE,             Void,              &[VoidPtr],               FIXED),
        plain(kw::ALLOCA,           VoidPtr,           &[SizeT],                 FIXED),
    ]
};

impl LibFn {
    /// The type the function returns: what a call an optimizer pass makes
    /// to it answers.
    pub fn return_type(self, t: &TypeTable) -> TypeId {
        self.row().return_type(t)
    }

    /// How many parameters the prototype names, before any `...`.
    #[cfg(test)]
    pub fn param_count(self) -> usize {
        self.row().params.len()
    }

    /// The function's row in the library-builtin table.
    fn row(self) -> &'static LibraryBuiltin {
        LIBRARY_BUILTINS
            .iter()
            .find(|lb| lb.called() == Some(self))
            .expect("every LibFn a program can call has a row")
    }
}

impl LibraryBuiltin {
    /// The library builtin `name_id` spells, and which spelling it is.
    ///
    /// Asked of every identifier an expression starts with, so it is a
    /// table index rather than a search: every spelling is a keyword, and a
    /// keyword's id is below [`kw::KEYWORD_COUNT`].
    fn lookup(name_id: StringId) -> Option<(&'static LibraryBuiltin, Spelling)> {
        static INDEX: std::sync::OnceLock<Vec<Option<(u16, Spelling)>>> =
            std::sync::OnceLock::new();
        let index = INDEX.get_or_init(|| {
            let mut index = vec![None; kw::KEYWORD_COUNT + 1];
            for (row, lb) in LIBRARY_BUILTINS.iter().enumerate() {
                let row = u16::try_from(row).expect("the table fits a u16");
                index[lb.bare.0 as usize] = Some((row, Spelling::Bare));
                if let Some(reserved) = lb.reserved {
                    index[reserved.0 as usize] = Some((row, Spelling::Reserved));
                }
            }
            index
        });
        let (row, spelling) = (*index.get(name_id.0 as usize)?)?;
        Some((&LIBRARY_BUILTINS[usize::from(row)], spelling))
    }

    /// The library builtin whose bare name is `name_id`.
    pub(super) fn by_bare_name(name_id: StringId) -> Option<&'static LibraryBuiltin> {
        Self::lookup(name_id)
            .filter(|&(_, spelling)| spelling == Spelling::Bare)
            .map(|(lb, _)| lb)
    }

    /// The library function a call to `name_id` calls, when the table knows
    /// it as one the optimizer may fold -- whether or not the name still
    /// means it where it is called, which `builtin_is_shadowed` decides.
    pub(super) fn known_call(name_id: StringId) -> Option<LibFn> {
        Self::by_bare_name(name_id)?.called()
    }

    /// The type the function returns.
    pub(super) fn return_type(&self, t: &TypeTable) -> TypeId {
        self.ret.id(t)
    }

    /// The library function this row calls, if it is called rather than
    /// computed in place.
    pub(super) fn called(&self) -> Option<LibFn> {
        match self.eval {
            Evaluation::Call(f) => Some(f),
            Evaluation::InPlace(_) | Evaluation::Plain => None,
        }
    }

    /// Whether a call to this function by its bare name reaches the
    /// program's own definition instead ([`InlineLibraryFn::is_displaced`]).
    /// A called function never is: a program that defines `strlen` or
    /// `__printf_chk` has defined a name reserved to the library (C17
    /// 7.1.3p2), and gcc folds a call to it regardless -- gcc.c-torture's
    /// `printf-chk-1` counts on it.
    pub(super) fn is_displaced(&self, defined: &std::collections::HashSet<StringId>) -> bool {
        match self.eval {
            Evaluation::InPlace(f) => f.is_displaced(self.bare, defined),
            Evaluation::Call(_) | Evaluation::Plain => false,
        }
    }

    /// The `float` function this `double` one narrows to for a `float`
    /// argument ([`InlineLibraryFn::narrows_exactly`]): `floorf` for
    /// `floor`. The condition is on the argument's type, not the result's --
    /// `double q(float a) { return floor(a); }` narrows too, because the
    /// narrowing happens before the widening.
    fn float_form(&self) -> Option<&'static LibraryBuiltin> {
        let Evaluation::InPlace(func) = self.eval else {
            return None;
        };
        if !func.narrows_exactly() || self.ret != ProtoType::Double {
            return None;
        }
        LIBRARY_BUILTINS
            .iter()
            .find(|lb| lb.eval == self.eval && lb.ret == ProtoType::Float)
    }
}

impl Parser<'_> {
    /// Whether the function type `typ` declared for `lb`'s bare name is
    /// compatible with the library prototype.
    ///
    /// gcc's rule: a declaration with an incompatible type ("conflicting types
    /// for built-in function") makes the name an ordinary function, while the
    /// compatible one `<stdlib.h>`, `<math.h>` or `<string.h>` writes keeps
    /// the builtin. An unprototyped declaration says nothing about the
    /// parameters, so only its return type is compared; a prototype must have
    /// exactly the library's parameters, whose qualifiers do not count (C17
    /// 6.7.6.3p15 -- which `types_compatible` already ignores at the top
    /// level, so a `restrict` is no obstacle), and a `...` exactly where the
    /// library has one.
    pub(super) fn library_prototype_matches(&self, lb: &LibraryBuiltin, typ: TypeId) -> bool {
        let Some(decl) = self.types.fn_type(typ) else {
            return false;
        };
        let ret_ok = lb.ret.accepts(decl.ret, self.types);
        let params_ok = match &decl.params {
            None => true,
            Some(params) => {
                decl.variadic == lb.variadic
                    && params.len() == lb.params.len()
                    && params
                        .iter()
                        .zip(lb.params)
                        .all(|(&p, want)| want.accepts(p, self.types))
            }
        };
        ret_ok && params_ok
    }

    /// The function type `lb`'s prototype spells.
    fn library_function_type(&mut self, lb: &LibraryBuiltin) -> TypeId {
        self.builtin_prototype(lb.ret, lb.params, lb.variadic)
    }

    /// Declare the library function `lb` with its own prototype, for a call
    /// spelled `__builtin_X` where nothing in scope declares `X`. gcc knows
    /// these intrinsically, and the declaration is the table's rather than a
    /// guess.
    pub(super) fn declare_known_library_function(
        &mut self,
        lb: &LibraryBuiltin,
    ) -> Option<SymbolId> {
        let func_type = self.library_function_type(lb);
        self.declare_library_function_id(lb.bare, func_type)
    }

    /// The library function a call through `callee` calls, when `callee`
    /// names one the table knows and the name still means it there.
    ///
    /// Only a function designator by name: `(&strlen)(s)` and a call through
    /// a pointer are calls to whatever the pointer holds. A declaration with
    /// the wrong prototype, a variable of that name, and `-fno-builtin`
    /// each leave the name the program's (`builtin_is_shadowed`); a
    /// definition does not.
    pub(super) fn known_callee(&self, callee: &Expr) -> Option<LibFn> {
        let ExprKind::Ident(symbol) = callee.kind else {
            return None;
        };
        let name = self.symbols.get(symbol).name;
        let func = LibraryBuiltin::known_call(name)?;
        (self.types.kind(self.symbols.get(symbol).typ) == TypeKind::Function
            && !self.builtin_is_shadowed(name))
        .then_some(func)
    }

    /// `call` itself, or 0 when it is a `strncmp` or `memcmp` of the constant
    /// length 0.
    ///
    /// gcc answers that as it parses, so at every level, and a library's
    /// own `strncmp` may not: gcc.c-torture's returns the difference of two
    /// bytes it never read. The pointer arguments are still evaluated, for
    /// whatever they do, and nothing is read through them. This is the one
    /// fold of a known call made here rather than in `ir::libcall_fold`,
    /// because it is the one gcc makes at `-O0`.
    pub(super) fn fold_zero_length_compare(&self, call: Expr) -> Expr {
        let zero_length = match &call.kind {
            ExprKind::Call {
                known: Some(LibFn::Strncmp | LibFn::Memcmp),
                args,
                ..
            } => args.len() == 3 && self.eval_const_expr(&args[2]) == Some(0),
            _ => false,
        };
        if !zero_length {
            return call;
        }
        let pos = call.pos;
        let ExprKind::Call { mut args, .. } = call.kind else {
            unreachable!("matched as a call above");
        };
        let int = self.types.int_id;
        args.push(Self::typed_expr(ExprKind::IntLit(0), int, pos));
        Self::typed_expr(ExprKind::Comma(args), int, pos)
    }

    /// `lb`'s parameter types.
    fn library_params(&self, lb: &LibraryBuiltin) -> Vec<TypeId> {
        lb.params.iter().map(|p| p.id(self.types)).collect()
    }

    /// A call to a library builtin, if `name_id` spells one and -- for a bare
    /// spelling -- is being called. `None` leaves the name to the rest of
    /// builtin dispatch and then to the ordinary identifier path, which is
    /// what makes `double (*p)(double) = fabs;` name the library function
    /// rather than report a missing `(`. A `__builtin_` spelling is not an
    /// object, so demanding the `(` is the right diagnostic for it.
    ///
    /// Whether a declaration has displaced a bare spelling was settled before
    /// this is reached (see `builtin_is_shadowed`).
    pub(super) fn parse_library_builtin_call(
        &mut self,
        name_id: StringId,
        pos: Position,
    ) -> Option<ParseResult<Expr>> {
        let (lb, spelling) = LibraryBuiltin::lookup(name_id)?;
        // A function that is called is parsed as the call it is.
        let Evaluation::InPlace(func) = lb.eval else {
            return None;
        };
        if spelling == Spelling::Bare && !self.is_special(b'(') {
            return None;
        }
        Some(self.parse_checked_library_call(lb, func, spelling, pos))
    }

    /// The argument list of a call to `lb`, checked as an ordinary call to a
    /// function of its prototype is checked, then lowered.
    fn parse_checked_library_call(
        &mut self,
        lb: &LibraryBuiltin,
        func: InlineLibraryFn,
        spelling: Spelling,
        pos: Position,
    ) -> ParseResult<Expr> {
        let BuiltinArgs { args, call_pos } = self.parse_builtin_call_args()?;
        let func_type = self.library_function_type(lb);
        let spelled = match spelling {
            Spelling::Bare => lb.bare,
            Spelling::Reserved => lb.reserved.unwrap_or(lb.bare),
        };
        let sound = self.check_call(Some(func_type), Some(spelled), &args, call_pos);
        if sound && args.len() == lb.params.len() {
            Ok(self.lower_library_call(lb, func, spelling, args, pos))
        } else {
            let ret = lb.ret.id(self.types);
            Ok(self.diagnosed_call(ret, pos))
        }
    }

    /// Evaluate a checked call to `lb` of `args`, one for each of its
    /// parameters, as the table says to -- and as the command line allows
    /// (see [`LibraryCallPolicy`]).
    fn lower_library_call(
        &mut self,
        lb: &LibraryBuiltin,
        func: InlineLibraryFn,
        spelling: Spelling,
        args: Vec<Expr>,
        pos: Position,
    ) -> Expr {
        let ret = lb.ret.id(self.types);
        let func = self.library_call_policy.applied_to(func);
        let in_place = self.library_call_policy.in_place(func, spelling);
        // Computed at `float` for a `float` argument, and the exact answer
        // widened back: the call is still a `double` (C17 6.5.2.2p5), and
        // still a call to the function the program named. One that is not
        // computed in place is that call, as gcc makes it. A float form is
        // the same function at another type.
        let (computed, narrowed) = match (lb.float_form(), args.as_slice()) {
            (Some(narrow), [arg]) if in_place && self.is_binary32(arg) => {
                let typ = narrow.ret.id(self.types);
                let name = narrow.bare;
                (narrow, Some(NarrowedLibraryCall { name, typ }))
            }
            _ => (lb, None),
        };
        let params = self.library_params(computed);
        let mut args: Vec<Expr> = args
            .into_iter()
            .zip(&params)
            .map(|(arg, &param)| self.convert_operand(arg, param))
            .collect();
        if let (InlineLibraryFn::Memory(_), Some(n)) = (func, args.last_mut()) {
            self.fold_constant_length(n);
        }
        let call = ExprKind::InlineLibraryCall {
            func,
            args,
            name: lb.bare,
            narrowed,
        };
        let call = Self::typed_expr(call, ret, pos);
        if in_place {
            return call;
        }
        // A call whose answer is a constant is that constant at every level,
        // as under gcc, so that it initializes a static object at `-O0` too.
        //
        // The constant itself, not merely the in-place form: at `-O0`
        // nothing folds that form afterwards, and a back end with no
        // instruction for the function lowers it to the library call --
        // x86-64 has none for `fmin`, `fmax` or `fma`. So `-O0` answered
        // whatever the platform's libm does and `-O2` answered the fold, and
        // `fmin(0.0, -0.0)` came out `+0` at one level and `-0` at the
        // other. `floor` and `fabs` hid this by becoming instructions.
        if let Some(v) = self.constant_call_value(&call) {
            return Self::typed_expr(ExprKind::FloatLit(v), ret, pos);
        }
        let ExprKind::InlineLibraryCall { args, .. } = call.kind else {
            unreachable!("built as an in-place call just above")
        };
        self.libm_call(lb.bare, ret, &params, args, pos)
    }

    /// The constant the in-place call `call` folds to, if it does: every
    /// argument is one, and the answer does not depend on anything at run
    /// time -- not a root's domain error, nor a `rint` of a value that is not
    /// already an integer, whose answer is the current rounding direction's.
    fn constant_call_value(&self, call: &Expr) -> Option<crate::float::FloatVal> {
        crate::constexpr::eval_float(self, ConstScope::StaticInitializer, call)
    }

    /// A block memory function's length, folded to a `size_t` literal when
    /// it is a constant, conversion and all, so that the IR receives the
    /// constant itself: at `-O0` nothing folds a conversion later, and
    /// `ir::memexpand` expands only a length it can see is one.
    fn fold_constant_length(&self, n: &mut Expr) {
        // The length runs under a policy the parser may not know yet.
        if let (Some(v), Some(typ)) = (crate::constexpr::eval(self, ConstScope::Observed, n), n.typ)
        {
            // The bits of a `size_t`, as an unsigned literal carries them.
            *n = Self::typed_expr(ExprKind::IntLit(v as i64), typ, n.pos);
        }
    }

    /// Whether `e` is a value in the IEEE single format.
    fn is_binary32(&self, e: &Expr) -> bool {
        e.typ
            .and_then(|t| self.types.fp_format(t))
            .is_some_and(|fmt| fmt == crate::float::FpFormat::Binary32)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parse::ast::LibFamily;

    /// Each entry declares as many parameters as its function consumes
    /// arguments: the call is checked against the one and lowered by the
    /// other.
    #[test]
    fn every_entry_takes_what_its_lowering_consumes() {
        for lb in LIBRARY_BUILTINS {
            if let Evaluation::InPlace(func) = lb.eval {
                assert_eq!(lb.params.len(), func.arity(), "{lb:?}");
                assert!(!lb.variadic, "{lb:?}");
            }
        }
    }

    /// Each spelling names one row: a second would never be found.
    #[test]
    fn every_spelling_has_one_row() {
        let mut seen = std::collections::HashSet::new();
        for lb in LIBRARY_BUILTINS {
            assert!(seen.insert(lb.bare), "{lb:?}");
            if let Some(reserved) = lb.reserved {
                assert!(seen.insert(reserved), "{lb:?}");
            }
        }
    }

    /// Every library function the optimizer knows: each one the table calls,
    /// and the libgcc complex routines, which no program names.
    fn every_lib_fn() -> Vec<LibFn> {
        let mut all: Vec<LibFn> = Vec::new();
        for f in LIBRARY_BUILTINS.iter().filter_map(LibraryBuiltin::called) {
            if !all.contains(&f) {
                all.push(f);
            }
        }
        all.extend([LibFn::MulComplex, LibFn::DivComplex]);
        all
    }

    /// A function's C name is the bare name of a row that calls it, so a
    /// call a fold makes by that name is to the function the fold means;
    /// only the complex routines, which have no row, have none.
    #[test]
    fn every_c_name_spells_its_own_function() {
        let strings = crate::strings::StringTable::new();
        for f in every_lib_fn() {
            match f.c_name() {
                Some(name) => {
                    let id = strings.lookup(name).unwrap_or_else(|| panic!("{name}"));
                    assert_eq!(LibraryBuiltin::known_call(id), Some(f), "{name}");
                }
                None => assert_eq!(f.family(), LibFamily::ComplexArith, "{f:?}"),
            }
        }
        let names: std::collections::HashSet<_> =
            every_lib_fn().iter().filter_map(|f| f.c_name()).collect();
        assert_eq!(
            names.len(),
            every_lib_fn().len() - 2,
            "two functions, one name"
        );
    }

    /// The string queries are exactly the functions that only read, and every
    /// family has a member.
    #[test]
    fn families_partition_the_functions() {
        use LibFamily as K;
        let all = every_lib_fn();
        for f in &all {
            assert_eq!(f.only_reads(), f.family() == K::StringQuery, "{f:?}");
        }
        let count = |k| all.iter().filter(|f| f.family() == k).count();
        let sizes = [
            K::StringQuery,
            K::StringWrite,
            K::Output,
            K::ComplexArith,
            K::Fortified,
            K::Allocation,
        ]
        .map(count);
        assert_eq!(sizes, [11, 6, 16, 2, 14, 5]);
        assert_eq!(sizes.iter().sum::<usize>(), all.len());
    }

    /// Every `double` function that narrows has its `float` form in the
    /// table, taking a `float`; nothing else narrows.
    #[test]
    fn every_narrowing_function_has_its_float_form() {
        for lb in LIBRARY_BUILTINS {
            let narrow = lb.float_form();
            let should = matches!(lb.eval, Evaluation::InPlace(f) if f.narrows_exactly())
                && lb.ret == ProtoType::Double;

            assert_eq!(narrow.is_some(), should, "{lb:?}");
            if let Some(n) = narrow {
                assert_eq!(n.params, &[ProtoType::Float], "{lb:?}");
            }
        }
        let floor = LibraryBuiltin::by_bare_name(kw::FLOOR).unwrap();
        assert_eq!(floor.float_form().map(|n| n.bare), Some(kw::FLOORF));
    }
}
