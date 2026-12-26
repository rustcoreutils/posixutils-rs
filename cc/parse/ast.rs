//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Abstract Syntax Tree for c17 C17 compiler
// Type-annotated AST for C99 with expressions, statements, and declarations
//

use crate::diag::Position;
use crate::float::{FloatVal, IntegerRounding, IntegralRounding};
use crate::strings::StringId;
use crate::symbol::{SymbolId, SymbolTable};
use crate::types::{TypeId, TypeKind, TypeTable};

// Operators

/// Destination of a checked-arithmetic builtin (`__builtin_{add,sub,mul}_overflow[_p]`).
///
/// Separates the storing forms (whose third argument is a pointer to the
/// destination) from the predicate-only `_p` forms (whose third argument is a
/// value evaluated only for side effects, carrying the destination's exact
/// bit-width — including bit-field precision — and signedness).
#[derive(Debug, Clone)]
pub enum CheckedDest {
    /// Store the wrapped result through pointer `ptr`.
    Store(Box<Expr>),
    /// Predicate-only (`_p` forms): evaluate `expr` and test whether the exact
    /// mathematical result fits in `(bits, unsigned)` without storing anything.
    TypeOf {
        expr: Box<Expr>,
        bits: u32,
        unsigned: bool,
    },
}

impl CheckedDest {
    pub fn expr(&self) -> &Expr {
        match self {
            Self::Store(e) | Self::TypeOf { expr: e, .. } => e,
        }
    }
}

/// Which operation a checked-arithmetic builtin performs.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CheckedOp {
    Add,
    Sub,
    Mul,
}

/// Unary operators
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum UnaryOp {
    /// Negation: -x
    Neg,
    /// Logical not: !x
    Not,
    /// Bitwise not: ~x
    BitNot,
    /// Address-of: &x
    AddrOf,
    /// Dereference: *x
    Deref,
    /// Pre-increment: ++x
    PreInc,
    /// Pre-decrement: --x
    PreDec,
    /// GCC `__real__ x`: the real part of a complex value, and an lvalue when
    /// the operand is one.
    Real,
    /// GCC `__imag__ x`: the imaginary part.
    Imag,
}

/// A library function whose call the compiler evaluates in place (C17
/// 7.1.4p1), as the operand of [`ExprKind::InlineLibraryCall`].
///
/// Each is the whole of what the call computes from its arguments, which
/// arrive already converted to the prototype's parameter types.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum InlineLibraryFn {
    /// `abs`, `labs`, `llabs`, `imaxabs`: the magnitude of an integer, at the
    /// width of the expression's own type.
    IntAbs,
    /// `fabs`, `fabsf`, `fabsl`: the magnitude of a `double`, `float` or
    /// `long double`, whichever the expression's own type is.
    Fabs,
    /// `creal`, `crealf`, `creall`: the real half of a complex value.
    ComplexReal,
    /// `cimag`, `cimagf`, `cimagl`: the imaginary half.
    ComplexImag,
    /// `conj`, `conjf`, `conjl`: the complex conjugate, as GNU `~z` computes
    /// it.
    Conjugate,
    /// `copysign`, `copysignf`, `copysignl`: the first argument with the
    /// sign bit of the second, at the expression's own type.
    CopySign,
    /// `sqrt`, `sqrtf`, `sqrtl`: the correctly rounded square root, and
    /// whether a negative argument must still reach the library to set
    /// `errno`.
    Sqrt(MathErrno),
    /// `floor`, `ceil`, `trunc`, `round`, `rint`, `nearbyint` and their `f`
    /// forms: the integer the argument rounds to, at the expression's type.
    RoundToIntegral(IntegralRounding),
    /// `lrint`, `llrint`, `lround`, `llround` and their `f` forms: the
    /// argument rounded to an integer of the call's type. Computed in place
    /// only under `-fno-math-errno`: an argument out of range is a domain
    /// error (C17 7.12.9.5p2, 7.12.9.7p2).
    RoundToInteger(IntegerRounding),
    /// `fmin`, `fminf`: the smaller argument, a NaN one ignored.
    FMin,
    /// `fmax`, `fmaxf`: the larger argument, a NaN one ignored.
    FMax,
    /// `fma`, `fmaf`: `x * y + z`, rounded once.
    Fma,
    /// `memcpy`, `memset`, `memmove`, `mempcpy`, `bcopy`: a block memory
    /// function, as its IR operation.
    Memory(MemoryFn),
}

/// A `double` library call computed by its `float` form, because the answer
/// is the same there ([`InlineLibraryFn::narrows_exactly`]): `floor(x)` of a
/// `float` `x` is `floorf(x)`, widened to the `double` the call is.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct NarrowedLibraryCall {
    /// The `float` form, by its own name (`floorf`): what is called instead
    /// where the target has no instruction for it.
    pub name: StringId,
    /// The type it computes in, which every argument has.
    pub typ: TypeId,
}

/// A block memory function of `<string.h>`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MemoryFn {
    /// `void *memcpy(void *restrict, const void *restrict, size_t)`
    Copy,
    /// `void *memset(void *, int, size_t)`
    Set,
    /// `void *memmove(void *, const void *, size_t)`
    Move,
    /// `void *mempcpy(void *restrict, const void *restrict, size_t)`, the
    /// GNU copy that answers the end of what it wrote, `dest + n`.
    CopyToEnd,
    /// `void bcopy(const void *, void *, size_t)`, the old BSD move, whose
    /// source comes first and which answers nothing.
    MoveSourceFirst,
}

/// Whether a libm function computed in place must still report a domain
/// error through `errno` (C17 7.12.1p2): `-fmath-errno`, gcc's default, or
/// `-fno-math-errno`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MathErrno {
    /// An argument outside the domain is handed to the library function,
    /// which sets `errno` to `EDOM` and returns its NaN.
    Set,
    /// The instruction's answer stands for every argument; `errno` is left
    /// alone.
    Ignored,
}

/// The second argument of `__builtin_object_size`, an integer constant from
/// 0 to 3: bit 0 asks about the closest surrounding subobject rather than the
/// whole object, and bit 1 for the fewest bytes that may remain rather than
/// the most.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct ObjectSizeType {
    /// Bit 0: the closest surrounding subobject.
    pub subobject: bool,
    /// Bit 1: a minimum, where clear a maximum.
    pub minimum: bool,
}

impl ObjectSizeType {
    /// The type from its argument's value, which the parser has checked is
    /// 0 to 3.
    pub const fn from_bits(bits: u64) -> ObjectSizeType {
        ObjectSizeType {
            subobject: bits & 1 != 0,
            minimum: bits & 2 != 0,
        }
    }

    /// What the builtin answers when nothing is known about the object:
    /// the answer that lets a `_FORTIFY_SOURCE` check pass rather than fire,
    /// which is `(size_t)-1` for a maximum and 0 for a minimum.
    pub fn unknown(self) -> u64 {
        if self.minimum {
            0
        } else {
            u64::MAX
        }
    }
}

/// Which of the two object-size builtins asked.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ObjectSizeForm {
    /// `__builtin_object_size`: a constant, or the unknown answer.
    Static,
    /// `__builtin_dynamic_object_size`: also a size known only at run time
    /// -- `malloc(n)` is `n` bytes -- computed where the builtin is.
    Dynamic,
}

/// `alloc_size(i)` or `alloc_size(i, j)`, and what gcc knows of `malloc`,
/// `calloc` and `realloc`: a call returns a pointer to an object of as many
/// bytes as an argument says, or as the product of two. Indices count from
/// 0, where the attribute counts from 1.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct AllocSize {
    /// The argument holding the size, or the element size of a product.
    pub size: usize,
    /// The argument holding the element count, for a product.
    pub count: Option<usize>,
}

/// `access(mode, ref, size)`: the pointer parameter `ptr` points to an
/// object of at least as many elements of its pointee type as parameter
/// `size` holds. Indices count from 0, where the attribute counts from 1.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct AccessSize {
    pub ptr: usize,
    pub size: usize,
}

/// A library function whose call stays a call, but whose result the
/// optimizer may know from its arguments (C17 7.1.4p1): `strlen("abc")` is 3,
/// `strchr(s, 0)` is `s + strlen(s)`.
///
/// Carried on [`ExprKind::Call`] and on the IR call it becomes, so that a
/// pass recognises the function by what the program called and not by its
/// assembler name: `strstr` renamed with an asm label is still `strstr`. A
/// call is tagged only where the name still means the library function --
/// see `builtin_is_shadowed` -- and nothing about it changes until a fold
/// proves its result.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LibFn {
    Strlen,
    Strnlen,
    Strcmp,
    Strncmp,
    Memcmp,
    /// `strchr`, and its old spelling `index`.
    Strchr,
    /// `strrchr`, and its old spelling `rindex`.
    Strrchr,
    Memchr,
    Strstr,
    Strpbrk,
    Strcspn,
    Strcpy,
    Stpcpy,
    Strncpy,
    Strcat,
    Strncat,
    Sprintf,
    Printf,
    PrintfUnlocked,
    Vprintf,
    PrintfChk,
    VprintfChk,
    Fprintf,
    FprintfUnlocked,
    Vfprintf,
    FprintfChk,
    VfprintfChk,
    Fputs,
    FputsUnlocked,
    Puts,
    Putchar,
    Fputc,
    Fwrite,
    Malloc,
    Calloc,
    Realloc,
    Strdup,
    Strndup,
    /// libgcc's `__mul?c3`, which a floating complex `*` calls, for the
    /// format its arguments are in. No program names it: the linearizer
    /// makes the call (`emit_complex_float_muldiv`), so it has no row in the
    /// library-builtin table.
    MulComplex,
    /// libgcc's `__div?c3`, which a floating complex `/` calls; as
    /// [`LibFn::MulComplex`].
    DivComplex,
    /// glibc's checking forms of the functions that write into a buffer,
    /// which `_FORTIFY_SOURCE` calls through `__builtin___memcpy_chk` and
    /// its kin with the destination's `__builtin_object_size`
    /// ([`LibFamily::Fortified`]).
    MemcpyChk,
    MempcpyChk,
    MemmoveChk,
    MemsetChk,
    StrcpyChk,
    StpcpyChk,
    StrncpyChk,
    StpncpyChk,
    StrcatChk,
    StrncatChk,
    SprintfChk,
    SnprintfChk,
    VsprintfChk,
    VsnprintfChk,
}

/// The kinds of [`LibFn`], by what a call to one does: the optimizer folds
/// each kind by its own rules (`ir::libcall_fold`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LibFamily {
    /// A `<string.h>` function that reads strings and computes a value,
    /// writing nothing.
    StringQuery,
    /// A function that writes a string: `strcpy` and its kin, and `sprintf`.
    StringWrite,
    /// A `<stdio.h>` output function.
    Output,
    /// A libgcc complex `*` or `/` routine.
    ComplexArith,
    /// A `_chk` function that checks a write against the size of the object
    /// written to, and is the plain function where the write provably fits.
    Fortified,
    /// A function that returns a new object, whose size
    /// `__builtin_dynamic_object_size` knows from the arguments.
    Allocation,
}

impl LibFn {
    /// What kind of function this is.
    pub fn family(self) -> LibFamily {
        use LibFn as L;
        match self {
            L::Strlen
            | L::Strnlen
            | L::Strcmp
            | L::Strncmp
            | L::Memcmp
            | L::Strchr
            | L::Strrchr
            | L::Memchr
            | L::Strstr
            | L::Strpbrk
            | L::Strcspn => LibFamily::StringQuery,
            L::Strcpy | L::Stpcpy | L::Strncpy | L::Strcat | L::Strncat | L::Sprintf => {
                LibFamily::StringWrite
            }
            L::Printf
            | L::PrintfUnlocked
            | L::Vprintf
            | L::PrintfChk
            | L::VprintfChk
            | L::Fprintf
            | L::FprintfUnlocked
            | L::Vfprintf
            | L::FprintfChk
            | L::VfprintfChk
            | L::Fputs
            | L::FputsUnlocked
            | L::Puts
            | L::Putchar
            | L::Fputc
            | L::Fwrite => LibFamily::Output,
            L::MulComplex | L::DivComplex => LibFamily::ComplexArith,
            L::MemcpyChk
            | L::MempcpyChk
            | L::MemmoveChk
            | L::MemsetChk
            | L::StrcpyChk
            | L::StpcpyChk
            | L::StrncpyChk
            | L::StpncpyChk
            | L::StrcatChk
            | L::StrncatChk
            | L::SprintfChk
            | L::SnprintfChk
            | L::VsprintfChk
            | L::VsnprintfChk => LibFamily::Fortified,
            L::Malloc | L::Calloc | L::Realloc | L::Strdup | L::Strndup => LibFamily::Allocation,
        }
    }

    /// Whether the function reads memory and writes none, so a call to it
    /// leaves every object as it found it.
    pub fn only_reads(self) -> bool {
        self.family() == LibFamily::StringQuery
    }

    /// The `alloc_size` the function has whatever its declaration says, as
    /// gcc knows it: `malloc(n)`, `calloc(n, m)`, `realloc(p, n)`.
    pub fn alloc_size(self) -> Option<AllocSize> {
        let (size, count) = match self {
            LibFn::Malloc => (0, None),
            LibFn::Calloc => (0, Some(1)),
            LibFn::Realloc => (1, None),
            _ => return None,
        };
        Some(AllocSize { size, count })
    }

    /// The function's name in C, which a call an optimizer pass makes to it
    /// calls: `strchr`, never its old spelling `index`. None for the libgcc
    /// complex routines, which are named by the format they compute in.
    pub fn c_name(self) -> Option<&'static str> {
        use LibFn as L;
        Some(match self {
            L::Strlen => "strlen",
            L::Strnlen => "strnlen",
            L::Strcmp => "strcmp",
            L::Strncmp => "strncmp",
            L::Memcmp => "memcmp",
            L::Strchr => "strchr",
            L::Strrchr => "strrchr",
            L::Memchr => "memchr",
            L::Strstr => "strstr",
            L::Strpbrk => "strpbrk",
            L::Strcspn => "strcspn",
            L::Strcpy => "strcpy",
            L::Stpcpy => "stpcpy",
            L::Strncpy => "strncpy",
            L::Strcat => "strcat",
            L::Strncat => "strncat",
            L::Sprintf => "sprintf",
            L::Printf => "printf",
            L::PrintfUnlocked => "printf_unlocked",
            L::Vprintf => "vprintf",
            L::PrintfChk => "__printf_chk",
            L::VprintfChk => "__vprintf_chk",
            L::Fprintf => "fprintf",
            L::FprintfUnlocked => "fprintf_unlocked",
            L::Vfprintf => "vfprintf",
            L::FprintfChk => "__fprintf_chk",
            L::VfprintfChk => "__vfprintf_chk",
            L::Fputs => "fputs",
            L::FputsUnlocked => "fputs_unlocked",
            L::Puts => "puts",
            L::Putchar => "putchar",
            L::Fputc => "fputc",
            L::Fwrite => "fwrite",
            L::Malloc => "malloc",
            L::Calloc => "calloc",
            L::Realloc => "realloc",
            L::Strdup => "strdup",
            L::Strndup => "strndup",
            L::MemcpyChk => "__memcpy_chk",
            L::MempcpyChk => "__mempcpy_chk",
            L::MemmoveChk => "__memmove_chk",
            L::MemsetChk => "__memset_chk",
            L::StrcpyChk => "__strcpy_chk",
            L::StpcpyChk => "__stpcpy_chk",
            L::StrncpyChk => "__strncpy_chk",
            L::StpncpyChk => "__stpncpy_chk",
            L::StrcatChk => "__strcat_chk",
            L::StrncatChk => "__strncat_chk",
            L::SprintfChk => "__sprintf_chk",
            L::SnprintfChk => "__snprintf_chk",
            L::VsprintfChk => "__vsprintf_chk",
            L::VsnprintfChk => "__vsnprintf_chk",
            L::MulComplex | L::DivComplex => return None,
        })
    }
}

impl InlineLibraryFn {
    /// How many arguments the function takes.
    pub fn arity(self) -> usize {
        match self {
            InlineLibraryFn::Memory(_) | InlineLibraryFn::Fma => 3,
            InlineLibraryFn::CopySign | InlineLibraryFn::FMin | InlineLibraryFn::FMax => 2,
            InlineLibraryFn::IntAbs
            | InlineLibraryFn::Fabs
            | InlineLibraryFn::ComplexReal
            | InlineLibraryFn::ComplexImag
            | InlineLibraryFn::Conjugate
            | InlineLibraryFn::Sqrt(_)
            | InlineLibraryFn::RoundToIntegral(_)
            | InlineLibraryFn::RoundToInteger(_) => 1,
        }
    }

    /// Whether the `double` function gives exactly the `float` one's answer
    /// for a `float` argument, so that `floor((double)x)` may be computed as
    /// `floorf(x)` -- only for a function whose answer is exactly
    /// representable wherever its argument is.
    ///
    /// `(float)floor((double)x)` is `floorf(x)` exactly: the result is an
    /// integer no greater in magnitude than `x`, so a value representable as
    /// a `float` stays representable, and converting it up to `double` and
    /// back changes nothing. `sin` and `log` are not like this: `sinf(x)` and
    /// `(float)sin((double)x)` differ in the last bit for some `x`, and
    /// narrowing one is a wrong answer rather than a faster one. Neither is
    /// `sqrt`, whose `double` root of a `float` is not a `float`.
    pub fn narrows_exactly(self) -> bool {
        matches!(self, InlineLibraryFn::RoundToIntegral(_))
    }

    /// Whether evaluating the call can do anything but compute its value:
    /// set `errno`, or write memory.
    pub fn has_side_effects(self) -> bool {
        matches!(
            self,
            InlineLibraryFn::Sqrt(MathErrno::Set) | InlineLibraryFn::Memory(_)
        )
    }

    /// Whether the translation unit's own definition of the function is what
    /// a call reaches, wherever in the unit the definition is.
    ///
    /// gcc's rule for the libm functions it expands late -- `sqrt`, `floor`
    /// and the rest: `double sqrt(double x) { ... }` makes `sqrt` an ordinary
    /// function again, even for a call above it -- unless the definition is
    /// weak, and may be replaced at link time. The block memory functions
    /// follow the same rule, which is what glibc's fortify headers need: an
    /// `always_inline` `gnu_inline` `memcpy` that checks the object size
    /// before it copies must not be bypassed. gcc honours only that wrapper,
    /// and still expands a constant-length copy past a plain definition; but
    /// defining a reserved library name is undefined (C17 7.1.3p2), so
    /// calling the program's own is as right, and keeps one rule. `abs`,
    /// `fabs`, `copysign` and the complex accessors gcc folds as it parses,
    /// past a definition too (gcc.c-torture `execute/20021127-1`), and they
    /// stay builtins here as well.
    pub fn yields_to_a_definition(self) -> bool {
        matches!(
            self,
            InlineLibraryFn::Sqrt(_)
                | InlineLibraryFn::RoundToIntegral(_)
                | InlineLibraryFn::RoundToInteger(_)
                | InlineLibraryFn::FMin
                | InlineLibraryFn::FMax
                | InlineLibraryFn::Fma
                | InlineLibraryFn::Memory(_)
        )
    }

    /// Whether a call the program wrote to `called` reaches the program's
    /// own definition of it instead: `defined` holds every name the
    /// translation unit defines a function under, weak definitions aside.
    ///
    /// `called` is the function the program named -- `floor`, even where a
    /// `float` argument is computed by `floorf` -- because that is the one
    /// its definition replaces. The one rule for both places that ask: the
    /// parser, of a definition above the call, and the linearizer, of one
    /// anywhere in the unit.
    pub fn is_displaced(
        self,
        called: StringId,
        defined: &std::collections::HashSet<StringId>,
    ) -> bool {
        self.yields_to_a_definition() && defined.contains(&called)
    }
}

/// Binary operators
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BinaryOp {
    // Arithmetic
    Add,
    Sub,
    Mul,
    Div,
    Mod,

    // Comparison
    Lt,
    Gt,
    Le,
    Ge,
    Eq,
    Ne,

    // Logical
    LogAnd,
    LogOr,

    // Bitwise
    BitAnd,
    BitOr,
    BitXor,
    Shl,
    Shr,
}

impl BinaryOp {
    /// Check if this is a comparison operator (result type differs from operand type)
    pub fn is_comparison(&self) -> bool {
        matches!(
            self,
            BinaryOp::Lt | BinaryOp::Gt | BinaryOp::Le | BinaryOp::Ge | BinaryOp::Eq | BinaryOp::Ne
        )
    }

    /// The operator as it is written in source, for diagnostics.
    pub fn spelling(self) -> &'static str {
        match self {
            BinaryOp::Add => "+",
            BinaryOp::Sub => "-",
            BinaryOp::Mul => "*",
            BinaryOp::Div => "/",
            BinaryOp::Mod => "%",
            BinaryOp::Lt => "<",
            BinaryOp::Gt => ">",
            BinaryOp::Le => "<=",
            BinaryOp::Ge => ">=",
            BinaryOp::Eq => "==",
            BinaryOp::Ne => "!=",
            BinaryOp::LogAnd => "&&",
            BinaryOp::LogOr => "||",
            BinaryOp::BitAnd => "&",
            BinaryOp::BitOr => "|",
            BinaryOp::BitXor => "^",
            BinaryOp::Shl => "<<",
            BinaryOp::Shr => ">>",
        }
    }
}

/// The instruction a [`ExprKind::MachineBuiltin`] is, as gcc 13 emits it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MachineOp {
    /// `__builtin_ia32_rdtsc()`: `rdtsc`, the time-stamp counter as an
    /// `unsigned long long`.
    Rdtsc,
    /// `__builtin_ia32_rdtscp(unsigned *aux)`: `rdtscp`, the counter, with
    /// `IA32_TSC_AUX` stored through `aux`.
    Rdtscp,
    /// `__builtin_ia32_cvtpd2ps(v2df)`: `cvtpd2ps`, both `double` lanes
    /// rounded to `float` in the current direction, the upper two lanes 0.
    Cvtpd2ps,
    /// `__builtin_thread_pointer()`: the TLS ABI's thread pointer, `%fs:0`
    /// on x86-64 and `tpidr_el0` on aarch64.
    ThreadPointer,
    /// `__builtin_aarch64_get_fpcr()` and its siblings: `mrs` of an aarch64
    /// floating-point system register, as an `unsigned int`, or as an
    /// `unsigned long long` for the `64` forms.
    FpRegRead { reg: FpSysReg, wide: bool },
    /// `__builtin_aarch64_set_fpcr(v)` and its siblings: `msr` of the
    /// register, from an `unsigned int`, or an `unsigned long long` for the
    /// `64` forms.
    FpRegWrite { reg: FpSysReg, wide: bool },
}

/// An aarch64 floating-point system register a [`MachineOp`] reads or
/// writes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FpSysReg {
    /// The control register: rounding mode, trap enables, flush-to-zero.
    Fpcr,
    /// The status register: the cumulative exception flags.
    Fpsr,
}

impl FpSysReg {
    /// The register's name in `mrs` and `msr`.
    pub fn name(self) -> &'static str {
        match self {
            FpSysReg::Fpcr => "fpcr",
            FpSysReg::Fpsr => "fpsr",
        }
    }
}

/// Which classification question a [`ExprKind::FpTest`] asks.
///
/// The variants are named for the builtins they answer: `__builtin_isnan`,
/// `__builtin_isinf`, ..., `__builtin_signbit`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FpTest {
    /// Is it a NaN?
    IsNan,
    /// Is it an infinity, of either sign?
    IsInf,
    /// Is it an infinity, and with which sign? `+1` for `+inf`, `-1` for
    /// `-inf`, `0` otherwise. This is `__builtin_isinf_sign`, which glibc's
    /// `<math.h>` uses for `isinf` once it believes the compiler is recent
    /// enough to have it.
    IsInfSign,
    /// Is it neither infinite nor NaN?
    IsFinite,
    /// Is it finite, non-zero and not subnormal?
    IsNormal,
    /// Is its sign bit set? `signbit`: true for `-0.0` and for a NaN whose
    /// sign is set, which no comparison can tell, so this one is a bit test.
    /// Answers 0 or 1.
    SignBit,
    /// Is it a signalling NaN, of either sign? `__builtin_issignaling`
    /// (gcc 13): a bit test too, since any floating operation on a
    /// signalling NaN -- a comparison included -- quiets it or raises.
    IsSignaling,
}

/// Which read-modify-write a [`ExprKind::GnuAtomicRmw`] performs.
///
/// These are the operations gcc's `__atomic_*` and `__sync_*` families share.
/// `Nand` has no native instruction on any target c17 has and no C11
/// counterpart, which is why the set is written out here rather than reusing
/// the C11 node list.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum GnuAtomicOp {
    Add,
    Sub,
    And,
    Or,
    Xor,
    /// `~(old & val)`.
    Nand,
}

/// Which relation an [`ExprKind::FpCompare`] asks about.
///
/// C99 7.12.14 gives these their own macros because the ordinary relational
/// operators are specified to raise `FE_INVALID` on an unordered pair and
/// these are not. The distinction is the whole reason they exist, and it is
/// why they cannot be spelled as a plain `>` in the parser: a program that
/// tests `isgreater(x, y)` with a NaN in hand is asking not to be trapped.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FpCompare {
    /// `__builtin_isgreater`
    Greater,
    /// `__builtin_isgreaterequal`
    GreaterEqual,
    /// `__builtin_isless`
    Less,
    /// `__builtin_islessequal`
    LessEqual,
    /// `__builtin_islessgreater` -- ordered and unequal, so false for a NaN
    /// and, unlike `!=`, false for nothing else.
    LessGreater,
    /// `__builtin_isunordered` -- at least one operand is a NaN.
    Unordered,
    /// `__builtin_iseqsig` (C23 `iseqsig`) -- ordered and equal. The one
    /// relation of the family that is specified to *raise* `FE_INVALID` on
    /// an unordered pair, even a quiet one; see `linearize_fp_compare`.
    Equal,
}

/// Assignment operators
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AssignOp {
    /// Simple assignment: =
    Assign,
    /// Add-assign: +=
    AddAssign,
    /// Sub-assign: -=
    SubAssign,
    /// Mul-assign: *=
    MulAssign,
    /// Div-assign: /=
    DivAssign,
    /// Mod-assign: %=
    ModAssign,
    /// And-assign: &=
    AndAssign,
    /// Or-assign: |=
    OrAssign,
    /// Xor-assign: ^=
    XorAssign,
    /// Left-shift-assign: <<=
    ShlAssign,
    /// Right-shift-assign: >>=
    ShrAssign,
}

impl AssignOp {
    /// The binary operator a compound assignment applies (C17 6.5.16.2p3:
    /// `E1 op= E2` is `E1 = E1 op (E2)` with `E1` evaluated once); `None`
    /// for simple assignment.
    pub fn binary_op(self) -> Option<BinaryOp> {
        match self {
            AssignOp::Assign => None,
            AssignOp::AddAssign => Some(BinaryOp::Add),
            AssignOp::SubAssign => Some(BinaryOp::Sub),
            AssignOp::MulAssign => Some(BinaryOp::Mul),
            AssignOp::DivAssign => Some(BinaryOp::Div),
            AssignOp::ModAssign => Some(BinaryOp::Mod),
            AssignOp::AndAssign => Some(BinaryOp::BitAnd),
            AssignOp::OrAssign => Some(BinaryOp::BitOr),
            AssignOp::XorAssign => Some(BinaryOp::BitXor),
            AssignOp::ShlAssign => Some(BinaryOp::Shl),
            AssignOp::ShrAssign => Some(BinaryOp::Shr),
        }
    }
}

// Expressions

/// Cached constant evaluation state for `ConstScope::Standard`, computed
/// bottom-up as expression nodes are built so repeated overflow/truth queries
/// on deep chains stay O(1) per node instead of O(n²).
///
/// Kept at 16 bytes / 8-byte alignment (covering all signed and unsigned
/// 64-bit values) so `Expr` stays compact; 128-bit values outside 64 bits
/// fall back to `Unknown` and evaluate on demand.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum ConstCache {
    /// Not yet evaluated (or non-integer / out-of-64-bit-range expression).
    #[default]
    Unknown,
    /// Known not to be an integer constant in `ConstScope::Standard`.
    NonConst,
    /// Known signed 64-bit constant, no signed overflow.
    Int(i64),
    /// Known signed 64-bit constant, with signed overflow noted.
    IntOverflow(i64),
    /// Known unsigned 64-bit constant (`> i64::MAX`), no signed overflow.
    UInt(u64),
    /// Known unsigned 64-bit constant (`> i64::MAX`), with signed overflow noted.
    UIntOverflow(u64),
}

impl ConstCache {
    /// Encode a constant value and overflow flag into the compact cache.
    pub fn from_value(value: i128, overflowed: bool) -> Self {
        if let Ok(v) = i64::try_from(value) {
            if overflowed {
                Self::IntOverflow(v)
            } else {
                Self::Int(v)
            }
        } else if let Ok(v) = u64::try_from(value) {
            if overflowed {
                Self::UIntOverflow(v)
            } else {
                Self::UInt(v)
            }
        } else {
            Self::Unknown
        }
    }

    /// Decode a cached integer value and its overflow flag, if present.
    pub fn as_int(self) -> Option<(i128, bool)> {
        match self {
            Self::Int(v) => Some((i128::from(v), false)),
            Self::IntOverflow(v) => Some((i128::from(v), true)),
            Self::UInt(v) => Some((i128::from(v), false)),
            Self::UIntOverflow(v) => Some((i128::from(v), true)),
            Self::Unknown | Self::NonConst => None,
        }
    }
}

/// An expression in the AST.
#[derive(Debug, Clone)]
pub struct Expr {
    /// The expression kind/variant
    pub kind: ExprKind,
    /// The computed type of this expression
    /// None before type evaluation, Some after (interned TypeId)
    pub typ: Option<TypeId>,
    /// Source position for debug info
    pub pos: Position,
    /// Bottom-up integer constant cache for `ConstScope::Standard`.
    pub const_cache: ConstCache,
}

/// The origin of a variably modified expression's recorded runtime extents:
/// either a declared symbol (`Ident` / `VmTypeName`) or a runtime-merged
/// conditional expression (`Conditional` / `CondElvis`) identified by its AST
/// node address.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum VmBase {
    Symbol(SymbolId),
    Expr(usize),
}

impl Expr {
    /// Whether this is a string literal of any kind: narrow, wide, `u` or `U`.
    pub fn is_string_literal(&self) -> bool {
        matches!(
            self.kind,
            ExprKind::StringLit(_)
                | ExprKind::WideStringLit(_)
                | ExprKind::Utf16StringLit(_)
                | ExprKind::Utf32StringLit(_)
        )
    }

    /// Create a new untyped expression with position
    pub fn new(kind: ExprKind, pos: Position) -> Self {
        Self {
            kind,
            typ: None,
            pos,
            const_cache: ConstCache::Unknown,
        }
    }

    /// Create an expression with a known type ID and position
    pub fn typed(kind: ExprKind, typ: TypeId, pos: Position) -> Self {
        Self {
            kind,
            typ: Some(typ),
            pos,
            const_cache: ConstCache::Unknown,
        }
    }

    /// Create a new untyped expression with default position (for tests)
    #[cfg(test)]
    pub fn new_unpositioned(kind: ExprKind) -> Self {
        Self {
            kind,
            typ: None,
            pos: Position::default(),
            const_cache: ConstCache::Unknown,
        }
    }

    /// Create an expression with a known type ID but default position (for tests)
    #[cfg(test)]
    pub fn typed_unpositioned(kind: ExprKind, typ: TypeId) -> Self {
        Self {
            kind,
            typ: Some(typ),
            pos: Position::default(),
            const_cache: ConstCache::Unknown,
        }
    }
}

/// Which lanes a vector shuffle takes; see [`ExprKind::VectorShuffle`].
#[derive(Debug, Clone)]
pub enum ShuffleSelector {
    /// `__builtin_shuffle`'s mask: a vector of integer lanes, each taken
    /// modulo the number of lanes the operands hold.
    Mask(Box<Expr>),
    /// `__builtin_shufflevector`'s constant indices; `None` is `-1`, a lane
    /// whose value is unspecified.
    Indices(Vec<Option<u32>>),
}

/// Expression kinds (variants)
#[derive(Debug, Clone)]
pub enum ExprKind {
    /// Integer literal
    IntLit(i64),

    /// 128-bit integer literal (__int128 / __uint128_t)
    Int128Lit(i128),

    /// Floating-point literal
    FloatLit(FloatVal),

    /// A character constant, as the integer value it denotes.
    ///
    /// Converted once, in the parser, because the conversion depends on the
    /// literal's *encoding prefix* and that is knowable only there. C17
    /// 6.4.4.4p10 gives an unprefixed constant the value of a `char` object
    /// holding the character, converted to `int` -- so it follows plain
    /// `char`'s target signedness, and `'\x80'` is -128 where `char` is signed
    /// and 128 where it is not. A prefixed constant instead takes the code
    /// point in its own type.
    CharLit(i64),

    /// String literal
    StringLit(String),

    /// `L"..."` — the literal's `wchar_t` code units. Held as units, not as
    /// text, because a unit an escape names need not be a character:
    /// `L"\xffffffff"` has no `char`.
    WideStringLit(Vec<u32>),
    /// `u"..."` — the literal's `char16_t` code units, surrogate pairs already
    /// formed. Held as units rather than text because the element width is
    /// what codegen emits.
    Utf16StringLit(Vec<u16>),
    /// `U"..."` — the literal's `char32_t` code points.
    Utf32StringLit(Vec<u32>),

    /// Identifier (variable reference)
    /// Symbol is None only for builtins like __func__ that need special handling
    Ident(SymbolId),

    /// Builtin identifier (__func__, __FUNCTION__, __PRETTY_FUNCTION__)
    /// These are handled specially by the linearizer
    FuncName,

    /// Unary operation
    Unary {
        op: UnaryOp,
        operand: Box<Expr>,
    },

    /// Binary operation
    Binary {
        op: BinaryOp,
        left: Box<Expr>,
        right: Box<Expr>,
    },

    /// Assignment operation
    Assign {
        op: AssignOp,
        target: Box<Expr>,
        value: Box<Expr>,
    },

    /// Postfix increment/decrement
    PostInc(Box<Expr>),
    PostDec(Box<Expr>),

    /// Conditional (ternary) expression: cond ? then : else
    Conditional {
        cond: Box<Expr>,
        then_expr: Box<Expr>,
        else_expr: Box<Expr>,
    },

    /// GNU `a ?: b` -- a conditional whose middle operand is omitted, so the
    /// condition is also the value when it is true. Held apart from
    /// `Conditional` rather than desugared to `a ? a : b` because the
    /// condition must be evaluated exactly once.
    CondElvis {
        cond: Box<Expr>,
        else_expr: Box<Expr>,
    },

    /// Function call
    Call {
        func: Box<Expr>,
        args: Vec<Expr>,
        /// Which definition a call by name reaches.
        binding: CalleeBinding,
        /// The library function this calls, when the name still means it.
        known: Option<LibFn>,
    },

    /// Member access: expr.member
    Member {
        expr: Box<Expr>,
        member: StringId,
    },

    /// Pointer member access: expr->member
    Arrow {
        expr: Box<Expr>,
        member: StringId,
    },

    /// Array subscript: array[index]
    Index {
        array: Box<Expr>,
        index: Box<Expr>,
    },

    /// Type cast: (type)expr
    Cast {
        cast_type: TypeId,
        expr: Box<Expr>,
    },

    /// Compound literal: (type){ init-list }
    /// C99 6.5.2.5: Creates unnamed object with automatic/static storage
    CompoundLiteral {
        typ: TypeId,
        elements: Vec<InitElement>,
    },

    /// sizeof type-name: `sizeof(int)`, `sizeof(int[n])`
    ///
    /// The `Vec` holds one expression per array level whose extent is not a
    /// constant, outermost-first, exactly as `parse_declarator` produced them:
    /// `int[3][n][m]` carries `[n, m]`. It is empty for every type-name that
    /// is not variably modified, which is the ordinary case.
    ///
    /// They have to ride on the node because they cannot be recovered from the
    /// `TypeId`: `int[n]` and `int[m]` intern to one type. Use
    /// [`sizeof_type_is_runtime`] rather than testing the `Vec` directly.
    SizeofType(TypeId, Vec<Expr>),

    /// One recorded array extent of a variably modified `typedef`, by the
    /// typedef's symbol and the level's index (outermost is 0).
    ///
    /// C17 6.7.7p3 evaluates a variably modified typedef's size expressions
    /// "each time the declaration of the typedef name is reached", *not* at
    /// each use -- so `typedef int T[n]; n = 100; T a;` still gives `a` the
    /// extent `n` had at the typedef. Copying the original expressions to
    /// every use would re-evaluate them and get that wrong.
    ///
    /// The typedef's declaration evaluates each extent once into a hidden
    /// local; this names one of those. It reads as an ordinary run-time
    /// integer everywhere else, so a use rides the existing VLA machinery
    /// through `vla_sizes` and `SizeofType`'s dimension list.
    VmTypedefExtent(SymbolId, u32),

    /// One variable extent of the variably modified type of an *object*
    /// expression -- `v`, `v[i]`, `*p`, `p` -- read from what the declaration
    /// of the object it is rooted in recorded: the expression and the index
    /// of the extent among the type's variable ones (outermost is 0).
    ///
    /// `typeof(v)` needs these for the same reason a typedef use needs
    /// [`ExprKind::VmTypedefExtent`]: the type is `int[]`, whatever `v`'s
    /// extent is, and the extent is `v`'s, fixed when `v` was declared. The
    /// expression is only located, never evaluated here.
    VmObjectExtent(Box<Expr>, u32),

    /// A value whose variably modified type was written as a type-name -- a
    /// cast `(int (*)[n])p`, a compound literal, `va_arg(ap, int (*)[n])` --
    /// with that type-name's size expressions, which are evaluated each time
    /// the value is (C17 6.8p4), before it.
    ///
    /// The type alone is `int (*)[]`, so the extents are recorded under
    /// `symbol`, an unnamed symbol declared variably modified, the way a
    /// declared `int (*p)[n]` records them under `p`: whatever is rooted in
    /// the value -- `+ 1`, `*`, `[i]`, `sizeof`, `typeof` -- finds them as it
    /// finds `p`'s.
    VmTypeName {
        symbol: SymbolId,
        dims: Vec<Expr>,
        expr: Box<Expr>,
    },

    /// sizeof expression: sizeof expr
    SizeofExpr(Box<Expr>),

    /// _Alignof type: _Alignof(int) - C11
    AlignofType(TypeId),

    /// _Alignof expression: _Alignof expr - C11
    AlignofExpr(Box<Expr>),

    /// Comma expression: expr1, expr2
    Comma(Vec<Expr>),

    /// GNU label address: `&&label`, of type `void *`.
    ///
    /// The label need not be defined yet -- taking its address before the
    /// labelled statement is the usual shape -- so this holds the label's
    /// identity and the block is found when the function is linearized.
    LabelAddr(LabelId),

    /// Initializer list: {1, 2, 3} or {.x = 1, [0] = 2}
    InitList {
        elements: Vec<InitElement>,
    },

    /// The value of a GNU index range, `[lo ... hi] = value`, whose
    /// evaluation has an effect. The range initializes every element it
    /// covers with a copy of this node, and gcc evaluates the value once:
    /// so does the linearizer, at the first copy the initialization keeps,
    /// every other copy with the same `id` reading that one result. A copy
    /// a later designator replaces is never evaluated, as in gcc.
    RangeValue {
        /// Shared by the copies of one range's value, unique otherwise.
        id: u32,
        value: Box<Expr>,
    },

    // =========================================================================
    // GNU Statement Expressions
    // =========================================================================
    /// Statement expression: ({ stmt; stmt; expr; })
    /// GNU extension that allows a compound statement to be used as an expression.
    /// The value is the result of the last expression statement.
    StmtExpr {
        /// The statements in the block (all but the last expression)
        stmts: Vec<BlockItem>,
        /// The result expression (value of the statement expression)
        result: Box<Expr>,
    },

    // =========================================================================
    // Variadic function support (va_* builtins)
    // =========================================================================
    /// __builtin_va_start(ap, last_param)
    /// Initializes a va_list for use with variadic arguments
    VaStart {
        /// The va_list to initialize (lvalue)
        ap: Box<Expr>,
        /// Name of the last named parameter before ...
        last_param: StringId,
    },

    /// __builtin_va_arg(ap, type)
    /// Retrieves the next argument from a va_list
    VaArg {
        /// The va_list to read from
        ap: Box<Expr>,
        /// The type of argument to retrieve (interned TypeId)
        arg_type: TypeId,
    },

    /// __builtin_va_end(ap)
    /// Cleans up a va_list (often a no-op)
    VaEnd {
        /// The va_list to clean up
        ap: Box<Expr>,
    },

    /// `__builtin_va_arg_pack()` -- the caller's variadic arguments.
    ///
    /// Only meaningful as the last argument of a call inside an
    /// `always_inline` variadic function, and only resolvable once that
    /// function is inlined, since it names the *caller's* arguments. The
    /// linearizer turns it into a flag on the call rather than an argument;
    /// the inliner then splices the real ones in.
    VaArgPack,

    /// `__builtin_va_arg_pack_len()` -- how many arguments [`ExprKind::VaArgPack`]
    /// stands for. Constant at the call site, but not before inlining.
    VaArgPackLen,

    /// `__builtin_constant_p(expr)` that the parser could not answer 1.
    ///
    /// gcc answers this *after* optimization, not on the expression as
    /// written: a local holding a constant is one, and only propagation
    /// knows. The parser still answers 1 for anything it can fold itself,
    /// so this carries only the cases that might yet become constant. It
    /// resolves to 0 if nothing proves otherwise, which is what `-O0` gets.
    ConstantP(Box<Expr>),

    /// `__builtin_object_size(ptr, type)` that the parser could not answer
    /// from the expression as written: `ptr` is a pointer variable, a
    /// choice, or anything else whose object only propagation finds. gcc
    /// answers it after inlining and propagation, at `-O1` and above, so it
    /// is deferred to `ir::objsize`; at `-O0` the parser answers it
    /// [`ObjectSizeType::unknown`] at once, as gcc does.
    ///
    /// `__builtin_dynamic_object_size` is deferred at every level: at `-O0`
    /// gcc still answers a fixed-size object at a run-time offset, which only
    /// the IR shows.
    ObjectSize {
        ptr: Box<Expr>,
        otype: ObjectSizeType,
        form: ObjectSizeForm,
    },

    /// __builtin_va_copy(dest, src)
    /// Copies a va_list
    VaCopy {
        /// Destination va_list
        dest: Box<Expr>,
        /// Source va_list
        src: Box<Expr>,
    },

    // =========================================================================
    // Byte-swapping builtins
    // =========================================================================
    /// __builtin_bswap16(x)
    /// Returns x with the order of bytes reversed (16-bit)
    Bswap16 {
        /// The value to byte-swap
        arg: Box<Expr>,
    },

    /// __builtin_bswap32(x)
    /// Returns x with the order of bytes reversed (32-bit)
    Bswap32 {
        /// The value to byte-swap
        arg: Box<Expr>,
    },

    /// __builtin_bswap64(x)
    /// Returns x with the order of bytes reversed (64-bit)
    Bswap64 {
        /// The value to byte-swap
        arg: Box<Expr>,
    },

    // =========================================================================
    // Count trailing zeros builtins
    // =========================================================================
    /// __builtin_ctz(x)
    /// Returns the number of trailing 0-bits in x (32-bit unsigned int)
    /// Result is undefined if x is 0
    Ctz {
        /// The value to count trailing zeros in
        arg: Box<Expr>,
    },

    /// __builtin_ctzl(x)
    /// Returns the number of trailing 0-bits in x (unsigned long)
    /// Result is undefined if x is 0
    Ctzl {
        /// The value to count trailing zeros in
        arg: Box<Expr>,
    },

    /// `__builtin_add_overflow(a, b, res)` and its `sub`/`mul` siblings,
    /// including the typed spellings such as `__builtin_uaddl_overflow`.
    ///
    /// Computes `a op b` with infinite precision, stores the result converted
    /// to `*res`, and yields 1 if that conversion lost information.
    CheckedArith {
        op: CheckedOp,
        a: Box<Expr>,
        b: Box<Expr>,
        dest: CheckedDest,
    },

    /// __builtin_ctzll(x)
    /// Returns the number of trailing 0-bits in x (unsigned long long)
    /// Result is undefined if x is 0
    Ctzll {
        /// The value to count trailing zeros in
        arg: Box<Expr>,
    },

    // =========================================================================
    // Count leading zeros builtins
    // =========================================================================
    /// __builtin_clz(x)
    /// Returns the number of leading 0-bits in x (32-bit unsigned int)
    /// Result is undefined if x is 0
    Clz {
        /// The value to count leading zeros in
        arg: Box<Expr>,
    },

    /// __builtin_clrsb(x)
    /// Number of redundant sign bits: the bits below the sign bit that repeat
    /// it. Unlike the `clz` family this is defined for every input, zero and
    /// -1 included, both of which answer one less than the width.
    Clrsb {
        arg: Box<Expr>,
    },

    /// __builtin_clrsbl(x)
    Clrsbl {
        arg: Box<Expr>,
    },

    /// __builtin_clrsbll(x)
    Clrsbll {
        arg: Box<Expr>,
    },

    /// __builtin_clzl(x)
    /// Returns the number of leading 0-bits in x (unsigned long)
    /// Result is undefined if x is 0
    Clzl {
        /// The value to count leading zeros in
        arg: Box<Expr>,
    },

    /// __builtin_clzll(x)
    /// Returns the number of leading 0-bits in x (unsigned long long)
    /// Result is undefined if x is 0
    Clzll {
        /// The value to count leading zeros in
        arg: Box<Expr>,
    },

    // =========================================================================
    // Population count builtins
    // =========================================================================
    /// __builtin_popcount(x)
    /// Returns the number of 1-bits in x (32-bit unsigned int)
    Popcount {
        /// The value to count set bits in
        arg: Box<Expr>,
    },

    /// __builtin_popcountl(x)
    /// Returns the number of 1-bits in x (unsigned long)
    Popcountl {
        /// The value to count set bits in
        arg: Box<Expr>,
    },

    /// __builtin_popcountll(x)
    /// Returns the number of 1-bits in x (unsigned long long)
    Popcountll {
        /// The value to count set bits in
        arg: Box<Expr>,
    },

    /// __builtin_alloca(size)
    /// Allocates size bytes on the stack, returns pointer
    Alloca {
        /// The size to allocate in bytes
        size: Box<Expr>,
    },

    /// `__builtin_stack_save()`: the stack pointer, as a `void *`, for a
    /// later [`ExprKind::StackRestore`] to put back.
    StackSave,

    /// `__builtin_stack_restore(ptr)`: put the stack pointer back to what a
    /// `__builtin_stack_save` answered, releasing every `alloca` and VLA
    /// allocated since.
    StackRestore {
        /// The saved stack pointer, converted to `void *`
        ptr: Box<Expr>,
    },

    /// `__builtin_clear_padding(ptr)`: zero every padding bit of the object
    /// `ptr` points at, leaving its members' bits alone.
    ClearPadding {
        /// The pointer, as written (an array argument is not yet decayed)
        ptr: Box<Expr>,
        /// The type of the object it points at
        pointee: TypeId,
    },

    // =========================================================================
    // Floating-point builtins
    // =========================================================================
    /// A call to a library function that is evaluated in place rather than
    /// called: `abs(x)`, `fabs(x)`, `copysign(x, y)`, `creal(z)`, `conj(z)`,
    /// `memcpy(d, s, n)` and their siblings, bare or as `__builtin_*`. `args`
    /// have been checked against the function's prototype and converted to
    /// its parameter types, as a call's arguments are.
    ///
    /// It is a call's result, so a value and never an lvalue (C17 6.5.2.2p5):
    /// `creal(z)` computes what `__real__ z` reads, but `creal(z) = 1.0` is
    /// not an assignment to `z`.
    InlineLibraryCall {
        func: InlineLibraryFn,
        /// One argument for each of `func`'s parameters
        /// ([`InlineLibraryFn::arity`]), each converted to its type -- or,
        /// when `narrowed`, at the type it is computed in.
        args: Vec<Expr>,
        /// The library function the program called, by its own name
        /// (`sqrtf`, or `floor` of a `float`): the one a definition in the
        /// translation unit displaces ([`InlineLibraryFn::is_displaced`]),
        /// and unless `narrowed`, what is called instead where the target
        /// has no instruction for it, where the call must still set `errno`,
        /// or where a block memory function is not expanded.
        name: StringId,
        /// Set when the call is computed by its `float` form.
        narrowed: Option<NarrowedLibraryCall>,
    },

    /// `__builtin_isnan` / `isinf` / `isfinite` / `isnormal` -- classify a
    /// floating value. Desugared in the linearizer rather than here so the
    /// argument is evaluated exactly once; `isnan(f())` must not call `f`
    /// twice.
    FpTest {
        test: FpTest,
        arg: Box<Expr>,
    },

    /// `__builtin_isgreater` and its five siblings -- the C99 7.12.14
    /// unordered-safe relations. Desugared in the linearizer, for the same
    /// reason as [`ExprKind::FpTest`]: each operand is evaluated once.
    FpCompare {
        cmp: FpCompare,
        lhs: Box<Expr>,
        rhs: Box<Expr>,
    },

    /// `__builtin_fpclassify(nan, inf, normal, subnormal, zero, x)` -- yields
    /// whichever of the five class codes describes `x`.
    FpClassify {
        classes: Vec<Expr>,
        arg: Box<Expr>,
    },

    // =========================================================================
    // Optimization hints
    // =========================================================================
    /// __builtin_unreachable()
    /// Indicates that this code path is never reached.
    /// If control flow reaches this point, behavior is undefined.
    /// Used for optimization hints and silencing warnings.
    Unreachable,

    /// `__builtin_trap()`: abnormal termination by the target's trap
    /// instruction, never a library call. Does not return.
    Trap,

    /// `__builtin_unwind_init()`: every callee-saved register is saved in
    /// the current function's frame, so a scan of the stack sees what the
    /// callers held in them -- a conservative collector's register flush.
    UnwindInit,

    /// A builtin that is one machine instruction: `__builtin_ia32_rdtsc()`
    /// and the rest of [`MachineOp`]. `args` have been checked and
    /// converted to the builtin's parameter types.
    MachineBuiltin {
        op: MachineOp,
        args: Vec<Expr>,
    },

    /// __builtin_complex(real, imag) — construct complex value from two reals
    /// `__builtin_shuffle(a, mask)`, `__builtin_shuffle(a, b, mask)` and
    /// `__builtin_shufflevector(a, b, i...)`: a vector whose lane `k` is
    /// lane `index(k)` of `first` followed by `second`.
    VectorShuffle {
        first: Box<Expr>,
        second: Option<Box<Expr>>,
        selector: ShuffleSelector,
    },

    /// `__builtin_convertvector(value, T)`: each lane of the vector `value`
    /// converted to the lane type of the vector type `T`, the expression's.
    ConvertVector {
        value: Box<Expr>,
    },

    BuiltinComplex {
        real: Box<Expr>,
        imag: Box<Expr>,
    },

    /// __builtin_frame_address(level)
    /// Returns the frame pointer address at the given level.
    /// Level 0 is the current frame, 1 is the caller's frame, etc. The level
    /// is an integer constant, as gcc requires; it is how many frame records
    /// the backend walks.
    FrameAddress {
        level: u32,
    },

    /// __builtin_return_address(level)
    /// Returns the return address at the given level.
    /// Level 0 is the current function's return address. An integer constant,
    /// as for `FrameAddress`.
    ReturnAddress {
        level: u32,
    },

    // =========================================================================
    // gcc's non-local goto: `__builtin_setjmp` / `__builtin_longjmp`
    // =========================================================================
    /// `__builtin_setjmp(env)`: inline code over a five-word buffer holding
    /// the frame pointer, the resume address and the stack pointer. 0 on the
    /// direct return, 1 when `__builtin_longjmp` resumes it. Nothing else is
    /// saved, so the function containing it assumes every register is lost
    /// when control resumes there, and saves every callee-saved register in
    /// its prologue.
    ///
    /// The library's `setjmp` family is not this: those are calls of the
    /// function the program names, which return twice.
    Setjmp {
        /// The buffer to save the context to
        env: Box<Expr>,
    },

    /// `__builtin_longjmp(env, 1)`: resume the `__builtin_setjmp` that
    /// filled `env`. Never returns.
    Longjmp {
        /// The buffer the context was saved to
        env: Box<Expr>,
        /// Always the constant 1, which the parser checked.
        val: Box<Expr>,
    },

    // =========================================================================
    // offsetof (structure member offset)
    // =========================================================================
    /// __builtin_offsetof(type, member-designator)
    /// Returns the offset in bytes of a member within a structure.
    /// The member-designator can be a chain like .x.y or .arr[0].field
    OffsetOf {
        /// The struct/union type
        type_id: TypeId,
        /// The member path (.field or [index] components)
        path: Vec<OffsetOfPath>,
    },

    // =========================================================================
    // Atomic builtins (Clang __c11_atomic_* for C11 stdatomic.h)
    // =========================================================================
    /// gcc's `__atomic_*` and `__sync_*` read-modify-write builtins.
    ///
    /// One node for both families and for both answers, because they differ
    /// only in what they return and in whether the ordering is written down:
    /// `__sync_fetch_and_add` is `__atomic_fetch_add` at sequential
    /// consistency, and `__sync_add_and_fetch` is the same operation reporting
    /// the value afterwards.
    ///
    /// `returns_new` is resolved in the linearizer by re-applying the
    /// operation to the value the exchange returned -- not by a second access
    /// to the object, and not by evaluating `val` twice.
    GnuAtomicRmw {
        op: GnuAtomicOp,
        ptr: Box<Expr>,
        val: Box<Expr>,
        /// The memory order. `__sync_*` has none and passes the constant for
        /// sequential consistency.
        order: Box<Expr>,
        /// `*_and_fetch` wants the value after the operation; `fetch_*` wants
        /// the value before it.
        returns_new: bool,
    },

    /// `__sync_bool_compare_and_swap` and `__sync_val_compare_and_swap`.
    ///
    /// Distinct from the C11 node because the expected value arrives *by
    /// value* here, not through a pointer the callee may write back to. The
    /// linearizer stages it in a temporary, which is then exactly the old
    /// value the `val` form has to return: on success the object held the
    /// expected value, and on failure the compare-exchange wrote the observed
    /// one back.
    GnuAtomicCas {
        ptr: Box<Expr>,
        expected: Box<Expr>,
        desired: Box<Expr>,
        /// `val_compare_and_swap` returns the old value; `bool_` form returns
        /// whether the exchange happened.
        returns_old: bool,
    },

    /// __c11_atomic_init(ptr, val)
    /// Initialize an atomic variable (no memory ordering)
    C11AtomicInit {
        /// Pointer to the atomic variable
        ptr: Box<Expr>,
        /// Initial value
        val: Box<Expr>,
    },

    /// __c11_atomic_load(ptr, order)
    /// Atomically loads and returns *ptr with given memory ordering
    C11AtomicLoad {
        /// Pointer to the atomic variable
        ptr: Box<Expr>,
        /// Memory ordering constant (0-5)
        order: Box<Expr>,
    },

    /// __c11_atomic_store(ptr, val, order)
    /// Atomically stores val to *ptr with given memory ordering
    C11AtomicStore {
        /// Pointer to the atomic variable
        ptr: Box<Expr>,
        /// Value to store
        val: Box<Expr>,
        /// Memory ordering constant (0-5)
        order: Box<Expr>,
    },

    /// __c11_atomic_exchange(ptr, val, order)
    /// Atomically replaces *ptr with val and returns the old value
    C11AtomicExchange {
        /// Pointer to the atomic variable
        ptr: Box<Expr>,
        /// Value to store
        val: Box<Expr>,
        /// Memory ordering constant (0-5)
        order: Box<Expr>,
    },

    /// __c11_atomic_compare_exchange_strong(ptr, expected, desired, succ_order, fail_order)
    /// Atomically compares *ptr with *expected; if equal, stores desired to *ptr,
    /// otherwise stores *ptr to *expected. Returns true if exchange happened.
    C11AtomicCompareExchangeStrong {
        /// Pointer to the atomic variable
        ptr: Box<Expr>,
        /// Pointer to expected value (updated on failure)
        expected: Box<Expr>,
        /// Desired value to store on success
        desired: Box<Expr>,
        /// Memory ordering on success
        succ_order: Box<Expr>,
        /// Memory ordering on failure
        fail_order: Box<Expr>,
    },

    /// __c11_atomic_compare_exchange_weak(ptr, expected, desired, succ_order, fail_order)
    /// Like strong version but may spuriously fail (implemented as strong)
    C11AtomicCompareExchangeWeak {
        /// Pointer to the atomic variable
        ptr: Box<Expr>,
        /// Pointer to expected value (updated on failure)
        expected: Box<Expr>,
        /// Desired value to store on success
        desired: Box<Expr>,
        /// Memory ordering on success
        succ_order: Box<Expr>,
        /// Memory ordering on failure
        fail_order: Box<Expr>,
    },

    /// __c11_atomic_fetch_add(ptr, val, order)
    /// Atomically adds val to *ptr and returns the old value
    C11AtomicFetchAdd {
        /// Pointer to the atomic variable
        ptr: Box<Expr>,
        /// Value to add
        val: Box<Expr>,
        /// Memory ordering constant (0-5)
        order: Box<Expr>,
    },

    /// __c11_atomic_fetch_sub(ptr, val, order)
    /// Atomically subtracts val from *ptr and returns the old value
    C11AtomicFetchSub {
        /// Pointer to the atomic variable
        ptr: Box<Expr>,
        /// Value to subtract
        val: Box<Expr>,
        /// Memory ordering constant (0-5)
        order: Box<Expr>,
    },

    /// __c11_atomic_fetch_and(ptr, val, order)
    /// Atomically ANDs val with *ptr and returns the old value
    C11AtomicFetchAnd {
        /// Pointer to the atomic variable
        ptr: Box<Expr>,
        /// Value to AND
        val: Box<Expr>,
        /// Memory ordering constant (0-5)
        order: Box<Expr>,
    },

    /// __c11_atomic_fetch_or(ptr, val, order)
    /// Atomically ORs val with *ptr and returns the old value
    C11AtomicFetchOr {
        /// Pointer to the atomic variable
        ptr: Box<Expr>,
        /// Value to OR
        val: Box<Expr>,
        /// Memory ordering constant (0-5)
        order: Box<Expr>,
    },

    /// __c11_atomic_fetch_xor(ptr, val, order)
    /// Atomically XORs val with *ptr and returns the old value
    C11AtomicFetchXor {
        /// Pointer to the atomic variable
        ptr: Box<Expr>,
        /// Value to XOR
        val: Box<Expr>,
        /// Memory ordering constant (0-5)
        order: Box<Expr>,
    },

    /// __c11_atomic_thread_fence(order)
    /// Synchronization fence with given memory ordering
    C11AtomicThreadFence {
        /// Memory ordering constant (0-5)
        order: Box<Expr>,
    },

    /// __c11_atomic_signal_fence(order)
    /// Signal handler fence (compiler barrier only)
    C11AtomicSignalFence {
        /// Memory ordering constant (0-5)
        order: Box<Expr>,
    },
}

// OffsetOf Support (__builtin_offsetof)

/// A path element in __builtin_offsetof(type, path)
/// Supports member.path[index].field style paths
#[derive(Debug, Clone)]
pub enum OffsetOfPath {
    /// Field access: .field_name
    Field(StringId),
    /// Array index: [constant_expr] - evaluated at parse time
    Index(i64),
}

// Initializer List Support (C99)

/// A designator for struct field or array index in an initializer
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Designator {
    /// Field designator: .field_name
    Field(StringId),
    /// Index designator: [constant_expr] - evaluated at parse time
    Index(i64),
    /// GNU index range designator: `[lo ... hi] =`, both ends inclusive and
    /// evaluated at parse time. Kept apart from `Index` so that every match
    /// on a designator has to say what it does with a range, rather than
    /// silently treating one as its low endpoint.
    IndexRange(i64, i64),
    /// The member at this position in its structure or union's member list.
    /// Never written in source: the parser spells a positional element that
    /// continues a designator chain into an *anonymous* member this way
    /// ([`spell_out_designator_continuations`]), since that member has no
    /// name to designate it by.
    Member(usize),
}

/// A single element in an initializer list
#[derive(Debug, Clone)]
pub struct InitElement {
    /// Optional designator chain: .x, [0], .x[1].y, etc.
    /// Empty for positional initialization
    pub designators: Vec<Designator>,
    /// The initializer value (can be another InitList for nested)
    pub value: Box<Expr>,
}

/// Must `sizeof` of this type-name be computed at run time?
///
/// True exactly when the operand is a variable length array type in the sense
/// of C17 6.5.3.4p2, which is also the condition under which the operand is
/// *evaluated*. Three cases deliberately answer false:
///
/// - a type-name with no size expressions at all, which is every ordinary
///   `sizeof(T)`;
/// - a pointer to a variably-modified array. `sizeof(int(*)[n])` is the
///   pointer's size, and gcc does not evaluate `n` there either;
/// - an array of unknown size, as in `sizeof(int[][n])`, which is invalid C
///   anyway -- gcc rejects it as an incomplete type.
///
/// Five consumers need this same answer, so it is asked in one place: the
/// linearizer, both constant folders, `is_pure_expr` and `expr_is_runtime`.
pub fn sizeof_type_is_runtime(types: &TypeTable, typ: TypeId, dims: &[Expr]) -> bool {
    !dims.is_empty()
        && types.kind(typ) == TypeKind::Array
        && !types.is_incomplete_array(typ)
        && types.variable_array_levels(typ) > 0
        && types.total_vm_variable_levels(typ) == dims.len()
}

/// How many variable extents the type of `expr` has, counted as a
/// declarator's size expressions count them: every variable array level along
/// `expr`'s alternating array/pointer chain. Zero unless `expr` is rooted in
/// an object -- or a type-name's value ([`ExprKind::VmTypeName`]) -- declared
/// variably modified, since the extents' values are recorded with that
/// declaration and an expression reached any other way has nowhere to read
/// them from.
///
/// `typeof(expr)` names this many extents, and `sizeof` evaluates an operand
/// of array type that has any.
pub(crate) fn vm_extent_count(types: &TypeTable, symbols: &SymbolTable, expr: &Expr) -> usize {
    let Some(cur) = expr.typ else {
        return 0;
    };
    let levels = types.total_vm_variable_levels(cur);
    let declared_vm = expr
        .vm_index_base(types, &|root, _| {
            symbols.get(root).array_is_variably_modified
        })
        .is_some();
    if declared_vm {
        levels
    } else {
        0
    }
}

/// The elements of `elements` that brace elision gives to one `target_type`
/// slot, starting at `start` (C17 6.7.9p20): "only enough initializers from
/// the list are taken to account for the elements or members of the
/// subaggregate". That count is not the type's scalar count -- a string
/// literal fills a whole character array, and a braced list a whole
/// subaggregate -- so the slot is walked the way its own list would be,
/// member by member, each one taking one element or eliding further
/// ([`ObjectWalk`]). A designated element after the first stops the span:
/// it addresses the enclosing aggregate, not this slot.
///
/// A slot with no bound at its end -- a flexible array member, or a structure
/// ending in one -- takes every positional element left, as gcc does:
/// `static struct { int n; int a[]; } w = {1, 2, 3};` gives `a` both of the
/// last two.
///
/// The parser checking and sizing an initializer and the linearizer placing
/// its values all take elements this way. Counting scalar fields instead put
/// `{"abc", 7, {"de", 8}}` for two `struct { char s[4]; int n; }` members
/// entirely into the first.
pub fn brace_elision_span(
    types: &TypeTable,
    elements: &[InitElement],
    start: usize,
    target_type: TypeId,
) -> std::ops::Range<usize> {
    designated_span(types, elements, start, target_type, &[])
}

/// The elements that land in one subobject of type `slot_type` when the
/// element at `start` addresses it further by the designators `rest`: that
/// element, and the positional ones after it that continue inside the
/// subobject (C17 6.7.9p17) or elide braces into it (p20). With `rest`
/// empty this is [`brace_elision_span`]: `[1][0] = 5, 6` gives `pc[1][0]`
/// both values, as `[1] = 5, 6` gives them to `pc[1]`.
pub fn designated_span(
    types: &TypeTable,
    elements: &[InitElement],
    start: usize,
    slot_type: TypeId,
    rest: &[Designator],
) -> std::ops::Range<usize> {
    // Only a path needs the slot's name, and this walk keeps none.
    let slot = Subobject {
        index: 0,
        typ: slot_type,
        name: Designator::Index(0),
    };
    let end = ObjectWalk::new(types, elements).slot_end(start, &slot, rest, None);
    start..end.max((start + 1).min(elements.len()))
}

/// The designator naming the first subobject of `typ` a positional
/// element lands in -- index 0 of an array, the first initializable member
/// of a structure or union -- or `None` for a type with none.
pub fn first_subobject(types: &TypeTable, typ: TypeId) -> Option<Designator> {
    ObjectWalk::new(types, &[])
        .positional(typ, 0)
        .map(|slot| slot.name)
}

/// Where the brace list `elements`, initializing an object of type `typ`,
/// runs out of subobjects: `elements.len()` unless the list has excess
/// elements (C17 6.7.9p2), in which case the index of the first.
pub fn initializer_list_end(types: &TypeTable, elements: &[InitElement], typ: TypeId) -> usize {
    ObjectWalk::new(types, elements).level_end(0, typ, Level::list(elements))
}

/// Give every positional element that continues a designator chain the
/// chain that names where it lands (C17 6.7.9p17).
///
/// After `.a.x = 1` the next positional element initializes `a.y` -- the
/// subobject after the designated one, inside `a` -- and only when `a` is
/// exhausted does the list move on to the member after `a`. Every consumer
/// of an initializer keeps a cursor one level deep (the next member, the
/// next index), so this rewrites `{.a.x = 1, 2, 3}` to `{.a.x = 1, .a.y =
/// 2, 3}` once, in the parser, and the parser's checks, the array sizing
/// and the linearizer all see the landing place spelled out instead of each
/// tracking the current object at every depth. An element that only
/// continues an elided span stays positional: `.a[1] = 2, 3` already says
/// where the `3` goes.
pub fn spell_out_designator_continuations(
    types: &TypeTable,
    elements: &mut [InitElement],
    typ: TypeId,
) {
    let rewrites = {
        let mut walk = ObjectWalk::new(types, elements);
        walk.rewrites = Some(Vec::new());
        walk.level_end(0, typ, Level::list(elements));
        walk.rewrites.unwrap_or_default()
    };
    for (i, chain) in rewrites {
        elements[i].designators = chain;
    }
}

/// How one level of [`ObjectWalk`] reads its elements.
#[derive(Clone, Copy)]
struct Level<'d> {
    /// The designators of the level's first element, relative to the
    /// level's object.
    first: &'d [Designator],
    /// A brace list of its own: a designator repositions the cursor. An
    /// elided level ends at one instead -- it addresses the enclosing list.
    braced: bool,
    /// The path from the outermost list to this level's object, when one is
    /// known -- the levels a designator chain passes through.
    path: Option<&'d [Designator]>,
    /// Whether a positional element starting a subobject here is given its
    /// path: true in a level a designator chain entered.
    spell: bool,
}

impl<'d> Level<'d> {
    /// The outermost brace list of an initializer.
    fn list(elements: &'d [InitElement]) -> Self {
        Level {
            first: elements.first().map_or(&[][..], |e| &e.designators[..]),
            braced: true,
            path: Some(&[]),
            spell: false,
        }
    }
}

/// One subobject of an aggregate: its position among the aggregate's
/// subobjects, its type, and the designator that names it.
struct Subobject {
    index: usize,
    typ: TypeId,
    name: Designator,
}

/// The "current object" of C17 6.7.9p17-20, walked over a list of
/// initializer elements: each element lands in the subobject a designator
/// names or in the one after the last, and a brace-less value for an
/// aggregate subobject takes as many elements as that subobject's own
/// subobjects do.
///
/// The one statement of the rule, for brace elision ([`brace_elision_span`]),
/// excess elements ([`initializer_list_end`]) and designator continuation
/// ([`spell_out_designator_continuations`]).
struct ObjectWalk<'a> {
    types: &'a TypeTable,
    elements: &'a [InitElement],
    /// Chains for positional elements, collected when asked for.
    rewrites: Option<Vec<(usize, Vec<Designator>)>>,
}

impl<'a> ObjectWalk<'a> {
    fn new(types: &'a TypeTable, elements: &'a [InitElement]) -> Self {
        Self {
            types,
            elements,
            rewrites: None,
        }
    }

    /// Where the elements initializing an object of type `typ` from
    /// `elements[at..]` end, when its braces are elided: one element for a
    /// scalar, a braced list, or a value that initializes the whole object,
    /// and otherwise as many as its subobjects take in turn.
    fn elided_end(&mut self, at: usize, typ: TypeId) -> usize {
        let Some(first) = self.elements.get(at) else {
            return at;
        };
        if !is_brace_elision_candidate(self.types, first, typ) {
            return at + 1;
        }
        let level = Level {
            first: &[],
            braced: false,
            path: None,
            spell: false,
        };
        self.level_end(at, typ, level)
    }

    /// Where the elements from `elements[at..]` that the subobjects of the
    /// aggregate `typ` take end, following the cursor through designators.
    fn level_end(&mut self, at: usize, typ: TypeId, level: Level<'_>) -> usize {
        let elements = self.elements;
        let mut cursor = 0;
        let mut i = at;
        while i < elements.len() {
            let designators = if i == at {
                level.first
            } else {
                &elements[i].designators[..]
            };
            if i != at && !level.braced && !designators.is_empty() {
                break;
            }
            let (slot, rest) = match designators.split_first() {
                Some((d, _)) => {
                    let Some((slot, consumed)) = self.designated(typ, d) else {
                        i += 1; // reported where designators are checked
                        continue;
                    };
                    (slot, &designators[usize::from(consumed)..])
                }
                None => {
                    let Some(slot) = self.positional(typ, cursor) else {
                        break;
                    };
                    if let (true, Some(path)) = (level.spell, level.path) {
                        self.spell(i, path, &slot.name);
                    }
                    (slot, &[][..])
                }
            };
            let end = self.slot_end(i, &slot, rest, level.path);
            cursor = slot.index + 1;
            if end == i {
                // A zero-length subobject takes nothing; an array of them
                // never will.
                if matches!(self.types.kind(typ), TypeKind::Array | TypeKind::Vector) {
                    break;
                }
                continue;
            }
            i = end;
        }
        i
    }

    /// Where the elements for `slot` end, the first, at `at`, addressing it
    /// further by `rest`; `path` is the enclosing level's.
    fn slot_end(
        &mut self,
        at: usize,
        slot: &Subobject,
        rest: &[Designator],
        path: Option<&[Designator]>,
    ) -> usize {
        if rest.is_empty() {
            return self.elided_end(at, slot.typ);
        }
        if !matches!(
            self.types.kind(slot.typ),
            TypeKind::Array | TypeKind::Vector | TypeKind::Struct | TypeKind::Union
        ) {
            return at + 1;
        }
        // The slot's own path. A range `[lo ... hi]` is continued in its
        // last element alone, as gcc does: `[0 ... 1].x = 1, 2` gives the 2
        // to `[1].y`.
        let inner: Option<Vec<Designator>> = path.map(|p| {
            let mut p = p.to_vec();
            p.push(match &slot.name {
                Designator::IndexRange(_, hi) => Designator::Index(*hi),
                other => other.clone(),
            });
            p
        });
        let level = Level {
            first: rest,
            braced: false,
            path: inner.as_deref(),
            spell: true,
        };
        self.level_end(at, slot.typ, level)
    }

    /// Record that element `i` lands in the subobject `name` of `path`.
    fn spell(&mut self, i: usize, path: &[Designator], name: &Designator) {
        if let Some(rewrites) = self.rewrites.as_mut() {
            let mut chain = path.to_vec();
            chain.push(name.clone());
            rewrites.push((i, chain));
        }
    }

    /// The members of `typ` an element can land in, each with its position
    /// in the whole member list.
    fn members(
        &self,
        typ: TypeId,
    ) -> impl Iterator<Item = (usize, &'a crate::types::StructMember)> {
        let types: &'a TypeTable = self.types;
        types
            .composite(typ)
            .map_or(&[][..], |c| &c.members[..])
            .iter()
            .enumerate()
            .filter(|(_, m)| m.is_initializable())
    }

    /// The designator that names `member`, at `position` in its member
    /// list: its name, or -- for an anonymous member, which has none -- its
    /// position.
    fn member_name(position: usize, member: &crate::types::StructMember) -> Designator {
        if member.name == StringId::EMPTY {
            Designator::Member(position)
        } else {
            Designator::Field(member.name)
        }
    }

    /// The subobject at `cursor`, if `typ` has one there for a positional
    /// element. A union has one, its first member, and only before any
    /// member has been designated.
    fn positional(&self, typ: TypeId, cursor: usize) -> Option<Subobject> {
        match self.types.kind(typ) {
            TypeKind::Array | TypeKind::Vector => {
                let size = self.types.array_extent(typ).known();
                if size.is_some_and(|n| (cursor as u64) >= n.get()) {
                    return None;
                }
                Some(Subobject {
                    index: cursor,
                    typ: self.types.base_type(typ).unwrap_or(self.types.int_id),
                    name: Designator::Index(cursor as i64),
                })
            }
            TypeKind::Union if cursor > 0 => None,
            TypeKind::Struct | TypeKind::Union => {
                let (position, m) = self.members(typ).nth(cursor)?;
                Some(Subobject {
                    index: cursor,
                    typ: m.typ,
                    name: Self::member_name(position, m),
                })
            }
            _ => None,
        }
    }

    /// The subobject of `typ` the designator `d` names, and whether naming it
    /// used `d` up -- not when `d` names a member of an anonymous member,
    /// which is then the subobject, and is addressed by `d` in turn.
    fn designated(&self, typ: TypeId, d: &Designator) -> Option<(Subobject, bool)> {
        match (d, self.types.kind(typ)) {
            (
                Designator::Index(hi) | Designator::IndexRange(_, hi),
                TypeKind::Array | TypeKind::Vector,
            ) => {
                let slot = Subobject {
                    index: usize::try_from(*hi).ok()?,
                    typ: self.types.base_type(typ)?,
                    name: d.clone(),
                };
                Some((slot, true))
            }
            (Designator::Field(name), TypeKind::Struct | TypeKind::Union) => self
                .members(typ)
                .enumerate()
                .find_map(|(index, (position, m))| {
                    let direct = m.name == *name;
                    let within = !direct
                        && self.types.is_anonymous_aggregate(m)
                        && self.types.find_member(m.typ, *name).is_some();
                    (direct || within).then(|| {
                        let slot = Subobject {
                            index,
                            typ: m.typ,
                            name: Self::member_name(position, m),
                        };
                        (slot, direct)
                    })
                }),
            (Designator::Member(wanted), TypeKind::Struct | TypeKind::Union) => self
                .members(typ)
                .enumerate()
                .find(|(_, (position, _))| position == wanted)
                .map(|(index, (position, m))| {
                    let slot = Subobject {
                        index,
                        typ: m.typ,
                        name: Self::member_name(position, m),
                    };
                    (slot, true)
                }),
            _ => None,
        }
    }
}

/// Where one element of an array's initializer list lands, given the
/// `cursor` -- the index the next positional element takes -- which this
/// advances (C17 6.7.9p17-18, and GNU `[lo ... hi]`).
///
/// Answers the first and last index the element initializes, and the
/// position of the array's own designator among `designators`, if it has
/// one; what follows that is for the element itself. A range leaves the
/// cursor past its *high* endpoint, so a positional element after
/// `[0 ... 2] = 1` lands at 3.
///
/// The one statement of the rule: the parser sizing `int a[] = {...}` and
/// the linearizer placing the values each had a copy, one of them commented
/// as "a second, independent copy ... both have to know".
pub fn array_slot(designators: &[Designator], cursor: &mut i64) -> (i64, i64, Option<usize>) {
    for (pos, d) in designators.iter().enumerate() {
        let (lo, hi) = match d {
            Designator::Index(i) => (*i, *i),
            Designator::IndexRange(lo, hi) => (*lo, *hi),
            Designator::Field(_) | Designator::Member(_) => continue,
        };
        *cursor = hi + 1;
        return (lo, hi, Some(pos));
    }
    let at = *cursor;
    *cursor += 1;
    (at, at, None)
}

/// Does this initializer element initialize `target_type` by elided braces?
///
/// C17 6.7.9p20: a brace-less initializer for an aggregate member takes as
/// many elements from the enclosing list as the member's own subobjects do
/// ([`brace_elision_span`]). Deciding that needs both the AST element and the
/// type table, so the rule lives here where the linearizer (which places the
/// values) and the parser (which checks them, and sizes an incomplete array
/// by them) can each ask it. Two answers to this question is how `int
/// a[][2] = {1,2,3,4}` came to be stored as two rows and sized as four.
///
/// The element's designators are the caller's business: they say *which*
/// subobject the element lands in, and this answers for that subobject --
/// so `[2] = "cd", 3` elides into the third `struct { char s[4]; int n; }`
/// exactly as a positional `"cd", 3` would (6.7.9p20 applies to any
/// initializer of a subaggregate, designated or not).
pub fn is_brace_elision_candidate(
    types: &TypeTable,
    element: &InitElement,
    target_type: TypeId,
) -> bool {
    let target_is_aggregate = matches!(
        types.kind(target_type),
        TypeKind::Array | TypeKind::Vector | TypeKind::Struct | TypeKind::Union
    );
    if !target_is_aggregate {
        return false;
    }
    if matches!(element.value.kind, ExprKind::InitList { .. }) {
        return false;
    }
    // A string literal initializes a character array directly (C17
    // 6.7.9p14-15). For a structure, a union, or an array of non-integers
    // it is just the first element of an elided list -- `struct { char
    // s[4]; int n; }` takes `"abc", 7`, the string going to `s`. Exempting
    // every string literal gave it the whole structure, and the `7` to
    // whatever came next.
    //
    // An array of integers the literal does not suit -- `unsigned s[3]`
    // for an `int`-based `L"ab"`, or `short s[3]` for `"ab"` -- is still
    // where gcc puts the string, and rejects it there. Eliding braces
    // instead would make the string a pointer stored into `s[0]`, which is
    // only a warning, so the mismatch would compile.
    if element.value.is_string_literal()
        && types.kind(target_type) == TypeKind::Array
        && types
            .base_type(target_type)
            .is_some_and(|e| types.is_integer(e))
    {
        return false;
    }
    // An element that is already an expression of the target's own type
    // initializes the whole aggregate by itself (C17 6.7.9p13). Eliding
    // braces around it hands it to the first scalar member and the
    // elements after it to the rest, so `struct P a[2] = {p, p};` put both
    // structs into a[0] and left a[1] uninitialized -- then assigned a
    // struct where a scalar field was expected, producing garbage.
    if let Some(elem_typ) = element.value.typ {
        let elem_kind = types.kind(elem_typ);
        if matches!(elem_kind, TypeKind::Struct | TypeKind::Union)
            && elem_kind == types.kind(target_type)
            && types.byte_size(elem_typ) == types.byte_size(target_type)
        {
            return false;
        }
        // Likewise a GNU vector value for a vector.
        if types.is_vector(elem_typ) && types.is_vector(target_type) {
            return false;
        }
    }
    true
}

// Test-only helper constructors for AST nodes
#[cfg(test)]
impl Expr {
    /// Create an integer literal (typed as int) - no position (for tests/internal use)
    pub fn int(value: i64, types: &TypeTable) -> Self {
        Expr::typed_unpositioned(ExprKind::IntLit(value), types.int_id)
    }

    /// Create a variable reference with resolved symbol (untyped) - no position
    pub fn var(symbol: SymbolId) -> Self {
        Expr::new_unpositioned(ExprKind::Ident(symbol))
    }

    /// Create a variable reference with resolved symbol and type - no position
    pub fn var_typed(symbol: SymbolId, typ: TypeId) -> Self {
        Expr::typed_unpositioned(ExprKind::Ident(symbol), typ)
    }

    /// Create a binary expression (using TypeTable for type inference)
    pub fn binary(op: BinaryOp, left: Expr, right: Expr, types: &TypeTable) -> Self {
        // Derive type from operands - comparisons return int, arithmetic uses left type
        let result_type = match op {
            BinaryOp::Lt
            | BinaryOp::Gt
            | BinaryOp::Le
            | BinaryOp::Ge
            | BinaryOp::Eq
            | BinaryOp::Ne
            | BinaryOp::LogAnd
            | BinaryOp::LogOr => types.int_id,
            _ => left.typ.unwrap_or(types.int_id),
        };
        let pos = left.pos;
        Expr::typed(
            ExprKind::Binary {
                op,
                left: Box::new(left),
                right: Box::new(right),
            },
            result_type,
            pos,
        )
    }

    /// Create a unary expression
    pub fn unary(op: UnaryOp, operand: Expr, types: &TypeTable) -> Self {
        let result_type = match op {
            UnaryOp::Not => types.int_id,
            _ => operand.typ.unwrap_or(types.int_id),
        };
        let pos = operand.pos;
        Expr::typed(
            ExprKind::Unary {
                op,
                operand: Box::new(operand),
            },
            result_type,
            pos,
        )
    }

    /// Create an assignment (result type is target type)
    pub fn assign(target: Expr, value: Expr, types: &TypeTable) -> Self {
        let result_type = target.typ.unwrap_or(types.int_id);
        let pos = target.pos;
        Expr::typed(
            ExprKind::Assign {
                op: AssignOp::Assign,
                target: Box::new(target),
                value: Box::new(value),
            },
            result_type,
            pos,
        )
    }

    /// Create a function call (returns int by default - proper type needs evaluation)
    pub fn call(func: Expr, args: Vec<Expr>, types: &TypeTable) -> Self {
        let pos = func.pos;
        Expr::typed(
            ExprKind::Call {
                func: Box::new(func),
                args,
                binding: CalleeBinding::Declared,
                known: None,
            },
            types.int_id,
            pos,
        )
    }
}

/// Which definition a direct call by name reaches.
///
/// Almost always the one the name denotes. The exception is a library
/// function spelled `__builtin_X`: gcc takes that to mean the library's `X`
/// and never an inline definition of `X` in this unit, and glibc's fortify
/// headers are built on it -- an `always_inline` `extern inline` `memcpy`
/// wrapper whose body is a call to `__builtin___memcpy_chk`, or a `strncpy`
/// wrapper around `__builtin_strncpy`. Binding that call to the wrapper made
/// the wrapper call itself, so it was never inlined, and `always_inline`
/// turned that into a rejected program.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum CalleeBinding {
    /// Whatever the name denotes, a definition in this unit included.
    #[default]
    Declared,
    /// The external library function of that name. Never inlined and never
    /// a recursive call; the linker, not this unit, supplies the body.
    Library,
}

// Inline Assembly Support (GCC Extended Asm)

/// An operand in an inline assembly statement
/// Format: [name] "constraint" (expr)
#[derive(Debug, Clone)]
pub struct AsmOperand {
    /// Optional symbolic name for the operand (e.g., [result])
    pub name: Option<StringId>,
    /// Constraint string (e.g., "=r", "+m", "r")
    pub constraint: String,
    /// The C expression (lvalue for outputs, rvalue for inputs)
    pub expr: Expr,
}

/// Which declaration of a label name a label or a jump means.
///
/// A label is the function's unless a GNU `__label__` declaration at the
/// head of an enclosing block or statement expression names it, which makes
/// it local to that block and shadows any outer label of the same name.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum LabelScope {
    /// An ordinary label, whose scope is the whole function (C17 6.2.1p3).
    Function,
    /// A label declared by `__label__`. Each declaration gets its own
    /// number, unique within the translation unit, so two expansions of one
    /// macro declare two different labels.
    Local(u32),
}

/// A label's identity: its spelling and the declaration it resolves to.
///
/// Resolved by the parser, which alone sees which `__label__` declarations
/// are in force; every later consumer keys labels by this rather than by
/// the spelling.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct LabelId {
    /// The label as written.
    pub name: StringId,
    /// Which declaration of `name` it is.
    pub scope: LabelScope,
}

impl LabelId {
    /// An ordinary function-scope label.
    pub fn function(name: StringId) -> Self {
        LabelId {
            name,
            scope: LabelScope::Function,
        }
    }
}

/// One label of a [`Stmt::Labeled`] (C17 6.8.1).
#[derive(Debug, Clone)]
pub enum Label {
    /// `name:`, the target of a `goto`.
    Named { label: LabelId, pos: Position },

    /// Case label: `case expr:`, or the GNU range `case lo ... hi:`.
    ///
    /// The second endpoint is `None` for an ordinary label. A range is *not*
    /// expanded into individual labels: `case 0 ... 1000000:` is legal and
    /// compiles in GCC, and each label costs a basic block and a compare here.
    Case(Expr, Option<Expr>),

    /// `default:`
    Default(Position),
}

// Statements

/// A statement in the AST
#[derive(Debug, Clone)]
pub enum Stmt {
    /// Empty statement: ;
    Empty,

    /// Expression statement: expr;
    Expr(Expr),

    /// Compound statement (block): { ... }
    Block(Vec<BlockItem>),

    /// If statement: if (cond) then_stmt [else else_stmt]
    If {
        cond: Expr,
        then_stmt: Box<Stmt>,
        else_stmt: Option<Box<Stmt>>,
    },

    /// While loop: while (cond) body
    While { cond: Expr, body: Box<Stmt> },

    /// Do-while loop: do body while (cond);
    DoWhile { body: Box<Stmt>, cond: Expr },

    /// For loop: for (init; cond; post) body
    For {
        init: Option<ForInit>,
        cond: Option<Expr>,
        post: Option<Expr>,
        body: Box<Stmt>,
    },

    /// Return statement: return [expr];
    Return(Option<Expr>),

    /// Break statement
    ///
    /// The five jump and label statements carry a `Position` where the rest of
    /// `Stmt` does not. Their diagnostics have no other anchor: an expression
    /// statement can borrow `Expr::pos`, but `break;` contains nothing, and the
    /// linearizer's `current_pos` names the last *expression* lowered -- some
    /// earlier line. A whole-body pre-pass, which is where the jump constraints
    /// are checked, sees only the function's own position.
    Break(Position),

    /// Continue statement
    Continue(Position),

    /// Goto statement: goto label;
    Goto { label: LabelId, pos: Position },

    /// GNU computed goto: `goto *expr;`. The operand is a label address
    /// produced by [`ExprKind::LabelAddr`], though C says only that it is a
    /// `void *`, so any pointer expression parses here.
    GotoIndirect { target: Expr, pos: Position },

    /// Switch statement: switch (expr) { cases }
    Switch { expr: Expr, body: Box<Stmt> },

    /// A labeled statement (C17 6.8.1): the labels written in front of a
    /// statement, in source order, and the statement itself.
    ///
    /// The labels carry their statement because 6.8.1 makes a labeled
    /// statement *one* statement. Holding a label as a flat sibling marker
    /// worked inside a compound statement and nowhere else: in
    /// `switch (c) case 1: if (d) case 2: case 3: f();` the `if` took the
    /// bare `case 2:` as its whole then-branch, and `case 3: f();` fell out
    /// of the switch entirely.
    ///
    /// A run of labels is one list rather than a chain of statements each
    /// labelling the next. The grammar nests them, but nothing gives the
    /// nesting a meaning, and a chain made every walk of the tree -- the
    /// parser's, the linearizer's, the destructor's -- recurse once per
    /// label: a generated `switch` with tens of thousands of consecutive
    /// `case` labels overflowed the compiler's stack. So `labels` is never
    /// empty, and `stmt` is never itself `Labeled`.
    Labeled { labels: Vec<Label>, stmt: Box<Stmt> },

    /// Inline assembly statement (GCC extended asm)
    /// Format: asm [volatile] [goto] ( "template" : outputs : inputs : clobbers [: goto_labels] );
    Asm {
        /// Where the statement starts: a diagnostic about a statement with no
        /// operand to borrow a position from is reported here.
        pos: Position,
        /// The assembly template string with %0, %1, etc. placeholders
        template: String,
        /// Output operands: [name] "=constraint" (lvalue)
        outputs: Vec<AsmOperand>,
        /// Input operands: [name] "constraint" (rvalue)
        inputs: Vec<AsmOperand>,
        /// Clobber list: registers and special values ("memory", "cc")
        clobbers: Vec<String>,
        /// Goto labels for asm goto (4th colon): labels the asm can jump to
        goto_labels: Vec<LabelId>,
    },
}

/// Initializer for a for loop (can be declaration or expression)
#[derive(Debug, Clone)]
pub enum ForInit {
    /// Declaration: for (int i = 0; ...)
    Declaration(Declaration),
    /// Expression: for (i = 0; ...)
    Expression(Expr),
}

/// An item in a compound statement (block)
#[derive(Debug, Clone)]
pub enum BlockItem {
    Declaration(Declaration),
    Statement(Box<Stmt>),
}

/// A node visited during an exhaustive AST walk of a statement or expression.
#[derive(Debug, Clone, Copy)]
pub enum AstVisit<'a> {
    Decl(&'a InitDeclarator),
    Expr(&'a Expr),
}

impl Stmt {
    /// Walk every expression and local declarator inside `self` exhaustively,
    /// covering all `Stmt` and `ExprKind` variants (including `StmtExpr`, `Asm`
    /// operands, and declaration initializers).
    pub fn walk(&self, visit: &mut impl FnMut(AstVisit<'_>)) {
        match self {
            Stmt::Empty | Stmt::Break(_) | Stmt::Continue(_) | Stmt::Goto { .. } => {}
            Stmt::Expr(expr) => expr.walk_nodes(visit),
            Stmt::Block(items) => {
                for item in items {
                    match item {
                        BlockItem::Statement(s) => s.walk(visit),
                        BlockItem::Declaration(decl) => {
                            for d in &decl.declarators {
                                visit(AstVisit::Decl(d));
                                for sz in &d.vla_sizes {
                                    sz.walk_nodes(visit);
                                }
                                if let Some(init) = &d.init {
                                    init.walk_nodes(visit);
                                }
                            }
                        }
                    }
                }
            }
            Stmt::If {
                cond,
                then_stmt,
                else_stmt,
            } => {
                cond.walk_nodes(visit);
                then_stmt.walk(visit);
                if let Some(else_s) = else_stmt {
                    else_s.walk(visit);
                }
            }
            Stmt::While { cond, body } => {
                cond.walk_nodes(visit);
                body.walk(visit);
            }
            Stmt::DoWhile { body, cond } => {
                body.walk(visit);
                cond.walk_nodes(visit);
            }
            Stmt::For {
                init,
                cond,
                post,
                body,
            } => {
                if let Some(i) = init {
                    match i {
                        ForInit::Expression(e) => e.walk_nodes(visit),
                        ForInit::Declaration(d) => {
                            for decl in &d.declarators {
                                visit(AstVisit::Decl(decl));
                                for sz in &decl.vla_sizes {
                                    sz.walk_nodes(visit);
                                }
                                if let Some(init_expr) = &decl.init {
                                    init_expr.walk_nodes(visit);
                                }
                            }
                        }
                    }
                }
                if let Some(c) = cond {
                    c.walk_nodes(visit);
                }
                if let Some(p) = post {
                    p.walk_nodes(visit);
                }
                body.walk(visit);
            }
            Stmt::Return(expr) => {
                if let Some(e) = expr {
                    e.walk_nodes(visit);
                }
            }
            Stmt::GotoIndirect { target, .. } => {
                target.walk_nodes(visit);
            }
            Stmt::Switch { expr, body } => {
                expr.walk_nodes(visit);
                body.walk(visit);
            }
            Stmt::Labeled { labels, stmt } => {
                for label in labels {
                    if let Label::Case(expr, high) = label {
                        expr.walk_nodes(visit);
                        if let Some(high) = high {
                            high.walk_nodes(visit);
                        }
                    }
                }
                stmt.walk(visit);
            }
            Stmt::Asm {
                outputs, inputs, ..
            } => {
                for op in outputs {
                    op.expr.walk_nodes(visit);
                }
                for op in inputs {
                    op.expr.walk_nodes(visit);
                }
            }
        }
    }

    /// Walk every expression inside `self` exhaustively.
    pub fn walk_exprs(&self, on_expr: &mut impl FnMut(&Expr)) {
        self.walk(&mut |node| {
            if let AstVisit::Expr(e) = node {
                on_expr(e);
            }
        });
    }
}

impl Expr {
    /// Walk `self` and every nested expression and statement-expression item
    /// exhaustively via [`Expr::operands`].
    pub fn walk_nodes(&self, visit: &mut impl FnMut(AstVisit<'_>)) {
        visit(AstVisit::Expr(self));
        if let ExprKind::StmtExpr { stmts, result } = &self.kind {
            for item in stmts {
                match item {
                    BlockItem::Statement(s) => s.walk(visit),
                    BlockItem::Declaration(decl) => {
                        for d in &decl.declarators {
                            visit(AstVisit::Decl(d));
                            for sz in &d.vla_sizes {
                                sz.walk_nodes(visit);
                            }
                            if let Some(init) = &d.init {
                                init.walk_nodes(visit);
                            }
                        }
                    }
                }
            }
            result.walk_nodes(visit);
            return;
        }
        for child in self.operands() {
            child.walk_nodes(visit);
        }
    }
}

// Label containment
//
// A constant condition lets `?:` drop the arm it does not take -- unless that
// arm defines a label. A statement expression can hold one, and a computed
// `goto` can reach it from outside (compile/pr17913: `1 ? 1 : ({ a: 1; })`
// with `&&a` taken elsewhere). Dropping the arm dropped the label, and the
// function then failed with "label 'a' used but not defined". GCC asks the
// same question of a dead arm before it folds one (`contains_label_p`).

impl Expr {
    /// Whether a label is defined anywhere inside this expression. Only a
    /// statement expression can hold one, at any depth.
    pub fn defines_label(&self) -> bool {
        match &self.kind {
            ExprKind::StmtExpr { stmts, result } => {
                stmts.iter().any(BlockItem::defines_label) || result.defines_label()
            }
            _ => self.operands().into_iter().any(Expr::defines_label),
        }
    }

    /// Peel index steps off this expression to reach the object being indexed,
    /// returning it with the number of steps that separate them.
    ///
    /// `b` gives depth 0, `b[i]` gives 1, `b[i][j]` gives 2. A dereference is
    /// an index step too -- 6.5.2.1p2 defines `E1[E2]` as `(*((E1)+(E2)))`,
    /// so `*p` and `p[0]` are the same expression. Counting only `Index`
    /// meant the extents were carried on the way in and dropped on the way
    /// out: `p[0][i][j]` indexed correctly while `(*p)[i][j]` used a stride
    /// of zero, and `sizeof(*p)` answered 0.
    ///
    /// `&` takes a step back out: `&*p` is `p` again, and `&v` is -1, one
    /// step above the VLA `v` -- a pointer to the whole of it.
    ///
    /// Anything that is not an identifier -- or a type-name's value,
    /// [`ExprKind::VmTypeName`] -- under such a chain has no recorded
    /// extents, so it yields None and the caller falls back to the
    /// compile-time size.
    /// Propagates through indexing (including commutative `i[a]`), `*`, `&`,
    /// `++`/`--`, pointer `+`/`-`, `?:`, Elvis, comma, assignment, statement
    /// expressions, calls, and VM-preserving casts. `is_vm_sym` receives
    /// `(symbol, depth)` and identifies symbols that actually own usable
    /// variably modified extents at that `depth`, so non-VM arms or arms with
    /// an incomplete `[]` array at the queried level (such as `i ? qi : qv`)
    /// fall through to the complete VM arm.
    pub(crate) fn vm_index_base(
        &self,
        types: &TypeTable,
        is_vm_sym: &impl Fn(SymbolId, isize) -> bool,
    ) -> Option<(SymbolId, isize)> {
        match self.vm_index_base_any(types, &|base, d| match base {
            VmBase::Symbol(sym) => is_vm_sym(sym, d),
            VmBase::Expr(_) => false,
        })? {
            (VmBase::Symbol(sym), depth) => Some((sym, depth)),
            (VmBase::Expr(_), _) => unreachable!(),
        }
    }

    /// Like [`Self::vm_index_base`], but also consults `is_vm_base` at
    /// `Conditional` / `CondElvis` nodes (`VmBase::Expr`) so a conditional
    /// whose arms were merged into shared runtime dimension slots resolves to
    /// the dynamically selected branch's extent rather than statically picking
    /// one arm.
    pub(crate) fn vm_index_base_any(
        &self,
        types: &TypeTable,
        is_vm_base: &impl Fn(VmBase, isize) -> bool,
    ) -> Option<(VmBase, isize)> {
        self.vm_index_base_from(types, 0, is_vm_base)
    }

    fn vm_index_base_from(
        &self,
        types: &TypeTable,
        mut depth: isize,
        is_vm_base: &impl Fn(VmBase, isize) -> bool,
    ) -> Option<(VmBase, isize)> {
        let mut cur = self;
        loop {
            match &cur.kind {
                ExprKind::Ident(symbol_id)
                | ExprKind::VmTypeName {
                    symbol: symbol_id, ..
                } => {
                    let base = VmBase::Symbol(*symbol_id);
                    return is_vm_base(base, depth).then_some((base, depth));
                }
                ExprKind::Index { array, index } => {
                    depth += 1;
                    let array_is_ptr = array.typ.is_some_and(|t| {
                        matches!(types.kind(t), TypeKind::Pointer | TypeKind::Array)
                    });
                    cur = if array_is_ptr { array } else { index };
                }
                ExprKind::Unary {
                    op: UnaryOp::Deref,
                    operand,
                } => {
                    // Dereferencing a function designator (`*f`, `**fp`) is a
                    // no-op in C17 6.3.2.1p4; only pointer dereferences step
                    // down a level.
                    if operand
                        .typ
                        .is_none_or(|t| types.kind(t) != TypeKind::Function)
                    {
                        depth += 1;
                    }
                    cur = operand;
                }
                ExprKind::Call { func, .. } => {
                    // Calling a function steps across its `Function` return
                    // type; calling a function pointer also implicitly
                    // dereferences the pointer first.
                    let callee_is_ptr =
                        func.typ.is_some_and(|t| types.kind(t) == TypeKind::Pointer);
                    depth += if callee_is_ptr { 2 } else { 1 };
                    cur = func;
                }
                ExprKind::Unary {
                    op: UnaryOp::AddrOf,
                    operand,
                } => {
                    depth -= 1;
                    cur = operand;
                }
                ExprKind::Unary {
                    op: UnaryOp::PreInc | UnaryOp::PreDec,
                    operand,
                }
                | ExprKind::PostInc(operand)
                | ExprKind::PostDec(operand) => {
                    cur = operand;
                }
                // `p + i`, `i + p`, `p - i`: follow the pointer/array operand.
                // Pointer difference `p - q` yields an integer, not a VM pointer.
                ExprKind::Binary {
                    op: BinaryOp::Add | BinaryOp::Sub,
                    left,
                    right,
                } => {
                    let result_is_ptr = cur.typ.is_some_and(|t| {
                        matches!(types.kind(t), TypeKind::Pointer | TypeKind::Array)
                    });
                    if !result_is_ptr {
                        return None;
                    }
                    let left_is_ptr = left.typ.is_some_and(|t| {
                        matches!(types.kind(t), TypeKind::Pointer | TypeKind::Array)
                    });
                    cur = if left_is_ptr { left } else { right };
                }
                ExprKind::Conditional {
                    then_expr,
                    else_expr,
                    ..
                } => {
                    let expr_base = VmBase::Expr(cur as *const Expr as usize);
                    if is_vm_base(expr_base, depth) {
                        return Some((expr_base, depth));
                    }
                    if let Some(found) = then_expr.vm_index_base_from(types, depth, is_vm_base) {
                        return Some(found);
                    }
                    if let Some(found) = else_expr.vm_index_base_from(types, depth, is_vm_base) {
                        return Some(found);
                    }
                    return None;
                }
                ExprKind::CondElvis { cond, else_expr } => {
                    let expr_base = VmBase::Expr(cur as *const Expr as usize);
                    if is_vm_base(expr_base, depth) {
                        return Some((expr_base, depth));
                    }
                    if let Some(found) = cond.vm_index_base_from(types, depth, is_vm_base) {
                        return Some(found);
                    }
                    if let Some(found) = else_expr.vm_index_base_from(types, depth, is_vm_base) {
                        return Some(found);
                    }
                    return None;
                }
                ExprKind::Comma(exprs) => {
                    cur = exprs.last()?;
                }
                ExprKind::Assign { target, value, .. } => {
                    if let Some(found) = target.vm_index_base_from(types, depth, is_vm_base) {
                        return Some(found);
                    }
                    if let Some(found) = value.vm_index_base_from(types, depth, is_vm_base) {
                        return Some(found);
                    }
                    return None;
                }
                ExprKind::StmtExpr { result, .. } => {
                    cur = result;
                }
                ExprKind::Cast { cast_type, expr } => {
                    // Only propagate through a cast whose target type is still
                    // variably modified (e.g. qualifier casts); casting to a
                    // non-VM pointer such as `int *` drops the VM extents.
                    if types.total_vm_variable_levels(*cast_type) > 0 {
                        cur = expr;
                    } else {
                        return None;
                    }
                }
                _ => return None,
            }
        }
    }

    /// Every expression this one directly contains, apart from the statements
    /// of a statement expression, which are not expressions.
    pub fn operands(&self) -> Vec<&Expr> {
        use ExprKind as K;
        match &self.kind {
            K::IntLit(_)
            | K::Int128Lit(_)
            | K::FloatLit(_)
            | K::CharLit(_)
            | K::StringLit(_)
            | K::WideStringLit(_)
            | K::Utf16StringLit(_)
            | K::Utf32StringLit(_)
            | K::Ident(_)
            | K::FuncName
            | K::VmTypedefExtent(..)
            | K::VmObjectExtent(..)
            | K::AlignofType(_)
            | K::LabelAddr(_)
            | K::VaArgPack
            | K::VaArgPackLen
            | K::Unreachable
            | K::Trap
            | K::UnwindInit
            | K::StackSave
            | K::FrameAddress { .. }
            | K::ReturnAddress { .. }
            | K::OffsetOf { .. } => Vec::new(),
            K::StmtExpr { result, .. } => vec![result],
            K::RangeValue { value, .. } => vec![value],
            K::ConvertVector { value } => vec![value],
            K::VectorShuffle {
                first,
                second,
                selector,
            } => {
                let mut v: Vec<&Expr> = vec![first];
                v.extend(second.as_deref());
                if let ShuffleSelector::Mask(mask) = selector {
                    v.push(mask);
                }
                v
            }
            K::VmTypeName { dims, expr, .. } => dims.iter().chain([&**expr]).collect(),
            K::Unary { operand: a, .. }
            | K::PostInc(a)
            | K::PostDec(a)
            | K::Member { expr: a, .. }
            | K::Arrow { expr: a, .. }
            | K::Cast { expr: a, .. }
            | K::SizeofExpr(a)
            | K::AlignofExpr(a)
            | K::VaStart { ap: a, .. }
            | K::VaArg { ap: a, .. }
            | K::VaEnd { ap: a }
            | K::ConstantP(a)
            | K::ObjectSize { ptr: a, .. }
            | K::Bswap16 { arg: a }
            | K::Bswap32 { arg: a }
            | K::Bswap64 { arg: a }
            | K::Ctz { arg: a }
            | K::Ctzl { arg: a }
            | K::Ctzll { arg: a }
            | K::Clz { arg: a }
            | K::Clzl { arg: a }
            | K::Clzll { arg: a }
            | K::Clrsb { arg: a }
            | K::Clrsbl { arg: a }
            | K::Clrsbll { arg: a }
            | K::Popcount { arg: a }
            | K::Popcountl { arg: a }
            | K::Popcountll { arg: a }
            | K::Alloca { size: a }
            | K::StackRestore { ptr: a }
            | K::ClearPadding { ptr: a, .. }
            | K::FpTest { arg: a, .. }
            | K::Setjmp { env: a, .. }
            | K::C11AtomicThreadFence { order: a }
            | K::C11AtomicSignalFence { order: a } => vec![a],
            K::Binary {
                left: a, right: b, ..
            }
            | K::Assign {
                target: a,
                value: b,
                ..
            }
            | K::CondElvis {
                cond: a,
                else_expr: b,
            }
            | K::Index { array: a, index: b }
            | K::VaCopy { dest: a, src: b }
            | K::FpCompare { lhs: a, rhs: b, .. }
            | K::BuiltinComplex { real: a, imag: b }
            | K::Longjmp { env: a, val: b, .. }
            | K::C11AtomicInit { ptr: a, val: b }
            | K::C11AtomicLoad { ptr: a, order: b } => vec![a, b],
            K::Conditional {
                cond: a,
                then_expr: b,
                else_expr: c,
            } => vec![a, b, c],
            K::CheckedArith { a, b, dest, .. } => vec![a, b, dest.expr()],
            K::GnuAtomicRmw {
                ptr: a,
                val: b,
                order: c,
                ..
            }
            | K::GnuAtomicCas {
                ptr: a,
                expected: b,
                desired: c,
                ..
            }
            | K::C11AtomicStore {
                ptr: a,
                val: b,
                order: c,
            }
            | K::C11AtomicExchange {
                ptr: a,
                val: b,
                order: c,
            }
            | K::C11AtomicFetchAdd {
                ptr: a,
                val: b,
                order: c,
            }
            | K::C11AtomicFetchSub {
                ptr: a,
                val: b,
                order: c,
            }
            | K::C11AtomicFetchAnd {
                ptr: a,
                val: b,
                order: c,
            }
            | K::C11AtomicFetchOr {
                ptr: a,
                val: b,
                order: c,
            }
            | K::C11AtomicFetchXor {
                ptr: a,
                val: b,
                order: c,
            } => vec![a, b, c],
            K::C11AtomicCompareExchangeStrong {
                ptr,
                expected,
                desired,
                succ_order,
                fail_order,
            }
            | K::C11AtomicCompareExchangeWeak {
                ptr,
                expected,
                desired,
                succ_order,
                fail_order,
            } => vec![ptr, expected, desired, succ_order, fail_order],
            K::Call { func, args, .. } => std::iter::once(&**func).chain(args).collect(),
            K::Comma(exprs)
            | K::SizeofType(_, exprs)
            | K::InlineLibraryCall { args: exprs, .. }
            | K::MachineBuiltin { args: exprs, .. } => exprs.iter().collect(),
            K::FpClassify { classes, arg } => {
                classes.iter().chain(std::iter::once(&**arg)).collect()
            }
            K::CompoundLiteral { elements, .. } | K::InitList { elements } => {
                elements.iter().map(|e| &*e.value).collect()
            }
        }
    }
}

impl BlockItem {
    /// Whether a label is defined anywhere inside this block item.
    pub fn defines_label(&self) -> bool {
        match self {
            BlockItem::Declaration(decl) => decl.defines_label(),
            BlockItem::Statement(stmt) => stmt.defines_label(),
        }
    }
}

impl Declaration {
    /// Whether a label is defined inside one of this declaration's
    /// initializers or array extents.
    pub fn defines_label(&self) -> bool {
        self.declarators.iter().any(|d| {
            d.init.as_ref().is_some_and(Expr::defines_label)
                || d.vla_sizes.iter().any(Expr::defines_label)
        })
    }
}

impl Stmt {
    /// Whether a label is defined anywhere inside this statement, including
    /// inside a statement expression in one of its expressions. `case` and
    /// `default` labels do not count: they belong to a switch, and nothing
    /// outside a statement expression may jump into one.
    pub fn defines_label(&self) -> bool {
        match self {
            Stmt::Labeled { labels, stmt } => {
                labels.iter().any(|l| matches!(l, Label::Named { .. })) || stmt.defines_label()
            }
            Stmt::Empty
            | Stmt::Break(_)
            | Stmt::Continue(_)
            | Stmt::Goto { .. }
            | Stmt::Return(None) => false,
            Stmt::Expr(e) | Stmt::Return(Some(e)) | Stmt::GotoIndirect { target: e, .. } => {
                e.defines_label()
            }
            Stmt::Block(items) => items.iter().any(BlockItem::defines_label),
            Stmt::If {
                cond,
                then_stmt,
                else_stmt,
            } => {
                cond.defines_label()
                    || then_stmt.defines_label()
                    || else_stmt.as_ref().is_some_and(|s| s.defines_label())
            }
            Stmt::While { cond, body } | Stmt::DoWhile { body, cond } => {
                cond.defines_label() || body.defines_label()
            }
            Stmt::For {
                init,
                cond,
                post,
                body,
            } => {
                let init_defines = match init {
                    Some(ForInit::Declaration(decl)) => decl.defines_label(),
                    Some(ForInit::Expression(e)) => e.defines_label(),
                    None => false,
                };
                init_defines
                    || cond.as_ref().is_some_and(Expr::defines_label)
                    || post.as_ref().is_some_and(Expr::defines_label)
                    || body.defines_label()
            }
            Stmt::Switch { expr, body } => expr.defines_label() || body.defines_label(),
            Stmt::Asm {
                outputs, inputs, ..
            } => outputs.iter().chain(inputs).any(|o| o.expr.defines_label()),
        }
    }
}

// Declarations

/// A declaration
#[derive(Debug, Clone)]
pub struct Declaration {
    /// List of declarators
    pub declarators: Vec<InitDeclarator>,
}

/// How a symbol is emitted, as asked for by attributes.
///
/// These four were parsed and discarded before, while `__has_attribute`
/// answered 1 for all of them -- so a program could test for them, be told
/// yes, and get none of the behaviour. They are here rather than in
/// `FunctionAttrs` because a variable can carry them too.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct SymbolAttrs {
    /// `weak`: emit `.weak` instead of `.globl`, so another definition wins
    /// and an unresolved reference is null rather than a link error.
    pub weak: bool,
    /// `used`: keep the symbol even when nothing references it.
    pub used: bool,
    /// `section("name")`: place it there instead of the section its
    /// initializer would choose.
    pub section: Option<String>,
    /// `visibility("...")`: ELF visibility, verbatim -- "default", "hidden",
    /// "protected" or "internal".
    pub visibility: Option<crate::token::preprocess::SymbolVisibility>,
    /// `alias("target")` or `ifunc("resolver")`: this declaration is not a
    /// reference to storage defined elsewhere but a name for a symbol this
    /// translation unit defines. Becomes an `ir::SymbolAlias`, never a
    /// definition or an extern reference of its own.
    pub alias: Option<AliasAttr>,
    /// `cleanup(fn)`: the function to call with the variable's address when
    /// it leaves scope. Only ever read off a pending declarator: the parser
    /// turns it into [`InitDeclarator::cleanup`] for an automatic variable
    /// and drops it with a warning from anything else, so no symbol is ever
    /// emitted carrying it.
    pub cleanup: Option<SymbolId>,
    /// `uninitialized`: an automatic variable `-ftrivial-auto-var-init`
    /// leaves as C does, uninitialized.
    pub uninitialized: bool,
    /// `warning("msg")` and `error("msg")`: what to say of each call to the
    /// function that survives optimization. Carried with the symbol's
    /// attributes because, as in gcc, one written on any declaration of the
    /// name -- before or after a call, at block scope too -- applies to every
    /// call; `opt::report_attribute_calls` reads them.
    pub call_diagnostics: CallDiagnostics,
    /// `tls_model("...")`: the access model of a thread-local, which gcc
    /// uses whatever the code could prove and whatever `-ftls-model=` says
    /// (`ir::Module::tls_model`).
    pub tls_model: Option<crate::target::TlsModel>,
    /// `retain`: the definition goes in a section of its own, or the one
    /// it names, marked `SHF_GNU_RETAIN` so `ld --gc-sections` keeps it.
    /// ELF only.
    pub retain: bool,
    /// `alloc_size(...)`: how big the object a call returns is, which
    /// `__builtin_dynamic_object_size` answers (`ir::objsize`). Carried with
    /// the symbol's attributes for the reason `call_diagnostics` is.
    pub alloc_size: Option<AllocSize>,
    /// `access(mode, ref, size)` with a size: how big the objects the
    /// function's pointer parameters point to are, which
    /// `__builtin_dynamic_object_size` answers inside it.
    pub access: Vec<AccessSize>,
}

/// The messages gcc's `error` and `warning` function attributes attach to
/// every call of the function that survives optimization.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct CallDiagnostics {
    /// `error("msg")`: each such call is an error.
    pub error: Option<String>,
    /// `warning("msg")`: each such call is a warning, `-Wattribute-warning`.
    pub warning: Option<String>,
    /// The function's C identifier, which the reports name, as gcc's do: a
    /// call names the symbol, which an asm label may have renamed.
    pub name: Option<String>,
}

impl CallDiagnostics {
    /// Fold in another declaration's: a later message replaces an earlier
    /// one, as a later attribute does in gcc.
    pub fn merge(&mut self, other: &CallDiagnostics) {
        if other.error.is_some() {
            self.error = other.error.clone();
        }
        if other.warning.is_some() {
            self.warning = other.warning.clone();
        }
        if other.name.is_some() {
            self.name = other.name.clone();
        }
    }

    /// Record `name`, the function's C identifier, when there is anything
    /// to report of its calls.
    pub fn name_function(&mut self, name: &str) {
        if self.error.is_some() || self.warning.is_some() {
            self.name = Some(name.to_string());
        }
    }
}

/// How a name declared with `alias` or `ifunc` is bound to the symbol its
/// attribute names.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AliasForm {
    /// `alias("target")`: the same address as `target`.
    Alias,
    /// `ifunc("resolver")`: a GNU indirect function, bound at load time to
    /// whatever `resolver` returns. ELF only.
    Ifunc,
}

/// An `alias("target")` or `ifunc("resolver")` request.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AliasAttr {
    /// The symbol the attribute names, as written.
    pub target: String,
    pub form: AliasForm,
}

impl SymbolAttrs {
    /// Does this ask for anything at all?
    pub fn is_empty(&self) -> bool {
        *self == Self::default()
    }

    /// Fold in the requests of another attribute list for the same symbol:
    /// a flag once asked for stays, and a later string argument replaces an
    /// earlier one.
    pub fn merge(&mut self, other: &SymbolAttrs) {
        self.weak |= other.weak;
        self.used |= other.used;
        if other.section.is_some() {
            self.section = other.section.clone();
        }
        if other.visibility.is_some() {
            self.visibility = other.visibility;
        }
        if other.alias.is_some() {
            self.alias = other.alias.clone();
        }
        if other.cleanup.is_some() {
            self.cleanup = other.cleanup;
        }
        self.uninitialized |= other.uninitialized;
        self.call_diagnostics.merge(&other.call_diagnostics);
        if other.tls_model.is_some() {
            self.tls_model = other.tls_model;
        }
        self.retain |= other.retain;
        if other.alloc_size.is_some() {
            self.alloc_size = other.alloc_size;
        }
        for &a in &other.access {
            if !self.access.contains(&a) {
                self.access.push(a);
            }
        }
    }
}

/// A single declarator with optional initializer
#[derive(Debug, Clone)]
pub struct InitDeclarator {
    /// Resolved symbol ID (name available via symbols.get(symbol).name)
    pub symbol: SymbolId,
    /// The complete type (after applying declarator modifiers) - interned TypeId
    pub typ: TypeId,
    /// Storage class modifiers (extern, static, _Thread_local, etc.)
    /// These are NOT part of the type but affect code generation
    pub storage_class: crate::types::StorageClass,
    /// Optional initializer
    pub init: Option<Expr>,
    /// For VLAs: runtime size expressions for each variable dimension
    /// Empty for fixed-size arrays or non-array types.
    /// For int arr[n][m], contains [n_expr, m_expr] (outer to inner order).
    pub vla_sizes: Vec<Expr>,
    /// Explicit alignment from _Alignas specifier (None = use natural alignment)
    pub explicit_align: Option<u32>,
    /// `weak`, `used`, `section(...)`, `visibility(...)`.
    pub symbol_attrs: SymbolAttrs,
    /// For a function declarator, the effect its attributes promise.
    ///
    /// Carried on the declarator rather than read from the definition,
    /// because for most of the functions a translation unit calls the
    /// prototype is all there is: `extern size_t strlen(const char *)
    /// __attribute__((__pure__));` is the only thing that says `strlen`
    /// writes nothing.
    pub fn_effect: MemEffect,
    /// `__attribute__((cleanup(fn)))` on an automatic variable: the call
    /// `fn(&var)`, already checked as any call is, which the linearizer
    /// emits on every path out of the variable's scope.
    pub cleanup: Option<Expr>,
    /// Source position of the declarator itself.
    ///
    /// Recorded independently of `init` so that a declaration with no
    /// initializer (`int g;`, a prototype, an uninitialized local) still has a
    /// usable location. Consumers such as `cxref` need this to report where a
    /// name is declared.
    pub pos: Position,
}

#[cfg(test)]
impl Declaration {
    /// Create a simple declaration with one variable
    pub fn simple(symbol: SymbolId, typ: TypeId, init: Option<Expr>) -> Self {
        Declaration {
            declarators: vec![InitDeclarator {
                symbol_attrs: Default::default(),
                fn_effect: Default::default(),
                cleanup: None,
                pos: Position::default(),
                symbol,
                typ,
                storage_class: crate::types::StorageClass::empty(),
                init,
                vla_sizes: vec![],
                explicit_align: None,
            }],
        }
    }
}

// Function Definition

/// A function parameter
#[derive(Debug, Clone)]
pub struct Parameter {
    /// Resolved symbol ID (None for unnamed params like in `void foo(int)`)
    /// Name available via symbols.get(symbol).name when Some
    pub symbol: Option<SymbolId>,
    /// Parameter type (interned TypeId)
    pub typ: TypeId,
    /// For a variably-modified array parameter, the run-time size expressions
    /// of its *element* type, outermost first; empty for every other parameter.
    ///
    /// `int a[n][m]` is adjusted to `int (*a)[m]` (C17 6.7.6.3p7), so the
    /// element type is `int[m]` and this holds `[m]`. The `int (*a)[m]`
    /// spelling produces the same thing, which is why both index alike. These
    /// expressions are what the prologue evaluates to recover a row stride;
    /// without them a variably-modified element type has size 0.
    pub vm_dims: Vec<Expr>,
    /// The run-time size expressions the array-to-pointer adjustment throws
    /// away, outermost first; empty for every other parameter.
    ///
    /// `int a[i++]` is adjusted to `int *a` (C17 6.7.6.3p7), so the size is no
    /// longer part of the type -- but the declaration still *has* it, and
    /// 6.9.1p10 evaluates a parameter's variable size on entry, so its side
    /// effects happen. Discarding the expression outright made
    /// `int sub(int i, int array[i++])` leave `i` at its incoming value.
    ///
    /// Kept apart from `vm_dims` because nothing reads these for a size --
    /// there is no size left to read. They exist only to be evaluated.
    pub discarded_dims: Vec<Expr>,
}

/// What a function may do to memory the caller can observe.
///
/// A three-point lattice ordered `Const < Pure < Unknown`, joined by taking
/// the larger -- so a function is only as clean as the dirtiest thing it
/// does. The two clean points are gcc's:
///
/// - `__attribute__((const))` reads nothing outside its arguments and writes
///   nothing at all, so two calls with the same arguments are one call.
/// - `__attribute__((pure))` may *read* memory the program can change, so
///   two calls are one only if nothing wrote in between. It still writes
///   nothing.
///
/// Both clean points therefore answer the only question a memory pass asks
/// here -- *could this call have written that location?* -- the same way.
/// The difference between them matters to a pass that wants to delete or
/// merge calls, which is deliberately not what this is used for.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Default)]
pub enum MemEffect {
    /// Neither reads nor writes observable memory.
    Const,
    /// May read observable memory; writes none.
    Pure,
    /// Anything at all.
    #[default]
    Unknown,
}

impl MemEffect {
    /// The effect of doing both, which is the dirtier of the two.
    pub fn join(self, other: MemEffect) -> MemEffect {
        self.max(other)
    }

    /// Can a call with this effect have written memory the caller can see?
    pub fn may_write(self) -> bool {
        self == MemEffect::Unknown
    }
}

/// What a function's own attributes ask of the stack protector, whatever
/// `-fstack-protector` level is in force.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub enum StackProtectAttr {
    /// Neither attribute: the level decides.
    #[default]
    Unspecified,
    /// `__attribute__((stack_protect))`: protected under any level, and the
    /// only functions `-fstack-protector-explicit` protects.
    Protect,
    /// `__attribute__((no_stack_protector))`: never protected.
    Exempt,
}

impl StackProtectAttr {
    /// The attribute's name, for diagnostics.
    pub fn name(self) -> &'static str {
        match self {
            Self::Unspecified => "",
            Self::Protect => "stack_protect",
            Self::Exempt => "no_stack_protector",
        }
    }

    /// The two attributes' combination, `self` written first: gcc keeps the
    /// first and ignores the other. `Err` holds what is kept when the two
    /// conflict, for the warning.
    pub fn combine(self, later: Self) -> Result<Self, Self> {
        match (self, later) {
            (Self::Unspecified, x) => Ok(x),
            (x, Self::Unspecified) => Ok(x),
            (x, y) if x == y => Ok(x),
            (x, _) => Err(x),
        }
    }
}

/// Attributes that change how a function is *emitted* rather than what it
/// computes, and so have to survive from the parser into code generation.
#[derive(Debug, Clone, Default)]
pub struct FunctionAttrs {
    /// `weak`, `used`, `section(...)`, `visibility(...)` -- how the symbol is
    /// emitted, as opposed to how the body is compiled.
    pub symbol: SymbolAttrs,
    /// `indirect_branch(...)` and `function_return(...)`.
    pub branches: crate::machine::BranchAttrs,
    /// `patchable_function_entry(...)` and `zero_call_used_regs(...)`.
    pub shape: crate::target::ShapeAttrs,
    /// `__attribute__((flatten))`: when optimizing, every call in the body
    /// is inlined, and every call in what is inlined, where the callee can
    /// be.
    pub flatten: bool,
    /// `__attribute__((noipa))`: no caller learns anything from the body --
    /// it is never inlined, and no effect is inferred from it.
    pub noipa: bool,
    /// `__attribute__((no_caller_saved_registers))` (x86-64): the function
    /// preserves every general register it changes, the call-clobbered
    /// ones included.
    pub saves_all_registers: bool,
    /// `__attribute__((noinline))` -- never inline this function.
    pub noinline: bool,
    /// `__attribute__((always_inline))` -- inline this function at every call
    /// site, whatever the size heuristics say, and even at `-O0`.
    pub always_inline: bool,
    /// `__attribute__((constructor))` -- run before `main`. The outer option
    /// says whether the attribute is present at all; the inner one carries the
    /// optional priority, which orders this constructor against the others.
    pub constructor: Option<Option<u16>>,
    /// `__attribute__((destructor))` -- run after `main` returns, or on
    /// `exit`. Encoded like [`FunctionAttrs::constructor`].
    pub destructor: Option<Option<u16>>,
    /// `__attribute__((__gnu_inline__))` -- use GNU inline semantics for this
    /// definition rather than C99's.
    ///
    /// The two are *opposite* on the question of which spelling emits an
    /// external definition: C99 emits for `extern inline` and not for plain
    /// `inline`, GNU emits for plain `inline` and not for `extern inline`.
    /// This attribute is how a program selects the older meaning, and glibc's
    /// `__fortify_function` relies on it to keep its wrappers out of every
    /// object that includes `<string.h>`.
    pub gnu_inline: bool,
    /// `__attribute__((__artificial__))` -- present in glibc's headers, and
    /// meaningful only to the debugger, which is told to step over the
    /// function rather than into it. Recorded so `__has_attribute` can answer
    /// for it; c17 emits no such debug annotation.
    pub artificial: bool,
    /// `__attribute__((no_instrument_function))`: no `-pg` call to the
    /// profiler at this function's entry.
    pub no_instrument: bool,
    /// `__attribute__((pure))` or `((const))`, as the programmer's promise.
    ///
    /// A promise, not a derivation: it is seeded *fixed* into the inference
    /// in `ir/effects.rs` and never lowered, because a declaration is often
    /// the only thing this translation unit can see about a function, and an
    /// attribute that in-TU analysis could overrule would buy nothing.
    pub effect: MemEffect,
    /// `__attribute__((aligned(N)))` -- align the function's code to N bytes,
    /// which is also what `__alignof__` of the function answers.
    pub align: Option<u32>,
    /// `__attribute__((noreturn))`. What a call site reads is the function
    /// *type*'s `noreturn`, which the declarator is given from this.
    pub noreturn: bool,
    /// `__attribute__((returns_twice))`. Like `noreturn`, what a call site
    /// reads is the function *type*'s, which the declarator is given from
    /// this.
    pub returns_twice: bool,
    /// `__attribute__((nothrow))`, which, like `noreturn`, a call site reads
    /// off the function *type*.
    pub nothrow: bool,
    /// `__attribute__((stack_protect))` or `((no_stack_protector))`.
    pub stack_protect: StackProtectAttr,
    /// The stack-protector level `__attribute__((optimize("...")))` sets for
    /// this function in place of the command line's: glibc's
    /// `optimize("-fno-stack-protector")`, say. `None` if it names none.
    pub stack_protector: Option<crate::target::StackProtector>,
    /// `__attribute__((target("...")))`: the ISA this function alone is
    /// compiled for, relative to the translation unit's.
    pub target: Option<crate::target::IsaRequest>,
    /// `__attribute__((target_clones(...)))`: the versions besides
    /// `default` this function is compiled as, dispatched by a resolver.
    /// `None` when there is nothing to dispatch.
    pub clones: Option<crate::target_attr::TargetClones>,
    /// The attributes written that only a function may carry, each with
    /// where its list is: a declarator that declares no function ignores
    /// them with gcc's diagnostic (`Parser::drop_fn_decl_attrs`).
    pub function_only: Vec<(&'static str, crate::diag::Position)>,
    /// The `format` and `format_arg` attributes written, checked against
    /// the function type once it is known (`Parser::check_format_uses`).
    pub format_uses: Vec<crate::parse::attribute::FormatUse>,
}

impl FunctionAttrs {
    /// Whether a definition with these attributes is a GNU inline-only body:
    /// `extern inline` under GNU inline semantics, selected by the attribute
    /// or by `-fgnu89-inline`. It emits nothing and is there to be inlined.
    ///
    /// Only the definition's own specifiers count, as in gcc: an `extern`
    /// on another declaration of the name does not make a plain `inline`
    /// definition inline-only, and an `extern inline` declaration does not
    /// make the definition after it one either. `storage` is the
    /// definition's storage-class specifiers and `inline`.
    pub fn gnu_inline_only(&self, storage: crate::types::StorageClass) -> bool {
        (self.gnu_inline || crate::builtins::gnu89_inline())
            && storage
                .contains(crate::types::StorageClass::EXTERN | crate::types::StorageClass::INLINE)
    }

    /// Fold `other` in, letting a present attribute win.
    ///
    /// Attributes reach a function definition from more than one place --
    /// before the declaration specifiers, between the type and the
    /// declarator, and after the parameter list -- so they are accumulated
    /// rather than read from a single site.
    pub fn merge(&mut self, other: &FunctionAttrs) {
        self.symbol.merge(&other.symbol);
        self.noinline |= other.noinline;
        self.always_inline |= other.always_inline;
        self.gnu_inline |= other.gnu_inline;
        self.artificial |= other.artificial;
        self.no_instrument |= other.no_instrument;
        // The cleanest claim wins: the attribute may be on the prototype,
        // the definition, or both, and each spelling is a promise.
        self.effect = self.effect.min(other.effect);
        if let Some(prio) = other.constructor {
            self.constructor = Some(prio);
        }
        if let Some(prio) = other.destructor {
            self.destructor = Some(prio);
        }
        // Several `aligned` attributes across the declarations: the strictest
        // wins, as it does for an object.
        self.align = self.align.max(other.align);
        self.noreturn |= other.noreturn;
        self.returns_twice |= other.returns_twice;
        self.nothrow |= other.nothrow;
        // The first declaration's wins; see `Parser::merge_fn_attrs`.
        self.stack_protect = self
            .stack_protect
            .combine(other.stack_protect)
            .unwrap_or_else(|kept| kept);
        self.branches.merge(other.branches);
        self.shape.merge(other.shape);
        self.flatten |= other.flatten;
        self.noipa |= other.noipa;
        self.saves_all_registers |= other.saves_all_registers;
        // A later `optimize` level replaces an earlier one, as gcc's does.
        if other.stack_protector.is_some() {
            self.stack_protector = other.stack_protector;
        }
        // A later declaration's ISA request replaces an earlier one's.
        if other.target.is_some() {
            self.target = other.target.clone();
        }
        if other.clones.is_some() {
            self.clones = other.clones.clone();
        }
        self.function_only
            .extend(other.function_only.iter().copied());
    }
}

/// How a function definition declared its parameters.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ParamStyle {
    /// A prototype, `int f(float x)`: each argument is converted to its
    /// parameter's type and passed as that.
    Prototype,
    /// An identifier list, `int f(x) float x;`: the function type has no
    /// prototype, so every caller passes the default argument promotions of
    /// what it has (C17 6.5.2.2p6), and the definition converts each one to
    /// its declared type on entry (6.9.1p10).
    IdentifierList,
}

/// A function definition
#[derive(Debug, Clone)]
pub struct FunctionDef {
    /// Return type (interned TypeId)
    pub return_type: TypeId,
    /// Function name
    pub name: StringId,
    /// Parameters
    pub params: Vec<Parameter>,
    /// Whether `params` came from a prototype or an identifier list.
    pub param_style: ParamStyle,
    /// Function body
    pub body: Stmt,
    /// Source position of function definition (for debug info)
    pub pos: Position,
    /// Whether function has static linkage
    pub is_static: bool,
    /// The definition's own storage-class specifiers and `inline`
    /// ([`StorageClass`](crate::types::StorageClass)).
    pub storage_class: crate::types::StorageClass,
    /// The calling convention of the function's type, which
    /// `__attribute__((ms_abi))` sets: the definition is compiled under it.
    pub calling_conv: crate::abi::CallingConv,
    /// Emission-affecting attributes; see [`FunctionAttrs`].
    pub attrs: FunctionAttrs,
}

// Translation Unit

/// An external declaration (top-level item)
#[derive(Debug, Clone)]
#[allow(clippy::large_enum_variant)]
pub enum ExternalDecl {
    /// Function definition
    FunctionDef(FunctionDef),
    /// Variable/type declaration
    Declaration(Declaration),
    /// GNU basic asm at file scope, `__asm__("...");`: text for the
    /// assembler, written where it falls among the unit's definitions.
    Asm {
        pos: Position,
        /// The concatenated literals, decoded from their bytes.
        text: String,
    },
}

/// A translation unit (entire source file)
#[derive(Debug, Clone, Default)]
pub struct TranslationUnit {
    pub items: Vec<ExternalDecl>,
}

impl TranslationUnit {
    pub fn add(&mut self, item: ExternalDecl) {
        self.items.push(item);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::strings::StringTable;
    use crate::symbol::{Symbol, SymbolTable};
    use crate::target::Target;
    use crate::types::TypeKind;

    #[test]
    fn test_int_literal() {
        let types = TypeTable::new(&Target::host());
        let expr = Expr::int(42, &types);
        match expr.kind {
            ExprKind::IntLit(v) => assert_eq!(v, 42),
            _ => panic!("Expected IntLit"),
        }
    }

    #[test]
    fn test_binary_expr() {
        let types = TypeTable::new(&Target::host());
        // 1 + 2
        let expr = Expr::binary(
            BinaryOp::Add,
            Expr::int(1, &types),
            Expr::int(2, &types),
            &types,
        );

        match expr.kind {
            ExprKind::Binary { op, left, right } => {
                assert_eq!(op, BinaryOp::Add);
                match left.kind {
                    ExprKind::IntLit(v) => assert_eq!(v, 1),
                    _ => panic!("Expected IntLit"),
                }
                match right.kind {
                    ExprKind::IntLit(v) => assert_eq!(v, 2),
                    _ => panic!("Expected IntLit"),
                }
            }
            _ => panic!("Expected Binary"),
        }
    }

    #[test]
    fn test_nested_binary() {
        let types = TypeTable::new(&Target::host());
        // 1 + 2 * 3 (represented as 1 + (2 * 3))
        let mul = Expr::binary(
            BinaryOp::Mul,
            Expr::int(2, &types),
            Expr::int(3, &types),
            &types,
        );
        let add = Expr::binary(BinaryOp::Add, Expr::int(1, &types), mul, &types);

        match add.kind {
            ExprKind::Binary { op, left, right } => {
                assert_eq!(op, BinaryOp::Add);
                match left.kind {
                    ExprKind::IntLit(v) => assert_eq!(v, 1),
                    _ => panic!("Expected IntLit"),
                }
                match right.kind {
                    ExprKind::Binary { op, .. } => assert_eq!(op, BinaryOp::Mul),
                    _ => panic!("Expected Binary"),
                }
            }
            _ => panic!("Expected Binary"),
        }
    }

    #[test]
    fn test_unary_expr() {
        let mut strings = StringTable::new();
        let types = TypeTable::new(&Target::host());
        let mut symbols = SymbolTable::new();
        let x_name = strings.intern("x");
        let x_sym = symbols
            .declare(Symbol::variable(x_name, types.int_id, 0))
            .unwrap();
        // -x
        let expr = Expr::unary(UnaryOp::Neg, Expr::var(x_sym), &types);

        match expr.kind {
            ExprKind::Unary { op, operand } => {
                assert_eq!(op, UnaryOp::Neg);
                match operand.kind {
                    ExprKind::Ident(sym_id) => assert_eq!(sym_id, x_sym),
                    _ => panic!("Expected Ident"),
                }
            }
            _ => panic!("Expected Unary"),
        }
    }

    #[test]
    fn test_assignment() {
        let mut strings = StringTable::new();
        let types = TypeTable::new(&Target::host());
        let mut symbols = SymbolTable::new();
        let x_name = strings.intern("x");
        let x_sym = symbols
            .declare(Symbol::variable(x_name, types.int_id, 0))
            .unwrap();
        // x = 5
        let expr = Expr::assign(Expr::var(x_sym), Expr::int(5, &types), &types);

        match expr.kind {
            ExprKind::Assign { op, target, value } => {
                assert_eq!(op, AssignOp::Assign);
                match target.kind {
                    ExprKind::Ident(sym_id) => assert_eq!(sym_id, x_sym),
                    _ => panic!("Expected Ident"),
                }
                match value.kind {
                    ExprKind::IntLit(v) => assert_eq!(v, 5),
                    _ => panic!("Expected IntLit"),
                }
            }
            _ => panic!("Expected Assign"),
        }
    }

    #[test]
    fn test_function_call() {
        let mut strings = StringTable::new();
        let types = TypeTable::new(&Target::host());
        let mut symbols = SymbolTable::new();
        let foo_name = strings.intern("foo");
        let foo_sym = symbols
            .declare(Symbol::variable(foo_name, types.int_id, 0))
            .unwrap();
        // foo(1, 2)
        let expr = Expr::call(
            Expr::var(foo_sym),
            vec![Expr::int(1, &types), Expr::int(2, &types)],
            &types,
        );

        match expr.kind {
            ExprKind::Call { func, args, .. } => {
                match func.kind {
                    ExprKind::Ident(sym_id) => assert_eq!(sym_id, foo_sym),
                    _ => panic!("Expected Ident"),
                }
                assert_eq!(args.len(), 2);
            }
            _ => panic!("Expected Call"),
        }
    }

    #[test]
    fn test_if_stmt() {
        let mut strings = StringTable::new();
        let types = TypeTable::new(&Target::host());
        let mut symbols = SymbolTable::new();
        let x_name = strings.intern("x");
        let x_sym = symbols
            .declare(Symbol::variable(x_name, types.int_id, 0))
            .unwrap();
        // if (x) return 1;
        let stmt = Stmt::If {
            cond: Expr::var(x_sym),
            then_stmt: Box::new(Stmt::Return(Some(Expr::int(1, &types)))),
            else_stmt: None,
        };

        match stmt {
            Stmt::If {
                cond,
                then_stmt,
                else_stmt,
            } => {
                match cond.kind {
                    ExprKind::Ident(sym_id) => assert_eq!(sym_id, x_sym),
                    _ => panic!("Expected Ident"),
                }
                match *then_stmt {
                    Stmt::Return(Some(ref e)) => match e.kind {
                        ExprKind::IntLit(1) => {}
                        _ => panic!("Expected IntLit(1)"),
                    },
                    _ => panic!("Expected Return"),
                }
                assert!(else_stmt.is_none());
            }
            _ => panic!("Expected If"),
        }
    }

    #[test]
    fn test_while_stmt() {
        let mut strings = StringTable::new();
        let types = TypeTable::new(&Target::host());
        let mut symbols = SymbolTable::new();
        let x_name = strings.intern("x");
        let x_sym = symbols
            .declare(Symbol::variable(x_name, types.int_id, 0))
            .unwrap();
        // while (x) x--;
        let stmt = Stmt::While {
            cond: Expr::var(x_sym),
            body: Box::new(Stmt::Expr(Expr::new_unpositioned(ExprKind::PostDec(
                Box::new(Expr::var(x_sym)),
            )))),
        };

        match stmt {
            Stmt::While { cond, body } => {
                match cond.kind {
                    ExprKind::Ident(sym_id) => assert_eq!(sym_id, x_sym),
                    _ => panic!("Expected Ident"),
                }
                match *body {
                    Stmt::Expr(ref e) => match e.kind {
                        ExprKind::PostDec(_) => {}
                        _ => panic!("Expected PostDec"),
                    },
                    _ => panic!("Expected Expr stmt"),
                }
            }
            _ => panic!("Expected While"),
        }
    }

    #[test]
    fn test_declaration() {
        let mut strings = StringTable::new();
        let types = TypeTable::new(&Target::host());
        let mut symbols = SymbolTable::new();
        let x_name = strings.intern("x");
        let x_sym = symbols
            .declare(Symbol::variable(x_name, types.int_id, 0))
            .unwrap();
        // int x = 5;
        let decl = Declaration::simple(x_sym, types.int_id, Some(Expr::int(5, &types)));

        assert_eq!(decl.declarators.len(), 1);
        assert_eq!(decl.declarators[0].symbol, x_sym);
        assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Int);
        assert!(decl.declarators[0].init.is_some());
    }

    #[test]
    fn test_translation_unit() {
        let mut strings = StringTable::new();
        let types = TypeTable::new(&Target::host());
        let mut symbols = SymbolTable::new();
        let x_name = strings.intern("x");
        let x_sym = symbols
            .declare(Symbol::variable(x_name, types.int_id, 0))
            .unwrap();
        let mut tu = TranslationUnit::default();

        // Add a declaration
        let decl = Declaration::simple(x_sym, types.int_id, None);
        tu.add(ExternalDecl::Declaration(decl));

        assert_eq!(tu.items.len(), 1);
    }

    #[test]
    fn test_for_loop() {
        let mut strings = StringTable::new();
        let types = TypeTable::new(&Target::host());
        let mut symbols = SymbolTable::new();
        let i_name = strings.intern("i");
        let i_sym = symbols
            .declare(Symbol::variable(i_name, types.int_id, 0))
            .unwrap();
        // for (int i = 0; i < 10; i++) {}
        let init = ForInit::Declaration(Declaration::simple(
            i_sym,
            types.int_id,
            Some(Expr::int(0, &types)),
        ));
        let cond = Expr::binary(
            BinaryOp::Lt,
            Expr::var(i_sym),
            Expr::int(10, &types),
            &types,
        );
        let post = Expr::new_unpositioned(ExprKind::PostInc(Box::new(Expr::var(i_sym))));

        let stmt = Stmt::For {
            init: Some(init),
            cond: Some(cond),
            post: Some(post),
            body: Box::new(Stmt::Block(vec![])),
        };

        match stmt {
            Stmt::For {
                init,
                cond,
                post,
                body,
            } => {
                assert!(init.is_some());
                assert!(cond.is_some());
                assert!(post.is_some());
                match *body {
                    Stmt::Block(items) => assert!(items.is_empty()),
                    _ => panic!("Expected Block"),
                }
            }
            _ => panic!("Expected For"),
        }
    }

    /// Only a root that must still set `errno` does more than compute.
    #[test]
    fn test_inline_library_fn_side_effects() {
        assert!(InlineLibraryFn::Sqrt(MathErrno::Set).has_side_effects());
        assert!(!InlineLibraryFn::Sqrt(MathErrno::Ignored).has_side_effects());
        assert!(!InlineLibraryFn::Fabs.has_side_effects());
        assert!(InlineLibraryFn::Memory(MemoryFn::Copy).has_side_effects());
        assert_eq!(InlineLibraryFn::Sqrt(MathErrno::Set).arity(), 1);
        assert_eq!(InlineLibraryFn::Memory(MemoryFn::Set).arity(), 3);
    }

    /// A definition displaces the functions gcc expands late -- the libm
    /// ones and the block memory ones -- and not the ones it folds as it
    /// parses.
    #[test]
    fn test_inline_library_fn_yields_to_a_definition() {
        assert!(InlineLibraryFn::Sqrt(MathErrno::Set).yields_to_a_definition());
        assert!(InlineLibraryFn::RoundToIntegral(IntegralRounding::Rint).yields_to_a_definition());
        assert!(InlineLibraryFn::Memory(MemoryFn::Move).yields_to_a_definition());
        assert!(InlineLibraryFn::Fma.yields_to_a_definition());
        assert!(InlineLibraryFn::FMin.yields_to_a_definition());
        assert_eq!(InlineLibraryFn::Fma.arity(), 3);
        assert_eq!(InlineLibraryFn::FMax.arity(), 2);
        assert!(!InlineLibraryFn::FMin.narrows_exactly());
        for f in [
            InlineLibraryFn::IntAbs,
            InlineLibraryFn::Fabs,
            InlineLibraryFn::CopySign,
            InlineLibraryFn::ComplexReal,
        ] {
            assert!(!f.yields_to_a_definition(), "{f:?}");
        }
    }

    /// Displacement asks about the function the program called, and only
    /// of one that yields to a definition.
    #[test]
    fn test_inline_library_fn_is_displaced_by_the_called_name() {
        let floor = InlineLibraryFn::RoundToIntegral(IntegralRounding::Floor);
        let defined: std::collections::HashSet<StringId> = [crate::kw::FLOOR].into();
        assert!(floor.is_displaced(crate::kw::FLOOR, &defined));
        assert!(!floor.is_displaced(crate::kw::FLOORF, &defined));
        assert!(!InlineLibraryFn::Fabs.is_displaced(crate::kw::FLOOR, &defined));
        let floorf: std::collections::HashSet<StringId> = [crate::kw::FLOORF].into();
        assert!(!floor.is_displaced(crate::kw::FLOOR, &floorf));
    }

    /// Only the exactly rounding functions narrow; a root does not.
    #[test]
    fn test_inline_library_fn_narrows_exactly() {
        assert!(InlineLibraryFn::RoundToIntegral(IntegralRounding::Floor).narrows_exactly());
        assert!(InlineLibraryFn::RoundToIntegral(IntegralRounding::NearbyInt).narrows_exactly());
        assert!(!InlineLibraryFn::Sqrt(MathErrno::Ignored).narrows_exactly());
        assert!(!InlineLibraryFn::Fabs.narrows_exactly());
    }

    #[test]
    fn test_inline_library_call_operand() {
        let types = TypeTable::new(&Target::host());
        let arg =
            Expr::typed_unpositioned(ExprKind::FloatLit(FloatVal::from_f64(1.5)), types.double_id);
        let call = Expr::typed_unpositioned(
            ExprKind::InlineLibraryCall {
                func: InlineLibraryFn::Fabs,
                args: vec![arg],
                name: crate::kw::FABS,
                narrowed: None,
            },
            types.double_id,
        );
        // The argument is the one operand a walker must visit.
        let operands = call.operands();
        assert_eq!(operands.len(), 1);
        assert!(matches!(operands[0].kind, ExprKind::FloatLit(_)));
    }

    #[test]
    fn test_c11_atomic_init() {
        let types = TypeTable::new(&Target::host());
        let ptr = Expr::int(0x1000, &types); // dummy pointer
        let val = Expr::int(42, &types);

        let init = Expr::new_unpositioned(ExprKind::C11AtomicInit {
            ptr: Box::new(ptr),
            val: Box::new(val),
        });

        match init.kind {
            ExprKind::C11AtomicInit { ptr, val } => {
                assert!(matches!(ptr.kind, ExprKind::IntLit(0x1000)));
                assert!(matches!(val.kind, ExprKind::IntLit(42)));
            }
            _ => panic!("Expected C11AtomicInit"),
        }
    }

    #[test]
    fn test_c11_atomic_load_store() {
        let types = TypeTable::new(&Target::host());
        let ptr = Expr::int(0x1000, &types);
        let val = Expr::int(42, &types);
        let order = Expr::int(5, &types); // seq_cst

        // Test AtomicLoad
        let load = Expr::new_unpositioned(ExprKind::C11AtomicLoad {
            ptr: Box::new(ptr.clone()),
            order: Box::new(order.clone()),
        });
        match load.kind {
            ExprKind::C11AtomicLoad { ptr, order } => {
                assert!(matches!(ptr.kind, ExprKind::IntLit(0x1000)));
                assert!(matches!(order.kind, ExprKind::IntLit(5)));
            }
            _ => panic!("Expected C11AtomicLoad"),
        }

        // Test AtomicStore
        let store = Expr::new_unpositioned(ExprKind::C11AtomicStore {
            ptr: Box::new(ptr),
            val: Box::new(val),
            order: Box::new(order),
        });
        match store.kind {
            ExprKind::C11AtomicStore { ptr, val, order } => {
                assert!(matches!(ptr.kind, ExprKind::IntLit(0x1000)));
                assert!(matches!(val.kind, ExprKind::IntLit(42)));
                assert!(matches!(order.kind, ExprKind::IntLit(5)));
            }
            _ => panic!("Expected C11AtomicStore"),
        }
    }

    #[test]
    fn test_c11_atomic_exchange() {
        let types = TypeTable::new(&Target::host());
        let ptr = Expr::int(0x1000, &types);
        let val = Expr::int(42, &types);
        let order = Expr::int(5, &types);

        let xchg = Expr::new_unpositioned(ExprKind::C11AtomicExchange {
            ptr: Box::new(ptr),
            val: Box::new(val),
            order: Box::new(order),
        });

        match xchg.kind {
            ExprKind::C11AtomicExchange { ptr, val, order } => {
                assert!(matches!(ptr.kind, ExprKind::IntLit(0x1000)));
                assert!(matches!(val.kind, ExprKind::IntLit(42)));
                assert!(matches!(order.kind, ExprKind::IntLit(5)));
            }
            _ => panic!("Expected C11AtomicExchange"),
        }
    }

    #[test]
    fn test_c11_atomic_compare_exchange() {
        let types = TypeTable::new(&Target::host());
        let ptr = Expr::int(0x1000, &types);
        let expected = Expr::int(0x2000, &types);
        let desired = Expr::int(42, &types);
        let succ_order = Expr::int(5, &types);
        let fail_order = Expr::int(2, &types);

        // Test strong variant
        let cas_strong = Expr::new_unpositioned(ExprKind::C11AtomicCompareExchangeStrong {
            ptr: Box::new(ptr.clone()),
            expected: Box::new(expected.clone()),
            desired: Box::new(desired.clone()),
            succ_order: Box::new(succ_order.clone()),
            fail_order: Box::new(fail_order.clone()),
        });
        match cas_strong.kind {
            ExprKind::C11AtomicCompareExchangeStrong {
                ptr,
                expected,
                desired,
                succ_order,
                fail_order,
            } => {
                assert!(matches!(ptr.kind, ExprKind::IntLit(0x1000)));
                assert!(matches!(expected.kind, ExprKind::IntLit(0x2000)));
                assert!(matches!(desired.kind, ExprKind::IntLit(42)));
                assert!(matches!(succ_order.kind, ExprKind::IntLit(5)));
                assert!(matches!(fail_order.kind, ExprKind::IntLit(2)));
            }
            _ => panic!("Expected C11AtomicCompareExchangeStrong"),
        }

        // Test weak variant
        let cas_weak = Expr::new_unpositioned(ExprKind::C11AtomicCompareExchangeWeak {
            ptr: Box::new(ptr),
            expected: Box::new(expected),
            desired: Box::new(desired),
            succ_order: Box::new(succ_order),
            fail_order: Box::new(fail_order),
        });
        match cas_weak.kind {
            ExprKind::C11AtomicCompareExchangeWeak {
                ptr,
                expected,
                desired,
                succ_order,
                fail_order,
            } => {
                assert!(matches!(ptr.kind, ExprKind::IntLit(0x1000)));
                assert!(matches!(expected.kind, ExprKind::IntLit(0x2000)));
                assert!(matches!(desired.kind, ExprKind::IntLit(42)));
                assert!(matches!(succ_order.kind, ExprKind::IntLit(5)));
                assert!(matches!(fail_order.kind, ExprKind::IntLit(2)));
            }
            _ => panic!("Expected C11AtomicCompareExchangeWeak"),
        }
    }

    #[test]
    fn test_c11_atomic_fetch_ops() {
        let types = TypeTable::new(&Target::host());
        let ptr = Expr::int(0x1000, &types);
        let val = Expr::int(10, &types);
        let order = Expr::int(5, &types);

        // Test FetchAdd
        let fetch_add = Expr::new_unpositioned(ExprKind::C11AtomicFetchAdd {
            ptr: Box::new(ptr.clone()),
            val: Box::new(val.clone()),
            order: Box::new(order.clone()),
        });
        assert!(matches!(fetch_add.kind, ExprKind::C11AtomicFetchAdd { .. }));

        // Test FetchSub
        let fetch_sub = Expr::new_unpositioned(ExprKind::C11AtomicFetchSub {
            ptr: Box::new(ptr.clone()),
            val: Box::new(val.clone()),
            order: Box::new(order.clone()),
        });
        assert!(matches!(fetch_sub.kind, ExprKind::C11AtomicFetchSub { .. }));

        // Test FetchAnd
        let fetch_and = Expr::new_unpositioned(ExprKind::C11AtomicFetchAnd {
            ptr: Box::new(ptr.clone()),
            val: Box::new(val.clone()),
            order: Box::new(order.clone()),
        });
        assert!(matches!(fetch_and.kind, ExprKind::C11AtomicFetchAnd { .. }));

        // Test FetchOr
        let fetch_or = Expr::new_unpositioned(ExprKind::C11AtomicFetchOr {
            ptr: Box::new(ptr.clone()),
            val: Box::new(val.clone()),
            order: Box::new(order.clone()),
        });
        assert!(matches!(fetch_or.kind, ExprKind::C11AtomicFetchOr { .. }));

        // Test FetchXor
        let fetch_xor = Expr::new_unpositioned(ExprKind::C11AtomicFetchXor {
            ptr: Box::new(ptr),
            val: Box::new(val),
            order: Box::new(order),
        });
        assert!(matches!(fetch_xor.kind, ExprKind::C11AtomicFetchXor { .. }));
    }

    #[test]
    fn test_c11_atomic_fences() {
        let types = TypeTable::new(&Target::host());
        let order = Expr::int(5, &types); // seq_cst

        // Test thread fence
        let thread_fence = Expr::new_unpositioned(ExprKind::C11AtomicThreadFence {
            order: Box::new(order.clone()),
        });
        match thread_fence.kind {
            ExprKind::C11AtomicThreadFence { order } => {
                assert!(matches!(order.kind, ExprKind::IntLit(5)));
            }
            _ => panic!("Expected C11AtomicThreadFence"),
        }

        // Test signal fence
        let signal_fence = Expr::new_unpositioned(ExprKind::C11AtomicSignalFence {
            order: Box::new(order),
        });
        match signal_fence.kind {
            ExprKind::C11AtomicSignalFence { order } => {
                assert!(matches!(order.kind, ExprKind::IntLit(5)));
            }
            _ => panic!("Expected C11AtomicSignalFence"),
        }
    }
}
