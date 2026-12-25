//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Builtin function registry - single source of truth for supported builtins
//
// This module provides the authoritative list of compiler builtins.
// Both the preprocessor (__has_builtin) and parser use this list.
//

/// All supported builtin function names.
/// This is the single source of truth - add new builtins here.
use std::cell::{Cell, RefCell};

pub const SUPPORTED_BUILTINS: &[&str] = &[
    // Variadic function support
    "__builtin_va_list",
    "__builtin_va_start",
    "__builtin_va_end",
    "__builtin_va_arg",
    "__builtin_va_copy",
    "__builtin_va_arg_pack",
    "__builtin_va_arg_pack_len",
    "__builtin_ms_va_list",
    "__builtin_ms_va_start",
    "__builtin_ms_va_end",
    "__builtin_ms_va_copy",
    // Byte swap
    "__builtin_bswap16",
    "__builtin_bswap32",
    "__builtin_bswap64",
    // Bit manipulation - count trailing zeros
    "__builtin_ctz",
    "__builtin_ctzl",
    "__builtin_ctzll",
    // Bit manipulation - count leading zeros
    "__builtin_clz",
    "__builtin_clzl",
    "__builtin_clzll",
    // Bit manipulation - count redundant sign bits
    "__builtin_clrsb",
    "__builtin_clrsbl",
    "__builtin_clrsbll",
    // Bit manipulation - population count
    "__builtin_popcount",
    "__builtin_popcountl",
    "__builtin_popcountll",
    // Bit manipulation - parity (low bit of the population count)
    "__builtin_parity",
    "__builtin_parityl",
    "__builtin_parityll",
    // Compile-time selection
    "__builtin_choose_expr",
    // Builtins that are the library function of the same name
    "__builtin_strlen",
    "__builtin_strcmp",
    "__builtin_abs",
    "__builtin_labs",
    "__builtin_llabs",
    "__builtin_ffs",
    "__builtin_ffsl",
    "__builtin_ffsll",
    "__builtin_sqrt",
    "__builtin_copysign",
    "__builtin_copysignf",
    "__builtin_copysignl",
    "__builtin_sqrtf",
    "__builtin_sqrtl",
    "__builtin_fmax",
    "__builtin_fmaxf",
    "__builtin_fmaxl",
    "__builtin_fmin",
    "__builtin_fminf",
    "__builtin_fminl",
    "__builtin_pow",
    "__builtin_powf",
    "__builtin_powl",
    "__builtin_cpow",
    "__builtin_cpowf",
    "__builtin_cpowl",
    "__builtin_cexpi",
    "__builtin_cexpif",
    "__builtin_cexpil",
    "__builtin_fma",
    "__builtin_fmaf",
    "__builtin_fmal",
    "__builtin_bcmp",
    "__builtin_bzero",
    "__builtin_stpncpy",
    "__builtin_cbrt",
    "__builtin_cbrtf",
    "__builtin_cbrtl",
    "__builtin_ceil",
    "__builtin_ceilf",
    "__builtin_ceill",
    "__builtin_floor",
    "__builtin_floorf",
    "__builtin_floorl",
    "__builtin_trunc",
    "__builtin_truncf",
    "__builtin_truncl",
    "__builtin_round",
    "__builtin_roundf",
    "__builtin_roundl",
    "__builtin_rint",
    "__builtin_rintf",
    "__builtin_rintl",
    "__builtin_nearbyint",
    "__builtin_nearbyintf",
    "__builtin_nearbyintl",
    "__builtin_sin",
    "__builtin_sinf",
    "__builtin_sinl",
    "__builtin_cos",
    "__builtin_cosf",
    "__builtin_cosl",
    "__builtin_tan",
    "__builtin_tanf",
    "__builtin_tanl",
    "__builtin_asin",
    "__builtin_asinf",
    "__builtin_asinl",
    "__builtin_acos",
    "__builtin_acosf",
    "__builtin_acosl",
    "__builtin_atan",
    "__builtin_atanf",
    "__builtin_atanl",
    "__builtin_sinh",
    "__builtin_sinhf",
    "__builtin_sinhl",
    "__builtin_cosh",
    "__builtin_coshf",
    "__builtin_coshl",
    "__builtin_tanh",
    "__builtin_tanhf",
    "__builtin_tanhl",
    "__builtin_asinh",
    "__builtin_asinhf",
    "__builtin_asinhl",
    "__builtin_acosh",
    "__builtin_acoshf",
    "__builtin_acoshl",
    "__builtin_atanh",
    "__builtin_atanhf",
    "__builtin_atanhl",
    "__builtin_exp",
    "__builtin_expf",
    "__builtin_expl",
    "__builtin_exp2",
    "__builtin_exp2f",
    "__builtin_exp2l",
    "__builtin_expm1",
    "__builtin_expm1f",
    "__builtin_expm1l",
    "__builtin_log",
    "__builtin_logf",
    "__builtin_logl",
    "__builtin_log2",
    "__builtin_log2f",
    "__builtin_log2l",
    "__builtin_log10",
    "__builtin_log10f",
    "__builtin_log10l",
    "__builtin_log1p",
    "__builtin_log1pf",
    "__builtin_log1pl",
    "__builtin_logb",
    "__builtin_ilogb",
    "__builtin_ilogbf",
    "__builtin_ilogbl",
    "__builtin_logbf",
    "__builtin_logbl",
    "__builtin_tgamma",
    "__builtin_tgammaf",
    "__builtin_tgammal",
    "__builtin_lgamma",
    "__builtin_lgammaf",
    "__builtin_lgammal",
    "__builtin_erf",
    "__builtin_erff",
    "__builtin_erfl",
    "__builtin_erfc",
    "__builtin_erfcf",
    "__builtin_erfcl",
    "__builtin_fmod",
    "__builtin_fmodf",
    "__builtin_fmodl",
    "__builtin_atan2",
    "__builtin_atan2f",
    "__builtin_atan2l",
    "__builtin_hypot",
    "__builtin_hypotf",
    "__builtin_hypotl",
    "__builtin_fdim",
    "__builtin_fdimf",
    "__builtin_fdiml",
    "__builtin_remainder",
    "__builtin_remainderf",
    "__builtin_remainderl",
    "__builtin_nextafter",
    "__builtin_nextafterf",
    "__builtin_nextafterl",
    "__builtin_modf",
    "__builtin_modff",
    "__builtin_modfl",
    "__builtin_frexp",
    "__builtin_frexpf",
    "__builtin_frexpl",
    "__builtin_ldexp",
    "__builtin_ldexpf",
    "__builtin_ldexpl",
    "__builtin_strcasecmp",
    "__builtin_strncasecmp",
    "__builtin_strdup",
    "__builtin_strndup",
    "__builtin_memcmp_eq",
    "__builtin_extract_return_addr",
    "__builtin___clear_cache",
    "__builtin_trap",
    "__builtin_abort",
    "__builtin_exit",
    "__builtin_printf",
    "__builtin_sprintf",
    "__builtin_snprintf",
    "__builtin_puts",
    "__builtin_malloc",
    "__builtin_calloc",
    "__builtin_realloc",
    "__builtin_free",
    "__builtin_memcmp",
    "__builtin_mempcpy",
    "__builtin_strcpy",
    "__builtin_strncpy",
    "__builtin_stpcpy",
    "__builtin_strcat",
    "__builtin_strncat",
    "__builtin_strncmp",
    "__builtin_strchr",
    "__builtin_strrchr",
    "__builtin_strstr",
    "__builtin_imaxabs",
    "__builtin_memchr",
    "__builtin_bcopy",
    "__builtin_index",
    "__builtin_rindex",
    "__builtin_putchar",
    "__builtin_strcspn",
    "__builtin_strspn",
    "__builtin_strpbrk",
    "__builtin_printf_unlocked",
    "__builtin_fprintf_unlocked",
    "__builtin_fputs_unlocked",
    "__builtin_fprintf",
    "__builtin_fputs",
    "__builtin_fputc",
    "__builtin_fwrite",
    // Checked arithmetic
    "__builtin_add_overflow",
    "__builtin_add_overflow_p",
    "__builtin_sub_overflow_p",
    "__builtin_mul_overflow_p",
    "__builtin_sub_overflow",
    "__builtin_mul_overflow",
    "__builtin_sadd_overflow",
    "__builtin_saddl_overflow",
    "__builtin_saddll_overflow",
    "__builtin_ssub_overflow",
    "__builtin_ssubl_overflow",
    "__builtin_ssubll_overflow",
    "__builtin_smul_overflow",
    "__builtin_smull_overflow",
    "__builtin_smulll_overflow",
    "__builtin_uadd_overflow",
    "__builtin_uaddl_overflow",
    "__builtin_uaddll_overflow",
    "__builtin_usub_overflow",
    "__builtin_usubl_overflow",
    "__builtin_usubll_overflow",
    "__builtin_umul_overflow",
    "__builtin_umull_overflow",
    "__builtin_umulll_overflow",
    // Memory operations
    "__builtin_alloca",
    "__builtin_stack_save",
    "__builtin_stack_restore",
    "__builtin_clear_padding",
    "__builtin_memset",
    "__builtin_memcpy",
    "__builtin_memmove",
    // Compile-time evaluation
    "__builtin_constant_p",
    "__builtin_types_compatible_p",
    "__builtin_classify_type",
    "__builtin_has_attribute",
    "__builtin_unreachable",
    // Spill every callee-saved register to the frame
    "__builtin_unwind_init",
    // gcc's lightweight non-local goto
    "__builtin_setjmp",
    "__builtin_longjmp",
    "__builtin_offsetof",
    "offsetof",
    // Floating-point infinity constants
    "__builtin_inf",
    "__builtin_inff",
    "__builtin_infl",
    "__builtin_huge_val",
    "__builtin_huge_valf",
    "__builtin_huge_vall",
    "__builtin_inff16",
    "__builtin_inff32",
    "__builtin_inff64",
    "__builtin_inff128",
    "__builtin_huge_valf16",
    "__builtin_huge_valf32",
    "__builtin_huge_valf64",
    "__builtin_huge_valf128",
    "__builtin_inff32x",
    "__builtin_inff64x",
    "__builtin_huge_valf32x",
    "__builtin_huge_valf64x",
    // Floating-point math
    "__builtin_fabs",
    "__builtin_fabsf",
    "__builtin_fabsl",
    // Floating-point sign bit testing
    "__builtin_isnan",
    "__builtin_isinf",
    "__builtin_isnanf",
    "__builtin_isnanl",
    "__builtin_isinff",
    "__builtin_isinfl",
    "__builtin_conj",
    "__builtin_conjf",
    "__builtin_conjl",
    "__builtin_creal",
    "__builtin_crealf",
    "__builtin_creall",
    "__builtin_cimag",
    "__builtin_cimagf",
    "__builtin_cimagl",
    "__builtin_isinf_sign",
    "__builtin_isfinite",
    "__builtin_isnormal",
    "__sync_fetch_and_add",
    "__sync_add_and_fetch",
    "__atomic_fetch_add",
    "__atomic_add_fetch",
    "__sync_fetch_and_sub",
    "__sync_sub_and_fetch",
    "__atomic_fetch_sub",
    "__atomic_sub_fetch",
    "__sync_fetch_and_and",
    "__sync_and_and_fetch",
    "__atomic_fetch_and",
    "__atomic_and_fetch",
    "__sync_fetch_and_or",
    "__sync_or_and_fetch",
    "__atomic_fetch_or",
    "__atomic_or_fetch",
    "__sync_fetch_and_xor",
    "__sync_xor_and_fetch",
    "__atomic_fetch_xor",
    "__atomic_xor_fetch",
    "__sync_fetch_and_nand",
    "__sync_nand_and_fetch",
    "__atomic_fetch_nand",
    "__atomic_nand_fetch",
    "__sync_bool_compare_and_swap",
    "__sync_val_compare_and_swap",
    "__sync_lock_test_and_set",
    "__sync_lock_release",
    "__sync_synchronize",
    "__atomic_load_n",
    "__atomic_store_n",
    "__atomic_exchange_n",
    "__atomic_compare_exchange_n",
    "__atomic_test_and_set",
    "__atomic_clear",
    "__atomic_thread_fence",
    "__atomic_signal_fence",
    "__atomic_always_lock_free",
    "__atomic_is_lock_free",
    "__builtin_isgreater",
    "__builtin_isgreaterequal",
    "__builtin_isless",
    "__builtin_islessequal",
    "__builtin_islessgreater",
    "__builtin_isunordered",
    "__builtin_iseqsig",
    "__builtin_fpclassify",
    "__builtin_issignaling",
    "__builtin_signbit",
    "__builtin_signbitf",
    "__builtin_signbitl",
    // Complex construction, used by <complex.h> for I and the CMPLX macros
    "__builtin_complex",
    // GNU vectors
    "__builtin_shuffle",
    "__builtin_shufflevector",
    "__builtin_convertvector",
    // NaN constants
    "__builtin_nan",
    "__builtin_nanf",
    "__builtin_nanl",
    "__builtin_nans",
    "__builtin_nansf",
    "__builtin_nansl",
    "__builtin_nanf16",
    "__builtin_nanf32",
    "__builtin_nanf64",
    "__builtin_nanf128",
    "__builtin_nansf16",
    "__builtin_nansf32",
    "__builtin_nansf64",
    "__builtin_nansf128",
    "__builtin_nanf32x",
    "__builtin_nanf64x",
    "__builtin_nansf32x",
    "__builtin_nansf64x",
    // gcc's `q` (`__float128`) and the `_FloatN` magnitude and sign builtins
    "__builtin_infq",
    "__builtin_huge_valq",
    "__builtin_nanq",
    "__builtin_nansq",
    "__builtin_fabsf32",
    "__builtin_fabsf64",
    "__builtin_fabsf128",
    "__builtin_fabsq",
    "__builtin_copysignf32",
    "__builtin_copysignf64",
    "__builtin_copysignf128",
    "__builtin_copysignq",
    "__builtin_fabsf32x",
    "__builtin_fabsf64x",
    "__builtin_copysignf32x",
    "__builtin_copysignf64x",
    "__builtin_sqrtf128",
    "__builtin_fmaf128",
    // roundeven, lrint, lround, scalbn in every type, and _FloatN forms
    "__builtin_roundeven",
    "__builtin_roundevenf",
    "__builtin_roundevenl",
    "__builtin_roundevenf32",
    "__builtin_roundevenf64",
    "__builtin_roundevenf32x",
    "__builtin_roundevenf64x",
    "__builtin_roundevenf128",
    "__builtin_lrint",
    "__builtin_lrintf",
    "__builtin_lrintl",
    "__builtin_lrintf32",
    "__builtin_lrintf64",
    "__builtin_lrintf32x",
    "__builtin_lrintf64x",
    "__builtin_lrintf128",
    "__builtin_llrint",
    "__builtin_llrintf",
    "__builtin_llrintl",
    "__builtin_llrintf32",
    "__builtin_llrintf64",
    "__builtin_llrintf32x",
    "__builtin_llrintf64x",
    "__builtin_llrintf128",
    "__builtin_lround",
    "__builtin_lroundf",
    "__builtin_lroundl",
    "__builtin_lroundf32",
    "__builtin_lroundf64",
    "__builtin_lroundf32x",
    "__builtin_lroundf64x",
    "__builtin_lroundf128",
    "__builtin_llround",
    "__builtin_llroundf",
    "__builtin_llroundl",
    "__builtin_llroundf32",
    "__builtin_llroundf64",
    "__builtin_llroundf32x",
    "__builtin_llroundf64x",
    "__builtin_llroundf128",
    "__builtin_scalbn",
    "__builtin_scalbnf",
    "__builtin_scalbnl",
    "__builtin_scalbnf32",
    "__builtin_scalbnf64",
    "__builtin_scalbnf32x",
    "__builtin_scalbnf64x",
    "__builtin_scalbnf128",
    "__builtin_scalbln",
    "__builtin_scalblnf",
    "__builtin_scalblnl",
    "__builtin_scalblnf32",
    "__builtin_scalblnf64",
    "__builtin_scalblnf32x",
    "__builtin_scalblnf64x",
    "__builtin_scalblnf128",
    "__builtin_roundf32",
    "__builtin_roundf64",
    "__builtin_roundf32x",
    "__builtin_roundf64x",
    "__builtin_roundf128",
    "__builtin_rintf32",
    "__builtin_rintf64",
    "__builtin_rintf32x",
    "__builtin_rintf64x",
    "__builtin_rintf128",
    "__builtin_nearbyintf32",
    "__builtin_nearbyintf64",
    "__builtin_nearbyintf32x",
    "__builtin_nearbyintf64x",
    "__builtin_nearbyintf128",
    "__builtin_truncf32",
    "__builtin_truncf64",
    "__builtin_truncf32x",
    "__builtin_truncf64x",
    "__builtin_truncf128",
    "__builtin_floorf32",
    "__builtin_floorf64",
    "__builtin_floorf32x",
    "__builtin_floorf64x",
    "__builtin_floorf128",
    "__builtin_ceilf32",
    "__builtin_ceilf64",
    "__builtin_ceilf32x",
    "__builtin_ceilf64x",
    "__builtin_ceilf128",
    "__builtin_logbf32",
    "__builtin_logbf64",
    "__builtin_logbf32x",
    "__builtin_logbf64x",
    "__builtin_logbf128",
    "__builtin_sqrtf32",
    "__builtin_sqrtf64",
    "__builtin_sqrtf32x",
    "__builtin_sqrtf64x",
    "__builtin_cbrtf32",
    "__builtin_cbrtf64",
    "__builtin_cbrtf32x",
    "__builtin_cbrtf64x",
    "__builtin_cbrtf128",
    "__builtin_fminf32",
    "__builtin_fminf64",
    "__builtin_fminf32x",
    "__builtin_fminf64x",
    "__builtin_fminf128",
    "__builtin_fmaxf32",
    "__builtin_fmaxf64",
    "__builtin_fmaxf32x",
    "__builtin_fmaxf64x",
    "__builtin_fmaxf128",
    "__builtin_fmaf32",
    "__builtin_fmaf64",
    "__builtin_fmaf32x",
    "__builtin_fmaf64x",
    "__builtin_ilogbf32",
    "__builtin_ilogbf64",
    "__builtin_ilogbf32x",
    "__builtin_ilogbf64x",
    "__builtin_ilogbf128",
    "__builtin_ldexpf32",
    "__builtin_ldexpf64",
    "__builtin_ldexpf32x",
    "__builtin_ldexpf64x",
    "__builtin_ldexpf128",
    "__builtin_frexpf32",
    "__builtin_frexpf64",
    "__builtin_frexpf32x",
    "__builtin_frexpf64x",
    "__builtin_frexpf128",
    "__builtin_modff32",
    "__builtin_modff64",
    "__builtin_modff32x",
    "__builtin_modff64x",
    "__builtin_modff128",
    "__builtin_nextafterf32",
    "__builtin_nextafterf64",
    "__builtin_nextafterf32x",
    "__builtin_nextafterf64x",
    "__builtin_nextafterf128",
    "__builtin_fdimf32",
    "__builtin_fdimf64",
    "__builtin_fdimf32x",
    "__builtin_fdimf64x",
    "__builtin_fdimf128",
    "__builtin_hypotf32",
    "__builtin_hypotf64",
    "__builtin_hypotf32x",
    "__builtin_hypotf64x",
    "__builtin_hypotf128",
    // Position of the call
    "__builtin_FILE",
    "__builtin_LINE",
    "__builtin_FUNCTION",
    // x86-64 CPU detection
    "__builtin_cpu_init",
    "__builtin_cpu_supports",
    "__builtin_cpu_is",
    // One machine instruction each
    "__builtin_ia32_rdtsc",
    "__builtin_ia32_rdtscp",
    "__builtin_ia32_cvtpd2ps",
    "__builtin_thread_pointer",
    "__builtin_aarch64_get_fpcr",
    "__builtin_aarch64_set_fpcr",
    "__builtin_aarch64_get_fpsr",
    "__builtin_aarch64_set_fpsr",
    "__builtin_aarch64_get_fpcr64",
    "__builtin_aarch64_set_fpcr64",
    "__builtin_aarch64_get_fpsr64",
    "__builtin_aarch64_set_fpsr64",
    // <tgmath.h>'s type-generic call
    "__builtin_tgmath",
    // Object size, with run-time answers allowed (c17 gives static ones)
    "__builtin_dynamic_object_size",
    // Branch prediction
    "__builtin_expect",
    "__builtin_expect_with_probability",
    // Pointer alignment hints
    "__builtin_assume_aligned",
    // Cache/memory prefetch
    "__builtin_prefetch",
    // Floating-point rounding mode
    "__builtin_flt_rounds",
    // Frame/return address introspection
    "__builtin_frame_address",
    "__builtin_return_address",
    // Object size and fortified builtins (macOS _chk functions)
    "__builtin_object_size",
    "__builtin___snprintf_chk",
    "__builtin___vsnprintf_chk",
    "__builtin___sprintf_chk",
    "__builtin___fprintf_chk",
    "__builtin___printf_chk",
    "__builtin___memcpy_chk",
    "__builtin___mempcpy_chk",
    "__builtin___memmove_chk",
    "__builtin___memset_chk",
    "__builtin___stpcpy_chk",
    "__builtin___strcat_chk",
    "__builtin___strcpy_chk",
    "__builtin___strncat_chk",
    "__builtin___strncpy_chk",
    "__builtin___stpncpy_chk",
    "__builtin___vsprintf_chk",
    "__builtin___memccpy_chk",
    "__builtin___strlcpy_chk",
    "__builtin___strlcat_chk",
    // C11 atomic builtins (Clang-style)
    "__c11_atomic_init",
    "__c11_atomic_load",
    "__c11_atomic_store",
    "__c11_atomic_exchange",
    "__c11_atomic_compare_exchange_strong",
    "__c11_atomic_compare_exchange_weak",
    "__c11_atomic_fetch_add",
    "__c11_atomic_fetch_sub",
    "__c11_atomic_fetch_and",
    "__c11_atomic_fetch_or",
    "__c11_atomic_fetch_xor",
    "__c11_atomic_thread_fence",
    "__c11_atomic_signal_fence",
];

// Like every switch here, per thread: the driver sets them on the compiler
// thread, and an in-process test compiles on a thread with switches of its
// own.
thread_local! {
    /// `-fno-builtin` and `-fno-builtin-NAME`.
    ///
    /// gcc's rule, which this follows exactly: the flag disables recognition of
    /// builtins **whose name does not begin with `__builtin_`**. The reserved
    /// spellings keep working, and `__has_builtin` keeps answering 1 for them --
    /// verified against gcc, which compiles `__builtin_strcpy` under
    /// `-fno-builtin` and fails to link a bare `alloca`.
    ///
    /// So this affects exactly the bare names c17 answers to: `alloca`,
    /// `offsetof`, `alignof`, `setjmp`, `longjmp`. Those are also the only ones a
    /// user declaration may displace, which is the same boundary for the same
    /// reason -- they are not reserved to the implementation.
    static NO_BUILTIN: Cell<bool> = const { Cell::new(false) };

    /// `-ffreestanding`.
    static FREESTANDING: Cell<bool> = const { Cell::new(false) };

    /// Names disabled individually by `-fno-builtin-NAME`.
    static NO_BUILTIN_FUNCS: RefCell<std::collections::HashSet<String>> =
        RefCell::new(std::collections::HashSet::new());

    /// `-fgnu89-inline`: every `inline` function takes GNU89 semantics.
    ///
    /// The two rules are opposites on the `extern` question. C99 says a
    /// plain `inline` with no `extern` declaration provides *no* external
    /// definition; GNU89 says it is `extern inline` that provides none, and a
    /// plain `inline` emits an out-of-line body like any other function.
    ///
    /// The per-function `__attribute__((__gnu_inline__))` already selects the
    /// GNU rule, and this makes it the default for the whole translation unit.
    static GNU89_INLINE: Cell<bool> = const { Cell::new(false) };
}

/// Select GNU89 inline semantics for every `inline` function.
pub fn set_gnu89_inline(on: bool) {
    GNU89_INLINE.set(on);
}

/// Does an `inline` function without the attribute take the GNU89 rule?
pub fn gnu89_inline() -> bool {
    GNU89_INLINE.get()
}

/// Say the unit is compiled for a freestanding environment
/// (`-ffreestanding`): `__STDC_HOSTED__` is 0.
pub fn set_freestanding() {
    FREESTANDING.set(true);
}

/// Whether the unit is compiled for a freestanding environment.
pub fn freestanding() -> bool {
    FREESTANDING.get()
}

/// Turn off all non-reserved builtins (`-fno-builtin`).
pub fn set_no_builtin() {
    NO_BUILTIN.set(true);
}

/// Record the `-fno-builtin-NAME` set.
pub fn set_no_builtin_funcs(names: std::collections::HashSet<String>) {
    NO_BUILTIN_FUNCS.replace(names);
}

/// Is the bare spelling `name` disabled?
///
/// Answers only about bare spellings; a `__builtin_*` caller never asks,
/// because the flag does not reach them.
pub fn bare_builtin_disabled(name: &str) -> bool {
    NO_BUILTIN.get() || NO_BUILTIN_FUNCS.with_borrow(|set| set.contains(name))
}

/// Check if a name is a supported builtin function.
/// Used by __has_builtin() in the preprocessor when only a string is available.
pub fn is_builtin(name: &str) -> bool {
    SUPPORTED_BUILTINS.contains(&name)
}

/// Whether `target` has the builtin `name`, which is assumed to be one: all
/// of them, except that the `_Float128` constants (`__builtin_inff128` and
/// its siblings) need that type, which macOS does not have, and the
/// Microsoft `va_list` builtins exist only on x86-64.
pub fn available_on(name: &str, target: &crate::target::Target) -> bool {
    (crate::arch::has_float128(target) || !needs_float128(name))
        && (crate::arch::has_float64x(target) || !name.ends_with("f64x"))
        && (target.os == crate::target::Os::MacOS || name != "__builtin___memccpy_chk")
        && crate::kw::spelling_exists_on(name, target.arch)
}

/// Whether builtin `name` computes in `_Float128`: its `f128` forms, and
/// gcc's `q` forms for `__float128`.
fn needs_float128(name: &str) -> bool {
    name.ends_with("f128")
        || matches!(
            name,
            "__builtin_infq"
                | "__builtin_huge_valq"
                | "__builtin_nanq"
                | "__builtin_nansq"
                | "__builtin_fabsq"
                | "__builtin_copysignq"
        )
}

/// Check if a StringId is a supported builtin function (O(1) via tag lookup).
pub fn is_builtin_id(id: crate::strings::StringId) -> bool {
    crate::kw::has_tag(id, crate::kw::BUILTIN)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::strings::StringTable;

    #[test]
    fn test_is_builtin() {
        assert!(is_builtin("__builtin_va_start"));
        assert!(is_builtin("__builtin_memcpy"));
        assert!(is_builtin("__c11_atomic_load"));
        assert!(!is_builtin("__builtin_nonexistent"));
        assert!(!is_builtin("printf"));
    }

    /// The `_Float128` constants are builtins only where the type exists.
    #[test]
    fn test_float128_builtins_need_the_type() {
        use crate::target::{Arch, Os, Target};
        let linux = Target::new(Arch::Aarch64, Os::Linux);
        let macos = Target::new(Arch::Aarch64, Os::MacOS);
        for name in [
            "__builtin_inff128",
            "__builtin_nansf128",
            "__builtin_huge_valf128",
            "__builtin_fabsf128",
            "__builtin_nanq",
            "__builtin_copysignq",
        ] {
            assert!(is_builtin(name), "{name}");
            assert!(available_on(name, &linux), "{name}");
            assert!(!available_on(name, &macos), "{name}");
        }
        assert!(available_on("__builtin_nanf16", &macos));
    }

    /// `_Float64x` needs a format wider than `double`, which Apple's aarch64
    /// lacks; `_Float32x` is `double`'s and exists everywhere.
    #[test]
    fn test_float64x_builtins_need_the_type() {
        use crate::target::{Arch, Os, Target};
        let linux = Target::new(Arch::Aarch64, Os::Linux);
        let macos = Target::new(Arch::Aarch64, Os::MacOS);
        for name in [
            "__builtin_inff64x",
            "__builtin_nansf64x",
            "__builtin_fabsf64x",
            "__builtin_copysignf64x",
        ] {
            assert!(is_builtin(name), "{name}");
            assert!(available_on(name, &linux), "{name}");
            assert!(!available_on(name, &macos), "{name}");
        }
        assert!(available_on("__builtin_huge_valf32x", &macos));
    }

    /// Verify every SUPPORTED_BUILTINS entry has the BUILTIN tag in kw.rs,
    /// ensuring the string list and tag-based lookup can never diverge.
    #[test]
    fn test_supported_builtins_match_kw_tags() {
        let table = StringTable::new();
        for &name in SUPPORTED_BUILTINS {
            let id = table
                .lookup(name)
                .unwrap_or_else(|| panic!("builtin '{}' not pre-interned in kw.rs", name));
            assert!(
                is_builtin_id(id),
                "builtin '{}' is in SUPPORTED_BUILTINS but missing BUILTIN tag in kw.rs",
                name
            );
        }
    }

    /// The other direction, which the check above cannot see.
    ///
    /// A name tagged `BUILTIN` in `kw.rs` but absent from `SUPPORTED_BUILTINS`
    /// is implemented by the parser and denied by `__has_builtin`, so guarded
    /// code takes the fallback branch for a builtin that works. That is not
    /// hypothetical: `__builtin_isinf_sign` and `__builtin_complex` were both
    /// in exactly that state, and documented as supported, until this check
    /// existed to find them.
    #[test]
    fn test_kw_builtin_tags_are_all_registered() {
        let missing: Vec<&str> = crate::kw::tagged_spellings(crate::kw::BUILTIN)
            .into_iter()
            .filter(|name| !SUPPORTED_BUILTINS.contains(name))
            .collect();
        assert!(
            missing.is_empty(),
            "tagged BUILTIN in kw.rs but missing from SUPPORTED_BUILTINS, \
             so __has_builtin answers 0 for them: {missing:?}"
        );
    }
}
