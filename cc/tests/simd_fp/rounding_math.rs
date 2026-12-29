//
// Copyright (c) 2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// `-frounding-math`: the program may change the rounding direction with
// `fesetround`, so a floating-point operation whose result depends on it is
// not folded -- in the optimizer or in the front end -- and runs in whatever
// direction is in force. A result every direction agrees on is still a
// constant, and a static initializer is still evaluated as at translation
// time, to nearest (C17 F.8.5). glibc compiles everything with it.
//

use crate::common::{compile_and_run, compile_and_run_aarch64_with};

/// Each operation, computed in the direction set just before it, against the
/// same operation on `volatile` operands, which nothing folds. gcc 13 with
/// `-frounding-math` gives the same answers at -O0 and -O2, but for the zero
/// difference: gcc folds `1.0 - 1.0` to `+0` though the direction is
/// downward, and C says `-0`.
const ROUNDING_PROGRAM: &str = r#"
#include <fenv.h>
#include <math.h>

static const double static_third = 1.0 / 3.0;   /* at translation time */

static double third(void) { return 1.0 / 3.0; }
static double sum(void) { return 0.1 + 0.7; }
static double product(void) { return 0.1 * 3.0; }
static float narrowed(void) { return (float)0.1; }
static double from_integer(void) { return (double)9007199254740993LL; }
static double cancelled(void) { return 1.0 - 1.0; }
static double exact(void) { return 1.0 / 4.0 + 0.5; }

int main(void)
{
    volatile double one = 1.0, three = 3.0, p1 = 0.1, p7 = 0.7;
    volatile float fl;
    volatile long long big = 9007199254740993LL;
    const int modes[] = { FE_UPWARD, FE_DOWNWARD, FE_TOWARDZERO, FE_TONEAREST };
    for (int i = 0; i < 4; i++) {
        fesetround(modes[i]);
        double want_third = one / three;
        double want_sum = p1 + p7;
        double want_product = p1 * three;
        fl = (float)p1;
        float want_narrowed = fl;
        double want_integer = (double)big;
        if (third() != want_third) return 10 + i;
        if (1.0 / 3.0 != want_third) return 20 + i;
        if (sum() != want_sum) return 30 + i;
        if (product() != want_product) return 40 + i;
        if (narrowed() != want_narrowed) return 50 + i;
        if (from_integer() != want_integer) return 60 + i;
        if (signbit(cancelled()) != signbit(one - one)) return 70 + i;
        if (exact() != 0.75) return 80 + i;
        /* What the front end folds at every level: a condition, and a
           conversion to an integer. */
        if ((1.0 / 3.0 > 0x1.5555555555555p-2) != (want_third > 0x1.5555555555555p-2))
            return 90 + i;
        if ((int)(1.0 / 3.0 * 3.0) != (int)(want_third * three)) return 100 + i;
        int truncated = 1.0 / 3.0 * 3.0;
        if (truncated != (int)(want_third * three)) return 110 + i;
    }
    fesetround(FE_UPWARD);
    double up = one / three;
    fesetround(FE_DOWNWARD);
    double down = one / three;
    fesetround(FE_TONEAREST);
    if (!(up > down)) return 2;
    /* Translation time is to nearest, whatever the direction at run time. */
    if (static_third != one / three) return 3;
    return 0;
}
"#;

/// Under `-frounding-math` every operation above runs in the direction in
/// force, on both targets, at -O0 and -O2.
#[test]
fn codegen_rounding_math_honours_the_dynamic_direction() {
    for opt in ["-O0", "-O2"] {
        let flags = [
            opt.to_string(),
            "-frounding-math".to_string(),
            "-lm".to_string(),
        ];
        assert_eq!(
            compile_and_run("rounding_math", ROUNDING_PROGRAM, &flags),
            0,
            "at {opt}"
        );
        if let Some(code) = compile_and_run_aarch64_with(
            "rounding_math",
            ROUNDING_PROGRAM,
            &[opt, "-frounding-math"],
            &["-lm"],
        ) {
            assert_eq!(code, 0, "on aarch64 at {opt}");
        }
    }
}

/// `-fno-rounding-math` is the default and takes back an earlier
/// `-frounding-math`: at -O2 the inexact quotient is folded, to nearest, so
/// under an upward direction it is not what the division gives.
#[test]
fn codegen_rounding_math_is_off_by_default() {
    let code = r#"
#include <fenv.h>
static double third(void) { return 1.0 / 3.0; }
int main(void)
{
    volatile double one = 1.0, three = 3.0;
    fesetround(FE_UPWARD);
    double folded = third();
    double run = one / three;
    fesetround(FE_TONEAREST);
    return folded == run ? 1 : 0;
}
"#;
    for flags in [
        &["-O2", "-lm"][..],
        &["-O2", "-frounding-math", "-fno-rounding-math", "-lm"],
    ] {
        let flags: Vec<String> = flags.iter().map(|s| s.to_string()).collect();
        assert_eq!(
            compile_and_run("rounding_math_off", code, &flags),
            0,
            "{flags:?}"
        );
    }
}

#[test]
fn fenv_access_rounding_and_exceptions() {
    // Pass a constant through an inline boundary and change modes between
    // calls. The caller's file-scope setting is back to DEFAULT.
    let src = r#"
#include <fenv.h>
#pragma STDC FENV_ACCESS ON
static inline __attribute__((always_inline)) double add(double x) {
    return x + 0x1p-54;
}
#pragma STDC FENV_ACCESS DEFAULT
double caller(void) { return add(1.0); }
int main(void) {
    _Pragma("STDC FENV_ACCESS ON")
    if (fesetround(FE_UPWARD)) return 1;
    double one = 1.0;
    feclearexcept(FE_ALL_EXCEPT);
    volatile double x = one + 0x1p-54;
    if (x != 0x1.0000000000001p0) return 2;
    if (!fetestexcept(FE_INEXACT)) return 3;
    if (caller() != x) return 4;
    if (fesetround(FE_DOWNWARD)) return 5;
    if (caller() != 1.0) return 6;
    feclearexcept(FE_ALL_EXCEPT);
    (void)__builtin_constant_p(one + 0x1p-54);
    (void)(one + 1.0);
    if (fetestexcept(FE_INEXACT)) return 7;
    (void)(one + 0x1p-54);
    if (!fetestexcept(FE_INEXACT)) return 8;
    return 0;
}
"#;
    check_fenv("fenv_access", src, &[]);
}

fn check_fenv(name: &str, src: &str, flags: &[&str]) {
    for strict in [false, true] {
        for opt in ["-O0", "-O1", "-O2"] {
            let mut opts = flags.to_vec();
            if strict {
                opts.push("--strict");
            }
            opts.push(opt);
            let mut native: Vec<String> = opts.iter().map(|s| s.to_string()).collect();
            native.push("-lm".into());
            assert_eq!(
                crate::common::compile_and_run_c17_only(name, src, &native),
                0,
                "{name} at {opt}"
            );
            if let Some(code) = compile_and_run_aarch64_with(name, src, &opts, &["-lm"]) {
                assert_eq!(code, 0, "{name} on aarch64 at {opt}");
            }
        }
    }
}

#[test]
fn fenv_translation_constants() {
    let src = r#"
#pragma STDC FENV_ACCESS ON
int g(int x) {
    switch (x) {
    case (int)(0.1 * 30): return 1;
    case (int)(0.1 * 40) ... (int)(0.1 * 60): return 2;
    }
    return 0;
}
int main(void) {
    return g(3) != 1 || g(4) != 2 || g(6) != 2 || g(7) != 0;
}
"#;
    check_fenv("fenv_translation_constants", src, &[]);
    check_fenv(
        "rounding_case",
        &src.replace("#pragma STDC FENV_ACCESS ON", ""),
        &["-frounding-math"],
    );
    let asm = r##"
#pragma STDC FENV_ACCESS ON
void test(void) { __asm__("# %0"::"i"((int)(0.1*30))); }
"##;
    for (target, immediate) in [("x86_64-linux-gnu", "# $3"), ("aarch64-linux-gnu", "# 3")] {
        let text = crate::common::asm_for_at("fenv_immediate", asm, &["--target", target]);
        assert!(text.lines().any(|l| l.trim() == immediate), "{text}");
    }
}

#[test]
fn fenv_condition_flags() {
    let src = r#"
#include <fenv.h>
#pragma STDC FENV_ACCESS ON
int main(void) {
    int r = 0;
    volatile int s = 0;
    feclearexcept(FE_ALL_EXCEPT);
    if (1.0 / 0.0 > 0) s = 1;
    if (s != 1 || !fetestexcept(FE_DIVBYZERO)) r |= 1;
    feclearexcept(FE_ALL_EXCEPT);
    s = (1.0 / 0.0) ? 0 : 1;
    if (s != 0 || !fetestexcept(FE_DIVBYZERO)) r |= 2;
    feclearexcept(FE_ALL_EXCEPT);
    s = (1.0 / 0.0) && 1;
    if (s != 1 || !fetestexcept(FE_DIVBYZERO)) r |= 4;
    feclearexcept(FE_ALL_EXCEPT);
    volatile int i = (int)1e30;
    if (!fetestexcept(FE_INVALID)) r |= 8;
    feclearexcept(FE_ALL_EXCEPT);
    if (__builtin_nan("") < 1.0) return 64;
    if (!fetestexcept(FE_INVALID)) r |= 16;
    feclearexcept(FE_ALL_EXCEPT);
    s = 1 || (1.0 / 0.0);
    if (fetestexcept(FE_DIVBYZERO)) r |= 32;
    char buf[2] = {0};
    __builtin_memset(buf, 1, (int)(1.0 / 0.0 > 0));
    if (buf[0] != 1 || !fetestexcept(FE_DIVBYZERO)) r |= 128;
    return r;
}
"#;
    check_fenv("fenv_condition_flags", src, &[]);
}

#[test]
fn fenv_library_calls() {
    let src = r#"
#include <fenv.h>
#include <math.h>
#pragma STDC FENV_ACCESS ON
static double initial = sqrt(2.0);
int main(void) {
    int r = 0;
    if (fesetround(FE_DOWNWARD)) return 64;
    if (initial != 0x1.6a09e667f3bcdp0) return 32;
    feclearexcept(FE_ALL_EXCEPT);
    volatile double a = sqrt(2.0);
    if (a != 0x1.6a09e667f3bccp0) r |= 1;
    if (!fetestexcept(FE_INEXACT)) r |= 2;
    feclearexcept(FE_ALL_EXCEPT);
    (void)sqrt(2.0);
    if (!fetestexcept(FE_INEXACT)) r |= 4;
    if (fesetround(FE_UPWARD)) return 64;
    feclearexcept(FE_ALL_EXCEPT);
    volatile double b = fma(1.0, 1.0, 0x1p-80);
    if (b != 0x1.0000000000001p0) r |= 8;
    if (!fetestexcept(FE_INEXACT)) r |= 16;
    return r;
}
"#;
    check_fenv("fenv_library_calls", src, &[]);
    // The call precedes the nested pragma that sets policy for the function.
    let later = r#"
#include <math.h>
#include <fenv.h>
int main(void) {
    if (fesetround(FE_DOWNWARD)) return 1;
    volatile double x = sqrt(2.0);
    {
#pragma STDC FENV_ACCESS ON
        return x != 0x1.6a09e667f3bccp0;
    }
}
"#;
    check_fenv("fenv_later", later, &[]);
    check_fenv(
        "rounding_libm",
        &later.replace("#pragma STDC FENV_ACCESS ON", ""),
        &["-frounding-math"],
    );
}

#[test]
fn fenv_exceptional_library_operands() {
    let src = r#"
#include <fenv.h>
#include <math.h>
#pragma STDC FENV_ACCESS ON
int main(void) {
    volatile double n = -1.0, x = 1.5, v;
    int r = 0;
    feclearexcept(FE_ALL_EXCEPT);
    v = nearbyint(x);
    if (v != 2 || fetestexcept(FE_INEXACT)) r |= 1;
    feclearexcept(FE_ALL_EXCEPT);
    v = rint(x);
    if (v != 2 || !fetestexcept(FE_INEXACT)) r |= 2;
    feclearexcept(FE_ALL_EXCEPT);
    v = sqrt(n);
    if (!isnan(v) || !fetestexcept(FE_INVALID)) r |= 4;
    feclearexcept(FE_ALL_EXCEPT);
    v = n < 0 ? 1.0 : sqrt(n);
    if (v != 1 || fetestexcept(FE_INVALID)) r |= 8;
    feclearexcept(FE_ALL_EXCEPT);
    v = (double)(int)x;
    if (v != 1 || !fetestexcept(FE_INEXACT)) r |= 16;
    feclearexcept(FE_ALL_EXCEPT);
    v = x / (-0.0);
    if (!isinf(v) || !signbit(v) || !fetestexcept(FE_DIVBYZERO)) r |= 32;
    return r;
}
"#;
    check_fenv("exceptional_libm", src, &[]);
}
