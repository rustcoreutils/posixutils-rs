//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// C99 Standard Library Headers + Predefined Macros Mega-Test
//
// Proves all C89/C99 standard headers compile and key functions work.
// Headers come from system libc (glibc/macOS); our compiler just parses them.
//

use crate::common::{compile_and_run, compile_and_run_aarch64};

#[test]
fn c99_stdlib_headers_mega() {
    let code = r#"
/* Include ALL C89 headers */
#include <assert.h>
#include <ctype.h>
#include <errno.h>
#include <float.h>
#include <limits.h>
#include <locale.h>
#include <math.h>
#include <setjmp.h>
#include <signal.h>
#include <stdarg.h>
#include <stddef.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

/* Include ALL C99 new headers */
#include <complex.h>
#include <fenv.h>
#include <inttypes.h>
#include <iso646.h>
#include <stdbool.h>
#include <stdint.h>
#include <wchar.h>
#include <wctype.h>

int main(void) {
    // ========== C89 HEADERS (returns 1-29) ==========

    // <ctype.h>
    if (!isalpha('A')) return 1;
    if (!isdigit('5')) return 2;
    if (toupper('a') != 'A') return 3;

    // <errno.h>
    errno = 0;
    if (errno != 0) return 4;

    // <float.h>
    if (FLT_MAX < 1e37) return 5;
    if (DBL_MAX < 1e307) return 6;

    // <limits.h>
    if (CHAR_BIT != 8) return 7;
    if (INT_MAX < 2147483647) return 8;

    // <math.h>
    if (sqrt(4.0) < 1.99 || sqrt(4.0) > 2.01) return 9;
    if (fabs(-3.0) < 2.99 || fabs(-3.0) > 3.01) return 10;

    // <setjmp.h>
    jmp_buf env;
    int val = setjmp(env);
    if (val == 0) {
        // first return
    } else {
        return 11;  // should not get here in this test
    }

    // <signal.h>
    // Just verify SIG_DFL exists (don't actually install handlers)
    void (*handler)(int) = SIG_DFL;
    (void)handler;

    // <stdarg.h> — already tested in other mega-tests

    // <stddef.h>
    if (sizeof(size_t) < 4) return 12;
    if (sizeof(ptrdiff_t) < 4) return 13;

    // <stdio.h>
    char buf[64];
    snprintf(buf, sizeof(buf), "%d", 42);
    if (strcmp(buf, "42") != 0) return 14;

    // <stdlib.h>
    if (abs(-42) != 42) return 15;
    if (atoi("123") != 123) return 16;

    // <string.h>
    char s[16];
    memset(s, 0, sizeof(s));
    strcpy(s, "test");
    if (strlen(s) != 4) return 17;
    if (memcmp(s, "test", 4) != 0) return 18;

    // <time.h>
    time_t t = time(NULL);
    if (t == (time_t)-1) return 19;

    // ========== C99 HEADERS (returns 30-49) ==========

    // <stdbool.h>
    bool b = true;
    if (!b) return 30;
    if (false) return 31;

    // <stdint.h>
    int8_t i8 = INT8_MAX;
    uint8_t u8 = UINT8_MAX;
    int32_t i32 = INT32_MAX;
    uint64_t u64 = UINT64_MAX;
    intptr_t ip = (intptr_t)&i8;
    if (i8 != 127) return 32;
    if (u8 != 255) return 33;
    if (i32 != 2147483647) return 34;
    if (ip == 0) return 35;
    (void)u64;

    // <inttypes.h>
    char ibuf[64];
    snprintf(ibuf, sizeof(ibuf), "%" PRId32, (int32_t)42);
    if (strcmp(ibuf, "42") != 0) return 36;
    snprintf(ibuf, sizeof(ibuf), "%" PRIx64, (uint64_t)255);
    if (strcmp(ibuf, "ff") != 0) return 37;

    // <iso646.h>
    int a = 1, c = 0;
    if (a and not c) { /* pass: 1 && !0 = true */ }
    else return 38;
    int d = 0xF0;
    d or_eq 0x0F;  // d |= 0x0F
    if (d != 0xFF) return 39;

    // <fenv.h>
    int round_mode = fegetround();
    if (round_mode != FE_TONEAREST) return 40;

    // <wchar.h>
    wchar_t wc = L'A';
    if (wc != 65) return 41;

    // <wctype.h>
    if (!iswalpha(L'A')) return 42;

    // ========== PREDEFINED MACROS (returns 50-59) ==========
    {
        // __DATE__ — "Mmm dd yyyy"
        const char *date = __DATE__;
        if (strlen(date) != 11) return 50;

        // __TIME__ — "hh:mm:ss"
        const char *tm = __TIME__;
        if (strlen(tm) != 8) return 51;

        // __FILE__
        const char *file = __FILE__;
        if (strlen(file) == 0) return 52;

        // __LINE__
        int line = __LINE__;
        if (line <= 0) return 53;

        // __STDC__ — 1 for conforming
        if (__STDC__ != 1) return 54;

        // __STDC_VERSION__ — at least 199901L (C99)
        if (__STDC_VERSION__ < 199901L) return 55;

        // __STDC_HOSTED__ — 1 for hosted
        if (__STDC_HOSTED__ != 1) return 56;

        // __func__
        if (strcmp(__func__, "main") != 0) return 57;
    }

    // ========== MATH.H C99 ADDITIONS (returns 60-69) ==========
    {
        // Classification macros
        if (!isfinite(1.0)) return 60;
        if (!isinf(INFINITY)) return 61;
        if (!isnan(NAN)) return 62;

        // C99 math functions
        if (round(2.5) < 1.9 || round(2.5) > 3.1) return 63;
        if (fmax(3.0, 5.0) < 4.9 || fmax(3.0, 5.0) > 5.1) return 64;
        if (fmin(3.0, 5.0) < 2.9 || fmin(3.0, 5.0) > 3.1) return 65;
        if (log2(8.0) < 2.9 || log2(8.0) > 3.1) return 66;
        if (exp2(3.0) < 7.9 || exp2(3.0) > 8.1) return 67;
        if (cbrt(27.0) < 2.9 || cbrt(27.0) > 3.1) return 68;

        // HUGE_VALF, INFINITY, NAN
        if (!isinf(HUGE_VALF)) return 69;
    }

    // ========== STDIO.H C99 ADDITIONS (returns 70-79) ==========
    {
        char buf[64];

        // snprintf
        int n = snprintf(buf, 5, "hello world");
        if (n != 11) return 70;  // returns total that would be written
        if (strcmp(buf, "hell") != 0) return 71;

        // %lld
        snprintf(buf, sizeof(buf), "%lld", (long long)1234567890123LL);
        if (strcmp(buf, "1234567890123") != 0) return 72;

        // %zu
        snprintf(buf, sizeof(buf), "%zu", (size_t)42);
        if (strcmp(buf, "42") != 0) return 73;
    }

    // ========== STDLIB.H C99 ADDITIONS (returns 80-89) ==========
    {
        // strtoll
        long long ll = strtoll("9876543210", NULL, 10);
        if (ll != 9876543210LL) return 80;

        // llabs
        if (llabs(-100LL) != 100LL) return 81;

        // atoll
        if (atoll("5000000000") != 5000000000LL) return 82;
    }

    return 0;
}
"#;
    assert_eq!(
        compile_and_run("c99_stdlib_headers_mega", code, &["-lm".to_string()]),
        0,
    );
}

/// A standard header declares what its clause says it declares, and nothing
/// more (C17 7.1.3: identifiers other than those a header declares are not
/// reserved by it).
///
/// glibc gets that by asking the compiler's `<stddef.h>` and `<stdarg.h>` for
/// one definition at a time -- `<string.h>` does `#define __need_size_t` and
/// `#define __need_NULL` before including `<stddef.h>`. c17's builtin headers
/// ignored the protocol and defined everything, so `<string.h>` declared
/// `wchar_t`, `ptrdiff_t` and `max_align_t`, and `<stdio.h>` defined the
/// `va_*` macros. Redefining any of those -- which a program is entitled to
/// do -- was rejected where gcc accepts it.
///
/// `va_list` is deliberately *not* tested here: glibc's `<stdio.h>` declares
/// it under `__USE_XOPEN2K8`, as POSIX requires, and gcc rejects the same
/// redefinition in its default `gnu17` mode. Only `-std=c17` hides it, and
/// c17 does not define `__STRICT_ANSI__` -- see `std_dialect.rs`.
#[test]
fn c99_headers_declare_only_their_own_names() {
    let code = r#"
#include <string.h>
#include <stdio.h>
#include <time.h>

/* A header that wants only size_t and NULL must not bring the va_* macros
   with it (7.21.1 gives <stdio.h> no such macro). */
#if defined(va_arg) || defined(va_start) || defined(va_end) || defined(va_copy)
#error "a header leaked the va_* macros"
#endif

/* 7.24.1, 7.21.1 and 7.27.1 give these headers size_t and NULL (and stdio
   also FILE, time also clock_t &c). None of them declares any of the
   following, so a program may use each name for itself. */
typedef struct { int a; } wchar_t;
typedef struct { int b; } ptrdiff_t;
typedef struct { int c; } max_align_t;

/* What they *do* declare is still there. */
static size_t n = 0;
static void *p = NULL;
static FILE *f;

int main(void) {
    wchar_t w = { 1 };
    ptrdiff_t d = { 2 };
    max_align_t m = { 3 };
    f = 0;
    return (int)n + (p ? 1 : 0) + (f ? 1 : 0) + w.a + d.b + m.c - 6;
}
"#;
    assert_eq!(compile_and_run("c99_header_namespace", code, &[]), 0);
}

/// The other half of the same protocol: a partial include must not stop the
/// full one from completing the set. `<string.h>` asks only for `size_t` and
/// `NULL`, so a later `#include <stddef.h>` still has to deliver
/// `ptrdiff_t`, `wchar_t`, `max_align_t` and `offsetof`.
#[test]
fn c99_stddef_completes_after_a_partial_include() {
    let code = r#"
#include <string.h>
#include <stddef.h>

struct Pair { int a; double b; };

int main(void) {
    ptrdiff_t d = 1;
    wchar_t w = 2;
    max_align_t m;
    size_t n = sizeof(m);
    void *p = NULL;
    if (offsetof(struct Pair, b) == 0) return 1;
    if (n == 0 || p != 0) return 2;
    return (int)d + (int)w - 3;
}
"#;
    assert_eq!(compile_and_run("c99_stddef_completes", code, &[]), 0);
}

/// And the plain case: `<stddef.h>` on its own defines all of it, and does so
/// only once however many times it is included.
#[test]
fn c99_stddef_alone_defines_everything() {
    let code = r#"
#include <stddef.h>
#include <stddef.h>
#include <stdarg.h>
#include <stdarg.h>

struct Pair { int a; double b; };

static int sum(int count, ...) {
    va_list ap;
    va_start(ap, count);
    int t = 0;
    for (int i = 0; i < count; i++) t += va_arg(ap, int);
    va_end(ap);
    return t;
}

int main(void) {
    ptrdiff_t d = 1;
    wchar_t w = 2;
    max_align_t m;
    size_t n = sizeof(m);
    void *p = NULL;
    if (offsetof(struct Pair, b) == 0) return 1;
    if (n == 0 || p != 0) return 2;
    if (sum(3, 10, 20, 30) != 60) return 3;
    return (int)d + (int)w - 3;
}
"#;
    assert_eq!(compile_and_run("c99_stddef_alone", code, &[]), 0);
}

/// `wint_t` has to hold every `wchar_t` value plus `WEOF`, and the two
/// platforms solve that differently: glibc makes it `unsigned int` so `WEOF`
/// is `0xffffffff`, Darwin makes it `int` and spends the negative half of the
/// range instead. `__WINT_TYPE__` was plain `int` on both, so it agreed with
/// neither C library about a type they share -- `__mbstate_t` holds one.
///
/// The claim under test is agreement with the platform, not a particular
/// signedness, so that is what this asserts. Hard-coding glibc's answers is
/// what made the first version of this test fail on macOS, where `mbstate_t`
/// is 128 bytes rather than 8.
#[test]
fn c99_wint_t_matches_the_platform() {
    let code = r#"
#include <wchar.h>
#include <wctype.h>
#include <stdint.h>
#include <stddef.h>

int main(void) {
    /* The predefine and the C library's own typedef must be the same type.
       This is the whole point: they are two spellings of one type, and the
       library's headers build `mbstate_t` out of theirs. */
    if (!_Generic((wint_t)0, __WINT_TYPE__: 1, default: 0)) return 1;

    /* True on both platforms. */
    if (sizeof(wint_t) != 4) return 2;
    if (sizeof(wint_t) != __SIZEOF_WINT_T__) return 3;
    if (WEOF != (wint_t)-1) return 4;

    /* The bounds follow the signedness rather than contradicting it. */
    if ((wint_t)-1 > 0) {
        /* Unsigned, as on glibc: WEOF is the largest value, not a negative. */
        if (WINT_MIN != 0) return 5;
        if (WINT_MAX != 4294967295u) return 6;
    } else {
        /* Signed, as on Darwin. */
        if (WINT_MIN >= 0) return 7;
        if (WINT_MAX != 2147483647) return 8;
    }
    if (WINT_MIN != __WINT_MIN__) return 9;
    if (WINT_MAX != __WINT_MAX__) return 10;

    /* The library agrees about the type it hands back to us. */
    if (towlower(L'A') != (wint_t)L'a') return 11;
    if (iswalpha(L'x') == 0) return 12;

    /* mbstate_t holds a wint_t, so it is at least that big. Its actual size
       is the platform's business -- 8 on glibc, 128 on Darwin. */
    if (sizeof(mbstate_t) < sizeof(wint_t)) return 13;

    /* A read loop ends on WEOF, not on an ordinary wide character. */
    wint_t w = (wint_t)L'q';
    if (w == WEOF) return 14;
    return 0;
}
"#;
    assert_eq!(compile_and_run("wint_platform", code, &[]), 0);
}

/// The `<limits.h>` cases, one program, compiled once per target.
///
/// Consolidates `c99_ssize_max_comes_from_limits_h`,
/// `c99_ssize_max_has_ssize_t_type` and `c99_limits_h_has_the_posix_limits`
/// (and the two `_aarch64` runs). The spurious-redefinition checks on the
/// original programs live in `cc/tests/lex_pp/stdlib_headers_asm.rs`.
///
/// `c99_ssize_max_comes_from_limits_h`: `SSIZE_MAX` belongs to `<limits.h>`
/// (POSIX), not to the compiler. It was predefined, so a program that defines
/// its own, or tests `#ifndef SSIZE_MAX` to learn whether it has included
/// `<limits.h>`, was wrong before it included anything. It comes from the
/// system's `<limits.h>`, which the bundled one forwards to.
///
/// `c99_ssize_max_has_ssize_t_type`: and it is the C library's type:
/// `ssize_t` itself, where `<sys/types.h>` declares it.
///
/// `c99_limits_h_has_the_posix_limits`: POSIX adds its limits to
/// `<limits.h>`, which the system's header defines: the bundled one owns only
/// the integer sizes and forwards to the system's for the rest. It used to
/// stop at the sizes, so `LINE_MAX`, `NGROUPS_MAX`, `IOV_MAX` and the like
/// were undeclared. The POSIX base names are checked everywhere, the XSI ones
/// against glibc; the sizes must still be the compiler's.
const LIMITS_H: &str = r#"
/*
 * Exit codes:
 *   1..4   c99_ssize_max_comes_from_limits_h
 *   11..16 c99_limits_h_has_the_posix_limits
 *   21     c99_ssize_max_has_ssize_t_type
 */

/* The XSI limits (IOV_MAX, LONG_BIT, WORD_BIT) are glibc's under
   _XOPEN_SOURCE, which a program asks for, as with gcc. */
#define _XOPEN_SOURCE 700

/* SSIZE_MAX section: it must not be defined before <limits.h>. */
#ifdef SSIZE_MAX
#error "SSIZE_MAX is defined before <limits.h>"
#endif

/* POSIX limits section: <limits.h>, then <stdio.h>, then <limits.h> again. */
#include <limits.h>
#include <stdio.h>
#include <limits.h>

#if LINE_MAX < _POSIX2_LINE_MAX || NGROUPS_MAX < _POSIX_NGROUPS_MAX
#error "LINE_MAX or NGROUPS_MAX missing or below its POSIX minimum"
#endif
#if RE_DUP_MAX < _POSIX2_RE_DUP_MAX
#error "RE_DUP_MAX missing or below its POSIX minimum"
#endif
#ifdef __linux__
#if IOV_MAX < _XOPEN_IOV_MAX || !defined HOST_NAME_MAX
#error "IOV_MAX missing or below its POSIX minimum, or HOST_NAME_MAX missing"
#endif
#if LONG_BIT != __SIZEOF_LONG__ * CHAR_BIT || WORD_BIT != __SIZEOF_INT__ * CHAR_BIT
#error "LONG_BIT or WORD_BIT wrong"
#endif
#endif

/* SSIZE_MAX section: <limits.h> twice, then <stddef.h> and <stdint.h>. */
#include <limits.h>
#include <limits.h>
#include <stddef.h>
#include <stdint.h>

#if !(SSIZE_MAX > 0 && SSIZE_MAX == SIZE_MAX / 2)
#error "SSIZE_MAX is not usable in #if, or not size_t's signed half"
#endif

/* ssize_t section: <sys/types.h> declares it. */
#include <sys/types.h>

static int t_ssize_limit(void) {
    /* ssize_t is the signed type of size_t's width. */
    if (sizeof(SSIZE_MAX) != sizeof(size_t)) return 1;
    if ((__typeof__(SSIZE_MAX))-1 >= 0) return 2;
    if (SSIZE_MAX != PTRDIFF_MAX) return 3;
    if (_POSIX_SSIZE_MAX != 32767 || SSIZE_MAX < _POSIX_SSIZE_MAX) return 4;
    return 0;
}

static int t_posix_limits(void) {
    if (_POSIX_ARG_MAX != 4096 || _POSIX2_LINE_MAX != 2048) return 11;
    if (CHAR_BIT != __CHAR_BIT__ || INT_MAX != __INT_MAX__) return 13;
    if (LLONG_MIN != -__LONG_LONG_MAX__ - 1 || ULLONG_MAX != (unsigned long long)-1) return 14;
    if (SCHAR_MIN != -128 || UCHAR_MAX != 255 || USHRT_MAX != 65535) return 15;
    if (MB_LEN_MAX < 1) return 16;
    return 0;
}

static int t_ssize_type(void) {
    return _Generic(SSIZE_MAX, ssize_t: 0, default: 21);
}

int main(void) {
    int rc;
    if ((rc = t_ssize_limit()) != 0) return rc;
    if ((rc = t_posix_limits()) != 0) return rc;
    if ((rc = t_ssize_type()) != 0) return rc;
    return 0;
}
"#;

#[test]
fn c99_limits_h_mega() {
    assert_eq!(compile_and_run("limits_h_mega", LIMITS_H, &[]), 0);
}

#[test]
fn c99_limits_h_mega_aarch64() {
    if let Some(rc) = compile_and_run_aarch64("limits_h_mega", LIMITS_H, "-O0") {
        assert_eq!(rc, 0);
    }
}

/// A program may name its own `SSIZE_MAX` when it has not included
/// `<limits.h>`, and one that has not decided yet may ask.
#[test]
fn c99_ssize_max_is_the_programs_without_limits_h() {
    let code = r#"
#ifndef SSIZE_MAX
#define SSIZE_MAX 5
#endif
int main(void) { return SSIZE_MAX - 5; }
"#;
    assert_eq!(compile_and_run("own_ssize_max", code, &[]), 0);
}

/// gcc's `<limits.h>` adds the GNU spellings `LONG_LONG_MIN`,
/// `LONG_LONG_MAX` and `ULONG_LONG_MAX` under glibc's `__USE_GNU` (or,
/// with any other C library, unless `__STRICT_ANSI__`); glibc's
/// vfprintf-internal.c stops with `#error` without them. Without
/// `_GNU_SOURCE` glibc's namespace stays clean of them.
#[test]
fn gnu_long_long_limits() {
    let code = r#"
#define _GNU_SOURCE
#include <limits.h>
#if !defined LONG_LONG_MAX || !defined LONG_LONG_MIN || !defined ULONG_LONG_MAX
#error "GNU long long limits missing"
#endif
#if LONG_LONG_MAX != LLONG_MAX || LONG_LONG_MIN != LLONG_MIN || ULONG_LONG_MAX != ULLONG_MAX
#error "GNU long long limits wrong in #if"
#endif
int main(void) {
    if (_Generic(LONG_LONG_MIN, long long: 0, default: 1)) return 1;
    if (_Generic(ULONG_LONG_MAX, unsigned long long: 0, default: 1)) return 2;
    return !(LONG_LONG_MAX == LLONG_MAX && ULONG_LONG_MAX + 1 == 0);
}
"#;
    assert_eq!(compile_and_run("gnu_long_long_limits", code, &[]), 0);
    #[cfg(target_os = "linux")]
    {
        let clean = r#"
#include <limits.h>
#ifdef LONG_LONG_MAX
#error "LONG_LONG_MAX without _GNU_SOURCE"
#endif
int main(void) { return 0; }
"#;
        assert_eq!(compile_and_run("gnu_long_long_limits_clean", clean, &[]), 0);
    }
}

/// `<complex.h>` belongs to the C library, which declares more than C17 lists:
/// glibc adds `clog10` under `_GNU_SOURCE`, which the program defines. The bundled
/// header used to stand in for glibc's and hid those declarations (guile's
/// numbers.c calls `clog10`). The C17 7.3.1 macros must still hold.
#[cfg(target_os = "linux")]
#[test]
fn c99_complex_h_keeps_the_c_librarys_declarations() {
    let code = r#"
#define _GNU_SOURCE
#include <complex.h>
int main(void) {
    double complex z = CMPLX(10.0, 0.0);
    double complex l = clog10(z);
    if (creal(l) < 0.999 || creal(l) > 1.001) return 1;
    if (sizeof(_Complex_I) != sizeof(float complex)) return 2;
    if (cimag(I * 3.0f) != 3.0f) return 3;
    if (cimag(CMPLXF(0.0f, 2.0f)) != 2.0f) return 4;
    return 0;
}
"#;
    assert_eq!(
        compile_and_run("complex_h_clog10", code, &["-lm".to_string()]),
        0
    );
}
