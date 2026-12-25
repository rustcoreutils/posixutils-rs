//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// `__builtin_*_overflow_p` in integer constant expressions.
//

use crate::common::{compile_and_run_everywhere, compile_expect_error};

/// gnulib's intprops.h, as test-intprops.c uses it (sed, libunistring and
/// every other gnulib package run it): with `__builtin_add_overflow_p`
/// available, `INT_ADD_OVERFLOW (a, b)` is
/// `__builtin_add_overflow_p (a, b, (__typeof__ ((a) + (b))) 0)`, and
/// `verify` puts it in a `_Static_assert`. gcc folds it there, and in an
/// enumerator and an array bound; the run-time answer must agree.
#[test]
fn builtins_overflow_p_is_an_integer_constant_expression() {
    compile_and_run_everywhere(
        "overflow_p_constant",
        r#"
#include <limits.h>

#define INT_ADD_OVERFLOW(a, b) \
    __builtin_add_overflow_p (a, b, (__typeof__ ((a) + (b))) 0)
#define INT_SUBTRACT_OVERFLOW(a, b) \
    __builtin_sub_overflow_p (a, b, (__typeof__ ((a) - (b))) 0)
#define INT_MULTIPLY_OVERFLOW(a, b) \
    __builtin_mul_overflow_p (a, b, (__typeof__ ((a) * (b))) 0)
#define verify(R) _Static_assert (R, "verify (" #R ")")

verify (INT_ADD_OVERFLOW (INT_MAX, 1));
verify (!INT_ADD_OVERFLOW (INT_MAX, -1));
verify (INT_SUBTRACT_OVERFLOW (INT_MIN, 1));
verify (INT_MULTIPLY_OVERFLOW (INT_MAX, 2));
verify (INT_ADD_OVERFLOW (UINT_MAX, 1u));
verify (INT_SUBTRACT_OVERFLOW (0u, 1u));
verify (!INT_MULTIPLY_OVERFLOW (LONG_MAX / 2, 2L));
verify (__builtin_add_overflow_p (200, 100, (unsigned char) 0));
verify (!__builtin_mul_overflow_p (INT_MAX, 2, (long long) 0));
verify (__builtin_mul_overflow_p (-1, 1, (unsigned long) 0));
verify (__builtin_add_overflow_p ((unsigned __int128) -1, 1,
                                  (unsigned __int128) 0));

enum { WRAPS = __builtin_mul_overflow_p (1 << 20, 1 << 12, (int) 0) };
static char fits[__builtin_add_overflow_p (100, 27, (signed char) 0) ? 1 : 2];

int main (void)
{
    volatile int max = INT_MAX, one = 1;
    if (WRAPS != 1) return 1;
    if (sizeof fits != 2) return 2;
    if (!INT_ADD_OVERFLOW (max, one)) return 3;
    if (INT_ADD_OVERFLOW (max, -one)) return 4;
    switch (one) {
    case __builtin_sub_overflow_p (0, 1, (unsigned) 0):
        break;
    default:
        return 5;
    }
    return 0;
}
"#,
    );
}

/// A third argument with a side effect is evaluated, so the call is not a
/// constant -- gcc's verdict too.
#[test]
fn builtins_overflow_p_with_a_side_effect_is_not_constant() {
    compile_expect_error(
        "overflow_p_side_effect",
        "int i;\nvoid f(void) { _Static_assert(!__builtin_add_overflow_p(1, 1, i++), \"\"); }\n",
        "expression in static assertion is not constant",
    );
}

/// BUILTIN-1, BUILTIN-2, BECORE-6, BUILTIN-7:
/// - `_p` forms with 128-bit type argument must NEVER store through arg 3;
/// - mixed-width / mixed-signedness 128-bit add/sub/mul overflow flags must
///   match mathematical exactness (and agree with `_Static_assert`);
/// - bit-field third argument to `_p` forms uses the bit-field's precision.
#[test]
fn builtins_overflow_128bit_and_bitfield_matrix() {
    compile_and_run_everywhere(
        "overflow_128bit_and_bitfield",
        r#"
typedef __int128 i128;
typedef unsigned __int128 u128;

struct Bits {
    unsigned u3 : 3;
    int s4 : 4;
    unsigned long long w40 : 40;
    long long sw40 : 40;
};

/* Compile-time _Static_assert must agree with runtime below. */
_Static_assert(!__builtin_add_overflow_p((signed char)1, (i128)-1, (u128)0), "1+(-1)->u128");
_Static_assert(__builtin_add_overflow_p((i128)-1, 0L, (u128)0), "-1+0->u128");
_Static_assert(!__builtin_mul_overflow_p((i128)-1, (i128)-1, (u128)0), "(-1)*(-1)->u128");
_Static_assert(__builtin_add_overflow_p((u128)-1, 0, (i128)0), "u128max+0->i128");
_Static_assert(__builtin_sub_overflow_p((u128)-1, (long)-1, (u128)0), "u128max-(-1)->u128");

int main(void) {
    /* BUILTIN-1: _p forms with 128-bit type arg must NOT dereference/store. */
    volatile i128 va = 1, vb = 2;
    if (__builtin_add_overflow_p(va, vb, (i128)0) != 0) return 1;
    volatile unsigned long ul1 = 10, ul2 = 20;
    if (__builtin_mul_overflow_p(ul1, ul2, (i128)0) != 0) return 2;
    u128 sentinel = 0x123456789ABCDEF0ULL;
    if (__builtin_add_overflow_p(va, vb, (i128)(unsigned long)&sentinel) != 0) return 3;
    if (sentinel != 0x123456789ABCDEF0ULL) return 4;

    /* BUILTIN-2 + BECORE-6: mixed-sign & 128-bit exact overflow checks. */
    {
        volatile signed char a = 1;
        volatile i128 b = -1;
        u128 r = 99;
        if (__builtin_add_overflow(a, b, &r) != 0 || r != 0) return 10;
    }
    {
        volatile i128 a = -1;
        volatile long b = 0;
        u128 r = 99;
        if (__builtin_add_overflow(a, b, &r) != 1 || r != (u128)-1) return 11;
    }
    {
        volatile i128 a = -1, b = -1;
        u128 r = 99;
        if (__builtin_mul_overflow(a, b, &r) != 0 || r != 1) return 12;
    }
    {
        volatile u128 a = ~(u128)0;
        volatile int b = 0;
        i128 r = 99;
        if (__builtin_add_overflow(a, b, &r) != 1 || r != -1) return 13;
    }
    {
        volatile signed char a = -128;
        volatile i128 b = (i128)1 << 126;
        long long r = 99;
        if (__builtin_mul_overflow(a, b, &r) != 1 || r != 0) return 14;
    }
    {
        volatile u128 a = ~(u128)0, b = ~(u128)0;
        short r = 99;
        if (__builtin_add_overflow(a, b, &r) != 1 || r != -2) return 15;
    }
    {
        /* BECORE-6 cases */
        volatile long a = 0;
        volatile u128 b = ~(u128)0;
        int ir = 0;
        long lr = 0;
        u128 ur = 0;
        if (__builtin_add_overflow(a, b, &ir) != 1 || ir != -1) return 16;
        if (__builtin_add_overflow(a, b, &lr) != 1 || lr != -1) return 17;
        volatile long neg1 = -1;
        if (__builtin_sub_overflow(b, neg1, &ur) != 1 || ur != 0) return 18;
    }
    {
        /* Signed i128::MIN exact boundary */
        volatile i128 min128 = -((i128)1 << 126) - ((i128)1 << 126);
        volatile i128 neg1 = -1;
        volatile i128 pos1 = 1;
        i128 ir = 0;
        u128 ur = 0;
        if (__builtin_mul_overflow(min128, pos1, &ir) != 0 || ir != min128) return 19;
        if (__builtin_mul_overflow(min128, neg1, &ir) != 1) return 20;
        if (__builtin_mul_overflow(min128, neg1, &ur) != 0 || ur != ((u128)1 << 127)) return 21;
        if (__builtin_sub_overflow((i128)0, min128, &ur) != 0 || ur != ((u128)1 << 127)) return 22;
        if (__builtin_sub_overflow((i128)0, min128, &ir) != 1) return 23;
        /* Large 64x64->128 boundary */
        volatile u128 big = ((u128)1 << 64);
        if (__builtin_mul_overflow(big, big, &ur) != 1 || ur != 0) return 24;
        volatile u128 almost = ((u128)1 << 64) - 1;
        if (__builtin_mul_overflow(almost, almost, &ur) != 0) return 25;
        if (__builtin_mul_overflow(almost, almost, &ir) != 1) return 26;
    }

    /* BUILTIN-7: bit-field third argument uses bit-field precision. */
    struct Bits bf = { 0, 0, 0, 0 };
    volatile int four = 4, three = 3, neg4 = -4, neg5 = -5;
    if (__builtin_add_overflow_p(four, four, bf.u3) != 1) return 30;
    if (__builtin_add_overflow_p(four, three, bf.u3) != 0) return 31;
    if (__builtin_add_overflow_p(four, four, bf.s4) != 1) return 32;
    if (__builtin_add_overflow_p(four, three, bf.s4) != 0) return 33;
    if (__builtin_add_overflow_p(neg4, neg4, bf.s4) != 0) return 34;
    if (__builtin_add_overflow_p(neg4, neg5, bf.s4) != 1) return 35;
    volatile long long half40 = 1LL << 39;
    if (__builtin_mul_overflow_p(half40, 2, bf.w40) != 1) return 36;
    if (__builtin_mul_overflow_p(half40 - 1, 2, bf.w40) != 0) return 37;
    if (__builtin_mul_overflow_p(half40, 1, bf.sw40) != 1) return 38;
    if (__builtin_mul_overflow_p(-half40, 1, bf.sw40) != 0) return 39;

    return 0;
}
"#,
    );
}
