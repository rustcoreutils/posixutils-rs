//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// C89 Functions Mega-Test
//
// Consolidates: function_pointers, calls, recursion tests from features/
//

use crate::common::compile_and_run;

// ============================================================================
// Mega-test: C89 functions (pointers, calls, recursion)
// ============================================================================

/// C89 functions, with every other matrix-level single-program test of this
/// file, as one program; each section keeps its original test name and doc
/// comment, and the exit-code table is at the top.
///
/// Consolidates: c89_functions_mega, c89_functions_return_type_conversion,
/// c89_functions_int_arg_sign_extension, c89_functions_deref_funcptr_noop,
/// c89_functions_ternary_int_promotion and c89_functions_64bit_conditional.
#[test]
fn c89_functions_mega() {
    let code = r#"
/*
 * Exit codes: each section's own failure codes, offset by its base.
 *     1- 63  c89_functions_mega
 *    71- 80  c89_functions_return_type_conversion
 *    91- 96  c89_functions_int_arg_sign_extension
 *   101-103  c89_functions_deref_funcptr_noop
 *   111-112  c89_functions_ternary_int_promotion
 *   121-122  c89_functions_64bit_conditional
 */

/* ---- c89_functions_mega (exit codes 1-63) ----
 */
// Basic functions
int add(int a, int b) { return a + b; }
int sub(int a, int b) { return a - b; }
int mul(int a, int b) { return a * b; }
int div_fn(int a, int b) { return a / b; }

// Function returning function pointer
typedef int (*binop)(int, int);
binop get_op(char c) {
    switch (c) {
        case '+': return add;
        case '-': return sub;
        case '*': return mul;
        case '/': return div_fn;
        default: return 0;
    }
}

// Recursive functions
int factorial(int n) {
    if (n <= 1) return 1;
    return n * factorial(n - 1);
}

int fibonacci(int n) {
    if (n <= 1) return n;
    return fibonacci(n - 1) + fibonacci(n - 2);
}

// Mutual recursion
int is_even(int n);
int is_odd(int n) {
    if (n == 0) return 0;
    return is_even(n - 1);
}
int is_even(int n) {
    if (n == 0) return 1;
    return is_odd(n - 1);
}

// Variadic count helper
int count_until_zero(int first, ...) {
    // Simple variadic: just return first for testing compilation
    return first;
}

// Function taking function pointer
int apply(int (*f)(int, int), int a, int b) {
    return f(a, b);
}

// Array of function pointers
binop ops[4];

// Struct with function pointer member
struct Calculator {
    binop op;
    int a;
    int b;
};

int calc(struct Calculator *c) {
    return c->op(c->a, c->b);
}

static int t_c89_functions_mega(void) {
    // ========== BASIC FUNCTION CALLS (returns 1-19) ==========
    {
        // Direct calls
        if (add(3, 4) != 7) return 1;
        if (sub(10, 3) != 7) return 2;
        if (mul(6, 7) != 42) return 3;
        if (div_fn(84, 2) != 42) return 4;

        // Nested calls
        if (add(mul(2, 3), 1) != 7) return 5;
        if (mul(add(1, 2), add(3, 4)) != 21) return 6;  // 3 * 7

        // Call result as condition
        if (!add(1, 0)) return 7;
        if (sub(5, 5)) return 8;  // 0 is false
    }

    // ========== FUNCTION POINTERS (returns 20-49) ==========
    {
        // Basic function pointer
        int (*fp)(int, int) = add;
        if (fp(10, 20) != 30) return 20;

        // Reassign function pointer
        fp = sub;
        if (fp(30, 10) != 20) return 21;

        fp = mul;
        if (fp(6, 7) != 42) return 22;

        // Function pointer comparison
        fp = add;
        if (fp != add) return 23;
        if (fp == sub) return 24;

        // Typedef function pointer
        binop op = mul;
        if (op(3, 14) != 42) return 25;

        // Function returning function pointer
        op = get_op('+');
        if (op(20, 22) != 42) return 26;

        op = get_op('*');
        if (op(6, 7) != 42) return 27;

        op = get_op('-');
        if (op(50, 8) != 42) return 28;

        // Function taking function pointer
        if (apply(add, 10, 32) != 42) return 29;
        if (apply(mul, 6, 7) != 42) return 30;

        // Array of function pointers
        ops[0] = add;
        ops[1] = sub;
        ops[2] = mul;
        ops[3] = div_fn;
        if (ops[0](10, 20) != 30) return 31;
        if (ops[2](6, 7) != 42) return 32;

        // Loop over function pointer array
        int results[4];
        results[0] = ops[0](10, 5);  // add: 15
        results[1] = ops[1](10, 5);  // sub: 5
        results[2] = ops[2](10, 5);  // mul: 50
        results[3] = ops[3](10, 5);  // div: 2
        if (results[0] != 15) return 33;
        if (results[1] != 5) return 34;
        if (results[2] != 50) return 35;
        if (results[3] != 2) return 36;

        // Struct with function pointer
        struct Calculator c;
        c.op = add;
        c.a = 10;
        c.b = 32;
        if (calc(&c) != 42) return 37;

        c.op = mul;
        c.a = 6;
        c.b = 7;
        if (calc(&c) != 42) return 38;

        // Calling through pointer to function pointer
        binop *pp = &op;
        *pp = add;
        if ((*pp)(20, 22) != 42) return 39;
    }

    // ========== RECURSION (returns 50-69) ==========
    {
        // Factorial
        if (factorial(0) != 1) return 50;
        if (factorial(1) != 1) return 51;
        if (factorial(5) != 120) return 52;
        if (factorial(6) != 720) return 53;

        // Fibonacci
        if (fibonacci(0) != 0) return 54;
        if (fibonacci(1) != 1) return 55;
        if (fibonacci(5) != 5) return 56;
        if (fibonacci(10) != 55) return 57;

        // Mutual recursion
        if (is_even(0) != 1) return 58;
        if (is_even(4) != 1) return 59;
        if (is_even(5) != 0) return 60;
        if (is_odd(0) != 0) return 61;
        if (is_odd(3) != 1) return 62;
        if (is_odd(4) != 0) return 63;
    }

    // ========== FUNCTION DECLARATIONS/PROTOTYPES (returns 70-79) ==========
    {
        // Forward declaration already tested via is_even/is_odd

        // Function with no parameters
        int no_params(void);  // Would need implementation

        // The compilation success of this file proves prototypes work
    }

    return 0;
}


/* ---- c89_functions_return_type_conversion (exit codes 71-80) ----
 *
 *  Test that return statements properly convert expression types to function return type
 *  This tests a bug where `return -1` in a `long long` function returned 0xFFFFFFFF instead of -1
 */
typedef long long Py_ssize_t;
#define DKIX_EMPTY (-1)

// Function returns 64-bit but expression is 32-bit int
static Py_ssize_t return_minus_one(void) {
    return -1;
}

// Function returns 64-bit via macro (still 32-bit int expression)
static Py_ssize_t return_dkix_empty(void) {
    return DKIX_EMPTY;
}

// More complex case - return from inside loop
static Py_ssize_t return_from_loop(int condition) {
    Py_ssize_t ix;
    for (;;) {
        ix = -1;
        if (ix < 0) {
            return DKIX_EMPTY;
        }
    }
    return -100;
}

// Return smaller types that need sign extension
static long long return_signed_char(void) {
    return (signed char)-1;  // Should be -1, not 255
}

static long long return_short(void) {
    return (short)-1;  // Should be -1, not 65535
}

static long long return_int(void) {
    return (int)-1;  // Should be -1, not 0xFFFFFFFF
}

// Test with unsigned promotion
static unsigned long long return_uint(void) {
    return (unsigned int)0xFFFFFFFF;  // Should stay 0xFFFFFFFF
}

static int t_c89_functions_return_type_conversion(void) {
    // Test direct -1 return
    Py_ssize_t r1 = return_minus_one();
    if (r1 != -1) return 1;
    // Check upper bits are set (sign extended)
    if ((unsigned long long)r1 != 0xFFFFFFFFFFFFFFFFULL) return 2;

    // Test macro return
    Py_ssize_t r2 = return_dkix_empty();
    if (r2 != -1) return 3;
    if ((unsigned long long)r2 != 0xFFFFFFFFFFFFFFFFULL) return 4;

    // Test return from loop
    Py_ssize_t r3 = return_from_loop(1);
    if (r3 != -1) return 5;
    if ((unsigned long long)r3 != 0xFFFFFFFFFFFFFFFFULL) return 6;

    // Test smaller signed types
    if (return_signed_char() != -1) return 7;
    if (return_short() != -1) return 8;
    if (return_int() != -1) return 9;

    // Test unsigned - should zero-extend, not sign-extend
    if (return_uint() != 0xFFFFFFFFULL) return 10;

    return 0;
}
#undef DKIX_EMPTY


/* ---- c89_functions_int_arg_sign_extension (exit codes 91-96) ----
 *
 *  Bug P: literal int -1 passed to long parameter must be sign-extended to 64 bits.
 *  Without the fix, -1 (int 0xFFFFFFFF) arrives as 0x00000000FFFFFFFF (positive)
 *  instead of 0xFFFFFFFFFFFFFFFF (-1L).
 */
long check_long(long x) { return (x == -1L) ? 0 : 1; }
long check_two(long a, long b) { return (a == -1L && b == 42L) ? 0 : 1; }
typedef long ssize_t_like;
ssize_t_like identity(ssize_t_like x) { return x; }

static int t_c89_functions_int_arg_sign_extension(void) {
    /* literal int -1 to long parameter */
    if (check_long(-1)) return 1;
    /* explicit cast (should always work) */
    if (check_long((long)-1)) return 2;
    /* local variable */
    long v = -1;
    if (check_long(v)) return 3;
    /* mixed args: -1 and positive */
    if (check_two(-1, 42)) return 4;
    /* through a typedef */
    if (identity(-1) != -1L) return 5;
    /* -2 to long */
    if (identity(-2) != -2L) return 6;
    return 0;
}


/* ---- c89_functions_deref_funcptr_noop (exit codes 101-103) ----
 *
 *  Bug Q: dereferencing a function pointer is a no-op in C (C99 6.5.3.2).
 *  *func_ptr == func_ptr. Without the fix, c17 emitted a load instruction
 *  that read the first byte of the function's code as a value.
 */
int add_one(int x) { return x + 1; }
typedef int (*func_t)(int);

struct TypeObj { func_t fp; };

static int t_c89_functions_deref_funcptr_noop(void) {
    /* basic deref of function pointer */
    func_t f = *add_one;
    if (f(10) != 11) return 1;

    /* deref through struct member */
    struct TypeObj t;
    t.fp = add_one;
    func_t g = *t.fp;
    if (g(20) != 21) return 2;

    /* call via deref expression */
    if ((*add_one)(40) != 41) return 3;

    return 0;
}


/* ---- c89_functions_ternary_int_promotion (exit codes 111-112) ----
 *
 *  Bug R (partial): ternary expression must promote narrower operand to result type.
 *  `long_val ? long_count : -1` where -1 is int (32-bit) must be sign-extended
 *  to Py_ssize_t (64-bit) before cmov/phi. Without fix, -1 becomes 0x00000000FFFFFFFF.
 */
typedef long tp_Py_ssize_t;
typedef unsigned char tp_Py_UCS1;

static tp_Py_ssize_t default_find(const tp_Py_UCS1 *s, tp_Py_ssize_t n,
    const tp_Py_UCS1 *p, tp_Py_ssize_t m, int mode) {
    tp_Py_ssize_t count = 0;
    /* ... search logic would go here, but we simulate not-found ... */
    (void)s; (void)n; (void)p; (void)m;
    return mode == 2 ? count : -1;
}

static int t_c89_functions_ternary_int_promotion(void) {
    tp_Py_ssize_t r = default_find((const tp_Py_UCS1*)"ab", 2, (const tp_Py_UCS1*)"xy", 2, 1);
    if (r != -1L) return 1;
    /* Also test the count path */
    r = default_find((const tp_Py_UCS1*)"ab", 2, (const tp_Py_UCS1*)"xy", 2, 2);
    if (r != 0) return 2;
    return 0;
}


/* ---- c89_functions_64bit_conditional (exit codes 121-122) ----
 *
 *  Bug R (continued): conditional branch on 64-bit AND result must use testq, not testl.
 *  When `if (value & MASK)` where both are 64-bit (size_t), and the non-zero
 *  bits are only in the upper 32 bits, testl (32-bit test) would see zero
 *  and not take the branch.
 */
typedef unsigned long size_t;
static int t_c89_functions_64bit_conditional(void) {
    /* Simulate: 8-byte chunk with 0xc2 in the high byte */
    size_t value = 0xc261616161616161UL;
    size_t mask  = 0x8080808080808080UL;
    size_t result = value & mask;
    if (!result) return 1;  /* result should be non-zero (0x8000000000000000) */
    /* Also check conditional on the AND directly */
    if (!(value & mask)) return 2;
    return 0;
}

int main(void)
{
    int r;
    if ((r = t_c89_functions_mega()) != 0)
        return 0 + r;
    if ((r = t_c89_functions_return_type_conversion()) != 0)
        return 70 + r;
    if ((r = t_c89_functions_int_arg_sign_extension()) != 0)
        return 90 + r;
    if ((r = t_c89_functions_deref_funcptr_noop()) != 0)
        return 100 + r;
    if ((r = t_c89_functions_ternary_int_promotion()) != 0)
        return 110 + r;
    if ((r = t_c89_functions_64bit_conditional()) != 0)
        return 120 + r;
    return 0;
}
"#;
    assert_eq!(compile_and_run("c89_functions_mega", code, &[]), 0);
}

// ============================================================================
// Calls without a prototype, and identifier-list definitions
// ============================================================================

// A call through a type with no prototype passes each argument as its default
// argument promotion (C17 6.5.2.2p6), and an identifier-list definition
// receives it so and converts it to the declared type (6.9.1p10). c17 passed a
// `float` as a single and read it back as one, which agreed with itself and
// with no other compiler; and on Apple arm64 a stacked `char` took one byte
// where the callee reads an `int`. Eight `int`s first, so the rest are stacked
// on aarch64 as well.

const KNR_CALLEE: &str = r#"
int knr(i0, i1, i2, i3, i4, i5, i6, i7, f, c, s, uc, b, g, h, d)
    int i0, i1, i2, i3, i4, i5, i6, i7;
    float f; char c; short s; unsigned char uc; _Bool b; float g; short h;
    double d;
{
    if (i0 != 1 || i7 != 8) return 1;
    if (f != 1.5f || c != 'k' || s != -300) return 2;
    if (uc != 200 || b != 1) return 3;
    if (g != -2.25f || h != 7 || d != 9.5) return 4;
    return 0;
}
"#;

const KNR_CALLER: &str = r#"
int knr();
int main(void)
{
    float f = 1.5f, g = -2.25f;
    char c = 'k';
    short s = -300, h = 7;
    unsigned char uc = 200;
    _Bool b = 1;
    return knr(1, 2, 3, 4, 5, 6, 7, 8, f, c, s, uc, b, g, h, 9.5);
}
"#;

#[test]
fn c89_functions_identifier_list_parameters_arrive_promoted() {
    let program = format!("{KNR_CALLEE}\n{KNR_CALLER}");
    for opt in ["-O0", "-O2"] {
        assert_eq!(
            compile_and_run(
                &format!("c89_knr_promoted{opt}"),
                &program,
                &[opt.to_string()]
            ),
            0,
            "{opt}"
        );
    }
}

/// Against the platform's own compiler, which is the only check that the
/// promoted types are the ones actually passed.
#[cfg(any(
    all(target_os = "macos", target_arch = "aarch64"),
    all(target_os = "linux", target_arch = "x86_64")
))]
#[test]
fn c89_functions_identifier_list_parameters_interoperate_with_host() {
    crate::common::interop_host("knr", KNR_CALLEE, KNR_CALLER);
}

#[cfg(target_os = "linux")]
#[test]
fn c89_functions_identifier_list_parameters_interoperate_with_gcc_aarch64() {
    if !crate::common::aarch64_cross_available() {
        eprintln!("SKIP: no aarch64 cross toolchain");
        return;
    }
    crate::common::interop_aarch64("knr", KNR_CALLEE, KNR_CALLER);
}

/// A K&R definition preceded by a prototype naming unpromoted `float` receives
/// a 32-bit `float` (matching its callers), whereas an unprototyped K&R
/// definition or one preceded by a `double` prototype narrows from `double`.
#[test]
fn c89_knr_definition_with_float_prototype() {
    let code = r#"
float with_float_proto(float a);
float with_double_proto(double a);

__attribute__((noinline)) float with_float_proto(a)
    float a;
{
    return a * 2.0f;
}

__attribute__((noinline)) float with_double_proto(a)
    float a;
{
    return a * 3.0f;
}

__attribute__((noinline)) float without_proto(a)
    float a;
{
    return a * 4.0f;
}

int main(void) {
    if (with_float_proto(1) != 2.0f) return 1;
    if (with_float_proto(3.5f) != 7.0f) return 2;
    if (with_double_proto(2.0f) != 6.0f) return 3;
    if (without_proto(2.5f) != 10.0f) return 4;
    return 0;
}
"#;
    crate::common::compile_and_run_everywhere("knr_float_prototype", code);
}
