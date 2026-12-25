//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// C99 bitfield, VLA, packed, and layout integration tests.
//

use crate::common::{compile_and_run, compile_and_run_everywhere};

// ============================================================================
// Declarations that must be accepted
// ============================================================================

/// The header that made the rejection a build blocker.
///
/// Linux-only: `<link.h>` is glibc's dynamic-linker auditing interface and has
/// no macOS equivalent -- the system compiler cannot find it there either, so
/// this is a missing header rather than anything cc could parse.  What the
/// header exercises is covered on every platform by
/// `c99_vector_size_has_a_vector_s_storage` above, which reproduces its shape
/// inline.
#[test]
fn c99_link_h_compiles() {
    let code = r#"
#include <link.h>
int main(void)
{
    /* The layout GCC gives these, checked rather than assumed. */
    if (sizeof(La_x86_64_xmm) != 16 || _Alignof(La_x86_64_xmm) != 16) return 1;
    if (sizeof(La_x86_64_ymm) != 32 || _Alignof(La_x86_64_ymm) != 16) return 2;
    if (sizeof(La_x86_64_zmm) != 64 || _Alignof(La_x86_64_zmm) != 16) return 3;
    if (sizeof(La_x86_64_vector) != 64) return 4;
    return 0;
}
"#;
    // x86-64 only within Linux: the vector typedefs are inside
    // `#ifdef __x86_64__`.
    #[cfg(all(target_os = "linux", target_arch = "x86_64"))]
    assert_eq!(compile_and_run("link_h_compiles", code, &[]), 0);
    #[cfg(not(all(target_os = "linux", target_arch = "x86_64")))]
    let _ = code;
}

/// Bit-field arithmetic and VLA storage cases run at the matrix levels and at -O2.
///
/// Consolidates these single-program tests, one C section each; every
/// original doc comment is the comment above its section:
/// - `c99_bitfield_assignment_expression_value` (exit codes 1..26)
/// - `c99_bitfield_integer_promotion` (exit codes 27..39)
/// - `c99_unary_operators_promote_bitfields` (exit codes 40..54)
/// - `c99_wide_bitfield_arithmetic_at_declared_width` (exit codes 55..78)
/// - `c99_vla_storage_is_released_on_scope_exit` (exit codes 79..84)
#[test]
fn c99_bitfield_and_vla_o2_mega() {
    let code = r#"
// ==== Section 1: t_c99_bitfield_assignment_expression_value (was #[test] c99_bitfield_assignment_expression_value) ====
// Exit codes 1..26 (local code + 0).
//
// C17 6.5.16.1p2: the value of an assignment expression is the value *stored
// in* the object. For a bit-field that is the truncated, sign-extended field
// -- not the value that was written.
//
// The store path always narrowed correctly, so `x.f` read back right; it was
// the value handed to the surrounding expression that was wrong, which only
// shows when the assignment is used rather than performed for its effect.
// Grepping the whole test tree for `if ((s.f = ...) ...)` found nothing, so
// nothing exercised it. gcc.c-torture's `921016-1` does, in one line:
// `if((l.m=j)==j)abort();` with `signed int m:11` and `j` 1081.
//
// `++x.f` is the same question, since `++E` is `E += 1`. The postfix forms
// are not: they yield the value loaded before the update, which the load
// path already narrowed.
struct s3  { signed int f : 3; };
struct u3  { unsigned int f : 3; };
struct s11 { signed int m : 11; };
struct wide { unsigned long long b : 40; };
struct mixed { signed int a : 5; unsigned int b : 5; int pad; };

static int t_c99_bitfield_assignment_expression_value(void) {
    /* Plain assignment: 9 does not fit in 3 signed bits. */
    { struct s3 x; if ((x.f = 9) != 1) return 1; if (x.f != 1) return 2; }
    { struct s3 x; if ((x.f = 7) != -1) return 3; if (x.f != -1) return 4; }
    { struct u3 x; if ((x.f = 9) != 1) return 5; if (x.f != 1) return 6; }
    { struct s11 l; int j = 1081; if ((l.m = j) == j) return 7; }

    /* Compound assignment. */
    { struct s3 x; x.f = 0; if ((x.f += 9) != 1) return 8; }
    { struct u3 x; x.f = 7; if ((x.f += 1) != 0) return 9; }
    { struct s3 x; x.f = 3; if ((x.f -= 7) != -4) return 10; }

    /* Prefix ++/-- yield the stored value; postfix yield the old one. */
    { struct s3 x; x.f = 3; if (++x.f != -4) return 11; if (x.f != -4) return 12; }
    { struct u3 x; x.f = 7; if (++x.f != 0) return 13; if (x.f != 0) return 14; }
    { struct s3 x; x.f = -4; if (x.f-- != -4) return 15; if (x.f != 3) return 16; }
    { struct u3 x; x.f = 0; if (x.f-- != 0) return 17; if (x.f != 7) return 18; }

    /* Through a pointer, which is a separate code path. */
    { struct s3 x; struct s3 *p = &x; if ((p->f = 9) != 1) return 19; }
    { struct s3 x; struct s3 *p = &x; p->f = 3; if (++p->f != -4) return 20; }

    /* A field that exactly fills its declared type must not be narrowed. */
    { struct wide w; if ((w.b = 0xFFFFFFFFFFULL) != 0xFFFFFFFFFFULL) return 21; }

    /* Chained assignment carries the narrowed value along. 25 is 11001 in
       five bits, so a signed :5 field holds -7; 9 would have fit and proved
       nothing. */
    { struct mixed m; int r = (m.a = 25); if (r != -7) return 22; if (m.a != -7) return 23; }
    { struct mixed m; m.pad = (m.b = 33); if (m.pad != 1) return 24; }

    /* Neighbours are untouched by the narrowing. */
    { struct mixed m; m.a = 0; m.b = 0; m.pad = 77;
      if ((m.a = 25) != -7) return 25;
      if (m.b != 0 || m.pad != 77) return 26; }
    return 0;
}

// ==== Section 2: t_c99_bitfield_integer_promotion (was #[test] c99_bitfield_integer_promotion) ====
// Exit codes 27..39 (local code + 26).
//
// C17 6.3.1.1p2: a bit-field takes the integer promotions like any narrow
// integer -- to `int` when `int` can represent all its values, otherwise to
// `unsigned int`.
//
// What makes this its own question is that the width is a property of the
// *member*, not of the type: an `unsigned int f : 7` has type
// `unsigned int`, so asking `integer_promote` about the type alone answers
// "no change" and `b.f - 2` comes out a huge unsigned value where C says -1.
//
// The conversion is made explicit in the tree rather than only in the
// expression's result type, because a comparison takes its signedness from
// its operands and not from its own `int` result: left implicit,
// `b.u7 > -1` still compared unsigned and answered false.
struct b { signed int s7 : 7; unsigned int u7 : 7; unsigned int u31 : 31;
           unsigned int u32 : 32; signed int s32 : 32; };
struct w { unsigned long long b40 : 40; signed long long s40 : 40; };

static int t_c99_bitfield_integer_promotion(void) {
    struct b v; v.s7 = 1; v.u7 = 1; v.u31 = 1; v.u32 = 1; v.s32 = 1;

    /* A field narrower than int promotes to int, whatever its own sign. */
    if (v.u7 - 2 >= 0) return 1;
    if (v.s7 - 2 >= 0) return 2;
    if (v.u31 - 2 >= 0) return 3;
    if (sizeof(v.u7 - 2) != sizeof(int)) return 4;

    /* A cast forces the declared type back, so this one wraps. */
    if ((unsigned)v.u7 - 2 < 0x7fffffffu) return 5;

    /* A field exactly int-wide keeps its own signedness: int cannot hold
       every value of an unsigned :32, so that one promotes to unsigned. */
    if (v.u32 - 2 < 0x7fffffffu) return 6;
    if (v.s32 - 2 >= 0) return 7;

    /* Division and shift see the promoted signedness too. */
    { struct b n; n.s7 = -8; if (n.s7 / 2 != -4) return 8; if (n.s7 >> 1 != -4) return 9; }
    { struct b n; n.s7 = -8; if (n.s7 % 3 != -2) return 10; }

    /* Comparison against a negative constant. */
    { struct b n; n.u7 = 3; if (!(n.u7 > -1)) return 11; }

    /* Wider than int: no promotion, the declared type stands. */
    { struct w w1; w1.b40 = 1; if (sizeof(w1.b40 + 0) != sizeof(unsigned long long)) return 12; }
    { struct w w1; w1.s40 = -1; if (w1.s40 >= 0) return 13; }
    return 0;
}

// ==== Section 3: t_c99_unary_operators_promote_bitfields (was #[test] c99_unary_operators_promote_bitfields) ====
// Exit codes 40..54 (local code + 39).
//
// Unary `-` and `~` take the integer promotions too (C17 6.5.3.3p3, p4), and
// that includes the bit-field rule.
//
// Both operators open-coded the promotion as a `TypeKind` test for
// `_Bool`/`char`/`short`. That is right as far as it goes and cannot see a
// bit-field at all, because the width is a property of the member rather than
// of the type — so `-v.u7 < 0` was false where C and gcc say true. A gap in
// the commit that added bit-field promotion for the *binary* operators: the
// rule went in one place and the unary operators kept their own copy.
//
// Both now route through the same helper, which is the point: two copies of a
// promotion rule is how this happened.
struct B {
    unsigned u7  : 7;
    signed   s7  : 7;
    unsigned u31 : 31;
    unsigned u32 : 32;   /* int cannot hold all of these: stays unsigned */
    unsigned long long u40 : 40;  /* wider than int: no promotion */
};

static int t_c99_unary_operators_promote_bitfields(void) {
    struct B v;
    v.u7 = 1; v.s7 = 1; v.u31 = 1; v.u32 = 1; v.u40 = 1;

    /* Narrower than int promotes to int, so the result is signed. */
    if (!(-v.u7  < 0)) return 1;
    if (!(~v.u7  < 0)) return 2;
    if (!(-v.s7  < 0)) return 3;
    if (!(~v.s7  < 0)) return 4;
    if (!(-v.u31 < 0)) return 5;
    if (!(~v.u31 < 0)) return 6;

    /* Exactly int-wide and unsigned: int cannot represent it, so it stays
       unsigned and the negation wraps instead of going negative. */
    if (-v.u32 < 0) return 7;
    if (~v.u32 < 0) return 8;

    /* Wider than int: the declared type stands, and it is unsigned. */
    if (-v.u40 < 0) return 9;

    /* The promoted type is int, so sizeof says 4 even for a 7-bit field. */
    if (sizeof(-v.u7) != sizeof(int)) return 10;
    if (sizeof(~v.u7) != sizeof(int)) return 11;

    /* An explicit cast still forces the declared type back. */
    if ((unsigned)v.u7 - 2 < 0x7fffffffu) return 12;

    /* Unary + is a no-op but must not undo the promotion either. */
    if (!(-(+v.u7) < 0)) return 13;

    /* And the ordinary narrow integers still promote as they always did. */
    { unsigned char c = 1; if (!(-c < 0)) return 14; }
    { unsigned short h = 1; if (!(~h < 0)) return 15; }
    return 0;
}

// ==== Section 4: t_c99_wide_bitfield_arithmetic_at_declared_width (was #[test] c99_wide_bitfield_arithmetic_at_declared_width) ====
// Exit codes 55..78 (local code + 54).
//
// Arithmetic on a bit-field **wider than `int`** is carried out at the
// field's declared width.
//
// C17 6.7.2.1p10: a bit-field "is interpreted as having a signed or unsigned
// integer type consisting of the specified number of bits". 6.2.5p9 then
// reduces an unsigned result modulo 2^width. So with
// `unsigned long long b : 40` holding 0x100, `x.b << 32` is **zero** — every
// set bit shifts out of the 40-bit type. c17 computed it in 64 bits.
//
// Distinct from the promotion rule: a field *narrower* than `int` promotes to
// `int`, which the type can express. A wider one does not promote at all, and
// carries its bit precision in `TypeData::BitfieldInt` while keeping `sizeof`
// equal to its storage integer (8 bytes), matching gcc everywhere the ABI,
// DWARF, and backends query size.
//
// Which operators carry the width, and from where, was read off gcc:
// arithmetic and bitwise take the **wider** operand's width, so `u40 * u33`
// and `u33 * u40` agree; a shift takes the left operand's alone, per 6.5.7p3;
// a comparison yields `int` and carries nothing.
struct s {
    unsigned long long u33 : 33;
    unsigned long long u40 : 40;
    unsigned long long u41 : 41;
    signed   long long s40 : 40;
};

static int t_c99_wide_bitfield_arithmetic_at_declared_width(void) {
    struct s a = {0x100000, 0x100000, 0x100000, 0};
    struct s b = {0x100000000ULL, 0x100000000ULL, 0x100000000ULL, 0};
    struct s c;
    c.u33 = 0x100; c.u40 = 0x100; c.s40 = -1;

    /* Multiplication overflows out of the field. */
    if (a.u33 * a.u33 != 0) return 1;
    if (a.u40 * a.u40 != 0) return 2;

    /* Mixed widths take the wider, and commute. */
    if (a.u40 * a.u33 != 0) return 3;
    if (a.u33 * a.u40 != 0) return 4;
    if ((a.u33 * a.u41) != (a.u41 * a.u33)) return 5;

    /* Addition and subtraction likewise. */
    if (b.u33 + b.u33 != 0) return 6;
    if ((a.u33 - b.u33) != 0x100100000ULL) return 7;

    /* Shifts take the left operand's width only. */
    if ((a.u33 << 13) != 0) return 8;
    if ((c.u40 << 32) != 0) return 9;
    if ((c.u33 << 25) != 0) return 10;

    /* Unary operators too. */
    if ((unsigned long long)(-a.u33) != 0x1FFF00000ULL) return 11;
    if ((unsigned long long)(~a.u33) != 0x1FFEFFFFFULL) return 12;

    /* Through a conditional, and nested. */
    if ((1 ? a.u33 * a.u33 : 0ULL) != 0) return 13;
    /* 0x100000 is 2^20; cubed is 2^60, which reduces to zero mod 2^33.
       0x100 would have been too small to overflow and proved nothing. */
    if (((a.u33 * a.u33) * a.u33) != 0) return 14;

    /* Mixing a wide bit-field with a plain integer promotes to the full
       underlying integer type (matching gcc: 0xFFFFFFFFFF + 1ULL does not
       wrap modulo 2^40, whereas two bit-fields wrap at their wider width). */
    { struct s m; m.u40 = 0xFFFFFFFFFFULL;
      if ((m.u40 + 1ULL) != 0x10000000000ULL) return 15;
      if ((a.u40 * 0x100000ULL) != 0x10000000000ULL) return 24; }

    /* A signed wide field keeps its sign. */
    if (!(c.s40 < 0)) return 16;
    if (c.s40 != -1) return 17;

    /* A comparison yields int and carries nothing. */
    if ((a.u33 << 13) ? 1 : 0) return 18;

    /* Compound assignment and ++/-- already stored through the field, and
       must keep agreeing. */
    { struct s y; y.u40 = 0x100; y.u40 <<= 32; if (y.u40 != 0) return 19; }
    { struct s y; y.u40 = 0xFFFFFFFFFFULL; y.u40++; if (y.u40 != 0) return 20; }

    /* Narrower-than-int fields are a different rule and must be unaffected:
       they promote to int. */
    { struct n { unsigned u7 : 7; } v; v.u7 = 1;
      if (!(-v.u7 < 0)) return 21;
      if (v.u7 - 2 >= 0) return 22; }

    /* And a field exactly as wide as its type is not narrowed at all. */
    { struct w { unsigned long long f : 64; } v; v.f = 0xFFFFFFFFFFFFFFFFULL;
      if (v.f + 1 != 0) return 23;
      if (v.f != 0xFFFFFFFFFFFFFFFFULL) return 24; }
    return 0;
}

// ==== Section 5: t_c99_vla_storage_is_released_on_scope_exit (was #[test] c99_vla_storage_is_released_on_scope_exit) ====
// Exit codes 79..84 (local code + 78).
//
// A variable-length array's storage is released when control leaves the
// scope of its declaration (C17 6.2.4p7).
//
// c17 never released any of it, so every cycle through a VLA declaration
// grew the stack until the program died: a VLA in a loop body, a backward
// `goto` to a label ahead of the declaration, a `continue` past it, and a
// VLA in a `switch` arm all ran out of stack within a few thousand
// iterations. The torture tests are `20040811-1` and `pr43220`, which use
// the `goto` spelling, but the loop shapes are the common ones.
//
// The counts here are large on purpose: the defect is unbounded growth, so
// a handful of iterations proves nothing.
void *volatile p;

static int t_c99_vla_storage_is_released_on_scope_exit(void) {
    /* A VLA in a loop body, at each loop spelling. */
    for (int i = 0; i < 200000; i++) { int x[i % 500 + 1]; x[0] = i; p = x; }
    { int j = 0; while (j++ < 200000) { int y[j % 500 + 1]; y[0] = j; p = y; } }
    { int k = 0; do { int z[k % 500 + 1]; z[0] = k; p = z; } while (++k < 200000); }

    /* A backward goto to a label ahead of the declaration. */
    {
        int n = 0;
    lab:;
        int g[n % 500 + 1];
        g[0] = 1;
        g[n % 500] = 2;
        p = g;
        if (++n < 200000) goto lab;
    }
    /* The same with the declaration inside a nested block. */
    {
        int n = 0;
    lab2: { int g[n % 500 + 1]; g[0] = 1; p = g; }
        if (++n < 200000) goto lab2;
    }

    /* `continue` past a second declaration. */
    for (int i = 0; i < 200000; i++) {
        int a[i % 500 + 1]; a[0] = i; p = a;
        if (i & 1) continue;
        int b[i % 500 + 1]; b[0] = i; p = b;
    }
    /* `break` out of an inner loop that declares one. */
    for (int i = 0; i < 200000; i++) {
        int a[i % 500 + 1]; a[0] = 1; p = a;
        for (int j = 0; j < 2; j++) { int b[j + 1]; b[0] = 2; p = b; if (j) break; }
    }
    /* A VLA inside a switch arm. */
    for (int i = 0; i < 200000; i++) {
        switch (i & 1) {
        case 0: { int c[i % 500 + 1]; c[0] = 3; p = c; break; }
        default: break;
        }
    }

    /* `continue` out of a switch leaves the whole loop body, including a
       VLA declared before the switch -- a different nesting counter from
       the one `break` asks. */
    for (int i = 0; i < 200000; i++) {
        int a[i % 500 + 1]; a[0] = 1; p = a;
        switch (i & 1) { case 0: continue; default: break; }
    }
    /* `break` out of that switch stays inside the loop body, so the same
       VLA must survive until the body's own exit releases it. */
    for (int i = 0; i < 200000; i++) {
        int b[i % 500 + 1]; b[0] = i; p = b;
        switch (i & 1) { case 0: break; default: break; }
        if (b[0] != i) return 4;
    }

    /* Releasing must not reach an *enclosing* scope's VLA. */
    {
        int n = 4;
        int outer[n];
        outer[0] = 11;
        outer[3] = 44;
        for (int i = 0; i < 100000; i++) { int inner[8]; inner[0] = i; p = inner; }
        if (outer[0] != 11 || outer[3] != 44) return 1;
    }
    /* Nor may it disturb a value read after the restore. */
    {
        int n = 6, total = 0;
        for (int i = 0; i < 1000; i++) {
            int v[n];
            v[0] = i;
            v[n - 1] = i * 2;
            if (i & 1) { total += v[0]; continue; }
            total += v[n - 1];
        }
        if (total != 749000) return 2;
    }
    /* A label reachable only by the jump itself -- the `vla-dealloc-1`
       shape. Nothing runs at the label on the way past, so the jump's
       restore target cannot be something captured there. */
    {
        int n = 0;
        if (0) { lab4:; }
        int v[n % 500 + 1];
        v[0] = 1;
        v[n % 500] = 2;
        p = v;
        if (++n < 200000) goto lab4;
    }

    /* Two VLAs with a label between them: the jump releases only the one
       declared after the label. */
    {
        int m = 0;
        int keep[8];
        keep[0] = 77;
    lab3:;
        int tmp[m % 500 + 1];
        tmp[0] = 1;
        p = tmp;
        if (++m < 200000) goto lab3;
        if (keep[0] != 77) return 3;
    }

    /* A *forward* `goto` out of the block that declared the VLA. The branch
       terminates the block, so the block's own exit emits nothing and drops
       its mark, and the enclosing block has no mark of its own to undo it
       with -- the stack grew every time round. */
    for (int i = 0; i < 200000; i++) {
        { int v[i % 500 + 1]; v[0] = i; p = v; if (v[0] == i) goto fwd; }
    fwd: ;
    }
    /* Out of two nested blocks at once, and out of a `switch` arm. */
    for (int i = 0; i < 200000; i++) {
        {
            int a[i % 500 + 1]; a[0] = 1; p = a;
            { int b[i % 500 + 1]; b[0] = 2; p = b; if (a[0] + b[0] == 3) goto fwd2; }
        }
    fwd2: ;
    }
    for (int i = 0; i < 200000; i++) {
        switch (i & 1) {
        case 0: { int c[i % 500 + 1]; c[0] = 3; p = c; goto fwd3; }
        default: break;
        }
    fwd3: ;
    }

    /* The converse, which must emit *no* restore: C17 6.8.6.1p1 allows a
       forward jump that stays inside the scope, and the array is still live
       at the label. Freeing it there is the way to get this backwards. */
    {
        int n = 64;
        char v[n];
        for (int i = 0; i < 64; i++) v[i] = 7;
        if (n) goto inscope;
        for (int i = 0; i < 64; i++) v[i] = 9;
    inscope:
        if (v[0] != 7 || v[n - 1] != 7) return 5;
    }
    /* And a jump over a *later* declaration in the same block leaves the
       earlier one alone. */
    {
        int n = 8;
        int early[n];
        early[0] = 31;
        if (n) goto after;
        early[0] = 99;
    after:
        if (early[0] != 31) return 6;
    }
    return 0;
}

/* Dispatcher: section k's failure code c is returned as base_k + c. */
int main(void) {
    int r;
    if ((r = t_c99_bitfield_assignment_expression_value()) != 0) return 0 + r;
    if ((r = t_c99_bitfield_integer_promotion()) != 0) return 26 + r;
    if ((r = t_c99_unary_operators_promote_bitfields()) != 0) return 39 + r;
    if ((r = t_c99_wide_bitfield_arithmetic_at_declared_width()) != 0) return 54 + r;
    if ((r = t_c99_vla_storage_is_released_on_scope_exit()) != 0) return 78 + r;
    return 0;
}
"#;
    assert_eq!(
        compile_and_run("c99_bitfield_and_vla_o2_mega", code, &[]),
        0
    );
    assert_eq!(
        compile_and_run(
            "c99_bitfield_and_vla_o2_mega_o2",
            code,
            &["-O2".to_string()]
        ),
        0
    );
}

/// `packed` members and enums, run everywhere (host matrix, -O0, -O2, aarch64).
///
/// Consolidates these single-program tests, one C section each; every
/// original doc comment is the comment above its section:
/// - `c99_packed_member_against_pack_and_aligned` (exit codes 1..14)
/// - `c99_packed_enum_is_its_smallest_integer_type` (exit codes 15..24)
/// - `c99_packed_enum_placements_and_uses` (exit codes 25..39)
#[test]
fn c99_packed_everywhere_mega() {
    let code = r#"
// ==== Section 1: t_c99_packed_member_against_pack_and_aligned (was #[test] c99_packed_member_against_pack_and_aligned) ====
// Exit codes 1..14 (local code + 0).
//
// `packed` on a member against the rest of the alignment rules, on both
// targets: a packed bit-field takes the next free bit and adds no alignment,
// `#pragma pack(n)` caps a member's written `aligned` as well as its type's,
// a struct-level `packed` leaves a member's own `aligned` in force, and a
// union is as aligned as its least-packed member. Every size, offset and
// byte image here is gcc's, the same on x86-64 and aarch64.
#include <stddef.h>
#include <string.h>
struct I { char a; int b:12 __attribute__((packed)); char c; };
struct W { short s; int b:30 __attribute__((packed)); };
struct X { char a; int b:3 __attribute__((packed, aligned(4))); };
#pragma pack(push, 2)
struct J { char a; int b __attribute__((packed)); int c; };
struct K { char a; int b __attribute__((aligned(8))); };
#pragma pack(pop)
#pragma pack(push, 1)
union UK { char a; int b __attribute__((aligned(8))); };
#pragma pack(pop)
struct P { char x; int y; } __attribute__((packed));
struct L { char a; struct P p __attribute__((packed)); int c; };
struct __attribute__((packed)) M { char a; int b __attribute__((aligned(4))); char c; };
union N { char a; int b __attribute__((packed)); };
union N2 { char a; int b __attribute__((packed)); int c; };
typedef int ai8 __attribute__((aligned(8)));
struct T { char a; ai8 b __attribute__((packed)); };
static int image(const void *p, size_t n, const char *want) {
    return memcmp(p, want, n) != 0;
}
static int t_c99_packed_member_against_pack_and_aligned(void) {
    struct I i; struct W w; struct X x;
    if (sizeof(struct I) != 4 || _Alignof(struct I) != 1 || offsetof(struct I, c) != 3) return 1;
    memset(&i, 0, sizeof i); i.b = -1;
    if (image(&i, 4, "\x00\xff\x0f\x00") || i.b != -1) return 2;
    if (sizeof(struct W) != 6 || _Alignof(struct W) != 2) return 3;
    memset(&w, 0, sizeof w); w.b = -1;
    if (image(&w, 6, "\x00\x00\xff\xff\xff\x3f") || w.b != -1) return 4;
    if (sizeof(struct X) != 8 || _Alignof(struct X) != 4) return 5;
    memset(&x, 0, sizeof x); x.b = 3;
    if (image(&x, 8, "\x00\x00\x00\x00\x03\x00\x00\x00") || x.b != 3) return 6;
    if (sizeof(struct J) != 10 || offsetof(struct J, b) != 1 || offsetof(struct J, c) != 6) return 7;
    if (sizeof(struct K) != 6 || _Alignof(struct K) != 2 || offsetof(struct K, b) != 2) return 8;
    if (sizeof(union UK) != 4 || _Alignof(union UK) != 1) return 9;
    if (sizeof(struct L) != 12 || offsetof(struct L, p) != 1 || offsetof(struct L, c) != 8) return 10;
    if (sizeof(struct M) != 12 || _Alignof(struct M) != 4 || offsetof(struct M, c) != 8) return 11;
    if (sizeof(union N) != 4 || _Alignof(union N) != 1) return 12;
    if (sizeof(union N2) != 4 || _Alignof(union N2) != 4) return 13;
    if (sizeof(struct T) != 5 || offsetof(struct T, b) != 1) return 14;
    return 0;
}

// ==== Section 2: t_c99_packed_enum_is_its_smallest_integer_type (was #[test] c99_packed_enum_is_its_smallest_integer_type) ====
// Exit codes 15..24 (local code + 14).
//
// `packed` on an enum makes it the smallest integer type that holds its
// values, as gcc's `-fshort-enums` does for every enum: one byte for
// `{A0, A1}`, signed when an enumerator is negative, two for a value of 300.
// c17 rejected the attribute between `enum` and the tag as a parse error and
// ignored it after the list, leaving a four-byte enum where gcc lays out
// one. Every size here is gcc's, on both targets.
enum __attribute__((packed)) A { A0, A1 };          /* 1 byte, unsigned char */
enum B { B0 = -1, B1 } __attribute__((packed));     /* 1 byte, signed char */
enum __attribute__((__packed__)) C { C0 = 300 };    /* 2 bytes */
enum __attribute__((packed)) D { D0 = 70000 };      /* 4 bytes */
typedef enum __attribute__((packed)) { T0, T1 } T;  /* anonymous, typedef'd */
struct S { char c; enum A a; enum C k; };           /* packed enums keep their natural alignment */
static int t_c99_packed_enum_is_its_smallest_integer_type(void) {
    if (sizeof(enum A) != 1 || _Alignof(enum A) != 1) return 1;
    if (sizeof(enum B) != 1) return 2;
    if (sizeof(enum C) != 2 || _Alignof(enum C) != 2) return 3;
    if (sizeof(enum D) != 4) return 4;
    if (sizeof(T) != 1) return 5;
    if (sizeof(struct S) != 4) return 6;
    enum B b = B0;
    if (b != -1) return 7;
    enum A a = A1;
    if (a + 0 != 1) return 8;
    if (!__builtin_types_compatible_p(enum A, unsigned char)) return 9;
    if (!__builtin_types_compatible_p(enum B, signed char)) return 10;
    return 0;
}

// ==== Section 3: t_c99_packed_enum_placements_and_uses (was #[test] c99_packed_enum_placements_and_uses) ====
// Exit codes 25..39 (local code + 24).
//
// `packed` on an enum in every position gcc reads it, and what a packed
// enum does once declared: gcc ignores it on a forward declaration and
// ignores `aligned` on an enum altogether; bit-fields keep the enum's
// signedness; a value promotes to `int` and the constants stay `int`; a
// member wider than `int` widens the enum to 8 bytes.
// Renamed for the merge: A -> s2_A, A0 -> s2_A0, A1 -> s2_A1, N -> s2_N, T -> s2_T, T0 -> s2_T0, T1 -> s2_T1, W -> s2_W
enum __attribute__((packed)) s2_A { s2_A0, s2_A1, A2 = 200 };      /* between enum and tag */
enum s2_N { N0 = -100, N1 = 100 } __attribute__((packed));    /* after the brace */
typedef enum { s2_T0, s2_T1 } __attribute__((packed)) s2_T;         /* typedef, after the brace */
enum __attribute__((packed)) { X0 = 300 } x;               /* anonymous */
enum __attribute__((packed)) s2_W { W0 = 0x100000000 };       /* needs 8 bytes */
enum F;
enum __attribute__((packed)) F { F0 };                     /* defined packed after a forward declaration */
enum __attribute__((packed)) G;
enum G { G0 };                                             /* packed only on the forward declaration */
enum __attribute__((aligned(8))) AL { AL0 };               /* aligned on an enum is ignored */
enum AL2 { AL20 } __attribute__((aligned(16))) al2;
struct BF { enum s2_A a : 8; enum s2_N n : 3; enum s2_N m : 8; char c; };
__attribute__((noinline)) enum s2_A pick(enum s2_N n, enum s2_A a) { return n < 0 ? a : s2_A0; }
static int t_c99_packed_enum_placements_and_uses(void) {
    if (sizeof(enum s2_A) != 1 || _Alignof(enum s2_A) != 1) return 1;
    if (sizeof(enum s2_N) != 1 || sizeof(s2_T) != 1) return 2;
    if (sizeof x != 2 || _Alignof(x) != 2) return 3;
    if (sizeof(enum s2_W) != 8 || sizeof(W0) != 8) return 4;
    if (sizeof(enum F) != 1 || sizeof(enum G) != 4) return 5;
    if (_Alignof(enum AL) != 4 || _Alignof(al2) != 4) return 6;
    if (sizeof(struct BF) != 4) return 7;
    struct BF b = { A2, -3, N0, 7 };
    if (b.a != 200 || b.n != -3 || b.m != -100 || b.c != 7) return 8;
    /* a packed enum value promotes to int; its constants are int */
    enum s2_N n = N0;
    if (sizeof(n * 2) != 4 || n * 2 != -200 || sizeof(s2_A0) != 4) return 9;
    if (_Generic(n + 0, int: 0, default: 1)) return 10;
    if (!((enum s2_A)-1 > 0) || (enum s2_N)200 != -56) return 11;
    if (pick(N0, A2) != A2 || pick(N1, A2) != s2_A0) return 12;
    enum s2_A arr[4] = { s2_A1, A2, s2_A0, s2_A1 };
    if (sizeof arr != 4 || arr[1] + arr[3] != 201) return 13;
    if (!__builtin_types_compatible_p(s2_T, unsigned char)) return 14;
    if (!__builtin_types_compatible_p(enum s2_N, signed char)) return 15;
    return 0;
}

/* Dispatcher: section k's failure code c is returned as base_k + c. */
int main(void) {
    int r;
    if ((r = t_c99_packed_member_against_pack_and_aligned()) != 0) return 0 + r;
    if ((r = t_c99_packed_enum_is_its_smallest_integer_type()) != 0) return 14 + r;
    if ((r = t_c99_packed_enum_placements_and_uses()) != 0) return 24 + r;
    return 0;
}
"#;
    compile_and_run_everywhere("c99_packed_everywhere_mega", code);
}

/// C17 6.3.1.1p2 + 6.5.15p5: arithmetic arms of `?:` (and GNU `?:` elvis)
/// perform integer promotions on bit-fields before the usual arithmetic
/// conversions, so unsigned bit-fields narrower than `int` yield signed `int`.
#[test]
fn c99_conditional_promotes_bitfields() {
    let code = r#"
struct S {
    unsigned u3:3;
    unsigned u31:31;
    unsigned u32:32;
    unsigned long ul31:31;
    unsigned long ul32:32;
    unsigned long long ull31:31;
    unsigned long long ull32:32;
    unsigned long long ull33:33;
};

__attribute__((noinline)) int check(struct S s, int c) {
    if (((c ? s.u3 : 1) - 100) >= 0) return 1;
    if (((c ? s.u31 : 1) - 100) >= 0) return 2;
    if (((c ? s.u32 : 1) - 100) < 0) return 3;
    if (((c ? s.ul31 : 1) - 100) >= 0) return 4;
    if (((c ? s.ul32 : 1) - 100) < 0) return 5;
    if (((c ? s.ull31 : 1) - 100) >= 0) return 6;
    if (((c ? s.ull32 : 1) - 100) < 0) return 7;
    if (((c ? s.ull33 : 1) - 100) < 0) return 8;
    if (((s.u31 ?: 1) - 100) >= 0) return 9;
    return 0;
}

int main(void) {
    struct S s = { 1, 1, 1, 1, 1, 1, 1, 1 };
    return check(s, 1);
}
"#;
    compile_and_run_everywhere("conditional_promotes_bitfields", code);
}

/// C17 6.7.6.3p7: qualifiers inside the outermost `[]` of an array parameter
/// (`int a[const 2]`, `int a[volatile 2]`, `int a[restrict 2]`) transfer onto
/// the adjusted pointer type, while prototype compatibility ignores top-level
/// parameter qualifiers.
#[test]
fn c99_array_parameter_qualifiers() {
    let code = r#"
void check_proto(int ca[const 2], int va[volatile 2], int ra[restrict 2]);
void check_proto(int ca[const 2], int va[volatile 2], int ra[restrict 2]) {
    _Static_assert(_Generic(&ca, int *const *: 1, default: 0), "const");
    _Static_assert(_Generic(&va, int *volatile *: 1, default: 0), "volatile");
    _Static_assert(_Generic(&ra, int *restrict *: 1, default: 0), "restrict");
    va = ca;
    (void)va;
    (void)ra;
}

void compatible_decl(int a[const 2]);
void compatible_decl(int *a) {
    _Static_assert(_Generic(&a, int **: 1, default: 0), "unqualified def");
    a = 0;
    (void)a;
}

int sum_const(int a[static const 3]) {
    _Static_assert(_Generic(&a, int *const *: 1, default: 0), "static const");
    return a[0] + a[1] + a[2];
}

int main(void) {
    int xs[3] = { 10, 20, 12 };
    check_proto(xs, xs, xs);
    compatible_decl(xs);
    return sum_const(xs) == 42 ? 0 : 1;
}
"#;
    compile_and_run_everywhere("array_parameter_qualifiers", code);
}

#[test]
fn c99_wide_bitfield_unary_mixed_sign_and_underaligned_layout() {
    let code = r#"
#include <stddef.h>
#include <string.h>

struct bf_u33 { unsigned long u : 33; };

struct bf_mix {
    unsigned long u40 : 40;
    long s50 : 50;
    unsigned long u50 : 50;
    long s40 : 40;
    long s41 : 41;
};

typedef int a1int __attribute__((aligned(1)));
typedef short a1short __attribute__((aligned(1)));
typedef int a2int __attribute__((aligned(2)));

typedef struct { char a; a1int b : 20; a1int c : 20; } L8;
typedef struct { char a; a1short b : 9; a1short c : 9; char d; } L9;
typedef struct { char a; a2int b : 25; a2int c : 25; } S10;
typedef struct { char a; a1int b : 1; a1int c : 32; } S16;
typedef struct { char a; a1int b : 1; a1int c : 31; } S17;

static int bytes_eq(const void *p, const unsigned char *exp, size_t n) {
    return memcmp(p, exp, n) == 0;
}

int main(void) {
    /* TYPES-1: unary - and ~ on const/volatile wide bit-fields keep width. */
    struct bf_u33 s = {1};
    const struct bf_u33 cs = {1};
    volatile struct bf_u33 vs = {1};
    struct bf_u33 *p = &s;
    const struct bf_u33 *cp = &s;
    volatile struct bf_u33 *vp = &s;
    unsigned long want_neg = 0x1ffffffffUL;
    unsigned long want_not = 0x1fffffffeUL;
    if ((unsigned long)-s.u != want_neg) return 1;
    if ((unsigned long)-p->u != want_neg) return 2;
    if ((unsigned long)-cs.u != want_neg) return 3;
    if ((unsigned long)-cp->u != want_neg) return 4;
    if ((unsigned long)-vs.u != want_neg) return 5;
    if ((unsigned long)-vp->u != want_neg) return 6;
    if ((unsigned long)~vs.u != want_not) return 7;
    if ((unsigned long)~cs.u != want_not) return 8;
    if ((-vs.u == want_neg) != 1) return 9;

    /* BECORE-7: mixed-sign wide bit-field usual arithmetic conversions. */
    volatile struct bf_mix m = { 1, -5, 1, -5, -5 };
    if ((long long)(m.u40 + m.s50) != -4LL) return 10;
    if (((m.u40 + m.s50) < 0) != 1) return 11;
    if ((long long)(m.u40 + m.s41) != -4LL) return 12;
    if (((m.u40 + m.s41) < 0) != 1) return 13;
    if ((unsigned long long)(m.u40 + m.s40) != ((1ULL << 40) - 4ULL)) return 14;
    if (((m.u40 + m.s40) < 0) != 0) return 15;
    if ((unsigned long long)(m.u50 + m.s40) != ((1ULL << 50) - 4ULL)) return 16;
    if ((m.u40 < m.s50) != 0) return 17;
    if ((m.u40 < m.s41) != 0) return 18;
    if ((m.u40 < m.s40) != 1) return 19;
    if ((long long)(m.u40 + (-5L)) != -4LL) return 20;
    if (((m.u40 + (-5L)) < 0) != 1) return 21;
    if ((long long)(m.s50 + 1U) != -4LL) return 22;
    if (((m.s50 + 1U) < 0) != 1) return 23;

    /* Wide bit-field implicit conversion, _Generic, typeof, and __auto_type. */
    {
        struct bf_u40_max { unsigned long long u40 : 40; long long s40 : 40; };
        volatile struct bf_u40_max b = { 0xffffffffffULL, -1LL };
        int m1 = -1;
        long long neg = -1LL;
        if ((b.u40 == m1) != 1) return 24;
        if ((unsigned long long)(b.u40 / m1) != 1ULL) return 25;
        if ((b.u40 == neg) != 0) return 26;
        if ((b.u40 == b.s40) != 1) return 27;
        if (_Generic(b.u40, unsigned long long: 1, default: 0) != 0) return 28;
        if (_Generic(b.u40 + 1ULL, unsigned long long: 1, default: 0) != 1) return 29;
        __typeof__(b.u40 + 0) t = 0xffffffffffffULL;
        __auto_type a = b.u40 + 0;
        a = 0xffffffffffffULL;
        if (t != 0xffffffffffffULL || a != 0xffffffffffffULL) return 42;
    }

    /* TYPES-4: under-aligned typedef bit-field layout matches GCC. */
    if (sizeof(L8) != 6 || _Alignof(L8) != 1) return 30;
    {
        L8 x;
        const unsigned char eb[6] = { 0x00, 0xff, 0xff, 0x0f, 0x00, 0x00 };
        const unsigned char ec[6] = { 0x00, 0x00, 0x00, 0xf0, 0xff, 0xff };
        memset(&x, 0, sizeof x); x.b = ~0;
        if (!bytes_eq(&x, eb, 6)) return 31;
        memset(&x, 0, sizeof x); x.c = ~0;
        if (!bytes_eq(&x, ec, 6)) return 32;
    }
    if (sizeof(L9) != 5 || _Alignof(L9) != 1 || offsetof(L9, d) != 4) return 33;
    {
        L9 x;
        const unsigned char eb[5] = { 0x00, 0xff, 0x01, 0x00, 0x00 };
        const unsigned char ec[5] = { 0x00, 0x00, 0xfe, 0x03, 0x00 };
        memset(&x, 0, sizeof x); x.b = ~0;
        if (!bytes_eq(&x, eb, 5)) return 34;
        memset(&x, 0, sizeof x); x.c = ~0;
        if (!bytes_eq(&x, ec, 5)) return 35;
    }
    if (sizeof(S10) != 10 || _Alignof(S10) != 2) return 36;
    {
        S10 x;
        const unsigned char eb[10] = { 0x00, 0x00, 0xff, 0xff, 0xff, 0x01, 0x00, 0x00, 0x00, 0x00 };
        const unsigned char ec[10] = { 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0xff, 0xff, 0xff, 0x01 };
        memset(&x, 0, sizeof x); x.b = ~0;
        if (!bytes_eq(&x, eb, 10)) return 37;
        memset(&x, 0, sizeof x); x.c = ~0;
        if (!bytes_eq(&x, ec, 10)) return 38;
    }
    if (sizeof(S16) != 6 || sizeof(S17) != 5) return 39;
    {
        S16 x;
        const unsigned char ec16[6] = { 0x00, 0x00, 0xff, 0xff, 0xff, 0xff };
        memset(&x, 0, sizeof x); x.c = ~0;
        if (!bytes_eq(&x, ec16, 6)) return 40;
        S17 y;
        const unsigned char ec17[5] = { 0x00, 0xfe, 0xff, 0xff, 0xff };
        memset(&y, 0, sizeof y); y.c = ~0;
        if (!bytes_eq(&y, ec17, 5)) return 41;
    }
    return 0;
}
"#;
    compile_and_run_everywhere(
        "wide_bitfield_unary_mixed_sign_and_underaligned_layout",
        code,
    );
}

#[test]
fn c99_wide_bitfield_mixed_rank_compare_switch_and_constexpr() {
    // Keep this TU isolated so `unsigned long long : 40` is NOT pre-interned
    // by any arithmetic expression before `test_eq`.
    let code = r#"
struct Mixed { unsigned long ul40 : 40; long long sll40 : 40; };
struct Wide { unsigned long long u40 : 40; };
extern struct Wide ext_w;

static unsigned long long g_tern = (0 ? ext_w.u40 : -1);
static unsigned long long g_neg  = -(0 ? ext_w.u40 : 1);

static __attribute__((noinline)) int test_eq(volatile struct Mixed *m) {
    return m->ul40 == m->sll40;
}

static __attribute__((noinline)) int test_switch(struct Wide w) {
    switch (w.u40) {
        case -1: return 1;
        default: return 0;
    }
}

int main(void) {
    volatile struct Mixed m = { 0xffffffffffUL, -1LL };
    if (test_eq(&m) != 1) return 1;

    struct Wide w = { 0xffffffffffULL };
    if (test_switch(w) != 1) return 2;

    if (g_tern != 0xffffffffffULL) return 3;
    if (g_neg != 0xffffffffffULL) return 4;
    return 0;
}
"#;
    compile_and_run_everywhere(
        "wide_bitfield_mixed_rank_compare_switch_and_constexpr",
        code,
    );
}

#[test]
fn c99_vector_alignof_matches_gcc() {
    let code = r#"
typedef int v8  __attribute__((vector_size(32)));
typedef int v16 __attribute__((vector_size(64)));
typedef struct { char a; v8 b; } T5;
typedef struct { v16 b; } T6;
typedef union  { char a; v8 b; } U5;
typedef v8 A8[2];
typedef struct { T5 t; } N5;
typedef v8 av8 __attribute__((aligned(32)));
typedef struct { char a; av8 b; } S_av8;
typedef struct __attribute__((aligned(32))) { char a; } S_aligned32;
typedef struct __attribute__((aligned(32))) { v8 b; } S_v8_aligned32;
typedef struct { char a; int x __attribute__((aligned(32))); } S_mem32;
typedef av8 A_av8[2];

int main(void) {
    if (_Alignof(v8) != 16) return 1;
    if (_Alignof(v16) != 16) return 2;
    if (_Alignof(T5) != 16) return 3;
    if (_Alignof(T6) != 16) return 4;
    if (_Alignof(U5) != 16) return 5;
    if (_Alignof(A8) != 16) return 6;
    if (_Alignof(N5) != 16) return 7;
    if (_Alignof(av8) != 32) return 8;
    if (_Alignof(S_av8) != 32) return 9;
    if (_Alignof(S_aligned32) != 32) return 10;
    if (_Alignof(S_v8_aligned32) != 32) return 11;
    if (_Alignof(S_mem32) != 32) return 12;
    if (_Alignof(A_av8) != 32) return 13;
#if defined(__x86_64__)
    if (sizeof(T5) != 64 || __builtin_offsetof(T5, b) != 32) return 14;
#endif
    return 0;
}
"#;
    compile_and_run_everywhere("vector_alignof_matches_gcc", code);
}
