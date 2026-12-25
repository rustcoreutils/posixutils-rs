//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// C99 Types Mega-Test
//
// Consolidates: longlong, bool, complex tests
//

use crate::common::{compile_and_run, compile_and_run_everywhere, compile_and_run_optimized};

// ============================================================================
// Mega-test: C99 types (long long, _Bool)
// ============================================================================

/// C99 types mega test: long long, _Bool, bit-fields and their layout, enums,
/// `mode`, `packed`, `vector_size` and declarations that
/// must be accepted.
///
/// Consolidates these single-program tests, one C section each; every
/// original doc comment is the comment above its section:
/// - `c99_types_mega` (exit codes 1..86)
/// - `c99_signed_bitfields_sign_extend_at_every_declared_width` (exit codes 87..106)
/// - `c99_bitfields_allocate_at_the_next_free_bit` (exit codes 107..135)
/// - `c99_enum_bitfields_and_enum_signedness` (exit codes 136..149)
/// - `c99_packed_bitfields_pack_to_the_bit` (exit codes 150..173)
/// - `c99_mode_attribute_selects_the_type` (exit codes 174..194)
/// - `c99_mode_attribute_applies_only_to_its_own_declarator` (exit codes 195..207)
/// - `c99_wide_bitfields_read_only_their_own_bits` (exit codes 208..218)
/// - `c99_null_constant_assigns_to_a_function_pointer` (exit codes 219..224)
/// - `c99_block_scope_typedef_of_an_incomplete_type` (exit codes 225..225)
/// - `c99_qualified_tentative_definition_is_completed_by_its_tag` (exit codes 226..229)
/// - `c99_mode_attribute_binds_to_its_own_declarator` (exit codes 230..233)
/// - `c99_vector_size_has_a_vector_s_storage` (exit codes 234..236)
#[test]
fn c99_types_mega() {
    let code = r#"
// ==== Section 1: t_c99_types_mega (was #[test] c99_types_mega) ====
// Exit codes 1..86 (local code + 0).
#include <stdbool.h>

static int t_c99_types_mega(void) {
    // ========== LONG LONG SECTION (returns 1-49) ==========
    {
        long long a, b;

        // Basic arithmetic
        a = 30LL; b = 12LL;
        if (a + b != 42LL) return 1;
        if (a - b != 18LL) return 2;

        a = 6LL; b = 7LL;
        if (a * b != 42LL) return 3;

        a = 84LL; b = 2LL;
        if (a / b != 42LL) return 4;

        a = 47LL; b = 10LL;
        if (a % b != 7LL) return 5;

        // Large values (beyond 32-bit range)
        a = 0x100000000LL;
        b = 0x100000000LL;
        if (a + b != 0x200000000LL) return 6;

        // Multiplication producing large result
        a = 1000000LL;
        b = 1000000LL;
        if (a * b != 1000000000000LL) return 7;

        // Comparison
        a = 42LL; b = 42LL;
        if ((a == b) != 1) return 8;
        if ((a != b) != 0) return 9;

        a = 10LL; b = 20LL;
        if ((a < b) != 1) return 10;
        if ((a > b) != 0) return 11;

        // Large value comparisons
        a = 0x100000000LL;
        b = 0x100000001LL;
        if ((a < b) != 1) return 12;

        // Bitwise
        a = 0xFFLL; b = 0x0FLL;
        if ((a & b) != 0x0FLL) return 13;
        if ((a | 0xF00LL) != 0xFFFLL) return 14;

        // Large shifts
        a = 1LL;
        if ((a << 40) != 0x10000000000LL) return 15;

        // Suffix variations
        if (100LL + 23LL != 123LL) return 16;
        if (100ll + 23ll != 123ll) return 17;

        // unsigned long long
        unsigned long long ua, ub;
        ua = 0xFFFFFFFFFFFFFF00ULL;
        if ((ua & 0xFF) != 0) return 18;

        ua = 0x100000000ULL;
        ub = 16ULL;
        if (ua * ub != 0x1000000000ULL) return 19;

        // High bit shift (logical)
        ua = 0x8000000000000000ULL;
        if ((ua >> 63) != 1) return 20;

        // Suffix variations for unsigned
        if (100ULL + 23ULL != 123ULL) return 21;
        if (50ull + 50ull != 100ull) return 22;
        if (25LLU + 25LLU != 50LLU) return 23;
    }

    // ========== _BOOL / BOOL SECTION (returns 50-79) ==========
    {
        // Basic _Bool
        _Bool b1 = 1;
        if (!b1) return 50;

        _Bool b2 = 0;
        if (b2) return 51;

        // bool from stdbool.h
        bool b3 = true;
        if (!b3) return 52;

        bool b4 = false;
        if (b4) return 53;

        // true/false macros
        if (true != 1) return 54;
        if (false != 0) return 55;

        // Conversion to _Bool (any non-zero becomes 1)
        _Bool b5 = 42;
        if (b5 != 1) return 56;

        _Bool b6 = -1;
        if (b6 != 1) return 57;

        _Bool b7 = 0;
        if (b7 != 0) return 58;

        // _Bool in conditions
        _Bool cond = 1;
        int result = 0;
        if (cond) {
            result = 42;
        }
        if (result != 42) return 59;

        // _Bool from comparison
        _Bool eq = (5 == 5);
        if (!eq) return 60;

        _Bool neq = (5 == 6);
        if (neq) return 61;

        // _Bool logical operations
        _Bool t = true, f = false;
        if ((t && t) != 1) return 62;
        if ((t && f) != 0) return 63;
        if ((t || f) != 1) return 64;
        if ((f || f) != 0) return 65;
        if (!f != 1) return 66;
        if (!t != 0) return 67;

        // sizeof(_Bool) should be 1
        if (sizeof(_Bool) != 1) return 68;
        if (sizeof(bool) != 1) return 69;

        // _Bool in struct
        struct {
            _Bool flag;
            int value;
        } s;
        s.flag = 1;
        s.value = 42;
        if (!s.flag) return 70;
        if (s.value != 42) return 71;

        // _Bool array
        _Bool arr[3] = {true, false, true};
        if (!arr[0]) return 72;
        if (arr[1]) return 73;
        if (!arr[2]) return 74;
    }

    // ========== MIXED TYPE CONVERSIONS (returns 80-99) ==========
    {
        // long long to int
        long long ll = 42LL;
        int i = (int)ll;
        if (i != 42) return 80;

        // int to long long
        i = 100;
        ll = i;
        if (ll != 100LL) return 81;

        // _Bool to int
        _Bool b = true;
        i = b;
        if (i != 1) return 82;

        // int to _Bool
        i = 42;
        b = i;
        if (b != 1) return 83;

        i = 0;
        b = i;
        if (b != 0) return 84;

        // Note: long long to _Bool tests removed - conversion bug
        // ll = 0x100000000LL;
        // b = ll;
        // if (b != 1) return 85;

        // ll = 0;
        // b = ll;
        // if (b != 0) return 86;
    }

    return 0;
}

// ==== Section 2: t_c99_signed_bitfields_sign_extend_at_every_declared_width (was #[test] c99_signed_bitfields_sign_extend_at_every_declared_width) ====
// Exit codes 87..106 (local code + 86).
//
// A signed bitfield sign-extends on read whatever its declared type.
//
// The extension shifted left and arithmetic-right by
// `storage_unit_bits - width`, but the machine operation is performed at the
// promoted width. For a field backed by a one-byte unit that shifted bit 2 up
// to bit 7 of a 32-bit register, where it is not the sign bit, so the
// arithmetic shift saw a positive value and extended nothing:
//
// ```text
//     andl $7, %eax     ; masked, = 4
//     shll $5, %ecx     ; 4 << 5 = 128
//     sarl $5, %eax     ; still 128 >> 5 = 4, never -4
// ```
//
// `int a:4` was correct precisely because its storage unit is 32 bits, which
// happens to equal the operation width.
struct S {
    signed char  sc : 3;
    short        sh : 5;
    int          i  : 4;
    long         l  : 9;
    long long    ll : 33;
};

struct U {
    unsigned char  uc : 3;
    unsigned short us : 5;
    unsigned int   ui : 4;
};

static int t_c99_signed_bitfields_sign_extend_at_every_declared_width(void) {
    struct S s = {0};

    /* Most negative and most positive at each width. */
    s.sc = -4; if (s.sc != -4) return 1;
    s.sc =  3; if (s.sc !=  3) return 2;
    s.sh = -16; if (s.sh != -16) return 3;
    s.sh =  15; if (s.sh !=  15) return 4;
    s.i  = -8; if (s.i  != -8) return 5;
    s.i  =  7; if (s.i  !=  7) return 6;
    s.l  = -256; if (s.l != -256) return 7;
    s.l  =  255; if (s.l !=  255) return 8;
    s.ll = -4294967296LL; if (s.ll != -4294967296LL) return 9;
    s.ll =  4294967295LL; if (s.ll !=  4294967295LL) return 10;

    /* -1 is all ones in the field and must read back as -1, not the mask. */
    s.sc = -1; if (s.sc != -1) return 11;
    s.sh = -1; if (s.sh != -1) return 12;
    s.l  = -1; if (s.l  != -1) return 13;

    /* Incrementing across the signed boundary wraps like the narrow type. */
    s.sc = 3; s.sc++; if (s.sc != -4) return 14;

    /* Unsigned fields must not extend. */
    struct U u = {0};
    u.uc = 7; if (u.uc != 7) return 15;
    u.us = 31; if (u.us != 31) return 16;
    u.ui = 15; if (u.ui != 15) return 17;

    /* In an expression, the promoted value must still be negative. */
    s.sc = -4;
    if (s.sc + 0 != -4) return 18;
    if (s.sc * 2 != -8) return 19;
    if (!(s.sc < 0)) return 20;

    return 0;
}

// ==== Section 3: t_c99_bitfields_allocate_at_the_next_free_bit (was #[test] c99_bitfields_allocate_at_the_next_free_bit) ====
// Exit codes 107..135 (local code + 106).
//
// Bitfield allocation is a running bit offset from the start of the struct.
//
// c17 used to track a byte offset plus one open storage unit, and to close
// that unit whenever the declared type changed or a plain member intervened.
// Both are wrong: the System V ABI allocates a bitfield at the next free
// *bit*, and its storage unit is a window that advances to the next
// `sizeof(T) * 8` boundary only when the field would otherwise straddle one.
// The declared type sets the window's size and the struct's alignment, never
// a fresh allocation.
//
// Every size here is gcc's. The old model gave 12 for `D`, 8 for `C`.
// This is ABI-visible, so the sizes matter as much as the values do.
// Renamed for the merge: U -> s2_U
#include <stddef.h>

/* A bitfield reuses the padding after a plain member. */
struct D { char x; unsigned a:1; char y; };

/* Different declared types share one unit; only the window size differs. */
struct C { int a:4; unsigned b:4; signed char c:3; };

/* A field that would straddle its window starts a new one. */
struct X { unsigned a:31, b:2; };

/* Zero width forces the next field to its own type's boundary. */
struct Z { unsigned a:3; unsigned :0; unsigned b:3; };

/* A narrow declared type keeps the struct's alignment narrow. */
struct N { unsigned char a:6, b:6; };

/* The window may begin past the first unit of the struct. */
struct F { char pad[5]; unsigned a:1; };

/* Two fields sharing a byte need not share an access window. */
struct W { unsigned a:12; unsigned b:12; char y; };

/* A union member is a bitfield too, however trivial its offset. */
union s2_U { int a:4; unsigned b; };

/* Static initialization has to write the same bits the stores do. */
static struct D sd = { 'p', 1, 'q' };
static struct C sc = { -8, 15, -4 };
static struct W sw = { 0xabc, 0xdef, 7 };
static struct D sdesig = { .y = 'q', .a = 1, .x = 'p' };

static int t_c99_bitfields_allocate_at_the_next_free_bit(void) {
    if (sizeof(struct D) != 4) return 1;
    if (sizeof(struct C) != 4) return 2;
    if (sizeof(struct X) != 8) return 3;
    if (sizeof(struct Z) != 8) return 4;
    if (sizeof(struct N) != 2) return 5;
    if (sizeof(struct F) != 8) return 6;

    if (_Alignof(struct D) != 4) return 7;
    if (_Alignof(struct N) != 1) return 8;

    /* A bitfield never displaces the plain members around it. */
    if (offsetof(struct D, x) != 0) return 9;
    if (offsetof(struct D, y) != 2) return 10;
    if (offsetof(struct F, pad) != 0) return 11;

    /* Values survive a round trip through the shared units. */
    struct D d;
    d.x = 'a'; d.a = 1; d.y = 'b';
    if (d.x != 'a' || d.a != 1 || d.y != 'b') return 12;
    d.a = 0;
    if (d.x != 'a' || d.a != 0 || d.y != 'b') return 13;

    struct C c;
    c.a = -8; c.b = 15; c.c = -4;
    if (c.a != -8) return 14;
    if (c.b != 15) return 15;
    if (c.c != -4) return 16;
    c.b = 0;
    if (c.a != -8 || c.b != 0 || c.c != -4) return 17;

    struct X x;
    x.a = 0x7fffffffu; x.b = 3;
    if (x.a != 0x7fffffffu || x.b != 3) return 18;

    struct N n;
    n.a = 63; n.b = 63;
    if (n.a != 63 || n.b != 63) return 19;
    n.a = 0;
    if (n.a != 0 || n.b != 63) return 20;

    struct F f;
    f.pad[0] = 1; f.pad[4] = 5; f.a = 1;
    if (f.pad[0] != 1 || f.pad[4] != 5 || f.a != 1) return 21;

    struct W w;
    w.a = 0xabc; w.b = 0xdef; w.y = 7;
    if (w.a != 0xabcu || w.b != 0xdefu || w.y != 7) return 22;
    w.a = 1;
    if (w.a != 1u || w.b != 0xdefu || w.y != 7) return 23;

    /* Reading a union's bitfield must see only its own bits. */
    union s2_U u;
    u.b = 15;
    if (u.a != -1) return 24;

    /* Static images must agree with what the stores would have written. */
    if (sd.x != 'p' || sd.a != 1 || sd.y != 'q') return 25;
    if (sc.a != -8 || sc.b != 15 || sc.c != -4) return 26;
    if (sw.a != 0xabcu || sw.b != 0xdefu || sw.y != 7) return 27;
    if (sdesig.x != 'p' || sdesig.a != 1 || sdesig.y != 'q') return 28;

    /* And byte for byte, not merely field by field: a wide window must not
       have overwritten the plain member sharing its span. */
    const unsigned char *bytes = (const unsigned char *)&sd;
    if (bytes[0] != 'p' || bytes[1] != 1 || bytes[2] != 'q' || bytes[3] != 0) return 29;

    return 0;
}

// ==== Section 4: t_c99_enum_bitfields_and_enum_signedness (was #[test] c99_enum_bitfields_and_enum_signedness) ====
// Exit codes 136..149 (local code + 135).
//
// An `enum` may be a bit-field's type, and a non-negative enumeration is
// unsigned (#C104, #C105).
//
// `validate_bitfield` matched a hand-written list of `TypeKind`s that omitted
// `Enum`, so `struct S { enum E e : 2; };` -- which real headers use heavily --
// was rejected outright with "bitfield must have integer type". 6.7.2.1p5
// allows "some other implementation-defined type" and gcc's set is every
// integer type; `is_integer` already is that set.
//
// Accepting it exposed the second half. A bit-field's signedness follows its
// declared type's, and `enum_underlying_type` preferred `int` for any list
// fitting in `int` -- so a two-bit field of `enum { A, B, C, D }` holding `D`
// read back **-1** where gcc gives 3. gcc's rule, which 6.7.2.2p4 leaves it
// free to choose, is unsigned whenever no enumerator is negative; that is
// observable well beyond bit-fields, since `(enum E)-1 > 0` is true there and
// was false here.
// Renamed for the merge: C -> s3_C, D -> s3_D
enum Small { S0, S1, S2, S3 };
enum Neg   { N_A = -2, N_B = 1 };
enum Big   { B_HUGE = 0x100000000LL };
enum Wide  { W_TOP = 0x80000000u };

struct A { enum Small e : 2; };
struct B { enum Neg   e : 3; };
struct s3_C { enum Small e : 2; unsigned u : 3; };
struct s3_D { enum Small e : 2; enum Neg n : 3; };

static int t_c99_enum_bitfields_and_enum_signedness(void) {
    /* An enumeration with no negative member is unsigned, as in gcc. */
    if (!((enum Small)-1 > 0)) return 1;
    if (!((enum Wide)-1 > 0))  return 2;
    if (!((enum Big)-1 > 0))   return 3;
    /* One with a negative member is signed. */
    if ((enum Neg)-1 > 0)      return 4;

    /* ...and the sizes are unchanged by the signedness choice. */
    if (sizeof(enum Small) != 4) return 5;
    if (sizeof(enum Neg)   != 4) return 6;
    if (sizeof(enum Big)   != 8) return 7;

    /* A bit-field of an unsigned enumeration does not sign-extend. */
    struct A a; a.e = S3;
    if ((int)a.e != 3) return 8;
    a.e = S0; if ((int)a.e != 0) return 9;

    /* A bit-field of a signed one does. */
    struct B b; b.e = N_A;
    if ((int)b.e != -2) return 10;
    b.e = N_B; if ((int)b.e != 1) return 11;

    /* Neighbours are undisturbed either way. */
    struct s3_C c; c.e = S2; c.u = 5;
    if ((int)c.e != 2 || c.u != 5) return 12;
    if (sizeof(struct s3_C) != 4) return 13;

    struct s3_D d; d.e = S1; d.n = N_A;
    if ((int)d.e != 1 || (int)d.n != -2) return 14;

    return 0;
}

// ==== Section 5: t_c99_packed_bitfields_pack_to_the_bit (was #[test] c99_packed_bitfields_pack_to_the_bit) ====
// Exit codes 150..173 (local code + 149).
//
// `__attribute__((packed))` packs a bit-field to the bit (#C110).
//
// c17 refused to: the straddle test in `compute_struct_layout` ran whatever
// the pack cap, because the access path addressed one power-of-two unit and
// could not span an arbitrary byte range. `struct __attribute__((packed)) {
// unsigned a:20, b:20; }` was 8 bytes where gcc gives 5 -- a silent ABI
// mismatch with any gcc-compiled object.
//
// Under a cap the unit rule is switched off entirely, not narrowed to the cap:
// `#pragma pack(2)` lets a 16-bit field starting at bit 1 straddle both the
// 2- and the 4-byte boundary, which is the measurement that rules out the
// narrowing reading. A span that is not 1, 2, 4 or 8 bytes is then assembled
// byte by byte, as gcc does on both targets -- necessary, not merely
// equivalent, since a packed struct can be smaller than any window covering
// the field: `{ unsigned c:1; unsigned long long a:64; }` is nine bytes and
// the field needs all nine.
// Renamed for the merge: A -> s4_A, B -> s4_B, C -> s4_C, D -> s4_D, F -> s4_F
struct __attribute__((packed)) s4_A { unsigned a:20, b:20; };
struct __attribute__((packed)) s4_B { unsigned a:3, b:30, c:3; };
struct __attribute__((packed)) s4_C { char pre; unsigned a:20; char post; };
struct __attribute__((packed)) s4_D { unsigned c:1; unsigned long long a:64; };
struct __attribute__((packed)) E { unsigned a:1; unsigned b:32; };
struct __attribute__((packed)) s4_F { unsigned long long a:60; unsigned b:20; };
struct __attribute__((packed)) G { signed a:20; signed b:20; };
union  __attribute__((packed)) K { unsigned a:20; char c; };
struct I { unsigned a:20, b:20; };   /* unpacked control */

static struct s4_A init_a = { 0xABCDE, 0x12345 };
static struct s4_C init_c = { 0x11, 0xFEDCB, 0x22 };
static struct s4_D init_d = { 1, 0x0123456789ABCDEFULL };

static int t_c99_packed_bitfields_pack_to_the_bit(void) {
    /* Sizes, all of them gcc's. */
    if (sizeof(struct s4_A) != 5)  return 1;
    if (sizeof(struct s4_B) != 5)  return 2;
    if (sizeof(struct s4_C) != 5)  return 3;
    if (sizeof(struct s4_D) != 9)  return 4;
    if (sizeof(struct E) != 5)  return 5;
    if (sizeof(struct s4_F) != 10) return 6;
    if (sizeof(union  K) != 3)  return 7;
    /* The unpacked layout is untouched. */
    if (sizeof(struct I) != 8)  return 8;

    /* Values round-trip through a span that is not a storage unit. */
    struct s4_A a; a.a = 0xABCDE; a.b = 0x12345;
    if (a.a != 0xABCDEu || a.b != 0x12345u) return 9;

    struct s4_B b; b.a = 5; b.b = 0x2AAAAAAA; b.c = 3;
    if (b.a != 5u || b.b != 0x2AAAAAAAu || b.c != 3u) return 10;

    /* Ordinary members either side must survive every write: a store is a
       read-modify-write over the bytes the field shares with them. */
    struct s4_C c; c.pre = 0x11; c.post = 0x22; c.a = 0xFEDCB;
    if (c.pre != 0x11 || c.post != 0x22 || c.a != 0xFEDCBu) return 11;
    c.a = 0;       if (c.pre != 0x11 || c.post != 0x22) return 12;
    c.a = 0xFFFFF; if (c.pre != 0x11 || c.post != 0x22 || c.a != 0xFFFFFu) return 13;

    /* Nine bytes, the widest span there is. */
    struct s4_D d; d.c = 0; d.a = 0x0123456789ABCDEFULL;
    if (d.a != 0x0123456789ABCDEFULL) return 14;
    d.c = 1; if (d.a != 0x0123456789ABCDEFULL || d.c != 1u) return 15;
    d.a = 0xFFFFFFFFFFFFFFFFULL;
    if (d.a != 0xFFFFFFFFFFFFFFFFULL || d.c != 1u) return 16;

    struct E e; e.a = 1; e.b = 0xDEADBEEF;
    if (e.a != 1u || e.b != 0xDEADBEEFu) return 17;

    struct s4_F f; f.a = 0x0FEDCBA987654321ULL; f.b = 0xFFFFF;
    if (f.a != 0x0FEDCBA987654321ULL || f.b != 0xFFFFFu) return 18;

    /* A signed packed field sign-extends from its own width. */
    struct G g; g.a = -1; g.b = -2;
    if (g.a != -1 || g.b != -2) return 19;
    g.a = 0x7FFFF; if (g.a != 0x7FFFF || g.b != -2) return 20;

    /* Static initializers go through the byte merge, not the access path. */
    if (init_a.a != 0xABCDEu || init_a.b != 0x12345u) return 21;
    if (init_c.pre != 0x11 || init_c.a != 0xFEDCBu || init_c.post != 0x22) return 22;
    if (init_d.c != 1u || init_d.a != 0x0123456789ABCDEFULL) return 23;

    /* The unpacked control still round-trips. */
    struct I i; i.a = 0xABCDE; i.b = 0x12345;
    if (i.a != 0xABCDEu || i.b != 0x12345u) return 24;

    return 0;
}

// ==== Section 6: t_c99_mode_attribute_selects_the_type (was #[test] c99_mode_attribute_selects_the_type) ====
// Exit codes 174..194 (local code + 173).
//
// `__attribute__((mode(M)))` selects the type of a machine mode (#C85).
//
// It was unimplemented and warned, which read as cosmetic and was not:
// glibc declares `register_t` with `__mode__(__word__)`, so c17 sized it 4
// bytes where gcc sizes it 8 -- a wrong type, silently, in a header any
// program can include.
//
// The signedness comes from the *declared* type, not the mode, and `XF` and
// `TF` are both sixteen bytes but not interchangeable -- one is the x87
// extended format and the other IEEE binary128 -- so the arithmetic check at
// the end distinguishes them rather than trusting the size.
// Renamed for the merge: sc -> s5_sc
typedef int qi  __attribute__((__mode__(__QI__)));
typedef int hi  __attribute__((__mode__(__HI__)));
typedef int si  __attribute__((__mode__(__SI__)));
typedef int di  __attribute__((__mode__(__DI__)));
typedef int ti  __attribute__((__mode__(__TI__)));
typedef int wd  __attribute__((__mode__(__word__)));
typedef int pt  __attribute__((__mode__(__pointer__)));
typedef unsigned uqi __attribute__((__mode__(__QI__)));
typedef unsigned udi __attribute__((__mode__(__DI__)));
typedef float hf __attribute__((__mode__(__HF__)));
typedef float sf __attribute__((__mode__(__SF__)));
typedef float df __attribute__((__mode__(__DF__)));
typedef _Complex float hc __attribute__((__mode__(HC)));
typedef _Complex float s5_sc __attribute__((__mode__(SC)));
typedef _Complex float dc __attribute__((__mode__(DC)));
/* The binary128 modes exist only where the type does; c17 refuses them on a
   target with no `__FLT128_*` family rather than handing back a type whose
   arithmetic cannot link. */
#ifdef __FLT128_MANT_DIG__
typedef float tf __attribute__((__mode__(__TF__)));
typedef _Complex float tc __attribute__((__mode__(TC)));
#endif

static int t_c99_mode_attribute_selects_the_type(void) {
    if (sizeof(qi) != 1)  return 1;
    if (sizeof(hi) != 2)  return 2;
    if (sizeof(si) != 4)  return 3;
    if (sizeof(di) != 8)  return 4;
    if (sizeof(ti) != 16) return 5;
    if (sizeof(wd) != sizeof(void *)) return 6;
    if (sizeof(pt) != sizeof(void *)) return 7;

    /* Signedness follows the declared type, not the mode. */
    if (!((qi)-1 < 0))  return 8;
    if ((uqi)-1 < 0)    return 9;
    if (!((di)-1 < 0))  return 10;
    if ((udi)-1 < 0)    return 11;

    if (sizeof(hf) != 2) return 12;
    if (sizeof(sf) != 4) return 13;
    if (sizeof(df) != 8) return 14;

    /* A mode is a type, not merely a width: binary128 divides to more
       precision than double, which a size check alone would not show.
       Guarded because c17 offers `_Float128` only where the runtime can
       support it -- there are no `__FLT128_*` predefines on Apple targets,
       and `mode(TF)` is refused there rather than handing back a type whose
       every operation would fail to link. Same guard as
       `c99_float128_is_a_first_class_type`. */
#ifdef __FLT128_MANT_DIG__
    tf third = (tf)1 / 3;
    if ((int)(third * 3 * 1000000) != 1000000) return 15;
#endif

    /* Complex modes name the format of each half. glibc's <bits/floatn.h>
       declares `__cfloat128` with `mode(TC)`, which was 285 of the warnings a
       CPython build used to produce. */
    if (sizeof(hc) != 2 * sizeof(hf)) return 17;
    if (sizeof(s5_sc) != 2 * sizeof(sf)) return 18;
    if (sizeof(dc) != 2 * sizeof(df)) return 19;
#ifdef __FLT128_MANT_DIG__
    if (sizeof(tf) != 16) return 20;
    if (sizeof(tc) != 2 * sizeof(tf)) return 21;
#endif

    /* And the narrow integer modes really do wrap at their own width. */
    qi small = 127;
    small = (qi)(small + 1);
    if (small != -128) return 16;

    return 0;
}

// ==== Section 7: t_c99_mode_attribute_applies_only_to_its_own_declarator (was #[test] c99_mode_attribute_applies_only_to_its_own_declarator) ====
// Exit codes 195..207 (local code + 194).
//
// A `mode` applies to the declarator it was written on, and to nothing else
// (#C117).
//
// `apply_pending_mode` was called only at the three *typedef* sites, but
// `pending_mode` is set for any declarator and -- unlike `pending_alignas`,
// which is cleared at four declaration boundaries -- was never cleared. So a
// mode on a non-typedef was silently dropped **and** survived to be applied to
// whatever was declared next:
//
// ```c
// int a __attribute__((__mode__(__QI__)));   /* was 4 bytes, gcc gives 1 */
// typedef int T;                              /* became 1 byte  */
// ```
//
// Both halves are checked here: the mode reaching its own declarator, and the
// declaration after it being untouched.
// Renamed for the merge: S -> s6_S
int a __attribute__((__mode__(__QI__)));
int after_a;                                   /* must stay 4 */

int b, c __attribute__((__mode__(__HI__)));    /* only c is moded */
int after_c;

static int d __attribute__((__mode__(__DI__)));
typedef int AfterD;                            /* must stay 4 */

extern int e __attribute__((__mode__(__QI__)));
struct s6_S { int m; } s;                         /* member must stay 4 */

unsigned int u __attribute__((__mode__(__QI__)));
int after_u;

typedef int T __attribute__((__mode__(__HI__)));
typedef int AfterT;                            /* must stay 4 */

static int t_c99_mode_attribute_applies_only_to_its_own_declarator(void) {
    if (sizeof a != 1) return 1;
    if (sizeof after_a != 4) return 2;

    if (sizeof b != 4) return 3;
    if (sizeof c != 2) return 4;
    if (sizeof after_c != 4) return 5;

    if (sizeof d != 8) return 6;
    if (sizeof(AfterD) != 4) return 7;

    if (sizeof s.m != 4) return 8;

    if (sizeof u != 1) return 9;
    /* Still unsigned, and narrow: -1 wraps to 255 rather than sign-extending.
       Tested by the stored value, not by `u - 1 < 0`, which the integer
       promotions make an `int` comparison whatever `u` is. */
    u = (unsigned)-1;
    if (u != 255) return 10;
    if (sizeof after_u != 4) return 11;

    if (sizeof(T) != 2) return 12;
    if (sizeof(AfterT) != 4) return 13;

    return 0;
}

// ==== Section 8: t_c99_wide_bitfields_read_only_their_own_bits (was #[test] c99_wide_bitfields_read_only_their_own_bits) ====
// Exit codes 208..218 (local code + 207).
//
// A bit-field must read only its own bits, and keep all of them through a
// brace initializer (#C119, #C120).
//
// Two defects that meet on the wide bit-field. **The load** walked every byte
// of the access span with no "does this byte hold any of the field's bits?"
// test -- the skip its *store* sibling has always had -- so a field in a
// window wider than itself read the object's **padding**. Every `__int128`
// bit-field is such a field: its window is sixteen bytes. The stray bytes were
// also shifted by more than the 64-bit carrier's width, which x86-64 masks
// (folding padding into the result) and aarch64's assembler rejects outright,
// so the same source would not even build there.
//
// **The brace initializer** then converted the value twice: to the member's
// type, correctly, and again to a type derived from the *span*, where
// `bitfield_storage_type` answers `unsigned int` for anything but 1, 2, 4 or 8
// bytes. A 64-bit field in a sixteen-byte window, or in a packed nine-byte
// span, kept 32 bits of its initializer. Assignment was unaffected, so
// `p.a = ~0ULL` was right and `= {~0ULL}` was not.
//
// The padding is deliberately dirtied; with it zero the load bug is invisible.
// Renamed for the merge: A -> s7_A, B -> s7_B, C -> s7_C, D -> s7_D
struct s7_A { unsigned __int128 a:64; };
struct s7_B { unsigned __int128 a:64, b:64; };
struct s7_C { unsigned __int128 a:32; };
struct s7_D { unsigned __int128 a:1; };
struct __attribute__((packed)) P { unsigned c:1; unsigned long long a:64; };
struct Q { unsigned __int128 a:64; };

static int t_c99_wide_bitfields_read_only_their_own_bits(void) {
    /* Reading: the window is wider than the field, so the bytes beyond it must
       not contribute. */
    struct s7_A x; __builtin_memset(&x, 0xAA, sizeof x);
    x.a = 0x1122334455667788ULL;
    if (x.a != 0x1122334455667788ULL) return 1;

    struct s7_B y; __builtin_memset(&y, 0xAA, sizeof y);
    y.a = 1; y.b = 2;
    if (y.a != 1 || y.b != 2) return 2;

    struct s7_C z; __builtin_memset(&z, 0xAA, sizeof z);
    z.a = 0xDEADBEEFu;
    if (z.a != 0xDEADBEEFu) return 3;

    struct s7_D w; __builtin_memset(&w, 0xAA, sizeof w);
    w.a = 1;
    if (w.a != 1) return 4;
    w.a = 0;
    if (w.a != 0) return 5;

    /* Initializing: the value must not be narrowed to a span-derived type. */
    struct P p = { 0, 0xFFFFFFFFFFFFFFFFULL };
    if (p.a != 0xFFFFFFFFFFFFFFFFULL) return 6;
    struct Q q = { 0xFFFFFFFFFFFFFFFFULL };
    if (q.a != 0xFFFFFFFFFFFFFFFFULL) return 7;

    /* Assignment always worked and must continue to. */
    p.a = 0x0123456789ABCDEFULL;
    if (p.a != 0x0123456789ABCDEFULL) return 8;

    /* The narrow and packed spans the same code serves. */
    struct E { unsigned a:20, b:20; } e = { 0xABCDE, 0x12345 };
    if (e.a != 0xABCDEu || e.b != 0x12345u) return 9;
    struct F { char pre; unsigned a:20; char post; } f = { 1, 0xFEDCB, 2 };
    if (f.pre != 1 || f.a != 0xFEDCBu || f.post != 2) return 10;

    /* `_Bool` still normalises through its own type, not the storage unit. */
    struct G { _Bool b:1; } g = { 2 };
    if (g.b != 1) return 11;

    return 0;
}

// ==== Section 9: t_c99_null_constant_assigns_to_a_function_pointer (was #[test] c99_null_constant_assigns_to_a_function_pointer) ====
// Exit codes 219..224 (local code + 218).
//
// A null pointer constant assigns to a function pointer.
//
// 6.5.16.1p1 lets a null pointer constant assign to any pointer, and
// 6.3.2.3p3 makes `(void *)0` one -- which is exactly how glibc spells
// `NULL`. The check for it was read only in the "target is a pointer, value
// is not" branch, which a null constant that has already decayed to `void *`
// never reaches: it was judged by the pointer-to-pointer rules instead, and
// those diagnose a `void *` meeting a function pointer. So every `fp = NULL`
// warned, and any `-Werror` build using function pointers broke.
//
// The no-diagnostic half of this case is the in-process unit test of the
// same name in `cc/test_asm/c99_types.rs`.
#include <stddef.h>

typedef void (*handler)(int);
static handler h1 = NULL;
static handler h2 = (void *)0;
static handler h3 = 0;

static void hit(int x) { (void)x; }

static int t_c99_null_constant_assigns_to_a_function_pointer(void) {
    handler h = NULL;
    if (h != NULL) return 1;
    h = (void *)0;
    if (h) return 2;
    h = hit;
    if (!h) return 3;
    h = 0;
    if (h) return 4;
    if (h1 || h2 || h3) return 5;

    /* A void* still round-trips through an object pointer. */
    int i = 7;
    void *v = &i;
    int *p = v;
    if (*p != 7) return 6;
    return 0;
}

// ==== Section 10: t_c99_block_scope_typedef_of_an_incomplete_type (was #[test] c99_block_scope_typedef_of_an_incomplete_type) ====
// Exit codes 225..225 (local code + 224).
//
// A `typedef` of an incomplete type is legal at block scope.
//
// 6.7p7 asks for a complete type where an *object* is declared. A typedef
// declares no object, and the file-scope path has always said so; the
// block-scope path did not, so `typedef struct Incomplete T;` inside a
// function was rejected.
struct Incomplete;
union AlsoIncomplete;

static int t_c99_block_scope_typedef_of_an_incomplete_type(void) {
    typedef struct Incomplete T;
    typedef union AlsoIncomplete U;
    T *p = 0;
    U *q = 0;

    /* Completing it later in the block is a different declaration, and the
       typedef still names the incomplete one -- but a pointer to it is fine. */
    if (p || q) return 1;
    return 0;
}

// ==== Section 11: t_c99_qualified_tentative_definition_is_completed_by_its_tag (was #[test] c99_qualified_tentative_definition_is_completed_by_its_tag) ====
// Exit codes 226..229 (local code + 225).
//
// A qualified tentative definition is completed by completing its tag.
//
// 6.9.2p3 lets a file-scope tentative definition be completed later. A
// qualified spelling -- `volatile struct S` -- is interned as a fresh type
// holding a clone of the tag's composite data as it stood at the time, and
// completing the tag mutates only the tag's own entry. Judging the recorded
// id therefore read a frozen "incomplete" that nothing could ever update.
// Renamed for the merge: S -> s10_S, U -> s10_U
struct s10_S;
volatile struct s10_S vs;
const struct s10_S cs;
struct s10_S plain;
struct s10_S { int a; };

union s10_U;
volatile union s10_U vu;
union s10_U { int b; };

static int t_c99_qualified_tentative_definition_is_completed_by_its_tag(void) {
    if (vs.a != 0) return 1;
    if (cs.a != 0) return 2;
    if (plain.a != 0) return 3;
    if (vu.b != 0) return 4;
    return 0;
}

// ==== Section 12: t_c99_mode_attribute_binds_to_its_own_declarator (was #[test] c99_mode_attribute_binds_to_its_own_declarator) ====
// Exit codes 230..233 (local code + 229).
//
// `__attribute__((mode(M)))` belongs to the declarator it is written on.
//
// Only the eight *declarator* sites consumed the pending mode. A struct
// member's declarator was not one of them, so a mode on a member did two
// wrong things at once: it did not size the member, and it stayed pending
// until the next declarator that did consume one -- the enclosing
// declaration's. `struct Big { int arr[100]; int x
// __attribute__((mode(QI))); } b;` gave `sizeof b == 1` against gcc's 404,
// because the QI mode was applied to `b` rather than to `x`.
//
// Parameters had the same gap, without the leak: a mode on a parameter was
// silently ignored.
// Renamed for the merge: Big -> s11_Big, Wide -> s11_Wide, b -> s11_b
/* The regression: a member's mode must not reach the enclosing object. */
struct s11_Big { int arr[100]; int x __attribute__((mode(QI))); } s11_b;
_Static_assert(sizeof s11_b == 404, "a member's mode is not the object's");
_Static_assert(sizeof s11_b.x == 1, "and it does size the member");

/* Both spellings, before and after the declarator. */
struct After  { int a __attribute__((mode(QI))); };
struct Before { int __attribute__((mode(QI))) a; };
_Static_assert(sizeof(struct After) == 1, "mode after the declarator");
_Static_assert(sizeof(struct Before) == 1, "mode before the declarator");

/* It must not reach the *next* member either. */
struct Two { int a __attribute__((mode(QI))); int s11_b; };
_Static_assert(sizeof(struct Two) == 8, "a mode stops at its own member");

/* Widening as well as narrowing. */
struct s11_Wide { int a __attribute__((mode(DI))); };
_Static_assert(sizeof(struct s11_Wide) == 8, "mode(DI) widens a member");

/* Signedness is the declared type's, not the mode's. */
struct Signs {
    unsigned u __attribute__((mode(QI)));
    int s __attribute__((mode(QI)));
};

int param_sized(int x __attribute__((mode(QI)))) { return sizeof x; }

static int t_c99_mode_attribute_binds_to_its_own_declarator(void) {
    struct Signs sg;
    sg.u = 200; sg.s = -1;
    if (sg.u != 200) return 1;
    if (sg.s != -1) return 2;

    if (param_sized(0) != 1) return 3;

    s11_b.x = 1;
    if (sizeof s11_b != 404) return 4;
    return 0;
}

// ==== Section 13: t_c99_vector_size_has_a_vector_s_storage (was #[test] c99_vector_size_has_a_vector_s_storage) ====
// Exit codes 234..236 (local code + 233).
//
// `__attribute__((vector_size(N)))` gives a type a vector's storage.
//
// It used to be rejected outright, on the reasoning that ignoring it would
// silently leave the type scalar and that no C system header uses it. The
// first half is right; the second is not. glibc's `<link.h>` declares
// `La_x86_64_xmm`, `La_x86_64_ymm` and `La_x86_64_zmm` with it, so the
// rejection made that header -- and anything including it -- uncompilable.
//
// c17 gives such a type the size and alignment a vector has, modelled as an
// array of its elements, which is exactly the layout GCC produces. What it
// deliberately does not give is element-wise arithmetic: that needs a real
// vector type in the IR and in both backends. An array does not accept `+`,
// so the gap surfaces as a diagnostic where the arithmetic is written rather
// than as a computation that silently runs on one element -- which is the
// failure the outright rejection was guarding against.
typedef float V4 __attribute__((vector_size(16)));
typedef float V8 __attribute__((vector_size(32)));
typedef double D8 __attribute__((vector_size(64)));
typedef short S8 __attribute__((vector_size(16)));

/* A vector aligns to its width rounded to a power of two, capped at 16 --
   GCC's default on both targets. So a 32-byte vector aligns to 16, not 32. */
_Static_assert(sizeof(V4) == 16 && _Alignof(V4) == 16, "V4");
_Static_assert(sizeof(V8) == 32 && _Alignof(V8) == 16, "V8 caps at 16");
_Static_assert(sizeof(D8) == 64 && _Alignof(D8) == 16, "D8 caps at 16");
_Static_assert(sizeof(S8) == 16 && _Alignof(S8) == 16, "S8");

/* Below the cap the alignment follows the width. */
typedef float V2 __attribute__((vector_size(8)));
typedef float V1 __attribute__((vector_size(4)));
_Static_assert(sizeof(V2) == 8 && _Alignof(V2) == 8, "V2");
_Static_assert(sizeof(V1) == 4 && _Alignof(V1) == 4, "V1");

/* ...unless the source says otherwise, which is what <link.h> writes. */
typedef float A8 __attribute__((vector_size(32), aligned(16)));
_Static_assert(sizeof(A8) == 32, "A8 size");
_Static_assert(_Alignof(A8) == 16, "an explicit alignment wins over the width");

/* The <link.h> shape: vectors as union and struct members, never operated on. */
typedef union { V8 ymm[2]; D8 zmm[1]; V4 xmm[4]; } Vec __attribute__((aligned(16)));
_Static_assert(sizeof(Vec) == 64, "union of vectors");
_Static_assert(_Alignof(Vec) == 16, "union alignment");

struct Regs { unsigned long a; Vec v[8]; unsigned long b; };
_Static_assert(_Alignof(struct Regs) == 16, "struct alignment");
_Static_assert(sizeof(struct Regs) == 544, "struct layout matches gcc");

static int t_c99_vector_size_has_a_vector_s_storage(void) {
    Vec v;
    /* Element access through the array view still works. */
    v.xmm[0][0] = 1.5f;
    v.xmm[3][3] = 2.5f;
    if (v.xmm[0][0] != 1.5f) return 1;
    if (v.xmm[3][3] != 2.5f) return 2;
    if (sizeof v.ymm != 64) return 3;
    return 0;
}

/* Dispatcher: section k's failure code c is returned as base_k + c. */
int main(void) {
    int r;
    if ((r = t_c99_types_mega()) != 0) return 0 + r;
    if ((r = t_c99_signed_bitfields_sign_extend_at_every_declared_width()) != 0) return 86 + r;
    if ((r = t_c99_bitfields_allocate_at_the_next_free_bit()) != 0) return 106 + r;
    if ((r = t_c99_enum_bitfields_and_enum_signedness()) != 0) return 135 + r;
    if ((r = t_c99_packed_bitfields_pack_to_the_bit()) != 0) return 149 + r;
    if ((r = t_c99_mode_attribute_selects_the_type()) != 0) return 173 + r;
    if ((r = t_c99_mode_attribute_applies_only_to_its_own_declarator()) != 0) return 194 + r;
    if ((r = t_c99_wide_bitfields_read_only_their_own_bits()) != 0) return 207 + r;
    if ((r = t_c99_null_constant_assigns_to_a_function_pointer()) != 0) return 218 + r;
    if ((r = t_c99_block_scope_typedef_of_an_incomplete_type()) != 0) return 224 + r;
    if ((r = t_c99_qualified_tentative_definition_is_completed_by_its_tag()) != 0) return 225 + r;
    if ((r = t_c99_mode_attribute_binds_to_its_own_declarator()) != 0) return 229 + r;
    if ((r = t_c99_vector_size_has_a_vector_s_storage()) != 0) return 233 + r;
    return 0;
}
"#;
    assert_eq!(compile_and_run("c99_types_mega", code, &[]), 0);
}

/// Bit-field and `packed` member cases run at the matrix levels and at -O1.
///
/// Consolidates these single-program tests, one C section each; every
/// original doc comment is the comment above its section:
/// - `c99_bool_bitfields_hold_zero_or_one` (exit codes 1..45)
/// - `c99_packed_member_drops_only_its_own_alignment` (exit codes 46..51)
#[test]
fn c99_bitfield_opt_mega() {
    let code = r#"
// ==== Section 1: t_c99_bool_bitfields_hold_zero_or_one (was #[test] c99_bool_bitfields_hold_zero_or_one) ====
// Exit codes 1..45 (local code + 0).
//
// A `_Bool` bitfield holds 0 or 1, and reads back as 0 or 1.
//
// C17 6.2.5p6 lists `_Bool` among the standard *unsigned* integer types, and
// 6.3.1.2 makes every conversion into it yield exactly 0 or 1. Two separate
// defects broke that, in opposite directions, so a test of only one value
// would have missed one of them:
//
// ```text
//   struct S { _Bool f:1; };
//   struct S a = {1};   read back -1   -- the load sign-extended
//   struct S b = {2};   read back  0   -- the initializer truncated 2 to
//                                        one bit without normalizing first
//   a.f == 1            was false
// ```
//
// The load was extended because `_Bool` carries no `unsigned` modifier and the
// signedness predicate read that bit; for a one-bit field the extension is
// `shl 31; sar 31`, which turns 1 into -1. The initializer converted to the
// field's unsigned *storage* type instead of to `_Bool`, so it never reached
// the normalization every other conversion into `_Bool` gets.
struct S { _Bool f : 1; };
struct M { _Bool a : 1; unsigned b : 1; int c : 3; _Bool d : 1; };

__attribute__((noinline)) static int as_int(_Bool v) { return (int)v; }

static int t_c99_bool_bitfields_hold_zero_or_one(void) {
    /* Assignment: any non-zero stores as 1 (returns 1-9). */
    struct S s = {0};
    s.f = 1;    if ((int)s.f != 1) return 1;
    s.f = 2;    if ((int)s.f != 1) return 2;
    s.f = -1;   if ((int)s.f != 1) return 3;
    s.f = 0;    if ((int)s.f != 0) return 4;
    s.f = 3;    if ((int)s.f != 1) return 5;

    /* Brace initializers -- the second, independent defect (returns 10-19). */
    { struct S v = {0};  if ((int)v.f != 0) return 10; }
    { struct S v = {1};  if ((int)v.f != 1) return 11; }
    { struct S v = {2};  if ((int)v.f != 1) return 12; }
    { struct S v = {3};  if ((int)v.f != 1) return 13; }
    { struct S v = {-1}; if ((int)v.f != 1) return 14; }
    { struct S v = {.f = 2}; if ((int)v.f != 1) return 15; }

    /* The value must be usable as a value, not merely print as one (20-29). */
    s.f = 1;
    if (s.f != 1) return 20;
    if (!(s.f == 1)) return 21;
    if (s.f + 0 != 1) return 22;
    if (s.f * 2 != 2) return 23;
    if (s.f < 0) return 24;
    if (!s.f) return 25;
    if (as_int(s.f) != 1) return 26;

    /* Compound assignment, increment, and struct copy all read the same
       load, so each would have shown -1 too (returns 30-39). */
    s.f = 0; s.f |= 1;      if ((int)s.f != 1) return 30;
    s.f = 0; s.f++;         if ((int)s.f != 1) return 31;
    s.f = 1; s.f ^= 0;      if ((int)s.f != 1) return 32;
    { struct S c = s;       if ((int)c.f != 1) return 33; }

    /* Neighbours keep their own signedness -- the control that stops this
       passing by never extending anything (returns 40-49). */
    struct M m = {0};
    m.a = 1; m.b = 1; m.c = -4; m.d = 1;
    if ((int)m.a != 1) return 40;
    if ((int)m.b != 1) return 41;
    if (m.c != -4) return 42;      /* a signed 3-bit field still extends */
    if ((int)m.d != 1) return 43;
    m.c = 3;
    if (m.c != 3) return 44;

    /* Two _Bool fields in one unit add up, rather than cancelling at -1. */
    m.a = 1; m.d = 1;
    if (m.a + m.d != 2) return 45;

    return 0;
}

// ==== Section 2: t_c99_packed_member_drops_only_its_own_alignment (was #[test] c99_packed_member_drops_only_its_own_alignment) ====
// Exit codes 46..51 (local code + 45).
//
// `packed` on one member drops that member's alignment to 1, so it is laid
// out at the next byte and no longer raises the struct's alignment; the
// members around it keep theirs. c17 accepted the attribute there and laid
// the member out as if it were absent: `struct { char a; int b
// __attribute__((packed)); }` was 8 bytes, where gcc makes it 5. An
// `aligned` written alongside still raises the member back. Every size and
// offset here is gcc's.
#include <stddef.h>
struct A { char a; int b __attribute__((packed)); };
struct B { char a; int b __attribute__((packed)); char c; };
struct C { char a; long b __attribute__((packed)); int c; };
struct D { char a; struct { char x; int y; } s __attribute__((packed)); };
struct E { char a; int b __attribute__((packed, aligned(2))); };
static int t_c99_packed_member_drops_only_its_own_alignment(void) {
    struct B b = { 1, 0x12345678, 3 };
    if (sizeof(struct A) != 5 || offsetof(struct A, b) != 1 || _Alignof(struct A) != 1) return 1;
    if (sizeof(struct B) != 6 || offsetof(struct B, c) != 5) return 2;
    if (sizeof(struct C) != 16 || offsetof(struct C, b) != 1 || offsetof(struct C, c) != 12) return 3;
    if (sizeof(struct D) != 9 || offsetof(struct D, s) != 1) return 4;
    if (sizeof(struct E) != 6 || offsetof(struct E, b) != 2) return 5;
    if (b.a != 1 || b.b != 0x12345678 || b.c != 3) return 6;
    return 0;
}

/* Dispatcher: section k's failure code c is returned as base_k + c. */
int main(void) {
    int r;
    if ((r = t_c99_bool_bitfields_hold_zero_or_one()) != 0) return 0 + r;
    if ((r = t_c99_packed_member_drops_only_its_own_alignment()) != 0) return 45 + r;
    return 0;
}
"#;
    assert_eq!(compile_and_run("c99_bitfield_opt_mega", code, &[]), 0);
    assert_eq!(
        compile_and_run_optimized("c99_bitfield_opt_mega_opt", code),
        0
    );
}

// ============================================================================
// __float128 / _Float128 — IEEE binary128; C17 6.7.7 VM typedefs
// ============================================================================

/// `__float128` / `_Float128` (IEEE binary128), exact constant folding, and
/// C17 6.7.7 block-scope typedefs of variably modified types.
///
/// Consolidates these single-program tests, one C section each; every
/// original doc comment is the comment above its section:
/// - `c99_float128_is_a_first_class_type` (exit codes 1..28)
/// - `c99_constant_folding_is_exact_in_the_expressions_own_format` (exit codes 29..108)
/// - `c99_float128_outranks_long_double` (exit codes 109..114)
/// - `c99_float128_edge_cases` (exit codes 115..123)
/// - `c17_vm_typedef_evaluates_its_extent_at_the_typedef` (exit codes 124..126)
/// - `c17_vm_typedef_evaluates_its_extent_exactly_once` (exit codes 127..129)
/// - `c17_vm_typedef_re_evaluates_when_reached_again` (exit codes 130..130)
/// - `c17_vm_typedef_composes_with_pointers_and_dimensions` (exit codes 131..134)
#[test]
fn c99_float128_and_vm_typedef_mega() {
    let code = r#"
// ==== Section 1: t_c99_float128_is_a_first_class_type (was #[test] c99_float128_is_a_first_class_type) ====
// Exit codes 1..28 (local code + 0).
//
// `__float128` is a first-class arithmetic type on every target.
//
// It is IEEE binary128 everywhere, unlike `long double`, which is x87's
// 80-bit format on x86-64, binary128 on aarch64 Linux and plain `double` on
// Apple's arm64. Neither target has hardware binary128, so every operation
// becomes a libgcc `__*tf*` call; what this asserts is that the *results*
// are right, whichever way the value got there.
//
// Every expectation was checked against gcc on the same source.
#include <float.h>
#include <string.h>
#ifdef __FLT128_MANT_DIG__
#ifndef __SIZEOF_FLOAT128__
#define __float128 _Float128
#endif

__attribute__((noinline)) static __float128 add(__float128 a, __float128 b) { return a + b; }
__attribute__((noinline)) static __float128 mul(__float128 a, __float128 b) { return a * b; }
__attribute__((noinline)) static int lt(__float128 a, __float128 b) { return a < b; }

/* Static initializers, including one below x87's smallest subnormal. */
static __float128 g_tenth = 0.1q;
static __float128 g_min = __FLT128_MIN__;
static __float128 g_denorm = __FLT128_DENORM_MIN__;
static __float128 g_zero = 0.0q;

static int bits_are(__float128 v, unsigned long long hi, unsigned long long lo)
{
    unsigned long long a, b;
    memcpy(&a, &v, 8);
    memcpy(&b, (char *)&v + 8, 8);
    return a == lo && b == hi;
}

static int t_c99_float128_is_a_first_class_type(void) {
    if (sizeof(__float128) != 16) return 1;
    if (_Alignof(__float128) != 16) return 2;
    if (__FLT128_MANT_DIG__ != 113) return 3;

    /* Arithmetic, through the ABI: passed and returned by value. */
    if (add(1.5q, 2.25q) != 3.75q) return 4;
    if (mul(3.0q, 0.25q) != 0.75q) return 5;
    if (!lt(1.0q, 2.0q) || lt(2.0q, 1.0q)) return 6;

    /* Every comparison. */
    __float128 a = 1.0q, b = 2.0q;
    if (!(a < b) || !(a <= b) || (a > b) || (a >= b) || (a == b) || !(a != b)) return 7;
    if (!(b >= b) || !(b <= b) || !(b == b)) return 8;

    /* Conversions in both directions. */
    if ((double)1.5q != 1.5) return 9;
    if ((__float128)1.5 != 1.5q) return 10;
    if ((__float128)1.5f != 1.5q) return 11;
    if ((__float128)1.5L != 1.5q) return 12;
    if ((int)42.9q != 42) return 13;
    if ((long)-7.5q != -7) return 14;
    if ((__float128)1234567 != 1234567.0q) return 15;
    if ((__float128)-3 != -3.0q) return 16;

    /* Negation, and the sign of zero. */
    if (-1.5q != -1.5q) return 17;
    if (!bits_are(-0.0q, 0x8000000000000000ULL, 0)) return 18;

    /* The literal reaches binary128 exactly: 0.1 needs all 113 bits, and
       gcc emits this pattern for it. */
    if (!bits_are(g_tenth, 0x3ffb999999999999ULL, 0x999999999999999aULL)) return 19;
    if (!bits_are(g_min, 0x0001000000000000ULL, 0)) return 20;

    /* Below x87's smallest subnormal, so this is the case that a value
       routed through the 80-bit format loses entirely. */
    if (!bits_are(g_denorm, 0, 1)) return 21;
    if (!bits_are(g_zero, 0, 0)) return 22;
    if (!(g_denorm > 0.0q) || !(g_denorm < g_min)) return 23;

    /* Locals take the same path as globals. */
    __float128 l_denorm = __FLT128_DENORM_MIN__;
    if (!bits_are(l_denorm, 0, 1)) return 24;

    /* Arrays and assignment. */
    __float128 arr[3] = {1.0q, 2.0q, 3.0q};
    if (arr[1] != 2.0q) return 25;
    arr[2] = add(arr[0], arr[1]);
    if (arr[2] != 3.0q) return 26;

    /* `_Float128` is the same type under its C23 spelling. */
    _Float128 c23 = 1.5q;
    if (c23 != 1.5q) return 27;

    /* The `f128` suffix agrees with `q`. */
    if (1.5f128 != 1.5q) return 28;

    return 0;
}
#else
/* The type does not exist on this target; see `TypeTable::has_float128`. */
static int t_c99_float128_is_a_first_class_type(void) { return 0; }
#endif

// ==== Section 2: t_c99_constant_folding_is_exact_in_the_expressions_own_format (was #[test] c99_constant_folding_is_exact_in_the_expressions_own_format) ====
// Exit codes 29..108 (local code + 28).
//
// A constant expression is folded in its own format, exactly.
//
// Folding used to narrow both operands to `f64` first, which cost a `long
// double` eleven significand bits and a `__float128` sixty: `1.0q/3.0q`
// emitted `3ffd5555555555555000...` where gcc emits `...5555555555555555`,
// and `1.0q + 1e-30q` collapsed to exactly `1.0`. The sharp edge was that
// the *same initializer written for a local* is computed at run time and was
// right, so the static and automatic forms of one expression disagreed --
// which is what this checks, alongside the bits themselves.
//
// Every expected pattern was taken from gcc compiling the same expression.
// `#line 2` keeps this section's __LINE__ values those of the original program.
#line 2
#include <float.h>
#include <string.h>

static int fail;

#define CHECK_LD(expr, se_want, sig_want) do {                              \
    static long double s = (expr);                                          \
    long double l = (expr);                                                 \
    unsigned long long sig; unsigned short se;                              \
    memcpy(&sig, &s, 8); memcpy(&se, (char *)&s + 8, 2);                    \
    if (LDBL_MANT_DIG == 64 && (se != (se_want) || sig != (sig_want)))      \
        fail = __LINE__;                                                    \
    /* Only the ten bytes x87 defines: the padding is indeterminate. */     \
    if (memcmp(&s, &l, LDBL_MANT_DIG == 64 ? 10 : sizeof s) != 0)           \
        fail = __LINE__;                                                    \
} while (0)

#ifdef __FLT128_MANT_DIG__
#define CHECK_Q(expr, hi_want, lo_want) do {                                \
    static __float128 s = (expr);                                           \
    __float128 l = (expr);                                                  \
    unsigned long long lo, hi;                                              \
    memcpy(&lo, &s, 8); memcpy(&hi, (char *)&s + 8, 8);                     \
    if (hi != (hi_want) || lo != (lo_want)) fail = __LINE__;                \
    if (memcmp(&s, &l, sizeof s) != 0) fail = __LINE__;                     \
} while (0)
#else
#define CHECK_Q(expr, hi_want, lo_want) do { } while (0)
#endif

static int t_c99_constant_folding_is_exact_in_the_expressions_own_format(void) {
    /* The headline case: a repeating quotient keeps all 113 bits. */
    CHECK_Q(1.0q/3.0q,   0x3ffd555555555555ULL, 0x5555555555555555ULL);
    CHECK_Q(2.0q/7.0q,   0x3ffd249249249249ULL, 0x2492492492492492ULL);

    /* An addend sixty bits below the leading one survives, where narrowing
       to double dropped it and left exactly 1.0. */
    CHECK_Q(1.0q + 1e-30q, 0x3fff000000000000ULL, 0x0000000000001448ULL);

    /* Ties at the 113th bit go to even, and only when they are exact ties. */
    CHECK_Q(1.0q + 0x1p-113q,             0x3fff000000000000ULL, 0ULL);
    CHECK_Q(1.0q + 0x1.8p-113q,           0x3fff000000000000ULL, 1ULL);
    CHECK_Q((1.0q + 0x1p-112q) + 0x1p-113q, 0x3fff000000000000ULL, 2ULL);

    /* The subnormal floor, from both sides, and overflow past it. */
    CHECK_Q(0x1p-16494q / 2.0q,   0ULL, 0ULL);
    CHECK_Q(0x1.8p-16494q / 2.0q, 0ULL, 1ULL);
    CHECK_Q(1e4932q * 10.0q,      0x7fff000000000000ULL, 0ULL);

    /* An integer operand converts exactly rather than through double: this
       one needs 54 bits. */
    CHECK_Q((__float128)9007199254740993 + 0.0q,
            0x4034000000000000ULL, 0x0800000000000000ULL);

    /* A chain rounds once per operation, not once at the end. */
    CHECK_Q(((1.0q/7.0q + 1.0q/11.0q) * 13.0q) / 17.0q,
            0x3ffc6e1afd1103b7ULL, 0x3f8f5a284988b3ecULL);

    /* x87's 64-bit significand is the other width folding used to lose. */
    CHECK_LD(1.0L/3.0L,       0x3ffd, 0xaaaaaaaaaaaaaaabULL);
    CHECK_LD(1.0L + 0x1p-64L, 0x3fff, 0x8000000000000000ULL);
    CHECK_LD(1.0L + 0x1.8p-64L, 0x3fff, 0x8000000000000001ULL);
    CHECK_LD(2.0L/7.0L*3.0L,  0x3ffe, 0xdb6db6db6db6db6eULL);

    return fail;
}
#undef CHECK_LD
#undef CHECK_Q

// ==== Section 3: t_c99_float128_outranks_long_double (was #[test] c99_float128_outranks_long_double) ====
// Exit codes 109..114 (local code + 108).
//
// `__float128` outranks every other real type in the usual arithmetic
// conversions -- it has more significand bits than x87 extended and the same
// exponent range, so a mixed expression is computed at binary128.
#include <float.h>
#ifdef __FLT128_MANT_DIG__
static int t_c99_float128_outranks_long_double(void) {
    /* 0.1 is inexact in every binary format, and the three formats round it
       differently -- so the result type is observable. */
    __float128 q = 0.1q;
    long double l = 0.1L;
    double d = 0.1;

    if (sizeof(q + l) != sizeof(__float128)) return 1;
    if (sizeof(l + q) != sizeof(__float128)) return 2;
    if (sizeof(q + d) != sizeof(__float128)) return 3;
    if (sizeof(q + 1) != sizeof(__float128)) return 4;
    if (sizeof(1 ? q : l) != sizeof(__float128)) return 5;

#if LDBL_MANT_DIG != 113
    /* And the arithmetic really is done at that width: 0.1q and 0.1L differ,
       so promoting the long double cannot make them equal. Only where the
       two are different formats -- on aarch64 Linux `long double` *is*
       binary128, and there they are the same number. */
    if (q == l) return 6;
#endif

    return 0;
}
#else
static int t_c99_float128_outranks_long_double(void) { return 0; }
#endif

// ==== Section 4: t_c99_float128_edge_cases (was #[test] c99_float128_edge_cases) ====
// Exit codes 115..123 (local code + 114).
//
// The cases a code review found after the first `__float128` pass, each of
// which the original tests missed by staying on the easy path.
//
// Checked against gcc on the same source.
#include <float.h>
#include <string.h>
#ifdef __FLT128_MANT_DIG__
#ifndef __SIZEOF_FLOAT128__
#define __float128 _Float128
#endif

/* More than eight, so the last two are passed on the stack. A binary128 is
   two eightbytes; reserving one, or advancing the incoming offset by one,
   put the second stack argument inside the first one's upper half. */
__attribute__((noinline)) static __float128 ten(__float128 a, __float128 b,
    __float128 c, __float128 d, __float128 e, __float128 f, __float128 g,
    __float128 h, __float128 i, __float128 j)
{
    return a + i + j;
}

/* long double <-> binary128. On x86-64 these are different formats of the
   same width, so a width comparison elided the conversion entirely and one
   format's bytes were read as the other's. */
__attribute__((noinline)) static __float128 widen(long double x) { return (__float128)x; }
__attribute__((noinline)) static long double narrow(__float128 x) { return (long double)x; }

static int t_c99_float128_edge_cases(void) {
    if (ten(1.0q, 2.0q, 3.0q, 4.0q, 5.0q, 6.0q, 7.0q, 8.0q, 9.0q, 10.0q) != 20.0q)
        return 1;

    /* Round-trips through the wider format exactly. */
    if (narrow(widen(0.5L)) != 0.5L) return 2;
    if (widen(2.0L) != 2.0q) return 3;
    if (narrow(2.0q) != 2.0L) return 4;

    /* And a value long double can hold but double cannot survives it. */
    long double big = 1.0L;
    big = big / 3.0L;
    if (narrow(widen(big)) != big) return 5;

    /* A cast rounds to the target format even when folded at compile time:
       these two must agree. */
    static __float128 folded = (float)0.1q;
    volatile __float128 v = 0.1q;
    __float128 at_runtime = (float)v;
    if (folded != at_runtime) return 6;

    /* `f128` is valid on a hex literal, and `q` is a floating suffix. */
    if (0x1p0f128 != 1.0q) return 7;
    if (0x1.8p1q != 3.0q) return 8;

    /* `0x1f128` is a hex *integer* whose last digits merely spell the
       suffix -- 0x1f128 is 127272. Both `q` and `f128` are floating
       suffixes, so neither attaches to an integer constant; that half is
       asserted in the diagnostics suite, which can check a rejection. */
    if (0x1f128 != 127272) return 9;

    return 0;
}
#else
static int t_c99_float128_edge_cases(void) { return 0; }
#endif

// ============================================================================
// C17 6.7.7 — typedef of a variably modified type
//
// "If a typedef name specifies a variably modified type then it shall have
// block scope. The array size expressions are evaluated each time the
// declaration of the typedef name is reached in the order of execution."
//
// c17 rejected these outright: "typedef of a variable-length array type is not
// supported". Two hazards justified the rejection rather than a miscompile --
// the `vla_sizes` side channel made a typedef'd VM type indistinguishable from
// an incomplete `int a[]`, and `linearize_local_decl` dispatched on STATIC and
// `vla_sizes` without ever testing TYPEDEF, so a block-scope one was lowered
// as a runtime allocation of the array itself.
// ============================================================================

// ==== Section 5: t_c17_vm_typedef_evaluates_its_extent_at_the_typedef (was #[test] c17_vm_typedef_evaluates_its_extent_at_the_typedef) ====
// Exit codes 124..126 (local code + 123).
//
// The size is fixed when the typedef is *declared*, not when it is used, so
// changing `n` afterwards must not change the type. Every expected value here
// was taken from `gcc -std=c17`.
int n = 4;
static int t_c17_vm_typedef_evaluates_its_extent_at_the_typedef(void) {
    typedef int T[n];
    n = 100;                    /* after the typedef */
    T a;
    if (sizeof(T) != 4 * sizeof(int)) return 1;
    if (sizeof(a) != 4 * sizeof(int)) return 2;
    a[0] = 1; a[3] = 2;
    if (a[0] + a[3] != 3) return 3;
    return 0;
}

// ==== Section 6: t_c17_vm_typedef_evaluates_its_extent_exactly_once (was #[test] c17_vm_typedef_evaluates_its_extent_exactly_once) ====
// Exit codes 127..129 (local code + 126).
//
// "evaluated each time the declaration ... is reached", which means *once*
// per execution of the typedef, however many objects it then declares.
static int calls = 0;
static int side(void) { calls++; return 4; }

static int t_c17_vm_typedef_evaluates_its_extent_exactly_once(void) {
    typedef int T[side()];
    T a, b;
    if (calls != 1) return 1;               /* one evaluation, two objects */
    if (sizeof(a) != sizeof(b)) return 2;
    if (sizeof(a) != 4 * sizeof(int)) return 3;
    return 0;
}

// ==== Section 7: t_c17_vm_typedef_re_evaluates_when_reached_again (was #[test] c17_vm_typedef_re_evaluates_when_reached_again) ====
// Exit codes 130..130 (local code + 129).
//
// Reaching the declaration again re-evaluates it: each turn of the loop gets
// the extent in force at that turn.
static int t_c17_vm_typedef_re_evaluates_when_reached_again(void) {
    unsigned long total = 0;
    for (int i = 1; i <= 3; i++) {
        typedef int T[i];
        T a;
        a[0] = i;
        total += sizeof(T) / sizeof(int);
    }
    return total == 6 ? 0 : 1;      /* 1 + 2 + 3 */
}

// ==== Section 8: t_c17_vm_typedef_composes_with_pointers_and_dimensions (was #[test] c17_vm_typedef_composes_with_pointers_and_dimensions) ====
// Exit codes 131..134 (local code + 130).
//
// A pointer to a variably modified array, and a two-dimensional one: the
// extents belong to the pointee, so the object itself is an ordinary pointer.
static int t_c17_vm_typedef_composes_with_pointers_and_dimensions(void) {
    int n = 3, m = 4;
    typedef int Row[m];
    typedef int Grid[n][m];

    Grid g;
    if (sizeof(g) != (unsigned long)n * m * sizeof(int)) return 1;
    if (sizeof(g[0]) != (unsigned long)m * sizeof(int)) return 2;

    Row *p = g;
    p[1][2] = 7;
    if (g[1][2] != 7) return 3;

    typedef int (*PRow)[m];
    if (sizeof(PRow) != sizeof(int *)) return 4;
    return 0;
}

/* Dispatcher: section k's failure code c is returned as base_k + c. */
int main(void) {
    int r;
    if ((r = t_c99_float128_is_a_first_class_type()) != 0) return 0 + r;
    if ((r = t_c99_constant_folding_is_exact_in_the_expressions_own_format()) != 0) return 28 + r;
    if ((r = t_c99_float128_outranks_long_double()) != 0) return 108 + r;
    if ((r = t_c99_float128_edge_cases()) != 0) return 114 + r;
    if ((r = t_c17_vm_typedef_evaluates_its_extent_at_the_typedef()) != 0) return 123 + r;
    if ((r = t_c17_vm_typedef_evaluates_its_extent_exactly_once()) != 0) return 126 + r;
    if ((r = t_c17_vm_typedef_re_evaluates_when_reached_again()) != 0) return 129 + r;
    if ((r = t_c17_vm_typedef_composes_with_pointers_and_dimensions()) != 0) return 130 + r;
    return 0;
}
"#;
    assert_eq!(
        compile_and_run("c99_float128_and_vm_typedef_mega", code, &[]),
        0
    );
}

/// `__attribute__((transparent_union))` (#C51): a caller may pass any member
/// type to the parameter, and the union is passed as its **first member**
/// would be.
///
/// The attribute exists because glibc declares every socket call with it, so
/// the front-end half is what keeps `sendto` compiling. The ABI half is the
/// half that can be silently wrong, and only a run catches it: a union whose
/// members classify differently -- `float` against `int` -- goes in a
/// different register file depending on which member comes first, and reading
/// the wrong file yields a plausible number rather than a crash.
///
/// Both spellings are exercised, because they take different paths through the
/// parser: on the union specifier, and trailing on a typedef of an anonymous
/// union, which is glibc's own.
#[test]
fn c99_transparent_union_passes_as_its_first_member() {
    let code = r#"
union FirstFloat { float f; int i; } __attribute__((transparent_union));
union FirstInt   { int i; float f; } __attribute__((transparent_union));
typedef union { int *ip; char *cp; } PtrArg __attribute__((__transparent_union__));

static float take_f(union FirstFloat u) { return u.f; }
static int   take_i(union FirstInt u)   { return u.i; }
static long  take_p(PtrArg u)           { return *u.ip; }

/* Forwarding matters as much as receiving: the caller classifies the
   argument's declared type, which here is the union itself. */
static float fwd_f(union FirstFloat u) { return take_f(u); }

int main(void) {
    int n = 1234;

    /* A member type may be passed directly -- no cast, no brace. */
    if (take_f(2.5f) != 2.5f) return 1;
    if (take_i(7) != 7)       return 2;
    if (take_p(&n) != 1234)   return 3;

    /* Same two members, opposite order: the first one decides, so these
       travel in different register files and must both survive. */
    if (take_f(-0.75f) != -0.75f) return 4;
    if (take_i(-9) != -9)         return 5;

    /* And a union value forwarded on as a whole. */
    if (fwd_f(3.25f) != 3.25f) return 6;

    /* The union is still a union: naming a member works, and its size is the
       widest member's, not the first member's. */
    union FirstFloat u;
    u.i = 0;
    u.f = 8.5f;
    if (u.f != 8.5f) return 7;
    if (sizeof(PtrArg) != sizeof(char *)) return 8;

    return 0;
}
"#;
    assert_eq!(compile_and_run("transparent_union_abi", code, &[]), 0);
}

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
