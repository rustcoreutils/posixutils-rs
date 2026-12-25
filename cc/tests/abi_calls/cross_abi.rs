//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Cross-target ABI checks that need the driver: c17 linked against gcc
// under qemu, programs run on the host, and IR dumps. The assembly-shape
// assertions compile in process, in `cc/test_asm/codegen_cross_abi.rs`.
//

use crate::common::asm_probe::{asm_for_with, assert_body_lacks, AARCH64_LINUX, X86_64_LINUX};
use crate::common::{
    aarch64_cross_available, compile_and_run, compile_and_run_aarch64, create_c_file,
    cross_link_and_run, run_c17,
};

/// c17's aarch64 code must agree with **gcc** about the ABI, not merely with
/// itself.
///
/// This links a c17-compiled translation unit against a gcc-compiled one and
/// runs the result under qemu, in both directions. It is the only shape of
/// test in this suite that can see a divergence where c17's caller and callee
/// are wrong in the same way: a zero-sized argument was charged a register by
/// both, so every c17-only program agreed with itself and every mixed program
/// read its arguments one register out. Assembly assertions could not settle
/// it either, because the wrong register is still a plausible one.
#[test]
fn codegen_aarch64_agrees_with_gcc_on_zero_sized_arguments() {
    if !aarch64_cross_available() {
        eprintln!(
            "SKIP codegen_aarch64_agrees_with_gcc_on_zero_sized_arguments: \
             no aarch64 cross toolchain"
        );
        return;
    }

    // Deliberately in separate translation units, so neither compiler can see
    // the other's idea of the calling convention.
    let callee_src = r#"
#include <stdarg.h>
struct Z { char x[0]; };

int named(int a, struct Z z, int b, int c)
{
    (void)z;
    return a * 100 + b * 10 + c;
}

int variadic(int n, ...)
{
    va_list ap;
    va_start(ap, n);
    int a = va_arg(ap, int);
    (void)va_arg(ap, struct Z);
    int b = va_arg(ap, int);
    va_end(ap);
    (void)n;
    return a * 10 + b;
}
"#;
    let caller_src = r#"
struct Z { char x[0]; };
int named(int a, struct Z z, int b, int c);
int variadic(int n, ...);

int main(void)
{
    struct Z z;
    if (named(1, z, 2, 3) != 123) return 1;
    if (variadic(0, 4, z, 5) != 45) return 2;
    return 0;
}
"#;

    let callee_c = create_c_file("a64_abi_callee", callee_src);
    let caller_c = create_c_file("a64_abi_caller", caller_src);
    let callee_path = callee_c.path().to_string_lossy().to_string();
    let caller_path = caller_c.path().to_string_lossy().to_string();

    // Compile each side with c17 for aarch64, keeping the .c files so gcc can
    // compile the same source for the other side of each pair.
    let mut asm_paths = Vec::new();
    for (tag, src_path) in [("callee", &callee_path), ("caller", &caller_path)] {
        let out = plib::tmp::Builder::new()
            .prefix(&format!("c17_a64_abi_{tag}_"))
            .suffix(".s")
            .tempfile()
            .expect("failed to create temp file");
        let out_path = out.path().to_string_lossy().to_string();
        let run = run_c17(&[
            "--target",
            "aarch64-unknown-linux-gnu",
            "-O0",
            "-S",
            "-o",
            &out_path,
            src_path,
        ]);
        assert!(run.success, "c17 failed on the {tag}:\n{}", run.stderr);
        asm_paths.push((out, out_path));
    }
    let callee_asm = asm_paths[0].1.clone();
    let caller_asm = asm_paths[1].1.clone();

    // gcc on both sides: the reference. If this fails the probe itself is
    // wrong, and nothing below means anything.
    assert_eq!(
        cross_link_and_run("a64_abi_ref", &[&caller_path, &callee_path]),
        0,
        "the gcc/gcc reference must pass, or this probe is not testing the ABI"
    );

    assert_eq!(
        cross_link_and_run("a64_abi_c17_callee", &[&caller_path, &callee_asm]),
        0,
        "a gcc caller must be able to call a c17 callee: c17 charged the \
         zero-sized argument a register that gcc does not pass"
    );
    assert_eq!(
        cross_link_and_run("a64_abi_c17_caller", &[&caller_asm, &callee_path]),
        0,
        "a c17 caller must be able to call a gcc callee: c17 passed the \
         zero-sized argument in a register gcc does not read"
    );
    assert_eq!(
        cross_link_and_run("a64_abi_c17_both", &[&caller_asm, &callee_asm]),
        0,
        "c17 must also agree with itself"
    );
}

/// A function returning an aggregate by *address* is inlined, and the caller
/// gets the value.
///
/// AAPCS64 returns a homogeneous floating-point aggregate in `d0`-`d3` at any
/// size -- four `double`s is thirty-two bytes -- and x86-64 an x87 one in
/// st(0); in both the callee's `Ret` hands back the address of the value. The
/// inliner copies the bytes it names into the call's result local, which it
/// can do only from the `Ret`'s ABI classification. The callee's side attached
/// one only up to sixteen bytes while the caller's side had no bound, so a
/// three- or four-`double` HFA's `Ret` carried none, inlining it phi-ed the
/// address as though it were the aggregate, and every HFA and x87 return was
/// refused inlining. Both sides now ask one `returns_reg_aggregate`.
#[test]
fn codegen_address_returned_aggregates_are_inlined() {
    let src = r#"
struct H2 { double v[2]; };
struct H3 { double v[3]; };
struct H4 { double v[4]; };
struct X { long double x; };
static struct H2 mk2(double s){ struct H2 r; r.v[0]=s; r.v[1]=s+1; return r; }
static struct H3 mk3(double s){ struct H3 r; for (int i=0;i<3;i++) r.v[i]=s+i; return r; }
static struct H4 mk4(double s){ struct H4 r; for (int i=0;i<4;i++) r.v[i]=s+i; return r; }
static struct X mkx(double s){ struct X r = { s * 2 }; return r; }
__attribute__((noinline)) double use2(double s){ struct H2 b = mk2(s); return b.v[0]+b.v[1]; }
__attribute__((noinline)) double use3(double s){ struct H3 b = mk3(s); return b.v[0]+b.v[2]; }
__attribute__((noinline)) double use4(double s){ struct H4 b = mk4(s); return b.v[0]+b.v[3]; }
__attribute__((noinline)) double usex(double s){ struct X b = mkx(s); return (double)b.x; }
int main(void) {
    if (use2(1) != 3) return 1;
    if (use3(1) != 4) return 2;
    if (use4(1) != 5) return 3;
    if (usex(1.5) != 3) return 4;
    return 0;
}
"#;
    let asm = asm_for_with("hfa_inline", AARCH64_LINUX, src, &["-O2"]);
    for (caller, callee) in [("use2", "mk2"), ("use3", "mk3"), ("use4", "mk4")] {
        assert_body_lacks(
            &asm,
            caller,
            &format!("bl {callee}"),
            &format!("{caller} should inline {callee}"),
        );
    }
    let asm = asm_for_with("x87_inline", X86_64_LINUX, src, &["-O2"]);
    assert_body_lacks(&asm, "usex", "call mkx", "usex should inline mkx");

    for level in ["-O0", "-O2"] {
        assert_eq!(
            compile_and_run(
                &format!("addr_ret_inline{level}"),
                src,
                &[level.to_string()]
            ),
            0,
            "{level}"
        );
        if let Some(rc) = compile_and_run_aarch64("addr_ret_inline_a64", src, level) {
            assert_eq!(rc, 0, "aarch64 {level}");
        }
    }
}

/// AAPCS64 B.4: a composite over sixteen bytes is passed as a pointer to a
/// copy the *caller* made, and the callee owns that memory.
///
/// c17 passed the address of the original object. A c17 callee copies out of
/// the pointer before touching its parameter, so c17-to-c17 never showed it;
/// a gcc callee that assigns to its parameter wrote straight into the caller's
/// global, static or local. System V is unaffected -- its MEMORY class puts
/// the bytes themselves on the stack -- which `Abi::indirect_param_is_reference`
/// now says.
#[test]
fn codegen_aarch64_large_composite_argument_is_a_copy() {
    if !aarch64_cross_available() {
        eprintln!("SKIP: no aarch64 cross toolchain");
        return;
    }
    let callee_src = r#"
struct big { long a, b, c; };
long mutate(struct big s) { s.a = 99; s.b = 99; s.c = 99; return s.a; }
"#;
    let caller_src = r#"
struct big { long a, b, c; };
struct big g = { 1, 2, 3 };
long mutate(struct big s);
__attribute__((noinline)) void via_ptr(struct big *p) { mutate(*p); }
int main(void)
{
    struct big x = { 1, 2, 3 };
    static struct big st = { 1, 2, 3 };
    if (mutate(g) != 99) return 1;
    via_ptr(&x);
    mutate(st);
    if (g.a != 1 || g.b != 2 || g.c != 3) return 2;
    if (x.a != 1 || x.c != 3) return 3;
    if (st.a != 1 || st.c != 3) return 4;
    return 0;
}
"#;
    let callee_c = create_c_file("a64_b4_callee", callee_src);
    let caller_c = create_c_file("a64_b4_caller", caller_src);
    let callee_path = callee_c.path().to_string_lossy().to_string();
    let caller_path = caller_c.path().to_string_lossy().to_string();
    assert_eq!(
        cross_link_and_run("a64_b4_ref", &[&caller_path, &callee_path]),
        0,
        "the gcc/gcc reference must pass"
    );
    for opt in ["-O0", "-O2"] {
        let out = plib::tmp::Builder::new()
            .prefix("c17_a64_b4_caller_")
            .suffix(".s")
            .tempfile()
            .expect("failed to create temp file");
        let out_path = out.path().to_string_lossy().to_string();
        let run = run_c17(&[
            "--target",
            "aarch64-unknown-linux-gnu",
            opt,
            "-S",
            "-o",
            &out_path,
            &caller_path,
        ]);
        assert!(run.success, "c17 failed at {opt}:\n{}", run.stderr);
        assert_eq!(
            cross_link_and_run("a64_b4_c17_caller", &[&out_path, &callee_path]),
            0,
            "{opt}: a gcc callee wrote through into the c17 caller's object"
        );
    }
}

/// The values survive the paths above, with guards either side.
///
/// Every size here is one the register-pair and all-SSE prologues classify
/// into two eightbytes whose second is short, and every object is fenced, so a
/// store that is wider than its object shows up as a clobbered guard.
#[test]
fn codegen_register_composite_parameters_keep_their_values() {
    let code = r#"
struct B13 { unsigned char c[13]; };
struct MX { int a, b; float c; };
struct __attribute__((packed)) P6 { float a, b, c; _Float16 d; };
struct __attribute__((packed)) G13 { long x; unsigned char c[5]; };

__attribute__((noinline)) int take_b13(struct B13 v)
{ int s = 0; for (int i = 0; i < 13; i++) s += v.c[i]; return s; }
__attribute__((noinline)) float take_mx(struct MX p) { return (float)(p.a + p.b) + p.c; }
__attribute__((noinline)) float take_p6(struct P6 p) { return p.a + p.b + p.c + (float)p.d; }
__attribute__((noinline)) long take_g13(struct G13 p) { return p.x + p.c[0] + p.c[4]; }

int main(void)
{
    volatile unsigned char lo = 0xA5;
    struct B13 b13;
    struct MX mx = {1, 2, 4.f};
    struct P6 p6 = {1.f, 2.f, 4.f, (_Float16)8.f};
    struct G13 g13 = {7, {1, 2, 3, 4, 5}};
    volatile unsigned char hi = 0x5A;

    for (int i = 0; i < 13; i++) b13.c[i] = (unsigned char)(i + 1);

    if (take_b13(b13) != 91) return 1;
    if (take_mx(mx) != 7.f) return 2;
    if (take_p6(p6) != 15.f) return 3;
    if (take_g13(g13) != 13) return 4;
    if (lo != 0xA5 || hi != 0x5A) return 5;
    return 0;
}
"#;
    assert_eq!(compile_and_run("register_composite_params", code, &[]), 0);
}

/// The optimized IR of `src` for `target`, with inlining left on.
pub(super) fn post_opt_ir_inlined(prefix: &str, src: &str, target: &str, func: &str) -> String {
    let dir = plib::tmp::Builder::new()
        .prefix(prefix)
        .tempdir()
        .expect("tempdir");
    let c = dir.path().join("t.c");
    std::fs::write(&c, src).expect("write source");
    let r = run_c17(&[
        "--target",
        target,
        "-O2",
        "--dump-ir",
        "post-opt",
        "--dump-ir-func",
        func,
        "-S",
        "-o",
        "/dev/null",
        c.to_str().unwrap(),
    ]);
    assert!(r.success, "compile failed: {}", r.stderr);
    format!("{}{}", r.stdout, r.stderr)
}

/// The control: the shapes that already worked must keep working, so the check
/// above cannot pass by the inliner declining to inline.
#[test]
fn codegen_inlined_aggregate_returns_still_inline() {
    let src = "\
struct F2 { float a, b; };
struct F4 { float a, b, c, d; };
static struct F2 mk2(float x) { struct F2 r = {x, x + 1}; return r; }
static struct F4 mk4(float x) { struct F4 r = {x, x+1, x+2, x+3}; return r; }
float probe2(float x) { struct F2 v = mk2(x); return v.a + v.b; }
float probe4(float x) { struct F4 v = mk4(x); return v.a + v.d; }
";
    for func in ["probe2", "probe4"] {
        let ir = post_opt_ir_inlined("inl_agg_ok", src, X86_64_LINUX, func);
        assert!(
            ir.contains(".inl."),
            "{func}'s callee must still be inlined, or the check above is vacuous:\n{ir}"
        );
        assert!(
            ir.lines().any(|l| l.contains("load")),
            "{func} must read the returned aggregate's value:\n{ir}"
        );
    }
}

/// Cross-object ABI interop against the host C compiler (c17<->gcc/clang in
/// both directions at -O0 and -O2) for nested structs, mixed-class struct
/// arrays, packed structs, narrow integer returns/params, and AAPCS64
/// 5-member float unions (ARCH-1, X86-1, A64-1, TEST-2).
#[test]
fn codegen_cross_object_nested_packed_and_narrow_abi() {
    let callee = r#"
struct In { double d; long l; };
struct ArrS { struct In a[1]; };
struct Nest { float a; struct { float b; int c; } s; };
struct __attribute__((packed)) Pk { char c; double d; };
union U5 { float a, b, c, d, e; };

signed char ret_sc(int x) { return (signed char)(x + 1); }
unsigned short ret_us(int x) { return (unsigned short)(x + 1); }
unsigned char ret_uc(unsigned x) { return (unsigned char)x; }
int take_arr(struct ArrS s) { return (int)s.a[0].d * 1000 + (int)s.a[0].l; }
int take_nest(struct Nest n) { return (int)n.a * 10000 + (int)n.s.b * 100 + n.s.c; }
int take_pk(struct Pk p, int k) { return p.c * 1000000 + (int)p.d * 1000 + k; }
int take_u5(union U5 u, int k) { return (int)u.a * 1000 + k; }
"#;
    let caller = r#"
struct In { double d; long l; };
struct ArrS { struct In a[1]; };
struct Nest { float a; struct { float b; int c; } s; };
struct __attribute__((packed)) Pk { char c; double d; };
union U5 { float a, b, c, d, e; };

signed char ret_sc(int x);
unsigned short ret_us(int x);
unsigned char ret_uc(unsigned x);
int take_arr(struct ArrS s);
int take_nest(struct Nest n);
int take_pk(struct Pk p, int k);
int take_u5(union U5 u, int k);

int main(void) {
    volatile int x = 0x1ff, y = 0x1ffff;
    if ((double)ret_sc(x) != 0.0) return 1;
    if ((double)ret_us(y) != 0.0) return 2;
    if ((double)ret_sc(0x1fe) != -1.0) return 3;
    if (ret_uc(0x100u) ? 1 : 0) return 4;
    if (!ret_uc(0x101u)) return 5;
    struct ArrS a = {{{3.0, 7}}};
    if (take_arr(a) != 3007) return 6;
    struct Nest n = {1.0f, {2.0f, 3}};
    if (take_nest(n) != 10203) return 7;
    struct Pk p = {1, 2.0};
    if (take_pk(p, 7) != 1002007) return 8;
    union U5 u; u.a = 3.0f;
    if (take_u5(u, 7) != 3007) return 9;
    return 0;
}
"#;
    crate::common::interop_host("abi_nested_packed_narrow", callee, caller);
    crate::common::interop_aarch64("abi_nested_packed_narrow_a64", callee, caller);
}

/// Differential oracle check against HOST_CC for spilled narrow values,
/// unsigned->long double, TLS __int128, and spilled va_list* va_start (TEST-1).
#[test]
fn codegen_oracle_matches_host_cc_on_edge_cases() {
    let src = r#"
#include <stdio.h>
#include <stdarg.h>

_Thread_local __int128 t128 = 7;
__attribute__((noinline)) void set128(__int128 v) { t128 = v; }
__attribute__((noinline)) __int128 get128(void) { return t128; }
__attribute__((noinline)) void sink(void) {}
__attribute__((noinline)) double spill_sc(int a, int b, int c, int d, int e, int g, int h) {
    signed char s1 = a, s2 = b, s3 = c, s4 = d, s5 = e, s6 = g, s7 = h;
    sink();
    return (double)s1 + s2 + s3 + s4 + s5 + s6 + s7;
}
__attribute__((noinline)) int ext(int x) { return x + 1; }
__attribute__((noinline)) int va_spilled(va_list *p, int n, ...) {
    int a=ext(n), b=ext(a), c=ext(b), d=ext(c), e=ext(d), f_=ext(e), g=ext(f_), h=ext(g);
    va_start(*p, n); int y = va_arg(*p, int); va_end(*p);
    return y + a + b + c + d + e + f_ + g + h;
}
int main(void) {
    volatile unsigned u = 0xffffffffu;
    volatile unsigned long long v = ~0ULL;
    long double a = u, b = v;
    set128(5);
    va_list ap;
    printf("%La %La %d %g %d\n", a, b, (int)get128(),
           spill_sc(-100, -90, -98, -97, -96, -99, -98),
           va_spilled(&ap, 1, 1000));
    return 0;
}
"#;
    for opt in ["-O0", "-O1", "-O2"] {
        crate::common::assert_matches_host_cc("oracle_edge_cases", src, opt);
    }
}

/// Callee prologue register placement must match the allocator on both
/// x86-64 and AArch64:
/// - Empty struct before `__int128` or register-pair struct (and two empty
///   structs before a late `__int128`, which previously triggered an ICE on
///   x86-64 when the prologue over-counted GP registers).
/// - AArch64 16-byte-aligned large struct passed by reference after an odd
///   number of GP registers (must not round the pointer up to an even reg).
/// - AArch64 1-element HFA live across a call (prologue must move `s0`/`d0`
///   into the recolored callee-saved V register).
#[test]
fn codegen_callee_prologue_matches_allocator_on_empty_byref_and_hfa() {
    let decls = r#"
struct Empty {};
struct Pair { long a, b; };
struct Big16 { long double a[12]; long tag; };
struct BigF { float a[12]; };
struct OneF { float f; };

long after_empty_i128(struct Empty e, __int128 x);
long after_empty_pair(struct Empty e, struct Pair p);
unsigned long two_empty_then_i128(
    long a, long b, long c, long d, struct Empty e1, struct Empty e2,
    unsigned __int128 x);
long after_byref16_pair(int h, struct Big16 b, struct Pair p);
float hfa1_live_across_call(struct BigF b, struct OneF s);
"#;
    let callee = format!(
        "{decls}\n{}",
        r#"
long after_empty_i128(struct Empty e, __int128 x) {
    (void)e;
    return (long)x + (long)(x >> 64) * 10;
}
long after_empty_pair(struct Empty e, struct Pair p) {
    (void)e;
    return p.a + p.b * 10;
}
unsigned long two_empty_then_i128(
    long a, long b, long c, long d, struct Empty e1, struct Empty e2,
    unsigned __int128 x)
{
    (void)e1; (void)e2;
    return (unsigned long)(a + b + c + d) + (unsigned long)x + (unsigned long)(x >> 64) * 100UL;
}
long after_byref16_pair(int h, struct Big16 b, struct Pair p) {
    return h + b.tag * 10 + p.a * 100 + p.b * 1000;
}
float hfa1_live_across_call(struct BigF b, struct OneF s) {
    return b.a[0] + s.f;
}
"#
    );
    let caller = format!(
        "{decls}\n{}",
        r#"
int main(void) {
    struct Empty e = {};
    struct Pair p = { 7, 5 };
    __int128 v = ((__int128)5 << 64) | 7;
    if (after_empty_i128(e, v) != 57) return 1;
    if (after_empty_pair(e, p) != 57) return 2;
    unsigned __int128 uv = ((unsigned __int128)3 << 64) | 9;
    if (two_empty_then_i128(1, 2, 3, 4, e, e, uv) != 319UL) return 3;
    struct Big16 b16;
    for (int i = 0; i < 12; i++) b16.a[i] = 0;
    b16.tag = 2;
    struct Pair p2 = { 3, 4 };
    if (after_byref16_pair(1, b16, p2) != 4321) return 4;
    struct BigF bf;
    for (int i = 0; i < 12; i++) bf.a[i] = 0;
    bf.a[0] = 1.0f;
    struct OneF of = { 2.5f };
    if (hfa1_live_across_call(bf, of) != 3.5f) return 5;
    return 0;
}
"#
    );
    crate::common::interop_host("prologue_layout_host", &callee, &caller);
    crate::common::interop_aarch64("prologue_layout_a64", &callee, &caller);
}

/// System V AMD64 aggregate classification (`SSEUP`, `X87`/`X87UP` merged
/// with `INTEGER`, padded one-eightbyte 16-byte aggregates) and unprototyped
/// calls setting `%al` for floating-point arguments.
#[test]
fn codegen_sysv_sseup_x87_padded_aggregate_and_unprototyped_al() {
    let decls = r#"
typedef float v4sf __attribute__((vector_size(16)));
typedef union { __int128 a[1]; long double ld; } IntLd;
typedef union { short s; } __attribute__((aligned(16))) PadShort;
typedef struct { long a; } __attribute__((aligned(16))) PadLong;
typedef union { v4sf v; double d; } VecDbl;

long take_int_ld(int tag, IntLd u);
long take_pad_short(int tag, PadShort u);
long take_pad_long(int tag, PadLong s);
PadLong ret_pad_long(long v);
long take_vec_dbl(int tag, VecDbl u);
VecDbl ret_vec_dbl(float a, float b, float c, float d);
"#;
    let callee = format!(
        "{decls}\n{}",
        r#"
#include <stdarg.h>
long take_int_ld(int tag, IntLd u) {
    return tag + (long)u.a[0] * 10 + (long)(u.a[0] >> 64) * 100;
}
long take_pad_short(int tag, PadShort u) { return tag + u.s * 10; }
long take_pad_long(int tag, PadLong s) { return tag + s.a * 10; }
PadLong ret_pad_long(long v) { PadLong s = { v }; return s; }
long take_vec_dbl(int tag, VecDbl u) {
    return tag + (long)u.v[0] * 10 + (long)u.v[3] * 100;
}
VecDbl ret_vec_dbl(float a, float b, float c, float d) {
    VecDbl u;
    v4sf vec = { a, b, c, d };
    u.v = vec;
    return u;
}
int sum_unproto_doubles(int n, ...) {
    va_list ap;
    va_start(ap, n);
    double s = 0.0;
    for (int i = 0; i < n; i++) s += va_arg(ap, double);
    va_end(ap);
    return (int)s;
}
"#
    );
    let caller = format!(
        "{decls}\n{}",
        r#"
int sum_unproto_doubles();
int main(void) {
    IntLd u1;
    u1.a[0] = ((__int128)3 << 64) | 2;
    if (take_int_ld(1, u1) != 321) return 1;
    PadShort ps = { 32 };
    if (take_pad_short(1, ps) != 321) return 2;
    PadLong pl = { 32 };
    if (take_pad_long(1, pl) != 321) return 3;
    if (ret_pad_long(42).a != 42) return 4;
    VecDbl vd;
    v4sf vec = { 2.0f, 0.0f, 0.0f, 3.0f };
    vd.v = vec;
    if (take_vec_dbl(1, vd) != 321) return 5;
    VecDbl r = ret_vec_dbl(1.0f, 2.0f, 3.0f, 4.0f);
    if ((int)r.v[0] != 1 || (int)r.v[3] != 4) return 6;
    /* Apple arm64 passes variadic arguments exclusively on the stack, so
       calling a variadic function via an unprototyped declaration (which
       passes doubles in V registers) is ABI-incompatible on Darwin arm64. */
#if !(defined(__APPLE__) && defined(__aarch64__))
    if (sum_unproto_doubles(2, 1.5, 2.5) != 4) return 7;
#endif
    return 0;
}
"#
    );
    crate::common::interop_host("sysv_call5_11_host", &callee, &caller);
    crate::common::interop_aarch64("sysv_call5_11_a64", &callee, &caller);
}

/// Narrow integer extension at ABI boundaries against clang `-O2` (which
/// relies on callers extending narrow arguments and callees extending narrow
/// returns):
/// - Same-width opposite-signedness prototyped arguments (`signed char` to
///   `unsigned char`, `short` to `unsigned short`, `unsigned char` to
///   `signed char`).
/// - Narrow `++`/`--` results passed to a callee or returned (`c++` wrapping
///   255 -> 0, 127 -> -128, 0 -> 65535).
/// - 128-bit truncation to a narrow signed integer passed to a callee.
#[test]
fn codegen_narrow_integer_extension_across_calls_and_returns() {
    let decls = r#"
int look_u8(unsigned char c);
int look_u16(unsigned short c);
int take_s8(signed char c);
unsigned char inc_ret_u8(unsigned char c);
signed char inc_ret_s8(signed char c);
unsigned short dec_ret_u16(unsigned short s);
"#;
    let callee = format!(
        "{decls}\n{}",
        r#"
static int tab[256] = { [0] = 7, [255] = 42 };
int look_u8(unsigned char c) { return tab[c]; }
int look_u16(unsigned short c) { return c == 0xFFFF ? 1 : (int)c; }
int take_s8(signed char c) { return c; }
unsigned char inc_ret_u8(unsigned char c) { c++; return c; }
signed char inc_ret_s8(signed char c) { c++; return c; }
unsigned short dec_ret_u16(unsigned short s) { s--; return s; }
"#
    );
    let caller = format!(
        "{decls}\n{}",
        r#"
__attribute__((noinline)) int call_inc_u8(unsigned char c) { c++; return look_u8(c); }
__attribute__((noinline)) int call_inc_s8(signed char c) { c++; return take_s8(c); }
__attribute__((noinline)) int call_dec_u16(unsigned short s) { s--; return look_u16(s); }
__attribute__((noinline)) int call_trunc_i128(__int128 x) { return take_s8((signed char)x); }

int main(void) {
    volatile signed char sc = -1;
    volatile short ss = -1;
    volatile unsigned char uc = 255;
    volatile char buf[2] = { (char)0xFF, 0 };
    if (look_u8(sc) != 42) return 1;
    if (look_u16(ss) != 1) return 2;
    if (look_u8(buf[0]) != 42) return 3;
    if (take_s8(uc) != -1) return 4;
    if (call_inc_u8(255) != 7) return 5;
    if (call_inc_s8(127) != -128) return 6;
    if (call_dec_u16(0) != 1) return 7;
    if (call_trunc_i128((__int128)-1) != -1) return 8;
    if ((int)inc_ret_u8(255) != 0) return 9;
    if ((int)inc_ret_s8(127) != -128) return 10;
    if ((int)dec_ret_u16(0) != 65535) return 11;
    return 0;
}
"#
    );
    crate::common::interop_host("narrow_ext_host", &callee, &caller);
    crate::common::interop_aarch64("narrow_ext_a64", &callee, &caller);
}

/// Regression tests for Wave 2 fresh-eyes review findings:
/// - Spilled 15-byte struct passed in two GP registers (3-chunk 7-byte second
///   eightbyte must not clobber its own base pointer in R11).
/// - 12-byte struct with trailing `float` (`struct { int a, b; float c; }`)
///   loaded with exact 4-byte SSE load.
/// - Variadic callee whose named MEMORY-class struct size is not a multiple of
///   8 bytes (`struct S20 { char a[20]; }`) rounds `named_stack_end` up to 8.
#[test]
fn codegen_spilled_15b_struct_trailing_float_and_s20_variadic() {
    let decls = r#"
struct S15 { signed char b[15]; };
_Static_assert(sizeof(struct S15) == 15, "S15 must be genuinely 15 bytes");
struct S12F { int a, b; float c; };
struct S20 { unsigned char a[20]; };
long take_s15(long tag, struct S15 s, long tail);
long take_s12f(int tag, struct S12F s);
long take_s20_va(struct S20 s, ...);
"#;
    let callee = format!(
        "{decls}\n{}",
        r#"
#include <stdarg.h>
long take_s15(long tag, struct S15 s, long tail) {
    long sum = tag + tail;
    for (int i = 0; i < 15; i++) sum += s.b[i] * (i + 1);
    return sum;
}
long take_s12f(int tag, struct S12F s) {
    return (long)tag + s.a * 10 + s.b * 100 + (long)(s.c * 4.0f) * 1000;
}
long take_s20_va(struct S20 s, ...) {
    va_list ap;
    va_start(ap, s);
    long a = va_arg(ap, long);
    long b = va_arg(ap, long);
    va_end(ap);
    return (long)s.a[0] + (long)s.a[19] + a * 10 + b * 100;
}
"#
    );
    let caller = format!(
        "{decls}\n{}",
        r#"
__attribute__((noinline)) static long spill_call_s15(struct S15 *p, long k) {
    volatile long v0 = k + 1, v1 = k + 2, v2 = k + 3, v3 = k + 4;
    long a = k + 5, b = k + 6, c = k + 7, d = k + 8, e = k + 9, f = k + 10;
    long r = take_s15(v0 + v1 + v2 + v3, *p, k);
    return r + (a ^ b ^ c ^ d ^ e ^ f) - (a ^ b ^ c ^ d ^ e ^ f);
}
int main(void) {
    struct S15 s15 = { { 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15 } };
    /* sum = (11+12+13+14) + 10 + sum_{i=1..15}(i^2 = 1240) = 1300 */
    if (spill_call_s15(&s15, 10) != 1300) return 1;
    struct S12F sf = { 2, 3, 1.25f };
    /* 1 + 20 + 300 + 5000 = 5321 */
    if (take_s12f(1, sf) != 5321) return 2;
    struct S20 s20 = { { 1,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,2 } };
    /* 1 + 2 + 30 + 400 = 433 */
    if (take_s20_va(s20, 3L, 4L) != 433) return 3;
    return 0;
}
"#
    );
    crate::common::interop_host("wave2_review_host", &callee, &caller);
    crate::common::interop_aarch64("wave2_review_a64", &callee, &caller);
}
