//
// Copyright (c) 2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// x86-64 inline-asm operands pinned to one register (`"=a"`, `"=d"`) whose
// values outlive a later asm pinned to the same register.
//

#[cfg(target_arch = "x86_64")]
use crate::common::compile_and_run;

/// longlong.h's `umul_ppmm`, three in a row as mpfr's `mpfr_mul_2` has them:
/// each product's halves are live while the next `mulq` writes %rax and
/// %rdx. The allocator homed every pinned output in its register for its
/// whole life, so each asm overwrote the products before it, and all three
/// read back as the last one -- mpfr's tcheck failed for every 2-limb mul.
#[cfg(target_arch = "x86_64")]
#[test]
fn asm_pinned_outputs_survive_a_later_asm_on_the_same_register() {
    let src = r#"
typedef unsigned long UDItype;
#define umul_ppmm(w1, w0, u, v) \
  __asm__ ("mulq\t%3" : "=a" (w0), "=d" (w1) : "%0" ((UDItype)(u)), "rm" ((UDItype)(v)))

__attribute__((noinline)) void f(const UDItype *bp, const UDItype *cp, UDItype *o) {
    UDItype h, l, u, v, sb, sb2;
    umul_ppmm(h, l, bp[1], cp[1]);
    umul_ppmm(u, v, bp[1], cp[0]);
    umul_ppmm(sb, sb2, bp[0], cp[0]);
    o[0] = h; o[1] = l; o[2] = u; o[3] = v; o[4] = sb; o[5] = sb2;
}

int main(void) {
    UDItype b[2] = { 3, 5 }, c[2] = { 7, 0x8000000000000000UL }, o[6];
    f(b, c, o);
    if (o[0] != 2 || o[1] != 0x8000000000000000UL) return 1;
    if (o[2] != 0 || o[3] != 35) return 2;
    if (o[4] != 0 || o[5] != 21) return 3;
    return 0;
}
"#;
    assert_eq!(compile_and_run("asm_pinned_outputs", src, &[]), 0);
    assert_eq!(
        compile_and_run("asm_pinned_outputs_o2", src, &["-O2".to_string()]),
        0
    );
}

/// What stays precolored: a `"+a"` operand, which the asm itself rewrites in
/// its register, and an `asm goto` output, which no move after the template
/// could reach on the jump -- here with a division, which writes %rax and
/// %rdx, between the asm and the output's later use (gcc's asmgoto-4).
#[cfg(target_arch = "x86_64")]
#[test]
fn asm_pinned_read_write_and_goto_outputs_stay_in_their_register() {
    let src = r#"
__attribute__((noinline)) long twice(long x) {
    for (int i = 0; i < 3; i++)
        __asm__("addq %0, %0" : "+a"(x));
    return x;
}
__attribute__((noinline)) long jump(long *p2, long *p3, long d) {
    long *p4;
    __asm__ goto("leaq 8(%2), %1\n\tjmp %l[lab2]" : "=r"(*p2), "=a"(p4) : "r"(p2) : "r8" : lab, lab2);
lab:
    return (p2 - p4) / d;
lab2:
    return (p4 - p3) / d;
}
int main(void) {
    long a[4] = { 0 };
    if (twice(3) != 24) return 1;
    if (jump(&a[0], &a[0], 1) != 1) return 2;
    return 0;
}
"#;
    assert_eq!(compile_and_run("asm_pinned_rw_goto", src, &[]), 0);
    assert_eq!(
        compile_and_run("asm_pinned_rw_goto_o2", src, &["-O2".to_string()]),
        0
    );
}

/// Operands pinned to the argument registers, each wanting another
/// argument's: `x` arrives in %rdi and is wanted in %rsi, `y` the other way
/// round. The allocator homed the copy of `x` in %rsi while `y` still lived
/// there, so the asm saw `x` twice.
#[cfg(target_arch = "x86_64")]
#[test]
fn asm_pinned_operands_trade_argument_registers() {
    let src = r#"
__attribute__((noinline)) long swap_sub(long x, long y) {
    long out;
    __asm__("mov %%rsi, %0\n\tsub %%rdi, %0" : "=&r"(out) : "S"(x), "D"(y));
    return out;
}
__attribute__((noinline)) long rotate(long a, long b, long c) {
    long out;
    __asm__("lea (%%rsi,%%rdx,2), %0\n\tlea (%0,%%rdi,4), %0"
            : "=&r"(out) : "S"(a), "d"(b), "D"(c));
    return out;
}
int main(void) {
    if (swap_sub(10, 3) != 7) return 1;
    if (rotate(1, 2, 3) != 17) return 2;
    return 0;
}
"#;
    assert_eq!(compile_and_run("asm_pinned_trade", src, &[]), 0);
    assert_eq!(
        compile_and_run("asm_pinned_trade_o2", src, &["-O2".to_string()]),
        0
    );
}

/// Pinned outputs (`"=a"`, `"=d"`, `"+a"`, `"+d"`, and `asm goto` `"=a"`)
/// that remain live across a subsequent call or division must not stay
/// homed in caller-saved / div-clobbered registers.
#[cfg(target_arch = "x86_64")]
#[test]
fn asm_pinned_outputs_survive_calls_and_divisions() {
    let src = r#"
__attribute__((noinline)) unsigned long clobber_call(unsigned long x) {
    return x * 3 + 5;
}

__attribute__((noinline)) unsigned long rdtsc_across_call(void) {
    unsigned int lo, hi;
    __asm__("movl $7, %%eax; movl $9, %%edx" : "=a"(lo), "=d"(hi));
    (void)clobber_call(1);
    return ((unsigned long)hi << 32) | lo;
}

__attribute__((noinline)) unsigned long mul_rw_across_call(unsigned long a, unsigned long b) {
    unsigned long lo = a, hi = b;
    __asm__("mulq %%rdx" : "+a"(lo), "+d"(hi) : : "cc");
    unsigned long t = clobber_call(a);
    return lo + hi + t;
}

__attribute__((noinline)) unsigned long asm_goto_pin_across_div(
    unsigned long a, unsigned long b, int take_jump)
{
    unsigned long lo;
    if (take_jump) {
        __asm__ goto("movq $1100, %%rax; jmp %l[lab]" : "=a"(lo) : : : lab);
        return 0;
    } else {
        __asm__ goto("movq $2000, %%rax" : "=a"(lo) : : : lab);
    }
lab:;
    unsigned long q = a / b;
    return lo + q;
}

int main(void) {
    if (rdtsc_across_call() != ((9UL << 32) | 7UL)) return 1;
    if (mul_rw_across_call(3, 5) != (15UL + 0UL + 14UL)) return 2;
    if (asm_goto_pin_across_div(28, 2, 1) != 1114UL) return 3;
    if (asm_goto_pin_across_div(28, 4, 0) != 2007UL) return 4;
    return 0;
}
"#;
    assert_eq!(compile_and_run("asm_pinned_call_div", src, &[]), 0);
}
