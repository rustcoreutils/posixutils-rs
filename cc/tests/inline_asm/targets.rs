//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Target-specific inline assembly tests (x86-64 pressure, AArch64, and cross-target).
//

use crate::common::{
    compile_and_run, compile_and_run_aarch64, compile_and_run_everywhere, compile_and_run_optimized,
};

// ============================================================================
// x86-64 register- and memory-operand pressure, at the matrix levels and -O2
// ============================================================================
//
// codegen_inline_asm_early_clobber_x86_64:
// Early-clobber outputs (`"=&r"`, `"+&r"`) on x86-64.
//
// An early-clobber output is written before the template has read all of its
// inputs, so it may not share a register with any input -- including one
// whose value dies at the asm, which is exactly the sharing the allocator
// offers a plain output. The `&` was parsed and then dropped: `early` got
// its output and `b` in one register and returned 1 + 10 + 1. The address of
// a `"+m"` operand is an input too.
//
// Also here: an explicit tied input `"0"(a)` is operand `%1`, so the next
// input is `%2`. Only the implicit input a `"+"` output creates goes
// unnumbered, but every tied input was skipped, so `%2` named nothing and
// the output failed to assemble. And six early-clobber outputs with six
// inputs, which needs twelve distinct registers.
//
// codegen_inline_asm_numbering_x86_64:
// Operand and label numbering, gcc's way, on x86-64.
//
// gcc numbers operands as outputs, then the inputs the source wrote, then the
// hidden input each `"+"` output implies; `asm goto` labels come after all
// of them, so with one `"+r"` output and one input the first label is
// `%l3`. c17 counted labels from zero and read one digit, so `%l3` named
// nothing and `%l10` named `%l1`. The outputs of an `asm goto` are valid on
// every path out of it; c17 wrote them back only on the fall-through.
//
// codegen_inline_asm_register_operands_x86_64:
// A register-class operand gets a register, whatever its value or wherever
// the allocator put it.
//
// A constant under `"r"` was substituted as an immediate on both targets
// (`leaq 8($100)`, `add x0, #100, #100`). And an operand the allocator
// spilled was either rendered as its stack slot on aarch64 (`add x0, x0,
// [x29, #240]`) or, on x86-64, handed a temp from R8/R9/RSI/RDI -- which the
// allocator also uses, so it landed on another operand and read it twice.
// Asm register operands are now colored before other values, and what still
// spills goes in a scratch that holds nothing.
//
// codegen_inline_asm_mixed_memory_operands (x86-64 half):
// Every kind of object a memory operand can name: a struct member, a
// constant array element, a global, a static, a parameter, a plain local,
// and one reached through a pointer.
//
// codegen_inline_asm_operands_avoid_clobbered_registers (x86-64 half):
// No operand -- register input, output, or a memory operand's address --
// may live in a register the statement clobbers: the template writes it
// before reading them. Both backends exempted every operand from the
// statement's clobbers, so `a` could be given `%rax` and the template's
// first instruction destroyed it.
//
// codegen_inline_asm_pointer_memory_operands_under_pressure_x86_64:
// Twelve operands reached through pointers, whose addresses are run-time
// values: each needs a base register, and with `%rax` clobbered there are
// fewer allocatable registers than addresses. Those addresses are register
// demands of the statement, colored first; the one left over is loaded into
// R10. gcc builds this at -O2 and reports impossible constraints at -O0.
//
// codegen_inline_asm_local_memory_operands_x86_64:
// One asm statement over 16 locals with 25 operands: `"+m"` chars and
// longs, `"=m"` and `"m"`, in the gcc torture shape.
//
// A memory operand naming an object at a constant offset needs no register:
// it is addressed where it lives, `-N(%rbp)`, as gcc does. c17 routed it
// through an address pseudo instead, and with more operands than registers
// that address was spilled -- and x86-64 then substituted the *spill slot*
// as the operand, so the template read and wrote the saved pointer rather
// than the object. gcc returns 0; c17 returned 15.

/// The definitions of [`codegen_inline_asm_x86_64_pressure_mega`]'s local
/// memory-operand section: `NI`, `sink`, `touch` and `many_memory_operands`,
/// generated. `cc/tests/inline_asm/inline_asm_probe.rs` has the same generator for
/// the test that reads this function's assembly.
#[cfg(target_arch = "x86_64")]
fn many_local_memory_operands_x86_64() -> String {
    let plan = ["ch", "rw", "wo", "in"].repeat(4);
    let (mut decls, mut outs, mut ins, mut checks) = (vec![], vec![], vec![], vec![]);
    outs.push(r#"[sum] "=m"(sum)"#.to_string());
    let mut body = String::from(r"movq $0, %[sum]\n\t");
    let mut sum = 0;
    for (i, kind) in plan.iter().enumerate() {
        match *kind {
            "ch" => {
                decls.push(format!("    char m{i} = {i};"));
                outs.push(format!(r#"[m{i}] "+m"(m{i})"#));
                body.push_str(&format!(
                    r"movb %[m{i}], %%al\n\taddb $1, %%al\n\tmovb %%al, %[m{i}]\n\t"
                ));
                checks.push(format!("    if (m{i} != {i} + 1) return {};", i + 1));
            }
            "rw" => {
                decls.push(format!("    long m{i} = {i} * 1000;"));
                outs.push(format!(r#"[m{i}] "+m"(m{i})"#));
                body.push_str(&format!(
                    r"movq %[m{i}], %%rax\n\taddq $1, %%rax\n\tmovq %%rax, %[m{i}]\n\t"
                ));
                checks.push(format!("    if (m{i} != {i} * 1000 + 1) return {};", i + 1));
            }
            "wo" => {
                decls.push(format!("    long m{i} = {i} * 1000;"));
                outs.push(format!(r#"[m{i}] "=m"(m{i})"#));
                body.push_str(&format!(r"movq ${}, %[m{i}]\n\t", i + 7));
                checks.push(format!("    if (m{i} != {}) return {};", i + 7, i + 1));
            }
            _ => {
                decls.push(format!("    long m{i} = {i} * 1000;"));
                ins.push(format!(r#"[m{i}] "m"(m{i})"#));
                body.push_str(&format!(r"movq %[m{i}], %%rax\n\taddq %%rax, %[sum]\n\t"));
                sum += i * 1000;
            }
        }
    }
    format!(
        r#"#define NI __attribute__((noinline))
volatile long sink;
NI void touch(void *p) {{ sink += *(volatile char *)p; }}

NI int many_memory_operands(void)
{{
    volatile char lo[4000];
{decls}
    long sum;
    touch((void *)lo);
    __asm__ volatile(
        "{body}"
        : {outs}
        : {ins}
        : "rax", "memory");
{checks}
    if (sum != {sum}) return 100;
    return 0;
}}
"#,
        decls = decls.join("\n"),
        outs = outs.join(", "),
        ins = ins.join(", "),
        checks = checks.join("\n"),
    )
}

#[cfg(target_arch = "x86_64")]
const X86_64_PRESSURE: &str = r#"
/* Appended to `many_local_memory_operands_x86_64()`, which defines `NI`,
 * `sink`, `touch` and `many_memory_operands`.
 *
 * Exit codes: section k fails with its base + its original code.
 *  1 early_clobber_x86_64                 10..19
 *  2 numbering_x86_64                     20..29
 *  3 register_operands_x86_64             30..39
 *  4 mixed_memory_operands (x86-64 half)  40..49
 *  5 operands_avoid_clobbered_registers (x86-64 half) 50..59
 *  6 pointer_memory_operands_under_pressure_x86_64    60..79
 *  7 local_memory_operands_x86_64        100..116, 200
 */

/* ---- 1. early_clobber_x86_64 ---- */
/* Each "=&r" output is written before any input is read, so no output may
   share a register with an input, even one whose value dies at the asm. */
NI long ec_early(long a, long b)
{
    long t;
    __asm__("movq $1, %0\n\taddq %1, %0\n\taddq %2, %0" : "=&r"(t) : "r"(a), "r"(b));
    return t;
}
NI long ec_early2(long a, long b)
{
    long t, u;
    __asm__("movq $1, %0\n\tmovq $2, %1\n\taddq %2, %0\n\taddq %3, %1"
            : "=&r"(t), "=&r"(u) : "r"(a), "r"(b));
    return t * 1000 + u;
}
/* The address of a "+m" operand is an input too. */
NI long ec_early_mem(long *p)
{
    long t;
    __asm__("movq $5, %0\n\taddq %1, %0\n\tmovq %0, %1" : "=&r"(t), "+m"(*p));
    return t;
}
/* "+&r": read-write, and still apart from the other input. */
NI long ec_plus_early(long t, long b)
{
    __asm__("addq %1, %0\n\taddq %1, %0" : "+&r"(t) : "r"(b));
    return t;
}
/* No "&": the output may take a dying input's register, and must still be
   right when it does. */
NI long ec_plain(long a)
{
    long t;
    __asm__("leaq 1(%1), %0" : "=r"(t) : "r"(a));
    return t;
}
/* An explicit tied input "0" is operand %1; the next input is %2. */
NI long ec_tied(long a, long b)
{
    long t;
    __asm__("addq %2, %0" : "=r"(t) : "0"(a), "r"(b));
    return t;
}
NI long ec_tied3(long a, long b, long c)
{
    long t;
    __asm__("addq %2, %0\n\taddq %3, %0" : "=r"(t) : "0"(a), "r"(b), "r"(c));
    return t;
}
/* 6 early-clobber outputs and 6 inputs: 12 distinct registers. */
NI long ec_pressure(long a0, long a1, long a2, long a3, long a4, long a5)
{
    long o0, o1, o2, o3, o4, o5;
    __asm__("movq $1, %0\n\tmovq $2, %1\n\tmovq $3, %2\n\tmovq $4, %3\n\tmovq $5, %4\n\tmovq $6, %5\n\taddq %6, %0\n\taddq %7, %1\n\taddq %8, %2\n\taddq %9, %3\n\taddq %10, %4\n\taddq %11, %5" : "=&r"(o0), "=&r"(o1), "=&r"(o2), "=&r"(o3), "=&r"(o4), "=&r"(o5) : "r"(a0), "r"(a1), "r"(a2), "r"(a3), "r"(a4), "r"(a5));
    return o0 * 1 + o1 * 10 + o2 * 100 + o3 * 1000 + o4 * 10000 + o5 * 100000;
}
static int t_early_clobber_x86_64(void)
{
    long v = 100;
    if (ec_early(10, 20) != 31) return 1;
    if (ec_early2(10, 20) != 11 * 1000 + 22) return 2;
    if (ec_early_mem(&v) != 105 || v != 105) return 3;
    if (ec_plus_early(1, 10) != 21) return 4;
    if (ec_plain(41) != 42) return 5;
    if (ec_tied(10, 20) != 30 || ec_tied(20, 10) != 30) return 6;
    if (ec_tied3(1, 2, 3) != 6) return 7;
    if (ec_pressure(1, 1, 1, 1, 1, 1) != 765432) return 8;
    return 0;
}

/* ---- 2. numbering_x86_64 ---- */
/* gcc numbers operands as outputs, the inputs written, then the hidden input
   of each "+" output; asm goto labels come after all of them. */
NI long plus_then_input(long t, long b)
{
    __asm__("addq %1, %0" : "+r"(t) : "r"(b));
    return t;
}
NI long two_plus(long t, long u, long b)
{
    __asm__("addq %2, %0\n\taddq %2, %1" : "+r"(t), "+r"(u) : "r"(b));
    return t * 100 + u;
}
/* One output, one input, one hidden input: the label is %l3. */
NI int goto_after_hidden(long t, long b)
{
    __asm__ goto("addq %1, %0\n\tjmp %l3" : "+r"(t) : "r"(b) : : out);
    return 0;
out:
    return (int)t;
}
/* Ten inputs: the label is %l10, two digits. */
NI int goto_two_digits(long a0, long a1, long a2, long a3, long a4, long a5, long a6, long a7, long a8, long a9)
{
    __asm__ goto("jmp %l10" : : "r"(a0), "r"(a1), "r"(a2), "r"(a3), "r"(a4), "r"(a5), "r"(a6), "r"(a7), "r"(a8), "r"(a9) : : out);
    return 0;
out:
    return 1;
}
/* The output is valid on every path out of an asm goto, not only the
   fall-through. */
NI long goto_output(long x)
{
    long r;
    __asm__ goto("leaq 1(%1), %0\n\tcmpq $10, %1\n\tjg %l[big]\n\tjmp %l[small]" : "=r"(r) : "r"(x) : "cc" : big, small);
    return -1;
big:
    return r * 10;
small:
    return r;
}
static int t_numbering_x86_64(void)
{
    if (plus_then_input(1, 10) != 11) return 1;
    if (two_plus(1, 2, 10) != 1112) return 2;
    if (goto_after_hidden(1, 10) != 11) return 3;
    if (goto_two_digits(0,1,2,3,4,5,6,7,8,9) != 1) return 4;
    if (goto_output(20) != 210 || goto_output(3) != 4) return 5;
    return 0;
}

/* ---- 3. register_operands_x86_64 ---- */
/* A register-class input whose value is a constant still goes in a register:
   the template may use it where no immediate is allowed. */
NI long ro_k(void) { long t; __asm__("leaq 8(%1), %0" : "=r"(t) : "r"(100L)); return t; }

volatile long ro_vseed = 1;
/* 12 register inputs in one statement while other values stay live across
   it: an operand without a register of its own must not be put in one that
   holds something else. */
NI long ro_wide(long *a)
{
    long k0 = ro_vseed * 100;
    long k1 = ro_vseed * 101;
    long k2 = ro_vseed * 102;
    long k3 = ro_vseed * 103;
    long k4 = ro_vseed * 104;
    long k5 = ro_vseed * 105;
    long r;
    __asm__("movq $0, %0\n\taddq %1, %0\n\taddq %2, %0\n\taddq %3, %0\n\taddq %4, %0\n\taddq %5, %0\n\taddq %6, %0\n\taddq %7, %0\n\taddq %8, %0\n\taddq %9, %0\n\taddq %10, %0\n\taddq %11, %0\n\taddq %12, %0" : "=&r"(r) : "r"(a[0]), "r"(a[1]), "r"(a[2]), "r"(a[3]), "r"(a[4]), "r"(a[5]), "r"(a[6]), "r"(a[7]), "r"(a[8]), "r"(a[9]), "r"(a[10]), "r"(a[11]));
    return r + k0 + k1 + k2 + k3 + k4 + k5;
}
static int t_register_operands_x86_64(void)
{
    if (ro_k() != 108) return 2;
    long a[12];
    for (int i = 0; i < 12; i++) a[i] = i + 1;
    return ro_wide(a) == 693 ? 0 : 1;
}

/* ---- 4. mixed_memory_operands, x86-64 half ---- */
struct P { long a; int b[4]; };
long mm_g = 5;
static long mm_sg = 6;
NI long mm_mix(long param, long *ptr)
{
    struct P s = { 1, { 2, 3, 4, 5 } };
    long arr[6] = { 10, 11, 12, 13, 14, 15 };
    long local = 7;
    __asm__ volatile(
        "addq $1, %0\n\taddl $1, %1\n\taddq $1, %2\n\taddq $1, %3\n\t"
        "addq $1, %4\n\taddq $1, %5\n\taddq $1, %6\n\taddq $1, %7"
        : "+m"(s.a), "+m"(s.b[2]), "+m"(arr[4]), "+m"(mm_g), "+m"(mm_sg), "+m"(param),
          "+m"(*ptr), "+m"(local));
    return s.a + s.b[2] + arr[4] + mm_g + mm_sg + param + *ptr + local
         + s.b[1] + s.b[3] + arr[3] + arr[5];
}
static int t_mixed_memory_operands(void)
{
    long x = 100;
    if (mm_mix(20, &x) != 2 + 5 + 15 + 6 + 7 + 21 + 101 + 8 + 3 + 5 + 13 + 15) return 1;
    if (x != 101 || mm_g != 6 || mm_sg != 7) return 2;
    return 0;
}

/* ---- 5. operands_avoid_clobbered_registers, x86-64 half ---- */
/* The template writes %rax before reading its operands, and says so: no
   operand may live in a clobbered register. */
NI long reg_in(long a, long b)
{
    long t;
    __asm__("movq $1000, %%rax\n\tmovq %1, %0\n\taddq %2, %0" : "=r"(t) : "r"(a), "r"(b) : "rax");
    return t;
}
NI long mem_in(long *p, long *q)
{
    long t;
    __asm__("movq $0, %%rax\n\tmovq %1, %0\n\taddq %2, %0" : "=r"(t) : "m"(*p), "m"(*q) : "rax");
    return t;
}
NI long out_clob(long a)
{
    long t;
    __asm__("movq %1, %0\n\tmovq $0, %%rax" : "=r"(t) : "r"(a) : "rax");
    return t;
}
static int t_operands_avoid_clobbered_registers(void)
{
    long x = 3, y = 4;
    if (reg_in(10, 20) != 30) return 1;
    if (mem_in(&x, &y) != 7) return 2;
    if (out_clob(5) != 5) return 3;
    return 0;
}

/* ---- 6. pointer_memory_operands_under_pressure_x86_64 ---- */
NI void *opaque(void *p) { return p; }
NI int pointers(void)
{
    long m0 = 0 * 10;
    long m1 = 1 * 10;
    long m2 = 2 * 10;
    long m3 = 3 * 10;
    long m4 = 4 * 10;
    long m5 = 5 * 10;
    long m6 = 6 * 10;
    long m7 = 7 * 10;
    long m8 = 8 * 10;
    long m9 = 9 * 10;
    long m10 = 10 * 10;
    long m11 = 11 * 10;
    long *p0 = opaque(&m0);
    long *p1 = opaque(&m1);
    long *p2 = opaque(&m2);
    long *p3 = opaque(&m3);
    long *p4 = opaque(&m4);
    long *p5 = opaque(&m5);
    long *p6 = opaque(&m6);
    long *p7 = opaque(&m7);
    long *p8 = opaque(&m8);
    long *p9 = opaque(&m9);
    long *p10 = opaque(&m10);
    long *p11 = opaque(&m11);
    __asm__ volatile("addq $1, %0\n\taddq $1, %1\n\taddq $1, %2\n\taddq $1, %3\n\taddq $1, %4\n\taddq $1, %5\n\taddq $1, %6\n\taddq $1, %7\n\taddq $1, %8\n\taddq $1, %9\n\taddq $1, %10\n\taddq $1, %11\n\t" : "+m"(*p0), "+m"(*p1), "+m"(*p2), "+m"(*p3), "+m"(*p4), "+m"(*p5), "+m"(*p6), "+m"(*p7), "+m"(*p8), "+m"(*p9), "+m"(*p10), "+m"(*p11) : : "rax", "memory");
    if (m0 != 0 * 10 + 1) return 1;
    if (m1 != 1 * 10 + 1) return 2;
    if (m2 != 2 * 10 + 1) return 3;
    if (m3 != 3 * 10 + 1) return 4;
    if (m4 != 4 * 10 + 1) return 5;
    if (m5 != 5 * 10 + 1) return 6;
    if (m6 != 6 * 10 + 1) return 7;
    if (m7 != 7 * 10 + 1) return 8;
    if (m8 != 8 * 10 + 1) return 9;
    if (m9 != 9 * 10 + 1) return 10;
    if (m10 != 10 * 10 + 1) return 11;
    if (m11 != 11 * 10 + 1) return 12;
    return 0;
}

int main(void)
{
    int r;
    if ((r = t_early_clobber_x86_64()) != 0) return 10 + r;
    if ((r = t_numbering_x86_64()) != 0) return 20 + r;
    if ((r = t_register_operands_x86_64()) != 0) return 30 + r;
    if ((r = t_mixed_memory_operands()) != 0) return 40 + r;
    if ((r = t_operands_avoid_clobbered_registers()) != 0) return 50 + r;
    if ((r = pointers()) != 0) return 60 + r;
    if ((r = many_memory_operands()) != 0) return 100 + r;
    return 0;
}
"#;

/// Consolidates codegen_inline_asm_early_clobber_x86_64,
/// codegen_inline_asm_numbering_x86_64,
/// codegen_inline_asm_register_operands_x86_64,
/// codegen_inline_asm_local_memory_operands_x86_64,
/// codegen_inline_asm_pointer_memory_operands_under_pressure_x86_64 and the
/// x86-64 halves of codegen_inline_asm_mixed_memory_operands and
/// codegen_inline_asm_operands_avoid_clobbered_registers. The templates are
/// x86-64 assembly, run on the host: an x86-64 host only.
#[cfg(target_arch = "x86_64")]
#[test]
fn codegen_inline_asm_x86_64_pressure_mega() {
    let src = format!("{}{X86_64_PRESSURE}", many_local_memory_operands_x86_64());
    assert_eq!(compile_and_run("asm_x86_pressure", &src, &[]), 0);
    let o2 = vec!["-O2".to_string()];
    assert_eq!(compile_and_run("asm_x86_pressure_o2", &src, &o2), 0);
}

// ============================================================================
// AArch64 programs
// ============================================================================
//
// codegen_inline_asm_aarch64_class_letter_k_immediate: `K` on aarch64 —
// 32-bit logical immediate. c17 maps to Imm.
//
// codegen_inline_asm_width_modifier_applies_to_a_materialized_constant:
// The template chooses the width it wants, so a materialized constant has to
// be handed over as a *register* rather than a pre-rendered name: `%w1`
// against a hard-coded `x9` assembled as `mov w0, x9`.
//
// codegen_inline_asm_two_general_operands_are_distinct:
// Two general-register operands get two different registers.
//
// Both scratch-taking arms took `Reg::scratch_regs().0` -- X9 -- with no
// tracking of whether it was already spent, so `"r"(a), "r"(b)` with two FP
// values emitted `fmov x9, d0; fmov x9, d1; add x0, x9, x9`: operand 1
// destroyed, the result twice operand 2, and no diagnostic. X10 and X11 were
// reserved and idle the whole time.
#[cfg(target_arch = "aarch64")]
const AARCH64_MATRIX: &str = r#"
/* Exit codes: section 1 keeps its own codes (1..75); section k >= 2 fails
 * with 100 + 10*(k-2) + its original code.
 *  1 inline_asm_aarch64_mega                              1..99
 *  2 aarch64_class_letter_k_immediate                   100..109
 *  3 width_modifier_applies_to_a_materialized_constant  110..119
 *  4 two_general_operands_are_distinct                  120..129
 */

/* 1. The AArch64 inline assembly mega-test. */
static int t_inline_asm_aarch64_mega(void) {
    // ========== BASIC ASM (returns 1-19) ==========
    {
        // Output register
        int result;
        __asm__("mov %w0, #42" : "=r"(result));
        if (result != 42) return 1;

        // Input/output
        int x = 10;
        __asm__("add %w0, %w0, #5" : "+r"(x));
        if (x != 15) return 2;

        // Two operands
        int a = 10, b = 20;
        int r;
        __asm__("add %w0, %w1, %w2"
                : "=r"(r)
                : "r"(a), "r"(b));
        if (r != 30) return 3;

        // Multiline nops
        __asm__ volatile("nop\n\tnop\n\tnop");

        // With memory clobber
        result = 0;
        __asm__ volatile("mov %w0, #1" : "=r"(result) : : "memory");
        if (result != 1) return 4;
    }

    // ========== ASM SYNTAX VARIANTS (returns 20-29) ==========
    {
        __asm__ volatile("nop");
        asm volatile("nop");
        __asm volatile("nop");
    }

    // ========== MATCHING CONSTRAINTS (returns 30-39) ==========
    {
        int x = 10;
        __asm__("add %w0, %w0, #5" : "=r"(x) : "0"(x));
        if (x != 15) return 30;
    }

    // ========== NAMED OPERANDS (returns 40-49) ==========
    {
        int result;
        __asm__("mov %w[out], #42" : [out] "=r"(result));
        if (result != 42) return 40;

        int x = 10, y = 20;
        int r;
        __asm__("add %w[res], %w[a], %w[b]"
                : [res] "=r"(r)
                : [a] "r"(x), [b] "r"(y));
        if (r != 30) return 41;
    }

    // ========== CLOBBERS (returns 50-59) ==========
    {
        // Memory clobber
        int x = 10;
        __asm__ volatile("" ::: "memory");
        if (x != 10) return 50;

        // CC clobber
        x = 5;
        __asm__ volatile("cmp %w0, #0" : : "r"(x) : "cc");

        // Early clobber
        int a = 10, b = 20;
        int result;
        __asm__("add %w0, %w1, %w2"
                : "=&r"(result)
                : "r"(a), "r"(b));
        if (result != 30) return 51;
    }

    // ========== ASM GOTO (returns 70-89) ==========
    {
        // Basic asm goto
        int x = 5;
        __asm__ goto("cmp %w0, #5\n\t"
                     "beq %l[match1]"
                     : : "r"(x) : "cc" : match1);
        return 70;
match1:

        // Fallthrough case
        x = 10;
        __asm__ goto("cmp %w0, #5\n\t"
                     "beq %l[match2]"
                     : : "r"(x) : "cc" : match2);
        goto cont2;
match2:
        return 71;
cont2:

        // Named label reference
        x = 5;
        __asm__ goto("cmp %w0, #5\n\t"
                     "beq %l[target]"
                     : : "r"(x) : "cc" : target);
        return 72;
target:

        // Multiple labels
        x = 2;
        __asm__ goto("cmp %w0, #1\n\t"
                     "beq %l[one]\n\t"
                     "cmp %w0, #2\n\t"
                     "beq %l[two]\n\t"
                     "b %l[other]"
                     : : "r"(x) : "cc" : one, two, other);
        return 73;
one:
        return 74;
two:
        goto end_goto;
other:
        return 75;
end_goto:
        ;
    }

    return 0;
}

/* 2. `K` on aarch64 -- 32-bit logical immediate. c17 maps to Imm. */
static int t_aarch64_class_letter_k_immediate(void) {
    int x = 0xFF;
    int r;
    __asm__("and %w0, %w1, #15" : "=r"(r) : "r"(x));
    return (r == 15) ? 0 : 1;
}

/* 3. The template chooses the width it wants, so a materialized constant
   has to be handed over as a *register* rather than a pre-rendered name:
   `%w1` against a hard-coded `x9` assembled as `mov w0, x9`. */
static int t_width_modifier_applies_to_a_materialized_constant(void) {
    unsigned int lo = 0;
    unsigned long full = 0;
    __asm__ ("mov %w0, %w1" : "=r"(lo) : "r"(1.5f));
    __asm__ ("mov %0, %1"   : "=r"(full) : "r"(1.5));
    if (lo != 0x3FC00000U) return 1;
    if (full != 0x3FF8000000000000UL) return 2;
    return 0;
}

/* 4. Two general-register operands get two different registers: `"r"(a),
   "r"(b)` with two FP values must not both land in X9. */
static long bits(double d) { union { double d; long l; } u; u.d = d; return u.l; }

static long add_bits(double a, double b) {
    long r;
    __asm__("add %0, %1, %2" : "=r"(r) : "r"(a), "r"(b));
    return r;
}

static int t_two_general_operands_are_distinct(void) {
    double x = 2.0, y = 3.0;
    if (add_bits(x, y) != bits(x) + bits(y)) return 1;
    /* Distinct values, so sharing a register cannot pass by coincidence. */
    if (add_bits(1.0, 8.0) != bits(1.0) + bits(8.0)) return 2;
    return 0;
}

int main(void) {
    int r;
    if ((r = t_inline_asm_aarch64_mega()) != 0) return r;
    if ((r = t_aarch64_class_letter_k_immediate()) != 0) return 100 + r;
    if ((r = t_width_modifier_applies_to_a_materialized_constant()) != 0) return 110 + r;
    if ((r = t_two_general_operands_are_distinct()) != 0) return 120 + r;
    return 0;
}
"#;

/// Consolidates codegen_inline_asm_aarch64_mega,
/// codegen_inline_asm_aarch64_class_letter_k_immediate,
/// codegen_inline_asm_width_modifier_applies_to_a_materialized_constant and
/// codegen_inline_asm_two_general_operands_are_distinct.
#[cfg(target_arch = "aarch64")]
#[test]
fn codegen_inline_asm_aarch64_mega() {
    assert_eq!(
        compile_and_run("asm_aarch64_mega", AARCH64_MATRIX, &[]),
        0,
        "K constraint must accept logical immediates"
    );
}

/// A vector-class operand gets a vector register, on both sides of the asm.
///
/// The aarch64 output loop had no vector arm at all, so a `"=w"` output took
/// whatever the allocator gave the pseudo -- a general register -- and emitted
/// `fmov d17, x0` around a template the assembler then rejected. An earlier fix addressed
/// the x86-64 twin and recorded this target as sound; it was not, because the
/// output never reaches the path that renders a `Loc::VReg` correctly.
///
/// The `b`/`h`/`s`/`d`/`q` operand modifiers land with it: without them a
/// vector operand could not be named in a template at all, so there was no
/// way to write a working `"w"` asm.
#[test]
#[cfg(target_arch = "aarch64")]
fn codegen_inline_asm_vector_constraint() {
    let code = r#"
static double vsqrt(double a) { double r; __asm__("fsqrt %d0, %d1" : "=w"(r) : "w"(a)); return r; }
static float  fsqrt_(float a) { float  r; __asm__("fsqrt %s0, %s1" : "=w"(r) : "w"(a)); return r; }

int main(void) {
    if (vsqrt(4.0) != 2.0) return 1;
    if (vsqrt(16.0) != 4.0) return 2;
    if (fsqrt_(9.0f) != 3.0f) return 3;

    /* Three vector operands at once: all three scratch registers. */
    double r;
    __asm__("fadd %d0, %d1, %d2" : "=w"(r) : "w"(1.5), "w"(2.5));
    if (r != 4.0) return 4;

    /* A read-write vector operand is loaded before the template. */
    double x = 4.0;
    __asm__("fsqrt %d0, %d0" : "+w"(x));
    if (x != 2.0) return 5;
    return 0;
}
"#;
    assert_eq!(compile_and_run("asm_vector_constraint", code, &[]), 0);
    assert_eq!(
        compile_and_run_optimized("asm_vector_constraint_opt", code),
        0
    );
}

// codegen_inline_asm_early_clobber_aarch64:
// The aarch64 counterpart, under qemu. Ten early-clobber outputs and ten
// inputs take twenty distinct registers.
//
// codegen_inline_asm_numbering_aarch64:
// The aarch64 counterpart. aarch64 numbered the hidden input of a `"+r"` in
// place, so `%1` in `"add %0, %0, %1" : "+r"(t) : "r"(b)` named `t` again.
//
// codegen_inline_asm_register_operands_aarch64:
// The aarch64 counterpart: twenty-six register inputs and an early-clobber
// output, more operands than the allocator has registers.
//
// The aarch64 halves of codegen_inline_asm_mixed_memory_operands,
// codegen_inline_asm_operands_avoid_clobbered_registers and
// codegen_inline_asm_operand_address_used_elsewhere (documented with their
// x86-64 / host halves).
const AARCH64_QEMU: &str = r#"
/* Exit codes: section k fails with 10*k + its original code.
 *  1 early_clobber_aarch64                                  10..19
 *  2 numbering_aarch64                                      20..29
 *  3 register_operands_aarch64                              30..39
 *  4 mixed_memory_operands (aarch64 half)                   40..49
 *  5 operands_avoid_clobbered_registers (aarch64 half)      50..59
 *  6 operand_address_used_elsewhere (aarch64 half)          60..69
 */
#define NI __attribute__((noinline))

/* ---- 1. early_clobber_aarch64 ---- */
/* Each "=&r" output is written before any input is read, so no output may
   share a register with an input, even one whose value dies at the asm. */
NI long ec_early(long a, long b)
{
    long t;
    __asm__("mov %0, #1\n\tadd %0, %0, %1\n\tadd %0, %0, %2" : "=&r"(t) : "r"(a), "r"(b));
    return t;
}
NI long ec_early2(long a, long b)
{
    long t, u;
    __asm__("mov %0, #1\n\tmov %1, #2\n\tadd %0, %0, %2\n\tadd %1, %1, %3"
            : "=&r"(t), "=&r"(u) : "r"(a), "r"(b));
    return t * 1000 + u;
}
/* The address of a "+m" operand is an input too. */
NI long ec_early_mem(long *p)
{
    long t;
    __asm__("mov %0, #5\n\tldr x9, %1\n\tadd %0, %0, x9\n\tstr %0, %1" : "=&r"(t), "+m"(*p) : : "x9");
    return t;
}
/* "+&r": read-write, and still apart from the other input. */
NI long ec_plus_early(long t, long b)
{
    __asm__("add %0, %0, %1\n\tadd %0, %0, %1" : "+&r"(t) : "r"(b));
    return t;
}
/* No "&": the output may take a dying input's register, and must still be
   right when it does. */
NI long ec_plain(long a)
{
    long t;
    __asm__("add %0, %1, #1" : "=r"(t) : "r"(a));
    return t;
}
NI long ec_tied(long a, long b)
{
    long t;
    __asm__("add %0, %0, %2" : "=r"(t) : "0"(a), "r"(b));
    return t;
}
/* 10 early-clobber outputs and 10 inputs: 20 distinct registers. */
NI long ec_pressure(long a0, long a1, long a2, long a3, long a4, long a5, long a6, long a7, long a8, long a9)
{
    long o0, o1, o2, o3, o4, o5, o6, o7, o8, o9;
    __asm__("mov %0, #1\n\tmov %1, #2\n\tmov %2, #3\n\tmov %3, #4\n\tmov %4, #5\n\tmov %5, #6\n\tmov %6, #7\n\tmov %7, #8\n\tmov %8, #9\n\tmov %9, #10\n\tadd %0, %0, %10\n\tadd %1, %1, %11\n\tadd %2, %2, %12\n\tadd %3, %3, %13\n\tadd %4, %4, %14\n\tadd %5, %5, %15\n\tadd %6, %6, %16\n\tadd %7, %7, %17\n\tadd %8, %8, %18\n\tadd %9, %9, %19" : "=&r"(o0), "=&r"(o1), "=&r"(o2), "=&r"(o3), "=&r"(o4), "=&r"(o5), "=&r"(o6), "=&r"(o7), "=&r"(o8), "=&r"(o9) : "r"(a0), "r"(a1), "r"(a2), "r"(a3), "r"(a4), "r"(a5), "r"(a6), "r"(a7), "r"(a8), "r"(a9));
    return o0 * 1 + o1 * 2 + o2 * 3 + o3 * 4 + o4 * 5 + o5 * 6 + o6 * 7 + o7 * 8 + o8 * 9 + o9 * 10;
}
static int t_early_clobber_aarch64(void)
{
    long v = 100;
    if (ec_early(10, 20) != 31) return 1;
    if (ec_early2(10, 20) != 11 * 1000 + 22) return 2;
    if (ec_early_mem(&v) != 105 || v != 105) return 3;
    if (ec_plus_early(1, 10) != 21) return 4;
    if (ec_plain(41) != 42) return 5;
    if (ec_tied(10, 20) != 30 || ec_tied(20, 10) != 30) return 6;
    if (ec_pressure(100, 200, 300, 400, 500, 600, 700, 800, 900, 1000) != 38885) return 8;
    return 0;
}

/* ---- 2. numbering_aarch64 ---- */
/* gcc numbers operands as outputs, the inputs written, then the hidden input
   of each "+" output; asm goto labels come after all of them. */
NI long plus_then_input(long t, long b)
{
    __asm__("add %0, %0, %1" : "+r"(t) : "r"(b));
    return t;
}
NI long two_plus(long t, long u, long b)
{
    __asm__("add %0, %0, %2\n\tadd %1, %1, %2" : "+r"(t), "+r"(u) : "r"(b));
    return t * 100 + u;
}
/* One output, one input, one hidden input: the label is %l3. */
NI int goto_after_hidden(long t, long b)
{
    __asm__ goto("add %0, %0, %1\n\tb %l3" : "+r"(t) : "r"(b) : : out);
    return 0;
out:
    return (int)t;
}
/* Ten inputs: the label is %l10, two digits. */
NI int goto_two_digits(long a0, long a1, long a2, long a3, long a4, long a5, long a6, long a7, long a8, long a9)
{
    __asm__ goto("b %l10" : : "r"(a0), "r"(a1), "r"(a2), "r"(a3), "r"(a4), "r"(a5), "r"(a6), "r"(a7), "r"(a8), "r"(a9) : : out);
    return 0;
out:
    return 1;
}
/* The output is valid on every path out of an asm goto, not only the
   fall-through. */
NI long goto_output(long x)
{
    long r;
    __asm__ goto("add %0, %1, #1\n\tcmp %1, #10\n\tb.gt %l[big]\n\tb %l[small]" : "=r"(r) : "r"(x) : "cc" : big, small);
    return -1;
big:
    return r * 10;
small:
    return r;
}
static int t_numbering_aarch64(void)
{
    if (plus_then_input(1, 10) != 11) return 1;
    if (two_plus(1, 2, 10) != 1112) return 2;
    if (goto_after_hidden(1, 10) != 11) return 3;
    if (goto_two_digits(0,1,2,3,4,5,6,7,8,9) != 1) return 4;
    if (goto_output(20) != 210 || goto_output(3) != 4) return 5;
    return 0;
}

/* ---- 3. register_operands_aarch64 ---- */
/* A register-class input whose value is a constant still goes in a register:
   the template may use it where no immediate is allowed. */
NI long ro_k(void) { long t; __asm__("add %0, %1, %1" : "=r"(t) : "r"(100L)); return t; }

NI long ro_wide(long *a)
{
    long r;
    __asm__("mov %0, #0\n\tadd %0, %0, %1\n\tadd %0, %0, %2\n\tadd %0, %0, %3\n\tadd %0, %0, %4\n\tadd %0, %0, %5\n\tadd %0, %0, %6\n\tadd %0, %0, %7\n\tadd %0, %0, %8\n\tadd %0, %0, %9\n\tadd %0, %0, %10\n\tadd %0, %0, %11\n\tadd %0, %0, %12\n\tadd %0, %0, %13\n\tadd %0, %0, %14\n\tadd %0, %0, %15\n\tadd %0, %0, %16\n\tadd %0, %0, %17\n\tadd %0, %0, %18\n\tadd %0, %0, %19\n\tadd %0, %0, %20\n\tadd %0, %0, %21\n\tadd %0, %0, %22\n\tadd %0, %0, %23\n\tadd %0, %0, %24\n\tadd %0, %0, %25\n\tadd %0, %0, %26" : "=&r"(r) : "r"(a[0]), "r"(a[1]), "r"(a[2]), "r"(a[3]), "r"(a[4]), "r"(a[5]), "r"(a[6]), "r"(a[7]), "r"(a[8]), "r"(a[9]), "r"(a[10]), "r"(a[11]), "r"(a[12]), "r"(a[13]), "r"(a[14]), "r"(a[15]), "r"(a[16]), "r"(a[17]), "r"(a[18]), "r"(a[19]), "r"(a[20]), "r"(a[21]), "r"(a[22]), "r"(a[23]), "r"(a[24]), "r"(a[25]));
    return r;
}
static int t_register_operands_aarch64(void)
{
    if (ro_k() != 200) return 2;
    long a[26];
    for (int i = 0; i < 26; i++) a[i] = i + 1;
    return ro_wide(a) == 351 ? 0 : 1;
}

/* ---- 4. mixed_memory_operands, aarch64 half ---- */
struct P { long a; int b[4]; };
long mm_g = 5;
static long mm_sg = 6;
NI long mm_mix(long param, long *ptr)
{
    struct P s = { 1, { 2, 3, 4, 5 } };
    long arr[6] = { 10, 11, 12, 13, 14, 15 };
    long local = 7;
    __asm__ volatile(
        "ldr x9, %0\n\tadd x9, x9, #1\n\tstr x9, %0\n\t"
        "ldr w9, %1\n\tadd w9, w9, #1\n\tstr w9, %1\n\t"
        "ldr x9, %2\n\tadd x9, x9, #1\n\tstr x9, %2\n\t"
        "ldr x9, %3\n\tadd x9, x9, #1\n\tstr x9, %3\n\t"
        "ldr x9, %4\n\tadd x9, x9, #1\n\tstr x9, %4\n\t"
        "ldr x9, %5\n\tadd x9, x9, #1\n\tstr x9, %5\n\t"
        "ldr x9, %6\n\tadd x9, x9, #1\n\tstr x9, %6\n\t"
        "ldr x9, %7\n\tadd x9, x9, #1\n\tstr x9, %7"
        : "+m"(s.a), "+m"(s.b[2]), "+m"(arr[4]), "+m"(mm_g), "+m"(mm_sg), "+m"(param),
          "+m"(*ptr), "+m"(local)
        : : "x9");
    return s.a + s.b[2] + arr[4] + mm_g + mm_sg + param + *ptr + local
         + s.b[1] + s.b[3] + arr[3] + arr[5];
}
static int t_mixed_memory_operands(void)
{
    long x = 100;
    if (mm_mix(20, &x) != 2 + 5 + 15 + 6 + 7 + 21 + 101 + 8 + 3 + 5 + 13 + 15) return 1;
    if (x != 101 || mm_g != 6 || mm_sg != 7) return 2;
    return 0;
}

/* ---- 5. operands_avoid_clobbered_registers, aarch64 half ---- */
/* The template writes x0 before reading its operands, and says so: no
   operand may live in a clobbered register. */
NI long reg_in(long a, long b)
{
    long t;
    __asm__("mov x0, #1000\n\tadd %0, %1, %2" : "=r"(t) : "r"(a), "r"(b) : "x0");
    return t;
}
NI long mem_in(long *p, long *q)
{
    long t;
    __asm__("mov x0, #0\n\tldr %0, %1\n\tldr x1, %2\n\tadd %0, %0, x1" : "=r"(t) : "m"(*p), "m"(*q) : "x0", "x1");
    return t;
}
NI long out_clob(long a)
{
    long t;
    __asm__("mov %0, %1\n\tmov x0, #0" : "=r"(t) : "r"(a) : "x0");
    return t;
}
static int t_operands_avoid_clobbered_registers(void)
{
    long x = 3, y = 4;
    if (reg_in(10, 20) != 30) return 1;
    if (mem_in(&x, &y) != 7) return 2;
    if (out_clob(5) != 5) return 3;
    return 0;
}

/* ---- 6. operand_address_used_elsewhere, aarch64 half ---- */
int garr[4];
int *gq;
struct S { int x; int y[3]; } gs;
static int t_operand_address_used_elsewhere(void)
{
    int larr[4];
    int *q, *r, *s;
    __asm__ volatile("" : "=m"(*(gq = &garr[2])));
    if (gq != &garr[2]) return 1;
    __asm__ volatile("" : "=m"(*(q = &larr[1])));
    if (q != &larr[1]) return 2;
    __asm__ volatile("" : "=m"(*(r = &gs.y[1])));
    if (r != &gs.y[1]) return 3;
    s = &larr[3];
    __asm__ volatile("" : "+m"(*s));
    *s = 7;
    if (larr[3] != 7) return 4;
    return 0;
}

int main(void)
{
    int r;
    if ((r = t_early_clobber_aarch64()) != 0) return 10 + r;
    if ((r = t_numbering_aarch64()) != 0) return 20 + r;
    if ((r = t_register_operands_aarch64()) != 0) return 30 + r;
    if ((r = t_mixed_memory_operands()) != 0) return 40 + r;
    if ((r = t_operands_avoid_clobbered_registers()) != 0) return 50 + r;
    if ((r = t_operand_address_used_elsewhere()) != 0) return 60 + r;
    return 0;
}
"#;

/// Consolidates codegen_inline_asm_early_clobber_aarch64,
/// codegen_inline_asm_numbering_aarch64,
/// codegen_inline_asm_register_operands_aarch64 and the aarch64 halves of
/// codegen_inline_asm_mixed_memory_operands,
/// codegen_inline_asm_operands_avoid_clobbered_registers and
/// codegen_inline_asm_operand_address_used_elsewhere: run under qemu on any
/// host that has the cross toolchain.
#[test]
fn codegen_inline_asm_aarch64_qemu_mega() {
    for opt in ["-O0", "-O2"] {
        if let Some(code) = compile_and_run_aarch64("asm_a64_qemu_mega", AARCH64_QEMU, opt) {
            assert_eq!(code, 0, "aarch64 at {opt}");
        }
    }
}

// ============================================================================
// Programs for both 64-bit targets
// ============================================================================

/// An `asm goto` label survives being inlined.
///
/// The label names a *block*, and it is the callee's block. The inliner
/// remaps `bb_true`/`bb_false` and the pseudos inside the asm operands, but
/// not `asm_data.goto_labels` -- so after inlining the label named whichever
/// caller block happened to share the id. For a small callee that is the block
/// holding the asm itself, and the branch became `b .Lmain_1` from inside
/// `.Lmain_1`: the program jumped to its own address and hung.
///
/// This must be *run*, not read: the assembly was well-formed and the label
/// was spelled correctly, which is all a text probe checks. Only executing it
/// shows the branch going to the wrong place.
///
/// Kept apart: it is about an inlining decision, which another function in
/// the translation unit could change.
#[test]
#[cfg(any(target_arch = "x86_64", target_arch = "aarch64"))]
fn codegen_inlined_asm_goto_branches_to_the_right_block() {
    #[cfg(target_arch = "x86_64")]
    let jump = "jmp %l[done]";
    #[cfg(target_arch = "aarch64")]
    let jump = "b %l[done]";

    let code = format!(
        r#"
/* Small enough that the inliner takes it, which is the whole point. */
static int taken(void) {{
    __asm__ goto ("{jump}" : : : : done);
    return 0;
done:
    return 1;
}}

/* The fallthrough arm: the asm does not branch, so the label is not used. */
static int not_taken(void) {{
    __asm__ goto ("" : : : : done);
    return 0;
done:
    return 1;
}}

int main(void) {{
    if (taken() != 1) return 1;
    if (not_taken() != 0) return 2;
    /* Twice, so a second inlining of the same callee is remapped too. */
    if (taken() != 1) return 3;
    if (taken() + not_taken() != 1) return 4;
    return 0;
}}
"#
    );
    assert_eq!(compile_and_run("inlined_asm_goto", &code, &[]), 0);
    assert_eq!(compile_and_run_optimized("inlined_asm_goto_opt", &code), 0);
}

// codegen_asm_goto_releases_a_vla_scope_on_its_label_edge:
// An `asm goto` releases the VLA scopes its label edge leaves.
//
// It has two exits and needs a release on each. The enclosing scope's
// release sits on the fall-through, and the label edge branches straight
// past it -- so a loop whose back edge runs through the jump allocated
// every time round and freed nothing. Each edge now has a block of its own
// and the release goes there.
//
// Observed by address rather than by exhaustion: the same declaration
// reached on the same path allocates at the same address every iteration if
// and only if the previous one was released.
//
// codegen_asm_array_operand_is_a_pointer:
// An array or a function in a register operand has decayed to a pointer
// (C17 6.3.2.1p3-4), so the operand is the pointer's width. c17 sized it
// as the array, and named the register for an odd width as its 32-bit half:
// `0(%eax)` addressed the low four gigabytes, where no stack is.
#[cfg(any(target_arch = "x86_64", target_arch = "aarch64"))]
const BOTH_TARGETS: &str = r#"
/* Exit codes: section k fails with 10*k + its original code.
 *  1 asm_goto_releases_a_vla_scope_on_its_label_edge  10..19
 *  2 asm_array_operand_is_a_pointer                   20..29
 */
#if defined(__x86_64__)
#define VLA_JUMP "jmp %l[again]"
#define AO_STORE "movq $7, 0(%0)"
#define AO_CLOBBERS "memory"
#elif defined(__aarch64__)
#define VLA_JUMP "b %l[again]"
#define AO_STORE "mov x9, #7\n\tstr x9, [%0]"
#define AO_CLOBBERS "x9", "memory"
#endif

/* 1. An `asm goto` releases the VLA scopes its label edge leaves: the same
   declaration reached on the same path allocates at the same address every
   iteration if and only if the previous one was released. */
static int loop_through_asm_goto(int n) {
    void *first = 0;
    int k = 0;
top:
    {
        int a[n];
        a[0] = k;
        if (!first) first = (void *)a;
        else if (first != (void *)a) return 1;
        k++;
        __asm__ goto (VLA_JUMP : : : : again);
        return 2;                 /* the asm always branches */
    }
again:
    if (k < 8) goto top;
    return 0;
}

static int t_asm_goto_releases_a_vla_scope_on_its_label_edge(void) {
    return loop_through_asm_goto(7);
}

/* 2. An array or a function in a register operand has decayed to a pointer
   (C17 6.3.2.1p3-4), so the operand is the pointer's width. */
static long kept[2];
static int seven(void) { return 7; }
static int t_asm_array_operand_is_a_pointer(void) {
    long local[2] = { 0, 0 };
    void *fp;
    __asm__ volatile(AO_STORE : : "r"(local) : AO_CLOBBERS);
    __asm__ volatile(AO_STORE : : "r"(kept) : AO_CLOBBERS);
    __asm__ volatile("" : "=r"(fp) : "0"(seven));
    if (local[0] != 7 || kept[0] != 7) return 1;
    return fp == (void *)seven ? 0 : 2;
}

int main(void) {
    int r;
    if ((r = t_asm_goto_releases_a_vla_scope_on_its_label_edge()) != 0) return 10 + r;
    if ((r = t_asm_array_operand_is_a_pointer()) != 0) return 20 + r;
    return 0;
}
"#;

/// Consolidates codegen_asm_goto_releases_a_vla_scope_on_its_label_edge and
/// codegen_asm_array_operand_is_a_pointer.
#[test]
#[cfg(any(target_arch = "x86_64", target_arch = "aarch64"))]
fn codegen_inline_asm_both_targets_mega() {
    assert_eq!(compile_and_run("asm_both_targets", BOTH_TARGETS, &[]), 0);
    assert_eq!(
        compile_and_run_optimized("asm_both_targets_opt", BOTH_TARGETS),
        0
    );
}

/// A memory operand's address arithmetic can have readers besides the asm:
/// `"=m"(*(q = &arr[2]))` stores the address into `q` before the statement.
/// The linearizer deleted that arithmetic once the operand named the object
/// directly, so the store wrote an undefined register and `q != &arr[2]`
/// afterwards -- for a global, a local and a struct member alike. It is left
/// for DCE now, which knows its readers.
///
/// The aarch64 half is a section of [`codegen_inline_asm_aarch64_qemu_mega`].
const ASM_OPERAND_ADDRESS_SHARED: &str = r#"
int garr[4];
int *gq;
struct S { int x; int y[3]; } gs;
int main(void)
{
    int larr[4];
    int *q, *r, *s;
    __asm__ volatile("" : "=m"(*(gq = &garr[2])));
    if (gq != &garr[2]) return 1;
    __asm__ volatile("" : "=m"(*(q = &larr[1])));
    if (q != &larr[1]) return 2;
    __asm__ volatile("" : "=m"(*(r = &gs.y[1])));
    if (r != &gs.y[1]) return 3;
    s = &larr[3];
    __asm__ volatile("" : "+m"(*s));
    *s = 7;
    if (larr[3] != 7) return 4;
    return 0;
}
"#;

#[test]
fn codegen_inline_asm_operand_address_used_elsewhere() {
    assert_eq!(
        compile_and_run("asm_addr_shared", ASM_OPERAND_ADDRESS_SHARED, &[]),
        0
    );
    let opts = vec!["-O2".to_string()];
    assert_eq!(
        compile_and_run("asm_addr_shared_o2", ASM_OPERAND_ADDRESS_SHARED, &opts),
        0
    );
}

/// The bytes of an extended character in a template reach the assembler
/// once: the string the template assembles holds the two bytes of a UTF-8
/// `é`, not the four its payload's `char`s re-encoded to.
///
/// The asm label names the data the same on ELF and Mach-O, and the
/// definition sits in a function that is never inlined, so it is emitted
/// exactly once.
#[test]
fn codegen_inline_asm_template_extended_characters_assemble_as_written() {
    let src = r#"
extern const char fsasm_cafe[] __asm__("fsasm_cafe");
__attribute__((noinline)) void define_it(void) {
    __asm__(".data\nfsasm_cafe:\n.asciz \"café\"\n.text");
}
int main(void) {
    define_it();
    const char *s = fsasm_cafe;
    int n = 0;
    while (s[n])
        n++;
    if (n != 5)
        return 1;
    if ((unsigned char)s[3] != 0xc3 || (unsigned char)s[4] != 0xa9)
        return 2;
    return 0;
}
"#;
    compile_and_run_everywhere("asm_template_utf8", src);
}

/// Eleven general-purpose register operands (six read-write early-clobber
/// `"+&r"`, four write-only early-clobber `"=&r"`, one `"r"` input) in a
/// single inline-asm statement -- the shape of liblzma's `rc_bit_add_if_1` --
/// with five pointer parameters live across the statement. Requires `%r10`
/// and `%r11` to be allocatable and available to non-x87 inline asm at `-O0`
/// as well as `-O2`.
#[cfg(target_arch = "x86_64")]
#[test]
fn codegen_inline_asm_eleven_gp_operands_x86_64() {
    let src = r#"
#include <stdint.h>

__attribute__((noinline))
static void rc_step(
    uint16_t *probs,
    uint32_t *range_p,
    uint32_t *code_p,
    uint32_t *sym_p,
    uint32_t *dest_p,
    const uint8_t **in_p,
    uint32_t val
) {
    uint32_t range = *range_p;
    uint32_t code = *code_p;
    uint32_t symbol = *sym_p;
    uint32_t dest = *dest_p;
    const uint8_t *in_ptr = *in_p;
    uint32_t t0, t1, t2 = val, t_prob, t_index;

    __asm__(
        "movzwl (%[probs], %q[sym], 2), %[prob]\n\t"
        "movl %[sym], %[idx]\n\t"
        "addl %[dest], %[t2]\n\t"
        "movl %[range], %[t0]\n\t"
        "movl %[code], %[t1]\n\t"
        "addl %[prob], %[t0]\n\t"
        "addl %[idx], %[t1]\n\t"
        "movl %[t0], %[range]\n\t"
        "movl %[t1], %[code]\n\t"
        "movl %[t2], %[dest]\n\t"
        "addl $1, %[sym]\n\t"
        "addq $1, %[in_ptr]"
        : [range] "+&r"(range),
          [code] "+&r"(code),
          [t0] "=&r"(t0),
          [t1] "=&r"(t1),
          [prob] "=&r"(t_prob),
          [idx] "=&r"(t_index),
          [sym] "+&r"(symbol),
          [t2] "+&r"(t2),
          [dest] "+&r"(dest),
          [in_ptr] "+&r"(in_ptr)
        : [probs] "r"(probs)
        : "cc", "memory");

    *range_p = range;
    *code_p = code;
    *sym_p = symbol;
    *dest_p = dest;
    *in_p = in_ptr;
}

__attribute__((noinline))
static long r10_pinned_and_flag_output(long a, long b, long c, long d) {
    register long x __asm__("r10") = a + b;
    int zero = 0;
    long extra = c * 3 + d;
    __asm__(
        "addq %[e], %[x]\n\t"
        "testq %[x], %[x]"
        : [x] "+r"(x), "=@ccz"(zero)
        : [e] "r"(extra)
        : "cc");
    return x + zero;
}

int main(void) {
    uint16_t probs[4] = {10, 20, 30, 40};
    uint8_t buf[4] = {1, 2, 3, 4};
    uint32_t range = 100, code = 200, sym = 2, dest = 50;
    const uint8_t *in_ptr = buf;
    rc_step(probs, &range, &code, &sym, &dest, &in_ptr, 7);
    if (range != 130) return 1;
    if (code != 202) return 2;
    if (sym != 3) return 3;
    if (dest != 57) return 4;
    if (in_ptr != buf + 1) return 5;

    if (r10_pinned_and_flag_output(10, 20, 5, 2) != 47) return 6;
    if (r10_pinned_and_flag_output(0, 0, 0, 0) != 1) return 7;
    return 0;
}
"#;
    assert_eq!(compile_and_run("asm_11_gp_o0", src, &[]), 0);
    assert_eq!(
        compile_and_run("asm_11_gp_o2", src, &["-O2".to_string()]),
        0
    );
}
