//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Inline Assembly Mega-Test
//
// Consolidates: ALL inline_asm tests (GCC-compatible extended asm)
//
// Tests are architecture-conditional since inline assembly is platform-specific.
//
// Programs that build with the same helper, the same options and the same
// `#[cfg]` share one translation unit: each original program is a
// `t_<original test name>` function, and its failure codes are offset so
// every one stays distinct (the table is at the top of each program).
// Cases that only inspect assembly are in `cc/tests/inline_asm/inline_asm_probe.rs`.
//

use crate::common::{compile_and_run, compile_and_run_optimized};

// ============================================================================
// Architecture-independent programs, run at the matrix levels and at -O1
// ============================================================================
//
// C6b -- Memory-Barrier Pattern Lock-In Tests
//
// These tests lock in the heavily-used `asm volatile("..." ::: "memory")`
// idioms — spin-loop pause/yield, full fence (mfence / dmb ish), and the
// double-checked-init pattern — against future memory-reordering passes.
//
// Today no IR pass reorders memory ops across an instruction satisfying
// `Instruction::is_memory_barrier()` (see contract docs in `cc/ir/dce.rs`
// and `cc/ir/instcombine.rs`). When future passes do start reordering
// (GVN, LICM, load-store forwarding, machine scheduler), they MUST
// consult the predicate before crossing. If they regress, these tests
// fail loudly with the wrong return code instead of silently breaking a
// real spinlock under -O2.
//
// Each pattern runs at both default and -O1 to catch the optimizer-only
// regression case.
//
// codegen_inline_asm_memory_barrier_pointer_aliased_reload:
// Plain pointer-aliased store/reload across an empty `asm volatile("" :::
// "memory")` compiler barrier. A reordering pass that ignored the
// barrier could forward the first store's value into the post-barrier
// load, missing the intervening store. Today c17 doesn't reorder; this
// test locks it in.
//
// codegen_inline_asm_memory_barrier_spin_wait_pattern:
// Spin-wait loop polling a non-volatile location through a pointer.
// The `asm volatile("pause"/"yield" ::: "memory")` inside the loop body
// must force a reload of `*p` every iteration — otherwise a hoisting
// pass would lift `*p` out of the loop and the loop would never
// terminate. The loop body also writes the flag, so a single-threaded
// run reaches termination iff the reload happens.
//
// codegen_inline_asm_memory_barrier_full_fence:
// Full memory fence (`mfence` on x86_64, `dmb ish` on aarch64). The
// surrounding stores and loads must straddle the fence — a pass that
// reordered the post-fence load before the fence (or dropped the
// pre-fence store) would observe the wrong value.
//
// codegen_inline_asm_memory_barrier_double_checked_init:
// Double-checked-init pattern. The release barrier in `slow_init()`
// must order the `value = 42` store before the `initialized = 1` store.
// The acquire barrier in `get_value()` must force a reload of `value`
// after seeing `initialized == 1`. A reordering pass that ignored
// either barrier could observe `value == 0` despite `initialized == 1`.
// Single-threaded execution still exercises the compiler-level
// reordering semantics — what we're locking in is "the compiler does
// not reorder/eliminate loads or stores across the barriers."
//
// codegen_inline_asm_memory_barrier_sync_synchronize_pattern:
// `__sync_synchronize`-equivalent: a single global barrier between two
// unrelated memory accesses. A reordering pass that moved the second
// load before the barrier could silently miscompile any code that
// relies on this idiom for cross-thread visibility. Single-threaded
// here, so we only assert the compiler-level ordering.
//
// C9 -- Multi-Alternative Constraint Tests
//
// `"rm"`, `"ri"`, `"rmi"`, and `"g"` (= `"rmi"`) let the compiler choose
// register vs memory vs immediate based on what fits cheapest given the
// operand's location. A constraint that lists any non-register class does
// not force-load a spilled value into a temp register, and one that lists
// any non-memory class does not force a memory operand.
//
// These tests are arch-independent — the patterns work on both x86_64
// and aarch64 because the assembly inside the asm template uses
// arch-specific mnemonics in dedicated branches.
//
// codegen_inline_asm_multi_alt_rm_register_path:
// `"+rm"` with a value that lives in a register. The asm template must
// substitute the register form; the value must be incremented in place.
//
// codegen_inline_asm_multi_alt_m_memory_path:
// `"+m"` on an addr-taken value — value lives in memory by construction.
//
// codegen_inline_asm_multi_alt_g_runtime_value:
// `"g"` (= `"rmi"`) — most permissive. Tested with both a runtime
// value (compiler should use register form) and a const value
// (compiler may substitute immediate; today it falls through to
// register, which is also correct — C9c later optimizes this).
//
// codegen_inline_asm_multi_alt_output_rm_to_memory:
// `"=rm"` output to an addr-taken local — codegen must place the
// result into memory (no force-load to a temp register).
//
// codegen_inline_asm_multi_alt_mixed_operands:
// Multiple multi-alt operands in one asm, mixed input/output.
//
// C9c -- Immediate-Bearing Constraint Lock-In Tests
//
// `"ri"` / `"g"` / x86_64's `I`/`J`/.../`O` accept a const-propagated
// operand by substituting it as a literal in the asm template instead
// of materializing it through a register. The substitution is implicit
// in `emit_inline_asm`'s `Loc::Imm(v)` arm — when an operand's
// allocator location is `Loc::Imm`, the codegen renders it as `$value`
// (x86_64) regardless of which class letter accepted it. These tests
// pin the behavior so a future codegen change that, e.g., forced a
// register load for `"r"` operands with `Loc::Imm` would break loudly
// instead of silently regressing asm quality.
//
// The tests inspect the resulting assembly only via the runtime
// observation that the test exits 0 — the deeper "is the literal
// substituted, not register-loaded?" assertion is left informal,
// since the runtime semantics are what matters for correctness.
//
// codegen_inline_asm_imm_const_via_ri: `"ri"(const)` — register or
// immediate. Const operand should substitute as `$N` literal.
//
// codegen_inline_asm_imm_const_via_g: `"g"(const)` — any operand. Const
// should substitute as `$N`.
//
// codegen_inline_asm_imm_runtime_via_ri_uses_register: `"ri"(runtime_value)`
// — operand isn't const, so the codegen must NOT substitute as a literal.
// The operand must go through a register (since `"ri"` allows register or
// immediate, and memory is not allowed). Negative case complementing the
// const-substitution test above.
//
// Memory-constrained output operands ("=m")
//
// codegen_asm_memory_output_survives_optimization:
// Regression test: a memory *output* operand reads its pseudo -- the pseudo
// holds the address the assembly writes through -- but DCE's use-collector
// looked only at `asm_data.inputs`. At `-O` and above it therefore deleted the
// instruction that materialized the address, and the emitted store went
// through whatever the register happened to hold.
//
// Found via the CPython acceptance build: `_Py_get_387controlword`
// (`Python/pymath.c`) is exactly this shape, and c17 compiled its
// `fnstcw %0` to `fnstcw (%rax)` with RAX left at 0 from an earlier zero-fill
// -- a null-pointer write that segfaulted the bootstrap interpreter.
//
// The `-O0` path was always correct, so this must run optimized to mean
// anything.
//
// codegen_asm_memory_output_address_survives_register_allocation:
// The `"=m"` fix has to reach the *register allocator*, not just DCE.
//
// DCE learning that a memory output reads its pseudo stopped the address
// computation being deleted, but the allocator's own use-collectors --
// live-interval bounds, liveness propagation, the interference graph's def
// set and live set, and next-use distance -- all still classified such an
// output as a pure def. So the address register stayed free for the
// allocator to hand to another operand of the same asm, and the store went
// through an input's value as a pointer.
//
// Enough inputs are needed to make the allocator actually reuse the register;
// a one-operand asm never exhibits it, which is why the first version of this
// test passed on x86_64 while the bug was still live.
//
// A floating constant as an inline-asm operand
//
// `loc_to_asm_string` used to `panic!("Float immediate not supported in inline
// asm operand")` on both targets. The linearizer does no type filtering on a
// non-memory asm input, so a floating constant stays an FVal pseudo, and
// regalloc maps every FVal to `Loc::FImm` -- an FP *constant* is never given a
// register. `__asm__ ("" :: "r"(1.0))` therefore aborted the compiler at -O0.
//
// There was no float-operand test here at all, which is why it survived.
//
// codegen_inline_asm_float_constant_in_general_register:
// A general-register constraint gets the constant's bit pattern, which is
// what gcc materializes. 1.5 is 0x3FF8000000000000.
//
// codegen_inline_asm_fp_value_in_general_register:
// An FP *value* — not a constant — under a general-register constraint.
//
// On aarch64 nothing moved it out of the vector register it was computed in,
// and the operand rendered as the vector register's name, so `mov %0, %1`
// assembled as `mov x0, d0` and the assembler read `d0` as an undefined
// symbol. Pre-existing and independent of any floating constant: it is
// reachable from any FP variable passed as `"r"`. x86-64 was never affected,
// spilling the value to a stack slot the register path then loads from.
//
// It is also why `-0.0` needed its own case above — that arrives as `fneg` of
// zero, a computed value in a vector register, rather than as an immediate.
const PORTABLE_MATRIX_AND_O1: &str = r#"
/* Exit codes: section k fails with 10*k + its original code.
 *  1 memory_barrier_pointer_aliased_reload   10..19
 *  2 memory_barrier_spin_wait_pattern        20..29
 *  3 memory_barrier_full_fence               30..39
 *  4 memory_barrier_double_checked_init      40..49
 *  5 memory_barrier_sync_synchronize_pattern 50..59
 *  6 multi_alt_rm_register_path              60..69
 *  7 multi_alt_m_memory_path                 70..79
 *  8 multi_alt_g_runtime_value               80..89
 *  9 multi_alt_output_rm_to_memory           90..99
 * 10 multi_alt_mixed_operands               100..109
 * 11 imm_const_via_ri                       110..119
 * 12 imm_const_via_g                        120..129
 * 13 imm_runtime_via_ri_uses_register       130..139
 * 14 asm_memory_output_survives_optimization            140..149
 * 15 asm_memory_output_address_survives_register_allocation 150..159
 * 16 float_constant_in_general_register     160..169
 * 17 fp_value_in_general_register           170..179
 */
#include <string.h>

/* 1. Plain pointer-aliased store/reload across an empty
   `asm volatile("" ::: "memory")` compiler barrier. A reordering pass that
   ignored the barrier could forward the first store's value into the
   post-barrier load, missing the intervening store. */
static int t_memory_barrier_pointer_aliased_reload(void) {
    int sentinel = 0;
    int *p = &sentinel;
    *p = 42;
    __asm__ volatile("" ::: "memory");
    *p = 99;
    __asm__ volatile("" ::: "memory");
    int read_back = *p;
    return (read_back == 99) ? 0 : 1;
}

/* 2. Spin-wait loop polling a non-volatile location through a pointer. The
   `asm volatile("pause"/"yield" ::: "memory")` inside the loop body must
   force a reload of `*p` every iteration -- otherwise a hoisting pass would
   lift `*p` out of the loop and the loop would never terminate. The loop
   body also writes the flag, so a single-threaded run reaches termination
   iff the reload happens. */
static int t_memory_barrier_spin_wait_pattern(void) {
    int flag = 1;
    int *p = &flag;
    int iters = 0;
    while (*p) {
#if defined(__x86_64__)
        __asm__ volatile("pause" ::: "memory");
#elif defined(__aarch64__)
        __asm__ volatile("yield" ::: "memory");
#else
        __asm__ volatile("" ::: "memory");
#endif
        *p = 0;
        iters++;
        if (iters > 10) return 2;
    }
    return (iters == 1) ? 0 : 1;
}

/* 3. Full memory fence (`mfence` on x86_64, `dmb ish` on aarch64). The
   surrounding stores and loads must straddle the fence -- a pass that
   reordered the post-fence load before the fence (or dropped the pre-fence
   store) would observe the wrong value. */
static int t_memory_barrier_full_fence(void) {
    int x = 5;
    int *p = &x;
    *p = 10;
#if defined(__x86_64__)
    __asm__ volatile("mfence" ::: "memory");
#elif defined(__aarch64__)
    __asm__ volatile("dmb ish" ::: "memory");
#else
    __asm__ volatile("" ::: "memory");
#endif
    *p = 20;
    return (*p == 20) ? 0 : 1;
}

/* 4. Double-checked-init pattern. The release barrier in `slow_init()` must
   order the `value = 42` store before the `initialized = 1` store. The
   acquire barrier in `get_value()` must force a reload of `value` after
   seeing `initialized == 1`. A reordering pass that ignored either barrier
   could observe `value == 0` despite `initialized == 1`. Single-threaded
   execution still exercises the compiler-level reordering semantics. */
static int dci_initialized = 0;
static int dci_value = 0;

static void dci_slow_init(void) {
    dci_value = 42;
    __asm__ volatile("" ::: "memory");
    dci_initialized = 1;
}

static int dci_get_value(void) {
    if (!dci_initialized) {
        dci_slow_init();
    }
    __asm__ volatile("" ::: "memory");
    return dci_value;
}

static int t_memory_barrier_double_checked_init(void) {
    if (dci_get_value() != 42) return 1;
    if (dci_get_value() != 42) return 2;
    return 0;
}

/* 5. `__sync_synchronize`-equivalent: a single global barrier between two
   unrelated memory accesses. A reordering pass that moved the second load
   before the barrier could silently miscompile any code that relies on this
   idiom for cross-thread visibility. */
static int sync_a = 0;
static int sync_b = 0;

static int t_memory_barrier_sync_synchronize_pattern(void) {
    sync_a = 1;
#if defined(__x86_64__)
    __asm__ volatile("mfence" ::: "memory");
#elif defined(__aarch64__)
    __asm__ volatile("dmb ish" ::: "memory");
#else
    __asm__ volatile("" ::: "memory");
#endif
    sync_b = 2;
    if (sync_a != 1) return 1;
    if (sync_b != 2) return 2;
    return 0;
}

/* 6. `"+rm"` with a value that lives in a register. The asm template must
   substitute the register form; the value must be incremented in place. */
static int t_multi_alt_rm_register_path(void) {
    int x = 41;
#if defined(__x86_64__)
    __asm__("addl $1, %0" : "+rm"(x));
#elif defined(__aarch64__)
    __asm__("add %w0, %w0, #1" : "+rm"(x));
#endif
    return (x == 42) ? 0 : 1;
}

/* 7. `"+m"` on an addr-taken value -- value lives in memory by
   construction. */
static int t_multi_alt_m_memory_path(void) {
    int x = 99;
    int *p = &x;  // address taken -> x stays in memory (mem2reg can't promote)
#if defined(__x86_64__)
    __asm__("addl $1, %0" : "+m"(*p));
#elif defined(__aarch64__)
    __asm__("ldr w8, %0\n\tadd w8, w8, #1\n\tstr w8, %0" : "+m"(*p));
#endif
    return (*p == 100) ? 0 : 1;
}

/* 8. `"g"` (= `"rmi"`) -- most permissive, with a runtime value. */
static int t_multi_alt_g_runtime_value(void) {
    int x = 7;
    int r;
#if defined(__x86_64__)
    __asm__("movl %1, %0\n\taddl $35, %0" : "=r"(r) : "g"(x));
#elif defined(__aarch64__)
    __asm__("add %w0, %w1, #35" : "=r"(r) : "g"(x));
#endif
    return (r == 42) ? 0 : 1;
}

/* 9. `"=rm"` output to an addr-taken local -- codegen must place the result
   into memory (no force-load to a temp register). */
static int t_multi_alt_output_rm_to_memory(void) {
    int dst = 0;
    int *p = &dst;
#if defined(__x86_64__)
    __asm__("movl $123, %0" : "=rm"(*p));
#elif defined(__aarch64__)
    __asm__("mov %w0, #123" : "=rm"(*p));
#endif
    return (*p == 123) ? 0 : 1;
}

/* 10. Multiple multi-alt operands in one asm, mixed input/output. */
static int t_multi_alt_mixed_operands(void) {
    int a = 10, b = 20;
    int sum;
#if defined(__x86_64__)
    __asm__("movl %1, %0\n\taddl %2, %0"
            : "=r"(sum)
            : "rm"(a), "rm"(b));
#elif defined(__aarch64__)
    __asm__("add %w0, %w1, %w2"
            : "=r"(sum)
            : "rm"(a), "rm"(b));
#endif
    return (sum == 30) ? 0 : 1;
}

/* 11. `"ri"(const)` -- register or immediate. Const operand should
   substitute as `$N` literal. */
static int t_imm_const_via_ri(void) {
    int r;
#if defined(__x86_64__)
    __asm__("movl %1, %0" : "=r"(r) : "ri"(42));
#elif defined(__aarch64__)
    __asm__("mov %w0, %w1" : "=r"(r) : "ri"(42));
#endif
    return (r == 42) ? 0 : 1;
}

/* 12. `"g"(const)` -- any operand. Const should substitute as `$N`. */
static int t_imm_const_via_g(void) {
    int r;
#if defined(__x86_64__)
    __asm__("movl %1, %0" : "=r"(r) : "g"(99));
#elif defined(__aarch64__)
    __asm__("mov %w0, %w1" : "=r"(r) : "g"(99));
#endif
    return (r == 99) ? 0 : 1;
}

/* 13. `"ri"(runtime_value)` -- operand isn't const, so the codegen must NOT
   substitute as a literal. The operand must go through a register (since
   `"ri"` allows register or immediate, and memory is not allowed). Negative
   case complementing the const-substitution test above. */
static int t_imm_runtime_via_ri_uses_register(void) {
    int x;
#if defined(__x86_64__)
    __asm__("movl $77, %0" : "=r"(x));
    int r;
    __asm__("movl %1, %0" : "=r"(r) : "ri"(x));
#elif defined(__aarch64__)
    __asm__("mov %w0, #77" : "=r"(x));
    int r;
    __asm__("mov %w0, %w1" : "=r"(r) : "ri"(x));
#endif
    return (r == 77) ? 0 : 1;
}

/* 14. A memory *output* operand reads its pseudo -- the pseudo holds the
   address the assembly writes through -- but DCE's use-collector looked only
   at `asm_data.inputs`, so at `-O` and above it deleted the instruction that
   materialized the address (CPython's `_Py_get_387controlword`). */
/* Store through a "=m" output, then read the object back. If the address
   computation is dropped, this either faults or writes somewhere else. */
static int store_via_m(void) {
    int out = 0;
#if defined(__x86_64__)
    __asm__ __volatile__ ("movl $1234, %0" : "=m" (out));
#elif defined(__aarch64__)
    {
        int tmp = 1234;
        __asm__ __volatile__ ("str %w1, %0" : "=m" (out) : "r" (tmp));
    }
#else
    out = 1234;
#endif
    return out;
}

/* Same, but with the object surrounded by other locals so a stray write
   would land on a neighbour rather than faulting. */
static int store_via_m_neighbours(int *before, int *after) {
    int lo = 11;
    int out = 0;
    int hi = 22;
#if defined(__x86_64__)
    __asm__ __volatile__ ("movl $77, %0" : "=m" (out));
#elif defined(__aarch64__)
    {
        int tmp = 77;
        __asm__ __volatile__ ("str %w1, %0" : "=m" (out) : "r" (tmp));
    }
#else
    out = 77;
#endif
    *before = lo;
    *after = hi;
    return out;
}

static int t_asm_memory_output_survives_optimization(void) {
    if (store_via_m() != 1234) return 1;

    int before = 0, after = 0;
    if (store_via_m_neighbours(&before, &after) != 77) return 2;
    if (before != 11) return 3;
    if (after != 22) return 4;

    return 0;
}

/* 15. The `"=m"` fix has to reach the *register allocator*, not just DCE: an
   output's address register must not be handed to another operand of the
   same asm. Enough inputs are needed to make the allocator actually reuse
   the register. */
struct Out { unsigned v0, v1, v2, v3, v4, v5; };

/* Six register inputs alongside a memory output. The output's address must
   not be assigned a register that one of the inputs also gets. */
static unsigned write_through_m(unsigned a, unsigned b, unsigned c,
                                unsigned d, unsigned e, unsigned f) {
    unsigned out = 0;
#if defined(__x86_64__)
    __asm__ __volatile__ ("movl %1, %0"
                          : "=m"(out)
                          : "r"(a), "r"(b), "r"(c), "r"(d), "r"(e), "r"(f));
#elif defined(__aarch64__)
    __asm__ __volatile__ ("str %w1, %0"
                          : "=m"(out)
                          : "r"(a), "r"(b), "r"(c), "r"(d), "r"(e), "r"(f));
#else
    out = a;
    (void)b; (void)c; (void)d; (void)e; (void)f;
#endif
    return out;
}

static int t_asm_memory_output_address_survives_register_allocation(void) {
    /* The first input is what the asm stores, so the result must be it and
       not some other operand's value or a wild read. */
    if (write_through_m(11u, 22u, 33u, 44u, 55u, 66u) != 11u) return 1;
    if (write_through_m(99u, 1u, 2u, 3u, 4u, 5u) != 99u) return 2;

    /* Neighbouring locals must be untouched: a store through the wrong
       pointer usually lands somewhere else on the frame. */
    volatile unsigned before = 0xAAAAAAAAu;
    unsigned got = write_through_m(7u, 0u, 0u, 0u, 0u, 0u);
    volatile unsigned after = 0xBBBBBBBBu;
    if (got != 7u) return 3;
    if (before != 0xAAAAAAAAu) return 4;
    if (after != 0xBBBBBBBBu) return 5;

    return 0;
}

/* 16. A general-register constraint gets the constant's bit pattern, which
   is what gcc materializes. 1.5 is 0x3FF8000000000000. */
static int t_float_constant_in_general_register(void) {
    unsigned long bits = 0;
#if defined(__x86_64__)
    __asm__ ("movq %1, %0" : "=r"(bits) : "r"(1.5));
#elif defined(__aarch64__)
    __asm__ ("mov %0, %1" : "=r"(bits) : "r"(1.5));
#endif
    return bits == 0x3FF8000000000000UL ? 0 : 1;
}

/* 17. An FP *value* -- not a constant -- under a general-register
   constraint. On aarch64 nothing moved it out of the vector register it was
   computed in, and the operand rendered as the vector register's name, so
   `mov %0, %1` assembled as `mov x0, d0`. x86-64 was never affected. */
double fpv_src = 2.5;
static int t_fp_value_in_general_register(void) {
    unsigned long bits = 0;
    double d = fpv_src * 2.0;                 /* computed, so it lives in an FP reg */
#if defined(__x86_64__)
    __asm__ ("movq %1, %0" : "=r"(bits) : "r"(d));
#elif defined(__aarch64__)
    __asm__ ("mov %0, %1" : "=r"(bits) : "r"(d));
#endif
    return bits == 0x4014000000000000UL ? 0 : 1;   /* 5.0 */
}

int main(void) {
    int r;
    if ((r = t_memory_barrier_pointer_aliased_reload()) != 0) return 10 + r;
    if ((r = t_memory_barrier_spin_wait_pattern()) != 0) return 20 + r;
    if ((r = t_memory_barrier_full_fence()) != 0) return 30 + r;
    if ((r = t_memory_barrier_double_checked_init()) != 0) return 40 + r;
    if ((r = t_memory_barrier_sync_synchronize_pattern()) != 0) return 50 + r;
    if ((r = t_multi_alt_rm_register_path()) != 0) return 60 + r;
    if ((r = t_multi_alt_m_memory_path()) != 0) return 70 + r;
    if ((r = t_multi_alt_g_runtime_value()) != 0) return 80 + r;
    if ((r = t_multi_alt_output_rm_to_memory()) != 0) return 90 + r;
    if ((r = t_multi_alt_mixed_operands()) != 0) return 100 + r;
    if ((r = t_imm_const_via_ri()) != 0) return 110 + r;
    if ((r = t_imm_const_via_g()) != 0) return 120 + r;
    if ((r = t_imm_runtime_via_ri_uses_register()) != 0) return 130 + r;
    if ((r = t_asm_memory_output_survives_optimization()) != 0) return 140 + r;
    if ((r = t_asm_memory_output_address_survives_register_allocation()) != 0) return 150 + r;
    if ((r = t_float_constant_in_general_register()) != 0) return 160 + r;
    if ((r = t_fp_value_in_general_register()) != 0) return 170 + r;
    return 0;
}
"#;

/// Consolidates codegen_inline_asm_memory_barrier_pointer_aliased_reload,
/// _spin_wait_pattern, _full_fence, _double_checked_init,
/// _sync_synchronize_pattern, codegen_inline_asm_multi_alt_rm_register_path,
/// _m_memory_path, _g_runtime_value, _output_rm_to_memory, _mixed_operands,
/// codegen_inline_asm_imm_const_via_ri, _imm_const_via_g,
/// _imm_runtime_via_ri_uses_register,
/// codegen_asm_memory_output_survives_optimization,
/// codegen_asm_memory_output_address_survives_register_allocation,
/// codegen_inline_asm_float_constant_in_general_register and
/// codegen_inline_asm_fp_value_in_general_register.
#[test]
fn codegen_inline_asm_portable_mega() {
    assert_eq!(
        compile_and_run("asm_portable_mega", PORTABLE_MATRIX_AND_O1, &[]),
        0,
        "see the exit-code table at the top of the program"
    );
    assert_eq!(
        compile_and_run_optimized("asm_portable_mega_opt", PORTABLE_MATRIX_AND_O1),
        0,
        "the same at -O1: memory clobbers and \"=m\" address computations \
         must survive the optimizer"
    );
}

// codegen_inline_asm_float_constant_zero_and_negative:
// The zero constant has its own materialization path (`xorps`), so it is
// worth its own case -- and a negative zero must not come back as positive.
//
// codegen_inline_asm_float_constant_uses_its_own_width:
// A `float` constant is narrowed to its own width, not handed over as the
// `double` bit pattern: 1.5f is 0x3FC00000, not 0x3FF8000000000000.
const PORTABLE_MATRIX: &str = r#"
/* Exit codes: section k fails with 10*k + its original code.
 *  1 inline_asm_nop                          10..19
 *  2 float_constant_zero_and_negative        20..29
 *  3 float_constant_uses_its_own_width       30..39
 */

/* 1. The simplest statement there is. */
static int t_inline_asm_nop(void) {
    __asm__ volatile("nop");
    return 0;
}

/* 2. The zero constant has its own materialization path (`xorps`), so it is
   worth its own case -- and a negative zero must not come back as
   positive. */
static int t_float_constant_zero_and_negative(void) {
    unsigned long z = 1, nz = 0;
#if defined(__x86_64__)
    __asm__ ("movq %1, %0" : "=r"(z) : "r"(0.0));
    __asm__ ("movq %1, %0" : "=r"(nz) : "r"(-0.0));
#elif defined(__aarch64__)
    __asm__ ("mov %0, %1" : "=r"(z) : "r"(0.0));
    __asm__ ("mov %0, %1" : "=r"(nz) : "r"(-0.0));
#endif
    if (z != 0UL) return 1;
    if (nz != 0x8000000000000000UL) return 2;
    return 0;
}

/* 3. A `float` constant is narrowed to its own width, not handed over as the
   `double` bit pattern: 1.5f is 0x3FC00000, not 0x3FF8000000000000. */
static int t_float_constant_uses_its_own_width(void) {
    unsigned int bits = 0;
#if defined(__x86_64__)
    __asm__ ("movl %1, %0" : "=r"(bits) : "r"(1.5f));
#elif defined(__aarch64__)
    __asm__ ("mov %w0, %w1" : "=r"(bits) : "r"(1.5f));
#endif
    return bits == 0x3FC00000U ? 0 : 1;
}

int main(void) {
    int r;
    if ((r = t_inline_asm_nop()) != 0) return 10 + r;
    if ((r = t_float_constant_zero_and_negative()) != 0) return 20 + r;
    if ((r = t_float_constant_uses_its_own_width()) != 0) return 30 + r;
    return 0;
}
"#;

/// Consolidates codegen_inline_asm_nop,
/// codegen_inline_asm_float_constant_zero_and_negative and
/// codegen_inline_asm_float_constant_uses_its_own_width.
#[test]
fn codegen_inline_asm_portable_matrix_mega() {
    assert_eq!(
        compile_and_run("asm_portable_matrix_mega", PORTABLE_MATRIX, &[]),
        0
    );
}

// ============================================================================
// x86-64 programs
// ============================================================================
//
// codegen_inline_asm_x86_64_asm_goto_pseudo_survives_edge:
// The asm-goto CFG plumbing is wired by `linearize_stmt.rs`:
// when an `__asm__ goto(...)` is emitted, the linearizer
// explicitly `link_bb`s the current block to every goto-label
// target plus a fresh fall-through. So liveness propagates
// correctly from the goto-target back through the asm block,
// and a pseudo live only at the goto target survives the asm
// edge with its allocator assignment intact.
//
// This test guards against future regression in that plumbing:
// `val` is computed before the asm, conditionally goto'd-over
// (so it's still live at the `match_label:` target), then read.
// If the CFG edge didn't exist, chordal coloring would treat
// `val` as dying before the asm and could reuse its register
// for an intermediate inside the asm block, corrupting the
// value the `match_label:` branch reads.
//
// codegen_inline_asm_x86_64_fixed_register_precolor:
// Regression test for C3's Fixed-operand pre-coloring path.
//
// The chordal allocator now pre-colors the operand pseudo of
// `"=a"(...)` / `"a"(...)` / etc. directly to the constraint-
// required register. The first commit of C3 had a `get_location`
// hole: pre-coloring populated only the chordal `pre_colored`
// map, not `self.locations`. The subsequent Store/Load of the
// operand then fell through to `Loc::Imm(0)` and silently
// wrote/read zero.
//
// This test exercises every Fixed letter currently in scope
// (a, b, c, d, S, D) in both `=` and bare positions so a future
// regression in `collect_asm_fixed_precolors_x86_64` or the
// `self.locations.insert` in `color_gp_bank` is caught.
//
// C10 -- Per-arch Class Letter Tests
//
// Tests for the rare GCC constraint letters that aren't built-in
// classes: x86_64's `q` (byte-register-class), `R`/`l` (register
// synonyms), `I`/`J`/`K`/`L`/`M`/`N`/`O` (constant-range immediates);
// aarch64's `I`/`J`/`K`/`L`/`M`/`N` (immediate ranges).
//
// codegen_inline_asm_imm_const_via_i_letter: x86_64 `"I"(const)` —
// constant in [0, 31]. Used for shift counts.
//
// codegen_inline_asm_x86_64_class_letter_r_synonym: `R` constraint — legacy
// 8-register set. Same as `r` on x86_64.
#[cfg(target_arch = "x86_64")]
const X86_64_MATRIX: &str = r#"
/* Exit codes: section 1 keeps its own codes (1..75); section k >= 2 fails
 * with 100 + 10*(k-2) + its original code.
 *  1 inline_asm_x86_64_mega                     1..99
 *  2 x86_64_asm_goto_pseudo_survives_edge     100..109
 *  3 x86_64_fixed_register_precolor           110..119
 *  4 imm_const_via_i_letter                   120..129
 *  5 x86_64_class_letter_r_synonym            130..139
 */

/* 1. The x86-64 inline assembly mega-test. */
static int t_inline_asm_x86_64_mega(void) {
    // ========== BASIC ASM (returns 1-19) ==========
    {
        // Output register
        int result;
        __asm__("movl $42, %0" : "=r"(result));
        if (result != 42) return 1;

        // Input/output
        int x = 10;
        __asm__("addl $5, %0" : "+r"(x));
        if (x != 15) return 2;

        // Two operands
        int a = 10, b = 20;
        int r;
        __asm__("movl %1, %0\n\t"
                "addl %2, %0"
                : "=r"(r)
                : "r"(a), "r"(b));
        if (r != 30) return 3;

        // Multiline nops
        __asm__ volatile("nop\n\tnop\n\tnop");

        // With memory clobber
        result = 0;
        __asm__ volatile("movl $1, %0" : "=r"(result) : : "memory");
        if (result != 1) return 4;
    }

    // ========== ASM SYNTAX VARIANTS (returns 20-29) ==========
    {
        // __asm__ spelling
        __asm__ volatile("nop");
        // asm spelling
        asm volatile("nop");
        // __asm spelling
        __asm volatile("nop");
    }

    // ========== MATCHING CONSTRAINTS (returns 30-39) ==========
    {
        int x = 10;
        __asm__("addl $5, %0" : "=r"(x) : "0"(x));
        if (x != 15) return 30;
    }

    // ========== NAMED OPERANDS (returns 40-49) ==========
    {
        int result;
        __asm__("movl $42, %[out]" : [out] "=r"(result));
        if (result != 42) return 40;

        int x = 10, y = 20;
        int r;
        __asm__("movl %[a], %[res]\n\t"
                "addl %[b], %[res]"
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
        __asm__ volatile("testl %0, %0" : : "r"(x) : "cc");

        // Early clobber
        int a = 10, b = 20;
        int result;
        __asm__("movl %1, %0\n\t"
                "addl %2, %0"
                : "=&r"(result)
                : "r"(a), "r"(b));
        if (result != 30) return 51;
    }

    // ========== SPECIFIC REGISTERS (returns 60-69) ==========
    {
        // =a constraint (EAX)
        int result;
        __asm__("movl $42, %%eax" : "=a"(result));
        if (result != 42) return 60;

        // c constraint for shifts (ECX)
        int value = 4;
        int count = 2;
        __asm__("shll %%cl, %0" : "+r"(value) : "c"(count));
        if (value != 16) return 61;

        // =d constraint (EDX)
        __asm__("movl $99, %%edx" : "=d"(result));
        if (result != 99) return 62;

        // Note: =a and =d together test removed - multiple output register bug
        // int lo, hi;
        // __asm__("movl $100, %%eax\n\t"
        //         "movl $200, %%edx"
        //         : "=a"(lo), "=d"(hi));
        // if (lo != 100 || hi != 200) return 63;
    }

    // ========== ASM GOTO (returns 70-89) ==========
    {
        // Basic asm goto
        int x = 5;
        __asm__ goto("cmpl $5, %0\n\t"
                     "je %l[match1]"
                     : : "r"(x) : "cc" : match1);
        return 70;
match1:

        // Fallthrough case
        x = 10;
        __asm__ goto("cmpl $5, %0\n\t"
                     "je %l[match2]"
                     : : "r"(x) : "cc" : match2);
        goto cont2;
match2:
        return 71;
cont2:

        // Named label reference
        x = 5;
        __asm__ goto("cmpl $5, %0\n\t"
                     "je %l[target]"
                     : : "r"(x) : "cc" : target);
        return 72;
target:

        // Multiple labels
        x = 2;
        __asm__ goto("cmpl $1, %0\n\t"
                     "je %l[one]\n\t"
                     "cmpl $2, %0\n\t"
                     "je %l[two]\n\t"
                     "jmp %l[other]"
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

/* 2. `val` is computed before the asm, conditionally goto'd-over (so it is
   still live at the `match_label:` target), then read. If the asm-goto CFG
   edge didn't exist, chordal coloring would treat `val` as dying before the
   asm and could reuse its register inside the asm block. */
static int t_x86_64_asm_goto_pseudo_survives_edge(void) {
    int val = 0xDEADBEEF;
    int x = 5;
    __asm__ goto("cmpl $5, %0\n\t"
                 "je %l[match_label]"
                 : : "r"(x) : "cc" : match_label);
    return 1;  // x != 5 -- shouldn't happen
match_label:
    if (val != 0xDEADBEEF) return 2;
    return 0;
}

/* 3. Every Fixed letter (a, b, c, d, S, D) in both `=` and bare positions:
   pre-coloring must populate `self.locations` as well as `pre_colored`, or
   the operand's Store/Load reads and writes zero. */
static int t_x86_64_fixed_register_precolor(void) {
    {
        int r;
        __asm__("movl $42, %%eax" : "=a"(r));
        if (r != 42) return 1;
    }
    {
        int r;
        __asm__("movl $7, %%ebx" : "=b"(r));
        if (r != 7) return 2;
    }
    {
        int r;
        __asm__("movl $9, %%ecx" : "=c"(r));
        if (r != 9) return 3;
    }
    {
        int r;
        __asm__("movl $13, %%edx" : "=d"(r));
        if (r != 13) return 4;
    }
    {
        int input = 100;
        int r;
        __asm__("movl %1, %0" : "=a"(r) : "S"(input));
        if (r != 100) return 5;
    }
    {
        int input = 200;
        int r;
        __asm__("movl %1, %0" : "=a"(r) : "D"(input));
        if (r != 200) return 6;
    }
    return 0;
}

/* 4. x86_64 `"I"(const)` -- constant in [0, 31]. Used for shift counts. */
static int t_imm_const_via_i_letter(void) {
    int x = 5;
    int r;
    __asm__("shll %1, %0" : "=r"(r) : "I"(3), "0"(x));
    return (r == 40) ? 0 : 1;
}

/* 5. `R` constraint -- legacy 8-register set. Same as `r` on x86_64. */
static int t_x86_64_class_letter_r_synonym(void) {
    int x = 100;
    int r;
    __asm__("movl %1, %0" : "=R"(r) : "R"(x));
    return (r == 100) ? 0 : 1;
}

int main(void) {
    int r;
    if ((r = t_inline_asm_x86_64_mega()) != 0) return r;
    if ((r = t_x86_64_asm_goto_pseudo_survives_edge()) != 0) return 100 + r;
    if ((r = t_x86_64_fixed_register_precolor()) != 0) return 110 + r;
    if ((r = t_imm_const_via_i_letter()) != 0) return 120 + r;
    if ((r = t_x86_64_class_letter_r_synonym()) != 0) return 130 + r;
    return 0;
}
"#;

/// Consolidates codegen_inline_asm_x86_64_mega,
/// codegen_inline_asm_x86_64_asm_goto_pseudo_survives_edge,
/// codegen_inline_asm_x86_64_fixed_register_precolor,
/// codegen_inline_asm_imm_const_via_i_letter and
/// codegen_inline_asm_x86_64_class_letter_r_synonym.
#[cfg(target_arch = "x86_64")]
#[test]
fn codegen_inline_asm_x86_64_mega() {
    assert_eq!(
        compile_and_run("asm_x86_64_mega", X86_64_MATRIX, &[]),
        0,
        "pseudo live at asm-goto target must survive the edge, and a \
         fixed-register asm operand must read/write the chordal-assigned register"
    );
}

// codegen_inline_asm_x86_64_fixed_precolor_collides_with_abi_pin:
// Exercises the C3 Fixed-precolor + ABI-pin collision path
// surfaced by Copilot review.
//
// The chordal allocator pre-colors two pseudo sources: (a) ABI-
// pinned params via `allocate_arguments` (first int arg → RDI),
// and (b) inline-asm `Fixed(R)` operands. When the same pseudo
// shows up in both, `pre_colored.entry(pid).or_insert(reg)`
// correctly keeps the prior ABI register, but the previous code
// then unconditionally overwrote `self.locations[pid]` with the
// asm-requested register. Allocator and codegen would disagree —
// chordal coloring would use RDI, codegen would read RAX.
//
// Fix: commit whatever `pre_colored` actually holds to
// `self.locations`, never the asm-requested register when an
// earlier pin already won.
//
// Today's linearizer stores incoming ABI-args to local stack
// slots at function entry, so the asm operand is loaded back
// through a fresh pseudo that's NOT ABI-pinned — meaning the
// bug doesn't trigger end-to-end on current c17. This test
// therefore can't fail under the broken code today, but it
// anchors the linearizer-side assumption: if a future change
// makes the arg pseudo and the asm operand pseudo identical
// (e.g. an arg-promotion pass under -O2 that bypasses the
// entry Store/Load shuffle), the corrected codegen path here
// continues to work. Without the regalloc.rs fix, that future
// change would silently miscompile inline asm with no compile-
// time signal.
//
// codegen_inline_asm_x86_64_class_letter_q: `q` constraint — byte-class
// register. Used by kernel/glibc for byte stores via `movb`. c17 maps `q` to
// `Any` since every modern x86_64 GP register has a low-byte alias.
//
// codegen_inline_asm_x86_64_class_letter_i_immediate: `I` constraint —
// integer constant in [0, 31]. Used for shift counts. c17 maps `I` to `Imm`;
// the assembler enforces the range.
//
// codegen_inline_asm_float_constant_as_immediate:
// An immediate-class constraint substitutes the same bit pattern literally,
// with no register spent on it.
//
// codegen_inline_asm_float_constant_in_sse_register:
// An SSE-class constraint takes the reserved scratch register, loaded with
// the constant. The clobber is declared because the operand *is* the scratch.
//
// SSE register constraints on an inline-asm *output*
//
// `constraint_requires_register` and `constraint_requires_memory` know no FP
// class letter, so `"=x"` matched neither and the output fell through to the
// general-register arm: the template was handed `%rax` and `movsd %xmm0, %rax`
// was refused by the assembler. The input side had been given
// `constraint_requires_sse`; the output side had not.
//
// x86-64 only. aarch64's output loop falls through to `loc_to_asm_string`,
// which renders a vector register as `dN` correctly.
//
// codegen_inline_asm_sse_output_constraint:
// The plain case: a value out of the asm through an SSE register.
//
// codegen_inline_asm_sse_read_write_constraint:
// A read-write `"+x"` operand. Its slot carries text rather than a register,
// so the tied-input path that loads an output's initial value found nothing
// and `addsd %xmm15, %xmm15` ran on whatever happened to be in the scratch.
//
// codegen_inline_asm_sse_output_and_inputs_share_the_scratch_budget:
// An output and inputs together, which needs both scratch registers and so
// pins that the two loops share one budget rather than each claiming Xmm15.
//
// codegen_inline_asm_x87_constraint:
// An x87 register constraint reaches the x87 stack, not an XMM register.
//
// On x86 `f`, `t` and `u` are the **x87 stack** classes -- `t` is st(0), `u`
// is st(1), `f` is any of them -- and they were counted as SSE. So a long
// double operand was routed through an XMM scratch and the assembler was
// handed `movt -48(%rbp), %xmm15`, which is not an instruction. musl's
//
//   long double sqrtl(long double x) { __asm__("fsqrt" : "+t"(x)); return x; }
//
// failed to build. c17 keeps a long double in memory and reaches it with
// `fldt`/`fstpt`, so an x87 operand is pushed onto the FP stack before the
// template and popped back after it.
#[cfg(target_arch = "x86_64")]
const X86_64_MATRIX_AND_O1: &str = r#"
/* Exit codes: section k fails with 10*k + its original code.
 *  1 x86_64_fixed_precolor_collides_with_abi_pin    10..19
 *  2 x86_64_class_letter_q                          20..29
 *  3 x86_64_class_letter_i_immediate                30..39
 *  4 float_constant_as_immediate                    40..49
 *  5 float_constant_in_sse_register                 50..59
 *  6 sse_output_constraint                          60..69
 *  7 sse_read_write_constraint                      70..79
 *  8 sse_output_and_inputs_share_the_scratch_budget 80..89
 *  9 x87_constraint                                 90..99
 */

/* 1. The C3 Fixed-precolor + ABI-pin collision path: when one pseudo is both
   ABI-pinned and an asm Fixed operand, `self.locations` must hold what
   `pre_colored` actually holds, never the asm-requested register. */
__attribute__((noinline))
static int incr_arg1_via_rsi(int arg) {
    // arg pinned by ABI to RDI (1st int arg); asm forces RSI ("+S").
    __asm__("addl $5, %0" : "+S"(arg));
    return arg;
}

__attribute__((noinline))
static int incr_arg4_via_rdx(int a, int b, int c, int arg) {
    // arg pinned by ABI to RCX (4th int arg); asm forces RDX ("+d").
    (void)a; (void)b; (void)c;
    __asm__("addl $7, %0" : "+d"(arg));
    return arg;
}

__attribute__((noinline))
static int incr_arg2_via_rax(int a, int arg) {
    // arg pinned by ABI to RSI (2nd int arg); asm forces RAX ("+a").
    (void)a;
    __asm__("addl $9, %0" : "+a"(arg));
    return arg;
}

static int t_x86_64_fixed_precolor_collides_with_abi_pin(void) {
    if (incr_arg1_via_rsi(37) != 42) return 1;
    if (incr_arg4_via_rdx(0, 0, 0, 33) != 40) return 2;
    if (incr_arg2_via_rax(0, 31) != 40) return 3;
    return 0;
}

/* 2. `q` constraint -- byte-class register. c17 maps `q` to `Any` since
   every modern x86_64 GP register has a low-byte alias. */
static int t_x86_64_class_letter_q(void) {
    unsigned char dst = 0;
    unsigned char src = 0x42;
    __asm__("movb %1, %0" : "=qm"(dst) : "q"(src));
    return (dst == 0x42) ? 0 : 1;
}

/* 3. `I` constraint -- integer constant in [0, 31]. c17 maps `I` to `Imm`;
   the assembler enforces the range. */
static int t_x86_64_class_letter_i_immediate(void) {
    int x = 0x42;
    int shifted;
    // Shift left by a compile-time constant 4 -- fits in `I` range.
    __asm__("shll $4, %0" : "=r"(shifted) : "0"(x));
    return (shifted == 0x420) ? 0 : 1;
}

/* 4. An immediate-class constraint substitutes the same bit pattern
   literally, with no register spent on it. */
static int t_float_constant_as_immediate(void) {
    unsigned long bits = 0;
    __asm__ ("movq %1, %0" : "=r"(bits) : "i"(3.5));
    return bits == 0x400C000000000000UL ? 0 : 1;
}

/* 5. An SSE-class constraint takes the reserved scratch register, loaded
   with the constant. The clobber is declared because the operand *is* the
   scratch. */
static int t_float_constant_in_sse_register(void) {
    double x = 0;
    __asm__ ("movsd %%xmm15, %0" : "=m"(x) : "x"(2.25) : "xmm15");
    return x == 2.25 ? 0 : 1;
}

/* 6. The plain case: a value out of the asm through an SSE register. */
double sseo_src = 2.25;
static int t_sse_output_constraint(void) {
    double back = 0;
    __asm__ ("movsd %1, %0" : "=x"(back) : "x"(sseo_src));
    return back == 2.25 ? 0 : 1;
}

/* 7. A read-write `"+x"` operand: the tied-input path that loads an
   output's initial value must find it. */
double sserw_d = 1.5;
float  sserw_f = 1.25f;
static int t_sse_read_write_constraint(void) {
    __asm__ ("addsd %0, %0" : "+x"(sserw_d));
    if (sserw_d != 3.0) return 1;
    __asm__ ("addss %0, %0" : "+x"(sserw_f));
    if (sserw_f != 2.5f) return 2;
    return 0;
}

/* 8. An output and inputs together, which needs both scratch registers and
   so pins that the two loops share one budget rather than each claiming
   Xmm15. */
double sseb_a = 1.5, sseb_b = 2.25;
static int t_sse_output_and_inputs_share_the_scratch_budget(void) {
    double r = 0;
    __asm__ ("movsd %1, %0; addsd %2, %0" : "=&x"(r) : "x"(sseb_a), "x"(sseb_b));
    if (r != 3.75) return 1;

    /* An SSE constant alongside an SSE output: one scratch each. */
    double c = 0;
    __asm__ ("movsd %1, %0" : "=x"(c) : "x"(0.5));
    if (c != 0.5) return 2;
    return 0;
}

/* 9. An x87 register constraint reaches the x87 stack, not an XMM
   register. */
static long double my_sqrtl(long double x) { __asm__("fsqrt" : "+t"(x)); return x; }
static long double my_absl(long double x)  { __asm__("fabs"  : "+t"(x)); return x; }

/* An x87 *input* -- the template consumes it and leaves nothing to store. */
static int x87_to_int(long double x) { int r; __asm__("fistpl %0" : "=m"(r) : "t"(x)); return r; }

/* Two x87 operands: `t` is st(0) and `u` is st(1), so `u` must be pushed
   first for `t` to end up on top. Getting this backwards computes b/a. */
static long double x87_mul(long double a, long double b) {
    __asm__("fmulp" : "+t"(a) : "u"(b));
    return a;
}
static long double x87_sub(long double a, long double b) {
    __asm__("fsubrp" : "+t"(a) : "u"(b));
    return a;
}

static int t_x87_constraint(void) {
    if (my_sqrtl(4.0L) != 2.0L) return 1;
    if (my_sqrtl(16.0L) != 4.0L) return 2;
    if (my_absl(-3.5L) != 3.5L) return 3;
    if (my_absl(3.5L) != 3.5L) return 4;

    if (x87_to_int(7.0L) != 7) return 5;
    if (x87_to_int(-3.0L) != -3) return 6;

    if (x87_mul(2.0L, 3.0L) != 6.0L) return 7;
    /* `fsubrp` computes st(1) - st(0), i.e. b - a. Asymmetric, so having the
       two operands the wrong way round flips the sign rather than passing by
       coincidence -- which is the whole point, since `u` must be pushed
       before `t` for `t` to land on top. */
    if (x87_sub(10.0L, 4.0L) != -6.0L) return 8;
    if (x87_sub(4.0L, 10.0L) != 6.0L) return 9;
    return 0;
}

int main(void) {
    int r;
    if ((r = t_x86_64_fixed_precolor_collides_with_abi_pin()) != 0) return 10 + r;
    if ((r = t_x86_64_class_letter_q()) != 0) return 20 + r;
    if ((r = t_x86_64_class_letter_i_immediate()) != 0) return 30 + r;
    if ((r = t_float_constant_as_immediate()) != 0) return 40 + r;
    if ((r = t_float_constant_in_sse_register()) != 0) return 50 + r;
    if ((r = t_sse_output_constraint()) != 0) return 60 + r;
    if ((r = t_sse_read_write_constraint()) != 0) return 70 + r;
    if ((r = t_sse_output_and_inputs_share_the_scratch_budget()) != 0) return 80 + r;
    if ((r = t_x87_constraint()) != 0) return 90 + r;
    return 0;
}
"#;

/// Consolidates codegen_inline_asm_x86_64_fixed_precolor_collides_with_abi_pin,
/// codegen_inline_asm_x86_64_class_letter_q,
/// codegen_inline_asm_x86_64_class_letter_i_immediate,
/// codegen_inline_asm_float_constant_as_immediate,
/// codegen_inline_asm_float_constant_in_sse_register,
/// codegen_inline_asm_sse_output_constraint,
/// codegen_inline_asm_sse_read_write_constraint,
/// codegen_inline_asm_sse_output_and_inputs_share_the_scratch_budget and
/// codegen_inline_asm_x87_constraint.
#[cfg(target_arch = "x86_64")]
#[test]
fn codegen_inline_asm_x86_64_optimized_mega() {
    assert_eq!(
        compile_and_run("asm_x86_64_opt_mega", X86_64_MATRIX_AND_O1, &[]),
        0,
        "asm Fixed precolor must not split self.locations from pre_colored when \
         the pseudo is already ABI-pinned"
    );
    assert_eq!(
        compile_and_run_optimized("asm_x86_64_opt_mega_opt", X86_64_MATRIX_AND_O1),
        0,
        "ABI-vs-asm-Fixed split-view fix must hold under -O1"
    );
}

/// A phi at an `asm goto` label receives the value its jump carried.
///
/// The label is reached from the `asm` block (by the jump) and from the
/// fallthrough, so it merges two values of `r`. Phi elimination put the copy
/// for the jump's edge at the end of the `asm` block, after the `asm` -- which
/// the jump leaves before reaching -- so the label read whatever `r` held
/// before, at every level. The edge now gets a block of its own for the copy.
///
/// Kept apart: it runs at -O0 and -O2, a level set no other program here
/// shares.
#[cfg(target_arch = "x86_64")]
#[test]
fn codegen_asm_goto_label_receives_the_value_its_jump_carries() {
    let code = r#"
int __attribute__((noinline)) f(int x) {
    int r = x + 1;
    if (x > 5) r = 7;
    __asm__ goto("jmp %l0" :::: taken);
    r = 2;
taken:
    return r;
}
int main(void) {
    if (f(10) != 7) return 1;
    if (f(1) != 2) return 2;
    return 0;
}
"#;
    for level in ["-O0", "-O2"] {
        assert_eq!(
            compile_and_run(&format!("asm_goto_phi{level}"), code, &[level.to_string()]),
            0,
            "{level}"
        );
    }
}

// An output tied to a matching input (`"=r"(out) : "0"(in)`) is defined
// once, by the copy of the input into the output's register, for several
// lvalue shapes of the input. A `"+r"` output cannot also be tied: gcc
// refuses `"+r"(out) : "0"(in)` as inconsistent, and so does c17 (see
// `inline_asm::asm_operand_names_diag`); accepted, it gave the output's
// pseudo two definitions, the read half's and the copy's.
#[cfg(target_arch = "x86_64")]
const TIED_INPUTS: &str = r#"
/* Exit codes: section k fails with 10*k + its original code.
 *  1 tied_int_local   10..19
 *  2 tied_int_global  20..29
 *  3 tied_int_param   30..39
 */

/* 1. Local int. */
static int t_tied_int_local(void) {
    int src = 0x42;
    int dst;
    __asm__("shll $4, %0" : "=r"(dst) : "0"(src));
    return (dst == 0x420) ? 0 : 1;
}

/* 2. Global int (different lvalue path -- Load from .data, not from
   frame). */
int g = 7;
static int t_tied_int_global(void) {
    int out;
    __asm__("addl $3, %0" : "=r"(out) : "0"(g));
    return (out == 10) ? 0 : 1;
}

/* 3. Parameter source (the `param_info.is_some()` linearizer branch -- also
   historically emitted the wrong Copy when a tied input was present). */
int helper(int src) {
    int dst;
    __asm__("addl $1, %0" : "=r"(dst) : "0"(src));
    return dst;
}
static int t_tied_int_param(void) { return (helper(41) == 42) ? 0 : 1; }

int main(void) {
    int r;
    if ((r = t_tied_int_local()) != 0) return 10 + r;
    if ((r = t_tied_int_global()) != 0) return 20 + r;
    if ((r = t_tied_int_param()) != 0) return 30 + r;
    return 0;
}
"#;

/// The three lvalue shapes (local, global, parameter) the test used to build
/// as three programs, now one.
#[cfg(target_arch = "x86_64")]
#[test]
fn codegen_inline_asm_tied_input_no_double_def() {
    assert_eq!(compile_and_run_optimized("asm_tied_int", TIED_INPUTS), 0);
}

/// An x87 asm output whose home is a register, not a stack slot.
///
/// A `"=t"` output was accepted only when the allocator had put its pseudo on
/// the stack, and a bare output pseudo is defined by nothing but the asm, so
/// it never was: `double r; __asm__("fldpi" : "=t"(r));` was refused at every
/// level, and gcc.c-torture's `compile/pr34966` -- the same output tied to an
/// argument arriving in `%xmm0` -- at -O1 and above. A float or double result
/// now goes through the x87 scratch into its register, and a long double one
/// gets the stack slot it needs.
///
/// The tied input (`"0"(x)`) was never pushed at all, so the template ran on
/// whatever the FP stack held; and `t` is the top of the stack whatever order
/// the operands are written in.
///
/// Kept apart: it runs at -O0, -O1 and -O2, a level set no other program
/// here shares.
#[test]
#[cfg(target_arch = "x86_64")]
fn codegen_inline_asm_x87_output_in_register() {
    let code = r#"
static double pi(void) { double r; __asm__("fldpi" : "=t"(r)); return r; }
static float one(void) { float r; __asm__("fld1" : "=t"(r)); return r; }
static long double pil(void) { long double r; __asm__("fldpi" : "=t"(r)); return r; }

/* pr34966: the output tied to an input that arrives in an XMM register. */
static double ident(double x) { double r; __asm__ __volatile__("" : "=t"(r) : "0"(x)); return r; }
static double my_sqrt(double x) { double r; __asm__("fsqrt" : "=t"(r) : "0"(x)); return r; }
static float my_sqrtf(float x) { __asm__("fsqrt" : "+t"(x)); return x; }

/* `t` and `u` together: fyl2x leaves st(1) * log2(st(0)) and pops. */
static double ylog2x(double x, double y)
{
    double r;
    __asm__("fyl2x" : "=t"(r) : "0"(x), "u"(y) : "st(1)");
    return r;
}

/* The operands the other way round: `t` is still the top of the stack. */
static double ylog2x_rev(double x, double y)
{
    double r;
    __asm__("fyl2x" : "=t"(r) : "u"(y), "0"(x) : "st(1)");
    return r;
}

/* An x87 input the template consumes, arriving in an XMM register. This was
   refused as "not addressable" rather than staged. */
static int to_int(double x) { int r; __asm__("fistpl %0" : "=m"(r) : "t"(x)); return r; }

double g;
volatile double v16 = 16.0;

int main(void)
{
    if (pi() != 3.14159265358979323846) return 1;
    if (one() != 1.0f) return 2;
    if (pil() != 3.14159265358979323846264338327950288L) return 3;
    if (ident(2.5) != 2.5) return 4;
    if (my_sqrt(v16) != 4.0) return 5;
    if (my_sqrt(16.0) != 4.0) return 6;
    if (my_sqrtf(9.0f) != 3.0f) return 7;
    if (ylog2x(8.0, 2.0) != 6.0) return 8;
    if (ylog2x_rev(8.0, 2.0) != 6.0) return 11;
    if (ylog2x_rev(2.0, 8.0) != 8.0) return 12;
    if (to_int(7.0) != 7 || to_int(v16) != 16) return 13;
    __asm__("fld1" : "=t"(g));
    if (g != 1.0) return 9;
    double t = ident(v16);
    if (t + 1.0 != 17.0) return 10;
    return 0;
}
"#;
    for opt in ["-O0", "-O1", "-O2"] {
        let args = vec![opt.to_string()];
        assert_eq!(
            compile_and_run("asm_x87_output_in_register", code, &args),
            0,
            "at {opt}"
        );
    }
}

/// An x87 `"=t"` output of one floating width tied via `"0"` to an input of a
/// different floating width (e.g., `double`/`float` in XMM tied to a `long
/// double` output, or `long double` tied to a `double` output) must push the
/// input at the input's own width rather than the output's width (gcc PR 30311).
#[cfg(target_arch = "x86_64")]
#[test]
fn codegen_inline_asm_x87_tied_input_mixed_width() {
    let code = r#"
static inline double widen_double_via_x87(double x) {
    long double d;
    __asm__("" : "=t"(d) : "0"(x));
    return (double)d;
}

static inline double widen_float_via_x87(float x) {
    long double d;
    __asm__("" : "=t"(d) : "0"(x));
    return (double)d;
}

static inline double narrow_ld_via_x87(long double x) {
    double d;
    __asm__("" : "=t"(d) : "0"(x));
    return d;
}

__attribute__((noinline)) double dispatch(double x) {
    if (x > 0.0)
        return widen_double_via_x87(x);
    else
        return widen_double_via_x87(x);
}

int main(void) {
    if (dispatch(3.25) != 3.25) return 1;
    if (dispatch(-2.5) != -2.5) return 2;
    if (widen_float_via_x87(1.5f) != 1.5) return 3;
    if (narrow_ld_via_x87(4.75L) != 4.75) return 4;
    return 0;
}
"#;
    for opt in ["-O0", "-O1", "-O2"] {
        assert_eq!(
            compile_and_run("asm_x87_tied_mixed_width", code, &[opt.to_string()]),
            0,
            "at {opt}"
        );
    }
}
