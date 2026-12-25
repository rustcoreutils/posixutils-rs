/*
 * C11/GNU atomics conformance suite (named subtests).
 */
#include <stdatomic.h>
#include <stdint.h>

static int sub_c11_scalar_ops(void) {
    _Atomic uint8_t a8 = 10;
    _Atomic uint16_t a16 = 1000;
    _Atomic uint32_t a32 = 100000u;
    _Atomic uint64_t a64 = 10000000000ULL;

    C17_CHECK(atomic_fetch_add(&a8, 5) == 10);
    C17_CHECK(atomic_load(&a8) == 15);
    C17_CHECK(atomic_fetch_sub(&a16, 250) == 1000);
    C17_CHECK(atomic_load(&a16) == 750);

    uint32_t expected = 999u;
    C17_CHECK(!atomic_compare_exchange_strong(&a32, &expected, 42u));
    C17_CHECK(expected == 100000u);
    C17_CHECK(atomic_compare_exchange_strong(&a32, &expected, 42u));
    C17_CHECK(atomic_load(&a32) == 42u);

    C17_CHECK(atomic_exchange(&a64, 99999999999ULL) == 10000000000ULL);
    C17_CHECK(atomic_load(&a64) == 99999999999ULL);
    return 0;
}

static int sub_gnu_atomic_builtins_and_fences(void) {
    uint32_t v = 0x0f0f0000u;
    C17_CHECK(__atomic_fetch_or(&v, 0x0000f0f0u, __ATOMIC_SEQ_CST) == 0x0f0f0000u);
    C17_CHECK(__atomic_load_n(&v, __ATOMIC_ACQUIRE) == 0x0f0ff0f0u);
    C17_CHECK(__atomic_fetch_and(&v, 0x00ffff00u, __ATOMIC_RELEASE) == 0x0f0ff0f0u);
    C17_CHECK(v == 0x000ff000u);
    C17_CHECK(__atomic_xor_fetch(&v, 0x000ff000u, __ATOMIC_ACQ_REL) == 0u);
    __atomic_thread_fence(__ATOMIC_SEQ_CST);
    __atomic_signal_fence(__ATOMIC_ACQ_REL);
    C17_CHECK(v == 0u);
    return 0;
}

static int sub_atomic_compound_assignment(void) {
    _Atomic int n = 10;
    int r1 = (n += 7);
    int r2 = ++n;
    int r3 = n--;
    C17_CHECK(r1 == 17);
    C17_CHECK(r2 == 18);
    C17_CHECK(r3 == 18);
    C17_CHECK(n == 17);
    return 0;
}

int main(void) {
    C17_RUN(sub_c11_scalar_ops);
    C17_RUN(sub_gnu_atomic_builtins_and_fences);
    C17_RUN(sub_atomic_compound_assignment);
    C17_SUMMARY();
}
