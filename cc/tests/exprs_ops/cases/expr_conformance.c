/*
 * C17/GNU expression & operator conformance suite (named subtests).
 */
#include <stdint.h>

static int side_counter = 0;
static int bump(int v) {
    side_counter++;
    return v;
}

static int sub_short_circuit_and_comma(void) {
    side_counter = 0;
    int r1 = 0 && bump(1);
    int r2 = 1 || bump(1);
    C17_CHECK(r1 == 0 && r2 == 1 && side_counter == 0);

    int r3 = 1 && bump(7);
    int r4 = 0 || bump(9);
    C17_CHECK(r3 == 1 && r4 == 1 && side_counter == 2);

    int comma = (bump(1), bump(2), 42);
    C17_CHECK(comma == 42 && side_counter == 4);
    return 0;
}

static int sub_usual_arithmetic_conversions(void) {
    signed char sc = -1;
    unsigned char uc = 200;
    /* Both promote to signed int */
    C17_CHECK(sc + uc == 199);

    int neg = -1;
    unsigned int one = 1u;
    /* Signed int converts to unsigned int: -1 -> UINT_MAX > 1u */
    C17_CHECK((neg > one) == 1);

    int64_t s64 = -5;
    uint32_t u32 = 2u;
    /* int64_t represents all uint32_t values -> stays signed */
    C17_CHECK((s64 + u32) == -3);
    return 0;
}

static int sub_gnu_stmt_expr_and_elvis(void) {
    side_counter = 0;
    int x = ({
        int t = bump(10);
        t * 3 + 2;
    });
    C17_CHECK(x == 32 && side_counter == 1);

    /* Elvis operator evaluates LHS exactly once */
    int e1 = bump(5) ?: bump(99);
    int e2 = bump(0) ?: bump(77);
    C17_CHECK(e1 == 5);
    C17_CHECK(e2 == 77);
    C17_CHECK(side_counter == 4);
    return 0;
}

static int sub_ternary_null_ptr_conversion(void) {
    int v = 123;
    int *p1 = 1 ? &v : 0;
    int *p2 = 0 ? &v : (void *)0;
    C17_CHECK(p1 == &v && *p1 == 123);
    C17_CHECK(p2 == 0);
    return 0;
}

int main(void) {
    C17_RUN(sub_short_circuit_and_comma);
    C17_RUN(sub_usual_arithmetic_conversions);
    C17_RUN(sub_gnu_stmt_expr_and_elvis);
    C17_RUN(sub_ternary_null_ptr_conversion);
    C17_SUMMARY();
}
