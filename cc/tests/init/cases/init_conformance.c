/*
 * C17/GNU initializer conformance suite (named subtests).
 */
#include <stddef.h>
#include <stdint.h>

struct Inner {
    int a;
    int b[3];
};

struct Outer {
    int tag;
    struct Inner in;
    union {
        int i;
        short s[2];
    } u;
};

static const struct Outer g_outer = {
    .in.b[2] = 99,
    .tag = 7,
    .in.a = 3,
    .u.s[1] = 42,
};

static int g_arr[8] = { [1 ... 3] = 5, [6] = 11 };

static int g_base[10];
static const ptrdiff_t g_diff = &g_base[7] - &g_base[2];

static int sub_static_designated_nested(void) {
    C17_CHECK(g_outer.tag == 7);
    C17_CHECK(g_outer.in.a == 3);
    C17_CHECK(g_outer.in.b[0] == 0);
    C17_CHECK(g_outer.in.b[1] == 0);
    C17_CHECK(g_outer.in.b[2] == 99);
    C17_CHECK(g_outer.u.s[0] == 0);
    C17_CHECK(g_outer.u.s[1] == 42);
    return 0;
}

static int sub_static_gnu_range_and_addr_diff(void) {
    C17_CHECK(g_arr[0] == 0);
    C17_CHECK(g_arr[1] == 5 && g_arr[2] == 5 && g_arr[3] == 5);
    C17_CHECK(g_arr[4] == 0 && g_arr[5] == 0);
    C17_CHECK(g_arr[6] == 11 && g_arr[7] == 0);
    C17_CHECK(g_diff == 5);
    return 0;
}

static int sub_auto_override_and_zero_fill(void) {
    int x = 13;
    struct Outer o = {
        .tag = 1,
        .in = { .a = 2, .b = { 3, 4, 5 } },
        .in.b[1] = x,
        .tag = 9,
    };
    C17_CHECK(o.tag == 9);
    C17_CHECK(o.in.a == 2);
    C17_CHECK(o.in.b[0] == 3);
    C17_CHECK(o.in.b[1] == 13);
    C17_CHECK(o.in.b[2] == 5);
    C17_CHECK(o.u.i == 0);
    return 0;
}

static int sub_compound_literal_lifetime(void) {
    int *p = (int[]){ 10, 20, 30 };
    C17_CHECK(p[0] == 10 && p[1] == 20 && p[2] == 30);
    p[1] = 25;
    C17_CHECK(p[1] == 25);

    struct Inner *ip = &(struct Inner){ .b = { [2] = 77 }, .a = 4 };
    C17_CHECK(ip->a == 4 && ip->b[0] == 0 && ip->b[1] == 0 && ip->b[2] == 77);
    return 0;
}

static int sub_string_array_partial_zero(void) {
    char buf[8] = "hi";
    C17_CHECK(buf[0] == 'h' && buf[1] == 'i');
    for (int i = 2; i < 8; i++) {
        C17_CHECK(buf[i] == 0);
    }
    return 0;
}

int main(void) {
    C17_RUN(sub_static_designated_nested);
    C17_RUN(sub_static_gnu_range_and_addr_diff);
    C17_RUN(sub_auto_override_and_zero_fill);
    C17_RUN(sub_compound_literal_lifetime);
    C17_RUN(sub_string_array_partial_zero);
    C17_SUMMARY();
}
