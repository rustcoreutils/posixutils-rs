/*
 * C17/GNU types & declarations conformance suite (named subtests).
 */
#include <stddef.h>
#include <stdint.h>
#include <stdalign.h>

static int sub_alignas_alignof(void) {
    _Alignas(32) int aligned_var = 7;
    struct OverAligned {
        char tag;
        _Alignas(16) int payload;
    };
    C17_CHECK(((uintptr_t)&aligned_var & 31) == 0);
    C17_CHECK(_Alignof(struct OverAligned) == 16);
    C17_CHECK(offsetof(struct OverAligned, payload) == 16);
    C17_CHECK(sizeof(struct OverAligned) == 32);
    C17_CHECK(aligned_var == 7);
    return 0;
}

static int sub_static_assert_and_anon_records(void) {
    struct Outer {
        int kind;
        union {
            struct {
                int x;
                int y;
            };
            long packed;
        };
    };
    _Static_assert(sizeof(struct Outer) >= sizeof(int) + sizeof(long), "outer size");
    struct Outer o = { .kind = 2, .x = 11, .y = 22 };
    C17_CHECK(o.kind == 2);
    C17_CHECK(o.x == 11);
    C17_CHECK(o.y == 22);
    return 0;
}

static int sub_generic_dispatch(void) {
#define TYPE_CODE(x) _Generic((x), \
    signed char: 1,                \
    unsigned char: 2,              \
    short: 3,                      \
    int: 4,                        \
    long: 5,                       \
    float: 6,                      \
    double: 7,                     \
    int *: 8,                      \
    const int *: 9,                \
    default: 99)

    signed char sc = 0;
    unsigned char uc = 0;
    short sh = 0;
    int i = 0;
    long l = 0;
    float f = 0.0f;
    double d = 0.0;
    int *p = &i;
    const int *cp = &i;

    C17_CHECK(TYPE_CODE(sc) == 1);
    C17_CHECK(TYPE_CODE(uc) == 2);
    C17_CHECK(TYPE_CODE(sh) == 3);
    C17_CHECK(TYPE_CODE(i) == 4);
    C17_CHECK(TYPE_CODE(l) == 5);
    C17_CHECK(TYPE_CODE(f) == 6);
    C17_CHECK(TYPE_CODE(d) == 7);
    C17_CHECK(TYPE_CODE(p) == 8);
    C17_CHECK(TYPE_CODE(cp) == 9);
    C17_CHECK(TYPE_CODE((unsigned long)0) == 99);
#undef TYPE_CODE
    return 0;
}

static int sub_flexible_array_member(void) {
    struct Packet {
        unsigned len;
        unsigned char data[];
    };
    C17_CHECK(sizeof(struct Packet) == sizeof(unsigned));
    C17_CHECK(offsetof(struct Packet, data) == sizeof(unsigned));

    union {
        struct Packet pkt;
        unsigned char raw[sizeof(struct Packet) + 8];
    } buf;
    buf.pkt.len = 4;
    for (unsigned i = 0; i < 4; i++) {
        buf.pkt.data[i] = (unsigned char)(10 + i);
    }
    C17_CHECK(buf.pkt.len == 4);
    C17_CHECK(buf.pkt.data[0] == 10 && buf.pkt.data[3] == 13);
    return 0;
}

static int sub_typeof_and_auto_type(void) {
    int a = 15;
    __typeof__(a) b = 27;
    __auto_type sum = a + b;
    C17_CHECK(sizeof(b) == sizeof(int));
    C17_CHECK(sizeof(sum) == sizeof(int));
    C17_CHECK(sum == 42);
    return 0;
}

int main(void) {
    C17_RUN(sub_alignas_alignof);
    C17_RUN(sub_static_assert_and_anon_records);
    C17_RUN(sub_generic_dispatch);
    C17_RUN(sub_flexible_array_member);
    C17_RUN(sub_typeof_and_auto_type);
    C17_SUMMARY();
}
