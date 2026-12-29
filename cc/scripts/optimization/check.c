// SPDX-License-Identifier: MIT
// Independent observer for the exact assembly under review.
#include <assert.h>
#include <fenv.h>
#include <math.h>
#include <string.h>

typedef unsigned U;
typedef struct { U x, y; } Pair;

static U calls, escaped;
U effect(U x) { ++calls; return x + 2; }
U left(U x) { return x + 3; }
U right(U x) { return x + 5; }
void escape(void *p) { escaped += *(U *)p; }

U literal(void), known(void), bound(void), stringlen(void);
U promote(U), copies(U), join(U), range(U), bits(U), algebra(U);
U narrow(unsigned char), divide(U), rotate(U), swap(U), unused(U, U);
U scalarize(U, U), reassoc(U, U), common(U, U), partial(U, U, U);
double fpjoin(U);
U deadpath(U), thread(U), selectval(U, U, U), table(U), membership(U);
U sink(U, U), merge(U), dispatch(U), pointed(U, const U *, const U *);
U forward(U *, U), reload(const U *, U), overwrite(U *, U);
U disjoint(U *restrict, U *restrict), typed(U *, float *), fields(Pair *);
void packed(unsigned char *), smallcopy(void *, const void *);
U copychain(const void *), constdata(U), inlinecall(U), direct(U);
U tail(U), recur(U, U), specialize(U), infer(U), split(U, U), global(U);
U identical(U), invariant(const U *, U, U, U), stride(const U *, U);
U trip(U), unroll(const U *), reduce(const U *), emptyloop(const U *, U);
void accumulate(U *restrict, const U *restrict, U), clearbuf(U *, U);
void vector(U *restrict, const U *restrict), version(U *, const U *, U);
void slp(U *restrict, const U *restrict, const U *restrict);
void copyloop(U *restrict, const U *restrict, U);
U unswitch(U *, U, U), postinc(const U *, U), quotient(U, U);
U indexload(const U *, unsigned long), scale(U), extract(U);
U compare(U, U), product(U, U, U), pairload(const U *), leaf(U, U);
U coalesce(U, U), cold(U), slots(U), pressure(U, U, U, U), remat(U);
U schedule(const U *, const U *);
U layout(U), fallthrough(U,U,U), aligned(const U *);
U redundant(U,U,U), loopcarry(U *, U);
U aliases(U *, U *), devices(volatile U *), atomicpair(U *), effects(U);
double guarded(U, double);

static void scalars(void)
{
    U x = 0x12345678;
    assert(literal() == 22 && known() == 4 && bound() == 21);
    assert(promote(~0u) == 4 && copies(x) == x && scalarize(2, 3) == 5);
    assert(join(0) == 4 && join(2) == 4 && fpjoin(0) == 6 && fpjoin(1) == 6);
    assert(range(8) == 0 && range(7) == 7 && bits(x) == 3);
    assert(algebra(x) == x && reassoc(1, 2) == ~0u && narrow(255) == 255);
    assert(divide(~0u) == ~0u / 10 && quotient(29, 5) == 9);
    assert(rotate(x) == 0x1a2b3c09 && swap(x) == 0x78563412);
    assert(unused(x, 1) == x && deadpath(x) == x && !calls);
    assert(common(2, 3) == 14 && partial(2, 3, 0) == 3);
    assert(partial(2, 3, 1) == 14 && calls == 2);
    assert(thread(0) == 5 && thread(1) == 4 && calls == 4);
    assert(selectval(3, 2, 1) == 2 && selectval(0, 2, 1) == 1);
    assert(table(3) == 55 && table(6) == 8 && membership(25));
    assert(!membership(32) && !membership(2));
    assert(sink(0, 0) == 0 && calls == 4 && sink(15, 4) == 5);
    assert(merge(0) == 7 && merge(1) == 7);
    assert(dispatch(0) == 12 && dispatch(11) == 13 && !dispatch(12));
    assert(pointed(0, NULL, &x) == x && pointed(1, &x, NULL) == x);
}

static void memory(void)
{
    U x, y;
    float f;
    Pair pair = {5, 0};
    unsigned char bytes[16] = {0}, dest[16];
    assert(forward(&x, 6) == 6 && x == 6 && reload(&x, 2) == 14);
    assert(overwrite(&x, 8) == 8 && x == 8);
    assert(disjoint(&x, &y) == 16 && y == 4);
    assert(typed(&x, &f) == 16 && f == 1);
    assert(fields(&pair) == 10 && pair.y == 9);
    packed(bytes);
    assert(!memcmp(bytes, "\1\2\3\4", 4) && !bytes[4]);
    smallcopy(dest, bytes);
    assert(!memcmp(bytes, dest, 16) && copychain(&x) == 8);
    assert(stringlen() == 6 && constdata(9) == 20);
    assert(aliases(&x, &x) == 15 && x == 7);
    assert(devices(&x) == 10 && x == 5 && atomicpair(&x) == 11 && x == 7);
}

static void loops(void)
{
    U a[256], b[256], s = 0, inv = 0, hash = 0;
    for (U i = 0; i < 256; ++i) {
        a[i] = i;
        s += i;
        inv += i ^ 3;
        hash = hash * 7 ^ i;
    }
    assert(invariant(a, 256, 15, 4) == inv && stride(a, 3) == (7 ^ 14));
    assert(trip(0) == 1 && trip(9) == 28 && emptyloop(a, 256) == 256);
    U x = 8;
    accumulate(&x, a, 0);
    assert(x == 8);
    accumulate(&x, a, 256);
    assert(x == s + 8 && reduce(a) == s && unroll(a) == ((7 ^ 2) * 7 ^ 3));
    assert(postinc(a, 256) == hash && !postinc(a, 0));
    vector(b, a);
    for (U i = 0; i < 256; ++i) assert(b[i] == i + 3);
    clearbuf(b, 256);
    for (U i = 0; i < 256; ++i) assert(!b[i]);
    version(b, a, 253);
    for (U i = 0; i < 253; ++i) assert(b[i] == i + 3);
    assert(!b[253]);
    copyloop(b, a, 256);
    assert(!memcmp(a, b, sizeof a));
    version(b + 1, b, 255);
    for (U i = 0; i < 256; ++i) assert(b[i] == 3 * i);
    U out[4];
    slp(out, a, b);
    for (U i = 0; i < 4; ++i) assert(out[i] == 4 * i);
    calls = 0;
    assert(!unswitch(b, 5, 0) && !calls);
    assert(unswitch(b, 5, 1) == 5 && calls == 5 && b[4] == 6);
}

int main(void)
{
    scalars();
    _Alignas(16) U data[] = {1, 2, 3, 4};
    assert(layout(0) == 3 && layout(2) == 7);
    assert(fallthrough(0, 1, 3) == 9 && fallthrough(1, 1, 3) == 5);
    assert(aligned(data) == 10 && redundant(3, 5, 1) == 31);
    assert(loopcarry(data, 4) == 1 && data[3] == 10);
    memory();
    loops();
    U a[] = {8, 13};
    assert(inlinecall(5) == 17 && direct(5) == 9 && tail(5) == 7);
    assert(recur(10, 0) == 55 && specialize(4) == 52 && infer(3) == 32);
    assert(split(8, 5) == 8 && global(42) == 42 && identical(8) == 5);
    assert(indexload(a, 1) == 13 && scale(3) == 27 && extract(0x980) == 19);
    assert(compare(7, 7) == 0 && compare(7, 4) == 5 && product(5, 4, 3) == 23);
    assert(pairload(a) == 21 && leaf(7, 2) == 8 && coalesce(5, 6) == 13);
    assert(cold(0) == 3 && cold(9) == 10 && slots(5) == 5 && escaped == 10);
    assert(pressure(2, 3, 4, 5) == 16 && remat(1) == (336 ^ 333));
    U inputs[] = {62, 85};
    assert(schedule(inputs, inputs + 1) == (2 ^ 5));
    calls = 0;
    assert(effects(3) == 10 && calls == 2);
    assert(guarded(1, 2) == 0.5);
    assert(!feclearexcept(FE_ALL_EXCEPT));
    assert(signbit(guarded(0, -0.0)) && !fetestexcept(FE_DIVBYZERO));
}
