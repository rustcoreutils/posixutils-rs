// SPDX-License-Identifier: MIT
// C17 optimization examples. Compile separately from check.c, without LTO.
typedef unsigned U;
typedef struct { U x, y; } Pair;
extern U effect(U);
extern void escape(void *);
extern U left(U), right(U);

U literal(void) { return (U)(3.5 * 4) + sizeof(Pair); }
U known(void) { return __builtin_constant_p(2 * 5) ? 4 : effect(0); }
U bound(void) { char b[24]; return __builtin_object_size(b + 3, 0); }
U promote(U x) { U t = x + 1; U *p = &t; *p += 4; return t; }
U copies(U x) { U y = x, z = y; return z; }
U scalarize(U x, U y) { Pair p = {x, y}; return p.x + p.y; }
U join(U x) { U a; if (x) a = 8; else a = 8; return a / 2; }
double fpjoin(U x) { double d; if (x) d = 1.5; else d = 1.5; return d * 4; }
U range(U x) { if (x > 7) return 0; return x < 16 ? x : effect(x); }
U bits(U x) { return ((x << 5) | 3) & 15; }
U algebra(U x) { return (x ^ 123) ^ 123; }
U reassoc(U x, U y) { return (x + 13) - (y + 13); }
U narrow(unsigned char x) { return (unsigned char)(x & 255); }
U divide(U x) { return x / 10; }
U rotate(U x) { return (x << 7) | (x >> 25); }
U swap(U x) {
    return x << 24 | (x & 0xff00) << 8 | (x >> 8 & 0xff00) | x >> 24;
}
U common(U x, U y) { return effect(x * y) ^ (x * y); }
U partial(U x, U y, U c) {
    U t = c ? effect(x * y) : 5;
    return t ^ (x * y);
}
U unused(U x, U y) { U z = (x * y) ^ (x + y); return x; }
U deadpath(U x) { U a = 0; if (a) effect(x); return x; }
U thread(U c) {
    U t;
    if (c) { effect(1); t = 2; } else { effect(3); t = 4; }
    return t == 2 ? left(c) : right(c);
}
U selectval(U c, U a, U b) { return c ? a : b; }
U table(U x) {
    switch (x) {
    case 0: return 12;
    case 1: return 43;
    case 2: return 2;
    case 3: return 55;
    case 4: return 3;
    case 5: return 9;
    default: return 8;
    }
}
U membership(U x) {
    switch (x) {
    case 1: case 5: case 9: case 13: case 16: case 25: return 1;
    default: return 0;
    }
}
U sink(U x, U y) { U z = x / (y | 1); return x ? effect(z) : 0; }
U merge(U c) {
    if (c) { left(c); return effect(4) + 1; }
    right(c); return effect(4) + 1;
}

U forward(U *p, U x) { *p = x; return *p; }
U reload(const U *p, U x) { U y = *p + x; return y ^ *p; }
U overwrite(U *p, U x) { *p = 42; *p = x; return x; }
U disjoint(U *restrict p, U *restrict q) { U x = *p; *q = 4; return x + *p; }
U typed(U *p, float *q) { U x = *p; *q = 1; return x + *p; }
U fields(Pair *p) { U x = p->x; p->y = 9; return x + p->x; }
void packed(unsigned char *p) { p[0] = 1; p[1] = 2; p[2] = 3; p[3] = 4; }
void smallcopy(void *p, const void *q) { __builtin_memcpy(p, q, 16); }
U copychain(const void *p) { U t; __builtin_memcpy(&t, p, sizeof t); return t; }
U stringlen(void) { extern unsigned long strlen(const char *); return strlen("server"); }
U constdata(U x) { static const U a[] = {4, 11, 12}; U i = 1; return a[i] + x; }

static U tiny(U a) { return a * 3; }
U inlinecall(U a) { return tiny(a) + 2; }
U direct(U a) { U (*p)(U) = left; return p(a) + 1; }
U tail(U x) { return effect(x); }
U recur(U x, U sum) { return x ? recur(x - 1, sum + x) : sum; }
static __attribute__((noinline)) U adjust(U x, U k) { return x * k; }
U specialize(U x) { return adjust(x, 13); }
static __attribute__((noinline)) U pure(U x) { return x * x + 7; }
U infer(U x) { return pure(x) + pure(x); }
static __attribute__((noinline)) U first(Pair p) { return p.x; }
U split(U a, U b) { return first((Pair){a, b}); }
static U hidden;
U global(U x) { hidden = x; return hidden; }
static __attribute__((noinline)) U twin1(U x) { return x / 3; }
static __attribute__((noinline)) U twin2(U x) { return x / 3; }
U identical(U x) { return twin1(x) + twin2(x + 1); }

U invariant(const U *a, U n, U x, U y) {
    U s = 0;
    for (U i = 0; i < n; ++i) s += a[i] ^ (x / (y | 1));
    return s;
}
U stride(const U *a, U n) {
    U s = 0;
    for (U i = 0; i < n; ++i) s ^= a[i * 7];
    return s;
}
U trip(U n) { U s = 1; for (U i = 0; i < n; ++i) s += 3; return s; }
void accumulate(U *restrict p, const U *restrict a, U n) {
    for (U i = 0; i < n; ++i) *p += a[i];
}
void clearbuf(U *p, U n) { for (U i = 0; i < n; ++i) p[i] = 0; }
U unroll(const U *a) {
    U x = 0;
    for (U i = 0; i < 4; ++i) x = (x * 7) ^ a[i];
    return x;
}
void vector(U *restrict p, const U *restrict q) {
    for (U i = 0; i < 256; ++i) p[i] = q[i] + 3;
}
void version(U *p, const U *q, U n) {
    for (U i = 0; i < n; ++i) p[i] = q[i] + 3;
}
U reduce(const U *p) {
    U s = 0;
    for (U i = 0; i < 256; ++i) s += p[i];
    return s;
}
void slp(U *restrict p, const U *restrict a, const U *restrict b) {
    p[0] = a[0] + b[0]; p[1] = a[1] + b[1];
    p[2] = a[2] + b[2]; p[3] = a[3] + b[3];
}

U indexload(const U *a, unsigned long i) { return a[i]; }
U scale(U x) { return 9 * x; }
U extract(U x) { return (x >> 7) & 31; }
U compare(U x, U y) { U t = x - y; return t ? effect(t) : 0; }
U product(U x, U y, U z) { return x * y + z; }
U pairload(const U *a) { return a[0] + a[1]; }
U leaf(U a, U b) { return (a ^ b) + 3; }
U coalesce(U a, U b) { return (a + b) ^ b; }
U cold(U a) {
    if (__builtin_expect(a == 0, 0)) return effect(a) + 1;
    return a + 1;
}
U slots(U x) {
    { U a[16]; a[0] = x; escape(a); }
    { U b[16]; b[0] = x; escape(b); }
    return x;
}
U pressure(U a, U b, U c, U d) {
    U t = (a + b) ^ (c + d);
    return t + effect(a);
}
U schedule(const U *p, const U *q) {
    U a = *p / 31;
    U b = *q / 17;
    return a ^ b;
}

U quotient(U x, U y) { return x / y + x % y; }
U pointed(U c, const U *a, const U *b) { return c ? *a : *b; }
U emptyloop(const U *p, U n) {
    U t = 0;
    for (U i = 0; i < n; ++i) t ^= p[i];
    return n;
}
void copyloop(U *restrict p, const U *restrict q, U n) {
    for (U i = 0; i < n; ++i) p[i] = q[i];
}
U unswitch(U *a, U n, U flag) {
    for (U i = 0; i < n; ++i) {
        if (!flag) return i;
        a[i] = effect(i);
    }
    return n;
}
U dispatch(U x) {
    switch (x) {
    case 0: return left(9);
    case 1: return effect(1);
    case 2: return right(5);
    case 3: return left(2);
    case 4: return effect(8);
    case 5: return right(7);
    case 6: return left(12);
    case 7: return effect(10);
    case 8: return right(21);
    case 9: return left(20);
    case 10: return effect(6);
    case 11: return right(8);
    default: return 0;
    }
}
U remat(U x) { return effect(x + 333) ^ 333; }
U postinc(const U *a, U n) {
    U s = 0;
    while (n--) s = (s * 7) ^ *a++;
    return s;
}

U layout(U x) {
    if (__builtin_expect(x == 0, 0)) return left(x);
    return right(x);
}
U fallthrough(U c, U a, U b) {
    U t;
    if (c) t = left(a); else t = right(b);
    return t + 1;
}
U aligned(const U *p) {
    const U *q = __builtin_assume_aligned(p, 16);
    return q[0] + q[1] + q[2] + q[3];
}
U redundant(U x, U y, U c) {
    U a = x * y;
    if (c) effect(a);
    return a ^ (x * y + 1);
}
U loopcarry(U *a, U n) {
    for (U i = 1; i < n; ++i) a[i] += a[i-1];
    return a[0];
}

// Guard cases. The observations matter even when the result looks constant.
U aliases(U *a, U *b) { U t = *a; *b = 7; return *a + t; }
U devices(volatile U *a) { *a = 3; *a = 5; return *a + *a; }
U atomicpair(U *a) {
    U t = __atomic_fetch_add(a, 1, __ATOMIC_SEQ_CST);
    return t + __atomic_fetch_add(a, 1, __ATOMIC_SEQ_CST);
}
U effects(U x) { U a = effect(x); return a + effect(x); }
#pragma STDC FENV_ACCESS ON
double guarded(U c, double x) { return c ? 1.0 / x : x; }
