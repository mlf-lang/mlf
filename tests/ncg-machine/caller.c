#include <assert.h>
#include <stdint.h>
#include <stdio.h>

typedef int64_t (*MixedMethod)(int64_t, double, int64_t);
extern int64_t mixedDispatch(int64_t (*)(int64_t, int64_t), double, int64_t);

static int64_t oddMethod(int64_t a, double d, int64_t b) { return 3 * a - (int64_t)d + b; }
static int64_t evenMethod(int64_t a, double d, int64_t b) { return 2 * a + (int64_t)d - b; }
MixedMethod chooseMethod(int64_t n) { return n & 1 ? oddMethod : evenMethod; }
static int64_t combineDispatch(int64_t a, int64_t b) { return a - 5 * b; }
int64_t finishDispatch(int64_t n) { return n + 100; }

extern uint64_t pairWords(uint64_t *, uint64_t, uint64_t);
extern int64_t branchCall(int64_t, int64_t);
extern int64_t reverseEdge(int64_t, int64_t);
extern int64_t callLoop(int64_t, int64_t);
extern int64_t guarded(int64_t, int64_t, int64_t, int64_t, int64_t, int64_t (*)(int64_t, int64_t));
extern int64_t exchange(int64_t, int64_t, int64_t);
typedef struct { int64_t value, overflow; } Pair;
extern int64_t taggedAdd(int64_t, int64_t);
extern int64_t comparedAdd(int64_t, int64_t);
extern Pair subTwo(int64_t), negativePage(int64_t), sharedOverflow(int64_t);
extern Pair checkedAdd(int64_t, int64_t);
extern Pair checkedSub(int64_t, int64_t);
extern Pair checkedMul(int64_t, int64_t);

extern int64_t terminalSwap(int64_t, int64_t);
extern int64_t terminalLocal(int64_t, int64_t);
int64_t hostRead(const int64_t *p, int64_t b) { return p[1] - b; }

extern int64_t indirectSwap(int64_t, int64_t, int64_t (*)(int64_t, int64_t));
extern int64_t aliasEdge(int64_t (*)(int64_t, int64_t), uint8_t);
extern int64_t guardOne(int64_t);
extern int64_t guardOriginal(int64_t);
extern int64_t guardShared(int64_t);
static int calls;
int64_t hostUnary(int64_t a) {
    ++calls;
    return a + 19;
}
int64_t hostCall(int64_t a, int64_t b) {
    ++calls;
    return a * 3 - b * 5;
}

#include <math.h>
#include <string.h>
#define STACK_ARGS int64_t a, int64_t b, int64_t c, int64_t d, int64_t e, int64_t f, int64_t g, int64_t h, \
    double i, double j, double k, double l, double m, double n, double o, double p, \
    uint8_t q, uint16_t r, uint32_t s, uint64_t t, double u, uint16_t v, uint8_t w

extern int64_t stack(STACK_ARGS);
extern int64_t stackFromZero(void);
extern uint64_t pressure(uint64_t (*)(unsigned char *, uint64_t), uint64_t);
extern double floats(double, int64_t);
extern uint64_t bitField(uint64_t);
extern uint64_t bitFieldShared(uint64_t);
extern uint64_t dispatch(uint8_t);
extern uint64_t bitcastMask(uintptr_t);
extern uint64_t flag(uint64_t);
extern uint64_t topBit(uint64_t);
extern uint64_t flagWord(uint64_t);
extern _Bool flagShared(uint64_t);
extern uint64_t counts(uint64_t);
extern int64_t narrow(uint8_t, uint8_t);

int64_t hostStack(STACK_ARGS) {
    assert(a == 1 && b == 2 && c == 3 && d == 4 && e == 5 && f == 6 && g == 7 && h == 8);
    assert(i == 9 && j == 10 && k == 11 && l == 12 && m == 13 && n == 14 && o == 15 && p == 16);
    assert(q == 17 && r == 18 && s == 19 && t == 20 && u == 21 && v == 22 && w == 23);
    return 101;
}

static uint64_t capture(unsigned char *p, uint64_t seed) {
    uint64_t before, after = seed + 333;
    assert(((uintptr_t)p & 15) == 0);
    memcpy(&before, p + 69989, sizeof(before));
    assert(before == seed);
    memcpy(p + 69989, &after, sizeof(after));
    return seed * 7;
}

static void extended(void) {
    assert(stack(8, 7, 6, 5, 4, 3, 2, 1, 16, 15, 14, 13, 12, 11, 10, 9,
                 17, 18, 19, 20, 21, 22, 23) == 101);
    assert(stackFromZero() == 101);
    assert(pressure(capture, 71) == 40 * 71 + 333 + 528);
    assert(floats(1.0, 16) == -1.375);
    assert(signbit(floats(3.0, 1)));
    assert(signbit(floats(NAN, 16)) && floats(NAN, 16) == 0.0);
    assert(counts(0) == 0x404000);
    for (uint64_t k = 0; k < 256; ++k) {
        uint64_t x = k * UINT64_C(0x987654321abcdef1);
        assert(bitField(x) == ((x >> 17) & 1023));
        assert(bitFieldShared(x) == (x >> 17) + ((x >> 17) & 1023));
        assert(dispatch(k) == (k == 0 ? 971u : k == 4 ? 17u : k == 255 ? 6u : 55u));
        assert(bitcastMask(x) == ((x & 15) ? 15u : 0u));
        assert(flag(x) == ((x & 15) ? 37u : 0u));
        assert(topBit(x) == ((x >> 63) ? 37u : 0u));
        assert(flagWord(x) == (x & 15));
        assert(flagShared(x) == ((x & 15) != 0));
    }
    for (uint64_t x = 1; x != 0; x <<= 1) {
        assert(counts(x) == (((uint64_t)__builtin_clzll(x) << 16) |
                             ((uint64_t)__builtin_ctzll(x) << 8) | 1));
    }
    assert(counts(UINT64_MAX) == 64);
    for (int i = 0; i < 256; ++i) {
        for (int j = 0; j < 256; ++j) {
            int8_t sum = (int8_t)(i + j);
            assert(narrow(i, j) == (sum < (int8_t)i ? sum >> 2 : sum));
        }
    }
}

// Standalone replica of the runtime allocation state. The capacity and
// bitmap guards must both fail without changing a byte of the heap.
extern uint64_t *sharedBump(uint64_t *);
extern uint64_t pressureBump(uint64_t);
extern int64_t rcxAcrossBump(int64_t, int64_t, int64_t, int64_t);
extern int64_t nanOrdered(double, double);
struct Nursery {
    uint64_t *cursor, *limit, *base, *bits;
} mlf_nursery_fast;

static void bump_checks(void) {
    _Alignas(16) uint64_t space[512] = {0};
    uint64_t bits[4] = {13, 11, 9, 7};
    assert(pressureBump(10) == 0);
    assert(sharedBump(space) == space && space[0] == 268 && space[1] == 1);
    mlf_nursery_fast = (struct Nursery){space + 254, space + 512, space, bits};
    assert(pressureBump(10) == 0); // first start at bit 63
    assert(mlf_nursery_fast.cursor == space + 254 && bits[1] == 11 && !space[254]);
    mlf_nursery_fast.cursor = space + 508;
    mlf_nursery_fast.limit = space + 510;
    assert(pressureBump(10) == 0);
    assert(mlf_nursery_fast.cursor == space + 508 && bits[3] == 7 && !space[508]);
    mlf_nursery_fast.limit = space + 512;
    assert(pressureBump(10) == 1372);
    assert(mlf_nursery_fast.cursor == space + 512);
    assert(bits[0] == 13 && bits[1] == 11 && bits[2] == 9);
    assert(bits[3] == (7 | (UINT64_C(3) << 62)));
    assert(space[508] == 268 && space[509] == 10 && space[510] == 268 && space[511] == 10);
    mlf_nursery_fast.cursor = space + 510;
    assert(sharedBump(space) == space + 510);
    assert(mlf_nursery_fast.cursor == space + 512 && space[511] == 1);
    assert(rcxAcrossBump(10, 3, 2, 77) == 87);
    mlf_nursery_fast.cursor = space + 510;
    assert(rcxAcrossBump(10, 3, 2, 77) == 99);
    assert(mlf_nursery_fast.cursor == space + 512 && space[510] == 268 && space[511] == 77);
    assert(nanOrdered(NAN, NAN) == 0);
    assert(nanOrdered(NAN, 1.0) == 0);
    assert(nanOrdered(1.0, NAN) == 0);
    assert(nanOrdered(-0.0, 0.0) == 1);
    assert(nanOrdered(1.0, 2.0) == 2);
    assert(nanOrdered(2.0, 1.0) == 0);
    mlf_nursery_fast = (struct Nursery){0};
}

extern void integer_matrix(void);
int main(void) {
    uint64_t words[66] = {43, 18, [62] = 3, [65] = 5};
    assert(pairWords(words, 71, 92) == 25);
    assert(words[62] == 3 && words[63] == 71 && words[64] == 92 && words[65] == 5);
    bump_checks();
    assert(mixedDispatch(combineDispatch, 8.75, 3) == 97);
    assert(mixedDispatch(combineDispatch, 8.75, 4) == 85);
    integer_matrix();
    extended();
    assert(branchCall(4, 10) == 14 && calls == 1);
    assert(branchCall(7, 10) == -6 && calls == 1);
    assert(guarded(2, 3, 7, 11, 19, NULL) == 14 && calls == 1);
    assert(guarded(2, 3, 7, 11, 19, hostCall) == 13 && calls == 2);
    assert(callLoop(3, 4) == 43 && calls == 6);
    assert(reverseEdge(3, 7) == 25 && calls == 7);
    assert(guardOne(17) == 17 && calls == 7);
    assert(guardOne(0) == 19 && calls == 8);
    assert(guardOriginal(32) == 19 && calls == 9);
    assert(guardOriginal(33) == 0 && calls == 9);
    assert(guardShared(33) == 52 && calls == 10);
    assert(guardShared(32) == 51 && calls == 11);
    assert(guardShared(7) == 7 && calls == 11);
    assert(aliasEdge(hostCall, 255) == 1005 && calls == 12);
    assert(aliasEdge(hostCall, 7) == 6 && calls == 13);
    assert(terminalLocal(11, 2) == 9);
    assert(terminalSwap(7, 3) == -26 && calls == 14);
    assert(indirectSwap(9, 4, hostCall) == -32 && calls == 15);
    assert(exchange(11, 29, 0) == 11);
    assert(exchange(11, 29, 1000001) == 29);
    int64_t values[] = {INT64_MIN, INT64_MAX, 0, -1, 1, 9, 1234567890123, -2234567890123};
    for (unsigned i = 0; i < sizeof(values)/sizeof(values[0]); ++i) {
        int64_t input = values[i], wanted;
        Pair test = subTwo(input);
        int over = __builtin_sub_overflow(input, 2, &wanted);
        assert(test.value == wanted && test.overflow == (over ? 6 : 2));
        test = negativePage(input);
        over = __builtin_add_overflow(input, -4096, &wanted);
        assert(test.value == wanted && test.overflow == (over ? 6 : 2));
        test = sharedOverflow(input);
        over = __builtin_sub_overflow(input, -1, &wanted);
        assert(test.value == over && test.overflow == (over ? 6 : 2));
        for (unsigned j = 0; j < sizeof(values)/sizeof(values[0]); ++j) {
            int64_t a = values[i], b = values[j], x;
            Pair p = checkedAdd(a, b);
            assert(p.overflow == __builtin_add_overflow(a, b, &x) && p.value == x);
            assert(taggedAdd(a, b) == (p.overflow ? -7 : (x | 1)));
            assert(comparedAdd(a, b) == (p.overflow ? -7 : (x < 0)));
            p = checkedSub(a, b);
            assert(p.overflow == __builtin_sub_overflow(a, b, &x) && p.value == x);
            p = checkedMul(a, b);
            assert(p.overflow == __builtin_mul_overflow(a, b, &x) && p.value == x);
        }
    }
    puts("Machine-code execution passed");
}
