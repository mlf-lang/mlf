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
extern int64_t multiSiteCold(int64_t, int64_t, int64_t, int64_t, int64_t, int64_t);
extern int64_t cyclicColdLoop(int64_t, int64_t);
extern int64_t volatileLeafX64(int64_t, int64_t, int64_t, int64_t);
extern int64_t prB3d2ZeroConst(int64_t, double);
extern int64_t prB3d2BranchOverflowSubMin(int64_t);
extern int64_t prB3d2BranchOverflowMulUnfused(int64_t, int64_t);
extern int64_t prB3d2OverflowFlagSecondUse(int64_t);
extern int64_t prB3d2SelectAliases(int64_t, int64_t, int64_t);
extern int64_t prB3d2SelectPredAlias(int64_t, int64_t, int64_t);
extern int64_t prB3d2DeferredNoRedirect(int64_t, int64_t);
extern int64_t prB3d2AllocaEdgeDense(void);
extern int64_t prB3d2AllocaEdgeSparse(void);
extern int64_t guarded(int64_t, int64_t, int64_t, int64_t, int64_t, int64_t (*)(int64_t, int64_t));
extern int64_t exchange(int64_t, int64_t, int64_t);
typedef struct { int64_t value, overflow; } Pair;
extern int64_t taggedAdd(int64_t, int64_t);
extern int64_t comparedAdd(int64_t, int64_t);
#ifdef _WIN32
extern int64_t subTwo(int64_t, int64_t *);
extern int64_t negativePage(int64_t, int64_t *);
extern int64_t sharedOverflow(int64_t, int64_t *);
extern int64_t checkedAdd(int64_t, int64_t, int64_t *);
extern int64_t checkedSub(int64_t, int64_t, int64_t *);
extern int64_t checkedMul(int64_t, int64_t, int64_t *);
static Pair callSubTwo(int64_t x) { Pair p; p.value = subTwo(x, &p.overflow); return p; }
static Pair callNegativePage(int64_t x) { Pair p; p.value = negativePage(x, &p.overflow); return p; }
static Pair callSharedOverflow(int64_t x) { Pair p; p.value = sharedOverflow(x, &p.overflow); return p; }
static Pair callCheckedAdd(int64_t a, int64_t b) { Pair p; p.value = checkedAdd(a, b, &p.overflow); return p; }
static Pair callCheckedSub(int64_t a, int64_t b) { Pair p; p.value = checkedSub(a, b, &p.overflow); return p; }
static Pair callCheckedMul(int64_t a, int64_t b) { Pair p; p.value = checkedMul(a, b, &p.overflow); return p; }
#else
extern Pair subTwo(int64_t), negativePage(int64_t), sharedOverflow(int64_t);
extern Pair checkedAdd(int64_t, int64_t);
extern Pair checkedSub(int64_t, int64_t);
extern Pair checkedMul(int64_t, int64_t);
static Pair callSubTwo(int64_t x) { return subTwo(x); }
static Pair callNegativePage(int64_t x) { return negativePage(x); }
static Pair callSharedOverflow(int64_t x) { return sharedOverflow(x); }
static Pair callCheckedAdd(int64_t a, int64_t b) { return checkedAdd(a, b); }
static Pair callCheckedSub(int64_t a, int64_t b) { return checkedSub(a, b); }
static Pair callCheckedMul(int64_t a, int64_t b) { return checkedMul(a, b); }
#endif
extern int64_t win64MixedArgs(int64_t, double, int64_t, double, int64_t, double, int64_t, double);
extern int64_t win64BigFrame(int64_t);
int64_t hostWin64Mixed(int64_t a, double b, int64_t c, double d, int64_t e, double f, int64_t g, double h) {
    assert(a == 11 && b == 4.5 && c == 20 && d == 12.5 && e == 30 && f == 1.5 && g == 40 && h == 7.5);
    return a + c + e + g + (int64_t)(b + d + f + h);
}

extern int64_t terminalSwap(int64_t, int64_t);
extern int64_t terminalLocal(int64_t, int64_t);
int64_t hostRead(const int64_t *p, int64_t b) { return p[1] - b; }

extern int64_t indirectSwap(int64_t, int64_t, int64_t (*)(int64_t, int64_t));
extern int64_t aliasEdge(int64_t (*)(int64_t, int64_t), uint8_t);
extern int64_t guardOne(int64_t);
extern int64_t guardOriginal(int64_t);
extern int64_t guardShared(int64_t);
static int calls;
static int coldCalls;
int64_t mlf_add_int(int64_t a, int64_t b) {
    ++coldCalls;
    return a + b;
}
int64_t mlf_sub_int(int64_t a, int64_t b) {
    ++coldCalls;
    return a - b;
}
int64_t mlf_eq_int(int64_t a, int64_t b) {
    ++coldCalls;
    return a + b * 2;
}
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
extern uint64_t *sparseBump(uint64_t);
extern uint64_t stackBump1(uint64_t);
extern int64_t rbpSixLive(int64_t, int64_t, int64_t, int64_t, int64_t, int64_t);
extern int64_t storeImmCheck(uint8_t *);
extern uint64_t pressureBump(uint64_t);
extern int64_t rcxAcrossBump(int64_t, int64_t, int64_t, int64_t);
extern int64_t nanOrdered(double, double);
struct Nursery {
    uint64_t *cursor, *limit, *base, *bits;
} mlf_nursery_fast;

static void bump_checks(void) {
    _Alignas(16) uint64_t space[512] = {0};
    uint64_t bits[4] = {13, 11, 9, 7};
    uint64_t snap_space[512];
    uint64_t snap_bits[4];
    struct Nursery snap_nursery;
    memcpy(snap_space, space, sizeof(space));
    memcpy(snap_bits, bits, sizeof(bits));
    memcpy(&snap_nursery, &mlf_nursery_fast, sizeof(snap_nursery));
    assert(pressureBump(10) == 0);
    assert(memcmp(space, snap_space, sizeof(space)) == 0);
    assert(memcmp(bits, snap_bits, sizeof(bits)) == 0);
    assert(memcmp(&mlf_nursery_fast, &snap_nursery, sizeof(snap_nursery)) == 0);
    assert(sharedBump(space) == space && space[0] == 268 && space[1] == 1);
    mlf_nursery_fast = (struct Nursery){space + 254, space + 512, space, bits};
    memcpy(snap_space, space, sizeof(space));
    memcpy(snap_bits, bits, sizeof(bits));
    memcpy(&snap_nursery, &mlf_nursery_fast, sizeof(snap_nursery));
    assert(pressureBump(10) == 0); // first start at bit 63
    assert(memcmp(space, snap_space, sizeof(space)) == 0);
    assert(memcmp(bits, snap_bits, sizeof(bits)) == 0);
    assert(memcmp(&mlf_nursery_fast, &snap_nursery, sizeof(snap_nursery)) == 0);
    mlf_nursery_fast.cursor = space + 508;
    mlf_nursery_fast.limit = space + 510;
    memcpy(snap_space, space, sizeof(space));
    memcpy(snap_bits, bits, sizeof(bits));
    memcpy(&snap_nursery, &mlf_nursery_fast, sizeof(snap_nursery));
    assert(pressureBump(10) == 0);
    assert(memcmp(space, snap_space, sizeof(space)) == 0);
    assert(memcmp(bits, snap_bits, sizeof(bits)) == 0);
    assert(memcmp(&mlf_nursery_fast, &snap_nursery, sizeof(snap_nursery)) == 0);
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
#if defined(__x86_64__)
    // Inverted cursor > limit (canonical same-block pointers): x86_64 lea+cmp+ja rejects
    // without unsigned underflow (Arm64 lowerBump is out of scope for PR-B3d-1).
    memset(space, 0, sizeof(space));
    bits[0] = 13; bits[1] = 11; bits[2] = 9; bits[3] = 7;
    mlf_nursery_fast = (struct Nursery){space + 20, space + 10, space, bits};
    memcpy(snap_space, space, sizeof(space));
    snap_space[0] = 268; // sharedBump block 1 pre-bump header store to arg0.
    snap_space[1] = 1;   // sharedBump block 1 pre-bump field store to arg0.
    memcpy(snap_bits, bits, sizeof(bits));
    memcpy(&snap_nursery, &mlf_nursery_fast, sizeof(snap_nursery));
    assert(sharedBump(space) == space);
    assert(memcmp(space, snap_space, sizeof(space)) == 0);
    assert(memcmp(bits, snap_bits, sizeof(bits)) == 0);
    assert(memcmp(&mlf_nursery_fast, &snap_nursery, sizeof(snap_nursery)) == 0);
#else
    memset(space, 0, sizeof(space));
    bits[0] = 13; bits[1] = 11; bits[2] = 9; bits[3] = 7;
#endif
    // sparseBump (Register d, bytes=48, mask=5): zero, (x86_64 inverted), short by 16B, bit 62 fail, bit 61 ok, exact fit.
    mlf_nursery_fast = (struct Nursery){0};
    memcpy(snap_space, space, sizeof(space));
    memcpy(snap_bits, bits, sizeof(bits));
    memcpy(&snap_nursery, &mlf_nursery_fast, sizeof(snap_nursery));
    assert(sparseBump(21) == NULL);
    assert(memcmp(space, snap_space, sizeof(space)) == 0);
    assert(memcmp(bits, snap_bits, sizeof(bits)) == 0);
    assert(memcmp(&mlf_nursery_fast, &snap_nursery, sizeof(snap_nursery)) == 0);
#if defined(__x86_64__)
    mlf_nursery_fast = (struct Nursery){space + 20, space + 10, space, bits};
    memcpy(snap_space, space, sizeof(space));
    memcpy(snap_bits, bits, sizeof(bits));
    memcpy(&snap_nursery, &mlf_nursery_fast, sizeof(snap_nursery));
    assert(sparseBump(21) == NULL);
    assert(memcmp(space, snap_space, sizeof(space)) == 0);
    assert(memcmp(bits, snap_bits, sizeof(bits)) == 0);
    assert(memcmp(&mlf_nursery_fast, &snap_nursery, sizeof(snap_nursery)) == 0);
#endif
    mlf_nursery_fast = (struct Nursery){space + 508, space + 512, space, bits};
    memcpy(snap_space, space, sizeof(space));
    memcpy(snap_bits, bits, sizeof(bits));
    memcpy(&snap_nursery, &mlf_nursery_fast, sizeof(snap_nursery));
    assert(sparseBump(21) == NULL);
    assert(memcmp(space, snap_space, sizeof(space)) == 0);
    assert(memcmp(bits, snap_bits, sizeof(bits)) == 0);
    assert(memcmp(&mlf_nursery_fast, &snap_nursery, sizeof(snap_nursery)) == 0);
    mlf_nursery_fast = (struct Nursery){space + 252, space + 512, space, bits};
    memcpy(snap_space, space, sizeof(space));
    memcpy(snap_bits, bits, sizeof(bits));
    memcpy(&snap_nursery, &mlf_nursery_fast, sizeof(snap_nursery));
    assert(sparseBump(21) == NULL);
    assert(memcmp(space, snap_space, sizeof(space)) == 0);
    assert(memcmp(bits, snap_bits, sizeof(bits)) == 0);
    assert(memcmp(&mlf_nursery_fast, &snap_nursery, sizeof(snap_nursery)) == 0);
    mlf_nursery_fast.cursor = space + 250;
    assert(sparseBump(21) == space + 250);
    assert(mlf_nursery_fast.cursor == space + 256 && bits[1] == (11 | (UINT64_C(5) << 61)));
    assert(space[250] == 41 && space[251] == 21 && space[252] == 0 && space[253] == 0 && space[254] == 268 && space[255] == 21);
    mlf_nursery_fast.cursor = space + 506;
    mlf_nursery_fast.limit = space + 512;
    assert(sparseBump(22) == space + 506);
    assert(mlf_nursery_fast.cursor == space + 512 && bits[3] == (7 | (UINT64_C(5) << 61)));
    assert(space[506] == 41 && space[507] == 22 && space[508] == 0 && space[509] == 0 && space[510] == 268 && space[511] == 22);
    // stackBump1 (Stack off, bytes=16, mask=1): zero, (x86_64 inverted), short by 16B, bit 63 ok, exact fit.
    memset(space, 0, sizeof(space));
    bits[1] = 11; bits[3] = 7;
    mlf_nursery_fast = (struct Nursery){0};
    memcpy(snap_space, space, sizeof(space));
    memcpy(snap_bits, bits, sizeof(bits));
    memcpy(&snap_nursery, &mlf_nursery_fast, sizeof(snap_nursery));
    assert(stackBump1(10) == 0);
    assert(memcmp(space, snap_space, sizeof(space)) == 0);
    assert(memcmp(bits, snap_bits, sizeof(bits)) == 0);
    assert(memcmp(&mlf_nursery_fast, &snap_nursery, sizeof(snap_nursery)) == 0);
#if defined(__x86_64__)
    mlf_nursery_fast = (struct Nursery){space + 20, space + 10, space, bits};
    memcpy(snap_space, space, sizeof(space));
    memcpy(snap_bits, bits, sizeof(bits));
    memcpy(&snap_nursery, &mlf_nursery_fast, sizeof(snap_nursery));
    assert(stackBump1(10) == 0);
    assert(memcmp(space, snap_space, sizeof(space)) == 0);
    assert(memcmp(bits, snap_bits, sizeof(bits)) == 0);
    assert(memcmp(&mlf_nursery_fast, &snap_nursery, sizeof(snap_nursery)) == 0);
#endif
    mlf_nursery_fast = (struct Nursery){space + 510, space + 510, space, bits};
    memcpy(snap_space, space, sizeof(space));
    memcpy(snap_bits, bits, sizeof(bits));
    memcpy(&snap_nursery, &mlf_nursery_fast, sizeof(snap_nursery));
    assert(stackBump1(10) == 0);
    assert(memcmp(space, snap_space, sizeof(space)) == 0);
    assert(memcmp(bits, snap_bits, sizeof(bits)) == 0);
    assert(memcmp(&mlf_nursery_fast, &snap_nursery, sizeof(snap_nursery)) == 0);
    mlf_nursery_fast = (struct Nursery){space + 254, space + 512, space, bits};
    assert(stackBump1(10) == 1372);
    assert(mlf_nursery_fast.cursor == space + 256 && bits[1] == (11 | (UINT64_C(1) << 63)));
    assert(space[254] == 268 && space[255] == 10);
    mlf_nursery_fast.cursor = space + 510;
    assert(stackBump1(10) == 1372);
    assert(mlf_nursery_fast.cursor == space + 512 && bits[3] == (7 | (UINT64_C(1) << 63)));
    // StoreImm normalization and IEEE-754 bit preservation.
    _Alignas(16) uint8_t sbuf[96];
    memset(sbuf, 0xaa, sizeof(sbuf));
    assert(storeImmCheck(sbuf) == 1);
    uint64_t u64;
    uint32_t u32;
    uint16_t u16;
    double d;
    memcpy(&u64, sbuf + 0, 8); assert(u64 == 0);
    memcpy(&u64, sbuf + 8, 8); assert(u64 == UINT64_MAX);
    memcpy(&u64, sbuf + 16, 8); assert(u64 == UINT64_C(0x7fffffff));
    memcpy(&u64, sbuf + 24, 8); assert(u64 == UINT64_C(0xffffffff80000000));
    memcpy(&u64, sbuf + 32, 8); assert(u64 == UINT64_C(0x0000000080000000));
    memcpy(&u64, sbuf + 40, 8); assert(u64 == UINT64_C(0x00000000ffffffff));
    memcpy(&d, sbuf + 48, 8); assert(d == 0.0 && !signbit(d));
    memcpy(&d, sbuf + 56, 8); assert(d == 0.0 && signbit(d));
    memcpy(&d, sbuf + 64, 8); assert(isnan(d));
    memcpy(&u32, sbuf + 72, 4); assert(u32 == 0xdeadbeefU);
    memcpy(&u16, sbuf + 76, 2); assert(u16 == 0xbeefU);
    assert(sbuf[78] == 0xfeU);
    assert(sbuf[79] == 0U && sbuf[80] == 1U && sbuf[81] == 1U && sbuf[82] == 0xaaU);
    assert(nanOrdered(NAN, NAN) == 0);
    assert(nanOrdered(NAN, 1.0) == 0);
    assert(nanOrdered(1.0, NAN) == 0);
    assert(nanOrdered(-0.0, 0.0) == 1);
    assert(nanOrdered(1.0, 2.0) == 2);
    assert(nanOrdered(2.0, 1.0) == 0);
    mlf_nursery_fast = (struct Nursery){0};
}

#if defined(_WIN32) && defined(__x86_64__)
static int64_t call_big_frame_checking_xmm(int64_t arg, const uint64_t *exp, uint64_t *obs) {
    int64_t ret;
    void *fn = (void *)win64BigFrame;
    __asm__ volatile(
        "movups 0(%[exp]), %%xmm6\n\t"
        "movups 16(%[exp]), %%xmm7\n\t"
        "movups 32(%[exp]), %%xmm8\n\t"
        "movups 48(%[exp]), %%xmm9\n\t"
        "movups 64(%[exp]), %%xmm10\n\t"
        "movups 80(%[exp]), %%xmm11\n\t"
        "movups 96(%[exp]), %%xmm12\n\t"
        "movups 112(%[exp]), %%xmm13\n\t"
        "movups 128(%[exp]), %%xmm14\n\t"
        "movups 144(%[exp]), %%xmm15\n\t"
        "movq %%rsp, %%r10\n\t"
        "andq $-16, %%rsp\n\t"
        "subq $48, %%rsp\n\t"
        "movq %%r10, 32(%%rsp)\n\t"
        "movq %[obs], 40(%%rsp)\n\t"
        "movq %[arg], %%rcx\n\t"
        "call *%[fn]\n\t"
        "movq 40(%%rsp), %%r10\n\t"
        "movq 32(%%rsp), %%rsp\n\t"
        "movups %%xmm6, 0(%%r10)\n\t"
        "movups %%xmm7, 16(%%r10)\n\t"
        "movups %%xmm8, 32(%%r10)\n\t"
        "movups %%xmm9, 48(%%r10)\n\t"
        "movups %%xmm10, 64(%%r10)\n\t"
        "movups %%xmm11, 80(%%r10)\n\t"
        "movups %%xmm12, 96(%%r10)\n\t"
        "movups %%xmm13, 112(%%r10)\n\t"
        "movups %%xmm14, 128(%%r10)\n\t"
        "movups %%xmm15, 144(%%r10)\n\t"
        : "=a"(ret)
        : [arg] "r"(arg), [exp] "r"(exp), [obs] "r"(obs), [fn] "r"(fn)
        : "rcx", "rdx", "r8", "r9", "r10", "r11",
          "xmm0", "xmm1", "xmm2", "xmm3", "xmm4", "xmm5",
          "xmm6", "xmm7", "xmm8", "xmm9", "xmm10", "xmm11", "xmm12", "xmm13", "xmm14", "xmm15",
          "cc", "memory");
    return ret;
}

static double call_floats_checking_xmm(double x, int64_t n, const uint64_t *exp, uint64_t *obs) {
    register double r0 __asm__("xmm0") = x;
    void *fn = (void *)floats;
    __asm__ volatile(
        "movups 0(%[exp]), %%xmm6\n\t"
        "movups 16(%[exp]), %%xmm7\n\t"
        "movups 32(%[exp]), %%xmm8\n\t"
        "movups 48(%[exp]), %%xmm9\n\t"
        "movups 64(%[exp]), %%xmm10\n\t"
        "movups 80(%[exp]), %%xmm11\n\t"
        "movups 96(%[exp]), %%xmm12\n\t"
        "movups 112(%[exp]), %%xmm13\n\t"
        "movups 128(%[exp]), %%xmm14\n\t"
        "movups 144(%[exp]), %%xmm15\n\t"
        "movq %%rsp, %%r10\n\t"
        "andq $-16, %%rsp\n\t"
        "subq $48, %%rsp\n\t"
        "movq %%r10, 32(%%rsp)\n\t"
        "movq %[obs], 40(%%rsp)\n\t"
        "movq %[n], %%rdx\n\t"
        "call *%[fn]\n\t"
        "movq 40(%%rsp), %%r10\n\t"
        "movq 32(%%rsp), %%rsp\n\t"
        "movups %%xmm6, 0(%%r10)\n\t"
        "movups %%xmm7, 16(%%r10)\n\t"
        "movups %%xmm8, 32(%%r10)\n\t"
        "movups %%xmm9, 48(%%r10)\n\t"
        "movups %%xmm10, 64(%%r10)\n\t"
        "movups %%xmm11, 80(%%r10)\n\t"
        "movups %%xmm12, 96(%%r10)\n\t"
        "movups %%xmm13, 112(%%r10)\n\t"
        "movups %%xmm14, 128(%%r10)\n\t"
        "movups %%xmm15, 144(%%r10)\n\t"
        : "+x"(r0)
        : [n] "r"(n), [exp] "r"(exp), [obs] "r"(obs), [fn] "r"(fn)
        : "rax", "rcx", "rdx", "r8", "r9", "r10", "r11",
          "xmm1", "xmm2", "xmm3", "xmm4", "xmm5",
          "xmm6", "xmm7", "xmm8", "xmm9", "xmm10", "xmm11", "xmm12", "xmm13", "xmm14", "xmm15",
          "cc", "memory");
    return r0;
}
#endif

#if defined(__x86_64__) && !defined(_WIN32)
#ifdef __APPLE__
#define MLF_CSYM(name) "_" #name
#define MLF_ELF_FN_TYPE(name)
#define MLF_ELF_FN_SIZE(name)
#else
#define MLF_CSYM(name) #name
#define MLF_ELF_FN_TYPE(name) ".type " #name ", @function\n\t"
#define MLF_ELF_FN_SIZE(name) ".size " #name ", .-" #name "\n\t"
#endif
extern int64_t call_rbp_six_live_checking_rbp(uint64_t sentinel, uint64_t *obs_out);
__asm__(
    ".text\n\t"
    ".p2align 4\n\t"
    ".globl " MLF_CSYM(call_rbp_six_live_checking_rbp) "\n\t"
    MLF_ELF_FN_TYPE(call_rbp_six_live_checking_rbp)
    MLF_CSYM(call_rbp_six_live_checking_rbp) ":\n\t"
    "pushq %rbp\n\t"
    "pushq %rsi\n\t"
    "subq $8, %rsp\n\t"
    "movq %rdi, %rbp\n\t"
    "movq $10, %rdi\n\t"
    "movq $20, %rsi\n\t"
    "movq $30, %rdx\n\t"
    "movq $40, %rcx\n\t"
    "movq $50, %r8\n\t"
    "movq $60, %r9\n\t"
    "call " MLF_CSYM(rbpSixLive) "\n\t"
    "addq $8, %rsp\n\t"
    "popq %rsi\n\t"
    "movq %rbp, (%rsi)\n\t"
    "popq %rbp\n\t"
    "ret\n\t"
    MLF_ELF_FN_SIZE(call_rbp_six_live_checking_rbp)
);
#endif

static void win64_abi_checks(void) {
    assert(win64MixedArgs(10, 1.5, 20, 3.0, 30, 5.0, 40, 7.5) == 127);
    assert(win64BigFrame(100) == 44 + 111 + 122 + 144);
#if defined(_WIN32) && defined(__x86_64__)
    // Verify all 128 bits of Win64 non-volatile XMM6..XMM15 survive NCG calls.
    uint64_t expected[20];
    uint64_t observed[20];
    for (int i = 0; i < 20; ++i) expected[i] = UINT64_C(0x1122334455667700) + (uint64_t)i * 17;
    memset(observed, 0, sizeof(observed));
    assert(call_big_frame_checking_xmm(100, expected, observed) == 44 + 111 + 122 + 144);
    assert(memcmp(expected, observed, sizeof(expected)) == 0);
    memset(observed, 0, sizeof(observed));
    assert(call_floats_checking_xmm(1.0, 16, expected, observed) == -1.375);
    assert(memcmp(expected, observed, sizeof(expected)) == 0);
#endif
}

typedef double FPCalls(uint64_t *, double, double, double, int64_t);
extern FPCalls fpDefer, fpNormal, fpHot;
static unsigned fp_calls;
static uint64_t fp_args[2][2];

double mlf_lt_int(double a, double b) {
    assert(fp_calls < 2);
    memcpy(fp_args[fp_calls], &a, 8);
    memcpy(fp_args[fp_calls++] + 1, &b, 8);
    return a;
}

double hostFPHot(double a, double b) {
    return mlf_lt_int(a, b);
}

static void check_fp(FPCalls *run) {
    const uint64_t bits[] = {UINT64_C(0x8000000000000000),
                             UINT64_C(0x7ff8000000003c51),
                             UINT64_C(0x0000000000000001)};
    double x[3], result;
    uint64_t out[3] = {0};
    memcpy(x, bits, sizeof(x));
    fp_calls = 0;
    result = run(out, x[0], x[1], x[2], 1);
    assert(!fp_calls && !memcmp(&result, bits, 8));
    result = run(out, x[0], x[1], x[2], 0);
    assert(fp_calls == 2 && !memcmp(&result, bits + 1, 8));
    assert(!memcmp(out, bits, sizeof(bits)));
    assert(fp_args[0][0] == bits[1] && fp_args[0][1] == bits[0]);
    assert(fp_args[1][0] == bits[0] && fp_args[1][1] == bits[2]);
}

extern double fpTwiceL(double), fpTwiceR(double), fpTimesOne(double), fpPlusZero(double);
extern double fpHalf(double), fpNegHalf(double), fpTiny(double), fpBig(double);
extern double fpHuge(double), fpThree(double), fpShared(double);
extern int64_t fpLT(double, double), fpEq(double, double), fpSelf(double, double);
extern int64_t fpZeroStep(int64_t);

static void same_double(double actual, double expected) {
    assert(memcmp(&actual, &expected, sizeof(double)) == 0);
}

static void check_fp_literals(void) {
    static const uint64_t bits[] = {
        0, UINT64_C(0x8000000000000000), 1, 3, UINT64_C(0x8000000000000001),
        UINT64_C(0x000fffffffffffff), UINT64_C(0x0010000000000000),
        UINT64_C(0x3ff0000000000000), UINT64_C(0xbff0000000000000),
        UINT64_C(0x7fefffffffffffff), UINT64_C(0xffefffffffffffff),
        UINT64_C(0x7ff0000000000000), UINT64_C(0xfff0000000000000),
        UINT64_C(0x7ff8123456789abc), UINT64_C(0xfff8000000000042),
        UINT64_C(0x7ff0000000000042)
    };
    volatile double two = 2.0, neg = -2.0, three = 3.0, one = 1.0, zero = 0.0;
    volatile double tiny = 0x1p-1022, big = 0x1p1022, huge = 0x1p1023, step = 0.01;
    for (size_t i = 0; i < sizeof(bits) / sizeof(*bits); ++i) {
        double x;
        memcpy(&x, bits + i, sizeof(x));
        same_double(fpTwiceL(x), two * x);
        same_double(fpTwiceR(x), x * two);
        same_double(fpTimesOne(x), x * one);
        same_double(fpPlusZero(x), x + zero);
        same_double(fpHalf(x), x / two);
        same_double(fpNegHalf(x), x / neg);
        same_double(fpTiny(x), x / tiny);
        same_double(fpBig(x), x / big);
        same_double(fpHuge(x), x / huge);
        same_double(fpThree(x), x / three);
        same_double(fpShared(x), (x + step) - step);
        for (size_t j = 0; j < sizeof(bits) / sizeof(*bits); ++j) {
            double y;
            memcpy(&y, bits + j, sizeof(y));
            assert(fpEq(x, y) == (x == y));
            assert(fpLT(x, y) == (x < y));
            assert(fpSelf(x, y) == !isnan(x));
            assert(nanOrdered(x, y) == (x == y) + 2 * (x < y));
        }
    }
    assert(fpZeroStep(INT64_MIN) == INT64_MIN && fpZeroStep(INT64_MAX) == INT64_MAX);
}

extern void integer_matrix(void);
extern void divConstants(int64_t, int64_t *);
extern void divMin(int64_t, int64_t *);
extern void divMinusOne(int64_t, int64_t *);

static void checkSignedDiv(void) {
    static const int64_t inputs[] = {
        INT64_MIN, INT64_MIN + 1, INT64_MIN + 2, -(INT64_C(1) << 62),
        -279937, -279936, -279935, -139968, -61, -60, -59, -10, -7, -3, -2, -1,
        0, 1, 2, 3, 7, 10, 59, 60, 61, 139968, 279935, 279936, 279937,
        INT64_C(1) << 62, INT64_MAX - 1, INT64_MAX
    };
#define BOTH(d) (d), -(d)
    static const int64_t divisors[] = {
        1, BOTH(2), BOTH(4), BOTH(8), BOTH(64), BOTH(INT64_C(1) << 31),
        BOTH(INT64_C(1) << 32), BOTH(INT64_C(1) << 62), BOTH(3), BOTH(5),
        BOTH(7), BOTH(9), BOTH(10), BOTH(60), BOTH(139968), BOTH(279936),
        BOTH(INT32_MAX), BOTH(INT64_C(2147483649)), BOTH((INT64_C(1) << 62) - 1),
        BOTH((INT64_C(1) << 62) + 1), BOTH(INT64_MAX)
    };
#undef BOTH
    enum { count = sizeof divisors / sizeof divisors[0] };
    for (size_t i = 0; i < sizeof inputs / sizeof inputs[0]; ++i) {
        volatile int64_t x = inputs[i];
        int64_t results[2 * count];
        divConstants(x, results);
        for (size_t j = 0; j < count; ++j) {
            volatile int64_t d = divisors[j];
            assert(results[2 * j] == x / d);
            assert(results[2 * j + 1] == x % d);
        }
        volatile int64_t d = INT64_MIN;
        divMin(x, results);
        assert(results[0] == x / d && results[1] == x % d);
        if (x != INT64_MIN) {
            d = -1;
            divMinusOne(x, results);
            assert(results[0] == x / d && results[1] == x % d);
        }
    }
}

extern int64_t dualNineShapes(uint64_t *, uint64_t, uint64_t, int64_t, int64_t, double, double);
extern int64_t dualSwapFF(double, double, uint64_t *);
extern int64_t dualLitFF(int64_t, uint64_t *);
extern int64_t dualSpillFF(const double *, uint64_t *);
extern double dualDeferFF(uint64_t *, double, double, double, int64_t);
extern double dualDeferGcF(uint64_t *, uint64_t, double, double, int64_t);
extern double dualColdSaveMix(uint64_t *, double, double, double, int64_t);
extern int64_t dualTailChecks(double, double, uint64_t *);

#if defined(_WIN32) && defined(__x86_64__)
static int64_t call_dual_spill_checking_xmm(const double *inp, uint64_t *out, const uint64_t *exp, uint64_t *obs) {
    int64_t ret;
    void *fn = (void *)dualSpillFF;
    __asm__ volatile(
        "movups 0(%[exp]), %%xmm6\n\t"
        "movups 16(%[exp]), %%xmm7\n\t"
        "movups 32(%[exp]), %%xmm8\n\t"
        "movups 48(%[exp]), %%xmm9\n\t"
        "movups 64(%[exp]), %%xmm10\n\t"
        "movups 80(%[exp]), %%xmm11\n\t"
        "movups 96(%[exp]), %%xmm12\n\t"
        "movups 112(%[exp]), %%xmm13\n\t"
        "movups 128(%[exp]), %%xmm14\n\t"
        "movups 144(%[exp]), %%xmm15\n\t"
        "movq %%rsp, %%r10\n\t"
        "andq $-16, %%rsp\n\t"
        "subq $48, %%rsp\n\t"
        "movq %%r10, 32(%%rsp)\n\t"
        "movq %[obs], 40(%%rsp)\n\t"
        "movq %[inp], %%rcx\n\t"
        "movq %[out], %%rdx\n\t"
        "call *%[fn]\n\t"
        "movq 40(%%rsp), %%r10\n\t"
        "movq 32(%%rsp), %%rsp\n\t"
        "movups %%xmm6, 0(%%r10)\n\t"
        "movups %%xmm7, 16(%%r10)\n\t"
        "movups %%xmm8, 32(%%r10)\n\t"
        "movups %%xmm9, 48(%%r10)\n\t"
        "movups %%xmm10, 64(%%r10)\n\t"
        "movups %%xmm11, 80(%%r10)\n\t"
        "movups %%xmm12, 96(%%r10)\n\t"
        "movups %%xmm13, 112(%%r10)\n\t"
        "movups %%xmm14, 128(%%r10)\n\t"
        "movups %%xmm15, 144(%%r10)\n\t"
        : "=a"(ret)
        : [inp] "r"(inp), [out] "r"(out), [exp] "r"(exp), [obs] "r"(obs), [fn] "r"(fn)
        : "rcx", "rdx", "r8", "r9", "r10", "r11",
          "xmm0", "xmm1", "xmm2", "xmm3", "xmm4", "xmm5",
          "xmm6", "xmm7", "xmm8", "xmm9", "xmm10", "xmm11", "xmm12", "xmm13", "xmm14", "xmm15",
          "cc", "memory");
    return ret;
}
#endif

static void check_stage3b_dual_fp(void) {
    /* 1. All 9 symmetric {LGc, LI64, LF64} x {LGc, LI64, LF64} shapes */
    const uint64_t g0 = UINT64_C(0x1111111111111111);
    const uint64_t g1 = UINT64_C(0x2222222222222223);
    const int64_t i0 = 1000, i1 = -2000;
    const uint64_t fb0 = UINT64_C(0x8000000000000000); /* -0.0 */
    const uint64_t fb1 = UINT64_C(0x7ff8000000003c51); /* quiet NaN */
    double f0 = 0.0, f1 = 0.0;
    memcpy(&f0, &fb0, sizeof(f0));
    memcpy(&f1, &fb1, sizeof(f1));
    uint64_t out18[18] = {0};
    assert(dualNineShapes(out18, g0, g1, i0, i1, f0, f1) == 18);
    assert(out18[0] == g1 && out18[1] == g0);
    assert((int64_t)out18[2] == i0 + 11 && out18[3] == g0);
    assert(out18[4] == g1 && (int64_t)out18[5] == i1 + 13);
    assert((int64_t)out18[6] == i0 + 17 && (int64_t)out18[7] == i1 + 19);
    assert(out18[8] == g0 && out18[9] == fb0);
    assert(out18[10] == fb1 && out18[11] == g1);
    assert((int64_t)out18[12] == i0 + 23 && out18[13] == fb0);
    assert(out18[14] == fb1 && (int64_t)out18[15] == i1 + 29);
    assert(out18[16] == fb0 && out18[17] == fb1);

    /* 2. 2-cycle swap D0<->D1 / XMM0<->XMM1 */
    uint64_t swapOut[4] = {0};
    assert(dualSwapFF(f0, f1, swapOut) == 4);
    assert(swapOut[0] == fb1 && swapOut[1] == fb0 && swapOut[2] == fb0 && swapOut[3] == fb1);

    /* 3. Bit-exact float literal returns (+0.0, -0.0, imm8, non-imm8, subnormal, +-Inf, qNaN) */
    const uint64_t expectedLits[6][2] = {
        {UINT64_C(0x0000000000000000), UINT64_C(0x8000000000000000)},
        {UINT64_C(0x3ff0000000000000), UINT64_C(0xbfc0000000000000)},
        {UINT64_C(0x403f000000000000), UINT64_C(0x4040000000000000)},
        {UINT64_C(0x3ff0000000000001), UINT64_C(0x0000000000000001)},
        {UINT64_C(0x000fffffffffffff), UINT64_C(0x7ff0000000000000)},
        {UINT64_C(0xfff0000000000000), UINT64_C(0x7ff8000000003c51)}
    };
    for (int64_t idx = 0; idx < 6; ++idx) {
        uint64_t lo[2] = {123, 456};
        assert(dualLitFF(idx, lo) == 2);
        assert(lo[0] == expectedLits[idx][0] && lo[1] == expectedLits[idx][1]);
    }

    /* 4. Stack-spilled LF64 receive & return (+ Win64 XMM6..XMM15 preservation) */
    double inp16[16];
    uint64_t inpBits[16];
    for (int i = 0; i < 16; ++i) {
        inp16[i] = (double)(i + 1) * 1.25;
        memcpy(&inpBits[i], &inp16[i], sizeof(uint64_t));
    }
    uint64_t spillOut[18] = {0};
#if defined(_WIN32) && defined(__x86_64__)
    uint64_t expXmm[20], obsXmm[20];
    for (int i = 0; i < 20; ++i) expXmm[i] = UINT64_C(0x55aa33cc11223300) + (uint64_t)i * 29;
    memset(obsXmm, 0, sizeof(obsXmm));
    assert(call_dual_spill_checking_xmm(inp16, spillOut, expXmm, obsXmm) == 18);
    assert(memcmp(expXmm, obsXmm, sizeof(expXmm)) == 0);
#else
    assert(dualSpillFF(inp16, spillOut) == 18);
#endif
    for (int i = 0; i < 16; ++i) assert(spillOut[i] == inpBits[i]);
    double expR0 = inp16[1] + inp16[14], expR1 = inp16[0] + inp16[15];
    uint64_t expR0b = 0, expR1b = 0;
    memcpy(&expR0b, &expR0, 8);
    memcpy(&expR1b, &expR1, 8);
    assert(spillOut[16] == expR0b && spillOut[17] == expR1b);

    /* 5. DeferSingle transient frames & cold-call FP caller-save mixing private dual-return */
    const uint64_t cbits[3] = {UINT64_C(0x8000000000000000), UINT64_C(0x7ff8000000003c51), UINT64_C(0x0000000000000001)};
    double cx[3];
    memcpy(cx, cbits, sizeof(cx));
    uint64_t deferOut[6] = {0};
    double dr = dualDeferFF(deferOut, cx[0], cx[1], cx[2], 1);
    assert(memcmp(&dr, &cbits[0], 8) == 0);
    dr = dualDeferFF(deferOut, cx[0], cx[1], cx[2], 0);
    assert(memcmp(&dr, &cbits[0], 8) == 0);
    assert(deferOut[0] == cbits[0] && deferOut[1] == cbits[1] && deferOut[2] == cbits[2]);
    assert(deferOut[3] == cbits[0] && deferOut[4] == cbits[1]);

    memset(deferOut, 0, sizeof(deferOut));
    dr = dualDeferGcF(deferOut, g0, cx[0], cx[1], 1);
    assert(memcmp(&dr, &cbits[0], 8) == 0);
    dr = dualDeferGcF(deferOut, g0, cx[0], cx[1], 0);
    assert(memcmp(&dr, &cbits[1], 8) == 0);
    assert(deferOut[0] == g0 && deferOut[1] == cbits[0] && deferOut[2] == cbits[1] && deferOut[3] == cbits[1]);

    memset(deferOut, 0, sizeof(deferOut));
    fp_calls = 0;
    dr = dualColdSaveMix(deferOut, cx[0], cx[1], cx[2], 1);
    assert(fp_calls == 0 && memcmp(&dr, &cbits[0], 8) == 0);
    dr = dualColdSaveMix(deferOut, cx[0], cx[1], cx[2], 0);
    assert(fp_calls == 1 && memcmp(&dr, &cbits[1], 8) == 0);
    assert(deferOut[0] == cbits[0] && deferOut[1] == cbits[1] && deferOut[2] == cbits[2]);
    assert(deferOut[3] == cbits[0] && deferOut[4] == cbits[1] && deferOut[5] == cbits[0]);
    assert(fp_args[0][0] == cbits[0] && fp_args[0][1] == cbits[2]);

    /* 6. True tail call, LAlloca demoted tail call, and excess-stack-args demoted tail call */
    uint64_t tailOut[6] = {0};
    assert(dualTailChecks(f0, f1, tailOut) == 6);
    assert(tailOut[0] == fb1 && tailOut[1] == fb0);
    assert(tailOut[2] == fb1 && tailOut[3] == fb0);
    assert(tailOut[4] == fb1 && tailOut[5] == fb0);
}

int main(void) {
    checkSignedDiv();
    check_stage3b_dual_fp();
    uint64_t words[66] = {43, 18, [62] = 3, [65] = 5};
    assert(pairWords(words, 71, 92) == 25);
    assert(words[62] == 3 && words[63] == 71 && words[64] == 92 && words[65] == 5);
    bump_checks();
    win64_abi_checks();
    assert(mixedDispatch(combineDispatch, 8.75, 3) == 97);
    assert(mixedDispatch(combineDispatch, 8.75, 4) == 85);
    check_fp(fpDefer);
    check_fp(fpNormal);
    check_fp(fpHot);
    check_fp_literals();
    integer_matrix();
    extended();
    assert(branchCall(4, 10) == 14 && calls == 1);
    assert(branchCall(7, 10) == -6 && calls == 1);
    assert(guarded(2, 3, 7, 11, 19, NULL) == 14 && calls == 1);
    assert(guarded(2, 3, 7, 11, 19, hostCall) == 13 && calls == 2);
    assert(callLoop(3, 4) == 43 && calls == 6);
    assert(multiSiteCold(5, 10, 20, 1, 2, 3) == 35 && coldCalls == 0);
    assert(multiSiteCold(0, 10, 20, 1, 2, 3) == 54 && coldCalls == 2);
    {
        int64_t acc = 7;
        for (int64_t n = 20; n > 0; --n) {
            acc = ((n & 3) == 0) ? (n + acc * 2) : (n + acc);
        }
        assert(cyclicColdLoop(20, 7) == acc && coldCalls == 7);
    }
    assert(volatileLeafX64(11, 22, 33, 44) == 149);
    {
        double sample = 3.5;
        int64_t sample_bits = 0;
        memcpy(&sample_bits, &sample, sizeof(sample_bits));
        assert(prB3d2ZeroConst(0, sample) == 0);
        assert(prB3d2ZeroConst(42, sample) == 42 + sample_bits);
        assert(prB3d2SelectAliases(10, 20, 77) == 87);
        assert(prB3d2SelectAliases(20, 10, 77) == 20);
        assert(prB3d2SelectAliases(15, 15, 77) == 30);
        assert(prB3d2SelectPredAlias(0, 111, 222) == 222);
        assert(prB3d2SelectPredAlias(5, 111, 222) == 111);
        assert(prB3d2BranchOverflowSubMin(0) == INT64_C(2147483648));
        assert(prB3d2BranchOverflowSubMin(INT64_MAX) == -1);
        assert(prB3d2BranchOverflowSubMin(INT64_MAX - INT64_C(2147483648)) == INT64_MAX);
        assert(prB3d2BranchOverflowSubMin(INT64_MAX - INT64_C(2147483647)) == -1);
        assert(prB3d2BranchOverflowSubMin(INT64_MIN) == INT64_MIN + INT64_C(2147483648));
        assert(prB3d2BranchOverflowMulUnfused(10, 20) == 201);
        assert(prB3d2BranchOverflowMulUnfused(INT64_MAX, 2) == -7);
        assert(prB3d2OverflowFlagSecondUse(10) == 17);
        assert(prB3d2OverflowFlagSecondUse(INT64_MAX) == 1);
        assert(prB3d2AllocaEdgeDense() == 7);
        assert(prB3d2AllocaEdgeSparse() == 7);
        int calls_before = calls;
        assert(prB3d2DeferredNoRedirect(0, 42) == 42 && calls == calls_before);
        assert(prB3d2DeferredNoRedirect(5, 42) == 66 && calls == calls_before + 1);
        calls = calls_before;
    }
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
        Pair test = callSubTwo(input);
        int over = __builtin_sub_overflow(input, 2, &wanted);
        assert(test.value == wanted && test.overflow == (over ? 6 : 2));
        test = callNegativePage(input);
        over = __builtin_add_overflow(input, -4096, &wanted);
        assert(test.value == wanted && test.overflow == (over ? 6 : 2));
        test = callSharedOverflow(input);
        over = __builtin_sub_overflow(input, -1, &wanted);
        assert(test.value == over && test.overflow == (over ? 6 : 2));
        for (unsigned j = 0; j < sizeof(values)/sizeof(values[0]); ++j) {
            int64_t a = values[i], b = values[j], x;
            Pair p = callCheckedAdd(a, b);
            assert(p.overflow == __builtin_add_overflow(a, b, &x) && p.value == x);
            assert(taggedAdd(a, b) == (p.overflow ? -7 : (x | 1)));
            assert(comparedAdd(a, b) == (p.overflow ? -7 : (x < 0)));
            p = callCheckedSub(a, b);
            assert(p.overflow == __builtin_sub_overflow(a, b, &x) && p.value == x);
            p = callCheckedMul(a, b);
            assert(p.overflow == __builtin_mul_overflow(a, b, &x) && p.value == x);
        }
    }
    {
        int64_t rbp_calls_before = calls;
        int64_t got = rbpSixLive(10, 20, 30, 40, 50, 60);
        assert(got == 140 && calls == rbp_calls_before + 1);
#if defined(__x86_64__) && !defined(_WIN32)
        // Verify SysV64 callee-save preservation of arbitrary sentinel in %rbp.
        uint64_t sentinel = UINT64_C(0xCAFEBABE12345678);
        uint64_t observed = 0;
        int64_t asm_got = call_rbp_six_live_checking_rbp(sentinel, &observed);
        assert(asm_got == 140 && observed == sentinel && calls == rbp_calls_before + 2);
#endif
    }
    puts("Machine-code execution passed");
}
