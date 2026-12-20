// Independent C expectations for the arithmetic matrix and the original
// 21 x 21 arm64 codegen differential operand set.
#include <inttypes.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

typedef uint64_t U;
typedef U (*Binary)(U, U);

#define FIRST(F, p) F(p, 0) F(p, 1) F(p, 2) F(p, 3) F(p, 4) F(p, 5)
#define LONG(F, p) FIRST(F, p) F(p, 6) F(p, 7) F(p, 8) F(p, 9) F(p, 10)
#define ALL(F, p) LONG(F, p) F(p, 11) F(p, 12) F(p, 13) F(p, 14) F(p, 15) \
                  F(p, 16) F(p, 17) F(p, 18) F(p, 19) F(p, 20)
#define DECL(p, i) extern U p##_##i(U, U);
#define ROW(p, i) p##_##i,
ALL(DECL, alu8)
ALL(DECL, alu16)
ALL(DECL, alu32)
ALL(DECL, alu64)
LONG(DECL, imm0)
LONG(DECL, imm1)
LONG(DECL, imm2)
LONG(DECL, imm3)
FIRST(DECL, imm4)
FIRST(DECL, imm5)
FIRST(DECL, imm6)

static Binary arithmetic[4][21] = {
    {ALL(ROW, alu8)}, {ALL(ROW, alu16)}, {ALL(ROW, alu32)}, {ALL(ROW, alu64)}
};
static Binary immediates[7][11] = {
    {LONG(ROW, imm0)}, {LONG(ROW, imm1)}, {LONG(ROW, imm2)}, {LONG(ROW, imm3)},
    {FIRST(ROW, imm4)}, {FIRST(ROW, imm5)}, {FIRST(ROW, imm6)}
};

static U expected(int op, int width, U a, U b) {
    U mask = UINT64_MAX >> (64 - width);
    U x = a & mask, y = b & mask;
    int64_t sx = (int64_t)(x << (64 - width)) >> (64 - width);
    int64_t sy = (int64_t)(y << (64 - width)) >> (64 - width);
    int64_t divisor = (y | 1) & 127;
    unsigned shift = y & (width - 1);
    switch (op) {
        case 0: return (x + y) & mask;
        case 1: return (x - y) & mask;
        case 2: return (x * y) & mask;
        case 3: return x & y;
        case 4: return x | y;
        case 5: return x ^ y;
        case 6: return (U)(sx / divisor) & mask;
        case 7: return (U)(sx % divisor) & mask;
        case 8: return (x << shift) & mask;
        case 9: return x >> shift;
        case 10: return (U)(sx >> shift) & mask;
        case 11: return x == y ? 1337 : -703;
        case 12: return x != y ? 1337 : -703;
        case 13: return sx < sy ? 1337 : -703;
        case 14: return sx <= sy ? 1337 : -703;
        case 15: return sx > sy ? 1337 : -703;
        case 16: return sx >= sy ? 1337 : -703;
        case 17: return x < y ? 1337 : -703;
        case 18: return x <= y ? 1337 : -703;
        case 19: return x > y ? 1337 : -703;
        case 20: return x >= y ? 1337 : -703;
        default: abort();
    }
}

static void check(Binary fn, int op, int width, U a, U b) {
    U actual = fn(a, b), want = expected(op, width, a, b);
    if (actual != want) {
        fprintf(stderr, "op %d width %d [%016" PRIx64 ", %016" PRIx64 "] "
                "returned %016" PRIx64 ", expected %016" PRIx64 "\n",
                op, width, a, b, actual, want);
        abort();
    }
}

void integer_matrix(void) {
    U values[] = {0, 1, 2, 3, 4, 6, 7, 13, 17, 32, 64, 127, 128, 256,
                  0x8000000000000000ULL, 0x7fffffffffffffffULL,
                  0x123456789abcdef0ULL, -1, -3, -128, -2048};
    U constants[] = {0, 1, 3, 8, 31, 63, -1, -16, -29, 0x7fff0000, 1ULL << 63};
    int operations[] = {3, 4, 5, 2, 8, 9, 10};
    for (unsigned i = 0; i < sizeof(values) / sizeof(U); ++i) {
        for (unsigned j = 0; j < sizeof(values) / sizeof(U); ++j)
            for (int w = 0; w < 4; ++w)
                for (int op = 0; op < 21; ++op)
                    check(arithmetic[w][op], op, 8 << w, values[i], values[j]);
        for (int op = 0; op < 7; ++op)
            for (int k = 0; k < (op < 4 ? 11 : 6); ++k)
                check(immediates[op][k], operations[op], 64, values[i], constants[k]);
    }
}
