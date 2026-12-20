// Deliberately use fixed-width C operations independent of the instruction
// encoder. Values are passed in x0/x1 or d0/d1 under the normal platform ABI.
#include <assert.h>
#include <limits.h>
#include <math.h>
#include <stdint.h>
#include <string.h>

typedef uint64_t U;
typedef int64_t I;
U referenceCall(U x) { return x * 3 + 7; }

static U reverse(U n) {
  U result = 0;
  for (int i = 0; i < 64; ++i) {
    result = (result << 1) | (n & 1);
    n >>= 1;
  }
  return result;
}

static void integers(U x, U y) {
#define CHECK(name, expected) do { \
    extern U probe_##name(U, U); \
    assert(probe_##name(x, y) == (U)(expected)); \
  } while (0)
  I signedX = (I)x, signedY = (I)y;
  I unused;
  CHECK(sum, x + y);
  CHECK(scale, x + (y << 3));
  CHECK(scaleWord, (uint32_t)(x + (y << 31)));
  CHECK(difference, x - y);
  CHECK(overflow, __builtin_add_overflow(signedX, signedY, &unused));
  CHECK(borrow, x < y);
  CHECK(sumCarry, x + 4096 < x);
  CHECK(subOverflow, signedX == INT64_MIN);
  CHECK(wordSub, (uint32_t)(x - y));
  CHECK(smaller, signedX < signedY ? x : y);
  CHECK(bitAnd, x & y);
  CHECK(bitOr, x | y);
  CHECK(bitXor, x ^ y);
  CHECK(bitTest, !!(x & y));
  CHECK(andMask, x & 0x00ff00ff00ff00ffULL);
  CHECK(orMask, x | 0xfffffffffffffff0ULL);
  CHECK(rotateMask, (uint32_t)x ^ 0x83838383u);
  CHECK(signBit, x >> 63);
  CHECK(wide, 0xabcdedcbffff4567ULL);
  CHECK(mul, x * y);
  CHECK(high, ((__int128)signedX * signedY) >> 64);
  I rem = !y ? signedX :
    (signedX == INT64_MIN && signedY == -1) ? 0 : signedX % signedY;
  CHECK(rem, rem);
  CHECK(divide, y ? x / y : 0);
  CHECK(left, x << (y & 63));
  CHECK(right, x >> (y & 63));
  CHECK(signedRight, signedX >> (y & 63));
  CHECK(leftWord, (uint32_t)x << 17);
  CHECK(rightWord, (uint32_t)x >> 7);
  CHECK(signedTop, signedX >> 63);
  CHECK(low12, (x >> 16) & 4095);
  CHECK(signed12, (I)(x << 36) >> 52);
  CHECK(leading, x ? __builtin_clzll(x) : 64);
  CHECK(bitswap, reverse(x));
  CHECK(pop, __builtin_popcountll(x));
  CHECK(tested, (x >> 63) && (x & 8));
  CHECK(largeFrame, x);
  CHECK(memory, (x & 0xff00) | (y & 255) | ((y & 65535) << 16) | (y << 32));
  CHECK(narrow, (U)(uint32_t)x + ((x >> 32) & 65535) + (x >> 56));
  CHECK(pairs, y - x);
  CHECK(dataBitcast, x);
  CHECK(tail, referenceCall(x));
  CHECK(indirectTail, referenceCall(x));
  CHECK(indirectCall, referenceCall(x));
  extern U probe_count(U);
  assert(probe_count(x & 255) == (x & 255));
  extern double probe_fromInt(I);
  assert(probe_fromInt(signedX) == (double)signedX);
#undef CHECK
}

static int same(double x, double y) {
  return (isnan(x) && isnan(y)) || !memcmp(&x, &y, sizeof(x));
}

static void floating(double x, double y) {
#define CHECK(name, expected) do { \
    extern double probe_##name(double, double); \
    assert(same(probe_##name(x, y), (expected))); \
  } while (0)
  CHECK(floatFrame, y - x);
  CHECK(floatAdd, x + y);
  CHECK(floatSub, x - y);
  CHECK(floatMul, x * y);
  CHECK(floatDiv, x / y);
  CHECK(floatNeg, -x);
  CHECK(floatSqrt, sqrt(x));
  CHECK(floatLess, x < y ? x : y);
  extern I probe_toInt(double);
  if (x >= -0x1p63 && x < 0x1p63) assert(probe_toInt(x) == (I)x);
#undef CHECK
}

static U next(U x) { return x * 6364136223846793005ULL + 1442695040888963407ULL; }

int main(void) {
  const U edge[] = {0, 1, 2, 63, 64, UINT64_MAX, INT64_MAX, (U)INT64_MIN,
                    0x8000000000000008ULL, 0xaaaaaaaaaaaaaaaaULL, 0x5555555555555555ULL};
  const double fp[] = {0, -0.0, 0x1p-1074, 2.5, -3.75, 0x1p52, 0x1p63,
                       -0x1p63, INFINITY, -INFINITY, NAN};
  for (unsigned i = 0; i < sizeof(edge) / sizeof(*edge); ++i)
    for (unsigned j = 0; j < sizeof(edge) / sizeof(*edge); ++j)
      integers(edge[i], edge[j]);
  for (unsigned i = 0; i < sizeof(fp) / sizeof(*fp); ++i)
    for (unsigned j = 0; j < sizeof(fp) / sizeof(*fp); ++j)
      floating(fp[i], fp[j]);
  U state = 31;
  for (int i = 0; i < 4096; ++i) {
    U x = next(state), y = next(x);
    state = y;
    integers(x, y);
    floating((double)(I)x / 9, (double)(I)y / 13);
  }
}
