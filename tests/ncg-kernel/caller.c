#include <stdint.h>
#include <stdio.h>

extern uint64_t strictIntBranch(int64_t, int64_t);

static int check(int64_t x, int64_t y) {
    uint64_t a = (uint64_t)x, b = (uint64_t)y;
    uint64_t expected = x < y ? (a + 1) * (b + 2) : a - b;
    uint64_t got = strictIntBranch(x, y);
    if (got == expected) return 0;
    fprintf(stderr, "input %lld %lld, expected %llu, got %llu\n", (long long)x,
            (long long)y, (unsigned long long)expected, (unsigned long long)got);
    return 1;
}

int main(void) {
    static const int64_t edges[] = { INT64_MIN, -2, -1, 0, 1, 2, INT64_MAX };
    for (unsigned i = 0; i < 7; ++i)
        for (unsigned j = 0; j < 7; ++j)
            if (check(edges[i], edges[j])) return 1;
    uint64_t x = 13;
    for (int i = 0; i < 10000; ++i) {
        uint64_t y = x * UINT64_C(6364136223846793005) + 1;
        if (check((int64_t)x, (int64_t)y)) return 1;
        x = y;
    }
    puts("10049 RuntimeIR branch checks passed");
    return 0;
}
