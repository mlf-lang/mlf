#include "mlf_runtime.h"
#include <stdint.h>
#include <stdio.h>
#include <string.h>

extern MlfValue *mlf_entry(void);
extern MlfValue *mlf_large_frame(void);

extern uint64_t mlf_live_fp(MlfValue *, double, double, MlfValue *);
static unsigned entered;
static MlfValue *collect(MlfEnv *env, MlfValue *arg) {
    (void)env;
    (void)arg;
    ++entered;
    mlf_gc_collect();
    return (MlfValue *)(uintptr_t)29;
}

static int live_fp(void) {
    const uint64_t bits[] = {UINT64_C(0x8000000000000000), UINT64_C(0x7ff8000000003c51)};
    double x[2];
    memcpy(x, bits, sizeof(x));
    for (unsigned i = 0; i < 2; ++i) {
        MlfValue *thunk = mlf_thunk_new(collect, 0);
        uint64_t before = mlf_gc_major_count();
        if (mlf_live_fp(thunk, x[0], x[1], (MlfValue *)(uintptr_t)(29 + 2 * i)) != bits[i])
            return 0;
        if (entered != i + 1 || mlf_gc_major_count() <= before) return 0;
    }
    return 1;
}

int main(int argc, char **argv) {
    mlf_set_args(argc, argv);
    (void)mlf_gc_major_count();
    if ((uintptr_t)mlf_large_frame() != 29) return 2;
    uintptr_t result = (uintptr_t)mlf_entry();
    if (result != 29) return 1;
    if (!live_fp()) return 3;
    puts("29");
    return 0;
}
