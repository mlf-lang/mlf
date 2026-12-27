#include "mlf_runtime.h"
#include <assert.h>
#include <stdint.h>
#include <stdio.h>

#define SAMPLES(F) \
    F(1, 0, 1) F(2, 0, 2) F(3, 0, 3) F(4, 0, 4) F(5, 0, 7) F(6, 0, 8) \
    F(7, 1, 2) F(8, 2, 2) F(9, 3, 4) F(10, 6, 2) F(11, 7, 2) F(12, 9, 2) \
    F(13, 3, 59) F(14, 0, 63) F(15, 1, 65) F(16, 9, 60) F(17, 0, 228) \
    F(18, 62, 2) F(19, 1, 1) F(20, 0, 4)
#define DECLARE(i, w, n) extern MlfValue *make_##i(MlfValue **);
SAMPLES(DECLARE)

enum { MAX_ARGS = 228 };
static int count, order[MAX_ARGS];

static MlfValue *enter(MlfEnv *env, MlfValue *ignored) {
    (void)ignored;
    /* Collect inside the generated worker's first demand, while its frame is live. */
    if (count == 0) mlf_gc_collect();
    MlfValue *value = mlf_env_get(env, 0);
    assert(count < MAX_ARGS);
    order[count++] = (int)mlf_int_to_double(value);
    return value;
}

static void exercise(MlfValue *(*make)(MlfValue **), int width, int arity, int batch) {
    MlfValue *args[MAX_ARGS] = {0};
    const int total = width + arity;
    MlfRoots roots;
    mlf_roots_enter(&roots, MAX_ARGS, args);
    count = 0;
    for (int i = 0; i < total; ++i) {
        MlfEnv *env = mlf_env_new(1);
        mlf_env_set(env, 0, mlf_box_int64(i));
        args[i] = mlf_thunk(enter, env);
    }
    MlfValue *fn = make(args);
    /* In ABI v10 the WHNF handle follows the packed header. */
    uint8_t tag = *((const uint8_t *)fn - 8);
    assert(tag == (!width && arity >= 2 && arity <= 4 ? 41 : 5));
    for (int i = 0; i < width; ++i) args[i] = NULL;
    for (int i = width; i < total; ) {
        assert(!count);
        int n = total - i < batch ? total - i : batch;
        if (n == 4) fn = mlf_apply4(fn, args[i], args[i+1], args[i+2], args[i+3]);
        else if (n == 3) fn = mlf_apply3(fn, args[i], args[i+1], args[i+2]);
        else if (n == 2) fn = mlf_apply2(fn, args[i], args[i+1]);
        else fn = mlf_apply1(fn, args[i]);
        for (int j = 0; j < n; ++j) args[i+j] = NULL;
        i += n;
        if (i < total && i >= total / 2 && i - n < total / 2) mlf_gc_collect();
    }
    assert(count == (total == 1 ? 1 : 2));
    assert(order[0] == total - 1 && (total == 1 || order[1] == 0));
    for (int i = 0; i < total; ++i) {
        MlfValue *field = mlf_field(fn, i);
        if (i == 0 || i == total - 1) assert(field == mlf_box_int64(i));
        assert(mlf_int_to_double(mlf_force(field)) == i);
    }
    assert(count == total);
    mlf_roots_leave(&roots);
}

int main(int argc, char **argv) {
    mlf_set_args(argc, argv);
    for (int batch = 1; batch <= 4; ++batch) {
#define RUN(i, w, n) exercise(make_##i, w, n, batch);
        SAMPLES(RUN)
    }
    puts("curried workers passed");
    return 0;
}
