#include "mlf_runtime.h"
#include <stdint.h>
#include <stdio.h>
#include <string.h>

extern MlfValue *mlf_entry(void);
extern MlfValue *mlf_large_frame(void);

extern uint64_t mlf_live_fp(MlfValue *, double, double, MlfValue *);
extern MlfValue *mlf_dual_gc_f64(MlfValue *, double, MlfValue *, MlfValue *, uint64_t *);
extern MlfValue *mlf_dual_f64_gc(double, MlfValue *, MlfValue *, MlfValue *, uint64_t *);
extern MlfValue *mlf_dual_gc_i64(MlfValue *, int64_t, MlfValue *, MlfValue *, uint64_t *);
extern int64_t mlf_dual_f64_f64(double, double, MlfValue *, MlfValue *, uint64_t *);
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

static int dual_fp_gc(void) {
    /* Bit patterns that would immediately fail MLF_GC_VERIFY=2 or corrupt if
     * misclassified into gc_bitmap/ptr_bitmap: -0.0, qNaN, min subnormal,
     * and an aligned heap-like non-pointer pattern. */
    const uint64_t patterns[] = {
        UINT64_C(0x8000000000000000),
        UINT64_C(0x7ff8000000003c51),
        UINT64_C(0x0000000000000001),
        UINT64_C(0x0000000000001008)
    };
    MlfValue *roots[3] = {NULL, NULL, NULL};
    MlfRoots frame;
    for (unsigned i = 0; i < 4; ++i) {
        double d0 = 0.0, d1 = 0.0;
        uint64_t b0 = patterns[i];
        uint64_t b1 = patterns[(i + 1) & 3];
        memcpy(&d0, &b0, sizeof(d0));
        memcpy(&d1, &b1, sizeof(d1));
        MlfValue *f0 = (MlfValue *)(uintptr_t)((2 * (i + 10)) | 1);
        MlfValue *f1 = (MlfValue *)(uintptr_t)((2 * (i + 50)) | 1);

        /* 1. [LGc, LF64] across callee GC + caller GC (nursery evacuation) */
        roots[0] = roots[1] = roots[2] = NULL;
        mlf_roots_enter(&frame, 3, roots);
        roots[0] = mlf_constructor2(7 + (int64_t)i, f0, f1);
        roots[1] = mlf_thunk_new(collect, 0);
        roots[2] = mlf_thunk_new(collect, 0);
        MlfValue *obj = roots[0], *t1 = roots[1], *t2 = roots[2];
        mlf_roots_leave(&frame);
        uint64_t out_bits = 0, maj_before = mlf_gc_major_count();
        unsigned ent_before = entered;
        MlfValue *res = mlf_dual_gc_f64(obj, d0, t1, t2, &out_bits);
        if (out_bits != b0) return 0;
        if (entered != ent_before + 2 || mlf_gc_major_count() < maj_before + 2) return 0;
        if (mlf_tag(res) != (int64_t)(7 + i) || mlf_field(res, 0) != f0 || mlf_field(res, 1) != f1) return 0;

        /* 2. [LF64, LGc] across callee GC + caller GC */
        roots[0] = roots[1] = roots[2] = NULL;
        mlf_roots_enter(&frame, 3, roots);
        roots[0] = mlf_constructor2(11 + (int64_t)i, f1, f0);
        roots[1] = mlf_thunk_new(collect, 0);
        roots[2] = mlf_thunk_new(collect, 0);
        obj = roots[0]; t1 = roots[1]; t2 = roots[2];
        mlf_roots_leave(&frame);
        out_bits = 0; maj_before = mlf_gc_major_count(); ent_before = entered;
        res = mlf_dual_f64_gc(d1, obj, t1, t2, &out_bits);
        if (out_bits != b1) return 0;
        if (entered != ent_before + 2 || mlf_gc_major_count() < maj_before + 2) return 0;
        if (mlf_tag(res) != (int64_t)(11 + i) || mlf_field(res, 0) != f1 || mlf_field(res, 1) != f0) return 0;

        /* 3. [LGc, LI64] across callee GC + caller GC */
        roots[0] = roots[1] = roots[2] = NULL;
        mlf_roots_enter(&frame, 3, roots);
        roots[0] = mlf_constructor2(15 + (int64_t)i, f0, f1);
        roots[1] = mlf_thunk_new(collect, 0);
        roots[2] = mlf_thunk_new(collect, 0);
        obj = roots[0]; t1 = roots[1]; t2 = roots[2];
        mlf_roots_leave(&frame);
        out_bits = 0; maj_before = mlf_gc_major_count(); ent_before = entered;
        int64_t raw_i64 = (int64_t)(UINT64_C(0xdeadbeef00001008) + i * 16);
        res = mlf_dual_gc_i64(obj, raw_i64, t1, t2, &out_bits);
        if (out_bits != (uint64_t)raw_i64) return 0;
        if (entered != ent_before + 2 || mlf_gc_major_count() < maj_before + 2) return 0;
        if (mlf_tag(res) != (int64_t)(15 + i) || mlf_field(res, 0) != f0 || mlf_field(res, 1) != f1) return 0;

        /* 4. [LF64, LF64] swapped across callee GC + caller GC */
        roots[0] = roots[1] = roots[2] = NULL;
        mlf_roots_enter(&frame, 3, roots);
        roots[0] = mlf_thunk_new(collect, 0);
        roots[1] = mlf_thunk_new(collect, 0);
        t1 = roots[0]; t2 = roots[1];
        mlf_roots_leave(&frame);
        uint64_t out_pair[2] = {0, 0};
        maj_before = mlf_gc_major_count(); ent_before = entered;
        if (mlf_dual_f64_f64(d0, d1, t1, t2, out_pair) != 1) return 0;
        if (out_pair[0] != b1 || out_pair[1] != b0) return 0;
        if (entered != ent_before + 2 || mlf_gc_major_count() < maj_before + 2) return 0;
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
    if (!dual_fp_gc()) return 4;
    puts("29");
    return 0;
}
