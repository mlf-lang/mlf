#include "mlf_runtime.h"
#include <assert.h>
#include <gc/gc.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

#ifdef MLF_ALLOCATION_AUDIT
static unsigned constructed;
void mlf_bench_constructed_node(int64_t identity) {
    assert(identity == 17);
    ++constructed;
}
#endif

static unsigned single_hits;
static unsigned multi_hits;
static unsigned thunk_hits;

static MlfValue *add2_step2(MlfEnv *env, MlfValue *b) {
    ++single_hits;
    MlfValue *base = mlf_env_get(env, 0);
    MlfValue *a = mlf_env_get(env, 1);
    return mlf_add_int(mlf_add_int(base, a), b);
}

static MlfValue *add2_step1(MlfEnv *env, MlfValue *a) {
    ++single_hits;
    MlfEnv *next = mlf_env_new(2);
    mlf_env_set(next, 0, mlf_env_get(env, 0));
    mlf_env_set(next, 1, a);
    return mlf_closure(add2_step2, next);
}

static MlfValue *add2_multi(MlfEnv *env, MlfValue *const *args) {
    ++multi_hits;
    MlfValue *base = mlf_env_get(env, 0);
    return mlf_add_int(mlf_add_int(base, args[0]), args[1]);
}

static const MlfMultiDesc add2_desc = { 2, add2_multi };

static MlfValue *make_add2(MlfValue *base) {
    MlfEnv *env = mlf_env_new(1);
    mlf_env_set(env, 0, base);
    return mlf_closure_multi(add2_step1, env, &add2_desc);
}

/* Arity-2 closure returning another arity-2 CLOSURE_MULTI for over-saturation. */
static MlfValue *curried4_inner_single(MlfEnv *env, MlfValue *c) {
    ++single_hits;
    MlfValue *a = mlf_env_get(env, 0);
    MlfValue *b = mlf_env_get(env, 1);
    return make_add2(mlf_add_int(mlf_add_int(a, b), c));
}

static MlfValue *curried4_outer_step2(MlfEnv *env, MlfValue *b) {
    ++single_hits;
    return make_add2(mlf_add_int(mlf_env_get(env, 0), b));
}

static MlfValue *curried4_outer_step1(MlfEnv *env, MlfValue *a) {
    (void)env;
    ++single_hits;
    MlfEnv *next = mlf_env_new(1);
    mlf_env_set(next, 0, a);
    return mlf_closure(curried4_outer_step2, next);
}

static MlfValue *curried4_outer_multi(MlfEnv *env, MlfValue *const *args) {
    (void)env;
    ++multi_hits;
    return make_add2(mlf_add_int(args[0], args[1]));
}

static const MlfMultiDesc curried4_outer_desc = { 2, curried4_outer_multi };

/* Arity-5 closure for mlf_apply_n multi-argument path. */
static MlfValue *sum5_multi(MlfEnv *env, MlfValue *const *args) {
    (void)env;
    ++multi_hits;
    MlfValue *acc = mlf_integer("0");
    for (int i = 0; i < 5; ++i) acc = mlf_add_int(acc, args[i]);
    return acc;
}

static MlfValue *sum5_single_unused(MlfEnv *env, MlfValue *arg) {
    (void)env;
    (void)arg;
    ++single_hits;
    return mlf_integer("-1");
}

static const MlfMultiDesc sum5_desc = { 5, sum5_multi };

static MlfValue *lazy_first_multi(MlfEnv *env, MlfValue *const *args) {
    (void)env;
    ++multi_hits;
    return args[0];
}

static const MlfMultiDesc lazy_first_desc = { 2, lazy_first_multi };

static MlfValue *thunk_returning_add2(MlfEnv *env, MlfValue *arg) {
    (void)arg;
    ++thunk_hits;
    return make_add2(mlf_env_get(env, 0));
}

static MlfValue *poison_thunk(MlfEnv *env, MlfValue *arg) {
    (void)env;
    (void)arg;
    return mlf_force(NULL);
}

/* Allocate across mlf_apply_n under aggressive GC to confirm stack rooting. */
static MlfValue *gc_stress_multi(MlfEnv *env, MlfValue *const *args) {
    (void)env;
    ++multi_hits;
    GC_gcollect();
    MlfValue *acc = mlf_integer("0");
    for (int i = 0; i < 6; ++i) {
        MlfValue *s = mlf_string("payload", 7);
        (void)s;
        acc = mlf_add_int(acc, args[i]);
    }
    GC_gcollect();
    return acc;
}

static const MlfMultiDesc gc_stress_desc = { 6, gc_stress_multi };

static const MlfMultiDesc bad_arity_desc = { 1, add2_multi };

int main(int argc, char **argv) {
    mlf_require_runtime_v6_abi();
    assert(sizeof(MlfMultiDesc) == 16);
    const char *mode = argc >= 2 ? argv[1] : "success";
    if (!strcmp(mode, "null-desc")) {
        (void)mlf_closure_multi(add2_step1, NULL, NULL);
        return 99;
    }
    if (!strcmp(mode, "bad-arity")) {
        (void)mlf_closure_multi(add2_step1, NULL, &bad_arity_desc);
        return 99;
    }
    if (!strcmp(mode, "non-function")) {
        (void)mlf_apply2(mlf_integer("7"), mlf_integer("1"), mlf_integer("2"));
        return 99;
    }
    if (!strcmp(mode, "null-args")) {
        (void)mlf_apply_n(make_add2(mlf_integer("1")), 2, NULL);
        return 99;
    }
    if (!strcmp(mode, "null-env")) {
        (void)mlf_apply_env(make_add2(mlf_integer("1")), NULL);
        return 99;
    }
    assert(!strcmp(mode, "success"));

    /* 1. CLOSURE_MULTI is WHNF for mlf_peek and mlf_force. */
    MlfValue *f = make_add2(mlf_integer("10"));
    assert(mlf_peek(f) == f);
    assert(mlf_force(f) == f);

    /* 2. Saturated mlf_apply2 uses fast multi entry, zero single-step hits. */
    single_hits = 0;
    multi_hits = 0;
    MlfValue *r = mlf_apply2(f, mlf_integer("20"), mlf_integer("12"));
    assert(r == mlf_integer("42"));
    assert(multi_hits == 1 && single_hits == 0);

    /* 3. Legacy single-argument mlf_application / apply() remains compatible. */
    single_hits = 0;
    multi_hits = 0;
    MlfValue *pap = mlf_force(mlf_application(f, mlf_integer("5")));
    assert(mlf_peek(pap) == pap);
    assert(mlf_force(mlf_application(pap, mlf_integer("7"))) == mlf_integer("22"));
    assert(mlf_force(mlf_application(pap, mlf_integer("15"))) == mlf_integer("30"));
    assert(single_hits == 3 && multi_hits == 0);

    /* 4. Under-saturated mlf_apply1 produces reusable PAP. */
    single_hits = 0;
    multi_hits = 0;
    MlfValue *pap1 = mlf_apply1(f, mlf_integer("100"));
    assert(mlf_apply1(pap1, mlf_integer("1")) == mlf_integer("111"));
    assert(mlf_apply1(pap1, mlf_integer("2")) == mlf_integer("112"));
    assert(single_hits == 3 && multi_hits == 0);

    /* 5. Over-saturated mlf_apply4 chains two arity-2 CLOSURE_MULTI entries. */
    single_hits = 0;
    multi_hits = 0;
    MlfValue *c4 = mlf_closure_multi(curried4_outer_step1, NULL, &curried4_outer_desc);
    MlfValue *r4 = mlf_apply4(c4, mlf_integer("1"), mlf_integer("2"),
                              mlf_integer("3"), mlf_integer("4"));
    assert(r4 == mlf_integer("10"));
    assert(multi_hits == 2 && single_hits == 0);

    /* 6. Thunked callee is forced before multi-dispatch; unused lazy arg is not forced. */
    single_hits = 0;
    multi_hits = 0;
    thunk_hits = 0;
    MlfEnv *tenv = mlf_env_new(1);
    mlf_env_set(tenv, 0, mlf_integer("30"));
    MlfValue *thunk_f = mlf_thunk(thunk_returning_add2, tenv);
    assert(mlf_apply2(thunk_f, mlf_integer("5"), mlf_integer("7")) == mlf_integer("42"));
    assert(thunk_hits == 1 && multi_hits == 1 && single_hits == 0);

    MlfValue *lazy_first = mlf_closure_multi(curried4_inner_single, NULL, &lazy_first_desc);
    MlfValue *poison = mlf_thunk(poison_thunk, NULL);
    assert(mlf_apply2(lazy_first, mlf_integer("99"), poison) == mlf_integer("99"));

    /* 7. mlf_apply5, mlf_apply_env, and mlf_apply_n for arity 5 and GC-stressed arity 6. */
    single_hits = 0;
    multi_hits = 0;
    MlfValue *s5 = mlf_closure_multi(sum5_single_unused, NULL, &sum5_desc);
    assert(mlf_apply5(s5, mlf_integer("1"), mlf_integer("2"), mlf_integer("3"),
                      mlf_integer("4"), mlf_integer("5")) == mlf_integer("15"));
    assert(multi_hits == 1 && single_hits == 0);

    MlfValue *a5[5] = {
        mlf_integer("1"), mlf_integer("2"), mlf_integer("3"),
        mlf_integer("4"), mlf_integer("5")
    };
    assert(mlf_apply_n(s5, 5, a5) == mlf_integer("15"));
    assert(multi_hits == 2 && single_hits == 0);

    MlfValue *gc6 = mlf_closure_multi(sum5_single_unused, NULL, &gc_stress_desc);
    MlfValue *a6[6] = {
        mlf_integer("10"), mlf_integer("20"), mlf_integer("30"),
        mlf_integer("40"), mlf_integer("50"), mlf_integer("60")
    };
    assert(mlf_apply_n(gc6, 6, a6) == mlf_integer("210"));

    /* Heap-backed mlf_apply_env keeps all 6 heap-boxed arguments rooted across explicit GCs
     * and scrubs its private slots afterwards. */
    single_hits = 0;
    multi_hits = 0;
    MlfEnv *env6 = mlf_env_new(6);
    mlf_env_set(env6, 0, mlf_integer("4611686018427387904"));
    mlf_env_set(env6, 1, mlf_integer("-4611686018427387905"));
    mlf_env_set(env6, 2, mlf_integer("4611686018427387910"));
    mlf_env_set(env6, 3, mlf_integer("-4611686018427387906"));
    mlf_env_set(env6, 4, mlf_integer("4611686018427387920"));
    mlf_env_set(env6, 5, mlf_integer("-4611686018427387907"));
    MlfValue *env6_res = mlf_apply_env(gc6, env6);
    /* Sum: (4-5) + (10-6) + (20-7) = -1 + 4 + 13 = 16 */
    assert(env6_res == mlf_integer("16"));
    assert(multi_hits == 1 && single_hits == 0);

    /* Packed-function mlf_apply_env(NULL, env) stores callee in slot 0 and args in slots 1..n. */
    single_hits = 0;
    multi_hits = 0;
    MlfEnv *packed7 = mlf_env_new(7);
    mlf_env_set(packed7, 0, gc6);
    mlf_env_set(packed7, 1, mlf_integer("4611686018427387904"));
    mlf_env_set(packed7, 2, mlf_integer("-4611686018427387905"));
    mlf_env_set(packed7, 3, mlf_integer("4611686018427387910"));
    mlf_env_set(packed7, 4, mlf_integer("-4611686018427387906"));
    mlf_env_set(packed7, 5, mlf_integer("4611686018427387920"));
    mlf_env_set(packed7, 6, mlf_integer("-4611686018427387907"));
    MlfValue *packed7_res = mlf_apply_env(NULL, packed7);
    assert(packed7_res == mlf_integer("16"));
    assert(multi_hits == 1 && single_hits == 0);

    /* 8. Fallback for PRIMITIVE (ADD_INT = 8) and CONSTRUCTOR (arity 3). */
    assert(mlf_apply2(mlf_primitive(8), mlf_integer("19"), mlf_integer("23")) == mlf_integer("42"));
    MlfValue *triple = mlf_apply3(mlf_constructor(17, 3),
                                  mlf_integer("10"), mlf_integer("12"), mlf_integer("20"));
    assert(mlf_tag(triple) == 17);
    assert(mlf_field(triple, 0) == mlf_integer("10"));
    assert(mlf_field(triple, 1) == mlf_integer("12"));
    assert(mlf_field(triple, 2) == mlf_integer("20"));

    /* 9. Zero-argument mlf_apply_n simply forces the value. */
    assert(mlf_apply_n(thunk_f, 0, NULL) == mlf_force(thunk_f));

#ifdef MLF_ALLOCATION_AUDIT
    assert(constructed == 1);
#endif
    puts("runtime multi-apply: CLOSURE_MULTI, mlf_apply1..4, mlf_apply_n and fallbacks passed");
    return 0;
}
