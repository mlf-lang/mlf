#include "mlf_runtime.h"
#include <assert.h>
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

static MlfValue *add2_multi(MlfEnv *env, MlfValue *a, MlfValue *b) {
    ++multi_hits;
    MlfValue *base = mlf_env_get(env, 0);
    return mlf_add_int(mlf_add_int(base, a), b);
}

static const MlfMultiDesc add2_desc = { 2, { .enter2 = add2_multi } };

static MlfValue *make_add2(MlfValue *base) {
    MlfEnv *env = mlf_env_new(1);
    mlf_env_set(env, 0, base);
    return mlf_closure_multi(add2_step1, env, &add2_desc);
}

/* Arity-3 CLOSURE_MULTI for exact, under-saturated, and over-saturated checks. */
static MlfValue *add3_step3(MlfEnv *env, MlfValue *c) {
    ++single_hits;
    MlfValue *a = mlf_env_get(env, 0);
    MlfValue *b = mlf_env_get(env, 1);
    return mlf_add_int(mlf_add_int(a, b), c);
}

static MlfValue *add3_step2(MlfEnv *env, MlfValue *b) {
    ++single_hits;
    MlfEnv *next = mlf_env_new(2);
    mlf_env_set(next, 0, mlf_env_get(env, 0));
    mlf_env_set(next, 1, b);
    return mlf_closure(add3_step3, next);
}

static MlfValue *add3_step1(MlfEnv *env, MlfValue *a) {
    (void)env;
    ++single_hits;
    MlfEnv *next = mlf_env_new(1);
    mlf_env_set(next, 0, a);
    return mlf_closure(add3_step2, next);
}

static MlfValue *add3_multi(MlfEnv *env, MlfValue *a, MlfValue *b, MlfValue *c) {
    (void)env;
    ++multi_hits;
    return mlf_add_int(mlf_add_int(a, b), c);
}

static const MlfMultiDesc add3_desc = { 3, { .enter3 = add3_multi } };

/* Arity-4 CLOSURE_MULTI with GC stress inside enter4. */
static MlfValue *sum4_step4(MlfEnv *env, MlfValue *d) {
    ++single_hits;
    MlfValue *s = mlf_add_int(mlf_env_get(env, 0), mlf_env_get(env, 1));
    return mlf_add_int(mlf_add_int(s, mlf_env_get(env, 2)), d);
}

static MlfValue *sum4_step3(MlfEnv *env, MlfValue *c) {
    ++single_hits;
    MlfEnv *next = mlf_env_new(3);
    mlf_env_set(next, 0, mlf_env_get(env, 0));
    mlf_env_set(next, 1, mlf_env_get(env, 1));
    mlf_env_set(next, 2, c);
    return mlf_closure(sum4_step4, next);
}

static MlfValue *sum4_step2(MlfEnv *env, MlfValue *b) {
    ++single_hits;
    MlfEnv *next = mlf_env_new(2);
    mlf_env_set(next, 0, mlf_env_get(env, 0));
    mlf_env_set(next, 1, b);
    return mlf_closure(sum4_step3, next);
}

static MlfValue *sum4_step1(MlfEnv *env, MlfValue *a) {
    (void)env;
    ++single_hits;
    MlfEnv *next = mlf_env_new(1);
    mlf_env_set(next, 0, a);
    return mlf_closure(sum4_step2, next);
}

static MlfValue *sum4_multi(MlfEnv *env, MlfValue *a, MlfValue *b, MlfValue *c, MlfValue *d) {
    (void)env;
    ++multi_hits;
    mlf_gc_collect();
    MlfValue *s = mlf_string("payload", 7);
    (void)s;
    MlfValue *acc = mlf_add_int(mlf_add_int(a, b), mlf_add_int(c, d));
    mlf_gc_collect();
    return acc;
}

static const MlfMultiDesc sum4_desc = { 4, { .enter4 = sum4_multi } };

/* Arity-2 closure returning another arity-2 CLOSURE_MULTI for over-saturation. */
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

static MlfValue *curried4_outer_multi(MlfEnv *env, MlfValue *a, MlfValue *b) {
    (void)env;
    ++multi_hits;
    return make_add2(mlf_add_int(a, b));
}

static const MlfMultiDesc curried4_outer_desc = { 2, { .enter2 = curried4_outer_multi } };

/* Arity-3 closure returning a 1-arg CLOSURE for arity-4 over-saturation. */
static MlfValue *add1_after3(MlfEnv *env, MlfValue *d) {
    ++single_hits;
    return mlf_add_int(mlf_env_get(env, 0), d);
}

static MlfValue *curried3_plus1_multi(MlfEnv *env, MlfValue *a, MlfValue *b, MlfValue *c) {
    (void)env;
    ++multi_hits;
    MlfEnv *next = mlf_env_new(1);
    mlf_env_set(next, 0, mlf_add_int(mlf_add_int(a, b), c));
    return mlf_closure(add1_after3, next);
}

static const MlfMultiDesc curried3_plus1_desc = { 3, { .enter3 = curried3_plus1_multi } };

/* Laziness & left-to-right demand checks. */
static MlfValue *return_argument(MlfEnv *env, MlfValue *a) {
    (void)env;
    return a;
}

static MlfValue *lazy_first_multi(MlfEnv *env, MlfValue *a, MlfValue *b) {
    (void)env;
    (void)b;
    ++multi_hits;
    return a;
}

static const MlfMultiDesc lazy_first_desc = { 2, { .enter2 = lazy_first_multi } };

static MlfValue *thunk_returning_add2(MlfEnv *env, MlfValue *arg) {
    (void)arg;
    ++thunk_hits;
    return make_add2(mlf_env_get(env, 0));
}

static int comparison_demands;

static MlfValue *comparison_operand(MlfEnv *env, MlfValue *arg) {
    (void)arg;
    assert(mlf_env_get(env, 0) == mlf_integer(comparison_demands ? "1" : "0"));
    ++comparison_demands;
    mlf_gc_collect();
    return mlf_env_get(env, 1);
}

static MlfValue *defer_comparison(const char *index, MlfValue *value) {
    MlfEnv *env = mlf_env_new(2);
    mlf_env_set(env, 0, mlf_integer(index));
    mlf_env_set(env, 1, value);
    return mlf_thunk(comparison_operand, env);
}

static MlfValue *poison_thunk(MlfEnv *env, MlfValue *arg) {
    (void)env;
    (void)arg;
    return mlf_force(NULL);
}

static const MlfMultiDesc bad_arity1_desc = { 1, { .enter2 = add2_multi } };
static const MlfMultiDesc bad_arity5_desc = { 5, { .enter2 = add2_multi } };
static const MlfMultiDesc null_enter3_desc = { 3, { .enter3 = NULL } };

int main(int argc, char **argv) {
    mlf_require_runtime_v10_abi();
    assert(sizeof(MlfMultiDesc) == 16);
    const char *mode = argc >= 2 ? argv[1] : "success";
    if (!strcmp(mode, "null-desc")) {
        (void)mlf_closure_multi(add2_step1, NULL, NULL);
        return 99;
    }
    if (!strcmp(mode, "bad-arity-1")) {
        (void)mlf_closure_multi(add2_step1, NULL, &bad_arity1_desc);
        return 99;
    }
    if (!strcmp(mode, "bad-arity-5")) {
        (void)mlf_closure_multi(add2_step1, NULL, &bad_arity5_desc);
        return 99;
    }
    if (!strcmp(mode, "null-enter")) {
        (void)mlf_closure_multi(add3_step1, NULL, &null_enter3_desc);
        return 99;
    }
    if (!strcmp(mode, "non-function")) {
        (void)mlf_apply2(mlf_integer("7"), mlf_integer("1"), mlf_integer("2"));
        return 99;
    }
    if (!strcmp(mode, "null-fn")) {
        (void)mlf_apply2(NULL, mlf_integer("1"), mlf_integer("2"));
        return 99;
    }
    assert(!strcmp(mode, "success"));

    /* 1. CLOSURE_MULTI is WHNF for mlf_peek and mlf_force. */
    MlfValue *f = make_add2(mlf_integer("10"));
    assert(mlf_peek(f) == f);
    assert(mlf_force(f) == f);

    /* 2. Saturated mlf_apply2/3/4 use direct register multi entries, zero single-step hits. */
    single_hits = 0;
    multi_hits = 0;
    assert(mlf_apply2(f, mlf_integer("20"), mlf_integer("12")) == mlf_integer("42"));
    assert(multi_hits == 1 && single_hits == 0);

    MlfValue *f3 = mlf_closure_multi(add3_step1, NULL, &add3_desc);
    single_hits = 0;
    multi_hits = 0;
    assert(mlf_apply3(f3, mlf_integer("10"), mlf_integer("20"), mlf_integer("30")) == mlf_integer("60"));
    assert(multi_hits == 1 && single_hits == 0);

    MlfValue *f4 = mlf_closure_multi(sum4_step1, NULL, &sum4_desc);
    single_hits = 0;
    multi_hits = 0;
    assert(mlf_apply4(f4, mlf_integer("10"), mlf_integer("20"),
                      mlf_integer("30"), mlf_integer("40")) == mlf_integer("100"));
    assert(multi_hits == 1 && single_hits == 0);

    /* 3. Legacy single-argument mlf_application / apply() remains compatible & reusable. */
    single_hits = 0;
    multi_hits = 0;
    MlfValue *pap = mlf_force(mlf_application(f, mlf_integer("5")));
    assert(mlf_peek(pap) == pap);
    assert(mlf_force(mlf_application(pap, mlf_integer("7"))) == mlf_integer("22"));
    assert(mlf_force(mlf_application(pap, mlf_integer("15"))) == mlf_integer("30"));
    assert(single_hits == 3 && multi_hits == 0);

    /* 4. Under-saturated mlf_apply1/2/3 produce reusable PAPs. */
    single_hits = 0;
    multi_hits = 0;
    MlfValue *pap1 = mlf_apply1(f, mlf_integer("100"));
    assert(mlf_apply1(pap1, mlf_integer("1")) == mlf_integer("111"));
    assert(mlf_apply1(pap1, mlf_integer("2")) == mlf_integer("112"));
    assert(single_hits == 3 && multi_hits == 0);

    single_hits = 0;
    multi_hits = 0;
    MlfValue *pap3_2 = mlf_apply2(f3, mlf_integer("10"), mlf_integer("20"));
    assert(mlf_apply1(pap3_2, mlf_integer("3")) == mlf_integer("33"));
    assert(mlf_apply1(pap3_2, mlf_integer("7")) == mlf_integer("37"));
    assert(single_hits == 4 && multi_hits == 0);

    single_hits = 0;
    multi_hits = 0;
    MlfValue *pap4_3 = mlf_apply3(f4, mlf_integer("1"), mlf_integer("2"), mlf_integer("3"));
    assert(mlf_apply1(pap4_3, mlf_integer("4")) == mlf_integer("10"));
    assert(mlf_apply1(pap4_3, mlf_integer("9")) == mlf_integer("15"));
    assert(single_hits == 5 && multi_hits == 0);

    /* 5. Over-saturated mlf_apply3/4 chain multi entries cleanly. */
    single_hits = 0;
    multi_hits = 0;
    MlfValue *c4 = mlf_closure_multi(curried4_outer_step1, NULL, &curried4_outer_desc);
    assert(mlf_apply4(c4, mlf_integer("1"), mlf_integer("2"),
                      mlf_integer("3"), mlf_integer("4")) == mlf_integer("10"));
    assert(multi_hits == 2 && single_hits == 0);

    single_hits = 0;
    multi_hits = 0;
    MlfValue *c4_pap = mlf_apply3(c4, mlf_integer("1"), mlf_integer("2"), mlf_integer("3"));
    assert(mlf_apply1(c4_pap, mlf_integer("4")) == mlf_integer("10"));
    assert(mlf_apply1(c4_pap, mlf_integer("8")) == mlf_integer("14"));
    assert(multi_hits == 1 && single_hits == 3);

    single_hits = 0;
    multi_hits = 0;
    MlfValue *c31 = mlf_closure_multi(add3_step1, NULL, &curried3_plus1_desc);
    assert(mlf_apply4(c31, mlf_integer("5"), mlf_integer("6"),
                      mlf_integer("7"), mlf_integer("8")) == mlf_integer("26"));
    assert(multi_hits == 1 && single_hits == 1);

    /* 6. Thunked callee is forced before multi-dispatch; unused lazy arg is not forced. */
    single_hits = 0;
    multi_hits = 0;
    thunk_hits = 0;
    MlfEnv *tenv = mlf_env_new(1);
    mlf_env_set(tenv, 0, mlf_integer("30"));
    MlfValue *thunk_f = mlf_thunk(thunk_returning_add2, tenv);
    assert(mlf_apply2(thunk_f, mlf_integer("5"), mlf_integer("7")) == mlf_integer("42"));
    assert(thunk_hits == 1 && multi_hits == 1 && single_hits == 0);

    MlfValue *lazy_first = mlf_closure_multi(add2_step1, NULL, &lazy_first_desc);
    MlfValue *poison = mlf_thunk(poison_thunk, NULL);
    assert(mlf_apply2(lazy_first, mlf_integer("99"), poison) == mlf_integer("99"));

    /* Both closure entries can return a thunk. Demand it exactly once,
     * including a collection, and follow its memoized result on reuse. */
    MlfValue *identity = mlf_closure(return_argument, NULL);
    MlfValue *x = defer_comparison("0", mlf_string("one", 3));
    MlfValue *y = defer_comparison("1", mlf_string("two", 3));
    MlfValue *first = mlf_apply1(identity, x);
    assert(comparison_demands == 1 && first == mlf_peek(x));
    assert(mlf_apply1(identity, x) == first);
    MlfValue *second = mlf_apply2(lazy_first, y, poison);
    assert(comparison_demands == 2 && second == mlf_peek(y));
    assert(mlf_apply2(lazy_first, y, poison) == second);
    assert(comparison_demands == 2);
    comparison_demands = 0;

    /* 7. Constructors and primitives work through mlf_apply2. */
    MlfValue *pair_con = mlf_constructor(17, 2);
    MlfValue *pair = mlf_apply2(pair_con, mlf_integer("11"), mlf_integer("22"));
    assert(mlf_tag(pair) == 17);
    assert(mlf_field(pair, 0) == mlf_integer("11"));
    assert(mlf_field(pair, 1) == mlf_integer("22"));
#ifdef MLF_ALLOCATION_AUDIT
    assert(constructed == 1);
#endif
    MlfValue *add_prim = mlf_primitive(8);
    assert(mlf_apply2(add_prim, mlf_integer("19"), mlf_integer("23")) == mlf_integer("42"));

    /* Binary comparisons demand the left operand first. Keep the right
     * operand live across the GC in the left callback. */
    MlfValue *eq = mlf_primitive(10);
    MlfValue *wide = defer_comparison("0", mlf_integer("9223372036854775807"));
    MlfValue *other = defer_comparison("1", mlf_integer("9223372036854775807"));
    assert(mlf_truth(mlf_apply2(eq, wide, other)));
    assert(!mlf_truth(mlf_apply2(eq, wide, mlf_integer("-1"))));
    assert(comparison_demands == 2);
    comparison_demands = 0;
    MlfValue *left = defer_comparison("0", mlf_string("abc", 3));
    MlfValue *right = defer_comparison("1", mlf_string("abcd", 4));
    MlfValue *cmp = mlf_primitive(50);
    assert(mlf_apply2(cmp, left, right) == mlf_integer("-1"));
    assert(mlf_apply2(cmp, right, left) == mlf_integer("1"));
    assert(mlf_apply2(cmp, left, left) == mlf_integer("0"));
    assert(comparison_demands == 2);

    /* A curried binary function still runs both unary callbacks, and an
     * undersaturated ternary primitive must preserve its lazy arguments. */
    single_hits = 0;
    MlfValue *curried = mlf_closure(add2_step1, tenv);
    assert(mlf_apply2(curried, mlf_integer("5"), mlf_integer("7")) == mlf_integer("42"));
    assert(single_hits == 2);
    MlfValue *choose = mlf_primitive(13);
    MlfValue *partial = mlf_apply2(choose, mlf_boolean(0), poison);
    mlf_gc_collect();
    assert(mlf_apply1(partial, mlf_integer("42")) == mlf_integer("42"));
    MlfValue *pick_first = mlf_apply1(choose, mlf_boolean(1));
    assert(mlf_apply2(pick_first, mlf_integer("42"), poison) == mlf_integer("42"));

    puts("runtime multi-apply: CLOSURE_MULTI and register mlf_apply1..4 passed");
    return 0;
}
