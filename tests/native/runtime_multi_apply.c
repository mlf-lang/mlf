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

static MlfValue *poison_thunk(MlfEnv *env, MlfValue *arg) {
    (void)env;
    (void)arg;
    return mlf_force(NULL);
}

static const MlfMultiDesc bad_arity1_desc = { 1, { .enter2 = add2_multi } };
static const MlfMultiDesc bad_arity5_desc = { 5, { .enter2 = add2_multi } };
static const MlfMultiDesc null_enter3_desc = { 3, { .enter3 = NULL } };

/* Generic PAP (CLOSURE_MULTI with code == NULL) fixtures. */
static unsigned pap_hits;
static char pap_order_trace[32];
static size_t pap_order_len;

static MlfValue *pap_worker1(MlfValue *a0) {
    ++pap_hits;
    return mlf_add_int(a0, mlf_integer("10"));
}

static MlfValue *pap_worker2(MlfValue *cap0, MlfValue *a0) {
    ++pap_hits;
    return mlf_add_int(cap0, a0);
}

static MlfValue *pap_worker3_order(MlfValue *a0, MlfValue *a1, MlfValue *a2) {
    (void)a1; /* lazy */
    ++pap_hits;
    return mlf_add_int(mlf_add_int(a0, a2), mlf_integer("100"));
}

static MlfValue *pap_worker2_returns_pap(MlfValue *a0, MlfValue *a1);

static const MlfPapDesc pap1_desc = {
    MLF_PAP_HEADER(1, 1),
    (void *)pap_worker1,
    UINT64_C(0)
};

static const MlfPapDesc pap2_desc = {
    MLF_PAP_HEADER(2, 2),
    (void *)pap_worker2,
    UINT64_C(0x10) /* force 0 then 1 */
};

/* Forces index 2 before index 0, leaving index 1 lazy. */
static const MlfPapDesc pap3_order_desc = {
    MLF_PAP_HEADER(3, 2),
    (void *)pap_worker3_order,
    UINT64_C(0x02) /* nibble 0 = 2, nibble 1 = 0 */
};

static MlfValue *pap_worker2_returns_pap(MlfValue *a0, MlfValue *a1) {
    ++pap_hits;
    MlfEnv *env = mlf_env_new(1);
    mlf_env_set(env, 0, mlf_add_int(a0, a1));
    return mlf_closure_multi(NULL, env, (const MlfMultiDesc *)&pap2_desc);
}

static const MlfPapDesc pap2_chain_desc = {
    MLF_PAP_HEADER(2, 2),
    (void *)pap_worker2_returns_pap,
    UINT64_C(0x10)
};

/* Maximum-arity (16) worker verifying all 16 4-bit nibbles including bit 63. */
static MlfValue *pap_worker16(
    MlfValue *a0, MlfValue *a1, MlfValue *a2, MlfValue *a3,
    MlfValue *a4, MlfValue *a5, MlfValue *a6, MlfValue *a7,
    MlfValue *a8, MlfValue *a9, MlfValue *a10, MlfValue *a11,
    MlfValue *a12, MlfValue *a13, MlfValue *a14, MlfValue *a15) {
    ++pap_hits;
    mlf_gc_collect();
    MlfValue *s0 = mlf_add_int(mlf_add_int(a0, a1), mlf_add_int(a2, a3));
    MlfValue *s1 = mlf_add_int(mlf_add_int(a4, a5), mlf_add_int(a6, a7));
    MlfValue *s2 = mlf_add_int(mlf_add_int(a8, a9), mlf_add_int(a10, a11));
    MlfValue *s3 = mlf_add_int(mlf_add_int(a12, a13), mlf_add_int(a14, a15));
    return mlf_add_int(mlf_add_int(s0, s1), mlf_add_int(s2, s3));
}

/* Reverse strict order [15, 14, ..., 0]: nibble 15 = 0, nibble 0 = 15, nibble 14 = 1...
 * Put 15 at nibble 15 (sets bit 63!) by forcing [0, 1, ..., 15] -> 0xFEDCBA9876543210ULL. */
static const MlfPapDesc pap16_desc = {
    MLF_PAP_HEADER(16, 16),
    (void *)pap_worker16,
    UINT64_C(0xFEDCBA9876543210)
};

static MlfValue *record_thunk(MlfEnv *env, MlfValue *arg) {
    (void)arg;
    MlfValue *tag = mlf_env_get(env, 0);
    MlfValue *val = mlf_env_get(env, 1);
    if (pap_order_len + 1 < sizeof(pap_order_trace)) {
        pap_order_trace[pap_order_len++] = (char)('0' + (int)mlf_int_to_double(tag));
        pap_order_trace[pap_order_len] = '\0';
    }
    /* Trigger nursery GC inside strict-order forcing loop to verify all[] pinning. */
    MlfValue *tmp = mlf_string("gc-mid-force", 12);
    (void)tmp;
    mlf_gc_collect();
    return val;
}

static MlfValue *make_record_thunk(int64_t id, const char *num) {
    MlfEnv *env = mlf_env_new(2);
    char buf[16];
    snprintf(buf, sizeof(buf), "%lld", (long long)id);
    mlf_env_set(env, 0, mlf_integer(buf));
    mlf_env_set(env, 1, mlf_integer(num));
    return mlf_thunk(record_thunk, env);
}

static const MlfPapDesc pap_bad_null_worker = { MLF_PAP_HEADER(2, 0), NULL, 0 };
static const MlfPapDesc pap_bad_total_0 = { MLF_PAP_HEADER(0, 0), (void *)pap_worker1, 0 };
static const MlfPapDesc pap_bad_total_17 = { MLF_PAP_HEADER(17, 0), (void *)pap_worker1, 0 };
static const MlfPapDesc pap_bad_reserved = { MLF_PAP_HEADER(2, 0) | (UINT64_C(1) << 16u), (void *)pap_worker2, 0 };
static const MlfPapDesc pap_bad_strict_len = { MLF_PAP_HEADER(2, 17), (void *)pap_worker2, 0 };
static const MlfPapDesc pap_bad_strict_idx = { MLF_PAP_HEADER(2, 1), (void *)pap_worker2, UINT64_C(2) };

/* Static .rodata CLOSURE_MULTI with invalid strict index (bypasses mlf_closure_multi). */
struct StaticClosureMulti {
    int32_t tag;
    int32_t pad;
    MlfCode code;
    MlfEnv *env;
    const MlfMultiDesc *desc;
};
static _Alignas(16) const struct StaticClosureMulti static_bad_pap = {
    41, 0, NULL, NULL, (const MlfMultiDesc *)&pap_bad_strict_idx
};
static _Alignas(16) const struct StaticClosureMulti static_good_pap3 = {
    41, 0, NULL, NULL, (const MlfMultiDesc *)&pap3_order_desc
};

int main(int argc, char **argv) {
    mlf_require_runtime_v9_abi();
    assert(sizeof(MlfMultiDesc) == 16);
    assert(sizeof(MlfPapDesc) == 24);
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
    if (!strcmp(mode, "pap-null-worker")) {
        (void)mlf_closure_multi(NULL, NULL, (const MlfMultiDesc *)&pap_bad_null_worker);
        return 99;
    }
    if (!strcmp(mode, "pap-bad-total-0")) {
        (void)mlf_closure_multi(NULL, NULL, (const MlfMultiDesc *)&pap_bad_total_0);
        return 99;
    }
    if (!strcmp(mode, "pap-bad-total-17")) {
        (void)mlf_closure_multi(NULL, NULL, (const MlfMultiDesc *)&pap_bad_total_17);
        return 99;
    }
    if (!strcmp(mode, "pap-bad-reserved")) {
        (void)mlf_closure_multi(NULL, NULL, (const MlfMultiDesc *)&pap_bad_reserved);
        return 99;
    }
    if (!strcmp(mode, "pap-bad-strict-len")) {
        (void)mlf_closure_multi(NULL, NULL, (const MlfMultiDesc *)&pap_bad_strict_len);
        return 99;
    }
    if (!strcmp(mode, "pap-bad-strict-idx")) {
        (void)mlf_closure_multi(NULL, NULL, (const MlfMultiDesc *)&pap_bad_strict_idx);
        return 99;
    }
    if (!strcmp(mode, "pap-bad-env-immediate")) {
        (void)mlf_closure_multi(NULL, (MlfEnv *)mlf_integer("7"), (const MlfMultiDesc *)&pap2_desc);
        return 99;
    }
    if (!strcmp(mode, "pap-bad-env-full")) {
        MlfEnv *full = mlf_env_new(2);
        mlf_env_set(full, 0, mlf_integer("1"));
        mlf_env_set(full, 1, mlf_integer("2"));
        (void)mlf_closure_multi(NULL, full, (const MlfMultiDesc *)&pap2_desc);
        return 99;
    }
    if (!strcmp(mode, "pap-static-bad-strict-idx")) {
        MlfValue *bad = (MlfValue *)((const char *)&static_bad_pap + 8);
        (void)mlf_apply2(bad, mlf_integer("1"), mlf_integer("2"));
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

    /* 8. Generic PAP (CLOSURE_MULTI with code == NULL) arity 1..16, GC survival,
     * strict_order_packed semantic order, lazy mlf_application, and over-application. */
    pap_hits = 0;
    MlfValue *gp1 = mlf_closure_multi(NULL, NULL, (const MlfMultiDesc *)&pap1_desc);
    assert(mlf_peek(gp1) == gp1);
    assert(mlf_apply1(gp1, mlf_integer("32")) == mlf_integer("42"));
    assert(mlf_force(mlf_application(gp1, mlf_integer("5"))) == mlf_integer("15"));
    assert(pap_hits == 2);

    /* 1-capture generic PAP using mlf_env_new(1) + reusable partial application across GC. */
    pap_hits = 0;
    MlfEnv *gp2_env = mlf_env_new(1);
    mlf_env_set(gp2_env, 0, mlf_integer("100"));
    MlfValue *gp2_cap1 = mlf_closure_multi(NULL, gp2_env, (const MlfMultiDesc *)&pap2_desc);
    mlf_gc_collect();
    assert(mlf_apply1(gp2_cap1, mlf_integer("23")) == mlf_integer("123"));
    assert(pap_hits == 1);

    /* Static .rodata 3-arg generic PAP: strict order [2, 0] with lazy slot 1 and mid-loop GC. */
    pap_hits = 0;
    pap_order_len = 0;
    pap_order_trace[0] = '\0';
    MlfValue *gp3_static = (MlfValue *)((const char *)&static_good_pap3 + 8);
    MlfValue *gp3_pap1 = mlf_apply1(gp3_static, make_record_thunk(0, "7"));
    mlf_gc_collect();
    MlfValue *gp3_pap2 = mlf_apply1(gp3_pap1, poison);
    mlf_gc_collect();
    MlfValue *gp3_res = mlf_apply1(gp3_pap2, make_record_thunk(2, "35"));
    assert(gp3_res == mlf_integer("142"));
    assert(!strcmp(pap_order_trace, "20"));
    assert(pap_hits == 1);

    /* Over-saturated generic PAP: mlf_apply3 on 2-arg PAP returning 1-remaining PAP. */
    pap_hits = 0;
    MlfValue *gp_chain = mlf_closure_multi(NULL, NULL, (const MlfMultiDesc *)&pap2_chain_desc);
    assert(mlf_apply3(gp_chain, mlf_integer("10"), mlf_integer("20"), mlf_integer("12")) == mlf_integer("42"));
    assert(pap_hits == 2);

    /* Arity-16 generic PAP with all 16 nibbles (bit 63 set!) across chained partial apps & GC. */
    pap_hits = 0;
    MlfValue *gp16 = mlf_closure_multi(NULL, NULL, (const MlfMultiDesc *)&pap16_desc);
    MlfValue *p4 = mlf_apply4(gp16, mlf_integer("1"), mlf_integer("2"), mlf_integer("3"), mlf_integer("4"));
    mlf_gc_collect();
    MlfValue *p8 = mlf_apply4(p4, mlf_integer("5"), mlf_integer("6"), mlf_integer("7"), mlf_integer("8"));
    mlf_gc_collect();
    MlfValue *p12 = mlf_apply4(p8, mlf_integer("9"), mlf_integer("10"), mlf_integer("11"), mlf_integer("12"));
    mlf_gc_collect();
    MlfValue *p14 = mlf_apply2(p12, mlf_integer("13"), mlf_integer("14"));
    mlf_gc_collect();
    /* Reusable p14 applied with two distinct final pairs (15, 16) and (100, 200). */
    assert(mlf_apply2(p14, mlf_integer("15"), mlf_integer("16")) == mlf_integer("136"));
    assert(mlf_apply2(p14, mlf_integer("100"), mlf_integer("200")) == mlf_integer("405"));
    assert(pap_hits == 2);

    puts("runtime multi-apply: CLOSURE_MULTI and register mlf_apply1..4 passed");
    return 0;
}
