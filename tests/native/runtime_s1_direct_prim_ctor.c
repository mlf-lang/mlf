#include "mlf_runtime.h"
#include <assert.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* Primitive enum indices matching mlf_runtime.c (MLF.LLVM primitiveCode). */
#define PRIM_CONCAT_STRING 6
#define PRIM_SHOW_INT 7
#define PRIM_ADD_INT 8
#define PRIM_SUB_INT 9
#define PRIM_EQ_STRING 12
#define PRIM_IF_THEN_ELSE 13
#define PRIM_STRING_SLICE 48
#define PRIM_COMPARE_STRING 50
#define PRIM_SEQ 54
#define PRIM_SHOW_INTEGER 125
#define PRIM_READ_INTEGER 126

#ifdef MLF_ALLOCATION_AUDIT
static unsigned constructed_counts[64];
void mlf_bench_constructed_node(int64_t identity) {
    if (identity >= 0 && identity < 64) ++constructed_counts[identity];
}
#endif

static unsigned thunk_evals;
static unsigned gc_thunk_evals;
static unsigned fn_calls;

static MlfValue *poison_thunk(MlfEnv *env, MlfValue *arg) {
    (void)env;
    (void)arg;
    return mlf_force(NULL);
}

static MlfValue *bump_int_thunk(MlfEnv *env, MlfValue *arg) {
    (void)arg;
    ++thunk_evals;
    return mlf_env_get(env, 0);
}

static MlfValue *gc_stress_thunk(MlfEnv *env, MlfValue *arg) {
    (void)env;
    (void)arg;
    ++gc_thunk_evals;
    for (int i = 0; i < 64; ++i) {
        (void)mlf_string("garbage-pressure-payload", 24);
    }
    mlf_gc_collect();
    mlf_gc_collect();
    return mlf_integer("1");
}

static MlfValue *concat2_step2(MlfEnv *env, MlfValue *b) {
    ++fn_calls;
    MlfValue *a = mlf_env_get(env, 0);
    return mlf_apply2(mlf_primitive(PRIM_CONCAT_STRING), a, b);
}

static MlfValue *concat2_step1(MlfEnv *env, MlfValue *a) {
    (void)env;
    MlfEnv *next = mlf_env_new(1);
    mlf_env_set(next, 0, a);
    return mlf_closure(concat2_step2, next);
}

static MlfValue *add1_fn(MlfEnv *env, MlfValue *x) {
    ++fn_calls;
    return mlf_add_int(mlf_env_get(env, 0), x);
}

static MlfValue *make_add1(MlfValue *k) {
    MlfEnv *e = mlf_env_new(1);
    mlf_env_set(e, 0, k);
    return mlf_closure(add1_fn, e);
}

static MlfValue *make_thunk_of(MlfValue *v) {
    MlfEnv *e = mlf_env_new(1);
    mlf_env_set(e, 0, v);
    return mlf_thunk(bump_int_thunk, e);
}

static int str_eq(MlfValue *a, const char *lit) {
    MlfValue *b = mlf_string(lit, strlen(lit));
    MlfValue *eq = mlf_apply2(mlf_primitive(PRIM_EQ_STRING), a, b);
    return eq == mlf_boolean(1);
}

int main(int argc, char **argv) {
    mlf_require_runtime_v10_abi();
    const char *mode = argc >= 2 ? argv[1] : "success";

    /* Error-parity negative modes (checked by harness against baseline stderr). */
    if (!strcmp(mode, "over-prim-1")) {
        (void)mlf_apply2(mlf_primitive(PRIM_SHOW_INT), mlf_integer("7"), mlf_integer("1"));
        return 99;
    }
    if (!strcmp(mode, "over-prim-2")) {
        (void)mlf_apply3(mlf_primitive(PRIM_ADD_INT), mlf_integer("1"), mlf_integer("2"), mlf_integer("3"));
        return 99;
    }
    if (!strcmp(mode, "over-prim-2-left-err")) {
        MlfValue *poison = mlf_thunk(poison_thunk, NULL);
        (void)mlf_apply3(mlf_primitive(PRIM_ADD_INT), poison, mlf_integer("2"), mlf_integer("3"));
        return 99;
    }
    if (!strcmp(mode, "over-ctor-1")) {
        (void)mlf_apply2(mlf_constructor(11, 1), mlf_integer("1"), mlf_integer("2"));
        return 99;
    }
    if (!strcmp(mode, "over-ctor-2")) {
        (void)mlf_apply3(mlf_constructor(12, 2), mlf_integer("1"), mlf_integer("2"), mlf_integer("3"));
        return 99;
    }
    if (!strcmp(mode, "over-ctor-3")) {
        (void)mlf_apply4(mlf_constructor(13, 3), mlf_integer("1"), mlf_integer("2"), mlf_integer("3"), mlf_integer("4"));
        return 99;
    }
    if (!strcmp(mode, "over-ctor-3-from-pap")) {
        MlfValue *p1 = mlf_apply1(mlf_constructor(13, 3), mlf_integer("1"));
        (void)mlf_apply3(p1, mlf_integer("2"), mlf_integer("3"), mlf_integer("4"));
        return 99;
    }
    if (!strcmp(mode, "seq-first-poison")) {
        MlfValue *poison = mlf_thunk(poison_thunk, NULL);
        (void)mlf_apply2(mlf_primitive(PRIM_SEQ), poison, mlf_integer("99"));
        return 99;
    }
    assert(!strcmp(mode, "success"));

    MlfValue *poison = mlf_thunk(poison_thunk, NULL);

    /* 1. PRIMITIVE arity-1 exact saturation (mlf_apply1 and legacy mlf_application). */
    MlfValue *show_p = mlf_primitive(PRIM_SHOW_INT);
    assert(str_eq(mlf_apply1(show_p, mlf_integer("12345")), "12345"));
    assert(str_eq(mlf_force(mlf_application(show_p, mlf_integer("-77"))), "-77"));
    static const char *const decimal_cases[] = {
        "0", "9", "-1", "10", "-10", "100", "-100", "1000000000000000000",
        "-4611686018427387904", "4611686018427387903",
        "-4611686018427387905", "4611686018427387904",
        "-9223372036854775808", "9223372036854775807"
    };
    for (size_t i = 0; i < sizeof(decimal_cases) / sizeof(decimal_cases[0]); ++i) {
        const char *decimal = decimal_cases[i];
        assert(str_eq(mlf_apply1(show_p, mlf_integer(decimal)), decimal));
        MlfValue *big = mlf_prim1(PRIM_READ_INTEGER, mlf_string(decimal, strlen(decimal)));
        assert(str_eq(mlf_prim1(PRIM_SHOW_INTEGER, big), decimal));
    }

    /* 2. PRIMITIVE arity-2: under-saturated reusable PAP + saturated apply2 + apply1-on-PAP. */
    MlfValue *add_p = mlf_primitive(PRIM_ADD_INT);
    assert(mlf_apply2(add_p, mlf_integer("19"), mlf_integer("23")) == mlf_integer("42"));
    MlfValue *add10 = mlf_apply1(add_p, mlf_integer("10"));
    assert(mlf_peek(add10) == add10);
    assert(mlf_apply1(add10, mlf_integer("5")) == mlf_integer("15"));
    assert(mlf_apply1(add10, mlf_integer("32")) == mlf_integer("42"));
    assert(mlf_force(mlf_application(add10, mlf_integer("90"))) == mlf_integer("100"));

    /* Compare string (top hot primitive in Bootstrap.Map.lookup). */
    MlfValue *cmp_p = mlf_primitive(PRIM_COMPARE_STRING);
    MlfValue *s_abc = mlf_string("abc", 3);
    MlfValue *s_abd = mlf_string("abd", 3);
    assert(mlf_apply2(cmp_p, s_abc, s_abc) == mlf_integer("0"));
    assert(mlf_apply2(cmp_p, s_abc, s_abd) == mlf_integer("-1"));
    assert(mlf_apply2(cmp_p, s_abd, s_abc) == mlf_integer("1"));
    MlfValue *cmp_abc = mlf_apply1(cmp_p, s_abc);
    assert(mlf_apply1(cmp_abc, s_abd) == mlf_integer("-1"));
    assert(mlf_apply1(cmp_abc, s_abc) == mlf_integer("0"));

    /* 3. PRIMITIVE arity-3: under-saturated (apply1, apply2), exact (apply3, apply2-on-1, apply1-on-2). */
    MlfValue *slice_p = mlf_primitive(PRIM_STRING_SLICE);
    MlfValue *hello = mlf_string("hello-world", 11);
    assert(str_eq(mlf_apply3(slice_p, hello, mlf_integer("0"), mlf_integer("5")), "hello"));
    MlfValue *slice_h = mlf_apply1(slice_p, hello);
    assert(str_eq(mlf_apply2(slice_h, mlf_integer("6"), mlf_integer("5")), "world"));
    assert(str_eq(mlf_apply2(slice_h, mlf_integer("2"), mlf_integer("3")), "llo"));
    MlfValue *slice_h6 = mlf_apply2(slice_p, hello, mlf_integer("6"));
    assert(str_eq(mlf_apply1(slice_h6, mlf_integer("5")), "world"));
    assert(str_eq(mlf_apply1(slice_h6, mlf_integer("2")), "wo"));

    /* 4. Laziness & WHNF forcing: IF_THEN_ELSE and SEQ. */
    MlfValue *ite_p = mlf_primitive(PRIM_IF_THEN_ELSE);
    thunk_evals = 0;
    MlfValue *t42 = make_thunk_of(mlf_integer("42"));
    assert(mlf_apply3(ite_p, mlf_boolean(1), t42, poison) == mlf_integer("42"));
    assert(thunk_evals == 1);
    thunk_evals = 0;
    MlfValue *t99 = make_thunk_of(mlf_integer("99"));
    assert(mlf_apply3(ite_p, mlf_boolean(0), poison, t99) == mlf_integer("99"));
    assert(thunk_evals == 1);

    /* Over-saturated IF_THEN_ELSE returning a closure applied to a 4th arg! */
    fn_calls = 0;
    MlfValue *plus7 = make_add1(mlf_integer("7"));
    assert(mlf_apply4(ite_p, mlf_boolean(1), plus7, poison, mlf_integer("35")) == mlf_integer("42"));
    assert(fn_calls == 1);
    assert(mlf_apply4(ite_p, mlf_boolean(0), poison, plus7, mlf_integer("10")) == mlf_integer("17"));
    assert(fn_calls == 2);

    /* SEQ: forces 1st arg, forces returned thunk, and supports over-saturation (apply3 & apply4). */
    MlfValue *seq_p = mlf_primitive(PRIM_SEQ);
    thunk_evals = 0;
    MlfValue *first_t = make_thunk_of(mlf_integer("1"));
    MlfValue *second_t = make_thunk_of(mlf_integer("88"));
    assert(mlf_apply2(seq_p, first_t, second_t) == mlf_integer("88"));
    assert(thunk_evals == 2);

    fn_calls = 0;
    thunk_evals = 0;
    MlfValue *seq_a = make_thunk_of(mlf_integer("1"));
    assert(mlf_apply3(seq_p, seq_a, plus7, mlf_integer("5")) == mlf_integer("12"));
    assert(thunk_evals == 1 && fn_calls == 1);

    /* 5. GC liveness negative control across over-applied PRIMITIVE (apply4 with mlf_gc_collect). */
    fn_calls = 0;
    gc_thunk_evals = 0;
    MlfValue *gc_t = mlf_thunk(gc_stress_thunk, NULL);
    MlfValue *concat_fn = mlf_closure(concat2_step1, NULL);
    MlfValue *left_s = mlf_string("live-left-", 10);
    MlfValue *right_s = mlf_string("live-right", 10);
    MlfValue *joined = mlf_apply4(seq_p, gc_t, concat_fn, left_s, right_s);
    assert(gc_thunk_evals == 1 && fn_calls == 1);
    assert(str_eq(joined, "live-left-live-right"));

    /* 6. Zero-allocation check on steady-state saturated PRIMITIVE calls. */
    MlfValue *sub_p = mlf_primitive(PRIM_SUB_INT);
    MlfValue *i100 = mlf_integer("100");
    MlfValue *i58 = mlf_integer("58");
    /* Warm up GC initialization. */
    assert(mlf_apply2(sub_p, i100, i58) == mlf_integer("42"));
    size_t b0 = mlf_gc_total_alloc_bytes();
    for (int i = 0; i < 1000; ++i) {
        assert(mlf_apply2(sub_p, i100, i58) == mlf_integer("42"));
        assert(mlf_apply2(cmp_p, s_abc, s_abd) == mlf_integer("-1"));
        assert(mlf_apply3(ite_p, mlf_boolean(1), i100, poison) == i100);
    }
    size_t b1 = mlf_gc_total_alloc_bytes();
    assert(b1 == b0);

    /* 7. CONSTRUCTOR arity 1, 2, 3, 4, 5: under-saturated, exact-saturated, reusable PAPs, GC liveness. */
    MlfValue *c1 = mlf_apply1(mlf_constructor(21, 1), mlf_integer("11"));
    assert(mlf_tag(c1) == 21 && mlf_field(c1, 0) == mlf_integer("11"));

    MlfValue *c2_dir = mlf_apply2(mlf_constructor(22, 2), mlf_integer("1"), mlf_integer("2"));
    assert(mlf_tag(c2_dir) == 22 && mlf_field(c2_dir, 0) == mlf_integer("1") && mlf_field(c2_dir, 1) == mlf_integer("2"));
    MlfValue *c2_p1 = mlf_apply1(mlf_constructor(22, 2), mlf_integer("7"));
    MlfValue *c2_a = mlf_apply1(c2_p1, mlf_integer("8"));
    MlfValue *c2_b = mlf_apply1(c2_p1, mlf_integer("9"));
    assert(mlf_field(c2_a, 0) == mlf_integer("7") && mlf_field(c2_a, 1) == mlf_integer("8"));
    assert(mlf_field(c2_b, 0) == mlf_integer("7") && mlf_field(c2_b, 1) == mlf_integer("9"));

    /* Arity-3 direct (0+3), 1+2, 2+1, and legacy application. */
    MlfValue *c3_0 = mlf_constructor(23, 3);
    MlfValue *c3_dir = mlf_apply3(c3_0, mlf_integer("1"), mlf_integer("2"), mlf_integer("3"));
    assert(mlf_tag(c3_dir) == 23 && mlf_field(c3_dir, 0) == mlf_integer("1") &&
           mlf_field(c3_dir, 1) == mlf_integer("2") && mlf_field(c3_dir, 2) == mlf_integer("3"));
    MlfValue *c3_p1 = mlf_apply1(c3_0, mlf_integer("10"));
    MlfValue *c3_12 = mlf_apply2(c3_p1, mlf_integer("20"), mlf_integer("30"));
    assert(mlf_tag(c3_12) == 23 && mlf_field(c3_12, 0) == mlf_integer("10") &&
           mlf_field(c3_12, 1) == mlf_integer("20") && mlf_field(c3_12, 2) == mlf_integer("30"));
    MlfValue *c3_p2 = mlf_apply2(c3_0, mlf_integer("100"), mlf_integer("200"));
    MlfValue *c3_21a = mlf_apply1(c3_p2, mlf_integer("300"));
    MlfValue *c3_21b = mlf_force(mlf_application(c3_p2, mlf_integer("400")));
    assert(mlf_field(c3_21a, 0) == mlf_integer("100") && mlf_field(c3_21a, 1) == mlf_integer("200") &&
           mlf_field(c3_21a, 2) == mlf_integer("300"));
    assert(mlf_field(c3_21b, 0) == mlf_integer("100") && mlf_field(c3_21b, 1) == mlf_integer("200") &&
           mlf_field(c3_21b, 2) == mlf_integer("400"));

    /* Arity-4 direct (0+4) with heap strings + GC stress. */
    MlfValue *c4_dir = mlf_apply4(mlf_constructor(24, 4),
        mlf_string("f0", 2), mlf_string("f1", 2), mlf_string("f2", 2), mlf_string("f3", 2));
    mlf_gc_collect();
    assert(mlf_tag(c4_dir) == 24 && str_eq(mlf_field(c4_dir, 0), "f0") &&
           str_eq(mlf_field(c4_dir, 1), "f1") && str_eq(mlf_field(c4_dir, 2), "f2") &&
           str_eq(mlf_field(c4_dir, 3), "f3"));

    /* Arity-5 via 2+3 and 3+2. */
    MlfValue *c5_0 = mlf_constructor(25, 5);
    MlfValue *c5_p2 = mlf_apply2(c5_0, mlf_integer("1"), mlf_integer("2"));
    MlfValue *c5_23 = mlf_apply3(c5_p2, mlf_integer("3"), mlf_integer("4"), mlf_integer("5"));
    assert(mlf_tag(c5_23) == 25);
    for (int i = 0; i < 5; ++i) {
        char buf[8];
        snprintf(buf, sizeof(buf), "%d", i + 1);
        assert(mlf_field(c5_23, (uint64_t)i) == mlf_integer(buf));
    }
    MlfValue *c5_p3 = mlf_apply3(c5_0, mlf_integer("10"), mlf_integer("20"), mlf_integer("30"));
    MlfValue *c5_32 = mlf_apply2(c5_p3, mlf_integer("40"), mlf_integer("50"));
    assert(mlf_tag(c5_32) == 25 && mlf_field(c5_32, 0) == mlf_integer("10") &&
           mlf_field(c5_32, 3) == mlf_integer("40") && mlf_field(c5_32, 4) == mlf_integer("50"));

#ifdef MLF_ALLOCATION_AUDIT
    assert(constructed_counts[21] == 1);
    assert(constructed_counts[22] == 3);
    assert(constructed_counts[23] == 4);
    assert(constructed_counts[24] == 1);
    assert(constructed_counts[25] == 2);
#endif

    puts("runtime s1 direct prim/ctor: all checks passed");
    return 0;
}
