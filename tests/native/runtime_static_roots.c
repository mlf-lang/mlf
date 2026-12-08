#include "mlf_runtime.h"
#include <assert.h>
#include <gc/gc.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#ifdef MLF_ALLOCATION_AUDIT
void mlf_bench_constructed_node(int64_t identity) { (void)identity; }
#endif

typedef struct {
    MlfValue *root;
    MlfValue *imports[8];
    MlfValue *slots[8];
} MockCrateGlobals;

static MockCrateGlobals static_globals;
static MlfValue **untraced_table;

static void check_string(MlfValue *value, const char *expected) {
    MlfValue *forced = mlf_force(value);
    MlfValue *want = mlf_string(expected, strlen(expected));
    /* EQ_STRING = 12 */
    MlfValue *eq = mlf_prim2(12, forced, want);
    if (!mlf_truth(eq)) {
        fprintf(stderr, "string mismatch: expected '%s'\n", expected);
        exit(10);
    }
}

static void check_int(MlfValue *value, const char *expected) {
    MlfValue *forced = mlf_force(value);
    MlfValue *want = mlf_integer(expected);
    if (!mlf_truth(mlf_eq_int(forced, want))) {
        fprintf(stderr, "int mismatch: expected %s\n", expected);
        exit(11);
    }
}

__attribute__((noinline)) static void populate_roots(void) {
    /* 1. Untraced libc heap table: BDWGC will ONLY scan this if
     *    mlf_register_roots() genuinely registers the range. */
    untraced_table = (MlfValue **)calloc(16, sizeof(MlfValue *));
    if (!untraced_table) abort();
    mlf_register_roots(untraced_table, untraced_table + 16);

    for (size_t i = 0; i < 16; ++i) {
        char buf[64];
        snprintf(buf, sizeof(buf), "untraced-root-payload-%zu", i);
        MlfValue *s = mlf_string(buf, strlen(buf));
        MlfValue *n = mlf_integer("1000000000000000000000000000000"); /* big int on GC heap */
        untraced_table[i] = mlf_constructor2(77, s, n);
    }

    /* 2. Static .bss MockCrateGlobals (overlaps default static data scanning) */
    mlf_register_roots(&static_globals, &static_globals + 1);
    /* Verify repeated/overlapping registration is safe */
    mlf_register_roots(&static_globals, &static_globals + 1);

    static_globals.root = mlf_constructor2(88, mlf_string("crate-root", 10), mlf_integer("42"));
    for (size_t i = 0; i < 8; ++i) {
        char buf[64];
        snprintf(buf, sizeof(buf), "import-slot-%zu", i);
        static_globals.imports[i] = (i % 2 == 0) ? mlf_string(buf, strlen(buf)) : NULL;
        static_globals.slots[i] = mlf_constructor1(99, mlf_string(buf, strlen(buf)));
    }
}

__attribute__((noinline)) static void scrub_and_gc_pressure(void) {
    volatile uintptr_t scrub[32768];
    for (size_t i = 0; i < 32768; ++i) scrub[i] = 0xdeadbeef00000000ULL ^ i;
    char pad[512];
    memset(pad, 0xA5, sizeof pad);
    for (int round = 0; round < 6; ++round) {
        if (mlf_gc_is_oldgen_active()) {
            for (int i = 0; i < 2048; ++i) {
                (void)mlf_string(pad, sizeof pad);
            }
        } else {
            for (int i = 0; i < 2048; ++i) {
                void *p = GC_MALLOC(512);
                if (!p) abort();
                memset(p, 0xA5, 512);
            }
        }
        mlf_gc_collect();
    }
    if (scrub[32767] == 0) abort();
}

static MlfValue *null_env_thunk_code(MlfEnv *env, MlfValue *arg) {
    if (env != NULL || arg != NULL) exit(20);
    return mlf_prim2(6, static_globals.imports[0], static_globals.imports[2]); /* CONCAT_STRING = 6 */
}

static MlfValue *null_env_closure_code(MlfEnv *env, MlfValue *arg) {
    if (env != NULL) exit(21);
    return mlf_prim2(6, static_globals.imports[4], arg);
}

static MlfValue *null_env_multi2_code(MlfEnv *env, MlfValue *a, MlfValue *b) {
    if (env != NULL) exit(22);
    MlfValue *ab = mlf_prim2(6, a, b);
    return mlf_prim2(6, static_globals.imports[6], ab);
}

static const MlfMultiDesc null_env_multi2_desc = {
    2,
    { .enter2 = null_env_multi2_code }
};

static MlfValue *null_env_multi2_fallback(MlfEnv *env, MlfValue *a) {
    (void)env;
    (void)a;
    exit(23);
}

int main(void) {
    mlf_require_runtime_v9_abi();

    /* Edge-case no-ops must not crash */
    mlf_register_roots(NULL, NULL);
    mlf_register_roots(&static_globals, NULL);
    mlf_register_roots(&static_globals, &static_globals);
    mlf_register_roots(&static_globals + 1, &static_globals);

    populate_roots();
    scrub_and_gc_pressure();

    /* Verify untraced-heap registered roots survived 6 full GC rounds + stack scrub */
    for (size_t i = 0; i < 16; ++i) {
        char buf[64];
        snprintf(buf, sizeof(buf), "untraced-root-payload-%zu", i);
        MlfValue *pair = untraced_table[i];
        if (mlf_tag(pair) != 77) exit(30);
        check_string(mlf_field(pair, 0), buf);
        check_int(mlf_field(pair, 1), "1000000000000000000000000000000");
    }

    /* Verify static_globals survived + dead odd import slots stayed NULL */
    if (mlf_tag(static_globals.root) != 88) exit(31);
    check_string(mlf_field(static_globals.root, 0), "crate-root");
    check_int(mlf_field(static_globals.root, 1), "42");
    for (size_t i = 0; i < 8; ++i) {
        char buf[64];
        snprintf(buf, sizeof(buf), "import-slot-%zu", i);
        if (i % 2 == 0) {
            check_string(static_globals.imports[i], buf);
        } else if (static_globals.imports[i] != NULL) {
            exit(32);
        }
        if (mlf_tag(static_globals.slots[i]) != 99) exit(33);
        check_string(mlf_field(static_globals.slots[i], 0), buf);
    }

    /* Verify env == NULL thunk / closure / closure_multi reading static_globals */
    MlfValue *th = mlf_thunk(null_env_thunk_code, NULL);
    MlfValue *cl = mlf_closure(null_env_closure_code, NULL);
    MlfValue *cm = mlf_closure_multi(null_env_multi2_fallback, NULL, &null_env_multi2_desc);
    static_globals.slots[0] = th;
    static_globals.slots[1] = cl;
    static_globals.slots[2] = cm;
    scrub_and_gc_pressure();

    check_string(mlf_force(static_globals.slots[0]), "import-slot-0import-slot-2");
    check_string(mlf_apply1(static_globals.slots[1], mlf_string(":ok", 3)), "import-slot-4:ok");
    check_string(mlf_apply2(static_globals.slots[2], mlf_string(":", 1), mlf_string("multi", 5)), "import-slot-6:multi");

    puts("runtime static roots: mlf_register_roots and env==NULL closures passed");
    return 0;
}
