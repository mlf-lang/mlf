#include "mlf_runtime.h"
#include <assert.h>
#include <gc.h>
#include <gc/gc_mark.h>
#include <stdio.h>
#include <string.h>

extern MlfValue *probe_force(MlfValue *);
static unsigned calls;
#ifdef MLF_ALLOCATION_AUDIT
static unsigned constructed;
void mlf_bench_constructed_node(int64_t identity) { assert(identity == 17); ++constructed; }
#endif
static MlfValue *returned(MlfEnv *env, MlfValue *argument) {
    (void)argument;
    ++calls;
    return mlf_env_get(env, 0);
}
static MlfValue *failed(MlfEnv *env, MlfValue *argument) {
    (void)env; (void)argument;
    puts("before generated force failure");
    return mlf_force(NULL);
}
static MlfValue *entered(MlfEnv *env, MlfValue *argument) {
    return probe_force(returned(env, argument));
}
static MlfValue *suspend(MlfValue *value, MlfCode code) {
    MlfEnv *env = mlf_env_new(1);
    mlf_env_set(env, 0, value);
    return mlf_thunk(code, env);
}
/* A private single-capture callback receives the value directly. Hold it as
 * the only strong edge through a collection, then retain just the updated
 * thunk while the old capture disappears. */
static MlfValue *raw_thunk;
static void **raw_weak;
static unsigned raw_calls;
static MlfValue *read_raw(MlfEnv *capture, MlfValue *argument) {
    (void)argument;
    ++raw_calls;
    mlf_gc_collect();
    return mlf_string_length((MlfValue *)capture);
}
__attribute__((noinline)) static void make_raw(void) {
    MlfValue *value = mlf_string("captured", 8);
    if (!mlf_gc_is_oldgen_active() && GC_base(value)) {
        raw_weak = GC_MALLOC_ATOMIC(sizeof(void *));
        *raw_weak = value;
        assert(GC_general_register_disappearing_link(raw_weak, GC_base(value)) == GC_SUCCESS);
    } else {
        raw_weak = NULL;
    }
    raw_thunk = mlf_thunk(read_raw, (MlfEnv *)value);
}
__attribute__((noinline)) static void enter_raw(void) {
    mlf_gc_collect();
    assert((!raw_weak || *raw_weak) && raw_calls == 0);
    assert(probe_force(raw_thunk) == mlf_integer("8") && raw_calls == 1);
    assert(probe_force(raw_thunk) == mlf_integer("8") && raw_calls == 1);
}
static void raw_capture(void) {
    mlf_register_roots(&raw_thunk, &raw_thunk + 1);
    make_raw();
    enter_raw();
    for (unsigned i = 0; i < 12; ++i) {
        (void)GC_clear_stack(NULL);
        mlf_gc_collect();
    }
    assert((!raw_weak || !*raw_weak) && probe_force(raw_thunk) == mlf_integer("8") && raw_calls == 1);
    raw_thunk = NULL;
}
static MlfValue *poison(MlfEnv *env, MlfValue *argument) {
    (void)env; (void)argument;
    assert(0 && "force demanded a lazy field or capture");
    return NULL;
}

static unsigned applications;
static MlfValue *identity(MlfEnv *env, MlfValue *argument) {
    (void)env;
    ++applications;
    return argument;
}

static void ready_values_and_applications(void) {
    MlfValue *lazy = mlf_thunk(poison, NULL);
    MlfEnv *fields = mlf_env_new(3);
    for (unsigned i = 0; i < 3; ++i) mlf_env_set(fields, i, lazy);
    MlfValue *ready[] = {
        mlf_integer("-17"), mlf_integer("4611686018427387904"),
        mlf_boolean(0), mlf_boolean(1), mlf_constructor(17, 0),
        mlf_double(1.25), mlf_string("ready", 5),
        mlf_closure(poison, fields), mlf_native_io(poison, fields),
        mlf_constructor1(17, lazy), mlf_constructor2(17, lazy, lazy),
        mlf_constructor_fields(17, fields), mlf_constructor(17, 3), mlf_primitive(8)
    };
    for (size_t i = 0; i < sizeof ready / sizeof ready[0]; ++i) {
        assert(probe_force(ready[i]) == ready[i]);
        MlfValue *hole = mlf_hole();
        mlf_fill(hole, ready[i]);
        assert(probe_force(hole) == ready[i]);
    }

    unsigned before = calls;
    MlfValue *leaf = ready[6];
    MlfValue *thunk = suspend(leaf, returned);
    MlfValue *application = mlf_application(mlf_closure(identity, NULL), thunk);
    MlfValue *chain = application;
    for (unsigned i = 0; i < 20000; ++i) {
        MlfValue *hole = mlf_hole();
        mlf_fill(hole, chain);
        chain = hole;
    }
    mlf_gc_collect();
    assert(probe_force(chain) == leaf);
    assert(probe_force(thunk) == leaf && probe_force(application) == leaf);
    assert(probe_force(chain) == leaf && calls == before + 1 && applications == 1);

    MlfValue *cycle = mlf_hole();
    MlfValue *node = mlf_constructor1(17, cycle);
    mlf_fill(cycle, node);
    assert(probe_force(cycle) == node && probe_force(mlf_field(node, 0)) == node);
}

int main(int argc, char **argv) {
    assert(argc == 2);
    GC_set_all_interior_pointers(0);
    mlf_require_runtime_v9_abi();
    if (!strcmp(argv[1], "null")) { probe_force(NULL); return 99; }
    if (!strcmp(argv[1], "failure-order")) {
        probe_force(mlf_thunk(failed, NULL));
        puts("after generated force failure");
        return 99;
    }
    if (!strcmp(argv[1], "hole")) { probe_force(mlf_hole()); return 99; }
    if (!strcmp(argv[1], "cycle-indirection")) {
        MlfValue *a = mlf_hole(), *b = mlf_hole();
        mlf_fill(a, b); mlf_fill(b, a);
        probe_force(a);
        return 99;
    }
    if (!strcmp(argv[1], "cycle-enter") || !strcmp(argv[1], "cycle-return")) {
        MlfEnv *env = mlf_env_new(1);
        MlfValue *value = mlf_thunk(!strcmp(argv[1], "cycle-enter") ? entered : returned, env);
        mlf_env_set(env, 0, value);
        probe_force(value);
        return 99;
    }
    assert(!strcmp(argv[1], "success"));
    raw_capture();
    MlfValue *leaf = mlf_constructor1(17, mlf_integer("42"));
    MlfValue *shared = suspend(leaf, returned);
    assert(probe_force(shared) == leaf && calls == 1);
    assert(probe_force(shared) == leaf && calls == 1);
    MlfValue *closure = mlf_closure(returned, NULL);
    assert(probe_force(closure) == closure && calls == 1);
    MlfValue *integer = mlf_integer("123");
    assert(probe_force(integer) == integer);
    MlfValue *boolean = mlf_boolean(1);
    assert(probe_force(boolean) == boolean);
    MlfValue *spine = leaf;
    for (unsigned i = 0; i < 100000; ++i) spine = suspend(spine, returned);
    assert(probe_force(spine) == leaf && calls == 100001);
    assert(probe_force(spine) == leaf && calls == 100001);
    MlfValue *alias = mlf_hole();
    mlf_fill(alias, spine);
    assert(probe_force(alias) == leaf && calls == 100001);
#ifdef MLF_ALLOCATION_AUDIT
    assert(constructed == 1);
#endif
    ready_values_and_applications();
    puts("generated force: sharing, canonical values, long spines and no-interior GC passed");
    return 0;
}
