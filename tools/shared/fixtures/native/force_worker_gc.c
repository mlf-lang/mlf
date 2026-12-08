#include "mlf_runtime.h"
#include <gc.h>
#include <stdio.h>
#include <string.h>

extern MlfValue *audit_force(MlfValue *);
static unsigned evaluations;

static MlfValue *read_environment(MlfEnv *env, MlfValue *unused) {
    (void)unused;
    ++evaluations;
    mlf_gc_collect();
    return mlf_env_get(env, 0);
}

static MlfValue *enter_again(MlfEnv *env, MlfValue *unused) {
    (void)unused;
    return audit_force(mlf_env_get(env, 0));
}

static MlfValue *identity(MlfEnv *env, MlfValue *argument) {
    (void)env;
    return argument;
}

static MlfValue *indirect(MlfValue *value) {
    MlfValue *slot = mlf_hole();
    mlf_fill(slot, value);
    return slot;
}

int main(int argc, char **argv) {
    if (argc != 2) return 2;
    if (!mlf_gc_is_oldgen_active()) {
        GC_set_all_interior_pointers(0);
    }
    const char *mode = argv[1];
    if (strcmp(mode, "null") == 0) { audit_force(NULL); return 2; }
    if (strcmp(mode, "hole") == 0) { audit_force(mlf_hole()); return 2; }
    if (strcmp(mode, "cycle") == 0) {
        MlfEnv *env = mlf_env_new(1);
        MlfValue *thunk = mlf_thunk(enter_again, env);
        mlf_env_set(env, 0, thunk);
        audit_force(thunk);
        return 2;
    }
    MlfValue *small = mlf_integer("42"), *ready = mlf_string("retained", 8);
    MlfEnv *env = mlf_env_new(1);
    mlf_env_set(env, 0, ready);
    MlfValue *thunk = mlf_thunk(read_environment, env);
    MlfValue *xs[] = { small, ready, indirect(small), indirect(ready), indirect(indirect(thunk)), thunk };
    MlfValue *ys[] = { small, ready, small, ready, ready, ready };
    uint64_t was = mlf_gc_major_count();
    for (unsigned i = 0; i < sizeof(xs) / sizeof(xs[0]); ++i) {
        if (audit_force(xs[i]) != ys[i] || audit_force(xs[i]) != ys[i]) return 3;
    }
    if (evaluations != 1 || mlf_gc_major_count() == was) return 4;
    if (audit_force(mlf_application(mlf_closure(identity, NULL), xs[2])) != small) return 5;
    if (strcmp(mode, "check") != 0) return 2;
    puts("ok");
    return 0;
}
