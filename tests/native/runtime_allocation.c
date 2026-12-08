/* Allocation and constructor ABI checks independent of generated LLVM. */
#include "mlf_runtime.h"
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <gc/gc.h>
#include <gc/gc_mark.h>

static unsigned calls;
enum { ZERO_ENVIRONMENT_ROUNDS = 100 };
static void require(int condition, const char *message) {
    if (!condition) { fprintf(stderr, "runtime allocation: %s\n", message); exit(90); }
}

static MlfValue *poison(MlfEnv *env, MlfValue *argument) {
    (void)env; (void)argument;
    fputs("runtime allocation: forced a lazy field\n", stderr);
    exit(91);
}

static MlfValue *counted(MlfEnv *env, MlfValue *argument) {
    (void)argument;
    ++calls;
    mlf_gc_collect();
    return mlf_env_get(env, 0);
}

/* Use the public generated-code layout, independently of the accessors.
 * ABI v9 WHNF pointers carry Bit-3 tag (raw + 8). */
static void *base_of(MlfValue *value) {
    return (void *)((uintptr_t)value & ~(uintptr_t)15u);
}

static unsigned char *fields_of(MlfValue *value) {
    return (unsigned char *)base_of(value) + 24;
}

static MlfValue *field_at(unsigned char *fields, size_t index) {
    MlfValue *value;
    memcpy(&value, fields + 8 * index, sizeof value);
    return value;
}

static void put_field(unsigned char *fields, size_t index, MlfValue *value) {
    memcpy(fields + 8 * index, &value, sizeof value);
}

static void check_empty_slots(MlfEnv *env, size_t count) {
    for (size_t i = 0; i < count; ++i) {
        MlfValue *field;
        memcpy(&field, (const unsigned char *)env + 8 + 8 * i, sizeof field);
        require(field == NULL, "fresh environment contains a stale pointer");
    }
}

static void constructor(size_t count) {
    MlfValue *answer = mlf_integer("42"), *hole = mlf_hole();
    MlfEnv *capture = mlf_env_new(1);
    mlf_env_set(capture, 0, answer);
    MlfValue *shared = mlf_thunk(counted, capture);
    MlfValue *unused = mlf_thunk(poison, mlf_env_new(0));
    MlfValue *value = mlf_constructor_new(93, count);
    unsigned char *fields = fields_of(value);
    for (size_t i = 0; i < count; ++i) require(field_at(fields,i) == NULL, "fresh field is not empty");
    for (size_t i = 0; i < count; ++i) {
        MlfValue *field = i == 1 ? unused : i == count - 1 ? hole : shared;
        put_field(fields, i, field);
    }
    mlf_fill(hole, value);
    mlf_gc_collect();
    require(mlf_tag(value) == 93, "constructor tag changed");
    unsigned previous = calls;
    require(mlf_force(mlf_field(value, 0)) == answer, "constructor field changed");
    require(mlf_force(mlf_field(value, 0)) == answer, "shared field changed");
    require(calls == previous + 1, "field evaluation was not shared");
    require(mlf_field(value, 1) == unused, "lazy field identity changed");
    require(mlf_tag(mlf_field(value, count - 1)) == 93, "recursive field changed");
}

static void zero_environments(void) {
    for (unsigned repetition = 0; repetition < ZERO_ENVIRONMENT_ROUNDS; ++repetition) {
        /* Exercise every small environment size class and the uncached path. */
        for (size_t count = 0; count <= 40; ++count) {
            MlfEnv *env = mlf_env_new(count);
            check_empty_slots(env, count);
            for (size_t i = 0; i < count; ++i)
                mlf_env_set(env, i, mlf_integer("91"));
        }
        mlf_gc_collect();
    }
}

/* Static/heap roots need the registered displacement when arbitrary interior
 * pointers are disabled. A stack root alone would not test that requirement. */
static MlfValue *escaped_owner;
static unsigned char *escaped_fields;

__attribute__((noinline)) static unsigned char *escape_environment(void) {
    MlfValue *value = mlf_constructor_new(67, 17);
    unsigned char *fields = fields_of(value);
    for (size_t i = 0; i < 17; ++i) put_field(fields, i, mlf_integer("42"));
    if (mlf_nursery_span != 0) escaped_owner = value;
    return fields;
}

__attribute__((noinline)) static void churn(void) {
    volatile uintptr_t scratch[512] = {0};
    for (unsigned i = 0; i < 1000000; ++i) {
        size_t count = i % 32;
        MlfEnv *env = mlf_env_new(count);
        check_empty_slots(env, count);
        if (count) mlf_env_set(env, count - 1, mlf_integer("91"));
    }
    GC_reachable_here(scratch);
}

static size_t check_retention(void) {
    if (mlf_nursery_span != 0) mlf_register_roots(&escaped_owner, &escaped_owner + 1);
    else if (mlf_gc_is_oldgen_active()) mlf_register_roots(&escaped_fields, &escaped_fields + 1);
    escaped_fields = escape_environment();
    uint64_t collections = mlf_gc_major_count();
    churn();
    mlf_gc_collect();
    if (mlf_nursery_span == 0) {
        require(mlf_gc_major_count() > collections + 10, "retention probe did not collect repeatedly");
    }
    unsigned char *fields = mlf_nursery_span != 0 ? fields_of(escaped_owner) : escaped_fields;
    for (size_t i = 0; i < 17; ++i) {
        MlfValue *entry = field_at(fields, i);
        require(mlf_truth(mlf_eq_int(entry, mlf_integer("42"))), "lost a fields-only root");
    }
    escaped_owner = NULL;
    escaped_fields = NULL;
    mlf_gc_collect();
    mlf_gc_collect();
    size_t retained = mlf_gc_is_oldgen_active() ? mlf_gc_live_bytes() : (GC_get_heap_size() - GC_get_free_bytes());
    size_t heap_bytes = mlf_gc_is_oldgen_active() ? mlf_gc_mapped_bytes() : GC_get_heap_size();
    require(retained < 4 * 1024 * 1024, "allocator retains discarded allocation history");
    require(heap_bytes <= 8 * 1024 * 1024, "allocator bypassed the heap limit");
    return retained;
}

static MlfValue *volatile ctor2_root;
static void *volatile disp24_root;
static void *volatile disp32_root;

static void **alloc_weak(void *obj) {
    void **slot = GC_MALLOC_ATOMIC(sizeof(void *));
    require(slot != NULL, "weak link allocation failed");
    *slot = obj;
    require(GC_GENERAL_REGISTER_DISAPPEARING_LINK(slot, GC_base(obj)) == GC_SUCCESS,
            "register disappearing link failed");
    return slot;
}

__attribute__((noinline)) static void **install_ctor2_last_word(void) {
    MlfValue *leaf = mlf_string("last-word-survivor", 18);
    void **weak = alloc_weak(leaf);
    ctor2_root = mlf_constructor2(13, mlf_integer("1"), leaf);
    return weak;
}

__attribute__((noinline)) static void install_displaced_roots(void ***w24, void ***w32) {
    MlfValue *a = mlf_constructor_new(17, 4);
    MlfValue *b = mlf_constructor_new(18, 4);
    *w24 = alloc_weak(a);
    *w32 = alloc_weak(b);
    disp24_root = (unsigned char *)base_of(a) + 24;
    disp32_root = (unsigned char *)base_of(b) + 32;
}

__attribute__((noinline)) static void clobber_stack(void) {
    volatile unsigned char buf[2048];
    for (size_t i = 0; i < sizeof buf; ++i) buf[i] = 0;
}

#if !defined(_WIN32)
static MlfValue *captured_arg;
static MlfValue *capture_arg_cb(MlfEnv *env, MlfValue *arg) {
    (void)env;
    captured_arg = arg;
    return mlf_prim1(0, mlf_constructor(1, 0)); /* IO_RETURN () */
}

__attribute__((noinline)) static void install_gc_args(void) {
    if (mlf_gc_is_oldgen_active()) {
        char **vec = (char **)malloc(2 * sizeof(char *));
        char *buf = (char *)malloc(32);
        require(vec != NULL && buf != NULL, "gc argv allocation failed");
        memcpy(buf, "xxxxxhello-arg", 15);
        vec[0] = "prog";
        vec[1] = buf + 5;
        mlf_set_args(2, vec);
        memset(buf, 'Z', 15);
        vec[1] = "clobbered";
        free(buf);
        free(vec);
        return;
    }
    char **vec = GC_MALLOC(2 * sizeof(char *));
    char *buf = GC_MALLOC_ATOMIC(32);
    require(vec != NULL && buf != NULL, "gc argv allocation failed");
    memcpy(buf, "xxxxxhello-arg", 15);
    vec[0] = "prog";
    vec[1] = buf + 5;
    mlf_set_args(2, vec);
    memset(buf, 'Z', 15);
    vec[1] = "clobbered";
}
#endif

static void check_granules_and_atomic(int expect_no_interior) {
    if (expect_no_interior && !getenv("GC_ALL_INTERIOR_POINTERS")) {
        if (!mlf_gc_is_oldgen_active()) {
            require(GC_get_all_interior_pointers() == 0,
                    "runtime should disable arbitrary interior pointers by default");
#if !defined(GC_DEBUG) && !defined(GC_DEBUG_REPLACEMENT) && !defined(MLF_ALLOCATION_AUDIT)
            MlfValue *s = mlf_string("short", 5);
            MlfValue *d = mlf_double(3.5);
            MlfValue *bi = mlf_integer("9223372036854775807");
            MlfValue *c2 = mlf_constructor2(11, s, d);
            void *ca2 = mlf_constructor_allocate(11, 2);
            void *ca3 = mlf_constructor_allocate(12, 3);
            MlfEnv *e0 = mlf_env_new(0);
            MlfEnv *e1 = mlf_env_new(1);
            MlfEnv *e3 = mlf_env_new(3);
            int atomic_kind = GC_get_kind_and_size(GC_MALLOC_ATOMIC(32), NULL);
            int traced_kind = GC_get_kind_and_size(GC_MALLOC(32), NULL);
            require(atomic_kind != traced_kind, "collector atomic and traced kinds should differ");
            require(GC_size(base_of(d)) == 32, "DOUBLE should fit in a 32-byte atomic granule");
            require(GC_get_kind_and_size(base_of(d), NULL) == atomic_kind, "DOUBLE should use atomic heap");
            require(GC_size(base_of(bi)) == 32, "boxed Int should fit in a 32-byte atomic granule");
            require(GC_get_kind_and_size(base_of(bi), NULL) == atomic_kind, "boxed Int should use atomic heap");
            require(GC_base(e0) == NULL, "empty environment should not heap-allocate");
            if (mlf_nursery_span == 0) {
                require(GC_size(base_of(s)) == 32, "STRING header should fit in a 32-byte granule");
                require(GC_get_kind_and_size(base_of(s), NULL) == traced_kind, "STRING header should stay traced");
                require(GC_size(base_of(c2)) == 32, "CONSTRUCTOR_2 should fit in a 32-byte granule");
                require(GC_get_kind_and_size(base_of(c2), NULL) == traced_kind, "CONSTRUCTOR_2 should stay traced");
                require(GC_size(ca2) == 32, "compact 2-field constructor should fit in 32 bytes");
                require(GC_size(ca3) == 48, "compact 3-field constructor should fit in 48 bytes");
                require(GC_size(e1) == 16, "1-slot environment should fit in a 16-byte granule");
                require(GC_get_kind_and_size(e1, NULL) == traced_kind, "MlfEnv should stay traced");
                require(GC_size(e3) == 32, "3-slot environment should fit in a 32-byte granule");
            } else {
                require(((uintptr_t)base_of(s) - mlf_nursery_base) < mlf_nursery_span, "STRING header should allocate in nursery");
                require(((uintptr_t)base_of(c2) - mlf_nursery_base) < mlf_nursery_span, "CONSTRUCTOR_2 should allocate in nursery");
                require(((uintptr_t)ca2 - mlf_nursery_base) < mlf_nursery_span, "compact 2-field constructor should allocate in nursery");
                require(((uintptr_t)ca3 - mlf_nursery_base) < mlf_nursery_span, "compact 3-field constructor should allocate in nursery");
                require(((uintptr_t)e1 - mlf_nursery_base) < mlf_nursery_span, "1-slot environment should allocate in nursery");
                require(((uintptr_t)e3 - mlf_nursery_base) < mlf_nursery_span, "3-slot environment should allocate in nursery");
            }
#endif
            if (mlf_nursery_span == 0) {
                /* Verify the final word of a 32-byte CONSTRUCTOR_2 is still traced,
                 * and that releasing the root allows collection (negative control). */
                void **weak_leaf = install_ctor2_last_word();
                clobber_stack();
                mlf_gc_collect();
                mlf_gc_collect();
                require(*weak_leaf != NULL, "32-byte constructor last word was collected while live");
                require(mlf_field(ctor2_root, 1) != NULL, "32-byte constructor last word lost");
                ctor2_root = NULL;
                clobber_stack();
                mlf_gc_collect();
                mlf_gc_collect();
                require(*weak_leaf == NULL, "32-byte constructor last word stayed alive after root release");

                /* Verify registered +24 and +32 displacements retain wide constructors
                 * under normal, GC_DEBUG, and GC_DEBUG_REPLACEMENT builds. */
                void **w24 = NULL, **w32 = NULL;
                install_displaced_roots(&w24, &w32);
                clobber_stack();
                mlf_gc_collect();
                mlf_gc_collect();
                require(*w24 != NULL && *w32 != NULL, "registered +24/+32 displacement failed to retain object");
                disp24_root = NULL;
                disp32_root = NULL;
                clobber_stack();
                mlf_gc_collect();
                mlf_gc_collect();
                require(*w24 == NULL && *w32 == NULL, "displaced constructor stayed alive after root release");
            }
        } else {
            MlfValue *s = mlf_string("short", 5);
            MlfValue *d = mlf_double(3.5);
            MlfValue *c2 = mlf_constructor2(11, s, d);
            void *ca2 = mlf_constructor_allocate(11, 2);
            void *ca3 = mlf_constructor_allocate(12, 3);
            MlfEnv *e0 = mlf_env_new(0);
            MlfEnv *e1 = mlf_env_new(1);
            MlfEnv *e3 = mlf_env_new(3);
            require(e0 == mlf_env_new(0), "empty environment should return canonical sentinel");
            if (mlf_nursery_span != 0) {
                require(((uintptr_t)base_of(s) - mlf_nursery_base) < mlf_nursery_span, "STRING header should allocate in nursery");
                require(((uintptr_t)base_of(c2) - mlf_nursery_base) < mlf_nursery_span, "CONSTRUCTOR_2 should allocate in nursery");
                require(((uintptr_t)ca2 - mlf_nursery_base) < mlf_nursery_span, "compact 2-field constructor should allocate in nursery");
                require(((uintptr_t)ca3 - mlf_nursery_base) < mlf_nursery_span, "compact 3-field constructor should allocate in nursery");
                require(((uintptr_t)e1 - mlf_nursery_base) < mlf_nursery_span, "1-slot environment should allocate in nursery");
                require(((uintptr_t)e3 - mlf_nursery_base) < mlf_nursery_span, "3-slot environment should allocate in nursery");
            } else {
                /* Verify registered static roots trace CONSTRUCTOR_2 last word AND
                 * displaced +24/+32 interior pointers in precise old-gen. */
                mlf_register_roots((void *)&ctor2_root, (char *)&ctor2_root + sizeof ctor2_root);
                mlf_register_roots((void *)&disp24_root, (char *)&disp24_root + sizeof disp24_root);
                mlf_register_roots((void *)&disp32_root, (char *)&disp32_root + sizeof disp32_root);
                MlfValue *leaf = mlf_string("last-word-survivor", 18);
                ctor2_root = mlf_constructor2(13, mlf_integer("1"), leaf);
                MlfValue *a = mlf_constructor_new(17, 4);
                MlfValue *b = mlf_constructor_new(18, 4);
                put_field(fields_of(a), 0, mlf_integer("24"));
                put_field(fields_of(b), 1, mlf_integer("32"));
                disp24_root = (unsigned char *)base_of(a) + 24;
                disp32_root = (unsigned char *)base_of(b) + 32;
                a = NULL; b = NULL; leaf = NULL;
                clobber_stack();
                mlf_gc_collect();
                mlf_gc_collect();
                require(mlf_truth(mlf_prim2(12, mlf_field(ctor2_root, 1), mlf_string("last-word-survivor", 18))),
                        "32-byte constructor last word lost in precise old-gen");
                require(mlf_truth(mlf_eq_int(field_at((unsigned char *)disp24_root, 0), mlf_integer("24"))),
                        "registered +24 displacement failed to retain object in precise old-gen");
                require(mlf_truth(mlf_eq_int(field_at((unsigned char *)disp32_root, 0), mlf_integer("32"))),
                        "registered +32 displacement failed to retain object in precise old-gen");
                ctor2_root = NULL;
                disp24_root = NULL;
                disp32_root = NULL;
                clobber_stack();
                mlf_gc_collect();
                mlf_gc_collect();
            }
        }
    }
    /* Stress interior string_slice and khash PTRFREE flags under repeated GC. */
    MlfValue *src = mlf_string("0123456789abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ", 62);
    MlfValue *tbl = mlf_new_int_table();
    for (int i = 0; i < 512; ++i) {
        MlfValue *slice = mlf_prim3(48, src, mlf_integer("10"), mlf_integer("16"));
        require(mlf_truth(mlf_prim2(12, slice, mlf_string("abcdefghijklmnop", 16))),
                "string slice corrupted under GC");
        MlfValue *k = (MlfValue *)(uintptr_t)(((uint64_t)(int64_t)i << 1) | 1);
        MlfValue *v = (MlfValue *)(uintptr_t)(((uint64_t)(int64_t)(i * 7) << 1) | 1);
        mlf_write_int_table(tbl, k, v);
        if ((i & 63) == 63) mlf_gc_collect();
    }
    MlfValue *got = mlf_read_int_table(tbl, (MlfValue *)(uintptr_t)(((uint64_t)511 << 1) | 1));
    require(mlf_truth(mlf_eq_int(got, mlf_integer("3577"))), "int table value lost under GC");
#if !defined(_WIN32)
    /* Verify GC-owned embedded argv vectors and interior arg slices survive GC. */
    mlf_register_roots(&captured_arg, &captured_arg + 1);
    captured_arg = NULL;
    install_gc_args();
    clobber_stack();
    for (int i = 0; i < 4; ++i) mlf_gc_collect();
    MlfValue *read_arg = mlf_prim2(1, mlf_prim1(61, mlf_integer("0")), mlf_closure(capture_arg_cb, NULL));
    require(mlf_run(read_arg, 1) == 0, "installed gc argv getArg failed");
    require(captured_arg != NULL && mlf_truth(mlf_prim2(12, captured_arg, mlf_string("hello-arg", 9))),
            "installed gc argv content lost under GC");
    captured_arg = NULL;
    /* Repeatedly replace a large argument under the 8 MiB heap cap. */
    char big_arg[32769];
    memset(big_arg, 'a', sizeof big_arg - 1);
    big_arg[sizeof big_arg - 1] = 0;
    char *big_vec[] = {"prog", big_arg, NULL};
    for (int i = 0; i < 320; ++i) mlf_set_args(2, big_vec);
    mlf_set_args(0, NULL);
#endif
}

static int gc_defaults(int api_cap) {
    if (api_cap) mlf_gc_set_max_heap_bytes(8 * 1024 * 1024);
    MlfEnv *env = mlf_env_new(1);
    mlf_env_set(env, 0, mlf_integer("42"));
    require(mlf_truth(mlf_eq_int(mlf_env_get(env, 0), mlf_integer("42"))), "lost an environment slot");
    printf("{\"heap_bytes\":%zu,\"divisor\":%zu}\n", mlf_gc_configured_heap_bytes(), mlf_gc_free_space_divisor());
    return 0;
}

/* After 2,000 updates, only the current 64 KiB capture may stay live. */
static unsigned remaining = 2000;
static const char payload[65536];
static MlfValue *spine_step(MlfEnv *env, MlfValue *ignored);
static MlfValue *new_step(void) {
    MlfEnv *env = mlf_env_new(1);
    mlf_env_set(env, 0, mlf_string(payload, sizeof payload));
    return mlf_thunk(spine_step, env);
}
static MlfValue *spine_step(MlfEnv *env, MlfValue *ignored) {
    (void)ignored;
    MlfValue *length = mlf_string_length(mlf_env_get(env, 0));
    require(mlf_truth(mlf_eq_int(length, mlf_integer("65536"))), "spine lost a live closure capture");
    if (remaining) {
        --remaining;
        return new_step();
    }
    mlf_gc_collect();
    size_t retained = mlf_gc_is_oldgen_active() ? mlf_gc_live_bytes() : (GC_get_heap_size() - GC_get_free_bytes());
    require(retained <= 4 * 1024 * 1024, "spine retained obsolete captures");
    return mlf_integer("42");
}
static unsigned application_calls;

static MlfValue *counted_identity(MlfEnv *env, MlfValue *argument) {
    (void)env;
    ++application_calls;
    return argument;
}

/* The bottom thunk collects while the mixed application and hole spine is
 * being updated. Forcing aliases later must find the same memoized result. */
static void collected_aliases(void) {
    MlfValue *leaf = mlf_constructor1(19, mlf_integer("37"));
    MlfEnv *env = mlf_env_new(1);
    mlf_env_set(env, 0, leaf);
    MlfValue *bottom = mlf_thunk(counted, env);
    MlfValue *chain = bottom;
    MlfValue *middle = NULL;
    MlfValue *id = mlf_closure(counted_identity, NULL);
    unsigned previous = calls;
    for (unsigned i = 0; i < 2048; ++i) {
        MlfValue *hole = mlf_hole();
        mlf_fill(hole, chain);
        chain = mlf_application(id, hole);
        if (i == 1024) middle = chain;
    }
    require(mlf_force(chain) == leaf, "collected update spine changed");
    mlf_gc_collect();
    require(mlf_force(middle) == leaf, "middle alias lost its update");
    require(mlf_force(bottom) == leaf, "bottom alias lost its update");
    require(calls == previous + 1 && application_calls == 2048,
            "forcing an alias repeated an evaluated call");
}

static int gc_spine(void) {
    require(mlf_truth(mlf_eq_int(mlf_force(new_step()), mlf_integer("42"))), "spine changed its result");
    MlfValue *cycle = mlf_hole();
    mlf_fill(cycle, mlf_constructor1(17, cycle));
    require(mlf_tag(mlf_field(mlf_force(cycle), 0)) == 17, "spine changed a recursive data cycle");
    collected_aliases();
    puts("GC spine: captures, result and recursive cycle passed");
    return 0;
}

int main(int argc, char **argv) {
    require(argc == 2, "expected one probe mode");
    const char *mode = argv[1];
    if (!strcmp(mode, "gc-defaults")) return gc_defaults(0);
    if (!strcmp(mode, "gc-api-cap")) return gc_defaults(1);
    if (!strcmp(mode, "gc-spine")) return gc_spine();
    mlf_gc_set_max_heap_bytes(8 * 1024 * 1024);
    if (!strcmp(mode, "no-interior")) GC_set_all_interior_pointers(0);
    if (!strcmp(mode, "incremental")) GC_enable_incremental();
    if (!strcmp(mode, "negative-tag")) (void)mlf_constructor_new(-1, 3);
    else if (!strcmp(mode, "short")) (void)mlf_constructor_new(1, 2);
    else if (!strcmp(mode, "overflow")) (void)mlf_constructor_new(1, UINT64_MAX);
    else if (!strcmp(mode, "unset-slot")) (void)mlf_field(mlf_constructor_new(1, 17), 16);
    else {
        require(!strcmp(mode, "success") || !strcmp(mode, "no-interior") || !strcmp(mode, "incremental"),
                "unknown probe mode");
        const size_t arities[] = {3, 4, 5, 17, 18, 33, 257};
        for (size_t i = 0; i < sizeof arities / sizeof *arities; ++i) constructor(arities[i]);
        check_granules_and_atomic(!strcmp(mode, "success") || !strcmp(mode, "no-interior"));
        zero_environments();
        size_t retained = 0;
        retained = check_retention();
        /* Exercise ordinary collector registration/release, then allocate
         * again to catch stale ownership after a complete runtime cleanup. */
        require(mlf_run(mlf_integer("42"), 0) == 0, "cleanup failed");
        constructor(5);
        require(mlf_run(mlf_integer("42"), 0) == 0, "second cleanup failed");
        require(calls == 8, "unexpected field evaluation count");
        printf("{\"constructor_arities\":7,\"field_evaluations\":8,\"zero_environments\":%u,\"retained_bytes\":%zu}\n", 41U * ZERO_ENVIRONMENT_ROUNDS, retained);
        return 0;
    }
    fputs("runtime allocation: invalid operation unexpectedly succeeded\n", stderr);
    return 92;
}
