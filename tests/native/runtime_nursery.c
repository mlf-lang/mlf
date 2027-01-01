/* Bartlett block-structured bump nursery stress and contract suite.
 * Exercises conservative stack pinning, iterative evacuation, write barriers
 * (remset, khash, ST_ARRAY, mlf_completion, MlfRoots, singleTransfer BUSY,
 * direct-slot THUNK, fresh-old >max_obj, active_stacks inline/overflow,
 * BLOCK_TENURED promotion, and v8 inline mlf_nursery_fast bump protocol). */
#if !defined(_WIN32)
#define _DEFAULT_SOURCE 1
#define _POSIX_C_SOURCE 200809L
#endif
#if defined(MLF_SELECTOR_QUEUE_TEST)
/* Standalone, as in runtime_oldgen_unary.c. Duplicate fresh registrations
 * need access to the private worklist, not a new public test hook. */
#include "mlf_runtime.c"
#endif
#include "mlf_runtime.h"
#include "mlf_completion.h"
#include <inttypes.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#if !defined(_WIN32) && !defined(MLF_ALLOCATION_AUDIT)
#include <errno.h>
#include <fcntl.h>
#include <setjmp.h>
#include <signal.h>
#include <sys/wait.h>
#include <unistd.h>
#elif defined(_WIN32)
#include <windows.h>
#endif

extern void mlf_nursery_collect_for_test(void);
extern uint64_t mlf_nursery_promoted_bytes_for_test(void);
extern void mlf_nursery_limit_stack_for_test(void *main_frame);
extern void mlf_nursery_collect_with_masked_rbp_for_test(uintptr_t masked_rbp, uintptr_t mask);
extern void mlf_nursery_geometry_for_test(size_t *out_block_size, size_t *out_os_page_size,
                                          size_t *out_protect_unit, int *out_verify);
extern void mlf_nursery_remset_stats_for_test(size_t *out_remset_count,
                                              size_t *out_fresh_old_count,
                                              size_t *out_worklist_cap,
                                              size_t *out_max_obj);
extern void mlf_nursery_grow_for_test(size_t target_blocks);
extern uintptr_t mlf_nursery_align_base_for_test(uintptr_t raw_base, size_t alloc_size,
                                                 size_t max_span, size_t protect_unit);
extern void mlf_oldgen_set_mark_hard_cap_for_test(size_t cap);
extern uint64_t mlf_oldgen_mark_overflows_for_test(void);
extern void mlf_oldgen_collect_no_pre_minor_for_test(void);

#if defined(MLF_ALLOCATION_AUDIT)
static size_t nursery_audit_ctors;
void mlf_bench_constructed_node(int64_t identity) {
    (void)identity;
    ++nursery_audit_ctors;
}
#endif

static void require(int condition, const char *message) {
    if (!condition) {
        fprintf(stderr, "runtime nursery: %s\n", message);
        exit(90);
    }
}

static inline MlfValue *mk_small(int64_t n) {
    return (MlfValue *)(uintptr_t)(((uint64_t)n << 1) | 1u);
}

static inline int64_t rd_small(MlfValue *v) {
    require(((uintptr_t)v & 1u) == 1u, "expected small tagged integer");
    return (int64_t)(intptr_t)v >> 1;
}

static inline void *untag_val(MlfValue *v);
static inline int is_nursery_addr(const void *p);
static void scrub_stack_16kb(void);

static inline void *untag_val(MlfValue *v) {
    return (void *)((uintptr_t)v & ~(uintptr_t)15u);
}

static inline MlfValue *tag_whnf_raw(void *base) {
    return (MlfValue *)((char *)base + 8);
}

static inline void *rd_ptr_at(const void *base, size_t offset) {
    void *p = NULL;
    memcpy(&p, (const char *)base + offset, sizeof p);
    return p;
}

static inline void wr_ptr_at(void *base, size_t offset, void *p) {
    memcpy((char *)base + offset, &p, sizeof p);
}

static MlfValue *g_roots[32];

#if defined(__GNUC__) || defined(__clang__)
#define NOINLINE __attribute__((noinline))
#elif defined(_MSC_VER)
#define NOINLINE __declspec(noinline)
#else
#define NOINLINE
#endif

static const uintptr_t k_r1_ptr_mask = (uintptr_t)UINT64_C(0xA5A5A5A55A5A5A5A);

static NOINLINE int r1_matches_masked_ptr(const void *v, uintptr_t masked, uintptr_t mask) {
    return (((uintptr_t)v) ^ mask) == masked;
}

static NOINLINE void churn_nursery(size_t iters) {
    for (size_t i = 0; i < iters; ++i) {
        MlfValue *a = mlf_constructor1(1, mk_small((int64_t)i));
        MlfValue *b = mlf_constructor2(2, a, mk_small((int64_t)(i + 1)));
        (void)b;
    }
}

/* --- Test 1: 50K deep linked list evacuation (iterative worklist, 0 stack overflow) --- */
static NOINLINE void build_deep_list(size_t n) {
    MlfValue *cur = mlf_constructor(0, 0);
    for (size_t i = 0; i < n; ++i) {
        MlfValue *elem = mlf_constructor1(10, mk_small((int64_t)i));
        cur = mlf_constructor2(11, elem, cur);
    }
    g_roots[0] = cur;
}

static NOINLINE void test1_deep_list(void) {
    const size_t N = 50000;
    build_deep_list(N);
    churn_nursery(120000);
    mlf_gc_collect();
    churn_nursery(80000);
    MlfValue *cur = g_roots[0];
    for (size_t i = N; i > 0; --i) {
        require(mlf_tag(cur) == 11, "deep list cons tag");
        MlfValue *elem = mlf_field(cur, 0);
        require(mlf_tag(elem) == 10, "deep list elem tag");
        require(rd_small(mlf_field(elem, 0)) == (int64_t)(i - 1), "deep list elem value");
        cur = mlf_field(cur, 1);
    }
    require(mlf_tag(cur) == 0, "deep list nil tag");
    g_roots[0] = NULL;
}

/* --- Test 2: MlfEnv high-32 self-describing tag + .rodata %layout descriptor slot --- */
static const struct { const char *name; uint64_t arity; } k_rodata_layout = { "chain", 3 };

static NOINLINE void setup_env_and_rodata(void) {
    MlfEnv *e = mlf_env_new(3);
    mlf_env_set(e, 0, mlf_constructor1(21, mk_small(101)));
    mlf_env_set(e, 1, mlf_constructor1(22, mk_small(202)));
    mlf_env_set(e, 2, (MlfValue *)(uintptr_t)&k_rodata_layout);
    g_roots[1] = mlf_closure((MlfCode)(uintptr_t)0x1000, e);
}

static NOINLINE void test2_env_and_rodata(void) {
    setup_env_and_rodata();
    churn_nursery(80000);
    mlf_gc_collect();
    churn_nursery(50000);
    MlfEnv *e = (MlfEnv *)rd_ptr_at(untag_val(g_roots[1]), 16);
    require(mlf_tag(mlf_env_get(e, 0)) == 21, "env slot 0 tag");
    require(rd_small(mlf_field(mlf_env_get(e, 0), 0)) == 101, "env slot 0 value");
    require(mlf_tag(mlf_env_get(e, 1)) == 22, "env slot 1 tag");
    require(rd_small(mlf_field(mlf_env_get(e, 1), 0)) == 202, "env slot 1 value");
    require((const void *)mlf_env_get(e, 2) == (const void *)&k_rodata_layout, "rodata layout pointer");
    g_roots[1] = NULL;
}

/* --- Test 3: ST_ARRAY batch THUNK sharing + inline WB + large freeze --- */
static int g_st_thunk_evals;
static MlfValue *st_shared_thunk_cb(MlfEnv *env, MlfValue *arg) {
    (void)env;
    (void)arg;
    ++g_st_thunk_evals;
    return mlf_constructor1(33, mk_small(777));
}

static NOINLINE void setup_st_array(void) {
    MlfValue *th = mlf_thunk(st_shared_thunk_cb, NULL);
    g_roots[2] = mlf_st_new_array(mk_small(500), th);
}

static NOINLINE void write_st_array_both_paths(void) {
    MlfValue *arr = g_roots[2];
    mlf_st_write_array(arr, mk_small(100), mlf_constructor2(34, mk_small(11), mk_small(22)));
    MlfValue **cells = (MlfValue **)rd_ptr_at(untag_val(arr), 16);
    MlfValue *v = mlf_constructor2(35, mk_small(33), mk_small(44));
    cells[200] = v;
    mlf_wb_slot_slow(cells, &cells[200], v);
}

static NOINLINE void test3_st_array_and_freeze(void) {
    g_st_thunk_evals = 0;
    setup_st_array();
    churn_nursery(80000);
    mlf_gc_collect();
    MlfValue *v0 = mlf_force(mlf_st_read_array(g_roots[2], mk_small(0)));
    MlfValue *v499 = mlf_force(mlf_st_read_array(g_roots[2], mk_small(499)));
    require(g_st_thunk_evals == 1, "st array shared thunk evaluated more than once");
    require(mlf_tag(v0) == 33 && rd_small(mlf_field(v0, 0)) == 777, "st array slot 0");
    require(mlf_tag(v499) == 33 && rd_small(mlf_field(v499, 0)) == 777, "st array slot 499");

    write_st_array_both_paths();
    churn_nursery(80000);
    mlf_gc_collect();
    MlfValue *v100 = mlf_st_read_array(g_roots[2], mk_small(100));
    MlfValue *v200 = mlf_st_read_array(g_roots[2], mk_small(200));
    require(mlf_tag(v100) == 34 && rd_small(mlf_field(v100, 0)) == 11 && rd_small(mlf_field(v100, 1)) == 22, "st array write helper");
    require(mlf_tag(v200) == 35 && rd_small(mlf_field(v200, 0)) == 33 && rd_small(mlf_field(v200, 1)) == 44, "st array inline wb");

    g_roots[3] = mlf_st_freeze_array(g_roots[2]);
    g_roots[2] = NULL;
    churn_nursery(80000);
    mlf_gc_collect();
    MlfValue *f200 = mlf_apply1(g_roots[3], mk_small(200));
    require(mlf_tag(f200) == 35 && rd_small(mlf_field(f200, 1)) == 44, "frozen st array");
    g_roots[3] = NULL;
}

/* --- Test 4: remset owner liveness across Major GC + khash resize/promote_table --- */
static NOINLINE void create_dead_remset_owner(void) {
    MlfValue *dead_arr = mlf_st_new_array(mk_small(64), mk_small(0));
    for (int i = 0; i < 64; ++i) {
        mlf_st_write_array(dead_arr, mk_small(i), mlf_constructor1(40, mk_small(i)));
    }
}

static NOINLINE void test4_remset_uaf_and_khash(void) {
    create_dead_remset_owner();
    mlf_gc_collect();
    mlf_gc_collect();
    mlf_nursery_collect_for_test();
    mlf_gc_collect();

    g_roots[4] = mlf_new_int_table();
    for (int64_t k = 0; k < 2000; ++k) {
        mlf_write_int_table(g_roots[4], mk_small(k), mk_small(k * 3 + 7));
        if ((k % 400) == 0) {
            churn_nursery(20000);
            mlf_gc_collect();
        }
    }
    MlfValue *half = mk_small(INT64_C(1) << 61);
    MlfValue *wide = mlf_add_int(half, half);
    mlf_write_int_table(g_roots[4], wide, mk_small(99999));
    churn_nursery(50000);
    mlf_gc_collect();
    require(rd_small(mlf_read_int_table(g_roots[4], wide)) == 99999, "promoted int table wide key");
    for (int64_t k = 0; k < 2000; k += 137) {
        require(rd_small(mlf_read_int_table(g_roots[4], mk_small(k))) == k * 3 + 7, "int table small key");
    }
    g_roots[4] = NULL;
}

/* --- Test 5: strings and raw atomic buffers across Nursery churn --- */
static NOINLINE void test5_strings_and_raw_buffers(void) {
    MlfValue *list = mlf_constructor(2, 0);
    for (int i = 0; i < 100; ++i) {
        MlfValue *s = mlf_string("hello-nursery-", 14);
        list = mlf_constructor2(3, s, list);
    }
    g_roots[5] = list;
    churn_nursery(60000);
    mlf_gc_collect();
    MlfValue *joined = mlf_concat_string_list(g_roots[5]);
    require(rd_small(mlf_string_length(joined)) == 1400, "concat string list length");
    g_roots[5] = NULL;
}

/* ABI v10 helpers for compact THUNK/CLOSURE inline capture slots (base + 16 + 8*i)
 * and packed constructor headers (tag=12 | aux=arity<<16 | identity<<32). */
static inline MlfValue *compact_slot_get(MlfEnv *pseudo_env, size_t idx) {
    MlfValue *v = NULL;
    memcpy(&v, (const char *)pseudo_env + 8u + idx * sizeof(void *), sizeof v);
    return v;
}
static inline void compact_slot_set(void *base_obj, size_t idx, MlfValue *v) {
    wr_ptr_at(base_obj, 16u + idx * sizeof(void *), v);
}
static inline uint64_t pack_v10_obj_hdr(uint8_t tag, uint16_t aux) {
    return (uint64_t)tag | ((uint64_t)aux << 16);
}
static inline uint64_t pack_v10_ctor_hdr(uint8_t arity, uint64_t id) {
    return (uint64_t)12u | ((uint64_t)arity << 8) | (id << 16);
}

/* --- Test 6: singleTransfer compact THUNK BUSY with inline +16 capture slots --- */
static MlfValue *single_transfer_cb(MlfEnv *env, MlfValue *ignored) {
    (void)ignored;
    MlfValue *c0 = compact_slot_get(env, 0);
    wr_ptr_at(env, 8u, mlf_constructor(0, 0));
    churn_nursery(100000);
    mlf_nursery_collect_for_test();
    MlfValue *c2 = compact_slot_get(env, 2);
    MlfValue *c3 = compact_slot_get(env, 3);
    require(mlf_tag(c0) == 60 && rd_small(mlf_field(c0, 0)) == 600, "single transfer slot 0");
    require(mlf_tag(c2) == 62 && rd_small(mlf_field(c2, 0)) == 602, "single transfer slot 2");
    require(mlf_tag(c3) == 63 && rd_small(mlf_field(c3, 0)) == 603, "single transfer slot 3");
    return mlf_constructor2(69, c2, c3);
}

static NOINLINE void setup_single_transfer(void) {
    MlfValue *t = mlf_thunk_new(single_transfer_cb, 4);
    compact_slot_set(t, 0, mlf_constructor1(60, mk_small(600)));
    compact_slot_set(t, 1, mlf_constructor1(61, mk_small(601)));
    compact_slot_set(t, 2, mlf_constructor1(62, mk_small(602)));
    compact_slot_set(t, 3, mlf_constructor1(63, mk_small(603)));
    g_roots[6] = t;
}

static NOINLINE void test6_single_transfer_busy(void) {
    setup_single_transfer();
    MlfValue *res = mlf_force(g_roots[6]);
    require(mlf_tag(res) == 69, "single transfer result tag");
    require(rd_small(mlf_field(mlf_field(res, 0), 0)) == 602, "single transfer result 0");
    require(rd_small(mlf_field(mlf_field(res, 1), 0)) == 603, "single transfer result 1");
    g_roots[6] = NULL;
}

/* --- Test 7: 1-capture direct-slot THUNK (direct MlfValue* and immediate) --- */
static MlfValue *direct_val_cap_cb(MlfEnv *env, MlfValue *ignored) {
    (void)ignored;
    MlfValue *direct = (MlfValue *)env;
    require(mlf_tag(direct) == 71, "direct slot tag");
    return mlf_field(direct, 0);
}

static MlfValue *imm_cap_cb(MlfEnv *env, MlfValue *ignored) {
    (void)ignored;
    return (MlfValue *)env;
}

static NOINLINE void setup_direct_slot_thunks(void) {
    MlfValue *cap = mlf_constructor1(71, mk_small(7171));
    g_roots[7] = mlf_thunk(direct_val_cap_cb, (MlfEnv *)cap);
    g_roots[8] = mlf_thunk(imm_cap_cb, (MlfEnv *)mk_small(7272));
}

static NOINLINE void test7_direct_slot_thunk(void) {
    setup_direct_slot_thunks();
    churn_nursery(80000);
    mlf_gc_collect();
    churn_nursery(40000);
    require(rd_small(mlf_force(g_roots[7])) == 7171, "direct value thunk");
    require(rd_small(mlf_force(g_roots[8])) == 7272, "direct immediate thunk");
    g_roots[7] = g_roots[8] = NULL;
}

/* --- Test 8: >max_obj direct Old-Gen inline-init paths (remset_fresh_old) --- */
static MlfValue *big_thunk_cb(MlfEnv *env, MlfValue *ignored) {
    (void)ignored;
    int64_t sum = 0;
    for (uint64_t i = 0; i < 540; ++i) {
        sum += rd_small(mlf_field(compact_slot_get(env, (size_t)i), 0));
    }
    return mk_small(sum);
}

static NOINLINE void setup_large_fresh_old(void) {
    /* Pre-allocate rooted nursery payloads first so inline batch-fill performs
     * zero intervening allocations (matching compiled MLF init protocol). */
    MlfValue *env_vals = mlf_st_new_array(mk_small(540), mk_small(0));
    MlfValue *th_vals = mlf_st_new_array(mk_small(540), mk_small(0));
    MlfValue *cw_vals = mlf_st_new_array(mk_small(540), mk_small(0));
    g_roots[6] = env_vals;
    g_roots[7] = th_vals;
    g_roots[8] = cw_vals;
    for (int i = 0; i < 540; ++i) {
        mlf_st_write_array(env_vals, mk_small(i), mlf_constructor1(80, mk_small(i)));
        mlf_st_write_array(th_vals, mk_small(i), mlf_constructor1(81, mk_small(i + 1)));
        mlf_st_write_array(cw_vals, mk_small(i), mlf_constructor1(83, mk_small(1000 + i)));
    }

    MlfEnv *big_env = mlf_env_new(540);
    require(!is_nursery_addr(big_env), "540-slot MlfEnv (>4KiB) must allocate directly in Old-Gen");
    for (int i = 0; i < 540; ++i) {
        wr_ptr_at(big_env, 8u + (size_t)i * sizeof(void *), mlf_st_read_array(env_vals, mk_small(i)));
    }
    g_roots[9] = mlf_closure((MlfCode)(uintptr_t)0x2000, big_env);

    MlfValue *big_th = mlf_thunk_new(big_thunk_cb, 540);
    require(!is_nursery_addr(big_th), "540-slot compact THUNK (>4KiB) must allocate directly in Old-Gen");
    for (int i = 0; i < 540; ++i) {
        compact_slot_set(untag_val(big_th), (size_t)i, mlf_st_read_array(th_vals, mk_small(i)));
    }
    g_roots[10] = big_th;

    MlfValue *big_cw = mlf_constructor_new(82, 540);
    require(!is_nursery_addr(big_cw), "540-field WideConstructor (>4KiB) must allocate directly in Old-Gen");
    void *big_cw_base = untag_val(big_cw);
    for (int i = 0; i < 540; ++i) {
        wr_ptr_at(big_cw_base, 16u + (size_t)i * sizeof(void *), mlf_st_read_array(cw_vals, mk_small(i)));
    }
    g_roots[11] = big_cw;

    /* On small blocks (BKB=1/2 -> max_obj <= 1024B), also cover direct Old-Gen
     * FRESH_OLD_CONSTRUCTOR_PACKED (arity 140 => 1128 B > 1024 B, packed +8 layout). */
    size_t max_obj = 0u;
    mlf_nursery_remset_stats_for_test(NULL, NULL, NULL, &max_obj);
    if (mlf_nursery_span != 0 && max_obj <= 1024u) {
        MlfValue *big_cp = mlf_constructor_new(84, 140);
        require(!is_nursery_addr(big_cp), "140-field packed ctor (>1KiB) must bypass small-block nursery");
        void *cp_base = untag_val(big_cp);
        for (int i = 0; i < 140; ++i) {
            wr_ptr_at(cp_base, 8u + (size_t)i * sizeof(void *), mlf_st_read_array(env_vals, mk_small(i)));
        }
        g_roots[5] = big_cp;
    } else {
        g_roots[5] = NULL;
    }
    g_roots[6] = g_roots[7] = g_roots[8] = NULL;
}

static NOINLINE void test8_large_fresh_old(void) {
    setup_large_fresh_old();
    churn_nursery(100000);
    mlf_gc_collect();
    churn_nursery(50000);

    MlfEnv *e = (MlfEnv *)rd_ptr_at(untag_val(g_roots[9]), 16);
    for (int i = 0; i < 540; ++i) {
        require(rd_small(mlf_field(mlf_env_get(e, (uint64_t)i), 0)) == i, "large fresh old env");
    }
    require(rd_small(mlf_force(g_roots[10])) == 146070, "large fresh old thunk (540*541/2)");
    for (uint64_t i = 0; i < 540; ++i) {
        require(rd_small(mlf_field(mlf_field(g_roots[11], i), 0)) == (int64_t)(1000 + i), "large fresh old wide ctor");
    }
    if (g_roots[5] != NULL) {
        for (uint64_t i = 0; i < 140; ++i) {
            require(rd_small(mlf_field(mlf_field(g_roots[5], i), 0)) == (int64_t)i, "large fresh old packed ctor");
        }
    }
    g_roots[5] = g_roots[9] = g_roots[10] = g_roots[11] = NULL;
}

/* --- Test 9: Cyclic HOLE (Old->Nursery mlf_fill) + Old THUNK memoize WB --- */
static MlfValue *old_thunk_returns_nursery_cb(MlfEnv *env, MlfValue *ignored) {
    (void)env;
    (void)ignored;
    return mlf_constructor2(91, mk_small(901), mk_small(902));
}

static NOINLINE void setup_old_hole_and_thunk(void) {
    g_roots[12] = mlf_hole();
    g_roots[13] = mlf_thunk(old_thunk_returns_nursery_cb, NULL);
}

static NOINLINE void fill_old_hole_with_nursery_cycle(void) {
    MlfValue *node = mlf_constructor2(90, mk_small(42), g_roots[12]);
    mlf_fill(g_roots[12], node);
}

static NOINLINE void test9_cycles_and_memoize_wb(void) {
    setup_old_hole_and_thunk();
    churn_nursery(80000);
    fill_old_hole_with_nursery_cycle();
    (void)mlf_force(g_roots[13]);
    churn_nursery(80000);
    mlf_gc_collect();

    MlfValue *cur = g_roots[12];
    for (int i = 0; i < 500; ++i) {
        cur = mlf_force(cur);
        require(mlf_tag(cur) == 90 && rd_small(mlf_field(cur, 0)) == 42, "cyclic hole node");
        cur = mlf_field(cur, 1);
    }
    MlfValue *m = mlf_force(g_roots[13]);
    require(mlf_tag(m) == 91 && rd_small(mlf_field(m, 0)) == 901 && rd_small(mlf_field(m, 1)) == 902, "memoized old thunk");
    g_roots[12] = g_roots[13] = NULL;
}

/* --- Test 10: active_stacks inline(16) + raw_realloc overflow across Minor & Major GC --- */
static MlfValue *st_cont_cb(MlfEnv *env, MlfValue *acc) {
    MlfValue *delta = mlf_env_get(env, 0);
    int64_t a = rd_small(mlf_force(acc));
    int64_t d = rd_small(mlf_field(delta, 0));
    if ((a % 25) == 0) {
        churn_nursery(15000);
        mlf_gc_collect();
    }
    return mlf_prim1(66, mk_small(a + d));
}

static NOINLINE MlfValue *build_deep_st(int depth) {
    MlfValue *act = mlf_prim1(66, mk_small(0));
    for (int i = 1; i <= depth; ++i) {
        MlfEnv *e = mlf_env_new(1);
        mlf_env_set(e, 0, mlf_constructor1(100, mk_small(i)));
        MlfValue *k = mlf_closure(st_cont_cb, e);
        act = mlf_prim2(67, act, k);
    }
    return act;
}

static NOINLINE void test10_active_stacks_overflow(void) {
    MlfValue *act = build_deep_st(120);
    MlfValue *res = mlf_execute_st_lazy(act);
    require(rd_small(mlf_force(res)) == 120 * 121 / 2, "deep st continuation sum");
}

/* --- Test 11: Transitive Old <- Evacuated(A) -> Pinned(P) + mlf_completion + MlfRoots --- */
static NOINLINE void test11_transitive_helper(MlfValue *pinned_p) {
    churn_nursery(5000);
    MlfValue *a = mlf_constructor1(111, pinned_p);
    g_roots[14] = a;
    a = NULL;
    mlf_nursery_collect_for_test();
    require(mlf_tag(pinned_p) == 110, "pinned child survived gc1");
}

static NOINLINE void setup_pinned_and_evac(void) {
    MlfValue *p = mlf_constructor1(110, mk_small(11011));
    test11_transitive_helper(p);
}

static NOINLINE void test11_transitive_and_completion_and_roots(void) {
    setup_pinned_and_evac();
    churn_nursery(100000);
    mlf_gc_collect();
    churn_nursery(50000);
    require(mlf_tag(g_roots[14]) == 111, "evacuated parent tag");
    MlfValue *inner = mlf_field(g_roots[14], 0);
    require(mlf_tag(inner) == 110 && rd_small(mlf_field(inner, 0)) == 11011, "unpinned child evacuated");
    g_roots[14] = NULL;

    MlfCompletionScope *scope = mlf_completion_scope_new(16, 16);
    MlfCompletion *cell = NULL;
    require(mlf_completion_new(scope, &cell) == MLF_COMPLETION_OK, "completion new");
    MlfCompletionResume *r1 = NULL, *r2 = NULL, *r3 = NULL;
    require(mlf_completion_subscribe(scope, cell, mlf_constructor1(112, mk_small(12)), &r1) == MLF_COMPLETION_OK, "completion sub");
    require(mlf_completion_enqueue(scope, mlf_constructor1(113, mk_small(13)), &r2) == MLF_COMPLETION_OK, "completion enq");
    require(mlf_completion_delay(scope, 100, mlf_constructor1(114, mk_small(14)), &r3) == MLF_COMPLETION_OK, "completion delay");
    require(mlf_completion_resolve(scope, cell, mlf_constructor1(115, mk_small(15))) == MLF_COMPLETION_OK, "completion resolve");
    churn_nursery(80000);
    mlf_gc_collect();
    churn_nursery(40000);
    require(mlf_tag(cell->result) == 115 && rd_small(mlf_field(cell->result, 0)) == 15, "completion cell result");
    require(mlf_tag(r1->continuation) == 112 && rd_small(mlf_field(r1->continuation, 0)) == 12, "completion r1 cont");
    require(mlf_tag(r1->result) == 115 && rd_small(mlf_field(r1->result, 0)) == 15, "completion r1 result");
    require(mlf_tag(r2->continuation) == 113 && rd_small(mlf_field(r2->continuation, 0)) == 13, "completion r2 cont");
    require(mlf_tag(r3->continuation) == 114 && rd_small(mlf_field(r3->continuation, 0)) == 14, "completion r3 cont");
    mlf_completion_scope_close(scope);

    MlfValue *rooted[2] = { mlf_constructor1(116, mk_small(16)), mlf_constructor1(117, mk_small(17)) };
    MlfRoots frame;
    mlf_roots_enter(&frame, 2, rooted);
    churn_nursery(60000);
    mlf_gc_collect();
    require(mlf_tag(rooted[0]) == 116 && rd_small(mlf_field(rooted[0], 0)) == 16, "mlf_roots slot 0");
    require(mlf_tag(rooted[1]) == 117 && rd_small(mlf_field(rooted[1], 0)) == 17, "mlf_roots slot 1");
    mlf_roots_leave(&frame);
}

/* --- Test 12: BLOCK_TENURED (Tenured->Young memoize & Old->Tenured remset drop) --- */
static MlfValue *tenured_thunk_returns_young_cb(MlfEnv *env, MlfValue *ignored) {
    (void)env;
    (void)ignored;
    MlfValue *inner = mlf_constructor1(121, mk_small(12121));
    return mlf_constructor2(122, inner, mk_small(12222));
}

static NOINLINE void test12_block_tenured_helper(void) {
    MlfValue *tenured_thunk = mlf_thunk(tenured_thunk_returns_young_cb, NULL);
    MlfValue *tenured_val = mlf_constructor1(120, mk_small(12012));
    for (int r = 0; r < 18; ++r) {
        churn_nursery(3000);
        mlf_nursery_collect_for_test();
    }
    g_roots[15] = mlf_st_new_array(mk_small(64), tenured_val);
    MlfValue *res = mlf_force(tenured_thunk);
    require(mlf_tag(res) == 122, "tenured thunk immediate result");
    g_roots[16] = tenured_thunk;
    res = NULL;
    churn_nursery(80000);
    mlf_gc_collect();
    churn_nursery(60000);
}

static NOINLINE uintptr_t test12_prepare_indirect_to_tenured_masked(uintptr_t mask) {
    MlfValue *v0 = mlf_st_read_array(g_roots[15], mk_small(0));
    MlfValue *v63 = mlf_st_read_array(g_roots[15], mk_small(63));
    require(mlf_tag(v0) == 120 && rd_small(mlf_field(v0, 0)) == 12012, "old->tenured slot 0");
    require(mlf_tag(v63) == 120 && rd_small(mlf_field(v63, 0)) == 12012, "old->tenured slot 63");
    if (!is_nursery_addr(v0)) return 0u;
    /* v0 survived unwind + scrub + Minor GC without stack refs -> genuinely BLOCK_TENURED.
     * Build a fresh movable INDIRECT -> v0 in a different block and return ONLY the
     * masked address so test12_block_tenured never holds a raw nursery pointer across GC. */
    MlfValue *h = mlf_hole();
    mlf_fill(h, v0);
    g_roots[17] = h;
    return ((uintptr_t)v0) ^ mask;
}

static NOINLINE void test12_block_tenured(void) {
    test12_block_tenured_helper();
    scrub_stack_16kb();
    churn_nursery(100000);
    mlf_gc_collect();
    churn_nursery(60000);
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();

    uintptr_t ten_masked = test12_prepare_indirect_to_tenured_masked(k_r1_ptr_mask);
    if (ten_masked != 0u) {
        scrub_stack_16kb();
        mlf_nursery_collect_for_test();
        require(r1_matches_masked_ptr(g_roots[17], ten_masked, k_r1_ptr_mask) &&
                is_nursery_addr(g_roots[17]),
                "INDIRECT->BLOCK_TENURED must fold to exact tenured address in nursery");
        require(mlf_tag(g_roots[17]) == 120 && rd_small(mlf_field(g_roots[17], 0)) == 12012,
                "INDIRECT->BLOCK_TENURED payload intact");
        g_roots[17] = NULL;
    }

    MlfValue *memo = mlf_force(g_roots[16]);
    require(mlf_tag(memo) == 122, "tenured->young memo tag");
    require(mlf_tag(mlf_field(memo, 0)) == 121, "tenured->young inner tag");
    require(rd_small(mlf_field(mlf_field(memo, 0), 0)) == 12121, "tenured->young inner val");
    require(rd_small(mlf_field(memo, 1)) == 12222, "tenured->young second val");
    g_roots[15] = g_roots[16] = NULL;
}

/* --- Test 13: v10 inline mlf_nursery_fast constructor + compact thunk bump protocol --- */
static MlfValue *inline_thunk_sum_cb(MlfEnv *env, MlfValue *ignored) {
    (void)ignored;
    int64_t sum = 0;
    for (uint64_t i = 0; i < 3; ++i) {
        sum += rd_small(mlf_field(compact_slot_get(env, (size_t)i), 0));
    }
    return mk_small(sum);
}

static void *inline_bump_try(size_t size, size_t *hits) {
    if (size > 512) return NULL;
    size_t aligned = (size + 15u) & ~(size_t)15u;
    char *cur = mlf_nursery_fast.cursor;
    char *lim = mlf_nursery_fast.limit;
    if (!cur || (size_t)(lim - cur) < aligned) return NULL;
    mlf_nursery_fast.cursor = cur + aligned;
    size_t gran = (size_t)(cur - mlf_nursery_fast.block_start) >> 4;
    mlf_nursery_fast.start_bits[gran >> 6] |= (uint64_t)1u << (gran & 63u);
    uint64_t zero = 0;
    memcpy(cur + aligned - 8, &zero, sizeof zero);
    ++(*hits);
    return cur;
}

static NOINLINE void test13_inline_bump_protocol(void) {
    size_t inline_hits = 0;
    MlfValue *list = mlf_constructor(0, 0);
    for (int i = 0; i < 2000; ++i) {
        /* 1. Inline CONSTRUCTOR_PACKED(arity=1): 16 B aligned! */
        void *mem1 = inline_bump_try(16, &inline_hits);
        if (!mem1) mem1 = mlf_constructor_allocate(131, 1);
        uint64_t hdr1 = pack_v10_ctor_hdr(1u, 131u);
        memcpy(mem1, &hdr1, sizeof hdr1);
        wr_ptr_at(mem1, 8, mk_small(i));
        MlfValue *c1_val = tag_whnf_raw(mem1);

        /* Pre-allocate captured slot values BEFORE inline bump allocation so
         * zero allocation can occur between bump and slot initialization
         * (matching generated LLVM @mlf.allocate.thunk -> storeCaptureNames). */
        MlfValue *c132 = mlf_constructor1(132, mk_small(10));

        /* 2. Inline compact 3-capture THUNK (16 + 24 = 40 B -> 48 B aligned) */
        void *tmem = inline_bump_try(16 + 3 * 8, &inline_hits);
        MlfValue *th = NULL;
        if (tmem) {
            uint64_t th_hdr = pack_v10_obj_hdr(3u, 3u);
            memcpy(tmem, &th_hdr, sizeof th_hdr);
            MlfCode fn = inline_thunk_sum_cb;
            memcpy((char *)tmem + 8, &fn, sizeof fn);
            th = (MlfValue *)tmem;
        } else {
            th = mlf_thunk_new(inline_thunk_sum_cb, 3);
        }
        compact_slot_set(th, 0, c1_val);
        compact_slot_set(th, 1, c1_val);
        compact_slot_set(th, 2, c132);

        /* 3. Inline CONSTRUCTOR_PACKED(arity=2): 24 -> 32 B chaining list */
        void *mem2 = inline_bump_try(24, &inline_hits);
        if (!mem2) mem2 = mlf_constructor_allocate(133, 2);
        uint64_t hdr2 = pack_v10_ctor_hdr(2u, 133u);
        memcpy(mem2, &hdr2, sizeof hdr2);
        wr_ptr_at(mem2, 8, th);
        wr_ptr_at(mem2, 16, list);
        list = tag_whnf_raw(mem2);
    }
    g_roots[17] = list;
    list = NULL;
    churn_nursery(80000);
    mlf_gc_collect();
    churn_nursery(40000);

    MlfValue *cur = g_roots[17];
    for (int i = 1999; i >= 0; --i) {
        require(mlf_tag(cur) == 133, "inline list cons tag");
        MlfValue *th = mlf_field(cur, 0);
        require(rd_small(mlf_force(th)) == (int64_t)(2 * i + 10), "inline thunk sum mismatch");
        cur = mlf_field(cur, 1);
    }
    require(mlf_tag(cur) == 0, "inline list nil tag");
    g_roots[17] = NULL;

    if (mlf_nursery_span == 0) {
        require(inline_hits == 0, "disabled nursery unexpectedly allowed inline bump");
        require(mlf_nursery_fast.cursor == NULL && mlf_nursery_fast.limit == NULL,
                "disabled nursery left fast pointers non-null");
    } else {
        require(inline_hits > 5000, "inline nursery bump hit rate unexpectedly low");
    }
}

/* --- Test 14: Deep-stack 100% pin saturation bypass & post-unwind recovery --- */
static NOINLINE void scrub_stack_16kb(void) {
    volatile unsigned char buf[16384];
    for (size_t i = 0; i < sizeof(buf); ++i) buf[i] = 0;
}

static NOINLINE size_t pin_all_blocks_and_allocate(size_t *out_total_blocks) {
    MlfValue * volatile stack_pins[1024];
    char *seen_blks[1024];
    for (size_t i = 0; i < 1024; ++i) {
        stack_pins[i] = NULL;
        seen_blks[i] = NULL;
    }

    mlf_nursery_collect_for_test();
    size_t blk_sz = 0u;
    mlf_nursery_geometry_for_test(&blk_sz, NULL, NULL, NULL);
    require(blk_sz >= 1024u, "valid nursery block size in saturation test");
    size_t total_blocks = (size_t)mlf_nursery_span / blk_sz;
    if (out_total_blocks) *out_total_blocks = total_blocks;

    size_t pinned_n = 0;
    size_t max_pad = blk_sz / 16u + 4u;
    for (size_t i = 0; i < 1024; ++i) {
        MlfValue *pin = mlf_constructor1(140, mk_small((int64_t)i));
        char *cur_blk = mlf_nursery_fast.block_start;
        if (!cur_blk) break;
        /* Verify every pin lands in a strictly distinct block. */
        int dup = 0;
        for (size_t k = 0; k < pinned_n; ++k) {
            if (seen_blks[k] == cur_blk) { dup = 1; break; }
        }
        require(!dup, "pin_all_blocks_and_allocate reused a block instead of advancing");
        seen_blks[pinned_n] = cur_blk;
        stack_pins[pinned_n++] = pin;
        for (size_t pad = 0; pad < max_pad && mlf_nursery_fast.block_start == cur_blk; ++pad) {
            (void)mlf_constructor2(142, mk_small((int64_t)pad), mk_small((int64_t)i));
        }
        if (!mlf_nursery_fast.block_start) break;
    }

    /* Trigger minor GC while every block is pinned on this stack frame. */
    require(pinned_n > 0u, "saturation test must pin at least one nursery block");
    mlf_nursery_collect_for_test();
    require(mlf_nursery_fast.cursor == NULL && mlf_nursery_fast.limit == NULL,
            "saturated nursery must enter old-gen bypass mode");

    /* Allocate ~1 MiB (32,000 x 32 B = 1,024,000 B, crossing multiple bypass cooldown
     * windows) while 100% of nursery blocks remain pinned; link Old-Gen bypass objects
     * directly to pinned nursery targets to stress remset_fresh_old + remset. */
    size_t old_before_bypass = mlf_gc_total_alloc_bytes();
    MlfValue *list = mlf_constructor(0, 0);
    for (int i = 0; i < 2000; ++i) {
        for (int j = 0; j < 15; ++j) {
            (void)mlf_constructor2(143, mk_small(i), mk_small(j));
        }
        MlfValue *pinned_ref = stack_pins[(size_t)i % pinned_n];
        list = mlf_constructor2(141, pinned_ref, list);
        if (i == 1000) mlf_gc_collect();
    }
    /* Also verify direct Old-Gen FRESH_OLD_CONSTRUCTOR_PACKED under saturated bypass. */
    MlfValue *bypass_cp = mlf_constructor_new(145, 48);
    require(!is_nursery_addr(bypass_cp), "saturated bypass packed ctor must live in Old-Gen");
    for (size_t i = 0; i < 48u; ++i) {
        wr_ptr_at(untag_val(bypass_cp), 8u + i * 8u, stack_pins[i % pinned_n]);
    }
    g_roots[19] = bypass_cp;
    require(mlf_gc_total_alloc_bytes() >= old_before_bypass + 900u * 1024u,
            "saturated bypass must allocate directly in Old-Gen");
    require(!is_nursery_addr(list), "bypass list head must live in Old-Gen");
    g_roots[18] = list;

    for (size_t i = 0; i < pinned_n; ++i) {
        MlfValue *v = stack_pins[i];
        require(mlf_tag(v) == 140 && rd_small(mlf_field(v, 0)) == (int64_t)i,
                "pinned stack object corrupted during saturation bypass");
    }
    return pinned_n;
}

static NOINLINE void test14_deep_stack_pin_saturation(void) {
    if (mlf_nursery_span == 0 || mlf_nursery_span > 2u * 1024u * 1024u) {
        return;
    }
    size_t total_blocks = 0u;
    size_t pinned_n = pin_all_blocks_and_allocate(&total_blocks);
    size_t min_unique = (total_blocks * 3u) / 4u + 1u;
    if (min_unique > 1024u) min_unique = 1024u;
    require(pinned_n >= min_unique, "expected to pin >=75% of distinct nursery blocks to saturation");

    /* Unwind and scrub dead stack words, then verify automatic recovery from
     * bypass cooldown back to fast bump-pointer nursery allocation. */
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    churn_nursery(40000);
    mlf_gc_collect();
    mlf_nursery_collect_for_test();

    /* Prime an active block and verify inline bump works again. */
    (void)mlf_constructor1(144, mk_small(1));
    size_t recovered_hits = 0;
    for (int i = 0; i < 16; ++i) {
        void *mem = inline_bump_try(16, &recovered_hits);
        if (mem) {
            uint64_t hdr = pack_v10_ctor_hdr(1u, 145u);
            memcpy(mem, &hdr, sizeof hdr);
            wr_ptr_at(mem, 8, mk_small(i));
        }
    }
    require(recovered_hits > 0, "nursery failed to recover from saturation bypass after unwind");

    /* Verify all 2,000 Old-Gen bypass nodes and their evacuated targets survived. */
    MlfValue *cur = g_roots[18];
    for (int i = 1999; i >= 0; --i) {
        require(mlf_tag(cur) == 141, "saturation bypass list node tag");
        MlfValue *target = mlf_field(cur, 0);
        require(mlf_tag(target) == 140 &&
                    rd_small(mlf_field(target, 0)) == (int64_t)((size_t)i % pinned_n),
                "evacuated saturation target mismatch");
        cur = mlf_field(cur, 1);
    }
    require(mlf_tag(cur) == 0, "saturation bypass list nil tag");
    MlfValue *bypass_cp = g_roots[19];
    require(mlf_tag(bypass_cp) == 145, "saturation bypass packed ctor tag");
    for (size_t i = 0; i < 48u; ++i) {
        MlfValue *target = mlf_field(bypass_cp, (int64_t)i);
        require(!is_nursery_addr(target) && mlf_tag(target) == 140 &&
                    rd_small(mlf_field(target, 0)) == (int64_t)(i % pinned_n),
                "evacuated saturation bypass packed ctor child mismatch");
    }
    g_roots[18] = NULL;
    g_roots[19] = NULL;
}

/* --- Test 15: MLF_OLD_GC_CAP_MB hard cap triggers Major GC under GC_FREE_SPACE_DIVISOR=1 --- */
static NOINLINE void promote_one_batch_to_old(size_t nodes) {
    MlfValue *list = mlf_constructor(0, 0);
    for (size_t i = 0; i < nodes; ++i) {
        list = mlf_constructor2(150, mk_small((int64_t)i), list);
    }
    g_roots[19] = list;
    list = NULL;
    mlf_nursery_collect_for_test();
    g_roots[19] = NULL;
}

static NOINLINE void test15_old_gc_hard_cap_under_fsd1(void) {
    if (mlf_nursery_span == 0) return;
    const char *cap_env = getenv("MLF_OLD_GC_CAP_MB");
    if (!cap_env || !cap_env[0]) return;
    long cap_mb = strtol(cap_env, NULL, 10);
    if (cap_mb != 16) return;
    size_t cap_bytes = (size_t)cap_mb * 1024u * 1024u;
    mlf_gc_collect();
    uint64_t gc_before = mlf_gc_major_count();
    size_t batches = (cap_bytes * 3u) / (2u * 20000u * 32u) + 4u;
    for (size_t b = 0; b < batches; ++b) {
        promote_one_batch_to_old(20000u);
    }
    uint64_t gc_after = mlf_gc_major_count();
    require(gc_after > gc_before,
            "MLF_OLD_GC_CAP_MB hard cap did not trigger Major GC under GC_FREE_SPACE_DIVISOR=1");
    require(mlf_gc_live_bytes() < cap_bytes,
            "live heap grew unexpectedly despite MLF_OLD_GC_CAP_MB hard cap");
}

static NOINLINE void test16_static_primitive_table_align16_and_verify2(void) {
    /* Verify 0-arg PRIMITIVE static table:
     * - 16-byte aligned pointers for all regular primitives (ABI v9 Bit-3 ready)
     * - zero heap/nursery allocation (pointer identity across repeated calls)
     * - immutable under partial & saturated application and minor GC VERIFY=2. */
    MlfValue *add1 = mlf_primitive(8);   /* ADD_INT */
    MlfValue *add2 = mlf_primitive(8);
    MlfValue *ult1 = mlf_primitive(128); /* UNSIGNED_LT_INT */
    MlfValue *ult2 = mlf_primitive(128);
    MlfValue *shl1 = mlf_primitive(110); /* SHIFT_LINT */
    require(add1 == add2 && ult1 == ult2, "0-arg PRIMITIVE must return canonical static entry");
    require(((uintptr_t)add1 & 15u) == 8u && ((uintptr_t)ult1 & 15u) == 8u &&
            ((uintptr_t)shl1 & 15u) == 8u,
            "0-arg PRIMITIVE static entry must carry canonical Bit-3 WHNF tag (base + 8)");
    if (mlf_nursery_span > 0) {
        uintptr_t p = (uintptr_t)add1;
        require(!(p >= mlf_nursery_base && p < mlf_nursery_base + mlf_nursery_span),
                "0-arg PRIMITIVE must reside outside nursery");
    }
    /* Store static PRIMITIVE pointers in both roots and nursery objects across minor GC. */
    g_roots[20] = add1;
    g_roots[21] = ult1;
    MlfValue *holder = mlf_constructor2(701, add1, ult1);
    g_roots[22] = holder;
    mlf_nursery_collect_for_test();
    require(g_roots[20] == add1 && g_roots[21] == ult1,
            "static PRIMITIVE root changed across minor GC");
    require(mlf_field(g_roots[22], 0) == add1 && mlf_field(g_roots[22], 1) == ult1,
            "static PRIMITIVE field changed across minor GC");
    /* Partial application must allocate a fresh PRIMITIVE without mutating static table. */
    MlfValue *add7 = mlf_apply1(add1, mk_small(7));
    require(add7 != add1, "partial application must not mutate static PRIMITIVE");
    require(rd_small(mlf_apply1(add7, mk_small(35))) == 42, "partial static PRIMITIVE apply failed");
    require(rd_small(mlf_apply2(add1, mk_small(19), mk_small(23))) == 42,
            "saturated static PRIMITIVE apply failed");
    require(mlf_apply2(ult1, mk_small(0), mk_small(-1)) == (MlfValue *)(uintptr_t)6u,
            "static UNSIGNED_LT_INT apply failed");
    g_roots[20] = NULL;
    g_roots[21] = NULL;
    g_roots[22] = NULL;
}

/* --- Test 17: W4-0A2 .rodata 0/1B strings, Nursery-only STRING_INLINE,
 * promotion split (traced header + atomic bytes), lazy indices zero-UAF,
 * and write_file / setEnv cross-GC safety under MLF_GC_VERIFY=2 --- */
static int test_in_nursery(const void *p) {
    return mlf_nursery_span != 0 &&
           ((uintptr_t)p - mlf_nursery_base) < mlf_nursery_span;
}

static const char *const k_w4_utf8_sample = "\xCE\xB1\xCE\xB2\xCE\xB3-nursery-\xF0\x9F\x9A\x80-ok";
/* Scalars: 0x03B1, 0x03B2, 0x03B3, '-', 'n','u','r','s','e','r','y','-', 0x1F680, '-', 'o', 'k' = 16 scalars */
static const int64_t k_w4_utf8_scalars[16] = {
    0x03B1, 0x03B2, 0x03B3, '-', 'n', 'u', 'r', 's', 'e', 'r', 'y', '-', 0x1F680, '-', 'o', 'k'
};

static NOINLINE void setup_inline_strings_in_roots(void) {
    /* Advance past any 4 KB nursery block shared with caller -O0 stack locals
     * so s_pre/s_post/s256 land in a fresh block that is guaranteed unpinned. */
    churn_nursery(512);
    size_t ulen = strlen(k_w4_utf8_sample);
    MlfValue *s_pre = mlf_string(k_w4_utf8_sample, ulen);
    MlfValue *s_post = mlf_string(k_w4_utf8_sample, ulen);
    char buf256[256];
    memset(buf256, 'A', sizeof buf256);
    buf256[0] = 'S';
    buf256[255] = 'E';
    MlfValue *s256 = mlf_string(buf256, 256);
    char buf257[257];
    memset(buf257, 'B', sizeof buf257);
    buf257[256] = 'Z';
    MlfValue *s257 = mlf_string(buf257, 257);

    if (mlf_nursery_span != 0) {
        require(test_in_nursery(s_pre), "short UTF-8 string should allocate in nursery");
        require(rd_ptr_at(untag_val(s_pre), 16) == (char *)untag_val(s_pre) + 32,
                "short UTF-8 string should use Nursery STRING_INLINE");
        require(test_in_nursery(s256), "256B string should allocate in nursery");
        require(rd_ptr_at(untag_val(s256), 16) == (char *)untag_val(s256) + 32,
                "256B boundary string should use Nursery STRING_INLINE");
        require(rd_ptr_at(untag_val(s257), 16) != (char *)untag_val(s257) + 32,
                "257B string must NOT use Nursery STRING_INLINE");
    }

    /* Populate lazy indices on s_pre BEFORE promotion while still in Nursery. */
    require(rd_small(mlf_string_length(s_pre)) == 16, "pre-promotion UTF-8 scalar length");
    require(rd_ptr_at(untag_val(s_pre), 24) != NULL && rd_ptr_at(untag_val(s_pre), 24) != &mlf_ascii_string_indices,
            "pre-promotion UTF-8 indices should be materialized");
    require(rd_ptr_at(untag_val(s_post), 24) == NULL, "s_post indices should remain lazy before promotion");

    g_roots[20] = s_pre;
    g_roots[21] = s_post;
    g_roots[22] = s256;
    g_roots[23] = s257;
}

static char g_wf_tmp_path[128];

static MlfValue *wf_path_thunk_cb(MlfEnv *env, MlfValue *ignored) {
    (void)env;
    (void)ignored;
    return mlf_string(g_wf_tmp_path, strlen(g_wf_tmp_path));
}

static MlfValue *wf_contents_gc_thunk_cb(MlfEnv *env, MlfValue *ignored) {
    (void)env;
    (void)ignored;
    churn_nursery(80000);
    mlf_nursery_collect_for_test();
    mlf_gc_collect();
    return mlf_string("w4-0a2-write-file-cross-gc-ok\n", 30);
}

static MlfValue *setenv_key_thunk_cb(MlfEnv *env, MlfValue *ignored) {
    (void)env;
    (void)ignored;
    return mlf_string("MLF_W4_0A2_TEST_ENV", 19);
}

static MlfValue *setenv_val_gc_thunk_cb(MlfEnv *env, MlfValue *ignored) {
    (void)env;
    (void)ignored;
    churn_nursery(60000);
    mlf_nursery_collect_for_test();
    mlf_gc_collect();
    return mlf_string("cross-gc-env-value-ok", 21);
}

static NOINLINE void test17_string_static_inline_promotion_and_io(void) {
    /* 1. .rodata 0B & 1B static singletons (zero allocation, 16B aligned, no .rodata writes) */
    MlfValue *e0 = mlf_string("", 0);
    MlfValue *e0_null = mlf_string(NULL, 0);
    require(e0 == e0_null, "empty string must return canonical .rodata singleton");
    require(((uintptr_t)e0 & 15u) == 8u, "empty static string must carry canonical Bit-3 WHNF tag");
    require(!test_in_nursery(e0), "empty static string must not allocate in nursery");
    require(rd_ptr_at(untag_val(e0), 24) == &mlf_ascii_string_indices, "empty static string must pre-bind ASCII indices");
    require(rd_small(mlf_string_length(e0)) == 0 && rd_small(mlf_string_utf8_length(e0)) == 0,
            "empty static string length");

    for (unsigned b = 0; b < 256u; ++b) {
        char ch = (char)(unsigned char)b;
        MlfValue *s1 = mlf_string(&ch, 1);
        MlfValue *s2 = mlf_string(&ch, 1);
        require(s1 == s2, "1B string must return canonical .rodata singleton");
        require(((uintptr_t)s1 & 15u) == 8u, "1B static string must carry canonical Bit-3 WHNF tag");
        require(!test_in_nursery(s1), "1B static string must not allocate in nursery");
        const char *bp = (const char *)rd_ptr_at(untag_val(s1), 16);
        require((unsigned char)bp[0] == b && bp[1] == 0, "1B static string bytes/NUL");
        if (b < 0x80u) {
            require(rd_ptr_at(untag_val(s1), 24) == &mlf_ascii_string_indices,
                    "1B ASCII static string must pre-bind ASCII indices");
            require(rd_small(mlf_string_length(s1)) == 1, "1B ASCII length");
            require(rd_small(mlf_string_code_at(s1, mk_small(0))) == (int64_t)b, "1B ASCII code_at");
        } else {
            require(rd_ptr_at(untag_val(s1), 24) == NULL, "1B non-ASCII static string must keep NULL indices");
        }
    }

    /* string_slice on ASCII returning 0B or 1B must NOT write to .rodata */
    MlfValue *abc = mlf_string("abc", 3);
    MlfValue *sl0 = mlf_prim3(48, abc, mk_small(1), mk_small(0)); /* STRING_SLICE */
    MlfValue *sl1 = mlf_prim3(48, abc, mk_small(1), mk_small(1)); /* STRING_SLICE */
    require(sl0 == e0, "ASCII slice len 0 should reuse static empty string");
    require(sl1 == mlf_string("b", 1), "ASCII slice len 1 should reuse static 1B string");

    /* mlf_concat_string_list yielding 0B and 1B returns static singletons */
    MlfValue *empty_pair = mlf_constructor2(3, e0, mlf_constructor2(3, e0, mlf_constructor(2, 0)));
    require(mlf_concat_string_list(empty_pair) == e0, "concat_string_list len 0 static singleton");
    MlfValue *one_pair = mlf_constructor2(3, e0, mlf_constructor2(3, mlf_string("x", 1), mlf_constructor(2, 0)));
    require(mlf_concat_string_list(one_pair) == mlf_string("x", 1), "concat_string_list len 1 static singleton");

    /* 2. Nursery STRING_INLINE promotion split + traced header / atomic bytes + indices zero-UAF */
    setup_inline_strings_in_roots();
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    churn_nursery(60000);
    mlf_nursery_collect_for_test();

    MlfValue *p_pre = g_roots[20];
    MlfValue *p_post = g_roots[21];
    MlfValue *p_256 = g_roots[22];
    MlfValue *p_257 = g_roots[23];
    require(!test_in_nursery(p_pre) && !test_in_nursery(p_post) && !test_in_nursery(p_256),
            "promoted STRING_INLINE must move to old-gen");
    const char *pre_bytes = (const char *)rd_ptr_at(untag_val(p_pre), 16);
    const char *post_bytes = (const char *)rd_ptr_at(untag_val(p_post), 16);
    const char *b256 = (const char *)rd_ptr_at(untag_val(p_256), 16);
    const char *b257 = (const char *)rd_ptr_at(untag_val(p_257), 16);
    require(!test_in_nursery(pre_bytes) && pre_bytes != (const char *)untag_val(p_pre) + 32,
            "promoted STRING_INLINE must split bytes out of header");
    require(!test_in_nursery(post_bytes) && post_bytes != (const char *)untag_val(p_post) + 32,
            "promoted lazy STRING_INLINE must split bytes out of header");
    require(!test_in_nursery(b256) && b256 != (const char *)untag_val(p_256) + 32,
            "promoted 256B STRING_INLINE must split bytes out of header");
    require(b256[0] == 'S' && b256[255] == 'E' && b256[256] == 0, "promoted 256B string bytes");
    require(b257[0] == 'B' && b257[256] == 'Z' && b257[257] == 0, "promoted 257B string bytes");

    /* Materialize indices on p_post AFTER promotion, then aggressively churn
     * raw heap + Major GC to prove Old-Gen traces indices on both headers. */
    require(rd_small(mlf_string_length(p_post)) == 16, "post-promotion UTF-8 scalar length");
    {
        static char junk_buf[32768];
        memset(junk_buf, 'Z', sizeof junk_buf);
        for (int r = 0; r < 64; ++r) {
            (void)mlf_string(junk_buf, sizeof junk_buf);
        }
    }
    mlf_gc_collect();
    mlf_gc_collect();
    for (int i = 0; i < 16; ++i) {
        require(rd_small(mlf_string_code_at(p_pre, mk_small(i))) == k_w4_utf8_scalars[i],
                "pre-promotion indices corrupted after Major GC");
        require(rd_small(mlf_string_code_at(p_post, mk_small(i))) == k_w4_utf8_scalars[i],
                "post-promotion indices corrupted after Major GC");
    }

    /* 3. Pinned Nursery STRING_INLINE survives Minor + Major GC with lazy indices */
    MlfValue *volatile pinned_s = mlf_string(k_w4_utf8_sample, strlen(k_w4_utf8_sample));
    mlf_nursery_collect_for_test();
    require(rd_small(mlf_string_length(pinned_s)) == 16, "pinned inline string length");
    mlf_gc_collect();
    mlf_gc_collect();
    require(rd_small(mlf_string_code_at(pinned_s, mk_small(12))) == 0x1F680,
            "pinned inline string emoji scalar after Major GC");

    /* 4. CONCAT_STRING short inline & empty identity paths */
    MlfValue *c_empty_l = mlf_prim2(6, e0, p_pre);
    MlfValue *c_empty_r = mlf_prim2(6, p_pre, e0);
    require(c_empty_l == p_pre && c_empty_r == p_pre, "CONCAT_STRING empty identity");
    MlfValue *c_short = mlf_prim2(6, mlf_string("foo-", 4), mlf_string("bar", 3));
    if (mlf_nursery_span != 0) {
        require(test_in_nursery(c_short) && rd_ptr_at(untag_val(c_short), 16) == (char *)untag_val(c_short) + 32,
                "short CONCAT_STRING should allocate Nursery STRING_INLINE");
    }
    require(rd_small(mlf_string_length(c_short)) == 7 &&
            memcmp(rd_ptr_at(untag_val(c_short), 16), "foo-bar", 8) == 0, "short CONCAT_STRING contents");

    g_roots[20] = NULL;
    g_roots[21] = NULL;
    g_roots[22] = NULL;
    g_roots[23] = NULL;

    /* 5. write_file & setEnv cross-GC hazard regression:
     * arg0 thunk returns Nursery STRING_INLINE, arg1 thunk triggers Minor+Major GC
     * (evacuating & PROT_NONE-protecting arg0's original block) before IO runs. */
    const char *tmp_dir = getenv("TMPDIR");
#if defined(_WIN32)
    if (!tmp_dir || !tmp_dir[0]) tmp_dir = getenv("TEMP");
    if (!tmp_dir || !tmp_dir[0]) tmp_dir = ".";
#else
    if (!tmp_dir || !tmp_dir[0]) tmp_dir = "/tmp";
#endif
    snprintf(g_wf_tmp_path, sizeof g_wf_tmp_path, "%s/mlf_w4_0a2_wf_%lx.txt",
             tmp_dir, (unsigned long)(uintptr_t)&tmp_dir);
    (void)remove(g_wf_tmp_path);

    MlfValue *wf_act = mlf_prim2(57, /* WRITE_FILE */
                                 mlf_thunk(wf_path_thunk_cb, NULL),
                                 mlf_thunk(wf_contents_gc_thunk_cb, NULL));
    require(mlf_run(wf_act, 1) == 0, "write_file cross-GC action failed");
    FILE *fp = fopen(g_wf_tmp_path, "rb");
    require(fp != NULL, "write_file cross-GC did not create output file");
    char got[64];
    size_t nread = fread(got, 1, sizeof got, fp);
    fclose(fp);
    (void)remove(g_wf_tmp_path);
    require(nread == 30 && memcmp(got, "w4-0a2-write-file-cross-gc-ok\n", 30) == 0,
            "write_file cross-GC output contents mismatch");

    MlfValue *env_act = mlf_prim2(74, /* SET_ENV */
                                  mlf_thunk(setenv_key_thunk_cb, NULL),
                                  mlf_thunk(setenv_val_gc_thunk_cb, NULL));
    require(mlf_run(env_act, 1) == 0, "setEnv cross-GC action failed");
    const char *env_got = getenv("MLF_W4_0A2_TEST_ENV");
    require(env_got != NULL && strcmp(env_got, "cross-gc-env-value-ok") == 0,
            "setEnv cross-GC value mismatch");
}

/* --- Test 18: W4-0A3 nursery_alloc_uninit tail-8B zeroing (D13 Iron Rule)
 * and batched nursery slot prefetch + compact state[] --- */
static MlfValue *w4_a3_dummy_cb(MlfEnv *env, MlfValue *arg) {
    (void)arg;
    return mlf_env_get(env, 0);
}

static NOINLINE MlfValue *build_prefetch_dag(size_t width) {
    /* Build a high-fanout diamond DAG (>16 children per wave, mixed tags,
     * INDIRECT chains, and shared subgraphs) to fill the 16-slot prefetch batch
     * hundreds of times and exercise partial tail drains. */
    MlfValue *shared = mlf_constructor2(161, mk_small(77), mk_small(88));
    MlfValue *hole = mlf_hole();
    mlf_fill(hole, shared);
    MlfValue *list = mlf_constructor(0, 0);
    for (size_t i = 0; i < width; ++i) {
        MlfValue *c1 = mlf_constructor1(162, mk_small((int64_t)i));
        MlfValue *app = mlf_application(c1, hole);
        MlfEnv *e = mlf_env_new(2);
        mlf_env_set(e, 0, c1);
        mlf_env_set(e, 1, shared);
        MlfValue *cl = mlf_closure(w4_a3_dummy_cb, e);
        MlfValue *w = mlf_constructor_new(163, 4);
        void *wb = untag_val(w);
        wr_ptr_at(wb, 8, c1);
        wr_ptr_at(wb, 16, app);
        wr_ptr_at(wb, 24, cl);
        wr_ptr_at(wb, 32, hole);
        list = mlf_constructor2(164, w, list);
    }
    return list;
}

static NOINLINE void setup_prefetch_dag_in_root(size_t width) {
    churn_nursery(256);
    g_roots[24] = build_prefetch_dag(width);
}

static NOINLINE void seed_embedded_env_tags_and_evacuate(void) {
    /* Populate nursery blocks with compact mlf_thunk_new objects, then evacuate
     * so blocks become free and get reused by 32B value_uninit & 16B C1 objects. */
    for (int i = 0; i < 4000; ++i) {
        MlfValue *t = mlf_thunk_new(w4_a3_dummy_cb, 2);
        compact_slot_set(t, 0, mk_small(i));
        compact_slot_set(t, 1, mk_small(i + 1));
    }
    mlf_nursery_collect_for_test();
}

static NOINLINE void test18_uninit_tail_zero_and_prefetch(void) {
    /* 1. D13 Iron Rule: 32B value_uninit objects MUST clear bytes [+1..+7] and
     * [+24..+31] even when allocated into reused blocks or MLF_GC_VERIFY=1 (0xDE poison);
     * 16B CONSTRUCTOR_PACKED(1) must keep byte 7 == 0x00. */
    seed_embedded_env_tags_and_evacuate();

    for (size_t count = 1; count <= 4; ++count) {
        MlfEnv *empty = mlf_env_new(count);
        for (size_t i = 0; i < count; ++i) {
            MlfValue *slot;
            memcpy(&slot, (const char *)empty + 8u + i * sizeof(slot), sizeof(slot));
            require(slot == NULL, "new small environment must clear every slot");
        }
    }
    MlfEnv *env = mlf_env_new(1);
    mlf_env_set(env, 0, mk_small(1600));
    MlfValue *volatile pin_thunk = mlf_thunk(w4_a3_dummy_cb, env);
    MlfValue *volatile pin_clos = mlf_closure(w4_a3_dummy_cb, env);
    MlfValue *volatile pin_c1 = mlf_constructor1(160, mk_small(1601));
    MlfValue *volatile pin_app = mlf_application(pin_clos, pin_c1);

    MlfValue *objs32[3] = { pin_thunk, pin_clos, pin_app };
    require(((uintptr_t)pin_thunk & 15u) == 0u && ((uintptr_t)pin_app & 15u) == 0u,
            "deferred THUNK/APPLICATION must remain untagged (base + 0)");
    require(((uintptr_t)pin_clos & 15u) == 8u && ((uintptr_t)pin_c1 & 15u) == 8u,
            "WHNF CLOSURE/CONSTRUCTOR_1 must carry Bit-3 tag (base + 8)");
    if (mlf_nursery_span != 0) {
        for (int i = 0; i < 3; ++i) {
            void *base = untag_val(objs32[i]);
            uint64_t w0 = 0, w24 = 0;
            memcpy(&w0, base, sizeof w0);
            memcpy(&w24, (const char *)base + 24, sizeof w24);
            require((w0 >> 56) == 0u, "value_uninit word0 top byte must be zero");
            require(w24 == 0u, "32B value_uninit trailing +24 word must be zero (D13 Iron Rule)");
        }
        uint64_t c1_w0 = 0;
        memcpy(&c1_w0, untag_val(pin_c1), sizeof c1_w0);
        require((int64_t)c1_w0 >= 0 && (uint8_t)c1_w0 == 12u &&
                (uint8_t)(c1_w0 >> 8) == 1u && (c1_w0 >> 16) == 160u,
                "16B CONSTRUCTOR_PACKED header fields mismatch");
    }
    /* Minor GC walks the pinned block via trace_value_common(NULL, obj, 1),
     * checking +24 on pin_thunk for ENV_EMBEDDED_TAG. */
    mlf_nursery_collect_for_test();
    require(rd_small(mlf_force(pin_thunk)) == 1600, "pinned 24B thunk force after minor GC");
    require(mlf_tag(pin_c1) == 160 && rd_small(mlf_field(pin_c1, 0)) == 1601,
            "pinned 24B constructor1 intact");
    /* Force pin_thunk -> now INDIRECT in pinned block; another minor GC checks +24 again! */
    mlf_nursery_collect_for_test();
    require(rd_small(mlf_force(pin_thunk)) == 1600, "pinned INDIRECT 24B thunk survived second minor GC");

    /* 2. Batched slot prefetch stress + diamond sharing + INDIRECT + pinned target */
    const size_t W = 2500;
    setup_prefetch_dag_in_root(W);
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    churn_nursery(40000);
    mlf_gc_collect();
    mlf_nursery_collect_for_test();

    MlfValue *cur = g_roots[24];
    for (size_t i = W; i > 0; --i) {
        require(mlf_tag(cur) == 164, "prefetch DAG list node tag");
        MlfValue *w = mlf_field(cur, 0);
        require(mlf_tag(w) == 163, "prefetch DAG wide node tag");
        MlfValue *c1 = mlf_field(w, 0);
        MlfValue *cl = mlf_field(w, 2);
        MlfValue *sh = mlf_force(mlf_field(w, 3));
        require(mlf_tag(c1) == 162 && rd_small(mlf_field(c1, 0)) == (int64_t)(i - 1),
                "prefetch DAG c1 payload");
        require(mlf_tag(sh) == 161 && rd_small(mlf_field(sh, 0)) == 77 &&
                rd_small(mlf_field(sh, 1)) == 88, "prefetch DAG INDIRECT shared target");
        MlfEnv *ce = (MlfEnv *)rd_ptr_at(untag_val(cl), 16);
        require(mlf_env_get(ce, 0) == c1 && mlf_env_get(ce, 1) == sh,
                "prefetch DAG diamond pointer identity");
        cur = mlf_field(cur, 1);
    }
    require(mlf_tag(cur) == 0, "prefetch DAG list nil tag");
    g_roots[24] = NULL;
}

/* --- Test 19: W4-1 ABI v9 Bit-3 WHNF tagging, CLOSURE_COMPACT (w=2..7 + w=200),
 * w=1 direct WHNF capture with ENV_EMBEDDED_TAG-shaped +8 payload, and mixed
 * pinned/remset/INDIRECT-folding/STRING_INLINE promotion under VERIFY=2 --- */
static MlfValue *v9_direct_ctor_cb(MlfEnv *env, MlfValue *arg) {
    MlfValue *c = (MlfValue *)env;
    return mk_small(rd_small(mlf_field(c, 0)) + rd_small(mlf_force(arg)));
}

static MlfValue *v9_compact_closure_cb(MlfEnv *env, MlfValue *arg) {
    /* ABI v10: pseudo-env = base + 8, so aux (width) sits at env - 6! */
    uint16_t n16 = 0;
    memcpy(&n16, (const char *)env - 6, sizeof n16);
    size_t n = (size_t)n16;
    int64_t sum = rd_small(mlf_force(arg));
    for (size_t i = 0; i < n; ++i) {
        MlfValue *slot = mlf_force(compact_slot_get(env, i));
        if (((uintptr_t)slot & 1u) != 0u) {
            sum += rd_small(slot);
        } else {
            uint8_t tag = 0;
            memcpy(&tag, untag_val(slot), sizeof tag);
            if (tag == 8u) { /* STRING */
                sum += rd_small(mlf_string_length(slot));
            } else if (tag == 10u) { /* PRIMITIVE (ADD_INT) */
                sum += rd_small(mlf_apply2(slot, mk_small(10), mk_small(20)));
            } else { /* CONSTRUCTOR_PACKED */
                sum += rd_small(mlf_force(mlf_field(slot, 0)));
            }
        }
    }
    return mk_small(sum);
}

static MlfValue *v9_zero_cap_cb(MlfEnv *env, MlfValue *arg) {
    require(env == NULL, "0-capture mlf_closure_new env must be NULL");
    return mk_small(rd_small(mlf_force(arg)) + 100);
}

static MlfValue *v9_thunk_leaf_cb(MlfEnv *env, MlfValue *ignored) {
    (void)ignored;
    return mk_small(rd_small(compact_slot_get(env, 0)) + rd_small(compact_slot_get(env, 1)));
}

static MlfValue *v9_multi2_enter(MlfEnv *env, MlfValue *a, MlfValue *b) {
    (void)env;
    return mk_small(rd_small(mlf_force(a)) + rd_small(mlf_force(b)));
}

static const MlfMultiDesc v9_multi2_valid_desc = { 2, { .enter2 = v9_multi2_enter } };

static NOINLINE void alloc_v9_displacement8_in_root(void) {
    churn_nursery(256);
    g_roots[25] = mlf_constructor2(191, mlf_string("disp8-retained", 14), mk_small(1919));
}

static NOINLINE void setup_v9_displacement8_target(void) {
    alloc_v9_displacement8_in_root();
    if (mlf_nursery_span != 0) {
        scrub_stack_16kb();
        mlf_nursery_collect_for_test();
        churn_nursery(2000);
        scrub_stack_16kb();
        mlf_nursery_collect_for_test();
    }
    MlfValue *old_v = g_roots[25];
    require(!test_in_nursery(old_v), "displacement-8 target should be in old-gen");
    require(((uintptr_t)old_v & 15u) == 8u, "promoted displacement-8 target must retain Bit-3 tag");
}

static NOINLINE void test19_v9_pinned_and_evac_helper(MlfValue *pinned_c2) {
    churn_nursery(256);
    /* 1. High-valid-identity (< 2^47, including old ENV_STANDALONE_TAG pattern 0x454E56010000!)
     * Nursery 16B WHNF CONSTRUCTOR_PACKED(1) passed as a w=1 direct capture into mlf_closure(). */
    MlfValue *magic_ctor = mlf_constructor1((int64_t)UINT64_C(0x454E56010000), mk_small(99));
    require(((uintptr_t)magic_ctor & 15u) == 8u, "magic_ctor must carry Bit-3 WHNF tag");
    g_roots[26] = mlf_closure(v9_direct_ctor_cb, (MlfEnv *)magic_ctor);

    /* 2. Compact CLOSURE (w=2..7, mixing mlf_closure_new and inline bump protocol) */
    MlfValue *s_inline = mlf_string("v9-compact", 10);
    MlfValue *h1 = mlf_hole();
    MlfValue *h2 = mlf_hole();
    mlf_fill(h1, s_inline);
    mlf_fill(h2, h1);

    MlfValue *th_comp = mlf_thunk_new(v9_thunk_leaf_cb, 2);
    require(((uintptr_t)th_comp & 15u) == 0u, "THUNK_COMPACT must remain untagged (base + 0)");
    compact_slot_set(th_comp, 0, mk_small(4));
    compact_slot_set(th_comp, 1, mk_small(6));

    MlfValue *caps_pool[7] = {
        mlf_constructor1(192, mk_small(10)),
        pinned_c2,
        h2,
        th_comp,
        mlf_primitive(8),
        mlf_string("X", 1),
        mk_small(19)
    };

    MlfValue *list = mlf_constructor(0, 0);
    size_t dummy_hits = 0;
    for (size_t w = 2; w <= 7; ++w) {
        MlfValue *cl = NULL;
        if ((w & 1u) == 0u) {
            cl = mlf_closure_new(v9_compact_closure_cb, w);
        } else {
            void *cmem = inline_bump_try(16u + w * 8u, &dummy_hits);
            if (cmem) {
                uint64_t cl_hdr = pack_v10_obj_hdr(5u, (uint16_t)w);
                memcpy(cmem, &cl_hdr, sizeof cl_hdr);
                MlfCode fn = v9_compact_closure_cb;
                memcpy((char *)cmem + 8, &fn, sizeof fn);
                cl = tag_whnf_raw(cmem);
            } else {
                cl = mlf_closure_new(v9_compact_closure_cb, w);
            }
        }
        require(((uintptr_t)cl & 15u) == 8u, "CLOSURE_COMPACT must carry Bit-3 WHNF tag");
        void *cbase = untag_val(cl);
        for (size_t j = 0; j < w; ++j) {
            compact_slot_set(cbase, j, caps_pool[j]);
        }
        list = mlf_constructor2(193, cl, list);
    }
    g_roots[27] = list;

    /* 3. Oversized Old-Gen mlf_closure_new(w=200) -> FRESH_OLD_COMPACT_ENV */
    MlfValue *big_cl = mlf_closure_new(v9_compact_closure_cb, 200);
    require(((uintptr_t)big_cl & 15u) == 8u, "large Old-Gen mlf_closure_new must carry Bit-3 tag");
    void *big_base = untag_val(big_cl);
    for (size_t i = 0; i < 200; ++i) {
        compact_slot_set(big_base, i, mlf_constructor1(194, mk_small((int64_t)(i + 1))));
    }
    g_roots[28] = big_cl;

    /* 4. Pinned Nursery CLOSURE_COMPACT held on stack across Minor GC */
    MlfValue *volatile pinned_cl = mlf_closure_new(v9_compact_closure_cb, 3);
    void *pbase = untag_val(pinned_cl);
    compact_slot_set(pbase, 0, caps_pool[0]);
    compact_slot_set(pbase, 1, pinned_c2);
    compact_slot_set(pbase, 2, h2);
    mlf_nursery_collect_for_test();
    require(rd_small(mlf_apply1(pinned_cl, mk_small(5))) == 45,
            "pinned CLOSURE_COMPACT result mismatch after Minor GC");
    require(mlf_tag(pinned_c2) == 195 && rd_small(mlf_field(pinned_c2, 0)) == 20,
            "pinned child corrupted across Minor GC");
}

static NOINLINE void verify_v9_disp8_alive(void) {
    require(mlf_tag(g_roots[25]) == 191 && rd_small(mlf_field(g_roots[25], 1)) == 1919 &&
            rd_small(mlf_string_length(mlf_field(g_roots[25], 0))) == 14,
            "Bit-3 tagged WHNF retained object payload corrupted");
}

static NOINLINE void test19_check_bit3_tags(void) {
    /* 1. Canonical Bit-3 WHNF tagging & mlf_peek contract across object kinds */
    MlfValue *whnf_samples[] = {
        mlf_closure(v9_zero_cap_cb, NULL),
        mlf_closure_new(v9_zero_cap_cb, 0),
        mlf_closure_multi(v9_zero_cap_cb, NULL, &v9_multi2_valid_desc),
        mlf_constructor1(190, mk_small(1)),
        mlf_constructor2(190, mk_small(1), mk_small(2)),
        mlf_constructor_new(190, 4),
        mlf_string("", 0),
        mlf_string("A", 1),
        mlf_string("v9-short", 8),
        mlf_double(3.25),
        mlf_integer("9223372036854775807"),
        mlf_primitive(8),
        mlf_st_new_array(mk_small(2), mk_small(0))
    };
    for (size_t i = 0; i < sizeof whnf_samples / sizeof whnf_samples[0]; ++i) {
        MlfValue *v = whnf_samples[i];
        require(((uintptr_t)v & 15u) == 8u, "WHNF heap object must have (ptr & 15) == 8");
        require(mlf_peek(v) == v, "mlf_peek must return WHNF object directly");
    }
    MlfValue *deferred_samples[] = {
        mlf_hole(),
        mlf_thunk(v9_zero_cap_cb, NULL),
        mlf_thunk_new(v9_thunk_leaf_cb, 2),
        mlf_application(whnf_samples[0], mk_small(1))
    };
    for (size_t i = 0; i < sizeof deferred_samples / sizeof deferred_samples[0]; ++i) {
        MlfValue *v = deferred_samples[i];
        require(((uintptr_t)v & 15u) == 0u, "deferred heap object must have (ptr & 15) == 0");
        require(mlf_peek(v) == NULL, "mlf_peek must return NULL on deferred object");
    }
    require(rd_small(mlf_apply1(whnf_samples[1], mk_small(7))) == 107,
            "0-capture mlf_closure_new apply mismatch");
}

static NOINLINE void test19_abi_v9_bit3_displacement_and_compact_closures(void) {
    test19_check_bit3_tags();
    scrub_stack_16kb();

    /* 2. Bit-3 WHNF retention across 3x Major GC */
    setup_v9_displacement8_target();
    for (int r = 0; r < 3; ++r) {
        scrub_stack_16kb();
        churn_nursery(20000);
        mlf_gc_collect();
    }
    verify_v9_disp8_alive();
    g_roots[25] = NULL;
    for (int r = 0; r < 3; ++r) {
        scrub_stack_16kb();
        mlf_gc_collect();
    }

    /* 3. CLOSURE_COMPACT (w=2..7 + w=200) + w=1 magic payload + mixed pinned/INDIRECT/THUNK_COMPACT */
    MlfValue *pinned_c2 = mlf_constructor2(195, mk_small(20), mk_small(21));
    test19_v9_pinned_and_evac_helper(pinned_c2);
    pinned_c2 = NULL;

    scrub_stack_16kb();
    churn_nursery(80000);
    mlf_gc_collect();
    mlf_nursery_collect_for_test();
    churn_nursery(40000);
    mlf_gc_collect();

    require(rd_small(mlf_apply1(g_roots[26], mk_small(1))) == 100,
            "w=1 magic ENV_EMBEDDED_TAG-shaped WHNF capture failed after GC");

    /* Expected sums for w=7 down to 2 (list is reversed):
     * caps_pool contributions: [10, 20, 10, 10, 30, 1, 19] -> prefix sums:
     * w=2: 30, w=3: 40, w=4: 50, w=5: 80, w=6: 81, w=7: 100; plus arg=5 */
    static const int64_t expected_sums[6] = { 105, 86, 85, 55, 45, 35 };
    MlfValue *cur = g_roots[27];
    for (int idx = 0; idx < 6; ++idx) {
        require(mlf_tag(cur) == 193, "compact closure list tag");
        MlfValue *cl = mlf_field(cur, 0);
        require(((uintptr_t)cl & 15u) == 8u, "promoted CLOSURE_COMPACT must retain Bit-3 tag");
        require(rd_small(mlf_apply1(cl, mk_small(5))) == expected_sums[idx],
                "promoted CLOSURE_COMPACT result mismatch");
        cur = mlf_field(cur, 1);
    }
    require(mlf_tag(cur) == 0, "compact closure list nil");

    require(rd_small(mlf_apply1(g_roots[28], mk_small(7))) == 200 * 201 / 2 + 7,
            "large Old-Gen mlf_closure_new(w=200) result mismatch");

    g_roots[26] = g_roots[27] = g_roots[28] = NULL;
}

/* --- Test 20: W4-3A P0-1 Weak-Prune of all 4 Nursery remset* vectors under VERIFY=2 --- */
static NOINLINE void test20_create_dead_remset_owners(void) {
    /* 1. Promote Old-Gen containers via Minor GC, then mutate them to point into Nursery. */
    MlfValue *arr = mlf_st_new_array(mk_small(4), mk_small(0));
    MlfValue *tbl_small = mlf_new_int_table();
    MlfValue *tbl_wide = mlf_new_int_table();
    MlfValue *hole = mlf_hole();
    g_roots[20] = arr;
    g_roots[21] = tbl_small;
    g_roots[22] = tbl_wide;
    g_roots[23] = hole;
    arr = tbl_small = tbl_wide = hole = NULL;
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    churn_nursery(1024);
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();

    /* Attach fresh Nursery pointers to promoted Old-Gen owners (populates remset & remset_tables). */
    MlfValue *n_val1 = mlf_constructor1(201, mk_small(11));
    MlfValue *n_val2 = mlf_string("dead-remset-nursery-str", 23);
    MlfValue *n_val3 = mlf_constructor2(202, n_val1, n_val2);
    mlf_st_write_array(g_roots[20], mk_small(0), n_val1);
    mlf_write_int_table(g_roots[21], mk_small(7), mlf_integer("9223372036854775806"));
    mlf_write_int_table(g_roots[22], mlf_integer("9223372036854775807"), mlf_integer("9223372036854775805"));
    mlf_fill(g_roots[23], n_val3);

    /* 2. Fresh oversized Old-Gen containers (>4KiB) holding Nursery pointers (remset_fresh_old). */
    MlfValue *wide = mlf_constructor_new(203, 540);
    require(!is_nursery_addr(wide), "test20 wide ctor (>4KiB) must allocate directly in Old-Gen");
    for (size_t i = 0; i < 540; ++i) {
        wr_ptr_at(untag_val(wide), 16u + i * 8u, n_val1);
    }
    MlfValue *big_cl = mlf_closure_new(v9_compact_closure_cb, 540);
    require(!is_nursery_addr(big_cl), "test20 compact closure (>4KiB) must allocate directly in Old-Gen");
    void *big_cl_base = untag_val(big_cl);
    for (size_t i = 0; i < 540; ++i) {
        compact_slot_set(big_cl_base, i, n_val2);
    }
    MlfEnv *standalone_env = mlf_env_new(540);
    require(!is_nursery_addr(standalone_env), "test20 standalone env (>4KiB) must allocate directly in Old-Gen");
    for (size_t i = 0; i < 540; ++i) {
        mlf_env_set(standalone_env, i, n_val3);
    }
    (void)mlf_closure(v9_zero_cap_cb, standalone_env);

    /* Drop all static roots to the Old-Gen owners before returning. */
    g_roots[20] = g_roots[21] = g_roots[22] = g_roots[23] = NULL;
}

static NOINLINE void test20_oldgen_weak_prune_remset_uaf_verify2(void) {
    for (int round = 0; round < 6; ++round) {
        test20_create_dead_remset_owners();
        scrub_stack_16kb();
        /* Major GC must weak-prune all dead Old-Gen owners BEFORE PROT_NONE sweep! */
        mlf_gc_collect();
        mlf_gc_collect();
        /* Subsequent Minor GC iterates remset/remset_env/remset_tables/remset_fresh_old:
         * any unpruned dead Old-Gen owner triggers immediate PROT_NONE SIGSEGV under VERIFY=2. */
        MlfValue *sentinel = mlf_constructor2(204, mk_small(round), mlf_string("alive", 5));
        g_roots[24] = sentinel;
        sentinel = NULL;
        scrub_stack_16kb();
        mlf_nursery_collect_for_test();
        churn_nursery(4096);
        mlf_nursery_collect_for_test();
        require(mlf_tag(g_roots[24]) == 204 && rd_small(mlf_field(g_roots[24], 0)) == round,
                "weak-prune survivor corrupted");
        g_roots[24] = NULL;
    }
}

/* --- Test 21: W4-3A P1-1 Sweep-Time Finalizers (BIG_INTEGER GMP + SMALL_INT_TABLE->INT_TABLE) --- */
static NOINLINE void test21_alloc_finalizable_batch(size_t big_count, size_t tbl_count) {
    MlfValue *s_a = mlf_string("12345678901234567890123456789012345678901234567890", 50);
    MlfValue *s_b = mlf_string("98765432109876543210987654321098765432109876543210", 50);
    MlfValue *big_a = mlf_prim1(126, s_a); /* READ_INTEGER -> real GMP BIG_INTEGER */
    MlfValue *big_b = mlf_prim1(126, s_b);
    for (size_t i = 0; i < big_count; ++i) {
        MlfValue *v = (i & 1u)
            ? mlf_prim2(120, big_a, big_b) /* MUL_INTEGER (multi-limb GMP allocation) */
            : mlf_prim2(118, big_a, big_b); /* ADD_INTEGER (GMP allocation) */
        if (i == 0) require(mlf_truth(mlf_prim2(123, v, v)), "EQ_INTEGER sanity"); /* EQ_INTEGER */
    }
    MlfValue *wide_key = mlf_integer("9223372036854775807");
    for (size_t i = 0; i < tbl_count; ++i) {
        MlfValue *tbl = mlf_new_int_table();
        for (int k = 0; k < 16; ++k) {
            mlf_write_int_table(tbl, mk_small(k), mk_small(k * 3));
        }
        if (i & 1u) {
            /* Upgrade SMALL_INT_TABLE -> INT_TABLE in-place to verify sweep-time v->tag dispatch. */
            mlf_write_int_table(tbl, wide_key, mk_small(999));
            require(rd_small(mlf_read_int_table(tbl, wide_key)) == 999,
                    "upgraded INT_TABLE read mismatch");
        } else {
            require(rd_small(mlf_read_int_table(tbl, mk_small(5))) == 15,
                    "SMALL_INT_TABLE read mismatch");
        }
    }
}

static NOINLINE void test21_oldgen_finalizers_bigint_and_khash_upgrade(int full_leak_stress) {
    size_t big_count = full_leak_stress ? 100000u : 4000u;
    size_t tbl_count = full_leak_stress ? 2000u : 400u;
    size_t base_live = 0u;
    if (mlf_gc_is_oldgen_active()) {
        scrub_stack_16kb();
        mlf_gc_collect();
        base_live = mlf_gc_live_bytes();
    }
    test21_alloc_finalizable_batch(big_count, tbl_count);
    scrub_stack_16kb();
    mlf_gc_collect();
    scrub_stack_16kb();
    mlf_gc_collect();
    if (mlf_gc_is_oldgen_active()) {
        size_t live = mlf_gc_live_bytes();
        require(live <= base_live || (live - base_live) <= 256u * 1024u,
                "finalized BIG_INTEGER / INT_TABLE objects were not swept");
    }
}

/* --- Test 22: Static .data Non-ASCII STRING literal lazy indices across VERIFY=2 --- */
static struct {
    _Alignas(16) int32_t tag;
    int32_t padding;
    uint64_t length;
    const unsigned char *bytes;
    size_t *indices;
} test22_dense_lit = { 8, 0, 6, (const unsigned char *)"\xce\xbb\xf0\x9f\x98\x80", NULL },
  test22_sparse_lit = { 8, 0, 32, (const unsigned char *)"012345678901234567890123456789\xce\xbb", NULL };

static NOINLINE void test22_oldgen_static_unicode_string_indices_verify2(void) {
    MlfValue *dense = (MlfValue *)((char *)&test22_dense_lit + 8);
    MlfValue *sparse = (MlfValue *)((char *)&test22_sparse_lit + 8);
    for (int pass = 0; pass < 3; ++pass) {
        require(rd_small(mlf_string_length(dense)) == 2, "static dense Unicode length");
        require(rd_small(mlf_string_code_at(dense, mk_small(0))) == 955, "static dense scalar 0");
        require(rd_small(mlf_string_code_at(dense, mk_small(1))) == 128512, "static dense scalar 1");
        require(rd_small(mlf_string_length(sparse)) == 31, "static sparse Unicode length");
        require(rd_small(mlf_string_code_at(sparse, mk_small(30))) == 955, "static sparse scalar 30");
        scrub_stack_16kb();
        mlf_gc_collect();
    }
}

/* --- Test 23: Scheme B Nursery sizing guard (GC_INITIAL_HEAP_SIZE vs GC_MAXIMUM_HEAP_SIZE vs MLF_NURSERY_MB) --- */
#if !defined(_WIN32) && !defined(MLF_ALLOCATION_AUDIT)
#if defined(__SANITIZE_ADDRESS__)
#define NURSERY_TEST_HAS_ASAN 1
#elif defined(__has_feature)
#if __has_feature(address_sanitizer)
#define NURSERY_TEST_HAS_ASAN 1
#else
#define NURSERY_TEST_HAS_ASAN 0
#endif
#else
#define NURSERY_TEST_HAS_ASAN 0
#endif

static void check_nursery_sizing_child(const char *init_heap,
                                       const char *max_heap,
                                       const char *nursery_mb,
                                       size_t api_cap_bytes,
                                       size_t expected_span_bytes,
                                       const char *label) {
    fflush(stdout);
    fflush(stderr);
    pid_t pid = fork();
    require(pid >= 0, "fork failed in nursery sizing guard test");
    if (pid == 0) {
        unsetenv("MLF_NURSERY");
        unsetenv("MLF_NURSERY_MB");
        unsetenv("MLF_NURSERY_BLOCK_KB");
        unsetenv("MLF_GC_VERIFY");
        unsetenv("MLF_GC_STATS");
        unsetenv("GC_PRINT_STATS");
        unsetenv("GC_INITIAL_HEAP_SIZE");
        unsetenv("GC_MAXIMUM_HEAP_SIZE");
        if (init_heap) setenv("GC_INITIAL_HEAP_SIZE", init_heap, 1);
        if (max_heap) setenv("GC_MAXIMUM_HEAP_SIZE", max_heap, 1);
        if (nursery_mb) setenv("MLF_NURSERY_MB", nursery_mb, 1);
        if (api_cap_bytes > 0u) mlf_gc_set_max_heap_bytes(api_cap_bytes);
        (void)mlf_env_new(1);
        size_t default_block_bytes = 8192u;
        size_t got_b = 0u, got_p = 0u, got_u = 0u;
        int got_v = -1;
        mlf_nursery_geometry_for_test(&got_b, &got_p, &got_u, &got_v);
        if (got_b != default_block_bytes ||
            !mlf_nursery_fast.block_start ||
            mlf_nursery_fast.limit != mlf_nursery_fast.block_start + default_block_bytes) {
            fprintf(stderr, "runtime nursery: %s: unexpected default block size (%zu)\n", label, got_b);
            _exit(92);
        }
        if (mlf_nursery_span != expected_span_bytes) {
            fprintf(stderr,
                    "runtime nursery: %s: expected mlf_nursery_span=%zu, got %zu\n",
                    label, expected_span_bytes, (size_t)mlf_nursery_span);
            _exit(91);
        }
        _exit(0);
    }
    int status = 0;
    require(waitpid(pid, &status, 0) == pid, "waitpid failed in nursery sizing guard test");
    require(WIFEXITED(status) && WEXITSTATUS(status) == 0, label);
}

static void run_oom_child_and_check(void (*child_fn)(void), const char *label) {
    int err_pipe[2];
    require(pipe(err_pipe) == 0, "pipe failed in OOM regression helper");
    fflush(stdout);
    fflush(stderr);
    pid_t pid = fork();
    require(pid >= 0, "fork failed in OOM regression helper");
    if (pid == 0) {
        close(err_pipe[0]);
        dup2(err_pipe[1], STDERR_FILENO);
        close(err_pipe[1]);
        child_fn();
        _exit(0);
    }
    close(err_pipe[1]);
    char errbuf[512];
    size_t used = 0;
    for (;;) {
        ssize_t n = read(err_pipe[0], errbuf + used, sizeof(errbuf) - 1u - used);
        if (n <= 0) break;
        used += (size_t)n;
        if (used >= sizeof(errbuf) - 1u) break;
    }
    errbuf[used] = '\0';
    close(err_pipe[0]);
    int status = 0;
    require(waitpid(pid, &status, 0) == pid, "waitpid failed in OOM regression helper");
    require(WIFEXITED(status) && WEXITSTATUS(status) == 1 &&
            strstr(errbuf, "Runtime: out of memory") != NULL,
            label);
}

static void oom_child_low_heap_oldgen(void) {
    unsetenv("MLF_NURSERY");
    unsetenv("MLF_GC_VERIFY");
    unsetenv("MLF_GC_STATS");
    unsetenv("GC_PRINT_STATS");
    setenv("GC_MAXIMUM_HEAP_SIZE", "8388608", 1);
    setenv("MLF_NURSERY_MB", "64", 1);
    MlfValue *acc = mk_small(0);
    for (int i = 0; i < 12; ++i) {
        MlfEnv *big_env = mlf_env_new(131072u);
        MlfValue *cl = mlf_closure((MlfCode)(uintptr_t)0x2000, big_env);
        acc = mlf_constructor2(99, cl, acc);
    }
    (void)acc;
}

static void oom_child_post_init_large_env(void) {
    unsetenv("MLF_NURSERY");
    unsetenv("MLF_NURSERY_MB");
    unsetenv("GC_MAXIMUM_HEAP_SIZE");
    unsetenv("MLF_GC_STATS");
    unsetenv("GC_PRINT_STATS");
    setenv("MLF_GC_VERIFY", "2", 1);
    MlfValue *seed = mlf_constructor1(77, mk_small(1));
    mlf_gc_collect();
    mlf_gc_collect();
    mlf_gc_set_max_heap_bytes(4u * 1024u * 1024u);
    MlfEnv *big = mlf_env_new(131072u);
    (void)seed;
    (void)big;
}

static void oom_child_subpage_env(void) {
    unsetenv("MLF_NURSERY");
    unsetenv("MLF_GC_VERIFY");
    unsetenv("MLF_GC_STATS");
    unsetenv("GC_PRINT_STATS");
    setenv("GC_MAXIMUM_HEAP_SIZE", "1024", 1);
    setenv("MLF_NURSERY_MB", "64", 1);
    MlfValue *root = mlf_constructor(1, 0);
    if (mlf_nursery_span != 0u) _exit(92);
    for (size_t i = 0; i < 64u; ++i) {
        root = mlf_constructor2(99, mlf_boolean(1), root);
    }
    (void)root;
}

static void oom_child_subpage_api(void) {
    unsetenv("MLF_NURSERY");
    unsetenv("MLF_NURSERY_MB");
    unsetenv("MLF_GC_VERIFY");
    unsetenv("MLF_GC_STATS");
    unsetenv("GC_PRINT_STATS");
    unsetenv("GC_MAXIMUM_HEAP_SIZE");
    mlf_gc_set_max_heap_bytes(1024u);
    MlfValue *root = mlf_constructor(1, 0);
    if (mlf_nursery_span != 0u) _exit(92);
    for (size_t i = 0; i < 64u; ++i) {
        root = mlf_constructor2(99, mlf_boolean(1), root);
    }
    (void)root;
}

static MlfValue *test23_chain_root;

static void oom_child_pre_init_small_chain(void) {
    unsetenv("MLF_NURSERY");
    unsetenv("MLF_NURSERY_MB");
    unsetenv("MLF_GC_VERIFY");
    unsetenv("MLF_GC_STATS");
    unsetenv("GC_PRINT_STATS");
    unsetenv("GC_MAXIMUM_HEAP_SIZE");
    mlf_gc_set_max_heap_bytes(4u * 1024u * 1024u);
    mlf_register_roots(&test23_chain_root, &test23_chain_root + 1);
    test23_chain_root = mlf_constructor(1, 0);
    for (size_t i = 0; i < 163840u; ++i) {
        test23_chain_root = mlf_constructor2(99, mlf_boolean(1), test23_chain_root);
    }
}

static void oom_child_post_init_small_chain_impl(int verify_level) {
    unsetenv("MLF_NURSERY");
    unsetenv("MLF_NURSERY_MB");
    unsetenv("MLF_GC_STATS");
    unsetenv("GC_PRINT_STATS");
    unsetenv("GC_MAXIMUM_HEAP_SIZE");
    if (verify_level > 0) setenv("MLF_GC_VERIFY", "2", 1);
    else unsetenv("MLF_GC_VERIFY");
    mlf_register_roots(&test23_chain_root, &test23_chain_root + 1);
    test23_chain_root = mlf_constructor2(99, mlf_boolean(1), mlf_constructor(1, 0));
    mlf_gc_collect();
    mlf_gc_collect();
    /* Leave an active bump block open, then tighten cap below the 64 MiB nursery. */
    MlfValue *active_live = mlf_constructor2(88, mlf_boolean(1), test23_chain_root);
    test23_chain_root = active_live;
    mlf_gc_set_max_heap_bytes(4u * 1024u * 1024u);
    /* Shared C/LLVM bump-pointer fast path MUST be closed immediately. */
    if (mlf_nursery_fast.cursor != NULL || mlf_nursery_fast.limit != NULL) _exit(93);
    /* Existing live objects in the 64 MiB nursery MUST remain intact. */
    if (mlf_tag(test23_chain_root) != 88) _exit(94);
    if (mlf_tag(mlf_field(test23_chain_root, 1)) != 99) _exit(95);
    /* Attempting to allocate new small nodes under the tightened cap MUST OOM. */
    for (size_t i = 0; i < 163840u; ++i) {
        test23_chain_root = mlf_constructor2(99, mlf_boolean(1), test23_chain_root);
    }
}

static void oom_child_post_init_small_chain_v0(void) {
    oom_child_post_init_small_chain_impl(0);
}

static void oom_child_post_init_small_chain_v2(void) {
    oom_child_post_init_small_chain_impl(2);
}

static NOINLINE void test23_discard_large_env(void) {
    MlfEnv *e = mlf_env_new(262144u);
    mlf_env_set(e, 262143u, mlf_boolean(1));
    require(mlf_env_get(e, 262143u) == mlf_boolean(1), "discard large env slot mismatch");
}

static NOINLINE void test23_scrub_stack_words(void) {
    volatile uintptr_t scrub[2048];
    for (size_t i = 0; i < sizeof(scrub) / sizeof(scrub[0]); ++i) {
        scrub[i] = 0;
    }
}

static void check_post_init_explicit_gc_restore_child(int verify_level, const char *label) {
    fflush(stdout);
    fflush(stderr);
    pid_t pid = fork();
    require(pid >= 0, "fork failed in explicit-GC cap restore test");
    if (pid == 0) {
        unsetenv("MLF_NURSERY");
        unsetenv("MLF_NURSERY_MB");
        unsetenv("GC_MAXIMUM_HEAP_SIZE");
        unsetenv("MLF_GC_STATS");
        unsetenv("GC_PRINT_STATS");
        if (verify_level > 0) setenv("MLF_GC_VERIFY", "2", 1);
        else unsetenv("MLF_GC_VERIFY");
        test23_discard_large_env();
        test23_scrub_stack_words();
        size_t cap = (size_t)mlf_nursery_span + (1u * 1024u * 1024u);
        if (mlf_gc_mapped_bytes() <= (1u * 1024u * 1024u)) _exit(91);
        mlf_gc_set_max_heap_bytes(cap);
        mlf_gc_collect();
        /* If conservative stack scanning happened to retain the discarded env,
         * scrub once more and collect again; if still pinned, skip cleanly rather
         * than flaking, otherwise strictly assert nursery admission restores. */
        if (mlf_gc_mapped_bytes() != 0u) {
            test23_scrub_stack_words();
            mlf_gc_collect();
            if (mlf_gc_mapped_bytes() != 0u) _exit(0);
        }
        MlfEnv *e = mlf_env_new(1u);
        mlf_env_set(e, 0u, mlf_boolean(1));
        if (mlf_env_get(e, 0u) != mlf_boolean(1)) _exit(92);
        if ((uintptr_t)e - mlf_nursery_base >= mlf_nursery_span) _exit(93);
        _exit(0);
    }
    int status = 0;
    require(waitpid(pid, &status, 0) == pid, "waitpid failed in explicit-GC cap restore test");
    require(WIFEXITED(status) && WEXITSTATUS(status) == 0, label);
}

static void test23_nursery_sizing_env_guard(void) {
#if NURSERY_TEST_HAS_ASAN
    const char *force_asan = getenv("MLF_NURSERY_FORCE_ASAN");
    if (!force_asan || force_asan[0] != '1') return;
#endif
    /* 1. Startup hint GC_INITIAL_HEAP_SIZE alone MUST NOT collapse the default 64 MiB nursery. */
    check_nursery_sizing_child("8388608", NULL, NULL, 0u,
                               64u * 1024u * 1024u,
                               "GC_INITIAL_HEAP_SIZE alone must keep 64 MiB nursery");
    /* 2. Hard cap GC_MAXIMUM_HEAP_SIZE=8 MiB MUST still scale nursery down to 1 MiB. */
    check_nursery_sizing_child(NULL, "8388608", NULL, 0u,
                               1u * 1024u * 1024u,
                               "GC_MAXIMUM_HEAP_SIZE=8MiB must scale nursery to 1 MiB");
    /* 3. Hard cap GC_MAXIMUM_HEAP_SIZE=32 MiB MUST scale nursery proportionally to 4 MiB. */
    check_nursery_sizing_child(NULL, "33554432", NULL, 0u,
                               4u * 1024u * 1024u,
                               "GC_MAXIMUM_HEAP_SIZE=32MiB must scale nursery to 4 MiB");
    /* 4. Hard cap via mlf_gc_set_max_heap_bytes(8 MiB) MUST scale nursery down to 1 MiB. */
    check_nursery_sizing_child(NULL, NULL, NULL, 8u * 1024u * 1024u,
                               1u * 1024u * 1024u,
                               "mlf_gc_set_max_heap_bytes(8MiB) must scale nursery to 1 MiB");
    /* 5. Explicit MLF_NURSERY_MB takes precedence over startup hint GC_INITIAL_HEAP_SIZE alone. */
    check_nursery_sizing_child("8388608", NULL, "16", 0u,
                               16u * 1024u * 1024u,
                               "explicit MLF_NURSERY_MB=16 must take precedence over GC_INITIAL_HEAP_SIZE");
    /* 6. Hard cap GC_MAXIMUM_HEAP_SIZE MUST clamp even explicit MLF_NURSERY_MB so nursery never bypasses OOM. */
    check_nursery_sizing_child("8388608", "8388608", "64", 0u,
                               1u * 1024u * 1024u,
                               "GC_MAXIMUM_HEAP_SIZE=8MiB must clamp explicit MLF_NURSERY_MB=64 to 1 MiB");
    /* 7. Runtime cap mlf_gc_set_max_heap_bytes(8 MiB) MUST also clamp explicit MLF_NURSERY_MB=64 to 1 MiB. */
    check_nursery_sizing_child(NULL, NULL, "64", 8u * 1024u * 1024u,
                               1u * 1024u * 1024u,
                               "mlf_gc_set_max_heap_bytes(8MiB) must clamp explicit MLF_NURSERY_MB=64 to 1 MiB");
    /* 8. Low-heap OOM negative control: GC_MAXIMUM_HEAP_SIZE=8 MiB + explicit MLF_NURSERY_MB=64
     *    retaining > 10 MiB of live Old-Gen payloads MUST exit 1 with "Runtime: out of memory". */
    run_oom_child_and_check(
        oom_child_low_heap_oldgen,
        "GC_MAXIMUM_HEAP_SIZE=8MiB + MLF_NURSERY_MB=64 must OOM cleanly (rc=1) on >10MiB live heap");
    /* 9. Post-init cap tightening below active nursery span MUST NOT unsigned-underflow:
     *    with default 64 MiB nursery already active and MLF_GC_VERIFY=2 checking scan_limit,
     *    calling mlf_gc_set_max_heap_bytes(4 MiB) and allocating a 1 MiB env MUST OOM cleanly. */
    run_oom_child_and_check(
        oom_child_post_init_large_env,
        "post-init mlf_gc_set_max_heap_bytes(4MiB) below 64MiB active nursery must OOM cleanly (rc=1)");
    /* 10. Sub-page hard cap (< 2 * OS page size, e.g. 1024 B) MUST disable nursery
     *     (span == 0) and OOM cleanly on 2048 B allocation via both env and API. */
    run_oom_child_and_check(
        oom_child_subpage_env,
        "GC_MAXIMUM_HEAP_SIZE=1024 + MLF_NURSERY_MB=64 must disable nursery and OOM cleanly");
    run_oom_child_and_check(
        oom_child_subpage_api,
        "mlf_gc_set_max_heap_bytes(1024) must disable nursery and OOM cleanly");
    /* 11. Pre-init vs post-init small-object parity: 5 MiB live constructor2 chain under
     *     4 MiB cap MUST OOM cleanly (rc=1, Runtime: out of memory) both pre-init and
     *     post-init (VERIFY=0 and VERIFY=2), while closing mlf_nursery_fast immediately
     *     and keeping existing live nursery objects intact. */
    run_oom_child_and_check(
        oom_child_pre_init_small_chain,
        "pre-init mlf_gc_set_max_heap_bytes(4MiB) must OOM cleanly on 5MiB constructor2 chain");
    run_oom_child_and_check(
        oom_child_post_init_small_chain_v0,
        "post-init mlf_gc_set_max_heap_bytes(4MiB) (VERIFY=0) must OOM cleanly on 5MiB constructor2 chain");
    run_oom_child_and_check(
        oom_child_post_init_small_chain_v2,
        "post-init mlf_gc_set_max_heap_bytes(4MiB) (VERIFY=2) must OOM cleanly on 5MiB constructor2 chain");
    /* 12. Post-init tighten -> uncap round-trip: existing live nursery objects survive
     *     tightening + GC + uncap + subsequent allocations under MLF_GC_VERIFY=2. */
    {
        fflush(stdout);
        fflush(stderr);
        pid_t pid = fork();
        require(pid >= 0, "fork failed in post-init tighten/uncap round-trip");
        if (pid == 0) {
            unsetenv("MLF_NURSERY");
            unsetenv("MLF_NURSERY_MB");
            unsetenv("GC_MAXIMUM_HEAP_SIZE");
            unsetenv("MLF_GC_STATS");
            unsetenv("GC_PRINT_STATS");
            setenv("MLF_GC_VERIFY", "2", 1);
            mlf_register_roots(&test23_chain_root, &test23_chain_root + 1);
            test23_chain_root = mlf_constructor2(71, mlf_boolean(1), mlf_constructor(1, 0));
            mlf_gc_set_max_heap_bytes(4u * 1024u * 1024u);
            if (mlf_nursery_fast.cursor != NULL || mlf_nursery_fast.limit != NULL) _exit(96);
            if (mlf_tag(test23_chain_root) != 71) _exit(97);
            mlf_gc_set_max_heap_bytes(0u);
            for (size_t i = 0; i < 2048u; ++i) {
                test23_chain_root = mlf_constructor2(72, mlf_boolean(1), test23_chain_root);
            }
            mlf_gc_collect();
            MlfValue *p = test23_chain_root;
            for (size_t i = 0; i < 2048u; ++i) {
                if (mlf_tag(p) != 72) _exit(98);
                p = mlf_field(p, 1);
            }
            if (mlf_tag(p) != 71) _exit(99);
            _exit(0);
        }
        int status = 0;
        require(waitpid(pid, &status, 0) == pid, "waitpid failed in post-init tighten/uncap round-trip");
        require(WIFEXITED(status) && WEXITSTATUS(status) == 0,
                "post-init tighten -> uncap round-trip must preserve live objects and restore allocation");
    }
    /* 13. Post-init cap tightening while garbage Old-Gen exceeds cap, followed by
     *     explicit mlf_gc_collect() bringing mapped+nursery back within cap:
     *     nursery admission MUST restore automatically without re-calling
     *     mlf_gc_set_max_heap_bytes() (both VERIFY=0 and VERIFY=2). */
    check_post_init_explicit_gc_restore_child(
        0, "post-init explicit mlf_gc_collect() back under cap (VERIFY=0) must restore nursery admission");
    check_post_init_explicit_gc_restore_child(
        2, "post-init explicit mlf_gc_collect() back under cap (VERIFY=2) must restore nursery admission");
}
#endif

static NOINLINE void test24_oldgen_gmp_external_pressure(void) {
    /* Allocate ~20 MiB of transient 8000-digit BIG_INTEGER products (only ~144 KiB
     * of 24-byte MlfObj headers) so exact old_gmp_{malloc,realloc,free} accounting
     * MUST trigger automatic Major GC before any manual mlf_gc_collect().
     * Independent mathematical oracle: (10^4000 - 1)^2 = 9*3999 + '8' + 0*3999 + '1'. */
    char digits[4001];
    memset(digits, '9', 4000);
    digits[4000] = '\0';
    char expected_digits[8001];
    memset(expected_digits, '9', 3999);
    expected_digits[3999] = '8';
    memset(expected_digits + 4000, '0', 3999);
    expected_digits[7999] = '1';
    expected_digits[8000] = '\0';

    MlfValue *s = mlf_string(digits, 4000);
    MlfValue *es = mlf_string(expected_digits, 8000);
    MlfValue *a = mlf_prim1(126, s); /* READ_INTEGER */
    MlfValue *b = mlf_prim1(126, s);
    MlfValue *expected = mlf_prim1(126, es);
    g_roots[25] = a;
    g_roots[26] = b;
    g_roots[27] = expected;
    g_roots[28] = NULL;

    mlf_gc_collect();
    uint64_t majors_before = mlf_gc_major_count();

    for (int i = 0; i < 6000; ++i) {
        MlfValue *p = mlf_prim2(120, g_roots[25], g_roots[26]); /* MUL_INTEGER */
        if (i == 0) {
            g_roots[28] = p; /* Retain across all automatic GCs in this loop */
            require(mlf_truth(mlf_prim2(123, p, g_roots[27])),
                    "initial BIG_INTEGER product must match independent oracle");
        } else if (i == 5999) {
            require(mlf_truth(mlf_prim2(123, p, g_roots[27])),
                    "final BIG_INTEGER product under external GC pressure must match oracle");
            require(mlf_truth(mlf_prim2(123, g_roots[28], g_roots[27])),
                    "rooted BIG_INTEGER surviving automatic external-pressure GC corrupted");
        }
    }

    uint64_t majors_after_loop = mlf_gc_major_count();
    if (mlf_gc_is_oldgen_active()) {
        require(majors_after_loop > majors_before,
                "BIG_INTEGER external GMP pressure did not trigger automatic Major GC");
    }

    g_roots[25] = NULL;
    g_roots[26] = NULL;
    g_roots[27] = NULL;
    g_roots[28] = NULL;
    scrub_stack_16kb();
    mlf_gc_collect();
}

static NOINLINE uintptr_t test25_create_swept_oldgen_addr(void) {
    /* Allocate a batch of OldGen BIG_INTEGERs, capture one address, drop all
     * references, and collect so the slot is swept (0xDD / PROT_NONE under VERIFY). */
    uintptr_t captured = 0u;
    for (int i = 0; i < 64; ++i) {
        MlfValue *v = mlf_integer("4611686018427387904");
        if (i == 32) captured = (uintptr_t)v;
    }
    return captured;
}

static NOINLINE void test25_seed_malloc_slabs(uintptr_t poison_word) {
    /* Pre-fill and release malloc blocks across khash vals[] sizes so newly
     * allocated khash value arrays are likely to hold a non-immediate word
     * before kh_val(t, i) is explicitly initialized. */
    static const size_t sizes[] = { 32u, 64u, 128u, 256u, 512u, 1024u, 2048u, 4096u };
    void *ptrs[8 * 8];
    size_t count = 0u;
    for (size_t s = 0; s < sizeof(sizes) / sizeof(sizes[0]); ++s) {
        for (int r = 0; r < 8; ++r) {
            uintptr_t *buf = (uintptr_t *)malloc(sizes[s]);
            require(buf != NULL, "test25 malloc failed");
            size_t words = sizes[s] / sizeof(uintptr_t);
            for (size_t w = 0; w < words; ++w) buf[w] = poison_word;
            ptrs[count++] = buf;
        }
    }
    for (size_t i = 0; i < count; ++i) free(ptrs[i]);
}

static NOINLINE void test25_add_int_table_uninit_slot_major_gc_verify2(void) {
    /* Regression guard for mlf_add_int_table GC safety on BOTH SMALL_INT_TABLE
     * and INT_TABLE branches: when kh_put inserts a new slot and
     * add_evaluated_integers(old, delta) allocates an OldGen INTEGER (e.g.
     * delta = 2^62) that triggers Major GC, kh_val(t, i) must already be
     * initialized (small(0)) rather than uninitialized heap memory. */
    uintptr_t stale_old = test25_create_swept_oldgen_addr();
    scrub_stack_16kb();
    mlf_gc_collect();
    mlf_gc_collect();

    MlfValue *delta_2p62 = mlf_integer("4611686018427387904");      /* 2^62 (boxed OldGen INTEGER) */
    MlfValue *expect_2p62_p1 = mlf_integer("4611686018427387905");  /* 2^62 + 1 */
    MlfValue *neg_2p62_m1 = mlf_integer("-4611686018427387905");    /* -2^62 - 1 (boxed OldGen INTEGER) */

    g_roots[25] = delta_2p62;
    g_roots[26] = expect_2p62_p1;
    g_roots[27] = neg_2p62_m1;

    /* 1. Exact 2^62 boundary miss + hit semantics on SMALL_INT_TABLE and INT_TABLE. */
    {
        MlfValue *tbl_s = mlf_new_int_table();
        MlfValue *old0 = mlf_add_int_table(tbl_s, mk_small(7), g_roots[25]);
        require(rd_small(old0) == 0, "SMALL_INT_TABLE 2^62 miss must return 0");
        require(mlf_truth(mlf_eq_int(mlf_read_int_table(tbl_s, mk_small(7)), g_roots[25])),
                "SMALL_INT_TABLE 2^62 miss stored wrong value");
        MlfValue *old1 = mlf_add_int_table(tbl_s, mk_small(7), mk_small(1));
        require(mlf_truth(mlf_eq_int(old1, g_roots[25])),
                "SMALL_INT_TABLE 2^62 hit must return previous 2^62");
        require(mlf_truth(mlf_eq_int(mlf_read_int_table(tbl_s, mk_small(7)), g_roots[26])),
                "SMALL_INT_TABLE 2^62 hit stored wrong sum 2^62+1");

        MlfValue *tbl_w = mlf_new_int_table();
        MlfValue *wold0 = mlf_add_int_table(tbl_w, g_roots[25], g_roots[25]);
        require(rd_small(wold0) == 0, "INT_TABLE 2^62 miss must return 0");
        require(mlf_truth(mlf_eq_int(mlf_read_int_table(tbl_w, g_roots[25]), g_roots[25])),
                "INT_TABLE 2^62 miss stored wrong value");
        MlfValue *wold1 = mlf_add_int_table(tbl_w, g_roots[25], mk_small(1));
        require(mlf_truth(mlf_eq_int(wold1, g_roots[25])),
                "INT_TABLE 2^62 hit must return previous 2^62");
        require(mlf_truth(mlf_eq_int(mlf_read_int_table(tbl_w, g_roots[25]), g_roots[26])),
                "INT_TABLE 2^62 hit stored wrong sum 2^62+1");
    }

    /* 2. Calibrate how many 64 KiB OldGen chunks approach old_next_gc_bytes so
     *    that automatic Major GC is guaranteed to fire STRICTLY INSIDE
     *    mlf_add_int_table() regardless of default/overridden heap thresholds. */
    size_t warmup_chunks = 0u;
    if (mlf_gc_is_oldgen_active()) {
        scrub_stack_16kb();
        mlf_gc_collect();
        uint64_t m0 = mlf_gc_major_count();
        while (mlf_gc_major_count() == m0 && warmup_chunks < 16384u) {
            (void)mlf_constructor_new(205, 8192); /* ~64 KiB oversized OldGen */
            ++warmup_chunks;
        }
        require(mlf_gc_major_count() > m0, "test25 failed to calibrate OldGen threshold");
    }

    /* 3. SMALL_INT_TABLE branch: pre-fill OldGen to within ~64 KiB of threshold,
     *    seed malloc slabs with swept OldGen address, then insert fresh keys with
     *    delta = 2^62 so add_evaluated_integers() triggers Major GC mid-insert. */
    for (int trial = 0; trial < 4; ++trial) {
        scrub_stack_16kb();
        mlf_gc_collect();
        for (size_t c = 0; c + 1u < warmup_chunks; ++c) {
            (void)mlf_constructor_new(205, 8192);
        }
        test25_seed_malloc_slabs(stale_old);
        MlfValue *tbl = mlf_new_int_table();
        g_roots[29] = tbl;
        uint64_t majors_before_small = mlf_gc_major_count();
        for (int k = 0; k < 8192; ++k) {
            MlfValue *old = mlf_add_int_table(g_roots[29], mk_small(k), g_roots[25]);
            require(rd_small(old) == 0, "SMALL_INT_TABLE 2^62 miss must return 0");
            if (mlf_gc_is_oldgen_active() && mlf_gc_major_count() > majors_before_small) break;
        }
        if (mlf_gc_is_oldgen_active()) {
            require(mlf_gc_major_count() > majors_before_small,
                    "SMALL_INT_TABLE mlf_add_int_table did not trigger Major GC mid-insert");
        }
        MlfValue *hit_old = mlf_add_int_table(g_roots[29], mk_small(0), mk_small(1));
        require(mlf_truth(mlf_eq_int(hit_old, g_roots[25])),
                "SMALL_INT_TABLE 2^62 hit must return previous 2^62");
        require(mlf_truth(mlf_eq_int(mlf_read_int_table(g_roots[29], mk_small(0)), g_roots[26])),
                "SMALL_INT_TABLE 2^62 hit must store 2^62+1");
        g_roots[29] = NULL;
    }

    /* 4. INT_TABLE branch: pre-build boxed INTEGER keys so mlf_add_int_table()
     *    is the sole OldGen allocator inside the loop, guaranteeing Major GC
     *    fires strictly inside mlf_add_int_table() on a freshly inserted slot. */
    MlfValue *wide_keys = mlf_st_new_array(mk_small(8192), g_roots[25]);
    g_roots[28] = wide_keys;
    for (int k = 1; k < 8192; ++k) {
        mlf_st_write_array(g_roots[28], mk_small(k), mlf_add_int(g_roots[25], mk_small(k)));
    }
    for (int trial = 0; trial < 4; ++trial) {
        scrub_stack_16kb();
        mlf_gc_collect();
        for (size_t c = 0; c + 1u < warmup_chunks; ++c) {
            (void)mlf_constructor_new(205, 8192);
        }
        test25_seed_malloc_slabs(stale_old);
        MlfValue *tbl = mlf_new_int_table();
        g_roots[29] = tbl;
        /* Promote to INT_TABLE before entering the Major GC window. */
        require(rd_small(mlf_add_int_table(g_roots[29], g_roots[25], g_roots[27])) == 0,
                "INT_TABLE promote miss must return 0");
        uint64_t majors_before_wide = mlf_gc_major_count();
        for (int k = 1; k < 8192; ++k) {
            MlfValue *wide_key = mlf_st_read_array(g_roots[28], mk_small(k));
            MlfValue *old = mlf_add_int_table(g_roots[29], wide_key, g_roots[27]);
            require(rd_small(old) == 0, "INT_TABLE -2^62 miss must return 0");
            if (mlf_gc_is_oldgen_active() && mlf_gc_major_count() > majors_before_wide) break;
        }
        if (mlf_gc_is_oldgen_active()) {
            require(mlf_gc_major_count() > majors_before_wide,
                    "INT_TABLE mlf_add_int_table did not trigger Major GC mid-insert");
        }
        MlfValue *hit_old = mlf_add_int_table(g_roots[29], g_roots[25], g_roots[25]);
        require(mlf_truth(mlf_eq_int(hit_old, g_roots[27])),
                "INT_TABLE -2^62-1 hit must return previous -2^62-1");
        require(rd_small(mlf_read_int_table(g_roots[29], g_roots[25])) == -1,
                "INT_TABLE (-2^62-1) + 2^62 hit must store -1");
        g_roots[29] = NULL;
    }

    g_roots[25] = g_roots[26] = g_roots[27] = g_roots[28] = g_roots[29] = NULL;
    scrub_stack_16kb();
    mlf_gc_collect();
}

static MlfValue *test26_id_fn(MlfEnv *env, MlfValue *arg) {
    (void)env;
    return arg;
}

static MlfValue *test26_pair_fn(MlfEnv *env, MlfValue *arg) {
    MlfValue *captured = mlf_env_get(env, 0);
    return mlf_constructor2(61, captured, arg);
}

static NOINLINE void test26_gc_fast_paths_wide_env_and_lazy_clear(void) {
    /* Exercise Plan A hot/cold old_trace_obj_hook split, 32B fast promotion
     * (CONSTRUCTOR_1/2/APPLICATION with both immediate-only skip and nursery
     * children), CONSTRUCTOR_WIDE (arity 3/5/17), inline & heap STRING,
     * CLOSURE/THUNK/APPLICATION/INDIRECT, cold Old-Gen tags (DOUBLE, BIG_INTEGER,
     * INT_ARRAY, BYTE_ARRAY, ST_ARRAY, INT_TABLE), and lazy start_bits clearing
     * across repeated Minor + Major GC cycles. */
    MlfValue *imm_c1 = mlf_constructor1(31, mk_small(101));
    MlfValue *imm_c2 = mlf_constructor2(32, mk_small(202), mlf_boolean(1));
    MlfValue *str_inline = mlf_string("fast-inline-str", 15);
    char big_buf[320];
    memset(big_buf, 'Z', sizeof(big_buf));
    MlfValue *str_heap = mlf_string(big_buf, sizeof(big_buf));

    /* Wide constructors (arity 3, 5, 17) containing nursery pointers + immediates. */
    MlfEnv *ew3 = mlf_env_new(3);
    mlf_env_set(ew3, 0, imm_c1);
    mlf_env_set(ew3, 1, imm_c2);
    mlf_env_set(ew3, 2, str_inline);
    MlfValue *w3 = mlf_constructor_fields(41, ew3);

    MlfEnv *ew5 = mlf_env_new(5);
    mlf_env_set(ew5, 0, w3);
    mlf_env_set(ew5, 1, str_heap);
    mlf_env_set(ew5, 2, mlf_double(3.14159265358979));
    mlf_env_set(ew5, 3, mlf_prim1(126, mlf_string("12345678901234567890123456789012345678901234567890", 50)));
    mlf_env_set(ew5, 4, mk_small(505));
    MlfValue *w5 = mlf_constructor_fields(42, ew5);

    MlfEnv *ew17 = mlf_env_new(17);
    for (size_t i = 0; i < 17; ++i) {
        mlf_env_set(ew17, i, (i & 1u) ? mlf_constructor1(33, mk_small((int64_t)i)) : mk_small((int64_t)(i * 10)));
    }
    MlfValue *w17 = mlf_constructor_fields(43, ew17);

    /* Compact + standalone env closures, thunks, applications, and cold containers. */
    MlfEnv *env1 = mlf_env_new(1);
    mlf_env_set(env1, 0, w5);
    MlfValue *cl = mlf_closure(test26_pair_fn, env1);
    MlfValue *app = mlf_application(mlf_closure(test26_id_fn, NULL), w17);
    MlfValue *th = mlf_thunk(test26_id_fn, env1);
    MlfValue *st_arr = mlf_st_new_array(mk_small(4), imm_c1);
    (void)mlf_st_write_array(st_arr, mk_small(1), w3);
    (void)mlf_st_write_array(st_arr, mk_small(2), app);
    (void)mlf_st_write_array(st_arr, mk_small(3), cl);
    MlfValue *tbl = mlf_new_int_table();
    (void)mlf_add_int_table(tbl, mk_small(7), mk_small(70));
    (void)mlf_add_int_table(tbl, mk_small(8), mk_small(80));

    MlfEnv *ebundle = mlf_env_new(6);
    mlf_env_set(ebundle, 0, w5);
    mlf_env_set(ebundle, 1, w17);
    mlf_env_set(ebundle, 2, cl);
    mlf_env_set(ebundle, 3, app);
    mlf_env_set(ebundle, 4, th);
    mlf_env_set(ebundle, 5, mlf_constructor2(45, st_arr, tbl));
    MlfValue *bundle = mlf_constructor_fields(44, ebundle);
    g_roots[30] = bundle;

    /* Force promotion across multiple Minor + Major GCs and block reuse cycles
     * (exercising lazy start_bits clearing and nursery_kept_blocks fast path). */
    for (int round = 0; round < 6; ++round) {
        MlfValue *chain = mk_small(round);
        for (int j = 0; j < 2048; ++j) {
            if (j & 1) chain = mlf_constructor1(51, chain);
            else chain = mlf_constructor2(52, mk_small(j), chain);
        }
        g_roots[31] = chain;
        mlf_nursery_collect_for_test();
        mlf_gc_collect();
        MlfValue *p = g_roots[31];
        for (int j = 2047; j >= 0; --j) {
            if (j & 1) {
                require(mlf_tag(p) == 51, "test26 promoted CONSTRUCTOR_1 tag mismatch");
                p = mlf_field(p, 0);
            } else {
                require(mlf_tag(p) == 52, "test26 promoted CONSTRUCTOR_2 tag mismatch");
                require(rd_small(mlf_field(p, 0)) == j, "test26 promoted CONSTRUCTOR_2 imm field mismatch");
                p = mlf_field(p, 1);
            }
        }
        require(rd_small(p) == round, "test26 promoted chain tail mismatch");
        g_roots[31] = NULL;
    }

    /* Validate every hot and cold graph edge survived all 6 Minor + Major GCs. */
    MlfValue *b = g_roots[30];
    require(mlf_tag(b) == 44, "test26 bundle tag");
    MlfValue *rw5 = mlf_field(b, 0);
    require(mlf_tag(rw5) == 42, "test26 w5 tag");
    MlfValue *rw3 = mlf_field(rw5, 0);
    require(mlf_tag(rw3) == 41, "test26 w3 tag");
    require(mlf_tag(mlf_field(rw3, 0)) == 31 && rd_small(mlf_field(mlf_field(rw3, 0), 0)) == 101,
            "test26 imm-skip CONSTRUCTOR_1 survived");
    require(mlf_tag(mlf_field(rw3, 1)) == 32 && rd_small(mlf_field(mlf_field(rw3, 1), 0)) == 202,
            "test26 imm-skip CONSTRUCTOR_2 survived");
    MlfValue *rstr = mlf_field(rw3, 2);
    require(rd_small(mlf_string_length(rstr)) == 15 &&
            rd_small(mlf_string_code_at(rstr, mk_small(0))) == (int64_t)'f' &&
            rd_small(mlf_string_code_at(rstr, mk_small(14))) == (int64_t)'r',
            "test26 inline STRING survived");
    require(rd_small(mlf_string_length(mlf_field(rw5, 1))) == 320, "test26 heap STRING survived");
    require(mlf_truth(mlf_prim2(123, mlf_field(rw5, 3),
            mlf_prim1(126, mlf_string("12345678901234567890123456789012345678901234567890", 50)))),
            "test26 real GMP BIG_INTEGER (tag 38) survived");
    require(rd_small(mlf_field(rw5, 4)) == 505, "test26 w5 imm slot survived");
    MlfValue *rw17 = mlf_field(b, 1);
    require(mlf_tag(rw17) == 43, "test26 w17 tag");
    for (size_t i = 0; i < 17; ++i) {
        MlfValue *f = mlf_field(rw17, i);
        if (i & 1u) {
            require(mlf_tag(f) == 33 && rd_small(mlf_field(f, 0)) == (int64_t)i, "test26 w17 boxed field");
        } else {
            require(rd_small(f) == (int64_t)(i * 10), "test26 w17 imm field");
        }
    }
    MlfValue *forced_app = mlf_force(mlf_field(b, 3));
    require(mlf_tag(forced_app) == 43, "test26 promoted APPLICATION forces to w17");
    MlfValue *pair_res = mlf_apply1(mlf_field(b, 2), mk_small(999));
    require(mlf_tag(pair_res) == 61 && mlf_tag(mlf_field(pair_res, 0)) == 42 &&
            rd_small(mlf_field(pair_res, 1)) == 999,
            "test26 promoted CLOSURE env survived");
    MlfValue *containers = mlf_field(b, 5);
    require(mlf_tag(mlf_st_read_array(mlf_field(containers, 0), mk_small(1))) == 41,
            "test26 ST_ARRAY cold trace survived");
    require(rd_small(mlf_read_int_table(mlf_field(containers, 1), mk_small(7))) == 70 &&
            rd_small(mlf_read_int_table(mlf_field(containers, 1), mk_small(8))) == 80,
            "test26 INT_TABLE cold trace survived");

    g_roots[30] = NULL;
    scrub_stack_16kb();
    mlf_gc_collect();
}

static MlfValue *test27_gc_thunk_fn(MlfEnv *env, MlfValue *ignored) {
    (void)ignored;
    MlfValue *s = mlf_env_get(env, 0);
    mlf_nursery_collect_for_test();
    mlf_gc_collect();
    return s;
}

static MlfValue *test27_make_gc_thunk(MlfValue *s) {
    MlfEnv *e = mlf_env_new(1);
    mlf_env_set(e, 0, s);
    return mlf_thunk(test27_gc_thunk_fn, e);
}

static const char *test27_bytes(MlfValue *text) {
    return (const char *)rd_ptr_at(untag_val(text), 16u);
}

static NOINLINE void test27_build_suffixes(MlfValue **views, const char *source, size_t n) {
    views[0] = mlf_string(source, n);
    views[1] = mlf_prim2(6, mlf_string("\xce\xbb", 2), views[0]);
    uint64_t major = mlf_gc_major_count();
    require(rd_small(mlf_string_length(views[1])) == (int64_t)n + 1, "test27 cache Unicode suffix");
    views[2] = mlf_prim2(6, mlf_string("ab", 2), views[1]);
    if (n == 300u || n == 315u || n == 16379u || n == 16384u) {
        int shared = test27_bytes(views[2]) + 2 == test27_bytes(views[1]);
        require(shared == (major == mlf_gc_major_count()), "test27 share unused prefix within a major epoch");
    }
    views[3] = mlf_prim2(6, mlf_string("!", 1), views[2]);
    if (n == 315u || n == 16379u)
        require(test27_bytes(views[3]) + 1 != test27_bytes(views[2]), "test27 exhausted prefix");
    /* Branch from the older view. Writing into its prefix would corrupt both descendants. */
    views[4] = mlf_prim2(6, mlf_string("d", 1), views[1]);
    views[5] = mlf_prim2(6, mlf_string("z", 1), test27_make_gc_thunk(views[4]));
    require(test27_bytes(views[5]) + 1 != test27_bytes(views[4]), "test27 major GC invalidates prefix");
    views[6] = mlf_prim2(6, views[2], views[3]);
}

static NOINLINE void test27_shared_suffixes(void) {
    /* Exercise inline, size-class and large page boundaries, including exact
     * prefix exhaustion. An embedded NUL must not truncate the shared tail. */
    static const size_t sizes[] = {254u, 255u, 300u, 315u, 316u, 16379u, 16380u, 16384u};
    static const char *const prefixes[] = {"", "\xce\xbb", "ab\xce\xbb", "!ab\xce\xbb", "d\xce\xbb", "zd\xce\xbb"};
    char source[16384];
    memset(source, 'q', sizeof source);
    source[10] = '\0';
    for (size_t i = 0; i < sizeof sizes / sizeof sizes[0]; ++i) {
        size_t n = sizes[i];
        MlfValue *views[7] = {NULL};
        MlfRoots frame;
        mlf_roots_enter(&frame, 7u, views);
        test27_build_suffixes(views, source, n);
        scrub_stack_16kb();
        mlf_gc_collect();
        for (size_t j = 0; j < 6u; ++j) {
            size_t k = strlen(prefixes[j]);
            require(rd_small(mlf_string_utf8_length(views[j])) == (int64_t)(n + k), "test27 suffix bytes");
            require(rd_small(mlf_string_length(views[j])) == (int64_t)(n + k - (j != 0)), "test27 suffix scalars");
            if (j) require(rd_small(mlf_string_code_at(views[j], mk_small((int64_t)k - 2))) == 0x03bb,
                           "test27 suffix index");
            const char *bytes = test27_bytes(views[j]);
            require(!memcmp(bytes, prefixes[j], k) && !memcmp(bytes + k, source, n) && !bytes[n + k],
                    "test27 immutable sibling suffix and terminator");
        }
        const char *both = test27_bytes(views[6]);
        require(!memcmp(both, test27_bytes(views[2]), n + 4u) &&
                !memcmp(both + n + 4u, test27_bytes(views[3]), n + 6u), "test27 overlapping sources");
        mlf_roots_leave(&frame);
    }
}

static MlfValue *test27_reentrant_concat_fn(MlfEnv *env, MlfValue *ignored) {
    (void)ignored;
    MlfValue *nil = mlf_constructor(2, 0);
    MlfValue *inner = mlf_constructor2(3, mlf_env_get(env, 0),
                      mlf_constructor2(3, mlf_env_get(env, 1), nil));
    return mlf_concat_string_list(inner);
}

static MlfValue *test27_reentrant_pack_fn(MlfEnv *env, MlfValue *ignored) {
    (void)ignored;
    MlfValue *nil = mlf_constructor(2, 0);
    MlfValue *inner = mlf_constructor2(3, mlf_env_get(env, 0),
                      mlf_constructor2(3, mlf_env_get(env, 1), nil));
    return mlf_pack_string_fields(inner);
}

static MlfValue *test27_reentrant_char_fn(MlfEnv *env, MlfValue *ignored) {
    (void)ignored;
    MlfValue *s = mlf_force(mlf_env_get(env, 0));
    return mlf_string_code_at(s, mk_small(0));
}

static MlfValue *test27_pack_tail2_fn(MlfEnv *env, MlfValue *ignored) {
    (void)ignored;
    MlfValue *s = mlf_force(mlf_env_get(env, 0));
    int64_t len = rd_small(mlf_string_length(s));
    return mlf_prim3(48, s, mk_small(len - 2), mk_small(2));
}

static MlfValue *test27_reentrant_concat_gc_fn(MlfEnv *env, MlfValue *ignored) {
    (void)ignored;
    MlfValue *nil = mlf_constructor(2, 0);
    MlfValue *inner = mlf_constructor2(3, mlf_env_get(env, 0),
                      mlf_constructor2(3, test27_make_gc_thunk(mlf_env_get(env, 1)), nil));
    return mlf_concat_string_list(inner);
}

#if !defined(_WIN32) && !defined(MLF_ALLOCATION_AUDIT)
static MlfValue *test27_null_head_thunk_fn(MlfEnv *env, MlfValue *ignored) {
    (void)env;
    (void)ignored;
    return mlf_constructor2(3, NULL, mlf_constructor(2, 0));
}

static void test27_expect_null_head_fail(int which, int lazy_cell) {
    int pfd[2];
    require(pipe(pfd) == 0, "test27 null-head pipe failed");
    fflush(stdout);
    fflush(stderr);
    pid_t pid = fork();
    require(pid >= 0, "test27 null-head fork failed");
    if (pid == 0) {
        close(pfd[0]);
        dup2(pfd[1], STDERR_FILENO);
        close(pfd[1]);
        MlfValue *nil = mlf_constructor(2, 0);
        MlfValue *bad = lazy_cell
            ? mlf_thunk(test27_null_head_thunk_fn, mlf_env_new(0))
            : mlf_constructor2(3, NULL, nil);
        if (which == 0) (void)mlf_concat_string_list(bad);
        else if (which == 1) (void)mlf_pack_string_fields(bad);
        else (void)mlf_prim1(96, bad);
        _exit(0);
    }
    close(pfd[1]);
    char errbuf[256];
    ssize_t n = read(pfd[0], errbuf, sizeof(errbuf) - 1u);
    close(pfd[0]);
    errbuf[n > 0 ? n : 0] = 0;
    int status = 0;
    require(waitpid(pid, &status, 0) == pid, "test27 null-head waitpid failed");
    require(WIFEXITED(status) && WEXITSTATUS(status) == 1 &&
            strstr(errbuf, "missing runtime value") != NULL,
            "test27 NULL-head CONS must fail with missing runtime value");
}
#endif

static NOINLINE void test27_string_fast_paths_swar_concat_pack_and_gc_fallback(void) {
    MlfValue *nil = mlf_constructor(2, 0);

    /* 1. SWAR string_indices at lengths 0..64 + non-ASCII at every byte offset 0..15. */
    for (size_t len = 0; len <= 64u; ++len) {
        char buf[65];
        memset(buf, 'a', len);
        MlfValue *s = mlf_string(buf, len);
        require(rd_small(mlf_string_length(s)) == (int64_t)len, "test27 SWAR ascii length");
        if (len > 0u) {
            require(rd_small(mlf_string_code_at(s, mk_small((int64_t)(len - 1u)))) == 'a', "test27 SWAR tail char");
        }
    }
    for (size_t pos = 0; pos < 16u; ++pos) {
        char buf[24];
        memset(buf, 'x', sizeof(buf));
        buf[pos] = (char)0xce;
        buf[pos + 1u] = (char)0xbb; /* U+03BB */
        MlfValue *s = mlf_string(buf, sizeof(buf));
        require(rd_small(mlf_string_length(s)) == 23, "test27 SWAR non-ascii length");
        require(rd_small(mlf_string_code_at(s, mk_small((int64_t)pos))) == 0x03bb, "test27 SWAR non-ascii scalar");
    }

    /* 2. mlf_concat_string_list: 0, 1, GC-mid-pass-1 fallback, >64 pieces fallback, ASCII propagation. */
    require(rd_small(mlf_string_length(mlf_concat_string_list(nil))) == 0, "test27 concat nil");
    MlfValue *s1 = mlf_string("hello", 5);
    require(mlf_concat_string_list(mlf_constructor2(3, s1, nil)) == s1, "test27 concat single");
    MlfValue *gc_list = mlf_constructor2(3, mlf_string("ab", 2),
                        mlf_constructor2(3, test27_make_gc_thunk(mlf_string("cd", 2)),
                        mlf_constructor2(3, mlf_string("ef", 2), nil)));
    MlfValue *cg = mlf_concat_string_list(gc_list);
    require(rd_small(mlf_string_length(cg)) == 6 &&
            rd_small(mlf_string_code_at(cg, mk_small(0))) == 'a' &&
            rd_small(mlf_string_code_at(cg, mk_small(3))) == 'd' &&
            rd_small(mlf_string_code_at(cg, mk_small(5))) == 'f',
            "test27 concat GC-mid-pass1 fallback");
    MlfValue *l70 = nil;
    for (int i = 0; i < 70; ++i) {
        char b[4] = { (char)('a' + (i % 26)), '0', '1', 0 };
        MlfValue *p = mlf_string(b, 3);
        (void)mlf_string_length(p);
        l70 = mlf_constructor2(3, p, l70);
    }
    MlfValue *c70 = mlf_concat_string_list(l70);
    require(rd_small(mlf_string_length(c70)) == 210, "test27 concat >64 pieces");

    /* 3. mlf_pack_string_fields: ASCII fast cache + UTF-8 + GC-mid-pass-1 fallback. */
    MlfValue *pack_gc = mlf_constructor2(3, mlf_string("abc", 3),
                        mlf_constructor2(3, test27_make_gc_thunk(mlf_string("\xce\xbb!", 3)),
                        mlf_constructor2(3, mlf_string("xyz", 3), nil)));
    MlfValue *packed = mlf_pack_string_fields(pack_gc);
    require(rd_small(mlf_string_length(packed)) == 14 &&
            rd_small(mlf_string_utf8_length(packed)) == 15,
            "test27 pack GC-mid-pass1 utf8");
    MlfValue *pack_ascii = mlf_constructor2(3, mlf_string("foo", 3),
                           mlf_constructor2(3, mlf_string("barbaz", 6), nil));
    MlfValue *pa = mlf_pack_string_fields(pack_ascii);
    require(rd_small(mlf_string_length(pa)) == 13 &&
            mlf_truth(mlf_prim2(12, pa, mlf_string("3:foo6:barbaz", 13))),
            "test27 pack ascii fast path");

    /* 4. TEXT_FROM_CHARS (prim 96): ASCII stack buf, 2/3/4-byte UTF-8, >512B heap growth. */
    MlfValue *u_chars = mlf_constructor2(3, mk_small('A'),
                        mlf_constructor2(3, mk_small(0x03bb),
                        mlf_constructor2(3, mk_small(0x4e2d),
                        mlf_constructor2(3, mk_small(0x1f600), nil))));
    MlfValue *u_str = mlf_prim1(96, u_chars);
    require(rd_small(mlf_string_length(u_str)) == 4 &&
            rd_small(mlf_string_utf8_length(u_str)) == 10 &&
            rd_small(mlf_string_code_at(u_str, mk_small(3))) == 0x1f600,
            "test27 text_from_chars utf8 1/2/3/4-byte");
    MlfValue *long_chars = nil;
    for (int i = 0; i < 600; ++i) {
        long_chars = mlf_constructor2(3, mk_small('a' + (i % 26)), long_chars);
    }
    MlfValue *long_str = mlf_prim1(96, long_chars);
    require(rd_small(mlf_string_length(long_str)) == 600, "test27 text_from_chars >512B growth");

    /* 5. compare_string (prim 50) & EQ_STRING (prim 12) & CONCAT_STRING (prim 6). */
    MlfValue *sa = mlf_string("alpha_beta", 10);
    MlfValue *sb = mlf_string("alpha_beta", 10);
    MlfValue *sc = mlf_string("beta_alpha", 10);
    MlfValue *sd = mlf_string("alpha", 5);
    require(rd_small(mlf_prim2(50, sa, sa)) == 0, "test27 compare_string ptr eq");
    require(rd_small(mlf_prim2(50, sa, sb)) == 0, "test27 compare_string val eq");
    require(rd_small(mlf_prim2(50, sa, sc)) == -1, "test27 compare_string first-byte lt");
    require(rd_small(mlf_prim2(50, sc, sa)) == 1, "test27 compare_string first-byte gt");
    require(rd_small(mlf_prim2(50, sa, sd)) == 1, "test27 compare_string prefix gt");
    require(rd_small(mlf_prim2(50, sd, sa)) == -1, "test27 compare_string prefix lt");
    require(mlf_truth(mlf_prim2(12, sa, sa)), "test27 eq_string ptr eq");
    require(mlf_truth(mlf_prim2(12, sa, sb)), "test27 eq_string val eq");
    require(!mlf_truth(mlf_prim2(12, sa, sc)), "test27 eq_string first-byte ne");
    require(!mlf_truth(mlf_prim2(12, sa, sd)), "test27 eq_string len ne");
    (void)mlf_string_length(sa);
    (void)mlf_string_length(sd);
    MlfValue *cat = mlf_prim2(6, sd, mlf_string("_beta", 5));
    require(mlf_truth(mlf_prim2(12, cat, sa)), "test27 concat_string ascii");

    test27_shared_suffixes();

    /* 6. Re-entrant off-stack scratch isolation (concat / pack / text_from_chars). */
    {
        MlfEnv *ec = mlf_env_new(2);
        mlf_env_set(ec, 0, mlf_string("in1", 3));
        mlf_env_set(ec, 1, mlf_string("in2", 3));
        MlfValue *outer_cat = mlf_constructor2(3, mlf_string("outA-", 5),
                              mlf_constructor2(3, mlf_thunk(test27_reentrant_concat_fn, ec),
                              mlf_constructor2(3, mlf_string("-outB", 5), nil)));
        MlfValue *rc = mlf_concat_string_list(outer_cat);
        require(mlf_truth(mlf_prim2(12, rc, mlf_string("outA-in1in2-outB", 16))),
                "test27 reentrant concat scratch isolation");
        MlfValue *after_rc = mlf_concat_string_list(
            mlf_constructor2(3, mlf_string("xy", 2), mlf_constructor2(3, mlf_string("zw", 2), nil)));
        require(mlf_truth(mlf_prim2(12, after_rc, mlf_string("xyzw", 4))),
                "test27 concat scratch released");

        /* Re-entrant concat combined with Minor+Major GC inside inner concat. */
        MlfEnv *ecg = mlf_env_new(2);
        mlf_env_set(ecg, 0, mlf_string("g1", 2));
        mlf_env_set(ecg, 1, mlf_string("g2", 2));
        MlfValue *outer_cat_gc = mlf_constructor2(3, mlf_string("pre:", 4),
                                 mlf_constructor2(3, mlf_thunk(test27_reentrant_concat_gc_fn, ecg),
                                 mlf_constructor2(3, mlf_string(":post", 5), nil)));
        MlfValue *rcg = mlf_concat_string_list(outer_cat_gc);
        require(mlf_truth(mlf_prim2(12, rcg, mlf_string("pre:g1g2:post", 13))),
                "test27 reentrant concat + GC fallback");

        MlfEnv *ep = mlf_env_new(2);
        mlf_env_set(ep, 0, mlf_string("p1", 2));
        mlf_env_set(ep, 1, mlf_string("p22", 3));
        MlfValue *outer_pack = mlf_constructor2(3, mlf_string("AA", 2),
                               mlf_constructor2(3, mlf_thunk(test27_reentrant_pack_fn, ep),
                               mlf_constructor2(3, mlf_string("BB", 2), nil)));
        MlfValue *rp = mlf_pack_string_fields(outer_pack);
        require(mlf_truth(mlf_prim2(12, rp, mlf_string("2:AA9:2:p13:p222:BB", 19))),
                "test27 reentrant pack scratch isolation");
        MlfValue *after_rp = mlf_pack_string_fields(
            mlf_constructor2(3, mlf_string("k", 1), mlf_constructor2(3, mlf_string("v", 1), nil)));
        require(mlf_truth(mlf_prim2(12, after_rp, mlf_string("1:k1:v", 6))),
                "test27 pack scratch released");

        MlfValue *inner_chars = mlf_application(mlf_primitive(96),
                                mlf_constructor2(3, mk_small('M'),
                                mlf_constructor2(3, mk_small('N'), nil)));
        MlfEnv *ech = mlf_env_new(1);
        mlf_env_set(ech, 0, inner_chars);
        MlfValue *outer_chars = mlf_constructor2(3, mk_small('A'),
                                mlf_constructor2(3, mlf_thunk(test27_reentrant_char_fn, ech),
                                mlf_constructor2(3, mk_small('Z'), nil)));
        MlfValue *rch = mlf_prim1(96, outer_chars);
        require(mlf_truth(mlf_prim2(12, rch, mlf_string("AMZ", 3))),
                "test27 reentrant text_from_chars scratch isolation");
        MlfValue *after_rch = mlf_prim1(96, mlf_constructor2(3, mk_small('o'),
                                            mlf_constructor2(3, mk_small('k'), nil)));
        require(mlf_truth(mlf_prim2(12, after_rch, mlf_string("ok", 2))),
                "test27 text_from_chars scratch released");
    }

    /* 7. Deep nested lazy recursion (concat1, concat2, pack, text_from_chars):
     *    guards against large C stack frames across lazy forcing chains. */
    {
#if defined(_WIN32)
        const size_t depth = 512u;
#else
        const size_t depth = 1536u;
#endif
        MlfValue *ok = mlf_string("ok", 2);
        MlfValue *empty = mlf_string("", 0);

        MlfValue *c1 = ok;
        MlfValue *p_concat = mlf_primitive(107);
        for (size_t i = 0; i < depth; ++i) {
            c1 = mlf_application(p_concat, mlf_constructor2(3, c1, nil));
        }
        require(mlf_truth(mlf_prim2(12, mlf_force(c1), ok)), "test27 deep nested concat1");

        MlfValue *c2 = ok;
        for (size_t i = 0; i < depth; ++i) {
            c2 = mlf_application(p_concat, mlf_constructor2(3, empty, mlf_constructor2(3, c2, nil)));
        }
        require(mlf_truth(mlf_prim2(12, mlf_force(c2), ok)), "test27 deep nested concat2");

        MlfValue *pk = ok;
        MlfValue *p_pack = mlf_primitive(135);
        for (size_t i = 0; i < depth; ++i) {
            MlfValue *app = mlf_application(p_pack, mlf_constructor2(3, pk, nil));
            if (i + 1u < depth) {
                MlfEnv *epk = mlf_env_new(1);
                mlf_env_set(epk, 0, app);
                pk = mlf_thunk(test27_pack_tail2_fn, epk);
            } else {
                pk = app;
            }
        }
        require(mlf_truth(mlf_prim2(12, mlf_force(pk), mlf_string("2:ok", 4))), "test27 deep nested pack");

        MlfValue *p_chars = mlf_primitive(96);
        MlfValue *ch = mlf_application(p_chars, mlf_constructor2(3, mk_small('Q'), nil));
        for (size_t i = 1; i < depth; ++i) {
            MlfEnv *ec = mlf_env_new(1);
            mlf_env_set(ec, 0, ch);
            ch = mlf_application(p_chars, mlf_constructor2(3, mlf_thunk(test27_reentrant_char_fn, ec), nil));
        }
        require(mlf_truth(mlf_prim2(12, mlf_force(ch), mlf_string("Q", 1))), "test27 deep nested text_from_chars");
    }

#if !defined(_WIN32) && !defined(MLF_ALLOCATION_AUDIT)
    /* 8. Malformed CONS cell with NULL head must fail with missing runtime value
     *    on both direct WHNF fast path and thunk slow path across all 3 entries. */
    for (int which = 0; which < 3; ++which) {
        test27_expect_null_head_fail(which, 0);
        test27_expect_null_head_fail(which, 1);
    }
#endif
}

/* --- Test 28: ABI v10 16B CONSTRUCTOR_PACKED(1) FWD_TAG & Old-Gen disp=8,
 * compact THUNK BUSY Minor+Major GC liveness (link_update preserves slots[0]),
 * INDIRECT aux==0 leak-free memoization, identity >= 2^24 guard, and
 * mlf_env_get pseudo-env VERIFY rejection --- */
static MlfValue *test28_busy_gc_thunk_cb(MlfEnv *env, MlfValue *ignored) {
    (void)ignored;
    /* Trigger both Minor GC and Major GC BEFORE reading slots[0..3]!
     * Any link_update() clobber of offset 16 or BUSY aux loss will trap here. */
    churn_nursery(60000);
    mlf_nursery_collect_for_test();
    mlf_gc_collect();
    int64_t sum = 0;
    for (size_t i = 0; i < 4; ++i) {
        MlfValue *c = compact_slot_get(env, i);
        require(mlf_tag(c) == (int64_t)(280 + i), "test28 BUSY compact slot tag corrupted across GC");
        sum += rd_small(mlf_field(c, 0));
    }
    return mk_small(sum);
}

static NOINLINE void test28_abi_v10_packed_ctor_16b_compact_busy_and_guards(void) {
    /* 1. 16B CONSTRUCTOR_PACKED(1) dense Nursery packing + FWD_TAG evacuation + Old-Gen 16B class-0 */
    MlfValue *head = mk_small(0);
    for (int i = 1; i <= 4096; ++i) {
        head = mlf_constructor1((int64_t)(1000 + (i & 15)), head);
    }
    /* Promote entire 4096-node 16B chain into Old-Gen 16B spans + Major GC */
    g_roots[29] = head;
    head = NULL;
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    mlf_gc_collect();
    mlf_gc_collect();
    /* Verify conservative disp=8 retention of promoted 16B node on stack across Major GC */
    MlfValue *volatile stack_16b = g_roots[29];
    g_roots[29] = NULL;
    scrub_stack_16kb();
    mlf_gc_collect();
    mlf_gc_collect();
    MlfValue *cur = stack_16b;
    for (int i = 4096; i >= 1; --i) {
        require(((uintptr_t)cur & 15u) == 8u, "test28 16B C1 Bit-3 tag");
        require(mlf_tag(cur) == (int64_t)(1000 + (i & 15)), "test28 16B C1 identity across Minor+Major GC");
        cur = mlf_field(cur, 0);
    }
    require(rd_small(cur) == 0, "test28 16B C1 tail");
    stack_16b = NULL;

    /* 2. Compact THUNK BUSY under Minor + Major GC (both Nursery-resident and Old-Gen-resident) */
    for (int promote_first = 0; promote_first < 2; ++promote_first) {
        MlfValue *th = mlf_thunk_new(test28_busy_gc_thunk_cb, 4);
        for (size_t i = 0; i < 4; ++i) {
            compact_slot_set(th, i, mlf_constructor1((int64_t)(280 + i), mk_small((int64_t)(10 * (i + 1)))));
        }
        g_roots[29] = th;
        th = NULL;
        if (promote_first) {
            scrub_stack_16kb();
            mlf_nursery_collect_for_test();
            mlf_gc_collect();
        }
        MlfValue *res = mlf_force(g_roots[29]);
        require(rd_small(res) == 100, "test28 compact BUSY thunk sum mismatch across GC");
        /* After memoization, header MUST be INDIRECT (tag=2) with aux == 0 (zero leak). */
        uint64_t w0 = 0;
        memcpy(&w0, g_roots[29], sizeof w0);
        require((uint8_t)w0 == 2u && (uint16_t)(w0 >> 16) == 0u && (w0 >> 32) == 0u,
                "test28 memoized compact thunk must atomically clear aux=0");
        require(rd_small(mlf_force(g_roots[29])) == 100, "test28 re-force memoized compact thunk");
        g_roots[29] = NULL;
    }

    /* 2b. Full 47-bit crateConstructorTags identity + arity 255 (PACKED) vs 256 (WIDE fallback) */
    {
        const int64_t max47 = (int64_t)((UINT64_C(1) << 47) - 1u);
        const int64_t env_trap47 = (int64_t)UINT64_C(0x454E56010000);
        const int64_t fwd_trap47 = (int64_t)UINT64_C(0x465744000000);
        MlfValue *c1_max = mlf_constructor1(max47, mk_small(4701));
        MlfValue *c2_trap = mlf_constructor2(env_trap47, c1_max, mk_small(4702));
        MlfEnv *e255 = mlf_env_new(255);
        MlfEnv *e256 = mlf_env_new(256);
        for (size_t i = 0; i < 255; ++i) mlf_env_set(e255, i, mk_small((int64_t)(1000 + i)));
        for (size_t i = 0; i < 256; ++i) mlf_env_set(e256, i, mk_small((int64_t)(2000 + i)));
        MlfValue *w255 = mlf_constructor_fields(fwd_trap47, e255);
        MlfValue *w256 = mlf_constructor_fields(max47, e256);
        /* Verify exact ABI layout before and after Minor + Major GC */
        uint64_t h255 = 0, h256 = 0;
        memcpy(&h255, untag_val(w255), sizeof h255);
        memcpy(&h256, untag_val(w256), sizeof h256);
        require((int64_t)h255 >= 0 && (uint8_t)h255 == 12u && (uint8_t)(h255 >> 8) == 255u &&
                (int64_t)(h255 >> 16) == fwd_trap47, "test28 arity=255 must be CONSTRUCTOR_PACKED");
        require((int64_t)h256 >= 0 && (uint8_t)h256 == 28u && (uint8_t)(h256 >> 8) == 0u &&
                (int64_t)(h256 >> 16) == max47, "test28 arity=256 must fall back to CONSTRUCTOR_WIDE");
        g_roots[29] = mlf_constructor2(env_trap47, c2_trap, mlf_constructor2(max47, w255, w256));
        c1_max = c2_trap = w255 = w256 = NULL;
        e255 = e256 = NULL;
        scrub_stack_16kb();
        churn_nursery(40000);
        mlf_nursery_collect_for_test();
        mlf_gc_collect();
        MlfValue *pair = g_roots[29];
        require(mlf_tag(pair) == env_trap47, "test28 outer 47-bit identity after GC");
        MlfValue *p0 = mlf_field(pair, 0);
        MlfValue *p1 = mlf_field(pair, 1);
        require(mlf_tag(p0) == env_trap47 && mlf_tag(mlf_field(p0, 0)) == max47 &&
                rd_small(mlf_field(mlf_field(p0, 0), 0)) == 4701 && rd_small(mlf_field(p0, 1)) == 4702,
                "test28 C1/C2 47-bit identity values after GC");
        MlfValue *r255 = mlf_field(p1, 0);
        MlfValue *r256 = mlf_field(p1, 1);
        require(mlf_tag(r255) == fwd_trap47 && mlf_tag(r256) == max47, "test28 255/256 identities after GC");
        require(rd_small(mlf_field(r255, 0)) == 1000 && rd_small(mlf_field(r255, 254)) == 1254,
                "test28 arity=255 fields after GC");
        require(rd_small(mlf_field(r256, 0)) == 2000 && rd_small(mlf_field(r256, 255)) == 2255,
                "test28 arity=256 fields after GC");
        g_roots[29] = NULL;
    }

#if !defined(_WIN32) && !defined(MLF_ALLOCATION_AUDIT)
    /* 3. identity >= 2^47 hard-fail guard (preserves bit 63 == 0 sentinel) */
    {
        int pfd[2];
        require(pipe(pfd) == 0, "test28 pipe failed");
        fflush(stdout);
        fflush(stderr);
        pid_t pid = fork();
        require(pid >= 0, "test28 fork failed");
        if (pid == 0) {
            close(pfd[0]);
            (void)dup2(pfd[1], STDERR_FILENO);
            close(pfd[1]);
            (void)mlf_constructor1((int64_t)(UINT64_C(1) << 47), mk_small(1));
            _exit(0);
        }
        close(pfd[1]);
        char buf[256];
        ssize_t n = read(pfd[0], buf, sizeof buf - 1);
        close(pfd[0]);
        buf[n > 0 ? n : 0] = '\0';
        int status = 0;
        require(waitpid(pid, &status, 0) == pid, "test28 waitpid failed");
        require(WIFEXITED(status) && WEXITSTATUS(status) != 0 &&
                strstr(buf, "invalid constructor descriptor") != NULL,
                "test28 identity >= 2^47 must fail cleanly");
    }
    /* 4. Under MLF_GC_VERIFY >= 1, mlf_env_get on compact pseudo-env (base + 8) must abort! */
    if (getenv("MLF_GC_VERIFY") && atoi(getenv("MLF_GC_VERIFY")) >= 1) {
        int pfd[2];
        require(pipe(pfd) == 0, "test28 verify pipe failed");
        fflush(stdout);
        fflush(stderr);
        pid_t pid = fork();
        require(pid >= 0, "test28 verify fork failed");
        if (pid == 0) {
            close(pfd[0]);
            (void)dup2(pfd[1], STDERR_FILENO);
            close(pfd[1]);
            MlfValue *cl = mlf_closure_new(v9_compact_closure_cb, 2);
            MlfEnv *pseudo = (MlfEnv *)cl; /* base + 8 points to code ptr, NOT ENV_STANDALONE_TAG */
            (void)mlf_env_get(pseudo, 0);
            _exit(0);
        }
        close(pfd[1]);
        char buf[256];
        ssize_t n = read(pfd[0], buf, sizeof buf - 1);
        close(pfd[0]);
        buf[n > 0 ? n : 0] = '\0';
        int status = 0;
        require(waitpid(pid, &status, 0) == pid, "test28 verify waitpid failed");
        require((WIFSIGNALED(status) || (WIFEXITED(status) && WEXITSTATUS(status) != 0)) &&
                strstr(buf, "non-standalone MlfEnv") != NULL,
                "test28 mlf_env_get on compact pseudo-env must fail/abort under VERIFY>=1");
    }
    /* 5. Explicit > 65535 inline capture limit on mlf_thunk_new / mlf_closure_new. */
    {
        int pfd[2];
        require(pipe(pfd) == 0, "test28 cap-limit pipe failed");
        fflush(stdout);
        fflush(stderr);
        pid_t pid = fork();
        require(pid >= 0, "test28 cap-limit fork failed");
        if (pid == 0) {
            close(pfd[0]);
            (void)dup2(pfd[1], STDERR_FILENO);
            close(pfd[1]);
            (void)mlf_thunk_new(v9_compact_closure_cb, 65536u);
            _exit(0);
        }
        close(pfd[1]);
        char buf[256];
        ssize_t n = read(pfd[0], buf, sizeof buf - 1);
        close(pfd[0]);
        buf[n > 0 ? n : 0] = '\0';
        int status = 0;
        require(waitpid(pid, &status, 0) == pid, "test28 cap-limit waitpid failed");
        require(WIFEXITED(status) && WEXITSTATUS(status) != 0 &&
                strstr(buf, "environment too large") != NULL,
                "test28 mlf_thunk_new(65536) must fail cleanly");
    }
#endif
}

/* Leave only an interior or one-past address on the conservative stack.
 * A large environment spans many 16-byte granules. Its children may
 * start in the very next granule or share the same allocation block. */
static NOINLINE uintptr_t build_interior_env(size_t offset) {
    MlfEnv *env = mlf_env_new(53);
    mlf_env_set(env, 0, mlf_constructor1(140, mk_small(81)));
    mlf_env_set(env, 52, mlf_constructor1(141, mk_small(82)));
    return (uintptr_t)env + offset;
}

static NOINLINE void check_interior_env(uintptr_t address, size_t offset) {
    MlfEnv *env = (MlfEnv *)(address - offset);
    require(rd_small(mlf_field(mlf_env_get(env, 0), 0)) == 81, "first interior-root child");
    require(rd_small(mlf_field(mlf_env_get(env, 52), 0)) == 82, "last interior-root child");
}

static NOINLINE void test_interior_pin(void) {
    if (!mlf_nursery_span) return;
    const size_t offsets[] = { 0u, 8u, 15u, 16u, 179u, 416u, 424u, 431u, 432u };
    for (size_t i = 0; i < sizeof(offsets)/sizeof(offsets[0]); ++i) {
        volatile uintptr_t address = build_interior_env(offsets[i]);
        scrub_stack_16kb();
        mlf_nursery_collect_for_test();
        churn_nursery(10000);
        mlf_gc_collect();
        check_interior_env(address, offsets[i]);
    }
}

/* Root fanout exceeds the initial worklist capacity. Each promoted pair
 * contributes more work and shares a child with other batches. */
enum { FANOUT = 6145 };
static MlfValue *fanout_roots[FANOUT];

static NOINLINE void setup_fanout(void) {
    MlfValue *shared = mlf_constructor1(171, mk_small(23));
    for (size_t i = 0; i < FANOUT; ++i)
        fanout_roots[i] = mlf_constructor2(172, shared, mlf_constructor1(173, mk_small((int64_t)i)));
}

static NOINLINE void test_slot_fanout(void) {
    mlf_register_roots(fanout_roots, fanout_roots + FANOUT);
    setup_fanout();
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    mlf_gc_collect();
    MlfValue *shared = mlf_field(fanout_roots[0], 0);
    require(rd_small(mlf_field(shared, 0)) == 23, "shared fanout leaf");
    for (size_t i = 0; i < FANOUT; ++i) {
        require(mlf_field(fanout_roots[i], 0) == shared, "fanout sharing across batches");
        MlfValue *leaf = mlf_field(fanout_roots[i], 1);
        require(rd_small(mlf_field(leaf, 0)) == (int64_t)i, "fanout leaf payload");
        fanout_roots[i] = NULL;
    }
}

static inline int is_nursery_addr(const void *p) {
    return mlf_nursery_span != 0 &&
           ((uintptr_t)p - mlf_nursery_base) < mlf_nursery_span;
}

static inline uint64_t rd_u64_at(const void *base, size_t offset) {
    uint64_t w = 0;
    memcpy(&w, (const char *)base + offset, sizeof w);
    return w;
}

static MlfValue *pr_r1_dummy_cb(MlfEnv *env, MlfValue *arg) {
    (void)env;
    return arg;
}

static MlfValue *pr_r1_busy_cb(MlfEnv *env, MlfValue *ignored) {
    (void)ignored;
    mlf_nursery_collect_for_test();
    mlf_gc_collect();
    MlfValue *s0 = compact_slot_get(env, 0);
    MlfValue *s1 = compact_slot_get(env, 1);
    require(rd_small(mlf_field(s0, 0)) == 501, "BUSY compact capture 0");
    require(rd_small(mlf_field(s1, 0)) == 502, "BUSY compact capture 1");
    return mk_small(503);
}

static NOINLINE void build_c4_c6_roots(void) {
    MlfValue *c4 = mlf_constructor_new(210, 4);
    MlfValue *c6 = mlf_constructor_new(211, 6);
    void *r4 = untag_val(c4);
    void *r6 = untag_val(c6);
    for (size_t i = 0; i < 4; ++i) wr_ptr_at(r4, 8u + i * 8u, mk_small((int64_t)(400 + i)));
    for (size_t i = 0; i < 6; ++i) wr_ptr_at(r6, 8u + i * 8u, mk_small((int64_t)(600 + i)));
    g_roots[0] = c4;
    g_roots[1] = c6;
}

static NOINLINE void build_all_shapes_roots(void) {
    /* Packed arity 1..8 */
    g_roots[0] = mlf_constructor1(221, mk_small(1));
    g_roots[1] = mlf_constructor2(222, mk_small(2), mk_small(3));
    for (size_t ar = 3; ar <= 8; ++ar) {
        MlfValue *c = mlf_constructor_new(220 + (int64_t)ar, ar);
        void *rc = untag_val(c);
        for (size_t j = 0; j < ar; ++j) wr_ptr_at(rc, 8u + j * 8u, mk_small((int64_t)(ar * 10 + j)));
        g_roots[ar - 1] = c;
    }
    /* Compact THUNK & CLOSURE aux 1..5 */
    for (size_t ax = 1; ax <= 5; ++ax) {
        MlfValue *th = mlf_thunk_new(pr_r1_dummy_cb, ax);
        MlfValue *cl = mlf_closure_new(pr_r1_dummy_cb, ax);
        for (size_t j = 0; j < ax; ++j) {
            compact_slot_set(th, j, mk_small((int64_t)(1000 + ax * 10 + j)));
            compact_slot_set(untag_val(cl), j, mk_small((int64_t)(2000 + ax * 10 + j)));
        }
        g_roots[7 + ax] = th;  /* g_roots[8..12] */
        g_roots[12 + ax] = cl; /* g_roots[13..17] */
    }
    g_roots[18] = mlf_application(mlf_closure(pr_r1_dummy_cb, NULL), mk_small(77));
    /* Compact THUNK that transitions to BUSY (+8 pred + 2 inline captures) across Minor+Major GC */
    MlfValue *busy_th = mlf_thunk_new(pr_r1_busy_cb, 2);
    compact_slot_set(busy_th, 0, mlf_constructor1(229, mk_small(501)));
    compact_slot_set(busy_th, 1, mlf_constructor1(230, mk_small(502)));
    g_roots[19] = busy_th;
}

static NOINLINE void build_partial_pin_pair(uintptr_t *out_pin_a) {
    for (int attempt = 0; attempt < 16; ++attempt) {
        MlfValue *a = mlf_constructor1(230, mk_small(11));
        char *blk_a = mlf_nursery_fast.block_start;
        char *lim_a = mlf_nursery_fast.limit;
        if (!blk_a) {
            *out_pin_a = (uintptr_t)a;
            g_roots[20] = mlf_constructor1(231, mk_small(22));
            return;
        }
        if ((uintptr_t)untag_val(a) < (uintptr_t)blk_a ||
            (uintptr_t)untag_val(a) >= (uintptr_t)lim_a) {
            continue;
        }
        if ((uintptr_t)lim_a - (uintptr_t)mlf_nursery_fast.cursor < 16u) {
            continue;
        }
        MlfValue *b = mlf_constructor1(231, mk_small(22));
        if (mlf_nursery_fast.block_start == blk_a &&
            (uintptr_t)untag_val(b) >= (uintptr_t)blk_a &&
            (uintptr_t)untag_val(b) < (uintptr_t)lim_a) {
            *out_pin_a = (uintptr_t)a;
            g_roots[20] = b;
            return;
        }
    }
    require(0, "failed to place A and B in same nursery block");
}

static NOINLINE void build_indirect_edge_cases(MlfValue *old_def, MlfValue *old_whnf) {
    MlfValue *h_imm = mlf_hole(); mlf_fill(h_imm, mk_small(88));
    MlfValue *h_whnf = mlf_hole(); mlf_fill(h_whnf, old_whnf);
    MlfValue *h_def = mlf_hole(); mlf_fill(h_def, old_def);
    MlfValue *nur_target = mlf_constructor1(240, mk_small(33));
    MlfValue *h_nur = mlf_hole(); mlf_fill(h_nur, nur_target);
    MlfValue *h_self = mlf_hole(); mlf_fill(h_self, h_self);
    /* 64-hop chain */
    MlfValue *chain = mk_small(64);
    for (int i = 0; i < 64; ++i) {
        MlfValue *h = mlf_hole();
        mlf_fill(h, chain);
        chain = h;
    }
    g_roots[21] = h_imm;
    g_roots[22] = h_whnf;
    g_roots[23] = h_def;
    g_roots[24] = h_nur;
    g_roots[25] = h_self;
    g_roots[26] = chain;
}

static NOINLINE void test29_pr_r1_promo_stats_cli(void) {
    for (int i = 0; i < 32; ++i) g_roots[i] = NULL;
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    mlf_gc_collect();
    require(mlf_nursery_span != 0, "promo-stats requires nursery enabled");
    build_c4_c6_roots();
    scrub_stack_16kb();
    size_t old_before = mlf_gc_total_alloc_bytes();
    mlf_nursery_collect_for_test();
    size_t old_delta = mlf_gc_total_alloc_bytes() - old_before;
    require(old_delta == 112u, "C4+C6 old slot bytes must equal 112");
    old_before = mlf_gc_total_alloc_bytes();
    mlf_nursery_collect_for_test();
    require(mlf_gc_total_alloc_bytes() - old_before == 0u, "repeat GC must add 0 old bytes");
    printf("old_delta=%zu\n", old_delta);
}

static NOINLINE void test29_pr_r1_multiclass_promo_pin_indirect_and_d13(void) {
    for (int i = 0; i < 32; ++i) g_roots[i] = NULL;
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    mlf_gc_collect();

    /* 1. Exact C4 + C6 accounting: 112 B slot (logical 96 B verified via promo-stats + MLF_GC_STATS=1). */
    if (mlf_nursery_span != 0) {
        build_c4_c6_roots();
        scrub_stack_16kb();
        size_t old_before = mlf_gc_total_alloc_bytes();
        mlf_nursery_collect_for_test();
        size_t old_delta = mlf_gc_total_alloc_bytes() - old_before;
        require(old_delta == 112u, "C4+C6 old slot bytes must equal 112");
        /* Duplicate FWD / already-promoted objects add 0 bytes! */
        old_before = mlf_gc_total_alloc_bytes();
        mlf_nursery_collect_for_test();
        require(mlf_gc_total_alloc_bytes() - old_before == 0u, "repeat GC must add 0 old bytes");
        /* Check D13 trailing 8B zeros on promoted C4 (+40) and C6 (+56). */
        require(rd_u64_at(untag_val(g_roots[0]), 40u) == 0u, "C4 tail zero at +40");
        require(rd_u64_at(untag_val(g_roots[1]), 56u) == 0u, "C6 tail zero at +56");
    }

    /* 2. All shapes (packed 1..8, compact THUNK/CLOSURE 1..5, APPLICATION, BUSY) + D13 tail zeros. */
    for (int i = 0; i < 32; ++i) g_roots[i] = NULL;
    build_all_shapes_roots();
    scrub_stack_16kb();
    size_t slots_before = mlf_gc_total_alloc_bytes();
    uint64_t logical_before = mlf_nursery_promoted_bytes_for_test();
    mlf_nursery_collect_for_test();
    if (mlf_nursery_span != 0) {
        /* Packed 1..8, two sets of captures 1..5, an application with a
         * closure and a two-capture thunk with two unary constructors. */
        const size_t logical = 352u + 2u * 200u + 48u + 64u;
        const size_t slots = 384u + 2u * 224u + 64u + 64u;
        require(mlf_nursery_promoted_bytes_for_test() - logical_before == logical,
                "all promotion classes count logical bytes without padding");
        require(mlf_gc_total_alloc_bytes() - slots_before == slots,
                "all promotion classes charge rounded old slots");
    }
    mlf_gc_collect();
    require(rd_small(mlf_field(g_roots[0], 0)) == 1, "packed1");
    require(rd_small(mlf_field(g_roots[1], 1)) == 3, "packed2");
    if (mlf_nursery_span != 0) {
        require(rd_u64_at(untag_val(g_roots[1]), 24u) == 0u, "packed2 tail +24");
        require(rd_u64_at(untag_val(g_roots[3]), 40u) == 0u, "packed4 tail +40");
        require(rd_u64_at(untag_val(g_roots[5]), 56u) == 0u, "packed6 tail +56");
        require(rd_u64_at(untag_val(g_roots[8]), 24u) == 0u, "thunk aux1 tail +24");
        require(rd_u64_at(untag_val(g_roots[10]), 40u) == 0u, "thunk aux3 tail +40");
        require(rd_u64_at(untag_val(g_roots[13]), 24u) == 0u, "closure aux1 tail +24");
        require(rd_u64_at(untag_val(g_roots[15]), 40u) == 0u, "closure aux3 tail +40");
        require(rd_u64_at(untag_val(g_roots[18]), 24u) == 0u, "application tail +24");
    }
    for (size_t ar = 3; ar <= 8; ++ar) {
        require(rd_small(mlf_field(g_roots[ar - 1], ar - 1)) == (int64_t)(ar * 10 + ar - 1), "packed arity tail");
    }
    for (size_t ax = 1; ax <= 5; ++ax) {
        MlfEnv *th_env = (MlfEnv *)((char *)untag_val(g_roots[7 + ax]) + 8u);
        MlfEnv *cl_env = (MlfEnv *)((char *)untag_val(g_roots[12 + ax]) + 8u);
        require(rd_small(compact_slot_get(th_env, ax - 1)) == (int64_t)(1000 + ax * 10 + ax - 1), "compact thunk slot");
        require(rd_small(compact_slot_get(cl_env, ax - 1)) == (int64_t)(2000 + ax * 10 + ax - 1), "compact closure slot");
    }
    require(rd_small(mlf_force(g_roots[19])) == 503, "BUSY force with Minor+Major GC");

    /* 3. INV-6: Partial pin in BLOCK_PINNED (A pinned on stack stays; B unpinned in same block moves!). */
    if (mlf_nursery_span != 0) {
        for (int i = 0; i < 32; ++i) g_roots[i] = NULL;
        volatile uintptr_t pin_a = 0;
        build_partial_pin_pair((uintptr_t *)&pin_a);
        require(is_nursery_addr(g_roots[20]), "B starts in nursery");
        scrub_stack_16kb();
        mlf_nursery_collect_for_test();
        require(is_nursery_addr((MlfValue *)pin_a), "pinned A stays in nursery");
        require(!is_nursery_addr(g_roots[20]), "unpinned B in BLOCK_PINNED block MUST evacuate");
        require(rd_small(mlf_field(g_roots[20], 0)) == 22, "B payload after evacuate");
        require(rd_small(mlf_field((MlfValue *)pin_a, 0)) == 11, "pinned A stays valid");
        pin_a = 0;
        /* Major GC with nursery roots in same 2 MiB region (INV-7: old_trace_obj_hook must NOT use parent_chunk). */
        mlf_gc_collect();
        require(rd_small(mlf_field(g_roots[20], 0)) == 22, "B survives major GC");
    }

    /* 4. INV-6: 1-hop INDIRECT edge cases + 0B old-gen charge for non-nursery fold. */
    for (int i = 0; i < 32; ++i) g_roots[i] = NULL;
    g_roots[27] = mlf_thunk(pr_r1_dummy_cb, NULL);
    g_roots[28] = mlf_string("old-ind-whnf", 12);
    scrub_stack_16kb();
    mlf_nursery_collect_for_test(); /* ensure old_def and old_whnf are promoted into old gen */
    MlfValue *old_def = g_roots[27];
    MlfValue *old_whnf = g_roots[28];
    build_indirect_edge_cases(old_def, old_whnf);
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    if (mlf_nursery_span != 0) {
        require(rd_small(g_roots[21]) == 88, "INDIRECT immediate");
        require(g_roots[22] == old_whnf, "INDIRECT old WHNF folded");
        require(g_roots[23] == old_def, "INDIRECT old deferred folded");
    } else {
        require(rd_small(mlf_force(g_roots[21])) == 88, "INDIRECT immediate (no nursery)");
        require(mlf_force(g_roots[22]) == old_whnf, "INDIRECT old WHNF (no nursery)");
        require(g_roots[23] != NULL, "INDIRECT old deferred (no nursery)");
    }
    require(rd_small(mlf_field(g_roots[24], 0)) == 33, "INDIRECT nursery movable");
    require(g_roots[25] != NULL, "INDIRECT self loop");
    require(rd_small(mlf_force(g_roots[26])) == 64, "INDIRECT 64-hop chain");

    for (int i = 0; i < 32; ++i) g_roots[i] = NULL;
    mlf_gc_collect();
}

#define RBP_HIDE_KEY ((uintptr_t)UINT64_C(0x5A5A5A5A5A5A5A5A))
static inline uintptr_t hide_rbp_ptr(const void *p) { return (uintptr_t)p ^ RBP_HIDE_KEY; }
static inline uintptr_t unhide_rbp_ptr(uintptr_t h) { return h ^ RBP_HIDE_KEY; }

#if defined(__x86_64__) && !defined(_WIN32) && !defined(__ILP32__) && \
    (defined(__GNUC__) || defined(__clang__))
extern uintptr_t mlf_test_nursery_call_with_only_rbp(uintptr_t hidden_ptr, void (*fn)(void));

#if defined(__APPLE__)
__asm__(
    ".text\n"
    ".globl _mlf_test_nursery_call_with_only_rbp\n"
    ".private_extern _mlf_test_nursery_call_with_only_rbp\n"
    "_mlf_test_nursery_call_with_only_rbp:\n"
    "  .cfi_startproc\n"
    "  pushq %rbp\n"
    "  .cfi_def_cfa_offset 16\n"
    "  .cfi_offset %rbp, -16\n"
    "  movabsq $0x5A5A5A5A5A5A5A5A, %rax\n"
    "  xorq %rdi, %rax\n"
    "  movq %rax, %rbp\n"
    "  movq %rsi, %rax\n"
    "  xorl %edi, %edi\n"
    "  xorl %esi, %esi\n"
    "  callq *%rax\n"
    "  movabsq $0x5A5A5A5A5A5A5A5A, %rdx\n"
    "  movq %rbp, %rax\n"
    "  xorq %rdx, %rax\n"
    "  popq %rbp\n"
    "  .cfi_restore %rbp\n"
    "  .cfi_def_cfa_offset 8\n"
    "  retq\n"
    "  .cfi_endproc\n"
);
#else
__asm__(
    ".pushsection .text,\"ax\",@progbits\n"
    ".globl mlf_test_nursery_call_with_only_rbp\n"
    ".hidden mlf_test_nursery_call_with_only_rbp\n"
    ".type mlf_test_nursery_call_with_only_rbp, @function\n"
    "mlf_test_nursery_call_with_only_rbp:\n"
    "  .cfi_startproc\n"
    "  pushq %rbp\n"
    "  .cfi_def_cfa_offset 16\n"
    "  .cfi_offset %rbp, -16\n"
    "  movabsq $0x5A5A5A5A5A5A5A5A, %rax\n"
    "  xorq %rdi, %rax\n"
    "  movq %rax, %rbp\n"
    "  movq %rsi, %rax\n"
    "  xorl %edi, %edi\n"
    "  xorl %esi, %esi\n"
    "  callq *%rax\n"
    "  movabsq $0x5A5A5A5A5A5A5A5A, %rdx\n"
    "  movq %rbp, %rax\n"
    "  xorq %rdx, %rax\n"
    "  popq %rbp\n"
    "  .cfi_restore %rbp\n"
    "  .cfi_def_cfa_offset 8\n"
    "  retq\n"
    "  .cfi_endproc\n"
    ".size mlf_test_nursery_call_with_only_rbp, .-mlf_test_nursery_call_with_only_rbp\n"
    ".popsection\n"
);
#endif
#endif

static NOINLINE uintptr_t build_rbp_nursery_pair_hidden(void) {
    MlfValue *c = mlf_constructor1(202, mk_small(888));
    MlfValue *p = mlf_constructor2(201, mk_small(777), c);
    require(is_nursery_addr(p), "test30 pair starts in nursery");
    require(is_nursery_addr(c), "test30 pair child starts in nursery");
    return hide_rbp_ptr(p);
}

static NOINLINE void verify_rbp_nursery_pair_alive(uintptr_t h_pair, int expect_child_promoted) {
    MlfValue *pair = (MlfValue *)unhide_rbp_ptr(h_pair);
    require(is_nursery_addr(pair), "test30 pair stayed pinned in nursery");
    require(mlf_tag(pair) == 201, "test30 nursery pair tag");
    require(rd_small(mlf_field(pair, 0)) == 777, "test30 nursery pair field 0");
    MlfValue *child = mlf_field(pair, 1);
    if (expect_child_promoted) {
        require(!is_nursery_addr(child), "test30 unpinned child promoted to oldgen");
    }
    require(mlf_tag(child) == 202 && rd_small(mlf_field(child, 0)) == 888, "test30 nursery pair child");
}

#if defined(__x86_64__) && !defined(_WIN32) && !defined(__ILP32__) && \
    (defined(__GNUC__) || defined(__clang__))
static NOINLINE uintptr_t build_rbp_nursery_env_interior_hidden(void) {
    MlfEnv *env = mlf_env_new(8);
    MlfValue *s0 = mlf_constructor1(205, mk_small(111));
    MlfValue *s7 = mlf_constructor1(206, mk_small(222));
    mlf_env_set(env, 0, s0);
    mlf_env_set(env, 7, s7);
    require(is_nursery_addr(env), "test30 env starts in nursery");
    require(is_nursery_addr(s0), "test30 env slot 0 starts in nursery");
    require(is_nursery_addr(s7), "test30 env slot 7 starts in nursery");
    return hide_rbp_ptr((const char *)env + 16u);
}

static NOINLINE void verify_rbp_nursery_env_alive(uintptr_t h_env) {
    MlfEnv *env = (MlfEnv *)(unhide_rbp_ptr(h_env) - 16u);
    require(is_nursery_addr(env), "test30 env stayed pinned in nursery");
    MlfValue *s0 = mlf_env_get(env, 0);
    MlfValue *s7 = mlf_env_get(env, 7);
    require(!is_nursery_addr(s0), "test30 nursery env slot 0 promoted to oldgen");
    require(!is_nursery_addr(s7), "test30 nursery env slot 7 promoted to oldgen");
    require(rd_small(mlf_field(s0, 0)) == 111, "test30 nursery env slot 0");
    require(rd_small(mlf_field(s7, 0)) == 222, "test30 nursery env slot 7");
}
#endif

static NOINLINE uintptr_t build_rbp_nursery_root_for_neg_ctrl_hidden(void) {
    MlfValue *p = mlf_constructor2(207, mk_small(333), mk_small(444));
    require(is_nursery_addr(p), "test30 neg-ctrl root starts in nursery");
    g_roots[0] = p;
    return hide_rbp_ptr(p);
}

static NOINLINE void verify_rbp_root_pinned_in_nursery(uintptr_t h_orig) {
    require(is_nursery_addr(g_roots[0]), "test30 neg-ctrl root pinned in nursery");
    require((uintptr_t)g_roots[0] == unhide_rbp_ptr(h_orig), "test30 neg-ctrl root unmoved");
    require(mlf_tag(g_roots[0]) == 207 && rd_small(mlf_field(g_roots[0], 0)) == 333 &&
            rd_small(mlf_field(g_roots[0], 1)) == 444, "test30 neg-ctrl root payload (pinned)");
}

static NOINLINE void verify_rbp_root_evacuated_to_oldgen(uintptr_t h_orig) {
    require(!is_nursery_addr(g_roots[0]), "test30 neg-ctrl root evacuated out of nursery");
    require((uintptr_t)g_roots[0] != unhide_rbp_ptr(h_orig), "test30 neg-ctrl root relocated");
    require(mlf_tag(g_roots[0]) == 207 && rd_small(mlf_field(g_roots[0], 0)) == 333 &&
            rd_small(mlf_field(g_roots[0], 1)) == 444, "test30 neg-ctrl root payload (evacuated)");
}

#if defined(__x86_64__) && !defined(_WIN32) && !defined(__ILP32__) && \
    (defined(__GNUC__) || defined(__clang__))
static NOINLINE void alloc_rbp_old_graph_into_root0(void) {
    MlfValue *child = mlf_constructor1(204, mk_small(999));
    MlfValue *str = mlf_string("rbp-major-survives", 18);
    g_roots[0] = mlf_constructor2(203, child, str);
    if (mlf_nursery_span != 0) {
        require(is_nursery_addr(g_roots[0]), "test30 old-graph root starts in nursery");
        require(is_nursery_addr(child), "test30 old-graph child starts in nursery");
        require(is_nursery_addr(str), "test30 old-graph string starts in nursery");
    }
}

static NOINLINE uintptr_t build_rbp_promoted_old_graph_hidden(void) {
    alloc_rbp_old_graph_into_root0();
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    require(!is_nursery_addr(g_roots[0]), "test30 old-graph root promoted to oldgen");
    require(!is_nursery_addr(mlf_field(g_roots[0], 0)), "test30 old-graph child promoted to oldgen");
    require(!is_nursery_addr(mlf_field(g_roots[0], 1)), "test30 old-graph string promoted to oldgen");
    uintptr_t h = hide_rbp_ptr(g_roots[0]);
    g_roots[0] = NULL;
    return h;
}

static NOINLINE void verify_rbp_old_graph_alive(uintptr_t h_old) {
    MlfValue *root = (MlfValue *)unhide_rbp_ptr(h_old);
    g_roots[0] = root;
    require(!is_nursery_addr(root), "test30 old root stays in oldgen");
    require(mlf_tag(root) == 203, "test30 old root tag");
    MlfValue *child = mlf_field(root, 0);
    require(!is_nursery_addr(child) && mlf_tag(child) == 204 && rd_small(mlf_field(child, 0)) == 999,
            "test30 old child");
    require(mlf_truth(mlf_prim2(12, mlf_field(root, 1), mlf_string("rbp-major-survives", 18))),
            "test30 old string survived major GC via RBP");
    g_roots[0] = NULL;
}
#endif

static NOINLINE void test30_x86_64_unmangled_rbp_minor_and_major_gc(void) {
    for (int i = 0; i < 32; ++i) g_roots[i] = NULL;

    /* Part A: Distinguishable minor-GC controlled injection + negative control (all platforms). */
    if (mlf_nursery_span != 0) {
        mlf_nursery_collect_for_test();
        churn_nursery(16);
        uintptr_t h_ctrl = build_rbp_nursery_root_for_neg_ctrl_hidden();
        scrub_stack_16kb();
        mlf_nursery_collect_with_masked_rbp_for_test(h_ctrl, RBP_HIDE_KEY);
        verify_rbp_root_pinned_in_nursery(h_ctrl);
        scrub_stack_16kb();
        mlf_nursery_collect_with_masked_rbp_for_test(0u, 0u);
        verify_rbp_root_evacuated_to_oldgen(h_ctrl);
        g_roots[0] = NULL;

        mlf_nursery_collect_for_test();
        churn_nursery(16);
        uintptr_t h_solo = build_rbp_nursery_pair_hidden();
        scrub_stack_16kb();
        mlf_nursery_collect_with_masked_rbp_for_test(h_solo, RBP_HIDE_KEY);
        verify_rbp_nursery_pair_alive(h_solo, 1);
        scrub_stack_16kb();
        mlf_nursery_collect_with_masked_rbp_for_test(h_solo, RBP_HIDE_KEY);
        verify_rbp_nursery_pair_alive(h_solo, 1);
    }

#if defined(__x86_64__) && !defined(_WIN32) && !defined(__ILP32__) && \
    (defined(__GNUC__) || defined(__clang__))
    /* Part B: Real x86_64 trampoline integration (returns re-masked %rbp; verify in separate frame). */
    if (mlf_nursery_span != 0) {
        mlf_nursery_collect_for_test();
        churn_nursery(16);
        uintptr_t h_pair = build_rbp_nursery_pair_hidden();
        scrub_stack_16kb();
        uintptr_t got1 = mlf_test_nursery_call_with_only_rbp(h_pair, mlf_nursery_collect_for_test);
        require(got1 == h_pair, "test30 nursery pair RBP pin address round 1");
        verify_rbp_nursery_pair_alive(got1, 1);
        scrub_stack_16kb();
        uintptr_t got2 = mlf_test_nursery_call_with_only_rbp(h_pair, mlf_nursery_collect_for_test);
        require(got2 == h_pair, "test30 nursery pair RBP pin address round 2");
        verify_rbp_nursery_pair_alive(got2, 1);

        mlf_nursery_collect_for_test();
        churn_nursery(16);
        uintptr_t h_env = build_rbp_nursery_env_interior_hidden();
        scrub_stack_16kb();
        uintptr_t got_env = mlf_test_nursery_call_with_only_rbp(h_env, mlf_nursery_collect_for_test);
        require(got_env == h_env, "test30 nursery env interior RBP pin address");
        verify_rbp_nursery_env_alive(got_env);
    }

    mlf_gc_collect();
    churn_nursery(64);
    uintptr_t h_old = build_rbp_promoted_old_graph_hidden();
    scrub_stack_16kb();
    uintptr_t got_old1 = mlf_test_nursery_call_with_only_rbp(h_old, mlf_gc_collect);
    require(got_old1 == h_old, "test30 old root RBP address round 1");
    verify_rbp_old_graph_alive(got_old1);
    scrub_stack_16kb();
    uintptr_t got_old2 = mlf_test_nursery_call_with_only_rbp(h_old, mlf_gc_collect);
    require(got_old2 == h_old, "test30 old root RBP address round 2");
    verify_rbp_old_graph_alive(got_old2);
#endif

    for (int i = 0; i < 32; ++i) g_roots[i] = NULL;
    mlf_gc_collect();
}

/* --- Test 31: Lever R1 1-hop Nursery WHNF INDIRECT matrix (P0-3 / P1-2 / P1-3) --- */
static NOINLINE void build_r1_ind_shared_k4(int visit_h_first,
                                            MlfEnv *owner_a, MlfEnv *owner_b) {
    MlfValue *h = mlf_hole();
    MlfValue *k4 = mlf_constructor_new(260, 4);
    void *rk = untag_val(k4);
    wr_ptr_at(rk, 8u, h);
    wr_ptr_at(rk, 16u, mk_small(101));
    wr_ptr_at(rk, 24u, mk_small(102));
    wr_ptr_at(rk, 32u, mk_small(103));
    mlf_fill(h, k4);
    if (mlf_nursery_span != 0) {
        require(is_nursery_addr(h) && is_nursery_addr(k4), "shared K4 graph must start in nursery");
    }
    mlf_env_set(owner_a, 0, h);
    mlf_env_set(owner_b, 0, h);
    if (visit_h_first) {
        g_roots[0] = h;
        g_roots[1] = k4;
    } else {
        g_roots[0] = k4;
        g_roots[1] = h;
    }
}

/* Build a single ownerless h -> target graph in Nursery so tests can force
 * strictly h-first (only g_roots[0]=h, zero direct root to target!) OR
 * strictly K-first (g_roots[0]=h, g_roots[1]=target -> LIFO worklist pops
 * target first so h hits FWD_TAG). */
static NOINLINE void build_r1_ind_single_shape(int shape, int k_first) {
    MlfValue *h = mlf_hole();
    MlfValue *k = NULL;
    switch (shape) {
    case 1: /* Packed 1: h -> K1(h) */
        k = mlf_constructor1(261, h);
        break;
    case 2: /* Packed 2: h -> K2(h, 22) */
        k = mlf_constructor2(262, h, mk_small(22));
        break;
    case 3: /* Packed 3: h -> K3(h, 31, 32) */
        k = mlf_constructor_new(263, 3);
        wr_ptr_at(untag_val(k), 8u, h);
        wr_ptr_at(untag_val(k), 16u, mk_small(31));
        wr_ptr_at(untag_val(k), 24u, mk_small(32));
        break;
    case 4: /* Packed 4: h -> K4(h, 101, 102, 103) */
        k = mlf_constructor_new(260, 4);
        wr_ptr_at(untag_val(k), 8u, h);
        wr_ptr_at(untag_val(k), 16u, mk_small(101));
        wr_ptr_at(untag_val(k), 24u, mk_small(102));
        wr_ptr_at(untag_val(k), 32u, mk_small(103));
        break;
    case 5: /* Packed 5 (slow path): h -> K5(h, 51..54) */
        k = mlf_constructor_new(265, 5);
        wr_ptr_at(untag_val(k), 8u, h);
        for (size_t j = 1; j < 5; ++j) wr_ptr_at(untag_val(k), 8u + j * 8u, mk_small((int64_t)(50 + j)));
        break;
    case 6: /* Inline string: h -> STRING */
        k = mlf_string("r1-ind-inline-str", 17);
        break;
    case 7: /* Closure aux=0 with single-capture env=h (self-cycle through closure.env) */
        k = mlf_closure(pr_r1_dummy_cb, (MlfEnv *)h);
        break;
    default:
        require(0, "unknown shape in build_r1_ind_single_shape");
        break;
    }
    mlf_fill(h, k);
    if (mlf_nursery_span != 0) {
        require(is_nursery_addr(h) && is_nursery_addr(k), "ownerless shape must start in nursery");
    }
    g_roots[0] = h;
    g_roots[1] = k_first ? k : NULL;
}

static NOINLINE void build_r1_ind_multi_cycle_deferred(void) {
    /* 2-hop chain: h_a -> h_b -> k2b */
    MlfValue *k2b = mlf_constructor1(266, mk_small(66));
    MlfValue *hb = mlf_hole(); mlf_fill(hb, k2b);
    MlfValue *ha = mlf_hole(); mlf_fill(ha, hb);
    /* 2-cycle: c1 -> c2 -> c1 */
    MlfValue *c1 = mlf_hole();
    MlfValue *c2 = mlf_hole();
    mlf_fill(c1, c2);
    mlf_fill(c2, c1);
    /* Deferred target: hd -> THUNK */
    MlfValue *th = mlf_thunk(pr_r1_dummy_cb, NULL);
    MlfValue *hd = mlf_hole(); mlf_fill(hd, th);

    if (mlf_nursery_span != 0) {
        require(is_nursery_addr(ha) && is_nursery_addr(hb) && is_nursery_addr(k2b) &&
                is_nursery_addr(c1) && is_nursery_addr(c2) &&
                is_nursery_addr(hd) && is_nursery_addr(th),
                "multi/cycle/deferred shapes must start in nursery");
    }
    g_roots[12] = ha; g_roots[13] = hb;
    g_roots[14] = c1; g_roots[15] = c2;
    g_roots[16] = hd; g_roots[17] = th;
}

static NOINLINE void build_r1_ind_partial_pin(volatile uintptr_t *out_pin_k,
                                              MlfEnv *owner1, MlfEnv *owner2) {
    /* Pin K on stack while h (in a different granule) points to K; two Old-Gen
     * owners point to h via write barriers. */
    MlfValue *k = mlf_constructor1(267, mk_small(777));
    MlfValue *h = mlf_hole();
    mlf_fill(h, k);
    mlf_env_set(owner1, 0, h);
    mlf_env_set(owner2, 0, h);
    *out_pin_k = (uintptr_t)k;
    g_roots[20] = h;
}

static NOINLINE void build_r1_ind_unpinned_sibling_in_pinned_block(volatile uintptr_t *out_pin_anchor) {
    /* Place pin_anchor, a 32B separator, k_sib, and h_sib -> k_sib ALL inside the
     * exact same Nursery block; stack-pin ONLY pin_anchor so block becomes BLOCK_PINNED
     * while k_sib's granule stays UNPINNED (exercising cst==BLOCK_PINNED && !nursery_stays). */
    mlf_nursery_collect_for_test();
    MlfValue *anchor = mlf_constructor1(268, mk_small(888));
    char *blk = mlf_nursery_fast.block_start;
    require(blk != NULL, "fresh block for unpinned-sibling test");
    (void)mlf_constructor2(268, mk_small(0), mk_small(0)); /* separator against one-past pin */
    MlfValue *h_sib = mlf_hole();
    MlfValue *k_sib = mlf_constructor2(269, h_sib, mk_small(889));
    mlf_fill(h_sib, k_sib);
    size_t B = 0u;
    mlf_nursery_geometry_for_test(&B, NULL, NULL, NULL);
    uintptr_t mask = ~(uintptr_t)(B - 1u);
    require(((uintptr_t)untag_val(anchor) & mask) == (uintptr_t)blk &&
            ((uintptr_t)untag_val(h_sib) & mask) == (uintptr_t)blk &&
            ((uintptr_t)untag_val(k_sib) & mask) == (uintptr_t)blk,
            "anchor, h_sib, and k_sib must share one nursery block");
    *out_pin_anchor = (uintptr_t)anchor;
    g_roots[20] = h_sib; /* strictly h-first, no direct stack ref to h_sib or k_sib */
}

#if !defined(_WIN32) && !defined(MLF_ALLOCATION_AUDIT) && !NURSERY_TEST_HAS_ASAN
static NOINLINE uintptr_t r1_build_single_pinned_corrupt_indirect(int whnf_tag, uintptr_t mask) {
    /* Build ONE single INDIRECT h (no g_roots reference) pointing into reclaimed
     * PROT_NONE BLOCK_FREE block 120 (+8 or +0), returning masked address so the
     * caller pins h deterministically via mlf_nursery_collect_with_masked_rbp_for_test
     * and reaches h->as.indirect strictly via kept-block trace_value_slot(). */
    for (int i = 0; i < 32; ++i) g_roots[i] = NULL;
    MlfValue *h = mlf_hole();
    mlf_fill(h, (MlfValue *)(mlf_nursery_base + 120u * 8192u + (whnf_tag ? 8u : 0u)));
    return ((uintptr_t)h) ^ mask;
}

static NOINLINE void r1_build_corrupt_indirect_roots(int mode) {
    /* Spread 16 corrupt INDIRECT objects across 16 distinct 8 KiB blocks so an
     * accidental conservative stack-word pin from dyld/libc above main() cannot
     * suppress evacuation of every candidate. */
    for (int i = 0; i < 16; ++i) {
        MlfValue *h = mlf_hole();
        char *blk = mlf_nursery_fast.block_start;
        if (mode == 0) {
            /* 1-node WHNF self-alias: cur == raw + 8 */
            mlf_fill(h, (MlfValue *)((char *)untag_val(h) + 8u));
            g_roots[i] = h;
        } else if (mode == 1) {
            /* WHNF-tagged dangling pointer into reclaimed PROT_NONE BLOCK_FREE (block 120) */
            mlf_fill(h, (MlfValue *)(mlf_nursery_base + 120u * 8192u + 8u));
            g_roots[i] = h;
        } else if (mode == 2) {
            /* Non-WHNF dangling pointer into reclaimed PROT_NONE BLOCK_FREE (block 120) */
            mlf_fill(h, (MlfValue *)(mlf_nursery_base + 120u * 8192u));
            g_roots[i] = h;
        } else if (mode == 3) {
            /* Direct corrupt 2-node WHNF-tagged cycle: a->raw(b)+8 <-> b->raw(a)+8 */
            MlfValue *b = mlf_hole();
            mlf_fill(h, (MlfValue *)((char *)untag_val(b) + 8u));
            mlf_fill(b, (MlfValue *)((char *)untag_val(h) + 8u));
            g_roots[i] = h;
        } else if (mode == 7) {
            /* Direct Old-Gen FRESH_OLD_ENV (>4KiB) with corrupt slot into PROT_NONE BLOCK_FREE */
            MlfEnv *bad_env = mlf_env_new(540);
            wr_ptr_at(bad_env, 8u + 123u * 8u, (MlfValue *)(mlf_nursery_base + 120u * 8192u + 8u));
            g_roots[i] = mlf_closure(pr_r1_dummy_cb, bad_env);
        } else {
            /* Slow-path 2-hop entry into corrupt 2-node WHNF-tagged cycle: h0 -> a -> raw(b)+8 */
            MlfValue *a = mlf_hole();
            MlfValue *b = mlf_hole();
            mlf_fill(h, a);
            mlf_fill(a, (MlfValue *)((char *)untag_val(b) + 8u));
            mlf_fill(b, (MlfValue *)((char *)untag_val(a) + 8u));
            g_roots[i] = h;
        }
        while (mlf_nursery_fast.block_start == blk) {
            (void)mlf_constructor2(269, mk_small(0), mk_small(0));
        }
    }
}

static void r1_corrupt_indirect_abort_child(int mode) {
    unsetenv("MLF_NURSERY");
    unsetenv("MLF_NURSERY_DISABLE");
    unsetenv("GC_MAXIMUM_HEAP_SIZE");
    unsetenv("GC_INITIAL_HEAP_SIZE");
    unsetenv("MLF_OLD_GC_CAP_MB");
    setenv("MLF_NURSERY_MB", "1", 1);
    setenv("MLF_NURSERY_BLOCK_KB", "8", 1);
    setenv("MLF_GC_VERIFY", "2", 1);
    unsetenv("MLF_GC_STATS");
    unsetenv("GC_PRINT_STATS");
    mlf_register_roots(&g_roots[0], &g_roots[32]);
    if (mode == 5 || mode == 6) {
        uintptr_t masked_h = r1_build_single_pinned_corrupt_indirect(mode == 5, k_r1_ptr_mask);
        scrub_stack_16kb();
        mlf_nursery_collect_with_masked_rbp_for_test(masked_h, k_r1_ptr_mask);
        _exit(0);
    }
    r1_build_corrupt_indirect_roots(mode);
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    _exit(0);
}
#endif

static NOINLINE void build_r1_ind_owners_in_roots(void) {
    MlfEnv *oa = mlf_env_new(1);
    MlfEnv *ob = mlf_env_new(1);
    g_roots[28] = mlf_closure(pr_r1_dummy_cb, oa);
    g_roots[29] = mlf_closure(pr_r1_dummy_cb, ob);
}

static NOINLINE void test31_lever_r1_indirect_one_hop_and_identities(void) {
    for (int i = 0; i < 32; ++i) g_roots[i] = NULL;
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    mlf_gc_collect();

    /* 1. Independent ownerless h-first vs K-first tests for EVERY shape (1/2/3/4/5/string/closure):
     *    - h-first has ONLY g_roots[0]=h (zero direct root to K -> strictly exercises
     *      evacuate_nursery_indirect_whnf and verifies all child fields are traced!).
     *    - K-first has g_roots[0]=h, g_roots[1]=K (LIFO worklist pops K first -> h hits FWD_TAG).
     *    All identity, payload, D13 tail-zero, and exact promo-byte checks run BEFORE Major GC! */
    static const size_t shape_expected_bytes[8] = {0u, 16u, 32u, 32u, 48u, 48u, 32u, 32u};
    for (int k_first = 0; k_first < 2; ++k_first) {
        for (int shape = 1; shape <= 7; ++shape) {
            for (int i = 0; i < 32; ++i) g_roots[i] = NULL;
            scrub_stack_16kb();
            mlf_nursery_collect_for_test();
            build_r1_ind_single_shape(shape, k_first);
            scrub_stack_16kb();
            size_t old_before = mlf_gc_total_alloc_bytes();
            mlf_nursery_collect_for_test();
            size_t old_delta = mlf_gc_total_alloc_bytes() - old_before;

            MlfValue *r = g_roots[0];
            if (mlf_nursery_span != 0) {
                require(!is_nursery_addr(r), "ownerless shape must evacuate out of nursery");
                if (k_first) {
                    require(r == g_roots[1], "K-first h and K must fold to identical canonical ptr");
                }
                if (shape == 6) {
                    /* Inline 17B string promotes exact 64B (32B STRING header + 32B SPAN_RAW buffer) */
                    require(old_delta == 64u,
                            "h->inline string must promote exact 64B (32B header + 32B RAW) once and h 0B");
                } else {
                    require(old_delta == shape_expected_bytes[shape],
                            "ownerless h->K must promote target exact bytes once and h 0B");
                }
                switch (shape) {
                case 1:
                    require(mlf_tag(r) == 261 && mlf_field(r, 0) == r, "K1 back-edge identity");
                    break;
                case 2:
                    require(mlf_tag(r) == 262 && mlf_field(r, 0) == r &&
                            rd_small(mlf_field(r, 1)) == 22 &&
                            rd_u64_at(untag_val(r), 24u) == 0u, "K2 back-edge + payload + D13");
                    break;
                case 3:
                    require(mlf_tag(r) == 263 && mlf_field(r, 0) == r &&
                            rd_small(mlf_field(r, 1)) == 31 && rd_small(mlf_field(r, 2)) == 32,
                            "K3 back-edge + payload");
                    break;
                case 4:
                    require(mlf_tag(r) == 260 && mlf_field(r, 0) == r &&
                            rd_small(mlf_field(r, 1)) == 101 && rd_small(mlf_field(r, 2)) == 102 &&
                            rd_small(mlf_field(r, 3)) == 103 &&
                            rd_u64_at(untag_val(r), 40u) == 0u, "K4 back-edge + payload + D13");
                    break;
                case 5:
                    require(mlf_tag(r) == 265 && mlf_field(r, 0) == r &&
                            rd_small(mlf_field(r, 1)) == 51 && rd_small(mlf_field(r, 2)) == 52 &&
                            rd_small(mlf_field(r, 3)) == 53 && rd_small(mlf_field(r, 4)) == 54,
                            "K5 back-edge + all 4 payloads");
                    break;
                case 6:
                    require(mlf_truth(mlf_prim2(12, r, mlf_string("r1-ind-inline-str", 17))),
                            "inline string value intact before Major GC");
                    break;
                case 7:
                    require(rd_ptr_at(untag_val(r), 16u) == (void *)r,
                            "closure(env=h) back-edge identity before Major GC");
                    break;
                }
            }
            mlf_gc_collect();
            if (shape == 6) {
                require(mlf_truth(mlf_prim2(12, g_roots[0], mlf_string("r1-ind-inline-str", 17))),
                        "inline string survives Major GC");
            } else if (shape == 7) {
                if (mlf_nursery_span != 0) {
                    require(rd_ptr_at(untag_val(g_roots[0]), 16u) == (void *)g_roots[0],
                            "closure(env=h) survives Major GC");
                }
            } else if (mlf_nursery_span != 0) {
                require(mlf_field(g_roots[0], 0) == g_roots[0], "shape back-edge survives Major GC");
            }
        }
    }

    /* 2. Shared h -> K4(h, 101, 102, 103) with two Old-Gen owners + exact 48B promo delta. */
    for (int order = 0; order < 2; ++order) {
        for (int i = 0; i < 32; ++i) g_roots[i] = NULL;
        build_r1_ind_owners_in_roots();
        scrub_stack_16kb();
        mlf_nursery_collect_for_test(); /* promote ownerA and ownerB to Old-Gen first */
        MlfEnv *oa = (MlfEnv *)rd_ptr_at(untag_val(g_roots[28]), 16u);
        MlfEnv *ob = (MlfEnv *)rd_ptr_at(untag_val(g_roots[29]), 16u);
        require(!is_nursery_addr(oa) && !is_nursery_addr(ob),
                "ownerA and ownerB must live in Old-Gen");

        build_r1_ind_shared_k4(order == 0, oa, ob);
        scrub_stack_16kb();
        size_t old_before = mlf_gc_total_alloc_bytes();
        mlf_nursery_collect_for_test();
        size_t old_delta = mlf_gc_total_alloc_bytes() - old_before;
        if (mlf_nursery_span != 0) {
            require(old_delta == 48u, "shared h->K4(h,...) must promote K4 once (48B) and h 0B");
            require(g_roots[0] == g_roots[1], "h and K4 must fold to identical canonical pointer");
            require(mlf_field(g_roots[0], 0) == g_roots[0], "K4 back-edge must equal canonical K4");
            require(mlf_env_get(oa, 0) == g_roots[0], "ownerA slot must fold to canonical K4");
            require(mlf_env_get(ob, 0) == g_roots[0], "ownerB slot must fold to canonical K4");
            require(rd_u64_at(untag_val(g_roots[0]), 40u) == 0u, "K4 D13 tail zero at +40");
        }
        require(mlf_tag(g_roots[0]) == 260 && rd_small(mlf_field(g_roots[0], 1)) == 101 &&
                rd_small(mlf_field(g_roots[0], 2)) == 102 && rd_small(mlf_field(g_roots[0], 3)) == 103,
                "K4 payload intact after 1-hop INDIRECT fold");
        mlf_gc_collect();
        if (mlf_nursery_span != 0) {
            require(mlf_field(g_roots[0], 0) == g_roots[0] && mlf_env_get(oa, 0) == g_roots[0],
                    "K4 identity survives Major GC");
        } else {
            require(mlf_force(mlf_field(g_roots[0], 0)) == mlf_force(g_roots[0]) &&
                    mlf_force(mlf_env_get(oa, 0)) == mlf_force(g_roots[0]),
                    "K4 force-identity survives Major GC (no nursery)");
        }
    }

    /* 3. Multi-hop (ha->hb->K), 2-cycle (c1<->c2), and deferred target (hd->THUNK) with exact identity checks. */
    for (int i = 0; i < 32; ++i) g_roots[i] = NULL;
    build_r1_ind_multi_cycle_deferred();
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    if (mlf_nursery_span != 0) {
        require(!is_nursery_addr(g_roots[12]) && g_roots[12] == g_roots[13] &&
                rd_small(mlf_field(g_roots[12], 0)) == 66, "2-hop ha->hb->K identity");
        require(!is_nursery_addr(g_roots[14]) && g_roots[14] == g_roots[15] &&
                (((uintptr_t)g_roots[14] & 8u) == 0u) &&
                (uint8_t)rd_u64_at(untag_val(g_roots[14]), 0u) == 2u &&
                rd_ptr_at(untag_val(g_roots[14]), 8u) == (void *)g_roots[14],
                "2-cycle c1<->c2 collapses to canonical non-WHNF INDIRECT self-loop");
        require(!is_nursery_addr(g_roots[16]) && g_roots[16] == g_roots[17] &&
                (((uintptr_t)g_roots[16] & 8u) == 0u) &&
                (uint8_t)rd_u64_at(untag_val(g_roots[16]), 0u) == 3u,
                "hd->THUNK folds to exact promoted non-WHNF THUNK");
    }
    mlf_gc_collect();
    if (mlf_nursery_span != 0) {
        require(g_roots[12] == g_roots[13] && rd_small(mlf_field(g_roots[12], 0)) == 66, "2-hop survives Major");
        require(g_roots[14] == g_roots[15] &&
                (uint8_t)rd_u64_at(untag_val(g_roots[14]), 0u) == 2u &&
                rd_ptr_at(untag_val(g_roots[14]), 8u) == (void *)g_roots[14], "2-cycle self-loop survives Major");
        require(g_roots[16] == g_roots[17] && (uint8_t)rd_u64_at(untag_val(g_roots[16]), 0u) == 3u,
                "deferred target survives Major");
    }

    /* 4. Unpinned sibling in the SAME BLOCK_PINNED block (cst == BLOCK_PINNED && !nursery_stays). */
    if (mlf_nursery_span != 0) {
        for (int i = 0; i < 32; ++i) g_roots[i] = NULL;
        volatile uintptr_t pin_anchor = 0u;
        build_r1_ind_unpinned_sibling_in_pinned_block(&pin_anchor);
        scrub_stack_16kb();
        size_t old_before = mlf_gc_total_alloc_bytes();
        mlf_nursery_collect_for_test();
        size_t old_delta = mlf_gc_total_alloc_bytes() - old_before;
        require(is_nursery_addr((MlfValue *)pin_anchor), "anchor stays pinned in BLOCK_PINNED");
        require(rd_small(mlf_field((MlfValue *)pin_anchor, 0)) == 888, "pinned anchor payload intact");
        require(!is_nursery_addr(g_roots[20]) && old_delta == 32u &&
                mlf_tag(g_roots[20]) == 269 && mlf_field(g_roots[20], 0) == g_roots[20] &&
                rd_small(mlf_field(g_roots[20], 1)) == 889 &&
                rd_u64_at(untag_val(g_roots[20]), 24u) == 0u,
                "unpinned sibling in BLOCK_PINNED must fold via 1-hop WHNF path (exact 32B)");
        pin_anchor = 0u;
        mlf_gc_collect();
        require(mlf_field(g_roots[20], 0) == g_roots[20] && rd_small(mlf_field(g_roots[20], 1)) == 889,
                "evacuated unpinned sibling survives Major GC");
    }

    /* 5. Partial pin + two Old-Gen owners + next-GC unpin evacuation. */
    if (mlf_nursery_span != 0) {
        for (int i = 0; i < 32; ++i) g_roots[i] = NULL;
        build_r1_ind_owners_in_roots();
        scrub_stack_16kb();
        mlf_nursery_collect_for_test();
        MlfEnv *o1 = (MlfEnv *)rd_ptr_at(untag_val(g_roots[28]), 16u);
        MlfEnv *o2 = (MlfEnv *)rd_ptr_at(untag_val(g_roots[29]), 16u);
        require(!is_nursery_addr(o1) && !is_nursery_addr(o2),
                "o1 and o2 must live in Old-Gen");

        volatile uintptr_t pin_k = 0;
        build_r1_ind_partial_pin(&pin_k, o1, o2);
        scrub_stack_16kb();
        mlf_nursery_collect_for_test();
        /* Round 1: K is pinned in nursery; h folded to K; BOTH o1 & o2 retained in remset_next! */
        require(is_nursery_addr((MlfValue *)pin_k), "K stays pinned in round 1");
        require(mlf_env_get(o1, 0) == (MlfValue *)pin_k && mlf_env_get(o2, 0) == (MlfValue *)pin_k &&
                g_roots[20] == (MlfValue *)pin_k,
                "o1, o2, root20 all point to pinned K after round 1");
        /* Round 2: unpin K -> K evacuates to Old-Gen and BOTH o1 & o2 update! */
        pin_k = 0;
        g_roots[20] = NULL;
        scrub_stack_16kb();
        mlf_nursery_collect_for_test();
        MlfValue *p1 = mlf_env_get(o1, 0);
        MlfValue *p2 = mlf_env_get(o2, 0);
        require(!is_nursery_addr(p1) && p1 == p2,
                "unpinned K evacuated and both owners updated to same Old-Gen address");
        require(mlf_tag(p1) == 267 && rd_small(mlf_field(p1, 0)) == 777, "evacuated K payload");
        mlf_gc_collect();
        require(mlf_env_get(o1, 0) == p1 && rd_small(mlf_field(p1, 0)) == 777, "survives Major GC");
    }

    for (int i = 0; i < 32; ++i) g_roots[i] = NULL;
    mlf_gc_collect();
}

/* --- Test 32: Lever R1 Real Packed Hook (same/cross/Large + both Nursery entries + overflow) --- */
static NOINLINE void build_r1_real_packed_same_in_root0(void) {
    /* 1. Same-chunk packed chain (64 nodes); return so stack unwinds before Minor GC. */
    MlfValue *same = mk_small(0);
    for (int i = 1; i <= 64; ++i) {
        same = mlf_constructor2(270, mk_small(i), same);
    }
    g_roots[0] = same;
}

static NOINLINE void build_r1_packed_cand_in_root1(int idx) {
    MlfValue *c = mlf_constructor_new(271, 200u);
    wr_ptr_at(untag_val(c), 8u, mk_small(8000 + idx));
    g_roots[1] = c;
}

static NOINLINE void build_r1_real_packed_fan_in_root0(void) {
    /* 2. Force >2.5 MiB filler into Old-Gen to reach a different 2 MiB chunk B,
     *    then promote a packed 200-field cross_leaf into chunk B via NOINLINE unwind + GC. */
    uintptr_t ch_a = (uintptr_t)untag_val(g_roots[0]) & ~(uintptr_t)0x1FFFFFu;
    MlfValue *cross_leaf = NULL;
    MlfValue *keep_filler = mk_small(0);
    for (int i = 0; i < 900 && !cross_leaf; ++i) {
        MlfEnv *e = mlf_env_new(600u); /* 4808 B -> direct Old-Gen */
        keep_filler = mlf_constructor2(272, mlf_closure(pr_r1_dummy_cb, e), keep_filler);
        if ((i & 31) == 31) {
            build_r1_packed_cand_in_root1(i);
            scrub_stack_16kb();
            mlf_nursery_collect_for_test();
            MlfValue *cand = g_roots[1];
            g_roots[1] = NULL;
            if (!is_nursery_addr(cand) &&
                (((uintptr_t)untag_val(cand) & ~(uintptr_t)0x1FFFFFu) != ch_a)) {
                cross_leaf = cand;
            }
        }
    }
    (void)keep_filler;
    require(cross_leaf != NULL, "real packed hook test must obtain a cross-chunk packed child");

    /* 3. Large OBJ child (> 16 KiB -> WideConstructor in Large OBJ mapping) */
    MlfEnv *large_fields = mlf_env_new(2100u);
    mlf_env_set(large_fields, 0, mk_small(9001));
    mlf_env_set(large_fields, 2099, mk_small(9002));
    MlfValue *large_obj = mlf_constructor_fields(273, large_fields);

    /* 4. Wide 48-way packed fan-out parent linking same, cross_leaf, large_obj */
    MlfValue *fan = mlf_constructor_new(274, 48u);
    void *rf = untag_val(fan);
    wr_ptr_at(rf, 8u, g_roots[0]);
    wr_ptr_at(rf, 16u, cross_leaf);
    wr_ptr_at(rf, 24u, large_obj);
    for (size_t i = 3; i < 48u; ++i) {
        wr_ptr_at(rf, 8u + i * 8u, mlf_constructor1(275, mk_small((int64_t)(700 + i))));
    }
    g_roots[0] = fan;
}

static NOINLINE void build_r1_nursery_2mib_pair(MlfValue *old_leaf,
                                              volatile uintptr_t *out_pin_a,
                                              volatile uintptr_t *out_pin_b) {
    /* Place two Nursery packed constructors in the SAME 2 MiB virtual region
     * separated by >= 64 KiB so P0-1 (!is_large misuse) would fault/corrupt!
     * First pick `a` with >= 128 KiB remaining before the next 2 MiB boundary
     * so `b` is guaranteed to fit >= 64 KiB ahead in the exact same 2 MiB window. */
    MlfValue *a = mlf_constructor2(276, mk_small(601), old_leaf);
    uintptr_t a_addr = (uintptr_t)untag_val(a);
    for (int pre = 0; pre < 8192 && (a_addr & (uintptr_t)0x1FFFFFu) > (uintptr_t)(2u * 1024u * 1024u - 128u * 1024u); ++pre) {
        a = mlf_constructor2(276, mk_small(601), old_leaf);
        a_addr = (uintptr_t)untag_val(a);
    }
    MlfValue *b = NULL;
    for (int i = 0; i < 8192; ++i) {
        MlfValue *cand = mlf_constructor2(277, a, mk_small(602));
        uintptr_t c_addr = (uintptr_t)untag_val(cand);
        if ((c_addr & ~(uintptr_t)0x1FFFFFu) == (a_addr & ~(uintptr_t)0x1FFFFFu) &&
            (c_addr & (uintptr_t)0x1FFFFFu) >= 65536u &&
            (c_addr > a_addr ? c_addr - a_addr : a_addr - c_addr) >= 65536u) {
            b = cand;
            break;
        }
    }
    require(b != NULL, "failed to place Nursery packed pair >=64KiB apart in same 2MiB region");
    *out_pin_a = (uintptr_t)a;
    *out_pin_b = (uintptr_t)b;
}

static NOINLINE void test32_lever_r1_body(void) {
    /* Part A: Real packed hook (same-chunk + cross-chunk + Large) under forced mark-stack overflow */
    build_r1_real_packed_same_in_root0();
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    require(!is_nursery_addr(g_roots[0]), "same-chunk chain head must promote to Old-Gen");
    build_r1_real_packed_fan_in_root0();
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    {
        MlfValue *fan_same = mlf_field(g_roots[0], 0);
        MlfValue *fan_cross = mlf_field(g_roots[0], 1);
        require(!is_nursery_addr(g_roots[0]) && !is_nursery_addr(fan_same) && !is_nursery_addr(fan_cross),
                "fan, same, and cross endpoints must live in Old-Gen");
        uintptr_t ch_fan = (uintptr_t)untag_val(g_roots[0]) & ~(uintptr_t)0x1FFFFFu;
        uintptr_t ch_same = (uintptr_t)untag_val(fan_same) & ~(uintptr_t)0x1FFFFFu;
        uintptr_t ch_cross = (uintptr_t)untag_val(fan_cross) & ~(uintptr_t)0x1FFFFFu;
        require(ch_same != ch_cross && (ch_fan != ch_same || ch_fan != ch_cross),
                "fan parent must have a genuine cross-chunk packed child edge");
    }
    mlf_oldgen_set_mark_hard_cap_for_test(16u);
    uint64_t ov_before = mlf_oldgen_mark_overflows_for_test();
    scrub_stack_16kb();
    mlf_gc_collect();
    require(mlf_oldgen_mark_overflows_for_test() > ov_before,
            "real packed hook test must trigger and converge mark-stack overflow");
    require(mlf_tag(g_roots[0]) == 274, "fan parent intact");
    MlfValue *same = mlf_field(g_roots[0], 0);
    for (int i = 64; i >= 1; --i) {
        require(mlf_tag(same) == 270 && rd_small(mlf_field(same, 0)) == i, "same-chunk chain intact");
        same = mlf_field(same, 1);
    }
    MlfValue *cross = mlf_field(g_roots[0], 1);
    require(mlf_tag(cross) == 271 && rd_small(mlf_field(cross, 0)) >= 8000, "cross-chunk child intact");
    MlfValue *large_obj = mlf_field(g_roots[0], 2);
    require(mlf_tag(large_obj) == 273 && rd_small(mlf_field(large_obj, 0)) == 9001 &&
            rd_small(mlf_field(large_obj, 2099)) == 9002, "large OBJ child intact");
    for (size_t i = 3; i < 48u; ++i) {
        require(rd_small(mlf_field(mlf_field(g_roots[0], (int64_t)i), 0)) == (int64_t)(700 + i),
                "fan leaf intact");
    }

    /* Part B: Both Nursery root-scan entries (C:2605 active path + C:2579 kept-blocks path)
     * with two Nursery packed constructors >=64 KiB apart in the same 2 MiB region! */
    if (mlf_nursery_span >= 256u * 1024u) {
        /* Create an Old-Gen leaf reachable ONLY through the Nursery packed pair b -> a -> old_leaf. */
        g_roots[2] = mlf_constructor1(278, mk_small(603));
        scrub_stack_16kb();
        mlf_nursery_collect_for_test();
        MlfValue *old_leaf = g_roots[2];
        g_roots[2] = NULL;
        volatile uintptr_t pin_a = 0;
        volatile uintptr_t pin_b = 0;
        build_r1_nursery_2mib_pair(old_leaf, &pin_a, &pin_b);
        old_leaf = NULL;
        /* Entry 1 (C:2605): nursery_next_free_scan > 0, active Nursery blocks scanned directly! */
        mlf_oldgen_collect_no_pre_minor_for_test();
        require(mlf_tag((MlfValue *)pin_b) == 277 && rd_small(mlf_field((MlfValue *)pin_b, 1)) == 602 &&
                rd_small(mlf_field(mlf_field((MlfValue *)pin_b, 0), 0)) == 601 &&
                rd_small(mlf_field(mlf_field(mlf_field((MlfValue *)pin_b, 0), 1), 0)) == 603,
                "Nursery packed pair + Old-Gen leaf survived active-nursery Major GC (C:2605)");
        /* Entry 2 (C:2579): post-Minor-GC kept-blocks path (nursery_next_free_scan == 0)! */
        mlf_nursery_collect_for_test();
        require(is_nursery_addr((MlfValue *)pin_a) && is_nursery_addr((MlfValue *)pin_b),
                "Nursery pair both pinned in kept blocks >=64 KiB apart");
        mlf_gc_collect();
        require(mlf_tag((MlfValue *)pin_b) == 277 &&
                rd_small(mlf_field(mlf_field((MlfValue *)pin_b, 0), 0)) == 601 &&
                rd_small(mlf_field(mlf_field(mlf_field((MlfValue *)pin_b, 0), 1), 0)) == 603,
                "Nursery packed pair + Old-Gen leaf survived kept-blocks Major GC (C:2579)");
        pin_a = 0;
        pin_b = 0;
    }

    mlf_oldgen_set_mark_hard_cap_for_test(0u);
    for (int i = 0; i < 32; ++i) g_roots[i] = NULL;
}

static NOINLINE void test32_lever_r1_real_packed_same_chunk_and_nursery_entries(void) {
    for (int i = 0; i < 32; ++i) g_roots[i] = NULL;
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    mlf_gc_collect();
    size_t base_live = mlf_gc_live_bytes();

    test32_lever_r1_body();

    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    mlf_gc_collect();
    require(mlf_gc_live_bytes() <= base_live + 4096u,
            "real packed hook graph must reclaim cleanly after dropping roots");
}

/* --- Test 33: Lever R1 Multi-Page Guard, Last-Bit Pin, Growth & 2U+-1 Cap Matrix (P0-4 / P1-2) --- */
#if !defined(_WIN32) && !defined(MLF_ALLOCATION_AUDIT)
#if !NURSERY_TEST_HAS_ASAN
static sigjmp_buf r1_fault_jmp;
static volatile sig_atomic_t r1_expect_fault;

static void r1_fault_handler(int sig) {
    (void)sig;
    if (r1_expect_fault) {
        r1_expect_fault = 0;
        siglongjmp(r1_fault_jmp, 1);
    }
    _exit(99);
}
#endif

static int r1_probe_read_faults(const volatile unsigned char *addr) {
#if NURSERY_TEST_HAS_ASAN
    (void)addr;
    return 1; /* ASan owns SIGSEGV/SIGBUS */
#else
    struct sigaction sa, old_segv, old_bus;
    memset(&sa, 0, sizeof sa);
    sa.sa_handler = r1_fault_handler;
    sigemptyset(&sa.sa_mask);
    sigaction(SIGSEGV, &sa, &old_segv);
    sigaction(SIGBUS, &sa, &old_bus);
    int faulted = 0;
    if (sigsetjmp(r1_fault_jmp, 1) == 0) {
        r1_expect_fault = 1;
        volatile unsigned char v = *addr;
        (void)v;
        r1_expect_fault = 0;
    } else {
        faulted = 1;
    }
    sigaction(SIGSEGV, &old_segv, NULL);
    sigaction(SIGBUS, &old_bus, NULL);
    return faulted;
#endif
}

static NOINLINE size_t r1_place_cross_and_last_in_block(size_t B, size_t P,
                                                        uintptr_t *out_pin_cross,
                                                        uintptr_t *out_pin_last) {
    mlf_nursery_collect_for_test();
    MlfValue *first = mlf_constructor1(280, mk_small(1));
    char *blk = mlf_nursery_fast.block_start;
    require(blk != NULL && mlf_nursery_fast.limit == blk + B, "fresh block geometry");
    (void)first;
    size_t blk_off = (size_t)((uintptr_t)blk - mlf_nursery_base);
    MlfValue *cross_obj = NULL;
    size_t cross_target = (P < B) ? P : (B / 2u);
    while (mlf_nursery_fast.block_start == blk &&
           (size_t)(mlf_nursery_fast.cursor - blk) + 512u <= cross_target) {
        (void)mlf_constructor2(281, mk_small(0), mk_small(0));
    }
    if (mlf_nursery_fast.block_start == blk &&
        (size_t)(mlf_nursery_fast.limit - mlf_nursery_fast.cursor) >= 528u) {
        MlfValue *cross = mlf_constructor_new(282, 64u);
        void *rc = untag_val(cross);
        wr_ptr_at(rc, 8u, mk_small(2820));
        wr_ptr_at(rc, 8u + 63u * 8u, mk_small(2829));
        cross_obj = cross;
    }
    require(cross_obj != NULL && is_nursery_addr(cross_obj),
            "cross-page object placed inside nursery block");
    while (mlf_nursery_fast.block_start == blk &&
           (size_t)(mlf_nursery_fast.limit - mlf_nursery_fast.cursor) > 16u) {
        (void)mlf_constructor1(283, mk_small(0));
    }
    require(mlf_nursery_fast.block_start == blk &&
            mlf_nursery_fast.cursor == blk + B - 16u,
            "reached exact last 16B granule of block");
    MlfValue *last_obj = mlf_constructor1(284, mk_small(9999));
    require((char *)untag_val(last_obj) == blk + B - 16u,
            "last_obj landed at exact offset B-16 (last bitmap bit)");
    *out_pin_cross = (uintptr_t)cross_obj;
    *out_pin_last = (uintptr_t)last_obj;
    g_roots[0] = cross_obj;
    g_roots[1] = last_obj;
    return blk_off;
}

static NOINLINE void r1_verify_cross_page_and_last_bit_pin(size_t B, size_t P) {
    volatile uintptr_t pin_cross = 0u;
    volatile uintptr_t pin_last = 0u;
    size_t blk_off = r1_place_cross_and_last_in_block(B, P,
                                                      (uintptr_t *)&pin_cross,
                                                      (uintptr_t *)&pin_last);
    /* Round 1: Both pinned on stack -> stay in nursery across Minor GC! */
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    require(is_nursery_addr((MlfValue *)pin_cross) && is_nursery_addr((MlfValue *)pin_last),
            "cross-page and last-bit objects stayed pinned in nursery");
    require(rd_small(mlf_field((MlfValue *)pin_cross, 0)) == 2820 &&
            rd_small(mlf_field((MlfValue *)pin_cross, 63)) == 2829 &&
            rd_small(mlf_field((MlfValue *)pin_last, 0)) == 9999,
            "pinned cross-page and last-bit payloads intact");

    /* Round 2: Unpin both -> evacuate to Old-Gen and re-protect EVERY OS page of blk! */
    pin_cross = 0u;
    pin_last = 0u;
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    require(!is_nursery_addr(g_roots[0]) && !is_nursery_addr(g_roots[1]),
            "unpinned cross-page and last-bit objects evacuated to Old-Gen");
    require(rd_small(mlf_field(g_roots[0], 0)) == 2820 &&
            rd_small(mlf_field(g_roots[0], 63)) == 2829 &&
            rd_small(mlf_field(g_roots[1], 0)) == 9999,
            "evacuated cross-page and last-bit payloads intact");
    /* Every OS page inside blk (first page AND last page) MUST now fault PROT_NONE! */
    size_t pages = (B >= P) ? (B / P) : 1u;
    for (size_t pg = 0; pg < pages; ++pg) {
        require(r1_probe_read_faults((const volatile unsigned char *)(mlf_nursery_base + blk_off + pg * P)),
                "freed block OS page must be PROT_NONE under VERIFY=2");
    }
    g_roots[0] = NULL;
    g_roots[1] = NULL;
}

static NOINLINE size_t r1_setup_shared_page_blocks(size_t B, uintptr_t *out_pin0) {
    mlf_nursery_collect_for_test();
    MlfValue *p0 = mlf_constructor1(285, mk_small(505));
    char *blk0 = mlf_nursery_fast.block_start;
    size_t blk0_off = (size_t)((uintptr_t)blk0 - mlf_nursery_base);
    while (mlf_nursery_fast.block_start == blk0) {
        (void)mlf_constructor2(286, mk_small(1), mk_small(2));
    }
    char *blk1 = mlf_nursery_fast.block_start;
    require(blk1 == blk0 + B, "expected sibling block 1 in same OS page");
    (void)mlf_constructor1(287, mk_small(606));
    *out_pin0 = (uintptr_t)p0;
    return blk0_off;
}

static NOINLINE void r1_verify_shared_page_pin_if_p_gt_b(size_t B, size_t P) {
    if (P <= B) return;
    volatile uintptr_t pin0 = 0u;
    size_t blk0_off = r1_setup_shared_page_blocks(B, (uintptr_t *)&pin0);
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    /* Block 0 is PINNED while block 1 is FREE -> shared OS page MUST stay readable! */
    require(is_nursery_addr((MlfValue *)pin0), "block 0 stayed pinned");
#if NURSERY_TEST_HAS_ASAN
    {
        volatile unsigned char v = *(const volatile unsigned char *)(mlf_nursery_base + blk0_off);
        (void)v;
    }
#else
    require(!r1_probe_read_faults((const volatile unsigned char *)(mlf_nursery_base + blk0_off)),
            "shared OS page with pinned sibling MUST NOT be PROT_NONE");
#endif
    require(rd_small(mlf_field((MlfValue *)pin0, 0)) == 505, "pinned sibling payload intact");
    /* Unpin block 0 -> BOTH blocks FREE -> shared OS page MUST now fault PROT_NONE! */
    pin0 = 0u;
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    require(r1_probe_read_faults((const volatile unsigned char *)(mlf_nursery_base + blk0_off)),
            "shared OS page must become PROT_NONE once all sibling blocks are FREE");
}

static NOINLINE void r1_assert_pages_fault(size_t byte_off, size_t P, size_t count, const char *msg) {
    for (size_t pg = 0; pg < count; ++pg) {
        require(r1_probe_read_faults((const volatile unsigned char *)(mlf_nursery_base + byte_off + pg * P)), msg);
    }
}

static NOINLINE void r1_fill_first_two_blocks(size_t B) {
    char *b0 = (char *)mlf_nursery_base;
    char *b1 = (char *)(mlf_nursery_base + B);
    (void)mlf_constructor1(288, mk_small(1));
    while (mlf_nursery_fast.block_start == b0) {
        (void)mlf_constructor2(289, mk_small(1), mk_small(2));
    }
    require(mlf_nursery_fast.block_start == b1, "expected acquisition of block 1");
    while (mlf_nursery_fast.block_start == b1) {
        (void)mlf_constructor2(289, mk_small(3), mk_small(4));
    }
}

static NOINLINE void r1_reacquire_block0_and_verify(size_t P, size_t pages_per_blk) {
    (void)mlf_constructor1(288, mk_small(9));
    require(mlf_nursery_fast.block_start == (char *)mlf_nursery_base,
            "expected re-acquisition of reclaimed block 0");
#if !NURSERY_TEST_HAS_ASAN
    for (size_t pg = 0; pg < pages_per_blk; ++pg) {
        require(!r1_probe_read_faults((const volatile unsigned char *)(mlf_nursery_base + pg * P)),
                "re-acquired block 0 OS page must be readable/writable under VERIFY=2");
    }
#else
    (void)P;
    (void)pages_per_blk;
#endif
}

static NOINLINE void r1_assert_base_avoids_low64k(void) {
#if UINTPTR_MAX > 0xFFFFFFFFu
    require((mlf_nursery_base & (uintptr_t)0xFFFFFFFFu) >= (uintptr_t)65536u,
            "nursery base must avoid low 64 KiB of any 4 GiB boundary");
#endif
}

static void run_r1_geom_child(const char *block_kb_env, size_t expected_b, const char *label) {
    fflush(stdout);
    fflush(stderr);
    pid_t pid = fork();
    require(pid >= 0, "fork failed in Lever R1 geom child");
    if (pid == 0) {
        unsetenv("MLF_NURSERY");
        unsetenv("MLF_NURSERY_DISABLE");
        unsetenv("MLF_NURSERY_MB");
        unsetenv("MLF_NURSERY_BLOCK_KB");
        unsetenv("MLF_GC_STATS");
        unsetenv("GC_PRINT_STATS");
        unsetenv("GC_INITIAL_HEAP_SIZE");
        unsetenv("GC_MAXIMUM_HEAP_SIZE");
        setenv("MLF_GC_VERIFY", "2", 1);
        if (block_kb_env) setenv("MLF_NURSERY_BLOCK_KB", block_kb_env, 1);
        mlf_register_roots(&g_roots[0], &g_roots[32]);

        size_t B = 0u, P = 0u, U = 0u;
        int V = 0;
        mlf_nursery_geometry_for_test(&B, &P, &U, &V);
        require(B == expected_b, "unexpected B in geom child");
        require(P >= 4096u && (P & (P - 1u)) == 0u, "unexpected P in geom child");
        require(U == (B >= P ? B : P), "unexpected U=max(B,P) in geom child");
        require(V == 2, "expected VERIFY=2 in geom child");
        r1_assert_base_avoids_low64k();

        /* 1. Verify EVERY OS page of block 0 & block 1 starts PROT_NONE, becomes RW on
         *    acquire, returns to PROT_NONE after GC, and becomes RW again on reuse!
         *    All probes run in NOINLINE scalar-offset helpers so this frame never holds
         *    any nursery pointer that could conservatively pin block 0/1. */
        size_t pages_per_blk = (B >= P) ? (B / P) : 1u;
        r1_assert_pages_fault(0u, P, pages_per_blk, "initial free block 0 page must fault PROT_NONE");
        r1_assert_pages_fault(B, P, pages_per_blk, "initial free block 1 page must fault PROT_NONE");
        scrub_stack_16kb();
        r1_fill_first_two_blocks(B);
        scrub_stack_16kb();
        mlf_nursery_collect_for_test();
        r1_assert_pages_fault(0u, P, pages_per_blk, "reclaimed block 0 page must fault PROT_NONE");
        r1_assert_pages_fault(B, P, pages_per_blk, "reclaimed block 1 page must fault PROT_NONE");
        scrub_stack_16kb();
        r1_reacquire_block0_and_verify(P, pages_per_blk);
        scrub_stack_16kb();
        mlf_nursery_collect_for_test();
        r1_assert_pages_fault(0u, P, pages_per_blk, "re-reclaimed block 0 page must fault PROT_NONE");

        /* 2. Cross-page object + exact last granule bit (w=15, bit=63 for 16 KiB) + unpin.
         *    Scrub stack BEFORE entering the helper so uninitialized -O0 slots in its frame
         *    cannot inherit mlf_nursery_base from r1_assert_pages_fault above. */
        scrub_stack_16kb();
        r1_verify_cross_page_and_last_bit_pin(B, P);

        /* 3. Shared-page pin when P > B (macOS 16 KiB page with 8 KiB blocks). */
        scrub_stack_16kb();
        r1_verify_shared_page_pin_if_p_gt_b(B, P);

        /* 4. Growth under VERIFY=2: grow by 4 protection units, verify new pages start PROT_NONE. */
        size_t span_before = (size_t)mlf_nursery_span;
        size_t blocks_before = span_before / B;
        size_t grow_blocks = blocks_before + 4u * (U / B);
        mlf_nursery_grow_for_test(grow_blocks);
        require((size_t)mlf_nursery_span == span_before + 4u * U,
                "nursery_grow_to must expand by exact whole protection units");
        r1_assert_pages_fault(span_before, P, (4u * U) / P,
                              "newly grown OS page must start PROT_NONE under VERIFY=2");

        /* 5. Post-init tighten + recover round-trip under B=8/16 KiB + VERIFY=2. */
        g_roots[0] = mlf_constructor1(290, mk_small(4242));
        mlf_gc_set_max_heap_bytes(4u * 1024u * 1024u);
        require(mlf_nursery_fast.cursor == NULL && mlf_nursery_fast.limit == NULL,
                "post-init tighten must close fast bump");
        require(rd_small(mlf_field(g_roots[0], 0)) == 4242, "live object survives tighten");
        mlf_gc_set_max_heap_bytes(0u);
        MlfValue *after_rec = mlf_constructor1(291, mk_small(5353));
        require(is_nursery_addr(after_rec) && rd_small(mlf_field(after_rec, 0)) == 5353,
                "nursery bump allocation must resume after uncap");
        g_roots[0] = NULL;
        _exit(0);
    }
    int status = 0;
    pid_t wr;
    do { wr = waitpid(pid, &status, 0); } while (wr < 0 && errno == EINTR);
    require(wr == pid, "waitpid failed in Lever R1 geom child");
    require(WIFEXITED(status) && WEXITSTATUS(status) == 0, label);
}

static void run_r1_cap_2u_boundary_child(const char *block_kb_env, size_t B, int minus_one, const char *label) {
    fflush(stdout);
    fflush(stderr);
    pid_t pid = fork();
    require(pid >= 0, "fork failed in Lever R1 2U boundary child");
    if (pid == 0) {
        unsetenv("MLF_NURSERY");
        unsetenv("MLF_NURSERY_DISABLE");
        unsetenv("MLF_NURSERY_MB");
        unsetenv("MLF_GC_STATS");
        unsetenv("GC_PRINT_STATS");
        unsetenv("GC_INITIAL_HEAP_SIZE");
        setenv("MLF_GC_VERIFY", "2", 1);
        setenv("MLF_NURSERY_BLOCK_KB", block_kb_env, 1);
        long ps = sysconf(_SC_PAGESIZE);
        size_t P = (ps >= 4096) ? (size_t)ps : 4096u;
        size_t U = (B >= P) ? B : P;
        size_t cap = minus_one ? (2u * U - 1u) : (2u * U);
        char buf[64];
        snprintf(buf, sizeof buf, "%zu", cap);
        setenv("GC_MAXIMUM_HEAP_SIZE", buf, 1);
        mlf_register_roots(&g_roots[0], &g_roots[32]);
        /* Calling mlf_nursery_geometry_for_test runs gc_start() without forcing OOM alloc. */
        size_t got_b = 0u, got_p = 0u, got_u = 0u;
        int got_v = 0;
        mlf_nursery_geometry_for_test(&got_b, &got_p, &got_u, &got_v);
        if (minus_one) {
            if (mlf_nursery_span != 0u || mlf_nursery_fast.cursor != NULL) {
                fprintf(stderr, "runtime nursery: %s: expected disabled nursery at cap=2U-1 (%zu), got span=%zu\n",
                        label, cap, (size_t)mlf_nursery_span);
                _exit(93);
            }
        } else {
            if (got_b != B || got_p != P || got_u != U || got_v != 2 ||
                (size_t)mlf_nursery_span != U) {
                fprintf(stderr, "runtime nursery: %s: expected span=U (%zu) at cap=2U (%zu), got span=%zu\n",
                        label, U, cap, (size_t)mlf_nursery_span);
                _exit(94);
            }
            /* Verify that single protection unit is genuinely usable under VERIFY=2! */
            r1_assert_base_avoids_low64k();
            MlfValue *v = mlf_constructor1(292, mk_small(77));
            if (!is_nursery_addr(v) || rd_small(mlf_field(v, 0)) != 77) _exit(95);
        }
        _exit(0);
    }
    int status = 0;
    pid_t wr;
    do { wr = waitpid(pid, &status, 0); } while (wr < 0 && errno == EINTR);
    require(wr == pid, "waitpid failed in Lever R1 2U boundary child");
    require(WIFEXITED(status) && WEXITSTATUS(status) == 0, label);
}

static NOINLINE uintptr_t r1_pin_until_tenured_masked(uintptr_t mask) {
    MlfValue *k_ten = mlf_constructor1(293, mk_small(9393));
    volatile uintptr_t pin = (uintptr_t)k_ten;
    g_roots[0] = k_ten;
    /* With MLF_NURSERY_TENURE_AGE=2, 3 Minor GCs transition k_ten's block to BLOCK_TENURED. */
    for (int r = 0; r < 3; ++r) {
        mlf_nursery_collect_for_test();
        require(is_nursery_addr((MlfValue *)pin), "k_ten stayed in nursery while tenuring");
    }
    uintptr_t masked = pin ^ mask;
    pin = 0u;
    return masked;
}

static NOINLINE void r1_build_indirect_to_tenured_in_other_block(MlfEnv *owner) {
    MlfValue *k_ten = g_roots[0];
    MlfValue *h = mlf_hole();
    mlf_fill(h, k_ten);
    size_t B = 0u;
    mlf_nursery_geometry_for_test(&B, NULL, NULL, NULL);
    require((((uintptr_t)untag_val(h)) & ~(uintptr_t)(B - 1u)) !=
            (((uintptr_t)untag_val(k_ten)) & ~(uintptr_t)(B - 1u)),
            "movable INDIRECT must live in a different block from BLOCK_TENURED target");
    mlf_env_set(owner, 0, h);
    g_roots[1] = h;
}

static void run_r1_tenured_indirect_child(void) {
    fflush(stdout);
    fflush(stderr);
    pid_t pid = fork();
    require(pid >= 0, "fork failed in Lever R1 tenured INDIRECT child");
    if (pid == 0) {
        unsetenv("MLF_NURSERY");
        unsetenv("MLF_NURSERY_DISABLE");
        unsetenv("GC_MAXIMUM_HEAP_SIZE");
        unsetenv("GC_INITIAL_HEAP_SIZE");
        unsetenv("MLF_GC_STATS");
        unsetenv("GC_PRINT_STATS");
        setenv("MLF_NURSERY_MB", "1", 1);
        setenv("MLF_NURSERY_BLOCK_KB", "8", 1);
        setenv("MLF_NURSERY_TENURE_AGE", "2", 1);
        setenv("MLF_NURSERY_TENURE_MAX_MB", "1", 1);
        setenv("MLF_GC_VERIFY", "2", 1);
        mlf_register_roots(&g_roots[0], &g_roots[32]);

        uintptr_t ten_masked = r1_pin_until_tenured_masked(k_r1_ptr_mask);
        /* Verify k_ten stays at exact address WITHOUT any raw stack pin -> true BLOCK_TENURED! */
        scrub_stack_16kb();
        mlf_nursery_collect_for_test();
        require(r1_matches_masked_ptr(g_roots[0], ten_masked, k_r1_ptr_mask) &&
                is_nursery_addr(g_roots[0]),
                "k_ten must remain in BLOCK_TENURED after stack unpin");

        build_r1_ind_owners_in_roots();
        scrub_stack_16kb();
        mlf_nursery_collect_for_test();
        MlfEnv *oa = (MlfEnv *)rd_ptr_at(untag_val(g_roots[28]), 16u);
        require(!is_nursery_addr(oa), "tenured test owner must live in Old-Gen");
        r1_build_indirect_to_tenured_in_other_block(oa);
        scrub_stack_16kb();
        mlf_nursery_collect_for_test();
        require(r1_matches_masked_ptr(g_roots[1], ten_masked, k_r1_ptr_mask) &&
                r1_matches_masked_ptr(mlf_env_get(oa, 0), ten_masked, k_r1_ptr_mask) &&
                is_nursery_addr(g_roots[1]),
                "INDIRECT -> BLOCK_TENURED must fold cleanly to tenured address without moving it");
        require(mlf_tag(g_roots[1]) == 293 && rd_small(mlf_field(g_roots[1], 0)) == 9393,
                "BLOCK_TENURED payload intact");
        mlf_gc_collect();
        require(r1_matches_masked_ptr(g_roots[1], ten_masked, k_r1_ptr_mask) &&
                r1_matches_masked_ptr(mlf_env_get(oa, 0), ten_masked, k_r1_ptr_mask) &&
                rd_small(mlf_field(g_roots[1], 0)) == 9393,
                "BLOCK_TENURED INDIRECT target survives Major GC");
        _exit(0);
    }
    int status = 0;
    pid_t wr;
    do { wr = waitpid(pid, &status, 0); } while (wr < 0 && errno == EINTR);
    require(wr == pid, "waitpid failed in Lever R1 tenured INDIRECT child");
    require(WIFEXITED(status) && WEXITSTATUS(status) == 0,
            "Lever R1 INDIRECT -> real BLOCK_TENURED VERIFY=2 child");
}

#if !NURSERY_TEST_HAS_ASAN
static void run_r1_corrupt_indirect_abort_child(int mode, const char *label) {
    int err_pipe[2];
    require(pipe(err_pipe) == 0, "pipe failed for corrupt INDIRECT negative test");
    fflush(stdout);
    fflush(stderr);
    pid_t pid = fork();
    require(pid >= 0, "fork failed for corrupt INDIRECT negative test");
    if (pid == 0) {
        close(err_pipe[0]);
        dup2(err_pipe[1], STDERR_FILENO);
        close(err_pipe[1]);
        r1_corrupt_indirect_abort_child(mode);
        _exit(0);
    }
    close(err_pipe[1]);
    char errbuf[512];
    size_t used = 0;
    for (;;) {
        ssize_t n = read(err_pipe[0], errbuf + used, sizeof(errbuf) - 1u - used);
        if (n < 0 && errno == EINTR) continue;
        if (n <= 0) break;
        used += (size_t)n;
        if (used >= sizeof(errbuf) - 1u) break;
    }
    errbuf[used] = '\0';
    close(err_pipe[0]);
    int status = 0;
    pid_t wr;
    do {
        wr = waitpid(pid, &status, 0);
    } while (wr < 0 && errno == EINTR);
    require(wr == pid, "waitpid failed for corrupt INDIRECT negative test");
    if (!(WIFSIGNALED(status) && WTERMSIG(status) == SIGABRT &&
          strstr(errbuf, "FATAL corrupt nursery value") != NULL)) {
        fprintf(stderr, "runtime nursery: %s (sig=%d exited=%d code=%d err=[%s])\n",
                label, WIFSIGNALED(status) ? WTERMSIG(status) : -1,
                WIFEXITED(status), WIFEXITED(status) ? WEXITSTATUS(status) : -1, errbuf);
        exit(90);
    }
}
#endif

static void test33_lever_r1_multipage_guard_and_cap_matrix(void) {
#if NURSERY_TEST_HAS_ASAN
    const char *force_asan = getenv("MLF_NURSERY_FORCE_ASAN");
    if (!force_asan || force_asan[0] != '1') return;
#endif
    run_r1_geom_child(NULL, 8192u, "Lever R1 default 8 KiB VERIFY=2 geometry & guard pages");
    run_r1_geom_child("8", 8192u, "Lever R1 explicit 8 KiB VERIFY=2 geometry & guard pages");
    run_r1_geom_child("16", 16384u, "Lever R1 explicit 16 KiB VERIFY=2 geometry & guard pages");
    run_r1_cap_2u_boundary_child("8", 8192u, 1, "Lever R1 8 KiB cap 2U-1 disables nursery");
    run_r1_cap_2u_boundary_child("8", 8192u, 0, "Lever R1 8 KiB cap 2U admits exact 1 unit");
    run_r1_cap_2u_boundary_child("16", 16384u, 1, "Lever R1 16 KiB cap 2U-1 disables nursery");
    run_r1_cap_2u_boundary_child("16", 16384u, 0, "Lever R1 16 KiB cap 2U admits exact 1 unit");
    run_r1_tenured_indirect_child();
#if !NURSERY_TEST_HAS_ASAN
    run_r1_corrupt_indirect_abort_child(0, "corrupt INDIRECT cur==raw+8 must SIGABRT via nursery_corrupt_value_fail");
    run_r1_corrupt_indirect_abort_child(1, "corrupt INDIRECT FREE+8 must SIGABRT before touching PROT_NONE page");
    run_r1_corrupt_indirect_abort_child(2, "corrupt INDIRECT FREE+0 must SIGABRT before touching PROT_NONE page");
    run_r1_corrupt_indirect_abort_child(3, "corrupt INDIRECT 2-node WHNF-tagged cycle (fast path) must SIGABRT");
    run_r1_corrupt_indirect_abort_child(4, "corrupt INDIRECT 2-hop into 2-node WHNF-tagged cycle (slow path) must SIGABRT");
    run_r1_corrupt_indirect_abort_child(5, "pinned single INDIRECT -> FREE+8 must SIGABRT via trace_value_slot before PROT_NONE");
    run_r1_corrupt_indirect_abort_child(6, "pinned single INDIRECT -> FREE+0 must SIGABRT via trace_value_slot before PROT_NONE");
    run_r1_corrupt_indirect_abort_child(7, "corrupt FRESH_OLD_ENV slot -> FREE+8 must SIGABRT via trace_fresh_old_slots before PROT_NONE");
#endif
}
#elif defined(_WIN32) && !defined(MLF_ALLOCATION_AUDIT)
static NOINLINE int win_check_pages_protect(size_t byte_off, size_t P, size_t count,
                                            DWORD want_prot, const char *mode, const char *phase) {
    for (size_t pg = 0; pg < count; ++pg) {
        const void *addr = (const void *)(mlf_nursery_base + byte_off + pg * P);
        MEMORY_BASIC_INFORMATION mbi;
        memset(&mbi, 0, sizeof mbi);
        SIZE_T q = VirtualQuery(addr, &mbi, sizeof mbi);
        DWORD st = (q >= sizeof mbi) ? mbi.State : 0u;
        DWORD pr = (q >= sizeof mbi) ? mbi.Protect : 0u;
        /* Scrub VirtualQuery output (AllocationBase / BaseAddress) before return so no
         * nursery pointer lingers on the caller's stack to conservatively pin blocks. */
        SecureZeroMemory(&mbi, sizeof mbi);
        if (q < sizeof mbi || st != MEM_COMMIT || (pr & 0xFFu) != want_prot) {
            fprintf(stderr,
                    "runtime nursery win-geom FAIL: mode=%s phase=%s pg=%zu off=%zu q=%zu state=0x%lx prot=0x%lx want=0x%lx\n",
                    mode, phase, pg, byte_off, (size_t)q, (unsigned long)st,
                    (unsigned long)pr, (unsigned long)want_prot);
            fflush(stderr);
            return 0;
        }
    }
    return 1;
}

static NOINLINE int r1_win_fill_two_blocks(size_t B, size_t P, size_t pages, const char *mode) {
    char *b0 = (char *)mlf_nursery_base;
    char *b1 = (char *)(mlf_nursery_base + B);
    (void)mlf_constructor1(288, mk_small(1));
    if (!win_check_pages_protect(0u, P, pages, PAGE_READWRITE, mode, "fill-b0")) return 93;
    while (mlf_nursery_fast.block_start == b0) (void)mlf_constructor2(289, mk_small(1), mk_small(2));
    if (mlf_nursery_fast.block_start != b1) return 94;
    if (!win_check_pages_protect(B, P, pages, PAGE_READWRITE, mode, "fill-b1")) return 95;
    while (mlf_nursery_fast.block_start == b1) (void)mlf_constructor2(289, mk_small(3), mk_small(4));
    return 0;
}

static NOINLINE int r1_win_reacquire_block0_rw(size_t P, size_t pages, const char *mode) {
    (void)mlf_constructor1(288, mk_small(9));
    if (mlf_nursery_fast.block_start != (char *)mlf_nursery_base) return 99;
    if (!win_check_pages_protect(0u, P, pages, PAGE_READWRITE, mode, "reuse-b0")) return 100;
    return 0;
}

static NOINLINE int r1_win_verify_cap_unit_alloc(void) {
    MlfValue *v = mlf_constructor1(292, mk_small(77));
    return (is_nursery_addr(v) && rd_small(mlf_field(v, 0)) == 77) ? 0 : 95;
}

static NOINLINE int r1_win_base_avoids_low64k(void) {
#if UINTPTR_MAX > 0xFFFFFFFFu
    return ((mlf_nursery_base & (uintptr_t)0xFFFFFFFFu) >= (uintptr_t)65536u) ? 1 : 0;
#else
    return 1;
#endif
}

static int run_win_geom_child_entry(const char *mode) {
    mlf_register_roots(&g_roots[0], &g_roots[32]);
    size_t B = 0u, P = 0u, U = 0u;
    int V = 0;
    mlf_nursery_geometry_for_test(&B, &P, &U, &V);
    if (strcmp(mode, "cap-8-minus") == 0 || strcmp(mode, "cap-16-minus") == 0) {
        return (mlf_nursery_span == 0u && mlf_nursery_fast.cursor == NULL) ? 0 : 93;
    }
    if (!r1_win_base_avoids_low64k()) return 102;
    if (strcmp(mode, "cap-8-exact") == 0 || strcmp(mode, "cap-16-exact") == 0) {
        size_t want_cap_b = (strcmp(mode, "cap-16-exact") == 0) ? 16384u : 8192u;
        if ((size_t)mlf_nursery_span != U || B != want_cap_b || V != 2) return 94;
        return r1_win_verify_cap_unit_alloc();
    }
    size_t want_b = (strcmp(mode, "16") == 0) ? 16384u : 8192u;
    if (B != want_b || U != (B >= P ? B : P) || V != 2) return 91;
    size_t pages = (B >= P) ? (B / P) : 1u;
    if (!win_check_pages_protect(0u, P, pages, PAGE_NOACCESS, mode, "init-b0") ||
        !win_check_pages_protect(B, P, pages, PAGE_NOACCESS, mode, "init-b1")) return 92;
    scrub_stack_16kb();
    int frc = r1_win_fill_two_blocks(B, P, pages, mode);
    if (frc != 0) return frc;
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    if (!win_check_pages_protect(0u, P, pages, PAGE_NOACCESS, mode, "reclaim-b0") ||
        !win_check_pages_protect(B, P, pages, PAGE_NOACCESS, mode, "reclaim-b1")) return 96;
    scrub_stack_16kb();
    int rrc = r1_win_reacquire_block0_rw(P, pages, mode);
    if (rrc != 0) return rrc;
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    if (!win_check_pages_protect(0u, P, pages, PAGE_NOACCESS, mode, "re-reclaim-b0")) return 101;
    size_t span_before = (size_t)mlf_nursery_span;
    mlf_nursery_grow_for_test(span_before / B + 4u * (U / B));
    if ((size_t)mlf_nursery_span != span_before + 4u * U) return 97;
    if (!win_check_pages_protect(span_before, P, (4u * U) / P, PAGE_NOACCESS, mode, "grow")) return 98;
    return 0;
}

static void win_save_env(const char *name, char *buf, size_t cap, int *out_present) {
    DWORD n = GetEnvironmentVariableA(name, buf, (DWORD)cap);
    if (n > 0 && n < (DWORD)cap) {
        *out_present = 1;
    } else {
        buf[0] = '\0';
        *out_present = 0;
    }
}

static void spawn_win_geom_child(const char *exe_path, const char *mode,
                                 const char *bkb, const char *max_heap, const char *label) {
    static const char *const k_vars[9] = {
        "MLF_NURSERY", "MLF_NURSERY_DISABLE", "MLF_NURSERY_MB",
        "MLF_NURSERY_BLOCK_KB", "MLF_GC_VERIFY", "MLF_GC_STATS",
        "GC_PRINT_STATS", "GC_INITIAL_HEAP_SIZE", "GC_MAXIMUM_HEAP_SIZE"
    };
    char saved[9][64];
    int present[9];
    for (size_t i = 0; i < 9u; ++i) {
        win_save_env(k_vars[i], saved[i], sizeof saved[i], &present[i]);
        SetEnvironmentVariableA(k_vars[i], NULL);
    }
    SetEnvironmentVariableA("MLF_NURSERY_BLOCK_KB", bkb);
    SetEnvironmentVariableA("MLF_GC_VERIFY", "2");
    SetEnvironmentVariableA("GC_MAXIMUM_HEAP_SIZE", max_heap);

    char cmdline[1024];
    snprintf(cmdline, sizeof cmdline, "\"%s\" --win-geom-child %s", exe_path, mode);
    STARTUPINFOA si;
    PROCESS_INFORMATION pi;
    memset(&si, 0, sizeof si);
    memset(&pi, 0, sizeof pi);
    si.cb = sizeof si;
    DWORD exit_code = 999u;
    BOOL ok = CreateProcessA(exe_path, cmdline, NULL, NULL, FALSE, 0, NULL, NULL, &si, &pi);
    if (ok) {
        WaitForSingleObject(pi.hProcess, INFINITE);
        GetExitCodeProcess(pi.hProcess, &exit_code);
        CloseHandle(pi.hThread);
        CloseHandle(pi.hProcess);
    }

    for (size_t i = 0; i < 9u; ++i) {
        SetEnvironmentVariableA(k_vars[i], present[i] ? saved[i] : NULL);
    }
    if (!ok || exit_code != 0u) {
        fprintf(stderr, "runtime nursery: %s (mode=%s ok=%d exit_code=%lu)\n",
                label, mode, (int)ok, (unsigned long)exit_code);
        fflush(stderr);
    }
    require(ok && exit_code == 0u, label);
}

static void test33_lever_r1_multipage_guard_and_cap_matrix_win(void) {
    char exe_path[MAX_PATH];
    DWORD len = GetModuleFileNameA(NULL, exe_path, (DWORD)sizeof exe_path);
    require(len > 0 && len < (DWORD)sizeof exe_path, "GetModuleFileNameA failed");
    SYSTEM_INFO si;
    GetSystemInfo(&si);
    size_t P = (si.dwPageSize >= 4096u) ? (size_t)si.dwPageSize : 4096u;
    size_t U8 = (8192u >= P) ? 8192u : P;
    size_t U16 = (16384u >= P) ? 16384u : P;
    char cap8_m[64], cap8_e[64], cap16_m[64], cap16_e[64];
    snprintf(cap8_m, sizeof cap8_m, "%zu", 2u * U8 - 1u);
    snprintf(cap8_e, sizeof cap8_e, "%zu", 2u * U8);
    snprintf(cap16_m, sizeof cap16_m, "%zu", 2u * U16 - 1u);
    snprintf(cap16_e, sizeof cap16_e, "%zu", 2u * U16);
    spawn_win_geom_child(exe_path, "default", NULL, NULL, "Win64 default 8 KiB VERIFY=2 multi-page guard");
    spawn_win_geom_child(exe_path, "8", "8", NULL, "Win64 explicit 8 KiB VERIFY=2 multi-page guard");
    spawn_win_geom_child(exe_path, "16", "16", NULL, "Win64 explicit 16 KiB VERIFY=2 multi-page guard");
    spawn_win_geom_child(exe_path, "cap-8-minus", "8", cap8_m, "Win64 8 KiB cap 2U-1 disables nursery");
    spawn_win_geom_child(exe_path, "cap-8-exact", "8", cap8_e, "Win64 8 KiB cap 2U admits 1 unit");
    spawn_win_geom_child(exe_path, "cap-16-minus", "16", cap16_m, "Win64 16 KiB cap 2U-1 disables nursery");
    spawn_win_geom_child(exe_path, "cap-16-exact", "16", cap16_e, "Win64 16 KiB cap 2U admits 1 unit");
}
#endif

static void test34_nursery_4gib_low64k_alignment_guard(void) {
#if UINTPTR_MAX > 0xFFFFFFFFu
    if (mlf_nursery_span > 0u) {
        require((mlf_nursery_base & (uintptr_t)0xFFFFFFFFu) >= (uintptr_t)65536u,
                "live mlf_nursery_base must avoid low 64 KiB of any 4 GiB boundary");
    }
    static const size_t k_units[4] = { 8192u, 16384u, 65536u, 131072u };
    const uintptr_t hi = (uintptr_t)UINT64_C(0x0000021300000000);
    for (size_t ui = 0; ui < 4u; ++ui) {
        size_t U = k_units[ui];
        size_t guard_slop = (U >= 65536u) ? U : 65536u;
        size_t spans[2] = { U, (size_t)128u * 1024u * 1024u };
        for (size_t si = 0; si < 2u; ++si) {
            size_t max_span = spans[si];
            size_t alloc_size = max_span + U + guard_slop;
            const struct {
                uintptr_t raw;
                uintptr_t want;
                const char *name;
            } cases[6] = {
                { hi + (uintptr_t)0x00000u, hi + (uintptr_t)guard_slop, "exact 4GiB +0x00000" },
                { hi + (uintptr_t)0x04000u, hi + (uintptr_t)guard_slop, "low64k +0x04000" },
                { hi + (uintptr_t)0x0c000u, hi + (uintptr_t)guard_slop, "low64k +0x0c000" },
                { hi + (uintptr_t)0x10000u,
                  ((hi + (uintptr_t)0x10000u + (uintptr_t)(U - 1u)) & ~(uintptr_t)(U - 1u)),
                  "boundary +0x10000" },
                { hi - (uintptr_t)0x01000u, hi + (uintptr_t)guard_slop, "pre-4GiB -0x01000" },
                { hi + (uintptr_t)0x12340000u,
                  ((hi + (uintptr_t)0x12340000u + (uintptr_t)(U - 1u)) & ~(uintptr_t)(U - 1u)),
                  "mid-slab +0x12340000" },
            };
            for (size_t ci = 0; ci < 6u; ++ci) {
                uintptr_t got = mlf_nursery_align_base_for_test(cases[ci].raw, alloc_size, max_span, U);
                require(got == cases[ci].want, cases[ci].name);
                require(got >= cases[ci].raw, "aligned base must be >= raw_base");
                require((got & (uintptr_t)(U - 1u)) == 0u, "aligned base must be protect_unit-aligned");
                require((got - cases[ci].raw) <= (uintptr_t)(alloc_size - max_span),
                        "aligned base + max_span must stay inside alloc_size");
                require((got & (uintptr_t)0xFFFFFFFFu) >= (uintptr_t)65536u,
                        "aligned base must stay >= 64 KiB above 4 GiB boundary");
            }
            /* Tight reservation without guard_slop must never exceed alloc_size bounds. */
            uintptr_t tight = mlf_nursery_align_base_for_test(hi, max_span + U, max_span, U);
            require(tight >= hi && (tight & (uintptr_t)(U - 1u)) == 0u &&
                    (tight - hi) <= (uintptr_t)U,
                    "tight reservation must stay within alloc_size");
            if (U < 65536u) {
                require(tight == hi, "tight reservation smaller than 64 KiB must fall back cleanly");
            }
        }
    }
    /* Invalid non-power-of-two protect_unit and near-UINTPTR_MAX wrap must return 0. */
    require(mlf_nursery_align_base_for_test(hi, 131072u, 65536u, 0u) == 0u,
            "zero protect_unit must be rejected");
    require(mlf_nursery_align_base_for_test(hi, 131072u, 65536u, 12288u) == 0u,
            "non-power-of-two protect_unit must be rejected");
    require(mlf_nursery_align_base_for_test(UINTPTR_MAX - 15u, 131072u, 65536u, 8192u) == 0u,
            "wrapping raw_base must be rejected");
#endif
}

/* --- Test 35: Lever R2-Core Contract Matrix (L1 max_obj, L2 sparse/dense/compact-INDIRECT,
 *     C1 batch 31/32/33, worklist growth >4096, same/shared/direct reorder, 63/64/65 hops,
 *     khash sync entry, and non-pre-minor Major GC) --- */
static MlfValue *r2_compact_memo_cb(MlfEnv *env, MlfValue *ignored) {
    (void)ignored;
    int64_t sum = 0;
    for (size_t j = 1; j <= 5u; ++j) {
        sum += rd_small(mlf_field(compact_slot_get(env, j), 0));
    }
    return mlf_constructor1(351, mk_small(sum));
}

static MlfValue *r2_compact_dense_memo_cb(MlfEnv *env, MlfValue *ignored) {
    (void)ignored;
    int64_t s0 = rd_small(mlf_field(compact_slot_get(env, 1u), 0));
    int64_t s99 = rd_small(mlf_field(compact_slot_get(env, 99u), 0));
    return mlf_constructor1(352, mk_small(s0 + s99));
}

static NOINLINE void r2_force_and_check_memo(MlfValue *th, int64_t want_tag, int64_t want_val, const char *msg) {
    MlfValue *res = mlf_force(th);
    require(mlf_tag(res) == want_tag && rd_small(mlf_field(res, 0)) == want_val, msg);
}

static NOINLINE void r2_build_sparse_fresh_old(volatile uintptr_t *out_pin) {
    MlfValue *p = mlf_constructor1(350, mk_small(35001));
    MlfValue *mov_arr = mlf_st_new_array(mk_small(540), mk_small(0));
    g_roots[0] = mov_arr;
    for (int i = 0; i < 540; ++i) {
        mlf_st_write_array(mov_arr, mk_small(i), mlf_constructor1(353, mk_small(i)));
    }
    /* 1. 540-slot MlfEnv: 1 pinned (slot 300) + 539 movable */
    MlfEnv *e = mlf_env_new(540);
    require(!is_nursery_addr(e), "r2 sparse MlfEnv must be Old-Gen");
    for (int i = 0; i < 540; ++i) {
        wr_ptr_at(e, 8u + (size_t)i * 8u, (i == 300) ? p : mlf_st_read_array(mov_arr, mk_small(i)));
    }
    g_roots[1] = mlf_closure(pr_r1_dummy_cb, e);

    /* 2. 540-slot WideConstructor (+16 fields): 1 pinned (slot 270) + 539 movable */
    MlfValue *wc = mlf_constructor_new(354, 540);
    require(!is_nursery_addr(wc), "r2 sparse WideConstructor must be Old-Gen");
    for (int i = 0; i < 540; ++i) {
        wr_ptr_at(untag_val(wc), 16u + (size_t)i * 8u, (i == 270) ? p : mlf_st_read_array(mov_arr, mk_small(i)));
    }
    g_roots[2] = wc;

    /* 3. 540-slot compact THUNK: slots[1..5] pinned (j > 0!) + slots[6..539] movable */
    MlfValue *th = mlf_thunk_new(r2_compact_memo_cb, 540);
    require(!is_nursery_addr(th), "r2 sparse compact THUNK must be Old-Gen");
    compact_slot_set(untag_val(th), 0u, mk_small(0));
    for (size_t j = 1u; j < 540u; ++j) {
        compact_slot_set(untag_val(th), j, (j <= 5u) ? p : mlf_st_read_array(mov_arr, mk_small((int64_t)j)));
    }
    g_roots[3] = th;

    g_roots[0] = NULL;
    *out_pin = (uintptr_t)p;
}

static NOINLINE void r2_build_dense_compact_thunk(volatile uintptr_t *out_pin) {
    MlfValue *p = mlf_constructor1(355, mk_small(77));
    MlfValue *th = mlf_thunk_new(r2_compact_dense_memo_cb, 540);
    require(!is_nursery_addr(th), "r2 dense compact THUNK must be Old-Gen");
    compact_slot_set(untag_val(th), 0u, mk_small(0));
    for (size_t j = 1u; j < 540u; ++j) {
        compact_slot_set(untag_val(th), j, (j <= 120u) ? p : mk_small((int64_t)j));
    }
    g_roots[4] = th;
    *out_pin = (uintptr_t)p;
}

static NOINLINE void r2_build_huge_array_movable(size_t n) {
    MlfValue *m = mlf_constructor2(356, mk_small(11), mk_small(22));
    g_roots[5] = mlf_st_new_array(mk_small((int64_t)n), m);
}

static NOINLINE void r2_build_huge_array_pinned(size_t n, int via_indirect, volatile uintptr_t *out_pin) {
    MlfValue *p = mlf_constructor1(357, mk_small(555));
    MlfValue *init = p;
    if (via_indirect) {
        MlfValue *h = mlf_hole();
        mlf_fill(h, p);
        init = h;
    }
    g_roots[6] = mlf_st_new_array(mk_small((int64_t)n), init);
    *out_pin = (uintptr_t)p;
}

static NOINLINE void r2_build_dead_and_live_dense_arrays(volatile uintptr_t *out_pin) {
    MlfValue *p = mlf_constructor1(358, mk_small(888));
    g_roots[8] = mlf_st_new_array(mk_small(256), p); /* becomes dead dense-pinned owner after Minor GC #1 */
    g_roots[7] = mlf_st_new_array(mk_small(256), p); /* live dense-pinned owner */
    *out_pin = (uintptr_t)p;
}

static NOINLINE void r2_build_batch_and_reorder_cases(size_t batch_len, MlfValue *holder) {
    for (size_t i = 0; i < batch_len; ++i) {
        MlfValue *h = mlf_hole();
        MlfValue *k = mlf_constructor2(360, mk_small((int64_t)(1000 + i)), h);
        mlf_fill(h, k);
        mlf_st_write_array(holder, mk_small((int64_t)i), h);
    }
}

static NOINLINE void r2_build_same_batch_aliasing(MlfValue *holder) {
    /* 0..2: same INDIRECT source h0 referenced 3 times */
    MlfValue *h0 = mlf_hole();
    MlfValue *k0 = mlf_constructor2(361, mk_small(10), h0);
    mlf_fill(h0, k0);
    mlf_st_write_array(holder, mk_small(0), h0);
    mlf_st_write_array(holder, mk_small(1), h0);
    mlf_st_write_array(holder, mk_small(2), h0);

    /* 3..4: distinct INDIRECT sources h1, h2 -> same target k1 */
    MlfValue *k1 = mlf_constructor2(362, mk_small(20), mk_small(21));
    MlfValue *h1 = mlf_hole();
    MlfValue *h2 = mlf_hole();
    mlf_fill(h1, k1);
    mlf_fill(h2, k1);
    mlf_st_write_array(holder, mk_small(3), h1);
    mlf_st_write_array(holder, mk_small(4), h2);

    /* 5..6: direct target k2 then h3 -> k2 */
    MlfValue *k2 = mlf_constructor2(363, mk_small(30), mk_small(31));
    MlfValue *h3 = mlf_hole();
    mlf_fill(h3, k2);
    mlf_st_write_array(holder, mk_small(5), k2);
    mlf_st_write_array(holder, mk_small(6), h3);

    /* 7..8: h4 -> k3 then direct target k3 */
    MlfValue *k3 = mlf_constructor2(364, mk_small(40), mk_small(41));
    MlfValue *h4 = mlf_hole();
    mlf_fill(h4, k3);
    mlf_st_write_array(holder, mk_small(7), h4);
    mlf_st_write_array(holder, mk_small(8), k3);

    /* 9..10: 2-hop chain h_out -> h_in -> k4 alongside h_in in SAME batch */
    MlfValue *k4 = mlf_constructor2(365, mk_small(50), mk_small(51));
    MlfValue *h_in = mlf_hole();
    MlfValue *h_out = mlf_hole();
    mlf_fill(h_in, k4);
    mlf_fill(h_out, h_in);
    mlf_st_write_array(holder, mk_small(9), h_in);
    mlf_st_write_array(holder, mk_small(10), h_out);
}

static NOINLINE MlfValue *r2_make_indirect_chain(size_t hops, int64_t payload) {
    MlfValue *cur = mlf_constructor1(366, mk_small(payload));
    for (size_t i = 0; i < hops; ++i) {
        MlfValue *h = mlf_hole();
        mlf_fill(h, cur);
        cur = h;
    }
    return cur;
}

static NOINLINE void r2_build_hop_chains(void) {
    g_roots[10] = r2_make_indirect_chain(63u, 6300);
    g_roots[11] = r2_make_indirect_chain(64u, 6400);
    g_roots[12] = r2_make_indirect_chain(65u, 6500);
}

static NOINLINE void r2_insert_nursery_ints_into_tables(MlfValue *small_tbl, MlfValue *big_tbl) {
    /* Exercise SMALL_INT_TABLE and upgraded INT_TABLE writes + remset_tables
     * scanning across Minor and Major GC with boxed 64-bit INTEGER keys/values. */
    MlfValue *v1 = mlf_box_int64(INT64_C(9223372036854775801));
    MlfValue *v2 = mlf_box_int64(INT64_C(9223372036854775802));
    MlfValue *k_big = mlf_box_int64(INT64_C(9223372036854775807));
    mlf_write_int_table(small_tbl, mk_small(1), v1);
    mlf_write_int_table(big_tbl, k_big, v2);
}

static NOINLINE void test35_lever_r2_core_matrix(void) {
    int tenure_enabled = 0;
    {
        const char *ta = getenv("MLF_NURSERY_TENURE_AGE");
        if (ta && ta[0]) {
            long parsed = strtol(ta, NULL, 10);
            if (parsed >= 1 && parsed <= 1000) tenure_enabled = 1;
        }
    }
    for (int i = 0; i < 32; ++i) g_roots[i] = NULL;
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    mlf_gc_collect();

    /* 1. L1 nursery_max_obj exact scaling table & admission boundaries */
    if (mlf_nursery_span != 0) {
        size_t B = 0u, max_obj = 0u;
        mlf_nursery_geometry_for_test(&B, NULL, NULL, NULL);
        mlf_nursery_remset_stats_for_test(NULL, NULL, NULL, &max_obj);
        size_t want_max = (B / 2u > 4096u) ? 4096u : (B / 2u);
        require(max_obj == want_max, "L1 nursery_max_obj must equal min(block_size/2, 4096)");
        size_t fit_slots = (max_obj - 16u) / 8u;
        size_t over_slots = (max_obj / 8u) + 2u;
        MlfEnv *e_fit = mlf_env_new(fit_slots);
        MlfEnv *e_over = mlf_env_new(over_slots);
        MlfValue *c_fit = mlf_closure_new(pr_r1_dummy_cb, fit_slots);
        MlfValue *c_over = mlf_closure_new(pr_r1_dummy_cb, over_slots);
        require(is_nursery_addr(e_fit) && !is_nursery_addr(e_over),
                "L1 MlfEnv must admit <=max_obj in nursery and >max_obj in Old-Gen");
        require(is_nursery_addr(c_fit) && !is_nursery_addr(c_over),
                "L1 compact closure must admit <=max_obj in nursery and >max_obj in Old-Gen");
        (void)e_fit; (void)e_over; (void)c_fit; (void)c_over;
    }

    /* 2. L2 1+539 sparse pin + old compact THUNK (j>0 pinned) -> memoize to INDIRECT */
    if (mlf_nursery_span != 0) {
        volatile uintptr_t pin_s = 0u;
        r2_build_sparse_fresh_old(&pin_s);
        scrub_stack_16kb();
        mlf_nursery_collect_for_test();
        size_t rem_c = 0u, fr_c = 0u;
        mlf_nursery_remset_stats_for_test(&rem_c, &fr_c, NULL, NULL);
        require(fr_c == 0u, "L2 sparse pinned containers must retire remset_fresh_old to 0");
        if (!tenure_enabled) {
            require(rem_c > 0u && rem_c <= 32u, "L2 sparse pin must demote only pinned slots (not 540)");
        } else {
            require(rem_c <= 32u, "L2 sparse pin must bound remset slots under tenuring");
        }
        require(is_nursery_addr((MlfValue *)pin_s), "sparse pinned target stays in nursery");

        /* Force compact THUNK while its j=1..5 captured slots are STILL pinned in remset!
         * memoize() sets tag=INDIRECT, aux=0, zeros slot 0 only, leaving j=1..5 untouched.
         * Use NOINLINE helper so the returned nursery constructor never pins in this frame. */
        r2_force_and_check_memo(g_roots[3], 351, 5 * 35001,
                                "compact THUNK forced value before memoize GC");
        scrub_stack_16kb();
        mlf_nursery_collect_for_test(); /* Minor GC #2 while old j=1..5 target still pinned */
        r2_force_and_check_memo(g_roots[3], 351, 5 * 35001,
                                "memoized compact THUNK survives Minor GC while old j>0 target pinned");

        /* Unpin -> Minor GC #3 must evacuate and converge remset_count == 0, fresh_old == 0 */
        pin_s = 0u;
        scrub_stack_16kb();
        mlf_nursery_collect_for_test();
        mlf_nursery_remset_stats_for_test(&rem_c, &fr_c, NULL, NULL);
        require(fr_c == 0u && rem_c == 0u, "unpinned sparse containers + memoized THUNK must converge to 0");
        mlf_gc_collect();
        mlf_nursery_collect_for_test();
        MlfEnv *e = (MlfEnv *)rd_ptr_at(untag_val(g_roots[1]), 16u);
        require(rd_small(mlf_field(mlf_env_get(e, 300u), 0)) == 35001 &&
                rd_small(mlf_field(mlf_env_get(e, 539u), 0)) == 539,
                "sparse MlfEnv slots survive unpin + Major GC");
        require(rd_small(mlf_field(mlf_field(g_roots[2], 270u), 0)) == 35001 &&
                rd_small(mlf_field(mlf_field(g_roots[2], 539u), 0)) == 539,
                "sparse WideConstructor slots survive unpin + Major GC");
        r2_force_and_check_memo(g_roots[3], 351, 5 * 35001,
                                "memoized compact THUNK survives Major + Minor GC");
        g_roots[1] = g_roots[2] = g_roots[3] = NULL;

        /* 2b. Dense-pinned compact THUNK (>64 pinned -> retained in remset_fresh_old) ->
         * memoize to INDIRECT -> next Minor GC sees INDIRECT (+8 only) and retires fresh_old! */
        volatile uintptr_t pin_d = 0u;
        r2_build_dense_compact_thunk(&pin_d);
        scrub_stack_16kb();
        mlf_nursery_collect_for_test();
        mlf_nursery_remset_stats_for_test(&rem_c, &fr_c, NULL, NULL);
        if (!tenure_enabled) {
            require(fr_c >= 1u && rem_c < 64u, "dense-pinned compact THUNK must stay in remset_fresh_old");
        } else {
            require(rem_c < 64u, "dense-pinned compact THUNK must bound remset under tenuring");
        }
        r2_force_and_check_memo(g_roots[4], 352, 154, "dense compact THUNK result");
        scrub_stack_16kb();
        mlf_nursery_collect_for_test(); /* still pinned, but v->tag == INDIRECT retires container! */
        mlf_nursery_remset_stats_for_test(&rem_c, &fr_c, NULL, NULL);
        require(fr_c == 0u, "memoized dense compact THUNK must retire via INDIRECT +8-only path");
        pin_d = 0u;
        scrub_stack_16kb();
        mlf_nursery_collect_for_test();
        mlf_gc_collect();
        r2_force_and_check_memo(g_roots[4], 352, 154, "dense compact THUNK intact after Major");
        g_roots[4] = NULL;
    }

    /* 3. L2 N=2^20 huge ST array: bounded worklist (movable) & bounded remset (pinned & INDIRECT->pinned) */
    if (mlf_nursery_span != 0) {
        const size_t huge_n = (size_t)1u << 20; /* 1,048,576 slots = 8 MiB; 512 chunks of 2048 */
        size_t rem_c = 0u, fr_c = 0u, wl_cap = 0u;

        /* 3a. All movable: evac_worklist must stay chunk-bounded (never 262k!) */
        r2_build_huge_array_movable(huge_n);
        scrub_stack_16kb();
        mlf_nursery_collect_for_test();
        mlf_nursery_remset_stats_for_test(&rem_c, &fr_c, &wl_cap, NULL);
        require(fr_c == 0u && rem_c == 0u, "huge movable ST array must retire cleanly");
        require(wl_cap <= 16384u, "chunked drain must bound evac_worklist capacity on huge movable array");
        MlfValue *m0 = mlf_st_read_array(g_roots[5], mk_small(0));
        MlfValue *m_last = mlf_st_read_array(g_roots[5], mk_small((int64_t)(huge_n - 1u)));
        require(!is_nursery_addr(m0) && m0 == m_last &&
                rd_small(mlf_field(m0, 0)) == 11 && rd_small(mlf_field(m0, 1)) == 22,
                "huge movable ST array elements evacuated identically");
        g_roots[5] = NULL;
        mlf_gc_collect();

        /* 3b. All pinned (direct AND via movable INDIRECT -> pinned): dense fallback bounds remset! */
        for (int via_ind = 0; via_ind < 2; ++via_ind) {
            volatile uintptr_t pin_h = 0u;
            r2_build_huge_array_pinned(huge_n, via_ind, &pin_h);
            scrub_stack_16kb();
            mlf_nursery_collect_for_test();
            mlf_nursery_remset_stats_for_test(&rem_c, &fr_c, &wl_cap, NULL);
            if (!tenure_enabled) {
                require(fr_c >= 1u, "huge dense-pinned ST array must retain single FreshOld entry");
            }
            require(rem_c < 128u, "dense-pinned fallback must prevent N-slot remset_next blowup");
            require(wl_cap <= 16384u, "chunked drain must bound worklist on huge INDIRECT->pinned array");
            if (!tenure_enabled) {
                require(mlf_st_read_array(g_roots[6], mk_small(0)) == (MlfValue *)pin_h &&
                        mlf_st_read_array(g_roots[6], mk_small((int64_t)(huge_n - 1u))) == (MlfValue *)pin_h,
                        "huge dense-pinned elements stay valid");
            } else {
                require(mlf_force(mlf_st_read_array(g_roots[6], mk_small(0))) == (MlfValue *)pin_h &&
                        mlf_force(mlf_st_read_array(g_roots[6], mk_small((int64_t)(huge_n - 1u)))) == (MlfValue *)pin_h,
                        "huge dense-pinned elements stay valid under tenuring");
            }
            /* Duplicate registration: overwrite slot 0 with a nursery pointer while
             * dense-retained in remset_fresh_old (so cells[0] is BOTH in remset AND
             * remset_fresh_old), then overwrite with small int, unpin and converge. */
            {
                MlfValue *dup_v = mlf_constructor1(359, mk_small(777));
                mlf_st_write_array(g_roots[6], mk_small(0), dup_v);
                mlf_st_write_array(g_roots[6], mk_small(0), dup_v);
            }
            scrub_stack_16kb();
            mlf_nursery_collect_for_test();
            require(rd_small(mlf_field(mlf_st_read_array(g_roots[6], mk_small(0)), 0)) == 777,
                    "duplicate remset + remset_fresh_old slot must evacuate cleanly once");
            mlf_st_write_array(g_roots[6], mk_small(0), mk_small(999));
            pin_h = 0u;
            scrub_stack_16kb();
            mlf_nursery_collect_for_test();
            mlf_nursery_remset_stats_for_test(&rem_c, &fr_c, NULL, NULL);
            require(fr_c == 0u && rem_c == 0u, "unpinned huge ST array must converge to 0");
            MlfValue *v1 = mlf_st_read_array(g_roots[6], mk_small(1));
            MlfValue *vlast = mlf_st_read_array(g_roots[6], mk_small((int64_t)(huge_n - 1u)));
            require(rd_small(mlf_st_read_array(g_roots[6], mk_small(0))) == 999 &&
                    (tenure_enabled || !is_nursery_addr(v1)) &&
                    v1 == vlast && rd_small(mlf_field(mlf_force(v1), 0)) == 555,
                    "huge array overwrite + unpin evacuation verified");
            g_roots[6] = NULL;
            mlf_gc_collect();
        }

        /* 3c. Dead + live dense-pinned owners across Major GC with NO preceding Minor GC */
        volatile uintptr_t pin_dl = 0u;
        r2_build_dead_and_live_dense_arrays(&pin_dl);
        scrub_stack_16kb();
        mlf_nursery_collect_for_test(); /* both arrays survive as dense-pinned entries in remset_fresh_old */
        mlf_nursery_remset_stats_for_test(&rem_c, &fr_c, NULL, NULL);
        if (!tenure_enabled) {
            require(fr_c >= 2u, "both live and soon-dead dense arrays must be in remset_fresh_old");
        }
        g_roots[8] = NULL; /* drop dead dense-pinned owner; keep nursery flushed */
        scrub_stack_16kb();
        mlf_oldgen_collect_no_pre_minor_for_test();
        mlf_nursery_remset_stats_for_test(&rem_c, &fr_c, NULL, NULL);
        if (!tenure_enabled) {
            require(fr_c == 1u, "weak-prune must drop dead dense-pinned owner and keep live owner");
        } else {
            require(fr_c <= 1u, "weak-prune must drop dead dense-pinned owner under tenuring");
        }
        mlf_nursery_collect_for_test();
        require(rd_small(mlf_field(mlf_st_read_array(g_roots[7], mk_small(255)), 0)) == 888,
                "live dense-pinned owner survives no-pre-minor Major GC + Minor GC");
        pin_dl = 0u;
        scrub_stack_16kb();
        mlf_nursery_collect_for_test();
        mlf_nursery_remset_stats_for_test(&rem_c, &fr_c, NULL, NULL);
        require(fr_c == 0u && rem_c == 0u, "unpinned live dense array must converge to 0");
        mlf_gc_collect();
        require(rd_small(mlf_field(mlf_st_read_array(g_roots[7], mk_small(0)), 0)) == 888,
                "live dense-pinned owner survives final unpin + Major GC");
        g_roots[7] = NULL;
    }

    /* 4. C1 batch boundaries (31 / 32 / 33) + worklist growth past 2048/4096 */
    {
        static const size_t sizes[4] = { 31u, 32u, 33u, 4500u };
        for (size_t si = 0; si < 4u; ++si) {
            size_t n = sizes[si];
            MlfValue *holder = mlf_st_new_array(mk_small((int64_t)n), mk_small(0));
            g_roots[9] = holder;
            scrub_stack_16kb();
            mlf_nursery_collect_for_test(); /* ensure holder is Old-Gen */
            r2_build_batch_and_reorder_cases(n, g_roots[9]);
            scrub_stack_16kb();
            mlf_nursery_collect_for_test();
            for (size_t i = 0; i < n; ++i) {
                MlfValue *v = mlf_st_read_array(g_roots[9], mk_small((int64_t)i));
                if (mlf_nursery_span != 0) {
                    require(!is_nursery_addr(v) && mlf_field(v, 1) == v,
                            "batch/growth INDIRECT self-back-edge identity");
                }
                require(mlf_tag(v) == 360 && rd_small(mlf_field(v, 0)) == (int64_t)(1000 + i),
                        "batch/growth INDIRECT payload intact");
            }
            mlf_gc_collect();
            g_roots[9] = NULL;
        }
    }

    /* 5. C1 same-batch aliasing: same source, distinct sources->same target,
     *    direct-target + INDIRECT both orders, and 2-hop chain alongside inner hop */
    {
        MlfValue *holder = mlf_st_new_array(mk_small(11), mk_small(0));
        g_roots[9] = holder;
        scrub_stack_16kb();
        mlf_nursery_collect_for_test();
        r2_build_same_batch_aliasing(g_roots[9]);
        scrub_stack_16kb();
        size_t old_before = mlf_gc_total_alloc_bytes();
        mlf_nursery_collect_for_test();
        size_t old_delta = mlf_gc_total_alloc_bytes() - old_before;
        MlfValue *s[11];
        for (int i = 0; i < 11; ++i) s[i] = mlf_st_read_array(g_roots[9], mk_small(i));
        if (mlf_nursery_span != 0) {
            /* 5 distinct 2-field constructors (5 * 32 B = 160 B), 0 bytes for all 7 INDIRECTs! */
            require(old_delta == 160u, "same-batch aliasing must promote each target exact once (160B)");
            require(s[0] == s[1] && s[1] == s[2] && mlf_field(s[0], 1) == s[0], "same-source 3x alias");
            require(s[3] == s[4], "distinct-source same-target alias");
            require(s[5] == s[6], "direct-then-INDIRECT same-batch alias");
            require(s[7] == s[8], "INDIRECT-then-direct same-batch alias");
            require(s[9] == s[10], "2-hop + inner-hop same-batch alias");
        }
        require(rd_small(mlf_field(s[0], 0)) == 10 && rd_small(mlf_field(s[3], 0)) == 20 &&
                rd_small(mlf_field(s[5], 0)) == 30 && rd_small(mlf_field(s[7], 0)) == 40 &&
                rd_small(mlf_field(s[9], 0)) == 50, "same-batch aliasing payloads intact");
        mlf_gc_collect();
        g_roots[9] = NULL;
    }

    /* 6. C1 63 / 64 / 65 hop INDIRECT chains */
    {
        r2_build_hop_chains();
        scrub_stack_16kb();
        mlf_nursery_collect_for_test();
        if (mlf_nursery_span != 0) {
            require(!is_nursery_addr(g_roots[10]) && mlf_tag(g_roots[10]) == 366 &&
                    rd_small(mlf_field(g_roots[10], 0)) == 6300, "63-hop INDIRECT collapses directly");
        }
        require(rd_small(mlf_field(mlf_force(g_roots[10]), 0)) == 6300, "63-hop force value");
        require(rd_small(mlf_field(mlf_force(g_roots[11]), 0)) == 6400, "64-hop slow-cap force value");
        require(rd_small(mlf_field(mlf_force(g_roots[12]), 0)) == 6500, "65-hop slow-cap force value");
        mlf_gc_collect();
        g_roots[10] = g_roots[11] = g_roots[12] = NULL;
    }

    /* 7. C1 synchronous non-worklist entry (remset_tables SMALL_INT_TABLE + INT_TABLE) */
    {
        g_roots[13] = mlf_new_int_table();
        g_roots[14] = mlf_new_int_table();
        mlf_write_int_table(g_roots[14], mlf_box_int64(INT64_C(9223372036854775806)), mk_small(0)); /* force INT_TABLE */
        scrub_stack_16kb();
        mlf_nursery_collect_for_test(); /* promote both tables to Old-Gen */
        r2_insert_nursery_ints_into_tables(g_roots[13], g_roots[14]);
        scrub_stack_16kb();
        mlf_nursery_collect_for_test(); /* evacuates via synchronous remset_tables evacuate_value_ptr! */
        MlfValue *p_sm = mlf_read_int_table(g_roots[13], mk_small(1));
        MlfValue *p_bg = mlf_read_int_table(g_roots[14], mlf_box_int64(INT64_C(9223372036854775807)));
        if (mlf_nursery_span != 0) {
            require(!is_nursery_addr(p_sm) && !is_nursery_addr(p_bg),
                    "khash sync evacuate_value_ptr must evacuate nursery INTEGERs to Old-Gen");
        }
        require(mlf_truth(mlf_eq_int(p_sm, mlf_box_int64(INT64_C(9223372036854775801)))) &&
                mlf_truth(mlf_eq_int(p_bg, mlf_box_int64(INT64_C(9223372036854775802)))),
                "khash sync INTEGER payloads intact after Minor GC");
        mlf_gc_collect();
        require(mlf_truth(mlf_eq_int(mlf_read_int_table(g_roots[13], mk_small(1)),
                                     mlf_box_int64(INT64_C(9223372036854775801)))) &&
                mlf_truth(mlf_eq_int(mlf_read_int_table(g_roots[14], mlf_box_int64(INT64_C(9223372036854775807))),
                                     mlf_box_int64(INT64_C(9223372036854775802)))),
                "khash sync INTEGER payloads survive Major GC");
        g_roots[13] = g_roots[14] = NULL;
    }

    for (int i = 0; i < 32; ++i) g_roots[i] = NULL;
    mlf_gc_collect();
}

/* A direct Major GC must see the last object of a closed block and the
 * current cursor of a partially filled block. Each leaf is an exact multiple
 * of 2^16 outside the immediate integer range, held only via its parent. */
static NOINLINE void setup_block_end_roots(MlfValue *volatile *roots) {
    MlfValue *closed = mlf_box_int64(INT64_MAX - 65535);
    MlfValue *active = mlf_box_int64(INT64_MAX - 131071);
    mlf_nursery_collect_for_test();
    (void)mlf_constructor1(370, mk_small(0));
    char *block = mlf_nursery_fast.block_start;
    require(block != NULL, "expected active nursery block");
    while (mlf_nursery_fast.limit - mlf_nursery_fast.cursor > 16) {
        (void)mlf_constructor1(370, mk_small(0));
    }
    roots[0] = mlf_constructor1(371, closed);
    require(mlf_nursery_fast.cursor == mlf_nursery_fast.limit, "closed block ends exactly at limit");
    roots[1] = mlf_constructor1(372, active);
    require(mlf_nursery_fast.block_start != block &&
            mlf_nursery_fast.cursor == mlf_nursery_fast.block_start + 16,
            "next block has one live constructor");
}

static NOINLINE void test36_major_at_block_boundary(void) {
    if (!mlf_nursery_span) return;
    MlfValue *volatile roots[2];
    setup_block_end_roots(roots);
    scrub_stack_16kb();
    mlf_oldgen_collect_no_pre_minor_for_test();
    require(mlf_int_to_double(mlf_field(roots[0], 0)) == (double)(INT64_MAX - 65535),
            "last closed-block edge retains old leaf");
    require(mlf_int_to_double(mlf_field(roots[1], 0)) == (double)(INT64_MAX - 131071),
            "active cursor edge retains old leaf");
}

/* Fill the next unused region with nonzero bytes so a skipped capture
 * pair or uncleared odd padding cannot pass on fresh zero-filled pages.
 * Keep a guard in the next granule to detect a last store past the end. */
static NOINLINE void test37_compact_capture_ranges(void) {
    for (size_t n = 1; n <= 33; ++n) {
        size_t aligned = (16u + n * 8u + 15u) & ~(size_t)15u;
        for (int closure = 0; closure <= 1; ++closure) {
            char *cursor = mlf_nursery_fast.cursor;
            if (mlf_nursery_span &&
                (!cursor || (size_t)(mlf_nursery_fast.limit - cursor) < aligned + 16u)) {
                mlf_nursery_collect_for_test();
                (void)mlf_constructor1(373, mk_small(1));
                cursor = mlf_nursery_fast.cursor;
            }
            if (cursor) {
                require((size_t)(mlf_nursery_fast.limit - cursor) >= aligned + 16u,
                        "compact test needs a fresh nursery block");
                memset(cursor, 0xa5, aligned + 16u);
            }
            MlfValue *v = closure ? mlf_closure_new(pr_r1_dummy_cb, n)
                                  : mlf_thunk_new(pr_r1_dummy_cb, n);
            void *raw = untag_val(v);
            require(((uintptr_t)v & 15u) == (closure ? 8u : 0u), "compact pointer tag");
            require(rd_u64_at(raw, 0) == pack_v10_obj_hdr(closure ? 5u : 3u, (uint16_t)n),
                    "compact capture count and header");
            MlfCode code;
            memcpy(&code, (char *)raw + 8u, sizeof code);
            require(code == pr_r1_dummy_cb, "compact code pointer");
            for (size_t j = 0; j < n; ++j) {
                require(rd_ptr_at(raw, 16u + j * 8u) == NULL, "compact capture must be clear");
                compact_slot_set(raw, j, mk_small((int64_t)j));
            }
            if (cursor) {
                require(raw == cursor && mlf_nursery_fast.cursor == cursor + aligned,
                        "compact allocation must consume exactly its rounded size");
                if (n & 1u) require(rd_u64_at(raw, aligned - 8u) == 0u, "compact odd padding");
                for (size_t j = 0; j < 16u; ++j)
                    require((unsigned char)cursor[aligned + j] == 0xa5u, "compact guard overwritten");
            }
        }
    }
}

static NOINLINE void test38_remembered_array_window(void) {
    if (!mlf_nursery_span) return;
    MlfValue *array = mlf_st_new_array(mk_small(9), mk_small(0));
    MlfValue *first = mlf_constructor1(374, mk_small(7));
    MlfValue *second = mlf_constructor1(374, mk_small(9));
    require(is_nursery_addr(first) && is_nursery_addr(second), "expected nursery array entries");
    size_t before, after;
    mlf_nursery_remset_stats_for_test(&before, NULL, NULL, NULL);
    for (int i = 0; i < 8; ++i) mlf_st_write_array(array, mk_small(i), first);
    mlf_st_write_array(array, mk_small(0), second);
    mlf_nursery_remset_stats_for_test(&after, NULL, NULL, NULL);
    require(after == before + 8u, "remember each slot once in the recent window");
    mlf_st_write_array(array, mk_small(8), first);
    mlf_st_write_array(array, mk_small(0), second);
    mlf_nursery_remset_stats_for_test(&after, NULL, NULL, NULL);
    require(after == before + 10u, "remember the slot again outside the recent window");
    mlf_nursery_collect_for_test();
    for (int i = 0; i < 9; ++i) {
        MlfValue *entry = mlf_st_read_array(array, mk_small(i));
        require(rd_small(mlf_field(entry, 0)) == (i ? 7 : 9), "remember the last write per slot");
    }
}

static NOINLINE void setup_inline_byte_arrays_in_roots(void) {
    /* Advance past any nursery block shared with caller stack locals so b0/b61/b256
     * land in a fresh block that is guaranteed unpinned after this frame returns. */
    churn_nursery(512);
    MlfValue *b0 = mlf_new_array(35, mk_small(0), mk_small(0));
    MlfValue *b61 = mlf_new_array(35, mk_small(61), mk_small(0x41));
    MlfValue *b256 = mlf_new_array(35, mk_small(256), mk_small(0x5A));
    MlfValue *b257 = mlf_new_array(35, mk_small(257), mk_small(0x6B));
    MlfValue *bs = mlf_bytes_from_string(mlf_string("ACGTUMRWSYKVHDBN", 16));

    if (mlf_nursery_span != 0) {
        require(test_in_nursery(b0), "0B BYTE_ARRAY should allocate in nursery");
        require(rd_ptr_at(untag_val(b0), 16) == (char *)untag_val(b0) + 32,
                "0B BYTE_ARRAY should use Nursery BYTE_ARRAY_INLINE");
        require(rd_u64_at(untag_val(b0), 24) == 0u, "0B BYTE_ARRAY_INLINE word 3 must be zero");
        require(*(unsigned char *)rd_ptr_at(untag_val(b0), 16) == 0u, "0B BYTE_ARRAY_INLINE sentinel byte");

        require(test_in_nursery(b61), "61B BYTE_ARRAY should allocate in nursery");
        require(rd_ptr_at(untag_val(b61), 16) == (char *)untag_val(b61) + 32,
                "61B BYTE_ARRAY should use Nursery BYTE_ARRAY_INLINE");
        require(rd_u64_at(untag_val(b61), 24) == 0u, "61B BYTE_ARRAY_INLINE word 3 must be zero");

        require(test_in_nursery(b256), "256B boundary BYTE_ARRAY should allocate in nursery");
        require(rd_ptr_at(untag_val(b256), 16) == (char *)untag_val(b256) + 32,
                "256B boundary BYTE_ARRAY should use Nursery BYTE_ARRAY_INLINE");
        require(rd_u64_at(untag_val(b256), 24) == 0u, "256B BYTE_ARRAY_INLINE word 3 must be zero");

        require(!test_in_nursery(b257), "257B BYTE_ARRAY must allocate in old-gen");
        require(rd_ptr_at(untag_val(b257), 16) != (char *)untag_val(b257) + 32,
                "257B BYTE_ARRAY must NOT use Nursery BYTE_ARRAY_INLINE");

        require(test_in_nursery(bs), "16B byteArrayFromString should allocate in nursery");
        require(rd_ptr_at(untag_val(bs), 16) == (char *)untag_val(bs) + 32,
                "16B byteArrayFromString should use Nursery BYTE_ARRAY_INLINE");
    }

    /* Mutate b61 and b256 via WRITE_BYTE_ARRAY before promotion. */
    require(mlf_run(mlf_prim3(37, b61, mk_small(0), mk_small(0x11)), 1) == 0, "pre-promo write b61[0]");
    require(mlf_run(mlf_prim3(37, b61, mk_small(60), mk_small(0xEE)), 1) == 0, "pre-promo write b61[60]");
    require(mlf_run(mlf_prim3(37, b256, mk_small(255), mk_small(0x77)), 1) == 0, "pre-promo write b256[255]");

    g_roots[20] = b0;
    g_roots[21] = b61;
    g_roots[22] = b256;
    g_roots[23] = b257;
    g_roots[24] = b61; /* Aliased root to verify mutable identity across promotion. */
    g_roots[25] = bs;
}

static NOINLINE uintptr_t build_interior_byte_array_slot(int root_idx, size_t len, uint8_t fill,
                                                         size_t pin_offset, uintptr_t *out_masked) {
    churn_nursery(512);
    MlfValue *ba = mlf_new_array(35, mk_small((int64_t)len), mk_small(fill));
    g_roots[root_idx] = ba;
    *out_masked = ((uintptr_t)ba) ^ k_r1_ptr_mask;
    return (uintptr_t)((unsigned char *)rd_ptr_at(untag_val(ba), 16) + pin_offset);
}

static NOINLINE uintptr_t build_one_past_adjacent_byte_array_slot(int ba_root_idx, int next_root_idx,
                                                                  uintptr_t *out_ba_masked,
                                                                  uintptr_t *out_next_masked) {
    if (mlf_nursery_span != 0) {
        if (!mlf_nursery_fast.block_start ||
            (size_t)(mlf_nursery_fast.limit - mlf_nursery_fast.cursor) < 96u) {
            /* Open a fresh nursery block so ba (64B) and next (16B) sit strictly adjacent. */
            (void)mlf_new_array(35, mk_small(96), mk_small(0));
        }
    }
    MlfValue *ba = mlf_new_array(35, mk_small(32), mk_small(0x44));
    MlfValue *next = mlf_constructor1(393, mk_small(777));
    uintptr_t one_past = (uintptr_t)((unsigned char *)rd_ptr_at(untag_val(ba), 16) + 32u);
    if (mlf_nursery_span != 0) {
        require((uintptr_t)untag_val(next) == one_past,
                "next nursery object must start exactly at 32B BYTE_ARRAY_INLINE one-past address");
    }
    g_roots[ba_root_idx] = ba;
    g_roots[next_root_idx] = next;
    *out_ba_masked = ((uintptr_t)ba) ^ k_r1_ptr_mask;
    *out_next_masked = ((uintptr_t)next) ^ k_r1_ptr_mask;
    return one_past;
}

static NOINLINE void pin_interior_and_mutate_byte_array(void) {
    /* Pin a 61B BYTE_ARRAY_INLINE ONLY via an interior byte pointer (cells + 37)
     * and a 32B BYTE_ARRAY_INLINE ONLY via its one-past pointer (cells + 32, which
     * lands on an exact 16B granule boundary coinciding with the immediately
     * following nursery object's start address). Returning those addresses by value
     * + scrubbing the callee frame guarantees no base MlfValue* lingers on stack. */
    uintptr_t b61_masked = 0u, b32_masked = 0u, next_masked = 0u;
    volatile uintptr_t inner_addr = build_interior_byte_array_slot(26, 61u, 0x33u, 37u, &b61_masked);
    volatile uintptr_t one_past_addr = build_one_past_adjacent_byte_array_slot(27, 29, &b32_masked, &next_masked);
    scrub_stack_16kb();

    /* Minor GC #1 -> BLOCK_PINNED; interior and one-past pointers must keep ba, b32,
     * and the adjacent next object starting at one_past_addr in place. */
    mlf_nursery_collect_for_test();
    if (mlf_nursery_span != 0) {
        require(test_in_nursery(g_roots[26]), "interior-pinned 61B BYTE_ARRAY_INLINE must remain in nursery");
        require(r1_matches_masked_ptr(g_roots[26], b61_masked, k_r1_ptr_mask),
                "interior-pinned 61B BYTE_ARRAY_INLINE must not move");
        require(test_in_nursery(g_roots[27]), "one-past-pinned 32B BYTE_ARRAY_INLINE must remain in nursery");
        require(r1_matches_masked_ptr(g_roots[27], b32_masked, k_r1_ptr_mask),
                "one-past-pinned 32B BYTE_ARRAY_INLINE must not move");
        require(test_in_nursery(g_roots[29]), "adjacent next object at one-past start must remain in nursery");
        require(r1_matches_masked_ptr(g_roots[29], next_masked, k_r1_ptr_mask),
                "adjacent next object at one-past start must not move");
    }
    require(mlf_tag(g_roots[29]) == 393 && rd_small(mlf_field(g_roots[29], 0)) == 777,
            "adjacent next object intact after Minor GC");
    /* Mutate while pinned in nursery and verify through interior pointer + Major GC. */
    require(mlf_run(mlf_prim3(37, g_roots[26], mk_small(37), mk_small(0xAB)), 1) == 0,
            "pinned interior write b61[37]");
    require(*(unsigned char *)inner_addr == 0xABu, "interior pointer must observe pinned BYTE_ARRAY_INLINE write");
    require(mlf_run(mlf_prim3(37, g_roots[27], mk_small(31), mk_small(0xCD)), 1) == 0,
            "pinned one-past write b32[31]");
    require(*((unsigned char *)one_past_addr - 1) == 0xCDu, "one-past-1 must observe pinned BYTE_ARRAY_INLINE write");
    require(mlf_tag(g_roots[29]) == 393 && rd_small(mlf_field(g_roots[29], 0)) == 777,
            "adjacent next object uncorrupted by b32[31] write");

    /* Major GC while BLOCK_PINNED (exercises old_trace_nursery_block -> old_mark_raw_leaf). */
    mlf_gc_collect();
    require(*(unsigned char *)inner_addr == 0xABu && *((unsigned char *)one_past_addr - 1) == 0xCDu,
            "pinned BYTE_ARRAY_INLINE after Major GC");
    require(mlf_tag(g_roots[29]) == 393 && rd_small(mlf_field(g_roots[29], 0)) == 777,
            "adjacent next object intact after pinned Major GC");

    /* Minor GC #2 (tenure streak) + Major GC while BLOCK_TENURED. */
    mlf_nursery_collect_for_test();
    mlf_gc_collect();
    require(*(unsigned char *)inner_addr == 0xABu && *((unsigned char *)one_past_addr - 1) == 0xCDu,
            "tenured BYTE_ARRAY_INLINE after Major GC");
    require(mlf_tag(g_roots[29]) == 393 && rd_small(mlf_field(g_roots[29], 0)) == 777,
            "adjacent next object intact after tenured Major GC");
    require(mlf_run(mlf_prim3(37, g_roots[26], mk_small(37), mk_small(0xBC)), 1) == 0,
            "tenured write b61[37]");
    require(*(unsigned char *)inner_addr == 0xBCu, "interior pointer must observe tenured BYTE_ARRAY_INLINE write");
}

static NOINLINE void setup_unpinned_canary(int root_idx) {
    /* A conservative word equal to the nursery base can pin the first
     * allocation. Keep the promotion canary off that boundary. */
    (void)mlf_constructor1(392, mk_small(0));
    g_roots[root_idx] = mlf_constructor1(391, mk_small(12345));
}

static NOINLINE int root_in_nursery(int root_idx) {
    MlfValue *v = g_roots[root_idx];
    return v != NULL && test_in_nursery(v);
}

static NOINLINE void pin_once_mutate_then_release_byte_array(void) {
    churn_nursery(512);
    MlfValue *volatile pinned = mlf_new_array(35, mk_small(61), mk_small(0x22));
    g_roots[28] = pinned;
    mlf_nursery_collect_for_test();
    if (mlf_nursery_span != 0) {
        require(test_in_nursery(g_roots[28]), "single-minor pinned BYTE_ARRAY_INLINE stays in nursery");
    }
    require(mlf_run(mlf_prim3(37, g_roots[28], mk_small(19), mk_small(0x99)), 1) == 0,
            "mutate BYTE_ARRAY_INLINE while pinned");
    pinned = NULL;
}

static MlfValue *ba_eq_left_thunk_cb(MlfEnv *env, MlfValue *ignored) {
    (void)env;
    (void)ignored;
    return mlf_bytes_from_string(mlf_string("cross-gc-byte-array-equal-probe", 31));
}

static MlfValue *ba_eq_right_gc_thunk_cb(MlfEnv *env, MlfValue *ignored) {
    (void)env;
    (void)ignored;
    churn_nursery(40000);
    mlf_nursery_collect_for_test();
    mlf_gc_collect();
    return mlf_bytes_from_string(mlf_string("cross-gc-byte-array-equal-probe", 31));
}

static MlfValue *ba_eq_check_cb(MlfEnv *env, MlfValue *res) {
    (void)env;
    require(mlf_truth(res) == 1, "cross-GC BYTE_ARRAY_EQUAL on Nursery BYTE_ARRAY_INLINE must be True");
    return mlf_prim1(0, mlf_constructor(1, 0));
}

#if !defined(_WIN32) && !defined(MLF_ALLOCATION_AUDIT)
static MlfValue *mixed_getline_check_cb(MlfEnv *env, MlfValue *res) {
    (void)env;
    const char *bytes = (const char *)rd_ptr_at(untag_val(res), 16);
    require(rd_small(mlf_string_utf8_length(res)) == 15 &&
            memcmp(bytes, "mixed-text-line", 15) == 0,
            "mixed GET_LINE after mlf_get_byte_line must stay coherent on stdin");
    return mlf_prim1(0, mlf_constructor(1, 0));
}
#endif

static NOINLINE void test39_byte_array_inline_pin_promote_and_mutate(void) {
    /* 1. Unpinned promotion split + aliased mutable identity + Major GC survival */
    setup_inline_byte_arrays_in_roots();
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    churn_nursery(40000);
    mlf_nursery_collect_for_test();

    MlfValue *p0 = g_roots[20];
    MlfValue *p61 = g_roots[21];
    MlfValue *p256 = g_roots[22];
    MlfValue *p257 = g_roots[23];
    MlfValue *p61_alias = g_roots[24];
    MlfValue *ps = g_roots[25];

    require(p61 == p61_alias, "aliased promoted BYTE_ARRAY_INLINE must preserve mutable identity");
    require(!test_in_nursery(p0) && !test_in_nursery(p61) &&
            !test_in_nursery(p256) && !test_in_nursery(ps),
            "promoted BYTE_ARRAY_INLINE must move to old-gen");
    unsigned char *c0 = (unsigned char *)rd_ptr_at(untag_val(p0), 16);
    unsigned char *c61 = (unsigned char *)rd_ptr_at(untag_val(p61), 16);
    unsigned char *c256 = (unsigned char *)rd_ptr_at(untag_val(p256), 16);
    unsigned char *c257 = (unsigned char *)rd_ptr_at(untag_val(p257), 16);
    unsigned char *cs = (unsigned char *)rd_ptr_at(untag_val(ps), 16);
    require(c0 && !test_in_nursery(c0) && c0 != (unsigned char *)untag_val(p0) + 32 && c0[0] == 0u,
            "promoted 0B BYTE_ARRAY_INLINE must split non-NULL zero sentinel into SPAN_RAW");
    require(!test_in_nursery(c61) && c61 != (unsigned char *)untag_val(p61) + 32,
            "promoted 61B BYTE_ARRAY_INLINE must split cells out of header");
    require(!test_in_nursery(c256) && c256 != (unsigned char *)untag_val(p256) + 32,
            "promoted 256B BYTE_ARRAY_INLINE must split cells out of header");
    require(!test_in_nursery(cs) && cs != (unsigned char *)untag_val(ps) + 32,
            "promoted byteArrayFromString must split cells out of header");
    require(rd_u64_at(untag_val(p0), 24) == 0u && rd_u64_at(untag_val(p61), 24) == 0u &&
            rd_u64_at(untag_val(p256), 24) == 0u,
            "promoted BYTE_ARRAY old-gen word 3 must be zero");
    require(c61[0] == 0x11u && c61[1] == 0x41u && c61[60] == 0xEEu,
            "promoted 61B BYTE_ARRAY_INLINE must preserve pre-promotion writes");
    require(c256[0] == 0x5Au && c256[255] == 0x77u,
            "promoted 256B BYTE_ARRAY_INLINE must preserve pre-promotion writes");
    require(c257[0] == 0x6Bu && c257[256] == 0x6Bu, "257B heap BYTE_ARRAY contents");
    require(memcmp(cs, "ACGTUMRWSYKVHDBN", 16) == 0, "promoted byteArrayFromString contents");

    /* Mutate post-promotion via p61, verify alias + churn raw heap + Major GC survival. */
    require(mlf_run(mlf_prim3(37, p61, mk_small(30), mk_small(0x55)), 1) == 0, "post-promo write p61[30]");
    require(((unsigned char *)rd_ptr_at(untag_val(p61_alias), 16))[30] == 0x55u,
            "alias must observe post-promotion write");
    for (int r = 0; r < 64; ++r) {
        (void)mlf_new_array(35, mk_small(4096), mk_small(0xCC));
    }
    mlf_gc_collect();
    mlf_gc_collect();
    require(c0[0] == 0u && c61[0] == 0x11u && c61[30] == 0x55u && c61[60] == 0xEEu &&
            c256[255] == 0x77u && c257[256] == 0x6Bu &&
            memcmp(cs, "ACGTUMRWSYKVHDBN", 16) == 0,
            "promoted BYTE_ARRAY SPAN_RAW buffers must survive Major GC");

    /* 2. Pinned interior / one-past pointer + mutation across Minor & Major GC & tenuring */
    pin_interior_and_mutate_byte_array();
    require(((unsigned char *)rd_ptr_at(untag_val(g_roots[26]), 16))[37] == 0xBCu,
            "tenured 61B BYTE_ARRAY_INLINE retained writes");
    require(((unsigned char *)rd_ptr_at(untag_val(g_roots[27]), 16))[31] == 0xCDu,
            "tenured 32B BYTE_ARRAY_INLINE retained writes");

    /* 3. Pin -> mutate -> unpin -> promote -> mutate -> Major GC */
    pin_once_mutate_then_release_byte_array();
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    require(!test_in_nursery(g_roots[28]), "unpinned BYTE_ARRAY_INLINE must promote to old-gen");
    unsigned char *c28 = (unsigned char *)rd_ptr_at(untag_val(g_roots[28]), 16);
    require(!test_in_nursery(c28) && c28 != (unsigned char *)untag_val(g_roots[28]) + 32,
            "unpinned promoted BYTE_ARRAY_INLINE must split cells into SPAN_RAW");
    require(c28[0] == 0x22u && c28[19] == 0x99u && c28[60] == 0x22u,
            "unpinned promoted BYTE_ARRAY_INLINE must preserve pinned-phase mutations");
    require(mlf_run(mlf_prim3(37, g_roots[28], mk_small(40), mk_small(0x88)), 1) == 0,
            "post-unpin-promote write");
    mlf_gc_collect();
    require(c28[19] == 0x99u && c28[40] == 0x88u, "post-unpin-promote write survived Major GC");

    /* 4. Cross-GC mlf_bytes_from_string (Nursery STRING_INLINE input forced across
     *    a genuine Minor GC triggered INSIDE alloc_byte_array_storage_inline)
     *    and cross-GC BYTE_ARRAY_EQUAL */
    {
        static const char k_str2ba[201] =
            "mlf-nursery-str-to-bytes-0123456789abcdef-MLF-BYTE-ARRAY-INLINE-"
            "cross-minor-gc-boundary-canary-ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456"
            "789-abcdefghijklmnopqrstuvwxyz-!@#$%^&*()-0123456789abcdefghijklm1234567";
        const size_t plen = 200u; /* 32B header + 200B/201B payload -> 240B aligned */
        g_roots[29] = NULL;
        if (mlf_nursery_span != 0) {
            mlf_nursery_collect_for_test();
            size_t blk_sz = 0u;
            mlf_nursery_geometry_for_test(&blk_sz, NULL, NULL, NULL);
            size_t max_blocks = ((size_t)mlf_nursery_span / blk_sz) * 8u + 128u;
            size_t minor_gc_hits = 0u;
            for (size_t blk_step = 0u; blk_step < max_blocks && minor_gc_hits < 2u; ++blk_step) {
                if (!root_in_nursery(29)) {
                    setup_unpinned_canary(29);
                    scrub_stack_16kb();
                    require(root_in_nursery(29), "test39 canary must allocate in nursery");
                }
                MlfValue *s = mlf_string(k_str2ba, plen);
                if (!root_in_nursery(29)) {
                    setup_unpinned_canary(29);
                    scrub_stack_16kb();
                    s = mlf_string(k_str2ba, plen);
                }
                require(root_in_nursery(29), "test39 canary must remain in nursery before conversion");
                require(test_in_nursery(s) && rd_ptr_at(untag_val(s), 16) == (char *)untag_val(s) + 32,
                        "test39 source string must be Nursery STRING_INLINE");
                char *blk = mlf_nursery_fast.block_start;
                /* Pad active block to <240B remaining without switching blocks so
                 * mlf_bytes_from_string(s) is guaranteed to enter nursery_alloc_slow. */
                while (mlf_nursery_fast.block_start == blk &&
                       (size_t)(mlf_nursery_fast.limit - mlf_nursery_fast.cursor) >= 240u) {
                    size_t rem = (size_t)(mlf_nursery_fast.limit - mlf_nursery_fast.cursor);
                    if (rem >= 480u) {
                        (void)mlf_new_array(35, mk_small(200), mk_small(0x12));
                    } else {
                        (void)mlf_constructor1(392, mk_small(0));
                    }
                }
                require(mlf_nursery_fast.block_start == blk &&
                        (size_t)(mlf_nursery_fast.limit - mlf_nursery_fast.cursor) < 240u,
                        "test39 failed to position active block at <240B boundary");
                uint64_t promo_pre = mlf_nursery_promoted_bytes_for_test();
                MlfValue *ba = mlf_bytes_from_string(s);
                require(memcmp(rd_ptr_at(untag_val(ba), 16), k_str2ba, plen) == 0,
                        "mlf_bytes_from_string cross-minor-GC mismatch");
                if (!root_in_nursery(29)) {
                    require(mlf_nursery_promoted_bytes_for_test() > promo_pre,
                            "minor GC inside mlf_bytes_from_string must evacuate unpinned canary");
                    require(mlf_tag(g_roots[29]) == 391 && rd_small(mlf_field(g_roots[29], 0)) == 12345,
                            "test39 evacuated canary corrupted");
                    ++minor_gc_hits;
                }
            }
            require(minor_gc_hits >= 2u,
                    "mlf_bytes_from_string boundary loop must genuinely trigger minor GC");
            g_roots[29] = NULL;
        } else {
            for (int i = 0; i < 16; ++i) {
                MlfValue *s = mlf_string(k_str2ba, plen);
                MlfValue *ba = mlf_bytes_from_string(s);
                require(memcmp(rd_ptr_at(untag_val(ba), 16), k_str2ba, plen) == 0,
                        "mlf_bytes_from_string non-nursery mismatch");
            }
        }
    }
    MlfValue *eq_act = mlf_prim2(1,
                                 mlf_prim2(137,
                                           mlf_thunk(ba_eq_left_thunk_cb, NULL),
                                           mlf_thunk(ba_eq_right_gc_thunk_cb, NULL)),
                                 mlf_closure(ba_eq_check_cb, NULL));
    require(mlf_run(eq_act, 1) == 0, "cross-GC BYTE_ARRAY_EQUAL action failed");

#if !defined(_WIN32) && !defined(MLF_ALLOCATION_AUDIT)
    /* 5. mlf_get_byte_line(): 61B & 256B & no-NL tail lines in Nursery BYTE_ARRAY_INLINE,
     *    mixed GET_LINE (read_line/getline) coherence on FILE *stdin, 257B in Old-Gen,
     *    and EOF 0B in Nursery BYTE_ARRAY_INLINE, all surviving Minor + Major GC. */
    {
        FILE *tmp = tmpfile();
        require(tmp != NULL, "test39 get_byte_line tmpfile");
        char l61[61], l256[256], l257[257];
        const char lmix[] = "mixed-text-line\n";
        const char ltail[] = "tail-no-nl";
        memset(l61, 'A', sizeof l61); l61[0] = '>'; l61[60] = '\n';
        memset(l256, 'C', sizeof l256); l256[0] = 'S'; l256[255] = '\n';
        memset(l257, 'G', sizeof l257); l257[0] = 'L'; l257[256] = '\n';
        require(fwrite(l61, 1, sizeof l61, tmp) == sizeof l61 &&
                fwrite(lmix, 1, sizeof lmix - 1u, tmp) == sizeof lmix - 1u &&
                fwrite(l256, 1, sizeof l256, tmp) == sizeof l256 &&
                fwrite(l257, 1, sizeof l257, tmp) == sizeof l257 &&
                fwrite(ltail, 1, sizeof ltail - 1u, tmp) == sizeof ltail - 1u,
                "test39 write tmpfile");
        rewind(tmp);
        int saved_in = dup(fileno(stdin));
        require(saved_in >= 0 && dup2(fileno(tmp), fileno(stdin)) >= 0, "test39 dup2 stdin");
        clearerr(stdin);
        MlfValue *r61 = mlf_get_byte_line();
        require(mlf_run(mlf_prim2(1, mlf_primitive(4), mlf_closure(mixed_getline_check_cb, NULL)), 1) == 0,
                "test39 mixed GET_LINE failed");
        MlfValue *r256 = mlf_get_byte_line();
        MlfValue *r257 = mlf_get_byte_line();
        MlfValue *rtail = mlf_get_byte_line();
        MlfValue *reof = mlf_get_byte_line();
        if (mlf_nursery_span != 0) {
            require(test_in_nursery(r61) && rd_ptr_at(untag_val(r61), 16) == (char *)untag_val(r61) + 32,
                    "61B get_byte_line should use Nursery BYTE_ARRAY_INLINE");
            require(test_in_nursery(r256) && rd_ptr_at(untag_val(r256), 16) == (char *)untag_val(r256) + 32,
                    "256B get_byte_line should use Nursery BYTE_ARRAY_INLINE");
            require(!test_in_nursery(r257) && rd_ptr_at(untag_val(r257), 16) != (char *)untag_val(r257) + 32,
                    "257B get_byte_line must allocate in old-gen");
            require(test_in_nursery(rtail) && rd_ptr_at(untag_val(rtail), 16) == (char *)untag_val(rtail) + 32,
                    "no-NL tail get_byte_line should use Nursery BYTE_ARRAY_INLINE");
            require(test_in_nursery(reof) && rd_ptr_at(untag_val(reof), 16) == (char *)untag_val(reof) + 32,
                    "0B EOF get_byte_line should use Nursery BYTE_ARRAY_INLINE");
        }
        mlf_nursery_collect_for_test();
        mlf_gc_collect();
        require(memcmp(rd_ptr_at(untag_val(r61), 16), l61, sizeof l61) == 0, "61B get_byte_line data");
        require(memcmp(rd_ptr_at(untag_val(r256), 16), l256, sizeof l256) == 0, "256B get_byte_line data");
        require(memcmp(rd_ptr_at(untag_val(r257), 16), l257, sizeof l257) == 0, "257B get_byte_line data");
        require(rd_u64_at(untag_val(rtail), 8) == sizeof ltail - 1u &&
                memcmp(rd_ptr_at(untag_val(rtail), 16), ltail, sizeof ltail - 1u) == 0,
                "no-NL tail get_byte_line data");
        require(rd_u64_at(untag_val(reof), 8) == 0u &&
                *(unsigned char *)rd_ptr_at(untag_val(reof), 16) == 0u, "0B EOF get_byte_line sentinel");
        require(dup2(saved_in, fileno(stdin)) >= 0 && !close(saved_in), "test39 restore stdin");
        clearerr(stdin);
        require(!fclose(tmp), "test39 close tmpfile");
    }
#endif

    /* 6. Short-lived 61B BYTE_ARRAY_INLINE churn must die in nursery (near-zero promotion). */
    g_roots[20] = g_roots[21] = g_roots[22] = g_roots[23] = NULL;
    g_roots[24] = g_roots[25] = g_roots[26] = g_roots[27] = g_roots[28] = g_roots[29] = NULL;
    mlf_nursery_collect_for_test();
    uint64_t promo_before = mlf_nursery_promoted_bytes_for_test();
    for (int i = 0; i < 100000; ++i) {
        MlfValue *tmp_ba = mlf_new_array(35, mk_small(61), mk_small(i & 0xFF));
        (void)tmp_ba;
    }
    mlf_nursery_collect_for_test();
    uint64_t promo_after = mlf_nursery_promoted_bytes_for_test();
    if (mlf_nursery_span != 0) {
        /* 100k * 96B = 9.6 MB of short-lived byte arrays; promotion must be tiny (< 64 KiB). */
        require(promo_after - promo_before < 65536u,
                "short-lived 61B BYTE_ARRAY_INLINE churn must die in nursery without promoting");
    }
}

/* --- Test 40: #495 Phase 1A Major-GC Old-Gen INDIRECT parent-slot short-circuiting --- */
static MlfValue *t40_const_thunk_cb(MlfEnv *env, MlfValue *arg) {
    (void)arg;
    return (MlfValue *)rd_ptr_at(env, 8u);
}

static MlfValue *t40_single_cap_closure_cb(MlfEnv *env, MlfValue *arg) {
    (void)arg;
    MlfValue *v = NULL;
    memcpy(&v, &env, sizeof v);
    return mlf_force(v);
}

static MlfValue *t40_large_imm_thunk_cb(MlfEnv *env, MlfValue *arg) {
    (void)arg;
    return (MlfValue *)rd_ptr_at(env, 8u);
}

static MlfValue *t40_compact_closure_cb(MlfEnv *env, MlfValue *arg) {
    (void)arg;
    return mlf_force((MlfValue *)rd_ptr_at(env, 8u));
}

static MlfValue *t40_busy_thunk_target;
static MlfValue *t40_busy_thunk_self_parent;
static MlfValue *t40_busy_thunk_ind_parent;
static MlfValue *t40_busy_thunk_orig;
static MlfValue *t40_busy_thunk_outer;
static int t40_busy_callback_ran;

static MlfValue *t40_busy_outer_thunk_cb(MlfEnv *env, MlfValue *arg) {
    (void)arg;
    return (MlfValue *)rd_ptr_at(env, 8u);
}

static MlfValue *t40_busy_gc_thunk_cb(MlfEnv *env, MlfValue *arg) {
    (void)arg;
    /* Currently executing thunk cell is tag == BUSY (1) with compact capture env->slots[0]
     * and non-NULL BUSY.as.indirect pointing to enclosing BUSY outer thunk.
     * Trigger Major GC mid-force:
     *  - Direct parent -> BUSY must NOT rewrite BUSY or follow BUSY.as.indirect.
     *  - Ind -> BUSY may collapse Ind to BUSY (base + 0), stopping at BUSY.
     *  - Compact capture slot inside BUSY pointing to an Old-Gen INDIRECT collapses to target. */
    MlfValue *th = t40_busy_thunk_orig;
    require((((uintptr_t)th & 15u) == 0u) && (uint8_t)rd_u64_at(untag_val(th), 0u) == 1u,
            "t40 BUSY thunk must have tag==1 mid-force");
    require(rd_ptr_at(untag_val(th), 8u) == (void *)t40_busy_thunk_outer &&
            t40_busy_thunk_outer != NULL,
            "t40 BUSY.as.indirect must hold non-NULL outer BUSY predecessor");
    mlf_gc_collect();
    require(mlf_field(t40_busy_thunk_self_parent, 0) == th,
            "t40 direct parent of BUSY must stay pointing to BUSY");
    require((uint8_t)rd_u64_at(untag_val(th), 0u) == 1u,
            "t40 BUSY tag must remain intact across Major GC");
    require(rd_ptr_at(untag_val(th), 8u) == (void *)t40_busy_thunk_outer,
            "t40 BUSY.as.indirect predecessor link must stay intact across Major GC");
    require(mlf_field(t40_busy_thunk_ind_parent, 0) == th,
            "t40 Ind->BUSY must collapse to BUSY (base+0) without chasing BUSY.as.indirect");
    MlfValue *cap = (MlfValue *)rd_ptr_at(env, 8u);
    require(cap == t40_busy_thunk_target && (((uintptr_t)cap & 15u) == 8u),
            "t40 BUSY compact capture INDIRECT must short-circuit to WHNF target");
    t40_busy_callback_ran = 1;
    return cap;
}

static NOINLINE void t40_build_multihop_and_all_parents(void) {
    /* 1. Promote target + 5-hop HOLE chain + all parent containers to Old-Gen first. */
    MlfValue *target = mlf_constructor2(400, mk_small(401), mk_small(402));
    MlfValue *wide_target = mlf_constructor_new(401, 2100); /* >16 KiB OLD_DIR_LARGE WHNF */
    for (uint64_t i = 0; i < 2100u; ++i) {
        wr_ptr_at(untag_val(wide_target), 16u + (size_t)i * sizeof(MlfValue *), mk_small((int64_t)i));
    }

    MlfValue *h[5];
    for (int i = 0; i < 5; ++i) h[i] = mlf_hole();
    MlfValue *h_imm = mlf_hole();
    MlfValue *h_imm2 = mlf_hole();
    MlfValue *h_def = mlf_hole();
    MlfValue *h_large = mlf_hole();

    MlfValue *def_thunk = mlf_thunk_new(t40_const_thunk_cb, 1);
    wr_ptr_at(untag_val(def_thunk), 16u, target);

    /* Parents covering every mutable slot kind: */
    MlfValue *p_ctor1 = mlf_constructor1(410, h[0]);
    MlfValue *p_ctor2 = mlf_constructor2(411, h[0], h_imm);
    MlfValue *p_wide = mlf_constructor_new(412, 260);
    for (uint64_t i = 0; i < 260u; ++i) {
        wr_ptr_at(untag_val(p_wide), 16u + (size_t)i * sizeof(MlfValue *),
                  (i == 0u) ? h[0] : (i == 259u) ? h_large : mk_small((int64_t)i));
    }
    MlfEnv *env = mlf_env_new(3);
    mlf_env_set(env, 0, h[0]);
    mlf_env_set(env, 1, h_imm);
    mlf_env_set(env, 2, h_def);
    MlfValue *p_env_cl = mlf_closure(t40_compact_closure_cb, env);
    /* Single-capture CLOSURE (aux == 0, as.closure.env holds MlfValue* directly):
     * cover BOTH WHNF target and odd tagged SmallInt immediate (no unaligned cast UB!). */
    MlfValue *p_single_cl = mlf_closure(t40_single_cap_closure_cb, (MlfEnv *)h[0]);
    MlfValue *p_single_cl_imm = mlf_closure(t40_single_cap_closure_cb, (MlfEnv *)h_imm);
    /* >16 KiB OLD_DIR_LARGE compact THUNK (2,100 captures) that memoizes to SmallInt(4242)
     * and exercises OLD_DIR_LARGE -> OLD_DIR_CHUNK -> SmallInt short-circuiting. */
    MlfValue *large_src_th = mlf_thunk_new(t40_large_imm_thunk_cb, 2100);
    for (uint64_t i = 0; i < 2100u; ++i) {
        wr_ptr_at(untag_val(large_src_th), 16u + (size_t)i * sizeof(MlfValue *),
                  (i == 0u) ? mk_small(4242) : mk_small((int64_t)i));
    }
    MlfValue *p_large_src = mlf_constructor1(413, large_src_th);
    MlfValue *p_single_cl_large = mlf_closure(t40_single_cap_closure_cb, (MlfEnv *)large_src_th);
    /* Compact-capture CLOSURE (aux == 2) */
    MlfValue *p_compact_cl = mlf_closure_new(t40_compact_closure_cb, 2);
    wr_ptr_at(untag_val(p_compact_cl), 16u, h[0]);
    wr_ptr_at(untag_val(p_compact_cl), 24u, h_def);
    /* APPLICATION */
    MlfValue *p_app = mlf_application(h[0], h_imm);
    /* ST_ARRAY (small OLD_SPAN_PTR_ARRAY + large >16 KiB OLD_SPAN_PTR_ARRAY) */
    MlfValue *p_arr_small = mlf_st_new_array(mk_small(4), mk_small(0));
    mlf_st_write_array(p_arr_small, mk_small(1), h[0]);
    mlf_st_write_array(p_arr_small, mk_small(2), h_imm);
    mlf_st_write_array(p_arr_small, mk_small(3), h_def);
    MlfValue *p_arr_large = mlf_st_new_array(mk_small(2200), mk_small(0));
    mlf_st_write_array(p_arr_large, mk_small(0), h[0]);
    mlf_st_write_array(p_arr_large, mk_small(2199), h_large);

    g_roots[0] = target;
    g_roots[1] = wide_target;
    g_roots[2] = def_thunk;
    g_roots[3] = p_ctor1;
    g_roots[4] = p_ctor2;
    g_roots[5] = p_wide;
    g_roots[6] = p_env_cl;
    g_roots[7] = p_single_cl;
    g_roots[8] = p_compact_cl;
    g_roots[9] = p_app;
    g_roots[10] = p_arr_small;
    g_roots[11] = p_arr_large;
    for (int i = 0; i < 5; ++i) g_roots[12 + i] = h[i];
    g_roots[17] = h_imm;
    g_roots[18] = h_imm2;
    g_roots[19] = h_def;
    g_roots[20] = h_large;
    g_roots[21] = p_single_cl_imm;
    g_roots[22] = p_large_src;
    g_roots[23] = p_single_cl_large;
    g_roots[24] = large_src_th;
}

static NOINLINE void t40_wire_oldgen_chains(void) {
    /* Everything is now in Old-Gen; wire HOLE -> INDIRECT in-place in Old-Gen. */
    MlfValue *target = g_roots[0];
    MlfValue *wide_target = g_roots[1];
    MlfValue *def_thunk = g_roots[2];
    for (int i = 0; i < 4; ++i) mlf_fill(g_roots[12 + i], g_roots[12 + i + 1]);
    mlf_fill(g_roots[16], target);
    mlf_fill(g_roots[17], g_roots[18]);
    mlf_fill(g_roots[18], mk_small(4242));
    mlf_fill(g_roots[19], def_thunk);
    mlf_fill(g_roots[20], wide_target);
    /* Memoize >16 KiB OLD_DIR_LARGE THUNK directly to SmallInt(4242) in Old-Gen. */
    require(mlf_force(g_roots[24]) == mk_small(4242), "t40 large_src_th memoizes to SmallInt(4242)");
    /* Drop direct static roots to the 10 INDIRECT shells so ONLY parent slots hold them. */
    for (int i = 12; i <= 20; ++i) g_roots[i] = NULL;
    g_roots[24] = NULL;
}

static NOINLINE void t40_test_c_stack_pin_body(void) {
    MlfValue * volatile stack_ind = mlf_field(g_roots[0], 0);
    MlfValue *target = g_roots[1];
    require(stack_ind != target && (((uintptr_t)stack_ind & 15u) == 0u) &&
            (uint8_t)rd_u64_at(untag_val(stack_ind), 0u) == 2u,
            "t40 stack_ind must start as Old-Gen INDIRECT");
    mlf_gc_collect();
    /* Conservative C stack slot MUST NOT be rewritten, and stack_ind MUST remain live! */
    require((((uintptr_t)stack_ind & 15u) == 0u) &&
            (uint8_t)rd_u64_at(untag_val(stack_ind), 0u) == 2u &&
            rd_ptr_at(untag_val(stack_ind), 8u) == (void *)target &&
            mlf_force(stack_ind) == target,
            "t40 conservative C stack INDIRECT must stay pinned and intact");
    /* Parent heap slot MUST have been short-circuited in-place to WHNF target even while C stack pins INDIRECT. */
    require(mlf_field(g_roots[0], 0) == target,
            "t40 heap parent must short-circuit even while C stack pins INDIRECT");
}

static NOINLINE void t40_setup_c_stack_pin(void) {
    MlfValue *target = mlf_constructor1(420, mk_small(777));
    MlfValue *h = mlf_hole();
    MlfValue *parent = mlf_constructor1(421, h);
    g_roots[0] = parent;
    g_roots[1] = target;
    g_roots[2] = h;
}

static NOINLINE void t40_setup_busy_test(void) {
    MlfValue *target = mlf_constructor1(430, mk_small(999));
    MlfValue *h_cap = mlf_hole();
    MlfValue *th = mlf_thunk_new(t40_busy_gc_thunk_cb, 1);
    wr_ptr_at(untag_val(th), 16u, h_cap);
    MlfValue *outer_th = mlf_thunk_new(t40_busy_outer_thunk_cb, 1);
    wr_ptr_at(untag_val(outer_th), 16u, th);
    MlfValue *h_to_th = mlf_hole();
    MlfValue *p_self = mlf_constructor1(431, th);
    MlfValue *p_ind = mlf_constructor1(432, h_to_th);
    g_roots[0] = target;
    g_roots[1] = h_cap;
    g_roots[2] = th;
    g_roots[3] = h_to_th;
    g_roots[4] = p_self;
    g_roots[5] = p_ind;
    g_roots[6] = outer_th;
}

static NOINLINE void t40_setup_cycles_and_long_chain(void) {
    /* 1-cycle (self), 2-cycle (a<->b), lasso (lead->c1->c2->c1), and 70-hop acyclic chain. */
    MlfValue *c_self = mlf_hole();
    MlfValue *c2a = mlf_hole();
    MlfValue *c2b = mlf_hole();
    MlfValue *lasso_lead = mlf_hole();
    MlfValue *lasso1 = mlf_hole();
    MlfValue *lasso2 = mlf_hole();
    MlfValue *long_target = mlf_constructor1(440, mk_small(7070));
    MlfValue *long_head = mlf_hole();
    MlfValue *long_prev = long_head;
    MlfEnv *long_keep = mlf_env_new(70);
    mlf_env_set(long_keep, 0, long_head);
    for (int i = 1; i < 70; ++i) {
        MlfValue *nxt = mlf_hole();
        mlf_env_set(long_keep, (uint64_t)i, nxt);
        long_prev = nxt;
    }
    (void)long_prev;
    g_roots[0] = mlf_constructor1(441, c_self);
    g_roots[1] = mlf_constructor1(442, c2a);
    g_roots[2] = mlf_constructor1(443, lasso_lead);
    g_roots[3] = mlf_constructor1(444, long_head);
    g_roots[4] = long_target;
    g_roots[5] = c_self;
    g_roots[6] = c2a;
    g_roots[7] = c2b;
    g_roots[8] = lasso_lead;
    g_roots[9] = lasso1;
    g_roots[10] = lasso2;
    g_roots[11] = mlf_closure(t40_compact_closure_cb, long_keep);
}

static NOINLINE void t40_setup_nursery_target_remset(void) {
    MlfValue *h = mlf_hole();
    MlfValue *parent = mlf_constructor1(450, h);
    g_roots[0] = parent;
    g_roots[1] = h;
}

static NOINLINE void t40_fill_nursery_target_and_major(void) {
    /* h is already in Old-Gen; allocate a fresh Nursery WHNF target, pin it on
     * the C stack so Minor GC keeps it in BLOCK_PINNED, and wire Old->Nursery. */
    const uintptr_t mask = (uintptr_t)UINT64_C(0x5A5A5A5A5A5A5A5A);
    MlfValue * volatile pin_target = mlf_constructor2(451, mk_small(555), mk_small(666));
    if (mlf_nursery_span != 0) {
        require(is_nursery_addr(pin_target), "t40 fresh target must reside in Nursery");
    }
    MlfValue *h = g_roots[1];
    uintptr_t h_masked = (uintptr_t)h ^ mask;
    mlf_fill(h, pin_target);
    h = NULL;
    g_roots[1] = NULL; /* ONLY parent->field[0] -> h -> pin_target keeps h alive */
    /* Real mlf_gc_collect(): pre-minor pins pin_target in BLOCK_PINNED, then
     * Major GC runs while Old-Gen h->as.indirect still points into Nursery! */
    mlf_gc_collect();
    if (mlf_nursery_span != 0) {
        require(is_nursery_addr(pin_target), "t40 pin_target must stay in BLOCK_PINNED");
        /* Parent MUST NOT have been rewritten to Nursery pin_target (would break remset!). */
        require(((uintptr_t)mlf_field(g_roots[0], 0) ^ mask) == h_masked,
                "t40 Old-Gen INDIRECT->Nursery must NOT bypass into parent without remset");
    }
}

static NOINLINE void t40_setup_overflow_fan(void) {
    MlfEnv *parents = mlf_env_new(64);
    MlfEnv *targets = mlf_env_new(64);
    MlfEnv *holes = mlf_env_new(64);
    for (uint64_t i = 0; i < 64u; ++i) {
        MlfValue *t = mlf_constructor1(460, mk_small((int64_t)(1000 + i)));
        MlfValue *h = mlf_hole();
        MlfValue *p = mlf_constructor1(461, h);
        mlf_env_set(targets, i, t);
        mlf_env_set(holes, i, h);
        mlf_env_set(parents, i, p);
    }
    g_roots[0] = mlf_closure(t40_compact_closure_cb, parents);
    g_roots[1] = mlf_closure(t40_compact_closure_cb, targets);
    g_roots[2] = mlf_closure(t40_compact_closure_cb, holes);
}

static NOINLINE void test40_phase1a_major_gc_indirect_shortcircuit(void) {
    /* 1. Multi-hop chains across all mutable slot types + exact MlfRoots + live-byte reclamation. */
    for (int i = 0; i < 32; ++i) g_roots[i] = NULL;
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    mlf_gc_collect();

    t40_build_multihop_and_all_parents();
    scrub_stack_16kb();
    mlf_nursery_collect_for_test(); /* promote all HOLEs and parents to Old-Gen */
    MlfValue *h0_before = g_roots[12];
    t40_wire_oldgen_chains();
    scrub_stack_16kb();

    /* Also register an exact MlfRoots slot holding h0_before. */
    MlfValue *exact_roots[1] = { h0_before };
    MlfRoots frame;
    mlf_roots_enter(&frame, 1, exact_roots);

    MlfValue *target = g_roots[0];
    MlfValue *wide_target = g_roots[1];
    MlfValue *def_thunk = g_roots[2];

    /* Confirm parents still hold INDIRECT before Major GC. */
    require(mlf_field(g_roots[3], 0) == h0_before, "t40 pre-GC ctor1 holds INDIRECT");
    require(mlf_st_read_array(g_roots[10], mk_small(1)) == h0_before, "t40 pre-GC st_array holds INDIRECT");
    require(exact_roots[0] == h0_before, "t40 pre-GC MlfRoots holds INDIRECT");
    h0_before = NULL; /* clear local C stack var so h0 is not C-stack-pinned! */
    scrub_stack_16kb();

    mlf_gc_collect();

    require(exact_roots[0] == target && (((uintptr_t)exact_roots[0] & 15u) == 8u),
            "t40 MlfRoots slot short-circuited to WHNF target");
    mlf_roots_leave(&frame);

    require(mlf_field(g_roots[3], 0) == target, "t40 CONSTRUCTOR_PACKED(1) short-circuited");
    require(mlf_field(g_roots[4], 0) == target && mlf_field(g_roots[4], 1) == mk_small(4242),
            "t40 CONSTRUCTOR_PACKED(2) WHNF + immediate short-circuited");
    require(mlf_field(g_roots[5], 0) == target && mlf_field(g_roots[5], 259) == wide_target,
            "t40 CONSTRUCTOR_WIDE short-circuited (small + large target)");
    {
        MlfEnv *env = (MlfEnv *)rd_ptr_at(untag_val(g_roots[6]), 16u);
        require(mlf_env_get(env, 0) == target &&
                mlf_env_get(env, 1) == mk_small(4242) &&
                mlf_env_get(env, 2) == def_thunk &&
                (((uintptr_t)mlf_env_get(env, 2) & 15u) == 0u),
                "t40 MlfEnv slots short-circuited (WHNF, immediate, deferred THUNK)");
    }
    require(rd_ptr_at(untag_val(g_roots[7]), 16u) == (void *)target,
            "t40 single-capture CLOSURE.env short-circuited (WHNF)");
    require(rd_ptr_at(untag_val(g_roots[21]), 16u) == (void *)mk_small(4242) &&
            mlf_apply1(g_roots[21], mk_small(0)) == mk_small(4242),
            "t40 single-capture CLOSURE.env -> Old-Gen INDIRECT -> SmallInt(4242)");
    require(mlf_field(g_roots[22], 0) == mk_small(4242) &&
            rd_ptr_at(untag_val(g_roots[23]), 16u) == (void *)mk_small(4242) &&
            mlf_apply1(g_roots[23], mk_small(0)) == mk_small(4242),
            "t40 >16KiB OLD_DIR_LARGE THUNK memoized to SmallInt short-circuited (ctor + single-cap)");
    require(rd_ptr_at(untag_val(g_roots[8]), 16u) == (void *)target &&
            rd_ptr_at(untag_val(g_roots[8]), 24u) == (void *)def_thunk,
            "t40 compact CLOSURE captures short-circuited");
    require(rd_ptr_at(untag_val(g_roots[9]), 8u) == (void *)target &&
            rd_ptr_at(untag_val(g_roots[9]), 16u) == (void *)mk_small(4242),
            "t40 APPLICATION function+argument short-circuited");
    require(mlf_st_read_array(g_roots[10], mk_small(1)) == target &&
            mlf_st_read_array(g_roots[10], mk_small(2)) == mk_small(4242) &&
            mlf_st_read_array(g_roots[10], mk_small(3)) == def_thunk,
            "t40 small ST_ARRAY short-circuited");
    require(mlf_st_read_array(g_roots[11], mk_small(0)) == target &&
            mlf_st_read_array(g_roots[11], mk_small(2199)) == wide_target,
            "t40 large >16KiB ST_ARRAY short-circuited");
    /* Verify deferred THUNK target still forces cleanly and then short-circuits on next GC,
     * and single-capture SmallInt closures survive a 2nd Major GC cleanly. */
    require(mlf_force(def_thunk) == target, "t40 deferred THUNK forces cleanly to target");
    g_roots[2] = NULL;
    scrub_stack_16kb();
    size_t live_before_th_sweep = mlf_gc_live_bytes();
    mlf_gc_collect();
    require(mlf_st_read_array(g_roots[10], mk_small(3)) == target,
            "t40 newly memoized Old-Gen THUNK short-circuited on next Major GC");
    require(rd_ptr_at(untag_val(g_roots[21]), 16u) == (void *)mk_small(4242) &&
            mlf_apply1(g_roots[21], mk_small(0)) == mk_small(4242) &&
            rd_ptr_at(untag_val(g_roots[23]), 16u) == (void *)mk_small(4242) &&
            mlf_apply1(g_roots[23], mk_small(0)) == mk_small(4242),
            "t40 single-capture SmallInt closures intact after 2nd Major GC");
    require(mlf_gc_live_bytes() + 32u <= live_before_th_sweep,
            "t40 reclaimed memoized Old-Gen THUNK shell reduced live_bytes");

    /* 2. Conservative C stack root pinning INDIRECT vs heap parent rewriting + reclamation. */
    for (int i = 0; i < 32; ++i) g_roots[i] = NULL;
    t40_setup_c_stack_pin();
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    mlf_fill(g_roots[2], g_roots[1]);
    g_roots[2] = NULL;
    scrub_stack_16kb();
    t40_test_c_stack_pin_body();
    size_t live_while_pinned = mlf_gc_live_bytes();
    scrub_stack_16kb();
    mlf_gc_collect();
    require(mlf_field(g_roots[0], 0) == g_roots[1],
            "t40 heap parent must short-circuit once C stack unpins INDIRECT");
    require(mlf_gc_live_bytes() + 32u <= live_while_pinned,
            "t40 C-stack-pinned INDIRECT must sweep on next GC after frame returns");

    /* 3. BUSY (black-hole with non-NULL predecessor) must NEVER be short-circuited mid-force. */
    for (int i = 0; i < 32; ++i) g_roots[i] = NULL;
    t40_setup_busy_test();
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    mlf_fill(g_roots[1], g_roots[0]); /* h_cap -> target */
    mlf_fill(g_roots[3], g_roots[2]); /* h_to_th -> th */
    t40_busy_thunk_target = g_roots[0];
    t40_busy_thunk_orig = g_roots[2];
    t40_busy_thunk_self_parent = g_roots[4];
    t40_busy_thunk_ind_parent = g_roots[5];
    t40_busy_thunk_outer = g_roots[6];
    t40_busy_callback_ran = 0;
    g_roots[1] = g_roots[2] = g_roots[3] = NULL;
    scrub_stack_16kb();
    MlfValue *res = mlf_force(t40_busy_thunk_outer);
    require(t40_busy_callback_ran == 1 && res == t40_busy_thunk_target,
            "t40 nested BUSY thunk callback completed and returned target");
    t40_busy_thunk_orig = NULL;
    t40_busy_thunk_outer = NULL;
    t40_busy_thunk_self_parent = NULL;
    t40_busy_thunk_ind_parent = NULL;
    g_roots[6] = NULL;
    scrub_stack_16kb();
    mlf_gc_collect();
    require(mlf_field(g_roots[4], 0) == g_roots[0] && mlf_field(g_roots[5], 0) == g_roots[0],
            "t40 settled BUSY->INDIRECT short-circuited on post-force Major GC");
    t40_busy_thunk_target = NULL;

    /* 4. Self-loop, 2-cycle, lasso, and >64-hop (70-hop) acyclic chain. */
    for (int i = 0; i < 32; ++i) g_roots[i] = NULL;
    t40_setup_cycles_and_long_chain();
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    const uintptr_t cyc_mask = (uintptr_t)UINT64_C(0x5A5A5A5A5A5A5A5A);
    uintptr_t m_cself = (uintptr_t)g_roots[5] ^ cyc_mask;
    uintptr_t m_c2a = (uintptr_t)g_roots[6] ^ cyc_mask;
    uintptr_t m_c2b = (uintptr_t)g_roots[7] ^ cyc_mask;
    uintptr_t m_llead = (uintptr_t)g_roots[8] ^ cyc_mask;
    uintptr_t m_l1 = (uintptr_t)g_roots[9] ^ cyc_mask;
    uintptr_t m_l2 = (uintptr_t)g_roots[10] ^ cyc_mask;
    mlf_fill(g_roots[5], g_roots[5]); /* self-loop */
    mlf_fill(g_roots[6], g_roots[7]); /* 2-cycle */
    mlf_fill(g_roots[7], g_roots[6]);
    mlf_fill(g_roots[8], g_roots[9]); /* lasso: lead -> c1 -> c2 -> c1 */
    mlf_fill(g_roots[9], g_roots[10]);
    mlf_fill(g_roots[10], g_roots[9]);
    {
        MlfEnv *lk = (MlfEnv *)rd_ptr_at(untag_val(g_roots[11]), 16u);
        for (uint64_t i = 0; i < 69u; ++i) {
            mlf_fill(mlf_env_get(lk, i), mlf_env_get(lk, i + 1u));
        }
        mlf_fill(mlf_env_get(lk, 69u), g_roots[4]);
    }
    for (int i = 5; i <= 11; ++i) g_roots[i] = NULL;
    scrub_stack_16kb();
    mlf_gc_collect();
    /* Verify every cycle node and edge stayed intact, and 70-hop chain converges within 2 Major GCs. */
    {
        MlfValue *s0 = mlf_field(g_roots[0], 0);
        require(((uintptr_t)s0 ^ cyc_mask) == m_cself &&
                (uint8_t)rd_u64_at(untag_val(s0), 0u) == 2u &&
                rd_ptr_at(untag_val(s0), 8u) == (void *)s0,
                "t40 self-loop node and edge intact");
        MlfValue *a0 = mlf_field(g_roots[1], 0);
        MlfValue *b0 = (MlfValue *)rd_ptr_at(untag_val(a0), 8u);
        require(((uintptr_t)a0 ^ cyc_mask) == m_c2a &&
                ((uintptr_t)b0 ^ cyc_mask) == m_c2b &&
                (uint8_t)rd_u64_at(untag_val(a0), 0u) == 2u &&
                (uint8_t)rd_u64_at(untag_val(b0), 0u) == 2u &&
                rd_ptr_at(untag_val(b0), 8u) == (void *)a0,
                "t40 2-cycle nodes and both edges intact");
        MlfValue *ll = mlf_field(g_roots[2], 0);
        MlfValue *l1 = (MlfValue *)rd_ptr_at(untag_val(ll), 8u);
        MlfValue *l2 = (MlfValue *)rd_ptr_at(untag_val(l1), 8u);
        require(((uintptr_t)ll ^ cyc_mask) == m_llead &&
                ((uintptr_t)l1 ^ cyc_mask) == m_l1 &&
                ((uintptr_t)l2 ^ cyc_mask) == m_l2 &&
                (uint8_t)rd_u64_at(untag_val(ll), 0u) == 2u &&
                (uint8_t)rd_u64_at(untag_val(l1), 0u) == 2u &&
                (uint8_t)rd_u64_at(untag_val(l2), 0u) == 2u &&
                rd_ptr_at(untag_val(l2), 8u) == (void *)l1,
                "t40 lasso lead->c1->c2->c1 nodes and edges intact");
    }
    mlf_gc_collect();
    require(mlf_field(g_roots[3], 0) == g_roots[4],
            "t40 70-hop acyclic INDIRECT chain converged to WHNF target in 2 Major GCs");

    /* 5. Old-Gen INDIRECT -> Nursery target preserves remset invariant across Major+Minor GC. */
    for (int i = 0; i < 32; ++i) g_roots[i] = NULL;
    t40_setup_nursery_target_remset();
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    t40_fill_nursery_target_and_major();
    scrub_stack_16kb();
    mlf_nursery_collect_for_test(); /* Evacuates Nursery target & PROT_NONEs old nursery block */
    {
        MlfValue *v = mlf_force(mlf_field(g_roots[0], 0));
        require(mlf_tag(v) == 451 && rd_small(mlf_field(v, 0)) == 555 &&
                rd_small(mlf_field(v, 1)) == 666,
                "t40 Nursery target survived evacuation via preserved Old-Gen INDIRECT remset");
        g_roots[2] = v;
    }
    scrub_stack_16kb();
    mlf_gc_collect(); /* Now target is Old-Gen -> parent short-circuits cleanly! */
    require(mlf_field(g_roots[0], 0) == g_roots[2],
            "t40 post-promotion Major GC short-circuits previously Nursery-targeted INDIRECT");

    /* 6. Mark-stack overflow convergence (hard cap = 16). */
    for (int i = 0; i < 32; ++i) g_roots[i] = NULL;
    t40_setup_overflow_fan();
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
    {
        MlfEnv *targets = (MlfEnv *)rd_ptr_at(untag_val(g_roots[1]), 16u);
        MlfEnv *holes = (MlfEnv *)rd_ptr_at(untag_val(g_roots[2]), 16u);
        for (uint64_t i = 0; i < 64u; ++i) {
            mlf_fill(mlf_env_get(holes, i), mlf_env_get(targets, i));
        }
    }
    g_roots[2] = NULL;
    scrub_stack_16kb();
    mlf_oldgen_set_mark_hard_cap_for_test(16u);
    uint64_t ov_before = mlf_oldgen_mark_overflows_for_test();
    mlf_gc_collect();
    uint64_t ov_after = mlf_oldgen_mark_overflows_for_test();
    mlf_oldgen_set_mark_hard_cap_for_test(0u);
    require(ov_after > ov_before, "t40 expected real mark-stack overflow during fan-out");
    {
        MlfEnv *parents = (MlfEnv *)rd_ptr_at(untag_val(g_roots[0]), 16u);
        MlfEnv *targets = (MlfEnv *)rd_ptr_at(untag_val(g_roots[1]), 16u);
        for (uint64_t i = 0; i < 64u; ++i) {
            require(mlf_field(mlf_env_get(parents, i), 0) == mlf_env_get(targets, i),
                    "t40 mark-stack overflow fan-out slot must short-circuit cleanly");
        }
    }
    for (int i = 0; i < 32; ++i) g_roots[i] = NULL;
    scrub_stack_16kb();
    mlf_gc_collect();
}

/* --- Test 41: bounded selector pruning, with real compact projections. --- */
static MlfValue *t41_project0(MlfEnv *env, MlfValue *arg) {
    (void)arg;
    return mlf_field(rd_ptr_at(env, 8u), 0);
}

static MlfValue *t41_project63(MlfEnv *env, MlfValue *arg) {
    (void)arg;
    return mlf_field(rd_ptr_at(env, 8u), 63);
}

static MlfValue *t41_selector(MlfValue *base, unsigned k) {
    require(k == 0 || k == 63, "t41 callback index");
    MlfValue *s = mlf_thunk_new(k ? t41_project63 : t41_project0, 1);
    wr_ptr_at(s, 16u, base);
    uint8_t flags = (uint8_t)(0x80u | k);
    memcpy((char *)s + 1, &flags, 1);
    return s;
}

static void t41_minor(void) {
    scrub_stack_16kb();
    mlf_nursery_collect_for_test();
}

static void t41_reset(void) {
    memset(g_roots, 0, sizeof g_roots);
    scrub_stack_16kb();
    mlf_gc_collect();
}

static MlfValue *t41_parent(MlfValue *v) {
    return mlf_constructor1(481, v);
}

static MlfValue *t41_child(unsigned i) {
    return mlf_field(g_roots[i], 0);
}

/* Keep the expected capture in a sibling field so it relocates with the
 * graph. A second root to the selector could forward it before the probe. */
static MlfValue *t41_miss_parent(MlfValue *base, unsigned k) {
    return mlf_constructor2(487, t41_selector(base, k), base);
}

static void t41_expect_thunk(MlfValue *s, uint8_t flags, MlfValue *base) {
    uint64_t header = pack_v10_obj_hdr(3u, 1u) | ((uint64_t)flags << 8);
    require(s && ((uintptr_t)s & 15u) == 0 && !mlf_peek(s) && rd_u64_at(s, 0) == header,
            "t41 miss must preserve the outer compact thunk header");
    require(rd_ptr_at(s, 16u) == base,
            "t41 miss must preserve the outer thunk's capture");
}

static void t41_expect_miss(unsigned i, uint8_t flags) {
    t41_expect_thunk(t41_child(i), flags, mlf_field(g_roots[i], 1));
}

static NOINLINE void t41_build_paths(void) {
    /* Independent records so no other root forwards the selector first. */
    g_roots[0] = t41_parent(t41_selector(t41_parent(mk_small(41)), 0));
    g_roots[1] = t41_parent(t41_selector(t41_parent(t41_parent(mk_small(42))), 0));
    for (unsigned i = 0; i < 2; ++i) {
        MlfValue *v = mk_small(43);
        MlfValue *target = t41_parent(mk_small(44));
        MlfValue *c = target;
        MlfValue *base = NULL;
        for (unsigned j = 0; j < 8 + i; ++j) {
            base = t41_parent(v);
            v = t41_selector(base, 0);
            MlfValue *h = mlf_hole();
            mlf_fill(h, c);
            c = h;
        }
        g_roots[2 + i] = i ? mlf_constructor2(487, v, base) : t41_parent(v);
        /* Ordinary evacuation and Phase 1A can still fold the capture's
         * INDIRECTs after the outer selector fails its eight-hop budget. */
        MlfValue *outer = t41_selector(c, 0);
        g_roots[4 + i] = i ? mlf_constructor2(487, outer, target) : t41_parent(outer);
    }
    MlfValue *h = mlf_hole();
    MlfValue *s = t41_selector(h, 0);
    MlfValue *cycle = t41_parent(s);
    mlf_fill(h, cycle);
    g_roots[6] = mlf_constructor2(487, s, cycle);
    g_roots[7] = t41_miss_parent(mlf_constructor(482, 2), 0);
    g_roots[8] = t41_miss_parent(t41_parent(mk_small(45)), 63);
    MlfValue *lazy = mlf_thunk_new(t40_const_thunk_cb, 1);
    MlfValue *lazy_base = t41_parent(mk_small(46));
    wr_ptr_at(lazy, 16u, lazy_base);
    g_roots[9] = t41_miss_parent(lazy, 0);
    g_roots[10] = mlf_constructor2(487, lazy, lazy_base);
    g_roots[11] = t41_miss_parent(mlf_application(mlf_constructor(483, 1), lazy), 0);
    MlfValue *fn = mlf_closure_new(t40_compact_closure_cb, 1);
    wr_ptr_at(untag_val(fn), 16u, lazy);
    g_roots[12] = t41_miss_parent(fn, 0);
    g_roots[13] = t41_miss_parent(mlf_hole(), 0);
    for (unsigned i = 0; i < 4; ++i) {
        const unsigned counts[] = {128, 192, 255, 256};
        unsigned n = counts[i];
        MlfValue *record = mlf_constructor_new(484, n);
        for (unsigned j = 0; j < n; ++j)
            wr_ptr_at(untag_val(record), (n == 256 ? 16u : 8u) + j * 8u, mk_small(n + j));
        g_roots[14 + i] = t41_parent(t41_selector(record, 63));
    }
    MlfValue *plain = mlf_thunk_new(t41_project0, 1);
    MlfValue *plain_base = t41_parent(mk_small(41));
    wr_ptr_at(plain, 16u, plain_base);
    g_roots[18] = mlf_constructor2(487, plain, plain_base);
    g_roots[19] = t41_miss_parent(mlf_constructor(486, 0), 0);
}

static int t41_forced;

static MlfValue *t41_count(MlfEnv *env, MlfValue *arg) {
    (void)env;
    (void)arg;
    ++t41_forced;
    return mk_small(47);
}

static NOINLINE void t41_build_aliases(void) {
    MlfValue *lazy = mlf_thunk_new(t41_count, 0);
    MlfValue *s = t41_selector(t41_parent(lazy), 0);
    g_roots[0] = s;
    g_roots[1] = t41_parent(s);
    g_roots[2] = mlf_closure_new(t40_compact_closure_cb, 1);
    wr_ptr_at(untag_val(g_roots[2]), 16u, s);
    MlfEnv *e = mlf_env_new(1);
    mlf_env_set(e, 0, s);
    g_roots[3] = mlf_closure(t40_compact_closure_cb, e);
    g_roots[4] = mlf_application(s, s);
    g_roots[5] = lazy;
    g_roots[6] = mlf_st_new_array(mk_small(1), s);
    g_roots[7] = t41_parent(s);
}

static NOINLINE void t41_major_aliases(void) {
    static MlfValue *native[1];
    MlfRoots frame;
    t41_reset();
    t41_build_aliases();
    native[0] = g_roots[0];
    mlf_roots_enter(&frame, 1, native);
    t41_minor();
    require(native[0] == g_roots[0] && !mlf_peek(native[0]), "t41 exact root relocation only");
    MlfRoots overlap;
    require(!is_nursery_addr(g_roots[7]) && t41_child(7) == native[0], "t41 Old root owner");
    mlf_roots_enter(&overlap, 1, (MlfValue **)((char *)untag_val(g_roots[7]) + 8u));
    MlfValue *volatile alias = native[0];
    mlf_oldgen_collect_no_pre_minor_for_test();
    mlf_roots_leave(&overlap);
    require(t41_child(7) == alias, "t41 native root takes precedence over heap permission");
    MlfValue *field = g_roots[5];
    MlfEnv *e = rd_ptr_at(untag_val(g_roots[3]), 16u);
    require(t41_child(1) == field && rd_ptr_at(untag_val(g_roots[2]), 16u) == field &&
            mlf_env_get(e, 0) == field && rd_ptr_at(g_roots[4], 16u) == field,
            "t41 Major exact heap slots");
    require(native[0] == alias && g_roots[0] == alias && rd_ptr_at(g_roots[4], 8u) == alias &&
            mlf_st_read_array(g_roots[6], mk_small(0)) == alias && !mlf_peek(alias),
            "t41 static, native, C, function and mutable aliases unchanged");
    require(!t41_forced && !mlf_peek(field), "t41 lazy field not entered");
    require(mlf_force(field) == mk_small(47) && mlf_force(alias) == mk_small(47) &&
            t41_forced == 1, "t41 projection shares memoized field");
    mlf_roots_leave(&frame);
    native[0] = NULL;
}

static MlfValue *t41_busy(MlfEnv *env, MlfValue *arg) {
    (void)env;
    (void)arg;
    mlf_gc_collect();
    require(t41_child(0) == g_roots[1] && !mlf_peek(g_roots[1]),
            "t41 BUSY scrutinee blocks projection");
    require(t41_child(4) == g_roots[3] && (rd_u64_at(g_roots[3], 0) & 0xffffu) == 0x8001u,
            "t41 BUSY selector retains its update chain");
    return t41_parent(mk_small(48));
}

static NOINLINE void t41_build_old_edge(MlfValue *field) {
    g_roots[0] = field ? t41_parent(field) : mlf_hole();
    g_roots[1] = t41_selector(g_roots[0], 0);
    g_roots[2] = t41_parent(g_roots[1]);
}

static NOINLINE void t41_old_to_young(void) {
    MlfValue *volatile pin = t41_parent(mk_small(49));
    mlf_fill(g_roots[0], pin);
    mlf_gc_collect();
    require(is_nursery_addr(pin) && t41_child(2) == g_roots[1],
            "t41 Major preserves Old to nursery edge");
}

static NOINLINE void t41_young_edges(void) {
    t41_old_to_young();
    t41_minor();
    require(!is_nursery_addr(rd_ptr_at(g_roots[0], 8u)), "t41 remembered target evacuated");
    MlfValue *s = g_roots[1];
    MlfValue *volatile parent = t41_parent(s);
    MlfEnv *volatile e = mlf_env_new(1);
    mlf_env_set(e, 0, s);
    g_roots[4] = mlf_closure(t40_compact_closure_cb, e);
    mlf_gc_collect();
    require(is_nursery_addr(parent) && is_nursery_addr(e), "t41 young parents");
    require(t41_child(2) == mk_small(49) && mlf_field(parent, 0) == s && mlf_env_get(e, 0) == s,
            "t41 Major excludes nursery object and standalone ENV parents");
}

static NOINLINE void t41_young_terminal(void) {
    /* Pin only the field, away from the nursery base. As in t41_major_aliases,
     * a direct root forwards the selector before the parent slot is traced. */
    churn_nursery(512);
    MlfValue *volatile field = t41_parent(mk_small(53));
    t41_minor();
    t41_build_old_edge(field);
    t41_minor();
    MlfValue *base = g_roots[0], *s = g_roots[1];
    t41_expect_thunk(s, 0x80, base);
    require(!is_nursery_addr(g_roots[2]) && !is_nursery_addr(s) && !is_nursery_addr(base) &&
            t41_child(2) == s && t41_child(0) == field && is_nursery_addr(field),
            "t41 only the field is young");
    size_t rem;
    mlf_nursery_remset_stats_for_test(&rem, NULL, NULL, NULL);
    require(rem == 1, "t41 promotion remembers the constructor's field");
    uint64_t before = mlf_gc_major_count();
    mlf_oldgen_collect_no_pre_minor_for_test();
    require(mlf_gc_major_count() == before + 1 && t41_child(2) == s &&
            mlf_field(base, 0) == field && is_nursery_addr(field),
            "t41 direct Major must not select a nursery field from an Old constructor");
    t41_expect_thunk(s, 0x80, base);
    mlf_nursery_remset_stats_for_test(&rem, NULL, NULL, NULL);
    require(rem == 1, "t41 Major preserves the constructor's remembered field");
    field = NULL;
}

static NOINLINE MlfValue *t41_adjacent(void) {
    MlfValue *s = t41_selector(g_roots[0], 0);
    g_roots[1] = t41_parent(mk_small(50));
    require(is_nursery_addr(s) && (char *)untag_val(g_roots[1]) == (char *)s + 32u,
            "t41 adjacent nursery allocations");
    return s;
}

static NOINLINE void t41_partial_pin(void) {
    MlfValue *volatile pin = t41_adjacent();
    for (int i = 0; i < 2; ++i) {
        g_roots[2] = pin;
        t41_minor();
        require(g_roots[2] == pin && is_nursery_addr(pin) && !is_nursery_addr(g_roots[1]) &&
                t41_child(1) == mk_small(50), "t41 partially pinned selector and moved neighbor");
    }
    /* Only the new parent reaches S when the block loses its pin. */
    g_roots[2] = t41_parent(pin);
}

static NOINLINE void t41_build_fresh(MlfValue *field, unsigned n) {
    MlfValue *s = t41_selector(t41_parent(field), 0);
    if (n == 1) {
        g_roots[0] = t41_parent(s);
        return;
    }
    MlfValue *p = mlf_constructor_new(485, 256);
    for (unsigned i = 0; i < 256; ++i)
        wr_ptr_at(untag_val(p), 16u + 8u * i, i < n ? s : mk_small(0));
    g_roots[0] = p;
}

static NOINLINE void t41_dense(unsigned n) {
    MlfValue *volatile pin = t41_parent(mk_small(51));
    t41_minor();
    t41_build_fresh(pin, n);
    t41_minor();
    for (unsigned i = 0; i < n; ++i)
        require(mlf_field(g_roots[0], i) == pin && is_nursery_addr(pin),
                "t41 selected pinned field");
    size_t rem, fresh;
    mlf_nursery_remset_stats_for_test(&rem, &fresh, NULL, NULL);
    require(rem == (n > 64 ? 0 : n) && fresh == (n > 64 ? 1u : 0u),
            "t41 remember pins individually through 64, then as one fresh owner");
}

static NOINLINE void test41_selectors(void) {
    t41_reset();
    t41_build_paths();
    if (mlf_nursery_span) t41_minor();
    else mlf_gc_collect();
    require(t41_child(0) == mk_small(41) && mlf_field(t41_child(1), 0) == mk_small(42),
            "t41 immediate and WHNF field");
    require(t41_child(2) == mk_small(43), "t41 selector budget");
    t41_expect_miss(3, 0x80);
    require(t41_child(4) == mk_small(44), "t41 indirect budget");
    t41_expect_miss(5, 0x80);
    t41_expect_miss(6, 0x80);
    t41_expect_miss(7, 0x80);
    t41_expect_miss(8, 0x80 | 63);
    t41_expect_miss(9, 0x80);
    t41_expect_miss(10, 0);  /* Shared ordinary thunk. */
    for (unsigned i = 11; i <= 13; ++i) t41_expect_miss(i, 0x80);
    require(mlf_field(mlf_field(g_roots[6], 1), 0) == t41_child(6), "t41 cycle back edge");
    require(rd_ptr_at(t41_child(9), 16u) == t41_child(10), "t41 shared lazy scrutinee");
    require(t41_child(14) == mk_small(191) && t41_child(15) == mk_small(255) &&
            t41_child(16) == mk_small(318) && t41_child(17) == mk_small(319),
            "t41 full packed arity byte and wide layout");
    t41_expect_miss(18, 0);
    t41_expect_miss(19, 0x80);
    require(mlf_force(t41_child(18)) == t41_child(0), "t41 unmarked projection");
    require(mlf_force(t41_child(9)) == mk_small(46), "t41 original lazy projection works");

    t41_major_aliases();
    t41_reset();
    g_roots[2] = mlf_thunk_new(t41_busy, 0);
    g_roots[1] = t41_selector(g_roots[2], 0);
    g_roots[0] = t41_parent(g_roots[1]);
    g_roots[3] = t41_selector(g_roots[2], 0);
    g_roots[4] = t41_parent(g_roots[3]);
    require(mlf_force(g_roots[3]) == mk_small(48), "t41 active selector completes");
    require(mlf_force(t41_child(0)) == mk_small(48), "t41 BUSY completed normally");
    t41_reset();
    if (!mlf_nursery_span) return;
    t41_build_old_edge(NULL);
    t41_minor();
    t41_young_edges();
    t41_reset();
    t41_young_terminal();
    t41_minor();
    MlfValue *released = t41_child(0);
    size_t remaining;
    mlf_nursery_remset_stats_for_test(&remaining, NULL, NULL, NULL);
    require(!remaining && !is_nursery_addr(released) && mlf_field(released, 0) == mk_small(53) &&
            mlf_force(t41_child(2)) == released, "t41 released field evacuated and shared");
    t41_reset();
    g_roots[0] = t41_parent(mk_small(50));
    t41_minor();
    t41_partial_pin();
    t41_minor();
    require(!is_nursery_addr(t41_child(2)) && !mlf_peek(t41_child(2)),
            "t41 released partial block takes ordinary promotion");
    mlf_oldgen_collect_no_pre_minor_for_test();
    require(t41_child(2) == mk_small(50), "t41 promoted selector eligible at Major");
    const unsigned sizes[] = {1, 64, 65};
    for (unsigned k = 0; k < 3; ++k) {
        t41_reset();
        t41_dense(sizes[k]);
        t41_minor();
        for (unsigned i = 0; i < sizes[k]; ++i) {
            MlfValue *field = mlf_field(g_roots[0], i);
            require(!is_nursery_addr(field) && mlf_field(field, 0) == mk_small(51),
                    "t41 remembered field survived release");
        }
        size_t rem, fresh;
        mlf_nursery_remset_stats_for_test(&rem, &fresh, NULL, NULL);
        require(!rem && !fresh, "t41 released pins leave the remembered set");
    }
    t41_reset();
}

#if defined(MLF_SELECTOR_QUEUE_TEST)
static NOINLINE void t41_enqueue_aliases(MlfEnv *a, MlfValue *pin, int reverse) {
    MlfValue *s = t41_selector(t41_parent(pin), 0);
    /* Batch initialization. LIFO consumption A/B/A or B/A/A, with the
     * identical A slot queued twice. B is an ordinary mutable array cell. */
    a->slots[0] = s;
    nursery_register_fresh_old(a, FRESH_OLD_ENV, 1);
    if (reverse) nursery_register_fresh_old(a, FRESH_OLD_ENV, 1);
    g_roots[0] = mlf_st_new_array(mk_small(1), s);
    if (!reverse) nursery_register_fresh_old(a, FRESH_OLD_ENV, 1);
}

static NOINLINE void t41_queue(int reverse) {
    /* Keep the temporary pin away from the nursery base itself, which the
     * conservative scan may also encounter in an enclosing frame. */
    churn_nursery(512);
    MlfValue *volatile pin = t41_parent(mk_small(52));
    t41_minor();
    MlfEnv *a = allocate_env(sizeof(MlfEnv) + sizeof(MlfValue *));
    a->count = env_make_count(ENV_STANDALONE_TAG, 1);
    a->slots[0] = NULL;
    g_roots[1] = mlf_closure(t40_compact_closure_cb, a);
    t41_enqueue_aliases(a, pin, reverse);
    t41_minor();
    MlfValue *b = mlf_st_read_array(g_roots[0], mk_small(0));
    require(!is_nursery_addr(b) && !mlf_peek(b) && is_nursery_addr(pin), "t41 B forwarded S");
    require(a->slots[0] == (reverse ? b : pin), "t41 duplicate A respects prior write");
    size_t hits = 0;
    for (size_t i = 0; i < remset.count; ++i) hits += remset.data[i].slot == &a->slots[0];
    require(hits == (reverse ? 0u : 1u), "t41 deduplicated A recorded only on selected pin");
    pin = NULL;
}

static NOINLINE void test41_selector_queue(void) {
    for (int reverse = 0; reverse < 2; ++reverse) {
        t41_reset();
        t41_queue(reverse);
        t41_minor();
        MlfValue *f = mlf_apply1(g_roots[1], mk_small(0));
        require(!is_nursery_addr(f), "t41 unpinned queue field promoted");
        require(!remset.count, "t41 queue remset empty after release");
        require(mlf_field(f, 0) == mk_small(52), "t41 queue field retained");
        require(mlf_force(mlf_st_read_array(g_roots[0], mk_small(0))) == f,
                "t41 released pin shared through A and B");
    }
}
#endif

static uint32_t t42_rd_u32(const void *base, size_t offset) {
    uint32_t v = 0u;
    memcpy(&v, (const char *)base + offset, sizeof v);
    return v;
}

static uint8_t t42_rd_u8(const void *base, size_t offset) {
    uint8_t v = 0u;
    memcpy(&v, (const char *)base + offset, sizeof v);
    return v;
}

static uint32_t t42_small_hash(int64_t n, uint8_t shift) {
    uint64_t u = ((uint64_t)n << 1) | UINT64_C(1);
    u ^= u >> 32;
    return (uint32_t)((u * UINT64_C(0x9E3779B97F4A7C15)) >> shift);
}

static NOINLINE void test42_small_int_table_inline_edges(void) {
    for (int i = 0; i < 32; ++i) g_roots[i] = NULL;
    scrub_stack_16kb();
    mlf_gc_collect();

    MlfValue *wide_pos = mlf_integer("4611686018427387904");      /* 2^62 */
    MlfValue *wide_neg = mlf_integer("-4611686018427387905");     /* -2^62 - 1 */
    MlfValue *max_i64 = mlf_integer("9223372036854775807");       /* INT64_MAX */
    MlfValue *min_i64 = mlf_integer("-9223372036854775808");      /* INT64_MIN */
    g_roots[0] = wide_pos;
    g_roots[1] = wide_neg;
    g_roots[2] = max_i64;
    g_roots[3] = min_i64;

    /* 1. Empty SMALL_INT_TABLE reads, empty finalization, and empty promotions. */
    {
        uint64_t majors_before = mlf_gc_major_count();
        for (int i = 0; i < 64; ++i) {
            MlfValue *empty_ro = mlf_new_int_table();
            void *raw = untag_val(empty_ro);
            require(rd_ptr_at(raw, 8u) == NULL && t42_rd_u32(raw, 16u) == 0u &&
                    t42_rd_u32(raw, 20u) == 0u && t42_rd_u32(raw, 24u) == 0u &&
                    t42_rd_u8(raw, 29u) == 0u,
                    "t42 empty small_table initial header");
            require(rd_small(mlf_read_int_table(empty_ro, mk_small(i))) == 0, "t42 empty small read");
            require(rd_small(mlf_read_int_table(empty_ro, g_roots[0])) == 0, "t42 empty wide read");
        }
        scrub_stack_16kb();
        mlf_gc_collect(); /* finalizes empty SMALL_INT_TABLEs with slots == NULL */
        if (mlf_gc_is_oldgen_active()) {
            require(mlf_gc_major_count() > majors_before, "t42 empty table Major GC ran");
        }

        MlfValue *empty_pw = mlf_new_int_table();
        g_roots[4] = empty_pw;
        mlf_write_int_table(g_roots[4], g_roots[0], g_roots[2]);
        require(mlf_truth(mlf_eq_int(mlf_read_int_table(g_roots[4], g_roots[0]), g_roots[2])),
                "t42 empty write-promote wide key");

        MlfValue *empty_pa = mlf_new_int_table();
        g_roots[5] = empty_pa;
        require(rd_small(mlf_add_int_table(g_roots[5], g_roots[1], g_roots[3])) == 0,
                "t42 empty add-promote miss returns 0");
        require(mlf_truth(mlf_eq_int(mlf_read_int_table(g_roots[5], g_roots[1]), g_roots[3])),
                "t42 empty add-promote stored value");
        g_roots[4] = g_roots[5] = NULL;
    }

    /* 1b. Exact upper_bound hit-without-grow contract (cap=8, size=5 == upper_bound):
     *     overwriting an existing key, writing/adding a boxed value, or overflowing
     *     a small value on a hit must NEVER grow; only a true 6th-key miss grows. */
    {
        int64_t smax = (INT64_C(1) << 62) - 1;
        MlfValue *tbl = mlf_new_int_table();
        g_roots[9] = tbl;
        for (int64_t k = 10; k < 15; ++k) {
            require(rd_small(mlf_add_int_table(g_roots[9], mk_small(k), mk_small(k))) == 0,
                    "t42 cap8 fill miss");
        }
        void *raw = untag_val(g_roots[9]);
        void *slots_cap8 = rd_ptr_at(raw, 8u);
        require(slots_cap8 != NULL && t42_rd_u32(raw, 16u) == 7u &&
                t42_rd_u32(raw, 20u) == 5u && t42_rd_u32(raw, 24u) == 5u &&
                t42_rd_u8(raw, 29u) == 0u,
                "t42 cap8 exact upper_bound state");
        /* Small overwrite hit at size == upper_bound */
        mlf_write_int_table(g_roots[9], mk_small(10), mk_small(smax));
        require(rd_ptr_at(raw, 8u) == slots_cap8 && t42_rd_u32(raw, 16u) == 7u &&
                t42_rd_u32(raw, 20u) == 5u,
                "t42 cap8 small overwrite hit must not grow");
        /* Overflow slow-add hit (smax + 1 -> boxed 2^62) at size == upper_bound */
        require(rd_small(mlf_add_int_table(g_roots[9], mk_small(10), mk_small(1))) == smax,
                "t42 cap8 overflow hit prev");
        require(rd_ptr_at(raw, 8u) == slots_cap8 && t42_rd_u32(raw, 16u) == 7u &&
                t42_rd_u32(raw, 20u) == 5u && t42_rd_u8(raw, 29u) == 1u,
                "t42 cap8 overflow slow-add hit must not grow");
        /* Boxed-old + 0 slow-add hit at size == upper_bound */
        require(mlf_truth(mlf_eq_int(mlf_add_int_table(g_roots[9], mk_small(10), mk_small(0)), g_roots[0])),
                "t42 cap8 boxed-old add-zero prev");
        require(rd_ptr_at(raw, 8u) == slots_cap8 && t42_rd_u32(raw, 16u) == 7u &&
                t42_rd_u32(raw, 20u) == 5u,
                "t42 cap8 boxed-old slow-add hit must not grow");
        /* Boxed write hit at size == upper_bound */
        mlf_write_int_table(g_roots[9], mk_small(11), g_roots[1]);
        require(rd_ptr_at(raw, 8u) == slots_cap8 && t42_rd_u32(raw, 16u) == 7u &&
                t42_rd_u32(raw, 20u) == 5u,
                "t42 cap8 boxed write hit must not grow");
        /* True 6th-key miss MUST grow cap 8 -> 16 (mask=15, size=6, upper_bound=10) */
        require(rd_small(mlf_add_int_table(g_roots[9], mk_small(15), mk_small(99))) == 0,
                "t42 cap8 true 6th miss");
        require(t42_rd_u32(raw, 16u) == 15u && t42_rd_u32(raw, 20u) == 6u &&
                t42_rd_u32(raw, 24u) == 10u,
                "t42 cap8 true 6th miss must grow to cap 16");
        require(mlf_truth(mlf_eq_int(mlf_read_int_table(g_roots[9], mk_small(10)), g_roots[0])) &&
                mlf_truth(mlf_eq_int(mlf_read_int_table(g_roots[9], mk_small(11)), g_roots[1])) &&
                rd_small(mlf_read_int_table(g_roots[9], mk_small(15))) == 99,
                "t42 cap8->16 entries intact");
        g_roots[9] = NULL;
    }

    /* 2. Wrap-around (i0 == mask, i0 == mask-1) & >=4-slot collision probe chain
     *    in a cap-16 SMALL_INT_TABLE (shift=60, mask=15, upper_bound=10). */
    {
        int64_t bucket15[6];
        int64_t bucket14[2];
        int n15 = 0, n14 = 0;
        for (int64_t cand = 1; (n15 < 6 || n14 < 2) && cand < 100000; ++cand) {
            uint32_t h = t42_small_hash(cand, 60u);
            if (h == 15u && n15 < 6) bucket15[n15++] = cand;
            else if (h == 14u && n14 < 2) bucket14[n14++] = cand;
        }
        require(n15 == 6 && n14 == 2, "t42 failed to synthesize cap-16 collision keys");

        MlfValue *tbl = mlf_new_int_table();
        g_roots[6] = tbl;
        /* Insert 8 keys so table grows 8 -> 16 (size=8 < upper_bound=10) with
         * bucket15[0..5] wrapping from slot 15 across 0..4 (chain length >= 6). */
        for (int i = 0; i < 6; ++i) {
            require(rd_small(mlf_add_int_table(g_roots[6], mk_small(bucket15[i]), mk_small(10 + i))) == 0,
                    "t42 wrap chain miss");
        }
        for (int i = 0; i < 2; ++i) {
            require(rd_small(mlf_add_int_table(g_roots[6], mk_small(bucket14[i]), mk_small(100 + i))) == 0,
                    "t42 mask-1 chain miss");
        }
        /* Hit every position: hit0 (slot 15), hit1 across wrap (slot 0), and
         * deep loop (slots 1..4), plus misses on the same wrap-around chain. */
        for (int i = 0; i < 6; ++i) {
            MlfValue *prev = mlf_add_int_table(g_roots[6], mk_small(bucket15[i]), mk_small(1000));
            require(rd_small(prev) == 10 + i, "t42 wrap chain hit prev");
            require(rd_small(mlf_read_int_table(g_roots[6], mk_small(bucket15[i]))) == 1010 + i,
                    "t42 wrap chain hit updated");
        }
        for (int i = 0; i < 2; ++i) {
            MlfValue *prev = mlf_add_int_table(g_roots[6], mk_small(bucket14[i]), mk_small(2000));
            require(rd_small(prev) == 100 + i, "t42 mask-1 hit prev");
            require(rd_small(mlf_read_int_table(g_roots[6], mk_small(bucket14[i]))) == 2100 + i,
                    "t42 mask-1 hit updated");
        }
        /* Find a 7th distinct key hashing to bucket 15 to test miss past a full
         * wrap-around chain without modifying earlier keys. */
        int64_t miss15 = 0;
        for (int64_t cand = bucket15[5] + 1; cand < 100000; ++cand) {
            if (t42_small_hash(cand, 60u) == 15u) { miss15 = cand; break; }
        }
        require(miss15 != 0, "t42 failed to find miss15");
        require(rd_small(mlf_read_int_table(g_roots[6], mk_small(miss15))) == 0,
                "t42 read miss past wrap chain");
        require(rd_small(mlf_add_int_table(g_roots[6], mk_small(miss15), mk_small(77))) == 0,
                "t42 add miss past wrap chain");
        require(rd_small(mlf_read_int_table(g_roots[6], mk_small(miss15))) == 77,
                "t42 add miss stored");
        g_roots[6] = NULL;
    }

    /* 3. Multi-doubling growth (0 -> 8 -> ... -> 16384), pure-small GC skip
     *    (has_heap_val == 0), overflow to boxed (has_heap_val 0 -> 1) + Major GC
     *    under MLF_GC_VERIFY=2, and promotion preserving all entries. */
    {
        MlfValue *tbl_pure = mlf_new_int_table();
        MlfValue *tbl_ovf = mlf_new_int_table();
        g_roots[7] = tbl_pure;
        g_roots[8] = tbl_ovf;

        for (int64_t k = -5000; k < 5000; ++k) {
            if ((k & 1) == 0) {
                mlf_write_int_table(g_roots[7], mk_small(k), mk_small(k * 2 + 1));
            } else {
                require(rd_small(mlf_add_int_table(g_roots[7], mk_small(k), mk_small(k * 2 + 1))) == 0,
                        "t42 10k growth add miss");
            }
        }
        /* Pure-small table: Major GC exercises has_heap_val==0 O(1) skip + VERIFY=2 check. */
        scrub_stack_16kb();
        mlf_gc_collect();
        for (int64_t k = -5000; k < 5000; ++k) {
            MlfValue *prev = mlf_add_int_table(g_roots[7], mk_small(k), mk_small(3));
            require(rd_small(prev) == k * 2 + 1, "t42 10k hit prev after GC");
            require(rd_small(mlf_read_int_table(g_roots[7], mk_small(k))) == k * 2 + 4,
                    "t42 10k hit value");
        }

        /* Positive & negative 63-bit boundary overflow in mlf_add_int_table:
         * has_heap_val transitions 0 -> 1 and freshly allocated OldGen INTEGERs
         * must survive Major GC with no stack root. */
        int64_t smax = (INT64_C(1) << 62) - 1;
        int64_t smin = -(INT64_C(1) << 62);
        mlf_write_int_table(g_roots[8], mk_small(1), mk_small(smax));
        mlf_write_int_table(g_roots[8], mk_small(2), mk_small(smin));
        mlf_gc_collect(); /* still has_heap_val == 0 */
        require(rd_small(mlf_add_int_table(g_roots[8], mk_small(1), mk_small(1))) == smax,
                "t42 smax+1 overflow prev");
        require(rd_small(mlf_add_int_table(g_roots[8], mk_small(2), mk_small(-1))) == smin,
                "t42 smin-1 overflow prev");
        /* Drop any stack copies of the boxed results and run two Major GCs. */
        scrub_stack_16kb();
        mlf_gc_collect();
        mlf_gc_collect();
        require(mlf_truth(mlf_eq_int(mlf_read_int_table(g_roots[8], mk_small(1)), g_roots[0])),
                "t42 smax+1 boxed value survived Major GC");
        require(mlf_truth(mlf_eq_int(mlf_read_int_table(g_roots[8], mk_small(2)), g_roots[1])),
                "t42 smin-1 boxed value survived Major GC");
        /* Boxed -> small -> boxed round-trip retains has_heap_val == 1 safely. */
        MlfValue *prev_b = mlf_add_int_table(g_roots[8], mk_small(1), mk_small(-1));
        require(mlf_truth(mlf_eq_int(prev_b, g_roots[0])), "t42 boxed-1 prev");
        require(rd_small(mlf_read_int_table(g_roots[8], mk_small(1))) == smax, "t42 boxed-1 small");
        require(rd_small(mlf_add_int_table(g_roots[8], mk_small(1), mk_small(2))) == smax,
                "t42 small+2 re-overflow prev");
        scrub_stack_16kb();
        mlf_gc_collect();
        require(mlf_truth(mlf_eq_int(mlf_read_int_table(g_roots[8], mk_small(1)),
                                     mlf_integer("4611686018427387905"))),
                "t42 re-overflowed boxed value survived Major GC");

        /* Promote populated 10k table with wide key + boxed value and verify all survive GC. */
        mlf_write_int_table(g_roots[7], g_roots[3], g_roots[2]);
        scrub_stack_16kb();
        mlf_gc_collect();
        require(mlf_truth(mlf_eq_int(mlf_read_int_table(g_roots[7], g_roots[3]), g_roots[2])),
                "t42 promoted 10k table wide key");
        for (int64_t k = -5000; k < 5000; ++k) {
            require(rd_small(mlf_read_int_table(g_roots[7], mk_small(k))) == k * 2 + 4,
                    "t42 promoted 10k table small key");
        }
        g_roots[7] = g_roots[8] = NULL;
    }

    for (int i = 0; i < 32; ++i) g_roots[i] = NULL;
    scrub_stack_16kb();
    mlf_gc_collect();
}

int main(int argc, char **argv) {
    mlf_require_runtime_v10_abi();
#if defined(MLF_SELECTOR_QUEUE_TEST)
    if (argc == 2 && strcmp(argv[1], "selector-queue") == 0) {
        mlf_register_roots(&g_roots[0], &g_roots[32]);
        mlf_nursery_limit_stack_for_test(&argc);
        test41_selector_queue();
        return 0;
    }
#endif
#if defined(_WIN32) && !defined(MLF_ALLOCATION_AUDIT)
    if (argc == 3 && strcmp(argv[1], "--win-geom-child") == 0) {
        return run_win_geom_child_entry(argv[2]);
    }
#endif
    if (argc == 2 && strcmp(argv[1], "tenure") == 0) {
        mlf_register_roots(&g_roots[0], &g_roots[32]);
        test12_block_tenured();
        return 0;
    }
    if (argc == 2 && strcmp(argv[1], "promo-stats") == 0) {
        mlf_register_roots(&g_roots[0], &g_roots[32]);
        test29_pr_r1_promo_stats_cli();
        return 0;
    }
    const char *leak_env = getenv("MLF_OLDGEN_LEAK_TEST");
#if !defined(_WIN32) && !defined(MLF_ALLOCATION_AUDIT)
    if (!leak_env || leak_env[0] != '1') {
        test23_nursery_sizing_env_guard();
        test33_lever_r1_multipage_guard_and_cap_matrix();
    }
#elif defined(_WIN32) && !defined(MLF_ALLOCATION_AUDIT)
    if (!leak_env || leak_env[0] != '1') {
        test33_lever_r1_multipage_guard_and_cap_matrix_win();
    }
#endif
    mlf_register_roots(&g_roots[0], &g_roots[32]);
    if (leak_env && leak_env[0] == '1') {
        test21_oldgen_finalizers_bigint_and_khash_upgrade(1);
        test24_oldgen_gmp_external_pressure();
        puts("runtime oldgen leak stress: 100k BIG_INTEGER, external pressure and 2k table upgrades finalized cleanly");
        return 0;
    }
    /* Only the test frames can contain intentional nursery roots. */
    mlf_nursery_limit_stack_for_test(&argc);
    test1_deep_list();
    test2_env_and_rodata();
    test3_st_array_and_freeze();
    test4_remset_uaf_and_khash();
    test5_strings_and_raw_buffers();
    test6_single_transfer_busy();
    test7_direct_slot_thunk();
    test8_large_fresh_old();
    test9_cycles_and_memoize_wb();
    test10_active_stacks_overflow();
    test11_transitive_and_completion_and_roots();
    test12_block_tenured();
    test13_inline_bump_protocol();
    test14_deep_stack_pin_saturation();
    test15_old_gc_hard_cap_under_fsd1();
    test16_static_primitive_table_align16_and_verify2();
    test17_string_static_inline_promotion_and_io();
    test18_uninit_tail_zero_and_prefetch();
    test19_abi_v9_bit3_displacement_and_compact_closures();
    test20_oldgen_weak_prune_remset_uaf_verify2();
    test21_oldgen_finalizers_bigint_and_khash_upgrade(0);
    test22_oldgen_static_unicode_string_indices_verify2();
    test24_oldgen_gmp_external_pressure();
    test25_add_int_table_uninit_slot_major_gc_verify2();
    test26_gc_fast_paths_wide_env_and_lazy_clear();
    test27_string_fast_paths_swar_concat_pack_and_gc_fallback();
    test28_abi_v10_packed_ctor_16b_compact_busy_and_guards();
    test_interior_pin();
    test_slot_fanout();
    test29_pr_r1_multiclass_promo_pin_indirect_and_d13();
    test30_x86_64_unmangled_rbp_minor_and_major_gc();
    test31_lever_r1_indirect_one_hop_and_identities();
    test32_lever_r1_real_packed_same_chunk_and_nursery_entries();
    test34_nursery_4gib_low64k_alignment_guard();
    test35_lever_r2_core_matrix();
    test36_major_at_block_boundary();
    test37_compact_capture_ranges();
    test38_remembered_array_window();
    test39_byte_array_inline_pin_promote_and_mutate();
    test40_phase1a_major_gc_indirect_shortcircuit();
    test41_selectors();
    test42_small_int_table_inline_edges();
#if defined(MLF_ALLOCATION_AUDIT)
    require(nursery_audit_ctors > 0, "expected allocation audit constructor callbacks");
#endif
    puts("runtime nursery: evacuation, write barriers, tenured blocks and inline bump passed");
    return 0;
}
