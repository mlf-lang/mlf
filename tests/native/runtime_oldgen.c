/* Standalone unit & stress test suite for runtime/mlf_oldgen.h (W4-3A Commit 1).
 * Strictly zero <gc/gc.h> dependency!
 */
#if !defined(_WIN32)
#define _DEFAULT_SOURCE 1
#define _POSIX_C_SOURCE 200809L
#endif

#define MLF_OLDGEN_TEST_HOOKS 1
#include "mlf_oldgen.h"

#include <assert.h>
#include <signal.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#if !defined(_WIN32)
#include <sys/wait.h>
#include <unistd.h>
#endif

/* ============================================================================
 * Mock Object Model for Standalone Engine Testing
 * ============================================================================ */

enum {
    MOCK_LEAF = 1,
    MOCK_NODE = 2,
    MOCK_HOLDER = 3,
    MOCK_FIN = 4
};

typedef struct MockObj {
    uint64_t tag;
    uint64_t payload;
    struct MockObj *child;
    void *aux_ptr; /* SPAN_ENV, SPAN_PTR_ARRAY, SPAN_RAW, or SPAN_COMPLETION */
} MockObj;

typedef struct MockEnv {
    uint64_t count;
    void *slots[8];
} MockEnv;

typedef struct MockCompletion {
    uint64_t magic;
    MockObj *target;
} MockCompletion;

#define MAX_ROOTS 4096
static void *g_roots[MAX_ROOTS];
static uint8_t g_root_kind[MAX_ROOTS];
static size_t g_root_count;

/* Mock remset for P0-1 Weak-Prune verification */
#define MAX_REMSET 512
static void *g_remset[MAX_REMSET];
static size_t g_remset_count;
static size_t g_weak_prune_calls;

/* Finalizer tracking */
static size_t g_fin_fired;
static uint64_t g_fin_sum;

/* Hook counters */
static size_t g_pre_major_calls;
static size_t g_verify_after_sweep_calls;

static void root_clear(void) { g_root_count = 0; }
static void root_add(void *p, uint8_t kind) {
    assert(g_root_count < MAX_ROOTS);
    g_roots[g_root_count] = p;
    g_root_kind[g_root_count] = kind;
    ++g_root_count;
}

static void hook_trace_roots(void) {
    for (size_t i = 0; i < g_root_count; ++i) {
        if (!g_roots[i]) continue;
        switch (g_root_kind[i]) {
        case OLD_SPAN_OBJ: old_mark_obj_ptr(g_roots[i]); break;
        case OLD_SPAN_ENV: old_mark_env_ptr(g_roots[i]); break;
        case OLD_SPAN_PTR_ARRAY: old_mark_ptr_array_ptr(g_roots[i]); break;
        case OLD_SPAN_RAW: old_mark_raw_leaf(g_roots[i]); break;
        case OLD_SPAN_COMPLETION: old_mark_completion_ptr(g_roots[i]); break;
        default: abort();
        }
    }
}

static void hook_trace_obj(void *obj, size_t slot_or_payload_bytes, int is_large) {
    (void)is_large;
    MockObj *m = (MockObj *)obj;
    if (slot_or_payload_bytes < sizeof(MockObj)) return;
    if (m->tag == MOCK_NODE) {
        if (m->child) old_mark_obj_ptr(m->child);
    } else if (m->tag == MOCK_HOLDER) {
        if (m->child) old_mark_obj_ptr(m->child);
        if (m->aux_ptr) {
            if (m->payload == OLD_SPAN_ENV) old_mark_env_ptr(m->aux_ptr);
            else if (m->payload == OLD_SPAN_PTR_ARRAY) old_mark_ptr_array_ptr(m->aux_ptr);
            else if (m->payload == OLD_SPAN_RAW) old_mark_raw_leaf(m->aux_ptr);
            else if (m->payload == OLD_SPAN_COMPLETION) old_mark_completion_ptr(m->aux_ptr);
            else if (m->payload == 99u) old_mark_env_or_obj_ptr(m->aux_ptr);
        }
    }
}

static void hook_trace_env(void *env) {
    MockEnv *e = (MockEnv *)env;
    for (uint64_t i = 0; i < e->count && i < 8u; ++i) {
        if (e->slots[i]) old_mark_obj_ptr(e->slots[i]);
    }
}

static void hook_trace_completion(void *ptr, uint32_t ckind) {
    MockCompletion *c = (MockCompletion *)ptr;
    assert(ckind == 7u || ckind == 42u);
    if (c->target) old_mark_obj_ptr(c->target);
}

static void hook_weak_prune_remsets(void) {
    ++g_weak_prune_calls;
    size_t keep = 0;
    for (size_t i = 0; i < g_remset_count; ++i) {
        if (old_owner_is_marked(g_remset[i])) {
            g_remset[keep++] = g_remset[i];
        }
    }
    g_remset_count = keep;
}

static void hook_finalize_obj(void *obj) {
    MockObj *m = (MockObj *)obj;
    assert(m->tag == MOCK_FIN);
    ++g_fin_fired;
    g_fin_sum += m->payload;
}

static void hook_verify_after_sweep(void) {
    ++g_verify_after_sweep_calls;
}

static void hook_pre_major_gc(void) {
    ++g_pre_major_calls;
}

/* XOR hide/unhide prevents conservative C stack scan from seeing test-only handles. */
#define HIDE_KEY ((uintptr_t)UINT64_C(0x5A5A5A5A5A5A5A5A))
static inline uintptr_t hide_ptr(const void *p) { return (uintptr_t)p ^ HIDE_KEY; }
static inline void *unhide_ptr(uintptr_t h) { return (void *)(h ^ HIDE_KEY); }

/* Scrub current thread's lower stack frame before GC so stale registers/slots do not pin dead objs. */
static MLF_NOINLINE MLF_NO_ASAN void scrub_stack_frame(void) {
    volatile uint64_t buf[1024];
    for (size_t i = 0; i < 1024; ++i) buf[i] = 0u;
    MLF_KEEP_ALIVE(&buf);
}

static MLF_NOINLINE MLF_NO_ASAN void clean_collect(void) {
    scrub_stack_frame();
    old_collect();
}

/* ============================================================================
 * Test 1: Geometry, All 28 Size Classes, 5 SpanKinds, Empty Sentinels, Live Query
 * ============================================================================ */

static MLF_NOINLINE void test_classes_and_sentinels_body(void) {
    root_clear();

    /* Empty sentinels (P0-7) */
    void *empty_pa = old_alloc_ptr_array(0u);
    void *empty_raw = old_alloc_raw(0u);
    assert(empty_pa == (void *)old_empty_ptr_array_sentinel);
    assert(empty_raw == (void *)old_empty_raw_sentinel);
    old_mark_ptr_array_ptr(empty_pa);
    old_mark_raw_leaf(empty_raw);

    /* All 28 size classes across OBJ, ENV, RAW */
    for (size_t c = 0; c < OLD_NUM_CLASSES; ++c) {
        size_t sz = old_class_sizes[c];
        void *o = old_alloc_obj(sz);
        assert(((uintptr_t)o & 15u) == 0u);
        /* Verify mandatory full-slot zeroing (P0-3) */
        const uint8_t *b = (const uint8_t *)o;
        for (size_t i = 0; i < sz; ++i) assert(b[i] == 0u);
        assert(old_is_live_obj_ptr(o) == 1);
        assert(old_is_live_obj_ptr((const char *)o + 8) == 0);
        if (sz >= sizeof(MockObj)) {
            ((MockObj *)o)->tag = MOCK_LEAF;
            ((MockObj *)o)->payload = (uint64_t)c + 100u;
        }
        root_add(o, OLD_SPAN_OBJ);

        void *e = old_alloc_env(sz);
        assert(((uintptr_t)e & 15u) == 0u);
        for (size_t i = 0; i < sz; ++i) assert(((const uint8_t *)e)[i] == 0u);
        root_add(e, OLD_SPAN_ENV);

        void *r = old_alloc_raw(sz);
        assert(old_claim_raw_capacity(r, sz) == sz);
        assert(((uintptr_t)r & 15u) == 0u);
        memset(r, (int)(0x20 + c), sz);
        root_add(r, OLD_SPAN_RAW);
    }

    /* Small PTR_ARRAY and COMPLETION */
    MockObj *leaf = (MockObj *)old_alloc_obj(sizeof(MockObj));
    leaf->tag = MOCK_LEAF;
    leaf->payload = 0xCAFEBABEu;
    void **cells = (void **)old_alloc_ptr_array(4u);
    assert(((uintptr_t)cells & 15u) == 0u);
    cells[0] = leaf;
    cells[1] = (void *)((uintptr_t)leaf | 8u); /* Bit-3 tagged */
    cells[2] = (void *)(uintptr_t)0x12345u;     /* Odd tagged non-pointer ignored */
    cells[3] = NULL;
    root_add(cells, OLD_SPAN_PTR_ARRAY);

    MockObj *comp_child = (MockObj *)old_alloc_obj(sizeof(MockObj));
    comp_child->tag = MOCK_LEAF;
    comp_child->payload = 0xFEEDFACEu;
    MockCompletion *comp = (MockCompletion *)old_alloc_completion(7u, sizeof(MockCompletion));
    assert(((uintptr_t)comp & 15u) == 0u);
    comp->magic = 0x11223344u;
    comp->target = comp_child;
    root_add(comp, OLD_SPAN_COMPLETION);

    /* P0-2 test: immediate bit-patterns (small int/bool/nullary) inside Old-Gen range
     * MUST be safely ignored by old_mark_env_or_obj_ptr / old_mark_obj_ptr / old_mark_env_ptr! */
    size_t pending = old_mark_top;
    old_mark_env_or_obj_ptr((const void *)((uintptr_t)leaf | 1u));
    old_mark_env_or_obj_ptr((const void *)((uintptr_t)leaf | 2u));
    old_mark_env_or_obj_ptr((const void *)((uintptr_t)leaf | 4u));
    old_mark_obj_ptr((const void *)((uintptr_t)leaf | 1u));
    old_mark_env_ptr((const void *)((uintptr_t)leaf | 2u));
    old_mark_obj_ptr(NULL);
#if UINTPTR_MAX > 0xFFFFFFFFu
    /* A non-heap word whose low 48 bits name a real slot cannot alias it. */
    uintptr_t outside = (uintptr_t)leaf | (UINT64_C(1) << 48);
    assert(old_dir_get_slot_raw(outside) == OLD_DIR_NONE);
    old_mark_obj_ptr((const void *)outside);
#endif
    assert(old_mark_top == pending);

    clean_collect();
    assert(leaf->payload == 0xCAFEBABEu);
    assert(comp_child->payload == 0xFEEDFACEu);
    assert(old_is_live_obj_ptr(leaf) == 1);
    assert(old_is_live_obj_ptr(comp_child) == 1);
    root_clear();
}

static MLF_NOINLINE void test_classes_and_sentinels(void) {
    printf("[1] Testing 33 size classes, 5 SpanKinds, sentinels, and old_is_live_obj_ptr...\n");
    test_classes_and_sentinels_body();
    clean_collect();
    assert(old_stats.live_bytes == 0u);
    printf("    PASS (33 classes + 5 kinds + sentinels + zero-leak sweep)\n");
}

/* ============================================================================
 * Test 2: P0-2 Large Object Multi-Sibling Collision & Multi-2MiB-Slot Unmap
 * ============================================================================ */

static MLF_NOINLINE void test_large_objects_p0_2_body(int *out_shared, uintptr_t *out_big_hdr_hidden,
                                                      size_t *out_mapped_with_3m) {
    root_clear();

    /* Allocate 64 large objects (20 KiB..80 KiB, > OLD_MAX_SMALL_SIZE): siblings share 2 MiB slots! */
    enum { N_LARGE = 64 };
    uintptr_t hidden[N_LARGE];
    for (int i = 0; i < N_LARGE; ++i) {
        size_t sz = OLD_MAX_SMALL_SIZE + 4096u * (size_t)(1 + (i % 15)); /* 20..76 KiB */
        MockObj *o = (MockObj *)old_alloc_obj(sz);
        assert(((uintptr_t)o & 15u) == 0u);
        o->tag = MOCK_LEAF;
        o->payload = (uint64_t)(0xA000 + i);
        assert(old_is_live_obj_ptr(o) == 1);
        hidden[i] = hide_ptr(o);
        if ((i & 1) == 1) {
            root_add(o, OLD_SPAN_OBJ);
        }
    }

    /* Confirm at least one surviving sibling shared a 2 MiB slot with a dead sibling */
    int shared_slots = 0;
    for (int i = 0; i < N_LARGE; i += 2) {
        uintptr_t dead_slot = ((uintptr_t)unhide_ptr(hidden[i]) - sizeof(OldLargeHeader)) >> OLD_CHUNK_SHIFT;
        for (int j = 1; j < N_LARGE; j += 2) {
            uintptr_t live_slot = ((uintptr_t)unhide_ptr(hidden[j]) - sizeof(OldLargeHeader)) >> OLD_CHUNK_SHIFT;
            if (dead_slot == live_slot) { ++shared_slots; break; }
        }
    }
    assert(shared_slots > 0);
    *out_shared = shared_slots;

    size_t mapped_before = (size_t)old_stats.mapped_bytes;
    /* Run 3 consecutive Major GCs: surviving siblings MUST stay in old_dir & survive! */
    for (int gc = 0; gc < 3; ++gc) {
        clean_collect();
        for (int j = 1; j < N_LARGE; j += 2) {
            MockObj *live_o = (MockObj *)unhide_ptr(hidden[j]);
            assert(live_o->tag == MOCK_LEAF);
            assert(live_o->payload == (uint64_t)(0xA000 + j));
            assert(old_is_live_obj_ptr(live_o) == 1);
        }
    }
    assert(old_stats.mapped_bytes < mapped_before);

    /* Multi-2MiB-slot (> 2 MiB) Large Object + Large PTR_ARRAY + Large COMPLETION + Large RAW */
    size_t big_sz = 3u * 1024u * 1024u + 12345u;
    uint8_t *big_raw = (uint8_t *)old_alloc_raw(big_sz);
    size_t capacity = old_claim_raw_capacity(big_raw, big_sz);
    old_large_rebuild_index();
    OldLargeHeader *raw_header = old_large_find_enclosing((uintptr_t)big_raw);
    assert(raw_header && capacity == raw_header->map_bytes - sizeof(*raw_header));
    assert(capacity >= big_sz);
    assert(old_large_find_enclosing((uintptr_t)big_raw + capacity - 1u) == raw_header);
    assert(old_large_find_enclosing((uintptr_t)big_raw + capacity) != raw_header);
    big_raw[0] = 0x55;
    big_raw[big_sz - 1u] = 0xAA;
    uintptr_t big_hdr = (uintptr_t)big_raw - sizeof(OldLargeHeader);
    assert(old_dir_lookup(big_hdr) == OLD_DIR_LARGE);
    assert(old_dir_lookup(big_hdr + OLD_CHUNK_SIZE) == OLD_DIR_LARGE);

    MockObj *big_arr_child = (MockObj *)old_alloc_obj(sizeof(MockObj));
    big_arr_child->tag = MOCK_LEAF;
    big_arr_child->payload = 0x7777u;
    void **big_arr = (void **)old_alloc_ptr_array(2560u); /* 20480 B > 16384 B -> Large! */
    big_arr[2559] = big_arr_child;

    MockObj *big_comp_child = (MockObj *)old_alloc_obj(sizeof(MockObj));
    big_comp_child->tag = MOCK_LEAF;
    big_comp_child->payload = 0x8888u;
    MockCompletion *big_comp = (MockCompletion *)old_alloc_completion(42u, OLD_MAX_SMALL_SIZE + 4096u);
    big_comp->target = big_comp_child;

    root_add(big_raw, OLD_SPAN_RAW);
    root_add(big_arr, OLD_SPAN_PTR_ARRAY);
    root_add(big_comp, OLD_SPAN_COMPLETION);

    *out_mapped_with_3m = (size_t)old_stats.mapped_bytes;
    clean_collect();
    assert(big_raw[0] == 0x55 && big_raw[big_sz - 1u] == 0xAA);
    assert(big_arr_child->payload == 0x7777u);
    assert(big_comp_child->payload == 0x8888u);

    *out_big_hdr_hidden = hide_ptr((void *)big_hdr);
    root_clear();
}

static MLF_NOINLINE void test_large_objects_p0_2(void) {
    printf("[2] Testing P0-2 Large Object sibling collisions, >2MiB multi-slot, and all 5 kinds...\n");
    int shared_slots = 0;
    uintptr_t big_hdr_hidden = 0;
    size_t mapped_with_3m = 0;
    test_large_objects_p0_2_body(&shared_slots, &big_hdr_hidden, &mapped_with_3m);
    clean_collect();

    assert(old_large_count == 0u);
    assert(old_stats.live_bytes == 0u);
    assert(mapped_with_3m - (size_t)old_stats.mapped_bytes >= 3u * 1024u * 1024u);
    uintptr_t h_addr = (uintptr_t)unhide_ptr(big_hdr_hidden);
    assert(old_dir_lookup(h_addr) == OLD_DIR_NONE);
    assert(old_dir_lookup(h_addr + OLD_CHUNK_SIZE) == OLD_DIR_NONE);
    printf("    PASS (shared_slots=%d, 3 MiB multi-slot unmapped cleanly)\n", shared_slots);
}

/* ============================================================================
 * Test 3: OPT-1 Active Bump & Recycled Freelist Flush Before Major GC
 * ============================================================================ */

static MLF_NOINLINE void test_active_pool_flush_phase1(void) {
    for (int i = 0; i < 128; ++i) {
        MockObj *o = (MockObj *)old_alloc_obj(64u);
        o->tag = MOCK_LEAF;
        o->payload = (uint64_t)i;
        if (i < 50) root_add(o, OLD_SPAN_OBJ);
    }
}

static MLF_NOINLINE void test_active_pool_flush_phase2(void) {
    uint8_t cls = old_class_for_size(64u);
    MockObj *recycled = (MockObj *)old_alloc_obj(64u);
    recycled->tag = MOCK_LEAF;
    recycled->payload = 9999u;
    OldPoolCursor *cur = &old_pools[OLD_SPAN_OBJ][cls].active;
    assert(cur->mode == 2u);
    assert(old_is_live_obj_ptr(recycled) == 1);
    /* Independently pick a free slot from cursor bitmap (not equal to recycled). */
    void *free_slot = NULL;
    for (size_t w = 0; w < OLD_SPAN_BITMAP_WORDS; ++w) {
        if (cur->free_bits[w] != 0u) {
            unsigned bit = old_ctz64(cur->free_bits[w]);
            free_slot = cur->span_start + ((((size_t)w << 6) + bit) << OLD_GRANULE_SHIFT);
            break;
        }
    }
    assert(free_slot != NULL && free_slot != (void *)recycled);
    assert(old_is_live_obj_ptr(free_slot) == 0);
    root_add(recycled, OLD_SPAN_OBJ);
}

static MLF_NOINLINE void test_active_pool_flush_opt1(void) {
    printf("[3] Testing OPT-1 Per-Span bump_ptr & recycled freelist active flush...\n");
    root_clear();
    test_active_pool_flush_phase1();
    clean_collect();
    assert(old_stats.live_bytes == 50u * 64u);

    test_active_pool_flush_phase2();
    clean_collect();
    assert(old_stats.live_bytes == 51u * 64u);

    root_clear();
    clean_collect();
    assert(old_stats.live_bytes == 0u);
    printf("    PASS (fresh bump + recycled freelist flush & live-ptr check)\n");
}

/* ============================================================================
 * Test 4: OPT-2 & P1-5 Deep 100k Chain + Forced Mark-Stack Overflow Convergence
 * ============================================================================ */

/* Newly traced children can grow the stack while other roots are pending. */
static MLF_NOINLINE void build_root_chains(size_t width) {
    for (size_t i = 0; i < width; ++i) {
        MockObj *leaf = (MockObj *)old_alloc_obj(64u);
        leaf->tag = MOCK_LEAF;
        leaf->payload = (uint64_t)i;
        MockObj *root = (MockObj *)old_alloc_obj(64u);
        root->tag = MOCK_NODE;
        root->child = leaf;
        root_add(root, OLD_SPAN_OBJ);
    }
}

static MLF_NOINLINE void check_root_chains(size_t width) {
    for (size_t i = 0; i < width; ++i) {
        const MockObj *root = (const MockObj *)g_roots[i];
        assert(old_is_live_obj_ptr(root) && root->tag == MOCK_NODE);
        assert(old_is_live_obj_ptr(root->child) && root->child->tag == MOCK_LEAF);
        assert(root->child->payload == (uint64_t)i);
    }
}

static MLF_NOINLINE void test_mark_frontiers(void) {
    const size_t widths[] = {1u, 7u, 8u, 9u, 15u, 16u, 17u, 33u};
    for (size_t i = 0; i < sizeof(widths) / sizeof(widths[0]); ++i) {
        root_clear();
        build_root_chains(widths[i]);
        clean_collect();
        assert(old_stats.live_bytes == widths[i] * 128u);
        check_root_chains(widths[i]);
        root_clear();
        clean_collect();
        assert(old_stats.live_bytes == 0u);
    }
}

static MLF_NOINLINE void test_deep_chain_build(size_t N, size_t fanout, size_t branch_len) {
    MockObj *head = NULL;
    for (size_t i = 0; i < N; ++i) {
        MockObj *n = (MockObj *)old_alloc_obj(sizeof(MockObj));
        n->tag = MOCK_NODE;
        n->payload = (uint64_t)i;
        n->child = head;
        head = n;
    }
    root_add(head, OLD_SPAN_OBJ);

    /* Wide 512-way fan-out PTR_ARRAY to guarantee mark-stack overflow when hard_cap == 32! */
    void **fan = (void **)old_alloc_ptr_array(fanout);
    for (size_t b = 0; b < fanout; ++b) {
        MockObj *bh = NULL;
        for (size_t k = 0; k < branch_len; ++k) {
            MockObj *n = (MockObj *)old_alloc_obj(sizeof(MockObj));
            n->tag = MOCK_NODE;
            n->payload = (uint64_t)(b * 1000u + k);
            n->child = bh;
            bh = n;
        }
        fan[b] = bh;
    }
    root_add(fan, OLD_SPAN_PTR_ARRAY);
}

static MLF_NOINLINE void test_deep_chain_verify(size_t N, size_t fanout, size_t branch_len) {
    MockObj *cur = (MockObj *)g_roots[0];
    for (size_t i = N; i > 0; --i) {
        assert(cur != NULL);
        assert(cur->tag == MOCK_NODE);
        assert(cur->payload == (uint64_t)(i - 1u));
        cur = cur->child;
    }
    assert(cur == NULL);

    void **fan = (void **)g_roots[1];
    for (size_t b = 0; b < fanout; ++b) {
        MockObj *bc = (MockObj *)fan[b];
        for (size_t k = branch_len; k > 0; --k) {
            assert(bc != NULL);
            assert(bc->tag == MOCK_NODE);
            assert(bc->payload == (uint64_t)(b * 1000u + (k - 1u)));
            bc = bc->child;
        }
        assert(bc == NULL);
    }
}

static MLF_NOINLINE void test_deep_chain_and_overflow(void) {
    printf("[4] Testing OPT-2/P1-5 100,000-node deep chain & mark-stack overflow convergence...\n");
    root_clear();

    const size_t N = 100000u;
    const size_t fanout = 512u;
    const size_t branch_len = 16u;
    test_deep_chain_build(N, fanout, branch_len);

    /* Force massive mark-stack overflow with tiny 32-entry hard cap! */
    old_mark_hard_cap = 32u;
    old_mark_cap = 0u;
    old_sys_free(old_mark_stack);
    old_mark_stack = NULL;

    uint64_t ov_before = old_stats.mark_overflows;
    clean_collect();
    assert(old_stats.mark_overflows > ov_before);
    assert(old_stats.live_bytes >= (N + fanout * branch_len) * sizeof(MockObj));

    test_deep_chain_verify(N, fanout, branch_len);

    /* Restore unlimited mark stack, drop head, verify complete reclamation */
    old_mark_hard_cap = 0u;
    root_clear();
    clean_collect();
    assert(old_stats.live_bytes == 0u);
    printf("    PASS (100k chain + 512x16 fanout survived %" PRIu64 " forced overflows, then 100%% reclaimed)\n",
           old_stats.mark_overflows - ov_before);
}

/* ============================================================================
 * Test 5: OPT-3 Most-Full-First + Whole-Chunk munmap (>8 cached) + Idle Advise
 * ============================================================================ */

static MLF_NOINLINE void test_chunk_peak_alloc(void) {
    /* Root 13,000 x 2048B OBJ slots (~26 MiB) via a Large PTR_ARRAY so >= 12 chunks stay live! */
    const size_t N = 13000u;
    void **arr = (void **)old_alloc_ptr_array(N);
    root_add(arr, OLD_SPAN_PTR_ARRAY);
    for (size_t i = 0; i < N; ++i) {
        MockObj *o = (MockObj *)old_alloc_obj(2048u);
        o->tag = MOCK_LEAF;
        o->payload = (uint64_t)i;
        arr[i] = o;
    }
}

static MLF_NOINLINE void test_mff_helper(void) {
    /* Create two 128B spans (capacity = 128 slots each):
     * Span 1: keep 20/128 (partial_low); Span 2: keep 100/128 (partial_high). */
    uintptr_t s1_addr = 0, s2_addr = 0;
    for (int i = 0; i < 128; ++i) {
        MockObj *o = (MockObj *)old_alloc_obj(128u);
        o->tag = MOCK_LEAF;
        o->payload = (uint64_t)i;
        if (i == 0) s1_addr = (uintptr_t)o & ~(uintptr_t)OLD_SPAN_MASK;
        if (i < 20) root_add(o, OLD_SPAN_OBJ);
    }
    for (int i = 0; i < 128; ++i) {
        MockObj *o = (MockObj *)old_alloc_obj(128u);
        o->tag = MOCK_LEAF;
        o->payload = (uint64_t)(1000 + i);
        if (i == 0) s2_addr = (uintptr_t)o & ~(uintptr_t)OLD_SPAN_MASK;
        if (i < 100) root_add(o, OLD_SPAN_OBJ);
    }
    assert(s1_addr != s2_addr);
    clean_collect();

    /* Next allocation of 128B MUST pick s2 (partial_high) BEFORE s1 (partial_low)! */
    MockObj *picked = (MockObj *)old_alloc_obj(128u);
    assert(((uintptr_t)picked & ~(uintptr_t)OLD_SPAN_MASK) == s2_addr);
    (void)picked;
    root_clear();
}

static MLF_NOINLINE void test_idle_advise_helper(void) {
    /* Keep 1 live object in a chunk with >= 70 freed spans, run 2 GCs to exercise idle advise */
    MockObj *anchor = (MockObj *)old_alloc_obj(32u);
    anchor->tag = MOCK_LEAF;
    anchor->payload = 0x12345678u;
    root_add(anchor, OLD_SPAN_OBJ);
    for (size_t i = 0; i < 80u * 8u; ++i) {
        void *tmp = old_alloc_raw(2048u); /* 80 spans */
        *(uint64_t *)tmp = i;
    }
    clean_collect();
    clean_collect();
    assert(((MockObj *)g_roots[0])->payload == 0x12345678u);
    root_clear();
}

static MLF_NOINLINE void test_most_full_first_and_chunk_return(void) {
    printf("[5] Testing OPT-3 Most-Full-First, whole-chunk OS unmap, and idle-span advise...\n");
    root_clear();
    test_mff_helper();
    clean_collect();

    /* Build a real >= 26 MiB live peak (>= 12 chunks), then release & unmap! */
    uint64_t unmapped_before = old_stats.unmapped_bytes;
    test_chunk_peak_alloc();
    assert(old_chunk_count >= 12u);
    root_clear();
    clean_collect();
    assert(old_stats.live_bytes == 0u);
    assert(old_chunk_count <= OLD_MAX_CACHED_EMPTY_CHUNKS);
    assert(old_stats.unmapped_bytes - unmapped_before >= 4u * OLD_CHUNK_SIZE);

    test_idle_advise_helper();
    clean_collect();
    printf("    PASS (partial_high picked first, chunks=%zu<=%u, unmapped +%" PRIu64 " MiB)\n",
           old_chunk_count, OLD_MAX_CACHED_EMPTY_CHUNKS,
           (old_stats.unmapped_bytes - unmapped_before) / (1024u * 1024u));
}

/* ============================================================================
 * Test 6: P0-7 Conservative C Stack Roots (LSR Cursors, Unaligned RAW, Negative)
 * ============================================================================ */

static MLF_NOINLINE uintptr_t alloc_dead_raw_hidden(void) {
    char *dead_raw = (char *)old_alloc_raw(64u);
    dead_raw[0] = 'X';
    return hide_ptr(dead_raw);
}

static MLF_NOINLINE void run_c_stack_pinning_test(void) {
    /* Pin ONLY via C stack interior pointers — zero entries in g_roots! */
    MockObj *obj48 = (MockObj *)old_alloc_obj(48u);
    obj48->tag = MOCK_LEAF;
    obj48->payload = 0x1001u;
    volatile uintptr_t obj_lsr = (uintptr_t)obj48 + 40u; /* >=48B 8B-aligned LSR cursor */
    uintptr_t h_obj48 = hide_ptr(obj48);
    obj48 = NULL;

    MockObj *env_child = (MockObj *)old_alloc_obj(sizeof(MockObj));
    env_child->tag = MOCK_LEAF;
    env_child->payload = 0x2002u;
    MockEnv *env = (MockEnv *)old_alloc_env(sizeof(MockEnv));
    env->count = 1u;
    env->slots[0] = env_child;
    volatile uintptr_t env_lsr = (uintptr_t)env + 16u; /* SPAN_ENV interior cursor */
    uintptr_t h_env_child = hide_ptr(env_child);
    env = NULL;
    env_child = NULL;

    MockObj *pa_child = (MockObj *)old_alloc_obj(sizeof(MockObj));
    pa_child->tag = MOCK_LEAF;
    pa_child->payload = 0x3003u;
    void **pa = (void **)old_alloc_ptr_array(6u);
    pa[3] = pa_child;
    volatile uintptr_t pa_lsr = (uintptr_t)&pa[3]; /* SPAN_PTR_ARRAY interior cursor */
    uintptr_t h_pa_child = hide_ptr(pa_child);
    pa = NULL;
    pa_child = NULL;

    /* SPAN_RAW UNALIGNED +3 char* cursor (small AND large!) */
    char *raw_small = (char *)old_alloc_raw(64u);
    memcpy(raw_small, "hello-unaligned-small!", 23u);
    volatile uintptr_t raw_small_unaligned = (uintptr_t)raw_small + 3u;
    uintptr_t h_raw_small = hide_ptr(raw_small);
    raw_small = NULL;

    char *raw_large = (char *)old_alloc_raw(OLD_MAX_SMALL_SIZE + 8192u);
    memcpy(raw_large, "hello-unaligned-large!", 23u);
    volatile uintptr_t raw_large_unaligned = (uintptr_t)raw_large + 5u;
    uintptr_t h_raw_large = hide_ptr(raw_large);
    raw_large = NULL;

    /* SPAN_COMPLETION interior +8 cursor */
    MockObj *comp_child = (MockObj *)old_alloc_obj(sizeof(MockObj));
    comp_child->tag = MOCK_LEAF;
    comp_child->payload = 0x4004u;
    MockCompletion *comp = (MockCompletion *)old_alloc_completion(7u, sizeof(MockCompletion));
    comp->target = comp_child;
    volatile uintptr_t comp_lsr = (uintptr_t)comp + 8u;
    uintptr_t h_comp_child = hide_ptr(comp_child);
    comp = NULL;
    comp_child = NULL;

    /* Unreferenced sibling RAW that MUST be swept (allocated in separate frame so zero register spill) */
    uintptr_t h_dead_raw = alloc_dead_raw_hidden();

    MLF_KEEP_ALIVE(&obj_lsr);
    MLF_KEEP_ALIVE(&env_lsr);
    MLF_KEEP_ALIVE(&pa_lsr);
    MLF_KEEP_ALIVE(&raw_small_unaligned);
    MLF_KEEP_ALIVE(&raw_large_unaligned);
    MLF_KEEP_ALIVE(&comp_lsr);

    clean_collect();

    assert(((MockObj *)unhide_ptr(h_obj48))->payload == 0x1001u);
    assert(((MockObj *)unhide_ptr(h_env_child))->payload == 0x2002u);
    assert(((MockObj *)unhide_ptr(h_pa_child))->payload == 0x3003u);
    assert(memcmp(unhide_ptr(h_raw_small), "hello-unaligned-small!", 23u) == 0);
    assert(memcmp(unhide_ptr(h_raw_large), "hello-unaligned-large!", 23u) == 0);
    assert(((MockObj *)unhide_ptr(h_comp_child))->payload == 0x4004u);

    /* Verify dead_raw was NOT marked */
    uintptr_t dr = (uintptr_t)unhide_ptr(h_dead_raw);
    OldChunkHeader *dch = (OldChunkHeader *)(dr & ~(uintptr_t)OLD_CHUNK_MASK);
    size_t dg = (size_t)((dr & OLD_CHUNK_MASK) >> OLD_GRANULE_SHIFT);
    assert(((dch->alloc_bits[dg >> 6] >> (dg & 63u)) & 1u) == 0u);

    /* Negative controls: calling old_mark_conservative_word on a dead slot or chunk header does nothing! */
    old_mark_conservative_word(dr);
    assert(((dch->mark_bits[dg >> 6] >> (dg & 63u)) & 1u) == 0u);
    old_mark_conservative_word((uintptr_t)dch + 128u); /* inside 64 KiB chunk header */

    /* Keep volatiles alive across the assertions */
    (void)obj_lsr;
    (void)env_lsr;
    (void)pa_lsr;
    (void)raw_small_unaligned;
    (void)raw_large_unaligned;
    (void)comp_lsr;
}

static MLF_NOINLINE void test_conservative_c_stack_p0_7(void) {
    printf("[6] Testing P0-7 conservative C stack LSR cursors, unaligned SPAN_RAW, & negative controls...\n");
    root_clear();
    run_c_stack_pinning_test();
    clean_collect();
    assert(old_stats.live_bytes == 0u);
    printf("    PASS (all 5 SpanKinds pinned via interior/unaligned C stack cursors; dead/header rejected)\n");
}

/* ============================================================================
 * Test 7 & 8: P0-1 Weak-Prune Remsets + Finalizer Side-List
 * ============================================================================ */

static MLF_NOINLINE void test_weak_prune_populate(uint64_t *out_dead_sum, uint64_t *out_live_sum) {
    for (int i = 0; i < 20; ++i) {
        size_t sz = (i < 10) ? sizeof(MockObj) : (OLD_MAX_SMALL_SIZE + 4096u);
        MockObj *o = (MockObj *)old_alloc_obj(sz);
        o->tag = MOCK_LEAF;
        o->payload = (uint64_t)i;
        g_remset[g_remset_count++] = o;
        if ((i & 1) == 0) root_add(o, OLD_SPAN_OBJ);
    }

    uint64_t expected_dead_sum = 0;
    uint64_t expected_live_sum = 0;
    for (int i = 0; i < 500; ++i) {
        MockObj *f = (MockObj *)old_alloc_obj(sizeof(MockObj));
        f->tag = MOCK_FIN;
        f->payload = (uint64_t)(i + 1);
        old_register_finalizer(f);
        if (i < 200) {
            root_add(f, OLD_SPAN_OBJ);
            expected_live_sum += (uint64_t)(i + 1);
        } else {
            expected_dead_sum += (uint64_t)(i + 1);
        }
    }
    *out_dead_sum = expected_dead_sum;
    *out_live_sum = expected_live_sum;
}

static MLF_NOINLINE void test_weak_prune_check_survivors(void) {
    for (size_t i = 0; i < g_remset_count; ++i) {
        assert((((MockObj *)g_remset[i])->payload & 1u) == 0u);
    }
}

static MLF_NOINLINE void test_weak_prune_and_finalizers(void) {
    printf("[7] Testing P0-1 Weak-Prune remset callback & finalizer side-list...\n");
    root_clear();
    g_remset_count = 0;
    g_weak_prune_calls = 0;
    g_fin_fired = 0;
    g_fin_sum = 0;

    uint64_t expected_dead_sum = 0;
    uint64_t expected_live_sum = 0;
    test_weak_prune_populate(&expected_dead_sum, &expected_live_sum);

    clean_collect();
    assert(g_weak_prune_calls >= 1u);
    assert(g_remset_count == 10u);
    test_weak_prune_check_survivors();
    assert(g_fin_fired == 300u);
    assert(g_fin_sum == expected_dead_sum);
    assert(old_fin_count == 200u);

    /* Drop remaining roots -> remaining 10 remset entries pruned & 200 finalizers fire */
    root_clear();
    clean_collect();
    assert(g_remset_count == 0u);
    assert(g_fin_fired == 500u);
    assert(g_fin_sum == expected_dead_sum + expected_live_sum);
    assert(old_fin_count == 0u);
    assert(old_stats.live_bytes == 0u);
    printf("    PASS (weak-prune 20->10->0, finalizers 300+200=500 exact)\n");
}

/* ============================================================================
 * Test 9: VERIFY=1 (0xDD Poison) & VERIFY=2 (PROT_NONE Hardware SIGSEGV)
 * ============================================================================ */

static MLF_NOINLINE uintptr_t alloc_verify1_pair(void) {
    MockObj *keep = (MockObj *)old_alloc_obj(64u);
    keep->tag = MOCK_LEAF;
    keep->payload = 0x1111u;
    MockObj *dead = (MockObj *)old_alloc_obj(64u);
    dead->tag = MOCK_LEAF;
    dead->payload = 0x2222u;
    root_add(keep, OLD_SPAN_OBJ);
    return hide_ptr(dead);
}

static MLF_NOINLINE uintptr_t alloc_verify2_victim(void) {
    MockObj *victim = (MockObj *)old_alloc_obj(256u);
    victim->tag = MOCK_LEAF;
    victim->payload = 0x9999u;
    return hide_ptr(victim);
}

static MLF_NOINLINE void alloc_verify2_reborn(void) {
    MockObj *reborn = (MockObj *)old_alloc_obj(256u);
    reborn->tag = MOCK_LEAF;
    reborn->payload = 0xABCDu;
    assert(reborn->payload == 0xABCDu);
}

static MLF_NOINLINE void test_verify1_poison_body(void) {
    old_verify = 1;
    uintptr_t h_dead = alloc_verify1_pair();
    size_t verify_cb_before = g_verify_after_sweep_calls;
    clean_collect();
    assert(g_verify_after_sweep_calls > verify_cb_before);

    const uint8_t *poisoned = (const uint8_t *)unhide_ptr(h_dead);
    for (size_t i = 0; i < 64u; ++i) {
        assert(poisoned[i] == 0xDDu);
    }
    root_clear();
}

static MLF_NOINLINE void test_verify2_prot_none_body(void) {
    old_verify = 2;
    uintptr_t h_victim = alloc_verify2_victim();
    clean_collect();

    /* Confirm the reclaimed span is marked protected_none == 1 */
    uintptr_t vaddr = (uintptr_t)unhide_ptr(h_victim);
    OldChunkHeader *vch = (OldChunkHeader *)(vaddr & ~(uintptr_t)OLD_CHUNK_MASK);
    uint32_t vsidx = (uint32_t)((vaddr & OLD_CHUNK_MASK) >> OLD_SPAN_SHIFT);
    assert(vch->spans[vsidx].state == OLD_SPAN_FREE);
    assert(vch->spans[vsidx].protected_none == 1u);

#if !defined(_WIN32)
    /* Positive hardware fault check via fork(): reading PROT_NONE span MUST die with SIGSEGV/SIGBUS! */
    fflush(stdout);
    fflush(stderr);
    pid_t pid = fork();
    assert(pid >= 0);
    if (pid == 0) {
        signal(SIGSEGV, SIG_DFL);
        signal(SIGBUS, SIG_DFL);
        volatile uint8_t *p = (volatile uint8_t *)unhide_ptr(h_victim);
        uint8_t byte = *p; /* MUST fault! */
        _exit((int)(byte & 0x7Fu) + 1);
    }
    int st = 0;
    assert(waitpid(pid, &st, 0) == pid);
    assert(WIFSIGNALED(st) && (WTERMSIG(st) == SIGSEGV || WTERMSIG(st) == SIGBUS));
#endif

    /* Re-acquiring a span under VERIFY=2 MUST cleanly restore PROT_READ|PROT_WRITE! */
    alloc_verify2_reborn();
    clean_collect();
}

static MLF_NOINLINE void test_verify_poison_and_prot_none(void) {
    printf("[8] Testing MLF_GC_VERIFY=1 (0xDD poison) & MLF_GC_VERIFY=2 (PROT_NONE SIGSEGV)...\n");
    root_clear();
    int saved_verify = old_verify;

    test_verify1_poison_body();
    clean_collect();
    test_verify2_prot_none_body();

    old_verify = saved_verify;
    printf("    PASS (VERIFY=1 0xDD verified + VERIFY=2 PROT_NONE hardware SIGSEGV verified)\n");
}

/* ============================================================================
 * Entrypoint (also supports --stats-multi and --stats-zero-gc for native.py)
 * ============================================================================ */

static MLF_NOINLINE void test_external_bytes_accounting(void) {
    printf("[9] Testing exact external byte accounting, saturation, and adaptive watermark...\n");
    size_t saved_floor = old_external_floor_bytes;
    size_t saved_next = old_external_next_gc_bytes;
    size_t saved_after_gc = old_external_live_after_gc;
    size_t saved_cap = old_gc_cap_bytes;
    size_t saved_max = old_max_heap_bytes;
    size_t saved_div = old_free_space_divisor;
    size_t saved_old_next = old_next_gc_bytes;

    /* Pin white-box knobs so ambient env (e.g. MLF_OLD_GC_CAP_MB) cannot skew checks. */
    old_gc_cap_bytes = 0u;
    old_max_heap_bytes = 0u;
    old_free_space_divisor = 1u;

    /* 1. Saturation overflow and underflow guards */
    assert(old_external_live() == 0u);
    old_external_add(SIZE_MAX);
    assert(old_external_live() == SIZE_MAX);
    old_external_add(4096u);
    assert(old_external_live() == SIZE_MAX);
    old_external_sub(SIZE_MAX);
    assert(old_external_live() == 0u);
    old_external_sub(1024u);
    assert(old_external_live() == 0u);

    /* 2. Adaptive watermark rises above surviving external bytes (no GC thrash!) */
    old_external_floor_bytes = 1u * 1024u * 1024u;
    old_update_external_watermark(1u);
    assert(old_external_next_gc_bytes == 1u * 1024u * 1024u);

    old_external_add(4u * 1024u * 1024u);
    assert(old_external_due() == 1);
    clean_collect();
    /* 4 MiB survived -> next trigger must advance to 8 MiB (live + max(floor, live/div)) */
    assert(old_external_live() == 4u * 1024u * 1024u);
    assert(old_external_live_after_gc == 4u * 1024u * 1024u);
    assert(old_external_next_gc_bytes == 8u * 1024u * 1024u);
    assert(old_external_due() == 0);

    uint64_t majors_before = old_stats.major_gcs;
    for (int i = 0; i < 4096; ++i) {
        MockObj *o = (MockObj *)old_alloc_obj(32u);
        o->tag = MOCK_LEAF;
        o->payload = (uint64_t)i;
    }
    assert(old_stats.major_gcs == majors_before);

    /* 3. Explicit MLF_OLD_GC_CAP_MB cap clamps external growth to 1 MiB (4 + 1 = 5 MiB) */
    old_gc_cap_bytes = 1u * 1024u * 1024u;
    old_update_external_watermark(1u);
    assert(old_external_next_gc_bytes == 5u * 1024u * 1024u);
    old_gc_cap_bytes = 0u;

    /* 4. Tightening max_heap_bytes must NEVER raise external watermark onto uncollected bytes:
     *    post-GC surviving=0, uncollected live=7 MiB, next=8 MiB, set max=8 MiB -> floor=2, next=2 MiB. */
    old_external_sub(4u * 1024u * 1024u);
    assert(old_external_live() == 0u);
    old_external_floor_bytes = 8u * 1024u * 1024u;
    old_update_external_watermark(1u);
    assert(old_external_next_gc_bytes == 8u * 1024u * 1024u);
    old_external_add(7u * 1024u * 1024u);
    assert(old_external_due() == 0);
    old_set_max_heap_bytes(8u * 1024u * 1024u);
    assert(old_external_floor_bytes == 2u * 1024u * 1024u);
    assert(old_external_next_gc_bytes == 2u * 1024u * 1024u);
    assert(old_external_due() == 1);
    old_external_sub(7u * 1024u * 1024u);

    /* 5. Tightening max_heap_bytes when floor is unchanged still clamps growth to max/2:
     *    post-GC surviving=24 MiB, next=48 MiB, floor=8 MiB, set max=32 MiB -> next=24+16=40 MiB. */
    old_max_heap_bytes = 0u;
    old_external_floor_bytes = 8u * 1024u * 1024u;
    old_external_add(24u * 1024u * 1024u);
    old_update_external_watermark(1u);
    assert(old_external_next_gc_bytes == 48u * 1024u * 1024u);
    old_set_max_heap_bytes(32u * 1024u * 1024u);
    assert(old_external_floor_bytes == 8u * 1024u * 1024u);
    assert(old_external_next_gc_bytes == 40u * 1024u * 1024u);
    old_external_sub(24u * 1024u * 1024u);

    /* 6. Restore all white-box state cleanly */
    assert(old_external_live() == 0u);
    old_gc_cap_bytes = saved_cap;
    old_max_heap_bytes = saved_max;
    old_free_space_divisor = saved_div;
    old_external_floor_bytes = saved_floor;
    old_next_gc_bytes = saved_old_next;
    clean_collect();
    assert(old_external_live_after_gc == saved_after_gc);
    assert(old_external_next_gc_bytes == saved_next);
    printf("    PASS (exact external accounting, saturation, cap, and monotonic max-heap tightening)\n");
}

MLF_NO_ASAN static MLF_NOINLINE void test_large_pool_phase1_dirty(void) {
    root_clear();
    for (int i = 0; i < 8; ++i) {
        uint8_t *p = (uint8_t *)old_alloc_raw(40u * 1024u);
        memset(p, 0xAB, 40u * 1024u);
        MLF_KEEP_ALIVE(p);
    }
}

static MLF_NOINLINE void test_large_pool_phase2_reuse_zeroed(void) {
    root_clear();
    for (int i = 0; i < 8; ++i) {
        uint8_t *p = (uint8_t *)old_alloc_obj(40u * 1024u);
        for (size_t k = 0u; k < 40u * 1024u; ++k) {
            assert(p[k] == 0u);
        }
        MLF_KEEP_ALIVE(p);
    }
}

static MLF_NOINLINE void test_large_pool_tight_cap_alloc(void) {
    /* P1 #1: under a hard cap, large objects MUST retain exact old_os_page_size
     * granularity (e.g., 20 KiB on 4 KiB Linux for 16,392 B payload), never failing
     * due to 16 KiB pool rounding. */
    size_t payload = 16392u;
    size_t exact_map = old_align_up(sizeof(OldLargeHeader) + payload, old_os_page_size);
    size_t tight_cap = (size_t)old_stats.mapped_bytes + exact_map;
    old_set_max_heap_bytes(tight_cap);
    void *p = old_alloc_raw(payload);
    assert(p != NULL);
    OldLargeHeader *hdr = (OldLargeHeader *)((char *)p - sizeof(OldLargeHeader));
    assert(hdr->map_bytes == exact_map);
    assert(old_large_pool_bytes == 0u);
    MLF_KEEP_ALIVE(p);
    old_set_max_heap_bytes(0u);
}

static MLF_NOINLINE void test_large_pool_fill_all_chunks(void) {
    /* Consume all remaining free spans in existing chunks so the next
     * old_acquire_free_span() MUST call old_create_chunk(). */
    for (OldChunkHeader *ch = old_chunks_head; ch; ch = ch->next) {
        while (ch->free_span_count > 0u) {
            OldSpanMeta *sp = old_acquire_free_span(OLD_SPAN_RAW, 0u);
            assert(sp != NULL);
            /* Mark span allocated with a live dummy bit so sweep will later reclaim it
             * once we stop rooting it. */
            OldChunkHeader *owner = old_span_chunk(sp);
            void *slot = old_span_start(owner, sp->span_idx);
            size_t g = ((uintptr_t)slot - (uintptr_t)owner) >> OLD_GRANULE_SHIFT;
            owner->alloc_bits[g >> 6] |= (UINT64_C(1) << (g & 63u));
            (void)sp;
        }
    }
    old_free_chunk_hint = NULL;
}

static MLF_NOINLINE void test_large_object_reuse_pool(void) {
    printf("[10] Testing >16 KiB Large-Object reuse pool, cap invariants, and chunk-fail drain...\n");
    root_clear();
    /* Flush any prior pooled entries so baseline is exact. */
    clean_collect();
    clean_collect();
    clean_collect();
    assert(old_large_pool_bytes == 0u);

    /* (10b) P1 #1: tight hard cap preserves exact OS-page granularity in ALL verify modes. */
    test_large_pool_tight_cap_alloc();
    scrub_stack_frame();
    clean_collect();

    uint64_t hits_before = old_stats.large_pool_hits;
    uint64_t unmapped_before = old_stats.unmapped_bytes;
    test_large_pool_phase1_dirty();
    scrub_stack_frame();
    clean_collect();

    if (old_verify >= 2 || old_os_page_size > OLD_LARGE_POOL_STEP) {
        assert(old_large_pool_bytes == 0u);
        assert(old_stats.large_pool_hits == hits_before);
        printf("    PASS (VERIFY>=2 or >16KiB page: tight-cap ok, pool bypassed cleanly)\n");
        return;
    }

    /* (10a) Reuse hit, zero_init hygiene, and 2-GC idle eviction. */
    /* 40 KiB + 48 B header aligns to 48 KiB (3 x 16 KiB bin). */
    const size_t expected_pool_bytes = 8u * 49152u;
    assert(old_large_pool_bytes >= expected_pool_bytes);
    assert(old_stats.unmapped_bytes == unmapped_before);

    test_large_pool_phase2_reuse_zeroed();
    assert(old_stats.large_pool_hits - hits_before >= 8u);
    scrub_stack_frame();

    /* GC+0: back to pool (idle=0); GC+1: MADV_FREE (idle=1); GC+2: munmap (idle=2). */
    clean_collect();
    assert(old_large_pool_bytes >= expected_pool_bytes);
    clean_collect();
    assert(old_large_pool_bytes >= expected_pool_bytes);
    clean_collect();
    assert(old_large_pool_bytes == 0u);
    assert(old_stats.unmapped_bytes - unmapped_before >= expected_pool_bytes);

    /* (10c) P1 #2: dynamic cap tightening immediately drains pool and forbids pop bypass. */
    test_large_pool_phase1_dirty();
    scrub_stack_frame();
    clean_collect();
    assert(old_large_pool_bytes >= expected_pool_bytes);
    old_set_max_heap_bytes(16u * 1024u);
    assert(old_large_pool_bytes == 0u);
    assert(old_large_pool_pop(2u) == NULL);
    assert(old_would_exceed_max_heap(49152u) == 1);
    old_set_max_heap_bytes(0u);

    /* (10d) P1 #3: old_create_chunk() OS failure drains pool and retries on BOTH
     * normal path and promotion path (old_in_nursery_gc=1), plus sustained failure negative control. */
    test_large_pool_phase1_dirty();
    scrub_stack_frame();
    clean_collect();
    assert(old_large_pool_bytes >= expected_pool_bytes);
    test_large_pool_fill_all_chunks();
    old_test_fail_chunk_allocs = 1;
    OldSpanMeta *sp_norm = old_acquire_free_span(OLD_SPAN_RAW, 0u);
    assert(sp_norm != NULL);
    assert(old_test_fail_chunk_allocs == 0);
    assert(old_large_pool_bytes == 0u);
    clean_collect();

    /* Promotion path (old_in_nursery_gc = 1): emergency GC disabled, drain+retry must still succeed! */
    test_large_pool_phase1_dirty();
    scrub_stack_frame();
    clean_collect();
    assert(old_large_pool_bytes >= expected_pool_bytes);
    test_large_pool_fill_all_chunks();
    old_in_nursery_gc = 1;
    old_test_fail_chunk_allocs = 1;
    OldSpanMeta *sp_promo = old_acquire_free_span(OLD_SPAN_OBJ, 0u);
    old_in_nursery_gc = 0;
    assert(sp_promo != NULL);
    assert(old_test_fail_chunk_allocs == 0);
    assert(old_large_pool_bytes == 0u);
    clean_collect();

    /* Sustained failure negative control (both attempts fail -> pool drained, returns NULL). */
    test_large_pool_phase1_dirty();
    scrub_stack_frame();
    clean_collect();
    assert(old_large_pool_bytes >= expected_pool_bytes);
    test_large_pool_fill_all_chunks();
    old_test_fail_chunk_allocs = 2;
    OldSpanMeta *sp_fail = old_acquire_free_span(OLD_SPAN_RAW, 0u);
    assert(sp_fail == NULL);
    assert(old_test_fail_chunk_allocs == 0);
    assert(old_large_pool_bytes == 0u);
    clean_collect();

    printf("    PASS (hits=+%" PRIu64 ", tight-cap + cap-drain + chunk-fail normal/promo/neg ok)\n",
           old_stats.large_pool_hits - hits_before);
}

static void test_growth_after_sweep(void) {
    size_t saved_initial = old_initial_heap_bytes;
    size_t saved_cap = old_gc_cap_bytes;
    size_t saved_max = old_max_heap_bytes;
    const size_t mb = 1024u * 1024u;
    old_initial_heap_bytes = 96u * mb;
    old_gc_cap_bytes = 0u;
    old_max_heap_bytes = 0u;
    /* The initial floor and the live-set policy still apply when there
     * is little slack. A large idle mapping cannot exceed the initial
     * budget on its own. Aggressive collection keeps its old behavior. */
    assert(old_growth_after_sweep(10u * mb, 12u * mb, 1u) == 32u * mb);
    assert(old_growth_after_sweep(120u * mb, 132u * mb, 1u) == 120u * mb);
    assert(old_growth_after_sweep(10u * mb, 100u * mb, 1u) == 90u * mb);
    assert(old_growth_after_sweep(10u * mb, 200u * mb, 1u) == 96u * mb);
    assert(old_growth_after_sweep(10u * mb, 200u * mb, 64u) == 10u * mb / 64u);
    old_gc_cap_bytes = 40u * mb;
    assert(old_growth_after_sweep(10u * mb, 200u * mb, 1u) == 40u * mb);
    old_max_heap_bytes = 64u * mb;
    assert(old_growth_after_sweep(10u * mb, 200u * mb, 1u) == 32u * mb);
    old_initial_heap_bytes = saved_initial;
    old_gc_cap_bytes = saved_cap;
    old_max_heap_bytes = saved_max;
}

/* ============================================================================
 * Test 12: PR-R1 Bitmap Cursor, 48B Tail Hole, Cross-Word Flush & Mark Hint
 * ============================================================================ */

static MockObj *pr_r1_arr16[1024];

static MLF_NOINLINE void pr_r1_fill_span16(OldChunkHeader **out_ch, uint32_t *out_sidx, char **out_start) {
    uint8_t c16 = old_class_for_size(16u);
    assert(old_class_sizes[c16] == 16u && old_class_cap[c16] == 1024u);
    for (int i = 0; i < 1024; ++i) {
        pr_r1_arr16[i] = (MockObj *)old_alloc_obj(16u);
        pr_r1_arr16[i]->tag = MOCK_LEAF;
        pr_r1_arr16[i]->payload = (uint64_t)(10000 + i);
    }
    /* Keep sparse survivors across word 0, word 1, and word 15 so recycled span spans 16 words. */
    root_add(pr_r1_arr16[0], OLD_SPAN_OBJ);
    root_add(pr_r1_arr16[63], OLD_SPAN_OBJ);
    root_add(pr_r1_arr16[65], OLD_SPAN_OBJ);
    root_add(pr_r1_arr16[1023], OLD_SPAN_OBJ);
    OldSpanMeta *sp = old_pools[OLD_SPAN_OBJ][c16].active.span;
    *out_ch = old_span_chunk(sp);
    *out_sidx = sp->span_idx;
    *out_start = old_span_start(*out_ch, *out_sidx);
    memset(pr_r1_arr16, 0, sizeof pr_r1_arr16);
}

static MLF_NOINLINE void test_pr_r1_bitmap_cursor(void) {
    printf("[12] Testing PR-R1 33-class valid masks, 48B tail hole, cross-word flush & exhaustion refill...\n");
    root_clear();
    clean_collect();

    /* 1. Verify valid masks for all 33 classes against exact i * slot_size starts. */
    for (uint8_t c = 0; c < OLD_NUM_CLASSES; ++c) {
        uint16_t sz = old_class_sizes[c];
        uint16_t cap = old_class_cap[c];
        uint64_t expected[OLD_SPAN_BITMAP_WORDS];
        memset(expected, 0, sizeof expected);
        for (uint16_t i = 0; i < cap; ++i) {
            size_t g = ((size_t)i * (size_t)sz) >> OLD_GRANULE_SHIFT;
            assert(g < OLD_SPAN_BITMAP_WORDS * 64u);
            expected[g >> 6] |= UINT64_C(1) << (g & 63u);
        }
        assert(memcmp(old_class_valid_mask[c], expected, sizeof expected) == 0);
    }

    /* 2. INV-2: 48B class has 341 slots (last start 16320); offset 16368 is divisible by 48 but invalid! */
    uint8_t c48 = old_class_for_size(48u);
    assert(old_class_sizes[c48] == 48u && old_class_cap[c48] == 341u);
    MockObj *p48 = (MockObj *)old_alloc_obj(48u);
    p48->tag = MOCK_LEAF;
    p48->payload = 48u;
    root_add(p48, OLD_SPAN_OBJ);
    OldSpanMeta *sp48 = old_pools[OLD_SPAN_OBJ][c48].active.span;
    char *s48 = old_span_start(old_span_chunk(sp48), sp48->span_idx);
    assert(old_is_live_obj_ptr(s48 + 16368u) == 0);
    assert(old_is_live_obj_ptr(p48) == 1);

    /* 3. INV-1 + INV-3: Cross-word exhaustion, partial mid-span flush & refill on 16B class (1024 slots). */
    root_clear();
    clean_collect();
    uint8_t c16 = old_class_for_size(16u);
    OldChunkHeader *ch16 = NULL;
    uint32_t sidx16 = 0u;
    char *sstart16 = NULL;
    pr_r1_fill_span16(&ch16, &sidx16, &sstart16);
    clean_collect();

    /* First pop enters recycled mode=2u; exhaust all of word 0 (62 free slots) plus 1 slot in word 1 (63 total). */
    MockObj *popped[63];
    for (int i = 0; i < 63; ++i) {
        popped[i] = (MockObj *)old_alloc_obj(16u);
        popped[i]->tag = MOCK_LEAF;
        popped[i]->payload = (uint64_t)(20000 + i);
    }
    OldSizePool *pool16 = &old_pools[OLD_SPAN_OBJ][c16];
    assert(pool16->active.mode == 2u);
    assert(pool16->active.word_idx == 1u);
    assert(pool16->active.free_bits[0] == 0u);
    assert(pool16->active.free_bits[1] == 0u);
    assert((pool16->active.cur_free_word & (UINT64_C(1) << 2)) != 0u); /* unpopped slot 66 */
    assert(old_is_live_obj_ptr(sstart16 + 64u * 16u) == 1);
    assert(old_is_live_obj_ptr(sstart16 + 66u * 16u) == 0);

    /* Flush mid-span and check alloc_bits against independent expected bitmap! */
    old_flush_cursor(pool16);
    size_t bw16 = (size_t)sidx16 * OLD_SPAN_BITMAP_WORDS;
    assert(ch16->alloc_bits[bw16 + 0] == ~UINT64_C(0)); /* ALL 64 slots of word 0 MUST stay allocated! */
    assert((ch16->alloc_bits[bw16 + 1] & (UINT64_C(1) << 0)) != 0u); /* popped slot 64 */
    assert((ch16->alloc_bits[bw16 + 1] & (UINT64_C(1) << 1)) != 0u); /* survivor 65 */
    assert((ch16->alloc_bits[bw16 + 1] & (UINT64_C(1) << 2)) == 0u); /* unpopped slot 66 */
    assert(old_is_live_obj_ptr(sstart16 + 64u * 16u) == 1);
    assert(old_is_live_obj_ptr(sstart16 + 66u * 16u) == 0);
    for (int i = 0; i < 63; ++i) root_add(popped[i], OLD_SPAN_OBJ);
    clean_collect();
    /* Verify popped word-0 objects survived the major GC without being wiped! */
    for (int i = 0; i < 63; ++i) {
        assert(popped[i]->tag == MOCK_LEAF && popped[i]->payload == (uint64_t)(20000 + i));
    }

    /* Fully exhaust remaining slots of a recycled span and trigger next refill. */
    size_t rem = 1024u - 4u - 63u;
    for (size_t i = 0; i < rem + 5u; ++i) {
        MockObj *o = (MockObj *)old_alloc_obj(16u);
        o->tag = MOCK_LEAF;
        o->payload = (uint64_t)(30000 + i);
        if (i == rem - 1u || i == rem) root_add(o, OLD_SPAN_OBJ);
    }

    root_clear();
    printf("    PASS (33 masks, 48B tail hole, cross-word flush, exhaustion refill)\n");
}

/* ============================================================================
 * Test 13: PR-B3d unmangled x86_64 RBP root capture across Major GC
 * ============================================================================ */

static MLF_NOINLINE void old_collect_with_masked_rbp_for_test(uintptr_t masked_rbp, uintptr_t mask) {
    old_test_rbp_masked = masked_rbp;
    old_test_rbp_mask = mask;
    old_test_rbp_override = 1;
    old_collect();
    old_test_rbp_override = 0;
    old_test_rbp_masked = 0u;
    old_test_rbp_mask = 0u;
}

static MLF_NOINLINE uintptr_t alloc_rbp_parent_hidden(size_t offset, uintptr_t *out_child_hidden) {
    MockObj *child = (MockObj *)old_alloc_obj(sizeof(MockObj));
    child->tag = MOCK_LEAF;
    child->payload = 0xB3D00002u;
    MockObj *parent = (MockObj *)old_alloc_obj(48u);
    parent->tag = MOCK_NODE;
    parent->payload = 0xB3D00001u;
    parent->child = child;
    *out_child_hidden = hide_ptr(child);
    return hide_ptr((char *)parent + offset);
}

static MLF_NOINLINE uintptr_t alloc_rbp_raw_hidden(void) {
    char *raw = (char *)old_alloc_raw(64u);
    memcpy(raw, "x86_64-rbp-unmangled!", 22u);
    return hide_ptr(raw + 3u);
}

static MLF_NOINLINE uintptr_t alloc_rbp_large_hidden(void) {
    char *large = (char *)old_alloc_raw(OLD_MAX_SMALL_SIZE + 4096u);
    memcpy(large, "x86_64-rbp-large-ok!", 21u);
    return hide_ptr(large);
}

static MLF_NOINLINE void verify_rbp_parent_alive(uintptr_t h_parent, size_t offset, uintptr_t h_child) {
    uintptr_t p = (uintptr_t)unhide_ptr(h_parent) - offset;
    assert(((MockObj *)p)->tag == MOCK_NODE && ((MockObj *)p)->payload == 0xB3D00001u);
    assert(((MockObj *)unhide_ptr(h_child))->payload == 0xB3D00002u);
}

static MLF_NOINLINE void verify_rbp_raw_alive(uintptr_t h_raw) {
    const char *raw = (const char *)unhide_ptr(h_raw) - 3u;
    assert(memcmp(raw, "x86_64-rbp-unmangled!", 22u) == 0);
}

static MLF_NOINLINE void verify_rbp_large_alive(uintptr_t h_large) {
    const char *large = (const char *)unhide_ptr(h_large);
    assert(memcmp(large, "x86_64-rbp-large-ok!", 21u) == 0);
}

static MLF_NOINLINE void verify_rbp_slot_swept(uintptr_t h_ptr, size_t offset) {
    uintptr_t base = (uintptr_t)unhide_ptr(h_ptr) - offset;
    OldChunkHeader *ch = (OldChunkHeader *)(base & ~(uintptr_t)OLD_CHUNK_MASK);
    size_t g = (size_t)((base & OLD_CHUNK_MASK) >> OLD_GRANULE_SHIFT);
    assert(((ch->alloc_bits[g >> 6] >> (g & 63u)) & 1u) == 0u);
}

#if defined(__x86_64__) && !defined(_WIN32) && !defined(__ILP32__) && \
    (defined(__GNUC__) || defined(__clang__))
extern uintptr_t mlf_test_oldgen_call_with_only_rbp(uintptr_t hidden_ptr, void (*fn)(void));

#if defined(__APPLE__)
__asm__(
    ".text\n"
    ".globl _mlf_test_oldgen_call_with_only_rbp\n"
    ".private_extern _mlf_test_oldgen_call_with_only_rbp\n"
    "_mlf_test_oldgen_call_with_only_rbp:\n"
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
    ".globl mlf_test_oldgen_call_with_only_rbp\n"
    ".hidden mlf_test_oldgen_call_with_only_rbp\n"
    ".type mlf_test_oldgen_call_with_only_rbp, @function\n"
    "mlf_test_oldgen_call_with_only_rbp:\n"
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
    ".size mlf_test_oldgen_call_with_only_rbp, .-mlf_test_oldgen_call_with_only_rbp\n"
    ".popsection\n"
);
#endif
#endif

static MLF_NOINLINE void test_x86_64_unmangled_rbp_root_body(void) {
    /* Part A: Distinguishable direct-path controlled injection + negative control (all platforms).
     * Only XOR-masked handles cross GC calls; plaintext inspection happens in separate NOINLINE frames. */
    {
        uintptr_t h_child = 0u;
        uintptr_t h_parent = alloc_rbp_parent_hidden(0u, &h_child);
        uintptr_t h_dead = alloc_dead_raw_hidden();
        scrub_stack_frame();
        old_collect_with_masked_rbp_for_test(h_parent, HIDE_KEY);
        verify_rbp_parent_alive(h_parent, 0u, h_child);
        verify_rbp_slot_swept(h_dead, 0u);
        scrub_stack_frame();
        old_collect_with_masked_rbp_for_test(h_parent, HIDE_KEY);
        verify_rbp_parent_alive(h_parent, 0u, h_child);
        /* Negative control: passing 0 sweeps both parent and child. */
        scrub_stack_frame();
        old_collect_with_masked_rbp_for_test(0u, 0u);
        verify_rbp_slot_swept(h_parent, 0u);
        verify_rbp_slot_swept(h_child, 0u);
        assert(old_stats.live_bytes == 0u);
    }
    {
        uintptr_t h_child = 0u;
        uintptr_t h_whnf = alloc_rbp_parent_hidden(8u, &h_child);
        scrub_stack_frame();
        old_collect_with_masked_rbp_for_test(h_whnf, HIDE_KEY);
        verify_rbp_parent_alive(h_whnf, 8u, h_child);
        scrub_stack_frame();
        old_collect_with_masked_rbp_for_test(0u, 0u);
        verify_rbp_slot_swept(h_whnf, 8u);
        verify_rbp_slot_swept(h_child, 0u);
        assert(old_stats.live_bytes == 0u);
    }
    {
        uintptr_t h_raw = alloc_rbp_raw_hidden();
        scrub_stack_frame();
        old_collect_with_masked_rbp_for_test(h_raw, HIDE_KEY);
        verify_rbp_raw_alive(h_raw);
        scrub_stack_frame();
        old_collect_with_masked_rbp_for_test(0u, 0u);
        verify_rbp_slot_swept(h_raw, 3u);
        assert(old_stats.live_bytes == 0u);
    }
    {
        uintptr_t h_large = alloc_rbp_large_hidden();
        scrub_stack_frame();
        old_collect_with_masked_rbp_for_test(h_large, HIDE_KEY);
        verify_rbp_large_alive(h_large);
        scrub_stack_frame();
        old_collect_with_masked_rbp_for_test(0u, 0u);
        assert(old_stats.live_bytes == 0u);
    }

#if defined(__x86_64__) && !defined(_WIN32) && !defined(__ILP32__) && \
    (defined(__GNUC__) || defined(__clang__))
    /* Part B: Real x86_64 assembly trampoline holding only unmasked %rbp across old_collect.
     * Trampoline returns re-masked %rbp so no plaintext pointer enters this caller frame. */
    {
        uintptr_t h_child = 0u;
        uintptr_t h_parent = alloc_rbp_parent_hidden(0u, &h_child);
        uintptr_t h_dead = alloc_dead_raw_hidden();
        scrub_stack_frame();
        uintptr_t r1 = mlf_test_oldgen_call_with_only_rbp(h_parent, old_collect);
        assert(r1 == h_parent);
        verify_rbp_parent_alive(r1, 0u, h_child);
        verify_rbp_slot_swept(h_dead, 0u);
        scrub_stack_frame();
        uintptr_t r2 = mlf_test_oldgen_call_with_only_rbp(h_parent, old_collect);
        assert(r2 == h_parent);
        verify_rbp_parent_alive(r2, 0u, h_child);
    }
    {
        uintptr_t h_child = 0u;
        uintptr_t h_whnf = alloc_rbp_parent_hidden(8u, &h_child);
        scrub_stack_frame();
        uintptr_t rw = mlf_test_oldgen_call_with_only_rbp(h_whnf, old_collect);
        assert(rw == h_whnf);
        verify_rbp_parent_alive(rw, 8u, h_child);
    }
    {
        uintptr_t h_raw = alloc_rbp_raw_hidden();
        scrub_stack_frame();
        uintptr_t rr = mlf_test_oldgen_call_with_only_rbp(h_raw, old_collect);
        assert(rr == h_raw);
        verify_rbp_raw_alive(rr);
    }
    {
        uintptr_t h_large = alloc_rbp_large_hidden();
        scrub_stack_frame();
        uintptr_t rl = mlf_test_oldgen_call_with_only_rbp(h_large, old_collect);
        assert(rl == h_large);
        verify_rbp_large_alive(rl);
    }
#endif
}

static MLF_NOINLINE void test_x86_64_unmangled_rbp_root(void) {
    printf("[13] Testing PR-B3d unmangled x86_64 RBP root capture across Major GC...\n");
    root_clear();
    clean_collect();
    assert(old_stats.live_bytes == 0u);
    test_x86_64_unmangled_rbp_root_body();
    scrub_stack_frame();
    clean_collect();
    assert(old_stats.live_bytes == 0u);
    printf("    PASS (direct injection + neg controls; x86_64 trampoline where supported; final live=0)\n");
}

static MLF_NOINLINE void test_lever_r1_same_chunk_mark_body(void) {
    root_clear();

    /* Allocate parent + same-chunk child in chunk A. */
    MockObj *same_leaf = (MockObj *)old_alloc_obj(sizeof(MockObj));
    same_leaf->tag = MOCK_LEAF;
    same_leaf->payload = 0x11112222u;
    MockObj *parent = (MockObj *)old_alloc_obj(sizeof(MockObj));
    parent->tag = MOCK_NODE;
    parent->child = same_leaf;
    OldChunkHeader *ch_a = (OldChunkHeader *)((uintptr_t)parent & ~(uintptr_t)OLD_CHUNK_MASK);
    assert(((uintptr_t)same_leaf & ~(uintptr_t)OLD_CHUNK_MASK) == (uintptr_t)ch_a);

    /* Direct negative checks: header addresses (< 64 KiB), immediates, NULL, misaligned,
     * and >48-bit addresses MUST be rejected before setting any mark bit or pushing. */
    old_flush_all_active_pools();
    memset(ch_a->mark_bits, 0, sizeof ch_a->mark_bits);
    size_t top_before = old_mark_top;
    old_mark_obj_ptr((const char *)ch_a + 16u);
    old_mark_obj_ptr((const char *)ch_a + OLD_CHUNK_HEADER_SIZE - 16u);
    old_mark_obj_ptr(NULL);
    old_mark_obj_ptr((const void *)((uintptr_t)same_leaf | 1u));
    old_mark_obj_ptr((const void *)((uintptr_t)same_leaf | 2u));
    old_mark_obj_ptr((const void *)((uintptr_t)same_leaf | 4u));
    old_mark_obj_ptr((const void *)((uintptr_t)same_leaf | 8u));
#if UINTPTR_MAX > 0xFFFFFFFFu
    old_mark_obj_ptr((const void *)((uintptr_t)same_leaf | (UINT64_C(1) << 48)));
#endif
    assert(old_mark_top == top_before);
    for (size_t w = 0; w < (OLD_HEADER_SPANS * OLD_SPAN_BITMAP_WORDS); ++w) {
        assert(ch_a->mark_bits[w] == 0u);
    }

    /* Force a second 2 MiB chunk B for a cross-chunk child, plus a Large OBJ child. */
    void **filler = (void **)old_alloc_ptr_array(1400u);
    MockObj *cross_leaf = NULL;
    for (size_t i = 0; i < 1400u; ++i) {
        MockObj *o = (MockObj *)old_alloc_obj(2048u);
        o->tag = MOCK_LEAF;
        o->payload = 0x33330000u + (uint64_t)i;
        filler[i] = o;
        if (!cross_leaf && ((uintptr_t)o & ~(uintptr_t)OLD_CHUNK_MASK) != (uintptr_t)ch_a) {
            cross_leaf = o;
        }
    }
    assert(cross_leaf != NULL);
    assert(((uintptr_t)cross_leaf & ~(uintptr_t)OLD_CHUNK_MASK) != (uintptr_t)ch_a);

    MockObj *large_leaf = (MockObj *)old_alloc_obj(OLD_MAX_SMALL_SIZE + 8192u);
    large_leaf->tag = MOCK_LEAF;
    large_leaf->payload = 0x44445555u;

    /* Build a fan-out of 64 same-chunk chains + cross-chunk + large edges under tiny mark cap. */
    void **fan = (void **)old_alloc_ptr_array(66u);
    for (size_t i = 0; i < 64u; ++i) {
        MockObj *tail = (MockObj *)old_alloc_obj(sizeof(MockObj));
        tail->tag = MOCK_LEAF;
        tail->payload = 0x55000000u + (uint64_t)i;
        MockObj *head = (MockObj *)old_alloc_obj(sizeof(MockObj));
        head->tag = MOCK_NODE;
        head->child = tail;
        fan[i] = head;
    }
    MockObj *cross_parent = (MockObj *)old_alloc_obj(sizeof(MockObj));
    cross_parent->tag = MOCK_NODE;
    cross_parent->child = cross_leaf;
    MockObj *large_parent = (MockObj *)old_alloc_obj(sizeof(MockObj));
    large_parent->tag = MOCK_NODE;
    large_parent->child = large_leaf;
    fan[64] = cross_parent;
    fan[65] = large_parent;

    root_add(parent, OLD_SPAN_OBJ);
    root_add(fan, OLD_SPAN_PTR_ARRAY);
    (void)filler; /* filler itself is unrooted; only cross_leaf is kept via cross_parent! */

    old_mark_hard_cap = 16u;
    old_mark_cap = 0u;
    old_sys_free(old_mark_stack);
    old_mark_stack = NULL;

    uint64_t ov_before = old_stats.mark_overflows;
    clean_collect();
    assert(old_stats.mark_overflows > ov_before);
    assert(same_leaf->payload == 0x11112222u);
    assert(cross_leaf->tag == MOCK_LEAF && (cross_leaf->payload & 0xFFFF0000u) == 0x33330000u);
    assert(large_leaf->payload == 0x44445555u);
    for (size_t i = 0; i < 64u; ++i) {
        MockObj *head = (MockObj *)fan[i];
        assert(head->tag == MOCK_NODE && head->child->tag == MOCK_LEAF);
        assert(head->child->payload == 0x55000000u + (uint64_t)i);
    }

    old_mark_hard_cap = 0u;
    root_clear();
}

static MLF_NOINLINE void test_lever_r1_header_guard_and_overflow(void) {
    printf("[14] Testing Lever R1 old_mark_obj_ptr header rejection and overflow convergence...\n");
    root_clear();
    clean_collect();
    assert(old_stats.live_bytes == 0u);
    test_lever_r1_same_chunk_mark_body();
    scrub_stack_frame();
    clean_collect();
    assert(old_stats.live_bytes == 0u);
    printf("    PASS (header base+16 rejected, same/cross/large + forced overflow converged, final live=0)\n");
}

int main(int argc, char **argv) {
    OldGenHooks hooks;
    memset(&hooks, 0, sizeof hooks);
    hooks.trace_roots = hook_trace_roots;
    hooks.trace_obj = hook_trace_obj;
    hooks.trace_env = hook_trace_env;
    hooks.trace_completion = hook_trace_completion;
    hooks.weak_prune_remsets = hook_weak_prune_remsets;
    hooks.finalize_obj = hook_finalize_obj;
    hooks.verify_after_sweep = hook_verify_after_sweep;
    hooks.pre_major_gc = hook_pre_major_gc;

    int verify = 0;
    const char *v_env = getenv("MLF_GC_VERIFY");
    if (v_env && v_env[0]) verify = atoi(v_env);

    old_init(&hooks, 0u, verify); /* exercise real OS old_detect_stack_bottom()! */
    assert(old_stack_bottom != 0u);
    assert(old_stack_low != 0u && old_stack_low < old_stack_bottom);
    /* Tighten stack bottom to main()'s real C stack frame so pre-main dyld/crt0
     * startup frames (macOS ARM64 stale mmap addresses above main) do not falsely
     * pin exact-zero assertions in Test [2] while still testing OS stack detection. */
    uintptr_t main_sp = (uintptr_t)&verify;
    if (main_sp > old_stack_low && main_sp < old_stack_bottom) {
        old_stack_bottom = main_sp;
    }

    if (argc > 1 && strcmp(argv[1], "--stats-zero-gc") == 0) {
        /* P0-6: Allocate a little, run 0 Major GCs, exit -> atexit emits 1 valid stanza! */
        void *p = old_alloc_obj(64u);
        MLF_KEEP_ALIVE(p);
        return 0;
    }
    if (argc > 1 && strcmp(argv[1], "--stats-multi") == 0) {
        for (int round = 0; round < 3; ++round) {
            for (int i = 0; i < 4000; ++i) {
                void *p = old_alloc_obj(128u);
                MLF_KEEP_ALIVE(p);
            }
            clean_collect();
        }
        return 0;
    }

    test_growth_after_sweep();
    test_classes_and_sentinels();
    scrub_stack_frame();
    test_large_objects_p0_2();
    scrub_stack_frame();
    test_active_pool_flush_opt1();
    scrub_stack_frame();
    test_deep_chain_and_overflow();
    scrub_stack_frame();
    test_mark_frontiers();
    scrub_stack_frame();
    test_most_full_first_and_chunk_return();
    scrub_stack_frame();
    test_conservative_c_stack_p0_7();
    scrub_stack_frame();
    test_weak_prune_and_finalizers();
    scrub_stack_frame();
    test_verify_poison_and_prot_none();
    scrub_stack_frame();
    test_external_bytes_accounting();
    scrub_stack_frame();
    test_large_object_reuse_pool();
    scrub_stack_frame();
    test_pr_r1_bitmap_cursor();
    scrub_stack_frame();
    test_x86_64_unmangled_rbp_root();
    scrub_stack_frame();
    test_lever_r1_header_guard_and_overflow();
    clean_collect();
    assert(old_stats.live_bytes == 0u);
    assert(g_pre_major_calls > 0u);

    printf("ALL runtime_oldgen TESTS PASSED! (major_gcs=%" PRIu64 ", live=%" PRIu64 " B)\n",
           old_stats.major_gcs, old_stats.live_bytes);
    return 0;
}
