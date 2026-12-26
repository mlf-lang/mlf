/* Standalone 0-ABI Precise Non-Moving Segregated-Pool Mark-Sweep Old-Gen
 * (W4-3A, RFC v1.1 — strictly <gc/gc.h>-free, single-threaded coordinator).
 *
 * Geometry:
 *   - 2 MiB aligned Chunks (OLD_CHUNK_SIZE = 2,097,152 B, 64 KiB inline header,
 *     124 x 16 KiB homogeneous Spans; 3.125% metadata overhead).
 *   - Exact 16 B step size classes 16..256 B + geometric 320..2048 B (28 classes).
 *   - > 2048 B Large Objects with 48 B 16B-aligned OldLargeHeader (always addressed
 *     via sizeof(OldLargeHeader), multi-slot old_dir stamping, immediate OS unmap).
 *   - 5 typed SpanKinds (OBJ, ENV, PTR_ARRAY, RAW, COMPLETION) — zero per-object
 *     header overhead on MlfObj / MlfEnv.
 *   - OPT-1: Per-Span active bump_ptr + batch alloc_bits on activate/retire/pre-GC.
 *   - OPT-2: 8-byte packed Mark Stack (slot_base | kind | large) with prefetch-on-push
 *     (zero raw->tag load on push) + 8-slot pop-ahead prefetch + zero-touch raw leaf.
 *   - OPT-3: Zero dead_bits + 16x popcnt64 + Most-Full-First (partial_high/partial_low)
 *     + lazy ctz64 freelist activation + 2-cycle idle >= 1 MiB MADV_FREE/MADV_DONTNEED.
 *   - OPT-4: Pure VirtualAlloc Windows 2 MiB alignment with raw_reservation_base.
 */
#ifndef MLF_OLDGEN_H
#define MLF_OLDGEN_H

#if !defined(_WIN32)
#ifndef _DEFAULT_SOURCE
#define _DEFAULT_SOURCE 1
#endif
#ifndef _DARWIN_C_SOURCE
#define _DARWIN_C_SOURCE 1
#endif
#ifndef _POSIX_C_SOURCE
#define _POSIX_C_SOURCE 200809L
#endif
#endif

#include <inttypes.h>
#include <setjmp.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#if defined(_WIN32)
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#else
#include <pthread.h>
#include <sys/mman.h>
#include <time.h>
#include <unistd.h>
#endif

#if defined(_MSC_VER) && !defined(__clang__)
#include <intrin.h>
#endif

#ifndef MLF_UNUSED_OK
#if defined(__GNUC__) || defined(__clang__)
#define MLF_UNUSED_OK __attribute__((unused))
#else
#define MLF_UNUSED_OK
#endif
#endif

#ifndef MLF_NOINLINE
#if defined(_MSC_VER)
#define MLF_NOINLINE __declspec(noinline)
#elif defined(__GNUC__) || defined(__clang__)
#define MLF_NOINLINE __attribute__((noinline))
#else
#define MLF_NOINLINE
#endif
#endif

/* Under LLVM IR PGO, omit static hot/cold attributes in both generate and use
 * phases so profile counts guide placement without -Werror=backend-plugin
 * conflicts or CFG hash mismatches. */
#ifndef MLF_HOT
#if (defined(__GNUC__) || defined(__clang__)) && \
    !defined(__LLVM_INSTR_PROFILE_GENERATE) && !defined(__LLVM_INSTR_PROFILE_USE)
#define MLF_HOT __attribute__((hot))
#define MLF_COLD __attribute__((cold))
#else
#define MLF_HOT
#define MLF_COLD
#endif
#endif

#ifndef MLF_LIKELY
#if defined(__GNUC__) || defined(__clang__)
#define MLF_LIKELY(x) __builtin_expect(!!(x), 1)
#define MLF_UNLIKELY(x) __builtin_expect(!!(x), 0)
#define MLF_PREFETCH_R(addr) __builtin_prefetch((addr), 0, 3)
#else
#define MLF_LIKELY(x) (x)
#define MLF_UNLIKELY(x) (x)
#define MLF_PREFETCH_R(addr) ((void)(addr))
#endif
#endif

#ifndef MLF_ALIGNAS
#if defined(_MSC_VER) && (!defined(__STDC_VERSION__) || __STDC_VERSION__ < 201112L)
#define MLF_ALIGNAS(n) __declspec(align(n))
#else
#define MLF_ALIGNAS(n) _Alignas(n)
#endif
#endif

#ifndef MLF_HAS_ASAN
#if defined(__SANITIZE_ADDRESS__)
#define MLF_HAS_ASAN 1
#elif defined(__has_feature)
#if __has_feature(address_sanitizer)
#define MLF_HAS_ASAN 1
#else
#define MLF_HAS_ASAN 0
#endif
#else
#define MLF_HAS_ASAN 0
#endif
#endif

#ifndef MLF_NO_ASAN
#if MLF_HAS_ASAN && (defined(__GNUC__) || defined(__clang__))
#define MLF_NO_ASAN __attribute__((no_sanitize("address")))
#else
#define MLF_NO_ASAN
#endif
#endif

/* Standalone compiler keep-alive barrier (replaces GC_reachable_here). */
#ifndef MLF_KEEP_ALIVE
#if defined(__GNUC__) || defined(__clang__)
#define MLF_KEEP_ALIVE(x) __asm__ volatile("" : : "g"(x) : "memory")
#else
#define MLF_KEEP_ALIVE(x) do { volatile uintptr_t _mlf_ka = (uintptr_t)(x); (void)_mlf_ka; } while (0)
#endif
#endif

/* Capture unmangled x86_64 RBP before setjmp: Linux glibc setjmp applies
 * PTR_MANGLE to RBP in jmp_buf, which would hide live heap pointers held in
 * RBP when generated code uses RBP as a callee-saved GP register (PR-B3d).
 * SysV ABI boundary: if %rbp is unmodified on entry to the GC helper, movq %rbp
 * captures it; if an intervening prologue saves and overwrites %rbp, the saved
 * slot lies above the stack scan start and is visited by the stack scan (except
 * when stack_top falls outside [old_stack_low, old_stack_bottom), e.g., an ASan
 * UAR fake stack, where old_scan_c_stack falls back to real-stack &regs).
 * Restricted to non-Windows LP64 x86_64; Arm64 and Win64 use a no-op macro. */
#ifndef MLF_CAPTURE_X86_64_RBP
#if defined(__x86_64__) && !defined(_WIN32) && !defined(__ILP32__) && \
    (defined(__GNUC__) || defined(__clang__))
#define MLF_CAPTURE_X86_64_RBP(dst) __asm__ volatile("movq %%rbp, %0" : "=r"(dst))
#else
#define MLF_CAPTURE_X86_64_RBP(dst) ((void)(dst))
#endif
#endif

#if defined(MLF_OLDGEN_TEST_HOOKS)
static uintptr_t old_test_rbp_masked;
static uintptr_t old_test_rbp_mask;
static int old_test_rbp_override;
#endif

/* ============================================================================
 * Bit & Raw Allocator Helpers (explicit libc calls; never GC-macro-redirected)
 * ============================================================================ */

static inline unsigned old_ctz64(uint64_t x) {
#if defined(_MSC_VER) && !defined(__clang__)
    unsigned long idx = 0;
    _BitScanForward64(&idx, x);
    return (unsigned)idx;
#else
    return (unsigned)__builtin_ctzll(x);
#endif
}

static inline unsigned old_popcnt64(uint64_t x) {
#if defined(_MSC_VER) && !defined(__clang__)
    return (unsigned)__popcnt64(x);
#elif defined(__GNUC__) || defined(__clang__)
    return (unsigned)__builtin_popcountll(x);
#else
    unsigned c = 0;
    while (x) { x &= x - 1u; ++c; }
    return c;
#endif
}

static inline void *old_sys_malloc(size_t size) {
    return (malloc)(size ? size : 1u);
}
static inline void *old_sys_calloc(size_t count, size_t size) {
    return (calloc)(count ? count : 1u, size ? size : 1u);
}
static inline void *old_sys_realloc(void *ptr, size_t size) {
    return (realloc)(ptr, size ? size : 1u);
}
static inline void old_sys_free(void *ptr) {
    (free)(ptr);
}

static inline uint64_t old_now_ns(void) {
#if defined(_WIN32)
    static LARGE_INTEGER freq;
    LARGE_INTEGER now;
    if (!freq.QuadPart) QueryPerformanceFrequency(&freq);
    QueryPerformanceCounter(&now);
    return (uint64_t)((double)now.QuadPart * 1e9 / (double)freq.QuadPart);
#else
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (uint64_t)ts.tv_sec * UINT64_C(1000000000) + (uint64_t)ts.tv_nsec;
#endif
}

/* ============================================================================
 * Geometry Constants & Types
 * ============================================================================ */

#define OLD_CHUNK_SHIFT       21u
#define OLD_CHUNK_SIZE        (UINT64_C(1) << OLD_CHUNK_SHIFT)   /* 2 MiB */
#define OLD_CHUNK_MASK        (OLD_CHUNK_SIZE - 1u)
#define OLD_SPAN_SHIFT        14u
#define OLD_SPAN_SIZE         (1u << OLD_SPAN_SHIFT)             /* 16 KiB */
#define OLD_SPAN_MASK         (OLD_SPAN_SIZE - 1u)
#define OLD_SPANS_PER_CHUNK   128u
#define OLD_HEADER_SPANS      4u                                 /* 64 KiB header */
#define OLD_USABLE_SPANS      (OLD_SPANS_PER_CHUNK - OLD_HEADER_SPANS) /* 124 */
#define OLD_CHUNK_HEADER_SIZE (OLD_HEADER_SPANS * OLD_SPAN_SIZE) /* 65,536 B */
#define OLD_GRANULE_SHIFT     4u                                 /* 16 B granule */
#define OLD_BITMAP_WORDS      2048u                              /* 131,072 bits */
#define OLD_SPAN_BITMAP_WORDS 16u                                /* 1,024 bits */
#define OLD_MAX_SMALL_SIZE    16384u
#define OLD_NUM_CLASSES       33u
#define OLD_MAX_CACHED_EMPTY_CHUNKS 8u                           /* 16 MiB warm */

/* Bounded reuse pool for >16 KiB .. 256 KiB Large Objects (eliminates Linux 4 KiB
 * mmap/munmap + clear_page_erms churn while bounding RSS via 2-GC idle MADV_FREE/evict).
 * 16 KiB step matches macOS page size exactly (zero extra padding) and bounds Linux
 * quantization padding to <16 KiB across 16 bins (16..256 KiB). */
#define OLD_LARGE_POOL_STEP       16384u                         /* 16 KiB quantized bins */
#define OLD_LARGE_POOL_BINS       16u                            /* 16..256 KiB */
#define OLD_LARGE_POOL_MAX_BYTES  (OLD_LARGE_POOL_STEP * OLD_LARGE_POOL_BINS) /* 256 KiB */
#define OLD_LARGE_POOL_BIN_CAP    16u
#define OLD_LARGE_POOL_MAX_TOTAL  (16u * 1024u * 1024u)          /* 16 MiB hard cap */

#define OLD_DIR_L1_BITS       14u                                /* bits [47:34] */
#define OLD_DIR_L2_BITS       13u                                /* bits [33:21] */
#define OLD_DIR_L1_SIZE       (1u << OLD_DIR_L1_BITS)            /* 16,384 */
#define OLD_DIR_L2_SIZE       (1u << OLD_DIR_L2_BITS)            /* 8,192 */
#define OLD_DIR_L2_MASK       (OLD_DIR_L2_SIZE - 1u)

#define OLD_DIR_NONE          0u
#define OLD_DIR_CHUNK         1u
#define OLD_DIR_LARGE         2u

#define OLD_MARK_KIND_MASK    UINT64_C(7)
#define OLD_MARK_LARGE_BIT    UINT64_C(8)
#define OLD_MARK_PTR_MASK     (~UINT64_C(15))

typedef enum OldSpanKind {
    OLD_SPAN_OBJ = 0,
    OLD_SPAN_ENV = 1,
    OLD_SPAN_PTR_ARRAY = 2,
    OLD_SPAN_RAW = 3,
    OLD_SPAN_COMPLETION = 4,
    OLD_SPAN_KIND_COUNT = 5
} OldSpanKind;

typedef enum OldSpanState {
    OLD_SPAN_FREE = 0,
    OLD_SPAN_ACTIVE = 1,
    OLD_SPAN_PARTIAL = 2,
    OLD_SPAN_FULL = 3
} OldSpanState;

enum {
    OLD_BUCKET_NONE = 0,
    OLD_BUCKET_PARTIAL_HIGH = 1,
    OLD_BUCKET_PARTIAL_LOW = 2,
    OLD_BUCKET_FULL = 3
};

typedef struct OldSpanMeta {
    struct OldSpanMeta *prev;
    struct OldSpanMeta *next;
    uint16_t slot_size;
    uint16_t capacity;
    uint16_t live_count;
    uint8_t kind;
    uint8_t size_class;
    uint8_t state;
    uint8_t list_bucket;
    uint8_t protected_none;
    uint8_t idle_cycles; /* consecutive Major GCs spent FREE */
    uint32_t span_idx;
} OldSpanMeta;

_Static_assert(sizeof(OldSpanMeta) == 32u, "OldSpanMeta must stay compact 32B");

typedef struct OldChunkHeader {
    struct OldChunkHeader *prev;
    struct OldChunkHeader *next;
    void *raw_reservation_base; /* Windows VirtualFree(MEM_RELEASE) base */
    uint64_t free_span_mask[2]; /* bits 4..127: 1 = OLD_SPAN_FREE */
    uint32_t free_span_count;   /* 0..124 */
    uint32_t is_cached_empty;   /* 1 if currently in cached-empty pool */
    MLF_ALIGNAS(64) uint64_t alloc_bits[OLD_BITMAP_WORDS];
    MLF_ALIGNAS(64) uint64_t mark_bits[OLD_BITMAP_WORDS];
    MLF_ALIGNAS(64) OldSpanMeta spans[OLD_SPANS_PER_CHUNK];
} OldChunkHeader;

_Static_assert(sizeof(OldChunkHeader) <= OLD_CHUNK_HEADER_SIZE,
               "OldChunkHeader must fit inside 64 KiB (4 x 16 KiB header spans)");

/* Large Object Header Iron Rule: always address payload via sizeof(OldLargeHeader). */
typedef struct OldLargeHeader {
    MLF_ALIGNAS(16) struct OldLargeHeader *prev;
    struct OldLargeHeader *next;
    size_t map_bytes;     /* total OS mapping size */
    size_t payload_bytes; /* logical payload bytes after sizeof(OldLargeHeader) */
    size_t aux_count;     /* PTR_ARRAY element count or COMPLETION ckind */
    uint32_t kind;        /* OldSpanKind */
    uint32_t mark;        /* 0 or 1 */
} OldLargeHeader;

_Static_assert(sizeof(OldLargeHeader) == 48u && (sizeof(OldLargeHeader) % 16u) == 0u &&
               _Alignof(OldLargeHeader) == 16u,
               "OldLargeHeader must be 48B and 16B-aligned");

/* Small (< 2048 B) PTR_ARRAY & COMPLETION 16B prefix before returned payload. */
typedef struct OldAuxPrefix {
    MLF_ALIGNAS(16) uint64_t aux; /* element count (PTR_ARRAY) or ckind (COMPLETION) */
    uint64_t pad;
} OldAuxPrefix;

_Static_assert(sizeof(OldAuxPrefix) == 16u && _Alignof(OldAuxPrefix) == 16u,
               "OldAuxPrefix must be 16B and 16B-aligned");

typedef struct OldPoolCursor {
    char *bump_ptr;
    char *bump_end;
    uint64_t cur_free_word;
    char *word_base;
    char *span_start;
    uint16_t slot_size;
    uint8_t word_idx;
    uint8_t mode; /* 0=none, 1=fresh_bump, 2=recycled_bitmap */
    OldSpanMeta *span;
    OldChunkHeader *chunk;
    uint64_t free_bits[OLD_SPAN_BITMAP_WORDS];
} OldPoolCursor;

typedef struct OldSizePool {
    OldPoolCursor active;
    OldSpanMeta *partial_high; /* live * 2 >= capacity (Most-Full-First!) */
    OldSpanMeta *partial_low;  /* 0 < live * 2 < capacity */
    OldSpanMeta *full_list;    /* live == capacity */
} OldSizePool;

typedef struct OldGenHooks {
    void (*trace_roots)(void);
    void (*trace_obj)(void *obj, size_t slot_or_payload_bytes, int is_large);
    void (*trace_env)(void *env);
    void (*trace_completion)(void *ptr, uint32_t ckind);
    void (*weak_prune_remsets)(void);
    void (*finalize_obj)(void *obj);
    void (*verify_after_sweep)(void);
    void (*pre_major_gc)(void);
    void (*oom_fail)(const char *msg);
} OldGenHooks;

typedef struct OldGenStats {
    uint64_t major_gcs;
    uint64_t total_alloc_bytes;
    uint64_t total_freed_bytes;
    uint64_t live_bytes;
    uint64_t mapped_bytes;
    uint64_t unmapped_bytes;
    uint64_t meta_bytes;
    uint64_t peak_mapped_bytes;
    uint64_t peak_live_bytes;
    uint64_t large_allocs;
    uint64_t large_freed;
    uint64_t large_pool_hits;
    uint64_t mark_overflows;
    uint64_t indirect_shortcircuits;
    double total_mark_ms;
    double total_sweep_ms;
    double total_major_ms;
} OldGenStats;

/* ============================================================================
 * Global Old-Gen State (Single-Threaded Coordinator)
 * ============================================================================ */

static const uint16_t old_class_sizes[OLD_NUM_CLASSES] = {
    16, 32, 48, 64, 80, 96, 112, 128,
    144, 160, 176, 192, 208, 224, 240, 256,
    320, 384, 448, 512, 640, 768, 896, 1024,
    1280, 1536, 1792, 2048,
    2560, 3072, 4096, 8192, 16384
};

static uint8_t old_size_to_class_lut[129]; /* index = (size + 15) >> 4, 0..128 */
static uint16_t old_class_cap[OLD_NUM_CLASSES];
static uint32_t old_class_inv[OLD_NUM_CLASSES]; /* ceil(2^32 / slot_size) */
static uint64_t old_class_valid_mask[OLD_NUM_CLASSES][OLD_SPAN_BITMAP_WORDS];

/* Static 16B-aligned empty sentinels for count==0 / size==0 (P0-7). */
MLF_ALIGNAS(16) static const uint64_t old_empty_ptr_array_sentinel[2] = {0u, 0u};
MLF_ALIGNAS(16) static const char old_empty_raw_sentinel[16] = {0};

static int old_initialized;
static int old_in_gc;
static int old_in_nursery_gc; /* hard re-entrancy block while Nursery is mid-evacuation (P0-5) */
static int old_major_gc_pending;
static int old_verify;
static int old_print_stats;
static int old_stats_atexit_registered;
static size_t old_os_page_size = 4096u;
static uintptr_t old_stack_low;
static uintptr_t old_stack_bottom;
static OldGenHooks old_hooks;

/* Chunk & Large Object directories */
static uintptr_t old_min_addr = UINTPTR_MAX;
static uintptr_t old_max_addr = 0u;
static uintptr_t old_addr_span = 0u;
static uint8_t *old_dir_l1[OLD_DIR_L1_SIZE];
static size_t old_dir_l1_count;
static uintptr_t old_dir_single_l1;
static const uint8_t *old_dir_single_l2;

static OldChunkHeader *old_chunks_head;
static OldChunkHeader *old_free_chunk_hint;
static size_t old_chunk_count;
static size_t old_cached_empty_chunks;

static OldLargeHeader *old_large_head;
static size_t old_large_count;
static OldLargeHeader **old_large_index;
static size_t old_large_index_cap;
static size_t old_large_index_count;
static int old_large_index_dirty;

/* Out-of-band BSS pool metadata so MADV_FREE on 100% of a pooled mapping can never
 * discard intrusive linked-list pointers if the OS reclaims page 0 under pressure. */
typedef struct OldLargePoolEntry {
    void *ptr;
    uint32_t map_bytes;
    uint8_t idle_cycles;
    uint8_t advised;
} OldLargePoolEntry;

static OldLargePoolEntry old_large_pool[OLD_LARGE_POOL_BINS][OLD_LARGE_POOL_BIN_CAP];
static uint32_t old_large_pool_len[OLD_LARGE_POOL_BINS];
static size_t old_large_pool_bytes;
#if defined(MLF_OLDGEN_TEST_HOOKS)
static int old_test_fail_chunk_allocs;
#endif

/* Segregated pools */
static OldSizePool old_pools[OLD_SPAN_KIND_COUNT][OLD_NUM_CLASSES];

/* Finalizer side-list (BIG_INTEGER, SMALL_INT_TABLE, INT_TABLE) */
static void **old_fin_list;
static size_t old_fin_count;
static size_t old_fin_cap;

/* Explicit 8-byte packed Mark Stack (OPT-2) */
static uintptr_t *old_mark_stack;
static size_t old_mark_top;
static size_t old_mark_cap;
static size_t old_mark_hard_cap = 0u; /* 0 = unlimited; >0 for overflow testing */
static int old_mark_overflow;

/* Watermark & environment policy */
static size_t old_bytes_since_gc;
static size_t old_next_gc_bytes = 512u * 1024u * 1024u;
static size_t old_gc_cap_bytes = 512u * 1024u * 1024u;
static size_t old_initial_heap_bytes = 512u * 1024u * 1024u;
static size_t old_max_heap_bytes = 0u; /* 0 = uncapped */
static size_t old_nursery_reserved_bytes = 0u;
static size_t old_free_space_divisor = 1u;
static int old_suppress_direct_gc; /* set by caller when Nursery is active! */

/* Exact live external (e.g. GMP limb) bytes tracked directly in allocator hooks.
 * Default 8 MiB floor keeps transient bignum churn cache-resident and bounds RSS
 * without triggering spurious Major GCs on long-lived retained bignums. */
static size_t old_external_live_bytes;
static size_t old_external_live_after_gc;
static size_t old_external_floor_bytes = 8u * 1024u * 1024u;
static size_t old_external_next_gc_bytes = 8u * 1024u * 1024u;

static OldGenStats old_stats;

/* Overflow- and underflow-safe check that (old_stats.mapped_bytes +
 * old_nursery_reserved_bytes + add_bytes) does not exceed old_max_heap_bytes,
 * even if mlf_gc_set_max_heap_bytes() lowers the cap below an active nursery. */
static inline int old_would_exceed_max_heap(size_t add_bytes) {
    if (!old_max_heap_bytes) return 0;
    size_t mapped = (size_t)old_stats.mapped_bytes;
    if (add_bytes > old_max_heap_bytes) return 1;
    size_t budget = old_max_heap_bytes - add_bytes;
    if (old_nursery_reserved_bytes > budget) return 1;
    return mapped > budget - old_nursery_reserved_bytes;
}

static inline size_t old_external_live(void) {
#if defined(_MSC_VER) && !defined(__clang__)
    return (size_t)_InterlockedCompareExchange64((volatile LONG64 *)&old_external_live_bytes, 0, 0);
#else
    return __atomic_load_n(&old_external_live_bytes, __ATOMIC_RELAXED);
#endif
}

static inline void old_external_add(size_t bytes) {
    if (!bytes) return;
#if defined(_MSC_VER) && !defined(__clang__)
    for (;;) {
        size_t cur = old_external_live();
        size_t next = (bytes > SIZE_MAX - cur) ? SIZE_MAX : (cur + bytes);
        if ((size_t)_InterlockedCompareExchange64((volatile LONG64 *)&old_external_live_bytes,
                                                  (LONG64)next, (LONG64)cur) == cur)
            break;
    }
#else
    size_t cur = __atomic_load_n(&old_external_live_bytes, __ATOMIC_RELAXED);
    for (;;) {
        size_t next = (bytes > SIZE_MAX - cur) ? SIZE_MAX : (cur + bytes);
        if (__atomic_compare_exchange_n(&old_external_live_bytes, &cur, next, 1,
                                        __ATOMIC_RELAXED, __ATOMIC_RELAXED))
            break;
    }
#endif
}

static inline void old_external_sub(size_t bytes) {
    if (!bytes) return;
#if defined(_MSC_VER) && !defined(__clang__)
    for (;;) {
        size_t cur = old_external_live();
        size_t next = (bytes >= cur) ? 0u : (cur - bytes);
        if ((size_t)_InterlockedCompareExchange64((volatile LONG64 *)&old_external_live_bytes,
                                                  (LONG64)next, (LONG64)cur) == cur)
            break;
    }
#else
    size_t cur = __atomic_load_n(&old_external_live_bytes, __ATOMIC_RELAXED);
    for (;;) {
        size_t next = (bytes >= cur) ? 0u : (cur - bytes);
        if (__atomic_compare_exchange_n(&old_external_live_bytes, &cur, next, 1,
                                        __ATOMIC_RELAXED, __ATOMIC_RELAXED))
            break;
    }
#endif
}

static inline int old_external_due(void) {
    return old_external_live() >= old_external_next_gc_bytes;
}

static inline size_t old_compute_external_next_gc(size_t base_live, size_t div) {
    size_t ext_grow = base_live / (div ? div : 1u);
    if (ext_grow < old_external_floor_bytes) ext_grow = old_external_floor_bytes;
    if (old_gc_cap_bytes && ext_grow > old_gc_cap_bytes) ext_grow = old_gc_cap_bytes;
    if (old_max_heap_bytes && old_max_heap_bytes >= 512u * 1024u && ext_grow > old_max_heap_bytes / 2u) {
        ext_grow = old_max_heap_bytes / 2u;
    }
    return (ext_grow > SIZE_MAX - base_live) ? SIZE_MAX : (base_live + ext_grow);
}

static inline void old_update_external_watermark(size_t div) {
    size_t ext_live = old_external_live();
    old_external_live_after_gc = ext_live;
    old_external_next_gc_bytes = old_compute_external_next_gc(ext_live, div);
}

/* ============================================================================
 * Internal Fatal & Helpers
 * ============================================================================ */

static _Noreturn void old_oom(const char *msg) {
    if (old_hooks.oom_fail) old_hooks.oom_fail(msg);
    fprintf(stderr, "Runtime: %s\n", msg);
    exit(1);
}

static inline size_t old_align_up(size_t n, size_t align) {
    return (n + (align - 1u)) & ~(align - 1u);
}

static inline uint8_t old_class_for_size(size_t size) {
    if (MLF_LIKELY(size <= 2048u)) {
        size_t g = (size <= 16u) ? 1u : ((size + 15u) >> 4);
        return old_size_to_class_lut[g];
    }
    if (size <= 2560u) return 28u;
    if (size <= 3072u) return 29u;
    if (size <= 4096u) return 30u;
    if (size <= 8192u) return 31u;
    return 32u;
}

static inline OldChunkHeader *old_span_chunk(const OldSpanMeta *sp) {
    return (OldChunkHeader *)((uintptr_t)sp & ~(uintptr_t)OLD_CHUNK_MASK);
}

static inline char *old_span_start(const OldChunkHeader *ch, uint32_t span_idx) {
    return (char *)ch + ((size_t)span_idx << OLD_SPAN_SHIFT);
}

static inline size_t old_slot_index_in_span(size_t off_in_span, uint8_t size_class) {
    uint16_t slot_sz = old_class_sizes[size_class];
    if ((slot_sz & (slot_sz - 1u)) == 0u) {
        return off_in_span / slot_sz; /* compiler turns into shift via switch or mask */
    }
    size_t idx = (size_t)(((uint64_t)off_in_span * (uint64_t)old_class_inv[size_class]) >> 32);
    if ((idx + 1u) * (size_t)slot_sz <= off_in_span) ++idx;
    if (idx * (size_t)slot_sz > off_in_span) --idx;
    return idx;
}

static inline uintptr_t old_slot_base_in_span(const OldChunkHeader *ch,
                                              const OldSpanMeta *sp,
                                              uintptr_t addr) {
    uintptr_t sstart = (uintptr_t)old_span_start(ch, sp->span_idx);
    size_t off = (size_t)(addr - sstart);
    uint16_t sz = sp->slot_size;
    if ((sz & (sz - 1u)) == 0u) {
        return sstart + (off & ~(size_t)(sz - 1u));
    }
    size_t idx = old_slot_index_in_span(off, sp->size_class);
    return sstart + idx * (size_t)sz;
}

/* ============================================================================
 * 2-Level 48-Bit VA Chunk Directory (P0-2)
 * ============================================================================ */

static inline uint8_t old_dir_get_slot_raw(uintptr_t addr) {
    /* Common case: every 2 MiB chunk and large mapping resides in a single
     * 16 GiB L1 region. One shift+compare skips both the 48-bit guard and
     * the L1 pointer-chase on every Major GC mark edge. Avoid MLF_LIKELY
     * here (inlined into old_mark_obj_ptr; see HotColdSplitting note). */
    if (old_dir_single_l2 != NULL) {
        if ((addr >> (OLD_CHUNK_SHIFT + OLD_DIR_L2_BITS)) != old_dir_single_l1) {
            return OLD_DIR_NONE;
        }
        return old_dir_single_l2[(size_t)((addr >> OLD_CHUNK_SHIFT) & OLD_DIR_L2_MASK)];
    }
#if UINTPTR_MAX > 0xFFFFFFFFu
    if ((addr >> 48) != 0u) return OLD_DIR_NONE;
#endif
    size_t l1 = (size_t)((addr >> (OLD_CHUNK_SHIFT + OLD_DIR_L2_BITS)) & (OLD_DIR_L1_SIZE - 1u));
    const uint8_t *l2 = old_dir_l1[l1];
    if (!l2) return OLD_DIR_NONE;
    size_t l2i = (size_t)((addr >> OLD_CHUNK_SHIFT) & OLD_DIR_L2_MASK);
    return l2[l2i];
}

static inline uint8_t old_dir_lookup(uintptr_t addr) {
    if (MLF_UNLIKELY(addr - old_min_addr >= old_addr_span)) return OLD_DIR_NONE;
    return old_dir_get_slot_raw(addr);
}

static void old_dir_set_slot(uintptr_t slot_addr, uint8_t val) {
#if UINTPTR_MAX > 0xFFFFFFFFu
    if ((slot_addr >> 48) != 0u) old_oom("unsupported >48-bit virtual address");
#endif
    size_t l1 = (size_t)((slot_addr >> (OLD_CHUNK_SHIFT + OLD_DIR_L2_BITS)) & (OLD_DIR_L1_SIZE - 1u));
    uint8_t *l2 = old_dir_l1[l1];
    if (!l2) {
        if (val == OLD_DIR_NONE) return;
        l2 = (uint8_t *)old_sys_calloc(OLD_DIR_L2_SIZE, 1u);
        if (!l2) old_oom("out of memory");
        old_dir_l1[l1] = l2;
        old_stats.meta_bytes += OLD_DIR_L2_SIZE;
        if (old_dir_l1_count == 0u) {
            old_dir_single_l1 = (uintptr_t)l1;
            old_dir_single_l2 = l2;
        } else {
            old_dir_single_l2 = NULL;
        }
        ++old_dir_l1_count;
    }
    size_t l2i = (size_t)((slot_addr >> OLD_CHUNK_SHIFT) & OLD_DIR_L2_MASK);
    l2[l2i] = val;
}

static void old_bounds_extend(uintptr_t lo, uintptr_t hi) {
    if (lo < old_min_addr) old_min_addr = lo;
    if (hi > old_max_addr) old_max_addr = hi;
    old_addr_span = (old_max_addr > old_min_addr) ? (old_max_addr - old_min_addr) : 0u;
}

static void old_dir_set_range(uintptr_t lo, uintptr_t hi, uint8_t val, int only_if_large) {
    if (lo >= hi) return;
    uintptr_t cur = lo & ~(uintptr_t)OLD_CHUNK_MASK;
    uintptr_t last = (hi - 1u) & ~(uintptr_t)OLD_CHUNK_MASK;
    for (;;) {
        if (!only_if_large || old_dir_get_slot_raw(cur) == OLD_DIR_LARGE) {
            old_dir_set_slot(cur, val);
        }
        if (cur == last) break;
        cur += OLD_CHUNK_SIZE;
    }
}

/* ============================================================================
 * 3-Platform OS Memory Mapping & Protection (OPT-4, VERIFY=2 Memo #2)
 * ============================================================================ */

static void old_span_protect_none(OldChunkHeader *ch, OldSpanMeta *sp) {
    if (sp->protected_none) return;
    void *start = old_span_start(ch, sp->span_idx);
#if defined(_WIN32)
    DWORD old_prot = 0;
    if (!VirtualProtect(start, OLD_SPAN_SIZE, PAGE_NOACCESS, &old_prot)) {
        fprintf(stderr, "Runtime: oldgen VirtualProtect(%p, NOACCESS) failed\n", start);
        abort();
    }
#else
    if (mprotect(start, OLD_SPAN_SIZE, PROT_NONE) != 0) {
        fprintf(stderr, "Runtime: oldgen mprotect(%p, PROT_NONE) failed\n", start);
        abort();
    }
#endif
    sp->protected_none = 1u;
}

static void old_span_protect_rw(OldChunkHeader *ch, OldSpanMeta *sp) {
    if (!sp->protected_none) return;
    void *start = old_span_start(ch, sp->span_idx);
#if defined(_WIN32)
    DWORD old_prot = 0;
    if (!VirtualProtect(start, OLD_SPAN_SIZE, PAGE_READWRITE, &old_prot)) {
        fprintf(stderr, "Runtime: oldgen VirtualProtect(%p, RW) failed\n", start);
        abort();
    }
#else
    if (mprotect(start, OLD_SPAN_SIZE, PROT_READ | PROT_WRITE) != 0) {
        fprintf(stderr, "Runtime: oldgen mprotect(%p, RW) failed\n", start);
        abort();
    }
#endif
    sp->protected_none = 0u;
}

static void old_os_advise_unused(void *start, size_t bytes) {
    /* Memo #2 Iron Rule: NEVER madvise/MEM_RESET when VERIFY>=2 (PROT_NONE/PAGE_NOACCESS). */
    if (old_verify >= 2 || bytes == 0u) return;
#if defined(_WIN32)
    (void)VirtualAlloc(start, bytes, MEM_RESET, PAGE_READWRITE);
#elif defined(MADV_FREE)
    /* Lazy OS reclamation (macOS + Linux 4.5+): zero page-fault tax if reused before OS pressure. */
    (void)madvise(start, bytes, MADV_FREE);
#elif defined(MADV_DONTNEED)
    (void)madvise(start, bytes, MADV_DONTNEED);
#else
    (void)start; (void)bytes;
#endif
}

static OldChunkHeader *old_os_alloc_chunk(void) {
#if defined(MLF_OLDGEN_TEST_HOOKS)
    if (old_test_fail_chunk_allocs > 0) {
        --old_test_fail_chunk_allocs;
        return NULL;
    }
#endif
#if defined(_WIN32)
    /* OPT-4: Pure VirtualAlloc 2 MiB alignment, zero VirtualAlloc2 / OneCore.lib. */
    for (int attempt = 0; attempt < 4; ++attempt) {
        void *res = VirtualAlloc(NULL, (size_t)(OLD_CHUNK_SIZE * 2u), MEM_RESERVE, PAGE_NOACCESS);
        if (!res) return NULL;
        uintptr_t aligned = ((uintptr_t)res + OLD_CHUNK_MASK) & ~(uintptr_t)OLD_CHUNK_MASK;
        (void)VirtualFree(res, 0, MEM_RELEASE);
        void *exact = VirtualAlloc((void *)aligned, (size_t)OLD_CHUNK_SIZE,
                                   MEM_RESERVE | MEM_COMMIT, PAGE_READWRITE);
        if (exact) {
            OldChunkHeader *ch = (OldChunkHeader *)exact;
            ch->raw_reservation_base = exact;
            return ch;
        }
    }
    /* Fallback: keep 4 MiB reserve, commit ONLY [aligned, aligned + 2 MiB). */
    void *res = VirtualAlloc(NULL, (size_t)(OLD_CHUNK_SIZE * 2u), MEM_RESERVE, PAGE_NOACCESS);
    if (!res) return NULL;
    uintptr_t aligned = ((uintptr_t)res + OLD_CHUNK_MASK) & ~(uintptr_t)OLD_CHUNK_MASK;
    void *committed = VirtualAlloc((void *)aligned, (size_t)OLD_CHUNK_SIZE,
                                   MEM_COMMIT, PAGE_READWRITE);
    if (!committed) {
        (void)VirtualFree(res, 0, MEM_RELEASE);
        return NULL;
    }
    OldChunkHeader *ch = (OldChunkHeader *)committed;
    ch->raw_reservation_base = res;
    return ch;
#else
    size_t req = (size_t)(OLD_CHUNK_SIZE * 2u);
    void *raw = mmap(NULL, req, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
    if (raw == MAP_FAILED) return NULL;
    uintptr_t base = (uintptr_t)raw;
    uintptr_t aligned = (base + OLD_CHUNK_MASK) & ~(uintptr_t)OLD_CHUNK_MASK;
    size_t head = (size_t)(aligned - base);
    size_t tail = (size_t)((base + req) - (aligned + OLD_CHUNK_SIZE));
    if (head > 0u) (void)munmap((void *)base, head);
    if (tail > 0u) (void)munmap((void *)(aligned + OLD_CHUNK_SIZE), tail);
#if defined(__linux__) && defined(MADV_HUGEPAGE)
    if (old_verify < 2) {
        (void)madvise((void *)aligned, (size_t)OLD_CHUNK_SIZE, MADV_HUGEPAGE);
    }
#endif
    OldChunkHeader *ch = (OldChunkHeader *)aligned;
    ch->raw_reservation_base = (void *)aligned;
    return ch;
#endif
}

static void old_os_free_chunk(OldChunkHeader *ch) {
#if defined(_WIN32)
    void *base = ch->raw_reservation_base ? ch->raw_reservation_base : (void *)ch;
    (void)VirtualFree(base, 0, MEM_RELEASE);
#else
    (void)munmap((void *)ch, (size_t)OLD_CHUNK_SIZE);
#endif
}

static void *old_os_alloc_large_raw(size_t map_bytes) {
#if defined(_WIN32)
    return VirtualAlloc(NULL, map_bytes, MEM_RESERVE | MEM_COMMIT, PAGE_READWRITE);
#else
    void *p = mmap(NULL, map_bytes, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
    return (p == MAP_FAILED) ? NULL : p;
#endif
}

static void old_os_free_large_raw(void *p, size_t map_bytes) {
#if defined(_WIN32)
    (void)map_bytes;
    (void)VirtualFree(p, 0, MEM_RELEASE);
#else
    (void)munmap(p, map_bytes);
#endif
}

static size_t old_large_pool_budget(void) {
    if (old_verify >= 2 || old_max_heap_bytes > 0u) return 0u;
    return OLD_LARGE_POOL_MAX_TOTAL;
}

static void old_large_pool_drain_all(void) {
    for (size_t b = 0u; b < OLD_LARGE_POOL_BINS; ++b) {
        while (old_large_pool_len[b] > 0u) {
            OldLargePoolEntry e = old_large_pool[b][--old_large_pool_len[b]];
            old_large_pool_bytes -= (size_t)e.map_bytes;
            old_stats.mapped_bytes -= (size_t)e.map_bytes;
            old_stats.unmapped_bytes += (size_t)e.map_bytes;
            old_os_free_large_raw(e.ptr, (size_t)e.map_bytes);
        }
    }
}

static void *old_large_pool_pop(size_t bin) {
    if (old_verify >= 2 || old_max_heap_bytes > 0u) return NULL;
    if (bin >= OLD_LARGE_POOL_BINS || old_large_pool_len[bin] == 0u) return NULL;
    OldLargePoolEntry e = old_large_pool[bin][--old_large_pool_len[bin]];
    old_large_pool_bytes -= (size_t)e.map_bytes;
    ++old_stats.large_pool_hits;
    return e.ptr;
}

static int old_large_pool_try_push(void *ptr, size_t map_bytes, size_t budget) {
    if (old_verify >= 2 || old_max_heap_bytes > 0u || old_os_page_size > OLD_LARGE_POOL_STEP) return 0;
    if (map_bytes < OLD_LARGE_POOL_STEP || map_bytes > OLD_LARGE_POOL_MAX_BYTES) return 0;
    if ((map_bytes % OLD_LARGE_POOL_STEP) != 0u) return 0;
    size_t bin = (map_bytes / OLD_LARGE_POOL_STEP) - 1u;
    if (bin >= OLD_LARGE_POOL_BINS || old_large_pool_len[bin] >= OLD_LARGE_POOL_BIN_CAP) return 0;
    if (old_large_pool_bytes + map_bytes > budget) return 0;
    OldLargePoolEntry *slot = &old_large_pool[bin][old_large_pool_len[bin]++];
    slot->ptr = ptr;
    slot->map_bytes = (uint32_t)map_bytes;
    slot->idle_cycles = 0u;
    slot->advised = 0u;
    old_large_pool_bytes += map_bytes;
    return 1;
}

static void old_large_pool_age_and_evict(size_t budget) {
    for (size_t b = 0u; b < OLD_LARGE_POOL_BINS; ++b) {
        uint32_t out = 0u;
        uint32_t len = old_large_pool_len[b];
        for (uint32_t i = 0u; i < len; ++i) {
            OldLargePoolEntry e = old_large_pool[b][i];
            if (e.idle_cycles < 255u) ++e.idle_cycles;
            if (old_verify >= 2 || e.idle_cycles >= 2u || old_large_pool_bytes > budget) {
                old_large_pool_bytes -= (size_t)e.map_bytes;
                old_stats.mapped_bytes -= (size_t)e.map_bytes;
                old_stats.unmapped_bytes += (size_t)e.map_bytes;
                old_os_free_large_raw(e.ptr, (size_t)e.map_bytes);
            } else {
                if (e.idle_cycles == 1u && !e.advised) {
                    old_os_advise_unused(e.ptr, (size_t)e.map_bytes);
                    e.advised = 1u;
                }
                old_large_pool[b][out++] = e;
            }
        }
        old_large_pool_len[b] = out;
    }
}

/* Portable C stack bounds [low, high) (zero BDWGC dependency; ASan fake-stack safe). */
static void old_detect_stack_bounds(uintptr_t *out_low, uintptr_t *out_high) {
    *out_low = 0u;
    *out_high = 0u;
#if defined(_WIN32)
    uintptr_t stack_probe = 0u;
    MEMORY_BASIC_INFORMATION mbi;
    if (VirtualQuery(&stack_probe, &mbi, sizeof(mbi)) != 0u && mbi.AllocationBase != NULL) {
        void *alloc_base = mbi.AllocationBase;
        uintptr_t low = (uintptr_t)alloc_base;
        uintptr_t high = (uintptr_t)mbi.BaseAddress + (uintptr_t)mbi.RegionSize;
        while (VirtualQuery((LPCVOID)high, &mbi, sizeof(mbi)) != 0u &&
               mbi.AllocationBase == alloc_base && mbi.State == MEM_COMMIT &&
               mbi.RegionSize > 0u) {
            uintptr_t next_high = (uintptr_t)mbi.BaseAddress + (uintptr_t)mbi.RegionSize;
            if (next_high <= high) break;
            high = next_high;
        }
        *out_low = low;
        *out_high = high;
    }
#elif defined(__APPLE__)
    pthread_t self = pthread_self();
    uintptr_t high = (uintptr_t)pthread_get_stackaddr_np(self);
    size_t sz = pthread_get_stacksize_np(self);
    *out_high = high;
    *out_low = (high > sz) ? (high - sz) : 0u;
#else
    extern int pthread_getattr_np(pthread_t, pthread_attr_t *);
    pthread_attr_t attr;
    if (pthread_getattr_np(pthread_self(), &attr) == 0) {
        void *addr = NULL;
        size_t sz = 0;
        int ok = pthread_attr_getstack(&attr, &addr, &sz);
        pthread_attr_destroy(&attr);
        if (ok == 0 && addr && sz) {
            *out_low = (uintptr_t)addr;
            *out_high = (uintptr_t)((char *)addr + sz);
        }
    }
#endif
}

/* ============================================================================
 * Span List Helpers (Most-Full-First: partial_high / partial_low / full_list)
 * ============================================================================ */

static void old_pool_push_span(OldSizePool *pool, OldSpanMeta *sp, uint8_t bucket) {
    OldSpanMeta **head = NULL;
    if (bucket == OLD_BUCKET_PARTIAL_HIGH) head = &pool->partial_high;
    else if (bucket == OLD_BUCKET_PARTIAL_LOW) head = &pool->partial_low;
    else if (bucket == OLD_BUCKET_FULL) head = &pool->full_list;
    else return;
    sp->prev = NULL;
    sp->next = *head;
    if (*head) (*head)->prev = sp;
    *head = sp;
    sp->list_bucket = bucket;
}

static OldSpanMeta *old_pool_pop_span(OldSizePool *pool, uint8_t bucket) {
    OldSpanMeta **head = (bucket == OLD_BUCKET_PARTIAL_HIGH)
        ? &pool->partial_high : &pool->partial_low;
    OldSpanMeta *sp = *head;
    if (!sp) return NULL;
    *head = sp->next;
    if (sp->next) sp->next->prev = NULL;
    sp->prev = NULL;
    sp->next = NULL;
    sp->list_bucket = OLD_BUCKET_NONE;
    return sp;
}

/* ============================================================================
 * OPT-1: Active Cursor Flush & Batch alloc_bits Management
 * ============================================================================ */

static void old_flush_cursor(OldSizePool *pool) {
    OldPoolCursor *cur = &pool->active;
    if (cur->mode == 0u || !cur->span) return;
    OldChunkHeader *ch = cur->chunk;
    OldSpanMeta *sp = cur->span;
    size_t base_w = (size_t)sp->span_idx * OLD_SPAN_BITMAP_WORDS;
    const uint64_t *vmask = old_class_valid_mask[sp->size_class];

    if (cur->mode == 1u) {
        /* Fresh bump span: batch-set alloc_bits for [span_start .. bump_ptr) ONLY. */
        char *sstart = old_span_start(ch, sp->span_idx);
        size_t used_granules = (size_t)(cur->bump_ptr - sstart) >> OLD_GRANULE_SHIFT;
        for (size_t w = 0; w < OLD_SPAN_BITMAP_WORDS; ++w) {
            size_t bit_lo = w << 6;
            if (bit_lo + 64u <= used_granules) {
                ch->alloc_bits[base_w + w] = vmask[w];
            } else if (bit_lo < used_granules) {
                size_t rem = used_granules - bit_lo;
                uint64_t m = (UINT64_C(1) << rem) - 1u;
                ch->alloc_bits[base_w + w] = vmask[w] & m;
            } else {
                ch->alloc_bits[base_w + w] = 0u;
            }
        }
    } else if (cur->mode == 2u) {
        /* Recycled bitmap span: sync active cur_free_word back into free_bits[],
         * then restore alloc_bits = V & ~F (original live bits union popped bits). */
        if (cur->word_idx < OLD_SPAN_BITMAP_WORDS) {
            cur->free_bits[cur->word_idx] = cur->cur_free_word;
        }
        for (size_t w = 0; w < OLD_SPAN_BITMAP_WORDS; ++w) {
            ch->alloc_bits[base_w + w] = vmask[w] & ~cur->free_bits[w];
        }
    }

    sp->state = OLD_SPAN_FULL;
    old_pool_push_span(pool, sp, OLD_BUCKET_FULL);
    memset(cur, 0, sizeof(*cur));
}

static void old_flush_all_active_pools(void) {
    for (size_t k = 0; k < OLD_SPAN_KIND_COUNT; ++k) {
        for (size_t c = 0; c < OLD_NUM_CLASSES; ++c) {
            old_flush_cursor(&old_pools[k][c]);
        }
    }
}

/* ============================================================================
 * Chunk & Span Acquisition
 * ============================================================================ */

static OldChunkHeader *old_create_chunk(void) {
    OldChunkHeader *ch = old_os_alloc_chunk();
    if (!ch) return NULL;

    ch->prev = NULL;
    ch->next = old_chunks_head;
    if (old_chunks_head) old_chunks_head->prev = ch;
    old_chunks_head = ch;
    ++old_chunk_count;

    /* Bits 4..127 are usable free spans */
    ch->free_span_mask[0] = ~UINT64_C(0xF); /* bits 4..63 */
    ch->free_span_mask[1] = ~UINT64_C(0);   /* bits 64..127 */
    ch->free_span_count = OLD_USABLE_SPANS;
    ch->is_cached_empty = 0u;

    for (uint32_t s = OLD_HEADER_SPANS; s < OLD_SPANS_PER_CHUNK; ++s) {
        ch->spans[s].span_idx = s;
        ch->spans[s].state = OLD_SPAN_FREE;
        if (old_verify >= 2) {
            old_span_protect_none(ch, &ch->spans[s]);
        }
    }

    uintptr_t lo = (uintptr_t)ch;
    uintptr_t hi = lo + OLD_CHUNK_SIZE;
    old_bounds_extend(lo, hi);
    old_dir_set_slot(lo, OLD_DIR_CHUNK);

    old_stats.mapped_bytes += OLD_CHUNK_SIZE;
    old_stats.meta_bytes += OLD_CHUNK_HEADER_SIZE;
    if (old_stats.mapped_bytes > old_stats.peak_mapped_bytes)
        old_stats.peak_mapped_bytes = old_stats.mapped_bytes;
    return ch;
}

static OldSpanMeta *old_acquire_free_span(OldSpanKind kind, uint8_t size_class) {
    OldChunkHeader *target = NULL;
    if (old_free_chunk_hint && old_free_chunk_hint->free_span_count > 0u) {
        target = old_free_chunk_hint;
    } else {
        for (OldChunkHeader *ch = old_chunks_head; ch; ch = ch->next) {
            if (ch->free_span_count > 0u) {
                target = ch;
                break;
            }
        }
    }
    if (!target) {
        if (old_would_exceed_max_heap(OLD_CHUNK_SIZE)) {
            old_large_pool_drain_all();
            if (old_would_exceed_max_heap(OLD_CHUNK_SIZE)) {
                return NULL;
            }
        }
        target = old_create_chunk();
        if (!target && old_large_pool_bytes > 0u) {
            old_large_pool_drain_all();
            target = old_create_chunk();
        }
        if (!target) return NULL;
    }
    old_free_chunk_hint = target;

    if (target->is_cached_empty) {
        target->is_cached_empty = 0u;
        if (old_cached_empty_chunks > 0u) --old_cached_empty_chunks;
    }

    uint32_t sidx = 0u;
    if (target->free_span_mask[0]) {
        sidx = old_ctz64(target->free_span_mask[0]);
        target->free_span_mask[0] &= ~(UINT64_C(1) << sidx);
    } else {
        uint32_t b = old_ctz64(target->free_span_mask[1]);
        target->free_span_mask[1] &= ~(UINT64_C(1) << b);
        sidx = 64u + b;
    }
    --target->free_span_count;

    OldSpanMeta *sp = &target->spans[sidx];
    if (sp->protected_none) old_span_protect_rw(target, sp);

    sp->prev = NULL;
    sp->next = NULL;
    sp->slot_size = old_class_sizes[size_class];
    sp->capacity = old_class_cap[size_class];
    sp->live_count = 0u;
    sp->kind = (uint8_t)kind;
    sp->size_class = size_class;
    sp->state = OLD_SPAN_ACTIVE;
    sp->list_bucket = OLD_BUCKET_NONE;
    sp->idle_cycles = 0u;
    return sp;
}

/* Forward declaration for watermark trigger inside refill */
static MLF_NOINLINE void old_collect_internal(void);

static int old_activate_recycled_span(OldSizePool *pool, OldSpanMeta *sp) {
    OldChunkHeader *ch = old_span_chunk(sp);
    size_t base_w = (size_t)sp->span_idx * OLD_SPAN_BITMAP_WORDS;
    const uint64_t *vmask = old_class_valid_mask[sp->size_class];
    OldPoolCursor *cur = &pool->active;
    uint8_t first_w = (uint8_t)OLD_SPAN_BITMAP_WORDS;
    for (size_t w = 0; w < OLD_SPAN_BITMAP_WORDS; ++w) {
        uint64_t fw = (~ch->alloc_bits[base_w + w]) & vmask[w];
        cur->free_bits[w] = fw;
        ch->alloc_bits[base_w + w] = vmask[w];
        if (fw != 0u && first_w == OLD_SPAN_BITMAP_WORDS) {
            first_w = (uint8_t)w;
        }
    }
    if (MLF_UNLIKELY(first_w == OLD_SPAN_BITMAP_WORDS)) {
        /* All valid slots already allocated: reclassify FULL and keep scanning. */
        sp->state = OLD_SPAN_FULL;
        sp->live_count = sp->capacity;
        old_pool_push_span(pool, sp, OLD_BUCKET_FULL);
        memset(cur, 0, sizeof(*cur));
        return 0;
    }
    char *sstart = old_span_start(ch, sp->span_idx);
    sp->state = OLD_SPAN_ACTIVE;
    cur->span = sp;
    cur->chunk = ch;
    cur->bump_ptr = NULL;
    cur->bump_end = NULL;
    cur->cur_free_word = cur->free_bits[first_w];
    cur->free_bits[first_w] = 0u;
    cur->word_base = sstart + ((size_t)first_w << (6u + OLD_GRANULE_SHIFT));
    cur->span_start = sstart;
    cur->slot_size = sp->slot_size;
    cur->word_idx = first_w;
    cur->mode = 2u;
    return 1;
}

static MLF_NOINLINE void *old_cursor_pop_recycled_next_word(OldPoolCursor *cur) {
    uint32_t wi = (uint32_t)cur->word_idx;
    if (wi < OLD_SPAN_BITMAP_WORDS) ++wi;
    while (wi < OLD_SPAN_BITMAP_WORDS) {
        uint64_t fw = cur->free_bits[wi];
        if (fw != 0u) {
            unsigned bit = old_ctz64(fw);
            cur->free_bits[wi] = 0u;
            cur->cur_free_word = fw & (fw - 1u);
            cur->word_base = cur->span_start + ((size_t)wi << (6u + OLD_GRANULE_SHIFT));
            cur->word_idx = (uint8_t)wi;
            return cur->word_base + ((size_t)bit << OLD_GRANULE_SHIFT);
        }
        ++wi;
    }
    cur->cur_free_word = 0u;
    cur->word_base = NULL;
    cur->word_idx = (uint8_t)OLD_SPAN_BITMAP_WORDS;
    return NULL;
}

static int old_refill_pool(OldSpanKind kind, uint8_t size_class) {
    OldSizePool *pool = &old_pools[kind][size_class];
    old_flush_cursor(pool);

    /* Watermark trigger when allowed (P0-5: never re-enter inside GC or Nursery evacuation) */
    if (!old_in_gc && !old_in_nursery_gc && !old_suppress_direct_gc &&
        (old_bytes_since_gc >= old_next_gc_bytes || old_external_due())) {
        if (old_hooks.pre_major_gc) old_hooks.pre_major_gc();
        old_collect_internal();
    }

    /* OPT-3 Most-Full-First: prefer partial_high, then partial_low, then fresh free span. */
    OldSpanMeta *sp;
    while ((sp = old_pool_pop_span(pool, OLD_BUCKET_PARTIAL_HIGH)) != NULL ||
           (sp = old_pool_pop_span(pool, OLD_BUCKET_PARTIAL_LOW)) != NULL) {
        if (old_activate_recycled_span(pool, sp)) return 1;
    }

    sp = old_acquire_free_span(kind, size_class);
    if (!sp && !old_in_gc && !old_in_nursery_gc) {
        /* Pre-OOM emergency collection (respecting P0-5 pre_major_gc hook!) */
        if (old_hooks.pre_major_gc) old_hooks.pre_major_gc();
        old_collect_internal();
        while ((sp = old_pool_pop_span(pool, OLD_BUCKET_PARTIAL_HIGH)) != NULL ||
               (sp = old_pool_pop_span(pool, OLD_BUCKET_PARTIAL_LOW)) != NULL) {
            if (old_activate_recycled_span(pool, sp)) return 1;
        }
        sp = old_acquire_free_span(kind, size_class);
    }
    if (!sp) return 0;

    OldChunkHeader *ch = old_span_chunk(sp);
    char *sstart = old_span_start(ch, sp->span_idx);
    pool->active.span = sp;
    pool->active.chunk = ch;
    pool->active.bump_ptr = sstart;
    pool->active.bump_end = sstart + (size_t)sp->capacity * (size_t)sp->slot_size;
    pool->active.cur_free_word = 0u;
    pool->active.word_base = NULL;
    pool->active.span_start = sstart;
    pool->active.word_idx = 0u;
    pool->active.slot_size = sp->slot_size;
    pool->active.mode = 1u;
    return 1;
}

static MLF_NOINLINE void *old_alloc_small_refill_uninit(OldSpanKind kind, uint8_t cls) {
    OldSizePool *pool = &old_pools[kind][cls];
    OldPoolCursor *cur = &pool->active;
    if (cur->mode == 2u) {
        void *p = old_cursor_pop_recycled_next_word(cur);
        if (MLF_LIKELY(p != NULL)) return p;
    }
    if (!old_refill_pool(kind, cls)) old_oom("out of memory");
    uint16_t slot_sz = old_class_sizes[cls];
    if (cur->mode == 1u) {
        void *p = cur->bump_ptr;
        cur->bump_ptr += slot_sz;
        return p;
    }
    uint64_t fw = cur->cur_free_word;
    if (MLF_LIKELY(fw != 0u)) {
        unsigned bit = old_ctz64(fw);
        cur->cur_free_word = fw & (fw - 1u);
        return cur->word_base + ((size_t)bit << OLD_GRANULE_SHIFT);
    }
    void *p = old_cursor_pop_recycled_next_word(cur);
    if (!p) old_oom("recycled span exhausted");
    return p;
}

static inline void *old_alloc_from_cursor_cls(OldSpanKind kind, uint8_t cls) {
    OldPoolCursor *cur = &old_pools[kind][cls].active;
    char *p = cur->bump_ptr;
    /* Inequality avoids C11 §6.5.8 relational '<' UB when both pointers are NULL
     * (modes 0 and 2); in mode 1 bump_ptr starts at span_start and advances by
     * exact old_class_sizes[cls] steps until it lands directly on bump_end. */
    if (p != cur->bump_end) {
        cur->bump_ptr = p + old_class_sizes[cls];
        return p;
    }
    uint64_t fw = cur->cur_free_word;
    if (MLF_LIKELY(fw != 0u)) {
        unsigned bit = old_ctz64(fw);
        cur->cur_free_word = fw & (fw - 1u);
        return cur->word_base + ((size_t)bit << OLD_GRANULE_SHIFT);
    }
    return old_alloc_small_refill_uninit(kind, cls);
}

static inline void *old_alloc_small_uninit(OldSpanKind kind, size_t size, size_t *out_slot_size) {
    uint8_t cls = old_class_for_size(size);
    uint16_t slot_sz = old_class_sizes[cls];
    void *p = old_alloc_from_cursor_cls(kind, cls);

    old_bytes_since_gc += slot_sz;
    old_stats.total_alloc_bytes += slot_sz;
    if (old_bytes_since_gc >= old_next_gc_bytes) old_major_gc_pending = 1;
    if (out_slot_size) *out_slot_size = slot_sz;
    return p;
}

/* Fast 16/32/48/64-byte OLD_SPAN_OBJ class 0..3 allocators for Minor GC promotion:
 * skip size-class LUT and per-object watermark checks (caller batch-accounts
 * old_bytes_since_gc & old_stats.total_alloc_bytes before Minor GC exits). */
static inline void *old_promote_obj_cls_uninit(uint8_t cls) {
    return old_alloc_from_cursor_cls(OLD_SPAN_OBJ, cls);
}

static inline void *old_promote_obj16_uninit(void) {
    return old_alloc_from_cursor_cls(OLD_SPAN_OBJ, 0u);
}

static inline void *old_promote_obj32_uninit(void) {
    return old_alloc_from_cursor_cls(OLD_SPAN_OBJ, 1u);
}

static inline void *old_promote_obj48_uninit(void) {
    return old_alloc_from_cursor_cls(OLD_SPAN_OBJ, 2u);
}

static inline void *old_promote_obj64_uninit(void) {
    return old_alloc_from_cursor_cls(OLD_SPAN_OBJ, 3u);
}

/* ============================================================================
 * Large Object Allocation & Sorted Index (P0-2)
 * ============================================================================ */

static void *old_alloc_large(OldSpanKind kind, size_t payload_bytes, size_t aux_count, int zero_init) {
    size_t align_pad = old_os_page_size > OLD_LARGE_POOL_STEP ? old_os_page_size : OLD_LARGE_POOL_STEP;
    if (payload_bytes > SIZE_MAX - sizeof(OldLargeHeader) - align_pad)
        old_oom("allocation too large");
    size_t total = sizeof(OldLargeHeader) + payload_bytes;
    int poolable = (old_verify < 2 && old_max_heap_bytes == 0u &&
                    old_os_page_size <= OLD_LARGE_POOL_STEP &&
                    total <= OLD_LARGE_POOL_MAX_BYTES);
    size_t map_bytes = poolable ? old_align_up(total, OLD_LARGE_POOL_STEP)
                                : old_align_up(total, old_os_page_size);
    size_t pool_bin = poolable ? ((map_bytes / OLD_LARGE_POOL_STEP) - 1u) : OLD_LARGE_POOL_BINS;

    /* Watermark / max-heap check before large OS mapping (P0-5 safe) */
    int has_cached = (poolable && old_large_pool_len[pool_bin] > 0u);
    if (!old_in_gc && !old_in_nursery_gc &&
        ((!old_suppress_direct_gc &&
          (map_bytes >= old_next_gc_bytes ||
           old_bytes_since_gc >= old_next_gc_bytes - map_bytes ||
           old_external_due())) ||
         (!has_cached && old_would_exceed_max_heap(map_bytes)))) {
        if (old_hooks.pre_major_gc) old_hooks.pre_major_gc();
        old_collect_internal();
    }

    int from_pool = 0;
    OldLargeHeader *hdr = poolable ? (OldLargeHeader *)old_large_pool_pop(pool_bin) : NULL;
    if (hdr) {
        from_pool = 1;
    } else {
        if (old_would_exceed_max_heap(map_bytes)) {
            old_large_pool_drain_all();
            if (old_would_exceed_max_heap(map_bytes)) {
                old_oom("out of memory");
            }
        }
        hdr = (OldLargeHeader *)old_os_alloc_large_raw(map_bytes);
        if (!hdr) {
            old_large_pool_drain_all();
            hdr = (OldLargeHeader *)old_os_alloc_large_raw(map_bytes);
        }
        if (!hdr) {
            if (!old_in_gc && !old_in_nursery_gc) {
                if (old_hooks.pre_major_gc) old_hooks.pre_major_gc();
                old_collect_internal();
                old_large_pool_drain_all();
                if (old_would_exceed_max_heap(map_bytes)) {
                    old_oom("out of memory");
                }
                hdr = (OldLargeHeader *)old_os_alloc_large_raw(map_bytes);
            }
            if (!hdr) old_oom("out of memory");
        }
    }
    /* Fresh mmap/VirtualAlloc pages are already OS-zeroed; recycled pool blocks
     * MUST be explicitly zeroed whenever the caller requests zero_init. */
    if (from_pool && zero_init) {
        memset((char *)hdr + sizeof(OldLargeHeader), 0, payload_bytes);
    }

    hdr->prev = NULL;
    hdr->next = old_large_head;
    if (old_large_head) old_large_head->prev = hdr;
    old_large_head = hdr;
    ++old_large_count;
    old_large_index_dirty = 1;

    hdr->map_bytes = map_bytes;
    hdr->payload_bytes = payload_bytes;
    hdr->aux_count = aux_count;
    hdr->kind = (uint32_t)kind;
    hdr->mark = 0u;

    uintptr_t lo = (uintptr_t)hdr;
    uintptr_t hi = lo + map_bytes;
    old_bounds_extend(lo, hi);
    /* P0-2: Stamp ALL 2 MiB slots spanned by [lo, hi) with OLD_DIR_LARGE. */
    old_dir_set_range(lo, hi, OLD_DIR_LARGE, 0);

    old_bytes_since_gc += map_bytes;
    old_stats.total_alloc_bytes += map_bytes;
    if (!from_pool) old_stats.mapped_bytes += map_bytes;
    old_stats.meta_bytes += sizeof(OldLargeHeader);
    ++old_stats.large_allocs;
    if (old_stats.mapped_bytes > old_stats.peak_mapped_bytes)
        old_stats.peak_mapped_bytes = old_stats.mapped_bytes;
    if (old_bytes_since_gc >= old_next_gc_bytes) old_major_gc_pending = 1;

    return (char *)hdr + sizeof(OldLargeHeader);
}

static int old_large_cmp(const void *a, const void *b) {
    uintptr_t pa = (uintptr_t)(*(OldLargeHeader *const *)a);
    uintptr_t pb = (uintptr_t)(*(OldLargeHeader *const *)b);
    return (pa > pb) - (pa < pb);
}

static void old_large_rebuild_index(void) {
    if (!old_large_index_dirty) return;
    if (old_large_count > old_large_index_cap) {
        size_t ncap = old_large_count < 64u ? 64u : old_large_count * 2u;
        OldLargeHeader **ni = (OldLargeHeader **)old_sys_realloc(
            old_large_index, ncap * sizeof(OldLargeHeader *));
        if (!ni) old_oom("out of memory");
        old_large_index = ni;
        old_large_index_cap = ncap;
    }
    size_t n = 0;
    for (OldLargeHeader *h = old_large_head; h; h = h->next) {
        old_large_index[n++] = h;
    }
    if (n > 1u) qsort(old_large_index, n, sizeof(OldLargeHeader *), old_large_cmp);
    old_large_index_count = n;
    old_large_index_dirty = 0;
}

static OldLargeHeader *old_large_find_enclosing(uintptr_t addr) {
    size_t lo = 0, hi = old_large_index_count;
    while (lo < hi) {
        size_t mid = lo + ((hi - lo) >> 1);
        OldLargeHeader *h = old_large_index[mid];
        uintptr_t h_lo = (uintptr_t)h;
        if (addr < h_lo) {
            hi = mid;
        } else if (addr >= h_lo + sizeof(OldLargeHeader) + h->payload_bytes) {
            lo = mid + 1u;
        } else {
            return h;
        }
    }
    return NULL;
}

/* ============================================================================
 * Public Typed Allocators (P0-3, P0-7)
 * ============================================================================ */

static MLF_UNUSED_OK void *old_alloc_obj(size_t size) {
    if (size > OLD_MAX_SMALL_SIZE) return old_alloc_large(OLD_SPAN_OBJ, size, 0u, 1);
    size_t slot_sz = 0;
    void *p = old_alloc_small_uninit(OLD_SPAN_OBJ, size, &slot_sz);
    memset(p, 0, slot_sz); /* P0-3: mandatory full-slot zeroing */
    return p;
}

static inline void *old_promote_obj_uninit(size_t size) {
    /* P0-3: promotion caller immediately memcpy's valid object bytes. */
    if (MLF_UNLIKELY(size > OLD_MAX_SMALL_SIZE)) return old_alloc_large(OLD_SPAN_OBJ, size, 0u, 1);
    return old_alloc_small_uninit(OLD_SPAN_OBJ, size, NULL);
}

static MLF_UNUSED_OK void *old_alloc_env(size_t size) {
    if (size > OLD_MAX_SMALL_SIZE) return old_alloc_large(OLD_SPAN_ENV, size, 0u, 1);
    size_t slot_sz = 0;
    void *p = old_alloc_small_uninit(OLD_SPAN_ENV, size, &slot_sz);
    memset(p, 0, slot_sz);
    return p;
}

static inline void *old_promote_env_uninit(size_t size) {
    if (MLF_UNLIKELY(size > OLD_MAX_SMALL_SIZE)) return old_alloc_large(OLD_SPAN_ENV, size, 0u, 1);
    return old_alloc_small_uninit(OLD_SPAN_ENV, size, NULL);
}

static MLF_UNUSED_OK void *old_alloc_ptr_array(size_t count) {
    if (count == 0u) return (void *)old_empty_ptr_array_sentinel; /* P0-7 */
    if (count > (SIZE_MAX - sizeof(OldLargeHeader)) / sizeof(void *))
        old_oom("array too large");
    size_t payload = count * sizeof(void *);
    if (sizeof(OldAuxPrefix) + payload > OLD_MAX_SMALL_SIZE) {
        return old_alloc_large(OLD_SPAN_PTR_ARRAY, payload, count, 1);
    }
    size_t slot_sz = 0;
    OldAuxPrefix *pre = (OldAuxPrefix *)old_alloc_small_uninit(
        OLD_SPAN_PTR_ARRAY, sizeof(OldAuxPrefix) + payload, &slot_sz);
    memset(pre, 0, slot_sz);
    pre->aux = (uint64_t)count;
    return (char *)pre + sizeof(OldAuxPrefix);
}

static MLF_UNUSED_OK void *old_alloc_raw(size_t size) {
    if (size == 0u) return (void *)old_empty_raw_sentinel; /* P0-7 */
    if (size > OLD_MAX_SMALL_SIZE) return old_alloc_large(OLD_SPAN_RAW, size, 0u, 0);
    return old_alloc_small_uninit(OLD_SPAN_RAW, size, NULL);
}

/* Claim all bytes of a fresh, nonempty SPAN_RAW allocation before publication.
 * Small spans already recognize interior byte addresses throughout their slot.
 * For large objects also register the final page's slack as raw payload so
 * old_large_find_enclosing accepts every byte of the right-aligned string.
 * Neither allocation size nor the heap charge changes. */
static inline size_t old_claim_raw_capacity(void *base, size_t size) {
    if (size <= OLD_MAX_SMALL_SIZE) return old_class_sizes[old_class_for_size(size)];
    OldLargeHeader *hdr = (OldLargeHeader *)((char *)base - sizeof(OldLargeHeader));
    hdr->payload_bytes = hdr->map_bytes - sizeof(OldLargeHeader);
    return hdr->payload_bytes;
}

static MLF_UNUSED_OK void *old_alloc_completion(uint32_t ckind, size_t size) {
    if (sizeof(OldAuxPrefix) + size > OLD_MAX_SMALL_SIZE) {
        return old_alloc_large(OLD_SPAN_COMPLETION, size, (size_t)ckind, 1);
    }
    size_t slot_sz = 0;
    OldAuxPrefix *pre = (OldAuxPrefix *)old_alloc_small_uninit(
        OLD_SPAN_COMPLETION, sizeof(OldAuxPrefix) + size, &slot_sz);
    memset(pre, 0, slot_sz);
    pre->aux = (uint64_t)ckind;
    return (char *)pre + sizeof(OldAuxPrefix);
}

static MLF_UNUSED_OK void old_register_finalizer(void *obj) {
    if (old_fin_count == old_fin_cap) {
        size_t ncap = old_fin_cap ? old_fin_cap * 2u : 256u;
        void **nf = (void **)old_sys_realloc(old_fin_list, ncap * sizeof(void *));
        if (!nf) old_oom("out of memory");
        old_fin_list = nf;
        old_fin_cap = ncap;
    }
    old_fin_list[old_fin_count++] = obj;
}

/* ============================================================================
 * OPT-2: 8-Byte Packed Mark Stack & Precise Marking Primitives
 * ============================================================================ */

static MLF_NOINLINE void old_mark_push_grow(uintptr_t item) {
    size_t ncap = old_mark_cap ? old_mark_cap * 2u : 65536u;
    if (old_mark_hard_cap && ncap > old_mark_hard_cap) {
        if (old_mark_cap < old_mark_hard_cap) ncap = old_mark_hard_cap;
        else { old_mark_overflow = 1; ++old_stats.mark_overflows; return; }
    }
    uintptr_t *ns = (uintptr_t *)old_sys_realloc(old_mark_stack, ncap * sizeof(uintptr_t));
    if (!ns) {
        old_mark_overflow = 1;
        ++old_stats.mark_overflows;
        return;
    }
    old_mark_stack = ns;
    old_mark_cap = ncap;
    old_mark_stack[old_mark_top++] = item;
}

static inline void old_mark_push(uintptr_t item) {
    if (old_mark_top == old_mark_cap) {
        old_mark_push_grow(item);
        return;
    }
    old_mark_stack[old_mark_top++] = item;
}

static inline void old_mark_large_hdr(OldLargeHeader *hdr) {
    if (hdr->mark) return;
    hdr->mark = 1u;
    if (hdr->kind != OLD_SPAN_RAW) {
        uintptr_t payload = (uintptr_t)hdr + sizeof(OldLargeHeader);
        MLF_PREFETCH_R((const void *)payload);
        old_mark_push(payload | OLD_MARK_LARGE_BIT | (uintptr_t)hdr->kind);
    }
}

static MLF_NOINLINE void old_mark_large_payload(uintptr_t payload_ptr, int allow_interior_raw) {
    OldLargeHeader *hdr = old_large_find_enclosing(payload_ptr);
    if (!hdr) return;
    uintptr_t base = (uintptr_t)hdr + sizeof(OldLargeHeader);
    if (allow_interior_raw) {
        if (payload_ptr >= base && hdr->kind == OLD_SPAN_RAW) {
            hdr->mark = 1u;
        }
    } else if (payload_ptr == base) {
        old_mark_large_hdr(hdr);
    }
}

static inline size_t old_obj_slot_size(const void *ptr, int is_large) {
    uintptr_t addr = (uintptr_t)ptr;
    if (MLF_UNLIKELY(is_large)) {
        const OldLargeHeader *hdr = (const OldLargeHeader *)(addr - sizeof(OldLargeHeader));
        return hdr->payload_bytes;
    }
    const OldChunkHeader *ch = (const OldChunkHeader *)(addr & ~(uintptr_t)OLD_CHUNK_MASK);
    const OldSpanMeta *sp = &ch->spans[(addr & OLD_CHUNK_MASK) >> OLD_SPAN_SHIFT];
    return sp->slot_size;
}

/* Precise mark for known MlfObj* (stripped of Bit-3 tag) — OPT-2 zero raw->tag load on push!
 * Intentionally avoids chained __builtin_expect (MLF_LIKELY/MLF_UNLIKELY) here:
 * Apple Clang 21's SimplifyCFG+BFI saturates chained 2000:1 branch weights and
 * tricks HotColdSplitting into moving this hot body into cold/minsize outlined stubs. */
static inline void old_mark_obj_ptr(const void *raw_ptr) {
    uintptr_t raw = (uintptr_t)raw_ptr;
    if (!raw || (raw & 15u) != 0u) return;
    /* Precise object edges usually hit the directory. The directory already
     * rejects unmapped chunks and high bits. Reserve the bounds prefilter
     * for scans with many non-heap candidates, such as stack words. */
    uint8_t d = old_dir_get_slot_raw(raw);
    if (d == OLD_DIR_CHUNK) {
        size_t off = (size_t)(raw & OLD_CHUNK_MASK);
        if (off < OLD_CHUNK_HEADER_SIZE) return;
        OldChunkHeader *ch = (OldChunkHeader *)(raw & ~(uintptr_t)OLD_CHUNK_MASK);
        size_t g = off >> OLD_GRANULE_SHIFT;
        uint64_t mask = UINT64_C(1) << (g & 63u);
        uint64_t *word = &ch->mark_bits[g >> 6];
        if (*word & mask) return;
        *word |= mask;
        MLF_PREFETCH_R((const void *)raw);
        old_mark_push(raw | (uintptr_t)OLD_SPAN_OBJ);
    } else if (d == OLD_DIR_LARGE) {
        old_mark_large_payload(raw, 0);
    }
}

static MLF_NOINLINE MLF_COLD _Noreturn void old_verify_env_ptr_fail(const void *env_ptr) {
    fprintf(stderr, "MLF_GC_VERIFY FAIL: old_mark_env_ptr non-standalone/unaligned env %p\n", env_ptr);
    abort();
}

static inline void old_mark_env_ptr(const void *env_ptr) {
    uintptr_t raw = (uintptr_t)env_ptr;
    if (!raw || (raw & 7u) != 0u) return;
    if (MLF_UNLIKELY((raw & 15u) != 0u)) {
        if (MLF_UNLIKELY(old_verify >= 1)) old_verify_env_ptr_fail(env_ptr);
        return;
    }
    if (raw - old_min_addr >= old_addr_span) return;
    uint8_t d = old_dir_get_slot_raw(raw);
    if (d == OLD_DIR_CHUNK) {
        OldChunkHeader *ch = (OldChunkHeader *)(raw & ~(uintptr_t)OLD_CHUNK_MASK);
        size_t g = (size_t)((raw & OLD_CHUNK_MASK) >> OLD_GRANULE_SHIFT);
        uint64_t mask = UINT64_C(1) << (g & 63u);
        uint64_t *word = &ch->mark_bits[g >> 6];
        if (*word & mask) return;
        *word |= mask;
        MLF_PREFETCH_R((const void *)raw);
        old_mark_push(raw | (uintptr_t)OLD_SPAN_ENV);
    } else if (d == OLD_DIR_LARGE) {
        old_mark_large_payload(raw, 0);
    }
}

/* Closure env slot that may hold either SPAN_ENV (MlfEnv*), SPAN_OBJ (single capture),
 * or an immediate tagged value (small int / bool / nullary — bit 0..2 != 0). */
static inline void old_mark_env_or_obj_ptr(const void *ptr) {
    if (!ptr || (((uintptr_t)ptr & 7u) != 0u)) return;
    uintptr_t raw = (uintptr_t)ptr & ~(uintptr_t)8u;
    if (!raw || raw - old_min_addr >= old_addr_span) return;
    uint8_t d = old_dir_get_slot_raw(raw);
    if (d == OLD_DIR_CHUNK) {
        OldChunkHeader *ch = (OldChunkHeader *)(raw & ~(uintptr_t)OLD_CHUNK_MASK);
        size_t off = (size_t)(raw & OLD_CHUNK_MASK);
        if (off < OLD_CHUNK_HEADER_SIZE) return;
        const OldSpanMeta *sp = &ch->spans[off >> OLD_SPAN_SHIFT];
        size_t g = off >> OLD_GRANULE_SHIFT;
        uint64_t mask = UINT64_C(1) << (g & 63u);
        uint64_t *word = &ch->mark_bits[g >> 6];
        if (*word & mask) return;
        *word |= mask;
        MLF_PREFETCH_R((const void *)raw);
        old_mark_push(raw | (uintptr_t)sp->kind);
    } else if (d == OLD_DIR_LARGE) {
        old_mark_large_payload(raw, 0);
    }
}

static inline void old_mark_ptr_array_ptr(const void *cells) {
    uintptr_t p = (uintptr_t)cells;
    if (MLF_UNLIKELY(!p || (p & 15u) != 0u || p == (uintptr_t)old_empty_ptr_array_sentinel)) return;
    if (MLF_UNLIKELY(p - old_min_addr >= old_addr_span)) return;
    uint8_t d = old_dir_get_slot_raw(p);
    if (MLF_LIKELY(d == OLD_DIR_CHUNK)) {
        uintptr_t base = p - sizeof(OldAuxPrefix);
        OldChunkHeader *ch = (OldChunkHeader *)(base & ~(uintptr_t)OLD_CHUNK_MASK);
        size_t g = (size_t)((base & OLD_CHUNK_MASK) >> OLD_GRANULE_SHIFT);
        uint64_t mask = UINT64_C(1) << (g & 63u);
        if (ch->mark_bits[g >> 6] & mask) return;
        ch->mark_bits[g >> 6] |= mask;
        MLF_PREFETCH_R((const void *)base);
        old_mark_push(base | (uintptr_t)OLD_SPAN_PTR_ARRAY);
    } else if (d == OLD_DIR_LARGE) {
        old_mark_large_payload(p, 0);
    }
}

/* OPT-2: Zero-touch leaf marking for SPAN_RAW buffers (STRING.bytes/indices, BYTE/DOUBLE_ARRAY). */
static inline void old_mark_raw_leaf(const void *ptr) {
    uintptr_t p = (uintptr_t)ptr;
    if (!p || p == (uintptr_t)old_empty_raw_sentinel) return;
    if (MLF_UNLIKELY(p - old_min_addr >= old_addr_span)) return;
    uint8_t d = old_dir_get_slot_raw(p);
    if (MLF_LIKELY(d == OLD_DIR_CHUNK)) {
        OldChunkHeader *ch = (OldChunkHeader *)(p & ~(uintptr_t)OLD_CHUNK_MASK);
        size_t off = (size_t)(p & OLD_CHUNK_MASK);
        if (MLF_UNLIKELY(off < OLD_CHUNK_HEADER_SIZE)) return;
        size_t g = off >> OLD_GRANULE_SHIFT;
        uint64_t mask = UINT64_C(1) << (g & 63u);
        if (MLF_LIKELY((p & 15u) == 0u && (ch->alloc_bits[g >> 6] & mask))) {
            if (!(ch->mark_bits[g >> 6] & mask)) ch->mark_bits[g >> 6] |= mask;
        } else {
            const OldSpanMeta *sp = &ch->spans[off >> OLD_SPAN_SHIFT];
            if (sp->state != OLD_SPAN_FREE) {
                uintptr_t base = old_slot_base_in_span(ch, sp, p);
                size_t bg = (size_t)((base & OLD_CHUNK_MASK) >> OLD_GRANULE_SHIFT);
                uint64_t bmask = UINT64_C(1) << (bg & 63u);
                if ((ch->alloc_bits[bg >> 6] & bmask) && !(ch->mark_bits[bg >> 6] & bmask)) {
                    ch->mark_bits[bg >> 6] |= bmask;
                }
            }
        }
    } else if (d == OLD_DIR_LARGE) {
        old_mark_large_payload(p, 1);
    }
}

static inline void old_mark_completion_ptr(const void *ptr) {
    uintptr_t p = (uintptr_t)ptr;
    if (MLF_UNLIKELY(!p || (p & 15u) != 0u || p - old_min_addr >= old_addr_span)) return;
    uint8_t d = old_dir_get_slot_raw(p);
    if (MLF_LIKELY(d == OLD_DIR_CHUNK)) {
        uintptr_t base = p - sizeof(OldAuxPrefix);
        OldChunkHeader *ch = (OldChunkHeader *)(base & ~(uintptr_t)OLD_CHUNK_MASK);
        size_t g = (size_t)((base & OLD_CHUNK_MASK) >> OLD_GRANULE_SHIFT);
        uint64_t mask = UINT64_C(1) << (g & 63u);
        if (ch->mark_bits[g >> 6] & mask) return;
        ch->mark_bits[g >> 6] |= mask;
        MLF_PREFETCH_R((const void *)base);
        old_mark_push(base | (uintptr_t)OLD_SPAN_COMPLETION);
    } else if (d == OLD_DIR_LARGE) {
        old_mark_large_payload(p, 0);
    }
}

/* ============================================================================
 * P0-7: O(1) Conservative C Stack / Register Word Validator
 * ============================================================================ */

static void old_mark_conservative_word(uintptr_t w) {
    /* P0-7: Bounds check FIRST — do NOT pre-reject (w & 7) != 0 before checking SPAN_RAW! */
    if (MLF_LIKELY(w - old_min_addr >= old_addr_span)) return;
    uint8_t d = old_dir_get_slot_raw(w);
    if (d == OLD_DIR_NONE) return;

    if (d == OLD_DIR_CHUNK) {
        OldChunkHeader *ch = (OldChunkHeader *)(w & ~(uintptr_t)OLD_CHUNK_MASK);
        size_t off = (size_t)(w & OLD_CHUNK_MASK);
        if (off < OLD_CHUNK_HEADER_SIZE) return;
        const OldSpanMeta *sp = &ch->spans[off >> OLD_SPAN_SHIFT];
        if (sp->state == OLD_SPAN_FREE) return;

        uintptr_t slot_base = old_slot_base_in_span(ch, sp, w);
        size_t disp = (size_t)(w - slot_base);
        if (disp >= (size_t)sp->slot_size) return;

        /* Live-allocation proof: rejects dead/unallocated slots and payload forgery! */
        size_t g = (size_t)((slot_base & OLD_CHUNK_MASK) >> OLD_GRANULE_SHIFT);
        uint64_t mask = UINT64_C(1) << (g & 63u);
        if (!(ch->alloc_bits[g >> 6] & mask)) return;

        /* Kind-aware, LSR-safe displacement allowlist (P0-7) */
        switch (sp->kind) {
        case OLD_SPAN_RAW:
            /* Any byte displacement 0 <= disp < slot_size (unaligned char* cursors) */
            ch->mark_bits[g >> 6] |= mask;
            return;
        case OLD_SPAN_OBJ:
            if ((disp & 7u) != 0u) return;
            /* 16B: {0, 8}; 32B: {0, 8, 16, 24}; >=48B: any 8B-aligned disp < slot_size */
            break;
        case OLD_SPAN_ENV:
            if ((disp & 7u) != 0u) return;
            break;
        case OLD_SPAN_PTR_ARRAY:
        case OLD_SPAN_COMPLETION:
            if ((disp & 7u) != 0u || disp < sizeof(OldAuxPrefix)) return;
            break;
        default:
            return;
        }

        if (ch->mark_bits[g >> 6] & mask) return;
        ch->mark_bits[g >> 6] |= mask;
        MLF_PREFETCH_R((const void *)slot_base);
        old_mark_push(slot_base | (uintptr_t)sp->kind);
    } else if (d == OLD_DIR_LARGE) {
        OldLargeHeader *hdr = old_large_find_enclosing(w);
        if (!hdr) return;
        uintptr_t payload = (uintptr_t)hdr + sizeof(OldLargeHeader);
        if (w < payload) return;
        size_t disp = (size_t)(w - payload);
        if (disp >= hdr->payload_bytes) return;
        if (hdr->kind != OLD_SPAN_RAW && (disp & 7u) != 0u) return;
        old_mark_large_hdr(hdr);
    }
}

static MLF_NOINLINE MLF_NO_ASAN void old_scan_c_stack(uintptr_t stack_top, uintptr_t caller_rbp, uintptr_t caller_rbp_mask) {
    jmp_buf regs;
    memset(&regs, 0, sizeof regs);
    (void)setjmp(regs);
    MLF_KEEP_ALIVE(&regs);

    size_t rwords = sizeof(regs) / (sizeof(uintptr_t));
    for (size_t i = 0; i < rwords; ++i) {
        uintptr_t w = 0;
        memcpy(&w, (const char *)&regs + i * sizeof(uintptr_t), sizeof w);
        old_mark_conservative_word(w);
    }
    if (old_stack_bottom) {
        /* Scan from caller frame (stack_top) to old_stack_bottom so GC-internal
         * callees (old_flush_all_active_pools, old_scan_c_stack) never self-pin dead spans!
         * Validate stack_top against [old_stack_low, old_stack_bottom) so ASan fake-stack
         * addresses safely fall back to real C stack &regs. */
        uintptr_t sb = old_stack_bottom;
        uintptr_t sp = stack_top;
        if (!sp || (old_stack_low && (sp < old_stack_low || sp >= sb))) {
            sp = (uintptr_t)&regs;
        }
        uintptr_t lo = (sp < sb ? sp : sb) & ~(uintptr_t)(sizeof(uintptr_t) - 1u);
        uintptr_t hi = (sp < sb ? sb : sp) & ~(uintptr_t)(sizeof(uintptr_t) - 1u);
#ifdef MLF_OLDGEN_SCAN_STACK_FN
        if (MLF_OLDGEN_SCAN_STACK_FN(lo, hi, (uintptr_t)__builtin_frame_address(0))) {
            if (caller_rbp) old_mark_conservative_word(caller_rbp ^ caller_rbp_mask);
            return;
        }
#endif
        for (uintptr_t cur = lo; cur < hi; cur += sizeof(uintptr_t)) {
            uintptr_t w = 0;
            memcpy(&w, (const void *)cur, sizeof w);
            old_mark_conservative_word(w);
        }
    }
    if (caller_rbp) old_mark_conservative_word(caller_rbp ^ caller_rbp_mask);
}

/* ============================================================================
 * Mark Drain & Overflow Fallback (OPT-2 + P1-5)
 * ============================================================================ */

static MLF_NOINLINE void old_trace_other_item(uintptr_t item) {
    uint32_t kind = (uint32_t)(item & OLD_MARK_KIND_MASK);
    int is_large = (item & OLD_MARK_LARGE_BIT) != 0u;
    uintptr_t addr = item & OLD_MARK_PTR_MASK;

    switch (kind) {
    case OLD_SPAN_ENV:
#ifdef MLF_OLDGEN_TRACE_ENV_FN
        MLF_OLDGEN_TRACE_ENV_FN((void *)addr);
#else
        if (old_hooks.trace_env) old_hooks.trace_env((void *)addr);
#endif
        break;
    case OLD_SPAN_PTR_ARRAY: {
        void **cells;
        size_t count;
        if (is_large) {
            const OldLargeHeader *hdr = (const OldLargeHeader *)(addr - sizeof(OldLargeHeader));
            cells = (void **)addr;
            count = hdr->aux_count;
        } else {
            const OldAuxPrefix *pre = (const OldAuxPrefix *)addr;
            cells = (void **)(addr + sizeof(OldAuxPrefix));
            count = (size_t)pre->aux;
        }
#ifdef MLF_OLDGEN_TRACE_PTR_ARRAY_FN
        MLF_OLDGEN_TRACE_PTR_ARRAY_FN((void *)cells, count);
#else
        for (size_t i = 0; i < count; ++i) {
            void *v = cells[i];
            if (v && (((uintptr_t)v & 7u) == 0u)) {
                old_mark_obj_ptr((const void *)((uintptr_t)v & ~(uintptr_t)8u));
            }
        }
#endif
        break;
    }
    case OLD_SPAN_COMPLETION: {
        void *payload;
        uint32_t ckind;
        if (is_large) {
            const OldLargeHeader *hdr = (const OldLargeHeader *)(addr - sizeof(OldLargeHeader));
            payload = (void *)addr;
            ckind = (uint32_t)hdr->aux_count;
        } else {
            const OldAuxPrefix *pre = (const OldAuxPrefix *)addr;
            payload = (void *)(addr + sizeof(OldAuxPrefix));
            ckind = (uint32_t)pre->aux;
        }
#ifdef MLF_OLDGEN_TRACE_COMPLETION_FN
        MLF_OLDGEN_TRACE_COMPLETION_FN(payload, ckind);
#else
        if (old_hooks.trace_completion) old_hooks.trace_completion(payload, ckind);
#endif
        break;
    }
    default:
        break;
    }
}

/* Keep common object marking in the batched drain. Other span kinds
 * use the same dispatch as the overflow rescan. */
static inline void old_trace_item(uintptr_t item) {
    if ((item & OLD_MARK_KIND_MASK) != OLD_SPAN_OBJ) {
        old_trace_other_item(item);
        return;
    }
    int is_large = (item & OLD_MARK_LARGE_BIT) != 0u;
    uintptr_t addr = item & OLD_MARK_PTR_MASK;
#ifdef MLF_OLDGEN_TRACE_OBJ_FN
    MLF_OLDGEN_TRACE_OBJ_FN((void *)addr, 0u, is_large);
#else
    if (old_hooks.trace_obj) old_hooks.trace_obj((void *)addr, old_obj_slot_size((const void *)addr, is_large), is_large);
#endif
}

static MLF_HOT void old_drain_mark_stack(void) {
    while (old_mark_top > 0u) {
        if (old_mark_top < 8u) {
            old_trace_item(old_mark_stack[--old_mark_top]);
            continue;
        }
        /* Trace a short batch of already marked objects. Newly found children
           may grow and relocate the work stack while this batch is scanned. */
        uintptr_t batch[8];
        for (unsigned i = 0; i < 8u; ++i) {
            batch[i] = old_mark_stack[--old_mark_top];
            MLF_PREFETCH_R((const void *)(batch[i] & OLD_MARK_PTR_MASK));
        }
        for (unsigned i = 0; i < 8u; ++i) old_trace_item(batch[i]);
    }
}

static void old_rescan_all_marked(void) {
    for (OldChunkHeader *ch = old_chunks_head; ch; ch = ch->next) {
        for (uint32_t s = OLD_HEADER_SPANS; s < OLD_SPANS_PER_CHUNK; ++s) {
            const OldSpanMeta *sp = &ch->spans[s];
            if (sp->state == OLD_SPAN_FREE || sp->kind == OLD_SPAN_RAW) continue;
            size_t base_w = (size_t)s * OLD_SPAN_BITMAP_WORDS;
            char *sstart = old_span_start(ch, s);
            for (size_t w = 0; w < OLD_SPAN_BITMAP_WORDS; ++w) {
                uint64_t live = ch->alloc_bits[base_w + w] & ch->mark_bits[base_w + w];
                while (live) {
                    unsigned bit = old_ctz64(live);
                    live &= live - 1u;
                    uintptr_t slot = (uintptr_t)sstart + (((w << 6) + bit) << OLD_GRANULE_SHIFT);
                    old_trace_item(slot | (uintptr_t)sp->kind);
                    if (old_mark_top > 0u) old_drain_mark_stack();
                }
            }
        }
    }
    for (OldLargeHeader *h = old_large_head; h; h = h->next) {
        if (h->mark && h->kind != OLD_SPAN_RAW) {
            uintptr_t payload = (uintptr_t)h + sizeof(OldLargeHeader);
            old_trace_item(payload | OLD_MARK_LARGE_BIT | (uintptr_t)h->kind);
            if (old_mark_top > 0u) old_drain_mark_stack();
        }
    }
}

/* ============================================================================
 * Queries for Weak-Prune (P0-1) & VERIFY=1 (P0-5 L1769)
 * ============================================================================ */

static MLF_UNUSED_OK int old_owner_is_marked(const void *owner) {
    if (!owner) return 1;
    uintptr_t addr = (uintptr_t)owner;
    if (addr - old_min_addr >= old_addr_span) return 1; /* non-Old-Gen */
    uint8_t d = old_dir_lookup(addr);
    if (d == OLD_DIR_NONE) return 1;
    if (d == OLD_DIR_CHUNK) {
        const OldChunkHeader *ch = (const OldChunkHeader *)(addr & ~(uintptr_t)OLD_CHUNK_MASK);
        size_t off = (size_t)(addr & OLD_CHUNK_MASK);
        if (off < OLD_CHUNK_HEADER_SIZE) return 0;
        const OldSpanMeta *sp = &ch->spans[off >> OLD_SPAN_SHIFT];
        if (sp->state == OLD_SPAN_FREE) return 0;
        uintptr_t base = old_slot_base_in_span(ch, sp, addr);
        size_t g = (size_t)((base & OLD_CHUNK_MASK) >> OLD_GRANULE_SHIFT);
        return (int)((ch->mark_bits[g >> 6] >> (g & 63u)) & 1u);
    }
    old_large_rebuild_index();
    const OldLargeHeader *hdr = old_large_find_enclosing(addr);
    return hdr ? (int)hdr->mark : 0;
}

static MLF_UNUSED_OK int old_is_live_obj_ptr(const void *raw_ptr) {
    if (!raw_ptr) return 0;
    uintptr_t addr = (uintptr_t)raw_ptr;
    if (addr - old_min_addr >= old_addr_span) return 0;
    uint8_t d = old_dir_lookup(addr);
    if (d == OLD_DIR_CHUNK) {
        const OldChunkHeader *ch = (const OldChunkHeader *)(addr & ~(uintptr_t)OLD_CHUNK_MASK);
        size_t off = (size_t)(addr & OLD_CHUNK_MASK);
        if (off < OLD_CHUNK_HEADER_SIZE) return 0;
        const OldSpanMeta *sp = &ch->spans[off >> OLD_SPAN_SHIFT];
        if (sp->state == OLD_SPAN_FREE || sp->kind != OLD_SPAN_OBJ) return 0;
        char *sstart = old_span_start(ch, sp->span_idx);
        size_t span_off = (size_t)((uintptr_t)raw_ptr - (uintptr_t)sstart);
        size_t usable_bytes = (size_t)sp->capacity * (size_t)sp->slot_size;
        if (span_off >= usable_bytes || (span_off % sp->slot_size) != 0u) return 0;
        size_t g_in_span = span_off >> OLD_GRANULE_SHIFT;
        size_t w = g_in_span >> 6;
        uint64_t bit = UINT64_C(1) << (g_in_span & 63u);
        size_t base_w = (size_t)sp->span_idx * OLD_SPAN_BITMAP_WORDS;
        if (sp->state == OLD_SPAN_ACTIVE) {
            /* Check active cursor cleanly without mutating state */
            const OldPoolCursor *cur = &old_pools[OLD_SPAN_OBJ][sp->size_class].active;
            if (cur->span == sp && cur->mode == 1u) {
                return (const char *)raw_ptr < cur->bump_ptr;
            }
            if (cur->span == sp && cur->mode == 2u) {
                /* Active recycled span: valid start with alloc_bits set and free_bits clear. */
                uint64_t fw = (w == (size_t)cur->word_idx) ? cur->cur_free_word : cur->free_bits[w];
                return (int)(((ch->alloc_bits[base_w + w] & bit) != 0u) && ((fw & bit) == 0u));
            }
        }
        return (int)((ch->alloc_bits[base_w + w] & bit) != 0u);
    }
    if (d == OLD_DIR_LARGE) {
        old_large_rebuild_index();
        const OldLargeHeader *hdr = old_large_find_enclosing(addr);
        return hdr && hdr->kind == OLD_SPAN_OBJ &&
               addr == (uintptr_t)hdr + sizeof(OldLargeHeader);
    }
    return 0;
}

/* ============================================================================
 * Sweep, Finalization, OS Page Return & GC_PRINT_STATS=1 (P0-1, P0-2, P0-6, OPT-3)
 * ============================================================================ */

static void old_print_stats_stanza(uint64_t gc_id, size_t alloc_bytes, size_t freed_bytes,
                                   uint64_t mark_ns_tot, uint64_t full_ns_tot) {
    unsigned long mark_ms = (unsigned long)(mark_ns_tot / UINT64_C(1000000));
    unsigned long mark_ns = (unsigned long)(mark_ns_tot % UINT64_C(1000000));
    unsigned long full_ms = (unsigned long)(full_ns_tot / UINT64_C(1000000));
    unsigned long full_ns = (unsigned long)(full_ns_tot % UINT64_C(1000000));
    size_t heap_kib = (size_t)(old_stats.mapped_bytes / 1024u);
    size_t unmap_kib = (size_t)(old_stats.unmapped_bytes / 1024u);
    size_t meta_kib = (size_t)(old_stats.meta_bytes / 1024u);
    fprintf(stderr,
            "--> Marking for collection #%" PRIu64 " after %zu allocated bytes\n"
            "GC #%" PRIu64 " freed %zu bytes, heap %zu KiB (+ %zu KiB unmapped + %zu KiB internal)\n"
            "World-stopped marking took %lu ms %lu ns\n"
            "Complete collection took %lu ms %lu ns\n",
            gc_id, alloc_bytes,
            gc_id, freed_bytes, heap_kib, unmap_kib, meta_kib,
            mark_ms, mark_ns, full_ms, full_ns);
}

static void old_print_stats_atexit(void) {
    /* P0-6: Ensure tiny crates with 0 Major GCs still emit 1 valid stanza for native.py. */
    if (old_print_stats && old_stats.major_gcs == 0u) {
        old_stats.major_gcs = 1u;
        old_print_stats_stanza(1u, old_bytes_since_gc, 0u, 0u, 0u);
    }
}

static size_t old_growth_after_sweep(size_t live_bytes, size_t mapped_bytes, size_t div) {
    size_t thresh = live_bytes / div;
    /* Cold-start floor matches BDWGC's initial heap/3 (~170 MiB at 512 MiB default)
     * so early crate phases avoid redundant small Major GCs while still shrinking
     * proportionally when GC_INITIAL_HEAP_SIZE / GC_FREE_SPACE_DIVISOR / GC_MAXIMUM_HEAP_SIZE are set. */
    size_t min_thresh = 4u * 1024u * 1024u;
    if (old_initial_heap_bytes > 0u) {
        size_t init_floor = old_initial_heap_bytes / (3u * div);
        if (init_floor > min_thresh) min_thresh = init_floor;
        if (old_initial_heap_bytes / 2u < min_thresh) {
            min_thresh = old_initial_heap_bytes / 2u;
        }
        if (min_thresh < 256u * 1024u) min_thresh = 256u * 1024u;
    }
    if (div > 4u) {
        /* Honor aggressive GC_FREE_SPACE_DIVISOR (e.g. ordinary_tail_gc.c divisor=64) */
        size_t div_floor = (4u * 1024u * 1024u) / div;
        if (div_floor < 64u * 1024u) div_floor = 64u * 1024u;
        if (div_floor < min_thresh) min_thresh = div_floor;
    }
    if (thresh < min_thresh) thresh = min_thresh;
    /* After a high-mortality collection the live set can be much
     * smaller than the mapped heap. Allow another allocation wave to
     * reuse that space before tracing the survivors again. Mapped slack
     * is only an estimate (fragmentation and cached spans count), so cap
     * the allowance at the startup budget and honor aggressive divisors. */
    if (div <= 4u && mapped_bytes > live_bytes) {
        size_t reusable = (size_t)(mapped_bytes - live_bytes);
        if (reusable > old_initial_heap_bytes) reusable = old_initial_heap_bytes;
        if (reusable / div > thresh) thresh = reusable / div;
    }
    if (old_gc_cap_bytes && thresh > old_gc_cap_bytes) thresh = old_gc_cap_bytes;
    if (old_max_heap_bytes && thresh > old_max_heap_bytes / 2u && old_max_heap_bytes >= 512u * 1024u) {
        thresh = old_max_heap_bytes / 2u;
    }
    return thresh;
}

static MLF_NOINLINE void old_collect_internal(void) {
    if (old_in_gc || old_in_nursery_gc) return;
    old_in_gc = 1;
    old_major_gc_pending = 0;

    uint64_t t_start = old_now_ns();
    size_t alloc_before = old_bytes_since_gc;
    size_t prev_live_bytes = (size_t)old_stats.live_bytes;

    /* 1. Flush all active Per-Span cursors so alloc_bits is 100% exact (OPT-1, P0-8). */
    old_flush_all_active_pools();
    old_large_rebuild_index();

    /* 2. Root marking: conservative C stack + exact runtime/nursery roots. */
    old_mark_top = 0u;
    old_mark_overflow = 0;
    uintptr_t caller_rbp = 0u;
    uintptr_t caller_rbp_mask = 0u;
#if defined(MLF_OLDGEN_TEST_HOOKS)
    if (MLF_UNLIKELY(old_test_rbp_override)) {
        caller_rbp = old_test_rbp_masked;
        caller_rbp_mask = old_test_rbp_mask;
    } else
#endif
    {
        MLF_CAPTURE_X86_64_RBP(caller_rbp);
    }
    old_scan_c_stack((uintptr_t)&t_start, caller_rbp, caller_rbp_mask);
    if (old_hooks.trace_roots) old_hooks.trace_roots();
    old_drain_mark_stack();

    /* 3. Overflow convergence loop (P1-5: reset flag at start of each pass). */
    while (old_mark_overflow) {
        old_mark_overflow = 0;
        old_rescan_all_marked();
    }

    uint64_t t_mark_end = old_now_ns();

    /* 4. P0-1: Weak-prune all 4 Nursery remset* vectors BEFORE sweep/poison/PROT_NONE/munmap! */
    if (old_hooks.weak_prune_remsets) old_hooks.weak_prune_remsets();

    /* 5. Finalize unmarked BIG_INTEGER / INT_TABLE / SMALL_INT_TABLE via side-list (P1-1). */
    if (old_fin_count > 0u) {
        size_t keep = 0u;
        for (size_t i = 0; i < old_fin_count; ++i) {
            void *obj = old_fin_list[i];
            if (old_owner_is_marked(obj)) {
                old_fin_list[keep++] = obj;
            } else if (old_hooks.finalize_obj) {
                old_hooks.finalize_obj(obj);
            }
        }
        old_fin_count = keep;
    }

    /* 6. Clear size-class Span lists (rebuilt cleanly by Most-Full-First sweep below). */
    for (size_t k = 0; k < OLD_SPAN_KIND_COUNT; ++k) {
        for (size_t c = 0; c < OLD_NUM_CLASSES; ++c) {
            old_pools[k][c].partial_high = NULL;
            old_pools[k][c].partial_low = NULL;
            old_pools[k][c].full_list = NULL;
        }
    }

    /* 7. Sweep 2 MiB Chunks (OPT-3: zero dead_bits, single-pass popcnt64, Most-Full-First,
     * inline mark_bits clear, and exact free/partial reusable-capacity accounting). */
    size_t live_bytes = 0u;
    size_t freed_bytes = 0u;
    size_t partial_free_bytes = 0u;
    size_t non_empty_chunks = 0u;
    for (OldChunkHeader *ch = old_chunks_head; ch; ch = ch->next) {
        int had_active = 0;
        for (uint32_t s = OLD_HEADER_SPANS; s < OLD_SPANS_PER_CHUNK; ++s) {
            OldSpanMeta *sp = &ch->spans[s];
            size_t base_w = (size_t)s * OLD_SPAN_BITMAP_WORDS;

            if (sp->state == OLD_SPAN_FREE) {
                if (sp->idle_cycles < 254u) ++sp->idle_cycles;
                continue;
            }
            had_active = 1;

            size_t live = 0u;
            size_t alloc_cnt = 0u;
            uint64_t diff_or = 0u;
            for (size_t w = 0; w < OLD_SPAN_BITMAP_WORDS; ++w) {
                uint64_t mw = ch->mark_bits[base_w + w];
                uint64_t aw = ch->alloc_bits[base_w + w];
                if (MLF_UNLIKELY(old_verify >= 1 && (mw & ~aw) != 0u)) {
                    fprintf(stderr, "Runtime: oldgen verify failed: mark_bits outside alloc_bits (span=%u w=%zu)\n",
                            s, w);
                    abort();
                }
                live += old_popcnt64(mw);
                alloc_cnt += old_popcnt64(aw);
                diff_or |= (aw ^ mw);
            }
            size_t dead_slots = (alloc_cnt >= live) ? (alloc_cnt - live) : 0u;
            if (dead_slots > 0u) {
                freed_bytes += dead_slots * (size_t)sp->slot_size;
            }

            sp->prev = NULL;
            sp->next = NULL;
            sp->list_bucket = OLD_BUCKET_NONE;

            if (live == 0u) {
                /* Entire 16 KiB Span is dead: reclaim immediately! (mark_bits already all 0) */
                memset(&ch->alloc_bits[base_w], 0, OLD_SPAN_BITMAP_WORDS * sizeof(uint64_t));
                if (old_verify >= 1) {
                    memset(old_span_start(ch, s), 0xDD, OLD_SPAN_SIZE);
                }
                if (old_verify >= 2) {
                    old_span_protect_none(ch, sp);
                }
                sp->state = OLD_SPAN_FREE;
                sp->live_count = 0u;
                sp->idle_cycles = 1u;
                ch->free_span_mask[s >> 6] |= (UINT64_C(1) << (s & 63u));
                ++ch->free_span_count;
            } else {
                live_bytes += live * (size_t)sp->slot_size;
                sp->live_count = (uint16_t)live;
                sp->idle_cycles = 0u;
                if (diff_or == 0u) {
                    /* 100% live span: alloc_bits already matches mark_bits; only clear mark_bits. */
                    memset(&ch->mark_bits[base_w], 0, OLD_SPAN_BITMAP_WORDS * sizeof(uint64_t));
                } else {
                    if (old_verify >= 1 && dead_slots > 0u) {
                        /* Deterministic 0xDD poisoning of swept dead slots under VERIFY>=1. */
                        char *sstart = old_span_start(ch, s);
                        for (size_t w = 0; w < OLD_SPAN_BITMAP_WORDS; ++w) {
                            uint64_t dead_w = ch->alloc_bits[base_w + w] & ~ch->mark_bits[base_w + w];
                            while (dead_w) {
                                unsigned bit = old_ctz64(dead_w);
                                dead_w &= dead_w - 1u;
                                void *slot = sstart + (((w << 6) + bit) << OLD_GRANULE_SHIFT);
                                memset(slot, 0xDD, sp->slot_size);
                            }
                        }
                    }
                    /* Copy mark_bits -> alloc_bits and zero mark_bits while hot in L1! */
                    for (size_t w = 0; w < OLD_SPAN_BITMAP_WORDS; ++w) {
                        ch->alloc_bits[base_w + w] = ch->mark_bits[base_w + w];
                        ch->mark_bits[base_w + w] = 0u;
                    }
                }

                OldSizePool *pool = &old_pools[sp->kind][sp->size_class];
                if (live == (size_t)sp->capacity) {
                    sp->state = OLD_SPAN_FULL;
                    old_pool_push_span(pool, sp, OLD_BUCKET_FULL);
                } else {
                    partial_free_bytes += ((size_t)sp->capacity - live) * (size_t)sp->slot_size;
                    sp->state = OLD_SPAN_PARTIAL;
                    uint8_t bkt = (live * 2u >= (size_t)sp->capacity)
                        ? OLD_BUCKET_PARTIAL_HIGH : OLD_BUCKET_PARTIAL_LOW;
                    old_pool_push_span(pool, sp, bkt);
                }
            }
        }
        (void)had_active;
        if (ch->free_span_count < OLD_USABLE_SPANS) ++non_empty_chunks;
    }

    /* Adaptive empty-chunk cache: 8 chunks (16 MiB) baseline, scaling up to
     * 24 chunks (48 MiB) on large heaps so inter-GC waves avoid page-fault
     * thrash while returning excess empty chunks promptly to the OS. */
    size_t max_cached = OLD_MAX_CACHED_EMPTY_CHUNKS;
    if (non_empty_chunks / 6u > max_cached) {
        max_cached = non_empty_chunks / 6u;
        if (max_cached > 24u) max_cached = 24u;
    }
    if (old_max_heap_bytes > 0u) {
        size_t cap_chunks = old_max_heap_bytes / (4u * OLD_CHUNK_SIZE);
        if (max_cached > cap_chunks) max_cached = cap_chunks;
    }

    size_t retained_free_spans = 0u;
    OldChunkHeader *ch = old_chunks_head;
    while (ch) {
        OldChunkHeader *next_ch = ch->next;
        if (ch->free_span_count == OLD_USABLE_SPANS) {
            if (!ch->is_cached_empty && old_cached_empty_chunks < max_cached) {
                ch->is_cached_empty = 1u;
                ++old_cached_empty_chunks;
                retained_free_spans += ch->free_span_count;
            } else if (!ch->is_cached_empty || old_cached_empty_chunks > max_cached) {
                /* Unlink and munmap/VirtualFree back to OS! */
                if (old_free_chunk_hint == ch) old_free_chunk_hint = NULL;
                if (ch->is_cached_empty && old_cached_empty_chunks > 0u) --old_cached_empty_chunks;
                if (ch->prev) ch->prev->next = ch->next;
                else old_chunks_head = ch->next;
                if (ch->next) ch->next->prev = ch->prev;
                --old_chunk_count;
                old_dir_set_slot((uintptr_t)ch, OLD_DIR_NONE);
                old_stats.mapped_bytes -= OLD_CHUNK_SIZE;
                old_stats.meta_bytes -= OLD_CHUNK_HEADER_SIZE;
                old_stats.unmapped_bytes += OLD_CHUNK_SIZE;
                old_os_free_chunk(ch);
            } else {
                retained_free_spans += ch->free_span_count;
                if (old_verify < 2) {
                    /* Cached empty chunk idle >= 2 cycles: advise usable payload ONCE per idle epoch. */
                    int all_idle = 1;
                    for (uint32_t s = OLD_HEADER_SPANS; s < OLD_SPANS_PER_CHUNK; ++s) {
                        if (ch->spans[s].idle_cycles < 2u || ch->spans[s].idle_cycles >= 255u ||
                            ch->spans[s].protected_none) {
                            all_idle = 0;
                            break;
                        }
                    }
                    if (all_idle) {
                        old_os_advise_unused(old_span_start(ch, OLD_HEADER_SPANS),
                                             (size_t)OLD_USABLE_SPANS * OLD_SPAN_SIZE);
                        for (uint32_t s = OLD_HEADER_SPANS; s < OLD_SPANS_PER_CHUNK; ++s) {
                            ch->spans[s].idle_cycles = 255u; /* advised once for this idle epoch */
                        }
                    }
                }
            }
        } else {
            retained_free_spans += ch->free_span_count;
            if (old_verify < 2 && ch->free_span_count >= 64u) {
                /* OPT-3: Contiguous runs of >= 64 (1 MiB) spans idle for >= 2 cycles (advise once). */
                uint32_t run_start = 0u, run_len = 0u;
                for (uint32_t s = OLD_HEADER_SPANS; s <= OLD_SPANS_PER_CHUNK; ++s) {
                    int qualifies = (s < OLD_SPANS_PER_CHUNK) &&
                                    (ch->spans[s].state == OLD_SPAN_FREE) &&
                                    (ch->spans[s].idle_cycles >= 2u) &&
                                    (ch->spans[s].idle_cycles < 255u) &&
                                    (!ch->spans[s].protected_none);
                    if (qualifies) {
                        if (run_len == 0u) run_start = s;
                        ++run_len;
                    } else {
                        if (run_len >= 64u) {
                            old_os_advise_unused(old_span_start(ch, run_start),
                                                 (size_t)run_len * OLD_SPAN_SIZE);
                            for (uint32_t r = run_start; r < run_start + run_len; ++r) {
                                ch->spans[r].idle_cycles = 255u; /* advise once per idle epoch */
                            }
                        }
                        run_len = 0u;
                    }
                }
            }
        }
        ch = next_ch;
    }

    /* 8. Sweep Large Objects (P0-2: clear freed slots, then re-stamp ALL surviving large objs!).
     * Age existing reuse-pool entries first (GC+1: MADV_FREE; GC+2: munmap) before caching
     * newly freed <=256 KiB mappings at idle_cycles=0. */
    size_t large_pool_budget = old_large_pool_budget();
    old_large_pool_age_and_evict(large_pool_budget);
    int any_large_freed = 0;
    OldLargeHeader *lh = old_large_head;
    while (lh) {
        OldLargeHeader *next_lh = lh->next;
        if (lh->mark) {
            lh->mark = 0u;
            live_bytes += lh->map_bytes;
        } else {
            if (lh->prev) lh->prev->next = lh->next;
            else old_large_head = lh->next;
            if (lh->next) lh->next->prev = lh->prev;
            --old_large_count;
            any_large_freed = 1;
            uintptr_t lo = (uintptr_t)lh;
            uintptr_t hi = lo + lh->map_bytes;
            old_dir_set_range(lo, hi, OLD_DIR_NONE, 1);
            freed_bytes += lh->map_bytes;
            old_stats.meta_bytes -= sizeof(OldLargeHeader);
            ++old_stats.large_freed;
            if (!old_large_pool_try_push(lh, lh->map_bytes, large_pool_budget)) {
                old_stats.mapped_bytes -= lh->map_bytes;
                old_stats.unmapped_bytes += lh->map_bytes;
                old_os_free_large_raw(lh, lh->map_bytes);
            }
        }
        lh = next_lh;
    }
    if (any_large_freed) {
        /* P0-2: Re-stamp ALL surviving Large Objects so shared 2 MiB slots are never lost! */
        for (OldLargeHeader *s = old_large_head; s; s = s->next) {
            uintptr_t lo = (uintptr_t)s;
            old_dir_set_range(lo, lo + s->map_bytes, OLD_DIR_LARGE, 0);
        }
        old_large_index_dirty = 1;
    }

    /* 9. Update stats & adaptive watermark. */
    uint64_t t_end = old_now_ns();
    uint64_t mark_ns = t_mark_end - t_start;
    uint64_t full_ns = t_end - t_start;
    ++old_stats.major_gcs;
    old_stats.live_bytes = live_bytes;
    old_stats.total_freed_bytes += freed_bytes;
    if (live_bytes > old_stats.peak_live_bytes) old_stats.peak_live_bytes = live_bytes;
    old_stats.total_mark_ms += (double)mark_ns / 1e6;
    old_stats.total_sweep_ms += (double)(t_end - t_mark_end) / 1e6;
    old_stats.total_major_ms += (double)full_ns / 1e6;

    old_bytes_since_gc = 0u;
    size_t div = old_free_space_divisor ? old_free_space_divisor : 1u;
    /* Account only actual reusable payload capacity (free 16 KiB spans plus
     * class-fragmentation-discounted partial span slack), excluding 64 KiB
     * chunk headers and unmapped chunks so mapped slack cannot overshoot RSS. */
    size_t reusable_bytes = retained_free_spans * (size_t)OLD_SPAN_SIZE + (partial_free_bytes * 3u) / 4u;
    size_t effective_mapped = (reusable_bytes > SIZE_MAX - live_bytes)
        ? SIZE_MAX : (live_bytes + reusable_bytes);
    old_next_gc_bytes = old_growth_after_sweep(live_bytes, effective_mapped, div);
    old_update_external_watermark(div);

    if (old_print_stats) {
        (void)prev_live_bytes;
        old_print_stats_stanza(old_stats.major_gcs, alloc_before, freed_bytes, mark_ns, full_ns);
    }

    old_in_gc = 0;

    if (old_verify >= 1 && old_hooks.verify_after_sweep) {
        old_hooks.verify_after_sweep();
    }
}

/* ============================================================================
 * Initialization & Public Control API
 * ============================================================================ */

static size_t old_parse_size_env(const char *val) {
    if (!val || !val[0]) return 0u;
    char *end = NULL;
    unsigned long long n = strtoull(val, &end, 10);
    if (end == val) return 0u;
    if (end && (*end == 'k' || *end == 'K')) n *= 1024ULL;
    else if (end && (*end == 'm' || *end == 'M')) n *= 1024ULL * 1024ULL;
    else if (end && (*end == 'g' || *end == 'G')) n *= 1024ULL * 1024ULL * 1024ULL;
    return (size_t)n;
}

static MLF_UNUSED_OK void old_init(const OldGenHooks *hooks, uintptr_t stack_bottom_override, int verify_level) {
    if (old_initialized) {
        if (hooks) old_hooks = *hooks;
        if (stack_bottom_override) old_stack_bottom = stack_bottom_override;
        old_verify = verify_level;
        return;
    }
    old_initialized = 1;
    if (hooks) old_hooks = *hooks;
    old_verify = verify_level;

#if defined(_WIN32)
    SYSTEM_INFO si;
    GetSystemInfo(&si);
    old_os_page_size = (si.dwPageSize >= 4096u) ? (size_t)si.dwPageSize : 4096u;
#else
    long ps = sysconf(_SC_PAGESIZE);
    old_os_page_size = (ps >= 4096) ? (size_t)ps : 4096u;
#endif

    /* Precompute size-class LUT, capacities, reciprocals, and valid granule masks. */
    for (uint8_t c = 0; c < OLD_NUM_CLASSES; ++c) {
        uint16_t sz = old_class_sizes[c];
        uint16_t cap = (uint16_t)(OLD_SPAN_SIZE / sz);
        old_class_cap[c] = cap;
        old_class_inv[c] = (uint32_t)(((UINT64_C(1) << 32) + sz - 1u) / sz);
        memset(old_class_valid_mask[c], 0, sizeof(old_class_valid_mask[c]));
        for (uint16_t i = 0; i < cap; ++i) {
            size_t g = ((size_t)i * (size_t)sz) >> OLD_GRANULE_SHIFT;
            old_class_valid_mask[c][g >> 6] |= (UINT64_C(1) << (g & 63u));
        }
    }
    old_size_to_class_lut[0] = 0u;
    for (size_t g = 1u; g <= 128u; ++g) {
        size_t bytes = g << OLD_GRANULE_SHIFT;
        uint8_t chosen = 27u;
        for (uint8_t c = 0; c < 28u; ++c) {
            if (old_class_sizes[c] >= bytes) { chosen = c; break; }
        }
        old_size_to_class_lut[g] = chosen;
    }

    old_detect_stack_bounds(&old_stack_low, &old_stack_bottom);
    if (stack_bottom_override) {
        old_stack_bottom = stack_bottom_override;
        if (old_stack_low >= old_stack_bottom) old_stack_low = 0u;
    }

    /* Environment controls matching existing MLF / BDWGC contracts */
    const char *div_env = getenv("GC_FREE_SPACE_DIVISOR");
    if (div_env && div_env[0]) {
        long d = strtol(div_env, NULL, 10);
        if (d >= 1 && d <= 1024) old_free_space_divisor = (size_t)d;
    }
    const char *init_env = getenv("GC_INITIAL_HEAP_SIZE");
    if (init_env && init_env[0]) {
        size_t v = old_parse_size_env(init_env);
        if (v > 0u) old_initial_heap_bytes = v;
    }
    const char *max_env = getenv("GC_MAXIMUM_HEAP_SIZE");
    if (max_env && max_env[0]) {
        size_t v = old_parse_size_env(max_env);
        if (v > 0u) old_max_heap_bytes = v;
    }
    const char *cap_env = getenv("MLF_OLD_GC_CAP_MB");
    if (cap_env && cap_env[0]) {
        long parsed = strtol(cap_env, NULL, 10);
        if (parsed == 0) old_gc_cap_bytes = 0u;
        else if (parsed >= 1 && parsed <= 2048) old_gc_cap_bytes = (size_t)parsed * 1024u * 1024u;
    }
    const char *pstats = getenv("GC_PRINT_STATS");
    if (pstats && pstats[0] && pstats[0] != '0') {
        old_print_stats = 1;
        if (!old_stats_atexit_registered) {
            old_stats_atexit_registered = 1;
            atexit(old_print_stats_atexit);
        }
    }

    /* Initial cold threshold: honor GC_INITIAL_HEAP_SIZE & GC_FREE_SPACE_DIVISOR */
    size_t cold = old_initial_heap_bytes / old_free_space_divisor;
    if (old_gc_cap_bytes && cold > old_gc_cap_bytes) cold = old_gc_cap_bytes;
    if (old_max_heap_bytes && cold > old_max_heap_bytes / 2u && old_max_heap_bytes >= 512u * 1024u)
        cold = old_max_heap_bytes / 2u;
    if (cold < 256u * 1024u) cold = 256u * 1024u;
    old_next_gc_bytes = cold;

    size_t ext_floor = old_external_floor_bytes;
    if (old_initial_heap_bytes > 0u && old_initial_heap_bytes / 4u < ext_floor)
        ext_floor = old_initial_heap_bytes / 4u;
    if (old_max_heap_bytes > 0u && old_max_heap_bytes / 4u < ext_floor)
        ext_floor = old_max_heap_bytes / 4u;
    if (old_free_space_divisor > 4u) {
        size_t df = (4u * 1024u * 1024u) / old_free_space_divisor;
        if (df < ext_floor) ext_floor = df;
    }
    if (ext_floor < 256u * 1024u) ext_floor = 256u * 1024u;
    old_external_floor_bytes = ext_floor;
    old_update_external_watermark(old_free_space_divisor);
}

static MLF_UNUSED_OK void old_set_max_heap_bytes(size_t bytes) {
    old_max_heap_bytes = bytes;
    if (bytes > 0u && old_large_pool_bytes > 0u) {
        old_large_pool_drain_all();
    }
    if (bytes > 0u && bytes >= 512u * 1024u) {
        if (old_next_gc_bytes > bytes / 2u) {
            old_next_gc_bytes = bytes / 2u;
        }
        if (old_external_floor_bytes > bytes / 4u) {
            old_external_floor_bytes = bytes / 4u;
            if (old_external_floor_bytes < 256u * 1024u) old_external_floor_bytes = 256u * 1024u;
        }
        /* Recompute external trigger against last post-GC surviving external bytes
         * and clamp monotonically downward so tightening max_heap_bytes never
         * postpones collection by rebasing onto uncollected transient bytes. */
        size_t ext_cand = old_compute_external_next_gc(old_external_live_after_gc, old_free_space_divisor);
        if (ext_cand < old_external_next_gc_bytes) {
            old_external_next_gc_bytes = ext_cand;
        }
    }
}

static MLF_UNUSED_OK void old_collect(void) {
    if (!old_initialized || old_in_gc || old_in_nursery_gc) return;
    if (old_hooks.pre_major_gc) old_hooks.pre_major_gc();
    old_collect_internal();
}

#endif /* MLF_OLDGEN_H */
