/* Core native runtime: GC/nursery/oldgen, values, thunks, closures, primitives,
 * arrays, IntTable, ST, basic stdio/CLI IO, and the mlf_run driver loop.
 * System/async/process/hash/filesystem primitives live in mlf_runtime_sys.c. */
#include "mlf_runtime_internal.h"
#include <errno.h>
#include <inttypes.h>
#include <limits.h>
#include <math.h>
#include <setjmp.h>
#include <sys/stat.h>
#include <unistd.h>
#if !defined(_WIN32)
#include <sys/mman.h>
#include <time.h>
#endif
#if defined(_MSC_VER) && !defined(__clang__)
#include <intrin.h>
#endif
#include "mlf_integer64.h"
#if defined(_WIN32)
#include "mlf_windows.h"
#endif

/* Self-hosted generational GC (Bartlett nursery + precise non-moving Mark-Sweep
 * Old-Gen in mlf_oldgen.h) is the sole native collector. */

int mlf_nursery_verify;
#define nursery_verify mlf_nursery_verify

MLF_NOINLINE MLF_COLD void mlf_rt_verify_tag_whnf(const MlfObj *o, const char *who) {
    if (((uintptr_t)o & 15u) != 0u || o->tag < CLOSURE) {
        fprintf(stderr, "MLF_GC_VERIFY FAIL: %s invalid obj %p (tag=%u)\n",
                who, (const void *)o, (unsigned)o->tag);
        abort();
    }
}

MLF_NOINLINE MLF_COLD void mlf_rt_verify_tag_deferred(const MlfObj *o) {
    if (((uintptr_t)o & 15u) != 0u || o->tag >= CLOSURE) {
        fprintf(stderr, "MLF_GC_VERIFY FAIL: mlf_tag_deferred invalid obj %p (tag=%u)\n",
                (const void *)o, (unsigned)o->tag);
        abort();
    }
}

static inline void old_trace_obj_hook(void *obj_ptr, size_t known_size, int is_large);
static MLF_HOT void old_trace_env_hook(void *env_ptr);
static MLF_NOINLINE void old_trace_ptr_array_hook(void *cells_ptr, size_t count);
static void old_trace_completion_hook(void *ptr, uint32_t ckind);
static MLF_NOINLINE int old_scan_stack_hook(uintptr_t lo, uintptr_t hi, uintptr_t start_fp);
#define MLF_OLDGEN_TRACE_OBJ_FN old_trace_obj_hook
#define MLF_OLDGEN_TRACE_ENV_FN old_trace_env_hook
#define MLF_OLDGEN_TRACE_PTR_ARRAY_FN old_trace_ptr_array_hook
#define MLF_OLDGEN_TRACE_COMPLETION_FN old_trace_completion_hook
#define MLF_OLDGEN_SCAN_STACK_FN old_scan_stack_hook
#include "mlf_oldgen.h"

static inline unsigned mlf_ctz64(uint64_t x) {
#if defined(_MSC_VER) && !defined(__clang__)
    unsigned long idx = 0;
    _BitScanForward64(&idx, x);
    return (unsigned)idx;
#else
    return (unsigned)__builtin_ctzll(x);
#endif
}

static inline uint64_t nursery_read_u64(const void *p) {
    uint64_t v;
    memcpy(&v, p, sizeof v);
    return v;
}
static inline void nursery_write_u64(void *p, uint64_t v) {
    memcpy(p, &v, sizeof v);
}
static inline void *nursery_read_ptr(const void *p) {
    void *v;
    memcpy(&v, p, sizeof v);
    return v;
}
static inline void nursery_write_ptr(void *p, void *v) {
    memcpy(p, &v, sizeof v);
}

/* C-Hybrid Bartlett Nursery bounds exported for LLVM inline write barriers. */
uintptr_t mlf_nursery_base = 0;
uintptr_t mlf_nursery_span = 0;

static inline int in_nursery(const void *p) {
    return ((uintptr_t)p - mlf_nursery_base) < mlf_nursery_span;
}
static inline int is_nursery_ptr(const void *p) {
    return (((uintptr_t)p & 7u) == 0u) && in_nursery(p);
}
static inline void mlf_wb_slot(void *owner, MlfValue **slot, MlfValue *val) {
    if (MLF_UNLIKELY(is_nursery_ptr(val) && !in_nursery(owner))) {
        mlf_wb_slot_slow(owner, slot, val);
    }
}
static size_t old_pending_max_heap_bytes;
static void gc_verify_static_alignment(void);
static void nursery_init(void);
static void mlf_sm_init(void);
static inline void mlf_sm_ensure_loaded(void);
static void oldgen_setup_hooks(int verify_level);
static void *raw_malloc(size_t size) { return malloc(size ? size : 1); }
static void *raw_calloc(size_t count, size_t size) { return calloc(count ? count : 1, size ? size : 1); }
static void *raw_realloc(void *memory, size_t size) { return realloc(memory, size ? size : 1); }
static void raw_free(void *memory) { free(memory); }
static void *old_gmp_malloc(size_t size) {
    void *memory = raw_malloc(size);
    if (!memory) abort();
    old_external_add(size);
    return memory;
}
static void *old_gmp_realloc(void *memory, size_t old_size, size_t size) {
    size_t prev = memory ? old_size : 0u;
    void *result = raw_realloc(memory, size);
    if (!result) abort();
    if (size > prev) old_external_add(size - prev);
    else if (prev > size) old_external_sub(prev - size);
    return result;
}
static void old_gmp_free(void *memory, size_t size) {
    old_external_sub(size);
    raw_free(memory);
}
static void gc_start(void) {
    static int initialized;
    if (initialized) return;
    initialized = 1;

    int verify_level = 0;
    const char *verify_env = getenv("MLF_GC_VERIFY");
    if (verify_env && verify_env[0] >= '1' && verify_env[0] <= '2') {
        verify_level = verify_env[0] - '0';
    }

    oldgen_setup_hooks(verify_level);
    mp_set_memory_functions(old_gmp_malloc, old_gmp_realloc, old_gmp_free);
    gc_verify_static_alignment();
    nursery_init();
    mlf_sm_init();
}
/* khash uses libc raw_* allocators; tables are finalized on Old-Gen sweep via
 * old_fin_list (old_finalize_obj_hook). */
#define kcalloc(N, Z)  raw_calloc((N), (Z))
#define kmalloc(Z)     raw_malloc((Z))
#define krealloc(P, Z) raw_realloc((P), (Z))
#define kfree(P)       raw_free((P))
#include "khash.h"

/* Export one epoch for the entire native layout and primitive contract. */
#if !defined(MLF_RUNTIME_SINGLE_TU)
void mlf_require_runtime_v10_abi(void) {}
#endif

static void nursery_register_static_roots(void *low, void *high);

void mlf_register_roots(void *low, void *high) {
    if (!low || !high || (uintptr_t)low >= (uintptr_t)high) return;
    gc_start();
    nursery_register_static_roots(low, high);
}

static khint_t integer_hash(MlfValue *key);
static int integer_equal(MlfValue *a, MlfValue *b);
KHASH_INIT(mlf_int, MlfValue *, MlfValue *, 1, integer_hash, integer_equal)
/* Immediate keys need only pointer equality and always have bit 0 == 1, so
 * NULL is an unambiguous empty-slot sentinel in an inline, single-array
 * open-addressed table (zero flags array, single cache-line {key,val} load).
 * Upgrade to the fully general khash_t(mlf_int) on the first wide Int64 key;
 * values retain full 64-bit Int semantics in both representations. */
static inline uint32_t small_table_hash(MlfValue *key, uint8_t shift) {
    uint64_t u = (uint64_t)(uintptr_t)key;
    u ^= u >> 32;
    return (uint32_t)((u * UINT64_C(0x9E3779B97F4A7C15)) >> shift);
}

static inline uint32_t small_table_upper_bound(uint32_t cap) {
    return (cap >> 1) + (cap >> 3); /* 62.5% max load for short linear probes */
}

static void small_table_destroy_slots(MlfObj *table) {
    if (table->as.small_table.slots) {
        raw_free(table->as.small_table.slots);
        table->as.small_table.slots = NULL;
    }
    table->as.small_table.mask = 0u;
    table->as.small_table.size = 0u;
    table->as.small_table.upper_bound = 0u;
    table->as.small_table.shift = 0u;
    table->as.small_table.has_heap_val = 0u;
}

/* A demanded closure application in generated code uses this ABI. */
_Static_assert(CLOSURE == 5, "compact closure tag ABI");
_Static_assert(CLOSURE_MULTI == 41, "compact multi-argument closure tag ABI");
_Static_assert(PRIMITIVE_COUNT <= UINT16_MAX, "IO_ACTION3 opcode width");
_Static_assert(offsetof(MlfObj, as.action.operation) == 8u &&
               offsetof(MlfObj, as.action.first) == 16u &&
               offsetof(MlfObj, as.action.second) == 24u, "compact action 32B layout");
_Static_assert(offsetof(MlfObj, as.array_write.array) == 8u &&
               offsetof(MlfObj, as.array_write.index) == 16u &&
               offsetof(MlfObj, as.array_write.entry) == 24u, "compact array_write 32B layout");
_Static_assert(offsetof(MlfObj, as.closure.code) == 8, "compact closure code ABI");
_Static_assert(offsetof(MlfObj, as.closure.env) == 16, "compact closure environment ABI");

/* The compact code generator's guarded ASCII string path uses these fields.
 * It runs only after the operands have been evaluated at their original use. */
_Static_assert(offsetof(MlfObj, as.string.length) == 8, "compact string length ABI");
_Static_assert(offsetof(MlfObj, as.string.bytes) == 16, "compact string bytes ABI");
_Static_assert(offsetof(MlfObj, as.string.indices) == 24, "compact string indices ABI");

/* ABI v10 unified 8-byte header layout assertions for generated code. */
_Static_assert(CONSTRUCTOR_PACKED == 12 && CONSTRUCTOR_WIDE == 28, "unified constructor tag ABI");
_Static_assert(THUNK == 3 && BUSY == 1 && INDIRECT == 2, "deferred tag ABI");
_Static_assert(offsetof(MlfObj, tag) == 0 && offsetof(MlfObj, flags) == 1 &&
               offsetof(MlfObj, aux) == 2 && offsetof(MlfObj, pad0) == 4 &&
               offsetof(MlfObj, as) == 8,
               "ABI v10 8-byte header offsets");

/* Register auxiliary stacks so fatal IO/black-hole errors also release them. */
static Stack *active_stacks;
static MlfRoots *native_roots;
static void cleanup(void);
static int valid_utf8(const unsigned char *bytes, size_t length);
static int argument_count;
static char **argument_values;
static void release_args(int count, char **values) {
    if (!values) return;
    for (int i = 0; i < count; ++i) raw_free(values[i]);
    raw_free(values);
}
/* getline owns this scratch allocation. Returned ByteArrays always copy it;
 * retaining an earlier line must not alias the next read. */
static char *byte_line_buffer;
static size_t byte_line_capacity;

void mlf_set_args(int32_t argc, char **argv) {
    /* Generated entry points initialize arguments before any language IO.
     * Batch byte/line reads share a modest stdio buffer; getline still defines
     * read boundaries, and every output action keeps its explicit flush.
     * Do this only once, so an embedding cannot discard buffered input when
     * updating arguments for another entry point in the same process. */
    static char input_buffer[65536];
    static int input_configured;
    if (!input_configured) {
#if defined(_WIN32)
        _setmode(_fileno(stdin),_O_BINARY);
        _setmode(_fileno(stdout),_O_BINARY);
        _setmode(_fileno(stderr),_O_BINARY);
#endif
        (void)setvbuf(stdin, input_buffer, _IOFBF, sizeof(input_buffer));
        input_configured = 1;
    }
    int old_count = argument_count;
    char **old_values = argument_values;
#if defined(_WIN32)
    (void)argc;
    (void)argv;
    int count;
    wchar_t **wide=CommandLineToArgvW(GetCommandLineW(),&count);
    if (!wide) abort();
    int arg_count=count>1 ? count-1 : 0;
    char **copied=NULL;
    if (arg_count>0) {
        copied=raw_malloc((size_t)arg_count*sizeof(char *));
        if (!copied) abort();
        for (int i=0;i<arg_count;++i) { copied[i]=mlf_utf8(wide[i+1]); if (!copied[i]) abort(); }
    }
    LocalFree(wide);
    argument_count=arg_count;
    argument_values=copied;
#else
    int arg_count = (argc > 1 && argv) ? (int)(argc - 1) : 0;
    char **copied = NULL;
    if (arg_count > 0) {
        /* Copy user arguments onto the native C heap so embedded GC-allocated
         * argv vectors or interior string slices stay valid with arbitrary
         * interior pointers disabled, without touching or exhausting GC heap. */
        copied = raw_malloc((size_t)arg_count * sizeof(char *));
        if (!copied) abort();
        for (int i = 0; i < arg_count; ++i) {
            const char *src = argv[i + 1] ? argv[i + 1] : "";
            size_t len = strlen(src) + 1;
            char *dst = raw_malloc(len);
            if (!dst) abort();
            memcpy(dst, src, len);
            copied[i] = dst;
        }
    }
    argument_count = arg_count;
    argument_values = copied;
#endif
    release_args(old_count, old_values);
}

/* The low bits distinguish immediate integers, booleans and nullary data
 * from aligned heap pointers. Integers outside the signed 63-bit range keep
 * their arbitrary-precision GMP representation. */
_Static_assert(sizeof(void *) == 8 && sizeof(size_t) == 8, "native runtime requires a 64-bit ABI");
_Static_assert(_Alignof(MlfObj) == 16, "native 16-byte object alignment");
_Static_assert(sizeof(MlfObj) == 32 && sizeof(MlfObj) % 16 == 0, "managed value size ABI");
_Static_assert(sizeof(Tag) == 4 && INDIRECT == 2 && CLOSURE == 5 &&
               HOLE < CLOSURE && BUSY < CLOSURE && THUNK < CLOSURE && APPLICATION < CLOSURE,
               "generated WHNF test tag ABI");
_Static_assert(offsetof(MlfObj, tag) == 0 && offsetof(MlfObj, as.indirect) == 8,
               "compact generated WHNF test offsets");
_Static_assert(BUSY == 1 && INDIRECT == 2 && THUNK == 3 && CLOSURE == 5, "compact force tag ABI");
_Static_assert(offsetof(MlfObj, tag) == 0 && offsetof(MlfObj, as.closure.code) == 8 && offsetof(MlfObj, as.closure.env) == 16, "compact force payload ABI");
_Static_assert(offsetof(MlfObj, flags) == 1 && offsetof(MlfObj, aux) == 2 &&
               offsetof(MlfObj, pad0) == 4 && offsetof(MlfObj, as) == 8,
               "ABI v10 packed constructor header/field ABI");
_Static_assert(offsetof(MlfObj, as.constructor.fields) == 24, "partial constructor environment ABI");
_Static_assert(offsetof(MlfEnv, slots) == 8, "environment slots ABI");
_Static_assert(offsetof(MlfObj, as.floating) == 8, "Double payload ABI");
_Static_assert(offsetof(MlfObj, as.int_array.length) == 8 &&
               offsetof(MlfObj, as.double_array.length) == 8 &&
               offsetof(MlfObj, as.byte_array.length) == 8, "array length ABI");
_Static_assert(offsetof(MlfObj, as.int_array.cells) == 16 &&
               offsetof(MlfObj, as.double_array.cells) == 16 &&
               offsetof(MlfObj, as.byte_array.cells) == 16, "array storage ABI");
_Static_assert(CLOSURE_MULTI > CLOSURE, "multi-argument closure WHNF tag ABI");
_Static_assert(offsetof(MlfObj, as.closure_multi.code) == 8 &&
               offsetof(MlfObj, as.closure_multi.env) == 16 &&
               offsetof(MlfObj, as.closure_multi.desc) == 24,
               "multi-argument closure payload ABI");
_Static_assert(sizeof(MlfMultiDesc) == 16 &&
               offsetof(MlfMultiDesc, arity) == 0 &&
               offsetof(MlfMultiDesc, enter) == 8,
               "multi-argument descriptor ABI");
_Static_assert(STRING == 8 && offsetof(MlfObj, as.string.length) == 8 &&
               offsetof(MlfObj, as.string.bytes) == 16 &&
               offsetof(MlfObj, as.string.indices) == 24, "compact static string ABI");
_Static_assert(sizeof(MlfRoots) == 24, "native roots ABI");
/* Both immediate and boxed language Ints carry exactly 64 signed bits. */
static int64_t integer_payload(const MlfValue *p) {
    return small_integer(p) ? small_value(p) : mlf_untag_const(p)->as.fixed_integer;
}
/* This conversion is defined even where an unsigned-to-signed cast is not. */
static int64_t integer_bits(uint64_t bits) {
    return bits <= INT64_MAX ? (int64_t)bits : -1 - (int64_t)(UINT64_MAX - bits);
}
static khint_t integer_hash(MlfValue *key) {
    return kh_int64_hash_func((uint64_t)integer_payload(key));
}
static int integer_equal(MlfValue *a, MlfValue *b) {
    return integer_payload(a) == integer_payload(b);
}

static int nullary(const MlfValue *p) { return ((uintptr_t)p & 7) == 4; }
static int boolean_value(const MlfValue *p) { return ((uintptr_t)p & 3) == 2; }

#if defined(MLF_ALLOCATION_AUDIT)
extern void mlf_bench_constructed_node(int64_t tag);
#define CONSTRUCTED(tag) mlf_bench_constructed_node(tag)
#else
#define CONSTRUCTED(tag) ((void)0)
#endif

#if defined(MLF_TABLE_AUDIT)
extern void mlf_bench_table_created(MlfValue *table);
extern void mlf_bench_table_written(MlfValue *table, int inserted);
#define TABLE_CREATED(table) mlf_bench_table_created(table)
#define TABLE_WRITTEN(table, inserted) mlf_bench_table_written(table, inserted)
#else
#define TABLE_CREATED(table) ((void)0)
#define TABLE_WRITTEN(table, inserted) ((void)0)
#endif

static _Noreturn void fail(const char *message) {
    fprintf(stderr, "Runtime: %s\n", message);
    cleanup();
    exit(1);
}

static void nursery_maybe_flush_for_old_alloc(size_t size);

/* Pure C libc scratch allocator (matches host/ghc/cbits/host.c & mlf_system.h &
 * mlf_process_binding.h: always paired with real libc realloc/free). */
static void *allocate(size_t size) {
    void *memory = raw_calloc(1u, size);
    if (!memory) fail("out of memory");
    return memory;
}

/* Typed managed Old-Gen allocators (P0-3: zero per-object header overhead). */
static void *allocate_obj(size_t size) {
    gc_start();
    nursery_maybe_flush_for_old_alloc(size);
    void *memory = old_alloc_obj(size);
    if (!memory) fail("out of memory");
    if (MLF_UNLIKELY(nursery_verify >= 1 && size >= sizeof(MlfObj) && ((uintptr_t)memory & 15u) != 0u)) {
        fprintf(stderr, "MLF_GC_VERIFY FAIL: allocate_obj(%zu) returned unaligned %p\n", size, memory);
        abort();
    }
    return memory;
}

static void *allocate_env(size_t size) {
    gc_start();
    nursery_maybe_flush_for_old_alloc(size);
    void *memory = old_alloc_env(size);
    if (!memory) fail("out of memory");
    if (MLF_UNLIKELY(nursery_verify >= 1 && ((uintptr_t)memory & 15u) != 0u)) {
        fprintf(stderr, "MLF_GC_VERIFY FAIL: allocate_env(%zu) returned unaligned %p\n", size, memory);
        abort();
    }
    return memory;
}

static MlfValue **allocate_ptr_array(size_t count) {
    gc_start();
    size_t bytes = count ? count * sizeof(MlfValue *) : 1u;
    nursery_maybe_flush_for_old_alloc(bytes);
    void *memory = old_alloc_ptr_array(count);
    if (!memory) fail("out of memory");
    return (MlfValue **)memory;
}

void *mlf_completion_alloc(uint32_t ckind, size_t size) {
    gc_start();
    nursery_maybe_flush_for_old_alloc(size);
    void *memory = old_alloc_completion(ckind, size);
    if (!memory) fail("out of memory");
    return memory;
}

/* Raw storage cannot contain language pointers. Always allocate pointer-free
 * SPAN_RAW memory so short strings, byte arrays and index tables are never
 * scanned during mark phases. */
static void *allocate_raw_uninit(size_t size) {
    gc_start();
    nursery_maybe_flush_for_old_alloc(size);
    void *memory = old_alloc_raw(size);
    if (!memory) fail("out of memory");
    return memory;
}

/* ============================================================================
 * Bartlett Mostly-Copying Block-Structured Nursery with Precise Mark-Sweep Old-Gen
 * ============================================================================ */

#define MLF_NURSERY_GRANULE_SHIFT 4u
#define MLF_NURSERY_MAX_BLOCK_SIZE 16384u
#define MLF_NURSERY_MAX_WORDS ((MLF_NURSERY_MAX_BLOCK_SIZE >> MLF_NURSERY_GRANULE_SHIFT) / 64u)
_Static_assert(MLF_NURSERY_MAX_WORDS == 16u, "max start_bits words per logical block");

/* Bit 31 == 1 => word0 bit 63 == 1, strictly disjoint from ALL MlfObj headers
 * (where bit 63 == 0 ALWAYS, even for full 47-bit crateConstructorTags). */
#define ENV_STANDALONE_TAG 0xC54E5601u
#define FWD_TAG            0xC6574400u

static MLF_NOINLINE MLF_COLD _Noreturn void env_count_verify_fail(const MlfEnv *env) {
    fprintf(stderr, "MLF_GC_VERIFY FAIL: non-standalone MlfEnv %p (count=0x%016" PRIx64 ")\n",
            (const void *)env, (uint64_t)env->count);
    abort();
}

static inline size_t env_count(const MlfEnv *env) {
    if (MLF_UNLIKELY(mlf_nursery_verify >= 1 && (uint32_t)(env->count >> 32) != ENV_STANDALONE_TAG)) {
        env_count_verify_fail(env);
    }
    return (size_t)(env->count & 0xFFFFFFFFu);
}
static inline size_t env_make_count(uint32_t tag, size_t count) {
    return ((size_t)tag << 32) | (count & 0xFFFFFFFFu);
}

enum {
    BLOCK_FREE = 0,
    BLOCK_ACTIVE = 1,
    BLOCK_PINNED = 2,
    BLOCK_EVACUATED = 3,
    BLOCK_TENURED = 4
};

enum {
    FRESH_OLD_ENV = 1,
    FRESH_OLD_COMPACT_ENV = 2,
    FRESH_OLD_CONSTRUCTOR_PACKED = 3,
    FRESH_OLD_CONSTRUCTOR_WIDE = 4,
    FRESH_OLD_ARRAY_CELLS = 6,
    FRESH_OLD_VALUE = 7
};

/* Block addresses follow from the index. Only a closed block needs a
 * saved cursor: the active one always uses mlf_nursery_fast.cursor. */
typedef struct NurseryBlock {
    uint16_t used_bytes;
    uint16_t pin_streak;
} NurseryBlock;

_Static_assert(MLF_NURSERY_MAX_BLOCK_SIZE <= UINT16_MAX, "closed block size fits used_bytes");
_Static_assert(sizeof(NurseryBlock) == 4u, "compact nursery block metadata");

typedef struct RemSlot {
    void *owner;
    MlfValue **slot;
} RemSlot;

typedef struct RemSlotVec {
    RemSlot *data;
    size_t count, cap;
} RemSlotVec;

typedef struct RemEnv {
    void *owner;
    MlfEnv **slot;
} RemEnv;

typedef struct RemEnvVec {
    RemEnv *data;
    size_t count, cap;
} RemEnvVec;

typedef struct RemTableVec {
    MlfObj **data;
    size_t count, cap;
} RemTableVec;

typedef struct FreshOld {
    void *owner;
    size_t count;
    uint8_t kind;
} FreshOld;

typedef struct FreshOldVec {
    FreshOld *data;
    size_t count, cap;
} FreshOldVec;

typedef struct StaticRootRange {
    void *low;
    void *high;
} StaticRootRange;

/* A queued slot belongs to a stable root, a pinned object, or the
 * destination of a promotion. Bit 0 of slot_tagged records whether the
 * slot resides inside an Old-Gen owner (1) vs a root/kept-nursery slot (0).
 * Bit 1 permits replacing a selector in an exact heap value slot. This is
 * independent of bit 0: dense fresh owners collect their pins in bulk.
 * Every MlfValue** slot is 8B-aligned, and old_owner_is_marked() resolves
 * any interior slot address to its enclosing Old-Gen span slot in O(1) or
 * large object via binary search, shrinking WorkItem from 24 B to 16 B. */
enum { WORK_OLD_OWNER = 1u, WORK_SELECTOR = 2u };
typedef struct WorkItem {
    uintptr_t slot_tagged;
    MlfValue *target;
} WorkItem;

_Static_assert(sizeof(WorkItem) == 16u, "compact 16B evacuation worklist item");

typedef struct WorkVec {
    WorkItem *data;
    size_t count, cap;
} WorkVec;

typedef struct NurseryKeptBlock {
    uint32_t idx;
    uint8_t state;
} NurseryKeptBlock;

typedef struct NurseryStats {
    uint64_t minor_gcs;
    uint64_t nursery_alloc_bytes;
    uint64_t promoted_bytes;
    uint64_t pinned_blocks_sum;
    uint64_t pinned_blocks_max;
    uint64_t total_blocks_sum;
    double minor_gc_ms;
    uint64_t remset_peak;
    uint64_t fresh_old_peak;
    uint64_t tables_peak;
    uint64_t stack_inline_hits;
    uint64_t stack_overflows;
    uint64_t nursery_pin_fallbacks;
    uint64_t nursery_bypass_events;
    uint64_t nursery_bypass_bytes;
} NurseryStats;

static NurseryBlock *nursery_blocks;
static uint64_t *nursery_start_bits;
static uint64_t *nursery_pin_bits;
static uint8_t *nursery_block_state;
static size_t nursery_block_count;
static size_t nursery_alloc_block_limit;
static size_t nursery_max_blocks;
static size_t nursery_reserved_max_blocks;
static size_t nursery_block_size = 8192u;
static unsigned nursery_block_shift = 13u;
static size_t nursery_words_per_block = 8u;
static unsigned nursery_words_shift = 3u;
static size_t nursery_max_obj = 1024u;
static size_t nursery_os_page_size = 4096u;
static size_t nursery_os_page_count;
static size_t nursery_max_os_pages;
static size_t nursery_protect_unit = 8192u;
static size_t nursery_blocks_per_unit = 1u;
static size_t nursery_pages_per_unit = 2u;
static size_t nursery_unit_count;
static uint8_t *nursery_page_protected;
static unsigned nursery_tenure_streak = 16u;
static size_t nursery_tenured_blocks;
static size_t nursery_tenured_cap;
static size_t nursery_tenure_max_blocks;
static size_t nursery_max_nonfree_block;
static int nursery_dynamic;
static size_t nursery_old_bytes_since_minor;
static size_t nursery_bypass_remaining;
static int nursery_in_gc;
static int nursery_initialized;
static int nursery_enabled;
static int nursery_stats_enabled;
static size_t nursery_active_idx = SIZE_MAX;
MLF_ALIGNAS(64) MlfNurseryFast mlf_nursery_fast;
static size_t nursery_next_free_scan;
static void *nursery_stack_bottom;
static NurseryKeptBlock *nursery_kept_blocks;
static size_t nursery_kept_count;
static size_t nursery_kept_cap;
static size_t nursery_alloc_blocks_since_gc;

/* Fast promotion slots are 16B multiples, with 0 or 8B padding.
 * One bucket increment preserves both allocated and logical bytes. */
static size_t nursery_minor_promo_count[4][2];

static RemSlotVec remset, remset_next;
static RemEnvVec remset_env, remset_env_next;
static RemTableVec remset_tables, remset_tables_next;
static FreshOldVec remset_fresh_old;
static int nursery_last_minor_had_dense_fresh_old;
static WorkVec evac_worklist;
static StaticRootRange *static_root_ranges;
static size_t static_root_count, static_root_cap;
static NurseryStats nursery_stats;

static inline size_t value_alloc_size(Tag tag);
static MLF_NOINLINE void nursery_minor_gc_impl(int suppress_major);
static MLF_NOINLINE void nursery_minor_gc(void);

/* Bound generational nepotism: when large old-gen allocations (Strings,
 * ByteArrays, BigInts) outpace nursery bump pressure, flush dead nursery
 * wrappers before Major GC marks so obsolete old-gen buffers are reclaimed. */
static void nursery_maybe_flush_for_old_alloc(size_t size) {
    if (!nursery_enabled || nursery_in_gc || nursery_bypass_remaining > 0) return;
    nursery_old_bytes_since_minor += size;
    size_t heap = (size_t)old_stats.mapped_bytes;
    size_t limit = heap / 4u;
    if (limit < 1024u * 1024u) limit = 1024u * 1024u;
    if (limit > 16u * 1024u * 1024u) limit = 16u * 1024u * 1024u;
    if (MLF_UNLIKELY(nursery_old_bytes_since_minor >= limit &&
                     nursery_active_idx != SIZE_MAX)) {
        nursery_minor_gc();
    }
}

static inline size_t nursery_block_index(const void *p) {
    return ((uintptr_t)p - mlf_nursery_base) >> nursery_block_shift;
}

static inline char *nursery_block_start(size_t idx) {
    return (char *)(mlf_nursery_base + (idx << nursery_block_shift));
}

static inline size_t nursery_active_bytes(void) {
    return (size_t)(mlf_nursery_fast.cursor - mlf_nursery_fast.block_start);
}

static inline unsigned highest_set_bit(uint64_t bits) {
#if defined(_MSC_VER) && !defined(__clang__)
    unsigned long bit = 0;
    _BitScanReverse64(&bit, bits);
    return (unsigned)bit;
#else
    return 63u - (unsigned)__builtin_clzll(bits);
#endif
}

static inline uint64_t *nursery_block_start_bits(size_t idx) {
    return nursery_start_bits + (idx << nursery_words_shift);
}

static inline uint64_t *nursery_block_pin_bits(size_t idx) {
    return nursery_pin_bits + (idx << nursery_words_shift);
}

/* Keep the allocation enclosing each possible stack/register pointer.
 * Stack roots are still conservative: an address exactly on a start can
 * also denote the preceding allocation's one-past pointer, so keep both.
 * All candidates must be looked up against the unchanged start map. */
static inline void nursery_pin_candidate(size_t idx, uintptr_t word) {
    uint8_t st = nursery_block_state[idx];
    uint64_t *pbits = nursery_block_pin_bits(idx);
    const uint64_t *sbits = nursery_block_start_bits(idx);
    if (st == BLOCK_ACTIVE) {
        nursery_block_state[idx] = BLOCK_PINNED;
        memset(pbits, 0, nursery_words_per_block * sizeof(uint64_t));
    } else if (st != BLOCK_PINNED) return;
    size_t off = word - (uintptr_t)nursery_block_start(idx);
    size_t granule = off >> MLF_NURSERY_GRANULE_SHIFT;
    size_t w = granule >> 6;
    uint64_t current = (uint64_t)1 << (granule & 63u);
    uint64_t bits = sbits[w];
    if (bits & current) {
        pbits[w] |= current;
        if (off & (((size_t)1 << MLF_NURSERY_GRANULE_SHIFT) - 1u)) return;
    }
    bits &= current - 1u;
    while (!bits && w) bits = sbits[--w];
    if (bits) pbits[w] |= (uint64_t)1 << highest_set_bit(bits);
}

/* A precise slot contains a base address or a +8 WHNF handle. Either
 * identifies the same 16-byte start granule in the retained map. Because
 * nursery_start_bits is packed contiguously across blocks at exact width,
 * the global granule index matches (idx << nursery_words_shift) + (g >> 6). */
static inline int nursery_stays(const void *p, uint8_t st) {
    if (st == BLOCK_TENURED) return 1;
    if (MLF_LIKELY(st != BLOCK_PINNED)) return 0;
    size_t g = ((uintptr_t)p - mlf_nursery_base) >> MLF_NURSERY_GRANULE_SHIFT;
    return (nursery_start_bits[g >> 6] >> (g & 63u)) & 1u;
}

/* True ONLY for transient BLOCK_PINNED targets (excludes permanent BLOCK_TENURED). */
static inline int is_pinned_nursery_ptr(const void *p) {
    return is_nursery_ptr(p) && nursery_block_state[nursery_block_index(p)] == BLOCK_PINNED;
}

static inline int is_movable_or_pinned_nursery_ptr(const void *p) {
    if (!is_nursery_ptr(p)) return 0;
    if (MLF_LIKELY(nursery_tenured_blocks == 0u)) return 1;
    return nursery_block_state[nursery_block_index(p)] != BLOCK_TENURED;
}

static double nursery_now_ms(void) {
#if defined(_WIN32)
    LARGE_INTEGER freq, now;
    if (!QueryPerformanceFrequency(&freq) || !freq.QuadPart || !QueryPerformanceCounter(&now)) {
        return 0.0;
    }
    return ((double)now.QuadPart * 1000.0) / (double)freq.QuadPart;
#else
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (double)ts.tv_sec * 1000.0 + (double)ts.tv_nsec / 1e6;
#endif
}

static void nursery_protect_os_page(size_t page_idx, int writable) {
    void *start = (void *)(mlf_nursery_base + page_idx * nursery_os_page_size);
#if defined(_WIN32)
    DWORD old_prot = 0;
    if (!VirtualProtect(start, nursery_os_page_size,
                        writable ? PAGE_READWRITE : PAGE_NOACCESS, &old_prot)) {
        fprintf(stderr, "Runtime: nursery VirtualProtect(%p, %zu, %d) failed\n",
                start, nursery_os_page_size, writable);
        abort();
    }
#else
    if (mprotect(start, nursery_os_page_size,
                 writable ? (PROT_READ | PROT_WRITE) : PROT_NONE) != 0) {
        fprintf(stderr, "Runtime: nursery mprotect(%p, %zu, %d) failed\n",
                start, nursery_os_page_size, writable);
        abort();
    }
#endif
    nursery_page_protected[page_idx] = writable ? 0u : 1u;
}

static void nursery_protect_unit_pages(size_t unit_idx, int writable) {
    size_t first_page = unit_idx * nursery_pages_per_unit;
    size_t end_page = first_page + nursery_pages_per_unit;
    for (size_t p = first_page; p < end_page; ++p) {
        if (writable ? nursery_page_protected[p] : !nursery_page_protected[p]) {
            nursery_protect_os_page(p, writable);
        }
    }
}

static void nursery_ensure_block_writable(size_t block_idx) {
    if (nursery_verify < 2) return;
    size_t unit_idx = block_idx / nursery_blocks_per_unit;
    nursery_protect_unit_pages(unit_idx, 1);
}

static void nursery_try_protect_free_pages(void) {
    if (nursery_verify < 2) return;
    for (size_t u = 0; u < nursery_unit_count; ++u) {
        size_t first_page = u * nursery_pages_per_unit;
        int all_prot = 1;
        for (size_t k = 0; k < nursery_pages_per_unit; ++k) {
            if (!nursery_page_protected[first_page + k]) {
                all_prot = 0;
                break;
            }
        }
        if (all_prot) continue;
        size_t first_blk = u * nursery_blocks_per_unit;
        int all_free = 1;
        for (size_t k = 0; k < nursery_blocks_per_unit; ++k) {
            if (nursery_block_state[first_blk + k] != BLOCK_FREE) {
                all_free = 0;
                break;
            }
        }
        if (all_free) nursery_protect_unit_pages(u, 0);
    }
}

static inline void nursery_note_stack_inline(void) { ++nursery_stats.stack_inline_hits; }
static inline void nursery_note_stack_overflow(void) { ++nursery_stats.stack_overflows; }

static MLF_NOINLINE void remset_push_grow(RemSlotVec *vec, void *owner, MlfValue **slot) {
    size_t ncap = vec->cap ? vec->cap * 2 : 1024;
    RemSlot *ndata = (RemSlot *)raw_realloc(vec->data, ncap * sizeof(RemSlot));
    if (!ndata) fail("out of memory");
    vec->data = ndata;
    vec->cap = ncap;
    vec->data[vec->count++] = (RemSlot){owner, slot};
}

static inline void remset_push_unique(RemSlotVec *vec, void *owner, MlfValue **slot) {
    if (MLF_UNLIKELY(vec->count == vec->cap)) {
        remset_push_grow(vec, owner, slot);
        return;
    }
    vec->data[vec->count++] = (RemSlot){owner, slot};
}

static void remset_push_vec(RemSlotVec *vec, void *owner, MlfValue **slot) {
    size_t scan = vec->count < 8 ? vec->count : 8;
    for (size_t i = 0; i < scan; ++i) {
        RemSlot *prev = &vec->data[vec->count - 1 - i];
        /* Consecutive array writes often share an owner but not a slot. */
        if (prev->slot == slot && prev->owner == owner) return;
    }
    remset_push_unique(vec, owner, slot);
}

static void remset_env_push_vec(RemEnvVec *vec, void *owner, MlfEnv **slot) {
    size_t scan = vec->count < 8 ? vec->count : 8;
    for (size_t i = 0; i < scan; ++i) {
        RemEnv *prev = &vec->data[vec->count - 1 - i];
        if (prev->owner == owner && prev->slot == slot) return;
    }
    if (vec->count == vec->cap) {
        size_t ncap = vec->cap ? vec->cap * 2 : 256;
        RemEnv *ndata = (RemEnv *)raw_realloc(vec->data, ncap * sizeof(RemEnv));
        if (!ndata) fail("out of memory");
        vec->data = ndata;
        vec->cap = ncap;
    }
    vec->data[vec->count++] = (RemEnv){owner, slot};
}

void mlf_wb_slot_slow(void *owner, MlfValue **slot, MlfValue *val) {
    if (MLF_UNLIKELY(!nursery_enabled)) return;
    if (is_movable_or_pinned_nursery_ptr(val) && !in_nursery(owner)) {
        remset_push_vec(&remset, owner, slot);
        if (remset.count > nursery_stats.remset_peak) nursery_stats.remset_peak = remset.count;
    }
}

static void remset_tables_push_vec(RemTableVec *vec, MlfObj *table) {
    size_t scan = vec->count < 8 ? vec->count : 8;
    for (size_t i = 0; i < scan; ++i) {
        if (vec->data[vec->count - 1 - i] == table) return;
    }
    if (vec->count == vec->cap) {
        size_t ncap = vec->cap ? vec->cap * 2 : 64;
        MlfObj **ndata = (MlfObj **)raw_realloc(vec->data, ncap * sizeof(MlfObj *));
        if (!ndata) fail("out of memory");
        vec->data = ndata;
        vec->cap = ncap;
    }
    vec->data[vec->count++] = table;
}

/* IntTable keys and values are strictly evaluated INTEGER values (63-bit
 * tagged immediates or OldGen INTEGER objects; tag_nursery_eligible == 0).
 * Neither can ever point into the Nursery, so the hot path needs no write
 * barrier; under MLF_GC_VERIFY=2, assert the invariant out-of-line. */
static MLF_NOINLINE void mlf_verify_int_table_non_nursery_slow(MlfValue *key, MlfValue *val) {
    if (is_movable_or_pinned_nursery_ptr(key) || is_movable_or_pinned_nursery_ptr(val)) {
        fprintf(stderr, "Runtime: FATAL nursery pointer written to IntTable key=%p val=%p\n",
                (void *)key, (void *)val);
        abort();
    }
}

static inline void mlf_verify_int_table_non_nursery(MlfValue *key, MlfValue *val) {
    if (MLF_UNLIKELY(nursery_verify >= 2)) {
        mlf_verify_int_table_non_nursery_slow(key, val);
    }
}

static void fresh_old_push_vec(FreshOldVec *vec, void *owner, uint8_t kind, size_t count) {
    if (vec->count == vec->cap) {
        size_t ncap = vec->cap ? vec->cap * 2 : 256;
        FreshOld *ndata = (FreshOld *)raw_realloc(vec->data, ncap * sizeof(FreshOld));
        if (!ndata) fail("out of memory");
        vec->data = ndata;
        vec->cap = ncap;
    }
    vec->data[vec->count++] = (FreshOld){owner, count, kind};
}

static void nursery_register_fresh_old(void *owner, uint8_t kind, size_t count) {
    if (!nursery_enabled || !owner) return;
    fresh_old_push_vec(&remset_fresh_old, owner, kind, count);
    if (remset_fresh_old.count > nursery_stats.fresh_old_peak)
        nursery_stats.fresh_old_peak = remset_fresh_old.count;
}

static MLF_NOINLINE void grow_evac_worklist(void) {
    size_t ncap = evac_worklist.cap ? evac_worklist.cap * 2 : 2048;
    WorkItem *ndata = (WorkItem *)raw_realloc(evac_worklist.data, ncap * sizeof(WorkItem));
    if (!ndata) fail("out of memory");
    evac_worklist.data = ndata;
    evac_worklist.cap = ncap;
}

static MLF_NOINLINE void nursery_kept_push_grow(uint32_t idx, uint8_t state) {
    size_t ncap = nursery_kept_cap ? nursery_kept_cap * 2u : 256u;
    NurseryKeptBlock *ndata = (NurseryKeptBlock *)raw_realloc(
        nursery_kept_blocks, ncap * sizeof(NurseryKeptBlock));
    if (!ndata) fail("out of memory");
    nursery_kept_blocks = ndata;
    nursery_kept_cap = ncap;
    nursery_kept_blocks[nursery_kept_count++] = (NurseryKeptBlock){idx, state};
}

static inline void nursery_kept_push(uint32_t idx, uint8_t state) {
    if (MLF_UNLIKELY(nursery_kept_count == nursery_kept_cap)) {
        nursery_kept_push_grow(idx, state);
        return;
    }
    nursery_kept_blocks[nursery_kept_count++] = (NurseryKeptBlock){idx, state};
}

static void nursery_register_static_roots(void *low, void *high) {
    for (size_t i = 0; i < static_root_count; ++i) {
        if (static_root_ranges[i].low == low && static_root_ranges[i].high == high) return;
    }
    if (static_root_count == static_root_cap) {
        size_t ncap = static_root_cap ? static_root_cap * 2 : 64;
        StaticRootRange *ndata = (StaticRootRange *)raw_realloc(
            static_root_ranges, ncap * sizeof(StaticRootRange));
        if (!ndata) fail("out of memory");
        static_root_ranges = ndata;
        static_root_cap = ncap;
    }
    static_root_ranges[static_root_count++] = (StaticRootRange){low, high};
}

static void nursery_print_stats(void) {
    uint64_t total_alloc = nursery_stats.nursery_alloc_bytes;
    if (nursery_active_idx != SIZE_MAX) total_alloc += nursery_active_bytes();
    double surv = total_alloc
        ? (100.0 * (double)nursery_stats.promoted_bytes / (double)total_alloc)
        : 0.0;
    double pin_avg = nursery_stats.minor_gcs
        ? ((double)nursery_stats.pinned_blocks_sum / (double)nursery_stats.minor_gcs)
        : 0.0;
    double pin_pct = nursery_block_count
        ? (100.0 * pin_avg / (double)nursery_block_count)
        : 0.0;
    double tenured_pct = nursery_block_count
        ? (100.0 * (double)nursery_tenured_blocks / (double)nursery_block_count)
        : 0.0;
    double total_nonfree_pct = pin_pct + tenured_pct;
    fprintf(stderr,
        "MLF_GC_STATS minor_gcs=%" PRIu64
        " nursery_alloc_bytes=%" PRIu64
        " promoted_bytes=%" PRIu64
        " survival_pct=%.3f"
        " block_size=%zu"
        " max_obj=%zu"
        " os_page_size=%zu"
        " nursery_blocks=%zu"
        " pinned_blocks_avg=%.2f"
        " pinned_blocks_max=%" PRIu64
        " pinned_pct=%.3f"
        " tenured_blocks=%zu"
        " tenured_bytes=%zu"
        " tenured_pct=%.3f"
        " total_nonfree_pct=%.3f"
        " minor_gc_ms=%.2f"
        " major_gcs=%lu"
        " major_gc_ms=%.2f"
        " remset_peak=%" PRIu64
        " fresh_old_peak=%" PRIu64
        " tables_peak=%" PRIu64
        " stack_inline_hits=%" PRIu64
        " stack_overflows=%" PRIu64
        " pin_fallbacks=%" PRIu64
        " bypass_events=%" PRIu64
        " bypass_bytes=%" PRIu64
        " indirect_shortcircuits=%" PRIu64 "\n",
        nursery_stats.minor_gcs,
        total_alloc,
        nursery_stats.promoted_bytes,
        surv,
        nursery_block_size,
        nursery_max_obj,
        nursery_os_page_size,
        nursery_block_count,
        pin_avg,
        nursery_stats.pinned_blocks_max,
        pin_pct,
        nursery_tenured_blocks,
        nursery_tenured_blocks * nursery_block_size,
        tenured_pct,
        total_nonfree_pct,
        nursery_stats.minor_gc_ms,
        (unsigned long)old_stats.major_gcs,
        old_stats.total_major_ms,
        nursery_stats.remset_peak,
        nursery_stats.fresh_old_peak,
        nursery_stats.tables_peak,
        nursery_stats.stack_inline_hits,
        nursery_stats.stack_overflows,
        nursery_stats.nursery_pin_fallbacks,
        nursery_stats.nursery_bypass_events,
        nursery_stats.nursery_bypass_bytes,
        old_stats.indirect_shortcircuits);
}

static size_t nursery_cap_blocks_for_max_heap(size_t max_heap_bytes) {
    if (max_heap_bytes == 0u) return SIZE_MAX;
    size_t cap_bytes = max_heap_bytes / 8u;
    if (cap_bytes < 1024u * 1024u) cap_bytes = 1024u * 1024u;
    if (max_heap_bytes < 2u * 1024u * 1024u) {
        cap_bytes = (max_heap_bytes / 2u) & ~(nursery_protect_unit - 1u);
    }
    if (cap_bytes < nursery_protect_unit) return 0u;
    size_t units = cap_bytes / nursery_protect_unit;
    return units * nursery_blocks_per_unit;
}

#define MLF_NURSERY_4G_LOW_GUARD ((size_t)65536u)

static inline size_t nursery_guard_slop(size_t protect_unit) {
    return (protect_unit >= MLF_NURSERY_4G_LOW_GUARD)
        ? protect_unit : MLF_NURSERY_4G_LOW_GUARD;
}

/* Align raw_base up to protect_unit and, on 64-bit targets, keep the base out
 * of the first 64 KiB of any 4 GiB boundary (low 32 bits < 65536) whenever the
 * reservation budget permits. On Win64 MinGW-w64/UCRT, __tmainCRTStartup leaves
 * a torn 64-bit word (heap_hi32 << 32) | 0x2 in shadow space above main; when
 * VirtualAlloc lands at 0xNNN_0000_0000 (~4% of launches), block 0 would
 * otherwise be permanently false-pinned on every Minor GC (mirroring Old-Gen's
 * 64 KiB OldChunkHeader skip in mlf_oldgen.h). */
static inline uintptr_t nursery_align_base_skip_low64k(uintptr_t raw_base,
                                                       size_t alloc_size,
                                                       size_t max_span,
                                                       size_t protect_unit) {
    if (protect_unit == 0u || (protect_unit & (protect_unit - 1u)) != 0u) {
        return 0u;
    }
    uintptr_t mask = (uintptr_t)(protect_unit - 1u);
    if (raw_base > UINTPTR_MAX - mask) return 0u;
    uintptr_t aligned = (raw_base + mask) & ~mask;
#if UINTPTR_MAX > 0xFFFFFFFFu
    if ((aligned & (uintptr_t)0xFFFFFFFFu) < (uintptr_t)MLF_NURSERY_4G_LOW_GUARD) {
        size_t guard_slop = nursery_guard_slop(protect_unit);
        uintptr_t slab_base = aligned & ~(uintptr_t)0xFFFFFFFFu;
        if (slab_base <= UINTPTR_MAX - (uintptr_t)guard_slop) {
            uintptr_t bumped = slab_base + (uintptr_t)guard_slop;
            if (bumped >= aligned &&
                max_span <= alloc_size &&
                (bumped - raw_base) <= (uintptr_t)(alloc_size - max_span)) {
                aligned = bumped;
            }
        }
    }
#else
    (void)alloc_size;
    (void)max_span;
#endif
    return aligned;
}

static void nursery_init(void) {
    if (nursery_initialized) return;
    nursery_initialized = 1;

    const char *stats_env = getenv("MLF_GC_STATS");
    if (stats_env && stats_env[0] == '1') {
        nursery_stats_enabled = 1;
        atexit(nursery_print_stats);
    }

    const char *verify_env = getenv("MLF_GC_VERIFY");
    if (verify_env && verify_env[0] >= '1' && verify_env[0] <= '2') {
        nursery_verify = verify_env[0] - '0';
    }

#if defined(MLF_ALLOCATION_AUDIT)
    nursery_enabled = 0;
    mlf_nursery_base = 0;
    mlf_nursery_span = 0;
    mlf_nursery_fast = (MlfNurseryFast){0};
    return;
#else
    const char *nursery_env = getenv("MLF_NURSERY");
    const char *disable_env = getenv("MLF_NURSERY_DISABLE");
    if ((nursery_env && nursery_env[0] == '0') ||
        (disable_env && disable_env[0] == '1')) {
        nursery_enabled = 0;
        mlf_nursery_base = 0;
        mlf_nursery_span = 0;
        mlf_nursery_fast = (MlfNurseryFast){0};
        return;
    }
#if MLF_HAS_ASAN
    const char *force_asan = getenv("MLF_NURSERY_FORCE_ASAN");
    if (!force_asan || force_asan[0] != '1') {
        nursery_enabled = 0;
        mlf_nursery_base = 0;
        mlf_nursery_span = 0;
        mlf_nursery_fast = (MlfNurseryFast){0};
        return;
    }
#endif
#endif

    nursery_stack_bottom = (void *)old_stack_bottom;
    if (!nursery_stack_bottom) {
        nursery_enabled = 0;
        mlf_nursery_base = 0;
        mlf_nursery_span = 0;
        mlf_nursery_fast = (MlfNurseryFast){0};
        return;
    }

    /* Logical Bartlett pin blocks are unified at 8 KiB across all platforms
     * (1..16 KiB selectable via MLF_NURSERY_BLOCK_KB). Protection groups align
     * to U = max(block_size, os_page_size), supporting both multi-block OS pages
     * (e.g. P=16 KiB, B=8 KiB) and multi-page logical blocks (e.g. P=4 KiB,
     * B=8/16 KiB). Per-object nursery admission scales to half a block, capped
     * at 4 KiB (512/1024/2048/4096/4096 B for BKB 1/2/4/8/16). */
    size_t block_kb = 8u;
    const char *bkb_env = getenv("MLF_NURSERY_BLOCK_KB");
    if (bkb_env && bkb_env[0]) {
        long parsed = strtol(bkb_env, NULL, 10);
        if (parsed == 1 || parsed == 2 || parsed == 4 || parsed == 8 || parsed == 16) {
            block_kb = (size_t)parsed;
        }
    }
    nursery_block_size = block_kb * 1024u;
    nursery_block_shift =
        block_kb == 1u ? 10u :
        (block_kb == 2u ? 11u :
        (block_kb == 4u ? 12u :
        (block_kb == 8u ? 13u : 14u)));
    nursery_words_per_block = (nursery_block_size >> MLF_NURSERY_GRANULE_SHIFT) / 64u;
    nursery_words_shift = nursery_block_shift - 10u;
    nursery_max_obj = nursery_block_size / 2u;
    if (nursery_max_obj > 4096u) nursery_max_obj = 4096u;
    if (nursery_block_size == 0u ||
        (nursery_block_size & (nursery_block_size - 1u)) != 0u ||
        nursery_max_obj > nursery_block_size ||
        nursery_words_per_block == 0u || nursery_words_per_block > MLF_NURSERY_MAX_WORDS ||
        ((size_t)1u << nursery_words_shift) != nursery_words_per_block ||
        ((nursery_block_size >> MLF_NURSERY_GRANULE_SHIFT) % 64u) != 0u) {
        fail("invalid nursery block geometry");
    }

#if defined(_WIN32)
    SYSTEM_INFO si;
    GetSystemInfo(&si);
    nursery_os_page_size = (si.dwPageSize >= 4096u) ? (size_t)si.dwPageSize : 4096u;
#else
    long ps = sysconf(_SC_PAGESIZE);
    nursery_os_page_size = (ps >= 4096) ? (size_t)ps : 4096u;
#endif
    if (nursery_os_page_size == 0u ||
        (nursery_os_page_size & (nursery_os_page_size - 1u)) != 0u) {
        fail("unsupported OS page size for nursery");
    }
    nursery_protect_unit = (nursery_block_size >= nursery_os_page_size)
        ? nursery_block_size : nursery_os_page_size;
    if ((nursery_protect_unit % nursery_block_size) != 0u ||
        (nursery_protect_unit % nursery_os_page_size) != 0u) {
        fail("unsupported OS page size for nursery");
    }
    nursery_blocks_per_unit = nursery_protect_unit / nursery_block_size;
    nursery_pages_per_unit = nursery_protect_unit / nursery_os_page_size;

    /* Recheck pins at every collection by default. A permanently tenured
     * block keeps every object reachable from it alive after its stack
     * references disappear. An explicit age opts into the historical
     * 1 MiB cap unless an explicit maximum overrides it below. */
    size_t tenure_max_mb = 0u;
    const char *tenure_age_env = getenv("MLF_NURSERY_TENURE_AGE");
    if (tenure_age_env && tenure_age_env[0]) {
        long parsed = strtol(tenure_age_env, NULL, 10);
        if (parsed >= 1 && parsed <= 1000) {
            nursery_tenure_streak = (unsigned)parsed;
            tenure_max_mb = 1u;
        }
    }
    const char *tenure_mb_env = getenv("MLF_NURSERY_TENURE_MAX_MB");
    if (tenure_mb_env && tenure_mb_env[0]) {
        long parsed = strtol(tenure_mb_env, NULL, 10);
        if (parsed >= 0 && parsed <= 32) tenure_max_mb = (size_t)parsed;
    }

    size_t max_mb = 128u;
    size_t init_mb = 64u;
    nursery_dynamic = 1;
    const char *mb_env = getenv("MLF_NURSERY_MB");
    if (mb_env && mb_env[0]) {
        long parsed = strtol(mb_env, NULL, 10);
        if (parsed >= 1 && parsed <= 128) {
            max_mb = (size_t)parsed;
            init_mb = (size_t)parsed;
            nursery_dynamic = 0;
        }
    }
    size_t max_units = (max_mb * 1024u * 1024u) / nursery_protect_unit;
    size_t init_units = (init_mb * 1024u * 1024u) / nursery_protect_unit;
    if (max_units == 0u) max_units = 1u;
    if (init_units == 0u) init_units = 1u;
    if (init_units > max_units) init_units = max_units;
    size_t max_blocks = max_units * nursery_blocks_per_unit;
    size_t init_blocks = init_units * nursery_blocks_per_unit;
    /* Unconditionally clamp BOTH default and explicit MLF_NURSERY_MB when a hard
     * maximum heap cap (GC_MAXIMUM_HEAP_SIZE / mlf_gc_set_max_heap_bytes) is active,
     * so nursery memory can never bypass the process heap ceiling. If the cap is
     * too small for even a single protection unit (< 2 * U), disable the nursery
     * so allocations enforce the hard cap directly in Old-Gen. */
    if (old_max_heap_bytes > 0u) {
        size_t cap_blocks = nursery_cap_blocks_for_max_heap(old_max_heap_bytes);
        if (cap_blocks == 0u) {
            nursery_enabled = 0;
            mlf_nursery_base = 0;
            mlf_nursery_span = 0;
            mlf_nursery_fast = (MlfNurseryFast){0};
            nursery_alloc_block_limit = 0;
            nursery_reserved_max_blocks = 0;
            old_nursery_reserved_bytes = 0u;
            return;
        }
        if (max_blocks > cap_blocks) max_blocks = cap_blocks;
        if (init_blocks > max_blocks) init_blocks = max_blocks;
    }
    size_t max_span = max_blocks << nursery_block_shift;
    size_t init_span = init_blocks << nursery_block_shift;
    size_t guard_slop = nursery_guard_slop(nursery_protect_unit);
    if (nursery_protect_unit > SIZE_MAX - guard_slop ||
        max_span > SIZE_MAX - (nursery_protect_unit + guard_slop)) {
        fail("out of memory");
    }
    size_t alloc_size = max_span + nursery_protect_unit + guard_slop;
    void *raw_region = NULL;
#if defined(_WIN32)
    /* Reserve the full virtual range with zero commit charge; commit only [0..init_span)
     * now and commit additional segments on demand in nursery_grow_to(). */
    raw_region = VirtualAlloc(NULL, alloc_size, MEM_RESERVE, PAGE_NOACCESS);
#else
    int mmap_flags = MAP_PRIVATE | MAP_ANONYMOUS;
#if defined(MAP_NORESERVE)
    mmap_flags |= MAP_NORESERVE;
#endif
    raw_region = mmap(NULL, alloc_size, PROT_READ | PROT_WRITE, mmap_flags, -1, 0);
    if (raw_region == MAP_FAILED) raw_region = NULL;
#endif
    if (!raw_region) fail("out of memory");

    uintptr_t raw_addr = (uintptr_t)raw_region;
    uintptr_t aligned = nursery_align_base_skip_low64k(raw_addr, alloc_size,
                                                       max_span, nursery_protect_unit);
    if (aligned < raw_addr ||
        (aligned & (uintptr_t)(nursery_protect_unit - 1u)) != 0u ||
        max_span > alloc_size ||
        (aligned - raw_addr) > (uintptr_t)(alloc_size - max_span)) {
#if defined(_WIN32)
        (void)VirtualFree(raw_region, 0, MEM_RELEASE);
#else
        (void)munmap(raw_region, alloc_size);
#endif
        fail("invalid nursery base alignment");
    }
#if defined(_WIN32)
    if (!VirtualAlloc((void *)aligned, init_span, MEM_COMMIT, PAGE_READWRITE)) {
        (void)VirtualFree(raw_region, 0, MEM_RELEASE);
        fail("out of memory");
    }
#elif defined(__linux__) && defined(MADV_HUGEPAGE)
    if (nursery_verify < 2 && init_span >= (2u << 20)) {
        (void)madvise((void *)aligned, init_span, MADV_HUGEPAGE);
    }
#endif
    mlf_nursery_base = aligned;
    mlf_nursery_span = init_span;
    nursery_max_blocks = max_blocks;
    nursery_reserved_max_blocks = max_blocks;
    nursery_unit_count = init_span / nursery_protect_unit;
    nursery_max_os_pages = max_span / nursery_os_page_size;
    nursery_block_count = init_blocks;
    nursery_alloc_block_limit = init_blocks;
    nursery_os_page_count = init_span / nursery_os_page_size;
    nursery_tenured_blocks = 0;
    nursery_tenure_max_blocks = (tenure_max_mb * 1024u * 1024u) >> nursery_block_shift;
    nursery_tenured_cap = nursery_tenure_max_blocks;
    if (nursery_tenured_cap > nursery_block_count / 4u)
        nursery_tenured_cap = nursery_block_count / 4u;
    nursery_max_nonfree_block = 0;
    old_nursery_reserved_bytes = init_span;

    size_t max_bitmap_words = nursery_max_blocks << nursery_words_shift;
    nursery_blocks = (NurseryBlock *)raw_malloc(nursery_max_blocks * sizeof(NurseryBlock));
    nursery_start_bits = (uint64_t *)raw_malloc(max_bitmap_words * sizeof(uint64_t));
    nursery_pin_bits = (uint64_t *)raw_malloc(max_bitmap_words * sizeof(uint64_t));
    nursery_block_state = (uint8_t *)raw_malloc(nursery_max_blocks);
    nursery_page_protected = (uint8_t *)raw_malloc(nursery_max_os_pages);
    if (!nursery_blocks || !nursery_start_bits || !nursery_pin_bits ||
        !nursery_block_state || !nursery_page_protected) {
        raw_free(nursery_blocks);
        raw_free(nursery_start_bits);
        raw_free(nursery_pin_bits);
        raw_free(nursery_block_state);
        raw_free(nursery_page_protected);
        nursery_blocks = NULL;
        nursery_start_bits = NULL;
        nursery_pin_bits = NULL;
        nursery_block_state = NULL;
        nursery_page_protected = NULL;
        old_nursery_reserved_bytes = 0u;
#if defined(_WIN32)
        (void)VirtualFree(raw_region, 0, MEM_RELEASE);
#else
        (void)munmap(raw_region, alloc_size);
#endif
        fail("out of memory");
    }
    /* FREE blocks need no metadata. Clear the start map at acquisition,
     * save used_bytes and reset pin_streak at close, and clear the pin map
     * on BLOCK_ACTIVE -> BLOCK_PINNED. Growth follows the same protocol. */
    memset(nursery_block_state, BLOCK_FREE, nursery_block_count);
    memset(nursery_page_protected, 0, nursery_os_page_count);
    if (nursery_verify >= 1) memset((void *)aligned, 0xDE, init_span);
    if (nursery_verify >= 2) nursery_try_protect_free_pages();
    nursery_active_idx = SIZE_MAX;
    mlf_nursery_fast = (MlfNurseryFast){0};
    nursery_next_free_scan = 0;
    nursery_bypass_remaining = 0;
    nursery_enabled = 1;
}

/* Monotonically expand the active nursery high-water mark from [0..nursery_block_count)
 * up to target_blocks (<= nursery_max_blocks). Active blocks NEVER shrink so tenured/pinned
 * block indices are always strictly < nursery_block_count. */
static void nursery_grow_to(size_t target_blocks) {
    if (target_blocks > nursery_max_blocks) target_blocks = nursery_max_blocks;
    target_blocks = (target_blocks / nursery_blocks_per_unit) * nursery_blocks_per_unit;
    if (old_max_heap_bytes > 0u) {
        size_t cap_blocks = nursery_cap_blocks_for_max_heap(old_max_heap_bytes);
        if (target_blocks > cap_blocks) target_blocks = cap_blocks;
        size_t old_mapped = (size_t)old_stats.mapped_bytes;
        if (old_mapped >= old_max_heap_bytes) return;
        size_t rem_units = (old_max_heap_bytes - old_mapped) / nursery_protect_unit;
        size_t rem_blocks = rem_units * nursery_blocks_per_unit;
        if (target_blocks > rem_blocks) target_blocks = rem_blocks;
    }
    if (target_blocks <= nursery_block_count) return;
    size_t old_blocks = nursery_block_count;
    size_t old_span = mlf_nursery_span;
    size_t new_span = target_blocks << nursery_block_shift;
    size_t old_pages = nursery_os_page_count;
    size_t new_pages = new_span / nursery_os_page_size;
    size_t new_units = new_span / nursery_protect_unit;
#if defined(_WIN32)
    if (!VirtualAlloc((void *)(mlf_nursery_base + old_span), new_span - old_span,
                      MEM_COMMIT, PAGE_READWRITE)) {
        return;
    }
#elif defined(__linux__) && defined(MADV_HUGEPAGE)
    if (nursery_verify < 2 && new_span > old_span && (new_span - old_span) >= (2u << 20)) {
        (void)madvise((void *)(mlf_nursery_base + old_span), new_span - old_span, MADV_HUGEPAGE);
    }
#endif
    memset(&nursery_block_state[old_blocks], BLOCK_FREE, target_blocks - old_blocks);
    memset(&nursery_page_protected[old_pages], 0, new_pages - old_pages);
    if (nursery_verify >= 1) memset(nursery_block_start(old_blocks), 0xDE, new_span - old_span);
    nursery_block_count = target_blocks;
    nursery_alloc_block_limit = target_blocks;
    mlf_nursery_span = new_span;
    nursery_unit_count = new_units;
    nursery_os_page_count = new_pages;
    old_nursery_reserved_bytes = new_span;
    nursery_tenured_cap = nursery_tenure_max_blocks;
    if (nursery_tenured_cap > nursery_block_count / 4u)
        nursery_tenured_cap = nursery_block_count / 4u;
    if (nursery_verify >= 2) {
        for (size_t p = old_pages; p < new_pages; ++p) {
            nursery_protect_os_page(p, 0);
        }
    }
}

static size_t nursery_maybe_grow(size_t free_blocks) {
    if (!nursery_dynamic || nursery_block_count >= nursery_max_blocks) return free_blocks;
    size_t cur_span = mlf_nursery_span;
    size_t desired_span = cur_span;
    size_t by_heap = (size_t)old_stats.mapped_bytes / 4u;
    if (by_heap > desired_span) desired_span = by_heap;
    size_t by_prom = (size_t)(nursery_stats.promoted_bytes / 2u);
    if (by_prom > desired_span) desired_span = by_prom;
    if (free_blocks < nursery_block_count / 2u && desired_span <= cur_span &&
        cur_span <= SIZE_MAX / 2u) {
        desired_span = cur_span * 2u;
    }
    if (desired_span <= cur_span) return free_blocks;
    size_t next_blocks = nursery_block_count;
    while (next_blocks < nursery_max_blocks &&
           (next_blocks << nursery_block_shift) < desired_span) {
        if (next_blocks > nursery_max_blocks / 2u) {
            next_blocks = nursery_max_blocks;
            break;
        }
        next_blocks *= 2u;
    }
    if (next_blocks > nursery_max_blocks) next_blocks = nursery_max_blocks;
    size_t before = nursery_block_count;
    nursery_grow_to(next_blocks);
    return free_blocks + (nursery_block_count - before);
}

static MLF_NOINLINE MLF_COLD _Noreturn void nursery_verify_align_fail(const char *who, size_t sz, void *dst) {
    fprintf(stderr, "MLF_GC_VERIFY FAIL: %s(%zu) returned unaligned %p\n", who, sz, dst);
    abort();
}

static MLF_NOINLINE MLF_COLD _Noreturn void nursery_corrupt_value_fail(uint64_t w0, MlfValue *p, MlfObj *raw) {
    fprintf(stderr, "Runtime: FATAL corrupt nursery value word0=0x%016" PRIx64 " at %p (raw %p)\n",
            w0, (void *)p, (void *)raw);
    abort();
}

static inline void *nursery_promote_small_cls(uint8_t cls, size_t logical_sz) {
    void *dst = old_promote_obj_cls_uninit(cls);
    if (MLF_UNLIKELY(nursery_verify >= 1 && ((uintptr_t)dst & 15u) != 0u)) {
        nursery_verify_align_fail("nursery_promote_small_cls", ((size_t)cls + 1u) << 4, dst);
    }
    /* An odd number of 8B words leaves the final half-slot unused. */
    ++nursery_minor_promo_count[cls][(logical_sz & 8u) != 0u];
    return dst;
}

static inline void *nursery_promote_obj16(void) {
    return nursery_promote_small_cls(0u, 16u);
}

static inline void *nursery_promote_obj32(size_t logical_sz) {
    return nursery_promote_small_cls(1u, logical_sz);
}

static inline void *nursery_promote_obj(size_t sz) {
    void *dst = old_promote_obj_uninit(sz);
    if (!dst) fail("out of memory");
    if (MLF_UNLIKELY(nursery_verify >= 1 && ((uintptr_t)dst & 15u) != 0u)) {
        nursery_verify_align_fail("nursery_promote_obj", sz, dst);
    }
    nursery_stats.promoted_bytes += sz;
    return dst;
}

static inline void *nursery_promote_env(size_t sz) {
    void *dst = old_promote_env_uninit(sz);
    if (!dst) fail("out of memory");
    if (MLF_UNLIKELY(nursery_verify >= 1 && ((uintptr_t)dst & 15u) != 0u)) {
        nursery_verify_align_fail("nursery_promote_env", sz, dst);
    }
    nursery_stats.promoted_bytes += sz;
    return dst;
}

static inline void *nursery_promote_raw(size_t sz) {
    void *dst = old_alloc_raw(sz);
    if (!dst) fail("out of memory");
    nursery_stats.promoted_bytes += sz;
    return dst;
}

static MlfValue *evacuate_value_ptr(MlfValue *p);

static inline void trace_slot(void *owner, MlfValue **slot, uintptr_t permission) {
    MlfValue *v = *slot;
    if (!is_nursery_ptr(v)) return;
    uint8_t st = nursery_block_state[nursery_block_index(v)];
    if (MLF_UNLIKELY(st != BLOCK_EVACUATED)) {
        if (MLF_UNLIKELY(st == BLOCK_FREE || st == BLOCK_ACTIVE)) {
            nursery_corrupt_value_fail((uint64_t)st, v, mlf_untag(v));
        }
        if (nursery_stays(v, st)) {
            if (owner && st == BLOCK_PINNED) {
                remset_push_vec(&remset_next, owner, slot);
            }
            return;
        }
    }
    if (MLF_UNLIKELY(nursery_verify >= 1 && ((uintptr_t)slot & 7u) != 0u)) {
        nursery_verify_align_fail("trace_value_slot", sizeof(MlfValue *), slot);
    }
    if (MLF_UNLIKELY(evac_worklist.count == evac_worklist.cap)) grow_evac_worklist();
    evac_worklist.data[evac_worklist.count++] =
        (WorkItem){(uintptr_t)slot | (uintptr_t)(owner != NULL) | permission, v};
}

static inline void trace_value_slot(void *owner, MlfValue **slot) {
    trace_slot(owner, slot, 0u);
}

static inline void trace_heap_value_slot(void *owner, MlfValue **slot) {
    /* Retained nursery objects are scanned with a NULL owner. */
    trace_slot(owner, slot, owner ? WORK_SELECTOR : 0u);
}

static void trace_value_common(void *owner, MlfObj *v);
static void trace_env(void *owner, MlfEnv *e);

static MLF_NOINLINE MlfValue *evacuate_nursery_slow(MlfValue *p, MlfObj *raw, uint64_t w0) {
    (void)p;
    Tag tag = (Tag)(uint8_t)w0;
    uint16_t aux = (uint16_t)(w0 >> 16);

    if (tag == INDIRECT) {
        /* The caller has validated the first movable cell. Count its edge
         * toward the existing hop limit, including for cyclic chains.
         * Always validate nursery_block_state before dereferencing cur (never
         * touch FREE/ACTIVE protected pages), and abort immediately if a
         * bit-3 WHNF handle points at a non-WHNF movable header (prevents a
         * corrupt WHNF-tagged 2-node cycle from bypassing the 64-hop limit). */
        MlfValue *cur = raw->as.indirect;
        size_t hops = 1;
        while (cur && hops < 64) {
            if (is_immediate(cur)) break;
            if (!is_nursery_ptr(cur)) break;
            size_t cidx = nursery_block_index(cur);
            uint8_t cst = nursery_block_state[cidx];
            if (MLF_UNLIKELY(cst == BLOCK_FREE || cst == BLOCK_ACTIVE)) {
                nursery_corrupt_value_fail(w0, cur, raw);
            }
            if (nursery_stays(cur, cst)) break;
            if (is_whnf_fast(cur)) {
                MlfObj *craw = mlf_untag(cur);
                if (MLF_UNLIKELY(craw == raw)) nursery_corrupt_value_fail(w0, cur, craw);
                uint64_t cw0 = nursery_read_u64(craw);
                if (MLF_UNLIKELY((int64_t)cw0 < 0)) {
                    if ((uint32_t)(cw0 >> 32) == FWD_TAG) {
                        MlfValue *canon = (MlfValue *)nursery_read_ptr((const char *)craw + 8);
                        nursery_write_u64(raw, (uint64_t)FWD_TAG << 32);
                        nursery_write_ptr((char *)raw + 8, canon);
                        return canon;
                    }
                    nursery_corrupt_value_fail(cw0, cur, craw);
                }
                if (MLF_UNLIKELY((Tag)(uint8_t)cw0 < CLOSURE)) {
                    nursery_corrupt_value_fail(cw0, cur, craw);
                }
                break;
            }
            MlfObj *craw = mlf_untag(cur);
            uint64_t cw0 = nursery_read_u64(craw);
            if (MLF_UNLIKELY((int64_t)cw0 < 0)) {
                if ((uint32_t)(cw0 >> 32) == FWD_TAG) break;
                nursery_corrupt_value_fail(cw0, cur, craw);
            }
            if ((Tag)(uint8_t)cw0 != INDIRECT) break;
            MlfValue *next = craw->as.indirect;
            if (!next || (!is_immediate(next) && mlf_untag(next) == craw)) break;
            cur = next;
            ++hops;
        }
        if (cur && (is_immediate(cur) || mlf_untag(cur) != raw) && hops < 64) {
            MlfValue *target = evacuate_value_ptr(cur);
            nursery_write_u64(raw, (uint64_t)FWD_TAG << 32);
            nursery_write_ptr((char *)raw + 8, target);
            return target;
        }
    }

    if (tag == CONSTRUCTOR_PACKED) {
        uint8_t arity = mlf_packed_ctor_arity_from_w0(w0);
        size_t sz = 8u + (size_t)arity * sizeof(MlfValue *);
        MlfObj *dst = (MlfObj *)nursery_promote_obj(sz);
        memcpy(dst, raw, sz);
        if ((sz & 15u) != 0u && sz <= OLD_MAX_SMALL_SIZE) nursery_write_u64((char *)dst + sz, 0u);
        MlfValue *canon = mlf_tag_whnf(dst);
        nursery_write_u64(raw, (uint64_t)FWD_TAG << 32);
        nursery_write_ptr((char *)raw + 8, canon);
        MlfValue **fields = ctor_fields_ptr(dst);
        for (size_t i = 0; i < (size_t)arity; ++i)
            trace_heap_value_slot(dst, &fields[i]);
        return canon;
    }

    if (tag == CONSTRUCTOR_WIDE) {
        WideConstructor *wc = (WideConstructor *)raw;
        size_t sz = sizeof(WideConstructor) + (size_t)wc->count * sizeof(MlfValue *);
        MlfObj *dst = (MlfObj *)nursery_promote_obj(sz);
        memcpy(dst, raw, sz);
        if ((sz & 15u) != 0u && sz <= OLD_MAX_SMALL_SIZE) nursery_write_u64((char *)dst + sz, 0u);
        MlfValue *canon = mlf_tag_whnf(dst);
        nursery_write_u64(raw, (uint64_t)FWD_TAG << 32);
        nursery_write_ptr((char *)raw + 8, canon);
        trace_value_common(dst, dst);
        return canon;
    }

    if ((tag == THUNK || tag == BUSY || tag == CLOSURE) && aux > 0u) {
        size_t sz = 16u + (size_t)aux * sizeof(MlfValue *);
        MlfObj *dst = (sz <= 32u)
            ? (MlfObj *)nursery_promote_obj32(sz)
            : (MlfObj *)nursery_promote_obj(sz);
        memcpy(dst, raw, sz);
        if ((sz & 15u) != 0u && sz <= OLD_MAX_SMALL_SIZE) nursery_write_u64((char *)dst + sz, 0u);
        MlfValue *canon = (tag == CLOSURE) ? mlf_tag_whnf(dst) : mlf_tag_deferred(dst);
        nursery_write_u64(raw, (uint64_t)FWD_TAG << 32);
        nursery_write_ptr((char *)raw + 8, canon);
        trace_value_common(dst, dst);
        return canon;
    }

    if (tag == STRING) {
        MlfObj *dst = (MlfObj *)nursery_promote_obj32(sizeof(MlfObj));
        if (raw->as.string.bytes == (char *)raw + sizeof(MlfObj)) {
            /* Nursery-only STRING_INLINE: split back on promotion into a traced
             * old-gen STRING header plus an independent SPAN_RAW byte buffer. */
            size_t len = raw->as.string.length;
            char *buf = (char *)nursery_promote_raw(len + 1u);
            memcpy(buf, raw->as.string.bytes, len + 1u);
            nursery_write_u64(dst, (uint64_t)STRING);
            dst->as.string.length = len;
            dst->as.string.bytes = buf;
            dst->as.string.indices = raw->as.string.indices;
        } else {
            *dst = *raw;
        }
        MlfValue *canon = mlf_tag_whnf(dst);
        nursery_write_u64(raw, (uint64_t)FWD_TAG << 32);
        nursery_write_ptr((char *)raw + 8, canon);
        return canon;
    }

    if (tag == BYTE_ARRAY) {
        MlfObj *dst = (MlfObj *)nursery_promote_obj32(value_alloc_size(BYTE_ARRAY));
        if (raw->as.byte_array.cells == (unsigned char *)raw + sizeof(MlfObj)) {
            /* Nursery-only BYTE_ARRAY_INLINE: split back on promotion into a
             * traced old-gen BYTE_ARRAY header plus an independent SPAN_RAW
             * byte buffer (matching old_mark_raw_leaf in old_trace_obj_cold). */
            size_t len = raw->as.byte_array.length;
            size_t raw_sz = len ? len : 1u;
            unsigned char *buf = (unsigned char *)nursery_promote_raw(raw_sz);
            memcpy(buf, raw->as.byte_array.cells, raw_sz);
            nursery_write_u64(dst, (uint64_t)BYTE_ARRAY);
            dst->as.byte_array.length = len;
            dst->as.byte_array.cells = buf;
            nursery_write_u64((char *)dst + 24u, 0u);
        } else {
            *dst = *raw;
            nursery_write_u64((char *)dst + 24u, 0u);
        }
        MlfValue *canon = mlf_tag_whnf(dst);
        nursery_write_u64(raw, (uint64_t)FWD_TAG << 32);
        nursery_write_ptr((char *)raw + 8, canon);
        return canon;
    }

    /* All remaining nursery-eligible MlfObj values fit in a 32B aligned slot. */
    MlfObj *dst = (MlfObj *)nursery_promote_obj32(value_alloc_size(tag));
    *dst = *raw;
    MlfValue *canon = (tag >= CLOSURE) ? mlf_tag_whnf(dst) : mlf_tag_deferred(dst);
    nursery_write_u64(raw, (uint64_t)FWD_TAG << 32);
    nursery_write_ptr((char *)raw + 8, canon);
    trace_value_common(dst, dst);
    return canon;
}

/* The caller has checked block state and ruled out forwarding and
 * INDIRECT. Publish forwarding before enqueueing any children. */
static MLF_HOT MlfValue *promote_direct_value(MlfValue *p, MlfObj *raw, uint64_t w0) {
    Tag tag = (Tag)(uint8_t)w0;
    if (MLF_LIKELY(tag == CONSTRUCTOR_PACKED)) {
        uint8_t arity = mlf_packed_ctor_arity_from_w0(w0);
        if (arity == 2u) {
            MlfValue *const *src = ctor_fields_const(raw);
            MlfObj *dst = (MlfObj *)nursery_promote_obj32(24u);
            nursery_write_u64(dst, w0);
            MlfValue **f = ctor_fields_ptr(dst);
            f[0] = src[0];
            f[1] = src[1];
            nursery_write_u64((char *)dst + 24u, 0u);
            MlfValue *canon = mlf_tag_whnf(dst);
            nursery_write_u64(raw, (uint64_t)FWD_TAG << 32);
            nursery_write_ptr((char *)raw + 8, canon);
            trace_heap_value_slot(dst, &f[0]);
            trace_heap_value_slot(dst, &f[1]);
            return canon;
        }
        if (arity == 1u) {
            MlfValue *f0 = ctor_fields_ptr(raw)[0];
            MlfObj *dst = (MlfObj *)nursery_promote_obj16();
            nursery_write_u64(dst, w0);
            nursery_write_ptr((char *)dst + 8, f0);
            MlfValue *canon = mlf_tag_whnf(dst);
            nursery_write_u64(raw, (uint64_t)FWD_TAG << 32);
            nursery_write_ptr((char *)raw + 8, canon);
            trace_heap_value_slot(dst, &ctor_fields_ptr(dst)[0]);
            return canon;
        }
        if (arity == 3u) {
            MlfObj *dst = (MlfObj *)nursery_promote_obj32(32u);
            *dst = *raw;
            MlfValue *canon = mlf_tag_whnf(dst);
            nursery_write_u64(raw, (uint64_t)FWD_TAG << 32);
            nursery_write_ptr((char *)raw + 8, canon);
            MlfValue **f = ctor_fields_ptr(dst);
            trace_heap_value_slot(dst, &f[0]);
            trace_heap_value_slot(dst, &f[1]);
            trace_heap_value_slot(dst, &f[2]);
            return canon;
        }
        if (MLF_LIKELY(arity >= 4u && arity <= 7u)) {
            uint8_t cls = (uint8_t)(arity >> 1);
            size_t sz = 8u + (size_t)arity * sizeof(MlfValue *);
            MlfValue *const *src = ctor_fields_const(raw);
            MlfObj *dst = (MlfObj *)nursery_promote_small_cls(cls, sz);
            nursery_write_u64(dst, w0);
            MlfValue **fields = ctor_fields_ptr(dst);
            for (size_t i = 0; i < (size_t)arity; ++i) fields[i] = src[i];
            if ((arity & 1u) == 0u) nursery_write_u64((char *)dst + sz, 0u);
            MlfValue *canon = mlf_tag_whnf(dst);
            nursery_write_u64(raw, (uint64_t)FWD_TAG << 32);
            nursery_write_ptr((char *)raw + 8, canon);
            for (size_t i = 0; i < (size_t)arity; ++i)
                trace_heap_value_slot(dst, &fields[i]);
            return canon;
        }
        return evacuate_nursery_slow(p, raw, w0);
    }
    if (tag == CLOSURE || tag == THUNK) {
        uint16_t aux = (uint16_t)(w0 >> 16);
        if (aux >= 1u && aux <= 4u) {
            uint8_t cls = (aux <= 2u) ? 1u : 2u;
            size_t sz = 16u + (size_t)aux * sizeof(MlfValue *);
            MlfCode code = raw->as.closure.code;
            MlfValue *const *src = compact_slots_const(raw);
            MlfObj *dst = (MlfObj *)nursery_promote_small_cls(cls, sz);
            nursery_write_u64(dst, w0);
            dst->as.closure.code = code;
            MlfValue **slots = compact_slots_ptr(dst);
            for (size_t i = 0; i < (size_t)aux; ++i) slots[i] = src[i];
            if ((aux & 1u) != 0u) nursery_write_u64((char *)dst + sz, 0u);
            MlfValue *canon = (tag == CLOSURE) ? mlf_tag_whnf(dst) : mlf_tag_deferred(dst);
            nursery_write_u64(raw, (uint64_t)FWD_TAG << 32);
            nursery_write_ptr((char *)raw + 8, canon);
            for (size_t i = 0; i < (size_t)aux; ++i)
                trace_heap_value_slot(dst, &slots[i]);
            return canon;
        }
    }
    if (tag == APPLICATION) {
        MlfObj *dst = (MlfObj *)nursery_promote_obj32(offsetof(MlfObj, as) + 2u * sizeof(void *));
        *dst = *raw;
        nursery_write_u64((char *)dst + 24u, 0u);
        MlfValue *canon = mlf_tag_deferred(dst);
        nursery_write_u64(raw, (uint64_t)FWD_TAG << 32);
        nursery_write_ptr((char *)raw + 8, canon);
        trace_value_slot(dst, &dst->as.application.function);
        trace_heap_value_slot(dst, &dst->as.application.argument);
        return canon;
    }
    return evacuate_nursery_slow(p, raw, w0);
}

static MlfValue *evacuate_value_ptr(MlfValue *p) {
    if (!p || is_immediate(p) || !is_nursery_ptr(p)) return p;
    size_t idx = nursery_block_index(p);
    uint8_t st = nursery_block_state[idx];
    if (nursery_stays(p, st)) return p;
    if (MLF_UNLIKELY(st == BLOCK_FREE || st == BLOCK_ACTIVE)) {
        nursery_corrupt_value_fail(0u, p, mlf_untag(p));
    }
    MlfObj *raw = mlf_untag(p);
    uint64_t w0 = nursery_read_u64(raw);

    if (MLF_UNLIKELY((int64_t)w0 < 0)) {
        if ((uint32_t)(w0 >> 32) == FWD_TAG) {
            return (MlfValue *)nursery_read_ptr((const char *)raw + 8);
        }
        nursery_corrupt_value_fail(w0, p, raw);
    }

    if ((Tag)(uint8_t)w0 == INDIRECT) {
        MlfValue *cur = raw->as.indirect;
        if (cur && cur != p) {
            if (!is_nursery_ptr(cur)) {
                nursery_write_u64(raw, (uint64_t)FWD_TAG << 32);
                nursery_write_ptr((char *)raw + 8, cur);
                return cur;
            }
            /* Single-hop fast path ONLY for movable Nursery WHNF targets
             * (bit-3 set, non-immediate, in BLOCK_EVACUATED or an unpinned
             * granule of BLOCK_PINNED; never FREE/ACTIVE/TENURED/pinned). */
            if (((uintptr_t)cur & 15u) == 8u) {
                uint8_t cst = nursery_block_state[nursery_block_index(cur)];
                if (MLF_UNLIKELY(cst == BLOCK_FREE || cst == BLOCK_ACTIVE)) {
                    nursery_corrupt_value_fail(w0, cur, raw);
                }
                if (cst == BLOCK_EVACUATED || (cst == BLOCK_PINNED && !nursery_stays(cur, cst))) {
                    MlfObj *craw = mlf_untag(cur);
                    if (craw == raw) nursery_corrupt_value_fail(w0, cur, craw);
                    uint64_t cw0 = nursery_read_u64(craw);
                    if (MLF_UNLIKELY((int64_t)cw0 < 0)) {
                        if ((uint32_t)(cw0 >> 32) == FWD_TAG) {
                            MlfValue *canon = (MlfValue *)nursery_read_ptr((const char *)craw + 8);
                            nursery_write_u64(raw, (uint64_t)FWD_TAG << 32);
                            nursery_write_ptr((char *)raw + 8, canon);
                            return canon;
                        }
                        nursery_corrupt_value_fail(cw0, cur, craw);
                    }
                    if ((Tag)(uint8_t)cw0 >= CLOSURE) {
                        MlfValue *canon = promote_direct_value(cur, craw, cw0);
                        nursery_write_u64(raw, (uint64_t)FWD_TAG << 32);
                        nursery_write_ptr((char *)raw + 8, canon);
                        return canon;
                    }
                    nursery_corrupt_value_fail(cw0, cur, craw);
                }
            }
        }
        return evacuate_nursery_slow(p, raw, w0);
    }
    return promote_direct_value(p, raw, w0);
}

static MlfEnv *evacuate_env_ptr(MlfEnv *e) {
    if (!e || !is_nursery_ptr(e)) return e;
    size_t idx = nursery_block_index(e);
    uint8_t st = nursery_block_state[idx];
    if (nursery_stays(e, st)) {
        if (MLF_UNLIKELY(nursery_verify >= 1 && (uint32_t)(nursery_read_u64(e) >> 32) != ENV_STANDALONE_TAG)) {
            env_count_verify_fail(e);
        }
        return e;
    }

    uint64_t w0 = nursery_read_u64(e);
    uint32_t hi = (uint32_t)(w0 >> 32);

    if (hi == FWD_TAG) {
        return (MlfEnv *)nursery_read_ptr((const char *)e + 8);
    }
    if (hi == ENV_STANDALONE_TAG) {
        size_t count = (size_t)(w0 & 0xFFFFFFFFu);
        size_t sz = sizeof(MlfEnv) + count * sizeof(MlfValue *);
        MlfEnv *dst = (MlfEnv *)nursery_promote_env(sz);
        memcpy(dst, e, sz);
        nursery_write_u64(e, (uint64_t)FWD_TAG << 32);
        nursery_write_ptr((char *)e + 8, dst);
        trace_env(dst, dst);
        return dst;
    }
    fprintf(stderr, "Runtime: FATAL corrupt nursery env word0=0x%016" PRIx64 " at %p\n",
            w0, (void *)e);
    abort();
}

static inline void trace_env_slot(void *owner, MlfEnv **slot) {
    MlfEnv *e = *slot;
    if (!is_nursery_ptr(e)) return;
    MlfEnv *ne = evacuate_env_ptr(e);
    *slot = ne;
    if (owner && is_pinned_nursery_ptr(ne)) {
        remset_env_push_vec(&remset_env_next, owner, slot);
    }
}

/* Used for non-compact (aux == 0) env slots of THUNK / CLOSURE / NATIVE_IO /
 * NATIVE_IO_VALUE / CLOSURE_MULTI. Valid contents are NULL, single-capture
 * MlfValue * (immediate / Bit-3 WHNF / deferred), or 16B-aligned
 * ENV_STANDALONE_TAG. */
static inline void trace_closure_env_or_value_slot(void *owner, MlfEnv **slot) {
    MlfEnv *e = *slot;
    if (!e || is_immediate((const MlfValue *)e)) return;
    if (((uintptr_t)e & 15u) == 8u) {
        trace_value_slot(owner, (MlfValue **)slot);
        return;
    }
    if (!is_nursery_ptr(e)) return;
    uint8_t st = nursery_block_state[nursery_block_index(e)];
    uint64_t w0 = nursery_read_u64(e);
    uint32_t hi = (uint32_t)(w0 >> 32);
    if (hi == ENV_STANDALONE_TAG) {
        if (nursery_stays(e, st)) {
            if (owner && st == BLOCK_PINNED) {
                remset_env_push_vec(&remset_env_next, owner, slot);
            }
            return;
        }
        trace_env_slot(owner, slot);
    } else if ((int64_t)w0 >= 0) {
        trace_value_slot(owner, (MlfValue **)slot);
    } else if (hi == FWD_TAG) {
        /* Canonical forwarding slot already holds final encoding for both
         * MlfValue* and MlfEnv*. If an INDIRECT folded to a BLOCK_PINNED
         * target, retain the slot in remset_next. */
        MlfValue *nv = (MlfValue *)nursery_read_ptr((const char *)e + 8);
        *slot = (MlfEnv *)nv;
        if (owner && nv && !is_immediate(nv) && is_nursery_ptr(nv)) {
            uint8_t nst = nursery_block_state[nursery_block_index(nv)];
            if (nst == BLOCK_PINNED) {
                remset_push_vec(&remset_next, owner, (MlfValue **)slot);
            }
        }
    } else {
        fprintf(stderr, "Runtime: FATAL corrupt closure env word0=0x%016" PRIx64 " at %p\n",
                w0, (void *)e);
        abort();
    }
}

static void trace_env(void *owner, MlfEnv *e) {
    size_t n = env_count(e);
    for (size_t i = 0; i < n; ++i) {
        trace_heap_value_slot(owner, &e->slots[i]);
    }
}

/* Complete ABI v10 Evacuator Tracer (handles both pinned Nursery & promoted Old-Gen). */
static void trace_value_common(void *owner, MlfObj *v) {
    switch (v->tag) {
    case HOLE:
        break;
    case BUSY: {
        trace_value_slot(owner, &v->as.indirect);
        size_t n = (size_t)v->aux;
        if (n > 0u) {
            MlfValue **slots = compact_slots_ptr(v);
            for (size_t i = 0; i < n; ++i) trace_value_slot(owner, &slots[i]);
        }
        break;
    }
    case INDIRECT:
        trace_value_slot(owner, &v->as.indirect);
        break;
    case THUNK:
    case CLOSURE: {
        size_t n = (size_t)v->aux;
        if (n > 0u) {
            MlfValue **slots = compact_slots_ptr(v);
            for (size_t i = 0; i < n; ++i) trace_heap_value_slot(owner, &slots[i]);
        } else {
            trace_closure_env_or_value_slot(owner, &v->as.closure.env);
        }
        break;
    }
    case NATIVE_IO:
    case NATIVE_IO_VALUE:
        trace_closure_env_or_value_slot(owner, &v->as.closure.env);
        break;
    case CLOSURE_MULTI:
        trace_closure_env_or_value_slot(owner, &v->as.closure_multi.env);
        break;
    case APPLICATION:
        trace_value_slot(owner, &v->as.application.function);
        trace_heap_value_slot(owner, &v->as.application.argument);
        break;
    case CALL_STACK:
        trace_value_slot(owner, &v->as.application.function);
        trace_value_slot(owner, &v->as.application.argument);
        break;
    case PRIMITIVE:
    case ASYNC_ACTION:
        trace_env_slot(owner, &v->as.primitive.arguments);
        break;
    case ACTION:
        trace_value_slot(owner, &v->as.action.first);
        trace_value_slot(owner, &v->as.action.second);
        break;
    case CONSTRUCTOR:
        trace_env_slot(owner, &v->as.constructor.fields);
        break;
    case CONSTRUCTOR_PACKED: {
        size_t arity = (size_t)v->flags;
        MlfValue **fields = ctor_fields_ptr(v);
        for (size_t i = 0; i < arity; ++i) trace_heap_value_slot(owner, &fields[i]);
        break;
    }
    case CONSTRUCTOR_WIDE: {
        WideConstructor *wc = (WideConstructor *)v;
        for (size_t i = 0; i < (size_t)wc->count; ++i) trace_heap_value_slot(owner, &wc->fields[i]);
        break;
    }
    case WRITE_INT_ACTION:
    case WRITE_DOUBLE_ACTION:
    case WRITE_BYTE_ACTION:
    case PUT_BYTES_ACTION:
    case WRITE_TABLE_ACTION:
    case CRC32_ACTION:
    case IO_ACTION3:
        trace_value_slot(owner, &v->as.array_write.array);
        trace_value_slot(owner, &v->as.array_write.index);
        trace_value_slot(owner, &v->as.array_write.entry);
        break;
    case IO_ERROR_VALUE:
    case IO_CATCH_FRAME:
    case IO_ASYNC_FINISH_FRAME:
    case IO_HANDLER_FRAME:
        trace_value_slot(owner, &v->as.indirect);
        break;
    case STRING:
    case INTEGER:
    case MLF_BOOLEAN:
    case DOUBLE:
    case BIG_INTEGER:
    case INT_ARRAY:
    case DOUBLE_ARRAY:
    case BYTE_ARRAY:
    case ST_ARRAY:
    case INT_TABLE:
    case SMALL_INT_TABLE:
    case ASYNC_SCOPE:
    case COMPLETION:
    case ASYNC_SUBSCRIPTION:
        break;
    default:
        fprintf(stderr, "Runtime: FATAL unknown tag %d in trace_value_common at %p\n", (int)v->tag, (void *)v);
        abort();
    }
}

/* Conservative roots may be byte addresses into inline data. Retain
 * both sides of an allocation-block boundary for one-past pointers. */
static inline void nursery_pin_word(uintptr_t word) {
    uintptr_t off = word - mlf_nursery_base;
    if (off > mlf_nursery_span) return;
    size_t idx = off >> nursery_block_shift;
    if (off < mlf_nursery_span) nursery_pin_candidate(idx, word);
    if (idx && !(off & (nursery_block_size - 1u)))
        nursery_pin_candidate(idx - 1u, word - 1u);
}

static uintptr_t nursery_test_rbp_masked;
static uintptr_t nursery_test_rbp_mask;
static int nursery_test_rbp_override;

static int mlf_sm_active;
static inline void mlf_sm_gc_slots_reset(void);
static MLF_NO_ASAN void mlf_sm_minor_scan_c_range(uintptr_t lo, uintptr_t hi);
static MLF_NOINLINE int mlf_sm_walk_minor(uintptr_t lo, uintptr_t hi, uintptr_t start_fp);
static void mlf_sm_verify_minor_slots(void);
static void mlf_sm_trace_minor_slots(void);

/* Keep scanner spills below the register snapshot. A nursery base spilled
 * into the scanned C range would pin the first object of block zero. */
static MLF_NOINLINE MLF_NO_ASAN void nursery_pin_stack_work(
    const void *regs_buf, size_t regs_bytes, uintptr_t sp, uintptr_t start_fp,
    uintptr_t caller_rbp, uintptr_t caller_rbp_mask) {
    size_t rwords = regs_bytes / sizeof(uintptr_t);
    for (size_t i = 0; i < rwords; ++i) {
        uintptr_t w = 0;
        memcpy(&w, (const char *)regs_buf + i * sizeof(uintptr_t), sizeof w);
        nursery_pin_word(w);
    }
    uintptr_t sb = (uintptr_t)nursery_stack_bottom;
    uintptr_t lo = sp < sb ? sp : sb;
    uintptr_t hi = sp < sb ? sb : sp;
    lo = (lo + 7u) & ~(uintptr_t)7u;
    hi = hi & ~(uintptr_t)7u;
    mlf_sm_gc_slots_reset();
    if (MLF_UNLIKELY(mlf_sm_active)) {
        (void)mlf_sm_walk_minor(lo, hi, start_fp);
    } else {
        mlf_sm_minor_scan_c_range(lo, hi);
    }
    if (caller_rbp) nursery_pin_word(caller_rbp ^ caller_rbp_mask);
}

static MLF_NOINLINE MLF_NO_ASAN void nursery_pin_stack(uintptr_t caller_rbp, uintptr_t caller_rbp_mask) {
    jmp_buf regs;
    memset(&regs, 0, sizeof regs);
    (void)setjmp(regs);
#if defined(__GNUC__) || defined(__clang__)
    __asm__ volatile("" : : "r"(&regs) : "memory");
    uintptr_t start_fp = (uintptr_t)__builtin_frame_address(0);
#else
    uintptr_t start_fp = 0;
#endif
    nursery_pin_stack_work(&regs, sizeof regs, (uintptr_t)&regs, start_fp, caller_rbp, caller_rbp_mask);
    MLF_KEEP_ALIVE(&regs);
}

static void verify_value_not_evacuated(const MlfValue *p, const char *where) {
    if (!p || is_immediate(p)) return;
    if (is_nursery_ptr(p)) {
        size_t idx = nursery_block_index(p);
        uint8_t st = nursery_block_state[idx];
        if (!nursery_stays(p, st)) {
            fprintf(stderr, "MLF_GC_VERIFY FAIL (%s): dangling nursery value %p in block %zu (state=%u)\n",
                    where, (const void *)p, idx, (unsigned)st);
            abort();
        }
        const MlfObj *raw = mlf_untag_const(p);
        int has_bit3 = (((uintptr_t)p & 8u) != 0u);
        int is_whnf = (raw->tag >= CLOSURE);
        if (MLF_UNLIKELY(has_bit3 != is_whnf)) {
            fprintf(stderr, "MLF_GC_VERIFY FAIL (%s): Bit-3 tag mismatch on nursery %p (raw=%p tag=%u bit3=%d)\n",
                    where, (const void *)p, (const void *)raw, (unsigned)raw->tag, has_bit3);
            abort();
        }
    } else if (old_is_live_obj_ptr(mlf_untag_const(p))) {
        const MlfObj *raw = mlf_untag_const(p);
        int has_bit3 = (((uintptr_t)p & 8u) != 0u);
        int is_whnf = (raw->tag >= CLOSURE);
        if (MLF_UNLIKELY(has_bit3 != is_whnf)) {
            fprintf(stderr, "MLF_GC_VERIFY FAIL (%s): Bit-3 tag mismatch on old-gen %p (raw=%p tag=%u bit3=%d)\n",
                    where, (const void *)p, (const void *)raw, (unsigned)raw->tag, has_bit3);
            abort();
        }
    }
}

static void verify_env_not_evacuated(const MlfEnv *e, const char *where) {
    if (!e || !is_nursery_ptr(e)) return;
    size_t idx = nursery_block_index(e);
    uint8_t st = nursery_block_state[idx];
    if (!nursery_stays(e, st)) {
        fprintf(stderr, "MLF_GC_VERIFY FAIL (%s): dangling nursery env %p in block %zu (state=%u)\n",
                where, (const void *)e, idx, (unsigned)st);
        abort();
    }
}

static void nursery_verify_invariants(int allow_fresh_old_value) {
    for (size_t i = 0; i < remset.count; ++i) {
        verify_value_not_evacuated(*remset.data[i].slot, "remset");
    }
    for (size_t i = 0; i < remset_env.count; ++i) {
        verify_env_not_evacuated(*remset_env.data[i].slot, "remset_env");
    }
    for (size_t i = 0; i < remset_tables.count; ++i) {
        MlfObj *table = remset_tables.data[i];
        if (table->tag == SMALL_INT_TABLE) {
            MlfSmallIntSlot *slots = table->as.small_table.slots;
            if (slots) {
                uint32_t cap = table->as.small_table.mask + 1u;
                for (uint32_t it = 0u; it < cap; ++it) {
                    if (slots[it].key) {
                        if (nursery_verify >= 2 &&
                            (!small_integer(slots[it].key) ||
                             (!table->as.small_table.has_heap_val && !small_integer(slots[it].val)))) {
                            fprintf(stderr, "MLF_GC_VERIFY FAIL (remset_tables.small): invariant violated\n");
                            abort();
                        }
                        verify_value_not_evacuated(slots[it].key, "remset_tables.small.key");
                        verify_value_not_evacuated(slots[it].val, "remset_tables.small.val");
                    }
                }
            }
        } else if (table->tag == INT_TABLE) {
            khash_t(mlf_int) *t = table->as.int_table;
            for (khiter_t it = kh_begin(t); it != kh_end(t); ++it) {
                if (kh_exist(t, it)) {
                    verify_value_not_evacuated(kh_key(t, it), "remset_tables.int.key");
                    verify_value_not_evacuated(kh_val(t, it), "remset_tables.int.val");
                }
            }
        }
    }
    if (!allow_fresh_old_value && !nursery_last_minor_had_dense_fresh_old &&
        remset_fresh_old.count != 0u) {
        fprintf(stderr, "MLF_GC_VERIFY FAIL: remset_fresh_old non-empty (%zu) after sparse Minor GC\n",
                remset_fresh_old.count);
        abort();
    }
    for (size_t i = 0; i < remset_fresh_old.count; ++i) {
        FreshOld f = remset_fresh_old.data[i];
        switch (f.kind) {
        case FRESH_OLD_ENV: {
            MlfEnv *e = (MlfEnv *)f.owner;
            for (size_t j = 0; j < f.count; ++j) verify_value_not_evacuated(e->slots[j], "fresh_old.env");
            break;
        }
        case FRESH_OLD_COMPACT_ENV: {
            MlfObj *v = (MlfObj *)f.owner;
            if (v->tag == INDIRECT) {
                verify_value_not_evacuated(v->as.indirect, "fresh_old.compact.ind");
            } else {
                if (v->tag == BUSY) verify_value_not_evacuated(v->as.indirect, "fresh_old.compact.busy");
                size_t n = (size_t)v->aux;
                MlfValue **slots = compact_slots_ptr(v);
                for (size_t j = 0; j < n; ++j) verify_value_not_evacuated(slots[j], "fresh_old.compact.env");
            }
            break;
        }
        case FRESH_OLD_CONSTRUCTOR_PACKED: {
            MlfObj *v = (MlfObj *)f.owner;
            MlfValue **fields = ctor_fields_ptr(v);
            for (size_t j = 0; j < f.count; ++j) verify_value_not_evacuated(fields[j], "fresh_old.cp");
            break;
        }
        case FRESH_OLD_CONSTRUCTOR_WIDE: {
            WideConstructor *wc = (WideConstructor *)f.owner;
            for (size_t j = 0; j < f.count; ++j) verify_value_not_evacuated(wc->fields[j], "fresh_old.cw");
            break;
        }
        case FRESH_OLD_ARRAY_CELLS: {
            MlfValue **cells = (MlfValue **)f.owner;
            for (size_t j = 0; j < f.count; ++j) verify_value_not_evacuated(cells[j], "fresh_old.arr");
            break;
        }
        case FRESH_OLD_VALUE:
            if (!allow_fresh_old_value) {
                fprintf(stderr, "MLF_GC_VERIFY FAIL: FRESH_OLD_VALUE leaked across Minor GC at %p\n", f.owner);
                abort();
            } else {
                /* Major GC ran while Nursery was in bypass (no preceding Minor GC);
                 * actively read the owner's tag so 0xDD poison (VERIFY=1) or PROT_NONE
                 * (VERIFY=2) immediately traps any unpruned dead Old-Gen owner. */
                MlfObj *v = (MlfObj *)f.owner;
                if ((unsigned)v->tag > (unsigned)IO_ACTION3) {
                    fprintf(stderr, "MLF_GC_VERIFY FAIL: corrupted FRESH_OLD_VALUE owner %p (tag=%u)\n",
                            f.owner, (unsigned)v->tag);
                    abort();
                }
            }
            break;
        }
    }
    for (size_t i = 0; i < static_root_count; ++i) {
        MlfValue **p = (MlfValue **)static_root_ranges[i].low;
        MlfValue **end = (MlfValue **)static_root_ranges[i].high;
        for (; p < end; ++p) verify_value_not_evacuated(*p, "static_roots");
    }
    for (Stack *s = active_stacks; s; s = s->next) {
        for (size_t i = 0; i < s->count; ++i) verify_value_not_evacuated(s->items[i], "active_stacks");
    }
    for (MlfRoots *r = native_roots; r; r = r->previous) {
        for (uint64_t i = 0; i < r->count; ++i) verify_value_not_evacuated(r->values[i], "native_roots");
    }
    if (MLF_UNLIKELY(mlf_sm_active && !allow_fresh_old_value)) mlf_sm_verify_minor_slots();
    for (size_t b = 0; b < nursery_block_count; ++b) {
        uint8_t st = nursery_block_state[b];
        if (!allow_fresh_old_value && b >= nursery_max_nonfree_block && st != BLOCK_FREE) {
            fprintf(stderr, "MLF_GC_VERIFY FAIL: non-free block %zu >= max_nonfree %zu (state=%u)\n",
                    b, nursery_max_nonfree_block, (unsigned)st);
            abort();
        }
        if (st != BLOCK_PINNED && st != BLOCK_TENURED) continue;
        char *start = nursery_block_start(b);
        const uint64_t *sbits = nursery_block_start_bits(b);
        for (size_t w = 0; w < nursery_words_per_block; ++w) {
            uint64_t bits = sbits[w];
            while (bits) {
                unsigned bit = mlf_ctz64(bits);
                bits &= bits - 1u;
                size_t granule = (w << 6) + bit;
                char *obj = start + (granule << MLF_NURSERY_GRANULE_SHIFT);
                uint64_t w0 = nursery_read_u64(obj);
                if ((uint32_t)(w0 >> 32) == FWD_TAG) {
                    fprintf(stderr, "MLF_GC_VERIFY FAIL: pinned/tenured object %p was forwarded!\n", (void *)obj);
                    abort();
                }
            }
        }
    }
}

static inline void nursery_save_active_block(void) {
    if (nursery_active_idx != SIZE_MAX) {
        size_t used = nursery_active_bytes();
        nursery_blocks[nursery_active_idx] = (NurseryBlock){(uint16_t)used, 0};
        nursery_stats.nursery_alloc_bytes += used;
    }
}

static inline void nursery_close_active_block(void) {
    nursery_save_active_block();
    nursery_active_idx = SIZE_MAX;
    mlf_nursery_fast.cursor = NULL;
    mlf_nursery_fast.limit = NULL;
    mlf_nursery_fast.block_start = NULL;
    mlf_nursery_fast.start_bits = NULL;
}

/* A selector may inspect a payload only when we can bound its allocation.
 * A retained start proves just the header is readable. After partial pinning,
 * the original start map is lost even when the block is evacuated again. */
static size_t selector_extent(const void *raw, int minor) {
    uintptr_t addr = (uintptr_t)raw;
    if (!in_nursery(raw)) {
        int large = old_dir_lookup(addr) == OLD_DIR_LARGE;
        if ((large && old_large_index_dirty) || !old_is_live_obj_ptr(raw)) return 0;
        return old_obj_slot_size(raw, large);
    }
    if (!minor) return 0;
    size_t b = nursery_block_index(raw);
    uint8_t state = nursery_block_state[b];
    if (state != BLOCK_EVACUATED && state != BLOCK_PINNED && state != BLOCK_TENURED) return 0;
    size_t used = nursery_blocks[b].used_bytes;
    size_t off = addr - (uintptr_t)nursery_block_start(b);
    if (off >= used || used - off < sizeof(uint64_t)) return 0;
    size_t g = off >> MLF_NURSERY_GRANULE_SHIFT;
    size_t w = g >> 6;
    const uint64_t *map = nursery_block_start_bits(b);
    uint64_t bit = UINT64_C(1) << (g & 63u);
    if (!(map[w] & bit)) return 0;
    if (state != BLOCK_EVACUATED) return sizeof(uint64_t);
    if (nursery_blocks[b].pin_streak) return 0;

    uint64_t later = map[w] & ~(bit | (bit - 1u));
    while (!later && ++w < nursery_words_per_block) later = map[w];
    if (later) {
        size_t end = ((w << 6) + mlf_ctz64(later)) << MLF_NURSERY_GRANULE_SHIFT;
        if (end < used) used = end;
    }
    return used - off;
}

static inline int selector_candidate(uint64_t w0) {
    /* Neither packed arity nor a BUSY transition confers permission. */
    return (Tag)(uint8_t)w0 == THUNK && (w0 & 0x8000u);
}

/* Phase 1B: pure field projections. A NULL result means use the original
 * edge. Never force, allocate, rewrite a selector or publish a forwarding
 * pointer here. The field may still need ordinary evacuation or marking. */
static MLF_NOINLINE MLF_COLD MlfValue *selector_field(MlfValue *v, const void *parent, int minor) {
    if (!parent || in_nursery(parent)) return NULL;
    uintptr_t p = (uintptr_t)parent;
    for (size_t i = 0; i < static_root_count; ++i) {
        uintptr_t lo = (uintptr_t)static_root_ranges[i].low;
        if (p < (uintptr_t)static_root_ranges[i].high &&
            (p >= lo || lo - p < sizeof(MlfValue *))) return NULL;
    }
    /* A heap value slot can itself be registered as an exact root. */
    for (const MlfRoots *r = native_roots; r; r = r->previous) {
        uintptr_t lo = (uintptr_t)r->values;
        if (p >= lo && (p - lo) / sizeof(MlfValue *) < r->count) return NULL;
    }

    enum { LIMIT = 8 };
    const void *seen[3 * LIMIT];
    unsigned selectors = 0, indirects = 0, forwards = 0, nseen = 0;
    int index = -1;  /* >= 0 while resolving the scrutinee */
    while (v) {
        if (is_immediate(v)) return index < 0 ? v : NULL;
        const char *raw = (const char *)mlf_untag_const(v);
        size_t bytes = selector_extent(raw, minor);
        if (bytes < 8u) return NULL;
        uint64_t w0 = nursery_read_u64(raw);
        Tag tag = (Tag)(uint8_t)w0;
        if (w0 >> 63) {
            if (w0 != ((uint64_t)FWD_TAG << 32) || !in_nursery(raw) ||
                bytes < 16u || ++forwards > LIMIT) return NULL;
            v = (MlfValue *)nursery_read_ptr(raw + 8);
        } else if (is_whnf_fast(v) != (tag >= CLOSURE) || tag <= BUSY ||
                   tag > IO_ACTION3 || tag == CONSTRUCTOR_2_RESERVED ||
                   tag == ST_ACTION_RESERVED) {
            return NULL;
        } else if (tag == INDIRECT) {
            if (bytes < 16u || ++indirects > LIMIT) return NULL;
            v = (MlfValue *)nursery_read_ptr(raw + 8);
        } else if (index >= 0) {
            uint64_t count;
            size_t header;
            if (tag == CONSTRUCTOR_PACKED) {
                count = mlf_packed_ctor_arity_from_w0(w0);
                header = 8u;
            } else if (tag == CONSTRUCTOR_WIDE && !(w0 & 0xff00u) && bytes >= 16u) {
                count = nursery_read_u64(raw + 8);
                if (count < 256u) return NULL;
                header = 16u;
            } else {
                return NULL;
            }
            if ((unsigned)index >= count || count > (bytes - header) / 8u) return NULL;
            v = (MlfValue *)nursery_read_ptr(raw + header + 8u * (unsigned)index);
            index = -1;
            continue;  /* Different selectors may project the same record. */
        } else if (selector_candidate(w0)) {
            /* Require aux == 1, zero pad and reserved bit 6 clear. */
            if ((w0 & ~UINT64_C(0x3f00)) != UINT64_C(0x18003) ||
                bytes < 24u || ++selectors > LIMIT) return NULL;
            MlfCode code;
            memcpy(&code, raw + 8, sizeof code);
            if (!code) return NULL;
            index = (int)((w0 >> 8) & 63u);
            v = (MlfValue *)nursery_read_ptr(raw + 16);
        } else {
            return v;  /* Preserve the field's exact (possibly lazy) handle. */
        }
        for (unsigned i = 0; i < nseen; ++i)
            if (seen[i] == raw) return NULL;
        seen[nseen++] = raw;
    }
    return NULL;
}

/* An earlier occurrence of this slot may already have selected a field.
 * Even a later ordinary alias forwarding S must not undo that choice. */
static inline int work_slot_changed(uintptr_t tagged, MlfValue **slot, MlfValue *target) {
    if (!(tagged & WORK_SELECTOR) || *slot == target) return 0;
    if ((tagged & WORK_OLD_OWNER) && is_pinned_nursery_ptr(*slot))
        remset_push_vec(&remset_next, (void *)slot, slot);
    return 1;
}

typedef struct IndDeferred {
    MlfObj *ind_raw;
    uintptr_t slot_tagged;
    MlfValue *target;
} IndDeferred;

/* Prefetch a small batch of nursery headers. Copy the tasks locally by value
 * and commit the popped count before processing any item, because tracing
 * children can push to and reallocate evac_worklist. Defer single-hop
 * INDIRECT -> movable nursery WHNF targets to prefetch their target headers
 * before chasing them, re-reading both source and target headers on consume. */
static MLF_NOINLINE MLF_HOT void drain_evac_worklist(void) {
    enum { BATCH_SIZE = 32 };
    while (evac_worklist.count) {
        WorkItem batch[BATCH_SIZE];
        IndDeferred ind_buf[BATCH_SIZE];
        size_t avail = evac_worklist.count;
        size_t n = avail < BATCH_SIZE ? avail : BATCH_SIZE;
        size_t base = avail - n;
        for (size_t i = 0; i < n; ++i) {
            WorkItem e = evac_worklist.data[avail - 1u - i];
            batch[i] = e;
            MLF_PREFETCH_R(mlf_untag(e.target));
        }
        evac_worklist.count = base;
        size_t ind_n = 0u;
        for (size_t i = 0; i < n; ++i) {
            WorkItem e = batch[i];
            MlfValue **slot = (MlfValue **)(e.slot_tagged & ~(uintptr_t)3u);
            int has_owner = (int)(e.slot_tagged & WORK_OLD_OWNER);
            if (MLF_UNLIKELY(work_slot_changed(e.slot_tagged, slot, e.target))) continue;
            MlfObj *raw = mlf_untag(e.target);
            uint64_t w0 = nursery_read_u64(raw);
            if (MLF_UNLIKELY((int64_t)w0 < 0)) {
                if ((uint32_t)(w0 >> 32) != FWD_TAG) {
                    nursery_corrupt_value_fail(w0, e.target, raw);
                }
                MlfValue *canon = (MlfValue *)nursery_read_ptr((const char *)raw + 8);
                *slot = canon;
                if (MLF_UNLIKELY(has_owner && is_pinned_nursery_ptr(canon)))
                    remset_push_vec(&remset_next, (void *)slot, slot);
                continue;
            }
            if ((Tag)(uint8_t)w0 == INDIRECT) {
                MlfValue *cur = raw->as.indirect;
                if (cur && cur != e.target) {
                    if (!is_nursery_ptr(cur)) {
                        nursery_write_u64(raw, (uint64_t)FWD_TAG << 32);
                        nursery_write_ptr((char *)raw + 8, cur);
                        *slot = cur;
                        continue;
                    }
                    if (((uintptr_t)cur & 15u) == 8u) {
                        uint8_t cst = nursery_block_state[nursery_block_index(cur)];
                        if (MLF_UNLIKELY(cst == BLOCK_FREE || cst == BLOCK_ACTIVE)) {
                            nursery_corrupt_value_fail(w0, cur, raw);
                        }
                        if (cst == BLOCK_EVACUATED || (cst == BLOCK_PINNED && !nursery_stays(cur, cst))) {
                            MlfObj *craw = mlf_untag(cur);
                            if (MLF_UNLIKELY(craw == raw)) nursery_corrupt_value_fail(w0, cur, craw);
                            MLF_PREFETCH_R(craw);
                            ind_buf[ind_n++] = (IndDeferred){raw, e.slot_tagged, cur};
                            continue;
                        }
                    }
                }
                MlfValue *nv = evacuate_nursery_slow(e.target, raw, w0);
                *slot = nv;
                if (MLF_UNLIKELY(has_owner && is_pinned_nursery_ptr(nv)))
                    remset_push_vec(&remset_next, (void *)slot, slot);
            } else {
                if (MLF_UNLIKELY(selector_candidate(w0)) && (e.slot_tagged & WORK_SELECTOR)) {
                    MlfValue *field = selector_field(e.target, slot, 1);
                    if (field) {
                        MlfValue *nv = evacuate_value_ptr(field);
                        *slot = nv;
                        if (has_owner && is_pinned_nursery_ptr(nv))
                            remset_push_vec(&remset_next, (void *)slot, slot);
                        continue;
                    }
                }
                *slot = promote_direct_value(e.target, raw, w0);
            }
        }
        for (size_t k = 0; k < ind_n; ++k) {
            IndDeferred d = ind_buf[k];
            MlfValue **slot = (MlfValue **)(d.slot_tagged & ~(uintptr_t)3u);
            int has_owner = (int)(d.slot_tagged & WORK_OLD_OWNER);
            if (MLF_UNLIKELY(work_slot_changed(d.slot_tagged, slot, (MlfValue *)d.ind_raw))) continue;
            uint64_t iw0 = nursery_read_u64(d.ind_raw);
            MlfValue *canon;
            if (MLF_UNLIKELY((int64_t)iw0 < 0)) {
                if ((uint32_t)(iw0 >> 32) != FWD_TAG) {
                    nursery_corrupt_value_fail(iw0, mlf_tag_deferred(d.ind_raw), d.ind_raw);
                }
                canon = (MlfValue *)nursery_read_ptr((const char *)d.ind_raw + 8);
            } else {
                MlfObj *craw = mlf_untag(d.target);
                uint64_t cw0 = nursery_read_u64(craw);
                if (MLF_UNLIKELY((int64_t)cw0 < 0)) {
                    if ((uint32_t)(cw0 >> 32) != FWD_TAG) {
                        nursery_corrupt_value_fail(cw0, d.target, craw);
                    }
                    canon = (MlfValue *)nursery_read_ptr((const char *)craw + 8);
                } else {
                    if (MLF_UNLIKELY((Tag)(uint8_t)cw0 < CLOSURE)) {
                        nursery_corrupt_value_fail(cw0, d.target, craw);
                    }
                    canon = promote_direct_value(d.target, craw, cw0);
                }
                nursery_write_u64(d.ind_raw, (uint64_t)FWD_TAG << 32);
                nursery_write_ptr((char *)d.ind_raw + 8, canon);
            }
            *slot = canon;
            if (MLF_UNLIKELY(has_owner && is_pinned_nursery_ptr(canon)))
                remset_push_vec(&remset_next, (void *)slot, slot);
        }
    }
}

enum {
    FRESH_OLD_DENSE_PIN_LIMIT = 64u,
    FRESH_OLD_CHUNK_SLOTS = 2048u
};

/* Trace a fresh Old-Gen container with bounded worklist & remset memory.
 * Sparse pinned slots (<= 64) demote individually to remset_next and retire
 * the container (return 0); dense pinned containers (> 64) keep their single
 * FreshOld entry compressed in-place (return 1) while still evacuating all
 * movable slots in bounded <= 2048-slot chunks. */
static int trace_fresh_old_slots(void *owner, MlfValue **slots, size_t count, uintptr_t permission) {
    if (count <= FRESH_OLD_DENSE_PIN_LIMIT) {
        for (size_t j = 0; j < count; ++j) trace_slot(owner, &slots[j], permission);
        if (evac_worklist.count >= 4096u) drain_evac_worklist();
        return 0;
    }
    MlfValue **pin_buf[FRESH_OLD_DENSE_PIN_LIMIT];
    size_t pin_n = 0u;
    int dense_pinned = 0;
    for (size_t start = 0; start < count; start += FRESH_OLD_CHUNK_SLOTS) {
        size_t end = start + FRESH_OLD_CHUNK_SLOTS;
        if (end > count) end = count;
        int had_movable = 0;
        int had_pinned = 0;
        for (size_t j = start; j < end; ++j) {
            MlfValue *v = slots[j];
            if (!is_nursery_ptr(v)) continue;
            uint8_t st = nursery_block_state[nursery_block_index(v)];
            if (MLF_UNLIKELY(st != BLOCK_EVACUATED)) {
                if (MLF_UNLIKELY(st == BLOCK_FREE || st == BLOCK_ACTIVE)) {
                    nursery_corrupt_value_fail((uint64_t)st, v, mlf_untag(v));
                }
                if (nursery_stays(v, st)) {
                    if (st == BLOCK_PINNED) had_pinned = 1;
                    continue;
                }
            }
            if (MLF_UNLIKELY(evac_worklist.count == evac_worklist.cap)) grow_evac_worklist();
            evac_worklist.data[evac_worklist.count++] = (WorkItem){(uintptr_t)&slots[j] | permission, v};
            had_movable = 1;
        }
        if (had_movable) drain_evac_worklist();
        if ((had_pinned || had_movable) && !dense_pinned) {
            for (size_t j = start; j < end; ++j) {
                if (is_pinned_nursery_ptr(slots[j])) {
                    if (pin_n < FRESH_OLD_DENSE_PIN_LIMIT) {
                        pin_buf[pin_n++] = &slots[j];
                    } else {
                        dense_pinned = 1;
                        break;
                    }
                }
            }
        }
    }
    if (dense_pinned) return 1;
    for (size_t k = 0; k < pin_n; ++k) {
        remset_push_vec(&remset_next, owner, pin_buf[k]);
    }
    return 0;
}

static MLF_NOINLINE void nursery_minor_gc_impl(int suppress_major) {
    uintptr_t caller_rbp = 0u;
    uintptr_t caller_rbp_mask = 0u;
    if (MLF_UNLIKELY(nursery_test_rbp_override)) {
        caller_rbp = nursery_test_rbp_masked;
        caller_rbp_mask = nursery_test_rbp_mask;
    } else {
        MLF_CAPTURE_X86_64_RBP(caller_rbp);
    }
    mlf_sm_ensure_loaded();
    double t0 = nursery_stats_enabled ? nursery_now_ms() : 0.0;

    nursery_in_gc = 1;
    old_in_nursery_gc = 1;
    nursery_old_bytes_since_minor = 0;
    nursery_close_active_block();

    /* Only blocks in [0..scan_limit) can be non-FREE: every block >= max(next_free_scan,
     * max_nonfree_block) is guaranteed BLOCK_FREE. Eliminates O(nursery_block_count) empty
     * scans on frequent BigInt/old-alloc flushes (e.g. pidigits). */
    size_t scan_limit = (nursery_next_free_scan > nursery_max_nonfree_block)
        ? nursery_next_free_scan : nursery_max_nonfree_block;
    if (scan_limit > nursery_block_count) scan_limit = nursery_block_count;

    /* Transition transient PINNED blocks back to ACTIVE via sparse kept list
     * so stack scan re-evaluates pin status without scanning all 65,536 blocks.
     * BLOCK_TENURED blocks are permanent and NEVER transitioned or moved. */
    size_t prev_pinned = 0;
    for (size_t k = 0; k < nursery_kept_count; ++k) {
        size_t idx = (size_t)nursery_kept_blocks[k].idx;
        if (nursery_block_state[idx] == BLOCK_PINNED) {
            nursery_block_state[idx] = BLOCK_ACTIVE;
            ++prev_pinned;
        }
    }
    size_t occupied_blocks = nursery_alloc_blocks_since_gc + prev_pinned;
    nursery_alloc_blocks_since_gc = 0;

    /* Conservative C stack + register scan: pins hit ACTIVE blocks in place. */
    nursery_pin_stack(caller_rbp, caller_rbp_mask);

    size_t pinned_blocks = 0;
    nursery_kept_count = 0;
    for (size_t i = 0; i < scan_limit; ++i) {
        uint8_t st = nursery_block_state[i];
        if (st == BLOCK_ACTIVE) {
            nursery_block_state[i] = BLOCK_EVACUATED;
        } else if (st == BLOCK_PINNED) {
            NurseryBlock *b = &nursery_blocks[i];
            if (b->pin_streak < 65535u) ++b->pin_streak;
            if (b->pin_streak >= nursery_tenure_streak &&
                nursery_tenured_blocks < nursery_tenured_cap) {
                nursery_block_state[i] = BLOCK_TENURED;
                ++nursery_tenured_blocks;
                nursery_kept_push((uint32_t)i, BLOCK_TENURED);
            } else {
                /* Only these objects stay in place. Precise edges to other
                 * objects in this same block follow normal forwarding. */
                memcpy(nursery_block_start_bits(i), nursery_block_pin_bits(i),
                       nursery_words_per_block * sizeof(uint64_t));
                ++pinned_blocks;
                nursery_kept_push((uint32_t)i, BLOCK_PINNED);
            }
        } else if (st == BLOCK_TENURED) {
            nursery_kept_push((uint32_t)i, BLOCK_TENURED);
        }
    }

    remset_next.count = 0;
    remset_env_next.count = 0;
    remset_tables_next.count = 0;
    evac_worklist.count = 0;
    memset(nursery_minor_promo_count, 0, sizeof nursery_minor_promo_count);

    /* 1. Static global import roots (#148) */
    for (size_t i = 0; i < static_root_count; ++i) {
        MlfValue **p = (MlfValue **)static_root_ranges[i].low;
        MlfValue **end = (MlfValue **)static_root_ranges[i].high;
        for (; p < end; ++p) {
            trace_value_slot(NULL, p);
        }
    }

    /* 2. Active continuation stacks (inline + raw_realloc overflow) */
    for (Stack *s = active_stacks; s; s = s->next) {
        for (size_t i = 0; i < s->count; ++i) {
            trace_value_slot(NULL, &s->items[i]);
        }
    }

    /* 3. Explicit native root frames */
    for (MlfRoots *r = native_roots; r; r = r->previous) {
        for (uint64_t i = 0; i < r->count; ++i) {
            trace_value_slot(NULL, &r->values[i]);
        }
    }

    /* 3b. Exact MLF stack-map LGc slots (#495 Phase 2: evacuate & update in-place!) */
    if (MLF_UNLIKELY(mlf_sm_active)) mlf_sm_trace_minor_slots();

    /* 4. Old -> Nursery remembered slots (retain ONLY transient BLOCK_PINNED targets) */
    for (size_t i = 0; i < remset.count; ++i) {
        if (MLF_LIKELY(i + 16u < remset.count)) {
            MLF_PREFETCH_R(remset.data[i + 16u].slot);
        }
        RemSlot e = remset.data[i];
        trace_value_slot(e.owner, e.slot);
        /* Bound the initial backlog from large mutable arrays. */
        if (evac_worklist.count >= 4096u) drain_evac_worklist();
    }
    for (size_t i = 0; i < remset_env.count; ++i) {
        RemEnv e = remset_env.data[i];
        trace_env_slot(e.owner, e.slot);
    }

    /* 5. Old-Gen khash wrappers (remset_tables) */
    for (size_t i = 0; i < remset_tables.count; ++i) {
        MlfObj *table = remset_tables.data[i];
        int still_pinned = 0;
        if (table->tag == SMALL_INT_TABLE) {
            MlfSmallIntSlot *slots = table->as.small_table.slots;
            if (slots && table->as.small_table.has_heap_val) {
                uint32_t cap = table->as.small_table.mask + 1u;
                for (uint32_t it = 0u; it < cap; ++it) {
                    if (!slots[it].key) continue;
                    if (is_nursery_ptr(slots[it].val)) {
                        MlfValue *nv = evacuate_value_ptr(slots[it].val);
                        slots[it].val = nv;
                        if (is_pinned_nursery_ptr(nv)) still_pinned = 1;
                    }
                }
            }
        } else if (table->tag == INT_TABLE) {
            khash_t(mlf_int) *t = table->as.int_table;
            for (khiter_t it = kh_begin(t); it != kh_end(t); ++it) {
                if (!kh_exist(t, it)) continue;
                if (is_nursery_ptr(kh_key(t, it))) {
                    MlfValue *nk = evacuate_value_ptr(kh_key(t, it));
                    kh_key(t, it) = nk;
                    if (is_pinned_nursery_ptr(nk)) still_pinned = 1;
                }
                if (is_nursery_ptr(kh_val(t, it))) {
                    MlfValue *nv = evacuate_value_ptr(kh_val(t, it));
                    kh_val(t, it) = nv;
                    if (is_pinned_nursery_ptr(nv)) still_pinned = 1;
                }
            }
        }
        if (still_pinned) remset_tables_push_vec(&remset_tables_next, table);
    }

    /* 6. Fresh Old-Gen containers & batch-filled arrays (P0-7 + Addendum A):
     * demote sparse pinned slots individually to remset_next and compact
     * dense-pinned large containers in-place (no remset_fresh_old_next). */
    if (evac_worklist.count) drain_evac_worklist();
    size_t fresh_keep = 0u;
    for (size_t i = 0; i < remset_fresh_old.count; ++i) {
        FreshOld f = remset_fresh_old.data[i];
        switch (f.kind) {
        case FRESH_OLD_ENV: {
            MlfEnv *e = (MlfEnv *)f.owner;
            if (trace_fresh_old_slots(f.owner, e->slots, f.count, WORK_SELECTOR))
                remset_fresh_old.data[fresh_keep++] = f;
            break;
        }
        case FRESH_OLD_COMPACT_ENV: {
            MlfObj *v = (MlfObj *)f.owner;
            if (v->tag == INDIRECT) {
                trace_value_slot(f.owner, &v->as.indirect);
            } else {
                if (v->tag == BUSY) trace_value_slot(f.owner, &v->as.indirect);
                size_t n = (size_t)v->aux;
                uintptr_t permission = (v->tag == THUNK || v->tag == CLOSURE) ? WORK_SELECTOR : 0u;
                if (n > 0u && trace_fresh_old_slots(f.owner, compact_slots_ptr(v), n, permission))
                    remset_fresh_old.data[fresh_keep++] = f;
            }
            break;
        }
        case FRESH_OLD_CONSTRUCTOR_PACKED: {
            MlfObj *v = (MlfObj *)f.owner;
            if (trace_fresh_old_slots(f.owner, ctor_fields_ptr(v), f.count, WORK_SELECTOR))
                remset_fresh_old.data[fresh_keep++] = f;
            break;
        }
        case FRESH_OLD_CONSTRUCTOR_WIDE: {
            WideConstructor *wc = (WideConstructor *)f.owner;
            if (trace_fresh_old_slots(f.owner, wc->fields, f.count, WORK_SELECTOR))
                remset_fresh_old.data[fresh_keep++] = f;
            break;
        }
        case FRESH_OLD_ARRAY_CELLS: {
            MlfValue **cells = (MlfValue **)f.owner;
            if (trace_fresh_old_slots(f.owner, cells, f.count, 0u))
                remset_fresh_old.data[fresh_keep++] = f;
            break;
        }
        case FRESH_OLD_VALUE: {
            trace_value_common(f.owner, (MlfObj *)f.owner);
            break;
        }
        }
    }
    remset_fresh_old.count = fresh_keep;
    nursery_last_minor_had_dense_fresh_old = (fresh_keep != 0u);

    /* 7. Pinned & Tenured Nursery blocks: exact object walk via sparse kept list */
    for (size_t k = 0; k < nursery_kept_count; ++k) {
        size_t b = (size_t)nursery_kept_blocks[k].idx;
        char *start = nursery_block_start(b);
        const uint64_t *sbits = nursery_block_start_bits(b);
        for (size_t w = 0; w < nursery_words_per_block; ++w) {
            uint64_t bits = sbits[w];
            while (bits) {
                unsigned bit = mlf_ctz64(bits);
                bits &= bits - 1u;
                size_t granule = (w << 6) + bit;
                char *obj = start + (granule << MLF_NURSERY_GRANULE_SHIFT);
                uint64_t w0 = nursery_read_u64(obj);
                if ((uint32_t)(w0 >> 32) == ENV_STANDALONE_TAG) {
                    trace_env(NULL, (MlfEnv *)obj);
                } else if ((int64_t)w0 >= 0) {
                    trace_value_common(NULL, (MlfObj *)obj);
                }
            }
        }
    }

    /* 8. Drain reachable nursery edges before closing promotion accounting. */
    drain_evac_worklist();
    /* Batch-account fast 16/32/48/64B promotions into Old-Gen watermark & stats. */
    size_t slot_total = 0u, padding = 0u;
    for (size_t cls = 0; cls < 4u; ++cls) {
        const size_t *counts = nursery_minor_promo_count[cls];
        slot_total += (counts[0] + counts[1]) * ((cls + 1u) << 4);
        padding += counts[1] << 3;
    }
    if (slot_total != 0u) {
        old_bytes_since_gc += slot_total;
        old_stats.total_alloc_bytes += slot_total;
        nursery_stats.promoted_bytes += slot_total - padding;
        if (old_bytes_since_gc >= old_next_gc_bytes) old_major_gc_pending = 1;
    }
    /* 9. Swap double-buffered remembered sets */
    { RemSlotVec tmp = remset; remset = remset_next; remset_next = tmp; remset_next.count = 0; }
    { RemEnvVec tmp = remset_env; remset_env = remset_env_next; remset_env_next = tmp; remset_env_next.count = 0; }
    { RemTableVec tmp = remset_tables; remset_tables = remset_tables_next; remset_tables_next = tmp; remset_tables_next.count = 0; }

    /* 10. Reclaim all non-pinned EVACUATED blocks.
     * In production (nursery_verify == 0), reset nursery_block_state via single
     * memset + O(kept) restore and defer start_bits zeroing to nursery_acquire_block()
     * so Minor GC need not touch cold NurseryBlock structs outside the kept list. */
    size_t alloc_limit = (nursery_alloc_block_limit < nursery_block_count)
        ? nursery_alloc_block_limit : nursery_block_count;
    size_t usable_scan = (scan_limit < alloc_limit) ? scan_limit : alloc_limit;
    size_t free_in_scan = 0;
    size_t free_in_usable = 0;
    size_t new_max_nonfree = 0;
    if (MLF_LIKELY(nursery_verify == 0)) {
        if (scan_limit > 0u) {
            memset(nursery_block_state, BLOCK_FREE, scan_limit);
        }
        size_t kept_in_usable = 0;
        for (size_t k = 0; k < nursery_kept_count; ++k) {
            size_t idx = (size_t)nursery_kept_blocks[k].idx;
            nursery_block_state[idx] = nursery_kept_blocks[k].state;
            if (idx < usable_scan) ++kept_in_usable;
        }
        new_max_nonfree = nursery_kept_count
            ? ((size_t)nursery_kept_blocks[nursery_kept_count - 1u].idx + 1u) : 0u;
        free_in_scan = scan_limit - nursery_kept_count;
        free_in_usable = usable_scan - kept_in_usable;
    } else {
        for (size_t i = 0; i < scan_limit; ++i) {
            if (nursery_block_state[i] == BLOCK_EVACUATED) {
                nursery_blocks[i] = (NurseryBlock){0};
                nursery_block_state[i] = BLOCK_FREE;
                memset(nursery_block_start_bits(i), 0, nursery_words_per_block * sizeof(uint64_t));
                memset(nursery_block_start(i), 0xDE, nursery_block_size);
            }
            if (nursery_block_state[i] == BLOCK_FREE) {
                ++free_in_scan;
                if (i < usable_scan) ++free_in_usable;
            } else {
                new_max_nonfree = i + 1;
            }
        }
    }
    nursery_max_nonfree_block = new_max_nonfree;
    size_t free_blocks = (nursery_block_count - scan_limit) + free_in_scan;
    size_t usable_free_blocks = (alloc_limit - usable_scan) + free_in_usable;
    if (nursery_verify >= 2) nursery_try_protect_free_pages();
    nursery_next_free_scan = 0;

    /* Dynamically grow the active nursery watermark before deciding on bypass
     * (never grow when a post-init hard cap has tightened alloc_limit). */
    if (alloc_limit == nursery_block_count) {
        size_t before_grow = nursery_block_count;
        free_blocks = nursery_maybe_grow(free_blocks);
        if (nursery_block_count > before_grow) {
            alloc_limit = nursery_block_count;
            usable_free_blocks = free_blocks;
        }
    }

    /* If a deep non-tail C call stack pins >75% of usable nursery blocks (including
     * 100% saturation where usable_free_blocks == 0), amortize the O(pinned_blocks)
     * minor GC scan by temporarily routing allocations to Old-Gen for
     * clamp(usable_span / 4, 256 KiB, 16 MiB) bytes before retrying. */
    if (alloc_limit > 0u && usable_free_blocks < alloc_limit / 4u) {
        size_t usable_span = alloc_limit << nursery_block_shift;
        size_t bypass = usable_span / 4u;
        if (bypass < 256u * 1024u) bypass = 256u * 1024u;
        if (bypass > 16u * 1024u * 1024u) bypass = 16u * 1024u * 1024u;
        nursery_bypass_remaining = bypass;
        ++nursery_stats.nursery_bypass_events;
    } else {
        nursery_bypass_remaining = 0;
    }

    if (nursery_verify >= 1) nursery_verify_invariants(0);
    mlf_sm_gc_slots_reset();

    ++nursery_stats.minor_gcs;
    nursery_stats.pinned_blocks_sum += pinned_blocks;
    if (pinned_blocks > nursery_stats.pinned_blocks_max)
        nursery_stats.pinned_blocks_max = pinned_blocks;
    nursery_stats.total_blocks_sum += occupied_blocks ? occupied_blocks : nursery_block_count;
    if (nursery_stats_enabled) nursery_stats.minor_gc_ms += nursery_now_ms() - t0;

    nursery_in_gc = 0;
    old_in_nursery_gc = 0;

    if (suppress_major) return;

    if (old_major_gc_pending || old_bytes_since_gc >= old_next_gc_bytes || old_external_due()) {
        old_collect_internal();
    }
}

static MLF_NOINLINE void nursery_minor_gc(void) {
    nursery_minor_gc_impl(0);
}

/* ============================================================================
 * W4-3A Precise Old-Gen Hooks (42-Tag Tracer, P0-1 Weak-Prune, P1-1 Finalizers)
 * ============================================================================ */

static inline void old_mark_val(const MlfValue *v) {
    /* Strip only the WHNF displacement. The alignment check in
     * old_mark_obj_ptr still rejects every immediate, including nullaries. */
    old_mark_obj_ptr((const void *)((uintptr_t)v & ~(uintptr_t)8u));
}

/* Phase 1A folds bounded settled INDIRECT chains on precise mutable slots.
 * Phase 1B additionally accepts direct selector thunks on opted-in heap
 * slots only. Neither traversal forces a value or crosses into the nursery. */
static MLF_NOINLINE MlfValue *old_resolve_and_mark_deferred(MlfValue *orig,
                                                           const void *parent) {
    uintptr_t orig_raw = (uintptr_t)orig;
    uint8_t d0 = old_dir_get_slot_raw(orig_raw);
    if (d0 == OLD_DIR_NONE) return orig;

    if (d0 == OLD_DIR_CHUNK) {
        size_t off = (size_t)(orig_raw & OLD_CHUNK_MASK);
        if (off < OLD_CHUNK_HEADER_SIZE) return orig;
        OldChunkHeader *ch = (OldChunkHeader *)(orig_raw & ~(uintptr_t)OLD_CHUNK_MASK);
        if (MLF_UNLIKELY(old_verify >= 1)) {
            const OldSpanMeta *sp = &ch->spans[off >> OLD_SPAN_SHIFT];
            size_t vg = off >> OLD_GRANULE_SHIFT;
            if (sp->state == OLD_SPAN_FREE || sp->kind != OLD_SPAN_OBJ) return orig;
            if (!(ch->alloc_bits[vg >> 6] & (UINT64_C(1) << (vg & 63u)))) {
                fprintf(stderr, "MLF_GC_VERIFY FAIL: old_resolve_and_mark_deferred unallocated obj %p\n",
                        (const void *)orig_raw);
                abort();
            }
        }
        uint64_t w0 = nursery_read_u64((const void *)orig_raw);
        if ((Tag)(uint8_t)w0 != INDIRECT) {
            if (MLF_UNLIKELY(selector_candidate(w0)) && parent) {
                MlfValue *field = selector_field(orig, parent, 0);
                if (field) {
                    old_mark_val(field);
                    return field;
                }
            }
            /* Non-INDIRECT (THUNK/APPLICATION/BUSY/HOLE): mark directly without
             * touching ch->spans[] or doing a second directory lookup. */
            size_t g = off >> OLD_GRANULE_SHIFT;
            uint64_t mask = UINT64_C(1) << (g & 63u);
            uint64_t *word = &ch->mark_bits[g >> 6];
            if (!(*word & mask)) {
                *word |= mask;
                old_mark_push(orig_raw | (uintptr_t)OLD_SPAN_OBJ);
            }
            return orig;
        }
        MlfValue *next = ((const MlfObj *)orig_raw)->as.indirect;
        if (!next || next == orig || is_nursery_ptr(next)) {
            size_t g = off >> OLD_GRANULE_SHIFT;
            uint64_t mask = UINT64_C(1) << (g & 63u);
            uint64_t *word = &ch->mark_bits[g >> 6];
            if (!(*word & mask)) {
                *word |= mask;
                old_mark_push(orig_raw | (uintptr_t)OLD_SPAN_OBJ);
            }
            return orig;
        }
        if (((uintptr_t)next & 15u) != 0u) {
            /* Dominant 1-hop fast path: INDIRECT -> WHNF (base + 8) or immediate.
             * Never even touches orig's ch->mark_bits cache line! */
            ++old_stats.indirect_shortcircuits;
            old_mark_obj_ptr((const void *)((uintptr_t)next & ~(uintptr_t)8u));
            return next;
        }
        /* Multi-hop INDIRECT chain or deferred non-INDIRECT target. */
        MlfValue *cur = next;
        size_t hops = 1u;
        while (hops < 64u) {
            uintptr_t cbits = (uintptr_t)cur;
            if (!cbits || (cbits & 15u) != 0u) break;
            if (is_nursery_ptr(cur)) break;
            uint8_t cd = old_dir_get_slot_raw(cbits);
            if (cd == OLD_DIR_NONE) break;
            if (cd == OLD_DIR_CHUNK) {
                size_t coff = (size_t)(cbits & OLD_CHUNK_MASK);
                if (coff < OLD_CHUNK_HEADER_SIZE) break;
                if (MLF_UNLIKELY(old_verify >= 1)) {
                    const OldChunkHeader *cch = (const OldChunkHeader *)(cbits & ~(uintptr_t)OLD_CHUNK_MASK);
                    const OldSpanMeta *csp = &cch->spans[coff >> OLD_SPAN_SHIFT];
                    size_t cg = coff >> OLD_GRANULE_SHIFT;
                    if (csp->state == OLD_SPAN_FREE || csp->kind != OLD_SPAN_OBJ) break;
                    if (!(cch->alloc_bits[cg >> 6] & (UINT64_C(1) << (cg & 63u)))) {
                        fprintf(stderr, "MLF_GC_VERIFY FAIL: old_resolve_and_mark_deferred unallocated hop %p\n",
                                (const void *)cbits);
                        abort();
                    }
                }
            } else {
                const OldLargeHeader *hdr = old_large_find_enclosing(cbits);
                if (!hdr || hdr->kind != OLD_SPAN_OBJ ||
                    cbits != (uintptr_t)hdr + sizeof(OldLargeHeader)) break;
            }
            uint64_t cw0 = nursery_read_u64((const void *)cbits);
            Tag ctag = (Tag)(uint8_t)cw0;
            if (ctag != INDIRECT) {
                if (ctag >= CLOSURE) cur = mlf_tag_whnf_const((const MlfObj *)cbits);
                break;
            }
            MlfValue *cnext = ((const MlfObj *)cbits)->as.indirect;
            if (!cnext || cnext == cur || is_nursery_ptr(cnext)) break;
            cur = cnext;
            ++hops;
        }
        if (hops >= 64u || cur == orig) {
            size_t g = off >> OLD_GRANULE_SHIFT;
            uint64_t mask = UINT64_C(1) << (g & 63u);
            uint64_t *word = &ch->mark_bits[g >> 6];
            if (!(*word & mask)) {
                *word |= mask;
                old_mark_push(orig_raw | (uintptr_t)OLD_SPAN_OBJ);
            }
            return orig;
        }
        ++old_stats.indirect_shortcircuits;
        old_mark_val(cur);
        return cur;
    }

    /* Cold OLD_DIR_LARGE deferred object (>16 KiB compact THUNK memoized to INDIRECT). */
    OldLargeHeader *hdr0 = old_large_find_enclosing(orig_raw);
    if (!hdr0 || hdr0->kind != OLD_SPAN_OBJ ||
        orig_raw != (uintptr_t)hdr0 + sizeof(OldLargeHeader)) {
        return orig;
    }
    if ((Tag)(uint8_t)nursery_read_u64((const void *)orig_raw) != INDIRECT) {
        old_mark_large_hdr(hdr0);
        return orig;
    }
    MlfValue *cur = orig;
    size_t hops = 0u;
    while (hops < 64u) {
        uintptr_t cbits = (uintptr_t)cur;
        if (!cbits || (cbits & 15u) != 0u) break;
        if (is_nursery_ptr(cur)) break;
        uint8_t cd = (hops == 0u) ? OLD_DIR_LARGE : old_dir_get_slot_raw(cbits);
        if (cd == OLD_DIR_NONE) break;
        if (cd == OLD_DIR_CHUNK) {
            size_t coff = (size_t)(cbits & OLD_CHUNK_MASK);
            if (coff < OLD_CHUNK_HEADER_SIZE) break;
            if (MLF_UNLIKELY(old_verify >= 1)) {
                const OldChunkHeader *cch = (const OldChunkHeader *)(cbits & ~(uintptr_t)OLD_CHUNK_MASK);
                const OldSpanMeta *csp = &cch->spans[coff >> OLD_SPAN_SHIFT];
                size_t cg = coff >> OLD_GRANULE_SHIFT;
                if (csp->state == OLD_SPAN_FREE || csp->kind != OLD_SPAN_OBJ) break;
                if (!(cch->alloc_bits[cg >> 6] & (UINT64_C(1) << (cg & 63u)))) {
                    fprintf(stderr, "MLF_GC_VERIFY FAIL: old_resolve_and_mark_deferred unallocated large->chunk hop %p\n",
                            (const void *)cbits);
                    abort();
                }
            }
        } else {
            const OldLargeHeader *lh = (hops == 0u) ? hdr0 : old_large_find_enclosing(cbits);
            if (!lh || lh->kind != OLD_SPAN_OBJ ||
                cbits != (uintptr_t)lh + sizeof(OldLargeHeader)) break;
        }
        uint64_t cw0 = nursery_read_u64((const void *)cbits);
        Tag ctag = (Tag)(uint8_t)cw0;
        if (ctag != INDIRECT) {
            if (hops > 0u && ctag >= CLOSURE) cur = mlf_tag_whnf_const((const MlfObj *)cbits);
            break;
        }
        MlfValue *cnext = ((const MlfObj *)cbits)->as.indirect;
        if (!cnext || cnext == cur || is_nursery_ptr(cnext)) break;
        cur = cnext;
        ++hops;
    }
    if (hops == 0u || hops >= 64u || cur == orig) {
        old_mark_large_hdr(hdr0);
        return orig;
    }
    ++old_stats.indirect_shortcircuits;
    old_mark_val(cur);
    return cur;
}

/* Hot-path slot tracer: avoids chained __builtin_expect (see HotColdSplitting
 * note in mlf_oldgen.h). Immediates and canonical WHNF handles (bits & 15 != 0)
 * cannot be INDIRECT and pay zero extra memory loads. */
static inline void old_mark_slot(MlfValue **slot, const void *parent) {
    MlfValue *v = *slot;
    uintptr_t bits = (uintptr_t)v;
    if ((bits & 15u) == 0u) {
        if (bits) {
            MlfValue *nv = old_resolve_and_mark_deferred(v, parent);
            if (nv != v) *slot = nv;
        }
        return;
    }
    old_mark_obj_ptr((const void *)(bits & ~(uintptr_t)8u));
}

static inline void old_mark_val_slot(MlfValue **slot) {
    old_mark_slot(slot, NULL);
}

static inline void old_mark_heap_slot(MlfValue **slot) {
    old_mark_slot(slot, slot);
}

static MLF_NOINLINE void old_mark_val_slot_outline(MlfValue **slot) {
    old_mark_val_slot(slot);
}

static inline void old_store_env_slot_val(MlfEnv **slot, MlfValue *nv) {
    _Static_assert(sizeof(MlfEnv *) == sizeof(MlfValue *),
                   "MlfEnv* and MlfValue* pointer sizes must match");
    MlfEnv *repr;
    memcpy(&repr, &nv, sizeof repr);
    *slot = repr;
}

#include "mlf_stackmap.h"

static void mlf_sm_trace_minor_slots(void) {
    for (size_t i = 0u; i < mlf_sm_gc_slots.count; ++i) {
        trace_value_slot(NULL, mlf_sm_gc_slots.data[i]);
    }
}

static void mlf_sm_verify_minor_slots(void) {
    if (!nursery_in_gc) return;
    for (size_t i = 0u; i < mlf_sm_gc_slots.count; ++i) {
        verify_value_not_evacuated(*mlf_sm_gc_slots.data[i], "stackmap_lgc");
    }
}

static inline void old_mark_env_or_obj_slot(MlfEnv **slot) {
    MlfEnv *e = *slot;
    uintptr_t bits = (uintptr_t)e;
    if (!bits || (bits & 7u) != 0u) return;
    if ((bits & 15u) == 8u) {
        /* Bit-3 WHNF single-capture MlfValue* (never MlfEnv*, never INDIRECT). */
        old_mark_obj_ptr((const void *)(bits - 8u));
        return;
    }
    if (bits - old_min_addr >= old_addr_span) return;
    uint8_t d = old_dir_get_slot_raw(bits);
    if (d == OLD_DIR_CHUNK) {
        size_t off = (size_t)(bits & OLD_CHUNK_MASK);
        if (off < OLD_CHUNK_HEADER_SIZE) return;
        OldChunkHeader *ch = (OldChunkHeader *)(bits & ~(uintptr_t)OLD_CHUNK_MASK);
        const OldSpanMeta *sp = &ch->spans[off >> OLD_SPAN_SHIFT];
        if (sp->kind == OLD_SPAN_OBJ) {
            MlfValue *orig = (MlfValue *)e;
            MlfValue *nv = old_resolve_and_mark_deferred(orig, NULL);
            if (nv != orig) old_store_env_slot_val(slot, nv);
            return;
        }
        size_t g = off >> OLD_GRANULE_SHIFT;
        uint64_t mask = UINT64_C(1) << (g & 63u);
        uint64_t *word = &ch->mark_bits[g >> 6];
        if (*word & mask) return;
        *word |= mask;
        MLF_PREFETCH_R((const void *)bits);
        old_mark_push(bits | (uintptr_t)sp->kind);
    } else if (d == OLD_DIR_LARGE) {
        OldLargeHeader *hdr = old_large_find_enclosing(bits);
        if (!hdr || bits != (uintptr_t)hdr + sizeof(OldLargeHeader)) return;
        if (hdr->kind == OLD_SPAN_OBJ) {
            MlfValue *orig = (MlfValue *)e;
            MlfValue *nv = old_resolve_and_mark_deferred(orig, NULL);
            if (nv != orig) old_store_env_slot_val(slot, nv);
        } else {
            old_mark_large_hdr(hdr);
        }
    }
}

static MLF_HOT void old_trace_env_hook(void *env_ptr) {
    MlfEnv *e = (MlfEnv *)env_ptr;
    size_t n = env_count(e);
    for (size_t i = 0; i < n; ++i) {
        old_mark_heap_slot(&e->slots[i]);
    }
}

static MLF_NOINLINE void old_trace_ptr_array_hook(void *cells_ptr, size_t count) {
    MlfValue **cells = (MlfValue **)cells_ptr;
    for (size_t i = 0; i < count; ++i) {
        old_mark_val_slot(&cells[i]);
    }
}

static MLF_NOINLINE void old_mark_val_outline(const MlfValue *v) {
    old_mark_val(v);
}

static MLF_NOINLINE MLF_COLD void old_trace_obj_cold(MlfObj *v) {
    switch (v->tag) {
    case HOLE:
    case INTEGER:
    case MLF_BOOLEAN:
    case DOUBLE:
    case BIG_INTEGER:
        /* P0-4 exact 5-tag leaf whitelist */
        break;
    case BUSY: {
        /* BUSY.as.indirect is the force_spine update-stack link (never INDIRECT). */
        old_mark_val_outline(v->as.indirect);
        size_t n = (size_t)v->aux;
        if (n > 0u) {
            MlfValue **slots = compact_slots_ptr(v);
            for (size_t i = 0; i < n; ++i) old_mark_val_slot_outline(&slots[i]);
        }
        break;
    }
    case NATIVE_IO:
    case NATIVE_IO_VALUE:
        old_mark_env_or_obj_slot(&v->as.closure.env);
        break;
    case CALL_STACK:
        old_mark_val_slot_outline(&v->as.application.function);
        old_mark_val_slot_outline(&v->as.application.argument);
        break;
    case CONSTRUCTOR:
        old_mark_env_ptr(v->as.constructor.fields);
        break;
    case CONSTRUCTOR_WIDE: {
        WideConstructor *wc = (WideConstructor *)v;
        for (size_t i = 0; i < (size_t)wc->count; ++i) old_mark_heap_slot(&wc->fields[i]);
        break;
    }
    case PRIMITIVE:
    case ASYNC_ACTION:
        old_mark_env_ptr(v->as.primitive.arguments);
        break;
    case ACTION:
        old_mark_val_slot_outline(&v->as.action.first);
        old_mark_val_slot_outline(&v->as.action.second);
        break;
    case INT_ARRAY:
    case ST_ARRAY:
        old_mark_ptr_array_ptr(v->as.int_array.cells);
        break;
    case DOUBLE_ARRAY:
        old_mark_raw_leaf(v->as.double_array.cells);
        break;
    case BYTE_ARRAY:
        old_mark_raw_leaf(v->as.byte_array.cells);
        break;
    case WRITE_INT_ACTION:
    case WRITE_DOUBLE_ACTION:
    case WRITE_BYTE_ACTION:
    case PUT_BYTES_ACTION:
    case WRITE_TABLE_ACTION:
    case CRC32_ACTION:
    case IO_ACTION3:
        old_mark_val_slot_outline(&v->as.array_write.array);
        old_mark_val_slot_outline(&v->as.array_write.index);
        old_mark_val_slot_outline(&v->as.array_write.entry);
        break;
    case INT_TABLE: {
        khash_t(mlf_int) *t = v->as.int_table;
        if (t) {
            for (khiter_t it = kh_begin(t); it != kh_end(t); ++it) {
                if (kh_exist(t, it)) {
                    old_mark_val_outline(kh_key(t, it));
                    old_mark_val_outline(kh_val(t, it));
                }
            }
        }
        break;
    }
    case SMALL_INT_TABLE: {
        MlfSmallIntSlot *slots = v->as.small_table.slots;
        if (slots) {
            uint32_t cap = v->as.small_table.mask + 1u;
            if (MLF_UNLIKELY(nursery_verify >= 2)) {
                uint8_t sh = v->as.small_table.shift;
                if (cap < 8u || (cap & (cap - 1u)) != 0u ||
                    sh < 33u || sh > 61u ||
                    (UINT64_C(1) << (64u - sh)) != (uint64_t)cap ||
                    v->as.small_table.size > v->as.small_table.upper_bound ||
                    v->as.small_table.upper_bound >= cap) {
                    fprintf(stderr, "Runtime: FATAL SMALL_INT_TABLE header invariant violated\n");
                    abort();
                }
                uint32_t occupied = 0u;
                for (uint32_t it = 0u; it < cap; ++it) {
                    if (!slots[it].key) continue;
                    occupied++;
                    if (!small_integer(slots[it].key) ||
                        (!v->as.small_table.has_heap_val && !small_integer(slots[it].val))) {
                        fprintf(stderr, "Runtime: FATAL SMALL_INT_TABLE has_heap_val invariant violated\n");
                        abort();
                    }
                    if (v->as.small_table.has_heap_val) {
                        old_mark_val_outline(slots[it].val);
                    }
                }
                if (occupied != v->as.small_table.size) {
                    fprintf(stderr, "Runtime: FATAL SMALL_INT_TABLE size mismatch\n");
                    abort();
                }
            } else if (v->as.small_table.has_heap_val) {
                for (uint32_t it = 0u; it < cap; ++it) {
                    if (slots[it].key) {
                        old_mark_val_outline(slots[it].val);
                    }
                }
            }
        }
        break;
    }
    case ASYNC_SCOPE:
        old_mark_completion_ptr(v->as.async_scope);
        break;
    case COMPLETION:
        old_mark_completion_ptr(v->as.completion);
        break;
    case ASYNC_SUBSCRIPTION:
        old_mark_completion_ptr(v->as.subscription.resume);
        break;
    case IO_ERROR_VALUE:
    case IO_CATCH_FRAME:
    case IO_ASYNC_FINISH_FRAME:
    case IO_HANDLER_FRAME:
        old_mark_val_slot_outline(&v->as.indirect);
        break;
    default:
        fprintf(stderr, "Runtime: FATAL unknown tag %d in old_trace_obj_hook at %p\n",
                (int)v->tag, (void *)v);
        abort();
    }
}

static MLF_NOINLINE void old_trace_nonpacked(MlfObj *v) {
    switch (v->tag) {
    case APPLICATION:
        old_mark_val_slot(&v->as.application.function);
        old_mark_heap_slot(&v->as.application.argument);
        return;
    case INDIRECT:
        old_mark_val_slot(&v->as.indirect);
        return;
    case STRING:
        old_mark_raw_leaf(v->as.string.bytes);
        if (v->as.string.indices && v->as.string.indices != &mlf_ascii_string_indices) {
            old_mark_raw_leaf(v->as.string.indices);
        }
        return;
    case CLOSURE:
    case THUNK:
        if (v->aux) {
            MlfValue **slots = compact_slots_ptr(v);
            for (size_t i = 0, n = v->aux; i < n; ++i) old_mark_heap_slot(&slots[i]);
        } else {
            old_mark_env_or_obj_slot(&v->as.closure.env);
        }
        return;
    case CLOSURE_MULTI:
        old_mark_env_or_obj_slot(&v->as.closure_multi.env);
        return;
    case HOLE:
    case INTEGER:
    case MLF_BOOLEAN:
    case DOUBLE:
    case BIG_INTEGER:
        return;
    default:
        old_trace_obj_cold(v);
        return;
    }
}

/* Packed constructors dominate the mark stack. Let the drain loop inline
 * their entire trace while retaining one entry point for roots and overflow. */
static inline void old_trace_obj_hook(void *obj_ptr, size_t known_size, int is_large) {
    (void)known_size;
    (void)is_large;
    /* A unary packed constructor occupies only 16 bytes. Read its common
     * header without accessing members of a full-size MlfObj. */
    uint64_t w0 = nursery_read_u64(obj_ptr);
    if ((Tag)(uint8_t)w0 != CONSTRUCTOR_PACKED) {
        old_trace_nonpacked((MlfObj *)obj_ptr);
        return;
    }
    MlfValue **fields = ctor_fields_ptr((MlfObj *)obj_ptr);
    size_t n = mlf_packed_ctor_arity_from_w0(w0);
    for (size_t i = 0; i < n; ++i) old_mark_heap_slot(&fields[i]);
}

static void old_trace_completion_hook(void *ptr, uint32_t ckind) {
    mlf_sys_trace_completion(ptr, ckind);
}

static void old_trace_nursery_block(size_t b) {
    /* Direct majors can run without closing the active block first. */
    size_t used = b == nursery_active_idx ? nursery_active_bytes() : nursery_blocks[b].used_bytes;
    if (!used) return;
    char *start = nursery_block_start(b);
    const uint64_t *sbits = nursery_block_start_bits(b);
    for (size_t w = 0; w < nursery_words_per_block; ++w) {
        uint64_t bits = sbits[w];
        while (bits) {
            unsigned bit = mlf_ctz64(bits);
            bits &= bits - 1u;
            size_t off = ((w << 6) + bit) << MLF_NURSERY_GRANULE_SHIFT;
            if (off >= used) continue;
            char *obj = start + off;
            uint64_t w0 = nursery_read_u64(obj);
            if ((uint32_t)(w0 >> 32) == ENV_STANDALONE_TAG) {
                old_trace_env_hook(obj);
            } else if ((int64_t)w0 >= 0) {
                old_trace_obj_hook(obj, used - off, 0);
            }
        }
    }
}

static void old_trace_roots_hook(void) {
    /* 1. Registered static global import roots (#148) — use conservative word
     * marking via memcpy so static roots holding MlfValue*, MlfCompletion*,
     * MlfEnv*, interior +24/+32 pointers, or Large Objects are traced across
     * all 5 SpanKinds without strict-aliasing UB. */
    for (size_t i = 0; i < static_root_count; ++i) {
        const char *p = (const char *)static_root_ranges[i].low;
        const char *end = (const char *)static_root_ranges[i].high;
        for (; p + sizeof(uintptr_t) <= end; p += sizeof(uintptr_t)) {
            uintptr_t w = 0u;
            memcpy(&w, p, sizeof w);
            old_mark_conservative_word(w);
        }
    }
    /* 2. Active continuation stacks */
    for (Stack *s = active_stacks; s; s = s->next) {
        for (size_t i = 0; i < s->count; ++i) old_mark_val_slot(&s->items[i]);
    }
    /* 3. Explicit native root frames */
    for (MlfRoots *r = native_roots; r; r = r->previous) {
        for (uint64_t i = 0; i < r->count; ++i) old_mark_val_slot(&r->values[i]);
    }
    /* 4. Live Nursery blocks (ACTIVE/PINNED/TENURED): exact walk via start_bits.
     * NOTE: Do NOT trace remset* here — P0-1 weak-prunes dead owners post-mark! */
    if (nursery_enabled) {
        if (nursery_next_free_scan == 0u) {
            /* Post-Minor-GC fast path: ONLY blocks in nursery_kept_blocks are non-FREE. */
            for (size_t k = 0; k < nursery_kept_count; ++k) {
                old_trace_nursery_block(nursery_kept_blocks[k].idx);
            }
        } else {
            size_t trace_limit = (nursery_next_free_scan > nursery_max_nonfree_block)
                ? nursery_next_free_scan : nursery_max_nonfree_block;
            if (trace_limit > nursery_block_count) trace_limit = nursery_block_count;
            for (size_t b = 0; b < trace_limit; ++b) {
                uint8_t st = nursery_block_state[b];
                if (st != BLOCK_ACTIVE && st != BLOCK_PINNED && st != BLOCK_TENURED) continue;
                old_trace_nursery_block(b);
            }
        }
    }
}

/* P0-1: Weak-prune all 4 Nursery remset* vectors post-mark / pre-sweep! */
static void old_weak_prune_remsets_hook(void) {
    if (!nursery_enabled) return;
    {
        size_t keep = 0;
        for (size_t i = 0; i < remset.count; ++i) {
            if (old_owner_is_marked(remset.data[i].owner)) {
                remset.data[keep++] = remset.data[i];
            }
        }
        remset.count = keep;
    }
    {
        size_t keep = 0;
        for (size_t i = 0; i < remset_env.count; ++i) {
            if (old_owner_is_marked(remset_env.data[i].owner)) {
                remset_env.data[keep++] = remset_env.data[i];
            }
        }
        remset_env.count = keep;
    }
    {
        size_t keep = 0;
        for (size_t i = 0; i < remset_tables.count; ++i) {
            if (old_owner_is_marked(remset_tables.data[i])) {
                remset_tables.data[keep++] = remset_tables.data[i];
            }
        }
        remset_tables.count = keep;
    }
    {
        size_t keep = 0;
        for (size_t i = 0; i < remset_fresh_old.count; ++i) {
            if (old_owner_is_marked(remset_fresh_old.data[i].owner)) {
                remset_fresh_old.data[keep++] = remset_fresh_old.data[i];
            }
        }
        remset_fresh_old.count = keep;
    }
}

/* P1-1: Sweep-time v->tag dispatch safely handles SMALL_INT_TABLE -> INT_TABLE upgrades! */
static void old_finalize_obj_hook(void *obj) {
    MlfObj *v = (MlfObj *)obj;
    if (v->tag == BIG_INTEGER) {
        mpz_clear(v->as.integer);
    } else if (v->tag == SMALL_INT_TABLE) {
        small_table_destroy_slots(v);
    } else if (v->tag == INT_TABLE) {
        if (v->as.int_table) {
            kh_destroy(mlf_int, v->as.int_table);
            v->as.int_table = NULL;
        }
    }
}

static void old_verify_after_sweep_hook(void) {
    if (nursery_enabled && !nursery_in_gc) {
        nursery_verify_invariants(1);
    }
}

static void old_pre_major_gc_hook(void) {
    mlf_sm_ensure_loaded();
    if (nursery_enabled && !nursery_in_gc &&
        (nursery_active_idx != SIZE_MAX || nursery_next_free_scan > 0u)) {
        nursery_minor_gc_impl(1);
    }
}

static void old_oom_hook(const char *msg) {
    fail(msg);
}

static void oldgen_setup_hooks(int verify_level) {
    OldGenHooks hooks;
    memset(&hooks, 0, sizeof hooks);
    hooks.trace_roots = old_trace_roots_hook;
    hooks.trace_obj = old_trace_obj_hook;
    hooks.trace_env = old_trace_env_hook;
    hooks.trace_completion = old_trace_completion_hook;
    hooks.weak_prune_remsets = old_weak_prune_remsets_hook;
    hooks.finalize_obj = old_finalize_obj_hook;
    hooks.verify_after_sweep = old_verify_after_sweep_hook;
    hooks.pre_major_gc = old_pre_major_gc_hook;
    hooks.oom_fail = old_oom_hook;
    old_init(&hooks, 0u, verify_level);
    if (old_pending_max_heap_bytes > 0u &&
        (old_max_heap_bytes == 0u || old_pending_max_heap_bytes < old_max_heap_bytes)) {
        old_set_max_heap_bytes(old_pending_max_heap_bytes);
    }
}

void mlf_gc_collect(void) {
    gc_start();
    old_collect();
}

uint64_t mlf_gc_major_count(void) {
    gc_start();
    return old_stats.major_gcs;
}

size_t mlf_gc_live_bytes(void) {
    gc_start();
    return (size_t)old_stats.live_bytes;
}

size_t mlf_gc_mapped_bytes(void) {
    gc_start();
    return (size_t)old_stats.mapped_bytes;
}

int mlf_gc_is_oldgen_active(void) {
    gc_start();
    return 1;
}

size_t mlf_gc_total_alloc_bytes(void) {
    gc_start();
    return (size_t)old_stats.total_alloc_bytes;
}

size_t mlf_gc_configured_heap_bytes(void) {
    gc_start();
    size_t effective = old_initial_heap_bytes;
    if (old_max_heap_bytes > 0u && effective > old_max_heap_bytes) {
        effective = old_max_heap_bytes;
    }
    return old_stats.mapped_bytes > effective ? (size_t)old_stats.mapped_bytes : effective;
}

size_t mlf_gc_free_space_divisor(void) {
    gc_start();
    return old_free_space_divisor;
}

void mlf_gc_set_max_heap_bytes(size_t bytes) {
    old_pending_max_heap_bytes = bytes;
    if (old_initialized) {
        old_set_max_heap_bytes(bytes);
    }
    if (nursery_initialized && nursery_enabled) {
        if (bytes > 0u) {
            size_t cap_blocks = nursery_cap_blocks_for_max_heap(bytes);
            size_t old_mapped = (size_t)old_stats.mapped_bytes;
            size_t new_limit = nursery_block_count;
            /* If the tightened hard ceiling is already below the currently
             * mapped/reserved heap (Old-Gen + active nursery), sync and close
             * the active bump block (stopping both C and LLVM fast paths) and
             * block acquiring new nursery blocks, while keeping
             * nursery_block_count intact so existing live objects stay valid
             * and fully scanned by GC / VERIFY=2. */
            if (old_mapped >= bytes || old_nursery_reserved_bytes > bytes - old_mapped) {
                new_limit = 0u;
            }
            if (new_limit < nursery_alloc_block_limit) {
                nursery_close_active_block();
                if (new_limit == 0u) nursery_bypass_remaining = 0u;
            }
            nursery_alloc_block_limit = new_limit;
            size_t new_max = (cap_blocks < nursery_block_count) ? nursery_block_count : cap_blocks;
            if (new_max > nursery_reserved_max_blocks) new_max = nursery_reserved_max_blocks;
            nursery_max_blocks = new_max;
        } else {
            nursery_alloc_block_limit = nursery_block_count;
            nursery_max_blocks = nursery_reserved_max_blocks;
        }
    }
}

static int nursery_acquire_block(size_t aligned) {
    size_t alloc_limit = (nursery_alloc_block_limit < nursery_block_count)
        ? nursery_alloc_block_limit : nursery_block_count;
    /* A refill can replace the fast cursor directly. Close it before a
     * cap check or bypass; a collecting refill closes it in the minor GC. */
    if (MLF_UNLIKELY(!alloc_limit || nursery_bypass_remaining)) nursery_close_active_block();
    if (MLF_UNLIKELY(alloc_limit == 0u)) {
        if (old_would_exceed_max_heap(0u)) {
            if (old_large_pool_bytes > 0u) old_large_pool_drain_all();
            if (old_would_exceed_max_heap(0u) && !old_in_gc && !old_in_nursery_gc) {
                old_collect();
            }
            if (old_large_pool_bytes > 0u) old_large_pool_drain_all();
            if (old_would_exceed_max_heap(0u)) {
                old_oom("out of memory");
            }
        }
        /* Total mapped+reserved heap is now within old_max_heap_bytes (either
         * after an earlier explicit mlf_gc_collect() or the emergency GC above):
         * restore nursery block admission. */
        nursery_alloc_block_limit = nursery_block_count;
        alloc_limit = nursery_block_count;
    }
    if (MLF_UNLIKELY(nursery_bypass_remaining > 0)) {
        nursery_bypass_remaining = (nursery_bypass_remaining > aligned)
            ? (nursery_bypass_remaining - aligned) : 0;
        nursery_stats.nursery_bypass_bytes += (uint64_t)aligned;
        return 0;
    }
    for (size_t pass = 0; pass < 2; ++pass) {
        alloc_limit = (nursery_alloc_block_limit < nursery_block_count)
            ? nursery_alloc_block_limit : nursery_block_count;
        for (size_t i = nursery_next_free_scan; i < alloc_limit; ++i) {
            if (nursery_block_state[i] == BLOCK_FREE) {
                char *start = nursery_block_start(i);
                uint64_t *sbits = nursery_block_start_bits(i);
                nursery_ensure_block_writable(i);
                nursery_save_active_block();
                nursery_block_state[i] = BLOCK_ACTIVE;
                /* The default 8 KiB block has a fixed 64-byte start map.
                 * Let the compiler inline that clear on the refill path. */
                if (MLF_LIKELY(nursery_words_per_block == 8u)) {
                    memset(sbits, 0, 8u * sizeof(uint64_t));
                } else {
                    memset(sbits, 0, nursery_words_per_block * sizeof(uint64_t));
                }
                ++nursery_alloc_blocks_since_gc;
                nursery_active_idx = i;
                mlf_nursery_fast.cursor = start;
                mlf_nursery_fast.limit = start + nursery_block_size;
                mlf_nursery_fast.block_start = start;
                mlf_nursery_fast.start_bits = sbits;
                nursery_next_free_scan = i + 1;
                return 1;
            }
        }
        if (pass == 0) {
            nursery_minor_gc();
            if (MLF_UNLIKELY(nursery_bypass_remaining > 0)) {
                nursery_bypass_remaining = (nursery_bypass_remaining > aligned)
                    ? (nursery_bypass_remaining - aligned) : 0;
                nursery_stats.nursery_bypass_bytes += (uint64_t)aligned;
                return 0;
            }
        }
    }
    {
        size_t usable_span = alloc_limit << nursery_block_shift;
        size_t bypass = usable_span / 4u;
        if (bypass < 256u * 1024u) bypass = 256u * 1024u;
        if (bypass > 16u * 1024u * 1024u) bypass = 16u * 1024u * 1024u;
        nursery_bypass_remaining = (bypass > aligned) ? (bypass - aligned) : 0;
        ++nursery_stats.nursery_bypass_events;
        nursery_stats.nursery_bypass_bytes += (uint64_t)aligned;
    }
    ++nursery_stats.nursery_pin_fallbacks;
    return 0;
}

/* Uninitialized nursery bump allocator for callers that immediately write
 * every payload word. Strictly clears the trailing 8 bytes of the 16B-aligned
 * granule (D13 Iron Rule: prevents 24B objects from carrying stale +24 bytes
 * that trace_value_common could mistake for ENV_EMBEDDED_TAG under VERIFY=1/2).
 * Use mlf_nursery_fast.{block_start,start_bits} directly. Save the used
 * byte count only on block close. */
static inline void *nursery_try_bump_inline(size_t aligned) {
    char *p = mlf_nursery_fast.cursor;
    if (MLF_UNLIKELY(!p)) return NULL;
    uintptr_t p_addr = (uintptr_t)p;
    uintptr_t l_addr = (uintptr_t)mlf_nursery_fast.limit;
    if (MLF_UNLIKELY(p_addr > l_addr || aligned > l_addr - p_addr)) return NULL;
    mlf_nursery_fast.cursor = p + aligned;
    size_t granule = (size_t)(p_addr - (uintptr_t)mlf_nursery_fast.block_start) >> MLF_NURSERY_GRANULE_SHIFT;
    mlf_nursery_fast.start_bits[granule >> 6] |= (uint64_t)1u << (granule & 63u);
    return p;
}

static inline void nursery_zero_small(void *p, size_t aligned) {
    if (MLF_LIKELY(aligned >= 16u && aligned <= 128u && (aligned & 15u) == 0u)) {
        char *c = (char *)p;
        nursery_write_u64(c + 0u, 0u); nursery_write_u64(c + 8u, 0u);
        if (aligned >= 32u) { nursery_write_u64(c + 16u, 0u); nursery_write_u64(c + 24u, 0u); }
        if (aligned >= 48u) { nursery_write_u64(c + 32u, 0u); nursery_write_u64(c + 40u, 0u); }
        if (aligned >= 64u) { nursery_write_u64(c + 48u, 0u); nursery_write_u64(c + 56u, 0u); }
        if (aligned >= 80u) { nursery_write_u64(c + 64u, 0u); nursery_write_u64(c + 72u, 0u); }
        if (aligned >= 96u) { nursery_write_u64(c + 80u, 0u); nursery_write_u64(c + 88u, 0u); }
        if (aligned >= 112u) { nursery_write_u64(c + 96u, 0u); nursery_write_u64(c + 104u, 0u); }
        if (aligned == 128u) { nursery_write_u64(c + 112u, 0u); nursery_write_u64(c + 120u, 0u); }
        return;
    }
    memset(p, 0, aligned);
}

static inline void *nursery_alloc_uninit(size_t size) {
    if (MLF_UNLIKELY(!nursery_initialized)) gc_start();
    if (MLF_UNLIKELY(!nursery_enabled)) return NULL;
    size_t aligned = (size + 15u) & ~(size_t)15u;
    if (aligned < 16u) aligned = 16u;
    char *p = (char *)nursery_try_bump_inline(aligned);
    if (MLF_UNLIKELY(!p)) {
        if (!nursery_acquire_block(aligned)) return NULL;
        p = (char *)nursery_try_bump_inline(aligned);
        if (MLF_UNLIKELY(!p)) return NULL;
    }
    nursery_write_u64(p + aligned - 8u, 0u);
    return p;
}

static void *nursery_alloc(size_t size) {
    if (MLF_UNLIKELY(!nursery_initialized)) gc_start();
    if (MLF_UNLIKELY(!nursery_enabled)) return NULL;
    size_t aligned = (size + 15u) & ~(size_t)15u;
    if (aligned < 16u) aligned = 16u;
    void *p = nursery_try_bump_inline(aligned);
    if (MLF_UNLIKELY(!p)) {
        if (!nursery_acquire_block(aligned)) return NULL;
        p = nursery_try_bump_inline(aligned);
        if (MLF_UNLIKELY(!p)) return NULL;
    }
    nursery_zero_small(p, aligned);
    return p;
}

#define MLF_STRING_INLINE_MAX 256u
#define MLF_BYTE_ARRAY_INLINE_MAX 256u

static inline void *nursery_alloc_inline_bytes(size_t payload_bytes) {
    if (MLF_UNLIKELY(!nursery_initialized)) gc_start();
    if (MLF_UNLIKELY(!nursery_enabled)) return NULL;
    size_t total = sizeof(MlfObj) + payload_bytes;
    size_t aligned = (total + 15u) & ~(size_t)15u;
    if (MLF_UNLIKELY(aligned > nursery_max_obj)) return NULL;
    char *p = (char *)nursery_try_bump_inline(aligned);
    if (MLF_UNLIKELY(!p)) {
        if (!nursery_acquire_block(aligned)) return NULL;
        p = (char *)nursery_try_bump_inline(aligned);
        if (MLF_UNLIKELY(!p)) return NULL;
    }
    /* Caller initializes all 4 MlfObj header words + payload bytes [0..payload_bytes);
     * zero the final 16B granule directly with two 64-bit stores (eliminating
     * variable-length memset -> DYLD-STUB$$bzero on every inline allocation). */
    nursery_write_u64(p + aligned - 16u, 0u);
    nursery_write_u64(p + aligned - 8u, 0u);
    return p;
}

static inline void *nursery_alloc_string_inline(size_t len) {
    return nursery_alloc_inline_bytes(len + 1u);
}

/* Deterministic test hooks for C-level poison/pinning verification suites. */

/* The native nursery suite has no managed roots before main. As in
 * runtime_oldgen.c, exclude stale loader words above the suite's frame.
 * Ignore an ASan fake-stack marker outside the real stack bounds. */
void mlf_nursery_limit_stack_for_test(void *main_frame) {
    uintptr_t bound = (uintptr_t)main_frame;
    if (nursery_enabled && old_stack_low && bound > old_stack_low &&
        bound < (uintptr_t)nursery_stack_bottom) {
        nursery_stack_bottom = main_frame;
    }
}

uint64_t mlf_nursery_promoted_bytes_for_test(void) {
    gc_start();
    return nursery_stats.promoted_bytes;
}

void mlf_nursery_collect_for_test(void) {
    gc_start();
    if (nursery_enabled) nursery_minor_gc();
}

void mlf_nursery_collect_with_masked_rbp_for_test(uintptr_t masked_rbp, uintptr_t mask) {
    gc_start();
    if (!nursery_enabled) return;
    nursery_test_rbp_masked = masked_rbp;
    nursery_test_rbp_mask = mask;
    nursery_test_rbp_override = 1;
    nursery_minor_gc();
    nursery_test_rbp_override = 0;
    nursery_test_rbp_masked = 0u;
    nursery_test_rbp_mask = 0u;
}

void mlf_nursery_geometry_for_test(size_t *out_block_size, size_t *out_os_page_size,
                                   size_t *out_protect_unit, int *out_verify) {
    gc_start();
    if (out_block_size) *out_block_size = nursery_block_size;
    if (out_os_page_size) *out_os_page_size = nursery_os_page_size;
    if (out_protect_unit) *out_protect_unit = nursery_protect_unit;
    if (out_verify) *out_verify = nursery_verify;
}

void mlf_nursery_remset_stats_for_test(size_t *out_remset_count,
                                       size_t *out_fresh_old_count,
                                       size_t *out_worklist_cap,
                                       size_t *out_max_obj) {
    gc_start();
    if (out_remset_count) *out_remset_count = remset.count;
    if (out_fresh_old_count) *out_fresh_old_count = remset_fresh_old.count;
    if (out_worklist_cap) *out_worklist_cap = evac_worklist.cap;
    if (out_max_obj) *out_max_obj = nursery_max_obj;
}

void mlf_nursery_grow_for_test(size_t target_blocks) {
    gc_start();
    if (nursery_enabled) nursery_grow_to(target_blocks);
}

uintptr_t mlf_nursery_align_base_for_test(uintptr_t raw_base, size_t alloc_size,
                                          size_t max_span, size_t protect_unit) {
    return nursery_align_base_skip_low64k(raw_base, alloc_size, max_span, protect_unit);
}

void mlf_oldgen_set_mark_hard_cap_for_test(size_t cap) {
    gc_start();
    old_mark_hard_cap = cap;
    if (cap > 0u && old_mark_cap > cap) {
        old_sys_free(old_mark_stack);
        old_mark_stack = NULL;
        old_mark_cap = 0u;
    }
}

uint64_t mlf_oldgen_mark_overflows_for_test(void) {
    gc_start();
    return old_stats.mark_overflows;
}

void mlf_oldgen_collect_no_pre_minor_for_test(void) {
    gc_start();
    mlf_sm_ensure_loaded();
    old_collect_internal();
}

static void push(Stack *stack, MlfValue *item) {
    if (stack->count == stack->capacity) {
        if (!stack->items) {
            stack->next = active_stacks;
            active_stacks = stack;
            stack->items = stack->inline_items;
            stack->capacity = MLF_STACK_INLINE_CAP;
            nursery_note_stack_inline();
        } else if (stack->items == stack->inline_items) {
            size_t capacity = 64;
            MlfValue **items = (MlfValue **)raw_malloc(capacity * sizeof(MlfValue *));
            if (!items) fail("out of memory");
            memcpy(items, stack->inline_items, stack->count * sizeof(MlfValue *));
            memset(stack->inline_items, 0, sizeof(stack->inline_items));
            stack->items = items;
            stack->capacity = capacity;
            nursery_note_stack_overflow();
        } else {
            size_t capacity = stack->capacity * 2;
            if (capacity < stack->capacity || capacity > SIZE_MAX / sizeof(MlfValue *)) fail("stack too large");
            MlfValue **items = (MlfValue **)raw_realloc(stack->items, capacity * sizeof(MlfValue *));
            if (!items) fail("out of memory");
            stack->items = items;
            stack->capacity = capacity;
        }
    }
    stack->items[stack->count++] = item;
}

static void release_stack(Stack *stack) {
    if (!stack->items) return;
    Stack **cursor = &active_stacks;
    while (*cursor && *cursor != stack) cursor = &(*cursor)->next;
    if (*cursor) *cursor = stack->next;
    if (stack->items != stack->inline_items) raw_free(stack->items);
    stack->next = NULL;
    stack->items = NULL;
    stack->count = 0;
    stack->capacity = 0;
}

static inline size_t value_alloc_size(Tag tag) {
    switch (tag) {
    case CONSTRUCTOR_PACKED:
        return 16u;
    case HOLE: case BUSY: case INDIRECT: case THUNK: case APPLICATION:
    case CLOSURE: case INTEGER: case BIG_INTEGER: case DOUBLE: case PRIMITIVE: case NATIVE_IO: case NATIVE_IO_VALUE:
    case INT_ARRAY: case DOUBLE_ARRAY: case BYTE_ARRAY:
    case INT_TABLE: case ST_ARRAY:
    case ASYNC_SCOPE: case COMPLETION: case ASYNC_SUBSCRIPTION: case ASYNC_ACTION:
        return offsetof(MlfObj, as) + 2 * sizeof(void *);
    default:
        return sizeof(MlfObj);
    }
}

static inline int tag_nursery_eligible(Tag tag) {
    switch (tag) {
    case INTEGER: case MLF_BOOLEAN: case DOUBLE: case BIG_INTEGER:
    case INT_ARRAY: case DOUBLE_ARRAY: case BYTE_ARRAY: case ST_ARRAY:
    case INT_TABLE: case SMALL_INT_TABLE:
    case ASYNC_SCOPE: case COMPLETION: case ASYNC_SUBSCRIPTION:
        return 0;
    default:
        return 1;
    }
}

static MLF_NOINLINE MLF_COLD MlfObj *value_uninit_slow(Tag tag) {
    if (MLF_UNLIKELY(!nursery_initialized)) gc_start();
    size_t sz = value_alloc_size(tag);
    MlfObj *result = NULL;
    int eligible = nursery_enabled && tag_nursery_eligible(tag);
    if (eligible) {
        result = (MlfObj *)nursery_alloc_uninit(sz);
    }
    if (!result) {
        result = (MlfObj *)allocate_obj(sz);
        if (eligible) nursery_register_fresh_old(result, FRESH_OLD_VALUE, 0);
    }
    nursery_write_u64(result, (uint64_t)(uint32_t)tag);
    return result;
}

static inline MlfObj *value_uninit(Tag tag) {
    if (MLF_LIKELY(tag_nursery_eligible(tag))) {
        char *p = (char *)nursery_try_bump_inline(32u);
        if (MLF_LIKELY(p != NULL)) {
            nursery_write_u64(p + 24u, 0u);
            nursery_write_u64(p, (uint64_t)(uint32_t)tag);
            return (MlfObj *)p;
        }
    }
    return value_uninit_slow(tag);
}

static MlfObj *value(Tag tag) {
    if (MLF_UNLIKELY(!nursery_initialized)) gc_start();
    size_t sz = value_alloc_size(tag);
    MlfObj *result = NULL;
    int eligible = nursery_enabled && tag_nursery_eligible(tag);
    if (eligible) {
        result = (MlfObj *)nursery_alloc(sz);
    }
    if (!result) {
        result = (MlfObj *)allocate_obj(sz);
        if (eligible) nursery_register_fresh_old(result, FRESH_OLD_VALUE, 0);
    }
    nursery_write_u64(result, (uint64_t)(uint8_t)tag);
    return result;
}

/* Used by the empty argument field of immutable generated primitives. */
_Static_assert(PRIMITIVE == 10 && sizeof(Primitive) == 4 &&
               offsetof(MlfObj, as.primitive.identity) == 8 &&
               offsetof(MlfObj, as.primitive.arguments) == 16, "primitive constant ABI");
MLF_ALIGNAS(16) MlfEnv mlf_static_empty_env = { ((size_t)ENV_STANDALONE_TAG << 32) };

static inline MlfEnv *env_new_uninit(size_t count) {
    if (!count) return &mlf_static_empty_env;
    if (MLF_UNLIKELY(!nursery_initialized)) gc_start();
    if (count > UINT32_MAX || count > (SIZE_MAX - sizeof(MlfEnv)) / sizeof(MlfValue *))
        fail("environment too large");
    size_t sz = sizeof(MlfEnv) + count * sizeof(MlfValue *);
    MlfEnv *env = NULL;
    if (nursery_enabled && sz <= nursery_max_obj) {
        env = (MlfEnv *)nursery_alloc_uninit(sz);
    }
    if (!env) {
        env = (MlfEnv *)allocate_env(sz);
        if (nursery_enabled) nursery_register_fresh_old(env, FRESH_OLD_ENV, count);
    }
    env->count = env_make_count(ENV_STANDALONE_TAG, count);
    return env;
}

MlfEnv *mlf_env_new(uint64_t count) {
    if (!count) return &mlf_static_empty_env;
    if (MLF_UNLIKELY(!nursery_initialized)) gc_start();
    if (count > UINT32_MAX || count > (SIZE_MAX - sizeof(MlfEnv)) / sizeof(MlfValue *))
        fail("environment too large");
    size_t sz = sizeof(MlfEnv) + (size_t)count * sizeof(MlfValue *);
    MlfEnv *env = NULL;
    if (nursery_enabled && sz <= nursery_max_obj) {
        if (count <= 3u) {
            /* The bump allocator clears the final word, including slot 0
             * at count 1 and slot 2 at count 3. Both larger shapes still
             * need the first two slots cleared before any safepoint. */
            env = (MlfEnv *)nursery_alloc_uninit(sz);
            if (env && count > 1u) {
                env->slots[0] = NULL;
                env->slots[1] = NULL;
            }
        } else {
            env = (MlfEnv *)nursery_alloc(sz);
        }
    }
    if (!env) {
        env = (MlfEnv *)allocate_env(sz);
        if (nursery_enabled) nursery_register_fresh_old(env, FRESH_OLD_ENV, (size_t)count);
    }
    env->count = env_make_count(ENV_STANDALONE_TAG, (size_t)count);
    return env;
}

void mlf_env_set(MlfEnv *env, uint64_t index, MlfValue *entry) {
    if (!env || index >= env_count(env) || !entry) fail("invalid environment write");
    env->slots[index] = entry;
    mlf_wb_slot(env, &env->slots[index], entry);
}

MlfValue *mlf_env_get(MlfEnv *env, uint64_t index) {
    if (!env || index >= env_count(env) || !env->slots[index]) fail("invalid environment read");
    return env->slots[index];
}

static MlfValue *code_value(Tag tag, MlfCode code, MlfEnv *env) {
    if (!code) fail("missing native code");
    MlfObj *result = value_uninit(tag);
    result->as.closure.code = code;
    result->as.closure.env = env;
    return (tag >= CLOSURE) ? mlf_tag_whnf(result) : mlf_tag_deferred(result);
}

/* ABI v10 compact THUNK/CLOSURE allocation: 8B packed header (aux = count) +
 * 8B code pointer + count * 8B inline capture slots starting at offset 16.
 * Invoked with pseudo-env = (MlfEnv *)((char *)obj + 8) so env->slots[i]
 * maps directly to offset 16 + 8*i without modifying generated callbacks. */
static MlfObj *alloc_compact_code_value(Tag tag, MlfCode code, uint64_t count) {
    if (MLF_UNLIKELY(!nursery_initialized)) gc_start();
    if (count > UINT16_MAX || count > (SIZE_MAX - 16u) / sizeof(MlfValue *))
        fail("environment too large");
    _Static_assert(THUNK == 3 && CLOSURE == 5 && offsetof(MlfObj, as.closure.code) == 8 && offsetof(MlfObj, as.closure.env) == 16 && sizeof(MlfEnv) == 8, "compact inline closure/thunk ABI");
    size_t size = 16u + (size_t)count * sizeof(MlfValue *);
    MlfObj *result = NULL;
    if (nursery_enabled && size <= nursery_max_obj) {
        result = (MlfObj *)nursery_alloc(size);
    }
    if (!result) {
        result = (MlfObj *)allocate_obj(size);
        if (nursery_enabled) nursery_register_fresh_old(result, FRESH_OLD_COMPACT_ENV, (size_t)count);
    }
    nursery_write_u64(result, mlf_pack_obj_header(tag, (uint16_t)count));
    result->as.closure.code = code;
    return result;
}

static MLF_NOINLINE MlfValue *mlf_thunk_new_slow(MlfCode code, uint64_t count) {
    if (!code) fail("missing native code");
    if (!count) return code_value(THUNK, code, NULL);
    return mlf_tag_deferred(alloc_compact_code_value(THUNK, code, count));
}

/* The largest inline case is 272 bytes, below the 512-byte nursery
 * admission limit even with 1 KiB blocks. Clear every capture and any
 * padding before returning to the caller. For larger payloads, two
 * fixed-size ranges meeting or overlapping inside the payload avoid
 * a branch per pair of slots. The header and code need no clearing. */
static inline MlfObj *try_compact_code_value(Tag tag, MlfCode code, uint64_t count) {
    if (MLF_UNLIKELY(!code || count == 0u || count > 32u || nursery_verify != 0)) return NULL;
    size_t payload = ((size_t)count * sizeof(MlfValue *) + 15u) & ~(size_t)15u;
    MlfObj *p = (MlfObj *)nursery_try_bump_inline(16u + payload);
    if (MLF_UNLIKELY(!p)) return NULL;
    char *slots = (char *)p + 16u;
    if (payload <= 32u) {
        memset(slots, 0, 16u);
        if (payload == 32u) memset(slots + 16u, 0, 16u);
    } else if (payload <= 64u) {
        memset(slots, 0, 32u);
        memset(slots + payload - 32u, 0, 32u);
    } else if (payload <= 128u) {
        memset(slots, 0, 64u);
        memset(slots + payload - 64u, 0, 64u);
    } else {
        memset(slots, 0, 128u);
        memset(slots + payload - 128u, 0, 128u);
    }
    nursery_write_u64(p, mlf_pack_obj_header(tag, (uint16_t)count));
    p->as.closure.code = code;
    return p;
}

MlfValue *mlf_thunk_new(MlfCode code, uint64_t count) {
    if (count == 0u) {
        if (MLF_LIKELY(code != NULL && nursery_verify == 0)) {
            MlfObj *p = (MlfObj *)nursery_try_bump_inline(32u);
            if (MLF_LIKELY(p != NULL)) {
                nursery_write_u64((char *)p + 24u, 0u);
                nursery_write_u64(p, (uint64_t)(uint32_t)THUNK);
                p->as.closure.code = code;
                p->as.closure.env = NULL;
                return (MlfValue *)p;
            }
        }
        return mlf_thunk_new_slow(code, 0u);
    }
    MlfObj *p = try_compact_code_value(THUNK, code, count);
    if (p) return (MlfValue *)p;
    return mlf_thunk_new_slow(code, count);
}

static MLF_NOINLINE MlfValue *mlf_closure_new_slow(MlfCode code, uint64_t count) {
    if (!code) fail("missing native code");
    if (!count) return code_value(CLOSURE, code, NULL);
    return mlf_tag_whnf(alloc_compact_code_value(CLOSURE, code, count));
}

MlfValue *mlf_closure_new(MlfCode code, uint64_t count) {
    if (count == 0u) {
        if (MLF_LIKELY(code != NULL && nursery_verify == 0)) {
            MlfObj *p = (MlfObj *)nursery_try_bump_inline(32u);
            if (MLF_LIKELY(p != NULL)) {
                nursery_write_u64((char *)p + 24u, 0u);
                nursery_write_u64(p, (uint64_t)(uint32_t)CLOSURE);
                p->as.closure.code = code;
                p->as.closure.env = NULL;
                return (MlfValue *)((char *)p + 8u);
            }
        }
        return mlf_closure_new_slow(code, 0u);
    }
    MlfObj *p = try_compact_code_value(CLOSURE, code, count);
    if (p) return (MlfValue *)((char *)p + 8u);
    return mlf_closure_new_slow(code, count);
}

static MLF_NOINLINE MlfValue *mlf_thunk_slow(MlfCode code, MlfEnv *env) {
    return code_value(THUNK, code, env);
}

MlfValue *mlf_thunk(MlfCode code, MlfEnv *env) {
    if (MLF_LIKELY(code != NULL && nursery_verify == 0)) {
        MlfObj *p = (MlfObj *)nursery_try_bump_inline(32u);
        if (MLF_LIKELY(p != NULL)) {
            nursery_write_u64((char *)p + 24u, 0u);
            nursery_write_u64(p, (uint64_t)(uint32_t)THUNK);
            p->as.closure.code = code;
            p->as.closure.env = env;
            return (MlfValue *)p;
        }
    }
    return mlf_thunk_slow(code, env);
}

static MLF_NOINLINE MlfValue *mlf_closure_slow(MlfCode code, MlfEnv *env) {
    return code_value(CLOSURE, code, env);
}

MlfValue *mlf_closure(MlfCode code, MlfEnv *env) {
    if (MLF_LIKELY(code != NULL && nursery_verify == 0)) {
        MlfObj *p = (MlfObj *)nursery_try_bump_inline(32u);
        if (MLF_LIKELY(p != NULL)) {
            nursery_write_u64((char *)p + 24u, 0u);
            nursery_write_u64(p, (uint64_t)(uint32_t)CLOSURE);
            p->as.closure.code = code;
            p->as.closure.env = env;
            return (MlfValue *)((char *)p + 8u);
        }
    }
    return mlf_closure_slow(code, env);
}
MlfValue *mlf_closure_multi(MlfCode code, MlfEnv *env, const MlfMultiDesc *desc) {
    if (!code || !desc) fail("missing native multi-argument code");
    switch (desc->arity) {
    case 2: if (!desc->enter.enter2) fail("missing native multi-argument code"); break;
    case 3: if (!desc->enter.enter3) fail("missing native multi-argument code"); break;
    case 4: if (!desc->enter.enter4) fail("missing native multi-argument code"); break;
    default: fail("missing native multi-argument code");
    }
    MlfObj *result = value_uninit(CLOSURE_MULTI);
    result->as.closure_multi.code = code;
    result->as.closure_multi.env = env;
    result->as.closure_multi.desc = desc;
    return mlf_tag_whnf(result);
}
MlfValue *mlf_native_io(MlfCode code, MlfEnv *env) { return code_value(NATIVE_IO, code, env); }
MlfValue *mlf_native_io_value(MlfCode code, MlfEnv *env) { return code_value(NATIVE_IO_VALUE, code, env); }
MlfValue *mlf_hole(void) { return mlf_tag_deferred(value(HOLE)); }

void mlf_fill(MlfValue *hole, MlfValue *entry) {
    if (!hole || is_immediate(hole) || !entry) fail("invalid recursive binding");
    MlfObj *h = mlf_untag(hole);
    if (h->tag != HOLE) fail("invalid recursive binding");
    nursery_write_u64(h, (uint64_t)INDIRECT);
    h->as.indirect = entry;
    mlf_wb_slot(h, &h->as.indirect, entry);
}

static MLF_NOINLINE MlfValue *mlf_application_slow(MlfValue *function, MlfValue *argument) {
    MlfObj *result = value_uninit(APPLICATION);
    result->as.application.function = function;
    result->as.application.argument = argument;
    return mlf_tag_deferred(result);
}

MlfValue *mlf_application(MlfValue *function, MlfValue *argument) {
    if (MLF_LIKELY(nursery_verify == 0)) {
        MlfObj *p = (MlfObj *)nursery_try_bump_inline(32u);
        if (MLF_LIKELY(p != NULL)) {
            nursery_write_u64((char *)p + 24u, 0u);
            nursery_write_u64(p, (uint64_t)(uint32_t)APPLICATION);
            p->as.application.function = function;
            p->as.application.argument = argument;
            return (MlfValue *)p;
        }
    }
    return mlf_application_slow(function, argument);
}

static MlfValue *fixed_integer(int64_t n) {
    if (n >= SMALL_MIN && n <= SMALL_MAX) return small(n);
    if (MLF_UNLIKELY(!nursery_initialized)) gc_start();
    MlfObj *result = (MlfObj *)allocate_obj(sizeof(*result));
    result->tag = INTEGER;
    result->as.fixed_integer = n;
    return mlf_tag_whnf(result);
}

MlfValue *mlf_box_int64(int64_t n) { return fixed_integer(n); }

MlfValue *mlf_integer(const char *decimal) {
    int negative = *decimal == '-';
    if (*decimal == '-' || *decimal == '+') ++decimal;
    if (!*decimal) fail("invalid integer literal");
    uint64_t bits = 0;
    for (; *decimal; ++decimal) {
        unsigned char c = (unsigned char)*decimal;
        if (c < '0' || c > '9') fail("invalid integer literal");
        bits = bits * UINT64_C(10) + (c - '0');
    }
    return fixed_integer(integer_bits(negative ? UINT64_C(0) - bits : bits));
}

static void register_big_integer(MlfObj *result) {
    old_register_finalizer(result);
    if (MLF_UNLIKELY(old_external_due())) {
        if (!old_in_gc && !old_in_nursery_gc && !old_suppress_direct_gc) {
            MlfValue *root = mlf_tag_whnf(result);
            MlfRoots frame;
            mlf_roots_enter(&frame, 1u, &root);
            if (old_hooks.pre_major_gc) old_hooks.pre_major_gc();
            old_collect_internal();
            mlf_roots_leave(&frame);
            MLF_KEEP_ALIVE(result);
        } else {
            old_major_gc_pending = 1;
        }
    }
}

static MlfValue *big_integer(const char *decimal) {
    char *end;
    errno = 0;
    int64_t n = strtoll(decimal, &end, 10);
    if (!errno && end != decimal && !*end && n >= SMALL_MIN && n <= SMALL_MAX) return small(n);
    MlfObj *result = value(BIG_INTEGER);
    mpz_init(result->as.integer);
    if (mpz_set_str(result->as.integer, decimal, 10)) fail("invalid integer literal");
    register_big_integer(result);

    return mlf_tag_whnf(result);
}

MlfValue *mlf_boolean(int64_t boolean) {
    return (MlfValue *)(uintptr_t)(boolean ? 6 : 2);
}

MlfValue *mlf_double(double n) {
    if (MLF_UNLIKELY(!nursery_initialized)) gc_start();
    MlfObj *result = (MlfObj *)allocate_obj(sizeof(*result));
    result->tag = DOUBLE;
    result->as.floating = n;
    return mlf_tag_whnf(result);
}

/* Zero-allocation .rodata static singletons for empty and 1-byte strings.
 * ASCII entries pre-bind &mlf_ascii_string_indices so neither string_indices()
 * nor generated code ever mutates these read-only objects. Non-ASCII 1-byte
 * entries keep indices=NULL and fail validation in valid_utf8() without write. */
static const char mlf_static_empty_bytes[1] = {0};
static const MlfObj mlf_static_empty_string = {
    .tag = STRING,
    .as.string = { 0u, (char *)mlf_static_empty_bytes, &mlf_ascii_string_indices }
};

#define MLF_SBYTE_C1(b) { (char)(unsigned char)(b), 0 }
#define MLF_SBYTE_C4(b) MLF_SBYTE_C1((b)+0), MLF_SBYTE_C1((b)+1), MLF_SBYTE_C1((b)+2), MLF_SBYTE_C1((b)+3)
#define MLF_SBYTE_C16(b) MLF_SBYTE_C4((b)+0), MLF_SBYTE_C4((b)+4), MLF_SBYTE_C4((b)+8), MLF_SBYTE_C4((b)+12)
#define MLF_SBYTE_C64(b) MLF_SBYTE_C16((b)+0), MLF_SBYTE_C16((b)+16), MLF_SBYTE_C16((b)+32), MLF_SBYTE_C16((b)+48)
static const char mlf_static_byte_chars[256][2] = {
    MLF_SBYTE_C64(0), MLF_SBYTE_C64(64), MLF_SBYTE_C64(128), MLF_SBYTE_C64(192)
};
#undef MLF_SBYTE_C64
#undef MLF_SBYTE_C16
#undef MLF_SBYTE_C4
#undef MLF_SBYTE_C1

#define MLF_SBYTE_V1(b) \
    { .tag = STRING, .as.string = { 1u, (char *)mlf_static_byte_chars[(b)], \
        ((b) < 0x80 ? &mlf_ascii_string_indices : NULL) } }
#define MLF_SBYTE_V4(b) MLF_SBYTE_V1((b)+0), MLF_SBYTE_V1((b)+1), MLF_SBYTE_V1((b)+2), MLF_SBYTE_V1((b)+3)
#define MLF_SBYTE_V16(b) MLF_SBYTE_V4((b)+0), MLF_SBYTE_V4((b)+4), MLF_SBYTE_V4((b)+8), MLF_SBYTE_V4((b)+12)
#define MLF_SBYTE_V64(b) MLF_SBYTE_V16((b)+0), MLF_SBYTE_V16((b)+16), MLF_SBYTE_V16((b)+32), MLF_SBYTE_V16((b)+48)
static const MlfObj mlf_static_byte_strings[256] = {
    MLF_SBYTE_V64(0), MLF_SBYTE_V64(64), MLF_SBYTE_V64(128), MLF_SBYTE_V64(192)
};
#undef MLF_SBYTE_V64
#undef MLF_SBYTE_V16
#undef MLF_SBYTE_V4
#undef MLF_SBYTE_V1

static MLF_NOINLINE MlfObj *alloc_string_storage_heap(size_t length) {
    MlfObj *result = value(STRING);
    result->as.string.length = length;
    result->as.string.bytes = allocate_raw_uninit(length + 1u);
    result->as.string.indices = NULL;
    return result;
}

static inline MlfObj *alloc_string_storage_inline(size_t length) {
    if (length >= 2u && length <= MLF_STRING_INLINE_MAX) {
        MlfObj *inline_str = (MlfObj *)nursery_alloc_string_inline(length);
        if (inline_str) {
            nursery_write_u64(inline_str, (uint64_t)(uint32_t)STRING);
            inline_str->as.string.length = length;
            inline_str->as.string.bytes = (char *)inline_str + sizeof(MlfObj);
            inline_str->as.string.indices = NULL;
            return inline_str;
        }
    }
    return alloc_string_storage_heap(length);
}

static MLF_NOINLINE MlfObj *alloc_string_storage(size_t length) {
    return alloc_string_storage_inline(length);
}

static MLF_NOINLINE MlfObj *alloc_byte_array_storage_heap(size_t count) {
    MlfObj *result = value(BYTE_ARRAY);
    result->as.byte_array.length = count;
    result->as.byte_array.cells = NULL;
    result->as.byte_array.cells = allocate_raw_uninit(count ? count : 1u);
    return result;
}

static inline MlfObj *alloc_byte_array_storage_inline(size_t count) {
    if (count <= MLF_BYTE_ARRAY_INLINE_MAX) {
        MlfObj *inline_arr = (MlfObj *)nursery_alloc_inline_bytes(count ? count : 1u);
        if (inline_arr) {
            nursery_write_u64(inline_arr, (uint64_t)(uint32_t)BYTE_ARRAY);
            inline_arr->as.byte_array.length = count;
            inline_arr->as.byte_array.cells = (unsigned char *)inline_arr + sizeof(MlfObj);
            nursery_write_u64((char *)inline_arr + 24u, 0u);
            return inline_arr;
        }
    }
    return alloc_byte_array_storage_heap(count);
}

MlfValue *mlf_string(const char *bytes, uint64_t length) {
    if (length >= SIZE_MAX) fail("string too large");
    if (length == 0) return mlf_tag_whnf_const(&mlf_static_empty_string);
    if (length == 1) return mlf_tag_whnf_const(&mlf_static_byte_strings[(unsigned char)bytes[0]]);
    MlfObj *result = alloc_string_storage_inline((size_t)length);
    memcpy(result->as.string.bytes, bytes, (size_t)length);
    result->as.string.bytes[length] = 0;
    return mlf_tag_whnf(result);
}

/* Slow-path constructor allocator for generated code (arity 1..255): handles
 * nursery refill, oversized constructors (> 512 B), disabled-nursery builds, and audit hooks. */
void *mlf_constructor_allocate(int64_t identity, uint64_t count) {
    if (identity < 0 || (uint64_t)identity >= MLF_MAX_CTOR_IDENTITY ||
        count == 0 || count > MLF_PACKED_CTOR_MAX_ARITY)
        fail("invalid constructor descriptor");
    if (MLF_UNLIKELY(!nursery_initialized)) gc_start();
    size_t size = 8u + (size_t)count * sizeof(void *);
    void *result = NULL;
    if (nursery_enabled && size <= nursery_max_obj) {
        result = nursery_alloc(size);
    }
    if (!result) {
        result = allocate_obj(size);
        if (nursery_enabled) {
            nursery_register_fresh_old(result, FRESH_OLD_CONSTRUCTOR_PACKED, (size_t)count);
        }
    }
    CONSTRUCTED(identity);
    return result;
}

static MlfObj *alloc_constructor_new_opt(int64_t identity, uint64_t count, int zero_fields) {
    if (identity < 0 || (uint64_t)identity >= MLF_MAX_CTOR_IDENTITY || count < 3)
        fail("invalid constructor descriptor");
    if (MLF_UNLIKELY(!nursery_initialized)) gc_start();
    if (count <= MLF_PACKED_CTOR_MAX_ARITY) {
        size_t sz = 8u + (size_t)count * sizeof(MlfValue *);
        MlfObj *result = NULL;
        if (nursery_enabled && sz <= nursery_max_obj) {
            result = (MlfObj *)(zero_fields ? nursery_alloc(sz) : nursery_alloc_uninit(sz));
        }
        if (!result) {
            result = (MlfObj *)allocate_obj(sz);
            if (nursery_enabled)
                nursery_register_fresh_old(result, FRESH_OLD_CONSTRUCTOR_PACKED, (size_t)count);
        }
        nursery_write_u64(result, mlf_pack_ctor_header(CONSTRUCTOR_PACKED, (uint8_t)count, (uint64_t)identity));
        CONSTRUCTED(identity);
        return result;
    }
    if (count > (SIZE_MAX - sizeof(WideConstructor)) / sizeof(MlfValue *))
        fail("invalid constructor descriptor");
    size_t sz = sizeof(WideConstructor) + (size_t)count * sizeof(MlfValue *);
    WideConstructor *wc = (WideConstructor *)allocate_obj(sz);
    if (nursery_enabled)
        nursery_register_fresh_old(wc, FRESH_OLD_CONSTRUCTOR_WIDE, (size_t)count);
    nursery_write_u64(wc, mlf_pack_ctor_header(CONSTRUCTOR_WIDE, 0u, (uint64_t)identity));
    wc->count = count;
    CONSTRUCTED(identity);
    return (MlfObj *)wc;
}

static MlfObj *alloc_constructor_new(int64_t identity, uint64_t count) {
    return alloc_constructor_new_opt(identity, count, 1);
}

MlfValue *mlf_constructor(int64_t identity, int64_t arity) {
    if (identity < 0 || arity < 0) fail("invalid constructor descriptor");
    if (!arity && identity < (INT64_C(1) << 60)) {
        CONSTRUCTED(identity);
        return (MlfValue *)(uintptr_t)(((uint64_t)identity << 3) | 4);
    }
    if ((uint64_t)identity >= MLF_MAX_CTOR_IDENTITY)
        fail("invalid constructor descriptor");
    MlfObj *result = value(CONSTRUCTOR);
    result->as.constructor.identity = identity;
    result->as.constructor.arity = arity;
    result->as.constructor.fields = mlf_env_new(0);
    return mlf_tag_whnf(result);
}

static MLF_NOINLINE MlfValue *mlf_constructor1_slow(int64_t identity, MlfValue *a) {
    MlfObj *result = (MlfObj *)mlf_constructor_allocate(identity, 1u);
    nursery_write_u64(result, mlf_pack_ctor_header(CONSTRUCTOR_PACKED, 1u, (uint64_t)identity));
    ctor_fields_ptr(result)[0] = a;
    return mlf_tag_whnf(result);
}

MlfValue *mlf_constructor1(int64_t identity, MlfValue *a) {
#ifndef MLF_ALLOCATION_AUDIT
    if (MLF_LIKELY((uint64_t)identity < MLF_MAX_CTOR_IDENTITY && nursery_verify == 0)) {
        MlfObj *result = (MlfObj *)nursery_try_bump_inline(16u);
        if (MLF_LIKELY(result != NULL)) {
            nursery_write_u64(result, mlf_pack_ctor_header(CONSTRUCTOR_PACKED, 1u, (uint64_t)identity));
            ctor_fields_ptr(result)[0] = a;
            return (MlfValue *)((char *)result + 8u);
        }
    }
#endif
    return mlf_constructor1_slow(identity, a);
}

static MLF_NOINLINE MlfValue *mlf_constructor2_slow(int64_t identity, MlfValue *a, MlfValue *b) {
    MlfObj *result = (MlfObj *)mlf_constructor_allocate(identity, 2u);
    nursery_write_u64(result, mlf_pack_ctor_header(CONSTRUCTOR_PACKED, 2u, (uint64_t)identity));
    MlfValue **f = ctor_fields_ptr(result);
    f[0] = a;
    f[1] = b;
    return mlf_tag_whnf(result);
}

MlfValue *mlf_constructor2(int64_t identity, MlfValue *a, MlfValue *b) {
#ifndef MLF_ALLOCATION_AUDIT
    if (MLF_LIKELY((uint64_t)identity < MLF_MAX_CTOR_IDENTITY && nursery_verify == 0)) {
        MlfObj *result = (MlfObj *)nursery_try_bump_inline(32u);
        if (MLF_LIKELY(result != NULL)) {
            nursery_write_u64((char *)result + 24u, 0u);
            nursery_write_u64(result, mlf_pack_ctor_header(CONSTRUCTOR_PACKED, 2u, (uint64_t)identity));
            MlfValue **f = ctor_fields_ptr(result);
            f[0] = a;
            f[1] = b;
            return (MlfValue *)((char *)result + 8u);
        }
    }
#endif
    return mlf_constructor2_slow(identity, a, b);
}

MlfValue *mlf_constructor_fields(int64_t identity, MlfEnv *fields) {
    if (identity < 0 || !fields) fail("invalid constructor descriptor");
    size_t n = env_count(fields);
    if (!n) return mlf_constructor(identity, 0);
    if (n == 1) return mlf_constructor1(identity, fields->slots[0]);
    if (n == 2) return mlf_constructor2(identity, fields->slots[0], fields->slots[1]);
    MlfObj *result = alloc_constructor_new_opt(identity, n, 0);
    MlfValue **dst = (n <= MLF_PACKED_CTOR_MAX_ARITY)
        ? ctor_fields_ptr(result)
        : ((WideConstructor *)result)->fields;
    memcpy(dst, fields->slots, n * sizeof(MlfValue *));
    return mlf_tag_whnf(result);
}

static MLF_NOINLINE MlfValue *mlf_constructor_new_slow(int64_t identity, uint64_t count) {
    return mlf_tag_whnf(alloc_constructor_new(identity, count));
}

MlfValue *mlf_constructor_new(int64_t identity, uint64_t count) {
#ifndef MLF_ALLOCATION_AUDIT
    /* Cover arities 3..31 (aligned 32..256 B <= 512 B min nursery admission)
     * using two overlapping fixed-size clears so [8..aligned) is zeroed
     * without a loop or slow-path fallback on large compiler records. */
    if (MLF_LIKELY((uint64_t)identity < MLF_MAX_CTOR_IDENTITY &&
                   count >= 3u && count <= 31u && nursery_verify == 0)) {
        size_t aligned = (8u + (size_t)count * sizeof(MlfValue *) + 15u) & ~(size_t)15u;
        MlfObj *result = (MlfObj *)nursery_try_bump_inline(aligned);
        if (MLF_LIKELY(result != NULL)) {
            char *c = (char *)result;
            if (aligned == 32u) {
                memset(c + 8u, 0, 24u);
            } else if (aligned <= 64u) {
                memset(c + 8u, 0, 32u);
                memset(c + aligned - 32u, 0, 32u);
            } else if (aligned <= 128u) {
                memset(c + 8u, 0, 64u);
                memset(c + aligned - 64u, 0, 64u);
            } else {
                memset(c + 8u, 0, 128u);
                memset(c + aligned - 128u, 0, 128u);
            }
            nursery_write_u64(c, mlf_pack_ctor_header(CONSTRUCTOR_PACKED, (uint8_t)count, (uint64_t)identity));
            return (MlfValue *)(c + 8u);
        }
    }
#endif
    return mlf_constructor_new_slow(identity, count);
}

static MlfValue *action(Primitive operation, MlfValue *first, MlfValue *second) {
    MlfObj *result = value_uninit(ACTION);
    nursery_write_u64((char *)result + offsetof(MlfObj, as.action.operation),
                      (uint64_t)(uint32_t)operation);
    result->as.action.first = first;
    result->as.action.second = second;
    return mlf_tag_whnf(result);
}

static MlfObj static_primitives[PRIMITIVE_COUNT];
static int static_primitives_initialized;

static void init_static_primitives(void) {
    for (int i = 0; i < PRIMITIVE_COUNT; ++i) {
        static_primitives[i].tag = PRIMITIVE;
        static_primitives[i].as.primitive.identity = (Primitive)i;
        static_primitives[i].as.primitive.arguments = &mlf_static_empty_env;
    }
    static_primitives_initialized = 1;
}

static void gc_verify_static_alignment(void) {
    if (((uintptr_t)&mlf_static_empty_env & 15u) != 0u ||
        ((uintptr_t)&mlf_static_empty_string & 15u) != 0u) {
        fprintf(stderr, "Runtime: FATAL static singleton alignment violation\n");
        abort();
    }
    for (size_t i = 0; i < 256u; ++i) {
        if (((uintptr_t)&mlf_static_byte_strings[i] & 15u) != 0u) {
            fprintf(stderr, "Runtime: FATAL mlf_static_byte_strings[%zu] alignment violation\n", i);
            abort();
        }
    }
    for (int i = 0; i < PRIMITIVE_COUNT; ++i) {
        if (((uintptr_t)&static_primitives[i] & 15u) != 0u) {
            fprintf(stderr, "Runtime: FATAL static_primitives[%d] alignment violation\n", i);
            abort();
        }
    }
}

MlfValue *mlf_primitive(int64_t identity) {
    if (identity < 0 || identity >= PRIMITIVE_COUNT) fail("unknown primitive");
    if (identity == EMPTY_CALL_STACK) return mlf_tag_whnf(value(CALL_STACK));
    if (identity == GET_LINE || identity == GET_BYTE_LINE || identity == NEW_INT_TABLE || identity == GET_ARG_COUNT ||
        identity == GET_EXECUTABLE_PATH || identity == GET_CONTENTS || identity == SHA256_START_OR_ERROR)
        return action((Primitive)identity, NULL, NULL);
    if (MLF_UNLIKELY(!static_primitives_initialized)) init_static_primitives();
    return mlf_tag_whnf(&static_primitives[identity]);
}

static inline MlfValue *force_fast(MlfValue *entry);
static MlfValue *expect_value(MlfValue *entry, Tag tag) {
    MlfValue *result = mlf_force(entry);
    if (is_immediate(result)) {
        if (((tag == INTEGER || tag == BIG_INTEGER) && small_integer(result)) ||
            (tag == MLF_BOOLEAN && boolean_value(result)) ||
            (tag == CONSTRUCTOR && nullary(result))) return result;
        fail("invalid value for runtime operation");
    }
    MlfObj *obj = mlf_untag(result);
    if (tag == CONSTRUCTOR && (obj->tag == CONSTRUCTOR_PACKED || obj->tag == CONSTRUCTOR_WIDE)) return result;
    if (tag == INT_TABLE && obj->tag == SMALL_INT_TABLE) return result;
    if (obj->tag != tag) fail("invalid value for runtime operation");
    return result;
}

static MlfObj *expect(MlfValue *entry, Tag tag) {
    MlfValue *result = expect_value(entry, tag);
    if (is_immediate(result)) fail("invalid value for runtime operation");
    return mlf_untag(result);
}

int64_t mlf_tag(MlfValue *entry) {
    MlfValue *val = expect_value(entry, CONSTRUCTOR);
    if (nullary(val)) return (int64_t)((uintptr_t)val >> 3);
    MlfObj *result = mlf_untag(val);
    if (result->tag == CONSTRUCTOR_PACKED || result->tag == CONSTRUCTOR_WIDE)
        return (int64_t)mlf_ctor_identity_from_w0(nursery_read_u64(result));
    if ((uint64_t)result->as.constructor.arity != env_count(result->as.constructor.fields))
        fail("case scrutinized a partial constructor");
    return result->as.constructor.identity;
}

MlfValue *mlf_field(MlfValue *entry, uint64_t index) {
    MlfValue *val = expect_value(entry, CONSTRUCTOR);
    if (nullary(val)) fail("invalid environment read");
    MlfObj *result = mlf_untag(val);
    if (result->tag == CONSTRUCTOR_PACKED) {
        if (index >= (uint64_t)result->flags) fail("invalid environment read");
        MlfValue *f = ctor_fields_ptr(result)[index];
        if (!f && result->flags >= 3u) fail("invalid environment read");
        return f;
    }
    if (result->tag == CONSTRUCTOR_WIDE) {
        WideConstructor *wc = (WideConstructor *)result;
        if (index >= wc->count) fail("invalid environment read");
        MlfValue *f = wc->fields[index];
        if (!f) fail("invalid environment read");
        return f;
    }
    return mlf_env_get(result->as.constructor.fields, index);
}

_Noreturn void mlf_match_failure(void) { fail("non-exhaustive runtime case"); }
_Noreturn void mlf_bounds_failure(void) { fail("array index out of bounds"); }

/* Non-forcing guard for an eager numeric region. INDIRECT chains only arise
 * from completed evaluation (recursive holes may form cycles, so they are
 * deliberately not followed here). A miss uses the ordinary lazy worker. */
MlfValue *mlf_peek(MlfValue *entry) {
    if (MLF_LIKELY(is_whnf_fast(entry))) return entry;
    if (!entry) return NULL;
    MlfObj *obj = mlf_untag(entry);
    if (obj->tag == INDIRECT) {
        MlfValue *next = obj->as.indirect;
        if (MLF_LIKELY(is_whnf_fast(next))) return next;
    }
    return NULL;
}

static MlfEnv *append(MlfEnv *env, MlfValue *entry) {
    size_t n = env_count(env);
    if (n == SIZE_MAX) fail("too many arguments");
    MlfEnv *result = env_new_uninit(n + 1);
    if (n) memcpy(result->slots, env->slots, n * sizeof(MlfValue *));
    result->slots[n] = entry;
    return result;
}

static MlfEnv *append_many(MlfEnv *env, MlfValue *const *args, size_t count) {
    size_t n = env_count(env);
    if (count > SIZE_MAX - n) fail("too many arguments");
    MlfEnv *result = env_new_uninit(n + count);
    if (n) memcpy(result->slots, env->slots, n * sizeof(MlfValue *));
    memcpy(result->slots + n, args, count * sizeof(MlfValue *));
    return result;
}

static MlfValue *build_wide_constructor(int64_t identity, uint64_t arity,
                                        MlfEnv *existing, MlfValue *const *args, size_t need) {
    MlfObj *result = alloc_constructor_new_opt(identity, arity, 0);
    MlfValue **dst = (arity <= MLF_PACKED_CTOR_MAX_ARITY)
        ? ctor_fields_ptr(result)
        : ((WideConstructor *)result)->fields;
    size_t have = env_count(existing);
    if (have > 0) memcpy(dst, existing->slots, have * sizeof(MlfValue *));
    memcpy(dst + have, args, need * sizeof(MlfValue *));
    return mlf_tag_whnf(result);
}

static inline int64_t unbox_integer(MlfValue *entry) {
    MlfValue *v = force_fast(entry);
    if (MLF_LIKELY(small_integer(v))) return small_value(v);
    if (is_immediate(v) || mlf_untag(v)->tag != INTEGER)
        fail("invalid value for runtime operation");
    return mlf_untag(v)->as.fixed_integer;
}
/* Decimal Int output is at most 19 digits plus a sign. Use unsigned
 * subtraction for the magnitude so INT64_MIN never overflows. */
static MlfValue *decimal_int64(int64_t n) {
    char digits[20];
    char *end = digits + sizeof(digits);
    char *p = end;
    uint64_t value = n < 0 ? UINT64_C(0) - (uint64_t)n : (uint64_t)n;
    do {
        *--p = (char)('0' + value % 10u);
        value /= 10u;
    } while (value);
    if (n < 0) *--p = '-';
    return mlf_string(p, (uint64_t)(end - p));
}

static MlfValue *show_integer(MlfValue *entry) {
    return decimal_int64(unbox_integer(entry));
}
static MlfValue *integer_binary(Primitive p, MlfValue *a, MlfValue *b) {
    /* Separate statements preserve the language's left-to-right demand. */
    int64_t x = unbox_integer(a);
    int64_t y = unbox_integer(b);
    uint64_t u = (uint64_t)x, v = (uint64_t)y;
    switch (p) {
    case ADD_INT: return fixed_integer(integer_bits(u + v));
    case SUB_INT: return fixed_integer(integer_bits(u - v));
    case MUL_INT: return fixed_integer(integer_bits(u * v));
    case AND_INT: return fixed_integer(integer_bits(u & v));
    case OR_INT: return fixed_integer(integer_bits(u | v));
    case XOR_INT: return fixed_integer(integer_bits(u ^ v));
    case EQ_INT: return mlf_boolean(x == y);
    case LT_INT: return mlf_boolean(x < y);
    case UNSIGNED_LT_INT: return mlf_boolean(u < v);
    case QUOT_INT: case REM_INT:
        if (!y) fail("integer division by zero");
        if (x == INT64_MIN && y == -1) {
            if (p == QUOT_INT) fail("integer division overflow");
            return small(0);
        }
        return fixed_integer(p == QUOT_INT ? x / y : x % y);
    case SHIFT_LINT: case SHIFT_RINT: case UNSIGNED_SHIFT_RINT:
        if (y < 0) fail("integer shift overflow");
        if (y >= 64) return small(p == SHIFT_RINT && x < 0 ? -1 : 0);
        if (p == SHIFT_LINT) return fixed_integer(integer_bits(u << (unsigned)y));
        if (p == UNSIGNED_SHIFT_RINT || x >= 0 || y == 0)
            return fixed_integer(integer_bits(u >> (unsigned)y));
        return fixed_integer(integer_bits((u >> (unsigned)y) | (UINT64_MAX << (64 - (unsigned)y))));
    default: fail("invalid integer operation");
    }
}
MlfValue *mlf_add_int(MlfValue *a, MlfValue *b) { return integer_binary(ADD_INT,a,b); }
MlfValue *mlf_sub_int(MlfValue *a, MlfValue *b) { return integer_binary(SUB_INT,a,b); }
MlfValue *mlf_eq_int(MlfValue *a, MlfValue *b) {
    int64_t x = unbox_integer(a);
    int64_t y = unbox_integer(b);
    return mlf_boolean(x == y);
}
MlfValue *mlf_lt_int(MlfValue *a, MlfValue *b) { return integer_binary(LT_INT,a,b); }
static MlfValue *read_integer(MlfValue *entry) {
    MlfObj *s = expect(entry, STRING);
    size_t n = s->as.string.length, i = 0;
    const char *bytes = s->as.string.bytes;
    if (n && (bytes[0] == '-' || bytes[0] == '+')) ++i;
    if (i == n) fail("invalid integer input");
    for (; i < n; ++i) if (bytes[i] < '0' || bytes[i] > '9') fail("invalid integer input");
    return mlf_integer(bytes);
}

static MlfValue *show_big_integer(MlfValue *entry) {
    MlfValue *val = expect_value(entry, BIG_INTEGER);
    if (small_integer(val)) return decimal_int64(small_value(val));
    MlfObj *integer = mlf_untag(val);
    size_t capacity = mpz_sizeinbase(integer->as.integer, 10) + 3;
    char *buffer = allocate(capacity);
    mpz_get_str(buffer, 10, integer->as.integer);
    MlfValue *result = mlf_string(buffer, strlen(buffer));
    free(buffer);
    return result;
}

/* The result is the newest managed allocation. A small result need not
 * retain a dead GMP allocation until the next IO collection. */
static MlfValue *compact_big_integer(MlfObj *result) {
    if (mpz_fits_slong_p(result->as.integer)) {
        int64_t n = mpz_get_si(result->as.integer);
        if (n >= SMALL_MIN && n <= SMALL_MAX) {
            mpz_clear(result->as.integer);

            return small(n);
        }
    }
    register_big_integer(result);

    return mlf_tag_whnf(result);
}

static MlfValue *big_integer_operation(MlfValue *a, MlfValue *b, int subtract) {
    a = expect_value(a, BIG_INTEGER); b = expect_value(b, BIG_INTEGER);
    if (small_integer(a) && small_integer(b)) {
        int64_t n = subtract ? small_value(a) - small_value(b) : small_value(a) + small_value(b);
        if (n >= SMALL_MIN && n <= SMALL_MAX) return small(n);
    }
    MlfObj *result = value(BIG_INTEGER);
    mpz_init(result->as.integer);
    if (!small_integer(a) && !small_integer(b)) {
        MlfObj *oa = mlf_untag(a), *ob = mlf_untag(b);
        if (subtract) mpz_sub(result->as.integer,oa->as.integer,ob->as.integer);
        else mpz_add(result->as.integer,oa->as.integer,ob->as.integer);
    } else if (small_integer(a) && small_integer(b)) {
        mpz_set_si(result->as.integer,small_value(a));
        int64_t n = small_value(b);
        if (subtract) n = -n;
        if (n >= 0) mpz_add_ui(result->as.integer,result->as.integer,(uint64_t)n);
        else mpz_sub_ui(result->as.integer,result->as.integer,(uint64_t)-n);
    } else {
        MlfObj *big = mlf_untag(small_integer(a) ? b : a);
        int64_t n = small_value(small_integer(a) ? a : b);
        if (subtract && !small_integer(a)) n = -n;
        if (subtract && small_integer(a)) {
            /* n - big = -(big - n), without copying either operand. */
            if (n >= 0) mpz_sub_ui(result->as.integer,big->as.integer,(uint64_t)n);
            else mpz_add_ui(result->as.integer,big->as.integer,(uint64_t)-n);
            mpz_neg(result->as.integer,result->as.integer);
        } else if (n >= 0) mpz_add_ui(result->as.integer,big->as.integer,(uint64_t)n);
        else mpz_sub_ui(result->as.integer,big->as.integer,(uint64_t)-n);
    }
    return compact_big_integer(result);
}


static MlfValue *big_integer_extended(Primitive p, MlfValue *a, MlfValue *b) {
    a = expect_value(a, BIG_INTEGER); b = expect_value(b, BIG_INTEGER);
    if ((p == QUOT_INTEGER || p == REM_INTEGER) && (small_integer(b) ? small_value(b) == 0 : mpz_sgn(mlf_untag(b)->as.integer) == 0))
        fail("integer division by zero");
    if (small_integer(a) && small_integer(b)) {
        int64_t x = small_value(a), y = small_value(b), n;
        if (p == MUL_INTEGER) {
            if (!__builtin_mul_overflow(x,y,&n) && n >= SMALL_MIN && n <= SMALL_MAX) return small(n);
        } else {
            /* The 63-bit operands cannot trigger INT64_MIN/-1 overflow. */
            n = p == QUOT_INTEGER ? x / y : x % y;
            if (n >= SMALL_MIN && n <= SMALL_MAX) return small(n);
        }
    }
    MlfObj *result = value(BIG_INTEGER);
    mpz_init(result->as.integer);
    if (p == MUL_INTEGER && (small_integer(a) || small_integer(b))) {
        MlfValue *big = small_integer(a) ? b : a;
        int64_t n = small_value(small_integer(a) ? a : b);
        if (small_integer(big)) {
            mpz_set_si(result->as.integer,small_value(big));
            mpz_mul_si(result->as.integer,result->as.integer,n);
        } else mpz_mul_si(result->as.integer,mlf_untag(big)->as.integer,n);
    } else {
        /* GMP accepts immutable operand pointers. Only immediate operands
         * need a temporary, avoiding two full bignum copies per operation. */
        mpz_t left, right;
        mpz_srcptr x, y;
        if (small_integer(a)) { mpz_init_set_si(left,small_value(a)); x = left; }
        else x = mlf_untag(a)->as.integer;
        if (small_integer(b)) { mpz_init_set_si(right,small_value(b)); y = right; }
        else y = mlf_untag(b)->as.integer;
        if (p == MUL_INTEGER) mpz_mul(result->as.integer,x,y);
        else if (p == QUOT_INTEGER) mpz_tdiv_q(result->as.integer,x,y);
        else mpz_tdiv_r(result->as.integer,x,y);
        if (small_integer(a)) mpz_clear(left);
        if (small_integer(b)) mpz_clear(right);
    }
    return compact_big_integer(result);
}

static MlfValue *read_big_integer(MlfValue *entry) {
    MlfObj *s = expect(entry, STRING);
    size_t n = s->as.string.length, i = 0;
    const char *bytes = s->as.string.bytes;
    if (n && (bytes[0] == '-' || bytes[0] == '+')) ++i;
    if (i == n) fail("invalid integer input");
    for (; i < n; ++i) if (bytes[i] < '0' || bytes[i] > '9') fail("invalid integer input");
    MlfValue *result = big_integer(bytes + (bytes[0] == '+'));
    MLF_KEEP_ALIVE(s);
    return result;
}

static int big_integer_compare(MlfValue *a, MlfValue *b) {
    a = expect_value(a, BIG_INTEGER); b = expect_value(b, BIG_INTEGER);
    if (small_integer(a) && small_integer(b)) return (small_value(a) > small_value(b)) - (small_value(a) < small_value(b));
    if (small_integer(a)) {
        int order = mpz_cmp_si(mlf_untag(b)->as.integer, (int64_t)small_value(a));
        return (order < 0) - (order > 0);
    }
    if (small_integer(b)) return mpz_cmp_si(mlf_untag(a)->as.integer, (int64_t)small_value(b));
    return mpz_cmp(mlf_untag(a)->as.integer, mlf_untag(b)->as.integer);
}


static MlfValue *int_to_integer(MlfValue *entry) {
    entry = expect_value(entry, INTEGER);
    if (small_integer(entry)) return entry;
    MlfObj *result = value(BIG_INTEGER);
    mpz_init_set_si(result->as.integer,mlf_untag(entry)->as.fixed_integer);
    register_big_integer(result);
    return mlf_tag_whnf(result);
}
static MlfValue *integer_to_int(MlfValue *entry) {
    entry = expect_value(entry, BIG_INTEGER);
    if (small_integer(entry)) return entry;
    MlfObj *obj = mlf_untag(entry);
    uint64_t bits = mpz_get_ui(obj->as.integer);
    if (mpz_sgn(obj->as.integer) < 0) bits = UINT64_C(0) - bits;
    return fixed_integer(integer_bits(bits));
}
static MlfValue *integer_bit_count(Primitive p, MlfValue *entry) {
    uint64_t bits = (uint64_t)unbox_integer(entry);
    if (p == POP_COUNT_INT) return small(__builtin_popcountll(bits));
    if (!bits) return small(64);
    return small(p == COUNT_LEADING_ZEROS_INT ? __builtin_clzll(bits) : __builtin_ctzll(bits));
}

int64_t mlf_truth(MlfValue *entry) {
    MlfValue *b = expect_value(entry, MLF_BOOLEAN);
    return boolean_value(b) ? ((uintptr_t)b == 6) : mlf_untag(b)->as.boolean;
}

static uint64_t bounded_integer(MlfValue *entry, uint64_t limit, const char *error) {
    int64_t n = unbox_integer(entry);
    if (n < 0 || (uint64_t)n > limit) fail(error);
    return (uint64_t)n;
}

static double unbox_double(MlfValue *entry) { return expect(entry, DOUBLE)->as.floating; }

uint8_t mlf_byte(MlfValue *entry) {
    return (uint8_t)bounded_integer(entry,255,"byte value must be between 0 and 255");
}

double mlf_int_to_double(MlfValue *entry) { return (double)unbox_integer(entry); }
static double big_integer_to_double(MlfValue *entry) {
    /* Decimal conversion rounds to nearest, unlike mpz_get_d's truncation. */
    MlfObj *decimal = mlf_untag(show_big_integer(entry));
    return strtod(decimal->as.string.bytes,NULL);
}

static MlfValue *format_double(MlfValue *places, MlfValue *entry) {
    /* Match the strict left-to-right arguments of saturated generated calls,
     * including when the primitive escapes and is applied by the runtime. */
    places = expect_value(places,INTEGER);
    double n = unbox_double(entry);
    int precision = (int)bounded_integer(places,17,"Double precision must be between 0 and 17");
    if (isnan(n)) return mlf_string("NaN",3);
    if (isinf(n)) return n < 0 ? mlf_string("-Infinity",9) : mlf_string("Infinity",8);
    /* binary64 needs at most 309 integer digits, a sign, dot and 17 decimals.
     * The runtime never changes the initial C locale or rounding mode. */
    char text[384];
    int length = snprintf(text,sizeof(text),"%.*f",precision,n);
    if (length < 0 || (size_t)length >= sizeof(text)) fail("Double formatting failed");
    return mlf_string(text,(uint64_t)length);
}

static MlfValue *array_write_action(Tag tag, MlfValue *a, MlfValue *i, MlfValue *x) {
    MlfObj *result = value_uninit(tag);
    result->as.array_write.array = a;
    result->as.array_write.index = i;
    result->as.array_write.entry = x;
    return mlf_tag_whnf(result);
}

/* The private index slot retains the generated string ABI. ASCII needs only
 * a marker. Mostly ASCII text stores correction events after multibyte scalars;
 * dense Unicode keeps its direct table. A cached event interval makes sequential
 * indexing constant time without a size_t entry for every ASCII character. */
/* Its address denotes a validated all-ASCII string. Generated code may compare
 * the address, but must not read or modify the sentinel's contents. */
size_t mlf_ascii_string_indices;
#define ascii_string_indices mlf_ascii_string_indices
static size_t *string_indices(MlfObj *text) {
    if (text->as.string.indices) return text->as.string.indices;
    const unsigned char *bytes = (const unsigned char *)text->as.string.bytes;
    size_t length = text->as.string.length, count = 0;
    /* 8-byte SWAR ASCII fast scan (alignment- & aliasing-safe via memcpy). */
    while (count + 8u <= length) {
        uint64_t w;
        memcpy(&w, bytes + count, sizeof(w));
        if (w & UINT64_C(0x8080808080808080)) break;
        count += 8u;
    }
    while (count < length && bytes[count] < 0x80u) ++count;
    if (count == length) {
        text->as.string.indices = &ascii_string_indices;
        return &ascii_string_indices;
    }
    if (!valid_utf8(bytes,length)) fail("invalid Unicode scalar");
    count = 0;
    size_t multibyte = 0;
    for (size_t i = 0; i < length; ++i) if ((bytes[i] & 0xc0) != 0x80) {
        ++count;
        if (bytes[i] >= 0xc0) ++multibyte;
    }
    if (count > SIZE_MAX / sizeof(size_t) - 2) fail("string too large");
    if (6 + 2 * multibyte < count + 2) {
        /* Header: sentinel, scalar count, event count, cached inclusive
         * lower/upper bounds, cached byte correction. Each event stores the
         * scalar boundary after a multibyte character and its byte correction.
         * A real dense count cannot reach the sentinel after the size check. */
        size_t *indices = allocate_raw_uninit((6 + 2 * multibyte) * sizeof(size_t));
        indices[0] = SIZE_MAX;
        indices[1] = count;
        indices[2] = multibyte;
        size_t next = 6, scalar = 0;
        for (size_t i = 0; i < length; ++scalar) {
            unsigned lead = bytes[i];
            size_t width = lead < 0x80 ? 1 : lead < 0xe0 ? 2 : lead < 0xf0 ? 3 : 4;
            i += width;
            if (width > 1) {
                indices[next++] = scalar + 1;
                indices[next++] = i - scalar - 1;
            }
        }
        indices[3] = 0;
        indices[4] = indices[6] - 1;
        indices[5] = 0;
        text->as.string.indices = indices;
        if (!in_nursery(text) && !old_is_live_obj_ptr(text)) {
            nursery_register_static_roots(&text->as.string.indices, &text->as.string.indices + 1);
        }
        return indices;
    }
    size_t *indices = allocate_raw_uninit((count + 2) * sizeof(size_t));
    indices[0] = count;
    size_t next = 1;
    for (size_t i = 0; i < length; ++i) if ((bytes[i] & 0xc0) != 0x80) indices[next++] = i;
    indices[next] = length;
    text->as.string.indices = indices;
    if (!in_nursery(text) && !old_is_live_obj_ptr(text)) {
        nursery_register_static_roots(&text->as.string.indices, &text->as.string.indices + 1);
    }
    return indices;
}

static size_t string_index_count(MlfObj *text, size_t *indices) {
    return indices == &ascii_string_indices ? text->as.string.length :
        indices[0] == SIZE_MAX ? indices[1] : indices[0];
}

static size_t string_byte_offset(size_t *indices, size_t scalar) {
    if (indices[0] != SIZE_MAX) return indices[scalar + 1];
    if (scalar < indices[3] || scalar > indices[4]) {
        /* Upper-bound search also accepts the final boundary for slicing. */
        size_t low = 0, high = indices[2];
        while (low < high) {
            size_t middle = low + (high - low) / 2;
            if (indices[6 + 2 * middle] <= scalar) low = middle + 1;
            else high = middle;
        }
        indices[3] = low ? indices[6 + 2 * (low - 1)] : 0;
        indices[4] = low < indices[2] ? indices[6 + 2 * low] - 1 : indices[1];
        indices[5] = low ? indices[7 + 2 * (low - 1)] : 0;
    }
    return scalar + indices[5];
}

static size_t string_length(MlfObj *text) {
    return string_index_count(text,string_indices(text));
}

static MlfValue *string_code_at(MlfValue *text, MlfValue *index) {
    MlfObj *t = expect(text,STRING);
    index = expect_value(index,INTEGER);
    size_t *indices = string_indices(t);
    size_t count = string_index_count(t,indices);
    if (!count) fail("string index out of bounds");
    size_t i = (size_t)bounded_integer(index,count-1,"string index out of bounds");
    const unsigned char *bytes = (const unsigned char *)t->as.string.bytes;
    if (indices == &ascii_string_indices) return small((int64_t)bytes[i]);
    size_t position = string_byte_offset(indices,i), end = string_byte_offset(indices,i+1);
    unsigned scalar = bytes[position++];
    if (scalar >= 0xc0) scalar &= end-position == 1 ? 0x1f : end-position == 2 ? 0x0f : 7;
    while (position < end) scalar = (scalar << 6) | (bytes[position++] & 0x3f);
    return small((int64_t)scalar);
}

MlfValue *mlf_string_length(MlfValue *text) {
    return small((int64_t)string_length(expect(text, STRING)));
}

/* Native strings validate and cache scalar indices lazily. The codec already
 * asks for scalar length before byte length; that established cache is reused.
 * Standalone calls retain the same Unicode validation as stringLength. */
MlfValue *mlf_string_utf8_length(MlfValue *text) {
    MlfObj *t = expect(text, STRING);
    if (t->as.string.length > INT64_MAX) fail("string too large");
    (void)string_indices(t);
    return small((int64_t)t->as.string.length);
}

MlfValue *mlf_string_code_at(MlfValue *text, MlfValue *index) {
    return string_code_at(text, index);
}

static MlfValue *string_slice(MlfValue *text, MlfValue *offset, MlfValue *count) {
    MlfObj *t = expect(text,STRING);
    offset = expect_value(offset,INTEGER);
    count = expect_value(count,INTEGER);
    size_t *indices = string_indices(t);
    size_t scalars = string_index_count(t,indices);
    size_t start = (size_t)bounded_integer(offset,scalars,"string slice out of bounds");
    size_t length = (size_t)bounded_integer(count,scalars-start,"string slice out of bounds");
    if (indices == &ascii_string_indices) {
        MlfValue *result = mlf_string(t->as.string.bytes + start,length);
        MLF_KEEP_ALIVE(t);
        MlfObj *res_obj = mlf_untag(result);
        if (res_obj->as.string.indices != &ascii_string_indices) {
            res_obj->as.string.indices = &ascii_string_indices;
        }
        return result;
    }
    size_t first = string_byte_offset(indices,start);
    size_t last = string_byte_offset(indices,start+length);
    MlfValue *result = mlf_string(t->as.string.bytes + first,last-first);
    MLF_KEEP_ALIVE(t);
    return result;
}

static MlfValue *string_from_code(MlfValue *entry) {
    unsigned scalar = (unsigned)bounded_integer(entry,0x10ffff,"invalid Unicode scalar");
    if (scalar >= 0xd800 && scalar <= 0xdfff) fail("invalid Unicode scalar");
    unsigned char bytes[4];
    size_t count;
    if (scalar < 0x80) { count = 1; bytes[0] = (unsigned char)scalar; }
    else if (scalar < 0x800) {
        count = 2; bytes[0] = 0xc0 | (scalar >> 6); bytes[1] = 0x80 | (scalar & 0x3f);
    } else if (scalar < 0x10000) {
        count = 3; bytes[0] = 0xe0 | (scalar >> 12); bytes[1] = 0x80 | ((scalar >> 6) & 0x3f); bytes[2] = 0x80 | (scalar & 0x3f);
    } else {
        count = 4; bytes[0] = 0xf0 | (scalar >> 18); bytes[1] = 0x80 | ((scalar >> 12) & 0x3f);
        bytes[2] = 0x80 | ((scalar >> 6) & 0x3f); bytes[3] = 0x80 | (scalar & 0x3f);
    }
    return mlf_string((const char *)bytes,count);
}

/* Fixed canonical constructor ABI, shared with LLVM.entryConstructors.
 * Legacy tag0 is a private tombstone; ()=1, []=2, (:)=3, tuples2..4=4..6. */
enum { SOURCE_NIL = 2, SOURCE_CONS = 3, SOURCE_STACK_FRAME = 7 };

static inline MlfValue *expect_string_fast(MlfValue *v) {
    if (MLF_LIKELY(is_whnf_fast(v) && !is_immediate(v))) {
        MlfObj *o = mlf_untag(v);
        if (MLF_LIKELY(o->tag == STRING)) return v;
    }
    return expect_value(v, STRING);
}

typedef struct {
    MlfValue *head;
    MlfValue *tail;
} MlfListStep;

/* Call only with a forced value. The canonical packed pair exposes both
 * fields without another tag query or a second demand on the original cell. */
static inline int packed_list_cons(MlfValue *cell) {
    return !is_immediate(cell) &&
           nursery_read_u64(mlf_untag(cell)) ==
               mlf_pack_ctor_header(CONSTRUCTOR_PACKED, 2u, (uint64_t)SOURCE_CONS);
}

static inline MlfListStep unpack_list_cons(MlfValue *cell) {
    MlfValue **fields = ctor_fields_ptr(mlf_untag(cell));
    if (MLF_UNLIKELY(!fields[0])) fail("missing runtime value");
    return (MlfListStep){fields[0], fields[1]};
}

static MLF_NOINLINE MlfListStep list_step_slow(MlfValue *cell, const char *err_msg) {
    cell = force_fast(cell);
    if (MLF_LIKELY(packed_list_cons(cell))) return unpack_list_cons(cell);
    int64_t tag = mlf_tag(cell);
    if (tag == SOURCE_NIL) return (MlfListStep){NULL, NULL};
    if (tag != SOURCE_CONS) fail(err_msg);
    MlfValue *head = mlf_field(cell, 0);
    if (MLF_UNLIKELY(!head)) fail("missing runtime value");
    return (MlfListStep){head, mlf_field(cell, 1)};
}

/* Fast canonical list step: returns {NULL, NULL} on SOURCE_NIL, {head, tail} on
 * SOURCE_CONS (rejecting NULL head to match mlf_force()'s missing-value contract
 * without forcing tail), or fails with `err_msg` on invalid constructors.
 * Returned in registers to avoid address-taken stack slots in recursive callers. */
static inline MlfListStep list_step_fast(MlfValue *cell, const char *err_msg) {
    if (cell == (MlfValue *)(uintptr_t)(((uint64_t)SOURCE_NIL << 3) | 4u))
        return (MlfListStep){NULL, NULL};
    if (MLF_LIKELY(is_whnf_fast(cell) && !is_immediate(cell))) {
        MlfObj *o = mlf_untag(cell);
        if (MLF_LIKELY(nursery_read_u64(o) == mlf_pack_ctor_header(CONSTRUCTOR_PACKED, 2u, (uint64_t)SOURCE_CONS))) {
            MlfValue **f = ctor_fields_ptr(o);
            MlfValue *head = f[0];
            if (MLF_UNLIKELY(!head)) fail("missing runtime value");
            return (MlfListStep){head, f[1]};
        }
    }
    return list_step_slow(cell, err_msg);
}

static MlfObj *concat_scratch_pieces[64];
static int concat_scratch_in_use = 0;

static MLF_NOINLINE MlfValue *concat_string_list_finish(
    MlfValue **roots, size_t length, size_t n_pieces, int all_ascii, int use_cache, uint64_t gc_before) {
    if (length == 0) {
        return mlf_tag_whnf_const(&mlf_static_empty_string);
    }
    if (length == 1) {
        unsigned char byte = 0;
        if (use_cache && n_pieces <= 64u && (nursery_stats.minor_gcs + old_stats.major_gcs) == gc_before) {
            for (size_t i = 0; i < n_pieces; ++i) {
                if (concat_scratch_pieces[i]->as.string.length) {
                    byte = (unsigned char)concat_scratch_pieces[i]->as.string.bytes[0];
                    break;
                }
            }
        } else {
            roots[2] = roots[0];
            for (;;) {
                MlfListStep step = list_step_fast(roots[2], "expected canonical string list");
                if (!step.head) break;
                roots[2] = step.tail;
                MlfObj *piece = mlf_untag(expect_string_fast(step.head));
                if (piece->as.string.length) {
                    byte = (unsigned char)piece->as.string.bytes[0];
                    break;
                }
            }
        }
        return mlf_tag_whnf_const(&mlf_static_byte_strings[byte]);
    }

    MlfObj *out_obj = alloc_string_storage(length);
    roots[3] = mlf_tag_whnf(out_obj);
    size_t offset = 0;
    if (use_cache && n_pieces <= 64u && (nursery_stats.minor_gcs + old_stats.major_gcs) == gc_before) {
        char *dst_bytes = out_obj->as.string.bytes;
        for (size_t i = 0; i < n_pieces; ++i) {
            size_t plen = concat_scratch_pieces[i]->as.string.length;
            if (plen) {
                memcpy(dst_bytes + offset, concat_scratch_pieces[i]->as.string.bytes, plen);
                offset += plen;
            }
        }
    } else {
        roots[2] = roots[0];
        for (;;) {
            MlfListStep step = list_step_fast(roots[2], "expected canonical string list");
            if (!step.head) break;
            roots[2] = step.tail;
            MlfObj *piece = mlf_untag(expect_string_fast(step.head));
            size_t plen = piece->as.string.length;
            if (plen) {
                memcpy(mlf_untag(roots[3])->as.string.bytes + offset, piece->as.string.bytes, plen);
                offset += plen;
            }
        }
    }
    MlfObj *final_obj = mlf_untag(roots[3]);
    final_obj->as.string.bytes[length] = 0;
    if (all_ascii) final_obj->as.string.indices = &ascii_string_indices;
    MLF_KEEP_ALIVE(roots[0]);
    return roots[3];
}

static MLF_NOINLINE MlfValue *concat_string_list_multi_reentrant(
    MlfValue *pieces, MlfValue *first, MlfValue *head2, MlfValue *tail2) {
    /* Compact rooted re-entrant path (used when an outer concat owns scratch):
     * avoids scratch bookkeeping registers so per-layer stack stays <= baseline
     * across deeply nested multi-element lazy chains such as concat(["", x]). */
    MlfValue *roots[4] = {pieces, first, tail2, NULL};
    MlfRoots frame;
    mlf_roots_enter(&frame, 4, roots);
    MlfObj *first_obj = mlf_untag(roots[1]);
    size_t length = first_obj->as.string.length;
    int all_ascii = (first_obj->as.string.indices == &ascii_string_indices);

    MlfListStep s2 = {head2, tail2};
    for (;;) {
        roots[2] = s2.tail;
        MlfObj *piece = mlf_untag(expect_string_fast(s2.head));
        size_t plen = piece->as.string.length;
        if (plen >= SIZE_MAX - length) fail("string too large");
        length += plen;
        if (piece->as.string.indices != &ascii_string_indices) all_ascii = 0;
        s2 = list_step_fast(roots[2], "expected canonical string list");
        if (!s2.head) break;
    }

    MlfValue *result = concat_string_list_finish(roots, length, 0u, all_ascii, 0, 0u);
    mlf_roots_leave(&frame);
    return result;
}

static MLF_NOINLINE MlfValue *concat_string_list_multi(
    MlfValue *pieces, MlfValue *first, MlfValue *head2, MlfValue *tail2) {
    /* Non-reentrant fast path (called only when !concat_scratch_in_use). Retain
     * base value pointers while forcing lazy fragments and while the final
     * allocation can collect; snapshot gc_before BEFORE caching first_obj &
     * forcing elements 2..N so scratch is used ONLY when zero GC fired. */
    MlfValue *roots[4] = {pieces, first, tail2, NULL};
    MlfRoots frame;
    mlf_roots_enter(&frame, 4, roots);
    concat_scratch_in_use = 1;
    uint64_t gc_before = nursery_stats.minor_gcs + old_stats.major_gcs;
    size_t n_pieces = 0;
    int all_ascii = 1;
    MlfObj *first_obj = mlf_untag(roots[1]);
    size_t length = first_obj->as.string.length;
    if (first_obj->as.string.indices != &ascii_string_indices) all_ascii = 0;
    concat_scratch_pieces[n_pieces++] = first_obj;

    MlfListStep s2 = {head2, tail2};
    for (;;) {
        roots[2] = s2.tail;
        MlfObj *piece = mlf_untag(expect_string_fast(s2.head));
        size_t plen = piece->as.string.length;
        if (plen >= SIZE_MAX - length) fail("string too large");
        length += plen;
        if (piece->as.string.indices != &ascii_string_indices) all_ascii = 0;
        if (n_pieces < 64u) concat_scratch_pieces[n_pieces] = piece;
        ++n_pieces;
        s2 = list_step_fast(roots[2], "expected canonical string list");
        if (!s2.head) break;
    }

    MlfValue *result = concat_string_list_finish(roots, length, n_pieces, all_ascii, 1, gc_before);
    concat_scratch_in_use = 0;
    mlf_roots_leave(&frame);
    return result;
}

MlfValue *mlf_concat_string_list(MlfValue *pieces) {
    MlfListStep s1 = list_step_fast(pieces, "expected canonical string list");
    if (!s1.head) return mlf_tag_whnf_const(&mlf_static_empty_string);
    MlfValue *first = expect_string_fast(s1.head);
    MlfListStep s2 = list_step_fast(s1.tail, "expected canonical string list");
    if (!s2.head) return first;
    if (MLF_UNLIKELY(concat_scratch_in_use))
        return concat_string_list_multi_reentrant(pieces, first, s2.head, s2.tail);
    return concat_string_list_multi(pieces, first, s2.head, s2.tail);
}

static inline size_t decimal_size(size_t number) {
    if (number < 10u) return 1u;
    if (number < 100u) return 2u;
    if (number < 1000u) return 3u;
    size_t digits = 4u;
    number /= 10000u;
    while (number > 0u) { number /= 10u; ++digits; }
    return digits;
}

typedef struct {
    MlfObj *obj;
    size_t count;
    size_t digits;
} MlfPackFieldCache;

static MlfPackFieldCache pack_scratch_fields[64];
static int pack_scratch_in_use = 0;

static MLF_NOINLINE MlfValue *pack_string_fields_finish(
    MlfValue **roots, size_t length, size_t n_fields, int all_ascii, int use_cache, uint64_t gc_before) {
    MlfObj *out_obj = alloc_string_storage(length);
    roots[2] = mlf_tag_whnf(out_obj);
    size_t offset = 0;
    if (use_cache && n_fields <= 64u && (nursery_stats.minor_gcs + old_stats.major_gcs) == gc_before) {
        char *dst_bytes = out_obj->as.string.bytes;
        for (size_t i = 0; i < n_fields; ++i) {
            MlfObj *field_obj = pack_scratch_fields[i].obj;
            size_t count = pack_scratch_fields[i].count;
            size_t digits = pack_scratch_fields[i].digits;
            char *target = dst_bytes + offset;
            target[digits] = ':';
            size_t position = digits;
            do { target[--position] = (char)('0' + count % 10u); count /= 10u; } while (count);
            offset += digits + 1u;
            size_t blen = field_obj->as.string.length;
            if (blen) {
                memcpy(dst_bytes + offset, field_obj->as.string.bytes, blen);
                offset += blen;
            }
        }
    } else {
        roots[1] = roots[0];
        for (;;) {
            MlfListStep step = list_step_fast(roots[1], "expected canonical string list");
            if (!step.head) break;
            roots[1] = step.tail;
            roots[3] = expect_string_fast(step.head);
            MlfObj *field_obj = mlf_untag(roots[3]);
            MlfObj *cur_out = mlf_untag(roots[2]);
            size_t count = string_length(field_obj), digits = decimal_size(count);
            char *target = cur_out->as.string.bytes + offset;
            target[digits] = ':';
            size_t position = digits;
            do { target[--position] = (char)('0' + count % 10u); count /= 10u; } while (count);
            offset += digits + 1u;
            size_t blen = field_obj->as.string.length;
            if (blen) {
                memcpy(cur_out->as.string.bytes + offset, field_obj->as.string.bytes, blen);
                offset += blen;
            }
        }
    }
    MlfObj *final_obj = mlf_untag(roots[2]);
    final_obj->as.string.bytes[length] = 0;
    if (all_ascii) final_obj->as.string.indices = &ascii_string_indices;
    MLF_KEEP_ALIVE(roots[0]);
    return roots[2];
}

MlfValue *mlf_pack_string_fields(MlfValue *fields) {
    /* Keep the source spine, current field and result rooted through forcing,
     * Unicode indexing and output allocation, including without interior roots.
     * Use off-stack static scratch only for non-reentrant calls and snapshot
     * gc_before BEFORE pass 1 so scratch is used ONLY when zero GC fired
     * anywhere in pass 1 or output allocation. */
    MlfValue *roots[4] = {fields, fields, NULL, NULL};
    MlfRoots frame;
    mlf_roots_enter(&frame, 4, roots);
    int use_cache = !pack_scratch_in_use;
    if (use_cache) pack_scratch_in_use = 1;
    uint64_t gc_before = nursery_stats.minor_gcs + old_stats.major_gcs;
    size_t n_fields = 0;
    size_t length = 0, scalars = 0;
    int all_ascii = 1;
    for (;;) {
        MlfListStep step = list_step_fast(roots[1], "expected canonical string list");
        if (!step.head) break;
        roots[1] = step.tail;
        roots[3] = expect_string_fast(step.head);
        MlfObj *field_obj = mlf_untag(roots[3]);
        size_t *idx = string_indices(field_obj);
        size_t count = string_index_count(field_obj, idx);
        if (idx != &ascii_string_indices) all_ascii = 0;
        size_t digits = decimal_size(count);
        size_t extra = digits + 1u;
        size_t bytes = field_obj->as.string.length;
        if (extra > INT64_MAX - scalars || count > INT64_MAX - scalars - extra ||
            extra > INT64_MAX - length || bytes > INT64_MAX - length - extra)
            fail("string too large");
        length += extra + bytes;
        scalars += extra + count;
        if (use_cache && n_fields < 64u) {
            pack_scratch_fields[n_fields].obj = field_obj;
            pack_scratch_fields[n_fields].count = count;
            pack_scratch_fields[n_fields].digits = digits;
        }
        ++n_fields;
    }
    MlfValue *result = length == 0
        ? mlf_tag_whnf_const(&mlf_static_empty_string)
        : pack_string_fields_finish(roots, length, n_fields, all_ascii, use_cache, gc_before);
    if (use_cache) pack_scratch_in_use = 0;
    mlf_roots_leave(&frame);
    return result;
}

/* Compact callbacks use the closure's inline slots. The caller fills
 * every slot before the next safepoint, including on the fallback path. */
static inline MlfObj *compact_captures(Tag tag, MlfCode code, size_t n) {
    char *p = mlf_nursery_fast.cursor;
    if (n <= 2u && p && (size_t)(mlf_nursery_fast.limit - p) >= 32u) {
        MlfObj *o = value_uninit(tag);
        o->aux = (uint16_t)n;
        o->as.closure.code = code;
        return o;
    }
    return alloc_compact_code_value(tag, code, n);
}

static MlfValue *text_chars_step(MlfEnv *env, MlfValue *ignored);

/* Demand one character at a time. Validate the whole string on first
 * demand just as string_length does. A tail stores the text and next
 * scalar index together, without allocating a separate environment. */
static MlfValue *text_chars_at(MlfValue *text, size_t index) {
    MlfObj *t = mlf_untag(text);
    size_t *indices = string_indices(t);
    if (index == string_index_count(t, indices)) return mlf_constructor(SOURCE_NIL, 0);
    MlfValue *head = indices == &ascii_string_indices
        ? small((unsigned char)t->as.string.bytes[index])
        : string_code_at(text, small((int64_t)index));
    MlfObj *next = compact_captures(THUNK, text_chars_step, 2u);
    MlfValue **slots = compact_slots_ptr(next);
    slots[0] = text;
    slots[1] = small((int64_t)index + 1);
    return mlf_constructor2(SOURCE_CONS, head, mlf_tag_deferred(next));
}

static MlfValue *text_chars_step(MlfEnv *env, MlfValue *ignored) {
    (void)ignored;
    int64_t index = small_value(env->slots[1]);
    if (MLF_UNLIKELY(index < 0)) fail("text index overflow");
    return text_chars_at(env->slots[0], (size_t)index);
}

static MlfValue *text_to_chars(MlfValue *text) {
    return text_chars_at(expect_value(text, STRING), 0);
}

static char text_chars_scratch[512];
static int text_chars_scratch_in_use = 0;

typedef struct {
    char *bytes;
    size_t capacity;
} MlfCharBuf;

static MLF_NOINLINE MlfCharBuf text_from_chars_grow(char *bytes, size_t size, size_t capacity) {
    if (capacity > SIZE_MAX / 2u) fail("string too large");
    size_t new_cap = capacity ? capacity * 2u : 64u;
    if (bytes == text_chars_scratch) {
        char *heap = (char *)allocate(new_cap);
        memcpy(heap, text_chars_scratch, size);
        bytes = heap;
        text_chars_scratch_in_use = 0;
    } else if (!bytes) {
        bytes = (char *)allocate(new_cap);
    } else {
        char *heap = (char *)realloc(bytes, new_cap);
        if (!heap) fail("out of memory");
        bytes = heap;
    }
    return (MlfCharBuf){bytes, new_cap};
}

static MLF_NOINLINE size_t text_from_chars_put_utf8(char *dst, unsigned scalar) {
    if (scalar < 0x800u) {
        dst[0] = (char)(0xc0u | (scalar >> 6));
        dst[1] = (char)(0x80u | (scalar & 0x3fu));
        return 2u;
    }
    if (scalar < 0x10000u) {
        dst[0] = (char)(0xe0u | (scalar >> 12));
        dst[1] = (char)(0x80u | ((scalar >> 6) & 0x3fu));
        dst[2] = (char)(0x80u | (scalar & 0x3fu));
        return 3u;
    }
    dst[0] = (char)(0xf0u | (scalar >> 18));
    dst[1] = (char)(0x80u | ((scalar >> 12) & 0x3fu));
    dst[2] = (char)(0x80u | ((scalar >> 6) & 0x3fu));
    dst[3] = (char)(0x80u | (scalar & 0x3fu));
    return 4u;
}

static MLF_NOINLINE MlfValue *text_from_chars_finish(char *bytes, size_t size, int all_ascii) {
    MlfValue *result = mlf_string(bytes ? bytes : "", size);
    if (all_ascii && size >= 2u) {
        mlf_untag(result)->as.string.indices = &ascii_string_indices;
    }
    if (bytes == text_chars_scratch) {
        text_chars_scratch_in_use = 0;
    } else if (bytes) {
        free(bytes);
    }
    return result;
}

static MlfValue *text_from_chars(MlfValue *chars) {
    char *bytes = NULL;
    size_t size = 0, capacity = 0;
    if (!text_chars_scratch_in_use) {
        text_chars_scratch_in_use = 1;
        bytes = text_chars_scratch;
        capacity = sizeof(text_chars_scratch);
    }
    int all_ascii = 1;
    for (;;) {
        MlfListStep step = list_step_fast(chars, "expected canonical character list");
        if (!step.head) break;
        MlfValue *head = step.head;
        unsigned scalar;
        if (MLF_LIKELY(small_integer(head))) {
            int64_t n = small_value(head);
            if (MLF_UNLIKELY(n < 0 || n > 0x10ffff)) fail("invalid Unicode scalar");
            scalar = (unsigned)n;
        } else {
            scalar = (unsigned)bounded_integer(head, 0x10ffff, "invalid Unicode scalar");
        }
        if (MLF_UNLIKELY(scalar >= 0xd800u && scalar <= 0xdfffu)) fail("invalid Unicode scalar");
        if (MLF_UNLIKELY(size + 4u > capacity)) {
            MlfCharBuf grown = text_from_chars_grow(bytes, size, capacity);
            bytes = grown.bytes;
            capacity = grown.capacity;
        }
        if (MLF_LIKELY(scalar < 0x80u)) {
            bytes[size++] = (char)scalar;
        } else {
            all_ascii = 0;
            size += text_from_chars_put_utf8(bytes + size, scalar);
        }
        chars = step.tail;
    }
    return text_from_chars_finish(bytes, size, all_ascii);
}
/* Managed source stacks retain lazy frame fields. The opaque representation
 * is not a new ordinary class dictionary and does not simulate machine stacks. */
static MlfValue *push_call_stack(MlfValue *frame, MlfValue *stack) {
    if (mlf_tag(frame) != SOURCE_STACK_FRAME) fail("expected source stack frame");
    stack = expect_value(stack, CALL_STACK);
    MlfObj *result = value(CALL_STACK);
    result->as.application.function = frame;
    result->as.application.argument = stack;
    return mlf_tag_whnf(result);
}
static MlfValue *chars_append_step(MlfEnv *env, MlfValue *ignored) {
    (void)ignored;
    MlfValue *left = mlf_env_get(env, 0), *right = mlf_env_get(env, 1);
    if (mlf_tag(left) == SOURCE_NIL) return right;
    if (mlf_tag(left) != SOURCE_CONS) fail("expected canonical character list");
    MlfEnv *next = mlf_env_new(2);
    mlf_env_set(next, 0, mlf_field(left, 1));
    mlf_env_set(next, 1, right);
    return mlf_constructor2(SOURCE_CONS, mlf_field(left, 0), mlf_thunk(chars_append_step, next));
}
static MlfValue *chars_append(MlfValue *left, MlfValue *right) {
    MlfEnv *env = mlf_env_new(2);
    mlf_env_set(env, 0, left);
    mlf_env_set(env, 1, right);
    return mlf_thunk(chars_append_step, env);
}
static void source_coordinates(MlfValue *frame) {
    /* GHC SrcLoc's four machine-Int fields are strict once its location is
     * demanded, even though the end coordinates are not pretty-printed. */
    for (unsigned i = 4; i < 8; ++i) {
        (void)expect_value(mlf_field(frame, i), INTEGER);
    }
}
static MlfValue *stack_segment(MlfEnv *env, MlfValue *ignored) {
    (void)ignored;
    MlfValue *stack_val = expect_value(mlf_env_get(env, 0), CALL_STACK);
    MlfObj *stack = mlf_untag(stack_val);
    MlfValue *frame = stack->as.application.function;
    if (!frame) return mlf_constructor(SOURCE_NIL, 0);
    unsigned part = (unsigned)bounded_integer(mlf_env_get(env, 1), 12, "invalid stack segment");
    if (part == 12) {
        MlfEnv *next = mlf_env_new(2);
        mlf_env_set(next, 0, stack->as.application.argument);
        mlf_env_set(next, 1, small(0));
        return mlf_thunk(stack_segment, next);
    }
    MlfValue *text;
    switch (part) {
    case 0: text = mlf_string("\n  ", 3); break;
    case 1: text = mlf_field(frame, 0); break;
    case 2: text = mlf_string(", called at ", 12); break;
    case 3: source_coordinates(frame); text = mlf_field(frame, 3); break;
    case 4: case 6: case 10: text = mlf_string(":", 1); break;
    case 5: text = show_integer(mlf_field(frame, 4)); break;
    case 7: text = show_integer(mlf_field(frame, 5)); break;
    case 8: text = mlf_string(" in ", 4); break;
    case 9: text = mlf_field(frame, 1); break;
    default: text = mlf_field(frame, 2); break;
    }
    MlfEnv *next = mlf_env_new(2);
    mlf_env_set(next, 0, stack_val);
    mlf_env_set(next, 1, small((int64_t)part + 1));
    return chars_append(text_to_chars(text), mlf_thunk(stack_segment, next));
}
static MlfValue *pretty_call_stack(MlfValue *stack) {
    MlfValue *stack_val = expect_value(stack, CALL_STACK);
    if (!mlf_untag(stack_val)->as.application.function) return mlf_constructor(SOURCE_NIL, 0);
    MlfEnv *env = mlf_env_new(2);
    mlf_env_set(env, 0, stack_val);
    mlf_env_set(env, 1, small(0));
    const char *header = "CallStack (from HasCallStack):";
    return force_fast(chars_append(text_to_chars(mlf_string(header, strlen(header))),
                                   mlf_thunk(stack_segment, env)));
}
/* Only uncaught diagnostics demand message/context strings. Valid surrogate
 * Char values are escaped here, rather than altering the typed error channel. */
static void write_diagnostic_chars(MlfValue *chars) {
    while (mlf_tag(chars) != SOURCE_NIL) {
        if (mlf_tag(chars) != SOURCE_CONS) fail("expected canonical character list");
        MlfValue *ch = mlf_field(chars, 0);
        unsigned code = (unsigned)bounded_integer(ch, 0x10ffff, "invalid Char codepoint");
        if (code >= 0xd800 && code <= 0xdfff) fprintf(stderr, "\\u%04x", code);
        else {
            MlfObj *piece = mlf_untag(string_from_code(ch));
            fwrite(piece->as.string.bytes, 1, piece->as.string.length, stderr);
        }
        chars = mlf_field(chars, 1);
    }
}
static void write_io_error(MlfValue *error) {
    fputs("user error (", stderr);
    write_diagnostic_chars(expect(error, IO_ERROR_VALUE)->as.indirect);
    fputc(')', stderr);
}
static _Noreturn void uncaught_io_error(MlfValue *error, MlfValue *stack, MlfValue *contexts) {
    fputs("Runtime: ", stderr);
    write_io_error(error);
    fputc('\n', stderr);
    while (mlf_tag(contexts) != SOURCE_NIL) {
        fputs("While handling ", stderr);
        write_io_error(mlf_field(contexts, 0));
        fputc('\n', stderr);
        contexts = mlf_field(contexts, 1);
    }
    if (stack) {
        MlfValue *chars = pretty_call_stack(stack);
        if (mlf_tag(chars) != SOURCE_NIL) {
            write_diagnostic_chars(chars);
            fputc('\n', stderr);
        }
    }
    cleanup();
    exit(1);
}

/* The single runtime coordinator remembers just the unused prefix of its
 * latest heap concatenation. The address is a weak key, never dereferenced.
 * Only a major collection can recycle SPAN_RAW bytes. Test the epoch after
 * forcing both inputs and allocating the header, before any prefix write. */
static MLF_NOINLINE MlfObj *concat_string_heap(MlfObj *a, MlfObj *b, size_t length) {
    static uintptr_t front;
    static size_t available;
    static uint64_t major;
    MlfObj *result = value(STRING);
    size_t left = a->as.string.length;
    char *bytes;
    if (major == old_stats.major_gcs && front == (uintptr_t)b->as.string.bytes && left <= available) {
        /* Every published view starts at or after front. Consume the prefix
         * exactly once, without rewriting the shared suffix or its NUL. A
         * second prepend to the same suffix will miss the advanced front. */
        bytes = b->as.string.bytes - left;
        available -= left;
    } else {
        char *base = allocate_raw_uninit(length + 1u);
        available = old_claim_raw_capacity(base, length + 1u) - (length + 1u);
        bytes = base + available;
        memcpy(bytes + left, b->as.string.bytes, b->as.string.length);
        bytes[length] = 0;
        major = old_stats.major_gcs;
    }
    memcpy(bytes, a->as.string.bytes, left);
    front = (uintptr_t)bytes;
    result->as.string.length = length;
    result->as.string.bytes = bytes;
    result->as.string.indices = NULL;
    return result;
}

static MlfValue *concat_string_pair(MlfValue *a, MlfValue *b) {
    MlfValue *va = expect_string_fast(a), *vb = expect_string_fast(b);
    MlfObj *oa = mlf_untag(va), *ob = mlf_untag(vb);
    size_t left = oa->as.string.length, right = ob->as.string.length;
    if (right >= SIZE_MAX - left) fail("string too large");
    if (!left) return vb;
    if (!right) return va;
    int both_ascii = (oa->as.string.indices == &ascii_string_indices) &&
                     (ob->as.string.indices == &ascii_string_indices);
    size_t length = left + right;
    MlfObj *result;
    if (length > MLF_STRING_INLINE_MAX) {
        result = concat_string_heap(oa, ob, length);
    } else {
        result = alloc_string_storage(length);
        memcpy(result->as.string.bytes, oa->as.string.bytes, left);
        memcpy(result->as.string.bytes + left, ob->as.string.bytes, right);
        result->as.string.bytes[length] = 0;
    }
    if (both_ascii) result->as.string.indices = &ascii_string_indices;
    MLF_KEEP_ALIVE(oa);
    MLF_KEEP_ALIVE(ob);
    return mlf_tag_whnf(result);
}

static MlfValue *eq_string_pair(MlfValue *a, MlfValue *b) {
    MlfValue *va = expect_string_fast(a);
    if (va == b) return mlf_boolean(1);
    MlfValue *vb = expect_string_fast(b);
    if (va == vb) return mlf_boolean(1);
    MlfObj *oa = mlf_untag(va), *ob = mlf_untag(vb);
    size_t left = oa->as.string.length;
    if (left != ob->as.string.length) return mlf_boolean(0);
    if (left == 0u) return mlf_boolean(1);
    if (oa->as.string.bytes[0] != ob->as.string.bytes[0]) return mlf_boolean(0);
    return mlf_boolean(left == 1u || !memcmp(oa->as.string.bytes + 1, ob->as.string.bytes + 1, left - 1u));
}

static MlfValue *compare_string(MlfValue *a, MlfValue *b) {
    MlfValue *va = expect_string_fast(a);
    if (va == b) return small(0);
    MlfValue *vb = expect_string_fast(b);
    if (va == vb) return small(0);
    MlfObj *oa = mlf_untag(va), *ob = mlf_untag(vb);
    size_t left = oa->as.string.length, right = ob->as.string.length;
    size_t common = left < right ? left : right;
    const unsigned char *pa = (const unsigned char *)oa->as.string.bytes;
    const unsigned char *pb = (const unsigned char *)ob->as.string.bytes;
    if (common > 0u) {
        if (pa[0] != pb[0]) return small(pa[0] > pb[0] ? 1 : -1);
        if (common > 1u) {
            int order = memcmp(pa + 1, pb + 1, common - 1u);
            if (order != 0) return small((order > 0) - (order < 0));
        }
    }
    return small((left > right) - (left < right));
}

static int decimal_digit(char c) { return c >= '0' && c <= '9'; }
static MlfValue *read_double(MlfValue *text) {
    MlfObj *t = expect(text,STRING);
    const char *s = t->as.string.bytes;
    size_t n = t->as.string.length, i = 0, start;
    if (i < n && (s[i] == '-' || s[i] == '+')) ++i;
    start = i;
    while (i < n && decimal_digit(s[i])) ++i;
    if (i == start) fail("invalid Double input");
    if (i < n && s[i] == '.') {
        start = ++i;
        while (i < n && decimal_digit(s[i])) ++i;
        if (i == start) fail("invalid Double input");
    }
    if (i < n && (s[i] == 'e' || s[i] == 'E')) {
        ++i;
        if (i < n && (s[i] == '-' || s[i] == '+')) ++i;
        start = i;
        while (i < n && decimal_digit(s[i])) ++i;
        if (i == start) fail("invalid Double input");
    }
    if (i != n) fail("invalid Double input");
    return mlf_double(strtod(s,NULL));
}

static MlfValue *double_to_bits(MlfValue *entry) {
    double n = unbox_double(entry);
    uint64_t bits;
    memcpy(&bits,&n,sizeof(bits));
    return fixed_integer(integer_bits(bits));
}
static MlfValue *double_from_bits(MlfValue *entry) {
    uint64_t bits = (uint64_t)unbox_integer(entry);
    double n;
    memcpy(&n,&bits,sizeof(n));
    return mlf_double(n);
}

/* State actions are immutable descriptions, distinct from IO. Stored operands
 * remain lazy until the local executor needs their sizes, indices or arrays. */
static MlfValue *tagged_action(Tag tag, Primitive operation, size_t count,
                               MlfValue *first, MlfValue *second, MlfValue *third) {
    MlfEnv *arguments = mlf_env_new(count);
    if (count > 0) mlf_env_set(arguments,0,first);
    if (count > 1) mlf_env_set(arguments,1,second);
    if (count > 2) mlf_env_set(arguments,2,third);
    MlfObj *result = value(tag);
    result->as.primitive.identity = operation;
    result->as.primitive.arguments = arguments;
    return mlf_tag_whnf(result);
}

static MlfValue *st_return_code(MlfEnv *e, MlfValue *t) { (void)t; return e->slots[0]; }
static MlfValue *st_new_array_code(MlfEnv *e, MlfValue *t) { (void)t; return mlf_st_new_array(e->slots[0], e->slots[1]); }
static MlfValue *st_read_array_code(MlfEnv *e, MlfValue *t) { (void)t; return mlf_st_read_array(e->slots[0], e->slots[1]); }
static MlfValue *st_write_array_code(MlfEnv *e, MlfValue *t) { (void)t; return mlf_st_write_array(e->slots[0], e->slots[1], e->slots[2]); }
static MlfValue *st_length_array_code(MlfEnv *e, MlfValue *t) { (void)t; return mlf_st_length_array(e->slots[0]); }
static MlfValue *st_freeze_array_code(MlfEnv *e, MlfValue *t) { (void)t; return mlf_st_freeze_array(e->slots[0]); }
static MlfValue *st_bind_code(MlfEnv *e, MlfValue *t) { (void)t; return mlf_execute_st_lazy(mlf_apply1(e->slots[1], mlf_execute_st_lazy(e->slots[0]))); }
static MlfValue *st_closure(MlfCode code, size_t n, MlfValue *a, MlfValue *b, MlfValue *c) {
    if (MLF_UNLIKELY(!a || (n > 1u && !b) || (n > 2u && !c))) fail("invalid environment write");
    MlfObj *o = compact_captures(CLOSURE, code, n);
    MlfValue **s = compact_slots_ptr(o);
    s[0] = a;
    if (n > 1u) s[1] = b;
    if (n > 2u) s[2] = c;
    return mlf_tag_whnf(o);
}

static MlfValue *async_action(Primitive operation, size_t count,
                              MlfValue *a, MlfValue *b, MlfValue *c) {
    return tagged_action(ASYNC_ACTION, operation, count, a, b, c);
}

static MlfValue *primitive_result(Primitive p, MlfValue *a, MlfValue *b, MlfValue *c) {
    switch (p) {
    case ASYNC_SCOPE_CLOSE: case ASYNC_SUBSCRIPTION_STATUS: case ASYNC_CANCEL_SUBSCRIPTION:
    case ASYNC_STEP: case ASYNC_NEXT_DELAY: return async_action(p,1,a,NULL,NULL);
    case ASYNC_SCOPE_NEW: case ASYNC_RESOLVE_COMPLETION: case ASYNC_SUBSCRIBE_COMPLETION:
    case ASYNC_ENQUEUE: case ASYNC_WAIT: return async_action(p,2,a,b,NULL);
    case ASYNC_NEW_COMPLETION: case ASYNC_READ_COMPLETION: case ASYNC_DELAY: return async_action(p,3,a,b,c);
    case ST_RETURN: return st_closure(st_return_code,1u,a,NULL,NULL);
    case LENGTH_ST_ARRAY: return st_closure(st_length_array_code,1u,a,NULL,NULL);
    case FREEZE_ST_ARRAY: return st_closure(st_freeze_array_code,1u,a,NULL,NULL);
    case ST_BIND: return st_closure(st_bind_code,2u,a,b,NULL);
    case NEW_ST_ARRAY: return st_closure(st_new_array_code,2u,a,b,NULL);
    case READ_ST_ARRAY: return st_closure(st_read_array_code,2u,a,b,NULL);
    case WRITE_ST_ARRAY: return st_closure(st_write_array_code,3u,a,b,c);
    /* Codegen.evaluate promises canonical WHNF for a saturated pure result.
     * The executor itself preserves the laziness of values passed to binds. */
    case RUN_ST: return force_fast(mlf_execute_st_lazy(a));
    case IO_ERROR: case CATCH_IO_ERROR: case IO_ERROR_WITH_STACK:
    case IO_RETURN: case IO_BIND: case ST_TO_IO: case PUT_STR: case PUT_STR_LN: case GET_LINE: case PRINT_INT:
    case NEW_INT_ARRAY: case READ_INT_ARRAY: case LENGTH_INT_ARRAY:
    case NEW_DOUBLE_ARRAY: case READ_DOUBLE_ARRAY: case LENGTH_DOUBLE_ARRAY:
    case NEW_BYTE_ARRAY: case READ_BYTE_ARRAY: case LENGTH_BYTE_ARRAY: case BYTE_ARRAY_FROM_STRING:
    case GET_BYTE_LINE: case NEW_INT_TABLE: case READ_INT_TABLE:
    case READ_BYTE_FILE_OR_ERROR: case WRITE_BYTE_FILE_OR_ERROR: case BYTE_ARRAY_DIGEST: case BYTE_ARRAY_EQUAL:
    case OPEN_BYTE_READER_OR_ERROR: case OPEN_BYTE_WRITER_OR_ERROR: case CLOSE_BYTE_HANDLE_OR_ERROR:
    case SHA256_START_OR_ERROR: case SHA256_FEED_BYTE_BUF_OR_ERROR: case SHA256_FINISH_OR_ERROR:
    case SHA256_ABORT: case NEW_BYTE_BUF_OR_ERROR: case BYTE_BUF_PUT_U8:
    case BYTE_BUF_PUT_VAR_INT: case BYTE_BUF_PUT_UTF8: case BYTE_BUF_LENGTH_OR_ERROR:
    case BYTE_BUF_FINISH_OR_ERROR: case BYTE_BUF_ABORT: case WRITE_BYTE_BUF_OR_ERROR:
    case READ_FILE: case WRITE_FILE: case FILE_EXISTS: case CANONICAL_PATH:
    case GET_ARG_COUNT: case GET_ARG: case PUT_ERR: case EXIT_WITH:
    case GET_EXECUTABLE_PATH: case GET_CONTENTS:
    case GET_ENV: case SET_ENV: case UNSET_ENV: case RUN_PROCESS: case LIST_DIRECTORY: case DIRECTORY_EXISTS: case FILE_DIGEST: case ACQUIRE_FILE_LOCK: case RELEASE_FILE_LOCK: case PROCESS_SUPERVISOR:
        return action(p, a, b);
    case WRITE_INT_ARRAY: return array_write_action(WRITE_INT_ACTION,a,b,c);
    case WRITE_DOUBLE_ARRAY: return array_write_action(WRITE_DOUBLE_ACTION,a,b,c);
    case WRITE_BYTE_ARRAY: return array_write_action(WRITE_BYTE_ACTION,a,b,c);
    case PUT_BYTES: return array_write_action(PUT_BYTES_ACTION,a,b,c);
    case WRITE_INT_TABLE: return array_write_action(WRITE_TABLE_ACTION,a,b,c);
    case BYTE_ARRAY_CRC32: return array_write_action(CRC32_ACTION,a,b,c);
    case READ_BYTE_RANGE_OR_ERROR: case WRITE_BYTE_SLICE_OR_ERROR: case SHA256_FEED_OR_ERROR:
    case BYTE_BUF_PUT_SLICE: case COPY_BYTE_ARRAY_SLICE_OR_ERROR: {
        MlfValue *op = array_write_action(IO_ACTION3, a, b, c);
        mlf_untag(op)->aux = (uint16_t)p;
        return op;
    }
    case EMPTY_CALL_STACK: return mlf_tag_whnf(value(CALL_STACK));
    case PUSH_CALL_STACK: return push_call_stack(a, b);
    case PRETTY_CALL_STACK: return pretty_call_stack(a);
    case TEXT_TO_CHARS: return text_to_chars(a);
    case TEXT_FROM_CHARS: return text_from_chars(a);
    case CONCAT_STRING_LIST: return mlf_concat_string_list(a);
    case PACK_STRING_FIELDS: return mlf_pack_string_fields(a);
    case CHAR_CODE: case CHAR_FROM_CODE:
        return small((int64_t)bounded_integer(a, 0x10ffff, "invalid Char codepoint"));
    case USER_ERROR: {
        MlfObj *error = value(IO_ERROR_VALUE);
        error->as.indirect = a;
        return mlf_tag_whnf(error);
    }
    case IO_ERROR_STRING: return force_fast(expect(a, IO_ERROR_VALUE)->as.indirect);
    case SHOW_INT: return show_integer(a);
    case CONCAT_STRING: return concat_string_pair(a, b);
    case ADD_INT: return mlf_add_int(a,b);
    case SUB_INT: return mlf_sub_int(a,b);
    case MUL_INT: case QUOT_INT: case REM_INT: case AND_INT:
    case OR_INT: case XOR_INT: case SHIFT_LINT: case SHIFT_RINT: case UNSIGNED_SHIFT_RINT:
        return integer_binary(p,a,b);
    case COUNT_LEADING_ZEROS_INT: case COUNT_TRAILING_ZEROS_INT: case POP_COUNT_INT: return integer_bit_count(p,a);
    case INT_TO_INTEGER: return int_to_integer(a);
    case INTEGER_TO_INT: return integer_to_int(a);
    case ADD_INTEGER: return big_integer_operation(a,b,0);
    case SUB_INTEGER: return big_integer_operation(a,b,1);
    case MUL_INTEGER: case QUOT_INTEGER: case REM_INTEGER: return big_integer_extended(p,a,b);
    case EQ_INTEGER: return mlf_boolean(big_integer_compare(a,b)==0);
    case LT_INTEGER: return mlf_boolean(big_integer_compare(a,b)<0);
    case SHOW_INTEGER: return show_big_integer(a);
    case READ_INTEGER: return read_big_integer(a);
    case INTEGER_TO_DOUBLE: return mlf_double(big_integer_to_double(a));
    case READ_INT: return read_integer(a);
    case STRING_LENGTH: return small((int64_t)string_length(expect(a,STRING)));
    case STRING_UTF8_LENGTH: return mlf_string_utf8_length(a);
    case STRING_CODE_AT: return string_code_at(a,b);
    case STRING_SLICE: return string_slice(a,b,c);
    case STRING_FROM_CODE: return string_from_code(a);
    case MLF_COMPARE_STRING: return compare_string(a,b);
    case READ_DOUBLE: return read_double(a);
    case DOUBLE_TO_BITS: return double_to_bits(a);
    case DOUBLE_FROM_BITS: return double_from_bits(a);
    case SEQ: (void)force_fast(a); return b;
    case PANIC: {
        MlfObj *oa = expect(a,STRING);
        fprintf(stderr,"Runtime: ");
        for (size_t i = 0; i < oa->as.string.length; ++i) fprintf(stderr,"%c",(unsigned char)oa->as.string.bytes[i]);
        fprintf(stderr,"\n");
        cleanup(); exit(1);
    }
    case ADD_DOUBLE: case SUB_DOUBLE: case MUL_DOUBLE: case DIV_DOUBLE: case EQ_DOUBLE: case LT_DOUBLE: {
        double x = unbox_double(a);
        double y = unbox_double(b);
        switch (p) {
        case ADD_DOUBLE: return mlf_double(x + y);
        case SUB_DOUBLE: return mlf_double(x - y);
        case MUL_DOUBLE: return mlf_double(x * y);
        case DIV_DOUBLE: return mlf_double(x / y);
        case EQ_DOUBLE: return mlf_boolean(x == y);
        default: return mlf_boolean(x < y);
        }
    }
    case SQRT_DOUBLE: return mlf_double(sqrt(unbox_double(a)));
    case INT_TO_DOUBLE: return mlf_double(mlf_int_to_double(a));
    case FORMAT_DOUBLE: return format_double(a,b);
    case EQ_INT: return mlf_eq_int(a,b);
    case LT_INT: return mlf_lt_int(a,b);
    case UNSIGNED_LT_INT: return integer_binary(p,a,b);
    case EQ_STRING: return eq_string_pair(a, b);
    case IF_THEN_ELSE:
        return mlf_truth(a) ? b : c;
    default: fail("unknown primitive");
    }
}

static const size_t primitive_arities[] = {
    1,2,1,1,0,1,2,1,2,2,2,2,2,3,2,2,2,1,
    2,2,2,2,1,2,2,1,2,2,2,3,1,2,2,3,1,2,2,3,1,1,3,0,0,2,3,2,
    1,2,3,1,2,1,1,1,2,1,1,2,1,1,0,1,1,1,0,0,
    1,2,1,2,2,3,1,
    1,2,1,2,1,1,1,1,1,1, 2,1,3,2,3,2,1,1,1,2,3,2, 1,1,1,1,1,1,2,1, 0,2,1,2, 1,
    2,2,2,2,2,1,1,1,1,1,2,2,2,2,2,2,2,1,1,1,2,2,2,1,1,1,3,1,1,2,
    2,3,1,3,1,0,3,2,1,1,2,2,2,2,3,1,1,1,2,3,
    1
};
_Static_assert(sizeof(primitive_arities) / sizeof(primitive_arities[0]) == PRIMITIVE_COUNT,
               "primitive arity inventory mismatch");

static MlfValue *primitive(Primitive p, MlfEnv *arguments) {
    size_t n = env_count(arguments);
    if (n < primitive_arities[p]) {
        MlfObj *result = value(PRIMITIVE);
        result->as.primitive.identity = p;
        result->as.primitive.arguments = arguments;
        return mlf_tag_whnf(result);
    }
    if (n != primitive_arities[p]) fail("primitive arity mismatch");
    return primitive_result(p, n > 0 ? arguments->slots[0] : NULL,
        n > 1 ? arguments->slots[1] : NULL,
        n > 2 ? arguments->slots[2] : NULL);
}

static inline MlfEnv *closure_env_arg(MlfObj *o) {
    return o->aux ? (MlfEnv *)((char *)o + 8) : o->as.closure.env;
}

static MlfValue *apply_forced(MlfValue *function, MlfValue *argument) {
    if (is_immediate(function)) fail("application of a non-function");
    MlfObj *fn = mlf_untag(function);
    switch (fn->tag) {
    case CLOSURE: return fn->as.closure.code(closure_env_arg(fn), argument);
    case CLOSURE_MULTI: return fn->as.closure_multi.code(fn->as.closure_multi.env, argument);
    case PRIMITIVE: {
        Primitive p = fn->as.primitive.identity;
        MlfEnv *args = fn->as.primitive.arguments;
        size_t have = env_count(args);
        size_t arity = primitive_arities[p];
        if (have + 1 == arity) {
            MlfValue *a = have > 0 ? args->slots[0] : argument;
            MlfValue *b = have == 0 ? NULL : have == 1 ? argument : args->slots[1];
            MlfValue *c = have == 2 ? argument : NULL;
            return primitive_result(p, a, b, c);
        }
        return primitive(p, append(args, argument));
    }
    case CONSTRUCTOR_PACKED:
        if (fn->flags >= 3u) fail("constructor overapplication");
        fail("application of a non-function");
    case CONSTRUCTOR_WIDE:
        fail("constructor overapplication");
    case CONSTRUCTOR: {
        MlfEnv *fields = fn->as.constructor.fields;
        uint64_t arity = (uint64_t)fn->as.constructor.arity;
        size_t have = env_count(fields);
        if (have >= arity) fail("constructor overapplication");
        if (arity == 1) return mlf_constructor1(fn->as.constructor.identity, argument);
        if (arity == 2 && have == 1)
            return mlf_constructor2(fn->as.constructor.identity, fields->slots[0], argument);
        if (have + 1 == arity)
            return build_wide_constructor(fn->as.constructor.identity, arity, fields, &argument, 1);
        MlfObj *result = value(CONSTRUCTOR);
        result->as.constructor = fn->as.constructor;
        result->as.constructor.fields = append(fields, argument);
        return mlf_tag_whnf(result);
    }
    default: fail("application of a non-function");
    }
}

static inline MlfValue *apply(MlfValue *function, MlfValue *a0) {
    MlfValue *current = force_fast(function);
    if (!is_immediate(current)) {
        MlfObj *fn = mlf_untag(current);
        if (fn->tag == CLOSURE)
            return fn->as.closure.code(closure_env_arg(fn), a0);
        if (fn->tag == CLOSURE_MULTI)
            return fn->as.closure_multi.code(fn->as.closure_multi.env, a0);
    }
    return apply_forced(current, a0);
}

static MLF_NOINLINE void memoize_wb_slow(MlfObj *old, MlfValue *entry) {
    if (MLF_LIKELY(nursery_tenured_blocks == 0u) ||
        nursery_block_state[nursery_block_index(entry)] != BLOCK_TENURED) {
        remset_push_unique(&remset, old, &old->as.indirect);
        if (remset.count > nursery_stats.remset_peak) nursery_stats.remset_peak = remset.count;
    }
}

/* Follow tail applications/indirections iteratively and update every thunk
 * on the spine. BUSY catches recursive demand, including x = x cycles.
 * ABI v10: atomically zeroes aux (width = 0) when writing INDIRECT so GC
 * stops scanning obsolete compact capture slots immediately (zero space leak).
 * Memoization is write-once per thunk/app cell, so skip the 8-entry dedup
 * scan when recording an Old->Nursery edge. */
static void memoize(MlfObj *old, MlfValue *entry) {
    nursery_write_u64(old, (uint64_t)INDIRECT);
    old->as.indirect = entry;
    old->as.closure.env = NULL;
    if (MLF_UNLIKELY(is_nursery_ptr(entry) && !in_nursery(old))) {
        memoize_wb_slow(old, entry);
    }
}

/* A BUSY cell cannot be entered again. On non-compact cells (aux == 0), clear
 * obsolete env/argument at offset 16. On compact THUNKs (aux > 0), offset 16
 * is slots[0] and MUST remain intact while code(base + 8, NULL) runs, and
 * writing only cell->tag preserves aux so GC traces slots[0..aux-1]. */
static void link_update(MlfObj *cell, MlfObj *previous) {
    cell->tag = BUSY;
    if (cell->aux == 0u) cell->as.closure.env = NULL;
    MlfValue *prev_val = previous ? mlf_tag_deferred(previous) : NULL;
    cell->as.indirect = prev_val;
    if (previous) mlf_wb_slot(cell, &cell->as.indirect, prev_val);
}

static MLF_NOINLINE MlfValue *force_spine(MlfValue *entry, MlfObj *updates) {
    for (;;) {
        if (!entry) fail("missing runtime value");
        if (is_whnf_fast(entry)) break;
        MlfObj *obj = mlf_untag(entry);
        Tag tag = obj->tag;
        if (tag == HOLE || tag == BUSY) fail("cyclic evaluation of a recursive binding");
        if (tag != THUNK && tag != APPLICATION && tag != INDIRECT) break;
        if (tag == INDIRECT) {
            MlfValue *ready = mlf_peek(entry);
            if (ready) { entry = ready; break; }
        }
        MlfObj *old = obj;
        MlfObj *previous = updates;
        updates = old;
        if (tag == THUNK) {
            MlfCode code = old->as.closure.code;
            MlfEnv *env = closure_env_arg(old);
            link_update(old, previous);
            entry = code(env, NULL);
        } else if (tag == APPLICATION) {
            MlfValue *function = old->as.application.function;
            MlfValue *argument = old->as.application.argument;
            link_update(old, previous);
            entry = apply(function, argument);
        } else {
            entry = old->as.indirect;
            link_update(old, previous);
        }
    }
    while (updates) {
        MlfValue *prev_val = updates->as.indirect;
        MlfObj *previous = prev_val ? mlf_untag(prev_val) : NULL;
        memoize(updates, entry);
        updates = previous;
    }
    return entry;
}

/* Most thunks and applications return WHNF on the first call. Enter that
 * cell without carrying a predecessor through the callback. The BUSY cell
 * still roots its compact captures during GC. Hand it to the iterative
 * update loop if the callback returns another deferred value. */
static MLF_NOINLINE MlfValue *force_deferred(MlfValue *entry) {
    if (!entry) fail("missing runtime value");
    MlfObj *cell = mlf_untag(entry);
    MlfValue *result;
    if (cell->tag == THUNK) {
        MlfCode code = cell->as.closure.code;
        MlfEnv *env = closure_env_arg(cell);
        link_update(cell, NULL);
        result = code(env, NULL);
    } else if (cell->tag == APPLICATION) {
        MlfValue *function = cell->as.application.function;
        MlfValue *argument = cell->as.application.argument;
        link_update(cell, NULL);
        result = apply(function, argument);
    } else {
        return force_spine(entry, NULL);
    }
    if (!is_whnf_fast(result)) return force_spine(result, cell);
    memoize(cell, result);
    return result;
}

static inline MlfValue *force_fast(MlfValue *entry) {
    MlfValue *ready = mlf_peek(entry);
    return ready ? ready : force_deferred(entry);
}

MlfValue *mlf_force(MlfValue *entry) {
    return force_fast(entry);
}

static MlfValue *apply_primitive_many(MlfObj *function, MlfValue *const *args, size_t incoming) {
    Primitive p = function->as.primitive.identity;
    MlfEnv *existing = function->as.primitive.arguments;
    size_t have = env_count(existing);
    size_t arity = primitive_arities[p];
    if (have >= arity) fail("primitive arity mismatch");
    size_t need = arity - have;
    if (incoming < need) {
        MlfObj *result = value(PRIMITIVE);
        result->as.primitive.identity = p;
        result->as.primitive.arguments = append_many(existing, args, incoming);
        return mlf_tag_whnf(result);
    }
    MlfValue *a = have > 0 ? existing->slots[0] : args[0];
    MlfValue *b = arity > 1 ? (have > 1 ? existing->slots[1] : args[1 - have]) : NULL;
    MlfValue *c = arity > 2 ? (have > 2 ? existing->slots[2] : args[2 - have]) : NULL;
    MlfValue *result = primitive_result(p, a, b, c);
    size_t rem = incoming - need;
    if (rem == 0) return force_fast(result);
    if (rem == 1) return mlf_apply1(result, args[need]);
    if (rem == 2) return mlf_apply2(result, args[need], args[need + 1]);
    return mlf_apply3(result, args[need], args[need + 1], args[need + 2]);
}

static MlfValue *apply_constructor_many(MlfObj *function, MlfValue *const *args, size_t incoming) {
    int64_t identity = function->as.constructor.identity;
    uint64_t arity = (uint64_t)function->as.constructor.arity;
    MlfEnv *existing = function->as.constructor.fields;
    size_t have = env_count(existing);
    if (have >= arity) fail("constructor overapplication");
    uint64_t need = arity - have;
    if (incoming < need) {
        MlfObj *result = value(CONSTRUCTOR);
        result->as.constructor.identity = identity;
        result->as.constructor.arity = (int64_t)arity;
        result->as.constructor.fields = append_many(existing, args, incoming);
        return mlf_tag_whnf(result);
    }
    MlfValue *built;
    if (arity == 1) built = mlf_constructor1(identity, args[0]);
    else if (arity == 2)
        built = mlf_constructor2(identity, have ? existing->slots[0] : args[0], args[1 - have]);
    else built = build_wide_constructor(identity, arity, existing, args, (size_t)need);
    if (incoming > need) return apply_forced(built, args[need]);
    return built;
}

/* Keep argument saves for forcing a deferred function off the ordinary
 * closure call path. Callbacks may themselves return deferred values. */
static MLF_NOINLINE MlfValue *apply_single_slow(MlfValue *function, MlfValue *a0) {
    return force_fast(apply(function, a0));
}

static inline MlfValue *force_call_result(MlfValue *result) {
    if (MLF_LIKELY(is_whnf_fast(result))) return result;
    return mlf_force(result);
}

MlfValue *mlf_apply1(MlfValue *function, MlfValue *a0) {
    if (MLF_LIKELY(((uintptr_t)function & 15u) == 8u)) {
        MlfObj *fn = mlf_untag(function);
        if (MLF_LIKELY(fn->tag == CLOSURE))
            return force_call_result(fn->as.closure.code(closure_env_arg(fn), a0));
        if (fn->tag == CLOSURE_MULTI)
            return force_call_result(fn->as.closure_multi.code(fn->as.closure_multi.env, a0));
    }
    return apply_single_slow(function, a0);
}

/* Keep the argument vector off the hot binary call path. */
static MLF_NOINLINE MlfValue *apply_pair_slow(MlfObj *fn, MlfValue *a0, MlfValue *a1) {
    MlfValue *args[2] = {a0, a1};
    if (fn->tag == PRIMITIVE) return apply_primitive_many(fn, args, 2);
    return apply_constructor_many(fn, args, 2);
}

static inline MlfValue *apply_pair_ready(MlfValue *current, MlfValue *a0, MlfValue *a1) {
    if (!is_immediate(current)) {
        MlfObj *fn = mlf_untag(current);
        if (MLF_LIKELY(fn->tag == CLOSURE_MULTI)) {
            const MlfMultiDesc *desc = fn->as.closure_multi.desc;
            if (MLF_LIKELY(desc->arity == 2))
                return force_call_result(desc->enter.enter2(fn->as.closure_multi.env, a0, a1));
            current = fn->as.closure_multi.code(fn->as.closure_multi.env, a0);
            return mlf_apply1(current, a1);
        }
        if (fn->tag == CLOSURE)
            return mlf_apply1(fn->as.closure.code(closure_env_arg(fn), a0), a1);
        if (fn->tag == PRIMITIVE) {
            Primitive p = fn->as.primitive.identity;
            if (primitive_arities[p] == 2 && !env_count(fn->as.primitive.arguments)) {
                if (p == EQ_INT) return mlf_eq_int(a0, a1);
                if (p == MLF_COMPARE_STRING) return compare_string(a0, a1);
                return force_fast(primitive_result(p, a0, a1, NULL));
            }
            return apply_pair_slow(fn, a0, a1);
        }
        if (fn->tag == CONSTRUCTOR) return apply_pair_slow(fn, a0, a1);
    }
    current = apply_forced(current, a0);
    return mlf_apply1(current, a1);
}

static MLF_NOINLINE MlfValue *apply_pair_deferred(MlfValue *function, MlfValue *a0, MlfValue *a1) {
    return apply_pair_ready(force_fast(function), a0, a1);
}

MlfValue *mlf_apply2(MlfValue *function, MlfValue *a0, MlfValue *a1) {
    if (MLF_LIKELY(((uintptr_t)function & 15u) == 8u))
        return apply_pair_ready(function, a0, a1);
    return apply_pair_deferred(function, a0, a1);
}

static MLF_NOINLINE MlfValue *apply_triple_slow(MlfObj *fn, MlfValue *a0, MlfValue *a1, MlfValue *a2) {
    MlfValue *args[3] = {a0, a1, a2};
    if (fn->tag == PRIMITIVE) return apply_primitive_many(fn, args, 3);
    return apply_constructor_many(fn, args, 3);
}

static inline MlfValue *apply_triple_ready(MlfValue *current, MlfValue *a0, MlfValue *a1, MlfValue *a2) {
    if (!is_immediate(current)) {
        MlfObj *fn = mlf_untag(current);
        if (MLF_LIKELY(fn->tag == CLOSURE_MULTI)) {
            const MlfMultiDesc *desc = fn->as.closure_multi.desc;
            if (MLF_LIKELY(desc->arity == 3))
                return force_call_result(desc->enter.enter3(fn->as.closure_multi.env, a0, a1, a2));
            if (desc->arity == 2) {
                current = desc->enter.enter2(fn->as.closure_multi.env, a0, a1);
                return mlf_apply1(current, a2);
            }
            current = fn->as.closure_multi.code(fn->as.closure_multi.env, a0);
            return mlf_apply2(current, a1, a2);
        }
        if (fn->tag == CLOSURE)
            return mlf_apply2(fn->as.closure.code(closure_env_arg(fn), a0), a1, a2);
        if (fn->tag == PRIMITIVE || fn->tag == CONSTRUCTOR)
            return apply_triple_slow(fn, a0, a1, a2);
    }
    current = apply_forced(current, a0);
    return mlf_apply2(current, a1, a2);
}

static MLF_NOINLINE MlfValue *apply_triple_deferred(MlfValue *function, MlfValue *a0, MlfValue *a1, MlfValue *a2) {
    return apply_triple_ready(force_fast(function), a0, a1, a2);
}

MlfValue *mlf_apply3(MlfValue *function, MlfValue *a0, MlfValue *a1, MlfValue *a2) {
    if (MLF_LIKELY(((uintptr_t)function & 15u) == 8u))
        return apply_triple_ready(function, a0, a1, a2);
    return apply_triple_deferred(function, a0, a1, a2);
}

static MLF_NOINLINE MlfValue *apply_quad_slow(MlfObj *fn, MlfValue *a0, MlfValue *a1, MlfValue *a2, MlfValue *a3) {
    MlfValue *args[4] = {a0, a1, a2, a3};
    if (fn->tag == PRIMITIVE) return apply_primitive_many(fn, args, 4);
    return apply_constructor_many(fn, args, 4);
}

static inline MlfValue *apply_quad_ready(MlfValue *current, MlfValue *a0, MlfValue *a1, MlfValue *a2, MlfValue *a3) {
    if (!is_immediate(current)) {
        MlfObj *fn = mlf_untag(current);
        if (MLF_LIKELY(fn->tag == CLOSURE_MULTI)) {
            const MlfMultiDesc *desc = fn->as.closure_multi.desc;
            if (MLF_LIKELY(desc->arity == 4))
                return force_call_result(desc->enter.enter4(fn->as.closure_multi.env, a0, a1, a2, a3));
            if (desc->arity == 3) {
                current = desc->enter.enter3(fn->as.closure_multi.env, a0, a1, a2);
                return mlf_apply1(current, a3);
            }
            if (desc->arity == 2) {
                current = desc->enter.enter2(fn->as.closure_multi.env, a0, a1);
                return mlf_apply2(current, a2, a3);
            }
        }
        if (fn->tag == CLOSURE)
            return mlf_apply3(fn->as.closure.code(closure_env_arg(fn), a0), a1, a2, a3);
        if (fn->tag == PRIMITIVE || fn->tag == CONSTRUCTOR)
            return apply_quad_slow(fn, a0, a1, a2, a3);
    }
    current = apply_forced(current, a0);
    return mlf_apply3(current, a1, a2, a3);
}

static MLF_NOINLINE MlfValue *apply_quad_deferred(MlfValue *function, MlfValue *a0, MlfValue *a1, MlfValue *a2, MlfValue *a3) {
    return apply_quad_ready(force_fast(function), a0, a1, a2, a3);
}

MlfValue *mlf_apply4(MlfValue *function, MlfValue *a0, MlfValue *a1, MlfValue *a2, MlfValue *a3) {
    if (MLF_LIKELY(((uintptr_t)function & 15u) == 8u))
        return apply_quad_ready(function, a0, a1, a2, a3);
    return apply_quad_deferred(function, a0, a1, a2, a3);
}

/* Saturated primitive calls from native workers. Arguments remain lazy for
 * IO actions; only the ordinary strict primitives demand their operands. */
MlfValue *mlf_prim1(int64_t p, MlfValue *a) {
    switch (p) {
    case OPEN_BYTE_WRITER_OR_ERROR: case CLOSE_BYTE_HANDLE_OR_ERROR: case SHA256_FINISH_OR_ERROR:
    case SHA256_ABORT: case BYTE_BUF_LENGTH_OR_ERROR: case BYTE_BUF_FINISH_OR_ERROR:
    case BYTE_BUF_ABORT:
    case COUNT_LEADING_ZEROS_INT: case COUNT_TRAILING_ZEROS_INT: case POP_COUNT_INT: case INT_TO_INTEGER: case INTEGER_TO_INT: case SHOW_INTEGER: case READ_INTEGER: case INTEGER_TO_DOUBLE:
    case TEXT_TO_CHARS: case TEXT_FROM_CHARS: case CHAR_CODE: case CHAR_FROM_CODE: case CONCAT_STRING_LIST: case PACK_STRING_FIELDS:
    case USER_ERROR: case IO_ERROR: case IO_ERROR_STRING: case PRETTY_CALL_STACK:
    case IO_RETURN: case PUT_STR: case PUT_STR_LN: case PRINT_INT: case SHOW_INT: case READ_INT:
    case SQRT_DOUBLE: case INT_TO_DOUBLE: case LENGTH_INT_ARRAY: case LENGTH_DOUBLE_ARRAY:
    case LENGTH_BYTE_ARRAY: case BYTE_ARRAY_FROM_STRING:
    case STRING_LENGTH: case STRING_UTF8_LENGTH: case STRING_FROM_CODE: case READ_DOUBLE: case DOUBLE_TO_BITS: case DOUBLE_FROM_BITS:
    case BYTE_ARRAY_DIGEST:
    case PANIC: case READ_FILE: case FILE_EXISTS: case CANONICAL_PATH: case GET_ARG: case PUT_ERR: case EXIT_WITH:
    case GET_ENV: case UNSET_ENV: case LIST_DIRECTORY: case DIRECTORY_EXISTS: case FILE_DIGEST: case ACQUIRE_FILE_LOCK: case RELEASE_FILE_LOCK: case PROCESS_SUPERVISOR:
    case ASYNC_SCOPE_CLOSE: case ASYNC_SUBSCRIPTION_STATUS: case ASYNC_CANCEL_SUBSCRIPTION: case ASYNC_STEP: case ASYNC_NEXT_DELAY:
    case ST_RETURN: case RUN_ST: case LENGTH_ST_ARRAY: case FREEZE_ST_ARRAY: case ST_TO_IO:
        return primitive_result((Primitive)p,a,NULL,NULL);
    default: fail("unary primitive arity mismatch");
    }
}
MlfValue *mlf_prim2(int64_t p, MlfValue *a, MlfValue *b) {
    switch (p) {
    case OPEN_BYTE_READER_OR_ERROR: case SHA256_FEED_BYTE_BUF_OR_ERROR: case NEW_BYTE_BUF_OR_ERROR:
    case BYTE_BUF_PUT_U8: case BYTE_BUF_PUT_VAR_INT: case BYTE_BUF_PUT_UTF8:
    case WRITE_BYTE_BUF_OR_ERROR:
    case OR_INT: case XOR_INT: case SHIFT_LINT: case SHIFT_RINT: case UNSIGNED_SHIFT_RINT: case ADD_INTEGER: case SUB_INTEGER: case MUL_INTEGER: case QUOT_INTEGER: case REM_INTEGER: case EQ_INTEGER: case LT_INTEGER: case UNSIGNED_LT_INT:
    case CATCH_IO_ERROR: case PUSH_CALL_STACK: case IO_ERROR_WITH_STACK:
    case IO_BIND: case CONCAT_STRING: case ADD_INT: case SUB_INT: case EQ_INT: case LT_INT: case EQ_STRING:
    case MUL_INT: case QUOT_INT: case REM_INT: case AND_INT:
    case ADD_DOUBLE: case SUB_DOUBLE: case MUL_DOUBLE: case DIV_DOUBLE: case EQ_DOUBLE: case LT_DOUBLE:
    case FORMAT_DOUBLE: case NEW_INT_ARRAY: case READ_INT_ARRAY: case NEW_DOUBLE_ARRAY: case READ_DOUBLE_ARRAY:
    case NEW_BYTE_ARRAY: case READ_BYTE_ARRAY: case READ_INT_TABLE:
    case READ_BYTE_FILE_OR_ERROR: case WRITE_BYTE_FILE_OR_ERROR: case BYTE_ARRAY_EQUAL:
    case STRING_CODE_AT: case MLF_COMPARE_STRING: case SEQ: case WRITE_FILE:
    case SET_ENV: case RUN_PROCESS:
    case ASYNC_SCOPE_NEW: case ASYNC_RESOLVE_COMPLETION: case ASYNC_SUBSCRIBE_COMPLETION: case ASYNC_ENQUEUE: case ASYNC_WAIT:
    case ST_BIND: case NEW_ST_ARRAY: case READ_ST_ARRAY:
        return primitive_result((Primitive)p,a,b,NULL);
    default: fail("binary primitive arity mismatch");
    }
}

MlfValue *mlf_prim3(int64_t p, MlfValue *a, MlfValue *b, MlfValue *c) {
    switch (p) {
    case READ_BYTE_RANGE_OR_ERROR: case WRITE_BYTE_SLICE_OR_ERROR: case SHA256_FEED_OR_ERROR:
    case BYTE_BUF_PUT_SLICE: case COPY_BYTE_ARRAY_SLICE_OR_ERROR:
    case IF_THEN_ELSE: case WRITE_INT_ARRAY: case WRITE_DOUBLE_ARRAY: case WRITE_BYTE_ARRAY: case PUT_BYTES: case WRITE_INT_TABLE: case STRING_SLICE:
    case ASYNC_NEW_COMPLETION: case ASYNC_READ_COMPLETION: case ASYNC_DELAY:
    case WRITE_ST_ARRAY: case BYTE_ARRAY_CRC32:
        return primitive_result((Primitive)p,a,b,c);
    default: fail("ternary primitive arity mismatch");
    }
}

static MlfValue *exec_byte_io(int64_t p, size_t arity, MlfValue *a, MlfValue *b, MlfValue *c) {
    if (p < OPEN_BYTE_READER_OR_ERROR || p > COPY_BYTE_ARRAY_SLICE_OR_ERROR ||
        primitive_arities[p] != arity)
        fail("direct IO primitive arity mismatch");
    return mlf_sys_exec_byte_op((Primitive)p, a, b, c);
}

MlfValue *mlf_io_exec0(int64_t primitive) {
    return exec_byte_io(primitive, 0, NULL, NULL, NULL);
}

MlfValue *mlf_io_exec1(int64_t primitive, MlfValue *a) {
    return exec_byte_io(primitive, 1, a, NULL, NULL);
}

MlfValue *mlf_io_exec2(int64_t primitive, MlfValue *a, MlfValue *b) {
    return exec_byte_io(primitive, 2, a, b, NULL);
}

MlfValue *mlf_io_exec3(int64_t primitive, MlfValue *a, MlfValue *b, MlfValue *c) {
    return exec_byte_io(primitive, 3, a, b, c);
}

static void cleanup(void) {
    mlf_sys_cleanup();
    free(byte_line_buffer);
    byte_line_buffer = NULL;
    byte_line_capacity = 0;
    while (active_stacks) {
        Stack *next = active_stacks->next;
        if (active_stacks->items && active_stacks->items != active_stacks->inline_items)
            raw_free(active_stacks->items);
        active_stacks = next;
    }
    native_roots = NULL;
}

void mlf_roots_enter(MlfRoots *frame, uint64_t count, MlfValue **values) {
    *frame = (MlfRoots){native_roots,count,values};
    native_roots = frame;
}

void mlf_roots_leave(MlfRoots *frame) { native_roots = frame->previous; }

/* Collection runs at allocation sites. Keep the root array live through this
 * safepoint without running a second collector. */
void mlf_gc_check(uint64_t count, MlfValue **values) {
    (void)count;
    MLF_KEEP_ALIVE(values);
}

static void write_string(MlfValue *entry, int newline) {
    MlfObj *text = expect(entry, STRING);
    size_t size = text->as.string.length;
    if (fwrite(text->as.string.bytes, 1, size, stdout) != size ||
        (newline && fputc('\n', stdout) == EOF) || fflush(stdout) == EOF)
        fail("IO error: output failed");
}

static int valid_utf8(const unsigned char *bytes, size_t length) {
    for (size_t i = 0; i < length;) {
        unsigned c = bytes[i++], remaining = 0, minimum = 0;
        if (c < 0x80) continue;
        if (c >= 0xc2 && c <= 0xdf) { c &= 0x1f; remaining = 1; minimum = 0x80; }
        else if (c >= 0xe0 && c <= 0xef) { c &= 0x0f; remaining = 2; minimum = 0x800; }
        else if (c >= 0xf0 && c <= 0xf4) { c &= 7; remaining = 3; minimum = 0x10000; }
        else return 0;
        if (remaining > length - i) return 0;
        while (remaining--) {
            unsigned next = bytes[i++];
            if ((next & 0xc0) != 0x80) return 0;
            c = (c << 6) | (next & 0x3f);
        }
        if (c < minimum || c > 0x10ffff || (c >= 0xd800 && c <= 0xdfff)) return 0;
    }
    return 1;
}

static const char *file_path(MlfValue *entry) {
    MlfObj *obj = expect(entry,STRING);
    if (memchr(obj->as.string.bytes,0,obj->as.string.length)) fail("file path contains NUL");
    return obj->as.string.bytes;
}

static MlfValue *byte_array_equal(MlfValue *left, MlfValue *right) {
    MlfObj *l = expect(left, BYTE_ARRAY);
    MlfObj *r = expect(right, BYTE_ARRAY);
    size_t length = l->as.byte_array.length;
    return mlf_boolean(length == r->as.byte_array.length &&
        (!length || memcmp(l->as.byte_array.cells, r->as.byte_array.cells, length) == 0));
}

static MLF_NOINLINE MlfValue *read_contents(void) {
    char *line = NULL;
    size_t line_capacity = 0, capacity = 4096, length = 0;
    char *buffer = allocate(capacity);
    for (;;) {
        ssize_t count = getline(&line,&line_capacity,stdin);
        if (count < 0) break;
        if ((size_t)count > SIZE_MAX - length) { free(buffer); free(line); fail("string too large"); }
        size_t required = length + (size_t)count;
        if (required > capacity) {
            while (capacity < required) {
                if (capacity > SIZE_MAX / 2) { capacity = required; break; }
                capacity *= 2;
            }
            char *next = realloc(buffer,capacity);
            if (!next) { free(buffer); free(line); fail("out of memory"); }
            buffer = next;
        }
        memcpy(buffer + length,line,(size_t)count);
        length = required;
    }
    free(line);
    if (!feof(stdin)) { free(buffer); fail("IO error: input failed"); }
    if (!valid_utf8((unsigned char *)buffer,length)) { free(buffer); fail("IO error: invalid UTF-8 input"); }
    MlfValue *result = mlf_string(buffer,length);
    free(buffer);
    return result;
}

static MlfValue *get_argument(MlfValue *entry) {
    entry = expect_value(entry,INTEGER);
    if (!argument_count) fail("argument index out of bounds");
    uint64_t i = bounded_integer(entry,(uint64_t)argument_count-1,"argument index out of bounds");
    const char *s = argument_values[i];
    size_t n = strlen(s);
    if (!valid_utf8((const unsigned char *)s,n)) fail("IO error: invalid UTF-8 input");
    return mlf_string(s,n);
}

static void write_error(MlfValue *entry) {
    MlfObj *s = expect(entry,STRING);
    if (fwrite(s->as.string.bytes,1,s->as.string.length,stderr) != s->as.string.length || fflush(stderr) == EOF)
        fail("IO error: output failed");
}

static MlfValue *read_line(void) {
    char *buffer = NULL;
    size_t capacity = 0;
    ssize_t length = getline(&buffer, &capacity, stdin);
    if (length < 0) { free(buffer); fail("IO error: getLine reached EOF or failed"); }
    if (length && buffer[length - 1] == '\n') --length;
    if (!valid_utf8((unsigned char *)buffer, (size_t)length)) {
        free(buffer); fail("IO error: invalid UTF-8 input");
    }
    MlfValue *result = mlf_string(buffer, (uint64_t)length);
    free(buffer);
    return result;
}

MlfValue *mlf_get_byte_line(void) {
    ssize_t length = getline(&byte_line_buffer,&byte_line_capacity,stdin);
    if (length < 0 && !feof(stdin)) fail("IO error: byte input failed");
    size_t count = length < 0 ? 0u : (size_t)length;
    MlfObj *result = alloc_byte_array_storage_inline(count);
    if (count) memcpy(result->as.byte_array.cells, byte_line_buffer, count);
    else result->as.byte_array.cells[0] = 0;
    return mlf_tag_whnf(result);
}

static MlfValue *table_key(MlfValue *key) {
    int64_t n = integer_payload(key);
    return n >= SMALL_MIN && n <= SMALL_MAX ? small(n) : key;
}

static MLF_NOINLINE void small_table_grow(MlfObj *table) {
    MlfSmallIntSlot *old_slots = table->as.small_table.slots;
    uint32_t old_cap = old_slots ? (table->as.small_table.mask + 1u) : 0u;
    uint32_t new_cap;
    uint8_t new_shift;
    if (old_cap == 0u) {
        new_cap = 8u;
        new_shift = 61u;
    } else {
        if (old_cap >= (1u << 31)) fail("integer table too large");
        new_cap = old_cap << 1;
        new_shift = (uint8_t)(table->as.small_table.shift - 1u);
    }
    MlfSmallIntSlot *new_slots = (MlfSmallIntSlot *)raw_calloc((size_t)new_cap, sizeof(MlfSmallIntSlot));
    if (!new_slots) fail("out of memory");
    uint32_t new_mask = new_cap - 1u;
    if (old_slots) {
        for (uint32_t i = 0u; i < old_cap; ++i) {
            MlfValue *k = old_slots[i].key;
            if (k) {
                uint32_t idx = small_table_hash(k, new_shift);
                while (new_slots[idx].key) idx = (idx + 1u) & new_mask;
                new_slots[idx].key = k;
                new_slots[idx].val = old_slots[i].val;
            }
        }
        raw_free(old_slots);
    }
    table->as.small_table.slots = new_slots;
    table->as.small_table.mask = new_mask;
    table->as.small_table.upper_bound = small_table_upper_bound(new_cap);
    table->as.small_table.shift = new_shift;
}

static void promote_table(MlfObj *table) {
    MlfSmallIntSlot *old_slots = table->as.small_table.slots;
    uint32_t old_cap = old_slots ? (table->as.small_table.mask + 1u) : 0u;
    khash_t(mlf_int) *next = kh_init(mlf_int);
    if (!next) fail("out of memory");
    if (old_cap > 0u) {
        if (kh_resize(mlf_int, next, old_cap) < 0) { kh_destroy(mlf_int, next); fail("out of memory"); }
        for (uint32_t i = 0u; i < old_cap; ++i) if (old_slots[i].key) {
            int inserted;
            khiter_t j = kh_put(mlf_int, next, old_slots[i].key, &inserted);
            if (inserted < 0) { kh_destroy(mlf_int, next); fail("out of memory"); }
            kh_val(next, j) = old_slots[i].val;
        }
    }
    small_table_destroy_slots(table);
    table->as.int_table = next;
    table->tag = INT_TABLE;
}

static MlfSmallIntSlot *small_table_put_slot(MlfObj *tbl, MlfValue *key, int *inserted) {
    MlfSmallIntSlot *slots = tbl->as.small_table.slots;
    if (slots) {
        uint32_t mask = tbl->as.small_table.mask;
        uint32_t i = small_table_hash(key, tbl->as.small_table.shift);
        for (;;) {
            MlfValue *k = slots[i].key;
            if (k == key) {
                *inserted = 0;
                return &slots[i];
            }
            if (!k) {
                if (tbl->as.small_table.size < tbl->as.small_table.upper_bound) {
                    slots[i].key = key;
                    slots[i].val = small(0);
                    tbl->as.small_table.size++;
                    *inserted = 1;
                    return &slots[i];
                }
                break;
            }
            i = (i + 1u) & mask;
        }
    }
    small_table_grow(tbl);
    slots = tbl->as.small_table.slots;
    uint32_t mask = tbl->as.small_table.mask;
    uint32_t i = small_table_hash(key, tbl->as.small_table.shift);
    while (slots[i].key) i = (i + 1u) & mask;
    slots[i].key = key;
    slots[i].val = small(0);
    tbl->as.small_table.size++;
    *inserted = 1;
    return &slots[i];
}

MlfValue *mlf_read_int_table(MlfValue *table, MlfValue *key) {
    MlfObj *tbl = expect(table, INT_TABLE);
    key = expect_value(key, INTEGER);
    if (!small_integer(key)) key = table_key(key);
    if (tbl->tag == SMALL_INT_TABLE) {
        if (!small_integer(key)) return small(0);
        MlfSmallIntSlot *slots = tbl->as.small_table.slots;
        if (!slots) return small(0);
        uint32_t mask = tbl->as.small_table.mask;
        uint32_t i = small_table_hash(key, tbl->as.small_table.shift);
        for (;;) {
            MlfValue *k = slots[i].key;
            if (k == key) return slots[i].val;
            if (!k) return small(0);
            i = (i + 1u) & mask;
        }
    }
    khash_t(mlf_int) *t = tbl->as.int_table;
    khiter_t i = kh_get(mlf_int, t, key);
    return i == kh_end(t) ? small(0) : kh_val(t, i);
}

MlfValue *mlf_write_int_table(MlfValue *table, MlfValue *key, MlfValue *entry) {
    MlfValue *tbl_val = expect_value(table, INT_TABLE);
    MlfObj *tbl = mlf_untag(tbl_val);
    key = expect_value(key, INTEGER);
    if (!small_integer(key)) key = table_key(key);
    entry = expect_value(entry, INTEGER);
    if (tbl->tag == SMALL_INT_TABLE) {
        if (small_integer(key)) {
            int inserted = 0;
            MlfSmallIntSlot *slot = small_table_put_slot(tbl, key, &inserted);
            slot->val = entry;
            if (!small_integer(entry)) tbl->as.small_table.has_heap_val = 1u;
            mlf_verify_int_table_non_nursery(key, entry);
            TABLE_WRITTEN(tbl_val, inserted);
            return mlf_constructor(1, 0);
        }
        promote_table(tbl);
    }
    khash_t(mlf_int) *t = tbl->as.int_table;
    if (t->n_occupied >= t->upper_bound && t->n_buckets >= (1u << 31)) fail("integer table too large");
    int inserted;
    khiter_t i = kh_put(mlf_int, t, key, &inserted);
    if (inserted < 0) fail("out of memory");
    kh_val(t, i) = entry;
    mlf_verify_int_table_non_nursery(key, entry);
    TABLE_WRITTEN(tbl_val, inserted);
    return mlf_constructor(1, 0);
}

static inline MlfValue *add_evaluated_integers(MlfValue *a, MlfValue *b) {
    intptr_t bits;
    if (small_integer(a) && small_integer(b) &&
        !__builtin_add_overflow((intptr_t)a, (intptr_t)b - 1, &bits)) return (MlfValue *)bits;
    return mlf_add_int(a, b);
}

static MLF_NOINLINE MlfValue *mlf_add_int_table_slow(MlfValue *table, MlfValue *key, MlfValue *delta) {
    MlfObj *tbl = mlf_untag(table);
    if (!small_integer(key)) key = table_key(key);
    if (tbl->tag == SMALL_INT_TABLE) {
        if (small_integer(key)) {
            int inserted = 0;
            MlfSmallIntSlot *slot = small_table_put_slot(tbl, key, &inserted);
            MlfValue *old = slot->val;
            MlfValue *sum = add_evaluated_integers(old, delta);
            slot->val = sum;
            if (!small_integer(sum)) tbl->as.small_table.has_heap_val = 1u;
            mlf_verify_int_table_non_nursery(key, sum);
            TABLE_WRITTEN(table, inserted);
            MLF_KEEP_ALIVE(tbl);
            return old;
        }
        promote_table(tbl);
    }
    khash_t(mlf_int) *t = tbl->as.int_table;
    if (t->n_occupied >= t->upper_bound && t->n_buckets >= (1u << 31)) fail("integer table too large");
    int inserted;
    khiter_t i = kh_put(mlf_int, t, key, &inserted);
    if (inserted < 0) fail("out of memory");
    if (inserted) kh_val(t, i) = small(0);
    MlfValue *old = kh_val(t, i);
    MlfValue *sum = add_evaluated_integers(old, delta);
    kh_val(t, i) = sum;
    mlf_verify_int_table_non_nursery(key, sum);
    TABLE_WRITTEN(table, inserted);
    MLF_KEEP_ALIVE(tbl);
    return old;
}

/* Fused read/add/write from a checked native region. Its operands are
 * already evaluated, like the compiler's direct array loads. Return the
 * immutable previous value so later uses retain snapshot semantics. */
MlfValue *mlf_add_int_table(MlfValue *table, MlfValue *key, MlfValue *delta) {
    MlfObj *tbl = mlf_untag(table);
    if (MLF_LIKELY(tbl->tag == SMALL_INT_TABLE &&
                   (((uintptr_t)key & (uintptr_t)delta) & (uintptr_t)1u) != 0u)) {
        MlfSmallIntSlot *slots = tbl->as.small_table.slots;
        if (MLF_LIKELY(slots != NULL)) {
            uint32_t mask = tbl->as.small_table.mask;
            uint32_t i0 = small_table_hash(key, tbl->as.small_table.shift);
            MlfSmallIntSlot *s0 = &slots[i0];
            MlfSmallIntSlot *s1 = &slots[(i0 + 1u) & mask];
            MlfValue *k0 = s0->key;
            MlfValue *k1 = s1->key;
            int hit0 = (k0 == key);
            int hit1 = (k1 == key);
            MlfSmallIntSlot *s;
            if (MLF_LIKELY(hit0 | hit1)) {
                s = hit0 ? s0 : s1;
            } else {
                if (!k0 || !k1) return mlf_add_int_table_slow(table, key, delta);
                uint32_t i = (i0 + 2u) & mask;
                for (;;) {
                    MlfValue *k = slots[i].key;
                    if (k == key) {
                        s = &slots[i];
                        break;
                    }
                    if (!k) return mlf_add_int_table_slow(table, key, delta);
                    i = (i + 1u) & mask;
                }
            }
            MlfValue *old = s->val;
            intptr_t bits;
            if (MLF_LIKELY(small_integer(old) &&
                           !__builtin_add_overflow((intptr_t)old, (intptr_t)delta - 1, &bits))) {
                s->val = (MlfValue *)bits;
                TABLE_WRITTEN(table, 0);
                return old;
            }
            return mlf_add_int_table_slow(table, key, delta);
        }
    }
    return mlf_add_int_table_slow(table, key, delta);
}

static size_t array_index(MlfValue *index, size_t length) {
    index = expect_value(index,INTEGER);
    if (!length) fail("array index out of bounds");
    return (size_t)bounded_integer(index,length-1,"array index out of bounds");
}

MlfValue *mlf_st_new_array(MlfValue *size, MlfValue *initial) {
    size_t count = (size_t)bounded_integer(size,
        INT64_MAX / sizeof(MlfValue *),"invalid array length");
    if (!initial) fail("missing runtime value");
    MlfObj *result = value(ST_ARRAY);
    result->as.int_array.length = count;
    result->as.int_array.cells = NULL;
    result->as.int_array.cells = allocate_ptr_array(count);
    for (size_t i = 0; i < count; ++i) result->as.int_array.cells[i] = initial;
    if (count && is_movable_or_pinned_nursery_ptr(initial))
        nursery_register_fresh_old(result->as.int_array.cells, FRESH_OLD_ARRAY_CELLS, count);
    return mlf_tag_whnf(result);
}

MlfValue *mlf_st_read_array(MlfValue *array, MlfValue *index) {
    MlfObj *arr = expect(array,ST_ARRAY);
    size_t i = array_index(index,arr->as.int_array.length);
    /* Snapshot now. A deferred lookup would observe a later write. */
    return arr->as.int_array.cells[i];
}

MlfValue *mlf_st_write_array(MlfValue *array, MlfValue *index, MlfValue *entry) {
    MlfObj *arr = expect(array,ST_ARRAY);
    size_t i = array_index(index,arr->as.int_array.length);
    if (!entry) fail("missing runtime value");
    arr->as.int_array.cells[i] = entry;
    mlf_wb_slot(arr->as.int_array.cells, &arr->as.int_array.cells[i], entry);
    return mlf_constructor(1,0);
}

MlfValue *mlf_st_length_array(MlfValue *array) {
    return small((int64_t)expect(array,ST_ARRAY)->as.int_array.length);
}

static MlfValue *snapshot_lookup(MlfEnv *cells, MlfValue *index) {
    return cells->slots[array_index(index, env_count(cells))];
}

MlfValue *mlf_st_freeze_array(MlfValue *array) {
    MlfObj *arr = expect(array, ST_ARRAY);
    size_t count = arr->as.int_array.length;
    MlfEnv *cells = env_new_uninit(count);
    if (count) memcpy(cells->slots, arr->as.int_array.cells, count * sizeof(MlfValue *));
    return mlf_closure(snapshot_lookup, cells);
}

/* ST actions are ABI v10 compact CLOSUREs taking a State# token (NULL) and
 * returning an unforced value; deep left-nested stBind unwinds iteratively. */
static inline MlfObj *expect_st_closure(MlfValue *entry) {
    MlfValue *val = force_fast(entry);
    if (MLF_UNLIKELY(is_immediate(val))) fail("invalid value for runtime operation");
    MlfObj *fn = mlf_untag(val);
    if (MLF_UNLIKELY(fn->tag != CLOSURE)) fail("invalid value for runtime operation");
    return fn;
}

static MLF_NOINLINE MlfValue *execute_st_bind_loop(MlfObj *fn) {
    Stack continuations;
    continuations.next = NULL;
    continuations.items = NULL;
    continuations.count = 0;
    continuations.capacity = 0;
    for (;;) {
        if (fn->as.closure.code == st_bind_code) {
            MlfValue *const *s = compact_slots_const(fn);
            MlfValue *first = s[0];
            push(&continuations, s[1]);
            fn = expect_st_closure(first);
            continue;
        }
        MlfValue *result = (fn->as.closure.code == st_return_code)
            ? compact_slots_const(fn)[0]
            : fn->as.closure.code(closure_env_arg(fn), NULL);
        if (!continuations.count) { release_stack(&continuations); return result; }
        MlfValue *next = continuations.items[--continuations.count];
        continuations.items[continuations.count] = NULL;
        fn = expect_st_closure(mlf_apply1(next, result));
    }
}

MlfValue *mlf_execute_st_lazy(MlfValue *action) {
    MlfObj *fn = expect_st_closure(action);
    if (fn->as.closure.code == st_bind_code) return execute_st_bind_loop(fn);
    return fn->as.closure.code(closure_env_arg(fn), NULL);
}

MlfValue *mlf_new_array(int64_t p, MlfValue *size, MlfValue *initial) {
    size_t n = (size_t)bounded_integer(size,INT64_MAX / 8,"invalid array length");
    if (p == NEW_BYTE_ARRAY) {
        uint8_t x = mlf_byte(initial);
        MlfObj *result = alloc_byte_array_storage_inline(n);
        if (n) memset(result->as.byte_array.cells, x, n);
        else result->as.byte_array.cells[0] = 0;
        return mlf_tag_whnf(result);
    }
    if (p == NEW_INT_ARRAY) {
        initial = expect_value(initial,INTEGER);
        MlfObj *result = value(INT_ARRAY);
        result->as.int_array.length = n;
        result->as.int_array.cells = NULL;
        result->as.int_array.cells = allocate_ptr_array(n);
        for (size_t i = 0; i < n; ++i) result->as.int_array.cells[i] = initial;
        if (n && is_movable_or_pinned_nursery_ptr(initial))
            nursery_register_fresh_old(result->as.int_array.cells, FRESH_OLD_ARRAY_CELLS, n);
        return mlf_tag_whnf(result);
    }
    double x = unbox_double(initial);
    MlfObj *result = value(DOUBLE_ARRAY);
    result->as.double_array.length = n;
    result->as.double_array.cells = NULL;
    double *cells = allocate_raw_uninit(n ? n * sizeof(double) : 1);
    if (n) for (size_t i = 0; i < n; ++i) cells[i] = x;
    else ((unsigned char *)cells)[0] = 0;
    result->as.double_array.cells = cells;
    return mlf_tag_whnf(result);
}

static MlfValue *write_array(MlfValue *operation_val) {
    MlfObj *operation = mlf_untag(operation_val);
    MlfValue *a = operation->as.array_write.array;
    MlfValue *i = operation->as.array_write.index;
    MlfValue *x = operation->as.array_write.entry;
    if (operation->tag == WRITE_INT_ACTION) {
        MlfObj *arr = expect(a,INT_ARRAY);
        size_t index = array_index(i,arr->as.int_array.length);
        MlfValue *val = expect_value(x,INTEGER);
        arr->as.int_array.cells[index] = val;
        mlf_wb_slot(arr->as.int_array.cells, &arr->as.int_array.cells[index], val);
    } else if (operation->tag == WRITE_BYTE_ACTION) {
        MlfObj *arr = expect(a,BYTE_ARRAY);
        size_t index = array_index(i,arr->as.byte_array.length);
        arr->as.byte_array.cells[index] = mlf_byte(x);
    } else {
        MlfObj *arr = expect(a,DOUBLE_ARRAY);
        size_t index = array_index(i,arr->as.double_array.length);
        arr->as.double_array.cells[index] = unbox_double(x);
    }
    return mlf_constructor(1,0);
}

MlfValue *mlf_bytes_from_string(MlfValue *text) {
    MlfObj *t = expect(text, STRING);
    size_t length = t->as.string.length;
    if (length > INT64_MAX / 8) fail("invalid array length");
    MlfObj *result = alloc_byte_array_storage_inline(length);
    if (length) memcpy(result->as.byte_array.cells, t->as.string.bytes, length);
    else result->as.byte_array.cells[0] = 0;
    MLF_KEEP_ALIVE(t);
    return mlf_tag_whnf(result);
}

MlfValue *mlf_put_bytes(MlfValue *array, MlfValue *start, MlfValue *size) {
    MlfObj *a = expect(array,BYTE_ARRAY);
    size_t length = a->as.byte_array.length;
    size_t offset = (size_t)bounded_integer(start,length,"byte slice out of bounds");
    size_t count = (size_t)bounded_integer(size,length-offset,"byte slice out of bounds");
    if (fwrite(a->as.byte_array.cells+offset,1,count,stdout) != count || fflush(stdout) == EOF)
        fail("IO error: output failed");
    return mlf_constructor(1,0);
}

MlfValue *mlf_new_int_table(void) {
    MlfObj *result = value(SMALL_INT_TABLE);
    result->as.small_table.slots = NULL;
    result->as.small_table.mask = 0u;
    result->as.small_table.size = 0u;
    result->as.small_table.upper_bound = 0u;
    result->as.small_table.shift = 0u;
    result->as.small_table.has_heap_val = 0u;
    old_register_finalizer(result);
    MlfValue *val = mlf_tag_whnf(result);
    TABLE_CREATED(val);
    return val;
}


/* Executor frames are distinct from user continuations. Both normal return
 * and typed-error unwind reset async dispatch state; arbitrary panic is fatal. */
static MlfValue *io_frame(Tag tag, MlfValue *payload) {
    MlfObj *frame = value(tag);
    frame->as.indirect = payload;
    return mlf_tag_whnf(frame);
}

int32_t mlf_run(MlfValue *root, int64_t is_io) {
    if (!is_io) { (void)force_fast(root); cleanup(); return 0; }
    Stack continuations = {0};
    MlfValue *current = root;
    for (;;) {
        MlfValue *op_val = force_fast(current);
        MlfObj *operation = is_immediate(op_val) ? NULL : mlf_untag(op_val);
        MlfValue *result;
        if (operation && operation->tag == ASYNC_ACTION) {
            if (mlf_sys_run_async_action(operation, &continuations, &current, &result)) continue;
        } else
        if (operation && operation->tag == NATIVE_IO) {
            current = operation->as.closure.code(operation->as.closure.env,NULL);
            continue;
        }
        else if (operation && operation->tag == NATIVE_IO_VALUE) {
            result = operation->as.closure.code(operation->as.closure.env,NULL);
        }
        else if (operation && operation->tag == PUT_BYTES_ACTION) {
            result = mlf_put_bytes(operation->as.array_write.array,operation->as.array_write.index,
                                   operation->as.array_write.entry);
        } else if (operation && operation->tag == CRC32_ACTION) {
            result = mlf_sys_run_crc32(operation);
        } else if (operation && operation->tag == IO_ACTION3) {
            if (!mlf_sys_run_action(operation, &result)) fail("invalid ternary IO action");
        } else if (operation && operation->tag == WRITE_TABLE_ACTION) {
            result = mlf_write_int_table(operation->as.array_write.array,operation->as.array_write.index,
                                         operation->as.array_write.entry);
        } else if (operation && (operation->tag == WRITE_INT_ACTION ||
                   operation->tag == WRITE_DOUBLE_ACTION || operation->tag == WRITE_BYTE_ACTION)) {
            result = write_array(op_val);
        } else {
        operation = expect(op_val,ACTION);
        switch (operation->as.action.operation) {
        case CATCH_IO_ERROR:
            push(&continuations, io_frame(IO_CATCH_FRAME, operation->as.action.second));
            current = operation->as.action.first;
            continue;
        case IO_ERROR: case IO_ERROR_WITH_STACK: {
            MlfValue *error = expect_value(operation->as.action.first, IO_ERROR_VALUE);
            MlfValue *stack = operation->as.action.operation == IO_ERROR_WITH_STACK
                ? operation->as.action.second : NULL;
            MlfValue *contexts = mlf_constructor(SOURCE_NIL, 0);
            MlfValue *handler = NULL;
            while (continuations.count) {
                MlfValue *frame = continuations.items[--continuations.count];
                continuations.items[continuations.count] = NULL;
                if (!is_immediate(frame)) {
                    MlfObj *fobj = mlf_untag(frame);
                    if (fobj->tag == IO_ASYNC_FINISH_FRAME)
                        (void)mlf_sys_finish_async_frame(fobj->as.indirect);
                    else if (fobj->tag == IO_HANDLER_FRAME)
                        contexts = mlf_constructor2(SOURCE_CONS, fobj->as.indirect, contexts);
                    else if (fobj->tag == IO_CATCH_FRAME) {
                        handler = fobj->as.indirect;
                        break;
                    }
                }
            }
            if (!handler) uncaught_io_error(error, stack, contexts);
            /* A typed catch strips the old context. Its handler establishes
             * a fresh, dynamically scoped annotation; normal return removes it. */
            push(&continuations, io_frame(IO_HANDLER_FRAME, error));
            current = mlf_application(handler, error);
            continue;
        }
        case IO_BIND:
            push(&continuations, operation->as.action.second);
            current = operation->as.action.first;
            continue;
        case IO_RETURN: result = operation->as.action.first; break;
        case ST_TO_IO: result = mlf_execute_st_lazy(operation->as.action.first); break;
        case GET_LINE: result = read_line(); break;
        case BYTE_ARRAY_EQUAL:
            result = byte_array_equal(operation->as.action.first, operation->as.action.second); break;
        case GET_ARG_COUNT: result = small(argument_count); break;
        case GET_ARG: result = get_argument(operation->as.action.first); break;
        case GET_CONTENTS: result = read_contents(); break;
        case PUT_ERR:
            write_error(operation->as.action.first);
            result = mlf_constructor(1,0); break;
        case EXIT_WITH: {
            int status = (int)bounded_integer(operation->as.action.first,255,"exit status must be between 0 and 255");
            cleanup(); exit(status);
        }
        case GET_BYTE_LINE: result = mlf_get_byte_line(); break;
        case NEW_INT_TABLE: result = mlf_new_int_table(); break;
        case READ_INT_TABLE:
            result = mlf_read_int_table(operation->as.action.first,operation->as.action.second); break;
        case PUT_STR: case PUT_STR_LN:
            write_string(operation->as.action.first, operation->as.action.operation == PUT_STR_LN);
            result = mlf_constructor(1,0); break;
        case PRINT_INT:
            write_string(show_integer(operation->as.action.first), 1);
            result = mlf_constructor(1,0); break;
        case NEW_INT_ARRAY: case NEW_DOUBLE_ARRAY: case NEW_BYTE_ARRAY:
            result = mlf_new_array(operation->as.action.operation,operation->as.action.first,operation->as.action.second);
            break;
        case READ_INT_ARRAY: {
            MlfObj *a = expect(operation->as.action.first,INT_ARRAY);
            size_t i = array_index(operation->as.action.second,a->as.int_array.length);
            result = a->as.int_array.cells[i]; break;
        }
        case READ_DOUBLE_ARRAY: {
            MlfObj *a = expect(operation->as.action.first,DOUBLE_ARRAY);
            size_t i = array_index(operation->as.action.second,a->as.double_array.length);
            result = mlf_double(a->as.double_array.cells[i]); break;
        }
        case READ_BYTE_ARRAY: {
            MlfObj *a = expect(operation->as.action.first,BYTE_ARRAY);
            size_t i = array_index(operation->as.action.second,a->as.byte_array.length);
            result = small(a->as.byte_array.cells[i]); break;
        }
        case BYTE_ARRAY_FROM_STRING:
            result = mlf_bytes_from_string(operation->as.action.first); break;
        case LENGTH_BYTE_ARRAY:
            result = small((int64_t)expect(operation->as.action.first,BYTE_ARRAY)->as.byte_array.length); break;
        case LENGTH_INT_ARRAY:
            result = small((int64_t)expect(operation->as.action.first,INT_ARRAY)->as.int_array.length); break;
        case LENGTH_DOUBLE_ARRAY:
            result = small((int64_t)expect(operation->as.action.first,DOUBLE_ARRAY)->as.double_array.length); break;
        default:
            if (!mlf_sys_run_action(operation, &result)) fail("invalid IO action");
            break;
        }
        }
        MlfValue *next = NULL;
        while (continuations.count) {
            MlfValue *frame = continuations.items[--continuations.count];
            continuations.items[continuations.count] = NULL;
            if (!is_immediate(frame)) {
                MlfObj *fobj = mlf_untag(frame);
                if (fobj->tag == IO_CATCH_FRAME || fobj->tag == IO_HANDLER_FRAME) continue;
                if (fobj->tag == IO_ASYNC_FINISH_FRAME) {
                    result = mlf_sys_finish_async_frame(fobj->as.indirect);
                    continue;
                }
            }
            next = frame;
            break;
        }
        if (!next) break;
        current = mlf_apply1(next, result);
    }
    release_stack(&continuations);
    cleanup();
    return 0;
}

/* Internal bridge helpers exported to mlf_runtime_sys.c / mlf_runtime_sys_stub.c. */
_Noreturn void mlf_rt_fail(const char *message) { fail(message); }
void *mlf_rt_allocate(size_t size) { return allocate(size); }
void *mlf_rt_allocate_raw_uninit(size_t size) { return allocate_raw_uninit(size); }
MlfObj *mlf_rt_value(Tag tag) { return value(tag); }
MlfObj *mlf_rt_expect(MlfValue *entry, Tag tag) { return expect(entry, tag); }
MlfValue *mlf_rt_expect_value(MlfValue *entry, Tag tag) { return expect_value(entry, tag); }
int64_t mlf_rt_unbox_integer(MlfValue *entry) { return unbox_integer(entry); }
uint64_t mlf_rt_bounded_integer(MlfValue *entry, uint64_t limit, const char *error) {
    return bounded_integer(entry, limit, error);
}
int mlf_rt_valid_utf8(const unsigned char *bytes, size_t length) { return valid_utf8(bytes, length); }
const char *mlf_rt_file_path(MlfValue *entry) { return file_path(entry); }
MlfValue *mlf_rt_io_frame(Tag tag, MlfValue *payload) { return io_frame(tag, payload); }
void mlf_rt_stack_push(Stack *stack, MlfValue *item) { push(stack, item); }
void mlf_rt_old_mark_val(const MlfValue *v) { old_mark_val(v); }
void mlf_rt_old_mark_completion_ptr(const void *ptr) { old_mark_completion_ptr(ptr); }
