/* Preserve a callable boundary for infrequent subsystem operations. */
#if defined(_MSC_VER)
#define MLF_NOINLINE __declspec(noinline)
#elif defined(__GNUC__) || defined(__clang__)
#define MLF_NOINLINE __attribute__((noinline))
#else
#define MLF_NOINLINE
#endif
/* Runtime support for native xMLF functions, not an AST interpreter.
 * Call-by-need memoizes values; executing an IO action is never memoized.
 * The IO driver and explicitly rooted native IO entries collect. Ordinary
 * lazy evaluation and scalar primitives never collect on the native stack.
 */
#define _DEFAULT_SOURCE 1
#define _DARWIN_C_SOURCE 1
#define _POSIX_C_SOURCE 200809L
#define _XOPEN_SOURCE 700
#include "mlf_runtime.h"
#include <gmp.h>
#include <errno.h>
#include <inttypes.h>
#include <limits.h>
#include <math.h>
#include <setjmp.h>
#include <stddef.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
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
/* Define MLF_RUNTIME_EXTERNAL_PROCESS_SUPERVISOR when linking a separately
 * compiled mlf_process_supervisor.c. The default embeds the same implementation. */
#if !defined(MLF_RUNTIME_EXTERNAL_PROCESS_SUPERVISOR)
#define MLF_PROCESS_SUPERVISOR_IMPLEMENTATION
#endif
#include "mlf_process_supervisor.h"
#if defined(_WIN32)
#include "mlf_windows.h"
#endif
#if defined(__APPLE__)
#include <mach-o/dyld.h>
#endif

/* Compact BDWGC is the only native ABI. Every pointer-bearing allocation
 * uses the collector; GMP limbs use atomic allocations. */
#include <gc/gc.h>
#include <gc/gc_mark.h>

#if defined(__GNUC__) || defined(__clang__)
#define MLF_LIKELY(x) __builtin_expect(!!(x), 1)
#define MLF_UNLIKELY(x) __builtin_expect(!!(x), 0)
#define MLF_PREFETCH_R(addr) __builtin_prefetch((addr), 0, 3)
#else
#define MLF_LIKELY(x) (x)
#define MLF_UNLIKELY(x) (x)
#define MLF_PREFETCH_R(addr) ((void)(addr))
#endif

#if defined(_MSC_VER) && (!defined(__STDC_VERSION__) || __STDC_VERSION__ < 201112L)
#define MLF_ALIGNAS(n) __declspec(align(n))
#else
#define MLF_ALIGNAS(n) _Alignas(n)
#endif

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

#if MLF_HAS_ASAN && (defined(__GNUC__) || defined(__clang__))
#define MLF_NO_ASAN __attribute__((no_sanitize("address")))
#else
#define MLF_NO_ASAN
#endif

static void old_trace_obj_hook(void *obj_ptr, size_t slot_or_payload_bytes, int is_large);
static void old_trace_env_hook(void *env_ptr);
static void old_trace_completion_hook(void *ptr, uint32_t ckind);
#define MLF_OLDGEN_TRACE_OBJ_FN old_trace_obj_hook
#define MLF_OLDGEN_TRACE_ENV_FN old_trace_env_hook
#define MLF_OLDGEN_TRACE_COMPLETION_FN old_trace_completion_hook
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
static int oldgen_enabled;
static size_t old_pending_max_heap_bytes;
#define MLF_COMPLETION_WB_SLOT(owner, slot, val) mlf_wb_slot((owner), (slot), (val))
#include "mlf_completion.h"
static void gc_register_layout(void);
static void gc_verify_static_alignment(void);
static void nursery_init(void);
static void oldgen_setup_hooks(int verify_level);
static void *raw_malloc(size_t size) { return malloc(size ? size : 1); }
static void *raw_calloc(size_t count, size_t size) { return calloc(count ? count : 1, size ? size : 1); }
static void *raw_realloc(void *memory, size_t size) { return realloc(memory, size ? size : 1); }
static void raw_free(void *memory) { free(memory); }
static void *old_gmp_malloc(size_t size) {
    void *memory = raw_malloc(size);
    if (!memory) abort();
    return memory;
}
static void *old_gmp_realloc(void *memory, size_t old_size, size_t size) {
    (void)old_size;
    void *result = raw_realloc(memory, size);
    if (!result) abort();
    return result;
}
static void old_gmp_free(void *memory, size_t size) { (void)size; raw_free(memory); }
static void *gc_integer_malloc(size_t size) {
    void *memory = GC_MALLOC_ATOMIC(size ? size : 1);
    if (!memory) abort();
    return memory;
}
static void *gc_integer_realloc(void *memory, size_t old_size, size_t size) {
    (void)old_size;
    void *result = GC_REALLOC(memory,size ? size : 1);
    if (!result) abort();
    return result;
}
static void gc_integer_free(void *memory, size_t size) { (void)size; GC_FREE(memory); }
#if !defined(GC_DEBUG) && !defined(GC_DEBUG_REPLACEMENT)
static size_t gc_interior_pad;
#endif
static void gc_start(void) {
    static int initialized;
    if (initialized) return;
    initialized = 1;

    int verify_level = 0;
    const char *verify_env = getenv("MLF_GC_VERIFY");
    if (verify_env && verify_env[0] >= '1' && verify_env[0] <= '2') {
        verify_level = verify_env[0] - '0';
    }

#if defined(GC_DEBUG) || defined(GC_DEBUG_REPLACEMENT) || defined(MLF_ALLOCATION_AUDIT)
    oldgen_enabled = 0;
#else
    /* W4-3A: Precise non-moving Mark-Sweep Old-Gen is ON by default.
     * Set MLF_OLDGEN=0 to roll back to BDWGC at runtime with zero rebuild. */
    const char *og_env = getenv("MLF_OLDGEN");
    oldgen_enabled = (og_env && og_env[0] == '0') ? 0 : 1;
#endif

    if (oldgen_enabled) {
        oldgen_setup_hooks(verify_level);
        mp_set_memory_functions(old_gmp_malloc, old_gmp_realloc, old_gmp_free);
        gc_verify_static_alignment();
        nursery_init();
        return;
    }

    /* Disable arbitrary interior pointers by default so exact 16n-byte
     * objects do not pay an extra 16-byte granule; any set
     * GC_ALL_INTERIOR_POINTERS environment variable preserves upstream
     * BDWGC's interior-pointer mode. */
    if (!GC_is_init_called() && !getenv("GC_ALL_INTERIOR_POINTERS"))
        GC_set_all_interior_pointers(0);
    gc_register_layout();
    GC_INIT();
#if !defined(GC_DEBUG) && !defined(GC_DEBUG_REPLACEMENT)
    gc_interior_pad = GC_get_all_interior_pointers() ? 1 : 0;
#endif
#if !defined(GC_FREE_SPACE_DIVISOR)
    if (!getenv("GC_FREE_SPACE_DIVISOR")) GC_set_free_space_divisor(1);
#endif
#if !defined(GC_INITIAL_HEAP_SIZE)
    if (!getenv("GC_INITIAL_HEAP_SIZE")) {
        const size_t preferred = 512 * 1024 * 1024;
        size_t current = GC_get_heap_size();
        /* GC_INIT has already read any maximum-heap setting. Expansion is
         * only a preference: GC_expand_hp also honors a cap set through the
         * collector API, and may reject the request without failing startup. */
        if (current < preferred) (void)GC_expand_hp(preferred - current);
    }
#endif
    mp_set_memory_functions(gc_integer_malloc,gc_integer_realloc,gc_integer_free);
    gc_verify_static_alignment();
    nursery_init();
}
#if defined(GC_DEBUG) || defined(GC_DEBUG_REPLACEMENT)
/* The batch API has no debugging allocator counterpart. */
static void *gc_malloc(size_t size) { gc_start(); return GC_MALLOC(size ? size : 1); }
static void *gc_malloc_atomic(size_t size) { gc_start(); return GC_MALLOC_ATOMIC(size ? size : 1); }
#else
/* The runtime is single-threaded. Cache one traced batch per exact 16-byte
 * size class (1..256 bytes); GC_malloc_many rounds according to the active
 * interior-pointer setting, avoiding extra 16-byte padding when disabled.
 * Batches are cleared except for first-word links. */
static void *gc_small_pending[17];
static void *gc_malloc(size_t size) {
    if (size > 256) { gc_start(); return GC_MALLOC(size); }
    if (gc_interior_pad) {
        size_t index = size / 16;
        void *result = gc_small_pending[index];
        if (!result) {
            gc_start();
            result = GC_malloc_many((index + 1) * 16 - 1);
            if (!result) return GC_MALLOC(size ? size : 1);
        }
        void *next = GC_NEXT(result);
        gc_small_pending[index] = next;
        GC_NEXT(result) = NULL;
        GC_reachable_here(next);
        return result;
    }
    size_t index = size ? (size - 1) / 16 : 0;
    void *result = gc_small_pending[index];
    if (!result) {
        gc_start();
        if (gc_interior_pad) return gc_malloc(size);
        result = GC_malloc_many((index + 1) * 16);
        if (!result) return GC_MALLOC(size ? size : 1);
    }
    void *next = GC_NEXT(result);
    gc_small_pending[index] = next;
    GC_NEXT(result) = NULL;
    GC_reachable_here(next);
    return result;
}
static void *gc_malloc_atomic(size_t size) {
    gc_start();
    return GC_MALLOC_ATOMIC(size ? size : 1);
}
#endif
static void *gc_calloc(size_t count, size_t size) {
    if (size && count > SIZE_MAX / size) return NULL;
    return gc_malloc(count * size);
}
static void *gc_realloc(void *memory, size_t size) {
    if (MLF_UNLIKELY(memory && in_nursery(memory))) {
        fprintf(stderr, "Runtime: FATAL gc_realloc called on nursery pointer %p\n", memory);
        abort();
    }
    gc_start();
    return !memory || GC_base(memory) ? GC_REALLOC(memory,size ? size : 1) : realloc(memory,size);
}
static void gc_free(void *memory) {
    if (!memory) return;
    if (MLF_UNLIKELY(in_nursery(memory))) {
        fprintf(stderr, "Runtime: FATAL gc_free called on nursery pointer %p\n", memory);
        abort();
    }
    if (GC_base(memory)) {
#if defined(GC_DEBUG_REPLACEMENT) && !defined(GC_DEBUG)
        /* Under GC_DEBUG_REPLACEMENT without GC_DEBUG, GC_MALLOC produces debug
         * objects while GC_MALLOC_ATOMIC produces plain objects and GC_FREE
         * expands to plain GC_free; let the collector reclaim both safely. */
        return;
#else
        GC_FREE(memory);
#endif
    } else free(memory);
}
/* P0-8 & P1-1: No global #define malloc/calloc/realloc/free trap!
 * khash uses runtime dual-mode allocators: libc raw_* under MLF_OLDGEN=1
 * (finalized on sweep via old_fin_list), BDWGC gc_* under MLF_OLDGEN=0. */
static void *mlf_kh_calloc(size_t count, size_t size) {
    return oldgen_enabled ? raw_calloc(count, size) : gc_calloc(count, size);
}
static void *mlf_kh_malloc(size_t size) {
    return oldgen_enabled ? raw_malloc(size) : gc_malloc_atomic(size);
}
static void *mlf_kh_realloc(void *memory, size_t size) {
    return oldgen_enabled ? raw_realloc(memory, size) : gc_realloc(memory, size);
}
static void mlf_kh_free(void *memory) {
    if (oldgen_enabled) raw_free(memory);
    else gc_free(memory);
}
#define kcalloc(N, Z)  mlf_kh_calloc((N), (Z))
#define kmalloc(Z)     mlf_kh_malloc((Z))
#define krealloc(P, Z) mlf_kh_realloc((P), (Z))
#define kfree(P)       mlf_kh_free((P))
#include "khash.h"

/* Export one epoch for the entire native layout and primitive contract. */
void mlf_require_runtime_v9_abi(void) {}

static void nursery_register_static_roots(void *low, void *high);

void mlf_register_roots(void *low, void *high) {
    if (!low || !high || (uintptr_t)low >= (uintptr_t)high) return;
    gc_start();
    if (!oldgen_enabled) GC_add_roots(low, high);
    nursery_register_static_roots(low, high);
}

typedef enum {
    HOLE, BUSY, INDIRECT, THUNK, APPLICATION, CLOSURE,
    INTEGER, MLF_BOOLEAN, STRING, CONSTRUCTOR, PRIMITIVE, ACTION,
    CONSTRUCTOR_1, CONSTRUCTOR_2, DOUBLE, INT_ARRAY, DOUBLE_ARRAY,
    WRITE_INT_ACTION, WRITE_DOUBLE_ACTION, NATIVE_IO,
    BYTE_ARRAY, WRITE_BYTE_ACTION, PUT_BYTES_ACTION, INT_TABLE, WRITE_TABLE_ACTION,
    SMALL_INT_TABLE, ST_ACTION, ST_ARRAY, CONSTRUCTOR_WIDE,
    ASYNC_SCOPE, COMPLETION, ASYNC_SUBSCRIPTION, ASYNC_ACTION,
    IO_ERROR_VALUE, IO_CATCH_FRAME, IO_ASYNC_FINISH_FRAME,
    CALL_STACK, IO_HANDLER_FRAME, BIG_INTEGER, NATIVE_IO_VALUE, CRC32_ACTION,
    CLOSURE_MULTI, ST_WRITE_ACTION
} Tag;

/* These numbers are shared with primitiveCode in MLF.LLVM. */
typedef enum {
    IO_RETURN, IO_BIND, PUT_STR, PUT_STR_LN, GET_LINE, PRINT_INT,
    CONCAT_STRING, SHOW_INT, ADD_INT, SUB_INT, EQ_INT, LT_INT,
    EQ_STRING, IF_THEN_ELSE, MUL_INT, QUOT_INT, REM_INT, READ_INT,
    ADD_DOUBLE, SUB_DOUBLE, MUL_DOUBLE, DIV_DOUBLE, SQRT_DOUBLE,
    EQ_DOUBLE, LT_DOUBLE, INT_TO_DOUBLE, FORMAT_DOUBLE,
    NEW_INT_ARRAY, READ_INT_ARRAY, WRITE_INT_ARRAY, LENGTH_INT_ARRAY,
    NEW_DOUBLE_ARRAY, READ_DOUBLE_ARRAY, WRITE_DOUBLE_ARRAY, LENGTH_DOUBLE_ARRAY,
    NEW_BYTE_ARRAY, READ_BYTE_ARRAY, WRITE_BYTE_ARRAY, LENGTH_BYTE_ARRAY,
    BYTE_ARRAY_FROM_STRING, PUT_BYTES, GET_BYTE_LINE, NEW_INT_TABLE, READ_INT_TABLE, WRITE_INT_TABLE,
    AND_INT,
    STRING_LENGTH, STRING_CODE_AT, STRING_SLICE, STRING_FROM_CODE, MLF_COMPARE_STRING,
    READ_DOUBLE, DOUBLE_TO_BITS, DOUBLE_FROM_BITS, SEQ, PANIC,
    READ_FILE, WRITE_FILE, FILE_EXISTS, CANONICAL_PATH, GET_ARG_COUNT, GET_ARG, PUT_ERR, EXIT_WITH,
    GET_EXECUTABLE_PATH, GET_CONTENTS,
    ST_RETURN, ST_BIND, RUN_ST, NEW_ST_ARRAY, READ_ST_ARRAY, WRITE_ST_ARRAY, LENGTH_ST_ARRAY,
    GET_ENV, SET_ENV, UNSET_ENV, RUN_PROCESS, LIST_DIRECTORY, DIRECTORY_EXISTS, FILE_DIGEST, ACQUIRE_FILE_LOCK, RELEASE_FILE_LOCK, PROCESS_SUPERVISOR,
    ASYNC_SCOPE_NEW, ASYNC_SCOPE_CLOSE, ASYNC_NEW_COMPLETION, ASYNC_RESOLVE_COMPLETION,
    ASYNC_READ_COMPLETION, ASYNC_SUBSCRIBE_COMPLETION, ASYNC_SUBSCRIPTION_STATUS,
    ASYNC_CANCEL_SUBSCRIPTION, ASYNC_STEP, ASYNC_ENQUEUE, ASYNC_DELAY, ASYNC_WAIT,
    TEXT_TO_CHARS, TEXT_FROM_CHARS, CHAR_CODE, CHAR_FROM_CODE,
    USER_ERROR, IO_ERROR, CATCH_IO_ERROR, IO_ERROR_STRING,
    EMPTY_CALL_STACK, PUSH_CALL_STACK, PRETTY_CALL_STACK, IO_ERROR_WITH_STACK,
    CONCAT_STRING_LIST,
    OR_INT, XOR_INT, SHIFT_LINT, SHIFT_RINT, UNSIGNED_SHIFT_RINT, COUNT_LEADING_ZEROS_INT, COUNT_TRAILING_ZEROS_INT, POP_COUNT_INT, INT_TO_INTEGER, INTEGER_TO_INT, ADD_INTEGER, SUB_INTEGER, MUL_INTEGER, QUOT_INTEGER, REM_INTEGER, EQ_INTEGER, LT_INTEGER, SHOW_INTEGER, READ_INTEGER, INTEGER_TO_DOUBLE, UNSIGNED_LT_INT,
    READ_BYTE_FILE_OR_ERROR, WRITE_BYTE_FILE_OR_ERROR, BYTE_ARRAY_DIGEST, FREEZE_ST_ARRAY, ST_TO_IO, BYTE_ARRAY_CRC32, PACK_STRING_FIELDS, STRING_UTF8_LENGTH, BYTE_ARRAY_EQUAL,
    PRIMITIVE_COUNT
} Primitive;

struct MlfEnv {
    size_t count;
    MlfValue *slots[];
};

static khint_t integer_hash(MlfValue *key);
static int integer_equal(MlfValue *a, MlfValue *b);
KHASH_INIT(mlf_int, MlfValue *, MlfValue *, 1, integer_hash, integer_equal)
/* Immediate keys need only pointer equality. Upgrade to the fully general
 * table on the first wide Int64 key; values retain all 64 bits in both. */
#define tagged_hash(key) kh_int64_hash_func((uint64_t)((int64_t)(intptr_t)(key) >> 1))
#define tagged_equal(a,b) ((a) == (b))
KHASH_INIT(mlf_tagged, MlfValue *, MlfValue *, 1, tagged_hash, tagged_equal)

typedef struct MlfObj MlfObj;

struct MlfObj {
    MLF_ALIGNAS(16) Tag tag;
    union {
        MlfValue *indirect;
        struct { MlfCode code; MlfEnv *env; } closure;
        struct { MlfCode code; MlfEnv *env; const MlfMultiDesc *desc; } closure_multi;
        struct { MlfValue *function, *argument; } application;
        mpz_t integer; /* Explicit arbitrary-precision Integer only. */
        int64_t fixed_integer;
        double floating;
        struct { size_t length; MlfValue **cells; } int_array;
        struct { size_t length; double *cells; } double_array;
        struct { size_t length; unsigned char *cells; } byte_array;
        khash_t(mlf_int) *int_table;
        khash_t(mlf_tagged) *small_table;
        struct { MlfValue *array, *index, *entry; } array_write;
        int boolean;
        struct { size_t length; char *bytes; size_t *indices; } string;
        struct {
            int64_t identity, arity;
            union {
                MlfEnv *fields;
                MlfValue *wide_first;
            };
        } constructor;
        struct { int64_t identity; MlfValue *fields[2]; } packed;
        struct { Primitive identity; MlfEnv *arguments; } primitive;
        struct { Primitive operation; MlfValue *first, *second; } action;
        MlfCompletionScope *async_scope;
        MlfCompletion *completion;
        struct { MlfCompletionResume *resume; MlfCompletionStatus rejected; } subscription;
    } as;
};

/* Opaque external handle (MlfValue *) vs internal raw header (MlfObj *) boundary.
 * Struct MlfValue is intentionally never defined so direct field dereference on
 * MlfValue * fails at compile time. ABI v9 enables canonical Bit-3 WHNF pointer
 * tagging (base + 8): any immediate (bits & 7 != 0) or WHNF heap object
 * (base + 8, bits & 15 == 8) satisfies (bits & 15) != 0, while NULL and deferred
 * objects (HOLE/BUSY/INDIRECT/THUNK/APPLICATION) have (bits & 15) == 0. */
static int nursery_verify;
static inline int is_immediate(const MlfValue *v) { return ((uintptr_t)v & 7u) != 0u; }
static inline int is_whnf_fast(const MlfValue *v) { return ((uintptr_t)v & 15u) != 0u; }
static inline MlfObj *mlf_untag(MlfValue *v) {
    return (MlfObj *)((char *)v - ((uintptr_t)v & 8u));
}
static inline const MlfObj *mlf_untag_const(const MlfValue *v) {
    return (const MlfObj *)((const char *)v - ((uintptr_t)v & 8u));
}
static inline MlfValue *mlf_tag_whnf(MlfObj *o) {
    if (MLF_UNLIKELY(nursery_verify >= 1 && (((uintptr_t)o & 15u) != 0u || o->tag < CLOSURE))) {
        fprintf(stderr, "MLF_GC_VERIFY FAIL: mlf_tag_whnf invalid obj %p (tag=%u)\n",
                (const void *)o, (unsigned)o->tag);
        abort();
    }
    return (MlfValue *)((char *)o + 8);
}
static inline MlfValue *mlf_tag_whnf_const(const MlfObj *o) {
    if (MLF_UNLIKELY(nursery_verify >= 1 && (((uintptr_t)o & 15u) != 0u || o->tag < CLOSURE))) {
        fprintf(stderr, "MLF_GC_VERIFY FAIL: mlf_tag_whnf_const invalid obj %p (tag=%u)\n",
                (const void *)o, (unsigned)o->tag);
        abort();
    }
    return (MlfValue *)(uintptr_t)((const char *)o + 8);
}
static inline MlfValue *mlf_tag_deferred(MlfObj *o) {
    if (MLF_UNLIKELY(nursery_verify >= 1 && (((uintptr_t)o & 15u) != 0u || o->tag >= CLOSURE))) {
        fprintf(stderr, "MLF_GC_VERIFY FAIL: mlf_tag_deferred invalid obj %p (tag=%u)\n",
                (const void *)o, (unsigned)o->tag);
        abort();
    }
    return (MlfValue *)o;
}

/* A demanded closure application in generated code uses this ABI. */
_Static_assert(CLOSURE == 5, "compact closure tag ABI");
_Static_assert(CLOSURE_MULTI == 41, "compact multi-argument closure tag ABI");
_Static_assert(ST_WRITE_ACTION == 42 && ST_WRITE_ACTION > CLOSURE, "private ST_WRITE_ACTION WHNF tag");
_Static_assert(sizeof(MlfObj) == 32u, "ST_ACTION / ST_WRITE_ACTION 32B layout");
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

/* Wide compact constructors keep MlfObj as their first real subobject.
 * Field zero uses its final pointer slot (wide_first); remaining fields follow. */
typedef struct {
    MlfObj value;
    MlfValue *remaining_fields[];
} WideConstructor;
_Static_assert(offsetof(WideConstructor, remaining_fields) == 32, "compact wide tail ABI");
static MlfValue *wide_field(const MlfObj *value, uint64_t index) {
    return index ? ((const WideConstructor *)value)->remaining_fields[index - 1]
                 : value->as.constructor.wide_first;
}

static void gc_register_layout(void) {
    /* A general constructor may share an allocation with its environment.
     * Retain that allocation even when only an environment reference remains
     * and the embedding caller has disabled arbitrary interior pointers.
     * Register before initialization/allocation; when GC_DEBUG or
     * GC_DEBUG_REPLACEMENT is enabled, account for collector debug headers. */
#if defined(GC_DEBUG) || defined(GC_DEBUG_REPLACEMENT)
    GC_debug_register_displacement(8);
    GC_debug_register_displacement(sizeof(MlfObj));
    /* Generated field views can outlive the value pointer itself. */
    GC_debug_register_displacement(offsetof(MlfObj, as.constructor.fields));
#else
    GC_REGISTER_DISPLACEMENT(8);
    GC_REGISTER_DISPLACEMENT(sizeof(MlfObj));
    /* Generated field views can outlive the value pointer itself. */
    GC_REGISTER_DISPLACEMENT(offsetof(MlfObj, as.constructor.fields));
#endif
}

#define MLF_STACK_INLINE_CAP 16
typedef struct Stack {
    MlfValue **items;
    size_t count, capacity;
    struct Stack *next;
    MlfValue *inline_items[MLF_STACK_INLINE_CAP];
} Stack;
/* Register auxiliary stacks so fatal IO/black-hole errors also release them. */
static Stack *active_stacks;
static MlfRoots *native_roots;
static void cleanup(void);
static void mlf_process_binding_clear(void);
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
_Static_assert(offsetof(MlfObj, as.packed.identity) == 8, "constructor identity ABI");
_Static_assert(offsetof(MlfObj, as.packed.fields) == 16, "constructor field ABI");
_Static_assert(offsetof(MlfObj, as.constructor.fields) == 24 &&
               offsetof(MlfObj, as.constructor.wide_first) == 24, "general constructor environment ABI");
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
_Static_assert(sizeof(MlfPapDesc) == 24 &&
               offsetof(MlfPapDesc, header) == 0 &&
               offsetof(MlfPapDesc, worker) == 8 &&
               offsetof(MlfPapDesc, strict_order_packed) == 16,
               "generic PAP descriptor ABI");
_Static_assert(STRING == 8 && offsetof(MlfObj, as.string.length) == 8 &&
               offsetof(MlfObj, as.string.bytes) == 16 &&
               offsetof(MlfObj, as.string.indices) == 24, "compact static string ABI");
_Static_assert(sizeof(MlfRoots) == 24, "native roots ABI");
#define SMALL_MIN (-(INT64_C(1) << 62))
#define SMALL_MAX ((INT64_C(1) << 62) - 1)
static int small_integer(const MlfValue *p) { return ((uintptr_t)p & 1) != 0; }
static int64_t small_value(const MlfValue *p) { return (int64_t)(intptr_t)p >> 1; }
static MlfValue *small(int64_t n) { return (MlfValue *)(uintptr_t)(((uint64_t)n << 1) | 1); }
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
    void *memory = oldgen_enabled ? old_alloc_obj(size) : gc_calloc(1u, size);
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
    void *memory = oldgen_enabled ? old_alloc_env(size) : gc_calloc(1u, size);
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
    void *memory = oldgen_enabled ? old_alloc_ptr_array(count) : gc_calloc(1u, bytes);
    if (!memory) fail("out of memory");
    return (MlfValue **)memory;
}

void *mlf_completion_alloc(uint32_t ckind, size_t size) {
    gc_start();
    nursery_maybe_flush_for_old_alloc(size);
    void *memory = oldgen_enabled ? old_alloc_completion(ckind, size) : gc_calloc(1u, size);
    if (!memory) fail("out of memory");
    return memory;
}

/* Raw storage cannot contain language pointers. Always allocate pointer-free
 * SPAN_RAW (or BDWGC atomic) memory so short strings, byte arrays and index
 * tables are never scanned during mark phases. */
static void *allocate_raw_uninit(size_t size) {
    gc_start();
    nursery_maybe_flush_for_old_alloc(size);
    void *memory = oldgen_enabled ? old_alloc_raw(size) : gc_malloc_atomic(size);
    if (!memory) fail("out of memory");
    return memory;
}

/* ============================================================================
 * Bartlett Mostly-Copying Block-Structured Nursery with BDWGC Old-Gen
 * ============================================================================ */

#define MLF_NURSERY_GRANULE_SHIFT 4u
#define MLF_NURSERY_MAX_BLOCK_SIZE 4096u
#define MLF_NURSERY_MAX_WORDS ((MLF_NURSERY_MAX_BLOCK_SIZE >> MLF_NURSERY_GRANULE_SHIFT) / 64u)
_Static_assert(MLF_NURSERY_MAX_WORDS == 4u, "max start_bits words per logical block");

#define ENV_STANDALONE_TAG 0x454E5601u
#define ENV_EMBEDDED_TAG   0x454E5602u
#define FWD_TAG            0x46574400u

static inline size_t env_count(const MlfEnv *env) {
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
    FRESH_OLD_CONSTRUCTOR_1 = 3,
    FRESH_OLD_CONSTRUCTOR_2 = 4,
    FRESH_OLD_CONSTRUCTOR_WIDE = 5,
    FRESH_OLD_ARRAY_CELLS = 6,
    FRESH_OLD_VALUE = 7
};

enum {
    WORK_VALUE = 1,
    WORK_ENV = 2,
    WORK_COMPACT_ENV = 3
};

typedef struct NurseryBlock {
    char *start;
    char *bump;
    uint16_t pin_streak;
    uint64_t start_bits[MLF_NURSERY_MAX_WORDS];
} NurseryBlock;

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

typedef struct WorkItem {
    void *obj;
    uint8_t kind;
} WorkItem;

typedef struct WorkVec {
    WorkItem *data;
    size_t count, cap;
} WorkVec;

typedef struct NurseryStats {
    uint64_t minor_gcs;
    uint64_t nursery_alloc_bytes;
    uint64_t promoted_bytes;
    uint64_t pinned_blocks_sum;
    uint64_t pinned_blocks_max;
    uint64_t total_blocks_sum;
    double minor_gc_ms;
    double major_gc_ms;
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
static uint8_t *nursery_block_state;
static size_t nursery_block_count;
static size_t nursery_block_size = 2048u;
static unsigned nursery_block_shift = 11u;
static size_t nursery_words_per_block = 2u;
static size_t nursery_max_obj = 1024u;
static size_t nursery_os_page_size = 4096u;
static size_t nursery_os_page_count;
static size_t nursery_blocks_per_page = 2u;
static uint8_t *nursery_page_protected;
static unsigned nursery_tenure_streak = 16u;
static size_t nursery_tenured_blocks;
static size_t nursery_tenured_cap;
static size_t nursery_old_gc_cap_bytes = 256u * 1024u * 1024u;
static size_t nursery_old_bytes_since_minor;
static size_t nursery_bypass_remaining;
static int nursery_in_gc;
static int nursery_initialized;
static int nursery_enabled;
static int nursery_verify;
static int nursery_stats_enabled;
static size_t nursery_active_idx = SIZE_MAX;
MLF_ALIGNAS(64) MlfNurseryFast mlf_nursery_fast;
static size_t nursery_next_free_scan;
static void *nursery_stack_bottom;
static GC_push_other_roots_proc prev_push_other_roots;

static RemSlotVec remset, remset_next;
static RemEnvVec remset_env, remset_env_next;
static RemTableVec remset_tables, remset_tables_next;
static FreshOldVec remset_fresh_old, remset_fresh_old_next;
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
    size_t heap = oldgen_enabled ? (size_t)old_stats.mapped_bytes : GC_get_heap_size();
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

/* True ONLY for transient BLOCK_PINNED targets (excludes permanent BLOCK_TENURED). */
static inline int is_pinned_nursery_ptr(const void *p) {
    return is_nursery_ptr(p) && nursery_block_state[nursery_block_index(p)] == BLOCK_PINNED;
}

static inline int is_movable_or_pinned_nursery_ptr(const void *p) {
    if (!is_nursery_ptr(p)) return 0;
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

static void nursery_ensure_block_writable(size_t block_idx) {
    if (nursery_verify < 2) return;
    size_t page_idx = block_idx / nursery_blocks_per_page;
    if (nursery_page_protected[page_idx]) {
        nursery_protect_os_page(page_idx, 1);
    }
}

static void nursery_try_protect_free_pages(void) {
    if (nursery_verify < 2) return;
    for (size_t p = 0; p < nursery_os_page_count; ++p) {
        if (nursery_page_protected[p]) continue;
        size_t first = p * nursery_blocks_per_page;
        int all_free = 1;
        for (size_t k = 0; k < nursery_blocks_per_page; ++k) {
            if (nursery_block_state[first + k] != BLOCK_FREE) {
                all_free = 0;
                break;
            }
        }
        if (all_free) nursery_protect_os_page(p, 0);
    }
}

static inline void nursery_note_stack_inline(void) { ++nursery_stats.stack_inline_hits; }
static inline void nursery_note_stack_overflow(void) { ++nursery_stats.stack_overflows; }

static void remset_push_vec(RemSlotVec *vec, void *owner, MlfValue **slot) {
    size_t scan = vec->count < 8 ? vec->count : 8;
    for (size_t i = 0; i < scan; ++i) {
        RemSlot *prev = &vec->data[vec->count - 1 - i];
        if (prev->owner == owner && prev->slot == slot) return;
    }
    if (vec->count == vec->cap) {
        size_t ncap = vec->cap ? vec->cap * 2 : 1024;
        RemSlot *ndata = (RemSlot *)raw_realloc(vec->data, ncap * sizeof(RemSlot));
        if (!ndata) fail("out of memory");
        vec->data = ndata;
        vec->cap = ncap;
    }
    vec->data[vec->count++] = (RemSlot){owner, slot};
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

static inline void mlf_wb_table(MlfObj *table, MlfValue *key, MlfValue *val) {
    if (MLF_UNLIKELY(nursery_enabled &&
                     (is_movable_or_pinned_nursery_ptr(key) ||
                      is_movable_or_pinned_nursery_ptr(val)))) {
        remset_tables_push_vec(&remset_tables, table);
        if (remset_tables.count > nursery_stats.tables_peak)
            nursery_stats.tables_peak = remset_tables.count;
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

static void work_push(void *obj, uint8_t kind) {
    if (evac_worklist.count == evac_worklist.cap) {
        size_t ncap = evac_worklist.cap ? evac_worklist.cap * 2 : 2048;
        WorkItem *ndata = (WorkItem *)raw_realloc(evac_worklist.data, ncap * sizeof(WorkItem));
        if (!ndata) fail("out of memory");
        evac_worklist.data = ndata;
        evac_worklist.cap = ncap;
    }
    evac_worklist.data[evac_worklist.count++] = (WorkItem){obj, kind};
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

/* Chained BDWGC root-push hook (P0-3, P0-8, Addendum B).
 * Runs ONLY during BDWGC Major GC (never during Minor GC, which holds GC_disable). */
static void GC_CALLBACK mlf_push_nursery_roots(void) {
    if (prev_push_other_roots) prev_push_other_roots();
    if (nursery_enabled) {
        if (nursery_active_idx != SIZE_MAX) {
            nursery_blocks[nursery_active_idx].bump = mlf_nursery_fast.cursor;
        }
        for (size_t i = 0; i < nursery_block_count; ++i) {
            NurseryBlock *b = &nursery_blocks[i];
            uint8_t st = nursery_block_state[i];
            if ((st == BLOCK_ACTIVE || st == BLOCK_PINNED ||
                 st == BLOCK_TENURED) && b->bump > b->start) {
                GC_push_all_eager(b->start, b->bump);
            }
        }
        if (remset.count) {
            GC_push_all_eager(remset.data, remset.data + remset.count);
        }
        if (remset_env.count) {
            GC_push_all_eager(remset_env.data, remset_env.data + remset_env.count);
        }
        if (remset_tables.count) {
            GC_push_all_eager(remset_tables.data, remset_tables.data + remset_tables.count);
        }
        if (remset_fresh_old.count) {
            GC_push_all_eager(remset_fresh_old.data, remset_fresh_old.data + remset_fresh_old.count);
        }
    }
    for (Stack *s = active_stacks; s; s = s->next) {
        if (s->count && s->items) {
            GC_push_all_eager(s->items, s->items + s->count);
        }
    }
}

static void nursery_print_stats(void) {
    uint64_t total_alloc = nursery_stats.nursery_alloc_bytes;
    if (nursery_active_idx != SIZE_MAX &&
        mlf_nursery_fast.cursor > nursery_blocks[nursery_active_idx].start) {
        total_alloc += (uint64_t)(mlf_nursery_fast.cursor - nursery_blocks[nursery_active_idx].start);
    }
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
        " bypass_bytes=%" PRIu64 "\n",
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
        oldgen_enabled ? (unsigned long)old_stats.major_gcs : (unsigned long)GC_get_gc_no(),
        nursery_stats.major_gc_ms,
        nursery_stats.remset_peak,
        nursery_stats.fresh_old_peak,
        nursery_stats.tables_peak,
        nursery_stats.stack_inline_hits,
        nursery_stats.stack_overflows,
        nursery_stats.nursery_pin_fallbacks,
        nursery_stats.nursery_bypass_events,
        nursery_stats.nursery_bypass_bytes);
}

static void nursery_init(void) {
    if (nursery_initialized) return;
    nursery_initialized = 1;

    if (!oldgen_enabled) {
        prev_push_other_roots = GC_get_push_other_roots();
        GC_set_push_other_roots(mlf_push_nursery_roots);
    }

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

    if (oldgen_enabled) {
        nursery_stack_bottom = (void *)old_stack_bottom;
    } else {
        struct GC_stack_base sb;
        sb.mem_base = NULL;
        if (GC_get_stack_base(&sb) == GC_SUCCESS && sb.mem_base) {
            nursery_stack_bottom = sb.mem_base;
        } else {
            GC_get_my_stackbottom(&sb);
            nursery_stack_bottom = sb.mem_base;
        }
    }
    if (!nursery_stack_bottom) {
        nursery_enabled = 0;
        mlf_nursery_base = 0;
        mlf_nursery_span = 0;
        mlf_nursery_fast = (MlfNurseryFast){0};
        return;
    }

    /* Logical Bartlett pin block size (decoupled from OS hardware page size):
     * 2 KB (default, max_obj=1024B), 1 KB (max_obj=512B), or 4 KB (max_obj=1024B). */
    size_t block_kb = 2u;
    const char *bkb_env = getenv("MLF_NURSERY_BLOCK_KB");
    if (bkb_env && bkb_env[0]) {
        long parsed = strtol(bkb_env, NULL, 10);
        if (parsed == 1 || parsed == 2 || parsed == 4) block_kb = (size_t)parsed;
    }
    nursery_block_size = block_kb * 1024u;
    nursery_block_shift = block_kb == 1u ? 10u : (block_kb == 2u ? 11u : 12u);
    nursery_words_per_block = (nursery_block_size >> MLF_NURSERY_GRANULE_SHIFT) / 64u;
    nursery_max_obj = block_kb == 1u ? 512u : 1024u;
    if (nursery_max_obj > nursery_block_size ||
        nursery_words_per_block == 0 || nursery_words_per_block > MLF_NURSERY_MAX_WORDS ||
        ((nursery_block_size >> MLF_NURSERY_GRANULE_SHIFT) % 64u) != 0) {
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
    if (nursery_os_page_size < nursery_block_size ||
        (nursery_os_page_size % nursery_block_size) != 0) {
        fail("unsupported OS page size for nursery");
    }
    nursery_blocks_per_page = nursery_os_page_size / nursery_block_size;

    const char *tenure_age_env = getenv("MLF_NURSERY_TENURE_AGE");
    if (tenure_age_env && tenure_age_env[0]) {
        long parsed = strtol(tenure_age_env, NULL, 10);
        if (parsed >= 1 && parsed <= 1000) nursery_tenure_streak = (unsigned)parsed;
    }
    size_t tenure_max_mb = 1u;
    const char *tenure_mb_env = getenv("MLF_NURSERY_TENURE_MAX_MB");
    if (tenure_mb_env && tenure_mb_env[0]) {
        long parsed = strtol(tenure_mb_env, NULL, 10);
        if (parsed >= 0 && parsed <= 32) tenure_max_mb = (size_t)parsed;
    }
    const char *old_cap_env = getenv("MLF_OLD_GC_CAP_MB");
    if (old_cap_env && old_cap_env[0]) {
        long parsed = strtol(old_cap_env, NULL, 10);
        if (parsed == 0) {
            nursery_old_gc_cap_bytes = 0u;
        } else if (parsed >= 16 && parsed <= 2048) {
            nursery_old_gc_cap_bytes = (size_t)parsed * 1024u * 1024u;
        }
    }

    size_t mb = 64u;
    const char *mb_env = getenv("MLF_NURSERY_MB");
    if (mb_env && mb_env[0]) {
        long parsed = strtol(mb_env, NULL, 10);
        if (parsed >= 1 && parsed <= 128) mb = (size_t)parsed;
    } else {
        /* Scale the default nursery proportionally (1/8 of the hard heap cap,
         * matching 64 MiB / 512 MiB) only when the caller enforces an explicit
         * maximum heap cap (GC_MAXIMUM_HEAP_SIZE or mlf_gc_set_max_heap_bytes).
         * A startup size hint (GC_INITIAL_HEAP_SIZE alone) must not collapse
         * the default 64 MiB nursery. */
        size_t max_heap_bytes = oldgen_enabled ? old_max_heap_bytes : old_pending_max_heap_bytes;
        if (!oldgen_enabled) {
            const char *max_env = getenv("GC_MAXIMUM_HEAP_SIZE");
            if (max_env && max_env[0]) {
                size_t parsed = old_parse_size_env(max_env);
                if (parsed > 0u && (max_heap_bytes == 0u || parsed < max_heap_bytes)) {
                    max_heap_bytes = parsed;
                }
            }
        }
        if (max_heap_bytes > 0u && max_heap_bytes < 512u * 1024u * 1024u) {
            size_t scaled_mb = max_heap_bytes / (8u * 1024u * 1024u);
            if (scaled_mb < 1u) scaled_mb = 1u;
            if (scaled_mb < mb) mb = scaled_mb;
        }
    }
    size_t span = mb * 1024u * 1024u;
    size_t alloc_size = span + nursery_os_page_size;
    void *raw_region = NULL;
#if defined(_WIN32)
    raw_region = VirtualAlloc(NULL, alloc_size, MEM_RESERVE | MEM_COMMIT, PAGE_READWRITE);
#else
    raw_region = mmap(NULL, alloc_size, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
    if (raw_region == MAP_FAILED) raw_region = NULL;
#endif
    if (!raw_region) fail("out of memory");

    uintptr_t aligned = ((uintptr_t)raw_region + (nursery_os_page_size - 1u)) &
                        ~(uintptr_t)(nursery_os_page_size - 1u);
    mlf_nursery_base = aligned;
    mlf_nursery_span = span;
    nursery_block_count = span >> nursery_block_shift;
    nursery_os_page_count = span / nursery_os_page_size;
    nursery_tenured_blocks = 0;
    nursery_tenured_cap = (tenure_max_mb * 1024u * 1024u) >> nursery_block_shift;
    if (nursery_tenured_cap > nursery_block_count / 4u)
        nursery_tenured_cap = nursery_block_count / 4u;

    nursery_blocks = (NurseryBlock *)raw_malloc(nursery_block_count * sizeof(NurseryBlock));
    nursery_block_state = (uint8_t *)raw_malloc(nursery_block_count);
    nursery_page_protected = (uint8_t *)raw_malloc(nursery_os_page_count);
    if (!nursery_blocks || !nursery_block_state || !nursery_page_protected) {
        raw_free(nursery_blocks);
        raw_free(nursery_block_state);
        raw_free(nursery_page_protected);
        nursery_blocks = NULL;
        nursery_block_state = NULL;
        nursery_page_protected = NULL;
#if defined(_WIN32)
        (void)VirtualFree(raw_region, 0, MEM_RELEASE);
#else
        (void)munmap(raw_region, alloc_size);
#endif
        fail("out of memory");
    }
    memset(nursery_blocks, 0, nursery_block_count * sizeof(NurseryBlock));
    memset(nursery_block_state, BLOCK_FREE, nursery_block_count);
    memset(nursery_page_protected, 0, nursery_os_page_count);
    for (size_t i = 0; i < nursery_block_count; ++i) {
        char *bstart = (char *)(aligned + (i << nursery_block_shift));
        nursery_blocks[i].start = bstart;
        nursery_blocks[i].bump = bstart;
        nursery_blocks[i].pin_streak = 0;
        if (nursery_verify >= 1) memset(bstart, 0xDE, nursery_block_size);
    }
    if (nursery_verify >= 2) nursery_try_protect_free_pages();
    nursery_active_idx = SIZE_MAX;
    mlf_nursery_fast = (MlfNurseryFast){0};
    nursery_next_free_scan = 0;
    nursery_bypass_remaining = 0;
    nursery_enabled = 1;
}

static inline void *nursery_promote_obj(size_t sz) {
    void *dst = oldgen_enabled ? old_promote_obj_uninit(sz) : gc_malloc(sz);
    if (!dst) fail("out of memory");
    if (MLF_UNLIKELY(nursery_verify >= 1 && ((uintptr_t)dst & 15u) != 0u)) {
        fprintf(stderr, "MLF_GC_VERIFY FAIL: nursery_promote_obj(%zu) returned unaligned %p\n", sz, dst);
        abort();
    }
    nursery_stats.promoted_bytes += sz;
    return dst;
}

static inline void *nursery_promote_env(size_t sz) {
    void *dst = oldgen_enabled ? old_promote_env_uninit(sz) : gc_malloc(sz);
    if (!dst) fail("out of memory");
    if (MLF_UNLIKELY(nursery_verify >= 1 && ((uintptr_t)dst & 15u) != 0u)) {
        fprintf(stderr, "MLF_GC_VERIFY FAIL: nursery_promote_env(%zu) returned unaligned %p\n", sz, dst);
        abort();
    }
    nursery_stats.promoted_bytes += sz;
    return dst;
}

static inline void *nursery_promote_raw(size_t sz) {
    void *dst = oldgen_enabled ? old_alloc_raw(sz) : gc_malloc_atomic(sz);
    if (!dst) fail("out of memory");
    nursery_stats.promoted_bytes += sz;
    return dst;
}

static inline void nursery_verify_env_not_embedded(const MlfEnv *env) {
    if (MLF_UNLIKELY(nursery_verify >= 1 && env &&
                     !is_immediate((const MlfValue *)env) &&
                     is_nursery_ptr(env) &&
                     ((uintptr_t)env & 15u) == 8u &&
                     (nursery_read_u64(env) >> 32) == ENV_EMBEDDED_TAG)) {
        const NurseryBlock *blk = &nursery_blocks[nursery_block_index(env)];
        size_t gran = (size_t)(((const char *)env - 8) - blk->start) >> MLF_NURSERY_GRANULE_SHIFT;
        if ((blk->start_bits[gran >> 6] & ((uint64_t)1u << (gran & 63u))) == 0u) {
            fprintf(stderr, "MLF_GC_VERIFY FAIL: escaped ENV_EMBEDDED_TAG %p\n", (const void *)env);
            abort();
        }
    }
}

/* Evacuate a compact THUNK/BUSY/CLOSURE with an embedded MlfEnv at +24.
 * Returns the untagged Old-Gen MlfObj * base; writes canonical forwarding
 * pointer to src+8 and untagged (dst+24) MlfEnv * to src+32. */
static MlfObj *evacuate_raw_compact(MlfObj *src, Tag tag) {
    size_t count = (size_t)(nursery_read_u64((const char *)src + 24) & 0xFFFFFFFFu);
    size_t sz = 24 + sizeof(MlfEnv) + count * sizeof(MlfValue *);
    MlfObj *dst = (MlfObj *)nursery_promote_obj(sz);
    memcpy(dst, src, sz);
    if (tag == THUNK || tag == CLOSURE) {
        dst->as.closure.env = (MlfEnv *)((char *)dst + 24);
    }
    MlfValue *canon_dst = (tag == CLOSURE) ? mlf_tag_whnf(dst) : mlf_tag_deferred(dst);
    nursery_write_u64(src, (uint64_t)FWD_TAG << 32);
    nursery_write_ptr((char *)src + 8, canon_dst);
    nursery_write_u64((char *)src + 24, (uint64_t)FWD_TAG << 32);
    nursery_write_ptr((char *)src + 32, (char *)dst + 24);
    work_push(dst, WORK_COMPACT_ENV);
    return dst;
}

static MlfValue *evacuate_value_ptr(MlfValue *p) {
    if (!p || is_immediate(p) || !is_nursery_ptr(p)) return p;
    size_t idx = nursery_block_index(p);
    uint8_t st = nursery_block_state[idx];
    if (st == BLOCK_PINNED || st == BLOCK_TENURED) return p;

    MlfObj *raw = mlf_untag(p);
    uint64_t w0 = nursery_read_u64(raw);
    uint32_t hi = (uint32_t)(w0 >> 32);

    if (hi == FWD_TAG) {
        return (MlfValue *)nursery_read_ptr((const char *)raw + 8);
    }
    if (MLF_UNLIKELY(hi != 0)) {
        fprintf(stderr, "Runtime: FATAL corrupt nursery value word0=0x%016" PRIx64 " at %p (raw %p)\n",
                w0, (void *)p, (void *)raw);
        abort();
    }

    Tag tag = (Tag)(uint32_t)w0;
    if (tag == INDIRECT) {
        MlfValue *cur = p;
        size_t hops = 0;
        while (cur && hops < 64) {
            if (is_immediate(cur) || is_whnf_fast(cur)) break;
            if (!is_nursery_ptr(cur)) break;
            size_t cidx = nursery_block_index(cur);
            uint8_t cst = nursery_block_state[cidx];
            if (cst == BLOCK_PINNED || cst == BLOCK_TENURED) break;
            MlfObj *craw = mlf_untag(cur);
            uint64_t cw0 = nursery_read_u64(craw);
            if ((cw0 >> 32) != 0 || (Tag)(uint32_t)cw0 != INDIRECT) break;
            MlfValue *next = craw->as.indirect;
            if (!next || next == cur) break;
            cur = next;
            ++hops;
        }
        if (cur != p && hops < 64) {
            MlfValue *target = evacuate_value_ptr(cur);
            nursery_write_u64(raw, (uint64_t)FWD_TAG << 32);
            nursery_write_ptr((char *)raw + 8, target);
            return target;
        }
    }

    if ((tag == THUNK || tag == BUSY || tag == CLOSURE) &&
        ((nursery_read_u64((const char *)raw + 24) >> 32) == ENV_EMBEDDED_TAG)) {
        MlfObj *dst = evacuate_raw_compact(raw, tag);
        return (tag == CLOSURE) ? mlf_tag_whnf(dst) : mlf_tag_deferred(dst);
    }

    if (tag == CONSTRUCTOR_WIDE) {
        size_t arity = (size_t)raw->as.constructor.arity;
        size_t sz = sizeof(WideConstructor) + (arity - 1) * sizeof(MlfValue *);
        MlfObj *dst = (MlfObj *)nursery_promote_obj(sz);
        memcpy(dst, raw, sz);
        MlfValue *canon = mlf_tag_whnf(dst);
        nursery_write_u64(raw, (uint64_t)FWD_TAG << 32);
        nursery_write_ptr((char *)raw + 8, canon);
        work_push(dst, WORK_VALUE);
        return canon;
    }

    if (tag == STRING) {
        if (raw->as.string.bytes == (char *)raw + sizeof(MlfObj)) {
            /* Nursery-only STRING_INLINE: split back on promotion into a traced
             * old-gen STRING header (so BDWGC traces lazy as.string.indices)
             * plus an independent pointer-free atomic byte buffer. */
            size_t len = raw->as.string.length;
            MlfObj *dst = (MlfObj *)nursery_promote_obj(sizeof(MlfObj));
            char *buf = (char *)nursery_promote_raw(len + 1u);
            memcpy(buf, raw->as.string.bytes, len + 1u);
            dst->tag = STRING;
            dst->as.string.length = len;
            dst->as.string.bytes = buf;
            dst->as.string.indices = raw->as.string.indices;
            MlfValue *canon = mlf_tag_whnf(dst);
            nursery_write_u64(raw, (uint64_t)FWD_TAG << 32);
            nursery_write_ptr((char *)raw + 8, canon);
            return canon;
        }
    }

    size_t sz = value_alloc_size(tag);
    MlfObj *dst = (MlfObj *)nursery_promote_obj(sz);
    memcpy(dst, raw, sz);
    MlfValue *canon = (tag >= CLOSURE) ? mlf_tag_whnf(dst) : mlf_tag_deferred(dst);
    nursery_write_u64(raw, (uint64_t)FWD_TAG << 32);
    nursery_write_ptr((char *)raw + 8, canon);
    work_push(dst, WORK_VALUE);
    return canon;
}

static MlfEnv *evacuate_env_ptr(MlfEnv *e) {
    if (!e || !is_nursery_ptr(e)) return e;
    size_t idx = nursery_block_index(e);
    uint8_t st = nursery_block_state[idx];
    if (st == BLOCK_PINNED || st == BLOCK_TENURED) return e;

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
        work_push(dst, WORK_ENV);
        return dst;
    }
    if (hi == ENV_EMBEDDED_TAG) {
        MlfObj *base = (MlfObj *)((char *)e - 24);
        uint64_t bw0 = nursery_read_u64(base);
        uint32_t bhi = (uint32_t)(bw0 >> 32);
        MlfObj *new_base;
        if (bhi == FWD_TAG) {
            new_base = mlf_untag((MlfValue *)nursery_read_ptr((const char *)base + 8));
        } else if (MLF_LIKELY(bhi == 0)) {
            Tag btag = (Tag)(uint32_t)bw0;
            if (MLF_UNLIKELY(btag != THUNK && btag != BUSY && btag != CLOSURE)) {
                fprintf(stderr, "Runtime: FATAL corrupt compact host tag %d at %p\n",
                        (int)btag, (void *)base);
                abort();
            }
            new_base = evacuate_raw_compact(base, btag);
        } else {
            fprintf(stderr, "Runtime: FATAL corrupt compact host word0=0x%016" PRIx64 " at %p\n",
                    bw0, (void *)base);
            abort();
        }
        return (MlfEnv *)((char *)new_base + 24);
    }
    fprintf(stderr, "Runtime: FATAL corrupt nursery env word0=0x%016" PRIx64 " at %p\n",
            w0, (void *)e);
    abort();
}

/* 16-slot FIFO Nursery child-pointer prefetch ring (MlfValue * channel):
 * hides L3/DRAM latency on the random w0 header load inside evacuate_value_ptr(). */
#define MLF_PF_RING_SIZE 16u
#define MLF_PF_RING_MASK (MLF_PF_RING_SIZE - 1u)

typedef struct PfSlot {
    void *owner;
    MlfValue **slot;
    MlfValue *target;
} PfSlot;

static PfSlot pf_ring[MLF_PF_RING_SIZE];
static size_t pf_head;
static size_t pf_tail;

static inline void pf_process_one(void) {
    PfSlot e = pf_ring[pf_tail & MLF_PF_RING_MASK];
    ++pf_tail;
    MlfValue *nv = evacuate_value_ptr(e.target);
    *e.slot = nv;
    if (e.owner && is_pinned_nursery_ptr(nv)) {
        remset_push_vec(&remset_next, e.owner, e.slot);
    }
}

static inline void pf_drain_all(void) {
    while (pf_tail != pf_head) {
        pf_process_one();
    }
}

static inline void trace_value_slot(void *owner, MlfValue **slot) {
    MlfValue *v = *slot;
    if (!is_nursery_ptr(v)) return;
    uint8_t st = nursery_block_state[nursery_block_index(v)];
    if (MLF_UNLIKELY(st == BLOCK_PINNED || st == BLOCK_TENURED)) {
        if (owner && st == BLOCK_PINNED) {
            remset_push_vec(&remset_next, owner, slot);
        }
        return;
    }
    MLF_PREFETCH_R(v);
    if (pf_head - pf_tail == MLF_PF_RING_SIZE) {
        pf_process_one();
    }
    pf_ring[pf_head & MLF_PF_RING_MASK] = (PfSlot){owner, slot, v};
    ++pf_head;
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

/* Used for non-self-embedded env slots of THUNK / CLOSURE / NATIVE_IO /
 * NATIVE_IO_VALUE / CLOSURE_MULTI. Valid contents are NULL, single-capture
 * MlfValue * (immediate / Bit-3 WHNF / deferred), or 16B-aligned
 * ENV_STANDALONE_TAG. Because ENV_EMBEDDED_TAG never escapes, (e & 15) == 8
 * is strictly a single-capture WHNF MlfValue *. */
static inline void trace_closure_env_or_value_slot(void *owner, MlfEnv **slot) {
    MlfEnv *e = *slot;
    if (!e || is_immediate((const MlfValue *)e)) return;
    if (((uintptr_t)e & 15u) == 8u) {
        trace_value_slot(owner, (MlfValue **)slot);
        return;
    }
    if (!is_nursery_ptr(e)) return;
    uint8_t st = nursery_block_state[nursery_block_index(e)];
    uint32_t hi = (uint32_t)(nursery_read_u64(e) >> 32);
    if (hi == ENV_STANDALONE_TAG) {
        if (st == BLOCK_PINNED || st == BLOCK_TENURED) {
            if (owner && st == BLOCK_PINNED) {
                remset_env_push_vec(&remset_env_next, owner, slot);
            }
            return;
        }
        trace_env_slot(owner, slot);
    } else if (hi == 0u) {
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
        fprintf(stderr, "Runtime: FATAL corrupt closure env word0 hi=0x%x at %p\n",
                hi, (void *)e);
        abort();
    }
}

static void trace_env(void *owner, MlfEnv *e) {
    size_t n = env_count(e);
    for (size_t i = 0; i < n; ++i) {
        trace_value_slot(owner, &e->slots[i]);
    }
}

/* Complete 42-Tag Evacuator Tracer (P0-5, P0-6, P0-8).
 * When in_pinned_nursery != 0, owner == NULL and obj has >= 32B zero-padded
 * Nursery storage so checking +24 for ENV_EMBEDDED_TAG (P0-5 singleTransfer)
 * is strictly in-bounds. When in_pinned_nursery == 0, owner == v (Old-Gen
 * base) and compact thunks/closures are handled via WORK_COMPACT_ENV. */
static void trace_value_common(void *owner, MlfObj *v, int in_pinned_nursery) {
    switch (v->tag) {
    case HOLE:
        break;
    case BUSY:
    case INDIRECT:
        trace_value_slot(owner, &v->as.indirect);
        if (in_pinned_nursery &&
            ((nursery_read_u64((const char *)v + 24) >> 32) == ENV_EMBEDDED_TAG)) {
            trace_env(owner, (MlfEnv *)((char *)v + 24));
        }
        break;
    case THUNK:
        if (in_pinned_nursery &&
            ((nursery_read_u64((const char *)v + 24) >> 32) == ENV_EMBEDDED_TAG)) {
            trace_env(owner, (MlfEnv *)((char *)v + 24));
        } else {
            trace_closure_env_or_value_slot(owner, &v->as.closure.env);
        }
        break;
    case CLOSURE:
    case NATIVE_IO:
    case NATIVE_IO_VALUE:
        if (in_pinned_nursery &&
            ((nursery_read_u64((const char *)v + 24) >> 32) == ENV_EMBEDDED_TAG)) {
            trace_env(owner, (MlfEnv *)((char *)v + 24));
        } else {
            trace_closure_env_or_value_slot(owner, &v->as.closure.env);
        }
        break;
    case CLOSURE_MULTI:
        trace_closure_env_or_value_slot(owner, &v->as.closure_multi.env);
        break;
    case APPLICATION:
    case CALL_STACK:
        trace_value_slot(owner, &v->as.application.function);
        trace_value_slot(owner, &v->as.application.argument);
        break;
    case PRIMITIVE:
    case ASYNC_ACTION:
        trace_env_slot(owner, &v->as.primitive.arguments);
        break;
    case ACTION:
    case ST_ACTION:
        trace_value_slot(owner, &v->as.action.first);
        trace_value_slot(owner, &v->as.action.second);
        break;
    case CONSTRUCTOR:
        trace_env_slot(owner, &v->as.constructor.fields);
        break;
    case CONSTRUCTOR_1:
        trace_value_slot(owner, &v->as.packed.fields[0]);
        break;
    case CONSTRUCTOR_2:
        trace_value_slot(owner, &v->as.packed.fields[0]);
        trace_value_slot(owner, &v->as.packed.fields[1]);
        break;
    case CONSTRUCTOR_WIDE: {
        size_t arity = (size_t)v->as.constructor.arity;
        if (arity > 0) trace_value_slot(owner, &v->as.constructor.wide_first);
        MlfValue **rem = ((WideConstructor *)v)->remaining_fields;
        for (size_t i = 1; i < arity; ++i) trace_value_slot(owner, &rem[i - 1]);
        break;
    }
    case WRITE_INT_ACTION:
    case WRITE_DOUBLE_ACTION:
    case WRITE_BYTE_ACTION:
    case PUT_BYTES_ACTION:
    case WRITE_TABLE_ACTION:
    case CRC32_ACTION:
    case ST_WRITE_ACTION:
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

static MLF_NOINLINE MLF_NO_ASAN void nursery_pin_stack(void) {
    jmp_buf regs;
    memset(&regs, 0, sizeof regs);
    (void)setjmp(regs);
#if defined(__GNUC__) || defined(__clang__)
    __asm__ volatile("" : : "r"(&regs) : "memory");
#endif
    size_t rwords = sizeof(regs) / (sizeof(uintptr_t));
    for (size_t i = 0; i < rwords; ++i) {
        uintptr_t w = 0;
        memcpy(&w, (const char *)&regs + i * sizeof(uintptr_t), sizeof w);
        if (is_nursery_ptr((const void *)w)) {
            size_t idx = nursery_block_index((const void *)w);
            if (nursery_block_state[idx] == BLOCK_ACTIVE) {
                nursery_block_state[idx] = BLOCK_PINNED;
            }
        }
    }
    uintptr_t sp = (uintptr_t)&regs;
    uintptr_t sb = (uintptr_t)nursery_stack_bottom;
    uintptr_t lo = sp < sb ? sp : sb;
    uintptr_t hi = sp < sb ? sb : sp;
    lo = (lo + 7u) & ~(uintptr_t)7u;
    hi = hi & ~(uintptr_t)7u;
    for (const uintptr_t *p = (const uintptr_t *)lo; p < (const uintptr_t *)hi; ++p) {
        uintptr_t w = 0;
        memcpy(&w, p, sizeof w);
        if (is_nursery_ptr((const void *)w)) {
            size_t idx = nursery_block_index((const void *)w);
            if (nursery_block_state[idx] == BLOCK_ACTIVE) {
                nursery_block_state[idx] = BLOCK_PINNED;
            }
        }
    }
}

static void verify_value_not_evacuated(const MlfValue *p, const char *where) {
    if (!p || is_immediate(p)) return;
    if (is_nursery_ptr(p)) {
        size_t idx = nursery_block_index(p);
        uint8_t st = nursery_block_state[idx];
        if (st != BLOCK_PINNED && st != BLOCK_TENURED) {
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
    } else if (oldgen_enabled ? old_is_live_obj_ptr(mlf_untag_const(p))
                              : (GC_base((void *)mlf_untag_const(p)) != NULL)) {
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
    if (st != BLOCK_PINNED && st != BLOCK_TENURED) {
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
            khash_t(mlf_tagged) *t = table->as.small_table;
            for (khiter_t it = kh_begin(t); it != kh_end(t); ++it) {
                if (kh_exist(t, it)) {
                    verify_value_not_evacuated(kh_key(t, it), "remset_tables.small.key");
                    verify_value_not_evacuated(kh_val(t, it), "remset_tables.small.val");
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
            if (v->tag == BUSY || v->tag == INDIRECT) verify_value_not_evacuated(v->as.indirect, "fresh_old.compact.ind");
            MlfEnv *e = (MlfEnv *)((char *)v + 24);
            for (size_t j = 0; j < f.count; ++j) verify_value_not_evacuated(e->slots[j], "fresh_old.compact.env");
            break;
        }
        case FRESH_OLD_CONSTRUCTOR_1:
            verify_value_not_evacuated(((MlfObj *)f.owner)->as.packed.fields[0], "fresh_old.c1");
            break;
        case FRESH_OLD_CONSTRUCTOR_2:
            verify_value_not_evacuated(((MlfObj *)f.owner)->as.packed.fields[0], "fresh_old.c2.0");
            verify_value_not_evacuated(((MlfObj *)f.owner)->as.packed.fields[1], "fresh_old.c2.1");
            break;
        case FRESH_OLD_CONSTRUCTOR_WIDE: {
            MlfObj *v = (MlfObj *)f.owner;
            if (f.count > 0) verify_value_not_evacuated(v->as.constructor.wide_first, "fresh_old.cw.0");
            MlfValue **rem = ((WideConstructor *)v)->remaining_fields;
            for (size_t j = 1; j < f.count; ++j) verify_value_not_evacuated(rem[j - 1], "fresh_old.cw.rem");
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
                if ((unsigned)v->tag > (unsigned)ST_WRITE_ACTION) {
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
    for (size_t b = 0; b < nursery_block_count; ++b) {
        uint8_t st = nursery_block_state[b];
        if (st != BLOCK_PINNED && st != BLOCK_TENURED) continue;
        NurseryBlock *blk = &nursery_blocks[b];
        for (size_t w = 0; w < nursery_words_per_block; ++w) {
            uint64_t bits = blk->start_bits[w];
            while (bits) {
                unsigned bit = mlf_ctz64(bits);
                bits &= bits - 1u;
                size_t granule = (w << 6) + bit;
                char *obj = blk->start + (granule << MLF_NURSERY_GRANULE_SHIFT);
                uint64_t w0 = nursery_read_u64(obj);
                if ((uint32_t)(w0 >> 32) == FWD_TAG) {
                    fprintf(stderr, "MLF_GC_VERIFY FAIL: pinned/tenured object %p was forwarded!\n", (void *)obj);
                    abort();
                }
            }
        }
    }
}

static inline void nursery_close_active_block(void) {
    if (nursery_active_idx != SIZE_MAX) {
        NurseryBlock *b = &nursery_blocks[nursery_active_idx];
        char *cur = mlf_nursery_fast.cursor;
        if (cur > b->start) {
            b->bump = cur;
            nursery_stats.nursery_alloc_bytes += (uint64_t)(cur - b->start);
        }
        nursery_active_idx = SIZE_MAX;
    }
    mlf_nursery_fast.cursor = NULL;
    mlf_nursery_fast.limit = NULL;
    mlf_nursery_fast.block_start = NULL;
    mlf_nursery_fast.start_bits = NULL;
}

static MLF_NOINLINE void nursery_minor_gc_impl(int suppress_major) {
    double t0 = nursery_stats_enabled ? nursery_now_ms() : 0.0;

    nursery_in_gc = 1;
    if (oldgen_enabled) old_in_nursery_gc = 1;
    else GC_disable();
    nursery_old_bytes_since_minor = 0;
    nursery_close_active_block();

    /* Transition transient PINNED blocks back to ACTIVE so stack scan re-evaluates pin status.
     * BLOCK_TENURED blocks are permanent and NEVER transitioned or moved. */
    size_t occupied_blocks = 0;
    for (size_t i = 0; i < nursery_block_count; ++i) {
        if (nursery_block_state[i] == BLOCK_PINNED) nursery_block_state[i] = BLOCK_ACTIVE;
        if (nursery_block_state[i] == BLOCK_ACTIVE) ++occupied_blocks;
    }

    /* Conservative C stack + register scan: pins hit ACTIVE blocks in place. */
    nursery_pin_stack();

    size_t pinned_blocks = 0;
    for (size_t i = 0; i < nursery_block_count; ++i) {
        uint8_t st = nursery_block_state[i];
        if (st == BLOCK_PINNED) {
            NurseryBlock *b = &nursery_blocks[i];
            if (b->pin_streak < 65535u) ++b->pin_streak;
            if (b->pin_streak >= nursery_tenure_streak &&
                nursery_tenured_blocks < nursery_tenured_cap) {
                nursery_block_state[i] = BLOCK_TENURED;
                ++nursery_tenured_blocks;
            } else {
                ++pinned_blocks;
            }
        } else if (st == BLOCK_ACTIVE) {
            nursery_block_state[i] = BLOCK_EVACUATED;
            nursery_blocks[i].pin_streak = 0;
        }
    }

    remset_next.count = 0;
    remset_env_next.count = 0;
    remset_tables_next.count = 0;
    remset_fresh_old_next.count = 0;
    evac_worklist.count = 0;
    pf_head = 0;
    pf_tail = 0;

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

    /* 4. Old -> Nursery remembered slots (retain ONLY transient BLOCK_PINNED targets) */
    for (size_t i = 0; i < remset.count; ++i) {
        RemSlot e = remset.data[i];
        trace_value_slot(e.owner, e.slot);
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
            khash_t(mlf_tagged) *t = table->as.small_table;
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

    /* 6. Fresh Old-Gen containers & batch-filled arrays (P0-7 + Addendum A) */
    for (size_t i = 0; i < remset_fresh_old.count; ++i) {
        FreshOld f = remset_fresh_old.data[i];
        int still_pinned = 0;
        switch (f.kind) {
        case FRESH_OLD_ENV: {
            MlfEnv *e = (MlfEnv *)f.owner;
            for (size_t j = 0; j < f.count; ++j) {
                MlfValue *v = e->slots[j];
                if (is_nursery_ptr(v)) {
                    MlfValue *nv = evacuate_value_ptr(v);
                    e->slots[j] = nv;
                    if (is_pinned_nursery_ptr(nv)) still_pinned = 1;
                }
            }
            break;
        }
        case FRESH_OLD_COMPACT_ENV: {
            MlfObj *v = (MlfObj *)f.owner;
            if ((v->tag == BUSY || v->tag == INDIRECT) && is_nursery_ptr(v->as.indirect)) {
                MlfValue *nv = evacuate_value_ptr(v->as.indirect);
                v->as.indirect = nv;
                if (is_pinned_nursery_ptr(nv)) still_pinned = 1;
            }
            MlfEnv *e = (MlfEnv *)((char *)v + 24);
            for (size_t j = 0; j < f.count; ++j) {
                MlfValue *s = e->slots[j];
                if (is_nursery_ptr(s)) {
                    MlfValue *ns = evacuate_value_ptr(s);
                    e->slots[j] = ns;
                    if (is_pinned_nursery_ptr(ns)) still_pinned = 1;
                }
            }
            break;
        }
        case FRESH_OLD_CONSTRUCTOR_1: {
            MlfObj *v = (MlfObj *)f.owner;
            if (is_nursery_ptr(v->as.packed.fields[0])) {
                MlfValue *nv = evacuate_value_ptr(v->as.packed.fields[0]);
                v->as.packed.fields[0] = nv;
                if (is_pinned_nursery_ptr(nv)) still_pinned = 1;
            }
            break;
        }
        case FRESH_OLD_CONSTRUCTOR_2: {
            MlfObj *v = (MlfObj *)f.owner;
            for (size_t j = 0; j < 2; ++j) {
                if (is_nursery_ptr(v->as.packed.fields[j])) {
                    MlfValue *nv = evacuate_value_ptr(v->as.packed.fields[j]);
                    v->as.packed.fields[j] = nv;
                    if (is_pinned_nursery_ptr(nv)) still_pinned = 1;
                }
            }
            break;
        }
        case FRESH_OLD_CONSTRUCTOR_WIDE: {
            MlfObj *v = (MlfObj *)f.owner;
            if (f.count > 0 && is_nursery_ptr(v->as.constructor.wide_first)) {
                MlfValue *nv = evacuate_value_ptr(v->as.constructor.wide_first);
                v->as.constructor.wide_first = nv;
                if (is_pinned_nursery_ptr(nv)) still_pinned = 1;
            }
            MlfValue **rem = ((WideConstructor *)v)->remaining_fields;
            for (size_t j = 1; j < f.count; ++j) {
                if (is_nursery_ptr(rem[j - 1])) {
                    MlfValue *nv = evacuate_value_ptr(rem[j - 1]);
                    rem[j - 1] = nv;
                    if (is_pinned_nursery_ptr(nv)) still_pinned = 1;
                }
            }
            break;
        }
        case FRESH_OLD_ARRAY_CELLS: {
            MlfValue **cells = (MlfValue **)f.owner;
            for (size_t j = 0; j < f.count; ++j) {
                MlfValue *v = cells[j];
                if (is_nursery_ptr(v)) {
                    MlfValue *nv = evacuate_value_ptr(v);
                    cells[j] = nv;
                    if (is_pinned_nursery_ptr(nv)) still_pinned = 1;
                }
            }
            break;
        }
        case FRESH_OLD_VALUE: {
            trace_value_common(f.owner, (MlfObj *)f.owner, 0);
            break;
        }
        }
        if (still_pinned) fresh_old_push_vec(&remset_fresh_old_next, f.owner, f.kind, f.count);
    }

    /* 7. Pinned & Tenured Nursery blocks: exact object walk via start_bits */
    for (size_t b = 0; b < nursery_block_count; ++b) {
        uint8_t st = nursery_block_state[b];
        if (st != BLOCK_PINNED && st != BLOCK_TENURED) continue;
        NurseryBlock *blk = &nursery_blocks[b];
        for (size_t w = 0; w < nursery_words_per_block; ++w) {
            uint64_t bits = blk->start_bits[w];
            while (bits) {
                unsigned bit = mlf_ctz64(bits);
                bits &= bits - 1u;
                size_t granule = (w << 6) + bit;
                char *obj = blk->start + (granule << MLF_NURSERY_GRANULE_SHIFT);
                uint64_t w0 = nursery_read_u64(obj);
                uint32_t hi = (uint32_t)(w0 >> 32);
                if (hi == ENV_STANDALONE_TAG) {
                    trace_env(NULL, (MlfEnv *)obj);
                } else if (hi == 0) {
                    trace_value_common(NULL, (MlfObj *)obj, 1);
                }
            }
        }
    }

    /* 8. Iterative Cheney/worklist evacuation + 16-slot Nursery prefetch ring drain */
    size_t work_i = 0;
    while (work_i < evac_worklist.count || pf_tail != pf_head) {
        while (work_i < evac_worklist.count) {
            WorkItem item = evac_worklist.data[work_i++];
            if (item.kind == WORK_ENV) {
                trace_env(item.obj, (MlfEnv *)item.obj);
            } else if (item.kind == WORK_COMPACT_ENV) {
                MlfObj *v = (MlfObj *)item.obj;
                if (v->tag == BUSY || v->tag == INDIRECT) trace_value_slot(v, &v->as.indirect);
                trace_env(v, (MlfEnv *)((char *)v + 24));
            } else {
                trace_value_common(item.obj, (MlfObj *)item.obj, 0);
            }
        }
        pf_drain_all();
    }
    /* Clear static .bss prefetch ring so BDWGC does not conservatively retain
     * stale promoted Old-Gen owners after minor GC completes. */
    memset(pf_ring, 0, sizeof(pf_ring));

    /* 9. Swap double-buffered remembered sets */
    { RemSlotVec tmp = remset; remset = remset_next; remset_next = tmp; remset_next.count = 0; }
    { RemEnvVec tmp = remset_env; remset_env = remset_env_next; remset_env_next = tmp; remset_env_next.count = 0; }
    { RemTableVec tmp = remset_tables; remset_tables = remset_tables_next; remset_tables_next = tmp; remset_tables_next.count = 0; }
    { FreshOldVec tmp = remset_fresh_old; remset_fresh_old = remset_fresh_old_next; remset_fresh_old_next = tmp; remset_fresh_old_next.count = 0; }

    /* 10. Reclaim all non-pinned EVACUATED blocks (+ 0xDE logical poison + OS-page PROT_NONE) */
    size_t free_blocks = 0;
    for (size_t i = 0; i < nursery_block_count; ++i) {
        if (nursery_block_state[i] == BLOCK_EVACUATED) {
            NurseryBlock *b = &nursery_blocks[i];
            b->bump = b->start;
            nursery_block_state[i] = BLOCK_FREE;
            b->pin_streak = 0;
            memset(b->start_bits, 0, sizeof(b->start_bits));
            if (nursery_verify >= 1) memset(b->start, 0xDE, nursery_block_size);
        }
        if (nursery_block_state[i] == BLOCK_FREE) ++free_blocks;
    }
    if (nursery_verify >= 2) nursery_try_protect_free_pages();
    nursery_next_free_scan = 0;

    /* If a deep non-tail C call stack pins >75% of nursery blocks (including
     * 100% saturation where free_blocks == 0), amortize the O(pinned_blocks)
     * minor GC scan by temporarily routing allocations to Old-Gen for
     * clamp(mlf_nursery_span / 4, 256 KiB, 16 MiB) bytes before retrying. */
    if (free_blocks < nursery_block_count / 4u) {
        size_t bypass = mlf_nursery_span / 4u;
        if (bypass < 256u * 1024u) bypass = 256u * 1024u;
        if (bypass > 16u * 1024u * 1024u) bypass = 16u * 1024u * 1024u;
        nursery_bypass_remaining = bypass;
        ++nursery_stats.nursery_bypass_events;
    } else {
        nursery_bypass_remaining = 0;
    }

    if (nursery_verify >= 1) nursery_verify_invariants(0);

    ++nursery_stats.minor_gcs;
    nursery_stats.pinned_blocks_sum += pinned_blocks;
    if (pinned_blocks > nursery_stats.pinned_blocks_max)
        nursery_stats.pinned_blocks_max = pinned_blocks;
    nursery_stats.total_blocks_sum += occupied_blocks ? occupied_blocks : nursery_block_count;
    if (nursery_stats_enabled) nursery_stats.minor_gc_ms += nursery_now_ms() - t0;

    nursery_in_gc = 0;
    if (oldgen_enabled) old_in_nursery_gc = 0;
    else GC_enable();

    if (suppress_major) return;

    if (oldgen_enabled) {
        if (old_major_gc_pending || old_bytes_since_gc >= old_next_gc_bytes) {
            double m0 = nursery_stats_enabled ? nursery_now_ms() : 0.0;
            old_collect_internal();
            if (nursery_stats_enabled) {
                nursery_stats.major_gc_ms += nursery_now_ms() - m0;
            }
        }
        return;
    }

    /* Trigger BDWGC old-gen collection at a capped watermark
     * min(heap / 3, MLF_OLD_GC_CAP_MB) (default 256 MiB) so large promoted
     * heaps do not overshoot peak RSS even when GC_FREE_SPACE_DIVISOR=1 makes
     * GC_collect_a_little() defer until bytes_since_gc >= heap, while cold
     * startup heaps (heap <= cap) avoid spurious early Major GCs. Setting
     * MLF_OLD_GC_CAP_MB=0 restores uncapped heap / 2 -> heap. */
    {
        size_t heap = GC_get_heap_size();
        size_t cap = nursery_old_gc_cap_bytes ? (heap / 3u) : (heap / 2u);
        if (nursery_old_gc_cap_bytes && cap > nursery_old_gc_cap_bytes) {
            cap = nursery_old_gc_cap_bytes;
        }
        if (GC_get_bytes_since_gc() >= cap) {
            unsigned long gc_before = (unsigned long)GC_get_gc_no();
            double m0 = nursery_stats_enabled ? nursery_now_ms() : 0.0;
            (void)GC_collect_a_little();
            size_t hard_cap = (nursery_old_gc_cap_bytes && nursery_old_gc_cap_bytes < heap)
                ? nursery_old_gc_cap_bytes : heap;
            if ((unsigned long)GC_get_gc_no() == gc_before &&
                GC_get_bytes_since_gc() >= hard_cap) {
                GC_gcollect();
            }
            if (nursery_stats_enabled && (unsigned long)GC_get_gc_no() != gc_before) {
                nursery_stats.major_gc_ms += nursery_now_ms() - m0;
            }
        }
    }
}

static MLF_NOINLINE void nursery_minor_gc(void) {
    nursery_minor_gc_impl(0);
}

/* ============================================================================
 * W4-3A Precise Old-Gen Hooks (42-Tag Tracer, P0-1 Weak-Prune, P1-1 Finalizers)
 * ============================================================================ */

static inline void old_mark_val(const MlfValue *v) {
    if (MLF_UNLIKELY(!v || is_immediate(v))) return;
    old_mark_obj_ptr(mlf_untag_const(v));
}

static void old_trace_env_hook(void *env_ptr) {
    MlfEnv *e = (MlfEnv *)env_ptr;
    size_t n = env_count(e);
    for (size_t i = 0; i < n; ++i) {
        old_mark_val(e->slots[i]);
    }
}

static void old_trace_obj_hook(void *obj_ptr, size_t slot_or_payload_bytes, int is_large) {
    (void)is_large;
    MlfObj *v = (MlfObj *)obj_ptr;
    switch (v->tag) {
    case HOLE:
    case INTEGER:
    case MLF_BOOLEAN:
    case DOUBLE:
    case BIG_INTEGER:
        /* P0-4 exact 5-tag leaf whitelist */
        break;
    case BUSY:
    case INDIRECT:
        old_mark_val(v->as.indirect);
        if (slot_or_payload_bytes >= 48u &&
            (nursery_read_u64((const char *)v + 24) >> 32) == ENV_EMBEDDED_TAG) {
            old_trace_env_hook((char *)v + 24);
        }
        break;
    case THUNK:
    case CLOSURE:
    case NATIVE_IO:
    case NATIVE_IO_VALUE:
        if (slot_or_payload_bytes >= 48u &&
            (nursery_read_u64((const char *)v + 24) >> 32) == ENV_EMBEDDED_TAG) {
            old_trace_env_hook((char *)v + 24);
        } else {
            old_mark_env_or_obj_ptr(v->as.closure.env);
        }
        break;
    case CLOSURE_MULTI:
        old_mark_env_or_obj_ptr(v->as.closure_multi.env);
        break;
    case APPLICATION:
    case CALL_STACK:
        old_mark_val(v->as.application.function);
        old_mark_val(v->as.application.argument);
        break;
    case STRING:
        old_mark_raw_leaf(v->as.string.bytes);
        if (v->as.string.indices && v->as.string.indices != &mlf_ascii_string_indices) {
            old_mark_raw_leaf(v->as.string.indices);
        }
        break;
    case CONSTRUCTOR:
        old_mark_env_ptr(v->as.constructor.fields);
        break;
    case PRIMITIVE:
    case ASYNC_ACTION:
        old_mark_env_ptr(v->as.primitive.arguments);
        break;
    case ACTION:
    case ST_ACTION:
        old_mark_val(v->as.action.first);
        old_mark_val(v->as.action.second);
        break;
    case CONSTRUCTOR_1:
        old_mark_val(v->as.packed.fields[0]);
        break;
    case CONSTRUCTOR_2:
        old_mark_val(v->as.packed.fields[0]);
        old_mark_val(v->as.packed.fields[1]);
        break;
    case CONSTRUCTOR_WIDE: {
        size_t arity = (size_t)v->as.constructor.arity;
        if (arity > 0u) old_mark_val(v->as.constructor.wide_first);
        MlfValue **rem = ((WideConstructor *)v)->remaining_fields;
        for (size_t i = 1u; i < arity; ++i) old_mark_val(rem[i - 1u]);
        break;
    }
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
    case ST_WRITE_ACTION:
        old_mark_val(v->as.array_write.array);
        old_mark_val(v->as.array_write.index);
        old_mark_val(v->as.array_write.entry);
        break;
    case INT_TABLE: {
        khash_t(mlf_int) *t = v->as.int_table;
        if (t) {
            for (khiter_t it = kh_begin(t); it != kh_end(t); ++it) {
                if (kh_exist(t, it)) {
                    old_mark_val(kh_key(t, it));
                    old_mark_val(kh_val(t, it));
                }
            }
        }
        break;
    }
    case SMALL_INT_TABLE: {
        khash_t(mlf_tagged) *t = v->as.small_table;
        if (t) {
            for (khiter_t it = kh_begin(t); it != kh_end(t); ++it) {
                if (kh_exist(t, it)) {
                    old_mark_val(kh_key(t, it));
                    old_mark_val(kh_val(t, it));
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
        old_mark_val(v->as.indirect);
        break;
    default:
        fprintf(stderr, "Runtime: FATAL unknown tag %d in old_trace_obj_hook at %p\n",
                (int)v->tag, (void *)v);
        abort();
    }
}

static void old_trace_completion_hook(void *ptr, uint32_t ckind) {
    if (ckind == MLF_CKIND_SCOPE) {
        MlfCompletionScope *s = (MlfCompletionScope *)ptr;
        old_mark_completion_ptr(s->all_cells);
        old_mark_completion_ptr(s->all_callbacks);
        old_mark_completion_ptr(s->ready_head);
        old_mark_completion_ptr(s->ready_tail);
        old_mark_completion_ptr(s->timer_head);
        old_mark_completion_ptr(s->timer_tail);
    } else if (ckind == MLF_CKIND_CELL) {
        MlfCompletion *c = (MlfCompletion *)ptr;
        old_mark_completion_ptr(c->owner);
        old_mark_completion_ptr(c->next);
        old_mark_val(c->result);
        old_mark_completion_ptr(c->waiting_head);
        old_mark_completion_ptr(c->waiting_tail);
    } else if (ckind == MLF_CKIND_RESUME) {
        MlfCompletionResume *r = (MlfCompletionResume *)ptr;
        old_mark_completion_ptr(r->owner);
        old_mark_completion_ptr(r->cell);
        old_mark_val(r->continuation);
        old_mark_val(r->result);
        old_mark_completion_ptr(r->all_prev);
        old_mark_completion_ptr(r->all_next);
        old_mark_completion_ptr(r->wait_prev);
        old_mark_completion_ptr(r->wait_next);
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
        for (size_t i = 0; i < s->count; ++i) old_mark_val(s->items[i]);
    }
    /* 3. Explicit native root frames */
    for (MlfRoots *r = native_roots; r; r = r->previous) {
        for (uint64_t i = 0; i < r->count; ++i) old_mark_val(r->values[i]);
    }
    /* 4. Live Nursery blocks (ACTIVE/PINNED/TENURED): exact walk via start_bits.
     * NOTE: Do NOT trace remset* here — P0-1 weak-prunes dead owners post-mark! */
    if (nursery_enabled) {
        if (nursery_active_idx != SIZE_MAX) {
            nursery_blocks[nursery_active_idx].bump = mlf_nursery_fast.cursor;
        }
        for (size_t b = 0; b < nursery_block_count; ++b) {
            uint8_t st = nursery_block_state[b];
            if (st != BLOCK_ACTIVE && st != BLOCK_PINNED && st != BLOCK_TENURED) continue;
            NurseryBlock *blk = &nursery_blocks[b];
            if (blk->bump <= blk->start) continue;
            for (size_t w = 0; w < nursery_words_per_block; ++w) {
                uint64_t bits = blk->start_bits[w];
                while (bits) {
                    unsigned bit = mlf_ctz64(bits);
                    bits &= bits - 1u;
                    size_t granule = (w << 6) + bit;
                    char *obj = blk->start + (granule << MLF_NURSERY_GRANULE_SHIFT);
                    if (obj >= blk->bump) continue;
                    uint64_t w0 = nursery_read_u64(obj);
                    uint32_t hi = (uint32_t)(w0 >> 32);
                    if (hi == ENV_STANDALONE_TAG) {
                        old_trace_env_hook(obj);
                    } else if (hi == 0u) {
                        old_trace_obj_hook(obj, (size_t)(blk->bump - obj), 0);
                    }
                }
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
        if (v->as.small_table) {
            kh_destroy(mlf_tagged, v->as.small_table);
            v->as.small_table = NULL;
        }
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
    if (nursery_enabled && !nursery_in_gc && nursery_active_idx != SIZE_MAX) {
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
    if (oldgen_enabled) {
        old_collect();
    } else {
        if (nursery_enabled && !nursery_in_gc && nursery_active_idx != SIZE_MAX) {
            nursery_minor_gc_impl(1);
        }
        GC_gcollect();
    }
}

uint64_t mlf_gc_major_count(void) {
    gc_start();
    return oldgen_enabled ? old_stats.major_gcs : (uint64_t)GC_get_gc_no();
}

size_t mlf_gc_live_bytes(void) {
    gc_start();
    return oldgen_enabled ? (size_t)old_stats.live_bytes : GC_get_heap_size();
}

size_t mlf_gc_mapped_bytes(void) {
    gc_start();
    return oldgen_enabled ? (size_t)old_stats.mapped_bytes : GC_get_heap_size();
}

int mlf_gc_is_oldgen_active(void) {
    gc_start();
    return oldgen_enabled;
}

size_t mlf_gc_total_alloc_bytes(void) {
    gc_start();
    return oldgen_enabled ? (size_t)old_stats.total_alloc_bytes : GC_get_total_bytes();
}

size_t mlf_gc_configured_heap_bytes(void) {
    gc_start();
    if (!oldgen_enabled) return GC_get_heap_size();
    size_t effective = old_initial_heap_bytes;
    if (old_max_heap_bytes > 0u && effective > old_max_heap_bytes) {
        effective = old_max_heap_bytes;
    }
    return old_stats.mapped_bytes > effective ? (size_t)old_stats.mapped_bytes : effective;
}

size_t mlf_gc_free_space_divisor(void) {
    gc_start();
    return oldgen_enabled ? old_free_space_divisor : (size_t)GC_get_free_space_divisor();
}

void mlf_gc_set_max_heap_bytes(size_t bytes) {
    old_pending_max_heap_bytes = bytes;
    if (old_initialized) {
        old_set_max_heap_bytes(bytes);
    }
    if (!oldgen_enabled) {
        GC_set_max_heap_size(bytes);
    }
}

static int nursery_acquire_block(size_t aligned) {
    nursery_close_active_block();
    if (MLF_UNLIKELY(nursery_bypass_remaining > 0)) {
        nursery_bypass_remaining = (nursery_bypass_remaining > aligned)
            ? (nursery_bypass_remaining - aligned) : 0;
        nursery_stats.nursery_bypass_bytes += (uint64_t)aligned;
        return 0;
    }
    for (size_t pass = 0; pass < 2; ++pass) {
        for (size_t i = nursery_next_free_scan; i < nursery_block_count; ++i) {
            if (nursery_block_state[i] == BLOCK_FREE) {
                NurseryBlock *b = &nursery_blocks[i];
                nursery_ensure_block_writable(i);
                nursery_block_state[i] = BLOCK_ACTIVE;
                b->pin_streak = 0;
                b->bump = b->start;
                nursery_active_idx = i;
                mlf_nursery_fast.cursor = b->start;
                mlf_nursery_fast.limit = b->start + nursery_block_size;
                mlf_nursery_fast.block_start = b->start;
                mlf_nursery_fast.start_bits = b->start_bits;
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
        size_t bypass = mlf_nursery_span / 4u;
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
 * that trace_value_common could mistake for ENV_EMBEDDED_TAG under VERIFY=1/2). */
static inline void *nursery_alloc_uninit(size_t size) {
    if (MLF_UNLIKELY(!nursery_initialized)) gc_start();
    if (MLF_UNLIKELY(!nursery_enabled)) return NULL;
    size_t aligned = (size + 15u) & ~(size_t)15u;
    if (aligned < 16u) aligned = 16u;
    if (MLF_UNLIKELY(!mlf_nursery_fast.cursor ||
                     (size_t)(mlf_nursery_fast.limit - mlf_nursery_fast.cursor) < aligned)) {
        if (!nursery_acquire_block(aligned)) return NULL;
    }
    char *p = mlf_nursery_fast.cursor;
    mlf_nursery_fast.cursor = p + aligned;
    NurseryBlock *blk = &nursery_blocks[nursery_active_idx];
    blk->bump = mlf_nursery_fast.cursor;
    size_t granule = (size_t)(p - blk->start) >> MLF_NURSERY_GRANULE_SHIFT;
    blk->start_bits[granule >> 6] |= (uint64_t)1u << (granule & 63u);
    nursery_write_u64(p + aligned - 8u, 0u);
    return p;
}

static void *nursery_alloc(size_t size) {
    size_t aligned = (size + 15u) & ~(size_t)15u;
    if (aligned < 16u) aligned = 16u;
    void *p = nursery_alloc_uninit(size);
    if (p) memset(p, 0, aligned);
    return p;
}

#define MLF_STRING_INLINE_MAX 256u

static void *nursery_alloc_string_inline(size_t len) {
    if (MLF_UNLIKELY(!nursery_initialized)) gc_start();
    if (MLF_UNLIKELY(!nursery_enabled)) return NULL;
    size_t total = sizeof(MlfObj) + len + 1u;
    size_t aligned = (total + 15u) & ~(size_t)15u;
    if (MLF_UNLIKELY(aligned > nursery_max_obj)) return NULL;
    if (MLF_UNLIKELY(!mlf_nursery_fast.cursor ||
                     (size_t)(mlf_nursery_fast.limit - mlf_nursery_fast.cursor) < aligned)) {
        if (!nursery_acquire_block(aligned)) return NULL;
    }
    char *p = mlf_nursery_fast.cursor;
    mlf_nursery_fast.cursor = p + aligned;
    NurseryBlock *blk = &nursery_blocks[nursery_active_idx];
    blk->bump = mlf_nursery_fast.cursor;
    size_t granule = (size_t)(p - blk->start) >> MLF_NURSERY_GRANULE_SHIFT;
    blk->start_bits[granule >> 6] |= (uint64_t)1u << (granule & 63u);
    memset(p, 0, sizeof(MlfObj));
    size_t tail_off = sizeof(MlfObj) + len;
    memset(p + tail_off, 0, aligned - tail_off);
    return p;
}

/* Deterministic test hooks for C-level poison/pinning verification suites. */
void mlf_nursery_collect_for_test(void) {
    gc_start();
    if (nursery_enabled) nursery_minor_gc();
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
    *stack = (Stack){0};
}

static inline size_t value_alloc_size(Tag tag) {
    switch (tag) {
    case HOLE: case BUSY: case INDIRECT: case THUNK: case APPLICATION:
    case CLOSURE: case INTEGER: case BIG_INTEGER: case DOUBLE: case PRIMITIVE: case NATIVE_IO: case NATIVE_IO_VALUE:
    case CONSTRUCTOR_1: case INT_ARRAY: case DOUBLE_ARRAY: case BYTE_ARRAY:
    case INT_TABLE: case SMALL_INT_TABLE: case ST_ARRAY:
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

static MlfObj *value_uninit(Tag tag) {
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
    result->tag = tag;
    return result;
}

MLF_ALIGNAS(16) static MlfEnv static_empty_env = {0};

MlfEnv *mlf_env_new(uint64_t count) {
    if (!count) return &static_empty_env;
    if (MLF_UNLIKELY(!nursery_initialized)) gc_start();
    if (count > UINT32_MAX || count > (SIZE_MAX - sizeof(MlfEnv)) / sizeof(MlfValue *))
        fail("environment too large");
    size_t sz = sizeof(MlfEnv) + (size_t)count * sizeof(MlfValue *);
    MlfEnv *env = NULL;
    if (nursery_enabled && sz <= nursery_max_obj) {
        env = (MlfEnv *)nursery_alloc(sz);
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
    nursery_verify_env_not_embedded(env);
    MlfObj *result = value_uninit(tag);
    result->as.closure.code = code;
    result->as.closure.env = env;
    return (tag >= CLOSURE) ? mlf_tag_whnf(result) : mlf_tag_deferred(result);
}

/* The generated single-entry callback consumes and clears this private
 * environment before evaluating its body. Clearing is essential: after the
 * thunk is entered, its update root otherwise keeps every captured value
 * alive through this shared allocation, even after the union is cleared. */
static MlfObj *alloc_compact_code_value(Tag tag, MlfCode code, uint64_t count) {
    if (MLF_UNLIKELY(!nursery_initialized)) gc_start();
    if (count > UINT32_MAX || count > (SIZE_MAX - sizeof(MlfObj) - sizeof(MlfEnv)) / sizeof(MlfValue *))
        fail("environment too large");
    /* Captures follow the closure payload. The unused third union word
     * belongs to the environment count in compact allocations. The existing
     * displacement registration at byte 24 also covers this environment. */
    const size_t prefix = offsetof(MlfObj, as.closure) + sizeof(((MlfObj *)0)->as.closure);
    _Static_assert(offsetof(MlfObj, as.closure) + sizeof(((MlfObj *)0)->as.closure) == 24, "compact capture prefix ABI");
    _Static_assert(THUNK == 3 && CLOSURE == 5 && offsetof(MlfObj, as.closure.code) == 8 && offsetof(MlfObj, as.closure.env) == 16 && sizeof(MlfEnv) == 8, "compact inline closure/thunk ABI");
    size_t size = prefix + sizeof(MlfEnv) + (size_t)count * sizeof(MlfValue *);
    MlfObj *result = NULL;
    if (nursery_enabled && size <= nursery_max_obj) {
        result = (MlfObj *)nursery_alloc(size);
    }
    if (!result) {
        result = (MlfObj *)allocate_obj(size);
        if (nursery_enabled) nursery_register_fresh_old(result, FRESH_OLD_COMPACT_ENV, (size_t)count);
    }
    MlfEnv *env = (MlfEnv *)((unsigned char *)result + prefix);
    result->tag = tag;
    result->as.closure.code = code;
    result->as.closure.env = env;
    env->count = env_make_count(ENV_EMBEDDED_TAG, (size_t)count);
    return result;
}

MlfValue *mlf_thunk_new(MlfCode code, uint64_t count) {
    if (!code) fail("missing native code");
    if (!count) return code_value(THUNK, code, NULL);
    return mlf_tag_deferred(alloc_compact_code_value(THUNK, code, count));
}

MlfValue *mlf_closure_new(MlfCode code, uint64_t count) {
    if (!code) fail("missing native code");
    if (!count) return code_value(CLOSURE, code, NULL);
    return mlf_tag_whnf(alloc_compact_code_value(CLOSURE, code, count));
}

MlfValue *mlf_thunk(MlfCode code, MlfEnv *env) { return code_value(THUNK, code, env); }
MlfValue *mlf_closure(MlfCode code, MlfEnv *env) { return code_value(CLOSURE, code, env); }
static void validate_pap_desc(const MlfPapDesc *pap, const MlfEnv *env) {
    if (!pap || !pap->worker) fail("missing native generic PAP descriptor");
    uint64_t total = pap->header & 0xFFu;
    uint64_t strict_len = (pap->header >> 8u) & 0xFFu;
    if ((pap->header >> 16u) != 0u || total < 1u || total > MLF_PAP_MAX_ARGS || strict_len > MLF_PAP_MAX_ARGS)
        fail("invalid generic PAP descriptor");
    uint64_t order = pap->strict_order_packed;
    for (uint64_t i = 0u; i < strict_len; ++i) {
        uint64_t idx = (order >> (unsigned)(i * 4u)) & 0xFu;
        if (idx >= total) fail("invalid generic PAP strict order");
    }
    if (env) {
        if (is_immediate((const MlfValue *)env) || (((uintptr_t)env & 15u) == 8u))
            fail("invalid generic PAP environment");
        nursery_verify_env_not_embedded(env);
        if (env_count(env) >= total) fail("invalid generic PAP environment");
    }
}

MlfValue *mlf_closure_multi(MlfCode code, MlfEnv *env, const MlfMultiDesc *desc) {
    if (!desc) fail("missing native multi-argument code");
    if (!code) {
        validate_pap_desc((const MlfPapDesc *)desc, env);
        MlfObj *result = value_uninit(CLOSURE_MULTI);
        result->as.closure_multi.code = NULL;
        result->as.closure_multi.env = env;
        result->as.closure_multi.desc = desc;
        return mlf_tag_whnf(result);
    }
    nursery_verify_env_not_embedded(env);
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
    h->tag = INDIRECT;
    h->as.indirect = entry;
    mlf_wb_slot(h, &h->as.indirect, entry);
}

MlfValue *mlf_application(MlfValue *function, MlfValue *argument) {
    MlfObj *result = value_uninit(APPLICATION);
    result->as.application.function = function;
    result->as.application.argument = argument;
    return mlf_tag_deferred(result);
}

static MlfValue *fixed_integer(int64_t n) {
    if (n >= SMALL_MIN && n <= SMALL_MAX) return small(n);
    if (MLF_UNLIKELY(!nursery_initialized)) gc_start();
    MlfObj *result = oldgen_enabled
        ? (MlfObj *)allocate_obj(sizeof(*result))
        : (MlfObj *)allocate_raw_uninit(sizeof(*result));
    if (!oldgen_enabled) memset(result, 0, sizeof(*result));
    result->tag = INTEGER;
    result->as.fixed_integer = n;
    return mlf_tag_whnf(result);
}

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

static MlfValue *big_integer(const char *decimal) {
    char *end;
    errno = 0;
    int64_t n = strtoll(decimal, &end, 10);
    if (!errno && end != decimal && !*end && n >= SMALL_MIN && n <= SMALL_MAX) return small(n);
    MlfObj *result = value(BIG_INTEGER);
    mpz_init(result->as.integer);
    if (mpz_set_str(result->as.integer, decimal, 10)) fail("invalid integer literal");
    if (oldgen_enabled) old_register_finalizer(result);

    return mlf_tag_whnf(result);
}

MlfValue *mlf_boolean(int64_t boolean) {
    return (MlfValue *)(uintptr_t)(boolean ? 6 : 2);
}

MlfValue *mlf_double(double n) {
    if (MLF_UNLIKELY(!nursery_initialized)) gc_start();
    MlfObj *result = oldgen_enabled
        ? (MlfObj *)allocate_obj(sizeof(*result))
        : (MlfObj *)allocate_raw_uninit(sizeof(*result));
    if (!oldgen_enabled) memset(result, 0, sizeof(*result));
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

static MlfObj *alloc_string_storage(size_t length) {
    if (length >= 2u && length <= MLF_STRING_INLINE_MAX) {
        MlfObj *inline_str = (MlfObj *)nursery_alloc_string_inline(length);
        if (inline_str) {
            inline_str->tag = STRING;
            inline_str->as.string.length = length;
            inline_str->as.string.bytes = (char *)inline_str + sizeof(MlfObj);
            inline_str->as.string.indices = NULL;
            return inline_str;
        }
    }
    MlfObj *result = value(STRING);
    result->as.string.length = length;
    result->as.string.bytes = allocate_raw_uninit(length + 1u);
    result->as.string.indices = NULL;
    return result;
}

MlfValue *mlf_string(const char *bytes, uint64_t length) {
    if (length >= SIZE_MAX) fail("string too large");
    if (length == 0) return mlf_tag_whnf_const(&mlf_static_empty_string);
    if (length == 1) return mlf_tag_whnf_const(&mlf_static_byte_strings[(unsigned char)bytes[0]]);
    MlfObj *result = alloc_string_storage((size_t)length);
    memcpy(result->as.string.bytes, bytes, (size_t)length);
    result->as.string.bytes[length] = 0;
    return mlf_tag_whnf(result);
}

/* Slow-path constructor allocator for generated code: handles nursery refill,
 * oversized constructors (> 512 B), disabled-nursery builds, and audit hooks. */
_Static_assert(CONSTRUCTOR_1 == 12 && CONSTRUCTOR_2 == 13 && CONSTRUCTOR_WIDE == 28, "compact constructor tag ABI");
_Static_assert(offsetof(MlfObj, as.packed.identity) == 8 && offsetof(MlfObj, as.packed.fields) == 16, "compact packed constructor ABI");
void *mlf_constructor_allocate(int64_t identity, uint64_t count) {
    if (identity < 0 || count == 0 || count > INT64_MAX ||
        count > (SIZE_MAX - 24) / sizeof(void *))
        fail("invalid constructor descriptor");
    if (MLF_UNLIKELY(!nursery_initialized)) gc_start();
    size_t size = (count <= 2 ? 16 : 24) + count * sizeof(void *);
    void *result = NULL;
    if (nursery_enabled && size <= nursery_max_obj) {
        result = nursery_alloc(size);
    }
    if (!result) {
        result = allocate_obj(size);
        if (nursery_enabled) {
            if (count == 1) nursery_register_fresh_old(result, FRESH_OLD_CONSTRUCTOR_1, 1);
            else if (count == 2) nursery_register_fresh_old(result, FRESH_OLD_CONSTRUCTOR_2, 2);
            else nursery_register_fresh_old(result, FRESH_OLD_CONSTRUCTOR_WIDE, (size_t)count);
        }
    }
    CONSTRUCTED(identity);
    return result;
}

static MlfObj *alloc_constructor_new(int64_t identity, uint64_t count) {
    if (identity < 0 || count < 3 || count > INT64_MAX ||
        count > (SIZE_MAX - sizeof(MlfObj) - sizeof(MlfEnv)) / sizeof(MlfValue *))
        fail("invalid constructor descriptor");
    if (MLF_UNLIKELY(!nursery_initialized)) gc_start();
    size_t sz = sizeof(WideConstructor) + (count - 1) * sizeof(MlfValue *);
    WideConstructor *allocation = NULL;
    if (nursery_enabled && sz <= nursery_max_obj) {
        allocation = (WideConstructor *)nursery_alloc(sz);
    }
    if (!allocation) {
        allocation = (WideConstructor *)allocate_obj(sz);
        if (nursery_enabled)
            nursery_register_fresh_old(&allocation->value, FRESH_OLD_CONSTRUCTOR_WIDE, (size_t)count);
    }
    MlfObj *result = &allocation->value;
    result->tag = CONSTRUCTOR_WIDE;
    result->as.constructor.identity = identity;
    result->as.constructor.arity = (int64_t)count;

    CONSTRUCTED(identity);
    return result;
}

MlfValue *mlf_constructor(int64_t identity, int64_t arity) {
    if (identity < 0 || arity < 0) fail("invalid constructor descriptor");
    if (!arity && identity < (INT64_C(1) << 60)) {
        CONSTRUCTED(identity);
        return (MlfValue *)(uintptr_t)(((uint64_t)identity << 3) | 4);
    }
    MlfObj *result = value(CONSTRUCTOR);
    result->as.constructor.identity = identity;
    result->as.constructor.arity = arity;
    result->as.constructor.fields = mlf_env_new(0);
    return mlf_tag_whnf(result);
}

MlfValue *mlf_constructor1(int64_t identity, MlfValue *a) {
    MlfObj *result = value_uninit(CONSTRUCTOR_1);
    result->as.packed.identity = identity;
    result->as.packed.fields[0] = a;
    CONSTRUCTED(identity);
    return mlf_tag_whnf(result);
}

MlfValue *mlf_constructor2(int64_t identity, MlfValue *a, MlfValue *b) {
    MlfObj *result = value_uninit(CONSTRUCTOR_2);
    result->as.packed.identity = identity;
    result->as.packed.fields[0] = a;
    result->as.packed.fields[1] = b;
    CONSTRUCTED(identity);
    return mlf_tag_whnf(result);
}

MlfValue *mlf_constructor_fields(int64_t identity, MlfEnv *fields) {
    if (identity < 0 || !fields) fail("invalid constructor descriptor");
    size_t n = env_count(fields);
    if (n > INT64_MAX) fail("invalid constructor descriptor");
    if (!n) return mlf_constructor(identity, 0);
    if (n == 1) return mlf_constructor1(identity, fields->slots[0]);
    if (n == 2) return mlf_constructor2(identity, fields->slots[0], fields->slots[1]);
    MlfObj *result = alloc_constructor_new(identity, n);
    result->as.constructor.wide_first = fields->slots[0];
    memcpy(((WideConstructor *)result)->remaining_fields, fields->slots + 1,
           (n - 1) * sizeof(MlfValue *));
    return mlf_tag_whnf(result);
}

MlfValue *mlf_constructor_new(int64_t identity, uint64_t count) {
    return mlf_tag_whnf(alloc_constructor_new(identity, count));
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
        static_primitives[i].as.primitive.arguments = &static_empty_env;
    }
    static_primitives_initialized = 1;
}

static void gc_verify_static_alignment(void) {
    if (((uintptr_t)&static_empty_env & 15u) != 0u ||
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
        identity == GET_EXECUTABLE_PATH || identity == GET_CONTENTS)
        return action((Primitive)identity, NULL, NULL);
    if (MLF_UNLIKELY(!static_primitives_initialized)) init_static_primitives();
    return mlf_tag_whnf(&static_primitives[identity]);
}

static MlfValue *force(MlfValue *entry);
static MlfValue *expect_value(MlfValue *entry, Tag tag) {
    MlfValue *result = mlf_force(entry);
    if (is_immediate(result)) {
        if (((tag == INTEGER || tag == BIG_INTEGER) && small_integer(result)) ||
            (tag == MLF_BOOLEAN && boolean_value(result)) ||
            (tag == CONSTRUCTOR && nullary(result))) return result;
        fail("invalid value for runtime operation");
    }
    MlfObj *obj = mlf_untag(result);
    if (tag == CONSTRUCTOR && (obj->tag == CONSTRUCTOR_1 || obj->tag == CONSTRUCTOR_2 || obj->tag == CONSTRUCTOR_WIDE)) return result;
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
    if (result->tag == CONSTRUCTOR_1 || result->tag == CONSTRUCTOR_2) return result->as.packed.identity;
    if (result->tag == CONSTRUCTOR_WIDE) return result->as.constructor.identity;
    if ((uint64_t)result->as.constructor.arity != env_count(result->as.constructor.fields))
        fail("case scrutinized a partial constructor");
    return result->as.constructor.identity;
}

MlfValue *mlf_field(MlfValue *entry, uint64_t index) {
    MlfValue *val = expect_value(entry, CONSTRUCTOR);
    if (nullary(val)) fail("invalid environment read");
    MlfObj *result = mlf_untag(val);
    if (result->tag == CONSTRUCTOR_1 || result->tag == CONSTRUCTOR_2) {
        if (index >= (uint64_t)(result->tag == CONSTRUCTOR_1 ? 1 : 2)) fail("invalid environment read");
        return result->as.packed.fields[index];
    }
    if (result->tag == CONSTRUCTOR_WIDE) {
        if (index >= (uint64_t)result->as.constructor.arity || !wide_field(result,index))
            fail("invalid environment read");
        return wide_field(result,index);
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
    MlfEnv *result = mlf_env_new(n + 1);
    memcpy(result->slots, env->slots, n * sizeof(MlfValue *));
    result->slots[n] = entry;
    return result;
}

static MlfEnv *append_many(MlfEnv *env, MlfValue *const *args, size_t count) {
    size_t n = env ? env_count(env) : 0u;
    if (count > SIZE_MAX - n) fail("too many arguments");
    MlfEnv *result = mlf_env_new(n + count);
    if (n) memcpy(result->slots, env->slots, n * sizeof(MlfValue *));
    memcpy(result->slots + n, args, count * sizeof(MlfValue *));
    return result;
}

static MlfValue *build_wide_constructor(int64_t identity, uint64_t arity,
                                        MlfEnv *existing, MlfValue *const *args, size_t need) {
    MlfObj *result = alloc_constructor_new(identity, arity);
    MlfValue **tail = ((WideConstructor *)result)->remaining_fields;
    size_t have = env_count(existing);
    if (have > 0) {
        result->as.constructor.wide_first = existing->slots[0];
        if (have > 1)
            memcpy(tail, existing->slots + 1, (have - 1) * sizeof(MlfValue *));
        memcpy(tail + (have - 1), args, need * sizeof(MlfValue *));
    } else {
        result->as.constructor.wide_first = args[0];
        if (need > 1)
            memcpy(tail, args + 1, (need - 1) * sizeof(MlfValue *));
    }
    return mlf_tag_whnf(result);
}

static int64_t unbox_integer(MlfValue *entry) {
    return integer_payload(expect_value(entry, INTEGER));
}
static MlfValue *show_integer(MlfValue *entry) {
    int64_t n = unbox_integer(entry);
    char text[32];
    int length = snprintf(text, sizeof(text), "%" PRId64, n);
    return mlf_string(text, (uint64_t)length);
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
MlfValue *mlf_eq_int(MlfValue *a, MlfValue *b) { return integer_binary(EQ_INT,a,b); }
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
    if (small_integer(val)) {
        char text[32];
        int length = snprintf(text, sizeof(text), "%" PRId64, small_value(val));
        return mlf_string(text, (uint64_t)length);
    }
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
            if (!oldgen_enabled) gc_free(result);

            return small(n);
        }
    }
    if (oldgen_enabled) old_register_finalizer(result);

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
    if (oldgen_enabled) old_register_finalizer(result);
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
    while (count < length && bytes[count] < 0x80) ++count;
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
        if (oldgen_enabled && !in_nursery(text) && !old_is_live_obj_ptr(text)) {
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
    if (oldgen_enabled && !in_nursery(text) && !old_is_live_obj_ptr(text)) {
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
        GC_reachable_here(t);
        MlfObj *res_obj = mlf_untag(result);
        if (res_obj->as.string.indices != &ascii_string_indices) {
            res_obj->as.string.indices = &ascii_string_indices;
        }
        return result;
    }
    size_t first = string_byte_offset(indices,start);
    size_t last = string_byte_offset(indices,start+length);
    MlfValue *result = mlf_string(t->as.string.bytes + first,last-first);
    GC_reachable_here(t);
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

MlfValue *mlf_concat_string_list(MlfValue *pieces) {
    /* Retain base value pointers while forcing lazy fragments and while the
     * final allocation can collect. No source byte pointer is the sole root,
     * so this also works with arbitrary interior pointers disabled. */
    MlfValue *roots[4] = {pieces, NULL, NULL, NULL};
    MlfRoots frame;
    mlf_roots_enter(&frame, 4, roots);
    int64_t tag = mlf_tag(roots[0]);
    if (tag == SOURCE_NIL) {
        mlf_roots_leave(&frame);
        return mlf_string("", 0);
    }
    if (tag != SOURCE_CONS) fail("expected canonical string list");
    roots[1] = expect_value(mlf_field(roots[0], 0), STRING);
    roots[2] = mlf_field(roots[0], 1);
    if (mlf_tag(roots[2]) == SOURCE_NIL) {
        MlfValue *result = roots[1];
        mlf_roots_leave(&frame);
        return result;
    }

    /* Validate and force in source order before allocating the output. This
     * pass leaves every head and list cell memoized for the copy pass. The
     * extra byte is required by the runtime's zero-terminated String storage. */
    size_t length = 0;
    roots[2] = roots[0];
    while ((tag = mlf_tag(roots[2])) != SOURCE_NIL) {
        if (tag != SOURCE_CONS) fail("expected canonical string list");
        MlfObj *piece = expect(mlf_field(roots[2], 0), STRING);
        if (piece->as.string.length >= SIZE_MAX - length) fail("string too large");
        length += piece->as.string.length;
        roots[2] = mlf_field(roots[2], 1);
    }

    if (length == 0) {
        mlf_roots_leave(&frame);
        return mlf_tag_whnf_const(&mlf_static_empty_string);
    }
    if (length == 1) {
        unsigned char byte = 0;
        roots[2] = roots[0];
        while (mlf_tag(roots[2]) != SOURCE_NIL) {
            MlfObj *piece = expect(mlf_field(roots[2], 0), STRING);
            if (piece->as.string.length) {
                byte = (unsigned char)piece->as.string.bytes[0];
                break;
            }
            roots[2] = mlf_field(roots[2], 1);
        }
        mlf_roots_leave(&frame);
        return mlf_tag_whnf_const(&mlf_static_byte_strings[byte]);
    }

    roots[3] = mlf_tag_whnf(alloc_string_storage(length));
    size_t offset = 0;
    roots[2] = roots[0];
    while (mlf_tag(roots[2]) != SOURCE_NIL) {
        MlfObj *piece = expect(mlf_field(roots[2], 0), STRING);
        if (piece->as.string.length)
            memcpy(mlf_untag(roots[3])->as.string.bytes + offset, piece->as.string.bytes, piece->as.string.length);
        offset += piece->as.string.length;
        roots[2] = mlf_field(roots[2], 1);
    }
    mlf_untag(roots[3])->as.string.bytes[length] = 0;
    GC_reachable_here(roots[0]);
    MlfValue *result = roots[3];
    mlf_roots_leave(&frame);
    return result;
}

static size_t decimal_size(size_t number) {
    size_t digits = 1;
    while (number >= 10) { number /= 10; ++digits; }
    return digits;
}

MlfValue *mlf_pack_string_fields(MlfValue *fields) {
    /* Keep the source spine, current field and result rooted through forcing,
     * Unicode indexing and output allocation, including without interior roots.
     * Both passes visit fields in order; the first memoizes every lazy cell. */
    MlfValue *roots[4] = {fields, fields, NULL, NULL};
    MlfRoots frame;
    mlf_roots_enter(&frame, 4, roots);
    size_t length = 0, scalars = 0;
    int64_t tag;
    while ((tag = mlf_tag(roots[1])) != SOURCE_NIL) {
        if (tag != SOURCE_CONS) fail("expected canonical string list");
        roots[3] = expect_value(mlf_field(roots[1], 0), STRING);
        MlfObj *field_obj = mlf_untag(roots[3]);
        size_t count = string_length(field_obj);
        size_t extra = decimal_size(count) + 1;
        size_t bytes = field_obj->as.string.length;
        if (extra > INT64_MAX - scalars || count > INT64_MAX - scalars - extra ||
            extra > INT64_MAX - length || bytes > INT64_MAX - length - extra)
            fail("string too large");
        length += extra + bytes;
        scalars += extra + count;
        roots[1] = mlf_field(roots[1], 1);
    }
    if (length == 0) {
        mlf_roots_leave(&frame);
        return mlf_tag_whnf_const(&mlf_static_empty_string);
    }
    roots[2] = mlf_tag_whnf(alloc_string_storage(length));
    size_t offset = 0;
    roots[1] = roots[0];
    while (mlf_tag(roots[1]) != SOURCE_NIL) {
        roots[3] = expect_value(mlf_field(roots[1], 0), STRING);
        MlfObj *field_obj = mlf_untag(roots[3]);
        MlfObj *out_obj = mlf_untag(roots[2]);
        size_t count = string_length(field_obj), digits = decimal_size(count);
        char *target = out_obj->as.string.bytes + offset;
        target[digits] = ':';
        size_t position = digits;
        do { target[--position] = (char)('0' + count % 10); count /= 10; } while (count);
        offset += digits + 1;
        if (field_obj->as.string.length)
            memcpy(out_obj->as.string.bytes + offset, field_obj->as.string.bytes, field_obj->as.string.length);
        offset += field_obj->as.string.length;
        roots[1] = mlf_field(roots[1], 1);
    }
    mlf_untag(roots[2])->as.string.bytes[length] = 0;
    GC_reachable_here(roots[0]);
    MlfValue *result = roots[2];
    mlf_roots_leave(&frame);
    return result;
}

static MlfValue *text_chars_step(MlfEnv *env, MlfValue *ignored) {
    (void)ignored;
    MlfValue *text = mlf_env_get(env, 0);
    uint64_t index = bounded_integer(mlf_env_get(env, 1), INT64_MAX, "text index overflow");
    if (index == string_length(mlf_untag(text))) return mlf_constructor(SOURCE_NIL, 0);
    MlfEnv *next = mlf_env_new(2);
    mlf_env_set(next, 0, text);
    mlf_env_set(next, 1, small((int64_t)index + 1));
    return mlf_constructor2(SOURCE_CONS, string_code_at(text, small((int64_t)index)),
                            mlf_thunk(text_chars_step, next));
}
static MlfValue *text_to_chars(MlfValue *text) {
    MlfEnv *env = mlf_env_new(2);
    mlf_env_set(env, 0, expect_value(text, STRING));
    mlf_env_set(env, 1, small(0));
    return text_chars_step(env, NULL);
}
static MlfValue *text_from_chars(MlfValue *chars) {
    size_t size = 0, capacity = 64;
    char *bytes = allocate(capacity);
    while (mlf_tag(chars) != SOURCE_NIL) {
        if (mlf_tag(chars) != SOURCE_CONS) fail("expected canonical character list");
        MlfObj *piece = mlf_untag(string_from_code(mlf_field(chars, 0)));
        size_t n = piece->as.string.length;
        if (size > SIZE_MAX - n) fail("string too large");
        if (size + n > capacity) {
            if (capacity > SIZE_MAX / 2) fail("string too large");
            capacity *= 2;
            bytes = realloc(bytes, capacity);
            if (!bytes) fail("out of memory");
        }
        memcpy(bytes + size, piece->as.string.bytes, n);
        size += n;
        chars = mlf_field(chars, 1);
    }
    MlfValue *result = mlf_string(bytes, size);
    free(bytes);
    return result;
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
    return force(chars_append(text_to_chars(mlf_string(header, strlen(header))),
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

static MlfValue *compare_string(MlfValue *a, MlfValue *b) {
    MlfObj *oa = expect(a,STRING), *ob = expect(b,STRING);
    size_t left = oa->as.string.length, right = ob->as.string.length;
    int order = memcmp(oa->as.string.bytes,ob->as.string.bytes,left < right ? left : right);
    if (!order) order = (left > right) - (left < right);
    return small((order > 0) - (order < 0));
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

static MlfValue *st_action_inline(Primitive operation, size_t count,
                                  MlfValue *first, MlfValue *second) {
    if (MLF_UNLIKELY(!first || (count > 1u && !second)))
        fail("invalid environment write");
    MlfObj *result = value_uninit(ST_ACTION);
    nursery_write_u64((char *)result + offsetof(MlfObj, as.action.operation),
                      (uint64_t)(uint32_t)operation);
    result->as.action.first = first;
    result->as.action.second = (count > 1u) ? second : NULL;
    return mlf_tag_whnf(result);
}

static MlfValue *async_action(Primitive operation, size_t count,
                              MlfValue *a, MlfValue *b, MlfValue *c) {
    return tagged_action(ASYNC_ACTION, operation, count, a, b, c);
}

static MlfValue *run_st(MlfValue *root);

static MlfValue *primitive_result(Primitive p, MlfValue *a, MlfValue *b, MlfValue *c) {
    switch (p) {
    case ASYNC_SCOPE_CLOSE: case ASYNC_SUBSCRIPTION_STATUS: case ASYNC_CANCEL_SUBSCRIPTION:
    case ASYNC_STEP: return async_action(p,1,a,NULL,NULL);
    case ASYNC_SCOPE_NEW: case ASYNC_RESOLVE_COMPLETION: case ASYNC_SUBSCRIBE_COMPLETION:
    case ASYNC_ENQUEUE: case ASYNC_WAIT: return async_action(p,2,a,b,NULL);
    case ASYNC_NEW_COMPLETION: case ASYNC_READ_COMPLETION: case ASYNC_DELAY: return async_action(p,3,a,b,c);
    case ST_RETURN: case LENGTH_ST_ARRAY: case FREEZE_ST_ARRAY: return st_action_inline(p,1,a,NULL);
    case ST_BIND: case NEW_ST_ARRAY: case READ_ST_ARRAY: return st_action_inline(p,2,a,b);
    case WRITE_ST_ARRAY:
        if (MLF_UNLIKELY(!a || !b || !c)) fail("invalid environment write");
        return array_write_action(ST_WRITE_ACTION,a,b,c);
    /* Codegen.evaluate promises canonical WHNF for a saturated pure result.
     * The executor itself preserves the laziness of values passed to binds. */
    case RUN_ST: return force(run_st(a));
    case IO_ERROR: case CATCH_IO_ERROR: case IO_ERROR_WITH_STACK:
    case IO_RETURN: case IO_BIND: case ST_TO_IO: case PUT_STR: case PUT_STR_LN: case GET_LINE: case PRINT_INT:
    case NEW_INT_ARRAY: case READ_INT_ARRAY: case LENGTH_INT_ARRAY:
    case NEW_DOUBLE_ARRAY: case READ_DOUBLE_ARRAY: case LENGTH_DOUBLE_ARRAY:
    case NEW_BYTE_ARRAY: case READ_BYTE_ARRAY: case LENGTH_BYTE_ARRAY: case BYTE_ARRAY_FROM_STRING:
    case GET_BYTE_LINE: case NEW_INT_TABLE: case READ_INT_TABLE:
    case READ_BYTE_FILE_OR_ERROR: case WRITE_BYTE_FILE_OR_ERROR: case BYTE_ARRAY_DIGEST: case BYTE_ARRAY_EQUAL:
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
    case IO_ERROR_STRING: return force(expect(a, IO_ERROR_VALUE)->as.indirect);
    case SHOW_INT: return show_integer(a);
    case CONCAT_STRING: {
        MlfValue *va = expect_value(a, STRING), *vb = expect_value(b, STRING);
        MlfObj *oa = mlf_untag(va), *ob = mlf_untag(vb);
        size_t left = oa->as.string.length, right = ob->as.string.length;
        if (right >= SIZE_MAX - left) fail("string too large");
        if (!left) return vb;
        if (!right) return va;
        MlfObj *result = alloc_string_storage(left + right);
        memcpy(result->as.string.bytes, oa->as.string.bytes, left);
        memcpy(result->as.string.bytes + left, ob->as.string.bytes, right);
        result->as.string.bytes[left + right] = 0;
        GC_reachable_here(oa);
        GC_reachable_here(ob);
        return mlf_tag_whnf(result);
    }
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
    case SEQ: (void)force(a); return b;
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
    case EQ_STRING: {
        MlfObj *oa = expect(a, STRING), *ob = expect(b, STRING);
        return mlf_boolean(oa->as.string.length == ob->as.string.length &&
            !memcmp(oa->as.string.bytes, ob->as.string.bytes, oa->as.string.length));
    }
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
    2,2,2,2,2,1,1,1,1,1,2,2,2,2,2,2,2,1,1,1,2,2,2,1,1,1,3,1,1,2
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

static MlfValue *apply_pap_many(MlfObj *fn, MlfValue *const *args, size_t incoming, int force_result);

static MlfValue *apply_forced(MlfValue *function, MlfValue *argument) {
    if (is_immediate(function)) fail("application of a non-function");
    MlfObj *fn = mlf_untag(function);
    switch (fn->tag) {
    case CLOSURE: return fn->as.closure.code(fn->as.closure.env, argument);
    case CLOSURE_MULTI:
        if (!fn->as.closure_multi.code)
            return apply_pap_many(fn, &argument, 1u, 0);
        return fn->as.closure_multi.code(fn->as.closure_multi.env, argument);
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
    case CONSTRUCTOR_WIDE: fail("constructor overapplication");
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

static MlfValue *apply(MlfValue *function, MlfValue *argument) {
    return apply_forced(force(function), argument);
}

/* Follow tail applications/indirections iteratively and update every thunk
 * on the spine. BUSY catches recursive demand, including x = x cycles.
 */
static void memoize(MlfObj *old, MlfValue *entry) {
    old->tag = INDIRECT;
    /* The collector scans the whole union, so discard obsolete closure
     * environments and application arguments after memoizing the result. */
    memset(&old->as, 0, sizeof(old->as.closure));
    old->as.indirect = entry;
    mlf_wb_slot(old, &old->as.indirect, entry);
}

/* A BUSY cell cannot be entered again. Its two payload words are available
 * until memoization, so the cell can root the preceding update without a
 * separate allocation or retaining its obsolete argument or environment. */
static void link_update(MlfObj *cell, MlfObj *previous) {
    cell->tag = BUSY;
    cell->as.closure.env = NULL;
    MlfValue *prev_val = previous ? mlf_tag_deferred(previous) : NULL;
    cell->as.indirect = prev_val;
    mlf_wb_slot(cell, &cell->as.indirect, prev_val);
}

static MlfValue *force(MlfValue *entry) {
    MlfObj *updates = NULL;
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
            MlfEnv *env = old->as.closure.env;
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

MlfValue *mlf_force(MlfValue *entry) {
    MlfValue *ready = mlf_peek(entry);
    if (ready) return ready;
    return force(entry);
}

static inline MlfValue *force_fast(MlfValue *entry) {
    if (MLF_LIKELY(is_whnf_fast(entry))) return entry;
    if (entry) {
        MlfObj *obj = mlf_untag(entry);
        if (obj->tag == INDIRECT) {
            MlfValue *next = obj->as.indirect;
            if (MLF_LIKELY(is_whnf_fast(next))) return next;
        }
    }
    return force(entry);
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

static MlfValue *dispatch_pap_worker(void *worker, size_t total, MlfValue *const *a) {
    typedef MlfValue *(*W1)(MlfValue *);
    typedef MlfValue *(*W2)(MlfValue *, MlfValue *);
    typedef MlfValue *(*W3)(MlfValue *, MlfValue *, MlfValue *);
    typedef MlfValue *(*W4)(MlfValue *, MlfValue *, MlfValue *, MlfValue *);
    typedef MlfValue *(*W5)(MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *);
    typedef MlfValue *(*W6)(MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *);
    typedef MlfValue *(*W7)(MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *);
    typedef MlfValue *(*W8)(MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *);
    typedef MlfValue *(*W9)(MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *);
    typedef MlfValue *(*W10)(MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *);
    typedef MlfValue *(*W11)(MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *);
    typedef MlfValue *(*W12)(MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *);
    typedef MlfValue *(*W13)(MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *);
    typedef MlfValue *(*W14)(MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *);
    typedef MlfValue *(*W15)(MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *);
    typedef MlfValue *(*W16)(MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *, MlfValue *);
    union {
        void *raw;
        W1 w1; W2 w2; W3 w3; W4 w4; W5 w5; W6 w6; W7 w7; W8 w8;
        W9 w9; W10 w10; W11 w11; W12 w12; W13 w13; W14 w14; W15 w15; W16 w16;
    } fn;
    fn.raw = worker;
    switch (total) {
    case 1u:  return fn.w1(a[0]);
    case 2u:  return fn.w2(a[0], a[1]);
    case 3u:  return fn.w3(a[0], a[1], a[2]);
    case 4u:  return fn.w4(a[0], a[1], a[2], a[3]);
    case 5u:  return fn.w5(a[0], a[1], a[2], a[3], a[4]);
    case 6u:  return fn.w6(a[0], a[1], a[2], a[3], a[4], a[5]);
    case 7u:  return fn.w7(a[0], a[1], a[2], a[3], a[4], a[5], a[6]);
    case 8u:  return fn.w8(a[0], a[1], a[2], a[3], a[4], a[5], a[6], a[7]);
    case 9u:  return fn.w9(a[0], a[1], a[2], a[3], a[4], a[5], a[6], a[7], a[8]);
    case 10u: return fn.w10(a[0], a[1], a[2], a[3], a[4], a[5], a[6], a[7], a[8], a[9]);
    case 11u: return fn.w11(a[0], a[1], a[2], a[3], a[4], a[5], a[6], a[7], a[8], a[9], a[10]);
    case 12u: return fn.w12(a[0], a[1], a[2], a[3], a[4], a[5], a[6], a[7], a[8], a[9], a[10], a[11]);
    case 13u: return fn.w13(a[0], a[1], a[2], a[3], a[4], a[5], a[6], a[7], a[8], a[9], a[10], a[11], a[12]);
    case 14u: return fn.w14(a[0], a[1], a[2], a[3], a[4], a[5], a[6], a[7], a[8], a[9], a[10], a[11], a[12], a[13]);
    case 15u: return fn.w15(a[0], a[1], a[2], a[3], a[4], a[5], a[6], a[7], a[8], a[9], a[10], a[11], a[12], a[13], a[14]);
    case 16u: return fn.w16(a[0], a[1], a[2], a[3], a[4], a[5], a[6], a[7], a[8], a[9], a[10], a[11], a[12], a[13], a[14], a[15]);
    default: fail("invalid generic PAP descriptor");
    }
}

static MlfValue *apply_pap_many(MlfObj *fn, MlfValue *const *args, size_t incoming, int force_result) {
    const MlfPapDesc *pap = (const MlfPapDesc *)fn->as.closure_multi.desc;
    MlfEnv *existing = fn->as.closure_multi.env;
    if (!pap || !pap->worker) fail("missing native generic PAP descriptor");
    size_t total = (size_t)(pap->header & 0xFFu);
    size_t strict_len = (size_t)((pap->header >> 8u) & 0xFFu);
    if ((pap->header >> 16u) != 0u || total < 1u || total > MLF_PAP_MAX_ARGS || strict_len > MLF_PAP_MAX_ARGS)
        fail("invalid generic PAP descriptor");
    if (existing && (is_immediate((const MlfValue *)existing) || (((uintptr_t)existing & 15u) == 8u)))
        fail("invalid generic PAP environment");
    size_t have = existing ? env_count(existing) : 0u;
    if (have >= total) fail("invalid generic PAP environment");
    size_t need = total - have;
    if (incoming < need) {
        MlfEnv *next_env = append_many(existing, args, incoming);
        MlfObj *result = value_uninit(CLOSURE_MULTI);
        result->as.closure_multi.code = NULL;
        result->as.closure_multi.env = next_env;
        result->as.closure_multi.desc = fn->as.closure_multi.desc;
        return mlf_tag_whnf(result);
    }
    MlfValue *all[MLF_PAP_MAX_ARGS];
    for (size_t i = 0u; i < have; ++i) all[i] = existing->slots[i];
    for (size_t i = 0u; i < need; ++i) all[have + i] = args[i];
    uint64_t order = pap->strict_order_packed;
    for (size_t i = 0u; i < strict_len; ++i) {
        uint64_t idx = (order >> (unsigned)(i * 4u)) & 0xFu;
        if (idx >= total) fail("invalid generic PAP strict order");
        all[idx] = force_fast(all[idx]);
    }
    MlfValue *res = dispatch_pap_worker(pap->worker, total, all);
    size_t rem = incoming - need;
    if (rem == 0u) return force_result ? force_fast(res) : res;
    if (rem == 1u) return mlf_apply1(res, args[need]);
    if (rem == 2u) return mlf_apply2(res, args[need], args[need + 1]);
    if (rem == 3u) return mlf_apply3(res, args[need], args[need + 1], args[need + 2]);
    MlfValue *cur = mlf_apply3(res, args[need], args[need + 1], args[need + 2]);
    for (size_t i = 3u; i < rem; ++i) cur = mlf_apply1(cur, args[need + i]);
    return cur;
}

MlfValue *mlf_apply1(MlfValue *function, MlfValue *a0) {
    MlfValue *current = force_fast(function);
    if (!is_immediate(current)) {
        MlfObj *fn = mlf_untag(current);
        if (fn->tag == CLOSURE)
            return force_fast(fn->as.closure.code(fn->as.closure.env, a0));
        if (fn->tag == CLOSURE_MULTI) {
            if (!fn->as.closure_multi.code)
                return apply_pap_many(fn, &a0, 1u, 1);
            return force_fast(fn->as.closure_multi.code(fn->as.closure_multi.env, a0));
        }
    }
    return force_fast(apply_forced(current, a0));
}

MlfValue *mlf_apply2(MlfValue *function, MlfValue *a0, MlfValue *a1) {
    MlfValue *current = force_fast(function);
    if (!is_immediate(current)) {
        MlfObj *fn = mlf_untag(current);
        if (fn->tag == CLOSURE_MULTI) {
            if (!fn->as.closure_multi.code) {
                MlfValue *args[2] = { a0, a1 };
                return apply_pap_many(fn, args, 2u, 1);
            }
            const MlfMultiDesc *desc = fn->as.closure_multi.desc;
            if (desc->arity == 2)
                return force_fast(desc->enter.enter2(fn->as.closure_multi.env, a0, a1));
            current = fn->as.closure_multi.code(fn->as.closure_multi.env, a0);
            return mlf_apply1(current, a1);
        }
        if (fn->tag == PRIMITIVE) {
            MlfValue *args[2] = { a0, a1 };
            return apply_primitive_many(fn, args, 2);
        }
        if (fn->tag == CONSTRUCTOR) {
            MlfValue *args[2] = { a0, a1 };
            return apply_constructor_many(fn, args, 2);
        }
    }
    current = apply_forced(current, a0);
    return mlf_apply1(current, a1);
}

MlfValue *mlf_apply3(MlfValue *function, MlfValue *a0, MlfValue *a1, MlfValue *a2) {
    MlfValue *current = force_fast(function);
    if (!is_immediate(current)) {
        MlfObj *fn = mlf_untag(current);
        if (fn->tag == CLOSURE_MULTI) {
            if (!fn->as.closure_multi.code) {
                MlfValue *args[3] = { a0, a1, a2 };
                return apply_pap_many(fn, args, 3u, 1);
            }
            const MlfMultiDesc *desc = fn->as.closure_multi.desc;
            if (desc->arity == 3)
                return force_fast(desc->enter.enter3(fn->as.closure_multi.env, a0, a1, a2));
            if (desc->arity == 2) {
                current = desc->enter.enter2(fn->as.closure_multi.env, a0, a1);
                return mlf_apply1(current, a2);
            }
            current = fn->as.closure_multi.code(fn->as.closure_multi.env, a0);
            return mlf_apply2(current, a1, a2);
        }
        if (fn->tag == PRIMITIVE) {
            MlfValue *args[3] = { a0, a1, a2 };
            return apply_primitive_many(fn, args, 3);
        }
        if (fn->tag == CONSTRUCTOR) {
            MlfValue *args[3] = { a0, a1, a2 };
            return apply_constructor_many(fn, args, 3);
        }
    }
    current = apply_forced(current, a0);
    return mlf_apply2(current, a1, a2);
}

MlfValue *mlf_apply4(MlfValue *function, MlfValue *a0, MlfValue *a1, MlfValue *a2, MlfValue *a3) {
    MlfValue *current = force_fast(function);
    if (!is_immediate(current)) {
        MlfObj *fn = mlf_untag(current);
        if (fn->tag == CLOSURE_MULTI) {
            if (!fn->as.closure_multi.code) {
                MlfValue *args[4] = { a0, a1, a2, a3 };
                return apply_pap_many(fn, args, 4u, 1);
            }
            const MlfMultiDesc *desc = fn->as.closure_multi.desc;
            if (desc->arity == 4)
                return force_fast(desc->enter.enter4(fn->as.closure_multi.env, a0, a1, a2, a3));
            if (desc->arity == 3) {
                current = desc->enter.enter3(fn->as.closure_multi.env, a0, a1, a2);
                return mlf_apply1(current, a3);
            }
            if (desc->arity == 2) {
                current = desc->enter.enter2(fn->as.closure_multi.env, a0, a1);
                return mlf_apply2(current, a2, a3);
            }
        }
        if (fn->tag == PRIMITIVE) {
            MlfValue *args[4] = { a0, a1, a2, a3 };
            return apply_primitive_many(fn, args, 4);
        }
        if (fn->tag == CONSTRUCTOR) {
            MlfValue *args[4] = { a0, a1, a2, a3 };
            return apply_constructor_many(fn, args, 4);
        }
    }
    current = apply_forced(current, a0);
    return mlf_apply3(current, a1, a2, a3);
}

/* Saturated primitive calls from native workers. Arguments remain lazy for
 * IO actions; only the ordinary strict primitives demand their operands. */
MlfValue *mlf_prim1(int64_t p, MlfValue *a) {
    switch (p) {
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
    case ASYNC_SCOPE_CLOSE: case ASYNC_SUBSCRIPTION_STATUS: case ASYNC_CANCEL_SUBSCRIPTION: case ASYNC_STEP:
    case ST_RETURN: case RUN_ST: case LENGTH_ST_ARRAY: case FREEZE_ST_ARRAY: case ST_TO_IO:
        return primitive_result((Primitive)p,a,NULL,NULL);
    default: fail("unary primitive arity mismatch");
    }
}
MlfValue *mlf_prim2(int64_t p, MlfValue *a, MlfValue *b) {
    switch (p) {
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
    case IF_THEN_ELSE: case WRITE_INT_ARRAY: case WRITE_DOUBLE_ARRAY: case WRITE_BYTE_ARRAY: case PUT_BYTES: case WRITE_INT_TABLE: case STRING_SLICE:
    case ASYNC_NEW_COMPLETION: case ASYNC_READ_COMPLETION: case ASYNC_DELAY:
    case WRITE_ST_ARRAY: case BYTE_ARRAY_CRC32:
        return primitive_result((Primitive)p,a,b,c);
    default: fail("ternary primitive arity mismatch");
    }
}

static void cleanup(void) {
    mlf_process_shutdown();
    mlf_process_binding_clear();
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

/* BDWGC schedules collection at allocation sites. Keep the root array live
 * through this safepoint without running a second collector. */
void mlf_gc_check(uint64_t count, MlfValue **values) {
    (void)count;
    MLF_KEEP_ALIVE(values);
    if (!oldgen_enabled) GC_reachable_here(values);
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

#include "mlf_byte_file.h"
#include "mlf_build_runner_hash.h"
static MlfValue *byte_array_crc32(MlfValue *bytes, MlfValue *zero_start, MlfValue *zero_count) {
    MlfObj *b = expect(bytes, BYTE_ARRAY);
    size_t length = b->as.byte_array.length;
    size_t start = bounded_integer(zero_start, length, "invalid CRC zero range");
    size_t count = bounded_integer(zero_count, length-start, "invalid CRC zero range");
    return small(mlf_crc32_zeros(b->as.byte_array.cells, length, start, count));
}
static MlfValue *byte_array_digest(MlfValue *bytes) {
    MlfObj *b = expect(bytes, BYTE_ARRAY);
    char hex[65];
    build_hash(b->as.byte_array.cells, b->as.byte_array.length, hex);
    return mlf_string(hex, 64);
}
static MlfValue *byte_array_equal(MlfValue *left, MlfValue *right) {
    MlfObj *l = expect(left, BYTE_ARRAY);
    MlfObj *r = expect(right, BYTE_ARRAY);
    size_t length = l->as.byte_array.length;
    return mlf_boolean(length == r->as.byte_array.length &&
        (!length || memcmp(l->as.byte_array.cells, r->as.byte_array.cells, length) == 0));
}
static MlfValue *read_byte_file_or_error(MlfValue *name, MlfValue *bound) {
    MlfObj *nobj = expect(name, STRING);
    int64_t limit = unbox_integer(bound);
    unsigned char *bytes = NULL; size_t length = 0;
    const char *error = mlf_byte_file_read(nobj->as.string.bytes,
        nobj->as.string.length, limit, &bytes, &length);
    MlfObj *array = value(BYTE_ARRAY);
    array->as.byte_array.length = length;
    array->as.byte_array.cells = NULL;
    unsigned char *cells = allocate_raw_uninit(length ? length : 1);
    if (length) memcpy(cells, bytes, length);
    else cells[0] = 0;
    array->as.byte_array.cells = cells;
    free(bytes);
    /* Data.builtinDeclarations: tombstone0, unit1, nil2, cons3, tuple2=4. */
    return mlf_constructor2(4, mlf_string(error, strlen(error)), mlf_tag_whnf(array));
}
static MlfValue *write_byte_file_or_error(MlfValue *name, MlfValue *bytes) {
    MlfValue *roots[2] = {NULL, NULL};
    MlfRoots frame;
    mlf_roots_enter(&frame, 2, roots);
    roots[0] = expect_value(name, STRING);
    /* Validate path before demanding the array, matching the GHC adapter. */
    if (memchr(mlf_untag(roots[0])->as.string.bytes, 0, mlf_untag(roots[0])->as.string.length)) {
        mlf_roots_leave(&frame);
        return mlf_string("file path contains NUL", 22);
    }
    roots[1] = expect_value(bytes, BYTE_ARRAY);
    MlfObj *nobj = mlf_untag(roots[0]), *bobj = mlf_untag(roots[1]);
    const char *error = mlf_byte_file_write(nobj->as.string.bytes,
        nobj->as.string.length, bobj->as.byte_array.cells, bobj->as.byte_array.length);
    MLF_KEEP_ALIVE(roots[0]);
    MLF_KEEP_ALIVE(roots[1]);
    mlf_roots_leave(&frame);
    return mlf_string(error, strlen(error));
}

static MLF_NOINLINE MlfValue *read_file(MlfValue *entry) {
    const char *path = file_path(entry);
    FILE *file = fopen(path,"rb");
    if (!file) fail("IO error: file read failed");
    size_t length = 0, capacity = 4096;
    char *buffer = allocate(capacity);
    for (;;) {
        size_t n = fread(buffer + length,1,capacity - length,file);
        length += n;
        if (ferror(file)) { free(buffer); fclose(file); fail("IO error: file read failed"); }
        if (feof(file)) break;
        if (length == capacity) {
            if (capacity > SIZE_MAX / 2) { free(buffer); fclose(file); fail("string too large"); }
            capacity *= 2;
            char *next = realloc(buffer,capacity);
            if (!next) { free(buffer); fclose(file); fail("out of memory"); }
            buffer = next;
        }
    }
    if (fclose(file)) { free(buffer); fail("IO error: file read failed"); }
    if (!valid_utf8((unsigned char *)buffer,length)) { free(buffer); fail("IO error: invalid UTF-8 input"); }
    MlfValue *result = mlf_string(buffer,length);
    free(buffer);
    return result;
}

static void write_file(MlfValue *name, MlfValue *contents) {
    MlfValue *roots[2] = {NULL, NULL};
    MlfRoots frame;
    mlf_roots_enter(&frame, 2, roots);
    roots[0] = expect_value(name, STRING);
    if (memchr(mlf_untag(roots[0])->as.string.bytes, 0, mlf_untag(roots[0])->as.string.length)) {
        mlf_roots_leave(&frame);
        fail("file path contains NUL");
    }
    roots[1] = expect_value(contents, STRING);
    MlfObj *nobj = mlf_untag(roots[0]), *cobj = mlf_untag(roots[1]);
    FILE *file = fopen(nobj->as.string.bytes, "wb");
    if (!file) {
        mlf_roots_leave(&frame);
        fail("IO error: file write failed");
    }
    int failed = fwrite(cobj->as.string.bytes, 1, cobj->as.string.length, file) != cobj->as.string.length;
    if (fclose(file)) failed = 1;
    MLF_KEEP_ALIVE(roots[0]);
    MLF_KEEP_ALIVE(roots[1]);
    mlf_roots_leave(&frame);
    if (failed) fail("IO error: file write failed");
}

static MlfValue *file_exists(MlfValue *name) {
    const char *path = file_path(name);
#if defined(_WIN32)
    DWORD attributes = mlf_windows_attributes(path);
    return mlf_boolean(attributes != INVALID_FILE_ATTRIBUTES && !(attributes & FILE_ATTRIBUTE_DIRECTORY));
#else
    struct stat status;
    return mlf_boolean(stat(path,&status) == 0 && S_ISREG(status.st_mode));
#endif
}

static MlfValue *canonical_path(MlfValue *name) {
    const char *path = file_path(name);
    char *resolved = realpath(path,NULL);
    if (!resolved) fail("IO error: canonical path failed");
    size_t n = strlen(resolved);
    if (!valid_utf8((unsigned char *)resolved,n)) { free(resolved); fail("IO error: invalid UTF-8 input"); }
    MlfValue *result = mlf_string(resolved,n);
    free(resolved);
    return result;
}

static MLF_NOINLINE MlfValue *executable_path(void) {
    char *buffer = NULL;
#if defined(_WIN32)
    DWORD capacity = 256;
    for (;;) {
        wchar_t *wide = allocate((size_t)capacity * sizeof(wchar_t));
        DWORD size = GetModuleFileNameW(NULL,wide,capacity);
        if (!size) { free(wide); fail("IO error: executable path failed"); }
        if (size < capacity) { buffer=mlf_utf8(wide); free(wide); break; }
        free(wide);
        if (capacity > 32768) fail("IO error: executable path failed");
        capacity *= 2;
    }
    if (!buffer) fail("IO error: executable path failed");
#elif defined(__APPLE__)
    uint32_t capacity = 0;
    (void)_NSGetExecutablePath(NULL,&capacity);
    if (!capacity) fail("IO error: executable path failed");
    buffer = allocate(capacity);
    if (_NSGetExecutablePath(buffer,&capacity)) { free(buffer); fail("IO error: executable path failed"); }
#elif defined(__linux__)
    size_t capacity = 256;
    for (;;) {
        buffer = allocate(capacity + 1);
        ssize_t size = readlink("/proc/self/exe",buffer,capacity);
        if (size < 0) { free(buffer); fail("IO error: executable path failed"); }
        if ((size_t)size < capacity) { buffer[size] = 0; break; }
        free(buffer);
        if (capacity > SIZE_MAX / 2 - 1) fail("IO error: executable path failed");
        capacity *= 2;
    }
#else
    fail("IO error: executable path failed");
#endif
    char *resolved = realpath(buffer,NULL);
    free(buffer);
    if (!resolved) fail("IO error: executable path failed");
    size_t length = strlen(resolved);
    if (!valid_utf8((unsigned char *)resolved,length)) { free(resolved); fail("IO error: invalid UTF-8 input"); }
    MlfValue *result = mlf_string(resolved,length);
    free(resolved);
    return result;
}

#include "mlf_system.h"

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
    MlfObj *result = value(BYTE_ARRAY);
    size_t count = length < 0 ? 0 : (size_t)length;
    result->as.byte_array.length = count;
    unsigned char *cells = allocate_raw_uninit(count ? count : 1);
    if (length > 0) memcpy(cells,byte_line_buffer,(size_t)length);
    else cells[0] = 0;
    result->as.byte_array.cells = cells;
    return mlf_tag_whnf(result);
}

static MlfValue *table_key(MlfValue *key) {
    int64_t n = integer_payload(key);
    return n >= SMALL_MIN && n <= SMALL_MAX ? small(n) : key;
}

static void promote_table(MlfObj *table) {
    khash_t(mlf_tagged) *old = table->as.small_table;
    khash_t(mlf_int) *next = kh_init(mlf_int);
    if (!next) fail("out of memory");
    if (kh_resize(mlf_int,next,old->n_buckets) < 0) { kh_destroy(mlf_int,next); fail("out of memory"); }
    for (khiter_t i = kh_begin(old); i != kh_end(old); ++i) if (kh_exist(old,i)) {
        int inserted;
        khiter_t j = kh_put(mlf_int,next,kh_key(old,i),&inserted);
        if (inserted < 0) { kh_destroy(mlf_int,next); fail("out of memory"); }
        kh_val(next,j) = kh_val(old,i);
    }
    kh_destroy(mlf_tagged,old);
    table->as.int_table = next;
    table->tag = INT_TABLE;
}

MlfValue *mlf_read_int_table(MlfValue *table, MlfValue *key) {
    MlfObj *tbl = expect(table,INT_TABLE);
    key = table_key(expect_value(key,INTEGER));
    if (tbl->tag == SMALL_INT_TABLE) {
        if (!small_integer(key)) return small(0);
        khash_t(mlf_tagged) *t = tbl->as.small_table;
        khiter_t i = kh_get(mlf_tagged,t,key);
        return i == kh_end(t) ? small(0) : kh_val(t,i);
    }
    khash_t(mlf_int) *t = tbl->as.int_table;
    khiter_t i = kh_get(mlf_int,t,key);
    return i == kh_end(t) ? small(0) : kh_val(t,i);
}

MlfValue *mlf_write_int_table(MlfValue *table, MlfValue *key, MlfValue *entry) {
    MlfValue *tbl_val = expect_value(table,INT_TABLE);
    MlfObj *tbl = mlf_untag(tbl_val);
    key = table_key(expect_value(key,INTEGER));
    entry = expect_value(entry,INTEGER);
    if (tbl->tag == SMALL_INT_TABLE) {
        if (small_integer(key)) {
            khash_t(mlf_tagged) *t = tbl->as.small_table;
            if (t->n_occupied >= t->upper_bound && t->n_buckets >= (1u << 31)) fail("integer table too large");
            int inserted;
            khiter_t i = kh_put(mlf_tagged,t,key,&inserted);
            if (inserted < 0) fail("out of memory");
            kh_val(t,i) = entry;
            mlf_wb_table(tbl, key, entry);
            TABLE_WRITTEN(tbl_val,inserted);
            return mlf_constructor(1,0);
        }
        promote_table(tbl);
    }
    khash_t(mlf_int) *t = tbl->as.int_table;
    if (t->n_occupied >= t->upper_bound && t->n_buckets >= (1u << 31)) fail("integer table too large");
    int inserted;
    khiter_t i = kh_put(mlf_int,t,key,&inserted);
    if (inserted < 0) fail("out of memory");
    kh_val(t,i) = entry;
    mlf_wb_table(tbl, key, entry);
    TABLE_WRITTEN(tbl_val,inserted);
    return mlf_constructor(1,0);
}

static inline MlfValue *add_evaluated_integers(MlfValue *a, MlfValue *b) {
    intptr_t bits;
    if (small_integer(a) && small_integer(b) &&
        !__builtin_add_overflow((intptr_t)a,(intptr_t)b-1,&bits)) return (MlfValue *)bits;
    return mlf_add_int(a,b);
}

/* Fused read/add/write from a checked native region. Its operands are
 * already evaluated, like the compiler's direct array loads. Return the
 * immutable previous value so later uses retain snapshot semantics. */
MlfValue *mlf_add_int_table(MlfValue *table, MlfValue *key, MlfValue *delta) {
    MlfObj *tbl = mlf_untag(table);
    key = table_key(key);
    if (tbl->tag == SMALL_INT_TABLE) {
        if (small_integer(key)) {
            khash_t(mlf_tagged) *t = tbl->as.small_table;
            /* Repeated updates need neither the insertion bookkeeping nor
             * a resize. Keep the library's full insertion path for misses. */
            int inserted = 0;
            khiter_t i = kh_get(mlf_tagged,t,key);
            if (i == kh_end(t)) {
                if (t->n_occupied >= t->upper_bound && t->n_buckets >= (1u << 31)) fail("integer table too large");
                i = kh_put(mlf_tagged,t,key,&inserted);
                if (inserted < 0) fail("out of memory");
            }
            MlfValue *old = inserted ? small(0) : kh_val(t,i);
            MlfValue *sum = add_evaluated_integers(old,delta);
            kh_val(t,i) = sum;
            mlf_wb_table(tbl, key, sum);
            TABLE_WRITTEN(table,inserted);
            return old;
        }
        promote_table(tbl);
    }
    khash_t(mlf_int) *t = tbl->as.int_table;
    if (t->n_occupied >= t->upper_bound && t->n_buckets >= (1u << 31)) fail("integer table too large");
    int inserted;
    khiter_t i = kh_put(mlf_int,t,key,&inserted);
    if (inserted < 0) fail("out of memory");
    MlfValue *old = inserted ? small(0) : kh_val(t,i);
    MlfValue *sum = add_evaluated_integers(old,delta);
    kh_val(t,i) = sum;
    mlf_wb_table(tbl, key, sum);
    TABLE_WRITTEN(table,inserted);
    return old;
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
    MlfEnv *cells = mlf_env_new(count);
    memcpy(cells->slots, arr->as.int_array.cells, count * sizeof(MlfValue *));
    return mlf_closure(snapshot_lookup, cells);
}

/* ST has no process-global current action or mutable store: each call owns
 * its continuation stack, while boxed arrays keep ordinary heap reachability.
 * Do not explicitly collect here. Pure generated frames do not register every
 * live root with the ordinary collector; BDWGC scans the native stack itself. */
static inline MlfObj *expect_st_action(MlfValue *entry) {
    MlfValue *val = force_fast(entry);
    if (MLF_UNLIKELY(is_immediate(val))) fail("invalid value for runtime operation");
    MlfObj *obj = mlf_untag(val);
    if (MLF_UNLIKELY(obj->tag != ST_ACTION && obj->tag != ST_WRITE_ACTION))
        fail("invalid value for runtime operation");
    return obj;
}

static MlfValue *run_st(MlfValue *root) {
    Stack continuations = {0};
    MlfValue *current = root;
    for (;;) {
        MlfObj *operation = expect_st_action(current);
        MlfValue *result;
        if (operation->tag == ST_WRITE_ACTION) {
            result = mlf_st_write_array(operation->as.array_write.array,
                                        operation->as.array_write.index,
                                        operation->as.array_write.entry);
        } else {
            switch (operation->as.action.operation) {
            case ST_BIND:
                push(&continuations, operation->as.action.second);
                current = operation->as.action.first;
                continue;
            case ST_RETURN:
                result = operation->as.action.first;
                break;
            case NEW_ST_ARRAY:
                result = mlf_st_new_array(operation->as.action.first, operation->as.action.second);
                break;
            case READ_ST_ARRAY:
                result = mlf_st_read_array(operation->as.action.first, operation->as.action.second);
                break;
            case FREEZE_ST_ARRAY:
                result = mlf_st_freeze_array(operation->as.action.first);
                break;
            case LENGTH_ST_ARRAY:
                result = mlf_st_length_array(operation->as.action.first);
                break;
            default: fail("invalid ST action");
            }
        }
        if (!continuations.count) {
            release_stack(&continuations);
            return result;
        }
        MlfValue *next = continuations.items[--continuations.count];
        continuations.items[continuations.count] = NULL;
        current = mlf_apply1(next, result);
    }
}

MlfValue *mlf_execute_st_lazy(MlfValue *action) { return run_st(action); }

MlfValue *mlf_new_array(int64_t p, MlfValue *size, MlfValue *initial) {
    size_t n = (size_t)bounded_integer(size,INT64_MAX / 8,"invalid array length");
    if (p == NEW_BYTE_ARRAY) {
        uint8_t x = mlf_byte(initial);
        MlfObj *result = value(BYTE_ARRAY);
        result->as.byte_array.length = n;
        result->as.byte_array.cells = NULL;
        unsigned char *cells = allocate_raw_uninit(n ? n : 1);
        if (n) memset(cells,x,n);
        else cells[0] = 0;
        result->as.byte_array.cells = cells;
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
    MlfObj *t = expect(text,STRING);
    size_t length = t->as.string.length;
    if (length > INT64_MAX / 8) fail("invalid array length");
    MlfObj *result = value(BYTE_ARRAY);
    result->as.byte_array.length = length;
    result->as.byte_array.cells = NULL;
    unsigned char *cells = allocate_raw_uninit(length ? length : 1);
    if (length) memcpy(cells,t->as.string.bytes,length);
    else cells[0] = 0;
    result->as.byte_array.cells = cells;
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
    result->as.small_table = kh_init(mlf_tagged);
    if (!result->as.small_table) fail("out of memory");
    if (oldgen_enabled) old_register_finalizer(result);
    MlfValue *val = mlf_tag_whnf(result);
    TABLE_CREATED(val);
    return val;
}

/* Shared monotonic metadata bridge for native and interpreted timers. Each
 * host sleep is bounded; the coordinator only sleeps with an empty ready queue. */
static uint64_t async_clock_ms(void) {
    return (uint64_t)(mlf_process_monotonic_seconds() * 1000.0);
}
static void async_pause_ms(uint32_t milliseconds) {
    if (milliseconds > 1000) fail("async host pause exceeds 1000 milliseconds");
#ifdef _WIN32
    Sleep(milliseconds);
#else
    struct timespec delay = { milliseconds / 1000, (long)(milliseconds % 1000) * 1000000 };
    while (nanosleep(&delay, &delay) && errno == EINTR) {}
#endif
}
#include "mlf_process_binding.h"

/* Completion handles never contain user-visible numeric identities. */
static MlfValue *async_scope_value(MlfCompletionScope *scope) {
    MlfObj *result = value(ASYNC_SCOPE);
    result->as.async_scope = scope;
    return mlf_tag_whnf(result);
}
static MlfValue *async_cell_value(MlfCompletion *cell) {
    MlfObj *result = value(COMPLETION);
    result->as.completion = cell;
    return mlf_tag_whnf(result);
}
static MlfValue *async_subscription_value(MlfCompletionResume *resume,
                                         MlfCompletionStatus rejected) {
    if (rejected == MLF_COMPLETION_NO_MEMORY) fail("out of memory");
    MlfObj *result = value(ASYNC_SUBSCRIPTION);
    result->as.subscription.resume = resume;
    result->as.subscription.rejected = rejected;
    return mlf_tag_whnf(result);
}
static MlfCompletionStatus async_subscription_status(MlfValue *entry) {
    MlfObj *sub = expect(entry, ASYNC_SUBSCRIPTION);
    if (sub->as.subscription.rejected != MLF_COMPLETION_OK)
        return sub->as.subscription.rejected;
    MlfCompletionResume *resume = sub->as.subscription.resume;
    if (resume->owner->closed) return MLF_COMPLETION_CLOSED;
    if (resume->state >= MLF_RESUME_CONSUMED) return MLF_COMPLETION_CONSUMED;
    return MLF_COMPLETION_OK;
}
/* Executor frames are distinct from user continuations. Both normal return
 * and typed-error unwind reset async dispatch state; arbitrary panic is fatal. */
static MlfValue *io_frame(Tag tag, MlfValue *payload) {
    MlfObj *frame = value(tag);
    frame->as.indirect = payload;
    return mlf_tag_whnf(frame);
}

int32_t mlf_run(MlfValue *root, int64_t is_io) {
    if (!is_io) { (void)force(root); cleanup(); return 0; }
    Stack continuations = {0};
    MlfValue *current = root;
    for (;;) {
        MlfValue *op_val = force_fast(current);
        MlfObj *operation = is_immediate(op_val) ? NULL : mlf_untag(op_val);
        MlfValue *result;
        if (operation && operation->tag == ASYNC_ACTION) {
            MlfEnv *arguments = operation->as.primitive.arguments;
            MlfValue *a = mlf_env_get(arguments, 0);
            switch (operation->as.primitive.identity) {
            case ASYNC_SCOPE_NEW: {
                size_t cells = (size_t)bounded_integer(a, INT64_MAX / 8, "invalid async cell limit");
                size_t callbacks = (size_t)bounded_integer(mlf_env_get(arguments, 1), INT64_MAX / 8,
                                                          "invalid async callback limit");
                MlfCompletionScope *scope = mlf_completion_scope_new(cells, callbacks);
                if (!scope) fail("out of memory");
                result = async_scope_value(scope);
                break;
            }
            case ASYNC_SCOPE_CLOSE:
                mlf_completion_scope_close(expect(a, ASYNC_SCOPE)->as.async_scope);
                result = mlf_constructor(1,0);
                break;
            case ASYNC_NEW_COMPLETION: {
                MlfCompletionScope *scope = expect(a, ASYNC_SCOPE)->as.async_scope;
                MlfCompletion *cell = NULL;
                MlfCompletionStatus status = mlf_completion_new(scope, &cell);
                if (status == MLF_COMPLETION_NO_MEMORY) fail("out of memory");
                current = status == MLF_COMPLETION_OK
                    ? mlf_application(mlf_env_get(arguments, 1), async_cell_value(cell))
                    : mlf_env_get(arguments, 2);
                continue;
            }
            case ASYNC_RESOLVE_COMPLETION: {
                MlfCompletion *cell = expect(a, COMPLETION)->as.completion;
                result = small(mlf_completion_resolve(cell->owner, cell, mlf_env_get(arguments, 1)));
                break;
            }
            case ASYNC_READ_COMPLETION: {
                MlfCompletion *cell = expect(a, COMPLETION)->as.completion;
                MlfValue *payload = NULL;
                MlfCompletionStatus status = mlf_completion_read(cell->owner, cell, &payload);
                current = status == MLF_COMPLETION_OK
                    ? mlf_application(mlf_env_get(arguments, 1), payload)
                    : mlf_env_get(arguments, 2);
                continue;
            }
            case ASYNC_SUBSCRIBE_COMPLETION: {
                MlfCompletion *cell = expect(a, COMPLETION)->as.completion;
                MlfCompletionResume *resume = NULL;
                MlfCompletionStatus status = mlf_completion_subscribe(cell->owner, cell,
                                                        mlf_env_get(arguments, 1), &resume);
                result = async_subscription_value(resume, status);
                break;
            }
            case ASYNC_SUBSCRIPTION_STATUS:
                result = small(async_subscription_status(a));
                break;
            case ASYNC_CANCEL_SUBSCRIPTION: {
                MlfCompletionStatus status = async_subscription_status(a);
                if (status == MLF_COMPLETION_OK) {
                    MlfCompletionResume *resume = expect(a, ASYNC_SUBSCRIPTION)->as.subscription.resume;
                    status = mlf_completion_unsubscribe(resume->owner, resume);
                }
                result = small(status);
                break;
            }
            case ASYNC_ENQUEUE: {
                MlfCompletionScope *scope = expect(a, ASYNC_SCOPE)->as.async_scope;
                MlfCompletionResume *resume = NULL;
                MlfCompletionStatus status = mlf_completion_enqueue(scope,
                                                        mlf_env_get(arguments, 1), &resume);
                result = async_subscription_value(resume, status);
                break;
            }
            case ASYNC_DELAY: {
                MlfCompletionScope *scope = expect(a, ASYNC_SCOPE)->as.async_scope;
                uint64_t delay = bounded_integer(mlf_env_get(arguments, 1), UINT32_MAX,
                                                 "invalid async delay");
                MlfCompletionResume *resume = NULL;
                MlfCompletionStatus status = mlf_completion_delay(scope, async_clock_ms() + delay,
                                                          mlf_env_get(arguments, 2), &resume);
                result = async_subscription_value(resume, status);
                break;
            }
            case ASYNC_WAIT: {
                MlfCompletionScope *scope = expect(a, ASYNC_SCOPE)->as.async_scope;
                MlfValue *limit_value = expect_value(mlf_env_get(arguments, 1), INTEGER);
                int indefinite = small_integer(limit_value) && small_value(limit_value) == -1;
                uint64_t limit = indefinite ? 0 : bounded_integer(limit_value, UINT32_MAX,
                                                                  "invalid async wait");
                uint64_t start = async_clock_ms();
                for (;;) {
                    if (scope->closed) { result = small(MLF_COMPLETION_CLOSED); break; }
                    if (scope->dispatching) { result = small(MLF_COMPLETION_BUSY); break; }
                    uint64_t now = async_clock_ms();
                    mlf_completion_mature(scope, now);
                    if (scope->ready_head) { result = small(MLF_COMPLETION_OK); break; }
                    if (!scope->timer_head || (!indefinite && now - start >= limit)) {
                        result = small(MLF_COMPLETION_EMPTY); break;
                    }
                    uint64_t pause = scope->timer_head->deadline_ms - now;
                    if (!indefinite && pause > limit - (now - start)) pause = limit - (now - start);
                    async_pause_ms((uint32_t)(pause > 1000 ? 1000 : pause));
                }
                break;
            }
            case ASYNC_STEP: {
                MlfCompletionScope *scope = expect(a, ASYNC_SCOPE)->as.async_scope;
                if (scope->closed) { result = small(MLF_COMPLETION_CLOSED); break; }
                if (scope->dispatching) { result = small(MLF_COMPLETION_BUSY); break; }
                mlf_completion_mature(scope, async_clock_ms());
                MlfCompletionResume *resume = NULL;
                MlfCompletionStatus status = mlf_completion_dequeue(scope, &resume);
                if (status != MLF_COMPLETION_OK) { result = small(status); break; }
                int is_action = resume->is_action;
                MlfValue *callback = NULL, *payload = NULL;
                status = mlf_completion_take(scope, resume, &callback, &payload);
                if (status != MLF_COMPLETION_OK) { result = small(status); break; }
                scope->dispatching = 1;
                push(&continuations, io_frame(IO_ASYNC_FINISH_FRAME, a));
                current = is_action ? callback : mlf_application(callback, payload);
                continue;
            }
            default: fail("invalid async action");
            }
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
            result = byte_array_crc32(operation->as.array_write.array, operation->as.array_write.index,
                                     operation->as.array_write.entry);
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
                        expect(fobj->as.indirect, ASYNC_SCOPE)->as.async_scope->dispatching = 0;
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
        case ST_TO_IO: result = run_st(operation->as.action.first); break;
        case GET_LINE: result = read_line(); break;
        case BYTE_ARRAY_DIGEST: result = byte_array_digest(operation->as.action.first); break;
        case BYTE_ARRAY_EQUAL:
            result = byte_array_equal(operation->as.action.first, operation->as.action.second); break;
        case READ_BYTE_FILE_OR_ERROR:
            result = read_byte_file_or_error(operation->as.action.first, operation->as.action.second); break;
        case WRITE_BYTE_FILE_OR_ERROR:
            result = write_byte_file_or_error(operation->as.action.first, operation->as.action.second); break;
        case READ_FILE: result = read_file(operation->as.action.first); break;
        case WRITE_FILE:
            write_file(operation->as.action.first,operation->as.action.second);
            result = mlf_constructor(1,0); break;
        case FILE_EXISTS: result = file_exists(operation->as.action.first); break;
        case CANONICAL_PATH: result = canonical_path(operation->as.action.first); break;
        case GET_ARG_COUNT: result = small(argument_count); break;
        case GET_ARG: result = get_argument(operation->as.action.first); break;
        case GET_EXECUTABLE_PATH: result = executable_path(); break;
        case GET_CONTENTS: result = read_contents(); break;
        case GET_ENV: result = os_getEnv(operation->as.action.first); break;
        case SET_ENV: result = os_setEnv(operation->as.action.first,operation->as.action.second); break;
        case UNSET_ENV: result = os_unsetEnv(operation->as.action.first); break;
        case RUN_PROCESS: result = os_runProcess(operation->as.action.first,operation->as.action.second); break;
        case LIST_DIRECTORY: result = os_listDirectory(operation->as.action.first); break;
        case DIRECTORY_EXISTS: result = os_directoryExists(operation->as.action.first); break;
        case FILE_DIGEST: result = os_fileDigest(operation->as.action.first); break;
        case ACQUIRE_FILE_LOCK: result = os_acquireFileLock(operation->as.action.first); break;
        case RELEASE_FILE_LOCK: result = os_releaseFileLock(operation->as.action.first); break;
        case PROCESS_SUPERVISOR: result = mlf_process_request(operation->as.action.first); break;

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
        default: fail("invalid IO action");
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
                    expect(fobj->as.indirect, ASYNC_SCOPE)->as.async_scope->dispatching = 0;
                    result = small(MLF_COMPLETION_OK);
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
