/* Private internal interface between mlf_runtime_core and mlf_runtime_sys.
 * Not part of the public LLVM/runtime ABI (runtime/mlf_runtime.h). */
#ifndef MLF_RUNTIME_INTERNAL_H
#define MLF_RUNTIME_INTERNAL_H

#if !defined(_DEFAULT_SOURCE)
#define _DEFAULT_SOURCE 1
#endif
#if !defined(_DARWIN_C_SOURCE)
#define _DARWIN_C_SOURCE 1
#endif
#if !defined(_POSIX_C_SOURCE)
#define _POSIX_C_SOURCE 200809L
#endif
#if !defined(_XOPEN_SOURCE)
#define _XOPEN_SOURCE 700
#endif

/* Preserve a callable boundary for infrequent subsystem operations. */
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

#include "mlf_runtime.h"
#include <gmp.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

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

#ifndef MLF_KEEP_ALIVE
#if defined(__GNUC__) || defined(__clang__)
#define MLF_KEEP_ALIVE(x) __asm__ volatile("" : : "g"(x) : "memory")
#else
#define MLF_KEEP_ALIVE(x) do { volatile uintptr_t _mlf_ka = (uintptr_t)(x); (void)_mlf_ka; } while (0)
#endif
#endif

struct MlfCompletionScope;
struct MlfCompletion;
struct MlfCompletionResume;
struct kh_mlf_int_s;
typedef struct MlfSmallIntSlot {
    MlfValue *key;
    MlfValue *val;
} MlfSmallIntSlot;

typedef enum {
    HOLE, BUSY, INDIRECT, THUNK, APPLICATION, CLOSURE,
    INTEGER, MLF_BOOLEAN, STRING, CONSTRUCTOR, PRIMITIVE, ACTION,
    CONSTRUCTOR_PACKED, CONSTRUCTOR_2_RESERVED, DOUBLE, INT_ARRAY, DOUBLE_ARRAY,
    WRITE_INT_ACTION, WRITE_DOUBLE_ACTION, NATIVE_IO,
    BYTE_ARRAY, WRITE_BYTE_ACTION, PUT_BYTES_ACTION, INT_TABLE, WRITE_TABLE_ACTION,
    SMALL_INT_TABLE, ST_ACTION_RESERVED, ST_ARRAY, CONSTRUCTOR_WIDE,
    ASYNC_SCOPE, COMPLETION, ASYNC_SUBSCRIPTION, ASYNC_ACTION,
    IO_ERROR_VALUE, IO_CATCH_FRAME, IO_ASYNC_FINISH_FRAME,
    CALL_STACK, IO_HANDLER_FRAME, BIG_INTEGER, NATIVE_IO_VALUE, CRC32_ACTION,
    CLOSURE_MULTI, IO_ACTION3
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
    OPEN_BYTE_READER_OR_ERROR, READ_BYTE_RANGE_OR_ERROR, OPEN_BYTE_WRITER_OR_ERROR,
    WRITE_BYTE_SLICE_OR_ERROR, CLOSE_BYTE_HANDLE_OR_ERROR, SHA256_START_OR_ERROR,
    SHA256_FEED_OR_ERROR, SHA256_FEED_BYTE_BUF_OR_ERROR, SHA256_FINISH_OR_ERROR,
    SHA256_ABORT, NEW_BYTE_BUF_OR_ERROR, BYTE_BUF_PUT_U8,
    BYTE_BUF_PUT_VAR_INT, BYTE_BUF_PUT_UTF8, BYTE_BUF_PUT_SLICE,
    BYTE_BUF_LENGTH_OR_ERROR, BYTE_BUF_FINISH_OR_ERROR, BYTE_BUF_ABORT,
    WRITE_BYTE_BUF_OR_ERROR, COPY_BYTE_ARRAY_SLICE_OR_ERROR,
    ASYNC_NEXT_DELAY,
    PRIMITIVE_COUNT
} Primitive;

struct MlfEnv {
    size_t count;
    MlfValue *slots[];
};

typedef struct MlfObj MlfObj;

/* ABI v10 unified 8-byte little-endian header (bit 63 == 0 ALWAYS for all MlfObj):
 *   Non-constructor MlfObj:
 *     offset 0:    uint8_t  tag    (0..42)
 *     offset 1:    uint8_t  flags  (normally 0; THUNK with aux == 1 may use
 *                  0x80 | k for a pure field selector, 0 <= k < 64; bit 6
 *                  reserved. BUSY may retain these bits during evaluation.)
 *     offset 2..3: uint16_t aux    (THUNK/BUSY/CLOSURE inline capture width; IO_ACTION3 opcode; else 0)
 *     offset 4..7: uint32_t pad0   (0; bit 63 == 0)
 *   CONSTRUCTOR_PACKED (tag = 12, arity 1..255):
 *     bits  0..7 : u8  tag = 12
 *     bits  8..15: u8  arity (1..255)
 *     bits 16..62: u47 identity (0 .. 2^47 - 1, covers full 47-bit crateConstructorTags!)
 *     bit  63    : 0   (strictly disjoint from bit-63-set FWD_TAG & ENV_STANDALONE_TAG)
 *   CONSTRUCTOR_WIDE (tag = 28, cold fallback ONLY for arity >= 256):
 *     bits  0..7 : u8  tag = 28
 *     bits  8..15: u8  0
 *     bits 16..62: u47 identity (0 .. 2^47 - 1 -> same `w0 >> 16` load as PACKED!)
 *     bit  63    : 0
 *     offset 8..15: uint64_t count (arity >= 256)
 *     offset 16.. : MlfValue *fields[count]
 * Note: 16-byte CONSTRUCTOR_PACKED (arity == 1) allocates only 16 bytes (header + fields[0]);
 * never access bytes [16..31] on a CONSTRUCTOR_PACKED with arity == 1! */
#define MLF_MAX_CTOR_IDENTITY     (UINT64_C(1) << 47)
#define MLF_PACKED_CTOR_MAX_ARITY 255u

typedef struct WideConstructor {
    uint64_t header;
    uint64_t count;
    MlfValue *fields[];
} WideConstructor;

struct MlfObj {
    MLF_ALIGNAS(16) uint8_t tag;
    uint8_t flags;
    uint16_t aux;
    uint32_t pad0;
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
        struct kh_mlf_int_s *int_table;
        struct {
            MlfSmallIntSlot *slots;
            uint32_t mask;
            uint32_t size;
            uint32_t upper_bound;
            uint8_t shift;
            uint8_t has_heap_val;
        } small_table;
        struct { MlfValue *array, *index, *entry; } array_write;
        int boolean;
        struct { size_t length; char *bytes; size_t *indices; } string;
        struct {
            int64_t identity, arity;
            MlfEnv *fields;
        } constructor;
        struct { Primitive identity; MlfEnv *arguments; } primitive;
        struct { Primitive operation; MlfValue *first, *second; } action;
        struct MlfCompletionScope *async_scope;
        struct MlfCompletion *completion;
        struct { struct MlfCompletionResume *resume; int rejected; } subscription;
    } as;
};

_Static_assert(offsetof(MlfObj, tag) == 0 && offsetof(MlfObj, flags) == 1 &&
               offsetof(MlfObj, aux) == 2 && offsetof(MlfObj, pad0) == 4 &&
               offsetof(MlfObj, as) == 8 && sizeof(MlfObj) == 32,
               "ABI v10 unified 8-byte header layout mismatch");
_Static_assert(offsetof(MlfObj, as.small_table) +
               sizeof(((MlfObj *)0)->as.small_table) <= sizeof(MlfObj),
               "inline small_table header fits within 32-byte MlfObj");
_Static_assert(offsetof(WideConstructor, header) == 0 &&
               offsetof(WideConstructor, count) == 8 &&
               offsetof(WideConstructor, fields) == 16,
               "ABI v10 WideConstructor layout mismatch");

static inline uint64_t mlf_pack_obj_header(Tag tag, uint16_t aux) {
    return (uint64_t)(uint8_t)tag | ((uint64_t)aux << 16);
}
static inline uint64_t mlf_pack_ctor_header(Tag tag, uint8_t arity_byte, uint64_t identity) {
    return (uint64_t)(uint8_t)tag
         | ((uint64_t)arity_byte << 8)
         | (identity << 16);
}
static inline uint64_t mlf_ctor_identity_from_w0(uint64_t w0) {
    return w0 >> 16;
}
static inline uint8_t mlf_packed_ctor_arity_from_w0(uint64_t w0) {
    return (uint8_t)(w0 >> 8);
}
static inline MlfValue **ctor_fields_ptr(MlfObj *o) {
    return (MlfValue **)((char *)o + 8);
}
static inline MlfValue *const *ctor_fields_const(const MlfObj *o) {
    return (MlfValue *const *)((const char *)o + 8);
}
static inline MlfValue **compact_slots_ptr(MlfObj *o) {
    return (MlfValue **)((char *)o + 16);
}
static inline MlfValue *const *compact_slots_const(const MlfObj *o) {
    return (MlfValue *const *)((const char *)o + 16);
}

/* Opaque external handle (MlfValue *) vs internal raw header (MlfObj *) boundary.
 * Struct MlfValue is intentionally never defined so direct field dereference on
 * MlfValue * fails at compile time. ABI v9 enables canonical Bit-3 WHNF pointer
 * tagging (base + 8): any immediate (bits & 7 != 0) or WHNF heap object
 * (base + 8, bits & 15 == 8) satisfies (bits & 15) != 0, while NULL and deferred
 * objects (HOLE/BUSY/INDIRECT/THUNK/APPLICATION) have (bits & 15) == 0. */
extern int mlf_nursery_verify;
MLF_NOINLINE void mlf_rt_verify_tag_whnf(const MlfObj *o, const char *who);
MLF_NOINLINE void mlf_rt_verify_tag_deferred(const MlfObj *o);
static inline int is_immediate(const MlfValue *v) { return ((uintptr_t)v & 7u) != 0u; }
static inline int is_whnf_fast(const MlfValue *v) { return ((uintptr_t)v & 15u) != 0u; }
static inline MlfObj *mlf_untag(MlfValue *v) {
    return (MlfObj *)((char *)v - ((uintptr_t)v & 8u));
}
static inline const MlfObj *mlf_untag_const(const MlfValue *v) {
    return (const MlfObj *)((const char *)v - ((uintptr_t)v & 8u));
}
static inline MlfValue *mlf_tag_whnf(MlfObj *o) {
    if (MLF_UNLIKELY(mlf_nursery_verify >= 1)) {
        mlf_rt_verify_tag_whnf(o, "mlf_tag_whnf");
    }
    return (MlfValue *)((char *)o + 8);
}
static inline MlfValue *mlf_tag_whnf_const(const MlfObj *o) {
    if (MLF_UNLIKELY(mlf_nursery_verify >= 1)) {
        mlf_rt_verify_tag_whnf(o, "mlf_tag_whnf_const");
    }
    return (MlfValue *)(uintptr_t)((const char *)o + 8);
}
static inline MlfValue *mlf_tag_deferred(MlfObj *o) {
    if (MLF_UNLIKELY(mlf_nursery_verify >= 1)) {
        mlf_rt_verify_tag_deferred(o);
    }
    return (MlfValue *)o;
}

#define MLF_STACK_INLINE_CAP 16
typedef struct Stack {
    MlfValue **items;
    size_t count, capacity;
    struct Stack *next;
    MlfValue *inline_items[MLF_STACK_INLINE_CAP];
} Stack;

#define SMALL_MIN (-(INT64_C(1) << 62))
#define SMALL_MAX ((INT64_C(1) << 62) - 1)
static inline int small_integer(const MlfValue *p) { return ((uintptr_t)p & 1) != 0; }
static inline int64_t small_value(const MlfValue *p) { return (int64_t)(intptr_t)p >> 1; }
static inline MlfValue *small(int64_t n) { return (MlfValue *)(uintptr_t)(((uint64_t)n << 1) | 1); }

/* Core -> Sys strong boundary (implemented by mlf_runtime_sys.c or mlf_runtime_sys_stub.c). */
void mlf_sys_cleanup(void);
#if defined(MLF_RUNTIME_SINGLE_TU) && !defined(MLF_RUNTIME_EXTERNAL_SYS)
static
#endif
MlfValue *mlf_sys_exec_byte_op(Primitive p, MlfValue *a, MlfValue *b, MlfValue *c);
void mlf_sys_trace_completion(void *ptr, uint32_t ckind);
int mlf_sys_run_async_action(MlfObj *operation, Stack *continuations,
                             MlfValue **current, MlfValue **result);
MlfValue *mlf_sys_finish_async_frame(MlfValue *scope_val);
MlfValue *mlf_sys_run_crc32(MlfObj *operation);
int mlf_sys_run_action(MlfObj *operation, MlfValue **result);

/* Sys -> Core strong internal helpers (implemented by mlf_runtime_core.c). */
_Noreturn void mlf_rt_fail(const char *message);
void *mlf_rt_allocate(size_t size);
void *mlf_rt_allocate_raw_uninit(size_t size);
MlfObj *mlf_rt_value(Tag tag);
MlfObj *mlf_rt_expect(MlfValue *entry, Tag tag);
MlfValue *mlf_rt_expect_value(MlfValue *entry, Tag tag);
int64_t mlf_rt_unbox_integer(MlfValue *entry);
uint64_t mlf_rt_bounded_integer(MlfValue *entry, uint64_t limit, const char *error);
int mlf_rt_valid_utf8(const unsigned char *bytes, size_t length);
const char *mlf_rt_file_path(MlfValue *entry);
MlfValue *mlf_rt_io_frame(Tag tag, MlfValue *payload);
void mlf_rt_stack_push(Stack *stack, MlfValue *item);
void mlf_rt_old_mark_val(const MlfValue *v);
void mlf_rt_old_mark_completion_ptr(const void *ptr);

#endif
