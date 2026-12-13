#if !defined(MLF_RUNTIME_H)
#define MLF_RUNTIME_H

#include <stdint.h>
#include <stddef.h>

/* Compact 64-bit BDWGC ABI. Low bits encode immediate integers, booleans
 * and nullary constructors. Heap value tags start at byte 0; payloads at
 * byte 8, packed fields at byte 16, wide fields at byte 24 and environment
 * slots at byte 8. The boundary includes signed Int64, GMP Integer, unit
 * tag 1, tuple arities 2..64, stack frames and evidence, and primitive IDs
 * 0..137. Generated modules require this exact symbol. */
void mlf_require_runtime_v9_abi(void);
void mlf_register_roots(void *low, void *high);

typedef struct MlfValue MlfValue;
typedef struct MlfEnv MlfEnv;
typedef MlfValue *(*MlfCode)(MlfEnv *, MlfValue *);
typedef MlfValue *(*MlfMultiCode2)(MlfEnv *, MlfValue *, MlfValue *);
typedef MlfValue *(*MlfMultiCode3)(MlfEnv *, MlfValue *, MlfValue *, MlfValue *);
typedef MlfValue *(*MlfMultiCode4)(MlfEnv *, MlfValue *, MlfValue *, MlfValue *, MlfValue *);
typedef struct MlfMultiDesc {
    uint64_t arity;
    union {
        MlfMultiCode2 enter2;
        MlfMultiCode3 enter3;
        MlfMultiCode4 enter4;
    } enter;
} MlfMultiDesc;
/* Generic PAP descriptor used when CLOSURE_MULTI.code == NULL (ABI v9 compatible).
 * header encodes total_args (1..16) in bits 0..7 and strict_len (0..16) in bits 8..15.
 * strict_order_packed stores up to 16 4-bit indices into combined [captures..., params...]. */
#define MLF_PAP_MAX_ARGS 16u
#define MLF_PAP_HEADER(total, strict_len) \
    (((uint64_t)(uint8_t)(total)) | (((uint64_t)(uint8_t)(strict_len)) << 8u))
typedef struct MlfPapDesc {
    uint64_t header;
    void *worker;
    uint64_t strict_order_packed;
} MlfPapDesc;
typedef struct MlfRoots {
    struct MlfRoots *previous;
    uint64_t count;
    MlfValue **values;
} MlfRoots;

void mlf_roots_enter(MlfRoots *frame, uint64_t count, MlfValue **values);
void mlf_roots_leave(MlfRoots *frame);
void mlf_gc_check(uint64_t count, MlfValue **values);
void mlf_gc_collect(void);
uint64_t mlf_gc_major_count(void);
size_t mlf_gc_live_bytes(void);
size_t mlf_gc_mapped_bytes(void);
int mlf_gc_is_oldgen_active(void);
size_t mlf_gc_total_alloc_bytes(void);
size_t mlf_gc_configured_heap_bytes(void);
size_t mlf_gc_free_space_divisor(void);
void mlf_gc_set_max_heap_bytes(size_t bytes);
void *mlf_completion_alloc(uint32_t ckind, size_t size);
MlfValue *mlf_get_byte_line(void);
MlfValue *mlf_new_array(int64_t primitive, MlfValue *size, MlfValue *initial);
MlfValue *mlf_bytes_from_string(MlfValue *text);
MlfValue *mlf_put_bytes(MlfValue *array, MlfValue *offset, MlfValue *count);
MlfValue *mlf_new_int_table(void);

MlfEnv *mlf_env_new(uint64_t count);
void mlf_env_set(MlfEnv *env, uint64_t index, MlfValue *value);
MlfValue *mlf_env_get(MlfEnv *env, uint64_t index);
/* Private captures for a single-entry callback. The caller initializes every
 * slot before publishing the thunk. The callback loads, then clears its slots
 * before evaluating its body. Environment pointer: byte 16. */
MlfValue *mlf_thunk_new(MlfCode code, uint64_t count);
MlfValue *mlf_closure_new(MlfCode code, uint64_t count);
MlfValue *mlf_thunk(MlfCode code, MlfEnv *env);
MlfValue *mlf_closure(MlfCode code, MlfEnv *env);
MlfValue *mlf_closure_multi(MlfCode code, MlfEnv *env, const MlfMultiDesc *desc);
MlfValue *mlf_apply1(MlfValue *function, MlfValue *a0);
MlfValue *mlf_apply2(MlfValue *function, MlfValue *a0, MlfValue *a1);
MlfValue *mlf_apply3(MlfValue *function, MlfValue *a0, MlfValue *a1, MlfValue *a2);
MlfValue *mlf_apply4(MlfValue *function, MlfValue *a0, MlfValue *a1, MlfValue *a2, MlfValue *a3);
MlfValue *mlf_native_io(MlfCode code, MlfEnv *env);
MlfValue *mlf_native_io_value(MlfCode code, MlfEnv *env);
MlfValue *mlf_peek(MlfValue *value);
_Noreturn void mlf_bounds_failure(void);
MlfValue *mlf_application(MlfValue *function, MlfValue *argument);
MlfValue *mlf_hole(void);
void mlf_fill(MlfValue *hole, MlfValue *value);
MlfValue *mlf_integer(const char *decimal);
MlfValue *mlf_double(double value);
double mlf_int_to_double(MlfValue *value);
uint8_t mlf_byte(MlfValue *value);
MlfValue *mlf_boolean(int64_t boolean);
MlfValue *mlf_string(const char *bytes, uint64_t length);
/* Join a canonical [String], forcing each head before its following tail.
 * Empty input yields an empty String; singleton input preserves the forced
 * String value. Multi-fragment output uses one checked final byte buffer. */
MlfValue *mlf_concat_string_list(MlfValue *pieces);
MlfValue *mlf_pack_string_fields(MlfValue *fields);
/* Checked Unicode-scalar operations. Compact generated code may use the ASCII
 * sentinel only after evaluating operands, checking a tagged small index and
 * checking its unsigned bounds against the string's byte length. All other
 * cases, including an uninitialized index cache, use these checked helpers. */
MlfValue *mlf_string_length(MlfValue *text);
MlfValue *mlf_string_utf8_length(MlfValue *text);
MlfValue *mlf_string_code_at(MlfValue *text, MlfValue *index);
extern size_t mlf_ascii_string_indices;
MlfValue *mlf_primitive(int64_t primitive);
MlfValue *mlf_constructor(int64_t tag, int64_t arity);
MlfValue *mlf_constructor1(int64_t tag, MlfValue *a);
MlfValue *mlf_constructor2(int64_t tag, MlfValue *a, MlfValue *b);
/* Construct a saturated data value from a fully initialized environment.
 * Fields remain lazy. The caller must not write the environment afterwards. */
MlfValue *mlf_constructor_fields(int64_t tag, MlfEnv *fields);
/* Allocate a saturated constructor of arity >= 3 with cleared field slots.
 * Generated code initializes every slot through the documented layout before
 * exposing the value. Field initialization must not evaluate the fields. */
MlfValue *mlf_constructor_new(int64_t tag, uint64_t count);
MlfValue *mlf_force(MlfValue *value);
MlfValue *mlf_add_int(MlfValue *a, MlfValue *b);
MlfValue *mlf_sub_int(MlfValue *a, MlfValue *b);
MlfValue *mlf_eq_int(MlfValue *a, MlfValue *b);
MlfValue *mlf_lt_int(MlfValue *a, MlfValue *b);
int64_t mlf_truth(MlfValue *value);
MlfValue *mlf_read_int_table(MlfValue *table, MlfValue *key);
MlfValue *mlf_write_int_table(MlfValue *table, MlfValue *key, MlfValue *entry);
/* Native-region ABI: all three operands have checked types and are values. */
MlfValue *mlf_add_int_table(MlfValue *table, MlfValue *key, MlfValue *delta);
/* Execution-only ST helpers. Array elements and executor results stay lazy;
 * the enclosing checked runST expression forces only its final result. These
 * functions never perform the ordinary collector's explicit IO-boundary GC. */
MlfValue *mlf_execute_st_lazy(MlfValue *action);
MlfValue *mlf_st_new_array(MlfValue *size, MlfValue *initial);
MlfValue *mlf_st_read_array(MlfValue *array, MlfValue *index);
MlfValue *mlf_st_write_array(MlfValue *array, MlfValue *index, MlfValue *entry);
MlfValue *mlf_st_length_array(MlfValue *array);
MlfValue *mlf_st_freeze_array(MlfValue *array);
MlfValue *mlf_prim1(int64_t primitive, MlfValue *a);
MlfValue *mlf_prim2(int64_t primitive, MlfValue *a, MlfValue *b);
MlfValue *mlf_prim3(int64_t primitive, MlfValue *a, MlfValue *b, MlfValue *c);
int64_t mlf_tag(MlfValue *value);
MlfValue *mlf_field(MlfValue *value, uint64_t index);
_Noreturn void mlf_match_failure(void);
void mlf_set_args(int32_t argc, char **argv);
int32_t mlf_run(MlfValue *root, int64_t is_io);

/* Slow-path allocator for generated constructors (oversized, nursery refill,
 * or audit/disabled-nursery builds). */
void *mlf_constructor_allocate(int64_t identity, uint64_t count);

/* Bartlett block-structured bump nursery bounds, fast allocation state, and
 * cold write-barrier slow path shared with generated LLVM code. */
typedef struct MlfNurseryFast {
    char *cursor;
    char *limit;
    char *block_start;
    uint64_t *start_bits;
} MlfNurseryFast;
extern MlfNurseryFast mlf_nursery_fast;
extern uintptr_t mlf_nursery_base;
extern uintptr_t mlf_nursery_span;
void mlf_wb_slot_slow(void *owner, MlfValue **slot, MlfValue *val);

#endif
