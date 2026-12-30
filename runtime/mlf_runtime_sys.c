/* System runtime: process supervision, async completion scopes & timers,
 * OS/filesystem/file-lock/process primitives, and SHA-256/CRC32 digests. */
#include "mlf_runtime_internal.h"
#include <errno.h>
#include <inttypes.h>
#include <limits.h>
#include <sys/stat.h>
#include <unistd.h>
#if !defined(_WIN32)
#include <time.h>
#endif
#if defined(_WIN32)
#include "mlf_windows.h"
#endif
#if defined(__APPLE__)
#include <mach-o/dyld.h>
#endif

/* Define MLF_RUNTIME_EXTERNAL_PROCESS_SUPERVISOR when linking a separately
 * compiled mlf_process_supervisor.c. The default embeds the same implementation. */
#if !defined(MLF_RUNTIME_EXTERNAL_PROCESS_SUPERVISOR)
#define MLF_PROCESS_SUPERVISOR_IMPLEMENTATION
#endif
#include "mlf_process_supervisor.h"
#include "mlf_completion.h"
_Static_assert(sizeof(MlfCompletionStatus) == sizeof(int), "completion status ABI");

#if !defined(MLF_RUNTIME_SINGLE_TU)
static inline _Noreturn void fail(const char *message) { mlf_rt_fail(message); }
static inline void *allocate(size_t size) { return mlf_rt_allocate(size); }
static inline void *allocate_raw_uninit(size_t size) { return mlf_rt_allocate_raw_uninit(size); }
static inline MlfObj *value(Tag tag) { return mlf_rt_value(tag); }
static inline MlfObj *expect(MlfValue *entry, Tag tag) { return mlf_rt_expect(entry, tag); }
static inline MlfValue *expect_value(MlfValue *entry, Tag tag) { return mlf_rt_expect_value(entry, tag); }
static inline int64_t unbox_integer(MlfValue *entry) { return mlf_rt_unbox_integer(entry); }
static inline uint64_t bounded_integer(MlfValue *entry, uint64_t limit, const char *error) {
    return mlf_rt_bounded_integer(entry, limit, error);
}
static inline int valid_utf8(const unsigned char *bytes, size_t length) { return mlf_rt_valid_utf8(bytes, length); }
static inline const char *file_path(MlfValue *entry) { return mlf_rt_file_path(entry); }
static inline MlfValue *io_frame(Tag tag, MlfValue *payload) { return mlf_rt_io_frame(tag, payload); }
static inline void push(Stack *stack, MlfValue *item) { mlf_rt_stack_push(stack, item); }
#endif

#include "mlf_byte_file.h"
#include "mlf_gpu_metal.h"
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

void mlf_sys_cleanup(void) {
    mlf_gpu_cleanup();
    mlf_bytes_cleanup();
    mlf_process_shutdown();
    mlf_process_binding_clear();
}

void mlf_sys_trace_completion(void *ptr, uint32_t ckind) {
    if (ckind == MLF_CKIND_SCOPE) {
        MlfCompletionScope *s = (MlfCompletionScope *)ptr;
        mlf_rt_old_mark_completion_ptr(s->all_cells);
        mlf_rt_old_mark_completion_ptr(s->all_callbacks);
        mlf_rt_old_mark_completion_ptr(s->ready_head);
        mlf_rt_old_mark_completion_ptr(s->ready_tail);
        mlf_rt_old_mark_completion_ptr(s->timer_head);
        mlf_rt_old_mark_completion_ptr(s->timer_tail);
    } else if (ckind == MLF_CKIND_CELL) {
        MlfCompletion *c = (MlfCompletion *)ptr;
        mlf_rt_old_mark_completion_ptr(c->owner);
        mlf_rt_old_mark_completion_ptr(c->next);
        mlf_rt_old_mark_val(c->result);
        mlf_rt_old_mark_completion_ptr(c->waiting_head);
        mlf_rt_old_mark_completion_ptr(c->waiting_tail);
    } else if (ckind == MLF_CKIND_RESUME) {
        MlfCompletionResume *r = (MlfCompletionResume *)ptr;
        mlf_rt_old_mark_completion_ptr(r->owner);
        mlf_rt_old_mark_completion_ptr(r->cell);
        mlf_rt_old_mark_val(r->continuation);
        mlf_rt_old_mark_val(r->result);
        mlf_rt_old_mark_completion_ptr(r->all_prev);
        mlf_rt_old_mark_completion_ptr(r->all_next);
        mlf_rt_old_mark_completion_ptr(r->wait_prev);
        mlf_rt_old_mark_completion_ptr(r->wait_next);
    }
}

MlfValue *mlf_sys_finish_async_frame(MlfValue *scope_val) {
    expect(scope_val, ASYNC_SCOPE)->as.async_scope->dispatching = 0;
    return small(MLF_COMPLETION_OK);
}

int mlf_sys_run_async_action(MlfObj *operation, Stack *continuations,
                             MlfValue **current, MlfValue **out_result) {
    MlfValue *result = NULL;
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
                *current = status == MLF_COMPLETION_OK
                    ? mlf_application(mlf_env_get(arguments, 1), async_cell_value(cell))
                    : mlf_env_get(arguments, 2);
                return 1;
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
                *current = status == MLF_COMPLETION_OK
                    ? mlf_application(mlf_env_get(arguments, 1), payload)
                    : mlf_env_get(arguments, 2);
                return 1;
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
                push(continuations, io_frame(IO_ASYNC_FINISH_FRAME, a));
                *current = is_action ? callback : mlf_application(callback, payload);
                return 1;
            }
            default: fail("invalid async action");
            }
    *out_result = result;
    return 0;
}

MlfValue *mlf_sys_run_crc32(MlfObj *operation) {
    return byte_array_crc32(operation->as.array_write.array,
                            operation->as.array_write.index,
                            operation->as.array_write.entry);
}

/* Only the operands in r[] cross a force/allocation. Take raw borrows after
 * the last force and finish with them before allocating the IO result. */
MlfValue *mlf_sys_exec_byte_op(Primitive p, MlfValue *a, MlfValue *b, MlfValue *c) {
    MlfValue *r[8] = {a, b, c, NULL, NULL, NULL, NULL, NULL};
    MlfRoots frame;
    mlf_roots_enter(&frame, 8, r);
    const char *error = "";
    int64_t h, x, y, out = 0, size = 0, img_w = 0, img_h = 0;
    double gpu_ms = 0.0;
    unsigned char *owned = NULL;
    size_t length = 0;
    char hex[65];
    MlfObj *obj;
    switch (p) {
    case OPEN_BYTE_READER_OR_ERROR:
        r[0] = expect_value(r[0], STRING);
        x = unbox_integer(r[1]);
        obj = mlf_untag(r[0]);
        error = mlf_bytes_reader(obj->as.string.bytes, obj->as.string.length, x, &out, &size);
        r[3] = mlf_box_int64(size);
        r[4] = mlf_constructor2(4, small(out), r[3]);
        break;
    case OPEN_BYTE_WRITER_OR_ERROR:
        obj = expect(r[0], STRING);
        error = mlf_bytes_writer(obj->as.string.bytes, obj->as.string.length, &out);
        r[4] = small(out);
        break;
    case READ_BYTE_RANGE_OR_ERROR:
        h = unbox_integer(r[0]);
        x = unbox_integer(r[1]);
        y = unbox_integer(r[2]);
        error = mlf_bytes_range(h, x, y, &owned, &length);
        break;
    case CLOSE_BYTE_HANDLE_OR_ERROR:
        error = mlf_bytes_close(unbox_integer(r[0]));
        break;
    case SHA256_START_OR_ERROR:
        error = mlf_bytes_sha_start(&out);
        r[4] = small(out);
        break;
    case SHA256_FINISH_OR_ERROR:
        error = mlf_bytes_sha_finish(unbox_integer(r[0]), hex);
        r[4] = mlf_string(hex, strlen(hex));
        break;
    case SHA256_ABORT:
        mlf_bytes_sha_abort(unbox_integer(r[0]));
        break;
    case NEW_BYTE_BUF_OR_ERROR:
        x = unbox_integer(r[0]);
        y = unbox_integer(r[1]);
        error = mlf_bytes_new_buffer(x, y, &out);
        r[4] = small(out);
        break;
    case BYTE_BUF_LENGTH_OR_ERROR:
        error = mlf_bytes_length(unbox_integer(r[0]), &out);
        r[4] = small(out);
        break;
    case BYTE_BUF_FINISH_OR_ERROR:
        error = mlf_bytes_finish(unbox_integer(r[0]), &owned, &length);
        break;
    case BYTE_BUF_ABORT:
        mlf_bytes_abort(unbox_integer(r[0]));
        break;
    case BYTE_BUF_PUT_UTF8:
        h = unbox_integer(r[0]);
        obj = expect(r[1], STRING);
        mlf_bytes_utf8(h, obj->as.string.bytes, obj->as.string.length);
        break;
    case BYTE_BUF_PUT_U8:
    case BYTE_BUF_PUT_VAR_INT:
    case WRITE_BYTE_BUF_OR_ERROR:
    case SHA256_FEED_BYTE_BUF_OR_ERROR:
        h = unbox_integer(r[0]);
        x = unbox_integer(r[1]);
        if (p == BYTE_BUF_PUT_U8) mlf_bytes_u8(h, x);
        else if (p == BYTE_BUF_PUT_VAR_INT) mlf_bytes_varint(h, x);
        else if (p == WRITE_BYTE_BUF_OR_ERROR) error = mlf_bytes_write_buffer(h, x);
        else error = mlf_bytes_feed_buffer(h, x);
        break;
    case WRITE_BYTE_SLICE_OR_ERROR:
    case SHA256_FEED_OR_ERROR:
    case BYTE_BUF_PUT_SLICE: {
        h = unbox_integer(r[0]);
        r[1] = expect_value(r[1], BYTE_ARRAY);
        x = unbox_integer(mlf_field(r[2], 0));
        y = unbox_integer(mlf_field(r[2], 1));
        obj = mlf_untag(r[1]);
        unsigned char *data = obj->as.byte_array.cells;
        size_t n = obj->as.byte_array.length;
        if (p == WRITE_BYTE_SLICE_OR_ERROR) error = mlf_bytes_write(h, data, n, x, y);
        else if (p == SHA256_FEED_OR_ERROR) error = mlf_bytes_feed(h, data, n, x, y);
        else mlf_bytes_append(h, data, n, x, y);
        break;
    }
    case COPY_BYTE_ARRAY_SLICE_OR_ERROR: {
        r[3] = expect_value(mlf_field(r[0], 0), BYTE_ARRAY);
        x = unbox_integer(mlf_field(r[0], 1));
        r[4] = expect_value(mlf_field(r[1], 0), BYTE_ARRAY);
        y = unbox_integer(mlf_field(r[1], 1));
        int64_t count = unbox_integer(r[2]);
        MlfObj *dst = mlf_untag(r[3]), *src = mlf_untag(r[4]);
        error = mlf_bytes_copy(dst->as.byte_array.cells, dst->as.byte_array.length, x,
                               src->as.byte_array.cells, src->as.byte_array.length, y, count);
        r[4] = NULL;
        break;
    }
    case GPU_DEVICE_NEW_OR_ERROR:
        x = unbox_integer(r[0]);
        error = mlf_gpu_device_new(x, &out);
        r[4] = mlf_box_int64(out);
        break;
    case GPU_BUFFER_OR_ERROR: {
        h = unbox_integer(mlf_field(r[0], 0));
        x = unbox_integer(mlf_field(r[0], 1));
        r[3] = expect_value(mlf_field(r[1], 0), BYTE_ARRAY);
        y = unbox_integer(mlf_field(r[1], 1));
        int64_t blen = unbox_integer(r[2]);
        MlfObj *arr = mlf_untag(r[3]);
        error = mlf_gpu_buffer(h, x, arr->as.byte_array.cells, arr->as.byte_array.length, y, blen, &out);
        r[4] = mlf_box_int64(out);
        break;
    }
    case GPU_TEXTURE_OR_ERROR: {
        h = unbox_integer(mlf_field(r[0], 0));
        int64_t slot = unbox_integer(mlf_field(r[0], 1));
        r[6] = mlf_field(r[1], 0);
        int64_t tw = unbox_integer(mlf_field(r[6], 0));
        int64_t th = unbox_integer(mlf_field(r[6], 1));
        r[6] = mlf_field(r[1], 1);
        int64_t td = unbox_integer(mlf_field(r[6], 0));
        int64_t tfmt = unbox_integer(mlf_field(r[6], 1));
        r[3] = expect_value(mlf_field(r[2], 0), BYTE_ARRAY);
        int64_t toff = unbox_integer(mlf_field(r[2], 1));
        MlfObj *arr = mlf_untag(r[3]);
        error = mlf_gpu_texture(h, slot, tw, th, td, tfmt,
                                arr->as.byte_array.cells, arr->as.byte_array.length, toff, &out);
        r[4] = mlf_box_int64(out);
        break;
    }
    case GPU_PIPELINE_OR_ERROR: {
        h = unbox_integer(r[0]);
        r[1] = expect_value(r[1], STRING);
        r[2] = expect_value(r[2], STRING);
        MlfObj *msl = mlf_untag(r[1]), *ent = mlf_untag(r[2]);
        error = mlf_gpu_pipeline(h, msl->as.string.bytes, msl->as.string.length,
                                 ent->as.string.bytes, ent->as.string.length, &out);
        r[4] = mlf_box_int64(out);
        break;
    }
    case GPU_SUBMIT_GRAPH_OR_ERROR: {
        h = unbox_integer(r[0]);
        r[1] = expect_value(r[1], BYTE_ARRAY);
        x = unbox_integer(r[2]);
        MlfObj *arr = mlf_untag(r[1]);
        error = mlf_gpu_submit_graph(h, arr->as.byte_array.cells, arr->as.byte_array.length, x, &gpu_ms);
        r[4] = mlf_double(gpu_ms);
        break;
    }
    case GPU_RELEASE_OR_ERROR:
        h = unbox_integer(r[0]);
        x = unbox_integer(r[1]);
        error = mlf_gpu_release(h, x);
        break;
    case DECODE_IMAGE_RGBA_OR_ERROR: {
        r[3] = expect_value(mlf_field(r[0], 0), BYTE_ARRAY);
        r[6] = mlf_field(r[0], 1);
        x = unbox_integer(mlf_field(r[6], 0));
        y = unbox_integer(mlf_field(r[6], 1));
        int64_t tfmt = unbox_integer(r[1]);
        MlfObj *arr = mlf_untag(r[3]);
        error = mlf_gpu_decode_image_rgba(
            arr->as.byte_array.cells, arr->as.byte_array.length, x, y, tfmt,
            &img_w, &img_h, &owned, &length);
        break;
    }
    default: fail("invalid byte IO operation");
    }

    if (p == READ_BYTE_RANGE_OR_ERROR || p == BYTE_BUF_FINISH_OR_ERROR) {
        r[4] = mlf_tag_whnf(value(BYTE_ARRAY));
        unsigned char *cells = allocate_raw_uninit(length ? length : 1);
        if (length) memcpy(cells, owned, length);
        else cells[0] = 0;
        free(owned);
        obj = mlf_untag(r[4]);
        obj->as.byte_array.cells = cells;
        obj->as.byte_array.length = length;
    } else if (p == DECODE_IMAGE_RGBA_OR_ERROR) {
        r[3] = mlf_tag_whnf(value(BYTE_ARRAY));
        unsigned char *cells = allocate_raw_uninit(length ? length : 1);
        if (length && owned) memcpy(cells, owned, length);
        else cells[0] = 0;
        free(owned);
        obj = mlf_untag(r[3]);
        obj->as.byte_array.cells = cells;
        obj->as.byte_array.length = length;
        r[6] = mlf_box_int64(img_w);
        r[7] = mlf_box_int64(img_h);
        r[6] = mlf_constructor2(4, r[6], r[7]);
        r[4] = mlf_constructor2(4, r[6], r[3]);
    }
    MlfValue *result;
    if (p == SHA256_ABORT || p == BYTE_BUF_ABORT ||
        (p >= BYTE_BUF_PUT_U8 && p <= BYTE_BUF_PUT_SLICE))
        result = mlf_constructor(1, 0);
    else {
        r[5] = mlf_string(error, strlen(error));
        result = r[4] ? mlf_constructor2(4, r[5], r[4]) : r[5];
    }
    mlf_roots_leave(&frame);
    return result;
}

int mlf_sys_run_action(MlfObj *operation, MlfValue **out_result) {
    Primitive p = operation->tag == IO_ACTION3 ? (Primitive)operation->aux : operation->as.action.operation;
    if ((p >= OPEN_BYTE_READER_OR_ERROR && p <= COPY_BYTE_ARRAY_SLICE_OR_ERROR) ||
        (p >= GPU_DEVICE_NEW_OR_ERROR && p <= DECODE_IMAGE_RGBA_OR_ERROR)) {
        if (operation->tag == IO_ACTION3)
            *out_result = mlf_sys_exec_byte_op(p, operation->as.array_write.array,
                                               operation->as.array_write.index, operation->as.array_write.entry);
        else
            *out_result = mlf_sys_exec_byte_op(p, operation->as.action.first, operation->as.action.second, NULL);
        return 1;
    }
    if (operation->tag == IO_ACTION3) return 0;
    MlfValue *result = NULL;
    switch (operation->as.action.operation) {
    case BYTE_ARRAY_DIGEST: result = byte_array_digest(operation->as.action.first); break;
    case READ_BYTE_FILE_OR_ERROR:
        result = read_byte_file_or_error(operation->as.action.first, operation->as.action.second); break;
    case WRITE_BYTE_FILE_OR_ERROR:
        result = write_byte_file_or_error(operation->as.action.first, operation->as.action.second); break;
    case READ_FILE: result = read_file(operation->as.action.first); break;
    case WRITE_FILE:
        write_file(operation->as.action.first, operation->as.action.second);
        result = mlf_constructor(1, 0); break;
    case FILE_EXISTS: result = file_exists(operation->as.action.first); break;
    case CANONICAL_PATH: result = canonical_path(operation->as.action.first); break;
    case GET_EXECUTABLE_PATH: result = executable_path(); break;
    case GET_ENV: result = os_getEnv(operation->as.action.first); break;
    case SET_ENV: result = os_setEnv(operation->as.action.first, operation->as.action.second); break;
    case UNSET_ENV: result = os_unsetEnv(operation->as.action.first); break;
    case RUN_PROCESS: result = os_runProcess(operation->as.action.first, operation->as.action.second); break;
    case LIST_DIRECTORY: result = os_listDirectory(operation->as.action.first); break;
    case DIRECTORY_EXISTS: result = os_directoryExists(operation->as.action.first); break;
    case FILE_DIGEST: result = os_fileDigest(operation->as.action.first); break;
    case ACQUIRE_FILE_LOCK: result = os_acquireFileLock(operation->as.action.first); break;
    case RELEASE_FILE_LOCK: result = os_releaseFileLock(operation->as.action.first); break;
    case PROCESS_SUPERVISOR: result = mlf_process_request(operation->as.action.first); break;
    default: return 0;
    }
    *out_result = result;
    return 1;
}
