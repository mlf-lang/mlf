/* Shared raw-byte transport, no language values or UTF-8 content conversion.
 * Included after each host's UTF-8 filename fopen adapter. Caller owns output.
 * Empty diagnostic is success. Failures discard partial reads. */
#ifndef MLF_BYTE_FILE_H
#define MLF_BYTE_FILE_H
/* Once a file outgrows the small buffer, its observed length can save the
 * intervening reallocations. The stream and byte limit still determine EOF. */
static size_t mlf_byte_file_capacity(FILE *file, size_t minimum, size_t limit) {
#if defined(_WIN32)
    struct _stat64 st;
    if (_fstat64(_fileno(file), &st) || (st.st_mode & _S_IFMT) != _S_IFREG)
        return minimum;
#else
    struct stat st;
    if (fstat(fileno(file), &st) || !S_ISREG(st.st_mode))
        return minimum;
#endif
    if (st.st_size <= 0 || (uint64_t)st.st_size > limit || (uint64_t)st.st_size <= minimum)
        return minimum;
    return (size_t)st.st_size;
}
static const char *mlf_byte_file_read(const char *path, size_t path_length,
                                    int64_t limit, unsigned char **output, size_t *length) {
    *output = NULL; *length = 0;
    if (memchr(path, 0, path_length)) return "file path contains NUL";
    if (limit < 0 || (uint64_t)limit > INT64_MAX / 8 || (uint64_t)limit > SIZE_MAX)
        return "invalid byte file limit";
    FILE *file = fopen(path, "rb");
    if (!file) return "IO error: byte file read failed";
    size_t cap = (uint64_t)limit < 4096 ? (size_t)limit : 4096, used = 0;
    unsigned char *buffer = malloc(cap ? cap : 1);
    const char *error = "";
    if (!buffer) { fclose(file); return "out of memory"; }
    for (;;) {
        if (used == cap) {
            int next = fgetc(file);
            if (next == EOF) { if (ferror(file)) error = "IO error: byte file read failed"; break; }
            if (used == (size_t)limit) { error = "byte file exceeds limit"; break; }
            size_t remaining = (size_t)limit - cap;
            size_t growth = cap ? cap : 1;
            if (growth > remaining) growth = remaining;
            size_t next_cap = cap + growth;
            size_t requested = cap == 4096 ? mlf_byte_file_capacity(file, next_cap, (size_t)limit) : next_cap;
            unsigned char *larger = realloc(buffer, requested);
            if (!larger && requested != next_cap) {
                requested = next_cap;
                larger = realloc(buffer, requested);
            }
            if (!larger) { error = "out of memory"; break; }
            buffer = larger; cap = requested; buffer[used++] = (unsigned char)next;
        }
        size_t n = fread(buffer + used, 1, cap - used, file);
        used += n;
        if (ferror(file)) { error = "IO error: byte file read failed"; break; }
        if (feof(file)) break;
    }
    if (fclose(file) && !*error) error = "IO error: byte file read failed";
    if (*error) { free(buffer); return error; }
    *output = buffer; *length = used; return "";
}
static const char *mlf_byte_file_write(const char *path, size_t path_length,
                                     const unsigned char *bytes, size_t length) {
    if (memchr(path, 0, path_length)) return "file path contains NUL";
    FILE *file = fopen(path, "wb");
    if (!file) return "IO error: byte file write failed";
    int failed = fwrite(bytes, 1, length, file) != length;
    if (fclose(file)) failed = 1;
    return failed ? "IO error: byte file write failed" : "";
}

/* The single native executor owns the table. Hosted GHC serializes access
 * with a C mutex. No pointer into a language heap lives here.
 * Feed takes (sha, buf), write takes (writer, buf). Both borrow the buffer.
 * Buffer puts preserve the first error and the preceding bytes. Length,
 * feed and write report that error. Only finish or abort releases the buffer.
 * A physical write error poisons the writer. Discard its file, which may
 * contain a prefix. Close and finish consume valid handles even on late
 * errors. Wrong-kind and stale handles leave the current owner untouched.
 * Abort is safe in exception cleanup, including repeated or invalid calls.
 * Copy only into caller-owned mutable arrays, never published immutable data. */
#include "mlf_build_runner_hash.h"
#ifndef _WIN32
#include <fcntl.h>
#endif
#ifndef MLF_BYTE_API
#define MLF_BYTE_API static inline
#endif

#ifndef MLF_BYTE_LOCK
#define MLF_BYTE_LOCK() ((void)0)
#endif
#ifndef MLF_BYTE_UNLOCK
#define MLF_BYTE_UNLOCK() ((void)0)
#endif

/* Each public operation acquires the table once. Keep early returns in
 * the private body so every exit unlocks, including allocation failures.
 * Only call another _unlocked body while holding the non-recursive lock. */
#define MLF_BYTE_RESULT(name, params, args)                        \
    static inline const char *name##_unlocked params;             \
    MLF_BYTE_API const char *name params {                        \
        MLF_BYTE_LOCK();                                          \
        const char *error = name##_unlocked args;                 \
        MLF_BYTE_UNLOCK();                                        \
        return error;                                             \
    }                                                             \
    static inline const char *name##_unlocked params
#define MLF_BYTE_ACTION(name, params, args)                        \
    static inline void name##_unlocked params;                    \
    MLF_BYTE_API void name params {                               \
        MLF_BYTE_LOCK();                                          \
        name##_unlocked args;                                     \
        MLF_BYTE_UNLOCK();                                        \
    }                                                             \
    static inline void name##_unlocked params

typedef enum {
    MLF_BYTE_READER = 1, MLF_BYTE_WRITER, MLF_BYTE_SHA, MLF_BYTE_BUFFER
} MlfByteKind;
#ifdef _WIN32
typedef HANDLE MlfByteFile;
#else
typedef int MlfByteFile;
#endif
typedef struct {
    unsigned char *data;
    size_t len, cap, hard_limit;
    const char *error;
} MlfByteBuf;
typedef struct {
    uint32_t gen, next;
    unsigned kind;
    union {
        struct { MlfByteFile file; int failed; int64_t size; } io;
        MlfSha256Ctx sha;
        MlfByteBuf buf;
    } as;
} MlfByteSlot;
typedef struct {
    MlfByteSlot *slots;
    uint32_t count, first_free;
} MlfByteHandleTable;
static MlfByteHandleTable mlf_byte_table;

static int64_t mlf_byte_token(const MlfByteSlot *slot) {
    return (int64_t)(((uint64_t)slot->kind << 48) | ((uint64_t)slot->gen << 16) |
                     (uint64_t)(slot - mlf_byte_table.slots));
}
static MlfByteSlot *mlf_byte_lookup(int64_t token, MlfByteKind kind) {
    uint32_t i = (uint16_t)token;
    if (i >= mlf_byte_table.count) return NULL;
    MlfByteSlot *slot = &mlf_byte_table.slots[i];
    return slot->kind == kind && token == mlf_byte_token(slot) ? slot : NULL;
}
static void mlf_byte_drop(MlfByteSlot *slot) {
    slot->kind = 0;
    if (++slot->gen == UINT32_MAX) return; /* retired, never on the free list */
    slot->next = mlf_byte_table.first_free;
    mlf_byte_table.first_free = (uint32_t)(slot - mlf_byte_table.slots);
}
#ifdef MLF_BYTE_HANDLE_TEST_HOOKS
static inline int64_t mlf_byte_last_generation(int64_t token, MlfByteKind kind) {
    MlfByteSlot *slot = mlf_byte_lookup(token, kind);
    if (!slot) return 0;
    slot->gen = UINT32_MAX - 1;
    return mlf_byte_token(slot);
}
#endif
static int mlf_byte_close_file(MlfByteFile file) {
#ifdef _WIN32
    return CloseHandle(file) != 0;
#else
    return close(file) == 0; /* A delayed write error still consumes the fd. */
#endif
}
static void mlf_bytes_cleanup_unlocked(void) {
    for (uint32_t i = 0; i < mlf_byte_table.count; ++i) {
        MlfByteSlot *slot = &mlf_byte_table.slots[i];
        if (!slot->kind) continue;
        if (slot->kind == MLF_BYTE_READER || slot->kind == MLF_BYTE_WRITER)
            (void)mlf_byte_close_file(slot->as.io.file);
        if (slot->kind == MLF_BYTE_BUFFER) free(slot->as.buf.data);
        mlf_byte_drop(slot);
    }
}
static void mlf_bytes_cleanup(void) {
    MLF_BYTE_LOCK();
    mlf_bytes_cleanup_unlocked();
    MLF_BYTE_UNLOCK();
}
/* mlf_run may return more than once. Preserve generations between runs. */
static void mlf_bytes_destroy(void) {
    MLF_BYTE_LOCK();
    mlf_bytes_cleanup_unlocked();
    free(mlf_byte_table.slots);
    mlf_byte_table = (MlfByteHandleTable){0};
    MLF_BYTE_UNLOCK();
}
static MlfByteSlot *mlf_byte_take(MlfByteKind kind) {
    MlfByteHandleTable *table = &mlf_byte_table;
    if (table->first_free == table->count) {
        if (table->count == 65536) return NULL;
        uint32_t count = table->count ? 2 * table->count : 16;
        MlfByteSlot *slots = realloc(table->slots, count * sizeof(*slots));
        if (!slots) return NULL;
        if (!table->count && atexit(mlf_bytes_destroy)) { free(slots); return NULL; }
        for (uint32_t i = table->count; i < count; ++i)
            slots[i] = (MlfByteSlot){.gen = 1, .next = i + 1};
        table->slots = slots;
        table->count = count;
    }
    MlfByteSlot *slot = &table->slots[table->first_free];
    table->first_free = slot->next;
    slot->kind = kind;
    return slot;
}

static int mlf_byte_bounds(uint64_t size, int64_t off, int64_t len) {
    return off >= 0 && len >= 0 && (uint64_t)off <= size && (uint64_t)len <= size - (uint64_t)off;
}
MLF_BYTE_API const char *mlf_bytes_copy(unsigned char *dst, size_t dn, int64_t i,
                                        const unsigned char *src, size_t sn, int64_t j, int64_t n) {
    if (!mlf_byte_bounds(dn, i, n) || !mlf_byte_bounds(sn, j, n)) return "invalid byte slice";
    if (n) memmove(dst + i, src + j, (size_t)n);
    return "";
}

#ifdef _WIN32
static HANDLE mlf_byte_open_file(const char *path, int reader) {
    wchar_t *wide = mlf_wide(path);
    if (!wide) return INVALID_HANDLE_VALUE;
    HANDLE file = CreateFileW(wide, reader ? GENERIC_READ : GENERIC_WRITE,
        reader ? FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE : 0,
        NULL, reader ? OPEN_EXISTING : CREATE_NEW, FILE_ATTRIBUTE_NORMAL, NULL);
    free(wide);
    return file;
}
#else
static int mlf_byte_open_file(const char *path, int reader) {
    /* Nonblocking open lets us reject a FIFO even without a peer. */
    int flags = reader ? O_RDONLY | O_NONBLOCK : O_WRONLY | O_CREAT | O_EXCL;
    int fd;
    do { fd = open(path, flags | O_CLOEXEC, 0600); } while (fd < 0 && errno == EINTR);
    return fd;
}
#endif
MLF_BYTE_RESULT(mlf_bytes_reader,
    (const char *path, size_t n, int64_t limit, int64_t *out, int64_t *size),
    (path, n, limit, out, size)) {
    *out = *size = 0;
    if (memchr(path, 0, n)) return "file path contains NUL";
    if (limit < 0) return "invalid byte file limit";
    MlfByteFile file = mlf_byte_open_file(path, 1);
#ifdef _WIN32
    if (file == INVALID_HANDLE_VALUE) return "cannot open byte reader";
    LARGE_INTEGER st;
    int64_t length = GetFileType(file) == FILE_TYPE_DISK && GetFileSizeEx(file, &st) ? st.QuadPart : -1;
#else
    if (file < 0) return "cannot open byte reader";
    struct stat st;
    int64_t length = !fstat(file, &st) && S_ISREG(st.st_mode) ? st.st_size : -1;
#endif
    if (length < 0 || length > limit) {
        (void)mlf_byte_close_file(file);
        return length < 0 ? "expected regular byte file" : "byte file exceeds limit";
    }
    MlfByteSlot *slot = mlf_byte_take(MLF_BYTE_READER);
    if (!slot) { (void)mlf_byte_close_file(file); return "no byte handle available"; }
    slot->as.io.file = file;
    slot->as.io.failed = 0;
    slot->as.io.size = length;
    *size = length;
    *out = mlf_byte_token(slot);
    return "";
}
MLF_BYTE_RESULT(mlf_bytes_writer, (const char *path, size_t n, int64_t *out), (path, n, out)) {
    *out = 0;
    if (memchr(path, 0, n)) return "file path contains NUL";
    MlfByteSlot *slot = mlf_byte_take(MLF_BYTE_WRITER);
    if (!slot) return "no byte handle available";
    MlfByteFile file = mlf_byte_open_file(path, 0);
#ifdef _WIN32
    if (file == INVALID_HANDLE_VALUE) {
#else
    if (file < 0) {
#endif
        mlf_byte_drop(slot);
        return "cannot create byte writer";
    }
    slot->as.io.file = file;
    slot->as.io.failed = 0;
    *out = mlf_byte_token(slot);
    return "";
}
MLF_BYTE_RESULT(mlf_bytes_close, (int64_t token), (token)) {
    MlfByteSlot *slot = mlf_byte_lookup(token, MLF_BYTE_READER);
    if (!slot) slot = mlf_byte_lookup(token, MLF_BYTE_WRITER);
    if (!slot) return "invalid byte file handle";
    int ok = mlf_byte_close_file(slot->as.io.file);
    int failed = slot->as.io.failed;
    mlf_byte_drop(slot);
    if (failed) return "byte file write failed";
    return ok ? "" : "byte file close failed";
}

MLF_BYTE_RESULT(mlf_bytes_range,
    (int64_t token, int64_t off, int64_t len, unsigned char **out, size_t *length),
    (token, off, len, out, length)) {
    *out = NULL; *length = 0;
    MlfByteSlot *slot = mlf_byte_lookup(token, MLF_BYTE_READER);
    if (!slot) return "invalid byte reader";
    if (!mlf_byte_bounds((uint64_t)slot->as.io.size, off, len) ||
        len > INT64_MAX / 8 || (uint64_t)len > SIZE_MAX) return "invalid byte range";
    if (!len) return "";
    unsigned char *bytes = malloc((size_t)len);
    if (!bytes) return "out of memory";
    for (size_t done = 0; done < (size_t)len;) {
        size_t n = (size_t)len - done;
        if (n > 1048576) n = 1048576;
#ifdef _WIN32
        uint64_t pos = (uint64_t)off + done;
        OVERLAPPED at = {0};
        at.Offset = (DWORD)pos;
        at.OffsetHigh = (DWORD)(pos >> 32);
        DWORD count;
        if (!ReadFile(slot->as.io.file, bytes + done, (DWORD)n, &count, &at) || !count) {
#else
        ssize_t count = pread(slot->as.io.file, bytes + done, n, (off_t)(off + (int64_t)done));
        if (count < 0 && errno == EINTR) continue;
        if (count <= 0) {
#endif
            free(bytes);
            return "short byte range read";
        }
        done += (size_t)count;
    }
    *out = bytes;
    *length = (size_t)len;
    return "";
}
MLF_BYTE_RESULT(mlf_bytes_write,
    (int64_t token, const unsigned char *bytes, size_t size, int64_t off, int64_t len),
    (token, bytes, size, off, len)) {
    MlfByteSlot *slot = mlf_byte_lookup(token, MLF_BYTE_WRITER);
    if (!slot) return "invalid byte writer";
    if (slot->as.io.failed) return "byte file write failed";
    if (!mlf_byte_bounds(size, off, len)) return "invalid byte slice";
    for (size_t done = 0; done < (size_t)len;) {
        size_t n = (size_t)len - done;
        if (n > 1048576) n = 1048576;
#ifdef _WIN32
        DWORD count;
        if (!WriteFile(slot->as.io.file, bytes + off + done, (DWORD)n, &count, NULL) || !count) {
#else
        ssize_t count = write(slot->as.io.file, bytes + off + done, n);
        if (count < 0 && errno == EINTR) continue;
        if (count <= 0) {
#endif
            slot->as.io.failed = 1;
            return "byte file write failed";
        }
        done += (size_t)count;
    }
    return "";
}

MLF_BYTE_RESULT(mlf_bytes_sha_start, (int64_t *out), (out)) {
    *out = 0;
    MlfByteSlot *slot = mlf_byte_take(MLF_BYTE_SHA);
    if (!slot) return "no byte handle available";
    mlf_sha256_init(&slot->as.sha);
    *out = mlf_byte_token(slot);
    return "";
}
MLF_BYTE_RESULT(mlf_bytes_feed,
    (int64_t token, const unsigned char *bytes, size_t size, int64_t off, int64_t len),
    (token, bytes, size, off, len)) {
    MlfByteSlot *slot = mlf_byte_lookup(token, MLF_BYTE_SHA);
    if (!slot) return "invalid SHA-256 handle";
    if (!mlf_byte_bounds(size, off, len)) return "invalid byte slice";
    if (len && !mlf_sha256_update(&slot->as.sha, bytes + off, (size_t)len)) return "SHA-256 update failed";
    return "";
}
MLF_BYTE_RESULT(mlf_bytes_sha_finish, (int64_t token, char hex[65]), (token, hex)) {
    hex[0] = 0;
    MlfByteSlot *slot = mlf_byte_lookup(token, MLF_BYTE_SHA);
    if (!slot) return "invalid SHA-256 handle";
    int ok = mlf_sha256_final(&slot->as.sha, hex);
    mlf_byte_drop(slot);
    return ok ? "" : "SHA-256 finish failed";
}
MLF_BYTE_ACTION(mlf_bytes_sha_abort, (int64_t token), (token)) {
    MlfByteSlot *slot = mlf_byte_lookup(token, MLF_BYTE_SHA);
    if (slot) mlf_byte_drop(slot);
}

MLF_BYTE_RESULT(mlf_bytes_new_buffer,
    (int64_t initial, int64_t limit, int64_t *out),
    (initial, limit, out)) {
    *out = 0;
    if (initial < 0 || initial > limit || limit > INT64_MAX / 8 || (uint64_t)limit > SIZE_MAX)
        return "invalid byte buffer capacity";
    MlfByteSlot *slot = mlf_byte_take(MLF_BYTE_BUFFER);
    if (!slot) return "no byte handle available";
    unsigned char *data = initial ? malloc((size_t)initial) : NULL;
    if (initial && !data) { mlf_byte_drop(slot); return "out of memory"; }
    slot->as.buf = (MlfByteBuf){data, 0, (size_t)initial, (size_t)limit, NULL};
    *out = mlf_byte_token(slot);
    return "";
}
static const char *mlf_byte_put(MlfByteBuf *buf, const void *bytes, size_t n) {
    if (n > buf->hard_limit - buf->len) return "byte buffer limit exceeded";
    if (!n) return NULL;
    size_t needed = buf->len + n;
    if (needed > buf->cap) {
        size_t cap = buf->cap ? buf->cap : 1;
        while (cap < needed)
            cap = cap > buf->hard_limit - cap ? buf->hard_limit : cap + cap;
        unsigned char *data = realloc(buf->data, cap);
        if (!data) return "out of memory";
        buf->data = data;
        buf->cap = cap;
    }
    memcpy(buf->data + buf->len, bytes, n);
    buf->len = needed;
    return NULL;
}
MLF_BYTE_ACTION(mlf_bytes_u8, (int64_t token, int64_t n), (token, n)) {
    MlfByteSlot *slot = mlf_byte_lookup(token, MLF_BYTE_BUFFER);
    if (!slot || slot->as.buf.error) return;
    if ((uint64_t)n > 255) { slot->as.buf.error = "invalid byte"; return; }
    unsigned char byte = (unsigned char)n;
    slot->as.buf.error = mlf_byte_put(&slot->as.buf, &byte, 1);
}
MLF_BYTE_ACTION(mlf_bytes_varint, (int64_t token, int64_t n), (token, n)) {
    MlfByteSlot *slot = mlf_byte_lookup(token, MLF_BYTE_BUFFER);
    if (!slot || slot->as.buf.error) return;
    if (n < 0) { slot->as.buf.error = "negative byte buffer varint"; return; }
    unsigned char encoded[9];
    size_t len = 0;
    while (n >= 128) {
        encoded[len++] = (unsigned char)((n & 127) | 128);
        n >>= 7;
    }
    encoded[len++] = (unsigned char)n;
    slot->as.buf.error = mlf_byte_put(&slot->as.buf, encoded, len);
}
MLF_BYTE_ACTION(mlf_bytes_utf8, (int64_t token, const char *bytes, size_t n), (token, bytes, n)) {
    MlfByteSlot *slot = mlf_byte_lookup(token, MLF_BYTE_BUFFER);
    if (!slot || slot->as.buf.error) return;
    slot->as.buf.error = mlf_byte_put(&slot->as.buf, bytes, n);
}
MLF_BYTE_ACTION(mlf_bytes_append,
    (int64_t token, const unsigned char *bytes, size_t size, int64_t off, int64_t len),
    (token, bytes, size, off, len)) {
    MlfByteSlot *slot = mlf_byte_lookup(token, MLF_BYTE_BUFFER);
    if (!slot || slot->as.buf.error) return;
    if (!mlf_byte_bounds(size, off, len)) { slot->as.buf.error = "invalid byte slice"; return; }
    if (len) slot->as.buf.error = mlf_byte_put(&slot->as.buf, bytes + off, (size_t)len);
}
MLF_BYTE_RESULT(mlf_bytes_length, (int64_t token, int64_t *length), (token, length)) {
    *length = 0;
    MlfByteSlot *slot = mlf_byte_lookup(token, MLF_BYTE_BUFFER);
    if (!slot) return "invalid byte buffer";
    if (slot->as.buf.error) return slot->as.buf.error;
    *length = (int64_t)slot->as.buf.len;
    return "";
}
MLF_BYTE_RESULT(mlf_bytes_finish,
    (int64_t token, unsigned char **out, size_t *length),
    (token, out, length)) {
    *out = NULL; *length = 0;
    MlfByteSlot *slot = mlf_byte_lookup(token, MLF_BYTE_BUFFER);
    if (!slot) return "invalid byte buffer";
    if (slot->as.buf.error) {
        const char *error = slot->as.buf.error;
        free(slot->as.buf.data);
        mlf_byte_drop(slot);
        return error;
    }
    *out = slot->as.buf.data;
    *length = slot->as.buf.len;
    mlf_byte_drop(slot);
    return "";
}
MLF_BYTE_ACTION(mlf_bytes_abort, (int64_t token), (token)) {
    MlfByteSlot *slot = mlf_byte_lookup(token, MLF_BYTE_BUFFER);
    if (slot) { free(slot->as.buf.data); mlf_byte_drop(slot); }
}
MLF_BYTE_RESULT(mlf_bytes_feed_buffer, (int64_t sha, int64_t token), (sha, token)) {
    MlfByteSlot *hash = mlf_byte_lookup(sha, MLF_BYTE_SHA);
    if (!hash) return "invalid SHA-256 handle";
    MlfByteSlot *slot = mlf_byte_lookup(token, MLF_BYTE_BUFFER);
    if (!slot) return "invalid byte buffer";
    if (slot->as.buf.error) return slot->as.buf.error;
    return mlf_sha256_update(&hash->as.sha, slot->as.buf.data, slot->as.buf.len) ? "" : "SHA-256 update failed";
}
MLF_BYTE_RESULT(mlf_bytes_write_buffer, (int64_t writer, int64_t token), (writer, token)) {
    MlfByteSlot *file = mlf_byte_lookup(writer, MLF_BYTE_WRITER);
    if (!file) return "invalid byte writer";
    MlfByteSlot *slot = mlf_byte_lookup(token, MLF_BYTE_BUFFER);
    if (!slot) return "invalid byte buffer";
    if (file->as.io.failed) return "byte file write failed";
    MlfByteBuf *buf = &slot->as.buf;
    if (buf->error) return buf->error;
    return mlf_bytes_write_unlocked(writer, buf->data, buf->len, 0, (int64_t)buf->len);
}
#undef MLF_BYTE_RESULT
#undef MLF_BYTE_ACTION
#undef MLF_BYTE_LOCK
#undef MLF_BYTE_UNLOCK
#undef MLF_BYTE_API
#endif
