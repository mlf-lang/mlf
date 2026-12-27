/* Exercise the private table, including states not exposed to MLF programs. */
#define MLF_BYTE_HANDLE_TEST_HOOKS 1
#include "../../host/ghc/cbits/host.c"
#include <assert.h>

static void text_slice_test(void) {
    const unsigned char source[] = {'x', 0, 0xce, 0xbb, 'y'};
    int64_t buf;
    unsigned char *out;
    size_t len;
    assert(!*mlf_bytes_new_buffer(0, 3, &buf));
    mlf_bytes_utf8_slice(buf, NULL, 0, 0);
    mlf_bytes_utf8_slice(buf, source, 1, 3);
    assert(!*mlf_bytes_finish(buf, &out, &len));
    assert(len == 3 && !memcmp(out, source + 1, len));
    free(out);
    assert(!*mlf_bytes_new_buffer(0, 3, &buf));
    mlf_bytes_utf8_slice(buf, source, SIZE_MAX, 1);
    assert(!strcmp(mlf_bytes_finish(buf, &out, &len), "invalid byte slice"));
    assert(!out && !len);
}

static void generation_test(void) {
    int64_t first, last, next, length;
    assert(!*mlf_bytes_new_buffer(0, 0, &first));
    assert((uint64_t)first == ((UINT64_C(4) << 48) | (UINT64_C(1) << 16)));
    last = mlf_byte_last_generation(first, MLF_BYTE_BUFFER);
    assert(last && last != first);
    mlf_bytes_abort(first);
    assert(!*mlf_bytes_length(last, &length) && !length);
    mlf_bytes_abort(last);
    for (unsigned i = 1; i < 65536; ++i) {
        assert(!*mlf_bytes_new_buffer(0, 0, &next));
        assert((uint16_t)next == i);
    }
    assert(*mlf_bytes_new_buffer(0, 0, &next) && !next);
    mlf_bytes_cleanup();
    assert(*mlf_bytes_length(last, &length) && !length);
    assert(!*mlf_bytes_new_buffer(0, 0, &next));
    assert((uint16_t)next != 0 && ((uint64_t)next >> 16 & UINT32_MAX) == 2);
    assert(*mlf_bytes_length(next | (INT64_C(1) << 51), &length));
    mlf_bytes_abort(next);
}

static void varint_test(void) {
    int64_t buf, len;
    for (int width = 1; width <= 9; ++width) {
        int64_t n = INT64_C(1) << (7 * (width - 1));
        assert(!*mlf_bytes_new_buffer(0, width, &buf));
        if (width != 9) {
            mlf_bytes_varint(buf, n * 128);
            assert(*mlf_bytes_length(buf, &len) && !len);
            mlf_bytes_abort(buf);
            assert(!*mlf_bytes_new_buffer(0, width, &buf));
        }
        assert(!*mlf_bytes_length(buf, &len) && !len);
        mlf_bytes_varint(buf, n);
        unsigned char *bytes;
        size_t used;
        assert(!*mlf_bytes_finish(buf, &bytes, &used) && used == (size_t)width);
        for (int i = 0; i < width - 1; ++i) assert(bytes[i] == 128);
        assert(bytes[width - 1] == 1);
        free(bytes);
    }
}

static void sticky_error_test(const char *path) {
    static const char *const errors[] = {
        "invalid byte", "invalid byte", "negative byte buffer varint",
        "invalid byte slice", "invalid byte slice", "byte buffer limit exceeded",
        "byte buffer limit exceeded", "byte buffer limit exceeded"
    };
    int64_t writer, sha, buf, len;
    assert(!*mlf_bytes_writer(path, strlen(path), &writer));
    assert(!*mlf_bytes_sha_start(&sha));
    for (unsigned i = 0; i < sizeof(errors) / sizeof(errors[0]); ++i) {
        assert(!*mlf_bytes_new_buffer(1, 2, &buf));
        mlf_bytes_u8(buf, 42);
        MlfByteBuf *b = &mlf_byte_lookup(buf, MLF_BYTE_BUFFER)->as.buf;
        unsigned char *data = b->data;
        const unsigned char pair[] = {1, 2};
        switch (i) {
        case 0: mlf_bytes_u8(buf, 256); break;
        case 1: mlf_bytes_u8(buf, -1); break;
        case 2: mlf_bytes_varint(buf, -1); break;
        case 3: mlf_bytes_append(buf, pair, 2, INT64_MAX, 1); break;
        case 4: mlf_bytes_append(buf, pair, 2, 0, -1); break;
        case 5: mlf_bytes_append(buf, pair, 2, 0, 2); break;
        case 6: mlf_bytes_utf8(buf, "aa", 2); break;
        default: mlf_bytes_varint(buf, 128); break;
        }
        assert(b->error && !strcmp(b->error, errors[i]));
        mlf_bytes_u8(buf, 3);
        mlf_bytes_varint(buf, -1);
        mlf_bytes_utf8(buf, "x", 1);
        mlf_bytes_append(buf, pair, 2, 1, 1);
        assert(b->data == data && b->cap == 1 && b->len == 1 && data[0] == 42);
        assert(!strcmp(mlf_bytes_length(buf, &len), errors[i]) && !len);
        assert(!strcmp(mlf_bytes_feed_buffer(sha, buf), errors[i]));
        assert(!strcmp(mlf_bytes_write_buffer(writer, buf), errors[i]));
        assert(!strcmp(mlf_bytes_feed_buffer(writer, buf), "invalid SHA-256 handle"));
        assert(!strcmp(mlf_bytes_write_buffer(sha, buf), "invalid byte writer"));
        unsigned char *out;
        size_t used;
        assert(!strcmp(mlf_bytes_finish(buf, &out, &used), errors[i]) && !used && !out);
        assert(!strcmp(mlf_bytes_finish(buf, &out, &used), "invalid byte buffer"));
        mlf_bytes_abort(buf);
        mlf_bytes_append(buf, pair, 2, 0, 1);
        mlf_bytes_utf8(sha, "x", 1);
        mlf_bytes_varint(writer, -1);
        mlf_bytes_u8(0, 3);
    }
    char hex[65];
    assert(!*mlf_bytes_sha_finish(sha, hex));
    assert(!strcmp(hex, "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"));
    assert(!*mlf_bytes_close(writer));
    int64_t reader;
    assert(!*mlf_bytes_reader(path, strlen(path), 0, &reader, &len) && !len);
    assert(!*mlf_bytes_close(reader));
    assert(!remove(path));
}

static void writer_failure_test(const char *path, const char *source) {
    const unsigned char byte = 42;
    int64_t reader, writer, buf, size;
    assert(!*mlf_byte_file_write(source, strlen(source), &byte, 1));
    assert(!*mlf_bytes_reader(source, strlen(source), 1, &reader, &size));
    assert(!*mlf_bytes_new_buffer(1, 1, &buf));
    mlf_bytes_u8(buf, byte);
    for (int buffered = 0; buffered < 2; ++buffered) {
        assert(!*mlf_bytes_writer(path, strlen(path), &writer));
        /* Invalid arguments are recoverable. Store one byte before the fault. */
        assert(*mlf_bytes_write(writer, &byte, 1, 0, 2));
        assert(*mlf_bytes_write_buffer(writer, reader));
        assert(!*mlf_bytes_write_buffer(writer, buf));
        MlfByteSlot *slot = mlf_byte_lookup(writer, MLF_BYTE_WRITER);
        MlfByteFile file = slot->as.io.file;
        /* Borrow a read-only file for one real OS write failure. */
        slot->as.io.file = mlf_byte_lookup(reader, MLF_BYTE_READER)->as.io.file;
        if (buffered) assert(*mlf_bytes_write_buffer(writer, buf));
        else assert(*mlf_bytes_write(writer, &byte, 1, 0, 1));
        slot->as.io.file = file;
        assert(slot->as.io.failed);
        assert(!strcmp(mlf_bytes_write_buffer(writer, reader), "invalid byte buffer"));
        assert(*mlf_bytes_write(writer, &byte, 1, 0, 1));
        assert(*mlf_bytes_write(writer, &byte, 1, 0, 0));
        assert(*mlf_bytes_write_buffer(writer, buf));
        assert(!strcmp(mlf_bytes_close(writer), "byte file write failed"));
        assert(!mlf_byte_lookup(writer, MLF_BYTE_WRITER));
        assert(!strcmp(mlf_bytes_close(writer), "invalid byte file handle"));
#ifndef _WIN32
        assert(fcntl(file, F_GETFD) == -1 && errno == EBADF);
#endif
        int64_t check;
        assert(!*mlf_bytes_reader(path, strlen(path), 1, &check, &size) && size == 1);
        assert(!*mlf_bytes_close(check));
        assert(!remove(path));
    }
#ifndef _WIN32
    /* A close error alone also consumes the token. */
    assert(!*mlf_bytes_writer(path, strlen(path), &writer));
    assert(!close(mlf_byte_lookup(writer, MLF_BYTE_WRITER)->as.io.file));
    assert(!strcmp(mlf_bytes_close(writer), "byte file close failed"));
    assert(!strcmp(mlf_bytes_close(writer), "invalid byte file handle"));
    assert(!remove(path));
#endif
    assert(!*mlf_bytes_close(reader));
    mlf_bytes_abort(buf);
    assert(!remove(source));
}

static void opened_file_test(const char *path, const char *moved) {
    int64_t writer, reader, size, dup;
    size_t n = strlen(path);
    assert(!*mlf_bytes_writer(path, n, &writer));
    assert(*mlf_bytes_writer(path, n, &dup) && !dup);
#ifndef _WIN32
    struct stat st;
    int fd = mlf_byte_lookup(writer, MLF_BYTE_WRITER)->as.io.file;
    assert(fstat(fd, &st) == 0 && (st.st_mode & 0777) == 0600);
    int flags = fcntl(fd, F_GETFD);
    assert(flags >= 0 && (flags & FD_CLOEXEC) != 0);
#endif
    size_t count = 1048576 + 41;
    unsigned char *input = malloc(count);
    assert(input);
    for (size_t i = 0; i < count; ++i) input[i] = (unsigned char)(i * 7);
    assert(!*mlf_bytes_write(writer, input, count, 0, count));
    assert(!*mlf_bytes_close(writer));
    assert(!*mlf_bytes_reader(path, n, INT64_MAX, &reader, &size) && size == (int64_t)count);
#ifndef _WIN32
    flags = fcntl(mlf_byte_lookup(reader, MLF_BYTE_READER)->as.io.file, F_GETFD);
    assert(flags >= 0 && (flags & FD_CLOEXEC) != 0);
#endif
    assert(rename(path, moved) == 0);
    assert(!*mlf_bytes_writer(path, n, &writer));
    assert(!*mlf_bytes_close(writer));
    unsigned char *bytes;
    size_t length;
    assert(!*mlf_bytes_range(reader, size - 1, 1, &bytes, &length));
    assert(length == 1 && bytes[0] == input[count - 1]);
    free(bytes);
    assert(!*mlf_bytes_range(reader, 0, size, &bytes, &length));
    assert(length == count && !memcmp(bytes, input, count));
    free(bytes);
    free(input);
    assert(!*mlf_byte_file_write(moved, strlen(moved), (const unsigned char *)"new", 3));
    assert(*mlf_bytes_range(reader, 0, size, &bytes, &length) && !bytes && !length);
    assert(!*mlf_bytes_close(reader));
    assert(!remove(path) && !remove(moved));
}

static void chunks(const char *path) {
    int64_t a, b, buf, size, reader;
    unsigned char *bytes;
    size_t length;
    char hex[65], other[65];
    assert(!*mlf_bytes_reader(path, strlen(path), 16777216, &reader, &size));
    assert(!*mlf_bytes_range(reader, 0, size, &bytes, &length));
    assert(!*mlf_bytes_close(reader));
    assert(!*mlf_bytes_sha_start(&a));
    assert(!*mlf_bytes_sha_start(&b));
    assert(a != b);
    assert(!*mlf_bytes_new_buffer(0, size, &buf));
    assert(!*mlf_bytes_feed_buffer(b, buf));
    for (int64_t i = 0; i < size;) {
        int64_t step = 1 + i % 2049;
        if (step > size - i) step = size - i;
        assert(!*mlf_bytes_feed(a, bytes, length, i, step));
        mlf_bytes_append(buf, bytes, length, i, step);
        i += step;
    }
    free(bytes);
    assert(!*mlf_bytes_feed_buffer(b, buf));
    mlf_bytes_abort(buf);
    assert(!*mlf_bytes_sha_finish(b, other));
    assert(!*mlf_bytes_sha_finish(a, hex) && !strcmp(hex, other));
    puts(hex);
}

int main(int argc, char **argv) {
    if (argc == 2) {
        chunks(argv[1]);
        return 0;
    }
    if (argc != 3) return 2;
    generation_test();
    text_slice_test();
    varint_test();
    sticky_error_test(argv[1]);
    writer_failure_test(argv[1], argv[2]);
    opened_file_test(argv[1], argv[2]);
    /* Exit cleanup must tolerate live handles after earlier explicit cleanup. */
    int64_t token;
    assert(!*mlf_bytes_new_buffer(16, 64, &token));
    assert(!*mlf_bytes_sha_start(&token));
    puts("PASS byte streams: retirement, capacity, ULEB128, open identity, exact ranges");
    return 0;
}
