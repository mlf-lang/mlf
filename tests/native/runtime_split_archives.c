/* Verify split static-archive runtime linkage:
 *   - core + sys_stub: core IO/ST/IntTable/ByteArray work; sys/async/hash fail cleanly.
 *   - core + sys: env, file IO, digests, CRC32, locks, process supervisor, and GC work. */
#include "mlf_runtime_internal.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#if !defined(_WIN32)
#include <sys/stat.h>
#include <unistd.h>
#endif

/* Primitive IDs from runtime/mlf_runtime_internal.h (MLF.LLVM primitiveCode). */
enum {
    PRIM_IO_RETURN = 0,
    PRIM_IO_BIND = 1,
    PRIM_ADD_INT = 8,
    PRIM_EQ_INT = 10,
    PRIM_EQ_STRING = 12,
    PRIM_NEW_BYTE_ARRAY = 35,
    PRIM_BYTE_ARRAY_FROM_STRING = 39,
    PRIM_NEW_INT_TABLE = 42,
    PRIM_READ_INT_TABLE = 43,
    PRIM_WRITE_INT_TABLE = 44,
    PRIM_READ_FILE = 56,
    PRIM_WRITE_FILE = 57,
    PRIM_FILE_EXISTS = 58,
    PRIM_CANONICAL_PATH = 59,
    PRIM_GET_ARG_COUNT = 60,
    PRIM_GET_EXECUTABLE_PATH = 64,
    PRIM_GET_ENV = 73,
    PRIM_SET_ENV = 74,
    PRIM_UNSET_ENV = 75,
    PRIM_LIST_DIRECTORY = 77,
    PRIM_DIRECTORY_EXISTS = 78,
    PRIM_FILE_DIGEST = 79,
    PRIM_ACQUIRE_FILE_LOCK = 80,
    PRIM_RELEASE_FILE_LOCK = 81,
    PRIM_PROCESS_SUPERVISOR = 82,
    PRIM_ASYNC_SCOPE_NEW = 83,
    PRIM_BYTE_ARRAY_DIGEST = 131,
    PRIM_BYTE_ARRAY_CRC32 = 134,
    PRIM_BYTE_ARRAY_EQUAL = 137
};

static MlfValue *s_str(const char *text) {
    return mlf_string(text, strlen(text));
}

static MlfValue *s_int(int64_t n) {
    char buf[32];
    snprintf(buf, sizeof(buf), "%lld", (long long)n);
    return mlf_integer(buf);
}

static void require(int ok, const char *msg) {
    if (!ok) {
        fprintf(stderr, "runtime split archives: %s\n", msg);
        exit(92);
    }
}

static MlfValue *captured_result;

static MlfValue *capture_cb(MlfEnv *env, MlfValue *val) {
    (void)env;
    captured_result = val;
    return mlf_prim1(PRIM_IO_RETURN, val);
}

static MlfValue *run_io_capture(MlfValue *action) {
    captured_result = NULL;
    MlfValue *bound = mlf_prim2(PRIM_IO_BIND, action, mlf_closure(capture_cb, NULL));
    require(mlf_run(bound, 1) == 0, "mlf_run failed");
    return captured_result;
}

static void check_file_query(const char *op, const char *left, const char *right, const char *expected) {
    char buf[4096];
    const char *fields[] = {"MLF-PROCESS-1", op, left, right, NULL};
    size_t used = 0;
    for (int i = 0; fields[i]; ++i) {
        size_t n = strlen(fields[i]) + 1;
        require(n <= sizeof(buf) - used, "file query fixture too large");
        memcpy(buf + used, fields[i], n);
        used += n;
    }
    MlfValue *reply = run_io_capture(mlf_prim1(PRIM_PROCESS_SUPERVISOR, mlf_string(buf, used)));
    const MlfObj *o = mlf_untag_const(reply);
    if (!strcmp(expected, "invalid") || !strcmp(expected, "error")) {
        const char *code = !strcmp(expected, "invalid") ? "1" : "12";
        require(o->as.string.length >= strlen(code) + 1 && !memcmp(o->as.string.bytes, code, strlen(code) + 1),
                "file query status");
    } else {
        require(o->as.string.length == strlen(expected) + 3 && !memcmp(o->as.string.bytes, "0\0", 2) &&
                !memcmp(o->as.string.bytes + 2, expected, strlen(expected) + 1), "file query result");
    }
}

static void check_kind(const char *path, const char *expected) {
    check_file_query("path-kind", path, NULL, expected);
}

static void check_same_file(const char *left, const char *right, const char *expected) {
    check_file_query("same-file", left, right, expected);
}

static void run_core_only(void) {
    mlf_require_runtime_v10_abi();
    /* Basic pure IO + IntTable + ByteArray equality + GC without sys runtime. */
    MlfValue *argc_val = run_io_capture(mlf_primitive(PRIM_GET_ARG_COUNT));
    require(mlf_truth(mlf_prim2(PRIM_EQ_INT, argc_val, s_int(0))) ||
            mlf_truth(mlf_prim2(PRIM_EQ_INT, argc_val, s_int(1))) ||
            mlf_truth(mlf_prim2(PRIM_EQ_INT, argc_val, s_int(2))),
            "unexpected argc");

    MlfValue *tbl = run_io_capture(mlf_primitive(PRIM_NEW_INT_TABLE));
    (void)run_io_capture(mlf_prim3(PRIM_WRITE_INT_TABLE, tbl, s_int(7), s_int(99)));
    MlfValue *got = run_io_capture(mlf_prim2(PRIM_READ_INT_TABLE, tbl, s_int(7)));
    require(mlf_truth(mlf_prim2(PRIM_EQ_INT, got, s_int(99))), "IntTable roundtrip failed");

    MlfValue *ba1 = run_io_capture(mlf_prim1(PRIM_BYTE_ARRAY_FROM_STRING, s_str("mlf-core")));
    MlfValue *ba2 = run_io_capture(mlf_prim1(PRIM_BYTE_ARRAY_FROM_STRING, s_str("mlf-core")));
    MlfValue *ba3 = run_io_capture(mlf_prim1(PRIM_BYTE_ARRAY_FROM_STRING, s_str("mlf-diff")));
    require(mlf_truth(run_io_capture(mlf_prim2(PRIM_BYTE_ARRAY_EQUAL, ba1, ba2))), "byte_array_equal true");
    require(!mlf_truth(run_io_capture(mlf_prim2(PRIM_BYTE_ARRAY_EQUAL, ba1, ba3))), "byte_array_equal false");

    mlf_gc_collect();
    puts("runtime split archives: core-only checks passed");
}

static void run_full_sys(const char *work_dir) {
    mlf_require_runtime_v10_abi();
    run_core_only();

    /* Environment variables */
    MlfValue *env_key = s_str("MLF_SPLIT_ARCHIVE_TEST_ENV");
    MlfValue *env_val = s_str("split-ok-42");
    (void)run_io_capture(mlf_prim2(PRIM_SET_ENV, env_key, env_val));
    MlfValue *env_read = run_io_capture(mlf_prim1(PRIM_GET_ENV, env_key));
    require(mlf_truth(mlf_prim2(PRIM_EQ_STRING, env_read, env_val)), "setEnv/getEnv mismatch");
    (void)run_io_capture(mlf_prim1(PRIM_UNSET_ENV, env_key));
    MlfValue *env_empty = run_io_capture(mlf_prim1(PRIM_GET_ENV, env_key));
    require(mlf_truth(mlf_prim2(PRIM_EQ_STRING, env_empty, s_str(""))), "unsetEnv failed");

    /* Filesystem, SHA-256 digest, CRC32, canonicalPath, listDirectory, file lock */
    char file_path[1024];
    char lock_path[1024];
    snprintf(file_path, sizeof(file_path), "%s/sample.txt", work_dir);
    snprintf(lock_path, sizeof(lock_path), "%s/sample.lock", work_dir);
    MlfValue *fp = s_str(file_path);
    MlfValue *dp = s_str(work_dir);

    require(mlf_truth(run_io_capture(mlf_prim1(PRIM_DIRECTORY_EXISTS, dp))), "directoryExists");
    (void)run_io_capture(mlf_prim2(PRIM_WRITE_FILE, fp, s_str("abc")));
    require(mlf_truth(run_io_capture(mlf_prim1(PRIM_FILE_EXISTS, fp))), "fileExists");
    MlfValue *contents = run_io_capture(mlf_prim1(PRIM_READ_FILE, fp));
    require(mlf_truth(mlf_prim2(PRIM_EQ_STRING, contents, s_str("abc"))), "readFile");
    MlfValue *canon = run_io_capture(mlf_prim1(PRIM_CANONICAL_PATH, fp));
    require(mlf_truth(run_io_capture(mlf_prim1(PRIM_FILE_EXISTS, canon))), "canonicalPath");

    const char *abc_sha256 = "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad";
    MlfValue *fdigest = run_io_capture(mlf_prim1(PRIM_FILE_DIGEST, fp));
    require(mlf_truth(mlf_prim2(PRIM_EQ_STRING, fdigest, s_str(abc_sha256))), "fileDigest SHA-256");

    MlfValue *ba = run_io_capture(mlf_prim1(PRIM_BYTE_ARRAY_FROM_STRING, s_str("abc")));
    MlfValue *bdigest = run_io_capture(mlf_prim1(PRIM_BYTE_ARRAY_DIGEST, ba));
    require(mlf_truth(mlf_prim2(PRIM_EQ_STRING, bdigest, s_str(abc_sha256))), "byteArrayDigest SHA-256");

    MlfValue *crc = run_io_capture(mlf_prim3(PRIM_BYTE_ARRAY_CRC32, ba, s_int(0), s_int(0)));
    /* Standard IEEE CRC-32 of "abc" is 0x352441c2 == 891568578. */
    require(mlf_truth(mlf_prim2(PRIM_EQ_INT, crc, s_int(891568578))), "byteArrayCrc32");

    MlfValue *listing = run_io_capture(mlf_prim1(PRIM_LIST_DIRECTORY, dp));
    require(!mlf_truth(mlf_prim2(PRIM_EQ_STRING, listing, s_str(""))), "listDirectory non-empty");

    MlfValue *exe = run_io_capture(mlf_primitive(PRIM_GET_EXECUTABLE_PATH));
    require(mlf_truth(run_io_capture(mlf_prim1(PRIM_FILE_EXISTS, exe))), "executablePath");

    MlfValue *lock_handle = run_io_capture(mlf_prim1(PRIM_ACQUIRE_FILE_LOCK, s_str(lock_path)));
    check_same_file(lock_path, lock_path, "1");
    check_same_file(file_path, lock_path, "0");
    check_same_file(file_path, "", "invalid");
    check_same_file("", file_path, "invalid");
    check_same_file(file_path, NULL, "invalid");
    char alias[1024];
    snprintf(alias, sizeof(alias), "%s/sample.alias", work_dir);
    check_same_file(alias, lock_path, "0");
    check_kind(file_path, "regular");
    check_kind(work_dir, "directory");
    check_kind(alias, "missing");
    check_kind("", "invalid");
    check_kind(NULL, "invalid");
    check_file_query("path-kind", alias, file_path, "invalid");
#if !defined(_WIN32)
    char below_file[1024];
    snprintf(below_file, sizeof(below_file), "%s/sample.txt/child", work_dir);
    check_same_file(file_path, below_file, "0");
    check_kind(below_file, "missing");
    require(link(lock_path, alias) == 0, "hard link");
    check_same_file(lock_path, alias, "1");
    require(unlink(alias) == 0 && symlink("sample.lock", alias) == 0, "symbolic link");
    check_same_file(alias, lock_path, "1");
    check_kind(alias, "other");
    require(unlink(alias) == 0 && symlink("absent", alias) == 0, "dangling link");
    check_kind(alias, "other");
    require(unlink(alias) == 0 && symlink("sample.alias", alias) == 0, "link loop");
    check_kind(alias, "other");
    check_same_file(alias, below_file, "error");
    check_same_file(below_file, alias, "error");
    require(unlink(alias) == 0 && mkfifo(alias, 0600) == 0, "create FIFO");
    check_kind(alias, "other");
    check_kind("/dev/null", "other");
    require(unlink(alias) == 0, "unlink FIFO");
    if (geteuid() != 0) {
        char denied[1024];
        snprintf(denied, sizeof(denied), "%s/sample.alias/child", work_dir);
        require(mkdir(alias, 0000) == 0, "create inaccessible directory");
        check_kind(denied, "error");
        check_same_file(denied, below_file, "error");
        check_same_file(below_file, denied, "error");
        require(rmdir(alias) == 0, "remove inaccessible directory");
    }
#endif
    (void)run_io_capture(mlf_prim1(PRIM_RELEASE_FILE_LOCK, lock_handle));

    /* Process supervisor version query ("MLF-PROCESS-1\0version\0" -> "0\0" "1\0") */
    static const char ps_req[] = "MLF-PROCESS-1\0version\0";
    static const char ps_want[] = "0\0" "1\0";
    MlfValue *ps_reply = run_io_capture(
        mlf_prim1(PRIM_PROCESS_SUPERVISOR, mlf_string(ps_req, sizeof(ps_req) - 1)));
    require(mlf_truth(mlf_prim2(PRIM_EQ_STRING, ps_reply, mlf_string(ps_want, sizeof(ps_want) - 1))),
            "process supervisor version reply");

    /* Native mkdir-p, rename, and rename-batch through MLF-PROCESS-1 */
    static const char ps_ok[] = "0\0";
    MlfValue *ok_val = mlf_string(ps_ok, sizeof(ps_ok) - 1);
    char fs_buf[4096];
    char nested_dir[1024];
    char sibling_dir[1024];
    snprintf(nested_dir, sizeof(nested_dir), "%s/native-fs/a/b", work_dir);
    snprintf(sibling_dir, sizeof(sibling_dir), "%s/native-fs/c", work_dir);

    /* mkdir-p multi-path creation + idempotency */
    size_t pos = 0;
    memcpy(fs_buf + pos, "MLF-PROCESS-1\0mkdir-p\0", 22); pos += 22;
    size_t n1 = strlen(nested_dir) + 1; memcpy(fs_buf + pos, nested_dir, n1); pos += n1;
    size_t n2 = strlen(sibling_dir) + 1; memcpy(fs_buf + pos, sibling_dir, n2); pos += n2;
    MlfValue *mk_reply = run_io_capture(
        mlf_prim1(PRIM_PROCESS_SUPERVISOR, mlf_string(fs_buf, pos)));
    require(mlf_truth(mlf_prim2(PRIM_EQ_STRING, mk_reply, ok_val)), "mkdir-p multi create");
    require(mlf_truth(run_io_capture(mlf_prim1(PRIM_DIRECTORY_EXISTS, s_str(nested_dir)))),
            "mkdir-p nested exists");
    require(mlf_truth(run_io_capture(mlf_prim1(PRIM_DIRECTORY_EXISTS, s_str(sibling_dir)))),
            "mkdir-p sibling exists");
    MlfValue *mk_again = run_io_capture(
        mlf_prim1(PRIM_PROCESS_SUPERVISOR, mlf_string(fs_buf, pos)));
    require(mlf_truth(mlf_prim2(PRIM_EQ_STRING, mk_again, ok_val)), "mkdir-p idempotent");

    /* mkdir-p fails closed when path or ancestor is an existing file */
    char bad_dir[1024];
    snprintf(bad_dir, sizeof(bad_dir), "%s/sub", file_path);
    pos = 0;
    memcpy(fs_buf + pos, "MLF-PROCESS-1\0mkdir-p\0", 22); pos += 22;
    size_t nb = strlen(bad_dir) + 1; memcpy(fs_buf + pos, bad_dir, nb); pos += nb;
    MlfValue *mk_bad = run_io_capture(
        mlf_prim1(PRIM_PROCESS_SUPERVISOR, mlf_string(fs_buf, pos)));
    require(!mlf_truth(mlf_prim2(PRIM_EQ_STRING, mk_bad, ok_val)), "mkdir-p rejects file ancestor");

    /* rename replaces existing file and rejects directory destination */
    char ren_src[1024], ren_dst[1024];
    snprintf(ren_src, sizeof(ren_src), "%s/src.tmp", nested_dir);
    snprintf(ren_dst, sizeof(ren_dst), "%s/dst.txt", nested_dir);
    (void)run_io_capture(mlf_prim2(PRIM_WRITE_FILE, s_str(ren_src), s_str("v2")));
    (void)run_io_capture(mlf_prim2(PRIM_WRITE_FILE, s_str(ren_dst), s_str("v1")));
    pos = 0;
    memcpy(fs_buf + pos, "MLF-PROCESS-1\0rename\0", 21); pos += 21;
    size_t ns = strlen(ren_src) + 1; memcpy(fs_buf + pos, ren_src, ns); pos += ns;
    size_t nd = strlen(ren_dst) + 1; memcpy(fs_buf + pos, ren_dst, nd); pos += nd;
    MlfValue *rn_reply = run_io_capture(
        mlf_prim1(PRIM_PROCESS_SUPERVISOR, mlf_string(fs_buf, pos)));
    require(mlf_truth(mlf_prim2(PRIM_EQ_STRING, rn_reply, ok_val)), "rename replace file");
    require(!mlf_truth(run_io_capture(mlf_prim1(PRIM_FILE_EXISTS, s_str(ren_src)))),
            "rename removed source");
    MlfValue *rn_read = run_io_capture(mlf_prim1(PRIM_READ_FILE, s_str(ren_dst)));
    require(mlf_truth(mlf_prim2(PRIM_EQ_STRING, rn_read, s_str("v2"))), "rename updated contents");

    pos = 0;
    memcpy(fs_buf + pos, "MLF-PROCESS-1\0rename\0", 21); pos += 21;
    memcpy(fs_buf + pos, ren_dst, nd); pos += nd;
    memcpy(fs_buf + pos, sibling_dir, n2); pos += n2;
    MlfValue *rn_dir = run_io_capture(
        mlf_prim1(PRIM_PROCESS_SUPERVISOR, mlf_string(fs_buf, pos)));
    require(!mlf_truth(mlf_prim2(PRIM_EQ_STRING, rn_dir, ok_val)), "rename rejects dir target");

    /* Directory source -> existing empty directory fails closed with both untouched;
     * directory source -> non-existent target succeeds. */
    char dir_src[1024], dir_src_marker[1024], dir_empty_dst[1024], dir_new_dst[1024], dir_new_marker[1024];
    snprintf(dir_src, sizeof(dir_src), "%s/native-fs/dir-src", work_dir);
    snprintf(dir_src_marker, sizeof(dir_src_marker), "%s/keep.txt", dir_src);
    snprintf(dir_empty_dst, sizeof(dir_empty_dst), "%s/native-fs/dir-empty-dst", work_dir);
    snprintf(dir_new_dst, sizeof(dir_new_dst), "%s/native-fs/dir-new-dst", work_dir);
    snprintf(dir_new_marker, sizeof(dir_new_marker), "%s/keep.txt", dir_new_dst);
    (void)remove(dir_new_marker);
    (void)remove(dir_new_dst);
    pos = 0;
    memcpy(fs_buf + pos, "MLF-PROCESS-1\0mkdir-p\0", 22); pos += 22;
    size_t nds = strlen(dir_src) + 1; memcpy(fs_buf + pos, dir_src, nds); pos += nds;
    size_t ned = strlen(dir_empty_dst) + 1; memcpy(fs_buf + pos, dir_empty_dst, ned); pos += ned;
    require(mlf_truth(mlf_prim2(PRIM_EQ_STRING,
        run_io_capture(mlf_prim1(PRIM_PROCESS_SUPERVISOR, mlf_string(fs_buf, pos))), ok_val)),
        "mkdir-p dir rename fixtures");
    (void)run_io_capture(mlf_prim2(PRIM_WRITE_FILE, s_str(dir_src_marker), s_str("dir-keep")));

    pos = 0;
    memcpy(fs_buf + pos, "MLF-PROCESS-1\0rename\0", 21); pos += 21;
    memcpy(fs_buf + pos, dir_src, nds); pos += nds;
    memcpy(fs_buf + pos, dir_empty_dst, ned); pos += ned;
    require(!mlf_truth(mlf_prim2(PRIM_EQ_STRING,
        run_io_capture(mlf_prim1(PRIM_PROCESS_SUPERVISOR, mlf_string(fs_buf, pos))), ok_val)),
        "rename rejects dir -> existing empty dir");
    require(mlf_truth(run_io_capture(mlf_prim1(PRIM_FILE_EXISTS, s_str(dir_src_marker)))),
            "failed dir rename preserves source");
    require(mlf_truth(run_io_capture(mlf_prim1(PRIM_DIRECTORY_EXISTS, s_str(dir_empty_dst)))),
            "failed dir rename preserves empty dst");

    pos = 0;
    memcpy(fs_buf + pos, "MLF-PROCESS-1\0rename-batch\0", 27); pos += 27;
    fs_buf[pos++] = '\0';
    memcpy(fs_buf + pos, dir_src, nds); pos += nds;
    memcpy(fs_buf + pos, dir_empty_dst, ned); pos += ned;
    require(!mlf_truth(mlf_prim2(PRIM_EQ_STRING,
        run_io_capture(mlf_prim1(PRIM_PROCESS_SUPERVISOR, mlf_string(fs_buf, pos))), ok_val)),
        "rename-batch rejects dir -> existing empty dir");
    require(mlf_truth(run_io_capture(mlf_prim1(PRIM_FILE_EXISTS, s_str(dir_src_marker)))),
            "failed batch dir rename preserves source");
    require(mlf_truth(run_io_capture(mlf_prim1(PRIM_DIRECTORY_EXISTS, s_str(dir_empty_dst)))),
            "failed batch dir rename preserves empty dst");

    pos = 0;
    memcpy(fs_buf + pos, "MLF-PROCESS-1\0rename\0", 21); pos += 21;
    memcpy(fs_buf + pos, dir_src, nds); pos += nds;
    size_t nnd = strlen(dir_new_dst) + 1; memcpy(fs_buf + pos, dir_new_dst, nnd); pos += nnd;
    require(mlf_truth(mlf_prim2(PRIM_EQ_STRING,
        run_io_capture(mlf_prim1(PRIM_PROCESS_SUPERVISOR, mlf_string(fs_buf, pos))), ok_val)),
        "rename allows dir -> non-existent dst");
    require(mlf_truth(mlf_prim2(PRIM_EQ_STRING,
        run_io_capture(mlf_prim1(PRIM_READ_FILE, s_str(dir_new_marker))), s_str("dir-keep"))),
        "dir rename moved marker");
    require(remove(dir_new_marker) == 0, "cleanup dir rename marker");
    require(remove(dir_new_dst) == 0, "cleanup dir rename dst");

    /* rename-batch moves relative pairs under base directory */
    char base_dir[1024], b_s1[1024], b_s2[1024], b_d1[1024], b_d2[1024];
    snprintf(base_dir, sizeof(base_dir), "%s/native-fs", work_dir);
    snprintf(b_s1, sizeof(b_s1), "%s/a/b/one.tmp", base_dir);
    snprintf(b_s2, sizeof(b_s2), "%s/a/b/two.tmp", base_dir);
    snprintf(b_d1, sizeof(b_d1), "%s/c/one.out", base_dir);
    snprintf(b_d2, sizeof(b_d2), "%s/c/two.out", base_dir);
    (void)run_io_capture(mlf_prim2(PRIM_WRITE_FILE, s_str(b_s1), s_str("111")));
    (void)run_io_capture(mlf_prim2(PRIM_WRITE_FILE, s_str(b_s2), s_str("222")));
    pos = 0;
    memcpy(fs_buf + pos, "MLF-PROCESS-1\0rename-batch\0", 27); pos += 27;
    size_t nbase = strlen(base_dir) + 1; memcpy(fs_buf + pos, base_dir, nbase); pos += nbase;
    static const char batch_tail[] =
        "a/b/one.tmp\0c/one.out\0a/b/two.tmp\0c/two.out\0";
    memcpy(fs_buf + pos, batch_tail, sizeof(batch_tail) - 1); pos += sizeof(batch_tail) - 1;
    MlfValue *rb_reply = run_io_capture(
        mlf_prim1(PRIM_PROCESS_SUPERVISOR, mlf_string(fs_buf, pos)));
    require(mlf_truth(mlf_prim2(PRIM_EQ_STRING, rb_reply, ok_val)), "rename-batch move pairs");
    require(mlf_truth(mlf_prim2(PRIM_EQ_STRING, run_io_capture(mlf_prim1(PRIM_READ_FILE, s_str(b_d1))), s_str("111"))),
            "rename-batch file 1");
    require(mlf_truth(mlf_prim2(PRIM_EQ_STRING, run_io_capture(mlf_prim1(PRIM_READ_FILE, s_str(b_d2))), s_str("222"))),
            "rename-batch file 2");

#if !defined(_WIN32)
    /* POSIX backslash in base directory is an ordinary byte, never a separator */
    char bs_dir[1024], bs_inside_src[1024], bs_inside_dst[1024], bs_sibling[1024];
    snprintf(bs_dir, sizeof(bs_dir), "%s/native-fs/q\\", work_dir);
    snprintf(bs_inside_src, sizeof(bs_inside_src), "%s/a", bs_dir);
    snprintf(bs_inside_dst, sizeof(bs_inside_dst), "%s/b", bs_dir);
    snprintf(bs_sibling, sizeof(bs_sibling), "%s/native-fs/q\\a", work_dir);
    pos = 0;
    memcpy(fs_buf + pos, "MLF-PROCESS-1\0mkdir-p\0", 22); pos += 22;
    size_t nbs = strlen(bs_dir) + 1; memcpy(fs_buf + pos, bs_dir, nbs); pos += nbs;
    require(mlf_truth(mlf_prim2(PRIM_EQ_STRING,
        run_io_capture(mlf_prim1(PRIM_PROCESS_SUPERVISOR, mlf_string(fs_buf, pos))), ok_val)),
        "mkdir-p backslash dir");
    (void)run_io_capture(mlf_prim2(PRIM_WRITE_FILE, s_str(bs_inside_src), s_str("inside")));
    (void)run_io_capture(mlf_prim2(PRIM_WRITE_FILE, s_str(bs_sibling), s_str("sibling")));
    pos = 0;
    memcpy(fs_buf + pos, "MLF-PROCESS-1\0rename-batch\0", 27); pos += 27;
    memcpy(fs_buf + pos, bs_dir, nbs); pos += nbs;
    static const char bs_pair[] = "a\0b\0";
    memcpy(fs_buf + pos, bs_pair, sizeof(bs_pair) - 1); pos += sizeof(bs_pair) - 1;
    require(mlf_truth(mlf_prim2(PRIM_EQ_STRING,
        run_io_capture(mlf_prim1(PRIM_PROCESS_SUPERVISOR, mlf_string(fs_buf, pos))), ok_val)),
        "rename-batch backslash base dir");
    require(mlf_truth(mlf_prim2(PRIM_EQ_STRING,
        run_io_capture(mlf_prim1(PRIM_READ_FILE, s_str(bs_inside_dst))), s_str("inside"))),
        "rename-batch moved inside backslash dir");
    require(mlf_truth(mlf_prim2(PRIM_EQ_STRING,
        run_io_capture(mlf_prim1(PRIM_READ_FILE, s_str(bs_sibling))), s_str("sibling"))),
        "rename-batch preserved sibling q\\a file");
#endif

    /* Malformed requests fail closed (including > 64 pairs rejected before any move) */
    static const char bad_empty[] = "MLF-PROCESS-1\0rename\0\0x\0";
    MlfValue *bad_rep = run_io_capture(
        mlf_prim1(PRIM_PROCESS_SUPERVISOR, mlf_string(bad_empty, sizeof(bad_empty) - 1)));
    require(!mlf_truth(mlf_prim2(PRIM_EQ_STRING, bad_rep, ok_val)), "rename rejects empty path");
    static const char bad_odd[] = "MLF-PROCESS-1\0rename-batch\0.\0only-one\0";
    MlfValue *odd_rep = run_io_capture(
        mlf_prim1(PRIM_PROCESS_SUPERVISOR, mlf_string(bad_odd, sizeof(bad_odd) - 1)));
    require(!mlf_truth(mlf_prim2(PRIM_EQ_STRING, odd_rep, ok_val)), "rename-batch rejects odd args");

    char over_src[1024], over_dst[1024];
    snprintf(over_src, sizeof(over_src), "%s/native-fs/over0.src", work_dir);
    snprintf(over_dst, sizeof(over_dst), "%s/native-fs/over0.dst", work_dir);
    (void)remove(over_dst);
    (void)run_io_capture(mlf_prim2(PRIM_WRITE_FILE, s_str(over_src), s_str("untouched")));
    pos = 0;
    memcpy(fs_buf + pos, "MLF-PROCESS-1\0rename-batch\0", 27); pos += 27;
    memcpy(fs_buf + pos, base_dir, nbase); pos += nbase;
    for (int i = 0; i < 65; ++i) {
        char sname[32], dname[32];
        int sn = snprintf(sname, sizeof(sname), "over%d.src", i);
        int dn = snprintf(dname, sizeof(dname), "over%d.dst", i);
        memcpy(fs_buf + pos, sname, (size_t)sn + 1); pos += (size_t)sn + 1;
        memcpy(fs_buf + pos, dname, (size_t)dn + 1); pos += (size_t)dn + 1;
    }
    MlfValue *over_rep = run_io_capture(
        mlf_prim1(PRIM_PROCESS_SUPERVISOR, mlf_string(fs_buf, pos)));
    require(!mlf_truth(mlf_prim2(PRIM_EQ_STRING, over_rep, ok_val)), "rename-batch rejects > 64 pairs");
    require(mlf_truth(run_io_capture(mlf_prim1(PRIM_FILE_EXISTS, s_str(over_src)))),
            "rejected >64 rename-batch performed zero moves");
    require(!mlf_truth(run_io_capture(mlf_prim1(PRIM_FILE_EXISTS, s_str(over_dst)))),
            "rejected >64 rename-batch created no dst");

    mlf_gc_collect();
    puts("runtime split archives: full-sys checks passed");
}

int main(int argc, char **argv) {
    mlf_set_args(argc, argv);
    mlf_register_roots(&captured_result, &captured_result + 1);
    if (argc < 2) {
        fprintf(stderr, "usage: runtime_split_archives MODE [WORK_DIR]\n");
        return 2;
    }
    const char *mode = argv[1];
    if (!strcmp(mode, "core-only")) {
        run_core_only();
        return 0;
    }
    if (!strcmp(mode, "full-sys")) {
        require(argc >= 3, "full-sys requires work directory");
        run_full_sys(argv[2]);
        return 0;
    }
    if (!strcmp(mode, "stub-env")) {
        (void)run_io_capture(mlf_prim1(PRIM_GET_ENV, s_str("PATH")));
        return 0;
    }
    if (!strcmp(mode, "stub-async")) {
        (void)run_io_capture(mlf_prim2(PRIM_ASYNC_SCOPE_NEW, s_int(4), s_int(4)));
        return 0;
    }
    if (!strcmp(mode, "stub-crc32")) {
        MlfValue *ba = run_io_capture(mlf_prim1(PRIM_BYTE_ARRAY_FROM_STRING, s_str("abc")));
        (void)run_io_capture(mlf_prim3(PRIM_BYTE_ARRAY_CRC32, ba, s_int(0), s_int(0)));
        return 0;
    }
    if (!strcmp(mode, "stub-digest")) {
        MlfValue *ba = run_io_capture(mlf_prim1(PRIM_BYTE_ARRAY_FROM_STRING, s_str("abc")));
        (void)run_io_capture(mlf_prim1(PRIM_BYTE_ARRAY_DIGEST, ba));
        return 0;
    }
    if (!strcmp(mode, "stub-invalid-action")) {
        /* Construct an ACTION node with an unknown operation code so mlf_run
         * passes expect(op_val, ACTION), dispatches into mlf_sys_run_action
         * (stub returns 0), and hits core's fail("invalid IO action"). */
        MlfObj *act = mlf_rt_value(ACTION);
        act->as.action.operation = (Primitive)999;
        act->as.action.first = NULL;
        act->as.action.second = NULL;
        (void)mlf_run(mlf_tag_whnf(act), 1);
        return 0;
    }
    fprintf(stderr, "unknown mode: %s\n", mode);
    return 2;
}
