/* Verify split static-archive runtime linkage:
 *   - core + sys_stub: core IO/ST/IntTable/ByteArray work; sys/async/hash fail cleanly.
 *   - core + sys: env, file IO, digests, CRC32, locks, process supervisor, and GC work. */
#include "mlf_runtime_internal.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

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
    (void)run_io_capture(mlf_prim1(PRIM_RELEASE_FILE_LOCK, lock_handle));

    /* Process supervisor version query ("MLF-PROCESS-1\0version\0" -> "0\0" "1\0") */
    static const char ps_req[] = "MLF-PROCESS-1\0version\0";
    static const char ps_want[] = "0\0" "1\0";
    MlfValue *ps_reply = run_io_capture(
        mlf_prim1(PRIM_PROCESS_SUPERVISOR, mlf_string(ps_req, sizeof(ps_req) - 1)));
    require(mlf_truth(mlf_prim2(PRIM_EQ_STRING, ps_reply, mlf_string(ps_want, sizeof(ps_want) - 1))),
            "process supervisor version reply");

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
