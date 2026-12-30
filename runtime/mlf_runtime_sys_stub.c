/* Minimal stub for mlf_runtime_sys when linking core-only binaries without
 * process supervision, async completions, filesystem, or digest primitives. */
#include "mlf_runtime_internal.h"

void mlf_sys_cleanup(void) {}

void mlf_sys_trace_completion(void *ptr, uint32_t ckind) {
    (void)ptr;
    (void)ckind;
}

int mlf_sys_run_async_action(MlfObj *operation, Stack *continuations,
                             MlfValue **current, MlfValue **result) {
    (void)operation;
    (void)continuations;
    (void)current;
    (void)result;
    mlf_rt_fail("system runtime not linked");
}

MlfValue *mlf_sys_finish_async_frame(MlfValue *scope_val) {
    (void)scope_val;
    mlf_rt_fail("system runtime not linked");
}

MlfValue *mlf_sys_run_crc32(MlfObj *operation) {
    (void)operation;
    mlf_rt_fail("system runtime not linked");
}

MlfValue *mlf_sys_exec_byte_op(Primitive p, MlfValue *a, MlfValue *b, MlfValue *c) {
    (void)p;
    (void)a;
    (void)b;
    (void)c;
    mlf_rt_fail("system runtime not linked");
}

int mlf_sys_run_action(MlfObj *operation, MlfValue **result) {
    (void)result;
    if (operation->tag == IO_ACTION3) mlf_rt_fail("system runtime not linked");
    switch (operation->as.action.operation) {
    case OPEN_BYTE_READER_OR_ERROR: case OPEN_BYTE_WRITER_OR_ERROR: case CLOSE_BYTE_HANDLE_OR_ERROR:
    case SHA256_START_OR_ERROR: case SHA256_FEED_BYTE_BUF_OR_ERROR: case SHA256_FINISH_OR_ERROR:
    case SHA256_ABORT: case NEW_BYTE_BUF_OR_ERROR: case BYTE_BUF_PUT_U8:
    case BYTE_BUF_PUT_VAR_INT: case BYTE_BUF_PUT_UTF8: case BYTE_BUF_LENGTH_OR_ERROR:
    case BYTE_BUF_FINISH_OR_ERROR: case BYTE_BUF_ABORT: case WRITE_BYTE_BUF_OR_ERROR:
    case GPU_DEVICE_NEW_OR_ERROR: case GPU_RELEASE_OR_ERROR: case DECODE_IMAGE_RGBA_OR_ERROR:
    case BYTE_ARRAY_DIGEST:
    case READ_BYTE_FILE_OR_ERROR:
    case WRITE_BYTE_FILE_OR_ERROR:
    case READ_FILE:
    case WRITE_FILE:
    case FILE_EXISTS:
    case CANONICAL_PATH:
    case GET_EXECUTABLE_PATH:
    case GET_ENV:
    case SET_ENV:
    case UNSET_ENV:
    case RUN_PROCESS:
    case LIST_DIRECTORY:
    case DIRECTORY_EXISTS:
    case FILE_DIGEST:
    case ACQUIRE_FILE_LOCK:
    case RELEASE_FILE_LOCK:
    case PROCESS_SUPERVISOR:
        mlf_rt_fail("system runtime not linked");
    default:
        return 0;
    }
}
