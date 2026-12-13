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

int mlf_sys_run_action(MlfObj *operation, MlfValue **result) {
    (void)result;
    switch (operation->as.action.operation) {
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
