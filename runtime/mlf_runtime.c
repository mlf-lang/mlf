/* Single-TU backward-compatible umbrella for the MLF native runtime.
 *
 * The runtime implementation is split into:
 *   - runtime/mlf_runtime_core.c : GC, values, thunks/closures, primitives, arrays,
 *                                  IntTable, ST, basic stdio/CLI IO, and mlf_run.
 *   - runtime/mlf_runtime_sys.c  : process supervisor & binding, async completions,
 *                                  OS/filesystem/file-lock/process IO, SHA-256/CRC32.
 *
 * Define MLF_RUNTIME_EXTERNAL_SYS when linking a separately compiled
 * mlf_runtime_sys.c (or mlf_runtime_sys_stub.c).
 * Define MLF_RUNTIME_EXTERNAL_PROCESS_SUPERVISOR when linking a separately
 * compiled mlf_process_supervisor.c.
 */
#define MLF_RUNTIME_SINGLE_TU 1
#include "mlf_runtime_core.c"

void mlf_require_runtime_v10_abi(void) {}

#if !defined(MLF_RUNTIME_EXTERNAL_SYS)
#include "mlf_runtime_sys.c"
#endif
