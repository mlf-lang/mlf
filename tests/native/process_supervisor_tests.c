/* Dynamic process-scope contract tests. Gates, readiness files and PID checks
 * establish ordering; elapsed waits are used only to exercise timeout APIs.
 * Each scenario runs in a bounded child of the test harness, so a regression
 * cannot hang the entire suite. The same binary supplies a few child modes. */
#include "build_runner_test_support.h"
#include "test_case_events.h"
#include "../../runtime/mlf_process_supervisor.h"
#include <math.h>
#ifndef MLF_PROCESS_SUPERVISOR_TEST_HOOKS
#error "Compile process_supervisor_tests.c and mlf_process_supervisor.c with -DMLF_PROCESS_SUPERVISOR_TEST_HOOKS"
#endif
extern void (*mlf_ps_test_after_copy_spec_hook)(void);
static unsigned after_copy_hook_hits;
static void stall_after_copy_spec_hook(void) {
    ++after_copy_hook_hits;
#ifdef _WIN32
    Sleep(80);
#else
    struct timespec wait_ts = {0, 80000000};
    nanosleep(&wait_ts, NULL);
#endif
}
#ifndef _WIN32
#include <fcntl.h>
extern int (*mlf_ps_test_kill_hook)(pid_t, int);
extern void (*mlf_ps_test_before_ready_hook)(void);
extern void (*mlf_ps_test_guard_after_ready_hook)(void);
static char kill_log_path[4096];
static int record_kill_hook(pid_t pid, int sig) {
    int fd = open(kill_log_path, O_WRONLY | O_CREAT | O_APPEND, 0600);
    if (fd >= 0) {
        char line[96];
        int n = snprintf(line, sizeof(line), "%ld %d\n", (long)pid, sig);
        if (n > 0) { ssize_t w = write(fd, line, (size_t)n); (void)w; }
        close(fd);
    }
    return kill(pid, sig);
}
static void stall_before_ready_hook(void) {
    struct timespec five = {5, 0};
    nanosleep(&five, NULL);
}
static char guard_hook_ready_path[4096];
static char guard_hook_release_path[4096];
static double guard_hook_sleep_until;
static void guard_after_ready_wait_gate_hook(void) {
    test_touch(guard_hook_ready_path);
    (void)test_await(guard_hook_release_path, 10);
}
static void guard_after_ready_cross_deadline_hook(void) {
    test_touch(guard_hook_ready_path);
    while (mlf_process_monotonic_seconds() < guard_hook_sleep_until) {
        struct timespec brief = {0, 5000000};
        nanosleep(&brief, NULL);
    }
    test_touch(guard_hook_release_path);
}
#endif

static const char *self, *fixture;
static char scratch[4096];
static unsigned checks;
static void check(int condition, const char *message) {
    if (!condition) {
        fprintf(stderr, "process supervisor test failed: %s\n", message);
        exit(1);
    }
}
static void status(mlf_process_status actual, mlf_process_status expected, const char *message) {
    if (actual != expected) {
        fprintf(stderr, "process supervisor test failed: %s: got %s, expected %s\n",
                message, mlf_process_status_string(actual), mlf_process_status_string(expected));
        exit(1);
    }
}
static void path(char *out, size_t size, const char *name) {
    int n = snprintf(out, size, "%s/%s", scratch, name);
    check(n >= 0 && (size_t)n < size, "test path length");
}
static void join_path(char *out, size_t size, const char *directory, const char *name) {
    int n = snprintf(out, size, "%s/%s", directory, name);
    check(n >= 0 && (size_t)n < size, "joined test path length");
}
static mlf_process_scope scope(unsigned jobs, unsigned pending, unsigned retained) {
    mlf_process_options options = {jobs, pending, retained};
    mlf_process_scope result = 0;
    status(mlf_process_scope_create(&options, &result), MLF_PROCESS_OK, "create scope");
    check(result != 0, "nonzero scope identity");
    return result;
}
static mlf_process_spec spec(const char *const *argv) {
    mlf_process_spec result;
    memset(&result, 0, sizeof(result));
    result.executable = argv[0];
    result.argv = argv;
    result.running_timeout_seconds = 10;
    return result;
}
static mlf_process_handle submit_spec(mlf_process_scope s, const mlf_process_spec *p) {
    mlf_process_handle result;
    memset(&result, 0, sizeof(result));
    status(mlf_process_submit(s, p, &result), MLF_PROCESS_OK, "submit process");
    check(result.scope == s, "handle belongs to submitting scope");
    return result;
}
static mlf_process_handle submit(mlf_process_scope s, const char *const *argv) {
    mlf_process_spec p = spec(argv);
    return submit_spec(s, &p);
}
static mlf_process_outcome await(mlf_process_scope s, mlf_process_handle h) {
    mlf_process_outcome result;
    memset(&result, 0, sizeof(result));
    status(mlf_process_await(s, h, 15, &result), MLF_PROCESS_OK, "await process");
    check(!result.cleanup_error, "successful native cleanup");
    check(result.finished_seconds >= result.submitted_seconds, "monotonic outcome times");
    return result;
}
static void exited(mlf_process_outcome out, int code) {
    check(out.kind == MLF_PROCESS_EXITED, "ordinary exit outcome");
    check(out.exit_code == code, "ordinary exit code");
    check(!out.launch_error && !out.cleanup_error, "ordinary outcome has no launch/cleanup error");
}
static int same_handle(mlf_process_handle a, mlf_process_handle b) {
    return a.scope == b.scope && a.generation == b.generation && a.slot == b.slot;
}
static void same_outcome(mlf_process_outcome a, mlf_process_outcome b) {
    check(a.kind == b.kind && a.exit_code == b.exit_code && a.launch_error == b.launch_error &&
          a.cleanup_error == b.cleanup_error && a.cancel_reason == b.cancel_reason &&
          a.pid == b.pid && a.peak_rss_bytes == b.peak_rss_bytes &&
          a.submitted_seconds == b.submitted_seconds && a.started_seconds == b.started_seconds &&
          a.finished_seconds == b.finished_seconds && a.cpu_seconds == b.cpu_seconds,
          "retained outcome is unchanged");
}
static void close_scope(mlf_process_scope s) {
    status(mlf_process_scope_close(s, MLF_PROCESS_CLOSE_JOIN), MLF_PROCESS_OK, "join and close scope");
}
static long read_pid(const char *file) {
    check(test_await(file, 10), "process readiness marker exists");
    char *text = test_read(file);
    check(text != NULL, "read process marker");
    long pid = strtol(text, NULL, 10);
    free(text);
    check(pid > 0, "valid process pid");
    return pid;
}
static void stopped(long pid) {
    double begin = test_now();
    while (test_alive(pid) && test_now() - begin < 10) test_pause();
    check(!test_alive(pid), "managed process stopped");
}
static void tree_pids(const char *file, long pids[3]) {
    char nested[4200];
    pids[0] = read_pid(file);
    int n = snprintf(nested, sizeof(nested), "%s.child", file);
    check(n >= 0 && (size_t)n < sizeof(nested), "child path length");
    pids[1] = read_pid(nested);
    n = snprintf(nested, sizeof(nested), "%s.grandchild", file);
    check(n >= 0 && (size_t)n < sizeof(nested), "grandchild path length");
    pids[2] = read_pid(nested);
}
static void tree_stopped(long pids[3]) {
    for (unsigned i = 0; i < 3; ++i) stopped(pids[i]);
}
static void empty_scope(void) {
    mlf_process_scope s = scope(1, 1, 2);
    mlf_process_event event;
    status(mlf_process_poll(s, &event), MLF_PROCESS_EMPTY, "empty poll");
    status(mlf_process_wait_next(s, 0.02, &event), MLF_PROCESS_EMPTY, "empty wait");
    close_scope(s);
}
static void dynamic_submission(void) {
    char alive[4096], release[4096], prerequisite[4096];
    path(alive, sizeof(alive), "C-running"); path(release, sizeof(release), "C-release");
    path(prerequisite, sizeof(prerequisite), "A-result");
    mlf_process_scope s = scope(2, 4, 8);
    const char *c_args[] = {fixture, "gate", alive, release, NULL};
    const char *a_args[] = {fixture, "signal", prerequisite, NULL};
    mlf_process_handle c = submit(s, c_args), a = submit(s, a_args);
    check(test_await(alive, 10), "unrelated C is running");
    mlf_process_outcome first = await(s, a);
    exited(first, 0);
    check(test_exists(prerequisite), "A result available before B submission");
    /* B is constructed only after inspecting A, not predeclared in a DAG. */
    const char *b_args[] = {fixture, first.exit_code ? "exit" : "require", prerequisite, NULL};
    mlf_process_handle b = submit(s, b_args);
    exited(await(s, b), 0);
    mlf_process_outcome pending;
    status(mlf_process_await(s, c, 0, &pending), MLF_PROCESS_WOULD_BLOCK, "C remains alive while dynamic B completes");
    test_touch(release);
    exited(await(s, c), 0);
    close_scope(s);
}
static void serial_dynamic(void) {
    char result[4096]; path(result, sizeof(result), "serial-prerequisite");
    mlf_process_scope s = scope(1, 1, 4);
    const char *a[] = {fixture, "signal", result, NULL}, *b[] = {fixture, "require", result, NULL};
    mlf_process_handle first = submit(s, a);
    exited(await(s, first), 0);
    mlf_process_handle second = submit(s, b);
    exited(await(s, second), 0);
    close_scope(s);
}
static void admission_bound(void) {
    char ready[4][4096], release[4][4096];
    mlf_process_handle handles[4];
    mlf_process_scope s = scope(2, 2, 8);
    for (unsigned i = 0; i < 4; ++i) {
        char name[40]; snprintf(name, sizeof(name), "ready-%u", i); path(ready[i], sizeof(ready[i]), name);
        snprintf(name, sizeof(name), "release-%u", i); path(release[i], sizeof(release[i]), name);
        const char *args[] = {fixture, "gate", ready[i], release[i], NULL};
        handles[i] = submit(s, args);
    }
    check(test_await(ready[0], 10) && test_await(ready[1], 10), "two concurrent processes start");
    check(!test_exists(ready[2]) && !test_exists(ready[3]), "queued processes do not exceed jobs bound");
    const char *extra_args[] = {fixture, "exit", "0", NULL};
    mlf_process_spec extra = spec(extra_args); mlf_process_handle rejected;
    status(mlf_process_submit(s, &extra, &rejected), MLF_PROCESS_QUEUE_FULL, "bounded pending queue");
    test_touch(release[0]); exited(await(s, handles[0]), 0);
    /* Service admission without requiring a completion event to be consumed. */
    mlf_process_outcome pending;
    status(mlf_process_await(s, handles[2], 0.02, &pending), MLF_PROCESS_WAIT_TIMEOUT, "third task admitted and waiting");
    check(test_await(ready[2], 10), "completion admits next queued process");
    check(!test_exists(ready[3]), "admission never exceeds two running processes");
    test_touch(release[1]); exited(await(s, handles[1]), 0);
    status(mlf_process_await(s, handles[3], 0.02, &pending), MLF_PROCESS_WAIT_TIMEOUT, "fourth task admitted and waiting");
    check(test_await(ready[3], 10), "second completion admits fourth process");
    for (unsigned i = 2; i < 4; ++i) { test_touch(release[i]); exited(await(s, handles[i]), 0); }
    exited(await(s, submit(s, extra_args)), 0);
    close_scope(s);
    /* A zero-capacity queue still admits work directly into a free slot. */
    s = scope(1, 0, 3);
    char noqueue_ready[4096], noqueue_release[4096];
    path(noqueue_ready, sizeof(noqueue_ready), "noqueue-ready");
    path(noqueue_release, sizeof(noqueue_release), "noqueue-release");
    const char *gate[] = {fixture, "gate", noqueue_ready, noqueue_release, NULL};
    mlf_process_handle active = submit(s, gate);
    check(test_await(noqueue_ready, 10), "zero-queue scope immediately launches with a free slot");
    status(mlf_process_submit(s, &extra, &rejected), MLF_PROCESS_QUEUE_FULL, "zero-queue scope never retains pending work");
    status(mlf_process_cancel(s, active, 40), MLF_PROCESS_OK, "release zero-queue active slot");
    exited(await(s, submit(s, extra_args)), 0);
    close_scope(s);
}
static void retained_limit(void) {
    mlf_process_scope s = scope(1, 1, 2);
    const char *args[] = {fixture, "exit", "0", NULL};
    mlf_process_handle first = submit(s, args), second;
    mlf_process_outcome initial = await(s, first);
    second = submit(s, args); exited(await(s, second), 0);
    mlf_process_spec p = spec(args); mlf_process_handle rejected;
    status(mlf_process_submit(s, &p, &rejected), MLF_PROCESS_RETENTION_FULL, "retained outcomes are independently bounded");
    same_outcome(initial, await(s, first));
    close_scope(s);
}
static void repeat_await(void) {
    mlf_process_scope s = scope(1, 2, 4);
    const char *args[] = {fixture, "exit", "23", NULL};
    mlf_process_handle h = submit(s, args);
    mlf_process_outcome a = await(s, h); exited(a, 23);
    for (unsigned i = 0; i < 6; ++i) same_outcome(a, await(s, h));
    mlf_process_event event;
    status(mlf_process_poll(s, &event), MLF_PROCESS_OK, "await preserves completion event");
    check(same_handle(event.handle, h), "completion has original handle"); same_outcome(a, event.outcome);
    status(mlf_process_poll(s, &event), MLF_PROCESS_EMPTY, "completion event delivered exactly once");
    same_outcome(a, await(s, h)); close_scope(s);
}
static void launch_and_exit(void) {
    mlf_process_scope s = scope(2, 3, 6);
    const char *missing[] = {"mlf-process-intentionally-missing-7b79", NULL};
    mlf_process_outcome failed = await(s, submit(s, missing));
    check(failed.kind == MLF_PROCESS_LAUNCH_FAILED && failed.launch_error != 0, "missing executable is a launch error");
    const char *exit126[] = {fixture, "exit", "126", NULL}, *exit127[] = {fixture, "exit", "127", NULL};
    exited(await(s, submit(s, exit126)), 126);
    exited(await(s, submit(s, exit127)), 127);
    char invalid_path[4096]; path(invalid_path, sizeof(invalid_path), "nonexistent/path");
    mlf_process_spec p = spec(exit126); p.cwd = invalid_path;
    failed = await(s, submit_spec(s, &p));
    check(failed.kind == MLF_PROCESS_LAUNCH_FAILED && failed.launch_error != 0, "invalid working directory is a launch error");
    p = spec(exit126); p.input = invalid_path;
    failed = await(s, submit_spec(s, &p));
    check(failed.kind == MLF_PROCESS_LAUNCH_FAILED && failed.launch_error != 0, "invalid stdin path is a launch error");
    char text_executable[4096]; path(text_executable, sizeof(text_executable), "not-an-executable.exe");
    FILE *f = test_open(text_executable, "wb"); check(f != NULL, "create malformed executable");
    check(fputs("exit 0\n", f) >= 0 && !fclose(f), "write malformed executable");
#ifndef _WIN32
    check(!chmod(text_executable, 0700), "make shebang-free text executable");
#endif
    const char *text_args[] = {text_executable, NULL};
    failed = await(s, submit(s, text_args));
    check(failed.kind == MLF_PROCESS_LAUNCH_FAILED && failed.launch_error != 0, "malformed executable cannot trigger an implicit shell");
    close_scope(s);
}
static void nonzero_is_data(void) {
    char marker[4096]; path(marker, sizeof(marker), "sibling-ran");
    mlf_process_scope s = scope(1, 2, 4);
    const char *bad[] = {fixture, "exit", "23", NULL}, *good[] = {fixture, "signal", marker, NULL};
    mlf_process_handle a = submit(s, bad), b = submit(s, good);
    exited(await(s, a), 23); exited(await(s, b), 0);
    check(test_exists(marker), "nonzero exit does not cancel unrelated work"); close_scope(s);
}
static void cancel_queued(void) {
    char ready[4096], release[4096], forbidden[4096];
    path(ready, sizeof(ready), "running"); path(release, sizeof(release), "release"); path(forbidden, sizeof(forbidden), "forbidden");
    mlf_process_scope s = scope(1, 2, 4);
    const char *gate[] = {fixture, "gate", ready, release, NULL}, *queued[] = {fixture, "signal", forbidden, NULL};
    mlf_process_handle a = submit(s, gate), b = submit(s, queued);
    check(test_await(ready, 10), "first process running before queued cancellation");
    status(mlf_process_cancel(s, b, 41), MLF_PROCESS_OK, "cancel queued process");
    mlf_process_outcome out = await(s, b);
    check(out.kind == MLF_PROCESS_CANCELLED && out.cancel_reason == 41 && !out.pid, "queued cancellation has no child pid");
    test_touch(release); exited(await(s, a), 0); same_outcome(out, await(s, b));
    check(!test_exists(forbidden), "cancelled queued work is never launched"); close_scope(s);
}
static void cancel_running(void) {
    char marker[4096]; path(marker, sizeof(marker), "tree");
    mlf_process_scope s = scope(1, 1, 2);
    const char *args[] = {fixture, "tree", marker, NULL};
    mlf_process_handle h = submit(s, args); long pids[3]; tree_pids(marker, pids);
    status(mlf_process_cancel(s, h, 42), MLF_PROCESS_OK, "cancel running tree and join");
    tree_stopped(pids);
    mlf_process_outcome out = await(s, h);
    check(out.kind == MLF_PROCESS_CANCELLED && out.cancel_reason == 42 && out.pid, "running cancellation outcome");
    status(mlf_process_cancel(s, h, 99), MLF_PROCESS_OK, "repeat cancellation is idempotent");
    same_outcome(out, await(s, h)); close_scope(s);
}
static void request_cancel(void) {
    char marker[4096], forbidden[4096];
    path(marker, sizeof(marker), "request-tree"); path(forbidden, sizeof(forbidden), "request-forbidden");
    mlf_process_scope s = scope(1, 2, 4), other = scope(1, 1, 2);
    const char *tree[] = {fixture, "tree", marker, NULL}, *queued[] = {fixture, "signal", forbidden, NULL};
    mlf_process_handle running = submit(s, tree), pending = submit(s, queued);
    long pids[3]; tree_pids(marker, pids);
    status(mlf_process_request_cancel(other, running, 60), MLF_PROCESS_INVALID_HANDLE, "request rejects cross-scope handle");
    status(mlf_process_request_cancel(s, pending, 61), MLF_PROCESS_OK, "request queued cancellation");
    status(mlf_process_request_cancel(s, pending, 62), MLF_PROCESS_OK, "queued request is idempotent");
    status(mlf_process_request_cancel(s, running, 63), MLF_PROCESS_OK, "request running cancellation without a join");
    status(mlf_process_request_cancel(s, running, 64), MLF_PROCESS_OK, "running request is idempotent");
    check(!test_exists(forbidden), "request cancellation never admits cancelled queued work");
    /* The coordinator can perform unrelated work before it chooses to await
     * cleanup; only await/poll subsequently commits the running outcome. */
    const char *ok[] = {fixture, "exit", "0", NULL};
    exited(await(other, submit(other, ok)), 0);
    mlf_process_outcome a = await(s, running), b = await(s, pending);
    check(a.kind == MLF_PROCESS_CANCELLED && a.cancel_reason == 63, "first running cancellation reason wins");
    check(b.kind == MLF_PROCESS_CANCELLED && b.cancel_reason == 61 && !b.pid, "first queued cancellation reason wins");
    tree_stopped(pids);
    status(mlf_process_request_cancel(s, running, 65), MLF_PROCESS_OK, "request after completion preserves outcome");
    same_outcome(a, await(s, running));
    mlf_process_event event;
    status(mlf_process_poll(s, &event), MLF_PROCESS_OK, "queued request produces one event");
    check(same_handle(event.handle, pending), "queued cancellation is committed first");
    status(mlf_process_poll(s, &event), MLF_PROCESS_OK, "running request produces one event");
    check(same_handle(event.handle, running), "running event follows cleanup");
    status(mlf_process_poll(s, &event), MLF_PROCESS_EMPTY, "request events are exactly once");
    close_scope(s); close_scope(other);
    status(mlf_process_request_cancel(s, running, 66), MLF_PROCESS_INVALID_SCOPE, "request rejects closed scope");
}
static void cancel_scope(void) {
    char marker[4096], forbidden[4096]; path(marker, sizeof(marker), "tree"); path(forbidden, sizeof(forbidden), "forbidden");
    mlf_process_scope s = scope(1, 2, 4);
    const char *tree[] = {fixture, "tree", marker, NULL}, *queued[] = {fixture, "signal", forbidden, NULL};
    mlf_process_handle a = submit(s, tree), b = submit(s, queued); long pids[3]; tree_pids(marker, pids);
    status(mlf_process_cancel_scope(s, 43), MLF_PROCESS_OK, "cancel and join entire scope");
    tree_stopped(pids);
    mlf_process_outcome x = await(s, a), y = await(s, b);
    check(x.kind == MLF_PROCESS_CANCELLED && y.kind == MLF_PROCESS_CANCELLED, "scope cancels queued and running work");
    check(x.cancel_reason == 43 && y.cancel_reason == 43, "scope cancellation reason retained");
    mlf_process_spec p = spec(queued); mlf_process_handle rejected;
    status(mlf_process_submit(s, &p, &rejected), MLF_PROCESS_SCOPE_CLOSED, "cancelled scope rejects admission");
    status(mlf_process_cancel_scope(s, 44), MLF_PROCESS_OK, "scope cancellation is idempotent");
    same_outcome(x, await(s, a)); same_outcome(y, await(s, b));
    check(!test_exists(forbidden), "scope-cancelled queued child never launches"); close_scope(s);
}
static void cancel_completed(void) {
    mlf_process_scope s = scope(1, 1, 3);
    const char *args[] = {fixture, "exit", "0", NULL};
    mlf_process_handle h = submit(s, args); mlf_process_outcome out = await(s, h);
    status(mlf_process_cancel(s, h, 44), MLF_PROCESS_OK, "cancelling committed completion succeeds");
    same_outcome(out, await(s, h)); exited(await(s, submit(s, args)), 0);
    char marker[4096], release[4096]; path(marker, sizeof(marker), "uncommitted-pid"); path(release, sizeof(release), "uncommitted-release");
    const char *gate[] = {self, "--child", "pid-gate", marker, release, NULL};
    h = submit(s, gate); long pid = read_pid(marker);
    test_touch(release); stopped(pid);
    /* No supervisor call has observed this OS exit yet. Cancellation is
     * accepted before terminal commit, so the final result stays cancelled. */
    status(mlf_process_cancel(s, h, 51), MLF_PROCESS_OK, "cancel exited but uncommitted child");
    out = await(s, h);
    check(out.kind == MLF_PROCESS_CANCELLED && out.cancel_reason == 51, "uncommitted OS success cannot resurrect accepted cancellation");
    close_scope(s);
}
static void running_timeout(void) {
    char marker[4096]; path(marker, sizeof(marker), "timeout-tree");
    mlf_process_scope s = scope(1, 1, 2);
    const char *args[] = {fixture, "tree", marker, NULL};
    mlf_process_spec p = spec(args); p.running_timeout_seconds = 1;
    mlf_process_handle h = submit_spec(s, &p); long pids[3]; tree_pids(marker, pids);
    mlf_process_outcome out = await(s, h);
    check(out.kind == MLF_PROCESS_TIMED_OUT && !out.cancel_reason, "running deadline is explicit timeout");
    tree_stopped(pids);
    status(mlf_process_cancel(s, h, 45), MLF_PROCESS_OK, "timeout completion survives later cancellation");
    same_outcome(out, await(s, h)); close_scope(s);
#ifndef _WIN32
    /* Opening a FIFO for stdin blocks before exec. Ownership/cancellation
     * must already work, rather than waiting for successful exec first. */
    char fifo[4096]; path(fifo, sizeof(fifo), "blocked-exec-input");
    check(!mkfifo(fifo, 0600), "create pre-exec blocking FIFO");
    s = scope(1, 1, 2);
    const char *copy[] = {fixture, "copy", NULL}; p = spec(copy);
    p.input = fifo; p.running_timeout_seconds = 0.05;
    out = await(s, submit_spec(s, &p));
    check(out.kind == MLF_PROCESS_TIMED_OUT && out.pid, "cancellation can stop a child blocked before exec");
    stopped((long)out.pid); close_scope(s);
#endif
}
static void queued_timeout(void) {
    char ready[4096], release[4096], forbidden[4096];
    path(ready, sizeof(ready), "running"); path(release, sizeof(release), "release"); path(forbidden, sizeof(forbidden), "forbidden");
    mlf_process_scope s = scope(1, 2, 4);
    const char *gate[] = {fixture, "gate", ready, release, NULL}, *queued[] = {fixture, "signal", forbidden, NULL};
    mlf_process_handle a = submit(s, gate);
    mlf_process_spec p = spec(queued); p.total_timeout_seconds = 0.05;
    mlf_process_handle b = submit_spec(s, &p);
    mlf_process_outcome out = await(s, b);
    check(out.kind == MLF_PROCESS_TIMED_OUT && !out.pid, "total deadline includes queued time");
    check(!test_exists(forbidden), "queued timeout does not launch child");
    test_touch(release); exited(await(s, a), 0); same_outcome(out, await(s, b));
    check(!test_exists(forbidden), "expired queue entry never resurrects after permit release"); close_scope(s);
}
static void running_timeout_excludes_queue(void) {
    char ready[4096], release[4096], marker[4096];
    path(ready, sizeof(ready), "running"); path(release, sizeof(release), "release"); path(marker, sizeof(marker), "queued-output");
    mlf_process_scope s = scope(1, 2, 4);
    const char *gate[] = {fixture, "gate", ready, release, NULL}, *queued[] = {fixture, "signal", marker, NULL};
    mlf_process_handle a = submit(s, gate);
    mlf_process_spec p = spec(queued); p.running_timeout_seconds = 0.2;
    mlf_process_handle b = submit_spec(s, &p);
    mlf_process_outcome pending;
    status(mlf_process_await(s, b, 0.35, &pending), MLF_PROCESS_WAIT_TIMEOUT, "running timeout does not include queue time");
    check(!test_exists(marker), "task remains queued during wait bound");
    test_touch(release); exited(await(s, a), 0); exited(await(s, b), 0);
    check(test_exists(marker), "queued task runs after permit becomes available"); close_scope(s);
}
static void wait_bound(void) {
    char ready[4096], release[4096]; path(ready, sizeof(ready), "running"); path(release, sizeof(release), "release");
    mlf_process_scope s = scope(1, 1, 2);
    const char *args[] = {fixture, "gate", ready, release, NULL};
    mlf_process_handle h = submit(s, args); mlf_process_event event; mlf_process_outcome out;
    check(test_await(ready, 10), "wait-bound child ready");
    status(mlf_process_poll(s, &event), MLF_PROCESS_WOULD_BLOCK, "nonblocking poll of live work");
    status(mlf_process_wait_next(s, 0.02, &event), MLF_PROCESS_WAIT_TIMEOUT, "event wait bound");
    status(mlf_process_await(s, h, 0, &out), MLF_PROCESS_WOULD_BLOCK, "wait timeout does not cancel process");
    test_touch(release); exited(await(s, h), 0); close_scope(s);
    /* An active wait must service every scope. A depends on B's queued
     * successor, whose admission must progress without an explicit B call. */
    char a_ready[4096], a_release[4096], b_ready[4096], b_release[4096];
    path(a_ready, sizeof(a_ready), "scope-A-ready"); path(a_release, sizeof(a_release), "scope-A-release");
    path(b_ready, sizeof(b_ready), "scope-B-ready"); path(b_release, sizeof(b_release), "scope-B-release");
    mlf_process_scope a = scope(1, 2, 4), b = scope(1, 2, 4);
    const char *a_gate[] = {fixture, "gate", a_ready, a_release, NULL};
    const char *b_gate[] = {fixture, "gate", b_ready, b_release, NULL};
    const char *b_successor[] = {fixture, "signal", a_release, NULL};
    mlf_process_handle b_first = submit(b, b_gate), b_second = submit(b, b_successor), a_first = submit(a, a_gate);
    check(test_await(a_ready, 10) && test_await(b_ready, 10), "cross-scope dependency gates ready");
    test_touch(b_release);
    status(mlf_process_await(a, a_first, 2, &out), MLF_PROCESS_OK, "waiting one scope services queued successor in another");
    exited(out, 0); exited(await(b, b_first), 0); exited(await(b, b_second), 0);
    close_scope(a); close_scope(b);
}
static void no_resurrection(void) {
    char ready[4096], release[4096]; path(ready, sizeof(ready), "running"); path(release, sizeof(release), "release");
    mlf_process_scope s = scope(1, 1, 2);
    const char *args[] = {fixture, "gate", ready, release, NULL};
    mlf_process_handle h = submit(s, args); check(test_await(ready, 10), "cancellation race child is running");
    status(mlf_process_cancel(s, h, 46), MLF_PROCESS_OK, "accept cancellation before success gate");
    test_touch(release);
    mlf_process_outcome out = await(s, h);
    check(out.kind == MLF_PROCESS_CANCELLED && out.cancel_reason == 46, "late success cannot replace accepted cancellation");
    mlf_process_event event;
    status(mlf_process_wait_next(s, 1, &event), MLF_PROCESS_OK, "cancelled event available");
    same_outcome(out, event.outcome);
    status(mlf_process_poll(s, &event), MLF_PROCESS_EMPTY, "no late second event");
    same_outcome(out, await(s, h)); close_scope(s);
}
static void handle_validation(void) {
    mlf_process_scope a = scope(1, 1, 2), b = scope(1, 1, 2);
    const char *args[] = {fixture, "exit", "0", NULL};
    mlf_process_handle h = submit(a, args); mlf_process_outcome out;
    status(mlf_process_await(b, h, 0, &out), MLF_PROCESS_INVALID_HANDLE, "cross-scope await rejected");
    status(mlf_process_cancel(b, h, 47), MLF_PROCESS_INVALID_HANDLE, "cross-scope cancellation rejected");
    mlf_process_handle forged = h; forged.generation ^= UINT64_C(0x4000000000000000);
    status(mlf_process_await(a, forged, 0, &out), MLF_PROCESS_INVALID_HANDLE, "stale generation rejected");
    forged = h; forged.slot = UINT32_MAX;
    status(mlf_process_cancel(a, forged, 47), MLF_PROCESS_INVALID_HANDLE, "invalid slot rejected");
    exited(await(a, h), 0); close_scope(a);
    status(mlf_process_await(a, h, 0, &out), MLF_PROCESS_INVALID_SCOPE, "closed scope handle rejected");
    mlf_process_scope c = scope(1, 1, 2);
    check(c != a && c != b, "closed scope identity is never reused");
    mlf_process_handle fresh = submit(c, args);
    check(!same_handle(h, fresh), "new scope cannot alias old handle");
    status(mlf_process_await(c, h, 0, &out), MLF_PROCESS_INVALID_HANDLE, "old handle invalid in replacement scope");
    exited(await(c, fresh), 0); close_scope(c); close_scope(b);
}
static void large_output(void) {
    char output[4096], error[4096]; path(output, sizeof(output), "stdout"); path(error, sizeof(error), "stderr");
    mlf_process_scope s = scope(1, 1, 2);
    const char *args[] = {self, "--child", "large-output", NULL};
    mlf_process_spec p = spec(args); p.output = output; p.error = error;
    exited(await(s, submit_spec(s, &p)), 0);
    const char *files[] = {output, error};
    for (unsigned i = 0; i < 2; ++i) {
        FILE *f = test_open(files[i], "rb"); check(f != NULL, "large output file exists");
        size_t count = 0; int c;
        while ((c = fgetc(f)) != EOF) { check(c == (i ? 'e' : 'o'), "large stream contents intact"); ++count; }
        check(!ferror(f) && count == 2U * 1024U * 1024U, "both streams exceed pipe capacity without truncation");
        fclose(f);
    }
    close_scope(s);
}
static void owner_death(void) {
    char marker[4096], second[4096];
    path(marker, sizeof(marker), "orphan-tree"); path(second, sizeof(second), "orphan-second-scope");
    char *args[] = {(char *)self, "--owner", (char *)fixture, marker, second, NULL};
    test_process owner = test_spawn(args); long pids[3], other[3]; tree_pids(marker, pids); tree_pids(second, other);
    test_kill(owner); check(test_wait(owner, 10) != 0, "scope coordinator was killed abruptly");
    tree_stopped(pids); tree_stopped(other);
}
static void normal_close_joins(void) {
    char marker[4096], descendant[4096]; path(marker, sizeof(marker), "normal-tree"); path(descendant, sizeof(descendant), "queued-finished");
    mlf_process_scope s = scope(1, 2, 4);
    const char *tree[] = {fixture, "tree-exit", marker, NULL}, *queued[] = {fixture, "signal", descendant, NULL};
    (void)submit(s, tree); (void)submit(s, queued);
    close_scope(s);
    long pids[3]; tree_pids(marker, pids); tree_stopped(pids);
    check(test_exists(descendant), "normal close joins queued children instead of dropping them");
}
static void cancel_close_joins(void) {
    char marker[4096], forbidden[4096]; path(marker, sizeof(marker), "cancel-close-tree"); path(forbidden, sizeof(forbidden), "forbidden");
    mlf_process_scope s = scope(1, 2, 4);
    const char *tree[] = {fixture, "tree", marker, NULL}, *queued[] = {fixture, "signal", forbidden, NULL};
    mlf_process_handle h = submit(s, tree); (void)submit(s, queued);
    long pids[3]; tree_pids(marker, pids);
    status(mlf_process_scope_close(s, MLF_PROCESS_CLOSE_CANCEL), MLF_PROCESS_OK, "cancel-close synchronously joins children");
    tree_stopped(pids); check(!test_exists(forbidden), "cancel-close never launches queued children");
    mlf_process_outcome out;
    status(mlf_process_await(s, h, 0, &out), MLF_PROCESS_INVALID_SCOPE, "cancel-close invalidates handles");
}
static void copied_submission(void) {
    char ready[4096], release[4096], output[4096];
    path(ready, sizeof(ready), "running"); path(release, sizeof(release), "release"); path(output, sizeof(output), "copied-argv");
    mlf_process_scope s = scope(1, 2, 4);
    const char *gate[] = {fixture, "gate", ready, release, NULL}; mlf_process_handle first = submit(s, gate);
    char payload[64] = "original argument", outcopy[4096]; strcpy(outcopy, output);
    const char *args[] = {fixture, "echo", payload, NULL}; mlf_process_spec p = spec(args); p.output = outcopy; p.error = outcopy;
    mlf_process_handle copied = submit_spec(s, &p);
    strcpy(payload, "mutated argument"); strcpy(outcopy, "invalid/changed-output"); args[1] = "invalid-command"; p.executable = "invalid/changed-executable";
    test_touch(release); exited(await(s, first), 0); exited(await(s, copied), 0);
    char *text = test_read(output); check(text && strstr(text, "original argument\n") && !strstr(text, "mutated"), "submit copies argument and path buffers"); free(text); close_scope(s);
    /* Copied metadata has a byte limit independent of both queue length and
     * retained result count. Large queued arguments are never passed to exec. */
    s = scope(1, 3, 6);
    path(ready, sizeof(ready), "metadata-running"); path(release, sizeof(release), "metadata-release");
    const char *metadata_gate[] = {fixture, "gate", ready, release, NULL}; (void)submit(s, metadata_gate);
    size_t size = 9U * 1024U * 1024U;
    char *large = malloc(size + 1); check(large != NULL, "allocate metadata-bound fixture");
    memset(large, 'x', size); large[size] = 0;
    const char *large_args[] = {fixture, "echo", large, NULL}; p = spec(large_args);
    mlf_process_handle queued = submit_spec(s, &p), rejected;
    status(mlf_process_submit(s, &p, &rejected), MLF_PROCESS_QUEUE_FULL, "pending metadata byte bound is enforced");
    status(mlf_process_cancel(s, queued, 48), MLF_PROCESS_OK, "cancel oversized queued metadata holder");
    queued = submit_spec(s, &p);
    status(mlf_process_cancel(s, queued, 49), MLF_PROCESS_OK, "metadata bytes released after terminal outcome");
    free(large);
    status(mlf_process_cancel_scope(s, 50), MLF_PROCESS_OK, "cleanup metadata-bound scope"); close_scope(s);
}
static void unicode_and_streams(void) {
    char cwd[4096], log[4096]; path(cwd, sizeof(cwd), "space \xe4\xb8\xad\xe6\x96\x87"); test_mkdir(cwd);
    int n = snprintf(log, sizeof(log), "%s/merged \xe6\x97\xa5\xe5\xbf\x97.txt", cwd); check(n >= 0 && (size_t)n < sizeof(log), "unicode log path");
    mlf_process_scope s = scope(1, 1, 2);
    const char *args[] = {fixture, "echo", "hello space", "quote\"slash\\", "\xe4\xb8\xad\xe6\x96\x87", "", NULL};
    mlf_process_spec p = spec(args); p.cwd = cwd; p.output = p.error = "merged \xe6\x97\xa5\xe5\xbf\x97.txt";
    exited(await(s, submit_spec(s, &p)), 0);
    char *text = test_read(log);
    check(text && strstr(text, "hello space\nquote\"slash\\\n\xe4\xb8\xad\xe6\x96\x87\n\n") && strstr(text, "stderr\n"), "Unicode cwd, literal argv and merged relative streams");
    free(text); close_scope(s);
}
static void long_stream_paths(void) {
    /* Exercise the standalone supervisor, not just the build runner that
     * includes it. Stream paths exceed MAX_PATH while cwd/executable stay short. */
    char relative[1024] = "long streams \xe4\xb8\xad\xe6\x96\x87", directory[4096];
#ifdef _WIN32
    wchar_t before[4096], after[4096];
    DWORD length = GetCurrentDirectoryW(4096, before);
    check(length > 0 && length < 4096, "capture parent working directory");
#endif
    path(directory, sizeof(directory), relative); test_mkdir(directory);
    for (unsigned i = 0; i < 5; ++i) {
        strcat(relative, "/0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef");
        path(directory, sizeof(directory), relative); test_mkdir(directory);
    }
    char input[4096], output[4096], error[4096], relative_input[1200], relative_output[1200], relative_error[1200], merged[1200];
    join_path(input, sizeof(input), directory, "input.txt");
    join_path(output, sizeof(output), directory, "output.txt");
    join_path(error, sizeof(error), directory, "error.txt");
    join_path(relative_input, sizeof(relative_input), relative, "input.txt");
    join_path(relative_output, sizeof(relative_output), relative, "relative.txt");
    join_path(relative_error, sizeof(relative_error), relative, "relative.stderr");
    join_path(merged, sizeof(merged), relative, "merged.txt");
    FILE *f = test_open(input, "wb"); check(f != NULL, "create long stream input");
    check(fputs("binary\r\nlong input\n", f) >= 0 && !fclose(f), "write long stream input");
    mlf_process_scope s = scope(1, 1, 5);
    const char *copy[] = {fixture, "copy", NULL};
    mlf_process_spec p = spec(copy); p.cwd = scratch; p.input = input; p.output = output; p.error = error;
    exited(await(s, submit_spec(s, &p)), 0);
    char *text = test_read(output); check(text && !strcmp(text, "binary\r\nlong input\n"), "long absolute stream transport"); free(text);
    text = test_read(error); check(text && !*text, "long absolute stderr"); free(text);
    p.input = relative_input; p.output = relative_output; p.error = relative_error;
    exited(await(s, submit_spec(s, &p)), 0);
    path(output, sizeof(output), relative_output); text = test_read(output);
    check(text && !strcmp(text, "binary\r\nlong input\n"), "long relative stream transport"); free(text);
    path(error, sizeof(error), relative_error); text = test_read(error); check(text && !*text, "long relative stderr"); free(text);
    const char *echo[] = {fixture, "echo", "long supervisor stdout", NULL};
    p = spec(echo); p.cwd = scratch; p.output = merged; p.error = merged;
    exited(await(s, submit_spec(s, &p)), 0);
    path(output, sizeof(output), merged); text = test_read(output);
    check(text && strstr(text, "long supervisor stdout\n") && strstr(text, "stderr\n"), "long merged stream transport"); free(text);
    join_path(input, sizeof(input), directory, "missing-input.txt");
    p = spec(copy); p.cwd = scratch; p.input = input;
    mlf_process_outcome missing = await(s, submit_spec(s, &p));
    check(missing.kind == MLF_PROCESS_LAUNCH_FAILED, "missing long input is a launch failure");
#ifdef _WIN32
    check(missing.pid == 0 && missing.launch_error == ERROR_FILE_NOT_FOUND, "missing long input preserves Win32 error before process creation");
    length = GetCurrentDirectoryW(4096, after);
    check(length > 0 && length < 4096 && !wcscmp(before, after), "stream setup restores parent cwd after success and failure");
    p = spec(copy); p.cwd = scratch; p.input = "NUL"; p.output = "NUL"; p.error = "NUL";
    exited(await(s, submit_spec(s, &p)), 0);
    length = GetCurrentDirectoryW(4096, after);
    check(length > 0 && length < 4096 && !wcscmp(before, after), "NUL stream setup restores parent cwd");
#else
    check(missing.launch_error == ENOENT, "missing long input preserves POSIX error");
#endif
    close_scope(s);
    puts("Long-path process supervisor stream transport passed");
}
static void redirected_input(void) {
    char input[4096], output[4096]; path(input, sizeof(input), "input"); path(output, sizeof(output), "output");
    FILE *f = test_open(input, "wb"); check(f != NULL, "create input file"); check(fputs("binary\r\ninput\n", f) >= 0 && !fclose(f), "write input file");
    mlf_process_scope s = scope(1, 1, 2); const char *args[] = {fixture, "copy", NULL}; mlf_process_spec p = spec(args);
    p.cwd = scratch; p.input = "input"; p.output = "output";
    exited(await(s, submit_spec(s, &p)), 0);
    char *text = test_read(output); check(text && !strcmp(text, "binary\r\ninput\n"), "binary stdin redirection relative to cwd"); free(text); close_scope(s);
    long_stream_paths();
}
static void environment_policy(void) {
    char ready[4096], release[4096]; path(ready, sizeof(ready), "running"); path(release, sizeof(release), "release");
#ifdef _WIN32
    check(SetEnvironmentVariableA("MLF_ASYNC_INHERITED", "parent") != 0, "set inherited environment fixture");
#else
    check(!setenv("MLF_ASYNC_INHERITED", "parent", 1), "set inherited environment fixture");
#endif
    mlf_process_scope s = scope(1, 2, 5);
    const char *inherit[] = {self, "--child", "env-inherited", NULL}; exited(await(s, submit(s, inherit)), 0);
    const char *gate[] = {fixture, "gate", ready, release, NULL}; mlf_process_handle first = submit(s, gate);
    char entry[64] = "MLF_ASYNC_REPLACED=original";
    const char *env[] = {entry, NULL}, *args[] = {self, "--child", "env-replaced", NULL};
    mlf_process_spec p = spec(args); p.environment = MLF_PROCESS_ENV_REPLACE; p.env = env;
    mlf_process_handle second = submit_spec(s, &p); strcpy(entry, "MLF_ASYNC_REPLACED=mutated"); env[0] = "MLF_ASYNC_REPLACED=changed";
    test_touch(release); exited(await(s, first), 0); exited(await(s, second), 0);
    const char *empty[] = {self, "--child", "env-empty", NULL}; p = spec(empty); p.environment = MLF_PROCESS_ENV_REPLACE;
    exited(await(s, submit_spec(s, &p)), 0);
    char bin[4096], executable[4200], basename[80], replacement_path[4200];
    path(bin, sizeof(bin), "replacement-path-bin"); test_mkdir(bin);
    int n = snprintf(basename, sizeof(basename), "mlf-async-path-probe-%ld.exe", test_pid());
    check(n >= 0 && (size_t)n < sizeof(basename), "PATH fixture basename");
    n = snprintf(executable, sizeof(executable), "%s/%s", bin, basename);
    check(n >= 0 && (size_t)n < sizeof(executable), "PATH fixture executable path");
    FILE *from = test_open(fixture, "rb"), *to = test_open(executable, "wb");
    check(from && to, "open PATH fixture binary copy");
    unsigned char buffer[8192]; size_t count;
    while ((count = fread(buffer, 1, sizeof(buffer), from)) != 0)
        check(fwrite(buffer, 1, count, to) == count, "copy PATH fixture bytes");
    check(!ferror(from) && !fclose(from) && !fclose(to), "finish PATH fixture copy");
#ifndef _WIN32
    check(!chmod(executable, 0700), "PATH fixture executable permission");
#endif
    n = snprintf(replacement_path, sizeof(replacement_path), "PATH=%s", bin);
    check(n >= 0 && (size_t)n < sizeof(replacement_path), "replacement PATH entry");
    const char *search_env[] = {replacement_path, NULL}, *search_args[] = {basename, "exit", "0", NULL};
    p = spec(search_args); p.environment = MLF_PROCESS_ENV_REPLACE; p.env = search_env;
    exited(await(s, submit_spec(s, &p)), 0); close_scope(s);
}
static void explicit_executable(void) {
    mlf_process_scope s = scope(1, 1, 2);
    const char *args[] = {"arbitrary-literal-argv-zero", "exit", "0", NULL};
    mlf_process_spec p = spec(args); p.executable = fixture;
    exited(await(s, submit_spec(s, &p)), 0); close_scope(s);
}
static void event_order(void) {
    char ready[2][4096], release[2][4096]; mlf_process_handle h[2];
    mlf_process_scope s = scope(2, 2, 4);
    for (unsigned i = 0; i < 2; ++i) {
        char name[32]; snprintf(name, sizeof(name), "ready-%u", i); path(ready[i], sizeof(ready[i]), name);
        snprintf(name, sizeof(name), "release-%u", i); path(release[i], sizeof(release[i]), name);
        const char *args[] = {fixture, "gate", ready[i], release[i], NULL}; h[i] = submit(s, args);
    }
    check(test_await(ready[0], 10) && test_await(ready[1], 10), "both event-order children ready");
    test_touch(release[1]); mlf_process_event e;
    status(mlf_process_wait_next(s, 10, &e), MLF_PROCESS_OK, "next completion waits for released child");
    check(same_handle(e.handle, h[1]), "wait-next returns completion rather than submission order"); exited(e.outcome, 0);
    same_outcome(e.outcome, await(s, h[1]));
    test_touch(release[0]); status(mlf_process_wait_next(s, 10, &e), MLF_PROCESS_OK, "remaining completion");
    check(same_handle(e.handle, h[0]), "remaining event preserves handle identity");
    status(mlf_process_poll(s, &e), MLF_PROCESS_EMPTY, "both events consumed once"); close_scope(s);
}
static void invalid_arguments(void) {
    mlf_process_scope s = 0; mlf_process_options invalid = {0, 1, 2};
    status(mlf_process_scope_create(&invalid, &s), MLF_PROCESS_INVALID_ARGUMENT, "zero jobs rejected");
    s = scope(1, 2, 4);
    const char *args[] = {fixture, "exit", "0", NULL}; mlf_process_spec p = spec(args); mlf_process_handle h;
    p.executable = ""; status(mlf_process_submit(s, &p, &h), MLF_PROCESS_INVALID_ARGUMENT, "empty executable rejected");
    p = spec(args); p.argv = NULL; status(mlf_process_submit(s, &p, &h), MLF_PROCESS_INVALID_ARGUMENT, "null argv rejected");
    p = spec(args); p.running_timeout_seconds = -1; status(mlf_process_submit(s, &p, &h), MLF_PROCESS_INVALID_ARGUMENT, "negative timeout rejected");
    p = spec(args); p.running_timeout_seconds = NAN; status(mlf_process_submit(s, &p, &h), MLF_PROCESS_INVALID_ARGUMENT, "NaN timeout rejected");
    p = spec(args); p.total_timeout_seconds = INFINITY; status(mlf_process_submit(s, &p, &h), MLF_PROCESS_INVALID_ARGUMENT, "infinite timeout rejected");
    p = spec(args); p.environment = (mlf_process_environment)99; status(mlf_process_submit(s, &p, &h), MLF_PROCESS_INVALID_ARGUMENT, "invalid environment policy rejected");
    const char *bad_env[] = {"NO_EQUALS", NULL};
    p = spec(args); p.environment = MLF_PROCESS_ENV_REPLACE; p.env = bad_env;
    status(mlf_process_submit(s, &p, &h), MLF_PROCESS_INVALID_ARGUMENT, "malformed environment rejected");
    const char *invalid_utf8[] = {fixture, "echo", "\xc0\xaf", NULL}; p = spec(invalid_utf8);
    status(mlf_process_submit(s, &p, &h), MLF_PROCESS_INVALID_ARGUMENT, "invalid UTF-8 argv rejected");
    size_t size = 16U * 1024U * 1024U + 1;
    char *large = malloc(size + 1); check(large != NULL, "allocate overlarge-spec fixture");
    memset(large, 'x', size); large[size] = 0;
    const char *large_args[] = {fixture, "echo", large, NULL}; p = spec(large_args);
    status(mlf_process_submit(s, &p, &h), MLF_PROCESS_INVALID_ARGUMENT, "single submission metadata byte bound enforced");
    free(large);
    exited(await(s, submit(s, args)), 0); close_scope(s);
}
static void shutdown_joins(void) {
    char one[4096], two[4096], ready[4096], release[4096], forbidden[4096];
    path(one, sizeof(one), "tree-one"); path(two, sizeof(two), "tree-two");
    path(ready, sizeof(ready), "shutdown-pending-pid"); path(release, sizeof(release), "shutdown-pending-release");
    path(forbidden, sizeof(forbidden), "shutdown-forbidden");
    mlf_process_scope queued_scope = scope(1, 2, 3);
    const char *gate[] = {self, "--child", "pid-gate", ready, release, NULL};
    const char *queued[] = {fixture, "signal", forbidden, NULL};
    (void)submit(queued_scope, gate); (void)submit(queued_scope, queued);
    long gate_pid = read_pid(ready);
    mlf_process_scope a = scope(1, 1, 2), b = scope(1, 1, 2);
    const char *one_args[] = {fixture, "tree", one, NULL}, *two_args[] = {fixture, "tree", two, NULL};
    (void)submit(a, one_args); (void)submit(b, two_args);
    long first[3], second[3]; tree_pids(one, first); tree_pids(two, second);
    test_touch(release); stopped(gate_pid);
    mlf_process_shutdown(); tree_stopped(first); tree_stopped(second);
    check(!test_exists(forbidden), "shutdown cancels every scope before pumping admission in any scope");
    mlf_process_event event;
    status(mlf_process_poll(a, &event), MLF_PROCESS_INVALID_SCOPE, "shutdown closes first scope");
    status(mlf_process_poll(b, &event), MLF_PROCESS_INVALID_SCOPE, "shutdown closes second scope");
    status(mlf_process_poll(queued_scope, &event), MLF_PROCESS_INVALID_SCOPE, "shutdown closes queued scope");
    mlf_process_shutdown();
}

static void simultaneous_memory_peak(void) {
    char r1[4096], rel1[4096], r2[4096], rel2[4096];
    path(r1, sizeof(r1), "mem-sim-1.ready"); path(rel1, sizeof(rel1), "mem-sim-1.release");
    path(r2, sizeof(r2), "mem-sim-2.ready"); path(rel2, sizeof(rel2), "mem-sim-2.release");
    mlf_process_scope s = scope(2, 2, 4);
    const char *a1[] = {self, "--child", "alloc-gate", r1, rel1, "20", NULL};
    const char *a2[] = {self, "--child", "alloc-gate", r2, rel2, "20", NULL};
    mlf_process_handle h1 = submit(s, a1), h2 = submit(s, a2);
    (void)read_pid(r1); (void)read_pid(r2);
    uint64_t current = 0, peak = 0, stored = 0;
    status(mlf_process_scope_sample_memory(s, &current, &peak), MLF_PROCESS_OK, "sample simultaneous memory");
    check(current >= 30ULL * 1024ULL * 1024ULL, "simultaneous memory sum covers both children");
    check(peak >= current, "scope peak records simultaneous memory sum");
    test_touch(rel1); test_touch(rel2);
    mlf_process_outcome o1 = await(s, h1), o2 = await(s, h2);
    exited(o1, 0); exited(o2, 0);
    check(o1.aggregate_peak_rss_bytes >= 15ULL * 1024ULL * 1024ULL, "first child aggregate peak rss");
    check(o2.aggregate_peak_rss_bytes >= 15ULL * 1024ULL * 1024ULL, "second child aggregate peak rss");
    status(mlf_process_scope_memory_peak(s, &stored), MLF_PROCESS_OK, "query scope peak");
    check(stored == peak, "scope peak matches sampled peak");
    close_scope(s);
}
static void staggered_memory_peak(void) {
    char r1[4096], rel1[4096], r2[4096], rel2[4096];
    path(r1, sizeof(r1), "mem-stag-1.ready"); path(rel1, sizeof(rel1), "mem-stag-1.release");
    path(r2, sizeof(r2), "mem-stag-2.ready"); path(rel2, sizeof(rel2), "mem-stag-2.release");
    mlf_process_scope s = scope(2, 2, 4);
    const char *a1[] = {self, "--child", "alloc-gate", r1, rel1, "24", NULL};
    const char *a2[] = {self, "--child", "alloc-gate", r2, rel2, "24", NULL};
    mlf_process_handle h1 = submit(s, a1);
    (void)read_pid(r1);
    uint64_t cur1 = 0, peak1 = 0, cur2 = 0, peak2 = 0;
    status(mlf_process_scope_sample_memory(s, &cur1, &peak1), MLF_PROCESS_OK, "sample first staggered child");
    test_touch(rel1);
    mlf_process_outcome o1 = await(s, h1); exited(o1, 0);
    mlf_process_handle h2 = submit(s, a2);
    (void)read_pid(r2);
    status(mlf_process_scope_sample_memory(s, &cur2, &peak2), MLF_PROCESS_OK, "sample second staggered child");
    test_touch(rel2);
    mlf_process_outcome o2 = await(s, h2); exited(o2, 0);
    check(o1.aggregate_peak_rss_bytes >= 18ULL * 1024ULL * 1024ULL, "first staggered child rss");
    check(o2.aggregate_peak_rss_bytes >= 18ULL * 1024ULL * 1024ULL, "second staggered child rss");
    check(peak2 < (o1.aggregate_peak_rss_bytes + o2.aggregate_peak_rss_bytes) * 3ULL / 4ULL,
          "staggered processes must not sum into simultaneous peak");
    close_scope(s);
}
static void multi_scope_readiness_deadline(void) {
    char ra[4096], rela[4096], rb[4096], relb[4096];
    path(ra, sizeof(ra), "ms-a.ready"); path(rela, sizeof(rela), "ms-a.release");
    path(rb, sizeof(rb), "ms-b.ready"); path(relb, sizeof(relb), "ms-b.release");
    mlf_process_scope sa = scope(1, 1, 2), sb = scope(1, 1, 2);
    const char *aa[] = {self, "--child", "pid-gate", ra, rela, NULL};
    const char *ab[] = {self, "--child", "pid-gate", rb, relb, NULL};
    mlf_process_spec pa = spec(aa), pb = spec(ab);
    pa.running_timeout_seconds = 10.0;
    pb.running_timeout_seconds = 0.25;
    mlf_process_handle ha = submit_spec(sa, &pa), hb = submit_spec(sb, &pb);
    (void)read_pid(ra);
    long pid_b = read_pid(rb);
    mlf_process_event ev;
    status(mlf_process_wait_next(sa, 0.55, &ev), MLF_PROCESS_WAIT_TIMEOUT, "scope A wait bounded");
    /* Verify B was already stopped and reaped while waiting on A, BEFORE calling await(sb). */
    check(!test_alive(pid_b), "scope B child already stopped during scope A wait");
    mlf_process_outcome ob;
    status(mlf_process_await(sb, hb, 0.0, &ob), MLF_PROCESS_OK, "scope B already finished with zero-wait await");
    check(ob.kind == MLF_PROCESS_TIMED_OUT && ob.exit_code == 124 && !ob.cleanup_error, "scope B timed out cleanly");
    test_touch(rela);
    exited(await(sa, ha), 0);
    close_scope(sb); close_scope(sa);
}
static void handshake_abort_no_leak(void) {
    /* 1. Rapid cancel-scope right after submit must never leak children. */
    for (unsigned iter = 0; iter < 6; ++iter) {
        char r[4096], rel[4096], name[64];
        snprintf(name, sizeof(name), "ha-r-%u", iter); path(r, sizeof(r), name);
        snprintf(name, sizeof(name), "ha-rel-%u", iter); path(rel, sizeof(rel), name);
        mlf_process_scope s = scope(1, 1, 2);
        const char *args[] = {self, "--child", "pid-gate", r, rel, NULL};
        mlf_process_handle h = submit(s, args);
        status(mlf_process_cancel_scope(s, 7), MLF_PROCESS_OK, "cancel scope during launch/run");
        mlf_process_outcome o = await(s, h);
        check(o.kind == MLF_PROCESS_CANCELLED && !o.cleanup_error, "cancelled cleanly");
        if (test_exists(r)) {
            long p = read_pid(r);
            check(!test_alive(p), "cancelled child is already stopped");
        }
        close_scope(s);
    }
#ifndef _WIN32
    /* 2. Pre-exec FIFO block: child has passed setsid() + 'R' + 'G' and is blocked
     * in open(fifo) BEFORE execve. Cancelling must stop child without execing. */
    {
        char fifo[4096], forbidden[4096];
        path(fifo, sizeof(fifo), "ha-preexec.fifo");
        path(forbidden, sizeof(forbidden), "ha-preexec.forbidden");
        check(mkfifo(fifo, 0600) == 0, "create pre-exec fifo");
        mlf_process_scope s = scope(1, 1, 2);
        const char *args[] = {fixture, "signal", forbidden, NULL};
        mlf_process_spec p = spec(args);
        p.input = fifo;
        mlf_process_handle h = submit_spec(s, &p);
        /* Give child a moment to block in open(fifo) before execve, then cancel. */
        struct timespec brief = {0, 20000000};
        nanosleep(&brief, NULL);
        status(mlf_process_cancel(s, h, 9), MLF_PROCESS_OK, "cancel child blocked pre-exec");
        mlf_process_outcome o = await(s, h);
        check(o.kind == MLF_PROCESS_CANCELLED && o.exit_code == 125 && !o.cleanup_error, "pre-exec cancel outcome");
        int wfd = open(fifo, O_WRONLY | O_NONBLOCK);
        check(wfd < 0 && errno == ENXIO, "no leaked pre-exec reader on fifo");
        if (wfd >= 0) close(wfd);
        check(!test_exists(forbidden), "pre-exec cancelled child never reached execve");
        close_scope(s);
    }
    /* 3. Abnormal guard death (SIGKILL to guard): because child completed setsid()
     * before guard reported child PID, parent fallback session scan kills child cleanly. */
    {
        char rg[4096], relg[4096];
        path(rg, sizeof(rg), "ha-guard.ready"); path(relg, sizeof(relg), "ha-guard.release");
        mlf_process_scope s = scope(1, 1, 2);
        const char *args[] = {self, "--child", "pid-gate-guard", rg, relg, NULL};
        mlf_process_handle h = submit(s, args);
        check(test_await(rg, 10), "guard-kill child ready");
        char *text = test_read(rg);
        check(text != NULL, "read child+guard pids");
        long child_pid = 0, guard_pid = 0;
        check(sscanf(text, "%ld %ld", &child_pid, &guard_pid) == 2 && child_pid > 0 && guard_pid > 0, "parse child+guard pids");
        free(text);
        double t_kill = test_now();
        check(kill((pid_t)guard_pid, SIGKILL) == 0, "SIGKILL guard process");
        mlf_process_outcome o;
        status(mlf_process_await(s, h, 10.0, &o), MLF_PROCESS_OK, "await after guard SIGKILL");
        check(o.exit_code == 126 && o.cleanup_error != 0, "guard SIGKILL reported as 126 with cleanup_error");
#ifdef __linux__
        check(!test_alive(child_pid), "child already terminated before await returned");
#endif
        stopped(child_pid);
        check(test_now() - t_kill < 2.0, "child stopped immediately when guard died abnormally");
        status(mlf_process_scope_close(s, MLF_PROCESS_CLOSE_JOIN), MLF_PROCESS_SYSTEM_ERROR, "scope close surfaces guard cleanup error");
    }
#endif
}
static void normal_exit_with_descendant(void) {
    char gc_ready[4096], gc_release[4096];
    path(gc_ready, sizeof(gc_ready), "ned-gc.ready");
    path(gc_release, sizeof(gc_release), "ned-gc.release");
    mlf_process_scope s = scope(1, 1, 2);
    const char *args[] = {self, "--child", "spawn-detached-and-exit", gc_ready, gc_release, NULL};
    mlf_process_handle h = submit(s, args);
    mlf_process_outcome o = await(s, h);
    exited(o, 0);
    long gc_pid = read_pid(gc_ready);
#ifdef _WIN32
    /* Frozen Win64 Job Object cleanup waits for ActiveProcesses == 0; allow a
     * brief kernel settle for the terminated descendant's EPROCESS SYNCHRONIZE
     * bit (gc blocks 20s on untouched gc_release, so <2s proves job kill). */
    double settle_begin = test_now();
    while (test_alive(gc_pid) && test_now() - settle_begin < 2.0) test_pause();
#endif
    /* Descendant must ALREADY be stopped before await returned (cleaned while leader pinned SID). */
    check(!test_alive(gc_pid), "detached descendant stopped before normal exit await returned");
    close_scope(s);
}
static void submit_if_clean_rejects_unread(void) {
    char ra[4096], rela[4096], forbidden[4096], ok_marker[4096];
    path(ra, sizeof(ra), "sic-a.ready"); path(rela, sizeof(rela), "sic-a.release");
    path(forbidden, sizeof(forbidden), "sic-b.forbidden");
    path(ok_marker, sizeof(ok_marker), "sic-b.ok");
    mlf_process_scope s = scope(2, 2, 6);
    /* Sub-case 1: A completes with failure (reaped via await, leaving event unread in queue). */
    const char *aa[] = {self, "--child", "pid-gate-exit", ra, rela, "7", NULL};
    mlf_process_handle ha = submit(s, aa);
    (void)read_pid(ra);
    test_touch(rela);
    mlf_process_outcome oa = await(s, ha);
    exited(oa, 7);
    const char *ab_forbid[] = {fixture, "signal", forbidden, NULL};
    mlf_process_spec pb_forbid = spec(ab_forbid);
    mlf_process_handle hb;
    status(mlf_process_submit_if_clean(s, &pb_forbid, &hb), MLF_PROCESS_WOULD_BLOCK, "submit_if_clean refuses launch while unread event exists");
    check(!test_exists(forbidden), "refused command B was never launched");
    /* Drain A's event; now scope is clean. */
    mlf_process_event ev;
    status(mlf_process_poll(s, &ev), MLF_PROCESS_OK, "drain A event");
    check(same_handle(ev.handle, ha) && ev.outcome.exit_code == 7, "drained A failure event");
    /* Sub-case 2: Unpumped completion reaped inside submit_if_clean itself (no prior await/poll). */
    char rc[4096], relc[4096];
    path(rc, sizeof(rc), "sic-c.ready"); path(relc, sizeof(relc), "sic-c.release");
    const char *ac[] = {self, "--child", "pid-gate-exit", rc, relc, "9", NULL};
    mlf_process_handle hc = submit(s, ac);
    long pid_c = read_pid(rc);
    test_touch(relc);
    stopped(pid_c);
    /* Allow guard process to finish writing result and exit so pump reaps it inside submit_if_clean. */
    for (unsigned t = 0; t < 40; ++t) test_pause();
    status(mlf_process_submit_if_clean(s, &pb_forbid, &hb), MLF_PROCESS_WOULD_BLOCK, "submit_if_clean pumps and refuses launch on freshly finished C");
    check(!test_exists(forbidden), "refused command B was never launched after unpumped C exit");
    status(mlf_process_poll(s, &ev), MLF_PROCESS_OK, "drain C event");
    check(same_handle(ev.handle, hc) && ev.outcome.exit_code == 9, "drained C failure event");
    /* Sub-case 3: STOPPING child in scope refuses launch. */
    char rd[4096], reld[4096];
    path(rd, sizeof(rd), "sic-d.ready"); path(reld, sizeof(reld), "sic-d.release");
    const char *ad[] = {self, "--child", "pid-gate", rd, reld, NULL};
    mlf_process_handle hd = submit(s, ad);
    (void)read_pid(rd);
    status(mlf_process_request_cancel(s, hd, 11), MLF_PROCESS_OK, "request cancel on D");
    status(mlf_process_submit_if_clean(s, &pb_forbid, &hb), MLF_PROCESS_WOULD_BLOCK, "submit_if_clean refuses launch while D is stopping/unread");
    check(!test_exists(forbidden), "refused command B was never launched while D stopping");
    mlf_process_outcome od = await(s, hd);
    check(od.kind == MLF_PROCESS_CANCELLED, "D cancelled");
    status(mlf_process_poll(s, &ev), MLF_PROCESS_OK, "drain D event");
    /* Now scope is genuinely clean: submit_if_clean launches B successfully. */
    const char *ab_ok[] = {fixture, "signal", ok_marker, NULL};
    mlf_process_spec pb_ok = spec(ab_ok);
    status(mlf_process_submit_if_clean(s, &pb_ok, &hb), MLF_PROCESS_OK, "submit_if_clean launches when scope is clean");
    exited(await(s, hb), 0);
    check(test_exists(ok_marker), "clean submit_if_clean command ran");
    close_scope(s);
}
static void subreaper_zombie_no_signal(void) {
    char dead_ready[4096], live_ready[4096], live_release[4096];
    path(dead_ready, sizeof(dead_ready), "sz-dead.ready");
    path(live_ready, sizeof(live_ready), "sz-live.ready");
    path(live_release, sizeof(live_release), "sz-live.release");
#ifndef _WIN32
    path(kill_log_path, sizeof(kill_log_path), "sz-kills.log");
    (void)remove(kill_log_path);
    mlf_ps_test_kill_hook = record_kill_hook;
#endif
    mlf_process_scope s = scope(1, 1, 2);
    const char *args[] = {self, "--child", "spawn-zombie-and-live-and-exit", dead_ready, live_ready, live_release, NULL};
    mlf_process_handle h = submit(s, args);
    mlf_process_outcome o = await(s, h);
#ifndef _WIN32
    mlf_ps_test_kill_hook = NULL;
#endif
    exited(o, 0);
    long dead_pid = read_pid(dead_ready);
    long live_pid = read_pid(live_ready);
#ifdef _WIN32
    double settle_begin = test_now();
    while ((test_alive(live_pid) || test_alive(dead_pid)) && test_now() - settle_begin < 2.0) test_pause();
#endif
    check(!test_alive(live_pid), "live sibling descendant stopped before normal exit await returned");
    check(!test_alive(dead_pid), "zombie descendant reaped before normal exit await returned");
#ifndef _WIN32
    char *log_text = test_read(kill_log_path);
    check(log_text != NULL, "kill hook recorded session stop signals");
    unsigned dead_hits = 0, leader_hits = 0, live_hits = 0;
    const char *cursor = log_text;
    while (*cursor) {
        long target = 0; int sig = 0;
        if (sscanf(cursor, "%ld %d", &target, &sig) == 2) {
            if (target == dead_pid) ++dead_hits;
            if ((uint64_t)target == o.pid) ++leader_hits;
            if (target == live_pid) ++live_hits;
        }
        const char *nl = strchr(cursor, '\n');
        cursor = nl ? nl + 1 : cursor + strlen(cursor);
    }
    free(log_text);
    check(dead_hits == 0, "zero signals sent to already-exited/zombie subreaper descendant");
    check(leader_hits == 0, "zero signals sent to pinned session leader");
    check(live_hits >= 2, "live descendant received SIGSTOP and SIGKILL");
#endif
    close_scope(s);
}
static void submit_if_clean_until_deadline(void) {
    char forbidden1[4096], forbidden2[4096], ok_marker[4096], rg[4096], relg[4096];
    path(forbidden1, sizeof(forbidden1), "sicu-expired.forbidden");
    path(forbidden2, sizeof(forbidden2), "sicu-copy.forbidden");
    path(ok_marker, sizeof(ok_marker), "sicu-ok.marker");
    path(rg, sizeof(rg), "sicu-gate.ready");
    path(relg, sizeof(relg), "sicu-gate.release");
    mlf_process_scope s_tight = scope(1, 1, 1);
    /* 1. Already-expired absolute monotonic deadline refuses launch without consuming a slot. */
    const char *f1[] = {fixture, "signal", forbidden1, NULL};
    mlf_process_spec p1 = spec(f1);
    mlf_process_handle h;
    status(mlf_process_submit_if_clean_until(s_tight, &p1, mlf_process_monotonic_seconds() - 0.001, &h),
           MLF_PROCESS_WAIT_TIMEOUT, "expired monotonic deadline refuses launch");
    check(!test_exists(forbidden1), "expired deadline never launched command");
    /* 2. Spec packaging/copy crossing absolute deadline refuses launch AFTER mlf_ps_copy_spec
     *    without leaking retained slots or spec_bytes. */
    size_t big_len = 256U * 1024U;
    char *big_arg = malloc(big_len + 1);
    check(big_arg != NULL, "allocate large argv payload");
    memset(big_arg, 'a', big_len); big_arg[big_len] = 0;
    const char *f2[] = {fixture, "signal", forbidden2, big_arg, NULL};
    mlf_process_spec p2 = spec(f2);
    after_copy_hook_hits = 0;
    mlf_ps_test_after_copy_spec_hook = stall_after_copy_spec_hook;
    status(mlf_process_submit_if_clean_until(s_tight, &p2, mlf_process_monotonic_seconds() + 0.04, &h),
           MLF_PROCESS_WAIT_TIMEOUT, "deadline exhausted during spec packaging/copy refuses launch");
    mlf_ps_test_after_copy_spec_hook = NULL;
    free(big_arg);
    check(after_copy_hook_hits == 1, "post-copy deadline check ran after mlf_ps_copy_spec");
    check(!test_exists(forbidden2), "copy-exhausted deadline never launched command");
    /* Confirm max_retained=1 slot was NOT consumed by either rejected submission. */
    const char *ok_args[] = {fixture, "signal", ok_marker, NULL};
    mlf_process_spec pok = spec(ok_args);
    mlf_process_handle hok;
    status(mlf_process_submit_if_clean_until(s_tight, &pok, mlf_process_monotonic_seconds() + 10.0, &hok),
           MLF_PROCESS_OK, "future absolute deadline launches cleanly using unconsumed slot");
    exited(await(s_tight, hok), 0);
    check(test_exists(ok_marker), "future deadline command ran");
    close_scope(s_tight);
    /* 3. Tight valid deadline clamps a long running_timeout_seconds and times out cleanly. */
    mlf_process_scope s = scope(2, 2, 4);
    const char *gate[] = {self, "--child", "pid-gate", rg, relg, NULL};
    mlf_process_spec pg = spec(gate);
    pg.running_timeout_seconds = 10.0;
    pg.total_timeout_seconds = 10.0;
    double t0 = test_now();
    mlf_process_handle hg;
    status(mlf_process_submit_if_clean_until(s, &pg, mlf_process_monotonic_seconds() + 0.25, &hg),
           MLF_PROCESS_OK, "valid tight deadline admits launch");
    mlf_process_outcome og = await(s, hg);
    double elapsed = test_now() - t0;
    check(og.kind == MLF_PROCESS_TIMED_OUT && og.exit_code == 124 && !og.cleanup_error,
          "tight absolute deadline enforces 124 timeout");
    check(elapsed < 3.0, "tight absolute deadline clamped 10s running timeout");
    mlf_process_event ev;
    status(mlf_process_poll(s, &ev), MLF_PROCESS_OK, "drain timed out gate event");
    close_scope(s);
}
static void pre_ready_stall_does_not_freeze_other_scope(void) {
    char forbidden1[4096], forbidden2[4096], ok1[4096], ok2[4096];
    path(forbidden1, sizeof(forbidden1), "prs-to.forbidden");
    path(forbidden2, sizeof(forbidden2), "prs-cancel.forbidden");
    path(ok1, sizeof(ok1), "prs-b1.ok");
    path(ok2, sizeof(ok2), "prs-b2.ok");
    mlf_process_scope sa = scope(1, 1, 4), sb = scope(1, 1, 4);
#ifndef _WIN32
    /* 1. Child stalled BEFORE setsid()/'R' must not block submit or freeze Scope B,
     *    and must time out on schedule (~0.25s, not 5s) without reaching execve. */
    mlf_ps_test_before_ready_hook = stall_before_ready_hook;
    const char *a1[] = {fixture, "signal", forbidden1, NULL};
    mlf_process_spec pa1 = spec(a1);
    pa1.running_timeout_seconds = 0.25;
    pa1.total_timeout_seconds = 0.25;
    double t_sub = test_now();
    mlf_process_handle ha1 = submit_spec(sa, &pa1);
    check(test_now() - t_sub < 0.2, "submit returned immediately without blocking on R handshake");
    mlf_ps_test_before_ready_hook = NULL;
    const char *b1[] = {fixture, "signal", ok1, NULL};
    double t_b = test_now();
    exited(await(sb, submit(sb, b1)), 0);
    check(test_exists(ok1) && test_now() - t_b < 2.0, "independent Scope B completed while Scope A stalled pre-R");
    mlf_process_outcome oa1 = await(sa, ha1);
    check(oa1.kind == MLF_PROCESS_TIMED_OUT && oa1.exit_code == 124 && !oa1.cleanup_error,
          "pre-R stalled child timed out cleanly with 124");
    check(test_now() - t_sub < 2.5, "pre-R stalled child timed out on schedule instead of waiting 5s");
    check(!test_exists(forbidden1), "pre-R timed-out child never reached execve");
    /* 2. Child stalled BEFORE 'R' with long timeout cancels promptly without freezing Scope B. */
    mlf_ps_test_before_ready_hook = stall_before_ready_hook;
    const char *a2[] = {fixture, "signal", forbidden2, NULL};
    mlf_process_spec pa2 = spec(a2);
    pa2.running_timeout_seconds = 10.0;
    pa2.total_timeout_seconds = 10.0;
    double t_sub2 = test_now();
    mlf_process_handle ha2 = submit_spec(sa, &pa2);
    check(test_now() - t_sub2 < 0.2, "second pre-R submit returned immediately");
    mlf_ps_test_before_ready_hook = NULL;
    const char *b2[] = {fixture, "signal", ok2, NULL};
    exited(await(sb, submit(sb, b2)), 0);
    check(test_exists(ok2), "independent Scope B completed while second Scope A child stalled pre-R");
    double t_cancel = test_now();
    status(mlf_process_cancel(sa, ha2, 13), MLF_PROCESS_OK, "cancel pre-R stalled child cleanly");
    mlf_process_outcome oa2 = await(sa, ha2);
    check(oa2.kind == MLF_PROCESS_CANCELLED && oa2.exit_code == 125 && oa2.cancel_reason == 13 && !oa2.cleanup_error,
          "pre-R stalled child cancelled cleanly with 125");
    check(test_now() - t_cancel < 2.0, "pre-R cancel returned promptly instead of waiting 5s");
    check(!test_exists(forbidden2), "pre-R cancelled child never reached execve");
#else
    const char *b1[] = {fixture, "signal", ok1, NULL};
    const char *b2[] = {fixture, "signal", ok2, NULL};
    exited(await(sb, submit(sb, b1)), 0);
    exited(await(sb, submit(sb, b2)), 0);
    check(test_exists(ok1) && test_exists(ok2), "independent scopes run cleanly on Windows");
#endif
    close_scope(sb);
    close_scope(sa);
}
static void write_sentinel_file(const char *file_path, const char *text) {
    FILE *f = fopen(file_path, "wb");
    check(f != NULL, "create sentinel output file");
    size_t n = strlen(text);
    check(fwrite(text, 1, n, f) == n && fclose(f) == 0, "write sentinel output file");
}
static void ready_with_control_eof_no_exec(void) {
    char forbidden[4096], out_path[4096];
    path(forbidden, sizeof(forbidden), "rce-exec.forbidden");
    path(out_path, sizeof(out_path), "rce-out.txt");
    const char *sentinel = "KEEP-ORIG-EOF\n";
    write_sentinel_file(out_path, sentinel);
#ifndef _WIN32
    path(guard_hook_ready_path, sizeof(guard_hook_ready_path), "rce-guard.ready");
    path(guard_hook_release_path, sizeof(guard_hook_release_path), "rce-guard.release");
    (void)remove(guard_hook_ready_path);
    (void)remove(guard_hook_release_path);
    mlf_process_scope s = scope(1, 1, 2);
    const char *args[] = {fixture, "signal", forbidden, NULL};
    mlf_process_spec p = spec(args);
    p.output = out_path;
    mlf_ps_test_guard_after_ready_hook = guard_after_ready_wait_gate_hook;
    mlf_process_handle h = submit_spec(s, &p);
    mlf_ps_test_guard_after_ready_hook = NULL;
    check(test_await(guard_hook_ready_path, 10), "guard received R and reached post-R gate");
    /* Close control (EOF) BEFORE releasing guard so both 'R' and control EOF are ready
     * prior to 'G'; guard must abort without writing 'G', truncating output, or execing. */
    status(mlf_process_request_cancel(s, h, 21), MLF_PROCESS_OK, "request cancel while guard holds pre-G gate");
    test_touch(guard_hook_release_path);
    mlf_process_outcome o = await(s, h);
    check(o.kind == MLF_PROCESS_CANCELLED && o.exit_code == 125 && o.cancel_reason == 21 && !o.cleanup_error,
          "cancelled at post-R pre-G gate with 125");
    check(!test_exists(forbidden), "post-R cancelled child never reached execve");
    char *after = test_read(out_path);
    check(after != NULL && !strcmp(after, sentinel), "post-R cancelled child did not truncate existing output file");
    free(after);
    close_scope(s);
#else
    char rb[4096], relb[4096];
    path(rb, sizeof(rb), "rce-block.ready"); path(relb, sizeof(relb), "rce-block.release");
    mlf_process_scope s = scope(1, 1, 2);
    const char *blk[] = {self, "--child", "pid-gate", rb, relb, NULL};
    mlf_process_handle hb = submit(s, blk);
    (void)read_pid(rb);
    const char *args[] = {fixture, "signal", forbidden, NULL};
    mlf_process_spec p = spec(args);
    p.output = out_path;
    mlf_process_handle h = submit_spec(s, &p);
    status(mlf_process_cancel(s, h, 21), MLF_PROCESS_OK, "cancel queued job before launch on Windows");
    mlf_process_outcome o = await(s, h);
    check(o.kind == MLF_PROCESS_CANCELLED && o.exit_code == 125 && o.cancel_reason == 21 && !o.cleanup_error,
          "cancelled queued job with 125");
    check(!test_exists(forbidden), "cancelled job never launched");
    char *after = test_read(out_path);
    check(after != NULL && !strcmp(after, sentinel), "cancelled job did not truncate existing output file");
    free(after);
    test_touch(relb);
    exited(await(s, hb), 0);
    close_scope(s);
#endif
}
static void ready_past_deadline_no_exec(void) {
    char forbidden[4096], out_path[4096];
    path(forbidden, sizeof(forbidden), "rpd-exec.forbidden");
    path(out_path, sizeof(out_path), "rpd-out.txt");
    const char *sentinel = "KEEP-ORIG-DEADLINE\n";
    write_sentinel_file(out_path, sentinel);
#ifndef _WIN32
    /* 1. Direct launch: 'R' arrives before deadline, then guard crosses the original
     *    absolute deadline before issuing 'G' while control is still open. */
    {
        path(guard_hook_ready_path, sizeof(guard_hook_ready_path), "rpd-guard.ready");
        path(guard_hook_release_path, sizeof(guard_hook_release_path), "rpd-guard.done");
        (void)remove(guard_hook_ready_path);
        (void)remove(guard_hook_release_path);
        mlf_process_scope s = scope(1, 1, 2);
        const char *args[] = {fixture, "signal", forbidden, NULL};
        mlf_process_spec p = spec(args);
        p.output = out_path;
        p.running_timeout_seconds = 10.0;
        p.total_timeout_seconds = 10.0;
        double dl = mlf_process_monotonic_seconds() + 0.45;
        guard_hook_sleep_until = dl + 0.06;
        mlf_ps_test_guard_after_ready_hook = guard_after_ready_cross_deadline_hook;
        mlf_process_handle h;
        status(mlf_process_submit_if_clean_until(s, &p, dl, &h), MLF_PROCESS_OK, "submit with absolute deadline");
        mlf_ps_test_guard_after_ready_hook = NULL;
        check(test_await(guard_hook_ready_path, 10), "guard received R before deadline");
        check(test_await(guard_hook_release_path, 10), "guard crossed absolute deadline after R");
        /* Let guard complete its own post-R deadline abort with control still open. */
        struct timespec settle = {0, 80000000};
        nanosleep(&settle, NULL);
        mlf_process_outcome o = await(s, h);
        check(o.kind == MLF_PROCESS_TIMED_OUT && o.exit_code == 124 && !o.cleanup_error,
              "past-deadline post-R timed out with 124");
        check(!test_exists(forbidden), "past-deadline post-R child never reached execve");
        char *after = test_read(out_path);
        check(after != NULL && !strcmp(after, sentinel), "past-deadline post-R did not truncate existing output file");
        free(after);
        close_scope(s);
    }
    /* 2. Queued launch: verify original absolute deadline D is passed verbatim to guard
     *    (NOT inflated to D + (t1 - t0) by queue wait time). */
    {
        char rb[4096], relb[4096], forbidden_q[4096], out_q[4096];
        path(rb, sizeof(rb), "rpd-q-blk.ready"); path(relb, sizeof(relb), "rpd-q-blk.release");
        path(forbidden_q, sizeof(forbidden_q), "rpd-q.forbidden");
        path(out_q, sizeof(out_q), "rpd-q.out");
        const char *sentinel_q = "KEEP-QUEUED-DEADLINE\n";
        write_sentinel_file(out_q, sentinel_q);
        path(guard_hook_ready_path, sizeof(guard_hook_ready_path), "rpd-q-guard.ready");
        path(guard_hook_release_path, sizeof(guard_hook_release_path), "rpd-q-guard.done");
        (void)remove(guard_hook_ready_path);
        (void)remove(guard_hook_release_path);
        mlf_process_scope s = scope(1, 1, 2);
        const char *blk[] = {self, "--child", "pid-gate", rb, relb, NULL};
        mlf_process_handle hb = submit(s, blk);
        (void)read_pid(rb);
        double t0 = mlf_process_monotonic_seconds();
        double dl_q = t0 + 0.65;
        guard_hook_sleep_until = dl_q + 0.06;
        const char *args_q[] = {fixture, "signal", forbidden_q, NULL};
        mlf_process_spec pq = spec(args_q);
        pq.output = out_q;
        pq.running_timeout_seconds = 10.0;
        pq.total_timeout_seconds = 10.0;
        mlf_process_handle hq;
        status(mlf_process_submit_if_clean_until(s, &pq, dl_q, &hq), MLF_PROCESS_OK, "queue job with absolute deadline");
        /* Hold slot for ~0.25s so any D + (t1 - t0) inflation would push deadline past t0 + 0.90. */
        struct timespec hold = {0, 250000000};
        nanosleep(&hold, NULL);
        mlf_ps_test_guard_after_ready_hook = guard_after_ready_cross_deadline_hook;
        test_touch(relb);
        exited(await(s, hb), 0);
        mlf_ps_test_guard_after_ready_hook = NULL;
        if (mlf_process_monotonic_seconds() < dl_q) {
            check(test_await(guard_hook_ready_path, 10), "queued job guard received R before original deadline");
            check(test_await(guard_hook_release_path, 10), "queued job guard crossed original deadline after R");
            struct timespec settle = {0, 80000000};
            nanosleep(&settle, NULL);
        }
        mlf_process_outcome oq = await(s, hq);
        check(oq.kind == MLF_PROCESS_TIMED_OUT && oq.exit_code == 124 && !oq.cleanup_error,
              "queued job enforced original uninflated absolute deadline with 124");
        check(!test_exists(forbidden_q), "queued job past original deadline never reached execve");
        char *after_q = test_read(out_q);
        check(after_q != NULL && !strcmp(after_q, sentinel_q),
              "queued job past original deadline did not truncate existing output file");
        free(after_q);
        close_scope(s);
    }
#else
    mlf_process_scope s = scope(1, 1, 1);
    const char *args[] = {fixture, "signal", forbidden, NULL};
    mlf_process_spec p = spec(args);
    p.output = out_path;
    mlf_process_handle h;
    after_copy_hook_hits = 0;
    mlf_ps_test_after_copy_spec_hook = stall_after_copy_spec_hook;
    status(mlf_process_submit_if_clean_until(s, &p, mlf_process_monotonic_seconds() + 0.04, &h),
           MLF_PROCESS_WAIT_TIMEOUT, "deadline crossed before launch on Windows refuses admission");
    mlf_ps_test_after_copy_spec_hook = NULL;
    check(after_copy_hook_hits == 1, "post-copy deadline check ran on Windows");
    check(!test_exists(forbidden), "past-deadline Windows submission never launched");
    char *after = test_read(out_path);
    check(after != NULL && !strcmp(after, sentinel), "past-deadline Windows submission did not truncate output file");
    free(after);
    close_scope(s);
#endif
}

struct scenario { const char *name; void (*run)(void); };
static const struct scenario scenarios[] = {
    {"empty-scope", empty_scope}, {"dynamic-A-to-B-with-C", dynamic_submission},
    {"jobs-one-dynamic", serial_dynamic}, {"admission-and-queue-bound", admission_bound},
    {"retained-outcome-bound", retained_limit}, {"repeat-await-once-event", repeat_await},
    {"launch-versus-126-127", launch_and_exit}, {"nonzero-is-data", nonzero_is_data},
    {"cancel-queued", cancel_queued}, {"cancel-running-tree", cancel_running}, {"request-cancel", request_cancel},
    {"cancel-scope", cancel_scope}, {"cancel-completed", cancel_completed},
    {"running-timeout", running_timeout}, {"queued-total-timeout", queued_timeout},
    {"running-timeout-excludes-queue", running_timeout_excludes_queue}, {"wait-bound", wait_bound},
    {"no-late-resurrection", no_resurrection}, {"handle-validation", handle_validation},
    {"large-stdout-and-stderr", large_output}, {"abrupt-owner-death", owner_death},
    {"normal-close-joins", normal_close_joins}, {"cancel-close-joins", cancel_close_joins},
    {"submission-copies-data", copied_submission}, {"unicode-argv-and-streams", unicode_and_streams},
    {"redirected-input", redirected_input}, {"environment-policy", environment_policy},
    {"explicit-executable", explicit_executable}, {"completion-event-order", event_order},
    {"invalid-arguments", invalid_arguments}, {"shutdown-joins-all-scopes", shutdown_joins},
    {"simultaneous-memory-peak", simultaneous_memory_peak},
    {"staggered-memory-peak", staggered_memory_peak},
    {"multi-scope-readiness-deadline", multi_scope_readiness_deadline},
    {"handshake-abort-no-leak", handshake_abort_no_leak},
    {"normal-exit-with-descendant", normal_exit_with_descendant},
    {"submit-if-clean-rejects-unread", submit_if_clean_rejects_unread},
    {"subreaper-zombie-no-signal", subreaper_zombie_no_signal},
    {"submit-if-clean-until-deadline", submit_if_clean_until_deadline},
    {"pre-ready-stall-does-not-freeze-other-scope", pre_ready_stall_does_not_freeze_other_scope},
    {"ready-with-control-eof-no-exec", ready_with_control_eof_no_exec},
    {"ready-past-deadline-no-exec", ready_past_deadline_no_exec}
};
static int child_mode(int argc, char **argv) {
    if (argc == 5 && !strcmp(argv[2], "pid-gate")) {
        test_write_pid(argv[3]); return test_await(argv[4], 20) ? 0 : 24;
    }
    if (argc == 6 && !strcmp(argv[2], "pid-gate-exit")) {
        test_write_pid(argv[3]); return test_await(argv[4], 20) ? atoi(argv[5]) : 24;
    }
#ifndef _WIN32
    if (argc == 5 && !strcmp(argv[2], "pid-gate-guard")) {
        char *tmp = NULL;
        FILE *f = test_stage_pid(argv[3], &tmp);
        if (!f) return 26;
        int ok = fprintf(f, "%ld %ld\n", (long)getpid(), (long)getppid()) > 0;
        ok = test_commit_pid(f, ok, tmp, argv[3]);
        free(tmp);
        if (!ok) return 26;
        return test_await(argv[4], 20) ? 0 : 24;
    }
#endif
    if (argc == 6 && !strcmp(argv[2], "spawn-zombie-and-live-and-exit")) {
#ifdef _WIN32
        char *dead_args[] = {argv[0], "--child", "write-pid-and-exit", argv[3], NULL};
        test_process gd = test_spawn(dead_args);
        (void)test_wait(gd, 10);
        char *live_args[] = {argv[0], "--child", "pid-gate", argv[4], argv[5], NULL};
        test_process gl = test_spawn(live_args);
        CloseHandle(gl.handle);
        return (test_await(argv[3], 10) && test_await(argv[4], 10)) ? 0 : 24;
#else
        pid_t gd = fork();
        if (gd < 0) return 26;
        if (!gd) {
            test_write_pid(argv[3]);
            _exit(0);
        }
        /* Wait without reaping so gd is guaranteed to be a zombie when we exit
         * (adopted by Linux guard subreaper as an unreaped zombie). */
        siginfo_t si;
        memset(&si, 0, sizeof(si));
        while (waitid(P_PID, (id_t)gd, &si, WEXITED | WNOWAIT) < 0 && errno == EINTR) {}
        pid_t gl = fork();
        if (gl < 0) return 26;
        if (!gl) {
            (void)setpgid(0, 0);
            int devnull = open("/dev/null", O_RDWR);
            if (devnull >= 0) { (void)dup2(devnull, 0); (void)dup2(devnull, 1); (void)dup2(devnull, 2); if (devnull > 2) close(devnull); }
            test_write_pid(argv[4]);
            (void)test_await(argv[5], 20);
            _exit(0);
        }
        return (test_await(argv[3], 10) && test_await(argv[4], 10)) ? 0 : 24;
#endif
    }
    if (argc == 4 && !strcmp(argv[2], "write-pid-and-exit")) {
        test_write_pid(argv[3]);
        return 0;
    }
    if (argc == 5 && !strcmp(argv[2], "spawn-detached-and-exit")) {
#ifdef _WIN32
        char *gc_args[] = {argv[0], "--child", "pid-gate", argv[3], argv[4], NULL};
        test_process gc = test_spawn(gc_args);
        CloseHandle(gc.handle);
        return test_await(argv[3], 10) ? 0 : 24;
#else
        pid_t gc = fork();
        if (gc < 0) return 26;
        if (!gc) {
            (void)setpgid(0, 0);
            int devnull = open("/dev/null", O_RDWR);
            if (devnull >= 0) { (void)dup2(devnull, 0); (void)dup2(devnull, 1); (void)dup2(devnull, 2); if (devnull > 2) close(devnull); }
            test_write_pid(argv[3]);
            (void)test_await(argv[4], 20);
            _exit(0);
        }
        return test_await(argv[3], 10) ? 0 : 24;
#endif
    }
    if (argc == 6 && !strcmp(argv[2], "alloc-gate")) {
        size_t mb = (size_t)strtoul(argv[5], NULL, 10);
        size_t bytes = mb * 1024U * 1024U;
        volatile unsigned char *buf = malloc(bytes ? bytes : 4096);
        if (!buf) return 26;
        for (size_t i = 0; i < bytes; i += 4096) buf[i] = (unsigned char)(i & 0xffU);
        test_write_pid(argv[3]);
        int ok = test_await(argv[4], 20);
        unsigned char sink = bytes ? buf[0] : 0;
        free((void *)buf);
        return ok ? (sink == 255 ? 0 : 0) : 24;
    }
    if (argc != 3) return 64;
    if (!strcmp(argv[2], "large-output")) {
        char out[8192], err[8192]; memset(out, 'o', sizeof(out)); memset(err, 'e', sizeof(err));
        for (unsigned i = 0; i < 256; ++i) {
            if (fwrite(out, 1, sizeof(out), stdout) != sizeof(out) || fwrite(err, 1, sizeof(err), stderr) != sizeof(err)) return 26;
        }
        return fflush(stdout) || fflush(stderr) ? 26 : 0;
    }
    if (!strcmp(argv[2], "env-inherited")) {
        const char *value = getenv("MLF_ASYNC_INHERITED"); return value && !strcmp(value, "parent") ? 0 : 23;
    }
    if (!strcmp(argv[2], "env-replaced")) {
        const char *value = getenv("MLF_ASYNC_REPLACED"); return value && !strcmp(value, "original") && !getenv("MLF_ASYNC_INHERITED") ? 0 : 23;
    }
    if (!strcmp(argv[2], "env-empty")) return !getenv("MLF_ASYNC_INHERITED") && !getenv("MLF_ASYNC_REPLACED") ? 0 : 23;
    return 64;
}
static int tests(int argc, char **argv) {
    self = argv[0];
    if (argc >= 2 && !strcmp(argv[1], "--child")) return child_mode(argc, argv);
    if (argc == 5 && !strcmp(argv[1], "--owner")) {
        fixture = argv[2]; mlf_process_scope a = scope(1, 1, 2), b = scope(1, 1, 2);
        const char *one[] = {fixture, "tree", argv[3], NULL}, *two[] = {fixture, "tree", argv[4], NULL};
        (void)submit(a, one); (void)submit(b, two);
        for (;;) test_pause();
    }
    if (argc == 5 && !strcmp(argv[1], "--case")) {
        fixture = argv[3]; int n = snprintf(scratch, sizeof(scratch), "%s/%s", argv[4], argv[2]);
        check(n >= 0 && (size_t)n < sizeof(scratch), "scenario path length"); test_mkdir(scratch);
        for (unsigned i = 0; i < sizeof(scenarios) / sizeof(scenarios[0]); ++i) {
            if (!strcmp(argv[2], scenarios[i].name)) { scenarios[i].run(); return 0; }
        }
        return 64;
    }
    if (argc != 3) {
        fprintf(stderr, "usage: process-supervisor-tests BUILD_RUNNER_FIXTURE OUTPUT_DIRECTORY\n"); return 64;
    }
    fixture = argv[1]; test_mkdir(argv[2]);
    /* PID namespaces may reuse the same numeric PID across executor calls. */
    int n = snprintf(scratch, sizeof(scratch), "%s/process-supervisor-%ld-%llu", argv[2], test_pid(),
                     (unsigned long long)(test_now() * 1000000.0));
    check(n >= 0 && (size_t)n < sizeof(scratch), "scratch path length"); test_mkdir(scratch);
    for (unsigned i = 0; i < sizeof(scenarios) / sizeof(scenarios[0]); ++i) {
        char id[160];
        int length = snprintf(id, sizeof(id), "native-process-supervisor/%s", scenarios[i].name);
        check(length >= 0 && (size_t)length < sizeof(id), "scenario ID length");
        if (!mlf_case_selected(id)) continue;
        mlf_case_start(id);
        char *args[] = {(char *)self, "--case", (char *)scenarios[i].name, (char *)fixture, scratch, NULL};
        int result = test_wait(test_spawn(args), 45);
        if (result) {
            mlf_case_result(result == 124 ? "timeout" : result >= 128 ? "crash" : "fail", result);
            fprintf(stderr, "process supervisor scenario %s failed with exit %d\n", scenarios[i].name, result); return 1;
        }
        mlf_case_result("pass", result);
        printf("ok %s\n", scenarios[i].name); fflush(stdout); ++checks;
    }
    printf("%u native process supervisor tests passed\n", checks); return checks ? 0 : 64;
}
TEST_MAIN(tests)
