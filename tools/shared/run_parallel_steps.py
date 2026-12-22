#!/usr/bin/env python3
"""Minimal statically auditable parallel step runner for independent CI tasks.

Runs explicit `--task NAME [--slots N] [--weight W] [--after DEP]... -- CMD... --end-task`
commands up to `--jobs` concurrent slots with:
- LPT weighted slot scheduling (strictly zero oversubscription; tasks exceeding --jobs rejected),
- DAG dependency ordering (`--after`),
- lock-free SIGINT/SIGTERM capture,
- POSIX session isolation with MLF_BUILD_SCOPE bound to the session PGID,
- Linux per-task PR_SET_CHILD_SUBREAPER tree containment across nested sessions (bounded 2.5s ECHILD reap window; exits 125 fail-closed if cleanup is unconfirmed),
- explicit ownership-loss (ECHILD) detection with zero post-ECHILD / post-wait PGID signaling,
- immediate worker-side fail-fast cancellation broadcast and primary exit-code preservation,
- atomic per-task buffered output flushing and unconditional join-only teardown.
"""
from __future__ import annotations

from dataclasses import dataclass
import os
import re
import select as select_mod
import signal
import subprocess
import sys
import tempfile
import threading
import time
from typing import Callable, Sequence


MAX_ALLOWED_JOBS = 8
DEFAULT_CANCEL_GRACE = 1.5
_TASK_NAME_RE = re.compile(r'^[A-Za-z0-9._-]+$')

_POSIX_SCOPE_EXEC = (
    'import os, sys\n'
    'os.environ["MLF_BUILD_SCOPE"] = str(os.getpgrp())\n'
    'try:\n'
    '    os.execvp(sys.argv[1], sys.argv[1:])\n'
    'except OSError as exc:\n'
    '    sys.stderr.write(f"run_parallel_steps: exec failed for {sys.argv[1]!r}: {exc}\\n")\n'
    '    os._exit(127)\n'
)

# Linux per-task PR_SET_CHILD_SUBREAPER launcher.
# Ensures descendants — even across nested start_new_session=True layers such as
# resource_watchdog.py or tools/testing/run.py — are reparented here and killed
# + reaped within a bounded 2.5s window until waitpid(-1) returns ECHILD. If
# /proc inspection fails or ECHILD is not reached within the 2.5s budget, exits
# 125 (fail-closed, cleanup unconfirmed).
_LINUX_TASK_SUBREAPER_EXEC = '''
import ctypes, errno, os, pathlib, select, signal, sys, time

def _reap_nonblock():
    reaped = {}
    while True:
        try:
            pid, st = os.waitpid(-1, os.WNOHANG)
        except ChildProcessError:
            return reaped, True
        if pid == 0:
            return reaped, False
        reaped[pid] = os.waitstatus_to_exitcode(st)

def _owned_children():
    pid = os.getpid()
    try:
        raw = pathlib.Path(f'/proc/self/task/{pid}/children').read_text()
        return [int(x) for x in raw.split()]
    except OSError as exc:
        if exc.errno != errno.ENOENT:
            raise
    result = []
    with os.scandir('/proc') as entries:
        for entry in entries:
            if not entry.name.isdigit():
                continue
            try:
                stat_raw = pathlib.Path(entry.path, 'stat').read_text()
            except OSError:
                continue
            rest = stat_raw.rsplit(') ', 1)[1].split()
            if int(rest[1]) == pid:
                result.append(int(entry.name))
    return result

def _kill_pgid(pgid, sig):
    try:
        os.killpg(pgid, sig)
    except ProcessLookupError:
        pass

def _signal_owned(sig):
    for pid in _owned_children():
        try:
            os.kill(pid, sig)
        except ProcessLookupError:
            pass

raw_grace = os.environ.pop('_MLF_PARALLEL_CANCEL_GRACE', '1.5')
try:
    inner_grace = max(0.01, min(10.0, float(raw_grace)))
except ValueError:
    inner_grace = 1.5

libc = ctypes.CDLL(None, use_errno=True)
if libc.prctl(36, 1, 0, 0, 0) != 0:
    raise OSError(ctypes.get_errno(), 'PR_SET_CHILD_SUBREAPER')

sig_r, sig_w = os.pipe()
os.set_blocking(sig_r, False)
os.set_blocking(sig_w, False)
signal.set_wakeup_fd(sig_w, warn_on_full_buffer=False)

cancelled = []
def _on_sig(signum, _frame):
    if not cancelled:
        cancelled.append(signum)

for s in (signal.SIGTERM, signal.SIGINT):
    signal.signal(s, _on_sig)

if cancelled:
    os._exit(128 + cancelled[0])

old_mask = signal.pthread_sigmask(signal.SIG_BLOCK, {signal.SIGTERM, signal.SIGINT})
if cancelled:
    signal.pthread_sigmask(signal.SIG_SETMASK, old_mask)
    os._exit(128 + cancelled[0])

child_pid = os.fork()
if child_pid == 0:
    try:
        signal.set_wakeup_fd(-1)
        os.close(sig_r)
        os.close(sig_w)
        for s in (signal.SIGTERM, signal.SIGINT):
            signal.signal(s, signal.SIG_DFL)
        os.setpgid(0, 0)
        os.environ['MLF_BUILD_SCOPE'] = str(os.getpgrp())
        signal.pthread_sigmask(signal.SIG_SETMASK, old_mask)
        os.execvp(sys.argv[1], sys.argv[1:])
    except OSError as exc:
        sys.stderr.write(f'run_parallel_steps: exec failed for {sys.argv[1]!r}: {exc}\\n')
        os._exit(127)
    except BaseException:
        os._exit(127)

try:
    os.setpgid(child_pid, child_pid)
except OSError:
    pass
signal.pthread_sigmask(signal.SIG_SETMASK, old_mask)

child_rc = None
echild = False
proc_error = None
while child_rc is None and not cancelled:
    reaped, echild = _reap_nonblock()
    if child_pid in reaped:
        child_rc = reaped[child_pid]
        break
    if echild:
        break
    select.select([sig_r], [], [], 0.01)

if not echild:
    reaped, echild = _reap_nonblock()
    if child_pid in reaped:
        child_rc = reaped[child_pid]

if cancelled and not echild:
    if child_rc is None:
        _kill_pgid(child_pid, cancelled[0])
        _kill_pgid(child_pid, signal.SIGCONT)
    try:
        _signal_owned(cancelled[0])
        _signal_owned(signal.SIGCONT)
    except OSError as exc:
        proc_error = repr(exc)
    deadline = time.monotonic() + inner_grace
    while time.monotonic() < deadline:
        reaped, echild = _reap_nonblock()
        if child_pid in reaped:
            child_rc = reaped[child_pid]
        if echild:
            break
        time.sleep(0.005)

if not echild:
    if child_rc is None:
        _kill_pgid(child_pid, signal.SIGKILL)
    reap_deadline = time.monotonic() + 2.5
    while True:
        reaped, echild = _reap_nonblock()
        if child_pid in reaped:
            child_rc = reaped[child_pid]
        if echild:
            break
        try:
            _signal_owned(signal.SIGKILL)
        except OSError as exc:
            proc_error = repr(exc)
        if time.monotonic() >= reap_deadline:
            break
        time.sleep(0.005)

if not echild or proc_error is not None:
    os._exit(125)
if cancelled:
    os._exit(128 + cancelled[0])
if child_rc is None:
    os._exit(1)
os._exit(128 + (-child_rc) if child_rc < 0 else child_rc)
'''


@dataclass(frozen=True)
class TaskSpec:
    name: str
    command: tuple[str, ...]
    slots: int = 1
    weight: int = 1
    after: tuple[str, ...] = ()
    order: int = 0


@dataclass
class TaskResult:
    name: str
    order: int
    returncode: int | None
    cancelled: bool
    elapsed: float
    error: BaseException | None
    output_file: object


def available_cpu_count() -> int:
    try:
        if hasattr(os, 'sched_getaffinity'):
            count = len(os.sched_getaffinity(0))
            if count >= 1:
                return count
    except OSError:
        pass
    count = os.cpu_count()
    return count if isinstance(count, int) and count >= 1 else 1


def default_jobs(cpu_count: int | None = None) -> int:
    cpus = available_cpu_count() if cpu_count is None else cpu_count
    if isinstance(cpus, bool) or not isinstance(cpus, int) or cpus < 1:
        raise ValueError(f'cpu_count must be a positive integer, got {cpus!r}')
    return min(4, cpus)


def resolve_jobs(jobs: int | None) -> int:
    value = default_jobs() if jobs is None else jobs
    if isinstance(value, bool) or not isinstance(value, int) or not 1 <= value <= MAX_ALLOWED_JOBS:
        raise ValueError(f'--jobs must be an integer between 1 and {MAX_ALLOWED_JOBS}, got {value!r}')
    return value


def _parse_int(raw: str, label: str, *, minimum: int, maximum: int | None = None) -> int:
    try:
        value = int(raw, 10)
    except ValueError as exc:
        raise ValueError(f'{label} must be an integer, got {raw!r}') from exc
    if value < minimum or (maximum is not None and value > maximum):
        bound = f'{minimum}..{maximum}' if maximum is not None else f'>= {minimum}'
        raise ValueError(f'{label} must be {bound}, got {value}')
    return value


def validate_tasks(tasks: Sequence[TaskSpec], *, jobs: int | None = None) -> list[TaskSpec]:
    if not tasks:
        raise ValueError('at least one --task is required')
    max_slots = resolve_jobs(jobs) if jobs is not None else None
    by_name: dict[str, TaskSpec] = {}
    for task in tasks:
        if not isinstance(task.name, str) or not _TASK_NAME_RE.fullmatch(task.name):
            raise ValueError(f'invalid task name: {task.name!r}')
        if task.name in by_name:
            raise ValueError(f'duplicate task name: {task.name!r}')
        if isinstance(task.slots, bool) or not isinstance(task.slots, int) or task.slots < 1:
            raise ValueError(f'task {task.name!r} slots must be >= 1, got {task.slots!r}')
        if max_slots is not None and task.slots > max_slots:
            raise ValueError(
                f'task {task.name!r} requires {task.slots} slots, exceeding --jobs {max_slots}'
            )
        if isinstance(task.weight, bool) or not isinstance(task.weight, int) or task.weight < 0:
            raise ValueError(f'task {task.name!r} weight must be >= 0, got {task.weight!r}')
        if not task.command or not all(isinstance(arg, str) and arg != '' for arg in task.command):
            raise ValueError(f'task {task.name!r} command must be a non-empty list of strings')
        by_name[task.name] = task

    indegree: dict[str, int] = {t.name: 0 for t in tasks}
    dependents: dict[str, list[str]] = {t.name: [] for t in tasks}
    for task in tasks:
        seen_deps: set[str] = set()
        for dep in task.after:
            if dep not in by_name:
                raise ValueError(f'task {task.name!r} depends on unknown task {dep!r}')
            if dep == task.name:
                raise ValueError(f'task {task.name!r} cannot depend on itself')
            if dep in seen_deps:
                continue
            seen_deps.add(dep)
            indegree[task.name] += 1
            dependents[dep].append(task.name)

    queue = [name for name, deg in indegree.items() if deg == 0]
    visited = 0
    while queue:
        current = queue.pop()
        visited += 1
        for nxt in dependents[current]:
            indegree[nxt] -= 1
            if indegree[nxt] == 0:
                queue.append(nxt)
    if visited != len(tasks):
        cyclic = sorted(name for name, deg in indegree.items() if deg > 0)
        raise ValueError(f'task dependency cycle detected involving: {", ".join(cyclic)}')
    return list(tasks)


def parse_args(argv: Sequence[str]) -> tuple[int, float, list[TaskSpec]]:
    tokens = list(argv)
    idx = 0
    jobs_arg: int | None = None
    cancel_grace = DEFAULT_CANCEL_GRACE

    while idx < len(tokens) and tokens[idx] != '--task':
        tok = tokens[idx]
        if tok == '--jobs':
            if idx + 1 >= len(tokens):
                raise ValueError('--jobs requires an integer value')
            jobs_arg = _parse_int(tokens[idx + 1], '--jobs', minimum=1, maximum=MAX_ALLOWED_JOBS)
            idx += 2
        elif tok == '--cancel-grace':
            if idx + 1 >= len(tokens):
                raise ValueError('--cancel-grace requires a numeric value')
            try:
                cancel_grace = float(tokens[idx + 1])
            except ValueError as exc:
                raise ValueError(f'--cancel-grace must be a float, got {tokens[idx + 1]!r}') from exc
            if not (0.01 <= cancel_grace <= 10.0):
                raise ValueError(f'--cancel-grace must be between 0.01 and 10.0, got {cancel_grace}')
            idx += 2
        else:
            raise ValueError(f'unexpected option before --task: {tok!r}')

    tasks: list[TaskSpec] = []
    while idx < len(tokens):
        if tokens[idx] != '--task':
            raise ValueError(f'expected --task, got {tokens[idx]!r}')
        if idx + 1 >= len(tokens):
            raise ValueError('--task requires a task name')
        name = tokens[idx + 1]
        idx += 2
        slots = 1
        weight = 1
        after: list[str] = []
        while idx < len(tokens) and tokens[idx] != '--':
            opt = tokens[idx]
            if opt == '--slots':
                if idx + 1 >= len(tokens):
                    raise ValueError(f'--slots requires a value for task {name!r}')
                slots = _parse_int(tokens[idx + 1], '--slots', minimum=1)
                idx += 2
            elif opt == '--weight':
                if idx + 1 >= len(tokens):
                    raise ValueError(f'--weight requires a value for task {name!r}')
                weight = _parse_int(tokens[idx + 1], '--weight', minimum=0)
                idx += 2
            elif opt == '--after':
                if idx + 1 >= len(tokens):
                    raise ValueError(f'--after requires a dependency name for task {name!r}')
                after.append(tokens[idx + 1])
                idx += 2
            else:
                raise ValueError(f'unexpected task option {opt!r} before -- for task {name!r}')
        if idx >= len(tokens) or tokens[idx] != '--':
            raise ValueError(f'missing -- command separator for task {name!r}')
        idx += 1
        cmd: list[str] = []
        found_end = False
        while idx < len(tokens):
            if tokens[idx] == '--end-task':
                found_end = True
                idx += 1
                break
            cmd.append(tokens[idx])
            idx += 1
        if not found_end:
            raise ValueError(f'missing --end-task terminator for task {name!r}')
        if not cmd:
            raise ValueError(f'empty command for task {name!r}')
        tasks.append(TaskSpec(
            name=name,
            command=tuple(cmd),
            slots=slots,
            weight=weight,
            after=tuple(after),
            order=len(tasks),
        ))

    resolved_jobs = resolve_jobs(jobs_arg)
    return resolved_jobs, cancel_grace, validate_tasks(tasks, jobs=resolved_jobs)


def _signal_pgid(pgid: int, sig: int) -> None:
    try:
        os.killpg(pgid, sig)
    except ProcessLookupError:
        pass
    except PermissionError:
        # Darwin reports EPERM when only zombie members remain in the group.
        if sys.platform != 'darwin':
            raise


class _LeaderObserver:
    """Observe child exit without reaping so its PID/PGID remains reserved until cleanup.

    Returns one of three explicit states from poll():
    - 'running': child is still alive and unreaped (PGID reserved by us).
    - 'exited': child exited and remains unreaped (PGID still reserved by us).
    - 'lost': child ownership was lost (e.g., ECHILD / SIGCHLD=SIG_IGN auto-reap);
      PID/PGID is NO LONGER reserved and must NEVER be signaled.
    """

    def __init__(self, pid: int):
        self.pid = pid
        self._use_waitid = hasattr(os, 'waitid')
        self._kq = None
        self._state = 'running'
        if not self._use_waitid and hasattr(select_mod, 'kqueue'):
            kq = select_mod.kqueue()
            ev = select_mod.kevent(
                pid,
                filter=select_mod.KQ_FILTER_PROC,
                flags=select_mod.KQ_EV_ADD,
                fflags=select_mod.KQ_NOTE_EXIT,
            )
            try:
                kq.control([ev], 0, 0)
            except ProcessLookupError:
                kq.close()
                # If SIGCHLD is ignored, the kernel auto-reaps exited children
                # so ownership is lost; otherwise the exited child is still an
                # unreaped zombie owned by us.
                if signal.getsignal(signal.SIGCHLD) == signal.SIG_IGN:
                    self._state = 'lost'
                else:
                    self._state = 'exited'
            except BaseException:
                kq.close()
                raise
            else:
                self._kq = kq
        elif not self._use_waitid:
            raise RuntimeError('POSIX non-reaping leader observer requires os.waitid or select.kqueue')

    def poll(self) -> str:
        if self._state != 'running':
            return self._state
        if self._use_waitid:
            try:
                info = os.waitid(os.P_PID, self.pid, os.WEXITED | os.WNOHANG | os.WNOWAIT)
            except ChildProcessError:
                self._state = 'lost'
                return 'lost'
            if info is not None:
                self._state = 'exited'
                return 'exited'
            return 'running'
        if self._kq is not None:
            if self._kq.control(None, 1, 0):
                self._state = 'exited'
                return 'exited'
        return 'running'

    def close(self) -> None:
        if self._kq is not None:
            self._kq.close()
            self._kq = None


def _probe_leader_state(pid: int) -> str:
    """Direct non-reaping kernel state probe independent of any _LeaderObserver instance.

    Returns:
    - 'running': leader alive and unreaped
    - 'exited': leader exited and unreaped (PGID still reserved)
    - 'lost': ChildProcessError (ECHILD) — ownership lost; NEVER signal PGID
    - 'probe_error': non-ECHILD OSError (e.g. EMFILE) — ownership still held
    """
    if hasattr(os, 'waitid'):
        try:
            info = os.waitid(os.P_PID, pid, os.WEXITED | os.WNOHANG | os.WNOWAIT)
        except ChildProcessError:
            return 'lost'
        except OSError:
            return 'probe_error'
        return 'exited' if info is not None else 'running'
    if hasattr(select_mod, 'kqueue'):
        try:
            kq = select_mod.kqueue()
        except OSError:
            return 'probe_error'
        try:
            ev = select_mod.kevent(
                pid,
                filter=select_mod.KQ_FILTER_PROC,
                flags=select_mod.KQ_EV_ADD,
                fflags=select_mod.KQ_NOTE_EXIT,
            )
            try:
                kq.control([ev], 0, 0)
            except ProcessLookupError:
                return 'lost' if signal.getsignal(signal.SIGCHLD) == signal.SIG_IGN else 'exited'
            except OSError:
                return 'probe_error'
            try:
                return 'exited' if kq.control(None, 1, 0) else 'running'
            except OSError:
                return 'probe_error'
        finally:
            try:
                kq.close()
            except OSError:
                pass
    return 'probe_error'


def _run_task_process(
    task: TaskSpec,
    cancel_event: threading.Event,
    poll_signal: Callable[[], int | None],
    cancel_grace: float,
    output_file,
    *,
    cwd: str | os.PathLike[str] | None = None,
    env: dict[str, str] | None = None,
) -> tuple[int | None, bool]:
    """Run one task in its own POSIX session with strictly pre-wait / pre-loss PGID cleanup."""
    if poll_signal() is not None or cancel_event.is_set():
        return None, True

    if os.name != 'posix':
        proc = subprocess.Popen(
            list(task.command),
            cwd=cwd,
            env=env,
            stdin=subprocess.DEVNULL,
            stdout=output_file,
            stderr=subprocess.STDOUT,
        )
        try:
            while True:
                if poll_signal() is not None or cancel_event.is_set():
                    proc.terminate()
                    try:
                        return proc.wait(timeout=cancel_grace), True
                    except subprocess.TimeoutExpired:
                        proc.kill()
                        return proc.wait(), True
                rc = proc.poll()
                if rc is not None:
                    return rc, False
                time.sleep(0.01)
        finally:
            if proc.poll() is None:
                proc.kill()
                proc.wait()

    use_linux_subreaper = sys.platform == 'linux'
    spawn_env = env
    if use_linux_subreaper:
        spawn_cmd = [sys.executable, '-B', '-c', _LINUX_TASK_SUBREAPER_EXEC, *task.command]
        spawn_env = dict(os.environ if env is None else env)
        spawn_env['_MLF_PARALLEL_CANCEL_GRACE'] = f'{cancel_grace:.3f}'
        # Give the per-task Linux subreaper its full inner_grace plus its 2.5s
        # strict-ECHILD reap budget before outer SIGKILL escalation.
        outer_cancel_grace = cancel_grace + 3.0
    else:
        spawn_cmd = [sys.executable, '-B', '-c', _POSIX_SCOPE_EXEC, *task.command]
        outer_cancel_grace = cancel_grace

    proc = subprocess.Popen(
        spawn_cmd,
        cwd=cwd,
        env=spawn_env,
        stdin=subprocess.DEVNULL,
        stdout=output_file,
        stderr=subprocess.STDOUT,
        start_new_session=True,
    )
    observer: _LeaderObserver | None = None
    owns_pgid = True
    reaped = False
    cancelled = False
    cancel_sig = signal.SIGTERM

    def _graceful_terminate_and_reap(sig: int, *, raise_on_lost: bool) -> int | None:
        """Unified graceful pre-wait teardown shared by normal cancel and exception paths.

        On Linux subreaper runs, sends sig+SIGCONT to the subreaper leader and
        waits up to outer_cancel_grace via direct non-reaping probe so the
        subreaper can reap independent-PGID and nested-session descendants
        before any outer SIGKILL fallback. Never signals after ECHILD or wait().
        """
        nonlocal owns_pgid, reaped
        if reaped:
            return proc.returncode
        if not owns_pgid:
            reaped = True
            return proc.returncode
        if use_linux_subreaper:
            try:
                os.kill(proc.pid, sig)
                os.kill(proc.pid, signal.SIGCONT)
            except ProcessLookupError:
                pass
        else:
            _signal_pgid(proc.pid, sig)
            _signal_pgid(proc.pid, signal.SIGCONT)
        def _safe_probe() -> str:
            if raise_on_lost and observer is not None:
                try:
                    return observer.poll()
                except OSError:
                    pass
            try:
                return _probe_leader_state(proc.pid)
            except OSError:
                return 'probe_error'

        deadline = time.monotonic() + outer_cancel_grace
        last_state = 'running'
        while True:
            last_state = _safe_probe()
            if last_state == 'lost':
                owns_pgid = False
                reaped = True
                if raise_on_lost:
                    raise RuntimeError(
                        f'lost child process ownership (ECHILD) during cancel for task {task.name!r} pid={proc.pid}'
                    )
                return None
            if last_state == 'exited' or time.monotonic() >= deadline:
                break
            time.sleep(0.01)
        _signal_pgid(proc.pid, signal.SIGKILL)
        owns_pgid = False
        reaped = True
        try:
            rc = proc.wait()
        except ChildProcessError:
            rc = proc.returncode
        if last_state == 'probe_error' and raise_on_lost:
            raise RuntimeError(
                f'persistent leader probe OSError during cancel for task {task.name!r} pid={proc.pid}'
            )
        return rc

    # Nested try/finally strictly isolates observer.close() from PGID cleanup & reap.
    try:
        try:
            observer = _LeaderObserver(proc.pid)
            state = observer.poll()
            while state == 'running':
                sig = poll_signal()
                if sig is not None or cancel_event.is_set():
                    cancelled = True
                    cancel_sig = sig if sig is not None else signal.SIGTERM
                    break
                time.sleep(0.01)
                state = observer.poll()

            if state == 'lost':
                owns_pgid = False
                reaped = True
                raise RuntimeError(
                    f'lost child process ownership (ECHILD) for task {task.name!r} pid={proc.pid}'
                )

            if cancelled:
                rc = _graceful_terminate_and_reap(cancel_sig, raise_on_lost=True)
                return rc, True

            # Leader exited and remains unreaped (PGID still reserved): clear any
            # surviving same-PGID descendants strictly before single proc.wait().
            _signal_pgid(proc.pid, signal.SIGKILL)
            owns_pgid = False
            reaped = True
            rc = proc.wait()
            return rc, False
        finally:
            if observer is not None:
                observer.close()
    finally:
        if not reaped:
            _graceful_terminate_and_reap(signal.SIGTERM, raise_on_lost=False)


def _exit_code_for_failure(result: TaskResult) -> int:
    if result.error is not None:
        return 1
    if result.returncode is None:
        return 1
    if result.returncode < 0:
        return 128 + (-result.returncode)
    return result.returncode if result.returncode > 0 else 1


def _write_task_output(result: TaskResult, stream) -> None:
    if result.cancelled and result.error is None:
        status = 'CANCELLED'
    elif result.error is not None:
        status = f'ERROR ({type(result.error).__name__}: {result.error})'
    elif result.returncode == 0:
        status = 'PASS'
    else:
        status = f'FAIL (exit {result.returncode})'
    stream.write(f'=== [parallel] {result.name}: {status} ({result.elapsed:.2f}s) ===\n')
    fh = result.output_file
    if fh is not None:
        fh.flush()
        fh.seek(0)
        while True:
            chunk = fh.read(65536)
            if not chunk:
                break
            stream.write(chunk.decode('utf-8', errors='replace'))
    stream.flush()


def run_tasks(
    tasks: Sequence[TaskSpec],
    jobs: int,
    *,
    cancel_grace: float = DEFAULT_CANCEL_GRACE,
    cwd: str | os.PathLike[str] | None = None,
    env: dict[str, str] | None = None,
    stream=None,
    runner_fn=_run_task_process,
) -> int:
    max_slots = resolve_jobs(jobs)
    validated = validate_tasks(tasks, jobs=max_slots)
    out_stream = sys.stdout if stream is None else stream

    received_signals: list[int] = []
    previous_handlers: dict[int, object] = {}
    if os.name == 'posix' and threading.current_thread() is threading.main_thread():
        def _record_signal(signum, _frame):
            # Strictly lock-free: never touch Lock, Event.set, or I/O in a signal handler.
            if not received_signals:
                received_signals.append(signum)

        for sig in (signal.SIGINT, signal.SIGTERM):
            if signal.getsignal(sig) != signal.SIG_IGN:
                previous_handlers[sig] = signal.signal(sig, _record_signal)

    def poll_signal() -> int | None:
        return received_signals[0] if received_signals else None

    cancel_event = threading.Event()

    def sync_cancel() -> None:
        if poll_signal() is not None and not cancel_event.is_set():
            cancel_event.set()

    pending = {t.name: t for t in validated}
    remaining_deps = {t.name: set(t.after) for t in validated}
    task_slots = {t.name: t.slots for t in validated}

    done_lock = threading.Lock()
    completed_queue: list[TaskResult] = []
    running_threads: dict[str, threading.Thread] = {}
    opened_files: list[object] = []
    active_slots = 0
    first_failure: TaskResult | None = None
    flush_error: BaseException | None = None
    passed_count = 0
    start_time = time.monotonic()

    def _worker(task: TaskSpec, output_file) -> None:
        nonlocal first_failure
        t0 = time.monotonic()
        rc: int | None = None
        was_cancelled = False
        err: BaseException | None = None
        try:
            rc, was_cancelled = runner_fn(
                task,
                cancel_event,
                poll_signal,
                cancel_grace,
                output_file,
                cwd=cwd,
                env=env,
            )
        except BaseException as exc:
            err = exc
        elapsed = time.monotonic() - t0
        result = TaskResult(
            name=task.name,
            order=task.order,
            returncode=rc,
            cancelled=was_cancelled,
            elapsed=elapsed,
            error=err,
            output_file=output_file,
        )
        # Immediately lock first_failure and broadcast cancel_event from the
        # worker completion point so blocked log flushing never delays sibling
        # cancellation or allows new tasks to be dispatched.
        with done_lock:
            completed_queue.append(result)
            if result.error is not None or (not result.cancelled and result.returncode != 0):
                if first_failure is None:
                    first_failure = result
                cancel_event.set()

    try:
        try:
            while pending or running_threads:
                sync_cancel()

                with done_lock:
                    finished = list(completed_queue)
                    completed_queue.clear()

                for res in finished:
                    thread = running_threads.pop(res.name, None)
                    if thread is not None:
                        thread.join()
                    active_slots -= task_slots[res.name]
                    if flush_error is None:
                        try:
                            _write_task_output(res, out_stream)
                        except BaseException as exc:
                            flush_error = exc
                            cancel_event.set()
                    if res.error is not None or (not res.cancelled and res.returncode != 0):
                        with done_lock:
                            if first_failure is None:
                                first_failure = res
                        cancel_event.set()
                    elif not res.cancelled and res.returncode == 0:
                        passed_count += 1
                        for deps in remaining_deps.values():
                            deps.discard(res.name)

                sync_cancel()
                with done_lock:
                    has_failure = first_failure is not None
                if cancel_event.is_set() or has_failure or flush_error is not None:
                    pending.clear()
                    if not running_threads:
                        break
                    time.sleep(0.01)
                    continue

                ready = sorted(
                    (task for name, task in pending.items() if not remaining_deps[name]),
                    key=lambda t: (-t.weight, t.order),
                )
                launched_any = False
                for task in ready:
                    sync_cancel()
                    if cancel_event.is_set() or flush_error is not None:
                        pending.clear()
                        break
                    need = task_slots[task.name]
                    if active_slots + need > max_slots:
                        continue
                    output_file = tempfile.TemporaryFile(mode='w+b')
                    opened_files.append(output_file)
                    thread = threading.Thread(
                        target=_worker,
                        args=(task, output_file),
                        name=f'parallel-{task.name}',
                    )
                    del pending[task.name]
                    active_slots += need
                    try:
                        thread.start()
                    except BaseException:
                        active_slots -= need
                        cancel_event.set()
                        raise
                    running_threads[task.name] = thread
                    launched_any = True

                if not launched_any and running_threads:
                    time.sleep(0.01)
                elif not running_threads and pending:
                    raise RuntimeError('parallel scheduler stalled with pending tasks')
        finally:
            # Unconditional join-only teardown: never perform I/O here that could skip joining.
            if running_threads:
                cancel_event.set()
            while running_threads:
                sync_cancel()
                for name, thread in list(running_threads.items()):
                    thread.join(timeout=0.02)
                    if not thread.is_alive():
                        running_threads.pop(name, None)
            with done_lock:
                stragglers = list(completed_queue)
                completed_queue.clear()
                for res in stragglers:
                    if res.error is not None or (not res.cancelled and res.returncode != 0):
                        if first_failure is None:
                            first_failure = res
            for fh in opened_files:
                try:
                    fh.close()
                except OSError:
                    pass
    finally:
        for sig, handler in previous_handlers.items():
            signal.signal(sig, handler)

    sig = poll_signal()
    if sig is not None:
        return 128 + sig
    # Preserve the primary non-zero task failure even if log flushing also failed.
    if first_failure is not None:
        if flush_error is not None:
            try:
                sys.stderr.write(
                    f'run_parallel_steps: output flush error ({type(flush_error).__name__}: {flush_error}) '
                    f'while preserving primary failure from task {first_failure.name!r}\n'
                )
            except OSError:
                pass
        return _exit_code_for_failure(first_failure)
    if flush_error is not None:
        raise flush_error

    total_elapsed = time.monotonic() - start_time
    out_stream.write(
        f'[parallel] {passed_count}/{len(validated)} tasks passed in {total_elapsed:.2f}s (jobs={max_slots})\n'
    )
    out_stream.flush()
    sig = poll_signal()
    if sig is not None:
        return 128 + sig
    return 0


def main(argv: Sequence[str] | None = None) -> int:
    try:
        jobs, cancel_grace, tasks = parse_args(sys.argv[1:] if argv is None else argv)
    except ValueError as exc:
        sys.stderr.write(f'run_parallel_steps: {exc}\n')
        return 2
    return run_tasks(tasks, jobs, cancel_grace=cancel_grace)


if __name__ == '__main__':
    raise SystemExit(main())
