#!/usr/bin/env python3
"""Unit controls for tools/shared/run_parallel_steps.py, resource_watchdog containment, and NCG C-object isolation."""
from __future__ import annotations

import errno
import importlib.util
import io
import json
import os
from pathlib import Path
import signal
import subprocess
import sys
import tempfile
import threading
import time
import types
import unittest
from unittest.mock import patch

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
if str(HERE) not in sys.path:
    sys.path.insert(0, str(HERE))
import run_parallel_steps as R


def wait_pids_gone(test_case: unittest.TestCase, pids: dict[str, int], timeout: float = 4.0) -> None:
    deadline = time.monotonic() + timeout
    for role, pid in pids.items():
        while time.monotonic() < deadline:
            try:
                os.kill(pid, 0)
            except ProcessLookupError:
                break
            time.sleep(0.02)
        with test_case.assertRaises(ProcessLookupError, msg=f'{role} pid {pid} leaked'):
            os.kill(pid, 0)


def make_term_ignoring_grandchild_script(*, close_stdio: bool, leader_exit_code: int | None) -> str:
    close_code = (
        'import os\n'
        'for fd in (0, 1, 2):\n'
        '    try: os.close(fd)\n'
        '    except OSError: pass\n'
    ) if close_stdio else ''
    grand_code = (
        'import json, os, pathlib, signal, sys, time\n'
        'signal.signal(signal.SIGTERM, signal.SIG_IGN)\n'
        + close_code +
        'tmp = pathlib.Path(sys.argv[1]).with_suffix(".tmp")\n'
        'tmp.write_text(json.dumps({"child": int(sys.argv[2]), "grand": os.getpid()}))\n'
        'os.replace(tmp, pathlib.Path(sys.argv[1]))\n'
        'time.sleep(60)\n'
    )
    if leader_exit_code is not None:
        tail = (
            'deadline = time.monotonic() + 5.0\n'
            'while not pathlib.Path(sys.argv[1]).is_file() and time.monotonic() < deadline:\n'
            '    time.sleep(0.01)\n'
            f'raise SystemExit({leader_exit_code})\n'
        )
    else:
        tail = 'time.sleep(60)\n'
    return (
        'import os, pathlib, subprocess, sys, time\n'
        f'grand_code = {grand_code!r}\n'
        'subprocess.Popen([sys.executable, "-c", grand_code, sys.argv[1], str(os.getpid())])\n'
        + tail
    )


def make_persistent_term_ignoring_writer_script() -> str:
    """Spawn a SIGTERM-ignoring writer that continuously appends to target_file after announcing readiness."""
    return (
        'import json, os, pathlib, signal, sys, time\n'
        'signal.signal(signal.SIGTERM, signal.SIG_IGN)\n'
        'ready = pathlib.Path(sys.argv[1])\n'
        'target = pathlib.Path(sys.argv[2])\n'
        'tmp = ready.with_suffix(".tmp")\n'
        'tmp.write_text(json.dumps({\n'
        '    "pid": os.getpid(),\n'
        '    "pgid": os.getpgrp(),\n'
        '    "scope": os.environ.get("MLF_BUILD_SCOPE", ""),\n'
        '}))\n'
        'os.replace(tmp, ready)\n'
        'i = 0\n'
        'while True:\n'
        '    with target.open("ab") as fh:\n'
        '        fh.write(f"tick-{i}\\n".encode())\n'
        '        fh.flush()\n'
        '    i += 1\n'
        '    time.sleep(0.02)\n'
    )


class ParseAndValidationTests(unittest.TestCase):
    def test_parse_valid_tasks_including_inner_double_dash(self):
        jobs, grace, tasks = R.parse_args([
            '--jobs', '4',
            '--cancel-grace', '0.5',
            '--task', 'first', '--slots', '2', '--weight', '100', '--',
            'python3', '-B', 'tools/testing/run.py', 'demo', '--', '--flag', 'val', '--end-task',
            '--task', 'second', '--after', 'first', '--',
            'python3', '-c', 'print(1)', '--end-task',
        ])
        self.assertEqual(jobs, 4)
        self.assertEqual(grace, 0.5)
        self.assertEqual([t.name for t in tasks], ['first', 'second'])
        self.assertEqual(tasks[0].slots, 2)
        self.assertEqual(tasks[0].weight, 100)
        self.assertEqual(
            tasks[0].command,
            ('python3', '-B', 'tools/testing/run.py', 'demo', '--', '--flag', 'val'),
        )
        self.assertEqual(tasks[1].after, ('first',))

    def test_parse_rejects_malformed_inputs_and_oversubscribed_slots(self):
        bad_argvs = [
            [],
            ['--jobs', '0', '--task', 'a', '--', 'true', '--end-task'],
            ['--jobs', '9', '--task', 'a', '--', 'true', '--end-task'],
            ['--jobs', '1', '--task', 'a', '--slots', '2', '--', 'true', '--end-task'],  # P2-1: slots > jobs
            ['--cancel-grace', '0.001', '--task', 'a', '--', 'true', '--end-task'],
            ['--unknown', '--task', 'a', '--', 'true', '--end-task'],
            ['--task', 'a', '--', 'true'],  # missing --end-task
            ['--task', 'a', '--', '--end-task'],  # empty command
            ['--task', 'a', 'true', '--end-task'],  # missing --
            ['--task', 'a', '--slots', '0', '--', 'true', '--end-task'],
            ['--task', 'a', '--weight', '-1', '--', 'true', '--end-task'],
            ['--task', 'bad/name', '--', 'true', '--end-task'],
            ['--task', 'a', '--', 'true', '--end-task', '--task', 'a', '--', 'true', '--end-task'],
            ['--task', 'a', '--after', 'missing', '--', 'true', '--end-task'],
            ['--task', 'a', '--after', 'a', '--', 'true', '--end-task'],
            [
                '--task', 'a', '--after', 'b', '--', 'true', '--end-task',
                '--task', 'b', '--after', 'a', '--', 'true', '--end-task',
            ],
        ]
        for idx, argv in enumerate(bad_argvs):
            with self.subTest(idx=idx, argv=argv):
                with self.assertRaises(ValueError):
                    R.parse_args(argv)
                err = io.StringIO()
                with patch.object(sys, 'stderr', err):
                    self.assertEqual(R.main(argv), 2)
                self.assertIn('run_parallel_steps:', err.getvalue())

    def test_available_cpu_count_and_default_jobs(self):
        with patch.object(R.os, 'sched_getaffinity', return_value={0, 1, 2}, create=True):
            self.assertEqual(R.available_cpu_count(), 3)
            self.assertEqual(R.default_jobs(), 3)
        with patch.object(R.os, 'sched_getaffinity', side_effect=OSError('unsupported'), create=True), \
             patch.object(R.os, 'cpu_count', return_value=16):
            self.assertEqual(R.available_cpu_count(), 16)
            self.assertEqual(R.default_jobs(), 4)
        for bad in (0, -1, True, '4'):
            with self.subTest(bad=bad), self.assertRaises(ValueError):
                R.default_jobs(bad)
            with self.subTest(bad_resolve=bad), self.assertRaises(ValueError):
                R.resolve_jobs(bad)


class SchedulerAndProcessLifecycleTests(unittest.TestCase):
    def test_lpt_ordering_dag_deps_true_concurrency_and_slot_cap(self):
        # 1. LPT + DAG dependency order with jobs=1
        order: list[str] = []
        tasks = [
            R.TaskSpec('small', ('noop',), slots=1, weight=10, order=0),
            R.TaskSpec('heavy', ('noop',), slots=1, weight=100, order=1),
            R.TaskSpec('dep', ('noop',), slots=1, weight=500, after=('heavy',), order=2),
            R.TaskSpec('mid', ('noop',), slots=1, weight=50, order=3),
        ]

        def fake_runner(task, cancel_event, poll_signal, grace, output_file, **kwargs):
            order.append(task.name)
            return 0, False

        buf = io.StringIO()
        self.assertEqual(R.run_tasks(tasks, 1, stream=buf, runner_fn=fake_runner), 0)
        self.assertEqual(order, ['heavy', 'dep', 'mid', 'small'])

        # 2. True concurrency across 3 independent tasks
        barrier = threading.Barrier(3, timeout=5.0)
        conc_tasks = [R.TaskSpec(f't{i}', ('noop',), slots=1, weight=10 - i, order=i) for i in range(3)]

        def barrier_runner(task, cancel_event, poll_signal, grace, output_file, **kwargs):
            barrier.wait()
            return 0, False

        self.assertEqual(R.run_tasks(conc_tasks, 4, stream=io.StringIO(), runner_fn=barrier_runner), 0)

        # 3. Weighted slot cap: slots=2 under jobs=4 allows peak 2 concurrent tasks
        lock = threading.Lock()
        active = 0
        peak = 0
        heavy_tasks = [R.TaskSpec(f'h{i}', ('noop',), slots=2, weight=10 - i, order=i) for i in range(4)]

        def cap_runner(task, cancel_event, poll_signal, grace, output_file, **kwargs):
            nonlocal active, peak
            with lock:
                active += 1
                peak = max(peak, active)
            time.sleep(0.04)
            with lock:
                active -= 1
            return 0, False

        self.assertEqual(R.run_tasks(heavy_tasks, 4, stream=io.StringIO(), runner_fn=cap_runner), 0)
        self.assertEqual(peak, 2)

        # P2-1: task requiring more slots than jobs must fail closed, never silently clamp.
        with self.assertRaisesRegex(ValueError, 'exceeding --jobs 1'):
            R.run_tasks(heavy_tasks[:1], 1, stream=io.StringIO(), runner_fn=cap_runner)

    def test_mlf_build_scope_bound_to_session_pgid_and_atomic_output_buffering(self):
        if os.name != 'posix':
            return
        with tempfile.TemporaryDirectory(prefix='parallel-scope-') as tmp:
            probe_file = Path(tmp) / 'scope.json'
            script = (
                'import json, os, pathlib, sys; '
                'pathlib.Path(sys.argv[1]).write_text(json.dumps('
                '{"pid": os.getpid(), "pgid": os.getpgrp(), "scope": os.environ.get("MLF_BUILD_SCOPE", "")})); '
                'print("hello-from-child")'
            )
            buf = io.StringIO()
            rc = R.run_tasks(
                [R.TaskSpec('scope-check', (sys.executable, '-B', '-c', script, str(probe_file)), order=0)],
                2,
                stream=buf,
            )
            self.assertEqual(rc, 0)
            info = json.loads(probe_file.read_text())
            self.assertEqual(info['scope'], str(info['pgid']))
            self.assertEqual(info['pid'], info['pgid'])
            self.assertIn('=== [parallel] scope-check: PASS', buf.getvalue())
            self.assertIn('hello-from-child', buf.getvalue())

    def test_fail_fast_reaps_term_ignoring_grandchildren_and_preserves_first_exit_code(self):
        if os.name != 'posix':
            return
        for close_stdio in (False, True):
            with self.subTest(close_stdio=close_stdio), tempfile.TemporaryDirectory(prefix='parallel-reap-') as tmp:
                pid_file = Path(tmp) / 'pids.json'
                slow_script = make_term_ignoring_grandchild_script(close_stdio=close_stdio, leader_exit_code=None)
                fail_script = (
                    'import pathlib, sys, time; '
                    'd = time.monotonic() + 5.0\n'
                    'while not pathlib.Path(sys.argv[1]).is_file() and time.monotonic() < d: time.sleep(0.01)\n'
                    'raise SystemExit(19 if pathlib.Path(sys.argv[1]).is_file() else 99)\n'
                )
                tasks = [
                    R.TaskSpec('slow', (sys.executable, '-B', '-c', slow_script, str(pid_file)), weight=100, order=0),
                    R.TaskSpec('fail', (sys.executable, '-B', '-c', fail_script, str(pid_file)), weight=50, order=1),
                    R.TaskSpec('blocked', (sys.executable, '-B', '-c', 'raise SystemExit(77)'), after=('fail',), order=2),
                ]
                buf = io.StringIO()
                t0 = time.monotonic()
                rc = R.run_tasks(tasks, 2, cancel_grace=0.1, stream=buf)
                elapsed = time.monotonic() - t0
                self.assertEqual(rc, 19)
                self.assertLess(elapsed, 4.0)
                self.assertTrue(pid_file.is_file())
                wait_pids_gone(self, json.loads(pid_file.read_text()))
                self.assertNotIn('blocked', buf.getvalue())

    def test_real_resource_watchdog_cross_session_cancel_stops_persistent_writer(self):
        """P1-1: Real resource_watchdog.py + SIGTERM-ignoring persistent writer under fail-fast & SIGTERM."""
        if sys.platform != 'linux':
            return
        watchdog = HERE / 'resource_watchdog.py'
        writer_script = make_persistent_term_ignoring_writer_script()

        # (a) Sibling failure triggering fail-fast under both normal grace (1.0s > 0.5s)
        #     and short grace (0.1s < 0.5s, proving Linux subreaper catches cross-session orphans).
        for grace in (1.0, 0.1):
            with self.subTest(mode='sibling-fail', grace=grace), tempfile.TemporaryDirectory(prefix='parallel-wd-fail-') as tmp:
                root = Path(tmp)
                wd_out = root / 'wd-out'
                ready = root / 'writer.ready'
                target = root / 'writer.log'
                fail_script = (
                    'import pathlib, sys, time\n'
                    'd = time.monotonic() + 8.0\n'
                    'while (not pathlib.Path(sys.argv[1]).is_file() or not pathlib.Path(sys.argv[2]).is_file()) and time.monotonic() < d:\n'
                    '    time.sleep(0.01)\n'
                    'raise SystemExit(23 if pathlib.Path(sys.argv[1]).is_file() else 99)\n'
                )
                wd_cmd = (
                    sys.executable, '-B', str(watchdog),
                    '--seconds', '60', '--address-space-mib', '512', '--rss-mib', '256', '--disk-free-mib', '1',
                    str(wd_out),
                    sys.executable, '-B', '-c', writer_script, str(ready), str(target),
                )
                tasks = [
                    R.TaskSpec('watched-writer', wd_cmd, weight=100, order=0),
                    R.TaskSpec('sibling-fail', (sys.executable, '-B', '-c', fail_script, str(ready), str(target)), weight=50, order=1),
                ]
                buf = io.StringIO()
                rc = R.run_tasks(tasks, 2, cancel_grace=grace, stream=buf)
                self.assertEqual(rc, 23, buf.getvalue())
                info = json.loads(ready.read_text())
                # resource_watchdog must rebind MLF_BUILD_SCOPE to its new session PGID.
                self.assertEqual(info['scope'], str(info['pgid']), info)
                # Writer must ALREADY be dead on return and target file must stop growing.
                with self.assertRaises(ProcessLookupError, msg=f'watchdog writer pid {info["pid"]} still alive on return'):
                    os.kill(info['pid'], 0)
                size_after = target.stat().st_size
                self.assertGreater(size_after, 0)
                time.sleep(0.15)
                self.assertEqual(target.stat().st_size, size_after, 'orphan writer kept writing after return')

        # (b) External SIGTERM to run_parallel_steps.py coordinator while real resource_watchdog.py runs.
        with self.subTest(mode='coordinator-sigterm'), tempfile.TemporaryDirectory(prefix='parallel-wd-term-') as tmp:
            root = Path(tmp)
            wd_out = root / 'wd-out'
            ready = root / 'writer.ready'
            target = root / 'writer.log'
            proc = subprocess.Popen(
                [
                    sys.executable, '-B', str(HERE / 'run_parallel_steps.py'),
                    '--jobs', '2', '--cancel-grace', '1.0',
                    '--task', 'watched-writer', '--',
                    sys.executable, '-B', str(watchdog),
                    '--seconds', '60', '--address-space-mib', '512', '--rss-mib', '256', '--disk-free-mib', '1',
                    str(wd_out),
                    sys.executable, '-B', '-c', writer_script, str(ready), str(target),
                    '--end-task',
                ],
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                start_new_session=True,
            )
            try:
                deadline = time.monotonic() + 8.0
                while (not ready.is_file() or not target.is_file()) and time.monotonic() < deadline:
                    if proc.poll() is not None:
                        _, err = proc.communicate(timeout=2)
                        self.fail(f'coordinator exited early rc={proc.returncode}: {err.decode(errors="replace")}')
                    time.sleep(0.01)
                self.assertTrue(ready.is_file() and target.is_file(), 'watched writer did not become ready')
                os.kill(proc.pid, signal.SIGTERM)
                _, err = proc.communicate(timeout=6.0)
                self.assertEqual(proc.returncode, 128 + signal.SIGTERM, err.decode(errors='replace'))
                info = json.loads(ready.read_text())
                self.assertEqual(info['scope'], str(info['pgid']), info)
                with self.assertRaises(ProcessLookupError, msg=f'watchdog writer pid {info["pid"]} still alive after SIGTERM'):
                    os.kill(info['pid'], 0)
                size_after = target.stat().st_size
                self.assertGreater(size_after, 0)
                time.sleep(0.15)
                self.assertEqual(target.stat().st_size, size_after, 'orphan writer kept writing after SIGTERM')
            finally:
                if proc.poll() is None:
                    try:
                        os.killpg(proc.pid, signal.SIGKILL)
                    except ProcessLookupError:
                        proc.kill()
                    proc.wait(timeout=2)
                for s in (proc.stdout, proc.stderr):
                    if s is not None:
                        s.close()

    def test_normal_exit_reaps_redirected_same_pgid_straggler_strictly_before_wait(self):
        if os.name != 'posix':
            return
        with tempfile.TemporaryDirectory(prefix='parallel-prewait-') as tmp:
            pid_file = Path(tmp) / 'pids.json'
            script = make_term_ignoring_grandchild_script(close_stdio=True, leader_exit_code=0)
            events: list[str] = []
            orig_signal = R._signal_pgid
            orig_wait = subprocess.Popen.wait

            def spy_signal(pgid, sig):
                events.append(f'killpg:{int(sig)}')
                return orig_signal(pgid, sig)

            def spy_wait(proc_self, *a, **kw):
                events.append('wait')
                return orig_wait(proc_self, *a, **kw)

            with patch.object(R, '_signal_pgid', side_effect=spy_signal), \
                 patch.object(subprocess.Popen, 'wait', autospec=True, side_effect=spy_wait):
                rc = R.run_tasks(
                    [R.TaskSpec('leader-exits', (sys.executable, '-B', '-c', script, str(pid_file)), order=0)],
                    1,
                    cancel_grace=0.1,
                    stream=io.StringIO(),
                )
            self.assertEqual(rc, 0)
            self.assertIn('wait', events)
            wait_idx = events.index('wait')
            self.assertTrue(any(e.startswith('killpg:') for e in events[:wait_idx]), events)
            self.assertFalse(any(e.startswith('killpg:') for e in events[wait_idx:]), events)
            wait_pids_gone(self, json.loads(pid_file.read_text()))

    def test_echild_ownership_loss_and_observer_close_error_never_signal_lost_pgid(self):
        """P1-2: (a) ECHILD on first observe, (b) ECHILD during cancel, (c) observer.close() OSError."""
        if os.name != 'posix':
            return

        # (a) First observation returns 'lost' (ECHILD): must fail closed with ZERO _signal_pgid calls.
        with self.subTest(case='first-observe-echild'):
            signals_sent: list[tuple[int, int]] = []
            waits: list[int] = []

            class FakeProc:
                pid = 424242
                def wait(self):
                    waits.append(self.pid)
                    return 0

            class LostFirstObserver:
                def __init__(self, pid):
                    self.pid = pid
                    self.closed = False
                def poll(self):
                    return 'lost'
                def close(self):
                    self.closed = True

            with patch.object(subprocess, 'Popen', return_value=FakeProc()), \
                 patch.object(R, '_LeaderObserver', LostFirstObserver), \
                 patch.object(R, '_signal_pgid', side_effect=lambda pg, s: signals_sent.append((pg, int(s)))):
                rc = R.run_tasks([R.TaskSpec('lost-first', ('noop',), order=0)], 1, stream=io.StringIO())
            self.assertNotEqual(rc, 0)
            self.assertEqual(signals_sent, [], 'must NEVER signal PGID after ECHILD ownership loss')
            self.assertEqual(waits, [], 'must not reap after ECHILD ownership loss')

        # (b) ECHILD during cancel grace loop: must fail closed and NEVER send post-ECHILD SIGKILL.
        with self.subTest(case='cancel-echild'):
            signals_sent: list[tuple[int, int]] = []
            waits: list[int] = []
            poll_count = [0]

            class FakeProc:
                pid = 434343
                def wait(self):
                    waits.append(self.pid)
                    return 0

            class LostDuringCancelObserver:
                def __init__(self, pid):
                    self.pid = pid
                def poll(self):
                    poll_count[0] += 1
                    return 'running' if poll_count[0] == 1 else 'lost'
                def close(self):
                    pass

            cancel_ev = threading.Event()
            cancel_ev.set()  # Trigger cancel immediately after first 'running' poll? No, pre-check runs first.
            cancel_after_spawn = threading.Event()

            def trigger_cancel_on_poll():
                return signal.SIGTERM if poll_count[0] >= 1 else None

            with patch.object(subprocess, 'Popen', return_value=FakeProc()), \
                 patch.object(R, '_LeaderObserver', LostDuringCancelObserver), \
                 patch.object(R, '_signal_pgid', side_effect=lambda pg, s: signals_sent.append((pg, int(s)))), \
                 patch.object(os, 'kill', side_effect=lambda pid, s: None):
                with tempfile.TemporaryFile(mode='w+b') as tf:
                    with self.assertRaisesRegex(RuntimeError, 'ECHILD'):
                        R._run_task_process(
                            R.TaskSpec('lost-cancel', ('noop',), order=0),
                            cancel_after_spawn,
                            trigger_cancel_on_poll,
                            0.2,
                            tf,
                        )
            self.assertFalse(any(s == int(signal.SIGKILL) for _, s in signals_sent),
                             f'must NEVER send SIGKILL after cancel ECHILD: {signals_sent}')
            self.assertEqual(waits, [])

        # (c1) observer.close() throws AFTER poll error (before reap): outer finally MUST still killpg & reap!
        with self.subTest(case='observer-close-error-before-reap'):
            events: list[str] = []

            class FakeProc:
                pid = 444444
                def wait(self):
                    events.append('wait')
                    return -9

            class FailingPollAndCloseObserver:
                def __init__(self, pid):
                    self.pid = pid
                def poll(self):
                    raise OSError('poll exploded')
                def close(self):
                    events.append('close-raises')
                    raise OSError('close exploded')

            with patch.object(subprocess, 'Popen', return_value=FakeProc()), \
                 patch.object(R, '_LeaderObserver', FailingPollAndCloseObserver), \
                 patch.object(R, '_probe_leader_state', return_value='exited'), \
                 patch.object(os, 'kill', side_effect=lambda pid, s: events.append(f'kill:{int(s)}')), \
                 patch.object(R, '_signal_pgid', side_effect=lambda pg, s: events.append(f'killpg:{int(s)}')):
                rc = R.run_tasks([R.TaskSpec('close-err-pre', ('noop',), order=0)], 1, stream=io.StringIO())
            self.assertNotEqual(rc, 0)
            self.assertIn('close-raises', events)
            self.assertIn('wait', events)
            wait_idx = events.index('wait')
            self.assertTrue(any(e.startswith('killpg:') for e in events[:wait_idx]), events)
            self.assertFalse(any(e.startswith(('killpg:', 'kill:')) for e in events[wait_idx:]), events)

        # (c2) observer.close() throws AFTER normal wait: ZERO post-wait killpg and ZERO 2nd wait!
        with self.subTest(case='observer-close-error-after-reap'):
            events: list[str] = []

            class FakeProc:
                pid = 454545
                def wait(self):
                    events.append('wait')
                    return 0

            class FailingCloseAfterReapObserver:
                def __init__(self, pid):
                    self.pid = pid
                def poll(self):
                    return 'exited'
                def close(self):
                    events.append('close-raises')
                    raise OSError('close failed after reap')

            with patch.object(subprocess, 'Popen', return_value=FakeProc()), \
                 patch.object(R, '_LeaderObserver', FailingCloseAfterReapObserver), \
                 patch.object(R, '_signal_pgid', side_effect=lambda pg, s: events.append(f'killpg:{int(s)}')):
                rc = R.run_tasks([R.TaskSpec('close-err-post', ('noop',), order=0)], 1, stream=io.StringIO())
            self.assertNotEqual(rc, 0)
            self.assertEqual(events.count('wait'), 1, events)
            wait_idx = events.index('wait')
            self.assertFalse(any(e.startswith('killpg:') for e in events[wait_idx:]), events)

    def test_observer_poll_and_close_oserror_gracefully_reaps_real_linux_writer(self):
        """P1-2: Real persistent writer under Linux subreaper must be reaped when observer.poll() or close() raises OSError."""
        if sys.platform != 'linux':
            return
        writer_script = make_persistent_term_ignoring_writer_script()
        for mode in ('poll-oserror', 'close-oserror'):
            with self.subTest(mode=mode), tempfile.TemporaryDirectory(prefix=f'parallel-obs-{mode}-') as tmp:
                root = Path(tmp)
                ready = root / 'writer.ready'
                target = root / 'writer.log'
                orig_observer = R._LeaderObserver

                class FaultyObserver(orig_observer):
                    def __init__(self, pid):
                        super().__init__(pid)
                        self._triggered = False

                    def poll(self):
                        if not self._triggered and ready.is_file() and target.is_file():
                            self._triggered = True
                            if mode == 'poll-oserror':
                                raise OSError('injected observer poll failure')
                            # For close-oserror: force exit of inner try via poll error, then close() ALSO throws.
                            raise RuntimeError('injected error before close')
                        return super().poll()

                    def close(self):
                        super().close()
                        if mode == 'close-oserror' and self._triggered:
                            raise OSError('injected observer close failure')

                task = R.TaskSpec(
                    'real-writer',
                    (sys.executable, '-B', '-c', writer_script, str(ready), str(target)),
                    order=0,
                )
                with patch.object(R, '_LeaderObserver', FaultyObserver):
                    rc = R.run_tasks([task], 1, cancel_grace=0.2, stream=io.StringIO())
                self.assertNotEqual(rc, 0)
                self.assertTrue(ready.is_file() and target.is_file(), 'real writer did not start before fault injection')
                info = json.loads(ready.read_text())
                with self.assertRaises(ProcessLookupError, msg=f'{mode}: real writer pid {info["pid"]} leaked as orphan'):
                    os.kill(info['pid'], 0)
                size_after = target.stat().st_size
                self.assertGreater(size_after, 0)
                time.sleep(0.15)
                self.assertEqual(target.stat().st_size, size_after, f'{mode}: orphan writer kept writing after return')

    def test_persistent_probe_oserror_in_run_parallel_steps_still_kills_and_reaps_real_writer(self):
        """P1-2: Persistent non-ECHILD kernel OSError (EMFILE) in observer & fallback probe still SIGKILLs & reaps."""
        if os.name != 'posix':
            return
        writer_script = make_persistent_term_ignoring_writer_script()
        with tempfile.TemporaryDirectory(prefix='parallel-persist-probe-') as tmp:
            root = Path(tmp)
            ready = root / 'writer.ready'
            target = root / 'writer.log'
            orig_signal = R._signal_pgid
            orig_wait = subprocess.Popen.wait
            events: list[str] = []
            fault_active = [False]

            def spy_signal(pgid, sig):
                events.append(f'killpg:{int(sig)}')
                return orig_signal(pgid, sig)

            def spy_wait(proc_self, *a, **kw):
                events.append('wait')
                return orig_wait(proc_self, *a, **kw)

            task = R.TaskSpec(
                'real-writer-persist',
                (sys.executable, '-B', '-c', writer_script, str(ready), str(target)),
                order=0,
            )
            if hasattr(os, 'waitid'):
                # Exercise BOTH real _LeaderObserver.poll() and real _probe_leader_state()
                # against persistent kernel os.waitid OSError(EMFILE).
                orig_waitid = os.waitid

                def broken_waitid(idtype, pid, options):
                    if fault_active[0] or (ready.is_file() and target.is_file()):
                        fault_active[0] = True
                        raise OSError(errno.EMFILE, 'injected persistent waitid EMFILE')
                    return orig_waitid(idtype, pid, options)

                with patch.object(os, 'waitid', side_effect=broken_waitid), \
                     patch.object(R, '_signal_pgid', side_effect=spy_signal), \
                     patch.object(subprocess.Popen, 'wait', autospec=True, side_effect=spy_wait):
                    rc = R.run_tasks([task], 1, cancel_grace=0.1, stream=io.StringIO())
            else:
                # macOS/BSD kqueue path: inject persistent EMFILE into observer.poll() AND select.kqueue().
                orig_observer = R._LeaderObserver
                orig_kqueue = R.select_mod.kqueue

                class PersistentFaultObserver(orig_observer):
                    def poll(self):
                        if fault_active[0] or (ready.is_file() and target.is_file()):
                            fault_active[0] = True
                            raise OSError(errno.EMFILE, 'injected persistent kqueue poll EMFILE')
                        return super().poll()

                def broken_kqueue():
                    if fault_active[0]:
                        raise OSError(errno.EMFILE, 'injected persistent kqueue() EMFILE')
                    return orig_kqueue()

                with patch.object(R, '_LeaderObserver', PersistentFaultObserver), \
                     patch.object(R.select_mod, 'kqueue', side_effect=broken_kqueue), \
                     patch.object(R, '_signal_pgid', side_effect=spy_signal), \
                     patch.object(subprocess.Popen, 'wait', autospec=True, side_effect=spy_wait):
                    rc = R.run_tasks([task], 1, cancel_grace=0.1, stream=io.StringIO())

            self.assertNotEqual(rc, 0)
            self.assertTrue(fault_active[0], 'persistent kernel probe fault never triggered')
            self.assertEqual(events.count('wait'), 1, events)
            wait_idx = events.index('wait')
            self.assertIn(f'killpg:{int(signal.SIGKILL)}', events[:wait_idx], events)
            self.assertEqual(events[wait_idx + 1:], [], f'signals emitted after wait(): {events}')
            info = json.loads(ready.read_text())
            with self.assertRaises(ProcessLookupError, msg=f'real writer pid {info["pid"]} survived persistent probe OSError'):
                os.kill(info['pid'], 0)
            size_after = target.stat().st_size
            self.assertGreater(size_after, 0)
            time.sleep(0.15)
            self.assertEqual(target.stat().st_size, size_after, 'orphan writer kept writing after persistent probe OSError')

    def test_blocked_flush_does_not_delay_cancel_or_dispatch_and_flush_error_preserves_primary_exit_code(self):
        """P1-3: Blocked stream cannot delay sibling cancel / allow new dispatch; flush error cannot mask exit 19."""
        # (a) Blocking stdout handshake: while task A is blocked inside stream.write(),
        #     task B fails -> running sibling C MUST see cancel_event immediately, and pending task D MUST NOT start!
        with self.subTest(case='blocked-flush-immediate-cancel'):
            a_in_flush = threading.Event()
            release_flush = threading.Event()
            c_started = threading.Event()
            c_cancelled_during_flush = threading.Event()
            b_can_fail = threading.Event()
            d_started = threading.Event()

            class BlockingStream:
                def write(self, text):
                    if 'task-a: PASS' in text:
                        a_in_flush.set()
                        b_can_fail.set()
                        # Wait until sibling C proves it saw cancel_event WHILE flush is still blocked!
                        release_flush.wait(timeout=5.0)

                def flush(self):
                    pass

            def worker_fn(task, cancel_event, poll_signal, grace, output_file, **kwargs):
                if task.name == 'task-a':
                    c_started.wait(timeout=5.0)
                    return 0, False
                if task.name == 'task-b':
                    b_can_fail.wait(timeout=5.0)
                    return 19, False
                if task.name == 'task-c':
                    c_started.set()
                    if cancel_event.wait(timeout=5.0):
                        c_cancelled_during_flush.set()
                        release_flush.set()
                        return -15, True
                    return 0, False
                if task.name == 'task-d':
                    d_started.set()
                    return 0, False
                return 0, False

            tasks = [
                R.TaskSpec('task-a', ('noop',), weight=100, order=0),
                R.TaskSpec('task-b', ('noop',), weight=90, order=1),
                R.TaskSpec('task-c', ('noop',), weight=80, order=2),
                R.TaskSpec('task-d', ('noop',), weight=10, order=3),  # queued behind 3 slots
            ]
            rc = R.run_tasks(tasks, 3, stream=BlockingStream(), runner_fn=worker_fn)
            self.assertTrue(a_in_flush.is_set())
            self.assertTrue(c_cancelled_during_flush.is_set(), 'sibling C was NOT cancelled while A flush was blocked')
            self.assertFalse(d_started.is_set(), 'pending task D must NOT be dispatched after B failed during A flush')
            self.assertEqual(rc, 19)

        # (b) Failing stdout stream + task exiting 19 must still return 19 (never masked by OSError).
        with self.subTest(case='flush-error-preserves-exit-19'):
            class FailingStream:
                def write(self, _text):
                    raise OSError('broken pipe during flush')

                def flush(self):
                    pass

            def failing_task_runner(task, cancel_event, poll_signal, grace, output_file, **kwargs):
                return 19, False

            rc = R.run_tasks(
                [R.TaskSpec('fail-19', ('noop',), order=0)],
                1,
                stream=FailingStream(),
                runner_fn=failing_task_runner,
            )
            self.assertEqual(rc, 19)

    def test_sigterm_to_coordinator_cancels_workers_and_exits_128_plus_sigterm(self):
        if os.name != 'posix':
            return
        with tempfile.TemporaryDirectory(prefix='parallel-sigterm-') as tmp:
            pid_file = Path(tmp) / 'pids.json'
            slow_script = make_term_ignoring_grandchild_script(close_stdio=False, leader_exit_code=None)
            proc = subprocess.Popen(
                [
                    sys.executable, '-B', str(HERE / 'run_parallel_steps.py'),
                    '--jobs', '2', '--cancel-grace', '0.1',
                    '--task', 'slow', '--', sys.executable, '-B', '-c', slow_script, str(pid_file), '--end-task',
                ],
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                start_new_session=True,
            )
            try:
                deadline = time.monotonic() + 5.0
                while not pid_file.is_file() and time.monotonic() < deadline:
                    time.sleep(0.01)
                self.assertTrue(pid_file.is_file(), 'grandchild did not become ready')
                os.kill(proc.pid, signal.SIGTERM)
                _, err = proc.communicate(timeout=5.0)
                self.assertEqual(proc.returncode, 128 + signal.SIGTERM, err.decode(errors='replace'))
                wait_pids_gone(self, json.loads(pid_file.read_text()))
            finally:
                if proc.poll() is None:
                    try:
                        os.killpg(proc.pid, signal.SIGKILL)
                    except ProcessLookupError:
                        proc.kill()
                    proc.wait(timeout=2)
                for s in (proc.stdout, proc.stderr):
                    if s is not None:
                        s.close()

    def test_thread_start_failure_and_flush_failure_still_cancel_and_join_running_workers(self):
        # 1. Second thread start failure cancels & joins first thread.
        first_started = threading.Event()
        first_cleaned = threading.Event()

        def worker_fn(task, cancel_event, poll_signal, grace, output_file, **kwargs):
            if task.name == 'first':
                first_started.set()
                cancel_event.wait(timeout=5.0)
                first_cleaned.set()
                return 0, True
            return 0, False

        orig_start = threading.Thread.start
        starts = [0]

        def flaky_start(self_thread):
            starts[0] += 1
            if starts[0] == 2:
                first_started.wait(timeout=5.0)
                raise RuntimeError('injected thread start failure')
            return orig_start(self_thread)

        tasks = [
            R.TaskSpec('first', ('noop',), weight=10, order=0),
            R.TaskSpec('second', ('noop',), weight=5, order=1),
        ]
        with patch.object(threading.Thread, 'start', flaky_start):
            with self.assertRaisesRegex(RuntimeError, 'injected thread start failure'):
                R.run_tasks(tasks, 2, stream=io.StringIO(), runner_fn=worker_fn)
        self.assertTrue(first_cleaned.is_set(), 'first worker was not cancelled and joined on 2nd thread start failure')

        # 2. Output flush error on passing tasks still cancels & joins remaining sibling thread and raises.
        slow_started = threading.Event()
        slow_joined = threading.Event()

        def flush_worker_fn(task, cancel_event, poll_signal, grace, output_file, **kwargs):
            if task.name == 'slow':
                slow_started.set()
                cancel_event.wait(timeout=5.0)
                slow_joined.set()
                return 0, True
            slow_started.wait(timeout=5.0)
            return 0, False

        class BrokenStream:
            def write(self, _text):
                raise OSError('injected stdout flush error')

            def flush(self):
                pass

        flush_tasks = [
            R.TaskSpec('slow', ('noop',), weight=10, order=0),
            R.TaskSpec('fast', ('noop',), weight=5, order=1),
        ]
        with self.assertRaisesRegex(OSError, 'injected stdout flush error'):
            R.run_tasks(flush_tasks, 2, stream=BrokenStream(), runner_fn=flush_worker_fn)
        self.assertTrue(slow_joined.is_set(), 'slow worker was not cancelled and joined after flush failure')

    def test_kqueue_observer_branch_without_waitid(self):
        if os.name != 'posix':
            return
        if hasattr(R.select_mod, 'kqueue'):
            if hasattr(R.os, 'waitid'):
                with patch.object(R, 'os', types.SimpleNamespace(**{k: getattr(os, k) for k in dir(os) if k != 'waitid'})):
                    rc = R.run_tasks(
                        [R.TaskSpec('kq-real', (sys.executable, '-B', '-c', 'raise SystemExit(0)'), order=0)],
                        1,
                        stream=io.StringIO(),
                    )
                    self.assertEqual(rc, 0)
            else:
                rc = R.run_tasks(
                    [R.TaskSpec('kq-real', (sys.executable, '-B', '-c', 'raise SystemExit(0)'), order=0)],
                    1,
                    stream=io.StringIO(),
                )
                self.assertEqual(rc, 0)
        else:
            calls: list[str] = []

            class FakeKqueue:
                def control(self, changelist, max_events, timeout):
                    if changelist is not None:
                        calls.append('register')
                        return []
                    calls.append('poll')
                    return [object()]

                def close(self):
                    calls.append('close')

            fake_select = types.SimpleNamespace(
                kqueue=FakeKqueue,
                kevent=lambda pid, **kw: (pid, kw),
                KQ_FILTER_PROC=1,
                KQ_EV_ADD=2,
                KQ_NOTE_EXIT=4,
            )
            fake_os = types.SimpleNamespace(**{k: getattr(os, k) for k in dir(os) if k != 'waitid'})
            with patch.object(R, 'os', fake_os), patch.object(R, 'select_mod', fake_select):
                obs = R._LeaderObserver(12345)
                self.assertEqual(obs.poll(), 'exited')
                obs.close()
            self.assertEqual(calls, ['register', 'poll', 'close'])


class NcgCObjectIsolationTests(unittest.TestCase):
    def test_five_ncg_m1_m2_scripts_capture_complete_ghc_argv_with_isolated_c_objects(self):
        """P2-2: Execute each of the 5 NCG M1/M2 scripts up through GHC compilation and audit full GHC argv."""
        class _StopAfterMake(Exception):
            pass

        def load_script(rel_path: str):
            path = ROOT / rel_path
            spec = importlib.util.spec_from_file_location('ncg_probe_' + path.parent.name.replace('-', '_'), path)
            if spec is None or spec.loader is None:
                raise RuntimeError(f'failed to load {rel_path}')
            mod = importlib.util.module_from_spec(spec)
            spec.loader.exec_module(mod)
            return mod

        expected_sources = {
            str(ROOT / 'host/ghc/cbits/host.c'),
            str(ROOT / 'runtime/mlf_process_supervisor.c'),
        }

        def invoke_script(rel_path: str, mod, work: Path, fake_ghc: str, fake_emlf: Path):
            if rel_path == 'tests/ncg-x86_64-encode/run.py':
                mod.run(fake_ghc, 'fake-objdump', work)
            elif rel_path == 'tests/ncg-machine/run.py':
                mod.run(types.SimpleNamespace(ghc=fake_ghc, emlf=fake_emlf, include=[]), work)
            elif rel_path == 'tests/ncg-runtime/run.py':
                mod.run(types.SimpleNamespace(ghc=fake_ghc, emlf=fake_emlf, include=[]), work)
            elif rel_path == 'tests/ncg-curry/run.py':
                mod.run(work, fake_emlf, fake_ghc)
            elif rel_path == 'tests/ncg-entry/run.py':
                mod.run(fake_emlf, fake_ghc, work)
            else:
                raise AssertionError(f'unexpected script: {rel_path}')

        scripts = (
            'tests/ncg-x86_64-encode/run.py',
            'tests/ncg-machine/run.py',
            'tests/ncg-runtime/run.py',
            'tests/ncg-curry/run.py',
            'tests/ncg-entry/run.py',
        )
        audited: list[str] = []
        debug_guarded: list[str] = []
        for rel_path in scripts:
            with self.subTest(script=rel_path), tempfile.TemporaryDirectory(prefix='ncg-argv-') as tmp:
                work = Path(tmp).resolve()
                fake_emlf = work / 'fake-emlf'
                fake_emlf.write_text('#!/bin/sh\nexit 0\n')
                fake_ghc = '/fake/ghc'
                ghc_calls: list[list[str]] = []

                def spy_run(cmd, *a, **kw):
                    argv = [str(x) for x in cmd]
                    if argv and argv[0] == 'fake-objdump':
                        return subprocess.CompletedProcess(argv, 0, 'llvm-objdump 19.0\n', '')
                    if argv and argv[0] == fake_ghc:
                        ghc_calls.append(argv)
                        if '-c' not in argv:
                            raise _StopAfterMake()
                        return subprocess.CompletedProcess(argv, 0, '', '')
                    raise AssertionError(f'unexpected non-GHC command before make: {argv}')

                mod = load_script(rel_path)
                # P2-1: Explicitly distinguish normal mode (all 5/5 reach GHC compile) vs -O
                # mode (ncg-x86_64-encode hits its __debug__ assertion guard; remaining 4/5 reach GHC).
                with patch.object(mod.subprocess, 'run', side_effect=spy_run):
                    try:
                        invoke_script(rel_path, mod, work, fake_ghc, fake_emlf)
                    except _StopAfterMake:
                        pass
                    except SystemExit as exc:
                        self.assertEqual(rel_path, 'tests/ncg-x86_64-encode/run.py')
                        self.assertFalse(__debug__, f'{rel_path} exited unexpectedly under __debug__=True: {exc}')
                        self.assertIn('assertions enabled', str(exc))
                        self.assertEqual(ghc_calls, [])
                        debug_guarded.append(rel_path)
                        continue

                audited.append(rel_path)
                self.assertEqual(len(ghc_calls), 3, f'{rel_path}: expected 2 ghc -c + 1 ghc link/make, got {ghc_calls}')
                c_calls = ghc_calls[:2]
                make_call = ghc_calls[2]
                compiled_srcs = set()
                compiled_objs: list[Path] = []
                build_dir = work / 'build'
                for c_argv in c_calls:
                    self.assertIn('-c', c_argv)
                    self.assertIn('-I' + str(ROOT / 'runtime'), c_argv)
                    o_idx = c_argv.index('-o')
                    out_obj = Path(c_argv[o_idx + 1]).resolve()
                    self.assertEqual(out_obj.parent, build_dir, f'{rel_path}: object escaped build dir: {out_obj}')
                    self.assertTrue(out_obj.name in ('host.o', 'mlf_process_supervisor.o'), out_obj)
                    compiled_objs.append(out_obj)
                    c_inputs = [tok for tok in c_argv if tok.endswith('.c')]
                    self.assertEqual(len(c_inputs), 1, c_argv)
                    compiled_srcs.add(c_inputs[0])
                self.assertEqual(compiled_srcs, expected_sources)
                self.assertEqual({p.name for p in compiled_objs}, {'host.o', 'mlf_process_supervisor.o'})
                # Final GHC make/link command must pass ZERO .c files and BOTH isolated .o files.
                self.assertFalse(any(tok.endswith('.c') for tok in make_call),
                                 f'{rel_path}: raw .c file still passed to ghc make/link: {make_call}')
                for obj in compiled_objs:
                    self.assertIn(str(obj), make_call)

        if __debug__:
            self.assertEqual(audited, list(scripts))
            self.assertEqual(debug_guarded, [])
        else:
            self.assertEqual(debug_guarded, ['tests/ncg-x86_64-encode/run.py'])
            self.assertEqual(audited, list(scripts[1:]))


class ResourceWatchdogLifecycleTests(unittest.TestCase):
    def test_stop_child_exiting_on_sigterm_never_signals_after_wait_and_waits_once(self):
        """P1-1: Child exiting cleanly on SIGTERM within 0.5s triggers zero SIGKILL and zero post-wait signals."""
        if sys.platform != 'linux':
            return
        import resource_watchdog as RW

        with tempfile.TemporaryDirectory(prefix='wd-term-order-') as tmp:
            root = Path(tmp)
            out = root / 'wd-sigterm'
            ready = root / 'child.ready'
            child_script = (
                'import pathlib, signal, sys, time\n'
                'exiting = [False]\n'
                'def _on_term(_s, _f): exiting[0] = True\n'
                'signal.signal(signal.SIGTERM, _on_term)\n'
                'pathlib.Path(sys.argv[1]).write_text("ready")\n'
                'while not exiting[0]: time.sleep(0.01)\n'
                'raise SystemExit(0)\n'
            )
            events: list[str] = []
            orig_killpg = os.killpg
            orig_kill = os.kill
            orig_wait = subprocess.Popen.wait

            def spy_killpg(pgid, sig):
                events.append(f'killpg:{int(sig)}')
                return orig_killpg(pgid, sig)

            def spy_kill(pid, sig):
                events.append(f'kill:{int(sig)}')
                return orig_kill(pid, sig)

            def spy_wait(proc_self, *a, **kw):
                events.append('wait')
                return orig_wait(proc_self, *a, **kw)

            def trigger_term():
                deadline = time.monotonic() + 5.0
                while not ready.is_file() and time.monotonic() < deadline:
                    time.sleep(0.01)
                if ready.is_file():
                    orig_kill(os.getpid(), signal.SIGTERM)

            sender = threading.Thread(target=trigger_term, daemon=True)
            argv = [
                'resource_watchdog.py', '--seconds', '15', '--address-space-mib', '256',
                '--rss-mib', '128', '--disk-free-mib', '1', str(out),
                sys.executable, '-B', '-c', child_script, str(ready),
            ]
            sender.start()
            try:
                with patch.object(sys, 'argv', argv), \
                     patch.object(sys, 'stdout', io.StringIO()), \
                     patch.object(os, 'killpg', side_effect=spy_killpg), \
                     patch.object(os, 'kill', side_effect=spy_kill), \
                     patch.object(subprocess.Popen, 'wait', autospec=True, side_effect=spy_wait):
                    rc = RW.main()
            finally:
                sender.join(timeout=2.0)

            self.assertNotEqual(rc, 0)
            self.assertEqual(events.count('wait'), 1, events)
            wait_idx = events.index('wait')
            self.assertIn(f'killpg:{int(signal.SIGTERM)}', events[:wait_idx], events)
            self.assertNotIn(f'killpg:{int(signal.SIGKILL)}', events, events)
            self.assertNotIn(f'kill:{int(signal.SIGKILL)}', events, events)
            self.assertEqual(events[wait_idx + 1:], [], f'signals emitted after wait(): {events}')

    def test_final_sample_error_after_normal_exit_never_signals_reaped_pgid(self):
        """P1-1 & P2-2: Normal child exit followed by deterministically gated final-sample failure emits zero signals."""
        if sys.platform != 'linux':
            return
        import resource_watchdog as RW

        with tempfile.TemporaryDirectory(prefix='wd-final-order-') as tmp:
            out = Path(tmp) / 'wd-final-fail'
            events: list[str] = []
            saw_exited = [False]
            orig_observe = RW.observe_leader
            orig_output_bytes = RW.output_bytes
            orig_killpg = os.killpg
            orig_kill = os.kill
            orig_wait = subprocess.Popen.wait

            def spy_observe(pid):
                st = orig_observe(pid)
                if st == 'exited':
                    saw_exited[0] = True
                return st

            def gated_output_bytes(root_path):
                # Guarantee the normal poll loop never triggers output growth limit;
                # trigger oversize ONLY after observe_leader has confirmed 'exited'.
                if saw_exited[0]:
                    return 2 * 1024 * 1024
                return orig_output_bytes(root_path)

            def spy_killpg(pgid, sig):
                events.append(f'killpg:{int(sig)}')
                return orig_killpg(pgid, sig)

            def spy_kill(pid, sig):
                events.append(f'kill:{int(sig)}')
                return orig_kill(pid, sig)

            def spy_wait(proc_self, *a, **kw):
                events.append('wait')
                return orig_wait(proc_self, *a, **kw)

            argv = [
                'resource_watchdog.py', '--seconds', '15', '--address-space-mib', '256',
                '--rss-mib', '128', '--disk-free-mib', '1', '--max-output-mib', '1', str(out),
                sys.executable, '-B', '-c', 'raise SystemExit(0)',
            ]
            with patch.object(sys, 'argv', argv), \
                 patch.object(sys, 'stdout', io.StringIO()), \
                 patch.object(RW, 'observe_leader', side_effect=spy_observe), \
                 patch.object(RW, 'output_bytes', side_effect=gated_output_bytes), \
                 patch.object(os, 'killpg', side_effect=spy_killpg), \
                 patch.object(os, 'kill', side_effect=spy_kill), \
                 patch.object(subprocess.Popen, 'wait', autospec=True, side_effect=spy_wait):
                rc = RW.main()

            self.assertNotEqual(rc, 0)
            self.assertTrue(saw_exited[0], 'test did not reach post-exit final sample')
            receipt = json.loads((out / 'bounded-receipt.json').read_text())
            self.assertFalse(receipt['complete'])
            self.assertEqual(receipt['reason'], 'RuntimeError: output growth limit')
            self.assertEqual(events, ['wait'], f'expected single wait with zero TERM/CONT/KILL signals, got {events}')

    def test_watchdog_sigterm_during_popen_return_reaps_writer_and_fails_receipt(self):
        """P1-1: SIGTERM delivered after child forks/starts writing but before Popen returns must still reap cleanly."""
        if sys.platform != 'linux':
            return
        import resource_watchdog as RW

        writer_script = make_persistent_term_ignoring_writer_script()
        with tempfile.TemporaryDirectory(prefix='wd-popen-term-') as tmp:
            root = Path(tmp)
            out = root / 'wd-popen'
            ready = root / 'writer.ready'
            target = root / 'writer.log'
            events: list[str] = []
            orig_popen = subprocess.Popen
            orig_killpg = os.killpg
            orig_kill = os.kill
            orig_wait = subprocess.Popen.wait
            before_term = signal.getsignal(signal.SIGTERM)
            before_int = signal.getsignal(signal.SIGINT)

            def popen_with_sigterm(*a, **kw):
                proc = orig_popen(*a, **kw)
                try:
                    deadline = time.monotonic() + 5.0
                    while time.monotonic() < deadline:
                        if ready.is_file() and target.is_file() and target.stat().st_size > 0:
                            break
                        time.sleep(0.01)
                    self.assertTrue(
                        ready.is_file() and target.is_file() and target.stat().st_size > 0,
                        'writer did not start writing non-empty bytes before Popen returned',
                    )
                    # Deliver SIGTERM to watchdog BEFORE Popen returns the handle.
                    orig_kill(os.getpid(), signal.SIGTERM)
                except BaseException:
                    try:
                        orig_killpg(proc.pid, signal.SIGKILL)
                    except ProcessLookupError:
                        pass
                    try:
                        orig_wait(proc, timeout=5.0)
                    except (ChildProcessError, subprocess.TimeoutExpired):
                        pass
                    raise
                return proc

            def spy_killpg(pgid, sig):
                events.append(f'killpg:{int(sig)}')
                return orig_killpg(pgid, sig)

            def spy_kill(pid, sig):
                events.append(f'kill:{int(sig)}')
                return orig_kill(pid, sig)

            def spy_wait(proc_self, *a, **kw):
                events.append('wait')
                return orig_wait(proc_self, *a, **kw)

            argv = [
                'resource_watchdog.py', '--seconds', '15', '--address-space-mib', '512',
                '--rss-mib', '256', '--disk-free-mib', '1', str(out),
                sys.executable, '-B', '-c', writer_script, str(ready), str(target),
            ]
            # Patch orig_popen.wait BEFORE replacing subprocess.Popen so autospec binds to real Popen.
            with patch.object(sys, 'argv', argv), \
                 patch.object(sys, 'stdout', io.StringIO()), \
                 patch.object(orig_popen, 'wait', autospec=True, side_effect=spy_wait), \
                 patch.object(subprocess, 'Popen', side_effect=popen_with_sigterm), \
                 patch.object(os, 'killpg', side_effect=spy_killpg), \
                 patch.object(os, 'kill', side_effect=spy_kill):
                rc = RW.main()

            self.assertEqual(signal.getsignal(signal.SIGTERM), before_term)
            self.assertEqual(signal.getsignal(signal.SIGINT), before_int)
            self.assertNotEqual(rc, 0)
            receipt = json.loads((out / 'bounded-receipt.json').read_text())
            self.assertFalse(receipt['complete'])
            self.assertIn('interrupted by signal', receipt['reason'] or '')
            self.assertEqual(events.count('wait'), 1, events)
            wait_idx = events.index('wait')
            self.assertIn(f'killpg:{int(signal.SIGKILL)}', events[:wait_idx], events)
            self.assertEqual(events[wait_idx + 1:], [], f'signals emitted after wait(): {events}')
            info = json.loads(ready.read_text())
            with self.assertRaises(ProcessLookupError, msg=f'writer pid {info["pid"]} leaked after Popen-window SIGTERM'):
                os.kill(info['pid'], 0)
            size_after = target.stat().st_size
            self.assertGreater(size_after, 0)
            time.sleep(0.15)
            self.assertEqual(target.stat().st_size, size_after, 'orphan writer kept writing after Popen-window SIGTERM')

            # Also verify outer try/finally restores signal handlers even if stdout print fails in finally.
            out_err = root / 'wd-print-err'
            class BrokenOut:
                def write(self, _s):
                    raise OSError('injected stdout print failure')
                def flush(self):
                    pass

            argv_err = [
                'resource_watchdog.py', '--seconds', '15', '--address-space-mib', '256',
                '--rss-mib', '128', '--disk-free-mib', '1', str(out_err),
                sys.executable, '-B', '-c', 'raise SystemExit(0)',
            ]
            with patch.object(sys, 'argv', argv_err), patch.object(sys, 'stdout', BrokenOut()):
                with self.assertRaisesRegex(OSError, 'injected stdout print failure'):
                    RW.main()
            self.assertEqual(signal.getsignal(signal.SIGTERM), before_term)
            self.assertEqual(signal.getsignal(signal.SIGINT), before_int)

    def test_persistent_probe_oserror_in_watchdog_still_kills_and_reaps_real_writer(self):
        """P1-2: Persistent non-ECHILD os.waitid OSError in watchdog still waits grace, SIGKILLs & reaps once."""
        if sys.platform != 'linux':
            return
        import resource_watchdog as RW

        writer_script = make_persistent_term_ignoring_writer_script()
        with tempfile.TemporaryDirectory(prefix='wd-persist-probe-') as tmp:
            root = Path(tmp)
            out = root / 'wd-probe-err'
            ready = root / 'writer.ready'
            target = root / 'writer.log'
            events: list[str] = []
            fault_active = [False]
            fault_t0 = [0.0]
            orig_waitid = os.waitid
            orig_killpg = os.killpg
            orig_kill = os.kill
            orig_wait = subprocess.Popen.wait

            def broken_waitid(idtype, pid, options):
                if fault_active[0] or (ready.is_file() and target.is_file()):
                    if not fault_active[0]:
                        fault_active[0] = True
                        fault_t0[0] = time.monotonic()
                    raise OSError(errno.EMFILE, 'injected persistent watchdog waitid EMFILE')
                return orig_waitid(idtype, pid, options)

            def spy_killpg(pgid, sig):
                events.append(f'killpg:{int(sig)}')
                return orig_killpg(pgid, sig)

            def spy_kill(pid, sig):
                events.append(f'kill:{int(sig)}')
                return orig_kill(pid, sig)

            def spy_wait(proc_self, *a, **kw):
                events.append('wait')
                return orig_wait(proc_self, *a, **kw)

            argv = [
                'resource_watchdog.py', '--seconds', '15', '--address-space-mib', '512',
                '--rss-mib', '256', '--disk-free-mib', '1', str(out),
                sys.executable, '-B', '-c', writer_script, str(ready), str(target),
            ]
            with patch.object(sys, 'argv', argv), \
                 patch.object(sys, 'stdout', io.StringIO()), \
                 patch.object(os, 'waitid', side_effect=broken_waitid), \
                 patch.object(os, 'killpg', side_effect=spy_killpg), \
                 patch.object(os, 'kill', side_effect=spy_kill), \
                 patch.object(subprocess.Popen, 'wait', autospec=True, side_effect=spy_wait):
                rc = RW.main()

            elapsed_after_fault = time.monotonic() - fault_t0[0]
            self.assertNotEqual(rc, 0)
            self.assertTrue(fault_active[0], 'persistent waitid fault never triggered')
            self.assertGreaterEqual(elapsed_after_fault, 0.45, 'watchdog skipped bounded 0.5s grace on probe error')
            receipt = json.loads((out / 'bounded-receipt.json').read_text())
            self.assertFalse(receipt['complete'])
            self.assertIn('EMFILE', receipt['reason'] or '')
            self.assertEqual(events.count('wait'), 1, events)
            wait_idx = events.index('wait')
            self.assertIn(f'killpg:{int(signal.SIGTERM)}', events[:wait_idx], events)
            self.assertIn(f'killpg:{int(signal.SIGKILL)}', events[:wait_idx], events)
            self.assertEqual(events[wait_idx + 1:], [], f'signals emitted after wait(): {events}')
            info = json.loads(ready.read_text())
            with self.assertRaises(ProcessLookupError, msg=f'writer pid {info["pid"]} survived watchdog probe OSError'):
                os.kill(info['pid'], 0)
            size_after = target.stat().st_size
            self.assertGreater(size_after, 0)
            time.sleep(0.15)
            self.assertEqual(target.stat().st_size, size_after, 'orphan writer kept writing after watchdog probe OSError')

    def test_echild_ownership_loss_in_watchdog_emits_zero_signals(self):
        """P1-1: ECHILD ownership loss in resource_watchdog must fail closed with zero PGID signals."""
        if sys.platform != 'linux':
            return
        import resource_watchdog as RW

        with tempfile.TemporaryDirectory(prefix='wd-echild-') as tmp:
            out = Path(tmp) / 'wd-echild'
            events: list[str] = []

            class FakeProc:
                pid = 555555
                returncode = None
                def wait(self):
                    events.append('wait')
                    return 0

            argv = [
                'resource_watchdog.py', '--seconds', '15', '--address-space-mib', '256',
                '--rss-mib', '128', '--disk-free-mib', '1', str(out),
                sys.executable, '-B', '-c', 'pass',
            ]
            with patch.object(sys, 'argv', argv), \
                 patch.object(sys, 'stdout', io.StringIO()), \
                 patch.object(subprocess, 'Popen', return_value=FakeProc()), \
                 patch.object(RW, 'observe_leader', return_value='lost'), \
                 patch.object(os, 'killpg', side_effect=lambda pg, s: events.append(f'killpg:{int(s)}')), \
                 patch.object(os, 'kill', side_effect=lambda pid, s: events.append(f'kill:{int(s)}')):
                rc = RW.main()

            self.assertNotEqual(rc, 0)
            self.assertEqual(events, [], f'watchdog signaled or waited after ECHILD: {events}')

    def test_sticky_inner_loop_echild_never_reprobes_or_signals_on_subsequent_emfile(self):
        """R5 P1-1: Outer 'running' -> inner 'lost' must be sticky: exactly 2 probes, zero signals/wait even if probe #3 would raise EMFILE."""
        if sys.platform != 'linux':
            return
        import resource_watchdog as RW

        with tempfile.TemporaryDirectory(prefix='wd-sticky-lost-') as tmp:
            out = Path(tmp) / 'wd-sticky-lost'
            events: list[str] = []
            observe_calls = [0]

            class FakeProc:
                pid = 555556
                returncode = None
                def wait(self):
                    events.append('wait')
                    return 0

            def seq_observe(_pid):
                observe_calls[0] += 1
                if observe_calls[0] == 1:
                    return 'running'
                if observe_calls[0] == 2:
                    return 'lost'
                raise OSError(errno.EMFILE, 'probe must never be called after sticky ECHILD')

            argv = [
                'resource_watchdog.py', '--seconds', '15', '--address-space-mib', '256',
                '--rss-mib', '128', '--disk-free-mib', '1', str(out),
                sys.executable, '-B', '-c', 'pass',
            ]
            with patch.object(sys, 'argv', argv), \
                 patch.object(sys, 'stdout', io.StringIO()), \
                 patch.object(subprocess, 'Popen', return_value=FakeProc()), \
                 patch.object(RW, 'observe_leader', side_effect=seq_observe), \
                 patch.object(os, 'killpg', side_effect=lambda pg, s: events.append(f'killpg:{int(s)}')), \
                 patch.object(os, 'kill', side_effect=lambda pid, s: events.append(f'kill:{int(s)}')):
                rc = RW.main()

            self.assertNotEqual(rc, 0)
            self.assertEqual(observe_calls[0], 2, f'expected exactly 2 observe calls (outer running + inner lost), got {observe_calls[0]}')
            self.assertEqual(events, [], f'watchdog signaled or waited after sticky inner-loop ECHILD: {events}')
            receipt = json.loads((out / 'bounded-receipt.json').read_text())
            self.assertFalse(receipt['complete'])
            self.assertIn('ECHILD', receipt['reason'] or '')

    def test_final_receipt_commit_window_sigterm_and_sigmask_restoration(self):
        """R5 P1-2: Guard os.replace commit window with exact SIG_SETMASK restore & post-replace SIGTERM revocation."""
        if sys.platform != 'linux':
            return
        import resource_watchdog as RW

        orig_write_text = Path.write_text
        orig_replace = os.replace
        orig_killpg = os.killpg
        orig_kill = os.kill
        orig_wait = subprocess.Popen.wait

        # (1) SIGTERM arrives AFTER writing complete=True .tmp, BEFORE os.replace.
        with self.subTest(case='sigterm-after-tmp-before-replace'), tempfile.TemporaryDirectory(prefix='wd-pre-rep-') as tmp:
            out = Path(tmp) / 'wd-pre-rep'
            events: list[str] = []
            injected = [False]
            replaced_complete_true = [False]
            stdout_buf = io.StringIO()
            before_term = signal.getsignal(signal.SIGTERM)
            before_int = signal.getsignal(signal.SIGINT)
            before_mask = signal.pthread_sigmask(signal.SIG_BLOCK, set())

            def spy_write_text(path_self, data, *a, **kw):
                res = orig_write_text(path_self, data, *a, **kw)
                if path_self.name == 'bounded-receipt.json.tmp' and not injected[0]:
                    if json.loads(data).get('complete') is True:
                        injected[0] = True
                        orig_kill(os.getpid(), signal.SIGTERM)
                return res

            def spy_replace(src, dst):
                if Path(src).name == 'bounded-receipt.json.tmp':
                    if json.loads(Path(src).read_text()).get('complete') is True:
                        replaced_complete_true[0] = True
                return orig_replace(src, dst)

            def spy_wait(proc_self, *a, **kw):
                events.append('wait')
                return orig_wait(proc_self, *a, **kw)

            argv = [
                'resource_watchdog.py', '--seconds', '15', '--address-space-mib', '256',
                '--rss-mib', '128', '--disk-free-mib', '1', str(out),
                sys.executable, '-B', '-c', 'raise SystemExit(0)',
            ]
            with patch.object(sys, 'argv', argv), \
                 patch.object(sys, 'stdout', stdout_buf), \
                 patch.object(Path, 'write_text', spy_write_text), \
                 patch.object(os, 'replace', side_effect=spy_replace), \
                 patch.object(os, 'killpg', side_effect=lambda pg, s: events.append(f'killpg:{int(s)}')), \
                 patch.object(os, 'kill', side_effect=lambda pid, s: events.append(f'kill:{int(s)}')), \
                 patch.object(subprocess.Popen, 'wait', autospec=True, side_effect=spy_wait):
                rc = RW.main()

            self.assertTrue(injected[0], 'SIGTERM injection after .tmp write did not fire')
            self.assertFalse(replaced_complete_true[0], 'os.replace published complete=True despite pre-replace SIGTERM')
            self.assertNotEqual(rc, 0)
            self.assertEqual(events, ['wait'], f'expected single wait with zero signals, got {events}')
            self.assertFalse((out / 'bounded-receipt.json.tmp').exists(), 'stale .tmp left on disk')
            disk_receipt = json.loads((out / 'bounded-receipt.json').read_text())
            stdout_receipt = json.loads(stdout_buf.getvalue().strip())
            self.assertFalse(disk_receipt['complete'])
            self.assertFalse(stdout_receipt['complete'])
            self.assertIn('interrupted by signal', disk_receipt['reason'] or '')
            self.assertEqual(stdout_receipt['reason'], disk_receipt['reason'])
            self.assertEqual(signal.getsignal(signal.SIGTERM), before_term)
            self.assertEqual(signal.getsignal(signal.SIGINT), before_int)
            self.assertEqual(signal.pthread_sigmask(signal.SIG_BLOCK, set()), before_mask)

        # (2) SIGTERM arrives DURING os.replace (while SIGTERM/SIGINT are blocked) -> revoked after unblock!
        with self.subTest(case='sigterm-during-os-replace'), tempfile.TemporaryDirectory(prefix='wd-in-rep-') as tmp:
            out = Path(tmp) / 'wd-in-rep'
            events: list[str] = []
            injected = [False]
            blocked_in_replace = [False]
            stdout_buf = io.StringIO()
            before_term = signal.getsignal(signal.SIGTERM)
            before_int = signal.getsignal(signal.SIGINT)
            before_mask = signal.pthread_sigmask(signal.SIG_BLOCK, set())

            def spy_replace(src, dst):
                is_success_tmp = (
                    Path(src).name == 'bounded-receipt.json.tmp'
                    and json.loads(Path(src).read_text()).get('complete') is True
                )
                if is_success_tmp and not injected[0]:
                    cur_mask = signal.pthread_sigmask(signal.SIG_BLOCK, set())
                    blocked_in_replace[0] = {signal.SIGTERM, signal.SIGINT}.issubset(cur_mask)
                    res = orig_replace(src, dst)
                    injected[0] = True
                    orig_kill(os.getpid(), signal.SIGTERM)
                    return res
                return orig_replace(src, dst)

            def spy_wait(proc_self, *a, **kw):
                events.append('wait')
                return orig_wait(proc_self, *a, **kw)

            argv = [
                'resource_watchdog.py', '--seconds', '15', '--address-space-mib', '256',
                '--rss-mib', '128', '--disk-free-mib', '1', str(out),
                sys.executable, '-B', '-c', 'raise SystemExit(0)',
            ]
            with patch.object(sys, 'argv', argv), \
                 patch.object(sys, 'stdout', stdout_buf), \
                 patch.object(os, 'replace', side_effect=spy_replace), \
                 patch.object(os, 'killpg', side_effect=lambda pg, s: events.append(f'killpg:{int(s)}')), \
                 patch.object(os, 'kill', side_effect=lambda pid, s: events.append(f'kill:{int(s)}')), \
                 patch.object(subprocess.Popen, 'wait', autospec=True, side_effect=spy_wait):
                rc = RW.main()

            self.assertTrue(injected[0], 'SIGTERM injection inside os.replace did not fire')
            self.assertTrue(blocked_in_replace[0], 'SIGTERM/SIGINT were not blocked during os.replace commit window')
            self.assertNotEqual(rc, 0)
            self.assertEqual(events, ['wait'], f'expected single wait with zero signals on revocation, got {events}')
            disk_receipt = json.loads((out / 'bounded-receipt.json').read_text())
            stdout_receipt = json.loads(stdout_buf.getvalue().strip())
            self.assertFalse(disk_receipt['complete'])
            self.assertFalse(stdout_receipt['complete'])
            self.assertIn('interrupted by signal', disk_receipt['reason'] or '')
            self.assertEqual(stdout_receipt['reason'], disk_receipt['reason'])
            self.assertEqual(signal.getsignal(signal.SIGTERM), before_term)
            self.assertEqual(signal.getsignal(signal.SIGINT), before_int)
            self.assertEqual(signal.pthread_sigmask(signal.SIG_BLOCK, set()), before_mask)

        # (3) No-signal success path with pre-blocked SIGINT must preserve exact entry mask via SIG_SETMASK.
        with self.subTest(case='normal-success-preserves-preblocked-sigint'), tempfile.TemporaryDirectory(prefix='wd-mask-ok-') as tmp:
            out = Path(tmp) / 'wd-mask-ok'
            events: list[str] = []
            stdout_buf = io.StringIO()
            before_term = signal.getsignal(signal.SIGTERM)
            before_int = signal.getsignal(signal.SIGINT)
            orig_caller_mask = signal.pthread_sigmask(signal.SIG_BLOCK, {signal.SIGINT})
            try:
                entry_mask = signal.pthread_sigmask(signal.SIG_BLOCK, set())
                self.assertIn(signal.SIGINT, entry_mask)

                def spy_wait(proc_self, *a, **kw):
                    events.append('wait')
                    return orig_wait(proc_self, *a, **kw)

                argv = [
                    'resource_watchdog.py', '--seconds', '15', '--address-space-mib', '256',
                    '--rss-mib', '128', '--disk-free-mib', '1', str(out),
                    sys.executable, '-B', '-c', 'raise SystemExit(0)',
                ]
                with patch.object(sys, 'argv', argv), \
                     patch.object(sys, 'stdout', stdout_buf), \
                     patch.object(os, 'killpg', side_effect=lambda pg, s: events.append(f'killpg:{int(s)}')), \
                     patch.object(os, 'kill', side_effect=lambda pid, s: events.append(f'kill:{int(s)}')), \
                     patch.object(subprocess.Popen, 'wait', autospec=True, side_effect=spy_wait):
                    rc = RW.main()

                after_mask = signal.pthread_sigmask(signal.SIG_BLOCK, set())
                self.assertEqual(rc, 0)
                self.assertEqual(events, ['wait'], events)
                disk_receipt = json.loads((out / 'bounded-receipt.json').read_text())
                stdout_receipt = json.loads(stdout_buf.getvalue().strip())
                self.assertTrue(disk_receipt['complete'])
                self.assertTrue(stdout_receipt['complete'])
                self.assertEqual(disk_receipt['exit_code'], 0)
                self.assertEqual(stdout_receipt['exit_code'], 0)
                self.assertEqual(signal.getsignal(signal.SIGTERM), before_term)
                self.assertEqual(signal.getsignal(signal.SIGINT), before_int)
                self.assertEqual(after_mask, entry_mask, f'SIG_SETMASK failed to preserve pre-blocked SIGINT: {after_mask} != {entry_mask}')
            finally:
                signal.pthread_sigmask(signal.SIG_SETMASK, orig_caller_mask)


if __name__ == '__main__':
    unittest.main()
