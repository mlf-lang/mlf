#!/usr/bin/env python3
"""Unified dispatcher for all GHC-hosted and native Int64/Patricia controls."""

import argparse
import fcntl
import hashlib
import json
import os
from pathlib import Path
import secrets
import select as select_mod
import signal
import subprocess
import sys
import threading
import time

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
for entry in (HERE, ROOT / "tools/testing"):
    if str(entry) not in sys.path:
        sys.path.insert(0, str(entry))

import file_cases
from receipt_selection import identity, inventory_json, select
import run_controls
import run_design_controls
import run_fingerprint
import run_integrated
import run_native

PREFIX = "patricia-controls/"

# Classify the contract under test, independently of the compiler used to run it.
# Keep cross-component stages together, including their setup and type checks.
STAGE_PURPOSE = {
    "native": "library",
    "design": "integration",
    "p123": "integration",
    "graph": "integration",
    "validation": "integration",
    "builtin": "integration",
    "fingerprint": "integration",
    "files": "integration",
}


def purpose_of(stage, label):
    if stage == "focused":
        return run_controls.PURPOSES[label]
    return STAGE_PURPOSE[stage]


def sha256(path):
    digest = hashlib.sha256()
    with Path(path).open("rb") as stream:
        for chunk in iter(lambda: stream.read(65536), b""):
            digest.update(chunk)
    return digest.hexdigest()


def save_json(path, payload):
    temporary = path.with_suffix(path.suffix + ".tmp")
    try:
        temporary.write_text(json.dumps(payload, indent=2, sort_keys=True) + "\n", encoding="utf-8")
        temporary.replace(path)
    except BaseException:
        temporary.unlink(missing_ok=True)
        raise


def publish_complete_receipt(receipt_file, record, coordinator, elapsed_seconds):
    """Commit complete=True at a single atomic commit point that never contradicts signal exit."""
    final_record = dict(record, complete=True, elapsed_seconds=elapsed_seconds)
    payload_text = json.dumps(final_record, indent=2, sort_keys=True) + "\n"
    temporary = receipt_file.with_suffix(receipt_file.suffix + ".tmp")
    committed = False
    try:
        temporary.write_text(payload_text, encoding="utf-8")
        has_sigmask = hasattr(signal, "pthread_sigmask")
        sigs = {signal.SIGINT, signal.SIGTERM}
        old_mask = None
        if has_sigmask:
            old_mask = signal.pthread_sigmask(signal.SIG_BLOCK, sigs)
        try:
            if coordinator.is_cancelled():
                raise _StageCancelled("Patricia suite cancelled before publishing completion")
            temporary.replace(receipt_file)
            committed = True
            record["elapsed_seconds"] = elapsed_seconds
            record["complete"] = True
        finally:
            if has_sigmask and old_mask is not None:
                signal.pthread_sigmask(signal.SIG_SETMASK, old_mask)
    except BaseException:
        temporary.unlink(missing_ok=True)
        if committed:
            record["complete"] = False
            save_json(receipt_file, record)
        raise

    if coordinator.is_cancelled():
        record["complete"] = False
        save_json(receipt_file, record)
        raise _StageCancelled("Patricia suite cancelled during completion commit")


def integrated_labels(suite):
    labels = list(run_integrated.SUITES[suite])
    if suite == "graph":
        inventory = json.loads(run_integrated.GRAPH_EXPECTATIONS.read_text(encoding="utf-8"))
        labels.extend("private-" + row["name"] for row in inventory["negative_cases"])
    return labels


def stage_definitions(mode):
    return [
        ("focused", "patricia-focused/", "focused", list(run_controls.LABELS)),
        ("design", "patricia-design/", "design", list(run_design_controls.LABELS)),
        ("native", "patricia-native/", "native", list(run_native.case_labels(mode))),
        ("p123", "patricia-integrated/", "integrated/p123", integrated_labels("p123")),
        ("graph", "patricia-integrated/", "integrated/graph", integrated_labels("graph")),
        ("validation", "patricia-integrated/", "integrated/validation", integrated_labels("validation")),
        ("builtin", "patricia-integrated/", "integrated/builtin", integrated_labels("builtin")),
        ("fingerprint", "patricia-fingerprint/", "fingerprint", list(run_fingerprint.LABELS)),
        ("files", "patricia-file-controls/", "files", [row["name"] for row in file_cases.load_cases()]),
    ]


STAGE_PRIORITY = {
    "design": 190,
    "focused": 116,
    "builtin": 100,
    "files": 58,
    "validation": 51,
    "fingerprint": 40,
    "graph": 37,
    "native": 21,
    "p123": 15,
}
DEFAULT_CANCEL_GRACE_SECONDS = 0.80
LINUX_SUBREAPER_GRACE_SECONDS = 2.50
TAINT_FILENAME = ".patricia-suite.tainted"
SUITE_LOCK_DIR = ROOT / ".mlf-build"

_LINUX_SUBREAPER_CODE = """
import ctypes, os, signal, subprocess, sys, time
from pathlib import Path

token_path = Path(sys.argv[1])
attempt_id = sys.argv[2]
cmd = sys.argv[3:]

libc = ctypes.CDLL(None, use_errno=True)
if libc.prctl(36, 1, 0, 0, 0) != 0:
    raise SystemExit(125)

cancelled = [0]
def _on_sig(signum, _frame):
    if not cancelled[0]:
        cancelled[0] = signum

for _s in (signal.SIGTERM, signal.SIGINT):
    if signal.getsignal(_s) != signal.SIG_IGN:
        signal.signal(_s, _on_sig)

def _descendants(root_pid):
    children = {}
    for entry in os.listdir('/proc'):
        if not entry.isdigit():
            continue
        pid = int(entry)
        try:
            raw = Path(f'/proc/{pid}/stat').read_bytes()
        except (FileNotFoundError, ProcessLookupError):
            continue
        fields = raw.rsplit(b') ', 1)[1].split()
        ppid = int(fields[1])
        children.setdefault(ppid, []).append(pid)
    found = []
    stack = list(children.get(root_pid, ()))
    seen = set()
    while stack:
        p = stack.pop()
        if p in seen:
            continue
        seen.add(p)
        found.append(p)
        stack.extend(children.get(p, ()))
    return found

env = os.environ.copy()
env['MLF_BUILD_SCOPE'] = str(os.getpgrp())
proc = subprocess.Popen(cmd, env=env, stdin=subprocess.DEVNULL)
child_pid = proc.pid
child_alive = True
child_rc = None
leaked_on_exit = False
proc_error = False

try:
    while child_alive:
        if cancelled[0]:
            break
        try:
            wpid, status = os.waitpid(child_pid, os.WNOHANG)
        except ChildProcessError:
            child_alive = False
            child_rc = 125
            break
        if wpid == child_pid:
            child_alive = False
            child_rc = os.waitstatus_to_exitcode(status)
            proc.returncode = child_rc
            break
        time.sleep(0.02)

    if cancelled[0]:
        if child_alive:
            try:
                os.kill(child_pid, signal.SIGTERM)
            except ProcessLookupError:
                child_alive = False
            grace_end = time.monotonic() + 0.15
            while child_alive and time.monotonic() < grace_end:
                try:
                    wpid, status = os.waitpid(child_pid, os.WNOHANG)
                    if wpid == child_pid:
                        child_alive = False
                        child_rc = os.waitstatus_to_exitcode(status)
                        proc.returncode = child_rc
                        break
                except ChildProcessError:
                    child_alive = False
                    break
                time.sleep(0.01)
    else:
        try:
            if _descendants(os.getpid()):
                leaked_on_exit = True
        except Exception:
            proc_error = True
finally:
    deadline = time.monotonic() + 2.0
    reached_echild = False
    while time.monotonic() < deadline:
        try:
            desc = _descendants(os.getpid())
        except Exception:
            proc_error = True
            desc = []
        for pid in desc:
            try:
                os.kill(pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            except PermissionError:
                proc_error = True
        try:
            wpid, status = os.waitpid(-1, os.WNOHANG)
        except ChildProcessError:
            reached_echild = True
            break
        if wpid == child_pid and child_rc is None:
            child_rc = os.waitstatus_to_exitcode(status)
            proc.returncode = child_rc
        if wpid == 0:
            time.sleep(0.01)
    if proc.returncode is None:
        proc.returncode = -1
    if reached_echild and not proc_error:
        tmp = token_path.with_name(token_path.name + '.tmp')
        tmp.write_text(attempt_id + '\\n', encoding='utf-8')
        tmp.replace(token_path)
    else:
        raise SystemExit(125)

if cancelled[0]:
    raise SystemExit(128 + int(cancelled[0]))
if leaked_on_exit:
    raise SystemExit(126)
raise SystemExit(child_rc if child_rc is not None else 125)
"""


class _StageCancelled(RuntimeError):
    """Raised when a sibling stage failure or SIGINT/SIGTERM cancels a stage."""


class _SuiteSerialLock:
    """Acquire the shared .mlf-build reproduction lock once for concurrent stages."""

    def __init__(self, work):
        self.work = Path(work)
        self.path = self.work / ".reproduction.lock"
        self.taint_path = self.work / TAINT_FILENAME
        self.stream = None

    def __enter__(self):
        self.path.parent.mkdir(parents=True, exist_ok=True)
        self.stream = self.path.open("a+")
        try:
            fcntl.flock(self.stream, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            self.stream.close()
            self.stream = None
            raise RuntimeError("another reproduction owns this work directory")
        if os.path.lexists(self.taint_path):
            try:
                fcntl.flock(self.stream, fcntl.LOCK_UN)
            finally:
                self.stream.close()
                self.stream = None
            raise RuntimeError(
                f"Patricia suite workspace is tainted by an unconfirmed prior cleanup: {self.taint_path}"
            )
        return self

    def __exit__(self, *unused):
        if self.stream is not None:
            try:
                fcntl.flock(self.stream, fcntl.LOCK_UN)
            finally:
                self.stream.close()
                self.stream = None


def _write_taint(path, attempt_id):
    fd = os.open(
        path,
        os.O_CREAT | os.O_EXCL | os.O_WRONLY | getattr(os, "O_NOFOLLOW", 0),
        0o600,
    )
    try:
        os.write(fd, (attempt_id + "\n").encode("ascii"))
        os.fsync(fd)
    finally:
        os.close(fd)


def _has_valid_token(path, expected_id):
    try:
        return path.is_file() and path.read_text(encoding="utf-8").strip() == expected_id
    except OSError:
        return False


def _signal_group(pgid, sig):
    try:
        os.killpg(pgid, sig)
    except ProcessLookupError:
        pass
    except PermissionError:
        if sys.platform != "darwin":
            raise


class _StageCoordinator:
    """Lock-free cancellation and single-block pre-wait PGID/subreaper supervision."""

    def __init__(self, cancel_grace=DEFAULT_CANCEL_GRACE_SECONDS, token_dir=None):
        self.cancel_grace = float(cancel_grace)
        self.token_dir = Path(token_dir) if token_dir is not None else None
        self._cancelled = False
        self._signal_received = None
        self._state_lock = threading.Lock()
        self._launch_seq = 0
        self._unconfirmed = set()

    def record_signal(self, signum):
        """Async-signal-safe: touches no locks, events, or subprocesses."""
        if self._signal_received is None:
            self._signal_received = signum
        self._cancelled = True

    def cancel(self, signum=None):
        if signum is not None and self._signal_received is None:
            self._signal_received = signum
        self._cancelled = True

    def is_cancelled(self):
        return self._cancelled or self._signal_received is not None

    @property
    def signal_received(self):
        return self._signal_received

    @property
    def cleanup_confirmed(self):
        with self._state_lock:
            return len(self._unconfirmed) == 0

    def _begin_launch(self):
        with self._state_lock:
            self._launch_seq += 1
            launch_id = self._launch_seq
            self._unconfirmed.add(launch_id)
            return launch_id

    def _confirm_launch(self, launch_id):
        with self._state_lock:
            self._unconfirmed.discard(launch_id)

    def run_process(self, argv, cwd, env):
        if self.is_cancelled():
            raise _StageCancelled("cancelled before stage launch")

        use_linux_subreaper = sys.platform == "linux" and self.token_dir is not None
        token_path = None
        attempt_id = None
        if use_linux_subreaper:
            self.token_dir.mkdir(parents=True, exist_ok=True)
            attempt_id = secrets.token_hex(12)
            token_path = self.token_dir / f"reaped-{attempt_id}.token"
            launch_cmd = [
                sys.executable, "-B", "-c", _LINUX_SUBREAPER_CODE,
                str(token_path), attempt_id, *[str(x) for x in argv],
            ]
        else:
            launch_cmd = [str(x) for x in argv]

        use_waitid = hasattr(os, "waitid")
        kq = None if use_waitid else select_mod.kqueue()
        launch_id = None
        try:
            proc = subprocess.Popen(
                launch_cmd,
                cwd=cwd,
                env=env,
                stdin=subprocess.DEVNULL,
                start_new_session=True,
            )
            # Mark unconfirmed by default as soon as a child process exists; only verified
            # reap + token/clean-exit confirmation may remove this launch_id.
            launch_id = self._begin_launch()
            pgid = proc.pid
            exited = False
            cancelled = False
            exited_in_grace = False
            watch_failed = False
            try:
                if kq is not None:
                    ev = select_mod.kevent(
                        pgid,
                        filter=select_mod.KQ_FILTER_PROC,
                        flags=select_mod.KQ_EV_ADD,
                        fflags=select_mod.KQ_NOTE_EXIT,
                    )
                    try:
                        kq.control([ev], 0, 0)
                    except ProcessLookupError:
                        exited = True

                def poll_exited():
                    if use_waitid:
                        return os.waitid(os.P_PID, pgid, os.WEXITED | os.WNOHANG | os.WNOWAIT) is not None
                    return bool(kq.control(None, 1, 0))

                if self.is_cancelled():
                    cancelled = True

                while not exited and not cancelled:
                    if self.is_cancelled():
                        cancelled = True
                        break
                    if poll_exited():
                        exited = True
                        break
                    if use_waitid:
                        time.sleep(0.05)
                    elif kq.control(None, 1, 0.05):
                        exited = True
                        break
            except BaseException:
                watch_failed = True
                raise
            finally:
                # Phase A: Pre-reap cleanup strictly while leader PID pins PGID.
                try:
                    if not exited:
                        try:
                            if use_linux_subreaper:
                                # Signal subreaper leader alone so it drives full-tree SIGKILL -> ECHILD.
                                try:
                                    os.kill(pgid, signal.SIGTERM)
                                except ProcessLookupError:
                                    pass
                                grace = max(self.cancel_grace, LINUX_SUBREAPER_GRACE_SECONDS)
                            else:
                                _signal_group(pgid, signal.SIGTERM)
                                _signal_group(pgid, signal.SIGCONT)
                                grace = self.cancel_grace
                            grace_end = time.monotonic() + grace
                            while time.monotonic() < grace_end:
                                try:
                                    if use_waitid:
                                        if os.waitid(os.P_PID, pgid, os.WEXITED | os.WNOHANG | os.WNOWAIT) is not None:
                                            exited_in_grace = True
                                            break
                                        time.sleep(0.02)
                                    elif kq is not None and kq.control(None, 1, 0.02):
                                        exited_in_grace = True
                                        break
                                except OSError:
                                    break
                        finally:
                            _signal_group(pgid, signal.SIGKILL)
                    else:
                        _signal_group(pgid, signal.SIGKILL)
                finally:
                    # Phase B: Single reap point; never send PGID signals or wait4 again.
                    try:
                        _, status, _ = os.wait4(pgid, 0)
                    except ChildProcessError:
                        proc.returncode = -1
                        raise
                    else:
                        try:
                            proc.returncode = os.waitstatus_to_exitcode(status)
                        except BaseException:
                            proc.returncode = -1
                            raise
        finally:
            if kq is not None:
                kq.close()

        # Reached only when watch/cleanup/wait4/exitcode all succeeded without exception.
        launch_confirmed = False
        if use_linux_subreaper:
            if _has_valid_token(token_path, attempt_id):
                token_path.unlink(missing_ok=True)
                self._confirm_launch(launch_id)
                launch_confirmed = True
        elif not watch_failed and (exited or exited_in_grace):
            self._confirm_launch(launch_id)
            launch_confirmed = True

        if cancelled or self.is_cancelled():
            raise _StageCancelled(f"cancelled while running {argv[0]}")
        if use_linux_subreaper and not launch_confirmed:
            raise RuntimeError(f"Patricia stage subreaper failed to confirm ECHILD cleanup: {argv[0]}")
        return proc.returncode


_ACTIVE_COORDINATOR = None


def stage_slot_budget(stage, total_budget, stage_count):
    """Return (slots, ghc_jobs_override) without ever oversubscribing total_budget."""
    if total_budget <= 1 or stage_count <= 1:
        return (max(1, total_budget), total_budget if stage in ("focused", "design") else None)
    if stage in ("focused", "design"):
        workers = 2 if total_budget >= 4 else 1
        return (workers, workers)
    return (1, None)


def stage_command(stage, args, out, builtin_prefix, *, stage_ghc_jobs=None, lock_dir=None):
    producer = str(args.producer.resolve())
    source = str(args.source.resolve())
    ref_producer = str((args.reference_producer or args.producer).resolve())
    ref_source = str((args.reference_source or args.source).resolve())
    stage_out = str(out / stage)
    python = [sys.executable, "-B"]
    ghc_jobs = args.ghc_jobs if stage_ghc_jobs is None else stage_ghc_jobs
    lock_args = ["--lock-dir", str(lock_dir)] if lock_dir is not None else []
    if stage in ("focused", "design"):
        script = "run_controls.py" if stage == "focused" else "run_design_controls.py"
        selection = ["--purpose", args.purpose] if stage == "focused" and args.purpose else []
        return [*python, str(HERE / script), *selection, "--ghc-jobs", str(ghc_jobs),
                "--reference-source", ref_source,
                "--reference-producer", ref_producer,
                "--output", stage_out, *lock_args]
    if stage == "native":
        cmd = [*python, str(HERE / "run_native.py"),
               "--producer", producer,
               "--source", source,
               "--mode", args.mode,
               "--clang", args.clang,
               "--output", stage_out, *lock_args]
        if args.runtime_source is not None:
            cmd.extend(["--runtime-source", str(args.runtime_source.resolve())])
        return cmd
    if stage in ("p123", "graph", "validation", "builtin"):
        return [*python, str(HERE / "run_integrated.py"),
                "--suite", stage,
                "--producer", producer,
                "--source", source,
                "--output", stage_out, *lock_args]
    if stage == "fingerprint":
        return [*python, str(HERE / "run_fingerprint.py"),
                "--producer", producer,
                "--source", source,
                "--output", stage_out, *lock_args]
    if stage == "files":
        return [*python, str(HERE / "run_file_controls.py"),
                "--producer", producer,
                "--source", source,
                "--builtin-prefix", str(builtin_prefix),
                "--output", stage_out, *lock_args]
    raise ValueError(f"unknown Patricia stage: {stage}")


def run_stage_process(stage, argv, env):
    coord = _ACTIVE_COORDINATOR
    if coord is not None:
        return coord.run_process(argv, ROOT, env)
    completed = subprocess.run(argv, cwd=ROOT, env=env)
    return completed.returncode


def stage_receipt_path(out, stage):
    top = out / stage / "receipt.json"
    if stage == "fingerprint" and not top.is_file():
        nested = out / stage / "checks" / "receipt.json"
        if nested.is_file():
            return nested
    return top


def resolve_selected_stages(stages, raw_suites, purpose=None):
    names = {entry[0] for entry in stages}
    requested = set()
    for raw in raw_suites:
        parts = [part.strip() for part in raw.split(",")]
        if not parts or any(not part for part in parts):
            raise ValueError(f"empty Patricia suite selector: {raw!r}")
        for part in parts:
            if part not in names:
                raise ValueError(f"unknown Patricia suite stage: {part}")
            requested.add(part)
    selected = []
    for name, prefix, group, labels in stages:
        if requested and name not in requested:
            continue
        if purpose is not None:
            labels = [label for label in labels if purpose_of(name, label) == purpose]
            if not labels:
                if requested:
                    raise ValueError(f"no {purpose} checks in Patricia stage {name}")
                continue
        selected.append((name, prefix, group, labels))
    if not selected:
        raise ValueError("empty Patricia selection")
    return selected


def execute_suite(args, all_stages, selected_stages, exact):
    all_labels = [f"{group}/{label}" for _, _, group, labels in selected_stages for label in labels]
    planned = [exact] if exact is not None else all_labels
    planned_set = set(planned)
    selected_stage_names = {name for name, *_ in selected_stages}
    out = args.output.resolve()
    producer = args.producer.resolve()
    source = args.source.resolve()
    if (
        out.exists()
        or out.is_relative_to(producer)
        or producer.is_relative_to(out)
        or ROOT.is_relative_to(out)
        or source.is_relative_to(out)
    ):
        raise ValueError("fresh output separate from the producer and source ancestors required")
    out.mkdir(parents=True, exist_ok=False)

    plans_files = any(item.startswith("files/") for item in planned)
    plans_builtin = any(item.startswith("integrated/builtin/") for item in planned)
    needs_builtin_prereq = (
        plans_files
        and not plans_builtin
        and args.builtin_prefix is None
    )
    builtin_prefix = (
        args.builtin_prefix.resolve()
        if args.builtin_prefix is not None
        else out / "builtin" / "builtin"
    )

    suite_start = time.monotonic()
    record = {
        "complete": False,
        "format": "patricia-controls-suite-v1",
        "mode": args.mode,
        "ghc_jobs": args.ghc_jobs,
        "scope": "partial" if args.purpose or args.suite or exact else "full",
        "purpose": args.purpose,
        "selected_stages": [name for name, *_ in selected_stages],
        "planned_checks": planned,
        "checks": [],
        "stages": {},
    }
    receipt_file = out / "receipt.json"
    save_json(receipt_file, record)

    stage_plan = []
    for stage, child_prefix, group, child_labels in all_stages:
        selected_children = (
            [label for label in child_labels if f"{group}/{label}" in planned_set]
            if stage in selected_stage_names
            else []
        )
        is_prereq = stage == "builtin" and needs_builtin_prereq and not selected_children
        if not selected_children and not is_prereq:
            continue
        expected_children = list(child_labels) if is_prereq else selected_children
        env = os.environ.copy()
        for var in ("MLF_TEST_SUITE", "MLF_TEST_EVENTS", "MLF_TEST_LIST",
                    "MLF_TEST_ID_PREFIX", "MLF_TEST_EXACT"):
            env.pop(var, None)
        if exact is not None and not is_prereq:
            if len(expected_children) != 1:
                raise ValueError(f"expected single selected child in {stage}")
            env["MLF_TEST_ID_PREFIX"] = child_prefix
            env["MLF_TEST_EXACT"] = identity(child_prefix, expected_children[0])
        stage_plan.append({
            "stage": stage,
            "group": group,
            "expected_children": expected_children,
            "is_prereq": is_prereq,
            "env": env,
        })

    concurrent = args.ghc_jobs > 1 and len(stage_plan) > 1
    planned_names = {item["stage"] for item in stage_plan}
    lock_root = out / ".stage-locks"
    cache_root = out / ".stage-caches"
    tmp_root = out / ".stage-tmp"
    token_root = out / ".stage-tokens"
    for item in stage_plan:
        stage = item["stage"]
        stage_cache = cache_root / stage
        stage_tmp = tmp_root / stage
        stage_cache.mkdir(parents=True, exist_ok=True)
        stage_tmp.mkdir(parents=True, exist_ok=True)
        item["env"]["MLF_SOURCE_CACHE_DIR"] = str(stage_cache)
        item["env"]["TMPDIR"] = str(stage_tmp)

    def evaluate_stage_result(item, code, stage_elapsed):
        stage = item["stage"]
        expected_children = item["expected_children"]
        is_prereq = item["is_prereq"]
        sub_receipt_path = stage_receipt_path(out, stage)
        sub_receipt = None
        if sub_receipt_path.is_file():
            try:
                sub_receipt = json.loads(sub_receipt_path.read_text(encoding="utf-8"))
            except (OSError, json.JSONDecodeError):
                sub_receipt = None
        raw_checks = sub_receipt.get("checks", []) if isinstance(sub_receipt, dict) else []
        observed = list(raw_checks) if isinstance(raw_checks, list) else []
        stage_entry = {
            "exit_code": code,
            "elapsed_seconds": stage_elapsed,
            "expected_checks": expected_children,
            "observed_checks": observed,
            "prerequisite": is_prereq,
            "receipt": str(sub_receipt_path) if sub_receipt is not None else None,
            "receipt_sha256": sha256(sub_receipt_path) if sub_receipt is not None else None,
            "complete": bool(isinstance(sub_receipt, dict) and sub_receipt.get("complete") is True),
        }
        ok = code == 0 and stage_entry["complete"] and isinstance(raw_checks, list) and observed == expected_children
        return stage_entry, observed, ok

    def stage_check_rows(item, observed):
        stage = item["stage"]
        group = item["group"]
        expected_children = item["expected_children"]
        is_prereq = item["is_prereq"]
        rows = []
        if not isinstance(observed, list):
            return rows
        if not is_prereq or (exact is not None and not args.suite):
            for child, expected in zip(observed, expected_children):
                if not isinstance(child, str) or child != expected:
                    break
                entry = {"id": f"{group}/{child}", "passed": True, "stage": stage,
                         "purpose": purpose_of(stage, child)}
                if is_prereq:
                    entry["prerequisite"] = True
                rows.append(entry)
        return rows

    def rebuild_checks_canonical(completed_outcomes):
        rows = []
        for item in stage_plan:
            stage = item["stage"]
            if stage in completed_outcomes:
                _, observed, _ = completed_outcomes[stage]
                rows.extend(stage_check_rows(item, observed))
        return rows

    global _ACTIVE_COORDINATOR
    coordinator = _StageCoordinator(token_dir=token_root)
    prev_coordinator = _ACTIVE_COORDINATOR
    previous_signals = {}
    if threading.current_thread() is threading.main_thread():
        def _on_signal(signum, _frame):
            coordinator.record_signal(signum)

        for sig in (signal.SIGINT, signal.SIGTERM):
            if signal.getsignal(sig) != signal.SIG_IGN:
                previous_signals[sig] = signal.signal(sig, _on_signal)

    try:
        _ACTIVE_COORDINATOR = coordinator
        suite_lock_token = secrets.token_hex(16)
        suite_attempt = secrets.token_hex(12)
        with _SuiteSerialLock(SUITE_LOCK_DIR) as suite_lock:
            taint_written = False
            owner_file = lock_root / ".suite-owner"
            running = {}
            loop_error = None
            first_failure = None
            outcomes = {}
            try:
                lock_root.mkdir(parents=True, exist_ok=True)
                owner_file.write_text(suite_lock_token + "\n", encoding="utf-8")
                _write_taint(suite_lock.taint_path, suite_attempt)
                taint_written = True

                if not concurrent:
                    for item in stage_plan:
                        if coordinator.is_cancelled():
                            raise _StageCancelled("Patricia suite cancelled before stage launch")
                        stage = item["stage"]
                        item["env"]["MLF_PATRICIA_SUITE_LOCK_TOKEN"] = suite_lock_token
                        argv = stage_command(stage, args, out, builtin_prefix, lock_dir=lock_root / stage)
                        stage_start = time.monotonic()
                        code = run_stage_process(stage, argv, item["env"])
                        stage_elapsed = round(time.monotonic() - stage_start, 3)
                        stage_entry, observed, ok = evaluate_stage_result(item, code, stage_elapsed)
                        record["stages"][stage] = stage_entry
                        record["checks"].extend(stage_check_rows(item, observed))
                        save_json(receipt_file, record)
                        if coordinator.is_cancelled():
                            raise _StageCancelled(f"Patricia suite cancelled during stage {stage}")
                        if not ok:
                            record["failed_stage"] = stage
                            record["elapsed_seconds"] = round(time.monotonic() - suite_start, 3)
                            save_json(receipt_file, record)
                            raise RuntimeError(f"Patricia stage failed or left incomplete receipt: {stage} (exit {code})")
                        role = " (prerequisite)" if item["is_prereq"] else ""
                        print(f"PASS Patricia stage {stage}{role}: {len(observed)} checks in {stage_elapsed:.3f}s", flush=True)
                else:
                    total_budget = int(args.ghc_jobs)
                    deps = {
                        item["stage"]: ({"builtin"} if item["stage"] == "files" and "builtin" in planned_names else set())
                        for item in stage_plan
                    }
                    slots_map = {}
                    argv_map = {}
                    for item in stage_plan:
                        stage = item["stage"]
                        slots, stage_jobs = stage_slot_budget(stage, total_budget, len(stage_plan))
                        slots_map[stage] = slots
                        item["env"]["MLF_PATRICIA_SUITE_LOCK_TOKEN"] = suite_lock_token
                        argv_map[stage] = stage_command(
                            stage,
                            args,
                            out,
                            builtin_prefix,
                            stage_ghc_jobs=stage_jobs,
                            lock_dir=lock_root / stage,
                        )

                    item_by_stage = {item["stage"]: item for item in stage_plan}
                    cond = threading.Condition()
                    pending = {item["stage"] for item in stage_plan}
                    finished_queue = []
                    completed_stages = set()
                    active_slots = 0
                    print_lock = threading.Lock()

                    def worker(stage):
                        stage_start = time.monotonic()
                        err = None
                        code = None
                        try:
                            code = run_stage_process(stage, argv_map[stage], item_by_stage[stage]["env"])
                        except BaseException as exc:
                            err = exc
                        stage_elapsed = round(time.monotonic() - stage_start, 3)
                        with cond:
                            finished_queue.append((stage, code, stage_elapsed, err))
                            cond.notify()

                    while pending or running:
                        with cond:
                            while not coordinator.is_cancelled() and first_failure is None:
                                ready = [
                                    s for s in pending
                                    if deps[s] <= completed_stages and active_slots + slots_map[s] <= total_budget
                                ]
                                if not ready:
                                    break
                                ready.sort(key=lambda s: (-STAGE_PRIORITY.get(s, 0), s))
                                chosen = ready[0]
                                t = threading.Thread(target=worker, args=(chosen,), name=f"patricia-{chosen}")
                                t.start()
                                pending.remove(chosen)
                                active_slots += slots_map[chosen]
                                running[chosen] = t

                            if not running:
                                break
                            while not finished_queue:
                                cond.wait(timeout=0.05)
                            batch = list(finished_queue)
                            finished_queue.clear()

                        for stage, code, stage_elapsed, err in batch:
                            thread = running.pop(stage)
                            while thread.is_alive():
                                thread.join(timeout=0.05)
                            with cond:
                                active_slots -= slots_map[stage]
                            if err is not None:
                                if not isinstance(err, _StageCancelled) and first_failure is None:
                                    first_failure = (stage, None, err)
                                coordinator.cancel()
                                continue
                            stage_entry, observed, ok = evaluate_stage_result(item_by_stage[stage], code, stage_elapsed)
                            outcomes[stage] = (stage_entry, observed, ok)
                            record["stages"][stage] = stage_entry
                            if ok:
                                completed_stages.add(stage)
                            record["checks"] = rebuild_checks_canonical(outcomes)
                            save_json(receipt_file, record)
                            if not ok:
                                if first_failure is None:
                                    first_failure = (stage, code, None)
                                coordinator.cancel()
                            else:
                                role = " (prerequisite)" if item_by_stage[stage]["is_prereq"] else ""
                                with print_lock:
                                    print(
                                        f"PASS Patricia stage {stage}{role}: {len(observed)} checks in {stage_elapsed:.3f}s",
                                        flush=True,
                                    )
            except BaseException as exc:
                loop_error = exc
                coordinator.cancel()
            finally:
                # Cancel & join ALL started threads strictly BEFORE releasing the suite lock.
                if running:
                    coordinator.cancel()
                for stage, thread in list(running.items()):
                    while thread.is_alive():
                        thread.join(timeout=0.05)
                    running.pop(stage, None)
                owner_file.unlink(missing_ok=True)
                if taint_written and coordinator.cleanup_confirmed:
                    suite_lock.taint_path.unlink(missing_ok=True)

        if loop_error is not None:
            raise loop_error
        if concurrent:
            if first_failure is not None:
                failed_stage, failed_code, failed_err = first_failure
                record["failed_stage"] = failed_stage
                record["checks"] = rebuild_checks_canonical(outcomes)
                record["elapsed_seconds"] = round(time.monotonic() - suite_start, 3)
                save_json(receipt_file, record)
                if failed_err is not None:
                    raise failed_err
                raise RuntimeError(
                    f"Patricia stage failed or left incomplete receipt: {failed_stage} (exit {failed_code})"
                )
            if coordinator.is_cancelled():
                raise _StageCancelled("Patricia suite cancelled")

            # Assemble record["stages"] and record["checks"] in canonical stage order.
            ordered_stages = {}
            for item in stage_plan:
                stage = item["stage"]
                stage_entry, _, _ = outcomes[stage]
                ordered_stages[stage] = stage_entry
            record["stages"] = ordered_stages
            record["checks"] = rebuild_checks_canonical(outcomes)
            save_json(receipt_file, record)

        if coordinator.is_cancelled():
            raise _StageCancelled("Patricia suite cancelled before completion")
        completed = [row["id"] for row in record["checks"] if not row.get("prerequisite")]
        if completed != planned:
            raise RuntimeError("completed Patricia checks differ from planned inventory")
        elapsed_final = round(time.monotonic() - suite_start, 3)
        publish_complete_receipt(receipt_file, record, coordinator, elapsed_final)
    except BaseException as error:
        record["complete"] = False
        record["elapsed_seconds"] = round(time.monotonic() - suite_start, 3)
        record["error"] = str(error)
        save_json(receipt_file, record)
        if coordinator.signal_received is not None:
            if not isinstance(error, _StageCancelled):
                print(f"Patricia suite aborted with error before signal exit: {error}", file=sys.stderr, flush=True)
            raise SystemExit(128 + int(coordinator.signal_received))
        raise
    finally:
        _ACTIVE_COORDINATOR = prev_coordinator
        for sig, handler in previous_signals.items():
            signal.signal(sig, handler)
    sig = coordinator.signal_received
    if sig is not None:
        if record.get("complete"):
            record["complete"] = False
            save_json(receipt_file, record)
        raise SystemExit(128 + int(sig))
    return record


def build_parser(listing):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--framework-list", action="store_true")
    parser.add_argument("--purpose", choices=("library", "compiler", "integration"),
                        help="select checks by purpose within the requested stages")
    parser.add_argument("--ghc-jobs", type=int, choices=(1, 2, 4), default=1,
                        help="Total worker slot budget (1=serial; 2/4=concurrent stages across suite, full budget when running 1 stage)")
    parser.add_argument("--suite", action="append", default=[],
                        help="run only the named stage(s) (repeatable or comma-separated)")
    parser.add_argument("--producer", type=Path, required=not listing)
    parser.add_argument("--source", type=Path, default=ROOT)
    parser.add_argument("--reference-producer", type=Path)
    parser.add_argument("--reference-source", type=Path)
    parser.add_argument("--mode", choices=["standalone", "installed", "both"], default="standalone")
    parser.add_argument("--clang", default="/usr/bin/clang")
    parser.add_argument("--runtime-source", type=Path)
    parser.add_argument("--builtin-prefix", type=Path)
    parser.add_argument("--output", type=Path, required=not listing)
    return parser


def main(argv=None):
    raw = list(sys.argv[1:] if argv is None else argv)
    listing = "--framework-list" in raw
    args = build_parser(listing).parse_args(raw)
    all_stages = stage_definitions(args.mode)
    selected_stages = resolve_selected_stages(all_stages, args.suite, args.purpose)
    all_labels = [f"{group}/{label}" for _, _, group, labels in selected_stages for label in labels]
    exact = select(PREFIX, all_labels)
    planned = [exact] if exact is not None else all_labels
    if args.framework_list:
        print(inventory_json(PREFIX, planned))
        return 0
    record = execute_suite(args, all_stages, selected_stages, exact)
    executed = [row["id"] for row in record["checks"] if not row.get("prerequisite")]
    print(
        f"PASS Patricia controls: {len(executed)} checks across {len(record['stages'])} stages "
        f"in {record['elapsed_seconds']:.3f}s",
        flush=True,
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
