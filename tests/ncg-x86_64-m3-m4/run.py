#!/usr/bin/env python3
"""Verify M3 (bidirectional mixed linking) and M4 (cold self-host fixed point)."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import platform
import queue
import select
import shutil
import signal
import struct
import subprocess
import sys
import tempfile
import threading
import time

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
EXPECTED_CRATE_COUNT = 15
VERSION = (ROOT / "VERSION").read_text(encoding="utf-8").strip()
ROOT_CRATE_ID = f"mlf-compiler/{VERSION}/target-emlf"
NATIVE_IDENTITY = "MLF/shared-haskell-v1 native-MLF"
GHC_IDENTITY = "MLF/shared-haskell-v1 GHC"
DEFAULT_CANCEL_GRACE_SECONDS = 0.20
DEFAULT_BUILD_TIMEOUT_SECONDS = 1800
CANONICAL_M4_STAGES = (
    "ncg_split_s1",
    "ncg_split_s2",
    "ncg_fused_s1",
    "ncg_fused_s2",
    "llvm_split_s1",
    "llvm_fused_s1",
    "llvm_fused_s2",
)
_SCOPE_BIND_CODE = (
    "import os, sys; "
    "os.environ['MLF_BUILD_SCOPE'] = str(os.getpgrp()); "
    "os.execvp(sys.argv[1], sys.argv[1:])"
)


class _CancelledError(RuntimeError):
    """Raised when a sibling failure or SIGINT/SIGTERM cancels an active stage."""


def available_cpu_count():
    if hasattr(os, "sched_getaffinity"):
        try:
            cpus = len(os.sched_getaffinity(0))
            if cpus >= 1:
                return cpus
        except OSError:
            pass
    return os.cpu_count() or 1


def resolve_m4_workers(split_jobs, requested=None, cpu_count=None):
    if type(split_jobs) is not int or split_jobs < 1:
        raise ValueError(f"--jobs must be a positive integer, got {split_jobs!r}")
    if requested is not None:
        if type(requested) is not int or requested not in (1, 2):
            raise ValueError(f"--m4-workers must be 1 or 2, got {requested!r}")
        return requested
    cpus = cpu_count if cpu_count is not None else available_cpu_count()
    # Concurrent M4 runs one split chain (split_jobs) alongside one fused chain (1 job).
    return 2 if cpus >= split_jobs + 1 else 1


def _signal_group(pgid, sig):
    try:
        os.killpg(pgid, sig)
    except ProcessLookupError:
        pass
    except PermissionError:
        # Darwin reports EPERM when the only remaining group members are zombies.
        if sys.platform != "darwin":
            raise


class _ProcessCoordinator:
    """Lock-free cancellation state and single-block pre-wait PGID supervision."""

    def __init__(self, cancel_grace=DEFAULT_CANCEL_GRACE_SECONDS):
        self.cancel_grace = float(cancel_grace)
        self._cancelled = False
        self._signal_received = None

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

    def run_process(self, cmd, cwd, env, stdout_path, stderr_path, timeout=None, bind_scope=True):
        """Spawn in a new POSIX session with MLF_BUILD_SCOPE bound, clean PGID strictly before wait4."""
        if self.is_cancelled():
            raise _CancelledError("cancelled before process launch")

        launch_cmd = (
            [sys.executable, "-B", "-c", _SCOPE_BIND_CODE, *[str(x) for x in cmd]]
            if bind_scope
            else [str(x) for x in cmd]
        )
        use_waitid = hasattr(os, "waitid")
        kq = None if use_waitid else select.kqueue()
        t0 = time.monotonic()
        try:
            fout = open(stdout_path, "wb")
            try:
                ferr = open(stderr_path, "wb")
            except BaseException:
                fout.close()
                raise
            try:
                proc = subprocess.Popen(
                    launch_cmd,
                    cwd=cwd,
                    env=env,
                    stdin=subprocess.DEVNULL,
                    stdout=fout,
                    stderr=ferr,
                    start_new_session=True,
                )
            except BaseException:
                fout.close()
                ferr.close()
                raise

            # Single ownership block immediately after Popen returns.
            pgid = proc.pid
            exited = False
            timed_out = False
            cancelled = False
            status = None
            ru = None
            try:
                try:
                    fout.close()
                finally:
                    ferr.close()

                if kq is not None:
                    ev = select.kevent(
                        pgid,
                        filter=select.KQ_FILTER_PROC,
                        flags=select.KQ_EV_ADD,
                        fflags=select.KQ_NOTE_EXIT,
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

                deadline = None if timeout is None else (t0 + float(timeout))
                while not exited and not cancelled:
                    if self.is_cancelled():
                        cancelled = True
                        break
                    if poll_exited():
                        exited = True
                        break
                    if deadline is not None and time.monotonic() >= deadline:
                        timed_out = True
                        break
                    if use_waitid:
                        step = 0.05
                        if deadline is not None:
                            step = min(step, max(0.005, deadline - time.monotonic()))
                        time.sleep(step)
                    else:
                        step = 0.05
                        if deadline is not None:
                            step = min(step, max(0.005, deadline - time.monotonic()))
                        if kq.control(None, 1, step):
                            exited = True
                            break
            finally:
                # Phase A: All group signals happen strictly while the leader PID pins PGID.
                # Inner finally guarantees SIGKILL is never skipped even if SIGTERM/grace raises.
                try:
                    if not exited:
                        try:
                            _signal_group(pgid, signal.SIGTERM)
                            _signal_group(pgid, signal.SIGCONT)
                            grace_end = time.monotonic() + self.cancel_grace
                            while time.monotonic() < grace_end:
                                try:
                                    if use_waitid:
                                        if os.waitid(os.P_PID, pgid, os.WEXITED | os.WNOHANG | os.WNOWAIT) is not None:
                                            break
                                        time.sleep(0.02)
                                    elif kq is not None and kq.control(None, 1, 0.02):
                                        break
                                except OSError:
                                    break
                        finally:
                            _signal_group(pgid, signal.SIGKILL)
                    else:
                        # Even on natural leader exit, clear any stopped or SIGTERM-ignoring
                        # same-group descendants before releasing the PID via wait4.
                        _signal_group(pgid, signal.SIGKILL)
                finally:
                    # Phase B: Single reap point. Entering wait4 surrenders PGID ownership;
                    # never send signals to pgid or call wait4 again after this point.
                    try:
                        _, status, ru = os.wait4(pgid, 0)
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

        wall = time.monotonic() - t0
        if cancelled or self.is_cancelled():
            raise _CancelledError(f"cancelled while running {cmd[0]}")
        if timed_out:
            raise subprocess.TimeoutExpired(cmd, timeout)
        return proc.returncode, ru, wall


def _install_signal_handlers(coordinator):
    previous = {}

    def handle(signum, _frame):
        coordinator.record_signal(signum)

    for sig in (signal.SIGINT, signal.SIGTERM):
        if signal.getsignal(sig) != signal.SIG_IGN:
            previous[sig] = signal.signal(sig, handle)
    return previous


def _restore_signal_handlers(previous):
    for sig, handler in previous.items():
        signal.signal(sig, handler)


def require(cond, detail):
    if not cond:
        raise RuntimeError(f"verification failed: {detail}")


def sha256_file(path):
    h = hashlib.sha256()
    with open(path, "rb") as f:
        while True:
            chunk = f.read(1 << 20)
            if not chunk:
                break
            h.update(chunk)
    return h.hexdigest()


def host_spec():
    sys_name = platform.system()
    arch = platform.machine().lower()
    if sys_name == "Darwin" and arch in ("arm64", "aarch64"):
        return ("macho-arm64", None)
    if sys_name == "Linux" and arch in ("x86_64", "amd64"):
        return ("elf64-x86_64", "x86_64-unknown-linux-gnu")
    if sys_name == "Linux" and arch in ("aarch64", "arm64"):
        return ("elf64-arm64", "aarch64-unknown-linux-gnu")
    raise RuntimeError(f"unsupported host for native M3/M4: {sys_name} {arch}")


def check_object_format(path, expected_fmt):
    raw = path.read_bytes()
    require(len(raw) >= 24, f"truncated object {path}")
    if expected_fmt == "macho-arm64":
        magic, cputype = struct.unpack_from("<II", raw, 0)
        require(magic == 0xFEEDFACF and cputype == 0x0100000C,
                f"{path}: expected Mach-O arm64, got magic={magic:#x} cputype={cputype:#x}")
    elif expected_fmt == "elf64-x86_64":
        require(raw[:7] == b"\x7fELF\x02\x01\x01", f"{path}: bad ELF64 header")
        e_type, e_machine = struct.unpack_from("<HH", raw, 16)
        require(e_type == 1 and e_machine == 62,
                f"{path}: expected ET_REL EM_X86_64 (1, 62), got ({e_type}, {e_machine})")
    elif expected_fmt == "elf64-arm64":
        require(raw[:7] == b"\x7fELF\x02\x01\x01", f"{path}: bad ELF64 header")
        e_type, e_machine = struct.unpack_from("<HH", raw, 16)
        require(e_type == 1 and e_machine == 183,
                f"{path}: expected ET_REL EM_AARCH64 (1, 183), got ({e_type}, {e_machine})")
    else:
        raise RuntimeError(f"unknown object format {expected_fmt}")


def run_measured(cmd, cwd, env, log_dir, label, coordinator=None, timeout=DEFAULT_BUILD_TIMEOUT_SECONDS):
    log_dir.mkdir(parents=True, exist_ok=True)
    out_path = log_dir / f"{label}.stdout.log"
    err_path = log_dir / f"{label}.stderr.log"
    coord = coordinator if coordinator is not None else _ProcessCoordinator()
    code, ru, wall = coord.run_process(cmd, cwd, env, out_path, err_path, timeout=timeout)
    if code != 0:
        err_tail = err_path.read_text(errors="replace").splitlines()[-80:]
        out_tail = out_path.read_text(errors="replace").splitlines()[-40:]
        raise RuntimeError(
            f"command {label} failed (exit={code}): {cmd}\n"
            f"--- stdout tail ---\n" + "\n".join(out_tail) + "\n"
            f"--- stderr tail ---\n" + "\n".join(err_tail)
        )
    maxrss_bytes = ru.ru_maxrss if platform.system() == "Darwin" else ru.ru_maxrss * 1024
    return {
        "wall_seconds": round(wall, 3),
        "user_seconds": round(ru.ru_utime, 3),
        "system_seconds": round(ru.ru_stime, 3),
        "peak_rss_bytes": int(maxrss_bytes),
        "peak_rss_mib": round(maxrss_bytes / (1024.0 * 1024.0), 1),
    }


def _run_checked_bytes(cmd, cwd, env, work_dir, step_name, timeout, coordinator=None):
    out_path = work_dir / f"{step_name}.stdout"
    err_path = work_dir / f"{step_name}.stderr"
    coord = coordinator if coordinator is not None else _ProcessCoordinator()
    code, _, _ = coord.run_process(cmd, cwd, env, out_path, err_path, timeout=timeout)
    if code != 0:
        err_text = err_path.read_text(errors="replace")[-1200:]
        raise subprocess.CalledProcessError(code, cmd, output=out_path.read_bytes(), stderr=err_text)
    return out_path.read_bytes()


def smoke_test_emlf(emlf_bin, host_fmt, target_triple, work_dir, label, coordinator=None):
    smoke_dir = work_dir / "smoke" / label
    smoke_dir.mkdir(parents=True, exist_ok=True)
    smoke_tmp = smoke_dir / "tmp"
    smoke_tmp.mkdir(parents=True, exist_ok=True)
    base_env = dict(os.environ, TMPDIR=str(smoke_tmp))
    try:
        ident = _run_checked_bytes(
            [str(emlf_bin), "--implementation-identity"],
            smoke_dir,
            dict(base_env, MLF_SOURCE_CACHE_DIR=str(smoke_dir / "ident-queries")),
            smoke_dir,
            "ident",
            timeout=60,
            coordinator=coordinator,
        ).decode("utf-8", errors="replace").strip()
        require(ident == NATIVE_IDENTITY, f"{label}: unexpected identity {ident!r} (expected {NATIVE_IDENTITY!r})")
        expr_out = _run_checked_bytes(
            [str(emlf_bin), "--run", "--expr", "printInt (addInt 20 22)"],
            ROOT,
            dict(base_env, MLF_SOURCE_CACHE_DIR=str(smoke_dir / "expr-queries")),
            smoke_dir,
            "expr",
            timeout=60,
            coordinator=coordinator,
        )
        require(expr_out == b"42\n", f"{label}: --expr returned {expr_out!r}")
        obj = smoke_dir / "parts.o"
        emit_cmd = [str(emlf_bin), "--no-prelude", "--emit-object"]
        if target_triple:
            emit_cmd += ["--target", target_triple]
        emit_cmd += ["--object", str(obj), str(ROOT / "tests/ncg-effects/Parts.hs")]
        _run_checked_bytes(
            emit_cmd,
            smoke_dir,
            dict(base_env, PATH=str(smoke_dir / "no-tools"), MLF_SOURCE_CACHE_DIR=str(smoke_dir / "queries")),
            smoke_dir,
            "emit",
            timeout=120,
            coordinator=coordinator,
        )
        check_object_format(obj, host_fmt)
        return sha256_file(obj)
    finally:
        shutil.rmtree(smoke_dir, ignore_errors=True)


def load_stamp(cache_dir, key, label):
    stamp_path = cache_dir / key / "artifact.json"
    require(stamp_path.is_file(), f"{label}: missing artifact stamp {stamp_path}")
    stamp = json.loads(stamp_path.read_text())
    require(stamp.get("key") == key, f"{label}: stamp key mismatch at {stamp_path}")
    return stamp


def verify_scheduler_path(report, schedule, effective_jobs, label):
    scheds = report.get("scheduler", [])
    results = report.get("scheduler_results", [])
    require(len(scheds) == 1 and len(results) == 1,
            f"{label}: expected 1 scheduler & 1 scheduler_results row, got {len(scheds)}/{len(results)}")
    sched = scheds[0]
    res = results[0]
    inv_id = sched.get("invocation_id", "")
    require(bool(inv_id) and res.get("invocation_id") == inv_id,
            f"{label}: scheduler invocation_id mismatch")
    require(res.get("complete") is True and res.get("exit_code") == 0,
            f"{label}: scheduler_results not complete/zero: {res}")
    require(res.get("plan_digest") == sched.get("plan_digest"),
            f"{label}: plan_digest mismatch between scheduler and scheduler_results")
    plan_path = Path(sched["plan"])
    inv_dir = plan_path.parent
    require(plan_path.is_file(), f"{label}: missing scheduler plan {plan_path}")

    expected_ids = [j["id"] for j in sched.get("jobs", [])]
    tasks = res.get("tasks", [])
    actual_ids = [t["id"] for t in tasks]
    require(expected_ids and actual_ids == expected_ids,
            f"{label}: scheduler task IDs disagree with plan jobs")
    for task in tasks:
        require(task.get("state") == "succeeded" and task.get("exit_code") == 0,
                f"{label}: scheduler task failed: {task}")

    runner_result_path = inv_dir / "runner-result.json"
    require(runner_result_path.is_file(), f"{label}: missing {runner_result_path}")
    disk_res = json.loads(runner_result_path.read_text())
    require(disk_res == res, f"{label}: runner-result.json differs from build-report scheduler_results")

    dag_reports_path = inv_dir / "dag-reports.json"
    if schedule == "fused":
        require(res.get("jobs") == 1, f"{label}: fused execution expected jobs=1, got {res.get('jobs')}")
        require(dag_reports_path.is_file(),
                f"{label}: fused schedule did not enter executeFusedInCompiler (missing {dag_reports_path})")
        dag_reports = json.loads(dag_reports_path.read_text())
        require(isinstance(dag_reports, dict) and set(dag_reports.keys()) == set(expected_ids),
                f"{label}: dag-reports.json keys disagree with scheduled job IDs")
        for jid in expected_ids:
            job_rep_path = inv_dir / "jobs" / jid / "build-report.json"
            require(job_rep_path.is_file(), f"{label}: missing fused job report {job_rep_path}")
            require(json.loads(job_rep_path.read_text()) == dag_reports[jid],
                    f"{label}: dag-reports.json mismatch for job {jid}")
        exec_path = "fused-in-compiler-dag"
    else:
        require(not dag_reports_path.exists(),
                f"{label}: split schedule unexpectedly produced {dag_reports_path}")
        require(res.get("jobs") == effective_jobs,
                f"{label}: split execution expected jobs={effective_jobs}, got {res.get('jobs')}")
        exec_path = "split-external-runner"

    return {
        "execution_path": exec_path,
        "invocation_id": inv_id,
        "scheduled_jobs": len(expected_ids),
        "jobs": res.get("jobs"),
    }


def find_native_link_cmds(report):
    cmds = []
    for entry in report.get("commands", []):
        argv = entry.get("argv", [])
        if "-c" in argv or "-o" not in argv:
            continue
        out_idx = argv.index("-o") + 1
        if out_idx < len(argv) and (argv[out_idx].endswith("/program") or argv[out_idx].endswith("/program.exe")):
            cmds.append(argv)
    return cmds


def verify_build_provenance(
    report,
    cache_dir,
    out_bin,
    expected_compiler_sha,
    backend,
    override_map,
    host_fmt,
    label,
    expect_cold=False,
    expect_all_cached=False,
):
    is_direct_build = (backend == "mlf-ncg") or any(v == "mlf-ncg" for v in override_map.values())
    root_backend = override_map.get(ROOT_CRATE_ID, backend)

    builds = report.get("builds", [])
    require(bool(builds), f"{label}: empty builds list in build-report.json")
    for row in builds:
        require(isinstance(row.get("kind"), str) and isinstance(row.get("key"), str),
                f"{label}: malformed build row {row}")
        require(type(row.get("cached")) is bool,
                f"{label}: build row missing boolean cached field: {row}")
        if expect_cold:
            require(row["cached"] is False,
                    f"{label}: cold build had cached build row: {row}")
        if expect_all_cached:
            require(row["cached"] is True,
                    f"{label}: warm rerun had non-cached build row: {row}")

    commands = report.get("commands")
    require(isinstance(commands, list), f"{label}: build-report missing commands list")
    if expect_all_cached:
        require(commands == [],
                f"{label}: warm rerun executed commands: {len(commands)}")

    # 1. Verify all library crates from immutable cache stamps ("native crate library").
    lib_rows = [r for r in builds if r["kind"] == "native crate library"]
    require(len(lib_rows) == EXPECTED_CRATE_COUNT - 1,
            f"{label}: expected {EXPECTED_CRATE_COUNT - 1} native crate library rows, got {len(lib_rows)}")
    artifacts = {}
    for row in lib_rows:
        key = row["key"]
        stamp = load_stamp(cache_dir, key, label)
        inputs = stamp.get("inputs", {})
        files = stamp.get("files", {})
        cid = inputs.get("crate_id", "")
        require(bool(cid) and cid not in artifacts, f"{label}: missing/duplicate library crate_id in {key}")
        exp_be = override_map.get(cid, backend)
        require(inputs.get("target", {}).get("compiler", {}).get("sha256") == expected_compiler_sha,
                f"{label}: library {cid} producer compiler sha256 mismatch")
        require("unit.o" in files, f"{label}: library {cid} stamp missing unit.o")
        if exp_be == "mlf-ncg":
            require(inputs.get("codegen", {}).get("backend") == "mlf-ncg",
                    f"{label}: direct library {cid} inputs.codegen.backend != mlf-ncg")
            require("library.ll" not in files, f"{label}: direct library {cid} unexpectedly has library.ll")
        else:
            require("codegen" not in inputs, f"{label}: LLVM library {cid} unexpectedly has inputs.codegen")
            require("library.ll" in files, f"{label}: LLVM library {cid} missing library.ll")
        obj_path = cache_dir / key / "unit.o"
        require(obj_path.is_file(), f"{label}: missing library object {obj_path}")
        obj_sha = sha256_file(obj_path)
        require(obj_sha == files["unit.o"], f"{label}: library {cid} unit.o disk sha256 != stamp")
        check_object_format(obj_path, host_fmt)
        artifacts[cid] = {
            "backend": exp_be,
            "key": key,
            "path": str(obj_path),
            "sha256": obj_sha,
            "cached": row["cached"],
            "producer_sha256": expected_compiler_sha,
        }

    # 2. Verify root crate emission & object compilation chain.
    if root_backend == "mlf-ncg":
        emit_rows = [r for r in builds if r["kind"] == "MLF object emission"]
        require(len(emit_rows) == 1, f"{label}: expected 1 MLF object emission row, got {len(emit_rows)}")
        require(not [r for r in builds if r["kind"] in ("LLVM emission", "LLVM object")],
                f"{label}: direct root unexpectedly ran LLVM emission/object")
        emit_row = emit_rows[0]
        emit_key = emit_row["key"]
        emit_stamp = load_stamp(cache_dir, emit_key, label)
        require(emit_stamp.get("inputs", {}).get("compiler", {}).get("sha256") == expected_compiler_sha,
                f"{label}: root MLF object emission producer compiler sha256 mismatch")
        files = emit_stamp.get("files", {})
        require("program.o" in files and "program.ll" not in files,
                f"{label}: direct root files invalid: {sorted(files.keys())}")
        root_obj_path = cache_dir / emit_key / "program.o"
        require(root_obj_path.is_file(), f"{label}: missing root object {root_obj_path}")
        root_obj_sha = sha256_file(root_obj_path)
        require(root_obj_sha == files["program.o"], f"{label}: root program.o disk sha256 != stamp")
        check_object_format(root_obj_path, host_fmt)
        native_deps_path = cache_dir / emit_key / "native-dependencies.json"
        root_key = emit_key
        root_cached = emit_row["cached"]
        root_emit_cached = emit_row["cached"]
        root_ll_sha = None
    else:
        emit_rows = [r for r in builds if r["kind"] == "LLVM emission"]
        obj_rows = [r for r in builds if r["kind"] == "LLVM object"]
        require(len(emit_rows) == 1 and len(obj_rows) == 1,
                f"{label}: expected 1 LLVM emission + 1 LLVM object row, got {len(emit_rows)}/{len(obj_rows)}")
        require(not [r for r in builds if r["kind"] == "MLF object emission"],
                f"{label}: LLVM root unexpectedly ran MLF object emission")
        emit_row, obj_row = emit_rows[0], obj_rows[0]
        emit_stamp = load_stamp(cache_dir, emit_row["key"], label)
        require(emit_stamp.get("inputs", {}).get("compiler", {}).get("sha256") == expected_compiler_sha,
                f"{label}: root LLVM emission producer compiler sha256 mismatch")
        ll_sha = emit_stamp.get("files", {}).get("program.ll")
        require(bool(ll_sha), f"{label}: LLVM emission missing program.ll")
        ll_path = cache_dir / emit_row["key"] / "program.ll"
        require(ll_path.is_file() and sha256_file(ll_path) == ll_sha,
                f"{label}: root program.ll missing or sha256 mismatch")
        native_deps_path = cache_dir / emit_row["key"] / "native-dependencies.json"

        obj_stamp = load_stamp(cache_dir, obj_row["key"], label)
        require(obj_stamp.get("inputs", {}).get("llvm") == ll_sha,
                f"{label}: LLVM object inputs.llvm != LLVM emission program.ll sha256")
        root_obj_path = cache_dir / obj_row["key"] / "program.o"
        require(root_obj_path.is_file(), f"{label}: missing LLVM root object {root_obj_path}")
        root_obj_sha = sha256_file(root_obj_path)
        require(root_obj_sha == obj_stamp.get("files", {}).get("program.o"),
                f"{label}: LLVM root program.o disk sha256 != stamp")
        check_object_format(root_obj_path, host_fmt)
        root_key = obj_row["key"]
        root_cached = obj_row["cached"]
        root_emit_cached = emit_row["cached"]
        root_ll_sha = ll_sha

    artifacts[ROOT_CRATE_ID] = {
        "backend": root_backend,
        "key": root_key,
        "path": str(root_obj_path),
        "sha256": root_obj_sha,
        "cached": root_cached,
        "emit_cached": root_emit_cached,
        "producer_sha256": expected_compiler_sha,
        "llvm_sha256": root_ll_sha,
    }
    require(len(artifacts) == EXPECTED_CRATE_COUNT,
            f"{label}: expected {EXPECTED_CRATE_COUNT} total crates, got {len(artifacts)}")

    # 3. Verify native-dependencies.json and the "native link" stamp for the executable and all libraries.
    require(native_deps_path.is_file(), f"{label}: missing {native_deps_path}")
    inventory = json.loads(native_deps_path.read_text())
    dep_modes = inventory.get("dependency_modes", [])
    lib_cids = {c for c in artifacts if c != ROOT_CRATE_ID}
    native_dep_cids = set()
    for mode_row in dep_modes:
        dep = mode_row.get("dependency", "")
        mode = mode_row.get("mode", "")
        if dep.startswith("mlf:builtin-"):
            require(mode == "ir", f"{label}: unexpected builtin prelude mode: {mode_row}")
        else:
            require(mode == "native", f"{label}: dependency fell back out of native mode: {mode_row}")
            require(dep not in native_dep_cids, f"{label}: duplicate dependency_modes entry: {dep}")
            native_dep_cids.add(dep)
    require(native_dep_cids == lib_cids,
            f"{label}: native dependency_modes {sorted(native_dep_cids)} != library crates {sorted(lib_cids)}")
    inv_objects = inventory.get("objects", [])
    require(len(inv_objects) == EXPECTED_CRATE_COUNT - 1,
            f"{label}: expected {EXPECTED_CRATE_COUNT - 1} native_report objects, got {len(inv_objects)}")
    inv_map = {}
    for obj in inv_objects:
        cid = obj["dependency"]
        require(cid in artifacts and cid != ROOT_CRATE_ID and cid not in inv_map,
                f"{label}: unexpected/duplicate native_report dependency {cid}")
        require(Path(obj["path"]).resolve() == Path(artifacts[cid]["path"]).resolve(),
                f"{label}: native_report path mismatch for {cid}")
        require(obj["sha256"] == artifacts[cid]["sha256"],
                f"{label}: native_report sha256 mismatch for {cid}")
        inv_map[cid] = obj

    link_rows = [r for r in builds if r["kind"] == "native link"]
    require(len(link_rows) == 1, f"{label}: expected 1 native link build row, got {len(link_rows)}")
    link_row = link_rows[0]
    link_stamp = load_stamp(cache_dir, link_row["key"], label)
    link_inputs = link_stamp.get("inputs", {})
    root_input_key = "program-object" if root_backend == "mlf-ncg" else "llvm-object"
    other_input_key = "llvm-object" if root_backend == "mlf-ncg" else "program-object"
    require(link_inputs.get(root_input_key) == root_obj_sha and other_input_key not in link_inputs,
            f"{label}: native link {root_input_key} mismatch")
    link_crates = link_inputs.get("native-crates", [])
    require(link_crates == inv_objects,
            f"{label}: native link inputs.native-crates disagrees with native-dependencies.json objects")
    out_bin_sha = sha256_file(out_bin)
    require(link_stamp.get("files", {}).get("program") == out_bin_sha,
            f"{label}: native link stamp program sha256 != published binary")

    link_cmds = find_native_link_cmds(report)
    if link_row["cached"]:
        require(not link_cmds, f"{label}: cached native link unexpectedly executed clang link command")
    else:
        require(len(link_cmds) == 1, f"{label}: cold native link expected 1 clang link command, got {len(link_cmds)}")
        argv = link_cmds[0]
        prog_args = [Path(a).resolve() for a in argv if a.endswith("/program.o")]
        unit_args = {Path(a).resolve() for a in argv if a.endswith("/unit.o")}
        require(prog_args == [root_obj_path.resolve()],
                f"{label}: clang link program.o disagrees with root object")
        expected_units = {Path(artifacts[c]["path"]).resolve() for c in artifacts if c != ROOT_CRATE_ID}
        require(unit_args == expected_units,
                f"{label}: clang link unit.o set disagrees with the selected library objects")

    # 4. Cross-check report["codegen"] according to directBackend vs pure LLVM protocol.
    codegen = report.get("codegen", [])
    if is_direct_build:
        require(len(codegen) == EXPECTED_CRATE_COUNT,
                f"{label}: direct/mixed build expected {EXPECTED_CRATE_COUNT} codegen rows, got {len(codegen)}")
        seen_cids = set()
        for row in codegen:
            cid = row.get("crate_id", "")
            require(cid in artifacts and cid not in seen_cids,
                    f"{label}: missing/duplicate crate_id {cid!r} in report['codegen']")
            seen_cids.add(cid)
            require(type(row.get("cached")) is bool, f"{label}: codegen row {cid} missing bool cached")
            art = artifacts[cid]
            require(row.get("backend") == art["backend"],
                    f"{label}: codegen backend mismatch for {cid}")
            require(row.get("key") == art["key"],
                    f"{label}: codegen key mismatch for {cid}: {row.get('key')} != {art['key']}")
            require(Path(row["object"]["path"]).resolve() == Path(art["path"]).resolve(),
                    f"{label}: codegen object path mismatch for {cid}")
            require(row["object"]["sha256"] == art["sha256"],
                    f"{label}: codegen object sha256 mismatch for {cid}")
            if cid != ROOT_CRATE_ID or root_backend == "mlf-ncg":
                require(row.get("producer", {}).get("sha256") == expected_compiler_sha,
                        f"{label}: codegen producer sha256 mismatch for {cid}")
        require(seen_cids == set(artifacts.keys()), f"{label}: codegen crate IDs incomplete")
    else:
        require(len(codegen) == 1,
                f"{label}: pure LLVM build expected 1 root codegen row, got {len(codegen)}")
        require(Path(codegen[0].get("native_report", "")).resolve() == native_deps_path.resolve(),
                f"{label}: pure LLVM codegen native_report disagrees with LLVM emission artifact")

    return {
        "artifacts": artifacts,
        "command_count": len(commands),
        "link_key": link_row["key"],
        "link_cached": link_row["cached"],
        "binary_sha256": out_bin_sha,
    }


def build_emlf(
    mlfpkg,
    compiler,
    clang,
    runtime,
    runner,
    build_dir,
    cache_dir,
    backend,
    schedule,
    split_jobs,
    host_fmt,
    log_dir,
    label,
    overrides=None,
    expect_cold=False,
    expect_all_cached=False,
    scratch_dir=None,
    coordinator=None,
):
    if build_dir.exists():
        shutil.rmtree(build_dir)
    build_dir.mkdir(parents=True, exist_ok=True)
    if expect_cold:
        require(not cache_dir.exists() or not any(cache_dir.iterdir()),
                f"{label}: cold stage requires an empty cache directory: {cache_dir}")
    cache_dir.mkdir(parents=True, exist_ok=True)

    isolated_scratch = scratch_dir if scratch_dir is not None else (build_dir.parent / f".{build_dir.name}-{label}-scratch")
    if isolated_scratch.exists():
        shutil.rmtree(isolated_scratch)
    source_cache_dir = isolated_scratch / "source-cache"
    tmp_dir = isolated_scratch / "tmp"
    source_cache_dir.mkdir(parents=True, exist_ok=True)
    tmp_dir.mkdir(parents=True, exist_ok=True)

    effective_jobs = 1 if schedule == "fused" else int(split_jobs)
    expected_compiler_sha = sha256_file(compiler)
    cmd = [
        str(mlfpkg),
        "--manifest", str(ROOT / "mlf.toml"),
        "--compiler", str(compiler),
        "--clang", str(clang),
        "--runtime", str(runtime),
        "--build-dir", str(build_dir),
        "--cache-dir", str(cache_dir),
        "--jobs", str(effective_jobs),
        "--locked",
        f"--backend={backend}",
    ]
    # Omitting --timeout on fused lets Package/Scheduler.hs enter executeFusedInCompiler
    # (limit == 1 && !supervisedTimeout); workflow step timeout still bounds wall clock.
    if schedule != "fused":
        cmd += ["--timeout", "1800"]
    for crate_id, crate_backend in (overrides or []):
        cmd += ["--backend-crate", f"{crate_id}={crate_backend}"]
    cmd += [
        "build",
        "--target", "emlf",
        "--crate-layout", "multi",
        "--link-mode", "native",
        "--schedule", schedule,
    ]
    env = dict(
        os.environ,
        MLF_BUILD_RUNNER=str(runner),
        MLF_SOURCE_CACHE_DIR=str(source_cache_dir),
        TMPDIR=str(tmp_dir),
    )
    env.pop("MLF_NCG_PROFILE", None)
    try:
        metrics = run_measured(cmd, ROOT, env, log_dir, label, coordinator=coordinator)
    finally:
        if scratch_dir is None:
            shutil.rmtree(isolated_scratch, ignore_errors=True)

    report_path = build_dir / "build-report.json"
    require(report_path.is_file(), f"{label}: missing build-report.json")
    report = json.loads(report_path.read_text())
    require(report.get("complete") is True, f"{label}: build-report not complete")
    require(report["toolchain"]["backend"] == backend,
            f"{label}: expected toolchain backend {backend}, got {report['toolchain']['backend']}")
    require(report["toolchain"]["compiler"]["sha256"] == expected_compiler_sha,
            f"{label}: toolchain.compiler.sha256 != {expected_compiler_sha}")

    sched_info = verify_scheduler_path(report, schedule, effective_jobs, label)

    out_bin = build_dir / "bin/emlf"
    require(out_bin.is_file(), f"{label}: missing output binary {out_bin}")

    override_map = dict(overrides or [])
    prov = verify_build_provenance(
        report, cache_dir, out_bin, expected_compiler_sha, backend, override_map,
        host_fmt, label, expect_cold=expect_cold, expect_all_cached=expect_all_cached,
    )

    if backend == "mlf-ncg" and not overrides:
        ll_files = list(build_dir.rglob("*.ll"))
        if expect_cold:
            ll_files += list(cache_dir.rglob("*.ll"))
        require(not ll_files, f"{label}: pure mlf-ncg build emitted LLVM IR files: {ll_files[:5]}")
    elif backend == "llvm" and not overrides and expect_cold:
        ll_files = list(cache_dir.rglob("*.ll"))
        require(len(ll_files) >= EXPECTED_CRATE_COUNT,
                f"{label}: pure cold LLVM build expected >= {EXPECTED_CRATE_COUNT} .ll files, found {len(ll_files)}")

    return {
        "label": label,
        "backend": backend,
        "schedule": schedule,
        "effective_jobs": effective_jobs,
        "scheduler": sched_info,
        "compiler_sha256": expected_compiler_sha,
        "overrides": override_map,
        "metrics": metrics,
        "command_count": prov["command_count"],
        "link_key": prov["link_key"],
        "link_cached": prov["link_cached"],
        "binary_path": str(out_bin),
        "binary_sha256": prov["binary_sha256"],
        "binary_bytes": out_bin.stat().st_size,
        "artifacts": prov["artifacts"],
        "crate_objects_sha256": {cid: a["sha256"] for cid, a in prov["artifacts"].items()},
    }


def atomic_write_text(path, text):
    tmp = path.with_name(f".{path.name}.{os.getpid()}.{threading.get_ident()}.tmp")
    try:
        tmp.write_text(text)
        tmp.replace(path)
    except BaseException:
        tmp.unlink(missing_ok=True)
        raise


def write_stage_receipt(stages_dir, name, payload):
    stages_dir.mkdir(parents=True, exist_ok=True)
    compact = dict(payload)
    compact.pop("binary_path", None)
    compact.pop("kept_binary", None)
    atomic_write_text(stages_dir / f"{name}.json", json.dumps(compact, indent=2) + "\n")


def save_report(work, report):
    atomic_write_text(work / "report.json", json.dumps(report, indent=2) + "\n")
    atomic_write_text(work / "summary.md", render_summary(report))


def publish_complete_report(work, report, coordinator):
    """Commit complete=True at a single atomic commit point that never contradicts signal exit."""
    final_report = dict(report, complete=True)
    report_text = json.dumps(final_report, indent=2) + "\n"
    summary_text = render_summary(final_report)
    report_path = work / "report.json"
    summary_path = work / "summary.md"
    suffix = f"{os.getpid()}.{threading.get_ident()}.tmp"
    report_tmp = work / f".report.json.{suffix}"
    summary_tmp = work / f".summary.md.{suffix}"
    committed = False
    try:
        summary_tmp.write_text(summary_text)
        report_tmp.write_text(report_text)
        has_sigmask = hasattr(signal, "pthread_sigmask")
        sigs = {signal.SIGINT, signal.SIGTERM}
        if has_sigmask:
            signal.pthread_sigmask(signal.SIG_BLOCK, sigs)
        try:
            if coordinator.is_cancelled():
                raise _CancelledError("cancelled before publishing completion")
            summary_tmp.replace(summary_path)
            report_tmp.replace(report_path)
            committed = True
            report["complete"] = True
        finally:
            if has_sigmask:
                signal.pthread_sigmask(signal.SIG_UNBLOCK, sigs)
    except BaseException:
        summary_tmp.unlink(missing_ok=True)
        report_tmp.unlink(missing_ok=True)
        if committed:
            report["complete"] = False
            save_report(work, report)
        raise

    if coordinator.is_cancelled():
        report["complete"] = False
        save_report(work, report)
        raise _CancelledError("cancelled during completion commit")
    return summary_text


def select_m3_cases(crate_ids, mode):
    require(mode in ("pr", "full"), f"unsupported M3/M4 mode: {mode!r}")
    require(len(crate_ids) == EXPECTED_CRATE_COUNT,
            f"expected {EXPECTED_CRATE_COUNT} crates, got {len(crate_ids)}: {crate_ids}")
    require(ROOT_CRATE_ID in crate_ids, f"missing root crate {ROOT_CRATE_ID} in {crate_ids}")

    if mode == "full":
        cases = []
        for direction, default_be, override_be in (
            ("llvm-with-1-ncg", "llvm", "mlf-ncg"),
            ("ncg-with-1-llvm", "mlf-ncg", "llvm"),
        ):
            for idx, cid in enumerate(crate_ids):
                cases.append({
                    "label": f"m3-{direction}-{idx:02d}",
                    "direction": direction,
                    "default_backend": default_be,
                    "overrides": [(cid, override_be)],
                    "warm": idx in (0, 2),
                })
    else:
        def unique_by_prefix(prefix):
            matches = [cid for cid in crate_ids if cid.startswith(prefix)]
            require(len(matches) == 1, f"expected 1 crate matching {prefix!r}, got {matches}")
            return matches[0]

        bottom_crate = unique_by_prefix("mlf-foundation/")
        mid_crate = unique_by_prefix("mlf-llvm/")
        top_crate = ROOT_CRATE_ID
        lib_crates = [cid for cid in crate_ids if cid != ROOT_CRATE_ID]
        checkerboard = [(cid, "llvm") for i, cid in enumerate(lib_crates) if i % 2 == 1]
        if bottom_crate not in dict(checkerboard):
            checkerboard = [(cid, "llvm") for i, cid in enumerate(lib_crates) if i % 2 == 0]
        cases = [
            {
                "label": "m3-pr-00-bottom-ncg-in-llvm",
                "direction": "llvm-with-1-ncg",
                "default_backend": "llvm",
                "overrides": [(bottom_crate, "mlf-ncg")],
                "warm": True,
            },
            {
                "label": "m3-pr-01-mid-llvm-in-ncg",
                "direction": "ncg-with-1-llvm",
                "default_backend": "mlf-ncg",
                "overrides": [(mid_crate, "llvm")],
                "warm": True,
            },
            {
                "label": "m3-pr-02-top-llvm-in-ncg",
                "direction": "ncg-with-1-llvm",
                "default_backend": "mlf-ncg",
                "overrides": [(top_crate, "llvm")],
                "warm": False,
            },
            {
                "label": "m3-pr-03-checkerboard",
                "direction": "alternating-checkerboard",
                "default_backend": "mlf-ncg",
                "overrides": checkerboard,
                "warm": False,
            },
        ]

    seen_vectors = set()
    covered_ncg = set()
    covered_llvm = set()
    for case in cases:
        override_map = dict(case["overrides"])
        vector = tuple((cid, override_map.get(cid, case["default_backend"])) for cid in crate_ids)
        backends_used = {be for _, be in vector}
        require(backends_used == {"llvm", "mlf-ncg"},
                f"{case['label']}: mixed case must exercise both backends, got {backends_used}")
        require(vector not in seen_vectors, f"{case['label']}: duplicate backend assignment vector")
        seen_vectors.add(vector)
        for cid, be in vector:
            (covered_ncg if be == "mlf-ncg" else covered_llvm).add(cid)
    require(covered_ncg == set(crate_ids) and covered_llvm == set(crate_ids),
            f"mode {mode!r} did not cover both backends for all crates")
    return cases


def _run_chains_wave(chains, max_workers, coordinator, on_stage_ready=None):
    """Execute independent M4 stage chains with fail-fast cancellation and safe thread teardown."""
    if max_workers <= 1 or len(chains) <= 1:
        def direct_emit(key, stage_record):
            if on_stage_ready is not None:
                on_stage_ready(key, stage_record)

        return [fn(direct_emit) for _, fn in chains]

    stage_queue = queue.Queue()
    results = [None] * len(chains)
    errors = [None] * len(chains)
    started = []
    start_error = None
    callback_error = None
    callbacks_enabled = True

    def drain_stages():
        nonlocal callback_error, callbacks_enabled
        if on_stage_ready is None or not callbacks_enabled:
            return
        while callbacks_enabled:
            try:
                key, stage_record = stage_queue.get_nowait()
            except queue.Empty:
                break
            try:
                on_stage_ready(key, stage_record)
            except BaseException as exc:
                if callback_error is None:
                    callback_error = exc
                callbacks_enabled = False
                coordinator.cancel()
                break

    def worker(idx, fn):
        def emit(key, stage_record):
            stage_queue.put((key, stage_record))

        try:
            results[idx] = fn(emit)
        except BaseException as exc:
            errors[idx] = exc
            coordinator.cancel()

    try:
        try:
            for idx, (name, fn) in enumerate(chains):
                t = threading.Thread(target=worker, args=(idx, fn), name=f"m4-{name}")
                t.start()
                started.append(t)
        except BaseException as exc:
            start_error = exc
            coordinator.cancel()

        while any(t.is_alive() for t in started):
            for t in started:
                if t.is_alive():
                    t.join(timeout=0.05)
            drain_stages()
        drain_stages()
    except BaseException as exc:
        if callback_error is None:
            callback_error = exc
        callbacks_enabled = False
        coordinator.cancel()
    finally:
        # Unconditional join-only teardown: no I/O or callbacks here so every started thread exits.
        if any(t.is_alive() for t in started):
            coordinator.cancel()
        for t in started:
            while t.is_alive():
                t.join(timeout=0.05)

    if start_error is not None:
        raise start_error
    if callback_error is not None:
        raise callback_error
    real_errors = [err for err in errors if err is not None and not isinstance(err, _CancelledError)]
    if real_errors:
        raise real_errors[0]
    cancelled_errors = [err for err in errors if err is not None]
    if cancelled_errors:
        raise cancelled_errors[0]
    if coordinator.is_cancelled():
        raise _CancelledError("cancelled during M4 wave")
    return results


def _ordered_m4_stages(stage_map):
    ordered = {}
    for key in CANONICAL_M4_STAGES:
        if key in stage_map:
            ordered[key] = stage_map[key]
    for key, value in stage_map.items():
        if key not in ordered:
            ordered[key] = value
    return ordered


def run_m4(work, args, host_fmt, target_triple, report, m3_cache=None, m4_workers=1, coordinator=None):
    coord = coordinator if coordinator is not None else _ProcessCoordinator()
    print(f"=== M4 ({args.mode}, m4_workers={m4_workers}): Cold self-host fixed point (S1 == S2) ===", flush=True)
    m4_dir = work / "m4"
    stages_dir = work / "stages"
    log_dir = work / "logs"
    stages = {}
    parts_ref = None
    print_lock = threading.Lock()
    report["m4"] = {"mode": args.mode, "fixed_point": {}, "stages": stages}
    save_report(work, report)

    def execute_stage(key, compiler, backend, schedule, keep_bin=False, cache_override=None):
        sdir = m4_dir / key
        bdir = sdir / "build"
        cdir = cache_override if cache_override is not None else (sdir / "cache")
        scratch = sdir / "scratch"
        res = build_emlf(
            args.mlfpkg, compiler, args.clang, args.runtime, args.runner,
            bdir, cdir, backend, schedule, args.jobs,
            host_fmt, log_dir, f"m4-{key}",
            expect_cold=True,
            scratch_dir=scratch,
            coordinator=coord,
        )
        parts_sha = smoke_test_emlf(
            Path(res["binary_path"]), host_fmt, target_triple, work, f"m4-{key}", coordinator=coord
        )
        res["parts_object_sha256"] = parts_sha
        kept_bin = None
        if keep_bin:
            kept_bin = m4_dir / f"{key}.emlf"
            shutil.copy2(res["binary_path"], kept_bin)
            res["kept_binary"] = str(kept_bin)
        shutil.rmtree(sdir, ignore_errors=True)
        m = res["metrics"]
        with print_lock:
            print(
                f"  STAGE {key:15s} | {backend:7s} {schedule:5s} ({res['scheduler']['execution_path']}) "
                f"| wall={m['wall_seconds']:6.2f}s | peak_rss={m['peak_rss_mib']:6.1f} MiB "
                f"| bin={res['binary_sha256'][:12]}",
                flush=True,
            )
        stage_record = {k: v for k, v in res.items() if k not in ("binary_path", "kept_binary")}
        return stage_record, kept_bin

    def record_stage_main(key, stage_record):
        stages[key] = stage_record
        ordered = _ordered_m4_stages(stages)
        stages.clear()
        stages.update(ordered)
        write_stage_receipt(stages_dir, f"m4-{key}", stages[key])
        save_report(work, report)

    def verify_parts_ref(keys):
        nonlocal parts_ref
        for key in keys:
            parts_sha = stages[key]["parts_object_sha256"]
            if parts_ref is None:
                parts_ref = parts_sha
            else:
                require(parts_sha == parts_ref, f"m4-{key}: Parts.o sha {parts_sha} != {parts_ref}")

    def chain_ncg_split(emit):
        s1_rec, s1_bin = execute_stage(
            "ncg_split_s1", args.emlf, "mlf-ncg", "split",
            keep_bin=True, cache_override=m3_cache,
        )
        try:
            emit("ncg_split_s1", s1_rec)
            s2_rec, _ = execute_stage("ncg_split_s2", s1_bin, "mlf-ncg", "split")
        finally:
            if s1_bin is not None:
                s1_bin.unlink(missing_ok=True)
        emit("ncg_split_s2", s2_rec)
        return ("ncg_split_s1", "ncg_split_s2")

    def chain_ncg_fused(emit):
        s1_rec, s1_bin = execute_stage("ncg_fused_s1", args.emlf, "mlf-ncg", "fused", keep_bin=True)
        try:
            emit("ncg_fused_s1", s1_rec)
            s2_rec, _ = execute_stage("ncg_fused_s2", s1_bin, "mlf-ncg", "fused")
        finally:
            if s1_bin is not None:
                s1_bin.unlink(missing_ok=True)
        emit("ncg_fused_s2", s2_rec)
        return ("ncg_fused_s1", "ncg_fused_s2")

    # 1 & 2. NCG split (S0 -> S1 -> S2) || NCG fused (S0 -> S1 -> S2), physically isolated.
    _run_chains_wave(
        [("ncg_split", chain_ncg_split), ("ncg_fused", chain_ncg_fused)],
        m4_workers,
        coord,
        on_stage_ready=record_stage_main,
    )
    verify_parts_ref(("ncg_split_s1", "ncg_split_s2", "ncg_fused_s1", "ncg_fused_s2"))

    require(stages["ncg_split_s2"]["compiler_sha256"] == stages["ncg_split_s1"]["binary_sha256"],
            "M4 ncg_split S2 compiler_sha256 != S1 binary_sha256")
    require(
        stages["ncg_split_s1"]["crate_objects_sha256"] == stages["ncg_split_s2"]["crate_objects_sha256"],
        "M4 ncg_split fixed-point failure: crate .o hashes differ between S1 and S2",
    )
    require(
        stages["ncg_split_s1"]["binary_sha256"] == stages["ncg_split_s2"]["binary_sha256"],
        f"M4 ncg_split fixed-point failure: binary S1 {stages['ncg_split_s1']['binary_sha256']} "
        f"!= S2 {stages['ncg_split_s2']['binary_sha256']}",
    )
    print(f"  FIXED-POINT VERIFIED (native_split): S1 == S2 == {stages['ncg_split_s2']['binary_sha256']} (all {EXPECTED_CRATE_COUNT} crates identical)", flush=True)

    require(stages["ncg_fused_s2"]["compiler_sha256"] == stages["ncg_fused_s1"]["binary_sha256"],
            "M4 ncg_fused S2 compiler_sha256 != S1 binary_sha256")
    require(
        stages["ncg_fused_s1"]["crate_objects_sha256"] == stages["ncg_fused_s2"]["crate_objects_sha256"],
        "M4 ncg_fused fixed-point failure: crate .o hashes differ between S1 and S2",
    )
    require(
        stages["ncg_fused_s1"]["binary_sha256"] == stages["ncg_fused_s2"]["binary_sha256"],
        f"M4 ncg_fused fixed-point failure: binary S1 {stages['ncg_fused_s1']['binary_sha256']} "
        f"!= S2 {stages['ncg_fused_s2']['binary_sha256']}",
    )
    require(
        stages["ncg_split_s2"]["crate_objects_sha256"] == stages["ncg_fused_s2"]["crate_objects_sha256"],
        "M4 cross-schedule mismatch: ncg_split_s2 crate .o != ncg_fused_s2 crate .o",
    )
    require(
        stages["ncg_split_s2"]["binary_sha256"] == stages["ncg_fused_s2"]["binary_sha256"],
        "M4 cross-schedule mismatch: ncg_split_s2 binary != ncg_fused_s2 binary",
    )
    print(f"  FIXED-POINT VERIFIED (native_fused): S1 == S2 == split == {stages['ncg_fused_s2']['binary_sha256']} (all {EXPECTED_CRATE_COUNT} crates identical)", flush=True)

    # 3. LLVM controls on the exact same machine in full mode (each with a fresh empty cache):
    #    split L1 || fused (L1 -> L2 self-host fixed point).
    #    PR mode skips redundant pure-LLVM M4 stages (covered by llvm-control + nightly full).
    llvm_fixed_point = None
    llvm_binary_sha = None
    if args.mode == "full":
        def chain_llvm_split(emit):
            l1_rec, _ = execute_stage("llvm_split_s1", args.emlf, "llvm", "split")
            emit("llvm_split_s1", l1_rec)
            return ("llvm_split_s1",)

        def chain_llvm_fused(emit):
            l1_rec, l1_bin = execute_stage("llvm_fused_s1", args.emlf, "llvm", "fused", keep_bin=True)
            try:
                emit("llvm_fused_s1", l1_rec)
                l2_rec, _ = execute_stage("llvm_fused_s2", l1_bin, "llvm", "fused")
            finally:
                if l1_bin is not None:
                    l1_bin.unlink(missing_ok=True)
            emit("llvm_fused_s2", l2_rec)
            return ("llvm_fused_s1", "llvm_fused_s2")

        _run_chains_wave(
            [("llvm_split", chain_llvm_split), ("llvm_fused", chain_llvm_fused)],
            m4_workers,
            coord,
            on_stage_ready=record_stage_main,
        )
        verify_parts_ref(("llvm_split_s1", "llvm_fused_s1", "llvm_fused_s2"))

        require(stages["llvm_fused_s2"]["compiler_sha256"] == stages["llvm_fused_s1"]["binary_sha256"],
                "M4 llvm_fused L2 compiler_sha256 != L1 binary_sha256")
        require(
            stages["llvm_fused_s1"]["crate_objects_sha256"] == stages["llvm_fused_s2"]["crate_objects_sha256"]
            and stages["llvm_fused_s1"]["binary_sha256"] == stages["llvm_fused_s2"]["binary_sha256"],
            "LLVM fused self-host L1 != L2",
        )
        llvm_fixed_point = True
        llvm_binary_sha = stages["llvm_fused_s2"]["binary_sha256"]
        print(f"  FIXED-POINT VERIFIED (llvm_fused): L1 == L2 == {llvm_binary_sha} (all {EXPECTED_CRATE_COUNT} crates identical)", flush=True)

    report["m4"] = {
        "mode": args.mode,
        "fixed_point": {
            "ncg_split_s1_eq_s2": True,
            "ncg_fused_s1_eq_s2": True,
            "ncg_split_eq_fused": True,
            "ncg_binary_sha256": stages["ncg_fused_s2"]["binary_sha256"],
            "llvm_fused_l1_eq_l2": llvm_fixed_point,
            "llvm_binary_sha256": llvm_binary_sha,
        },
        "reference_parts_object_sha256": parts_ref,
        "crate_ids": sorted(stages["ncg_split_s1"]["crate_objects_sha256"].keys()),
        "stages": _ordered_m4_stages(stages),
    }
    save_report(work, report)
    return report["m4"]


def run_m3(work, args, host_fmt, target_triple, report, m3_cache, seed_m4=None, coordinator=None):
    coord = coordinator if coordinator is not None else _ProcessCoordinator()
    print(f"=== M3 ({args.mode}): {EXPECTED_CRATE_COUNT}-crate bidirectional mixed linking ===", flush=True)
    m3_dir = work / "m3"
    stages_dir = work / "stages"
    log_dir = work / "logs"

    base_llvm = build_emlf(
        args.mlfpkg, args.emlf, args.clang, args.runtime, args.runner,
        m3_dir / "base-llvm", m3_cache, "llvm", "split", args.jobs,
        host_fmt, log_dir, "m3-base-llvm",
        coordinator=coord,
    )
    parts_llvm = smoke_test_emlf(Path(base_llvm["binary_path"]), host_fmt, target_triple, work, "m3-base-llvm", coordinator=coord)
    shutil.rmtree(m3_dir / "base-llvm", ignore_errors=True)
    pure_llvm_arts = base_llvm["artifacts"]
    pure_llvm_bin = base_llvm["binary_sha256"]

    if seed_m4 is not None:
        parts_ref = seed_m4["reference_parts_object_sha256"]
        require(parts_llvm == parts_ref, f"m3-base-llvm Parts.o mismatch: {parts_llvm} != {parts_ref}")
        pure_ncg_arts = seed_m4["stages"]["ncg_split_s1"]["artifacts"]
        pure_ncg_bin = seed_m4["stages"]["ncg_split_s1"]["binary_sha256"]
        if "llvm_split_s1" in seed_m4["stages"]:
            require(
                {c: a["sha256"] for c, a in pure_llvm_arts.items()}
                == seed_m4["stages"]["llvm_split_s1"]["crate_objects_sha256"],
                "m3-base-llvm crate objects disagree with M4 llvm_split_s1",
            )
        print(f"M3 cache ready (reused M4 NCG split cache + verified LLVM split cache); "
              f"reference Parts.o sha256={parts_ref}", flush=True)
    else:
        parts_ref = parts_llvm
        base_ncg = build_emlf(
            args.mlfpkg, args.emlf, args.clang, args.runtime, args.runner,
            m3_dir / "base-ncg", m3_cache, "mlf-ncg", "split", args.jobs,
            host_fmt, log_dir, "m3-base-ncg",
            coordinator=coord,
        )
        parts_ncg = smoke_test_emlf(Path(base_ncg["binary_path"]), host_fmt, target_triple, work, "m3-base-ncg", coordinator=coord)
        require(parts_ncg == parts_ref, f"m3-base-ncg Parts.o mismatch: {parts_ncg} != {parts_ref}")
        shutil.rmtree(m3_dir / "base-ncg", ignore_errors=True)
        pure_ncg_arts = base_ncg["artifacts"]
        pure_ncg_bin = base_ncg["binary_sha256"]
        print(f"M3 base caches populated ({len(pure_ncg_arts)} crates); reference Parts.o sha256={parts_ref}", flush=True)

    crate_ids = sorted(pure_ncg_arts.keys())
    require(len(crate_ids) == EXPECTED_CRATE_COUNT and set(crate_ids) == set(pure_llvm_arts.keys()),
            f"crate inventory mismatch: ncg={crate_ids} llvm={sorted(pure_llvm_arts.keys())}")
    for cid in crate_ids:
        require(pure_ncg_arts[cid]["sha256"] != pure_llvm_arts[cid]["sha256"],
                f"pure NCG and pure LLVM produced identical object for {cid}: {pure_ncg_arts[cid]['sha256']}")
        require(pure_ncg_arts[cid]["key"] != pure_llvm_arts[cid]["key"],
                f"pure NCG and pure LLVM cache key collision for {cid}")
    require(pure_ncg_bin != pure_llvm_bin, "pure NCG and pure LLVM produced identical emlf binary")

    cases = select_m3_cases(crate_ids, args.mode)
    expected_warm = sum(1 for c in cases if c["warm"])
    seen_lib_keys = {
        a["key"]
        for arts in (pure_ncg_arts, pure_llvm_arts)
        for c, a in arts.items()
        if c != ROOT_CRATE_ID
    }
    seen_binaries = {pure_ncg_bin, pure_llvm_bin}

    results = []
    warm_reruns = []
    report["m3"] = {
        "mode": args.mode,
        "crate_ids": crate_ids,
        "reference_parts_object_sha256": parts_ref,
        "pure_ncg_binary_sha256": pure_ncg_bin,
        "pure_llvm_binary_sha256": pure_llvm_bin,
        "expected_combinations": len(cases),
        "expected_warm_reruns": expected_warm,
        "combinations_verified": 0,
        "cases": results,
        "warm_reruns": warm_reruns,
    }

    for case_idx, case in enumerate(cases):
        label = case["label"]
        direction = case["direction"]
        default_be = case["default_backend"]
        overrides = case["overrides"]
        override_map = dict(overrides)
        root_be = override_map.get(ROOT_CRATE_ID, default_be)
        has_diff_lib = any(override_map.get(c, default_be) != root_be for c in crate_ids if c != ROOT_CRATE_ID)
        bdir = m3_dir / label
        res = build_emlf(
            args.mlfpkg, args.emlf, args.clang, args.runtime, args.runner,
            bdir, m3_cache, default_be, "split", args.jobs,
            host_fmt, log_dir, label,
            overrides=overrides,
            coordinator=coord,
        )
        require(set(res["artifacts"].keys()) == set(crate_ids),
                f"{label}: artifact crate set disagrees with target {EXPECTED_CRATE_COUNT} crates")
        require(res["link_cached"] is False,
                f"{label}: first build of unique mixed link unexpectedly skipped link")
        # Cross-verify every actually linked crate object against the two pure baselines.
        rebuilt_crates = []
        for k in crate_ids:
            exp_be = override_map.get(k, default_be)
            pure = pure_ncg_arts[k] if exp_be == "mlf-ncg" else pure_llvm_arts[k]
            got = res["artifacts"][k]
            require(got["backend"] == exp_be, f"{label}: backend mismatch for {k}")
            require(got["sha256"] == pure["sha256"],
                    f"{label} ({override_map}): linked object for {k} ({exp_be}) "
                    f"got {got['sha256']} != expected {pure['sha256']}")
            if k != ROOT_CRATE_ID:
                if got["key"] == pure["key"]:
                    require(got["cached"] is True and Path(got["path"]).resolve() == Path(pure["path"]).resolve(),
                            f"{label}: unchanged library {k} did not reuse expected cache artifact")
                elif got["key"] in seen_lib_keys:
                    require(got["cached"] is True,
                            f"{label}: previously built library key for {k} did not hit cache")
                else:
                    require(got["cached"] is False,
                            f"{label}: library {k} changed key without rebuilding")
                    seen_lib_keys.add(got["key"])
                    rebuilt_crates.append(k)
            else:
                # Switching any library changes root's dependency-artifacts key, so root
                # emission misses outer cache while producing identical object bytes.
                if has_diff_lib or got["key"] != pure["key"]:
                    require(got["emit_cached"] is False,
                            f"{label}: root emission unexpectedly reported cached on changed dependency key")
                    rebuilt_crates.append(k)
        require(res["binary_sha256"] not in seen_binaries,
                f"{label}: mixed binary hash unexpectedly matched a baseline or earlier combination")
        seen_binaries.add(res["binary_sha256"])
        parts_sha = smoke_test_emlf(Path(res["binary_path"]), host_fmt, target_triple, work, label, coordinator=coord)
        require(parts_sha == parts_ref,
                f"{label} ({override_map}): Parts.o sha {parts_sha} != {parts_ref}")
        cached_libs = sum(1 for k in crate_ids if k != ROOT_CRATE_ID and res["artifacts"][k]["cached"])
        override_desc = (f"{overrides[0][0]}={overrides[0][1]}"
                         if len(overrides) == 1 else f"{len(overrides)} crates={overrides[0][1]}")
        print(
            f"  PASS {direction} [{case_idx+1:2d}/{len(cases)}] {override_desc} "
            f"({res['metrics']['wall_seconds']:.2f}s, cached_libs={cached_libs}/{EXPECTED_CRATE_COUNT - 1}, "
            f"root_emit_cached={res['artifacts'][ROOT_CRATE_ID]['emit_cached']}, bin={res['binary_sha256'][:12]})",
            flush=True,
        )
        case_record = {
            "label": label,
            "direction": direction,
            "default_backend": default_be,
            "root_backend": root_be,
            "overrides": override_map,
            "cached_libraries": cached_libs,
            "root_emit_cached": res["artifacts"][ROOT_CRATE_ID]["emit_cached"],
            "rebuilt_crates": rebuilt_crates,
            "link_key": res["link_key"],
            "wall_seconds": res["metrics"]["wall_seconds"],
            "binary_sha256": res["binary_sha256"],
            "parts_object_sha256": parts_sha,
            "linked_objects": {
                k: {
                    "backend": res["artifacts"][k]["backend"],
                    "key": res["artifacts"][k]["key"],
                    "sha256": res["artifacts"][k]["sha256"],
                    "cached": res["artifacts"][k]["cached"],
                }
                for k in crate_ids
            },
        }
        if len(overrides) == 1:
            case_record["override_crate"] = overrides[0][0]
            case_record["override_backend"] = overrides[0][1]
        results.append(case_record)
        write_stage_receipt(stages_dir, label, case_record)
        shutil.rmtree(bdir, ignore_errors=True)

        if case["warm"]:
            warm_label = f"{label}-warm"
            warm_dir = m3_dir / warm_label
            warm = build_emlf(
                args.mlfpkg, args.emlf, args.clang, args.runtime, args.runner,
                warm_dir, m3_cache, default_be, "split", args.jobs,
                host_fmt, log_dir, warm_label,
                overrides=overrides,
                expect_all_cached=True,
                coordinator=coord,
            )
            require(warm["link_key"] == res["link_key"] and warm["binary_sha256"] == res["binary_sha256"],
                    f"{warm_label}: warm rerun link_key/binary_sha256 differed from initial mixed build")
            require(warm["command_count"] == 0,
                    f"{warm_label}: warm rerun expected command_count=0, got {warm['command_count']}")
            require(warm["artifacts"][ROOT_CRATE_ID]["backend"] == root_be,
                    f"{warm_label}: warm rerun root_backend differed from initial mixed build")
            print(
                f"  PASS {warm_label} (100% cached rerun, 0 commands, root={root_be}, bin={warm['binary_sha256'][:12]})",
                flush=True,
            )
            warm_record = {
                "label": warm_label,
                "source_label": label,
                "direction": direction,
                "root_backend": root_be,
                "command_count": warm["command_count"],
                "overrides": override_map,
                "link_key": warm["link_key"],
                "binary_sha256": warm["binary_sha256"],
                "wall_seconds": warm["metrics"]["wall_seconds"],
            }
            if len(overrides) == 1:
                warm_record["override_crate"] = overrides[0][0]
                warm_record["override_backend"] = overrides[0][1]
            warm_reruns.append(warm_record)
            write_stage_receipt(stages_dir, warm_label, warm_record)
            shutil.rmtree(warm_dir, ignore_errors=True)

        report["m3"]["combinations_verified"] = len(results)
        save_report(work, report)

    shutil.rmtree(m3_cache, ignore_errors=True)
    print(f"M3 ({args.mode}) PASSED: all {len(results)} bidirectional {EXPECTED_CRATE_COUNT}-crate mixed-link combinations + "
          f"{len(warm_reruns)} warm reruns verified", flush=True)
    return report["m3"]


def read_host_info(args, m4_workers):
    clang_ver = subprocess.check_output([str(args.clang), "--version"], text=True).splitlines()[0]
    clang_triple = subprocess.check_output([str(args.clang), "-dumpmachine"], text=True).strip()
    seed_id = subprocess.check_output([str(args.emlf), "--implementation-identity"], text=True).strip()
    require(seed_id == GHC_IDENTITY,
            f"seed compiler identity must be {GHC_IDENTITY!r}, got {seed_id!r}")
    pkg_id = subprocess.check_output([str(args.mlfpkg), "--implementation-identity"], text=True).strip()
    ghc_version = None
    if args.ghc_receipt and args.ghc_receipt.is_file():
        r = json.loads(args.ghc_receipt.read_text())
        ghc_info = r.get("ghc")
        if isinstance(ghc_info, dict) and isinstance(ghc_info.get("version"), str):
            ghc_version = ghc_info["version"]
    return {
        "system": platform.system(),
        "machine": platform.machine(),
        "release": platform.release(),
        "cpu_count": os.cpu_count(),
        "available_cpus": available_cpu_count(),
        "split_jobs": int(args.jobs),
        "fused_jobs": 1,
        "m4_workers": int(m4_workers),
        "m4_workers_explicit": args.m4_workers is not None,
        "gc_free_space_divisor": os.environ.get("GC_FREE_SPACE_DIVISOR", ""),
        "clang_version": clang_ver,
        "clang_triple": clang_triple,
        "seed_compiler_identity": seed_id,
        "seed_compiler_sha256": sha256_file(args.emlf),
        "manager_identity": pkg_id,
        "ghc_version": ghc_version,
    }


def render_summary(report):
    host = report["host"]
    mode = report.get("mode", "full")
    worker_note = (
        f"{host.get('m4_workers', 1)} (explicit)"
        if host.get("m4_workers_explicit")
        else f"{host.get('m4_workers', 1)} (auto)"
    )
    lines = [
        f"## M3 & M4 Native Multi-Crate Verification Summary (`--mode {mode}`)",
        "",
        f"- **Host**: `{host['system']} {host['machine']}` ({host['cpu_count']} CPUs / {host.get('available_cpus', host['cpu_count'])} available, split `--jobs {host['split_jobs']}`, fused `--jobs {host['fused_jobs']}` without `--timeout`, M4 chains `{worker_note}`, `GC_FREE_SPACE_DIVISOR={host['gc_free_space_divisor'] or 'default'}`)",
        f"- **Clang**: `{host['clang_version']}` (`{host['clang_triple']}`)",
        f"- **Seed**: `{host['seed_compiler_identity']}` (`{host['seed_compiler_sha256'][:12]}`)",
    ]
    if host.get("ghc_version"):
        lines.append(f"- **GHC**: `{host['ghc_version']}` (from `shared-ghc/receipt.json`)")
    m3 = report.get("m3")
    if m3 and m3.get("combinations_verified"):
        expected_combos = m3.get("expected_combinations", 2 * len(m3["crate_ids"]))
        lines.append(
            f"- **M3 bidirectional mixed linking (`{m3.get('mode', mode)}`)**: PASS ({m3['combinations_verified']}/{expected_combos} combinations + "
            f"{len(m3.get('warm_reruns', []))} warm reruns across {len(m3['crate_ids'])} crates; "
            f"1+{len(m3['crate_ids']) - 1} link inputs & pure baselines verified; identical `Parts.o` `{m3['reference_parts_object_sha256'][:12]}`)"
        )
    m4 = report.get("m4")
    if m4 and m4.get("stages"):
        fp = m4.get("fixed_point") or {}
        if fp.get("ncg_split_eq_fused"):
            llvm_note = (
                f"`llvm_fused L1 == L2 == {fp['llvm_binary_sha256']}`"
                if fp.get("llvm_fused_l1_eq_l2")
                else "pure LLVM M4 stages skipped in `pr` mode"
            )
            lines.append(
                f"- **M4 fixed point (`S1 == S2`)**: PASS (`native_split == native_fused == {fp['ncg_binary_sha256']}`; {llvm_note})"
            )
        lines += [
            "",
            "| Stage | Seed -> Output | Backend | Schedule | Execution Path | Wall (s) | Peak RSS (MiB) | Binary (MiB) | SHA-256 (12) |",
            "|---|---|---|---|---|---:|---:|---:|---|",
        ]
        labels = [
            ("ncg_split_s1", "GHC -> S1"),
            ("ncg_split_s2", "S1(NCG) -> S2"),
            ("ncg_fused_s1", "GHC -> S1"),
            ("ncg_fused_s2", "S1(NCG) -> S2"),
            ("llvm_split_s1", "GHC -> L1"),
            ("llvm_fused_s1", "GHC -> L1"),
            ("llvm_fused_s2", "L1(LLVM) -> L2"),
        ]
        for key, flow in labels:
            st = m4["stages"].get(key)
            if not st:
                continue
            m = st["metrics"]
            size_mib = st["binary_bytes"] / (1024.0 * 1024.0)
            lines.append(
                f"| `{key}` | {flow} | `{st['backend']}` | `{st['schedule']}` | "
                f"`{st['scheduler']['execution_path']}` | "
                f"{m['wall_seconds']:.2f} | {m['peak_rss_mib']:.1f} | {size_mib:.2f} | `{st['binary_sha256'][:12]}` |"
            )
    return "\n".join(lines) + "\n"


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--emlf", type=Path, required=True)
    parser.add_argument("--mlfpkg", type=Path, required=True)
    parser.add_argument("--runner", type=Path, required=True)
    parser.add_argument("--runtime", type=Path, default=ROOT / "runtime/mlf_runtime.c")
    parser.add_argument("--clang", type=Path, default=Path(shutil.which("clang") or "/usr/bin/clang"))
    parser.add_argument("--jobs", type=int, default=2)
    parser.add_argument("--m4-workers", type=int, choices=(1, 2), default=None,
                        help="Concurrent M4 chains (1=serial, 2=split||fused; default auto within CPU budget)")
    parser.add_argument("--mode", choices=("pr", "full"), default="full")
    parser.add_argument("--ghc-receipt", type=Path)
    parser.add_argument("--output", type=Path)
    parser.add_argument("--skip-m3", action="store_true")
    parser.add_argument("--skip-m4", action="store_true")
    args = parser.parse_args(argv)

    m4_workers = resolve_m4_workers(args.jobs, args.m4_workers)

    args.emlf = args.emlf.resolve()
    args.mlfpkg = args.mlfpkg.resolve()
    args.runner = args.runner.resolve()
    args.runtime = args.runtime.resolve()
    args.clang = args.clang.resolve()
    if args.ghc_receipt:
        args.ghc_receipt = args.ghc_receipt.resolve()

    host_fmt, target_triple = host_spec()
    host_info = read_host_info(args, m4_workers)
    coordinator = _ProcessCoordinator()

    def execute(work):
        report = {"complete": False, "mode": args.mode, "host": host_info, "m3": None, "m4": None}
        save_report(work, report)
        m3_cache = work / "m3" / "cache"
        previous_handlers = _install_signal_handlers(coordinator)
        try:
            if not args.skip_m4:
                run_m4(
                    work, args, host_fmt, target_triple, report,
                    m3_cache=m3_cache if not args.skip_m3 else None,
                    m4_workers=m4_workers,
                    coordinator=coordinator,
                )
            if not args.skip_m3:
                run_m3(
                    work, args, host_fmt, target_triple, report,
                    m3_cache=m3_cache,
                    seed_m4=report["m4"],
                    coordinator=coordinator,
                )
            summary_text = publish_complete_report(work, report, coordinator)
            print("\n" + summary_text, flush=True)
        except _CancelledError:
            if report.get("complete"):
                report["complete"] = False
                save_report(work, report)
            sig = coordinator.signal_received
            if sig is not None:
                raise SystemExit(128 + int(sig))
            raise
        finally:
            _restore_signal_handlers(previous_handlers)
        sig = coordinator.signal_received
        if sig is not None:
            if report.get("complete"):
                report["complete"] = False
                save_report(work, report)
            raise SystemExit(128 + int(sig))

    if args.output:
        args.output.mkdir(parents=True, exist_ok=True)
        execute(args.output.resolve())
    else:
        with tempfile.TemporaryDirectory(prefix="ncg-m3-m4-") as tmp:
            execute(Path(tmp))


if __name__ == "__main__":
    main()
