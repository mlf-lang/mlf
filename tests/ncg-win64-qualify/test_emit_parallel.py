#!/usr/bin/env python3
"""Unit controls for parallel Win64 NCG bundle emission, determinism, C-object isolation, and PGID reaping."""
from __future__ import annotations

import importlib.util
import json
import os
from pathlib import Path
import shutil
import signal
import subprocess
import sys
import tempfile
import threading
import time
import unittest
from unittest.mock import patch

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
spec = importlib.util.spec_from_file_location("ncg_win64_qualify_run", HERE / "run.py")
if spec is None or spec.loader is None:
    raise RuntimeError("failed to load tests/ncg-win64-qualify/run.py")
win64 = importlib.util.module_from_spec(spec)
spec.loader.exec_module(win64)


def make_valid_profile_stderr(object_bytes: int, ms: int = 10) -> str:
    stats = {
        "force_prepared_ms": ms, "workers_ms": ms, "low_ms": ms,
        "specialize_ms": ms, "verify_ms": ms, "select_ms": ms,
        "allocate_ms": ms, "registers_ms": ms, "encode_ms": ms,
        "statics_ms": ms, "object_ms": ms,
        "functions": 1, "blocks": 2, "low_ops": 10, "physical_ops": 12,
        "spill_stores": 0, "reloads": 0, "max_frame_bytes": 16,
        "statics": 1, "object_bytes": object_bytes,
    }
    return (
        f"MLF_NCG_PHASE {json.dumps({'prepare_ms': ms})}\n"
        f"MLF_NCG_PROFILE {json.dumps(stats)}\n"
        f"MLF_NCG_PHASE {json.dumps({'write_ms': ms})}\n"
    )


def wait_pids_gone(test_case: unittest.TestCase, pids: dict[str, int], timeout: float = 3.0) -> None:
    deadline = time.monotonic() + timeout
    for role, pid in pids.items():
        while time.monotonic() < deadline:
            try:
                os.kill(pid, 0)
            except ProcessLookupError:
                break
            time.sleep(0.02)
        with test_case.assertRaises(ProcessLookupError, msg=f"{role} pid {pid} leaked"):
            os.kill(pid, 0)


def make_term_ignoring_grandchild_script(*, close_stdio: bool, leader_exit_code: int | None) -> str:
    """Return a Python script whose grandchild confirms SIGTERM is ignored before signalling readiness."""
    close_code = (
        "import os\n"
        "for fd in (0, 1, 2):\n"
        "    try: os.close(fd)\n"
        "    except OSError: pass\n"
    ) if close_stdio else ""
    grand_code = (
        "import json, os, pathlib, signal, sys, time\n"
        "signal.signal(signal.SIGTERM, signal.SIG_IGN)\n"
        + close_code +
        "pathlib.Path(sys.argv[1]).write_text(json.dumps({'child': int(sys.argv[2]), 'grand': os.getpid()}))\n"
        "time.sleep(60)\n"
    )
    if leader_exit_code is not None:
        leader_tail = (
            "deadline = time.monotonic() + 5.0\n"
            "while not pathlib.Path(sys.argv[1]).is_file() and time.monotonic() < deadline:\n"
            "    time.sleep(0.01)\n"
            f"raise SystemExit({leader_exit_code})\n"
        )
    else:
        leader_tail = "time.sleep(60)\n"
    return (
        "import os, pathlib, subprocess, sys, time\n"
        f"grand_code = {grand_code!r}\n"
        "subprocess.Popen([sys.executable, '-c', grand_code, sys.argv[1], str(os.getpid())])\n"
        + leader_tail
    )


class JobsAndProfileControls(unittest.TestCase):
    def test_default_jobs_and_resolve_jobs_bounds(self):
        for cpus, expected in ((1, 1), (2, 2), (3, 3), (4, 4), (10, 4)):
            with self.subTest(cpus=cpus):
                self.assertEqual(win64.default_jobs(cpus), expected)
        for bad_cpus in (0, -1, True, "4"):
            with self.subTest(bad_cpus=bad_cpus), self.assertRaises(ValueError):
                win64.default_jobs(bad_cpus)
        for valid in (1, 2, 4, 8):
            with self.subTest(valid=valid):
                self.assertEqual(win64.resolve_jobs(valid), valid)
        for bad in (0, -1, 9, True, False, "2"):
            with self.subTest(bad=bad), self.assertRaises(ValueError):
                win64.resolve_jobs(bad)

    def test_available_cpu_count_prefers_affinity_and_falls_back(self):
        with patch.object(win64.os, "sched_getaffinity", return_value={0, 1, 2}, create=True):
            self.assertEqual(win64.available_cpu_count(), 3)
            self.assertEqual(win64.default_jobs(), 3)
        with patch.object(win64.os, "sched_getaffinity", side_effect=OSError("unsupported"), create=True), \
             patch.object(win64.os, "cpu_count", return_value=12):
            self.assertEqual(win64.available_cpu_count(), 12)
            self.assertEqual(win64.default_jobs(), 4)
        with patch.object(win64.os, "sched_getaffinity", side_effect=OSError("unsupported"), create=True), \
             patch.object(win64.os, "cpu_count", return_value=None):
            self.assertEqual(win64.available_cpu_count(), 1)
            self.assertEqual(win64.default_jobs(), 1)

    def test_validate_ncg_profile_stderr_strict_three_row_contract(self):
        raw_a, counts_a = win64.validate_ncg_profile_stderr(
            make_valid_profile_stderr(512, ms=12), rel="compiler/emlf.obj", expected_object_bytes=512,
        )
        raw_b, counts_b = win64.validate_ncg_profile_stderr(
            make_valid_profile_stderr(512, ms=999), rel="compiler/emlf.obj", expected_object_bytes=512,
        )
        self.assertEqual(len(raw_a), 3)
        self.assertEqual(counts_a, counts_b)
        self.assertEqual(list(counts_a.keys()), list(win64.NCG_PROFILE_COUNT_KEYS))
        self.assertFalse(any(k.endswith("_ms") for k in counts_a))

        valid = make_valid_profile_stderr(512, ms=10)
        lines = valid.splitlines()
        bad_cases = [
            # Missing write_ms row (2 rows only)
            "\n".join(lines[:2]) + "\n",
            # Missing MLF_NCG_PROFILE row (only prepare + object_bytes fake)
            'MLF_NCG_PHASE {"prepare_ms":1}\nMLF_NCG_PHASE {"object_bytes":512}\n',
            # Swapped prepare / write order
            "\n".join([lines[2], lines[1], lines[0]]) + "\n",
            # Wrong tag on row 1 (MLF_NCG_PHASE instead of MLF_NCG_PROFILE)
            "\n".join([lines[0], lines[1].replace("MLF_NCG_PROFILE ", "MLF_NCG_PHASE "), lines[2]]) + "\n",
            # Missing required key
            "\n".join([lines[0], lines[1].replace('"encode_ms": 10, ', ""), lines[2]]) + "\n",
            # Duplicate JSON key
            'MLF_NCG_PHASE {"prepare_ms":1,"prepare_ms":2}\n' + lines[1] + "\n" + lines[2] + "\n",
            # Negative timing
            'MLF_NCG_PHASE {"prepare_ms":-1}\n' + lines[1] + "\n" + lines[2] + "\n",
            # Boolean value
            'MLF_NCG_PHASE {"prepare_ms":true}\n' + lines[1] + "\n" + lines[2] + "\n",
            # object_bytes mismatch
            make_valid_profile_stderr(999, ms=10),
            # functions > blocks
            "\n".join([lines[0], lines[1].replace('"functions": 1', '"functions": 5'), lines[2]]) + "\n",
        ]
        for idx, bad_stderr in enumerate(bad_cases):
            with self.subTest(case=idx), self.assertRaises(AssertionError):
                win64.validate_ncg_profile_stderr(bad_stderr, rel="compiler/emlf.obj", expected_object_bytes=512)


class RuntimeErrorControls(unittest.TestCase):
    def test_masked_product_errors_compare_both_paths_once(self):
        calls = []

        def run(cmd, **kwargs):
            _, case, path = cmd
            calls.append((case, path))
            return subprocess.CompletedProcess(cmd, 1, b"", b"Runtime: expected integer\n")

        with patch.object(win64.subprocess, "run", side_effect=run):
            codes = win64.check_runtime_errors(Path("runtime.exe"), {})
        self.assertEqual(len(codes), len(win64.RUNTIME_ERROR_CASES))
        for case in ("masked-left-error", "masked-right-error"):
            self.assertEqual(codes.get(case), 1, case)
            for path in ("oracle", "direct"):
                self.assertEqual(calls.count((case, path)), 1)

    def test_masked_product_rejects_changed_force_order(self):
        def run(cmd, **kwargs):
            error = b"Runtime: expected integer\n" if cmd[-1] == "oracle" else b"Runtime: busy thunk\n"
            return subprocess.CompletedProcess(cmd, 1, b"", error)

        with (
            patch.object(win64, "RUNTIME_ERROR_CASES", ("masked-left-error",)),
            patch.object(win64.subprocess, "run", side_effect=run),
        ):
            with self.assertRaisesRegex(AssertionError, "masked-left-error"):
                win64.check_runtime_errors(Path("runtime.exe"), {})


class FixtureSymbolControls(unittest.TestCase):
    def test_private_state_workers_are_distinct_local_text_definitions(self):
        def check(symbols):
            with patch.object(win64, "parse_coff64_symbols", return_value=symbols):
                win64.check_fixture_symbols("ncg-effects/State.o", b"")

        worker = ("mlf.st.worker.0", 1, 3)
        parts = [(f"mlf.st.parts.{i}", 1, 3) for i in range(3)]
        check([worker, *parts])
        for symbols in (
            parts,
            [worker, *parts[:2], parts[0]],
            [worker, *parts[:2], ("mlf.parts.2", 1, 3)],
            [worker, *parts, ("mlf.st.parts.3", 1, 2)],
            [worker, *parts, ("mlf.st.parts.3", 2, 3)],
            [worker, *parts, ("mlf.st.parts.3", 0, 2)],
        ):
            with self.subTest(symbols=symbols), self.assertRaises(AssertionError):
                check(symbols)


class ParallelDagAndReapingControls(unittest.TestCase):
    def test_lpt_priority_dependency_order_and_true_concurrency(self):
        order: list[str] = []
        tracker1 = win64._ProcessTracker()
        tasks = [
            {"id": "small", "weight": 10, "fn": lambda: order.append("small")},
            {"id": "heavy", "weight": 100, "fn": lambda: order.append("heavy")},
            {"id": "dep", "weight": 500, "deps": ("heavy",), "fn": lambda: order.append("dep")},
            {"id": "mid", "weight": 50, "fn": lambda: order.append("mid")},
        ]
        win64.run_dag_tasks(tasks, 1, tracker1)
        self.assertEqual(order, ["heavy", "dep", "mid", "small"])

        barrier = threading.Barrier(3, timeout=5.0)
        tracker4 = win64._ProcessTracker()
        overlap_tasks = [
            {"id": f"w-{i}", "weight": 100 - i, "fn": (lambda: barrier.wait())}
            for i in range(3)
        ]
        win64.run_dag_tasks(overlap_tasks, 4, tracker4)

    def test_heavy_slot_accounting_caps_peak_concurrent_heavy_tasks(self):
        lock = threading.Lock()
        active_heavy = 0
        peak_heavy = 0

        def run_heavy():
            nonlocal active_heavy, peak_heavy
            with lock:
                active_heavy += 1
                peak_heavy = max(peak_heavy, active_heavy)
            time.sleep(0.05)
            with lock:
                active_heavy -= 1

        tracker = win64._ProcessTracker()
        heavy_tasks = [
            {"id": f"heavy-{i}", "weight": 100 - i, "slots": 2, "fn": run_heavy}
            for i in range(4)
        ]
        win64.run_dag_tasks(heavy_tasks, 4, tracker)
        self.assertEqual(peak_heavy, 2)

        peak_heavy = 0
        win64.run_dag_tasks(heavy_tasks[:2], 1, win64._ProcessTracker())
        self.assertEqual(peak_heavy, 1)

        for bad_slots in (0, -1, True, "2"):
            with self.subTest(bad_slots=bad_slots), self.assertRaises(ValueError):
                win64.run_dag_tasks([{"id": "bad", "weight": 1, "slots": bad_slots, "fn": lambda: None}],
                                    4, win64._ProcessTracker())

    def test_invalid_dag_graphs_fail_closed(self):
        tracker = win64._ProcessTracker()
        with self.assertRaises(AssertionError):
            win64.run_dag_tasks([{"id": "a", "weight": 1, "fn": lambda: None},
                                 {"id": "a", "weight": 2, "fn": lambda: None}], 2, tracker)
        with self.assertRaises(AssertionError):
            win64.run_dag_tasks([{"id": "a", "weight": 1, "deps": ("missing",), "fn": lambda: None}], 2, tracker)
        with self.assertRaises(RuntimeError):
            win64.run_dag_tasks([
                {"id": "a", "weight": 1, "deps": ("b",), "fn": lambda: None},
                {"id": "b", "weight": 1, "deps": ("a",), "fn": lambda: None},
            ], 2, tracker)

    @unittest.skipUnless(os.name == "posix", "POSIX process group reaping tests")
    def test_sigterm_ignoring_grandchild_reaped_holding_and_closing_stdio(self):
        for close_stdio in (False, True):
            with self.subTest(close_stdio=close_stdio), tempfile.TemporaryDirectory(prefix="win64-reap-") as tmp:
                pid_file = Path(tmp) / "pids.json"
                tracker = win64._ProcessTracker()
                script = make_term_ignoring_grandchild_script(close_stdio=close_stdio, leader_exit_code=None)

                def slow_sibling():
                    tracker.run([sys.executable, "-c", script, str(pid_file)], timeout=60)

                def failing_sibling():
                    deadline = time.monotonic() + 5.0
                    while not pid_file.is_file() and time.monotonic() < deadline:
                        time.sleep(0.02)
                    self.assertTrue(pid_file.is_file(), "grandchild did not confirm SIGTERM ignore in time")
                    raise RuntimeError(f"injected sibling failure close_stdio={close_stdio}")

                t0 = time.monotonic()
                with self.assertRaisesRegex(RuntimeError, f"injected sibling failure close_stdio={close_stdio}"):
                    win64.run_dag_tasks([
                        {"id": "slow", "weight": 200, "fn": slow_sibling},
                        {"id": "fail", "weight": 100, "fn": failing_sibling},
                    ], 2, tracker)
                elapsed = time.monotonic() - t0
                self.assertLess(elapsed, 5.0, f"cleanup took too long ({elapsed:.2f}s)")
                wait_pids_gone(self, json.loads(pid_file.read_text(encoding="utf-8")))

    @unittest.skipUnless(os.name == "posix", "POSIX process group reaping test")
    def test_failing_leader_exiting_early_still_reaps_term_ignoring_grandchild(self):
        with tempfile.TemporaryDirectory(prefix="win64-early-exit-") as tmp:
            pid_file = Path(tmp) / "pids.json"
            tracker = win64._ProcessTracker()
            script = make_term_ignoring_grandchild_script(close_stdio=False, leader_exit_code=7)

            t0 = time.monotonic()
            with self.assertRaises(subprocess.CalledProcessError) as ctx:
                win64.run_dag_tasks([
                    {"id": "fail-early", "weight": 100,
                     "fn": lambda: tracker.run([sys.executable, "-c", script, str(pid_file)], timeout=60)},
                ], 2, tracker)
            self.assertEqual(ctx.exception.returncode, 7)
            self.assertLess(time.monotonic() - t0, 5.0)
            wait_pids_gone(self, json.loads(pid_file.read_text(encoding="utf-8")))

    @unittest.skipUnless(os.name == "posix", "POSIX process group reaping test")
    def test_timeout_and_signal_cancel_reap_term_ignoring_grandchild_boundedly(self):
        # 1. Timeout with pipe-holding SIGTERM-ignoring grandchild (require readiness before timeout).
        with tempfile.TemporaryDirectory(prefix="win64-timeout-") as tmp:
            pid_file = Path(tmp) / "pids.json"
            tracker = win64._ProcessTracker()
            script = make_term_ignoring_grandchild_script(close_stdio=False, leader_exit_code=None)
            t0 = time.monotonic()
            with self.assertRaises(subprocess.TimeoutExpired):
                tracker.run([sys.executable, "-c", script, str(pid_file)], timeout=1.5)
            self.assertLess(time.monotonic() - t0, 5.0)
            self.assertTrue(pid_file.is_file(), "grandchild must reach SIGTERM-ignoring ready state before timeout")
            wait_pids_gone(self, json.loads(pid_file.read_text(encoding="utf-8")))

        # 2. SIGTERM to coordinator while worker has a SIGTERM-ignoring grandchild.
        with tempfile.TemporaryDirectory(prefix="win64-sigterm-") as tmp:
            pid_file = Path(tmp) / "pids.json"
            tracker = win64._ProcessTracker()
            script = make_term_ignoring_grandchild_script(close_stdio=False, leader_exit_code=None)
            before_term = signal.getsignal(signal.SIGTERM)

            def send_sigterm_when_ready():
                deadline = time.monotonic() + 5.0
                while not pid_file.is_file() and time.monotonic() < deadline:
                    time.sleep(0.02)
                if pid_file.is_file():
                    os.kill(os.getpid(), signal.SIGTERM)

            sender = threading.Thread(target=send_sigterm_when_ready, daemon=True)
            sender.start()
            t0 = time.monotonic()
            with self.assertRaisesRegex(KeyboardInterrupt, "cancelled by signal"):
                win64.run_dag_tasks([
                    {"id": "slow", "weight": 100,
                     "fn": lambda: tracker.run([sys.executable, "-c", script, str(pid_file)], timeout=60)},
                ], 2, tracker)
            sender.join(timeout=2.0)
            self.assertEqual(signal.getsignal(signal.SIGTERM), before_term)
            self.assertLess(time.monotonic() - t0, 5.0)
            self.assertTrue(pid_file.is_file())
            wait_pids_gone(self, json.loads(pid_file.read_text(encoding="utf-8")))

    def test_emit_bundle_jobs_1_vs_jobs_4_byte_identical_and_single_c_support_producer(self):
        """Mocked 22-object emission verifies canonical manifest parity AND pre-compiled C support objects."""
        with tempfile.TemporaryDirectory(prefix="win64-det-") as tmp:
            tmp_path = Path(tmp)
            fake_emlf = tmp_path / "emlf"
            fake_emlf.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
            fake_commit = "a" * 40

            def fake_audit(rel, obj, objdump, readobj, llvm_nm, **kwargs):
                data = obj.read_bytes()
                return {
                    "sha256": win64.sha256_file(obj),
                    "functions": 1,
                    "instructions": 1,
                    "decoded_text_bytes": len(data),
                    "rel32": 0,
                    "addr64": 0,
                    "chkstk_calls": 1 if kwargs.get("expect_chkstk") else 0,
                    "local_parts": kwargs.get("expect_local_parts", 0),
                    "bytes": len(data),
                    "symbols": 1,
                    "string_table_bytes": 4,
                    "total_relocs": 0,
                    "rel32_zero_checked": 0,
                    "sections": {".text": {"raw_size": len(data), "relocs": 0, "overflow": False, "reloc_types": {}}},
                }

            def run_emit(jobs: int, *, inject_failure: bool = False):
                out_dir = tmp_path / f"bundle-j{jobs}-{'fail' if inject_failure else 'ok'}"
                counter_lock = threading.Lock()
                timing_counter = [10 * jobs]
                c_compile_cmds: list[list[str]] = []
                ghc_make_cmds: list[list[str]] = []

                def next_ms() -> int:
                    with counter_lock:
                        timing_counter[0] += 7
                        return timing_counter[0]

                def fake_tracker_run(self_tracker, cmd, **kwargs):
                    cmd_s = [str(c) for c in cmd]
                    env = kwargs.get("env") or {}
                    cwd = Path(kwargs["cwd"]) if kwargs.get("cwd") else tmp_path
                    if "-c" in cmd_s and "--make" not in cmd_s:
                        with counter_lock:
                            c_compile_cmds.append(cmd_s)
                        obj_out = Path(cmd_s[cmd_s.index("-o") + 1])
                        obj_out.write_bytes(b"precompiled-c-obj")
                        return subprocess.CompletedProcess(cmd, 0, "", "")
                    if "--make" in cmd_s:
                        with counter_lock:
                            ghc_make_cmds.append(cmd_s)
                        host_out = Path(cmd_s[cmd_s.index("-o") + 1])
                        host_out.write_bytes(b"host-bin")
                        return subprocess.CompletedProcess(cmd, 0, "", "")
                    if cmd_s[0].endswith("gen") or cmd_s[0].endswith("gen.exe") or "--run" in cmd_s:
                        task_name = cwd.parent.name
                        mapping = {
                            "task-ncg-machine": ["generated.o"],
                            "task-ncg-runtime": ["runtime.o"],
                            "task-ncg-curry": ["workers.o"],
                            "task-ncg-entry": ["fused.o", "provider.o", "consumer.o", "root.o"],
                        }
                        for fname in mapping[task_name]:
                            (cwd / fname).write_bytes(f"obj:{task_name}:{fname}".encode())
                        return subprocess.CompletedProcess(cmd, 0, "", "")
                    if "--emit-object" in cmd_s:
                        obj_path = Path(cmd_s[cmd_s.index("--object") + 1])
                        src_path = Path(cmd_s[-1])
                        if inject_failure and src_path.name == "Wide.hs":
                            raise RuntimeError("injected emit failure on Wide.hs")
                        payload = f"emit:{src_path.parent.name}/{src_path.name}".encode()
                        if jobs > 1:
                            time.sleep(0.01 if "Emlf" in src_path.name else 0.001)
                        obj_path.write_bytes(payload)
                        stderr = make_valid_profile_stderr(len(payload), ms=next_ms()) if env.get("MLF_NCG_PROFILE") == "1" else ""
                        return subprocess.CompletedProcess(cmd, 0, "", stderr)
                    raise AssertionError(f"unexpected command: {cmd_s}")

                args = type("Args", (), {
                    "bundle": out_dir,
                    "emlf": fake_emlf,
                    "ghc": "ghc",
                    "objdump": "/bin/true",
                    "readobj": "/bin/true",
                    "nm": "/bin/true",
                    "with_compiler": True,
                    "compiler_only": False,
                    "skip_seed_parity": False,
                    "allow_partial": False,
                    "expected_emlf_identity": win64.GHC_EMLF_IDENTITY,
                    "jobs": jobs,
                })()

                orig_sub_run = subprocess.run

                def fake_id_run(cmd, **kwargs):
                    if "--implementation-identity" in [str(c) for c in cmd]:
                        return subprocess.CompletedProcess(cmd, 0, win64.GHC_EMLF_IDENTITY + "\n", "")
                    return orig_sub_run(cmd, **kwargs)

                with patch.object(win64, "git_head_commit", return_value=fake_commit), \
                     patch.object(win64, "audit_coff64", side_effect=fake_audit), \
                     patch.object(win64._ProcessTracker, "run", fake_tracker_run), \
                     patch.object(win64.subprocess, "run", side_effect=fake_id_run):
                    win64.emit_bundle(args)
                return out_dir, c_compile_cmds, ghc_make_cmds

            b1, c1, g1 = run_emit(1)
            b4, c4, g4 = run_emit(4)
            # Single C support producer: exactly 2 `ghc -c` calls into c-support/, zero .c paths in concurrent ghc --make.
            for c_cmds, g_cmds in ((c1, g1), (c4, g4)):
                self.assertEqual(len(c_cmds), 2)
                c_outputs = [cmd[cmd.index("-o") + 1] for cmd in c_cmds]
                self.assertTrue(all("c-support" in p and p.endswith(".o") for p in c_outputs))
                self.assertEqual(len(set(c_outputs)), 2)
                self.assertEqual(len(g_cmds), 4)
                for cmd in g_cmds:
                    self.assertFalse(any(tok.endswith(".c") for tok in cmd), f"raw .c passed to ghc --make: {cmd}")
                    for obj in c_outputs:
                        self.assertIn(obj, cmd)

            self.assertEqual((b1 / "manifest.json").read_bytes(), (b4 / "manifest.json").read_bytes())
            self.assertEqual((b1 / "manifest.sha256").read_bytes(), (b4 / "manifest.sha256").read_bytes())
            manifest = json.loads((b4 / "manifest.json").read_text(encoding="utf-8"))
            self.assertEqual(list(manifest["objects"].keys()), list(win64.OFFICIAL_22_OBJECTS))
            for rel in win64.OFFICIAL_22_OBJECTS:
                self.assertEqual((b1 / rel).read_bytes(), (b4 / rel).read_bytes())
            timings = json.loads((b4 / "profile-timings.json").read_text(encoding="utf-8"))
            self.assertEqual(list(timings.keys()), ["compiler/emlf.obj", "compiler/mlfpkg.obj"])

            # Failure during emit_bundle preserves first error and leaves no manifest.json / manifest.sha256.
            fail_dir = tmp_path / "bundle-j4-fail"
            with self.assertRaisesRegex(RuntimeError, "injected emit failure on Wide.hs"):
                run_emit(4, inject_failure=True)
            self.assertFalse((fail_dir / "manifest.json").exists())
            self.assertFalse((fail_dir / "manifest.sha256").exists())

    @unittest.skipUnless(os.name == "posix", "POSIX process group reaping test")
    def test_emit_bundle_sigterm_during_c_support_precompile_reaps_term_ignoring_grandchild(self):
        """SIGTERM sent only to the coordinator during `ghc -c` pre-compile must reap leader + SIGTERM-ignoring grandchild."""
        for jobs in (1, 4):
            with self.subTest(jobs=jobs), tempfile.TemporaryDirectory(prefix=f"win64-csup-term-j{jobs}-") as tmp:
                tmp_path = Path(tmp)
                bundle_dir = tmp_path / "bundle"
                pid_file = tmp_path / "c_support_pids.json"
                fake_emlf = tmp_path / "fake-emlf"
                fake_emlf.write_text(
                    f"#!{sys.executable}\n"
                    "import sys, time\n"
                    "if '--implementation-identity' in sys.argv:\n"
                    f"    print({win64.GHC_EMLF_IDENTITY!r})\n"
                    "    raise SystemExit(0)\n"
                    "time.sleep(60)\n",
                    encoding="utf-8",
                )
                fake_emlf.chmod(0o755)
                fake_ghc = tmp_path / "fake-ghc"
                fake_ghc.write_text(
                    f"#!{sys.executable}\n"
                    "import json, os, pathlib, signal, subprocess, sys, time\n"
                    "if '-c' in sys.argv:\n"
                    "    r_fd, w_fd = os.pipe()\n"
                    "    g_code = (\n"
                    "        'import os, signal, sys, time; '\n"
                    "        'signal.signal(signal.SIGTERM, signal.SIG_IGN); '\n"
                    "        'os.write(int(sys.argv[1]), b\"R\"); '\n"
                    "        'os.close(int(sys.argv[1])); '\n"
                    "        'time.sleep(60)'\n"
                    "    )\n"
                    "    grand = subprocess.Popen([sys.executable, '-c', g_code, str(w_fd)], pass_fds=(w_fd,))\n"
                    "    os.close(w_fd)\n"
                    "    ready = os.read(r_fd, 1)\n"
                    "    os.close(r_fd)\n"
                    "    if ready != b'R':\n"
                    "        raise SystemExit(2)\n"
                    f"    target = pathlib.Path({str(pid_file)!r})\n"
                    "    tmp_p = target.with_suffix('.tmp')\n"
                    "    tmp_p.write_text(json.dumps({'leader': os.getpid(), 'grand': grand.pid}), encoding='utf-8')\n"
                    "    os.replace(tmp_p, target)\n"
                    "    time.sleep(60)\n"
                    "time.sleep(60)\n",
                    encoding="utf-8",
                )
                fake_ghc.chmod(0o755)

                coord = subprocess.Popen(
                    [
                        sys.executable, "-B", str(HERE / "run.py"),
                        "--emit-bundle", str(bundle_dir),
                        "--emlf", str(fake_emlf),
                        "--ghc", str(fake_ghc),
                        "--objdump", "/bin/true",
                        "--readobj", "/bin/true",
                        "--nm", "/bin/true",
                        "--allow-partial",
                        "--skip-seed-parity",
                        "--jobs", str(jobs),
                    ],
                    stdout=subprocess.PIPE,
                    stderr=subprocess.PIPE,
                    start_new_session=True,
                )
                try:
                    deadline = time.monotonic() + 10.0
                    while not pid_file.is_file() and time.monotonic() < deadline:
                        if coord.poll() is not None:
                            out, err = coord.communicate(timeout=2)
                            self.fail(f"coordinator exited prematurely rc={coord.returncode}: {err.decode(errors='replace')}")
                        time.sleep(0.02)
                    self.assertTrue(pid_file.is_file(), "fake ghc -c did not reach ready state")
                    pids = json.loads(pid_file.read_text(encoding="utf-8"))

                    # Send SIGTERM ONLY to the coordinator process (not the fake_ghc session).
                    t0 = time.monotonic()
                    os.kill(coord.pid, signal.SIGTERM)
                    coord.communicate(timeout=5.0)
                    elapsed = time.monotonic() - t0
                    self.assertNotEqual(coord.returncode, 0)
                    self.assertLess(elapsed, 5.0)
                    wait_pids_gone(self, pids)
                    self.assertFalse((bundle_dir / "manifest.json").exists())
                    self.assertFalse((bundle_dir / "manifest.sha256").exists())
                finally:
                    if coord.poll() is None:
                        try:
                            os.killpg(coord.pid, signal.SIGKILL)
                        except ProcessLookupError:
                            pass
                        coord.wait(timeout=2)

    @unittest.skipUnless(shutil.which("ghc") is not None, "requires real ghc on PATH")
    def test_real_ghc_c_support_precompile_never_writes_source_tree_objects(self):
        ghc = shutil.which("ghc")
        if ghc is None:
            raise AssertionError("ghc missing after skipUnless")
        forbidden = (
            ROOT / "host/ghc/cbits/host.o",
            ROOT / "host/ghc/cbits/host.o.tmp",
            ROOT / "runtime/mlf_process_supervisor.o",
            ROOT / "runtime/mlf_process_supervisor.o.tmp",
        )
        before = {p: (p.stat().st_mtime_ns if p.exists() else None) for p in forbidden}
        with tempfile.TemporaryDirectory(prefix="win64-c-support-") as tmp:
            out_dir = Path(tmp)
            tracker = win64._ProcessTracker()
            for stem, src in (
                ("host", ROOT / "host/ghc/cbits/host.c"),
                ("mlf_process_supervisor", ROOT / "runtime/mlf_process_supervisor.c"),
            ):
                obj = out_dir / f"{stem}.o"
                tracker.run([ghc, "-c", "-I" + str(ROOT / "runtime"), str(src), "-o", str(obj)],
                            cwd=out_dir, timeout=120, check=True)
                self.assertTrue(obj.is_file() and obj.stat().st_size > 0)
        after = {p: (p.stat().st_mtime_ns if p.exists() else None) for p in forbidden}
        self.assertEqual(before, after, f"source tree .o/.o.tmp modified: before={before} after={after}")


if __name__ == "__main__":
    unittest.main()
