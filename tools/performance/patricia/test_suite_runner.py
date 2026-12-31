"""Unit controls for the unified Patricia suite dispatcher."""

import fcntl
import io
import json
import os
from pathlib import Path
import signal
import subprocess
import sys
import tempfile
import textwrap
import threading
import time
import tomllib
import unittest
from unittest.mock import patch

import run_suite


class PatriciaSuiteRunnerTests(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.root = Path(temporary.name)
        self.producer = self.root / "producer"
        self.source = self.root / "source"
        self.output = self.root / "output"
        self.lock_dir = self.root / "suite-lock"
        self.producer.mkdir()
        self.source.mkdir()
        lock_patch = patch.object(run_suite, "SUITE_LOCK_DIR", self.lock_dir)
        lock_patch.start()
        self.addCleanup(lock_patch.stop)

    def write_stage_receipt(self, stage_out, checks, complete=True, nested=False):
        target = stage_out / "checks" / "receipt.json" if nested else stage_out / "receipt.json"
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_text(json.dumps({"complete": complete, "checks": checks}) + "\n", encoding="utf-8")

    def test_framework_list_covers_all_nine_stages_uniquely(self):
        buf = io.StringIO()
        with patch.dict(os.environ, {}, clear=False), patch("sys.stdout", buf):
            os.environ.pop("MLF_TEST_EXACT", None)
            os.environ.pop("MLF_TEST_ID_PREFIX", None)
            self.assertEqual(run_suite.main(["--framework-list"]), 0)
        ids = json.loads(buf.getvalue())
        self.assertEqual(len(ids), len(set(ids)))
        for expected_prefix in (
            "patricia-controls/focused/",
            "patricia-controls/design/",
            "patricia-controls/native/",
            "patricia-controls/integrated/p123/",
            "patricia-controls/integrated/graph/",
            "patricia-controls/integrated/validation/",
            "patricia-controls/integrated/builtin/",
            "patricia-controls/fingerprint/",
            "patricia-controls/files/",
        ):
            self.assertTrue(any(item.startswith(expected_prefix) for item in ids), expected_prefix)

    def test_purposes_partition_each_mode_in_inventory_order(self):
        def inventory(*args):
            stream = io.StringIO()
            with patch("sys.stdout", stream):
                run_suite.main(["--framework-list", *args])
            return json.loads(stream.getvalue())

        with patch.dict(os.environ, {}, clear=False):
            os.environ.pop("MLF_TEST_EXACT", None)
            for mode in ("standalone", "installed", "both"):
                with self.subTest(mode=mode):
                    full = inventory("--mode", mode)
                    library = inventory("--mode", mode, "--purpose", "library")
                    compiler = inventory("--mode", mode, "--purpose", "compiler")
                    integration = inventory("--mode", mode, "--purpose", "integration")
                    self.assertEqual(library, [case for case in full if case.startswith(
                        ("patricia-controls/focused/containers-", "patricia-controls/native/"))])
                    self.assertEqual(compiler, [
                        "patricia-controls/focused/compiler-O0",
                        "patricia-controls/focused/compiler-O2",
                        "patricia-controls/focused/full-compiler-source-typecheck",
                    ])
                    self.assertEqual(integration, [case for case in full if case not in library + compiler])
                    self.assertCountEqual(library + compiler + integration, full)

    def test_selected_focused_stage_forwards_purpose_and_rejects_extra_checks(self):
        expected = ["containers-O0", "containers-O2"]

        def fake_run(stage, argv, env):
            self.assertEqual(stage, "focused")
            self.assertEqual(argv[argv.index("--purpose") + 1], "library")
            self.assertNotIn("MLF_TEST_EXACT", env)
            self.write_stage_receipt(self.output / stage, expected + ["compiler-O2"])
            return 0

        with patch.object(run_suite, "run_stage_process", side_effect=fake_run), \
                patch.dict(os.environ, {}, clear=False):
            os.environ.pop("MLF_TEST_EXACT", None)
            with self.assertRaisesRegex(RuntimeError, "focused"):
                run_suite.main(["--purpose", "library", "--suite", "focused",
                                "--producer", str(self.producer), "--output", str(self.output)])
        receipt = json.loads((self.output / "receipt.json").read_text())
        self.assertEqual(receipt["planned_checks"], ["focused/" + label for label in expected])
        self.assertEqual(receipt["scope"], "partial")
        self.assertFalse(receipt["complete"])

    def test_purpose_rejects_conflicting_selectors_before_execution(self):
        with patch.object(run_suite, "run_stage_process") as launch, \
                patch.dict(os.environ, {"MLF_TEST_ID_PREFIX": run_suite.PREFIX,
                                       "MLF_TEST_EXACT": "patricia-controls/focused/compiler-O0"}):
            args = ["--purpose", "library", "--producer", str(self.producer), "--output", str(self.output)]
            with self.assertRaisesRegex(ValueError, "unknown or ambiguous"):
                run_suite.main(args)
            with self.assertRaisesRegex(ValueError, "no library checks"):
                run_suite.main([*args, "--suite", "native,graph"])
            launch.assert_not_called()
        self.assertFalse(self.output.exists())

    def test_full_execution_runs_stages_in_order_and_wires_builtin_to_files(self):
        stages = run_suite.stage_definitions("standalone")
        expected_by_stage = {name: labels for name, _, _, labels in stages}
        seen = []

        def fake_run(stage, argv, env):
            seen.append((stage, argv, dict(env)))
            self.assertNotIn("MLF_TEST_EXACT", env)
            out_idx = argv.index("--output") + 1
            stage_out = Path(argv[out_idx])
            if stage == "files":
                self.assertNotIn("--reference-source", argv)
                self.assertNotIn("--reference-producer", argv)
                prefix_idx = argv.index("--builtin-prefix") + 1
                self.assertEqual(Path(argv[prefix_idx]), self.output.resolve() / "builtin" / "builtin")
            self.write_stage_receipt(stage_out, expected_by_stage[stage], complete=True)
            return 0

        with patch.object(run_suite, "run_stage_process", side_effect=fake_run), \
                patch.dict(os.environ, {}, clear=False):
            os.environ.pop("MLF_TEST_EXACT", None)
            code = run_suite.main([
                "--producer", str(self.producer),
                "--source", str(self.source),
                "--mode", "standalone",
                "--output", str(self.output),
            ])
        self.assertEqual(code, 0)
        self.assertEqual([s for s, _, _ in seen], [name for name, _, _, _ in stages])
        receipt = json.loads((self.output / "receipt.json").read_text(encoding="utf-8"))
        self.assertTrue(receipt["complete"])
        self.assertEqual(receipt["scope"], "full")
        self.assertEqual({row["purpose"] for row in receipt["checks"]}, {"library", "compiler", "integration"})
        self.assertEqual([row["id"] for row in receipt["checks"]], receipt["planned_checks"])

    def test_focused_reuse_keeps_only_dependencies_at_the_same_level(self):
        controls = run_suite.run_controls
        for opt in ("O0", "O2"):
            directory = controls.prepare_objects(self.root, opt)
            directory.mkdir()
            for name in ("Main.hi", "Main.o", "MapControls.hi", "MapControls.o"):
                (directory / name).write_bytes(b"fixture")
        reused = controls.prepare_objects(self.root, "O0")
        self.assertEqual({f.name for f in reused.iterdir()}, {"MapControls.hi", "MapControls.o"})
        self.assertTrue((self.root / "O2-objects/Main.o").is_file())
        self.assertTrue((self.root / "O2-objects/Main.hi").is_file())

    def test_focused_output_rejects_swapped_binaries_and_incomplete_runs(self):
        controls = run_suite.run_controls
        (self.root / "stderr").write_bytes(b"")
        for claimed, _, _ in controls.CONTROLS:
            for actual, output in controls.EXPECTED.items():
                (self.root / "stdout").write_bytes(output)
                self.assertEqual(controls.matches_output(claimed, self.root), claimed == actual)
        (self.root / "stdout").write_bytes(controls.EXPECTED["containers"].splitlines(keepends=True)[0])
        self.assertFalse(controls.matches_output("containers", self.root))
        (self.root / "stdout").write_bytes(controls.EXPECTED["containers"])
        (self.root / "stderr").write_bytes(b"unexpected error")
        self.assertFalse(controls.matches_output("containers", self.root))

    def test_module_workers_only_apply_to_focused_and_design(self):
        for workers in (1, 2, 4):
            options = [] if workers == 1 else ["--ghc-jobs", str(workers)]
            args = run_suite.build_parser(False).parse_args([
                "--producer", str(self.producer), "--output", str(self.output), *options])
            for stage, *_ in run_suite.stage_definitions("standalone"):
                argv = run_suite.stage_command(stage, args, self.output, self.root / "builtin")
                if stage in {"focused", "design"}:
                    self.assertEqual(argv[argv.index("--ghc-jobs") + 1], str(workers))
                else:
                    self.assertNotIn("--ghc-jobs", argv)

    def test_exact_file_case_schedules_builtin_prerequisite_first(self):
        stages = run_suite.stage_definitions("standalone")
        files_labels = dict((name, labels) for name, _, _, labels in stages)["files"]
        chosen_case = files_labels[0]
        exact_id = run_suite.identity(run_suite.PREFIX, f"files/{chosen_case}")
        calls = []

        def fake_run(stage, argv, env):
            calls.append((stage, env.get("MLF_TEST_ID_PREFIX"), env.get("MLF_TEST_EXACT")))
            stage_out = Path(argv[argv.index("--output") + 1])
            if stage == "builtin":
                self.write_stage_receipt(stage_out, ["BinaryBuiltinControls"], complete=True)
            elif stage == "files":
                self.write_stage_receipt(stage_out, [chosen_case], complete=True)
            else:
                self.fail(f"unexpected stage {stage}")
            return 0

        with patch.object(run_suite, "run_stage_process", side_effect=fake_run), \
                patch.dict(os.environ, {"MLF_TEST_ID_PREFIX": run_suite.PREFIX, "MLF_TEST_EXACT": exact_id}, clear=False):
            code = run_suite.main([
                "--producer", str(self.producer),
                "--source", str(self.source),
                "--output", str(self.output),
            ])
        self.assertEqual(code, 0)
        self.assertEqual([c[0] for c in calls], ["builtin", "files"])
        self.assertIsNone(calls[0][2])
        self.assertEqual(calls[1][1], "patricia-file-controls/")
        self.assertIsNotNone(calls[1][2])
        receipt = json.loads((self.output / "receipt.json").read_text(encoding="utf-8"))
        self.assertTrue(receipt["complete"])
        self.assertEqual(receipt["planned_checks"], [f"files/{chosen_case}"])
        self.assertEqual(len(receipt["checks"]), 2)
        self.assertTrue(receipt["checks"][0]["prerequisite"])
        self.assertEqual(receipt["checks"][1]["id"], f"files/{chosen_case}")

    def test_stage_failure_stops_later_stages_and_leaves_incomplete_receipt(self):
        def fake_run(stage, argv, env):
            stage_out = Path(argv[argv.index("--output") + 1])
            self.write_stage_receipt(stage_out, [], complete=False)
            return 1

        with patch.object(run_suite, "run_stage_process", side_effect=fake_run), \
                patch.dict(os.environ, {}, clear=False):
            os.environ.pop("MLF_TEST_EXACT", None)
            with self.assertRaisesRegex(RuntimeError, "Patricia stage failed"):
                run_suite.main([
                    "--producer", str(self.producer),
                    "--source", str(self.source),
                    "--output", str(self.output),
                ])
        receipt = json.loads((self.output / "receipt.json").read_text(encoding="utf-8"))
        self.assertFalse(receipt["complete"])
        self.assertEqual(receipt["failed_stage"], "focused")
        self.assertIsInstance(receipt["elapsed_seconds"], float)
        self.assertIsInstance(receipt["stages"]["focused"]["elapsed_seconds"], float)

    def test_truncated_child_receipt_records_stage_timing_and_fails_closed(self):
        def fake_run(stage, argv, env):
            stage_out = Path(argv[argv.index("--output") + 1])
            stage_out.mkdir(parents=True, exist_ok=True)
            (stage_out / "receipt.json").write_text("{truncated", encoding="utf-8")
            return 1

        with patch.object(run_suite, "run_stage_process", side_effect=fake_run), \
                patch.dict(os.environ, {}, clear=False):
            os.environ.pop("MLF_TEST_EXACT", None)
            with self.assertRaisesRegex(RuntimeError, "Patricia stage failed"):
                run_suite.main([
                    "--producer", str(self.producer),
                    "--source", str(self.source),
                    "--output", str(self.output),
                ])
        receipt = json.loads((self.output / "receipt.json").read_text(encoding="utf-8"))
        self.assertFalse(receipt["complete"])
        self.assertEqual(receipt["failed_stage"], "focused")
        self.assertIsInstance(receipt["elapsed_seconds"], float)
        self.assertIsInstance(receipt["stages"]["focused"]["elapsed_seconds"], float)
        self.assertIsNone(receipt["stages"]["focused"]["receipt"])

    def test_external_suites_receipt_contract_reconciles_full_and_exact_runs(self):
        import receipt_adapter

        suites = tomllib.loads((run_suite.ROOT / "tests/external-suites.toml").read_text(encoding='utf-8'))
        spec = suites["patricia-controls"]
        stages = run_suite.stage_definitions("standalone")
        expected_by_stage = {name: labels for name, _, _, labels in stages}
        buf = io.StringIO()
        with patch.dict(os.environ, {}, clear=False), patch("sys.stdout", buf):
            os.environ.pop("MLF_TEST_EXACT", None)
            run_suite.main(["--framework-list"])
        available = json.loads(buf.getvalue())

        full_out = self.root / "full-out"

        def fake_full(stage, argv, env):
            stage_out = Path(argv[argv.index("--output") + 1])
            self.write_stage_receipt(stage_out, expected_by_stage[stage], complete=True, nested=(stage == "fingerprint"))
            return 0

        with patch.object(run_suite, "run_stage_process", side_effect=fake_full), \
                patch.dict(os.environ, {}, clear=False):
            os.environ.pop("MLF_TEST_EXACT", None)
            run_suite.main([
                "--producer", str(self.producer),
                "--source", str(self.source),
                "--output", str(full_out),
            ])
        full_evidence = {
            "expected_ids": list(available),
            "started_ids": [],
            "results": [],
        }
        self.assertTrue(
            receipt_adapter.import_results(
                full_out / "receipt.json", None, spec, full_evidence, 0, set(available), exact=None
            )
        )
        self.assertEqual(len(full_evidence["results"]), len(available))

        exact_out = self.root / "exact-out"
        chosen_file_case = expected_by_stage["files"][0]
        exact_id = f"patricia-controls/files/{chosen_file_case}"

        def fake_exact(stage, argv, env):
            stage_out = Path(argv[argv.index("--output") + 1])
            if stage == "builtin":
                self.write_stage_receipt(stage_out, expected_by_stage["builtin"], complete=True)
            else:
                self.write_stage_receipt(stage_out, [chosen_file_case], complete=True)
            return 0

        with patch.object(run_suite, "run_stage_process", side_effect=fake_exact), \
                patch.dict(os.environ, {"MLF_TEST_ID_PREFIX": run_suite.PREFIX, "MLF_TEST_EXACT": exact_id}, clear=False):
            run_suite.main([
                "--producer", str(self.producer),
                "--source", str(self.source),
                "--output", str(exact_out),
            ])
        exact_evidence = {
            "expected_ids": [exact_id],
            "started_ids": [],
            "results": [],
            "prerequisite_results": [],
        }
        self.assertTrue(
            receipt_adapter.import_results(
                exact_out / "receipt.json", None, spec, exact_evidence, 0, set(available), exact=exact_id
            )
        )
        self.assertEqual([row["id"] for row in exact_evidence["results"]], [exact_id])
        self.assertEqual(len(exact_evidence["prerequisite_results"]), len(expected_by_stage["builtin"]))

    def test_suite_filter_selects_stages_records_timings_and_reconciles_receipt(self):
        import receipt_adapter

        suites = tomllib.loads((run_suite.ROOT / "tests/external-suites.toml").read_text(encoding='utf-8'))
        spec = suites["patricia-controls"]
        stages = run_suite.stage_definitions("standalone")
        expected_by_stage = {name: labels for name, _, _, labels in stages}
        buf = io.StringIO()
        with patch.dict(os.environ, {}, clear=False), patch("sys.stdout", buf):
            os.environ.pop("MLF_TEST_EXACT", None)
            self.assertEqual(run_suite.main(["--framework-list", "--suite", "focused,p123"]), 0)
        available = json.loads(buf.getvalue())
        self.assertTrue(all(
            item.startswith(("patricia-controls/focused/", "patricia-controls/integrated/p123/"))
            for item in available
        ))
        self.assertEqual(len(available), len(expected_by_stage["focused"]) + len(expected_by_stage["p123"]))

        seen = []

        def fake_run(stage, argv, env):
            seen.append(stage)
            stage_out = Path(argv[argv.index("--output") + 1])
            self.write_stage_receipt(stage_out, expected_by_stage[stage], complete=True)
            return 0

        with patch.object(run_suite, "run_stage_process", side_effect=fake_run), \
                patch.dict(os.environ, {}, clear=False):
            os.environ.pop("MLF_TEST_EXACT", None)
            code = run_suite.main([
                "--suite", "p123",
                "--suite", "focused",
                "--producer", str(self.producer),
                "--source", str(self.source),
                "--output", str(self.output),
            ])
        self.assertEqual(code, 0)
        self.assertEqual(seen, ["focused", "p123"])
        receipt = json.loads((self.output / "receipt.json").read_text(encoding="utf-8"))
        self.assertTrue(receipt["complete"])
        self.assertEqual(receipt["selected_stages"], ["focused", "p123"])
        self.assertIsInstance(receipt["elapsed_seconds"], float)
        for stage in ("focused", "p123"):
            self.assertIsInstance(receipt["stages"][stage]["elapsed_seconds"], float)
        evidence = {"expected_ids": list(available), "started_ids": [], "results": []}
        self.assertTrue(
            receipt_adapter.import_results(
                self.output / "receipt.json", None, spec, evidence, 0, set(available), exact=None
            )
        )
        self.assertEqual(len(evidence["results"]), len(available))

    def test_suite_files_schedules_builtin_prerequisite_and_respects_explicit_prefix(self):
        import receipt_adapter

        suites = tomllib.loads((run_suite.ROOT / "tests/external-suites.toml").read_text(encoding='utf-8'))
        spec = suites["patricia-controls"]
        stages = run_suite.stage_definitions("standalone")
        expected_by_stage = {name: labels for name, _, _, labels in stages}

        buf = io.StringIO()
        with patch.dict(os.environ, {}, clear=False), patch("sys.stdout", buf):
            os.environ.pop("MLF_TEST_EXACT", None)
            self.assertEqual(run_suite.main(["--framework-list", "--suite", "files"]), 0)
        files_available = json.loads(buf.getvalue())

        seen_default = []

        def fake_default(stage, argv, env):
            seen_default.append(stage)
            stage_out = Path(argv[argv.index("--output") + 1])
            self.write_stage_receipt(stage_out, expected_by_stage[stage], complete=True)
            return 0

        out_default = self.root / "files-default"
        with patch.object(run_suite, "run_stage_process", side_effect=fake_default), \
                patch.dict(os.environ, {}, clear=False):
            os.environ.pop("MLF_TEST_EXACT", None)
            self.assertEqual(run_suite.main([
                "--suite", "files",
                "--producer", str(self.producer),
                "--source", str(self.source),
                "--output", str(out_default),
            ]), 0)
        self.assertEqual(seen_default, ["builtin", "files"])
        receipt_default = json.loads((out_default / "receipt.json").read_text(encoding="utf-8"))
        self.assertTrue(receipt_default["stages"]["builtin"]["prerequisite"])
        self.assertFalse(receipt_default["stages"]["files"]["prerequisite"])
        self.assertEqual(len(receipt_default["checks"]), len(expected_by_stage["files"]))
        files_evidence = {"expected_ids": list(files_available), "started_ids": [], "results": []}
        self.assertTrue(
            receipt_adapter.import_results(
                out_default / "receipt.json", None, spec, files_evidence, 0, set(files_available), exact=None
            )
        )
        self.assertEqual(len(files_evidence["results"]), len(files_available))

        chosen_file = expected_by_stage["files"][0]
        exact_file_id = run_suite.identity(run_suite.PREFIX, f"files/{chosen_file}")
        seen_suite_exact = []

        def fake_suite_exact(stage, argv, env):
            seen_suite_exact.append(stage)
            stage_out = Path(argv[argv.index("--output") + 1])
            if stage == "builtin":
                self.write_stage_receipt(stage_out, expected_by_stage["builtin"], complete=True)
            else:
                self.write_stage_receipt(stage_out, [chosen_file], complete=True)
            return 0

        out_suite_exact = self.root / "files-suite-exact"
        with patch.object(run_suite, "run_stage_process", side_effect=fake_suite_exact), \
                patch.dict(os.environ, {"MLF_TEST_ID_PREFIX": run_suite.PREFIX, "MLF_TEST_EXACT": exact_file_id}, clear=False):
            self.assertEqual(run_suite.main([
                "--suite", "files",
                "--producer", str(self.producer),
                "--source", str(self.source),
                "--output", str(out_suite_exact),
            ]), 0)
        self.assertEqual(seen_suite_exact, ["builtin", "files"])
        suite_exact_evidence = {"expected_ids": [exact_file_id], "started_ids": [], "results": []}
        self.assertTrue(
            receipt_adapter.import_results(
                out_suite_exact / "receipt.json", None, spec, suite_exact_evidence, 0, set(files_available), exact=exact_file_id
            )
        )
        self.assertEqual([row["id"] for row in suite_exact_evidence["results"]], [exact_file_id])

        seen_explicit = []
        explicit_prefix = self.root / "prebuilt-builtin"
        explicit_prefix.mkdir()

        def fake_explicit(stage, argv, env):
            seen_explicit.append((stage, argv))
            stage_out = Path(argv[argv.index("--output") + 1])
            self.write_stage_receipt(stage_out, expected_by_stage[stage], complete=True)
            return 0

        out_explicit = self.root / "files-explicit"
        with patch.object(run_suite, "run_stage_process", side_effect=fake_explicit), \
                patch.dict(os.environ, {}, clear=False):
            os.environ.pop("MLF_TEST_EXACT", None)
            self.assertEqual(run_suite.main([
                "--suite", "files",
                "--builtin-prefix", str(explicit_prefix),
                "--producer", str(self.producer),
                "--source", str(self.source),
                "--output", str(out_explicit),
            ]), 0)
        self.assertEqual([s for s, _ in seen_explicit], ["files"])
        files_argv = seen_explicit[0][1]
        self.assertEqual(Path(files_argv[files_argv.index("--builtin-prefix") + 1]), explicit_prefix.resolve())

    def test_unknown_suite_stage_fails_closed(self):
        for bad in ("nonexistent", "", "focused,"):
            with self.subTest(bad=bad), self.assertRaises(ValueError):
                run_suite.main([
                    "--suite", bad,
                    "--producer", str(self.producer),
                    "--source", str(self.source),
                    "--output", str(self.output),
                ])
        self.assertFalse(self.output.exists())

    def test_parallel_ghc_jobs_4_respects_budget_deps_locks_and_canonical_receipt(self):
        import receipt_adapter

        stages = run_suite.stage_definitions("standalone")
        expected_by_stage = {name: labels for name, _, _, labels in stages}
        canonical_names = [name for name, _, _, _ in stages]
        suites = tomllib.loads((run_suite.ROOT / "tests/external-suites.toml").read_text(encoding='utf-8'))
        spec = suites["patricia-controls"]
        buf = io.StringIO()
        with patch.dict(os.environ, {}, clear=False), patch("sys.stdout", buf):
            os.environ.pop("MLF_TEST_EXACT", None)
            run_suite.main(["--framework-list"])
        available = json.loads(buf.getvalue())

        # Baseline serial receipt (--ghc-jobs 1)
        serial_out = self.root / "serial-out"

        def fake_serial(stage, argv, env):
            stage_out = Path(argv[argv.index("--output") + 1])
            self.write_stage_receipt(stage_out, expected_by_stage[stage], complete=True, nested=(stage == "fingerprint"))
            return 0

        with patch.object(run_suite, "run_stage_process", side_effect=fake_serial), \
                patch.dict(os.environ, {}, clear=False):
            os.environ.pop("MLF_TEST_EXACT", None)
            self.assertEqual(run_suite.main([
                "--producer", str(self.producer),
                "--source", str(self.source),
                "--ghc-jobs", "1",
                "--output", str(serial_out),
            ]), 0)
        serial_receipt = json.loads((serial_out / "receipt.json").read_text(encoding="utf-8"))

        # Concurrent run (--ghc-jobs 4)
        par_out = self.root / "par-out"
        state_lock = threading.Lock()
        active_slots = 0
        peak_slots = 0
        seen_argv = {}
        lock_dirs = {}
        cache_dirs = {}
        tmp_dirs = {}
        timestamps = {}
        overlap_barrier = threading.Barrier(2, timeout=3.0)

        def fake_parallel(stage, argv, env):
            nonlocal active_slots, peak_slots
            slots = int(argv[argv.index("--ghc-jobs") + 1]) if "--ghc-jobs" in argv else 1
            stage_out = Path(argv[argv.index("--output") + 1])
            lock_dir = Path(argv[argv.index("--lock-dir") + 1])
            self.assertTrue(env.get("MLF_PATRICIA_SUITE_LOCK_TOKEN"))
            owner_file = lock_dir.parent / ".suite-owner"
            self.assertEqual(owner_file.read_text(encoding="utf-8").strip(), env["MLF_PATRICIA_SUITE_LOCK_TOKEN"])
            with state_lock:
                seen_argv[stage] = list(argv)
                lock_dirs[stage] = lock_dir
                cache_dirs[stage] = Path(env["MLF_SOURCE_CACHE_DIR"]).resolve()
                tmp_dirs[stage] = Path(env["TMPDIR"]).resolve()
                active_slots += slots
                peak_slots = max(peak_slots, active_slots)
                start_t = time.monotonic()
            try:
                if stage in ("design", "focused"):
                    overlap_barrier.wait()
                time.sleep(0.02)
                self.write_stage_receipt(
                    stage_out, expected_by_stage[stage], complete=True, nested=(stage == "fingerprint")
                )
            finally:
                end_t = time.monotonic()
                with state_lock:
                    timestamps[stage] = (start_t, end_t)
                    active_slots -= slots
            return 0

        with patch.object(run_suite, "run_stage_process", side_effect=fake_parallel), \
                patch.dict(os.environ, {}, clear=False):
            os.environ.pop("MLF_TEST_EXACT", None)
            self.assertEqual(run_suite.main([
                "--producer", str(self.producer),
                "--source", str(self.source),
                "--ghc-jobs", "4",
                "--output", str(par_out),
            ]), 0)

        self.assertLessEqual(peak_slots, 4)
        self.assertEqual(peak_slots, 4)
        self.assertEqual(seen_argv["design"][seen_argv["design"].index("--ghc-jobs") + 1], "2")
        self.assertEqual(seen_argv["focused"][seen_argv["focused"].index("--ghc-jobs") + 1], "2")
        # Genuine overlap between design and focused
        self.assertLess(timestamps["design"][0], timestamps["focused"][1])
        self.assertLess(timestamps["focused"][0], timestamps["design"][1])
        # Strict dependency: builtin completes before files starts
        self.assertLessEqual(timestamps["builtin"][1], timestamps["files"][0])
        # Disjoint per-stage lock, cache, and tmp dirs outside stage output directories
        for mapping in (lock_dirs, cache_dirs, tmp_dirs):
            self.assertEqual(len(set(mapping.values())), len(canonical_names))
            for stage, dpath in mapping.items():
                stage_out = (par_out / stage).resolve()
                self.assertFalse(dpath.resolve().is_relative_to(stage_out))

        par_receipt = json.loads((par_out / "receipt.json").read_text(encoding="utf-8"))
        self.assertTrue(par_receipt["complete"])
        self.assertEqual(list(par_receipt["stages"].keys()), sorted(canonical_names))
        self.assertEqual(list(par_receipt["stages"].keys()), list(serial_receipt["stages"].keys()))
        self.assertEqual(par_receipt["checks"], serial_receipt["checks"])
        self.assertEqual(par_receipt["planned_checks"], serial_receipt["planned_checks"])
        evidence = {"expected_ids": list(available), "started_ids": [], "results": []}
        self.assertTrue(
            receipt_adapter.import_results(
                par_out / "receipt.json", None, spec, evidence, 0, set(available), exact=None
            )
        )
        self.assertEqual(len(evidence["results"]), len(available))

    def test_parallel_ghc_jobs_2_caps_slots_and_single_stage_keeps_full_budget(self):
        stages = run_suite.stage_definitions("standalone")
        expected_by_stage = {name: labels for name, _, _, labels in stages}

        # --ghc-jobs 2 across multiple stages must never exceed 2 slots
        lock = threading.Lock()
        active = 0
        peak = 0
        ghc_seen = {}

        def fake_two(stage, argv, env):
            nonlocal active, peak
            slots = int(argv[argv.index("--ghc-jobs") + 1]) if "--ghc-jobs" in argv else 1
            with lock:
                active += slots
                peak = max(peak, active)
                if "--ghc-jobs" in argv:
                    ghc_seen[stage] = slots
            time.sleep(0.02)
            stage_out = Path(argv[argv.index("--output") + 1])
            self.write_stage_receipt(stage_out, expected_by_stage[stage], complete=True)
            with lock:
                active -= slots
            return 0

        out_two = self.root / "two-out"
        with patch.object(run_suite, "run_stage_process", side_effect=fake_two), \
                patch.dict(os.environ, {}, clear=False):
            os.environ.pop("MLF_TEST_EXACT", None)
            self.assertEqual(run_suite.main([
                "--suite", "design,focused,p123",
                "--producer", str(self.producer),
                "--source", str(self.source),
                "--ghc-jobs", "2",
                "--output", str(out_two),
            ]), 0)
        self.assertLessEqual(peak, 2)
        self.assertEqual(ghc_seen, {"design": 1, "focused": 1})

        # Single-stage --suite design --ghc-jobs 4 preserves full -j4
        single_argv = []

        def fake_single(stage, argv, env):
            single_argv.extend(argv)
            stage_out = Path(argv[argv.index("--output") + 1])
            self.write_stage_receipt(stage_out, expected_by_stage[stage], complete=True)
            return 0

        out_single = self.root / "single-out"
        with patch.object(run_suite, "run_stage_process", side_effect=fake_single), \
                patch.dict(os.environ, {}, clear=False):
            os.environ.pop("MLF_TEST_EXACT", None)
            self.assertEqual(run_suite.main([
                "--suite", "design",
                "--producer", str(self.producer),
                "--source", str(self.source),
                "--ghc-jobs", "4",
                "--output", str(out_single),
            ]), 0)
        self.assertEqual(single_argv[single_argv.index("--ghc-jobs") + 1], "4")
        self.assertIn("--lock-dir", single_argv)

    def test_concurrent_suite_fails_closed_when_reproduction_lock_is_held(self):
        lock_path = self.lock_dir / ".reproduction.lock"
        lock_path.parent.mkdir(parents=True, exist_ok=True)
        with lock_path.open("a+") as held:
            fcntl.flock(held, fcntl.LOCK_EX | fcntl.LOCK_NB)
            try:
                with patch.object(run_suite, "run_stage_process") as launch, \
                        patch.dict(os.environ, {}, clear=False):
                    os.environ.pop("MLF_TEST_EXACT", None)
                    with self.assertRaisesRegex(RuntimeError, "another reproduction owns this work directory"):
                        run_suite.main([
                            "--suite", "design,focused",
                            "--producer", str(self.producer),
                            "--source", str(self.source),
                            "--ghc-jobs", "4",
                            "--output", str(self.output),
                        ])
                    launch.assert_not_called()
            finally:
                fcntl.flock(held, fcntl.LOCK_UN)

    def _pid_dead(self, pid, timeout=4.0):
        deadline = time.monotonic() + timeout
        while time.monotonic() < deadline:
            try:
                os.kill(pid, 0)
            except ProcessLookupError:
                return True
            except PermissionError:
                pass
            time.sleep(0.02)
        try:
            os.kill(pid, 0)
            return False
        except ProcessLookupError:
            return True

    @staticmethod
    def _atomic_write_text(path: Path, text: str) -> None:
        tmp = path.with_name(f".{path.name}.{os.getpid()}.tmp")
        tmp.write_text(text, encoding="utf-8")
        os.replace(tmp, path)

    @staticmethod
    def _atomic_write_snippet(path: Path, value_expr: str) -> str:
        return (
            f"_p = Path({str(path)!r}); "
            f"_t = _p.with_name(f'.{{_p.name}}.{{os.getpid()}}.tmp'); "
            f"_t.write_text({value_expr}, encoding='utf-8'); "
            f"os.replace(_t, _p)"
        )

    @staticmethod
    def _wait_nonempty_text(path: Path, *, timeout: float = 5.0) -> str:
        deadline = time.monotonic() + timeout
        while time.monotonic() < deadline:
            if path.is_file():
                try:
                    text = path.read_text(encoding="utf-8").strip()
                except FileNotFoundError:
                    text = ""
                if text:
                    return text
            time.sleep(0.01)
        if path.is_file():
            try:
                text = path.read_text(encoding="utf-8").strip()
            except FileNotFoundError:
                text = ""
            if text:
                return text
        return ""

    def _wait_pid_file(self, path: Path, *, timeout: float = 5.0, proc=None, msg: str = "ready pid file") -> int:
        def check_proc_alive():
            if proc is not None and proc.poll() is not None:
                self.fail(f"{msg}: driver exited prematurely with rc={proc.returncode} while waiting for PID file")

        deadline = time.monotonic() + timeout
        last_text = ""
        while time.monotonic() < deadline:
            check_proc_alive()
            pid = None
            if path.is_file():
                try:
                    last_text = path.read_text(encoding="utf-8").strip()
                except FileNotFoundError:
                    last_text = ""
                if last_text.isdigit():
                    candidate = int(last_text)
                    if candidate > 0:
                        pid = candidate
            check_proc_alive()
            if pid is not None:
                return pid
            time.sleep(0.01)
        check_proc_alive()
        if path.is_file():
            try:
                last_text = path.read_text(encoding="utf-8").strip()
            except FileNotFoundError:
                last_text = ""
            if last_text.isdigit():
                candidate = int(last_text)
                if candidate > 0:
                    check_proc_alive()
                    return candidate
        self.fail(f"{msg} did not publish a valid PID within {timeout}s (exists={path.is_file()}, content={last_text!r})")

    def test_wait_pid_file_waits_past_empty_file_until_atomic_publish(self):
        ready_file = self.root / "race-probe.pid"
        ready_file.write_text("", encoding="utf-8")
        saw_empty = threading.Event()
        writer_errors = []
        orig_read_text = Path.read_text

        def spy_read_text(path_self, *args, **kwargs):
            text = orig_read_text(path_self, *args, **kwargs)
            if path_self == ready_file and text.strip() == "":
                saw_empty.set()
            return text

        def publish():
            try:
                if not saw_empty.wait(timeout=2.0):
                    raise RuntimeError("waiter never observed empty ready_file before timeout")
                self._atomic_write_text(ready_file, str(os.getpid()))
            except BaseException as exc:
                writer_errors.append(exc)

        writer = threading.Thread(target=publish)
        writer.start()
        try:
            with patch.object(Path, "read_text", spy_read_text):
                self.assertEqual(self._wait_pid_file(ready_file, timeout=2.0), os.getpid())
        finally:
            writer.join(timeout=2.0)
        self.assertFalse(writer.is_alive(), "atomic publisher thread did not finish")
        self.assertEqual(writer_errors, [], f"atomic publisher thread failed: {writer_errors}")

    def test_wait_pid_file_fails_when_driver_exits_even_with_valid_pid_file(self):
        # (1) Driver already exited (rc=1) while PID file already contains a valid PID -> MUST fail.
        with self.subTest(case="already-exited-with-valid-pid"):
            ready_file = self.root / "exited-valid.pid"
            self._atomic_write_text(ready_file, str(os.getpid()))

            class DeadProc:
                returncode = 1

                def poll(self):
                    return 1

            with self.assertRaisesRegex(AssertionError, "rc=1"):
                self._wait_pid_file(ready_file, timeout=1.0, proc=DeadProc(), msg="already-exited")

        # (2) First read sees empty file; on poll() driver exits (rc=1) right as PID file becomes valid -> MUST fail.
        with self.subTest(case="exits-on-poll-as-pid-appears"):
            ready_file = self.root / "race-exit-valid.pid"
            ready_file.write_text("", encoding="utf-8")

            class RaceExitProc:
                def __init__(self, target, pid_val, atomic_writer):
                    self.returncode = None
                    self._calls = 0
                    self._target = target
                    self._pid_val = pid_val
                    self._atomic_writer = atomic_writer

                def poll(self):
                    self._calls += 1
                    if self._calls == 1:
                        return None
                    self._atomic_writer(self._target, str(self._pid_val))
                    self.returncode = 1
                    return 1

            proc = RaceExitProc(ready_file, os.getpid(), self._atomic_write_text)
            with self.assertRaisesRegex(AssertionError, "rc=1"):
                self._wait_pid_file(ready_file, timeout=1.0, proc=proc, msg="race-exit")

    def test_sibling_failure_cleans_up_nested_helper_runner_grandchild(self):
        """Verify sibling failure sends SIGTERM -> child H.Runner kills second-session grandchild."""
        ready_file = self.root / "nested-gc.pid"
        helper_path = run_suite.ROOT / "tools/performance/a1-private-index/helper.py"
        gc_script = self.root / "gc_ignore_term.py"
        gc_script.write_text(
            textwrap.dedent(
                f"""\
                import os, signal, time
                from pathlib import Path
                signal.signal(signal.SIGTERM, signal.SIG_IGN)
                {self._atomic_write_snippet(ready_file, 'str(os.getpid())')}
                time.sleep(60)
                """
            ),
            encoding="utf-8",
        )
        stage_a_script = self.root / "stage_a.py"
        stage_a_script.write_text(
            textwrap.dedent(
                f"""\
                import importlib.util, signal, sys
                from pathlib import Path
                def _on_term(signum, _frame):
                    raise SystemExit(128 + int(signum))
                signal.signal(signal.SIGTERM, _on_term)
                spec = importlib.util.spec_from_file_location("helper_mod", {str(helper_path)!r})
                H = importlib.util.module_from_spec(spec)
                spec.loader.exec_module(H)
                out = Path(sys.argv[1])
                out.mkdir(parents=True, exist_ok=True)
                limits = dict(
                    address_space_per_process_bytes=6 * 1024**3,
                    disk_free_floor_bytes=1024**2,
                    host_available_floor_bytes=1024**2,
                    process_tree_rss_bytes=5 * 1024**3,
                    max_work_bytes=2 * 1024**3,
                    wall_seconds=120,
                )
                H.Runner(out, limits).run([sys.executable, {str(gc_script)!r}], out, out / "run")
                """
            ),
            encoding="utf-8",
        )
        stage_b_script = self.root / "stage_b.py"
        stage_b_script.write_text(
            textwrap.dedent(
                f"""\
                import sys, time
                from pathlib import Path
                ready = Path({str(ready_file)!r})
                deadline = time.monotonic() + 5.0
                while time.monotonic() < deadline:
                    if ready.is_file():
                        try:
                            if ready.read_text(encoding='utf-8').strip().isdigit():
                                break
                        except FileNotFoundError:
                            pass
                    time.sleep(0.01)
                raise SystemExit(9)
                """
            ),
            encoding="utf-8",
        )

        def fake_stage_cmd(stage, args, out, builtin_prefix, *, stage_ghc_jobs=None, lock_dir=None):
            if stage == "design":
                return [sys.executable, "-B", str(stage_a_script), str(out / stage)]
            return [sys.executable, "-B", str(stage_b_script), str(out / stage)]

        t0 = time.monotonic()
        with patch.object(run_suite, "stage_command", side_effect=fake_stage_cmd), \
                patch.dict(os.environ, {}, clear=False):
            os.environ.pop("MLF_TEST_EXACT", None)
            with self.assertRaisesRegex(RuntimeError, "focused"):
                run_suite.main([
                    "--suite", "design,focused",
                    "--producer", str(self.producer),
                    "--source", str(self.source),
                    "--ghc-jobs", "4",
                    "--output", str(self.output),
                ])
        self.assertLess(time.monotonic() - t0, 5.0)
        gc_pid = self._wait_pid_file(ready_file, timeout=1.0, msg="nested H.Runner grandchild")
        self.assertTrue(self._pid_dead(gc_pid), f"nested H.Runner grandchild {gc_pid} leaked")
        receipt = json.loads((self.output / "receipt.json").read_text(encoding="utf-8"))
        self.assertFalse(receipt["complete"])
        self.assertEqual(receipt["failed_stage"], "focused")

    def test_external_sigterm_to_run_suite_cleans_up_nested_helper_runner_grandchild(self):
        ready_files = {stage: self.root / f"sigterm-gc-{stage}.pid" for stage in ("design", "focused")}
        helper_path = run_suite.ROOT / "tools/performance/a1-private-index/helper.py"
        gc_script = self.root / "gc_term_ignore.py"
        gc_script.write_text(
            textwrap.dedent(
                """\
                import os, signal, sys, time
                from pathlib import Path
                signal.signal(signal.SIGTERM, signal.SIG_IGN)
                p = Path(sys.argv[1])
                tmp = p.with_name(f".{p.name}.{os.getpid()}.tmp")
                tmp.write_text(str(os.getpid()), encoding="utf-8")
                os.replace(tmp, p)
                time.sleep(60)
                """
            ),
            encoding="utf-8",
        )
        stage_script = self.root / "stage_hang.py"
        stage_script.write_text(
            textwrap.dedent(
                f"""\
                import importlib.util, signal, sys
                from pathlib import Path
                def _on_term(signum, _frame):
                    raise SystemExit(128 + int(signum))
                signal.signal(signal.SIGTERM, _on_term)
                spec = importlib.util.spec_from_file_location("helper_mod", {str(helper_path)!r})
                H = importlib.util.module_from_spec(spec)
                spec.loader.exec_module(H)
                out = Path(sys.argv[1])
                ready_path = sys.argv[2]
                out.mkdir(parents=True, exist_ok=True)
                limits = dict(
                    address_space_per_process_bytes=6 * 1024**3,
                    disk_free_floor_bytes=1024**2,
                    host_available_floor_bytes=1024**2,
                    process_tree_rss_bytes=5 * 1024**3,
                    max_work_bytes=2 * 1024**3,
                    wall_seconds=120,
                )
                H.Runner(out, limits).run([sys.executable, {str(gc_script)!r}, ready_path], out, out / "run")
                """
            ),
            encoding="utf-8",
        )
        driver = self.root / "driver.py"
        ready_map_repr = repr({k: str(v) for k, v in ready_files.items()})
        driver.write_text(
            textwrap.dedent(
                f"""\
                import sys
                from pathlib import Path
                from unittest.mock import patch
                sys.path.insert(0, {str(run_suite.HERE)!r})
                import run_suite
                READY_MAP = {ready_map_repr}
                def fake_cmd(stage, args, out, builtin_prefix, *, stage_ghc_jobs=None, lock_dir=None):
                    return [sys.executable, "-B", {str(stage_script)!r}, str(out / stage), READY_MAP[stage]]
                with patch.object(run_suite, "SUITE_LOCK_DIR", Path({str(self.lock_dir)!r})), \
                        patch.object(run_suite, "stage_command", side_effect=fake_cmd):
                    run_suite.main([
                        "--suite", "design,focused",
                        "--producer", {str(self.producer)!r},
                        "--source", {str(self.source)!r},
                        "--ghc-jobs", "4",
                        "--output", {str(self.output)!r},
                    ])
                """
            ),
            encoding="utf-8",
        )
        proc = subprocess.Popen(
            [sys.executable, "-B", str(driver)],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
        )
        try:
            gc_pids = {
                stage: self._wait_pid_file(path, timeout=5.0, proc=proc, msg=f"nested grandchild ({stage})")
                for stage, path in ready_files.items()
            }
            self.assertEqual(len(set(gc_pids.values())), 2, f"expected distinct grandchildren: {gc_pids}")
            self.assertIsNone(proc.poll(), f"driver exited before SIGTERM with rc={proc.returncode}")
            t0 = time.monotonic()
            proc.send_signal(signal.SIGTERM)
            proc.wait(timeout=5.0)
            self.assertLess(time.monotonic() - t0, 4.0)
            self.assertEqual(proc.returncode, 128 + int(signal.SIGTERM))
            for stage, gc_pid in gc_pids.items():
                self.assertTrue(self._pid_dead(gc_pid), f"nested grandchild ({stage}) {gc_pid} survived SIGTERM")
            receipt = json.loads((self.output / "receipt.json").read_text(encoding="utf-8"))
            self.assertFalse(receipt["complete"])
        finally:
            if proc.poll() is None:
                proc.kill()
                proc.wait()
            if proc.stdout:
                proc.stdout.close()
            if proc.stderr:
                proc.stderr.close()

    def test_stage_coordinator_never_calls_killpg_after_wait4(self):
        coord = run_suite._StageCoordinator(cancel_grace=0.1)
        events = []
        orig_killpg = os.killpg
        orig_wait4 = os.wait4

        def traced_killpg(pgid, sig):
            events.append(("killpg", pgid, sig))
            return orig_killpg(pgid, sig)

        def traced_wait4(pid, opts):
            events.append(("wait4", pid))
            return orig_wait4(pid, opts)

        with patch("os.killpg", side_effect=traced_killpg), \
                patch("os.wait4", side_effect=traced_wait4):
            rc = coord.run_process([sys.executable, "-c", "pass"], self.root, os.environ.copy())
        self.assertEqual(rc, 0)
        wait_indices = [i for i, e in enumerate(events) if e[0] == "wait4"]
        self.assertEqual(len(wait_indices), 1)
        wait_idx = wait_indices[0]
        leader = events[wait_idx][1]
        kill_indices = [i for i, e in enumerate(events) if e[0] == "killpg" and e[1] == leader]
        self.assertTrue(kill_indices)
        self.assertTrue(all(i < wait_idx for i in kill_indices), f"post-wait killpg: {events}")

    def test_no_post_reap_killpg_or_second_wait4_on_echild_or_status_error(self):
        for mode in ("status_error", "echild"):
            with self.subTest(mode=mode):
                coord = run_suite._StageCoordinator(cancel_grace=0.05)
                events = []
                orig_killpg = os.killpg
                orig_wait4 = os.wait4

                def traced_killpg(pgid, sig):
                    events.append(("killpg", pgid, sig))
                    return orig_killpg(pgid, sig)

                def traced_wait4(pid, opts):
                    events.append(("wait4", pid))
                    res = orig_wait4(pid, opts)
                    if mode == "echild":
                        raise ChildProcessError("injected ECHILD")
                    return res

                with patch("os.killpg", side_effect=traced_killpg), \
                        patch("os.wait4", side_effect=traced_wait4):
                    if mode == "status_error":
                        with patch("os.waitstatus_to_exitcode", side_effect=ValueError("injected status")), \
                                self.assertRaisesRegex(ValueError, "injected status"):
                            coord.run_process([sys.executable, "-c", "pass"], self.root, os.environ.copy())
                    else:
                        with self.assertRaisesRegex(ChildProcessError, "injected ECHILD"):
                            coord.run_process([sys.executable, "-c", "pass"], self.root, os.environ.copy())
                wait_indices = [i for i, e in enumerate(events) if e[0] == "wait4"]
                self.assertEqual(len(wait_indices), 1, f"double wait4: {events}")
                wait_idx = wait_indices[0]
                leader = events[wait_idx][1]
                post_kills = [e for i, e in enumerate(events) if i > wait_idx and e[0] == "killpg" and e[1] == leader]
                self.assertEqual(post_kills, [], f"post-reap killpg: {events}")
                self.assertFalse(coord.cleanup_confirmed)

    def test_late_sigterm_during_final_receipt_never_publishes_complete_serial_or_parallel(self):
        stages = run_suite.stage_definitions("standalone")
        expected_by_stage = {name: labels for name, _, _, labels in stages}
        for jobs in (1, 4):
            with self.subTest(ghc_jobs=jobs):
                out = self.root / f"late-sig-j{jobs}"
                orig_save = run_suite.save_json
                calls = 0

                def fake_run(stage, argv, env):
                    stage_out = Path(argv[argv.index("--output") + 1])
                    self.write_stage_receipt(stage_out, expected_by_stage[stage], complete=True)
                    return 0

                def inject_term_on_last_stage_save(path, payload):
                    nonlocal calls
                    orig_save(path, payload)
                    if path == out.resolve() / "receipt.json" and len(payload.get("stages", {})) == 2 and not payload.get("complete"):
                        calls += 1
                        if calls == 1:
                            os.kill(os.getpid(), signal.SIGTERM)
                            os.kill(os.getpid(), signal.SIGINT)

                with patch.object(run_suite, "run_stage_process", side_effect=fake_run), \
                        patch.object(run_suite, "save_json", side_effect=inject_term_on_last_stage_save), \
                        patch.dict(os.environ, {}, clear=False):
                    os.environ.pop("MLF_TEST_EXACT", None)
                    with self.assertRaises(SystemExit) as ctx:
                        run_suite.main([
                            "--suite", "design,p123",
                            "--producer", str(self.producer),
                            "--source", str(self.source),
                            "--ghc-jobs", str(jobs),
                            "--output", str(out),
                        ])
                self.assertEqual(ctx.exception.code, 128 + int(signal.SIGTERM))
                rec = json.loads((out / "receipt.json").read_text(encoding="utf-8"))
                self.assertFalse(rec["complete"])

    def test_thread_start_and_save_failure_join_writers_before_unlocking_global_lock(self):
        stages = run_suite.stage_definitions("standalone")
        expected_by_stage = {name: labels for name, _, _, labels in stages}
        lock_path = self.lock_dir / ".reproduction.lock"

        for failure_mode in ("second_start", "save_json"):
            with self.subTest(mode=failure_mode):
                out = self.root / f"lock-hold-{failure_mode}"
                ready = self.root / f"writer-{failure_mode}.pid"
                gc_script = self.root / f"writer-{failure_mode}.py"
                gc_script.write_text(
                    "import os, time\n"
                    "from pathlib import Path\n"
                    f"{self._atomic_write_snippet(ready, 'str(os.getpid())')}\n"
                    "time.sleep(60)\n",
                    encoding="utf-8",
                )
                fast_script = self.root / f"fast-{failure_mode}.py"
                fast_script.write_text(
                    "import json, os, sys, time\n"
                    "from pathlib import Path\n"
                    f"ready = Path({str(ready)!r})\n"
                    "end = time.monotonic() + 3.0\n"
                    "while time.monotonic() < end:\n"
                    "    if ready.is_file():\n"
                    "        try:\n"
                    "            if ready.read_text(encoding='utf-8').strip().isdigit(): break\n"
                    "        except FileNotFoundError:\n"
                    "            pass\n"
                    "    time.sleep(0.01)\n"
                    "out = Path(sys.argv[1]); out.mkdir(parents=True, exist_ok=True)\n"
                    "rec_path = out / 'receipt.json'\n"
                    "tmp_path = rec_path.with_name(f'.{rec_path.name}.{os.getpid()}.tmp')\n"
                    f"tmp_path.write_text(json.dumps({{'complete': True, 'checks': {expected_by_stage['p123']!r}}}), encoding='utf-8')\n"
                    "os.replace(tmp_path, rec_path)\n",
                    encoding="utf-8",
                )

                def fake_cmd(stage, args, out_dir, builtin_prefix, *, stage_ghc_jobs=None, lock_dir=None):
                    if stage == "design":
                        return [sys.executable, "-B", str(gc_script)]
                    return [sys.executable, "-B", str(fast_script), str(out_dir / stage)]

                orig_start = threading.Thread.start
                orig_save = run_suite.save_json
                starts = 0

                def fail_second_start(self_t):
                    nonlocal starts
                    starts += 1
                    if starts == 2:
                        self._wait_pid_file(ready, timeout=3.0, msg=f"writer ({failure_mode})")
                        raise RuntimeError("injected thread start error")
                    return orig_start(self_t)

                def fail_stage_save(path, payload):
                    if path == out.resolve() / "receipt.json" and "p123" in payload.get("stages", {}):
                        raise OSError("injected save failure")
                    return orig_save(path, payload)

                ctx_mgr = (
                    patch.object(threading.Thread, "start", fail_second_start)
                    if failure_mode == "second_start"
                    else patch.object(run_suite, "save_json", side_effect=fail_stage_save)
                )
                with patch.object(run_suite, "stage_command", side_effect=fake_cmd), ctx_mgr, \
                        patch.dict(os.environ, {}, clear=False):
                    os.environ.pop("MLF_TEST_EXACT", None)
                    with self.assertRaises((RuntimeError, OSError)):
                        run_suite.main([
                            "--suite", "design,p123",
                            "--producer", str(self.producer),
                            "--source", str(self.source),
                            "--ghc-jobs", "4",
                            "--output", str(out),
                        ])

                # Immediately probe global lock from another process: writer MUST already be dead!
                probe = subprocess.run(
                    [sys.executable, "-c",
                     "import fcntl, os, sys; "
                     f"f = open({str(lock_path)!r}, 'a+'); "
                     "fcntl.flock(f, fcntl.LOCK_EX | fcntl.LOCK_NB); "
                     f"pid = int(open({str(ready)!r}).read().strip()); "
                     "alive = True\n"
                     "try: os.kill(pid, 0)\n"
                     "except ProcessLookupError: alive = False\n"
                     "fcntl.flock(f, fcntl.LOCK_UN); f.close(); "
                     "sys.exit(0 if not alive else 1)"],
                    check=False,
                )
                self.assertEqual(probe.returncode, 0, "global lock released while writer still alive")

    def test_parallel_partial_failure_preserves_completed_checks_in_canonical_order(self):
        """P2: both serial and parallel preserve verified passed prefix from failed stage, rejecting unknown/duplicate IDs."""
        import receipt_adapter

        stages = run_suite.stage_definitions("standalone")
        expected_by_stage = {name: labels for name, _, _, labels in stages}
        suites = tomllib.loads((run_suite.ROOT / "tests/external-suites.toml").read_text(encoding='utf-8'))
        spec = suites["patricia-controls"]
        focused_prefix = expected_by_stage["focused"][:2]
        noisy_focused = [focused_prefix[0], focused_prefix[1], "unknown-bogus-check", focused_prefix[0]]
        expected_passed_ids = [
            run_suite.identity(run_suite.PREFIX, f"focused/{lbl}") for lbl in focused_prefix
        ] + [
            run_suite.identity(run_suite.PREFIX, f"design/{lbl}") for lbl in expected_by_stage["design"]
        ]
        available = [run_suite.identity(run_suite.PREFIX, f"focused/{lbl}") for lbl in expected_by_stage["focused"]] + [
            run_suite.identity(run_suite.PREFIX, f"design/{lbl}") for lbl in expected_by_stage["design"]
        ]

        imported_by_jobs = {}
        for jobs in (1, 4):
            with self.subTest(ghc_jobs=jobs):
                out = self.root / f"partial-prefix-j{jobs}"
                done_design = threading.Event()

                def fake_run(stage, argv, env):
                    stage_out = Path(argv[argv.index("--output") + 1])
                    if stage == "design":
                        self.write_stage_receipt(stage_out, expected_by_stage["design"], complete=True)
                        done_design.set()
                        return 0
                    if jobs > 1:
                        done_design.wait(timeout=3.0)
                    self.write_stage_receipt(stage_out, noisy_focused, complete=False)
                    return 1

                with patch.object(run_suite, "run_stage_process", side_effect=fake_run), \
                        patch.dict(os.environ, {}, clear=False):
                    os.environ.pop("MLF_TEST_EXACT", None)
                    with self.assertRaisesRegex(RuntimeError, "focused"):
                        run_suite.main([
                            "--suite", "focused,design",
                            "--producer", str(self.producer),
                            "--source", str(self.source),
                            "--ghc-jobs", str(jobs),
                            "--output", str(out),
                        ])
                rec = json.loads((out / "receipt.json").read_text(encoding="utf-8"))
                self.assertFalse(rec["complete"])
                self.assertEqual(rec["failed_stage"], "focused")
                evidence = {"expected_ids": list(available), "started_ids": [], "results": []}
                receipt_adapter.import_results(
                    out / "receipt.json", None, spec, evidence, 1, set(available), exact=None
                )
                passed_ids = [r["id"] for r in evidence["results"] if r["status"] == "pass"]
                imported_by_jobs[jobs] = passed_ids
                if jobs == 1:
                    # Serial stops at focused before reaching design; still retains verified focused prefix.
                    self.assertEqual(
                        passed_ids,
                        [run_suite.identity(run_suite.PREFIX, f"focused/{lbl}") for lbl in focused_prefix],
                    )
                else:
                    # Parallel retains BOTH completed design AND verified focused prefix in canonical order.
                    self.assertEqual(passed_ids, expected_passed_ids)

        # P2-3 negative controls: non-list checks container and skipped-first pseudo-prefix must yield 0 passes.
        for bad_label, bad_checks in (
            ("dict-container", {expected_by_stage["focused"][0]: False}),
            ("missing-first-item", [expected_by_stage["focused"][1]]),
        ):
            with self.subTest(bad_checks=bad_label):
                out_bad = self.root / f"bad-prefix-{bad_label}"

                def fake_bad(stage, argv, env):
                    stage_out = Path(argv[argv.index("--output") + 1])
                    stage_out.mkdir(parents=True, exist_ok=True)
                    (stage_out / "receipt.json").write_text(
                        json.dumps({"complete": False, "checks": bad_checks}) + "\n", encoding="utf-8"
                    )
                    return 1

                with patch.object(run_suite, "run_stage_process", side_effect=fake_bad), \
                        patch.dict(os.environ, {}, clear=False):
                    os.environ.pop("MLF_TEST_EXACT", None)
                    with self.assertRaisesRegex(RuntimeError, "focused"):
                        run_suite.main([
                            "--suite", "focused",
                            "--producer", str(self.producer),
                            "--source", str(self.source),
                            "--ghc-jobs", "1",
                            "--output", str(out_bad),
                        ])
                rec = json.loads((out_bad / "receipt.json").read_text(encoding="utf-8"))
                self.assertFalse(rec["complete"])
                self.assertEqual(rec["checks"], [], f"{bad_label} must not emit fabricated pass rows")

    def test_tainted_workspace_blocks_serial_single_concurrent_and_preserves_marker(self):
        """P1-2: isolated lock root; existing taint marker blocks serial/single/concurrent & standalone without mutating marker."""
        taint_path = self.lock_dir / run_suite.TAINT_FILENAME
        taint_path.parent.mkdir(parents=True, exist_ok=True)
        sentinel = "prior-unconfirmed-attempt-keep-me\n"
        taint_path.write_text(sentinel, encoding="utf-8")
        for suite_arg, jobs in (("design", "1"), ("design,focused", "1"), ("design,focused", "4")):
            with self.subTest(suite=suite_arg, jobs=jobs), \
                    patch.object(run_suite, "run_stage_process") as launch, \
                    patch.dict(os.environ, {}, clear=False):
                os.environ.pop("MLF_TEST_EXACT", None)
                with self.assertRaisesRegex(RuntimeError, "tainted"):
                    run_suite.main([
                        "--suite", suite_arg,
                        "--producer", str(self.producer),
                        "--source", str(self.source),
                        "--ghc-jobs", jobs,
                        "--output", str(self.root / f"taint-{suite_arg.replace(',', '_')}-j{jobs}"),
                    ])
                launch.assert_not_called()
                self.assertEqual(taint_path.read_text(encoding="utf-8"), sentinel)

        # Standalone caller passing --lock-dir without valid suite token must be rejected.
        res = subprocess.run(
            [sys.executable, "-B", str(run_suite.HERE / "run_fingerprint.py"),
             "--producer", str(self.producer), "--source", str(run_suite.ROOT),
             "--output", str(self.root / "fp-bypass"), "--lock-dir", str(self.root / "fake-lock")],
            capture_output=True, text=True, check=False,
        )
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("--lock-dir is reserved", res.stderr)

        # Standalone child script with default global lock must also reject tainted workspace (isolated ROOT).
        fake_root = self.root / "fake-repo"
        (fake_root / ".mlf-build").mkdir(parents=True)
        (fake_root / "tools").symlink_to(run_suite.ROOT / "tools")
        (fake_root / ".mlf-build" / run_suite.TAINT_FILENAME).write_text(sentinel, encoding="utf-8")
        probe = subprocess.run(
            [sys.executable, "-B", "-c",
             f"import sys; from pathlib import Path; "
             f"sys.path.insert(0, {str(run_suite.HERE)!r}); "
             f"import run_fingerprint as rf; "
             f"rf.ROOT = Path({str(fake_root)!r}); "
             f"sys.argv = ['run_fingerprint.py', '--producer', {str(self.producer)!r}, "
             f"'--source', {str(run_suite.ROOT)!r}, '--output', {str(self.root / 'fp-taint')!r}]; "
             f"rf.main()"],
            capture_output=True, text=True, check=False,
        )
        self.assertNotEqual(probe.returncode, 0)
        self.assertIn("tainted", probe.stderr)
        self.assertEqual((fake_root / ".mlf-build" / run_suite.TAINT_FILENAME).read_text(encoding="utf-8"), sentinel)

    def test_watcher_oserror_keeps_launch_unconfirmed_and_retains_taint_marker(self):
        """P1-2: watcher OSError skips token/clean confirmation, leaving taint marker on disk."""
        out = self.root / "watcher-err-out"
        taint_path = self.lock_dir / run_suite.TAINT_FILENAME
        stage_script = self.root / "slow_stage.py"
        stage_script.write_text("import time; time.sleep(60)\n", encoding="utf-8")

        def fake_cmd(stage, args, out_dir, builtin_prefix, *, stage_ghc_jobs=None, lock_dir=None):
            return [sys.executable, "-B", str(stage_script)]

        if hasattr(os, "waitid"):
            watch_patch = patch("os.waitid", side_effect=OSError("injected waitid error"))
        else:
            class _BadKqueue:
                def control(self, *_a, **_kw):
                    raise OSError("injected kqueue error")

                def close(self):
                    pass

            watch_patch = patch.object(run_suite.select_mod, "kqueue", return_value=_BadKqueue())

        with patch.object(run_suite, "stage_command", side_effect=fake_cmd), \
                watch_patch, patch.dict(os.environ, {}, clear=False):
            os.environ.pop("MLF_TEST_EXACT", None)
            with self.assertRaisesRegex(OSError, "injected"):
                run_suite.main([
                    "--suite", "design",
                    "--producer", str(self.producer),
                    "--source", str(self.source),
                    "--ghc-jobs", "1",
                    "--output", str(out),
                ])
        self.assertTrue(taint_path.is_file(), "taint marker was wrongly deleted after unconfirmed watcher OSError")

    def test_sigterm_before_or_during_final_complete_replace_exits_143_without_pass(self):
        """P1-1: SIGTERM after complete=true tmp write or during replace exits 143, prints no PASS, leaves complete=false."""
        stages = run_suite.stage_definitions("standalone")
        expected_by_stage = {name: labels for name, _, _, labels in stages}
        for jobs in (1, 4):
            for inject_point in ("after_write", "during_replace", "control"):
                with self.subTest(ghc_jobs=jobs, inject_point=inject_point):
                    out = self.root / f"commit-j{jobs}-{inject_point}"
                    orig_write_text = Path.write_text
                    orig_replace = Path.replace
                    injected = [False]

                    def fake_run(stage, argv, env):
                        stage_out = Path(argv[argv.index("--output") + 1])
                        self.write_stage_receipt(stage_out, expected_by_stage[stage], complete=True)
                        return 0

                    def _is_final_complete_payload(text):
                        obj = json.loads(text)
                        return (
                            isinstance(obj, dict)
                            and obj.get("complete") is True
                            and set(obj.get("stages", {}).keys()) == {"design", "p123"}
                        )

                    def hooked_write_text(self_path, data, *a, **kw):
                        res = orig_write_text(self_path, data, *a, **kw)
                        if (
                            inject_point == "after_write"
                            and not injected[0]
                            and self_path == out.resolve() / "receipt.json.tmp"
                            and _is_final_complete_payload(data)
                        ):
                            injected[0] = True
                            os.kill(os.getpid(), signal.SIGTERM)
                        return res

                    def hooked_replace(self_path, target):
                        if (
                            inject_point == "during_replace"
                            and not injected[0]
                            and self_path == out.resolve() / "receipt.json.tmp"
                            and Path(target) == out.resolve() / "receipt.json"
                            and _is_final_complete_payload(self_path.read_text(encoding="utf-8"))
                        ):
                            injected[0] = True
                            os.kill(os.getpid(), signal.SIGTERM)
                        return orig_replace(self_path, target)

                    stdout_buf = io.StringIO()
                    with patch.object(run_suite, "run_stage_process", side_effect=fake_run), \
                            patch.object(Path, "write_text", hooked_write_text), \
                            patch.object(Path, "replace", hooked_replace), \
                            patch("sys.stdout", stdout_buf), \
                            patch.dict(os.environ, {}, clear=False):
                        os.environ.pop("MLF_TEST_EXACT", None)
                        argv = [
                            "--suite", "design,p123",
                            "--producer", str(self.producer),
                            "--source", str(self.source),
                            "--ghc-jobs", str(jobs),
                            "--output", str(out),
                        ]
                        if inject_point == "control":
                            rc = run_suite.main(argv)
                            self.assertEqual(rc, 0)
                            self.assertIn("PASS Patricia controls:", stdout_buf.getvalue())
                            rec = json.loads((out / "receipt.json").read_text(encoding="utf-8"))
                            self.assertTrue(rec["complete"])
                        else:
                            with self.assertRaises(SystemExit) as ctx:
                                run_suite.main(argv)
                            self.assertTrue(injected[0], f"failed to inject {inject_point}")
                            self.assertEqual(ctx.exception.code, 128 + int(signal.SIGTERM))
                            self.assertNotIn("PASS Patricia controls:", stdout_buf.getvalue())
                            rec = json.loads((out / "receipt.json").read_text(encoding="utf-8"))
                            self.assertFalse(rec["complete"])
                            self.assertFalse((out / "receipt.json.tmp").exists())

        # Simultaneous non-cancel stage exception + external signal must preserve original error and exit 128+sig.
        out_mix = self.root / "stage-err-plus-sig"

        def fail_with_sig(stage, argv, env):
            os.kill(os.getpid(), signal.SIGTERM)
            raise RuntimeError("boom-stage-error")

        err_buf = io.StringIO()
        with patch.object(run_suite, "run_stage_process", side_effect=fail_with_sig), \
                patch("sys.stderr", err_buf), \
                patch.dict(os.environ, {}, clear=False):
            os.environ.pop("MLF_TEST_EXACT", None)
            with self.assertRaises(SystemExit) as ctx:
                run_suite.main([
                    "--suite", "design",
                    "--producer", str(self.producer),
                    "--source", str(self.source),
                    "--ghc-jobs", "1",
                    "--output", str(out_mix),
                ])
        self.assertEqual(ctx.exception.code, 128 + int(signal.SIGTERM))
        self.assertIn("boom-stage-error", err_buf.getvalue())
        rec = json.loads((out_mix / "receipt.json").read_text(encoding="utf-8"))
        self.assertFalse(rec["complete"])
        self.assertIn("boom-stage-error", rec["error"])

        # P2-1: publish_complete_receipt must restore caller's prior sigmask (e.g. pre-blocked SIGINT).
        if hasattr(signal, "pthread_sigmask"):
            saved_mask = signal.pthread_sigmask(signal.SIG_BLOCK, {signal.SIGINT})
            try:
                coord = run_suite._StageCoordinator()
                rf = self.root / "sigmask-receipt.json"
                rec_sm = {"complete": False, "stages": {}}
                run_suite.publish_complete_receipt(rf, rec_sm, coord, 0.1)
                current_mask = signal.pthread_sigmask(signal.SIG_BLOCK, set())
                self.assertIn(signal.SIGINT, current_mask)
                self.assertTrue(rec_sm["complete"])
            finally:
                signal.pthread_sigmask(signal.SIG_SETMASK, saved_mask)

    def test_kqueue_fallback_branch_without_waitid_and_selection_preserved(self):
        """P1-4: hiding os.waitid exercises select_mod.kqueue() without shadowing receipt_selection.select."""
        self.assertIsNot(run_suite.select_mod, run_suite.select)
        had_waitid = hasattr(os, "waitid")
        orig_waitid = getattr(os, "waitid", None)
        if had_waitid:
            delattr(os, "waitid")
        try:
            coord = run_suite._StageCoordinator(cancel_grace=0.1)
            if hasattr(run_suite.select_mod, "kqueue"):
                # Real kernel kqueue path (macOS / BSD).
                rc = coord.run_process([sys.executable, "-c", "raise SystemExit(0)"], self.root, os.environ.copy())
                self.assertEqual(rc, 0)
                self.assertTrue(coord.cleanup_confirmed)
            else:
                # Linux lacks kernel kqueue; inject a minimal fake onto select_mod to verify
                # unshadowed import separation and kqueue branch dispatch (not kernel kqueue).
                kqueue_calls = []

                class _FakeKqueue:
                    def __init__(self):
                        self.pid = None
                        self.closed = False

                    def control(self, changelist, max_events, timeout=None):
                        if changelist:
                            self.pid = changelist[0][0]
                            kqueue_calls.append(("register", self.pid))
                            return []
                        kqueue_calls.append(("poll", self.pid))
                        # Poll non-reaping via saved orig_waitid so real child finishes before returning event.
                        if orig_waitid is not None and self.pid is not None:
                            if orig_waitid(os.P_PID, self.pid, os.WEXITED | os.WNOHANG | os.WNOWAIT) is not None:
                                return [("exited", self.pid)]
                            time.sleep(0.01)
                            return []
                        return [("exited", self.pid)]

                    def close(self):
                        self.closed = True
                        kqueue_calls.append(("close", self.pid))

                def _fake_kevent(ident, *, filter, flags, fflags):
                    return (ident, filter, flags, fflags)

                with patch.object(run_suite.select_mod, "kqueue", _FakeKqueue, create=True), \
                        patch.object(run_suite.select_mod, "kevent", _fake_kevent, create=True), \
                        patch.object(run_suite.select_mod, "KQ_FILTER_PROC", 1, create=True), \
                        patch.object(run_suite.select_mod, "KQ_EV_ADD", 2, create=True), \
                        patch.object(run_suite.select_mod, "KQ_NOTE_EXIT", 4, create=True):
                    rc = coord.run_process([sys.executable, "-c", "raise SystemExit(0)"], self.root, os.environ.copy())
                self.assertEqual(rc, 0)
                self.assertTrue(coord.cleanup_confirmed)
                self.assertTrue(any(tag == "register" for tag, _ in kqueue_calls), kqueue_calls)
                self.assertTrue(any(tag == "close" for tag, _ in kqueue_calls), kqueue_calls)
        finally:
            if had_waitid:
                setattr(os, "waitid", orig_waitid)

        # Ensure receipt_selection.select still powers --framework-list and exact selection.
        buf = io.StringIO()
        exact = run_suite.identity(run_suite.PREFIX, "design/" + run_suite.run_design_controls.LABELS[0])
        with patch.dict(os.environ, {"MLF_TEST_ID_PREFIX": run_suite.PREFIX, "MLF_TEST_EXACT": exact}), \
                patch("sys.stdout", buf):
            self.assertEqual(run_suite.main(["--framework-list"]), 0)
        self.assertEqual(json.loads(buf.getvalue()), [exact])

    @unittest.skipUnless(sys.platform == "linux", "Linux PR_SET_CHILD_SUBREAPER tree enforcement")
    def test_linux_concurrent_launches_confirm_individually_and_clear_taint_only_when_all_finish(self):
        """P1-1: sibling B still active must NOT fail healthy A; global cleanup_confirmed turns True only after B exits."""
        coord = run_suite._StageCoordinator(token_dir=self.root / "conc-tokens")
        b_ready = self.root / "b.ready"
        b_release = self.root / "b.release"
        b_script = self.root / "stage_b.py"
        b_script.write_text(
            "import os, time; from pathlib import Path\n"
            f"{self._atomic_write_snippet(b_ready, repr('ready'))}\n"
            f"rel = Path({str(b_release)!r})\n"
            "end = time.monotonic() + 5.0\n"
            "while time.monotonic() < end:\n"
            "    if rel.is_file():\n"
            "        try:\n"
            "            if rel.read_text(encoding='utf-8').strip(): break\n"
            "        except FileNotFoundError:\n"
            "            pass\n"
            "    time.sleep(0.01)\n",
            encoding="utf-8",
        )
        b_rc = []
        b_err = []

        def run_b():
            try:
                b_rc.append(coord.run_process([sys.executable, "-B", str(b_script)], self.root, os.environ.copy()))
            except BaseException as exc:
                b_err.append(exc)

        t_b = threading.Thread(target=run_b)
        t_b.start()
        try:
            self.assertEqual(self._wait_nonempty_text(b_ready, timeout=3.0), "ready", "stage B did not start")
            # A finishes cleanly while B is still running -> A MUST return 0, global still unconfirmed!
            rc_a = coord.run_process([sys.executable, "-B", "-c", "raise SystemExit(0)"], self.root, os.environ.copy())
            self.assertEqual(rc_a, 0)
            self.assertFalse(coord.cleanup_confirmed, "global cleanup_confirmed must stay False while B is running")
        finally:
            self._atomic_write_text(b_release, "go")
            t_b.join(timeout=5.0)
        self.assertEqual(b_err, [])
        self.assertEqual(b_rc, [0])
        self.assertTrue(coord.cleanup_confirmed, "global cleanup_confirmed must become True once both A and B finish")

        # Missing token (launcher exits without writing token) must fail this launch AND keep taint on disk.
        out_missing = self.root / "missing-token-out"
        taint_path = self.lock_dir / run_suite.TAINT_FILENAME
        with patch.object(run_suite, "_has_valid_token", return_value=False), \
                patch.object(run_suite, "stage_command", return_value=[sys.executable, "-B", "-c", "raise SystemExit(0)"]), \
                patch.dict(os.environ, {}, clear=False):
            os.environ.pop("MLF_TEST_EXACT", None)
            with self.assertRaisesRegex(RuntimeError, "failed to confirm ECHILD"):
                run_suite.main([
                    "--suite", "design",
                    "--producer", str(self.producer),
                    "--source", str(self.source),
                    "--ghc-jobs", "1",
                    "--output", str(out_missing),
                ])
        self.assertTrue(taint_path.is_file(), "missing reaped token must retain taint marker")

    @unittest.skipUnless(sys.platform == "linux", "Linux PR_SET_CHILD_SUBREAPER tree enforcement")
    def test_linux_subreaper_reaps_escaped_grandchild_when_stage_exits_early(self):
        ready = self.root / "escaped-gc.pid"
        stage_script = self.root / "early_exit_stage.py"
        gc_code = (
            "import os, signal, time; from pathlib import Path; "
            "signal.signal(signal.SIGTERM, signal.SIG_IGN); "
            f"{self._atomic_write_snippet(ready, 'str(os.getpid())')}; "
            "time.sleep(60)"
        )
        stage_script.write_text(
            "import os, signal, subprocess, sys, time\n"
            "from pathlib import Path\n"
            f"gc = subprocess.Popen([sys.executable, '-c', {gc_code!r}], start_new_session=True)\n"
            f"ready = Path({str(ready)!r})\n"
            "end = time.monotonic() + 3.0\n"
            "while time.monotonic() < end:\n"
            "    if ready.is_file():\n"
            "        try:\n"
            "            if ready.read_text(encoding='utf-8').strip().isdigit(): break\n"
            "        except FileNotFoundError:\n"
            "            pass\n"
            "    time.sleep(0.01)\n"
            "raise SystemExit(0)\n",
            encoding="utf-8",
        )
        coord = run_suite._StageCoordinator(token_dir=self.root / "tokens")
        rc = coord.run_process([sys.executable, "-B", str(stage_script)], self.root, os.environ.copy())
        self.assertEqual(rc, 126, "subreaper must fail closed when a detached descendant outlives stage")
        self.assertTrue(coord.cleanup_confirmed)
        gc_pid = self._wait_pid_file(ready, timeout=1.0, msg="escaped grandchild")
        self.assertTrue(self._pid_dead(gc_pid))


if __name__ == "__main__":
    unittest.main()
