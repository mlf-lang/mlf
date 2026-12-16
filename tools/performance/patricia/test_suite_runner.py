"""Unit controls for the unified Patricia suite dispatcher."""

import io
import json
import os
from pathlib import Path
import tempfile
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
        self.producer.mkdir()
        self.source.mkdir()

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

    def test_graft_depth_only_reaches_graph(self):
        for depth in (32, 64):
            options = [] if depth == 32 else ["--graft-depth", "64"]
            args = run_suite.build_parser(False).parse_args([
                "--producer", str(self.producer), "--output", str(self.output), *options])
            for stage, *_ in run_suite.stage_definitions("standalone"):
                argv = run_suite.stage_command(stage, args, self.output, self.root / "builtin")
                if stage == "graph":
                    self.assertEqual(argv[argv.index("--graft-depth") + 1], str(depth))
                else:
                    self.assertNotIn("--graft-depth", argv)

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

        suites = json.loads((run_suite.ROOT / "tests/external-suites.json").read_text(encoding="utf-8"))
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

        suites = json.loads((run_suite.ROOT / "tests/external-suites.json").read_text(encoding="utf-8"))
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

        suites = json.loads((run_suite.ROOT / "tests/external-suites.json").read_text(encoding="utf-8"))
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


if __name__ == "__main__":
    unittest.main()
