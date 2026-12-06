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
        self.assertEqual([row["id"] for row in receipt["checks"]], receipt["planned_checks"])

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


if __name__ == "__main__":
    unittest.main()
