#!/usr/bin/env python3
"""Unit controls for tools/testing/run.py --batch multi-suite execution."""

import io
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
if str(HERE) not in sys.path:
    sys.path.insert(0, str(HERE))

import run as runner


class RunBatchTests(unittest.TestCase):
    def test_only_the_performance_adapter_reads_json(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp).resolve()
            catalog = root / "catalog.toml"
            performance = root / "tools/performance/phase1-test-suites.json"
            performance.parent.mkdir(parents=True)
            adapter = root / "suite.toml"
            catalog.write_text('external_adapters = ["suite.toml", "tools/performance/phase1-test-suites.json"]\n')
            adapter.write_text('[first]\nkind = "exit"\ncommand = ["true"]\nids = ["first/ok"]\n')
            spec = {"kind": "exit", "command": ["true"], "ids": ["second/ok"]}
            performance.write_text(json.dumps({"second": spec}))
            with patch.object(runner, "ROOT", root), patch.object(runner, "CATALOG", catalog):
                self.assertEqual(list(runner.read_catalog()), ["first", "second"])
                adapter.write_text(json.dumps({"first": spec}))
                with self.assertRaises(ValueError):
                    runner.read_catalog()
                adapter.unlink()
                adapter.with_suffix(".json").write_text(json.dumps({"first": spec}))
                with self.assertRaises(FileNotFoundError):
                    runner.read_catalog()

    def test_batch_executes_suites_in_order_with_single_catalog_load(self):
        catalog = {
            "alpha": {"kind": "exit", "command": ["true"], "ids": ["alpha/ok"]},
            "beta": {"kind": "exit", "command": ["true"], "ids": ["beta/ok"]},
        }
        calls = []

        def fake_execute(name, spec, args, extra):
            calls.append((name, spec, args.python_optimization, args.inherit_process_group, extra))
            return 0

        with patch.object(runner, "read_catalog", return_value=catalog) as mock_read, \
                patch.object(runner, "execute", side_effect=fake_execute):
            code = runner.main(["--python-optimization", "--inherit-process-group", "--batch", "alpha", "beta"])

        self.assertEqual(code, 0)
        self.assertEqual(mock_read.call_count, 1)
        self.assertEqual([c[0] for c in calls], ["alpha", "beta"])
        self.assertTrue(all(c[2] is True and c[3] is True and c[4] == [] for c in calls))

    def test_batch_stops_immediately_on_first_nonzero_exit(self):
        catalog = {
            "first": {"kind": "exit", "command": ["false"], "ids": ["first/fail"]},
            "second": {"kind": "exit", "command": ["true"], "ids": ["second/ok"]},
        }
        executed = []

        def fake_execute(name, spec, args, extra):
            executed.append(name)
            return 7 if name == "first" else 0

        with patch.object(runner, "read_catalog", return_value=catalog), \
                patch.object(runner, "execute", side_effect=fake_execute):
            code = runner.main(["--batch", "first", "second"])

        self.assertEqual(code, 7)
        self.assertEqual(executed, ["first"])

    def test_batch_validates_all_suites_before_executing_any(self):
        catalog = {
            "alpha": {"kind": "exit", "command": ["true"], "ids": ["alpha/ok"]},
        }
        err = io.StringIO()
        with patch.object(runner, "read_catalog", return_value=catalog), \
                patch.object(runner, "execute") as mock_execute, \
                patch("sys.stderr", err):
            code = runner.main(["--batch", "alpha", "unknown-suite"])

        self.assertEqual(code, 2)
        self.assertIn("unknown suite in batch: unknown-suite", err.getvalue())
        mock_execute.assert_not_called()

    def test_batch_rejects_incompatible_flags_and_extra_args(self):
        catalog = {
            "alpha": {"kind": "exit", "command": ["true"], "ids": ["alpha/ok"]},
        }
        invalid_invocations = [
            ["alpha", "--batch", "alpha"],
            ["--batch", "alpha", "--list"],
            ["--batch", "alpha", "--exact", "alpha/ok"],
            ["--batch", "alpha", "--exact", ""],
            ["--batch", "alpha", "--report", "/tmp/report.json"],
            ["--batch", "alpha", "--report", ""],
            ["--batch", "alpha", "--", "--extra"],
        ]
        for argv in invalid_invocations:
            err = io.StringIO()
            with self.subTest(argv=argv), \
                    patch.object(runner, "read_catalog", return_value=catalog), \
                    patch.object(runner, "execute") as mock_execute, \
                    patch("sys.stderr", err):
                code = runner.main(argv)
            self.assertEqual(code, 2)
            self.assertIn("--batch cannot combine", err.getvalue())
            mock_execute.assert_not_called()

    def test_batch_cli_end_to_end_real_suites(self):
        env = {k: v for k, v in os.environ.items() if not k.startswith("MLF_TEST_")}
        completed = subprocess.run(
            [sys.executable, "-B", str(HERE / "run.py"), "--batch", "release-metadata", "release-harness-inventory"],
            cwd=ROOT,
            env=env,
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(completed.returncode, 0, completed.stderr)
        combined = completed.stdout + "\n" + completed.stderr
        self.assertIn("release-metadata: pass", combined)
        self.assertIn("release-harness-inventory: pass", combined)

    def test_backend_id_replacements_and_static_baseline_guards(self):
        catalog = runner.read_catalog()
        expected_counts = {
            "tuple-list-native": 2,
            "async-completion": 37,
            "async-completion-full": 39,
            "async-process": 30,
            "async-task": 76,
            "candidate-smoke-cli": 8,
        }
        self.assertEqual(sum(expected_counts.values()), 192)
        for suite, count in expected_counts.items():
            spec = catalog[suite]
            llvm_ids = runner.declared_ids(spec, [], {})
            self.assertEqual(len(llvm_ids), count, suite)
            self.assertEqual(llvm_ids, spec["ids"], suite)
            # Explicit --backend=llvm overrides inherited MLF_BACKEND=mlf-ncg.
            self.assertEqual(runner.declared_ids(spec, ["--backend=llvm"], {"MLF_BACKEND": "mlf-ncg"}), llvm_ids)
            ncg_ids = runner.declared_ids(spec, ["--backend=mlf-ncg"], {})
            self.assertEqual(len(ncg_ids), count, suite)
            self.assertNotEqual(ncg_ids, llvm_ids, suite)
            self.assertEqual(runner.declared_ids(spec, [], {"MLF_BACKEND": "mlf-ncg"}), ncg_ids)
        self.assertEqual(
            runner.declared_ids(catalog["tuple-list-native"], ["--backend=mlf-ncg"], {}),
            ["tuple-list-native/interpreter", "tuple-list-native/mlf-ncg"],
        )
        self.assertIn(
            "async-completion/target-rejection/wrong-kind/xmlf-to-object",
            runner.declared_ids(catalog["async-completion-full"], ["--backend=mlf-ncg"], {}),
        )
        self.assertIn(
            "async-completion/native/completion_cell_tests",
            runner.declared_ids(catalog["async-completion-full"], ["--backend=mlf-ncg"], {}),
        )
        self.assertIn(
            "async-process/panic-cleanup/mlf-ncg",
            runner.declared_ids(catalog["async-process"], ["--backend=mlf-ncg"], {}),
        )
        self.assertIn(
            "async-task/parity/guards/mlf-ncg/guards-task-selection",
            runner.declared_ids(catalog["async-task"], ["--backend=mlf-ncg"], {}),
        )
        self.assertIn(
            "candidate-smoke-cli/interpreter-and-mlf-ncg/unbounded-integers",
            runner.declared_ids(catalog["candidate-smoke-cli"], ["--backend=mlf-ncg"], {}),
        )
        # Cross-backend --exact is rejected before launching any child process.
        with tempfile.TemporaryDirectory() as tmp:
            err = io.StringIO()
            with patch.object(runner, "execute") as mock_execute, patch("sys.stderr", err):
                code = runner.main([
                    "tuple-list-native", "--exact", "tuple-list-native/llvm",
                    "--report", str(Path(tmp) / "cross.json"), "--", "--backend=mlf-ncg",
                ])
            self.assertEqual(code, 2)
            self.assertIn("unknown case: tuple-list-native/llvm", err.getvalue())
            mock_execute.assert_not_called()

            # Missing/dropped event fails closed with missing_ids populated.
            fake_drop = Path(tmp) / "drop.py"
            fake_drop.write_text(
                "import os\n"
                "with open(os.environ['MLF_TEST_EVENTS'], 'a') as f:\n"
                "    f.write('{\"id\":\"s/a\",\"status\":\"pass\",\"observed_exit\":0}\\n')\n",
                encoding="utf-8",
            )
            drop_spec = {"kind": "events", "command": [sys.executable, "-B", str(fake_drop)], "ids": ["s/a", "s/b"], "exact": True}
            drop_report = Path(tmp) / "drop.json"
            with patch.object(runner, "read_catalog", return_value={"drop": drop_spec}), patch("sys.stderr", io.StringIO()):
                code = runner.main(["drop", "--report", str(drop_report)])
            self.assertNotEqual(code, 0)
            drop_data = json.loads(drop_report.read_text(encoding="utf-8"))
            self.assertFalse(drop_data["complete"])
            self.assertEqual(drop_data["status"], "fail")
            self.assertEqual(drop_data["missing_ids"], ["s/b"])

            # Unknown same-prefix event fails with protocol_error.
            fake_unknown = Path(tmp) / "unknown.py"
            fake_unknown.write_text(
                "import os\n"
                "with open(os.environ['MLF_TEST_EVENTS'], 'a') as f:\n"
                "    f.write('{\"id\":\"s/a\",\"status\":\"pass\",\"observed_exit\":0}\\n')\n"
                "    f.write('{\"id\":\"s/unexpected\",\"status\":\"pass\",\"observed_exit\":0}\\n')\n",
                encoding="utf-8",
            )
            unk_spec = {"kind": "events", "command": [sys.executable, "-B", str(fake_unknown)], "ids": ["s/a"], "exact": True}
            unk_report = Path(tmp) / "unk.json"
            with patch.object(runner, "read_catalog", return_value={"unk": unk_spec}), patch("sys.stderr", io.StringIO()):
                code = runner.main(["unk", "--report", str(unk_report)])
            self.assertNotEqual(code, 0)
            unk_data = json.loads(unk_report.read_text(encoding="utf-8"))
            self.assertFalse(unk_data["complete"])
            self.assertEqual(unk_data["status"], "fail")
            self.assertIn("s/unexpected", unk_data.get("protocol_error", ""))

            # async-completion-full rejects --language-only with exit 2.
            full_report = Path(tmp) / "full.json"
            completed = subprocess.run(
                [sys.executable, "-B", str(HERE / "run.py"), "async-completion-full",
                 "--report", str(full_report), "--", "--language-only"],
                cwd=ROOT,
                capture_output=True,
                text=True,
                timeout=30,
            )
            self.assertEqual(completed.returncode, 2, completed.stderr)
            full_data = json.loads(full_report.read_text(encoding="utf-8"))
            self.assertFalse(full_data["complete"])
            self.assertEqual(full_data["status"], "fail")
            self.assertEqual(len(full_data["missing_ids"]), 39)

    def test_powershell_backend_flag_and_release_suite_replacements(self):
        catalog = runner.read_catalog()
        self.assertEqual(runner.resolve_backend(["-Backend", "mlf-ncg"], {}), "mlf-ncg")
        self.assertEqual(runner.resolve_backend(["-Backend=mlf-ncg"], {}), "mlf-ncg")
        self.assertEqual(runner.resolve_backend(["-Backend", "llvm"], {"MLF_BACKEND": "mlf-ncg"}), "llvm")
        for bad in (["-Backend"], ["-Backend", "mlf-ncg", "-Backend", "llvm"],
                    ["--backend=llvm", "-Backend", "mlf-ncg"], ["-Backend", "unknown"]):
            with self.subTest(bad=bad), self.assertRaises(ValueError):
                runner.resolve_backend(bad, {})

        self.assertIn(
            "self-host/posix/object-fixed-point",
            runner.declared_ids(catalog["self-host-native"], ["--backend=mlf-ncg"], {}),
        )
        self.assertIn(
            "self-host/posix/llvm-fixed-point",
            runner.declared_ids(catalog["self-host-native"], [], {}),
        )
        win_ncg = runner.declared_ids(catalog["windows-release-qualification"], ["-Backend", "mlf-ncg"], {})
        self.assertIn("self-host/windows/emlf-object-fixed-point", win_ncg)
        self.assertIn("self-host/windows/mlfpkg-object-fixed-point", win_ncg)
        self.assertNotIn("self-host/windows/emlf-llvm-fixed-point", win_ncg)
        self.assertIn(
            "sdk/posix/mlf-ncg",
            runner.declared_ids(catalog["sdk-smoke-posix"], ["--backend=mlf-ncg"], {}),
        )
        self.assertIn("bootstrap/windows/pre-pack-audit", catalog["bootstrap-windows-ncg"]["ids"])
        self.assertIn("bootstrap/windows/cross-coff-seed", catalog["bootstrap-windows-ncg"]["ids"])


if __name__ == "__main__":
    unittest.main()
