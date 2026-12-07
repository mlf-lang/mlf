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


if __name__ == "__main__":
    unittest.main()
