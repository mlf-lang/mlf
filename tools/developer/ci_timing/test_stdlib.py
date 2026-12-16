#!/usr/bin/env python3
"""Offline installed-library receipt and invocation regression tests."""

import hashlib
import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest


def save(path, **fields):
    raw = json.dumps({"complete": True, **fields}).encode()
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(raw)
    return hashlib.sha256(raw).hexdigest()


def example(root, *, seconds=1.5, second_input="same", equal=True, exit_status="passed"):
    # Absolute recorded paths belong to the runner, not the offline machine.
    producer = "/runner/stdlib-default/"
    directory = root / "stdlib-default"

    def compile_c(dest, opt="-O2"):
        return ["cc", opt, "-c", "/runner/host.c", "-o", dest]

    evidence = {}
    for scope, label, action in [("build", "host", "generate"), ("regeneration", "rebuild-host", "regenerate")]:
        relative = scope + "/receipt.json"
        evidence[producer + relative] = save(
            directory / relative, input_identity="same" if scope == "build" else second_input,
            comparisons=[{"bytes_equal": equal}],
            commands=[{"label": label, "argv": compile_c(scope), "exit_code": 0, "diagnostic_seconds": seconds},
                      {"label": action, "argv": [action], "exit_code": 0, "diagnostic_seconds": 0}])
    native = save(directory / "native/receipt.json", installation_wall_seconds=10,
                  comparisons=[{"bytes_equal": True}], commands=[
                      {"label": p + "-" + name, "argv": args, "exit_code": 0, "wall_seconds": 2}
                      for p in ("first", "fresh")
                      for name, args in [("producer", ["ghc", "-fforce-recomp", "-o", p]),
                                         ("runtime", ["clang", "-c", "runtime.c", "-o", "runtime.o"])]])
    builtin = save(directory / "builtin-verification/receipt.json",
                   commands=[{"label": "fresh-literal", "argv": ["builtin-prelude"], "exit_code": 0}])
    compiler = save(directory / "receipt.json", optimization="2", ghc_jobs=4, ghc={"version": "9.14.1"},
                    commands=[{"log": "shared-codegen.log", "argv": ["ghc", "--make"], "seconds": 3, "exit_code": 0}],
                    builtin_verification={"sha256": builtin},
                    prepared_verification={"kind": "prepared", "input_identity": "same", "evidence": evidence,
                                           "native": {"kind": "installed", "receipt_sha256": native}})
    cases = ["pure", "non-unit"]
    verification = save(
        root / "stdlib-default-controls/receipt.json", producer_receipt=producer + "receipt.json",
        producer_receipt_sha256=compiler, status="passed", framework_selection=None,
        framework_plan=cases, framework_cases_passed=cases,
        commands=[{"name": "control", "argv": compile_c("control", "-O0"), "state": "passed",
                   "exit_code": 0, "seconds": 1}] +
                 [{"name": name, "argv": ["emlf", "InvalidEntry.emlf"], "state": exit_status,
                   "exit_code": 1, "seconds": 0.5} for name in cases])
    for suite, names in [("installed-native-library", cases), ("native-install-verification", ["provider-integrity"])]:
        ids = [suite + "/" + case for case in names]
        save(root / "test-framework" / suite / "run.json", suite=suite, status="pass",
             exit_code=0, expected_ids=ids, missing_ids=[], adapter_receipt={"sha256": verification},
             results=[{"id": identity, "status": "pass", "evidence": case} for identity, case in zip(ids, names)])


class StdlibTiming(unittest.TestCase):
    def setUp(self):
        scratch = tempfile.TemporaryDirectory()
        self.addCleanup(scratch.cleanup)
        self.root = Path(scratch.name)
        example(self.root)

    def report(self, valid=True):
        result = subprocess.run([sys.executable, "-B", str(Path(__file__).with_name("stdlib.py")), self.root],
                                capture_output=True, text=True)
        self.assertEqual(result.returncode, 0 if valid else 2, result.stderr)
        if valid:
            return json.loads(result.stdout)
        self.assertEqual(result.stdout, "")
        self.assertIn("invalid stdlib evidence", result.stderr)

    def test_timed_commands_and_deliberate_repetition(self):
        summary = self.report()
        self.assertEqual(summary["phases"]["library-prepare"]["command_seconds"], 1.5)
        self.assertEqual(summary["phases"]["library-generate-independent"]["command_seconds"], 0)
        self.assertEqual(summary["phases"]["native-prepare-independent"]["command_seconds"], 2)
        self.assertIsNone(summary["phases"]["builtin"]["command_seconds"])
        self.assertEqual(summary["native_installation_wall_seconds_including_commands"], 10)
        self.assertEqual(summary["planned_ids"], summary["executed_ids"])
        self.assertEqual([c["exit_code"] for c in summary["commands"][-2:]], [1, 1])
        self.assertEqual([(r["match"], r["includes_independent_replay"], len(r["members"]))
                          for r in summary["repetitions"]],
                         [("c-output-only", True, 2), ("exact-argv", True, 2), ("exact-argv", False, 2)])

    def test_failed_observation_mixed_inputs_bad_durations_and_byte_mismatch(self):
        for options in ({"exit_status": "failed"}, {"second_input": "changed"}, {"equal": False},
                        {"seconds": -1}, {"seconds": float("nan")}, {"seconds": True}):
            with self.subTest(**options):
                example(self.root, **options)
                self.report(False)

    def test_missing_or_spliced_receipt(self):
        for name in ("build", "regeneration", "native", "builtin-verification", ""):
            with self.subTest(name=name):
                example(self.root)
                path = self.root / "stdlib-default" / name / "receipt.json"
                path.write_bytes(path.read_bytes() + b" ")
                self.report(False)
                path.unlink()
                self.report(False)

    def test_missing_digest_and_plan_drift(self):
        path = self.root / "test-framework/installed-native-library/run.json"
        data = json.loads(path.read_bytes())
        data["adapter_receipt"]["sha256"] = None
        path.write_text(json.dumps(data))
        self.report(False)
        example(self.root)
        data = json.loads(path.read_bytes())
        data["expected_ids"].pop()
        path.write_text(json.dumps(data))
        self.report(False)

    def test_incomplete_or_ambiguous_verification(self):
        path = self.root / "test-framework/native-install-verification/run.json"
        (path.parent / "other.json").write_bytes(path.read_bytes())
        self.report(False)
        path.unlink()
        (path.parent / "other.json").write_text('{"complete": false}')
        self.report(False)


if __name__ == "__main__":
    unittest.main()
