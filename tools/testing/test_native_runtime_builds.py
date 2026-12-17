#!/usr/bin/env python3
"""Check the invocation-local object sharing boundary without compiling the runtime."""
from collections import Counter
from contextlib import redirect_stdout
import importlib.util
import io
import json
import subprocess
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

SPEC = importlib.util.spec_from_file_location("native_runtime", Path(__file__).with_name("native-runtime.py"))
runtime = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(runtime)


class NativeRuntimeBuilds(unittest.TestCase):
    def test_profile_is_not_a_compile_input_but_flags_are(self):
        calls = []
        with tempfile.TemporaryDirectory() as temp:
            output = Path(temp)

            def build(argv, target):
                calls.append(argv)
                target.write_bytes(repr(argv).encode())

            with patch.object(runtime, "compile_runtime_object", side_effect=build):
                profiles = {"compact", "verify", "o0", "audit", "asan-ubsan"}
                result = runtime.compile_runtime_objects("clang", output, ["-I/dep"], profiles)
                self.assertEqual(len(calls), 4)
                self.assertEqual(set(result), profiles)
                self.assertEqual(result["compact"].read_bytes(), result["verify"].read_bytes())
                self.assertEqual(len({path.read_bytes() for path in result.values()}), 4)
                self.assertNotEqual(result["compact"], result["verify"])
                self.assertTrue(all("-I/dep" in args for args in calls))

                # Even at the same output path, a new invocation compiles the
                # current argv rather than trusting a previous profile's file.
                result["compact"].write_bytes(b"unusable old output")
                result["verify"].write_bytes(b"unusable old output")
                with patch.dict(runtime.PROFILES, verify=["-O2", "-DOTHER_CONFIG"]):
                    new = runtime.compile_runtime_objects("clang", output, ["-I/dep"], {"compact", "verify"})
                self.assertEqual(len(calls), 6)
                self.assertNotEqual(new["compact"].read_bytes(), new["verify"].read_bytes())
                self.assertIn(b"-DOTHER_CONFIG", new["verify"].read_bytes())
                self.assertEqual(runtime.sanitize_env("verify")["MLF_GC_VERIFY"], "2")

    def test_failure_cannot_use_an_old_object(self):
        with tempfile.TemporaryDirectory() as temp:
            directory = Path(temp)
            objects = directory / "runtime-objects"
            objects.mkdir()
            for name in ("compact", "verify"):
                (objects / f"mlf_runtime_{name}.o").write_bytes(b"old output")
            with patch.object(runtime, "compile_runtime_object", side_effect=RuntimeError("compiler failed")):
                with self.assertRaisesRegex(RuntimeError, "compiler failed"):
                    runtime.compile_runtime_objects("clang", directory, [], {"compact", "verify"})

    def test_exact_split_only_builds_distinct_providers_and_still_runs_each_profile(self):
        case = "native-runtime/split-archives"
        with tempfile.TemporaryDirectory() as temp:
            output = Path(temp)
            cc = "/fake/clang"

            def exercise():
                builds = []

                def build(argv, target):
                    builds.append(argv)
                    target.write_bytes(repr(argv).encode())

                with patch.object(runtime.sys, "argv", ["native-runtime.py", str(output)]), \
                        patch.dict(runtime.os.environ, {"MLF_TEST_EXACT": case, "CC": cc, "MLF_TEST_EVENTS": ""}), \
                        patch.object(runtime.shutil, "which", return_value=cc), \
                        patch.object(runtime, "resolve_native_flags", return_value=(["-I/deps"], ["-lgmp"])), \
                        patch.object(runtime, "resolve_archiver", return_value="/fake/ar"), \
                        patch.object(runtime, "compile_runtime_object", side_effect=build), \
                        patch.object(runtime.subprocess, "run", return_value=subprocess.CompletedProcess([], 0, stdout="")), \
                        patch.object(runtime, "run_probe", return_value=subprocess.CompletedProcess([], 0)) as probe, \
                        patch.object(runtime, "sha256_file", return_value="fixture-sha"), \
                        redirect_stdout(io.StringIO()):
                    self.assertEqual(runtime.main(), 0)
                receipt = json.loads((output / "receipt.json").read_text())
                self.assertEqual(receipt["cases"], {case: {"status": "pass", "checks": 29,
                                                          "profiles": ["compact", "verify", "asan-ubsan"]}})
                self.assertEqual(Counter(call.args[2] for call in probe.call_args_list),
                                 {"compact": 10, "verify": 8, "asan-ubsan": 8})
                # An umbrella is used here only with an explicit split-provider
                # macro, not as a normal per-profile runtime object.
                self.assertCountEqual(
                    [next((arg for arg in argv if arg.startswith("-DMLF_RUNTIME_EXTERNAL_")), None)
                     for argv in builds if Path(argv[-1]).name == "mlf_runtime.c"],
                    ["-DMLF_RUNTIME_EXTERNAL_SYS=1", "-DMLF_RUNTIME_EXTERNAL_PROCESS_SUPERVISOR=1"],
                )
                self.assertTrue(all("-I/deps" in argv for argv in builds))
                return builds

            builds = exercise()
            self.assertEqual(len(builds), 10)
            split = output / "split-archives"
            providers = ("core.o", "sys.o", "supervisor.o", "sys_stub.o")
            for name in providers:
                compact = (split / "compact" / name).read_bytes()
                self.assertEqual(compact, (split / "verify" / name).read_bytes())
                sanitized = (split / "asan-ubsan" / name).read_bytes()
                self.assertNotEqual(compact, sanitized)
                self.assertIn(b"-fsanitize=address,undefined", sanitized)
            self.assertNotEqual((split / "compact" / "umbrella_ext_sys.o").read_bytes(),
                                (split / "compact" / "umbrella_ext_sup.o").read_bytes())

            # Run the very same selection in a retained output directory. A
            # change in verify's compile flags must compile all its providers.
            with patch.dict(runtime.PROFILES, verify=["-O2", "-DOTHER_CONFIG"]):
                builds = exercise()
            self.assertEqual(len(builds), 14)
            for name in providers:
                verify = (split / "verify" / name).read_bytes()
                self.assertIn(b"-DOTHER_CONFIG", verify)
                self.assertNotEqual(verify, (split / "compact" / name).read_bytes())


if __name__ == "__main__":
    unittest.main()
