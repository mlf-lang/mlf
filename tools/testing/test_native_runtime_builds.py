#!/usr/bin/env python3
"""Check the invocation-local object sharing boundary without compiling the runtime."""
import importlib.util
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


if __name__ == "__main__":
    unittest.main()
