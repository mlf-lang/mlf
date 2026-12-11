"""Tests for the optional native allocation probe."""
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

import native_allocation_profile as profile


class AllocationProfileTests(unittest.TestCase):
    def test_missing_and_repeated_probes(self):
        original = "define private ptr @mlf.worker.1() {\nentry:\n  ret ptr null\n}\n"
        emitted, present, names = profile.instrument(original)
        self.assertFalse(present)
        self.assertEqual(names, [])
        self.assertTrue(emitted.startswith(original))
        with self.assertRaises(ValueError):
            profile.instrument(emitted)

    def test_changed_headers_are_rejected(self):
        bad = profile.CONSTRUCTOR.replace("%size", "%bytes")
        with self.assertRaises(ValueError):
            profile.instrument(bad)
        with self.assertRaises(ValueError):
            profile.instrument("define private ptr @mlf.allocate.thunk(i64 %n) {\nentry:\n}\n")
        with self.assertRaises(ValueError):
            profile.instrument(profile.CONSTRUCTOR * 2)

    @unittest.skipUnless(shutil.which("clang"), "needs Clang for the counter round trip")
    def test_linked_counts(self):
        fixture = profile.CONSTRUCTOR + "  ret ptr null\n}\n"
        fixture += "define private ptr @mlf.allocate.thunk(ptr %code, i64 %count) {\nentry:\n  ret ptr null\n}\n"
        fixture += """define i32 @main() {
entry:
  call ptr @mlf.allocate.constructor(i64 7, i64 2, i64 32)
  call ptr @mlf.allocate.constructor(i64 7, i64 2, i64 33)
  call ptr @mlf.allocate.constructor(i64 8, i64 1, i64 24)
  call ptr @mlf.allocate.thunk(ptr null, i64 3)
  call ptr @mlf.allocate.thunk(ptr null, i64 80)
  ret i32 0
}
"""
        out, present, names = profile.instrument(fixture)
        self.assertTrue(present)
        self.assertEqual(names, ["allocate.thunk"])
        counters = Path(__file__).with_name("native_allocation_counters.c")
        with tempfile.TemporaryDirectory() as t:
            d = Path(t)
            ir, exe, result = d / "probe.ll", d / "probe", d / "counts"
            ir.write_text(out, encoding="utf-8")
            subprocess.run(["clang", "-O2", "-Wno-override-module", str(ir),
                            str(counters), "-o", str(exe)], check=True)
            subprocess.run([str(exe)], env={**os.environ, "MLF67_ALLOC_SHAPES": str(result)}, check=True)
            self.assertEqual(set(result.read_text().splitlines()),
                             {"c 7 2 2 80", "c 8 1 1 32", "s 5 3 1", "s 5 65 1"})


if __name__ == "__main__":
    unittest.main()
