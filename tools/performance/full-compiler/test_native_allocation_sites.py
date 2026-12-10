"""Check the LLVM instrumentation, site-to-counter mapping and failure behavior on malformed input."""
import copy
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest

import native_allocation_sites as tool

IR = """define private ptr @mlf.worker.7(ptr %x) {
entry:
  ; comment with call ptr @mlf.thunk.inline(ptr @mlf.code.6)
  %a = call ptr @mlf.construct.wide(i64 12, i64 4, ptr %x)
  %b = call fastcc ptr @mlf.closure.capture.2(ptr @mlf.code.6, ptr %x)
  ret ptr %a
}
define private ptr @mlf.allocate.thunk(ptr %x) {
entry:
  %c = call ptr @mlf.thunk.inline(ptr @mlf.code.4)
  ret ptr %c
}
define private ptr @mlf.result.7.fast(ptr %x) {
entry:
  %d = call ptr @mlf.thunk.inline(ptr %x)
  ret ptr %d
}
"""


def entry(name, first=0):
    emitted, rows = tool.instrument(name, IR, first)
    return {"name": name, "sites": rows, "first": first,
            "source_sha256": tool.sha(IR.encode()), "instrumented_sha256": tool.sha(emitted.encode())}


class Sites(unittest.TestCase):
    def test_original_lines_and_calls(self):
        emitted, rows = tool.instrument("compiler", IR, 11)
        self.assertEqual(rows, [["mlf.worker.7", 4, "construct.wide", "12", "4"],
                                ["mlf.worker.7", 5, "closure.capture.2", "mlf.code.6", None],
                                ["mlf.result.7.fast", 15, "thunk.inline", None, None]])
        self.assertEqual(emitted.count("call void @mlf67_note_site"), 3)
        self.assertIn("i64 11)\n  %a =", emitted)
        self.assertIn("i64 13)\n  %d =", emitted)
        self.assertEqual(emitted.count("declare void @mlf67_note_site"), 1)
        with self.assertRaises(ValueError):
            tool.instrument("compiler", emitted, 0)

    def test_indices_and_coverage(self):
        a, b = entry("a"), entry("b", 3)
        doc = {"format": 1, "units": [a, b]}
        v = tool.summarize(doc, "0 1\n2 3\n5 2\n")
        self.assertEqual((v["static_sites"], v["executed_sites"], v["direct_calls"]), (6, 3, 6))
        self.assertEqual(v["by_helper"], {"construct.wide": 1, "thunk.inline": 5})
        self.assertEqual(v["sites"][-1], [5, 2, "b", *b["sites"][-1]])
        self.assertEqual(tool.summarize(doc, "")["executed_sites"], 0)
        equal, upper = entry("empty"), entry("last", 0)
        equal["sites"] = []
        self.assertEqual(tool.summarize({"format": 1, "units": [equal, upper]}, "2 1\n")["sites"][0][2], "last")

    def test_rejections(self):
        doc = {"format": 1, "units": [entry("a"), entry("b", 3)]}
        for raw in ("0 0\n", "0 1\n0 1\n", "5 1\n1 1\n", "6 1\n", "0 18446744073709551616\n",
                    "-1 3\n", "1 -1\n", "0\n", "0 1 extra\n", "x y\n", "\n"):
            with self.subTest(raw=raw), self.assertRaises(ValueError):
                tool.summarize(doc, raw)
        for key, value in (("first", -1), ("first", True), ("source_sha256", "xxx"), ("name", "a"),
                           ("name", "../bad"), ("sites", [["mlf.worker.1", 4, "fault", None, None]]),
                           ("sites", [["mlf.worker.2", 1, "thunk.inline", None, "2"]])):
            bad = copy.deepcopy(doc)
            bad["units"][1][key] = value
            with self.subTest(key=key, value=value), self.assertRaises(ValueError):
                tool.validate_map(bad)
        bad = copy.deepcopy(doc)
        bad["units"][1]["sites"][1][1] = bad["units"][1]["sites"][0][1]
        with self.assertRaises(ValueError):
            tool.validate_map(bad)
        with self.assertRaises(ValueError):
            tool.instrument("bad/path", IR, 0)
        with self.assertRaises(ValueError):
            tool.instrument("test", IR, tool.MAX_SITES - 2)

    def test_cli_and_no_overwrite(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = root / "source.ll"
            src.write_text(IR)
            cmd = [sys.executable, "-B", tool.__file__]
            dest = root / "probes"
            subprocess.run([*cmd, "instrument", dest, "one=" + str(src), "two=" + str(src)], check=True)
            doc = json.loads((dest / "sites.json").read_bytes())
            self.assertEqual(doc["units"][1]["first"], 3)
            self.assertEqual((dest / "two.ll").read_bytes().count(b"call void @mlf67_note_site"), 3)
            self.assertEqual((dest / "site_counters.c").read_bytes(), tool.COUNTER.encode())
            counts, result = root / "counts", root / "summary"
            counts.write_bytes(b"0 2\n4 1\n")
            subprocess.run([*cmd, "summarize", dest / "sites.json", counts, result], check=True)
            self.assertEqual(json.loads(result.read_bytes())["direct_calls"], 3)
            saved = result.read_bytes()
            for args in (["summarize", dest / "sites.json", counts, result],
                         ["instrument", dest, "one=" + str(src)]):
                self.assertNotEqual(subprocess.run([*cmd, *args], capture_output=True).returncode, 0)
            self.assertEqual(result.read_bytes(), saved)

    @unittest.skipUnless(sys.platform.startswith("linux") and (shutil.which("clang") or shutil.which("cc")),
                         "the runtime accumulator uses a Unix compiler destructor")
    def test_counter_and_linked_ir(self):
        cc = shutil.which("clang")
        if cc is None:
            self.skipTest("Clang is required to link LLVM IR")
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            original = """define private ptr @mlf.thunk.inline(ptr %x) {
entry:
  ret ptr %x
}
define private ptr @mlf.worker.0(ptr %x) {
entry:
  %r = call ptr @mlf.thunk.inline(ptr %x)
  ret ptr %r
}
define i32 @main() {
entry:
  %a = call ptr @mlf.worker.0(ptr null)
  %b = call ptr @mlf.worker.0(ptr %a)
  ret i32 0
}
"""
            ir, rows = tool.instrument("sample", original, 0)
            self.assertEqual(len(rows), 1)
            (root / "unit.ll").write_text(ir)
            (root / "counters.c").write_text(tool.COUNTER)
            subprocess.run([cc, "-O2", "-Wno-override-module", root / "unit.ll", root / "counters.c",
                            "-o", root / "program"], check=True)
            counts = root / "counts"
            env = dict(os.environ, MLF67_ALLOC_SHAPES=str(counts))
            subprocess.run([root / "program"], env=env, check=True)
            self.assertEqual(counts.read_bytes(), b"0 2\n")
            self.assertNotEqual(subprocess.run([root / "program"], env=env, cwd=root, capture_output=True).returncode, 0)
            self.assertEqual(counts.read_bytes(), b"0 2\n")


if __name__ == "__main__":
    unittest.main()
