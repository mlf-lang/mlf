"""Checks for retained split paths, exact command selection and trace accounting."""
import json
from pathlib import Path
import tempfile
import unittest

import clang_split_phases as phases


class SplitPhasesTests(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.cache = Path(self.temp.name) / "cache"
        self.cache.mkdir()
        self.key = "a" * 64
        self.artifact = self.cache / self.key
        self.artifact.mkdir()
        self.ir = self.artifact / "library.ll"
        self.ir.write_bytes(b"define private i32 @mlf.a() {\nentry:\n  ret i32 1\n}\n")
        self.obj = self.artifact / "unit.o"
        self.obj.write_bytes(b"fixture")
        self.old = Path(self.temp.name) / "old"
        self.work = self.old / (self.key + ".work-run")
        self.argv = ["clang", *phases.FLAGS, str(self.work / self.ir.name), "-o", str(self.work / self.obj.name)]
        self.report = {"complete": True, "cache_directory": str(self.old),
                       "commands": [{"job_id": "library-a", "exit_code": 0, "argv": self.argv}]}

    def test_remap_published_files_and_filter(self):
        self.report["commands"].append({"job_id": "link", "argv": ["clang", "unit.o"]})
        self.assertEqual(phases.jobs(self.report, self.cache, {"library-a"})["library-a"], (self.ir, self.obj))
        self.assertEqual(phases.definitions(self.ir), {b"mlf.a": self.ir.stat().st_size})
        with self.assertRaises(ValueError):
            phases.jobs(self.report, self.cache, {"missing"})

    def test_reject_changed_flags_and_duplicate_jobs(self):
        self.argv[1] = "-O0"
        with self.assertRaises(ValueError):
            phases.jobs(self.report, self.cache, set())
        self.argv[1] = "-O2"
        self.report["commands"] *= 2
        with self.assertRaises(ValueError):
            phases.jobs(self.report, self.cache, set())

    def test_reject_noncache_inputs_and_bad_trace(self):
        with self.assertRaises(ValueError):
            phases.retained(self.cache.parent / self.ir.name, self.old, self.cache)
        with self.assertRaises(ValueError):
            phases.retained(self.old / "other" / "library.ll", self.old, self.cache)
        trace = self.cache.parent / "trace.json"
        trace.write_text(json.dumps({"traceEvents": []}))
        with self.assertRaises(ValueError):
            phases.totals(trace)

    def test_trace_totals_keep_nested_passes_separate(self):
        trace = self.cache.parent / "trace.json"
        trace.write_text(json.dumps({"traceEvents": [
            {"ph": "X", "name": "Total ExecuteCompiler", "dur": 100, "args": {"count": 1}},
            {"ph": "X", "name": "Total Backend", "dur": 80, "args": {"count": 1}},
            {"ph": "X", "name": "OptFunction", "dur": 20, "args": {"detail": "test"}}]}))
        self.assertEqual(phases.totals(trace),
                         {"ExecuteCompiler": {"us": 100, "count": 1}, "Backend": {"us": 80, "count": 1}})


if __name__ == "__main__":
    unittest.main()
