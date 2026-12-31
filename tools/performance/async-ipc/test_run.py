"""Local protocol and inference controls. No compiler or real benchmark needed."""

import copy
import json
from pathlib import Path
import subprocess
import sys
from tempfile import TemporaryDirectory
import unittest

import report
import tree

HERE = Path(__file__).resolve().parent


def batch(count, jobs, guarded, rss):
    children, samples = [], []
    for first in range(0, count, jobs):
        ids = list(range(first, first + jobs))
        start = first * 10 + 2
        parents = [[1, 0]]
        for i in ids:
            parent = i + 200 if guarded else 1
            if guarded:
                parents.append([parent, 1])
            parents.append([i + 2, parent])
            children.append([i, i + 2, parent, start, start + 8, report.checksum(i)])
        if rss:
            values = list(range(1, len(parents) + 1))
            samples.append(dict(ids=ids, parents=parents, sweeps=[
                [start + 1, start + 2, values], [start + 4, start + 5, values[::-1]]]))
    return dict(root=1, start=1, end=2000, reaped=count, children=children, samples=samples)


class Controls(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.records = []
        for key, _ in report.schedule(True):
            _, case, metric, _, _, variant = key
            run = 1 if case == "cold" else batch(*report.CASES[case], variant in report.MLF,
                                                 metric == "rss")
            cls.records.append(dict(key=key, runs=[run]))

    def replay(self, mutate=None, error=None):
        records = copy.deepcopy(self.records)
        if mutate:
            target = next(r for r in records if r["key"][1:3] == ["all100", "rss"]
                          and r["key"][-1] == "llvm")
            mutate(target["runs"][0])
        with TemporaryDirectory() as directory:
            out = Path(directory)
            meta = dict(smoke=True, interval_ns=tree.INTERVAL_NS, sweeps=tree.SWEEPS)
            (out / "run.json").write_text(json.dumps(meta))
            (out / "raw.jsonl").write_text("".join(json.dumps(r) + "\n" for r in records))
            if not mutate:
                data = report.summarize(out)
                self.assertNotIn("verdict", data["cases"]["single"]["llvm"])
                (out / "summary.json").write_text(json.dumps(data, indent=2) + "\n")
            proc = subprocess.run([sys.executable, "-B", HERE / "run.py", "--verify", "--out", out],
                                  capture_output=True, text=True)
            if error:
                self.assertNotEqual(proc.returncode, 0)
                self.assertIn(error, proc.stderr)
                self.assertFalse((out / "summary.json").exists())
            else:
                self.assertEqual(proc.returncode, 0, proc.stderr)

    def test_valid_smoke(self):
        self.replay()

    def test_99_of_100(self):
        self.replay(lambda r: r["children"].pop(), "wrong output count")

    def test_short_reap(self):
        self.replay(lambda r: r.update(reaped=99), "incomplete reap")

    def test_bad_digest(self):
        self.replay(lambda r: r["children"][4].__setitem__(-1, -1), "checksum")

    def test_missing_guardian(self):
        self.replay(lambda r: r["samples"][0]["parents"].pop(1), "incomplete process tree")

    def test_partial_rss(self):
        self.replay(lambda r: r["samples"][0]["sweeps"][0][-1].pop(), "incomplete RSS")

    def test_missed_cohort(self):
        self.replay(lambda r: r["samples"].clear(), "missing RSS cohort")

    def test_simultaneous_peak(self):
        record = batch(1, 1, True, True)
        # PID peaks sum to 8 but both complete sweeps sum to 6.
        self.assertEqual(report.check_batch(record, 1, 1, True, True), (6, 1))

    def test_design(self):
        plan = list(report.schedule(False))
        for case in report.CASES:
            for a in report.MLF:
                for b in report.GHC:
                    for order in report.ORDERS:
                        projected = "".join("A" if key[-1] == a else "B" for key, _ in plan
                                            if key[1:4] == [case, "wall", order] and key[-1] in (a, b))
                        self.assertEqual(projected, order * 20)
        for v in report.VARIANTS:
            for case in ("cold", "single"):
                self.assertEqual(sum(n for key, n in plan if key[1:3] == [case, "wall"]
                                     and key[-1] == v), 2000)

    def test_all_upper_bounds_must_win(self):
        checks = {g: {o: {m: report.interval([0.9] * 20) for m in ("wall", "rss")}
                      for o in [*report.ORDERS, "combined"]} for g in report.GHC}
        self.assertEqual(report.verdict(checks), "win")
        checks["ghc-xn"]["BAAB"]["rss"] = report.interval([0.9] * 14 + [1] * 6)
        self.assertEqual(report.verdict(checks), "unresolved")


if __name__ == "__main__":
    unittest.main()
