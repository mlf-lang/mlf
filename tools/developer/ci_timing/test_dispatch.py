"""Exercise queue observations separately from build time and successful merges."""
import copy
import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

import dispatch


ROOT = "mlf-lang/mlf"
T = "2026-12-16T01:00:"


def clock(n):
    return T + f"{n:02d}Z"


def job(number, start, end, result="success", runner=4):
    return dict(id=number, name="PR gate" if number == 3 else f"job-{number}",
                created_at=clock(1), started_at=clock(start), completed_at=clock(end),
                run_id=100, run_attempt=1, head_sha="A", status="completed",
                conclusion=result, labels=["ubuntu"], runner_id=runner,
                runner_name="hosted" if runner else None)


def pull(number, second, base="main"):
    return {"number": number, "base": {"ref": base, "repo": {"full_name": ROOT}},
            "merged_at": clock(second) if second is not None else None}


class WindowTests(unittest.TestCase):
    def setUp(self):
        self.run = dict(id=100, workflow_id=1, run_attempt=1, head_sha="A", path="ci.yml",
                        event="merge_group", repository={"full_name": ROOT},
                        run_started_at=clock(2), created_at=clock(0),
                        status="completed", conclusion="success")
        self.runs = [{"workflow_runs": [self.run], "total_count": 1}]
        self.jobs = [job(1, 2, 10), job(2, 4, 12), job(3, 12, 16), job(4, 6, 2, "skipped", None)]
        self.pages = [{"jobs": self.jobs[:2], "total_count": 4},
                      {"jobs": self.jobs[2:], "total_count": 4}]

    def read(self, prs=None):
        return dispatch.window(ROOT, dispatch.timestamp(clock(0)), dispatch.timestamp(clock(30)),
                               self.runs, self.pages, prs)

    def test_work_dispatch_and_gate_are_different(self):
        result = self.read()
        self.assertEqual(result["active_seconds"]["observed_sum"], 20)
        self.assertEqual(result["dispatch_seconds"]["observed_sum"], 15)
        self.assertEqual(result["peak_observed"], 2)
        self.assertEqual(result["seconds_at_population"], {1: 8, 2: 6})
        self.assertEqual(result["dispatch_job_seconds_at_population"], {0: 3, 1: 6, 2: 6})
        self.assertEqual(result["non_skipped"], 3)
        cohort = result["selections"][0]
        self.assertEqual(cohort["gate_elapsed_seconds"]["p50"], 16)
        self.assertEqual(cohort["gate_dispatch_seconds"]["p50"], 11)
        self.assertIsNone(result["observed_merges"])

    def test_merge_groups_are_not_merged_pulls(self):
        result = self.read([pull(30, 0), pull(31, 29), pull(32, 30), pull(33, 3, "next"), pull(34, None)])
        self.assertEqual(result["observed_merges"]["pull_numbers"], [30, 31])
        self.assertEqual(self.read([])["observed_merges"]["count"], 0)
        with self.assertRaisesRegex(ValueError, "duplicate pull"):
            self.read([pull(31, 29), pull(31, 29)])
        other = pull(41, 8)
        other["base"]["repo"]["full_name"] = "different/repo"
        with self.assertRaisesRegex(ValueError, "different repository"):
            self.read([other])

    def test_unassigned_cancellation_is_not_zero_cost(self):
        self.run["conclusion"] = "cancelled"
        self.jobs[0].update(conclusion="cancelled", runner_id=0, runner_name="")
        self.jobs[1]["conclusion"] = "cancelled"
        self.jobs[2].update(conclusion="failure", created_at=clock(13))
        result = self.read()
        row = result["selections"][0]["attempts"][0]
        self.assertIsNone(row["runner_seconds"])
        self.assertIsNone(row["dispatch_sum_seconds"])
        self.assertIsNone(row["gate_dispatch_seconds"])
        self.assertEqual(row["observed_runner_seconds"], 12)
        self.assertEqual(row["unmeasured_ids"], [1])
        self.assertEqual(result["runner_groups"][0]["run_result"], "cancelled")

    def test_invalid_inputs(self):
        for key, value in (("run_attempt", 2), ("status", "queued"), ("created_at", clock(30)),
                           ("repository", {"full_name": "other/repository"})):
            with self.subTest(key=key), self.assertRaises(ValueError):
                self.runs[0]["workflow_runs"] = [dict(self.run, **{key: value})]
                self.read()
        self.runs[0]["workflow_runs"] = [self.run]
        self.pages.pop()
        with self.assertRaisesRegex(ValueError, "incomplete"):
            self.read()
        self.pages.append(copy.deepcopy(self.pages[0]))
        with self.assertRaisesRegex(ValueError, "duplicate"):
            self.read()

    def test_assignment_and_gate_must_belong_to_one_attempt(self):
        for key, value in (("name", "PR gate"), ("head_sha", "B"), ("run_id", 101),
                           ("run_attempt", 2), ("status", "in_progress")):
            with self.subTest(key=key), self.assertRaises(ValueError):
                self.pages[0]["jobs"][0] = dict(self.jobs[0], **{key: value})
                self.read()

    def test_two_workflows_share_capacity_but_not_result_cohorts(self):
        second = dict(self.run, id=101, event="push", conclusion="failure")
        self.runs.append({"workflow_runs": [second], "total_count": 2})
        self.runs[0]["total_count"] = 2
        self.pages.append({"jobs": [dict(job(9, 5, 12, "failure"), run_id=101)], "total_count": 1})
        result = self.read()
        self.assertEqual(result["peak_observed"], 3)
        self.assertEqual(len(result["selections"]), 2)
        self.assertEqual(len(result["runner_groups"]), 2)
        self.pages[-1]["jobs"][0]["id"] = 3
        with self.assertRaisesRegex(ValueError, "duplicate"):
            self.read()

    def test_no_assigned_runners(self):
        self.run["conclusion"] = "cancelled"
        for job in self.jobs:
            job.update(runner_id=None, runner_name=None, conclusion="cancelled")
        result = self.read()
        self.assertIsNone(result["peak_observed"])
        self.assertIsNone(result["active_seconds"]["observed_sum"])
        self.assertEqual(result["seconds_at_population"], {})
        self.assertEqual(result["dispatch_job_seconds_at_population"], {})

    def test_cli(self):
        with tempfile.TemporaryDirectory() as name:
            root = Path(name)
            args = [sys.executable, "-B", dispatch.__file__, "--repo", ROOT,
                    "--begin", clock(0), "--end", clock(30)]
            for kind, pages in [("runs", self.runs), ("jobs", self.pages), ("pulls", [[pull(18, 4)]])]:
                args.append("--" + kind)
                for n, page in enumerate(pages):
                    path = root / f"{kind}-{n}.json"
                    path.write_text(json.dumps(page))
                    args.append(str(path))
            result = subprocess.run(args, check=True, capture_output=True)
            self.assertEqual(json.loads(result.stdout)["observed_merges"]["count"], 1)
            path.write_text("{")
            self.assertEqual(subprocess.run(args, capture_output=True).returncode, 2)


if __name__ == "__main__":
    unittest.main()
