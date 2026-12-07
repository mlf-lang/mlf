"""Black-box controls for the offline reporter; no GitHub credentials required."""
import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest


REPORT = Path(__file__).with_name("report.py")
T = "2026-12-07T00:00:"


def job(number, start, end, conclusion="success", runner=1):
    return dict(id=number, name=f"job-{number}", labels=["linux"], runner_id=runner,
                runner_name="runner" if runner else None, run_attempt=1, run_id=10,
                head_sha="abc", status="completed", conclusion=conclusion,
                started_at=T + start + "Z" if start else None,
                completed_at=T + end + "Z" if end else None)


class TimingTest(unittest.TestCase):
    def setUp(self):
        self.run_info = dict(id=10, run_attempt=1, event="pull_request", head_sha="abc",
                             workflow_id=2, path=".github/workflows/test.yml", status="completed",
                             conclusion="success", run_started_at=T + "00Z")
        self.jobs = [job(1, "01", "07"), job(2, "02", "09"), job(3, "15", "18"),
                     job(4, "19", "20"), job(5, "04", "03", "skipped", None)]

    def invoke(self, *options, total=None, error=False):
        with tempfile.TemporaryDirectory() as tmp:
            paths = []
            def dump(name, data):
                path = Path(tmp) / name
                path.write_text(json.dumps(data))
                paths.append(str(path))
            dump("run.json", self.run_info)
            for i, page in enumerate((self.jobs[:2], self.jobs[2:])):
                dump(f"jobs-{i}.json", {"jobs": page, "total_count": len(self.jobs) if total is None else total})
            proc = subprocess.run([sys.executable, str(REPORT), *paths, *options],
                                  capture_output=True, text=True)
        self.assertEqual(proc.returncode, 2 if error else 0, proc.stderr)
        return proc.stderr if error else json.loads(proc.stdout)

    def test_overlaps_skips_and_gate_dependencies(self):
        r = self.invoke("--gate", "3", "--needs", "1", "2", "5")
        self.assertEqual(r["gate"]["last_predecessor_end_to_gate_start_seconds"], 6)
        self.assertEqual(r["run_start_to_last_job_end_seconds"], 20)
        self.assertEqual(r["first_runner_start_to_last_runner_end_seconds"], 19)
        self.assertEqual(r["total_runner_seconds"], 17)
        self.assertEqual(r["job_outcomes"], {"success": 4, "skipped": 1})
        self.assertIsNone(r["jobs"][4]["active_seconds"])
        self.assertIsNone(self.invoke()["gate"])

    def test_inventory_independent_of_ids_order_but_not_selection(self):
        old = self.invoke()["job_selection_sha256"]
        self.jobs[0]["id"] = 20
        self.jobs.reverse()
        self.assertEqual(self.invoke()["job_selection_sha256"], old)
        self.jobs[0]["conclusion"] = "success"
        self.assertNotEqual(self.invoke()["job_selection_sha256"], old)

    def test_incomplete_capture_and_identity(self):
        self.assertIn("total_count", self.invoke(total=6, error=True))
        self.jobs[0]["id"] = 2
        self.assertIn("duplicate", self.invoke(error=True))
        self.jobs[0]["id"] = 1
        for key, value in [("run_attempt", 2), ("head_sha", "other"), ("run_id", 11)]:
            with self.subTest(key=key):
                before = self.jobs[0][key]
                self.jobs[0][key] = value
                self.assertIn("does not match", self.invoke(error=True))
                self.jobs[0][key] = before

    def test_rerun_uses_only_observed_runner_span(self):
        self.run_info["run_attempt"] = 2
        for j in self.jobs:
            j["run_attempt"] = 2
        r = self.invoke()
        self.assertIsNone(r["run_start_to_last_job_end_seconds"])
        self.assertEqual(r["first_runner_start_to_last_runner_end_seconds"], 19)

    def test_failed_and_cancelled_work_not_a_successful_cohort(self):
        self.run_info.update(conclusion="failure", event="merge_group")
        self.jobs[0]["conclusion"] = "failure"
        self.jobs[1]["conclusion"] = "cancelled"
        r = self.invoke()
        self.assertEqual(r["run"]["conclusion"], "failure")
        self.assertEqual(r["job_outcomes"]["cancelled"], 1)
        self.assertEqual(r["total_runner_seconds"], 17)
        self.jobs[1]["runner_id"] = None
        r = self.invoke()
        self.assertEqual(r["observed_runner_seconds"], 10)
        self.assertIsNone(r["total_runner_seconds"])
        self.assertEqual(r["unmeasured_non_skipped_job_ids"], [2])

    def test_missing_clock_and_unknown_or_inverted_gate_gap(self):
        self.jobs[1]["completed_at"] = None
        r = self.invoke("--gate", "3", "--needs", "1", "2")
        self.assertIsNone(r["gate"]["last_predecessor_end_to_gate_start_seconds"])
        self.assertIsNone(r["total_runner_seconds"])
        self.assertIsNone(r["run_start_to_last_job_end_seconds"])
        self.assertIn("unknown", self.invoke("--gate", "3", "--needs", "99", error=True))
        self.jobs[1]["completed_at"] = T + "17Z"
        r = self.invoke("--gate", "3", "--needs", "1", "2")
        self.assertIsNone(r["gate"]["last_predecessor_end_to_gate_start_seconds"])
        self.jobs[1]["completed_at"] = T + "00Z"
        r = self.invoke("--gate", "3", "--needs", "1", "2")
        self.assertIsNone(r["gate"]["last_predecessor_end_to_gate_start_seconds"])
        self.assertIsNone(r["total_runner_seconds"])

    def test_zero_jobs_and_in_progress(self):
        saved = self.jobs
        self.jobs = []
        self.assertIsNone(self.invoke()["total_runner_seconds"])
        self.jobs = saved
        self.run_info.update(status="in_progress", conclusion=None)
        self.jobs[2].update(status="in_progress", conclusion=None, completed_at=None)
        r = self.invoke()
        self.assertEqual(r["job_outcomes"]["in_progress"], 1)
        self.assertIsNone(r["total_runner_seconds"])
        self.assertIsNone(r["run_start_to_last_job_end_seconds"])


if __name__ == "__main__":
    unittest.main()
