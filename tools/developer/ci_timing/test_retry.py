"""Offline controls: no API or production workflow execution."""
from copy import deepcopy
import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

from retry import analyze


def time(s):
    return f"2026-12-16T10:00:{s:02}Z"


def run(n):
    return dict(id=7, repository={"id": 5}, workflow_id=8, path="ci.yml", event="pull_request",
                head_sha="abc", run_attempt=n, run_started_at=time(2 if n == 1 else 30),
                status="completed", conclusion="failure" if n == 1 else "success")


def job(number, start, end, attempt=1, result="success"):
    return dict(id=number, run_id=7, run_attempt=attempt, head_sha="abc", name="build",
                labels=["linux"], runner_name="worker", runner_id=77,
                created_at=time(start), started_at=time(start), completed_at=time(end),
                status="completed", conclusion=result, steps=[
                    dict(number=1, name="compile", status="completed", conclusion=result,
                         started_at=time(start), completed_at=time(end))])


def pages(*jobs):
    return [dict(jobs=list(jobs), total_count=len(jobs))]


class RetryTest(unittest.TestCase):
    def setUp(self):
        self.earlier = job(11, 4, 10)
        self.earlier["runner_group_id"] = 0
        self.inherited = dict(deepcopy(self.earlier), id=21, run_attempt=2, created_at=time(31),
                              runner_group_id=None)
        self.before = run(1), pages(self.earlier, job(12, 11, 20, result="failure"))
        self.fresh = job(22, 32, 40, 2)

    def read(self, *current):
        return analyze(run(2), pages(*current), self.before)

    def unknown(self, result):
        self.assertIsNone(result["new_runner_seconds"])
        self.assertGreater(result["counts"]["unknown"], 0)
        self.assertEqual(result["inherited_runner_seconds"], 0)

    def test_failed_jobs_only(self):
        skip = job(23, 33, 31, 2, "skipped")
        old = deepcopy(self.before)
        data = self.read(self.inherited, self.fresh, skip)
        self.assertEqual(data["listed_runner_seconds"], 14)
        self.assertEqual(data["inherited_runner_seconds"], 6)
        self.assertEqual(data["new_runner_seconds"], 8)
        self.assertEqual(data["counts"], dict(new=1, skipped=1, inherited=1))
        self.assertEqual(data["jobs"][0]["previous_job_id"], 11)
        self.assertEqual(self.before, old)

    def test_whole_rerun_keeps_same_named_jobs(self):
        failure = job(23, 41, 46, 2, "failure")
        data = analyze(dict(run(2), conclusion="failure"), pages(self.fresh, failure), self.before)
        self.assertEqual(data["new_runner_seconds"], 13)
        self.assertEqual(data["counts"], dict(new=2))

    def test_cancelled_work_requires_a_timed_runner(self):
        assigned = job(23, 32, 40, 2, "cancelled")
        unassigned = dict(job(24, 32, 44, 2, "cancelled"), runner_id=0, runner_name="", steps=[])
        current = dict(run(2), conclusion="cancelled")
        self.assertEqual(analyze(current, pages(assigned), self.before)["new_runner_seconds"], 8)
        data = analyze(current, pages(assigned, unassigned), self.before)
        self.unknown(data)
        self.assertEqual(data["observed_new_runner_seconds"], 8)
        self.assertIsNone(data["listed_runner_seconds"])

    def test_no_previous_attempt(self):
        result = analyze(run(2), pages(self.inherited, self.fresh))
        self.unknown(result)
        self.assertEqual(result["observed_new_runner_seconds"], 8)

    def test_physical_fingerprint_and_clock_drift(self):
        for delta in [dict(runner_name="other"), dict(runner_id=90), dict(runner_group_id=3),
                      dict(name="other"), dict(labels=["arm64"]), dict(completed_at=time(11)),
                      dict(conclusion="failure"), dict(steps=[]), dict(started_at=time(3)),
                      dict(steps=[dict(self.earlier["steps"][0], name="different")]),
                      dict(steps=[dict(self.earlier["steps"][0], completed_at=time(12))]),
                      dict(created_at=None), dict(created_at=time(9))]:
            with self.subTest(delta=delta):
                self.unknown(self.read(dict(self.inherited, **delta)))
        self.earlier["created_at"] = time(15)
        self.unknown(self.read(self.inherited))

    def test_ambiguous_duplicate_in_either_direction(self):
        self.unknown(self.read(self.inherited, dict(self.inherited, id=99)))
        self.before = run(1), pages(self.earlier, dict(self.earlier, id=99))
        self.unknown(self.read(self.inherited))

    def test_overlapping_runner_or_reissued_id(self):
        self.unknown(self.read(self.fresh, job(33, 38, 48, 2)))
        self.unknown(self.read(dict(self.fresh, id=11)))
        self.before = run(1), pages(self.earlier, job(13, 8, 12))
        self.unknown(self.read(self.inherited))

    def test_copy_of_copy_is_unproven(self):
        previous = run(2), pages(self.inherited)
        current = dict(run(3), run_started_at=time(40))
        row = dict(self.inherited, id=31, run_attempt=3, created_at=time(41))
        self.unknown(analyze(current, pages(row), previous))

    def test_inconsistent_steps_or_group(self):
        step = self.earlier["steps"][0]
        for steps in [[step, step], [dict(step, status="in_progress")], [None],
                      [dict(step, conclusion="skipped")], [dict(step, started_at=time(11))]]:
            self.unknown(self.read(dict(self.inherited, steps=steps)))
        self.unknown(self.read(dict(self.inherited, runner_group_id=False)))

    def test_boundary_and_incomplete_jobs(self):
        for row in [job(22, 29, 34, 2), job(22, 30, 29, 2),
                    dict(self.inherited, completed_at=time(31)),
                    dict(self.fresh, status="in_progress", completed_at=None, conclusion=None),
                    dict(self.fresh, runner_id=None), dict(self.fresh, created_at=time(41))]:
            self.unknown(self.read(row))
        self.before = run(1), pages(job(11, 4, 33))
        self.unknown(self.read(self.fresh))
        self.before = run(1), pages(dict(self.earlier, status="in_progress", completed_at=None))
        self.unknown(self.read(self.inherited))

    def test_wrong_attempt_revision_or_pages(self):
        prior, original = self.before
        for delta in [dict(run_attempt=3), dict(id=9), dict(workflow_id=2), dict(repository={"id": 8}),
                      dict(head_sha="def"), dict(path="other.yml"), dict(run_started_at=time(35)),
                      dict(status="in_progress")]:
            with self.subTest(delta=delta), self.assertRaises(ValueError):
                analyze(run(2), pages(self.fresh), (dict(prior, **delta), original))
        with self.assertRaises(ValueError):
            analyze(run(2), pages(self.fresh), (prior, [dict(original[0], total_count=3)]))
        with self.assertRaises(ValueError):
            analyze(run(2), pages(dict(self.inherited, run_attempt=1)), self.before)
        with self.assertRaises(ValueError):
            analyze(run(1), original)

    def test_cli_multiple_pages(self):
        with tempfile.TemporaryDirectory() as temp:
            args = [sys.executable, "-B", str(Path(__file__).with_name("retry.py"))]
            for i, value in enumerate([run(2), dict(total_count=2, jobs=[self.inherited]),
                                       dict(total_count=2, jobs=[self.fresh]),
                                       "--previous", self.before[0], self.before[1][0]]):
                if value == "--previous":
                    args.append(value)
                    continue
                path = Path(temp) / f"{i}.json"
                path.write_text(json.dumps(value))
                args.append(str(path))
            result = json.loads(subprocess.check_output(args))
            self.assertEqual(result["new_runner_seconds"], 8)
            self.assertEqual(result["counts"], {"new": 1, "inherited": 1})


if __name__ == "__main__":
    unittest.main()
