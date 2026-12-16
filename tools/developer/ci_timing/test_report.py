"""Black-box controls for offline reports and cohorts; no GitHub credentials required."""
from copy import deepcopy
import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest


REPORT = Path(__file__).with_name("report.py")
AGGREGATE = Path(__file__).with_name("aggregate.py")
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

    def summarize(self, reports, *options, error=False):
        with tempfile.TemporaryDirectory() as tmp:
            paths = []
            for i, data in enumerate(reports):
                path = Path(tmp) / f"timing-{i}.json"
                path.write_text(json.dumps(data), encoding="utf-8")
                paths.append(str(path))
            proc = subprocess.run([sys.executable, str(AGGREGATE), *paths, *options],
                                  capture_output=True, text=True)
        self.assertEqual(proc.returncode, 2 if error else 0, proc.stderr)
        if error:
            self.assertEqual(proc.stdout, "")
            self.assertNotIn("Traceback", proc.stderr)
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


    def test_timeline_anchors_steps_and_gate_to_creation(self):
        self.run_info.update(created_at="2026-12-06T23:59:59Z")
        def step(number, name, start, end, outcome="success"):
            return dict(number=number, name=name, status="completed", conclusion=outcome,
                        started_at=T + start + "Z", completed_at=T + end + "Z")

        self.jobs[0]["steps"] = [step(1, "compile", "04", "06")]
        self.jobs[1]["steps"] = [step(1, "compile", "03", "05"), step(2, "unused", "09", "08", "skipped")]
        self.jobs[2]["steps"] = [step(1, "gate", "16", "17")]
        # Job 4 finishes later but is not a predecessor. Job 5 is skipped.
        args = ["--gate", "3", "--needs", "5", "2", "1"]
        self.assertNotIn("timeline", self.invoke(*args))
        report = self.invoke("--timeline", *args)
        timeline = report["timeline"]
        self.assertEqual(timeline["last_active_predecessor_ids"], [2, 1])
        self.assertEqual(timeline["last_two_active_finish_gap_seconds"], 2)
        self.assertEqual(report["gate"]["last_predecessor_end_to_gate_start_seconds"], 6)
        self.assertEqual(timeline["creation_to_gate_completion_seconds"], 19)
        self.assertEqual(timeline["jobs_without_steps"], [])
        self.assertEqual([(s["job_id"], s["start_offset_seconds"], s["duration_seconds"])
                          for s in timeline["steps"]], [(2, 4, 2), (1, 5, 2), (3, 17, 1)])
        self.assertEqual(self.summarize([report])["report_count"], 1)
        self.jobs[0]["steps"] *= 2
        self.assertIn("duplicate step", self.invoke("--timeline", *args, error=True))

    def test_timeline_unknowns_ties_and_reruns(self):
        self.assertIn("gate ID", self.invoke("--timeline", error=True))
        args = ["--timeline", "--gate", "3", "--needs", "1", "2", "5"]
        self.jobs[0]["completed_at"] = self.jobs[1]["completed_at"]
        self.run_info.update(created_at=T + "00Z", run_attempt=2)
        for j in self.jobs:
            j.update(run_attempt=2)
        t = self.invoke(*args)["timeline"]
        self.assertEqual(t["last_active_predecessor_ids"], [2, 1])
        self.assertEqual(t["last_two_active_finish_gap_seconds"], 0)
        self.assertEqual(t["jobs_without_steps"], [1, 2, 3])
        self.assertIsNone(t["creation_to_gate_completion_seconds"])
        self.assertIsNone(t["created_at"])
        self.jobs[0].update(runner_id=None)
        self.assertIsNone(self.invoke(*args)["timeline"]["last_active_predecessor_ids"])
        self.jobs[0].update(runner_id=1, status="in_progress", conclusion=None)
        self.assertIsNone(self.invoke(*args)["timeline"]["last_two_active_finish_gap_seconds"])
        one = self.invoke("--timeline", "--gate", "3", "--needs", "2")["timeline"]
        self.assertEqual(one["last_active_predecessor_ids"], [2])
        self.assertIsNone(one["last_two_active_finish_gap_seconds"])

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

    def test_cohort_percentiles_and_deterministic_input_order(self):
        # Twenty one-job terminal reports with durations 1..20 seconds. The
        # independent order statistics are median 10.5, nearest-rank p95 19.
        self.jobs = [job(1, "00", "01")]
        source = self.invoke()
        reports = []
        for seconds in range(1, 21):
            row = deepcopy(source)
            row["run"]["id"] = 100 + seconds
            row["jobs"][0]["active_seconds"] = seconds
            row["jobs"][0]["completed_at"] = T + f"{seconds:02}Z"
            for field in ("run_start_to_last_job_end_seconds", "first_runner_start_to_last_runner_end_seconds",
                          "observed_runner_seconds", "total_runner_seconds"):
                row[field] = seconds
            reports.append(row)
        result = self.summarize(reports)
        self.assertEqual(result, self.summarize(list(reversed(reports))))
        self.assertEqual(result["report_count"], 20)
        self.assertEqual(result["p95_method"], "nearest-rank")
        cohort, = result["cohorts"]
        self.assertEqual(cohort["attempt_count"], 20)
        expected = dict(sample_count=20, missing_count=0, min=1, p50=10.5,
                        p95=19, max=20, observed_sum=210)
        self.assertEqual(cohort["metrics"]["total_runner_seconds"], expected)
        self.assertEqual(cohort["jobs"][0]["active_seconds"], expected)
        self.assertEqual(cohort["runner_seconds_by_outcome"]["success"], expected)

    def test_cohorts_keep_workflow_event_revision_outcome_and_attempt_separate(self):
        first = self.invoke()
        for field, value in [("workflow_id", 3), ("path", "other.yml"), ("event", "merge_group"),
                             ("head_sha", "different"), ("conclusion", "failure"),
                             ("conclusion", "cancelled"), ("run_attempt", 2)]:
            with self.subTest(field=field, value=value):
                second = deepcopy(first)
                second["run"].update(id=11)
                second["run"][field] = value
                if field == "run_attempt":
                    second["run_start_to_last_job_end_seconds"] = None
                self.assertEqual(len(self.summarize([first, second])["cohorts"]), 2)
        second = deepcopy(first)
        second["run"].update(id=11, head_sha="different")
        pooled = self.summarize([first, second], "--across-revisions")
        cohort, = pooled["cohorts"]
        self.assertTrue(pooled["across_revisions"])
        self.assertEqual(cohort["head_shas"], ["abc", "different"])
        self.assertNotIn("head_sha", cohort["group"])
        second["run"]["event"] = "merge_group"
        self.assertEqual(len(self.summarize([first, second], "--across-revisions")["cohorts"]), 2)

    def test_cohort_runner_labels_and_selection_are_boundaries(self):
        first = self.invoke()
        self.run_info["id"] = 11
        for row in self.jobs:
            row["run_id"] = 11
        self.jobs[0]["labels"] = ["macos-26"]
        self.assertEqual(len(self.summarize([first, self.invoke()])["cohorts"]), 2)
        self.jobs[0]["labels"] = ["linux"]
        self.jobs.pop()
        self.assertEqual(len(self.summarize([first, self.invoke()])["cohorts"]), 2)

    def test_cohort_duplicate_attempts_rejected_and_reruns_not_double_counted(self):
        first = self.invoke()
        self.assertIn("duplicate run/attempt", self.summarize([first, first], error=True))
        second = deepcopy(first)
        second["run"]["head_sha"] = "different"
        self.assertIn("duplicate run/attempt", self.summarize([first, second], error=True))
        second = deepcopy(first)
        second["run"]["run_attempt"] = 2
        second["run_start_to_last_job_end_seconds"] = None
        cohorts = self.summarize([first, second])["cohorts"]
        self.assertEqual(len(cohorts), 2)
        rerun = next(c for c in cohorts if c["group"]["run_attempt"] == 2)
        metric = rerun["metrics"]["run_start_to_last_job_end_seconds"]
        self.assertEqual((metric["sample_count"], metric["missing_count"], metric["p95"]), (0, 1, None))

    def test_cohort_missing_measurements_are_not_zero_and_zero_is_measured(self):
        first = self.invoke()
        self.jobs[1]["runner_id"] = None
        second = self.invoke()
        second["run"]["id"] = 11
        cohort, = self.summarize([first, second])["cohorts"]
        total = cohort["metrics"]["total_runner_seconds"]
        self.assertEqual((total["sample_count"], total["missing_count"], total["p50"]), (1, 1, 17))
        self.assertEqual(cohort["metrics"]["observed_runner_seconds"]["observed_sum"], 27)
        self.jobs = [job(1, "01", "01")]
        cohort, = self.summarize([self.invoke()])["cohorts"]
        self.assertEqual(cohort["metrics"]["total_runner_seconds"]["p50"], 0)
        self.assertEqual(cohort["metrics"]["total_runner_seconds"]["sample_count"], 1)
        self.jobs = [job(1, "04", "03", "skipped", None)]
        cohort, = self.summarize([self.invoke()])["cohorts"]
        self.assertEqual(cohort["metrics"]["total_runner_seconds"]["p50"], 0)
        self.assertIsNone(cohort["runner_seconds_by_outcome"]["skipped"]["observed_sum"])

    def test_cohort_failure_work_and_partial_cancelled_work_remain_visible(self):
        success = self.invoke()
        self.run_info.update(conclusion="failure", event="pull_request")
        self.jobs[0]["conclusion"] = "failure"
        self.jobs[1]["conclusion"] = "cancelled"
        failure = self.invoke()
        failure["run"]["id"] = 11
        self.jobs[1]["runner_id"] = None
        incomplete = self.invoke()
        incomplete["run"]["id"] = 12
        cohorts = self.summarize([success, failure, incomplete])["cohorts"]
        self.assertEqual(len(cohorts), 2)
        cohort = next(c for c in cohorts if c["group"]["conclusion"] == "failure")
        work = cohort["runner_seconds_by_outcome"]
        self.assertEqual(work["failure"]["observed_sum"], 12)
        self.assertEqual(work["cancelled"]["observed_sum"], 7)
        self.assertEqual(work["cancelled"]["missing_count"], 1)
        self.assertEqual(cohort["metrics"]["total_runner_seconds"]["missing_count"], 1)

    def test_cohort_gate_selection_uses_semantics_and_preserves_missing_gaps(self):
        first = self.invoke("--gate", "3", "--needs", "1", "2", "5")
        second = deepcopy(first)
        second["run"]["id"] = 11
        for row in second["jobs"]:
            row["id"] += 100
        second["gate"].update(id=103, direct_predecessor_ids=[101, 102, 105])
        second["gate"]["last_predecessor_end_to_gate_start_seconds"] = None
        cohort, = self.summarize([first, second])["cohorts"]
        gap = cohort["metrics"]["last_predecessor_end_to_gate_start_seconds"]
        self.assertEqual((gap["sample_count"], gap["missing_count"], gap["p50"]), (1, 1, 6))
        second["gate"]["direct_predecessor_ids"] = [101]
        self.assertEqual(len(self.summarize([first, second])["cohorts"]), 2)
        second["gate"] = None
        self.assertEqual(len(self.summarize([first, second])["cohorts"]), 2)

    def test_cohort_gate_distinguishes_skipped_and_active_namesakes(self):
        self.jobs[4]["name"] = self.jobs[0]["name"]
        first = self.invoke("--gate", "3", "--needs", "1")
        second = self.invoke("--gate", "3", "--needs", "5")
        second["run"]["id"] = 11
        self.assertEqual(first["job_selection_sha256"], second["job_selection_sha256"])
        cohorts = self.summarize([first, second])["cohorts"]
        gaps = [c["metrics"]["last_predecessor_end_to_gate_start_seconds"]["p50"]
                for c in cohorts]
        self.assertEqual(sorted(gaps), [8, 12])

    def test_cohort_durations_must_agree_with_source_clocks(self):
        source = self.invoke("--gate", "3", "--needs", "1", "2", "5")
        for field in ("run_start_to_last_job_end_seconds",
                      "first_runner_start_to_last_runner_end_seconds",
                      "last_predecessor_end_to_gate_start_seconds"):
            with self.subTest(field=field):
                broken = deepcopy(source)
                target = broken if field in broken else broken["gate"]
                target[field] = 99999
                self.assertIn("invalid report", self.summarize([broken], error=True))
        broken = deepcopy(source)
        broken["jobs"][0]["active_seconds"] = 99
        broken["observed_runner_seconds"] = broken["total_runner_seconds"] = 110
        self.assertIn("invalid report", self.summarize([broken], error=True))
        for bad in (True, "2026-12-07T00:00:01", None):
            with self.subTest(start=bad):
                broken = deepcopy(source)
                broken["jobs"][0]["started_at"] = bad
                self.assertIn("invalid report", self.summarize([broken], error=True))

    def test_cohort_matrix_multiplicity_and_ephemeral_runner_names(self):
        self.jobs[1]["name"] = self.jobs[0]["name"]
        first = self.invoke()
        second = deepcopy(first)
        second["run"]["id"] = 11
        second["jobs"][0]["runner_name"] = "next-hosted-runner"
        cohort, = self.summarize([first, second])["cohorts"]
        row = next(j for j in cohort["jobs"] if j["name"] == "job-1")
        self.assertEqual(row["observations"], 4)
        self.assertEqual(row["active_seconds"]["observed_sum"], 26)
        self.assertEqual(row["runner_names"], ["next-hosted-runner", "runner"])

    def test_cohort_invalid_duration_summary_fingerprint_and_shape_fail_closed(self):
        source = self.invoke()
        for value in [-1, True, "1", float("nan"), float("inf")]:
            with self.subTest(duration=value):
                broken = deepcopy(source)
                broken["jobs"][0]["active_seconds"] = value
                self.assertIn("durations", self.summarize([broken], error=True))
        for field, value in [("total_runner_seconds", 99), ("observed_runner_seconds", 99),
                             ("job_selection_sha256", "wrong"), ("job_outcomes", {}),
                             ("unmeasured_non_skipped_job_ids", [1])]:
            with self.subTest(field=field):
                broken = deepcopy(source)
                broken[field] = value
                self.assertIn("invalid report", self.summarize([broken], error=True))
        broken = deepcopy(source)
        broken["jobs"][1]["id"] = 1
        self.assertIn("duplicate job ID", self.summarize([broken], error=True))
        for value in [[], None, {}, dict(source, jobs=[None])]:
            self.assertIn("invalid report", self.summarize([value], error=True))

    def test_cohort_unfinished_and_empty_attempts_have_no_complete_totals(self):
        first = self.invoke()
        self.run_info.update(status="in_progress", conclusion=None)
        self.jobs[2].update(status="in_progress", conclusion=None, completed_at=None)
        partial = self.invoke()
        partial["run"]["id"] = 11
        cohorts = self.summarize([first, partial])["cohorts"]
        self.assertEqual(len(cohorts), 2)
        unfinished = next(c for c in cohorts if c["group"]["status"] == "in_progress")
        self.assertIsNone(unfinished["metrics"]["total_runner_seconds"]["observed_sum"])
        self.assertEqual(unfinished["metrics"]["observed_runner_seconds"]["p50"], 14)
        self.jobs = []
        cohort, = self.summarize([self.invoke()])["cohorts"]
        self.assertIsNone(cohort["metrics"]["total_runner_seconds"]["p50"])

    def test_cohort_unreadable_or_malformed_json_is_a_cli_error(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "input.json"
            for content in [None, "{", "\xff"]:
                if content is not None:
                    path.write_bytes(content.encode("latin1"))
                proc = subprocess.run([sys.executable, str(AGGREGATE), str(path)],
                                      capture_output=True, text=True)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertEqual(proc.stdout, "")
                self.assertNotIn("Traceback", proc.stderr)


if __name__ == "__main__":
    unittest.main()
