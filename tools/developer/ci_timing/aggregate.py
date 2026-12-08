#!/usr/bin/env python3
"""Aggregate downloaded report.py JSON files offline, keeping unlike attempts apart."""

import argparse
from collections import Counter, defaultdict
import json
import math
from pathlib import Path
from statistics import median

from report import selection_fingerprint


METRICS = (
    "run_start_to_last_job_end_seconds",
    "first_runner_start_to_last_runner_end_seconds",
    "observed_runner_seconds",
    "total_runner_seconds",
)
GATE_METRIC = "last_predecessor_end_to_gate_start_seconds"


def require(condition, message):
    if not condition:
        raise ValueError(message)


def duration(value):
    require(value is None or type(value) in (int, float)
            and math.isfinite(value) and value >= 0,
            "durations must be finite nonnegative numbers or null")
    return value


def text(value):
    return isinstance(value, str) and bool(value)


def positive_id(value):
    return type(value) is int and value > 0


def job_selection(job):
    return {"name": job["name"], "labels": sorted(job["labels"])}


def canonical(value):
    return json.dumps(value, sort_keys=True, separators=(",", ":"), allow_nan=False)


def validate(data):
    require(isinstance(data, dict), "expected a report object")
    run, jobs = data["run"], data["jobs"]
    require(isinstance(run, dict) and isinstance(jobs, list), "invalid run or jobs")
    require(all(positive_id(run[k]) for k in ("id", "workflow_id", "run_attempt")),
            "invalid run identity")
    require(all(text(run[k]) for k in ("path", "event", "head_sha", "status")),
            "missing workflow, event, revision or status")
    require(run["conclusion"] is None or text(run["conclusion"]), "invalid run conclusion")
    require(run["status"] != "completed" or run["conclusion"] is not None,
            "completed run has no conclusion")
    by_id = {}
    for job in jobs:
        require(isinstance(job, dict) and positive_id(job["id"]), "invalid job")
        require(job["id"] not in by_id, "duplicate job ID")
        require(text(job["name"]) and text(job["status"]), "missing job name or status")
        require(isinstance(job["labels"], list) and all(text(x) for x in job["labels"]),
                "invalid runner labels")
        require(job["runner_name"] is None or isinstance(job["runner_name"], str),
                "invalid runner name")
        require(job["conclusion"] is None or text(job["conclusion"]), "invalid job conclusion")
        active = duration(job["active_seconds"])
        require(active is None or job["status"] == "completed" and job["conclusion"] != "skipped",
                "unfinished or skipped job has an active duration")
        by_id[job["id"]] = job
    require(data["job_selection_sha256"] == selection_fingerprint(jobs),
            "job selection fingerprint does not match jobs")
    require(data["job_outcomes"] == dict(Counter(j["conclusion"] or j["status"] for j in jobs)),
            "job outcomes do not match jobs")
    missing = [j["id"] for j in jobs if j["conclusion"] != "skipped" and j["active_seconds"] is None]
    require(data["unmeasured_non_skipped_job_ids"] == missing, "unmeasured job IDs do not match jobs")
    observed = [j["active_seconds"] for j in jobs if j["active_seconds"] is not None]
    complete = bool(jobs) and not missing and run["status"] == "completed"
    for metric in METRICS:
        duration(data[metric])
    require(data["observed_runner_seconds"] == (sum(observed) if observed else None),
            "observed runner subtotal does not match jobs")
    require(data["total_runner_seconds"] == (sum(observed) if complete else None),
            "total runner time does not match complete job coverage")
    require(complete or data["first_runner_start_to_last_runner_end_seconds"] is None,
            "incomplete attempt has a complete runner span")
    require(run["run_attempt"] == 1 and run["status"] == "completed"
            or data["run_start_to_last_job_end_seconds"] is None,
            "rerun or unfinished attempt has a first-attempt span")
    gate = data["gate"]
    if gate is None:
        return None
    require(isinstance(gate, dict) and positive_id(gate["id"]) and gate["id"] in by_id,
            "unknown gate")
    needs = gate["direct_predecessor_ids"]
    require(isinstance(needs, list) and needs and all(positive_id(n) for n in needs),
            "invalid gate predecessors")
    require(len(set(needs)) == len(needs) and gate["id"] not in needs
            and set(needs) <= by_id.keys(), "unknown or duplicate gate predecessor")
    duration(gate[GATE_METRIC])
    # IDs vary between runs; preserve the supplied semantic selection and multiplicity.
    return {"job": job_selection(by_id[gate["id"]]),
            "direct_predecessors": sorted((job_selection(by_id[n]) for n in needs), key=canonical)}


def statistics(values):
    measured = sorted(value for value in values if value is not None)
    count = len(measured)
    return {"sample_count": count, "missing_count": len(values) - count,
            "min": measured[0] if count else None,
            "p50": median(measured) if count else None,
            "p95": measured[(95 * count + 99) // 100 - 1] if count else None,
            "max": measured[-1] if count else None,
            "observed_sum": sum(measured) if count else None}


def aggregate(reports, across_revisions=False):
    require(bool(reports), "no reports")
    groups, seen = {}, set()
    for data in reports:
        gate_selection = validate(data)
        run = data["run"]
        identity = (run["id"], run["run_attempt"])
        require(identity not in seen, f"duplicate run/attempt: {identity[0]}/{identity[1]}")
        seen.add(identity)
        key = {k: run[k] for k in ("workflow_id", "path", "event", "status", "conclusion", "run_attempt")}
        if not across_revisions:
            key["head_sha"] = run["head_sha"]
        key.update(job_selection_sha256=data["job_selection_sha256"], gate_selection=gate_selection)
        encoded = canonical(key)
        if encoded not in groups:
            groups[encoded] = (key, [])
        groups[encoded][1].append(data)

    cohorts = []
    for encoded in sorted(groups):
        key, attempts = groups[encoded]
        attempts.sort(key=lambda d: (d["run"]["id"], d["run"]["run_attempt"]))
        metrics = {name: statistics([d[name] for d in attempts]) for name in METRICS}
        metrics[GATE_METRIC] = statistics([d["gate"][GATE_METRIC] if d["gate"] else None for d in attempts])
        job_groups, outcomes = {}, defaultdict(list)
        for data in attempts:
            for job in data["jobs"]:
                job_key = dict(job_selection(job), status=job["status"], conclusion=job["conclusion"])
                job_encoded = canonical(job_key)
                if job_encoded not in job_groups:
                    job_groups[job_encoded] = (job_key, [])
                job_groups[job_encoded][1].append(job)
                outcomes[job["conclusion"] or job["status"]].append(job["active_seconds"])
        jobs = []
        for job_encoded in sorted(job_groups):
            job_key, rows = job_groups[job_encoded]
            jobs.append(dict(job_key, observations=len(rows),
                             runner_names=sorted({j["runner_name"] for j in rows if j["runner_name"]}),
                             active_seconds=statistics([j["active_seconds"] for j in rows])))
        cohorts.append({"group": key, "attempt_count": len(attempts),
                        "attempts": [{k: d["run"][k] for k in ("id", "run_attempt", "head_sha")}
                                     for d in attempts],
                        "head_shas": sorted({d["run"]["head_sha"] for d in attempts}),
                        "metrics": metrics, "jobs": jobs,
                        "runner_seconds_by_outcome": {k: statistics(v) for k, v in sorted(outcomes.items())}})
    return {"schema": "mlf-ci-timing-cohorts-v1", "report_count": len(reports),
            "across_revisions": across_revisions, "p95_method": "nearest-rank",
            "cohorts": cohorts}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("reports", nargs="+", type=Path, help="JSON outputs from report.py")
    parser.add_argument("--across-revisions", action="store_true",
                        help="pool different head SHAs for descriptive trends; not an A/B comparison")
    args = parser.parse_args()
    try:
        reports = []
        for path in args.reports:
            try:
                data = json.loads(path.read_bytes())
                validate(data)
            except (OSError, KeyError, TypeError, ValueError, OverflowError) as exc:
                raise ValueError(f"{path}: {exc}") from exc
            reports.append(data)
        result = aggregate(reports, args.across_revisions)
        output = json.dumps(result, indent=2, sort_keys=True, allow_nan=False)
    except (KeyError, TypeError, ValueError, OverflowError) as exc:
        parser.exit(2, f"invalid report: {exc}\n")
    print(output)


if __name__ == "__main__":
    main()
