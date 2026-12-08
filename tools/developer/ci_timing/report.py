#!/usr/bin/env python3
"""Report timings for one downloaded GitHub Actions attempt; never contacts GitHub."""

import argparse
from collections import Counter
from datetime import datetime
import hashlib
import json
from pathlib import Path


def timestamp(value):
    if not value:
        return None
    dt = datetime.fromisoformat(value.replace("Z", "+00:00"))
    if dt.utcoffset() is None:
        raise ValueError(f"timestamp without UTC offset: {value}")
    return dt


def seconds(start, end):
    if start is not None and end is not None and end >= start:
        return (end - start).total_seconds()
    return None


def selection_fingerprint(rows):
    # Preserve matrix multiplicity, including identical skipped display names.
    selection = sorted((r["name"], sorted(r["labels"]), r["conclusion"] == "skipped")
                       for r in rows)
    return hashlib.sha256(json.dumps(selection, separators=(",", ":")).encode()).hexdigest()


def job_interval(job):
    start = timestamp(job["started_at"])
    end = timestamp(job["completed_at"])
    return start, end if job["status"] == "completed" else None


def attempt_metrics(run, rows, intervals):
    observed = [r["active_seconds"] for r in rows if r["active_seconds"] is not None]
    unmeasured = [r["id"] for r in rows if r["conclusion"] != "skipped" and r["active_seconds"] is None]
    ends = [end for _, end in intervals.values()]
    start = timestamp(run["run_started_at"])
    complete = bool(rows) and not unmeasured and run["status"] == "completed"
    measured = [intervals[r["id"]] for r in rows if r["active_seconds"] is not None]
    runner_span = (seconds(min(s for s, _ in measured), max(e for _, e in measured))
                   if complete and measured else None)
    # updated_at is not a workflow completion timestamp. Do not mix the original
    # start and a later attempt's completion. Report the first-attempt span only.
    span = None
    if run["run_attempt"] == 1 and run["status"] == "completed" and ends and all(ends):
        span = seconds(start, max(ends))
    return {
        "run_start_to_last_job_end_seconds": span,
        "first_runner_start_to_last_runner_end_seconds": runner_span,
        "observed_runner_seconds": sum(observed) if observed else None,
        "unmeasured_non_skipped_job_ids": unmeasured,
        "total_runner_seconds": sum(observed) if complete else None,
    }


def gate_gap(by_id, intervals, gate, needs):
    ends = [intervals[n][1] for n in needs]
    valid = all(by_id[n]["conclusion"] == "skipped" or
                seconds(*intervals[n]) is not None for n in needs)
    g = by_id[gate]
    if (valid and all(ends) and g["status"] in ("in_progress", "completed")
            and g["conclusion"] != "skipped"):
        return seconds(max(ends), intervals[gate][0])
    return None


def report(run, pages, gate, needs):
    jobs = [job for page in pages for job in page["jobs"]]
    if any(page["total_count"] != len(jobs) for page in pages):
        raise ValueError("incomplete or overlapping job pages: check total_count")
    by_id = {j["id"]: j for j in jobs}
    if len(by_id) != len(jobs):
        raise ValueError("duplicate job ID")
    identity = (run["id"], run["run_attempt"], run["head_sha"])
    if not all(identity):
        raise ValueError("missing run identity")
    for j in jobs:
        if (j["run_id"], j["run_attempt"], j["head_sha"]) != identity:
            raise ValueError(f"job {j['id']} does not match run ID, attempt and head")

    rows = []
    intervals = {}
    for job_id, job in sorted(by_id.items()):
        skipped = job["conclusion"] == "skipped"
        intervals[job_id] = job_interval(job)
        # Skipped jobs can have synthetic start timestamps AFTER their end.
        active = (seconds(*intervals[job_id]) if not skipped and job["status"] == "completed" and job["runner_id"]
                  else None)
        rows.append({
            "id": job_id, "name": job["name"], "labels": sorted(job["labels"]),
            "runner_name": job["runner_name"], "status": job["status"],
            "conclusion": job["conclusion"], "started_at": job["started_at"],
            "completed_at": job["completed_at"], "active_seconds": active,
        })

    result = {
        "run": {k: run[k] for k in ("id", "workflow_id", "path", "event", "head_sha",
                                    "run_attempt", "run_started_at", "status", "conclusion")},
        "job_selection_sha256": selection_fingerprint(rows),
        "job_outcomes": dict(Counter(r["conclusion"] or r["status"] for r in rows)),
        "jobs": rows,
        **attempt_metrics(run, rows, intervals),
        "gate": None,
    }
    if gate is not None or needs is not None:
        if gate not in by_id or not needs or len(set(needs)) != len(needs) or gate in needs:
            raise ValueError("supply the gate ID and distinct direct predecessor IDs from this attempt")
        if not set(needs) <= by_id.keys():
            raise ValueError("unknown gate predecessor ID")
        gap = gate_gap(by_id, intervals, gate, needs) if by_id[gate]["runner_id"] else None
        result["gate"] = {"id": gate, "direct_predecessor_ids": sorted(needs),
                          "last_predecessor_end_to_gate_start_seconds": gap}
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("run", type=Path, help="one workflow-run attempt response")
    parser.add_argument("pages", nargs="+", type=Path, help="all REST Jobs pages for that attempt")
    parser.add_argument("--gate", type=int, help="job ID of the gate")
    parser.add_argument("--needs", nargs="+", type=int, help="all direct predecessor job IDs (including skipped/matrix)")
    args = parser.parse_args()
    try:
        data = report(json.loads(args.run.read_bytes()),
                      [json.loads(p.read_bytes()) for p in args.pages], args.gate, args.needs)
    except (OSError, KeyError, TypeError, ValueError) as exc:
        parser.exit(2, f"invalid capture: {exc}\n")
    print(json.dumps(data, indent=2, sort_keys=True))


if __name__ == "__main__":
    main()
