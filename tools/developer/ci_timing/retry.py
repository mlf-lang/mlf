#!/usr/bin/env python3
"""Separate newly executed work from inherited GitHub rerun rows, offline."""
import argparse
from collections import Counter
import json
from pathlib import Path

from report import job_interval, report, seconds, timestamp


def capture(run, pages):
    if not pages:
        raise ValueError("missing Jobs pages")
    # Keep the exact original inventory, identity and page validation.
    raw = report(run, pages, None, None)
    jobs = {j["id"]: j for page in pages for j in page["jobs"]}
    return raw, jobs


def slot(job):
    """One runner cannot execute two different jobs over the same interval."""
    start, end = job_interval(job)
    if (job["conclusion"] not in (None, "skipped", "") and type(job["runner_id"]) is int
            and job["runner_id"] > 0 and seconds(start, end) is not None):
        return job["runner_id"], start, end
    return None


def ambiguous_runners(jobs, boundary=None):
    """Reject a runner with overlapping leases or unfinished older work."""
    leases = {}
    ambiguous = set()
    for job in jobs.values():
        if job["conclusion"] == "skipped":
            continue
        key = slot(job)
        if key is None or (boundary is not None and key[2] >= boundary):
            ambiguous.add(job["runner_id"])
        else:
            runner, start, end = key
            leases.setdefault(runner, []).append((start, end))
    for runner, times in leases.items():
        times.sort()
        for first, second in zip(times, times[1:]):
            if first == second or first[1] > second[0]:
                ambiguous.add(runner)
    return ambiguous


def physical(job):
    """Match the observed execution, not the reissued job ID or creation time."""
    key = slot(job)
    group = job.get("runner_group_id")
    if (not key or not job["name"] or not job["runner_name"]
            or (group is not None and (type(group) is not int or group < 0))
            or not isinstance(job["labels"], list) or not job["labels"]
            or not isinstance(job.get("steps"), list) or not job["steps"]):
        return None
    _, start, end = key
    seen = set()
    timed = False
    for step in job["steps"]:
        if not isinstance(step, dict):
            return None
        number = step.get("number")
        if (type(number) is not int or number <= 0 or number in seen or not step.get("name")
                or step.get("status") != "completed" or not step.get("conclusion")):
            return None
        seen.add(number)
        if step["conclusion"] != "skipped":
            a, b = timestamp(step.get("started_at")), timestamp(step.get("completed_at"))
            if a is None or b is None or not start <= a <= b <= end:
                return None
            timed = True
    if not timed:
        return None
    # Hosted copies can change a missing group ID from 0 to null.
    return (key, job["name"], job["runner_name"], group or None,
            job.get("runner_group_name"), sorted(job["labels"]), job["conclusion"], job["steps"])


def check_pair(run, previous):
    fields = ("id", "workflow_id", "path", "event", "head_sha")
    if (type(previous["run_attempt"]) is not int
            or any(not run[k] or run[k] != previous[k] for k in fields)
            or not run["repository"]["id"] or run["repository"]["id"] != previous["repository"]["id"]
            or previous["run_attempt"] != run["run_attempt"] - 1):
        raise ValueError("need the preceding attempt of this repository, workflow, run and revision")
    a, b = timestamp(previous["run_started_at"]), timestamp(run["run_started_at"])
    if previous["status"] != "completed" or a is None or b is None or a >= b:
        raise ValueError("previous attempt must be complete with an earlier start")


def original(job, previous):
    """Do not certify a copy of a copy, or an interval with impossible metadata."""
    issued = timestamp(job.get("created_at"))
    if issued and timestamp(previous["run_started_at"]) <= issued <= timestamp(job["started_at"]):
        return physical(job)
    return None


def analyze(run, pages, previous=None):
    if type(run["run_attempt"]) is not int or run["run_attempt"] < 2:
        raise ValueError("supply a rerun (attempt >= 2)")
    boundary = timestamp(run["run_started_at"])
    if boundary is None:
        raise ValueError("missing rerun start")
    raw, jobs = capture(run, pages)
    prior = {}
    old = None
    if previous is not None:
        old, old_pages = previous
        check_pair(run, old)
        _, prior = capture(old, old_pages)
    ambiguous = ambiguous_runners(prior, boundary) | ambiguous_runners(jobs)
    earlier = {slot(j): j for j in prior.values() if slot(j)}
    rows = []
    for entry in raw["jobs"]:
        j = jobs[entry["id"]]
        row = {"id": j["id"], "name": j["name"], "seconds": entry["active_seconds"]}
        rows.append(row)
        key = slot(j)
        issued = timestamp(j.get("created_at"))
        proof = physical(j)
        if j["conclusion"] == "skipped":
            row["class"] = "skipped"
        elif (not proof or issued is None or issued < boundary or j["runner_id"] in ambiguous
              or (j["id"] in prior and slot(prior[j["id"]]) != key)):
            row.update({"class": "unknown", "reason": "missing or ambiguous execution"})
        elif key[1] >= issued and key not in earlier:
            row["class"] = "new"
        elif key[2] < boundary:
            if key in earlier and proof == original(earlier[key], old):
                row.update({"class": "inherited", "previous_job_id": earlier[key]["id"]})
            else:
                row.update({"class": "unknown", "reason": "no unique preceding execution match"})
        else:
            row.update({"class": "unknown", "reason": "overlapping or inconsistent clocks"})

    new = [r for r in rows if r["class"] == "new"]
    known = bool(rows) and run["status"] == "completed" and all(r["class"] != "unknown" for r in rows)
    return {
        "run": raw["run"],
        "previous_attempt": previous[0]["run_attempt"] if previous else None,
        "listed_runner_seconds": raw["total_runner_seconds"],
        "observed_new_runner_seconds": sum(r["seconds"] for r in new),
        "new_runner_seconds": sum(r["seconds"] for r in new) if known else None,
        "inherited_runner_seconds": sum(r["seconds"] for r in rows if r["class"] == "inherited"),
        "counts": dict(Counter(r["class"] for r in rows)),
        "jobs": rows,
    }


def load(paths):
    run, *pages = (json.loads(p.read_bytes()) for p in paths)
    return run, pages


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("current", nargs="+", type=Path,
                        help="attempt response followed by all Jobs pages")
    parser.add_argument("--previous", nargs="+", type=Path,
                        help="previous attempt response and Jobs pages")
    args = parser.parse_args()
    try:
        data = analyze(*load(args.current), previous=load(args.previous) if args.previous else None)
    except (KeyError, TypeError, ValueError, OSError) as exc:
        parser.error(str(exc))
    print(json.dumps(data, indent=2, sort_keys=True))


if __name__ == "__main__":
    main()
