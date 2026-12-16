#!/usr/bin/env python3
"""Describe a window of terminal first attempts; no scheduling or network access."""
import argparse
from collections import Counter, defaultdict
import json
from pathlib import Path

from aggregate import require, statistics, validate
from report import job_interval, report, seconds, timestamp


def occupancy(intervals, gaps):
    """Assigned jobs observed at once, not total capacity or billable work."""
    changes = Counter()
    for start, stop in intervals:
        changes[start] += 1
        changes[stop] -= 1
    waiting = Counter()
    for create, start in gaps:
        waiting[create] += 1
        waiting[start] -= 1
    current = pending = 0
    peak = None
    previous = None
    durations = Counter()
    dispatch = Counter()
    first = min(changes, default=None)
    # A job stops waiting at exactly the instant its own active interval begins.
    for clock in sorted(changes.keys() | waiting.keys()):
        if previous is not None:
            duration = seconds(previous, clock)
            if previous >= first:
                durations[current] += duration
            dispatch[current] += pending * duration
        current += changes[clock]
        pending += waiting[clock]
        peak = max(peak or 0, current)
        previous = clock
    return {"peak_observed": peak, "seconds_at_population": dict(durations),
            "dispatch_job_seconds_at_population": dict(dispatch)}


def summarize(runs, jobs, gate_name):
    cohorts, labels = defaultdict(list), defaultdict(list)
    intervals, gaps, assigned = [], [], []
    seen = set()
    for run in runs:
        key = run["id"]
        require(run["status"] == "completed" and run["run_attempt"] == 1,
                f"need a terminal first attempt: {key}")
        require(key in jobs, f"missing Jobs pages: {key}")
        pages = jobs[key]
        data = report(run, pages, None, None)
        validate(data)
        rows = {j["id"]: j for j in data["jobs"]}
        require(not seen.intersection(rows), "duplicate job ID across runs")
        seen.update(rows)
        signature = (run["workflow_id"], run["path"], run["event"],
                     run["conclusion"], data["job_selection_sha256"])
        raw = [j for page in pages for j in page["jobs"]]
        require(all(j["status"] == "completed" and j["conclusion"] for j in raw),
                f"inconsistent terminal capture: {key}")
        gate = [j for j in raw if j["name"] == gate_name]
        require(len(gate) <= 1, f"ambiguous gate name: {key}")
        elapsed = delay = None
        waits = []
        for j in raw:
            if j["conclusion"] == "skipped":
                continue
            row = rows[j["id"]]
            cost = row["active_seconds"]
            wait = None
            if cost is not None:
                start, stop = job_interval(j)
                intervals.append((start, stop))
                created = timestamp(j.get("created_at"))
                wait = seconds(created, start)
                if wait is not None:
                    gaps.append((created, start))
                if gate and j["id"] == gate[0]["id"]:
                    elapsed = seconds(timestamp(run["created_at"]), stop)
                    delay = wait
            pair = (wait, cost)
            labels[(run["event"], run["conclusion"], tuple(row["labels"]))].append(pair)
            assigned.append(pair)
            waits.append(wait)
        cohorts[signature].append({
            "id": key, "head": run["head_sha"], "jobs": len(raw),
            "non_skipped": len(waits), "gate_elapsed_seconds": elapsed,
            "gate_dispatch_seconds": delay,
            "dispatch_sum_seconds": sum(waits) if waits and None not in waits else None,
            "runner_seconds": data["total_runner_seconds"],
            "observed_runner_seconds": data["observed_runner_seconds"],
            "unmeasured_ids": data["unmeasured_non_skipped_job_ids"],
        })

    def metrics(pairs):
        return {"dispatch_seconds": statistics([w for w, _ in pairs]),
                "active_seconds": statistics([s for _, s in pairs])}

    return {
        "observed_jobs": len(seen), "non_skipped": len(assigned),
        "assigned_intervals": len(intervals), **metrics(assigned), **occupancy(intervals, gaps),
        "runner_groups": [
            {"event": event, "run_result": result, "labels": list(names), **metrics(pairs)}
            for (event, result, names), pairs in sorted(labels.items())
        ],
        "selections": [
            {"workflow_id": workflow, "path": path, "event": event, "run_result": result,
             "selection": selection, "attempts": sorted(group, key=lambda row: row["id"]),
             **{k: statistics([row[k] for row in group]) for k in (
                 "gate_elapsed_seconds", "gate_dispatch_seconds", "dispatch_sum_seconds",
                 "runner_seconds", "observed_runner_seconds")}}
            for (workflow, path, event, result, selection), group in sorted(cohorts.items())
        ],
    }


def window(repository, begin, end, run_pages, job_pages, prs=None, branch="main", gate="PR gate"):
    require(begin and end and begin < end, "invalid time window")
    runs = [r for page in run_pages for r in page["workflow_runs"]]
    require(runs and all(page["total_count"] == len(runs) for page in run_pages),
            "incomplete workflow run pages")
    ids = {r["id"] for r in runs}
    require(len(ids) == len(runs), "duplicate run")
    for run in runs:
        require(run["repository"]["full_name"] == repository, "run from a different repository")
        require(begin <= timestamp(run["created_at"]) < end, "run outside creation window")
    jobs = defaultdict(list)
    for page in job_pages:
        group = {j["run_id"] for j in page["jobs"]}
        require(len(group) == 1 and group <= ids, "empty, mixed or unknown Jobs page")
        jobs[next(iter(group))].append(page)
    result = summarize(runs, jobs, gate)
    result.update(repository=repository, created_from=begin.isoformat(), created_before=end.isoformat(),
                  run_count=len(ids), gate_name=gate, observed_merges=None)
    if prs is not None:
        require(len({pr["number"] for pr in prs}) == len(prs), "duplicate pull request")
        require(all(p["base"]["repo"]["full_name"] == repository for p in prs),
                "pull request from a different repository")
        merged = sorted(p["number"] for p in prs if p["base"]["ref"] == branch
                        and p["merged_at"] and begin <= timestamp(p["merged_at"]) < end)
        result["observed_merges"] = {"branch": branch, "pull_numbers": merged,
                                     "count": len(merged)}
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--repo", required=True, help="owner/name")
    parser.add_argument("--begin", required=True, help="inclusive ISO timestamp with offset")
    parser.add_argument("--end", required=True, help="exclusive ISO timestamp with offset")
    parser.add_argument("--runs", required=True, nargs="+", type=Path, help="workflow-run list pages")
    parser.add_argument("--jobs", required=True, nargs="+", type=Path, help="all attempt Jobs pages")
    parser.add_argument("--pulls", nargs="+", type=Path, help="optional closed pull list pages")
    parser.add_argument("--gate", default="PR gate", help="exact display name")
    parser.add_argument("--branch", default="main")
    args = parser.parse_args()

    def read(paths):
        return [json.loads(path.read_bytes()) for path in paths]

    try:
        prs = [pr for page in read(args.pulls) for pr in page] if args.pulls else None
        result = window(args.repo, timestamp(args.begin), timestamp(args.end), read(args.runs),
                        read(args.jobs), prs, args.branch, args.gate)
    except (OSError, KeyError, TypeError, ValueError, AttributeError) as exc:
        parser.exit(2, f"invalid window: {exc}\n")
    print(json.dumps(result, indent=2, sort_keys=True))


if __name__ == "__main__":
    main()
