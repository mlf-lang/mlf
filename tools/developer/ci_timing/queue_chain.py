#!/usr/bin/env python3
"""Match a sequence of completed main-queue attempts to actual PR merges offline."""
import argparse
from itertools import groupby
import json
from pathlib import Path
import re

from aggregate import positive_id, require, statistics, validate
from report import job_interval, report, seconds, timestamp


def trace_group(sample, seen):
    pr, run = sample["pull"], sample["run"]
    repo, target = run["repository"], pr["base"]
    number, head = pr["number"], run["head_sha"]
    require(positive_id(number) and pr["merged"] is True and pr["state"] == "closed"
            and target["ref"] == "main" and repo["full_name"] == "mlf-lang/mlf"
            and target["repo"]["full_name"] == repo["full_name"]
            and positive_id(repo["id"]) and repo["id"] == target["repo"]["id"]
            and pr["merge_commit_sha"] == head, "not an exact main merge")
    require(run["event"] == "merge_group" and run["run_attempt"] == 1
            and run["path"] == ".github/workflows/ci.yml"
            and run["status"] == "completed" and run["conclusion"] == "success",
            "expected successful CI merge group, first attempt")
    branch = re.fullmatch(rf"gh-readonly-queue/main/pr-{number}-([a-f0-9]{{40}})", run["head_branch"])
    require(branch, "wrong queue ref")
    base = branch[1]

    def unique(kind, value):
        require(value not in seen[kind], f"repeated {kind}: {value}")
        seen[kind].add(value)

    unique("pull", number)
    unique("run", run["id"])
    cursor = head
    chain = sample["commits"]
    require(positive_id(pr["commits"]) and len(chain) == pr["commits"], "wrong segment size")
    for commit in chain:
        require(re.fullmatch("[a-f0-9]{40}", cursor) and commit["sha"] == cursor
                and len(commit["parents"]) == 1 and cursor != base, "invalid linear segment")
        unique("commit", cursor)
        cursor = commit["parents"][0]["sha"]
    require(cursor == base and base not in {c["sha"] for c in chain}, "wrong parent")

    events = {}
    require(0 < len(sample["timeline"]) < 100, "need a single short complete timeline page")
    for event in sample["timeline"]:
        tag = event["event"]
        if tag in ("added_to_merge_queue", "removed_from_merge_queue", "merged"):
            require(tag not in events and positive_id(event["id"]), "ambiguous queue history")
            unique("event", event["id"])
            events[tag] = event
    require(events["merged"]["commit_id"] == head, "timeline commit mismatch")
    added = timestamp(events["added_to_merge_queue"]["created_at"])
    removed = timestamp(events["removed_from_merge_queue"]["created_at"])
    merged = timestamp(pr["merged_at"])
    created = timestamp(run["created_at"])
    require(merged == timestamp(events["merged"]["created_at"])
            and added <= created <= merged and created <= removed
            and abs((removed - merged).total_seconds()) <= 1,
            "ambiguous queue or merge timing")

    pages = sample["jobs"]
    for page in pages:
        require(positive_id(page["total_count"]) and page["jobs"]
                and all(positive_id(j["run_attempt"]) and (j["conclusion"] == "skipped"
                        or positive_id(j["runner_id"])) for j in page["jobs"]),
                "missing assignments or inconsistent page")
    data = report(run, pages, None, None)
    validate(data)
    jobs = data["jobs"]
    active = [j for j in jobs if j["conclusion"] != "skipped"]
    require(len(active) > 1 and all(j["status"] == "completed" for j in jobs)
            and all(j["conclusion"] == "success" and j["active_seconds"] is not None
                    for j in active), "missing work or inconsistent result")
    gates = [j for j in jobs if j["name"] == "PR gate"]
    require(len(gates) == 1 and gates[0] in active, "ambiguous or unmeasured gate")
    gate_start, gate_end = job_interval(gates[0])
    post = []
    for job in jobs:
        unique("job", job["id"])
        if job["conclusion"] == "skipped":
            continue
        start, end = job_interval(job)
        require(created <= start and (job == gates[0] or end <= gate_start),
                "inconsistent attempt clock or job after gate")
        if end > merged:
            post.append({"job_id": job["id"], "name": job["name"],
                         "started_after_merge": start > merged,
                         "active_seconds": seconds(max(start, merged), end)})
    row = {
        "pull": number, "head": head, "base": base, "run": run["id"], "gate": gates[0]["id"],
        "selection": data["job_selection_sha256"], "queued_at": added.isoformat(),
        "created_at": created.isoformat(), "merged_at": merged.isoformat(), "gate_end": gate_end.isoformat(),
        "enqueue_to_creation": seconds(added, created), "creation_to_gate": seconds(created, gate_end),
        "enqueue_to_merge": seconds(added, merged), "runner_seconds": data["total_runner_seconds"],
        "post_merge_runner_seconds": sum(j["active_seconds"] for j in post),
        "post_merge_jobs": sorted(post, key=lambda j: j["job_id"]),
    }
    return row, added, created, merged, gate_end


def summarize(samples):
    require(samples, "empty trace")
    seen = {k: set() for k in ("pull", "run", "commit", "event", "job")}
    traces = [trace_group(x, seen) for x in samples]
    require(len({x["run"]["workflow_id"] for x in samples}) == 1
            and len({x["run"]["repository"]["id"] for x in samples}) == 1
            and len({r["selection"] for r, *_ in traces}) == 1, "mixed workflows or jobs")
    require(traces[0][0]["base"] not in seen["commit"], "cycle in commit sequence")
    for before, after in zip(traces, traces[1:]):
        require(after[0]["base"] == before[0]["head"]
                and before[1] <= after[1] and before[3] <= after[3],
                "need contiguous segments in queue and merge order")
    groups = 0
    for when, members in groupby(traces, key=lambda x: x[3]):
        group = list(members)
        tip = group[-1]
        require(tip[4] <= when, "cannot account for merge with supplied gate records")
        for row, _, _, _, end in group:
            row["same_second_tip"] = tip[0]["pull"]
            row["own_gate_after_merge"] = end > when
        groups += 1
    rows = [r for r, *_ in traces]
    return {"schema": "mlf-queue-chain-v1", "pulls": len(rows), "merge_timestamps": groups,
            "enqueue_to_last_merge": seconds(traces[0][1], traces[-1][3]),
            "own_gate_after_merge": [r["pull"] for r in rows if r["own_gate_after_merge"]],
            "measurements_seconds": {k: statistics([r[k] for r in rows]) for k in (
                "enqueue_to_creation", "creation_to_gate", "enqueue_to_merge",
                "runner_seconds", "post_merge_runner_seconds")}, "rows": rows}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("samples", nargs="+", type=Path, help="JSON segments in commit order")
    args = parser.parse_args()
    try:
        result = summarize([json.loads(path.read_bytes()) for path in args.samples])
    except (OSError, KeyError, ValueError, TypeError, AttributeError, OverflowError) as exc:
        parser.exit(2, f"invalid queue chain: {exc}\n")
    print(json.dumps(result, indent=2, sort_keys=True, allow_nan=False))


if __name__ == "__main__":
    main()
