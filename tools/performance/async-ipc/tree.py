"""Linux RSS snapshots at a barrier. No process-local high-water summation."""

import os
from pathlib import Path
from time import monotonic_ns, sleep

INTERVAL_NS = 1_000_000
SWEEPS = 2


def require(condition, message):
    if not condition:
        raise ValueError(message)


def descendants(root):
    # A child may belong to any of the threaded RTS's tasks. Do not follow
    # process groups: the MLF guardian gives its child a new session.
    parents = {root: 0}
    pending = [root]
    while pending:
        pid = pending.pop()
        for file in Path(f"/proc/{pid}/task").glob("*/children"):
            for child in map(int, file.read_bytes().split()):
                require(child not in parents, "duplicate child in /proc")
                parents[child] = pid
                pending.append(child)
    return parents


def resident_kib(pid):
    with open(f"/proc/{pid}/smaps_rollup", "rb") as stream:
        for line in stream:
            if line.startswith(b"Rss:"):
                _, value, unit = line.split()
                require(unit == b"kB" and int(value) > 0, "invalid RSS")
                return int(value)
    raise ValueError(f"missing RSS for {pid}")


def sample(root, ids):
    """Keep all members blocked through two complete sweeps of this cohort."""
    parents = descendants(root)
    allowed = os.sched_getaffinity(0)
    require(all(os.sched_getaffinity(pid) <= allowed for pid in parents), "CPU affinity escaped")
    sweeps = []
    for _ in range(SWEEPS):
        if sweeps:
            remaining = sweeps[-1][0] + INTERVAL_NS - monotonic_ns()
            if remaining > 0:
                sleep(remaining / 1e9)
        start = monotonic_ns()
        rss = [resident_kib(pid) for pid in parents]
        sweeps.append([start, monotonic_ns(), rss])
    require(descendants(root) == parents, "tree changed at barrier")
    return {"ids": ids, "parents": list(parents.items()), "sweeps": sweeps}


def peak(root, guarded, children, cohorts, jobs):
    """Validate the actual worker/guardian graph against independent stdout."""
    seen = set()
    totals = []
    require(len(cohorts) * jobs == len(children), "missing RSS cohort")
    for cohort in cohorts:
        ids = cohort["ids"]
        require(len(ids) == jobs and len(set(ids) - seen) == jobs, "missing or repeated id")
        seen.update(ids)
        expected = {root: 0}
        for i in ids:
            _, pid, parent, *_ = children[i]
            if guarded:
                expected[parent] = root
            expected[pid] = parent
        rows = cohort["parents"]
        require(len(rows) == 1 + jobs * (2 if guarded else 1)
                and dict(rows) == expected, "incomplete process tree")
        sweeps = cohort["sweeps"]
        require(len(sweeps) == SWEEPS, "missing sweep")
        previous = 0
        for start, end, rss in sweeps:
            require(previous < start < end and all(
                children[i][3] <= start and end <= children[i][4] for i in ids
            ), "outside live cohort")
            previous = end
            require(len(rss) == len(rows) and all(type(x) is int and x > 0 for x in rss),
                    "incomplete RSS")
            totals.append(sum(rss))
    require(seen == set(range(len(children))), "incomplete worker coverage")
    return max(totals)
