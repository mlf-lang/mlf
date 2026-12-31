"""Design, record validation, paired estimates and exact median intervals."""

from collections import defaultdict
from functools import lru_cache
import json
from statistics import median

import tree
from tree import require

MLF = ["mlf-ncg", "llvm"]
GHC = ["ghc-N", "ghc-xn"]
VARIANTS = MLF + GHC
CASES = {"cold": (0, 0), "single": (1, 1), "all100": (100, 100), "jobs4": (100, 4)}
ORDERS = ["ABBA", "BAAB"]
GROUPS = 20


def schedule(smoke):
    # Project each eight-slot sequence onto any one MLF/GHC pair.
    cases = list(CASES)
    for group in range(1 if smoke else GROUPS):
        a = MLF[::-1] if group % 2 else MLF
        b = GHC[::-1] if group % 4 >= 2 else GHC
        for case in cases:
            for metric in ("wall", "rss"):
                repeats = 25 if metric == "wall" and case in ("cold", "single") and not smoke else 1
                for order in (ORDERS[::-1] if group % 2 else ORDERS):
                    half = a + b if order == "ABBA" else b + a
                    for slot, variant in enumerate(half + half[::-1]):
                        yield [group, case, metric, order, slot, variant], repeats
        cases = cases[1:] + cases[:1]


@lru_cache(maxsize=100)
def checksum(i):
    value = i + 558
    for k in range(4096):
        value = (1664525 * value + k + 1013904223) % (2**32)
    return value


def check_batch(run, count, jobs, guarded, memory):
    root, start, end = run["root"], run["start"], run["end"]
    require(run["reaped"] == count, "incomplete reap")
    children = run["children"]
    require(len(children) == count, "wrong output count")
    members = {root}
    events = []
    for i, (index, pid, parent, begin, finish, digest) in enumerate(children):
        require(index == i and digest == checksum(i), "wrong child id or checksum")
        require(0 < start <= begin < finish <= end, "invalid clock interval")
        require(pid > 0 and pid not in members, "invalid or repeated child")
        members.add(pid)
        if guarded:
            require(parent > 0 and parent not in members, "missing or repeated guardian")
            members.add(parent)
        else:
            require(parent == root, "unexpected parent")
        events.extend([(begin, 1), (finish, -1)])
    live = overlap = 0
    for _, change in sorted(events):  # end before start at ties
        live += change
        overlap = max(live, overlap)
    require(0 < overlap <= jobs, "permit count exceeded")
    if memory or jobs == 100:
        require(overlap == jobs, "missing simultaneous cohort")
    if memory:
        return tree.peak(root, guarded, children, run["samples"], jobs), overlap
    require(not run["samples"], "RSS instrumentation on timed path")
    return end - start, overlap


def validate(key, runs, repeats):
    _, case, metric, _, _, variant = key
    require(len(runs) == repeats, "missing repetitions")
    if case == "cold":
        require(all(type(r) is int and r > 0 for r in runs), "invalid singleton")
        return runs, []
    pairs = [check_batch(r, *CASES[case], variant in MLF, metric == "rss") for r in runs]
    return [v for v, _ in pairs], [n for _, n in pairs]


def quantiles(values):
    data = sorted(values)
    return {f"p{p}": data[(len(data) * p - 1) // 100] for p in (50, 95, 99)}


def interval(ratios):
    require(len(ratios) == GROUPS == 20, "need 20 independent paired groups")
    # Exact sign interval. 1 - 2*sum(C(20,i),i=0..5)/2**20 = 0.95861.
    data = sorted(ratios)
    return {"estimate": median(data), "lower": data[5], "upper": data[-6]}


def compare(blocks, case, backend):
    comparisons = {}
    for ghc in GHC:
        comparisons[ghc] = {}
        paired = {}
        for direction in [*ORDERS, "combined"]:
            orders = ORDERS if direction == "combined" else [direction]
            metrics = {}
            for metric in ("wall", "rss"):
                def value(g, v):
                    entries = [x for o in orders for x in blocks[g, case, metric, o, v]]
                    return sum(entries) if metric == "wall" else max(entries)

                ratios = [value(g, backend) / value(g, ghc) for g in range(GROUPS)]
                paired[direction, metric] = ratios
                metrics[metric] = interval(ratios)
            comparisons[ghc][direction] = metrics
        comparisons[ghc]["ABBA_over_BAAB"] = {
            m: interval([x / y for x, y in zip(paired["ABBA", m], paired["BAAB", m])])
            for m in ("wall", "rss")
        }
    return comparisons


def verdict(comparisons):
    for ghc in GHC:
        for direction in [*ORDERS, "combined"]:
            for metric in ("wall", "rss"):
                if comparisons[ghc][direction][metric]["upper"] >= 1:
                    return "unresolved"
    return "win"


def summarize(out):
    meta = json.loads((out / "run.json").read_text())
    smoke = meta["smoke"]
    require(type(smoke) is bool and meta["interval_ns"] == tree.INTERVAL_NS
            and meta["sweeps"] == tree.SWEEPS, "unexpected sampling plan")
    blocks = defaultdict(list)
    samples = defaultdict(list)
    with (out / "raw.jsonl").open() as stream:
        for key, repeats in schedule(smoke):
            record = json.loads(next(stream))
            require(record["key"] == key, "wrong case, order or slot")
            group, case, metric, order, slot, variant = key
            values, overlaps = validate(key, record["runs"], repeats)
            blocks[group, case, metric, order, variant].extend(values)
            samples[case, variant, metric].extend(values)
            if metric == "wall":
                samples[case, variant, "overlap"].extend(overlaps)
            elif case != "cold":
                for run in record["runs"]:
                    for cohort in run["samples"]:
                        sweeps = cohort["sweeps"]
                        samples[case, variant, "scan"].extend(end - start for start, end, _ in sweeps)
                        samples[case, variant, "gap"].append(sweeps[1][0] - sweeps[0][0])
        require(not stream.read(), "extra records")
    result = {
        "smoke": smoke, "paired_groups": 1 if smoke else GROUPS,
        "unavailable": ["pipe IPC", "shared memory IPC", "async file", "async socket"],
        "cases": {},
    }
    for case, (count, jobs) in CASES.items():
        table = result["cases"][case] = {}
        for variant in VARIANTS:
            wall = samples[case, variant, "wall"]
            rss = samples[case, variant, "rss"]
            row = table[variant] = dict(n=len(wall), wall_ns=quantiles(wall), total_ns=sum(wall),
                                        rss_n=len(rss), peak_kib=max(rss), rss_kib=quantiles(rss))
            if count:
                overlaps = samples[case, variant, "overlap"]
                gaps = samples[case, variant, "gap"]
                scans = samples[case, variant, "scan"]
                row.update(reaped_wall=len(wall) * count, reaped_rss=len(rss) * count,
                           max_overlap=max(overlaps), overlap=quantiles(overlaps),
                           scans=len(scans), scan_ns=quantiles(scans), gap_ns=quantiles(gaps),
                           overrun_ticks=sum(max(0, gap // tree.INTERVAL_NS - 1) for gap in gaps),
                           missing_sweeps=len(rss) * (count // jobs) * tree.SWEEPS - len(scans))
            if not smoke and variant in MLF:
                row["ratios"] = compare(blocks, case, variant)
                row["verdict"] = verdict(row["ratios"])
    return result
