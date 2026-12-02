#!/usr/bin/env python3
"""Run and attest one disjoint share of the reviewed hosted backend families."""
import argparse
import json
import os
from pathlib import Path
import subprocess


# Weights are mean wall seconds from GitHub-hosted O0 runs 46680972283 (#90)
# and 46694621117 (#91); see docs/ci.md.
FAMILY_SECONDS = {
    "boolean-lowering": 164,
    "byte-input-runtime": 345,
    "byte-io-failure": 44,
    "byte-language": 96,
    "byte-runtime": 1171,
    "byte-specialization": 885,
    "byte-target-validation": 51,
    "byte-workloads": 129,
    "constructor-projection": 372,
    "crate-cli": 344,
    "crate-invalidation": 28,
    "crate-linking": 750,
    "dna-workloads": 265,
    "environment-slots": 191,
    "example-corpus": 218,
    "force-reuse": 154,
    "guards": 328,
    "higher-order-specialization": 463,
    "io-failures": 88,
    "io-language": 310,
    "io-monad-laws": 248,
    "io-runtime": 885,
    "io-target-validation": 17,
    "module-cli": 13,
    "module-execution": 307,
    "native-arithmetic-boundaries": 8,
    "native-optimization": 354,
    "numeric-failures": 1318,
    "numeric-language": 51,
    "numeric-runtime": 980,
    "numeric-specialization": 720,
    "numeric-target-validation": 2,
    "numeric-workloads": 246,
    "prelude-import-equivalence": 164,
    "prelude-language": 369,
    "prelude-runtime": 437,
    "primitive-failures": 715,
    "primitive-host-io": 453,
    "primitive-language": 122,
    "primitive-runtime": 1774,
    "snake": 116,
    "state-runtime": 1490,
    "state-workers": 141,
    "strict-fields": 49,
    "strict-wrappers": 123,
    "surface-language": 981,
    "table-language": 75,
    "table-runtime": 403,
    "table-specialization": 192,
    "target-runtime-input": 199,
    "target-semantics": 61,
    "target-validation": 2,
    "tree-workload": 28,
}
# Shards 2 and 3 wait on parity-checks (~1326s) and lifecycle-checks (~1944s)
# while warm backends-suite finishes in ~330s, delaying their warm-suite starts
# by ~996s and ~1614s relative to shards 1 and 4-8.
CAMPAIGN_SECONDS = (0, 996, 1614, 0, 0, 0, 0, 0)
BACKENDS = ("interpreter", "llvm")


def partition(families):
    by_name = {family["id"].removeprefix("backends/"): family for family in families}
    if len(families) != 53 or by_name.keys() != FAMILY_SECONDS.keys():
        raise ValueError("Hosted timing inventory must match all 53 catalog families")
    loads = list(CAMPAIGN_SECONDS)
    assignment = {}
    for name in sorted(by_name, key=FAMILY_SECONDS.__getitem__, reverse=True):
        index = min(range(len(loads)), key=loads.__getitem__)
        assignment[name] = index
        loads[index] += FAMILY_SECONDS[name]
    # Preserve catalog order within each selection passed to compiler-tests.
    return [[family for name, family in by_name.items() if assignment[name] == index]
            for index in range(len(loads))]


def case_inventory(families):
    cases = {}
    for family in families:
        evidence = family["evidence"]
        labels, counts = evidence["labels"], evidence["row_counts"]
        if (len(labels) != len(counts) or len(labels) != evidence["fixtures"]
                or any(type(n) is not int or n < 0 for n in counts) or sum(counts) != evidence["rows"]):
            raise ValueError(f"Invalid catalog fixture/row counts for {family['id']}")
        for label, count in zip(labels, counts):
            suffix = "".join(c if c.isascii() and (c.isalnum() or c in ".-") else f"_{ord(c)}_"
                             for c in label)
            identity = family["id"] + "/" + suffix
            if identity in cases:
                raise ValueError(f"Duplicate backend case ID: {identity}")
            cases[identity] = (label, count)
    return cases


def verify_execution(directory, expected, total):
    # compiler-tests checks the case and family journals, the public row indices
    # and per-label counts. Bind those rows to the actual pair of observations.
    with (directory / "compact-gc.cases.jsonl").open() as stream:
        plan = json.loads(next(stream))
        cases = [row for row in map(json.loads, stream) if row["event"] == "case"]
    if (plan["total"] != total or len(cases) != len(expected)
            or {case["id"] for case in cases} != expected.keys()
            or any(case["status"] != "passed" or case["name"] != expected[case["id"]][0] for case in cases)):
        raise ValueError("Executed backend cases differ from the reviewed selection")

    matrix = directory / "matrix-compact-gc"
    remaining = {(identity, coord) for identity, (_, count) in expected.items() for coord in range(count)}
    pairs = len(remaining)
    if sum(1 for _ in matrix.glob("*.observation.json")) != len(BACKENDS) * pairs:
        raise ValueError("Unexpected number of backend observations")
    with (matrix / "rows.jsonl").open() as stream:
        for index, row in enumerate(map(json.loads, stream)):
            if row["index"] != index or row["backends"] != list(BACKENDS):
                raise ValueError(f"Invalid backend row {index}")
            coordinates = []
            for backend in BACKENDS:
                path = matrix / f"case-{index}-{backend}.observation.json"
                obs = json.loads(path.read_text())
                identity, coord = obs["case_id"], obs["coordinate"]
                if (obs["status"] != "observed" or obs["backend"] != backend or type(coord) is not int
                        or (identity, coord) not in remaining
                        or obs["label"] != row["label"] or row["label"] != expected[identity][0]):
                    raise ValueError(f"Invalid backend observation: {path}")
                coordinates.append((identity, coord))
            if coordinates[0] != coordinates[1]:
                raise ValueError(f"Unpaired interpreter/LLVM observations at row {index}")
            remaining.remove(coordinates[0])
    if remaining:
        raise ValueError(f"Missing backend coordinates: {sorted(remaining)}")
    return pairs


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("shard", type=int, choices=range(1, len(CAMPAIGN_SECONDS) + 1))
    parser.add_argument("toolset", type=Path)
    parser.add_argument("build_dir", type=Path)
    parser.add_argument("cache_dir", type=Path)
    args = parser.parse_args()
    catalog = json.loads(Path("tests/test-catalog.json").read_text())
    families = [family for family in catalog["families"] if family["unit"] == "backends"]
    inventory = case_inventory(families)
    if len(inventory) != 541 or sum(count for _, count in inventory.values()) != 599:
        raise ValueError("Hosted backend contract requires 541 distinct cases and 599 paired rows")
    selected = partition(families)[args.shard - 1]
    options = [arg for family in selected for arg in ("--family", family["id"])]
    subprocess.run([args.toolset / "compiler-tests", "select", *options,
                    "--manager", args.toolset / "mlfpkg", "--compiler", args.toolset / "emlf",
                    "--build-dir", args.build_dir, "--cache-dir", args.cache_dir], check=True)

    expected = case_inventory(selected)
    pairs = verify_execution(args.build_dir / "selected/backends", expected, len(inventory))
    print(f"Verified shard {args.shard}: {len(selected)} families, {len(expected)} cases, {pairs} paired rows")
    if "GITHUB_OUTPUT" in os.environ:
        with open(os.environ["GITHUB_OUTPUT"], "a") as output:
            print(f"shard_{args.shard}={args.shard}", file=output)


if __name__ == "__main__":
    main()
