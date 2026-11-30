#!/usr/bin/env python3
"""Run a disjoint share of the reviewed hosted backend families."""
import argparse
from collections import Counter
import json
from pathlib import Path
import subprocess


def partition(families):
    # Count execution rows, with one unit for source-only families. Preserve
    # catalog order within each selection passed to the existing suite runner.
    groups = [[], [], []]
    weights = [0] * len(groups)
    for family in families:
        index = min(range(len(groups)), key=weights.__getitem__)
        groups[index].append(family)
        weights[index] += max(1, family["evidence"]["rows"])
    return groups


def case_inventory(families):
    inventory = Counter()
    for family in families:
        for label in family["evidence"]["labels"]:
            suffix = "".join(c if c.isascii() and (c.isalnum() or c in ".-") else f"_{ord(c)}_"
                             for c in label)
            inventory[(family["id"] + "/" + suffix, label)] += 1
    return inventory


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("shard", type=int, choices=(1, 2, 3))
    parser.add_argument("toolset", type=Path)
    parser.add_argument("build_dir", type=Path)
    parser.add_argument("cache_dir", type=Path)
    args = parser.parse_args()
    catalog = json.loads(Path("tests/test-catalog.json").read_text())
    families = [family for family in catalog["families"] if family["unit"] == "backends"]
    groups = partition(families)
    selected = groups[args.shard - 1]
    total = sum(family["evidence"]["fixtures"] for family in families)
    rows = sum(family["evidence"]["rows"] for family in families)
    if (total, rows) != (541, 599):
        raise ValueError(f"Hosted backend contract changed: {total} fixtures and {rows} rows")

    inventory = case_inventory(families)
    if len(inventory) != total or sum((case_inventory(group) for group in groups), Counter()) != inventory:
        raise ValueError("Backend shards must partition every catalog case exactly once")

    options = [arg for family in selected for arg in ("--family", family["id"])]
    subprocess.run([args.toolset / "compiler-tests", "select", *options,
                    "--manager", args.toolset / "mlfpkg", "--compiler", args.toolset / "emlf",
                    "--build-dir", args.build_dir, "--cache-dir", args.cache_dir], check=True)

    # compiler-tests checks the exact plan, family journal, both backend names
    # and the reviewed row count for every fixture, including zero-row cases.
    # Also match the discovered case labels to the independent catalog.
    path = args.build_dir / "selected/backends/compact-gc.cases.jsonl"
    with path.open() as stream:
        plan = json.loads(next(stream))
        observed = Counter((row["id"], row["name"])
                           for row in map(json.loads, stream) if row["event"] == "case")
    expected = case_inventory(selected)
    if plan["total"] != total or observed != expected:
        raise ValueError("Backend registry or executed cases differ from the reviewed catalog")
    print(f"Verified {len(selected)} backend families and {sum(expected.values())} cases")


if __name__ == "__main__":
    main()
