#!/usr/bin/env python3
"""Time one fresh compiler-tests select invocation, without changing hosted shards.

Run from the repo root with the same prepared toolset, environment and cache
policy as the run being compared. The output directory must be new. Elapsed
time includes child startup, preparation, the selected family and the child's
own checks; it is NOT the family's marginal cost inside a batched worker.
The timing sidecar is diagnostic only, never a cached pass or a shard weight.
"""
import argparse
import hashlib
import json
from pathlib import Path
import subprocess
import time

from backend_shard import case_inventory, verify_execution, worker_command
import tomllib


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("family", help="Exact catalog ID, e.g. backends/io-monad-laws")
    parser.add_argument("toolset", type=Path, help="Directory with compiler-tests, mlfpkg and emlf")
    parser.add_argument("output_dir", type=Path, help="New directory for this sample and its evidence")
    parser.add_argument("cache_dir", type=Path, help="Build cache; use equivalent cache state for matched samples")
    args = parser.parse_args()

    catalog = tomllib.loads(Path("tests/test-catalog.toml").read_text(encoding='utf-8'))
    families = [f for f in catalog["families"] if f["unit"] == "backends"]
    selected = [f for f in families if f["id"] == args.family]
    if len(selected) != 1:
        parser.error(f"expected one exact backend family ID, got {args.family!r}")
    expected = case_inventory(selected)
    total = len(case_inventory(families))

    # No pre-existing build directory or observations may qualify a sample.
    args.output_dir.mkdir(parents=True, exist_ok=False)
    build = args.output_dir / "build"
    cache = args.cache_dir.resolve()
    if cache == build.resolve() or build.resolve() in cache.parents:
        parser.error("the shared build cache must not be inside the fresh build directory")
    (cache / ".locks").mkdir(parents=True, exist_ok=True)
    cmd = worker_command(args.toolset.resolve(), selected, build.resolve(), cache)
    started = time.monotonic_ns()
    child = subprocess.run(cmd)
    elapsed = time.monotonic_ns() - started
    if child.returncode:
        return child.returncode if child.returncode > 0 else 128 - child.returncode

    directory = build / "selected/backends"
    pairs = verify_execution(directory, expected, total)
    receipt = (directory / "verification.json").read_bytes()
    verified = json.loads(receipt)
    if (verified["complete"] is not True or
            verified["family_reports"]["backends:compact-gc"]["result"]["ids"] != [args.family]):
        raise ValueError("compiler-tests did not verify exactly the requested family")

    sample = {"schema_version": 1, "boundary": "single-family-compiler-tests-select-process",
              "family": args.family, "wall_ns": elapsed, "cases": len(expected), "paired_rows": pairs,
              "verification": "build/selected/backends/verification.json",
              "verification_sha256": hashlib.sha256(receipt).hexdigest()}
    with (args.output_dir / "family-command-timing.json").open("x") as out:
        print(json.dumps(sample, sort_keys=True), file=out)
    print(f"{args.family}: {elapsed / 1e9:.3f}s ({len(expected)} cases, {pairs} paired rows)")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
