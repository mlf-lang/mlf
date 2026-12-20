#!/usr/bin/env python3
"""Measure cumulative native codegen stages on identical LowIR workers.

Supply a trusted native build of scale/Main.hs as --native to compare with
the GHC-hosted generator. No compiler or assembler runs during measurement.
The full run includes object serialization. Earlier runs force just the
stage-specific output counted in Main.hs and are diagnostic lower bounds.
Use --loops to add a self tail transfer and measure the production assignment
path ("assigned") alongside the general graph allocator controls.
"""

import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
STAGES = ("select", "allocate", "checked", "lower", "full")


def compile_host(ghc, build, include):
    build.mkdir()
    host = build / "host"
    sources = [ROOT / "libraries/mlf-foundation", ROOT / "libraries/mlf-llvm", *include]
    subprocess.run([
        ghc, "--make", "-j1", "-O2", "-v0", "-rtsopts", "-Werror=incomplete-patterns",
        "-Werror=incomplete-uni-patterns", "-i" + str(ROOT / "host/ghc"),
        *("-i" + str(p.resolve()) for p in sources), "-outputdir", build,
        "-I" + str(ROOT / "runtime"), HERE / "scale/Main.hs", ROOT / "host/ghc/cbits/host.c",
        ROOT / "runtime/mlf_process_supervisor.c", "-o", host,
    ], cwd=build, check=True)
    return host


def measure(work, name, executable, count, stage, loops):
    work.mkdir()
    command = ["/usr/bin/time", "-lp", executable, str(count)]
    if loops:
        command.append("loop")
    command.append(stage)
    if name == "host":
        command.extend(["+RTS", "-s", "-RTS"])
    run = subprocess.run(command, text=True, capture_output=True, cwd=work,
                         env=dict(os.environ, MLF_GC_STATS="1", PATH=str(work / "no-tools")))
    (work / "stats").write_text(run.stderr)
    run.check_returncode()

    def field(pattern):
        match = re.search(pattern, run.stderr)
        if not match:
            raise ValueError(f"missing {pattern} in {work / 'stats'}")
        return match.group(1).replace(",", "")

    row = {
        "stage": stage, "generator": name, "count": count, "result": int(run.stdout),
        "wall": float(field(r"real\s+([.0-9]+)")),
        "rss": int(field(r"(\d+)\s+maximum resident set size")),
        "retired": int(field(r"(\d+)\s+instructions retired")),
        "cycles": int(field(r"(\d+)\s+cycles elapsed")),
    }
    if loops:
        row["loops"] = True
    if name == "host":
        row["heap_bytes"] = int(field(r"([\d,]+) bytes allocated in the heap"))
    else:
        row["nursery_bytes"] = int(field(r"nursery_alloc_bytes=(\d+)"))
    if stage == "full":
        data = (work / "workers.o").read_bytes()
        row.update(bytes=len(data), sha256=hashlib.sha256(data).hexdigest())
    return row


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", required=True, type=Path)
    parser.add_argument("--native", type=Path, help="S0 executable built from scale/Main.hs")
    parser.add_argument("--ghc", default="ghc")
    parser.add_argument("--include", action="append", type=Path, default=[])
    parser.add_argument("--count", type=int, default=25000)
    parser.add_argument("--trials", type=int, default=2)
    parser.add_argument("--loops", action="store_true", help="include a self tail edge")
    args = parser.parse_args()
    if not 1 <= args.count <= 100000 or args.trials < 1:
        parser.error("expected 1..100000 workers and at least one trial")
    output = args.output.resolve()
    output.mkdir(parents=True)
    host = compile_host(args.ghc, output / "build", args.include)
    generators = [("host", host)]
    if args.native:
        generators.append(("native", args.native.resolve()))
    for name, exe in generators:
        measure(output / f"warmup-{name}", name, exe, 10, "full", args.loops)
    results = {}
    with (output / "times.jsonl").open("w") as log:
        for trial in range(1, args.trials + 1):
            stages = (*STAGES[:3], "assigned", *STAGES[3:]) if args.loops else STAGES
            for stage in stages:
                for name, exe in generators:
                    work = output / f"{trial}-{name}-{stage}"
                    row = measure(work, name, exe, args.count, stage, args.loops)
                    observed = row["result"], row.get("sha256")
                    if results.setdefault(stage, observed) != observed:
                        raise SystemExit(f"mismatched stage result in {work}")
                    print(json.dumps(dict(row, trial=trial)), file=log, flush=True)
            generators.reverse()
    print(output / "times.jsonl")


if __name__ == "__main__":
    main()
