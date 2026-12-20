#!/usr/bin/env python3
"""Measure the Mach-O writer using GHC and a native S0 seed.

Only S0 preparation uses LLVM/Clang or an optional external bridge. Each measured
generator runs with an empty PATH and generates the target object directly.
The workload is synthetic and does not time frontend or register allocation.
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
SOURCE = HERE / "scale/Main.hs"
IMPORTS = [ROOT / "libraries" / pkg for pkg in ("mlf-foundation", "mlf-llvm")]


def build(args, directory):
    directory.mkdir()
    with (directory / "build.log").open("wb") as log:
        def invoke(command, out=log):
            subprocess.run(command, cwd=directory, check=True, stdout=out, stderr=log)

        invoke([args.ghc, "--make", "-j1", "-O2", "-rtsopts", "-v0", "-Wno-star-is-type",
                "-Werror=incomplete-patterns", "-Werror=incomplete-uni-patterns",
                "-i" + str(ROOT / "host/ghc"), *["-i" + str(p) for p in IMPORTS],
                "-outputdir", directory, "-I" + str(ROOT / "runtime"), SOURCE,
                ROOT / "host/ghc/cbits/host.c", ROOT / "runtime/mlf_process_supervisor.c", "-o", "host"])
        with (directory / "seed.ll").open("wb") as stream:
            invoke([args.emlf.resolve(), "--no-prelude", *[x for p in IMPORTS for x in ("-i", p)],
                    "--emit-llvm-gc", SOURCE], stream)
        if args.ncg is not None:
            invoke([args.ncg.resolve(), "seed.ll", "-o", "seed.o"])
        else:
            invoke(["/usr/bin/clang", "-O2", "-Wno-override-module", "-c", "seed.ll", "-o", "seed.o"])
        invoke(["/usr/bin/clang", "seed.o", args.runtime.resolve(), args.gmp.resolve(),
                "-Wl,-stack_size,0x10000000", "-o", "native"])


def measure(directory, kind, count, phase, trial):
    work = directory / kind
    binary = directory / "s0" / kind
    command = ["/usr/bin/time", "-lp", binary, str(count), phase]
    if kind == "host":
        command.extend(["+RTS", "-s", "-RTS"])
    env = dict(os.environ, MLF_GC_STATS="1", PATH=str(directory / "no-tools"))
    result = subprocess.run(command, cwd=work, env=env, capture_output=True, text=True)
    log = work / f"{count}-{phase}-{trial}.log"
    log.write_text(result.stderr)
    result.check_returncode()
    expected = count * 2 + 2 if phase == "symbols" else count * 50 * 4
    if int(result.stdout.strip()) != expected:
        raise RuntimeError(f"unexpected count in {log}")

    def number(pattern):
        match = re.search(pattern, result.stderr)
        if not match:
            raise RuntimeError(f"missing {pattern} in {log}")
        return match[1].replace(",", "")

    row = dict(kind=kind, functions=count, phase=phase, trial=trial,
               real_s=float(number(r"real ([\d.]+)")), user_s=float(number(r"user ([\d.]+)")),
               max_rss_bytes=int(number(r"(\d+)  maximum resident set size")),
               instructions=int(number(r"(\d+)  instructions retired")),
               cycles=int(number(r"(\d+)  cycles elapsed")))
    if kind == "host":
        row["heap_alloc_bytes"] = int(number(r"([\d,]+) bytes allocated in the heap"))
    else:
        row["nursery_alloc_bytes"] = int(number(r"nursery_alloc_bytes=(\d+)"))
        row["minor_gc_ms"] = float(number(r"minor_gc_ms=([\d.]+)"))
    if phase == "full":
        data = (work / "scale.o").read_bytes()
        row.update(size=len(data), sha256=hashlib.sha256(data).hexdigest())
    return row


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("emlf", type=Path, help="S0 bootstrap compiler")
    parser.add_argument("runtime", type=Path, help="runtime.o matching S0")
    parser.add_argument("--ncg", type=Path, help="optional external LLVM-to-object bridge; defaults to clang -O2")
    parser.add_argument("--ghc", default="ghc")
    parser.add_argument("--gmp", type=Path, default=Path("/opt/homebrew/opt/gmp/lib/libgmp.a"))
    parser.add_argument("--output", required=True, type=Path, help="new output directory")
    parser.add_argument("--trials", type=int, default=2)
    args = parser.parse_args()
    if args.trials < 1:
        parser.error("at least one trial is required")
    directory = args.output.resolve()
    directory.mkdir(parents=True)
    build(args, directory / "s0")
    for kind in ("host", "native"):
        (directory / kind).mkdir()
        measure(directory, kind, 10, "full", 0)  # First launch and code signing.
    digests = {}
    with (directory / "measurements.jsonl").open("w") as output:
        for trial in range(1, args.trials + 1):
            for phase in ("full", "encode", "build", "symbols"):
                for count in ([6250, 12500, 25000] if phase == "full" else [25000]):
                    for kind in (["host", "native"] if trial % 2 else ["native", "host"]):
                        row = measure(directory, kind, count, phase, trial)
                        if phase == "full" and row["sha256"] != digests.setdefault(count, row["sha256"]):
                            raise RuntimeError(f"different object bytes for {count} functions")
                        print(json.dumps(row, sort_keys=True), file=output, flush=True)
                    if phase == "full":
                        data = (directory / "native/scale.o").read_bytes()
                        if data != (directory / "host/scale.o").read_bytes():
                            raise RuntimeError(f"object mismatch in trial {trial} at {count}")
    for count, digest in digests.items():
        print(count, digest)


if __name__ == "__main__":
    main()
