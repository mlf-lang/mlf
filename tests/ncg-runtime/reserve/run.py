#!/usr/bin/env python3
"""Measure native generation and execution of repeated nursery reservations on Darwin."""

import argparse
import os
from pathlib import Path
import subprocess

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("emlf", type=Path)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--gmp", type=Path, default=Path("/opt/homebrew/opt/gmp/lib/libgmp.a"))
    parser.add_argument("--workers", type=int, default=5000)
    parser.add_argument("--iterations", type=int, default=30000000)
    args = parser.parse_args()
    root = args.output.resolve()
    root.mkdir(parents=True)
    gmp = args.gmp.resolve()
    paths = [ROOT / "libraries" / name for name in ("mlf-foundation", "mlf-language-core", "mlf-llvm", "mlf-llvm-core", "mlf-xmlf")]
    includes = [item for path in paths for item in ("-i", path)]
    env = dict(os.environ, PATH=str(root / "no-tools"))
    subprocess.run([args.emlf.resolve(), "--no-prelude", *includes, "--emit-object", "--object",
                    "generate.o", HERE / "Main.hs"], cwd=root, env=env, check=True)
    cc = ["/usr/bin/clang", "-O2", "-std=c11", "-Wall", "-Wextra"]
    subprocess.run([*cc, "-I", gmp.parent.parent / "include", "generate.o",
                    ROOT / "runtime/mlf_runtime.c", gmp, "-Wl,-stack_size,0x10000000",
                    "-o", "generate"], cwd=root, check=True)
    with (root / "generate.log").open("w") as log:
        subprocess.run(["/usr/bin/time", "-l", root / "generate", str(args.workers)],
                       cwd=root, env=dict(env, MLF_GC_STATS="1"), stderr=log, check=True)
    print("workers.o bytes", (root / "workers.o").stat().st_size)
    subprocess.run([*cc, "-Werror", HERE / "caller.c", "workers.o", "-o", "probe"],
                   cwd=root, check=True)
    with (root / "execute.log").open("w") as log:
        subprocess.run(["/usr/bin/time", "-l", root / "probe", str(args.iterations)],
                       cwd=root, env=env, stderr=log, check=True)
    for phase in ("generate", "execute"):
        print(phase)
        for line in (root / (phase + ".log")).read_text().splitlines():
            if any(k in line for k in ("instructions retired", "cycles elapsed", "maximum resident")):
                print(line.strip())


if __name__ == "__main__":
    main()
