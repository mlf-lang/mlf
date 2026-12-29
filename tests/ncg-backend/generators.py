#!/usr/bin/env python3
"""Compile the machine and runtime fixture generators through both direct producers."""
import argparse
import json
from pathlib import Path
import re
import subprocess
import sys

from replay import checked, clean_env, digest

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]


def exercise(directory, compiler, fixture, source, reference, runtime, gmp):
    directory.mkdir()
    paths = [fixture, ROOT / "libraries/mlf-foundation", ROOT / "libraries/mlf-llvm",
             ROOT / "libraries/mlf-llvm-core", ROOT / "libraries/mlf-language-core",
             ROOT / "libraries/mlf-xmlf"]
    flags = [item for path in paths for item in ("-i", path)]
    env = dict(clean_env(), PATH=str(directory / "no-tools"))
    obj = directory / "emit.o"
    with (directory / "compile.log").open("wb") as log:
        subprocess.run([compiler, "--no-prelude", *flags, "--emit-object", "--object", obj, source],
                       cwd=directory, env=env, check=True, timeout=1200, stderr=log)
    binary = directory / "emit"
    subprocess.run(["/usr/bin/clang", obj, runtime, gmp, "-Wl,-stack_size,0x10000000", "-o", binary],
                   cwd=directory, check=True)
    env.update(MLF_GC_VERIFY="2", MLF_NURSERY_MB="1", MLF_GC_STATS="1")
    result = subprocess.run([binary], cwd=directory, env=env, timeout=300, capture_output=True)
    (directory / "generate.log").write_bytes(result.stderr)
    result.check_returncode()
    count = re.search(rb"MLF_GC_STATS minor_gcs=(\d+)", result.stderr)
    checked(count and int(count[1]) > 0, f"no verified minor collection in {directory}")
    produced = directory / reference.name
    files = {p for p in directory.rglob("*") if p.suffix in {".o", ".ll", ".s", ".bc"}}
    checked(files == {obj, produced}, f"unexpected generator output in {directory}")
    checked(reference.read_bytes() == produced.read_bytes(), f"different result in {directory}")
    return dict(compiler_sha256=digest(compiler), generator_sha256=digest(obj),
                output_sha256=digest(produced), minor_gcs=int(count[1]))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("hosted", type=Path, help="hosted compiler")
    parser.add_argument("native", type=Path, help="native compiler built from the same sources")
    parser.add_argument("--gmp", type=Path, default=Path("/opt/homebrew/opt/gmp/lib/libgmp.a"))
    parser.add_argument("--output", type=Path, required=True, help="a new directory")
    args = parser.parse_args()
    root = args.output.resolve()
    root.mkdir(parents=True)
    compilers = [args.hosted.resolve(), args.native.resolve()]
    gmp = args.gmp.resolve()
    runtime = root / "runtime.o"
    subprocess.run(["/usr/bin/clang", "-O2", "-std=c11", "-I", gmp.parent.parent / "include",
                    "-c", ROOT / "runtime/mlf_runtime.c", "-o", runtime], check=True)
    results = {}
    for name, source, target in [("machine", "Main.hs", "generated.o"), ("runtime", "Emit.hs", "runtime.o")]:
        fixture = HERE.parent / ("ncg-" + name)
        oracle = root / (name + "-oracle")
        # Keep both independent controls and their original C tests.
        with (root / (name + "-oracle.log")).open("wb") as log:
            subprocess.run([sys.executable, "-B", fixture / "run.py", compilers[0], "--output", oracle],
                           cwd=ROOT, env=clean_env(), stdout=log, stderr=subprocess.STDOUT, check=True)
        reference = oracle / "ghc" / target
        runs = [exercise(root / (name + "-" + kind), compiler, fixture, fixture / source,
                         reference, runtime, gmp)
                for kind, compiler in zip(("hosted", "native"), compilers)]
        checked(runs[0]["generator_sha256"] == runs[1]["generator_sha256"],
                f"object mismatch between direct producers for {name}")
        results[name] = runs
        print(name, runs[0]["output_sha256"], [run["minor_gcs"] for run in runs], flush=True)
    (root / "summary.json").write_text(json.dumps(results, indent=2) + "\n")


if __name__ == "__main__":
    main()
