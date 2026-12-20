#!/usr/bin/env python3
"""Run the original backend suite, then replay its checked xMLF through direct objects."""
import argparse
import json
from pathlib import Path
import shutil
import subprocess
import sys

from modules import run_modules
from replay import checked, clean_env, digest

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
IMPORTS = [*sorted((ROOT / "libraries").glob("mlf-*")), ROOT / "testing",
           ROOT / "testing/tools", ROOT / "tests", ROOT / "tests/shared", ROOT / "bootstrap"]
SEARCH = [arg for path in IMPORTS for arg in ("-i", path)]
STACK = "-Wl,-stack_size,0x10000000"


def prepare_controls(d, seed, bridge, gmp):
    # S0 prepares the unchanged fixture runner and reference drivers.
    # These are separate processes from every direct object producer.
    flags = ["-std=c11", "-O2", "-I" + str(gmp.parent.parent / "include")]
    traced = ["-D" + name + "=mlf_test_" + name for name in ("getline", "fwrite", "fputc", "fflush")]
    for name, src, extra in [("trace", "tests/native/native_trace.c", []),
                             ("runtime", "runtime/mlf_runtime.c", []),
                             ("runtime-traced", "runtime/mlf_runtime.c", traced)]:
        subprocess.run(["/usr/bin/clang", *flags, *extra, "-c", ROOT / src, "-o", d / (name + ".o")],
                       check=True)
    for helper in ("binary_files", "host_support"):
        subprocess.run(["/usr/bin/clang", *flags, ROOT / f"tests/native/{helper}.c",
                        "-o", d / helper.replace("_", "-")], check=True)
    for target, src in (("RuntimeDriver", "bootstrap/RuntimeDriver.emlf"),
                        ("LLVMDriver", "bootstrap/LLVMDriver.emlf"),
                        ("backends", "tests/BackendSuiteMain.emlf")):
        ll = d / (target + ".ll")
        obj = d / (target + ".o")
        with ll.open("wb") as out, (d / (target + ".log")).open("wb") as err:
            subprocess.run([seed, *SEARCH, "--emit-llvm-gc", ROOT / src], cwd=ROOT, check=True,
                           stdout=out, stderr=err, timeout=1800)
        if bridge is not None:
            subprocess.run([bridge, ll, "-o", obj], check=True)
        else:
            subprocess.run(["/usr/bin/clang", "-O2", "-Wno-override-module", "-c", ll, "-o", obj], check=True)
        runtime = [d / "runtime-traced.o", d / "trace.o"] if target == "RuntimeDriver" else [d / "runtime.o"]
        subprocess.run(["/usr/bin/clang", obj, *runtime, gmp, STACK, "-o", d / target], check=True)
    print("Prepared interpreter, LLVM driver and original suite", flush=True)


def run_controls(d, seed, gmp, families):
    control = d / "control"
    matrix = control / "matrix-compact-gc"
    matrix.mkdir(parents=True)
    shutil.copyfile(d / "runtime-traced.o", matrix / "runtime.o")
    flags = control / "link-flags.bin"
    flags.write_bytes((str(gmp) + "\0" + STACK + "\0").encode())
    env = dict(clean_env(), MLF_NCG_REAL_HOST=str(d / "host-support"),
               MLF_TEST_HOST_SUPPORT=str(HERE / "capture.py"), MLF_TEST_ROOT=str(d),
               MLF_TEST_WORK=str(control), MLF_TEST_SOURCE_ROOT=str(ROOT),
               MLF_TEST_BINARY_FILES=str(d / "binary-files"), MLF_BOOTSTRAP_COMPILER=str(seed),
               MLF_BOOTSTRAP_LLVM=str(d / "LLVMDriver"), MLF_BOOTSTRAP_INTERPRETER=str(d / "RuntimeDriver"),
               MLF_TEST_COMPILATION_CACHE=str(d / "control-cache"), MLF_TEST_LINK_FLAGS_FILE=str(flags),
               MLF_LLVM_TEST_ABI="compact-gc", MLF_BOOTSTRAP_TIMEOUT_SECONDS="1800",
               MLF_TEST_FAMILY_REPORT=str(control / "families.jsonl"),
               MLF_TEST_CASE_REPORT=str(control / "cases.jsonl"), GC_INITIAL_HEAP_SIZE="8388608",
               GC_FREE_SPACE_DIVISOR="1", GC_MARKERS="1", MLF_CLANG="/usr/bin/clang", CC="/usr/bin/clang")
    selection = ["--families", *families] if families else []
    with (control / "suite.log").open("wb") as log:
        proc = subprocess.run([d / "backends", *selection], cwd=ROOT, env=env, stdout=log,
                              stderr=subprocess.STDOUT)
    (control / "suite.done").write_text(str(proc.returncode))
    proc.check_returncode()
    rows = [json.loads(x) for x in (matrix / "rows.jsonl").read_text().splitlines()]
    if not families:
        checked(len(rows) == 599, "expected all 599 serialized coordinates")
    for i, row in enumerate(rows):
        checked(row["index"] == i and row["backends"] == ["interpreter", "llvm"],
                f"missing control at row {i}")
    print(f"Original matrix passed {len(rows)} paired coordinates", flush=True)
    return matrix, len(rows)


def cli_checks(compiler, out):
    out.mkdir()
    env = dict(clean_env(), PATH=str(out / "no-tools"))
    target = out / "value.xmlf"
    obj = out / "value.o"
    value = subprocess.run([compiler, "--expr", "42"], cwd=out, env=env, check=True,
                           capture_output=True).stdout
    target.write_bytes(value)

    def emit(io, output, src, expected):
        mode = "--xmlf-to-object-io" if io else "--xmlf-to-object"
        result = subprocess.run([compiler, mode, "--object", output, src], input=value, env=env,
                                cwd=out, capture_output=True)
        checked(result.returncode == expected and not result.stdout, f"{src}: {result.stderr!r}")
        return result.stderr

    emit(False, obj, target, 0)
    first = obj.read_bytes()
    checked(first.startswith(bytes.fromhex("cffaedfe")), "missing Mach-O header")
    emit(False, out / "stdin.o", "-", 0)
    checked(first == (out / "stdin.o").read_bytes(), "stdin changed object bytes")
    checked(b"IO" in emit(True, obj, target, 1), "non-IO input was accepted")
    checked(first == obj.read_bytes(), "failed validation changed previous output")
    emit(False, target, target, 1)
    checked(target.read_bytes() == value, "object path replaced the input")
    malformed = ROOT / "tests/pr-smoke/malformed-before-effects.xmlf"
    rejected = out / "rejected.o"
    checked(b"target verification failed" in emit(False, rejected, malformed, 1), "wrong verification phase")
    checked(not rejected.exists(), "invalid xMLF published an object")
    print("Checked target entry, stdin, diagnostics and output protection", flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("emlf", type=Path, help="compiler with direct source and xMLF object commands")
    parser.add_argument("--seed", required=True, type=Path, help="trusted compiler for the old reference paths")
    parser.add_argument("--bridge", type=Path, help="optional external LLVM-to-object bridge for S0 driver builds; defaults to clang -O2")
    parser.add_argument("--output", required=True, type=Path, help="a new directory")
    parser.add_argument("--gmp", type=Path, default=Path("/opt/homebrew/opt/gmp/lib/libgmp.a"))
    parser.add_argument("--family", action="append", default=[], help="e.g. backends/io-runtime")
    args = parser.parse_args()
    d = args.output.resolve()
    d.mkdir(parents=True)
    seed, compiler = args.seed.resolve(), args.emlf.resolve()
    bridge = args.bridge.resolve() if args.bridge is not None else None
    hashes = {str(x): digest(x) for x in (seed, compiler, *((bridge,) if bridge is not None else ()))}
    gmp = args.gmp.resolve()
    cli_checks(compiler, d / "cli")
    prepare_controls(d, seed, bridge, gmp)
    run_modules(compiler, seed, d / "runtime.o", gmp, SEARCH, d / "modules")
    matrix, count = run_controls(d, seed, gmp, args.family)
    subprocess.run([sys.executable, "-B", HERE / "replay.py", compiler, matrix, d / "trace.o",
                    "--gmp", gmp, "--rows", str(count), "--output", d / "direct"], check=True)
    checked(all(digest(Path(path)) == value for path, value in hashes.items()), "a producer changed")
    (d / "completed.json").write_text(json.dumps(dict(tools=hashes, matrix_rows=count, families=args.family),
                                                 indent=2) + "\n")


if __name__ == "__main__":
    main()
