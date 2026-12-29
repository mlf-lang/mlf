#!/usr/bin/env python3
"""Generate Mach-O or ELF64 helpers with both hosts, then link and stress the real runtime."""

import argparse
import hashlib
import os
from pathlib import Path
import platform
import re
import shlex
import shutil
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]


def generate(directory, cmd, name):
    cwd = directory / name
    cwd.mkdir()
    subprocess.run(cmd, cwd=cwd, env=dict(os.environ, PATH=str(cwd / "no-tools")), check=True)
    obj = cwd / "runtime.o"
    outputs = {p for p in cwd.rglob("*") if p.suffix in {".s", ".o", ".ll", ".bc"}}
    if outputs != {obj}:
        raise ValueError(f"unexpected generator output {outputs}")
    return obj


def exercise(directory, obj):
    runtime = ROOT / "runtime"
    library = directory / "mlf_runtime.o"
    cflags = shlex.split(subprocess.check_output(["pkg-config", "--cflags", "gmp"], text=True))
    libs = shlex.split(subprocess.check_output(["pkg-config", "--libs", "gmp"], text=True))
    clang = shutil.which("clang") or "/usr/bin/clang"
    cc = [clang, "-O2", "-I", runtime]
    subprocess.run([*cc, *cflags, "-c", runtime / "mlf_runtime.c", "-o", library], check=True)
    is_windows = platform.system() == "Windows"
    exe = directory / ("test.exe" if is_windows else "test")
    extra_libs = ["-lm"] if platform.system() == "Linux" else (["-lm", "-lshell32", "-Wl,--stack,2097152"] if is_windows else [])
    subprocess.run([*cc, "-Wall", "-Wextra", "-Werror", HERE / "caller.c", library, obj,
                    *libs, *extra_libs, "-o", exe], check=True)
    for enabled in (0, 1):
        env = dict(os.environ, MLF_GC_VERIFY="2", MLF_NURSERY_MB="1", MLF_NURSERY=str(enabled),
                   MLF_NURSERY_DISABLE=str(1 - enabled))
        if is_windows:
            subprocess.run([exe, "spine"], env=env, check=True, timeout=60)
        else:
            subprocess.run(["/bin/sh", "-c", 'ulimit -s 2048 && exec "$1" spine', "spine", exe],
                           env=env, check=True, timeout=60)
    for case in ("st-null-first", "st-null-second", "st-null-third", "st-index",
                 "force-null", "force-hole", "force-busy",
                 "cyclic-update", "partial", "uninitialized", "wrong-type", "bounds", "null-first", "null-second",
                 "null-tail", "int-type", "quot-zero", "rem-zero", "quot-overflow", "negative-shift",
                 "shared-div-zero", "shared-shift-negative",
                 "null-thunk-code", "null-closure-code",
                 "shared-partial", "shared-uninitialized", "shared-index",
                 "branch-type", "text-negative", "text-upper", "text-big", "text-index-type", "text-type",
                 "text-empty", "text-invalid", "bad-utf8", "bad-unicode",
                 "construct1-neg", "construct1-high", "construct2-neg", "construct2-high",
                 "construct3-neg", "construct3-high", "construct7-neg", "construct7-high",
                 "inline-thunk-null", "inline-closure-null",
                 "multi-null-code", "multi-null-desc",
                 "multi-bad-arity0", "multi-bad-arity1", "multi-bad-arity5", "multi-null-enter",
                 "spec-multi-bad-arity1", "spec-multi-null-enter",
                 "apply1-nonfn", "apply2-nonfn", "apply2-corrupt-env-lo", "apply2-diff-addr-bad-lo",
                 "eqstr-same-nonstring", "cmpstr-same-nonstring",
                 "eqstr-same-boxed-nonstring", "cmpstr-same-boxed-nonstring",
                 "eqstr-left-err", "cmpstr-left-err",
                 "unary-char-neg", "unary-char-high", "unary-char-type", "unary-clz-type",
                 "shared-unary-char-neg", "shared-unary-char-high", "shared-unary-clz-type",
                 "shift-false-rhs", "shared-shift-false-rhs",
                 "spec-str-neg", "spec-str-oob", "spec-str-utf8-oob",
                 "spec-str-imm-oob", "spec-str-bad-ix", "spec-str-bad-str",
                 "small-rem-zero", "small-char-neg", "small-str-neg", "small-str-oob",
                 "small-eq-same-bool", "masked-left-error", "masked-right-error",
                 "unbox-raw-false", "unbox-raw-true", "unbox-raw-ctor", "unbox-raw-null",
                 "unbox-raw-string", "unbox-raw-thunk-bool",
                 "unbox-spec-false", "unbox-spec-true", "unbox-spec-ctor", "unbox-spec-null"):
        case_env = (
            dict(os.environ, MLF_NURSERY="1", MLF_NURSERY_DISABLE="0", MLF_NURSERY_MB="1", MLF_NURSERY_BLOCK_KB="4")
            if case in ("spec-multi-bad-arity1", "spec-multi-null-enter")
            else os.environ
        )
        oracle, direct = [
            subprocess.run([exe, case, path], env=case_env, capture_output=True, timeout=30)
            for path in ("oracle", "direct")
        ]
        if oracle.returncode <= 0 or not oracle.stderr or (
            oracle.returncode, oracle.stdout, oracle.stderr
        ) != (direct.returncode, direct.stdout, direct.stderr):
            raise ValueError(f"wrong failure for {case}: {oracle} / {direct}")
    # Abort-class env verification cases (mlf_runtime_core.c:426-436): require
    # MLF_GC_VERIFY=1, match abnormal termination mode, and normalize only the
    # dynamic hex address after "MlfEnv " in stderr.
    verify_env = dict(os.environ, MLF_GC_VERIFY="1")
    for abort_case in ("apply2-corrupt-env-hi", "apply2-wrong-magic-word"):
        oracle, direct = [
            subprocess.run([exe, abort_case, path], env=verify_env, capture_output=True, timeout=30)
            for path in ("oracle", "direct")
        ]
        norm_o = re.sub(rb"MlfEnv (?:0x)?[0-9a-fA-F]+", b"MlfEnv <ADDR>", oracle.stderr)
        norm_d = re.sub(rb"MlfEnv (?:0x)?[0-9a-fA-F]+", b"MlfEnv <ADDR>", direct.stderr)
        if (oracle.returncode == 0 or oracle.returncode != direct.returncode
                or b"MLF_GC_VERIFY FAIL: non-standalone MlfEnv <ADDR>" not in norm_o
                or oracle.stdout != direct.stdout or norm_o != norm_d):
            raise ValueError(f"wrong abort failure for {abort_case}: {oracle} / {direct}")
    for level, block in ((1, 0), (1, 2), (2, 0), (2, 1), (2, 2), (2, 4)):
        enabled = block > 0
        env = dict(os.environ, MLF_GC_VERIFY=str(level), MLF_GC_STATS="1", MLF_NURSERY_MB="1",
                   MLF_NURSERY=str(int(enabled)), MLF_NURSERY_DISABLE=str(int(not enabled)),
                   MLF_NURSERY_BLOCK_KB=str(block or 2))
        result = subprocess.run([exe], env=env, stderr=subprocess.PIPE, text=True, timeout=60)
        if result.returncode != 0:
            raise RuntimeError(result.stderr)
        n = int(re.search(r"\bminor_gcs=(\d+)", result.stderr).group(1))
        m = int(re.search(r"\bmajor_gcs=(\d+)", result.stderr).group(1))
        remset = int(re.search(r"\bremset_peak=(\d+)", result.stderr).group(1))
        if (n > 0) != enabled or (remset > 0) != enabled or m < 11:
            raise RuntimeError(f"collection paths were not exercised\n{result.stderr}")
        print(f"verify={level} block_kb={block} minor={n} major={m}")


def run(args, directory):
    paths = [p.resolve() for p in args.include]
    paths += [ROOT / "libraries" / name for name in ("mlf-foundation", "mlf-language-core", "mlf-llvm", "mlf-llvm-core", "mlf-xmlf")]
    build = directory / "build"
    build.mkdir()
    sys_name = platform.system()
    host = build / ("emit.exe" if sys_name == "Windows" else "emit")
    source = HERE / "Emit.hs"
    # Precompile C support objects into this private build dir so parallel GHC
    # runs never race on shared source-tree host.o(.tmp) / supervisor.o(.tmp).
    host_obj = build / "host.o"
    supervisor_obj = build / "mlf_process_supervisor.o"
    for c_src, c_obj in (
        (ROOT / "host/ghc/cbits/host.c", host_obj),
        (ROOT / "runtime/mlf_process_supervisor.c", supervisor_obj),
    ):
        subprocess.run(
            [args.ghc, "-c", "-I" + str(ROOT / "runtime"), str(c_src), "-o", str(c_obj)],
            cwd=build,
            check=True,
        )
    subprocess.run([
        args.ghc, "-j1", "-O0", "-v0", "-Wno-deprecations", "-Wno-star-is-type",
        "-Werror=incomplete-patterns", "-Werror=incomplete-uni-patterns",
        "-i" + str(ROOT / "host/ghc"), *["-i" + str(p) for p in paths],
        "-outputdir", build, "-I" + str(ROOT / "runtime"), source,
        host_obj, supervisor_obj,
        "-o", host,
    ], cwd=build, check=True)
    if sys_name == "Linux":
        arch = platform.machine().lower()
        target_args = ["x86_64-unknown-linux-gnu"] if arch in ("x86_64", "amd64") else ["aarch64-unknown-linux-gnu"]
    elif sys_name == "Windows":
        target_args = ["x86_64-pc-windows-gnu"]
    else:
        target_args = []
    ghc = generate(directory, [host, *target_args], "ghc")
    seed = [args.emlf.resolve(), "--no-prelude"]
    for path in paths:
        seed.extend(["-i", path])
    seed_cmd = [*seed, "--run", source]
    if target_args:
        seed_cmd.extend(["--", *target_args])
    mlf = generate(directory, seed_cmd, "seed")
    code = mlf.read_bytes()
    if code != ghc.read_bytes():
        raise ValueError("native runtime object differs between GHC and MLF")
    print(f"object bytes={len(code)} sha256={hashlib.sha256(code).hexdigest()}")
    exercise(directory, mlf)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("emlf", type=Path)
    parser.add_argument("--ghc", default="ghc")
    parser.add_argument("-i", "--include", type=Path, action="append", default=[])
    parser.add_argument("--output", type=Path)
    args = parser.parse_args()
    if args.output:
        args.output.mkdir(parents=True)
        run(args, args.output.resolve())
    else:
        with tempfile.TemporaryDirectory(prefix="ncg-runtime-") as tmp:
            run(args, Path(tmp))


if __name__ == "__main__":
    main()
