#!/usr/bin/env python3
"""Compile LowIR fixtures with both hosts and run the Mach-O object against C."""

import argparse
import hashlib
import os
from pathlib import Path
import platform
import shlex
import shutil
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]


def verify_stack_probe(args, out, paths, target_args, clang, sys_name):
    """Compile VerifyStackProbe.hs natively via emlf --emit-object and run under a 2 MiB C stack."""
    probe_dir = out / "verify-stack-probe"
    probe_dir.mkdir()
    probe_src = HERE / "VerifyStackProbe.hs"
    probe_obj = probe_dir / "probe.o"
    emit_cmd = [args.emlf.resolve(), "--no-prelude"]
    probe_paths = list(paths)
    lang_core = ROOT / "libraries/mlf-language-core"
    if lang_core not in probe_paths:
        probe_paths.append(lang_core)
    for p in probe_paths:
        emit_cmd.extend(["-i", p])
    emit_cmd.append("--emit-object")
    if target_args:
        emit_cmd.extend(["--target", target_args[0]])
    emit_cmd.extend(["--object", probe_obj, probe_src])
    subprocess.run(
        emit_cmd,
        cwd=probe_dir,
        env=dict(os.environ, PATH=str(out / "no-tools")),
        check=True,
        timeout=120,
    )
    runtime_dir = ROOT / "runtime"
    rt_obj = probe_dir / "mlf_runtime.o"
    cflags = shlex.split(subprocess.check_output(["pkg-config", "--cflags", "gmp"], text=True))
    libs = shlex.split(subprocess.check_output(["pkg-config", "--libs", "gmp"], text=True))
    subprocess.run(
        [clang, "-O2", "-I", runtime_dir, *cflags, "-c", runtime_dir / "mlf_runtime.c", "-o", rt_obj],
        check=True,
        timeout=120,
    )
    is_windows = sys_name == "Windows"
    probe_exe = probe_dir / ("probe.exe" if is_windows else "probe")
    extra_libs = (
        ["-lm"]
        if sys_name == "Linux"
        else (["-lm", "-lshell32", "-Wl,--stack,2097152"] if is_windows else [])
    )
    subprocess.run(
        [clang, "-O2", probe_obj, rt_obj, *libs, *extra_libs, "-o", probe_exe],
        check=True,
        timeout=120,
    )
    n = 35000
    if is_windows:
        res = subprocess.run([probe_exe, str(n)], capture_output=True, text=True, check=True, timeout=60)
    else:
        res = subprocess.run(
            ["/bin/sh", "-c", 'ulimit -s 2048 && exec "$1" "$2"', "verify-stack-probe", probe_exe, str(n)],
            capture_output=True,
            text=True,
            check=True,
            timeout=60,
        )
    expected = f"{n + 17}\n"
    if res.stdout != expected or res.stderr:
        raise SystemExit(f"VerifyStackProbe mismatch: stdout={res.stdout!r}, stderr={res.stderr!r}")


def run(args, out):
    source = HERE / "Main.hs"
    paths = [HERE, ROOT / "libraries/mlf-foundation", ROOT / "libraries/mlf-llvm"]
    paths.extend(p.resolve() for p in args.include)
    sys_name = platform.system()
    if sys_name == "Linux":
        arch = platform.machine().lower()
        target_args = ["x86_64-unknown-linux-gnu"] if arch in ("x86_64", "amd64") else ["aarch64-unknown-linux-gnu"]
    elif sys_name == "Windows":
        target_args = ["x86_64-pc-windows-gnu"]
    else:
        target_args = []
    build = out / "build"
    build.mkdir()
    host = build / ("generate.exe" if sys_name == "Windows" else "generate")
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
        args.ghc, "--make", "-j1", "-O0", "-v0", "-Werror=incomplete-patterns",
        "-Werror=incomplete-uni-patterns", "-i" + str(ROOT / "host/ghc"),
        *("-i" + str(p) for p in paths), "-outputdir", build,
        "-I" + str(ROOT / "runtime"), source, host_obj, supervisor_obj, "-o", host,
    ], cwd=build, check=True)
    guest = [args.emlf.resolve(), "--no-prelude"]
    for p in paths:
        guest.extend(["-i", p])
    guest.extend(["--run", source])
    if target_args:
        guest.extend(["--", *target_args])
    artifacts = []
    for name, command in [("ghc", [host, *target_args]), ("seed", guest)]:
        directory = out / name
        directory.mkdir()
        subprocess.run(command, env=dict(os.environ, PATH=str(out / "no-tools")),
                       cwd=directory, check=True)
        target = directory / "generated.o"
        # emlf also writes normal source-checking receipts in .mlf-build.
        generated = [p for p in directory.rglob("*") if p.suffix in {".o", ".s", ".ll", ".bc"}]
        if generated != [target]:
            raise SystemExit(f"unexpected output files in {directory}")
        artifacts.append(target.read_bytes())
    if artifacts[0] != artifacts[1]:
        raise SystemExit("GHC and seed MLF disagree on the machine code")
    exe = out / ("check.exe" if sys_name == "Windows" else "check")
    clang = shutil.which("clang") or "/usr/bin/clang"
    extra_libs = ["-lm"] if sys_name in ("Linux", "Windows") else []
    subprocess.run([clang, "-Wall", "-Wextra", "-Werror", "-O2",
                    HERE / "caller.c", HERE / "integer.c", out / "seed/generated.o", *extra_libs, "-o", exe], check=True)
    subprocess.run([exe], check=True)
    verify_stack_probe(args, out, paths, target_args, clang, sys_name)
    print(f"{len(artifacts[0])} bytes, SHA256 {hashlib.sha256(artifacts[0]).hexdigest()}")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("emlf", type=Path)
    parser.add_argument("--ghc", default="ghc")
    parser.add_argument("--include", action="append", type=Path, default=[])
    parser.add_argument("--output", type=Path)
    args = parser.parse_args()
    if args.output:
        args.output.mkdir(parents=True)
        run(args, args.output.resolve())
    else:
        with tempfile.TemporaryDirectory(prefix="ncg-machine-") as tmp:
            run(args, Path(tmp))
