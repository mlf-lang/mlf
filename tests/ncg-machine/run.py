#!/usr/bin/env python3
"""Compile LowIR fixtures with both hosts and run the Mach-O object against C."""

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


def verify_stack_probe(args, out, paths, target_args, clang, sys_name):
    """Compile VerifyStackProbe.hs natively via emlf --emit-object and run under a 2 MiB C stack."""
    probe_dir = out / "verify-stack-probe"
    probe_dir.mkdir()
    probe_src = HERE / "VerifyStackProbe.hs"
    probe_obj = probe_dir / "probe.o"
    emit_cmd = [args.emlf.resolve(), "--no-prelude"]
    for p in paths:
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
    extra_libs = (
        ["-lm"]
        if sys_name == "Linux"
        else (["-lm", "-lshell32", "-Wl,--stack,2097152"] if is_windows else [])
    )

    def link(obj, name):
        exe = probe_dir / (name + ".exe" if is_windows else name)
        subprocess.run(
            [clang, "-O2", "-Wno-override-module", obj, rt_obj, *libs, *extra_libs, "-o", exe],
            check=True,
            timeout=120,
        )
        return exe

    def link_and_run(obj, name):
        exe = link(obj, name)
        n = 35000
        cmd = [exe, str(n)]
        if not is_windows:
            cmd = ["/bin/sh", "-c", 'ulimit -s 2048 && exec "$1" "$2"', "verify-stack-probe", *cmd]
        res = subprocess.run(cmd, capture_output=True, text=True, check=True, timeout=60)
        if res.stdout != f"{n + 24}\n" or res.stderr:
            raise SystemExit(f"VerifyStackProbe {name}: stdout={res.stdout!r}, stderr={res.stderr!r}")

    link_and_run(probe_obj, "probe")

    # Check both depthAt loops (the original lazy wrappers and the rewritten
    # verifier). LLVM closures use @mlf.code.*, native callbacks use mlf.callback.*.
    llvm_cmd = [args.emlf.resolve(), "--no-prelude"]
    for p in paths:
        llvm_cmd.extend(["-i", p])
    llvm_cmd.extend(["--emit-llvm", probe_src])
    ll_res = subprocess.run(
        llvm_cmd,
        cwd=probe_dir,
        env=dict(os.environ, PATH=str(out / "no-tools")),
        capture_output=True,
        text=True,
        check=True,
        timeout=120,
    )
    llvm_path = probe_dir / "probe.ll"
    llvm_path.write_text(ll_res.stdout, encoding="utf-8")
    check_loop_ir(ll_res.stdout)
    link_and_run(llvm_path, "probe-llvm")
    verify_constructor_cases(args.emlf.resolve(), out, target_args, link)


def verify_constructor_cases(emlf, out, target_args, link):
    """Exercise case analysis on literal, shared and joined nullary constructors."""
    targets = ("x86_64-unknown-linux-gnu", "x86_64-pc-windows-gnu",
               "arm64-apple-macos", "aarch64-unknown-linux-gnu")
    native = target_args[0] if target_args else "arm64-apple-macos"

    def check(name, program, expected):
        case = out / name
        case.mkdir()
        src = case / "Main.emlf"
        src.write_text(program, encoding="utf-8")
        for target in targets:
            obj = case / f"{target}.o"
            subprocess.run(
                [emlf, "--emit-object", "--target", target, "--object", obj, src],
                cwd=case, env=dict(os.environ, PATH=str(out / "no-tools")),
                check=True, timeout=120,
            )
            if not obj.stat().st_size:
                raise SystemExit(f"empty object for {name} on {target}")
            print(f"PASS {name} {target} {obj.stat().st_size} bytes")
        exe = link(case / f"{native}.o", case.name)
        res = subprocess.run([exe], capture_output=True, text=True, check=True, timeout=60)
        if res.stdout != expected + "\n" or res.stderr:
            raise SystemExit(f"{name}: stdout={res.stdout!r}, stderr={res.stderr!r}")
        print(f"PASS {name} {native} stdout {expected} stderr empty")

    for text, expected in [("", "0"), ("A", "65")]:
        check(f"chars-{expected}", f"""\
main :: IO ()
main = case textToChars "{text}" of
  [] -> printInt 0
  c : _ -> printInt (charCode c)
""", expected)

    # Both cases share the list on just one path.
    check("shared-empty", """\
main :: IO ()
main = do
  n <- getArgCount
  let xs = textToChars ""
  if n > 99
    then printInt 9
    else case xs of
      [] -> case xs of
        [] -> printInt 0
        d : _ -> printInt (charCode d)
      c : _ -> printInt (charCode c)
""", "0")

    # The join has two possible tags, neither of which can be Full.
    check("joined-choice", """\
data Choice = EmptyA | EmptyB | Full Int

main :: IO ()
main = do
  n <- getArgCount
  let c = if n == 0 then EmptyA else EmptyB
  case c of
    EmptyA -> case c of
      EmptyA -> printInt 0
      EmptyB -> printInt 1
      Full x -> printInt x
    EmptyB -> printInt 1
    Full x -> printInt x
""", "0")


def packed_depth_target(sym, body):
    """Recognize only the direct depthAt adapter for verifyDepthState."""
    # depthAt keeps its public argument order. The one-time adapter packs
    # a3..a18 in PhysicalDepth, then forwards cc, audit, positions, state
    # and the original instruction stream. No other work is allowed here.
    lines = [line.strip() for line in body.splitlines() if line.strip()]
    expected = [
        r"entry:",
        r"call void @llvm\.sideeffect\(\)",
        r"%0 = call ptr @mlf\.construct\.wide\(i64 \d+, i64 16\)",
    ]
    for i in range(16):
        if i:
            expected.append(f"%{i} = getelementptr inbounds i8, ptr %0, i64 {8*i}")
        expected.append(rf"store ptr %a{i+3}, ptr %{i}, align 8(?:, !tbaa !\d+)?")
    call = re.fullmatch(
        r"%16 = call ptr (@mlf\.worker\.\d+)\(ptr %a0, ptr %a1, ptr %a2, ptr %0, ptr %a19\)",
        lines[-2] if len(lines) >= 2 else "",
    )
    if (not call or len(lines) != len(expected) + 2 or lines[-1] != "ret ptr %16"
            or not all(re.fullmatch(pattern, line) for pattern, line in zip(expected, lines))):
        raise SystemExit(f"VerifyStackProbe LLVM IR: invalid PhysicalDepth adapter {sym}")
    return call.group(1)


def check_loop_ir(ir):
    workers = {}
    callbacks = []
    for sym, params, body in re.findall(
        r"define private ptr (@mlf\.(?:worker|code)\.\d+)\(([^)]*)\)[^{]*\{(.*?)\n\}", ir, re.S
    ):
        if sym.startswith("@mlf.code."):
            callbacks.append((sym, body))
        else:
            workers[sym] = (params.count("ptr "), body)
    entries = [name for name, (arity, _) in workers.items() if arity == 20]
    if len(entries) < 2 or not callbacks:
        raise SystemExit(f"VerifyStackProbe LLVM IR: found {len(entries)} loop entries, {len(callbacks)} callbacks")
    packed = None
    for entry in entries:
        sym = entry
        _, body = workers[entry]
        if "@mlf.construct.wide(" in body:
            sym = packed_depth_target(entry, body)
            if packed or sym not in workers or workers[sym][0] != 5:
                raise SystemExit(f"VerifyStackProbe LLVM IR: invalid packed loop {entry} -> {sym}")
            packed = sym
            _, body = workers[sym]
            if entry + "(" in body or any(entry + "(" in code for _, code in callbacks):
                raise SystemExit(f"VerifyStackProbe LLVM IR: indirect or recursive adapter call {entry}")
        target = re.escape(sym) + r"\("
        musttail = len(re.findall(r"musttail call ptr " + target, body))
        nontail = len(re.findall(r"(?<!musttail )call ptr " + target, body))
        deferred = body.count("@mlf.force.deferred(")
        callers = [name for name, code in callbacks if re.search(target, code)]
        if musttail < (26 if sym == packed else 20) or nontail or deferred or callers:
            raise SystemExit(
                f"VerifyStackProbe LLVM IR regression for {sym}: musttail={musttail}, nontail={nontail}, "
                f"force_deferred={deferred}, cb_callers={callers!r}"
            )


def run(args, out):
    source = HERE / "Main.hs"
    paths = [HERE, ROOT / "libraries/mlf-foundation", ROOT / "libraries/mlf-llvm",
             ROOT / "libraries/mlf-llvm-core", ROOT / "libraries/mlf-language-core", ROOT / "libraries/mlf-xmlf"]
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
