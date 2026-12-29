#!/usr/bin/env python3
"""Emit four target bundles with GHC and emlf, then link a bundle on its host.

  python3 run.py --emit DIR --emlf /path/to/emlf
  python3 run.py --link DIR --target x86_64-unknown-linux-gnu --output OUT

Copy DIR/objects to the matching host for native checks. CC, CFLAGS, LDFLAGS,
LIBS and RUNNER may also select a cross toolchain and emulator.
"""
import argparse
import hashlib
import os
from pathlib import Path
import re
import shlex
import shutil
import struct
import subprocess

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
RUNTIME = ROOT / "runtime"
ABIS = {"x86_64-unknown-linux-gnu": 1, "x86_64-pc-windows-gnu": 2,
        "arm64-apple-macos": 3, "aarch64-unknown-linux-gnu": 4}
ROOTS = ["mlf.apply.2", "mlf.force.deferred"]
GLOBALS = {"mlf_nursery_fast", "mlf_nursery_base", "mlf_nursery_span",
           "mlf_ascii_string_indices", "mlf_static_empty_env"}
PARTS = ["provider", "leaf", "consumer", "glue", "mlf_helpers"]


def require(ok, problem):
    if not ok:
        raise AssertionError(problem)


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def stackmap(path, abi, linked=False):
    """Find the section by name and independently sum complete MSM1 units."""
    b = path.read_bytes()
    matches = []

    def read(fmt, pos):
        return struct.unpack_from("<" + fmt, b, pos)

    if abi in (1, 4):
        offset, = read("Q", 40)
        width, count, names = read("HHH", 58)
        strings, = read("Q", offset + names * width + 24)
        for i in range(count):
            name, _, flags, _, start, size = read("IIQQQQ", offset + i * width)
            if b.startswith(b"mlf_stackmap\0", strings + name):
                require(linked or flags & 0x200000, "missing SHF_GNU_RETAIN")
                matches.append(b[start:start + size])
    elif abi == 3:
        pos = 32
        for _ in range(read("I", 16)[0]):
            cmd, length = read("II", pos)
            if cmd == 25:  # LC_SEGMENT_64
                for i in range(read("I", pos + 64)[0]):
                    name, seg, _, size, start = read("16s16sQQI", pos + 72 + 80 * i)
                    if name.rstrip(b"\0") == b"__mlf_stackmap":
                        require(seg.rstrip(b"\0") == b"__DATA", "wrong Mach-O segment")
                        matches.append(b[start:start + size])
            pos += length
    else:
        pos = read("I", 60)[0] + 4 if linked else 0
        count, = read("H", pos + 2)
        sections = pos + 20 + read("H", pos + 16)[0]
        for i in range(count):
            name, virtual, _, raw, start = read("8sIIII", sections + 40 * i)
            if name.rstrip(b"\0") == (b".mlfsm" if linked else b".mlfsm$m"):
                matches.append(b[start:start + (virtual if linked else raw)])
    if not matches and not linked:
        return 0, 0
    require(len(matches) == 1, (path, "expected one stackmap section"))
    data = matches[0]
    if abi == 2 and linked:
        require(data[:8] == data[-8:] == bytes(8), "missing $a/$z sentinels")
        data = data[8:-8]
    pos = funcs = 0
    while pos < len(data):
        magic, v, target, n, sites, pool, size = struct.unpack_from("<IHHIIII", data, pos)
        require((magic, v, target) == (0x4D534D31, 1, abi), (path, pos))
        require(n and size == 32 + 24 * n + 8 * sites + ((pool + 7) & ~7), path)
        funcs += n
        pos += size
    require(pos == len(data), path)
    return funcs, len(matches[0])


def manifests(directory):
    results = {}
    for line in (directory / "manifest").read_text().splitlines():
        label, funcs, size, entry, *fields = line.split("|")
        calls, addresses, public, defined, imports = [s.split(",") if s else [] for s in fields]
        results[label] = (int(funcs), int(size), entry, calls, addresses, public, defined, imports)
    return results


def validate(directory, nm):
    rows = manifests(directory)
    for target, abi in ABIS.items():
        for part in PARTS + ["prepared", "factory", "mixed", "empty", "canonical", "edited"]:
            label = target + "." + part
            path = directory / (label + ".o")
            n, size, entry, calls, addrs, public, defined, imports = rows[label]
            require(stackmap(path, abi) == (n, size), label)
            raw = subprocess.check_output([nm, "-P", path], text=True)
            symbols = {s.removeprefix("_") if abi == 3 else s: kind
                       for s, kind, *_ in (line.split() for line in raw.splitlines() if line.strip())}
            for symbol in defined:
                require(symbols[symbol] == ("T" if symbol in public else "t"), (label, symbol))
            require(sorted(s for s, k in symbols.items() if k == "U" and s not in GLOBALS)
                    == imports, (label, imports))
            require(sorted(s for s, k in symbols.items() if k == "T") == public, label)
            if part in ("provider", "edited", "consumer"):
                key = ("b" if part == "consumer" else "a") * 64
                require(entry == "mlf_u_" + key + "_init" and entry in public, label)
                require(calls == ROOTS and addrs == ["mlf.curry.step0.2"], label)
                require(set(calls) <= set(imports) and set(addrs) <= set(defined), label)
            elif part == "mlf_helpers":
                require(public == ROOTS and {"mlf.force.enter", "mlf.apply.2.multi"} <= set(defined), label)
                require(digest(path) == digest(directory / (target + ".canonical.o")), label)
            elif part == "glue":
                require("mlf_large_frame" in public and ("___chkstk_ms" in imports) == (abi == 2), label)
                require(not calls and not addrs, label)
            elif part == "factory":
                require("provider_init" in imports and entry == "mlf_entry" and n > 0, label)
            elif part == "mixed":
                require(not calls and addrs == ["mlf.curry.step0.env", "mlf.force.deferred"], label)
                require(set(addrs) <= set(defined), label)
            elif part in ("leaf", "empty"):
                require(not (n or size or defined or imports), label)
            else:
                require(not calls and not addrs, label)
        require(digest(directory / (target + ".edited.o")) != digest(directory / (target + ".provider.o")), target)
        print("PASS", target, "objects, linkage, helper roots, guards and MSM1")


def generate(command, dest, env):
    dest.mkdir()
    lines = subprocess.check_output(command, cwd=dest, env=env, text=True).splitlines()
    failures = [line for line in lines if line.startswith("reject ")]
    require(len(failures) == len(ABIS) * 26, failures)
    (dest / "guards").write_text("\n".join(failures) + "\n")
    before = {p: (digest(p), p.stat().st_mtime_ns) for p in dest.glob("*.o")}
    args = ["edit"] if len(command) == 1 else ["--", "edit"]
    edit = subprocess.check_output(command + args, cwd=dest, env=env, text=True).splitlines()
    require(len(before) == 10 * len(ABIS) and len(edit) == len(ABIS), dest)
    for p, stamp in before.items():
        require(stamp == (digest(p), p.stat().st_mtime_ns), ("rewritten", p))
    entries = [line for line in lines if "|" in line and not line.startswith("reject ")]
    (dest / "manifest").write_text("\n".join(entries + edit) + "\n")


def emit(args):
    out = args.emit.resolve()
    out.mkdir(parents=True)
    build = out / "build"
    build.mkdir()
    generator = build / "fixture"
    libs = sorted((ROOT / "libraries").glob("mlf-*"))
    source = HERE / "Main.hs"
    objs = []
    for src in [ROOT / "host/ghc/cbits/host.c", RUNTIME / "mlf_process_supervisor.c"]:
        obj = build / (src.stem + ".o")
        subprocess.run([args.ghc, "-c", "-I" + str(RUNTIME), src, "-o", obj], cwd=build, check=True)
        objs.append(obj)
    subprocess.run([args.ghc, "--make", "-v0", "-j2", "-O0", "-Wno-deprecations", "-Wno-star-is-type",
                    "-Werror=incomplete-patterns", "-i" + str(ROOT / "host/ghc"),
                    *["-i" + str(p) for p in libs], "-outputdir", build, source, *objs,
                    "-o", generator], cwd=build, check=True)
    env = dict(os.environ, PATH=str(out / "no-tools"), MLF_SOURCE_CACHE_DIR=str(out / "queries"))
    seed = [args.emlf.resolve(), "--no-prelude", *[v for p in libs for v in ("-i", p)], "--run", source]
    generate([generator], out / "ghc", env)
    generate(seed, out / "objects", env)
    for p in (out / "ghc").iterdir():
        require(p.read_bytes() == (out / "objects" / p.name).read_bytes(), p)
    validate(out / "objects", args.nm)


def link(args):
    src = args.link.resolve() / "objects"
    target = args.target
    abi = ABIS[target]
    windows = abi == 2
    rows = manifests(src)
    build = args.output.resolve()
    build.mkdir(parents=True)
    cc = os.environ.get("CC", "clang")
    flags = ["-std=c11", "-O2", "-I" + str(RUNTIME), *shlex.split(os.getenv("CFLAGS", ""))]
    if not windows:
        flags.append("-fno-omit-frame-pointer")
    for c, obj in [(HERE / "main.c", "main.o"), (RUNTIME / "mlf_runtime.c", "runtime.o")]:
        subprocess.run([cc, *flags, "-c", c, "-o", obj], cwd=build, check=True)
    options = {1: ["-pie", "-Wl,--gc-sections"], 2: ["-fuse-ld=lld", "-Wl,--stack,2097152"],
               3: ["-Wl,-dead_strip"], 4: ["-Wl,--gc-sections"]}[abi]
    ldflags = shlex.split(os.getenv("LDFLAGS", ""))
    libs = shlex.split(os.getenv("LIBS", "-lgmp -lm"))
    if windows:
        libs.append("-lshell32")
    # Stretch the Windows list past CreateProcess's limit with private empty CGUs.
    extra = []
    if windows:
        sub = build / "empty units"
        sub.mkdir()
        for i in range(507):
            path = sub / ("empty CGU %03d " % i + "a" * 50 + ".o")
            shutil.copyfile(src / (target + ".leaf.o"), path)
            extra.append(path.relative_to(build))
    for red in ("provider", "edited"):
        names = [target + "." + part for part in [red, *PARTS[1:]]]
        inputs = [src / (name + ".o") for name in names]
        rsp = "".join(f'"{p.as_posix()}"\n' for p in inputs + extra)
        (build / "objects.rsp").write_bytes(rsp.encode("utf-8"))
        require(not windows or len(rsp) > 32767, "short Windows response file")
        exe = build / (red + ".exe")
        command = [cc, *ldflags, *options, "main.o", "runtime.o",
                   "-Wl,@objects.rsp" if windows else "@objects.rsp", *libs, "-o", exe]
        subprocess.run(command, cwd=build, check=True)
        n, size = stackmap(exe, abi, True)
        require(n == sum(rows[name][0] for name in names), names)
        require(size == sum(rows[name][1] for name in names) + (16 if windows else 0), size)
        env = dict(os.environ, MLF_GC_VERIFY="2", MLF_STACKMAP_STATS="1")
        run = subprocess.run([*shlex.split(os.getenv("RUNNER", "")), exe], cwd=build,
                             env=env, capture_output=True, text=True, timeout=60)
        print(red, n, size, len(rsp), run.stdout.strip(), run.stderr.strip(), flush=True)
        require(run.returncode == 0 and run.stdout == "29\n", run)
        stats = {key: int(k) for key, k in re.findall(r"(\w+)=(\d+)", run.stderr)}
        require(stats["active"] == 1 and stats["fallback_tails"] == 0 and stats["funcs"] == n, stats)
        require(stats["mlf_frames"] > 0 and stats["major_walks"] >= 2, stats)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    mode = parser.add_mutually_exclusive_group(required=True)
    mode.add_argument("--emit", type=Path)
    mode.add_argument("--link", type=Path)
    parser.add_argument("--target", choices=ABIS)
    parser.add_argument("--output", type=Path)
    parser.add_argument("--ghc", default="ghc")
    parser.add_argument("--emlf", type=Path)
    parser.add_argument("--nm", default="llvm-nm")
    args = parser.parse_args()
    if args.emit:
        if not args.emlf:
            parser.error("--emit requires --emlf")
        emit(args)
    else:
        if not args.target or not args.output:
            parser.error("--link requires --target and --output")
        link(args)
