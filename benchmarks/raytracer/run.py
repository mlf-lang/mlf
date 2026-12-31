#!/usr/bin/env python3
"""Build and cross-check the four ray tracers. See README.md for the protocol."""

import argparse
import hashlib
import json
import os
import platform
import re
import shlex
import shutil
import statistics
import subprocess
import sys
import tempfile
import time
from pathlib import Path

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
BACKENDS = ("c", "ghc", "mlf-ncg", "mlf-llvm")
# Width, height, rolling checksum, SHA-256 of the canonical P6 file.
CASES = {
    "smoke": (96, 54, 181975647, "14c9bdcda178f0ca3b661e69bd21a29609177f881150594a8fcace8e9161dd87"),
    "full": (1920, 1080, 611491833, "dbb4d76691ace04f935530b915ba84d8abaf8a0cf9abdc45d28e6f058263af18"),
}
PROBES = b"0 2 2 2 3 1 0 0 2\n"


def sha(data):
    return hashlib.sha256(data).hexdigest()


def validate_image(mode, image):
    w, h, expected, digest = CASES[mode]
    header = f"P6\n{w} {h}\n255\n".encode()
    if not image.startswith(header) or len(image) != len(header) + 3 * w * h:
        raise ValueError(f"bad {mode} P6 header or byte count")
    value = 0
    for i in range(len(header), len(image), 3):
        rgb = (image[i] * 256 + image[i + 1]) * 256 + image[i + 2]
        value = (value * 65599 + rgb) % 1000000007
    if value != expected or sha(image) != digest:
        raise ValueError(f"{mode} reference changed: check={value}, sha256={sha(image)}")


def host_target(triple):
    machine = platform.machine().lower()
    if sys.platform == "darwin" and machine in ("arm64", "aarch64"):
        pattern = r"(?:arm64|aarch64)-apple-(?:darwin|macosx?)(?:[0-9]+(?:\.[0-9]+)*)?"
    elif sys.platform == "linux" and machine in ("x86_64", "amd64"):
        pattern = r"(?:x86_64|amd64)-(?:(?:pc|unknown)-)?linux-(?:gnu|musl)"
    elif sys.platform == "linux" and machine in ("arm64", "aarch64"):
        pattern = r"(?:arm64|aarch64)-(?:unknown-)?linux-(?:gnu|musl)"
    else:
        raise SystemExit(f"unsupported host: {sys.platform} {machine}")
    if not triple:
        raise SystemExit("clang -dumpmachine returned an empty target triple")
    if not re.fullmatch(pattern, triple):
        raise SystemExit(f"unsupported clang target {triple!r} for {sys.platform} {machine}")
    return triple


def metadata(compiler, env):
    def read(*argv):
        return subprocess.check_output(argv, cwd=ROOT, env=env, text=True).strip()

    tools = {}
    for name in ("clang", "ghc", compiler, "pkg-config"):
        path = shutil.which(name)
        if not path:
            raise SystemExit(f"missing executable: {name}")
        tools[name] = {"path": path, "version": read(path, "--version")}
    target = host_target(read("clang", "-dumpmachine"))
    if sys.platform == "darwin":
        cpu = read("sysctl", "-n", "machdep.cpu.brand_string")
    else:
        info = Path("/proc/cpuinfo").read_text()
        cpu = next((s.split(":", 1)[1].strip() for s in info.splitlines()
                    if s.startswith("model name")), platform.machine())
    return {
        "revision": read("git", "rev-parse", "HEAD"),
        "status": read("git", "status", "--porcelain", "-uall"),
        "platform": platform.platform(), "cpu": cpu, "cores": os.cpu_count(),
        "tools": tools, "target": target, "python": sys.version, "cwd": str(ROOT),
        "inputs": {f: sha((HERE / f).read_bytes()) for f in
                   ("c/main.c", "haskell/main.hs", "mlf/main.emlf", "mlf/stats.c", "run.py")},
        "compiler_sha256": sha(Path(tools[compiler]["path"]).read_bytes()),
        "commands": [],
    }


def build(out, compiler, target, run):
    c = HERE / "c/main.c"
    hs = HERE / "haskell/main.hs"
    mlf = HERE / "mlf/main.emlf"
    run(["clang", "-O3", "-std=c11", "-ffp-contract=off", c, "-lm", "-o", out / "c"])
    run(["ghc", "-O2", "-fforce-recomp", "-rtsopts", "-outputdir", out, hs, "-o", out / "ghc"])
    flags = shlex.split(run(["pkg-config", "--cflags", "gmp"])[0].decode())
    libs = shlex.split(run(["pkg-config", "--libs", "gmp"])[0].decode())
    runtime = ROOT / "runtime"
    for src, obj in [(runtime / "mlf_runtime.c", "runtime.o"), (HERE / "mlf/stats.c", "stats.o")]:
        run(["clang", "-O2", "-std=c11", "-fno-omit-frame-pointer", "-I", runtime,
             *flags, "-c", src, "-o", out / obj])
    run([compiler, "--emit-object", "--object", out / "mlf-ncg.o", "--target", target, mlf])
    ll = out / "program.ll"
    ll.write_bytes(run([compiler, "--emit-llvm", mlf])[0])
    run(["clang", "-O2", "-ffp-contract=off", "-Wno-override-module", "-c", ll,
         "-o", out / "mlf-llvm.o"])
    for name in ("mlf-ncg", "mlf-llvm"):
        link = ["clang", out / (name + ".o"), out / "runtime.o", *libs, "-lm", "-lpthread", "-ldl"]
        run([*link, "-o", out / name])
        run([*link, out / "stats.o", "-o", out / (name + "-stats")])


def parse_stats(name, stderr, pixels):
    if name == "c":
        if sys.platform == "darwin":
            rss = int(re.search(r"(\d+)\s+maximum resident set size", stderr)[1])
        else:
            rss = int(re.search(r"Maximum resident set size \(kbytes\):\s*(\d+)", stderr)[1]) * 1024
        return {"peak_rss_bytes": rss}
    if name == "ghc":
        heap = int(re.search(r"([\d,]+) bytes allocated in the heap", stderr)[1].replace(",", ""))
        gc = re.search(r"GC\s+time\s+([\d.]+)s\s+\(\s*([\d.]+)s elapsed", stderr)
        return {"heap_bytes": heap, "heap_B_per_pixel": heap / pixels,
                "gc_cpu_s": float(gc[1]), "gc_elapsed_s": float(gc[2])}
    fields = dict(re.findall(r"(\w+)=([\d.]+)", stderr))
    young, old = int(fields["nursery_alloc_bytes"]), int(fields["RAY_OLD_BYTES"])
    return {"nursery_bytes": young, "old_bytes": old, "promoted_bytes": int(fields["promoted_bytes"]),
            "nursery_B_per_pixel": young / pixels, "old_B_per_pixel": old / pixels,
            "gross_B_per_pixel": (young + old) / pixels,
            "minor_gc_ms": float(fields["minor_gc_ms"]), "major_gc_ms": float(fields["major_gc_ms"])}


def benchmark(args, out):
    mode = args.mode
    w, h, expected, _ = CASES[mode]
    env = {k: v for k, v in os.environ.items() if not k.startswith(("MLF_", "GC_", "GHCRTS"))}
    env["LC_ALL"] = "C"
    report = metadata(args.compiler, env)
    report.update(mode=mode, width=w, height=h, checksum=expected, out=str(out))

    def run(argv, *, phase="build", extra=None, want=None):
        argv = list(map(str, argv))
        child_env = {**env, **(extra or {})}
        start = time.perf_counter_ns()
        proc = subprocess.run(argv, cwd=ROOT, env=child_env, capture_output=True, timeout=300)
        ns = time.perf_counter_ns() - start
        data = proc.stdout
        stderr = proc.stderr.decode(errors="replace")
        if proc.returncode or (want is not None and data != want):
            raise SystemExit(f"{argv} exited {proc.returncode}: {data[:100]!r}\n{stderr}")
        row = {"phase": phase, "argv": argv, "env": extra or {}, "stderr": stderr,
               "stdout_sha256": sha(data), "bytes": len(data), "exit": proc.returncode}
        if len(data) < 4096:
            row["stdout"] = data.decode()
        if phase == "timed":
            row["ns"] = ns
        report["commands"].append(row)
        return data, stderr, ns

    build(out, args.compiler, report["target"], run)
    report["binaries"] = {b: sha((out / b).read_bytes()) for b in BACKENDS}
    for b in BACKENDS:
        run([out / b, "smoke", "probe"], phase="probe", want=PROBES)

    def compare(size):
        reference = None
        for b in BACKENDS:
            image, _, _ = run([out / b, size, "ppm"], phase="image")
            if reference is None:
                validate_image(size, image)
                reference = image
            elif image != reference:
                i = next((i for i, (a, c) in enumerate(zip(image, reference)) if a != c),
                         min(len(image), len(reference)))
                raise ValueError(f"{b} {size} differs from C at P6 byte {i}")
        return image

    smoke = compare("smoke")
    check = f"{expected}\n".encode()
    if args.ppm:
        image = smoke if mode == "smoke" else compare(mode)
        for b in BACKENDS:
            run([out / b, mode, "check"], phase="validation", want=check)
        with args.ppm.open("xb") as dest:
            dest.write(image)
        report["ppm"] = {"path": str(args.ppm), "sha256": sha(image)}
        return report

    samples = {b: [] for b in BACKENDS}
    for b in BACKENDS:
        run([out / b, mode, "check"], phase="warmup", want=check)
    for i in range(args.repeats):
        for b in BACKENDS if i % 2 == 0 else reversed(BACKENDS):
            _, _, ns = run([out / b, mode, "check"], phase="timed", want=check)
            samples[b].append(ns)

    report["results"] = {}
    for b, times in samples.items():
        command = [out / b, mode, "check"]
        extra = {}
        if b == "c":
            command = ["/usr/bin/time", "-l" if sys.platform == "darwin" else "-v", *command]
        elif b == "ghc":
            command += ["+RTS", "-s", "-RTS"]
        else:
            command[0] = out / (b + "-stats")
            extra = {"MLF_GC_STATS": "1"}
        _, stderr, _ = run(command, phase="stats", extra=extra, want=check)
        median = statistics.median(times)
        report["results"][b] = {
            "samples_ns": times, "median_ns": median, "min_ns": min(times), "max_ns": max(times),
            "pixels_per_s": w * h * 1e9 / median, **parse_stats(b, stderr, w * h),
        }
    return report


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--mode", choices=CASES, default="smoke")
    parser.add_argument("--repeats", type=int, default=4)
    parser.add_argument("--compiler", type=Path, default=ROOT / ".mlf-build/shared-ghc/bin/emlf")
    parser.add_argument("--out", type=Path, help="new directory to retain binaries, IR and report")
    parser.add_argument("--ppm", type=Path, help="verify and export a new P6 file, skip timing")
    args = parser.parse_args()
    if args.repeats < 2:
        parser.error("--repeats must be at least 2")
    args.compiler = str(args.compiler.resolve())
    with tempfile.TemporaryDirectory(prefix="ray-") as tmp:
        out = args.out.resolve() if args.out else Path(tmp)
        if args.out:
            out.mkdir(parents=True)
            if (args.ppm and args.ppm.name.lower() == "report.json"
                    and args.ppm.parent.samefile(out)):
                parser.error("--ppm conflicts with the report.json reserved by --out")
        report = benchmark(args, out)
        text = json.dumps(report, indent=2) + "\n"
        if args.out:
            with (out / "report.json").open("x") as dest:
                dest.write(text)
        print(text, end="")


if __name__ == "__main__":
    main()
