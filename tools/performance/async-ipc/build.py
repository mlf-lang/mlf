"""Build native Linux drivers from a matching checkout and emlf producer."""

import argparse
import hashlib
import json
from pathlib import Path
import shlex
import subprocess

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def build(emlf, out):
    out.mkdir(parents=True)
    commands = []

    def run(*args, output=None):
        argv = list(map(str, args))
        command = shlex.join(argv) + (f" > {shlex.quote(str(output))}" if output else "")
        print(command, flush=True)
        commands.append(command)
        if output:
            with output.open("wb") as stream:
                subprocess.run(argv, cwd=ROOT, check=True, stdout=stream)
        else:
            subprocess.run(argv, cwd=ROOT, check=True)

    def info(*args):
        return subprocess.check_output(args, cwd=ROOT, text=True).strip()

    target = info("clang", "-dumpmachine")
    cflags = shlex.split(info("pkg-config", "--cflags", "gmp"))
    libs = shlex.split(info("pkg-config", "--libs", "gmp")) + ["-lm", "-lpthread", "-ldl"]
    cc = ["clang", "-O2", "-Wall", "-Wextra", "-Werror", "-std=c11"]
    run(*cc, HERE / "child.c", "-o", out / "child")
    runtime = out / "runtime.o"
    run(*cc, *cflags, "-c", "runtime/mlf_runtime.c", "-o", runtime)

    (out / "Empty.hs").write_text("module Main where\nmain :: IO ()\nmain = pure ()\n")
    (out / "Empty.emlf").write_text("module Main where\nmain = ioReturn ()\n")
    for name, source in (("empty", out / "Empty"), ("process", HERE / "Process")):
        ghc_dir = out / ("objects-" + name)
        run("ghc", "-O2", "-threaded", "-rtsopts", "-package", "process", "-outputdir",
            ghc_dir, source.with_suffix(".hs") if name == "empty" else HERE / "Ghc.hs",
            "-o", out / ("ghc-" + name))
        xmlf = out / (name + ".xmlf")
        run(emlf, "-i", "libraries/mlf-foundation", "-i", "libraries/mlf-async",
            source.with_suffix(".emlf"), output=xmlf)
        run(emlf, "--check", xmlf)
        obj = out / (name + ".o")
        ir = out / (name + ".ll")
        run(emlf, "--xmlf-to-object-io", "--object", obj, "--target", target, xmlf)
        run("clang", "-O2", obj, runtime, *libs, "-o", out / ("mlf-ncg-" + name))
        run(emlf, "--xmlf-to-llvm-io", xmlf, output=ir)
        run("clang", "-O2", "-Wno-override-module", ir, runtime, *libs,
            "-o", out / ("llvm-" + name))

    files = sorted(p for p in out.iterdir() if p.is_file())
    sources = [HERE / n for n in ("Process.emlf", "Ghc.hs", "child.c", "build.py")]
    recipe = {
        "target": target, "clang": info("clang", "--version"),
        "ghc": info("ghc", "--numeric-version"), "process": info("ghc-pkg", "latest", "process"),
        "emlf": sha(emlf), "commands": commands,
        "sources": {p.name: sha(p) for p in sources},
        "files": {p.name: sha(p) for p in files},
    }
    (out / "build.json").write_text(json.dumps(recipe, indent=2) + "\n")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--emlf", type=Path, required=True)
    parser.add_argument("--out", type=Path, required=True, help="new directory")
    args = parser.parse_args()
    build(args.emlf.resolve(strict=True), args.out.resolve())
