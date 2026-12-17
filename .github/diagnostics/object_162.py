#!/usr/bin/env python3
"""One tiny #162 diagnostic; it neither restores nor publishes compiler objects."""

import hashlib
import json
import os
from pathlib import Path
import re
import resource
import signal
import subprocess
import time

ROOT = Path(os.environ["RUNNER_TEMP"]).resolve()
SRC = ROOT / "object-162" / "src"
WORK = SRC.parent / "active"
OUT = ROOT / "object-162-report.json"
GHC = (ROOT / "ghc/bin/ghc").resolve(strict=True)
ENV = dict(HOME=str(WORK / "home"), TMPDIR=str(WORK / "tmp"), PATH="/usr/bin:/bin",
           LANG="C.UTF-8", LC_ALL="C.UTF-8", TZ="UTC", GHC_ENVIRONMENT="-")
BUDGET = int(os.environ["SCREEN_BEGAN"]) + 307
NAMES = ["Seed", "Alpha", "Beta", "Gamma", "Delta", "Main"]
GRID = [("serial", 1, False), ("serial_det", 1, True), ("parallel", 4, False), ("parallel_det", 4, True)]
ORDER = GRID + GRID[::-1]
FLAGS = ["-O2", "-XHaskell2010", "-fpedantic-bottoms", "-fno-state-hack",
         "-Werror=incomplete-patterns", "-Werror=incomplete-uni-patterns",
         "-package-env", "-", "-clear-package-db", "-global-package-db",
         "-no-user-package-db", "-hide-all-packages", "-package", "base"]
DATA = {"schema": 1, "scope": "one runner, one six-module fixture; no project reuse or gate claim",
        "run": os.environ["GITHUB_RUN_ID"], "attempt": os.environ["GITHUB_RUN_ATTEMPT"],
        "diagnostic_commit": os.environ["GITHUB_SHA"], "base": os.environ["PINNED_BASE"],
        "image": os.environ.get("ImageVersion"), "arch": os.uname().machine,
        "affinity": sorted(os.sched_getaffinity(0)), "flags": FLAGS, "order": ORDER,
        "env": ENV, "paths": {"ghc": str(GHC), "source": str(SRC), "cwd": str(WORK)},
        "complete": False, "runs": []}


def require(condition, message):
    if not condition:
        raise ValueError(message)


def sha(data):
    return hashlib.sha256(data).hexdigest()


def pin(path):
    require(path.is_file() and not path.is_symlink(), "non-regular item")
    with path.open("rb") as stream:
        digest = hashlib.file_digest(stream, "sha256").hexdigest()
    return [path.stat().st_size, digest]


def store():
    name = OUT.with_suffix(".pending")
    name.write_text(json.dumps(DATA, indent=2, sort_keys=True, allow_nan=False) + "\n")
    name.replace(OUT)


def make_sources():
    seed = """module Seed (mix) where

{-# NOINLINE mix #-}
mix :: Int -> Int -> Int
mix key input =
  let f n = if even n then n * 3 + key else 7 - n * key
  in sum (map f [input - 3 .. input + 4])
"""
    sources = {"Seed": seed}
    for key, name in enumerate(NAMES[1:-1], 2):
        sources[name] = f"""module {name} (apply) where
import Seed (mix)

{{-# NOINLINE apply #-}}
apply :: Int -> Int
apply x = sum (map (mix {key}) [x, x + {key}, {key} - x])
"""
    sources["Main"] = """module Main (main) where
import qualified Alpha
import qualified Beta
import qualified Gamma
import qualified Delta

main :: IO ()
main = mapM_ emit [-8, -1, 0, 3, 11] where
  emit x = print (Alpha.apply x + Beta.apply x + Gamma.apply x + Delta.apply x)
"""
    return sources


def expected():
    def score(x):
        return sum(n * 3 + k if n % 2 == 0 else 7 - k * n
                   for k in [2, 3, 4, 5] for y in [x, x + k, k - x]
                   for n in range(y - 3, y + 5))
    return "".join(str(score(x)) + "\n" for x in [-8, -1, 0, 3, 11]).encode()


def command(args, label=None):
    args = list(map(str, args))
    remaining = BUDGET - time.time()
    require(remaining > 1, "screen budget")
    usage = resource.getrusage(resource.RUSAGE_CHILDREN)
    start = time.monotonic_ns()
    runner = subprocess.Popen(args, cwd=WORK, env=ENV, stdin=subprocess.DEVNULL,
                              stdout=subprocess.PIPE, stderr=subprocess.PIPE, start_new_session=True)
    try:
        stdout, stderr = runner.communicate(timeout=min(remaining, 24))
    except BaseException:
        try:
            os.killpg(runner.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass
        runner.communicate(timeout=3)
        raise
    end = time.monotonic_ns()
    after = resource.getrusage(resource.RUSAGE_CHILDREN)
    if label:
        DATA["runs"][-1]["commands"][label] = {
            "argv": args, "wall_ns": end-start, "status": runner.returncode,
            "user_cpu_s": after.ru_utime - usage.ru_utime,
            "system_cpu_s": after.ru_stime - usage.ru_stime,
            "stdout": sha(stdout), "stderr": sha(stderr)}
    require(runner.returncode == 0, "non-zero " + (label or "tool query"))
    return stdout, stderr


def identity():
    prefix = ROOT / "ghc"
    require(GHC.is_relative_to(prefix), "external GHC")
    require(command([GHC, "--numeric-version"])[0].strip() == b"9.14.1", "GHC version")
    require(b"-fobject-determinism" in command([GHC, "--show-options"])[0].splitlines(), "object flag")
    host = command([GHC, "--print-target-platform"])[0].decode().strip()
    require(host.startswith("x86_64-") and "-linux" in host, "target")
    libdir = Path(command([GHC, "--print-libdir"])[0].decode().strip()).resolve(strict=True)
    require(libdir.is_relative_to(prefix), "external GHC library path")
    checks = {}
    for item in [GHC, prefix / "bin/ghc-pkg", libdir.parent / "bin/ghc-9.14.1", libdir / "settings",
                 Path("/usr/bin/gcc"), Path("/usr/bin/as"), Path("/usr/bin/ld")]:
        checks[str(item)] = pin(item.resolve(strict=True))
    issued = Path.cwd() / ".mlf-build/ghc-cache-restore-prefix.json"
    publisher = json.loads(issued.read_text())
    require(publisher["job"] == "ghc-o2" and re.fullmatch("[a-f0-9]{40}", publisher["sha"])
            and re.fullmatch("[a-f0-9]{64}", publisher["digest"]), "prefix binding")
    return dict(version="9.14.1", target=host, tools=checks,
                ghc_info=sha(command([GHC, "--info"])[0]),
                packages=sha(command([prefix / "bin/ghc-pkg", "dump", "--global", "--no-user-package-db"])[0]),
                restore=pin(issued), issuer={k: publisher[k] for k in ("sha","job_id","run_id","attempt","authority","digest")})


def abi(path):
    output, _ = command([GHC, "--show-iface", path])
    rows = re.findall(rb"(?m)^[ \t]*ABI hash:[ \t]*([0-9a-fA-F]{32})[ \t]*$", output)
    require(len(rows) == 1, "ABI hash record")
    return rows[0].decode()


def differences(a, b):
    result = {}
    for category in ["hi", "object", "abi"]:
        result[category] = [key for key in NAMES if a[category][key] != b[category][key]]
    for category in ["executable", "stdout"]:
        result[category] = a[category] != b[category]
    return result


def run():
    require(DATA["attempt"] == "1" and len(DATA["affinity"]) >= 4 and DATA["arch"] == "x86_64", "runner")
    SRC.mkdir(parents=True)
    for name, text in make_sources().items():
        (SRC / (name + ".hs")).write_text(text)
    files = sorted(SRC.iterdir())
    DATA["sources"] = {p.name: pin(p) for p in files}
    DATA["oracle"] = expected().decode()
    DATA["recipe"] = pin(Path(__file__).resolve())
    store()
    for number, (label, jobs, deterministic) in enumerate(ORDER):
        row = {"name": label, "position": number, "commands": {}, "complete": False}
        DATA["runs"].append(row)
        WORK.mkdir()
        for directory in ("tmp", "home", "build"):
            (WORK / directory).mkdir()
        dest = WORK / "build"
        require(not list(dest.iterdir()), "nonempty output")
        require(DATA["sources"] == {p.name: pin(p) for p in sorted(SRC.iterdir())}, "source changed")
        toolchain = identity()
        require(DATA.setdefault("toolchain", toolchain) == toolchain, "changed toolchain")
        flags = ["-fobject-determinism"] if deterministic else []
        require(sorted(os.sched_getaffinity(0)) == DATA["affinity"], "CPU affinity")
        command([GHC, "--make", f"-j{jobs}", "-fforce-recomp", "-no-link", *FLAGS, *flags,
                 "-i", "-i" + str(SRC), "-odir", dest, "-hidir", dest, SRC / "Main.hs"], "compile")
        objects = [dest / (n + ".o") for n in NAMES]
        interfaces = [dest / (n + ".hi") for n in NAMES]
        require(set(dest.iterdir()) == set(objects + interfaces), "unexpected compiled set")
        row["object"] = {p.stem: pin(p) for p in objects}
        row["hi"] = {p.stem: pin(p) for p in interfaces}
        command([GHC, "-O2", "-rtsopts=ignoreAll", *objects, "-o", WORK / "probe"], "link")
        row["executable"] = pin(WORK / "probe")
        result, errors = command([WORK / "probe"], "probe")
        require(not errors and result == expected(), "oracle")
        row["stdout"] = result.decode()
        row["abi"] = {p.stem: abi(p) for p in interfaces}
        require(row["object"] == {p.stem: pin(p) for p in objects}
                and row["hi"] == {p.stem: pin(p) for p in interfaces}, "post-link change")
        require(DATA["sources"] == {p.name: pin(p) for p in sorted(SRC.iterdir())}, "post-run source drift")
        require(sorted(os.sched_getaffinity(0)) == DATA["affinity"], "post-run affinity")
        require(toolchain == identity(), "post-run toolchain drift")
        # Move the complete leg out of the measured path; never carry individual products over.
        WORK.rename(SRC.parent / ("archive-%d" % number))
        row["complete"] = True
        store()
    rows = DATA["runs"]
    DATA["comparisons"] = {f"{i}:{j}": differences(rows[i], rows[j])
                           for i in range(len(rows)) for j in range(i + 1, len(rows))}
    DATA["complete"] = True
    store()
    print("All eight isolated legs and target oracles complete; byte comparisons are diagnostic.")
    for i, row in enumerate(rows):
        print(i, row["name"], row["commands"]["compile"]["wall_ns"], row["commands"]["link"]["wall_ns"])
    print("report-sha256:", pin(OUT)[1])


if __name__ == "__main__":
    try:
        run()
    except Exception as error:
        DATA["failure"] = type(error).__name__ + ": " + str(error)[:320]
        store()
        raise
