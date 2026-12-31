"""Measure the four drivers on Linux, or check and summarize saved records."""

import argparse
from contextlib import contextmanager, ExitStack
import json
import os
from pathlib import Path
import platform
import signal
import subprocess as sp
import sys
from tempfile import TemporaryDirectory
from time import monotonic_ns

from build import HERE, sha
import report
import tree
from tree import require

ENV = {"LC_ALL": "C"}
RTS = {"ghc-N": ["+RTS", "-N", "-RTS"], "ghc-xn": ["+RTS", "-N", "-xn", "-RTS"]}


def command(binaries, variant, case):
    binary = "ghc" if variant in RTS else variant
    suffix = "empty" if case == "cold" else "process"
    return [str(binaries / f"{binary}-{suffix}"), *RTS.get(variant, [])]


def cold(cmd, memory, cwd):
    if memory:
        # The empty binary has no descendants. GNU time waits for this one
        # process. This separate run never contributes a wall measurement.
        cmd = ["/usr/bin/time", "-f", "%M", "-o", "rss", *cmd]
    signal.alarm(30)
    try:
        start = monotonic_ns()
        proc = sp.run(cmd, cwd=cwd, env=ENV, stdin=sp.DEVNULL, capture_output=True, check=True)
        elapsed = monotonic_ns() - start
    finally:
        signal.alarm(0)
    require(not proc.stdout and not proc.stderr, f"empty program output: {proc.stderr}")
    if not memory:
        return elapsed
    path = cwd / "rss"
    kib = int(path.read_bytes())
    path.unlink()
    return kib


def fifo(path, stack):
    if not path.exists():
        os.mkfifo(path)
    fd = os.open(path, os.O_RDWR)
    stack.callback(os.close, fd)
    return fd


def barrier(root, count, jobs, ready, gates, memory):
    seen = set()
    cohorts = []
    for _ in range(count // jobs):
        ids = []
        while len(ids) < jobs:
            ids.extend(os.read(ready, jobs - len(ids)))
        require(len(set(ids) - seen) == jobs and max(ids) < count, "unexpected arrival")
        seen.update(ids)
        if memory:
            cohorts.append(tree.sample(root, ids))
        if len(gates) == 1:
            require(os.write(gates[0], b"g" * jobs) == jobs, "short release")
        else:
            for i in ids:
                require(os.write(gates[i], b"g") == 1, "short release")
    return cohorts


def output(cwd, count):
    values = []
    require(len(list(cwd.glob("out-*"))) == count, "wrong output count")
    for i in range(count):
        path = cwd / f"out-{i}"
        raw = path.read_bytes()
        fields = list(map(int, raw.split()))
        require(len(fields) == 6 and raw == ("%d %d %d %d %d %d\n" % tuple(fields)).encode(),
                f"malformed child output {i}")
        values.append(fields)
        path.unlink()
    return values


def timeout(*_):
    raise TimeoutError("coordinator timed out")


@contextmanager
def coordinator(cmd, cwd):
    proc = sp.Popen(cmd, cwd=cwd, env=ENV, stdin=sp.PIPE, stdout=sp.PIPE,
                    start_new_session=True, bufsize=0)
    signal.alarm(45)
    try:
        require(proc.stdout.readline() == b"ready\n", "coordinator not ready")
        yield proc
        proc.stdin.close()
        require(proc.stdout.read() == b"" and proc.wait() == 0, "coordinator exit")
    finally:
        signal.alarm(0)
        if proc.poll() is None:
            try:
                os.killpg(proc.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
        proc.wait()
        proc.stdin.close()
        proc.stdout.close()


def processes(cmd, memory, cwd, count, jobs, repeats):
    mode = "private" if memory and jobs < count else "all" if memory or jobs == 100 else "free"
    runs = []
    with ExitStack() as stack:
        if mode != "free":
            ready = fifo(cwd / "ready", stack)
            names = ["release"] if mode == "all" else [f"release-{i}" for i in range(count)]
            gates = [fifo(cwd / name, stack) for name in names]
        args = [str(jobs), str(count), mode, str(repeats)]
        with coordinator(cmd + args, cwd) as proc:
            for _ in range(repeats):
                start = monotonic_ns()
                proc.stdin.write(b"go\n")
                samples = [] if mode == "free" else barrier(proc.pid, count, jobs, ready, gates, memory)
                ack = proc.stdout.readline()
                end = monotonic_ns()
                require(ack == f"done {count}\n".encode(), f"incomplete reap: {ack!r}")
                children = output(cwd, count)
                for _, pid, ppid, *_ in children:
                    for member in (pid, ppid):
                        if member != proc.pid:
                            require(not Path(f"/proc/{member}").exists(), "process survived join")
                runs.append(dict(root=proc.pid, start=start, end=end, reaped=int(ack[5:]),
                                 children=children, samples=samples))
    return runs


def measure(binaries, out, smoke):
    require(sys.platform == "linux", "Linux /proc and GNU time required")
    recipe = json.loads((binaries / "build.json").read_text())
    for name, digest in recipe["sources"].items():
        require(sha(HERE / name) == digest, f"source changed: {name}")
    commands = {v: {c: command(binaries, v, c) for c in report.CASES} for v in report.VARIANTS}
    for path in {binaries / "child"} | {Path(cmd[0]) for v in commands.values() for cmd in v.values()}:
        require(sha(path) == recipe["files"][path.name], f"binary changed: {path.name}")
    out.mkdir(parents=True)
    meta = dict(smoke=smoke, build=recipe, commands=commands, env=ENV,
                affinity=sorted(os.sched_getaffinity(0)), platform=platform.platform(),
                interval_ns=tree.INTERVAL_NS, sweeps=tree.SWEEPS,
                harness={f: sha(HERE / f) for f in ("run.py", "report.py", "tree.py")})
    (out / "run.json").write_text(json.dumps(meta, indent=2) + "\n")
    signal.signal(signal.SIGALRM, timeout)
    with TemporaryDirectory(dir=out) as directory, (out / "raw.jsonl").open("x") as raw:
        cwd = Path(directory)
        (cwd / "child").symlink_to(binaries / "child")
        previous = None
        for key, repeats in report.schedule(smoke):
            group, case, metric, order, slot, variant = key
            if previous != group:
                print(f"group {group + 1}", flush=True)
                previous = group
            cmd = commands[variant][case]
            memory = metric == "rss"
            if case == "cold":
                runs = [cold(cmd, memory, cwd) for _ in range(repeats)]
            else:
                runs = processes(cmd, memory, cwd, *report.CASES[case], repeats)
            record = {"key": key, "runs": runs}
            raw.write(json.dumps(record, separators=(",", ":")) + "\n")
            raw.flush()
            report.validate(key, runs, repeats)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--out", required=True, type=Path)
    parser.add_argument("--bin", type=Path, help="output directory of build.py")
    parser.add_argument("--smoke", action="store_true", help="one group without ranking")
    parser.add_argument("--verify", action="store_true", help="recompute from raw data only")
    args = parser.parse_args()
    if args.verify:
        if args.bin or args.smoke:
            parser.error("--verify only takes --out")
    elif not args.bin:
        parser.error("measurement requires --bin")
    else:
        measure(args.bin.resolve(strict=True), args.out.resolve(), args.smoke)
    result = report.summarize(args.out)
    rendered = json.dumps(result, indent=2, allow_nan=False) + "\n"
    if args.verify:
        require((args.out / "summary.json").read_text() == rendered, "summary mismatch")
        print("PASS", args.out)
    else:
        (args.out / "summary.json").write_text(rendered)
        print("wrote", args.out / "summary.json")


if __name__ == "__main__":
    main()
