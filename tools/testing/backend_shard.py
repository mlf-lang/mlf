#!/usr/bin/env python3
"""Run and attest one disjoint share of the reviewed hosted backend families."""
import argparse
import json
import os
from pathlib import Path
import resource
import select
import subprocess
import sys
import tempfile
import threading
import time


# Weights are elapsed wall seconds from GitHub-hosted GHC O2 run 47658640088
# (PR #146); see docs/ci.md.
FAMILY_SECONDS = {
    "boolean-lowering": 68,
    "byte-input-runtime": 130,
    "byte-io-failure": 16,
    "byte-language": 1,
    "byte-runtime": 450,
    "byte-specialization": 288,
    "byte-target-validation": 1,
    "byte-workloads": 94,
    "constructor-projection": 124,
    "crate-cli": 70,
    "crate-invalidation": 4,
    "crate-linking": 240,
    "dna-workloads": 118,
    "environment-slots": 64,
    "example-corpus": 112,
    "force-reuse": 62,
    "guards": 94,
    "higher-order-specialization": 174,
    "io-failures": 30,
    "io-language": 169,
    "io-monad-laws": 84,
    "io-runtime": 268,
    "io-target-validation": 2,
    "module-cli": 4,
    "module-execution": 118,
    "native-arithmetic-boundaries": 4,
    "native-optimization": 134,
    "numeric-failures": 330,
    "numeric-language": 10,
    "numeric-runtime": 338,
    "numeric-specialization": 246,
    "numeric-target-validation": 2,
    "numeric-workloads": 104,
    "prelude-import-equivalence": 6,
    "prelude-language": 131,
    "prelude-runtime": 150,
    "primitive-failures": 236,
    "primitive-host-io": 134,
    "primitive-language": 38,
    "primitive-runtime": 794,
    "snake": 30,
    "state-runtime": 510,
    "state-workers": 56,
    "strict-fields": 16,
    "strict-wrappers": 28,
    "surface-language": 428,
    "table-language": 7,
    "table-runtime": 150,
    "table-specialization": 40,
    "target-runtime-input": 60,
    "target-semantics": 32,
    "target-validation": 2,
    "tree-workload": 22,
}
# With 4 parallel workers per shard under GHC O2, 4 shards balance all 53
# families well below the ~18m optimizer critical path while keeping PR CI
# inside GitHub's 20-runner concurrent pool. Offsets reflect start delays of
# shard 2 (after parity-checks) and shard 3 (after lifecycle-checks) in
# sequential family-second units.
CAMPAIGN_SECONDS = (0, 1200, 400, 0)
BACKENDS = ("interpreter", "llvm")
SUPPORTED_NATIVE_BACKENDS = ("llvm", "mlf-ncg")
DEFAULT_MAX_WORKERS = 4


def backends_for(backend="llvm"):
    if backend not in SUPPORTED_NATIVE_BACKENDS:
        raise ValueError(f"Unsupported backend: {backend!r}")
    return ("interpreter", backend)


def family_weight(family):
    return FAMILY_SECONDS[family["id"].removeprefix("backends/")]


def partition(families):
    by_name = {family["id"].removeprefix("backends/"): family for family in families}
    if len(families) != 53 or by_name.keys() != FAMILY_SECONDS.keys():
        raise ValueError("Hosted timing inventory must match all 53 catalog families")
    loads = list(CAMPAIGN_SECONDS)
    assignment = {}
    for name in sorted(by_name, key=FAMILY_SECONDS.__getitem__, reverse=True):
        index = min(range(len(loads)), key=loads.__getitem__)
        assignment[name] = index
        loads[index] += FAMILY_SECONDS[name]
    # Preserve catalog order within each selection passed to compiler-tests.
    return [[family for name, family in by_name.items() if assignment[name] == index]
            for index in range(len(loads))]


def partition_workers(families, max_workers):
    if type(max_workers) is not int or max_workers < 1:
        raise ValueError("Worker count must be a positive integer")
    if not families:
        raise ValueError("Shard must contain at least one backend family")
    worker_count = min(max_workers, len(families))
    loads = [0] * worker_count
    assignment = {}
    for family in sorted(families, key=family_weight, reverse=True):
        index = min(range(worker_count), key=loads.__getitem__)
        assignment[family["id"]] = index
        loads[index] += family_weight(family)
    # Preserve catalog order within every worker's family selection.
    return [[family for family in families if assignment[family["id"]] == index]
            for index in range(worker_count)]


def default_jobs():
    configured = os.environ.get("MLF_BACKEND_SHARD_JOBS")
    if configured is None or configured == "":
        return min(DEFAULT_MAX_WORKERS, max(1, os.cpu_count() or 1))
    try:
        jobs = int(configured)
    except ValueError as exc:
        raise ValueError(f"Invalid MLF_BACKEND_SHARD_JOBS: {configured!r}") from exc
    if jobs < 1 or jobs > 8:
        raise ValueError("MLF_BACKEND_SHARD_JOBS must be between 1 and 8")
    return jobs


def case_inventory(families):
    cases = {}
    for family in families:
        evidence = family["evidence"]
        labels, counts = evidence["labels"], evidence["row_counts"]
        if (len(labels) != len(counts) or len(labels) != evidence["fixtures"]
                or any(type(n) is not int or n < 0 for n in counts) or sum(counts) != evidence["rows"]):
            raise ValueError(f"Invalid catalog fixture/row counts for {family['id']}")
        for label, count in zip(labels, counts):
            suffix = "".join(c if c.isascii() and (c.isalnum() or c in ".-") else f"_{ord(c)}_"
                             for c in label)
            identity = family["id"] + "/" + suffix
            if identity in cases:
                raise ValueError(f"Duplicate backend case ID: {identity}")
            cases[identity] = (label, count)
    return cases


def verify_execution(directory, expected, total, backend="llvm"):
    backends = backends_for(backend)
    # compiler-tests checks the case and family journals, the public row indices
    # and per-label counts. Bind those rows to the actual pair of observations.
    with (directory / "compact-gc.cases.jsonl").open() as stream:
        plan = json.loads(next(stream))
        cases = [row for row in map(json.loads, stream) if row["event"] == "case"]
    if (plan["total"] != total or len(cases) != len(expected)
            or {case["id"] for case in cases} != expected.keys()
            or any(case["status"] != "passed" or case["name"] != expected[case["id"]][0] for case in cases)):
        raise ValueError("Executed backend cases differ from the reviewed selection")

    matrix = directory / "matrix-compact-gc"
    remaining = {(identity, coord) for identity, (_, count) in expected.items() for coord in range(count)}
    pairs = len(remaining)
    if sum(1 for _ in matrix.glob("*.observation.json")) != len(backends) * pairs:
        raise ValueError("Unexpected number of backend observations")
    with (matrix / "rows.jsonl").open() as stream:
        for index, row in enumerate(map(json.loads, stream)):
            if row["index"] != index or row["backends"] != list(backends):
                raise ValueError(f"Invalid backend row {index}")
            coordinates = []
            for backend_name in backends:
                path = matrix / f"case-{index}-{backend_name}.observation.json"
                obs = json.loads(path.read_text())
                identity, coord = obs["case_id"], obs["coordinate"]
                if (obs["status"] != "observed" or obs["backend"] != backend_name or type(coord) is not int
                        or (identity, coord) not in remaining
                        or obs["label"] != row["label"] or row["label"] != expected[identity][0]):
                    raise ValueError(f"Invalid backend observation: {path}")
                coordinates.append((identity, coord))
            if coordinates[0] != coordinates[1]:
                raise ValueError(f"Unpaired interpreter/{backend} observations at row {index}")
            remaining.remove(coordinates[0])
    if remaining:
        raise ValueError(f"Missing backend coordinates: {sorted(remaining)}")
    return pairs


def child_peak_rss_mib():
    usage = resource.getrusage(resource.RUSAGE_CHILDREN).ru_maxrss
    # Linux reports ru_maxrss in KiB; macOS reports bytes.
    if sys.platform == "darwin":
        return usage / (1024 * 1024)
    return usage / 1024


def worker_command(toolset, group, worker_dir, cache_dir, backend="llvm"):
    backends_for(backend)
    options = [arg for family in group for arg in ("--family", family["id"])]
    cmd = [toolset / "compiler-tests", "select", *options,
           "--manager", toolset / "mlfpkg", "--compiler", toolset / "emlf",
           "--build-dir", worker_dir, "--cache-dir", cache_dir]
    if backend != "llvm":
        cmd.append(f"--backend={backend}")
    return cmd


def _milliseconds(since):
    return round((time.monotonic() - since) * 1000, 3)


def _watch_exits(launched, started):
    """Best-effort Linux pidfd readiness, never a second waiter for the child."""
    owners = {}
    seen = {}

    def close_fds():
        for fd in tuple(owners):
            if owners.pop(fd, None) is not None:
                try:
                    os.close(fd)
                except OSError:
                    pass

    def listen():
        try:
            remaining = len(owners)
            while remaining:
                stopping = stop.is_set()
                events = poller.poll(0 if stopping else 50)
                if events:
                    elapsed = _milliseconds(started)
                for fd, mask in events:
                    poller.unregister(fd)
                    remaining -= 1
                    if mask & (select.POLLERR | select.POLLNVAL):
                        continue
                    if mask & select.POLLHUP:
                        seen[owners[fd]] = ("reaped", elapsed)
                    elif mask & select.POLLIN:
                        seen[owners[fd]] = ("readable", elapsed)
                if stopping:
                    return
        except (OSError, RuntimeError, ValueError, KeyError):
            pass  # Leave missing observations unknown, never substitute the ordered wait.
        finally:
            close_fds()

    def finish():
        try:
            stop.set()
            listener.join(timeout=0.1)
            return {} if listener.is_alive() else seen
        except (OSError, RuntimeError):
            return {}

    active = False
    try:
        # All workers already exist and none has been reaped. Do not race PID
        # reuse by opening descriptors in the background, or fork with a listener.
        poller = select.poll()
        stop = threading.Event()
        for index, *_, proc in launched:
            fd = os.pidfd_open(proc.pid)
            owners[fd] = index
            poller.register(fd, select.POLLIN)
        listener = threading.Thread(target=listen, daemon=True)
        listener.start()
        active = True
        return finish
    except (AttributeError, OSError, RuntimeError, ValueError):
        return None
    finally:
        if not active:
            close_fds()


def _report_exits(build_dir, launched, waits, observed, setup_ms, join_ms):
    rows = []
    for index, group, *_ in launched:
        event, elapsed = observed.get(index, (None, None))
        code, waited = waits[index]
        rows.append({"worker": index, "families": [family["id"] for family in group],
                     "exit_code": code, "wait_return_ms": waited,
                     "event": event, "observed_ms": elapsed})
    report = {"schema": "backend-worker-exits-v1", "clock": "monotonic-ms-since-shard-launch",
              "setup_ms": setup_ms, "join_ms": join_ms, "workers": rows}
    # Outside the selected/backends journals. Never overwrite a prior invocation.
    payload = json.dumps(report, indent=2) + "\n"
    with tempfile.NamedTemporaryFile(mode="w", encoding="utf-8", dir=build_dir,
                                     prefix="backend-exits-", suffix=".json", delete=False) as stream:
        stream.write(payload)


def execute_shard(selected, toolset, build_dir, cache_dir, total_cases, jobs, backend="llvm"):
    backends_for(backend)
    groups = partition_workers(selected, jobs)
    expected = case_inventory(selected)
    (cache_dir / ".locks").mkdir(parents=True, exist_ok=True)
    if len(groups) == 1:
        subprocess.run(worker_command(toolset, groups[0], build_dir, cache_dir, backend=backend), check=True)
        pairs = verify_execution(build_dir / "selected/backends", expected, total_cases, backend=backend)
        return len(groups), pairs

    build_dir.mkdir(parents=True, exist_ok=True)
    launched = []
    observer = None
    waits = {}
    started = time.monotonic()
    try:
        for index, group in enumerate(groups, 1):
            worker_dir = build_dir / f"worker-{index}"
            log_path = build_dir / f"worker-{index}.log"
            cmd = worker_command(toolset, group, worker_dir, cache_dir, backend=backend)
            stream = log_path.open("wb")
            try:
                proc = subprocess.Popen(cmd, stdout=stream, stderr=subprocess.STDOUT)
            except BaseException:
                stream.close()
                raise
            launched.append((index, group, worker_dir, log_path, cmd, stream, proc))

        setup_start = time.monotonic()
        observer = _watch_exits(launched, started)
        setup_ms = _milliseconds(setup_start)
        failures = []
        for index, group, worker_dir, log_path, cmd, stream, proc in launched:
            code = proc.wait()
            waits[index] = (code, _milliseconds(started))
            stream.close()
            family_ids = ", ".join(family["id"].removeprefix("backends/") for family in group)
            print(f"Worker {index}/{len(groups)} exited {code} ({family_ids})", flush=True)
            if code != 0:
                failures.append((index, code, log_path, cmd))
    finally:
        for _, _, _, _, _, stream, proc in launched:
            if proc.poll() is None:
                proc.terminate()
                try:
                    proc.wait(timeout=15)
                except subprocess.TimeoutExpired:
                    proc.kill()
                    proc.wait()
            if not stream.closed:
                stream.close()

        join_start = time.monotonic()
        observed = observer() if observer is not None else {}
        join_ms = _milliseconds(join_start)

    try:
        _report_exits(build_dir, launched, waits, observed, setup_ms, join_ms)
    except (OSError, RuntimeError, ValueError, TypeError):
        pass  # This sidecar is diagnostic, never test evidence.

    if failures:
        for index, code, log_path, _ in failures:
            print(f"=== Worker {index} failed with exit code {code} ({log_path}) ===", file=sys.stderr)
            if log_path.is_file():
                lines = log_path.read_text(encoding="utf-8", errors="replace").splitlines()
                for line in lines[-80:]:
                    print(line, file=sys.stderr)
        _, code, _, cmd = failures[0]
        raise subprocess.CalledProcessError(code, cmd)

    covered = {}
    total_pairs = 0
    for index, group, worker_dir, _, _, _, _ in launched:
        worker_expected = case_inventory(group)
        if not covered.keys().isdisjoint(worker_expected):
            raise ValueError(f"Worker {index} overlaps another worker's backend cases")
        total_pairs += verify_execution(worker_dir / "selected/backends", worker_expected, total_cases, backend=backend)
        covered.update(worker_expected)

    if covered != expected:
        raise ValueError("Combined worker verification differs from the shard case inventory")
    elapsed = time.monotonic() - started
    print(f"Parallel shard execution completed in {elapsed:.1f}s across {len(groups)} workers "
          f"(peak single-child RSS {child_peak_rss_mib():.1f} MiB)", flush=True)
    return len(groups), total_pairs


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("shard", type=int, choices=range(1, len(CAMPAIGN_SECONDS) + 1))
    parser.add_argument("toolset", type=Path)
    parser.add_argument("build_dir", type=Path)
    parser.add_argument("cache_dir", type=Path)
    parser.add_argument("--jobs", type=int, default=None,
                        help="Concurrent compiler-tests workers within this shard (1-8)")
    parser.add_argument("--backend", choices=SUPPORTED_NATIVE_BACKENDS, default=None,
                        help="Native backend to exercise (default: MLF_BACKEND or llvm)")
    args = parser.parse_args()
    jobs = default_jobs() if args.jobs is None else args.jobs
    if jobs < 1 or jobs > 8:
        raise ValueError("--jobs must be between 1 and 8")
    backend = args.backend if args.backend is not None else (os.environ.get("MLF_BACKEND") or "llvm")
    backends_for(backend)
    catalog = json.loads(Path("tests/test-catalog.json").read_text())
    families = [family for family in catalog["families"] if family["unit"] == "backends"]
    inventory = case_inventory(families)
    if len(inventory) != 541 or sum(count for _, count in inventory.values()) != 599:
        raise ValueError("Hosted backend contract requires 541 distinct cases and 599 paired rows")
    selected = partition(families)[args.shard - 1]
    expected = case_inventory(selected)
    workers, pairs = execute_shard(selected, args.toolset, args.build_dir, args.cache_dir, len(inventory), jobs, backend=backend)
    print(f"Verified shard {args.shard}: {len(selected)} families, {len(expected)} cases, "
          f"{pairs} paired rows ({workers} workers)")
    if "GITHUB_OUTPUT" in os.environ:
        with open(os.environ["GITHUB_OUTPUT"], "a") as output:
            print(f"shard_{args.shard}={args.shard}", file=output)


if __name__ == "__main__":
    main()
