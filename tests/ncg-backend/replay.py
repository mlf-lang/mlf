#!/usr/bin/env python3
"""Check direct Darwin arm64 objects against preserved BackendSuite coordinates."""
import argparse
import hashlib
import json
import os
import re
import shutil
from contextlib import contextmanager
from pathlib import Path
import subprocess
import sys
import time


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def read(path):
    return json.loads(path.read_text())


def checked(condition, message):
    if not condition:
        raise RuntimeError(message)


SETTINGS = [("normal", {}), ("stress", {"MLF_GC_VERIFY": "2", "MLF_NURSERY_MB": "1"})]


def clean_env():
    env = dict(os.environ)
    for key in ("MLF_TEST_TRACE", "MLF_TEST_FAIL_WRITE", "MLF_GC_VERIFY", "MLF_GC_STATS",
                "MLF_NURSERY", "MLF_NURSERY_DISABLE", "MLF_NURSERY_MB"):
        env.pop(key, None)
    return env


def run(command, directory, env, timeout=1800):
    return subprocess.run(command, cwd=directory, env=env, capture_output=True, timeout=timeout)


def diagnostic(data, source):
    # RuntimeDriver and LLVMDriver use the name <target>. The public
    # file-based CLI reports its input path for xMLF parser failures.
    message = data.removeprefix(b"LLVM ")
    name = os.fsencode(source)
    return b"<target>" + message[len(name):] if message.startswith(name + b":") else message


@contextmanager
def fixture_files(control):
    restored = []
    try:
        for source in control.with_suffix(".scratch").glob("test.????????"):
            checked(re.fullmatch(r"test\.[a-zA-Z0-9]{8}", source.name), "invalid scratch name")
            parent = control.parent.parent / "scratch"
            checked(not parent.is_symlink(), "refusing a redirected scratch directory")
            parent.mkdir(exist_ok=True)
            target = parent / source.name
            deadline = time.monotonic() + 300
            while target.exists():
                checked(time.monotonic() < deadline, "fixture still in use")
                time.sleep(0.5)
            shutil.copytree(source, target, symlinks=True)
            restored.append(target)
        yield
    finally:
        for directory in restored:
            shutil.rmtree(directory)


def settled(matrix, index):
    try:
        path = matrix / f"case-{index}-llvm.observation.json"
        return read(path).get("status") == "observed"
    except (FileNotFoundError, json.JSONDecodeError):
        return False


def compare(index, matrix, output, compiler, trace, gmp, settings):
    base = matrix / f"case-{index}"
    xmlf = base.with_suffix(".xmlf")
    target = digest(xmlf)
    interpreted = read(matrix / f"case-{index}-interpreter.observation.json")
    reference = read(matrix / f"case-{index}-llvm.observation.json")
    for backend, record in (("interpreter", interpreted), ("llvm", reference)):
        checked(record["status"] == "observed" and record["backend"] == backend,
                f"missing {backend} observation")
    for key in ("case_id", "label", "coordinate", "target_sha256", "events", "diagnostic", "remaining_input"):
        checked(interpreted[key] == reference[key], f"control mismatch in {key}")
    checked(target == reference["target_sha256"], "xMLF changed after observation")
    invocation = read(matrix / f"case-{index}-interpreter.invocation.json")
    args = invocation["args"]
    checked(Path(args[1]) == xmlf and args[2] == "--", "unexpected interpreter invocation")
    mode = {"--run-xmlf": "--xmlf-to-object-io", "--run-program-xmlf": "--xmlf-to-object"}[args[0]]
    directory = output / f"case-{index}"
    directory.mkdir()
    obj = directory / "program.o"
    env = dict(clean_env(), GC_MARKERS="1", GC_INITIAL_HEAP_SIZE="8388608", GC_FREE_SPACE_DIVISOR="1")
    emission = run([compiler, mode, "--object", obj, xmlf], directory,
                   dict(env, PATH=str(directory / "no-tools")))
    (directory / "emission.stderr").write_bytes(emission.stderr)
    checked(not emission.stdout, "unexpected object output on stdout")
    checked(not any(p.suffix in {".ll", ".s", ".bc"} for p in directory.rglob("*")), "non-native output")
    result = dict(index=index, case_id=reference["case_id"], coordinate=reference["coordinate"],
                  sha256=target, entry=mode, label=reference["label"])
    if reference["process"] is None:
        expected = base.with_suffix(".emit.err").read_bytes()
        checked(emission.returncode == 1 and not obj.exists(), "invalid xMLF accepted or unexpected producer failure")
        checked(diagnostic(expected, xmlf) == diagnostic(emission.stderr, xmlf), "verification diagnostic mismatch")
        return dict(result, outcome="rejected")
    checked(emission.returncode == 0 and obj.read_bytes().startswith(bytes.fromhex("cffaedfe")),
            f"object generation failed ({emission.returncode}) {emission.stderr[:350]!r}")
    entry = read(matrix / f"case-{index}-llvm.invocation.json")
    checked(entry["args"] == args[3:] and entry["fail_write"] == invocation["fail_write"]
            and entry["cwd"] == invocation["cwd"],
            "control invocations disagree")
    executable = directory / "program"
    linked = run(["/usr/bin/clang", obj, matrix / "runtime.o", trace, gmp, "-lm",
                  "-Wl,-stack_size,0x10000000", "-o", executable], directory, env)
    (directory / "link.stderr").write_bytes(linked.stderr)
    checked(linked.returncode == 0, f"link error {linked.stderr[:300]!r}")
    if entry["fail_write"]:
        env["MLF_TEST_FAIL_WRITE"] = entry["fail_write"]
    control = matrix / f"case-{index}-llvm"
    stdin = control.with_suffix(".stdin").read_bytes()
    checked(stdin == (matrix / f"case-{index}-interpreter.stdin").read_bytes(), "control stdin mismatch")
    expected = reference["process"]["exit_code"]
    for name, flags in settings:
        prefix = directory / name
        trace_file = prefix.with_suffix(".trace")
        with fixture_files(control):
            observed = subprocess.run([executable, *entry["args"]], input=stdin, capture_output=True,
                                      cwd=entry["cwd"], timeout=max(entry["timeout"], 120),
                                      env=dict(env, **flags, MLF_TEST_TRACE=str(trace_file)))
        prefix.with_suffix(".stdout").write_bytes(observed.stdout)
        prefix.with_suffix(".stderr").write_bytes(observed.stderr)
        checked(observed.returncode == expected, f"{name} exit {observed.returncode}, expected {expected}: {observed.stderr[:300]!r}")
        for ext in (".stdout", ".stderr", ".trace"):
            got = prefix.with_suffix(ext).read_bytes()
            wanted = control.with_suffix(ext).read_bytes()
            checked(got == wanted, f"{name} {ext} mismatch, got {got[:130]!r}, expected {wanted[:130]!r}")
    return dict(result, outcome="executed", object_sha256=digest(obj), exit_code=expected)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("emlf", type=Path)
    parser.add_argument("matrix", type=Path)
    parser.add_argument("trace", type=Path)
    parser.add_argument("--gmp", type=Path, default=Path("/opt/homebrew/opt/gmp/lib/libgmp.a"))
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--rows", type=int, default=599)
    parser.add_argument("--follow", action="store_true")
    args = parser.parse_args()
    output = args.output.resolve()
    output.mkdir(parents=True)
    compiler = args.emlf.resolve()
    producer = digest(compiler)
    matrix = args.matrix.resolve()
    counts = {"executed": 0, "rejected": 0, "failed": 0}
    with (output / "rows.jsonl").open("w") as rows:
        for i in range(args.rows):
            if args.follow:
                deadline = time.monotonic() + 1800
                while not (settled(matrix, i) or (matrix / f"case-{i + 1}.xmlf").exists()
                           or (matrix.parent / "suite.done").exists()):
                    checked(time.monotonic() < deadline, "control generation stalled")
                    time.sleep(1)
            try:
                row = compare(i, matrix, output, compiler, args.trace.resolve(), args.gmp.resolve(), SETTINGS)
            except Exception as error:
                row = dict(index=i, outcome="failed", message=str(error))
                print(row, file=sys.stderr, flush=True)
            counts[row["outcome"]] += 1
            print(json.dumps(row, sort_keys=True), file=rows, flush=True)
    checked(digest(compiler) == producer, "producer changed during replay")
    summary = dict(producer_sha256=producer, counts=counts, settings=SETTINGS)
    (output / "summary.json").write_text(json.dumps(summary, indent=2) + "\n")
    print(summary)
    if counts["failed"]:
        raise SystemExit(1)


if __name__ == "__main__":
    main()
