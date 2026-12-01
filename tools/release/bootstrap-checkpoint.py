#!/usr/bin/env python3
"""Transport the completed macOS bridge or checked root between qualification jobs."""
import argparse
from collections import Counter
import hashlib
import json
import os
from pathlib import Path, PurePosixPath
import re
import shutil
import subprocess
import sys
import tarfile
import tempfile


BUDGET = 5_500_000_000
SUITE = "bootstrap-macos-native"


def require(condition, message):
    if not condition:
        raise ValueError(message)


def read(path):
    return json.loads(path.read_bytes())


def sha(path):
    digest = hashlib.sha256()
    with path.open("rb") as stream:
        for chunk in iter(lambda: stream.read(1024 * 1024), b""):
            digest.update(chunk)
    return digest.hexdigest()


def identity(stage, restore):
    def git(*args):
        return subprocess.check_output(["git", *args], text=True).strip()

    require(not git("status", "--porcelain"), "checkout must be clean")
    attempt = os.environ["GITHUB_RUN_ATTEMPT"]
    producer = os.environ.get("MLF_BOOTSTRAP_PRODUCER_ATTEMPT", attempt) if restore else attempt
    run = os.environ["GITHUB_RUN_ID"]
    require(all(re.fullmatch(r"[1-9][0-9]*", x) for x in (run, attempt, producer)) and
            int(producer) <= int(attempt), "invalid workflow run or producer attempt")
    commit = git("rev-parse", "HEAD")
    require(commit == os.environ["GITHUB_SHA"], "checkout differs from workflow source")
    return dict(format=1, stage=stage, repository=os.environ["GITHUB_REPOSITORY"],
                run=run, attempt=producer, commit=commit, tree=git("rev-parse", "HEAD^{tree}"))


def manager_files(build, commit):
    require({p.name for p in build.iterdir()} == {"bridge.events.jsonl", "current-seed", "manager-bootstrap", "timing"},
            "manager checkpoint must precede the cold root build")
    names = ["bridge.events.jsonl", "current-seed/bootstrap.json", "current-seed/build-report.json",
             "current-seed/stage0/receipt.json", "manager-bootstrap/bootstrap.json",
             "manager-bootstrap/build-report.json", "timing/context.json", "timing/host.txt", "timing/events.log"]
    for directory, binaries in (("current-seed", ("emlf", "mlfpkg", "mlf-build-runner")),
                                ("manager-bootstrap", ("mlfpkg", "mlf-build-runner"))):
        names.extend(f"{directory}/bin/{tool}" for tool in binaries)
    samples = sorted((build / "timing/commands").iterdir())
    require(samples, "missing manager measurements")
    for sample in samples:
        names.extend(f"timing/commands/{sample.name}/{file}" for file in ("command.json", "result.json", "time.txt"))
    seed = read(build / "current-seed/bootstrap.json")
    require(seed["source"] == commit and seed["complete"] is True and
            read(build / "manager-bootstrap/bootstrap.json")["complete"] is True and
            read(build / "timing/context.json")["commit"] == commit, "manager producer mismatch")
    return {name: build / name for name in names}


def root_files(build, original, commit, restored, framework_report):
    files = {}

    def add(name, path=None, digest=None):
        path = path or build / name
        if digest is not None:
            require(sha(path) == digest, f"root content mismatch: {name}")
        files[name] = path

    report = read(build / "build-report.json")
    require(report["complete"] is True and report["implementation"] == "MLF" and
            report["cache_directory"] == str(original / "cache"), "incomplete or misplaced root")
    add("build-report.json")
    context = read(build / "timing/context.json")
    require(context["commit"] == commit and context["memory_budget_bytes"] == BUDGET and
            context["gc_environment"]["GC_FREE_SPACE_DIVISOR"] == "1", "root timing context mismatch")
    summary = read(build / "timing/summary.json")
    samples = sorted((build / "timing/commands").iterdir())
    rows = []
    for sample in samples:
        row = read(sample / "result.json")
        command = read(sample / "command.json")
        rss, = re.findall(r"^ *([0-9]+) +maximum resident set size *$",
                          (sample / "time.txt").read_text(), re.MULTILINE)
        require(set(command) == {"kind", "cwd", "started_utc", "phase", "argv"} and
                all(row.get(k) == v for k, v in command.items()) and
                0 < row["peak_rss_bytes"] == int(rss) <= BUDGET, "root command or raw RSS mismatch")
        rows.append(row)
    kinds = Counter(row["kind"] for row in rows)
    require(all(kinds[k] == 1 for k in ("manager-bootstrap", "package-manager", "native-helper")) and
            kinds["mlf"] and kinds["clang"], "missing root bootstrap measurement")
    require(rows and all(row["complete"] is True and row["exit_code"] == 0 for row in rows) and
            Counter(json.dumps(row, sort_keys=True) for row in rows) ==
            Counter(json.dumps(row, sort_keys=True) for row in summary["commands"]), "incomplete root timing rows")
    peak = max(row["peak_rss_bytes"] for row in rows)
    require(0 < peak <= BUDGET and summary["memory_budget"] ==
            dict(limit_bytes=BUDGET, peak_process_rss_bytes=peak, passed=True), "failed root RSS guard")
    for path in sorted((build / "timing").rglob("*")):
        if path.is_file():
            add(path.relative_to(build).as_posix())

    # Keep the exact framework bytes, including the producer's absolute event path.
    name = "checkpoint-evidence/root-framework.json"
    framework = build / name if restored else framework_report
    receipt = read(framework)
    spec = read(Path("tools/release/test-suites.json"))[SUITE]
    ids = spec["ids"]
    results = [{"id": key, "status": "pass", "observed_exit": 0} for key in ids]
    require(receipt["schema"] == "mlf-external-test-run-v1" and receipt["platform"] == {"system": "Darwin", "machine": "arm64"} and
            receipt["suite"] == SUITE and receipt["status"] == "pass" and receipt["complete"] is True and
            receipt["exit_code"] == 0 and receipt["missing_ids"] == [] and receipt["results"] == results and
            receipt["expected_ids"] == receipt["started_ids"] == ids and
            receipt["adapter_sha256"] == hashlib.sha256(json.dumps(spec, sort_keys=True, separators=(",", ":")).encode()).hexdigest(),
            "missing complete bootstrap framework evidence")
    command = receipt["producer"]
    require(command[:2] == spec["command"] and len(command) in (3, 4) and
            (len(command) == 3 or command[3] == "--from-manager") and
            Path(command[2]).resolve() == original, "framework report belongs to another build")
    add(name, framework)
    events_name = "checkpoint-evidence/root-framework.events.jsonl"
    events = build / events_name if restored else Path(receipt["events"])
    if not restored:
        require(events.resolve().parent == framework.resolve().parent, "framework events outside report directory")
    add(events_name, events, receipt["events_sha256"])
    require([json.loads(line) for line in events.read_text().splitlines()] ==
            [item for result in results for item in ({"start": result["id"]}, result)], "framework event mismatch")

    for path in sorted((build / "bin").rglob("*")):
        if path.is_file():
            add(path.relative_to(build).as_posix())
    require(all(os.access(build / "bin" / tool, os.X_OK) for tool in ("emlf", "mlfpkg", "mlf-build-runner")),
            "missing executable in native candidate")
    for tool in ("emlf", "mlfpkg"):
        key, = [r["key"] for r in report["builds"] if r["kind"] == "executable mlf-compiler:" + tool]
        require(re.fullmatch("[0-9a-f]{64}", key), "invalid root publication key")
        publication, = [r for r in report["pending-publications"] if r["name"] == tool]
        prefix = f"cache/{key}"
        require(publication["key"] == key and publication["artifact"] == str(original / prefix) and
                publication["binary"] == str(original / prefix / "program"), "wrong root publication")
        inventory = publication["files"]
        artifact = read(build / prefix / "artifact.json")
        require(artifact["key"] == key and artifact["files"] == inventory, "root publication inventory mismatch")
        require({"program", "program.ll", "unit.mlfci", "unit.mlfco", "dependency-files.json"} <= inventory.keys(),
                "incomplete root publication files")
        add(f"{prefix}/artifact.json")
        for filename, digest in inventory.items():
            require(re.fullmatch(r"[a-zA-Z0-9_.-]+", filename) and filename not in (".", ".."), "invalid publication member")
            add(f"{prefix}/{filename}", digest=digest)
        add(f"bin/{tool}", digest=inventory["program"])
        # Encoded interfaces refer to their dependencies by absolute producer path,
        # including the checked builtin prelude in cache/.queries.
        for path, digest in read(build / prefix / "dependency-files.json").items():
            rel = Path(path).relative_to(original / "cache")
            require(".." not in rel.parts and rel.name in ("unit.mlfci", "unit.mlfco"), "unexpected checked dependency")
            add("cache/" + rel.as_posix(), digest=digest)
    return files


def archive_files(stage, build, original, commit, restored=False, framework_report=None):
    files = (manager_files(build, commit) if stage == "manager"
             else root_files(build, original, commit, restored, framework_report))
    for name, path in files.items():
        require(path.is_file() and path == path.resolve(), f"expected regular file: {name}")
    return files


def pack(stage, build, directory, binding, framework_report):
    files = archive_files(stage, build, build, binding["commit"], framework_report=framework_report)
    directory.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=directory.parent) as work:
        pending = Path(work) / "checkpoint"
        pending.mkdir()
        archive = pending / "state.tar.gz"
        with tarfile.open(archive, "w:gz", compresslevel=3, dereference=True) as bundle:
            for name, path in sorted(files.items()):
                bundle.add(path, arcname=name, recursive=False)
        manifest = dict(binding, build_path=str(build), archive_sha256=sha(archive))
        (pending / "manifest.json").write_text(json.dumps(manifest, sort_keys=True, indent=2) + "\n")
        pending.rename(directory)


def restore(stage, build, directory, binding):
    manifest = read(directory / "manifest.json")
    require(all(manifest.get(key) == value for key, value in binding.items()), "wrong checkpoint producer or stage")
    original = Path(manifest["build_path"])
    require(original.is_absolute() and (stage == "manager" or build == original), "checked root requires its original build path")
    archive = directory / "state.tar.gz"
    require(sha(archive) == manifest["archive_sha256"], "checkpoint archive digest mismatch")
    build.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=build.parent) as work:
        pending = Path(work) / "build"
        pending.mkdir()
        members = set()
        with tarfile.open(archive, "r|gz") as bundle:
            for member in bundle:
                name = PurePosixPath(member.name)
                require(member.isfile() and not name.is_absolute() and name.parts and
                        ".." not in name.parts and str(name) == member.name and member.name not in members,
                        f"invalid checkpoint member: {member.name}")
                members.add(member.name)
                output = pending / member.name
                output.parent.mkdir(parents=True, exist_ok=True)
                with output.open("xb") as dest, bundle.extractfile(member) as source:
                    shutil.copyfileobj(source, dest)
                output.chmod(0o755 if member.mode & 0o111 else 0o644)
        require(members == archive_files(stage, pending, original, binding["commit"], restored=True).keys(),
                "checkpoint member inventory mismatch")
        pending.rename(build)


def main():
    args = argparse.ArgumentParser(description=__doc__)
    args.add_argument("action", choices=["pack", "restore"])
    args.add_argument("stage", choices=["manager", "root"])
    args.add_argument("build", type=Path)
    args.add_argument("directory", type=Path)
    args.add_argument("--framework-report", type=Path, help="formal dispatcher report for a completed root")
    options = args.parse_args()
    require(not options.framework_report or (options.action == "pack" and options.stage == "root"),
            "--framework-report applies only to a root producer")
    destination = options.directory if options.action == "pack" else options.build
    require(not os.path.lexists(destination), f"use a fresh destination: {destination}")
    binding = identity(options.stage, options.action == "restore")
    build, directory = options.build.resolve(), options.directory.resolve()
    if options.action == "pack":
        framework = options.framework_report or build.parent / "mac-bootstrap-root-framework.json"
        pack(options.stage, build, directory, binding, framework.resolve())
    else:
        restore(options.stage, build, directory, binding)


if __name__ == "__main__":
    try:
        main()
    except (OSError, KeyError, ValueError, tarfile.TarError, subprocess.SubprocessError) as error:
        sys.exit(f"bootstrap checkpoint: {error}")
