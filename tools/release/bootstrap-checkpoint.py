#!/usr/bin/env python3
"""Transport and verify the macOS bridge, checked root, and candidate tools."""
import argparse
from collections import Counter
import hashlib
import importlib.util
import json
import os
from pathlib import Path, PurePosixPath
import re
import shutil
import subprocess
import sys
import tarfile
import tempfile
import tomllib


BUDGET = 5_500_000_000
SUITE = "bootstrap-macos-native"
BACKENDS = ("llvm", "mlf-ncg")
CANDIDATE_FORMAT = "mlf-mac-candidate-v1"
HEX64 = re.compile(r"^[0-9a-f]{64}$")
HEX40 = re.compile(r"^[0-9a-f]{40}$")
AUDIT_PATH = Path(__file__).resolve().parents[2] / "tools/shared/arm64_audit.py"
_AUDIT_SPEC = importlib.util.spec_from_file_location("arm64_audit", AUDIT_PATH)
arm64_audit = importlib.util.module_from_spec(_AUDIT_SPEC)
_AUDIT_SPEC.loader.exec_module(arm64_audit)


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


def _check_backend_field(mapping, expected_backend, label):
    require(isinstance(mapping, dict), f"invalid metadata object in {label}")
    require(mapping.get("ncg") is None, f"unexpected external ncg in {label}")
    require(mapping.get("backend-crates") is None, f"unexpected backend-crates override in {label}")
    recorded = mapping.get("backend")
    if expected_backend == "mlf-ncg":
        require(recorded == "mlf-ncg", f"expected mlf-ncg backend in {label}, got {recorded!r}")
    else:
        require(recorded in (None, "llvm"), f"expected llvm backend in {label}, got {recorded!r}")


def _parse_root_producer(command, spec_command, original, expected_backend):
    require(isinstance(command, list) and command[:len(spec_command)] == spec_command,
            "framework report belongs to another build")
    tail = command[len(spec_command):]
    seen_backend = None
    seen_from_manager = False
    build_tokens = []
    for token in tail:
        if token.startswith("--backend="):
            require(seen_backend is None, "duplicate --backend in framework producer")
            value = token.split("=", 1)[1]
            require(value in BACKENDS, f"unsupported backend in framework producer: {value}")
            seen_backend = value
        elif token == "--from-manager":
            require(not seen_from_manager, "duplicate --from-manager in framework producer")
            seen_from_manager = True
        elif token.startswith("-"):
            raise ValueError(f"unexpected flag in framework producer: {token}")
        else:
            build_tokens.append(token)
    require(len(build_tokens) == 1, "framework report belongs to another build")
    require(Path(build_tokens[0]).resolve() == original, "framework report belongs to another build")
    actual_backend = "llvm" if seen_backend is None else seen_backend
    require(actual_backend == expected_backend,
            f"framework producer backend mismatch: expected {expected_backend}, got {actual_backend}")
    if expected_backend == "mlf-ncg":
        require(seen_backend == "mlf-ncg", "mlf-ncg framework producer must pass --backend=mlf-ncg")


def identity(stage, restore, backend="llvm"):
    def git(*args):
        return subprocess.check_output(["git", *args], text=True).strip()

    require(backend in BACKENDS, f"unsupported bootstrap backend: {backend}")
    require(not git("status", "--porcelain"), "checkout must be clean")
    attempt = os.environ["GITHUB_RUN_ATTEMPT"]
    producer = os.environ.get("MLF_BOOTSTRAP_PRODUCER_ATTEMPT", attempt) if restore else attempt
    run = os.environ["GITHUB_RUN_ID"]
    require(all(re.fullmatch(r"[1-9][0-9]*", x) for x in (run, attempt, producer)) and
            int(producer) <= int(attempt), "invalid workflow run or producer attempt")
    commit = git("rev-parse", "HEAD")
    require(commit == os.environ["GITHUB_SHA"], "checkout differs from workflow source")
    return dict(format=1, stage=stage, backend=backend, repository=os.environ["GITHUB_REPOSITORY"],
                run=run, attempt=producer, commit=commit, tree=git("rev-parse", "HEAD^{tree}"))


def manager_files(build, commit, backend="llvm"):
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
    manager = read(build / "manager-bootstrap/bootstrap.json")
    context = read(build / "timing/context.json")
    require(seed["source"] == commit and seed["complete"] is True and
            manager["complete"] is True and context["commit"] == commit, "manager producer mismatch")
    _check_backend_field(seed, backend, "current-seed/bootstrap.json")
    _check_backend_field(manager, backend, "manager-bootstrap/bootstrap.json")
    _check_backend_field(context, backend, "timing/context.json")
    return {name: build / name for name in names}


def root_files(build, original, commit, restored, framework_report, backend="llvm"):
    require(backend in BACKENDS, f"unsupported bootstrap backend: {backend}")
    files = {}

    def add(name, path=None, digest=None):
        path = path or build / name
        if digest is not None:
            require(sha(path) == digest, f"root content mismatch: {name}")
        files[name] = path

    report = read(build / "build-report.json")
    require(report["complete"] is True and report["implementation"] == "MLF" and
            report["cache_directory"] == str(original / "cache"), "incomplete or misplaced root")
    toolchain = report.get("toolchain")
    if backend == "mlf-ncg" or isinstance(toolchain, dict):
        _check_backend_field(toolchain if isinstance(toolchain, dict) else {}, backend, "build-report.json toolchain")
    add("build-report.json")
    context = read(build / "timing/context.json")
    require(context["commit"] == commit and context["memory_budget_bytes"] == BUDGET and
            context["gc_environment"]["GC_FREE_SPACE_DIVISOR"] == "1", "root timing context mismatch")
    _check_backend_field(context, backend, "timing/context.json")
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
    spec = tomllib.loads(Path("tools/release/test-suites.toml").read_text(encoding="utf-8"))[SUITE]
    ids = spec["ids"]
    results = [{"id": key, "status": "pass", "observed_exit": 0} for key in ids]
    require(receipt["schema"] == "mlf-external-test-run-v1" and receipt["platform"] == {"system": "Darwin", "machine": "arm64"} and
            receipt["suite"] == SUITE and receipt["status"] == "pass" and receipt["complete"] is True and
            receipt["exit_code"] == 0 and receipt["missing_ids"] == [] and receipt["results"] == results and
            receipt["expected_ids"] == receipt["started_ids"] == ids and
            receipt["adapter_sha256"] == hashlib.sha256(json.dumps(spec, sort_keys=True, separators=(",", ":")).encode()).hexdigest(),
            "missing complete bootstrap framework evidence")
    _parse_root_producer(receipt["producer"], spec["command"], original, backend)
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
    native_builds = {r["key"] for r in report["builds"]
                     if isinstance(r, dict) and r.get("kind") == "native crate library" and
                     isinstance(r.get("key"), str) and HEX64.fullmatch(r["key"])}
    seen_lib_keys_by_id = {}
    seen_lib_ids_by_key = {}
    is_ncg = backend == "mlf-ncg"
    required_pub_payload = "program.o" if is_ncg else "program.ll"
    forbidden_pub_payload = "program.ll" if is_ncg else None
    required_lib_payload = "unit.o" if is_ncg else "library.ll"
    for tool in ("emlf", "mlfpkg"):
        key, = [r["key"] for r in report["builds"] if r["kind"] == "executable mlf-compiler:" + tool]
        require(HEX64.fullmatch(key), "invalid root publication key")
        publication, = [r for r in report["pending-publications"] if r["name"] == tool]
        prefix = f"cache/{key}"
        require(publication["key"] == key and publication["artifact"] == str(original / prefix) and
                publication["binary"] == str(original / prefix / "program"), "wrong root publication")
        inventory = publication["files"]
        artifact = read(build / prefix / "artifact.json")
        require(artifact["key"] == key and artifact["files"] == inventory, "root publication inventory mismatch")
        require({"program", required_pub_payload, "unit.mlfci", "unit.mlfco", "dependency-files.json",
                 "native-dependencies.json"} <= inventory.keys(),
                "incomplete root publication files")
        if forbidden_pub_payload is not None:
            require(forbidden_pub_payload not in inventory,
                    f"forbidden {forbidden_pub_payload} in mlf-ncg root publication: {prefix}")
            require(not (build / prefix / forbidden_pub_payload).exists(),
                    f"forbidden {forbidden_pub_payload} on disk in mlf-ncg root publication: {prefix}")
        add(f"{prefix}/artifact.json")
        for filename, digest in inventory.items():
            require(re.fullmatch(r"[a-zA-Z0-9_.-]+", filename) and filename not in (".", ".."), "invalid publication member")
            add(f"{prefix}/{filename}", digest=digest)
        payload_path = build / prefix / required_pub_payload
        require(payload_path.stat().st_size > 0, f"empty root payload file: {prefix}/{required_pub_payload}")
        if is_ncg:
            checked = arm64_audit.object_file(payload_path, target="darwin-arm64")
            require(checked["sha256"] == inventory["program.o"], f"root object digest mismatch: {prefix}/program.o")
        add(f"bin/{tool}", digest=inventory["program"])
        # Encoded interfaces refer to their dependencies by absolute producer path,
        # including checked builtin prelude and query reports in cache/.queries.
        for path, digest in read(build / prefix / "dependency-files.json").items():
            rel = Path(path).relative_to(original / "cache")
            require(".." not in rel.parts and rel.name in ("unit.mlfci", "unit.mlfco", "unit.queries"),
                    "unexpected checked dependency")
            add("cache/" + rel.as_posix(), digest=digest)
        native_deps = read(build / prefix / "native-dependencies.json")
        require(isinstance(native_deps, dict) and isinstance(native_deps.get("objects"), list),
                f"invalid native dependency inventory: {tool}")
        tool_keys, tool_ids, tool_deps = set(), set(), set()
        for row in native_deps["objects"]:
            require(isinstance(row, dict), f"invalid native dependency entry: {tool}")
            dep = row["dependency"]
            lib_id = row["identity"]
            obj_path = row["path"]
            obj_sha = row["sha256"]
            contract_sha = row["contract_sha256"]
            require(isinstance(dep, str) and bool(dep) and dep not in tool_deps,
                    f"duplicate or invalid native dependency name: {tool}")
            require(isinstance(lib_id, str) and HEX64.fullmatch(lib_id) and lib_id not in tool_ids,
                    f"duplicate or invalid native library identity: {tool}")
            require(isinstance(obj_sha, str) and HEX64.fullmatch(obj_sha) and
                    isinstance(contract_sha, str) and HEX64.fullmatch(contract_sha),
                    f"invalid native library digest: {tool}")
            require(isinstance(obj_path, str), f"invalid native library path: {tool}")
            rel = Path(obj_path).relative_to(original / "cache")
            require(len(rel.parts) == 2 and HEX64.fullmatch(rel.parts[0]) and rel.parts[1] == "unit.o",
                    f"native library path outside cache: {obj_path}")
            lib_key = rel.parts[0]
            lib_prefix = f"cache/{lib_key}"
            require(obj_path == str(original / lib_prefix / "unit.o") and lib_key not in tool_keys,
                    f"duplicate or non-canonical native library path: {obj_path}")
            require(lib_key in native_builds, f"native library missing from build report: {lib_key}")
            require(seen_lib_keys_by_id.setdefault(lib_id, lib_key) == lib_key and
                    seen_lib_ids_by_key.setdefault(lib_key, lib_id) == lib_id,
                    f"conflicting native library binding: {lib_id}")
            tool_deps.add(dep)
            tool_ids.add(lib_id)
            tool_keys.add(lib_key)
            lib_artifact = read(build / lib_prefix / "artifact.json")
            lib_files = lib_artifact.get("files") if isinstance(lib_artifact, dict) else None
            required_lib_keys = {"contract.json", required_lib_payload, "native.json", "unit.o"}
            require(isinstance(lib_artifact, dict) and lib_artifact.get("key") == lib_key and
                    isinstance(lib_files, dict) and
                    required_lib_keys <= lib_files.keys() and
                    all(isinstance(v, str) and HEX64.fullmatch(v) for v in lib_files.values()) and
                    lib_files["contract.json"] == contract_sha and lib_files["unit.o"] == obj_sha,
                    f"native library artifact inventory mismatch: {lib_key}")
            if is_ncg:
                require("library.ll" not in lib_files and not (build / lib_prefix / "library.ll").exists(),
                        f"forbidden library.ll in mlf-ncg native library: {lib_key}")
            contract = read(build / lib_prefix / "contract.json")
            require(isinstance(contract, dict) and contract.get("format") == "MLF-NATIVE-CRATE-1" and
                    contract.get("status") == "eligible" and contract.get("crate_id") == dep and
                    contract.get("identity") == lib_id,
                    f"native library contract mismatch: {lib_key}")
            native_receipt = read(build / lib_prefix / "native.json")
            require(isinstance(native_receipt, dict) and native_receipt.get("format") == "MLF-NATIVE-ARTIFACT-1" and
                    native_receipt.get("status") == "eligible" and native_receipt.get("crate_id") == dep and
                    native_receipt.get("identity") == lib_id and native_receipt.get("contract_sha256") == contract_sha and
                    native_receipt.get("sha256") == obj_sha,
                    f"native library receipt mismatch: {lib_key}")
            if is_ncg:
                unit_obj = build / lib_prefix / "unit.o"
                require(unit_obj.is_file() and unit_obj == unit_obj.resolve() and sha(unit_obj) == obj_sha,
                        f"root content mismatch: {lib_prefix}/unit.o")
                arm64_audit.object_file(unit_obj, target="darwin-arm64")
                add(f"{lib_prefix}/unit.o", digest=obj_sha)
            else:
                lib_ll = build / lib_prefix / "library.ll"
                require(lib_ll.is_file() and lib_ll == lib_ll.resolve() and lib_ll.stat().st_size > 0,
                        f"missing or empty native library LLVM: {lib_key}")
                if not restored:
                    unit_obj = build / lib_prefix / "unit.o"
                    require(unit_obj.is_file() and unit_obj == unit_obj.resolve() and sha(unit_obj) == obj_sha,
                            f"root content mismatch: {lib_prefix}/unit.o")
                add(f"{lib_prefix}/library.ll", digest=lib_files["library.ll"])
            add(f"{lib_prefix}/artifact.json")
            add(f"{lib_prefix}/contract.json", digest=contract_sha)
            add(f"{lib_prefix}/native.json", digest=lib_files["native.json"])
    if is_ncg:
        for trace_key in ("codegen", "commands", "probes"):
            require(trace_key in report, f"missing mlf-ncg trace section in build-report.json: {trace_key}")
        tc = report["toolchain"]
        libraries = sum(j["kind"] == "library" for s in report["scheduler"] for j in s["jobs"])
        programs = len(report["pending-publications"])
        arm64_audit.pack_trace(
            report,
            tc["compiler"]["path"],
            tc["clang"]["path"],
            tc["runtime-path"],
            libraries=libraries,
            programs=programs,
            target="darwin-arm64",
        )
    return files


def archive_files(stage, build, original, commit, restored=False, framework_report=None, backend="llvm"):
    files = (manager_files(build, commit, backend=backend) if stage == "manager"
             else root_files(build, original, commit, restored, framework_report, backend=backend))
    for name, path in files.items():
        require(path.is_file() and path == path.resolve(), f"expected regular file: {name}")
    return files


def pack(stage, build, directory, binding, framework_report):
    backend = binding["backend"]
    require(not (stage == "root" and backend == "mlf-ncg"),
            "mlf-ncg root cross-job checkpointing is unsupported; use verify or export-candidate")
    files = archive_files(stage, build, build, binding["commit"], framework_report=framework_report, backend=backend)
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
    backend = binding["backend"]
    require(not (stage == "root" and backend == "mlf-ncg"),
            "mlf-ncg root cross-job checkpointing is unsupported")
    manifest = read(directory / "manifest.json")
    manifest_backend = manifest.get("backend", "llvm")
    if backend == "mlf-ncg":
        require(manifest.get("backend") == "mlf-ncg", "checkpoint backend mismatch: expected mlf-ncg")
    else:
        require(manifest_backend == "llvm", f"checkpoint backend mismatch: expected llvm, got {manifest_backend!r}")
    for key, value in binding.items():
        if key == "backend":
            continue
        require(manifest.get(key) == value, "wrong checkpoint producer or stage")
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
        require(members == archive_files(stage, pending, original, binding["commit"], restored=True, backend=backend).keys(),
                "checkpoint member inventory mismatch")
        pending.rename(build)


def _write_github_output(path, items):
    if path is None:
        return
    with path.open("a", encoding="utf-8") as stream:
        for key, value in items.items():
            stream.write(f"{key}={value}\n")


def export_candidate(build, directory, binding, framework_report, github_output=None):
    backend = binding["backend"]
    archive_files("root", build, build, binding["commit"], framework_report=framework_report, backend=backend)
    tools = ("emlf", "mlfpkg", "mlf-build-runner")
    directory.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=directory.parent) as work:
        pending = Path(work) / "mac-candidate"
        pending.mkdir()
        archive = pending / "tools.tar.gz"
        tool_hashes = {}
        with tarfile.open(archive, "w:gz", compresslevel=3, dereference=False) as bundle:
            for tool in tools:
                path = build / "bin" / tool
                require(path.is_file() and not path.is_symlink() and os.access(path, os.X_OK),
                        f"missing executable candidate tool: {tool}")
                tool_hashes[tool] = sha(path)
                info = tarfile.TarInfo(name=f"bin/{tool}")
                info.size = path.stat().st_size
                info.mode = 0o755
                with path.open("rb") as stream:
                    bundle.addfile(info, stream)
        shutil.copyfile(build / "build-report.json", pending / "build-report.json")
        archive_sha = sha(archive)
        report_sha = sha(pending / "build-report.json")
        manifest = {
            "format": CANDIDATE_FORMAT,
            "backend": backend,
            "source": binding["commit"],
            "attempt": binding["attempt"],
            "archive_sha256": archive_sha,
            "build_report_sha256": report_sha,
            "tools": tool_hashes,
        }
        manifest_path = pending / "manifest.json"
        manifest_path.write_text(json.dumps(manifest, sort_keys=True, indent=2) + "\n", encoding="utf-8")
        manifest_sha = sha(manifest_path)
        sums = {
            "build-report.json": report_sha,
            "manifest.json": manifest_sha,
            "tools.tar.gz": archive_sha,
        }
        (pending / "SHA256SUMS").write_text(
            "".join(f"{sums[name]}  {name}\n" for name in sorted(sums)),
            encoding="utf-8",
        )
        pending.rename(directory)
    _write_github_output(github_output, {
        "attempt": binding["attempt"],
        "source": binding["commit"],
        "manifest-digest": manifest_sha,
        "archive-digest": archive_sha,
        "emlf-sha256": tool_hashes["emlf"],
        "mlfpkg-sha256": tool_hashes["mlfpkg"],
    })


def verify_candidate(directory, *, backend, expected_source, expected_attempt,
                     expected_manifest_digest, expected_archive_digest,
                     expected_emlf_sha256, expected_mlfpkg_sha256, extract_to=None):
    require(backend in BACKENDS, f"unsupported candidate backend: {backend}")
    require(HEX40.fullmatch(expected_source or ""), "invalid or empty expected source")
    require(re.fullmatch(r"[1-9][0-9]*", expected_attempt or ""), "invalid or empty expected attempt")
    for label, digest in (
        ("expected-manifest-digest", expected_manifest_digest),
        ("expected-archive-digest", expected_archive_digest),
        ("expected-emlf-sha256", expected_emlf_sha256),
        ("expected-mlfpkg-sha256", expected_mlfpkg_sha256),
    ):
        require(HEX64.fullmatch(digest or ""), f"invalid or empty {label}")
    commit = subprocess.check_output(["git", "rev-parse", "HEAD"], text=True).strip()
    require(commit == expected_source, "checkout differs from expected candidate source")
    require(directory.is_dir() and not directory.is_symlink(), f"candidate must be a real directory: {directory}")
    expected_entries = {"SHA256SUMS", "build-report.json", "manifest.json", "tools.tar.gz"}
    actual_entries = set()
    for entry in directory.iterdir():
        require(entry.is_file() and not entry.is_symlink(), f"unexpected candidate entry: {entry.name}")
        actual_entries.add(entry.name)
    require(actual_entries == expected_entries, f"unexpected candidate inventory: {sorted(actual_entries)}")
    sums = {}
    ordered = []
    for line in (directory / "SHA256SUMS").read_text(encoding="utf-8").splitlines():
        match = re.fullmatch(r"([0-9a-f]{64})  ([a-zA-Z0-9_.-]+)", line)
        require(match is not None, f"malformed candidate SHA256SUMS line: {line}")
        digest, name = match.groups()
        require(name not in sums and name != "SHA256SUMS", f"duplicate candidate checksum entry: {name}")
        sums[name] = digest
        ordered.append(name)
    require(ordered == sorted(ordered) and set(sums) == expected_entries - {"SHA256SUMS"},
            "candidate SHA256SUMS inventory mismatch")
    for name, digest in sums.items():
        require(sha(directory / name) == digest, f"candidate checksum mismatch: {name}")
    manifest_sha = sha(directory / "manifest.json")
    archive_sha = sha(directory / "tools.tar.gz")
    require(manifest_sha == expected_manifest_digest, "candidate manifest digest mismatch")
    require(archive_sha == expected_archive_digest, "candidate archive digest mismatch")
    manifest = read(directory / "manifest.json")
    require(isinstance(manifest, dict) and manifest.get("format") == CANDIDATE_FORMAT,
            "invalid candidate manifest format")
    require(manifest.get("backend") == backend, "candidate manifest backend mismatch")
    require(manifest.get("source") == expected_source, "candidate manifest source mismatch")
    require(manifest.get("attempt") == expected_attempt, "candidate manifest attempt mismatch")
    require(manifest.get("archive_sha256") == expected_archive_digest, "candidate manifest archive mismatch")
    require(manifest.get("build_report_sha256") == sums["build-report.json"], "candidate build-report mismatch")
    tools = manifest.get("tools")
    require(isinstance(tools, dict) and set(tools) == {"emlf", "mlfpkg", "mlf-build-runner"} and
            all(isinstance(v, str) and HEX64.fullmatch(v) for v in tools.values()),
            "invalid candidate tool inventory")
    require(tools["emlf"] == expected_emlf_sha256, "candidate emlf digest mismatch")
    require(tools["mlfpkg"] == expected_mlfpkg_sha256, "candidate mlfpkg digest mismatch")
    report = read(directory / "build-report.json")
    require(report.get("complete") is True and report.get("implementation") == "MLF",
            "incomplete candidate build report")
    _check_backend_field(report.get("toolchain", {}), backend, "candidate build-report.json toolchain")
    for name in ("emlf", "mlfpkg"):
        pubs = [p for p in report.get("pending-publications", []) if p.get("name") == name]
        require(len(pubs) == 1 and pubs[0].get("files", {}).get("program") == tools[name],
                f"candidate publication mismatch: {name}")
        if backend == "mlf-ncg":
            files = pubs[0].get("files", {})
            require("program.o" in files and "program.ll" not in files,
                    f"candidate {name} must contain program.o and no program.ll")
    expected_members = {f"bin/{t}" for t in ("emlf", "mlfpkg", "mlf-build-runner")}
    seen_members = set()
    extracted_hashes = {}
    if extract_to is not None:
        require(not os.path.lexists(extract_to), f"use a fresh candidate extract destination: {extract_to}")
        extract_to.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=extract_to.parent if extract_to is not None else directory.parent) as work:
        pending = Path(work) / "out"
        pending.mkdir()
        with tarfile.open(directory / "tools.tar.gz", "r|gz") as bundle:
            for member in bundle:
                rel = PurePosixPath(member.name)
                require(member.isfile() and not rel.is_absolute() and ".." not in rel.parts and
                        str(rel) == member.name and member.name in expected_members and
                        member.name not in seen_members,
                        f"invalid candidate archive member: {member.name}")
                seen_members.add(member.name)
                out_path = pending / member.name
                out_path.parent.mkdir(parents=True, exist_ok=True)
                with out_path.open("xb") as dest, bundle.extractfile(member) as src:
                    shutil.copyfileobj(src, dest)
                out_path.chmod(0o755)
                tool = rel.name
                digest = sha(out_path)
                require(digest == tools[tool], f"candidate archive tool digest mismatch: {tool}")
                extracted_hashes[tool] = digest
        require(seen_members == expected_members, "incomplete candidate archive members")
        if extract_to is not None:
            pending.rename(extract_to)
    return manifest


def main():
    args = argparse.ArgumentParser(description=__doc__)
    args.add_argument("action", choices=["pack", "restore", "verify", "export-candidate", "verify-candidate"])
    args.add_argument("stage", choices=["manager", "root"])
    args.add_argument("build", type=Path)
    args.add_argument("directory", type=Path, nargs="?")
    args.add_argument("--backend", choices=BACKENDS, default="llvm")
    args.add_argument("--framework-report", type=Path, help="formal dispatcher report for a completed root")
    args.add_argument("--github-output", type=Path, help="optional GITHUB_OUTPUT file for independent job outputs")
    args.add_argument("--expected-source")
    args.add_argument("--expected-attempt")
    args.add_argument("--expected-manifest-digest")
    args.add_argument("--expected-archive-digest")
    args.add_argument("--expected-emlf-sha256")
    args.add_argument("--expected-mlfpkg-sha256")
    args.add_argument("--extract-to", type=Path)
    options = args.parse_args()
    if options.action == "verify-candidate":
        require(options.stage == "root", "verify-candidate applies only to root")
        verify_candidate(
            options.build.resolve(),
            backend=options.backend,
            expected_source=options.expected_source,
            expected_attempt=options.expected_attempt,
            expected_manifest_digest=options.expected_manifest_digest,
            expected_archive_digest=options.expected_archive_digest,
            expected_emlf_sha256=options.expected_emlf_sha256,
            expected_mlfpkg_sha256=options.expected_mlfpkg_sha256,
            extract_to=options.extract_to.resolve() if options.extract_to is not None else None,
        )
        return
    if options.action == "verify":
        require(options.stage == "root", "verify applies only to a completed root")
        require(options.directory is None, "verify takes no destination directory")
        binding = identity("root", False, backend=options.backend)
        build = options.build.resolve()
        framework = options.framework_report or build.parent / "mac-bootstrap-root-framework.json"
        archive_files("root", build, build, binding["commit"], framework_report=framework.resolve(), backend=options.backend)
        return
    require(options.directory is not None, f"{options.action} requires a destination directory")
    require(not options.framework_report or (options.action in ("pack", "export-candidate") and options.stage == "root"),
            "--framework-report applies only to a root producer")
    if options.action == "export-candidate":
        require(options.stage == "root", "export-candidate applies only to a completed root")
        require(not os.path.lexists(options.directory), f"use a fresh destination: {options.directory}")
        binding = identity("root", False, backend=options.backend)
        build, directory = options.build.resolve(), options.directory.resolve()
        framework = options.framework_report or build.parent / "mac-bootstrap-root-framework.json"
        export_candidate(build, directory, binding, framework.resolve(), github_output=options.github_output)
        return
    destination = options.directory if options.action == "pack" else options.build
    require(not os.path.lexists(destination), f"use a fresh destination: {destination}")
    binding = identity(options.stage, options.action == "restore", backend=options.backend)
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
