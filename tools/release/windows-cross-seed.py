#!/usr/bin/env python3
"""Emit, verify, and audit Windows x86_64 COFF64 cross-seed bundles and bootstrap stages."""
import argparse
import hashlib
import importlib.util
import json
import os
from pathlib import Path, PurePosixPath, PureWindowsPath
import platform
import re
import subprocess
import sys
import tempfile

ROOT = Path(__file__).resolve().parents[2]
AUDIT_PATH = ROOT / "tools/shared/arm64_audit.py"
_AUDIT_SPEC = importlib.util.spec_from_file_location("arm64_audit", AUDIT_PATH)
arm64_audit = importlib.util.module_from_spec(_AUDIT_SPEC)
_AUDIT_SPEC.loader.exec_module(arm64_audit)

SEED_FORMAT = "mlf-cross-coff-v1"
PROVENANCE_FORMAT = "mlf-windows-seed-provenance-v1"
AUDIT_FORMAT = "mlf-windows-bootstrap-audit-v1"
NATIVE_MLF_IDENTITY = "MLF/shared-haskell-v1 native-MLF"
WIN64_TARGET = "windows-x86_64"
WIN64_TRIPLE = arm64_audit.target_triple(WIN64_TARGET)
WIN64_FORMAT = arm64_audit.OBJECT_FORMATS[WIN64_TARGET]
SEED_FILES = frozenset({"emlf.obj", "mlfpkg.obj", "manifest.json", "manifest.sha256", "SHA256SUMS"})
SUMMED_FILES = ("emlf.obj", "manifest.json", "mlfpkg.obj")
FORBIDDEN_CACHE_SUFFIXES = frozenset({".ll", ".bc", ".s"})
IR_TOOL_NAMES = frozenset({"clang", "clang++", "llc", "opt", "as", "llvm-as", "gcc"})
HEX40 = re.compile(r"^[0-9a-f]{40}$")
HEX64 = re.compile(r"^[0-9a-f]{64}$")
ATTEMPT_RE = re.compile(r"^[1-9][0-9]*$")
SHA_LINE_RE = re.compile(r"^([0-9a-f]{64})  ([A-Za-z0-9_.-]+)$")
DRIVE_RE = re.compile(r"^[A-Za-z]:")
FILE_ATTRIBUTE_REPARSE_POINT = 0x400


def require(cond, message):
    if not cond:
        raise ValueError(message)


def sha256_file(path):
    digest = hashlib.sha256()
    with Path(path).open("rb") as stream:
        for chunk in iter(lambda: stream.read(1 << 20), b""):
            digest.update(chunk)
    return digest.hexdigest()


def read_json(path):
    return json.loads(Path(path).read_text(encoding="utf-8"))


def is_link_or_reparse(path):
    p = Path(path)
    if p.is_symlink():
        return True
    st = os.lstat(p)
    return bool(getattr(st, "st_file_attributes", 0) & FILE_ATTRIBUTE_REPARSE_POINT)


def _lexical_abs(raw_path):
    raw = str(raw_path)
    joined = raw if os.path.isabs(raw) else os.path.join(os.getcwd(), raw)
    return Path(os.path.normpath(joined))


def _is_macos_system_alias(cur):
    if sys.platform != "darwin":
        return False
    text = str(cur)
    if text == "/var":
        try:
            return os.readlink(text) == "private/var"
        except OSError:
            return False
    if text == "/tmp":
        try:
            return os.readlink(text) == "private/tmp"
        except OSError:
            return False
    return False


def _require_no_link_components(lex_path, label):
    """Reject symlinks/reparse points on every component from root to lex_path."""
    p = _lexical_abs(lex_path)
    cur = Path(p.anchor) if p.anchor else Path("/")
    for part in p.parts[1:] if p.anchor else p.parts:
        cur = cur / part
        require(os.path.lexists(cur), f"missing {label}: {cur}")
        if _is_macos_system_alias(cur):
            continue
        require(not is_link_or_reparse(cur), f"symlink or reparse point forbidden in {label}: {cur}")
    return p


def require_regular_file(path, label):
    p = Path(path)
    require(os.path.lexists(p), f"missing {label}: {p}")
    require(not is_link_or_reparse(p), f"symlink or reparse point forbidden for {label}: {p}")
    require(p.is_file(), f"expected regular file for {label}: {p}")
    return p


def require_real_dir(path, label):
    p = Path(path)
    require(os.path.lexists(p), f"missing {label}: {p}")
    require(not is_link_or_reparse(p), f"symlink or reparse point forbidden for {label}: {p}")
    require(p.is_dir(), f"expected directory for {label}: {p}")
    return p


def check_hex40(value, label):
    require(isinstance(value, str) and bool(HEX40.fullmatch(value)), f"invalid or empty {label}: {value!r}")
    return value


def check_hex64(value, label):
    require(isinstance(value, str) and bool(HEX64.fullmatch(value)), f"invalid or empty {label}: {value!r}")
    return value


def check_attempt(value, label):
    require(isinstance(value, str) and bool(ATTEMPT_RE.fullmatch(value)), f"invalid or empty {label}: {value!r}")
    return value


def _norm_path(raw, label="path"):
    require(isinstance(raw, str) and bool(raw), f"invalid or empty {label}: {raw!r}")
    if "\\" in raw or DRIVE_RE.match(raw):
        parsed = PureWindowsPath(raw)
        require(parsed.is_absolute(), f"expected absolute Windows {label}: {raw!r}")
        require(".." not in parsed.parts, f"traversal forbidden in {label}: {raw!r}")
        text = parsed.as_posix()
        if DRIVE_RE.match(text):
            text = text[0].lower() + text[1:]
        return text.rstrip("/") if len(text) > 3 else text
    parsed = PurePosixPath(raw)
    require(parsed.is_absolute(), f"expected absolute POSIX {label}: {raw!r}")
    require(".." not in parsed.parts, f"traversal forbidden in {label}: {raw!r}")
    text = parsed.as_posix()
    return text.rstrip("/") if text != "/" else text


def _map_under_cache(raw_path, reported_cache_norm, cache_dir, label):
    norm = _norm_path(raw_path, label)
    prefix = reported_cache_norm + "/"
    require(norm.startswith(prefix), f"{label} escapes stage cache_directory: {raw_path!r}")
    rel = norm[len(prefix):]
    parts = tuple(rel.split("/"))
    require(parts and all(part and part not in (".", "..") for part in parts),
            f"invalid cache-relative {label}: {raw_path!r}")
    return parts, cache_dir.joinpath(*parts)


def git_output(repo_root, *args):
    res = subprocess.run(
        ["git", "-C", str(repo_root), *args],
        capture_output=True, text=True, encoding="utf-8", timeout=30, check=True,
    )
    return res.stdout.strip()


def check_ncg_toolchain(toolchain, label):
    require(isinstance(toolchain, dict), f"invalid toolchain in {label}")
    require(toolchain.get("backend") == "mlf-ncg",
            f"expected mlf-ncg backend in {label}, got {toolchain.get('backend')!r}")
    require("ncg" not in toolchain and toolchain.get("ncg") is None,
            f"unexpected external ncg in {label}")
    require("backend-crates" not in toolchain and toolchain.get("backend-crates") is None,
            f"unexpected backend-crates override in {label}")


def write_github_output(path, items):
    if path is None:
        return
    with Path(path).open("a", encoding="utf-8") as stream:
        for key, value in items.items():
            stream.write(f"{key}={value}\n")


def check_coff_file(path, label=None):
    target = require_regular_file(path, label or str(path))
    data = target.read_bytes()
    stats = arm64_audit.validate_coff64_structure(label or str(target), data, strict_ncg=True)
    return hashlib.sha256(data).hexdigest(), len(data), stats


def _read_checksums(path, expected_names, label):
    raw_lines = require_regular_file(path, label).read_text(encoding="utf-8").splitlines()
    sums = {}
    ordered = []
    for line in raw_lines:
        match = SHA_LINE_RE.fullmatch(line)
        require(match is not None, f"malformed {label} line: {line!r}")
        digest, name = match.groups()
        require(name not in sums and name != "SHA256SUMS", f"duplicate or self entry in {label}: {name}")
        sums[name] = digest
        ordered.append(name)
    require(ordered == sorted(ordered), f"{label} entries must be sorted")
    require(set(sums) == set(expected_names), f"{label} inventory mismatch: {sorted(sums)}")
    return sums


def _parse_single_sha_file(path, expected_name, label):
    lines = require_regular_file(path, label).read_text(encoding="utf-8").splitlines()
    require(len(lines) == 1, f"{label} must contain exactly one line")
    match = SHA_LINE_RE.fullmatch(lines[0])
    require(match is not None and match.group(2) == expected_name, f"malformed {label}: {lines[0]!r}")
    return match.group(1)


def verify_bundle(
    seed_dir,
    *,
    expected_commit,
    expected_manifest_sha256,
    expected_producer_emlf_sha256,
    expected_attempt,
    expected_emlf_obj_sha256,
    expected_mlfpkg_obj_sha256,
    repo_root=None,
):
    check_hex40(expected_commit, "--expected-commit")
    check_hex64(expected_manifest_sha256, "--expected-manifest-sha256")
    check_hex64(expected_producer_emlf_sha256, "--expected-producer-emlf-sha256")
    check_attempt(expected_attempt, "--expected-attempt")
    check_hex64(expected_emlf_obj_sha256, "--expected-emlf-obj-sha256")
    check_hex64(expected_mlfpkg_obj_sha256, "--expected-mlfpkg-obj-sha256")

    root = Path(repo_root).resolve() if repo_root is not None else ROOT
    head = check_hex40(git_output(root, "rev-parse", "HEAD"), "git HEAD")
    require(head == expected_commit, f"checkout HEAD {head} != expected commit {expected_commit}")
    github_sha = os.environ.get("GITHUB_SHA")
    if github_sha:
        require(github_sha == expected_commit, f"GITHUB_SHA {github_sha} != expected commit {expected_commit}")

    seed = require_real_dir(seed_dir, "seed directory")
    actual_names = set()
    for entry in seed.iterdir():
        require(not is_link_or_reparse(entry), f"symlink or reparse point in seed bundle: {entry.name}")
        require(entry.is_file(), f"unexpected non-file entry in seed bundle: {entry.name}")
        actual_names.add(entry.name)
    require(actual_names == SEED_FILES, f"unexpected seed bundle inventory: {sorted(actual_names)}")

    sums = _read_checksums(seed / "SHA256SUMS", SUMMED_FILES, "SHA256SUMS")
    recorded_manifest_sha = _parse_single_sha_file(seed / "manifest.sha256", "manifest.json", "manifest.sha256")
    actual_manifest_sha = sha256_file(seed / "manifest.json")
    require(actual_manifest_sha == recorded_manifest_sha,
            f"manifest.sha256 mismatch: recorded={recorded_manifest_sha} actual={actual_manifest_sha}")
    require(actual_manifest_sha == sums["manifest.json"],
            f"SHA256SUMS manifest.json mismatch: {sums['manifest.json']} != {actual_manifest_sha}")
    require(actual_manifest_sha == expected_manifest_sha256,
            f"manifest SHA-256 mismatch: expected={expected_manifest_sha256} actual={actual_manifest_sha}")

    manifest = read_json(seed / "manifest.json")
    require(isinstance(manifest, dict), "seed manifest must be a JSON object")
    require(manifest.get("format") == SEED_FORMAT, f"unexpected seed manifest format: {manifest.get('format')!r}")
    require(manifest.get("target") == WIN64_TARGET, f"unexpected seed target: {manifest.get('target')!r}")
    require(manifest.get("triple") in arm64_audit.WINDOWS_X86_64_TRIPLES,
            f"unsupported Win64 triple in seed manifest: {manifest.get('triple')!r}")
    for field in ("codegen_id", "cpu", "layout"):
        require(manifest.get(field) == WIN64_FORMAT[field],
                f"seed manifest {field} mismatch: expected={WIN64_FORMAT[field]!r} got={manifest.get(field)!r}")
    require(manifest.get("source_commit") == expected_commit,
            f"seed source_commit mismatch: {manifest.get('source_commit')!r} != {expected_commit}")
    require(manifest.get("attempt") == expected_attempt,
            f"seed attempt mismatch: {manifest.get('attempt')!r} != {expected_attempt}")
    require(manifest.get("emit_mode") == "source",
            f"unexpected seed emit_mode: {manifest.get('emit_mode')!r}")
    require(manifest.get("producer_emlf_sha256") == expected_producer_emlf_sha256,
            f"seed producer_emlf_sha256 mismatch: {manifest.get('producer_emlf_sha256')!r}")
    require(manifest.get("producer_emlf_identity") == NATIVE_MLF_IDENTITY,
            f"unexpected producer_emlf_identity: {manifest.get('producer_emlf_identity')!r}")

    objs = manifest.get("objects")
    expected_objs = {"emlf.obj": expected_emlf_obj_sha256, "mlfpkg.obj": expected_mlfpkg_obj_sha256}
    require(isinstance(objs, dict) and set(objs) == set(expected_objs),
            f"seed manifest objects mismatch: {sorted(objs) if isinstance(objs, dict) else type(objs).__name__}")
    for name, expected_sha in expected_objs.items():
        info = objs[name]
        require(isinstance(info, dict), f"invalid manifest object entry for {name}")
        actual_sha, actual_size, _stats = check_coff_file(seed / name, name)
        require(actual_sha == sums[name], f"SHA256SUMS mismatch for {name}")
        require(actual_sha == expected_sha, f"expected {name} SHA-256 mismatch: {actual_sha} != {expected_sha}")
        require(info.get("sha256") == actual_sha, f"manifest {name} sha256 mismatch")
        require(info.get("bytes") == actual_size, f"manifest {name} byte size mismatch")
    return manifest, actual_manifest_sha


def emit_bundle(build_dir, output_dir, *, github_output=None, allow_host_platform=False, repo_root=None):
    if not allow_host_platform:
        sysname = platform.system()
        machine = platform.machine().lower()
        require(sysname == "Linux" and machine in ("x86_64", "amd64"),
                f"official windows cross-seed emit requires Linux:x86_64, got {sysname}:{machine}")
    root = Path(repo_root).resolve() if repo_root is not None else ROOT
    require(not git_output(root, "status", "--porcelain"), "checkout must be clean before emitting cross-seed")
    commit = check_hex40(git_output(root, "rev-parse", "HEAD"), "git HEAD")
    github_sha = os.environ.get("GITHUB_SHA")
    if github_sha:
        require(github_sha == commit, f"GITHUB_SHA {github_sha} != HEAD {commit}")
    raw_attempt = os.environ.get("GITHUB_RUN_ATTEMPT")
    if not raw_attempt and allow_host_platform:
        raw_attempt = "1"
    attempt = check_attempt(raw_attempt, "GITHUB_RUN_ATTEMPT")

    lex_build = _lexical_abs(build_dir)
    _require_no_link_components(lex_build, "build directory")
    _require_no_link_components(lex_build / "build-report.json", "build-report.json")
    _require_no_link_components(lex_build / "bin", "candidate bin directory")
    _require_no_link_components(lex_build / "bin/emlf", "candidate emlf")

    build = require_real_dir(lex_build.resolve(strict=True), "build directory")
    report_path = require_regular_file((lex_build / "build-report.json").resolve(strict=True), "build-report.json")
    report = read_json(report_path)
    require(isinstance(report, dict) and report.get("complete") is True and report.get("implementation") == "MLF",
            "incomplete or non-MLF candidate build-report.json")
    check_ncg_toolchain(report.get("toolchain"), "build-report.json toolchain")

    emlf_path = require_regular_file((lex_build / "bin/emlf").resolve(strict=True), "candidate emlf")
    emlf_sha = sha256_file(emlf_path)
    pubs = [p for p in report.get("pending-publications", []) if isinstance(p, dict) and p.get("name") == "emlf"]
    require(len(pubs) == 1, "expected unique emlf publication in build-report.json")
    pub_files = pubs[0].get("files")
    require(isinstance(pub_files, dict), "missing emlf publication files")
    require(pub_files.get("program") == emlf_sha, "candidate emlf SHA-256 differs from build-report.json")
    require("program.o" in pub_files and "program.ll" not in pub_files,
            "candidate emlf publication must contain program.o and no program.ll")

    emlf_id = subprocess.run(
        [str(emlf_path), "--implementation-identity"],
        capture_output=True, text=True, encoding="utf-8", timeout=60, check=True,
    ).stdout.strip()
    require(emlf_id == NATIVE_MLF_IDENTITY, f"unexpected producer emlf identity: {emlf_id!r}")

    out_dir = Path(output_dir).resolve()
    require(not os.path.lexists(out_dir), f"use a fresh cross-seed output directory: {out_dir}")
    out_dir.parent.mkdir(parents=True, exist_ok=True)

    include_dirs = sorted(p for p in (root / "libraries").glob("mlf-*") if p.is_dir())
    for extra in (root / "bootstrap", root / "package"):
        if extra.is_dir():
            include_dirs.append(extra)
    inc_args = [arg for inc in include_dirs for arg in ("-i", str(inc))]

    with tempfile.TemporaryDirectory(prefix="mlf-cross-emit-") as work_tmp, \
            tempfile.TemporaryDirectory(dir=out_dir.parent, prefix=".windows-coff-seed-") as stage_tmp:
        work = Path(work_tmp)
        no_tools = work / "no-tools"
        no_tools.mkdir()
        queries = work / "queries"
        queries.mkdir()
        clean_env = dict(os.environ)
        clean_env.pop("MLF_NCG_PROFILE", None)
        clean_env["PATH"] = str(no_tools)
        clean_env["MLF_SOURCE_CACHE_DIR"] = str(queries)

        stage = Path(stage_tmp) / "seed"
        stage.mkdir()
        objects = {}
        sums = {}
        for name, entry_rel in (
            ("emlf", "bootstrap/MLF/Entry/Emlf.hs"),
            ("mlfpkg", "package/MLF/Entry/Mlfpkg.hs"),
        ):
            entry_src = require_regular_file(root / entry_rel, entry_rel)
            obj_name = f"{name}.obj"
            obj_path = stage / obj_name
            cmd = [
                str(emlf_path), "--no-prelude", *inc_args,
                "--emit-object", "--target", WIN64_TRIPLE,
                "--object", str(obj_path), str(entry_src),
            ]
            subprocess.run(cmd, cwd=work, env=clean_env, timeout=3600, check=True)
            obj_sha, obj_bytes, obj_stats = check_coff_file(obj_path, obj_name)
            objects[obj_name] = {"sha256": obj_sha, "bytes": obj_bytes, "stats": obj_stats}
            sums[obj_name] = obj_sha

        # Re-verify producer binary identity and absence of link swaps after emission.
        _require_no_link_components(lex_build / "bin/emlf", "candidate emlf")
        require((lex_build / "bin/emlf").resolve(strict=True) == emlf_path,
                "candidate emlf path changed during cross-seed emission")
        require(sha256_file(emlf_path) == emlf_sha, "candidate emlf changed during cross-seed emission")

        manifest = {
            "format": SEED_FORMAT,
            "target": WIN64_TARGET,
            "triple": WIN64_TRIPLE,
            "codegen_id": WIN64_FORMAT["codegen_id"],
            "cpu": WIN64_FORMAT["cpu"],
            "layout": WIN64_FORMAT["layout"],
            "source_commit": commit,
            "attempt": attempt,
            "emit_mode": "source",
            "producer_emlf_sha256": emlf_sha,
            "producer_emlf_identity": emlf_id,
            "objects": objects,
        }
        manifest_path = stage / "manifest.json"
        manifest_path.write_text(json.dumps(manifest, sort_keys=True, indent=2) + "\n", encoding="utf-8")
        manifest_sha = sha256_file(manifest_path)
        sums["manifest.json"] = manifest_sha
        (stage / "manifest.sha256").write_text(f"{manifest_sha}  manifest.json\n", encoding="utf-8")
        (stage / "SHA256SUMS").write_text(
            "".join(f"{sums[name]}  {name}\n" for name in sorted(SUMMED_FILES)),
            encoding="utf-8",
        )
        stage.rename(out_dir)

    verify_bundle(
        out_dir,
        expected_commit=commit,
        expected_manifest_sha256=manifest_sha,
        expected_producer_emlf_sha256=emlf_sha,
        expected_attempt=attempt,
        expected_emlf_obj_sha256=objects["emlf.obj"]["sha256"],
        expected_mlfpkg_obj_sha256=objects["mlfpkg.obj"]["sha256"],
        repo_root=root,
    )
    outputs = {
        "source": commit,
        "attempt": attempt,
        "manifest-sha256": manifest_sha,
        "producer-emlf-sha256": emlf_sha,
        "emlf-obj-sha256": objects["emlf.obj"]["sha256"],
        "mlfpkg-obj-sha256": objects["mlfpkg.obj"]["sha256"],
    }
    write_github_output(github_output, outputs)
    return manifest, outputs


def _audit_stage(stage_name, stage_dir, *, expected_compiler_sha, expected_manager_sha, clang_path, clang_sha, runtime_path, runtime_sha):
    sdir = require_real_dir(stage_dir, stage_name)
    clang_norm = _norm_path(str(clang_path), "clang path")
    runtime_norm = _norm_path(str(runtime_path), "runtime path")
    report = read_json(require_regular_file(sdir / "build-report.json", f"{stage_name}/build-report.json"))
    require(isinstance(report, dict) and report.get("complete") is True and report.get("implementation") == "MLF",
            f"incomplete or non-MLF {stage_name}/build-report.json")
    tc = report.get("toolchain")
    check_ncg_toolchain(tc, f"{stage_name} toolchain")
    require(arm64_audit.host_target(tc.get("system"), tc.get("machine")) == WIN64_TARGET,
            f"{stage_name} toolchain host mismatch: {tc.get('system')!r}:{tc.get('machine')!r}")
    clang_info = tc.get("clang")
    require(isinstance(clang_info, dict) and clang_info.get("sha256") == clang_sha,
            f"{stage_name} clang SHA-256 mismatch")
    require(_norm_path(clang_info.get("path"), f"{stage_name} toolchain.clang.path") == clang_norm,
            f"{stage_name} toolchain.clang.path mismatch: {clang_info.get('path')!r} != {str(clang_path)!r}")
    tc_runtime_path = tc.get("runtime-path")
    require(isinstance(tc_runtime_path, str) and _norm_path(tc_runtime_path, f"{stage_name} toolchain.runtime-path") == runtime_norm,
            f"{stage_name} toolchain.runtime-path mismatch: {tc_runtime_path!r} != {str(runtime_path)!r}")
    runtime_map = tc.get("runtime")
    require(isinstance(runtime_map, dict) and bool(runtime_map)
            and all(isinstance(k, str) and isinstance(v, str) and HEX64.fullmatch(v) for k, v in runtime_map.items()),
            f"{stage_name} invalid toolchain.runtime digests")
    rt_matches = [v for k, v in runtime_map.items() if _norm_path(k, f"{stage_name} toolchain.runtime key") == runtime_norm]
    require(len(rt_matches) == 1 and rt_matches[0] == runtime_sha,
            f"{stage_name} runtime SHA-256 mismatch for {str(runtime_path)!r}")
    gmp = tc.get("gmp")
    require(isinstance(gmp, dict), f"{stage_name} missing toolchain.gmp")
    gmp_flags = gmp.get("flags")
    require(isinstance(gmp_flags, list)
            and all(isinstance(f, str) and bool(f) and not f.lower().endswith((".o", ".ll", ".bc", ".s")) for f in gmp_flags),
            f"{stage_name} invalid toolchain.gmp.flags: {gmp_flags!r}")
    expected_rt_flags = [
        "-O2", "-std=c11",
        *[f for f in gmp_flags if f.startswith(("-I", "-D"))],
        "-mno-incremental-linker-compatible",
    ]
    expected_link_prefix = ["-O2", "-Wno-override-module"]
    expected_link_trailing = [*gmp_flags, "-lm", "-lshell32", "-Wl,--no-insert-timestamp", "-Wl,--stack,268435456"]
    expected_link_flags = expected_link_prefix + expected_link_trailing
    require(isinstance(tc.get("compiler"), dict) and tc["compiler"].get("sha256") == expected_compiler_sha,
            f"{stage_name} did not consume expected compiler")
    require(isinstance(tc.get("manager"), dict) and tc["manager"].get("sha256") == expected_manager_sha,
            f"{stage_name} did not consume expected manager")

    target_meta = tc.get("native-crate-target")
    require(isinstance(target_meta, dict), f"{stage_name} missing toolchain.native-crate-target")
    target_triple = target_meta.get("target_triple")
    require(isinstance(target_triple, str) and arm64_audit.parse_triple(target_triple) == WIN64_TARGET,
            f"{stage_name} native-crate-target.target_triple invalid or non-Win64: {target_triple!r}")
    expected_runtime_abi = target_meta.get("runtime_abi")
    expected_export_abi = target_meta.get("export_abi")
    expected_data_layout = target_meta.get("data_layout")
    for abi_name, abi_val in (
        ("runtime_abi", expected_runtime_abi),
        ("export_abi", expected_export_abi),
        ("data_layout", expected_data_layout),
    ):
        require(isinstance(abi_val, str) and bool(abi_val.strip()),
                f"{stage_name} missing native-crate-target.{abi_name}")
    require(expected_data_layout.startswith("e-") and len(expected_data_layout) > 2,
            f"{stage_name} invalid native-crate-target.data_layout: {expected_data_layout!r}")

    cache_dir = require_real_dir(sdir / "cache", f"{stage_name}/cache")
    reported_cache_raw = report.get("cache_directory")
    reported_cache_norm = _norm_path(reported_cache_raw, f"{stage_name} cache_directory")
    require(reported_cache_norm == _norm_path(str(cache_dir), f"{stage_name} actual cache"),
            f"{stage_name} cache_directory mismatch: {reported_cache_raw!r} != {str(cache_dir)!r}")
    producer_os = "windows" if ("\\" in reported_cache_raw or DRIVE_RE.match(reported_cache_raw)) else "posix"

    for walk_root, dir_names, file_names in os.walk(cache_dir, followlinks=False):
        wr = Path(walk_root)
        for dname in dir_names:
            require(not is_link_or_reparse(wr / dname), f"symlink or reparse dir in {stage_name}/cache: {dname}")
        for fname in file_names:
            fpath = wr / fname
            require(not is_link_or_reparse(fpath), f"symlink or reparse file in {stage_name}/cache: {fname}")
            require(fpath.suffix.lower() not in FORBIDDEN_CACHE_SUFFIXES,
                    f"forbidden IR/asm file in {stage_name}/cache: {fpath.relative_to(cache_dir)}")

    builds = report.get("builds")
    require(isinstance(builds, list) and bool(builds), f"{stage_name} build-report missing builds")
    native_lib_builds = set()
    emit_builds = set()
    native_link_builds = []
    runtime_obj_builds = set()
    runtime_archive_builds = set()
    all_exec_builds = []
    for row in builds:
        require(isinstance(row, dict) and row.get("cached") is False,
                f"{stage_name} contains reused or invalid build row: {row!r}")
        kind = row.get("kind")
        key = row.get("key")
        require(kind not in ("LLVM emission", "LLVM object"),
                f"{stage_name} contains forbidden LLVM build kind: {kind!r}")
        if not (isinstance(key, str) and HEX64.fullmatch(key)):
            continue
        if kind == "native crate library":
            native_lib_builds.add(key)
        elif kind == "MLF object emission":
            emit_builds.add(key)
        elif kind == "native link":
            native_link_builds.append(key)
        elif kind == "runtime object":
            runtime_obj_builds.add(key)
        elif kind == "runtime archives":
            runtime_archive_builds.add(key)
        elif isinstance(kind, str) and kind.startswith("executable "):
            all_exec_builds.append((kind, key))
    require(bool(emit_builds), f"{stage_name} build-report missing MLF object emission builds")
    require(bool(native_link_builds), f"{stage_name} build-report missing native link builds")
    require(bool(runtime_obj_builds or runtime_archive_builds),
            f"{stage_name} build-report missing runtime object or runtime archives builds")

    commands = report.get("commands")
    require(isinstance(commands, list) and bool(commands), f"{stage_name} build-report missing non-empty commands")
    for idx, cmd in enumerate(commands):
        require(isinstance(cmd, dict), f"{stage_name} invalid command[{idx}]")
        require(type(cmd.get("exit_code")) is int and cmd["exit_code"] == 0,
                f"{stage_name} command[{idx}] missing or non-zero exit_code: {cmd.get('exit_code')!r}")
        argv = cmd.get("argv")
        require(isinstance(argv, list) and bool(argv) and all(isinstance(a, str) and bool(a) for a in argv),
                f"{stage_name} invalid argv in command[{idx}]")
        tool_raw = str(argv[0])
        tool_name = (PureWindowsPath(tool_raw).stem if "\\" in tool_raw or DRIVE_RE.match(tool_raw) else PurePosixPath(tool_raw).stem).lower()
        if tool_name in IR_TOOL_NAMES:
            for token in argv[1:]:
                tok = str(token).lower()
                require(not tok.endswith((".ll", ".bc", ".s")),
                        f"{stage_name} command[{idx}] invoked {tool_name} on IR/asm input: {token}")

    def check_runtime_base_inputs(rinputs, label):
        require(isinstance(rinputs, dict), f"{label} missing inputs object")
        require(rinputs.get("clang") == tc["clang"], f"{label} inputs.clang mismatch")
        require(rinputs.get("runtime") == tc["runtime"], f"{label} inputs.runtime mismatch")
        r_path = rinputs.get("runtime-path")
        require(isinstance(r_path, str) and _norm_path(r_path, f"{label} inputs.runtime-path") == runtime_norm,
                f"{label} inputs.runtime-path mismatch: {r_path!r}")
        require(rinputs.get("system") == tc["system"] and rinputs.get("machine") == tc["machine"],
                f"{label} inputs system/machine mismatch")
        require(rinputs.get("gmp") == tc["gmp"], f"{label} inputs.gmp mismatch")
        require(rinputs.get("flags") == expected_rt_flags,
                f"{label} inputs.flags mismatch: {rinputs.get('flags')!r} != {expected_rt_flags!r}")

    runtime_by_obj_sha = {}
    for rkey in sorted(runtime_obj_builds):
        rdir = require_real_dir(cache_dir / rkey, f"{stage_name} runtime object {rkey}")
        rart = read_json(require_regular_file(rdir / "artifact.json", f"{stage_name} runtime {rkey}/artifact.json"))
        rfiles = rart.get("files") if isinstance(rart, dict) else None
        rinputs = rart.get("inputs") if isinstance(rart, dict) else None
        require(isinstance(rart, dict) and rart.get("key") == rkey and isinstance(rfiles, dict)
                and "runtime.o" in rfiles
                and "libmlf_runtime_core.a" not in rfiles
                and "libmlf_runtime_sys.a" not in rfiles,
                f"{stage_name} invalid runtime object artifact.json: {rkey}")
        check_runtime_base_inputs(rinputs, f"{stage_name} runtime object artifact.json inputs mismatch ({rkey})")
        rt_obj = require_regular_file(rdir / "runtime.o", f"{stage_name} runtime {rkey}/runtime.o")
        rt_data = rt_obj.read_bytes()
        arm64_audit.validate_coff64_structure(f"{stage_name} runtime {rkey}/runtime.o", rt_data, strict_ncg=False)
        rt_sha = hashlib.sha256(rt_data).hexdigest()
        require(rt_sha == rfiles["runtime.o"], f"{stage_name} runtime.o digest mismatch: {rkey}")
        rt_cmd_matches = []
        for idx, cmd in enumerate(commands):
            argv = cmd["argv"]
            if argv.count("-o") != 1 or len(argv) < 5 or argv[-2] != "-o":
                continue
            try:
                out_parts, _ = _map_under_cache(argv[-1], reported_cache_norm, cache_dir, f"{stage_name} runtime -o")
            except ValueError:
                continue
            if len(out_parts) == 2 and out_parts[1] == "runtime.o" and (
                out_parts[0] == rkey or out_parts[0].startswith(rkey + ".work-")
            ):
                rt_cmd_matches.append((idx, argv, out_parts[0]))
        require(len(rt_cmd_matches) == 1,
                f"{stage_name} expected unique Clang runtime compile command for {rkey}, got {len(rt_cmd_matches)}")
        _rt_idx, rt_argv, rt_out_dir = rt_cmd_matches[0]
        require(_norm_path(rt_argv[0], f"{stage_name} runtime argv[0]") == clang_norm,
                f"{stage_name} runtime compile argv[0] mismatch: {rt_argv[0]!r}")
        fp = 1 + len(expected_rt_flags)
        require(rt_argv[1:fp] == expected_rt_flags,
                f"{stage_name} runtime compile flags mismatch: {rt_argv[1:fp]!r} != {expected_rt_flags!r}")
        tail = rt_argv[fp:-2]
        if len(tail) == 2 and tail[0] == "-c":
            require(_norm_path(tail[1], f"{stage_name} runtime source") == runtime_norm,
                    f"{stage_name} runtime compile source mismatch: {tail[1]!r}")
        elif len(tail) == 7 and tail[:3] == ["-MD", "-MT", "runtime.o"] and tail[3] == "-MF" and tail[5] == "-c":
            dep_parts, _ = _map_under_cache(tail[4], reported_cache_norm, cache_dir, f"{stage_name} runtime -MF")
            require(dep_parts == (rt_out_dir, "runtime.d"),
                    f"{stage_name} runtime compile -MF path mismatch: {dep_parts!r}")
            require(_norm_path(tail[6], f"{stage_name} runtime source") == runtime_norm,
                    f"{stage_name} runtime compile source mismatch: {tail[6]!r}")
        else:
            raise ValueError(f"{stage_name} unexpected runtime compile argv tail: {tail!r}")
        runtime_by_obj_sha[rt_sha] = (rkey, [_norm_path(f"{reported_cache_norm}/{rkey}/runtime.o", f"{stage_name} runtime.o")])

    runtime_by_archives = {}
    for rkey in sorted(runtime_archive_builds):
        rdir = require_real_dir(cache_dir / rkey, f"{stage_name} runtime archives {rkey}")
        rart = read_json(require_regular_file(rdir / "artifact.json", f"{stage_name} runtime archives {rkey}/artifact.json"))
        rfiles = rart.get("files") if isinstance(rart, dict) else None
        rinputs = rart.get("inputs") if isinstance(rart, dict) else None
        require(isinstance(rart, dict) and rart.get("key") == rkey and isinstance(rfiles, dict)
                and set(rfiles) == {"libmlf_runtime_core.a", "libmlf_runtime_sys.a", "runtime-libs.json"},
                f"{stage_name} invalid runtime archives artifact.json: {rkey}")
        check_runtime_base_inputs(rinputs, f"{stage_name} runtime archives artifact.json inputs mismatch ({rkey})")
        require(rinputs.get("runtime-libs-format") == "MLF-RUNTIME-LIBS-2",
                f"{stage_name} runtime archives format mismatch: {rinputs.get('runtime-libs-format')!r}")
        core_in = check_hex64(rinputs.get("runtime-libs-core-sha256"), f"{stage_name} runtime-libs-core-sha256")
        sys_in = check_hex64(rinputs.get("runtime-libs-sys-sha256"), f"{stage_name} runtime-libs-sys-sha256")
        rt_fp = check_hex64(rinputs.get("runtime-libs-fingerprint"), f"{stage_name} runtime-libs-fingerprint")
        require(core_in == rfiles["libmlf_runtime_core.a"] and sys_in == rfiles["libmlf_runtime_sys.a"],
                f"{stage_name} runtime archives stamp inputs mismatch files: {rkey}")
        manifest_path = require_regular_file(rdir / "runtime-libs.json", f"{stage_name} {rkey}/runtime-libs.json")
        require(sha256_file(manifest_path) == rfiles["runtime-libs.json"],
                f"{stage_name} runtime-libs.json digest mismatch: {rkey}")
        rt_manifest = read_json(manifest_path)
        require(isinstance(rt_manifest, dict)
                and rt_manifest.get("format") == "MLF-RUNTIME-LIBS-2"
                and rt_manifest.get("input_fingerprint") == rt_fp
                and rt_manifest.get("runtime_abi") == expected_runtime_abi
                and isinstance(rt_manifest.get("core"), dict) and rt_manifest["core"].get("sha256") == core_in
                and isinstance(rt_manifest.get("sys"), dict) and rt_manifest["sys"].get("sha256") == sys_in,
                f"{stage_name} runtime-libs.json metadata mismatch: {rkey}")
        core_path = require_regular_file(rdir / "libmlf_runtime_core.a", f"{stage_name} {rkey}/libmlf_runtime_core.a")
        sys_path = require_regular_file(rdir / "libmlf_runtime_sys.a", f"{stage_name} {rkey}/libmlf_runtime_sys.a")
        core_sha = sha256_file(core_path)
        sys_sha = sha256_file(sys_path)
        require(core_sha == core_in and sys_sha == sys_in,
                f"{stage_name} runtime archives digest mismatch: {rkey}")
        core_norm = _norm_path(f"{reported_cache_norm}/{rkey}/libmlf_runtime_core.a", f"{stage_name} core archive")
        sys_norm = _norm_path(f"{reported_cache_norm}/{rkey}/libmlf_runtime_sys.a", f"{stage_name} sys archive")
        runtime_by_archives[(core_sha, sys_sha)] = (rkey, [core_norm, sys_norm, core_norm])

    codegen_rows = report.get("codegen")
    require(isinstance(codegen_rows, list) and bool(codegen_rows),
            f"{stage_name} build-report missing non-empty codegen rows")
    lib_codegen_by_key = {}
    lib_key_by_crate_id = {}
    root_codegen_by_crate_id = {}
    seen_root_keys = set()
    for idx, row in enumerate(codegen_rows):
        require(isinstance(row, dict), f"{stage_name} invalid codegen row {idx}")
        require(row.get("backend") == "mlf-ncg", f"{stage_name} codegen row {idx} backend != mlf-ncg")
        crate_id = row.get("crate_id")
        require(isinstance(crate_id, str) and bool(crate_id), f"{stage_name} codegen[{idx}] missing crate_id")
        kind = row.get("kind")
        require(kind in ("object", "library-object"), f"{stage_name} codegen[{idx}] invalid kind: {kind!r}")
        require(row.get("cached") is False, f"{stage_name} codegen[{idx}] was reused")
        producer = row.get("producer")
        require(isinstance(producer, dict) and producer.get("sha256") == expected_compiler_sha,
                f"{stage_name} codegen[{idx}] producer SHA-256 mismatch")
        cg = row.get("codegen")
        require(isinstance(cg, dict), f"{stage_name} codegen[{idx}] missing codegen format object")
        for field in ("backend", "codegen_id", "target", "cpu", "layout"):
            require(cg.get(field) == WIN64_FORMAT[field],
                    f"{stage_name} codegen[{idx}] {field} mismatch: expected={WIN64_FORMAT[field]!r} got={cg.get(field)!r}")
        require(row.get("runtime_abi") == expected_runtime_abi
                and row.get("export_abi") == expected_export_abi
                and row.get("data_layout") == expected_data_layout,
                f"{stage_name} codegen[{idx}] ABI/layout differs from native-crate-target")
        for digest_field in ("exports_sha256", "imports_sha256", "constructor_tags_sha256"):
            check_hex64(row.get(digest_field), f"{stage_name} codegen[{idx}].{digest_field}")
        key = check_hex64(row.get("key"), f"{stage_name} codegen[{idx}].key")
        obj_info = row.get("object")
        require(isinstance(obj_info, dict), f"{stage_name} codegen[{idx}] missing object record")
        obj_raw = obj_info.get("path")
        obj_sha_expected = check_hex64(obj_info.get("sha256"), f"{stage_name} codegen[{idx}].object.sha256")
        expected_base = "program.o" if kind == "object" else "unit.o"
        rel_parts, obj_file = _map_under_cache(obj_raw, reported_cache_norm, cache_dir, f"{stage_name} codegen[{idx}].object.path")
        require(rel_parts == (key, expected_base),
                f"{stage_name} codegen[{idx}] object path mismatch: {rel_parts!r} != {(key, expected_base)!r}")
        actual_sha, _, _ = check_coff_file(obj_file, f"{stage_name} codegen[{idx}]")
        require(actual_sha == obj_sha_expected, f"{stage_name} codegen[{idx}] digest mismatch")
        if kind == "library-object":
            require(key in native_lib_builds, f"{stage_name} library-object missing from builds: {key}")
            require(key not in lib_codegen_by_key, f"{stage_name} duplicate library-object key: {key}")
            require(crate_id not in lib_key_by_crate_id, f"{stage_name} duplicate library crate_id: {crate_id}")
            lib_codegen_by_key[key] = row
            lib_key_by_crate_id[crate_id] = key
        else:
            require(key in emit_builds, f"{stage_name} root object missing from MLF object emission builds: {key}")
            require(key not in seen_root_keys, f"{stage_name} duplicate root object key: {key}")
            require(crate_id not in root_codegen_by_crate_id, f"{stage_name} duplicate root crate_id: {crate_id}")
            seen_root_keys.add(key)
            root_codegen_by_crate_id[crate_id] = row
    require(set(lib_codegen_by_key) == native_lib_builds,
            f"{stage_name} native crate library builds mismatch codegen rows: {sorted(native_lib_builds)} != {sorted(lib_codegen_by_key)}")

    def verify_library_dir(lib_key, dep_name, dep_id, dep_sha, contract_sha):
        cg_row = lib_codegen_by_key.get(lib_key)
        require(cg_row is not None
                and cg_row.get("crate_id") == dep_name
                and cg_row["object"]["sha256"] == dep_sha
                and cg_row.get("cached") is False,
                f"{stage_name} native library missing matching codegen row: {lib_key}")
        dep_dir = require_real_dir(cache_dir / lib_key, f"{stage_name} native dep dir {lib_key}")
        require(not os.path.lexists(dep_dir / "library.ll"),
                f"forbidden library.ll in {stage_name} native dependency {lib_key}")
        lib_art = read_json(require_regular_file(dep_dir / "artifact.json", f"{stage_name} dep {lib_key}/artifact.json"))
        lib_files = lib_art.get("files") if isinstance(lib_art, dict) else None
        require(isinstance(lib_art, dict) and lib_art.get("key") == lib_key and isinstance(lib_files, dict)
                and {"unit.o", "contract.json", "native.json"} <= set(lib_files)
                and "library.ll" not in lib_files
                and lib_files["unit.o"] == dep_sha
                and lib_files["contract.json"] == contract_sha,
                f"{stage_name} native library artifact.json mismatch: {lib_key}")
        contract = read_json(require_regular_file(dep_dir / "contract.json", f"{stage_name} dep {lib_key}/contract.json"))
        require(sha256_file(dep_dir / "contract.json") == contract_sha
                and isinstance(contract, dict)
                and contract.get("format") == "MLF-NATIVE-CRATE-1"
                and contract.get("status") == "eligible"
                and contract.get("crate_id") == dep_name
                and contract.get("identity") == dep_id
                and contract.get("runtime_abi") == expected_runtime_abi
                and contract.get("export_abi") == expected_export_abi,
                f"{stage_name} native library contract.json mismatch: {lib_key}")
        native_rec = read_json(require_regular_file(dep_dir / "native.json", f"{stage_name} dep {lib_key}/native.json"))
        native_inputs = native_rec.get("inputs") if isinstance(native_rec, dict) else None
        require(sha256_file(dep_dir / "native.json") == lib_files["native.json"]
                and isinstance(native_rec, dict)
                and native_rec.get("format") == "MLF-NATIVE-ARTIFACT-1"
                and native_rec.get("status") == "eligible"
                and native_rec.get("crate_id") == dep_name
                and native_rec.get("identity") == dep_id
                and native_rec.get("contract_sha256") == contract_sha
                and native_rec.get("sha256") == dep_sha
                and isinstance(native_inputs, dict)
                and native_inputs.get("crate_id") == dep_name
                and native_inputs.get("target") == target_meta
                and native_inputs.get("codegen") == WIN64_FORMAT,
                f"{stage_name} native library native.json mismatch: {lib_key}")
        lib_inputs = lib_art.get("inputs")
        require(isinstance(lib_inputs, dict) and lib_inputs == native_inputs,
                f"{stage_name} library artifact.json inputs mismatch: {lib_key}")
        actual_dep_sha, _, _ = check_coff_file(dep_dir / "unit.o", f"{stage_name} dep {lib_key}/unit.o")
        require(actual_dep_sha == dep_sha, f"{stage_name} native dependency digest mismatch: {lib_key}")

    pending_pubs = report.get("pending-publications")
    require(isinstance(pending_pubs, list), f"{stage_name} build-report missing pending-publications list")

    verified_libs = {}
    emit_keys = {}
    link_keys = {}
    outputs = {}
    root_versions = set()
    used_link_keys = set()
    used_link_cmds = set()
    for tool in ("emlf", "mlfpkg"):
        matches = [r for r in builds if r.get("kind") == f"executable mlf-compiler:{tool}"]
        require(len(matches) == 1, f"{stage_name} missing unique {tool} build")
        key = check_hex64(matches[0].get("key"), f"{stage_name} {tool} key")
        require(matches[0].get("cached") is False, f"{stage_name} {tool} build was reused")
        tool_cache = require_real_dir(cache_dir / key, f"{stage_name}/{tool} cache")
        require(not os.path.lexists(tool_cache / "program.ll"),
                f"forbidden program.ll in {stage_name}/{tool} cache")
        artifact = read_json(require_regular_file(tool_cache / "artifact.json", f"{stage_name}/{tool}/artifact.json"))
        files = artifact.get("files") if isinstance(artifact, dict) else None
        inputs = artifact.get("inputs") if isinstance(artifact, dict) else None
        require(isinstance(artifact, dict) and artifact.get("key") == key
                and isinstance(files, dict) and isinstance(inputs, dict),
                f"{stage_name}/{tool} invalid artifact.json")
        require({"program.o", "program.exe", "native-dependencies.json"} <= set(files)
                and "program.ll" not in files,
                f"{stage_name}/{tool} artifact inventory invalid")
        obj_sha, obj_bytes, _ = check_coff_file(tool_cache / "program.o", f"{stage_name}/{tool}/program.o")
        require(obj_sha == files["program.o"], f"{stage_name}/{tool} program.o digest mismatch")
        exe_cache = require_regular_file(tool_cache / "program.exe", f"{stage_name}/{tool}/program.exe")
        exe_bin = require_regular_file(sdir / f"bin/{tool}.exe", f"{stage_name}/bin/{tool}.exe")
        exe_sha = sha256_file(exe_cache)
        require(exe_sha == files["program.exe"] and exe_sha == sha256_file(exe_bin),
                f"{stage_name}/{tool} program.exe digest mismatch")

        pub_matches = [p for p in pending_pubs if isinstance(p, dict) and p.get("name") == tool]
        require(len(pub_matches) == 1, f"{stage_name}/{tool} missing unique pending-publications entry")
        pub = pub_matches[0]
        require(pub.get("key") == key, f"{stage_name}/{tool} pending-publication key mismatch")
        pub_parts, _ = _map_under_cache(pub.get("artifact"), reported_cache_norm, cache_dir, f"{stage_name}/{tool} publication artifact")
        require(pub_parts == (key,), f"{stage_name}/{tool} pending-publication artifact path mismatch: {pub_parts!r}")
        pub_bin_parts, _ = _map_under_cache(pub.get("binary"), reported_cache_norm, cache_dir, f"{stage_name}/{tool} publication binary")
        require(pub_bin_parts == (key, "program.exe"),
                f"{stage_name}/{tool} pending-publication binary mismatch: {pub_bin_parts!r}")
        require(pub.get("files") == files,
                f"{stage_name}/{tool} pending-publication files mismatch")

        deps_path = require_regular_file(tool_cache / "native-dependencies.json",
                                         f"{stage_name}/{tool}/native-dependencies.json")
        deps_sha = sha256_file(deps_path)
        require(deps_sha == files["native-dependencies.json"],
                f"{stage_name}/{tool} native-dependencies.json digest mismatch")
        require("llvm" not in inputs
                and inputs.get("program-object") == obj_sha
                and inputs.get("binary") == exe_sha
                and inputs.get("native-dependencies") == deps_sha,
                f"{stage_name}/{tool} artifact inputs mismatch")

        crate_re = re.compile(rf"^mlf-compiler/(\d+\.\d+\.\d+)/target-{re.escape(tool)}$")
        root_matches = [
            (crate_re.fullmatch(cid).group(1), row)
            for cid, row in root_codegen_by_crate_id.items()
            if crate_re.fullmatch(cid)
        ]
        require(len(root_matches) == 1,
                f"{stage_name}/{tool} expected unique root codegen row for mlf-compiler/*/target-{tool}, got {len(root_matches)}")
        root_ver, root_cg = root_matches[0]
        root_versions.add(root_ver)
        emit_key = root_cg["key"]
        require(emit_key != key, f"{stage_name}/{tool} emit_key must be distinct from executable key")
        require(root_cg["object"]["sha256"] == obj_sha,
                f"{stage_name}/{tool} root codegen object digest != executable program.o")
        emit_obj_norm = _norm_path(root_cg["object"]["path"], f"{stage_name}/{tool} emit object path")
        em_parts, _ = _map_under_cache(root_cg.get("emission_path"), reported_cache_norm, cache_dir, f"{stage_name}/{tool} emission_path")
        require(em_parts == (emit_key,), f"{stage_name}/{tool} emission_path mismatch: {em_parts!r}")
        qr_parts, _ = _map_under_cache(root_cg.get("query_report"), reported_cache_norm, cache_dir, f"{stage_name}/{tool} query_report")
        require(qr_parts == (emit_key, "codegen-query.json"), f"{stage_name}/{tool} query_report mismatch: {qr_parts!r}")
        nr_parts, _ = _map_under_cache(root_cg.get("native_report"), reported_cache_norm, cache_dir, f"{stage_name}/{tool} native_report")
        require(nr_parts == (emit_key, "native-dependencies.json"), f"{stage_name}/{tool} native_report mismatch: {nr_parts!r}")

        emit_dir = require_real_dir(cache_dir / emit_key, f"{stage_name}/{tool} emit cache")
        emit_art = read_json(require_regular_file(emit_dir / "artifact.json", f"{stage_name}/{tool} emit artifact.json"))
        emit_files = emit_art.get("files") if isinstance(emit_art, dict) else None
        emit_inputs = emit_art.get("inputs") if isinstance(emit_art, dict) else None
        require(isinstance(emit_art, dict) and emit_art.get("key") == emit_key
                and isinstance(emit_files, dict) and isinstance(emit_inputs, dict)
                and emit_files.get("program.o") == obj_sha
                and "program.ll" not in emit_files
                and emit_files.get("native-dependencies.json") == deps_sha
                and "codegen-query.json" in emit_files
                and sha256_file(require_regular_file(emit_dir / "native-dependencies.json", f"{stage_name}/{tool} emit native-dependencies.json")) == deps_sha
                and emit_inputs.get("codegen") == WIN64_FORMAT
                and emit_inputs.get("object-target") == target_meta
                and isinstance(emit_inputs.get("compiler"), dict)
                and emit_inputs["compiler"].get("sha256") == expected_compiler_sha,
                f"{stage_name}/{tool} emit artifact.json mismatch")
        qpath = require_regular_file(emit_dir / "codegen-query.json", f"{stage_name}/{tool} codegen-query.json")
        require(sha256_file(qpath) == emit_files["codegen-query.json"],
                f"{stage_name}/{tool} codegen-query.json digest mismatch")
        qdoc = read_json(qpath)
        require(isinstance(qdoc, dict)
                and qdoc.get("backend") == "mlf-ncg"
                and qdoc.get("object_sha256") == obj_sha
                and qdoc.get("input_reused") is False
                and qdoc.get("optimized_reused") is False,
                f"{stage_name}/{tool} codegen-query.json invalid or reused")
        queries = root_cg.get("queries")
        require(isinstance(queries, dict), f"{stage_name}/{tool} missing or invalid codegen queries")
        require(queries.get("outer_cached") is False
                and queries.get("cache_source") in ("retained-root", "native-crates"),
                f"{stage_name}/{tool} invalid or reused report queries metadata")
        report_common_keys = set(queries.keys()) - {"outer_cached", "cache_source"}
        require(report_common_keys == set(qdoc.keys())
                and all(queries.get(k) == v for k, v in qdoc.items()),
                f"{stage_name}/{tool} report queries mismatch disk codegen-query.json")

        deps = read_json(deps_path)
        require(isinstance(deps, dict), f"{stage_name}/{tool} invalid native-dependencies.json")
        dep_objects = deps.get("objects")
        dep_modes = deps.get("dependency_modes")
        require(isinstance(dep_objects, list) and bool(dep_objects),
                f"{stage_name}/{tool} native-dependencies objects must be non-empty")
        require(isinstance(dep_modes, list) and bool(dep_modes),
                f"{stage_name}/{tool} native-dependencies dependency_modes must be non-empty")

        native_mode_deps = set()
        unused_mode_deps = set()
        seen_mode_deps = set()
        for entry in dep_modes:
            require(isinstance(entry, dict), f"{stage_name}/{tool} invalid dependency_modes row")
            dep_name = entry.get("dependency")
            mode = entry.get("mode")
            reason = entry.get("reason")
            require(isinstance(dep_name, str) and bool(dep_name) and dep_name not in seen_mode_deps,
                    f"{stage_name}/{tool} duplicate or invalid dependency_modes entry: {entry!r}")
            require(isinstance(reason, str) and bool(reason),
                    f"{stage_name}/{tool} missing dependency_modes reason for {dep_name}")
            seen_mode_deps.add(dep_name)
            if mode == "ir":
                require(dep_name.startswith("mlf:builtin-"),
                        f"{stage_name}/{tool} forbidden non-builtin IR dependency: {dep_name}")
            elif mode == "native":
                native_mode_deps.add(dep_name)
            elif mode == "unused":
                unused_mode_deps.add(dep_name)
            else:
                raise ValueError(f"{stage_name}/{tool} unexpected dependency mode {mode!r} for {dep_name}")

        listed_dep_names = set()
        expected_link_lib_paths_ordered = []
        for row in dep_objects:
            require(isinstance(row, dict), f"{stage_name}/{tool} invalid native dependency entry")
            dep_name = row.get("dependency")
            dep_id = check_hex64(row.get("identity"), f"{stage_name}/{tool} native dep identity")
            raw_obj = row.get("path")
            dep_sha = check_hex64(row.get("sha256"), f"{stage_name}/{tool} native dep sha256")
            contract_sha = check_hex64(row.get("contract_sha256"), f"{stage_name}/{tool} native dep contract_sha256")
            require(isinstance(dep_name, str) and bool(dep_name) and dep_name not in listed_dep_names,
                    f"{stage_name}/{tool} duplicate or invalid native dependency name: {dep_name!r}")
            listed_dep_names.add(dep_name)
            rel_parts, _dep_obj = _map_under_cache(raw_obj, reported_cache_norm, cache_dir, f"{stage_name}/{tool} native dep path")
            require(len(rel_parts) == 2 and HEX64.fullmatch(rel_parts[0]) and rel_parts[1] == "unit.o",
                    f"{stage_name}/{tool} unexpected native dependency path: {raw_obj}")
            lib_key = rel_parts[0]
            verify_library_dir(lib_key, dep_name, dep_id, dep_sha, contract_sha)
            expected_link_lib_paths_ordered.append(_norm_path(raw_obj, f"{stage_name} native dep path"))
            verified_libs[lib_key] = {
                "dependency": dep_name,
                "identity": dep_id,
                "key": lib_key,
                "sha256": dep_sha,
                "contract_sha256": contract_sha,
            }

        require(native_mode_deps == listed_dep_names,
                f"{stage_name}/{tool} dependency_modes native set {sorted(native_mode_deps)} != objects {sorted(listed_dep_names)}")
        require(unused_mode_deps.isdisjoint(native_mode_deps),
                f"{stage_name}/{tool} overlapping unused and native dependency modes")
        for cid in native_mode_deps | unused_mode_deps:
            if not cid.startswith("mlf:builtin-"):
                require(cid in lib_key_by_crate_id,
                        f"{stage_name}/{tool} dependency {cid} missing from scheduled libraries")

        matching_links = []
        for lkey in native_link_builds:
            lart_path = cache_dir / lkey / "artifact.json"
            if not lart_path.is_file():
                continue
            lart = read_json(lart_path)
            lfiles = lart.get("files") if isinstance(lart, dict) else None
            linputs = lart.get("inputs") if isinstance(lart, dict) else None
            if (isinstance(lart, dict) and lart.get("key") == lkey
                    and isinstance(lfiles, dict) and lfiles.get("program.exe") == exe_sha
                    and isinstance(linputs, dict) and linputs.get("program-object") == obj_sha):
                matching_links.append((lkey, lart, linputs))
        require(len(matching_links) == 1,
                f"{stage_name}/{tool} expected unique native link artifact, got {len(matching_links)}")
        link_key, _lart, linputs = matching_links[0]
        require(link_key != key and link_key != emit_key and link_key not in used_link_keys,
                f"{stage_name}/{tool} link_key must be distinct: {link_key}")
        used_link_keys.add(link_key)
        require("llvm-object" not in linputs,
                f"{stage_name}/{tool} native link artifact contains forbidden llvm-object")
        require(linputs.get("clang") == tc["clang"],
                f"{stage_name}/{tool} native link inputs.clang mismatch")
        require(linputs.get("gmp") == tc["gmp"],
                f"{stage_name}/{tool} native link inputs.gmp mismatch")
        require(linputs.get("flags") == expected_link_flags,
                f"{stage_name}/{tool} native link inputs.flags mismatch: {linputs.get('flags')!r} != {expected_link_flags!r}")
        require(linputs.get("native-crates") == dep_objects,
                f"{stage_name}/{tool} native link inputs.native-crates differs from native-dependencies.json")
        link_exe = require_regular_file(cache_dir / link_key / "program.exe", f"{stage_name}/{tool} link program.exe")
        require(sha256_file(link_exe) == exe_sha,
                f"{stage_name}/{tool} cache/{link_key}/program.exe digest mismatch")

        has_rt_obj = "runtime-object" in linputs
        has_rt_arch = "runtime-archives" in linputs
        require(has_rt_obj != has_rt_arch,
                f"{stage_name}/{tool} native link must specify exactly one of runtime-object or runtime-archives")
        if has_rt_obj:
            rt_entry = runtime_by_obj_sha.get(linputs["runtime-object"])
            require(rt_entry is not None,
                    f"{stage_name}/{tool} native link runtime-object not found in verified runtime builds")
            expected_runtime_items_ordered = rt_entry[1]
        else:
            arch_in = linputs["runtime-archives"]
            require(isinstance(arch_in, dict), f"{stage_name}/{tool} invalid runtime-archives link input")
            rt_entry = runtime_by_archives.get((arch_in.get("core"), arch_in.get("sys")))
            require(rt_entry is not None,
                    f"{stage_name}/{tool} native link runtime-archives not found in verified runtime builds")
            expected_runtime_items_ordered = rt_entry[1]

        expected_obj_seq = [emit_obj_norm, *expected_link_lib_paths_ordered, *expected_runtime_items_ordered]
        link_cmd_matches = []
        for idx, cmd in enumerate(commands):
            argv = cmd["argv"]
            if argv.count("-o") != 1 or len(argv) < 4 or argv[-2] != "-o":
                continue
            try:
                out_parts, _ = _map_under_cache(argv[-1], reported_cache_norm, cache_dir, f"{stage_name} link -o")
            except ValueError:
                continue
            if len(out_parts) == 2 and out_parts[1] == "program.exe" and (
                out_parts[0] == link_key or out_parts[0].startswith(link_key + ".work-")
            ):
                link_cmd_matches.append((idx, cmd))
        require(len(link_cmd_matches) == 1,
                f"{stage_name}/{tool} expected unique Clang link command for {link_key}, got {len(link_cmd_matches)}")
        cmd_idx, link_cmd = link_cmd_matches[0]
        require(cmd_idx not in used_link_cmds, f"{stage_name}/{tool} reused link command[{cmd_idx}]")
        used_link_cmds.add(cmd_idx)
        link_argv = link_cmd["argv"]
        require(_norm_path(link_argv[0], f"{stage_name}/{tool} link argv[0]") == clang_norm,
                f"{stage_name}/{tool} link argv[0] mismatch: {link_argv[0]!r} != {str(clang_path)!r}")
        p0 = 1 + len(expected_link_prefix)
        p1 = p0 + len(expected_obj_seq)
        p2 = p1 + len(expected_link_trailing)
        require(len(link_argv) == p2 + 2
                and link_argv[1:p0] == expected_link_prefix
                and [_norm_path(tok, f"{stage_name}/{tool} link input") for tok in link_argv[p0:p1]] == expected_obj_seq
                and link_argv[p1:p2] == expected_link_trailing,
                f"{stage_name}/{tool} link argv mismatch: {link_argv!r}")

        emit_keys[tool] = emit_key
        link_keys[tool] = link_key
        outputs[tool] = {
            "key": key,
            "emit_key": emit_key,
            "link_key": link_key,
            "object_sha256": obj_sha,
            "object_bytes": obj_bytes,
            "binary_sha256": exe_sha,
            "native_dependencies": len(dep_objects),
        }

    require(len(root_versions) == 1, f"{stage_name} emlf and mlfpkg version mismatch: {sorted(root_versions)}")

    # Verify the union of non-builtin native/unused deps across all built executables equals scheduled libraries.
    union_scheduled = set()
    for ekind, ekey in all_exec_builds:
        edep_path = cache_dir / ekey / "native-dependencies.json"
        if not edep_path.is_file():
            continue
        edoc = read_json(edep_path)
        for entry in edoc.get("dependency_modes", []):
            if isinstance(entry, dict) and entry.get("mode") in ("native", "unused"):
                dep_name = entry.get("dependency")
                if isinstance(dep_name, str) and dep_name and not dep_name.startswith("mlf:builtin-"):
                    union_scheduled.add(dep_name)
    require(union_scheduled == set(lib_key_by_crate_id),
            f"{stage_name} scheduled library mismatch: deps={sorted(union_scheduled)} != codegen={sorted(lib_key_by_crate_id)}")

    # Validate any remaining scheduled library not directly linked by emlf/mlfpkg.
    for lib_key, cg_row in sorted(lib_codegen_by_key.items()):
        if lib_key in verified_libs:
            continue
        dep_dir = require_real_dir(cache_dir / lib_key, f"{stage_name} library {lib_key}")
        lib_art = read_json(require_regular_file(dep_dir / "artifact.json", f"{stage_name} lib {lib_key}/artifact.json"))
        lib_files = lib_art.get("files") if isinstance(lib_art, dict) else None
        require(isinstance(lib_art, dict) and lib_art.get("key") == lib_key and isinstance(lib_files, dict)
                and {"unit.o", "contract.json", "native.json"} <= set(lib_files)
                and "library.ll" not in lib_files,
                f"{stage_name} library artifact.json mismatch: {lib_key}")
        contract = read_json(require_regular_file(dep_dir / "contract.json", f"{stage_name} lib {lib_key}/contract.json"))
        verify_library_dir(
            lib_key,
            cg_row["crate_id"],
            check_hex64(contract.get("identity"), f"{stage_name} lib {lib_key} contract.identity"),
            lib_files["unit.o"],
            lib_files["contract.json"],
        )

    outputs["cache_directory"] = str(cache_dir)
    outputs["libraries"] = sorted(verified_libs.values(), key=lambda r: (r["dependency"], r["key"]))
    outputs["emit_keys"] = emit_keys
    outputs["link_keys"] = link_keys
    return outputs


def audit_stages(
    windows_native_dir,
    *,
    seed_dir,
    expected_commit,
    expected_manifest_sha256,
    expected_producer_emlf_sha256,
    clang_path,
    runtime_path,
    output_path,
):
    check_hex40(expected_commit, "--expected-commit")
    check_hex64(expected_manifest_sha256, "--expected-manifest-sha256")
    check_hex64(expected_producer_emlf_sha256, "--expected-producer-emlf-sha256")
    win = require_real_dir(windows_native_dir, "windows-native directory")
    seed_in = require_real_dir(seed_dir, "seed directory")
    clang_resolved = require_regular_file(clang_path, "clang").resolve(strict=True)
    clang_sha = sha256_file(clang_resolved)
    runtime_resolved = require_regular_file(runtime_path, "runtime").resolve(strict=True)
    runtime_sha = sha256_file(runtime_resolved)

    manifest_bytes = require_regular_file(seed_in / "manifest.json", "seed/manifest.json").read_bytes()
    require(hashlib.sha256(manifest_bytes).hexdigest() == expected_manifest_sha256,
            "seed/manifest.json digest mismatch")
    manifest = json.loads(manifest_bytes.decode("utf-8"))
    require(isinstance(manifest, dict) and manifest.get("format") == SEED_FORMAT,
            "invalid seed manifest format")
    require(manifest.get("target") == WIN64_TARGET
            and manifest.get("source_commit") == expected_commit
            and manifest.get("producer_emlf_sha256") == expected_producer_emlf_sha256,
            "seed manifest provenance mismatch")
    for field in ("codegen_id", "cpu", "layout"):
        require(manifest.get(field) == WIN64_FORMAT[field], f"seed manifest {field} mismatch")
    sums_bytes = require_regular_file(seed_in / "SHA256SUMS", "seed/SHA256SUMS").read_bytes()
    require(require_regular_file(win / "seed/COFF-MANIFEST.json", "COFF-MANIFEST.json").read_bytes() == manifest_bytes,
            "copied COFF-MANIFEST.json differs from seed manifest.json")
    require(require_regular_file(win / "seed/COFF-SHA256SUMS", "COFF-SHA256SUMS").read_bytes() == sums_bytes,
            "copied COFF-SHA256SUMS differs from seed SHA256SUMS")

    seed_prov = read_json(require_regular_file(win / "seed/seed-provenance.json", "seed-provenance.json"))
    require(isinstance(seed_prov, dict) and seed_prov.get("format") == PROVENANCE_FORMAT,
            "invalid seed-provenance.json format")
    require(seed_prov.get("backend") == "mlf-ncg", "seed-provenance backend != mlf-ncg")
    require(seed_prov.get("source_commit") == expected_commit, "seed-provenance source_commit mismatch")
    require(seed_prov.get("manifest_sha256") == expected_manifest_sha256, "seed-provenance manifest_sha256 mismatch")
    require(seed_prov.get("producer_emlf_sha256") == expected_producer_emlf_sha256,
            "seed-provenance producer_emlf_sha256 mismatch")
    require(seed_prov.get("build_runner_protocol") == 1, "seed-provenance build_runner_protocol != 1")
    require(seed_prov.get("clang_sha256") == clang_sha, "seed-provenance clang_sha256 mismatch")
    require(seed_prov.get("runtime_sha256") == runtime_sha, "seed-provenance runtime_sha256 mismatch")
    require(seed_prov.get("build_runner_sha256") == sha256_file(
        require_regular_file(win / "seed/bin/mlf-build-runner.exe", "seed/bin/mlf-build-runner.exe")
    ), "seed build runner digest mismatch")
    manifest_objs = manifest.get("objects")
    require(isinstance(manifest_objs, dict) and set(manifest_objs) == {"emlf.obj", "mlfpkg.obj"},
            "seed manifest objects inventory mismatch")
    for tool in ("emlf", "mlfpkg"):
        actual_obj_sha, actual_obj_bytes, _ = check_coff_file(seed_in / f"{tool}.obj", f"seed/{tool}.obj")
        locked = manifest_objs[f"{tool}.obj"]
        require(isinstance(locked, dict) and locked.get("sha256") == actual_obj_sha
                and locked.get("bytes") == actual_obj_bytes,
                f"seed {tool}.obj differs from locked manifest.json")
        require(seed_prov.get("objects", {}).get(tool) == actual_obj_sha,
                f"seed-provenance {tool} object digest mismatch")
        actual_exe_sha = sha256_file(require_regular_file(win / f"seed/bin/{tool}.exe", f"seed/bin/{tool}.exe"))
        require(seed_prov.get("executables", {}).get(tool) == actual_exe_sha,
                f"seed-provenance {tool} executable digest mismatch")

    mgr_dir = require_real_dir(win / "manager-bootstrap", "manager-bootstrap")
    mgr = read_json(require_regular_file(mgr_dir / "bootstrap.json", "manager-bootstrap/bootstrap.json"))
    require(isinstance(mgr, dict) and mgr.get("complete") is True and mgr.get("backend") == "mlf-ncg",
            "incomplete or non-mlf-ncg manager bootstrap")
    require(mgr.get("build_runner_protocol") == 1, "manager-bootstrap build_runner_protocol != 1")
    require(mgr.get("compiler_sha256") == seed_prov["executables"]["emlf"],
            "manager-bootstrap did not use seed emlf.exe")
    require(mgr.get("seed_manager_sha256") == seed_prov["executables"]["mlfpkg"],
            "manager-bootstrap did not use seed mlfpkg.exe")
    mgr_exe_sha = sha256_file(require_regular_file(mgr_dir / "bin/mlfpkg.exe", "manager-bootstrap/bin/mlfpkg.exe"))
    require(mgr.get("manager_sha256") == mgr_exe_sha, "manager-bootstrap mlfpkg.exe digest mismatch")
    require(mgr.get("build_runner_sha256") == sha256_file(
        require_regular_file(mgr_dir / "bin/mlf-build-runner.exe", "manager-bootstrap/bin/mlf-build-runner.exe")
    ), "manager-bootstrap mlf-build-runner.exe digest mismatch")
    mgr_report_path = require_regular_file(mgr_dir / "build-report.json", "manager-bootstrap/build-report.json")
    mgr_report_sha = check_hex64(mgr.get("build_report_sha256"), "manager-bootstrap build_report_sha256")
    require(sha256_file(mgr_report_path) == mgr_report_sha,
            "manager-bootstrap build-report.json digest mismatch")
    mgr_report = read_json(mgr_report_path)
    require(isinstance(mgr_report, dict) and mgr_report.get("complete") is True
            and mgr_report.get("implementation") == "MLF",
            "incomplete or non-MLF manager-bootstrap/build-report.json")
    mgr_tc = mgr_report.get("toolchain")
    check_ncg_toolchain(mgr_tc, "manager-bootstrap/build-report.json toolchain")
    require(isinstance(mgr_tc.get("compiler"), dict)
            and mgr_tc["compiler"].get("sha256") == seed_prov["executables"]["emlf"],
            "manager-bootstrap build-report did not consume seed emlf.exe")
    require(isinstance(mgr_tc.get("manager"), dict)
            and mgr_tc["manager"].get("sha256") == seed_prov["executables"]["mlfpkg"],
            "manager-bootstrap build-report did not consume seed mlfpkg.exe")
    require(isinstance(mgr_tc.get("clang"), dict) and mgr_tc["clang"].get("sha256") == clang_sha,
            "manager-bootstrap build-report clang SHA-256 mismatch")
    mgr_pubs = [
        p for p in mgr_report.get("pending-publications", [])
        if isinstance(p, dict) and p.get("name") == "mlfpkg"
    ]
    require(len(mgr_pubs) == 1, "manager-bootstrap missing unique mlfpkg publication")
    mgr_pub_files = mgr_pubs[0].get("files")
    require(isinstance(mgr_pub_files, dict)
            and mgr_pub_files.get("program.exe") == mgr_exe_sha
            and "program.o" in mgr_pub_files
            and "program.ll" not in mgr_pub_files,
            "manager-bootstrap mlfpkg publication mismatch or contains program.ll")

    stage1 = _audit_stage(
        "stage1", win / "stage1",
        expected_compiler_sha=seed_prov["executables"]["emlf"],
        expected_manager_sha=mgr["manager_sha256"],
        clang_path=clang_resolved,
        clang_sha=clang_sha,
        runtime_path=runtime_resolved,
        runtime_sha=runtime_sha,
    )
    stage2 = _audit_stage(
        "stage2", win / "stage2",
        expected_compiler_sha=stage1["emlf"]["binary_sha256"],
        expected_manager_sha=stage1["mlfpkg"]["binary_sha256"],
        clang_path=clang_resolved,
        clang_sha=clang_sha,
        runtime_path=runtime_resolved,
        runtime_sha=runtime_sha,
    )
    for tool in ("emlf", "mlfpkg"):
        require(stage1[tool]["object_sha256"] == stage2[tool]["object_sha256"],
                f"S1 != S2 {tool} object SHA-256 mismatch")
        require(stage1[tool]["binary_sha256"] == stage2[tool]["binary_sha256"],
                f"S1 != S2 {tool} PE executable SHA-256 mismatch")

    audit_doc = {
        "format": AUDIT_FORMAT,
        "complete": True,
        "backend": "mlf-ncg",
        "target": WIN64_TARGET,
        "source_commit": expected_commit,
        "manifest_sha256": expected_manifest_sha256,
        "producer_emlf_sha256": expected_producer_emlf_sha256,
        "manager_build_report_sha256": mgr_report_sha,
        "stage1": stage1,
        "stage2": stage2,
        "fixed_point": {
            "emlf": {
                "object_sha256": stage2["emlf"]["object_sha256"],
                "binary_sha256": stage2["emlf"]["binary_sha256"],
            },
            "mlfpkg": {
                "object_sha256": stage2["mlfpkg"]["object_sha256"],
                "binary_sha256": stage2["mlfpkg"]["binary_sha256"],
            },
        },
    }
    out = Path(output_path)
    out.parent.mkdir(parents=True, exist_ok=True)
    out.write_text(json.dumps(audit_doc, sort_keys=True, indent=2) + "\n", encoding="utf-8")
    return audit_doc


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    sub = parser.add_subparsers(dest="command", required=True)

    p_emit = sub.add_parser("emit", help="Cross-emit Windows x86_64 COFF64 seed bundle from candidate build")
    p_emit.add_argument("build_dir", type=Path)
    p_emit.add_argument("output_dir", type=Path)
    p_emit.add_argument("--github-output", type=Path)
    p_emit.add_argument("--allow-host-platform", action="store_true")
    p_emit.add_argument("--repo-root", type=Path)

    p_verify = sub.add_parser("verify", help="Verify Windows x86_64 COFF64 seed bundle against independent outputs")
    p_verify.add_argument("seed_dir", type=Path)
    p_verify.add_argument("--expected-commit", required=True)
    p_verify.add_argument("--expected-manifest-sha256", required=True)
    p_verify.add_argument("--expected-producer-emlf-sha256", required=True)
    p_verify.add_argument("--expected-attempt", required=True)
    p_verify.add_argument("--expected-emlf-obj-sha256", required=True)
    p_verify.add_argument("--expected-mlfpkg-obj-sha256", required=True)
    p_verify.add_argument("--repo-root", type=Path)

    p_audit = sub.add_parser("audit-stages", help="Pre-pack audit of Windows seed -> manager -> S1 -> S2 stages")
    p_audit.add_argument("windows_native_dir", type=Path)
    p_audit.add_argument("--seed", type=Path, required=True)
    p_audit.add_argument("--expected-commit", required=True)
    p_audit.add_argument("--expected-manifest-sha256", required=True)
    p_audit.add_argument("--expected-producer-emlf-sha256", required=True)
    p_audit.add_argument("--clang", type=Path, required=True)
    p_audit.add_argument("--runtime", type=Path, required=True)
    p_audit.add_argument("--output", type=Path, required=True)

    p_check = sub.add_parser("check-coff", help="Strictly validate one or more NCG PE/COFF64 objects")
    p_check.add_argument("files", nargs="+", type=Path)

    args = parser.parse_args()
    if args.command == "emit":
        _, outputs = emit_bundle(
            args.build_dir,
            args.output_dir,
            github_output=args.github_output,
            allow_host_platform=args.allow_host_platform,
            repo_root=args.repo_root,
        )
        print(json.dumps(outputs, sort_keys=True))
    elif args.command == "verify":
        manifest, manifest_sha = verify_bundle(
            args.seed_dir,
            expected_commit=args.expected_commit,
            expected_manifest_sha256=args.expected_manifest_sha256,
            expected_producer_emlf_sha256=args.expected_producer_emlf_sha256,
            expected_attempt=args.expected_attempt,
            expected_emlf_obj_sha256=args.expected_emlf_obj_sha256,
            expected_mlfpkg_obj_sha256=args.expected_mlfpkg_obj_sha256,
            repo_root=args.repo_root,
        )
        print(json.dumps({"verified": True, "manifest_sha256": manifest_sha, "source_commit": manifest["source_commit"]}))
    elif args.command == "audit-stages":
        audit_doc = audit_stages(
            args.windows_native_dir,
            seed_dir=args.seed,
            expected_commit=args.expected_commit,
            expected_manifest_sha256=args.expected_manifest_sha256,
            expected_producer_emlf_sha256=args.expected_producer_emlf_sha256,
            clang_path=args.clang,
            runtime_path=args.runtime,
            output_path=args.output,
        )
        print(json.dumps(audit_doc, sort_keys=True))
    elif args.command == "check-coff":
        results = {}
        for path in args.files:
            digest, size, _ = check_coff_file(path)
            results[str(path)] = {"sha256": digest, "bytes": size}
        print(json.dumps(results, sort_keys=True))


if __name__ == "__main__":
    try:
        main()
    except (OSError, KeyError, ValueError, json.JSONDecodeError, subprocess.SubprocessError) as error:
        sys.exit(f"windows-cross-seed: {error}")
