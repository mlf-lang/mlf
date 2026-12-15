#!/usr/bin/env python3
"""Export and strictly verify platform-neutral per-crate portable LLVM bundles."""
import argparse
import hashlib
import json
import os
from pathlib import Path, PurePosixPath
import re
import shutil
import sys
import tarfile
import tempfile


FORMAT = "mlf-portable-llvm-v2"
HEX64 = re.compile(r"^[0-9a-f]{64}$")
TARGET_DIRECTIVE = re.compile(rb"^\s*target\s+(?:triple|datalayout)\s*=")
CHECKSUM_LINE = re.compile(r"^([0-9a-f]{64})  (.+)$")
TOOLS = ("emlf", "mlfpkg")


def require(condition, message):
    if not condition:
        raise ValueError(message)


def read_json(path):
    return json.loads(path.read_bytes())


def is_hex64(value):
    return isinstance(value, str) and bool(HEX64.fullmatch(value))


def regular_file(path, label):
    require(path.is_file() and not path.is_symlink() and path == path.resolve(),
            f"expected regular non-symlink file: {label}")
    return path


def sha256_file(path):
    digest = hashlib.sha256()
    with path.open("rb") as stream:
        for chunk in iter(lambda: stream.read(1024 * 1024), b""):
            digest.update(chunk)
    return digest.hexdigest()


def verify_portable_ir(path, label, *, expected_sha=None, expected_library_id=None):
    regular_file(path, label)
    require(path.stat().st_size > 0, f"empty LLVM IR file: {label}")
    expected_defines = ((f"define ptr @mlf_crate_{expected_library_id}_get(i64 ".encode("ascii"),
                         f"define dso_local ptr @mlf_crate_{expected_library_id}_get(i64 ".encode("ascii"))
                        if expected_library_id is not None else None)
    saw_define = expected_defines is None
    bad_target_line = None
    digest = hashlib.sha256()
    with path.open("rb") as stream:
        for line_no, line in enumerate(stream, 1):
            digest.update(line)
            if bad_target_line is None and TARGET_DIRECTIVE.match(line):
                bad_target_line = line_no
            if not saw_define and line.startswith(expected_defines):
                saw_define = True
    actual_sha = digest.hexdigest()
    if expected_sha is not None:
        require(actual_sha == expected_sha, f"SHA-256 mismatch for {label}")
    require(bad_target_line is None,
            f"target-specific LLVM directive in {label}:{bad_target_line}")
    require(saw_define, f"missing crate export entry @mlf_crate_{expected_library_id}_get in {label}")
    return actual_sha


def export_bundle(build_arg, portable_arg, candidate_arg):
    require(not os.path.lexists(portable_arg), f"use a fresh portable-llvm directory: {portable_arg}")
    require(not os.path.lexists(candidate_arg), f"use a fresh mac-candidate directory: {candidate_arg}")
    build = build_arg.resolve()
    portable_out = portable_arg.parent.resolve() / portable_arg.name
    candidate_out = candidate_arg.parent.resolve() / candidate_arg.name

    report_path = regular_file(build / "build-report.json", "build-report.json")
    report = read_json(report_path)
    require(isinstance(report, dict) and report.get("complete") is True and
            report.get("implementation") == "MLF",
            "incomplete or non-MLF build report")
    cache_dir = report.get("cache_directory")
    require(isinstance(cache_dir, str) and Path(cache_dir) == build / "cache",
            "build-report cache_directory mismatch")
    builds = report.get("builds")
    require(isinstance(builds, list), "missing builds list in build-report.json")
    publications = report.get("pending-publications")
    if publications is not None:
        require(isinstance(publications, list), "invalid pending-publications in build-report.json")

    libraries_by_id = {}
    library_sources = {}
    tool_entries = {}
    tool_sources = {}

    for tool in TOOLS:
        matches = [r["key"] for r in builds
                   if isinstance(r, dict) and r.get("kind") == f"executable mlf-compiler:{tool}"]
        require(len(matches) == 1 and is_hex64(matches[0]), f"missing unique native tool: {tool}")
        key = matches[0]
        target = build / "cache" / key
        artifact = read_json(regular_file(target / "artifact.json", f"cache/{key}/artifact.json"))
        files = artifact.get("files") if isinstance(artifact, dict) else None
        require(isinstance(artifact, dict) and artifact.get("key") == key and isinstance(files, dict) and
                {"program", "program.ll"} <= files.keys() and
                all(is_hex64(v) for v in files.values()),
                f"invalid artifact inventory for {tool}")
        if publications is not None:
            pub_matches = [p for p in publications if isinstance(p, dict) and p.get("name") == tool]
            require(len(pub_matches) == 1 and pub_matches[0].get("key") == key and
                    pub_matches[0].get("artifact") == str(target) and
                    pub_matches[0].get("binary") == str(target / "program") and
                    pub_matches[0].get("files") == files,
                    f"publication mismatch for {tool}")

        bin_path = regular_file(build / "bin" / tool, f"bin/{tool}")
        prog_path = regular_file(target / "program", f"cache/{key}/program")
        prog_sha = sha256_file(prog_path)
        require(prog_sha == files["program"] and sha256_file(bin_path) == prog_sha,
                f"published binary mismatch for {tool}")

        program_ll = target / "program.ll"
        program_ll_sha = verify_portable_ir(program_ll, f"cache/{key}/program.ll",
                                            expected_sha=files["program.ll"])
        tool_sources[tool] = program_ll

        native_dep_path = target / "native-dependencies.json"
        tool_libs = []
        if "native-dependencies.json" in files or native_dep_path.exists():
            require("native-dependencies.json" in files,
                    f"untracked native-dependencies.json for {tool}")
            regular_file(native_dep_path, f"cache/{key}/native-dependencies.json")
            require(sha256_file(native_dep_path) == files["native-dependencies.json"],
                    f"native-dependencies.json digest mismatch for {tool}")
            native_deps = read_json(native_dep_path)
            require(isinstance(native_deps, dict) and isinstance(native_deps.get("objects"), list),
                    f"missing native object inventory for {tool}")
            tool_seen_keys, tool_seen_ids, tool_seen_deps = set(), set(), set()
            for row in native_deps["objects"]:
                require(isinstance(row, dict), f"invalid native dependency entry for {tool}")
                dep = row["dependency"]
                lib_id = row["identity"]
                obj_path = row["path"]
                obj_sha = row["sha256"]
                contract_sha = row["contract_sha256"]
                require(isinstance(dep, str) and bool(dep) and dep not in tool_seen_deps,
                        f"duplicate or invalid dependency name for {tool}")
                require(is_hex64(lib_id) and lib_id not in tool_seen_ids,
                        f"duplicate or invalid library identity for {tool}")
                require(is_hex64(obj_sha) and is_hex64(contract_sha),
                        f"invalid library digest for {tool}")
                require(isinstance(obj_path, str), f"invalid library object path for {tool}")
                rel = Path(obj_path).relative_to(build / "cache")
                require(len(rel.parts) == 2 and is_hex64(rel.parts[0]) and rel.parts[1] == "unit.o",
                        f"native library path outside cache: {obj_path}")
                lib_key = rel.parts[0]
                lib_dir = build / "cache" / lib_key
                require(obj_path == str(lib_dir / "unit.o") and lib_key not in tool_seen_keys,
                        f"duplicate or non-canonical native library path: {obj_path}")
                tool_seen_deps.add(dep)
                tool_seen_ids.add(lib_id)
                tool_seen_keys.add(lib_key)

                lib_artifact = read_json(regular_file(lib_dir / "artifact.json", f"cache/{lib_key}/artifact.json"))
                lib_files = lib_artifact.get("files") if isinstance(lib_artifact, dict) else None
                require(isinstance(lib_artifact, dict) and lib_artifact.get("key") == lib_key and
                        isinstance(lib_files, dict) and
                        {"contract.json", "library.ll", "native.json", "unit.o"} <= lib_files.keys() and
                        all(is_hex64(v) for v in lib_files.values()) and
                        lib_files["contract.json"] == contract_sha and lib_files["unit.o"] == obj_sha,
                        f"native library artifact inventory mismatch: {lib_key}")

                contract_path = regular_file(lib_dir / "contract.json", f"cache/{lib_key}/contract.json")
                require(sha256_file(contract_path) == contract_sha,
                        f"native library contract digest mismatch: {lib_key}")
                contract = read_json(contract_path)
                require(isinstance(contract, dict) and contract.get("format") == "MLF-NATIVE-CRATE-1" and
                        contract.get("status") == "eligible" and contract.get("crate_id") == dep and
                        contract.get("identity") == lib_id,
                        f"native library contract mismatch: {lib_key}")

                native_path = regular_file(lib_dir / "native.json", f"cache/{lib_key}/native.json")
                require(sha256_file(native_path) == lib_files["native.json"],
                        f"native library receipt digest mismatch: {lib_key}")
                native_receipt = read_json(native_path)
                require(isinstance(native_receipt, dict) and
                        native_receipt.get("format") == "MLF-NATIVE-ARTIFACT-1" and
                        native_receipt.get("status") == "eligible" and
                        native_receipt.get("crate_id") == dep and
                        native_receipt.get("identity") == lib_id and
                        native_receipt.get("contract_sha256") == contract_sha and
                        native_receipt.get("sha256") == obj_sha,
                        f"native library receipt mismatch: {lib_key}")

                lib_ll = lib_dir / "library.ll"
                export_rel = f"libraries/{lib_id}.ll"
                if lib_id in libraries_by_id:
                    existing = libraries_by_id[lib_id]
                    require(existing["dependency"] == dep and
                            existing["contract_sha256"] == contract_sha and
                            existing["sha256"] == lib_files["library.ll"] and
                            library_sources[lib_id] == lib_ll,
                            f"conflicting shared native library across tools: {lib_id}")
                else:
                    lib_ll_sha = verify_portable_ir(lib_ll, f"cache/{lib_key}/library.ll",
                                                    expected_sha=lib_files["library.ll"],
                                                    expected_library_id=lib_id)
                    libraries_by_id[lib_id] = {
                        "contract_sha256": contract_sha,
                        "dependency": dep,
                        "identity": lib_id,
                        "path": export_rel,
                        "sha256": lib_ll_sha,
                    }
                    library_sources[lib_id] = lib_ll
                tool_libs.append(export_rel)

        tool_entries[tool] = {
            "libraries": tool_libs,
            "path": f"{tool}.ll",
            "sha256": program_ll_sha,
        }

    manifest = {
        "format": FORMAT,
        "libraries": [libraries_by_id[lib_id] for lib_id in sorted(libraries_by_id)],
        "tools": {tool: tool_entries[tool] for tool in TOOLS},
    }

    portable_out.parent.mkdir(parents=True, exist_ok=True)
    candidate_out.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=portable_out.parent) as p_work, \
         tempfile.TemporaryDirectory(dir=candidate_out.parent) as c_work:
        portable_stage = Path(p_work) / "portable-llvm"
        candidate_stage = Path(c_work) / "mac-candidate"
        portable_stage.mkdir()
        candidate_stage.mkdir()

        exported_hashes = {}
        if manifest["libraries"]:
            (portable_stage / "libraries").mkdir()
            for entry in manifest["libraries"]:
                dest = portable_stage / entry["path"]
                shutil.copyfile(library_sources[entry["identity"]], dest)
                exported_hashes[entry["path"]] = entry["sha256"]

        for tool in TOOLS:
            dest = portable_stage / f"{tool}.ll"
            shutil.copyfile(tool_sources[tool], dest)
            exported_hashes[f"{tool}.ll"] = tool_entries[tool]["sha256"]

        manifest_bytes = (json.dumps(manifest, sort_keys=True, indent=2) + "\n").encode("utf-8")
        (portable_stage / "manifest.json").write_bytes(manifest_bytes)
        exported_hashes["manifest.json"] = hashlib.sha256(manifest_bytes).hexdigest()

        checksums = "".join(f"{exported_hashes[name]}  {name}\n" for name in sorted(exported_hashes))
        (portable_stage / "SHA256SUMS").write_text(checksums, encoding="utf-8")

        shutil.copyfile(report_path, candidate_stage / "build-report.json")
        with tarfile.open(candidate_stage / "tools.tar.gz", "w:gz") as bundle:
            bundle.add(build / "bin", arcname="bin", recursive=True)

        portable_stage.rename(portable_out)
        candidate_stage.rename(candidate_out)


def verify_seed(seed_arg):
    require(seed_arg.exists() and not seed_arg.is_symlink() and seed_arg.is_dir(),
            f"seed path must be a real directory: {seed_arg}")
    seed = seed_arg.resolve()

    actual_files = set()
    actual_dirs = set()
    for root, dirs, files in os.walk(seed, followlinks=False):
        root_path = Path(root)
        for dirname in list(dirs):
            dpath = root_path / dirname
            require(not dpath.is_symlink(), f"symlink directory forbidden in seed: {dpath.relative_to(seed)}")
            actual_dirs.add(dpath.relative_to(seed).as_posix())
        for filename in files:
            fpath = root_path / filename
            require(not fpath.is_symlink() and fpath.is_file(),
                    f"non-regular or symlink file forbidden in seed: {fpath.relative_to(seed)}")
            actual_files.add(fpath.relative_to(seed).as_posix())

    require("SHA256SUMS" in actual_files, "missing SHA256SUMS")
    checksum_lines = (seed / "SHA256SUMS").read_text(encoding="utf-8").splitlines()
    require(bool(checksum_lines), "empty SHA256SUMS")
    checksums = {}
    ordered_names = []
    for line in checksum_lines:
        match = CHECKSUM_LINE.fullmatch(line)
        require(match is not None, f"malformed SHA256SUMS line: {line}")
        digest, rel = match.group(1), match.group(2)
        parsed = PurePosixPath(rel)
        require(not parsed.is_absolute() and parsed.parts and ".." not in parsed.parts and
                "\\" not in rel and str(parsed) == rel and rel != "SHA256SUMS",
                f"invalid relative path in SHA256SUMS: {rel}")
        require(rel not in checksums, f"duplicate entry in SHA256SUMS: {rel}")
        checksums[rel] = digest
        ordered_names.append(rel)
    require(ordered_names == sorted(ordered_names), "SHA256SUMS must be sorted")

    require(actual_files - {"SHA256SUMS"} == set(checksums.keys()),
            "seed directory file inventory differs from SHA256SUMS")
    require("manifest.json" in checksums, "missing manifest.json in SHA256SUMS")
    require(sha256_file(seed / "manifest.json") == checksums["manifest.json"],
            "SHA-256 mismatch for manifest.json")

    manifest = read_json(seed / "manifest.json")
    require(isinstance(manifest, dict) and set(manifest.keys()) == {"format", "libraries", "tools"},
            "invalid portable LLVM manifest structure")
    require(manifest["format"] == FORMAT, f"unsupported portable LLVM format: {manifest.get('format')}")

    libraries = manifest["libraries"]
    require(isinstance(libraries, list), "manifest libraries must be a list")
    lib_by_path = {}
    lib_paths = []
    for entry in libraries:
        require(isinstance(entry, dict) and
                set(entry.keys()) == {"contract_sha256", "dependency", "identity", "path", "sha256"},
                "invalid library entry in manifest.json")
        dep = entry["dependency"]
        lib_id = entry["identity"]
        rel = entry["path"]
        digest = entry["sha256"]
        contract_sha = entry["contract_sha256"]
        require(isinstance(dep, str) and bool(dep), "empty library dependency name")
        require(is_hex64(lib_id) and is_hex64(digest) and is_hex64(contract_sha),
                f"invalid digest or identity in manifest library: {rel}")
        require(rel == f"libraries/{lib_id}.ll", f"unexpected library path: {rel}")
        require(rel not in lib_by_path, f"duplicate library path in manifest: {rel}")
        require(rel in checksums and checksums[rel] == digest, f"library checksum mismatch in manifest: {rel}")
        verify_portable_ir(seed / rel, rel, expected_sha=digest, expected_library_id=lib_id)
        lib_by_path[rel] = entry
        lib_paths.append(rel)
    require(lib_paths == sorted(lib_paths), "manifest libraries must be sorted")

    expected_dirs = {"libraries"} if libraries else set()
    require(actual_dirs == expected_dirs, f"unexpected subdirectories in seed: {sorted(actual_dirs)}")

    tools = manifest["tools"]
    require(isinstance(tools, dict) and set(tools.keys()) == set(TOOLS),
            "manifest tools must contain exactly emlf and mlfpkg")
    referenced = set()
    for tool in TOOLS:
        entry = tools[tool]
        require(isinstance(entry, dict) and set(entry.keys()) == {"libraries", "path", "sha256"},
                f"invalid tool entry in manifest.json: {tool}")
        rel = entry["path"]
        digest = entry["sha256"]
        tool_libs = entry["libraries"]
        require(rel == f"{tool}.ll" and is_hex64(digest), f"invalid tool path or digest: {tool}")
        require(rel in checksums and checksums[rel] == digest, f"tool checksum mismatch in manifest: {tool}")
        verify_portable_ir(seed / rel, rel, expected_sha=digest)
        require(isinstance(tool_libs, list), f"tool libraries must be a list: {tool}")
        seen_for_tool = set()
        for lib_rel in tool_libs:
            require(isinstance(lib_rel, str) and lib_rel in lib_by_path and lib_rel not in seen_for_tool,
                    f"invalid or duplicate library reference {lib_rel!r} for {tool}")
            seen_for_tool.add(lib_rel)
            referenced.add(lib_rel)

    require(referenced == set(lib_by_path.keys()),
            "manifest contains unreferenced shared library files")
    expected_files = {"manifest.json", "emlf.ll", "mlfpkg.ll"} | set(lib_by_path.keys())
    require(set(checksums.keys()) == expected_files,
            "SHA256SUMS inventory differs from manifest.json")
    return manifest


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    sub = parser.add_subparsers(dest="command", required=True)

    p_export = sub.add_parser("export")
    p_export.add_argument("build", type=Path)
    p_export.add_argument("portable", type=Path)
    p_export.add_argument("candidate", type=Path)

    p_verify = sub.add_parser("verify")
    p_verify.add_argument("seed", type=Path)
    p_verify.add_argument("--plan-dir", type=Path, help="write verified library and per-tool link lists")

    p_libs = sub.add_parser("list-libraries")
    p_libs.add_argument("seed", type=Path)

    p_tool = sub.add_parser("tool-libraries")
    p_tool.add_argument("seed", type=Path)
    p_tool.add_argument("tool", choices=TOOLS)

    args = parser.parse_args()
    if args.command == "export":
        export_bundle(args.build, args.portable, args.candidate)
    elif args.command == "verify":
        manifest = verify_seed(args.seed)
        if args.plan_dir is not None:
            args.plan_dir.mkdir(parents=True, exist_ok=True)
            by_path = {entry["path"]: entry["identity"] for entry in manifest["libraries"]}
            (args.plan_dir / "libraries.tsv").write_text(
                "".join(f"{entry['identity']}\t{entry['path']}\n" for entry in manifest["libraries"]),
                encoding="utf-8",
            )
            for tool in TOOLS:
                (args.plan_dir / f"{tool}.libs").write_text(
                    "".join(f"{by_path[rel]}\n" for rel in manifest["tools"][tool]["libraries"]),
                    encoding="utf-8",
                )
    elif args.command == "list-libraries":
        manifest = verify_seed(args.seed)
        for entry in manifest["libraries"]:
            print(f"{entry['identity']}\t{entry['path']}")
    elif args.command == "tool-libraries":
        manifest = verify_seed(args.seed)
        by_path = {entry["path"]: entry["identity"] for entry in manifest["libraries"]}
        for rel in manifest["tools"][args.tool]["libraries"]:
            print(by_path[rel])


if __name__ == "__main__":
    try:
        main()
    except (OSError, KeyError, ValueError, tarfile.TarError, UnicodeDecodeError) as error:
        sys.exit(f"portable llvm: {error}")
