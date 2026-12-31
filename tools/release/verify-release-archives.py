#!/usr/bin/env python3
"""Verify all four packaged platform release archives share exact source, backend, and digests."""
import argparse
import hashlib
import io
import json
from pathlib import Path, PurePosixPath
import re
import sys
import tarfile
import zipfile

PLATFORMS = ("macos-arm64", "linux-x64", "linux-arm64", "windows-x64")
BACKENDS = ("llvm", "mlf-ncg")
HEX40 = re.compile(r"^[0-9a-f]{40}$")
HEX64 = re.compile(r"^[0-9a-f]{64}$")
CHECKSUM_LINE = re.compile(r"^([0-9a-f]{64})  (.+)$")


def require(cond, message):
    if not cond:
        raise ValueError(message)


def sha_bytes(data):
    return hashlib.sha256(data).hexdigest()


def verify_checksums(platform, entries):
    require("CHECKSUMS" in entries, f"{platform}: missing CHECKSUMS")
    lines = entries["CHECKSUMS"].decode("utf-8").splitlines()
    require(bool(lines), f"{platform}: empty CHECKSUMS")
    recorded = {}
    for line in lines:
        match = CHECKSUM_LINE.fullmatch(line)
        require(match is not None, f"{platform}: malformed CHECKSUMS line: {line}")
        digest, rel = match.groups()
        rel = rel.removeprefix("./")
        parsed = PurePosixPath(rel)
        require(not parsed.is_absolute() and parsed.parts and ".." not in parsed.parts and rel not in recorded,
                f"{platform}: invalid or duplicate CHECKSUMS path: {rel}")
        recorded[rel] = digest
    actual_keys = set(entries) - {"CHECKSUMS"}
    require(set(recorded) == actual_keys, f"{platform}: CHECKSUMS inventory mismatch")
    for rel, digest in recorded.items():
        require(sha_bytes(entries[rel]) == digest, f"{platform}: CHECKSUMS mismatch for {rel}")


def read_tar_entries(archive_path, root_name):
    entries = {}
    with tarfile.open(archive_path, "r:gz") as bundle:
        for member in bundle:
            parsed = PurePosixPath(member.name)
            require(not parsed.is_absolute() and ".." not in parsed.parts,
                    f"{archive_path.name}: unsafe member path {member.name}")
            if member.isdir():
                continue
            require(member.isfile(), f"{archive_path.name}: non-regular member {member.name}")
            require(parsed.parts and parsed.parts[0] == root_name,
                    f"{archive_path.name}: member outside {root_name}: {member.name}")
            rel = PurePosixPath(*parsed.parts[1:]).as_posix()
            require(rel not in entries, f"{archive_path.name}: duplicate member {rel}")
            stream = bundle.extractfile(member)
            require(stream is not None, f"{archive_path.name}: unreadable member {member.name}")
            entries[rel] = stream.read()
    return entries


def read_zip_entries(archive_path, root_name):
    entries = {}
    with zipfile.ZipFile(archive_path, "r") as bundle:
        for info in bundle.infolist():
            name = info.filename.replace("\\", "/")
            parsed = PurePosixPath(name)
            require(not parsed.is_absolute() and ".." not in parsed.parts,
                    f"{archive_path.name}: unsafe member path {info.filename}")
            if info.is_dir():
                continue
            mode = (info.external_attr >> 16) & 0o170000
            require(mode != 0o120000, f"{archive_path.name}: symlink member forbidden {info.filename}")
            require(parsed.parts and parsed.parts[0] == root_name,
                    f"{archive_path.name}: member outside {root_name}: {info.filename}")
            rel = PurePosixPath(*parsed.parts[1:]).as_posix()
            require(rel not in entries, f"{archive_path.name}: duplicate member {rel}")
            entries[rel] = bundle.read(info)
    return entries


def verify_platform_archive(archive_path, platform, version, source, expected_backend):
    root_name = f"mlf-{version}-{platform}"
    require(archive_path.is_file() and not archive_path.is_symlink() and archive_path.stat().st_size > 0,
            f"{platform}: missing or empty archive {archive_path}")
    entries = (read_zip_entries(archive_path, root_name)
               if platform == "windows-x64"
               else read_tar_entries(archive_path, root_name))
    verify_checksums(platform, entries)
    for req_file in ("COMMIT", "VERSION", "release.json"):
        require(req_file in entries, f"{platform}: missing {req_file}")
    require(entries["COMMIT"].decode("utf-8").strip() == source, f"{platform}: COMMIT mismatch")
    require(entries["VERSION"].decode("utf-8").strip() == version, f"{platform}: VERSION mismatch")
    meta = json.loads(entries["release.json"].decode("utf-8"))
    require(isinstance(meta, dict), f"{platform}: invalid release.json")
    require(meta.get("schema_version") == 1, f"{platform}: bad schema_version")
    require(meta.get("version") == version, f"{platform}: release.json version mismatch")
    require(meta.get("commit") == source, f"{platform}: release.json commit mismatch")
    require(meta.get("platform") == platform, f"{platform}: release.json platform mismatch")
    require(meta.get("backend") == expected_backend,
            f"{platform}: release.json backend mismatch: expected {expected_backend!r}, got {meta.get('backend')!r}")
    require(meta.get("build_runner_protocol") == 1, f"{platform}: bad build_runner_protocol")
    if platform == "windows-x64":
        tool_map = {
            "compiler_sha256": "bin/emlf.exe",
            "manager_sha256": "bin/mlfpkg.exe",
            "host_helper_sha256": "bin/mlf-host.exe",
            "build_runner_sha256": "bin/mlf-build-runner.exe",
        }
    else:
        tool_map = {
            "compiler_sha256": "libexec/emlf",
            "manager_sha256": "libexec/mlfpkg",
            "build_runner_sha256": "libexec/mlf-build-runner",
        }
    for field, rel_path in tool_map.items():
        expected = meta.get(field)
        require(isinstance(expected, str) and HEX64.fullmatch(expected),
                f"{platform}: invalid {field} in release.json")
        require(rel_path in entries, f"{platform}: missing packaged binary {rel_path}")
        require(sha_bytes(entries[rel_path]) == expected,
                f"{platform}: packaged binary {rel_path} does not match {field}")
    return {"platform": platform, "archive": archive_path.name, "sha256": sha_bytes(archive_path.read_bytes()),
            "backend": expected_backend, "compiler_sha256": meta["compiler_sha256"],
            "manager_sha256": meta["manager_sha256"]}


def verify_directory(directory, *, version, source, backend, flat=False):
    require(backend in BACKENDS, f"unsupported backend: {backend}")
    require(HEX40.fullmatch(source), f"invalid source commit: {source}")
    require(re.fullmatch(r"\d+\.\d+\.\d+", version), f"invalid version: {version}")
    expected_files = {}
    for platform in PLATFORMS:
        ext = ".zip" if platform == "windows-x64" else ".tar.gz"
        name = f"mlf-{version}-{platform}{ext}"
        path = directory / name if flat else directory / platform / name
        expected_files[platform] = path
    if flat:
        actual = sorted(p.name for p in directory.iterdir() if p.is_file() and not p.name.endswith(".sha256") and p.name != "SHA256SUMS" and p.name != "NOTES.md")
        require(actual == sorted(p.name for p in expected_files.values()),
                f"unexpected archive inventory: {actual}")
    results = []
    for platform in PLATFORMS:
        results.append(verify_platform_archive(expected_files[platform], platform, version, source, backend))
    return results


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("directory", type=Path)
    parser.add_argument("--version", required=True)
    parser.add_argument("--source", required=True)
    parser.add_argument("--backend", choices=BACKENDS, required=True)
    parser.add_argument("--flat", action="store_true", help="archives are directly inside directory")
    parser.add_argument("--checksums-out", type=Path)
    args = parser.parse_args()
    results = verify_directory(args.directory.resolve(), version=args.version,
                               source=args.source, backend=args.backend, flat=args.flat)
    if args.checksums_out is not None:
        args.checksums_out.parent.mkdir(parents=True, exist_ok=True)
        args.checksums_out.write_text(
            "".join(f"{row['sha256']}  {row['archive']}\n" for row in sorted(results, key=lambda r: r["archive"])),
            encoding="utf-8",
        )
    print(json.dumps({"complete": True, "backend": args.backend, "source": args.source,
                      "version": args.version, "archives": results}, indent=2))


if __name__ == "__main__":
    try:
        main()
    except (OSError, KeyError, ValueError, tarfile.TarError, zipfile.BadZipFile, UnicodeDecodeError) as error:
        sys.exit(f"verify-release-archives: {error}")
