#!/usr/bin/env python3
"""Offline controls for tools/release/windows-cross-seed.py."""
import hashlib
import importlib.util
import json
import os
from pathlib import Path
import re
import shutil
import struct
import subprocess
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "tools/release/windows-cross-seed.py"
_SPEC = importlib.util.spec_from_file_location("windows_cross_seed", SCRIPT)
wcs = importlib.util.module_from_spec(_SPEC)
_SPEC.loader.exec_module(wcs)


def sha_bytes(data):
    return hashlib.sha256(data).hexdigest()


def sha_file(path):
    return sha_bytes(Path(path).read_bytes())


def write_json(path, obj):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(obj, sort_keys=True, indent=2) + "\n", encoding="utf-8")


def clean_env(**overrides):
    env = {k: v for k, v in os.environ.items() if not k.startswith(("GITHUB_", "MLF_"))}
    env.update(overrides)
    return env


def build_coff64(
    *,
    machine=0x8664,
    timestamp=0,
    raw_text=b"\xc3\xe8\x00\x00\x00\x00",
    relocs=None,
    ovfl=False,
    rela_off_override=None,
):
    if relocs is None:
        relocs = [(2, 0, 4)]
    raw_off = 60
    rela_off = (0 if (not relocs and not ovfl) else raw_off + len(raw_text)) if rela_off_override is None else rela_off_override
    rel_bytes = bytearray()
    if ovfl:
        rel_bytes.extend(struct.pack("<IIH", len(relocs) + 1, 0, 0))
    for va, sym, ty in relocs:
        rel_bytes.extend(struct.pack("<IIH", va, sym, ty))
    sym_off = max(raw_off + len(raw_text), rela_off + len(rel_bytes))
    sym = struct.pack("<8sIHHBB", b"main\x00\x00\x00\x00", 0, 1, 0x20, 2, 0)
    str_data = struct.pack("<I", 4)
    nrel_field = 0xFFFF if ovfl else len(relocs)
    sflags = 0x20 | 0x40 | (0x01000000 if ovfl else 0)
    hdr = struct.pack("<HHIIIHH", machine, 1, timestamp, sym_off, 1, 0, 0)
    sec = struct.pack("<8sIIIIIIHHI", b".text\x00\x00\x00", 0, 0, len(raw_text), raw_off, rela_off, 0, nrel_field, 0, sflags)
    body = bytearray(hdr + sec + raw_text)
    if len(body) < rela_off:
        body.extend(b"\x00" * (rela_off - len(body)))
    body.extend(rel_bytes)
    if len(body) < sym_off:
        body.extend(b"\x00" * (sym_off - len(body)))
    body.extend(sym)
    body.extend(str_data)
    return bytes(body)


def init_fake_repo(repo):
    (repo / "libraries/mlf-foundation").mkdir(parents=True)
    (repo / "bootstrap/MLF/Entry").mkdir(parents=True)
    (repo / "package/MLF/Entry").mkdir(parents=True)
    (repo / "bootstrap/MLF/Entry/Emlf.hs").write_text("main = 0\n", encoding="utf-8")
    (repo / "package/MLF/Entry/Mlfpkg.hs").write_text("main = 0\n", encoding="utf-8")
    git_env = dict(
        os.environ,
        GIT_AUTHOR_NAME="test",
        GIT_AUTHOR_EMAIL="test@example.com",
        GIT_COMMITTER_NAME="test",
        GIT_COMMITTER_EMAIL="test@example.com",
    )
    subprocess.run(["git", "init", "-q", str(repo)], check=True, env=git_env)
    subprocess.run(["git", "-C", str(repo), "add", "."], check=True, env=git_env)
    subprocess.run(["git", "-C", str(repo), "commit", "-q", "-m", "fixture"], check=True, env=git_env)
    return subprocess.check_output(["git", "-C", str(repo), "rev-parse", "HEAD"], text=True).strip()


def make_candidate_build(build_dir, emlf_obj, mlfpkg_obj):
    bin_dir = build_dir / "bin"
    bin_dir.mkdir(parents=True)
    emlf_bin = bin_dir / "emlf"
    fixture_dir = build_dir / "fixtures"
    fixture_dir.mkdir()
    (fixture_dir / "emlf.obj").write_bytes(emlf_obj)
    (fixture_dir / "mlfpkg.obj").write_bytes(mlfpkg_obj)
    emlf_bin.write_text(
        f"""#!{sys.executable}
import os, pathlib, sys
args = sys.argv[1:]
if args == ["--implementation-identity"]:
    print("MLF/shared-haskell-v1 native-MLF")
    sys.exit(0)
assert "MLF_NCG_PROFILE" not in os.environ, "MLF_NCG_PROFILE leaked"
path_entries = [p for p in os.environ.get("PATH", "").split(os.pathsep) if p]
assert len(path_entries) == 1 and not list(pathlib.Path(path_entries[0]).iterdir()), f"unexpected PATH: {{path_entries}}"
assert args[0] == "--no-prelude"
assert "--emit-object" in args
t_idx = args.index("--target")
assert args[t_idx + 1] == "x86_64-pc-windows-gnu"
o_idx = args.index("--object")
out = pathlib.Path(args[o_idx + 1])
src = args[-1]
name = "emlf.obj" if src.endswith("Emlf.hs") else "mlfpkg.obj"
out.write_bytes(pathlib.Path({str(fixture_dir)!r}, name).read_bytes())
""",
        encoding="utf-8",
    )
    emlf_bin.chmod(0o755)
    emlf_sha = sha_file(emlf_bin)
    write_json(
        build_dir / "build-report.json",
        {
            "complete": True,
            "implementation": "MLF",
            "toolchain": {"backend": "mlf-ncg"},
            "pending-publications": [
                {
                    "name": "emlf",
                    "files": {"program": emlf_sha, "program.o": "a" * 64},
                }
            ],
        },
    )
    return emlf_sha


class WindowsCrossSeedTests(unittest.TestCase):
    def setUp(self):
        super().setUp()
        saved = {k: v for k, v in os.environ.items() if k.startswith(("GITHUB_", "MLF_"))}
        for k in saved:
            os.environ.pop(k, None)

        def restore():
            for k in list(os.environ):
                if k.startswith(("GITHUB_", "MLF_")):
                    os.environ.pop(k, None)
            os.environ.update(saved)

        self.addCleanup(restore)

    def _emit_fixture(self, tmp):
        root = Path(tmp)
        repo = root / "repo"
        commit = init_fake_repo(repo)
        build_dir = root / "build"
        emlf_obj = build_coff64()
        mlfpkg_obj = build_coff64(raw_text=b"\x90\xc3\xe8\x00\x00\x00\x00", relocs=[(3, 0, 4)])
        emlf_sha = make_candidate_build(build_dir, emlf_obj, mlfpkg_obj)
        seed_dir = root / "seed"
        gh_out = root / "github_output.txt"
        old_sha = os.environ.get("GITHUB_SHA")
        old_att = os.environ.get("GITHUB_RUN_ATTEMPT")
        os.environ["GITHUB_SHA"] = commit
        os.environ["GITHUB_RUN_ATTEMPT"] = "3"
        try:
            manifest, outputs = wcs.emit_bundle(
                build_dir, seed_dir, github_output=gh_out, allow_host_platform=True, repo_root=repo,
            )
        finally:
            if old_sha is None:
                os.environ.pop("GITHUB_SHA", None)
            else:
                os.environ["GITHUB_SHA"] = old_sha
            if old_att is None:
                os.environ.pop("GITHUB_RUN_ATTEMPT", None)
            else:
                os.environ["GITHUB_RUN_ATTEMPT"] = old_att
        parsed_out = dict(line.split("=", 1) for line in gh_out.read_text(encoding="utf-8").splitlines())
        self.assertEqual(parsed_out, outputs)
        self.assertEqual(
            set(outputs),
            {"source", "attempt", "manifest-sha256", "producer-emlf-sha256", "emlf-obj-sha256", "mlfpkg-obj-sha256"},
        )
        return repo, commit, seed_dir, manifest, outputs, emlf_sha

    def test_emit_relative_paths_and_intermediate_symlink_rejection(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            repo = root / "repo"
            commit = init_fake_repo(repo)
            (repo / ".gitignore").write_text(".mlf-build\n", encoding="utf-8")
            subprocess.run(["git", "-C", str(repo), "add", ".gitignore"], check=True)
            subprocess.run(
                ["git", "-C", str(repo), "-c", "user.name=T", "-c", "user.email=t@example.invalid",
                 "commit", "-qm", "ignore build"],
                check=True,
            )
            commit = subprocess.check_output(["git", "-C", str(repo), "rev-parse", "HEAD"], text=True).strip()
            build_dir = repo / ".mlf-build"
            emlf_obj = build_coff64()
            mlfpkg_obj = build_coff64(raw_text=b"\x90\xc3\xe8\x00\x00\x00\x00", relocs=[(3, 0, 4)])
            make_candidate_build(build_dir, emlf_obj, mlfpkg_obj)
            gh_out = root / "rel_gh_out.txt"
            env = clean_env(GITHUB_SHA=commit, GITHUB_RUN_ATTEMPT="2")
            res = subprocess.run(
                [
                    sys.executable, "-B", str(SCRIPT), "emit",
                    ".mlf-build", ".mlf-build/windows-coff-seed",
                    "--allow-host-platform", "--repo-root", ".", "--github-output", str(gh_out),
                ],
                cwd=repo, env=env, capture_output=True, text=True,
            )
            self.assertEqual(res.returncode, 0, res.stderr)
            outputs = json.loads(res.stdout)
            self.assertEqual(outputs["source"], commit)
            self.assertTrue((repo / ".mlf-build/windows-coff-seed/manifest.json").is_file())

            # Intermediate .mlf-build/bin symlink must fail before launching emlf.
            real_bin = root / "moved-bin"
            shutil.move(str(build_dir / "bin"), str(real_bin))
            (build_dir / "bin").symlink_to(real_bin)
            bad_bin = subprocess.run(
                [
                    sys.executable, "-B", str(SCRIPT), "emit",
                    ".mlf-build", ".mlf-build/windows-coff-seed-bad1",
                    "--allow-host-platform", "--repo-root", ".",
                ],
                cwd=repo, env=env, capture_output=True, text=True,
            )
            self.assertNotEqual(bad_bin.returncode, 0)
            self.assertIn("symlink", bad_bin.stderr)

            # Intermediate .mlf-build symlink must fail before launching emlf.
            real_build = root / "moved-build"
            (build_dir / "bin").unlink()
            shutil.move(str(real_bin), str(build_dir / "bin"))
            shutil.move(str(build_dir), str(real_build))
            build_dir.symlink_to(real_build)
            bad_root = subprocess.run(
                [
                    sys.executable, "-B", str(SCRIPT), "emit",
                    ".mlf-build", str(root / "seed-bad2"),
                    "--allow-host-platform", "--repo-root", ".",
                ],
                cwd=repo, env=env, capture_output=True, text=True,
            )
            self.assertNotEqual(bad_root.returncode, 0)
            self.assertIn("symlink", bad_root.stderr)

            # Non-repo-root cwd with relative path resolving through an intermediate symlink must fail.
            other_cwd = root / "other-cwd"
            other_cwd.mkdir()
            bad_nonroot_rel = subprocess.run(
                [
                    sys.executable, "-B", str(SCRIPT), "emit",
                    "../repo/.mlf-build", str(root / "seed-bad3"),
                    "--allow-host-platform", "--repo-root", str(repo),
                ],
                cwd=other_cwd, env=env, capture_output=True, text=True,
            )
            self.assertNotEqual(bad_nonroot_rel.returncode, 0)
            self.assertIn("symlink", bad_nonroot_rel.stderr)

            # Restore repo/.mlf-build as a real dir and verify non-repo-root cwd relative emit succeeds.
            build_dir.unlink()
            shutil.move(str(real_build), str(build_dir))
            ok_nonroot_rel = subprocess.run(
                [
                    sys.executable, "-B", str(SCRIPT), "emit",
                    "../repo/.mlf-build", str(root / "seed-ok-nonroot"),
                    "--allow-host-platform", "--repo-root", str(repo),
                ],
                cwd=other_cwd, env=env, capture_output=True, text=True,
            )
            self.assertEqual(ok_nonroot_rel.returncode, 0, ok_nonroot_rel.stderr)

            # Absolute build_dir outside repo_root with an intermediate symlink must fail.
            outside_real = root / "outside-real-build"
            outside_real.mkdir()
            (outside_real / "bin").mkdir()
            shutil.copy2(build_dir / "bin/emlf", outside_real / "bin/emlf")
            shutil.copy2(build_dir / "build-report.json", outside_real / "build-report.json")
            outside_sym = root / "outside-link"
            outside_sym.symlink_to(outside_real)
            bad_outside_abs = subprocess.run(
                [
                    sys.executable, "-B", str(SCRIPT), "emit",
                    str(outside_sym / "missing-sub" if False else outside_sym),
                    str(root / "seed-bad4"),
                    "--allow-host-platform", "--repo-root", str(repo),
                ],
                cwd=repo, env=env, capture_output=True, text=True,
            )
            self.assertNotEqual(bad_outside_abs.returncode, 0)
            self.assertIn("symlink", bad_outside_abs.stderr)

            # Intermediate symlink parent above an absolute build_dir outside repo_root must fail too.
            outside_parent = root / "outside-parent"
            outside_parent.mkdir()
            outside_nested = outside_parent / "cand"
            shutil.copytree(build_dir, outside_nested)
            outside_parent_sym = root / "outside-parent-link"
            outside_parent_sym.symlink_to(outside_parent)
            bad_outside_parent = subprocess.run(
                [
                    sys.executable, "-B", str(SCRIPT), "emit",
                    str(outside_parent_sym / "cand"),
                    str(root / "seed-bad5"),
                    "--allow-host-platform", "--repo-root", str(repo),
                ],
                cwd=repo, env=env, capture_output=True, text=True,
            )
            self.assertNotEqual(bad_outside_parent.returncode, 0)
            self.assertIn("symlink", bad_outside_parent.stderr)

    def test_emit_and_verify_round_trip(self):
        with tempfile.TemporaryDirectory() as tmp:
            repo, commit, seed_dir, manifest, outputs, emlf_sha = self._emit_fixture(tmp)
            self.assertEqual(manifest["format"], "mlf-cross-coff-v1")
            self.assertEqual(manifest["emit_mode"], "source")
            self.assertEqual(outputs["producer-emlf-sha256"], emlf_sha)
            res = subprocess.run(
                [
                    sys.executable, "-B", str(SCRIPT), "verify", str(seed_dir),
                    "--expected-commit", commit,
                    "--expected-manifest-sha256", outputs["manifest-sha256"],
                    "--expected-producer-emlf-sha256", outputs["producer-emlf-sha256"],
                    "--expected-attempt", outputs["attempt"],
                    "--expected-emlf-obj-sha256", outputs["emlf-obj-sha256"],
                    "--expected-mlfpkg-obj-sha256", outputs["mlfpkg-obj-sha256"],
                    "--repo-root", str(repo),
                ],
                env=clean_env(), capture_output=True, text=True,
            )
            self.assertEqual(res.returncode, 0, res.stderr)
            self.assertTrue(json.loads(res.stdout)["verified"])

            match_sha = subprocess.run(
                [
                    sys.executable, "-B", str(SCRIPT), "verify", str(seed_dir),
                    "--expected-commit", commit,
                    "--expected-manifest-sha256", outputs["manifest-sha256"],
                    "--expected-producer-emlf-sha256", outputs["producer-emlf-sha256"],
                    "--expected-attempt", outputs["attempt"],
                    "--expected-emlf-obj-sha256", outputs["emlf-obj-sha256"],
                    "--expected-mlfpkg-obj-sha256", outputs["mlfpkg-obj-sha256"],
                    "--repo-root", str(repo),
                ],
                env=clean_env(GITHUB_SHA=commit), capture_output=True, text=True,
            )
            self.assertEqual(match_sha.returncode, 0, match_sha.stderr)

            bad_sha = subprocess.run(
                [
                    sys.executable, "-B", str(SCRIPT), "verify", str(seed_dir),
                    "--expected-commit", commit,
                    "--expected-manifest-sha256", outputs["manifest-sha256"],
                    "--expected-producer-emlf-sha256", outputs["producer-emlf-sha256"],
                    "--expected-attempt", outputs["attempt"],
                    "--expected-emlf-obj-sha256", outputs["emlf-obj-sha256"],
                    "--expected-mlfpkg-obj-sha256", outputs["mlfpkg-obj-sha256"],
                    "--repo-root", str(repo),
                ],
                env=clean_env(GITHUB_SHA="0" * 40), capture_output=True, text=True,
            )
            self.assertNotEqual(bad_sha.returncode, 0)
            self.assertIn("GITHUB_SHA", bad_sha.stderr)

            ovfl_obj = Path(tmp) / "ovfl.obj"
            ovfl_obj.write_bytes(build_coff64(relocs=[(2, 0, 4)] * 65536, ovfl=True))
            ovfl_res = subprocess.run(
                [sys.executable, "-B", str(SCRIPT), "check-coff", str(ovfl_obj)],
                env=clean_env(), capture_output=True, text=True,
            )
            self.assertEqual(ovfl_res.returncode, 0, ovfl_res.stderr)

    def test_verify_rejects_tampering_and_swaps(self):
        with tempfile.TemporaryDirectory() as tmp:
            repo, commit, seed_dir, _manifest, outputs, _ = self._emit_fixture(tmp)
            base_kwargs = dict(
                expected_commit=commit,
                expected_manifest_sha256=outputs["manifest-sha256"],
                expected_producer_emlf_sha256=outputs["producer-emlf-sha256"],
                expected_attempt=outputs["attempt"],
                expected_emlf_obj_sha256=outputs["emlf-obj-sha256"],
                expected_mlfpkg_obj_sha256=outputs["mlfpkg-obj-sha256"],
                repo_root=repo,
            )

            swapped = Path(tmp) / "swapped"
            shutil.copytree(seed_dir, swapped)
            alt_obj = build_coff64(raw_text=b"\x90\x90\xc3\xe8\x00\x00\x00\x00", relocs=[(4, 0, 4)])
            (swapped / "emlf.obj").write_bytes(alt_obj)
            alt_manifest = json.loads((swapped / "manifest.json").read_text(encoding="utf-8"))
            alt_manifest["objects"]["emlf.obj"]["sha256"] = sha_bytes(alt_obj)
            alt_manifest["objects"]["emlf.obj"]["bytes"] = len(alt_obj)
            (swapped / "manifest.json").write_text(json.dumps(alt_manifest, sort_keys=True, indent=2) + "\n", encoding="utf-8")
            msha = sha_file(swapped / "manifest.json")
            (swapped / "manifest.sha256").write_text(f"{msha}  manifest.json\n", encoding="utf-8")
            sums = {n: sha_file(swapped / n) for n in ("emlf.obj", "manifest.json", "mlfpkg.obj")}
            (swapped / "SHA256SUMS").write_text("".join(f"{sums[n]}  {n}\n" for n in sorted(sums)), encoding="utf-8")
            with self.assertRaises(ValueError):
                wcs.verify_bundle(swapped, **base_kwargs)

            for key, bad_val in (
                ("expected_commit", ""),
                ("expected_commit", "0" * 40),
                ("expected_manifest_sha256", ""),
                ("expected_producer_emlf_sha256", "f" * 64),
                ("expected_attempt", "4"),
                ("expected_emlf_obj_sha256", "e" * 64),
                ("expected_mlfpkg_obj_sha256", "d" * 64),
            ):
                bad = dict(base_kwargs)
                bad[key] = bad_val
                with self.subTest(key=key, bad_val=bad_val), self.assertRaises(ValueError):
                    wcs.verify_bundle(seed_dir, **bad)

            extra_dir = Path(tmp) / "extra"
            shutil.copytree(seed_dir, extra_dir)
            (extra_dir / "unexpected.txt").write_text("x", encoding="utf-8")
            with self.assertRaises(ValueError):
                wcs.verify_bundle(extra_dir, **base_kwargs)

            sym_dir = Path(tmp) / "sym"
            shutil.copytree(seed_dir, sym_dir)
            (sym_dir / "emlf.obj").unlink()
            (sym_dir / "emlf.obj").symlink_to(seed_dir / "emlf.obj")
            with self.assertRaises(ValueError):
                wcs.verify_bundle(sym_dir, **base_kwargs)

            for label, bad_bytes in (
                ("nonzero-rel32", build_coff64(raw_text=b"\xc3\xe8\x01\x00\x00\x00")),
                ("bad-machine", build_coff64(machine=0xAA64)),
                ("overlap", build_coff64(rela_off_override=61)),
            ):
                bad_path = Path(tmp) / f"{label}.obj"
                bad_path.write_bytes(bad_bytes)
                res = subprocess.run(
                    [sys.executable, "-B", str(SCRIPT), "check-coff", str(bad_path)],
                    env=clean_env(), capture_output=True, text=True,
                )
                self.assertNotEqual(res.returncode, 0, label)

    def _build_windows_native(self, tmp, *, runtime_mode="object"):
        _repo, commit, seed_dir, _manifest, outputs, _emlf_sha = self._emit_fixture(tmp)
        root = Path(tmp).resolve()
        clang = root / "clang.exe"
        runtime = root / "mlf_runtime.c"
        clang.write_bytes(b"clang")
        runtime.write_bytes(b"/* runtime */")
        clang_sha, runtime_sha = sha_file(clang), sha_file(runtime)

        win = root / "windows-native"
        (win / "seed/bin").mkdir(parents=True)
        (win / "manager-bootstrap/bin").mkdir(parents=True)
        shutil.copyfile(seed_dir / "manifest.json", win / "seed/COFF-MANIFEST.json")
        shutil.copyfile(seed_dir / "SHA256SUMS", win / "seed/COFF-SHA256SUMS")
        seed_emlf = win / "seed/bin/emlf.exe"
        seed_pkg = win / "seed/bin/mlfpkg.exe"
        seed_runner = win / "seed/bin/mlf-build-runner.exe"
        seed_emlf.write_bytes(b"seed-emlf")
        seed_pkg.write_bytes(b"seed-pkg")
        seed_runner.write_bytes(b"runner")
        write_json(
            win / "seed/seed-provenance.json",
            {
                "format": "mlf-windows-seed-provenance-v1",
                "backend": "mlf-ncg",
                "source_commit": commit,
                "manifest_sha256": outputs["manifest-sha256"],
                "producer_emlf_sha256": outputs["producer-emlf-sha256"],
                "attempt": outputs["attempt"],
                "objects": {"emlf": outputs["emlf-obj-sha256"], "mlfpkg": outputs["mlfpkg-obj-sha256"]},
                "executables": {"emlf": sha_file(seed_emlf), "mlfpkg": sha_file(seed_pkg)},
                "clang_sha256": clang_sha,
                "runtime_sha256": runtime_sha,
                "build_runner_sha256": sha_file(seed_runner),
                "build_runner_protocol": 1,
            },
        )
        mgr_pkg = win / "manager-bootstrap/bin/mlfpkg.exe"
        mgr_runner = win / "manager-bootstrap/bin/mlf-build-runner.exe"
        mgr_pkg.write_bytes(b"fresh-manager")
        mgr_runner.write_bytes(b"runner")
        mgr_report_path = win / "manager-bootstrap/build-report.json"
        write_json(
            mgr_report_path,
            {
                "complete": True,
                "implementation": "MLF",
                "toolchain": {
                    "backend": "mlf-ncg",
                    "compiler": {"sha256": sha_file(seed_emlf)},
                    "manager": {"sha256": sha_file(seed_pkg)},
                    "clang": {"sha256": clang_sha},
                },
                "pending-publications": [
                    {
                        "name": "mlfpkg",
                        "files": {
                            "program.exe": sha_file(mgr_pkg),
                            "program.o": "9" * 64,
                        },
                    }
                ],
            },
        )
        write_json(
            win / "manager-bootstrap/bootstrap.json",
            {
                "complete": True,
                "backend": "mlf-ncg",
                "compiler_sha256": sha_file(seed_emlf),
                "seed_manager_sha256": sha_file(seed_pkg),
                "manager_sha256": sha_file(mgr_pkg),
                "build_runner_sha256": sha_file(mgr_runner),
                "build_runner_protocol": 1,
                "build_report_sha256": sha_file(mgr_report_path),
            },
        )

        emlf_obj = build_coff64()
        mlfpkg_obj = build_coff64(raw_text=b"\x90\xc3\xe8\x00\x00\x00\x00", relocs=[(3, 0, 4)])
        rt_obj = build_coff64(raw_text=b"\xc3\x90", relocs=[])
        emlf_pe = b"MZ-emlf-fixed"
        mlfpkg_pe = b"MZ-mlfpkg-fixed"
        lib_specs = (
            ("mlf-foundation/0.3.0/library", "3" * 64, "d" * 64, build_coff64()),
            ("mlf-xmlf/0.3.0/library", "8" * 64, "e" * 64, build_coff64(raw_text=b"\x90\xc3", relocs=[])),
        )
        # Authentic Package/NativeArtifact.hs targetConfig keys only (no fake target/triple keys).
        target_meta = {
            "target_triple": "x86_64-pc-windows-gnu",
            "data_layout": "e-m:w-p270:32:32-i64:64",
            "runtime_abi": "mlf_require_runtime_v10_abi",
            "export_abi": "mlf-crate-boxed/2",
        }
        cg_format = dict(wcs.WIN64_FORMAT)
        rt_key = "9" * 64
        clang_info = {"path": str(clang), "sha256": clang_sha}
        runtime_map = {str(runtime): runtime_sha}
        gmp_flags = ["-I/ucrt64/include", "-L/ucrt64/lib", "-lgmp"]
        gmp_info = {"flags": gmp_flags, "libraries": {}, "headers": {}}
        rt_flags = ["-O2", "-std=c11", "-I/ucrt64/include", "-mno-incremental-linker-compatible"]
        link_prefix = ["-O2", "-Wno-override-module"]
        link_trailing = [*gmp_flags, "-lm", "-lshell32", "-Wl,--no-insert-timestamp", "-Wl,--stack,268435456"]
        link_flags = link_prefix + link_trailing

        stage_tools = {
            "stage1": (sha_file(seed_emlf), sha_file(mgr_pkg)),
            "stage2": (sha_bytes(emlf_pe), sha_bytes(mlfpkg_pe)),
        }
        for stage, (comp_sha, mgr_sha) in stage_tools.items():
            sdir = win / stage
            (sdir / "bin").mkdir(parents=True)
            cache = sdir / "cache"

            rt_dir = cache / rt_key
            rt_dir.mkdir(parents=True)
            rt_base_inputs = {
                "clang": clang_info,
                "runtime": runtime_map,
                "runtime-path": str(runtime),
                "system": "Windows",
                "machine": "x86_64",
                "gmp": gmp_info,
                "flags": rt_flags,
            }
            commands = []
            if runtime_mode == "object":
                (rt_dir / "runtime.o").write_bytes(rt_obj)
                rt_obj_sha = sha_bytes(rt_obj)
                write_json(
                    rt_dir / "artifact.json",
                    {
                        "key": rt_key,
                        "inputs": rt_base_inputs,
                        "files": {"runtime.o": rt_obj_sha},
                    },
                )
                builds = [{"kind": "runtime object", "key": rt_key, "cached": False}]
                commands.append({
                    "exit_code": 0,
                    "argv": [
                        str(clang), *rt_flags,
                        "-MD", "-MT", "runtime.o", "-MF", str(rt_dir / "runtime.d"),
                        "-c", str(runtime), "-o", str(rt_dir / "runtime.o"),
                    ],
                })
                link_rt_input = {"runtime-object": rt_obj_sha}
                rt_link_items = [str(rt_dir / "runtime.o")]
            elif runtime_mode == "archives":
                core_bytes = b"!<arch>\ncore"
                sys_bytes = b"!<arch>\nsys"
                (rt_dir / "libmlf_runtime_core.a").write_bytes(core_bytes)
                (rt_dir / "libmlf_runtime_sys.a").write_bytes(sys_bytes)
                core_sha = sha_bytes(core_bytes)
                sys_sha = sha_bytes(sys_bytes)
                rt_fp = "f" * 64
                write_json(
                    rt_dir / "runtime-libs.json",
                    {
                        "format": "MLF-RUNTIME-LIBS-2",
                        "input_fingerprint": rt_fp,
                        "runtime_abi": target_meta["runtime_abi"],
                        "core": {"sha256": core_sha},
                        "sys": {"sha256": sys_sha},
                    },
                )
                rt_manifest_sha = sha_file(rt_dir / "runtime-libs.json")
                write_json(
                    rt_dir / "artifact.json",
                    {
                        "key": rt_key,
                        "inputs": {
                            **rt_base_inputs,
                            "runtime-libs-format": "MLF-RUNTIME-LIBS-2",
                            "runtime-libs-core-sha256": core_sha,
                            "runtime-libs-sys-sha256": sys_sha,
                            "runtime-libs-fingerprint": rt_fp,
                        },
                        "files": {
                            "libmlf_runtime_core.a": core_sha,
                            "libmlf_runtime_sys.a": sys_sha,
                            "runtime-libs.json": rt_manifest_sha,
                        },
                    },
                )
                builds = [{"kind": "runtime archives", "key": rt_key, "cached": False}]
                link_rt_input = {"runtime-archives": {"core": core_sha, "sys": sys_sha}}
                rt_link_items = [
                    str(rt_dir / "libmlf_runtime_core.a"),
                    str(rt_dir / "libmlf_runtime_sys.a"),
                    str(rt_dir / "libmlf_runtime_core.a"),
                ]
            else:
                raise ValueError(f"unsupported runtime_mode: {runtime_mode!r}")

            codegen = []
            lib_rows_by_name = {}
            for dep_name, dep_key, dep_id, dep_obj in lib_specs:
                dep_dir = cache / dep_key
                dep_dir.mkdir(parents=True)
                (dep_dir / "unit.o").write_bytes(dep_obj)
                dep_sha = sha_bytes(dep_obj)
                write_json(
                    dep_dir / "contract.json",
                    {
                        "format": "MLF-NATIVE-CRATE-1",
                        "status": "eligible",
                        "crate_id": dep_name,
                        "identity": dep_id,
                        "runtime_abi": target_meta["runtime_abi"],
                        "export_abi": target_meta["export_abi"],
                    },
                )
                contract_sha = sha_file(dep_dir / "contract.json")
                lib_inputs = {
                    "crate_id": dep_name,
                    "target": target_meta,
                    "codegen": cg_format,
                    "checked_closure": {},
                }
                write_json(
                    dep_dir / "native.json",
                    {
                        "format": "MLF-NATIVE-ARTIFACT-1",
                        "inputs": lib_inputs,
                        "status": "eligible",
                        "crate_id": dep_name,
                        "identity": dep_id,
                        "contract_sha256": contract_sha,
                        "sha256": dep_sha,
                    },
                )
                write_json(
                    dep_dir / "artifact.json",
                    {
                        "key": dep_key,
                        "inputs": lib_inputs,
                        "files": {
                            "unit.o": dep_sha,
                            "contract.json": contract_sha,
                            "native.json": sha_file(dep_dir / "native.json"),
                        },
                    },
                )
                lib_rows_by_name[dep_name] = {
                    "dependency": dep_name,
                    "identity": dep_id,
                    "path": str(dep_dir / "unit.o"),
                    "sha256": dep_sha,
                    "contract_sha256": contract_sha,
                }
                builds.append({"kind": "native crate library", "key": dep_key, "cached": False})
                codegen.append({
                    "backend": "mlf-ncg",
                    "crate_id": dep_name,
                    "kind": "library-object",
                    "key": dep_key,
                    "cached": False,
                    "producer": {"sha256": comp_sha},
                    "codegen": cg_format,
                    "runtime_abi": target_meta["runtime_abi"],
                    "export_abi": target_meta["export_abi"],
                    "data_layout": target_meta["data_layout"],
                    "exports_sha256": "a" * 64,
                    "imports_sha256": "b" * 64,
                    "constructor_tags_sha256": "c" * 64,
                    "object": {"path": str(dep_dir / "unit.o"), "sha256": dep_sha},
                })

            pending_pubs = []
            tool_specs = (
                (
                    "emlf", "1" * 64, "4" * 64, "6" * 64, emlf_obj, emlf_pe,
                    ["mlf-foundation/0.3.0/library", "mlf-xmlf/0.3.0/library"],
                    [],
                ),
                (
                    "mlfpkg", "2" * 64, "5" * 64, "7" * 64, mlfpkg_obj, mlfpkg_pe,
                    ["mlf-foundation/0.3.0/library"],
                    ["mlf-xmlf/0.3.0/library"],
                ),
            )
            for tool, exec_key, emit_key, link_key, obj_bytes, pe_bytes, active_libs, unused_libs in tool_specs:
                dep_rows = [lib_rows_by_name[n] for n in active_libs]
                dep_modes = [{"dependency": "mlf:builtin-shared-haskell-v1:16", "mode": "ir", "reason": "builtin prelude"}]
                for n in active_libs:
                    dep_modes.append({"dependency": n, "mode": "native", "reason": "eligible native crate"})
                for n in unused_libs:
                    dep_modes.append({"dependency": n, "mode": "unused", "reason": "not referenced by root"})
                deps_doc = {"dependency_modes": dep_modes, "objects": dep_rows}

                emit_dir = cache / emit_key
                emit_dir.mkdir(parents=True)
                (emit_dir / "program.o").write_bytes(obj_bytes)
                obj_sha = sha_bytes(obj_bytes)
                pe_sha = sha_bytes(pe_bytes)
                write_json(emit_dir / "native-dependencies.json", deps_doc)
                deps_sha = sha_file(emit_dir / "native-dependencies.json")
                write_json(
                    emit_dir / "codegen-query.json",
                    {
                        "backend": "mlf-ncg",
                        "object_sha256": obj_sha,
                        "input_reused": False,
                        "optimized_reused": False,
                    },
                )
                query_sha = sha_file(emit_dir / "codegen-query.json")
                write_json(
                    emit_dir / "artifact.json",
                    {
                        "key": emit_key,
                        "inputs": {
                            "compiler": {"sha256": comp_sha},
                            "codegen": cg_format,
                            "object-target": target_meta,
                        },
                        "files": {
                            "program.o": obj_sha,
                            "native-dependencies.json": deps_sha,
                            "codegen-query.json": query_sha,
                        },
                    },
                )

                link_dir = cache / link_key
                link_dir.mkdir(parents=True)
                (link_dir / "program.exe").write_bytes(pe_bytes)
                write_json(
                    link_dir / "artifact.json",
                    {
                        "key": link_key,
                        "inputs": {
                            "program-object": obj_sha,
                            **link_rt_input,
                            "native-crates": dep_rows,
                            "clang": clang_info,
                            "gmp": gmp_info,
                            "flags": link_flags,
                        },
                        "files": {"program.exe": pe_sha},
                    },
                )

                tdir = cache / exec_key
                tdir.mkdir(parents=True)
                (tdir / "program.o").write_bytes(obj_bytes)
                (tdir / "program.exe").write_bytes(pe_bytes)
                (sdir / f"bin/{tool}.exe").write_bytes(pe_bytes)
                shutil.copyfile(emit_dir / "native-dependencies.json", tdir / "native-dependencies.json")
                exec_files = {
                    "program.o": obj_sha,
                    "program.exe": pe_sha,
                    "native-dependencies.json": deps_sha,
                }
                write_json(
                    tdir / "artifact.json",
                    {
                        "key": exec_key,
                        "inputs": {
                            "program-object": obj_sha,
                            "binary": pe_sha,
                            "native-dependencies": deps_sha,
                        },
                        "files": exec_files,
                    },
                )
                builds.append({"kind": "MLF object emission", "key": emit_key, "cached": False})
                builds.append({"kind": "native link", "key": link_key, "cached": False})
                builds.append({"kind": f"executable mlf-compiler:{tool}", "key": exec_key, "cached": False})
                pending_pubs.append({
                    "name": tool,
                    "artifact": str(tdir),
                    "key": exec_key,
                    "binary": str(tdir / "program.exe"),
                    "files": exec_files,
                })
                codegen.append({
                    "backend": "mlf-ncg",
                    "crate_id": f"mlf-compiler/0.3.0/target-{tool}",
                    "kind": "object",
                    "key": emit_key,
                    "emission_path": str(emit_dir),
                    "query_report": str(emit_dir / "codegen-query.json"),
                    "native_report": str(emit_dir / "native-dependencies.json"),
                    "cached": False,
                    "producer": {"sha256": comp_sha},
                    "codegen": cg_format,
                    "runtime_abi": target_meta["runtime_abi"],
                    "export_abi": target_meta["export_abi"],
                    "data_layout": target_meta["data_layout"],
                    "exports_sha256": "a" * 64,
                    "imports_sha256": "b" * 64,
                    "constructor_tags_sha256": "c" * 64,
                    "object": {"path": str(emit_dir / "program.o"), "sha256": obj_sha},
                    "queries": {
                        "backend": "mlf-ncg",
                        "object_sha256": obj_sha,
                        "cache_source": "native-crates",
                        "input_reused": False,
                        "optimized_reused": False,
                        "outer_cached": False,
                    },
                })
                commands.append({
                    "exit_code": 0,
                    "argv": [
                        str(clang), *link_prefix,
                        str(emit_dir / "program.o"),
                        *[r["path"] for r in dep_rows],
                        *rt_link_items,
                        *link_trailing,
                        "-o", str(link_dir / "program.exe"),
                    ],
                })
            write_json(
                sdir / "build-report.json",
                {
                    "complete": True,
                    "implementation": "MLF",
                    "cache_directory": str(cache),
                    "toolchain": {
                        "backend": "mlf-ncg",
                        "system": "Windows",
                        "machine": "x86_64",
                        "clang": clang_info,
                        "runtime": runtime_map,
                        "runtime-path": str(runtime),
                        "gmp": gmp_info,
                        "compiler": {"sha256": comp_sha},
                        "manager": {"sha256": mgr_sha},
                        "native-crate-target": target_meta,
                    },
                    "builds": builds,
                    "codegen": codegen,
                    "commands": commands,
                    "pending-publications": pending_pubs,
                },
            )
        return win, seed_dir, commit, outputs, clang, runtime

    @staticmethod
    def _copy_rebound(win, copy_win):
        shutil.copytree(win, copy_win)
        old_prefix = str(win)
        new_prefix = str(copy_win)
        for rel in (
            "stage1/build-report.json", "stage2/build-report.json",
            f"stage1/cache/{'1'*64}/native-dependencies.json",
            f"stage1/cache/{'2'*64}/native-dependencies.json",
            f"stage1/cache/{'4'*64}/native-dependencies.json",
            f"stage1/cache/{'5'*64}/native-dependencies.json",
            f"stage2/cache/{'1'*64}/native-dependencies.json",
            f"stage2/cache/{'2'*64}/native-dependencies.json",
            f"stage2/cache/{'4'*64}/native-dependencies.json",
            f"stage2/cache/{'5'*64}/native-dependencies.json",
            f"stage1/cache/{'6'*64}/artifact.json",
            f"stage1/cache/{'7'*64}/artifact.json",
            f"stage2/cache/{'6'*64}/artifact.json",
            f"stage2/cache/{'7'*64}/artifact.json",
        ):
            p = copy_win / rel
            p.write_text(p.read_text(encoding="utf-8").replace(old_prefix, new_prefix), encoding="utf-8")
        for st in ("stage1", "stage2"):
            for ek, emk in (("1" * 64, "4" * 64), ("2" * 64, "5" * 64)):
                new_dep_sha = sha_file(copy_win / st / "cache" / ek / "native-dependencies.json")
                ap = copy_win / st / "cache" / ek / "artifact.json"
                ad = json.loads(ap.read_text(encoding="utf-8"))
                ad["inputs"]["native-dependencies"] = new_dep_sha
                ad["files"]["native-dependencies.json"] = new_dep_sha
                ap.write_text(json.dumps(ad, sort_keys=True, indent=2) + "\n", encoding="utf-8")
                eap = copy_win / st / "cache" / emk / "artifact.json"
                ead = json.loads(eap.read_text(encoding="utf-8"))
                ead["files"]["native-dependencies.json"] = new_dep_sha
                eap.write_text(json.dumps(ead, sort_keys=True, indent=2) + "\n", encoding="utf-8")
                rp = copy_win / st / "build-report.json"
                rd = json.loads(rp.read_text(encoding="utf-8"))
                for pub in rd["pending-publications"]:
                    if pub["key"] == ek:
                        pub["files"]["native-dependencies.json"] = new_dep_sha
                rp.write_text(json.dumps(rd, sort_keys=True, indent=2) + "\n", encoding="utf-8")

    @staticmethod
    def _sync_dep_digest(win, stage, exec_key, emit_key, deps_doc):
        dp = win / stage / "cache" / exec_key / "native-dependencies.json"
        write_json(dp, deps_doc)
        shutil.copyfile(dp, win / stage / "cache" / emit_key / "native-dependencies.json")
        new_sha = sha_file(dp)
        ap = win / stage / "cache" / exec_key / "artifact.json"
        ad = json.loads(ap.read_text(encoding="utf-8"))
        ad["inputs"]["native-dependencies"] = new_sha
        ad["files"]["native-dependencies.json"] = new_sha
        write_json(ap, ad)
        eap = win / stage / "cache" / emit_key / "artifact.json"
        ead = json.loads(eap.read_text(encoding="utf-8"))
        ead["files"]["native-dependencies.json"] = new_sha
        write_json(eap, ead)
        rp = win / stage / "build-report.json"
        rd = json.loads(rp.read_text(encoding="utf-8"))
        for pub in rd["pending-publications"]:
            if pub["key"] == exec_key:
                pub["files"]["native-dependencies.json"] = new_sha
        write_json(rp, rd)

    @staticmethod
    def _find_root(report_doc, crate_id):
        matches = [r for r in report_doc["codegen"] if r.get("kind") == "object" and r.get("crate_id") == crate_id]
        if len(matches) != 1:
            raise AssertionError(f"expected unique root row for {crate_id}, got {len(matches)}")
        return matches[0]

    @staticmethod
    def _find_link_cmd(report_doc, link_key):
        matches = [
            c for c in report_doc["commands"]
            if len(c["argv"]) >= 2 and c["argv"][-2] == "-o" and c["argv"][-1].endswith(f"/{link_key}/program.exe")
        ]
        if len(matches) != 1:
            raise AssertionError(f"expected unique link command for {link_key}, got {len(matches)}")
        return matches[0]

    def test_audit_stages_positive_and_negatives(self):
        with tempfile.TemporaryDirectory() as tmp:
            win, seed_dir, commit, outputs, clang, runtime = self._build_windows_native(tmp)
            audit_out = Path(tmp) / "audit.json"
            doc = wcs.audit_stages(
                win, seed_dir=seed_dir,
                expected_commit=commit,
                expected_manifest_sha256=outputs["manifest-sha256"],
                expected_producer_emlf_sha256=outputs["producer-emlf-sha256"],
                clang_path=clang, runtime_path=runtime, output_path=audit_out,
            )
            self.assertTrue(doc["complete"])
            self.assertEqual(doc["fixed_point"]["emlf"]["object_sha256"], doc["stage1"]["emlf"]["object_sha256"])
            self.assertEqual(len(doc["stage1"]["libraries"]), 2)
            self.assertEqual(doc["stage1"]["link_keys"]["emlf"], "6" * 64)
            self.assertTrue(audit_out.is_file())

            # Unmutated rebound copy must stay valid so every negative below isolates one fault.
            rebound_ok = Path(tmp) / "rebound-ok"
            self._copy_rebound(win, rebound_ok)
            wcs.audit_stages(
                rebound_ok, seed_dir=seed_dir,
                expected_commit=commit,
                expected_manifest_sha256=outputs["manifest-sha256"],
                expected_producer_emlf_sha256=outputs["producer-emlf-sha256"],
                clang_path=clang, runtime_path=runtime, output_path=Path(tmp) / "rebound-ok.json",
            )

            # retained-root is also an authentic non-reused cache_source value.
            retained_ok = Path(tmp) / "retained-ok"
            self._copy_rebound(win, retained_ok)
            rp = retained_ok / "stage1/build-report.json"
            rd = json.loads(rp.read_text(encoding="utf-8"))
            self._find_root(rd, "mlf-compiler/0.3.0/target-emlf")["queries"]["cache_source"] = "retained-root"
            write_json(rp, rd)
            wcs.audit_stages(
                retained_ok, seed_dir=seed_dir,
                expected_commit=commit,
                expected_manifest_sha256=outputs["manifest-sha256"],
                expected_producer_emlf_sha256=outputs["producer-emlf-sha256"],
                clang_path=clang, runtime_path=runtime, output_path=Path(tmp) / "retained-ok.json",
            )

            # Verify qualify-windows.ps1 binds audit source_commit, target, and fixed_point to restored files.
            qualify_ps1 = (ROOT / "tools/release/qualify-windows.ps1").read_text(encoding="utf-8")
            self.assertIn("$audit.source_commit -eq $headCommit", qualify_ps1)
            self.assertIn("$audit.target -eq 'windows-x86_64'", qualify_ps1)
            self.assertIn("$audit.fixed_point[$name].object_sha256", qualify_ps1)
            self.assertIn("$report.bootstrap_audit_summary", qualify_ps1)

            # Verify P2-1: package-windows.ps1 checks package_test_report_sha256 and native-qualification.yml uploads it.
            pkg_win_ps1 = (ROOT / "tools/release/package-windows.ps1").read_text(encoding="utf-8")
            self.assertIn("$smokeReceipt.package_test_report_sha256 -eq $smokeReportSha", pkg_win_ps1)
            self.assertIn("release-smoke-package-test-build-report.json", pkg_win_ps1)
            qual_yml = (ROOT / ".github/workflows/native-qualification.yml").read_text(encoding="utf-8")
            self.assertIn(".mlf-build/windows-release/smoke-work/package-test-build-report.json", qual_yml)
            self.assertIn(".mlf-build/windows-release/smoke-work/verification.json", qual_yml)

            def run_bad(name, expected_regex, mutate):
                copy_win = Path(tmp) / f"bad-{name}"
                self._copy_rebound(win, copy_win)
                mutate(copy_win)
                with self.subTest(case=name), self.assertRaisesRegex(ValueError, expected_regex):
                    wcs.audit_stages(
                        copy_win, seed_dir=seed_dir,
                        expected_commit=commit,
                        expected_manifest_sha256=outputs["manifest-sha256"],
                        expected_producer_emlf_sha256=outputs["producer-emlf-sha256"],
                        clang_path=clang, runtime_path=runtime, output_path=Path(tmp) / f"bad-{name}.json",
                    )

            run_bad("leaked-ll", r"forbidden IR/asm file in stage1/cache",
                    lambda w: (w / "stage1/cache" / ("1" * 64) / "stale.ll").write_text("; ir\n"))

            def set_cached(w):
                p = w / "stage1/build-report.json"
                d = json.loads(p.read_text())
                d["builds"][0]["cached"] = True
                p.write_text(json.dumps(d))
            run_bad("cached-true", r"reused or invalid build row", set_cached)

            def bad_s1_producer(w):
                p = w / "stage1/build-report.json"
                d = json.loads(p.read_text())
                d["toolchain"]["compiler"]["sha256"] = "f" * 64
                p.write_text(json.dumps(d))
            run_bad("wrong-s1-producer", r"did not consume expected compiler", bad_s1_producer)

            def bad_codegen_producer(w):
                p = w / "stage1/build-report.json"
                d = json.loads(p.read_text())
                d["codegen"][0]["producer"]["sha256"] = "f" * 64
                p.write_text(json.dumps(d))
            run_bad("wrong-codegen-producer", r"producer SHA-256 mismatch", bad_codegen_producer)

            def bad_mgr_report(w):
                mp = w / "manager-bootstrap/build-report.json"
                md = json.loads(mp.read_text())
                md["toolchain"]["compiler"]["sha256"] = "f" * 64
                mp.write_text(json.dumps(md))
                bp = w / "manager-bootstrap/bootstrap.json"
                bd = json.loads(bp.read_text())
                bd["build_report_sha256"] = sha_file(mp)
                bp.write_text(json.dumps(bd))
            run_bad("wrong-manager-producer", r"manager-bootstrap build-report did not consume seed emlf\.exe", bad_mgr_report)

            def swap_cache_dir(w):
                p = w / "stage1/build-report.json"
                d = json.loads(p.read_text())
                d["cache_directory"] = str(w / "other-cache")
                p.write_text(json.dumps(d))
            run_bad("swapped-cache-directory", r"cache_directory mismatch", swap_cache_dir)

            def empty_deps(w):
                dp = w / "stage1/cache" / ("1" * 64) / "native-dependencies.json"
                dd = json.loads(dp.read_text())
                dd["objects"] = []
                dd["dependency_modes"] = [dd["dependency_modes"][0]]
                self._sync_dep_digest(w, "stage1", "1" * 64, "4" * 64, dd)
            run_bad("missing-library-empty-objects", r"native-dependencies objects must be non-empty", empty_deps)

            def non_builtin_ir(w):
                dp = w / "stage1/cache" / ("1" * 64) / "native-dependencies.json"
                dd = json.loads(dp.read_text())
                dd["dependency_modes"].append({"dependency": "mlf-frontend/0.3.0/library", "mode": "ir", "reason": "fallback"})
                self._sync_dep_digest(w, "stage1", "1" * 64, "4" * 64, dd)
            run_bad("non-builtin-ir", r"forbidden non-builtin IR dependency", non_builtin_ir)

            def omit_link_unit(w):
                p = w / "stage1/build-report.json"
                d = json.loads(p.read_text())
                cmd = self._find_link_cmd(d, "6" * 64)
                cmd["argv"] = [a for a in cmd["argv"] if not a.endswith("unit.o")]
                p.write_text(json.dumps(d))
            run_bad("omitted-link-object", r"link argv mismatch", omit_link_unit)

            def mismatch_native_crates(w):
                ap = w / "stage1/cache" / ("6" * 64) / "artifact.json"
                ad = json.loads(ap.read_text())
                ad["inputs"]["native-crates"] = []
                ap.write_text(json.dumps(ad))
            run_bad("mismatched-link-native-crates", r"native-crates differs from native-dependencies\.json", mismatch_native_crates)

            def bad_s2_obj(w):
                alt = build_coff64(raw_text=b"\x90\x90\xc3\xe8\x00\x00\x00\x00", relocs=[(4, 0, 4)])
                alt_sha = sha_bytes(alt)
                (w / "stage2/cache" / ("1" * 64) / "program.o").write_bytes(alt)
                (w / "stage2/cache" / ("4" * 64) / "program.o").write_bytes(alt)
                qp = w / "stage2/cache" / ("4" * 64) / "codegen-query.json"
                qd = json.loads(qp.read_text())
                qd["object_sha256"] = alt_sha
                write_json(qp, qd)
                q_sha = sha_file(qp)
                art = json.loads((w / "stage2/cache" / ("1" * 64) / "artifact.json").read_text())
                art["inputs"]["program-object"] = alt_sha
                art["files"]["program.o"] = alt_sha
                write_json(w / "stage2/cache" / ("1" * 64) / "artifact.json", art)
                eart = json.loads((w / "stage2/cache" / ("4" * 64) / "artifact.json").read_text())
                eart["files"]["program.o"] = alt_sha
                eart["files"]["codegen-query.json"] = q_sha
                write_json(w / "stage2/cache" / ("4" * 64) / "artifact.json", eart)
                lart = json.loads((w / "stage2/cache" / ("6" * 64) / "artifact.json").read_text())
                lart["inputs"]["program-object"] = alt_sha
                write_json(w / "stage2/cache" / ("6" * 64) / "artifact.json", lart)
                rp = w / "stage2/build-report.json"
                rd = json.loads(rp.read_text())
                root_cg = self._find_root(rd, "mlf-compiler/0.3.0/target-emlf")
                root_cg["object"]["sha256"] = alt_sha
                root_cg["queries"]["object_sha256"] = alt_sha
                for pub in rd["pending-publications"]:
                    if pub["key"] == "1" * 64:
                        pub["files"]["program.o"] = alt_sha
                write_json(rp, rd)
            run_bad("s1-s2-obj-mismatch", r"S1 != S2 emlf object SHA-256 mismatch", bad_s2_obj)

            def bad_s2_pe(w):
                alt = b"MZ-different-pe"
                alt_sha = sha_bytes(alt)
                (w / "stage2/cache" / ("1" * 64) / "program.exe").write_bytes(alt)
                (w / "stage2/bin/emlf.exe").write_bytes(alt)
                (w / "stage2/cache" / ("6" * 64) / "program.exe").write_bytes(alt)
                art = json.loads((w / "stage2/cache" / ("1" * 64) / "artifact.json").read_text())
                art["inputs"]["binary"] = alt_sha
                art["files"]["program.exe"] = alt_sha
                write_json(w / "stage2/cache" / ("1" * 64) / "artifact.json", art)
                lart = json.loads((w / "stage2/cache" / ("6" * 64) / "artifact.json").read_text())
                lart["files"]["program.exe"] = alt_sha
                write_json(w / "stage2/cache" / ("6" * 64) / "artifact.json", lart)
                rp = w / "stage2/build-report.json"
                rd = json.loads(rp.read_text())
                for pub in rd["pending-publications"]:
                    if pub["key"] == "1" * 64:
                        pub["files"]["program.exe"] = alt_sha
                write_json(rp, rd)
            run_bad("s1-s2-pe-mismatch", r"S1 != S2 emlf PE executable SHA-256 mismatch", bad_s2_pe)

            def bad_backend(w):
                p = w / "stage2/build-report.json"
                d = json.loads(p.read_text())
                d["toolchain"]["backend"] = "llvm"
                p.write_text(json.dumps(d))
            run_bad("wrong-backend", r"backend != 'mlf-ncg'|mlf-ncg", bad_backend)

            def bad_override(w):
                p = w / "stage1/build-report.json"
                d = json.loads(p.read_text())
                d["toolchain"]["backend-crates"] = ["mlf-llvm"]
                p.write_text(json.dumps(d))
            run_bad("backend-crates-override", r"backend-crates", bad_override)

            def bad_codegen_layout(w):
                p = w / "stage1/build-report.json"
                d = json.loads(p.read_text())
                d["codegen"][0]["codegen"]["layout"] = "elf-64-le-et-rel-v1"
                p.write_text(json.dumps(d))
            run_bad("bad-codegen-layout", r"layout mismatch", bad_codegen_layout)

            # P1-1: Real native-crate-target.target_triple negative controls.
            def missing_target_triple(w):
                p = w / "stage1/build-report.json"
                d = json.loads(p.read_text())
                del d["toolchain"]["native-crate-target"]["target_triple"]
                p.write_text(json.dumps(d))
            run_bad("missing-target-triple", r"target_triple invalid or non-Win64", missing_target_triple)

            def legacy_fake_keys_only(w):
                p = w / "stage1/build-report.json"
                d = json.loads(p.read_text())
                t = d["toolchain"]["native-crate-target"]
                del t["target_triple"]
                t["target"] = "windows-x86_64"
                t["triple"] = "x86_64-pc-windows-gnu"
                p.write_text(json.dumps(d))
            run_bad("legacy-fake-target-keys-only", r"target_triple invalid or non-Win64", legacy_fake_keys_only)

            def non_windows_triple(w):
                p = w / "stage1/build-report.json"
                d = json.loads(p.read_text())
                d["toolchain"]["native-crate-target"]["target_triple"] = "x86_64-unknown-linux-gnu"
                p.write_text(json.dumps(d))
            run_bad("non-windows-target-triple", r"target_triple invalid or non-Win64", non_windows_triple)

            def wrong_isa_triple(w):
                p = w / "stage1/build-report.json"
                d = json.loads(p.read_text())
                d["toolchain"]["native-crate-target"]["target_triple"] = "aarch64-pc-windows-gnu"
                p.write_text(json.dumps(d))
            run_bad("wrong-isa-target-triple", r"target_triple invalid or non-Win64", wrong_isa_triple)

            # P1-2: Strict link provenance, physical output, root crate_id, and ABI/schedule controls.
            def extra_link_object(w):
                p = w / "stage1/build-report.json"
                d = json.loads(p.read_text())
                argv = self._find_link_cmd(d, "6" * 64)["argv"]
                argv.insert(argv.index("-o"), "D:/other-cache/X/unit.o")
                p.write_text(json.dumps(d))
            run_bad("extra-link-object", r"link argv mismatch", extra_link_object)

            def dup_link_library(w):
                p = w / "stage1/build-report.json"
                d = json.loads(p.read_text())
                argv = self._find_link_cmd(d, "6" * 64)["argv"]
                unit_arg = next(a for a in argv if a.endswith("unit.o"))
                argv.insert(argv.index(unit_arg) + 1, unit_arg)
                p.write_text(json.dumps(d))
            run_bad("duplicate-link-library", r"link argv mismatch", dup_link_library)

            run_bad("deleted-link-program-exe", r"link program\.exe",
                    lambda w: (w / "stage1/cache" / ("6" * 64) / "program.exe").unlink())

            def swap_root_crate_ids(w):
                p = w / "stage1/build-report.json"
                d = json.loads(p.read_text())
                roots = [r for r in d["codegen"] if r["kind"] == "object"]
                roots[0]["crate_id"], roots[1]["crate_id"] = roots[1]["crate_id"], roots[0]["crate_id"]
                p.write_text(json.dumps(d))
            run_bad("swapped-root-crate-ids", r"root codegen object digest != executable program\.o", swap_root_crate_ids)

            def wrong_clang_argv0(w):
                p = w / "stage1/build-report.json"
                d = json.loads(p.read_text())
                self._find_link_cmd(d, "6" * 64)["argv"][0] = str(w / "other-dir/clang.exe")
                p.write_text(json.dumps(d))
            run_bad("wrong-clang-argv0", r"link argv\[0\] mismatch", wrong_clang_argv0)

            def missing_exit_code(w):
                p = w / "stage1/build-report.json"
                d = json.loads(p.read_text())
                del self._find_link_cmd(d, "6" * 64)["exit_code"]
                p.write_text(json.dumps(d))
            run_bad("missing-exit-code", r"missing or non-zero exit_code", missing_exit_code)

            def contract_abi_mismatch(w):
                cp = w / "stage1/cache" / ("3" * 64) / "contract.json"
                cd = json.loads(cp.read_text())
                cd["runtime_abi"] = "mlf_wrong_abi"
                cp.write_text(json.dumps(cd))
                new_csha = sha_file(cp)
                np = w / "stage1/cache" / ("3" * 64) / "native.json"
                nd = json.loads(np.read_text())
                nd["contract_sha256"] = new_csha
                np.write_text(json.dumps(nd))
                ap = w / "stage1/cache" / ("3" * 64) / "artifact.json"
                ad = json.loads(ap.read_text())
                ad["files"]["contract.json"] = new_csha
                ad["files"]["native.json"] = sha_file(np)
                ap.write_text(json.dumps(ad))
                for ek, emk in (("1" * 64, "4" * 64), ("2" * 64, "5" * 64)):
                    dp = w / "stage1/cache" / ek / "native-dependencies.json"
                    dd = json.loads(dp.read_text())
                    for row in dd["objects"]:
                        if row["dependency"] == "mlf-foundation/0.3.0/library":
                            row["contract_sha256"] = new_csha
                    self._sync_dep_digest(w, "stage1", ek, emk, dd)
                for lk in ("6" * 64, "7" * 64):
                    lap = w / "stage1/cache" / lk / "artifact.json"
                    lad = json.loads(lap.read_text())
                    for row in lad["inputs"]["native-crates"]:
                        if row["dependency"] == "mlf-foundation/0.3.0/library":
                            row["contract_sha256"] = new_csha
                    lap.write_text(json.dumps(lad))
            run_bad("contract-abi-mismatch", r"native library contract\.json mismatch", contract_abi_mismatch)

            def native_json_target_mismatch(w):
                np = w / "stage1/cache" / ("3" * 64) / "native.json"
                nd = json.loads(np.read_text())
                nd["inputs"]["target"]["target_triple"] = "x86_64-unknown-linux-gnu"
                np.write_text(json.dumps(nd))
                ap = w / "stage1/cache" / ("3" * 64) / "artifact.json"
                ad = json.loads(ap.read_text())
                ad["files"]["native.json"] = sha_file(np)
                ap.write_text(json.dumps(ad))
            run_bad("native-json-target-mismatch", r"native library native\.json mismatch", native_json_target_mismatch)

            def unused_library_linked(w):
                p = w / "stage1/build-report.json"
                d = json.loads(p.read_text())
                argv = self._find_link_cmd(d, "7" * 64)["argv"]
                unused_unit = str(w / "stage1/cache" / ("8" * 64) / "unit.o")
                argv.insert(argv.index("-o") - 1, unused_unit)
                p.write_text(json.dumps(d))
            run_bad("unused-library-linked", r"link argv mismatch", unused_library_linked)

            def missing_emit_build(w):
                p = w / "stage1/build-report.json"
                d = json.loads(p.read_text())
                d["builds"] = [r for r in d["builds"] if r["kind"] != "MLF object emission"]
                p.write_text(json.dumps(d))
            run_bad("missing-emit-build", r"missing MLF object emission builds", missing_emit_build)

            def missing_pending_pub(w):
                p = w / "stage1/build-report.json"
                d = json.loads(p.read_text())
                d["pending-publications"] = [r for r in d["pending-publications"] if r["name"] != "mlfpkg"]
                p.write_text(json.dumps(d))
            run_bad("missing-pending-publication", r"missing unique pending-publications entry", missing_pending_pub)

            # P1-2a: Exact non-PGO link argv and link stamp inputs.
            def extra_libgmp_dll_a(w):
                p = w / "stage1/build-report.json"
                d = json.loads(p.read_text())
                argv = self._find_link_cmd(d, "6" * 64)["argv"]
                argv.insert(argv.index("-lgmp"), "D:/other-cache/X/libgmp.dll.a")
                p.write_text(json.dumps(d))
            run_bad("extra-libgmp-dll-a", r"link argv mismatch", extra_libgmp_dll_a)

            def extra_L_flag(w):
                p = w / "stage1/build-report.json"
                d = json.loads(p.read_text())
                argv = self._find_link_cmd(d, "6" * 64)["argv"]
                argv.insert(argv.index("-lgmp"), "-LD:/other-cache/X/lib")
                p.write_text(json.dumps(d))
            run_bad("extra-L-flag", r"link argv mismatch", extra_L_flag)

            def dropped_stack_flag(w):
                p = w / "stage1/build-report.json"
                d = json.loads(p.read_text())
                argv = self._find_link_cmd(d, "6" * 64)["argv"]
                argv.remove("-Wl,--stack,268435456")
                p.write_text(json.dumps(d))
            run_bad("dropped-stack-flag", r"link argv mismatch", dropped_stack_flag)

            def link_stamp_flags_mismatch(w):
                ap = w / "stage1/cache" / ("6" * 64) / "artifact.json"
                ad = json.loads(ap.read_text())
                ad["inputs"]["flags"] = [f for f in ad["inputs"]["flags"] if f != "-lshell32"]
                write_json(ap, ad)
            run_bad("link-stamp-flags-mismatch", r"native link inputs\.flags mismatch", link_stamp_flags_mismatch)

            def link_stamp_clang_mismatch(w):
                ap = w / "stage1/cache" / ("6" * 64) / "artifact.json"
                ad = json.loads(ap.read_text())
                ad["inputs"]["clang"]["sha256"] = "0" * 64
                write_json(ap, ad)
            run_bad("link-stamp-clang-mismatch", r"native link inputs\.clang mismatch", link_stamp_clang_mismatch)

            def link_stamp_gmp_mismatch(w):
                ap = w / "stage1/cache" / ("6" * 64) / "artifact.json"
                ad = json.loads(ap.read_text())
                ad["inputs"]["gmp"]["flags"] = ["-lgmp"]
                write_json(ap, ad)
            run_bad("link-stamp-gmp-mismatch", r"native link inputs\.gmp mismatch", link_stamp_gmp_mismatch)

            # P1-2b: Runtime object provenance.
            def missing_runtime_compile_cmd(w):
                p = w / "stage1/build-report.json"
                d = json.loads(p.read_text())
                d["commands"] = [c for c in d["commands"] if not c["argv"][-1].endswith("runtime.o")]
                p.write_text(json.dumps(d))
            run_bad("missing-runtime-compile-cmd", r"expected unique Clang runtime compile command", missing_runtime_compile_cmd)

            def missing_runtime_stamp_inputs(w):
                ap = w / "stage1/cache" / ("9" * 64) / "artifact.json"
                ad = json.loads(ap.read_text())
                del ad["inputs"]["flags"]
                write_json(ap, ad)
            run_bad("missing-runtime-stamp-inputs", r"runtime object artifact\.json inputs mismatch.*inputs\.flags mismatch", missing_runtime_stamp_inputs)

            def runtime_path_mismatch(w):
                p = w / "stage1/build-report.json"
                d = json.loads(p.read_text())
                d["toolchain"]["runtime-path"] = str(w / "other_runtime.c")
                p.write_text(json.dumps(d))
            run_bad("runtime-path-mismatch", r"toolchain\.runtime-path mismatch", runtime_path_mismatch)

            # P1-2b: Mandatory root emission, codegen-query.json, and query_report bindings.
            def missing_root_queries(w):
                p = w / "stage1/build-report.json"
                d = json.loads(p.read_text())
                del self._find_root(d, "mlf-compiler/0.3.0/target-emlf")["queries"]
                p.write_text(json.dumps(d))
            run_bad("missing-root-queries", r"missing or invalid codegen queries", missing_root_queries)

            def missing_emission_path(w):
                p = w / "stage1/build-report.json"
                d = json.loads(p.read_text())
                del self._find_root(d, "mlf-compiler/0.3.0/target-emlf")["emission_path"]
                p.write_text(json.dumps(d))
            run_bad("missing-emission-path", r"invalid or empty stage1/emlf emission_path", missing_emission_path)

            run_bad("missing-codegen-query-file", r"codegen-query\.json",
                    lambda w: (w / "stage1/cache" / ("4" * 64) / "codegen-query.json").unlink())

            def disk_query_input_reused_true(w):
                qp = w / "stage1/cache" / ("4" * 64) / "codegen-query.json"
                qd = json.loads(qp.read_text())
                qd["input_reused"] = True
                write_json(qp, qd)
                eap = w / "stage1/cache" / ("4" * 64) / "artifact.json"
                ead = json.loads(eap.read_text())
                ead["files"]["codegen-query.json"] = sha_file(qp)
                write_json(eap, ead)
                rp = w / "stage1/build-report.json"
                rd = json.loads(rp.read_text())
                self._find_root(rd, "mlf-compiler/0.3.0/target-emlf")["queries"]["input_reused"] = True
                write_json(rp, rd)
            run_bad("disk-query-input-reused-true", r"codegen-query\.json invalid or reused", disk_query_input_reused_true)

            # P1-2b: Library stamp inputs and pending-publication binary/files binding.
            def lib_stamp_inputs_mismatch(w):
                ap = w / "stage1/cache" / ("3" * 64) / "artifact.json"
                ad = json.loads(ap.read_text())
                ad["inputs"]["checked_closure"] = {"stale": "1" * 64}
                write_json(ap, ad)
            run_bad("lib-stamp-inputs-mismatch", r"library artifact\.json inputs mismatch", lib_stamp_inputs_mismatch)

            def pub_binary_mismatch(w):
                p = w / "stage1/build-report.json"
                d = json.loads(p.read_text())
                for pub in d["pending-publications"]:
                    if pub["name"] == "emlf":
                        pub["binary"] = str(w / "stage1/cache" / ("6" * 64) / "program.exe")
                p.write_text(json.dumps(d))
            run_bad("publication-binary-mismatch", r"pending-publication binary mismatch", pub_binary_mismatch)

            def pub_files_dep_mismatch(w):
                p = w / "stage1/build-report.json"
                d = json.loads(p.read_text())
                for pub in d["pending-publications"]:
                    if pub["name"] == "emlf":
                        pub["files"]["native-dependencies.json"] = "0" * 64
                p.write_text(json.dumps(d))
            run_bad("publication-files-dep-mismatch", r"pending-publication files mismatch", pub_files_dep_mismatch)

    def test_audit_stages_runtime_archives_positive_and_negatives(self):
        with tempfile.TemporaryDirectory() as tmp:
            win, seed_dir, commit, outputs, clang, runtime = self._build_windows_native(tmp, runtime_mode="archives")
            audit_out = Path(tmp) / "audit-archives.json"
            doc = wcs.audit_stages(
                win, seed_dir=seed_dir,
                expected_commit=commit,
                expected_manifest_sha256=outputs["manifest-sha256"],
                expected_producer_emlf_sha256=outputs["producer-emlf-sha256"],
                clang_path=clang, runtime_path=runtime, output_path=audit_out,
            )
            self.assertTrue(doc["complete"])
            self.assertTrue(audit_out.is_file())

            def run_bad(name, expected_regex, mutate):
                copy_win = Path(tmp) / f"arch-bad-{name}"
                self._copy_rebound(win, copy_win)
                mutate(copy_win)
                with self.subTest(case=name), self.assertRaisesRegex(ValueError, expected_regex):
                    wcs.audit_stages(
                        copy_win, seed_dir=seed_dir,
                        expected_commit=commit,
                        expected_manifest_sha256=outputs["manifest-sha256"],
                        expected_producer_emlf_sha256=outputs["producer-emlf-sha256"],
                        clang_path=clang, runtime_path=runtime, output_path=Path(tmp) / f"arch-bad-{name}.json",
                    )

            run_bad("deleted-runtime-libs-json", r"runtime-libs\.json",
                    lambda w: (w / "stage1/cache" / ("9" * 64) / "runtime-libs.json").unlink())

            def bad_archive_core_input(w):
                ap = w / "stage1/cache" / ("9" * 64) / "artifact.json"
                ad = json.loads(ap.read_text())
                ad["inputs"]["runtime-libs-core-sha256"] = "0" * 64
                write_json(ap, ad)
            run_bad("bad-archive-core-input", r"runtime archives stamp inputs mismatch files", bad_archive_core_input)

            def bad_archive_link_order(w):
                p = w / "stage1/build-report.json"
                d = json.loads(p.read_text())
                argv = self._find_link_cmd(d, "6" * 64)["argv"]
                # Replace (core, sys, core) with (core, sys).
                idx = next(i for i, a in enumerate(argv) if a.endswith("libmlf_runtime_sys.a"))
                del argv[idx + 1]
                p.write_text(json.dumps(d))
            run_bad("bad-archive-link-order", r"link argv mismatch", bad_archive_link_order)

    def test_bootstrap_windows_release_targets_emlf_and_mlfpkg(self):
        ps_file = ROOT / "tools/release/bootstrap-windows-release.ps1"
        script = ps_file.read_text(encoding="utf-8")

        # 1. Verify seed compiler and bootstrapped manager initialization precede the stage loop.
        compiler_init = re.search(r'\$compiler = "\$Output/seed/bin/emlf\.exe"', script)
        manager_init = re.search(r'\$manager = "\$Output/manager-bootstrap/bin/mlfpkg\.exe"', script)
        self.assertIsNotNone(compiler_init)
        self.assertIsNotNone(manager_init)
        self.assertLess(compiler_init.start(), manager_init.start())
        self.assertIn(
            'bootstrap-manager.ps1" -Compiler $compiler -Manager $manager -Clang $Clang -Output "$Output/manager-bootstrap" -Backend $Backend',
            script[compiler_init.end():manager_init.start()],
        )

        # 2. Extract exact $backendArgs + foreach ($stage in @('stage1','stage2')) { ... } slice.
        start_idx = script.index("$backendArgs = @()")
        self.assertGreater(start_idx, manager_init.start())
        foreach_idx = script.index("foreach ($stage in @('stage1','stage2')) {", start_idx)
        brace_start = script.index("{", foreach_idx)
        depth = 0
        brace_end = None
        for idx in range(brace_start, len(script)):
            if script[idx] == "{":
                depth += 1
            elif script[idx] == "}":
                depth -= 1
                if depth == 0:
                    brace_end = idx
                    break
        self.assertIsNotNone(brace_end)
        ps_slice = script[start_idx:brace_end + 1]

        # 3. Verify exact $arguments construction and loop transitions statically for both backends.
        self.assertIn("if ($Backend -eq 'mlf-ncg') { $backendArgs += '--backend=mlf-ncg' }", ps_slice)
        self.assertIn("Invoke-ReleaseCommand $manager $arguments \"$Output/$stage.log\" $root", ps_slice)
        self.assertIn("$compiler = \"$Output/$stage/bin/emlf.exe\"", ps_slice)
        self.assertIn("$manager = \"$Output/$stage/bin/mlfpkg.exe\"", ps_slice)
        args_match = re.search(
            r'\$arguments = @\((?P<prefix>[^)]+)\) \+ \$backendArgs \+ @\((?P<suffix>[^)]+)\)',
            ps_slice,
        )
        self.assertIsNotNone(args_match)

        def parse_ps_items(raw):
            return re.findall(r"'([^']*)'|\"([^\"]*)\"|(\$[A-Za-z_][A-Za-z0-9_]*)", raw)

        def render_tokens(tokens, env_vars):
            rendered = []
            for single, double, var in tokens:
                if single:
                    rendered.append(single)
                elif double:
                    val = double
                    for k, v in env_vars.items():
                        val = val.replace(f"${k}", v)
                    rendered.append(val)
                else:
                    rendered.append(env_vars[var[1:]])
            return rendered

        prefix_raw = args_match.group("prefix")
        suffix_raw = args_match.group("suffix")
        self.assertEqual(
            [s or d or v for s, d, v in parse_ps_items(suffix_raw)],
            ["build", "--target", "emlf", "--target", "mlfpkg"],
        )

        expected = {}
        root_s, out_s, clang_s = "/fake/repo", "/fake/out", "/fake/clang.exe"
        for backend in ("mlf-ncg", "llvm"):
            bargs = ["--backend=mlf-ncg"] if backend == "mlf-ncg" else []
            compiler = f"{out_s}/seed/bin/emlf.exe"
            manager = f"{out_s}/manager-bootstrap/bin/mlfpkg.exe"
            calls = []
            for stage in ("stage1", "stage2"):
                env_vars = {
                    "root": root_s, "Output": out_s, "Clang": clang_s,
                    "compiler": compiler, "manager": manager, "stage": stage,
                }
                argv = (
                    render_tokens(parse_ps_items(prefix_raw), env_vars)
                    + bargs
                    + render_tokens(parse_ps_items(suffix_raw), env_vars)
                )
                self.assertEqual(argv, [
                    "--compiler", compiler,
                    "--clang", clang_s,
                    "--manifest", f"{root_s}/mlf-package.json",
                    "--runtime", f"{root_s}/runtime/mlf_runtime.c",
                    "--timeout", "21600",
                    "--locked",
                    "--build-dir", f"{out_s}/{stage}",
                    "--cache-dir", f"{out_s}/{stage}/cache",
                    *bargs,
                    "build", "--target", "emlf", "--target", "mlfpkg",
                ])
                self.assertNotIn("compiler-tests", argv)
                calls.append({
                    "exe": manager,
                    "argv": argv,
                    "log": f"{out_s}/{stage}.log",
                    "dir": root_s,
                })
                compiler = f"{out_s}/{stage}/bin/emlf.exe"
                manager = f"{out_s}/{stage}/bin/mlfpkg.exe"
            expected[backend] = calls

        # 4. Also execute the real extracted PowerShell slice when pwsh is available.
        pwsh = shutil.which("pwsh")
        if pwsh:
            with tempfile.TemporaryDirectory() as tmp:
                out_json = Path(tmp) / "stage-calls.json"
                driver = (
                    "$ErrorActionPreference = 'Stop'; "
                    "$tokens = $null; $errors = $null; "
                    "$null = [System.Management.Automation.Language.Parser]::ParseFile($env:PS_FILE, [ref]$tokens, [ref]$errors); "
                    "if ($errors.Count -gt 0) { throw ($errors | Out-String) }; "
                    "$result = @{}; "
                    "foreach ($Backend in @('mlf-ncg', 'llvm')) { "
                    "  $calls = [System.Collections.Generic.List[object]]::new(); "
                    "  function Invoke-ReleaseCommand([string]$Executable, [string[]]$Arguments, [string]$Log, [string]$Directory) { "
                    "    $calls.Add(@{exe=$Executable; argv=@($Arguments); log=$Log; dir=$Directory}); "
                    "    return '' "
                    "  }; "
                    "  function Get-ReleaseHash([string]$Path) { return '0' * 64 }; "
                    "  function Write-ReleaseTestEvent($Suite, $CaseId, $Status, $Detail) {}; "
                    "  function Write-Host($Message) {}; "
                    "  $root = '/fake/repo'; $Output = '/fake/out'; $Clang = '/fake/clang.exe'; "
                    "  $compiler = \"$Output/seed/bin/emlf.exe\"; "
                    "  $manager = \"$Output/manager-bootstrap/bin/mlfpkg.exe\"; "
                    "  $suite = 'bootstrap-windows-test'; "
                    "  . ([scriptblock]::Create($env:PS_SLICE)); "
                    "  $result[$Backend] = @($calls) "
                    "}; "
                    "[IO.File]::WriteAllText($env:OUT_JSON, ($result | ConvertTo-Json -Depth 10), [Text.UTF8Encoding]::new($false))"
                )
                res = subprocess.run(
                    [pwsh, "-NoProfile", "-Command", driver],
                    env={**os.environ, "PS_FILE": str(ps_file), "PS_SLICE": ps_slice, "OUT_JSON": str(out_json)},
                    text=True, capture_output=True, timeout=30,
                )
                self.assertEqual(res.returncode, 0, res.stderr)
                actual = json.loads(out_json.read_text(encoding="utf-8"))
                self.assertEqual(actual, expected)


if __name__ == "__main__":
    unittest.main()
