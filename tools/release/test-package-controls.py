#!/usr/bin/env python3
"""Offline controls for verify-backends-evidence.sh, package.sh backend isolation, and verify-release-archives.py."""
import hashlib
import io
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tarfile
import tempfile
import tomllib
import unittest
import zipfile

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / 'tools/shared'))
import manifest_toml

VERIFY_BACKENDS = ROOT / "tools/release/verify-backends-evidence.sh"
PACKAGE_SH = ROOT / "tools/release/package.sh"
VERIFY_ARCHIVES = ROOT / "tools/release/verify-release-archives.py"
TOOL_MANIFESTS = (
    "tools/bench/mlf.toml",
    "tools/experimental/prepared-libraries/fixtures/mlf.toml",
    "tools/profile/phase-probe.toml",
)
NESTED_MANIFESTS = (
    "libraries/mlf-base/mlf.toml",
    "tests/mlf.toml",
    "tests/fixtures/hackage-mtl/mtl-2.3.2.mlf.toml",
    "tests/fixtures/hackage-mtl/transformers-0.6.3.0.mlf.toml",
)


def sha_bytes(data):
    return hashlib.sha256(data).hexdigest()


def sha_file(path):
    return sha_bytes(Path(path).read_bytes())


def write_json(path, obj):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(obj, indent=2) + "\n", encoding="utf-8")


def clean_env(**overrides):
    env = {k: v for k, v in os.environ.items() if not k.startswith(("GITHUB_", "MLF_"))}
    env.update(overrides)
    return env


def encode_label(label):
    out = []
    for ch in label:
        code = ord(ch)
        if 48 <= code <= 57 or 65 <= code <= 90 or 97 <= code <= 122 or ch in "-.":
            out.append(ch)
        else:
            out.append(f"_{code}_")
    return "".join(out)


def make_driver_receipts(cache_dir, backend):
    d = "a" * 64
    driver_builds = []
    drivers = {}
    for name in ("LLVMDriver", "RuntimeDriver"):
        is_ncg_rt = backend == "mlf-ncg" and name == "RuntimeDriver"
        if is_ncg_rt:
            arts = {
                "object": ("crate RuntimeDriver object", {"program.o": d}),
                "linked": ("test native link", {"program": d}),
                "runtime": ("test driver C object", {"object.o": d}),
                "trace": ("test driver C object", {"object.o": d}),
            }
        else:
            arts = {
                "llvm": (f"crate {name} LLVM", {"program.ll": d}),
                "object": ("LLVM object", {"program.o": d}),
                "linked": ("test native link", {"program": d}),
                "runtime": ("test driver C object", {"object.o": d}),
            }
            if name == "RuntimeDriver":
                arts["trace"] = ("test driver C object", {"object.o": d})
        rec = {}
        for stage, (kind, files) in arts.items():
            key = hashlib.sha256(f"{name}:{stage}".encode()).hexdigest()
            driver_builds.append({"kind": kind, "key": key, "cached": False})
            rec[stage] = {
                "artifact_sha256": d,
                "cached": False,
                "directory": f"{cache_dir}/{key}",
                "files": files,
                "key": key,
                "kind": kind,
            }
        if is_ncg_rt:
            drivers[name] = {
                "frontend": "crate",
                "backend": "mlf-ncg",
                "sha256": d,
                "object_sha256": d,
                "artifacts": rec,
            }
        else:
            entry = {
                "frontend": "crate",
                "sha256": d,
                "llvm_sha256": d,
                "artifacts": rec,
            }
            if backend == "mlf-ncg":
                entry["backend"] = "llvm"
            drivers[name] = entry
    return drivers, driver_builds


class PackageControlsTests(unittest.TestCase):
    def _build_sharded_backends(self, base, backend):
        catalog = tomllib.loads((ROOT / "tests/test-catalog.toml").read_text(encoding='utf-8'))
        fams = [f for f in catalog["families"] if f["unit"] == "backends"]
        self.assertEqual(len(fams), 53)
        chunks = [fams[0:14], fams[14:27], fams[27:40], fams[40:53]]
        d = "b" * 64
        for idx, chunk in enumerate(chunks, 1):
            group = f"backends-shard-{idx}"
            sdir = base / group
            (sdir / "matrix-compact-gc").mkdir(parents=True)
            (sdir / "driver-build").mkdir(parents=True)
            fam_ids = [f["id"] for f in chunk]
            case_ids = [f"{f['id']}/{encode_label(lbl)}" for f in chunk for lbl in f["evidence"]["labels"]]
            rows = []
            for f in chunk:
                ev = f["evidence"]
                for lbl, count in zip(ev["labels"], ev["row_counts"]):
                    for _ in range(count):
                        rows.append({"label": lbl, "backends": ["interpreter", backend]})
            log_path = sdir / "compact-gc.log"
            log_path.write_text("ok\n", encoding="utf-8")
            fam_path = sdir / "compact-gc.families.jsonl"
            fam_lines = (
                [{"schema_version": 1, "unit": "backends", "event": "start", "selected": fam_ids}]
                + [{"schema_version": 1, "unit": "backends", "event": "family", "id": fid, "status": "passed"} for fid in fam_ids]
                + [{"schema_version": 1, "unit": "backends", "event": "summary", "complete": True, "families": len(fam_ids)}]
            )
            fam_path.write_text("\n".join(json.dumps(x) for x in fam_lines) + "\n", encoding="utf-8")
            cases_path = sdir / "compact-gc.cases.jsonl"
            case_lines = (
                [{"schema_version": 1, "event": "start", "ids": case_ids}]
                + [{"schema_version": 1, "event": "case", "id": cid, "status": "passed"} for cid in case_ids]
                + [{"schema_version": 1, "event": "summary", "complete": True, "failed": 0}]
            )
            cases_path.write_text("\n".join(json.dumps(x) for x in case_lines) + "\n", encoding="utf-8")
            rows_path = sdir / "matrix-compact-gc/rows.jsonl"
            rows_path.write_text("\n".join(json.dumps(x) for x in rows) + "\n", encoding="utf-8")
            driver_path = sdir / "driver-build/build-report.json"
            write_json(driver_path, {"complete": True})
            verif = {
                "complete": True,
                "implementation": "MLF",
                "group": group,
                "backend": backend,
                "compiler_sha256": d,
                "manager_sha256": d,
                "runner_sha256": d,
                "build_runner_sha256": d,
                "sources": {"a.hs": d},
                "driver_build": {"sha256": sha_file(driver_path)},
                "test_catalog": {"families": [{"id": fid} for fid in fam_ids]},
                "family_reports": {"backends:compact-gc": {"sha256": sha_file(fam_path), "result": {"ids": fam_ids}}},
                "matrices": {
                    "compact-gc": {
                        "backends": 2,
                        "backend_names": ["interpreter", backend],
                        "rows": len(rows),
                        "log_sha256": sha_file(log_path),
                        "case_report_sha256": sha_file(cases_path),
                        "row_report_sha256": sha_file(rows_path),
                        "framework_case_ids": case_ids,
                    }
                },
            }
            write_json(sdir / "verification.json", verif)

    def test_verify_backends_evidence_enforces_explicit_backend(self):
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp)
            self._build_sharded_backends(base, "mlf-ncg")
            ok = subprocess.run(
                ["bash", str(VERIFY_BACKENDS), "--backend=mlf-ncg", str(base), str(ROOT / "tests/test-catalog.toml")],
                env=clean_env(), capture_output=True, text=True,
            )
            self.assertEqual(ok.returncode, 0, ok.stderr)

            # Reject when caller requires llvm
            wrong = subprocess.run(
                ["bash", str(VERIFY_BACKENDS), "--backend=llvm", str(base), str(ROOT / "tests/test-catalog.toml")],
                env=clean_env(), capture_output=True, text=True,
            )
            self.assertNotEqual(wrong.returncode, 0)

            # Reject shard-2 missing .backend field even if rows say mlf-ncg
            s2_verif = base / "backends-shard-2/verification.json"
            orig = s2_verif.read_text()
            data = json.loads(orig)
            del data["backend"]
            s2_verif.write_text(json.dumps(data))
            miss = subprocess.run(
                ["bash", str(VERIFY_BACKENDS), "--backend=mlf-ncg", str(base), str(ROOT / "tests/test-catalog.toml")],
                env=clean_env(), capture_output=True, text=True,
            )
            self.assertNotEqual(miss.returncode, 0)
            s2_verif.write_text(orig)

            # Reject row downgrade in shard-3
            s3_rows = base / "backends-shard-3/matrix-compact-gc/rows.jsonl"
            orig_rows = s3_rows.read_text()
            lines = orig_rows.splitlines()
            first = json.loads(lines[0])
            first["backends"] = ["interpreter", "llvm"]
            lines[0] = json.dumps(first)
            s3_rows.write_text("\n".join(lines) + "\n")
            s3_verif = base / "backends-shard-3/verification.json"
            orig_v3 = s3_verif.read_text()
            v3 = json.loads(orig_v3)
            v3["matrices"]["compact-gc"]["row_report_sha256"] = sha_file(s3_rows)
            s3_verif.write_text(json.dumps(v3))
            bad_row = subprocess.run(
                ["bash", str(VERIFY_BACKENDS), "--backend=mlf-ncg", str(base), str(ROOT / "tests/test-catalog.toml")],
                env=clean_env(), capture_output=True, text=True,
            )
            self.assertNotEqual(bad_row.returncode, 0)

    def test_package_sh_legacy_isolation_and_ncg_driver_validation(self):
        # Create a disposable git repo reusing package.sh with stubbed check.sh.
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp).resolve()
            repo = base / "repo"
            (repo / "tools/release").mkdir(parents=True)
            for name in ("package.sh", "package-archive.sh", "verify-backends-evidence.sh"):
                shutil.copy2(ROOT / "tools/release" / name, repo / "tools/release" / name)
            (repo / "tools/release/check.sh").write_text("#!/bin/sh\nexit 0\n")
            (repo / "tools/release/check.sh").chmod(0o755)
            # Change inputs after the clean-checkout gate, just before source verification.
            (repo / "tools/release/verify-unit-evidence.sh").write_text(
                "#!/bin/sh\nset -e\necho UNIT_EVIDENCE_OK\n"
                'case "$MLF_TEST_SOURCE_CHANGE" in\n'
                "  stale) echo '# changed' >> libraries/mlf-base/mlf.toml ;;\n"
                "  missing) rm tests/mlf.toml ;;\n"
                "  extra) echo 'format = 1' > tests/unexpected.toml ;;\n"
                "esac\n"
            )
            (repo / "tools/release/verify-unit-evidence.sh").chmod(0o755)
            (repo / "VERSION").write_text("0.3.0\n")
            (repo / "LICENSE").write_text("BSD\n")
            (repo / "CHANGELOG.md").write_text("## 0.3.0 test\n")
            (repo / "mlfpkg").write_text("stub\n")
            for name in ("mlf.toml", *NESTED_MANIFESTS, *TOOL_MANIFESTS):
                (repo / name).parent.mkdir(parents=True, exist_ok=True)
                (repo / name).write_text("format = 1\n")
            (repo / "tests/golden/parity").mkdir(parents=True)
            (repo / "tests/golden/unit-inventory.json").write_text("{}\n")
            (repo / "tests/golden/parity/manifest.jsonl").write_text('{"id":"sample"}\n')
            shutil.copy2(ROOT / "tests/test-catalog.toml", repo / "tests/test-catalog.toml")
            (repo / "runtime").mkdir()
            (repo / "runtime/khash.h").write_text("k\n")
            (repo / "runtime/mlf_runtime.c").write_text("c\n")
            for d in ("scripts", "bootstrap", "package", "libraries", "examples", "benchmarks", "testing"):
                (repo / d).mkdir(exist_ok=True)
            (repo / "tools/release/licenses").mkdir(parents=True)
            (repo / "tools/release/licenses/containers-0.8.1.txt").write_text("l\n")
            (repo / "tools/release/command.sh").write_text("#!/bin/sh\nexit 0\n")
            (repo / "tools/release/install.sh").write_text("#!/bin/sh\nexit 0\n")
            subprocess.run(["git", "init", "-q"], cwd=repo, check=True)
            subprocess.run(["git", "add", "."], cwd=repo, check=True)
            subprocess.run(
                ["git", "-c", "user.name=T", "-c", "user.email=t@example.invalid", "commit", "-qm", "init"],
                cwd=repo, check=True,
            )
            commit = subprocess.check_output(["git", "rev-parse", "HEAD"], cwd=repo, text=True).strip()
            platform = "macos-arm64" if sys.platform == "darwin" else (
                "linux-arm64" if os.uname().machine == "aarch64" else "linux-x64"
            )

            def make_artifact_set(dest, *, sharded, backend, driver_backend=None, unit_backend=None,
                                  driver_overrides=None):
                dest.mkdir(parents=True, exist_ok=True)
                parts = (
                    ["unit", "packages", "self-host", "parity",
                     "backends-shard-1", "backends-shard-2", "backends-shard-3", "backends-shard-4", "port"]
                    if sharded else ["unit", "packages", "self-host", "parity", "backends", "port"]
                )
                bin_src = base / f"bins-{dest.name}"
                bin_src.mkdir()
                for tool in ("emlf", "mlfpkg", "compiler-tests"):
                    p = bin_src / tool
                    p.write_text(f"#!/bin/sh\necho {tool}\n")
                    p.chmod(0o755)
                runner = bin_src / "mlf-build-runner"
                runner.write_text("#!/bin/sh\necho 1\n")
                runner.chmod(0o755)
                ch, mh, rh, bh = [sha_file(bin_src / t) for t in ("emlf", "mlfpkg", "compiler-tests", "mlf-build-runner")]
                runner_key = "1" * 64
                producer = {
                    "complete": True,
                    "implementation": "MLF",
                    "toolchain": {
                        "compiler": {"path": "/p/.mlf-build/bin/emlf", "sha256": ch},
                        "manager": {"path": "/p/.mlf-build/bin/mlfpkg", "sha256": mh},
                    },
                    "builds": [{"kind": "executable mlf-compiler:compiler-tests", "key": runner_key}],
                    "pending-publications": [{"name": "compiler-tests", "key": runner_key, "files": {"program": rh}}],
                }
                if backend is not None:
                    producer["toolchain"]["backend"] = backend
                producer_path = base / f"producer-{dest.name}.json"
                write_json(producer_path, producer)
                manifest = {
                    "format": 2,
                    "source": commit,
                    "root": "/p",
                    "campaign_runner": {
                        "report_sha256": sha_file(producer_path),
                        "sha256": rh,
                        "compiler_sha256": ch,
                        "manager_sha256": mh,
                        "build_runner_sha256": bh,
                        "executable_key": runner_key,
                    },
                }
                if backend is not None:
                    manifest["backend"] = backend
                for part in parts:
                    adir = dest / f"native-{platform}-{part}"
                    (adir / "bin").mkdir(parents=True)
                    (adir / "campaign-runner").mkdir(parents=True)
                    (adir / "compiler-tests" / part).mkdir(parents=True)
                    for tool in ("emlf", "mlfpkg", "compiler-tests", "mlf-build-runner"):
                        shutil.copy2(bin_src / tool, adir / "bin" / tool)
                    shutil.copy2(producer_path, adir / "campaign-runner/build-report.json")
                    write_json(adir / "candidate-manifest.json", manifest)
                    verif = {
                        "complete": True,
                        "implementation": "MLF",
                        "group": part,
                        "compiler": "/p/.mlf-build/bin/emlf",
                        "runner": "/p/.mlf-build/bin/compiler-tests",
                        "compiler_sha256": ch,
                        "manager_sha256": mh,
                        "runner_sha256": rh,
                        "build_runner_sha256": bh,
                        "sources": {"mlfpkg": sha_file(repo / "mlfpkg"), "mlf.toml": sha_file(repo / "mlf.toml")},
                    }
                    bval = unit_backend if part == "unit" and unit_backend is not None else backend
                    if bval is not None:
                        verif["backend"] = bval
                    if part in ("backends", "backends-shard-1", "backends-shard-2", "backends-shard-3", "backends-shard-4", "port"):
                        eff_db = driver_backend or backend or "llvm"
                        drivers, builds = make_driver_receipts("/p/cache", eff_db)
                        if part == "port":
                            drivers = {"LLVMDriver": drivers["LLVMDriver"]}
                        dreport = adir / f"compiler-tests/{part}/driver-build/build-report.json"
                        d_tc = {
                            "compiler": {"path": "/p/.mlf-build/bin/emlf", "sha256": ch},
                            "manager": {"path": "/p/.mlf-build/bin/compiler-tests", "sha256": rh},
                        }
                        if eff_db == "mlf-ncg":
                            d_tc["backend"] = "mlf-ncg"
                            d_tc["backend-crates"] = (
                                dict(driver_overrides)
                                if driver_overrides is not None
                                else {"mlf-backend-drivers/0.3.0/target-llvm": "llvm"}
                            )
                        elif driver_overrides is not None:
                            d_tc["backend-crates"] = dict(driver_overrides)
                        write_json(dreport, {
                            "format": 1,
                            "complete": True,
                            "implementation": "MLF",
                            "cache_directory": "/p/cache",
                            "toolchain": d_tc,
                            "builds": builds,
                        })
                        verif["driver_build"] = {"sha256": sha_file(dreport)}
                        verif["drivers"] = drivers
                    write_json(adir / f"compiler-tests/{part}/verification.json", verif)

            # Reject combining --legacy-recovery with --backend=mlf-ncg.
            conflict = subprocess.run(
                ["bash", str(repo / "tools/release/package.sh"), "--legacy-recovery", "--backend=mlf-ncg",
                 str(base / "none"), str(base / "out-conflict")],
                cwd=repo, env=clean_env(), capture_output=True, text=True,
            )
            self.assertEqual(conflict.returncode, 2)

            # Reject new mlf-ncg package mixed into legacy 6-artifact recovery group.
            legacy_mixed = base / "legacy-mixed"
            make_artifact_set(legacy_mixed, sharded=False, backend="llvm", unit_backend="mlf-ncg")
            rej_mix = subprocess.run(
                ["bash", str(repo / "tools/release/package.sh"), "--legacy-recovery",
                 str(legacy_mixed), str(base / "out-mix")],
                cwd=repo, env=clean_env(), capture_output=True, text=True,
            )
            self.assertNotEqual(rej_mix.returncode, 0)

            # Reject legacy 6-artifact layout when --backend=mlf-ncg is requested.
            legacy_ok = base / "legacy-6"
            make_artifact_set(legacy_ok, sharded=False, backend=None)
            rej_ncg6 = subprocess.run(
                ["bash", str(repo / "tools/release/package.sh"), "--backend=mlf-ncg",
                 str(legacy_ok), str(base / "out-ncg6")],
                cwd=repo, env=clean_env(), capture_output=True, text=True,
            )
            self.assertNotEqual(rej_ncg6.returncode, 0)

            # Reject old "LLVM object" RuntimeDriver receipt under --backend=mlf-ncg.
            ncg_bad_drv = base / "ncg-bad-drv"
            make_artifact_set(ncg_bad_drv, sharded=True, backend="mlf-ncg", driver_backend="llvm")
            rej_drv = subprocess.run(
                ["bash", str(repo / "tools/release/package.sh"), "--backend=mlf-ncg",
                 str(ncg_bad_drv), str(base / "out-bad-drv")],
                cwd=repo, env=clean_env(), capture_output=True, text=True,
            )
            self.assertNotEqual(rej_drv.returncode, 0)

            # Reject mlf-ncg packaging when candidate manifest omits backend.
            ncg_miss = base / "ncg-miss"
            make_artifact_set(ncg_miss, sharded=True, backend="mlf-ncg")
            mp = ncg_miss / f"native-{platform}-packages/candidate-manifest.json"
            mdata = json.loads(mp.read_text())
            del mdata["backend"]
            for p in ncg_miss.glob("native-*/candidate-manifest.json"):
                p.write_text(json.dumps(mdata))
            rej_miss = subprocess.run(
                ["bash", str(repo / "tools/release/package.sh"), "--backend=mlf-ncg",
                 str(ncg_miss), str(base / "out-miss")],
                cwd=repo, env=clean_env(), capture_output=True, text=True,
            )
            self.assertNotEqual(rej_miss.returncode, 0)

            # Reject unexpected second backend-crates override on mlf-ncg driver-build.
            ncg_extra_ov = base / "ncg-extra-ov"
            make_artifact_set(
                ncg_extra_ov, sharded=True, backend="mlf-ncg",
                driver_overrides={
                    "mlf-backend-drivers/0.3.0/target-llvm": "llvm",
                    "mlf-backend-drivers/0.3.0/target-runtime": "llvm",
                },
            )
            rej_extra_ov = subprocess.run(
                ["bash", str(repo / "tools/release/package.sh"), "--backend=mlf-ncg",
                 str(ncg_extra_ov), str(base / "out-extra-ov")],
                cwd=repo, env=clean_env(), capture_output=True, text=True,
            )
            self.assertNotEqual(rej_extra_ov.returncode, 0)

            # Single allowed target-llvm override on mlf-ncg driver-build passes the driver-build jq gate,
            # and legacy 6-artifact LLVM recovery passes end-to-end without --backend passed to old smoke.sh.
            smoke_log = base / "smoke-args.txt"
            (repo / "tools/release/smoke.sh").write_text(
                f"#!/bin/sh\nprintf '%s\\n' \"$@\" > {str(smoke_log)!r}\nexit 0\n"
            )
            (repo / "tools/release/smoke.sh").chmod(0o755)
            # Extend minimal sandbox repo so package.sh completes assembly on legacy 6-artifact fixture.
            (repo / "tools/release/package.sh").write_text(
                (repo / "tools/release/package.sh").read_text(encoding="utf-8")
                .replace(
                    "for suite in harness core core-crates core-solver core-language core-modules figure12 test-framework regex; do",
                    "for suite in ; do",
                )
                .replace(
                    'for family in "$build/compiler-tests/unit/"*.families.jsonl; do cp "$family" "$bundle/evidence/unit/"; done',
                    'for family in "$build/compiler-tests/unit/"*.families.jsonl; do [ -f "$family" ] && cp "$family" "$bundle/evidence/unit/" || true; done',
                )
                .replace(
                    'copy_unit_build_reports "$build/compiler-tests/unit" "$bundle/evidence/unit/builds"',
                    'mkdir -p "$bundle/evidence/unit/builds"',
                )
                .replace(
                    'cp "$build/compiler-tests/packages/packages.coverage.jsonl" "$bundle/evidence/packages/"',
                    'touch "$bundle/evidence/packages/packages.coverage.jsonl"',
                )
                .replace(
                    "otool -l \"$bundle/libexec/emlf\" | awk '$1 == \"minos\" {print $2; exit}'",
                    "printf '26.0\\n'",
                )
                .replace(
                    'archive_sdk_bundle "$bundle"',
                    'printf "ARCHIVED=%s\\n" "$bundle"',
                ),
                encoding="utf-8",
            )
            subprocess.run(["git", "add", "tools/release/smoke.sh", "tools/release/package.sh"], cwd=repo, check=True)
            subprocess.run(
                ["git", "-c", "user.name=T", "-c", "user.email=t@example.invalid", "commit", "-qm", "stub smoke"],
                cwd=repo, check=True,
            )
            commit = subprocess.check_output(["git", "rev-parse", "HEAD"], cwd=repo, text=True).strip()
            legacy_pass = base / "legacy-6-pass"
            make_artifact_set(legacy_pass, sharded=False, backend=None)
            # Add required parity/self-host/backends/port fields for legacy 6-artifact recovery.
            for part in ("self-host", "parity", "backends", "port"):
                vp = legacy_pass / f"native-{platform}-{part}/compiler-tests/{part}/verification.json"
                vd = json.loads(vp.read_text())
                if part == "self-host":
                    vd["fixed_point"] = {
                        "reused_candidate_build": False,
                        "next_compiler_sha256": vd["compiler_sha256"],
                        "llvm_sha256": "a" * 64,
                    }
                elif part == "parity":
                    vd["parity"] = {"cases": 7086, "source_compilations": 7075, "shared_source_cases": 11, "runtime_executions": 160}
                elif part == "backends":
                    blog = vp.parent / "compact-gc.log"
                    blog.write_text("ok\n")
                    vd["matrices"] = {"compact-gc": {"backends": 2, "backend_names": ["interpreter", "llvm"], "rows": 599, "log_sha256": sha_file(blog)}}
                elif part == "port":
                    plog = vp.parent / "compact-gc.log"
                    plog.write_text("ok\n")
                    vd["requested_profiles"] = ["compact-gc"]
                    vd["matrices"] = {"compact-gc": {"backends": 1, "backend_names": ["llvm"], "rows": 25, "log_sha256": sha_file(plog)}}
                vp.write_text(json.dumps(vd))
            for part in ("unit", "packages"):
                vp = legacy_pass / f"native-{platform}-{part}/compiler-tests/{part}/verification.json"
                vd = json.loads(vp.read_text())
                inv_hash = sha_file(repo / "tests/golden/unit-inventory.json")
                suites = (["harness", "core", "figure12", "test-framework", "regex"] if part == "unit" else ["packages"])
                vd["suites"] = {}
                for s in suites:
                    cov_p = vp.parent / f"{s}.coverage.jsonl"
                    cov_p.write_text("{}\n")
                    log_p = vp.parent / f"{s}.log"
                    log_p.write_text("ok\n")
                    vd["suites"][s] = {
                        "log_sha256": sha_file(log_p),
                        "coverage_inventory_sha256": inv_hash,
                        "coverage_report_sha256": sha_file(cov_p),
                    }
                vp.write_text(json.dumps(vd))
            # Match sources set expected by CompilerTests.hs and package.sh.
            src_files = subprocess.check_output(
                ["git", "ls-files"], cwd=repo, text=True
            ).splitlines()
            expected_sources = {
                f: sha_file(repo / f)
                for f in src_files
                if f in ("mlfpkg", "mlf.toml", *TOOL_MANIFESTS)
                or f.startswith("benchmarks/")
                or (f.split("/")[0] in ("scripts", "runtime", "bootstrap", "package", "libraries", "examples", "benchmarks", "tests", "testing")
                    and f.endswith((".hs", ".emlf", ".c", ".h", ".ps1", ".sh", ".expected", ".json", ".jsonl", ".toml", ".gz")))
            }
            for name in ("tests/golden/parity/manifest.jsonl", *NESTED_MANIFESTS, *TOOL_MANIFESTS):
                self.assertIn(name, expected_sources)
            for part in ("unit", "packages", "self-host", "parity", "backends", "port"):
                vp = legacy_pass / f"native-{platform}-{part}/compiler-tests/{part}/verification.json"
                vd = json.loads(vp.read_text())
                vd["sources"] = expected_sources
                vp.write_text(json.dumps(vd))
            ok_legacy = subprocess.run(
                ["bash", str(repo / "tools/release/package.sh"), "--legacy-recovery",
                 str(legacy_pass), str(base / "out-legacy-ok")],
                cwd=repo, env=clean_env(), capture_output=True, text=True,
            )
            self.assertEqual(ok_legacy.returncode, 0, ok_legacy.stderr)
            self.assertNotIn("--backend", smoke_log.read_text(encoding="utf-8"))

            # Positive single allowed target-llvm override on mlf-ncg driver-build passes driver-build jq check.
            ncg_ok = base / "ncg-single-ov-ok"
            make_artifact_set(ncg_ok, sharded=True, backend="mlf-ncg")
            # Validate directly against real package.sh driver-build jq gate via --backend=mlf-ncg
            for part in ("self-host", "parity", "port"):
                vp = ncg_ok / f"native-{platform}-{part}/compiler-tests/{part}/verification.json"
                vd = json.loads(vp.read_text())
                if part == "self-host":
                    vd["fixed_point"] = {
                        "backend": "mlf-ncg",
                        "reused_candidate_build": False,
                        "next_compiler_sha256": vd["compiler_sha256"],
                        "object_sha256": "a" * 64,
                    }
                elif part == "parity":
                    vd["parity"] = {"cases": 7086, "source_compilations": 7075, "shared_source_cases": 11, "runtime_executions": 160}
                elif part == "port":
                    plog = vp.parent / "compact-gc.log"
                    plog.write_text("ok\n")
                    vd["requested_profiles"] = ["compact-gc"]
                    vd["matrices"] = {"compact-gc": {"backends": 1, "backend_names": ["mlf-ncg"], "rows": 25, "log_sha256": sha_file(plog)}}
                vp.write_text(json.dumps(vd))
            for part in ("unit", "packages"):
                vp = ncg_ok / f"native-{platform}-{part}/compiler-tests/{part}/verification.json"
                vd = json.loads(vp.read_text())
                inv_hash = sha_file(repo / "tests/golden/unit-inventory.json")
                suites = (["harness", "core", "figure12", "test-framework", "regex"] if part == "unit" else ["packages"])
                vd["suites"] = {}
                for s in suites:
                    cov_p = vp.parent / f"{s}.coverage.jsonl"
                    cov_p.write_text("{}\n")
                    log_p = vp.parent / f"{s}.log"
                    log_p.write_text("ok\n")
                    vd["suites"][s] = {
                        "log_sha256": sha_file(log_p),
                        "coverage_inventory_sha256": inv_hash,
                        "coverage_report_sha256": sha_file(cov_p),
                    }
                vp.write_text(json.dumps(vd))
            for part in ("unit", "packages", "self-host", "parity", "backends-shard-1", "backends-shard-2", "backends-shard-3", "backends-shard-4", "port"):
                vp = ncg_ok / f"native-{platform}-{part}/compiler-tests/{part}/verification.json"
                vd = json.loads(vp.read_text())
                vd["sources"] = expected_sources
                vp.write_text(json.dumps(vd))
            # Build exact valid sharded backends evidence for package.sh verify-backends-evidence.sh.
            self._build_sharded_backends(ncg_ok / "tmp-sharded", "mlf-ncg")
            for idx in range(1, 5):
                src_s = ncg_ok / f"tmp-sharded/backends-shard-{idx}"
                dst_s = ncg_ok / f"native-{platform}-backends-shard-{idx}/compiler-tests/backends-shard-{idx}"
                orig_v = json.loads((dst_s / "verification.json").read_text())
                new_v = json.loads((src_s / "verification.json").read_text())
                for k in ("compiler", "runner", "compiler_sha256", "manager_sha256", "runner_sha256", "build_runner_sha256", "sources", "driver_build", "drivers"):
                    new_v[k] = orig_v[k]
                shutil.copyfile(src_s / "compact-gc.log", dst_s / "compact-gc.log")
                shutil.copyfile(src_s / "compact-gc.families.jsonl", dst_s / "compact-gc.families.jsonl")
                shutil.copyfile(src_s / "compact-gc.cases.jsonl", dst_s / "compact-gc.cases.jsonl")
                (dst_s / "matrix-compact-gc").mkdir(parents=True, exist_ok=True)
                shutil.copyfile(src_s / "matrix-compact-gc/rows.jsonl", dst_s / "matrix-compact-gc/rows.jsonl")
                (dst_s / "verification.json").write_text(json.dumps(new_v))
            shutil.rmtree(ncg_ok / "tmp-sharded")
            # Snapshot the clean 9-artifact fixture BEFORE ok_ncg creates ncg_ok/assembled/.
            ncg_missing_jsonl = base / "ncg-missing-jsonl"
            shutil.copytree(ncg_ok, ncg_missing_jsonl)
            self.assertEqual(len(list(ncg_missing_jsonl.iterdir())), 9)
            self.assertFalse((ncg_missing_jsonl / "assembled").exists())
            ok_ncg = subprocess.run(
                ["bash", str(repo / "tools/release/package.sh"), "--backend=mlf-ncg",
                 str(ncg_ok), str(base / "out-ncg-ok")],
                cwd=repo, env=clean_env(), capture_output=True, text=True,
            )
            self.assertEqual(ok_ncg.returncode, 0, ok_ncg.stderr)
            self.assertIn("--backend=mlf-ncg", smoke_log.read_text(encoding="utf-8"))

            mismatch = r"/dev/fd/\d+ /dev/fd/\d+ differ:|cmp: EOF on /dev/fd/\d+"
            for change, diagnostic in (
                ("stale", r"computed checksum did NOT match"),
                ("missing", r"tests/mlf\.toml: No such file"),
                ("extra", mismatch),
            ):
                with self.subTest(source_change=change):
                    checkout = shutil.copytree(repo, base / f"repo-{change}")
                    artifacts = shutil.copytree(ncg_missing_jsonl, base / f"ncg-{change}")
                    out = base / f"out-{change}"
                    rejected = subprocess.run(
                        ["bash", "tools/release/package.sh", "--backend=mlf-ncg", str(artifacts), str(out)],
                        cwd=checkout, env=clean_env(LC_ALL="C", MLF_TEST_SOURCE_CHANGE=change),
                        capture_output=True, text=True,
                    )
                    self.assertNotEqual(rejected.returncode, 0)
                    self.assertIn("UNIT_EVIDENCE_OK", rejected.stdout)
                    self.assertRegex(rejected.stdout + rejected.stderr, diagnostic)
                    self.assertFalse(out.exists())

            # Reject verification.json whose .sources omits a checked-in .jsonl input,
            # verifying the failure happens specifically at the .sources cmp gate (not earlier).
            sources_no_jsonl = {k: v for k, v in expected_sources.items() if k != "tests/golden/parity/manifest.jsonl"}
            for part in ("unit", "packages", "self-host", "parity", "backends-shard-1", "backends-shard-2", "backends-shard-3", "backends-shard-4", "port"):
                vp = ncg_missing_jsonl / f"native-{platform}-{part}/compiler-tests/{part}/verification.json"
                vd = json.loads(vp.read_text())
                vd["sources"] = sources_no_jsonl
                vp.write_text(json.dumps(vd))
            rej_missing_jsonl = subprocess.run(
                ["bash", str(repo / "tools/release/package.sh"), "--backend=mlf-ncg",
                 str(ncg_missing_jsonl), str(base / "out-missing-jsonl")],
                cwd=repo, env=clean_env(), capture_output=True, text=True,
            )
            self.assertNotEqual(rej_missing_jsonl.returncode, 0)
            self.assertTrue((ncg_missing_jsonl / "assembled").is_dir())
            self.assertIn("UNIT_EVIDENCE_OK", rej_missing_jsonl.stdout)
            self.assertRegex(rej_missing_jsonl.stdout + rej_missing_jsonl.stderr, mismatch)
            self.assertFalse((base / "out-missing-jsonl").exists())

    def test_package_sh_sources_match_compiler_tests(self):
        compiler_tests = (ROOT / "tests/Tests/CompilerTests.hs").read_text(encoding="utf-8")
        package_sh = PACKAGE_SH.read_text(encoding="utf-8")

        m_ct_prune = re.search(
            r"walk\s*::.*?O\.words\s+\"([^\"]+)\"",
            compiler_tests,
            re.S,
        )
        self.assertIsNotNone(m_ct_prune)
        ct_pruned = set(m_ct_prune.group(1).split())

        m_ct_src = re.search(
            r"sources\s*::.*?O\.words\s+\"([^\"]+)\".*?O\.starts\s+\(r\s+\+\+\s+\"/benchmarks/\"\).*?O\.words\s+\"([^\"]+)\".*?B\.hashFiles\s+\(S\.append\s+paths\s+\[([^\]]+)\]\)",
            compiler_tests,
            re.S,
        )
        self.assertIsNotNone(m_ct_src)
        ct_dirs = m_ct_src.group(1).split()
        ct_suffixes = set(m_ct_src.group(2).split())
        ct_extras = set(re.findall(r'r\s*\+\+\s*"/([^"]+)"', m_ct_src.group(3)))

        m_pkg = re.search(
            r"cmp <\(jq -r '\.sources \| keys\[\]' \"\$base\" \| LC_ALL=C sort\) <\(\n"
            r"  \{ find ([^\n\\]+)\\\n"
            r"    -type d \\\( ([^)]+) \\\) -prune -o \\\n"
            r"    -type f \\\( ([^)]+) \\\) -print\n"
            r"    printf '%s\\n' ([^;]+); \} \| LC_ALL=C sort\n"
            r"\)",
            package_sh,
        )
        self.assertIsNotNone(m_pkg, "could not locate package.sh .sources cmp block")
        pkg_dirs = m_pkg.group(1).strip().split()
        pkg_pruned = set(re.findall(r"-name\s+([^\s)]+)", m_pkg.group(2)))
        pkg_pred = m_pkg.group(3)
        self.assertIn("-path 'benchmarks/*'", pkg_pred)
        pkg_suffixes = {s[1:] for s in re.findall(r"-name\s+'(\*[^']+)'", pkg_pred)}
        pkg_extras = set(m_pkg.group(4).strip().split())

        self.assertEqual(pkg_dirs, ct_dirs)
        self.assertEqual(pkg_pruned, ct_pruned)
        self.assertEqual(pkg_suffixes, ct_suffixes)
        self.assertIn(".jsonl", pkg_suffixes)
        self.assertIn(".toml", pkg_suffixes)
        self.assertEqual(pkg_extras, ct_extras)

        # Run the exact package.sh find command on ROOT and compare byte-for-byte
        # against an independent Python walk matching CompilerTests.hs:sources.
        pkg_cmd = (
            f"{{ find {' '.join(pkg_dirs)} "
            f"-type d \\( {m_pkg.group(2)} \\) -prune -o "
            f"-type f \\( {pkg_pred} \\) -print; "
            f"printf '%s\\n' {' '.join(sorted(pkg_extras))}; }} | LC_ALL=C sort"
        )
        pkg_out = subprocess.check_output(
            ["bash", "-c", pkg_cmd], cwd=ROOT, env=clean_env(LC_ALL="C"),
        )
        ct_paths = []
        for root_dir in ct_dirs:
            for dirpath, dirnames, filenames in os.walk(ROOT / root_dir, followlinks=False):
                dirnames[:] = [d for d in dirnames if d not in ct_pruned]
                for fname in filenames:
                    full = Path(dirpath) / fname
                    if full.is_symlink():
                        continue
                    rel = full.relative_to(ROOT).as_posix()
                    if rel.startswith("benchmarks/") or any(rel.endswith(s) for s in ct_suffixes):
                        ct_paths.append(rel)
        ct_paths.extend(ct_extras)
        ct_out = ("\n".join(sorted(ct_paths)) + "\n").encode("utf-8")
        self.assertEqual(pkg_out, ct_out)
        for name in ("tests/golden/parity/manifest.jsonl", *NESTED_MANIFESTS, *TOOL_MANIFESTS):
            self.assertIn(name, ct_paths)
            self.assertTrue((ROOT / name).is_file(), name)

    def test_shared_port_other_ncg_export_import_and_override_rejection(self):
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp).resolve()
            repo = base / "repo"
            (repo / "tools/release").mkdir(parents=True)
            shutil.copy2(ROOT / "tools/release/shared-port.sh", repo / "tools/release/shared-port.sh")
            (repo / ".gitignore").write_text(".mlf-build\n", encoding="utf-8")
            (repo / "tools/release/shared-candidate.sh").write_text("#!/bin/sh\nexit 0\n")
            (repo / "tools/release/shared-candidate.sh").chmod(0o755)
            subprocess.run(["git", "init", "-q"], cwd=repo, check=True)
            subprocess.run(["git", "add", "."], cwd=repo, check=True)
            subprocess.run(
                ["git", "-c", "user.name=T", "-c", "user.email=t@example.invalid", "commit", "-qm", "init"],
                cwd=repo, check=True,
            )
            emlf = repo / ".mlf-build/bin/emlf"
            mlfpkg = repo / ".mlf-build/bin/mlfpkg"
            emlf.parent.mkdir(parents=True)
            emlf.write_text("e")
            mlfpkg.write_text("m")
            ch, mh = sha_file(emlf), sha_file(mlfpkg)
            write_json(repo / ".mlf-build/shared-candidate/manifest.json", {
                "inputs": {str(emlf): ch, str(mlfpkg): mh},
            })
            port_key = "a" * 64
            port_bin = repo / ".mlf-build/cache" / port_key / "program"
            port_bin.parent.mkdir(parents=True)
            port_bin.write_text("port")
            write_json(repo / ".mlf-build/prerequisites/tests/build-report.json", {
                "builds": [{"kind": "executable mlf-tests:port", "key": port_key}],
            })
            producer = repo / ".mlf-build/compiler-tests/port-prepare-other"
            producer.mkdir(parents=True)
            fixtures = [f"Fix{i}" for i in range(22)]
            builds = []
            targets = []
            target_hashes = {}
            for i, fx in enumerate(fixtures):
                key = f"{i:064x}"
                tdir = repo / ".mlf-build/cache" / key
                tdir.mkdir(parents=True)
                tfile = tdir / "target.xmlf"
                tfile.write_text(f"fixture {fx}\n")
                thash = sha_file(tfile)
                checks_file = tdir / "target.xmlf.checks.json"
                write_json(checks_file, {
                    "format": 1,
                    "fixture": fx,
                    "target_sha256": thash,
                    "entry_type": "IO ()",
                    "checks": ["independent-type", "inferred-type", "serialization-erasure", "transported-type"],
                })
                builds.append({"kind": f"checked port target {fx}", "key": key})
                targets.append({
                    "fixture": fx,
                    "target": f".mlf-build/cache/{key}/target.xmlf",
                    "target_sha256": thash,
                    "checks_sha256": sha_file(checks_file),
                })
                target_hashes[fx] = thash
            write_json(producer / "verification.json", {
                "complete": True,
                "implementation": "MLF",
                "group": "port-prepare-other",
                "backend": "mlf-ncg",
                "compiler_sha256": ch,
                "manager_sha256": mh,
                "requested_profiles": [],
                "sources": {"a.hs": "1" * 64},
                "prepared_port": {"targets": 22, "target_hashes": target_hashes},
            })
            write_json(producer / "prepared-port.json", {
                "sources": {"a.hs": "1" * 64},
                "checker_sha256": sha_file(port_bin),
                "targets": targets,
            })
            write_json(producer / "port-preparation/build-report.json", {
                "complete": True,
                "implementation": "MLF",
                "toolchain": {"backend": "mlf-ncg"},
                "builds": builds,
            })
            write_json(producer / "suite-build/build-report.json", {
                "complete": True,
                "implementation": "MLF",
                "toolchain": {"backend": "mlf-ncg"},
            })

            exp = subprocess.run(
                ["bash", str(repo / "tools/release/shared-port.sh"), "export", "--backend=mlf-ncg", "other"],
                cwd=repo, env=clean_env(), capture_output=True, text=True,
            )
            self.assertEqual(exp.returncode, 0, exp.stderr)
            # Clean producer files and cache keys, then import.
            for b in builds:
                shutil.rmtree(repo / ".mlf-build/cache" / b["key"])
            shutil.rmtree(producer)
            imp = subprocess.run(
                ["bash", str(repo / "tools/release/shared-port.sh"), "import", "--backend=mlf-ncg", "other"],
                cwd=repo, env=clean_env(), capture_output=True, text=True,
            )
            self.assertEqual(imp.returncode, 0, imp.stderr)

            # Reinserting backend-crates override into port-preparation must fail export.
            shutil.rmtree(repo / ".mlf-build/shared-port/other")
            pp = producer / "port-preparation/build-report.json"
            pd = json.loads(pp.read_text())
            pd["toolchain"]["backend-crates"] = {"mlf-backend-drivers/0.3.0/target-llvm": "llvm"}
            pp.write_text(json.dumps(pd))
            bad_exp = subprocess.run(
                ["bash", str(repo / "tools/release/shared-port.sh"), "export", "--backend=mlf-ncg", "other"],
                cwd=repo, env=clean_env(), capture_output=True, text=True,
            )
            self.assertNotEqual(bad_exp.returncode, 0)

    def test_run_benchmarks_candidate_backend_propagation(self):
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp).resolve()
            repo = base / "repo"
            (repo / "tools/release").mkdir(parents=True)
            (repo / "tools/testing").mkdir(parents=True)
            (repo / "tools/bench").mkdir(parents=True)
            (repo / "runtime").mkdir(parents=True)
            (repo / "benchmarks").mkdir(parents=True)
            (repo / ".github").mkdir(parents=True)
            (repo / "examples").mkdir(parents=True)
            (repo / ".mlf-build/bin").mkdir(parents=True)
            (repo / ".mlf-build/shared-candidate").mkdir(parents=True)
            shutil.copy2(ROOT / "tools/release/run-benchmarks.sh", repo / "tools/release/run-benchmarks.sh")
            (repo / "tools/release/native-environment.sh").write_text(":\n")
            (repo / "tools/testing/run.py").write_text("#!/usr/bin/env python3\n")
            (repo / "runtime/mlf_runtime.c").write_text("/* rt */\n")
            (repo / "examples/io-hello.emlf").write_text("main = 0\n")
            (repo / ".github/macos-dependencies.env").write_text("")
            (repo / ".mlf-build/shared-candidate/manifest.json").write_text("{}\n")
            (repo / "benchmarks").mkdir(exist_ok=True)
            manifest_toml.write(repo / "benchmarks/manifest.toml", {"workloads": [{"name": "regex-redux", "pkg_config_versions": {"libpcre2-8": "10.0"}}]})
            (repo / "tools/bench/configure-backend.cjs").write_text("")
            (repo / "tools/release/verify-benchmarks.mjs").write_text("")
            (repo / "tools/release/time-command.sh").write_text('#!/bin/sh\nshift 2\n"$@"\n')
            (repo / "tools/release/time-command.sh").chmod(0o755)
            calls_log = base / "verify-calls.log"
            (repo / "tools/release/shared-candidate.sh").write_text(
                f"#!/bin/sh\nprintf '%s\\n' \"$*\" >> {str(calls_log)!r}\n"
                'if [ "${FAIL_ON_BACKEND:-}" = "$*" ]; then exit 9; fi\nexit 0\n'
            )
            (repo / "tools/release/shared-candidate.sh").chmod(0o755)
            emlf_calls = base / "emlf-calls.log"
            emlf = repo / ".mlf-build/bin/emlf"
            emlf.write_text(
                f"#!/bin/sh\nprintf '%s\\n' \"$*\" >> {str(emlf_calls)!r}\n"
                'obj=""\nprev=""\nemit_obj=0\n'
                'for a in "$@"; do\n'
                '  if [ "$a" = "--emit-llvm-gc" ]; then echo "unexpected --emit-llvm-gc" >&2; exit 7; fi\n'
                '  if [ "$a" = "--emit-object" ]; then emit_obj=1; fi\n'
                '  if [ "$prev" = "--object" ]; then obj="$a"; fi\n'
                '  prev="$a"\n'
                'done\n'
                'if [ "$emit_obj" -eq 1 ] && [ -n "$obj" ]; then printf "OBJ" > "$obj"; exit 0; fi\n'
                'exit 8\n'
            )
            emlf.chmod(0o755)
            mlfpkg_calls = base / "mlfpkg-calls.log"
            bench_env_log = base / "bench-env.log"
            mlfpkg = repo / ".mlf-build/bin/mlfpkg"
            mlfpkg.write_text(
                f"#!/bin/sh\nprintf '%s\\n' \"$*\" >> {str(mlfpkg_calls)!r}\n"
                'out=""\nprev=""\nfor a in "$@"; do if [ "$prev" = "--build-dir" ]; then out="$a"; fi; prev="$a"; done\n'
                'if [ -n "$out" ]; then mkdir -p "$out/bin"\n'
                '  cat > "$out/bin/build-linker" <<\'EOF\'\n#!/bin/sh\nexit 0\nEOF\nchmod +x "$out/bin/build-linker"\n'
                f'  cat > "$out/bin/bench" <<\'EOF\'\n#!/bin/sh\nmkdir -p "$2"\n'
                f'printf "WB=%s SL=%s SLK=%s GCS=%s NCGP=%s GCV=%s\\n" "${{MLF_BENCH_WORKLOAD_BACKEND:-}}" "${{MLF_BENCH_STREAM_LLVM:-}}" "${{MLF_BENCH_STREAM_LINK:-}}" "${{MLF_GC_STATS:-}}" "${{MLF_NCG_PROFILE:-}}" "${{MLF_GC_VERIFY:-}}" > {str(bench_env_log)!r}\n'
                'printf \'{"runtime_mode":"precompiled-archive","workload_backend":"mlf-ncg"}\\n\' > "$2/results.json"\nEOF\nchmod +x "$out/bin/bench"\n'
                'fi\nexit 0\n'
            )
            mlfpkg.chmod(0o755)
            node_calls = base / "node-calls.log"
            fake_bin = base / "fake-bin"
            fake_bin.mkdir()
            for cmd, body in (
                ("uname", 'case "${1:-}" in -s) echo Darwin ;; -m) echo arm64 ;; *) echo "Darwin arm64" ;; esac'),
                ("brew", f"echo {str(base / 'llvm')!r}"),
                ("pkg-config", "echo 10.0"),
                ("sw_vers", "echo macOS"),
                ("sysctl", "echo ok"),
                ("node", f"printf '%s\\n' \"$*\" >> {str(node_calls)!r}\nexit 0"),
            ):
                p = fake_bin / cmd
                p.write_text(f"#!/bin/sh\n{body}\n")
                p.chmod(0o755)
            shasum_bin = fake_bin / "shasum"
            shasum_bin.write_text(
                f"#!{sys.executable}\n"
                "import hashlib, pathlib, sys\n"
                "args = sys.argv[1:]\n"
                "if len(args) >= 2 and args[0] == '-a' and args[1] == '256':\n"
                "    args = args[2:]\n"
                "if args and args[0] == '-c':\n"
                "    for raw in pathlib.Path(args[1]).read_text(encoding='utf-8').splitlines():\n"
                "        if not raw.strip():\n"
                "            continue\n"
                "        expected, path = raw.split('  ', 1)\n"
                "        actual = hashlib.sha256(pathlib.Path(path).read_bytes()).hexdigest()\n"
                "        if actual != expected:\n"
                "            sys.exit(1)\n"
                "    sys.exit(0)\n"
                "for path in args:\n"
                "    digest = hashlib.sha256(pathlib.Path(path).read_bytes()).hexdigest()\n"
                "    print(f'{digest}  {path}')\n",
                encoding="utf-8",
            )
            shasum_bin.chmod(0o755)
            (base / "llvm/bin").mkdir(parents=True)
            cl = base / "llvm/bin/clang"
            cl.write_text("#!/bin/sh\necho clang\n")
            cl.chmod(0o755)
            subprocess.run(["git", "init", "-q"], cwd=repo, check=True)
            subprocess.run(["git", "add", "."], cwd=repo, check=True)
            subprocess.run(
                ["git", "-c", "user.name=T", "-c", "user.email=t@example.invalid", "commit", "-qm", "init"],
                cwd=repo, check=True,
            )

            base_env = clean_env(PATH=f"{fake_bin}:{os.environ['PATH']}")
            for label, extra_env, expected_lines in (
                ("ncg", {"MLF_QUALIFICATION_BACKEND": "mlf-ncg", "MLF_GC_STATS": "1", "MLF_NCG_PROFILE": "1", "MLF_GC_VERIFY": "1"}, ["verify --backend=mlf-ncg", "verify --backend=mlf-ncg"]),
                ("default-ncg", {}, ["verify --backend=mlf-ncg", "verify --backend=mlf-ncg"]),
            ):
                for log in (calls_log, emlf_calls, mlfpkg_calls, node_calls, bench_env_log):
                    log.unlink(missing_ok=True)
                shutil.rmtree(repo / ".mlf-build/benchmark-game", ignore_errors=True)
                env = dict(base_env)
                env.pop("MLF_QUALIFICATION_BACKEND", None)
                env.update(extra_env)
                res = subprocess.run(["bash", str(repo / "tools/release/run-benchmarks.sh")], cwd=repo, env=env, capture_output=True, text=True)
                self.assertEqual(res.returncode, 0, f"{label}: {res.stderr}")
                self.assertEqual(calls_log.read_text(encoding="utf-8").splitlines(), expected_lines)
                self.assertIn("--emit-object --object", emlf_calls.read_text(encoding="utf-8"))
                pkg_text = mlfpkg_calls.read_text(encoding="utf-8")
                self.assertIn("--backend=mlf-ncg", pkg_text)
                self.assertNotIn("build-backend", pkg_text)
                node_text = node_calls.read_text(encoding="utf-8")
                self.assertIn("--prestart-link", node_text)
                self.assertNotIn("--single-process", node_text)
                self.assertIn("verify-benchmarks.mjs --gate", node_text)
                self.assertIn("gate.json.tmp", node_text)
                self.assertEqual(bench_env_log.read_text(encoding="utf-8").strip(), "WB=mlf-ncg SL= SLK=1 GCS= NCGP= GCV=")
                self.assertFalse((repo / ".mlf-build/benchmark-game/gate.json.tmp").exists())
                gate = json.loads((repo / ".mlf-build/benchmark-game/gate.json").read_text(encoding="utf-8"))
                self.assertEqual(gate["candidate_backend"], "mlf-ncg")
                self.assertEqual(gate["workload_backend"], "mlf-ncg")
                self.assertEqual(gate["status"], "passed")
                self.assertTrue(gate["complete"])

            # Legacy llvm and invalid backends are rejected before any verify call.
            for rejected in ("llvm", "cpp-ncg"):
                calls_log.unlink(missing_ok=True)
                shutil.rmtree(repo / ".mlf-build/benchmark-game", ignore_errors=True)
                bad = subprocess.run(
                    ["bash", str(repo / "tools/release/run-benchmarks.sh")],
                    cwd=repo, env=dict(base_env, MLF_QUALIFICATION_BACKEND=rejected), capture_output=True, text=True,
                )
                self.assertEqual(bad.returncode, 2, rejected)
                self.assertFalse(calls_log.exists(), rejected)

            # Mismatch at initial verify stops before measurement.
            calls_log.unlink(missing_ok=True)
            shutil.rmtree(repo / ".mlf-build/benchmark-game", ignore_errors=True)
            mis = subprocess.run(
                ["bash", str(repo / "tools/release/run-benchmarks.sh")],
                cwd=repo, env=dict(base_env, MLF_QUALIFICATION_BACKEND="mlf-ncg", FAIL_ON_BACKEND="verify --backend=mlf-ncg"),
                capture_output=True, text=True,
            )
            self.assertNotEqual(mis.returncode, 0)
            self.assertEqual(calls_log.read_text(encoding="utf-8").splitlines(), ["verify --backend=mlf-ncg"])
            self.assertFalse((repo / ".mlf-build/benchmark-game").exists())

    def test_verify_release_archives_positive_and_negatives(self):
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp)
            version = "0.3.0"
            commit = "c" * 40

            def write_archives(dest, *, override_backend=None, override_commit=None,
                               tamper_bin=False, extra_file=False):
                dest.mkdir(parents=True, exist_ok=True)
                for plat in ("macos-arm64", "linux-x64", "linux-arm64", "windows-x64"):
                    root_name = f"mlf-{version}-{plat}"
                    bins = (
                        {
                            "bin/emlf.exe": b"emlf-win",
                            "bin/mlfpkg.exe": b"mlfpkg-win",
                            "bin/mlf-host.exe": b"host-win",
                            "bin/mlf-build-runner.exe": b"runner-win",
                        }
                        if plat == "windows-x64"
                        else {
                            "libexec/emlf": b"emlf-" + plat.encode(),
                            "libexec/mlfpkg": b"mlfpkg-" + plat.encode(),
                            "libexec/mlf-build-runner": b"runner-" + plat.encode(),
                        }
                    )
                    meta = {
                        "schema_version": 1,
                        "version": version,
                        "commit": override_commit or commit,
                        "platform": plat,
                        "build_runner_protocol": 1,
                        "compiler_sha256": sha_bytes(bins["bin/emlf.exe" if plat == "windows-x64" else "libexec/emlf"]),
                        "manager_sha256": sha_bytes(bins["bin/mlfpkg.exe" if plat == "windows-x64" else "libexec/mlfpkg"]),
                        "build_runner_sha256": sha_bytes(bins["bin/mlf-build-runner.exe" if plat == "windows-x64" else "libexec/mlf-build-runner"]),
                    }
                    if plat == "windows-x64":
                        meta["host_helper_sha256"] = sha_bytes(bins["bin/mlf-host.exe"])
                    bval = override_backend.get(plat, "mlf-ncg") if isinstance(override_backend, dict) else (override_backend or "mlf-ncg")
                    if bval != "<omit>":
                        meta["backend"] = bval
                    if tamper_bin and plat == "linux-x64":
                        bins["libexec/emlf"] = b"tampered"
                    files = {
                        **bins,
                        "COMMIT": ((override_commit or commit) + "\n").encode("utf-8"),
                        "VERSION": (version + "\n").encode("utf-8"),
                        "release.json": (json.dumps(meta) + "\n").encode("utf-8"),
                    }
                    sums = "".join(f"{sha_bytes(files[k])}  ./{k}\n" for k in sorted(files))
                    files["CHECKSUMS"] = sums.encode("utf-8")
                    if plat == "windows-x64":
                        with zipfile.ZipFile(dest / f"{root_name}.zip", "w") as zf:
                            for rel, body in files.items():
                                zf.writestr(f"{root_name}/{rel}", body)
                    else:
                        with tarfile.open(dest / f"{root_name}.tar.gz", "w:gz") as tf:
                            for rel, body in files.items():
                                info = tarfile.TarInfo(f"{root_name}/{rel}")
                                info.size = len(body)
                                tf.addfile(info, io.BytesIO(body))
                if extra_file:
                    (dest / "extra.tar.gz").write_bytes(b"extra")

            good = base / "good"
            write_archives(good)
            out_sums = base / "SHA256SUMS"
            ok = subprocess.run(
                [sys.executable, "-B", str(VERIFY_ARCHIVES), "--flat", "--version", version,
                 "--source", commit, "--backend", "mlf-ncg", "--checksums-out", str(out_sums), str(good)],
                env=clean_env(), capture_output=True, text=True,
            )
            self.assertEqual(ok.returncode, 0, ok.stderr)
            self.assertEqual(len(out_sums.read_text().splitlines()), 4)

            for name, kwargs in (
                ("missing-backend", {"override_backend": {"windows-x64": "<omit>"}}),
                ("llvm-backend", {"override_backend": {"linux-x64": "llvm"}}),
                ("arm64-backend", {"override_backend": {"linux-arm64": "llvm"}}),
                ("wrong-commit", {"override_commit": "d" * 40}),
                ("tampered-binary", {"tamper_bin": True}),
                ("extra-archive", {"extra_file": True}),
            ):
                bad_dir = base / name
                write_archives(bad_dir, **kwargs)
                bad = subprocess.run(
                    [sys.executable, "-B", str(VERIFY_ARCHIVES), "--flat", "--version", version,
                     "--source", commit, "--backend", "mlf-ncg", str(bad_dir)],
                    env=clean_env(), capture_output=True, text=True,
                )
                with self.subTest(case=name):
                    self.assertNotEqual(bad.returncode, 0, f"expected failure for {name}")

    def test_command_sh_template_matches_package_os(self):
        command_sh = (ROOT / "tools/release/command.sh").read_bytes()
        self.assertTrue(command_sh.endswith(b"\n"), "command.sh must end with LF")
        os_hs = (ROOT / "libraries/mlf-package-core/Package/OS.hs").read_text(encoding="utf-8")
        match = re.search(
            r"^commandShTemplate :: String\ncommandShTemplate =\n((?:  [^\n]*\n)+)",
            os_hs,
            re.MULTILINE,
        )
        self.assertIsNotNone(match, "commandShTemplate binding missing in Package/OS.hs")
        block = match.group(1)
        literals = re.findall(r'"((?:[^"\\]|\\.)*)"', block)
        self.assertTrue(literals, "commandShTemplate contained no string literals")
        decoded = "".join(json.loads(f'"{lit}"') for lit in literals).encode("utf-8")
        self.assertEqual(
            decoded,
            command_sh,
            "Package/OS.hs commandShTemplate drifted from tools/release/command.sh",
        )

    def test_smoke_sh_verifies_unwrapped_compiler_identity(self):
        smoke = (ROOT / "tools/release/smoke.sh").read_text(encoding="utf-8")
        self.assertIn('MLF_COMPILER="$bin/emlf"', smoke)
        self.assertIn('env -u MLF_COMPILER PATH="$bin:$PATH" mlfpkg', smoke)
        self.assertIn("pwd -P", smoke)
        self.assertIn(".compiler_sha256", smoke)
        self.assertIn(".toolchain.compiler.sha256 == $expected_sha", smoke)
        self.assertIn('.toolchain.compiler.path == $expected_path', smoke)
        self.assertIn('endswith("/libexec/emlf")', smoke)
        self.assertIn('$work/pkg-build/build-report.json', smoke)
        self.assertIn('$work/pkg-build-path/build-report.json', smoke)


if __name__ == "__main__":
    unittest.main()
