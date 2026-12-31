#!/usr/bin/env python3
"""Unit and process-supervision tests for concurrent M4 chains in ncg-x86_64-m3-m4/run.py."""

import copy
import json
import os
from pathlib import Path
import re
import shutil
import signal
import struct
import subprocess
import sys
import tempfile
import textwrap
import threading
import time
import unittest
from unittest import mock

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
sys.path.insert(0, str(HERE))
import run as m3m4  # noqa: E402

CRATES = [
    f"mlf-foundation/{m3m4.VERSION}/library",
    f"mlf-language-core/{m3m4.VERSION}/library",
    f"mlf-frontend/{m3m4.VERSION}/library",
    f"mlf-xmlf/{m3m4.VERSION}/library",
    f"mlf-inference/{m3m4.VERSION}/library",
    f"mlf-crates/{m3m4.VERSION}/library",
    f"mlf-llvm-core/{m3m4.VERSION}/library",
    f"mlf-llvm/{m3m4.VERSION}/library",
    f"mlf-artifacts/{m3m4.VERSION}/library",
    f"mlf-sessions/{m3m4.VERSION}/library",
    f"mlf-interpreter/{m3m4.VERSION}/library",
    f"mlf-async/{m3m4.VERSION}/library",
    f"mlf-package-core/{m3m4.VERSION}/library",
    f"mlf-compiler-image/{m3m4.VERSION}/library",
    m3m4.ROOT_CRATE_ID,
]


def _extract_workflow_jq(workflow_rel: str) -> str:
    """Extract the exact jq -e '...' filter verifying report.json from a workflow file."""
    text = (ROOT / workflow_rel).read_text(encoding="utf-8")
    match = re.search(
        r"jq -e '([^']*)'\s+\"\$PWD/\.mlf-build/ncg-x86_64-m3-m4/report\.json\"",
        text,
        re.DOTALL,
    )
    if match is None:
        raise RuntimeError(f"could not locate report.json jq filter in {workflow_rel}")
    return match.group(1)


def _host_object_bytes(tag: bytes) -> bytes:
    host_fmt, _ = m3m4.host_spec()
    if host_fmt == "macho-arm64":
        header = struct.pack("<II", 0xFEEDFACF, 0x0100000C) + b"\x00" * 24
    elif host_fmt == "elf64-x86_64":
        header = b"\x7fELF\x02\x01\x01" + b"\x00" * 9 + struct.pack("<HH", 1, 62) + b"\x00" * 12
    elif host_fmt == "elf64-arm64":
        header = b"\x7fELF\x02\x01\x01" + b"\x00" * 9 + struct.pack("<HH", 1, 183) + b"\x00" * 12
    else:
        raise RuntimeError(f"unsupported host_fmt {host_fmt}")
    return header + tag


def _pid_alive(pid: int) -> bool:
    try:
        os.kill(pid, 0)
        return True
    except ProcessLookupError:
        return False
    except PermissionError:
        return True


def _wait_pid_dead(pid: int, timeout: float = 3.0) -> bool:
    deadline = time.monotonic() + timeout
    while time.monotonic() < deadline:
        if not _pid_alive(pid):
            return True
        time.sleep(0.02)
    return not _pid_alive(pid)


def _write_executable(path: Path, body: str) -> Path:
    path.write_text(body, encoding="utf-8")
    path.chmod(0o755)
    return path


def _make_fake_toolchain(
    root: Path,
    log_path: Path,
    *,
    smoke_log_path: Path | None = None,
    barrier_dir: Path | None = None,
    fail_stage: str | None = None,
    fail_schedule: str | None = None,
    hang_schedule: str | None = None,
    grandchild_ready: Path | None = None,
    writer_output: Path | None = None,
    simulate_scope_escape: bool = False,
) -> dict[str, Path]:
    """Create deterministic fake emlf, mlfpkg, clang, runner and runtime for M3/M4 tests."""
    host_fmt, _ = m3m4.host_spec()
    parts_bytes = _host_object_bytes(b"parts-object-fixed")
    smoke_log_str = str(smoke_log_path) if smoke_log_path is not None else ""

    emlf_script = _write_executable(
        root / "seed-emlf",
        textwrap.dedent(
            f"""\
            #!{sys.executable}
            import json, os, sys
            from pathlib import Path
            args = sys.argv[1:]
            if args == ["--implementation-identity"]:
                print({m3m4.GHC_IDENTITY!r})
                raise SystemExit(0)
            if args[:2] == ["--run", "--expr"]:
                sys.stdout.write("42\\n")
                raise SystemExit(0)
            if "--emit-object" in args:
                obj = Path(args[args.index("--object") + 1])
                obj.parent.mkdir(parents=True, exist_ok=True)
                obj.write_bytes({parts_bytes!r})
                raise SystemExit(0)
            raise SystemExit(2)
            """
        ),
    )

    native_emlf_template = textwrap.dedent(
        f"""\
        #!{sys.executable}
        import json, os, sys
        from pathlib import Path
        args = sys.argv[1:]
        if args == ["--implementation-identity"]:
            print({m3m4.NATIVE_IDENTITY!r})
            raise SystemExit(0)
        if args[:2] == ["--run", "--expr"]:
            sys.stdout.write("42\\n")
            raise SystemExit(0)
        if "--emit-object" in args:
            obj = Path(args[args.index("--object") + 1])
            obj.parent.mkdir(parents=True, exist_ok=True)
            obj.write_bytes({parts_bytes!r})
            smoke_log = os.environ.get("MLF_TEST_SMOKE_LOG", "")
            if smoke_log:
                with open(smoke_log, "a", encoding="utf-8") as sf:
                    sf.write(json.dumps({{
                        "smoke_dir": str(obj.parent.resolve()),
                        "source_cache_dir": os.environ.get("MLF_SOURCE_CACHE_DIR", ""),
                        "tmpdir": os.environ.get("TMPDIR", ""),
                    }}) + "\\n")
            raise SystemExit(0)
        raise SystemExit(2)
        # fingerprint: {{FINGERPRINT}}
        """
    )

    clang_script = _write_executable(
        root / "fake-clang",
        textwrap.dedent(
            f"""\
            #!{sys.executable}
            import sys
            if "--version" in sys.argv[1:]:
                print("fake clang 18.1.3")
            elif "-dumpmachine" in sys.argv[1:]:
                print("x86_64-pc-linux-gnu")
            """
        ),
    )
    runner_script = _write_executable(root / "fake-runner", f"#!{sys.executable}\n")
    runtime_file = root / "mlf_runtime.c"
    runtime_file.write_text("/* fake runtime */\n", encoding="utf-8")

    mlfpkg_script = _write_executable(
        root / "fake-mlfpkg",
        textwrap.dedent(
            f"""\
            #!{sys.executable}
            import hashlib, json, os, signal, struct, subprocess, sys, time
            from pathlib import Path

            CRATES = {CRATES!r}
            ROOT_CRATE_ID = {m3m4.ROOT_CRATE_ID!r}
            HOST_FMT = {host_fmt!r}
            LOG_PATH = Path({str(log_path)!r})
            BARRIER_DIR = Path({str(barrier_dir)!r}) if {barrier_dir is not None!r} else None
            FAIL_STAGE = {fail_stage!r}
            FAIL_SCHEDULE = {fail_schedule!r}
            HANG_SCHEDULE = {hang_schedule!r}
            GRANDCHILD_READY = Path({str(grandchild_ready)!r}) if {grandchild_ready is not None!r} else None
            WRITER_OUTPUT = Path({str(writer_output)!r}) if {writer_output is not None!r} else None
            SIMULATE_SCOPE_ESCAPE = {simulate_scope_escape!r}
            NATIVE_TEMPLATE = {native_emlf_template!r}

            def obj_bytes(tag: bytes) -> bytes:
                if HOST_FMT == "macho-arm64":
                    hdr = struct.pack("<II", 0xFEEDFACF, 0x0100000C) + b"\\x00" * 24
                elif HOST_FMT == "elf64-x86_64":
                    hdr = b"\\x7fELF\\x02\\x01\\x01" + b"\\x00" * 9 + struct.pack("<HH", 1, 62) + b"\\x00" * 12
                else:
                    hdr = b"\\x7fELF\\x02\\x01\\x01" + b"\\x00" * 9 + struct.pack("<HH", 1, 183) + b"\\x00" * 12
                return hdr + tag

            def sha_bytes(b: bytes) -> str:
                return hashlib.sha256(b).hexdigest()

            def sha_file(p: Path) -> str:
                return sha_bytes(p.read_bytes())

            args = sys.argv[1:]
            if args == ["--implementation-identity"]:
                print("MLF/shared-haskell-v1 GHC")
                raise SystemExit(0)

            def opt(flag):
                return args[args.index(flag) + 1]

            compiler = Path(opt("--compiler"))
            build_dir = Path(opt("--build-dir"))
            cache_dir = Path(opt("--cache-dir"))
            jobs = int(opt("--jobs"))
            schedule = opt("--schedule")
            backend = next(a.split("=", 1)[1] for a in args if a.startswith("--backend="))
            overrides = {{}}
            for i, tok in enumerate(args):
                if tok == "--backend-crate":
                    cid, be = args[i + 1].split("=", 1)
                    overrides[cid] = be

            stage_name = build_dir.parent.name
            start_ts = time.monotonic()

            if HANG_SCHEDULE and schedule == HANG_SCHEDULE:
                # Mirror runtime/mlf_system.h:145-151,201-220: if MLF_BUILD_SCOPE != getpgrp(),
                # a redirected child calls setpgid(0, 0) and leaves mlfpkg's PGID!
                scope_val = os.environ.get("MLF_BUILD_SCOPE", "")
                supervised = scope_val == str(os.getpgrp())
                gc_code = (
                    "import os, signal, time; "
                    "from pathlib import Path; "
                    "signal.signal(signal.SIGTERM, signal.SIG_IGN); "
                    "Path(sys.argv[1]).write_text(f'{{os.getpid()}} {{os.getpgrp()}}'); "
                    "w = Path(sys.argv[2]) if sys.argv[2] else None; "
                    "i = 0\\n"
                    "while True:\\n"
                    "    if w is not None: w.write_text(str(i))\\n"
                    "    i += 1\\n"
                    "    time.sleep(0.02)\\n"
                )
                gc_out = build_dir / "emlf-dag.stdout"
                gc_err = build_dir / "emlf-dag.stderr"
                with gc_out.open("wb") as go, gc_err.open("wb") as ge:
                    subprocess.Popen(
                        [sys.executable, "-c", "import sys; " + gc_code,
                         str(GRANDCHILD_READY), str(WRITER_OUTPUT or "")],
                        stdin=subprocess.DEVNULL,
                        stdout=go,
                        stderr=ge,
                        process_group=(None if (supervised or not SIMULATE_SCOPE_ESCAPE) else 0),
                    )
                time.sleep(60)
                raise SystemExit(0)

            if (FAIL_STAGE and stage_name == FAIL_STAGE) or (FAIL_SCHEDULE and schedule == FAIL_SCHEDULE):
                if GRANDCHILD_READY is not None:
                    deadline = time.monotonic() + 5.0
                    while not GRANDCHILD_READY.is_file() and time.monotonic() < deadline:
                        time.sleep(0.02)
                sys.stderr.write(f"injected failure for {{stage_name}}/{{schedule}}\\n")
                raise SystemExit(7)

            # Optional 2-way barrier for M4 concurrent waves (split || fused)
            if BARRIER_DIR is not None and not overrides and build_dir.parent.parent.name == "m4":
                if stage_name in ("ncg_split_s1", "ncg_fused_s1", "llvm_split_s1", "llvm_fused_s1"):
                    wave = "ncg" if stage_name.startswith("ncg_") else "llvm"
                    BARRIER_DIR.mkdir(parents=True, exist_ok=True)
                    (BARRIER_DIR / f"{{wave}}-{{schedule}}.arrived").write_text(str(os.getpid()))
                    other = "fused" if schedule == "split" else "split"
                    deadline = time.monotonic() + 3.0
                    while not (BARRIER_DIR / f"{{wave}}-{{other}}.arrived").is_file() and time.monotonic() < deadline:
                        time.sleep(0.01)

            compiler_sha = sha_file(compiler)
            builds = []
            commands = []
            codegen = []
            lib_objects = []
            dep_modes = [{{"dependency": "mlf:builtin-prelude", "mode": "ir"}}]
            root_backend = overrides.get(ROOT_CRATE_ID, backend)
            is_direct = (backend == "mlf-ncg") or any(v == "mlf-ncg" for v in overrides.values())

            for cid in CRATES:
                if cid == ROOT_CRATE_ID:
                    continue
                be = overrides.get(cid, backend)
                key = f"lib-{{cid.replace('/', '_')}}-{{be}}"
                kdir = cache_dir / key
                stamp_path = kdir / "artifact.json"
                cached = stamp_path.is_file()
                if not cached:
                    kdir.mkdir(parents=True, exist_ok=True)
                    unit_bytes = obj_bytes(f"unit:{{cid}}:{{be}}".encode())
                    (kdir / "unit.o").write_bytes(unit_bytes)
                    files = {{"unit.o": sha_bytes(unit_bytes)}}
                    inputs = {{"crate_id": cid, "target": {{"compiler": {{"sha256": compiler_sha}}}}}}
                    if be == "mlf-ncg":
                        inputs["codegen"] = {{"backend": "mlf-ncg"}}
                    else:
                        ll = f"; llvm {{cid}}\\n".encode()
                        (kdir / "library.ll").write_bytes(ll)
                        files["library.ll"] = sha_bytes(ll)
                    stamp_path.write_text(json.dumps({{"key": key, "inputs": inputs, "files": files}}))
                    commands.append({{"argv": ["emit-lib", cid, be]}})
                stamp = json.loads(stamp_path.read_text())
                obj_sha = stamp["files"]["unit.o"]
                obj_path = str((kdir / "unit.o").resolve())
                builds.append({{"kind": "native crate library", "key": key, "cached": cached}})
                dep_modes.append({{"dependency": cid, "mode": "native"}})
                lib_objects.append({{"dependency": cid, "path": obj_path, "sha256": obj_sha}})
                if is_direct:
                    codegen.append({{
                        "crate_id": cid, "backend": be, "key": key, "cached": cached,
                        "object": {{"path": obj_path, "sha256": obj_sha}},
                        "producer": {{"sha256": compiler_sha}},
                    }})

            dep_sig = sha_bytes(json.dumps(lib_objects, sort_keys=True).encode())[:12]
            if root_backend == "mlf-ncg":
                rkey = f"root-ncg-{{dep_sig}}"
                rdir = cache_dir / rkey
                rstamp = rdir / "artifact.json"
                rcached = rstamp.is_file()
                if not rcached:
                    rdir.mkdir(parents=True, exist_ok=True)
                    pbytes = obj_bytes(b"root:mlf-ncg")
                    (rdir / "program.o").write_bytes(pbytes)
                    (rdir / "native-dependencies.json").write_text(json.dumps({{
                        "dependency_modes": dep_modes, "objects": lib_objects
                    }}))
                    rstamp.write_text(json.dumps({{
                        "key": rkey,
                        "inputs": {{"compiler": {{"sha256": compiler_sha}}}},
                        "files": {{"program.o": sha_bytes(pbytes)}},
                    }}))
                    commands.append({{"argv": ["emit-root-ncg", rkey]}})
                root_obj_path = str((rdir / "program.o").resolve())
                root_obj_sha = json.loads(rstamp.read_text())["files"]["program.o"]
                builds.append({{"kind": "MLF object emission", "key": rkey, "cached": rcached}})
                native_report_path = str((rdir / "native-dependencies.json").resolve())
                if is_direct:
                    codegen.append({{
                        "crate_id": ROOT_CRATE_ID, "backend": "mlf-ncg", "key": rkey, "cached": rcached,
                        "object": {{"path": root_obj_path, "sha256": root_obj_sha}},
                        "producer": {{"sha256": compiler_sha}},
                    }})
                link_root_field = "program-object"
            else:
                ekey = f"root-llvm-emit-{{dep_sig}}"
                edir = cache_dir / ekey
                estamp = edir / "artifact.json"
                ecached = estamp.is_file()
                if not ecached:
                    edir.mkdir(parents=True, exist_ok=True)
                    ll = b"; root llvm\\n"
                    (edir / "program.ll").write_bytes(ll)
                    (edir / "native-dependencies.json").write_text(json.dumps({{
                        "dependency_modes": dep_modes, "objects": lib_objects
                    }}))
                    estamp.write_text(json.dumps({{
                        "key": ekey,
                        "inputs": {{"compiler": {{"sha256": compiler_sha}}}},
                        "files": {{"program.ll": sha_bytes(ll)}},
                    }}))
                    commands.append({{"argv": ["emit-root-llvm", ekey]}})
                ll_sha = json.loads(estamp.read_text())["files"]["program.ll"]
                okey = f"root-llvm-obj-{{dep_sig}}"
                odir = cache_dir / okey
                ostamp = odir / "artifact.json"
                ocached = ostamp.is_file()
                if not ocached:
                    odir.mkdir(parents=True, exist_ok=True)
                    pbytes = obj_bytes(b"root:llvm")
                    (odir / "program.o").write_bytes(pbytes)
                    ostamp.write_text(json.dumps({{
                        "key": okey,
                        "inputs": {{"llvm": ll_sha}},
                        "files": {{"program.o": sha_bytes(pbytes)}},
                    }}))
                    commands.append({{"argv": ["compile-root-llvm", okey]}})
                root_obj_path = str((odir / "program.o").resolve())
                root_obj_sha = json.loads(ostamp.read_text())["files"]["program.o"]
                builds.append({{"kind": "LLVM emission", "key": ekey, "cached": ecached}})
                builds.append({{"kind": "LLVM object", "key": okey, "cached": ocached}})
                native_report_path = str((edir / "native-dependencies.json").resolve())
                if is_direct:
                    codegen.append({{
                        "crate_id": ROOT_CRATE_ID, "backend": "llvm", "key": okey, "cached": ocached,
                        "object": {{"path": root_obj_path, "sha256": root_obj_sha}},
                    }})
                else:
                    codegen.append({{"native_report": native_report_path}})
                link_root_field = "llvm-object"

            link_sig = sha_bytes((root_obj_sha + ":" + json.dumps([o["sha256"] for o in lib_objects])).encode())
            lkey = f"link-{{link_sig[:16]}}"
            ldir = cache_dir / lkey
            lstamp = ldir / "artifact.json"
            lcached = lstamp.is_file()
            prog_text = NATIVE_TEMPLATE.replace("{{FINGERPRINT}}", link_sig)
            prog_bytes = prog_text.encode("utf-8")
            prog_sha = sha_bytes(prog_bytes)
            if not lcached:
                ldir.mkdir(parents=True, exist_ok=True)
                (ldir / "program").write_bytes(prog_bytes)
                lstamp.write_text(json.dumps({{
                    "key": lkey,
                    "inputs": {{link_root_field: root_obj_sha, "native-crates": lib_objects}},
                    "files": {{"program": prog_sha}},
                }}))
                link_argv = ["clang", root_obj_path, *[o["path"] for o in lib_objects], "-o", str(ldir / "program")]
                commands.append({{"argv": link_argv}})
            builds.append({{"kind": "native link", "key": lkey, "cached": lcached}})

            bin_dir = build_dir / "bin"
            bin_dir.mkdir(parents=True, exist_ok=True)
            out_bin = bin_dir / "emlf"
            out_bin.write_bytes(prog_bytes)
            out_bin.chmod(0o755)

            inv_dir = build_dir / "scheduler" / "inv-1"
            inv_dir.mkdir(parents=True, exist_ok=True)
            plan_path = inv_dir / "plan.json"
            plan_path.write_text(json.dumps({{"jobs": [{{"id": "j1"}}]}}))
            sched_entry = {{
                "invocation_id": "inv-1",
                "plan_digest": "digest-1",
                "plan": str(plan_path),
                "jobs": [{{"id": "j1"}}],
            }}
            sched_res = {{
                "invocation_id": "inv-1",
                "plan_digest": "digest-1",
                "complete": True,
                "exit_code": 0,
                "jobs": jobs,
                "tasks": [{{"id": "j1", "state": "succeeded", "exit_code": 0}}],
            }}
            (inv_dir / "runner-result.json").write_text(json.dumps(sched_res))
            if schedule == "fused":
                jrep = {{"job": "j1", "ok": True}}
                (inv_dir / "jobs" / "j1").mkdir(parents=True, exist_ok=True)
                (inv_dir / "jobs" / "j1" / "build-report.json").write_text(json.dumps(jrep))
                (inv_dir / "dag-reports.json").write_text(json.dumps({{"j1": jrep}}))

            report = {{
                "complete": True,
                "toolchain": {{"backend": backend, "compiler": {{"sha256": compiler_sha}}}},
                "scheduler": [sched_entry],
                "scheduler_results": [sched_res],
                "builds": builds,
                "commands": commands,
                "codegen": codegen,
            }}
            (build_dir / "build-report.json").write_text(json.dumps(report))

            end_ts = time.monotonic()
            with LOG_PATH.open("a", encoding="utf-8") as logf:
                logf.write(json.dumps({{
                    "stage_parent": stage_name,
                    "build_dir": str(build_dir.resolve()),
                    "cache_dir": str(cache_dir.resolve()),
                    "source_cache_dir": str(Path(os.environ.get("MLF_SOURCE_CACHE_DIR", "")).resolve()),
                    "tmpdir": str(Path(os.environ.get("TMPDIR", "")).resolve()),
                    "scope": os.environ.get("MLF_BUILD_SCOPE", ""),
                    "schedule": schedule,
                    "backend": backend,
                    "jobs": jobs,
                    "pid": os.getpid(),
                    "pgid": os.getpgrp(),
                    "start_ts": start_ts,
                    "end_ts": end_ts,
                }}) + "\\n")
            """
        ),
    )
    return {
        "emlf": emlf_script,
        "mlfpkg": mlfpkg_script,
        "clang": clang_script,
        "runner": runner_script,
        "runtime": runtime_file,
    }


class ResolveWorkersTests(unittest.TestCase):
    def test_cpu_budget_auto_selection_never_oversubscribes(self):
        self.assertEqual(m3m4.resolve_m4_workers(2, None, cpu_count=4), 2)
        self.assertEqual(m3m4.resolve_m4_workers(3, None, cpu_count=4), 2)
        self.assertEqual(m3m4.resolve_m4_workers(4, None, cpu_count=4), 1)
        self.assertEqual(m3m4.resolve_m4_workers(2, None, cpu_count=2), 1)
        self.assertEqual(m3m4.resolve_m4_workers(1, None, cpu_count=2), 2)
        self.assertEqual(m3m4.resolve_m4_workers(1, None, cpu_count=1), 1)

    def test_available_cpu_count_respects_affinity(self):
        with mock.patch.object(os, "sched_getaffinity", return_value={0, 1}, create=True):
            self.assertEqual(m3m4.available_cpu_count(), 2)
            self.assertEqual(m3m4.resolve_m4_workers(2, None), 1)
            self.assertEqual(m3m4.resolve_m4_workers(1, None), 2)

    def test_explicit_and_invalid_workers(self):
        self.assertEqual(m3m4.resolve_m4_workers(2, 1, cpu_count=16), 1)
        self.assertEqual(m3m4.resolve_m4_workers(2, 2, cpu_count=2), 2)
        with self.assertRaises(ValueError):
            m3m4.resolve_m4_workers(0, None, cpu_count=4)
        with self.assertRaises(ValueError):
            m3m4.resolve_m4_workers(2, 3, cpu_count=4)


class ParallelM4EquivalenceAndIsolationTests(unittest.TestCase):
    def _run_mode(self, mode: str, workers: int, tmp: Path, barrier: bool = False):
        log_path = tmp / f"log-{mode}-w{workers}.jsonl"
        smoke_log_path = tmp / f"smoke-{mode}-w{workers}.jsonl"
        barrier_dir = (tmp / f"barrier-{mode}-w{workers}") if barrier else None
        tc_dir = tmp / f"tc-{mode}-w{workers}"
        tc_dir.mkdir(exist_ok=True)
        tc = _make_fake_toolchain(
            tc_dir, log_path, smoke_log_path=smoke_log_path, barrier_dir=barrier_dir
        )
        out = tmp / f"out-{mode}-w{workers}"
        with mock.patch.dict(os.environ, {"MLF_TEST_SMOKE_LOG": str(smoke_log_path)}):
            m3m4.main([
                "--mode", mode,
                "--emlf", str(tc["emlf"]),
                "--mlfpkg", str(tc["mlfpkg"]),
                "--runner", str(tc["runner"]),
                "--runtime", str(tc["runtime"]),
                "--clang", str(tc["clang"]),
                "--jobs", "2",
                "--m4-workers", str(workers),
                "--output", str(out),
            ])
        report = json.loads((out / "report.json").read_text(encoding="utf-8"))
        events = [json.loads(line) for line in log_path.read_text(encoding="utf-8").splitlines()]
        smoke_events = [json.loads(line) for line in smoke_log_path.read_text(encoding="utf-8").splitlines()]
        return report, events, smoke_events, out, barrier_dir

    def _assert_reports_byte_identical(self, serial_rep, parallel_rep, expected_stages):
        self.assertTrue(serial_rep["complete"])
        self.assertTrue(parallel_rep["complete"])
        self.assertEqual(list(serial_rep["m4"]["stages"].keys()), expected_stages)
        self.assertEqual(list(parallel_rep["m4"]["stages"].keys()), expected_stages)
        self.assertEqual(serial_rep["m4"]["fixed_point"], parallel_rep["m4"]["fixed_point"])
        self.assertEqual(
            serial_rep["m4"]["reference_parts_object_sha256"],
            parallel_rep["m4"]["reference_parts_object_sha256"],
        )
        for key in expected_stages:
            s_st = serial_rep["m4"]["stages"][key]
            p_st = parallel_rep["m4"]["stages"][key]
            self.assertEqual(s_st["binary_sha256"], p_st["binary_sha256"], key)
            self.assertEqual(s_st["crate_objects_sha256"], p_st["crate_objects_sha256"], key)
            self.assertEqual(s_st["link_key"], p_st["link_key"], key)
        self.assertEqual(
            [(c["label"], c["link_key"], c["binary_sha256"]) for c in serial_rep["m3"]["cases"]],
            [(c["label"], c["link_key"], c["binary_sha256"]) for c in parallel_rep["m3"]["cases"]],
        )
        self.assertEqual(
            [(w["label"], w["link_key"], w["binary_sha256"]) for w in serial_rep["m3"]["warm_reruns"]],
            [(w["label"], w["link_key"], w["binary_sha256"]) for w in parallel_rep["m3"]["warm_reruns"]],
        )

    def _assert_m4_isolation(self, events, smoke_events, expected_m4_stages):
        m4_rows = [e for e in events if e["stage_parent"] in expected_m4_stages]
        self.assertEqual(len(m4_rows), len(expected_m4_stages))
        for field in ("build_dir", "cache_dir", "source_cache_dir", "tmpdir"):
            vals = [r[field] for r in m4_rows]
            self.assertTrue(all(vals), f"empty {field}")
            self.assertEqual(len(set(vals)), len(vals), f"shared {field} across M4 stages: {vals}")
        for row in m4_rows:
            self.assertEqual(row["scope"], str(row["pgid"]), "MLF_BUILD_SCOPE must match session PGID")
        m4_smokes = [s for s in smoke_events if Path(s["smoke_dir"]).name.startswith("m4-")]
        self.assertEqual(len(m4_smokes), len(expected_m4_stages))
        for field in ("smoke_dir", "source_cache_dir", "tmpdir"):
            vals = [s[field] for s in m4_smokes]
            self.assertEqual(len(set(vals)), len(vals), f"shared smoke {field}: {vals}")

    def _assert_production_jq_and_negatives(self, report_path: Path, workflow_rel: str, tmp: Path):
        if not shutil.which("jq"):
            self.skipTest("jq not installed in test environment")
        jq_filter = _extract_workflow_jq(workflow_rel)
        subprocess.run(["jq", "-e", jq_filter, str(report_path)], check=True, stdout=subprocess.DEVNULL)

        base = json.loads(report_path.read_text(encoding="utf-8"))
        mutations = [
            ("tamper-source-label", lambda d: d["m3"]["warm_reruns"][0].__setitem__("source_label", "nonexistent")),
            ("tamper-command-count", lambda d: d["m3"]["warm_reruns"][0].__setitem__("command_count", 1)),
            ("tamper-fixed-point", lambda d: d["m4"]["fixed_point"].__setitem__("ncg_split_eq_fused", False)),
        ]
        for label, mutate in mutations:
            broken = copy.deepcopy(base)
            mutate(broken)
            bad_path = tmp / f"{label}.json"
            bad_path.write_text(json.dumps(broken), encoding="utf-8")
            res = subprocess.run(["jq", "-e", jq_filter, str(bad_path)],
                                 stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
            self.assertNotEqual(res.returncode, 0, f"production jq failed to reject {label}")

    def test_pr_mode_parallel_matches_serial_and_passes_production_ci_jq(self):
        with tempfile.TemporaryDirectory(prefix="m3m4-pr-") as td:
            tmp = Path(td)
            serial_rep, _, _, _, _ = self._run_mode("pr", 1, tmp, barrier=False)
            parallel_rep, events, smoke_events, out_p, barrier_dir = self._run_mode("pr", 2, tmp, barrier=True)
            expected_stages = ["ncg_split_s1", "ncg_split_s2", "ncg_fused_s1", "ncg_fused_s2"]
            self._assert_reports_byte_identical(serial_rep, parallel_rep, expected_stages)
            self._assert_m4_isolation(events, smoke_events, set(expected_stages))
            self.assertTrue((barrier_dir / "ncg-split.arrived").is_file())
            self.assertTrue((barrier_dir / "ncg-fused.arrived").is_file())
            by_stage = {e["stage_parent"]: e for e in events if e["stage_parent"] in expected_stages}
            self.assertLess(by_stage["ncg_split_s1"]["start_ts"], by_stage["ncg_fused_s1"]["end_ts"])
            self.assertLess(by_stage["ncg_fused_s1"]["start_ts"], by_stage["ncg_split_s1"]["end_ts"])
            self._assert_production_jq_and_negatives(out_p / "report.json", ".github/workflows/ci.yml", tmp)

    def test_full_mode_parallel_matches_serial_and_overlaps_both_waves(self):
        with tempfile.TemporaryDirectory(prefix="m3m4-full-") as td:
            tmp = Path(td)
            serial_rep, _, _, _, _ = self._run_mode("full", 1, tmp, barrier=False)
            parallel_rep, events, smoke_events, out_p, barrier_dir = self._run_mode("full", 2, tmp, barrier=True)
            expected_stages = [
                "ncg_split_s1", "ncg_split_s2", "ncg_fused_s1", "ncg_fused_s2",
                "llvm_split_s1", "llvm_fused_s1", "llvm_fused_s2",
            ]
            self._assert_reports_byte_identical(serial_rep, parallel_rep, expected_stages)
            self._assert_m4_isolation(events, smoke_events, set(expected_stages))
            by_stage = {e["stage_parent"]: e for e in events if e["stage_parent"] in expected_stages}
            # Verify true temporal overlap in Wave 1 (NCG) AND Wave 2 (LLVM)
            self.assertLess(by_stage["ncg_split_s1"]["start_ts"], by_stage["ncg_fused_s1"]["end_ts"])
            self.assertLess(by_stage["ncg_fused_s1"]["start_ts"], by_stage["ncg_split_s1"]["end_ts"])
            self.assertLess(by_stage["llvm_split_s1"]["start_ts"], by_stage["llvm_fused_s1"]["end_ts"])
            self.assertLess(by_stage["llvm_fused_s1"]["start_ts"], by_stage["llvm_split_s1"]["end_ts"])
            self._assert_production_jq_and_negatives(
                out_p / "report.json", ".github/workflows/nightly-qualification.yml", tmp
            )

    def test_incremental_stage_receipt_persisted_when_s2_fails(self):
        with tempfile.TemporaryDirectory(prefix="m3m4-incr-") as td:
            tmp = Path(td)
            tc_dir = tmp / "tc"
            tc_dir.mkdir()
            log_path = tmp / "log.jsonl"
            tc = _make_fake_toolchain(tc_dir, log_path, fail_stage="ncg_split_s2")
            out = tmp / "out"
            with self.assertRaisesRegex(RuntimeError, "m4-ncg_split_s2 failed"):
                m3m4.main([
                    "--mode", "pr", "--skip-m3",
                    "--emlf", str(tc["emlf"]),
                    "--mlfpkg", str(tc["mlfpkg"]),
                    "--runner", str(tc["runner"]),
                    "--runtime", str(tc["runtime"]),
                    "--clang", str(tc["clang"]),
                    "--jobs", "2", "--m4-workers", "2",
                    "--output", str(out),
                ])
            self.assertTrue((out / "stages/m4-ncg_split_s1.json").is_file())
            rep = json.loads((out / "report.json").read_text(encoding="utf-8"))
            self.assertFalse(rep["complete"])
            self.assertIn("ncg_split_s1", rep["m4"]["stages"])
            self.assertNotIn("ncg_split_s2", rep["m4"]["stages"])


class ProcessSupervisionTests(unittest.TestCase):
    def test_split_failure_kills_fused_redirected_writer_bound_by_scope(self):
        """P1-2: fused child checks MLF_BUILD_SCOPE==getpgrp(); without binding it would escape."""
        with tempfile.TemporaryDirectory(prefix="m3m4-scope-") as td:
            tmp = Path(td)
            tc_dir = tmp / "tc"
            tc_dir.mkdir()
            ready = tmp / "fused-gc.pid"
            writer_out = tmp / "fused-writer.txt"
            log_path = tmp / "log.jsonl"
            tc = _make_fake_toolchain(
                tc_dir,
                log_path,
                fail_schedule="split",
                hang_schedule="fused",
                grandchild_ready=ready,
                writer_output=writer_out,
                simulate_scope_escape=True,
            )
            out = tmp / "out"
            t0 = time.monotonic()
            with self.assertRaisesRegex(RuntimeError, "m4-ncg_split_s1 failed"):
                m3m4.main([
                    "--mode", "pr", "--skip-m3",
                    "--emlf", str(tc["emlf"]),
                    "--mlfpkg", str(tc["mlfpkg"]),
                    "--runner", str(tc["runner"]),
                    "--runtime", str(tc["runtime"]),
                    "--clang", str(tc["clang"]),
                    "--jobs", "2", "--m4-workers", "2",
                    "--output", str(out),
                ])
            self.assertLess(time.monotonic() - t0, 5.0)
            self.assertTrue(ready.is_file(), "fused redirected writer never started")
            gc_pid, gc_pgid = map(int, ready.read_text(encoding="utf-8").strip().split())
            self.assertNotEqual(gc_pid, gc_pgid, "fused writer escaped to its own PGID despite MLF_BUILD_SCOPE")
            self.assertTrue(_wait_pid_dead(gc_pid), f"fused writer {gc_pid} survived split failure")
            rep = json.loads((out / "report.json").read_text(encoding="utf-8"))
            self.assertFalse(rep["complete"])

    def test_lock_free_signal_reentrancy_and_cancel_after_final_smoke(self):
        """P1-1: signal handler touches no locks; double signal keeps first; late cancel blocks complete=true."""
        coord = m3m4._ProcessCoordinator()
        prev = m3m4._install_signal_handlers(coord)
        try:
            os.kill(os.getpid(), signal.SIGTERM)
            os.kill(os.getpid(), signal.SIGINT)
            self.assertTrue(coord.is_cancelled())
            self.assertEqual(coord.signal_received, signal.SIGTERM)
        finally:
            m3m4._restore_signal_handlers(prev)

        # Late signal arriving right after final smoke_test_emlf must prevent complete=true.
        with tempfile.TemporaryDirectory(prefix="m3m4-late-sig-") as td:
            tmp = Path(td)
            tc_dir = tmp / "tc"
            tc_dir.mkdir()
            log_path = tmp / "log.jsonl"
            tc = _make_fake_toolchain(tc_dir, log_path)
            out = tmp / "out"
            orig_smoke = m3m4.smoke_test_emlf
            count = 0

            def cancel_on_last_smoke(*a, **kw):
                nonlocal count
                val = orig_smoke(*a, **kw)
                count += 1
                if count == 4:
                    os.kill(os.getpid(), signal.SIGTERM)
                return val

            with mock.patch.object(m3m4, "smoke_test_emlf", side_effect=cancel_on_last_smoke):
                with self.assertRaises(SystemExit) as ctx:
                    m3m4.main([
                        "--mode", "pr", "--skip-m3",
                        "--emlf", str(tc["emlf"]),
                        "--mlfpkg", str(tc["mlfpkg"]),
                        "--runner", str(tc["runner"]),
                        "--runtime", str(tc["runtime"]),
                        "--clang", str(tc["clang"]),
                        "--jobs", "2", "--m4-workers", "1",
                        "--output", str(out),
                    ])
            self.assertEqual(ctx.exception.code, 128 + int(signal.SIGTERM))
            rep = json.loads((out / "report.json").read_text(encoding="utf-8"))
            self.assertFalse(rep["complete"])

    def test_second_thread_start_failure_cancels_and_joins_first_chain(self):
        """P1-3: RuntimeError on 2nd thread.start() must cancel and join 1st chain cleanly."""
        with tempfile.TemporaryDirectory(prefix="m3m4-start-fail-") as td:
            tmp = Path(td)
            coord = m3m4._ProcessCoordinator(cancel_grace=0.1)
            ready = tmp / "first.pid"
            joined_cleanly = []

            def chain_one(_emit):
                try:
                    coord.run_process(
                        [sys.executable, "-c",
                         f"import os, time; from pathlib import Path; "
                         f"Path({str(ready)!r}).write_text(str(os.getpid())); time.sleep(60)"],
                        tmp,
                        os.environ.copy(),
                        tmp / "c1.out",
                        tmp / "c1.err",
                        timeout=30,
                    )
                finally:
                    joined_cleanly.append(True)

            def chain_two(_emit):
                raise AssertionError("second chain must not execute")

            orig_start = threading.Thread.start
            starts = 0

            def fail_second_start(self_t):
                nonlocal starts
                starts += 1
                if starts == 2:
                    deadline = time.monotonic() + 3.0
                    while not ready.is_file() and time.monotonic() < deadline:
                        time.sleep(0.01)
                    raise RuntimeError("injected thread start failure")
                return orig_start(self_t)

            with mock.patch.object(threading.Thread, "start", fail_second_start):
                with self.assertRaisesRegex(RuntimeError, "injected thread start failure"):
                    m3m4._run_chains_wave(
                        [("first", chain_one), ("second", chain_two)],
                        max_workers=2,
                        coordinator=coord,
                    )
            self.assertEqual(joined_cleanly, [True], "first chain thread was not joined before exit")
            self.assertTrue(ready.is_file())
            self.assertTrue(_wait_pid_dead(int(ready.read_text().strip())))

    def test_natural_exit_clears_sigterm_ignoring_grandchild_before_wait4(self):
        with tempfile.TemporaryDirectory(prefix="m3m4-natural-") as td:
            tmp = Path(td)
            ready = tmp / "gc.pid"
            coord = m3m4._ProcessCoordinator(cancel_grace=0.1)
            events = []
            orig_killpg = os.killpg
            orig_wait4 = os.wait4

            def traced_killpg(pgid, sig):
                events.append(("killpg", pgid, sig))
                return orig_killpg(pgid, sig)

            def traced_wait4(pid, opts):
                events.append(("wait4", pid))
                return orig_wait4(pid, opts)

            gc_script = tmp / "gc.py"
            gc_script.write_text(
                "import os, signal, time\n"
                "from pathlib import Path\n"
                "signal.signal(signal.SIGTERM, signal.SIG_IGN)\n"
                f"Path({str(ready)!r}).write_text(str(os.getpid()))\n"
                "time.sleep(60)\n",
                encoding="utf-8",
            )
            leader_script = tmp / "leader.py"
            leader_script.write_text(
                "import subprocess, sys, time\n"
                "from pathlib import Path\n"
                f"subprocess.Popen([sys.executable, {str(gc_script)!r}], "
                "stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)\n"
                f"ready = Path({str(ready)!r})\n"
                "end = time.monotonic() + 3.0\n"
                "while not ready.is_file() and time.monotonic() < end:\n"
                "    time.sleep(0.01)\n",
                encoding="utf-8",
            )
            with mock.patch("os.killpg", side_effect=traced_killpg), \
                    mock.patch("os.wait4", side_effect=traced_wait4):
                code, _, _ = coord.run_process(
                    [sys.executable, str(leader_script)],
                    tmp,
                    os.environ.copy(),
                    tmp / "out.log",
                    tmp / "err.log",
                    timeout=10,
                )
            self.assertEqual(code, 0)
            self.assertTrue(ready.is_file())
            gc_pid = int(ready.read_text().strip())
            self.assertTrue(_wait_pid_dead(gc_pid), f"grandchild {gc_pid} survived natural exit cleanup")
            wait_indices = [i for i, e in enumerate(events) if e[0] == "wait4"]
            self.assertEqual(len(wait_indices), 1)
            wait_idx = wait_indices[0]
            leader_pid = events[wait_idx][1]
            kill_indices = [i for i, e in enumerate(events) if e[0] == "killpg" and e[1] == leader_pid]
            self.assertTrue(kill_indices, "expected pre-wait killpg")
            self.assertTrue(all(i < wait_idx for i in kill_indices), f"post-wait killpg observed: {events}")

    def test_no_post_reap_killpg_or_second_wait4_on_echild_or_status_error(self):
        """P1-3: ECHILD or waitstatus_to_exitcode error must NEVER trigger second killpg or wait4."""
        for mode in ("status_error", "echild"):
            with self.subTest(mode=mode), tempfile.TemporaryDirectory(prefix=f"m3m4-{mode}-") as td:
                tmp = Path(td)
                coord = m3m4._ProcessCoordinator(cancel_grace=0.05)
                events = []
                orig_killpg = os.killpg
                orig_wait4 = os.wait4

                def traced_killpg(pgid, sig):
                    events.append(("killpg", pgid, sig))
                    return orig_killpg(pgid, sig)

                def traced_wait4(pid, opts):
                    events.append(("wait4", pid))
                    res = orig_wait4(pid, opts)
                    if mode == "echild":
                        raise ChildProcessError("injected ECHILD")
                    return res

                patches = [
                    mock.patch("os.killpg", side_effect=traced_killpg),
                    mock.patch("os.wait4", side_effect=traced_wait4),
                ]
                if mode == "status_error":
                    patches.append(
                        mock.patch("os.waitstatus_to_exitcode", side_effect=ValueError("injected status error"))
                    )
                with patches[0], patches[1]:
                    if mode == "status_error":
                        with patches[2], self.assertRaisesRegex(ValueError, "injected status error"):
                            coord.run_process(
                                [sys.executable, "-c", "pass"],
                                tmp, os.environ.copy(), tmp / "o", tmp / "e", timeout=10,
                            )
                    else:
                        with self.assertRaisesRegex(ChildProcessError, "injected ECHILD"):
                            coord.run_process(
                                [sys.executable, "-c", "pass"],
                                tmp, os.environ.copy(), tmp / "o", tmp / "e", timeout=10,
                            )
                wait_indices = [i for i, e in enumerate(events) if e[0] == "wait4"]
                self.assertEqual(len(wait_indices), 1, f"double wait4 observed: {events}")
                wait_idx = wait_indices[0]
                leader_pid = events[wait_idx][1]
                post_kills = [e for i, e in enumerate(events) if i > wait_idx and e[0] == "killpg" and e[1] == leader_pid]
                self.assertEqual(post_kills, [], f"post-reap killpg observed: {events}")

    def test_sigterm_to_coordinator_process_cleans_up_grandchildren(self):
        with tempfile.TemporaryDirectory(prefix="m3m4-sigterm-") as td:
            tmp = Path(td)
            tc_dir = tmp / "tc"
            tc_dir.mkdir()
            ready = tmp / "gc.pid"
            log_path = tmp / "log.jsonl"
            tc = _make_fake_toolchain(
                tc_dir,
                log_path,
                fail_schedule=None,
                hang_schedule="fused",
                grandchild_ready=ready,
                simulate_scope_escape=True,
            )
            out = tmp / "out"
            proc = subprocess.Popen(
                [
                    sys.executable, "-B", str(HERE / "run.py"),
                    "--mode", "pr", "--skip-m3",
                    "--emlf", str(tc["emlf"]),
                    "--mlfpkg", str(tc["mlfpkg"]),
                    "--runner", str(tc["runner"]),
                    "--runtime", str(tc["runtime"]),
                    "--clang", str(tc["clang"]),
                    "--jobs", "2", "--m4-workers", "2",
                    "--output", str(out),
                ],
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
            )
            try:
                deadline = time.monotonic() + 5.0
                while not ready.is_file() and time.monotonic() < deadline:
                    time.sleep(0.02)
                self.assertTrue(ready.is_file(), "grandchild ready file missing")
                gc_pid, _ = map(int, ready.read_text(encoding="utf-8").strip().split())
                t0 = time.monotonic()
                proc.send_signal(signal.SIGTERM)
                proc.wait(timeout=5.0)
                self.assertLess(time.monotonic() - t0, 4.0)
                self.assertNotEqual(proc.returncode, 0)
                self.assertTrue(_wait_pid_dead(gc_pid), f"grandchild {gc_pid} survived SIGTERM")
                rep = json.loads((out / "report.json").read_text(encoding="utf-8"))
                self.assertFalse(rep["complete"])
            finally:
                if proc.poll() is None:
                    proc.kill()
                    proc.wait()
                if proc.stdout:
                    proc.stdout.close()
                if proc.stderr:
                    proc.stderr.close()

    def test_post_popen_watcher_oserror_still_kills_and_reaps_group(self):
        with tempfile.TemporaryDirectory(prefix="m3m4-watch-err-") as td:
            tmp = Path(td)
            coord = m3m4._ProcessCoordinator(cancel_grace=0.05)
            reaped_pids = []
            orig_wait4 = os.wait4

            def traced_wait4(pid, opts):
                reaped_pids.append(pid)
                return orig_wait4(pid, opts)

            if hasattr(os, "waitid"):
                patch_ctx = mock.patch("os.waitid", side_effect=OSError("injected waitid error"))
            else:
                class _BadKqueue:
                    def control(self, *_a, **_kw):
                        raise OSError("injected kqueue error")

                    def close(self):
                        pass

                patch_ctx = mock.patch("select.kqueue", return_value=_BadKqueue())

            with patch_ctx, mock.patch("os.wait4", side_effect=traced_wait4):
                with self.assertRaisesRegex(OSError, "injected"):
                    coord.run_process(
                        [sys.executable, "-c", "import time; time.sleep(60)"],
                        tmp,
                        os.environ.copy(),
                        tmp / "out.log",
                        tmp / "err.log",
                        timeout=10,
                    )
            self.assertEqual(len(reaped_pids), 1)
            self.assertTrue(_wait_pid_dead(reaped_pids[0]))

    def test_stage_receipt_write_failure_cancels_and_joins_sibling_chain(self):
        """P1-1: FileExistsError/OSError on stages write cancels & joins sibling chain, preserves original error."""
        with tempfile.TemporaryDirectory(prefix="m3m4-stage-io-") as td:
            tmp = Path(td)
            tc_dir = tmp / "tc"
            tc_dir.mkdir()
            ready = tmp / "fused-gc.pid"
            log_path = tmp / "log.jsonl"
            # Wait until fused chain spawns its live writer before split finishes and hits stages FileExistsError.
            tc = _make_fake_toolchain(
                tc_dir,
                log_path,
                fail_schedule=None,
                hang_schedule="fused",
                grandchild_ready=ready,
                simulate_scope_escape=True,
            )
            out = tmp / "out"
            out.mkdir()
            # Pre-create `stages` as a regular file so initial report.json succeeds,
            # while first write_stage_receipt raises FileExistsError on stages_dir.mkdir().
            (out / "stages").write_text("blocker\n", encoding="utf-8")

            orig_smoke = m3m4.smoke_test_emlf

            def wait_for_fused_then_smoke(*a, **kw):
                deadline = time.monotonic() + 5.0
                while not ready.is_file() and time.monotonic() < deadline:
                    time.sleep(0.02)
                return orig_smoke(*a, **kw)

            t0 = time.monotonic()
            with mock.patch.object(m3m4, "smoke_test_emlf", side_effect=wait_for_fused_then_smoke):
                with self.assertRaises(FileExistsError):
                    m3m4.main([
                        "--mode", "pr", "--skip-m3",
                        "--emlf", str(tc["emlf"]),
                        "--mlfpkg", str(tc["mlfpkg"]),
                        "--runner", str(tc["runner"]),
                        "--runtime", str(tc["runtime"]),
                        "--clang", str(tc["clang"]),
                        "--jobs", "2", "--m4-workers", "2",
                        "--output", str(out),
                    ])
            self.assertLess(time.monotonic() - t0, 5.0)
            self.assertTrue(ready.is_file(), "fused sibling writer never started before receipt write failure")
            gc_pid, _ = map(int, ready.read_text(encoding="utf-8").strip().split())
            self.assertTrue(_wait_pid_dead(gc_pid), f"fused writer {gc_pid} survived stage receipt write failure")
            live_m4_threads = [t.name for t in threading.enumerate() if t.name.startswith("m4-")]
            self.assertEqual(live_m4_threads, [], f"M4 worker threads leaked: {live_m4_threads}")
            rep = json.loads((out / "report.json").read_text(encoding="utf-8"))
            self.assertFalse(rep["complete"])

        # Serial mode: direct_emit failure must also unlink retained S1 binary.
        with tempfile.TemporaryDirectory(prefix="m3m4-stage-io-serial-") as td:
            tmp = Path(td)
            tc_dir = tmp / "tc"
            tc_dir.mkdir()
            log_path = tmp / "log.jsonl"
            tc = _make_fake_toolchain(tc_dir, log_path)
            out = tmp / "out"
            out.mkdir()
            (out / "stages").write_text("blocker\n", encoding="utf-8")
            with self.assertRaises(FileExistsError):
                m3m4.main([
                    "--mode", "pr", "--skip-m3",
                    "--emlf", str(tc["emlf"]),
                    "--mlfpkg", str(tc["mlfpkg"]),
                    "--runner", str(tc["runner"]),
                    "--runtime", str(tc["runtime"]),
                    "--clang", str(tc["clang"]),
                    "--jobs", "2", "--m4-workers", "1",
                    "--output", str(out),
                ])
            self.assertFalse((out / "m4/ncg_split_s1.emlf").exists(), "serial direct_emit error leaked S1 binary")

    def test_sigterm_before_final_complete_replace_exits_143_with_complete_false(self):
        """P1-2: SIGTERM after final report tmp write (before replace) or during replace never leaves complete=true."""
        for inject_point in ("after_write", "during_replace", "control"):
            with self.subTest(inject_point=inject_point), tempfile.TemporaryDirectory(prefix="m3m4-pub-") as td:
                tmp = Path(td)
                tc_dir = tmp / "tc"
                tc_dir.mkdir()
                log_path = tmp / "log.jsonl"
                tc = _make_fake_toolchain(tc_dir, log_path)
                out = tmp / "out"
                orig_write_text = Path.write_text
                orig_replace = Path.replace
                injected = [False]

                def hooked_write_text(self_path, data, *a, **kw):
                    res = orig_write_text(self_path, data, *a, **kw)
                    if (
                        inject_point == "after_write"
                        and not injected[0]
                        and self_path.name.startswith(".report.json.")
                        and '"complete": true' in data
                    ):
                        injected[0] = True
                        os.kill(os.getpid(), signal.SIGTERM)
                    return res

                def hooked_replace(self_path, target):
                    if (
                        inject_point == "during_replace"
                        and not injected[0]
                        and self_path.name.startswith(".report.json.")
                        and Path(target).name == "report.json"
                        and '"complete": true' in self_path.read_text(encoding="utf-8")
                    ):
                        injected[0] = True
                        os.kill(os.getpid(), signal.SIGTERM)
                    return orig_replace(self_path, target)

                argv = [
                    "--mode", "pr", "--skip-m3",
                    "--emlf", str(tc["emlf"]),
                    "--mlfpkg", str(tc["mlfpkg"]),
                    "--runner", str(tc["runner"]),
                    "--runtime", str(tc["runtime"]),
                    "--clang", str(tc["clang"]),
                    "--jobs", "2", "--m4-workers", "1",
                    "--output", str(out),
                ]
                with mock.patch.object(Path, "write_text", hooked_write_text), \
                     mock.patch.object(Path, "replace", hooked_replace):
                    if inject_point == "control":
                        m3m4.main(argv)
                        rep = json.loads((out / "report.json").read_text(encoding="utf-8"))
                        self.assertTrue(rep["complete"])
                    else:
                        with self.assertRaises(SystemExit) as ctx:
                            m3m4.main(argv)
                        self.assertTrue(injected[0], f"failed to trigger {inject_point} injection")
                        self.assertEqual(ctx.exception.code, 128 + int(signal.SIGTERM))
                        rep = json.loads((out / "report.json").read_text(encoding="utf-8"))
                        self.assertFalse(rep["complete"], f"complete=true left on disk for {inject_point}")
                        leftovers = list(out.glob(".report.json.*.tmp"))
                        self.assertEqual(leftovers, [], f"leftover temp files: {leftovers}")


if __name__ == "__main__":
    unittest.main()
