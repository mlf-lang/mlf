#!/usr/bin/env python3
"""Check the hosted partition and its per-case backend evidence."""
import hashlib
import io
import json
import os
from pathlib import Path
import re
import stat
import subprocess
import sys
import tempfile
import time
import tomllib
import unittest
from unittest import mock

import backend_shard
from backend_shard import (
    CAMPAIGN_SECONDS,
    FAMILY_SECONDS,
    backends_for,
    case_inventory,
    default_jobs,
    execute_shard,
    partition,
    partition_workers,
    verify_execution,
    worker_command,
)


class HostedBackendTests(unittest.TestCase):
    def test_catalog_partition(self):
        catalog = tomllib.loads(Path("tests/test-catalog.toml").read_text(encoding='utf-8'))
        families = [family for family in catalog["families"] if family["unit"] == "backends"]
        original = case_inventory(families)
        groups = partition(families)
        self.assertEqual((len(groups), len(families), len(original)), (len(CAMPAIGN_SECONDS), len(FAMILY_SECONDS), 541))
        self.assertEqual((len(groups), len(families)), (3, 53))
        suite_source = Path("tests/Tests/BackendSuite.emlf").read_text()
        match = re.search(r'^familyNames = O\.words "([^"]+)"', suite_source, re.M)
        self.assertIsNotNone(match)
        suite_families = match.group(1).split()
        self.assertEqual(suite_families, [family["id"] for family in families])
        self.assertEqual(re.findall(r'\("(backends/[^"]+)",', suite_source), suite_families)
        seen = {}
        for group in groups:
            cases = case_inventory(group)
            self.assertGreater(sum(n for _, n in cases.values()), 0)
            self.assertTrue(seen.keys().isdisjoint(cases))
            seen.update(cases)
        self.assertEqual(seen, original)
        self.assertEqual(sum(n for _, n in seen.values()), 599)

    def test_worker_partition_preserves_catalog_order_and_disjoint_coverage(self):
        catalog = tomllib.loads(Path("tests/test-catalog.toml").read_text(encoding='utf-8'))
        families = [family for family in catalog["families"] if family["unit"] == "backends"]
        catalog_order = {family["id"]: idx for idx, family in enumerate(families)}
        for shard_group in partition(families):
            shard_ids = [family["id"] for family in shard_group]
            for max_workers in (1, 2, 4, 8):
                workers = partition_workers(shard_group, max_workers)
                self.assertEqual(len(workers), min(max_workers, len(shard_group)))
                seen_ids = []
                for worker in workers:
                    self.assertTrue(worker)
                    ids = [family["id"] for family in worker]
                    self.assertEqual(ids, sorted(ids, key=catalog_order.__getitem__))
                    seen_ids.extend(ids)
                self.assertEqual(sorted(seen_ids, key=catalog_order.__getitem__), shard_ids)

    def test_default_jobs_validation(self):
        with mock.patch.dict(os.environ, {"MLF_BACKEND_SHARD_JOBS": "3"}, clear=False):
            self.assertEqual(default_jobs(), 3)
        for bad in ("0", "9", "-1", "two"):
            with self.subTest(bad=bad), mock.patch.dict(os.environ, {"MLF_BACKEND_SHARD_JOBS": bad}, clear=False):
                with self.assertRaises(ValueError):
                    default_jobs()

    def setUp(self):
        self.directory = Path(self.enterContext(tempfile.TemporaryDirectory()))
        self.matrix = self.directory / "matrix-compact-gc"
        self.matrix.mkdir()
        self.expected = {"id/a": ("multi", 2), "id/b": ("component", 0)}
        cases = [{"event": "start", "total": 541}]
        cases.extend({"event": "case", "status": "passed", "id": identity, "name": label}
                     for identity, (label, _) in self.expected.items())
        (self.directory / "compact-gc.cases.jsonl").write_text("".join(json.dumps(row) + "\n" for row in cases))
        rows = []
        for i in range(2):
            rows.append({"index": i, "label": "multi", "backends": ["interpreter", "llvm"]})
            for backend in rows[-1]["backends"]:
                self.write_observation(i, backend)
        (self.matrix / "rows.jsonl").write_text("".join(json.dumps(row) + "\n" for row in rows))

    def write_observation(self, index, driver, **updates):
        obs = {"case_id": "id/a", "coordinate": index, "backend": driver, "label": "multi", "status": "observed"}
        (self.matrix / f"case-{index}-{driver}.observation.json").write_text(json.dumps({**obs, **updates}))

    def verify(self):
        return verify_execution(self.directory, self.expected, 541)

    def test_component_and_multiline_fixture(self):
        self.assertEqual(self.verify(), 2)

    def test_invalid_pair(self):
        for change in ({"coordinate": 0}, {"coordinate": 2}, {"case_id": "id/b"}, {"label": "component"},
                       {"status": "started"}, {"backend": "llvm"}):
            with self.subTest(change=change), self.assertRaises(ValueError):
                self.write_observation(1, "interpreter", **change)
                self.verify()
            self.write_observation(1, "interpreter")

    def test_peer_coordinate_mismatch(self):
        self.write_observation(0, "llvm", coordinate=1)
        with self.assertRaisesRegex(ValueError, "Unpaired"):
            self.verify()

    def test_missing_or_extra_observation(self):
        path = self.matrix / "case-1-llvm.observation.json"
        path.unlink()
        with self.assertRaises(ValueError):
            self.verify()
        self.write_observation(1, "llvm")
        self.write_observation(2, "llvm")
        with self.assertRaises(ValueError):
            self.verify()

    def _make_fake_toolset(self, root, catalog_families, *, fail_family=None, drop_case=False):
        toolset = root / "toolset"
        toolset.mkdir()
        for name in ("mlfpkg", "emlf"):
            p = toolset / name
            p.write_text("#!/bin/sh\nexit 0\n")
            p.chmod(p.stat().st_mode | stat.S_IXUSR)
        spec_path = root / "families.json"
        spec_path.write_text(json.dumps({
            "families": {f["id"]: f for f in catalog_families},
            "fail_family": fail_family,
            "drop_case": drop_case,
        }))
        runner = toolset / "compiler-tests"
        runner.write_text(
            f"#!{sys.executable}\n"
            "import json, sys, time\n"
            "started = time.monotonic_ns()\n"
            "from pathlib import Path\n"
            f"spec = json.loads(Path({str(spec_path)!r}).read_text())\n"
            "args = sys.argv[1:]\n"
            "assert args[0] == 'select'\n"
            "fams = []\n"
            "build_dir = None\n"
            "backend = 'llvm'\n"
            "i = 1\n"
            "while i < len(args):\n"
            "    if args[i] == '--family':\n"
            "        fams.append(args[i + 1]); i += 2\n"
            "    elif args[i] == '--build-dir':\n"
            "        build_dir = Path(args[i + 1]); i += 2\n"
            "    elif args[i].startswith('--backend='):\n"
            "        backend = args[i].split('=', 1)[1]; i += 1\n"
            "    else:\n"
            "        i += 2\n"
            "assert backend in ('llvm', 'mlf-ncg'), f'unexpected backend: {backend}'\n"
            "if spec['fail_family'] in fams:\n"
            "    print('forced worker failure', file=sys.stderr)\n"
            "    sys.exit(7)\n"
            "out = build_dir / 'selected/backends'\n"
            "mat = out / 'matrix-compact-gc'\n"
            "mat.mkdir(parents=True, exist_ok=True)\n"
            "cases = [{'event': 'start', 'total': 541}]\n"
            "rows = []\n"
            "row_idx = 0\n"
            "for fid in fams:\n"
            "    ev = spec['families'][fid]['evidence']\n"
            "    for label, count in zip(ev['labels'], ev['row_counts']):\n"
            "        suffix = ''.join(c if c.isascii() and (c.isalnum() or c in '.-') else f'_{ord(c)}_' for c in label)\n"
            "        cid = fid + '/' + suffix\n"
            "        cases.append({'event': 'case', 'status': 'passed', 'id': cid, 'name': label})\n"
            "        for coord in range(count):\n"
            "            rows.append({'index': row_idx, 'label': label, 'backends': ['interpreter', backend]})\n"
            "            for b in ('interpreter', backend):\n"
            "                (mat / f'case-{row_idx}-{b}.observation.json').write_text(json.dumps({\n"
            "                    'case_id': cid, 'coordinate': coord, 'backend': b, 'label': label, 'status': 'observed'\n"
            "                }))\n"
            "            row_idx += 1\n"
            "(out / 'verification.json').write_text(json.dumps({'complete': True, 'family_reports': {\n"
            "    'backends:compact-gc': {'result': {'ids': spec.get('reported_families', fams)}}}}))\n"
            "(build_dir / 'inner-clock').write_text(str(time.monotonic_ns() - started))\n"
            "if spec['drop_case'] and len(cases) > 1:\n"
            "    cases.pop()\n"
            "(out / 'compact-gc.cases.jsonl').write_text(''.join(json.dumps(r) + '\\n' for r in cases))\n"
            "(mat / 'rows.jsonl').write_text(''.join(json.dumps(r) + '\\n' for r in rows))\n"
        )
        runner.chmod(runner.stat().st_mode | stat.S_IXUSR)
        return toolset

    def test_family_timing_cli_runs_and_verifies_one_fresh_selection(self):
        root = self.directory
        family = "backends/io-monad-laws"
        families = tomllib.loads(Path("tests/test-catalog.toml").read_text(encoding='utf-8'))["families"]
        toolset = self._make_fake_toolset(root, [f for f in families if f["id"] == family])
        script = Path(__file__).with_name("time_backend_family.py")

        def invoke(directory, *, requested=family):
            return subprocess.run([sys.executable, "-B", script, requested, toolset, directory, root / "cache"],
                                  capture_output=True, text=True)

        output = root / "sample"
        started = time.monotonic_ns()
        result = invoke(output)
        outer = time.monotonic_ns() - started
        self.assertEqual(result.returncode, 0, result.stderr)
        sidecar = output / "family-command-timing.json"
        original = sidecar.read_bytes()
        sample = json.loads(original)
        self.assertEqual((sample["family"], sample["cases"], sample["paired_rows"]), (family, 3, 6))
        self.assertEqual(sample["boundary"], "single-family-compiler-tests-select-process")
        inner = int((output / "build/inner-clock").read_text())
        self.assertGreater(inner, 0)
        self.assertGreaterEqual(sample["wall_ns"], inner)
        self.assertLessEqual(sample["wall_ns"], outer)
        receipt = (output / sample["verification"]).read_bytes()
        self.assertEqual(sample["verification_sha256"], hashlib.sha256(receipt).hexdigest())
        self.assertNotEqual(invoke(output).returncode, 0)
        self.assertEqual(sidecar.read_bytes(), original)

        unknown = root / "unknown"
        self.assertNotEqual(invoke(unknown, requested="not-a-family").returncode, 0)
        self.assertFalse(unknown.exists())
        spec_file = root / "families.json"
        spec = json.loads(spec_file.read_text())
        for name, change, code in (("failed", {"fail_family": family}, 7),
                                   ("incomplete", {"drop_case": True}, 1),
                                   ("wrong-family", {"reported_families": ["backends/snake"]}, 1)):
            spec_file.write_text(json.dumps({**spec, **change}))
            output = root / name
            result = invoke(output)
            self.assertEqual(result.returncode, code, result.stderr)
            self.assertFalse((output / "family-command-timing.json").exists())
            if name == "incomplete":
                self.assertTrue((output / "build/selected/backends/compact-gc.cases.jsonl").exists())

    def test_parallel_execute_shard_verifies_and_fails_closed(self):
        catalog = tomllib.loads(Path("tests/test-catalog.toml").read_text(encoding='utf-8'))
        families = [family for family in catalog["families"] if family["unit"] == "backends"]
        shard2 = partition(families)[1]
        expected_pairs = sum(f["evidence"]["rows"] for f in shard2)

        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            toolset = self._make_fake_toolset(root, shard2)
            cache_dir = root / "cache"
            build_dir = root / "build"
            workers, pairs = execute_shard(shard2, toolset, build_dir, cache_dir, 541, jobs=3)
            self.assertEqual(workers, min(3, len(shard2)))
            self.assertEqual(pairs, expected_pairs)
            self.assertTrue((cache_dir / ".locks").is_dir())

        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            toolset = self._make_fake_toolset(root, shard2, fail_family=shard2[0]["id"])
            with self.assertRaises(subprocess.CalledProcessError):
                execute_shard(shard2, toolset, root / "build", root / "cache", 541, jobs=3)

        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            toolset = self._make_fake_toolset(root, shard2, drop_case=True)
            with self.assertRaisesRegex(ValueError, "Executed backend cases differ"):
                execute_shard(shard2, toolset, root / "build", root / "cache", 541, jobs=3)

    def test_mlf_ncg_backend_selection_and_validation(self):
        self.assertEqual(backends_for(), ("interpreter", "llvm"))
        self.assertEqual(backends_for("llvm"), ("interpreter", "llvm"))
        self.assertEqual(backends_for("mlf-ncg"), ("interpreter", "mlf-ncg"))
        with self.assertRaisesRegex(ValueError, "Unsupported backend"):
            backends_for("bogus")

        catalog = tomllib.loads(Path("tests/test-catalog.toml").read_text(encoding='utf-8'))
        families = [family for family in catalog["families"] if family["unit"] == "backends"]
        shard2 = partition(families)[1]
        expected_pairs = sum(f["evidence"]["rows"] for f in shard2)
        toolset = self.directory / "toolset-ncg"
        default_cmd = worker_command(toolset, shard2[:1], self.directory / "b", self.directory / "c")
        self.assertFalse(any(str(arg).startswith("--backend=") for arg in default_cmd))
        ncg_cmd = worker_command(toolset, shard2[:1], self.directory / "b", self.directory / "c", backend="mlf-ncg")
        self.assertIn("--backend=mlf-ncg", ncg_cmd)
        with self.assertRaisesRegex(ValueError, "Unsupported backend"):
            worker_command(toolset, shard2[:1], self.directory / "b", self.directory / "c", backend="bogus")

        with self.assertRaisesRegex(ValueError, "Invalid backend row"):
            verify_execution(self.directory, self.expected, 541, backend="mlf-ncg")

        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            fake = self._make_fake_toolset(root, shard2)
            workers, pairs = execute_shard(shard2, fake, root / "build", root / "cache", 541, jobs=2, backend="mlf-ncg")
            self.assertEqual((workers, pairs), (2, expected_pairs))
            with self.assertRaisesRegex(ValueError, "Unexpected number|Invalid backend row"):
                verify_execution(root / "build/worker-1/selected/backends", case_inventory(partition_workers(shard2, 2)[0]), 541, backend="llvm")
            with self.assertRaisesRegex(ValueError, "Unsupported backend"):
                execute_shard(shard2, fake, root / "bad-build", root / "cache", 541, jobs=1, backend="bogus")


    def test_release_four_shard_table_matches_catalog(self):
        catalog = tomllib.loads(Path("tests/test-catalog.toml").read_text(encoding='utf-8'))
        families = [family for family in catalog["families"] if family["unit"] == "backends"]
        by_id = {family["id"]: family for family in families}
        order = {family["id"]: idx for idx, family in enumerate(families)}
        source = Path("tests/Tests/CompilerTests.hs").read_text()
        block = re.search(r"backendShardFamilies :: String -> (?:\[\]\s*String|\[String\]);?.*?backendsShard ::", source, re.S)
        self.assertIsNotNone(block)
        shards = {}
        for shard_num in ("1", "2", "3", "4"):
            m = re.search(rf'eqString shard "{shard_num}"\s+then\s+O\.words\s+"([^"]+)"', block.group(0))
            self.assertIsNotNone(m, f"missing shard {shard_num} in CompilerTests.hs")
            ids = m.group(1).split()
            self.assertGreater(len(ids), 0)
            self.assertEqual(ids, sorted(ids, key=order.__getitem__), f"shard {shard_num} not in catalog order")
            shards[shard_num] = ids
        all_ids = [fid for ids in shards.values() for fid in ids]
        self.assertEqual(len(all_ids), 53)
        self.assertEqual(len(set(all_ids)), 53)
        self.assertEqual(set(all_ids), set(by_id.keys()))
        total_cases = sum(by_id[fid]["evidence"]["fixtures"] for fid in all_ids)
        total_rows = sum(by_id[fid]["evidence"]["rows"] for fid in all_ids)
        self.assertEqual((total_cases, total_rows), (541, 599))

    def test_verify_backends_evidence_union_and_tamper_guards(self):
        catalog = tomllib.loads(Path("tests/test-catalog.toml").read_text(encoding='utf-8'))
        families = [family for family in catalog["families"] if family["unit"] == "backends"]
        by_id = {family["id"]: family for family in families}
        source = Path("tests/Tests/CompilerTests.hs").read_text()
        block = re.search(r"backendShardFamilies :: String -> (?:\[\]\s*String|\[String\]);?.*?backendsShard ::", source, re.S)
        shards = {
            s: re.search(rf'eqString shard "{s}"\s+then\s+O\.words\s+"([^"]+)"', block.group(0)).group(1).split()
            for s in ("1", "2", "3", "4")
        }

        def sha(path):
            return hashlib.sha256(path.read_bytes()).hexdigest()

        def build_fixture(root, override_shards=None, tamper=None):
            active = override_shards if override_shards is not None else shards
            digest = "a" * 64
            for s, fids in active.items():
                sdir = root / f"backends-shard-{s}"
                (sdir / "driver-build").mkdir(parents=True, exist_ok=True)
                (sdir / "matrix-compact-gc").mkdir(parents=True, exist_ok=True)
                driver = sdir / "driver-build" / "build-report.json"
                driver.write_text(json.dumps({"complete": True, "implementation": "MLF"}) + "\n")
                log = sdir / "compact-gc.log"
                log.write_text("Backend matrix ok\n")

                fam_lines = [{"event": "start", "schema_version": 1, "unit": "backends", "scope": "partial", "selected": fids}]
                fam_lines.extend({"event": "family", "schema_version": 1, "unit": "backends", "id": fid, "status": "passed"} for fid in fids)
                fam_lines.append({"event": "summary", "schema_version": 1, "unit": "backends", "scope": "partial", "complete": True, "families": len(fids)})
                fam_path = sdir / "compact-gc.families.jsonl"
                fam_path.write_text("".join(json.dumps(r) + "\n" for r in fam_lines))

                inv = case_inventory([by_id[fid] for fid in fids])
                case_ids = list(inv.keys())
                case_lines = [{"event": "start", "schema_version": 1, "total": 541, "selected": len(case_ids), "ids": case_ids}]
                case_lines.extend({"event": "case", "schema_version": 1, "id": cid, "status": "passed"} for cid in case_ids)
                case_lines.append({"event": "summary", "schema_version": 1, "complete": True, "failed": 0})
                case_path = sdir / "compact-gc.cases.jsonl"
                case_path.write_text("".join(json.dumps(r) + "\n" for r in case_lines))

                row_lines = []
                idx = 0
                for cid, (label, count) in inv.items():
                    for _ in range(count):
                        row_lines.append({"index": idx, "label": label, "backends": ["interpreter", "llvm"]})
                        idx += 1
                row_path = sdir / "matrix-compact-gc" / "rows.jsonl"
                row_path.write_text("".join(json.dumps(r) + "\n" for r in row_lines))

                ver = {
                    "complete": True,
                    "implementation": "MLF",
                    "group": f"backends-shard-{s}",
                    "compiler_sha256": digest,
                    "manager_sha256": digest,
                    "runner_sha256": digest,
                    "build_runner_sha256": digest,
                    "sources": {"a.hs": digest},
                    "driver_build": {"sha256": sha(driver)},
                    "test_catalog": {"families": [{"id": fid, "unit": "backends"} for fid in fids], "units": ["backends"]},
                    "family_reports": {"backends:compact-gc": {"sha256": sha(fam_path), "result": {"schema_version": 1, "unit": "backends", "scope": "partial", "families": len(fids), "ids": fids}}},
                    "matrices": {
                        "compact-gc": {
                            "backends": 2,
                            "backend_names": ["interpreter", "llvm"],
                            "rows": len(row_lines),
                            "log_sha256": sha(log),
                            "case_report_sha256": sha(case_path),
                            "row_report_sha256": sha(row_path),
                            "framework_case_ids": case_ids,
                        }
                    },
                }
                if tamper:
                    tamper(s, sdir, ver)
                (sdir / "verification.json").write_text(json.dumps(ver) + "\n")

        script = str(Path("tools/release/verify-backends-evidence.sh").resolve())
        cat_path = str(Path("tests/test-catalog.toml").resolve())

        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            build_fixture(root)
            res = subprocess.run(["bash", script, str(root), cat_path], capture_output=True, text=True)
            self.assertEqual(res.returncode, 0, res.stderr)

        # Negative 1: missing shard 4
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            build_fixture(root, override_shards={k: v for k, v in shards.items() if k != "4"})
            res = subprocess.run(["bash", script, str(root), cat_path], capture_output=True, text=True)
            self.assertNotEqual(res.returncode, 0)

        # Negative 2: duplicate family across shards
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            dup = {k: list(v) for k, v in shards.items()}
            dup["2"].append(dup["1"][0])
            build_fixture(root, override_shards=dup)
            res = subprocess.run(["bash", script, str(root), cat_path], capture_output=True, text=True)
            self.assertNotEqual(res.returncode, 0)

        # Negative 3: omitted family
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            omit = {k: list(v) for k, v in shards.items()}
            omit["4"].pop()
            build_fixture(root, override_shards=omit)
            res = subprocess.run(["bash", script, str(root), cat_path], capture_output=True, text=True)
            self.assertNotEqual(res.returncode, 0)

        # Negative 4: tampered compiler_sha256 on shard 2
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            build_fixture(root, tamper=lambda s, sd, v: v.__setitem__("compiler_sha256", "b" * 64) if s == "2" else None)
            res = subprocess.run(["bash", script, str(root), cat_path], capture_output=True, text=True)
            self.assertNotEqual(res.returncode, 0)

        # Negative 5: tampered log without updating hash
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            build_fixture(root)
            (root / "backends-shard-3" / "compact-gc.log").write_text("tampered\n")
            res = subprocess.run(["bash", script, str(root), cat_path], capture_output=True, text=True)
            self.assertNotEqual(res.returncode, 0)


class WorkerExitTimingTests(unittest.TestCase):
    def observe(self, descriptors, events, *, start_error=None, alive=False):
        children = [(i, mock.Mock(pid=200 + i)) for i in range(1, 4)]
        system = mock.Mock()
        system.pidfd_open.side_effect = descriptors
        poller = mock.Mock()
        poller.poll.side_effect = events
        readiness = mock.Mock(POLLIN=1, POLLHUP=2, POLLERR=4, POLLNVAL=8)
        readiness.poll.return_value = poller
        thread = mock.Mock()
        thread.is_alive.return_value = alive

        def inline(*, target, daemon):
            self.assertTrue(daemon)
            if alive:
                thread.run_later = target
            else:
                thread.start.side_effect = start_error or target
            return thread

        with (mock.patch.object(backend_shard, "os", system),
              mock.patch.object(backend_shard, "select", readiness),
              mock.patch.object(backend_shard.threading, "Thread", inline),
              mock.patch.object(backend_shard.time, "monotonic", side_effect=[3.125, 3.75])):
            finish = backend_shard._watch_exits(children, 3.0)
            result = finish() if finish is not None else None
            if alive:
                thread.join.assert_called_once_with(timeout=0.1)
                system.close.assert_not_called()
                thread.run_later()
                self.assertEqual(result, {})  # Late events cannot mutate the returned snapshot.
        for _, proc in children:
            proc.wait.assert_not_called()
            proc.poll.assert_not_called()
        closed = [call.args[0] for call in system.close.call_args_list]
        self.assertCountEqual(closed, [fd for fd in descriptors if type(fd) is int])
        return result

    def test_ready_batch_before_first_worker_and_hangup_after_reaping(self):
        ready = [[(12, 1), (13, 3)], [(11, 1)]]
        self.assertEqual(self.observe([11, 12, 13], ready), {
            1: ("readable", 750.0), 2: ("readable", 125.0), 3: ("reaped", 125.0)})
        self.assertEqual(self.observe([11, 12, 13], ready, alive=True), {})

    def test_unavailable_partial_and_broken_observer(self):
        self.assertIsNone(self.observe([AttributeError()], []))
        self.assertIsNone(self.observe([11, PermissionError()], []))
        self.assertIsNone(self.observe([11, 12, 13], [], start_error=RuntimeError()))
        self.assertEqual(self.observe([11, 12, 13], [[(11, 5), (12, 8)], OSError()]), {})
        self.assertEqual(self.observe([11, 12, 13], [[(13, 1)], OSError()]),
                         {3: ("readable", 125.0)})

    def setUp(self):
        self.root = Path(self.enterContext(tempfile.TemporaryDirectory()))
        self.families = [{"id": "backends/" + name, "evidence": {
            "fixtures": 0, "rows": 0, "labels": [], "row_counts": []}}
            for name in list(FAMILY_SECONDS)[:3]]

    def run_workers(self, children, observer):
        with (mock.patch.object(subprocess, "Popen", side_effect=children) as launch,
              mock.patch.object(backend_shard, "_watch_exits", return_value=observer),
              mock.patch("sys.stdout", new_callable=io.StringIO) as out,
              mock.patch("sys.stderr", new_callable=io.StringIO) as err):
            try:
                execute_shard(self.families, self.root, self.root, self.root, 541, jobs=3)
            finally:
                self.assertEqual(launch.call_count, 3)
                self.assertTrue(all(call.kwargs["stdout"].closed for call in launch.call_args_list))
                self.output, self.errors = out.getvalue(), err.getvalue()

    def test_ordered_wait_and_failures_independent_of_observation(self):
        children = [mock.Mock() for _ in range(3)]
        order = []
        for i, (proc, code) in enumerate(zip(children, [7, 2, 0]), 1):
            proc.poll.return_value = code
            proc.wait.side_effect = lambda i=i, code=code: order.append(i) or code
        with self.assertRaises(subprocess.CalledProcessError) as failed:
            self.run_workers(children, lambda: {2: ("readable", 1), 1: ("reaped", 2)})
        self.assertEqual((order, failed.exception.returncode), ([1, 2, 3], 7))
        self.assertLess(self.output.index("Worker 1/3"), self.output.index("Worker 2/3"))
        self.assertLess(self.errors.index("Worker 1 failed"), self.errors.index("Worker 2 failed"))
        report, = self.root.glob("backend-exits-*.json")
        rows = json.loads(report.read_text())["workers"]
        self.assertEqual([r["exit_code"] for r in rows], [7, 2, 0])
        self.assertEqual([r["observed_ms"] for r in rows], [2, 1, None])
        self.assertTrue(all(r["wait_return_ms"] >= 0 for r in rows))
        self.assertIsNone(rows[2]["event"])

        with (mock.patch.object(tempfile, "NamedTemporaryFile", side_effect=PermissionError()),
              self.assertRaises(subprocess.CalledProcessError) as failed):
            self.run_workers(children, None)
        self.assertEqual(failed.exception.returncode, 7)
        self.assertEqual(order[3:], [1, 2, 3])

    def test_observation_cannot_certify_case_coverage(self):
        children = [mock.Mock() for _ in range(3)]
        for proc in children:
            proc.wait.return_value = proc.poll.return_value = 0
        with (mock.patch.object(backend_shard, "verify_execution", side_effect=ValueError("bad case")),
              self.assertRaisesRegex(ValueError, "bad case")):
            self.run_workers(children, lambda: {i: ("readable", i) for i in range(1, 4)})

    def test_parent_interruption_keeps_termination_and_kill_fallback(self):
        children = [mock.Mock() for _ in range(3)]
        pending = children[0]
        pending.poll.return_value = None
        pending.wait.side_effect = [KeyboardInterrupt(), subprocess.TimeoutExpired("child", 15), -9]
        for proc in children[1:]:
            proc.poll.return_value = 0
        stop = mock.Mock(return_value={})
        with self.assertRaises(KeyboardInterrupt):
            self.run_workers(children, stop)
        pending.terminate.assert_called_once_with()
        pending.kill.assert_called_once_with()
        self.assertEqual(pending.wait.call_args_list, [mock.call(), mock.call(timeout=15), mock.call()])
        self.assertFalse(any(self.root.glob("backend-exits-*.json")))
        stop.assert_called_once_with()


if __name__ == "__main__":
    unittest.main()
