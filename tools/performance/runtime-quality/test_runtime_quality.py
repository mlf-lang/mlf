#!/usr/bin/env python3
"""Offline unit & negative-control tests for tools/performance/runtime-quality (Issue #114).

Verifies without requiring an MLF compiler build:
  - All independent numerical oracles & 64-bit two's-complement wrapping
  - Family 10 `k=2049` 5-round pairwise-distinct outputs & closed-form vs brute-force equivalence
  - Strictly matched single-crate vs cross-crate specs (`forall a` polymorphism, inputs, outputs)
  - B1: Hard RLIMIT_STACK failure -> `env_error:stack_limit_unavailable` (never `status=ok`),
        per-(lane, scale) independent status, and per-failing-cell stack threshold search
  - B2: Exact BDWGC SONAME matching (rejects `libgcc_s.so.1`, handles `ldd_exit!=0` as `ldd_failed`,
        verifies static `libgc.a`) and strict native provider verification (rejects IR fallback)
  - B3: Strict net-slope preconditions (varying workload, missing N=0, under-resolved <30ms,
        non-positive slope) and independent per-lane calibration beyond 500k
  - B4: CLI injected compile failures for `probes`, `xc-matrix` (no `Path(None)` crash), and
        `existing` (all 25 native-stack + patricia rows preserved) flush full JSON and exit non-zero
  - B5: Real CPU affinity & sysfs SMT topology (6-core non-SMT auto selection, `ccd1` rejection
        on 6-core host, invalid `pin_cpu`, `stat_unavailable` never treated as 0%)
  - W2/W3: Non-UTF-8 lossless stdout hashing/base64 and explicit `gc_survival_evidence`
"""

import base64
import hashlib
import io
import json
import os
import subprocess
import sys
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path
from unittest import mock

HERE = Path(__file__).resolve().parent
if str(HERE) not in sys.path:
    sys.path.insert(0, str(HERE))

import cli
import existing_shapes
import probes
import runner


class TestOracles(unittest.TestCase):
    def test_s64_wrapping(self):
        self.assertEqual(runner.s64(0), 0)
        self.assertEqual(runner.s64((1 << 63) - 1), (1 << 63) - 1)
        self.assertEqual(runner.s64(1 << 63), -(1 << 63))
        self.assertEqual(runner.s64(-(1 << 63) - 1), (1 << 63) - 1)

    def test_retained_closed_form_matches_bruteforce(self):
        for k, r, seed in [
            (1, 0, 17), (1, 1, 17), (17, 5, 17), (512, 7, 17),
            (2049, 0, 17), (2049, 1, 17), (2049, 2, 17), (2049, 5, 17), (2049, 13, 29),
        ]:
            with self.subTest(k=k, r=r, seed=seed):
                self.assertEqual(
                    probes.oracle_retained(k, r, seed),
                    probes.oracle_retained_bruteforce(k, r, seed),
                )

    def test_retained_default_five_rounds_pairwise_distinct_non_seed(self):
        self.assertEqual(probes.RETAINED_DEFAULT_K, 2049)
        self.assertEqual(probes.RETAINED_DEFAULT_SEED, 17)
        self.assertEqual(probes.RETAINED_DEFAULT_ROUNDS, (0, 1, 1001, 4001, 20003))
        vals = [probes.oracle_retained(2049, r, 17) for r in probes.RETAINED_DEFAULT_ROUNDS]
        self.assertEqual(vals, [17, 466856471, 204236695, 29993495, 203383011])
        self.assertEqual(len(set(vals)), 5)
        for r, v in zip(probes.RETAINED_DEFAULT_ROUNDS[1:], vals[1:]):
            self.assertNotEqual(v, 17, f"Round {r} self-cancelled back to seed 17")

    def test_core_oracles_deterministic(self):
        self.assertEqual(probes.oracle_scalar_63(0, 17), 17)
        self.assertEqual(probes.oracle_scalar_64(0, 17), 17)
        self.assertEqual(probes.oracle_local_pair(0, 17), 41)
        self.assertEqual(probes.oracle_selected(100, 0, 17), probes.oracle_scalar_63(100, 17))
        self.assertNotEqual(probes.oracle_selected(100, 1, 17), probes.oracle_selected(100, 2, 17))
        self.assertEqual(
            probes.oracle_curried("saturated", 100, 17, 29),
            probes.oracle_curried("pap_hoisted", 100, 17, 29),
        )
        self.assertEqual(probes.oracle_either(100, 17, 0), probes.oracle_scalar_63(100, 17))
        self.assertEqual(probes.oracle_either(100, 17, 42), -42)
        self.assertEqual(probes.oracle_st_cell("st", 50, 17, 0), probes.oracle_st_cell("io", 50, 17, 0))
        self.assertEqual(probes.oracle_st_cell("st_either", 50, 17, 25), -25)
        self.assertEqual(probes.oracle_list_fold("strict", 50, 17), probes.oracle_scalar_63(50, 17))
        self.assertIsInstance(probes.oracle_list_fold("map_filter", 50, 17), int)
        self.assertIsInstance(probes.oracle_list_fold("lazy_short", 50, 17), int)
        self.assertIsInstance(probes.oracle_graph_dense(16, 10, 17), int)
        self.assertIsInstance(probes.oracle_bitstream_decode(16, 10, 17), int)
        self.assertEqual(existing_shapes.patricia_oracle("map-sorted", "dense", 16, 5), "80\n")
        self.assertEqual(existing_shapes.patricia_oracle("set-sorted", "dense", 16, 5), "80\n")


class TestCatalogAndCrossCrateEquivalence(unittest.TestCase):
    def test_all_12_families_present(self):
        meta = probes.list_probe_metadata()
        families = {m["family"] for m in meta}
        expected_12 = {
            "scalar_loop", "local_pair", "known_callback", "selected_callback",
            "curried_callback", "either_bind", "st_cell", "list_fold",
            "dictionary_loop", "retained_callbacks", "cross_crate", "compiler_workers",
        }
        self.assertEqual(families, expected_12)
        self.assertEqual(len(meta), 32)

    def test_compile_routes_explicit_and_complete(self):
        self.assertEqual(
            runner.COMPILE_ROUTES,
            (
                "single-crate-checked",
                "multi-crate-fused-ir",
                "multi-crate-per-crate-native",
                "whole-program-module-emit-llvm-gc",
            ),
        )

    def test_xc_matrix_strict_sc_xc_equivalence(self):
        with tempfile.TemporaryDirectory() as td:
            pairs = probes.build_xc_matrix_specs(Path(td), mode="paired")
            self.assertEqual(
                [p["layer"] for p in pairs],
                ["11_xc_L1_helper", "11_xc_L2_monad_either", "11_xc_L3_poly_hof", "11_xc_L3_poly_dict"],
            )
            for p in pairs:
                self.assertEqual(p["sc_spec"]["runs"], p["xc_spec"]["runs"])
            l3a = next(p for p in pairs if p["layer"] == "11_xc_L3_poly_hof")
            sig = "loopPoly :: forall a. (a -> Int -> a) -> Int -> a -> a;"
            self.assertIn(sig, l3a["sc_spec"]["main_source"].read_text())
            self.assertIn(sig, l3a["xc_spec"]["dependencies"][0]["source"].read_text())


class TestBlocker1StackLimitAndPerInputStatus(unittest.TestCase):
    def test_hard_stack_limit_8192_rejects_512m_request(self):
        """B1 negative control: hard RLIMIT_STACK=8192 KiB requesting 512 MiB MUST fail as env_error."""
        pin_cpu = runner.get_allowed_cpus()[0]
        code = (
            f"import json, os, resource, sys; sys.path.insert(0, {str(HERE)!r}); import runner; "
            "resource.setrlimit(resource.RLIMIT_STACK, (8192*1024, 8192*1024)); "
            f"rec = runner.run_pinned_once(runner.Path('/bin/true'), [], dict(os.environ), {pin_cpu}, 512*1024*1024); "
            "print(json.dumps(rec))"
        )
        proc = subprocess.run([sys.executable, "-B", "-c", code], capture_output=True, text=True, check=True)
        rec = json.loads(proc.stdout)
        self.assertEqual(rec["status"], "env_error:stack_limit_unavailable")
        self.assertFalse(rec["stack_limit_verified"])
        self.assertEqual(rec["requested_stack_kib"], 524288)
        self.assertEqual(rec["hard_stack_kib"], 8192)
        self.assertEqual(rec["effective_stack_kib"], 8192)

    def test_per_input_independent_default_8m_status_and_multi_trace_search(self):
        """B1 negative control: ok_1M SIGSEGV at 8 MiB MUST NOT skip fault_mid at 8 MiB or abort GHC."""
        scale_specs = [
            {"scale": "ok_1M", "n": 1_000_000, "args": ["1000000", "0"], "expected": "42\n", "slope_eligible": False},
            {"scale": "fault_mid", "n": 500_000, "args": ["1000000", "500000"], "expected": "-500000\n", "slope_eligible": False},
        ]

        def fake_run(binary, argv, env, pin_cpu, stack_bytes=runner.DEFAULT_STACK_BYTES, timeout=60.0, sample_vmstk=False):
            is_mlf = "mlf" in str(binary)
            fault = int(argv[1])
            exp = "-500000\n" if fault == 500000 else "42\n"
            # ok_1M needs >= 120 MiB; fault_mid needs >= 64 MiB
            min_mib = 120 if fault == 0 else 64
            if is_mlf and stack_bytes < min_mib * 1024 * 1024:
                return {
                    "status": "sigsegv_or_stack_overflow", "exit_code": -11,
                    "terminated_by_signal": True, "signal_num": 11,
                    "requested_stack_kib": stack_bytes // 1024, "effective_stack_kib": stack_bytes // 1024,
                    "stack_kib": stack_bytes // 1024, "stack_limit_verified": True,
                    "wall_s": 0.05, "cpu_total_s": 0.05, "user_s": 0.04, "sys_s": 0.01,
                    "max_rss_kib": 16000, "stdout_raw": "", "stdout_len": 0, "stderr_tail": "",
                    "freq_khz": 3600000, "proc_stat": {},
                }
            wall = 0.08 if is_mlf else 0.04
            rec = {
                "status": "ok", "exit_code": 0,
                "terminated_by_signal": False, "signal_num": None,
                "requested_stack_kib": stack_bytes // 1024, "effective_stack_kib": stack_bytes // 1024,
                "stack_kib": stack_bytes // 1024, "stack_limit_verified": True,
                "wall_s": wall, "cpu_total_s": wall, "user_s": wall, "sys_s": 0.0,
                "max_rss_kib": 8000, "stdout_raw": exp, "stdout_len": len(exp), "stderr_tail": "",
                "freq_khz": 3600000, "proc_stat": {},
            }
            if sample_vmstk:
                rec["sampled_max_vmstk_kib"] = min_mib * 1024
            return rec

        with mock.patch.object(runner, "run_pinned_once", side_effect=fake_run), \
             mock.patch.object(runner, "build_runtime_env", return_value={}), \
             mock.patch.object(runner, "sha256_file", return_value="0" * 64), \
             mock.patch.object(runner, "check_gc_linkage", return_value={"mode": "static_libgc_verified", "libgc_lines": [], "libgmp_lines": [], "static_libgc_archives": []}):
            res = runner.measure_probe_interleaved(
                "11_xc_L2_monad_either__native", "multi-crate-per-crate-native",
                Path("/fake/ghc_bin"), Path("/fake/mlf_bin"), None,
                scale_specs, setup_prod={}, pin_cpu=0, blocks=2, run_diag=False,
            )

        # Top-level mirrors default_8m failure, NEVER overwritten by diagnostic_512m
        self.assertEqual(res["status"], "mlf_failed_warmup:sigsegv_or_stack_overflow")
        # BOTH ok_1M AND fault_mid were independently executed under default_8m!
        self.assertEqual(res["default_8m"]["scales"]["ok_1M"]["mlf_status"], "mlf_failed_warmup:sigsegv_or_stack_overflow")
        self.assertEqual(res["default_8m"]["scales"]["fault_mid"]["mlf_status"], "mlf_failed_warmup:sigsegv_or_stack_overflow")
        # GHC still completed timed runs for BOTH scales under default_8m!
        self.assertEqual(res["default_8m"]["scales"]["ok_1M"]["ghc_status"], "ok")
        self.assertEqual(res["default_8m"]["scales"]["fault_mid"]["ghc_status"], "ok")
        self.assertEqual(len(res["default_8m"]["scales"]["fault_mid"]["ghc_runs"]), 4)
        # Stack search traces recorded independently for BOTH failing (lane, scale) pairs!
        self.assertIn("mlf:ok_1M", res["stack_search_traces"])
        self.assertIn("mlf:fault_mid", res["stack_search_traces"])
        self.assertGreaterEqual(res["stack_search_traces"]["mlf:ok_1M"]["min_passing_mib_upper_bound"], 120)
        self.assertLessEqual(res["stack_search_traces"]["mlf:fault_mid"]["min_passing_mib_upper_bound"], 68)
        # Warning 3: skipped diagnostics explicitly marked
        self.assertEqual(res["gc_survival_evidence"]["status"], "not_collected_diagnostics_skipped")

    def test_expected_sigsegv_never_masks_stdout_mismatch_and_exit_139_not_sigsegv(self):
        """Rev3 B1/B4 negative control: ok_1M -11 + fault_mid wrong stdout MUST fail CLI nonzero; exit(139) != SIGSEGV."""
        pin_cpu = runner.get_allowed_cpus()[0]
        rec_139 = runner.run_pinned_once(
            Path(sys.executable), ["-c", "import os; os._exit(139)"], dict(os.environ), pin_cpu=pin_cpu
        )
        self.assertEqual(rec_139["status"], "exit_139")
        self.assertFalse(rec_139["terminated_by_signal"])
        self.assertIsNone(rec_139["signal_num"])
        self.assertEqual(rec_139["child_hard_stack_kib"], 8192)
        self.assertIn("parent_hard_stack_kib", rec_139)

        with tempfile.TemporaryDirectory() as td:
            tdp = Path(td)
            sp = tdp / "setup.json"
            sp.write_text(json.dumps({
                "producer": str(tdp), "source": str(tdp), "runtime": str(tdp / "rt.o"),
                "builtin": str(tdp / "builtin"), "clang": "/usr/bin/clang", "ghc": "/usr/bin/ghc",
                "package_db": str(tdp / "pdb"), "runtime_cflags": [], "libs": [],
                "identity": {"ghc_version": "test-ghc", "clang_version": "test-clang"},
            }))
            fake_bin = tdp / "fake_bin"
            fake_bin.write_bytes(b"\x7fELF")
            ok_sf = {
                "compile_route": "single-crate-checked",
                "toolchain_identity": {"identity_ok": True},
                "ghc": {"ok": True, "binary": str(fake_bin)},
                "mlf": {"ok": True, "binary": str(fake_bin), "traced_binary": None, "link_cmd": [], "traced_link_cmd": []},
            }
            ok_na = {
                "ok": True, "compile_route": "multi-crate-per-crate-native",
                "binary": str(fake_bin), "traced_binary": None, "link_cmd": [], "traced_link_cmd": [],
                "native_provider_verified": True, "toolchain_identity": {"identity_ok": True},
            }

            def fake_measure(case_id, route, ghc_b, mlf_b, traced_b, runs, *a, **kw):
                if route != "multi-crate-per-crate-native":
                    return {
                        "case_id": case_id, "compile_route": route, "status": "ok",
                        "default_8m": {
                            "status": "ok", "failed_cells": [],
                            "scales": {r["scale"]: {"ghc_status": "ok", "mlf_status": "ok"} for r in runs},
                        },
                        "diagnostic_512m": None, "diagnostics_status": "skipped_by_flag",
                    }
                # Native L2: ok_1M hits real -11 SIGSEGV at 8m, fault_mid returns WRONG stdout "999\n" at 8m!
                # Both pass at 512m — CLI MUST still classify as unexpected_failure and exit 1!
                return {
                    "case_id": case_id, "compile_route": route,
                    "status": "mlf_failed_warmup:stdout_mismatch",
                    "default_8m": {
                        "status": "mlf_failed_warmup:stdout_mismatch",
                        "failed_cells": [
                            {"lane": "mlf", "scale": "ok_1M", "status": "mlf_failed_warmup:sigsegv_or_stack_overflow", "failure_kind": "sigsegv_signal", "terminated_by_signal": True, "signal_num": 11},
                            {"lane": "mlf", "scale": "fault_mid", "status": "mlf_failed_warmup:stdout_mismatch", "failure_kind": "stdout_mismatch", "terminated_by_signal": False, "signal_num": None},
                        ],
                        "scales": {
                            "ok_1M": {"ghc_status": "ok", "mlf_status": "mlf_failed_warmup:sigsegv_or_stack_overflow"},
                            "fault_mid": {"ghc_status": "ok", "mlf_status": "mlf_failed_warmup:stdout_mismatch"},
                        },
                    },
                    "diagnostic_512m": {
                        "status": "ok", "failed_cells": [],
                        "scales": {r["scale"]: {"ghc_status": "ok", "mlf_status": "ok"} for r in runs},
                    },
                    "diagnostics_status": "skipped_by_flag",
                }

            out = tdp / "out-l2-mixed"
            with mock.patch.object(cli, "get_native_target_flags", return_value=[]), \
                 mock.patch.object(cli, "compile_trace_object", return_value=tdp / "trace.o"), \
                 mock.patch.object(cli, "ensure_build_runner", return_value=tdp / "runner"), \
                 mock.patch.object(cli, "compile_single_or_fused", return_value=ok_sf), \
                 mock.patch.object(cli, "compile_per_crate_native", return_value=ok_na), \
                 mock.patch.object(cli, "measure_probe_interleaved", side_effect=fake_measure):
                rc = cli.main(["xc-matrix", "--setup-prod", str(sp), "--out", str(out), "--filter", "11_xc_L2_monad_either", "--blocks", "1", "--no-diagnostics"])
            self.assertEqual(rc, 1)
            doc = json.loads((out / "xc-matrix-results.json").read_text())
            self.assertEqual(doc["summary"]["passed"], 2)
            self.assertEqual(doc["summary"]["expected_default_stack_failure"], 0)
            self.assertEqual(doc["summary"]["unexpected_failure"], 1)
            self.assertEqual(doc["layers"][0]["multi_crate_per_crate_native"]["outcome"], "unexpected_failure")


class TestBlocker2SonameAndNativeProviderVerification(unittest.TestCase):
    def test_libgcc_s_not_misclassified_as_dynamic_libgc_and_ldd_failed_detected(self):
        """B2 negative control: real plain text -> ldd_failed; libgcc_s.so.1 -> NOT dynamic_libgc."""
        with tempfile.TemporaryDirectory() as td:
            txt_file = Path(td) / "not_an_elf.txt"
            txt_file.write_text("plain text, not an ELF\n")
            res_txt = runner.check_gc_linkage(txt_file, dict(os.environ))
            self.assertEqual(res_txt["mode"], "ldd_failed")
            self.assertNotEqual(res_txt["ldd_exit"], 0)

            # Real compiled ELF tests when clang + ar are available
            clang_path = runner.shutil.which("clang")
            ar_path = runner.shutil.which("ar")
            if clang_path:
                c_src = Path(td) / "tiny.c"
                real_elf = Path(td) / "tiny_elf"
                c_src.write_text("int main(void) { return 0; }\n")
                subprocess.run([clang_path, "-O2", str(c_src), "-Wl,--no-as-needed", "-lgcc_s", "-o", str(real_elf)], check=True)
                res_real = runner.check_gc_linkage(real_elf, dict(os.environ))
                self.assertEqual(res_real["mode"], "no_dynamic_libgc_unverified_static")
                self.assertEqual(res_real["libgc_lines"], [])

                # Nonexistent libgc.a MUST NOT be static_libgc_verified
                res_missing_a = runner.check_gc_linkage(
                    real_elf, dict(os.environ), link_cmd=[clang_path, str(Path(td) / "missing/libgc.a"), "-o", str(real_elf)]
                )
                self.assertEqual(res_missing_a["mode"], "static_libgc_missing_archive")

                # Real archive libgc.a linked into ELF with NO GC references -> unconfirmed in ELF!
                if ar_path:
                    gc_stub_c = Path(td) / "gc_stub.c"
                    gc_stub_o = Path(td) / "gc_stub.o"
                    gc_archive = Path(td) / "libgc.a"
                    gc_stub_c.write_text("void *GC_malloc(unsigned long n) { (void)n; return 0; }\n")
                    subprocess.run([clang_path, "-O2", "-c", str(gc_stub_c), "-o", str(gc_stub_o)], check=True)
                    subprocess.run([ar_path, "rcs", str(gc_archive), str(gc_stub_o)], check=True)

                    res_unused_a = runner.check_gc_linkage(
                        real_elf, dict(os.environ), link_cmd=[clang_path, str(c_src), str(gc_archive), "-o", str(real_elf)]
                    )
                    self.assertEqual(res_unused_a["mode"], "static_libgc_archive_in_link_cmd_unconfirmed_in_elf")

                    # Real ELF that actually pulls GC_malloc from libgc.a -> static_libgc_verified!
                    gc_caller_c = Path(td) / "gc_caller.c"
                    gc_caller_elf = Path(td) / "gc_caller"
                    gc_caller_c.write_text("extern void *GC_malloc(unsigned long); int main(void) { return GC_malloc(8) != 0; }\n")
                    lcmd = [clang_path, "-O2", str(gc_caller_c), str(gc_archive), "-o", str(gc_caller_elf)]
                    subprocess.run(lcmd, check=True)
                    res_verified_a = runner.check_gc_linkage(gc_caller_elf, dict(os.environ), link_cmd=lcmd)
                    self.assertEqual(res_verified_a["mode"], "static_libgc_verified")
                    self.assertIn("GC_malloc", res_verified_a["elf_gc_symbols"]["symbols_found"])

            # Mock ldd with libgcc_s.so.1 and libgc.so.profile -> NEITHER may match dynamic_libgc!
            fake_elf = Path(td) / "a.out"
            fake_elf.write_bytes(b"\x7fELF")
            fake_ldd_non_gc = mock.Mock(
                returncode=0,
                stdout=(
                    "\tlinux-vdso.so.1\n"
                    "\tlibgcc_s.so.1 => /lib/x86_64-linux-gnu/libgcc_s.so.1\n"
                    "\tlibgc.so.profile => /tmp/libgc.so.profile\n"
                    "\tlibc.so.6 => /lib/x86_64-linux-gnu/libc.so.6\n"
                ),
                stderr="",
            )
            with mock.patch.object(runner.subprocess, "run", return_value=fake_ldd_non_gc):
                res_gcc = runner.check_gc_linkage(fake_elf, {})
                self.assertEqual(res_gcc["mode"], "no_dynamic_libgc_unverified_static")
                self.assertEqual(res_gcc["libgc_lines"], [])

            # Real libgc.so.1 SONAME -> dynamic_libgc
            fake_ldd_bdwgc = mock.Mock(
                returncode=0,
                stdout="\tlibgc.so.1 => /usr/lib/x86_64-linux-gnu/libgc.so.1\n\tlibgmp.so.10 => /usr/lib/x86_64-linux-gnu/libgmp.so.10\n",
                stderr="",
            )
            with mock.patch.object(runner.subprocess, "run", return_value=fake_ldd_bdwgc):
                res_dyn = runner.check_gc_linkage(fake_elf, {})
                self.assertEqual(res_dyn["mode"], "dynamic_libgc")
                self.assertTrue(res_dyn["dynamic_resolved"])
                self.assertEqual(len(res_dyn["libgc_lines"]), 1)
                self.assertEqual(len(res_dyn["libgmp_lines"]), 1)

    def test_verify_native_providers_rejects_ir_fallback_and_keeps_builtin_ir(self):
        """B2 negative control: provider IR fallback or zero native .o MUST fail verification."""
        with tempfile.TemporaryDirectory() as td:
            obj_p = Path(td) / "library.o"
            obj_p.write_bytes(b"\x7fELFobj")
            builtin_ir = {"dependency": "mlf:builtin-shared-haskell-v1:15", "mode": "ir", "reason": "compiler-owned checked Prelude"}

            # Case 1: Provider fell back to IR, zero objects -> MUST FAIL
            chk_fb = runner.verify_native_providers(
                ["dep-helperlib"],
                [{"dependency": "dep-helperlib/0.1.0/library", "mode": "ir", "reason": "fallback"}, builtin_ir],
                [],
                ["clang", "program.o", "runtime.o", "-o", "program"],
            )
            self.assertFalse(chk_fb["ok"])
            self.assertEqual(len(chk_fb["builtin_modes"]), 1)

            # Case 2: Provider native + real .o + matching declared_sha256 + linked in link_cmd -> PASS
            chk_ok = runner.verify_native_providers(
                ["dep-helperlib"],
                [{"dependency": "dep-helperlib/0.1.0/library", "mode": "native", "reason": "matching ABI"}, builtin_ir],
                [{"dependency": "dep-helperlib/0.1.0/library", "object_path": str(obj_p), "declared_sha256": runner.sha256_file(obj_p)}],
                ["clang", "program.o", str(obj_p), "runtime.o", "-o", "program"],
            )
            self.assertTrue(chk_ok["ok"])
            self.assertEqual(len(chk_ok["verified_providers"]), 1)
            self.assertEqual(len(chk_ok["builtin_modes"]), 1)

            # Case 3 (Rev4 B2): Missing declared_sha256 in native-dependencies receipt -> MUST FAIL!
            chk_missing_sha = runner.verify_native_providers(
                ["dep-helperlib"],
                [{"dependency": "dep-helperlib/0.1.0/library", "mode": "native", "reason": "matching ABI"}, builtin_ir],
                [{"dependency": "dep-helperlib/0.1.0/library", "object_path": str(obj_p), "declared_sha256": None, "object_sha256": runner.sha256_file(obj_p)}],
                ["clang", "program.o", str(obj_p), "runtime.o", "-o", "program"],
            )
            self.assertFalse(chk_missing_sha["ok"])
            self.assertTrue(any("missing declared_sha256" in r for r in chk_missing_sha["reasons"]))

    def test_official_prepare_producer_emlf_receipt_and_prelude_pins_enforced(self):
        """Rev4 B1 negative control: swapping producer emlf/receipt/builtin-prelude at same path MUST fail identity_ok."""
        with tempfile.TemporaryDirectory() as td:
            tdp = Path(td)
            prod = tdp / "producer"
            (prod / "bin").mkdir(parents=True)
            emlf_bin = prod / "bin/emlf"
            mlfpkg_bin = prod / "bin/mlfpkg"
            prelude_bin = prod / "bin/builtin-prelude"
            receipt_json = prod / "receipt.json"
            emlf_bin.write_bytes(b"\x7fELF-emlf-v1-44342ff1")
            mlfpkg_bin.write_bytes(b"\x7fELF-mlfpkg-v1")
            prelude_bin.write_bytes(b"\x7fELF-prelude-v1")
            receipt_json.write_text('{"commit": "44342ff1"}\n')

            src_dir = tdp / "src"
            (src_dir / "runtime").mkdir(parents=True)
            (src_dir / "host/ghc").mkdir(parents=True)
            rt_c = src_dir / "runtime/mlf_runtime.c"
            rt_c.write_text("/* rt */\n")
            ghc_src = src_dir / "host/ghc/Driver.hs"
            ghc_src.write_text("-- driver\n")

            setup_dir = tdp / "setup"
            dep_dir = setup_dir / "dependencies"
            dep_dir.mkdir(parents=True)
            rt_o = dep_dir / "runtime.o"
            rt_o.write_bytes(b"\x7fELF-rt")
            (setup_dir / "builtin.mlfci").write_bytes(b"ci")
            (setup_dir / "builtin.mlfco").write_bytes(b"co")

            # Official compiler-shapes/prepare.py setup.json & preparation.json layout
            setup_prod = {
                "producer": str(prod),
                "source": str(src_dir),
                "runtime": str(rt_o),
                "builtin": str(setup_dir / "builtin"),
                "package_db": str(dep_dir / "package-db"),
                "clang": "/usr/bin/clang",
                "ghc": "/usr/bin/ghc",
                "runtime_cflags": [],
                "libs": [],
                "identity": {
                    "producer_receipt_sha256": runner.sha256_file(receipt_json),
                    "producer_emlf_sha256": runner.sha256_file(emlf_bin),
                    "builtin_prelude_sha256": runner.sha256_file(prelude_bin),
                    "ghc_version": "9.14.1",
                    "clang_version": "21.1.8",
                },
            }
            (setup_dir / "preparation.json").write_text(json.dumps({
                "producer_receipt_sha256": runner.sha256_file(receipt_json),
                "source_pins": {str(ghc_src): runner.sha256_file(ghc_src)},
                "runtime_pins": {str(rt_c): runner.sha256_file(rt_c)},
            }))

            id_ok = runner.resolve_setup_identity(setup_prod)
            self.assertTrue(id_ok["identity_ok"], id_ok["identity_conflicts"])

            # Swap producer/bin/emlf in-place (exact Auditor scenario: 44342ff1 -> 60e992e5)
            emlf_bin.write_bytes(b"\x7fELF-emlf-v2-60e992e5")
            id_swapped = runner.resolve_setup_identity(setup_prod)
            self.assertFalse(id_swapped["identity_ok"])
            self.assertTrue(any("producer_emlf_sha256" in c for c in id_swapped["identity_conflicts"]))

            # Restore emlf, tamper receipt.json -> caught by BOTH setup.identity & preparation.json
            emlf_bin.write_bytes(b"\x7fELF-emlf-v1-44342ff1")
            receipt_json.write_text('{"commit": "60e992e5"}\n')
            id_rcpt = runner.resolve_setup_identity(setup_prod)
            self.assertFalse(id_rcpt["identity_ok"])
            self.assertTrue(any("producer_receipt_sha256" in c for c in id_rcpt["identity_conflicts"]))

            # Restore receipt, tamper builtin-prelude -> caught!
            receipt_json.write_text('{"commit": "44342ff1"}\n')
            prelude_bin.write_bytes(b"\x7fELF-prelude-v2")
            id_pre = runner.resolve_setup_identity(setup_prod)
            self.assertFalse(id_pre["identity_ok"])
            self.assertTrue(any("builtin_prelude_sha256" in c for c in id_pre["identity_conflicts"]))

    def test_native_link_cmd_matches_resolved_exe_path_not_extra_program(self):
        """Rev4 B2 negative control: build-report with extra/program before bin/program MUST bind ONLY to bin/program."""
        with tempfile.TemporaryDirectory() as td:
            tdp = Path(td)
            out_dir = tdp / "native-out"
            src_dir = tdp / "src"
            (src_dir / "runtime").mkdir(parents=True)
            rt_c = src_dir / "runtime/mlf_runtime.c"
            rt_c.write_text("/* rt */\n")
            dep_hs = tdp / "HelperLib.hs"
            dep_hs.write_text("module HelperLib where\n")
            main_hs = tdp / "Main.hs"
            main_hs.write_text("module Main where\n")
            rt_o = tdp / "runtime.o"
            rt_o.write_bytes(b"\x7fELF-rt")
            obj_extra = tdp / "provider_extra.o"
            obj_real = tdp / "provider_real.o"
            obj_extra.write_bytes(b"\x7fELF-extra-provider")
            obj_real.write_bytes(b"\x7fELF-real-provider")

            setup_prod = {
                "producer": str(tdp / "prod"),
                "source": str(src_dir),
                "runtime": str(rt_o),
                "builtin": str(tdp / "builtin"),
                "package_db": str(tdp / "pdb"),
                "clang": "/usr/bin/clang",
                "ghc": "/usr/bin/ghc",
                "runtime_cflags": [],
                "libs": [],
            }

            def fake_subproc(cmd, *a, **kw):
                if str(cmd[0]) == "pkg-config":
                    return mock.Mock(returncode=0, stdout="/usr/lib/x86_64-linux-gnu\n", stderr="")
                if str(cmd[0]).endswith("mlfpkg"):
                    bdir = Path(cmd[cmd.index("--build-dir") + 1])
                    (bdir / "bin").mkdir(parents=True, exist_ok=True)
                    (bdir / "extra").mkdir(parents=True, exist_ok=True)
                    real_exe = bdir / "bin/program"
                    extra_exe = bdir / "extra/program"
                    real_exe.write_bytes(b"\x7fELF-real-exe")
                    extra_exe.write_bytes(b"\x7fELF-extra-exe")
                    cg_dir = bdir / "cg"
                    cg_dir.mkdir(parents=True, exist_ok=True)
                    # Receipt claims provider_extra.o, which is linked into extra/program (NOT bin/program)!
                    (cg_dir / "native-dependencies.json").write_text(json.dumps({
                        "dependency_modes": [{"dependency": "dep-helperlib/0.1.0/library", "mode": "native", "reason": "ok"}],
                        "objects": [{"dependency": "dep-helperlib/0.1.0/library", "path": str(obj_extra), "sha256": runner.sha256_file(obj_extra)}],
                    }))
                    (bdir / "build-report.json").write_text(json.dumps({
                        "codegen": [{"query_report": str(cg_dir / "queries.json")}],
                        "commands": [
                            {"exit_code": 0, "argv": ["clang", str(obj_extra), str(rt_o), "-o", str(extra_exe)]},
                            {"exit_code": 0, "argv": ["clang", str(obj_real), str(rt_o), "-o", str(real_exe)]},
                        ],
                    }))
                    return mock.Mock(returncode=0, stdout="", stderr="")
                return mock.Mock(returncode=1, stdout="", stderr="traced skip")

            with mock.patch.object(runner, "resolve_gc_prefix", return_value="/fake/gc-prefix"), \
                 mock.patch.object(runner.subprocess, "run", side_effect=fake_subproc), \
                 mock.patch.object(runner, "check_gc_linkage", return_value={"mode": "no_dynamic_libgc_unverified_static"}):
                res = runner.compile_per_crate_native(
                    "11_xc_L1_helper", main_hs, [{"module": "HelperLib", "source": str(dep_hs)}],
                    setup_prod, tdp, tdp / "runner", tdp / "trace.o", out_dir,
                )
            # MUST bind to bin/program (not extra/program), so provider_extra.o is NOT in bin/program's link_cmd -> REJECTED!
            self.assertFalse(res["ok"])
            self.assertFalse(res["native_provider_verified"])
            self.assertTrue(str(res["link_cmd"][-1]).endswith("bin/program"))
            self.assertTrue(any("not linked in final link_cmd" in r for r in res["provider_verification"]["reasons"]))

    def test_two_stage_mlfpkg_publication_chain_verified_and_extra_target_rejected(self):
        """Rev5 B1 control: real link-e-program -> assemble-e-program -> pending-publications chain verifies cleanly, rejects extra/program or cache SHA tamper."""
        with tempfile.TemporaryDirectory() as td:
            tdp = Path(td)
            out_dir = tdp / "native-two-stage"
            src_dir = tdp / "src"
            (src_dir / "runtime").mkdir(parents=True)
            (src_dir / "runtime/mlf_runtime.c").write_text("/* rt */\n")
            dep_hs = tdp / "HelperLib.hs"
            dep_hs.write_text("module HelperLib where\n")
            main_hs = tdp / "Main.hs"
            main_hs.write_text("module Main where\n")
            rt_o = tdp / "runtime.o"
            rt_o.write_bytes(b"\x7fELF-rt")
            obj_real = tdp / "unit.o"
            obj_real.write_bytes(b"\x7fELF-real-provider")
            obj_extra = tdp / "extra_unit.o"
            obj_extra.write_bytes(b"\x7fELF-extra-provider")
            elf_bytes = b"\x7fELF-published-program-bytes"
            link_key = "a" * 64
            asm_key = "b" * 64

            setup_prod = {
                "producer": str(tdp / "prod"),
                "source": str(src_dir),
                "runtime": str(rt_o),
                "builtin": str(tdp / "builtin"),
                "package_db": str(tdp / "pdb"),
                "clang": "/usr/bin/clang",
                "ghc": "/usr/bin/ghc",
                "runtime_cflags": [],
                "libs": [],
            }

            def fake_subproc(cmd, *a, **kw):
                if str(cmd[0]) == "pkg-config":
                    return mock.Mock(returncode=0, stdout="/usr/lib/x86_64-linux-gnu\n", stderr="")
                if str(cmd[0]).endswith("mlfpkg"):
                    bdir = Path(cmd[cmd.index("--build-dir") + 1])
                    cdir = Path(cmd[cmd.index("--cache-dir") + 1])
                    (bdir / "bin").mkdir(parents=True, exist_ok=True)
                    (bdir / "extra").mkdir(parents=True, exist_ok=True)
                    (cdir / link_key).mkdir(parents=True, exist_ok=True)
                    (cdir / asm_key).mkdir(parents=True, exist_ok=True)
                    work_dir = cdir / f"{link_key}.work-AbCd1234"
                    work_dir.mkdir(parents=True, exist_ok=True)

                    exe_pub = bdir / "bin/program"
                    exe_link_cache = cdir / link_key / "program"
                    exe_asm_cache = cdir / asm_key / "program"
                    for p in (exe_pub, exe_link_cache, exe_asm_cache):
                        p.write_bytes(elf_bytes)
                    exe_sha = runner.sha256_file(exe_pub)

                    cg_dir = cdir / ("c" * 64)
                    cg_dir.mkdir(parents=True, exist_ok=True)
                    nd_file = cg_dir / "native-dependencies.json"
                    nd_file.write_text(json.dumps({
                        "dependency_modes": [
                            {"dependency": "dep-helperlib/0.1.0/library", "mode": "native", "reason": "ok"},
                            {"dependency": "mlf:builtin-shared-haskell-v1:15", "mode": "ir", "reason": "prelude"},
                        ],
                        "objects": [
                            {"dependency": "dep-helperlib/0.1.0/library", "path": str(obj_real), "sha256": runner.sha256_file(obj_real)},
                        ],
                    }))
                    (bdir / "build-report.json").write_text(json.dumps({
                        "cache_directory": str(cdir),
                        "codegen": [{"job_id": "emit-e-program", "native_report": str(nd_file)}],
                        "builds": [
                            {"job_id": "link-e-program", "key": link_key, "kind": "native link", "cached": False},
                            {"job_id": "assemble-e-program", "key": asm_key, "kind": "executable app:program", "cached": False},
                        ],
                        "pending-publications": [{
                            "name": "program",
                            "key": asm_key,
                            "artifact": str(cdir / asm_key),
                            "binary": str(exe_asm_cache),
                            "files": {"program": exe_sha},
                        }],
                        "commands": [
                            {"job_id": "link-e-extra", "exit_code": 0, "cwd": str(bdir), "argv": ["clang", str(obj_extra), str(rt_o), "-o", str(bdir / "extra/program")]},
                            {"job_id": "runtime-x", "exit_code": 0, "cwd": str(cdir), "argv": ["clang", "-O2", "-c", "mlf_runtime.c", "-o", str(rt_o)]},
                            {"job_id": "link-e-program", "exit_code": 0, "cwd": str(work_dir), "argv": ["clang", "-O2", "program.o", str(obj_real), str(rt_o), "-o", str(work_dir / "program")]},
                        ],
                    }))
                    return mock.Mock(returncode=0, stdout="", stderr="")
                # Traced link command succeeds too
                out_t = Path(cmd[cmd.index("-o") + 1])
                out_t.write_bytes(elf_bytes)
                return mock.Mock(returncode=0, stdout="", stderr="")

            with mock.patch.object(runner, "resolve_gc_prefix", return_value="/fake/gc-prefix"), \
                 mock.patch.object(runner.subprocess, "run", side_effect=fake_subproc), \
                 mock.patch.object(runner, "check_gc_linkage", return_value={"mode": "static_libgc_verified"}):
                res = runner.compile_per_crate_native(
                    "11_xc_L1_helper", main_hs, [{"module": "HelperLib", "source": str(dep_hs)}],
                    setup_prod, tdp, tdp / "runner", tdp / "trace.o", out_dir,
                )
            self.assertTrue(res["ok"], res)
            self.assertTrue(res["native_provider_verified"])
            self.assertEqual(res["compile_route"], "multi-crate-per-crate-native")
            self.assertEqual(res["publication_verification"]["mode"], "two_stage_publication")
            self.assertEqual(res["publication_verification"]["link_key"], link_key)
            self.assertIn(f"{link_key}.work-AbCd1234/program", res["link_cmd"][-1])
            self.assertIsNotNone(res["traced_binary"])

            # Negative control: tamper link-e-program cache binary -> publication chain MUST FAIL!
            brep = json.loads((out_dir / "pkg-build/build-report.json").read_text())
            (out_dir / "pkg-cache" / link_key / "program").write_bytes(b"\x7fELF-tampered")
            tampered = runner._resolve_native_link_command(brep, out_dir / "pkg-build/bin/program", out_dir, out_dir / "pkg-cache")
            self.assertFalse(tampered["ok"])
            self.assertTrue(any("link-e-program cached binary sha256 mismatch" in r for r in tampered["reasons"]))

    def test_rev6_assemble_cache_cross_check_and_direct_fallback_gates(self):
        """Rev6 controls: independent assemble-cache SHA cross-check, strict publication identity, direct fallback & exit_code==0 gate."""
        with tempfile.TemporaryDirectory() as td:
            tdp = Path(td)
            bdir = tdp / "pkg-build"
            cdir = tdp / "pkg-cache"
            (bdir / "bin").mkdir(parents=True)
            link_key = "1" * 64
            asm_key = "2" * 64
            (cdir / link_key).mkdir(parents=True)
            (cdir / asm_key).mkdir(parents=True)
            work_dir = cdir / f"{link_key}.work-XyZ987"
            work_dir.mkdir(parents=True)

            exe_pub = bdir / "bin/program"
            exe_link_cache = cdir / link_key / "program"
            exe_asm_cache = cdir / asm_key / "program"
            rt_o = tdp / "runtime.o"
            rt_o.write_bytes(b"\x7fELF-rt")
            elf_good = b"\x7fELF-published-good-program"
            elf_other = b"\x7fELF-different-valid-program"
            for p in (exe_pub, exe_link_cache, exe_asm_cache):
                p.write_bytes(elf_good)
            exe_sha = runner.sha256_file(exe_pub)

            def make_two_stage_report(pub_override=None):
                pub = {
                    "name": "program",
                    "key": asm_key,
                    "artifact": str(cdir / asm_key),
                    "binary": str(exe_asm_cache),
                    "files": {"program": exe_sha},
                }
                if pub_override is not None:
                    pub = pub_override
                return {
                    "cache_directory": str(cdir),
                    "builds": [
                        {"job_id": "link-e-program", "key": link_key, "kind": "native link", "cached": False},
                        {"job_id": "assemble-e-program", "key": asm_key, "kind": "executable app:program", "cached": False},
                    ],
                    "pending-publications": [pub],
                    "commands": [{
                        "job_id": "link-e-program",
                        "exit_code": 0,
                        "cwd": str(work_dir),
                        "argv": ["clang", "-O2", "program.o", str(rt_o), "-o", str(work_dir / "program")],
                    }],
                }

            # Baseline: real two-stage structure passes cleanly
            ok_res = runner._resolve_native_link_command(make_two_stage_report(), exe_pub, tdp, cdir)
            self.assertTrue(ok_res["ok"], ok_res)
            self.assertEqual(ok_res["mode"], "two_stage_publication")
            self.assertEqual(ok_res["reasons"], [])
            self.assertEqual(ok_res["assemble_key"], asm_key)

            # Tamper canonical assemble cache file to another valid ELF while keeping published & link cache intact
            exe_asm_cache.write_bytes(elf_other)

            # Negative control 1: omitted publication.binary + tampered assemble cache MUST FAIL
            pub_no_bin = {
                "name": "program",
                "key": asm_key,
                "artifact": str(cdir / asm_key),
                "files": {"program": exe_sha},
            }
            r1 = runner._resolve_native_link_command(make_two_stage_report(pub_no_bin), exe_pub, tdp, cdir)
            self.assertFalse(r1["ok"], r1)
            self.assertEqual(r1["mode"], "two_stage_publication")
            self.assertTrue(any("assemble canonical cached binary sha256 mismatch" in x for x in r1["reasons"]), r1)
            self.assertTrue(any("missing binary path" in x for x in r1["reasons"]), r1)

            # Negative control 2: publication.binary pointing to published ELF itself + tampered assemble cache MUST FAIL
            pub_self_bin = {
                "name": "program",
                "key": asm_key,
                "artifact": str(cdir / asm_key),
                "binary": str(exe_pub),
                "files": {"program": exe_sha},
            }
            r2 = runner._resolve_native_link_command(make_two_stage_report(pub_self_bin), exe_pub, tdp, cdir)
            self.assertFalse(r2["ok"], r2)
            self.assertEqual(r2["mode"], "two_stage_publication")
            self.assertTrue(any("assemble canonical cached binary sha256 mismatch" in x for x in r2["reasons"]), r2)
            self.assertTrue(any("published executable itself" in x for x in r2["reasons"]), r2)

            # Restore assemble cache, verify omitted publication.key / artifact still fails
            exe_asm_cache.write_bytes(elf_good)
            pub_no_key = {
                "name": "program",
                "artifact": str(cdir / asm_key),
                "binary": str(exe_asm_cache),
                "files": {"program": exe_sha},
            }
            r2b = runner._resolve_native_link_command(make_two_stage_report(pub_no_key), exe_pub, tdp, cdir)
            self.assertFalse(r2b["ok"], r2b)
            self.assertTrue(any("missing key" in x for x in r2b["reasons"]), r2b)

            # Negative control 3: direct_output_path MUST reject exit_code == 42, missing exit_code, and bool exit_code
            direct_argv = ["clang", "-O2", "program.o", str(rt_o), "-o", str(exe_pub)]
            for bad_cmd in (
                {"exit_code": 42, "cwd": str(bdir), "argv": direct_argv},
                {"cwd": str(bdir), "argv": direct_argv},
                {"exit_code": None, "cwd": str(bdir), "argv": direct_argv},
                {"exit_code": False, "cwd": str(bdir), "argv": direct_argv},
                {"exit_code": "0", "cwd": str(bdir), "argv": direct_argv},
            ):
                r3 = runner._resolve_native_link_command({"commands": [bad_cmd]}, exe_pub, tdp, cdir)
                self.assertFalse(r3["ok"], (bad_cmd, r3))
                self.assertEqual(r3["mode"], "direct_output_path")

            # Positive check: single-step direct fixture with explicit integer exit_code == 0 passes
            r3_ok = runner._resolve_native_link_command(
                {"commands": [{"exit_code": 0, "cwd": str(bdir), "argv": direct_argv}]},
                exe_pub, tdp, cdir,
            )
            self.assertTrue(r3_ok["ok"], r3_ok)
            self.assertEqual(r3_ok["mode"], "direct_output_path")

            # Negative control 4: report containing only other-target builds MUST NOT fall back to direct_output_path
            other_builds_report = {
                "cache_directory": str(cdir),
                "builds": [{"job_id": "link-e-other", "key": "3" * 64, "kind": "native link", "cached": False}],
                "commands": [{"exit_code": 0, "cwd": str(bdir), "argv": direct_argv}],
            }
            r4 = runner._resolve_native_link_command(other_builds_report, exe_pub, tdp, cdir)
            self.assertFalse(r4["ok"], r4)
            self.assertEqual(r4["mode"], "two_stage_publication")

    def test_resolve_gc_prefix_honors_explicit_env_and_stages_multiarch_libdir(self):
        """Rev5 B2 control: valid MLF_GC_PREFIX is honored over /usr; multiarch Debian/Ubuntu libdir is staged cleanly."""
        with tempfile.TemporaryDirectory() as td:
            tdp = Path(td)
            # 1. Explicit valid MLF_GC_PREFIX MUST be used even if pkg-config returns /usr
            explicit = tdp / "explicit-gc"
            (explicit / "include/gc").mkdir(parents=True)
            (explicit / "include/gc.h").write_text("/* gc */\n")
            (explicit / "lib").mkdir(parents=True)
            (explicit / "lib/libgc.a").write_bytes(b"!<arch>\n")
            with mock.patch.object(runner.subprocess, "check_output", return_value="/usr"):
                got = runner.resolve_gc_prefix({"MLF_GC_PREFIX": str(explicit)}, tdp / "out1")
            self.assertEqual(Path(got).resolve(), explicit.resolve())

            # 2. Multiarch layout (prefix=/usr lacks /usr/lib/libgc.a, libdir has libgc.a) -> auto-staged!
            sys_inc = tdp / "sys-include"
            (sys_inc / "gc").mkdir(parents=True)
            (sys_inc / "gc/gc_config_macros.h").write_text("/* cfg */\n")
            (sys_inc / "gc.h").write_text("/* gc */\n")
            sys_lib = tdp / "sys-lib-multiarch"
            sys_lib.mkdir(parents=True)
            (sys_lib / "libgc.a").write_bytes(b"!<arch>\nmultiarch-gc")

            def fake_pc(argv, **kw):
                if "--variable=prefix" in argv:
                    return str(tdp / "non-staged-usr")
                if "--variable=includedir" in argv:
                    return str(sys_inc)
                if "--variable=libdir" in argv:
                    return str(sys_lib)
                raise AssertionError(argv)

            with mock.patch.dict(os.environ, {}, clear=False), \
                 mock.patch.object(runner.subprocess, "check_output", side_effect=fake_pc):
                os.environ.pop("MLF_GC_PREFIX", None)
                staged = Path(runner.resolve_gc_prefix({}, tdp / "out2"))
            self.assertTrue(runner._is_valid_gc_prefix(staged))
            self.assertEqual((staged / "lib/libgc.a").resolve(), (sys_lib / "libgc.a").resolve())

            # 3. Live host check on ubuntu-wsl (if pkg-config bdw-gc is installed)
            if runner.shutil.which("pkg-config"):
                chk = subprocess.run(["pkg-config", "--exists", "bdw-gc"])
                if chk.returncode == 0:
                    live_p = Path(runner.resolve_gc_prefix({}, tdp / "out-live"))
                    self.assertTrue(runner._is_valid_gc_prefix(live_p))

    def test_provider_sha_mismatch_adapter_hash_and_runtime_pin_conflict(self):
        """Rev3 B2 negative control: stale receipt SHA rejected; adapter archive swap changes hash; runtime_pin conflict fails."""
        with tempfile.TemporaryDirectory() as td:
            tdp = Path(td)
            obj_new = tdp / "library.o"
            obj_new.write_bytes(b"\x7fELF-new-provider-object")
            stale_sha = "020afb3c" + "0" * 56
            chk_bad = runner.verify_native_providers(
                ["dep-helperlib"],
                [{"dependency": "dep-helperlib/0.1.0/library", "mode": "native", "reason": "ok"}],
                [{"dependency": "dep-helperlib/0.1.0/library", "object_path": str(obj_new), "declared_sha256": stale_sha}],
                ["clang", "program.o", str(obj_new), "runtime.o", "-o", "program"],
            )
            self.assertFalse(chk_bad["ok"])
            self.assertTrue(any("sha256 mismatch" in r for r in chk_bad["reasons"]))

            # Adapter archive hash tracks in-place replacement; conflicting runtime_pins rejected
            src_dir = tdp / "src"
            (src_dir / "runtime").mkdir(parents=True)
            rt_c = src_dir / "runtime/mlf_runtime.c"
            rt_c.write_text("/* v1 */\n")
            dep_dir = tdp / "setup/dependencies"
            pdb_dir = dep_dir / "package-db"
            adapter_lib = dep_dir / "adapter-lib"
            pdb_dir.mkdir(parents=True)
            adapter_lib.mkdir(parents=True)
            adapter_a = adapter_lib / "libHSmlf-shape-primitives.a"
            adapter_a.write_bytes(b"!<arch>\nadapter-v1")
            (pdb_dir / "mlf-shape-primitives.conf").write_text(f"name: mlf-shape-primitives\nlibrary-dirs: {adapter_lib}\n")
            rt_o = dep_dir / "runtime.o"
            rt_o.write_bytes(b"\x7fELF")
            prep_json = tdp / "setup/preparation.json"
            prep_json.write_text(json.dumps({"runtime_pins": {str(rt_c): runner.sha256_file(rt_c)}}))

            setup_prod = {
                "producer": str(tdp / "prod"),
                "source": str(src_dir),
                "runtime": str(rt_o),
                "builtin": str(tdp / "setup/builtin"),
                "package_db": str(pdb_dir),
                "clang": "/usr/bin/clang",
                "ghc": "/usr/bin/ghc",
                "runtime_cflags": [],
                "libs": [],
            }
            id1 = runner.resolve_setup_identity(setup_prod)
            self.assertTrue(id1["identity_ok"])
            self.assertIn(str(adapter_a.resolve()), id1["adapter_files_sha256"])

            # Swap adapter archive in-place -> fingerprint MUST change!
            adapter_a.write_bytes(b"!<arch>\nadapter-v2-modified")
            id2 = runner.resolve_setup_identity(setup_prod)
            self.assertNotEqual(id1["adapter_fingerprint_sha256"], id2["adapter_fingerprint_sha256"])

            # Tamper preparation runtime_pins -> identity_ok MUST become False and compile MUST reject!
            prep_json.write_text(json.dumps({"runtime_pins": {str(rt_c): "deadbeef" * 8}}))
            id3 = runner.resolve_setup_identity(setup_prod)
            self.assertFalse(id3["identity_ok"])
            self.assertTrue(any("runtime_pin" in c for c in id3["identity_conflicts"]))
            main_hs = tdp / "Main.hs"
            main_hs.write_text("module Main where\nmain = putStrLn \"ok\"\n")
            comp_bad = runner.compile_single_or_fused("conflict_test", main_hs, [], setup_prod, [], tdp / "trace.o", tdp / "out-c")
            self.assertFalse(comp_bad["mlf"]["ok"])
            self.assertEqual(comp_bad["mlf"]["status"], "toolchain_identity_conflict")


class TestBlocker3SlopesAndCalibration(unittest.TestCase):
    def test_interleaved_schedule_symmetry(self):
        sched = runner.build_interleaved_schedule(["ghc", "mlf"], ["n0", "n1", "n2"], blocks=2)
        self.assertEqual(len(sched), 24)
        for lane in ("ghc", "mlf"):
            for scale in ("n0", "n1", "n2"):
                fwd = [x for x in sched if x["lane"] == lane and x["scale"] == scale and x["half"] == "forward"]
                rev = [x for x in sched if x["lane"] == lane and x["scale"] == scale and x["half"] == "reverse"]
                self.assertEqual(len(fwd), 2)
                self.assertEqual(len(rev), 2)

    def test_varying_workload_paired_graph_and_bitstream_never_emit_slope_ratio(self):
        """B3 negative control: multi-dimensional paired graph/bitstream MUST NOT emit a slope ratio."""
        with tempfile.TemporaryDirectory() as td:
            specs = probes.build_probe_specs(Path(td), filters=["12_worker_graph_dense", "12_worker_bitstream_decode"], mode="paired")
            self.assertEqual(len(specs), 2)
            for sp in specs:
                per_scale = {
                    r["scale"]: {
                        "ghc_status": "ok", "mlf_status": "ok",
                        "summary": {"ghc_wall_median_s": 0.05, "mlf_wall_median_s": 0.25, "ghc_cpu_median_s": 0.05, "mlf_cpu_median_s": 0.25},
                    }
                    for r in sp["runs"]
                }
                sl = runner._evaluate_slopes(sp["runs"], per_scale)
                self.assertEqual(sl["status"], "ineligible_varying_workload")
                self.assertNotIn("wall_slope_ratio_mlf_over_ghc", sl)

    def test_slope_preconditions_zero_point_and_30ms_denominator(self):
        # Missing zero point -> ineligible_no_zero_point
        no_zero = [
            {"scale": "n1", "n": 1000, "args": ["1000"], "expected": "1\n"},
            {"scale": "n2", "n": 4000, "args": ["4000"], "expected": "2\n"},
        ]
        per_ok = {
            "n1": {"ghc_status": "ok", "mlf_status": "ok", "summary": {"ghc_wall_median_s": 0.02, "mlf_wall_median_s": 0.10, "ghc_cpu_median_s": 0.02, "mlf_cpu_median_s": 0.10}},
            "n2": {"ghc_status": "ok", "mlf_status": "ok", "summary": {"ghc_wall_median_s": 0.08, "mlf_wall_median_s": 0.40, "ghc_cpu_median_s": 0.08, "mlf_cpu_median_s": 0.40}},
        }
        self.assertEqual(runner._evaluate_slopes(no_zero, per_ok)["status"], "ineligible_no_zero_point")

        # Valid zero point + non-positive slope (t2 < t1) -> non_positive_slope
        with_zero = [
            {"scale": "n0", "n": 0, "args": ["0"], "expected": "0\n"},
            *no_zero,
        ]
        per_nonpos = dict(per_ok)
        per_nonpos["n0"] = {"ghc_status": "ok", "mlf_status": "ok", "summary": {"ghc_wall_median_s": 0.002, "mlf_wall_median_s": 0.003, "ghc_cpu_median_s": 0.002, "mlf_cpu_median_s": 0.003}}
        per_nonpos["n2"] = {"ghc_status": "ok", "mlf_status": "ok", "summary": {"ghc_wall_median_s": 0.008, "mlf_wall_median_s": 0.40, "ghc_cpu_median_s": 0.008, "mlf_cpu_median_s": 0.40}}
        sl_nonpos = runner._evaluate_slopes(with_zero, per_nonpos)
        self.assertEqual(sl_nonpos["status"], "non_positive_slope")
        self.assertIsNone(sl_nonpos["wall_slope_ratio_mlf_over_ghc"])

        # Valid zero point + positive slope but under-resolved GHC (< 30 ms) -> under_resolved_denominator
        per_short = dict(per_nonpos)
        per_short["n1"] = {"ghc_status": "ok", "mlf_status": "ok", "summary": {"ghc_wall_median_s": 0.004, "mlf_wall_median_s": 0.10, "ghc_cpu_median_s": 0.004, "mlf_cpu_median_s": 0.10}}
        per_short["n2"] = {"ghc_status": "ok", "mlf_status": "ok", "summary": {"ghc_wall_median_s": 0.008, "mlf_wall_median_s": 0.40, "ghc_cpu_median_s": 0.008, "mlf_cpu_median_s": 0.40}}
        sl_short = runner._evaluate_slopes(with_zero, per_short)
        self.assertEqual(sl_short["status"], "under_resolved_denominator")
        self.assertIsNone(sl_short["wall_slope_ratio_mlf_over_ghc"])

        # Valid zero point + N2 >= 30ms -> ok with exact slope ratio
        per_good = dict(per_short)
        per_good["n1"] = {"ghc_status": "ok", "mlf_status": "ok", "summary": {"ghc_wall_median_s": 0.023, "mlf_wall_median_s": 0.103, "ghc_cpu_median_s": 0.023, "mlf_cpu_median_s": 0.103}}
        per_good["n2"] = {"ghc_status": "ok", "mlf_status": "ok", "summary": {"ghc_wall_median_s": 0.083, "mlf_wall_median_s": 0.403, "ghc_cpu_median_s": 0.083, "mlf_cpu_median_s": 0.403}}
        sl_good = runner._evaluate_slopes(with_zero, per_good)
        self.assertEqual(sl_good["status"], "ok")
        self.assertEqual(sl_good["wall_slope_ratio_mlf_over_ghc"], 5.0)

    def test_calibrate_lane_iters_scales_fast_lane_beyond_500k(self):
        """B3: fast GHC lane (2 ns/iter) calibrates independently well past 500k to reach >= 35 ms."""
        def fake_run(binary, argv, env, pin_cpu, timeout=15.0):
            n = int(argv[0])
            return {"status": "ok", "wall_s": 0.003 + n * 2e-9}

        with mock.patch.object(existing_shapes, "run_pinned_once", side_effect=fake_run):
            cal = existing_shapes.calibrate_lane_iters(Path("/fake/ghc"), 13, {}, 0, target_s=0.08, min_s=0.035)
        self.assertEqual(cal["status"], "ok")
        self.assertGreater(cal["iters"], 10_000_000)


class TestBlocker4CliErrorPreservation(unittest.TestCase):
    def _write_fake_setup(self, td: Path) -> Path:
        prod = td / "prod"
        (prod / "bin").mkdir(parents=True)
        (prod / "bin/emlf").write_bytes(b"emlf")
        (prod / "bin/mlfpkg").write_bytes(b"mlfpkg")
        rt = td / "runtime.o"
        rt.write_bytes(b"rt")
        (td / "builtin.mlfci").write_bytes(b"ci")
        (td / "builtin.mlfco").write_bytes(b"co")
        setup = {
            "producer": str(prod), "ghc": "/usr/bin/ghc", "clang": "/usr/bin/clang",
            "package_db": str(td / "pkgdb"), "runtime": str(rt), "runtime_cflags": [],
            "libs": [], "builtin": str(td / "builtin"),
            "identity": {"ghc_version": "9.14.1", "clang_version": "21.0", "producer_emlf_sha256": "0" * 64},
        }
        sp = td / "setup.json"
        sp.write_text(json.dumps(setup))
        return sp

    def test_cli_probes_compile_failure_writes_json_and_exits_nonzero(self):
        with tempfile.TemporaryDirectory() as td:
            tdp = Path(td)
            sp = self._write_fake_setup(tdp)
            out = tdp / "out-probes"
            fail_comp = {"compile_route": "single-crate-checked", "ghc": {"ok": False}, "mlf": {"ok": False}}
            with mock.patch.object(cli, "get_native_target_flags", return_value=[]), \
                 mock.patch.object(cli, "compile_trace_object", return_value=tdp / "trace.o"), \
                 mock.patch.object(cli, "compile_single_or_fused", return_value=fail_comp):
                rc = cli.main(["probes", "--setup-prod", str(sp), "--out", str(out), "--filter", "01_scalar_loop_small63", "--blocks", "1"])
            self.assertEqual(rc, 1)
            doc = json.loads((out / "results.json").read_text())
            self.assertEqual(doc["summary"]["total_requested"], 1)
            self.assertEqual(doc["summary"]["unexpected_failure"], 1)
            self.assertEqual(doc["results"][0]["status"], "compile_failed")

    def test_cli_xc_matrix_compile_failure_no_path_none_crash_and_writes_json(self):
        with tempfile.TemporaryDirectory() as td:
            tdp = Path(td)
            sp = self._write_fake_setup(tdp)
            out = tdp / "out-xc"
            fail_comp = {"compile_route": "single-crate-checked", "ghc": {"ok": False, "binary": None}, "mlf": {"ok": False, "binary": None}}
            fail_native = {"ok": False, "compile_route": "multi-crate-per-crate-native-fallback", "fallback_reason": "provider dep-helperlib fell back to IR", "binary": None}
            with mock.patch.object(cli, "get_native_target_flags", return_value=[]), \
                 mock.patch.object(cli, "compile_trace_object", return_value=tdp / "trace.o"), \
                 mock.patch.object(cli, "ensure_build_runner", return_value=tdp / "runner"), \
                 mock.patch.object(cli, "compile_single_or_fused", return_value=fail_comp), \
                 mock.patch.object(cli, "compile_per_crate_native", return_value=fail_native):
                rc = cli.main(["xc-matrix", "--setup-prod", str(sp), "--out", str(out), "--filter", "11_xc_L1_helper", "--blocks", "1"])
            self.assertEqual(rc, 1)
            doc = json.loads((out / "xc-matrix-results.json").read_text())
            self.assertEqual(doc["summary"]["total_requested"], 3)
            self.assertEqual(doc["summary"]["unexpected_failure"], 3)
            self.assertEqual(doc["layers"][0]["multi_crate_per_crate_native"]["status"], "native_provider_fallback")

    def test_cli_existing_compile_failure_preserves_all_25_rows_and_exits_nonzero(self):
        with tempfile.TemporaryDirectory() as td:
            tdp = Path(td)
            sp = self._write_fake_setup(tdp)
            out = tdp / "out-ex"
            fail_comp = {"compile_route": "whole-program-module-emit-llvm-gc", "ghc": {"ok": False, "binary": None}, "mlf": {"ok": False, "binary": None}}
            with mock.patch.object(cli, "get_native_target_flags", return_value=[]), \
                 mock.patch.object(cli, "compile_trace_object", return_value=tdp / "trace.o"), \
                 mock.patch.object(existing_shapes, "compile_single_or_fused", return_value=fail_comp):
                rc = cli.main(["existing", "--setup-prod", str(sp), "--out", str(out), "--skip-compiler-shapes", "--blocks", "1"])
            self.assertEqual(rc, 1)
            doc = json.loads((out / "existing-results.json").read_text())
            # 15 Iteration + 1 FoldM + 9 Patricia = 25 cases MUST ALL be present!
            self.assertEqual(len(doc["results"]), 25)
            self.assertEqual(doc["summary"]["total_requested"], 25)
            self.assertEqual(doc["summary"]["unexpected_failure"], 25)
            self.assertTrue(all(r["status"] == "compile_failed" for r in doc["results"]))

    def test_cli_preflight_failure_overwrites_stale_report_and_xc_timeout_isolates_columns(self):
        """Rev3 B4 negative control: preflight exit 42 overwrites stale JSON; native TimeoutExpired isolates sibling columns."""
        with tempfile.TemporaryDirectory() as td:
            tdp = Path(td)
            sp = self._write_fake_setup(tdp)

            # 1. Reused output dir with a stale passing JSON + flags query exiting 42 -> preserves requested probe row!
            reused_out = tdp / "out-reused"
            reused_out.mkdir()
            stale = {"schema": runner.SCHEMA_VERSION, "run_id": "stale-prior-run", "summary": {"unexpected_failure": 0, "passed": 5}}
            (reused_out / "results.json").write_text(json.dumps(stale))
            with mock.patch.object(cli, "get_native_target_flags", side_effect=subprocess.CalledProcessError(42, ["emlf", "flags"])):
                rc_reused = cli.main(["probes", "--setup-prod", str(sp), "--out", str(reused_out), "--filter", "01_scalar_loop_small63", "--blocks", "1"])
            self.assertEqual(rc_reused, 1)
            doc_reused = json.loads((reused_out / "results.json").read_text())
            self.assertNotEqual(doc_reused.get("run_id"), "stale-prior-run")
            self.assertEqual(doc_reused["status"], "preflight_failed")
            self.assertEqual(len(doc_reused["results"]), 1)
            self.assertEqual(doc_reused["summary"]["total_requested"], 1)
            self.assertEqual(doc_reused["summary"]["not_executed"], 1)
            self.assertEqual(doc_reused["summary"]["preflight_errors"], 1)
            self.assertGreaterEqual(doc_reused["summary"]["unexpected_failure"], 1)
            self.assertEqual(doc_reused["request"]["filter"], "01_scalar_loop_small63")

            # 2. Fresh output dir on xc-matrix L2 with flags query exiting 42 -> preserves ALL 3 requested columns!
            fresh_out = tdp / "out-fresh"
            with mock.patch.object(cli, "get_native_target_flags", side_effect=subprocess.CalledProcessError(42, ["emlf", "flags"])):
                rc_fresh = cli.main(["xc-matrix", "--setup-prod", str(sp), "--out", str(fresh_out), "--filter", "11_xc_L2_monad_either", "--blocks", "1"])
            self.assertEqual(rc_fresh, 1)
            doc_fresh = json.loads((fresh_out / "xc-matrix-results.json").read_text())
            self.assertEqual(doc_fresh["status"], "preflight_failed")
            self.assertEqual(len(doc_fresh["layers"]), 1)
            self.assertEqual(doc_fresh["layers"][0]["layer"], "11_xc_L2_monad_either")
            self.assertEqual(doc_fresh["summary"]["total_requested"], 3)
            self.assertEqual(doc_fresh["summary"]["not_executed"], 3)
            self.assertEqual(doc_fresh["summary"]["preflight_errors"], 1)
            self.assertGreaterEqual(doc_fresh["summary"]["unexpected_failure"], 1)
            self.assertEqual(doc_fresh["request"]["filter"], "11_xc_L2_monad_either")

            # 3. Native build raises TimeoutExpired while SC & FUSED succeed -> sibling columns STILL pass!
            fake_bin = tdp / "fake_bin"
            fake_bin.write_bytes(b"\x7fELF")
            ok_sf = {
                "compile_route": "single-crate-checked",
                "toolchain_identity": {"identity_ok": True},
                "ghc": {"ok": True, "binary": str(fake_bin)},
                "mlf": {"ok": True, "binary": str(fake_bin), "traced_binary": None, "link_cmd": [], "traced_link_cmd": []},
            }

            def fake_ok_measure(case_id, route, ghc_b, mlf_b, traced_b, runs, *a, **kw):
                return {
                    "case_id": case_id, "compile_route": route, "status": "ok",
                    "default_8m": {
                        "status": "ok", "failed_cells": [],
                        "scales": {r["scale"]: {"ghc_status": "ok", "mlf_status": "ok"} for r in runs},
                    },
                    "diagnostic_512m": None, "diagnostics_status": "skipped_by_flag",
                }

            out_to = tdp / "out-xc-timeout"
            with mock.patch.object(cli, "get_native_target_flags", return_value=[]), \
                 mock.patch.object(cli, "compile_trace_object", return_value=tdp / "trace.o"), \
                 mock.patch.object(cli, "ensure_build_runner", return_value=tdp / "runner"), \
                 mock.patch.object(cli, "compile_single_or_fused", return_value=ok_sf), \
                 mock.patch.object(cli, "compile_per_crate_native", side_effect=subprocess.TimeoutExpired(["mlfpkg"], 300)), \
                 mock.patch.object(cli, "measure_probe_interleaved", side_effect=fake_ok_measure):
                rc_to = cli.main(["xc-matrix", "--setup-prod", str(sp), "--out", str(out_to), "--filter", "11_xc_L1_helper", "--blocks", "1", "--no-diagnostics"])
            self.assertEqual(rc_to, 1)
            doc_to = json.loads((out_to / "xc-matrix-results.json").read_text())
            self.assertEqual(doc_to["summary"]["passed"], 2)
            self.assertEqual(doc_to["summary"]["unexpected_failure"], 1)
            self.assertEqual(doc_to["summary"]["not_executed"], 0)
            self.assertEqual(doc_to["layers"][0]["single_crate_checked"]["outcome"], "passed")
            self.assertEqual(doc_to["layers"][0]["multi_crate_fused_ir"]["outcome"], "passed")
            self.assertEqual(doc_to["layers"][0]["multi_crate_per_crate_native"]["status"], "compile_timeout")
            self.assertEqual(doc_to["layers"][0]["multi_crate_per_crate_native"]["outcome"], "unexpected_failure")


class TestBlocker5TopologyAndWarnings(unittest.TestCase):
    def test_cpu_list_parsing_and_real_host_auto_selection(self):
        self.assertEqual(runner.parse_cpu_list("0"), [0])
        self.assertEqual(runner.parse_cpu_list("0,16"), [0, 16])
        self.assertEqual(runner.parse_cpu_list("0-2,8-9"), [0, 1, 2, 8, 9])

        allowed = runner.get_allowed_cpus()
        sel = runner.pick_quiet_cpu(policy="auto", sample_seconds=0.05)
        self.assertIn(sel["cpu"], allowed)
        self.assertIn(sel["topology"]["status"], ("no_smt_sibling", "smt_siblings", "topology_unavailable"))

        # CCD1 policy on a 6-core (0..5) affinity MUST fail loudly, never pick unavailable CPU 8!
        with self.assertRaises(ValueError):
            runner.pick_quiet_cpu(policy="ccd1", allowed_cpus=[0, 1, 2, 3, 4, 5], sample_seconds=0.01)

        # Invalid explicit pin_cpu returns env_error
        rec = runner.run_pinned_once(Path("/bin/true"), [], dict(os.environ), pin_cpu=9999)
        self.assertEqual(rec["status"], "env_error:invalid_pin_cpu")

        # Empty /proc/stat diff returns explicit stat_unavailable, NEVER 0.0%
        self.assertEqual(runner.diff_proc_stat({}, {})["status"], "stat_unavailable")

    def test_gc_survival_growth_vs_constant_and_argv_slope_guard_and_header_fingerprint(self):
        """Rev3 Warnings: GC growth vs constant, unannotated argv selector slope guard, header-aware helper cache."""
        # 1. Constant gc_number_at_exit=[1,1,1] MUST NOT set verified=True; growth [1,1,3] DOES!
        const_diag = {
            f"s{i}": {"mlf_trace": {"stdout_verified": True, "gc_number_at_exit": 1}}
            for i in range(3)
        }
        g_const = runner._summarize_gc_survival(const_diag, run_diag=True)
        self.assertEqual(g_const["status"], "observed_gc_activity_constant")
        self.assertFalse(g_const["verified"])
        self.assertTrue(g_const["observed_gc"])

        grow_diag = {
            "s0": {"mlf_trace": {"stdout_verified": True, "gc_number_at_exit": 1}},
            "s1": {"mlf_trace": {"stdout_verified": True, "gc_number_at_exit": 1}},
            "s2": {"mlf_trace": {"stdout_verified": True, "gc_number_at_exit": 3}},
        }
        g_grow = runner._summarize_gc_survival(grow_diag, run_diag=True)
        self.assertEqual(g_grow["status"], "observed_gc_growth_over_baseline")
        self.assertTrue(g_grow["verified"])

        # Reverse [3,1,1,1,1] (baseline higher than non-zero runs) MUST NOT be growth_over_baseline!
        rev_diag = {
            "r0": {"mlf_trace": {"stdout_verified": True, "gc_number_at_exit": 3}},
            "r1": {"mlf_trace": {"stdout_verified": True, "gc_number_at_exit": 1}},
            "r2": {"mlf_trace": {"stdout_verified": True, "gc_number_at_exit": 1}},
            "r3": {"mlf_trace": {"stdout_verified": True, "gc_number_at_exit": 1}},
            "r4": {"mlf_trace": {"stdout_verified": True, "gc_number_at_exit": 1}},
        }
        g_rev = runner._summarize_gc_survival(rev_diag, run_diag=True)
        self.assertEqual(g_rev["status"], "observed_gc_variation_without_growth")
        self.assertFalse(g_rev["verified"])
        self.assertTrue(g_rev["observed_gc"])

        # 2. Unannotated scale_specs varying a selector argv token MUST be rejected by _evaluate_slopes!
        sneaky_specs = [
            {"scale": "n0", "n": 0, "args": ["0", "modeA"], "expected": "0\n"},
            {"scale": "n1", "n": 1000, "args": ["1000", "modeA"], "expected": "1\n"},
            {"scale": "n2", "n": 4000, "args": ["4000", "modeB"], "expected": "2\n"},
        ]
        per_sneaky = {
            "n0": {"ghc_status": "ok", "mlf_status": "ok", "summary": {"ghc_wall_median_s": 0.002, "mlf_wall_median_s": 0.003, "ghc_cpu_median_s": 0.002, "mlf_cpu_median_s": 0.003}},
            "n1": {"ghc_status": "ok", "mlf_status": "ok", "summary": {"ghc_wall_median_s": 0.020, "mlf_wall_median_s": 0.100, "ghc_cpu_median_s": 0.020, "mlf_cpu_median_s": 0.100}},
            "n2": {"ghc_status": "ok", "mlf_status": "ok", "summary": {"ghc_wall_median_s": 0.080, "mlf_wall_median_s": 0.400, "ghc_cpu_median_s": 0.080, "mlf_cpu_median_s": 0.400}},
        }
        sl_sneaky = runner._evaluate_slopes(sneaky_specs, per_sneaky)
        self.assertEqual(sl_sneaky["status"], "ineligible_varying_workload")

        # 3. ensure_build_runner invalidates cached binary when a local runtime/*.h header changes!
        clang_path = runner.shutil.which("clang")
        if clang_path:
            with tempfile.TemporaryDirectory() as td:
                tdp = Path(td)
                rt_dir = tdp / "runtime"
                rt_dir.mkdir()
                hdr = rt_dir / "helper_ret.h"
                hdr.write_text("#define HELPER_RET 0\n")
                (rt_dir / "mlf_build_runner.c").write_text('#include "helper_ret.h"\nint main(void) { return HELPER_RET; }\n')
                sp = {"clang": clang_path, "source": str(tdp)}
                out_bin = tdp / "runner_bin"
                runner.ensure_build_runner(sp, tdp, out_bin)
                self.assertEqual(subprocess.run([str(out_bin)]).returncode, 0)
                hdr.write_text("#define HELPER_RET 3\n")
                runner.ensure_build_runner(sp, tdp, out_bin)
                self.assertEqual(subprocess.run([str(out_bin)]).returncode, 3)

    def test_pin_driver_cpu_allows_running_child_on_other_allowed_cpu(self):
        """Pinning the Python driver to parent_cpu MUST NOT block pinning timed binaries to pin_cpu."""
        allowed = runner.get_allowed_cpus()
        if len(allowed) < 2:
            self.skipTest("Requires at least 2 allowed CPUs")
        pin_cpu, parent_cpu = allowed[0], allowed[-1]
        before = set(os.sched_getaffinity(0))
        with runner.pin_driver_cpu(parent_cpu):
            self.assertEqual(set(os.sched_getaffinity(0)), {parent_cpu})
            rec = runner.run_pinned_once(Path("/bin/true"), [], dict(os.environ), pin_cpu=pin_cpu)
            self.assertEqual(rec["status"], "ok")
            self.assertEqual(rec["pin_cpu"], pin_cpu)
            bad = runner.run_pinned_once(Path("/bin/true"), [], dict(os.environ), pin_cpu=9999)
            self.assertEqual(bad["status"], "env_error:invalid_pin_cpu")
        self.assertEqual(set(os.sched_getaffinity(0)), before)

    def test_non_utf8_stdout_lossless_digest_and_base64(self):
        """W2: non-UTF-8 stdout bytes preserve exact sha256 and base64."""
        pin_cpu = runner.get_allowed_cpus()[0]
        raw = b"\xff\xfe\x00mlf-bytes"
        rec = runner.run_pinned_once(
            Path(sys.executable),
            ["-c", "import sys; sys.stdout.buffer.write(b'\\xff\\xfe\\x00mlf-bytes')"],
            dict(os.environ),
            pin_cpu=pin_cpu,
        )
        self.assertEqual(rec["status"], "ok")
        self.assertFalse(rec["stdout_utf8_valid"])
        self.assertEqual(rec["stdout_sha256"], hashlib.sha256(raw).hexdigest())
        self.assertEqual(base64.b64decode(rec["stdout_base64"]), raw)

    def test_parse_ghc_rts_stats_and_cli_list(self):
        sample = """
       4,194,304 bytes allocated in the heap
          12,344 bytes copied during GC
          44,504 bytes maximum residency (2 sample(s))
               6 MiB total memory in use
  Gen  0         4 colls,     0 par    0.001s   0.001s
  Gen  1         2 colls,     0 par    0.002s   0.002s
  MUT     time    0.123s  (  0.125s elapsed)
  GC      time    0.003s  (  0.003s elapsed)
  Total   time    0.126s  (  0.128s elapsed)
  %GC     time       2.4%  (2.3% elapsed)
"""
        parsed = runner.parse_ghc_rts_stats(sample)
        self.assertEqual(parsed["alloc_bytes"], 4194304)
        self.assertEqual(parsed["gen0_collections"], 4)
        self.assertEqual(parsed["mut_wall_s"], 0.125)

        buf = io.StringIO()
        with redirect_stdout(buf):
            rc = cli.main(["list"])
        self.assertEqual(rc, 0)
        self.assertIn("mlf-114-runtime-quality-v2", buf.getvalue())

    def test_wrap_compiler_shape_source_and_oracle(self):
        cs_dir = HERE.parent / "compiler-shapes"
        if not cs_dir.is_dir():
            self.skipTest("compiler-shapes directory not found")
        sys.path.insert(0, str(cs_dir))
        import generate as cs_generate
        with tempfile.TemporaryDirectory() as td:
            for fam, expected_route in [
                ("flat_functions", "single-crate-checked"),
                ("state_updates", "single-crate-checked"),
                ("tail_forwarding_import", "multi-crate-fused-ir"),
            ]:
                with self.subTest(family=fam):
                    spec = existing_shapes.wrap_compiler_shape_source(cs_generate, fam, 4, Path(td) / fam)
                    self.assertEqual(spec["compile_route"], expected_route)
                    out_txt = existing_shapes.compiler_shape_oracle(cs_generate, fam, 4, 25, 13)
                    int(out_txt.strip())


if __name__ == "__main__":
    unittest.main()
