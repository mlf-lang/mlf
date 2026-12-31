#!/usr/bin/env python3
"""Offline unit tests and negative controls for tools/performance/frozen-build/benchmark.py."""
from __future__ import annotations

import copy
import json
import os
from pathlib import Path
import shutil
import stat
import subprocess
import sys
import tempfile
import unittest

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
sys.path.insert(0, str(HERE))
import benchmark  # noqa: E402


SAMPLE_RTS_OUTPUT = """'/tmp/emlf-rts' +RTS '-F2' '-A32m' '-t/tmp/run.stats' '--machine-readable'
 [("bytes allocated", "1000000000")
 ,("num_GCs", "42")
 ,("average_bytes_used", "12345678")
 ,("max_bytes_used", "50000000")
 ,("num_byte_usage_samples", "10")
 ,("peak_megabytes_allocated", "256")
 ,("mut_cpu_seconds", "12.500000")
 ,("mut_wall_seconds", "12.800000")
 ,("GC_cpu_seconds", "3.250000")
 ,("GC_wall_seconds", "3.300000")
 ,("total_cpu_seconds", "15.750000")
 ,("total_wall_seconds", "16.100000")
 ,("major_gcs", "7")
 ,("allocated_bytes", "1000000000")
 ,("max_live_bytes", "50000000")
 ,("max_mem_in_use_bytes", "268435456")
 ,("copied_bytes", "200000000")
 ,("productivity_cpu_percent", "0.793650")
 ,("sparks_dud ", "0")
 ,("n_capabilities", "1")
 ]
"""


def sample_config() -> dict:
    return {
        'schema': benchmark.CONFIG_SCHEMA,
        'frozen_source': {
            'commit': '12661950e73943b1272188d3e59683650ea42fb6',
            'entry': 'MLF.Entry.Emlf',
            'module_count': 108,
            'source_bytes': 6670027,
            'crate_count': 10,
            'workload_tree_sha256': '0' * 64,
        },
        'environment': {
            'runner': 'ubuntu-24.04',
            'ghc_version': '9.14.1',
            'jobs': 1,
            'endpoint': 'crate-plan-v1',
        },
        'gate': {
            'max_rts_allocated_regression_pct': 2.0,
            'max_peak_rss_regression_pct': 8.0,
            'max_wall_regression_pct': 20.0,
            'ratio_hard_gate': False,
            'require_zero_reused_groups': True,
            'require_zero_reused_ghc_modules': True,
            'wall_limit_seconds_per_leg': 900,
            'process_tree_rss_limit_mib': 5120,
            'address_space_limit_mib': 6144,
            'disk_free_floor_mib': 3072,
        },
    }


def sample_compare_report() -> dict:
    return {
        'schema': benchmark.REPORT_SCHEMA,
        'mode': 'compare',
        'complete': True,
        'error': None,
        'head_sha': 'b' * 40,
        'base_sha': 'a' * 40,
        'base_source': 'pull_request:merge_first_parent',
        'frozen_source': {
            'commit': '12661950e73943b1272188d3e59683650ea42fb6',
            'module_count': 108,
            'source_bytes': 6670027,
            'crate_count': 10,
        },
        'cold_build_a_ghc': {
            'passed': True,
            'fresh_shared_modules': 108,
            'reused_modules': 0,
            'wall_seconds': 180.0,
            'cpu_seconds': 175.0,
            'peak_rss_bytes': 1_000_000_000,
            'rts': {'bytes_allocated': 50_000_000_000, 'max_live_bytes': 400_000_000},
            'artifacts': {'emlf': {'bytes': 12_000_000, 'sha256': '1' * 64}},
            'cli_checks': {'version': 'emlf 0.3.0', 'implementation_identity': 'MLF/shared-haskell-v1 GHC'},
        },
        'cold_build_base_hosted_mlf': {
            'passed': True,
            'cpu_pinned': 0,
            'fresh_groups': 6600,
            'reused_groups': 0,
            'wall_seconds': 200.0,
            'cpu_seconds': 195.0,
            'peak_rss_bytes': 1_100_000_000,
            'rts': {'bytes_allocated': 100_000_000_000, 'max_live_bytes': 300_000_000},
            'artifacts': {
                'program_ll': {'bytes': 45_000_000, 'sha256': '2' * 64},
                'emlf': {'bytes': 15_000_000, 'sha256': '3' * 64},
            },
            'cli_checks': {'version': 'emlf 0.3.0', 'implementation_identity': 'MLF/shared-haskell-v1 native-MLF'},
            'stages': [
                {'name': 'cold-b-base:source-to-llvm', 'wall_seconds': 145.0, 'cpu_seconds': 142.0, 'max_rss_bytes': 1_000_000_000},
                {'name': 'cold-b-base:llvm-to-object', 'wall_seconds': 54.0, 'cpu_seconds': 52.0, 'max_rss_bytes': 1_100_000_000},
                {'name': 'cold-b-base:native-link', 'wall_seconds': 1.0, 'cpu_seconds': 1.0, 'max_rss_bytes': 70_000_000},
            ],
        },
        'cold_build_head_hosted_mlf': {
            'passed': True,
            'cpu_pinned': 0,
            'fresh_groups': 6600,
            'reused_groups': 0,
            'wall_seconds': 200.0,
            'cpu_seconds': 195.0,
            'peak_rss_bytes': 1_100_000_000,
            'rts': {'bytes_allocated': 100_000_000_000, 'max_live_bytes': 300_000_000},
            'artifacts': {
                'program_ll': {'bytes': 45_000_000, 'sha256': '2' * 64},
                'emlf': {'bytes': 15_000_000, 'sha256': '3' * 64},
            },
            'cli_checks': {'version': 'emlf 0.3.0', 'implementation_identity': 'MLF/shared-haskell-v1 native-MLF'},
            'stages': [
                {'name': 'cold-b-head:source-to-llvm', 'wall_seconds': 145.0, 'cpu_seconds': 142.0, 'max_rss_bytes': 1_000_000_000},
                {'name': 'cold-b-head:llvm-to-object', 'wall_seconds': 54.0, 'cpu_seconds': 52.0, 'max_rss_bytes': 1_100_000_000},
                {'name': 'cold-b-head:native-link', 'wall_seconds': 1.0, 'cpu_seconds': 1.0, 'max_rss_bytes': 70_000_000},
            ],
        },
        'ratios': {
            'base_hosted_mlf_over_ghc_wall': 1.111111,
            'base_hosted_mlf_over_ghc_cpu': 1.114286,
            'head_hosted_mlf_over_ghc_wall': 1.111111,
            'head_hosted_mlf_over_ghc_cpu': 1.114286,
            'head_hosted_mlf_frontend_over_ghc_wall': 0.805556,
            'head_over_base_wall': 1.0,
            'head_over_base_rts_allocated': 1.0,
            'head_over_base_peak_rss': 1.0,
        },
    }


def git(cwd: Path, *args: str) -> str:
    env = {
        **os.environ,
        'GIT_AUTHOR_NAME': 'Test',
        'GIT_AUTHOR_EMAIL': 'test@example.com',
        'GIT_COMMITTER_NAME': 'Test',
        'GIT_COMMITTER_EMAIL': 'test@example.com',
    }
    return subprocess.check_output(['git', '-C', str(cwd), *args], env=env, text=True, stderr=subprocess.DEVNULL).strip()


class ColdnessAndCacheGuardsTest(unittest.TestCase):
    def test_base_tool_build_uses_only_supported_preparation_jobs(self) -> None:
        class Helper:
            @staticmethod
            def authenticate(producer, source):
                return json.loads((producer / 'argv.json').read_text())

        for supported, jobs, expected in [(False, 4, 1), (True, 4, 4), (True, 1, 1)]:
            with self.subTest(supported=supported, jobs=jobs), tempfile.TemporaryDirectory() as td:
                root = Path(td).resolve()
                script = root / 'tools/shared/build.py'
                script.parent.mkdir(parents=True)
                script.write_text(f"""
import argparse, json
from pathlib import Path
parser = argparse.ArgumentParser()
parser.add_argument('--bootstrap-only', action='store_true')
parser.add_argument('--optimization')
parser.add_argument('--ghc')
parser.add_argument('--cc')
parser.add_argument('--build-dir', type=Path)
if {supported}:
    parser.add_argument('--ghc-jobs', type=int, default=1)
args = parser.parse_args()
args.build_dir.mkdir()
(args.build_dir / 'argv.json').write_text(json.dumps({{
    'jobs': getattr(args, 'ghc_jobs', 1), 'bootstrap': args.bootstrap_only, 'level': args.optimization
}}))
""")
                _, _, result = benchmark.build_base_producer(
                    base_sha='a' * 40, work_dir=root, ghc=Path('ghc'), cc=Path('cc'),
                    helper=Helper, base_source=root, ghc_jobs=jobs,
                )
                self.assertEqual(result, {'jobs': expected, 'bootstrap': True, 'level': '2'})
                self.assertEqual(benchmark.benchmark_env()['MAKEFLAGS'], '-j1')

    def test_ensure_cold_directory_rejects_preexisting_empty_and_nonempty_dirs(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            root = Path(td).resolve()
            fresh = benchmark.ensure_cold_directory(root / 'fresh', 'test')
            self.assertTrue(fresh.is_dir())
            with self.assertRaises(benchmark.ColdnessError):
                benchmark.ensure_cold_directory(fresh, 'test-empty-existing')
            (fresh / 'stale.queries').write_text('{}', encoding='utf-8')
            with self.assertRaises(benchmark.ColdnessError):
                benchmark.ensure_cold_directory(fresh, 'test-nonempty-existing')

    def test_verify_cold_directory_clean_rejects_warm_cache_artifacts(self) -> None:
        for artifact in ('.mlf-build/cache', 'unit.queries', 'unit.mlfci', 'unit.mlfco', 'Mod.o', 'Mod.hi', 'objects/A.o'):
            with tempfile.TemporaryDirectory() as td:
                d = Path(td).resolve() / 'cold'
                d.mkdir()
                target = d / artifact
                target.parent.mkdir(parents=True, exist_ok=True)
                target.write_text('stale', encoding='utf-8')
                with self.assertRaises(benchmark.ColdnessError, msg=f'expected rejection for {artifact}'):
                    benchmark.verify_cold_directory_clean(d, 'cold-test')

    def test_validate_cold_ghc_command_rejects_object_cache_and_missing_force_recomp(self) -> None:
        good = ['ghc', '--make', '-j1', '-O2', '-fforce-recomp', 'Main.hs']
        benchmark.validate_cold_ghc_command(good)
        with self.assertRaises(benchmark.ColdnessError):
            benchmark.validate_cold_ghc_command([*good, '--object-cache', '/tmp/prior'])
        with self.assertRaises(benchmark.ColdnessError):
            benchmark.validate_cold_ghc_command(['ghc', '--make', '-j1', '-O2', 'Main.hs'])
        with self.assertRaises(benchmark.ColdnessError):
            benchmark.validate_cold_ghc_command(['ghc', '--make', '-j4', '-O2', '-fforce-recomp', 'Main.hs'])

    def test_validate_cold_mlf_command_rejects_external_caches(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            root = Path(td).resolve() / '.mlf-build' / 'frozen-build-benchmark'
            cold = root / 'cold-b-base-hosted-mlf'
            cold.mkdir(parents=True)
            emlf_bin = root / 'setup' / 'base' / 'bin' / 'emlf-rts'
            good = [str(emlf_bin), 'build', '--emit', 'llvm', '--steps', str(cold / 'build.plan'), str(cold / 'crate.spec'), '-o', str(cold / 'unit')]
            benchmark.validate_cold_mlf_command(good, cold)
            for flag in ('--object-cache', '--codegen-cache', '--cache', '--cache-dir'):
                with self.assertRaises(benchmark.ColdnessError):
                    benchmark.validate_cold_mlf_command([*good, flag, '/tmp/warm'], cold)
            with self.assertRaises(benchmark.ColdnessError):
                benchmark.validate_cold_mlf_command([*good, '/repo/.mlf-build/shared-cache'], cold)
            with self.assertRaises(benchmark.ColdnessError):
                benchmark.validate_cold_mlf_command([*good, str(root / 'setup' / 'base' / 'stale.queries')], cold)

    def test_verify_ghc_cold_compilation_log_rejects_skipping(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            root = Path(td).resolve()
            mod = root / 'A.hs'
            wrapper = root / 'Main.hs'
            mod.write_text('module A where\n', encoding='utf-8')
            wrapper.write_text('module Main where\n', encoding='utf-8')
            workload = {'modules': [{'module': 'A', 'source': str(mod)}]}
            ok_log = f'[1 of 2] Compiling A ( {mod}, A.o )\n[2 of 2] Compiling Main ( {wrapper}, Main.o )\n'
            self.assertEqual(benchmark.verify_ghc_cold_compilation_log(ok_log, root, workload, wrapper, root), (1, 0))
            warm_log = f'[1 of 2] Skipping A ( {mod}, A.o )\n[2 of 2] Compiling Main ( {wrapper}, Main.o )\n'
            with self.assertRaises(benchmark.ColdnessError):
                benchmark.verify_ghc_cold_compilation_log(warm_log, root, workload, wrapper, root)


class RtsParserAndAggregatorTest(unittest.TestCase):
    def test_parse_and_aggregate_rts_stats(self) -> None:
        rec = benchmark.parse_rts_machine_readable(SAMPLE_RTS_OUTPUT)
        self.assertEqual(rec['bytes_allocated'], 1_000_000_000)
        self.assertEqual(rec['max_live_bytes'], 50_000_000)
        self.assertEqual(rec['num_gcs'], 42)
        self.assertEqual(rec['major_gcs'], 7)
        rec2 = dict(rec, bytes_allocated=250_000_000, max_live_bytes=80_000_000, num_gcs=10)
        agg = benchmark.aggregate_rts_stats([rec, rec2])
        self.assertEqual(agg['command_count'], 2)
        self.assertEqual(agg['bytes_allocated'], 1_250_000_000)
        self.assertEqual(agg['max_live_bytes'], 80_000_000)
        self.assertEqual(agg['num_gcs'], 52)

    def test_reject_invalid_rts_outputs(self) -> None:
        with self.assertRaises(benchmark.ContractError):
            benchmark.parse_rts_machine_readable('')
        with self.assertRaises(benchmark.ContractError):
            benchmark.parse_rts_machine_readable('not machine readable')
        with self.assertRaises(benchmark.ContractError):
            benchmark.parse_rts_machine_readable('[("bytes allocated", "0")]')


class GateEvaluationAndCliExitCodeTest(unittest.TestCase):
    def _run_cli_eval(self, report: dict, config: dict, mode: str = 'compare') -> tuple[int, dict, str]:
        with tempfile.TemporaryDirectory() as td:
            d = Path(td).resolve()
            r_path = d / 'report.json'
            c_path = d / 'config.json'
            out_json = d / 'eval.json'
            out_md = d / 'summary.md'
            r_path.write_text(json.dumps(report), encoding='utf-8')
            c_path.write_text(json.dumps(config), encoding='utf-8')
            proc = subprocess.run(
                [sys.executable, '-B', str(HERE / 'benchmark.py'), 'evaluate',
                 '--report', str(r_path), '--config', str(c_path), '--mode', mode,
                 '--json-out', str(out_json), '--summary-out', str(out_md)],
                capture_output=True, text=True,
            )
            return proc.returncode, json.loads(out_json.read_text(encoding='utf-8')), out_md.read_text(encoding='utf-8')

    def test_pass_with_normal_wall_jitter_no_false_positive(self) -> None:
        report = sample_compare_report()
        # +1.5% RTS (<2%), +5.0% RSS (<8%), +5.0% wall jitter (<20%), +12% ratio -> MUST PASS!
        report['cold_build_head_hosted_mlf']['rts']['bytes_allocated'] = 101_500_000_000
        report['cold_build_head_hosted_mlf']['peak_rss_bytes'] = 1_155_000_000
        report['cold_build_head_hosted_mlf']['wall_seconds'] = 210.0
        report['ratios']['head_hosted_mlf_over_ghc_wall'] = 1.25
        rc, ev, md = self._run_cli_eval(report, sample_config())
        self.assertEqual(rc, 0)
        self.assertTrue(ev['passed'])
        self.assertIn('**PASS**', md)
        self.assertIn('Observational', md)

    def test_pass_with_15pct_shared_runner_wall_noise(self) -> None:
        report = sample_compare_report()
        report['cold_build_head_hosted_mlf']['wall_seconds'] = 230.0  # +15% (< +20% catastrophic guard)
        rc, ev, _ = self._run_cli_eval(report, sample_config())
        self.assertEqual(rc, 0)
        self.assertTrue(ev['passed'])

    def test_rts_allocated_over_threshold_fails_nonzero(self) -> None:
        report = sample_compare_report()
        report['cold_build_head_hosted_mlf']['rts']['bytes_allocated'] = 102_100_000_000  # +2.1% > 2.0%
        rc, ev, md = self._run_cli_eval(report, sample_config())
        self.assertNotEqual(rc, 0)
        self.assertFalse(ev['passed'])
        self.assertEqual([f['code'] for f in ev['failures']], ['rts_allocated_regression'])
        self.assertIn('rts_allocated_regression', md)

    def test_peak_rss_over_threshold_fails_nonzero(self) -> None:
        report = sample_compare_report()
        report['cold_build_head_hosted_mlf']['peak_rss_bytes'] = 1_190_000_000  # +8.18% > 8.0%
        rc, ev, md = self._run_cli_eval(report, sample_config())
        self.assertNotEqual(rc, 0)
        self.assertFalse(ev['passed'])
        self.assertEqual([f['code'] for f in ev['failures']], ['peak_rss_regression'])
        self.assertIn('peak_rss_regression', md)

    def test_catastrophic_wall_over_20pct_fails_nonzero(self) -> None:
        report = sample_compare_report()
        report['cold_build_head_hosted_mlf']['wall_seconds'] = 241.0  # +20.5% > 20.0%
        rc, ev, md = self._run_cli_eval(report, sample_config())
        self.assertNotEqual(rc, 0)
        self.assertFalse(ev['passed'])
        self.assertEqual([f['code'] for f in ev['failures']], ['catastrophic_wall_regression'])
        self.assertIn('catastrophic_wall_regression', md)

    def test_reused_groups_or_missing_artifacts_fail_nonzero(self) -> None:
        report = sample_compare_report()
        report['cold_build_head_hosted_mlf']['reused_groups'] = 1
        rc, ev, _ = self._run_cli_eval(report, sample_config())
        self.assertNotEqual(rc, 0)
        self.assertIn('cold_build_head_contract_failed', [f['code'] for f in ev['failures']])

        report2 = sample_compare_report()
        report2['cold_build_head_hosted_mlf']['artifacts']['program_ll']['bytes'] = 0
        rc2, ev2, _ = self._run_cli_eval(report2, sample_config())
        self.assertNotEqual(rc2, 0)
        self.assertIn('cold_build_head_contract_failed', [f['code'] for f in ev2['failures']])

    def test_trend_mode_succeeds_without_base_and_fails_on_contract_error(self) -> None:
        report = sample_compare_report()
        report['mode'] = 'trend'
        del report['cold_build_base_hosted_mlf']
        rc, ev, md = self._run_cli_eval(report, sample_config(), mode='trend')
        self.assertEqual(rc, 0)
        self.assertTrue(ev['passed'])
        self.assertIn('Main Cold Build Trend', md)

        broken = copy.deepcopy(report)
        broken['cold_build_a_ghc']['reused_modules'] = 3
        rc2, ev2, _ = self._run_cli_eval(broken, sample_config(), mode='trend')
        self.assertNotEqual(rc2, 0)
        self.assertFalse(ev2['passed'])

    def test_incomplete_or_error_report_fails_nonzero(self) -> None:
        report = sample_compare_report()
        report['complete'] = False
        report['error'] = 'ContractError: post-build pin check failed'
        rc, ev, _ = self._run_cli_eval(report, sample_config())
        self.assertNotEqual(rc, 0)
        self.assertFalse(ev['passed'])
        codes = {f['code'] for f in ev['failures']}
        self.assertIn('report_incomplete', codes)
        self.assertIn('report_has_error', codes)

        report_err_only = sample_compare_report()
        report_err_only['error'] = 'unexpected tail error'
        rc2, ev2, _ = self._run_cli_eval(report_err_only, sample_config())
        self.assertNotEqual(rc2, 0)
        self.assertFalse(ev2['passed'])
        self.assertIn('report_has_error', [f['code'] for f in ev2['failures']])

    def test_missing_ghc_artifacts_fails_nonzero(self) -> None:
        report = sample_compare_report()
        del report['cold_build_a_ghc']['artifacts']
        rc, ev, _ = self._run_cli_eval(report, sample_config())
        self.assertNotEqual(rc, 0)
        self.assertFalse(ev['passed'])
        self.assertIn('cold_build_a_contract_failed', [f['code'] for f in ev['failures']])

        report_bad_sha = sample_compare_report()
        report_bad_sha['cold_build_a_ghc']['artifacts']['emlf']['sha256'] = 'not-a-sha'
        rc2, ev2, _ = self._run_cli_eval(report_bad_sha, sample_config())
        self.assertNotEqual(rc2, 0)
        self.assertIn('cold_build_a_contract_failed', [f['code'] for f in ev2['failures']])

    def test_missing_or_wrong_cli_checks_fails_nonzero(self) -> None:
        for key, fail_code in [
            ('cold_build_head_hosted_mlf', 'cold_build_head_contract_failed'),
            ('cold_build_base_hosted_mlf', 'cold_build_base_contract_failed'),
            ('cold_build_a_ghc', 'cold_build_a_contract_failed'),
        ]:
            report = sample_compare_report()
            del report[key]['cli_checks']
            rc, ev, _ = self._run_cli_eval(report, sample_config())
            self.assertNotEqual(rc, 0, msg=f'expected failure when cli_checks missing on {key}')
            self.assertFalse(ev['passed'])
            self.assertIn(fail_code, [f['code'] for f in ev['failures']])

        wrong_ident = sample_compare_report()
        wrong_ident['cold_build_head_hosted_mlf']['cli_checks']['implementation_identity'] = 'MLF/shared-haskell-v1 GHC'
        rc2, ev2, _ = self._run_cli_eval(wrong_ident, sample_config())
        self.assertNotEqual(rc2, 0)
        self.assertIn('cold_build_head_contract_failed', [f['code'] for f in ev2['failures']])

    def test_missing_ratios_fails_nonzero(self) -> None:
        report = sample_compare_report()
        del report['ratios']
        rc, ev, _ = self._run_cli_eval(report, sample_config())
        self.assertNotEqual(rc, 0)
        self.assertFalse(ev['passed'])
        self.assertIn('missing_or_invalid_ratios', [f['code'] for f in ev['failures']])

        trend = sample_compare_report()
        trend['mode'] = 'trend'
        del trend['cold_build_base_hosted_mlf']
        del trend['ratios']['head_hosted_mlf_over_ghc_wall']
        rc2, ev2, _ = self._run_cli_eval(trend, sample_config(), mode='trend')
        self.assertNotEqual(rc2, 0)
        self.assertFalse(ev2['passed'])
        self.assertIn('missing_or_invalid_ratios', [f['code'] for f in ev2['failures']])

    def test_boolean_metrics_rejected_as_invalid_numbers(self) -> None:
        cases = [
            (
                'rts.bytes_allocated',
                lambda r: r['cold_build_head_hosted_mlf']['rts'].__setitem__('bytes_allocated', True),
                {'missing_rts_allocated_bytes', 'cold_build_head_contract_failed'},
            ),
            (
                'peak_rss_bytes',
                lambda r: r['cold_build_head_hosted_mlf'].__setitem__('peak_rss_bytes', True),
                {'missing_peak_rss_bytes', 'cold_build_head_contract_failed'},
            ),
            (
                'artifacts.emlf.bytes',
                lambda r: r['cold_build_head_hosted_mlf']['artifacts']['emlf'].__setitem__('bytes', True),
                {'cold_build_head_contract_failed'},
            ),
            (
                'ghc.artifacts.emlf.bytes',
                lambda r: r['cold_build_a_ghc']['artifacts']['emlf'].__setitem__('bytes', True),
                {'cold_build_a_contract_failed'},
            ),
            (
                'wall_seconds',
                lambda r: r['cold_build_head_hosted_mlf'].__setitem__('wall_seconds', True),
                {'missing_wall_seconds', 'cold_build_head_contract_failed'},
            ),
            (
                'ratios.head_hosted_mlf_over_ghc_wall',
                lambda r: r['ratios'].__setitem__('head_hosted_mlf_over_ghc_wall', True),
                {'missing_or_invalid_ratios'},
            ),
            (
                'reused_groups_bool_false',
                lambda r: r['cold_build_head_hosted_mlf'].__setitem__('reused_groups', False),
                {'cold_build_head_contract_failed'},
            ),
            (
                'fresh_groups_bool_true',
                lambda r: r['cold_build_head_hosted_mlf'].__setitem__('fresh_groups', True),
                {'cold_build_head_contract_failed'},
            ),
        ]
        for label, mutate, expected_codes in cases:
            with self.subTest(case=label):
                report = sample_compare_report()
                mutate(report)
                rc, ev, md = self._run_cli_eval(report, sample_config())
                self.assertNotEqual(rc, 0, msg=f'{label} must fail nonzero')
                self.assertFalse(ev['passed'], msg=f'{label} must fail evaluation')
                got_codes = {f['code'] for f in ev['failures']}
                self.assertTrue(
                    expected_codes.issubset(got_codes),
                    msg=f'{label}: expected {expected_codes}, got {got_codes}',
                )
                self.assertIn('**FAIL**', md)


class BaseShaResolutionTest(unittest.TestCase):
    def _init_repo(self, root: Path) -> dict[str, str]:
        git(root, 'init', '-b', 'main')
        (root / 'f.txt').write_text('base\n', encoding='utf-8')
        git(root, 'add', 'f.txt')
        git(root, 'commit', '-m', 'c0')
        c0 = git(root, 'rev-parse', 'HEAD')

        # Branch PR off c0
        git(root, 'checkout', '-b', 'pr-branch')
        (root / 'pr.txt').write_text('pr\n', encoding='utf-8')
        git(root, 'add', 'pr.txt')
        git(root, 'commit', '-m', 'pr1')
        pr_head = git(root, 'rev-parse', 'HEAD')

        # Advance main to c1
        git(root, 'checkout', 'main')
        (root / 'main.txt').write_text('main1\n', encoding='utf-8')
        git(root, 'add', 'main.txt')
        git(root, 'commit', '-m', 'main1')
        main_tip = git(root, 'rev-parse', 'HEAD')

        # Synthetic GitHub pull_request merge commit M(P1=main_tip, P2=pr_head)
        git(root, 'checkout', '-b', 'pr-merge', main_tip)
        git(root, 'merge', '--no-ff', '-m', 'synthetic merge', pr_head)
        merge_head = git(root, 'rev-parse', 'HEAD')
        return {'c0': c0, 'pr_head': pr_head, 'main_tip': main_tip, 'merge_head': merge_head}

    def test_full_matrix_rejects_pre_toml_base_before_producer_setup(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            root = Path(td).resolve()
            base = self._init_repo(root)['c0']
            output = root / 'result'
            args = benchmark.build_parser().parse_args([
                'run', '--full-matrix', '--base-ref', base, '--repo-root', str(root),
                '--producer', str(root), '--output', str(output), '--clang', sys.executable,
            ])
            # The producer has no receipt. The baseline diagnosis must come first.
            self.assertEqual(benchmark.cmd_run(args), 1)
            report = json.loads((output / 'report.json').read_text(encoding='utf-8'))
            self.assertIn('mlf.toml and frozen-split-projection-v3', report['error'])
            self.assertIn('baseline ' + base, report['error'])
            self.assertNotIn('head_producer', report)

    def test_pull_request_synthetic_merge_selects_first_parent(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            root = Path(td).resolve()
            shas = self._init_repo(root)
            ev_path = root / 'event.json'
            ev_path.write_text(json.dumps({
                'pull_request': {
                    'base': {'sha': shas['main_tip']},
                    'head': {'sha': shas['pr_head']},
                }
            }), encoding='utf-8')
            git(root, 'checkout', shas['merge_head'])
            info = benchmark.resolve_base_sha(root, event_name='pull_request', event_path=ev_path)
            self.assertEqual(info['base_sha'], shas['main_tip'])
            self.assertEqual(info['source'], 'pull_request:merge_first_parent')

    def test_pull_request_direct_branch_checkout_selects_merge_base(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            root = Path(td).resolve()
            shas = self._init_repo(root)
            ev_path = root / 'event.json'
            ev_path.write_text(json.dumps({
                'pull_request': {
                    'base': {'sha': shas['main_tip']},
                    'head': {'sha': shas['pr_head']},
                }
            }), encoding='utf-8')
            git(root, 'checkout', shas['pr_head'])
            info = benchmark.resolve_base_sha(root, event_name='pull_request', event_path=ev_path)
            self.assertEqual(info['base_sha'], shas['c0'])
            self.assertEqual(info['source'], 'pull_request:merge_base')

    def test_merge_group_and_push_and_explicit_base_ref(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            root = Path(td).resolve()
            shas = self._init_repo(root)
            git(root, 'checkout', shas['merge_head'])

            mg_ev = root / 'mg.json'
            mg_ev.write_text(json.dumps({
                'merge_group': {'base_sha': shas['main_tip'], 'head_sha': shas['merge_head']}
            }), encoding='utf-8')
            mg = benchmark.resolve_base_sha(root, event_name='merge_group', event_path=mg_ev)
            self.assertEqual(mg['base_sha'], shas['main_tip'])
            self.assertEqual(mg['source'], 'merge_group:base_sha')

            push_ev = root / 'push.json'
            push_ev.write_text(json.dumps({'before': shas['c0'], 'after': shas['main_tip']}), encoding='utf-8')
            git(root, 'checkout', shas['main_tip'])
            ps = benchmark.resolve_base_sha(root, event_name='push', event_path=push_ev)
            self.assertEqual(ps['base_sha'], shas['c0'])
            self.assertEqual(ps['source'], 'push:before')

            zero_ev = root / 'push-zero.json'
            zero_ev.write_text(json.dumps({'before': '0' * 40, 'after': shas['main_tip']}), encoding='utf-8')
            ps0 = benchmark.resolve_base_sha(root, event_name='push', event_path=zero_ev)
            self.assertEqual(ps0['base_sha'], shas['c0'])
            self.assertEqual(ps0['source'], 'push:first_parent')

            explicit = benchmark.resolve_base_sha(root, explicit_base_ref=shas['c0'])
            self.assertEqual(explicit['base_sha'], shas['c0'])
            self.assertTrue(explicit['source'].startswith('explicit:'))

    def test_invalid_event_payload_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            root = Path(td).resolve()
            self._init_repo(root)
            bad_ev = root / 'bad.json'
            bad_ev.write_text(json.dumps({'merge_group': {'base_sha': 'not-a-sha'}}), encoding='utf-8')
            with self.assertRaises(benchmark.ContractError):
                benchmark.resolve_base_sha(root, event_name='merge_group', event_path=bad_ev)


class WatchdogAndConfigTest(unittest.TestCase):
    def test_watchdog_kills_timed_out_process_group(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            d = Path(td).resolve()
            with self.assertRaises(benchmark.WatchdogError):
                benchmark.run_bounded_command(
                    'hang',
                    [sys.executable, '-c', 'import time; time.sleep(30)'],
                    cwd=d,
                    stdout_path=d / 'out',
                    stderr_path=d / 'err',
                    env=benchmark.benchmark_env(),
                    wall_seconds=1,
                    process_tree_rss_limit_bytes=2 * 1024**3,
                    address_space_limit_bytes=4 * 1024**3,
                    disk_free_floor_bytes=1024,
                )

    @staticmethod
    def _pid_is_alive_non_zombie(pid: int) -> bool:
        if sys.platform == 'linux':
            try:
                stat_text = Path(f'/proc/{pid}/stat').read_bytes().decode('latin-1')
            except (OSError, ValueError, UnicodeError):
                return False
            parsed = benchmark._parse_linux_proc_stat(stat_text)
            return parsed is not None and parsed[0] != 'Z'
        ps_bin = '/bin/ps' if Path('/bin/ps').is_file() else (shutil.which('ps') or 'ps')
        res = subprocess.run([ps_bin, '-o', 'stat=', '-p', str(pid)], capture_output=True, text=True)
        if res.returncode != 0 or not res.stdout.strip():
            return False
        state = res.stdout.strip()
        return 'Z' not in state and not (state.startswith('?') and 'E' in state)

    def test_watchdog_cleans_up_lingering_descendant_after_normal_exit_zero(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            d = Path(td).resolve()
            # Leader spawns a same-group background sleep process, prints its PID, and exits 0.
            script = (
                'import subprocess, sys\n'
                'child = subprocess.Popen([sys.executable, "-c", "import time; time.sleep(60)"])\n'
                'print(child.pid, flush=True)\n'
            )
            rec = benchmark.run_bounded_command(
                'leader-leaks-child',
                [sys.executable, '-c', script],
                cwd=d,
                stdout_path=d / 'out',
                stderr_path=d / 'err',
                env=benchmark.benchmark_env(),
                wall_seconds=10,
                process_tree_rss_limit_bytes=2 * 1024**3,
                address_space_limit_bytes=4 * 1024**3,
                disk_free_floor_bytes=1024,
            )
            self.assertEqual(rec['exit_code'], 0)
            child_pid = int((d / 'out').read_text(encoding='utf-8').strip())
            self.assertGreaterEqual(rec['cleaned_descendants'], 1)
            self.assertFalse(self._pid_is_alive_non_zombie(child_pid))

    def test_parse_linux_proc_stat_excludes_zombies(self) -> None:
        live_stat = '1234 (python3 (worker) ) S 1 1200 1200 0 -1 4194304 10 0 0 0 1 0 0 0 20 0 1 0 100 1000 512 18446744073709551615'
        zombie_stat = '1235 (sleep child) Z 1 1200 1200 0 -1 4194304 10 0 0 0 1 0 0 0 20 0 1 0 100 0 0 18446744073709551615'
        self.assertEqual(benchmark._parse_linux_proc_stat(live_stat), ('S', 1200, 1200, 512))
        self.assertEqual(benchmark._parse_linux_proc_stat(zombie_stat), ('Z', 1200, 1200, 0))
        self.assertIsNone(benchmark._parse_linux_proc_stat('malformed'))

    def test_linux_proc_helpers_handle_latin1_comm_and_zombies(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            proc_root = Path(td).resolve() / 'proc'
            proc_root.mkdir()
            (proc_root / 'not-a-pid').mkdir()
            entries = {
                '1001': b'1001 (caf\xe9) odd) S 1 999 999 0 -1 0 0 0 0 0 0 0 0 0 20 0 1 0 100 1000 50 0\n',
                '1002': b'1002 (worker-\xff) S 1 500 500 0 -1 0 0 0 0 0 0 0 0 0 20 0 1 0 100 1000 128 0\n',
                '1003': b'1003 (dead-child) Z 1 500 500 0 -1 0 0 0 0 0 0 0 0 0 20 0 1 0 100 0 64 0\n',
            }
            for pid_str, raw in entries.items():
                pdir = proc_root / pid_str
                pdir.mkdir()
                (pdir / 'stat').write_bytes(raw)
            self.assertEqual(benchmark.live_group_pids(500, proc_root=proc_root), [1002])
            self.assertEqual(
                benchmark.proc_group_rss_bytes(500, proc_root=proc_root),
                128 * os.sysconf('SC_PAGE_SIZE'),
            )

    def test_parse_ps_group_pids_darwin_and_zombies(self) -> None:
        sample_ps = '\n'.join([
            '  501   500 S',
            '  502   500 R+',
            '  503   500 Z',
            '  504   500 Z+',
            '  505   500 ?E',
            '  506   999 S',   # different pgid, same session via getsid_fn
            '  507   888 S',   # unrelated pgid and session
            '  bad  line',
        ])
        sids = {506: 500, 507: 888}
        got = benchmark._parse_ps_group_pids(sample_ps, 500, getsid_fn=lambda pid: sids[pid])
        self.assertEqual(got, [501, 502, 506])

    def test_darwin_ps_reports_live_session_rss_in_kib(self) -> None:
        snapshot = '501 500 R 11\n502 500 Z 77\n503 601 S 4\n504 600 S 99'
        session = {503: 500, 504: 600}
        self.assertEqual(benchmark._ps_group_rss_bytes(
            snapshot, 500, getsid_fn=session.get), 15 * 1024)
        with self.assertRaises(benchmark.WatchdogError):
            benchmark._ps_group_rss_bytes('501 500 S -', 500)

    def test_measures_live_process_group_rss(self) -> None:
        if sys.platform in ('darwin', 'linux'):
            self.assertGreater(benchmark.proc_group_rss_bytes(os.getpgrp()), 0)
        else:
            self.assertEqual(benchmark.proc_group_rss_bytes(os.getpgrp()), 0)

    def test_extract_git_commit_in_isolated_temp_repo(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            d = Path(td).resolve()
            repo = d / 'repo'
            repo.mkdir()
            git(repo, 'init', '-b', 'main')
            (repo / 'hello.txt').write_text('pinned-v1\n', encoding='utf-8')
            git(repo, 'add', 'hello.txt')
            git(repo, 'commit', '-m', 'pinned')
            pinned = git(repo, 'rev-parse', 'HEAD')
            (repo / 'hello.txt').write_text('head-v2\n', encoding='utf-8')
            git(repo, 'add', 'hello.txt')
            git(repo, 'commit', '-m', 'advance')
            extracted = benchmark.extract_git_commit(repo, pinned, d / 'out')
            self.assertEqual((extracted / 'hello.txt').read_text(encoding='utf-8'), 'pinned-v1\n')

    def test_checked_in_config_json_is_valid_and_shallow_safe(self) -> None:
        cfg = benchmark.load_json_unique(HERE / 'config.json')
        self.assertEqual(cfg['schema'], benchmark.CONFIG_SCHEMA)
        commit = cfg['frozen_source']['commit']
        benchmark.validate_commit_sha(commit, 'config.frozen_source.commit')
        self.assertEqual(cfg['frozen_source']['module_count'], 108)
        self.assertEqual(cfg['frozen_source']['crate_count'], 10)
        self.assertEqual(cfg['gate']['max_rts_allocated_regression_pct'], 2.0)
        self.assertEqual(cfg['gate']['max_peak_rss_regression_pct'], 8.0)
        self.assertEqual(cfg['gate']['max_wall_regression_pct'], 20.0)
        self.assertFalse(cfg['gate']['ratio_hard_gate'])
        # Shallow checkouts (e.g. native-qualification.yml fetch-depth: 2) do not
        # contain older pinned commits; only require local object presence on full clones.
        shallow = subprocess.run(
            ['git', '-C', str(ROOT), 'rev-parse', '--is-shallow-repository'],
            capture_output=True, text=True,
        )
        if shallow.returncode == 0 and shallow.stdout.strip() == 'false':
            subprocess.run(['git', '-C', str(ROOT), 'cat-file', '-e', f'{commit}^{{commit}}'], check=True)


class DynamicRelinkTest(unittest.TestCase):
    @staticmethod
    def _snapshot_tree(root: Path) -> dict[str, tuple[str, int]]:
        return {
            str(p.relative_to(root).as_posix()): (benchmark.sha256_file(p), p.stat().st_mtime_ns)
            for p in sorted(root.rglob('*'))
            if p.is_file()
        }

    def test_relink_emlf_rts_replays_link_emlf_command_hermetic(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            d = Path(td).resolve()
            src = d / 'src'
            prod = d / 'producer'
            objs = prod / 'objects'
            (src / 'host/ghc/app/emlf').mkdir(parents=True)
            (objs / 'MLF/Entry').mkdir(parents=True)
            (objs / 'MLF/Host').mkdir(parents=True)
            (objs / 'Audit').mkdir(parents=True)

            wrapper = src / 'host/ghc/app/emlf/Main.hs'
            wrapper.write_text('module Main where\nmain = pure ()\n', encoding='utf-8')

            obj_files = {
                'objects/Main.o': objs / 'Main.o',
                'objects/Main.hi': objs / 'Main.hi',
                'objects/MLF/Entry/Emlf.o': objs / 'MLF/Entry/Emlf.o',
                'objects/MLF/Host/Extra.o': objs / 'MLF/Host/Extra.o',
                'objects/Audit/SharedBanner.o': objs / 'Audit/SharedBanner.o',
            }
            object_inputs = {}
            for key, path in obj_files.items():
                path.write_bytes(key.encode('utf-8'))
                object_inputs[key] = benchmark.sha256_file(path)
            host_o = prod / 'host.o'
            extra_c_o = prod / 'extra_c.o'
            host_o.write_bytes(b'host')
            extra_c_o.write_bytes(b'extra')
            prod_before = self._snapshot_tree(prod)

            recorded = d / 'ghc_calls.jsonl'
            fake_emlf_body = (
                f'#!{sys.executable}\n'
                'import os\n'
                'from pathlib import Path\n'
                'for tok in os.environ.get("GHCRTS", "").split():\n'
                '    if tok.startswith("-t"):\n'
                '        Path(tok[2:]).write_text(\'[("bytes allocated", "12345")]\\n\', encoding="utf-8")\n'
                'print("MLF/shared-haskell-v1 GHC")\n'
            )
            fake_ghc = d / 'fake-ghc'
            fake_ghc.write_text(
                f'#!{sys.executable}\n'
                'import json, stat, sys\n'
                'from pathlib import Path\n'
                f'with open({str(recorded)!r}, "a", encoding="utf-8") as f:\n'
                '    f.write(json.dumps(sys.argv[1:]) + "\\n")\n'
                'args = sys.argv[1:]\n'
                'out = Path(args[args.index("-o") + 1])\n'
                f'out.write_text({fake_emlf_body!r}, encoding="utf-8")\n'
                'out.chmod(out.stat().st_mode | stat.S_IXUSR)\n',
                encoding='utf-8',
            )
            fake_ghc.chmod(fake_ghc.stat().st_mode | stat.S_IXUSR)

            link_emlf_argv = [
                str(fake_ghc), '--make', '-j1',
                '-XHaskell2010', '-threaded', '-ignore-package', 'ghc-heap',
                '-fpedantic-bottoms', '-package-env', '-', '-clear-package-db',
                '-global-package-db', '-no-user-package-db', '-hide-all-packages',
                '-O2', '-package', 'base', '-package', 'custompkg',
                '-i', f'-i{src}',
                f'-odir{objs}', '-hidir', str(objs), '-stubdir', str(objs),
                '-rtsopts=ignoreAll', '-with-rtsopts=-F2 -A64m',
                str(wrapper), str(host_o), str(extra_c_o),
                '-o', str(prod / 'bin/emlf'),
            ]
            receipt = {
                'ghc': {'path': str(fake_ghc)},
                'optimization': '2',
                'object_inputs': object_inputs,
                'commands': [
                    {'argv': link_emlf_argv, 'cwd': str(src)},
                ],
            }
            setup = d / 'setup'
            setup.mkdir()
            emlf_rts = benchmark.build_rts_enabled_emlf(
                source_root=src,
                producer=prod,
                receipt=receipt,
                setup_dir=setup,
            )
            self.assertTrue(emlf_rts.is_file())
            self.assertEqual(self._snapshot_tree(prod), prod_before)

            calls = [json.loads(line) for line in recorded.read_text(encoding='utf-8').splitlines()]
            self.assertEqual(len(calls), 1)
            link_argv = calls[0]
            rts_objects = setup / 'rts-objects'
            self.assertIn('--make', link_argv)
            self.assertIn('-threaded', link_argv)
            ig_idx = link_argv.index('-ignore-package')
            self.assertEqual(link_argv[ig_idx + 1], 'ghc-heap')
            self.assertIn('-fpedantic-bottoms', link_argv)
            self.assertIn('custompkg', link_argv)
            self.assertIn(f'-i{src}', link_argv)
            self.assertIn(f'-odir{rts_objects}', link_argv)
            self.assertEqual(link_argv[link_argv.index('-hidir') + 1], str(rts_objects))
            self.assertEqual(link_argv[link_argv.index('-stubdir') + 1], str(rts_objects))
            self.assertIn('-rtsopts=all', link_argv)
            self.assertNotIn('-rtsopts=ignoreAll', link_argv)
            self.assertIn('-with-rtsopts=-F2 -A64m', link_argv)
            self.assertEqual(link_argv[link_argv.index('-o') + 1], str(emlf_rts))
            self.assertIn(str(extra_c_o), link_argv)
            self.assertTrue((rts_objects / 'Audit/SharedBanner.o').is_file())
            self.assertFalse((rts_objects / 'Main.o').exists())
            self.assertFalse((rts_objects / 'Main.hi').exists())

            # Appends -rtsopts=all when original link-emlf omitted -rtsopts, and fails cleanly when missing --make.
            no_rts = benchmark._rewrite_link_emlf_argv(
                [str(fake_ghc), '--make', '-odir', str(objs), '-hidir', str(objs), str(wrapper), '-o', str(prod / 'bin/emlf')],
                rts_objects,
                emlf_rts,
            )
            self.assertIn('-rtsopts=all', no_rts)
            with self.assertRaises(RuntimeError):
                benchmark._find_link_emlf_command({'commands': [{'argv': [str(fake_ghc), '-o', str(prod / 'bin/emlf')]}]})

    def test_relink_emlf_rts_real_ghc_ignore_package_threaded_shared_host_dep_and_a64m(self) -> None:
        ghc_path = shutil.which('ghc')
        if not ghc_path:
            # CI metadata job runs without GHC installed; hermetic test above always covers replay logic.
            return
        with tempfile.TemporaryDirectory() as td:
            d = Path(td).resolve()
            src = d / 'src'
            prod = d / 'producer'
            objs = prod / 'objects'
            (src / 'host/ghc/app/emlf').mkdir(parents=True)
            (src / 'host/ghc/MLF/Host').mkdir(parents=True)
            (src / 'bootstrap/MLF/Entry').mkdir(parents=True)
            (src / 'bootstrap/Audit').mkdir(parents=True)
            (prod / 'bin').mkdir(parents=True)
            objs.mkdir(parents=True)

            # Real Haskell fixture exercising:
            # 1) -ignore-package ghc-heap preserved verbatim (never stripped by prefix matching)
            # 2) -threaded preserved -> rtsSupportsBoundThreads == True
            # 3) Shared module Audit.SharedBanner imported ONLY by extra host module MLF.Host.Extra
            # 4) -with-rtsopts=-F2 -A64m preserved while flipping -rtsopts=ignoreAll -> -rtsopts=all
            (src / 'bootstrap/Audit/SharedBanner.hs').write_text(
                'module Audit.SharedBanner (sharedTag) where\n'
                'sharedTag :: String\n'
                'sharedTag = "AUDIT-SHARED-BANNER"\n',
                encoding='utf-8',
            )
            (src / 'host/ghc/MLF/Host/Extra.hs').write_text(
                'module MLF.Host.Extra (identityBanner, auditLine) where\n'
                'import Audit.SharedBanner (sharedTag)\n'
                'import Control.Concurrent (rtsSupportsBoundThreads)\n'
                'identityBanner :: String\n'
                'identityBanner = "MLF/shared-haskell-v1 GHC"\n'
                'auditLine :: String\n'
                'auditLine = "threaded=" ++ show rtsSupportsBoundThreads ++ " banner=" ++ sharedTag\n',
                encoding='utf-8',
            )
            (src / 'host/ghc/MLF/Host/IO.hs').write_text(
                'module MLF.Host.IO (runEntry) where\n'
                'import MLF.Host.Extra (identityBanner, auditLine)\n'
                'import System.Environment (getArgs)\n'
                'runEntry :: IO () -> IO ()\n'
                'runEntry _ = do\n'
                '  args <- getArgs\n'
                '  if args == ["--check-banner"]\n'
                '    then putStrLn auditLine\n'
                '    else putStrLn identityBanner\n',
                encoding='utf-8',
            )
            (src / 'bootstrap/MLF/Entry/Emlf.hs').write_text(
                'module MLF.Entry.Emlf (main) where\n'
                'main :: IO ()\n'
                'main = pure ()\n',
                encoding='utf-8',
            )
            wrapper = src / 'host/ghc/app/emlf/Main.hs'
            wrapper.write_text(
                'module Main where\n'
                'import MLF.Host.IO (runEntry)\n'
                'import qualified MLF.Entry.Emlf as Entry\n'
                'main :: IO ()\n'
                'main = runEntry Entry.main\n',
                encoding='utf-8',
            )
            flags = [
                '-XHaskell2010', '-threaded', '-ignore-package', 'ghc-heap',
                '-fpedantic-bottoms', '-fno-state-hack',
                '-package-env', '-', '-clear-package-db',
                '-global-package-db', '-no-user-package-db', '-hide-all-packages',
                '-O2', '-package', 'base',
                '-i', f'-i{src / "bootstrap"}', f'-i{src / "host/ghc"}',
                '-odir', str(objs), '-hidir', str(objs),
            ]
            subprocess.run(
                [ghc_path, '--make', '-j1', '-no-link', *flags,
                 str(src / 'bootstrap/MLF/Entry/Emlf.hs'),
                 str(src / 'bootstrap/Audit/SharedBanner.hs'),
                 str(src / 'host/ghc/MLF/Host/IO.hs'),
                 str(src / 'host/ghc/MLF/Host/Extra.hs')],
                cwd=str(src), env=benchmark.benchmark_env(), check=True,
                stdout=subprocess.DEVNULL, stderr=subprocess.PIPE,
            )
            link_emlf_argv = [
                ghc_path, '--make', '-j1', *flags,
                '-rtsopts=ignoreAll', '-with-rtsopts=-F2 -A64m',
                str(wrapper), '-o', str(prod / 'bin/emlf'),
            ]
            subprocess.run(
                link_emlf_argv,
                cwd=str(src), env=benchmark.benchmark_env(), check=True,
                stdout=subprocess.DEVNULL, stderr=subprocess.PIPE,
            )
            object_inputs = {
                str(p.relative_to(prod).as_posix()): benchmark.sha256_file(p)
                for p in sorted(objs.rglob('*')) if p.is_file()
            }
            prod_before = self._snapshot_tree(prod)
            receipt = {
                'ghc': {'path': ghc_path},
                'optimization': '2',
                'object_inputs': object_inputs,
                'commands': [{'argv': link_emlf_argv, 'cwd': str(src)}],
            }
            setup = d / 'setup'
            setup.mkdir()
            emlf_rts = benchmark.build_rts_enabled_emlf(
                source_root=src,
                producer=prod,
                receipt=receipt,
                setup_dir=setup,
            )
            self.assertEqual(self._snapshot_tree(prod), prod_before)

            stats_file = d / 'real.stats'
            res = subprocess.run(
                [str(emlf_rts), '--implementation-identity'],
                cwd=str(d),
                env=benchmark._ghcrts_stats_env(stats_file, d),
                capture_output=True, text=True, check=True,
            )
            self.assertEqual(res.stdout.strip(), 'MLF/shared-haskell-v1 GHC')
            header = stats_file.read_text(encoding='utf-8').splitlines()[0]
            self.assertIn("'-F2'", header)
            self.assertIn("'-A64m'", header)
            self.assertNotIn("'-A32m'", header)

            banner_res = subprocess.run(
                [str(emlf_rts), '--check-banner'],
                cwd=str(d),
                env=benchmark.benchmark_env(),
                capture_output=True, text=True, check=True,
            )
            self.assertEqual(banner_res.stdout.strip(), 'threaded=True banner=AUDIT-SHARED-BANNER')

    def test_relink_emlf_rts_real_ghc_excludes_unrelated_tool_only_object_with_c_symbol(self) -> None:
        ghc_path = shutil.which('ghc')
        if not ghc_path:
            return
        with tempfile.TemporaryDirectory() as td:
            d = Path(td).resolve()
            src = d / 'src'
            prod = d / 'producer'
            objs = prod / 'objects'
            (src / 'host/ghc/app/emlf').mkdir(parents=True)
            (src / 'bootstrap/MLF/Entry').mkdir(parents=True)
            (src / 'bootstrap/Audit').mkdir(parents=True)
            (prod / 'bin').mkdir(parents=True)
            objs.mkdir(parents=True)

            # Unrelated tool module referencing a C symbol (audit_tool_answer) NOT linked into emlf.
            (src / 'bootstrap/Audit/ToolOnly.hs').write_text(
                '{-# LANGUAGE ForeignFunctionInterface #-}\n'
                'module Audit.ToolOnly (toolAnswer) where\n'
                'foreign import ccall unsafe "audit_tool_answer" c_audit_tool_answer :: Int\n'
                'toolAnswer :: Int\n'
                'toolAnswer = c_audit_tool_answer\n',
                encoding='utf-8',
            )
            (src / 'bootstrap/MLF/Entry/Emlf.hs').write_text(
                'module MLF.Entry.Emlf (main) where\n'
                'main :: IO ()\n'
                'main = putStrLn "MLF/shared-haskell-v1 GHC"\n',
                encoding='utf-8',
            )
            wrapper = src / 'host/ghc/app/emlf/Main.hs'
            wrapper.write_text(
                'module Main where\n'
                'import qualified MLF.Entry.Emlf as Entry\n'
                'main :: IO ()\n'
                'main = Entry.main\n',
                encoding='utf-8',
            )
            flags = [
                '-XHaskell2010', '-package-env', '-', '-clear-package-db',
                '-global-package-db', '-no-user-package-db', '-hide-all-packages',
                '-O2', '-package', 'base',
                '-i', f'-i{src / "bootstrap"}',
                '-odir', str(objs), '-hidir', str(objs),
            ]
            subprocess.run(
                [ghc_path, '--make', '-j1', '-no-link', *flags,
                 str(src / 'bootstrap/MLF/Entry/Emlf.hs'),
                 str(src / 'bootstrap/Audit/ToolOnly.hs')],
                cwd=str(src), env=benchmark.benchmark_env(), check=True,
                stdout=subprocess.DEVNULL, stderr=subprocess.PIPE,
            )
            link_emlf_argv = [
                ghc_path, '--make', '-j1', *flags,
                '-rtsopts=ignoreAll', '-with-rtsopts=-F2 -A32m',
                str(wrapper), '-o', str(prod / 'bin/emlf'),
            ]
            subprocess.run(
                link_emlf_argv,
                cwd=str(src), env=benchmark.benchmark_env(), check=True,
                stdout=subprocess.DEVNULL, stderr=subprocess.PIPE,
            )
            object_inputs = {
                str(p.relative_to(prod).as_posix()): benchmark.sha256_file(p)
                for p in sorted(objs.rglob('*')) if p.is_file()
            }
            self.assertIn('objects/Audit/ToolOnly.o', object_inputs)
            prod_before = self._snapshot_tree(prod)
            receipt = {
                'ghc': {'path': ghc_path},
                'optimization': '2',
                'object_inputs': object_inputs,
                'commands': [{'argv': link_emlf_argv, 'cwd': str(src)}],
            }
            setup = d / 'setup'
            setup.mkdir()
            emlf_rts = benchmark.build_rts_enabled_emlf(
                source_root=src,
                producer=prod,
                receipt=receipt,
                setup_dir=setup,
            )
            # Producer content AND mtimes must remain 100% unchanged.
            self.assertEqual(self._snapshot_tree(prod), prod_before)
            stats_file = d / 'tool-only.stats'
            res = subprocess.run(
                [str(emlf_rts), '--implementation-identity'],
                cwd=str(d),
                env=benchmark._ghcrts_stats_env(stats_file, d),
                capture_output=True, text=True, check=True,
            )
            self.assertEqual(res.stdout.strip(), 'MLF/shared-haskell-v1 GHC')
            self.assertGreater(
                benchmark.parse_rts_machine_readable(stats_file.read_text(encoding='utf-8'))['bytes_allocated'],
                0,
            )

    def test_mirror_logical_symlinks_all_dir_flags_and_producer_integrity_guards(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            d = Path(td).resolve()
            prod = d / 'producer'
            objs = prod / 'objects'
            store = objs / 'store'
            store.mkdir(parents=True)
            real_o = store / 'Library.o'
            real_hi = store / 'Library.hi'
            real_o.write_bytes(b'lib-o')
            real_hi.write_bytes(b'lib-hi')
            alias_o = objs / 'Library.o'
            alias_hi = objs / 'Library.hi'
            alias_o.symlink_to(real_o)
            alias_hi.symlink_to(real_hi)
            for omitted in ('Main.o', 'Main.hi', 'Main.hie'):
                (objs / omitted).write_bytes(omitted.encode('utf-8'))
            object_inputs = {
                'objects/store/Library.o': benchmark.sha256_file(real_o),
                'objects/store/Library.hi': benchmark.sha256_file(real_hi),
                'objects/Library.o': benchmark.sha256_file(alias_o),
                'objects/Library.hi': benchmark.sha256_file(alias_hi),
                'objects/Main.o': benchmark.sha256_file(objs / 'Main.o'),
                'objects/Main.hi': benchmark.sha256_file(objs / 'Main.hi'),
                'objects/Main.hie': benchmark.sha256_file(objs / 'Main.hie'),
            }
            receipt_path = prod / 'receipt.json'
            receipt = {'object_inputs': object_inputs}
            receipt_path.write_text(json.dumps(receipt), encoding='utf-8')
            receipt_sha = benchmark.sha256_file(receipt_path)

            dest = d / 'rts-objects'
            benchmark._mirror_producer_objects(prod, receipt, dest)
            self.assertTrue((dest / 'store/Library.o').is_file())
            self.assertTrue((dest / 'Library.o').is_file())
            self.assertTrue((dest / 'Library.hi').is_file())
            self.assertEqual((dest / 'Library.o').read_bytes(), b'lib-o')
            self.assertFalse((dest / 'Main.o').exists())
            self.assertFalse((dest / 'Main.hi').exists())
            self.assertFalse((dest / 'Main.hie').exists())

            # Full GHC output dir flag rewriting (separate + attached) including -hiedir/-dumpdir/-hpcdir.
            rewritten = benchmark._rewrite_link_emlf_argv(
                [
                    'ghc', '--make', '-odir', str(objs), '-hidir', str(objs),
                    '-hiedir', str(objs), f'-dumpdir{objs}', '-hpcdir', str(objs),
                    '-rtsopts=ignoreAll', 'Main.hs', '-o', str(prod / 'bin/emlf'),
                ],
                dest,
                d / 'bin/emlf-rts',
            )
            self.assertEqual(rewritten[rewritten.index('-hiedir') + 1], str(dest))
            self.assertIn(f'-dumpdir{dest}', rewritten)
            self.assertEqual(rewritten[rewritten.index('-hpcdir') + 1], str(dest))

            # GHCRTS helper enforces whitespace-free filename directly in cwd.
            space_dir = d / 'dir with spaces'
            space_dir.mkdir()
            env = benchmark._ghcrts_stats_env(space_dir / 'emlf.rts.stats', space_dir)
            self.assertEqual(env['GHCRTS'], '-temlf.rts.stats --machine-readable')
            with self.assertRaises(benchmark.ContractError):
                benchmark._ghcrts_stats_env(space_dir / 'bad name.stats', space_dir)
            with self.assertRaises(benchmark.ContractError):
                benchmark._ghcrts_stats_env(d / 'emlf.rts.stats', space_dir)

            # End-of-run producer integrity catches both object mutation and unexpected extra files.
            benchmark._verify_producer_unmodified('HEAD', prod, receipt_sha, receipt)
            (objs / 'Sneaky.hie').write_bytes(b'extra')
            with self.assertRaises(benchmark.ContractError):
                benchmark._verify_producer_unmodified('HEAD', prod, receipt_sha, receipt)
            (objs / 'Sneaky.hie').unlink()
            real_o.write_bytes(b'mutated')
            with self.assertRaises(benchmark.ContractError):
                benchmark._verify_producer_unmodified('HEAD', prod, receipt_sha, receipt)

    def test_relink_emlf_rts_real_ghc_hiedir_two_targets_idempotent_and_unmutated(self) -> None:
        ghc_path = shutil.which('ghc')
        if not ghc_path:
            return
        with tempfile.TemporaryDirectory() as td:
            d = Path(td).resolve()
            src = d / 'src'
            prod = d / 'producer'
            objs = prod / 'objects'
            (src / 'host/ghc/app/emlf').mkdir(parents=True)
            (src / 'host/ghc/app/builtin-prelude').mkdir(parents=True)
            (src / 'bootstrap/MLF/Entry').mkdir(parents=True)
            (prod / 'bin').mkdir(parents=True)
            objs.mkdir(parents=True)

            (src / 'bootstrap/MLF/Entry/Emlf.hs').write_text(
                'module MLF.Entry.Emlf (main) where\n'
                'main :: IO ()\n'
                'main = putStrLn "MLF/shared-haskell-v1 GHC"\n',
                encoding='utf-8',
            )
            (src / 'bootstrap/MLF/Entry/BuiltinPrelude.hs').write_text(
                'module MLF.Entry.BuiltinPrelude (main) where\n'
                'main :: IO ()\n'
                'main = putStrLn "builtin-prelude"\n',
                encoding='utf-8',
            )
            emlf_wrapper = src / 'host/ghc/app/emlf/Main.hs'
            emlf_wrapper.write_text(
                'module Main where\n'
                'import qualified MLF.Entry.Emlf as Entry\n'
                'main :: IO ()\n'
                'main = Entry.main\n',
                encoding='utf-8',
            )
            prelude_wrapper = src / 'host/ghc/app/builtin-prelude/Main.hs'
            prelude_wrapper.write_text(
                'module Main where\n'
                'import qualified MLF.Entry.BuiltinPrelude as Entry\n'
                'main :: IO ()\n'
                'main = Entry.main\n',
                encoding='utf-8',
            )
            flags = [
                '-XHaskell2010', '-fwrite-ide-info', '-hiedir', str(objs), '-dumpdir', str(objs),
                '-package-env', '-', '-clear-package-db', '-global-package-db',
                '-no-user-package-db', '-hide-all-packages', '-O2', '-package', 'base',
                '-i', f'-i{src / "bootstrap"}', '-odir', str(objs), '-hidir', str(objs),
            ]
            subprocess.run(
                [ghc_path, '--make', '-j1', '-no-link', *flags,
                 str(src / 'bootstrap/MLF/Entry/Emlf.hs'),
                 str(src / 'bootstrap/MLF/Entry/BuiltinPrelude.hs')],
                cwd=str(src), env=benchmark.benchmark_env(), check=True,
                stdout=subprocess.DEVNULL, stderr=subprocess.PIPE,
            )
            link_emlf_argv = [
                ghc_path, '--make', '-j1', *flags,
                '-rtsopts=ignoreAll', '-with-rtsopts=-F2 -A32m',
                str(emlf_wrapper), '-o', str(prod / 'bin/emlf'),
            ]
            subprocess.run(link_emlf_argv, cwd=str(src), env=benchmark.benchmark_env(), check=True, stdout=subprocess.DEVNULL, stderr=subprocess.PIPE)
            for suffix in ('.o', '.hi', '.hie'):
                (objs / f'Main{suffix}').unlink(missing_ok=True)
            link_prelude_argv = [
                ghc_path, '--make', '-j1', *flags,
                '-rtsopts=ignoreAll',
                str(prelude_wrapper), '-o', str(prod / 'bin/builtin-prelude'),
            ]
            subprocess.run(link_prelude_argv, cwd=str(src), env=benchmark.benchmark_env(), check=True, stdout=subprocess.DEVNULL, stderr=subprocess.PIPE)

            object_inputs = {
                str(p.relative_to(prod).as_posix()): benchmark.sha256_file(p)
                for p in sorted(objs.rglob('*')) if p.is_file()
            }
            self.assertIn('objects/Main.hie', object_inputs)
            receipt_path = prod / 'receipt.json'
            receipt = {
                'ghc': {'path': ghc_path},
                'optimization': '2',
                'object_inputs': object_inputs,
                'commands': [
                    {'argv': link_emlf_argv, 'cwd': str(src)},
                    {'argv': link_prelude_argv, 'cwd': str(src)},
                ],
            }
            receipt_path.write_text(json.dumps(receipt), encoding='utf-8')
            receipt_sha = benchmark.sha256_file(receipt_path)
            prod_before = self._snapshot_tree(prod)

            for run_idx in (1, 2):
                setup = d / f'setup-{run_idx}'
                setup.mkdir()
                emlf_rts = benchmark.build_rts_enabled_emlf(
                    source_root=src,
                    producer=prod,
                    receipt=receipt,
                    setup_dir=setup,
                )
                self.assertTrue(emlf_rts.is_file())
                self.assertTrue((setup / 'rts-objects/Main.hie').is_file())
                self.assertEqual(self._snapshot_tree(prod), prod_before)
                benchmark._verify_producer_unmodified('HEAD', prod, receipt_sha, receipt)

    def test_space_in_output_dir_real_ghc_package_db_relink_and_ghcrts(self) -> None:
        ghc_path = shutil.which('ghc')
        cc_path = shutil.which('cc') or shutil.which('clang') or shutil.which('gcc')
        if not ghc_path or not cc_path:
            return
        with tempfile.TemporaryDirectory() as td:
            d = Path(td).resolve()
            out_space = d / 'command line space'
            out_space.mkdir()

            # 1. prepare_frozen_host_package (ghc-pkg register with spaces in import-dirs/library-dirs)
            _, _, _, prepare_shapes, _ = benchmark.load_repo_modules()
            pkg_db = benchmark.prepare_frozen_host_package(
                frozen_root=ROOT,
                ghc=Path(ghc_path),
                cc=Path(cc_path),
                setup_dir=out_space / 'ghc host setup',
                prepare_shapes=prepare_shapes,
            )
            self.assertTrue(pkg_db.is_dir())
            probe_hs = out_space / 'PkgProbe.hs'
            probe_hs.write_text(
                'module Main where\n'
                'import MLF.Primitive ()\n'
                'import MLF.Host.IO ()\n'
                'main :: IO ()\n'
                'main = putStrLn "pkg-space-ok"\n',
                encoding='utf-8',
            )
            probe_bin = out_space / 'pkg-probe'
            subprocess.run(
                [ghc_path, '--make', '-j1', '-package-env', '-', '-clear-package-db',
                 '-global-package-db', '-package-db', str(pkg_db), '-no-user-package-db',
                 '-hide-all-packages', '-package', 'base', '-package', 'mlf-shape-primitives',
                 '-odir', str(out_space / 'probe obj'), '-hidir', str(out_space / 'probe obj'),
                 str(probe_hs), '-o', str(probe_bin)],
                cwd=str(out_space), env=benchmark.benchmark_env(), check=True,
                stdout=subprocess.DEVNULL, stderr=subprocess.PIPE,
            )
            pkg_res = subprocess.run([str(probe_bin)], capture_output=True, text=True, check=True)
            self.assertEqual(pkg_res.stdout.strip(), 'pkg-space-ok')

            # 2. build_rts_enabled_emlf probe + cold leg GHCRTS inside space-containing directories
            src = d / 'src'
            prod = d / 'producer'
            objs = prod / 'objects'
            (src / 'host/ghc/app/emlf').mkdir(parents=True)
            (prod / 'bin').mkdir(parents=True)
            objs.mkdir(parents=True)
            wrapper = src / 'host/ghc/app/emlf/Main.hs'
            wrapper.write_text(
                'module Main where\n'
                'main :: IO ()\n'
                'main = putStrLn "MLF/shared-haskell-v1 GHC"\n',
                encoding='utf-8',
            )
            link_emlf_argv = [
                ghc_path, '--make', '-j1', '-XHaskell2010', '-package-env', '-',
                '-clear-package-db', '-global-package-db', '-no-user-package-db',
                '-hide-all-packages', '-O2', '-package', 'base',
                '-odir', str(objs), '-hidir', str(objs),
                '-rtsopts=ignoreAll', '-with-rtsopts=-F2 -A32m',
                str(wrapper), '-o', str(prod / 'bin/emlf'),
            ]
            subprocess.run(link_emlf_argv, cwd=str(src), env=benchmark.benchmark_env(), check=True, stdout=subprocess.DEVNULL, stderr=subprocess.PIPE)
            object_inputs = {
                str(p.relative_to(prod).as_posix()): benchmark.sha256_file(p)
                for p in sorted(objs.rglob('*')) if p.is_file()
            }
            receipt = {
                'ghc': {'path': ghc_path},
                'optimization': '2',
                'object_inputs': object_inputs,
                'commands': [{'argv': link_emlf_argv, 'cwd': str(src)}],
            }
            setup_space = out_space / 'rts setup dir'
            setup_space.mkdir()
            emlf_rts = benchmark.build_rts_enabled_emlf(
                source_root=src,
                producer=prod,
                receipt=receipt,
                setup_dir=setup_space,
            )
            self.assertTrue((setup_space / 'probe.rts.stats').is_file())

            cold_space = out_space / 'cold leg dir'
            cold_space.mkdir()
            rts_stats = cold_space / 'emlf.rts.stats'
            rec = benchmark.run_bounded_command(
                'space-cold-emlf',
                [str(emlf_rts), '--implementation-identity'],
                cwd=cold_space,
                stdout_path=cold_space / 'out',
                stderr_path=cold_space / 'err',
                env=benchmark._ghcrts_stats_env(rts_stats, cold_space),
                wall_seconds=30,
                process_tree_rss_limit_bytes=2 * 1024**3,
                address_space_limit_bytes=4 * 1024**3,
                disk_free_floor_bytes=1024,
            )
            self.assertEqual(rec['exit_code'], 0)
            self.assertEqual((cold_space / 'out').read_text(encoding='utf-8').strip(), 'MLF/shared-haskell-v1 GHC')
            parsed = benchmark.parse_rts_machine_readable(rts_stats.read_text(encoding='utf-8'))
            self.assertGreater(parsed['bytes_allocated'], 0)


class NativeTrendIntegrationTest(unittest.TestCase):
    def sample(self):
        config = sample_config()
        config['native'] = {'endpoint': 'production-split-native-v1'}
        config['split_projection'] = benchmark.load_json_unique(HERE / 'config.json')['split_projection']
        report = sample_compare_report()
        report['mode'] = 'trend'
        report['native_requested'] = True
        report['native_producer'] = {
            'source_commit': report['head_sha'],
            'identity': 'MLF/shared-haskell-v1 native-MLF',
            'setup_wall_seconds': 42.0,
        }
        report['cold_build_head_native_mlf'] = {
            'split_projection': dict(config['split_projection']),
            'passed': True, 'commit_sha': report['head_sha'],
            'endpoint': 'production-split-native-v1', 'schedule': 'split',
            'crate_layout': 'multi', 'link_mode': 'native', 'jobs': 1,
            'crate_count': 10, 'fresh_groups': 6600, 'reused_groups': 0, 'cache_hits': 0,
            'wall_seconds': 600.0, 'cpu_seconds': 599.0, 'peak_rss_bytes': 3_500_000_000,
            'artifacts': {
                'emlf': {'bytes': 18_000_000, 'sha256': '6' * 64},
                'llvm': {'count': 10, 'bytes': 100_000_000, 'sha256': '7' * 64},
            },
            'gc': {
                'measurement': 'GC_PRINT_STATS', 'allocation_is_lower_bound': True,
                'observed_allocated_bytes_at_collections': 700_000_000_000,
                'collection_count': 1000, 'stream_count': 26,
                'complete_collection_seconds': 240.0, 'world_stopped_seconds': 215.0,
            },
            'cli_checks': {'version': 'emlf 0.3.0', 'implementation_identity': 'MLF/shared-haskell-v1 native-MLF'},
        }
        report['ratios'].update(head_native_mlf_over_ghc_wall=3.333333, head_native_mlf_over_ghc_cpu=3.422857)
        return config, report

    def test_native_is_opt_in_for_existing_pr_gate(self):
        parser = benchmark.build_parser()
        args = parser.parse_args(['run', '--producer', 'hosted', '--output', 'fresh'])
        self.assertFalse(args.include_native)
        args = parser.parse_args(['run', '--mode', 'trend', '--include-native', '--producer', 'hosted', '--output', 'fresh'])
        self.assertTrue(args.include_native)
        self.assertTrue(benchmark.evaluate_gate(sample_compare_report(), sample_config())['passed'])

    def test_native_timing_is_observational_and_summary_explains_measurements(self):
        config, report = self.sample()
        report['cold_build_head_native_mlf']['wall_seconds'] *= 10
        report['ratios']['head_native_mlf_over_ghc_wall'] *= 10
        evaluation = benchmark.evaluate_gate(report, config)
        self.assertTrue(evaluation['passed'], evaluation['failures'])
        summary = benchmark.render_markdown_summary(report, config, evaluation)
        for text in ('Cold Build C', 'production split', 'lower bound', 'excluded', 'wait4', 'different metrics'):
            self.assertIn(text, summary)

        self.assertIn('frozen-split-projection-v3', summary)

    def test_optional_native_requires_the_pinned_manifest(self):
        config, report = self.sample()
        run = report['cold_build_head_native_mlf']
        run['split_projection']['manifest_sha256'] = 'f' * 64
        self.assertFalse(benchmark.evaluate_gate(report, config)['passed'])
        del run['split_projection']
        del config['split_projection']
        self.assertFalse(benchmark.evaluate_gate(report, config)['passed'])

    def test_requested_native_leg_cannot_silently_disappear(self):
        config, report = self.sample()
        del report['cold_build_head_native_mlf']
        evaluation = benchmark.evaluate_gate(report, config)
        self.assertFalse(evaluation['passed'])
        self.assertIn('cold_build_native_contract_failed', [row['code'] for row in evaluation['failures']])

    def test_wrong_producer_warm_cache_and_incomplete_metrics_fail(self):
        config, good = self.sample()
        controls = [
            ('commit_sha', 'a' * 40), ('reused_groups', 1), ('cache_hits', 1),
            ('crate_count', 9), ('jobs', 2), ('schedule', 'fused'),
            ('link_mode', 'ir'), ('peak_rss_bytes', None), ('gc', {}),
        ]
        for field, value in controls:
            with self.subTest(field=field):
                report = copy.deepcopy(good)
                report['cold_build_head_native_mlf'][field] = value
                self.assertFalse(benchmark.evaluate_gate(report, config)['passed'])
        report = copy.deepcopy(good)
        report['native_producer']['source_commit'] = config['frozen_source']['commit']
        self.assertFalse(benchmark.evaluate_gate(report, config)['passed'])

    def test_native_ratio_must_be_present(self):
        config, report = self.sample()
        del report['ratios']['head_native_mlf_over_ghc_wall']
        self.assertFalse(benchmark.evaluate_gate(report, config)['passed'])


def load_tests(loader, tests, pattern):
    # Keep the established release-suite entry point and all existing test IDs.
    if pattern is None:  # Discovery visits the sibling modules itself.
        import test_backends
        import test_direct
        import test_matrix
        import test_native
        for module in (test_native, test_direct, test_matrix, test_backends):
            tests.addTests(loader.loadTestsFromModule(module))
    return tests


if __name__ == '__main__':
    unittest.main()
