"""Unit tests for pinned-MLF longitudinal runtime codegen benchmark (Chain A, #464)."""
from __future__ import annotations

from copy import deepcopy
import json
from pathlib import Path
import sys
import tomllib
import tempfile
import unittest
from unittest import mock

HERE = Path(__file__).resolve().parent
if str(HERE) not in sys.path:
    sys.path.insert(0, str(HERE))

import benchmark as bench
import dispatch
import pinned_codegen as pc
from test_backends import fixture


class PinnedCodegenTests(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.root = Path(self.tmp.name)

    def tearDown(self):
        self.tmp.cleanup()

    def _pinned_cfg(self) -> dict:
        return bench.load_json_unique(HERE / 'config.json')['pinned_codegen_source']

    def test_materialize_pinned_source_verifies_real_commit_and_rejects_tamper(self):
        cfg = self._pinned_cfg()
        dest = self.root / 'pin-ok'
        pin_root, inv = pc.materialize_pinned_source(bench, bench.ROOT, dest, cfg)
        overlay = pc.native_package_overlay(bench, pin_root, self.root / 'overlay').parent
        self.assertEqual(pc.compute_pinned_source_inventory(pin_root, bench), inv)
        self.assertFalse(list(overlay.rglob('mlf-package.json')))
        self.assertFalse(list(pin_root.rglob('mlf.toml')))
        manifests = list(overlay.rglob('mlf.toml'))
        self.assertEqual(len(manifests), 12)
        for path in manifests:
            old = pin_root / path.parent.relative_to(overlay) / 'mlf-package.json'
            self.assertEqual(tomllib.loads(path.read_text('utf-8')), bench.load_json_unique(old))
        for path in pin_root.rglob('*.hs'):
            self.assertEqual((overlay / path.relative_to(pin_root)).read_bytes(), path.read_bytes())
        self.assertEqual(inv['file_count'], cfg['file_count'])
        self.assertEqual(inv['library_count'], cfg['library_count'])
        self.assertEqual(inv['manifest_sha256'], cfg['manifest_sha256'])
        self.assertEqual(inv['runtime_tree_sha256'], cfg['runtime_tree_sha256'])
        self.assertEqual(inv['source_tree_sha256'], cfg['source_tree_sha256'])

        bad_cfg = {**cfg, 'source_tree_sha256': '0' * 64}
        with self.assertRaisesRegex(bench.ContractError, 'source_tree_sha256 mismatch'):
            pc.materialize_pinned_source(bench, bench.ROOT, self.root / 'pin-bad', bad_cfg)

    def test_prepare_pinned_native_compiler_validates_provenance_and_compat_error(self):
        native_mod = bench.load_module(HERE / 'native.py', 'mlf_test_native_pin')
        cfg = bench.load_json_unique(HERE / 'config.json')
        pin_cfg = cfg['pinned_codegen_source']

        fake_repo = self.root / 'repo'
        (fake_repo / 'runtime').mkdir(parents=True)
        (fake_repo / 'runtime/mlf_runtime.c').write_text('/* head runtime */\n')

        fake_pin = self.root / 'pin'
        fake_pin.mkdir()
        (fake_pin / 'mlf-package.json').write_text('{}')

        head_prod = self.root / 'head-prod'
        (head_prod / 'bin').mkdir(parents=True)
        (head_prod / 'bin/emlf').write_text('head-emlf')
        (head_prod / 'bin/mlfpkg').write_text('head-mlfpkg')
        clang = self.root / 'clang'
        clang.write_text('clang')
        runner = self.root / 'mlf-build-runner'
        runner.write_text('runner')

        # Failure raises actionable PinnedCodegenCompatibilityError.
        def fake_fail(_name, _argv, **kwargs):
            kwargs['stderr_path'].write_text('syntax error in old pinned source\n')
            return {
                'exit_code': 1, 'wall_seconds': 2.0, 'cpu_seconds': 2.0,
                'user_seconds': 1.5, 'system_seconds': 0.5,
                'max_rss_bytes': 1024, 'sampled_process_tree_peak_rss_bytes': 1024,
                'stderr': str(kwargs['stderr_path']),
            }

        with mock.patch.object(bench, 'run_bounded_command', side_effect=fake_fail):
            with self.assertRaisesRegex(pc.PinnedCodegenCompatibilityError, 'bump pinned_codegen_source'):
                pc.prepare_pinned_native_compiler(
                    bench, native_mod,
                    repo_root=fake_repo, pin_root=fake_pin, pin_cfg=pin_cfg,
                    head_producer=head_prod, runner_path=runner, clang=clang,
                    seed_backend=bench.arm64.DIRECT, setup_dir=self.root / 'setup-fail',
                    config=cfg, pin_cpu=0,
                )

        # Success verifies build-report provenance + pack_trace for mlf-ncg.
        def fake_ok(_name, _argv, **kwargs):
            setup_dir = Path(kwargs['stdout_path']).parent
            self.assertEqual(Path(_argv[_argv.index('--manifest') + 1]), setup_dir / 'overlay/mlf.toml')
            self.assertEqual(kwargs['cwd'], setup_dir / 'overlay')
            (setup_dir / 'bin').mkdir(parents=True, exist_ok=True)
            emlf_out = setup_dir / 'bin/emlf'
            emlf_out.write_text('native-pin-emlf')
            emlf_sha = bench.sha256_file(emlf_out)
            rep = {
                'complete': True,
                'implementation': 'MLF',
                'cache_directory': str(setup_dir / 'cache'),
                'toolchain': {
                    'implementation-identity': pc.GHC_IDENTITY,
                    'compiler': {'sha256': bench.sha256_file(head_prod / 'bin/emlf')},
                    'manager': {'sha256': bench.sha256_file(head_prod / 'bin/mlfpkg')},
                    'clang': {'sha256': bench.sha256_file(clang)},
                    'backend': bench.arm64.DIRECT,
                },
                'scheduler': [{'helper': {'sha256': bench.sha256_file(runner)}}],
                'scheduler_results': [{'complete': True, 'exit_code': 0}],
                'pending-publications': [{'name': 'emlf', 'files': {'program': emlf_sha}}],
            }
            (setup_dir / 'build-report.json').write_text(json.dumps(rep))
            return {
                'exit_code': 0, 'wall_seconds': 35.5, 'cpu_seconds': 35.0,
                'user_seconds': 34.0, 'system_seconds': 1.0,
                'max_rss_bytes': 2048, 'sampled_process_tree_peak_rss_bytes': 2048,
                'stderr': str(kwargs['stderr_path']),
            }

        with (mock.patch.object(bench, 'run_bounded_command', side_effect=fake_ok),
              mock.patch.object(bench, 'direct_ncg_target', return_value='linux-x86_64'),
              mock.patch.object(bench.arm64, 'pack_trace', return_value={'units': ['ok']}) as pack_mock,
              mock.patch.object(bench, 'check_cli_contract', return_value={'version': 'emlf 0.3.0'})):
            res = pc.prepare_pinned_native_compiler(
                bench, native_mod,
                repo_root=fake_repo, pin_root=fake_pin, pin_cfg=pin_cfg,
                head_producer=head_prod, runner_path=runner, clang=clang,
                seed_backend=bench.arm64.DIRECT, setup_dir=self.root / 'setup-ncg-ok',
                config=cfg, pin_cpu=0,
            )
        self.assertEqual(res['seed_backend'], bench.arm64.DIRECT)
        self.assertEqual(res['setup_wall_seconds'], 35.5)
        self.assertEqual(pack_mock.call_args.kwargs['libraries'], pin_cfg['library_count'])
        self.assertEqual(pack_mock.call_args.kwargs['programs'], 1)
        self.assertEqual(pack_mock.call_args.kwargs['target'], 'linux-x86_64')

    def test_dispatch_pinned_codegen_validation_and_budget(self):
        audit = bench.arm64
        ncg = fixture(self.root / 'pinned-dispatch', audit.DIRECT, audit.DIRECT,
                      os_name='linux', machine='x86_64')
        cohort = ncg['matrix']['rounds'][0]
        cohort['ghc']['stages'][0]['name'] = 'ghc-o2-cold'
        ncg['cold_build_a_ghc'] = cohort['ghc']
        for lane, stage_name in (('hosted_split', 'hosted-cold-build'),
                                 ('native_split', 'native-cold-build')):
            cohort['head'][lane]['stages'][0]['name'] = stage_name
        ncg['cold_build_head_hosted_mlf'] = cohort['head']['hosted_fused']
        ncg['cold_build_head_native_mlf'] = cohort['head']['native_split']

        pin_cfg = self._pinned_cfg()
        base_fused = cohort['head']['native_fused']

        def make_pin_lane(seed_key: str, wall: float, endpoint: str) -> dict:
            lane_dir = self.root / f'cold-pin-{seed_key}'
            lane_dir.mkdir(exist_ok=True)
            (lane_dir / 'dummy').write_text('x')
            r = deepcopy(base_fused)
            r['commit_sha'] = pin_cfg['commit']
            r['endpoint'] = endpoint
            r['cold_dir'] = str(lane_dir)
            r['wall_seconds'] = wall
            r['stages'] = [
                {'name': f'pinned-{seed_key}:source-to-object', 'wall_seconds': wall - 1.0, 'cpu_seconds': wall - 1.0},
                {'name': f'pinned-{seed_key}:native-link', 'wall_seconds': 1.0, 'cpu_seconds': 1.0},
            ]
            return r

        ncg['pinned_codegen'] = {
            'schema': pc.SCHEMA,
            'pin_commit': pin_cfg['commit'],
            'pin_source_tree_sha256': pin_cfg['source_tree_sha256'],
            'pin_runtime_tree_sha256': pin_cfg['runtime_tree_sha256'],
            'compiler_runtime_tree_sha256': 'a' * 64,
            'output_backend': audit.DIRECT,
            'setup_wall_seconds': {'ghc_seed': 0.0, 'llvm_seed': 75.0, 'ncg_seed': 45.0},
            'producers': {
                'ghc_seed': {'seed_backend': 'ghc', 'compiler_sha256': '1' * 64, 'compiler_bytes': 100},
                'llvm_seed': {'seed_backend': audit.LLVM, 'compiler_sha256': '2' * 64, 'compiler_bytes': 200},
                'ncg_seed': {'seed_backend': audit.DIRECT, 'compiler_sha256': '3' * 64, 'compiler_bytes': 300},
            },
            'lanes': {
                'ghc_seed': make_pin_lane('ghc-seed', 44.0, 'crate-plan-v1'),
                'llvm_seed': make_pin_lane('llvm-seed', 56.0, 'crate-plan-native-v1'),
                'ncg_seed': make_pin_lane('ncg-seed', 50.0, 'crate-plan-native-v1'),
            },
            'ratios': {
                'ncg_over_llvm_wall': round(50.0 / 56.0, 6),
                'ncg_over_ghc_wall': round(50.0 / 44.0, 6),
                'llvm_over_ghc_wall': round(56.0 / 44.0, 6),
            },
        }

        raw = dispatch.payload(ncg, ncg['head_sha'], '101', backend=audit.DIRECT)
        self.assertLess(len(raw.encode()), 65535)
        parsed = json.loads(raw)
        out_pin = parsed['client_payload']['report']['pinned_codegen']
        self.assertEqual(out_pin['schema'], pc.SCHEMA)
        self.assertEqual(out_pin['pin_commit'], pin_cfg['commit'])
        self.assertEqual(set(out_pin['lanes']), set(pc.SEEDS))
        self.assertAlmostEqual(out_pin['ratios']['ncg_over_llvm_wall'], round(50.0 / 56.0, 6))

        # Markdown summary includes Chain A section.
        md = '\n'.join(pc.render_markdown_section(bench, ncg['pinned_codegen']))
        self.assertIn('Pinned Codegen Quality', md)
        self.assertIn(pin_cfg['commit'][:12], md)
        self.assertIn('HEAD mlf-ncg', md)

        # Reject pinned_codegen on LLVM dispatch series.
        with self.assertRaises(ValueError):
            dispatch.payload(ncg, ncg['head_sha'], '101', backend=audit.LLVM)

        # Reject mismatched pin_commit.
        bad_commit = deepcopy(ncg)
        bad_commit['pinned_codegen']['pin_commit'] = 'f' * 40
        with self.assertRaises(ValueError):
            dispatch.payload(bad_commit, bad_commit['head_sha'], '101', backend=audit.DIRECT)

        # Reject LLVM IR leakage in a pinned lane.
        bad_ir = deepcopy(ncg)
        bad_ir['pinned_codegen']['lanes']['ncg_seed']['artifacts']['program_ll'] = {'bytes': 10}
        with self.assertRaises(ValueError):
            dispatch.payload(bad_ir, bad_ir['head_sha'], '101', backend=audit.DIRECT)

        # Reject missing seed lane.
        bad_missing = deepcopy(ncg)
        del bad_missing['pinned_codegen']['lanes']['ghc_seed']
        with self.assertRaises(ValueError):
            dispatch.payload(bad_missing, bad_missing['head_sha'], '101', backend=audit.DIRECT)

        # Reject --pinned-codegen-benchmark without mlf-ncg trend full-matrix.
        with self.assertRaises(ValueError):
            bench.cmd_run(bench.build_parser().parse_args([
                'run', '--mode', 'trend', '--full-matrix', '--pinned-codegen-benchmark',
                '--seed-backend', 'llvm', '--output-backend', 'llvm',
                '--producer', str(self.root), '--output', str(self.root / 'bad-out'),
            ]))

    def test_run_pinned_codegen_benchmark_end_to_end_and_fused_leg_guards(self):
        native_mod = bench.load_module(HERE / 'native.py', 'mlf_test_native_pin_e2e')
        cfg = bench.load_json_unique(HERE / 'config.json')
        pin_cfg = cfg['pinned_codegen_source']

        fake_repo = self.root / 'repo'
        (fake_repo / 'runtime').mkdir(parents=True)
        (fake_repo / 'runtime/mlf_runtime.c').write_text('/* head rt */\n')
        pin_root = self.root / 'pin-src'
        pin_root.mkdir()
        (pin_root / 'mlf-package.json').write_text('{}')

        head_prod = self.root / 'head-prod'
        (head_prod / 'bin').mkdir(parents=True)
        (head_prod / 'bin/emlf').write_text('ghc-emlf')
        (head_prod / 'bin/mlfpkg').write_text('ghc-mlfpkg')
        runner = self.root / 'runner'
        runner.write_text('runner')
        clang = self.root / 'clang'
        clang.write_text('clang')

        exec_dir = self.root / 'exec-setup'
        exec_dir.mkdir()
        pin_rt = exec_dir / 'pin-runtime.o'
        pin_rt.write_text('rt-obj')
        builtin_prefix = exec_dir / 'builtin'
        Path(str(builtin_prefix) + '.mlfci').write_text('ci')
        Path(str(builtin_prefix) + '.mlfco').write_text('co')

        llvm_emlf = self.root / 'llvm-pin-emlf'
        llvm_emlf.write_text('llvm-emlf')
        ncg_emlf = self.root / 'ncg-pin-emlf'
        ncg_emlf.write_text('ncg-emlf')

        walls = {'pinned-ghc-seed': 42.0, 'pinned-llvm-seed': 56.0, 'pinned-ncg-seed': 50.0}

        class FakeFusedPlan:
            def write_plan(self, cold_dir, _rows, _entry, _builtin):
                spec = cold_dir / 'crate.spec'
                spec.write_text('spec')
                (cold_dir / 'build.plan').write_text('plan')
                prefix = cold_dir / 'c0'
                return ([{'id': 'c0', 'prefix': str(prefix), 'modules': ['M1', 'M2']}], [spec])

            def checked_crate(self, _crate, _qrep, _inspect, executable=False):
                return ['g0']

        def fake_run_bounded(name, argv, **kwargs):
            cold_dir = Path(kwargs['cwd'])
            if name.endswith(':source-to-object'):
                (cold_dir / 'program.o').write_text('obj')
                (cold_dir / 'c0.mlfci').write_text('ci')
                (cold_dir / 'c0.queries').write_text(json.dumps({'reused_groups': 0, 'groups': [{'cached': False}]}))
                kwargs['stderr_path'].write_text('')
                label = name.split(':', 1)[0]
                w = walls[label] - 1.0
                return {
                    'name': name, 'argv': argv, 'exit_code': 0,
                    'wall_seconds': w, 'cpu_seconds': w, 'user_seconds': w, 'system_seconds': 0.0,
                    'max_rss_bytes': 1024 * 1024, 'sampled_process_tree_peak_rss_bytes': 1024 * 1024,
                    'stderr': str(kwargs['stderr_path']), 'stdout': str(kwargs['stdout_path']),
                }
            if name.endswith(':native-link'):
                (cold_dir / 'emlf').write_text('bin')
                return {
                    'name': name, 'argv': argv, 'exit_code': 0,
                    'wall_seconds': 1.0, 'cpu_seconds': 1.0, 'user_seconds': 0.8, 'system_seconds': 0.2,
                    'max_rss_bytes': 512 * 1024, 'sampled_process_tree_peak_rss_bytes': 512 * 1024,
                    'stderr': str(kwargs['stderr_path']), 'stdout': str(kwargs['stdout_path']),
                }
            raise AssertionError(f'unexpected stage {name}')

        def fake_prepare_native(_b, _n, *, seed_backend, **_kw):
            p = llvm_emlf if seed_backend == bench.arm64.LLVM else ncg_emlf
            return {
                'seed_backend': seed_backend,
                'output_backend': bench.arm64.DIRECT,
                'compiler_path': str(p),
                'compiler_sha256': bench.sha256_file(p),
                'compiler_bytes': p.stat().st_size,
                'compiler_runtime_tree_sha256': 'b' * 64,
                'setup_wall_seconds': 30.0 if seed_backend == bench.arm64.DIRECT else 60.0,
                'object_trace': None,
            }

        with (mock.patch.object(pc, 'materialize_pinned_source', return_value=(pin_root, {
                  'source_tree_sha256': pin_cfg['source_tree_sha256'],
                  'runtime_tree_sha256': pin_cfg['runtime_tree_sha256'],
              })),
              mock.patch.object(pc, 'prepare_pinned_native_compiler', side_effect=fake_prepare_native),
              mock.patch.object(pc, 'prepare_pinned_execution_setup', return_value={
                  'clang': str(clang),
                  'runtime_obj': str(pin_rt),
                  'runtime_obj_sha256': bench.sha256_file(pin_rt),
                  'libs': ['-lgmp'],
                  'builtin_prefix': str(builtin_prefix),
                  'crate_cli': 'v1',
                  'inspect_emlf': str(head_prod / 'bin/emlf'),
              }),
              mock.patch.object(bench, 'direct_ncg_target', return_value='linux-x86_64'),
              mock.patch.object(bench, 'check_cli_contract', return_value={'version': 'emlf 0.3.0'}),
              mock.patch.object(bench, 'run_bounded_command', side_effect=fake_run_bounded),
              mock.patch.object(pc.subprocess, 'run', return_value=mock.Mock(stdout='ok')),
              mock.patch.object(bench.arm64, 'object_file', return_value={'path': '/tmp/o.o', 'sha256': '1' * 64}),
              mock.patch.object(bench.arm64, 'validate_direct'),
              mock.patch.object(native_mod, 'collect_gc_stats', return_value={
                  'measurement': 'GC_PRINT_STATS', 'allocation_is_lower_bound': True,
                  'observed_allocated_bytes_at_collections': 1000, 'collection_count': 2,
                  'complete_collection_seconds': 0.5, 'world_stopped_seconds': 0.1,
                  'peak_heap_bytes': 2000, 'stream_count': 1,
                  'compiler_stream_count': 1, 'manager_stream_count': 0,
              }),
              mock.patch.object(bench.matrix, 'smoke', return_value='probe-ok')):
            out_dir = self.root / 'out'
            setup_dir = self.root / 'setup'
            out_dir.mkdir()
            setup_dir.mkdir()
            res = pc.run_pinned_codegen_benchmark(
                bench, native_mod,
                repo_root=fake_repo,
                head_sha=pin_cfg['commit'],
                head_producer=head_prod,
                head_runner=runner,
                pinned_ghc_producer=None,
                ghc=self.root / 'ghc',
                cc=clang,
                ghc_jobs=1,
                clang=clang,
                workload={'entry': 'Main', 'module_count': 2},
                crate_rows=[],
                ref_probe='probe-ok',
                output=out_dir,
                setup_root=setup_dir,
                config=cfg,
                pin_cpu=0,
                fused_plan=FakeFusedPlan(),
                crate_cli=mock.Mock(),
                prepare_shapes=mock.Mock(),
                helper=mock.Mock(),
            )
        self.assertEqual(res['schema'], pc.SCHEMA)
        self.assertEqual(res['pin_commit'], pin_cfg['commit'])
        self.assertEqual(res['setup_wall_seconds']['ghc_seed'], 0.0)
        self.assertEqual(res['lanes']['ghc_seed']['wall_seconds'], 42.0)
        self.assertEqual(res['lanes']['llvm_seed']['wall_seconds'], 56.0)
        self.assertEqual(res['lanes']['ncg_seed']['wall_seconds'], 50.0)
        self.assertNotIn('gc', res['lanes']['ghc_seed'])
        self.assertIn('gc', res['lanes']['ncg_seed'])
        self.assertAlmostEqual(res['ratios']['ncg_over_llvm_wall'], round(50.0 / 56.0, 6))
        self.assertAlmostEqual(res['ratios']['ncg_over_ghc_wall'], round(50.0 / 42.0, 6))
        self.assertAlmostEqual(res['ratios']['llvm_over_ghc_wall'], round(56.0 / 42.0, 6))


if __name__ == '__main__':
    unittest.main()
