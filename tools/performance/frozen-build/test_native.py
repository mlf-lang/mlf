"""Offline regression controls for the production split frozen benchmark lanes."""
from __future__ import annotations

import importlib.util
import json
import os
from pathlib import Path
import tempfile
import unittest
from unittest import mock

HERE = Path(__file__).resolve().parent


def load(name, path):
    spec = importlib.util.spec_from_file_location(name, path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


benchmark = load('frozen_native_test_benchmark', HERE / 'benchmark.py')
native = load('frozen_native_test_native', HERE / 'native.py')


def gc_log(number=1, allocated=100, heap_kib=1024):
    return (f'\n--> Marking for collection #{number} after {allocated} allocated bytes\n'
            f'GC #{number} freed 10 bytes, heap {heap_kib} KiB (+ 0 KiB unmapped + 64 KiB internal)\n'
            'World-stopped marking took 2 ms 300 ns (2 ms in average)\n'
            'Complete collection took 3 ms 500 ns\n')


class NativeCollectorStatistics(unittest.TestCase):
    def test_collection_allocations_are_summed_but_heaps_are_maximum(self):
        stats = native.parse_gc_stats(gc_log(1, 0, 64) + gc_log(2, 1000, 4096) + gc_log(3, 250, 2048))
        self.assertEqual(stats['observed_allocated_bytes_at_collections'], 1250)
        self.assertEqual(stats['collection_count'], 3)
        self.assertEqual(stats['peak_heap_bytes'], 4 * 1024**2)
        self.assertAlmostEqual(stats['complete_collection_seconds'], 0.0090015)
        self.assertAlmostEqual(stats['world_stopped_seconds'], 0.0060009)
        self.assertNotIn('total_allocated_bytes', stats)

    def test_distinct_processes_with_equal_logs_are_not_content_deduplicated(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            products = root / 'products'
            products.mkdir()
            compiler = root / 'emlf'
            compiler.write_text('tool')
            one, two = products / '1.stderr', products / '2.stderr'
            one.write_text(gc_log())
            two.write_text(gc_log())
            manager = root / 'manager.stderr'
            manager.write_text(gc_log(1, 50, 2048))
            report = {'commands': [
                {'argv': [str(compiler), 'build'], 'stderr': str(one)},
                {'argv': [str(compiler), 'build'], 'stderr': str(one)},
                {'argv': [str(compiler), 'build'], 'stderr': str(two)},
            ]}
            got = native.collect_gc_stats(benchmark, report, products, manager, compiler)
            self.assertEqual(got['stream_count'], 3)
            self.assertEqual(got['compiler_stream_count'], 2)
            self.assertEqual(got['manager_stream_count'], 1)
            self.assertEqual(got['observed_allocated_bytes_at_collections'], 250)
            self.assertEqual(got['peak_heap_bytes'], 2048 * 1024)
            self.assertIs(got['allocation_is_lower_bound'], True)

    def test_missing_build_statistics_fail_but_lightweight_probes_can_be_empty(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            products = root / 'products'
            products.mkdir()
            compiler = root / 'emlf'
            compiler.touch()
            build, probe, manager = products / 'build.stderr', products / 'probe.stderr', root / 'main.stderr'
            build.write_text(gc_log())
            probe.write_text('')
            manager.write_text(gc_log())
            report = {'commands': [
                {'argv': [str(compiler), 'build'], 'stderr': str(build)},
                {'argv': [str(compiler), '--implementation-identity'], 'stderr': str(probe)},
            ]}
            self.assertEqual(native.collect_gc_stats(
                benchmark, report, products, manager, compiler)['compiler_stream_count'], 1)
            build.write_text('')
            with self.assertRaisesRegex(ValueError, 'did not emit'):
                native.collect_gc_stats(benchmark, report, products, manager, compiler)

    def test_combined_process_streams_are_rejected(self):
        for text in (gc_log(1) + gc_log(1), gc_log(2) + gc_log(1)):
            with self.subTest(text=text), self.assertRaisesRegex(ValueError, 'multiple processes'):
                native.parse_gc_stats(text)

    def test_incomplete_statistics_are_rejected(self):
        for text in ('Complete collection took 3 ms 0 ns\n',
                     '--> Marking for collection #1 after 23 allocated bytes\n'):
            with self.subTest(text=text), self.assertRaises(ValueError):
                native.parse_gc_stats(text)
        self.assertIsNone(native.parse_gc_stats('clang version 19\n'))

    def test_truncated_final_collection_is_rejected_after_complete_collections(self):
        partial = '--> Marking for collection #2 after 23 allocated bytes\n'
        for tail in (partial,
                     partial + 'World-stopped marking took 2 ms 300 ns (2 ms in average)\n',
                     partial + 'Complete collection took 3 ms 500 ns\n'):
            with self.subTest(tail=tail), self.assertRaisesRegex(ValueError, 'incomplete'):
                native.parse_gc_stats(gc_log() + tail)


class NativeProducerAndArtifacts(unittest.TestCase):
    def test_collector_settings_are_fixed_without_mutating_parent_environment(self):
        overrides = {'MLF_NURSERY_MB': '2', 'MLF_NURSERY_DISABLE': '1', 'MLF_GC_VERIFY': '1',
                     'MLF_GC_STATS': '1', 'MLF_OLD_GC_CAP_MB': '42', 'MLF_OLDGEN': '0'}
        with mock.patch.dict(os.environ, {'GC_PRINT_STATS': '0', 'GC_LOG_FILE': '/unrelated/log',
                                         'GC_INITIAL_HEAP_SIZE': '7', 'GC_FREE_SPACE_DIVISOR': '8',
                                         'MLF_QUERY_PROFILE': '1', 'MLF_BUILD_RUNNER': '/wrong/runner',
                                         'MLF_GC_PREFIX': '/stale/gc',
                                         **overrides}):
            env = native._native_env(benchmark, stats=True, divisor=1, runner='/native/runner')
            self.assertEqual({k: v for k, v in env.items() if k.startswith('GC_')},
                             {'GC_PRINT_STATS': '1', 'GC_FREE_SPACE_DIVISOR': '1', 'GC_MARKERS': '1'})
            self.assertEqual(env['MLF_BUILD_RUNNER'], '/native/runner')
            self.assertNotIn('MLF_QUERY_PROFILE', env)
            self.assertNotIn('MLF_GC_PREFIX', env)
            self.assertTrue(overrides.keys().isdisjoint(env))
            self.assertEqual(os.environ['GC_LOG_FILE'], '/unrelated/log')
            setup = native._native_env(benchmark, stats=False, divisor=1)
            self.assertNotIn('GC_PRINT_STATS', setup)
            self.assertNotIn('MLF_BUILD_RUNNER', setup)

    def test_runtime_tree_sha256_covers_split_files_and_headers(self):
        with tempfile.TemporaryDirectory() as directory:
            rt = Path(directory)
            (rt / 'mlf_runtime.c').write_text('#include "mlf_runtime_core.c"\n')
            (rt / 'mlf_runtime_core.c').write_text('int core = 1;\n')
            (rt / 'mlf_runtime_sys.c').write_text('int sys = 1;\n')
            (rt / 'mlf_runtime_internal.h').write_text('#define MLF_X 1\n')
            (rt / 'README.txt').write_text('ignored\n')
            before = benchmark.runtime_tree_sha256(rt)
            (rt / 'README.txt').write_text('still ignored\n')
            self.assertEqual(benchmark.runtime_tree_sha256(rt), before)
            (rt / 'mlf_runtime_core.c').write_text('int core = 2;\n')
            after_core = benchmark.runtime_tree_sha256(rt)
            self.assertNotEqual(after_core, before)
            (rt / 'mlf_runtime_internal.h').write_text('#define MLF_X 2\n')
            after_hdr = benchmark.runtime_tree_sha256(rt)
            self.assertNotEqual(after_hdr, after_core)
            pins = {str((rt / p.name).resolve()): benchmark.sha256_file(p)
                    for p in rt.iterdir() if p.is_file() and p.suffix in ('.c', '.h')}
            pins[str((rt.parent / 'other.c').resolve())] = '0' * 64
            entry = str((rt / 'mlf_runtime.c').resolve())
            self.assertEqual(benchmark.runtime_tree_sha256_from_inputs(entry, pins), after_hdr)
            self.assertIsNone(benchmark.runtime_tree_sha256_from_inputs(str((rt / 'fake.c').resolve()), pins))
            missing_entry_pins = {k: v for k, v in pins.items() if k != entry}
            self.assertIsNone(benchmark.runtime_tree_sha256_from_inputs(entry, missing_entry_pins))
            pins[str((rt / 'mlf_runtime_core.c').resolve())] = 'f' * 64
            self.assertNotEqual(benchmark.runtime_tree_sha256_from_inputs(entry, pins), after_hdr)

    def test_llvm_census_deduplicates_pipeline_copies_and_requires_all_crates(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            for name, text in [('one.ll', 'first crate\n'), ('copy.ll', 'first crate\n'),
                               ('two.ll', 'second crate\n')]:
                (root / name).write_text(text)
            got = native._llvm_inventory(benchmark, root, 2)
            self.assertEqual(got['count'], 2)
            self.assertEqual(got['bytes'], len('first crate\nsecond crate\n'))
            self.assertEqual(sum(len(row['paths']) for row in got['files']), 3)
            with self.assertRaisesRegex(ValueError, 'expected 3'):
                native._llvm_inventory(benchmark, root, 3)
            (root / 'empty.ll').touch()
            with self.assertRaisesRegex(ValueError, 'empty'):
                native._llvm_inventory(benchmark, root, 2)

    def test_producer_pins_reject_changed_bytes(self):
        with tempfile.TemporaryDirectory() as directory:
            tool = Path(directory) / 'emlf'
            tool.write_text('native producer')
            pins = {str(tool): benchmark.sha256_file(tool)}
            native._verify_pins(benchmark, pins)
            tool.write_text('different producer')
            with self.assertRaisesRegex(ValueError, 'input changed'):
                native._verify_pins(benchmark, pins)

    def test_archive_projection_preserves_frozen_source_and_packages_without_git(self):
        full_compiler = HERE.parent / 'full-compiler'
        with mock.patch('sys.path', [str(full_compiler), *os.sys.path]):
            projector = load('native_projection_test', full_compiler / 'split_workload.py')
            with tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                source = root / 'archive'
                (source / 'lib').mkdir(parents=True)
                (source / 'src/MLF/Entry').mkdir(parents=True)
                entry = source / 'src/MLF/Entry/Emlf.hs'
                leaf = source / 'lib/Leaf.hs'
                entry.write_text('module MLF.Entry.Emlf where\nimport Leaf\n')
                leaf.write_text('module Leaf where\nvalue = 42\n')
                root_manifest, lib_manifest = source / 'mlf-package.json', source / 'lib/mlf-package.json'
                root_manifest.write_text(json.dumps({
                    'name': 'compiler', 'version': '1', 'dependencies': {'support': {'path': 'lib'}},
                    'executables': {'emlf': {'main': 'src/MLF/Entry/Emlf.hs', 'modules': {}}}}))
                lib_manifest.write_text(json.dumps({
                    'name': 'support', 'version': '1', 'dependencies': {},
                    'library': {'modules': {'Leaf': 'Leaf.hs'}}}))
                workload = {'baseline_ref': 'frozen', 'module_count': 2, 'entry': 'MLF.Entry.Emlf',
                            'source_bytes': entry.stat().st_size + leaf.stat().st_size,
                            'modules': [{'module': name, 'source': str(path),
                                         'relative': str(path.relative_to(source)),
                                         'bytes': path.stat().st_size, 'sha256': benchmark.sha256_file(path)}
                                        for name, path in [('MLF.Entry.Emlf', entry), ('Leaf', leaf)]]}
                rows = [
                    {'id': 'support/1/library', 'modules': {'Leaf': str(leaf)}, 'dependencies': []},
                    {'id': 'compiler/1/target-e-emlf', 'modules': {'MLF.Entry.Emlf': str(entry)},
                     'dependencies': ['support/1/library']},
                ]
                out = root / 'projection'
                identity = projector.project(source, out, workload, rows, [root_manifest, lib_manifest])
                self.assertEqual(identity['module_count'], 2)
                self.assertEqual((out / 'lib/Leaf.hs').read_bytes(), leaf.read_bytes())
                self.assertFalse((source / '.git').exists())
                projector.source_roots(out, identity['modules'])
                leaf.write_text('changed after freeze')
                with self.assertRaisesRegex(ValueError, 'changed source'):
                    projector.project(source, root / 'changed', workload, rows, [root_manifest, lib_manifest])


class SplitProducerTests(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name).resolve()
        self.producer = self.root / 'hosted'

        def tool(name):
            path = self.root / name
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(name)
            return native._file(benchmark, path)

        self.rts = tool('emlf-rts')
        self.manager = tool('hosted/bin/mlfpkg')
        self.seed = {
            'identity': native.NATIVE_IDENTITY, 'source_commit': 'revision', 'cpu_pinned': 0,
            'tools': {name: tool('seed/' + name) for name in ('emlf', 'mlfpkg', 'runner')},
            'hosted_compiler': tool('hosted/bin/emlf')['path'],
            'runtime': tool('runtime/mlf_runtime.c')['path'],
            'runtime_sha256': benchmark.runtime_tree_sha256(self.root / 'runtime'),
            'clang': tool('clang')['path'],
            'input_sha256': {str(p): benchmark.sha256_file(p) for p in self.root.rglob('*')
                             if p.is_file() and p.name != 'emlf-rts'},
        }
        self.setup = {'emlf_rts': self.rts['path'], 'emlf_rts_sha256': self.rts['sha256'],
                      'clang': self.seed['clang']}

    def hosted(self):
        return native.prepare_hosted_split(benchmark, self.root, self.producer,
                                           self.setup, self.seed, 'revision')

    def test_hosted_split_shares_direct_compiler_and_seed_runner_without_mutating_seed(self):
        hosted = self.hosted()
        self.assertEqual(hosted['identity'], native.HOSTED_IDENTITY)
        self.assertEqual(hosted['endpoint'], 'production-split-hosted-v1')
        self.assertEqual(hosted['tools']['emlf'], self.rts)
        self.assertEqual(hosted['tools']['mlfpkg'], self.manager)
        self.assertEqual(hosted['tools']['runner'], self.seed['tools']['runner'])
        self.assertNotIn(self.rts['path'], self.seed['input_sha256'])
        self.assertNotEqual(self.seed['tools']['emlf'], self.rts)
        Path(self.rts['path']).write_text('replacement')
        with self.assertRaisesRegex(ValueError, 'input changed'):
            native._verify_pins(benchmark, hosted['input_sha256'])
        with self.assertRaisesRegex(ValueError, 'authenticated tools'):
            self.hosted()

    def test_split_rejects_wrong_revision_and_warm_target(self):
        cold = self.root / 'cold'
        cold.mkdir()
        (cold / 'unit.mlfci').touch()
        config = benchmark.load_json_unique(HERE / 'config.json')
        for setup in (self.hosted(), self.seed):
            args = (benchmark, self.root, 'revision', self.root, {}, [], setup, cold, config)
            with self.subTest(identity=setup['identity']), self.assertRaisesRegex(ValueError, 'CPU'):
                native.run_cold_build_split_mlf(*args, pin_cpu=1)
            with self.subTest(endpoint=setup.get('endpoint')), self.assertRaises(benchmark.ColdnessError):
                native.run_cold_build_split_mlf(*args, pin_cpu=0)
        self.seed['source_commit'] = 'different'
        with self.assertRaisesRegex(ValueError, 'revision'):
            self.hosted()

    def test_split_requires_selected_tools_commands_and_final_link(self):
        for setup in (self.seed, self.hosted()):
            with self.subTest(identity=setup['identity']):
                runtime, clang = setup['runtime'], setup['clang']
                tools = setup['tools']
                pins = setup['input_sha256']
                chain = {'implementation-identity': setup['identity'],
                         'compiler': tools['emlf'], 'manager': tools['mlfpkg'],
                         'clang': {'path': clang, 'sha256': pins[clang]},
                         'runtime-path': runtime, 'runtime': {runtime: pins[runtime]}}
                build = {'argv': [tools['emlf']['path'], 'build', '--emit', 'llvm']}
                link = {'argv': [clang, '-O2', '/out/program.o', '/out/runtime.o', '-o', '/out/program']}
                report = {'toolchain': chain, 'commands': [build, link]}
                native._verify_split_tools(report, setup)
                with self.assertRaisesRegex(ValueError, 'final Clang'):
                    native._verify_split_tools({**report, 'commands': [build]}, setup)
                with self.assertRaisesRegex(ValueError, 'compiler'):
                    native._verify_split_tools({**report, 'commands': [
                        build, {'argv': [self.seed['hosted_compiler'], 'build', '--emit', 'llvm']}, link]}, setup)
                chain['implementation-identity'] = 'other'
                with self.assertRaisesRegex(ValueError, 'producer identity'):
                    native._verify_split_tools(report, setup)


if __name__ == '__main__':
    unittest.main()
