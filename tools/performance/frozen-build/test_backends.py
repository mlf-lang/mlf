"""Adversarial replay of both backend dimensions using offline command fixtures."""
from contextlib import redirect_stdout
from copy import deepcopy
import io
from itertools import product
from pathlib import Path
import tempfile
import unittest
from unittest import mock

import benchmark as bench
import audit_batches
from test_matrix import CONFIG, example

audit = bench.arm64
matrix = bench.matrix
NCG = dict(path='/ncg', sha256='c' * 64)


def flags(backend):
    return {audit.LLVM: [], audit.CPP: ['--ncg', NCG['path']],
            audit.DIRECT: ['--backend=mlf-ncg']}[backend]


def objects(root, compiler, backend, programs):
    commands, units, libs = [], [], []
    cache = str(root) + '/cache'

    def command(*args):
        commands.append(dict(argv=list(args), cwd=cache, exit_code=0))

    command('/clang', '-O2', '-std=c11', '-c', '/runtime', '-o', cache + '/runtime.o')
    for i in range(9 + programs):
        key = f'{i:064x}'
        folder = cache + '/' + key
        lib = i < 9
        obj = folder + ('/unit.o' if lib else '/program.o')
        kind = 'library-object' if lib else 'object'
        if backend == audit.DIRECT:
            command(compiler, 'build', '--emit', kind, '--object', obj, folder + '/crate.spec',
                    '-o', folder + '/unit')
            units.append(dict(key=key, backend=backend, crate_id=f'crate-{i}', kind=kind,
                              codegen=dict(backend=audit.DIRECT, target='darwin-arm64', cpu='arm64',
                                           layout='macho', codegen_id='test'),
                              runtime_abi='abi', export_abi='export', data_layout='layout',
                              exports_sha256=key, imports_sha256=key, constructor_tags_sha256=key,
                              emitted_path=obj, object=dict(path=obj, sha256=key)))
        else:
            tool = (['/ncg'] if backend == audit.CPP else
                    ['/clang', '-O2', '-Wno-override-module', '-c', '-mno-outline'])
            command(*tool, folder + ('/library.ll' if lib else '/program.ll'), '-o', obj)
        if lib:
            libs.append(obj)
        else:
            command('/clang', '-O2', obj, *libs, cache + '/runtime.o', '-o', folder + '/program')
    if backend == audit.DIRECT:
        digest = {'/emlf': 'e', '/hosted': '1', '/seed-mlf-ncg/emlf': 'b'}.get(compiler, 'a') * 64
        probe = dict(exit_code=0, argv=['/clang', '-O2', '-Wno-override-module', '-mno-outline',
                     '-S', '-emit-llvm', '-x', 'c', '/native-target.c', '-o', '-'],
                     stdout='/native-target.txt', stderr='/native-target.err')
        return dict(commands=commands, cache=cache, units=units, probes=[probe],
                    producer=dict(path=compiler, sha256=digest))
    report = dict(commands=commands, toolchain={'ncg': NCG if backend == audit.CPP else None})
    return matrix.object_actions(report, report['toolchain']['ncg'], '/clang', programs)


def fixture(root, seed, output, repeats=1):
    report = example(root, repeats=repeats)
    report['host'].update(os='darwin', machine='arm64', scheduling='system', cpu_pinned=None)
    hosted = report['head_producer']
    native = report['native_producer']
    tool = NCG if output == audit.CPP else None
    hosted.update(path='/ghc', emlf_rts='/hosted', runtime_object='/runtime.o', output_backend=output, ncg=tool)
    native.update(hosted_compiler='/emlf', clang='/clang', ncg=tool, output_backend=output,
                  seed_ncg=NCG if seed == audit.CPP else None, seed_backend=seed,
                  seed_object_actions=objects('/seed-' + seed, '/emlf', seed, 2),
                  setup_measurement=dict(argv=['build', *flags(seed)]))
    if seed == audit.DIRECT:
        native['setup_measurement']['argv'] = [
            '/python', '-B', '/repo/tools/shared/build_native_seed.py', '/seed-' + seed,
            '--ghc-build-dir', '/ghc', '--backend=mlf-ncg']
    native['input_sha256']['/ncg'] = NCG['sha256']
    native['input_sha256']['/emlf'] = 'e' * 64
    native['tools']['mlfpkg'] = dict(path='/seed-' + seed + '/mlfpkg', sha256='d' * 64)
    native['input_sha256'].update({'/ghc/bin/mlfpkg': 'e' * 64, '/seed-' + seed + '/mlfpkg': 'd' * 64})
    native['tools']['emlf'].update(path='/seed-' + seed + '/emlf', sha256=('b' if seed == audit.DIRECT else 'a') * 64)
    for row in report['matrix']['rounds']:
        row['ghc']['cpu_pinned'] = None
        for lane, run in row['head'].items():
            if lane.startswith('native'):
                compiler = native['tools']['emlf']['path']
                run['producer_sha256'] = native['tools']['emlf']['sha256']
            else:
                compiler = hosted['emlf_rts']
            pins = {compiler: run['producer_sha256'], '/runtime.o': '3' * 64, '/ncg': NCG['sha256']}
            run.update(cpu_pinned=None, output_backend=output, ncg=tool, producer_path=compiler,
                       runtime_object='/runtime.o', input_sha256=pins, fresh_groups=7031)
            for i, crate in enumerate(run['crates']):
                crate.update(id=f'crate-{i}', fresh_groups=704 if not i else 703)
            stages = run['stages']
            artifacts = run['artifacts']
            d = run['cold_dir']
            artifacts['emlf']['path'] = d + '/emlf'
            if lane.endswith('_split'):
                manager = '/ghc/bin/mlfpkg' if lane.startswith('hosted') else native['tools']['mlfpkg']['path']
                run['manager_sha256'] = native['input_sha256'][manager]
                stages[0]['argv'] = [manager, '--compiler', compiler, *flags(output)]
                actions = run['object_actions'] = objects(d, compiler, output, 1)
                if output == audit.DIRECT:
                    timeout = (CONFIG['native']['wall_limit_seconds'] if lane == 'native_split'
                               else CONFIG['gate']['wall_limit_seconds_per_leg'])
                    stages[0]['argv'] = [manager, '--manifest', d + '/source/mlf-package.json',
                                         '--compiler', compiler, '--runtime', '/runtime', '--clang', '/clang',
                                         '--backend=mlf-ncg', '--locked', '--jobs', '1', '--timeout', str(timeout),
                                         '--cache-dir', d + '/cache', '--build-dir', d + '/products',
                                         'build', '--target', 'emlf', '--crate-layout', 'multi',
                                         '--schedule', 'split', '--link-mode', 'native']
                    del artifacts['llvm']
                    files = [dict(**u['object'], bytes=32) for u in actions['units']]
                    artifacts['objects'] = audit.object_summary(files, actions['units'])
                continue
            obj = artifacts['program_o']['path'] = d + '/program.o'
            if output == audit.DIRECT:
                del artifacts['program_ll']
                stages[0]['name'] = 'build:source-to-object'
                stages[0]['wall_seconds'] += stages.pop(1)['wall_seconds']
                stage = ['object', '--object', obj]
            else:
                ll = artifacts['program_ll']['path'] = d + '/program.ll'
                stage = ['llvm']
                codegen = ['/ncg'] if tool else ['/clang', '-O2', '-Wno-override-module', '-c']
                stages[1]['argv'] = [*codegen, ll, '-o', obj]
            stages[0]['argv'] = [compiler, 'build', '--emit', *stage, '--steps', d + '/build.plan',
                                 d + '/crate.spec', '-o', d + '/unit']
            stages[-1]['argv'] = ['/clang', '-O2', obj, '/runtime.o', '-o', d + '/emlf']
    return report


class BackendTests(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)

    def test_all_seed_and_output_combinations(self):
        for seed, output in product(audit.BACKENDS, repeat=2):
            with self.subTest(seed=seed, output=output):
                report = fixture(self.root / seed / output, seed, output)
                matrix.validate(bench, report, CONFIG)
                summary = bench.render_markdown_summary(report, CONFIG, report['evaluation'])
                if output == audit.DIRECT:
                    self.assertIn('Native objects', summary)
                    self.assertNotIn('program.ll', summary)
                else:
                    self.assertIn('program.ll', summary)

    def test_reject_wrong_producer_tool_or_payload_on_replay(self):
        report = fixture(self.root, audit.DIRECT, audit.DIRECT, 2)
        native = report['native_producer']
        head = report['matrix']['rounds'][-1]['head']
        split = head['native_split']
        trace = split['object_actions']
        fused = head['hosted_fused']
        for option, value in (('--cache-dir', '/warm'), ('--jobs', '2'), ('--schedule', 'fused'),
                              ('--runtime', '/elsewhere'), ('--manifest', '/other'), ('--target', 'tiny')):
            stage = split['stages'][0]
            argv = list(stage['argv'])
            argv[argv.index(option) + 1] = value
            with self.subTest(option=option), mock.patch.dict(stage, argv=argv), self.assertRaises(ValueError):
                matrix.validate(bench, report, CONFIG)
        for target, edits in [
                (native, dict(seed_backend='llvm')),
                (native, dict(setup_measurement={'argv': ['build']})),
                (split, dict(output_backend=None)),
                (split, dict(fresh_groups=7030)),
                (split['crates'][0], dict(fresh_groups=703)),
                (split, dict(producer_path='/emlf')),
                (trace, dict(commands=trace['commands'][:-1])),
                (trace['units'][0]['object'], dict(sha256='f' * 64)),
                (trace['units'][0], dict(crate_id='different')),
                (fused['artifacts'], dict(program_ll={})),
                (fused['stages'][0], dict(argv=['/emlf', 'build', '--emit', 'llvm', '--steps'])),
                (fused['stages'][1], dict(argv=['/clang', '/old.o', '-o', '/emlf'])),
                (fused, dict(producer_path='/other-emlf'))]:
            with self.subTest(keys=edits.keys()), mock.patch.dict(target, edits):
                with self.assertRaises(ValueError):
                    matrix.validate(bench, report, CONFIG)

    def test_llvm_needs_actual_commands(self):
        report = fixture(self.root, audit.LLVM, audit.LLVM)
        split = report['matrix']['rounds'][0]['head']['native_split']
        for obj, field in [(report['native_producer'], 'seed_object_actions'), (split, 'object_actions')]:
            wrong = deepcopy(obj[field])
            wrong[0][0] = '/other-clang'
            for actions in (None, wrong):
                with mock.patch.dict(obj, {field: actions}), self.assertRaises(ValueError):
                    matrix.validate(bench, report, CONFIG)

    def test_backend_matrix_option(self):
        parser = bench.build_parser()
        base = ['run', '--backend-matrix', '--output', 'out', '--producer', 'producer']
        args = parser.parse_args(base + ['--mode', 'trend', '--ncg', '/ncg', '--archive-rounds'])
        bench.backend_matrix.configure(args)
        self.assertTrue(args.full_matrix)
        self.assertTrue(args.archive_rounds)
        self.assertEqual(args.ncg, args.seed_ncg)
        with self.assertRaises(ValueError):
            bench.backend_matrix.configure(parser.parse_args(
                ['run', '--output', 'out', '--producer', 'producer', '--archive-rounds']))
        for other in ([], ['--ncg', '/ncg'], ['--mode', 'trend'],
                      ['--mode', 'trend', '--ncg', '/ncg', '--seed-ncg', '/ncg'],
                      ['--mode', 'trend', '--ncg', '/ncg', '--output-backend', 'mlf-ncg']):
            with self.assertRaises(ValueError):
                bench.backend_matrix.configure(parser.parse_args(base + other))

    def test_rotating_four_round_experiment(self):
        cross = bench.backend_matrix
        backend = {'A': audit.CPP, 'B': audit.DIRECT}
        samples = {cell: fixture(self.root / 'fixtures' / cell, backend[cell[0]], backend[cell[1]], 4)
                   for cell in cross.CELLS}
        report = deepcopy(samples['AA'])
        report['matrix'] = matrix.plan(False, 4)
        report['backend_matrix_requested'] = True
        data = report['backend_matrix'] = cross.plan(matrix, 4)
        data['direct_seed'] = samples['BA']['native_producer']
        data['archives'] = []
        observed = []

        def build(side, lane, label, cold, cell='AA'):
            i = len(observed) // 17
            row = samples[cell]['matrix']['rounds'][i]
            observed.append(f'{cell}.{side}.{lane}' if lane else 'ghc')
            (cold / 'emlf').write_text(label)
            return row['head'][lane] if lane else row['ghc']

        with mock.patch.object(matrix, 'smoke', return_value='a -> a'), redirect_stdout(io.StringIO()):
            cross.measure(bench, report, self.root / 'run', build, lambda: None)
        self.assertEqual(len(observed), 68)
        report.update(config_sha256='d' * 64, toolchain={'ghc': '/ghc'})
        report['head_producer'].update(receipt_sha256='a' * 64, emlf_sha256='b' * 64)
        for seed in (report['native_producer'], data['direct_seed']):
            seed['tools']['runner'] = {'sha256': 'c' * 64}
        other = deepcopy(report)
        other['timestamp_utc'] = '2026-12-12T18:00:00Z'
        with self.assertRaisesRegex(ValueError, 'cold directory'):
            audit_batches.compare(report, other)
        for cell, group in cross.cells(other).items():
            for row in group['rounds']:
                for run in list(row['head'].values()) + ([row['ghc']] if cell == 'AA' else []):
                    run['cold_dir'] = '/second' + run['cold_dir']
        comparison = audit_batches.compare(report, other)
        self.assertEqual(comparison['cold_builds'], 136)
        self.assertEqual(comparison['observations_per_cell'], 8)
        other['host']['node'] = 'different-host'
        with self.assertRaisesRegex(ValueError, 'identical'):
            audit_batches.compare(report, other)
        self.assertEqual(len(data['archives']), 4)
        self.assertEqual(len(list((self.root / 'run').glob('*.tar.gz'))), 4)
        self.assertFalse(list((self.root / 'run').rglob('emlf')))
        self.assertEqual(observed, sum(data['order'], []))
        self.assertEqual({row[1][:2] for row in data['order']}, set(cross.CELLS))
        evaluation = bench.evaluate_gate(report, CONFIG)
        self.assertTrue(evaluation['passed'], evaluation['failures'])
        result = bench.render_markdown_summary(report, CONFIG, evaluation)
        self.assertIn('B/B | native / fused', result)
        self.assertNotIn('n/a', next(line for line in result.splitlines() if 'B/B | native / fused' in line))
        bb = data['additional_cells']['BB']['rounds'][-1]['head']
        ba = data['additional_cells']['BA']['rounds'][-1]['head']
        for target, edits in [
                (data, dict(order=data['order'][::-1])),
                (data, dict(results={})),
                (data, dict(additional_cells={})),
                (data, dict(direct_seed=report['native_producer'])),
                (ba['hosted_split'], dict(cold_dir=bb['hosted_split']['cold_dir'])),
                (bb['native_fused'], dict(output_backend=audit.CPP)),
                (bb['native_split'], dict(fresh_groups=1))]:
            with self.subTest(keys=edits.keys()), mock.patch.dict(target, edits):
                self.assertFalse(bench.evaluate_gate(report, CONFIG)['passed'])


if __name__ == '__main__':
    unittest.main()
