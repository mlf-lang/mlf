"""Adversarial replay of both backend dimensions using offline command fixtures."""
from contextlib import redirect_stdout
from copy import deepcopy
import io
from itertools import product
from pathlib import Path
import tempfile
import tomllib
import unittest
from unittest import mock
import sys

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / 'shared'))
import manifest_toml

import benchmark as bench
import audit_batches
import dispatch
from test_matrix import CONFIG, example

audit = bench.arm64
matrix = bench.matrix
NCG = dict(path='/ncg', sha256='c' * 64)


def flags(backend):
    return {audit.LLVM: [], audit.CPP: ['--ncg', NCG['path']],
            audit.DIRECT: ['--backend=mlf-ncg']}[backend]


def objects(root, compiler, backend, programs, *, target='darwin-arm64', libraries=9):
    commands, units, libs = [], [], []
    cache = str(root) + '/cache'
    target_flags = audit.target_args(target)
    probe_flags = (['-mno-outline'] if target == 'darwin-arm64'
                   else ['-fno-plt', '-march=x86-64-v3'] if target == 'linux-x86_64' else [])
    runtime_flags = ['-fno-plt', '-march=x86-64-v3'] if target == 'linux-x86_64' else []

    def command(*args):
        commands.append(dict(argv=list(args), cwd=cache, exit_code=0))

    command('/clang', '-O2', '-std=c11', *runtime_flags, '-c', '/runtime', '-o', cache + '/runtime.o')
    for i in range(libraries + programs):
        key = f'{i:064x}'
        folder = cache + '/' + key
        lib = i < libraries
        obj = folder + ('/unit.o' if lib else '/program.o')
        kind = 'library-object' if lib else 'object'
        if backend == audit.DIRECT:
            command(compiler, 'build', '--emit', kind, '--object', obj, *target_flags,
                    folder + '/crate.spec', '-o', folder + '/unit')
            units.append(dict(key=key, backend=backend, crate_id=f'crate-{i}', kind=kind,
                              codegen=dict(audit.OBJECT_FORMATS[target]),
                              runtime_abi='abi', export_abi='export', data_layout='layout',
                              exports_sha256=key, imports_sha256=key, constructor_tags_sha256=key,
                              emitted_path=obj, object=dict(path=obj, sha256=key)))
        else:
            tool = (['/ncg'] if backend == audit.CPP else
                    ['/clang', '-O2', '-Wno-override-module', '-c', *probe_flags])
            command(*tool, folder + ('/library.ll' if lib else '/program.ll'), '-o', obj)
        if lib:
            libs.append(obj)
        else:
            command('/clang', '-O2', obj, *libs, cache + '/runtime.o', '-o', folder + '/program')
    if backend == audit.DIRECT:
        digest = ('b' if compiler.endswith('-mlf-ncg/emlf')
                  else {'/emlf': 'e', '/hosted': '1'}.get(compiler, 'a')) * 64
        probe = dict(exit_code=0, argv=['/clang', '-O2', '-Wno-override-module', *probe_flags,
                     '-S', '-emit-llvm', '-x', 'c', '/native-target.c', '-o', '-'],
                     stdout='/native-target.txt', stderr='/native-target.err')
        return dict(commands=commands, cache=cache, units=units, probes=[probe],
                    producer=dict(path=compiler, sha256=digest))
    report = dict(commands=commands, toolchain={'ncg': NCG if backend == audit.CPP else None})
    return matrix.object_actions(report, report['toolchain']['ncg'], '/clang', programs, libraries=libraries)


def _populate_side(report, side, seed, output, target, cpu_pinned):
    hosted = report[side + '_producer']
    native = report['native_producer' if side == 'head' else 'base_native_producer']
    tool = NCG if output == audit.CPP else None
    hosted.update(path='/ghc', emlf_rts='/hosted', runtime_object='/runtime.o', output_backend=output, ncg=tool)
    native.update(hosted_compiler='/emlf', clang='/clang', ncg=tool, output_backend=output,
                  seed_ncg=NCG if seed == audit.CPP else None, seed_backend=seed,
                  seed_object_actions=objects('/seed-' + side + '-' + seed, '/emlf', seed, 2, target=target),
                  setup_measurement=dict(argv=['build', *flags(seed)]))
    if seed == audit.DIRECT:
        native['setup_measurement']['argv'] = [
            '/python', '-B', '/repo/tools/shared/build_native_seed.py', '/seed-' + side + '-' + seed,
            '--ghc-build-dir', '/ghc', '--backend=mlf-ncg']
    native['input_sha256']['/ncg'] = NCG['sha256']
    native['input_sha256']['/emlf'] = 'e' * 64
    native['tools']['mlfpkg'] = dict(path='/seed-' + side + '-' + seed + '/mlfpkg', sha256='d' * 64)
    native['input_sha256'].update({'/ghc/bin/mlfpkg': 'e' * 64,
                                   '/seed-' + side + '-' + seed + '/mlfpkg': 'd' * 64})
    native['tools']['emlf'].update(path='/seed-' + side + '-' + seed + '/emlf',
                                   sha256=('b' if seed == audit.DIRECT else 'a') * 64)
    target_flags = audit.target_args(target)
    for row in report['matrix']['rounds']:
        row['ghc']['cpu_pinned'] = cpu_pinned
        for lane, run in row[side].items():
            if lane.startswith('native'):
                compiler = native['tools']['emlf']['path']
                run['producer_sha256'] = native['tools']['emlf']['sha256']
            else:
                compiler = hosted['emlf_rts']
            pins = {compiler: run['producer_sha256'], '/runtime.o': '3' * 64, '/ncg': NCG['sha256']}
            run.update(cpu_pinned=cpu_pinned, output_backend=output, ncg=tool, producer_path=compiler,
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
                actions = run['object_actions'] = objects(d, compiler, output, 1, target=target)
                if output == audit.DIRECT:
                    timeout = (CONFIG['native']['wall_limit_seconds'] if lane == 'native_split'
                               else CONFIG['gate']['wall_limit_seconds_per_leg'])
                    stages[0]['argv'] = [manager, '--manifest', d + '/source/mlf.toml',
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
                stage = ['object', '--object', obj, *target_flags]
            else:
                ll = artifacts['program_ll']['path'] = d + '/program.ll'
                stage = ['llvm']
                codegen = ['/ncg'] if tool else ['/clang', '-O2', '-Wno-override-module', '-c']
                stages[1]['argv'] = [*codegen, ll, '-o', obj]
            stages[0]['argv'] = [compiler, 'build', '--emit', *stage, '--steps', d + '/build.plan',
                                 d + '/crate.spec', '-o', d + '/unit']
            stages[-1]['argv'] = ['/clang', '-O2', obj, '/runtime.o', '-o', d + '/emlf']


def fixture(root, seed, output, repeats=1, *, os_name='darwin', machine='arm64', compare=False):
    report = example(root, compare=compare, repeats=repeats)
    cpu_pinned = None if os_name == 'darwin' else 0
    scheduling = 'system' if os_name == 'darwin' else 'linux-affinity'
    report['host'].update(os=os_name, machine=machine, scheduling=scheduling, cpu_pinned=cpu_pinned)
    target = audit.host_target(os_name, machine) or 'darwin-arm64'
    if compare:
        _populate_side(report, 'base', audit.LLVM, audit.LLVM, target, cpu_pinned)
    _populate_side(report, 'head', seed, output, target, cpu_pinned)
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

    def test_linux_matrix_replay_compare_and_guards(self):
        for machine in ('x86_64', 'aarch64'):
            for seed, output in product((audit.LLVM, audit.DIRECT), repeat=2):
                with self.subTest(machine=machine, seed=seed, output=output):
                    report = fixture(self.root / machine / seed / output, seed, output,
                                     os_name='linux', machine=machine)
                    matrix.validate(bench, report, CONFIG)
            with self.subTest(machine=machine, mode='compare'):
                report = fixture(self.root / machine / 'compare', audit.DIRECT, audit.DIRECT,
                                 os_name='linux', machine=machine, compare=True)
                matrix.validate(bench, report, CONFIG)

            # Missing --target must fail replay on Linux for fused, split, and seed commands.
            report = fixture(self.root / machine / 'missing-target', audit.DIRECT, audit.DIRECT,
                             os_name='linux', machine=machine)
            fused = report['matrix']['rounds'][0]['head']['hosted_fused']
            bad_fused = deepcopy(fused['stages'][0]['argv'])
            idx = bad_fused.index('--target')
            del bad_fused[idx:idx + 2]
            with mock.patch.dict(fused['stages'][0], argv=bad_fused), self.assertRaises(ValueError):
                matrix.validate(bench, report, CONFIG)
            split_trace = report['matrix']['rounds'][0]['head']['native_split']['object_actions']
            bad_split_cmds = deepcopy(split_trace['commands'])
            idx = bad_split_cmds[1]['argv'].index('--target')
            del bad_split_cmds[1]['argv'][idx:idx + 2]
            with mock.patch.dict(split_trace, commands=bad_split_cmds), self.assertRaises(ValueError):
                matrix.validate(bench, report, CONFIG)
            seed_trace = report['native_producer']['seed_object_actions']
            bad_seed_cmds = deepcopy(seed_trace['commands'])
            idx = bad_seed_cmds[1]['argv'].index('--target')
            del bad_seed_cmds[1]['argv'][idx:idx + 2]
            with mock.patch.dict(seed_trace, commands=bad_seed_cmds), self.assertRaises(ValueError):
                matrix.validate(bench, report, CONFIG)

            # cpp-ncg is rejected on Linux during matrix replay.
            for seed, output in ((audit.CPP, audit.LLVM), (audit.LLVM, audit.CPP)):
                cpp_report = fixture(self.root / machine / f'cpp-{seed}-{output}', seed, output,
                                     os_name='linux', machine=machine)
                with self.subTest(machine=machine, seed=seed, output=output), self.assertRaises(ValueError):
                    matrix.validate(bench, cpp_report, CONFIG)

        # Unsupported host is rejected on replay and in cmd_run.
        bad_host = fixture(self.root / 'riscv', audit.DIRECT, audit.DIRECT,
                           os_name='linux', machine='riscv64')
        with self.assertRaisesRegex(ValueError, 'supported direct target'):
            matrix.validate(bench, bad_host, CONFIG)

        parser = bench.build_parser()
        with (mock.patch.object(bench, 'darwin_arm64', return_value=False),
              mock.patch.object(bench, 'direct_ncg_target', return_value='linux-x86_64')):
            for extra in (['--full-matrix', '--ncg', '/ncg'],
                          ['--full-matrix', '--seed-ncg', '/ncg']):
                args = parser.parse_args(['run', '--output', 'out', '--producer', 'p', *extra])
                with self.subTest(extra=extra), self.assertRaisesRegex(ValueError, 'cpp-ncg'):
                    bench.cmd_run(args)
            for extra in (['--output-backend', 'mlf-ncg'], ['--seed-backend', 'mlf-ncg']):
                args = parser.parse_args(['run', '--output', 'out', '--producer', 'p', *extra])
                with self.subTest(extra=extra), self.assertRaisesRegex(ValueError, 'full matrix'):
                    bench.cmd_run(args)
        with (mock.patch.object(bench, 'darwin_arm64', return_value=False),
              mock.patch.object(bench, 'direct_ncg_target', return_value=None)):
            args = parser.parse_args(['run', '--full-matrix', '--output', 'out', '--producer', 'p',
                                      '--seed-backend', 'llvm', '--output-backend', 'mlf-ncg'])
            with self.assertRaisesRegex(ValueError, 'supported-target full matrix'):
                bench.cmd_run(args)
        # P2-3: explicit dual-axis requirement when any non-LLVM axis is requested.
        with (mock.patch.object(bench, 'darwin_arm64', return_value=False),
              mock.patch.object(bench, 'direct_ncg_target', return_value='linux-x86_64')):
            for extra in (['--full-matrix', '--output-backend', 'mlf-ncg'],
                          ['--full-matrix', '--seed-backend', 'mlf-ncg']):
                args = parser.parse_args(['run', '--output', 'out', '--producer', 'p', *extra])
                with self.subTest(single_axis=extra), self.assertRaisesRegex(ValueError, 'both seed and output'):
                    bench.cmd_run(args)
            for extra in (['--full-matrix', '--seed-backend', 'llvm', '--output-backend', 'mlf-ncg'],
                          ['--full-matrix', '--seed-backend', 'mlf-ncg', '--output-backend', 'llvm'],
                          ['--full-matrix', '--seed-backend', 'mlf-ncg', '--output-backend', 'mlf-ncg']):
                args = parser.parse_args(['run', '--output', 'out', '--producer', str(self.root), *extra])
                with (self.subTest(both_axes=extra),
                      mock.patch.object(bench, 'ensure_cold_directory', side_effect=RuntimeError('past-cli-guard'))):
                    with self.assertRaisesRegex(RuntimeError, 'past-cli-guard'):
                        bench.cmd_run(args)
        with (mock.patch.object(bench, 'darwin_arm64', return_value=True),
              mock.patch.object(bench, 'direct_ncg_target', return_value='darwin-arm64')):
            args = parser.parse_args(['run', '--full-matrix', '--output', 'out', '--producer', 'p',
                                      '--ncg', '/ncg'])
            with self.assertRaisesRegex(ValueError, 'both seed and output'):
                bench.cmd_run(args)

    def test_dispatch_accepts_linux_llvm_and_rejects_ncg_or_darwin(self):
        linux_llvm = fixture(self.root / 'dispatch-ok', audit.LLVM, audit.LLVM,
                             os_name='linux', machine='x86_64')
        data = dispatch.payload(linux_llvm, linux_llvm['head_sha'], '42')
        self.assertIn('"event_type":"mlf-main-push"', data)

        for name, factory in [
                ('mlf-ncg-output', lambda: fixture(self.root / 'd-out', audit.LLVM, audit.DIRECT,
                                                   os_name='linux', machine='x86_64')),
                ('mlf-ncg-seed', lambda: fixture(self.root / 'd-seed', audit.DIRECT, audit.LLVM,
                                                 os_name='linux', machine='x86_64')),
                ('cpp-ncg-output', lambda: fixture(self.root / 'd-cpp', audit.LLVM, audit.CPP,
                                                   os_name='darwin', machine='arm64')),
                ('darwin-llvm', lambda: fixture(self.root / 'd-mac', audit.LLVM, audit.LLVM,
                                                os_name='darwin', machine='arm64'))]:
            with self.subTest(name=name), self.assertRaises(ValueError):
                bad = factory()
                dispatch.payload(bad, bad['head_sha'], '42')

        for patch in [
                lambda r: r.update(backend_matrix_requested=True),
                lambda r: r.update(backend_matrix={}),
                lambda r: r['host'].update(os='darwin'),
                lambda r: r['host'].pop('os'),
                lambda r: r['head_producer'].update(output_backend=audit.DIRECT),
                lambda r: r['head_producer'].update(ncg=NCG),
                lambda r: r['native_producer'].update(seed_backend=audit.DIRECT),
                lambda r: r['native_producer'].update(seed_ncg=NCG),
                lambda r: r['native_producer'].update(output_backend=audit.CPP),
                lambda r: r['matrix']['rounds'][0]['head']['native_split'].update(output_backend=audit.DIRECT),
                lambda r: r['matrix']['rounds'][0]['head']['hosted_fused'].update(ncg=NCG)]:
            bad = deepcopy(linux_llvm)
            patch(bad)
            with self.subTest(bad=patch), self.assertRaises(ValueError):
                dispatch.payload(bad, bad['head_sha'], '42')

        # P1-5 negative controls: stripped/relabeled seed_backend with direct argv/objects,
        # relabeled output_backend with direct argv/objects, and Darwin with host.os deleted.
        direct_seed = fixture(self.root / 'd-seed-relabel', audit.DIRECT, audit.LLVM,
                              os_name='linux', machine='x86_64')
        deleted_seed = deepcopy(direct_seed)
        del deleted_seed['native_producer']['seed_backend']
        with self.assertRaises(ValueError):
            dispatch.payload(deleted_seed, deleted_seed['head_sha'], '42')
        relabeled_seed = deepcopy(direct_seed)
        relabeled_seed['native_producer']['seed_backend'] = audit.LLVM
        with self.assertRaises(ValueError):
            dispatch.payload(relabeled_seed, relabeled_seed['head_sha'], '42')

        direct_out = fixture(self.root / 'd-out-relabel', audit.LLVM, audit.DIRECT,
                             os_name='linux', machine='x86_64')
        relabeled_out = deepcopy(direct_out)
        relabeled_out['head_producer']['output_backend'] = audit.LLVM
        relabeled_out['native_producer']['output_backend'] = audit.LLVM
        for run in relabeled_out['matrix']['rounds'][0]['head'].values():
            run['output_backend'] = audit.LLVM
        with self.assertRaises(ValueError):
            dispatch.payload(relabeled_out, relabeled_out['head_sha'], '42')

        # P1-C negative control: replacing ONLY native_fused (or hosted_fused) stages[0].argv
        # with a direct --emit object command must be rejected by both matrix.validate and dispatch.payload.
        for lane in ('native_fused', 'hosted_fused'):
            bad_argv = deepcopy(linux_llvm)
            run = bad_argv['matrix']['rounds'][0]['head'][lane]
            cold = run['cold_dir']
            bad_argv['matrix']['rounds'][0]['head'][lane]['stages'][0]['argv'] = [
                run['producer_path'], 'build', '--emit', 'object',
                '--object', cold + '/program.o', '--target', 'x86_64-unknown-linux-gnu',
                '--steps', cold + '/build.plan', cold + '/crate.spec', '-o', cold + '/unit',
            ]
            with self.subTest(tampered_lane=lane):
                with self.assertRaises(ValueError):
                    matrix.validate(bench, bad_argv, CONFIG)
                with self.assertRaises(ValueError):
                    dispatch.payload(bad_argv, bad_argv['head_sha'], '42')

        # P2-B negative control: synchronized tampering of codegen metadata across all rows fails.
        for field, value in (('cpu', 'generic'), ('layout', 'elf64'), ('codegen_id', 'test')):
            bad_cg = fixture(self.root / f'cg-{field}', audit.DIRECT, audit.DIRECT,
                             os_name='linux', machine='x86_64')
            for row in bad_cg['native_producer']['seed_object_actions']['units']:
                row['codegen'][field] = value
            with self.subTest(bad_codegen=field), self.assertRaises(ValueError):
                matrix.validate(bench, bad_cg, CONFIG)

        # P2 from #432 r3: deleting head_producer.output_backend from a modern report
        # must raise ValueError cleanly (never UnboundLocalError).
        missing_hosted_backend = deepcopy(linux_llvm)
        del missing_hosted_backend['head_producer']['output_backend']
        with self.assertRaisesRegex(ValueError, 'lacks seed/output provenance'):
            matrix.validate(bench, missing_hosted_backend, CONFIG)
        with self.assertRaisesRegex(ValueError, 'lacks seed/output provenance'):
            dispatch.payload(missing_hosted_backend, missing_hosted_backend['head_sha'], '42')

        darwin_missing_os = fixture(self.root / 'd-mac-no-os', audit.LLVM, audit.LLVM,
                                    os_name='darwin', machine='arm64')
        del darwin_missing_os['host']['os']
        with self.assertRaises(ValueError):
            dispatch.payload(darwin_missing_os, darwin_missing_os['head_sha'], '42')

    def test_dispatch_mlf_ncg_dual_series_and_strict_isolation(self):
        import json

        def ncg_report(name='ncg-ok', *, os_name='linux', machine='x86_64',
                       seed=audit.DIRECT, output=audit.DIRECT):
            report = fixture(self.root / name, seed, output, os_name=os_name, machine=machine)
            cohort = report['matrix']['rounds'][0]
            cohort['ghc']['stages'][0]['name'] = 'ghc-o2-cold'
            report['cold_build_a_ghc'] = cohort['ghc']
            for lane, stage_name in (('hosted_split', 'hosted-cold-build'),
                                     ('native_split', 'native-cold-build')):
                cohort['head'][lane]['stages'][0]['name'] = stage_name
            report['cold_build_head_hosted_mlf'] = cohort['head']['hosted_fused']
            report['cold_build_head_native_mlf'] = cohort['head']['native_split']
            return report

        good = ncg_report('ncg-dispatch-ok')
        # Strict cross-series isolation: mlf-ncg report MUST NEVER dispatch to mlf-main-push.
        with self.assertRaises(ValueError):
            dispatch.payload(good, good['head_sha'], '9001')
        with self.assertRaises(ValueError):
            dispatch.payload(good, good['head_sha'], '9001', backend=audit.LLVM)

        raw = dispatch.payload(good, good['head_sha'], '9001', backend=audit.DIRECT)
        self.assertLess(len(raw.encode()), 65535)
        self.assertNotIn(str(self.root), raw)
        self.assertNotIn('argv', raw)
        envelope = json.loads(raw)
        self.assertEqual(envelope['event_type'], 'mlf-main-push-ncg')
        self.assertEqual(envelope['client_payload']['sha'], good['head_sha'])
        self.assertEqual(envelope['client_payload']['run_id'], '9001')
        compact = envelope['client_payload']['report']
        self.assertEqual(compact['seed_backend'], audit.DIRECT)
        self.assertEqual(compact['output_backend'], audit.DIRECT)
        self.assertEqual(compact['host'], {'os': 'linux', 'machine': 'x86_64',
                                           'scheduling': 'linux-affinity', 'cpu_pinned': 0})
        self.assertNotIn('cpu_model', compact['host'])
        self.assertEqual(compact['head_producer']['output_backend'], audit.DIRECT)
        self.assertEqual(compact['native_producer']['seed_backend'], audit.DIRECT)
        self.assertEqual(compact['native_producer']['output_backend'], audit.DIRECT)
        self.assertEqual(compact['split_projection'], CONFIG['split_projection'])
        row, = compact['matrix']['rounds']
        self.assertEqual(compact['cold_build_a_ghc'], row['ghc'])
        self.assertNotIn('output_backend', row['ghc'])
        self.assertEqual(row['ghc']['stages'][0]['name'], 'ghc-o2-cold')
        self.assertEqual(compact['cold_build_head_hosted_mlf'], row['head']['hosted_fused'])
        self.assertEqual(compact['cold_build_head_native_mlf'], row['head']['native_split'])
        for lane, run in row['head'].items():
            self.assertEqual(run['output_backend'], audit.DIRECT)
            if lane.endswith('_fused'):
                self.assertEqual([s['name'].rsplit(':', 1)[-1] for s in run['stages']],
                                 ['source-to-object', 'native-link'])
                self.assertIn('program_o', run['artifacts'])
                self.assertNotIn('program_ll', run['artifacts'])
                self.assertNotIn('llvm', run['artifacts'])
                self.assertNotIn('objects', run['artifacts'])
            else:
                expected_stage = 'hosted-cold-build' if lane == 'hosted_split' else 'native-cold-build'
                self.assertEqual([s['name'] for s in run['stages']], [expected_stage])
                self.assertEqual(run['artifacts']['objects']['count'], CONFIG['frozen_source']['crate_count'])
                self.assertNotIn('llvm', run['artifacts'])
                self.assertNotIn('program_ll', run['artifacts'])

        # CLI --backend=mlf-ncg and --backend=llvm routing.
        report_path = self.root / 'ncg-report.json'
        report_path.write_text(json.dumps(good), encoding='utf-8')
        buf = io.StringIO()
        with redirect_stdout(buf):
            rc = dispatch.main(['--backend', 'mlf-ncg', '--report', str(report_path),
                                '--sha', good['head_sha'], '--run-id', '9001'])
        self.assertEqual(rc, 0)
        self.assertEqual(json.loads(buf.getvalue()), envelope)
        with self.assertRaises(ValueError):
            dispatch.main(['--backend', 'llvm', '--report', str(report_path),
                           '--sha', good['head_sha'], '--run-id', '9001'])

        # Reject LLVM / mixed / Darwin / aarch64 / unsupported backend on mlf-main-push-ncg.
        for name, factory in [
                ('pure-llvm', lambda: ncg_report('ncg-bad-llvm', seed=audit.LLVM, output=audit.LLVM)),
                ('mixed-seed', lambda: ncg_report('ncg-bad-seed', seed=audit.LLVM, output=audit.DIRECT)),
                ('mixed-out', lambda: ncg_report('ncg-bad-out', seed=audit.DIRECT, output=audit.LLVM)),
                ('darwin-arm64', lambda: ncg_report('ncg-bad-mac', os_name='darwin', machine='arm64')),
                ('linux-aarch64', lambda: ncg_report('ncg-bad-arm', os_name='linux', machine='aarch64'))]:
            with self.subTest(rejected=name), self.assertRaises(ValueError):
                bad = factory()
                dispatch.payload(bad, bad['head_sha'], '9001', backend=audit.DIRECT)

        # Reject invalid backend selector, bad SHA (including matched malformed head_sha),
        # bad run_id, error/base_sha/type mutations, and cross-backend LLVM single-field conflicts.
        with self.assertRaises(ValueError):
            dispatch.payload(good, good['head_sha'], '9001', backend='cpp-ncg')
        for bad_run_id in ('', '0', '-5', 'abc', True):
            with self.subTest(bad_run_id=bad_run_id), self.assertRaises(ValueError):
                dispatch.payload(good, good['head_sha'], bad_run_id, backend=audit.DIRECT)
        for label, mutator in [
                ('cpu_model', lambda r: r['host'].update(cpu_model='AMD EPYC')),
                ('missing_os', lambda r: r['host'].pop('os')),
                ('missing_machine', lambda r: r['host'].pop('machine')),
                ('missing_scheduling', lambda r: r['host'].pop('scheduling')),
                ('ghc_stage', lambda r: r['matrix']['rounds'][0]['ghc']['stages'][0].update(name='ghc')),
                ('ghc_backend', lambda r: r['matrix']['rounds'][0]['ghc'].update(output_backend=audit.DIRECT)),
                ('split_stage', lambda r: r['matrix']['rounds'][0]['head']['hosted_split']['stages'][0].update(name='cold-d-head')),
                ('objects_count', lambda r: r['matrix']['rounds'][0]['head']['native_split']['artifacts']['objects'].update(count=9)),
                ('fused_program_ll', lambda r: r['matrix']['rounds'][0]['head']['hosted_fused']['artifacts'].update(program_ll={'bytes': 10})),
                ('split_llvm', lambda r: r['matrix']['rounds'][0]['head']['native_split']['artifacts'].update(llvm={'bytes': 10, 'count': 10})),
                ('top_backend_llvm', lambda r: r.update(backend=audit.LLVM)),
                ('bad_ghc_version', lambda r: r['head_producer'].update(ghc_version='9.12.2')),
                ('bad_schema', lambda r: r.update(schema='frozen-build-report-v0')),
                ('non_empty_error', lambda r: r.update(error='post-step failure')),
                ('passed_string_false', lambda r: r['evaluation'].update(passed='false')),
                ('complete_string_true', lambda r: r.update(complete='true')),
                ('non_none_base_sha', lambda r: r.update(base_sha='a' * 40))]:
            bad = deepcopy(good)
            mutator(bad)
            with self.subTest(ncg_mutation=label), self.assertRaises(ValueError):
                dispatch.payload(bad, bad['head_sha'], '9001', backend=audit.DIRECT)

        # Matched malformed SHA must be rejected even when report['head_sha'] == sha.
        for target_be, sample in ((audit.LLVM, ncg_report('bad-sha-llvm', seed=audit.LLVM, output=audit.LLVM)),
                                  (audit.DIRECT, deepcopy(good))):
            bad_sha = 'not-a-40-char-hex-sha'
            sample['head_sha'] = bad_sha
            with self.subTest(malformed_sha_backend=target_be), self.assertRaises(ValueError):
                dispatch.payload(sample, bad_sha, '9001', backend=target_be)

        # P1-1 + P2-3: LLVM dispatch accepts legal program_o + program_ll coexistence,
        # and rejects contradictory single-field backend annotations, error/base_sha/string bools.
        llvm_good = ncg_report('llvm-dispatch-ok', seed=audit.LLVM, output=audit.LLVM)
        llvm_payload = json.loads(dispatch.payload(llvm_good, llvm_good['head_sha'], '9002', backend=audit.LLVM))
        self.assertEqual(llvm_payload['event_type'], 'mlf-main-push')
        hosted_arts = llvm_payload['client_payload']['report']['matrix']['rounds'][0]['head']['hosted_fused']['artifacts']
        self.assertIn('program_ll', hosted_arts)
        self.assertIn('program_o', hosted_arts)
        for label, mutator in [
                ('top_seed_backend_ncg', lambda r: r.update(seed_backend=audit.DIRECT)),
                ('top_backend_ncg', lambda r: r.update(backend=audit.DIRECT)),
                ('top_ncg_tool', lambda r: r.update(ncg=NCG)),
                ('native_fused_backend_ncg', lambda r: r['matrix']['rounds'][0]['head']['native_fused'].update(backend=audit.DIRECT)),
                ('ghc_backend_ncg', lambda r: r['matrix']['rounds'][0]['ghc'].update(output_backend=audit.DIRECT)),
                ('bad_schema', lambda r: r.update(schema='frozen-build-report-v0')),
                ('non_empty_error', lambda r: r.update(error='post-step failure')),
                ('passed_string_false', lambda r: r['evaluation'].update(passed='false')),
                ('complete_string_true', lambda r: r.update(complete='true')),
                ('non_none_base_sha', lambda r: r.update(base_sha='a' * 40))]:
            bad = deepcopy(llvm_good)
            mutator(bad)
            with self.subTest(llvm_mutation=label), self.assertRaises(ValueError):
                dispatch.payload(bad, bad['head_sha'], '9002', backend=audit.LLVM)

    def test_native_linux_x86_64_forwards_target_to_pack_trace(self):
        import json
        import struct
        import native as native_mod
        head = 'a' * 40
        repo = (self.root / 'repo').resolve()
        (repo / 'runtime').mkdir(parents=True)
        runtime_file = repo / 'runtime/mlf_runtime.c'
        runtime_file.write_text('int x;\n')
        (repo / 'tools/shared').mkdir(parents=True)
        (repo / 'tools/shared/build_native_seed.py').write_text('# stub\n')
        (repo / 'tools/shared/arm64_audit.py').write_text('# stub\n')
        (repo / 'libraries/lib-0').mkdir(parents=True)
        manifest_toml.write(repo / 'libraries/lib-0/mlf.toml', {
            'format': 1, 'name': 'lib-0', 'version': '0.3.0',
            'dependencies': {}, 'library': {'modules': {}},
        })
        manifest_toml.write(repo / 'mlf.toml', {
            'format': 1, 'name': 'stub', 'version': '0.3.0',
            'dependencies': {'lib-0': {'path': 'libraries/lib-0'}},
            'executables': {
                'emlf': {'dependencies': ['lib-0']},
                'mlfpkg': {'dependencies': ['lib-0']},
            },
        })
        producer = (self.root / 'producer').resolve()
        (producer / 'bin').mkdir(parents=True)
        for rel in ('receipt.json', 'bin/emlf', 'bin/mlfpkg'):
            (producer / rel).write_text(rel)
        clang = (self.root / 'clang').resolve()
        clang.write_text('# clang\n')
        compiler_path = str((producer / 'bin/emlf').resolve())
        clang_path = str(clang.resolve())
        runtime_path = str(runtime_file.resolve())
        compiler_sha = bench.sha256_file(producer / 'bin/emlf')

        strtab = b'\x00.text\x00.symtab\x00.shstrtab\x00'
        elf_x64 = (
            struct.pack('<16sHHIQQQIHHHHHH', b'\x7fELF\x02\x01\x01' + bytes(9),
                        1, 62, 1, 0, 0, 128, 0, 64, 0, 0, 64, 4, 3)
            + b'\x00' * 4 + bytes(4) + bytes(24) + strtab + bytes(7)
            + bytes(64)
            + struct.pack('<IIQQQQIIQQ', 1, 1, 6, 0, 64, 4, 0, 0, 4, 0)
            + struct.pack('<IIQQQQIIQQ', 7, 2, 0, 0, 72, 24, 3, 1, 8, 24)
            + struct.pack('<IIQQQQIIQQ', 15, 3, 0, 0, 96, len(strtab), 0, 0, 1, 0)
        )

        def build_real_report(cache_dir: Path, programs: int, *, system='Linux', machine='x86_64'):
            cache_dir.mkdir(parents=True, exist_ok=True)
            cache = cache_dir.resolve()
            source = cache / 'native-target.c'
            source.write_bytes(b'')
            probe = {
                'argv': [clang_path, '-O2', '-Wno-override-module', '-fno-plt', '-march=x86-64-v3',
                         '-S', '-emit-llvm', '-x', 'c', str(source), '-o', '-'],
                'cwd': str(cache),
                'exit_code': 0,
                'stdout': str(source.with_suffix('.txt')),
                'stderr': str(source.with_suffix('.err')),
            }
            units = []
            commands = []
            lib_key = '1' * 64
            lib_dir = cache / lib_key
            lib_dir.mkdir(exist_ok=True)
            lib_obj = lib_dir / 'unit.o'
            lib_obj.write_bytes(elf_x64)
            lib_meta = audit.object_file(lib_obj, target='linux-x86_64')
            commands.append({
                'argv': [compiler_path, 'build', '--emit', 'library-object', '--object', str(lib_obj),
                         '--target', 'x86_64-unknown-linux-gnu', str(lib_dir / 'crate.spec'), '-o', str(lib_dir / 'unit')],
                'cwd': str(cache),
                'exit_code': 0,
            })
            units.append({
                'backend': audit.DIRECT, 'cached': False, 'crate_id': 'lib-0', 'kind': 'library-object',
                'key': lib_key, 'object': lib_meta, 'emitted_path': str(lib_obj),
                'producer': {'path': compiler_path, 'sha256': compiler_sha},
                'codegen': dict(audit.OBJECT_FORMATS['linux-x86_64']),
                'runtime_abi': 'abi', 'export_abi': 'export', 'data_layout': 'layout',
                'exports_sha256': lib_key, 'imports_sha256': lib_key, 'constructor_tags_sha256': lib_key,
            })
            commands.append({
                'argv': [clang_path, '-O2', '-std=c11', '-fno-plt', '-march=x86-64-v3',
                         '-c', runtime_path, '-o', str(cache / 'runtime.o')],
                'cwd': str(cache),
                'exit_code': 0,
            })
            for idx in range(programs):
                key = f'{idx + 2}' * 64
                pdir = cache / key
                pdir.mkdir(exist_ok=True)
                pobj = pdir / 'program.o'
                pobj.write_bytes(elf_x64)
                pmeta = audit.object_file(pobj, target='linux-x86_64')
                commands.append({
                    'argv': [compiler_path, 'build', '--emit', 'object', '--object', str(pobj),
                             '--target', 'x86_64-unknown-linux-gnu', str(pdir / 'crate.spec'), '-o', str(pdir / 'unit')],
                    'cwd': str(cache),
                    'exit_code': 0,
                })
                commands.append({
                    'argv': [clang_path, '-O2', str(lib_obj), str(pobj), str(cache / 'runtime.o'),
                             '-lm', '-lpthread', '-ldl', '-o', str(cache / f'bin-{idx}')],
                    'cwd': str(cache),
                    'exit_code': 0,
                })
                units.append({
                    'backend': audit.DIRECT, 'cached': False, 'crate_id': f'prog-{idx}', 'kind': 'object',
                    'key': key, 'object': pmeta, 'emitted_path': str(pobj),
                    'producer': {'path': compiler_path, 'sha256': compiler_sha},
                    'codegen': dict(audit.OBJECT_FORMATS['linux-x86_64']),
                    'runtime_abi': 'abi', 'export_abi': 'export', 'data_layout': 'layout',
                    'exports_sha256': key, 'imports_sha256': key, 'constructor_tags_sha256': key,
                    'queries': {'backend': audit.DIRECT, 'cache_source': 'retained-root',
                                'object_sha256': pmeta['sha256'], 'input_reused': False,
                                'optimized_reused': False, 'outer_cached': False},
                })
            return {
                'complete': True,
                'cache_directory': str(cache),
                'toolchain': {
                    'backend': audit.DIRECT, 'ncg': None,
                    'compiler': {'path': compiler_path, 'sha256': compiler_sha},
                    'clang': {'path': clang_path},
                    'runtime-path': runtime_path,
                    'system': system, 'machine': machine,
                },
                'probes': [probe],
                'scheduler': [{'jobs': [{'kind': 'library'}]}],
                'codegen': units,
                'commands': commands,
            }

        cfg = deepcopy(CONFIG)
        cfg['frozen_source']['crate_count'] = 2
        setup_dir = self.root / 'setup'
        seed_bin = setup_dir / 'seed/bin'
        seed_cache = setup_dir / 'seed/cache'
        stage_report = setup_dir / 'seed/build-report.json'
        receipt_path = setup_dir / 'seed/bootstrap.json'

        def make_fake_run_seed(system='Linux', machine='x86_64'):
            def fake_run_seed(_bench, _label, _argv, **_kwargs):
                seed_bin.mkdir(parents=True, exist_ok=True)
                for name in ('emlf', 'mlfpkg', 'mlf-build-runner'):
                    (seed_bin / name).write_text(name)
                real_rep = build_real_report(seed_cache, programs=2, system=system, machine=machine)
                stage_report.write_text(json.dumps(real_rep))
                # Record trace using linux-x86_64 directly so the mismatched report still reaches
                # native.prepare_native_producer's unmocked pack_trace(..., target=target) guard.
                trace = (audit.pack_trace(real_rep, compiler_path, clang_path, runtime_path,
                                          libraries=1, programs=2, target='linux-x86_64')
                         if (system, machine) == ('Linux', 'x86_64') else {})
                receipt_path.write_text(json.dumps({
                    'complete': True,
                    'source': head,
                    'backend': audit.DIRECT,
                    'route': 'ghc-to-native',
                    'ncg': None,
                    'object_trace': trace,
                    'stage0': {'receipt': {'sha256': bench.sha256_file(producer / 'receipt.json')}},
                    'stage1': {
                        'identity': native_mod.NATIVE_IDENTITY,
                        'tools': {n: {'sha256': bench.sha256_file(seed_bin / n)} for n in ('emlf', 'mlfpkg')},
                        'runner': {'sha256': bench.sha256_file(seed_bin / 'mlf-build-runner')},
                        'report': {'path': str(stage_report), 'sha256': bench.sha256_file(stage_report)},
                    },
                }))
                return {'wall_seconds': 1.0}
            return fake_run_seed

        with (mock.patch.object(bench, 'darwin_arm64', return_value=False),
              mock.patch.object(bench, 'direct_ncg_target', return_value='linux-x86_64'),
              mock.patch.object(bench, 'supported_native_cpu', return_value=True),
              mock.patch.object(bench, 'git_output', return_value=head),
              mock.patch.object(native_mod, '_run', side_effect=make_fake_run_seed())):
            res = native_mod.prepare_native_producer(
                bench, repo, producer, setup_dir, clang, cfg, 0,
                seed_backend=audit.DIRECT, output_backend=audit.DIRECT)
        self.assertEqual(len(res['seed_object_actions']['units']), 3)
        self.assertEqual(res['seed_library_count'], 1)
        self.assertEqual(res['seed_object_actions'], json.loads(receipt_path.read_text())['object_trace'])

        # Negative mismatch: report toolchain claims Darwin/arm64 or Linux/aarch64 on linux-x86_64 host.
        for idx, (bad_sys, bad_mach) in enumerate([('Darwin', 'arm64'), ('Linux', 'aarch64')]):
            bad_setup = self.root / f'setup-bad-{idx}'
            bad_bin = bad_setup / 'seed/bin'
            bad_cache = bad_setup / 'seed/cache'
            bad_report = bad_setup / 'seed/build-report.json'
            bad_receipt = bad_setup / 'seed/bootstrap.json'

            def make_bad_seed(sys_name, mach_name, sbin, scache, srep, srec):
                def _run(_bench, _label, _argv, **_kwargs):
                    sbin.mkdir(parents=True, exist_ok=True)
                    for name in ('emlf', 'mlfpkg', 'mlf-build-runner'):
                        (sbin / name).write_text(name)
                    srep.write_text(json.dumps(build_real_report(scache, programs=2, system=sys_name, machine=mach_name)))
                    srec.write_text(json.dumps({
                        'complete': True, 'source': head, 'backend': audit.DIRECT,
                        'route': 'ghc-to-native', 'ncg': None, 'object_trace': {},
                        'stage0': {'receipt': {'sha256': bench.sha256_file(producer / 'receipt.json')}},
                        'stage1': {
                            'identity': native_mod.NATIVE_IDENTITY,
                            'tools': {n: {'sha256': bench.sha256_file(sbin / n)} for n in ('emlf', 'mlfpkg')},
                            'runner': {'sha256': bench.sha256_file(sbin / 'mlf-build-runner')},
                            'report': {'path': str(srep), 'sha256': bench.sha256_file(srep)},
                        },
                    }))
                    return {'wall_seconds': 1.0}
                return _run

            with (mock.patch.object(bench, 'darwin_arm64', return_value=False),
                  mock.patch.object(bench, 'direct_ncg_target', return_value='linux-x86_64'),
                  mock.patch.object(bench, 'supported_native_cpu', return_value=True),
                  mock.patch.object(bench, 'git_output', return_value=head),
                  mock.patch.object(native_mod, '_run', side_effect=make_bad_seed(bad_sys, bad_mach, bad_bin, bad_cache, bad_report, bad_receipt)),
                  self.assertRaisesRegex(ValueError, 'wrong built-in code generator, target, or toolchain')):
                native_mod.prepare_native_producer(
                    bench, repo, producer, bad_setup, clang, cfg, 0,
                    seed_backend=audit.DIRECT, output_backend=audit.DIRECT)

        runner = seed_bin / 'mlf-build-runner'
        split_setup = {
            'endpoint': native_mod.HOSTED_ENDPOINT,
            'source_commit': head,
            'identity': native_mod.HOSTED_IDENTITY,
            'cpu_pinned': 0,
            'output_backend': audit.DIRECT,
            'ncg': None,
            'runtime': runtime_path,
            'runtime_sha256': bench.sha256_file(runtime_file),
            'hosted_compiler': compiler_path,
            'clang': clang_path,
            'tools': {
                'emlf': {'path': compiler_path, 'sha256': compiler_sha},
                'mlfpkg': {'path': str((producer / 'bin/mlfpkg').resolve()), 'sha256': bench.sha256_file(producer / 'bin/mlfpkg')},
                'runner': {'path': str(runner.resolve()), 'sha256': bench.sha256_file(runner)},
            },
            'input_sha256': {},
        }
        fake_split_run = mock.Mock()
        fake_split_run.report_evidence.return_value = {
            'scheduler_tasks': [{'id': 't'}],
            'queries': {'inferred_groups': 0, 'reused_groups': 0},
            'cache_hits': 0,
        }
        crate_rows = [{'id': 'lib-0', 'modules': []}, {'id': 'prog-0', 'modules': []}]

        def run_split_case(name, system='Linux', machine='x86_64'):
            cold_dir = self.root / name
            cold_dir.mkdir()
            products = cold_dir / 'products'
            cache = cold_dir / 'cache'
            proj = cold_dir / 'source'

            def fake_run_split(_bench, _label, _argv, **_kwargs):
                proj.mkdir(parents=True, exist_ok=True)
                (proj / 'workload.json').write_text('{}')
                (products / 'bin').mkdir(parents=True, exist_ok=True)
                (products / 'bin/emlf').write_text('bin')
                real_rep = build_real_report(cache, programs=1, system=system, machine=machine)
                real_rep['scheduler'] = [{'id': 's'}]
                crates_out = []
                for row in crate_rows:
                    qpath = cache / f"{row['id']}.queries"
                    qpath.write_text(json.dumps({'reused_groups': 0}))
                    crates_out.append({'crate': row['id'], 'metadata': str(cache / f"{row['id']}.mlfci"), 'query_report': str(qpath)})
                real_rep['crates'] = crates_out
                real_rep['pending-publications'] = [
                    {'name': 'emlf', 'files': {'program': bench.sha256_file(products / 'bin/emlf')}}
                ]
                (products / 'build-report.json').write_text(json.dumps(real_rep))
                return {'wall_seconds': 1.0, 'cpu_seconds': 1.0, 'user_seconds': 0.5,
                        'system_seconds': 0.5, 'max_rss_bytes': 1, 'sampled_process_tree_peak_rss_bytes': 1}

            fake_fused_plan = mock.Mock()
            fake_fused_plan.checked_crate.return_value = []
            with (mock.patch.object(bench, 'darwin_arm64', return_value=False),
                  mock.patch.object(bench, 'direct_ncg_target', return_value='linux-x86_64'),
                  mock.patch.object(bench, 'split_run', fake_split_run),
                  mock.patch.object(bench, 'load_module', return_value=fake_fused_plan),
                  mock.patch.object(bench, 'check_cli_contract', return_value={}),
                  mock.patch.object(native_mod.subprocess, 'run', return_value=mock.Mock(stdout='')),
                  mock.patch.object(native_mod, '_project_split', return_value=(proj, {}, lambda: None)),
                  mock.patch.object(native_mod, '_verify_split_tools'),
                  mock.patch.object(native_mod, '_run', side_effect=fake_run_split)):
                return native_mod.run_cold_build_split_mlf(
                    bench, repo, head, self.root, {'module_count': 0}, crate_rows, split_setup,
                    cold_dir, cfg, 0)

        split_res = run_split_case('split-cold-ok')
        self.assertEqual(len(split_res['object_actions']['units']), 2)
        self.assertEqual(split_res['artifacts']['objects']['count'], 2)
        for bad_sys, bad_mach in [('Darwin', 'arm64'), ('Linux', 'aarch64')]:
            with (self.subTest(bad=(bad_sys, bad_mach)),
                  self.assertRaisesRegex(ValueError, 'wrong built-in code generator, target, or toolchain')):
                run_split_case(f'split-cold-bad-{bad_sys}-{bad_mach}', system=bad_sys, machine=bad_mach)

    def test_cross_seed_llvm_dispatch_and_validation(self):
        import json
        ncg = fixture(self.root / 'cross-seed-ok', audit.DIRECT, audit.DIRECT,
                      os_name='linux', machine='x86_64')
        cohort = ncg['matrix']['rounds'][0]
        cohort['ghc']['stages'][0]['name'] = 'ghc-o2-cold'
        ncg['cold_build_a_ghc'] = cohort['ghc']
        for lane, stage_name in (('hosted_split', 'hosted-cold-build'),
                                 ('native_split', 'native-cold-build')):
            cohort['head'][lane]['stages'][0]['name'] = stage_name
        ncg['cold_build_head_hosted_mlf'] = cohort['head']['hosted_fused']
        ncg['cold_build_head_native_mlf'] = cohort['head']['native_split']
        head = cohort['head']
        nf = deepcopy(head['native_fused'])
        ns = deepcopy(head['native_split'])
        nf['wall_seconds'] = 80.0
        ns['wall_seconds'] = 120.0
        ncg['cross_seed_llvm'] = {
            'seed_backend': audit.LLVM,
            'output_backend': audit.DIRECT,
            'native_producer': {
                'seed_backend': audit.LLVM,
                'output_backend': audit.DIRECT,
                'setup_wall_seconds': 90.0,
            },
            'lanes': {
                'native_fused': nf,
                'native_split': ns,
            },
            'ratios': {
                'fused_ncg_seed_over_llvm_seed': round(head['native_fused']['wall_seconds'] / 80.0, 6),
                'split_ncg_seed_over_llvm_seed': round(head['native_split']['wall_seconds'] / 120.0, 6),
            },
        }
        raw = dispatch.payload(ncg, ncg['head_sha'], '99', backend=audit.DIRECT)
        self.assertLess(len(raw.encode()), 65535)
        parsed = json.loads(raw)
        cs = parsed['client_payload']['report']['cross_seed_llvm']
        self.assertEqual(cs['seed_backend'], audit.LLVM)
        self.assertEqual(cs['output_backend'], audit.DIRECT)
        self.assertEqual(set(cs['lanes']), {'native_fused', 'native_split'})
        self.assertEqual(cs['native_producer']['setup_wall_seconds'], 90.0)

        # Reject on LLVM dispatch series.
        with self.assertRaises(ValueError):
            dispatch.payload(ncg, ncg['head_sha'], '99', backend=audit.LLVM)

        # Reject wrong seed_backend.
        bad_seed = deepcopy(ncg)
        bad_seed['cross_seed_llvm']['seed_backend'] = audit.DIRECT
        with self.assertRaises(ValueError):
            dispatch.payload(bad_seed, bad_seed['head_sha'], '99', backend=audit.DIRECT)

        # Reject IR leakage in fused lane.
        bad_ir = deepcopy(ncg)
        bad_ir['cross_seed_llvm']['lanes']['native_fused']['artifacts']['program_ll'] = {'bytes': 12}
        with self.assertRaises(ValueError):
            dispatch.payload(bad_ir, bad_ir['head_sha'], '99', backend=audit.DIRECT)

        # Reject --compare-llvm-seed without mlf-ncg trend full-matrix.
        with self.assertRaises(ValueError):
            bench.cmd_run(bench.build_parser().parse_args([
                'run', '--mode', 'trend', '--full-matrix', '--compare-llvm-seed',
                '--seed-backend', 'llvm', '--output-backend', 'llvm',
                '--producer', str(self.root), '--output', str(self.root / 'bad-out'),
            ]))

    def test_seed_library_count_dynamic_9_and_10_and_cross_split_compare(self):
        import native as native_mod
        import subprocess
        repo = Path(__file__).resolve().parents[3]
        count, paths = native_mod.seed_library_manifests(bench, repo)
        manifest = repo / 'mlf.toml'
        package = tomllib.loads(manifest.read_text(encoding='utf-8'))
        targets = package['executables']
        image = 'mlf-compiler-image'
        self.assertEqual(package['dependencies'][image]['path'], 'bootstrap/MLF')
        self.assertEqual([name for name, target in targets.items()
                          if image in target.get('dependencies', package['dependencies'])], ['emlf', 'mlfpkg'])
        self.assertCountEqual(targets['mlfpkg']['dependencies'], [
            image, 'mlf-crates', 'mlf-foundation', 'mlf-package-core', 'mlf-sessions',
        ])
        image_manifest = repo / package['dependencies'][image]['path'] / 'mlf.toml'
        image_package = tomllib.loads(image_manifest.read_text(encoding='utf-8'))
        self.assertEqual(image_package['library']['modules'], {'MLF.BuiltinPreludeData': 'BuiltinPreludeData.hs'})
        self.assertCountEqual(image_package['dependencies'], ['mlf-crates', 'mlf-foundation', 'mlf-frontend'])
        # Both targets reach artifacts through sessions and package-core, and async through package-core.
        compiler = set(targets['emlf']['dependencies'])
        self.assertTrue({'mlf-llvm', 'mlf-llvm-core', 'mlf-sessions', image} <= compiler)
        expected = {repo / package['dependencies'][lib]['path'] / 'mlf.toml' for lib in compiler}
        expected.add(repo / 'libraries/mlf-artifacts/mlf.toml')
        expected.add(repo / 'libraries/mlf-async/mlf.toml')
        manager = expected - {repo / package['dependencies']['mlf-interpreter']['path'] / 'mlf.toml'}
        self.assertEqual(count, 14)
        self.assertCountEqual(paths, [manifest, *expected])
        for target, size, members in [('emlf', 14, expected), ('mlfpkg', 13, manager)]:
            actual, selected = native_mod.seed_library_manifests(bench, repo, (target,))
            self.assertEqual(actual, size)
            self.assertCountEqual(selected, [manifest, *members])
        # Extract 0e29a2a7 (pre-#595) and 47a599a5 (#595) manifests to verify both closures when available.
        for commit, expected in (('0e29a2a7', 9), ('47a599a5', 10)):
            probe = subprocess.run(
                ['git', '-C', str(repo), 'cat-file', '-e', f'{commit}^{{commit}}'],
                capture_output=True,
            )
            if probe.returncode != 0:
                continue
            dest = self.root / f'manifests-{commit}'
            dest.mkdir()
            archive = subprocess.check_output(
                ['git', '-C', str(repo), 'archive', commit, 'mlf-package.json', 'libraries']
            )
            import io as _io, tarfile
            with tarfile.open(fileobj=_io.BytesIO(archive)) as tf:
                tf.extractall(dest, filter='data')
            for old in dest.rglob('mlf-package.json'):
                old.with_name('mlf.toml').write_bytes(manifest_toml.encode_checked(bench.load_json_unique(old)))
                old.unlink()
            count, paths = native_mod.seed_library_manifests(bench, dest)
            self.assertEqual(count, expected, f'{commit} seed library closure')
            self.assertEqual(len(paths), expected + 1)

        # Cross-#595 compare report: base has 9-lib seed, head has 10-lib seed, frozen workload stays 9 libs / 10 crates.
        for seed, output in ((audit.DIRECT, audit.DIRECT), (audit.LLVM, audit.LLVM)):
            rep = fixture(self.root / f'cross-{seed}', seed, output,
                          os_name='linux', machine='x86_64', compare=True)
            if seed == audit.DIRECT:
                _populate_side(rep, 'base', seed, output, 'linux-x86_64', 0)
            rep['base_native_producer']['seed_library_count'] = 9
            rep['base_native_producer']['seed_object_actions'] = objects(
                '/seed-base-' + seed, '/emlf', seed, 2, target='linux-x86_64', libraries=9)
            rep['native_producer']['seed_library_count'] = 10
            rep['native_producer']['seed_object_actions'] = objects(
                '/seed-head-' + seed, '/emlf', seed, 2, target='linux-x86_64', libraries=10)
            matrix.validate(bench, rep, CONFIG)

            # Negative: claiming 9 libs with a 10-lib seed trace must fail.
            bad_count = deepcopy(rep)
            bad_count['native_producer']['seed_library_count'] = 9
            with self.subTest(seed=seed, case='count-9-on-10'), self.assertRaises(ValueError):
                matrix.validate(bench, bad_count, CONFIG)

            # Negative: claiming 10 libs with a 9-lib seed trace must fail.
            bad_count2 = deepcopy(rep)
            bad_count2['base_native_producer']['seed_library_count'] = 10
            with self.subTest(seed=seed, case='count-10-on-9'), self.assertRaises(ValueError):
                matrix.validate(bench, bad_count2, CONFIG)

            # Negative: invalid seed_library_count types/values fail closed.
            for bad_val in (True, False, 0, -1, '10', None):
                bad_type = deepcopy(rep)
                bad_type['native_producer']['seed_library_count'] = bad_val
                with self.subTest(seed=seed, bad_val=bad_val), self.assertRaises(ValueError):
                    matrix.validate(bench, bad_type, CONFIG)

            # Negative: frozen split lane must STILL reject a 10-lib trace (frozen remains 9 libs!).
            bad_frozen = deepcopy(rep)
            bad_frozen['matrix']['rounds'][0]['head']['native_split']['object_actions'] = objects(
                bad_frozen['matrix']['rounds'][0]['head']['native_split']['cold_dir'],
                bad_frozen['native_producer']['tools']['emlf']['path'],
                output, 1, target='linux-x86_64', libraries=10)
            with self.subTest(seed=seed, case='frozen-10-rejected'), self.assertRaises(ValueError):
                matrix.validate(bench, bad_frozen, CONFIG)

        # Negative: seed_library_manifests rejects path escaping repo_root and conflicting aliases.
        esc_repo = self.root / 'esc-repo'
        (esc_repo / 'libraries/real').mkdir(parents=True)
        outside = self.root / 'outside-lib'
        outside.mkdir()
        manifest_toml.write(outside / 'mlf.toml', {'name': 'esc', 'library': {'modules': {}}})
        manifest_toml.write(
            esc_repo / 'mlf.toml',
            {'dependencies': {'esc': {'path': '../outside-lib'}}, 'executables': {'emlf': {'dependencies': ['esc']}, 'mlfpkg': {'dependencies': ['esc']}}},
        )
        with self.assertRaisesRegex(ValueError, 'escapes repository root'):
            native_mod.seed_library_manifests(bench, esc_repo)

        # Negative: seed_library_manifests rejects non-library dependency and non-dict dependencies.
        bad_lib = self.root / 'bad-lib-repo'
        (bad_lib / 'libraries/notlib').mkdir(parents=True)
        manifest_toml.write(bad_lib / 'libraries/notlib/mlf.toml', {'name': 'notlib', 'dependencies': {}})
        manifest_toml.write(
            bad_lib / 'mlf.toml',
            {'dependencies': {'notlib': {'path': 'libraries/notlib'}}, 'executables': {'emlf': {'dependencies': ['notlib']}, 'mlfpkg': {'dependencies': ['notlib']}}},
        )
        with self.assertRaisesRegex(ValueError, 'not a valid library manifest'):
            native_mod.seed_library_manifests(bench, bad_lib)
        bad_deps = self.root / 'bad-deps-repo'
        (bad_deps / 'libraries/liba').mkdir(parents=True)
        manifest_toml.write(
            bad_deps / 'libraries/liba/mlf.toml',
            {'name': 'liba', 'library': {'modules': {}}, 'dependencies': []},
        )
        manifest_toml.write(
            bad_deps / 'mlf.toml',
            {'dependencies': {'liba': {'path': 'libraries/liba'}}, 'executables': {'emlf': {'dependencies': ['liba']}, 'mlfpkg': {'dependencies': ['liba']}}},
        )
        with self.assertRaisesRegex(ValueError, 'Invalid dependencies map'):
            native_mod.seed_library_manifests(bench, bad_deps)

    def test_prepare_native_producer_rejects_scheduler_library_mismatch(self):
        import json
        import native as native_mod
        head = 'b' * 40
        repo = (self.root / 'repo-sched').resolve()
        (repo / 'runtime').mkdir(parents=True)
        (repo / 'runtime/mlf_runtime.c').write_text('int x;\n')
        (repo / 'tools/shared').mkdir(parents=True)
        (repo / 'tools/shared/build_native_seed.py').write_text('# stub\n')
        (repo / 'libraries/lib-0').mkdir(parents=True)
        manifest_toml.write(repo / 'libraries/lib-0/mlf.toml', {
            'format': 1, 'name': 'lib-0', 'version': '0.3.0',
            'dependencies': {}, 'library': {'modules': {}},
        })
        manifest_toml.write(repo / 'mlf.toml', {
            'format': 1, 'name': 'stub', 'version': '0.3.0',
            'dependencies': {'lib-0': {'path': 'libraries/lib-0'}},
            'executables': {
                'emlf': {'dependencies': ['lib-0']},
                'mlfpkg': {'dependencies': ['lib-0']},
            },
        })
        producer = (self.root / 'producer-sched').resolve()
        (producer / 'bin').mkdir(parents=True)
        for rel in ('receipt.json', 'bin/emlf', 'bin/mlfpkg'):
            (producer / rel).write_text(rel)
        clang = (self.root / 'clang-sched').resolve()
        clang.write_text('# clang\n')
        setup_dir = self.root / 'setup-sched'
        seed_bin = setup_dir / 'seed/bin'
        stage_report = setup_dir / 'seed/build-report.json'
        receipt_path = setup_dir / 'seed/bootstrap.json'

        def fake_run(_bench, _label, _argv, **_kwargs):
            seed_bin.mkdir(parents=True, exist_ok=True)
            for name in ('emlf', 'mlfpkg', 'mlf-build-runner'):
                (seed_bin / name).write_text(name)
            stage_report.write_text(json.dumps({
                'complete': True,
                'toolchain': {'ncg': None},
                'scheduler': [{'jobs': [{'kind': 'library'}, {'kind': 'library'}]}],
                'commands': [],
            }))
            receipt_path.write_text(json.dumps({
                'complete': True, 'source': head, 'backend': audit.LLVM,
                'route': 'ghc-to-native', 'ncg': None,
                'stage0': {'receipt': {'sha256': bench.sha256_file(producer / 'receipt.json')}},
                'stage1': {
                    'identity': native_mod.NATIVE_IDENTITY,
                    'tools': {n: {'sha256': bench.sha256_file(seed_bin / n)} for n in ('emlf', 'mlfpkg')},
                    'runner': {'sha256': bench.sha256_file(seed_bin / 'mlf-build-runner')},
                    'report': {'path': str(stage_report), 'sha256': bench.sha256_file(stage_report)},
                },
            }))
            return {'wall_seconds': 1.0}

        with (mock.patch.object(bench, 'darwin_arm64', return_value=False),
              mock.patch.object(bench, 'supported_native_cpu', return_value=True),
              mock.patch.object(bench, 'git_output', return_value=head),
              mock.patch.object(native_mod, '_run', side_effect=fake_run)):
            with self.assertRaisesRegex(ValueError, 'scheduler library count mismatch: 2 != 1'):
                native_mod.prepare_native_producer(
                    bench, repo, producer, setup_dir, clang, deepcopy(CONFIG), 0,
                    seed_backend=audit.LLVM, output_backend=audit.LLVM)


if __name__ == '__main__':
    unittest.main()
