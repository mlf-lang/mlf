"""Offline checks for the cold-build round driver, gate and dispatch boundary."""
from contextlib import redirect_stderr, redirect_stdout
import copy
import io
from itertools import product
import json
from pathlib import Path
import tempfile
import unittest
from unittest import mock

import benchmark
import dispatch
import test_benchmark

matrix = benchmark.matrix
CONFIG = benchmark.load_json_unique(benchmark.DEFAULT_CONFIG)


def split_tasks(lane):
    # Legacy projected timings from run 48905265143, artifact 16586894684.
    # Retain the C/D task inventory and millisecond durations, omit machine paths.
    milliseconds = {
        'native_split': [6169, 2520, 20748, 8157, 36933, 30658, 106512, 5009, 16791,
                         2131, 31154, 600, 2764, 305, 290],
        'hosted_split': [4137, 1389, 12975, 4891, 22439, 20001, 60679, 2962, 9838,
                         2148, 12649, 287, 2742, 218, 142],
    }
    names = [f'library-{i}' for i in range(9)] + ['runtime-1'] + [
        f'{kind}-e-emlf' for kind in ('target', 'emit', 'object', 'link', 'assemble')]
    return [dict(id=name, wall_seconds=ms / 1000, cpu_seconds=0)
            for name, ms in zip(names, milliseconds[lane], strict=True)]


def example(root, *, compare=False, repeats=1, failure=None, full=True):
    """Drive the real controller with tiny synthetic leg receipts."""
    _, report = test_benchmark.NativeTrendIntegrationTest().sample()
    report.update(timestamp_utc='2026-12-11T18:00:00Z', host={'cpu_pinned': 0},
                  mode='compare' if compare else 'trend', frozen_source=CONFIG['frozen_source'])
    if full:
        report['matrix'] = matrix.plan(compare, repeats)
    if not compare:
        report['base_sha'] = None
        del report['cold_build_base_hosted_mlf']
    for side in ('head', 'base') if compare else ('head',):
        report[side + '_producer'] = {
            'emlf_rts_sha256': '1' * 64, 'optimization': '2', 'ghc_version': '9.14.1',
            'runtime_object_sha256': '3' * 64, 'emlf_bytes': 123,
        }
        report['native_producer' if side == 'head' else 'base_native_producer'] = {
            'tools': {'emlf': {'sha256': '2' * 64}}, 'source_commit': report[side + '_sha'],
            'identity': 'MLF/shared-haskell-v1 native-MLF', 'setup_wall_seconds': 99,
            'runtime': '/runtime', 'input_sha256': {'/runtime': '4' * 64},
        }
    ghc = report.pop('cold_build_a_ghc')
    direct = report.pop('cold_build_head_hosted_mlf')
    split = report.pop('cold_build_head_native_mlf')

    def build(side, lane, label, cold_dir):
        if failure and lane == 'hosted_split':
            raise failure
        if not lane:
            run = copy.deepcopy(ghc)
            run['stages'] = [{'name': 'ghc', 'wall_seconds': run['wall_seconds']}]
        else:
            fused = lane.endswith('_fused')
            run = copy.deepcopy(direct if fused else split)
            run.update(commit_sha=report[side + '_sha'], endpoint=CONFIG['matrix']['endpoints'][lane],
                       producer_sha256=('1' if lane.startswith('hosted') else '2') * 64,
                       runtime_sha256='4' * 64, module_count=108, crate_count=10,
                       crates=[{'modules': 18 if i == 0 else 10, 'reused_groups': 0} for i in range(10)])
            if fused:
                run['runtime_object_sha256'] = '3' * 64
                run['artifacts']['program_o'] = {'bytes': 123, 'sha256': '5' * 64}
                run['stages'][0]['argv'] = ['emlf', 'build', '--emit', 'llvm', '--steps']
                if lane == 'native_fused':
                    run['gc'] = split['gc']
                    run['stages'][0]['wall_seconds'] += 100
                    run['wall_seconds'] += 100
                    del run['rts']
            else:
                if lane == 'hosted_split':
                    run['wall_seconds'] = 400
                    del run['gc']
                run['stages'] = [{'name': label, 'wall_seconds': run['wall_seconds'],
                                  'cpu_seconds': run['cpu_seconds']}]
                run['package_evidence'] = {'scheduler_tasks': split_tasks(lane)}
        for stage in run['stages']:
            stage['exit_code'] = 0
        run.update(cold_dir=str(cold_dir), jobs=1, cpu_pinned=0,
                   sampled_process_tree_peak_rss_bytes=run['peak_rss_bytes'])
        return run

    with mock.patch.object(matrix, 'smoke', return_value='a -> a'), redirect_stdout(io.StringIO()):
        try:
            matrix.measure(benchmark, report, root, build, lambda: None)
        except Exception as exc:
            if failure is not exc:
                raise
            report.update(complete=False, error=str(exc))
    report['evaluation'] = benchmark.evaluate_gate(report, CONFIG)
    return report


class FrozenMatrixTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)

    def test_replay_split_wall_without_manufacturing_cpu(self):
        for lane, wall, cpu, covered, remainder, library in [
                ('native_split', 281.050587, 280.876704, 270.741, 10.309587, 233.497),
                ('hosted_split', 161.675398, 161.580144, 157.497, 4.178398, 139.311)]:
            run = dict(wall_seconds=wall, cpu_seconds=cpu, crate_count=10,
                       package_evidence={'scheduler_tasks': split_tasks(lane)})
            costs = matrix.split_costs(benchmark, run)
            self.assertEqual(costs['wall_seconds_by_kind']['library'], library)
            self.assertEqual(costs['covered_wall_seconds'], covered)
            self.assertEqual(costs['unattributed_wall_seconds'], remainder)
            self.assertEqual(costs['cpu_task_count'], 0)
            self.assertIsNone(costs['covered_cpu_seconds'])
            self.assertEqual(costs['unattributed_cpu_seconds'], cpu)
            self.assertNotIn('scheduler_gap_seconds', costs)
        lines = matrix.summary(benchmark, example(self.root)['matrix'])
        self.assertEqual('\n'.join(lines).count('0/15 | unavailable'), 2)

    def test_reject_bad_split_tasks_in_later_rounds(self):
        baseline = example(self.root, compare=True, repeats=2)
        for lane in ('native_split', 'hosted_split'):
            for change in [dict(id='library-1'), dict(id='other-job'), dict(wall_seconds=10000),
                           dict(wall_seconds=-1), dict(cpu_seconds=True), dict(cpu_seconds=10000),
                           dict(cpu_seconds=float('nan')), dict(cpu_seconds=-1)]:
                with self.subTest(lane=lane, change=change):
                    report = copy.deepcopy(baseline)
                    run = report['matrix']['rounds'][1]['base'][lane]
                    run['package_evidence']['scheduler_tasks'][0].update(change)
                    evaluation = benchmark.evaluate_gate(report, CONFIG)
                    self.assertIn('matrix_contract_failed', [f['code'] for f in evaluation['failures']])
                    self.assertIn('invalid evidence', benchmark.render_markdown_summary(report, CONFIG, evaluation))

    def test_bad_split_totals_still_write_both_failure_reports(self):
        original = example(self.root, compare=True, repeats=2)
        cases = product(((0, 'head'), (1, 'base')), ('hosted_split', 'native_split'),
                        ('wall_seconds', 'cpu_seconds'), ('null', 'missing', 'failed'))
        for (index, side), lane, field, case in cases:
            with self.subTest(index=index, lane=lane, field=field, case=case):
                report = copy.deepcopy(original)
                run = report['matrix']['rounds'][index][side][lane]
                if case == 'null':
                    run[field] = None
                elif case == 'missing':
                    del run[field]
                else:
                    run.clear()
                    run.update(status='failed', error='failed before measurement')
                path = self.root / f'{index}-{lane}-{field}-{case}.json'
                summary, gate = path.with_suffix('.md'), path.with_suffix('.gate.json')
                benchmark.save_json_atomic(path, report)
                with redirect_stderr(io.StringIO()):
                    status = benchmark.main(['evaluate', '--report', str(path),
                                             '--summary-out', str(summary), '--json-out', str(gate)])
                self.assertEqual(status, 1)
                text = summary.read_text()
                if case == 'failed':
                    self.assertIn(f"| {index + 1} | {side} | {lane.replace('_', ' / ')} | failed |", text)
                    self.assertNotIn(f"| {index + 1} / {side} / {lane.split('_')[0]} |", text)
                else:
                    self.assertIn('invalid evidence', text)
                failures = json.loads(gate.read_bytes())['failures']
                self.assertIn('matrix_contract_failed', [f['code'] for f in failures])

    def test_zero_task_wall_and_zero_residual_are_valid(self):
        tasks = split_tasks('hosted_split')
        tasks[-1]['wall_seconds'] = 0
        tasks[0]['cpu_seconds'] = 2
        run = dict(wall_seconds=157.355, cpu_seconds=2, crate_count=10,
                   package_evidence={'scheduler_tasks': tasks})
        costs = matrix.split_costs(benchmark, run)
        self.assertEqual(costs['wall_seconds_by_kind']['assemble'], 0)
        self.assertEqual(costs['unattributed_wall_seconds'], 0)
        self.assertEqual(costs['unattributed_cpu_seconds'], 0)
        self.assertEqual(costs['cpu_task_count'], 1)

    def test_round_trip_and_recheck_scheduler_boundaries(self):
        report = example(self.root)
        run = report['matrix']['rounds'][0]['head']['hosted_split']
        tasks = run['package_evidence']['scheduler_tasks']
        elapsed = 0
        for task in tasks:
            end = round(elapsed + task['wall_seconds'], 3)
            task.update(started_seconds=elapsed, finished_seconds=end, state='succeeded',
                        pid=0, exit_code=0, peak_rss_bytes=0, aggregate_peak_rss_bytes=0)
            elapsed = end
        identity = dict(invocation_id='run', plan_digest='plan')
        package = dict(
            complete=True, commands=[], builds=[], dependency_modes=[],
            crates=[{'queries': dict(group_count=1, inferred_groups=1, reused_groups=0)}],
            build_strategies=[{'target': 'emlf', 'crate-layout': 'multi', 'schedule': 'split', 'link-mode': 'native'}],
            scheduler=[dict(**identity, helper={'sha256': 'runner'},
                            jobs=[dict(id=t['id'], kind=t['id'].split('-')[0]) for t in tasks])],
            scheduler_results=[dict(**identity, jobs=1, maximum_parallel_jobs=1, tasks=tasks,
                                    complete=True, exit_code=0, wall_seconds=157.708)])
        run['package_evidence'] = benchmark.split_run.report_evidence(
            package, ['emlf'], 'cold', 'runner', wall_seconds=run['wall_seconds'], cpu_seconds=run['cpu_seconds'])
        replay = json.loads(json.dumps(report, sort_keys=True))
        self.assertTrue(benchmark.evaluate_gate(replay, CONFIG)['passed'])
        evidence = replay['matrix']['rounds'][0]['head']['hosted_split']['package_evidence']
        self.assertEqual(evidence['task_accounting']['scheduler_gap_seconds'], 0.211)
        evidence['task_accounting']['covered_cpu_seconds'] = 0
        self.assertFalse(benchmark.evaluate_gate(replay, CONFIG)['passed'])
        del evidence['task_accounting']
        self.assertFalse(benchmark.evaluate_gate(replay, CONFIG)['passed'])
        del evidence['scheduler_wall_seconds']
        self.assertFalse(benchmark.evaluate_gate(replay, CONFIG)['passed'])

    def test_darwin_uses_system_scheduling_without_fabricating_affinity(self):
        report = example(self.root)
        host = report['host']
        host.update(os='darwin', machine='arm64', scheduling='system', cpu_pinned=None)
        row, = report['matrix']['rounds']
        for run in (row['ghc'], *row['head'].values()):
            run['cpu_pinned'] = None
        matrix.validate(benchmark, report, CONFIG)
        for field, value in [('os', 'linux'), ('machine', 'x86_64'),
                             ('scheduling', 'linux-affinity'), ('cpu_pinned', 0)]:
            with self.subTest(field=field), mock.patch.dict(host, {field: value}):
                with self.assertRaises(ValueError):
                    matrix.validate(benchmark, report, CONFIG)
        run = row['head']['native_fused']
        for field, value in [('cpu_pinned', 0), ('sampled_process_tree_peak_rss_bytes', 0)]:
            with self.subTest(field=field), mock.patch.dict(run, {field: value}):
                with self.assertRaises(ValueError):
                    matrix.validate(benchmark, report, CONFIG)

    def test_separate_seed_and_measured_arm64_backends(self):
        seed = dict(path='/bin/seed-ncg', sha256='a' * 64)
        out = dict(path='/bin/output-ncg', sha256='b' * 64)
        pins = {t['path']: t['sha256'] for t in (out, seed)}
        def objects(tool, targets):
            libs = [f'/cache/{i:064x}' for i in range(9)]
            rows = [[tool['path'], d + '.work-XX/library.ll', '-o', d + '.work-XX/unit.o'] for d in libs]
            for i in range(targets):
                d = f'/cache/{100+i:064x}'
                rows.append([tool['path'], d + '/program.ll', '-o', d + '.work-XX/program.o'])
                rows.append(['/bin/clang', '-O2', d + '/program.o', *[l + '/unit.o' for l in libs],
                             '/cache/runtime.o', '-o', d + '/program'])
            return rows

        native = dict(ncg=out, seed_ncg=seed, input_sha256=pins,
                      clang='/bin/clang', seed_object_actions=objects(seed, 2),
                      setup_measurement=dict(argv=['build', '--ncg', seed['path']]))
        run = dict(ncg=out, object_actions=objects(out, 1),
                   stages=[dict(argv=['build', '--ncg', out['path']]),
                   dict(argv=[out['path'], '/d/one.ll', '-o', '/d/one.o'])],
                   input_sha256=pins.copy(),
                   artifacts=dict(program_ll=dict(path='/d/one.ll'), program_o=dict(path='/d/one.o')))

        def check(lane, system='darwin'):
            matrix.validate_codegen(benchmark, lane, lane, dict(os=system),
                                    dict(ncg=out), native, run, CONFIG)

        check('native_fused')
        check('hosted_split')
        with self.assertRaisesRegex(ValueError, 'provenance'):
            check('native_fused', 'linux')
        for target, patch, lane in [
                (native, dict(seed_object_actions=objects(seed, 1)), 'native_fused'),
                (native, dict(seed_object_actions=None), 'native_split'),
                (run, dict(object_actions=objects(out, 1)[1:]), 'native_split'),
                (run, dict(object_actions=objects(out, 1)[:-1]), 'hosted_split'),
                (run, dict(object_actions=[objects(out, 1)[1], *objects(out, 1)[1:]]), 'native_split'),
                (run, dict(object_actions=[objects(seed, 1)[0], *objects(out, 1)[1:]]), 'hosted_split'),
                (run, dict(object_actions=[['/bin/clang', '-c', 'x.ll', '-o', 'x.o'],
                                          *objects(out, 1)]), 'native_split'),
                (native, dict(seed_ncg=None), 'native_split'),
                (native['setup_measurement'], dict(argv=['build', '--ncg', out['path']]), 'native_split'),
                (pins, {seed['path']: '0' * 64}, 'native_fused'),
                (run['input_sha256'], {out['path']: '0' * 64}, 'hosted_fused'),
                (run['stages'][1], dict(argv=['clang', '-c', 'x.ll', '-o', 'x.o']), 'hosted_fused'),
                (run['stages'][0], dict(argv=['build']), 'hosted_split'),
                (run['stages'][0], dict(argv=['--ncg', out['path'], '--ncg', 'x']), 'native_split')]:
            with self.subTest(patch=patch), mock.patch.dict(target, patch):
                with self.assertRaises(ValueError):
                    check(lane)

    def test_matched_ratios_and_original_first_round(self):
        report = example(self.root)
        self.assertTrue(report['evaluation']['passed'], report['evaluation']['failures'])
        row, = report['matrix']['rounds']
        self.assertEqual(row['order'], ['ghc', 'head.hosted_fused', 'head.native_split',
                                       'head.hosted_split', 'head.native_fused'])
        self.assertEqual(row['head']['native_split'], report['cold_build_head_native_mlf'])
        self.assertEqual(row['head']['hosted_fused'], report['cold_build_head_hosted_mlf'])
        ratios = row['wall_ratios']['head']
        self.assertEqual(ratios['native_fused_over_ghc'], round(300 / 180, 6))
        self.assertEqual(ratios['hosted_split_over_ghc'], round(400 / 180, 6))
        self.assertEqual(ratios['native_split_over_fused'], 2)
        self.assertEqual(ratios['hosted_split_over_fused'], 2)
        self.assertEqual(ratios['split_native_over_hosted'], 1.5)
        self.assertEqual(ratios['fused_native_over_hosted'], 1.5)
        self.assertIn('single observation', benchmark.render_markdown_summary(report, CONFIG, report['evaluation']))

    def test_two_round_compare_reverses_pairs_and_never_reuses_outputs(self):
        report = example(self.root, compare=True, repeats=2)
        self.assertTrue(report['evaluation']['passed'], report['evaluation']['failures'])
        first, second = report['matrix']['rounds']
        self.assertEqual(first['order'][1:3], ['base.hosted_fused', 'head.hosted_fused'])
        self.assertEqual(second['order'][1:], first['order'][:0:-1])
        self.assertEqual(len([p for p in self.root.rglob('cold-*') if p.is_dir()]), 18)
        self.assertEqual(report['matrix']['median_wall_ratios']['head_over_base'],
                         {lane: 1 for lane in matrix.LANES})
        summary = benchmark.render_markdown_summary(report, CONFIG, report['evaluation'])
        self.assertIn('interleaved repeats', summary)
        replay = json.loads(json.dumps(report, sort_keys=True))
        self.assertEqual(summary, benchmark.render_markdown_summary(
            replay, CONFIG, benchmark.evaluate_gate(replay, CONFIG)))
        with self.assertRaises(ValueError):
            dispatch.payload(report, report['head_sha'], '321')

    def test_split_pairs_and_repeats_require_one_projection(self):
        report = example(self.root, compare=True, repeats=2)
        rounds = report['matrix']['rounds']
        second = rounds[1]
        for side, lane in product(('base', 'head'), ('native_split', 'hosted_split')):
            with self.subTest(side=side, lane=lane):
                bad = copy.deepcopy(second)
                del bad[side][lane]['split_projection']
                with self.assertRaisesRegex(ValueError, 'split projections'):
                    matrix.ratios(bad)
        for side, lane in product(('base', 'head'), ('native_split', 'hosted_split')):
            second[side][lane]['split_projection']['manifest_sha256'] = '0' * 64
        with self.assertRaisesRegex(ValueError, 'different frozen split projections'):
            matrix.medians(rounds)
        self.assertFalse(benchmark.evaluate_gate(report, CONFIG)['passed'])

    def test_reject_spliced_producer_route_workload_and_partial_link(self):
        baseline = example(self.root, compare=True, repeats=2)
        for field, value in [('producer_sha256', '1' * 64), ('endpoint', 'crate-plan-v1'),
                             ('commit_sha', baseline['head_sha']), ('runtime_sha256', 'f' * 64),
                             ('cpu_pinned', 1), ('reused_groups', 1), ('module_count', 107),
                             ('cold_dir', baseline['cold_build_a_ghc']['cold_dir']),
                             ('type_probe', 'b -> c'), ('wall_seconds', 299), ('stages', [])]:
            with self.subTest(field=field):
                report = copy.deepcopy(baseline)
                report['matrix']['rounds'][1]['base']['native_fused'][field] = value
                self.assertFalse(benchmark.evaluate_gate(report, CONFIG)['passed'])
        for key in ('cache_hits', 'jobs'):
            report = copy.deepcopy(baseline)
            report['matrix']['rounds'][0]['head']['hosted_split'][key] = 2
            self.assertFalse(benchmark.evaluate_gate(report, CONFIG)['passed'])
        baseline['frozen_source'] = {**baseline['frozen_source'], 'commit': 'a' * 40}
        self.assertFalse(benchmark.evaluate_gate(baseline, CONFIG)['passed'])

    def test_unmeasured_and_failed_routes_have_no_timings_or_ratios(self):
        for exc, expected in [(ValueError('bad link'), 'failed'), (NotImplementedError(), 'unsupported'),
                              (benchmark.WatchdogError('wall-time limit exceeded'), 'timeout')]:
            report = example(self.root / expected, failure=exc)
            row = report['matrix']['rounds'][0]
            self.assertFalse(report['evaluation']['passed'])
            self.assertEqual(row['head']['hosted_split']['status'], expected)
            self.assertEqual(row['head']['native_fused']['status'], 'missing')
            self.assertNotIn('wall_seconds', row['head']['hosted_split'])
            self.assertNotIn('wall_ratios', row)
            self.assertIn(expected, '\n'.join(matrix.summary(benchmark, report['matrix'])))

    def test_unsupported_base_seed_does_not_relabel_or_time_other_legs(self):
        plan = matrix.plan(True, 2)
        matrix.seed_failure(plan, 'base', NotImplementedError('no native bootstrap'))
        for row in plan['rounds']:
            self.assertEqual(row['base']['hosted_fused']['status'], 'missing')
            self.assertEqual(row['head']['native_fused']['status'], 'missing')
            for key in ('native_split', 'native_fused', 'hosted_split'):
                self.assertEqual(row['base'][key]['status'], 'unsupported')
                self.assertNotIn('wall_seconds', row['base'][key])

    def test_compact_dispatch_keeps_matched_history_without_paths(self):
        report = example(self.root)
        data = dispatch.payload(report, report['head_sha'], '123')
        self.assertLess(len(data.encode()), 65535)
        self.assertNotIn(str(self.root), data)
        self.assertNotIn('argv', data)
        compact = json.loads(data)['client_payload']['report']
        row, = compact['matrix']['rounds']
        self.assertEqual(compact['cold_build_a_ghc'], row['ghc'])
        self.assertEqual(row['head']['native_split'], compact['cold_build_head_native_mlf'])
        self.assertEqual(row['head']['hosted_fused']['artifacts']['program_o']['bytes'], 123)
        self.assertEqual(set(row['head']), set(matrix.LANES))
        self.assertEqual(compact['split_projection'], CONFIG['split_projection'])
        for lane in ('native_split', 'hosted_split'):
            report['matrix']['rounds'][0]['head'][lane]['split_projection']['manifest_sha256'] = '0' * 64
        with self.assertRaisesRegex(ValueError, 'unexpected frozen split projection'):
            dispatch.payload(report, report['head_sha'], '123')
        with self.assertRaises(ValueError):
            dispatch.payload(report, '0' * 40, '123')

    def test_legacy_compare_stays_on_original_endpoints(self):
        report = example(self.root, compare=True, full=False)
        self.assertTrue(report['evaluation']['passed'])
        self.assertNotIn('matrix', report)
        self.assertEqual(len(list(self.root.iterdir())), 4)
        args = benchmark.build_parser().parse_args(
            ['run', '--producer', 'hosted', '--output', 'cold', '--repeats', '2'])
        with self.assertRaisesRegex(ValueError, 'requires --full-matrix'):
            benchmark.cmd_run(args)

    def test_validate_object_actions_rejects_invalid_or_mismatched_library_count(self):
        def make_actions(num_libs, targets=2):
            libs = [f'/cache/{i:064x}' for i in range(num_libs)]
            rows = [['/bin/clang', '-O2', '-Wno-override-module', '-c',
                     d + '.work-XX/library.ll', '-o', d + '.work-XX/unit.o'] for d in libs]
            for i in range(targets):
                d = f'/cache/{100 + i:064x}'
                rows.append(['/bin/clang', '-O2', '-Wno-override-module', '-c',
                             d + '/program.ll', '-o', d + '.work-XX/program.o'])
                rows.append(['/bin/clang', '-O2', d + '/program.o', *[l + '/unit.o' for l in libs],
                             '/cache/runtime.o', '-o', d + '/program'])
            return rows

        matrix.validate_object_actions(make_actions(9), None, '/bin/clang', 2)
        matrix.validate_object_actions(make_actions(10), None, '/bin/clang', 2, libraries=10)
        with self.assertRaisesRegex(ValueError, 'Incomplete IR object coverage'):
            matrix.validate_object_actions(make_actions(10), None, '/bin/clang', 2, libraries=9)
        with self.assertRaisesRegex(ValueError, 'Incomplete IR object coverage'):
            matrix.validate_object_actions(make_actions(9), None, '/bin/clang', 2, libraries=10)
        for bad in (True, False, 0, -1, '10'):
            with self.subTest(bad=bad), self.assertRaisesRegex(ValueError, 'Invalid IR object library or target count'):
                matrix.validate_object_actions(make_actions(10), None, '/bin/clang', 2, libraries=bad)


if __name__ == '__main__':
    unittest.main()
