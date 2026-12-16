"""Matched cold-build rounds and report checks for the frozen benchmark."""
from __future__ import annotations

from collections import Counter
import statistics
import subprocess

SCHEMA = 'frozen-matrix-v1'
# Keep the two historical endpoints first, including their original directories.
LANES = {
    'hosted_fused': ('b', 'crate-plan-v1'),
    'native_split': ('c', 'production-split-native-v1'),
    'hosted_split': ('d', 'production-split-hosted-v1'),
    'native_fused': ('e', 'crate-plan-native-v1'),
}
ALIASES = {
    'ghc': 'cold_build_a_ghc',
    'base.hosted_fused': 'cold_build_base_hosted_mlf',
    'head.hosted_fused': 'cold_build_head_hosted_mlf',
    'head.native_split': 'cold_build_head_native_mlf',
}


def order(compare, index):
    """Pair each base measurement with its candidate, reversing pairs and lanes."""
    sides = ['base', 'head'] if compare else ['head']
    pairs = [f'{side}.{lane}' for lane in LANES for side in sides]
    return ['ghc', *(pairs[::-1] if index % 2 else pairs)]


def plan(compare, repeats):
    rounds = []
    for _ in range(repeats):
        row = {'ghc': {'status': 'missing'}, 'order': []}
        for side in (['base', 'head'] if compare else ['head']):
            row[side] = {key: {'status': 'missing', 'endpoint': endpoint}
                         for key, (_, endpoint) in LANES.items()}
        rounds.append(row)
    return {'schema': SCHEMA, 'repeats': repeats, 'rounds': rounds}


def split_projection(row):
    """Different package inputs cannot form a matched C/D pair or ratio."""
    expected = row['head']['native_split'].get('split_projection')
    if (not isinstance(expected, dict) or expected.get('schema') != 'frozen-split-projection-v2'
            or any(row[side][lane].get('split_projection') != expected
                   for side in ('head', 'base') if side in row
                   for lane in ('native_split', 'hosted_split'))):
        raise ValueError('missing or mismatched frozen split projections')
    return expected


def ratios(row):
    """Only divide legs from this round on this host, including the GHC reference."""
    split_projection(row)
    result = {}
    for side in ('head', 'base'):
        if side not in row:
            continue
        values = {k: v['wall_seconds'] for k, v in row[side].items()}
        metrics = {k + '_over_ghc': round(v / row['ghc']['wall_seconds'], 6)
                   for k, v in values.items()}
        for producer in ('hosted', 'native'):
            metrics[producer + '_split_over_fused'] = round(
                values[producer + '_split'] / values[producer + '_fused'], 6)
        for route in ('split', 'fused'):
            metrics[route + '_native_over_hosted'] = round(
                values['native_' + route] / values['hosted_' + route], 6)
        result[side] = metrics
    if 'base' in row:
        result['head_over_base'] = {
            key: round(row['head'][key]['wall_seconds'] / row['base'][key]['wall_seconds'], 6)
            for key in LANES}
    return result


def medians(rounds):
    expected = split_projection(rounds[0])
    if any(split_projection(row) != expected for row in rounds[1:]):
        raise ValueError('cannot combine rounds with different frozen split projections')
    return {side: {key: statistics.median(row['wall_ratios'][side][key] for row in rounds)
                   for key in group} for side, group in rounds[0]['wall_ratios'].items()}


def smoke(bench, run):
    # Exercise the newly linked compiler outside the timed window in every leg.
    probe = subprocess.run([run['artifacts']['emlf']['path'], '--type', '--expr', r'\x -> x'],
                           cwd=run['cold_dir'], env=bench.benchmark_env(), capture_output=True,
                           text=True, check=True, timeout=60)
    signature = probe.stdout.strip()
    if '->' not in signature:
        raise ValueError('linked emlf failed the identity function type query')
    return signature


def failure_status(exc):
    if isinstance(exc, (TimeoutError, subprocess.TimeoutExpired)) or 'wall-time limit' in str(exc):
        return 'timeout'
    if isinstance(exc, NotImplementedError):
        return 'unsupported'
    return 'failed'


def seed_failure(matrix, side, exc):
    # Hosted split shares the native seed's scheduler and GC prefix.
    for row in matrix['rounds']:
        for key in ('native_split', 'native_fused', 'hosted_split'):
            row[side][key].update(status=failure_status(exc), error=str(exc))


def measure(bench, report, output, build, checkpoint):
    """Use the same leg runners and v1 aliases for the fast gate and full matrix."""
    matrix = report.get('matrix')
    compare = report['mode'] == 'compare'
    rounds = matrix['rounds'] if matrix else [{}]
    for i, row in enumerate(rounds):
        root = output if not i else output / f'round-{i + 1}'
        sequence = order(compare, i) if matrix else [
            key for key in ALIASES if (compare or not key.startswith('base.'))
            and (report['native_requested'] or not key.endswith('native_split'))]
        for key in sequence:
            side, _, lane = key.partition('.')
            if lane:
                label = f'cold-{LANES[lane][0]}-{side}'
                directory = label + '-' + lane.split('_')[0] + '-mlf'
            else:
                label = directory = 'cold-a-ghc'
            if matrix:
                slot = row[side][lane] if lane else row['ghc']
                row['order'].append(key)
                checkpoint()
            try:
                run = build(side, lane, label, bench.ensure_cold_directory(root / directory, label))
                if matrix:
                    run['type_probe'] = smoke(bench, run)
                    if lane and run['type_probe'] != row['ghc']['type_probe']:
                        raise ValueError('linked emlf type query differs from the GHC reference')
                    run['status'] = 'passed'
                    if lane:
                        row[side][lane] = run
                    else:
                        row['ghc'] = run
            except Exception as exc:
                if matrix:
                    slot.update(status=failure_status(exc), error=str(exc))
                    checkpoint()
                raise
            if not i and key in ALIASES:
                report[ALIASES[key]] = run
            checkpoint()
            print(f"Round {i + 1} {key} wall={run['wall_seconds']:.2f}s "
                  f"cpu={run['cpu_seconds']:.2f}s peak={bench.fmt_mib(run['peak_rss_bytes'])}", flush=True)
        if matrix:
            row['wall_ratios'] = ratios(row)
            checkpoint()
    if matrix:
        matrix['median_wall_ratios'] = medians(rounds)


def split_costs(bench, run):
    """Recompute even when replaying a serialized, pre-accounting v1 matrix."""
    # The summary also runs on failed evaluations. Only task CPU is optional.
    if not all(bench._is_pos_number(run.get(k)) for k in ('wall_seconds', 'cpu_seconds')):
        raise ValueError('invalid split command totals')
    evidence = run['package_evidence']
    costs = bench.split_run.task_accounting(evidence, run['wall_seconds'], run['cpu_seconds'])
    kinds = Counter(t['id'].partition('-')[0] for t in evidence['scheduler_tasks'])
    if not kinds['library'] or kinds != Counter(
            library=run['crate_count'] - 1, runtime=1, target=1, emit=1, object=1, link=1, assemble=1):
        raise ValueError('incomplete frozen split task inventory')
    if ('scheduler_wall_seconds' in evidence) != ('task_accounting' in evidence):
        raise ValueError('partial split accounting evidence')
    if 'task_accounting' in evidence and evidence['task_accounting'] != costs:
        raise ValueError('split task accounting mismatch')
    return costs


def validate(bench, report, config):
    """Re-evaluate serialized evidence, including later rounds and both producers."""
    matrix = report['matrix']
    rounds = matrix['rounds']
    compare = report['mode'] == 'compare'
    frozen = config['frozen_source']
    cpu = report['host']['cpu_pinned']
    endpoints = {k: v[1] for k, v in LANES.items()}
    if (matrix['schema'] != SCHEMA or not report['native_requested']
            or config['matrix']['endpoints'] != endpoints
            or report['frozen_source'] != frozen or not bench._is_nonneg_int(cpu)
            or not bench._is_pos_int(matrix['repeats'])
            or not 1 <= len(rounds) == matrix['repeats'] <= config['matrix']['max_repeats']):
        raise ValueError('matrix schema, cohort, CPU or repeat count mismatch')
    used = set()
    for i, row in enumerate(rounds):
        if split_projection(row) != config['split_projection']:
            raise ValueError('split projection differs from the pinned benchmark')
        expected = order(compare, i)
        if row['order'] != expected or ('base' in row) != compare:
            raise ValueError(f'round {i + 1} has missing or unordered measurements')
        for key in expected:
            side, _, lane = key.partition('.')
            run = row[side][lane] if lane else row['ghc']
            if not i and key in ALIASES and run != report[ALIASES[key]]:
                raise ValueError(f'{key} differs from the v1 receipt')
            if (run['status'] != 'passed' or run['passed'] is not True
                    or run['cpu_pinned'] != cpu or run['jobs'] != 1
                    or not bench._is_pos_number(run['wall_seconds'])
                    or not bench._is_pos_number(run['cpu_seconds'])
                    or not bench._is_pos_int(run['peak_rss_bytes'])
                    or not bench._is_pos_int(run['sampled_process_tree_peak_rss_bytes'])
                    or '->' not in run['type_probe'] or run['type_probe'] != row['ghc']['type_probe']
                    or not bench._artifact_ok(run['artifacts']['emlf'])
                    or any(s['exit_code'] != 0 for s in run['stages'])
                    or round(sum(s['wall_seconds'] for s in run['stages']), 6) != run['wall_seconds']):
                raise ValueError(f'{key} has invalid status, timings or linked executable')
            directory = run['cold_dir']
            if not directory or directory in used:
                raise ValueError(f'{key} reuses a cold directory')
            used.add(directory)
            if not lane:
                if not bench._ghc_contract_ok(run, frozen['module_count'], True)[0]:
                    raise ValueError('invalid GHC reference')
                continue
            hosted = report[side + '_producer']
            native = report['native_producer' if side == 'head' else 'base_native_producer']
            sha = report[side + '_sha']
            digest = (native['tools']['emlf']['sha256'] if lane.startswith('native')
                      else hosted['emlf_rts_sha256'])
            expected_runtime_sha = (
                bench.runtime_tree_sha256_from_inputs(native['runtime'], native['input_sha256'])
                if 'runtime_sha256' in native
                else native['input_sha256'].get(native['runtime'])
            )
            if (native['source_commit'] != sha or run['commit_sha'] != sha
                    or native['identity'] != 'MLF/shared-haskell-v1 native-MLF'
                    or hosted['ghc_version'] != config['environment']['ghc_version']
                    or hosted['optimization'] != '2' or run['endpoint'] != endpoints[lane]
                    or not bench._is_sha256(digest) or run['producer_sha256'] != digest
                    or hosted['emlf_rts_sha256'] == native['tools']['emlf']['sha256']
                    or not bench._is_sha256(run['runtime_sha256'])
                    or not bench._is_sha256(expected_runtime_sha)
                    or ('runtime_sha256' in native and native['runtime_sha256'] != expected_runtime_sha)
                    or run['runtime_sha256'] != expected_runtime_sha
                    or run['module_count'] != frozen['module_count']
                    or run['crate_count'] != len(run['crates']) or len(run['crates']) != frozen['crate_count']
                    or sum(c['modules'] for c in run['crates']) != frozen['module_count']
                    or any(c['reused_groups'] != 0 for c in run['crates'])
                    or not bench._is_pos_int(run['fresh_groups']) or run['reused_groups'] != 0
                    or not bench._cli_contract_ok(run, 'MLF/shared-haskell-v1 native-MLF')):
                raise ValueError(f'{key} has invalid producer, route or coldness')
            if lane.endswith('_fused'):
                stages = [s['name'].split(':')[-1] for s in run['stages']]
                if (stages != ['source-to-llvm', 'llvm-to-object', 'native-link']
                        or '--steps' not in run['stages'][0]['argv']
                        or not all(bench._artifact_ok(run['artifacts'][a]) for a in ('program_ll', 'program_o'))
                        or run['runtime_object_sha256'] != hosted['runtime_object_sha256']):
                    raise ValueError(f'{key} lacks complete direct emission/link evidence')
            elif (run['schedule'] != 'split' or run['crate_layout'] != 'multi'
                  or run['link_mode'] != 'native' or run['cache_hits'] != 0
                  or not bench._artifact_ok(run['artifacts']['llvm'])
                  or len(run['stages']) != 1 or run['stages'][0]['cpu_seconds'] != run['cpu_seconds']):
                raise ValueError(f'{key} lacks cold production DAG evidence')
            else:
                split_costs(bench, run)
            if lane == 'hosted_fused' and not bench._mlf_contract_ok(run, True)[0]:
                raise ValueError('invalid hosted direct receipt')
            if lane == 'native_split' and not bench._native_contract_ok(
                    run, {'head_sha': sha, 'native_producer': native}, config)[0]:
                raise ValueError('invalid native split receipt')
        if row['wall_ratios'] != ratios(row):
            raise ValueError('wall ratios differ from the matched measurements')
    if matrix['median_wall_ratios'] != medians(rounds):
        raise ValueError('matrix median mismatch')


def summary(bench, matrix):
    count = matrix.get('repeats', 0)
    kind = 'single observation' if count == 1 else 'interleaved repeats'
    lines = ['### Frozen MLF matrix', '', f'{count} round(s), {kind}. '
             'Each wall time includes final linking. Producer preparation is excluded.', '',
             '| Round | Revision | Producer / route | Status | Wall s | CPU s | Peak RSS | Tree RSS | vs GHC |',
             '| ---: | --- | --- | --- | ---: | ---: | ---: | ---: | ---: |']
    split_rows = []
    task_rows = []
    for i, row in enumerate(matrix.get('rounds', []), 1):
        for key in order('base' in row, 0):
            side, _, lane = key.partition('.')
            run = row.get(side, {}).get(lane, {}) if lane else row.get('ghc', {})
            ratio = row.get('wall_ratios', {}).get(side, {}).get(lane + '_over_ghc')
            lines.append(f"| {i} | {side if lane else 'reference'} | {lane.replace('_', ' / ') or 'GHC -O2'} "
                         f"| {run.get('status', 'missing')} | {bench._fmt_num(run.get('wall_seconds'))} "
                         f"| {bench._fmt_num(run.get('cpu_seconds'))} | {bench.fmt_mib(run.get('peak_rss_bytes'))} "
                         f"| {bench.fmt_mib(run.get('sampled_process_tree_peak_rss_bytes'))} "
                         f"| {bench._fmt_num(ratio, '.3f', 'x') if lane else '—'} |")
            if lane.endswith('_split') and run.get('status') == 'passed':
                label = f'{i} / {side} / {lane.split("_")[0]}'
                try:
                    costs = split_costs(bench, run)
                except (KeyError, ValueError, TypeError, AttributeError, ArithmeticError):
                    # An invalid receipt must still yield a readable gate failure.
                    split_rows.append(f'| {label} | invalid evidence |')
                    continue
                wall = costs['wall_seconds_by_kind']
                parts = ' | '.join(f'{wall[k]:.3f}' for k in (
                    'library', 'target', 'emit', 'object', 'runtime', 'link', 'assemble'))
                task_rows.append(f'| {label} | {parts} |')
                cpu = costs['covered_cpu_seconds']
                measured = 'unavailable' if cpu is None else f'{cpu:.6f}'
                split_rows.append(
                    f"| {label} | {costs['covered_wall_seconds']:.6f} "
                    f"| {costs['unattributed_wall_seconds']:.6f} "
                    f"| {costs['cpu_task_count']}/{costs['task_count']} | {measured} "
                    f"| {costs['unattributed_cpu_seconds']:.6f} |")
    lines.append('')
    statistic = 'matched wall ratios' if count == 1 else 'median of matched wall ratios'
    for group, metrics in sorted(matrix.get('median_wall_ratios', {}).items()):
        label = group.replace('_over_', ' / ')
        values = [f"{k.replace('_over_', ' / ').replace('_', ' ')} {v:.3f}x"
                  for k, v in sorted(metrics.items()) if not k.endswith('_over_ghc')]
        lines.append(f"- **{label}** {statistic}, " + ', '.join(values))
    if split_rows:
        lines.extend(['', '#### Serial split task accounting (seconds)', '',
                      'Unattributed time is the package command total less covered tasks. '
                      'CPU coverage counts only positive, available scheduler task readings. '
                      'Zero placeholders and missing values stay unattributed.', '',
                      '| Round / revision / producer | Covered wall | Unattributed wall '
                      '| CPU tasks | Covered CPU | Unattributed CPU |',
                      '| --- |' + ' ---: |' * 5, *split_rows])
    if task_rows:
        lines.extend(['', 'The following wall times partition covered wall. '
                      'Library tasks include both emlf and Clang.', '',
                      '| Round / revision / producer | Library | Target | Emit | Object | Runtime | Link | Assemble |',
                      '| --- |' + ' ---: |' * 7, *task_rows])
    return lines + ['']
