#!/usr/bin/env python3
"""Recheck raw or archived Darwin arm64 products and compare two matched batches."""

import argparse
import json
from pathlib import Path
from statistics import median
import sys

import benchmark as bench
import artifact_replay as replay


def cohort(report):
    hosted = report['head_producer']
    seeds = [report['native_producer'], report['backend_matrix']['direct_seed']]
    return {
        'head_sha': report['head_sha'], 'config': report['config_sha256'],
        'host': report['host'], 'toolchain': report['toolchain'],
        'hosted': {k: hosted[k] for k in ('receipt_sha256', 'emlf_sha256', 'emlf_rts_sha256',
                                         'runtime_object_sha256', 'ncg')},
        'seeds': [{name: seed['tools'][name]['sha256'] for name in ('emlf', 'mlfpkg', 'runner')}
                  for seed in seeds],
    }


def stages(run):
    if 'package_evidence' not in run:
        return {stage['name'].split(':')[-1]: stage['wall_seconds'] for stage in run['stages']}
    costs = bench.matrix.split_costs(bench, run)
    return dict(costs['wall_seconds_by_kind'], unattributed=costs['unattributed_wall_seconds'])


def spread(values):
    center = median(values)
    return dict(median=center, minimum=min(values), maximum=max(values),
                median_absolute_deviation=median(abs(v - center) for v in values))


def compare(first, second):
    batches = first, second
    if (any(r['matrix']['repeats'] != 4 for r in batches) or cohort(first) != cohort(second)
            or first['timestamp_utc'] == second['timestamp_utc']):
        raise ValueError('expected two independent four-round batches with identical source, host and tools')
    runs = {cell: [] for cell in bench.backend_matrix.CELLS}
    directories = set()
    for report in batches:
        for cell, matrix in bench.backend_matrix.cells(report).items():
            for item in matrix['rounds']:
                runs[cell].append(item['head'])
                for run in [*item['head'].values(), *([item['ghc']] if cell == 'AA' else [])]:
                    if run['cold_dir'] in directories:
                        raise ValueError('repeated cold directory across batches')
                    directories.add(run['cold_dir'])
    output = {}
    for lane in bench.matrix.LANES:
        base = [row[lane] for row in runs['AA']]
        output[lane] = {
            'AA_variation': {m: spread([r[m] for r in base]) for m in bench.backend_matrix.METRICS},
            'cells': {},
        }
        for cell, table in runs.items():
            data = [row[lane] for row in table]
            breakdowns = [stages(run) for run in data]
            output[lane]['cells'][cell] = {
                'paired_ratios_over_AA': {
                    m: spread([sample[m] / ref[m] for sample, ref in zip(data, base, strict=True)])
                    for m in bench.backend_matrix.METRICS},
                'stage_wall_medians': {stage: median(cost[stage] for cost in breakdowns)
                                       for stage in breakdowns[0]},
                'per_batch': [r['backend_matrix']['results'][cell][lane] for r in batches],
            }
    return dict(cohort=cohort(first), observations_per_cell=8, cold_builds=len(directories), lanes=output)


def load(path, config, config_hash, require_m4):
    report = bench.load_json_unique(path)
    if (report['mode'] != 'trend' or report.get('complete') is not True or report.get('error')
            or report['host']['os'] != 'darwin' or report['host']['machine'] != 'arm64'
            or report['config_sha256'] != config_hash or not report.get('matrix_requested')
            or not bench.evaluate_gate(report, config, mode='trend')['passed']):
        raise ValueError(f'invalid or incomplete arm64 trend receipt: {path}')
    if require_m4 and not report['host'].get('cpu_model', '').startswith('Apple M4'):
        raise ValueError(f'missing M4 hardware attestation: {path}')
    return report


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('first', type=Path)
    parser.add_argument('second', type=Path, nargs='?')
    parser.add_argument('--config', type=Path, default=bench.DEFAULT_CONFIG)
    parser.add_argument('--require-m4', action='store_true')
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument('--reports-only', action='store_true', help='Skip raw product and archive checks')
    mode.add_argument('--codesign', action='store_true',
                      help='Verify each executable with Darwin codesign in a private temporary directory')
    args = parser.parse_args()
    config = bench.load_json_unique(args.config)
    paths = [args.first] + ([args.second] if args.second else [])
    reports = [load(p, config, bench.sha256_file(args.config), args.require_m4) for p in paths]
    output = dict(schema='frozen-arm64-audit-v1', reports_only=args.reports_only, signatures=args.codesign,
                  reports=[{'path': str(p.resolve()), 'sha256': bench.sha256_file(p)} for p in paths])
    if args.second:
        output['comparison'] = compare(*reports)
    if not args.reports_only:
        output['products'] = []
        for report, p in zip(reports, paths, strict=True):
            print(f'Checking cold products for {p}', file=sys.stderr)
            output['products'].append(replay.verify(report, p.parent, args.codesign))
    print(json.dumps(output, indent=2, sort_keys=True, allow_nan=False))


if __name__ == '__main__':
    main()
