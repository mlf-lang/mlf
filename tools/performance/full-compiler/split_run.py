"""Measure a Linux production package build on one CPU with an explicit cache."""
import argparse
from collections import Counter
import csv
import hashlib
import json
import math
import os
from pathlib import Path
import shutil
import subprocess
import sys


def digest(path):
    with path.open('rb') as source:
        return hashlib.file_digest(source, 'sha256').hexdigest()


def _seconds(value):
    if type(value) not in (int, float) or not math.isfinite(value) or value < 0:
        raise ValueError('invalid split timing')
    return value


def _remaining(total, covered):
    # Command totals are rounded to microseconds.
    difference = round(_seconds(total) - covered, 6)
    if difference < 0:
        raise ValueError('split task costs exceed their enclosing measurement')
    return difference


def task_accounting(evidence, wall_seconds, cpu_seconds):
    """Partition one serial package command. Older projections lack scheduler boundaries."""
    tasks = evidence['scheduler_tasks']
    scheduler = (_seconds(evidence['scheduler_wall_seconds'])
                 if 'scheduler_wall_seconds' in evidence else None)
    if not tasks or not isinstance(tasks, list):
        raise ValueError('missing split tasks')
    seen = set()
    intervals = []
    by_kind = Counter()
    costs = []
    for task in tasks:
        name = task['id']
        if not isinstance(name, str) or not name.strip() or name in seen:
            raise ValueError('invalid or duplicate split task')
        seen.add(name)
        wall = _seconds(task['wall_seconds'])
        by_kind[name.partition('-')[0]] += wall
        if scheduler is not None or 'started_seconds' in task or 'finished_seconds' in task:
            start = _seconds(task['started_seconds'])
            end = _seconds(task['finished_seconds'])
            if scheduler is None or end < start or end > scheduler or abs(end - start - wall) > 1e-6:
                raise ValueError('inconsistent split task interval')
            intervals.append((start, end))
        # In-process Scheduler.taskJson writes a placeholder zero. Keep the raw
        # value, but only credit positive, available per-task observations.
        cpu = task.get('cpu_seconds')
        available = task.get('cpu_available', True)
        if not isinstance(available, bool):
            raise ValueError('invalid split CPU availability')
        if cpu is not None and _seconds(cpu) > 0 and available:
            costs.append(cpu)
    intervals.sort()
    if any(b[0] < a[1] for a, b in zip(intervals, intervals[1:])):
        raise ValueError('overlapping serial split tasks')
    covered = math.fsum(by_kind.values())
    covered_cpu = math.fsum(costs)
    result = dict(task_count=len(tasks), wall_seconds_by_kind={k: round(v, 6) for k, v in by_kind.items()},
                  covered_wall_seconds=round(covered, 6), cpu_task_count=len(costs),
                  covered_cpu_seconds=round(covered_cpu, 6) if costs else None,
                  cpu_source='scheduler_results[].tasks[].cpu_seconds')
    if scheduler is not None:
        result['scheduler_gap_seconds'] = _remaining(scheduler, covered)
    if wall_seconds is not None:
        result['unattributed_wall_seconds'] = _remaining(wall_seconds, covered)
        if scheduler is not None:
            result['outside_scheduler_seconds'] = _remaining(wall_seconds, scheduler)
    if cpu_seconds is not None:
        result['unattributed_cpu_seconds'] = _remaining(cpu_seconds, covered_cpu)
    return result


def report_evidence(report, targets, cache_state, runner_hash, link_mode='native',
                    *, wall_seconds=None, cpu_seconds=None):
    expected = [{'target': name, 'schedule': 'split', 'crate-layout': 'multi',
                 'link-mode': link_mode} for name in sorted(targets)]
    if sorted(report['build_strategies'], key=lambda x: x['target']) != expected:
        raise ValueError('package report does not confirm the requested strategy')
    # A split build schedules all requested targets in a single DAG.
    plan, = report['scheduler']
    execution, = report['scheduler_results']
    if (not report['complete'] or execution['jobs'] != 1 or execution['maximum_parallel_jobs'] != 1
            or execution['complete'] is not True or execution['exit_code'] != 0):
        raise ValueError('incomplete or parallel scheduler run')
    if plan['helper']['sha256'] != runner_hash:
        raise ValueError('package scheduler used a different runner')
    if (any(not plan[key] or plan[key] != execution[key] for key in ('invocation_id', 'plan_digest'))
            or [j['id'] for j in plan['jobs']] != [t['id'] for t in execution['tasks']]
            or any(j['kind'] != j['id'].partition('-')[0] for j in plan['jobs'])):
        raise ValueError('split tasks do not match the scheduler plan')
    if any(c['exit_code'] for c in report['commands']):
        raise ValueError('a package subprocess failed')
    hits = sum(b['cached'] for b in report['builds'])
    counts = Counter()
    for c in report['crates']:
        queries = c['queries']
        for field in ('group_count', 'inferred_groups', 'reused_groups'):
            counts[field] += queries[field]
    if cache_state == 'cold' and (not counts['group_count'] or
                                  hits or counts['reused_groups'] or
                                  counts['group_count'] != counts['inferred_groups']):
        raise ValueError('cold build did not infer all groups from an empty cache')
    if any(t['exit_code'] != 0 or t['state'] != 'succeeded' for t in execution['tasks']):
        raise ValueError('a scheduled task did not succeed')
    tasks = []
    for task in execution['tasks']:
        row = {key: task[key] for key in ('id', 'started_seconds', 'finished_seconds', 'wall_seconds',
                                          'peak_rss_bytes', 'aggregate_peak_rss_bytes')}
        row.update({key: value for key, value in task.items() if key == 'pid' or key.startswith('cpu_')})
        tasks.append(row)
    modes = Counter((d['stage'], d['mode']) for d in report['dependency_modes'])
    evidence = dict(cache_hits=hits, cache_lookups=len(report['builds']), queries=dict(counts),
                    dependency_modes=[dict(stage=stage, mode=mode, count=n)
                                      for (stage, mode), n in sorted(modes.items())],
                    scheduler_tasks=tasks, scheduler_wall_seconds=_seconds(execution['wall_seconds']))
    evidence['task_accounting'] = task_accounting(evidence, wall_seconds, cpu_seconds)
    return evidence


def main():
    from split_workload import source_roots

    parser = argparse.ArgumentParser(description=__doc__)
    for name in ('manifest', 'compiler', 'manager', 'runner', 'clang', 'runtime',
                 'cache', 'build-dir', 'output'):
        parser.add_argument('--' + name, type=Path, required=True)
    parser.add_argument('--cpu', type=int, required=True)
    parser.add_argument('--cache-state', choices=('cold', 'warm'), required=True)
    parser.add_argument('--target', action='append', required=True)
    parser.add_argument('--link-mode', choices=('native', 'ir'), default='native',
                        help='dependency linking strategy for the production split scheduler')
    args = parser.parse_args()
    root = Path(__file__).resolve().parents[3]
    sampler = root / 'tools/profile/measure-process-tree.py'
    manifest = args.manifest.resolve(strict=True)
    workload = manifest.with_name('workload.json')
    if workload.is_file():
        source_roots(workload.parent, json.loads(workload.read_bytes())['modules'])
    lock = manifest.with_name('mlf.lock')
    compiler, manager, runner, clang, runtime = (
        path.resolve(strict=True) for path in
        (args.compiler, args.manager, args.runner, args.clang, args.runtime))
    cache, build, output = (p.resolve() for p in (args.cache, args.build_dir, args.output))
    if any(a.is_relative_to(b) or b.is_relative_to(a)
           for a, b in ((cache, build), (output, cache), (output, build))):
        parser.error('cache, build products, and measurement output require separate directories')
    if output.exists() or args.cpu not in os.sched_getaffinity(0):
        parser.error('select a fresh output directory and an available CPU')
    cache_populated = cache.is_dir() and any(cache.iterdir())
    if cache_populated != (args.cache_state == 'warm'):
        parser.error('cache contents do not match the requested starting state')
    if args.cache_state == 'cold' and build.exists() and any(build.iterdir()):
        parser.error('a cold build requires a fresh product directory')
    env = {**os.environ, 'MLF_BUILD_RUNNER': str(runner)}
    identities = [subprocess.check_output([p, '--implementation-identity'], env=env,
                                          text=True).strip() for p in (compiler, manager)]
    if identities[0] != identities[1] or identities[0] not in (
            'MLF/shared-haskell-v1 GHC', 'MLF/shared-haskell-v1 native-MLF'):
        parser.error('compiler and package manager must belong to the same producer lane')
    package = [manager, '--manifest', manifest, '--compiler', compiler, '--runtime', runtime,
               '--clang', clang, '--cache-dir', cache, '--build-dir', build, '--locked',
               '--jobs', '1', '--timeout', '21600', 'build', '--crate-layout', 'multi',
               '--schedule', 'split', '--link-mode', args.link_mode]
    for target in args.target:
        package.extend(['--target', target])
    command = [sys.executable, '-B', sampler, '--source-root', root, '--report-root', build,
               '--cache-dir', cache, '--output', output, '--label', '/'.join([identities[0], args.cache_state])]
    for tool in (compiler, manager, runner, clang):
        command.extend(['--tool', tool])
    command.extend(['--', shutil.which('taskset') or 'taskset', '-c', str(args.cpu), *package])
    status = subprocess.run(command, env=env, check=False).returncode
    if status:
        raise SystemExit(status)
    result = json.loads((output / 'result.json').read_bytes())
    report = json.loads((build / 'build-report.json').read_bytes())
    if not report['complete'] or not result['command_started'] or result['returncode'] != 0:
        raise ValueError('missing successful command or package report')
    toolchain = report['toolchain']
    for name, path in [('compiler', compiler), ('manager', manager), ('clang', clang)]:
        if toolchain[name]['sha256'] != digest(path):
            raise ValueError(f'unexpected {name} in package report')
    if toolchain['implementation-identity'] != identities[0]:
        raise ValueError('unexpected producer identity in package report')
    products = {}
    for item in report['pending-publications']:
        if item['name'] in args.target:
            actual = digest(build / 'bin' / item['name'])
            if actual != item['files']['program']:
                raise ValueError('published program differs from the admitted artifact')
            products[item['name']] = actual
    if set(products) != set(args.target):
        raise ValueError('incomplete executable inventory')
    with (output / 'samples.csv').open() as samples:
        individual = max((int(p.rsplit(':', 1)[1]) for row in csv.DictReader(samples)
                          for p in row['processes'].split(';') if p), default=0)
    evidence = report_evidence(report, args.target, args.cache_state, digest(runner), args.link_mode,
                               wall_seconds=result['wall_seconds'], cpu_seconds=result['process_tree_cpu_seconds'])
    context = json.loads((output / 'context.json').read_bytes())
    receipt = dict(producer=identities[0], source_commit=context['source_commit'],
                   tool_sha256={name: digest(path) for name, path in
                                [('compiler', compiler), ('manager', manager), ('clang', clang),
                                 ('runner', runner), ('runtime', runtime)]},
                   workload_sha256=digest(workload) if workload.is_file() else None,
                   schedule='split', crate_layout='multi', **evidence,
                   link_mode=args.link_mode, cache_state=args.cache_state, cpu=args.cpu,
                   targets=args.target, lock_sha256=digest(lock) if lock.is_file() else None,
                   manifest_sha256=digest(manifest),
                   products=products, package_report_sha256=digest(build / 'build-report.json'),
                   sampler_result_sha256=digest(output / 'result.json'),
                   wall_seconds=result['wall_seconds'], cpu_seconds=result['process_tree_cpu_seconds'],
                   sampled_peak_individual_rss_bytes=individual,
                   sampled_process_tree_peak_rss_bytes=result['sampled_process_tree_peak_rss_bytes'])
    (output / 'split-receipt.json').write_text(json.dumps(receipt, indent=2) + '\n')


if __name__ == '__main__':
    main()
