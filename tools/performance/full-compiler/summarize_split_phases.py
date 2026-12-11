"""Summarize one completed split_run.py directory without rerunning the build."""
import argparse
from collections import Counter
import csv
import hashlib
import json
import math
from pathlib import Path


def digest(path):
    with path.open('rb') as stream:
        return hashlib.file_digest(stream, 'sha256').hexdigest()


def read(path):
    return json.loads(path.read_bytes())


def elapsed(value):
    value = float(value)
    if not math.isfinite(value) or value < 0:
        raise ValueError('invalid elapsed time')
    return value


def classify(processes, compiler, manager, toolchain):
    names = set()
    for item in filter(None, processes.split(';')):
        pid, _, rest = item.partition(':')
        name, sep, rss = rest.rpartition(':')
        if not pid.isdecimal() or not sep or not name or not rss.isdecimal():
            raise ValueError('unexpected sampler process row')
        names.add(name)
    if names & toolchain or any(n.startswith('clang-') and n[6:].isdecimal() for n in names):
        return 'clang_or_linker'
    if compiler in names:
        return 'emlf'
    if names == {manager}:
        return 'package_manager_only'
    return 'unclassified'


def sampled_wall(samples, wall, compiler, manager, toolchain):
    wall = elapsed(wall)
    totals = Counter()
    start = 0.0
    previous = None
    previous_kind = 'unclassified'
    for row in samples:
        now = elapsed(row['elapsed_seconds'])
        if now > wall or (previous is not None and now < previous):
            raise ValueError('sample times outside the measured interval or out of order')
        kind = classify(row['processes'], compiler, manager, toolchain)
        if previous is not None:
            boundary = (previous + now) / 2
            totals[previous_kind] += boundary - start
            start = boundary
        previous, previous_kind = now, kind
    totals[previous_kind] += wall - start
    return {k: totals[k] for k in ('emlf', 'clang_or_linker', 'package_manager_only', 'unclassified')}


def scheduler_tasks(report):
    tasks = []
    for run in report['scheduler_results']:
        if run['jobs'] != 1 or run['maximum_parallel_jobs'] > 1 or not run['complete'] or run['exit_code'] != 0:
            raise ValueError('expected a completed serial scheduler run')
        for task in run['tasks']:
            if task['state'] != 'succeeded' or task['exit_code'] != 0:
                raise ValueError('expected successful tasks')
            keys = ('cpu_seconds', 'peak_rss_bytes', 'aggregate_peak_rss_bytes')
            # Package.Scheduler.taskJson writes PID zero and three placeholder
            # zeros for tasks executed in the manager process.
            placeholders = task['pid'] == 0 and all(task[k] == 0 for k in keys)
            tasks.append(dict(id=task['id'], wall_seconds=task['wall_seconds'],
                              **{k: None if placeholders else task[k] for k in keys}))
    return tasks


def summary(directory):
    receipt = read(directory / 'split-receipt.json')
    if receipt['schedule'] != 'split' or receipt['crate_layout'] != 'multi':
        raise ValueError('expected a multi-crate split receipt')
    result_file = directory / 'result.json'
    if digest(result_file) != receipt['sampler_result_sha256']:
        raise ValueError('sampler result does not match the split receipt')
    result = read(result_file)
    if result['returncode'] != 0 or result['command_returncode'] != 0:
        raise ValueError('expected a successful build')
    if (result['wall_seconds'] != receipt['wall_seconds'] or
            result['process_tree_cpu_seconds'] != receipt['cpu_seconds']):
        raise ValueError('sampler and receipt times differ')
    # Use only the recorded package snapshot with the digest in the receipt.
    reports = (directory / 'reports').resolve()
    report_hash = receipt['package_report_sha256']
    for entry in read(directory / 'report-index.json'):
        if entry['sha256'] == report_hash:
            report = (directory / entry['saved']).resolve()
            if report.parent != reports or digest(report) != report_hash:
                raise ValueError('invalid package report snapshot')
            break
    else:
        raise ValueError('matching package report was not retained')
    package = read(report)
    if not package['complete']:
        raise ValueError('expected a final package report')
    context = read(directory / 'context.json')
    def command_name(tool):
        paths = [Path(p).name for p, data in context['tools'].items()
                 if data['sha256'] == receipt['tool_sha256'][tool]]
        if len(set(paths)) != 1:
            raise ValueError(f'ambiguous or missing {tool} executable')
        # Linux task comm has at most 15 bytes. Sampler names outside the
        # known compiler and linker set are retained in the unclassified bin.
        return paths[0].encode()[:15].decode(errors='replace')
    compiler, manager, clang = map(command_name, ('compiler', 'manager', 'clang'))
    if len({compiler, manager, clang}) != 3:
        raise ValueError('ambiguous sampled process names')
    toolchain = {clang, 'clang', 'ld', 'ld.bfd', 'ld.gold', 'ld.lld', 'lld', 'as', 'cc1'}
    # A versioned Clang comm can differ from the configured executable name.
    samples = directory / 'samples.csv'
    with samples.open(newline='', encoding='utf8') as stream:
        rows = list(csv.DictReader(stream))
    tree_peak = max((int(row['tree_rss_bytes']) for row in rows), default=0)
    individual_peak = max((int(item.rpartition(':')[2]) for row in rows
                           for item in row['processes'].split(';') if item), default=0)
    if (tree_peak != result['sampled_process_tree_peak_rss_bytes'] or
            tree_peak != receipt['sampled_process_tree_peak_rss_bytes'] or
            individual_peak != receipt['sampled_peak_individual_rss_bytes']):
        raise ValueError('sampled memory peaks differ from the retained measurements')
    phases = sampled_wall(rows, result['wall_seconds'], compiler, manager, toolchain)
    return dict(workload_sha256=receipt['workload_sha256'], cache_state=receipt['cache_state'],
                wall_seconds=result['wall_seconds'], cpu_seconds=result['process_tree_cpu_seconds'],
                sampled_process_tree_peak_rss_bytes=result['sampled_process_tree_peak_rss_bytes'],
                sampled_wall_seconds_by_process=phases, samples=len(rows),
                sample_interval_seconds=context['sample_interval_seconds'],
                samples_sha256=digest(samples), sampler_result_sha256=receipt['sampler_result_sha256'],
                package_report_sha256=report_hash, scheduler_tasks=scheduler_tasks(package))


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('directory', type=Path, help='directory containing split-receipt.json')
    args = parser.parse_args()
    print(json.dumps(summary(args.directory), indent=2))
