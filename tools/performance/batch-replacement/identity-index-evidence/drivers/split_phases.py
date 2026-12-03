"""Attribute compiler child allocation and CPU to the actual native-build commands."""
import argparse
import ast
from collections import Counter, defaultdict
import csv
import hashlib
import json
from pathlib import Path, PurePosixPath
import re
import shlex
import sys
import tarfile

parser = argparse.ArgumentParser()
parser.add_argument('archive')
parser.add_argument('--receipt', type=Path, help='verify every package report and child RTS file against its cold leg')
parser.add_argument('--tasks', type=Path, help='write per-task scheduler measurements as a CSV')
args = parser.parse_args()
fields = ['bytes allocated', 'total_cpu_seconds', 'mut_cpu_seconds', 'GC_cpu_seconds', 'total_wall_seconds']
values = defaultdict(lambda: {field: 0 for field in fields})
counts = defaultdict(Counter)
reports = {}
program_directories = defaultdict(set)
with tarfile.open(args.archive) as archive:
    for name in archive.getnames():
        parts = PurePosixPath(name).parts
        if parts[-1] == 'build-report.json':
            leg, = (p for p in parts if re.fullmatch(r'[0-9]+[AB]', p))
            raw = archive.extractfile(name).read()
            assert leg not in reports, leg
            reports[leg] = (json.loads(raw), hashlib.sha256(raw).hexdigest())
            continue
        if not name.endswith('.rts'):
            continue
        data = archive.extractfile(name).read().decode()
        command = shlex.split(data.splitlines()[0])
        phase = command[command.index('--emit') + 1] if '--emit' in command else command[1]
        stats = dict(ast.literal_eval(data[data.index('['):]))
        leg, = (part for part in parts if re.fullmatch(r'[0-9]+[AB]', part))
        counts[leg][phase] += 1
        program_directories[leg].add(PurePosixPath(command[0]).parent.name)
        totals = values[(leg, phase)]
        for field in fields:
            parse = int if field == 'bytes allocated' else float
            totals[field] += parse(stats[field])
if args.receipt:
    receipt = json.loads(args.receipt.read_bytes())
    assert receipt['complete'] and receipt['schedule'] in ('ABBA', 'BAAB')
    legs = {str(r['index']) + r['leg']: r for r in receipt['samples']}
    assert set(legs) == set(reports) == set(counts)
    for leg, sample in legs.items():
        package, report_hash = reports[leg]
        assert report_hash == sample['package_report_sha256']
        assert package['complete'] and package['build_strategies'] == [
            {'target': 'emlf', 'crate-layout': 'multi', 'schedule': 'split', 'link-mode': 'native'}]
        assert len(package['builds']) == 24 and all(not row['cached'] for row in package['builds'])
        crates = package['crates']
        assert len(crates) == 10 and all(not c['outer_cached'] for c in crates)
        validations = [c['validation'] for c in crates]
        assert all(v['cache_source'] == 'dependency-receipts' for v in validations)
        assert sum(v['reused_objects'] for v in validations) == 49
        for field in ('inferred_groups', 'reused_groups'):
            assert sum(c['queries'][field] for c in crates) == sample['queries'][field]
        assert sample['queries'] == {'inferred_groups': 7019, 'reused_groups': 0}
        for tool in ('manager', 'clang'):
            assert package['toolchain'][tool]['sha256'] == receipt[tool + '_sha256']
        assert PurePosixPath(package['toolchain']['compiler']['path']).parent.name in program_directories[leg]
        assert len(program_directories[leg]) == 1
        assert counts[leg] == {'--help': 1, '--implementation-identity': 1, 'checked': 9, 'library-llvm': 9, 'llvm': 1}
        assert sum(counts[leg].values()) == sample['compiler_rts_processes']
        assert sum(values[leg, phase]['bytes allocated'] for phase in counts[leg]) == sample['compiler_allocated_bytes']
        scheduler, = package['scheduler_results']
        assert scheduler['complete'] and scheduler['exit_code'] == 0
        assert scheduler['jobs'] == scheduler['maximum_parallel_jobs'] == 1
        assert all(task['state'] == 'succeeded' and task['exit_code'] == 0 for task in scheduler['tasks'])
if args.tasks:
    columns = ['id', 'cpu_seconds', 'wall_seconds', 'peak_rss_bytes', 'aggregate_peak_rss_bytes']
    with args.tasks.open('w', newline='') as target:
        tasks = csv.writer(target, lineterminator='\n')
        tasks.writerow(['leg', *columns])
        for leg, (package, _) in sorted(reports.items()):
            for scheduler in package['scheduler_results']:
                for task in scheduler['tasks']:
                    tasks.writerow([leg, *[task[c] for c in columns]])
writer = csv.writer(sys.stdout, lineterminator='\n')
writer.writerow(['leg', 'phase', *fields])
for (leg, phase), totals in sorted(values.items()):
    writer.writerow([leg, phase, *[totals[field] for field in fields]])
