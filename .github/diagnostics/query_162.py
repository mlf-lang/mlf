"""One-shot comparison only; never part of a release or PR gate."""
import hashlib
import json
import os
from pathlib import Path
import resource
import sys
import time

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / 'tools/shared'))
import test_query_json as query

OUT = ROOT / '.mlf-build/study-query'
LIVE = OUT / 'current'
PRODUCER = ROOT / '.mlf-build/shared-ghc/receipt.json'
SEQUENCE = ['AB', 'BA', 'BA', 'AB']


def need(test, error):
    if not test:
        raise ValueError(error)


def save(path, report):
    tmp = path.with_suffix('.tmp')
    tmp.write_text(json.dumps(report, indent=2) + '\n')
    tmp.replace(path)


def identity():
    data = query.authenticate_build(PRODUCER, PRODUCER.parent / 'bin', ROOT, allow_transferred=False)
    need(data['producer_host'] == 'GHC' and data['ghc_jobs'] == 4 and data['optimization'] == '2', 'wrong producer')
    need('object_cache' not in data, 'source preparation not cold')
    return {'producer': query.sha(PRODUCER), 'ghc': data['ghc'], 'cc': data['cc'],
            'ghc_settings': data['ghc_settings'], 'ghc_info': data['ghc_info_sha256'],
            'packages': data['package_database_sha256'], 'host': query.sha(query.HOST),
            'query': query.sha(query.SOURCE), 'script': query.sha(Path(query.__file__)),
            'template': query.sha(query.TEMPLATE)}


def tick():
    child = resource.getrusage(resource.RUSAGE_CHILDREN)
    return time.perf_counter(), time.process_time() + child.ru_utime + child.ru_stime


def record_command(row):
    label = row['name']
    argv = list(row['argv'])
    host = label in ('build-host-O0', 'build-host-O2')
    if host:
        argv[2] = '<measured jobs>'
    # Parallel GHC progress lines may differ; test outputs still match byte-for-byte.
    return (label, argv, row['cwd'], row['environment_overrides'], row['exit_code'], row['timeout_seconds'], row['state'],
            None if host else row['stdout_sha256'], row['stderr_sha256'])


def leg(block, mode, producer):
    target = OUT / f'{block}-{mode}'
    need(not LIVE.exists() and not target.exists(), 'workspace not fresh')
    jobs = '-j1' if mode == 'A' else '-j4'
    original, argv = query.CommandRunner, sys.argv
    observed = []

    class Trial(original):
        def run(self, name, command, **kwargs):
            if name in ('build-host-O0', 'build-host-O2'):
                level = name[-1]
                need(command[:4] == [producer['ghc']['path'], '--make', '-j1', '-O' + level] and
                     all(not str(a).startswith('-j') for a in command[3:]) and
                     kwargs['timeout'] == 360, 'host command drift')
                observed.append(level)
                command = [*command[:2], jobs, *command[3:]]
            return super().run(name, command, **kwargs)

    try:
        query.CommandRunner = Trial
        sys.argv = [query.__file__, '--build-receipt', str(PRODUCER), '--output', str(LIVE)]
        wall, cpu = tick()
        query.main()
        end_wall, end_cpu = tick()
    finally:
        query.CommandRunner, sys.argv = original, argv
    need(observed == ['0', '2'], 'wrong host inventory')
    record = json.loads((LIVE / 'receipt.json').read_bytes())
    need(record['complete'] and record['producer_sha256'] == producer['producer'] and
         record['host_optimizations'] == ['0', '2'] and record['strings_per_host'] == 4705 and
         record['scalars_per_host'] == 1112064 and record['host_demand_controls'] == 4 and
         record['native_executions'] == 112 and len(record['artifacts']) == 10, 'missing checks')
    rows = record['commands']
    errors = [f'error-O{o}-{k}' for o in '02' for k in ('position', 'value', 'bounds')]
    need(len(rows) == 123 and all(r['state'] == 'passed' and r['exit_code'] in [0, 1] for r in rows)
         and [r['name'] for r in rows if r['exit_code']] == errors, 'unexpected commands')
    units = {}
    for level in '02':
        root = LIVE / ('host-O' + level)
        files = sorted(p for p in root.rglob('*') if p.suffix in ('.o', '.hi'))
        modules = {p.relative_to(root).with_suffix('') for p in files}
        need(len(modules) > 1 and len(files) == 2 * len(modules), 'host inventory incomplete')
        for p in files:
            need(p.is_file() and not p.is_symlink() and p.stat().st_size, 'missing host file')
            units[str(p.relative_to(LIVE))] = query.sha(p)
    inventory = {'inputs': record['inputs'], 'artifacts': record['artifacts'],
                 'sources': record['native_extraction'], 'configuration': record['native_configuration'],
                 'commands': [record_command(row) for row in rows], 'units': units}
    meta = {'block': block, 'mode': mode, 'jobs': jobs, 'wall_s': end_wall - wall, 'cpu_s': end_cpu - cpu,
            'ghc': {row['name']: [row['seconds'], row['child_cpu']['total_seconds']]
                    for row in rows if row['name'].startswith('build-host-O')},
            'receipt': query.sha(LIVE / 'receipt.json'), 'units': units}
    LIVE.rename(target)
    return meta, inventory


def main():
    need(not sys.flags.optimize, 'disabled query assertions')
    OUT.mkdir(parents=True, exist_ok=False)
    report = {'scope': 'diagnostic only; single runner, cold GHC probe outputs; not gate latency',
              'source': os.environ.get('GITHUB_SHA'), 'cpus': sorted(os.sched_getaffinity(0)),
              'sequence': SEQUENCE, 'complete': False, 'runs': []}
    reference = None
    save(OUT / 'summary.json', report)
    try:
        need(len(report['cpus']) >= 4, 'requires four available cores')
        producer = identity()
        report['producer'] = producer
        for block, order in enumerate(SEQUENCE, 1):
            for mode in order:
                meta, inventory = leg(block, mode, producer)
                if reference is None:
                    reference = inventory
                meta['differences'] = [k for k in reference if inventory[k] != reference[k]]
                report['runs'].append(meta)
                save(OUT / 'summary.json', report)
                print(block, mode, meta['ghc'], meta['wall_s'], meta['cpu_s'], meta['differences'], flush=True)
                need(identity() == producer, 'producer drift')
                need('inputs' not in meta['differences'] and 'configuration' not in meta['differences']
                     and 'sources' not in meta['differences'], 'input drift')
        need(not any(r['differences'] for r in report['runs']), 'mismatched outputs or actions')
        report['complete'] = True
    except BaseException as error:
        report['error'] = {'type': type(error).__name__, 'message': str(error)}
        raise
    finally:
        save(OUT / 'summary.json', report)


if __name__ == '__main__':
    main()
