"""One-shot #162 measurement, not a test pass or producer publication.

A uses the ordinary direct Clang path, B uses #378, and C uses #378 only at
O2. Each of the six possible orders appears exactly once. All arms use the
same authenticated producer and the exact unmodified #378 command runner.
"""
import hashlib
import itertools
import json
import os
from pathlib import Path
import resource
import shlex
import shutil
import subprocess
import sys
import time

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / 'tools/shared'))
import test_direct as direct

ORDER = [
    ('ordered-map', 2, 'compile-runtime'),
    ('bulk-crc', 2, 'compile-runtime'),
    ('query-json', 0, 'compile-runtime-O0'),
    ('query-json', 2, 'compile-runtime-O2'),
    ('utf8-length', 0, 'compile-runtime-O0'),
    ('utf8-length', 2, 'compile-runtime-O2'),
    ('byte-array-equal', 0, 'compile-runtime-O0'),
    ('byte-array-equal', 2, 'compile-runtime-O2'),
    ('candidate-selection', 2, 'runtime'),
]
STORE = ROOT / '.mlf-build/measure-378'
PRODUCER = ROOT / '.mlf-build/shared-ghc/receipt.json'
SOURCE = ROOT / 'runtime/mlf_runtime.c'


def require(condition, message):
    if not condition:
        raise ValueError(message)


def write(path, data):
    tmp = path.with_suffix('.new')
    tmp.write_text(json.dumps(data, indent=2) + '\n')
    tmp.replace(path)


def tick():
    child = resource.getrusage(resource.RUSAGE_CHILDREN)
    return time.perf_counter(), time.process_time() + child.ru_utime + child.ru_stime


def elapsed(start):
    return [x - y for x, y in zip(tick(), start)]


def authenticate():
    build = direct.authenticate_build(PRODUCER, PRODUCER.parent / 'bin', ROOT, allow_transferred=False)
    require(build['producer_host'] == 'GHC' and build['optimization'] == '2', 'wrong producer')
    require(build['ghc_jobs'] == 4 and 'object_cache' not in build, 'unexpected producer preparation')
    return {**direct.identified(PRODUCER), 'host': build['producer_host'], 'optimization': build['optimization']}


def flags(driver, level):
    return [driver, '-O' + str(level), '-std=c11', '-I' + str(ROOT / 'runtime')]


def probe(args):
    command = subprocess.run(args, cwd=ROOT, capture_output=True, check=True, timeout=30)
    require(not command.stderr, 'unexpected probe diagnostic')
    return command.stdout


def identity(driver):
    result = {
        'driver': direct.identified(driver), 'source': direct.identified(SOURCE),
        'target': probe([driver, '-dumpmachine']).decode().strip(),
        'version': probe([driver, '--version']).decode(), 'variants': {},
    }
    for level in (0, 2):
        args = flags(driver, level)
        body = probe([*args, '-E', '-dD', str(SOURCE)])
        dep = probe([*args, '-M', '-MT', 'test-driver', str(SOURCE)]).decode()
        headers = shlex.split(dep.replace(chr(92) + chr(10), ' ').split(':', 1)[1])
        require(str(SOURCE) in headers and len(headers) > 1, 'missing dependency closure')
        result['variants'][str(level)] = {
            'flags': args[1:],
            'expanded': hashlib.sha256(body).hexdigest(),
            'headers': {path: direct.sha(path) for path in headers},
        }
    return result


def campaign(number, lane, driver, report):
    root = STORE / (str(number) + lane)
    root.mkdir()
    # This records identity only, not previous suite outcomes.
    write(root / 'receipt.json', {'complete': False, 'diagnostic': True, 'producer': report['producer']})
    cache = root / 'runtime-objects'
    runners, rows, variants = {}, [], {}
    start = tick()
    if lane != 'A':
        cache.mkdir()
    for group, level, name in ORDER:
        session = lane == 'B' or (lane == 'C' and level == 2)
        if session:
            os.environ[direct.RUNTIME_SESSION] = str(root)
        else:
            os.environ.pop(direct.RUNTIME_SESSION, None)
        suite = root / group
        if group not in runners:
            suite.mkdir()
            receipt = {'complete': False, 'diagnostic': True, 'commands': []}
            def save(path=suite / 'commands.json', data=receipt):
                write(path, data)
            runners[group] = direct.CommandRunner(ROOT, suite, receipt, save)
        runner = runners[group]
        dest = suite / (name + '.o')
        argv = [*flags(driver, level), '-c', str(SOURCE), '-o', str(dest)]
        token = tick()
        direct.compile_runtime(runner, PRODUCER, name, argv, timeout=30)
        digest = direct.sha(dest)
        wall, cpu = elapsed(token)
        cmd = runner.receipt['commands'][-1]
        require(cmd['exit_code'] == 0 and cmd['name'] == name and cmd['state'] == 'passed', 'command failed')
        require(report['outputs'].setdefault(str(level), digest) == digest, 'output hash mismatch')
        cached = False
        if session:
            entry = runner.receipt['runtime_objects'][-1]
            cached = entry['cached']
            require(entry['name'] == name and entry['argv'] == argv and entry['sha256'] == digest,
                    'reported output differs')
            require(cached == (level in variants), 'not exactly one cold build per variant')
            require(variants.setdefault(level, entry['key']) == entry['key'], 'unstable campaign key')
            require(entry['target'] == report['identity']['target'], 'unexpected target')
        else:
            require(cmd['argv'] == argv, 'raw compiler route did not execute')
        rows.append({'group': group, 'level': level, 'name': name, 'service': session,
                     'cached': cached, 'sha256': digest, 'bytes': dest.stat().st_size,
                     'wall': wall, 'cpu': cpu, 'command_wall': cmd['seconds']})
    wall, cpu = elapsed(start)
    os.environ.pop(direct.RUNTIME_SESSION, None)
    # Independent cross-check outside all measured intervals.
    require(len(rows) == 9 and sum(r['cached'] for r in rows) == {'A': 0, 'B': 7, 'C': 5}[lane],
            'wrong compilation count')
    require(len(set(variants.values())) == len(variants), 'O0/O2 key collision')
    for level, key in variants.items():
        inputs = json.loads((cache / key / 'artifact.json').read_bytes())['inputs']
        expected = report['identity']['variants'][str(level)]
        require(inputs['flags'] == expected['flags'] and inputs['compiler_dependencies'] == expected['headers']
                and inputs['native']['direct-runtime-v1']['preprocessed_sha256'] == expected['expanded'],
                'variant inputs differ from independent probe')
    return {'block': number, 'lane': lane, 'wall': wall, 'cpu': cpu, 'rows': rows}


def main():
    require(Path.cwd() == ROOT and sys.platform == 'linux', 'expected Linux checkout root')
    require(direct.RUNTIME_SESSION not in os.environ, 'existing runtime session')
    STORE.mkdir()
    target = STORE / 'summary.json'
    report = {
        'scope': 'Local C object requests with and without the service; not suite or gate timing',
        'source_head': '65dfc9de3e249f2c5d3637a075ce889626de6996',
        'job_head': os.environ['GITHUB_SHA'], 'run': os.environ['GITHUB_RUN_ID'],
        'expected': 18, 'campaigns': [], 'outputs': {}, 'complete': False,
    }
    write(target, report)
    try:
        driver = str(Path(shutil.which('clang')).resolve(strict=True))
        report['producer'] = authenticate()
        report['identity'] = identity(driver)
        for number, order in enumerate(itertools.permutations('ABC')):
            for lane in order:
                report['active'] = [number, lane]
                write(target, report)
                result = campaign(number, lane, driver, report)
                require(identity(driver) == report['identity'], 'toolchain provenance changed')
                report['campaigns'].append(result)
                print(number, lane, result['wall'], result['cpu'], flush=True)
                write(target, report)
            require(authenticate() == report['producer'], 'producer changed')
        require(len(report['campaigns']) == report['expected'] and len(set(report['outputs'].values())) == 2,
                'incomplete measurement')
        report.pop('active')
        report['complete'] = True
    except BaseException as error:
        report['failure'] = type(error).__name__
        raise
    finally:
        os.environ.pop(direct.RUNTIME_SESSION, None)
        write(target, report)


if __name__ == '__main__':
    main()
