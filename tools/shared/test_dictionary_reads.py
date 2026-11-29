"""Compile the dictionary-read fixture against a frozen fused build and check it on a 512 KiB stack."""
import argparse
import hashlib
import json
from pathlib import Path
import resource
import subprocess


def pack(fields):
    return ''.join(f'{len(value)}:{value}' for value in fields)


def stack_limit():
    resource.setrlimit(resource.RLIMIT_STACK, (512 * 1024, resource.getrlimit(resource.RLIMIT_STACK)[1]))
    resource.setrlimit(resource.RLIMIT_CORE, (0, 0))


def sha(path):
    with path.open('rb') as stream:
        return hashlib.file_digest(stream, 'sha256').hexdigest()


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('--build', required=True, type=Path, help='completed fused mlf-native build directory')
    p.add_argument('--output', required=True, type=Path, help='new directory for the fixture build and receipt')
    args = p.parse_args()
    stage = args.build.resolve(strict=True)
    out = args.output.resolve()
    receipt = json.loads((stage/'receipt.json').read_bytes())
    if not receipt['complete'] or receipt['lane'] != 'mlf-native' or receipt['reused'] != 0:
        raise ValueError('a completed, fresh mlf-native build is required')
    job = json.loads((stage/'job.json').read_bytes())
    setup = job['setup']
    compiler = Path(job['producer'])/'bin/emlf'
    fixture = Path(__file__).parent/'fixtures/native/DictionaryReads.emlf'
    # The frontend library records the exact ordered interface paths it consumed.
    group = next(i for i, c in enumerate(receipt['crate_plan']) if 'Bootstrap.Dependency' in c['modules'])
    prefix = stage/'crates'/str(group)/'unit'
    spec = (prefix.parent/'crate.spec').read_text()
    def fields(line):
        while line:
            width, body = line.split(':', 1)
            n = int(width)
            if not 0 <= n <= len(body):
                raise ValueError('invalid crate field length')
            yield body[:n]
            line = body[n:]
    upstream = list(fields(spec))
    assert len(upstream) == 8 and upstream[0] == 'MLF-CRATE-1'
    dependencies = [*fields(upstream[5]), str(prefix.with_suffix('.mlfci'))]
    assert all(Path(name).is_file() for name in dependencies)
    out.mkdir(parents=True, exist_ok=False)
    queries = out/'queries'
    queries.mkdir()
    crate = out/'crate.spec'
    crate.write_text(pack(['MLF-CRATE-1', 'native-reads/1/app', 'Main', 'false',
                          pack([pack(['Main', str(fixture.resolve(strict=True))])]),
                          pack(dependencies), str(queries), setup['builtin']]))
    with (out/'unit.ll').open('wb') as ir:
        subprocess.run([compiler, 'build', '--emit', 'llvm', crate, '-o', out/'unit'],
                       cwd=out, stdout=ir, check=True)
    exe = out/'program'
    subprocess.run([setup['clang'], '-O2', '-Wno-override-module', out/'unit.ll', setup['runtime'],
                    *setup['libs'], '-lm', '-lpthread', '-ldl', '-o', exe], check=True)
    rows = []
    for mode in ('hidden', 'mixed', 'last', 'declarations'):
        for n in (0, 1, 7, 512, 8192, 65536):
            refs = ['callee']
            if mode == 'mixed':
                refs.extend(['free'] * (n // 4096))
            if mode != 'declarations':
                refs.append('last')
            result = subprocess.run([exe], input=f'{mode}\n{n}\n', text=True, capture_output=True,
                                    timeout=60, preexec_fn=stack_limit)
            if result.returncode or result.stderr or result.stdout != ','.join(refs) + '\n':
                raise RuntimeError((mode, n, result.returncode, result.stdout, result.stderr))
            rows.append(dict(mode=mode, count=n, output=result.stdout))
    record = dict(complete=True, build_sha256=sha(stage/'receipt.json'), fixture_sha256=sha(fixture),
                  executable_sha256=sha(exe), stack_bytes=512*1024, checks=rows)
    (out/'receipt.json').write_text(json.dumps(record, indent=2) + '\n')
    print(f'{len(rows)} dictionary read checks passed')


if __name__ == '__main__':
    main()
