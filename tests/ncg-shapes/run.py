#!/usr/bin/env python3
"""Exercise the shared compiler-shape generators through the native object CLI."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import shlex
import subprocess
import sys

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / 'tools/performance/compiler-shapes'))
import generate


def exercise(case, compiler, runtime, libs, nursery):
    source = Path(case['source'])
    cwd = source.parent
    obj = cwd / 'program.o'
    program = cwd / 'program'
    gen = [compiler, '--no-prelude', '-i', cwd, '--emit-object', '--object', obj, source]
    with (cwd / 'build.log').open('wb') as log:
        subprocess.run(gen, check=True, cwd=cwd, stdout=log, stderr=subprocess.STDOUT,
                       env=dict(os.environ, PATH=str(cwd / 'no-tools')), timeout=180)
        found = [p for p in cwd.rglob('*') if p.suffix in ('.ll', '.bc', '.s', '.o')]
        if found != [obj]:
            raise RuntimeError(f'unexpected output {found}')
        subprocess.run(['/usr/bin/clang', obj, runtime, *libs, '-o', program], check=True,
                       cwd=cwd, stdout=log, stderr=subprocess.STDOUT, timeout=90)
    env = dict(os.environ, MLF_GC_VERIFY='2', MLF_NURSERY_MB=str(nursery))
    outputs = []
    for x, expected in zip(case['inputs'], case['expected_stdout'], strict=True):
        p = subprocess.run([program, str(x)], cwd=cwd, capture_output=True, env=env, timeout=30)
        if p.returncode or p.stdout != expected.encode() or p.stderr:
            raise ValueError(f'{x} expected {expected!r}, got rc={p.returncode} stdout={p.stdout[:256]!r} stderr={p.stderr[:512]!r}')
        outputs.append(p.stdout.decode())
    return {'sha256': hashlib.sha256(obj.read_bytes()).hexdigest(), 'outputs': outputs}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('compiler', type=Path)
    parser.add_argument('runtime', type=Path)
    parser.add_argument('out', type=Path)
    parser.add_argument('--family', action='append', choices=generate.FAMILIES)
    parser.add_argument('--size', type=int, default=16)
    parser.add_argument('--nursery-mb', type=int, default=1)
    args = parser.parse_args()
    libs = shlex.split(subprocess.check_output(['pkg-config', '--libs', 'gmp'], text=True))
    families = args.family or generate.FAMILIES
    cases = generate.generate_cells(args.out, [(f, args.size) for f in families])
    result = {}
    failed = 0
    for case in cases:
        try:
            row = exercise(case, args.compiler.resolve(), args.runtime.resolve(), libs, args.nursery_mb)
        except (ValueError, RuntimeError, subprocess.SubprocessError) as err:
            failed += 1
            row = {'error': str(err)}
            print('failed', case['id'], str(err)[:200], flush=True)
        result[case['id']] = row
        (args.out / 'results.json').write_text(json.dumps(result, indent=2) + '\n')
    checks = sum(len(row.get('outputs', [])) for row in result.values())
    print(f'{checks} independent checks across {len(cases)} families, {failed} failed')
    return int(failed != 0)


if __name__ == '__main__':
    sys.exit(main())
