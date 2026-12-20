#!/usr/bin/env python3
"""Private return conventions must preserve lazy values and closure entry."""
import argparse
import os
from pathlib import Path
import shlex
import subprocess
import tempfile


def exercise(compiler, runtime, work):
    source = Path(__file__).resolve().with_name('Parts.hs')
    obj = work/'parts.o'
    exe = work/'parts'
    driver = [compiler, '--no-prelude']
    subprocess.run([*driver, '--emit-object', '--object', obj, source], check=True, cwd=work,
                   env=dict(os.environ, PATH=str(work/'no-tools')))
    symbols = subprocess.check_output(['/usr/bin/nm', obj], text=True).splitlines()
    if sum(' T _mlf.parts.' in s or ' t _mlf.parts.' in s for s in symbols) < 3:
        raise ValueError('fixture did not exercise three private return workers')
    libs = shlex.split(subprocess.check_output(['pkg-config', '--libs', 'gmp'], text=True))
    subprocess.run(['/usr/bin/clang', obj, runtime, *libs, '-o', exe], check=True, cwd=work)
    for x in (-10, -1, 0, 1, 9, 150000):
        answer = 2*x-9 if x < 0 else 3*x+16
        expected = f'{answer}\n{answer}\n'.encode()
        commands = [[exe, str(x)]]
        if x < 150000:
            commands.append([*driver, '--run', source, '--', str(x)])
        for command in commands:
            run = subprocess.run(command, cwd=work, capture_output=True, timeout=60,
                                 env=dict(os.environ, MLF_NURSERY_MB='1', MLF_GC_VERIFY='2'))
            if run.returncode or run.stdout != expected or (command[0] == exe and run.stderr):
                raise ValueError((x, command, run.returncode, run.stdout, run.stderr[-200:]))
    source = source.with_name('StaticResults.hs')
    obj = work / 'static-results.o'
    exe = work / 'static-results'
    subprocess.run([*driver, '--emit-object', '--object', obj, source], check=True, cwd=work,
                   env=dict(os.environ, PATH=str(work/'no-tools')))
    if b'mlf.parts.' not in obj.read_bytes():
        raise ValueError('missing private result worker in register reuse test')
    subprocess.run(['/usr/bin/clang', obj, runtime, *libs, '-o', exe], check=True, cwd=work)
    for value in ('different', '', 'old'):
        expected = f'3\n{len(value)}\n{len(value)}\n'.encode()
        for command in ([exe, value], [*driver, '--run', source, '--', value]):
            run = subprocess.run(command, cwd=work, capture_output=True, timeout=60,
                                 env=dict(os.environ, MLF_NURSERY_MB='1', MLF_GC_VERIFY='2'))
            if run.returncode or run.stdout != expected or (command[0] == exe and run.stderr):
                raise ValueError((value, command, run.returncode, run.stdout, run.stderr[-200:]))
    print('Private results, recursion, escaping calls and static-handle scope passed')


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('compiler', type=Path)
    parser.add_argument('runtime', type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix='ncg-results-') as temp:
        exercise(args.compiler.resolve(), args.runtime.resolve(), Path(temp))
