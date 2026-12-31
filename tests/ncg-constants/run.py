#!/usr/bin/env python3
"""Compare direct literal constructors, closures and character lists with the interpreter."""
import argparse
import os
from pathlib import Path
import platform
import re
import shlex
import shutil
import subprocess
import tempfile


def host_target_args():
    sys_name = platform.system()
    if sys_name == 'Linux':
        arch = platform.machine().lower()
        triple = 'x86_64-unknown-linux-gnu' if arch in ('x86_64', 'amd64') else 'aarch64-unknown-linux-gnu'
        return ['--target', triple]
    if sys_name == 'Windows':
        return ['--target', 'x86_64-pc-windows-gnu']
    return []


def build(emlf, runtime, directory, stem):
    source = Path(__file__).with_name(stem + '.hs').resolve()
    driver = [emlf, '--no-prelude']
    target_args = host_target_args()
    sys_name = platform.system()
    is_linux = sys_name == 'Linux'
    is_windows = sys_name == 'Windows'
    obj = directory / (stem + '.o')
    program = directory / (stem + ('.exe' if is_windows else ''))
    repeat = directory / (stem + '.repeat.o')
    for target in (obj, repeat):
        subprocess.run([*driver, '--emit-object', *target_args, '--object', target, source],
                       cwd=directory, env=dict(os.environ, PATH=str(directory / 'no-tools')),
                       timeout=60, check=True)
    if obj.read_bytes() != repeat.read_bytes():
        raise ValueError('non-deterministic literal pool')
    nm = shutil.which('nm') or shutil.which('llvm-nm') or '/usr/bin/nm'
    symbols = subprocess.check_output([nm, obj], text=True)
    clang = shutil.which('clang') or '/usr/bin/clang'
    cflags = shlex.split(subprocess.check_output(['pkg-config', '--cflags', 'gmp'], text=True))
    libs = shlex.split(subprocess.check_output(['pkg-config', '--libs', 'gmp'], text=True))
    extra_libs = ['-lm'] if is_linux else (['-lm', '-lshell32'] if is_windows else [])
    if stem == 'Projection':
        if sys_name == 'Darwin':
            extra_libs.append('-Wl,-stack_size,0x200000')
        elif is_windows:
            extra_libs.append('-Wl,--stack,2097152')
    subprocess.run([clang, *cflags, obj, runtime, *libs, *extra_libs, '-o', program], cwd=directory, check=True)
    return program, symbols, [*driver, '--run', source, '--']


def compare(program, interpreter, n, expected, stress=False):
    ref = subprocess.run([*interpreter, str(n), *(['2'] if stress else [])], cwd=program.parent,
                         capture_output=True, timeout=60)
    if ref.returncode or ref.stdout != expected:
        raise ValueError((n, 'interpreter', ref.returncode, ref.stdout, ref.stderr))
    env = dict(os.environ, MLF_GC_VERIFY='2', MLF_NURSERY_MB='1')
    if stress:
        env['MLF_GC_STATS'] = '1'
    command = [program, str(n), *(['50000'] if stress else [])]
    if program.name == 'Projection' and os.name == 'posix':
        command = ['/bin/sh', '-c', 'ulimit -s 2048 && exec "$@"', 'projection', *command]
    result = subprocess.run(command, cwd=program.parent,
                            capture_output=True, timeout=60, env=env)
    stats = re.search(rb'\bminor_gcs=[1-9]', result.stderr) if stress else not result.stderr
    if result.returncode or result.stdout != expected or not stats:
        raise ValueError((n, 'direct', result.returncode, result.stdout, result.stderr))


def exercise(emlf, runtime, directory):
    program, symbols, interpreter = build(emlf, runtime, directory, 'Main')
    # Both short lists share their final two cells. The 33-character
    # literal must remain lazy. Allow additional ordinary static products.
    count = symbols.count('mlf.ctor.const.')
    if not 32 <= count < 64:
        raise ValueError(('unexpected constant pool size', count))
    for n in (0, 1, 2, 311):
        prefix = ('', '1234567890' * 3, '1234567890' * 3 + '1')[min(n, 2)]
        chars = sum(map(ord, prefix + 'λ🧭'))
        expected = f'{50 if n == 0 else 2 * n + 10}\n{chars}\n'.encode()
        compare(program, interpreter, n, expected)
    print('Constant pool, dynamic captures and Unicode boundary checks passed')

    program, symbols, interpreter = build(emlf, runtime, directory, 'Wide')
    if not re.search(r'mlf\.worker\.\d+\.partial', symbols):
        raise ValueError('missing final partial worker')
    for n in (-7, 12):
        total = 8*n + 36
        prefix7 = 7*n + 28
        prefix6 = 6*n + 21
        expected = [total+19, total+1, total+11, prefix7+41+23, prefix6+43+47+29, prefix7+13+17]
        compare(program, interpreter, n, b''.join(f'{v}\n'.encode() for v in expected), stress=True)
    print('Wide suspended call and reusable lazy partial workers passed')

    program, symbols, interpreter = build(emlf, runtime, directory, 'Lambda')
    for arity in (2, 3, 4):
        if symbols.count(f'mlf.lambda.multi.{arity}.desc') != 1:
            raise ValueError(('missing or duplicated descriptor', arity))
    if not re.search(r'mlf\.lambda\.\d+\.start', symbols):
        raise ValueError('missing captured lambda entry')
    for n in (0, 12):
        total = 1369 + n * 11100
        expected = f'{total}\n{total}\n{(n or 1) + 2}\n'.encode()
        compare(program, interpreter, n, expected, stress=True)
    print('Closed and captured multi-argument lambdas passed')

    program, symbols, interpreter = build(emlf, runtime, directory, 'Primitive')
    # addInt, subInt and shared stringSlice. getArgCount and printInt
    # must remain dynamic even when stored in the same record.
    codes = sorted(map(int, re.findall(r'mlf\.primitive\.const\.(\d+)', symbols)))
    if codes != [8, 9, 48] or symbols.count('mlf.ctor.const.') < 2:
        raise ValueError(('unexpected primitive dictionaries', codes))
    compare(program, interpreter, 0, b'107\n46\nbc567\n')
    compare(program, interpreter, 2, b'95\n34\nbc567\n')
    print('Primitive dictionary sharing and partial application passed')

    program, _, interpreter = build(emlf, runtime, directory, 'Delayed')
    for n in (0, 1735, (1 << 62) + 1):
        expected = f'{n - 1}\n{(n >> 8) & 7}\n{n // 2}\n{n.bit_count()}\n'.encode()
        compare(program, interpreter, n, expected * 2)
    print('Integer delays, boxed values and unused failing expressions passed')

    program, symbols, interpreter = build(emlf, runtime, directory, 'Projection')
    projections = [line.split()[-1].removeprefix('_') for line in symbols.splitlines() if 'mlf.project' in line]
    if projections != ['mlf.project']:
        raise ValueError(('expected one shared projection callback', projections))
    compare(program, interpreter, 0, b'0\n3\n7\n1\n1\n', stress=True)
    compare(program, interpreter, 21, b'21\n24\n21\n22\n22\n', stress=True)
    print('Lazy record projections and multi-constructor fallback passed')


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('compiler', type=Path)
    parser.add_argument('runtime', type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix='ncg-constants-') as root:
        exercise(args.compiler.resolve(), args.runtime.resolve(), Path(root))
