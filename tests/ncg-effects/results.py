#!/usr/bin/env python3
"""Private return conventions must preserve lazy values and closure entry."""
import argparse
import os
from pathlib import Path
import platform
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


def check_private_parts_symbols(nm, obj, marker, strict_local, min_unique):
    lines = subprocess.check_output([nm, '-P', obj], text=True).splitlines()
    defined = []
    for line in lines:
        parts = line.split()
        if len(parts) < 2:
            continue
        name, sym_type = parts[0], parts[1]
        if not name.startswith(marker) or sym_type == 'U':
            continue
        defined.append((name, sym_type))
    if strict_local:
        non_local = [(n, t) for n, t in defined if t != 't']
        if non_local:
            raise ValueError(f'private result workers must be local (t), got {non_local}')
    else:
        bad_kind = [(n, t) for n, t in defined if t not in ('t', 'T')]
        if bad_kind:
            raise ValueError(f'unexpected symbol type for private result workers: {bad_kind}')
    unique_names = {n for n, _ in defined}
    if len(unique_names) < min_unique:
        raise ValueError(f'expected at least {min_unique} unique private result workers in {obj}, got {sorted(unique_names)}')


def exercise(compiler, runtime, work):
    source = Path(__file__).resolve().with_name('Parts.hs')
    sys_name = platform.system()
    is_linux = sys_name == 'Linux'
    is_windows = sys_name == 'Windows'
    exe_suffix = '.exe' if is_windows else ''
    target_args = host_target_args()
    sym_prefix = '' if (is_linux or is_windows) else '_'
    nm = shutil.which('nm') or shutil.which('llvm-nm') or '/usr/bin/nm'
    clang = shutil.which('clang') or '/usr/bin/clang'
    cflags = shlex.split(subprocess.check_output(['pkg-config', '--cflags', 'gmp'], text=True))
    libs = shlex.split(subprocess.check_output(['pkg-config', '--libs', 'gmp'], text=True))
    extra_libs = ['-lm'] if is_linux else (['-lm', '-lshell32'] if is_windows else [])
    obj = work/'parts.o'
    exe = work/('parts' + exe_suffix)
    driver = [compiler, '--no-prelude']
    subprocess.run([*driver, '--emit-object', *target_args, '--object', obj, source], check=True, cwd=work,
                   env=dict(os.environ, PATH=str(work/'no-tools')))
    marker = sym_prefix + 'mlf.parts.'
    check_private_parts_symbols(nm, obj, marker, is_linux or is_windows, 3)
    subprocess.run([clang, *cflags, obj, runtime, *libs, *extra_libs, '-o', exe], check=True, cwd=work)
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
    exe = work / ('static-results' + exe_suffix)
    subprocess.run([*driver, '--emit-object', *target_args, '--object', obj, source], check=True, cwd=work,
                   env=dict(os.environ, PATH=str(work/'no-tools')))
    check_private_parts_symbols(nm, obj, marker, is_linux or is_windows, 1)
    subprocess.run([clang, *cflags, obj, runtime, *libs, *extra_libs, '-o', exe], check=True, cwd=work)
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
