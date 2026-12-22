#!/usr/bin/env python3
"""Generate worker callbacks with both hosts and exercise the arm64 runtime."""
import argparse
import os
from pathlib import Path
import platform
import re
import shlex
import shutil
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]


def generate(work, mode, command):
    directory = work / mode
    directory.mkdir()
    env = dict(os.environ, PATH=str(work / 'no-tools'), MLF_SOURCE_CACHE_DIR=str(work / 'queries'))
    subprocess.run(command, cwd=directory, env=env, check=True)
    if set(directory.iterdir()) != {directory / 'workers.o'}:
        raise RuntimeError(f'unexpected {mode} output')
    return directory / 'workers.o'


def run(work, emlf, ghc):
    source = HERE / 'Emit.hs'
    includes = sorted((ROOT / 'libraries').glob('mlf-*'))
    sys_name = platform.system()
    is_linux = sys_name == 'Linux'
    is_windows = sys_name == 'Windows'
    if is_linux:
        arch = platform.machine().lower()
        target_args = ['x86_64-unknown-linux-gnu'] if arch in ('x86_64', 'amd64') else ['aarch64-unknown-linux-gnu']
    elif is_windows:
        target_args = ['x86_64-pc-windows-gnu']
    else:
        target_args = []
    build = work / 'build'
    build.mkdir()
    emitter = build / ('emitter.exe' if is_windows else 'emitter')
    runtime = ROOT / 'runtime'
    # Precompile C support objects into this private build dir so parallel GHC
    # runs never race on shared source-tree host.o(.tmp) / supervisor.o(.tmp).
    host_obj = build / 'host.o'
    supervisor_obj = build / 'mlf_process_supervisor.o'
    for c_src, c_obj in (
        (ROOT / 'host/ghc/cbits/host.c', host_obj),
        (runtime / 'mlf_process_supervisor.c', supervisor_obj),
    ):
        subprocess.run(
            [ghc, '-c', '-I' + str(runtime), str(c_src), '-o', str(c_obj)],
            cwd=build,
            check=True,
        )
    subprocess.run([ghc, '--make', '-v0', '-j1', '-O0', '-Wno-deprecations', '-Wno-star-is-type',
                    '-Werror=incomplete-patterns', '-Werror=incomplete-uni-patterns',
                    '-i' + str(ROOT / 'host/ghc'), *['-i' + str(p) for p in includes],
                    '-outputdir', build, '-I' + str(runtime), source, host_obj,
                    supervisor_obj, '-o', emitter], cwd=build, check=True)
    hosted = generate(work, 'ghc', [emitter, *target_args])
    seed_cmd = [emlf, '--no-prelude', *[x for p in includes for x in ('-i', p)], '--run', source]
    if target_args:
        seed_cmd.extend(['--', *target_args])
    seed = generate(work, 'seed', seed_cmd)
    if hosted.read_bytes() != seed.read_bytes():
        raise RuntimeError('GHC and MLF worker objects differ')
    nm = shutil.which('nm') or shutil.which('llvm-nm') or '/usr/bin/nm'
    names = [line.split()[0] for line in subprocess.check_output([nm, '-P', seed], text=True).splitlines() if line.strip()]
    sym_prefix = '' if (is_linux or is_windows) else '_'
    terminal = sym_prefix + 'mlf.curry.finish.4.3_0'
    if any(names.count(terminal + suffix) != 1 for suffix in ('', '.multi', '.multi.desc')):
        raise RuntimeError('equivalent worker layouts should share callbacks and arity descriptors')
    if any('.curry.1' in x for x in names):
        raise RuntimeError('unexpected per-argument callback')
    clang = shutil.which('clang') or '/usr/bin/clang'
    cc = [clang, '-O2', '-I', runtime]
    flags = shlex.split(subprocess.check_output(['pkg-config', '--cflags', 'gmp'], text=True))
    libs = shlex.split(subprocess.check_output(['pkg-config', '--libs', 'gmp'], text=True))
    extra_libs = ['-lm'] if is_linux else (['-lm', '-lshell32'] if is_windows else [])
    lib = work / 'runtime.o'
    exe = work / ('test.exe' if is_windows else 'test')
    subprocess.run([*cc, *flags, '-c', runtime / 'mlf_runtime.c', '-o', lib], check=True)
    subprocess.run([*cc, '-Wall', '-Wextra', '-Werror', HERE / 'caller.c', seed, lib, *libs, *extra_libs,
                    '-o', exe], check=True)
    for size in (0, 1, 2, 4):
        env = dict(os.environ, MLF_GC_VERIFY='2', MLF_GC_STATS='1', MLF_NURSERY_MB='1',
                   MLF_NURSERY_BLOCK_KB=str(size or 2), MLF_NURSERY=str(int(bool(size))),
                   MLF_NURSERY_DISABLE=str(int(not size)))
        result = subprocess.run([exe], env=env, capture_output=True, text=True, timeout=60)
        if result.returncode != 0 or result.stdout != 'curried workers passed\n':
            raise RuntimeError(f'worker execution failed ({result.returncode}) {result.stderr}')
        if size and not re.search(r'\bminor_gcs=[1-9]', result.stderr):
            raise RuntimeError(f'no nursery collections {result.stderr}')
        print(f'curried workers passed (nursery block {size} KiB)')


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('emlf', type=Path)
    parser.add_argument('--ghc', default=shutil.which('ghc'))
    parser.add_argument('--output', type=Path)
    args = parser.parse_args()
    if args.output:
        args.output.mkdir(parents=True)
        run(args.output.resolve(), args.emlf.resolve(), args.ghc)
    else:
        with tempfile.TemporaryDirectory(prefix='ncg-curry-') as tmp:
            run(Path(tmp), args.emlf.resolve(), args.ghc)
