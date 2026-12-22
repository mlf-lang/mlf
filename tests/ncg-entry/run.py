#!/usr/bin/env python3
"""Check the private body, library state and cross-crate ABI on Darwin arm64."""
import argparse
import hashlib
import os
from pathlib import Path
import platform
import shutil
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
OBJECTS = ('fused.o', 'provider.o', 'consumer.o', 'root.o')


def run(emlf, ghc, work):
    includes = sorted((ROOT / 'libraries').glob('mlf-*'))
    src = HERE / 'Main.hs'
    sys_name = platform.system()
    is_linux = sys_name == 'Linux'
    is_windows = sys_name == 'Windows'
    exe_suffix = '.exe' if is_windows else ''
    if is_linux:
        arch = platform.machine().lower()
        target_args = ['x86_64-unknown-linux-gnu'] if arch in ('x86_64', 'amd64') else ['aarch64-unknown-linux-gnu']
    elif is_windows:
        target_args = ['x86_64-pc-windows-gnu']
    else:
        target_args = []
    build = work / 'build'
    build.mkdir()
    generator = build / ('generator' + exe_suffix)
    # Precompile C support objects into this private build dir so parallel GHC
    # runs never race on shared source-tree host.o(.tmp) / supervisor.o(.tmp).
    host_obj = build / 'host.o'
    supervisor_obj = build / 'mlf_process_supervisor.o'
    for c_src, c_obj in (
        (ROOT / 'host/ghc/cbits/host.c', host_obj),
        (ROOT / 'runtime/mlf_process_supervisor.c', supervisor_obj),
    ):
        subprocess.run(
            [ghc, '-c', '-I' + str(ROOT / 'runtime'), str(c_src), '-o', str(c_obj)],
            cwd=build,
            check=True,
        )
    subprocess.run([ghc, '--make', '-v0', '-j1', '-O0', '-Wno-deprecations',
                    '-Wno-star-is-type', '-Werror=incomplete-patterns', '-Werror=incomplete-uni-patterns',
                    '-i' + str(ROOT / 'host/ghc'), *['-i' + str(p) for p in includes],
                    '-outputdir', build, '-I' + str(ROOT / 'runtime'), src,
                    host_obj, supervisor_obj,
                    '-o', generator], check=True, cwd=build)
    seed = [emlf, '--no-prelude', *[x for p in includes for x in ('-i', p)], '--run', src]
    if target_args:
        seed.extend(['--', *target_args])
    for label, command in [('ghc', [generator, *target_args]), ('seed', seed)]:
        out = work / label
        out.mkdir()
        # Keep the seed's normal checked-source cache out of the object directory.
        env = dict(os.environ, PATH=str(work / 'no-tools'), MLF_SOURCE_CACHE_DIR=str(work / 'queries'))
        subprocess.run(command, cwd=out, env=env, check=True)
        files = {p.relative_to(out).as_posix() for p in out.rglob('*') if p.is_file()}
        if files != set(OBJECTS):
            raise SystemExit(f'unexpected {label} generator output {sorted(files)[:15]}')
    for name in OBJECTS:
        raw = (work / 'seed' / name).read_bytes()
        if raw != (work / 'ghc' / name).read_bytes():
            raise SystemExit(f'object bytes disagree for {name}')
        print(name, hashlib.sha256(raw).hexdigest())

    clang = shutil.which('clang') or '/usr/bin/clang'
    for label, flags, objects in [('fused', ['-DFUSED'], OBJECTS[:1]), ('split', [], OBJECTS[1:])]:
        exe = work / (label + exe_suffix)
        subprocess.run([clang, '-Wall', '-Wextra', '-Werror', '-O2', *flags,
                        HERE / 'runtime.c', *(work / 'seed' / obj for obj in objects), '-o', exe],
                       cwd=work, check=True)
        result = subprocess.run([exe, 'normal'], stdout=subprocess.PIPE, check=True)
        if result.stdout != (label + '\n').encode():
            raise SystemExit(f'unexpected {label} output {result.stdout!r}')
    for mode in ('unready', 'missing', 'cycle', 'negative', 'bounds'):
        result = subprocess.run([work / ('split' + exe_suffix), mode], timeout=10)
        if result.returncode != 77:
            raise SystemExit(f'{mode} expected native trap, got {result.returncode}')
    print('Native entry, factory, direct worker, fallback and invalid-state controls passed')


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('emlf', type=Path)
    parser.add_argument('--ghc', default=shutil.which('ghc'))
    parser.add_argument('--output', type=Path)
    args = parser.parse_args()
    if args.output:
        args.output.mkdir(parents=True)
        run(args.emlf.resolve(), args.ghc, args.output.resolve())
    else:
        with tempfile.TemporaryDirectory(prefix='ncg-entry-') as tmp:
            run(args.emlf.resolve(), args.ghc, Path(tmp))
