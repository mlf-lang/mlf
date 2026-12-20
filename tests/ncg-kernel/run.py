#!/usr/bin/env python3
"""Run the shared strict RuntimeIR lowering under GHC and interpreted MLF."""
import argparse
import hashlib
import os
from pathlib import Path
import shutil
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]


def run(emlf, ghc, work):
    includes = [ROOT / 'libraries' / f for f in ('mlf-foundation', 'mlf-llvm')]
    build = work / 'build'
    build.mkdir()
    exe = build / 'generator'
    src = HERE / 'Main.hs'
    subprocess.run([ghc, '--make', '-v0', '-j2', '-O0', '-Wno-deprecations',
                    '-Wno-star-is-type', '-Werror=incomplete-patterns', '-Werror=incomplete-uni-patterns',
                    '-i' + str(ROOT / 'host/ghc'), *['-i' + str(p) for p in includes],
                    '-outputdir', build, '-I' + str(ROOT / 'runtime'), src,
                    ROOT / 'host/ghc/cbits/host.c', ROOT / 'runtime/mlf_process_supervisor.c',
                    '-o', exe], check=True, cwd=build)
    seed = [emlf, '--no-prelude', *[v for p in includes for v in ('-i', p)], '--run', src]
    outputs = []
    for label, command in [('ghc', [exe]), ('seed', seed)]:
        cwd = work / label
        cwd.mkdir()
        env = dict(os.environ, PATH=str(work / 'no-tools'))
        process = subprocess.run(command, cwd=cwd, env=env, stdout=subprocess.PIPE, check=True)
        found = [p for p in cwd.rglob('*') if p.suffix in ('.ll', '.bc', '.s', '.o')]
        if found != [cwd / 'kernel.o']:
            raise SystemExit(f'unexpected generator artifacts {found}')
        outputs.append((process.stdout, found[0].read_bytes()))
    if outputs[0] != outputs[1]:
        raise SystemExit('GHC and seed disagree on lowering or object bytes')
    print(outputs[0][0].decode(), end='')
    print(hashlib.sha256(outputs[0][1]).hexdigest())
    obj = work / 'seed/kernel.o'
    with (work / 'kernel.disassembly').open('wb') as f:
        subprocess.run(['/usr/bin/otool', '-tvV', obj], stdout=f, check=True)
    caller = work / 'check'
    subprocess.run(['/usr/bin/clang', '-Wall', '-Wextra', '-Werror', '-O2',
                    HERE / 'caller.c', obj, '-o', caller], check=True)
    subprocess.run([caller], check=True)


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
        with tempfile.TemporaryDirectory(prefix='ncg-kernel-') as tmp:
            run(args.emlf.resolve(), args.ghc, Path(tmp))
