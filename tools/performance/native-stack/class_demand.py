"""Replay the historical ClassDemand stress test against checked libraries.

The historical evidence supplies the exact fixture. Build the reachable
foundation modules as one library, ClassDemand as a second, and Main as an
executable importing both interfaces. Preserve the crate boundary for both
versions: single-file --emit-llvm-gc performs a different optimization.
"""
import argparse
import hashlib
import json
from pathlib import Path
import shlex
import shutil
import subprocess
import sys

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
MODULE = 'libraries/mlf-inference/Bootstrap/ClassDemand.hs'
PARENT = '2a2906c361fb638286bb1ebc7e9929f3fdf85dd7'
MODULE_SHA = '8108cd0b80d6ba0ada54a876437a64ea5c7b2b27cbdc4f54c1671d560de361e5'
FIXTURE_SHA = 'd1d0541af69358244be50dfc7c5242223860b008cfe2b94e6c6208093a3510ec'


def digest(p):
    with p.open('rb') as file:
        return hashlib.file_digest(file, 'sha256').hexdigest()


def pack(fields):
    return ''.join(f'{len(str(field))}:{field}' for field in fields)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--compiler', type=Path, required=True)
    parser.add_argument('--output', type=Path, required=True)
    parser.add_argument('--clang', default='clang')
    parser.add_argument('--module', choices=['historical', 'current'], default='historical')
    parser.add_argument('--historical-source', type=Path, help='authenticated source for a shallow clone')
    parser.add_argument('--observe', action='store_true', help='record baseline failures without gating')
    parser.add_argument('--emit-only', action='store_true', help='stop after emitting the checked-library program LLVM')
    parser.add_argument('--sizes', nargs='+', type=int,
                        help='read a runtime node count in place of the historical small/deep selector')
    opts = parser.parse_args()
    if opts.sizes and min(opts.sizes) < 1:
        parser.error('ClassDemand requires positive node counts')
    if not opts.emit_only:
        if sys.platform != 'linux':
            parser.error('the page measurement runs on Linux; use --emit-only to produce portable LLVM')
        import resource
        if resource.getrlimit(resource.RLIMIT_STACK)[0] != 8 * 1024 * 1024:
            parser.error('use the default Linux 8 MiB stack')
    out = opts.output.resolve()
    out.mkdir(parents=True, exist_ok=False)
    compiler = opts.compiler.resolve(strict=True)
    builtin = out / 'builtin'
    commands = []

    def run(command, stdout=None, stderr=None, **kwargs):
        argv = list(map(str, command))
        commands.append(argv)
        (out / 'commands.json').write_text(json.dumps(commands, indent=2) + '\n')
        return subprocess.run(argv, stdout=stdout, stderr=stderr, timeout=240, **kwargs)

    def crate(name, identity, entry, files, deps):
        folder = out / name
        folder.mkdir()
        queries = folder / 'queries'
        queries.mkdir()
        spec = folder / 'crate.spec'
        spec.write_text(pack(['MLF-CRATE-1', identity, entry, 'false',
                              pack([pack(pair) for pair in files]), pack(deps), queries, builtin]))
        with (folder / 'output.ll').open('wb') as stdout, (folder / 'build.log').open('wb') as stderr:
            run([compiler, 'build', '--emit', 'llvm' if entry else 'checked', spec,
                 '-o', folder / 'unit'], stdout, stderr, check=True)
        return folder / 'unit.mlfci'

    evidence = ROOT / 'tools/performance/full-compiler/evidence/fused-class-demand-stack.json'
    main_file = out / 'Main.hs'
    main_file.write_bytes(json.loads(evidence.read_text())['native_stress']['fixture_source'].encode())
    if digest(main_file) != FIXTURE_SHA:
        raise ValueError('historical stress fixture changed')
    sizes = [('small', 17), ('deep', 32769)]
    if opts.sizes:
        selector = b'if eqString size "deep" then 32768 else 16'
        original = main_file.read_bytes()
        if original.count(selector) != 1:
            raise ValueError('missing unique historical size selector')
        main_file.write_bytes(original.replace(selector, b'readInt size - 1'))
        sizes = [(str(n), n) for n in opts.sizes]
    module = ROOT / MODULE
    if opts.module == 'historical':
        module = out / 'ClassDemand.hs'
        module.write_bytes(opts.historical_source.read_bytes() if opts.historical_source else
                           subprocess.check_output(['git', '-C', ROOT, 'show', f'{PARENT}:{MODULE}']))
        if digest(module) != MODULE_SHA:
            raise ValueError('incorrect historical ClassDemand source')
    fixture = out / 'Fixture.emlf'
    fixture.write_text('module Fixture where\nvalue = 42\n')
    crate('seed', 'stack/fixture', '', [('Fixture', fixture)], [])
    builtin_ci = builtin.with_suffix('.mlfci')
    foundation = ROOT / 'libraries/mlf-foundation/Bootstrap'
    files = [('Bootstrap.' + m, foundation / (m + '.hs'))
             for m in ('IndexVec', 'Types', 'Std', 'IntTree', 'IntRank', 'IntSet', 'IntMap')]
    fac = crate('foundation', 'mlf-foundation/0.3.0/library', '', files, [builtin_ci])
    inf = crate('inference', 'mlf-inference/0.3.0/library', '', [('Bootstrap.ClassDemand', module)],
                [fac, builtin_ci])
    crate('main', 'stack/main', 'Main', [('Main', main_file)], [inf, fac, builtin_ci])
    inputs = [compiler, main_file, module, out / 'main/output.ll', fac, inf, *(p for _, p in files)]
    if opts.emit_only:
        (out / 'receipt.json').write_text(json.dumps(
            {'inputs': {str(p): digest(p) for p in inputs}, 'sizes': sizes}, indent=2) + '\n')
        return 0
    clang = Path(shutil.which(opts.clang)).resolve(strict=True)
    runtime = out / 'runtime.o'
    cflags = shlex.split(subprocess.check_output(['pkg-config', '--cflags', 'bdw-gc', 'gmp'], text=True))
    libs = shlex.split(subprocess.check_output(['pkg-config', '--libs', 'bdw-gc', 'gmp'], text=True))
    run([clang, '-O2', '-std=c11', *cflags, '-c', ROOT / 'runtime/mlf_runtime.c', '-o', runtime], check=True)
    results = []
    inputs.extend([clang, runtime])
    for level in ('O0', 'O2'):
        exe = out / level
        run([clang, '-' + level, '-Wno-override-module', out / 'main/output.ll', runtime,
             *libs, '-lm', '-o', exe], check=True)
        inputs.append(exe)
        for size, count in sizes:
            for mode in ('checked', 'ordered', 'invalid'):
                stack = out / f'{level}-{mode}-{size}.json'
                stdin = f'{mode}\n{size}\n'
                result = run([sys.executable, HERE / 'stack_pages.py', stack, exe],
                             subprocess.PIPE, subprocess.PIPE, input=stdin, text=True)
                want = (f'class demand: unknown demand dependency {count}\n' if mode == 'invalid'
                        else f'{count}/{count}\n')
                results.append({'level': level, 'stdin': stdin, 'expected': want, 'stack': stack.name,
                                'returncode': json.loads(stack.read_text())['returncode'],
                                'stdout': result.stdout, 'stderr': result.stderr,
                                'matches': result.returncode == 0 and result.stdout == want and not result.stderr})
    (out / 'receipt.json').write_text(json.dumps(
        {'inputs': {str(p): digest(p) for p in inputs}, 'results': results}, indent=2) + '\n')
    return not opts.observe and not all(row['matches'] for row in results)


if __name__ == '__main__':
    sys.exit(main())
