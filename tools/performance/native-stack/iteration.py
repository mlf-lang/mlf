"""Run the registered source semantics against one compiled Iteration executable.

The same stdout/exit oracles drive small semantic checks and scaling probes.
--pages records the Linux initial thread stack. Use --observe to retain failed
baseline rows. Ordinary runs fail the test on any unexpected output or exit.
"""
import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import shlex
import subprocess
import sys

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parents[1] / 'testing'))
import events

MODES = ('mapM_', 'discard', 'early', 'unused', 'demand', 'either', 'st', 'io',
         'st-bind', 'io-bind', 'order', 'fold', 'non-tail', 'mutual', 'custom',
         'escape', 'poly', 'gc', 'dynamic', 'poison-tail', 'discard-order')


def expected(mode, n):
    triangle = n * (n + 1) // 2
    first = 31 if n >= 3 else 71
    # Each nonempty mapM cell executes two binds and a return. There is
    # one empty-case return, then the caller's final bind and return.
    count = 11 * n + 15
    if mode == 'demand' and n:
        return 1, '', 'Runtime: payload\n'
    if mode in ('order', 'discard-order'):
        return 0, ''.join(f'{i}\n' for i in range(1, n + 1)), ''
    if mode == 'gc':
        even, odd = n - n % 2, n - (1 - n % 2)
        return 0, (f'v{even}' if even > 0 else '') + (f'v{odd}' if odd > 0 else '') + '\n', ''
    values = {'mapM_': 71, 'discard': 71, 'early': first, 'unused': 71, 'demand': 0,
              'either': 7, 'st-bind': 7, 'io-bind': 7, 'st': n, 'io': n,
              'fold': triangle, 'non-tail': triangle, 'mutual': 9 if n % 2 else 7,
              'custom': count, 'dynamic': (31 if n % 2 else 11) * n + 15, 'poison-tail': 31, 'escape': f'{n*n}\n{n*n + 10*n}', 'poly': f'{first}\n{count}'}
    return 0, f'{values[mode]}\n', ''


def build(opts, out, fixture):
    root = HERE.parents[2]
    source = root / 'tests/fixtures/native-stack' / fixture
    llvm = out / 'program.ll'
    commands = []

    def run(argv, **kw):
        commands.append(list(map(str, argv)))
        (out / 'build-argv.json').write_text(json.dumps(commands, indent=2) + '\n')
        return subprocess.run(commands[-1], check=True, timeout=240, **kw)

    with llvm.open('wb') as stdout, (out / 'emit.log').open('wb') as stderr:
        run([opts.compiler.resolve(), '--no-prelude', '-i', root / 'libraries/mlf-foundation',
             '--emit-llvm-gc', source], stdout=stdout, stderr=stderr)
    if os.name == 'nt':
        prefix = opts.native_prefix
        if not prefix:
            raise ValueError('supply --native-prefix from setup-windows.ps1')
        cflags = ['-I' + str(prefix / 'include')]
        libs = [prefix / 'lib/libgc.dll.a', prefix / 'lib/libgmp.dll.a', '-lshell32', '-lm']
        os.environ['PATH'] = str(prefix / 'bin') + os.pathsep + os.environ['PATH']
    else:
        def flags(option):
            return shlex.split(run(['pkg-config', option, 'bdw-gc', 'gmp'],
                                   capture_output=True, text=True).stdout)
        cflags, libs = flags('--cflags'), [*flags('--libs'), '-lm']
    runtime = out / 'runtime.o'
    run([opts.clang, '-O2', '-std=c11', *cflags, '-c', root / 'runtime/mlf_runtime.c', '-o', runtime])
    exe = out / ('iteration.exe' if os.name == 'nt' else 'iteration')
    link = [opts.clang, '-' + opts.opt, '-Wno-override-module']
    run([*link, llvm, runtime, *libs, '-o', exe])
    inputs = [opts.compiler, source, llvm, runtime, exe]
    if opts.gc_stress:
        driver = root / 'tools/shared/fixtures/native/ordinary_tail_gc.c'
        # The existing root-checking driver keeps the normal code body intact.
        ir, count = re.subn(r'^define i32 @main\(', 'define i32 @tail_program_main(',
                            llvm.read_text(), flags=re.M)
        if count != 1:
            raise ValueError('missing unique native main')
        instrumented = out / 'gc.ll'
        instrumented.write_text(ir)
        gc_exe = out / ('gc.exe' if os.name == 'nt' else 'gc')
        run([*link, *cflags, instrumented, driver, runtime, *libs, '-o', gc_exe])
        env = {**os.environ, 'GC_INITIAL_HEAP_SIZE': '1048576', 'GC_FREE_SPACE_DIVISOR': '64'}
        observed = run([gc_exe, 'gc', '65536'], capture_output=True, text=True, env=env)
        (out / 'gc.stdout').write_text(observed.stdout)
        if not re.fullmatch(r'v65536v65535\ncollections=[1-9][0-9]*\n', observed.stdout) or observed.stderr:
            raise ValueError('GC stress lost a retained value or observed no collection')
        inputs.extend([driver, gc_exe])
    hashes = {}
    for path in inputs:
        with path.open('rb') as stream:
            hashes[str(path)] = hashlib.file_digest(stream, 'sha256').hexdigest()
    (out / 'build-sha256.json').write_text(json.dumps(hashes, indent=2) + '\n')
    return exe


def main(suite='native-iteration', fixture='Iteration.hs', modes=MODES, oracle=expected, deep_modes=()):
    parser = argparse.ArgumentParser(description=__doc__)
    inputs = parser.add_mutually_exclusive_group(required=True)
    inputs.add_argument('--program', type=Path)
    inputs.add_argument('--compiler', type=Path)
    parser.add_argument('--clang', default='clang')
    parser.add_argument('--opt', choices=['O0', 'O2'], default='O2')
    parser.add_argument('--native-prefix', type=Path, help='Windows GC/GMP prefix')
    parser.add_argument('--gc-stress', action='store_true')
    parser.add_argument('--max-growth-bytes', type=int,
                        help='gate the spread of measured page bounds over the selected input sizes')
    parser.add_argument('--output', type=Path, required=True)
    parser.add_argument('--sizes', type=int, nargs='+')
    parser.add_argument('--modes', choices=modes, nargs='+', default=modes)
    parser.add_argument('--pages', action='store_true')
    parser.add_argument('--observe', action='store_true')
    options = parser.parse_args()
    sizes = options.sizes or [0, 1, 2, 3, 4, 17]
    if min(sizes) < 0:
        parser.error('sizes must be nonnegative')
    if options.observe and os.environ.get('MLF_TEST_EVENTS'):
        parser.error('observation cannot certify the registered suite')
    if options.gc_stress and (not options.compiler or fixture != 'Iteration.hs'):
        parser.error('--gc-stress requires the iteration compiler fixture')
    if options.max_growth_bytes is not None and (not options.pages or options.max_growth_bytes < 0
                                                 or len(set(sizes)) < 2):
        parser.error('a growth gate requires --pages, two distinct sizes, and a nonnegative budget')
    if options.pages:
        import resource
        if resource.getrlimit(resource.RLIMIT_STACK)[0] != 8 * 1024 * 1024:
            parser.error('Linux stack probe requires an 8 MiB soft limit')
    out = options.output
    out.mkdir(parents=True, exist_ok=False)
    program = options.program.resolve() if options.program else build(options, out.resolve(), fixture)
    ids = {suite + '/' + m.lower(): m for m in options.modes}
    exact = os.environ.get('MLF_TEST_EXACT')
    if exact:
        ids = {exact: ids[exact]}
    failed = False
    with (out / 'runs.jsonl').open('w') as stream:
        for case, mode in ids.items():
            events.start(case)
            passed = True
            bounds = []
            case_sizes = [*sizes, 1000000] if options.sizes is None and mode in deep_modes else sizes
            for n in case_sizes:
                command = [str(program), mode, str(n)]
                page = out / f'{mode}-{n}.json'
                if options.pages:
                    command = [sys.executable, str(HERE / 'stack_pages.py'), str(page), *command]
                p = subprocess.run(command, capture_output=True, text=True, timeout=120)
                code = p.returncode
                if options.pages:
                    data = json.loads(page.read_text())
                    code = data['returncode']
                    bounds.append(data['exit_stop']['depth_from_initial_sp_upper'])
                want = oracle(mode, n)
                match = (code, p.stdout, p.stderr) == want
                passed = passed and match
                stream.write(json.dumps({'mode': mode, 'n': n, 'argv': command, 'returncode': code,
                                         'stdout': p.stdout, 'stderr': p.stderr, 'expected': want,
                                         'matches': match}) + '\n')
                stream.flush()
            if options.max_growth_bytes is not None:
                growth = max(bounds) - min(bounds)
                within_budget = growth <= options.max_growth_bytes
                passed = passed and within_budget
                stream.write(json.dumps({'mode': mode, 'spread_bytes': growth, 'limit': options.max_growth_bytes,
                                         'within_budget': within_budget}) + '\n')
            events.result(case, 'pass' if passed else 'fail')
            failed |= not passed
    return failed and not options.observe


if __name__ == '__main__':
    sys.exit(main())
