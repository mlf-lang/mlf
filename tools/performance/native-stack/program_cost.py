"""Compare two producers on identical source, runtime, native flags and inputs."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import platform
import shlex
import statistics
import subprocess
import sys

from iteration import expected


ROOT = Path(__file__).resolve().parents[3]
FIXTURES = ROOT / 'tests/fixtures/native-stack'
MODES = ('foldM', 'mapM_', 'discard', 'either', 'st', 'io', 'fold', 'mutual')


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def measure(argv, out, env):
    # wait4 returns usage for this process. File capture avoids a competing
    # waiter and preserves diagnostics even if a program exits unexpectedly.
    with (out / 'stdout').open('wb') as stdout, (out / 'stderr').open('wb') as stderr:
        child = subprocess.Popen(argv, stdout=stdout, stderr=stderr, env=env)
        _, status, usage = os.wait4(child.pid, 0)
        child.returncode = os.waitstatus_to_exitcode(status)
    return {'exit': child.returncode, 'stdout': (out / 'stdout').read_text(),
            'stderr': (out / 'stderr').read_text(),
            'cpu_seconds': usage.ru_utime + usage.ru_stime,
            'peak_rss_bytes': usage.ru_maxrss * (1 if sys.platform == 'darwin' else 1024)}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ('parent', 'candidate', 'output'):
        parser.add_argument('--' + name, type=Path, required=True)
    parser.add_argument('--clang', default='clang')
    parser.add_argument('--pkg-config', default='pkg-config')
    parser.add_argument('--sizes', nargs='+', type=int, default=[0, 4096, 8192])
    parser.add_argument('--repeats', type=int, default=7)
    parser.add_argument('--opt', choices=('O0', 'O2'), default='O2')
    opts = parser.parse_args()
    if sys.platform not in ('linux', 'darwin') or opts.repeats < 1 or min(opts.sizes) < 0:
        parser.error('requires Linux or macOS, nonnegative sizes and positive repeats')
    out = opts.output.resolve()
    out.mkdir(parents=True, exist_ok=False)
    env = dict(os.environ, GC_FREE_SPACE_DIVISOR='4')
    commands, programs = [], {}
    config = {'platform': platform.platform(), 'machine': platform.machine(),
              'clang': subprocess.check_output([opts.clang, '--version'], text=True),
              'sizes': opts.sizes, 'repeats': opts.repeats, 'llvm_opt': opts.opt,
              'runtime_opt': 'O2', 'GC_FREE_SPACE_DIVISOR': '4', 'producers': {},
              'inputs': {}, 'argv': commands}

    def build(*args, **kwargs):
        command = list(map(str, args))
        commands.append(command)
        (out / 'build.json').write_text(json.dumps(config, indent=2) + '\n')
        return subprocess.run(command, env=env, check=True, **kwargs)

    def flags(option):
        return shlex.split(build(opts.pkg_config, option, 'bdw-gc', 'gmp',
                                 capture_output=True, text=True).stdout)

    cflags, libs = flags('--cflags'), flags('--libs')
    config['native_flags'] = {'cflags': cflags, 'libs': libs}
    runtime = ROOT / 'runtime/mlf_runtime.c'
    foundation = ROOT / 'libraries/mlf-foundation/Bootstrap'
    for item in (runtime, *runtime.parent.glob('*.h'),
                 *(foundation / name for name in ('IndexVec.hs', 'Types.hs', 'Std.hs'))):
        config['inputs'][str(item)] = digest(item)
    build(opts.clang, '-O2', '-std=c11', *cflags, '-c', runtime, '-o', out / 'runtime.o')
    # The ordinary executable is timed. A second link of the same LLVM object
    # reads collector allocation volume once, after main, with its own oracle.
    meter = out / 'allocated.c'
    meter.write_text('#include <gc.h>\n#include <stdio.h>\n'
                     'static void __attribute__((destructor)) report(void) {\n'
                     '  fprintf(stderr, "%zu\\n", (size_t)GC_get_total_bytes());\n}\n')
    build(opts.clang, '-O2', *cflags, '-c', meter, '-o', out / 'allocated.o')
    for label in ('parent', 'candidate'):
        compiler = getattr(opts, label).resolve(strict=True)
        identity = build(compiler, '--implementation-identity', capture_output=True, text=True).stdout.strip()
        config['producers'][label] = {'path': str(compiler), 'identity': identity, 'sha256': digest(compiler)}
        for fixture in ('FoldM', 'Iteration'):
            src = FIXTURES / (fixture + '.hs')
            config['inputs'][str(src)] = digest(src)
            stem = out / (label + '-' + fixture)
            llvm = stem.with_suffix('.ll')
            with llvm.open('wb') as stream:
                build(compiler, '--no-prelude', '-i', ROOT / 'libraries/mlf-foundation',
                      '--emit-llvm-gc', src, stdout=stream)
            obj = stem.with_suffix('.o')
            build(opts.clang, '-' + opts.opt, '-Wno-override-module', '-c', llvm, '-o', obj)
            measured = stem.with_suffix('.allocation')
            build(opts.clang, obj, out / 'runtime.o', *libs, '-lm', '-o', stem)
            build(opts.clang, obj, out / 'runtime.o', out / 'allocated.o', *libs, '-lm', '-o', measured)
            config['producers'][label][fixture] = {
                'llvm_bytes': llvm.stat().st_size, 'llvm_sha256': digest(llvm),
                'binary_sha256': digest(stem), 'allocation_binary_sha256': digest(measured)}
            programs[label, fixture] = stem, measured
    (out / 'build.json').write_text(json.dumps(config, indent=2) + '\n')

    summary = []
    with (out / 'runs.jsonl').open('w') as stream:
        for mode in MODES:
            fixture = 'FoldM' if mode == 'foldM' else 'Iteration'
            for size in opts.sizes:
                args = [str(size)] if mode == 'foldM' else [mode, str(size)]
                answer = f'{size}\n' if mode == 'foldM' else expected(mode, size)[1]
                samples = {'parent': [], 'candidate': []}
                allocated = {}
                for round_id in range(opts.repeats + 1):
                    for label in (('parent', 'candidate') if round_id % 2 == 0 else ('candidate', 'parent')):
                        plain, meter = programs[label, fixture]
                        argv = [str(meter if round_id == 0 else plain), *args]
                        row = measure(argv, out, env)
                        row.update(label=label, mode=mode, n=size, round=round_id, argv=argv)
                        stream.write(json.dumps(row) + '\n')
                        stream.flush()
                        if row['exit'] or row['stdout'] != answer:
                            raise RuntimeError(f'{label} {mode} {size}: {row}')
                        if round_id == 0:
                            allocated[label] = int(row['stderr'])
                        elif row['stderr']:
                            raise RuntimeError(row['stderr'])
                        else:
                            samples[label].append(row)
                for label, rows in samples.items():
                    summary.append({'label': label, 'mode': mode, 'n': size,
                                    'gc_allocated_bytes': allocated[label],
                                    'median_cpu_seconds': statistics.median(x['cpu_seconds'] for x in rows),
                                    'median_peak_rss_bytes': statistics.median(x['peak_rss_bytes'] for x in rows)})
    (out / 'summary.json').write_text(json.dumps(summary, indent=2) + '\n')


if __name__ == '__main__':
    main()
