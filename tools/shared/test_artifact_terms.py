#!/usr/bin/env python3
"""Qualify XT independently of the binary artifact suite's 16 MiB receipt.

Run under resource_watchdog.py with a fresh output directory, e.g.
python3 -B tools/testing/run.py --inherit-process-group artifact-terms -- \
  --build-receipt .mlf-build/shared-ghc/receipt.json --output "$out"
"""
import argparse
import hashlib
import itertools
import json
import os
from pathlib import Path
import resource
import shutil
import struct
import subprocess
import tempfile

import manifest_toml
import build
from test_direct import authenticate_build

ROOT = Path(__file__).resolve().parents[2]
FIXTURE = ROOT / 'tools/shared/fixtures/item4/TermBlocks.hs'
RUNNER = ROOT / 'runtime/mlf_build_runner.c'
STACKS = (2, 8)
HEADER = b'XT\x01'


def require(ok, message):
    if not ok:
        raise ValueError(message)


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def golden():
    # Manually specified postorder, no production emitter or symbol allocator.
    def op(*values):
        return bytes(values)

    def fixed(value):
        return struct.pack('<q', value)

    lo, hi = fixed(-(1 << 63)), fixed((1 << 63) - 1)
    i, j = fixed(7), fixed(-9)
    x, y = op(0, 1, 0), op(1, 0)
    projection = (op(94, 2, 0) + fixed(-7) + op(1, 0, 1) + b'x' + i +
                  op(0, 1) + hi + op(0) + j + op(1) + i + op(0, 1, 1, 5) + b'other')
    constructor = op(40) + j + op(82, 1, 2, 1) + b'C'
    layout = op(84, 1, 26, 3, 1) + b'D' + op(0, 1, 2, 0)
    first_alt = constructor + layout + op(92, 90, 2, 2, 0, 1) + x
    rows = (op(78) + lo + op(97, 1, 4, 7) + 'δ\0😀'.encode() + op(0, 78) +
            fixed(0x7ff8000000000001) + op(97, 0, 1, 80, 1, 4, 97, 1, 0, 0, 80, 0, 97, 0, 0))
    body = op(41, 77) + lo + op(41, 81, 1, 8, 77) + hi + op(72, 75) + x + op(73) + i
    second_alt = rows + body + op(97, 1, 0, 1, 95, 5) + y + op(92, 91, 1) + y
    case = projection + op(41) + first_alt + second_alt + op(83, 2)
    typ = (op(10, 10, 11, 42, 40) + i + op(41, 40) + j +
           op(44, 2, 3, 41, 45, 43, 46) + i)
    proof = (op(52) + i + op(55, 58, 54) + j + op(53, 10, 10, 11, 57) + i +
             op(40) + j + op(51, 50, 56) + j + op(58, 58, 58, 58))
    first = typ + op(70) + y + proof + op(74, 96) + x
    second = op(41, 41, 79, 1, 71) + x + op(96) + y
    return HEADER + case + first + second + op(76, 2, 0)


def bad_programs():
    var = bytes([70, 0]) + bytes(9)
    false = bytes([79, 0])
    yield b'YT\x01', 'term magic'
    yield b'XT\x02', 'term version'
    yield HEADER + bytes([0]), 'term root'
    yield HEADER + bytes([41, 0]), 'term root'
    yield HEADER + false * 2 + bytes([0]), 'term root'
    yield HEADER + false + bytes(2), 'binary section length/count mismatch'
    yield HEADER + bytes([198, 0]), 'noncanonical binary varint'
    yield HEADER + bytes([70, 1]), 'term local slot'
    yield HEADER + bytes([70, 128, 0]), 'noncanonical binary varint'
    yield HEADER + var + bytes([70, 1]) + bytes(8), 'duplicate term identity'
    yield HEADER + bytes([70, 0]) + bytes(7), 'truncated binary bitstream'
    yield HEADER + bytes([80, 1, 0, 1, 240]), 'truncated binary UTF-8 scalar'
    yield HEADER + bytes([80, 1, 0, 0]), 'type symbol bytes'
    yield HEADER + bytes([80, 1, 0, 1, 97, 80, 1, 1, 1, 97]), 'duplicate type symbol'
    yield HEADER + bytes([79, 2]), 'term flag'
    yield HEADER + bytes([81, 0, 159, 1]), 'term primitive'
    yield HEADER + bytes([82, 255, 255, 255, 7]), 'term arity'
    yield HEADER + false + bytes([82, 1]), 'term type'
    yield HEADER + false + bytes([83, 1]), 'term alternative'
    yield HEADER + false + bytes([76, 1]), 'term binding'
    yield HEADER + false + bytes([95, 1]), 'term row'
    yield HEADER + bytes([76, 0]), 'term let body'
    yield HEADER + bytes([83, 0]), 'term case operands'
    yield HEADER + false + bytes([92, 89]), 'term pattern'
    yield HEADER + false + bytes([84, 1, 28]), 'declaration data'
    yield HEADER + bytes([94, 100]), 'declaration count'
    yield HEADER + bytes([55]) + bytes([53]) * 16384, 'term depth'
    for program in ([127], [72], [41, 53], [10, 41, 11], [50, 50, 74], [55, 41, 58]):
        yield HEADER + bytes(program), 'term instruction or operands'


def run_compiler(work, command, *, env=None):
    subprocess.run(command, cwd=work, env=env, check=True, timeout=1200)


def compile_host(work, receipt, producer, fixture, helpers=()):
    # Link authenticated host objects. Helpers are private modules in the
    # new work directory and are built in dependency order.
    directory = receipt.parent
    flags = ['-XHaskell2010', '-package-env', '-', '-clear-package-db', '-global-package-db',
             '-no-user-package-db', '-hide-all-packages', '-O' + producer['optimization'],
             *build.DEMAND_FLAGS]
    for package in build.PACKAGES:
        flags.extend(['-package', package])
    links = []
    for name, digest in sorted(producer['object_inputs'].items()):
        path = directory / name
        require(sha(path) == digest, 'host object changed ' + name)
        if name.endswith('.o') and name != 'objects/Main.o':
            links.append(path)
    runtime = ROOT / 'runtime'
    for src in (ROOT / 'host/ghc/cbits/host.c', runtime / 'mlf_process_supervisor.c'):
        obj = work / (src.stem + '.o')
        run_compiler(work, [producer['cc']['path'], '-O2', '-std=c11', '-I' + str(runtime), '-c', src, '-o', obj])
        links.append(obj)
    ghc = producer['ghc']['path']
    search = ['-i' + str(work)] if helpers else []
    for source in (*helpers, fixture):
        name = 'Main' if source == fixture else source.stem
        run_compiler(work, [ghc, '-c', *flags, *build.EXHAUSTIVENESS_FLAGS, '-i', *search,
                            '-i' + str(directory / 'objects'), '-o', name + '.o',
                            '-ohi', name + '.hi', source])
    run_compiler(work, [ghc, *flags, '-rtsopts=ignoreAll', 'Main.o', *(p.stem + '.o' for p in helpers),
                        *links, '-o', 'host-fixture'])
    return work / 'host-fixture'


def compile_fixtures(work, receipt, producer, fixture=FIXTURE, extra_packages=()):
    directory = receipt.parent
    # Each native build uses its own offline project and the checked-in runtime.
    runtime = ROOT / 'runtime'
    binaries = {'ghc': compile_host(work, receipt, producer, fixture)}
    packages = ['mlf-artifacts', 'mlf-crates', 'mlf-foundation', 'mlf-frontend', 'mlf-language-core', *extra_packages]
    project = {
        'format': 1, 'name': 'term-blocks', 'version': '0.1.0',
        'dependencies': {p: {'path': os.path.relpath(ROOT / 'libraries' / p, work)} for p in packages},
        'executables': {'terms': {'main': fixture.name, 'profile': 'compact-gc',
                                  'dependencies': packages, 'source-syntax': 'shared-haskell-v1'}},
    }
    shutil.copyfile(fixture, work / fixture.name)
    manifest = work / 'mlf.toml'
    manifest_toml.write(manifest, project)
    # The shared GHC snapshot does not ship the native package scheduler.
    # Keep the helper private to this fixture, including on optimizer shards.
    clang = Path(shutil.which('clang')).resolve()
    runner = work / 'mlf-build-runner'
    run_compiler(work, [clang, '-O2', '-std=c11', '-Wall', '-Wextra', '-Werror', RUNNER, '-o', runner])
    native_env = dict(os.environ, MLF_BUILD_RUNNER=str(runner))
    for backend in ('mlf-ncg', 'llvm'):
        product = work / backend
        run_compiler(work, [directory / 'bin/mlfpkg', '--offline', '--locked', '--manifest', manifest,
             '--backend=' + backend, '--compiler', directory / 'bin/emlf',
             '--runtime', runtime / 'mlf_runtime.c', '--clang', clang,
             '--cache-dir', work / ('cache-' + backend), '--build-dir', product, '--jobs', '2',
             '--timeout', '1200', 'build', '--target', 'terms', '--crate-layout', 'multi',
             '--link-mode', 'native'], env=native_env)
        binaries[backend] = product / 'bin/terms'
    return binaries


def qualify(out, binaries):
    expected = golden()
    (out / 'expected.xt').write_bytes(expected)
    cases = list(bad_programs())
    paths = []
    for i, (data, _) in enumerate(cases):
        path = out / f'bad-{i}.xt'
        path.write_bytes(data)
        paths.append(path)
    # A strict prefix must fail. Compare its diagnostic across engines as
    # well as checking every targeted rejection against the table above.
    for length in range(len(expected)):
        path = out / f'prefix-{length}.xt'
        path.write_bytes(expected[:length])
        paths.append(path)
    lines = [error for _, error in cases]
    cuts = []
    runs = []

    def check(name, stack, request, answers, label):
        def limit_stack():
            resource.setrlimit(resource.RLIMIT_STACK, (stack * 2**20, stack * 2**20))

        result = subprocess.run([binaries[name]], input=('\n'.join(map(str, request)) + '\n').encode(),
                                capture_output=True, preexec_fn=limit_stack, timeout=90)
        transcript = out / f'{label}-{stack}.stdout'
        transcript.write_bytes(result.stdout)
        if request[0] == 'read':
            errors = result.stdout.decode().splitlines()[len(cases):-1]
            require(len(errors) == len(expected) and set(errors) <= {
                'declaration count', 'truncated type symbol', 'truncated binary bitstream',
            }, f'{label} invalid prefix rejection')
            if not cuts:
                cuts.extend(errors)
            answers = answers + cuts + ['PASS reader']
        require(result.returncode == 0 and not result.stderr and
                result.stdout == ('\n'.join(answers) + '\n').encode(),
                f'{label} at {stack} MiB failed, exit {result.returncode}, '
                f'{result.stderr[:512]!r}, {result.stdout[:512]!r}')
        runs.append({'case': label, 'stack_mib': stack, 'stdout': sha(transcript)})

    for stack in STACKS:
        written = {}
        for name in binaries:
            path = out / f'{name}-{stack}.xt'
            check(name, stack, ['write', path], ['PASS writer'], name)
            require(path.read_bytes() == expected, name + ' golden mismatch')
            written[name] = path
        for writer, reader in itertools.permutations(binaries, 2):
            check(reader, stack, ['read', written[writer], *paths, 'end'], lines, writer + '-to-' + reader)
        require(all(p.read_bytes() == expected for p in written.values()), 'peer changed a block')
    require(all(path.read_bytes() == data for path, (data, _) in zip(paths, cases)), 'changed probes')
    return {'runs': runs, 'prefixes': cuts,
            'rejects': [dict(sha256=sha(p), error=e) for p, (_, e) in zip(paths, cases)],
            'golden': hashlib.sha256(expected).hexdigest(), 'bytes': len(expected)}


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('--build-receipt', type=Path, required=True)
    parser.add_argument('--output', type=Path, required=True)
    args = parser.parse_args()
    receipt = args.build_receipt.resolve(strict=True)
    out = args.output.resolve()
    require(not out.is_relative_to(receipt.parent), 'output overlaps producer')
    out.mkdir()
    files = (receipt, FIXTURE, Path(__file__), RUNNER, ROOT / 'runtime/mlf_runtime.c',
             Path(manifest_toml.__file__))
    inputs = {str(p): sha(p) for p in files}
    producer = authenticate_build(receipt, receipt.parent / 'bin', ROOT)
    with tempfile.TemporaryDirectory(dir=out) as tmp:
        binaries = compile_fixtures(Path(tmp), receipt, producer)
        images = {name: sha(path) for name, path in binaries.items()}
        results = qualify(out, binaries)
        require(images == {name: sha(path) for name, path in binaries.items()}, 'changed fixture')
    authenticate_build(receipt, receipt.parent / 'bin', ROOT)
    require(all(sha(Path(p)) == digest for p, digest in inputs.items()), 'changed test input')
    results.update(complete=True, inputs=inputs, binaries=images)
    (out / 'receipt.json').write_text(json.dumps(results, indent=2) + '\n')
    print('PASS artifact-terms/cross-engine-blocks', results['golden'], len(results['runs']))


if __name__ == '__main__':
    main()
