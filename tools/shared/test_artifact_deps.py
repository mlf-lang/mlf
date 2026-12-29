#!/usr/bin/env python3
"""Direct DP v1 cross-reader, admission and atomic publication controls.

python3 -B tools/shared/test_artifact_deps.py \
    --build-receipt .mlf-build/shared-ghc/receipt.json --output /tmp/new-dp
"""
import argparse
import hashlib
import json
import os
from pathlib import Path
import resource
import shutil
import struct
import subprocess
import tempfile
import zlib

from test_artifact_terms import ROOT, RUNNER, compile_host, require, run_compiler, sha
from test_direct import authenticate_build

FIXTURE = ROOT / 'tools/shared/fixtures/ArtifactDeps.hs'
HEADER = b'MLF-DP-STREAM\0\1\0'


def le(n):
    return struct.pack('<I', n)


def block(fields, magic=b'DP\1'):
    crc = zlib.crc32(magic + bytes(4) + fields)
    return magic + le(crc) + fields


def sealed(data):
    return data + hashlib.sha256(data).hexdigest().encode()


def stream(*blocks, header=HEADER, count=None):
    body = b''.join(le(len(b)) + b for b in blocks)
    return sealed(header + body + le(0) + le(len(blocks) if count is None else count))


# Independent golden bytes. All sample lengths fit in a single LEB128 digit.
OWNER = b'\1p\1M'
KEY = OWNER + b'\1x\0'
FACET = b'\1\3Int\1\0'
GUARD = OWNER + b'\1v\1s\1a\1r\1e\0'
HIT = b'\0\0\1x\1' + KEY + FACET
MISS = b'\1\2\1y\0'
USE = b'\0' + KEY + FACET
SITE = b'\1a\2\xce\xb4\1\1g\1\1\0' + KEY + b'\2eq\1\1\2\0'
RICH = block(GUARD + b'\2' + HIT + MISS + b'\1' + USE + b'\1' + SITE)
PLAIN = block(GUARD.replace(b'\1a', b'\1b') + bytes(3))
GOLD = stream(RICH, PLAIN)


def repeated():
    return stream(*(block(GUARD.replace(b'\1a', b'\7' + str(1000000 + i).encode()) + bytes(3))
                    for i in range(8192)))


def long_block(last):
    # Two LEB128 digits encode 4,097. Exercise the large-text path too.
    return block(GUARD.replace(b'\1v', b'\x81\x20' + b'x' * 4096 + last) + bytes(3))


def invalid():
    for i in range(len(GOLD)):
        yield f'prefix-{i}', GOLD[:i]
    yield 'digest', GOLD[:-1] + b'!'
    yield 'extra', GOLD + b'!'
    yield 'version', stream(RICH, header=HEADER[:-2] + b'\2\0')
    yield 'magic', stream(RICH, header=b'X' + HEADER[1:])
    yield 'count', stream(RICH, count=2)
    yield 'order', stream(PLAIN, RICH)
    yield 'duplicate', stream(RICH, RICH)
    yield 'length', sealed(HEADER + le(2**32 - 1) + bytes(8))
    yield 'early-end', sealed(HEADER + bytes(4) + GOLD[16:-64])
    yield 'inner-length', sealed(HEADER + le(len(RICH) + 1) + RICH + le(0) + le(1))
    yield 'overlong', stream(block(GUARD.replace(b'\1M', b'\2\xc0\x80') + bytes(3)))
    yield 'surrogate', stream(block(GUARD.replace(b'\1M', b'\3\xed\xa0\x80') + bytes(3)))
    yield 'long-utf8', stream(long_block(b'\xff'))
    yield 'crc', stream(RICH[:-1] + b'\xff')
    for m in (b'EP\1', b'DP\2'):
        yield 'inner-' + m.hex(), stream(block(GUARD + bytes(3), m))
    # Reseal both layers to reach the decoder, including nested budgets.
    for label, fields in (
        ('utf8', GUARD.replace(b'\1M', b'\1\xff') + bytes(3)),
        ('name', GUARD.replace(b'\1M', b'\0') + bytes(3)),
        ('flag', GUARD[:-1] + b'\2' + bytes(3)),
        ('nonminimal', GUARD + b'\x80\0\0\0'),
        ('count-budget', GUARD + b'\xff\xff\xff\x7f'),
        ('probe-order', GUARD + b'\2' + MISS + HIT + bytes(2)),
        ('use-order', GUARD + b'\0\2' + USE + USE + b'\0'),
        ('site-order', GUARD + b'\0\0\2' + SITE + SITE),
        ('chosen', GUARD + b'\0\0\1' + SITE[:-1] + b'\1'),
        ('disabled', GUARD + b'\0\0\1' + SITE[:-3] + b'\0\2\0'),
        ('tag', GUARD + b'\0\1\6\0'),
        ('padding', GUARD + bytes(4)),
    ):
        yield label, stream(block(fields))


def compile_native(work, receipt):
    # Keep a single native worker and install no tools into the checkout.
    runtime = ROOT / 'runtime'
    clang = Path(shutil.which('clang')).resolve()
    runner = work / 'mlf-build-runner'
    run_compiler(work, [clang, '-O2', '-std=c11', '-Wall', '-Wextra', '-Werror', RUNNER, '-o', runner])
    packages = ['mlf-artifacts', 'mlf-crates', 'mlf-foundation', 'mlf-frontend', 'mlf-language-core']
    project = {
        'format': 1, 'name': 'dependency-blocks', 'version': '0.1.0',
        'dependencies': {p: {'path': os.path.relpath(ROOT / 'libraries' / p, work)} for p in packages},
        'executables': {'deps': {'main': FIXTURE.name, 'profile': 'compact-gc',
                                  'dependencies': packages, 'source-syntax': 'shared-haskell-v1'}},
    }
    shutil.copyfile(FIXTURE, work / FIXTURE.name)
    manifest = work / 'mlf-package.json'
    manifest.write_text(json.dumps(project))
    tools = receipt.parent / 'bin'
    product = work / 'native'
    run_compiler(work, [tools / 'mlfpkg', '--offline', '--locked', '--manifest', manifest,
                        '--backend=mlf-ncg', '--compiler', tools / 'emlf',
                        '--runtime', runtime / 'mlf_runtime.c', '--clang', clang,
                        '--cache-dir', work / 'cache', '--build-dir', product, '--jobs', '1',
                        '--timeout', '1200', 'build', '--target', 'deps', '--crate-layout', 'multi',
                        '--link-mode', 'native'], env=dict(os.environ, MLF_BUILD_RUNNER=str(runner)))
    return product / 'bin/deps'


def qualify(out, binaries):
    paths = []
    for label, data in invalid():
        p = out / (label + '.bad')
        p.write_bytes(data)
        paths.append(p)
    frames = [out / 'a.dp', out / 'b.dp']
    for p, data in zip(frames, (RICH, PLAIN), strict=True):
        p.write_bytes(data)
    deep = repeated()
    large = out / 'large.dp'
    large.write_bytes(long_block(b'y'))
    # Give relative destinations real parents and old contents. On POSIX
    # a drive prefix is an ordinary directory, not an absolute path.
    cwd = out / 'paths'
    cwd.mkdir()
    invalid_paths = ['rel-out.dp', 'sub/rel-out.dp']
    if os.name == 'posix':
        invalid_paths.extend(['C:/tmp/out.dp', r'C:\tmp\out.dp', r'\out.dp'])
    for name in invalid_paths:
        target = cwd / name
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(b'old\0contents\xff')
    occupied = cwd / 'occupied'
    occupied.mkdir()
    invalid_paths.append(str(occupied) + '/')

    def snapshot():
        return {p.relative_to(cwd): None if p.is_dir() else p.read_bytes()
                for p in cwd.rglob('*')}

    original = snapshot()
    results = []
    for engine, binary in binaries.items():
        for stack in (2, 8):
            def limit():
                resource.setrlimit(resource.RLIMIT_STACK, (stack * 2**20,) * 2)

            def check(mode, path, expected, files=()):
                text = ''.join(str(f) + '\n' for f in files) + '\n'
                proc = subprocess.run([binary, mode, path], cwd=cwd, text=True, input=text,
                                      capture_output=True, preexec_fn=limit, timeout=120)
                require(proc.returncode == 0 and proc.stdout.strip() == expected and not proc.stderr,
                        (engine, stack, mode, path, proc.returncode, proc.stdout, proc.stderr))
                require(not list(out.glob('*.stage-*')), 'leaked staging directory')
                require(snapshot() == original, (engine, stack, mode, path, 'changed target or residue'))
                results.append([engine, stack, mode, proc.stdout.strip()])

            dest = out / f'{engine}-{stack}.ds'
            check('controls', dest, 'PASS controls')
            require(dest.read_bytes() == GOLD, 'publication changed after failed producer')
            check('site-limits', dest, 'PASS site limits')
            for name in invalid_paths:
                check('invalid-path', name, 'PASS invalid path')
            check('reject', dest, str(len(paths)), paths)
            check('publish-error', occupied, 'PASS publish error')
            require(occupied.is_dir(), 'replaced destination directory')
            check('stress', dest, '8192')
            require(dest.read_bytes() == deep, 'many-frame stream mismatch')
            check('copy', dest, '1', [large])
            require(dest.read_bytes() == stream(long_block(b'y')), 'long-text mismatch')
            check('copy', dest, '2', frames)
            require(dest.read_bytes() == GOLD, 'independent block/stream mismatch')
    return dict(runs=results, rejected=len(paths), invalid_paths=invalid_paths,
                stress=hashlib.sha256(deep).hexdigest(),
                golden=hashlib.sha256(GOLD).hexdigest())


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('--build-receipt', type=Path, required=True)
    parser.add_argument('--output', type=Path, required=True)
    args = parser.parse_args()
    receipt = args.build_receipt.resolve(strict=True)
    out = args.output.resolve()
    require(not out.is_relative_to(receipt.parent), 'output overlaps producer')
    out.mkdir()
    files = [receipt, FIXTURE, Path(__file__), RUNNER, ROOT / 'runtime/mlf_runtime.c',
             ROOT / 'libraries/mlf-artifacts/Bootstrap/ArtifactDeps.hs']
    inputs = {str(p): sha(p) for p in files}
    producer = authenticate_build(receipt, receipt.parent / 'bin', ROOT)
    with tempfile.TemporaryDirectory(dir=out) as tmp:
        work = Path(tmp)
        binaries = {'ghc': compile_host(work, receipt, producer, FIXTURE),
                    'mlf-ncg': compile_native(work, receipt)}
        images = {name: sha(path) for name, path in binaries.items()}
        results = qualify(out, binaries)
        require(images == {name: sha(path) for name, path in binaries.items()}, 'changed fixture')
    authenticate_build(receipt, receipt.parent / 'bin', ROOT)
    require(all(sha(Path(p)) == digest for p, digest in inputs.items()), 'changed test input')
    results.update(complete=True, inputs=inputs, binaries=images)
    (out / 'receipt.json').write_text(json.dumps(results, indent=2) + '\n')
    print('PASS artifact-deps/cross-engine-streams', results['rejected'], len(results['runs']))


if __name__ == '__main__':
    main()
