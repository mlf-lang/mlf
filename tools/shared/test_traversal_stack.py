"""Run the decoded occurrence and SCC probes on 2 and 8 MiB OS stacks.

python3 -B tools/shared/test_traversal_stack.py --build-receipt .mlf-build/shared-ghc/receipt.json
"""
import argparse
import os
from pathlib import Path
import resource
import shutil
import subprocess
import tempfile

import manifest_toml
from test_direct import authenticate_build
import tomllib


ROOT = Path(__file__).resolve().parents[2]
FIXTURE = ROOT / 'tools/shared/fixtures/item4/TraversalStack.hs'
CASES = 'lambda let rec left right bound spine case forall 8k 32k occurrences unused bottom'.split()


def check(binary, mib):
    def limit():
        resource.setrlimit(resource.RLIMIT_CORE, (0, 0))
        resource.setrlimit(resource.RLIMIT_STACK, (mib << 20, mib << 20))

    for mode in CASES:
        p = subprocess.run([binary], cwd=binary.parent, input=(mode + '\n').encode(),
                           capture_output=True, timeout=60, preexec_fn=limit)
        if mode == 'bottom':
            ok = (p.returncode == 1 and not p.stdout and b'forced body first' in p.stderr
                  and b'forced unused binder' not in p.stderr)
        else:
            ok = p.returncode == 0 and p.stdout == f'PASS {mode}\n'.encode() and not p.stderr
        if not ok:
            raise RuntimeError((binary, mib, mode, p.returncode, p.stdout, p.stderr))
    print(f'PASS {binary} {mib} MiB {len(CASES)} checks')


def build(work, tools, ghc):
    def run(args):
        subprocess.run(args, cwd=work, timeout=1200, check=True)

    runtime = ROOT / 'runtime'
    roots = tomllib.loads((ROOT / 'shared-sources.toml').read_text(encoding='utf-8'))['source_roots']
    # GHC can place C objects beside its inputs. Compile only private copies.
    cbits = [ROOT / 'host/ghc/cbits/host.c', runtime / 'mlf_process_supervisor.c']
    copies = [shutil.copyfile(src, work / src.name) for src in cbits]
    run([ghc, '--make', '-v0', '-O0', '-fpedantic-bottoms', '-fno-state-hack',
         '-package-env', '-', '-no-user-package-db', '-i', *['-i' + str(ROOT / r) for r in roots],
         '-I' + str(runtime), '-outputdir', work, FIXTURE, *copies, '-o', work / 'host'])
    yield work / 'host'

    packages = ['mlf-foundation', 'mlf-frontend', 'mlf-xmlf']
    shutil.copyfile(FIXTURE, work / FIXTURE.name)
    manifest = work / 'mlf.toml'
    manifest_toml.write(manifest, {
        'format': 1, 'name': 'traversal-stack', 'version': '0.1.0',
        'dependencies': {p: {'path': os.path.relpath(ROOT / 'libraries' / p, work)} for p in packages},
        'executables': {'depth': {'main': FIXTURE.name, 'profile': 'compact-gc',
                                  'source-syntax': 'shared-haskell-v1', 'dependencies': packages}},
    })
    for backend in ('llvm', 'mlf-ncg'):
        run([tools / 'mlfpkg', '--offline', '--locked', '--manifest', manifest,
             '--backend=' + backend, '--compiler', tools / 'emlf', '--runtime', runtime / 'mlf_runtime.c',
             '--cache-dir', work / ('cache-' + backend), '--build-dir', work / backend,
             '--jobs', '2', '--timeout', '1200', 'build', '--target', 'depth',
             '--crate-layout', 'multi', '--link-mode', 'native'])
        yield work / backend / 'bin/depth'


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--build-receipt', type=Path, required=True)
    receipt = parser.parse_args().build_receipt.resolve(strict=True)
    tools = receipt.parent / 'bin'
    producer = authenticate_build(receipt, tools, ROOT)
    with tempfile.TemporaryDirectory() as directory:
        for binary in build(Path(directory).resolve(), tools, producer['ghc']['path']):
            for mib in (2, 8):
                check(binary, mib)
    authenticate_build(receipt, tools, ROOT)


if __name__ == '__main__':
    main()
