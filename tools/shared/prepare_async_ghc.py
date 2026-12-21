#!/usr/bin/env python3
"""Prepare authenticated GHC-origin tools for ordinary async parity, not self-hosting."""
from __future__ import annotations
import argparse
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import types

ROOT = Path(__file__).resolve().parents[2]
IDENTITY = 'MLF/shared-haskell-v1 GHC'
VALID_GHC_JOBS = (1, 2, 4)
PROCESS = r'do { reply <- processSupervisor "MLF-PROCESS-1\0version\0"; printInt (if eqString reply ("0\0" ++ "1\0") then 1 else 0) }'
COMPLETION = r'do { scope <- asyncScopeNew 1 1; asyncNewCompletion scope (\cell -> do { code <- asyncResolveCompletion cell 41; asyncReadCompletion cell printInt (printInt 0) }) (printInt 0); asyncScopeClose scope }'


def available_cpu_count() -> int:
    if hasattr(os, 'sched_getaffinity'):
        try:
            return max(1, len(os.sched_getaffinity(0)))
        except OSError:
            pass
    return max(1, os.cpu_count() or 1)


def default_ghc_jobs(cpus: int | None = None) -> int:
    count = available_cpu_count() if cpus is None else cpus
    if type(count) is not int or count < 1:
        raise ValueError(f'CPU count must be a positive integer: {count!r}')
    if count >= 4:
        return 4
    if count >= 2:
        return 2
    return 1


def resolve_ghc_jobs(ghc_jobs: int | None) -> int:
    if ghc_jobs is None:
        return default_ghc_jobs()
    if type(ghc_jobs) is not int or ghc_jobs not in VALID_GHC_JOBS:
        raise ValueError(f'--ghc-jobs must be one of {VALID_GHC_JOBS}, got {ghc_jobs!r}')
    return ghc_jobs


def authenticator(root):
    path = root / 'tools/shared/test_direct.py'
    module = types.ModuleType('async_direct_authenticator')
    module.__file__ = str(path)
    # A non-main module name deliberately prevents test_direct's CLI from running.
    exec(compile(path.read_bytes(), str(path), 'exec'), module.__dict__)
    return module


def shared_o2(auth, root, receipt, producer_cc):
    # No local-receipt fallback: the CI receiver must have checked the exact
    # run/source/platform/archive and compared the installed SDK before this.
    producer = auth.authenticate_transferred_build(receipt, receipt.parent / 'bin', root)
    transfer = json.loads((receipt.parent / auth.TRANSFER_RECEIPT).read_text())
    if producer['optimization'] != '2' or transfer['check_installed'] is not True:
        raise ValueError('async reuse requires a transferred O2 producer with a checked SDK')
    # Transfer authentication permits different host images for ordinary
    # consumers. This route substitutes for a fresh build with the same host CC.
    auth.verify_file(producer['cc'], producer_cc)
    for path, digest in producer['toolchain']['files'].items():
        auth.verify_file({'path': path, 'sha256': digest})
    return producer


def prepare(root, output, clang, optimization="0", *, producer_cc=None, reuse_shared_o2=False, ghc_jobs=None):
    jobs = resolve_ghc_jobs(ghc_jobs)
    root, output = root.resolve(strict=True), output.resolve()
    if output == root or root.is_relative_to(output):
        raise ValueError('build directory must not contain the checkout')
    shared = root / '.mlf-build/shared-ghc'
    if reuse_shared_o2:
        if (sys.platform != 'linux' or os.environ.get('RUNNER_OS') != 'Linux'
                or optimization != '2'):
            raise ValueError('shared async reuse is only supported on Linux at O2')
        if shared.resolve() != shared or output.is_relative_to(shared) or shared.is_relative_to(output):
            raise ValueError('async output must be separate from the shared producer')
    # The transferred pair is copied into a new consumer-owned bin directory;
    # never mix it with stale local receipts or overwrite the authenticated input.
    output.mkdir(parents=True, exist_ok=not reuse_shared_o2)
    proof_path = output / 'async-tools.json'
    proof = {'format': 1, 'complete': False, 'producer_host': 'GHC',
             'implementation_identity': IDENTITY, 'commands': []}

    def save():
        temporary = output / 'async-tools.json.tmp'
        temporary.write_text(json.dumps(proof, indent=2, sort_keys=True) + '\n')
        temporary.replace(proof_path)

    save()  # Invalidate an earlier success before any operation that can fail.
    auth = authenticator(root)
    selected = shutil.which(clang)
    if selected is None:
        raise ValueError('selected Clang not found')
    runner_clang = Path(selected).resolve(strict=True)
    selected_cc = shutil.which(producer_cc) if producer_cc is not None else selected
    if selected_cc is None:
        raise ValueError('selected GHC producer C compiler not found')
    build_cc = Path(selected_cc).resolve(strict=True)
    inputs = {str(path): auth.identified(path) for path in [
        root / 'runtime/mlf_build_runner.c', root / 'tools/shared/prepare_async_ghc.py',
        root / 'tools/shared/test_direct.py', runner_clang, build_cc]}

    def unchanged():
        for item in inputs.values():
            auth.verify_file(item)

    def run(label, argv, timeout, expected=None):
        argv = list(map(str, argv))
        stdout, stderr = output / (label + '.stdout'), output / (label + '.stderr')
        entry = {'argv': argv, 'exit_code': None}
        proof['commands'].append(entry)
        save()
        with stdout.open('wb') as out, stderr.open('wb') as err:
            result = subprocess.run(argv, cwd=root, stdin=subprocess.DEVNULL,
                                    stdout=out, stderr=err, timeout=timeout, check=False)
        entry.update(exit_code=result.returncode, stdout=auth.identified(stdout),
                     stderr=auth.identified(stderr))
        save()
        if result.returncode != 0:
            raise RuntimeError(label + ' failed; see ' + str(stderr))
        diagnostics = auth.command_diagnostics(argv, stderr.read_bytes())[1] if expected is not None else b''
        if expected is not None and (stdout.read_bytes() != expected or diagnostics):
            raise ValueError(label + ' capability or identity mismatch')

    binaries = output / 'bin'
    receipt = (shared if reuse_shared_o2 else output) / 'receipt.json'

    def authenticate():
        if reuse_shared_o2:
            return shared_o2(auth, root, receipt, build_cc)
        producer = auth.authenticate_build(receipt, binaries, root)
        auth.verify_file(producer['cc'], build_cc)
        return producer

    if reuse_shared_o2:
        transfer = shared / auth.TRANSFER_RECEIPT
        inputs[str(transfer)] = auth.identified(transfer)
        producer = authenticate()
        binaries.mkdir()
        tools = {}
        for name in ('emlf', 'mlfpkg'):
            source = producer['outputs'][name]
            target = binaries / name
            shutil.copy2(source['path'], target)
            tools[name] = {'path': str(target), 'sha256': source['sha256']}
            inputs[str(target)] = tools[name]
        proof.update(route='shared-o2', archive_sha256=os.environ['SHARED_DIGEST'])
    else:
        run('build', [sys.executable, '-B', root / 'tools/shared/build.py', '--bootstrap-only',
                     '--optimization', optimization, '--ghc-jobs', str(jobs),
                     '--cc', build_cc, '--build-dir', output], 18000)
        producer = authenticate()
        tools = producer['outputs']
        proof['route'] = 'local-build'
    if producer.get('optimization') != optimization:
        raise ValueError(f'async parity requested the O{optimization} GHC producer')
    receipt_identity = auth.identified(receipt)
    unchanged()
    runner = binaries / 'mlf-build-runner'
    temporary_runner = binaries / 'mlf-build-runner.new'
    # The runner is a C adjunct, never a new entry in the GHC outputs manifest.
    run('runner-build', [runner_clang, '-O2', '-std=c11', '-Wall', '-Wextra', '-Werror',
                        root / 'runtime/mlf_build_runner.c', '-o', temporary_runner], 120)
    run('runner-protocol', [temporary_runner, '--protocol-version'], 30, b'1\n')
    runner_identity = auth.identified(temporary_runner)
    for name in ('emlf', 'mlfpkg'):
        run(name + '-identity', [binaries / name, '--implementation-identity'], 30,
            (IDENTITY + '\n').encode())
    run('process-capability', [binaries / 'emlf', '--run', '--expr', PROCESS], 60, b'1\n')
    run('completion-capability', [binaries / 'emlf', '--run', '--expr', COMPLETION], 60, b'41\n')
    authenticate()
    auth.verify_file(receipt_identity)
    unchanged()
    auth.verify_file(runner_identity)
    for command in proof['commands']:
        auth.verify_file(command['stdout'])
        auth.verify_file(command['stderr'])
    temporary_runner.replace(runner)
    proof.update(producer_receipt=receipt_identity, inputs=inputs, optimization=optimization,
                 producer_cc=inputs[str(build_cc)], runner_clang=inputs[str(runner_clang)],
                 runner=auth.identified(runner), runner_protocol_version=1,
                 compiler=tools['emlf'], manager=tools['mlfpkg'],
                 complete=True)
    save()
    return proof


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--build-dir', type=Path, default=ROOT / '.mlf-build/async-ghc')
    parser.add_argument('--clang', default=os.environ.get('CC', 'clang'),
                        help='Clang for the local C runner')
    parser.add_argument('--producer-cc',
                        help='expected C compiler for the GHC host inputs; defaults to --clang')
    parser.add_argument('--optimization', choices=('0', '2'), default='0')
    parser.add_argument('--ghc-jobs', type=int, choices=VALID_GHC_JOBS, default=None,
                        help='GHC module workers for local builds (default: largest of 1, 2, 4 within CPU count)')
    parser.add_argument('--reuse-shared-o2', action='store_true',
                        help='use a current-run, SDK-checked Linux shared O2 transfer; requires a new build directory')
    options = parser.parse_args()
    prepare(ROOT, options.build_dir, options.clang, options.optimization,
            producer_cc=options.producer_cc, reuse_shared_o2=options.reuse_shared_o2,
            ghc_jobs=options.ghc_jobs)


if __name__ == '__main__':
    main()
