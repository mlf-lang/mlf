#!/usr/bin/env python3
"""Build the temporary native seed from this checkout's direct GHC producer."""
import argparse
import json
import os
import platform
import re
import runpy
from pathlib import Path
import shutil
import subprocess
import sys

from test_direct import ROOT, authenticate_build, identified, verify_file
import arm64_audit

GHC = 'MLF/shared-haskell-v1 GHC'
NATIVE = 'MLF/shared-haskell-v1 native-MLF'
TOOLS = ('emlf', 'mlfpkg')
VALID_GHC_JOBS = (1, 2, 4)


def available_cpu_count():
    if hasattr(os, 'sched_getaffinity'):
        try:
            return max(1, len(os.sched_getaffinity(0)))
        except OSError:
            pass
    return max(1, os.cpu_count() or 1)


def default_ghc_jobs(cpus=None):
    count = available_cpu_count() if cpus is None else cpus
    if type(count) is not int or count < 1:
        raise ValueError(f'CPU count must be a positive integer: {count!r}')
    if count >= 4:
        return 4
    if count >= 2:
        return 2
    return 1


def authenticate_hosted(receipt, binaries):
    # A sibling worktree may have produced the same shared sources. Authenticate
    # it at its recorded paths first, then compare each build input to this checkout.
    origin = Path(json.loads(receipt.read_text())['build_driver']['path']).parents[2]
    if origin == ROOT:
        return authenticate_build(receipt, binaries, ROOT)
    # The verifier validates its own *recorded path* as well as its bytes.
    # Run the byte-identical verifier there, checking all loaded Python sources
    # against this checkout before opening the other worktree's verifier.
    names = ['test_direct.py', 'verify_builtin_prelude.py', 'builtin_prelude_identity.py',
             'verify_prepared_libraries.py', 'native_install.py']
    for name in names:
        expected = identified(ROOT / 'tools/shared' / name)
        verify_file({'path': str(origin / 'tools/shared' / name), 'sha256': expected['sha256']})
    auth = runpy.run_path(str(origin / 'tools/shared/test_direct.py'))
    producer = auth['authenticate_build'](receipt, binaries, origin)
    inputs = [producer['build_driver'], producer['prepared_verification_helper']]
    for group in ('shared_inputs', 'host_inputs', 'configuration_inputs', 'builtin_verification_helpers'):
        inputs.extend(producer[group].values())
    for item in inputs:
        path = ROOT / Path(item['path']).relative_to(origin)
        verify_file({'path': str(path), 'sha256': item['sha256']})
    return producer


def build(output, product, ghc_build, ncg=None, backend=None):
    selected = arm64_audit.backend_name(backend, ncg)
    host = arm64_audit.host_target(platform.system(), platform.machine())
    if selected == arm64_audit.DIRECT and (product == 'hosted' or host is None):
        raise ValueError('mlf-ncg requires a native seed on a supported target')
    if selected == arm64_audit.CPP and (product == 'hosted' or host != 'darwin-arm64'):
        raise ValueError('cpp-ncg requires a native Darwin arm64 seed')
    output.mkdir(parents=True, exist_ok=False)
    hosted = ghc_build.resolve(strict=True) if ghc_build else output / 'stage0'
    host_bin = hosted / 'bin'
    native_bin = output / 'bin'
    cache = output / 'cache'
    clang = shutil.which(os.environ.get('CC', 'clang'))
    if clang is None:
        raise ValueError('Clang is required to build the native seed')
    clang = Path(clang).resolve(strict=True)
    targets = ('emlf',) if product == 'native-compiler' else TOOLS
    routes = {'hosted': 'direct-GHC', 'native-tools': 'ghc-to-native', 'native-compiler': 'ghc-to-native-compiler'}
    receipt = {'format': 1, 'complete': False, 'route': routes[product],
               'source': subprocess.check_output(['git', 'rev-parse', 'HEAD'], cwd=ROOT, text=True).strip(),
               'commands': [], 'inputs': [identified(clang), identified(__file__),
               identified(ROOT / 'runtime/mlf_build_runner.c')]}
    receipt['backend'] = selected
    receipt['inputs'].append(identified(arm64_audit.__file__))
    if ncg is not None:
        if product == 'hosted':
            raise ValueError('--ncg requires a native seed')
        ncg = ncg.resolve(strict=True)
        receipt['ncg'] = identified(ncg)
        receipt['inputs'].append(receipt['ncg'])
    proof = output / 'bootstrap.json'

    def save():
        temporary = proof.with_suffix('.tmp')
        temporary.write_text(json.dumps(receipt, indent=2) + '\n')
        temporary.replace(proof)

    def run(args, expected=None, env=None):
        entry = {'argv': list(map(str, args)), 'cwd': str(ROOT)}
        receipt['commands'].append(entry)
        save()
        result = subprocess.run(entry['argv'], cwd=ROOT, env=env, text=True,
                                stdout=subprocess.PIPE if expected is not None else None)
        entry['exit_code'] = result.returncode
        save()
        result.check_returncode()
        if expected is not None and result.stdout != expected + '\n':
            raise ValueError(f'unexpected output from {entry["argv"]}: {result.stdout!r}')

    if not ghc_build:
        run([sys.executable, '-B', ROOT / 'tools/shared/build.py', '--bootstrap-only',
             '--optimization', '2', '--ghc-jobs', str(default_ghc_jobs()), '--build-dir', hosted])
    producer = authenticate_hosted(hosted / 'receipt.json', host_bin)
    receipt['stage0'] = {'identity': GHC, 'receipt': identified(hosted / 'receipt.json'),
                         'tools': {name: producer['outputs'][name] for name in TOOLS}}
    for name in TOOLS:
        run([host_bin / name, '--implementation-identity'], GHC)

    # The scheduler is a C adjunct shared by both stages. Build it once and bind
    # the report to the actual scheduler selected for the host-to-native build.
    helper = output / 'mlf-build-runner'
    run([clang, '-O2', '-std=c11', '-Wall', '-Wextra', '-Werror',
         ROOT / 'runtime/mlf_build_runner.c', '-o', helper])
    run([helper, '--protocol-version'], '1')
    runner = identified(helper)
    receipt['stage0']['runner_protocol'] = 1
    receipt['stage0']['runner'] = runner
    receipt['stage0']['tools']['compiler-tests'] = producer['outputs']['compiler-tests']
    if product == 'hosted':
        receipt['complete'] = True
        save()
        return
    run([host_bin / 'mlfpkg', '--manifest', ROOT / 'mlf-package.json', '--compiler', host_bin / 'emlf',
         '--runtime', ROOT / 'runtime/mlf_runtime.c', '--clang', clang,
         *(['--ncg', ncg] if ncg else []),
         *(['--backend=' + selected] if selected == arm64_audit.DIRECT else []), '--locked', '--jobs', '1',
         '--timeout', '21600', '--cache-dir', cache, '--build-dir', output, 'build',
         *[arg for name in targets for arg in ('--target', name)]], env={**os.environ, 'MLF_BUILD_RUNNER': str(helper)})

    report_path = output / 'build-report.json'
    report = json.loads(report_path.read_text())
    toolchain = report['toolchain']
    if (report['complete'] is not True or report['implementation'] != 'MLF'
            or toolchain['implementation-identity'] != GHC or report['cache_directory'] != str(cache)
            or toolchain['compiler'] != producer['outputs']['emlf']
            or toolchain['manager'] != producer['outputs']['mlfpkg']
            or toolchain['clang'] != identified(clang)
            or toolchain.get('ncg') != receipt.get('ncg')
            or len(report['scheduler_results']) != len(report['scheduler'])
            or any(r['complete'] is not True or r['exit_code'] != 0 for r in report['scheduler_results'])
            or not report['scheduler'] or any(s['helper'] != runner for s in report['scheduler'])):
        raise ValueError('native publication has a different producer')
    publications = report['pending-publications']
    if selected == arm64_audit.DIRECT:
        receipt['object_trace'] = arm64_audit.pack_trace(
            report, str(host_bin / 'emlf'), str(clang), str(ROOT / 'runtime/mlf_runtime.c'),
            libraries=sum(j['kind'] == 'library' for s in report['scheduler'] for j in s['jobs']),
            programs=len(targets), target=host)
    elif toolchain.get('backend') == arm64_audit.DIRECT:
        raise ValueError('unrequested in-process seed backend')
    if sorted(p['name'] for p in publications) != sorted(targets):
        raise ValueError('unexpected native publication inventory')
    outputs = {}
    for p in publications:
        name = p['name']
        if not re.fullmatch('[0-9a-f]{64}', p['key']):
            raise ValueError('invalid publication key for ' + name)
        keys = [row['key'] for row in report['builds'] if row['kind'] == 'executable mlf-compiler:' + name]
        stamp = json.loads((cache / p['key'] / 'artifact.json').read_text())
        if keys != [p['key']] or stamp['key'] != p['key'] or stamp['files'] != p['files']:
            raise ValueError('publication differs from the selected build artifact: ' + name)
        destination = native_bin / name
        program = cache / p['key'] / 'program'
        if (program.resolve().parent.parent != cache or p['binary'] != str(program)
                or identified(program)['sha256'] != p['files']['program']):
            raise ValueError('invalid native publication: ' + name)
        outputs[name] = identified(destination)
        if outputs[name]['sha256'] != p['files']['program']:
            raise ValueError('published bytes differ: ' + name)
        run([destination, '--implementation-identity'], NATIVE)
    native = {'identity': NATIVE, 'tools': outputs, 'report': identified(report_path)}
    if 'mlfpkg' in targets:
        published_runner = identified(native_bin / 'mlf-build-runner')
        if published_runner['sha256'] != runner['sha256']:
            raise ValueError('published scheduler differs from the selected helper')
        run([native_bin / 'mlf-build-runner', '--protocol-version'], '1')
        native.update(runner=published_runner, runner_protocol=1)
    authenticate_hosted(hosted / 'receipt.json', host_bin)
    for item in [runner, *receipt['inputs'], receipt['stage0']['receipt'], *receipt['stage0']['tools'].values()]:
        verify_file(item)
    receipt['stage1'] = native
    (output / 'compiler.path').write_text(str(native_bin / 'emlf') + '\n')
    if 'mlfpkg' in targets:
        (output / 'manager.path').write_text(str(native_bin / 'mlfpkg') + '\n')
    receipt['complete'] = True
    save()


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('output', type=Path, help='fresh private directory for both stages')
    modes = parser.add_mutually_exclusive_group()
    modes.add_argument('--hosted-only', action='store_const', dest='product', const='hosted',
                       help='prepare the authenticated tools for semantic smoke')
    modes.add_argument('--native-compiler-only', action='store_const', dest='product', const='native-compiler',
                       help='build the exact native compiler variant for checked-package export')
    parser.set_defaults(product='native-tools')
    parser.add_argument('--ghc-build-dir', type=Path, default=os.environ.get('MLF_GHC_BUILD_DIR'),
                        help='reuse a direct GHC build authenticated against this checkout')
    parser.add_argument('--ncg', type=Path, help='Darwin arm64 MLF IR compiler for the seed')
    parser.add_argument('--backend', choices=arm64_audit.BACKENDS,
                        help='Select seed code generation. cpp-ncg requires --ncg.')
    args = parser.parse_args()
    build(args.output.resolve(), args.product, args.ghc_build_dir, args.ncg, args.backend)
