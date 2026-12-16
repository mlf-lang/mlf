#!/usr/bin/env python3
"""Qualify authenticated direct-host binaries without emitting implementation source."""
from __future__ import annotations
import argparse
import hashlib
import json
import math
import os
from pathlib import Path
import re
import runpy
import shutil
import signal
import subprocess
import sys
import time
import types

try:
    import resource
except ImportError:
    resource = None

ROOT = Path(__file__).resolve().parents[2]
# In the serial command the parser banner follows the recursive cases. The
# parallel route must return those same bytes, in the same order.
FRONTEND_PARTS = (
    ('programs', b'shared frontend: qualified recursive inference checks passed\n'),
    ('declarations', b'shared frontend: declaration provenance and declared forall field checks passed\n'
                     b'shared frontend: recursive inference checks passed\n'),
    ('grammar', b'shared frontend: parser and namespace checks passed\n'),
)
FRONTEND_CASES = [
    ('frontend', '--frontend', b''.join(output for _, output in FRONTEND_PARTS)),
    ('native-first', '--native-first', b'shared frontend: first native semantics checks passed\n'),
    ('native-second', '--native-second', b'shared frontend: checks passed\n'),
]
# O0's canonical-prelude workload is substantially slower even on the upstream
# compiler. Select limits only from the authenticated producer, never a CLI
# optimization label. O2's native-first margin is justified separately below.
# CI166 exhausted 2400s after the qualified-recursion banner. The residual
# suite grew from 90 to 163 literal compilation calls; allow a bounded 3600s
# for O0 frontend only, without changing its cases/order or the 120m job bound.
def frontend_case_timeout(name, optimization, frontend_seconds=None):
    if optimization not in ('0', '2'):
        raise ValueError('unsupported authenticated optimization level')
    if name not in {case[0] for case in FRONTEND_CASES}:
        raise ValueError('unknown frontend case')
    maximum = 3600 if optimization == '0' else 1800
    if frontend_seconds is not None and not 1 <= frontend_seconds <= maximum:
        raise ValueError('frontend timeout must be between 1 and ' + str(maximum) + ' seconds')
    if name == 'frontend':
        return frontend_seconds if frontend_seconds is not None else (3600 if optimization == '0' else 1200)
    if optimization == '0':
        # Exact six-case O0 diagnosis passed in 1051s; CI exhausted 1200s.
        # Preserve the five-case native-second limit rather than enlarging all.
        return 1800 if name == 'native-first' else 1200
    # CI167 timed out at 120s with the identical binary that passed CI166.
    # Only these six closed native-first checks get additional finite margin.
    return 180 if name == 'native-first' else 120

ORACLES = ['tests/async-task/suite.stdout', 'tests/async-task/processes.stdout',
           'tests/async-task/wait-graph.stdout', 'tests/async-process/suite.stdout']
TRANSFER_RECEIPT = 'transfer-receipt.json'


def prepared_verifier():
    path = Path(__file__).resolve().with_name('verify_prepared_libraries.py')
    module = types.ModuleType('verify_prepared_libraries')
    module.__file__ = str(path)
    exec(compile(path.read_bytes(), str(path), 'exec'), module.__dict__)
    return module


def builtin_verifier():
    path = Path(__file__).resolve().with_name('verify_builtin_prelude.py')
    module = types.ModuleType('verify_builtin_prelude')
    module.__file__ = str(path)
    exec(compile(path.read_bytes(), str(path), 'exec'), module.__dict__)
    return module


def sha(path):
    digest = hashlib.sha256()
    with Path(path).open('rb') as stream:
        for chunk in iter(lambda: stream.read(1024 * 1024), b''):
            digest.update(chunk)
    return digest.hexdigest()


def identified(path):
    path = Path(path).resolve(strict=True)
    return {'path': str(path), 'sha256': sha(path)}


def verify_file(item, expected=None):
    if not isinstance(item, dict) or not isinstance(item.get('path'), str):
        raise ValueError('missing input path in producer receipt')
    path = Path(item['path'])
    if not path.is_absolute() or not path.is_file() or path.resolve() != path:
        raise ValueError('producer input is not a resolved regular file: ' + str(path))
    if expected is not None and path != Path(expected).resolve():
        raise ValueError('producer resolved a different input: ' + str(path))
    if sha(path) != item.get('sha256'):
        raise ValueError('producer input changed: ' + str(path))


def verify_recorded_file(item):
    if not isinstance(item, dict) or not isinstance(item.get('path'), str):
        raise ValueError('missing input path in producer receipt')
    path = Path(item['path'])
    if not path.is_absolute():
        raise ValueError('producer input is not an absolute path: ' + str(path))
    digest = item.get('sha256')
    if not isinstance(digest, str) or not re.fullmatch(r'[0-9a-f]{64}', digest):
        raise ValueError('invalid input digest in producer receipt: ' + str(path))


def package_records_sha256(dump):
    records = sorted(dump.rstrip(b'\n').split(b'\n---\n'))
    return hashlib.sha256(b'\n---\n'.join(records)).hexdigest()


def snapshot_identity(level, root=None):
    root = (ROOT if root is None else Path(root)).resolve()
    required = ('GITHUB_REPOSITORY', 'RUNNER_OS', 'RUNNER_ARCH', 'RUNNER_TEMP', 'GITHUB_RUN_ID', 'GITHUB_SHA')
    missing = [name for name in required if not os.environ.get(name)]
    if missing:
        raise ValueError('missing CI transfer context: ' + ', '.join(missing))
    cleanup = root / 'tools/release/cleanup-ghc-install.py'
    recipe = root / '.github/actions/shared-ghc-install/action.yml'
    install = runpy.run_path(str(cleanup))
    return {
        'format': 1,
        'kind': 'shared',
        'repository': os.environ['GITHUB_REPOSITORY'],
        'os': os.environ['RUNNER_OS'],
        'arch': os.environ['RUNNER_ARCH'],
        'prefix': str(Path(os.environ['RUNNER_TEMP']) / 'ghc'),
        'bindist': install['SHA256'],
        'cleanup': sha(cleanup),
        'recipe': sha(recipe),
        'optimization': level,
        'workspace': str(root),
        'run': os.environ['GITHUB_RUN_ID'],
        'sha': os.environ['GITHUB_SHA'],
    }


def verify_consumer_ghc_install(producer, prefix=None):
    """Verify the consumer's pinned GHC installation matches the producer receipt."""
    verify_file(producer.get('ghc'))
    verify_file(producer.get('ghc_settings'))
    toolchain = producer.get('toolchain', {})
    verify_file(toolchain.get('actual_ghc'))
    if prefix is not None:
        resolved_prefix = Path(prefix).resolve()
        for path, digest in toolchain.get('files', {}).items():
            candidate = Path(path)
            if candidate.is_relative_to(resolved_prefix) or (
                candidate.exists() and candidate.resolve().is_relative_to(resolved_prefix)
            ):
                verify_file({'path': path, 'sha256': digest})
    dependencies = producer.get('installed_dependencies', {}).get('files', {})
    if not dependencies:
        raise ValueError('missing installed dependency closure')
    for path, digest in dependencies.items():
        verify_file({'path': path, 'sha256': digest})


def is_transferred_build(receipt_path):
    transfer_path = Path(receipt_path).resolve(strict=True).parent / TRANSFER_RECEIPT
    return transfer_path.is_file() and not transfer_path.is_symlink()


def authenticate_transferred_build(receipt_path, binaries, root=None):
    """Verify a shared producer unpacked by ghc-snapshot.py in the same CI run."""
    receipt_path = Path(receipt_path).resolve(strict=True)
    root = (ROOT if root is None else Path(root)).resolve()
    build_dir = receipt_path.parent
    transfer_path = build_dir / TRANSFER_RECEIPT
    if not transfer_path.is_file() or transfer_path.is_symlink():
        raise ValueError('missing or invalid transfer receipt')
    expected_digest = os.environ.get('SHARED_DIGEST', '')
    if not re.fullmatch(r'[0-9a-f]{64}', expected_digest):
        raise ValueError('transferred producer requires SHARED_DIGEST from the issuing CI run')
    transfer = json.loads(transfer_path.read_text())
    if not isinstance(transfer, dict):
        raise ValueError('invalid transfer receipt format')
    if transfer.get('format') != 1 or transfer.get('kind') != 'shared':
        raise ValueError('unsupported transfer receipt format or kind')
    if transfer.get('archive_sha256') != expected_digest:
        raise ValueError('transfer archive digest mismatch')
    producer = authenticate_build_products(receipt_path, binaries, root)
    if transfer.get('optimization') != producer['optimization']:
        raise ValueError('transfer optimization mismatch')
    expected_identity = snapshot_identity(producer['optimization'], root)
    if transfer.get('identity') != expected_identity:
        raise ValueError('transfer snapshot identity mismatch')
    snapshot_tool = root / 'tools/release/ghc-snapshot.py'
    if transfer.get('snapshot_tool_sha256') != sha(snapshot_tool):
        raise ValueError('transfer snapshot tool digest mismatch')
    if transfer.get('receipt_sha256') != sha(receipt_path):
        raise ValueError('transfer producer receipt digest mismatch')
    expected_outputs = {name: entry['sha256'] for name, entry in producer['outputs'].items()}
    if transfer.get('outputs') != expected_outputs:
        raise ValueError('transfer output inventory mismatch')
    objects = producer.get('object_inputs')
    if not isinstance(objects, dict) or not objects or transfer.get('object_inputs') != objects:
        raise ValueError('transfer object inventory mismatch')
    objects_root = build_dir / 'objects'
    if not objects_root.is_dir() or objects_root.is_symlink():
        raise ValueError('missing transferred producer objects directory')
    available = {}
    for path in objects_root.rglob('*'):
        if path.is_symlink():
            raise ValueError('unexpected symlink in producer objects: ' + str(path))
        if path.is_file():
            resolved = path.resolve(strict=True)
            if not resolved.is_relative_to(build_dir):
                raise ValueError('producer object escaped build directory: ' + str(path))
            available[str(path.relative_to(build_dir))] = sha(resolved)
    if available != objects:
        raise ValueError('producer object inventory mismatch')
    check_installed = transfer.get('check_installed')
    if not isinstance(check_installed, bool):
        raise ValueError('invalid transfer installation check flag')
    if check_installed:
        verify_consumer_ghc_install(producer, expected_identity['prefix'])
        if transfer.get('consumer_ghc_info_sha256') != producer['ghc_info_sha256']:
            raise ValueError('transfer consumer GHC info mismatch')
        expected_pkg_sha = package_records_sha256((build_dir / 'packages.txt').read_bytes())
        if transfer.get('consumer_package_database_records_sha256') != expected_pkg_sha:
            raise ValueError('transfer consumer GHC package database mismatch')
    return producer


def authenticate_build(receipt_path, binaries, root=None, *, allow_transferred=True):
    """Require a complete exact-source producer, never merely today's input hashes."""
    receipt_path = Path(receipt_path).resolve(strict=True)
    root = (ROOT if root is None else Path(root)).resolve()
    transfer_path = receipt_path.parent / TRANSFER_RECEIPT
    if os.path.lexists(transfer_path):
        if not allow_transferred:
            raise ValueError('transferred producer receipt is not allowed for local publication')
        return authenticate_transferred_build(receipt_path, binaries, root)
    if (allow_transferred and os.environ.get('SHARED_DIGEST')
            and receipt_path == (root / '.mlf-build/shared-ghc/receipt.json').resolve()):
        raise ValueError('missing transfer receipt for shared CI producer')
    producer = authenticate_build_products(receipt_path, binaries, root)
    for key in ('cc', 'orchestrator', 'ghc', 'ghc_settings'):
        verify_file(producer.get(key))
    toolchain = producer['toolchain']
    verify_file(toolchain['actual_ghc'])
    for path, digest in toolchain['files'].items():
        verify_file({'path': path, 'sha256': digest})
    for path, digest in producer['installed_dependencies']['files'].items():
        verify_file({'path': path, 'sha256': digest})
    return producer


def authenticate_build_products(receipt_path, binaries, root=None):
    """Authenticate checkout inputs, recorded proofs and outputs of an identified producer.

    Consumers without its installed SDK require an independent trusted transfer
    from a producer that already passed authenticate_build.
    """
    root = (ROOT if root is None else Path(root)).resolve()
    binaries = Path(binaries).resolve()
    manifest_path = root / 'shared-sources.json'
    manifest = json.loads(manifest_path.read_text())
    producer = json.loads(Path(receipt_path).read_text())
    if producer.get('complete') is not True or producer.get('typecheck_only') is not False:
        raise ValueError('complete executable-producing build receipt required')
    # Native aggregate build reports currently lack the same per-module producer
    # schema. Do not invent direct-source provenance for those reports.
    if producer.get('producer_host') != 'GHC' or producer.get('implementation_identity') != 'MLF/shared-haskell-v1 GHC':
        raise ValueError('supported direct GHC producer receipt required; native aggregate reports are not sufficient')
    if producer.get('ghc', {}).get('version') != '9.14.1' or producer.get('optimization') not in ['0', '2']:
        raise ValueError('unqualified direct-host toolchain')
    if not {'-fpedantic-bottoms', '-fno-state-hack', '-clear-package-db', '-global-package-db', '-no-user-package-db'}.issubset(producer.get('flags', [])):
        raise ValueError('missing demand-preserving compiler flags')
    for key in ['source_syntax', 'frontend_semantics', 'builtin_interface', 'primitive_abi']:
        if producer.get(key) != manifest.get(key):
            raise ValueError('source contract changed: ' + key)
    if producer.get('manifest_sha256') != sha(manifest_path):
        raise ValueError('shared manifest changed since build')
    expected_modules = {x['module']: (root / x['path']).resolve() for x in manifest['modules']}
    for key in ['shared_inputs', 'resolved_modules', 'inferred_shared_interfaces']:
        if set(producer.get(key, {})) != set(expected_modules):
            raise ValueError('incomplete producer module inventory: ' + key)
    for name, path in expected_modules.items():
        if not path.is_relative_to(root):
            raise ValueError('shared source escaped checkout: ' + name)
        verify_file(producer['shared_inputs'][name], path)
        verify_file(producer['resolved_modules'][name], path)
        audit = producer['inferred_shared_interfaces'][name]
        if audit.get('unresolved_literal_constraints') is not False or not isinstance(audit.get('signatures'), str):
            raise ValueError('incomplete inferred-interface audit: ' + name)
        if hashlib.sha256(audit['signatures'].encode()).hexdigest() != audit.get('sha256'):
            raise ValueError('inferred-interface audit digest mismatch: ' + name)
    hosts = {*root.glob('host/ghc/**/*.hs'), *root.glob('host/ghc/**/*.c'),
             root / 'runtime/mlf_process_supervisor.c', *root.glob('runtime/*.h')}
    expected_hosts = {str(path.relative_to(root)): path.resolve() for path in hosts}
    if set(producer.get('host_inputs', {})) != set(expected_hosts):
        raise ValueError('incomplete producer host inventory')
    for name, path in expected_hosts.items():
        verify_file(producer['host_inputs'][name], path)
    for path in manifest['host_only']:
        if path not in expected_hosts:
            raise ValueError('manifest host input omitted by producer: ' + path)
    configurations = [root / 'cabal.project', root / 'mlf-shared.cabal', root / 'shared-sources.json',
        *sorted(root.glob('libraries/*/mlf-package.json')), root / 'mlf-package.json',
        root / 'tests/mlf-package.json', root / 'tests/shared/mlf-package.json',
        root / 'testing/mlf-package.json', root / 'testing/tools/mlf-package.json']
    expected_configuration = {str(path.relative_to(root)): path for path in configurations}
    if set(producer.get('configuration_inputs', {})) != set(expected_configuration):
        raise ValueError('incomplete producer configuration inventory')
    for name, path in expected_configuration.items():
        verify_file(producer['configuration_inputs'][name], path)
    tools = {'build_driver': root / 'tools/shared/build.py', 'cabal_manifest': root / 'mlf-shared.cabal'}
    for key, expected in tools.items():
        verify_file(producer.get(key), expected)
    for key in ('cc', 'orchestrator', 'ghc', 'ghc_settings'):
        verify_recorded_file(producer.get(key))
    toolchain = producer.get('toolchain', {})
    verify_recorded_file(toolchain.get('actual_ghc'))
    toolchain_files = toolchain.get('files', {})
    actual = toolchain['actual_ghc']
    if (not isinstance(toolchain_files, dict) or not toolchain_files
            or toolchain_files.get(actual['path']) != actual['sha256']):
        raise ValueError('missing actual compiler/toolchain dependency closure')
    for path, digest in toolchain_files.items():
        verify_recorded_file({'path': path, 'sha256': digest})
    dependencies = producer.get('installed_dependencies', {}).get('files', {})
    if not isinstance(dependencies, dict) or not dependencies:
        raise ValueError('missing installed dependency closure')
    for path, digest in dependencies.items():
        verify_recorded_file({'path': path, 'sha256': digest})
    host_modules = {name: root / path for name, path in {
        'MLF.Primitive': 'host/ghc/MLF/Primitive.hs', 'MLF.Host.Base': 'host/ghc/MLF/Host/Base.hs',
        'MLF.Host.IO': 'host/ghc/MLF/Host/IO.hs', 'MLF.Host.Async': 'host/ghc/MLF/Host/Async.hs'}.items()}
    if set(producer.get('resolved_host_modules', {})) != set(host_modules):
        raise ValueError('missing actual host module resolution')
    for name, path in host_modules.items():
        verify_file(producer['resolved_host_modules'][name], path)
    for file, key in [('packages.txt', 'package_database_sha256'), ('ghc-info.txt', 'ghc_info_sha256')]:
        if sha(Path(receipt_path).parent / file) != producer.get(key):
            raise ValueError('producer toolchain evidence changed: ' + file)
    expected_outputs = {x['name'] for x in manifest['executables']}
    if set(producer.get('outputs', {})) != expected_outputs:
        raise ValueError('incomplete producer executable inventory')
    for name in expected_outputs:
        verify_file(producer['outputs'][name], binaries / name)
    if not producer.get('commands') or any(x.get('exit_code') != 0 for x in producer['commands']):
        raise ValueError('producer did not finish every command')
    for entry in producer['commands']:
        verify_file({'path': entry['log'], 'sha256': entry['log_sha256']})
    helpers = {'tools/shared/builtin_prelude_identity.py', 'tools/shared/verify_builtin_prelude.py'}
    if set(producer.get('builtin_verification_helpers', {})) != helpers:
        raise ValueError('missing builtin verification helper inventory')
    for name in helpers:
        verify_file(producer['builtin_verification_helpers'][name], root / name)
    if not {'emlf', 'builtin-prelude'}.issubset(expected_outputs):
        raise ValueError('missing canonical builtin verifier/generator outputs')
    builtin_verifier().authenticate(producer.get('builtin_verification'), root,
                                   binaries / 'emlf', binaries / 'builtin-prelude')
    verify_file(producer.get('prepared_verification_helper'), root / 'tools/shared/verify_prepared_libraries.py')
    prepared_verifier().authenticate(producer.get('prepared_verification'), root)
    return producer


def child_cpu_sample():
    """Optional diagnostics only; never turn missing accounting into zero CPU."""
    if resource is None:
        return {'available': False, 'reason': 'resource module unavailable'}
    try:
        usage = resource.getrusage(resource.RUSAGE_CHILDREN)
        values = [usage.ru_utime, usage.ru_stime]
        if any(type(value) not in (int, float) or not math.isfinite(value) or value < 0
               for value in values):
            raise ValueError('invalid child CPU counters')
        return {'available': True, 'user_seconds': values[0], 'system_seconds': values[1]}
    except Exception as error:
        return {'available': False, 'reason': type(error).__name__ + ': ' + str(error)}


def child_cpu_interval(before, after):
    result = {'scope': 'RUSAGE_CHILDREN-reaped-child-interval', 'available': False,
              'limits': 'May omit unreaped/orphan/escaped descendants and include other reaped children; not total process-group CPU or a hardware-cause measurement.'}
    if not before.get('available') or not after.get('available'):
        result['reason'] = 'before: ' + str(before.get('reason', 'available')) + '; after: ' + str(after.get('reason', 'available'))
        return result
    try:
        user = after['user_seconds'] - before['user_seconds']
        system = after['system_seconds'] - before['system_seconds']
        total = user + system
        if any(not math.isfinite(value) or value < 0 for value in (user, system, total)):
            raise ValueError('invalid child CPU interval')
        result.update(available=True, user_seconds=user, system_seconds=system, total_seconds=total)
    except Exception as error:
        result['reason'] = type(error).__name__ + ': ' + str(error)
    return result


def source_compiler_command(argv):
    if Path(argv[0]).name not in ('emlf', 'emlf.exe'):
        return False
    args = argv[1:]
    while args:
        option = str(args[0])
        if option == '-i':
            args = args[2:]
        elif option == '--no-prelude' or (option.startswith('-i') and len(option) > 2):
            args = args[1:]
        else:
            break
    if args and args[0] == 'build':
        return len(args) > 1 and args[1] != '--emit' and '--plan' not in args[1:]
    return (not args or not str(args[0]).startswith('-') or args[0] in
            ('-', '-o', '--build-dir', '--expr', '--type', '--run', '--compile',
             '--emit-llvm', '--emit-llvm-gc', '--emit-native-llvm'))


def dependency_diagnostics(stderr):
    """Separate the compiler's structured decisions from program/error diagnostics."""
    rows = []
    diagnostics = []
    for line in stderr.splitlines(keepends=True):
        match = re.fullmatch(rb'dependency ([^\r\n]+): (native|ir|source|unused) \(([^\r\n]+)\)\n', line)
        if match:
            try:
                name, mode, reason = (field.decode('utf-8') for field in match.groups())
                # The compiler JSON-escapes the label and the reason on each line.
                rows.append(dict(dependency=json.loads('"' + name + '"'), mode=mode,
                                 reason=json.loads('"' + reason + '"')))
                continue
            except (UnicodeDecodeError, json.JSONDecodeError):
                pass
        diagnostics.append(line)
    return rows, b''.join(diagnostics)


# The full Linux campaign owns this directory. Stand-alone, instrumented
# and focused checks keep the original, independent Clang invocation.
RUNTIME_SESSION = 'MLF_DIRECT_RUNTIME_SESSION'
RUNTIME_PROGRESS = b'Building test driver C object\n'


def checked_runtime_evidence(path, cache, argv, result):
    """Verify the service actually used the requested variant, not a test pass."""
    report = json.loads(path.read_bytes())
    [row] = report['runtime_objects']
    [build] = report['builds']
    key = row['key']
    if (report.get('complete') is not True or report.get('cache_directory') != str(cache)
            or type(build.get('cached')) is not bool or type(row.get('cached')) is not bool
            or not re.fullmatch('[0-9a-f]{64}', key)
            or build != {'kind': 'test driver C object', 'key': key, 'cached': row['cached']}
            or row.get('kind') != build['kind'] or row['directory'] != str(cache / key)):
        raise ValueError('invalid direct runtime service receipt')
    # The manager announces each miss, never a hit. Check the raw captures
    # even for supervised workers, which return only filtered diagnostics.
    progress = b'' if row['cached'] else RUNTIME_PROGRESS
    if result.get('stderr_sha256') != hashlib.sha256(progress).hexdigest():
        raise ValueError('direct runtime cache decision differs from its diagnostic')
    compiler, *flags = argv[:-4]
    source = argv[-3]
    stamp_path = cache / key / 'artifact.json'
    verify_file({'path': str(stamp_path), 'sha256': row['artifact_sha256']})
    stamp = json.loads(stamp_path.read_bytes())
    inputs = stamp['inputs']
    variant = inputs['native']['direct-runtime-v1']
    headers = inputs['compiler_dependencies']
    if (stamp.get('key') != key or inputs.get('source') != source or inputs.get('flags') != flags
            or inputs.get('clang') != identified(compiler)
            or len(headers) < 2 or headers.get(source) != sha(source)
            or not variant.get('target') or not variant.get('version')
            or variant['preprocessed_sha256'] != sha(path.parent / 'runtime.i')):
        raise ValueError('direct runtime input identity mismatch')
    for file, digest in headers.items():
        if sha(file) != digest:
            raise ValueError('direct runtime dependency changed: ' + file)
    # B.capture normally logs successful stderr rather than forwarding it.
    # The original direct suites reject successful Clang diagnostics as well.
    commands = report['commands']
    if any(cmd.get('exit_code') != 0 or Path(cmd['stderr']).read_bytes() for cmd in commands):
        raise ValueError('unexpected direct runtime compiler failure or diagnostic')
    probes = [[compiler, '-dumpmachine'], [compiler, '--version'],
              [compiler, *flags, '-E', '-dD', source],
              [compiler, *flags, '-M', '-MT', 'test-driver', source]]
    if ([cmd['argv'] for cmd in commands[:4]] != probes
            or Path(commands[0]['stdout']).read_text().strip() != variant['target']
            or Path(commands[1]['stdout']).read_text() != variant['version']
            or len(commands) != (4 if row['cached'] else 5)
            or (not row['cached'] and commands[-1]['argv'][:-1] != argv[:-1])):
        raise ValueError('direct runtime command differs from its cache decision')
    filename = path.parent / 'runtime.o'
    files = {'object.o': sha(filename)}
    if row['files'] != files or stamp['files'] != files or sha(cache / key / 'object.o') != files['object.o']:
        raise ValueError('direct runtime object changed')
    return dict(key=key, cached=row['cached'], sha256=files['object.o'],
                target=variant['target'], input_count=len(headers), report=identified(path))


def compile_runtime(runner, producer, name, command, *, timeout):
    argv = list(map(str, command))
    raw = os.environ.get(RUNTIME_SESSION)
    source = ROOT / 'runtime/mlf_runtime.c'
    # With three O0 requests, probing and validating the service cost more
    # than compiling directly. Only the six plain O2 requests share work.
    if (not raw or len(argv) != 8 or argv[1] != '-O2'
            or argv[2:-1] != ['-std=c11', '-I' + str(ROOT / 'runtime'), '-c', str(source), '-o']):
        return runner.run(name, command, timeout=timeout)
    root = runner.output.parent
    cache = root / 'runtime-objects'
    if (str(root) != raw or cache.resolve(strict=True) != cache or not cache.is_dir()
            or Path(argv[-1]).parent != runner.output or os.path.lexists(argv[-1])):
        raise ValueError('expected fresh, campaign-owned direct runtime output')
    build = producer.parent
    session = json.loads((root / 'receipt.json').read_bytes())['producer']
    verify_file(session, producer)
    work = runner.output / (name + '.build')
    work.mkdir()
    # All workers authenticated this producer (including compiler-tests)
    # before reaching the runtime compilation, and recheck it at completion.
    tool = build / 'bin/compiler-tests'
    recorded = json.loads(producer.read_bytes())['outputs']['compiler-tests']
    verify_file(recorded, tool)
    runner.run(name, [tool, 'prepare-direct-runtime', build / 'bin/emlf', argv[0], cache, work, argv[1]],
               expected=b'', timeout=timeout)
    verify_file(recorded, tool)
    verify_file(session, producer)
    info = checked_runtime_evidence(work / 'build-report.json', cache, argv, runner.receipt['commands'][-1])
    with (work / 'runtime.o').open('rb') as src, Path(argv[-1]).open('xb') as dest:
        shutil.copyfileobj(src, dest)
    if sha(argv[-1]) != info['sha256']:
        raise ValueError('direct runtime copy changed')
    runner.receipt.setdefault('runtime_objects', []).append(dict(name=name, argv=argv, **info))


def command_diagnostics(argv, stderr):
    if (len(argv) == 7 and Path(argv[0]).name == 'compiler-tests' and argv[1] == 'prepare-direct-runtime'
            and argv[-1] == '-O2' and stderr == RUNTIME_PROGRESS):
        return [], b''  # checked_runtime_evidence matches this one line to a real miss
    return dependency_diagnostics(stderr) if source_compiler_command(argv) else ([], stderr)


def run_build_receipts(runner, binaries, output):
    report = output / 'build-receipts-report.json'
    suite = 'release-build-receipts'
    runner.run('build-receipts', [sys.executable, '-B', ROOT / 'tools/testing/run.py',
             '--inherit-process-group', suite, '--report', report, '--', '--executable',
             binaries / 'build-receipts', '--output', output / 'build-receipts'],
             expected_stderr=os.fsencode(f'{suite}: pass ({report})\n'), timeout=1800)


class CommandRunner:
    def __init__(self, root, output, receipt, save):
        self.root, self.output, self.receipt, self.save = root, output, receipt, save

    @staticmethod
    def stop_group(process):
        # start_new_session gives this command its own original process group.
        # A dead leader (or closed capture pipes) does not mean its children died.
        try:
            os.killpg(process.pid, signal.SIGTERM)
        except ProcessLookupError:
            pass
        try:
            process.communicate(timeout=2)
        except subprocess.TimeoutExpired:
            pass
        finally:
            # Always escalate, including when communicate already returned after
            # the leader exited and a TERM-ignoring child redirected its stdio.
            try:
                os.killpg(process.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
        cleanup = {'scope': 'original-process-group', 'capture_drained': True, 'leader_reaped': True}
        try:
            stdout, stderr = process.communicate(timeout=2)
        except subprocess.TimeoutExpired as error:
            # An escaped descendant can retain these pipes. Do not hang while
            # draining them or signal an unrelated/new process group to fix it.
            stdout, stderr = error.stdout or b'', error.stderr or b''
            cleanup['capture_drained'] = False
            for stream in (process.stdout, process.stderr):
                if stream is not None:
                    stream.close()
            try:
                process.wait(timeout=2)
            except subprocess.TimeoutExpired:
                cleanup['leader_reaped'] = False
        cleanup['complete'] = cleanup['capture_drained'] and cleanup['leader_reaped']
        if not cleanup['complete']:
            cleanup['error'] = 'original process-group cleanup could not drain captures or reap the leader within its bounds'
        return stdout, stderr, cleanup

    def run(self, name, command, *, overrides=None, status=0, expected=None, timeout=180, stdin=None,
            expected_stderr=b''):
        command = list(map(str, command))
        overrides = overrides or {}
        entry = {'name': name, 'argv': command, 'cwd': str(self.root), 'started': time.time(),
                 'timeout_seconds': timeout, 'environment_overrides': overrides, 'state': 'running'}
        if stdin is not None:
            input_path = self.output / (name + '.stdin')
            input_path.write_bytes(stdin)
            entry['stdin_sha256'] = sha(input_path)
        self.receipt['commands'].append(entry)
        self.save()
        stdout, stderr = b'', b''
        started = time.monotonic()
        cpu_before = child_cpu_sample()
        process = None
        group_stopped = False
        try:
            process = subprocess.Popen(command, cwd=self.root, env={**os.environ, **overrides},
                                       stdin=subprocess.PIPE if stdin is not None else None,
                                       stdout=subprocess.PIPE, stderr=subprocess.PIPE, start_new_session=True)
            try:
                stdout, stderr = process.communicate(input=stdin, timeout=timeout)
            except subprocess.TimeoutExpired:
                entry['timed_out'] = True
                stdout, stderr, entry['cleanup'] = self.stop_group(process)
                group_stopped = True
            entry['exit_code'] = process.returncode
            if entry.get('timed_out'):
                raise RuntimeError(name + ' exceeded ' + str(timeout) + ' seconds')
            modes, diagnostics = command_diagnostics(command, stderr)
            if Path(command[0]).name in ('mlfpkg', 'mlfpkg.exe') and '--manifest' in command:
                modes, diagnostics = dependency_diagnostics(stderr)
                diagnostics = b''.join(line for line in diagnostics.splitlines(keepends=True)
                                       if not re.fullmatch(rb'Building [^\r\n]+\n', line))
            if modes:
                entry['dependency_modes'] = modes
            if process.returncode != status or (expected is not None and stdout != expected) or (status == 0 and diagnostics != expected_stderr):
                raise RuntimeError(name + ' failed; see ' + str(self.output / (name + '.stderr')))
            entry['state'] = 'passed'
            return subprocess.CompletedProcess(command, process.returncode, stdout, diagnostics)
        except BaseException as error:
            entry['state'] = 'failed'
            entry['error'] = str(error)
            if process is not None:
                if not group_stopped:
                    stdout, stderr, entry['cleanup'] = self.stop_group(process)
                entry['exit_code'] = process.returncode
            raise
        finally:
            for suffix, data in [('stdout', stdout), ('stderr', stderr)]:
                path = self.output / (name + '.' + suffix)
                path.write_bytes(data)
                entry[suffix + '_sha256'] = sha(path)
            entry['seconds'] = time.monotonic() - started
            entry['child_cpu'] = child_cpu_interval(cpu_before, child_cpu_sample())
            self.save()


def main(*, runner_factory=CommandRunner, frontend_groups=None, runtime_service=False):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--bin-dir', type=Path, required=True)
    parser.add_argument('--build-receipt', type=Path)
    parser.add_argument('--output', type=Path, required=True)
    parser.add_argument('--cc', default=os.environ.get('CC', 'cc'))
    parser.add_argument('--clang', default=os.environ.get('CLANG', 'clang'),
                        help='Clang for generated native ordered-map controls')
    parser.add_argument('--frontend-timeout', type=int,
                        help='bounded frontend override: O0 1..3600, O2 1..1800; defaults come from authenticated optimization')
    args = parser.parse_args()
    if args.frontend_timeout is not None and not 1 <= args.frontend_timeout <= 3600:
        parser.error('frontend timeout must be between 1 and 3600 seconds')
    binaries, output = args.bin_dir.resolve(), args.output.resolve()
    output.mkdir(parents=True, exist_ok=False)
    receipt = {'format': 1, 'complete': False, 'source_mode': 'authenticated direct committed shared source',
               'commands': []}

    def save():
        temporary = output / 'receipt.json.new'
        temporary.write_text(json.dumps(receipt, indent=2) + '\n')
        temporary.replace(output / 'receipt.json')

    save()
    previous = os.environ.pop(RUNTIME_SESSION, None)
    try:
        if os.name != 'posix':
            raise ValueError('direct async fixture qualification requires a POSIX host')
        build_receipt = (args.build_receipt or binaries.parent / 'receipt.json').resolve(strict=True)
        producer = authenticate_build(build_receipt, binaries, ROOT)
        budgets = {name: frontend_case_timeout(name, producer['optimization'], args.frontend_timeout)
                   for name, _, _ in FRONTEND_CASES}
        receipt['execution_budgets'] = budgets
        receipt['producer'] = {**identified(build_receipt), 'host': producer['producer_host'],
                               'optimization': producer['optimization']}
        compiler = shutil.which(args.cc)
        if not compiler:
            raise ValueError('missing C fixture compiler: ' + args.cc)
        receipt['fixture_compiler'] = identified(compiler)
        compiler = receipt['fixture_compiler']['path']
        receipt['orchestrator'] = identified(sys.executable)
        runner = runner_factory(ROOT, output, receipt, save)
        run_build_receipts(runner, binaries, output)
        process_helper, task_helper = output / 'process-fixture', output / 'task-fixture'
        for name, source, destination in [('process', 'tests/async-process/fixture.c', process_helper),
                                           ('task', 'tests/async-task/fixture.c', task_helper)]:
            runner.run(name + '-fixture', [compiler, '-O2', '-std=c11', '-Wall', '-Wextra', '-Werror', ROOT / source, '-o', destination])
        specs = [('async-task', ORACLES[0], task_helper), ('async-task-processes', ORACLES[1], task_helper),
                 ('async-task-wait-graph', ORACLES[2], task_helper), ('async-process', ORACLES[3], process_helper)]
        for name, oracle, helper in specs:
            work = output / (name + '-work')
            work.mkdir()
            runner.run(name, [binaries / name], overrides={'MLF_ASYNC_FIXTURE': str(helper), 'MLF_ASYNC_WORK': str(work)},
                       expected=(ROOT / oracle).read_bytes())
        work = output / 'panic-work'
        work.mkdir()
        result = runner.run('async-process-panic', [binaries / 'async-process-panic'], status=1, expected=b'',
                            overrides={'MLF_ASYNC_FIXTURE': str(process_helper), 'MLF_ASYNC_WORK': str(work)})
        if b'async-scope-panic' not in result.stderr:
            raise RuntimeError('panic failed for unrelated reason')
        runner.run('panic-child-reaped', [process_helper, 'assert-gone', work / 'panic.pid'])
        for name, option, expected in FRONTEND_CASES:
            if name == 'frontend' and producer['optimization'] == '2' and frontend_groups is not None:
                frontend_groups(runner, binaries / 'shared-frontend', budgets[name])
                continue
            runner.run('shared-frontend-' + name, [binaries / 'shared-frontend', option], expected=expected,
                       timeout=budgets[name])
        if runtime_service and sys.platform == 'linux':
            (output / 'runtime-objects').mkdir()
            os.environ[RUNTIME_SESSION] = str(output)
        runner.run('ordered-map', [sys.executable, '-B', ROOT / 'tools/shared/test_ordered_map.py',
                   '--build-receipt', build_receipt, '--clang', args.clang,
                   '--output', output / 'ordered-map'], timeout=600)
        runner.run('bulk-crc', [sys.executable, '-B', ROOT / 'tools/shared/test_crc32.py',
                   '--build-receipt', build_receipt, '--clang', args.clang,
                   '--output', output / 'bulk-crc'], timeout=600)
        runner.run('query-json', [sys.executable, '-B', ROOT / 'tools/shared/test_query_json.py',
                   '--build-receipt', build_receipt, '--clang', args.clang,
                   '--output', output / 'query-json'], timeout=1200)
        runner.run('byte-array-copy', [sys.executable, '-B', ROOT / 'tools/shared/test_byte_array_copy.py',
                   '--build-receipt', build_receipt, '--output', output / 'byte-array-copy'], timeout=300)
        runner.run('utf8-length', [sys.executable, '-B', ROOT / 'tools/shared/test_utf8_length.py',
                   '--build-receipt', build_receipt, '--clang', args.clang,
                   '--output', output / 'utf8-length'], timeout=600)
        runner.run('byte-array-equal', [sys.executable, '-B', ROOT / 'tools/shared/test_byte_array_equal.py',
                   '--build-receipt', build_receipt, '--clang', args.clang,
                   '--output', output / 'byte-array-equal'], timeout=600)
        runner.run('parser-satisfy', [sys.executable, '-B', ROOT / 'tools/shared/test_parser_satisfy.py',
                   '--build-receipt', build_receipt, '--output', output / 'parser-satisfy'], timeout=300)
        runner.run('candidate-selection', [sys.executable, '-B', ROOT / 'tools/shared/test_candidate_selection.py',
                   '--build-receipt', build_receipt, '--clang', args.clang,
                   '--output', output / 'candidate-selection'], timeout=600)
        runner.run('metadata-receipt', [sys.executable, '-B', ROOT / 'tools/shared/test_metadata_receipt.py',
                   '--build-receipt', build_receipt, '--output', output / 'metadata-receipt'], timeout=300)
        receipt['complete'] = True
    except BaseException as error:
        receipt['error'] = {'type': type(error).__name__, 'message': str(error)}
        raise
    finally:
        os.environ.pop(RUNTIME_SESSION, None)
        if previous is not None:
            os.environ[RUNTIME_SESSION] = previous
        save()


if __name__ == '__main__':
    main()
