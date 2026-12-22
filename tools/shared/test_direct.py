#!/usr/bin/env python3
"""Qualify authenticated direct-host binaries without emitting implementation source."""
from __future__ import annotations
import argparse
from concurrent.futures import FIRST_COMPLETED, ThreadPoolExecutor, wait
from contextlib import contextmanager, nullcontext
import hashlib
import json
import math
import os
from pathlib import Path
import re
import runpy
import select
import selectors
import shutil
import signal
import stat
import subprocess
import sys
import threading
import time
import types
import uuid

try:
    import fcntl
except ImportError:
    fcntl = None

try:
    import resource
except ImportError:
    resource = None

DEFAULT_MAX_JOBS = 4
MAX_ALLOWED_JOBS = 8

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


def available_cpu_count() -> int:
    if hasattr(os, 'sched_getaffinity'):
        try:
            return max(1, len(os.sched_getaffinity(0)))
        except OSError:
            pass
    return max(1, os.cpu_count() or 1)


def default_jobs(cpus: int | None = None) -> int:
    count = available_cpu_count() if cpus is None else cpus
    if type(count) is not int or count < 1:
        raise ValueError(f'CPU count must be a positive integer: {count!r}')
    return min(DEFAULT_MAX_JOBS, count)


def resolve_jobs(raw_jobs: int | None) -> int:
    if raw_jobs is None:
        return default_jobs()
    if type(raw_jobs) is not int or raw_jobs < 1 or raw_jobs > MAX_ALLOWED_JOBS:
        raise ValueError(f'--jobs must be an integer between 1 and {MAX_ALLOWED_JOBS}, got {raw_jobs!r}')
    return raw_jobs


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
    # Serialize cold-cache population across concurrent direct sub-suites using
    # a lock file and write-ahead dirty marker beside (never inside) runtime-objects/.
    # Fail closed if a previous lock holder did not confirm strict ECHILD cleanup.
    cancel_event = getattr(runner, 'cancel_event', None)
    if cancel_event is not None and cancel_event.is_set():
        raise _SuiteCancelled(name)
    lock_path = root / '.direct-runtime.lock'
    taint_path = root / '.direct-runtime.tainted'
    lock_file = None
    if fcntl is not None:
        lock_flags = os.O_CREAT | os.O_RDWR | getattr(os, 'O_NOFOLLOW', 0)
        lock_fd = os.open(lock_path, lock_flags, 0o600)
        try:
            if not stat.S_ISREG(os.fstat(lock_fd).st_mode):
                raise ValueError('direct runtime lock path is not a regular file: ' + str(lock_path))
            lock_file = os.fdopen(lock_fd, 'r+b')
        except BaseException:
            os.close(lock_fd)
            raise
    taint_written = False
    attempt_id = uuid.uuid4().hex
    reaped_token = work / '.reaped-token'
    attempt_ctx = {'attempt_id': attempt_id, 'reaped_token': reaped_token, 'entered': False}
    run_succeeded = False
    try:
        if lock_file is not None:
            fcntl.flock(lock_file, fcntl.LOCK_EX)
        if os.path.lexists(taint_path):
            raise RuntimeError(
                'shared direct runtime cache is tainted from an unconfirmed previous cleanup: '
                + str(taint_path)
            )
        if cancel_event is not None and cancel_event.is_set():
            raise _SuiteCancelled(name)
        taint_fd = os.open(
            taint_path,
            os.O_CREAT | os.O_EXCL | os.O_WRONLY | getattr(os, 'O_NOFOLLOW', 0),
            0o600,
        )
        try:
            os.write(taint_fd, (attempt_id + '\n').encode('ascii'))
            os.fsync(taint_fd)
        finally:
            os.close(taint_fd)
        taint_written = True
        prev_attempt = getattr(_RUNTIME_ATTEMPT_TLS, 'current', None)
        _RUNTIME_ATTEMPT_TLS.current = attempt_ctx
        try:
            runner.run(name, [tool, 'prepare-direct-runtime', build / 'bin/emlf', argv[0], cache, work, argv[1]],
                       expected=b'', timeout=timeout)
            run_succeeded = True
        finally:
            _RUNTIME_ATTEMPT_TLS.current = prev_attempt
        if attempt_ctx['entered'] and not _has_valid_reaped_token(reaped_token, attempt_id):
            raise RuntimeError('direct runtime preparation did not confirm process-tree cleanup; cache tainted')
        verify_file(recorded, tool)
        verify_file(session, producer)
        info = checked_runtime_evidence(work / 'build-report.json', cache, argv, runner.receipt['commands'][-1])
    finally:
        try:
            if taint_written:
                if not attempt_ctx['entered'] and run_succeeded:
                    # Mocked runner.run in unit tests never spawned a real process.
                    taint_path.unlink(missing_ok=True)
                elif _has_valid_reaped_token(reaped_token, attempt_id):
                    reaped_token.unlink(missing_ok=True)
                    taint_path.unlink(missing_ok=True)
                # Otherwise intentionally leave taint_path on disk (fail-closed)
                # so no subsequent waiter can reuse a cache with unconfirmed cleanup.
        finally:
            if lock_file is not None:
                try:
                    fcntl.flock(lock_file, fcntl.LOCK_UN)
                finally:
                    lock_file.close()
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


class _SuiteCancelled(Exception):
    """Internal signal that a sibling failure or SIGINT/SIGTERM cancelled a worker."""


_RUNTIME_ATTEMPT_TLS = threading.local()


def _has_valid_reaped_token(token_path: Path, attempt_id: str) -> bool:
    try:
        if not token_path.is_file() or token_path.is_symlink():
            return False
        return token_path.read_text(encoding='ascii').strip() == attempt_id
    except OSError:
        return False


def _write_reaped_token(token_path: Path, attempt_id: str) -> None:
    tmp = token_path.with_suffix('.tmp')
    fd = os.open(tmp, os.O_CREAT | os.O_WRONLY | os.O_TRUNC | getattr(os, 'O_NOFOLLOW', 0), 0o600)
    try:
        try:
            payload = (attempt_id + '\n').encode('ascii')
            view = memoryview(payload)
            while view:
                view = view[os.write(fd, view):]
        finally:
            os.close(fd)
        os.replace(tmp, token_path)
    except BaseException:
        tmp.unlink(missing_ok=True)
        raise


_POSIX_BUILD_SCOPE_EXEC = (
    'import os, sys; '
    'os.environ["MLF_BUILD_SCOPE"] = str(os.getpgrp()); '
    'os.execvp(sys.argv[1], sys.argv[1:])'
)

# Linux-only inline subreaper + MLF_BUILD_SCOPE binder for prepare-direct-runtime.
# Guarantees (1) runtime/mlf_system.h sees MLF_BUILD_SCOPE == getpgrp() so clang
# stays in the owned PGID, and (2) PR_SET_CHILD_SUBREAPER kills and reaps every
# descendant until strict waitpid(-1) ECHILD with zero /proc errors before issuing
# the per-attempt reaped token (fail-closed: any /proc error, timeout before ECHILD,
# or premature kill leaves .direct-runtime.tainted on disk and exits non-zero).
_LINUX_RUNTIME_SCOPE_EXEC = '''
import ctypes, os, pathlib, select, signal, sys, time

def _reap_nonblock():
    reaped = {}
    while True:
        try:
            pid, st = os.waitpid(-1, os.WNOHANG)
        except ChildProcessError:
            return reaped, True
        if pid == 0:
            return reaped, False
        reaped[pid] = os.waitstatus_to_exitcode(st)

def _owned_children():
    raw = pathlib.Path(f'/proc/self/task/{os.getpid()}/children').read_text()
    return [int(x) for x in raw.split()]

def _kill_pgid(pgid, sig):
    try:
        os.killpg(pgid, sig)
    except ProcessLookupError:
        pass

attempt_id = os.environ.pop('_MLF_RUNTIME_ATTEMPT_ID', '')
token_path = os.environ.pop('_MLF_RUNTIME_REAPED_TOKEN', '')

libc = ctypes.CDLL(None, use_errno=True)
if libc.prctl(36, 1, 0, 0, 0) != 0:
    raise OSError(ctypes.get_errno(), 'PR_SET_CHILD_SUBREAPER')

sig_r, sig_w = os.pipe()
os.set_blocking(sig_r, False)
os.set_blocking(sig_w, False)
signal.set_wakeup_fd(sig_w, warn_on_full_buffer=False)

cancelled = []
def _on_sig(signum, _frame):
    if not cancelled:
        cancelled.append(signum)

for s in (signal.SIGTERM, signal.SIGINT):
    signal.signal(s, _on_sig)

child_pid = os.fork()
if child_pid == 0:
    try:
        signal.set_wakeup_fd(-1)
        os.close(sig_r)
        os.close(sig_w)
        for s in (signal.SIGTERM, signal.SIGINT):
            signal.signal(s, signal.SIG_DFL)
        os.setpgid(0, 0)
        os.environ['MLF_BUILD_SCOPE'] = str(os.getpgrp())
        os.execvp(sys.argv[1], sys.argv[1:])
    except BaseException:
        os._exit(127)
try:
    os.setpgid(child_pid, child_pid)
except OSError:
    pass

child_rc = None
echild = False
proc_error = None
while child_rc is None and not cancelled:
    reaped, echild = _reap_nonblock()
    if child_pid in reaped:
        child_rc = reaped[child_pid]
        break
    if echild:
        break
    select.select([sig_r], [], [], 0.01)

# Re-check ECHILD after child_pid exit so any surviving reparented descendant is caught.
if not echild:
    reaped, echild = _reap_nonblock()
    if child_pid in reaped:
        child_rc = reaped[child_pid]

if cancelled and not echild:
    if child_rc is None:
        _kill_pgid(child_pid, cancelled[0])
        _kill_pgid(child_pid, signal.SIGCONT)
    try:
        for pid in _owned_children():
            try:
                os.kill(pid, cancelled[0])
            except ProcessLookupError:
                pass
    except OSError as exc:
        proc_error = repr(exc)
    deadline = time.monotonic() + 0.06
    while time.monotonic() < deadline:
        reaped, echild = _reap_nonblock()
        if child_pid in reaped:
            child_rc = reaped[child_pid]
        if echild:
            break
        time.sleep(0.002)

if not echild:
    if child_rc is None:
        _kill_pgid(child_pid, signal.SIGKILL)
    reap_deadline = time.monotonic() + 2.0
    while True:
        reaped, echild = _reap_nonblock()
        if child_pid in reaped:
            child_rc = reaped[child_pid]
        if echild:
            break
        try:
            for pid in _owned_children():
                try:
                    os.kill(pid, signal.SIGKILL)
                except ProcessLookupError:
                    pass
        except OSError as exc:
            proc_error = repr(exc)
        if time.monotonic() >= reap_deadline:
            break
        time.sleep(0.002)

if not echild or proc_error is not None:
    # Strict fail-closed: never issue reaped token and never exit 0 without confirmed ECHILD.
    os._exit(125)

if token_path and attempt_id:
    # Ephemeral same-host IPC token: atomic write+close+replace is immediately visible via
    # the kernel page cache without stalling cleanup on shared-runner SSD fsync latency.
    tmp = pathlib.Path(token_path + '.tmp')
    fd = os.open(tmp, os.O_CREAT | os.O_WRONLY | os.O_TRUNC | getattr(os, 'O_NOFOLLOW', 0), 0o600)
    try:
        try:
            payload = (attempt_id + '\\n').encode('ascii')
            view = memoryview(payload)
            while view:
                view = view[os.write(fd, view):]
        finally:
            os.close(fd)
        os.replace(tmp, token_path)
    except BaseException:
        tmp.unlink(missing_ok=True)
        os._exit(125)

if cancelled:
    os._exit(128 + cancelled[0])
if child_rc is None:
    os._exit(1)
os._exit(128 + (-child_rc) if child_rc < 0 else child_rc)
'''


def _is_prepare_direct_runtime(command) -> bool:
    return (len(command) >= 2
            and Path(command[0]).name == 'compiler-tests'
            and str(command[1]) == 'prepare-direct-runtime')


class _LeaderWatcher:
    """Observe child exit without reaping so its PGID stays reserved until cleanup."""

    def __init__(self, pid: int):
        self.pid = pid
        self._use_waitid = hasattr(os, 'waitid')
        self._kq = None
        self._exited = False
        self._exit_status: tuple[int, int] | None = None
        if not self._use_waitid and hasattr(select, 'kqueue'):
            kq = select.kqueue()
            ev = select.kevent(pid, filter=select.KQ_FILTER_PROC, flags=select.KQ_EV_ADD,
                               fflags=select.KQ_NOTE_EXIT)
            try:
                kq.control([ev], 0, 0)
            except ProcessLookupError:
                kq.close()
                self._exited = True
            except BaseException:
                kq.close()
                raise
            else:
                self._kq = kq

    def poll(self) -> bool:
        if self._exited:
            return True
        if self._use_waitid:
            try:
                info = os.waitid(os.P_PID, self.pid, os.WEXITED | os.WNOHANG | os.WNOWAIT)
            except ChildProcessError:
                self._exited = True
                return True
            if info is not None:
                self._exited = True
                self._exit_status = (info.si_code, info.si_status)
                return True
            return False
        if self._kq is not None:
            if self._kq.control(None, 1, 0):
                self._exited = True
                return True
        return False

    def matches_expected_exit(self, expected_status: int) -> bool | None:
        if self._exit_status is None:
            return None
        si_code, si_status = self._exit_status
        return si_code == os.CLD_EXITED and si_status == expected_status

    def close(self) -> None:
        if self._kq is not None:
            self._kq.close()
            self._kq = None


def _drain_pipes_step(
    selector: selectors.BaseSelector,
    buffers: dict[int, bytearray],
    read_errors: list[str],
    timeout: float,
) -> None:
    if not selector.get_map():
        if timeout > 0:
            time.sleep(timeout)
        return
    for key, _events in selector.select(timeout=max(0.0, timeout)):
        fd = key.fd
        try:
            chunk = os.read(fd, 65536)
        except BlockingIOError:
            continue
        except OSError as exc:
            read_errors.append(f'fd {fd}: {exc}')
            selector.unregister(key.fileobj)
            continue
        if chunk:
            buffers[fd].extend(chunk)
        else:
            selector.unregister(key.fileobj)


def _signal_pgid(pgid: int, sig: int) -> None:
    try:
        os.killpg(pgid, sig)
    except ProcessLookupError:
        pass
    except PermissionError:
        # Darwin reports EPERM when only zombie members remain in the group.
        if sys.platform != 'darwin':
            raise


def run_owned_process(
    command,
    *,
    cwd,
    env=None,
    stdin_path: Path | None = None,
    timeout: float = 180,
    expected_status: int = 0,
    cleanup_on_exit: bool = True,
    cancel_grace: float = 0.05,
    install_local_signals: bool = False,
    check_cancel=None,
    on_spawn=None,
    state_out: dict | None = None,
) -> dict:
    """Run one command in its own POSIX session with a single linear lifecycle.

    Invariants:
    1. Immediately after subprocess.Popen succeeds, a single try/finally owns
       cleanup so initialization failures never leak a session or unlock early.
    2. All process-group signals happen strictly BEFORE process.wait(). Once
       process.wait() returns, the numeric PID/PGID is never signaled again and
       captured stdout/stderr bytes are never overwritten.
    3. Natural EOF on both stdout and stderr with zero pipe read errors is
       required for eof_complete=True. Forced cleanup preserves partial output
       without signaling escaped sessions, and sets eof_complete=False.
    4. For `compiler-tests prepare-direct-runtime`, bind MLF_BUILD_SCOPE to the
       session/group PGID (and use a Linux PR_SET_CHILD_SUBREAPER launcher) so
       runtime/mlf_system.h keeps clang in the supervised tree and all writers
       are reaped before compile_runtime unlocks fcntl.flock.
    """
    local_signals: list[int] = []
    local_handlers: dict[int, object] = {}
    if install_local_signals and os.name == 'posix' and threading.current_thread() is threading.main_thread():
        def _handle_local(signum, _frame):
            if not local_signals:
                local_signals.append(signum)

        for sig in (signal.SIGINT, signal.SIGTERM):
            if signal.getsignal(sig) != signal.SIG_IGN:
                local_handlers[sig] = signal.signal(sig, _handle_local)

    def _poll_cancel() -> tuple[int | None, bool]:
        if check_cancel is not None:
            sig, ev = check_cancel()
            if sig is not None or ev:
                return sig, ev
        if local_signals:
            return local_signals[0], False
        return None, False

    try:
        c_sig, c_ev = _poll_cancel()
        if c_sig is not None or c_ev:
            return dict(
                pid=None, returncode=None, stdout=b'', stderr=b'',
                timed_out=False, cancelled_signal=c_sig, cancelled_by_event=c_ev,
                eof_complete=False, read_errors=[], cleanup=None,
            )

        is_runtime_prep = _is_prepare_direct_runtime(command)
        attempt_ctx = getattr(_RUNTIME_ATTEMPT_TLS, 'current', None) if is_runtime_prep else None
        if attempt_ctx is not None:
            attempt_ctx['entered'] = True
        use_linux_subreaper = is_runtime_prep and sys.platform == 'linux'
        spawn_env = env
        if use_linux_subreaper:
            spawn_cmd = [sys.executable, '-B', '-c', _LINUX_RUNTIME_SCOPE_EXEC, *map(str, command)]
            if attempt_ctx is not None:
                spawn_env = dict(os.environ if env is None else env)
                spawn_env['_MLF_RUNTIME_ATTEMPT_ID'] = attempt_ctx['attempt_id']
                spawn_env['_MLF_RUNTIME_REAPED_TOKEN'] = str(attempt_ctx['reaped_token'])
            # Subreaper cleanup runs ~65ms (60ms internal TERM grace + SIGKILL + ECHILD +
            # non-fsync atomic token replace + os._exit); 0.35s outer grace leaves >5x
            # margin on loaded CI runners while staying inside run.py's 0.50s grace.
            timeout_grace = 0.35
            eff_cancel_grace = 0.35
            timeout_drain = 0.05
        elif is_runtime_prep and os.name == 'posix':
            spawn_cmd = [sys.executable, '-B', '-c', _POSIX_BUILD_SCOPE_EXEC, *map(str, command)]
            timeout_grace = 0.05
            eff_cancel_grace = 0.05
            timeout_drain = 0.05
        else:
            spawn_cmd = command
            timeout_grace = 0.5
            eff_cancel_grace = cancel_grace
            timeout_drain = 1.0

        # Allocate process-independent selector BEFORE Popen so selector OSError never spawns a child.
        selector = selectors.DefaultSelector()
        try:
            stdin_fh = stdin_path.open('rb') if stdin_path is not None else None
            try:
                process = subprocess.Popen(
                    spawn_cmd, cwd=cwd, env=spawn_env, stdin=stdin_fh,
                    stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                    start_new_session=True,
                )
            finally:
                if stdin_fh is not None:
                    stdin_fh.close()

            # Immediately establish the sole pre-wait cleanup ownership block.
            watcher = None
            buffers: dict[int, bytearray] = {}
            read_errors: list[str] = []
            out_fd = err_fd = -1
            reaped = False
            deadline = time.monotonic() + timeout
            timed_out = False
            cancelled_signal: int | None = None
            cancelled_by_event = False
            eof_complete = False
            cleanup: dict | None = None

            try:
                if on_spawn is not None:
                    on_spawn(process)
                watcher = _LeaderWatcher(process.pid)
                if process.stdout is not None:
                    out_fd = process.stdout.fileno()
                    os.set_blocking(out_fd, False)
                    buffers[out_fd] = bytearray()
                    selector.register(process.stdout, selectors.EVENT_READ)
                if process.stderr is not None:
                    err_fd = process.stderr.fileno()
                    os.set_blocking(err_fd, False)
                    buffers[err_fd] = bytearray()
                    selector.register(process.stderr, selectors.EVENT_READ)

                leader_exited_at: float | None = None
                while True:
                    c_sig, c_ev = _poll_cancel()
                    if c_sig is not None:
                        cancelled_signal = c_sig
                        break
                    if c_ev:
                        cancelled_by_event = True
                        break
                    if watcher.poll():
                        if leader_exited_at is None:
                            leader_exited_at = time.monotonic()
                        if not selector.get_map():
                            eof_complete = not read_errors
                            break
                        matched = watcher.matches_expected_exit(expected_status)
                        drain_grace = 0.05 if matched is False else 0.15
                        if time.monotonic() - leader_exited_at >= drain_grace:
                            break
                    remaining = deadline - time.monotonic()
                    if remaining <= 0:
                        timed_out = True
                        break
                    _drain_pipes_step(selector, buffers, read_errors, min(0.02, remaining))

                # Single pre-wait finalization point: all PGID signals happen strictly BEFORE wait().
                if timed_out:
                    stdout, stderr, cleanup = CommandRunner._cleanup_group_unreaped(
                        process, selector, buffers, read_errors, out_fd, err_fd, watcher,
                        cancel_signal=signal.SIGTERM, grace=timeout_grace, drain_timeout=timeout_drain,
                        check_cancel=_poll_cancel, cancel_grace=eff_cancel_grace,
                    )
                    reaped = True
                elif cancelled_signal is not None or cancelled_by_event:
                    sig_to_send = cancelled_signal if cancelled_signal is not None else signal.SIGTERM
                    stdout, stderr, cleanup = CommandRunner._cleanup_group_unreaped(
                        process, selector, buffers, read_errors, out_fd, err_fd, watcher,
                        cancel_signal=sig_to_send, grace=eff_cancel_grace, drain_timeout=0.05,
                    )
                    reaped = True
                elif not eof_complete:
                    stdout, stderr, cleanup = CommandRunner._cleanup_group_unreaped(
                        process, selector, buffers, read_errors, out_fd, err_fd, watcher,
                        cancel_signal=signal.SIGTERM, grace=0.05, drain_timeout=0.1,
                    )
                    reaped = True
                else:
                    # Natural EOF on both streams with leader exited (still un-reaped, PGID reserved).
                    # When cleanup_on_exit is True, unconditionally clear any surviving redirected-stdio
                    # same-PGID descendants strictly BEFORE process.wait() (never touching escaped PGIDs).
                    if cleanup_on_exit:
                        _signal_pgid(process.pid, signal.SIGKILL)
                    for stream in (process.stdout, process.stderr):
                        if stream is not None:
                            try:
                                stream.close()
                            except OSError:
                                pass
                    process.wait()
                    reaped = True
                    stdout = bytes(buffers.get(out_fd, b''))
                    stderr = bytes(buffers.get(err_fd, b''))

                # On non-Linux POSIX (where _LINUX_RUNTIME_SCOPE_EXEC is not used), issue the
                # per-attempt reaped token only after pre-wait PGID SIGKILL + leader reap succeeded.
                if (not use_linux_subreaper and attempt_ctx is not None and reaped
                        and (cleanup is None or cleanup.get('complete') is True)):
                    _write_reaped_token(attempt_ctx['reaped_token'], attempt_ctx['attempt_id'])

                result = dict(
                    pid=process.pid,
                    returncode=process.returncode,
                    stdout=stdout,
                    stderr=stderr,
                    timed_out=timed_out,
                    cancelled_signal=cancelled_signal,
                    cancelled_by_event=cancelled_by_event,
                    eof_complete=eof_complete,
                    read_errors=read_errors,
                    cleanup=cleanup,
                )
                if state_out is not None:
                    state_out.update(result)
                return result
            except BaseException:
                if not reaped:
                    if watcher is not None:
                        stdout, stderr, cleanup = CommandRunner._cleanup_group_unreaped(
                            process, selector, buffers, read_errors, out_fd, err_fd, watcher,
                            cancel_signal=signal.SIGTERM, grace=eff_cancel_grace, drain_timeout=0.1,
                        )
                    else:
                        # Initialization failed right after Popen: kill owned PGID before wait().
                        # Intentionally do NOT write reaped_token so compile_runtime fails closed.
                        _signal_pgid(process.pid, signal.SIGTERM)
                        _signal_pgid(process.pid, signal.SIGCONT)
                        _signal_pgid(process.pid, signal.SIGKILL)
                        for stream in (process.stdout, process.stderr):
                            if stream is not None:
                                try:
                                    stream.close()
                                except OSError:
                                    pass
                        leader_reaped = True
                        try:
                            process.wait(timeout=2)
                        except subprocess.TimeoutExpired:
                            leader_reaped = False
                        stdout, stderr = bytes(buffers.get(out_fd, b'')), bytes(buffers.get(err_fd, b''))
                        cleanup = {
                            'scope': 'original-process-group',
                            'capture_drained': False,
                            'leader_reaped': leader_reaped,
                            'complete': False,
                            'error': 'process cleanup after initialization failure',
                        }
                    reaped = True
                    if state_out is not None:
                        state_out.update(
                            pid=process.pid, returncode=process.returncode,
                            stdout=stdout, stderr=stderr, cleanup=cleanup,
                        )
                raise
            finally:
                if watcher is not None:
                    watcher.close()
        finally:
            selector.close()
    finally:
        for sig, prev in local_handlers.items():
            signal.signal(sig, prev)


class CommandRunner:
    def __init__(self, root, output, receipt, save, *, lock=None):
        self.root, self.output, self.receipt, self.save = root, output, receipt, save
        self._lock = threading.RLock() if lock is None else lock
        self._cancel_event = threading.Event()
        self._cancel_signal: int | None = None
        self._cancel_hooks: list[object] = []
        self._order_map: dict[str, int] = {}
        self._pending_signals: list[int] = []
        self._signal_scope_active = False

    @property
    def cancel_event(self) -> threading.Event:
        return self._cancel_event

    @property
    def signal_scope_active(self) -> bool:
        return self._signal_scope_active

    @contextmanager
    def signal_scope(self):
        """Install lock-free SIGINT/SIGTERM handlers covering preflight, jobs=1, and pool."""
        install = (os.name == 'posix'
                   and threading.current_thread() is threading.main_thread()
                   and not self._signal_scope_active)
        if not install:
            yield
            return
        previous: dict[int, object] = {}

        def handle_signal(signum, _frame):
            if not self._pending_signals:
                self._pending_signals.append(signum)

        self._signal_scope_active = True
        try:
            for sig in (signal.SIGINT, signal.SIGTERM):
                if signal.getsignal(sig) != signal.SIG_IGN:
                    previous[sig] = signal.signal(sig, handle_signal)
            yield
        finally:
            self._signal_scope_active = False
            for sig, prev in previous.items():
                signal.signal(sig, prev)

    def poll_pending_signal(self) -> int | None:
        if not self._pending_signals:
            return None
        sig = self._pending_signals[0]
        if not self._cancel_event.is_set():
            self.cancel_all(sig)
        return sig

    def set_canonical_order(self, names: list[str]) -> None:
        with self._lock:
            self._order_map = {name: idx for idx, name in enumerate(names)}

    def record_command(self, entry: dict) -> None:
        with self._lock:
            commands = self.receipt['commands']
            commands.append(entry)
            if self._order_map:
                # Keep pre-flight commands in place and maintain canonical order for planned parallel commands.
                prefix = [c for c in commands if c.get('name') not in self._order_map]
                planned = [c for c in commands if c.get('name') in self._order_map]
                planned.sort(key=lambda c: self._order_map[c['name']])
                commands[:] = prefix + planned
            self.save()

    def update_entry(self, entry: dict, **fields) -> None:
        with self._lock:
            entry.update(fields)

    def save_locked(self) -> None:
        with self._lock:
            self.save()

    def register_cancel_hook(self, hook):
        with self._lock:
            if self._cancel_event.is_set():
                sig = self._cancel_signal or signal.SIGTERM
            else:
                self._cancel_hooks.append(hook)
                return hook
        hook(sig)
        return None

    def unregister_cancel_hook(self, hook) -> None:
        if hook is None:
            return
        with self._lock:
            try:
                self._cancel_hooks.remove(hook)
            except ValueError:
                pass

    def cancel_all(self, sig: int | None = None) -> None:
        with self._lock:
            if sig is not None and self._cancel_signal is None:
                self._cancel_signal = sig
            self._cancel_event.set()
            hooks = list(self._cancel_hooks)
            effective_sig = self._cancel_signal or signal.SIGTERM
        for hook in hooks:
            try:
                hook(effective_sig)
            except BaseException:
                pass

    @staticmethod
    def _cleanup_group_unreaped(
        process,
        selector: selectors.BaseSelector,
        buffers: dict[int, bytearray],
        read_errors: list[str],
        out_fd: int,
        err_fd: int,
        watcher: _LeaderWatcher,
        *,
        cancel_signal: int = signal.SIGTERM,
        grace: float = 0.5,
        drain_timeout: float = 1.0,
        check_cancel=None,
        cancel_grace: float = 0.05,
    ):
        """Clean up an owned process group while its leader PID stays reserved until after SIGKILL."""
        _signal_pgid(process.pid, cancel_signal)
        _signal_pgid(process.pid, signal.SIGCONT)
        grace_deadline = time.monotonic() + grace
        cancel_shortened = False
        while not watcher.poll():
            if check_cancel is not None and not cancel_shortened:
                c_sig, c_ev = check_cancel()
                if c_sig is not None or c_ev:
                    cancel_shortened = True
                    grace_deadline = min(grace_deadline, time.monotonic() + cancel_grace)
            remaining = grace_deadline - time.monotonic()
            if remaining <= 0:
                break
            _drain_pipes_step(selector, buffers, read_errors, min(0.01, remaining))
        # Always escalate to SIGKILL while the leader is still un-reaped so its
        # PGID cannot be recycled before signal delivery.
        _signal_pgid(process.pid, signal.SIGKILL)
        drain_deadline = time.monotonic() + drain_timeout
        while selector.get_map():
            remaining = drain_deadline - time.monotonic()
            if remaining <= 0:
                break
            _drain_pipes_step(selector, buffers, read_errors, min(0.02, remaining))
        cleanup = {'scope': 'original-process-group', 'capture_drained': True, 'leader_reaped': True}
        if selector.get_map():
            # An escaped descendant in another session can retain these pipes.
            # Close our read ends rather than hanging or signaling an unrelated PGID.
            cleanup['capture_drained'] = False
            for key in list(selector.get_map().values()):
                selector.unregister(key.fileobj)
        for stream in (process.stdout, process.stderr):
            if stream is not None:
                try:
                    stream.close()
                except OSError:
                    pass
        try:
            process.wait(timeout=2)
        except subprocess.TimeoutExpired:
            cleanup['leader_reaped'] = False
        cleanup['complete'] = cleanup['capture_drained'] and cleanup['leader_reaped']
        if not cleanup['complete']:
            cleanup['error'] = 'original process-group cleanup could not drain captures or reap the leader within its bounds'
        return bytes(buffers.get(out_fd, b'')), bytes(buffers.get(err_fd, b'')), cleanup

    def run(self, name, command, *, overrides=None, status=0, expected=None, timeout=180, stdin=None,
            expected_stderr=b'', cleanup_on_exit=True):
        sig = self.poll_pending_signal()
        if sig is not None:
            raise KeyboardInterrupt(f'{name} cancelled by signal {sig}')
        if self._cancel_event.is_set():
            raise _SuiteCancelled(name)
        command = list(map(str, command))
        overrides = overrides or {}
        entry = {'name': name, 'argv': command, 'cwd': str(self.root), 'started': time.time(),
                 'timeout_seconds': timeout, 'environment_overrides': overrides, 'state': 'running'}
        input_path = None
        if stdin is not None:
            input_path = self.output / (name + '.stdin')
            input_path.write_bytes(stdin)
            entry['stdin_sha256'] = sha(input_path)
        self.record_command(entry)
        stdout, stderr = b'', b''
        started = time.monotonic()
        cpu_before = child_cpu_sample()
        state_out: dict = {}

        def _check_cancel():
            outer_sig = self.poll_pending_signal()
            if outer_sig is not None:
                return outer_sig, False
            if self._cancel_event.is_set():
                return self._cancel_signal, True
            return None, False

        try:
            # Outer coordinator gives nested sub-suites 0.20s to reap inner tools
            # and unlock flock; nested sub-suites use 0.05s so they finish well
            # inside both the outer 0.20s window and tools/testing/run.py's 0.50s window.
            cancel_grace = 0.20 if self._signal_scope_active else 0.05
            outcome = run_owned_process(
                command,
                cwd=self.root,
                env={**os.environ, **overrides},
                stdin_path=input_path,
                timeout=timeout,
                expected_status=status,
                cleanup_on_exit=cleanup_on_exit,
                cancel_grace=cancel_grace,
                install_local_signals=not self._signal_scope_active,
                check_cancel=_check_cancel,
                state_out=state_out,
            )
            stdout = outcome['stdout']
            stderr = outcome['stderr']
            if outcome['cleanup'] is not None:
                self.update_entry(entry, cleanup=outcome['cleanup'])
            if outcome['read_errors']:
                self.update_entry(entry, read_errors=outcome['read_errors'])
            if outcome['timed_out']:
                self.update_entry(entry, timed_out=True)
            self.update_entry(entry, exit_code=outcome['returncode'])

            if outcome['timed_out']:
                raise RuntimeError(name + ' exceeded ' + str(timeout) + ' seconds')
            if outcome['cancelled_signal'] is not None and not outcome['cancelled_by_event']:
                raise KeyboardInterrupt(f"{name} cancelled by signal {outcome['cancelled_signal']}")
            if outcome['cancelled_by_event']:
                raise _SuiteCancelled(name)
            if outcome['read_errors']:
                raise RuntimeError(name + ' failed: pipe read error: ' + '; '.join(outcome['read_errors']))
            if not outcome['eof_complete'] or (outcome['cleanup'] is not None and not outcome['cleanup'].get('complete')):
                raise RuntimeError(name + ' failed: did not complete natural stdio EOF before cleanup')

            modes, diagnostics = command_diagnostics(command, stderr)
            if Path(command[0]).name in ('mlfpkg', 'mlfpkg.exe') and '--manifest' in command:
                modes, diagnostics = dependency_diagnostics(stderr)
                diagnostics = b''.join(line for line in diagnostics.splitlines(keepends=True)
                                       if not re.fullmatch(rb'Building [^\r\n]+\n', line))
            if modes:
                self.update_entry(entry, dependency_modes=modes)
            if outcome['returncode'] != status or (expected is not None and stdout != expected) or (status == 0 and diagnostics != expected_stderr):
                raise RuntimeError(name + ' failed; see ' + str(self.output / (name + '.stderr')))
            self.update_entry(entry, state='passed')
            return subprocess.CompletedProcess(command, outcome['returncode'], stdout, diagnostics)
        except BaseException as error:
            # Process is already reaped inside run_owned_process(); never signal or overwrite captures here.
            if 'stdout' in state_out:
                stdout = state_out['stdout']
            if 'stderr' in state_out:
                stderr = state_out['stderr']
            extra = {'state': 'failed', 'error': str(error)}
            if 'cleanup' in state_out and state_out['cleanup'] is not None:
                extra['cleanup'] = state_out['cleanup']
            if 'returncode' in state_out:
                extra['exit_code'] = state_out['returncode']
            self.update_entry(entry, **extra)
            raise
        finally:
            digests = {}
            for suffix, data in [('stdout', stdout), ('stderr', stderr)]:
                path = self.output / (name + '.' + suffix)
                path.write_bytes(data)
                digests[suffix + '_sha256'] = sha(path)
            with self._lock:
                entry.update(digests, seconds=time.monotonic() - started,
                             child_cpu=child_cpu_interval(cpu_before, child_cpu_sample()))
                self.save()


def run_slot_pool(tasks: list[dict], jobs: int, runner: CommandRunner) -> None:
    """Run independent direct tasks with LPT slot accounting and lock-free signal reaping."""
    jobs = resolve_jobs(jobs)
    for task in tasks:
        slots = task.get('slots', 1)
        if type(slots) is not int or slots < 1:
            raise ValueError(f"task {task['name']} slots must be a positive integer, got {slots!r}")

    scope = runner.signal_scope() if hasattr(runner, 'signal_scope') else nullcontext()
    poll_sig = runner.poll_pending_signal if hasattr(runner, 'poll_pending_signal') else (lambda: None)
    cancel_event = getattr(runner, 'cancel_event', None)
    cancel_all = runner.cancel_all if hasattr(runner, 'cancel_all') else (lambda _sig=None: None)

    with scope:
        if jobs == 1:
            for task in tasks:
                sig = poll_sig()
                if sig is not None:
                    raise KeyboardInterrupt(f'direct campaign cancelled by signal {sig}')
                if cancel_event is not None and cancel_event.is_set():
                    raise _SuiteCancelled(task['name'])
                task['fn']()
            sig = poll_sig()
            if sig is not None:
                raise KeyboardInterrupt(f'direct campaign cancelled by signal {sig}')
            return

        pending = sorted(tasks, key=lambda t: (-t['weight'], t['order']))
        running: dict[object, tuple[str, int]] = {}
        used_slots = 0
        first_error: BaseException | None = None

        with ThreadPoolExecutor(max_workers=jobs) as pool:
            try:
                while pending or running:
                    sig = poll_sig()
                    if sig is not None:
                        pending.clear()
                    if first_error is None and not (cancel_event is not None and cancel_event.is_set()):
                        remaining = []
                        for task in pending:
                            need = min(task.get('slots', 1), jobs)
                            if (used_slots + need <= jobs
                                    and not (cancel_event is not None and cancel_event.is_set())
                                    and poll_sig() is None):
                                used_slots += need
                                fut = pool.submit(task['fn'])
                                running[fut] = (task['name'], need)
                            else:
                                remaining.append(task)
                        pending = remaining
                    if not running:
                        break
                    done, _ = wait(list(running.keys()), timeout=0.02, return_when=FIRST_COMPLETED)
                    if poll_sig() is not None:
                        pending.clear()
                    for fut in done:
                        _name, need = running.pop(fut)
                        used_slots -= need
                        try:
                            fut.result()
                        except _SuiteCancelled:
                            pass
                        except BaseException as exc:
                            if first_error is None:
                                first_error = exc
                            pending.clear()
                            cancel_all()
                    if cancel_event is not None and cancel_event.is_set():
                        pending.clear()
            except BaseException:
                pending.clear()
                cancel_all()
                raise
            finally:
                if running:
                    cancel_all(poll_sig())
                    for fut in list(running.keys()):
                        try:
                            fut.result()
                        except BaseException:
                            pass

        sig = poll_sig()
        if sig is not None:
            raise KeyboardInterrupt(f'direct campaign cancelled by signal {sig}')
        if first_error is not None:
            raise first_error


def main(*, runner_factory=CommandRunner, frontend_groups=None, runtime_service=False, jobs=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--bin-dir', type=Path, required=True)
    parser.add_argument('--build-receipt', type=Path)
    parser.add_argument('--output', type=Path, required=True)
    parser.add_argument('--cc', default=os.environ.get('CC', 'cc'))
    parser.add_argument('--clang', default=os.environ.get('CLANG', 'clang'),
                        help='Clang for generated native ordered-map controls')
    parser.add_argument('--frontend-timeout', type=int,
                        help='bounded frontend override: O0 1..3600, O2 1..1800; defaults come from authenticated optimization')
    parser.add_argument('--jobs', type=int, default=None,
                        help=f'concurrent worker slots for independent suites (1-{MAX_ALLOWED_JOBS}; default: 1 unless caller supplies jobs)')
    args = parser.parse_args()
    if args.frontend_timeout is not None and not 1 <= args.frontend_timeout <= 3600:
        parser.error('frontend timeout must be between 1 and 3600 seconds')
    explicit_jobs = args.jobs is not None or jobs is not None
    effective_jobs = resolve_jobs(args.jobs if args.jobs is not None else (1 if jobs is None else jobs))
    use_frontend_groups = (
        frontend_groups is not None
        and (not explicit_jobs or effective_jobs >= len(FRONTEND_PARTS))
    )
    binaries, output = args.bin_dir.resolve(), args.output.resolve()
    output.mkdir(parents=True, exist_ok=False)
    receipt = {'format': 1, 'complete': False, 'source_mode': 'authenticated direct committed shared source',
               'commands': []}
    save_lock = threading.RLock()

    def save():
        with save_lock:
            temporary = output / 'receipt.json.new'
            try:
                temporary.write_text(json.dumps(receipt, indent=2) + '\n')
                temporary.replace(output / 'receipt.json')
            except BaseException:
                temporary.unlink(missing_ok=True)
                raise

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
        if hasattr(runner, '_lock'):
            runner._lock = save_lock
        scope = runner.signal_scope() if hasattr(runner, 'signal_scope') else None
        if scope is not None:
            scope.__enter__()
        try:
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
            run_code = getattr(getattr(runner, 'run', None), '__code__', None)
            panic_kwargs = ({'cleanup_on_exit': False}
                            if run_code is not None and 'cleanup_on_exit' in run_code.co_varnames
                            else {})
            result = runner.run('async-process-panic', [binaries / 'async-process-panic'], status=1, expected=b'',
                                overrides={'MLF_ASYNC_FIXTURE': str(process_helper), 'MLF_ASYNC_WORK': str(work)},
                                **panic_kwargs)
            if b'async-scope-panic' not in result.stderr:
                raise RuntimeError('panic failed for unrelated reason')
            runner.run('panic-child-reaped', [process_helper, 'assert-gone', work / 'panic.pid'])

            if runtime_service and sys.platform == 'linux':
                (output / 'runtime-objects').mkdir()
                os.environ[RUNTIME_SESSION] = str(output)
                save()
                if effective_jobs > 1:
                    # Pre-warm the shared -O2 runtime object cache ONCE before
                    # launching concurrent sub-suites so all parallel workers hit
                    # warm cache with zero concurrent clang writers in the pool.
                    prewarm_clang = shutil.which(args.clang)
                    prewarm_tool = binaries / 'compiler-tests'
                    if prewarm_clang and prewarm_tool.is_file():
                        prewarm_dir = output / '.runtime-prewarm'
                        prewarm_dir.mkdir()
                        prewarm_receipt = {'commands': []}
                        prewarm_runner = CommandRunner(ROOT, prewarm_dir, prewarm_receipt, lambda: None, lock=save_lock)
                        if isinstance(runner, CommandRunner):
                            prewarm_runner._pending_signals = runner._pending_signals
                            prewarm_runner._cancel_event = runner._cancel_event
                            prewarm_runner._signal_scope_active = runner._signal_scope_active
                        prewarm_argv = [
                            str(Path(prewarm_clang).resolve()), '-O2', '-std=c11',
                            '-I' + str(ROOT / 'runtime'), '-c', str(ROOT / 'runtime/mlf_runtime.c'),
                            '-o', str(prewarm_dir / 'runtime.o'),
                        ]
                        compile_runtime(prewarm_runner, build_receipt, 'prewarm-direct-runtime',
                                        prewarm_argv, timeout=180)
            else:
                save()

            # Build the remaining independent suites in canonical receipt order,
            # charging len(FRONTEND_PARTS) slots when shared-frontend-frontend fans
            # out internally so 4-core runners overlap the 4th core without oversubscribing.
            parallel_tasks: list[dict] = []
            canonical_names: list[str] = []

            def add_task(name: str, weight: int, fn, *, slots: int = 1) -> None:
                order = len(canonical_names)
                canonical_names.append(name)
                parallel_tasks.append({'name': name, 'order': order, 'weight': weight, 'slots': slots, 'fn': fn})

            for name, option, expected in FRONTEND_CASES:
                cmd_name = 'shared-frontend-' + name
                if name == 'frontend' and producer['optimization'] == '2' and use_frontend_groups:
                    add_task(
                        cmd_name, 410,
                        lambda b=budgets[name]: frontend_groups(runner, binaries / 'shared-frontend', b),
                        slots=len(FRONTEND_PARTS),
                    )
                else:
                    add_task(
                        cmd_name, 410 if name == 'frontend' else 4,
                        lambda cn=cmd_name, opt=option, exp=expected, b=budgets[name]: runner.run(
                            cn, [binaries / 'shared-frontend', opt], expected=exp, timeout=b),
                    )

            query_json_cmd = [sys.executable, '-B', ROOT / 'tools/shared/test_query_json.py',
                              '--build-receipt', build_receipt, '--clang', args.clang,
                              '--output', output / 'query-json']
            if explicit_jobs:
                # Cap internal GHC --make concurrency to match query-json's 1-slot budget.
                query_json_cmd += ['--ghc-jobs', '1']

            suite_specs = [
                ('ordered-map', 22, [sys.executable, '-B', ROOT / 'tools/shared/test_ordered_map.py',
                                     '--build-receipt', build_receipt, '--clang', args.clang,
                                     '--output', output / 'ordered-map'], 600),
                ('bulk-crc', 13, [sys.executable, '-B', ROOT / 'tools/shared/test_crc32.py',
                                  '--build-receipt', build_receipt, '--clang', args.clang,
                                  '--output', output / 'bulk-crc'], 600),
                ('query-json', 45, query_json_cmd, 1200),
                ('byte-array-copy', 9, [sys.executable, '-B', ROOT / 'tools/shared/test_byte_array_copy.py',
                                        '--build-receipt', build_receipt, '--output', output / 'byte-array-copy'], 300),
                ('utf8-length', 18, [sys.executable, '-B', ROOT / 'tools/shared/test_utf8_length.py',
                                     '--build-receipt', build_receipt, '--clang', args.clang,
                                     '--output', output / 'utf8-length'], 600),
                ('byte-array-equal', 17, [sys.executable, '-B', ROOT / 'tools/shared/test_byte_array_equal.py',
                                          '--build-receipt', build_receipt, '--clang', args.clang,
                                          '--output', output / 'byte-array-equal'], 600),
                ('parser-satisfy', 6, [sys.executable, '-B', ROOT / 'tools/shared/test_parser_satisfy.py',
                                       '--build-receipt', build_receipt, '--output', output / 'parser-satisfy'], 300),
                ('candidate-selection', 22, [sys.executable, '-B', ROOT / 'tools/shared/test_candidate_selection.py',
                                             '--build-receipt', build_receipt, '--clang', args.clang,
                                             '--output', output / 'candidate-selection'], 600),
                ('metadata-receipt', 6, [sys.executable, '-B', ROOT / 'tools/shared/test_metadata_receipt.py',
                                         '--build-receipt', build_receipt, '--output', output / 'metadata-receipt'], 300),
            ]
            for sname, weight, cmd, timeout in suite_specs:
                add_task(sname, weight, lambda n=sname, c=cmd, t=timeout: runner.run(n, c, timeout=t))

            if hasattr(runner, 'set_canonical_order'):
                runner.set_canonical_order(canonical_names)
            run_slot_pool(parallel_tasks, effective_jobs, runner)
            receipt['complete'] = True
        finally:
            if scope is not None:
                scope.__exit__(None, None, None)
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
