#!/usr/bin/env python3
"""Transfer the native driver cache entries identified by one preparation run."""
import argparse
import errno
import hashlib
import importlib.util
import json
import os
from pathlib import Path
import platform
import re
import shutil
import subprocess
import sys
import tempfile
import tomllib


DEFAULT_BACKEND = 'llvm'
BACKENDS = ('llvm', 'mlf-ncg')
TOOLCHAIN_VERSION = (Path(__file__).resolve().parents[2] / 'VERSION').read_text(encoding='utf-8').strip()
FIXED_LLVM_DRIVER_OVERRIDES = {f'mlf-backend-drivers/{TOOLCHAIN_VERSION}/target-llvm': 'llvm'}
FORMAT = 'mlf-test-driver-cache-v1'
KEY_FORMAT = 'mlf-test-driver-cache-key-v3'
OUTPUTS = {'llvm': 'program.ll', 'object': 'program.o', 'linked': 'program',
           'runtime': 'object.o', 'trace': 'object.o'}
TOOLSET_BINARIES = ('emlf', 'mlfpkg', 'compiler-tests')
NATIVE_ENV_VARS = ('CPATH', 'C_INCLUDE_PATH', 'LIBRARY_PATH',
                   'MACOSX_DEPLOYMENT_TARGET', 'SDKROOT')
NATIVE_LIBRARIES = ('libgmp.a', 'libgmp.so', 'libm.a', 'libm.so', 'libdl.a')
DRIVER_SCRIPT_FILES = (
    'tools/release/native-environment.sh',
    'tools/testing/driver_cache.py',
    '.github/actions/prepare-backend-drivers/action.yml',
)


def require(ok, message):
    if not ok:
        raise ValueError(message)


def _load_audit():
    path = Path(__file__).resolve().parents[1] / 'shared/arm64_audit.py'
    spec = importlib.util.spec_from_file_location('mlf_driver_cache_arm64_audit', path)
    require(spec is not None and spec.loader is not None, f'cannot load target audit helper: {path}')
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


AUDIT = _load_audit()


def actual_target_from_object_target(object_target):
    require(isinstance(object_target, dict) and object_target,
            'missing native-crate-target in mlf-ncg driver build')
    triple = object_target.get('target_triple')
    require(isinstance(triple, str) and triple,
            'missing target_triple in native-crate-target')
    actual = AUDIT.parse_triple(triple)
    require(actual is not None and actual in AUDIT.OBJECT_FORMATS,
            f'unsupported target_triple in native-crate-target: {triple}')
    return actual


def normalize_backend(value):
    if value is None or value == '':
        return DEFAULT_BACKEND
    require(isinstance(value, str) and value in BACKENDS, f'unsupported backend: {value}')
    return value


def env_backend(env=None):
    source = os.environ if env is None else env
    first = source.get('MLF_CI_BACKEND')
    second = source.get('MLF_BACKEND')
    if first and second:
        require(normalize_backend(first) == normalize_backend(second),
                f'conflicting MLF_CI_BACKEND ({first}) and MLF_BACKEND ({second})')
    return normalize_backend(first if first else second)


def resolve_driver_target(target=None, env=None):
    normalized = normalize_target(target)
    if normalized is not None:
        return normalized
    source = os.environ if env is None else env
    os_label = source.get('RUNNER_OS') or platform.system()
    arch_label = source.get('RUNNER_ARCH') or platform.machine()
    require(re.fullmatch('[A-Za-z0-9._-]+', os_label) and re.fullmatch('[A-Za-z0-9._-]+', arch_label),
            'invalid runner platform label')
    return default_mlf_ncg_target(os_label, arch_label)


def normalize_target(value):
    if value is None or value == '':
        return None
    require(isinstance(value, str) and re.fullmatch('[A-Za-z0-9._-]+', value), f'invalid target: {value}')
    return value.lower()


def default_mlf_ncg_target(os_label, arch_label):
    require(isinstance(os_label, str) and os_label and isinstance(arch_label, str) and arch_label,
            'missing platform label for default mlf-ncg target')
    targets = {
        ('linux', 'arm64'): 'linux-arm64',
        ('linux', 'aarch64'): 'linux-arm64',
        ('macos', 'arm64'): 'darwin-arm64',
        ('macos', 'aarch64'): 'darwin-arm64',
        ('darwin', 'arm64'): 'darwin-arm64',
        ('darwin', 'aarch64'): 'darwin-arm64',
        ('linux', 'x64'): 'linux-x86_64',
        ('linux', 'x86_64'): 'linux-x86_64',
        ('windows', 'x64'): 'windows-x86_64',
        ('windows', 'amd64'): 'windows-x86_64',
        ('windows', 'x86_64'): 'windows-x86_64',
    }
    return targets.get((os_label.lower(), arch_label.lower()),
                       f'{os_label.lower()}-{arch_label.lower()}')


def validate_codegen(codegen, *, expected_target=None):
    require(isinstance(codegen, dict), 'missing or invalid codegen metadata')
    require(codegen.get('backend') == 'mlf-ncg', 'invalid codegen backend')
    for field in ('codegen_id', 'target', 'cpu', 'layout'):
        value = codegen.get(field)
        require(isinstance(value, str) and value and re.fullmatch('[A-Za-z0-9._-]+', value),
                f'invalid codegen {field}')
    if expected_target is not None:
        normalized = normalize_target(expected_target)
        require(codegen['target'] == normalized,
                f'codegen target mismatch: expected {normalized}, got {codegen["target"]}')
    return codegen


def digest(value):
    require(isinstance(value, str) and re.fullmatch('[0-9a-f]{64}', value), 'invalid SHA-256')
    return value


def canonical(path):
    path = Path(path).absolute()
    try:
        resolved = path.resolve()
    except RuntimeError as exc:
        raise ValueError(f'symlink loop: {path}') from exc
    require(resolved == path, f'noncanonical or symlinked path: {path}')
    return path


def regular(path):
    path = canonical(path)
    require(path.is_file(), f'missing regular file: {path}')
    return path


def read(path, expected_hash=None):
    raw = regular(path).read_bytes()
    if expected_hash is not None:
        require(hashlib.sha256(raw).hexdigest() == digest(expected_hash), f'JSON digest mismatch: {path}')
    value = json.loads(raw)
    require(isinstance(value, dict), f'expected JSON object: {path}')
    return value


def sha(path):
    with regular(path).open('rb') as f:
        return hashlib.file_digest(f, 'sha256').hexdigest()


def resolved_regular(path):
    try:
        resolved = Path(path).resolve(strict=True)
    except (OSError, RuntimeError) as exc:
        raise ValueError(f'missing or unreadable file: {path}') from exc
    require(resolved.is_file(), f'expected regular file: {resolved}')
    return resolved


def tool_identity(command, path_env=None):
    actual = shutil.which(str(command), path=path_env)
    require(actual, f'missing required driver tool: {command}')
    resolved = resolved_regular(actual)
    return {'path': str(resolved), 'sha256': sha(resolved)}


def repo_file(root, path):
    checked = regular(path)
    require(checked.is_relative_to(root), f'driver input escapes repository root: {path}')
    return checked.relative_to(root).as_posix(), sha(checked)


def driver_source_files(root):
    """Collect the transitive MLF package, C runtime, trace, and script inputs for backend drivers."""
    root = canonical(root)
    files = {}
    visited = set()

    def walk_manifest(manifest_path):
        checked = regular(manifest_path)
        require(checked.is_relative_to(root), f'manifest escapes repository root: {manifest_path}')
        if checked in visited:
            return
        visited.add(checked)
        rel, h = repo_file(root, checked)
        files[rel] = h
        data = tomllib.loads(checked.read_text(encoding='utf-8'))
        pkg_dir = checked.parent
        library = data.get('library')
        if isinstance(library, dict):
            modules = library.get('modules', {})
            require(isinstance(modules, dict), f'invalid library modules in {rel}')
            for mod_path in modules.values():
                require(isinstance(mod_path, str) and mod_path, f'invalid module path in {rel}')
                mrel, mh = repo_file(root, Path(os.path.normpath(pkg_dir / mod_path)))
                files[mrel] = mh
        executables = data.get('executables')
        if isinstance(executables, dict):
            for exe in executables.values():
                require(isinstance(exe, dict) and isinstance(exe.get('main'), str) and exe['main'],
                        f'invalid executable entry in {rel}')
                mrel, mh = repo_file(root, Path(os.path.normpath(pkg_dir / exe['main'])))
                files[mrel] = mh
                modules = exe.get('modules', {})
                require(isinstance(modules, dict), f'invalid executable modules in {rel}')
                for mod_path in modules.values():
                    require(isinstance(mod_path, str) and mod_path, f'invalid executable module path in {rel}')
                    erel, eh = repo_file(root, Path(os.path.normpath(pkg_dir / mod_path)))
                    files[erel] = eh
        deps = data.get('dependencies', {})
        require(isinstance(deps, dict), f'invalid dependencies in {rel}')
        for dep in deps.values():
            if isinstance(dep, dict) and 'path' in dep:
                require(isinstance(dep['path'], str) and dep['path'], f'invalid dependency path in {rel}')
                walk_manifest(Path(os.path.normpath(pkg_dir / dep['path'] / 'mlf.toml')))

    walk_manifest(root / 'bootstrap/mlf.toml')
    for fixed in ('runtime/mlf_runtime.c', 'tests/native/native_trace.c', *DRIVER_SCRIPT_FILES):
        rel, h = repo_file(root, root / fixed)
        files[rel] = h
    runtime_dir = canonical(root / 'runtime')
    runtime_sources = sorted(runtime_dir.glob('*.c'))
    for source in runtime_sources:
        rel, h = repo_file(root, source)
        files[rel] = h
    headers = sorted(runtime_dir.glob('*.h'))
    require(headers, 'missing runtime C headers')
    for header in headers:
        rel, h = repo_file(root, header)
        files[rel] = h
    return files


def probe_native_libraries(clang_path, env):
    found = {}
    for name in NATIVE_LIBRARIES:
        result = subprocess.run([clang_path, f'-print-file-name={name}'], text=True,
                                capture_output=True, timeout=15, env=env)
        if result.returncode != 0:
            continue
        candidate = result.stdout.strip()
        if not candidate or candidate == name:
            continue
        try:
            resolved = resolved_regular(candidate)
        except ValueError:
            continue
        found[name] = {'path': str(resolved), 'sha256': sha(resolved)}
    return found


def compute_key(root, toolset, *, clang='clang', pkg_config='pkg-config', env=None,
                backend=None, target=None, codegen_id=None):
    """Compute a strict content-addressed Actions cache key for backend drivers."""
    env = os.environ if env is None else env
    backend = env_backend(env) if backend is None else normalize_backend(backend)
    target = normalize_target(target)
    if backend == DEFAULT_BACKEND:
        require(target is None and codegen_id is None,
                'llvm driver cache key does not accept target or codegen_id')
    root = canonical(root)
    toolset = canonical(toolset)
    path_env = env.get('PATH')

    tools = {}
    for name in TOOLSET_BINARIES:
        binary = regular(toolset / name)
        tools[name] = {'path': str(binary), 'sha256': sha(binary)}
    runner_path = env.get('MLF_BUILD_RUNNER') or str(toolset / 'mlf-build-runner')
    runner_bin = regular(runner_path)
    tools['mlf-build-runner'] = {'path': str(runner_bin), 'sha256': sha(runner_bin)}
    tools['clang'] = tool_identity(clang, path_env)
    tools['pkg-config'] = tool_identity(pkg_config, path_env)

    native_env = {name: env.get(name, '') for name in NATIVE_ENV_VARS}
    native_libs = probe_native_libraries(tools['clang']['path'], env)
    sources = driver_source_files(root)

    os_label = env.get('RUNNER_OS') or platform.system()
    arch_label = env.get('RUNNER_ARCH') or platform.machine()
    require(re.fullmatch('[A-Za-z0-9._-]+', os_label) and re.fullmatch('[A-Za-z0-9._-]+', arch_label),
            'invalid runner platform label')

    payload = {
        'format': KEY_FORMAT,
        'artifact_format': FORMAT,
        'os': os_label,
        'arch': arch_label,
        'system': platform.system(),
        'machine': platform.machine(),
        'workspace': str(root),
        'native_environment': native_env,
        'native_libraries': native_libs,
        'tools': tools,
        'sources': sources,
    }
    if backend == 'mlf-ncg':
        resolved_target = target or default_mlf_ncg_target(os_label, arch_label)
        payload['backend'] = 'mlf-ncg'
        payload['target'] = resolved_target
        if codegen_id is not None:
            require(isinstance(codegen_id, str) and codegen_id and re.fullmatch('[A-Za-z0-9._-]+', codegen_id),
                    'invalid codegen_id')
            payload['codegen_id'] = codegen_id
        key_digest = hashlib.sha256(json.dumps(payload, sort_keys=True).encode()).hexdigest()
        key = f'backend-drivers-v2-mlf-ncg-{resolved_target}-{os_label}-{arch_label}-{key_digest}'
        return {
            'key': key,
            'digest': key_digest,
            'source_files': len(sources),
            'native_libraries': len(native_libs),
            'backend': 'mlf-ncg',
            'target': resolved_target,
        }
    key_digest = hashlib.sha256(json.dumps(payload, sort_keys=True).encode()).hexdigest()
    key = f'backend-drivers-v2-{os_label}-{arch_label}-{key_digest}'
    return {
        'key': key,
        'digest': key_digest,
        'source_files': len(sources),
        'native_libraries': len(native_libs),
    }


def copy_entry(source, target, key, stamp_hash, receipt_files=None, *,
               backend=DEFAULT_BACKEND, is_direct=False, expected_object_target=None,
               expected_target=None):
    """Validate the bytes at their destination before publishing the directory."""
    backend = normalize_backend(backend)
    require(source.name == digest(key), 'artifact directory does not match key')
    target.mkdir()
    stamp = target / 'artifact.json'
    shutil.copyfile(regular(source / stamp.name), stamp)
    require(sha(stamp) == digest(stamp_hash), f'artifact stamp digest mismatch: {key}')
    metadata = read(stamp)
    files = metadata['files']
    inputs = metadata['inputs']
    require(metadata['key'] == key and isinstance(inputs, dict), 'invalid artifact identity')
    if backend == 'mlf-ncg' and is_direct:
        require(isinstance(files, dict) and set(files) == {'program.o'},
                'expected direct RuntimeDriver program.o artifact')
        require(inputs.get('backend') == 'mlf-ncg',
                'direct RuntimeDriver object missing mlf-ncg backend input')
        require(isinstance(expected_object_target, dict) and expected_object_target
                and inputs.get('object-target') == expected_object_target,
                'direct RuntimeDriver object target mismatch')
        require(expected_target in AUDIT.OBJECT_FORMATS,
                'missing expected direct RuntimeDriver target')
    else:
        require(inputs.get('backend') != 'mlf-ncg',
                'mlf-ncg driver artifact rejected for non-direct entry')
        codegen = inputs.get('codegen')
        if isinstance(codegen, dict):
            require(codegen.get('backend') != 'mlf-ncg',
                    'mlf-ncg driver artifact rejected for non-direct entry')
        require(isinstance(files, dict) and len(files) == 1 and set(files) <= set(OUTPUTS.values()),
                'unexpected driver artifact filename')
    require(receipt_files is None or files == receipt_files, 'driver receipt differs from stamp')
    for name, expected in files.items():
        dest = target / name
        shutil.copyfile(regular(source / name), dest)
        require(sha(dest) == digest(expected), f'artifact file digest mismatch: {key}/{name}')
        if backend == 'mlf-ncg' and is_direct and name == 'program.o':
            AUDIT.object_file(dest, target=expected_target)
        # Workflow artifact transport flattens executable permissions.
        dest.chmod(0o755 if name == 'program' else 0o644)


def export(report_path, output, *, backend=None, target=None):
    backend = env_backend() if backend is None else normalize_backend(backend)
    target = normalize_target(target)
    report = read(report_path)
    require(report.get('complete') is True and report.get('scope') == 'preparation' and
            report.get('group') == 'backend-prepare', 'expected completed backend-prepare preparation')
    build_receipt = report['driver_build']
    build = read(build_receipt['path'], digest(build_receipt['sha256']))
    require(build.get('complete') is True and build.get('implementation') == 'MLF' and
            type(build.get('format')) is int and build['format'] == 1, 'expected completed manager driver build')
    object_target = None
    resolved_target = None
    if backend == DEFAULT_BACKEND:
        require(target is None, 'llvm driver cache export does not accept target')
        require(report.get('backend', DEFAULT_BACKEND) == DEFAULT_BACKEND,
                'report backend mismatch for llvm driver cache')
        if 'toolchain' in build:
            toolchain = build['toolchain']
            require(isinstance(toolchain, dict), 'invalid driver build toolchain metadata')
            require(toolchain.get('backend', DEFAULT_BACKEND) == DEFAULT_BACKEND,
                    'build toolchain backend mismatch for llvm driver cache')
            require('backend-crates' not in toolchain and 'ncg' not in toolchain,
                    'unexpected legacy ncg toolchain fields in driver build')
    else:
        toolchain = build.get('toolchain')
        require(isinstance(toolchain, dict) and toolchain.get('backend') == 'mlf-ncg',
                'expected mlf-ncg driver build toolchain')
        require(toolchain.get('ncg') is None, 'unexpected external ncg in mlf-ncg driver build')
        require(toolchain.get('backend-crates') == FIXED_LLVM_DRIVER_OVERRIDES,
                'expected pinned fixed-LLVM driver override in backend-crates')
        object_target = toolchain.get('native-crate-target')
        actual_target = actual_target_from_object_target(object_target)
        require(report.get('backend') == 'mlf-ncg', 'expected mlf-ncg backend-prepare report')
        resolved_target = resolve_driver_target(target)
        require(resolved_target == actual_target,
                f'driver cache target mismatch: requested {resolved_target}, report built {actual_target}')
    cache = canonical(build['cache_directory'])
    require(set(report['drivers']) == {'RuntimeDriver', 'LLVMDriver'}, 'expected both native drivers')
    entries = {}
    direct_keys = set()
    non_direct_keys = set()
    for name, driver in report['drivers'].items():
        stages = driver['artifacts']
        frontend = driver.get('frontend')
        if backend == DEFAULT_BACKEND:
            require(frontend in ('source', 'crate'), f'incomplete driver stages: {name}')
            require(driver.get('backend', DEFAULT_BACKEND) == DEFAULT_BACKEND,
                    f'driver backend mismatch for llvm cache: {name}')
            expected = set(OUTPUTS) if name == 'RuntimeDriver' else set(OUTPUTS) - {'trace'}
            require(set(stages) == expected, f'incomplete driver stages: {name}')
            for stage, row in stages.items():
                key = digest(row['key'])
                kind = {'llvm': f'{frontend} {name} LLVM', 'object': 'LLVM object',
                        'linked': 'test native link'}.get(stage, 'test driver C object')
                decision = {'key': key, 'kind': kind, 'cached': row['cached']}
                require(row['kind'] == kind and type(row['cached']) is bool and decision in build['builds'],
                        f'missing matching driver build decision: {name}/{stage}')
                files = row['files']
                require(row['directory'] == str(cache / key) and set(files) == {OUTPUTS[stage]},
                        f'driver artifact path or outputs differ: {name}/{stage}')
                if stage in ('linked', 'llvm'):
                    require(files[OUTPUTS[stage]] == driver['sha256' if stage == 'linked' else 'llvm_sha256'],
                            f'driver output digest differs: {name}/{stage}')
                entry = (digest(row['artifact_sha256']), files)
                require(key not in entries or entries[key] == entry, f'conflicting receipts: {key}')
                entries[key] = entry
        elif name == 'RuntimeDriver':
            require(frontend == 'crate', f'expected crate frontend for mlf-ncg driver: {name}')
            require(driver.get('backend') == 'mlf-ncg', f'expected mlf-ncg driver backend: {name}')
            require('llvm' not in stages and 'llvm_sha256' not in driver,
                    f'unexpected llvm stage in mlf-ncg driver: {name}')
            require(set(stages) == {'object', 'linked', 'runtime', 'trace'},
                    f'incomplete driver stages: {name}')
            for stage, row in stages.items():
                key = digest(row['key'])
                kind = {'object': f'{frontend} {name} object',
                        'linked': 'test native link'}.get(stage, 'test driver C object')
                decision = {'key': key, 'kind': kind, 'cached': row['cached']}
                require(row['kind'] == kind and type(row['cached']) is bool and decision in build['builds'],
                        f'missing matching driver build decision: {name}/{stage}')
                files = row['files']
                require(row['directory'] == str(cache / key) and set(files) == {OUTPUTS[stage]},
                        f'driver artifact path or outputs differ: {name}/{stage}')
                if stage == 'linked':
                    require(files['program'] == driver['sha256'],
                            f'driver output digest differs: {name}/{stage}')
                    non_direct_keys.add(key)
                elif stage == 'object':
                    require('object_sha256' in driver and files['program.o'] == driver['object_sha256'],
                            f'driver output digest differs: {name}/{stage}')
                    stamp = read(cache / key / 'artifact.json', digest(row['artifact_sha256']))
                    require(stamp['key'] == key and isinstance(stamp['inputs'], dict),
                            'invalid artifact identity')
                    require(stamp['inputs'].get('backend') == 'mlf-ncg',
                            'direct RuntimeDriver object missing mlf-ncg backend input')
                    require(stamp['inputs'].get('object-target') == object_target,
                            'direct RuntimeDriver object target mismatch')
                    direct_keys.add(key)
                else:
                    non_direct_keys.add(key)
                entry = (digest(row['artifact_sha256']), files)
                require(key not in entries or entries[key] == entry, f'conflicting receipts: {key}')
                entries[key] = entry
        else:
            # Fixed-LLVM IR helper driver under mlf-ncg preparation.
            require(frontend == 'crate', f'expected crate frontend for fixed-LLVM driver: {name}')
            require(driver.get('backend', DEFAULT_BACKEND) == DEFAULT_BACKEND,
                    f'expected llvm backend for fixed-LLVM driver: {name}')
            require(set(stages) == set(OUTPUTS) - {'trace'}, f'incomplete driver stages: {name}')
            for stage, row in stages.items():
                key = digest(row['key'])
                kind = {'llvm': f'{frontend} {name} LLVM', 'object': 'LLVM object',
                        'linked': 'test native link'}.get(stage, 'test driver C object')
                decision = {'key': key, 'kind': kind, 'cached': row['cached']}
                require(row['kind'] == kind and type(row['cached']) is bool and decision in build['builds'],
                        f'missing matching driver build decision: {name}/{stage}')
                files = row['files']
                require(row['directory'] == str(cache / key) and set(files) == {OUTPUTS[stage]},
                        f'driver artifact path or outputs differ: {name}/{stage}')
                if stage in ('linked', 'llvm'):
                    require(files[OUTPUTS[stage]] == driver['sha256' if stage == 'linked' else 'llvm_sha256'],
                            f'driver output digest differs: {name}/{stage}')
                non_direct_keys.add(key)
                entry = (digest(row['artifact_sha256']), files)
                require(key not in entries or entries[key] == entry, f'conflicting receipts: {key}')
                entries[key] = entry

    if backend == 'mlf-ncg':
        require(len(direct_keys) == 1 and direct_keys.isdisjoint(non_direct_keys),
                'expected unique direct RuntimeDriver object key')

    output = canonical(output)
    require(not output.exists(), f'choose a fresh snapshot directory: {output}')
    output.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=output.parent) as tmp:
        staged = Path(tmp) / 'snapshot'
        staged.mkdir()
        for key, (stamp_hash, files) in entries.items():
            copy_entry(cache / key, staged / key, key, stamp_hash, files,
                       backend=backend, is_direct=(key in direct_keys),
                       expected_object_target=object_target,
                       expected_target=resolved_target)
        if backend == DEFAULT_BACKEND:
            manifest = {'format': FORMAT, 'artifacts': {k: h for k, (h, _) in entries.items()}}
        else:
            manifest = {
                'format': FORMAT,
                'backend': 'mlf-ncg',
                'target': resolved_target,
                'codegen': dict(AUDIT.OBJECT_FORMATS[resolved_target]),
                'object_target': object_target,
                'direct_keys': sorted(direct_keys),
                'artifacts': {k: h for k, (h, _) in entries.items()},
            }
        (staged / 'manifest.json').write_text(json.dumps(manifest, sort_keys=True) + '\n')
        staged.rename(output)
    return {'exported': len(entries)}


def restore(snapshot, cache, *, backend=None, target=None):
    backend = env_backend() if backend is None else normalize_backend(backend)
    target = normalize_target(target)
    if backend == DEFAULT_BACKEND:
        require(target is None, 'llvm driver cache restore does not accept target')
    cache = canonical(cache)
    cache.mkdir(parents=True, exist_ok=True)
    result = {'imported': [], 'existing': [], 'misses': []}
    errors = (OSError, ValueError, TypeError, KeyError)
    object_target = None
    resolved_target = None
    direct_key_set = set()
    try:
        snapshot = canonical(snapshot)
        manifest = read(snapshot / 'manifest.json')
        entries = manifest['artifacts']
        require(manifest.get('format') == FORMAT and isinstance(entries, dict) and 0 < len(entries) <= 9,
                'invalid driver cache manifest')
        if backend == DEFAULT_BACKEND:
            require(manifest.get('backend', DEFAULT_BACKEND) == DEFAULT_BACKEND
                    and 'target' not in manifest and 'object_target' not in manifest
                    and 'direct_keys' not in manifest and 'codegen' not in manifest,
                    'invalid llvm driver cache manifest backend metadata')
        else:
            resolved_target = resolve_driver_target(target)
            require(manifest.get('backend') == 'mlf-ncg',
                    'expected mlf-ncg driver cache manifest')
            require(manifest.get('target') == resolved_target,
                    f'driver cache manifest target mismatch: expected {resolved_target}, got {manifest.get("target")}')
            object_target = manifest.get('object_target')
            actual_target = actual_target_from_object_target(object_target)
            require(actual_target == resolved_target,
                    f'driver cache manifest object_target mismatch: expected {resolved_target}, got {actual_target}')
            expected_codegen = dict(AUDIT.OBJECT_FORMATS[actual_target])
            validate_codegen(manifest.get('codegen'), expected_target=actual_target)
            require(manifest.get('codegen') == expected_codegen,
                    'driver cache manifest codegen mismatch')
            direct_keys = manifest.get('direct_keys')
            require(isinstance(direct_keys, list) and len(direct_keys) == 1,
                    'expected unique direct_keys in mlf-ncg driver manifest')
            direct_key_set = {digest(k) for k in direct_keys}
            require(direct_key_set <= set(entries),
                    'direct_keys missing from driver cache manifest artifacts')
    except errors as exc:
        result['misses'].append(f'manifest: {exc}')
        return result
    for key, stamp_hash in entries.items():
        try:
            digest(key)
            digest(stamp_hash)
            destination = cache / key
            if os.path.lexists(destination):
                result['existing'].append(key)
                continue
            with tempfile.TemporaryDirectory(dir=cache) as tmp:
                staged = Path(tmp) / key
                copy_entry(snapshot / key, staged, key, stamp_hash,
                           backend=backend, is_direct=(key in direct_key_set),
                           expected_object_target=object_target,
                           expected_target=resolved_target)
                try:
                    staged.rename(destination)
                except OSError as exc:
                    # Another importer published a complete (nonempty) entry first.
                    if exc.errno not in (errno.EEXIST, errno.ENOTEMPTY):
                        raise
                    result['existing'].append(key)
                else:
                    result['imported'].append(key)
        except errors as exc:
            result['misses'].append(f'{key}: {exc}')
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(dest='operation', required=True)
    save = commands.add_parser('export')
    save.add_argument('--report', type=Path, required=True)
    save.add_argument('--output', type=Path, required=True)
    save.add_argument('--backend', choices=BACKENDS, default=None)
    save.add_argument('--target', default=None)
    load = commands.add_parser('import')
    load.add_argument('--snapshot', type=Path, required=True)
    load.add_argument('--cache', type=Path, required=True)
    load.add_argument('--backend', choices=BACKENDS, default=None)
    load.add_argument('--target', default=None)
    key_cmd = commands.add_parser('key')
    key_cmd.add_argument('--root', type=Path, default=Path.cwd())
    key_cmd.add_argument('--toolset', type=Path, required=True)
    key_cmd.add_argument('--clang', default='clang')
    key_cmd.add_argument('--pkg-config', default='pkg-config')
    key_cmd.add_argument('--backend', choices=BACKENDS, default=None)
    key_cmd.add_argument('--target', default=None)
    key_cmd.add_argument('--codegen-id', default=None)
    key_cmd.add_argument('--github-output', type=Path)
    args = parser.parse_args()
    try:
        if args.operation == 'export':
            result = export(args.report, args.output, backend=args.backend, target=args.target)
        elif args.operation == 'import':
            result = restore(args.snapshot, args.cache, backend=args.backend, target=args.target)
        else:
            result = compute_key(args.root, args.toolset, clang=args.clang, pkg_config=args.pkg_config,
                                 backend=args.backend, target=args.target, codegen_id=args.codegen_id)
            if args.github_output is not None:
                with args.github_output.open('a', encoding='utf-8') as out:
                    out.write(f"key={result['key']}\n")
    except (OSError, ValueError, TypeError, KeyError) as exc:
        sys.exit(str(exc))
    print(json.dumps(result, sort_keys=True))


if __name__ == '__main__':
    main()
