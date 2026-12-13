#!/usr/bin/env python3
"""Transfer the native driver cache entries identified by one preparation run."""
import argparse
import errno
import hashlib
import json
import os
from pathlib import Path
import platform
import re
import shutil
import subprocess
import sys
import tempfile


FORMAT = 'mlf-test-driver-cache-v1'
KEY_FORMAT = 'mlf-test-driver-cache-key-v2'
OUTPUTS = {'llvm': 'program.ll', 'object': 'program.o', 'linked': 'program',
           'runtime': 'object.o', 'trace': 'object.o'}
TOOLSET_BINARIES = ('emlf', 'mlfpkg', 'compiler-tests')
NATIVE_ENV_VARS = ('CPATH', 'C_INCLUDE_PATH', 'LIBRARY_PATH',
                   'MACOSX_DEPLOYMENT_TARGET', 'SDKROOT', 'MLF_GC_PREFIX')
NATIVE_LIBRARIES = ('libgmp.a', 'libgmp.so', 'libm.a', 'libm.so', 'libdl.a')
DRIVER_SCRIPT_FILES = (
    'tools/release/native-environment.sh',
    'tools/testing/driver_cache.py',
    '.github/actions/prepare-backend-drivers/action.yml',
)


def require(ok, message):
    if not ok:
        raise ValueError(message)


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
        data = read(checked)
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
                walk_manifest(Path(os.path.normpath(pkg_dir / dep['path'] / 'mlf-package.json')))

    walk_manifest(root / 'bootstrap/mlf-package.json')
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


def bdw_gc_inputs(prefix):
    require(bool(prefix), 'MLF_GC_PREFIX must be set before computing driver cache key')
    try:
        resolved_prefix = Path(prefix).resolve(strict=True)
    except (OSError, RuntimeError) as exc:
        raise ValueError(f'missing MLF_GC_PREFIX directory: {prefix}') from exc
    require(resolved_prefix.is_dir(), f'MLF_GC_PREFIX is not a directory: {resolved_prefix}')
    include_dir = resolved_prefix / 'include'
    require(include_dir.is_dir(), f'missing bdw-gc include directory: {include_dir}')
    headers = {}
    gc_h = resolved_regular(include_dir / 'gc.h')
    headers['include/gc.h'] = sha(gc_h)
    gc_subdir = include_dir / 'gc'
    require(gc_subdir.is_dir(), f'missing bdw-gc header directory: {gc_subdir}')
    sub_headers = sorted(gc_subdir.rglob('*.h'))
    require(sub_headers, f'missing bdw-gc headers under: {gc_subdir}')
    for header in sub_headers:
        checked = resolved_regular(header)
        headers[header.relative_to(resolved_prefix).as_posix()] = sha(checked)
    lib_gc = resolved_regular(resolved_prefix / 'lib/libgc.a')
    return {'prefix': str(Path(prefix).absolute()), 'headers': headers,
            'libgc': {'path': str(lib_gc), 'sha256': sha(lib_gc)}}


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


def compute_key(root, toolset, *, clang='clang', pkg_config='pkg-config', env=None):
    """Compute a strict content-addressed Actions cache key for backend drivers."""
    env = os.environ if env is None else env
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
    gc = bdw_gc_inputs(native_env['MLF_GC_PREFIX'])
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
        'bdw_gc': gc,
        'native_libraries': native_libs,
        'tools': tools,
        'sources': sources,
    }
    key_digest = hashlib.sha256(json.dumps(payload, sort_keys=True).encode()).hexdigest()
    key = f'backend-drivers-v2-{os_label}-{arch_label}-{key_digest}'
    return {
        'key': key,
        'digest': key_digest,
        'source_files': len(sources),
        'gc_headers': len(gc['headers']) if gc else 0,
        'native_libraries': len(native_libs),
    }


def copy_entry(source, target, key, stamp_hash, receipt_files=None):
    """Validate the bytes at their destination before publishing the directory."""
    require(source.name == digest(key), 'artifact directory does not match key')
    target.mkdir()
    stamp = target / 'artifact.json'
    shutil.copyfile(regular(source / stamp.name), stamp)
    require(sha(stamp) == digest(stamp_hash), f'artifact stamp digest mismatch: {key}')
    metadata = read(stamp)
    files = metadata['files']
    require(metadata['key'] == key and isinstance(metadata['inputs'], dict), 'invalid artifact identity')
    require(isinstance(files, dict) and len(files) == 1 and set(files) <= set(OUTPUTS.values()),
            'unexpected driver artifact filename')
    require(receipt_files is None or files == receipt_files, 'driver receipt differs from stamp')
    for name, expected in files.items():
        dest = target / name
        shutil.copyfile(regular(source / name), dest)
        require(sha(dest) == digest(expected), f'artifact file digest mismatch: {key}/{name}')
        # Workflow artifact transport flattens executable permissions.
        dest.chmod(0o755 if name == 'program' else 0o644)


def export(report_path, output):
    report = read(report_path)
    require(report.get('complete') is True and report.get('scope') == 'preparation' and
            report.get('group') == 'backend-prepare', 'expected completed backend-prepare preparation')
    build_receipt = report['driver_build']
    build = read(build_receipt['path'], digest(build_receipt['sha256']))
    require(build.get('complete') is True and build.get('implementation') == 'MLF' and
            type(build.get('format')) is int and build['format'] == 1, 'expected completed manager driver build')
    cache = canonical(build['cache_directory'])
    require(set(report['drivers']) == {'RuntimeDriver', 'LLVMDriver'}, 'expected both native drivers')
    entries = {}
    for name, driver in report['drivers'].items():
        stages = driver['artifacts']
        expected = set(OUTPUTS) if name == 'RuntimeDriver' else set(OUTPUTS) - {'trace'}
        frontend = driver.get('frontend')
        require(frontend in ('source', 'crate') and set(stages) == expected,
                f'incomplete driver stages: {name}')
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

    output = canonical(output)
    require(not output.exists(), f'choose a fresh snapshot directory: {output}')
    output.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=output.parent) as tmp:
        staged = Path(tmp) / 'snapshot'
        staged.mkdir()
        for key, (stamp_hash, files) in entries.items():
            copy_entry(cache / key, staged / key, key, stamp_hash, files)
        manifest = {'format': FORMAT, 'artifacts': {k: h for k, (h, _) in entries.items()}}
        (staged / 'manifest.json').write_text(json.dumps(manifest, sort_keys=True) + '\n')
        staged.rename(output)
    return {'exported': len(entries)}


def restore(snapshot, cache):
    cache = canonical(cache)
    cache.mkdir(parents=True, exist_ok=True)
    result = {'imported': [], 'existing': [], 'misses': []}
    errors = (OSError, ValueError, TypeError, KeyError)
    try:
        snapshot = canonical(snapshot)
        manifest = read(snapshot / 'manifest.json')
        entries = manifest['artifacts']
        require(manifest.get('format') == FORMAT and isinstance(entries, dict) and 0 < len(entries) <= 9,
                'invalid driver cache manifest')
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
                copy_entry(snapshot / key, staged, key, stamp_hash)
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
    load = commands.add_parser('import')
    load.add_argument('--snapshot', type=Path, required=True)
    load.add_argument('--cache', type=Path, required=True)
    key_cmd = commands.add_parser('key')
    key_cmd.add_argument('--root', type=Path, default=Path.cwd())
    key_cmd.add_argument('--toolset', type=Path, required=True)
    key_cmd.add_argument('--clang', default='clang')
    key_cmd.add_argument('--pkg-config', default='pkg-config')
    key_cmd.add_argument('--github-output', type=Path)
    args = parser.parse_args()
    try:
        if args.operation == 'export':
            result = export(args.report, args.output)
        elif args.operation == 'import':
            result = restore(args.snapshot, args.cache)
        else:
            result = compute_key(args.root, args.toolset, clang=args.clang, pkg_config=args.pkg_config)
            if args.github_output is not None:
                with args.github_output.open('a', encoding='utf-8') as out:
                    out.write(f"key={result['key']}\n")
    except (OSError, ValueError, TypeError, KeyError) as exc:
        sys.exit(str(exc))
    print(json.dumps(result, sort_keys=True))


if __name__ == '__main__':
    main()
