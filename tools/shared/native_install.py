#!/usr/bin/env python3
"""Install authenticated generic native crate providers and their runtime.

No measured user program is an input. The producer imports checked crate data;
native registry bytes are never an input to their own producer.
"""
from __future__ import annotations
import argparse
import hashlib
import importlib.util
import json
import os
from pathlib import Path
import platform
import re
import runpy
import shutil
import subprocess
import time
import tomllib

DATA = 'bootstrap/MLF/PreparedNativeData.hs'
REPLAY_HELPER = 'tools/experimental/prepared-libraries/regenerate.py'
EMPTY_SHA256 = '15c64dcadc612c6e87820c2c53d3c1d436df31b8d3bec585c1b26ec527c06570'

def sha(path):
    return hashlib.sha256(Path(path).read_bytes()).hexdigest()

def read(path):
    return json.loads(Path(path).read_text())

def dump(path, data):
    Path(path).write_text(json.dumps(data, indent=2) + '\n')

def require(ok, message):
    if not ok:
        raise ValueError('native installation: ' + message)

def _load_audit():
    path = Path(__file__).resolve().with_name('arm64_audit.py')
    spec = importlib.util.spec_from_file_location('mlf_shared_arm64_audit', path)
    require(spec is not None and spec.loader is not None, f'cannot load target audit helper: {path}')
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module

AUDIT = _load_audit()
DIRECT = AUDIT.DIRECT
POSIX_DIRECT_TARGETS = ('darwin-arm64', 'linux-arm64', 'linux-x86_64')
OBJECT_FORMATS = {t: AUDIT.OBJECT_FORMATS[t] for t in POSIX_DIRECT_TARGETS}
OBJECT_FORMAT = OBJECT_FORMATS['darwin-arm64']

def direct_target_for_host():
    target = AUDIT.host_target(platform.system(), platform.machine())
    require(target in POSIX_DIRECT_TARGETS, 'mlf-ncg requires Darwin arm64, Linux arm64 or Linux x86_64')
    return target

def direct_target_for_triple(triple):
    target = AUDIT.parse_triple(triple)
    require(target in POSIX_DIRECT_TARGETS, f'mlf-ncg requires Darwin arm64, Linux arm64 or Linux x86_64, requested {triple}')
    return target

def direct_backend(value):
    backend = value.get('backend', 'llvm')
    require(backend in ('llvm', DIRECT), 'unknown backend')
    return backend == DIRECT

def producer_name(request):
    return 'GenerateNativeObject.hs' if direct_backend(request) else 'GenerateNative.hs'

def target_name(value):
    return 'target.txt' if direct_backend(value) else 'target.ll'

def check_object(path, target='darwin-arm64'):
    try:
        AUDIT.object_file(path, target=target)
    except ValueError as exc:
        require(False, str(exc))

def registry(manifest, manifest_path):
    def text(value):
        require(all(ord(c) >= 32 for c in value), 'control character in sealed registry field')
        return json.dumps(value, ensure_ascii=False)
    fields = [('identity', manifest['identity']), ('manifestPath', str(manifest_path)),
              ('manifestSHA', sha(manifest_path)), ('targetTriple', manifest['target_triple']),
              ('dataLayout', manifest['data_layout']), ('primitiveABI', manifest['primitive_abi']),
              ('exportABI', manifest['export_abi'])]
    lines = ['-- mlf:syntax shared-haskell-v1',
        '{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,',
        '             KindSignatures, FlexibleContexts, FlexibleInstances,',
        '             MultiParamTypeClasses, OverloadedStrings #-}',
        'module MLF.PreparedNativeData',
        '  (enabled, identity, manifestPath, manifestSHA, objectPaths,',
        '   targetTriple, dataLayout, primitiveABI, exportABI) where {',
        '  import MLF.Primitive; import Bootstrap.Types;',
        '  enabled :: Bool; enabled = True;']
    for name, value in fields:
        lines += [f'  {name} :: String; {name} = {text(value)};']
    values = ', '.join('(' + text(row['path']) + ', ' + text(row['sha256']) + ')' for row in manifest['objects'])
    lines += ['  objectPaths :: [(String, String)];', '  objectPaths = [' + values + ']', '}']
    return ('\n'.join(lines) + '\n').encode()

def commands(root, job, request, generation, fresh):
    """Exact producer/Clang command contract, recomputed during verification."""
    native = job / 'native'
    work = native / ('fresh' if fresh else 'first')
    prior = {row['label']: row['argv'] for row in generation['commands']}
    result = {}
    for name in ['host', 'supervisor']:
        command = list(prior[name]); command[command.index('-o') + 1] = str(work / (name + '.o'))
        result[name] = command
    command = list(prior['build-generate-prepared-libraries'])
    command = [value.replace(str(root / 'tools/experimental/prepared-libraries/Generate.hs'),
                             str(root / 'tools/experimental/prepared-libraries' / producer_name(request)))
               .replace(str(job / 'build/host.o'), str(work / 'host.o'))
               .replace(str(job / 'build/supervisor.o'), str(work / 'supervisor.o')) for value in command]
    for flag in ['-odir', '-hidir']:
        command[command.index(flag) + 1] = str(work / 'objects')
    command[command.index('-o') + 1] = str(work / 'generate-native')
    # Only the first producer can consult the current Generate.hs module pairs.
    # Both independent rebuilds are still cold, even with valid candidates.
    if fresh or 'native_module_seed' not in generation:
        command.insert(1, '-fforce-recomp')
    result['producer'] = command
    generate = [str(work / 'generate-native'), str(native), str(native / 'metadata.json')]
    if direct_backend(request):
        generate += ['--target', request['target_triple']]
    result['generate'] = generate
    return result

def provider_rows(metadata):
    require(metadata.get('format') == 'MLF-NATIVE-INSTALLATION-1', 'metadata format')
    require(metadata.get('export_abi') == 'mlf-crate-boxed/2', 'metadata ABI')
    require(metadata.get('runtime_abi') == 'mlf_require_runtime_v10_abi', 'runtime ABI')
    direct = direct_backend(metadata)
    if direct:
        require(metadata.get('codegen') in OBJECT_FORMATS.values(), 'wrong native object format')
    field, suffix = ('object', 'o') if direct else ('llvm', 'll')
    rows = metadata.get('providers')
    require(isinstance(rows, list), 'provider inventory')
    owners, identities = [], []
    for index, row in enumerate(rows):
        require(isinstance(row, dict) and set(row) == {'contract', field}, 'provider metadata fields')
        contract = row['contract']
        require(isinstance(contract, dict) and contract.get('format') == 'MLF-NATIVE-CRATE-1'
                and contract.get('export_abi') == metadata['export_abi']
                and contract.get('runtime_abi') == metadata['runtime_abi'], 'provider contract ABI')
        owner, identity = contract.get('crate_id'), contract.get('identity')
        require(isinstance(owner, str) and owner and isinstance(identity, str)
                and re.fullmatch('[0-9a-f]{64}', identity), 'provider identity')
        owners.append(owner); identities.append(identity)
        status = contract.get('status')
        require(status in ('eligible', 'unsupported'), 'provider eligibility')
        if status == 'eligible':
            require(row[field] == f'library-{index}.{suffix}', 'provider output path')
            require(all(isinstance(contract.get(field), list) for field in
                        ('imports', 'exports', 'constructor_tags')), 'provider layout inventory')
        else:
            require(row[field] is None and isinstance(contract.get('reason'), str)
                    and contract['reason'], 'unsupported provider reason')
    require(owners == sorted(set(owners)) and len(set(identities)) == len(identities),
            'duplicate or unordered native providers')
    return rows

def native_commands(native, request, metadata):
    clang = request['clang']['path']
    require(direct_backend(request) == direct_backend(metadata), 'producer backend mismatch')
    result = {'target': [clang, '-S', '-emit-llvm', '-x', 'c', '/dev/null', '-o', str(native / target_name(request))]}
    for index, row in enumerate(provider_rows(metadata)):
        if row.get('llvm') is not None:
            result[f'library-{index}'] = [clang, '-O2', '-Wno-override-module', '-c',
                str(native / row['llvm']), '-o', str(native / f'library-{index}.o')]
    root = native.parent / 'sources'
    result['runtime'] = [clang, '-O2', '-std=c11', '-MD', '-MF', str(native / 'runtime.d'), '-c',
                         str(root / 'runtime/mlf_runtime.c'), *request['runtime_flags'], '-o', str(native / 'runtime.o')]
    return result

def output_names(metadata):
    names = ['metadata.json', 'runtime.o', 'runtime.d', target_name(metadata), 'manifest.json',
             'runtime-contract.json', 'PreparedNativeData.hs']
    for index, row in enumerate(provider_rows(metadata)):
        if row.get('llvm') is not None:
            names += [row['llvm'], f'library-{index}.o']
        elif row.get('object') is not None:
            names.append(row['object'])
    return names

def producer_closure(root, request=None):
    sources = {row['module']: row['path'] for row in tomllib.loads((root / 'shared-sources.toml').read_text(encoding='utf-8'))['modules']}
    pending = [root / 'tools/experimental/prepared-libraries' / producer_name(request or {})]; found = {}
    while pending:
        path = pending.pop()
        if str(path) in found:
            continue
        found[str(path)] = sha(path)
        for name in re.findall(r'^\s*import\s+(?:qualified\s+)?([A-Z][\w.]*)', path.read_text(), re.M):
            require(name != 'MLF.PreparedNativeData', 'native producer depends on generated native registry')
            if name == 'MLF.Primitive':
                continue
            require(name in sources, 'unregistered native producer dependency: ' + name)
            pending.append(root / sources[name])
    return found

def native_tool_inputs(clang):
    """Installation provenance only; per-user compilation does not rehash dylibs."""
    import sys
    pending, found = [Path(clang).resolve()], {}
    while pending:
        path = pending.pop()
        if str(path) in found:
            continue
        found[str(path)] = sha(path)
        if sys.platform == 'darwin':
            output = subprocess.check_output(['/usr/bin/otool', '-L', str(path)], text=True)
            names = re.findall(r'^\s+(\S+) \(compatibility version ', output, re.M)
            for name in names:
                if name.startswith(('/usr/lib/', '/System/Library/')):
                    continue  # Covered by final normal build's OS/dyld evidence.
                if name.startswith('@loader_path/'):
                    child = path.parent / name[len('@loader_path/'):]
                elif name.startswith('@rpath/'):
                    candidates = {p.resolve() for base in [Path(clang).parent.parent / 'lib', path.parent]
                                  for p in base.rglob(Path(name).name)}
                    require(len(candidates) == 1, 'ambiguous native tool rpath: ' + name)
                    child = next(iter(candidates))
                else:
                    child = Path(name)
                require(child.is_absolute() and child.is_file(), 'missing native tool dependency: ' + name)
                pending.append(child.resolve())
        else:
            result = subprocess.run(['ldd', str(path)], text=True, capture_output=True)
            require(result.returncode == 0, 'cannot identify native tool dependencies')
            for name in re.findall(r'(?:=>\s+)?(/[^\s]+)', result.stdout):
                pending.append(Path(name).resolve(strict=True))
    return found

def manifest_for(root, native, request):
    result = read(native / 'metadata.json')
    rows = provider_rows(result)
    require(result['identity'] == read(root.parent / 'request.json')['input_identity'], 'metadata input identity mismatch')
    direct = direct_backend(request)
    require(direct == direct_backend(result), 'manifest backend mismatch')
    direct_target = None
    if direct:
        direct_target = direct_target_for_triple(request['target_triple'])
        require(request['data_layout'].startswith('e-'),
                'mlf-ncg requires little-endian data layout')
        require(result.get('codegen') == OBJECT_FORMATS[direct_target],
                'metadata codegen format does not match target triple')
        require(not any(native.glob('*.ll')), 'unexpected LLVM output from direct installation')
    target = (native / target_name(request)).read_text()
    require(('target triple = "' + request['target_triple'] + '"') in target
            and ('target datalayout = "' + request['data_layout'] + '"') in target, 'native target probe differs')
    def recorded(path):
        return {'path': str(path), 'sha256': sha(path)}
    providers, objects = [], []
    for index, row in enumerate(rows):
        object_record = None
        if row.get('object') is not None:
            path = native / row['object']
            check_object(path, target=direct_target)
            object_record = recorded(path)
            objects.append(object_record)
        elif row.get('llvm') is not None:
            ir = (native / row['llvm']).read_text()
            require('target triple =' not in ir or ('target triple = "' + request['target_triple'] + '"') in ir,
                    'emitted target differs from installation')
            object_record = recorded(native / f'library-{index}.o')
            objects.append(object_record)
        providers.append({**row, 'object': object_record})
    runtime_path = native / 'runtime.o'
    if direct:
        check_object(runtime_path, target=direct_target)
    runtime = recorded(runtime_path)
    result.update(target_triple=request['target_triple'], data_layout=request['data_layout'],
                  primitive_abi=tomllib.loads((root / 'shared-sources.toml').read_text(encoding='utf-8'))['primitive_abi'],
                  source_roots=[read(root.parent / 'request.json')['source_root']],
                  clang=request['clang'], link_args=request['link_args'],
                  link_inputs=[recorded(Path(p).resolve()) for p in request['link_args'] if Path(p).is_absolute()],
                  providers=providers, runtime=runtime, objects=[*objects, runtime])
    return result

def runtime_contract(manifest):
    """The consumer reconstructs each typed contract from checked headers."""
    require(manifest.get('runtime_abi') == 'mlf_require_runtime_v10_abi', 'runtime ABI mismatch')
    fields = ['format', 'identity', 'target_triple', 'data_layout', 'primitive_abi', 'runtime_abi',
              'export_abi', 'providers', 'runtime', 'objects', 'clang', 'link_args', 'link_inputs', 'source_roots']
    if direct_backend(manifest):
        codegen = manifest.get('codegen')
        require(codegen in OBJECT_FORMATS.values(), 'wrong installed object format')
        triple = manifest.get('target_triple')
        if isinstance(triple, str):
            require(codegen == OBJECT_FORMATS[direct_target_for_triple(triple)],
                    'installed object format does not match target triple')
        fields.extend(['backend', 'codegen'])
    return {field: manifest[field] for field in fields}

def checked_replay_helper(job):
    """Bind the executed helper to the staged snapshot, even when __file__ is owned."""
    helper = job / 'sources' / REPLAY_HELPER
    owner = read(job / 'owned-source.json')
    request = read(job / 'request.json')
    identity = read(job / 'identity-input.json')
    key = hashlib.sha256(json.dumps(identity, sort_keys=True, separators=(',', ':')).encode()).hexdigest()
    require(key == owner['input_identity'] == request['input_identity'] and
            request['library_identity'] == 'mlf:prepared-library:' + key, 'replay input identity changed')
    pin = read(job / 'source-pins.json')[REPLAY_HELPER]
    digest = identity['source_hashes'][REPLAY_HELPER]
    require(helper.is_file() and helper.resolve(strict=True) == helper and helper.stat().st_nlink == 1 and
            pin['snapshot'] == str(helper) and pin['bytes'] == helper.stat().st_size and
            REPLAY_HELPER in owner['inventory'] and digest == pin['sha256'] == sha(helper),
            'replay helper differs from pinned snapshot')
    return helper, digest


def install(job, config, module_tools=None, backend=None):
    started = time.monotonic()
    root, native = job / 'sources', job / 'native'
    require(sha(root / DATA) == EMPTY_SHA256, 'producer source must have exact disabled native registry')
    native.mkdir(exist_ok=False)
    config = read(config)
    require(set(config) - {'backend'} == {'clang', 'runtime_flags', 'link_args'}, 'config keys')
    if backend is not None:
        if 'backend' in config:
            require(config['backend'] == backend, 'backend conflicts with native config')
        elif backend == DIRECT:
            config['backend'] = backend
    host_target = direct_target_for_host() if direct_backend(config) else None
    clang = Path(shutil.which(config['clang']) or config['clang']).resolve(strict=True)
    for field in ['runtime_flags', 'link_args']:
        require(isinstance(config[field], list) and all(isinstance(x, str) for x in config[field]), 'argv array required')
    # Runtime flags are include/define switches only; never replace the input,
    # output, ordinary optimization pipeline, or inject an alternate program.
    require(all((x.startswith('-I') and Path(x[2:]).is_absolute()) or (x.startswith('-D') and len(x) > 2) for x in config['runtime_flags']), 'unsupported runtime flag')
    require(all(x == '-lm' or (Path(x).is_absolute() and Path(x).is_file()) for x in config['link_args']), 'unsupported link argument')
    config['link_args'] = [str(Path(x).resolve(strict=True)) if Path(x).is_absolute() else x for x in config['link_args']]
    target = subprocess.run([str(clang), '-S', '-emit-llvm', '-x', 'c', '-', '-o', '-'], input=b'', stdout=subprocess.PIPE, stderr=subprocess.PIPE, check=True)
    target_text = target.stdout.decode()
    request = {**config, 'clang': {'path': str(clang), 'sha256': sha(clang)},
               'target_triple': re.search(r'target triple = "([^"]+)"', target_text).group(1),
               'data_layout': re.search(r'target datalayout = "([^"]+)"', target_text).group(1)}
    if direct_backend(request):
        triple_target = direct_target_for_triple(request['target_triple'])
        require(triple_target == host_target and request['data_layout'].startswith('e-'),
                f'mlf-ncg target {triple_target} does not match host {host_target}')
    dump(native / 'request.json', request)
    # The C target-layout probe is independently repeated in both legs.
    helper, replay_hash = checked_replay_helper(job)
    FirstOutputs = runpy.run_path(str(helper))['FirstOutputs']
    generation = read(job / 'build/receipt.json')
    require(('native_module_seed' in generation) == bool(module_tools), 'module handoff scope changed')
    receipt = {'format': 'MLF-NATIVE-INSTALL-2', 'complete': False,
               'measurement_scope': 'installation only; concurrency not controlled; not a user-program benchmark',
               'request_sha256': sha(native / 'request.json'), 'source_inputs': producer_closure(root, request),
               'commands': [], 'first_outputs': {}, 'comparisons': [],
               'helper_sha256': sha(root / 'tools/shared/native_install.py')}
    inputs = {str(root / row['path']): sha(root / row['path']) for row in tomllib.loads((root / 'shared-sources.toml').read_text(encoding='utf-8'))['modules']}
    inputs.update({str(p): sha(p) for p in (root / 'runtime').rglob('*') if p.is_file()})
    inputs.update(generation['tools']); inputs[str(clang)] = sha(clang)
    inputs[str(root / REPLAY_HELPER)] = replay_hash
    receipt['native_tool_inputs'] = native_tool_inputs(clang)
    receipt['inputs'] = inputs
    receipt['link_inputs'] = {str(Path(p).resolve()): sha(p) for p in request['link_args'] if Path(p).is_absolute()}
    def save(): dump(native / 'receipt.json', receipt)
    def run(label, argv):
        before = time.monotonic()
        with (native / (label + '.stdout')).open('wb') as out, (native / (label + '.stderr')).open('wb') as err:
            result = subprocess.run(argv, cwd=root, env={**os.environ, 'GHC_ENVIRONMENT':'-', 'GHCRTS':'', 'LC_ALL':'C.UTF-8'}, stdout=out, stderr=err)
        receipt['commands'].append({'label': label, 'argv': argv, 'exit_code': result.returncode, 'wall_seconds': time.monotonic() - before});save()
        require(result.returncode == 0, label + ' failed')
    save()
    try:
        for fresh in [False, True]:
            prefix = 'fresh' if fresh else 'first';work = native / prefix;(work / 'objects').mkdir(parents=True)
            if not fresh and 'native_module_seed' in generation:
                before = time.monotonic()
                handoff = runpy.run_path(str(root / 'tools/shared/generator_modules.py'))
                receipt['module_seed_sha256'] = handoff['seed'](job, generation, work / 'objects', *module_tools)
                receipt['module_seed_seconds'] = time.monotonic() - before
            for label, argv in commands(root, job, request, generation, fresh).items():
                if fresh and label == 'generate':
                    originals.before_generation()
                run(prefix + '-' + label, argv)
                if not fresh and label == 'producer' and module_tools:
                    before = time.monotonic()
                    expected = generation['native_module_seed']['toolchain_sha256']
                    require(handoff['identity'](root, *(p.resolve(strict=True) for p in module_tools)) == expected,
                            'toolchain changed during generator compilation')
                    receipt['module_seed_seconds'] += time.monotonic() - before
            metadata = read(native / 'metadata.json')
            for label, argv in native_commands(native, request, metadata).items(): run(prefix + '-' + label, argv)
            import shlex
            dependency_text = (native / 'runtime.d').read_text().replace('\\\n', '')
            dependencies = {str((root / p).resolve()): sha(root / p) for p in shlex.split(dependency_text.split(':', 1)[1])}
            if fresh:
                require(dependencies == receipt['runtime_dependencies'], 'runtime dependencies changed during regeneration')
            else:
                receipt['runtime_dependencies'] = dependencies
            receipt[prefix + '_producer'] = {'path': str(work / 'generate-native'), 'sha256': sha(work / 'generate-native')}
            manifest = manifest_for(root, native, request);dump(native / 'manifest.json', manifest)
            dump(native / 'runtime-contract.json', runtime_contract(manifest))
            (native / 'PreparedNativeData.hs').write_bytes(registry(manifest, native / 'runtime-contract.json'))
            names = output_names(metadata)
            if fresh:
                require(set(receipt['first_outputs']) == {str(native / name) for name in names}, 'fresh provider inventory changed')
                originals.after_generation()
            for name in names:
                path = native / name
                if not fresh:
                    backup = native / 'first' / name
                    receipt['first_outputs'][str(path)] = {'path': str(backup), 'sha256': sha(path)}
                else:
                    saved = receipt['first_outputs'][str(path)]
                    require(path.read_bytes() == Path(saved['path']).read_bytes(), 'fresh regeneration differs: ' + name)
                    receipt['comparisons'].append({'path': str(path), 'sha256': sha(path), 'bytes_equal': True})
            if not fresh:
                originals = FirstOutputs(job, ((native / name, work / name, receipt['first_outputs'][str(native / name)]['sha256'])
                                               for name in names))
            save()
        require(all(sha(p) == h for p,h in receipt['native_tool_inputs'].items()), 'native toolchain changed during installation')
        require(all(sha(p) == h for p,h in receipt['link_inputs'].items()), 'link dependencies changed during installation')
        require(all(sha(p) == h for p,h in inputs.items()), 'inputs changed during installation')
        (root / DATA).write_bytes((native / 'PreparedNativeData.hs').read_bytes())
        receipt['canonical_sha256'] = sha(root / DATA);receipt['complete'] = True
    except BaseException as error:
        receipt['error'] = repr(error);raise
    finally:
        receipt['installation_wall_seconds'] = time.monotonic() - started
        save()
    verify(root)
    if 'module_seed_sha256' in receipt:
        # This is a same-run observation, not an end-to-end speedup.
        def compiled(prefix):
            streams = [(native / (prefix + '-producer.' + suffix)).read_text(errors='replace')
                       for suffix in ('stdout', 'stderr')]
            return set(re.findall(r'Compiling\s+([\w.]+)\s+\(', '\n'.join(streams)))

        initial, cold = compiled('first'), compiled('fresh')
        candidates = set(generation['native_module_seed']['modules'])
        print(json.dumps({'generator_handoff': {
            'candidate_count': len(candidates),
            'observed_first_compilations': sorted(initial),
            'observed_fresh_compilations': sorted(cold),
            'observed_cold_only_candidates': sorted((cold - initial) & candidates),
            'capture_seconds': generation['native_module_capture_seconds'],
            'validation_and_copy_seconds': receipt['module_seed_seconds'],
            'producer_seconds': {r['label']: r['wall_seconds'] for r in receipt['commands']
                                 if r['label'] in ('first-producer', 'fresh-producer')},
            'byte_comparisons': len(receipt['comparisons'])}}, sort_keys=True))

def verify(root):
    root = Path(root).resolve();data = root / DATA
    if sha(data) == EMPTY_SHA256:
        return {'kind': 'empty', 'sha256': sha(data)}
    job, native = root.parent, root.parent / 'native'
    require(root == job / 'sources', 'enabled registry requires owned job')
    receipt = read(native / 'receipt.json');request = read(native / 'request.json')
    require(receipt['format'] == 'MLF-NATIVE-INSTALL-2' and receipt['complete'], 'incomplete receipt')
    require(receipt['helper_sha256'] == sha(root / 'tools/shared/native_install.py'), 'installer source changed')
    require(receipt['request_sha256'] == sha(native / 'request.json'), 'request changed')
    require(receipt['source_inputs'] == producer_closure(root, request), 'producer source closure changed')
    generation = read(job / 'build/receipt.json')
    if 'native_module_seed' in generation:
        seed = generation['native_module_seed']
        require(seed['modules'] and re.fullmatch('[0-9a-f]{64}', seed['toolchain_sha256']),
                'incomplete module handoff')
        require(receipt.get('module_seed_sha256') ==
                hashlib.sha256(json.dumps(seed, sort_keys=True, separators=(',', ':')).encode()).hexdigest(),
                'generator module handoff differs')
    else:
        require('module_seed_sha256' not in receipt, 'unexpected generator module handoff')
    expected = {}
    for fresh in [False, True]:
        prefix = 'fresh' if fresh else 'first'
        expected.update({prefix + '-' + key: value for key,value in commands(root, job, request, generation, fresh).items()})
        expected.update({prefix + '-' + key: value for key,value in native_commands(native, request, read(native / 'metadata.json')).items()})
        producer = receipt[prefix + '_producer']
        require(producer['path'] == str(native / prefix / 'generate-native') and sha(producer['path']) == producer['sha256'], 'producer executable changed')
    rows = receipt['commands']; require(len(rows) == len(expected) and {r['label']:r['argv'] for r in rows} == expected and all(r['exit_code'] == 0 for r in rows), 'producer commands differ')
    outputs = {str(native / name) for name in output_names(read(native / 'metadata.json'))}
    require(set(receipt['first_outputs']) == outputs, 'output inventory mismatch')
    require(len(receipt['comparisons']) == len(outputs) and {r['path'] for r in receipt['comparisons']} == outputs, 'regeneration inventory mismatch')
    for path, record in receipt['first_outputs'].items():
        require(record['path'] == str(native / 'first' / Path(path).name), 'backup path mismatch')
        require(sha(path) == record['sha256'] == sha(record['path']) and Path(path).read_bytes() == Path(record['path']).read_bytes(), 'regenerated output changed')
    for row in receipt['comparisons']:
        require(row['bytes_equal'] and row['sha256'] == sha(row['path']), 'regeneration comparison mismatch')
    require(receipt['native_tool_inputs'] == native_tool_inputs(request['clang']['path']), 'native toolchain inventory changed')
    expected_inputs = {str(root / row['path']): sha(root / row['path']) for row in tomllib.loads((root / 'shared-sources.toml').read_text(encoding='utf-8'))['modules']}
    expected_inputs[str(data)] = EMPTY_SHA256
    expected_inputs[str(root / REPLAY_HELPER)] = sha(root / REPLAY_HELPER)
    expected_inputs.update({str(p): sha(p) for p in (root / 'runtime').rglob('*') if p.is_file()})
    expected_inputs.update(read(job / 'build/receipt.json')['tools']);expected_inputs[request['clang']['path']] = request['clang']['sha256']
    require(receipt['inputs'] == expected_inputs, 'native source/tool input inventory mismatch')
    for path, digest in receipt['inputs'].items():
        if path != str(data): require(sha(path) == digest, 'input changed: ' + path)
    import shlex
    deps = shlex.split((native / 'runtime.d').read_text().replace('\\\n', '').split(':', 1)[1])
    require(set(receipt['runtime_dependencies']) == {str((root / p).resolve()) for p in deps}, 'runtime dependency inventory differs')
    require(set(receipt['link_inputs']) == {str(Path(p).resolve()) for p in request['link_args'] if Path(p).is_absolute()}, 'link dependency inventory differs')
    for field in ['runtime_dependencies','link_inputs']:
        require(receipt[field], 'missing native dependency inventory')
        for path,digest in receipt[field].items(): require(sha(path) == digest, 'native dependency changed: ' + path)
    manifest = manifest_for(root, native, request)
    require(manifest == read(native / 'manifest.json'), 'manifest differs from canonical inputs')
    require(read(native / 'runtime-contract.json') == runtime_contract(manifest), 'runtime contract differs from full manifest')
    require(data.read_bytes() == registry(manifest, native / 'runtime-contract.json') == (native / 'PreparedNativeData.hs').read_bytes(), 'sealed registry changed')
    require(receipt['canonical_sha256'] == sha(data), 'canonical registry digest mismatch')
    return {'kind':'installed', 'sha256':sha(data), 'receipt_sha256':sha(native / 'receipt.json'),
            'helper_sha256':sha(root / 'tools/shared/native_install.py')}

if __name__ == '__main__':
    p=argparse.ArgumentParser(description=__doc__);p.add_argument('--job',type=Path);p.add_argument('--config',type=Path);p.add_argument('--verify',type=Path)
    p.add_argument('--share-native-modules', nargs=2, type=Path, metavar=('GHC', 'CC'))
    p.add_argument('--backend', choices=('llvm', DIRECT))
    a=p.parse_args()
    if a.verify: print(json.dumps(verify(a.verify)))
    else: install(a.job.resolve(strict=True), a.config.resolve(strict=True), a.share_native_modules, backend=a.backend)
