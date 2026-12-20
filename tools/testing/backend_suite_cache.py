#!/usr/bin/env python3
"""Transfer the manager cache entries from one hosted backends suite build."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import sys
import tempfile
import zipfile

from driver_cache import (
    BACKENDS,
    DEFAULT_BACKEND,
    canonical,
    default_mlf_ncg_target,
    digest,
    env_backend,
    normalize_backend,
    normalize_target,
    regular,
    require,
    sha,
    validate_codegen,
)


FORMAT = 'mlf-backend-suite-cache-v1'  # Existing archives and the Actions cache family.
CLOSURE_FORMAT = 'mlf-backend-suite-cache-v2'
RUN_FIELDS = ('GITHUB_REPOSITORY', 'GITHUB_SHA', 'GITHUB_RUN_ID', 'GITHUB_RUN_ATTEMPT',
              'RUNNER_OS', 'RUNNER_ARCH')


def resolve_backend_target(backend=None, target=None, *, os_label=None, arch_label=None):
    backend = env_backend() if backend is None else normalize_backend(backend)
    target = normalize_target(target)
    if backend == DEFAULT_BACKEND:
        require(target is None, 'llvm backend suite cache does not accept target')
        return DEFAULT_BACKEND, None
    resolved_os = os.environ['RUNNER_OS'] if os_label is None else os_label
    resolved_arch = os.environ['RUNNER_ARCH'] if arch_label is None else arch_label
    return 'mlf-ncg', target or default_mlf_ncg_target(resolved_os, resolved_arch)


def context(producer_attempt=None, *, backend=None, target=None):
    values = {key: os.environ[key] for key in RUN_FIELDS}
    require(all(values.values()), 'missing producer run or platform identity')
    current = values['GITHUB_RUN_ATTEMPT']
    require(re.fullmatch('[1-9][0-9]*', current), 'invalid current run attempt')
    if producer_attempt is not None:
        require(re.fullmatch('[1-9][0-9]*', producer_attempt) and int(producer_attempt) <= int(current),
                'invalid producer attempt')
        values['GITHUB_RUN_ATTEMPT'] = producer_attempt
    workspace = Path.cwd()
    if 'GITHUB_WORKSPACE' in os.environ:
        require(workspace == Path(os.environ['GITHUB_WORKSPACE']).resolve(), 'run from the checkout root')
    backend, resolved_target = resolve_backend_target(
        backend, target, os_label=values['RUNNER_OS'], arch_label=values['RUNNER_ARCH']
    )
    if backend == DEFAULT_BACKEND:
        return dict(values, workspace=str(workspace))
    return dict(values, workspace=str(workspace), backend='mlf-ncg', target=resolved_target)


def tool_identity(command):
    actual = shutil.which(str(command))
    require(actual, f'missing suite tool: {command}')
    path = Path(actual).resolve(strict=True)
    return dict(path=str(path), sha256=sha(path))


def tool_commands():
    bin_dir = Path.cwd() / '.mlf-build/shared-ghc/bin'
    return {'manager': bin_dir / 'mlfpkg', 'compiler': bin_dir / 'emlf',
            'clang': 'clang', 'pkg-config': 'pkg-config'}


def runner():
    default = Path.cwd() / '.mlf-build/shared-ghc/bin/mlf-build-runner'
    return os.environ.get('MLF_BUILD_RUNNER', str(default))


def build_entries(report, cache, *, backend=None, target=None):
    backend = env_backend() if backend is None else normalize_backend(backend)
    target = normalize_target(target)
    if backend == DEFAULT_BACKEND:
        require(target is None, 'llvm backend suite cache does not accept target')
    require(report.get('complete') is True and report.get('implementation') == 'MLF'
            and type(report.get('format')) is int and report['format'] == 1, 'incomplete manager build')
    require(report['cache_directory'] == str(cache), 'manager cache path differs')
    toolchain = report['toolchain']
    require(isinstance(toolchain, dict), 'invalid toolchain metadata')
    require('ncg' not in toolchain and 'backend-crates' not in toolchain,
            'unexpected legacy ncg toolchain fields')
    for name, command in tool_commands().items():
        actual = tool_identity(command)
        recorded = toolchain[name]
        require(actual['path'] == recorded['path'] and actual['sha256'] == digest(recorded['sha256']),
                f'{name} differs from producer')
    publication, = report['pending-publications']
    key = digest(publication['key'])
    require(publication['name'] == 'backends' and publication['artifact'] == str(cache / key)
            and publication['binary'] == str(cache / key / 'program'), 'invalid backends publication')
    digest(publication['files']['program'])
    decisions = report['builds']
    require(any(row['key'] == key and row['kind'] == 'executable mlf-tests:backends' for row in decisions),
            'missing backends build decision')
    if backend == DEFAULT_BACKEND:
        require(toolchain.get('backend', DEFAULT_BACKEND) == DEFAULT_BACKEND,
                'toolchain backend mismatch for llvm suite')
        require('program.o' not in publication['files'],
                'unexpected program.o in llvm suite publication')
        require(not any(row['kind'] == 'MLF object emission' for row in decisions),
                'unexpected MLF object emission in llvm suite build')
        if 'codegen' in report:
            require(isinstance(report['codegen'], list), 'invalid report codegen list')
            for row in report['codegen']:
                require(isinstance(row, dict) and row.get('backend', DEFAULT_BACKEND) != 'mlf-ncg',
                        'unexpected mlf-ncg row in llvm suite report')
    else:
        require(toolchain.get('backend') == 'mlf-ncg', 'expected mlf-ncg toolchain backend')
        native_target = toolchain.get('native-crate-target')
        require(isinstance(native_target, dict) and native_target,
                'missing native-crate-target for mlf-ncg suite')
        require('program.o' in publication['files'],
                'missing program.o in mlf-ncg suite publication')
        require('program.ll' not in publication['files'],
                'unexpected program.ll in mlf-ncg suite publication')
        require(not any(row['kind'] in ('LLVM emission', 'LLVM object') for row in decisions),
                'unexpected LLVM decision in mlf-ncg suite build')
        if 'codegen' in report:
            require(isinstance(report['codegen'], list), 'invalid report codegen list')
            for row in report['codegen']:
                require(isinstance(row, dict), 'invalid report codegen row')
                if 'backend' in row:
                    require(row['backend'] == 'mlf-ncg',
                            'unexpected backend in mlf-ncg suite report codegen row')
                if 'codegen' in row:
                    validate_codegen(row['codegen'], expected_target=target)
    return sorted({digest(row['key']) for row in decisions}), publication


def artifact_files(raw, key, publication):
    stamp = json.loads(raw)
    files = stamp['files']
    require(stamp['key'] == key and isinstance(stamp['inputs'], dict) and isinstance(files, dict)
            and files, f'invalid cache entry: {key}')
    if key == publication['key']:
        require(files == publication['files'], 'backends publication differs from its cache entry')
    for name, expected in files.items():
        path = Path(name)
        require(name and name == str(path) and path.parts and not path.is_absolute()
                and '..' not in path.parts and '\\' not in name and path.parts[0] != 'artifact.json',
                f'invalid cache filename: {name}')
        digest(expected)
    return files


def cache_key(path, cache, filename=None):
    directory = Path(path)
    if filename is not None:
        require(directory.name == filename, f'unexpected pinned cache file: {path}')
        directory = directory.parent
    key = digest(directory.name)
    expected = cache / key if filename is None else cache / key / filename
    require(str(expected) == path, f'pinned dependency outside manager cache: {path}')
    return key


def native_candidates(report, cache, publication, read, *, backend=None, target=None):
    """Recover the pinned native choices used by this invocation's emitted and published program."""
    backend = env_backend() if backend is None else normalize_backend(backend)
    target = normalize_target(target)
    if backend == DEFAULT_BACKEND:
        require(target is None, 'llvm backend suite cache does not accept target')
    direct = {row['key'] for row in report['builds']}
    pub = publication['key']
    stamp = json.loads(read(pub, 'artifact.json'))
    require(stamp['files'] == publication['files'], 'publication stamp differs')
    inputs = stamp['inputs']
    files = publication['files']
    emission_kind = 'MLF object emission' if backend == 'mlf-ncg' else 'LLVM emission'
    forbidden_kind = 'LLVM emission' if backend == 'mlf-ncg' else 'MLF object emission'
    program_file = 'program.o' if backend == 'mlf-ncg' else 'program.ll'
    forbidden_file = 'program.ll' if backend == 'mlf-ncg' else 'program.o'

    def document(key, entry_files, name):
        raw = read(key, name)
        require(hashlib.sha256(raw).hexdigest() == digest(entry_files[name]), f'native pin file differs: {key}/{name}')
        return json.loads(raw)

    def check_codegen_match(current, candidate, label):
        validated = validate_codegen(candidate, expected_target=target)
        if current is None:
            return validated
        require(validated == current, label)
        return current

    def check_codegen_query(key, entry_files, current):
        if 'codegen-query.json' not in entry_files:
            return current
        query = document(key, entry_files, 'codegen-query.json')
        require(isinstance(query, dict), 'invalid codegen-query.json')
        if 'object_sha256' in query:
            require(digest(query['object_sha256']) == entry_files['program.o'],
                    'codegen query object digest differs')
        if 'backend' in query:
            require(query['backend'] == 'mlf-ncg', 'codegen query backend differs')
        if 'codegen' in query:
            current = check_codegen_match(current, query['codegen'], 'codegen query metadata differs')
        return current

    if 'native-dependencies.json' not in files:
        require('native-dependencies' not in inputs
                and not any('native-dependencies.json' in json.loads(read(r['key'], 'artifact.json'))['files']
                            for r in report['builds'] if r['kind'] in ('LLVM emission', 'MLF object emission')),
                'missing published native inventory')
        if backend == DEFAULT_BACKEND:
            require('program.o' not in files, 'unexpected program.o in llvm suite publication')
            if isinstance(inputs.get('codegen'), dict):
                require(inputs['codegen'].get('backend') != 'mlf-ncg',
                        'mlf-ncg codegen rejected by llvm suite')
            return set(), None
        require('program.o' in files and 'program.ll' not in files,
                'invalid mlf-ncg suite publication files')
        require(not any(r['kind'] == forbidden_kind for r in report['builds']),
                'unexpected LLVM emission in mlf-ncg suite')
        codegen = None
        if 'codegen' in inputs:
            codegen = check_codegen_match(codegen, inputs['codegen'], 'published codegen differs')
        if 'object-target' in inputs:
            require(inputs['object-target'] == report['toolchain']['native-crate-target'],
                    'published object target differs')
        if 'program-object' in inputs:
            require(inputs['program-object'] == files['program.o'],
                    'published program object differs')
        for row in report['builds']:
            if row['kind'] != emission_kind:
                continue
            emission = json.loads(read(row['key'], 'artifact.json'))
            require('program.o' in emission['files'] and 'program.ll' not in emission['files'],
                    'invalid mlf-ncg emission files')
            require(emission['inputs'].get('object-target') == report['toolchain']['native-crate-target'],
                    'emission object target differs')
            codegen = check_codegen_match(codegen, emission['inputs'].get('codegen'),
                                          'inconsistent mlf-ncg emission codegen')
            if 'program-object' in inputs:
                require(inputs['program-object'] == emission['files']['program.o'] == files['program.o'],
                        'published program object differs from emission')
            codegen = check_codegen_query(row['key'], emission['files'], codegen)
        for row in report.get('codegen', []):
            if 'codegen' in row:
                codegen = check_codegen_match(codegen, row['codegen'],
                                              'report codegen differs from mlf-ncg emission')
        require(codegen is not None, 'missing mlf-ncg codegen metadata')
        return set(), codegen

    require(inputs['native-dependencies'] == files['native-dependencies.json'], 'published inventory differs')
    require(program_file in files and forbidden_file not in files,
            'published program artifact does not match backend')
    require(not any(r['kind'] == forbidden_kind for r in report['builds']),
            'unexpected emission kind for selected backend')
    root = cache_key(inputs['crate-path'], cache)
    require(root in direct, 'published checked root missing from current decisions')
    checked_root = json.loads(read(root, 'artifact.json'))
    for field, name in [('metadata','unit.mlfci'), ('object','unit.mlfco')]:
        require(inputs[field] == files[name] == checked_root['files'][name], 'published checked root differs')
    emitted, = [r['key'] for r in report['builds'] if r['kind'] == emission_kind]
    emission = json.loads(read(emitted, 'artifact.json'))
    require(all(emission['inputs'][k] == inputs[k] for k in ('crate-path','metadata','object'))
            and all(emission['files'][k] == files[k] for k in (program_file, 'native-dependencies.json'))
            and forbidden_file not in emission['files'],
            'emission differs from published suite')
    codegen = None
    if backend == 'mlf-ncg':
        codegen = check_codegen_match(codegen, emission['inputs'].get('codegen'),
                                      'invalid mlf-ncg emission codegen')
        if 'codegen' in inputs:
            codegen = check_codegen_match(codegen, inputs['codegen'],
                                          'published codegen differs from emission')
        if 'codegen' in checked_root['inputs']:
            codegen = check_codegen_match(codegen, checked_root['inputs']['codegen'],
                                          'checked root codegen differs from emission')
        require(emission['inputs'].get('object-target') == report['toolchain']['native-crate-target'],
                'emission object target differs')
        if 'object-target' in inputs:
            require(inputs['object-target'] == report['toolchain']['native-crate-target'],
                    'published object target differs')
        if 'program-object' in inputs:
            require(inputs['program-object'] == emission['files']['program.o'] == files['program.o'],
                    'published program object differs')
        codegen = check_codegen_query(emitted, emission['files'], codegen)
        for row in report.get('codegen', []):
            if 'codegen' in row:
                codegen = check_codegen_match(codegen, row['codegen'],
                                              'report codegen differs from emission')
    elif isinstance(emission['inputs'].get('codegen'), dict):
        require(emission['inputs']['codegen'].get('backend') != 'mlf-ncg',
                'mlf-ncg emission rejected by llvm suite')
    choices = [r for r in emission['inputs'].get('dependency-artifacts', []) if r['status'] == 'eligible']
    pins = [r['pinned'] for r in choices]
    if choices or 'native-plan.json' in emission['files']:
        plan = document(emitted, emission['files'], 'native-plan.json')
        require(plan['format'] == 'MLF-PINNED-NATIVE-DEPENDENCIES-1' and plan['dependencies'] == pins
                and plan['target_sha256'] == emission['files']['native-target.json']
                and document(emitted, emission['files'], 'native-target.json') == report['toolchain']['native-crate-target'],
                'emitted native plan differs')
    if 'native-plan.json' in checked_root['files']:
        root_plan = document(root, checked_root['files'], 'native-plan.json')
        require(root_plan['dependencies'] == [r['pinned'] for r in checked_root['inputs']['native-plan']
                                               if r['status'] == 'eligible'], 'checked native plan differs')
        require(root_plan['dependencies'] == pins, 'checked and emitted native plans differ')
    objects = {}
    keys = set()
    for row, pin in zip(choices, pins):
        key = cache_key(row['path'], cache, 'unit.o')
        require(key not in keys and row['crate_id'] not in objects, 'duplicate native crate pin')
        keys.add(key)
        identity = digest(row['identity'])
        name = row['crate_id']
        require(pin['crate_id'] == name and pin['identity'] == identity
                and pin['object'] == {'path': row['path'], 'sha256': digest(row['sha256'])}
                and pin['contract'] == {'path': str(cache/key/'contract.json'), 'sha256': digest(row['contract_sha256'])},
                'native object or contract pin differs')
        checked = cache_key(pin['checked']['path'], cache, 'unit.mlfco')
        require(checked in direct, 'native crate checked input absent from current build')
        checked_stamp = json.loads(read(checked, 'artifact.json'))
        require(checked_stamp['inputs']['crate'] == name
                and checked_stamp['files']['unit.mlfco'] == digest(pin['checked']['sha256']), 'checked crate pin differs')
        native = json.loads(read(key, 'artifact.json'))
        require(native['key'] == key and native['inputs']['crate_id'] == name
                and native['inputs']['target'] == report['toolchain']['native-crate-target']
                and native['inputs']['checked_closure'][pin['checked']['path']] == pin['checked']['sha256']
                and native['files']['unit.o'] == row['sha256']
                and native['files']['contract.json'] == row['contract_sha256'], 'native crate stamp differs from plan')
        if backend == 'mlf-ncg':
            require('library.ll' not in native['files'],
                    'unexpected library.ll in mlf-ncg native crate artifact')
            check_codegen_match(codegen, native['inputs'].get('codegen'),
                                'native crate codegen differs from emission')
        elif isinstance(native['inputs'].get('codegen'), dict):
            require(native['inputs']['codegen'].get('backend') != 'mlf-ncg',
                    'mlf-ncg native crate rejected by llvm suite')
        detail = document(key, native['files'], 'native.json')
        require(detail['format'] == 'MLF-NATIVE-ARTIFACT-1' and detail['status'] == 'eligible'
                and detail['identity'] == identity and detail['crate_id'] == name and detail['inputs'] == native['inputs']
                and detail['sha256'] == row['sha256'] and detail['contract_sha256'] == row['contract_sha256'],
                'native crate receipt differs')
        if backend == 'mlf-ncg' and 'codegen' in detail:
            check_codegen_match(codegen, detail['codegen'],
                                'native crate receipt codegen differs from emission')
        objects[name] = dict(dependency=name, identity=identity, path=row['path'],
                             sha256=row['sha256'], contract_sha256=row['contract_sha256'])
    inventory = document(pub, files, 'native-dependencies.json')
    linked = set()
    for item in inventory['objects']:
        name = item['dependency']
        require(name not in linked and objects.get(name) == item, 'linked native object differs from plan')
        linked.add(name)
    require(linked == {m['dependency'] for m in inventory['dependency_modes'] if m['mode'] == 'native'},
            'linked native inventory differs from dependency modes')
    return keys, codegen


def validate_main_source(origin, *, backend=None, target=None):
    backend, resolved_target = resolve_backend_target(backend, target)
    require(isinstance(origin, dict) and origin['job'] == 'backends-suite'
            and type(origin['authority']) is int and origin['authority'] > 0
            and type(origin['job_id']) is int and origin['job_id'] > 0
            and re.fullmatch('[0-9a-f]{40}', origin['sha'])
            and all(re.fullmatch('[1-9][0-9]*', origin[k]) for k in ('run_id','attempt'))
            and origin['key'].endswith(f"-{origin['sha']}-{origin['run_id']}-{origin['attempt']}")
            and origin['authority_digest'].startswith('sha256:'), 'invalid supplemental main source')
    if backend == DEFAULT_BACKEND:
        require(origin.get('backend', DEFAULT_BACKEND) == DEFAULT_BACKEND
                and 'target' not in origin
                and 'codegen' not in origin
                and not origin['key'].startswith('mlf-backends-suite-v1-mlf-ncg-'),
                'invalid llvm supplemental main source')
    else:
        prefix = f'mlf-backends-suite-v1-mlf-ncg-{resolved_target}-'
        require(origin.get('backend') == 'mlf-ncg'
                and origin.get('target') == resolved_target
                and origin['key'].startswith(prefix),
                'invalid mlf-ncg supplemental main source')
        if 'codegen' in origin:
            validate_codegen(origin['codegen'], expected_target=resolved_target)
    digest(origin['authority_digest'][7:])
    digest(origin['digest'])


def authorized_stamps(cache, supplemental, *, backend=None, target=None, expected_codegen=None):
    backend, resolved_target = resolve_backend_target(backend, target)
    if not supplemental:
        return {}, None
    receipt = json.loads(regular(cache/'main-suite-restore.json').read_bytes())
    if backend == DEFAULT_BACKEND:
        require(receipt.get('backend', DEFAULT_BACKEND) == DEFAULT_BACKEND
                and 'target' not in receipt and 'codegen' not in receipt,
                'invalid llvm main suite restore receipt')
        origin_fields = ('sha','run_id','attempt','job_id','authority','authority_digest','digest','key','job')
    else:
        origin_fields = ('sha','run_id','attempt','job_id','authority','authority_digest','digest','key','job',
                         'backend','target','codegen')
    origin = {k: receipt[k] for k in origin_fields}
    validate_main_source(origin, backend=backend, target=resolved_target)
    source = regular(Path(os.environ['RUNNER_TEMP']) / 'suite.zip')
    with source.open('rb') as stream:
        require(hashlib.file_digest(stream, 'sha256').hexdigest() == digest(origin['digest']),
                'prior main archive differs from restore receipt')
        stream.seek(0)
        with zipfile.ZipFile(stream) as archive:
            manifest = json.loads(archive.read('manifest.json'))
    expected = context(backend=backend, target=resolved_target)
    expected.update(GITHUB_SHA=origin['sha'], GITHUB_RUN_ID=origin['run_id'], GITHUB_RUN_ATTEMPT=origin['attempt'])
    if backend == DEFAULT_BACKEND:
        require(manifest['format'] in (FORMAT,CLOSURE_FORMAT) and manifest['context'] == expected
                and manifest.get('backend', DEFAULT_BACKEND) == DEFAULT_BACKEND
                and 'target' not in manifest and 'codegen' not in manifest,
                'prior main archive context differs')
    else:
        require(manifest['format'] == CLOSURE_FORMAT and manifest['context'] == expected,
                'prior main archive context differs')
        require(manifest.get('backend') == 'mlf-ncg' and manifest.get('target') == resolved_target,
                'prior main archive backend or target mismatch')
        prior_codegen = validate_codegen(manifest.get('codegen'), expected_target=resolved_target)
        origin_codegen = validate_codegen(origin.get('codegen'), expected_target=resolved_target)
        require(prior_codegen == origin_codegen,
                'prior main archive codegen differs from restore receipt')
        if expected_codegen is not None:
            require(prior_codegen == expected_codegen,
                    'prior main archive codegen differs from current build')
    return {k:digest(manifest['stamps'][k]) for k in supplemental}, origin


def copy_verified(source, target, expected, member):
    hasher = hashlib.sha256()
    while block := source.read(1024 * 1024):
        hasher.update(block)
        target.write(block)
    require(hasher.hexdigest() == expected, f'cache file digest mismatch: {member}')


def pack(report_path, archive, *, backend=None, target=None):
    ctx = context(backend=backend, target=target)
    backend, resolved_target = resolve_backend_target(
        backend, target, os_label=ctx['RUNNER_OS'], arch_label=ctx['RUNNER_ARCH']
    )
    raw_report = regular(report_path).read_bytes()
    report = json.loads(raw_report)
    cache = canonical(report['cache_directory'])
    keys, publication = build_entries(report, cache, backend=backend, target=resolved_target)
    require(sha(report_path.parent / 'bin/backends') == publication['files']['program'],
            'published backends digest mismatch')
    proof_stamps = {}

    def read(key, name):
        raw = regular(cache / key / name).read_bytes()
        if name == 'artifact.json':
            seal = hashlib.sha256(raw).hexdigest()
            require(proof_stamps.setdefault(key, seal) == seal, 'native proof stamp changed during packing')
        return raw

    candidates, codegen = native_candidates(report, cache, publication, read,
                                            backend=backend, target=resolved_target)
    prior, origin = authorized_stamps(cache, candidates.difference(keys),
                                      backend=backend, target=resolved_target,
                                      expected_codegen=codegen)
    keys = sorted(set(keys) | candidates)
    manifest = {'format': CLOSURE_FORMAT, 'context': ctx, 'build_report': hashlib.sha256(raw_report).hexdigest(),
                'stamps': {}, 'native_candidates': sorted(candidates), 'supplemental_stamps': prior, 'main_source': origin}
    if backend == 'mlf-ncg':
        manifest['backend'] = 'mlf-ncg'
        manifest['target'] = resolved_target
        manifest['codegen'] = validate_codegen(codegen, expected_target=resolved_target)
    archive = canonical(archive)
    require(not archive.exists(), f'archive already exists: {archive}')
    archive.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=archive.parent) as tmp:
        staged = Path(tmp) / 'suite.zip'
        with zipfile.ZipFile(staged, 'x', zipfile.ZIP_DEFLATED, compresslevel=1) as output:
            output.writestr('build-report.json', raw_report)
            for key in keys:
                directory = cache / key
                raw = regular(directory / 'artifact.json').read_bytes()
                files = artifact_files(raw, key, publication)
                manifest['stamps'][key] = hashlib.sha256(raw).hexdigest()
                if key in proof_stamps:
                    require(manifest['stamps'][key] == proof_stamps[key], 'native proof stamp changed during packing')
                if key in prior:
                    require(manifest['stamps'][key] == prior[key], 'native stamp differs from authorized main archive')
                output.writestr(f'{key}/artifact.json', raw)
                for name, expected in files.items():
                    member = f'{key}/{name}'
                    with regular(directory / name).open('rb') as source, output.open(member, 'w') as target:
                        copy_verified(source, target, expected, member)
            output.writestr('manifest.json', json.dumps(manifest))
        # Link publishes only a complete archive and refuses a concurrent winner.
        os.link(staged, archive)
    seal = sha(archive)
    if 'GITHUB_OUTPUT' in os.environ:
        with open(os.environ['GITHUB_OUTPUT'], 'a') as output:
            print(f'suite_digest={seal}', file=output)
            print('suite_attempt=' + manifest['context']['GITHUB_RUN_ATTEMPT'], file=output)
    return dict(entries=len(keys), bytes=archive.stat().st_size, sha256=seal,
                program=publication['files']['program'])


def publish_entries(stage, cache, keys):
    # Use mlfpkg's POSIX record lock for the same key. Existing local artifacts
    # stay under the manager's ordinary validation and rebuild rules.
    import fcntl

    locks = canonical(cache / '.locks')
    locks.mkdir(exist_ok=True)
    imported = 0
    for key in keys:
        with canonical(locks / key).open('a+b') as lock:
            fcntl.lockf(lock, fcntl.LOCK_EX)
            destination = canonical(cache / key)
            if not destination.exists():
                (stage / key).rename(destination)
                imported += 1
    return imported


def restore(archive, expected, cache, producer_attempt=None, *, main_authority=None,
            backend=None, target=None):
    cache = canonical(cache)
    origin = context(producer_attempt, backend=backend, target=target)
    backend, resolved_target = resolve_backend_target(
        backend, target, os_label=origin['RUNNER_OS'], arch_label=origin['RUNNER_ARCH']
    )
    if main_authority is not None:
        # Only the external main-job authority verifier supplies this identity.
        origin.update(GITHUB_SHA=main_authority['sha'], GITHUB_RUN_ID=main_authority['run_id'],
                      GITHUB_RUN_ATTEMPT=main_authority['attempt'])
        if backend == DEFAULT_BACKEND:
            require(main_authority.get('backend', DEFAULT_BACKEND) == DEFAULT_BACKEND
                    and 'target' not in main_authority and 'codegen' not in main_authority,
                    'invalid llvm main suite authority')
        else:
            require(main_authority.get('backend') == 'mlf-ncg'
                    and main_authority.get('target') == resolved_target,
                    'mlf-ncg main suite authority backend or target mismatch')
            validate_codegen(main_authority.get('codegen'), expected_target=resolved_target)
        require(not cache.exists(), 'main seed requires a fresh manager cache')
    with regular(archive).open('rb') as stream:
        require(hashlib.file_digest(stream, 'sha256').hexdigest() == digest(expected), 'transport digest mismatch')
        stream.seek(0)
        with zipfile.ZipFile(stream) as source:
            return restore_entries(source, cache, origin, main_authority,
                                   backend=backend, target=resolved_target)


def restore_entries(source, cache, origin, main_authority, *, backend=None, target=None):
    backend, resolved_target = resolve_backend_target(
        backend, target, os_label=origin['RUNNER_OS'], arch_label=origin['RUNNER_ARCH']
    )
    manifest = json.loads(source.read('manifest.json'))
    if backend == DEFAULT_BACKEND:
        require(manifest['format'] in (FORMAT,CLOSURE_FORMAT) and manifest['context'] == origin,
                'producer context differs')
        require(manifest.get('backend', DEFAULT_BACKEND) == DEFAULT_BACKEND
                and 'target' not in manifest and 'codegen' not in manifest,
                'unexpected mlf-ncg metadata in llvm suite manifest')
        manifest_codegen = None
    else:
        require(manifest['format'] == CLOSURE_FORMAT, 'mlf-ncg suite requires v2 closure manifest')
        require(manifest['context'] == origin, 'producer context differs')
        require(manifest.get('backend') == 'mlf-ncg' and manifest.get('target') == resolved_target,
                'mlf-ncg suite manifest backend or target mismatch')
        manifest_codegen = validate_codegen(manifest.get('codegen'), expected_target=resolved_target)
        if main_authority is not None:
            require(main_authority.get('codegen') == manifest_codegen,
                    'mlf-ncg suite authority codegen differs from manifest')
    raw_report = source.read('build-report.json')
    require(hashlib.sha256(raw_report).hexdigest() == digest(manifest['build_report']), 'report digest mismatch')
    report = json.loads(raw_report)
    keys, publication = build_entries(report, cache, backend=backend, target=resolved_target)
    if main_authority is not None:
        scheduling, = report['scheduler']
        require(scheduling['helper'] == tool_identity(runner()), 'scheduler runner differs from producer')
    def read(key, name):
        require(key in manifest['stamps'], 'native plan references a missing cache entry')
        return source.read(f'{key}/{name}')

    # V1 receivers unpacked just the manager's explicit decisions. Its normal
    # same-run consumer may still rebuild omitted entries. A producer seeding
    # a subsequent generation requires every pinned native candidate.
    if manifest['format'] == CLOSURE_FORMAT or main_authority is not None:
        candidates, codegen = native_candidates(report, cache, publication, read,
                                                backend=backend, target=resolved_target)
    else:
        candidates, codegen = set(), None
    if backend == 'mlf-ncg':
        require(validate_codegen(codegen, expected_target=resolved_target) == manifest_codegen,
                'mlf-ncg suite report codegen differs from manifest')
    extra = candidates.difference(keys)
    if manifest['format'] == CLOSURE_FORMAT:
        require(manifest['native_candidates'] == sorted(candidates) and
                manifest['supplemental_stamps'] == {k: manifest['stamps'][k] for k in extra} and
                bool(extra) == bool(manifest['main_source']), 'native closure differs from current build')
        if extra:
            validate_main_source(manifest['main_source'], backend=backend, target=resolved_target)
            if backend == 'mlf-ncg' and 'codegen' in manifest['main_source']:
                require(validate_codegen(manifest['main_source']['codegen'], expected_target=resolved_target)
                        == manifest_codegen,
                        'supplemental main source codegen differs from manifest')
        keys = sorted(set(keys) | candidates)
    else:
        require(not extra, 'incomplete v1 native closure')
    require(set(keys) == manifest['stamps'].keys(), 'cache entries differ from manager decisions')
    members = {'manifest.json', 'build-report.json'}
    parent = cache if main_authority is None else cache.parent
    parent.mkdir(exist_ok=True, parents=True)
    with tempfile.TemporaryDirectory(dir=parent) as tmp:
        stage = Path(tmp) / 'entries'
        stage.mkdir()
        for key in keys:
            directory = stage / key
            directory.mkdir()
            member = f'{key}/artifact.json'
            members.add(member)
            raw = source.read(member)
            require(hashlib.sha256(raw).hexdigest() == digest(manifest['stamps'][key]),
                    f'cache stamp digest mismatch: {key}')
            files = artifact_files(raw, key, publication)
            (directory / 'artifact.json').write_bytes(raw)
            for name, file_digest in files.items():
                member = f'{key}/{name}'
                members.add(member)
                target = directory / name
                target.parent.mkdir(parents=True, exist_ok=True)
                with source.open(member) as payload, target.open('xb') as output:
                    copy_verified(payload, output, file_digest, member)
                target.chmod(0o755 if name == 'program' else 0o644)
        names = source.namelist()
        require(len(names) == len(members) and members == set(names), 'unexpected or duplicate cache members')
        if main_authority is None:
            imported = publish_entries(stage, cache, keys)
        else:
            # Receipt and every candidate become visible together, before mlfpkg starts.
            receipt = dict(main_authority, entries=len(keys), program=publication['files']['program'],
                           build_report=manifest['build_report'])
            (stage / 'main-suite-restore.json').write_text(json.dumps(receipt) + '\n')
            require(not cache.exists(), 'main seed requires a fresh manager cache')
            stage.rename(cache)
            imported = len(keys)
    return dict(entries=len(keys), imported=imported, existing=len(keys)-imported,
                program=publication['files']['program'])


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(dest='operation', required=True)
    save = commands.add_parser('pack')
    save.add_argument('report', type=Path)
    save.add_argument('archive', type=Path)
    save.add_argument('--backend', choices=BACKENDS, default=None)
    save.add_argument('--target', default=None)
    load = commands.add_parser('restore')
    load.add_argument('archive', type=Path)
    load.add_argument('digest')
    load.add_argument('cache', type=Path)
    load.add_argument('--producer-attempt', help='attempt that uploaded the selected artifact (default: current)')
    load.add_argument('--backend', choices=BACKENDS, default=None)
    load.add_argument('--target', default=None)
    args = parser.parse_args()
    try:
        effective_backend = env_backend() if args.backend is None else normalize_backend(args.backend)
        if effective_backend == DEFAULT_BACKEND:
            require(args.target is None or args.target == '', 'llvm backend suite cache does not accept target')
        if args.operation == 'pack':
            result = pack(args.report, args.archive, backend=args.backend, target=args.target)
        else:
            result = restore(args.archive, args.digest, args.cache, args.producer_attempt,
                             backend=args.backend, target=args.target)
    except (OSError, ValueError, KeyError, TypeError, zipfile.BadZipFile) as exc:
        sys.exit(str(exc))
    print(json.dumps(result, sort_keys=True))


if __name__ == '__main__':
    main()
