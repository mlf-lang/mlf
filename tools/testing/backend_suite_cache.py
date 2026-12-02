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

from driver_cache import canonical, digest, regular, require, sha


FORMAT = 'mlf-backend-suite-cache-v1'  # Existing archives and the Actions cache family.
CLOSURE_FORMAT = 'mlf-backend-suite-cache-v2'
RUN_FIELDS = ('GITHUB_REPOSITORY', 'GITHUB_SHA', 'GITHUB_RUN_ID', 'GITHUB_RUN_ATTEMPT',
              'RUNNER_OS', 'RUNNER_ARCH', 'ImageVersion')


def context(producer_attempt=None):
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
    return dict(values, workspace=str(workspace))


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


def build_entries(report, cache):
    require(report.get('complete') is True and report.get('implementation') == 'MLF'
            and type(report.get('format')) is int and report['format'] == 1, 'incomplete manager build')
    require(report['cache_directory'] == str(cache), 'manager cache path differs')
    for name, command in tool_commands().items():
        actual = tool_identity(command)
        recorded = report['toolchain'][name]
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


def native_candidates(report, cache, publication, read):
    """Recover the pinned native choices used by this invocation's emitted and published program."""
    direct = {row['key'] for row in report['builds']}
    pub = publication['key']
    stamp = json.loads(read(pub, 'artifact.json'))
    require(stamp['files'] == publication['files'], 'publication stamp differs')
    if 'native-dependencies.json' not in publication['files']:
        require('native-dependencies' not in stamp['inputs']
                and not any('native-dependencies.json' in json.loads(read(r['key'], 'artifact.json'))['files']
                            for r in report['builds'] if r['kind'] == 'LLVM emission'),
                'missing published native inventory')
        return set()

    def document(key, files, name):
        raw = read(key, name)
        require(hashlib.sha256(raw).hexdigest() == digest(files[name]), f'native pin file differs: {key}/{name}')
        return json.loads(raw)

    inputs = stamp['inputs']
    files = publication['files']
    require(inputs['native-dependencies'] == files['native-dependencies.json'], 'published inventory differs')
    root = cache_key(inputs['crate-path'], cache)
    require(root in direct, 'published checked root missing from current decisions')
    checked_root = json.loads(read(root, 'artifact.json'))
    for field, name in [('metadata','unit.mlfci'), ('object','unit.mlfco')]:
        require(inputs[field] == files[name] == checked_root['files'][name], 'published checked root differs')
    emitted, = [r['key'] for r in report['builds'] if r['kind'] == 'LLVM emission']
    emission = json.loads(read(emitted, 'artifact.json'))
    require(all(emission['inputs'][k] == inputs[k] for k in ('crate-path','metadata','object'))
            and all(emission['files'][k] == files[k] for k in ('program.ll','native-dependencies.json')),
            'emission differs from published suite')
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
        detail = document(key, native['files'], 'native.json')
        require(detail['format'] == 'MLF-NATIVE-ARTIFACT-1' and detail['status'] == 'eligible'
                and detail['identity'] == identity and detail['crate_id'] == name and detail['inputs'] == native['inputs']
                and detail['sha256'] == row['sha256'] and detail['contract_sha256'] == row['contract_sha256'],
                'native crate receipt differs')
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
    return keys


def validate_main_source(origin):
    require(isinstance(origin, dict) and origin['job'] == 'backends-suite'
            and type(origin['authority']) is int and origin['authority'] > 0
            and type(origin['job_id']) is int and origin['job_id'] > 0
            and re.fullmatch('[0-9a-f]{40}', origin['sha'])
            and all(re.fullmatch('[1-9][0-9]*', origin[k]) for k in ('run_id','attempt'))
            and origin['key'].endswith(f"-{origin['sha']}-{origin['run_id']}-{origin['attempt']}")
            and origin['authority_digest'].startswith('sha256:'), 'invalid supplemental main source')
    digest(origin['authority_digest'][7:])
    digest(origin['digest'])


def authorized_stamps(cache, supplemental):
    if not supplemental:
        return {}, None
    receipt = json.loads(regular(cache/'main-suite-restore.json').read_bytes())
    origin = {k: receipt[k] for k in ('sha','run_id','attempt','job_id','authority','authority_digest','digest','key','job')}
    validate_main_source(origin)
    source = regular(Path(os.environ['RUNNER_TEMP']) / 'suite.zip')
    with source.open('rb') as stream:
        require(hashlib.file_digest(stream, 'sha256').hexdigest() == digest(origin['digest']),
                'prior main archive differs from restore receipt')
        stream.seek(0)
        with zipfile.ZipFile(stream) as archive:
            manifest = json.loads(archive.read('manifest.json'))
    expected = context()
    expected.update(GITHUB_SHA=origin['sha'], GITHUB_RUN_ID=origin['run_id'], GITHUB_RUN_ATTEMPT=origin['attempt'])
    require(manifest['format'] in (FORMAT,CLOSURE_FORMAT) and manifest['context'] == expected,
            'prior main archive context differs')
    return {k:digest(manifest['stamps'][k]) for k in supplemental}, origin


def copy_verified(source, target, expected, member):
    hasher = hashlib.sha256()
    while block := source.read(1024 * 1024):
        hasher.update(block)
        target.write(block)
    require(hasher.hexdigest() == expected, f'cache file digest mismatch: {member}')


def pack(report_path, archive):
    raw_report = regular(report_path).read_bytes()
    report = json.loads(raw_report)
    cache = canonical(report['cache_directory'])
    keys, publication = build_entries(report, cache)
    require(sha(report_path.parent / 'bin/backends') == publication['files']['program'],
            'published backends digest mismatch')
    proof_stamps = {}

    def read(key, name):
        raw = regular(cache / key / name).read_bytes()
        if name == 'artifact.json':
            seal = hashlib.sha256(raw).hexdigest()
            require(proof_stamps.setdefault(key, seal) == seal, 'native proof stamp changed during packing')
        return raw

    candidates = native_candidates(report, cache, publication, read)
    prior, origin = authorized_stamps(cache, candidates.difference(keys))
    keys = sorted(set(keys) | candidates)
    manifest = {'format': CLOSURE_FORMAT, 'context': context(), 'build_report': hashlib.sha256(raw_report).hexdigest(),
                'stamps': {}, 'native_candidates': sorted(candidates), 'supplemental_stamps': prior, 'main_source': origin}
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


def restore(archive, expected, cache, producer_attempt=None, *, main_authority=None):
    cache = canonical(cache)
    origin = context(producer_attempt)
    if main_authority is not None:
        # Only the external main-job authority verifier supplies this identity.
        origin.update(GITHUB_SHA=main_authority['sha'], GITHUB_RUN_ID=main_authority['run_id'],
                      GITHUB_RUN_ATTEMPT=main_authority['attempt'])
        require(not cache.exists(), 'main seed requires a fresh manager cache')
    with regular(archive).open('rb') as stream:
        require(hashlib.file_digest(stream, 'sha256').hexdigest() == digest(expected), 'transport digest mismatch')
        stream.seek(0)
        with zipfile.ZipFile(stream) as source:
            return restore_entries(source, cache, origin, main_authority)


def restore_entries(source, cache, origin, main_authority):
    manifest = json.loads(source.read('manifest.json'))
    require(manifest['format'] in (FORMAT,CLOSURE_FORMAT) and manifest['context'] == origin, 'producer context differs')
    raw_report = source.read('build-report.json')
    require(hashlib.sha256(raw_report).hexdigest() == digest(manifest['build_report']), 'report digest mismatch')
    report = json.loads(raw_report)
    keys, publication = build_entries(report, cache)
    if main_authority is not None:
        scheduling, = report['scheduler']
        require(scheduling['helper'] == tool_identity(runner()), 'scheduler runner differs from producer')
    def read(key, name):
        require(key in manifest['stamps'], 'native plan references a missing cache entry')
        return source.read(f'{key}/{name}')

    # V1 receivers unpacked just the manager's explicit decisions. Its normal
    # same-run consumer may still rebuild omitted entries. A producer seeding
    # a subsequent generation requires every pinned native candidate.
    candidates = (native_candidates(report, cache, publication, read)
                  if manifest['format'] == CLOSURE_FORMAT or main_authority is not None else set())
    extra = candidates.difference(keys)
    if manifest['format'] == CLOSURE_FORMAT:
        require(manifest['native_candidates'] == sorted(candidates) and
                manifest['supplemental_stamps'] == {k: manifest['stamps'][k] for k in extra} and
                bool(extra) == bool(manifest['main_source']), 'native closure differs from current build')
        if extra:
            validate_main_source(manifest['main_source'])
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
    load = commands.add_parser('restore')
    load.add_argument('archive', type=Path)
    load.add_argument('digest')
    load.add_argument('cache', type=Path)
    load.add_argument('--producer-attempt', help='attempt that uploaded the selected artifact (default: current)')
    args = parser.parse_args()
    try:
        if args.operation == 'pack':
            result = pack(args.report, args.archive)
        else:
            result = restore(args.archive, args.digest, args.cache, args.producer_attempt)
    except (OSError, ValueError, KeyError, TypeError, zipfile.BadZipFile) as exc:
        sys.exit(str(exc))
    print(json.dumps(result, sort_keys=True))


if __name__ == '__main__':
    main()
