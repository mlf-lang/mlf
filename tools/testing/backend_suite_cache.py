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


FORMAT = 'mlf-backend-suite-cache-v1'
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


def build_entries(report, cache):
    require(report.get('complete') is True and report.get('implementation') == 'MLF'
            and type(report.get('format')) is int and report['format'] == 1, 'incomplete manager build')
    require(report['cache_directory'] == str(cache), 'manager cache path differs')
    bin_dir = Path.cwd() / '.mlf-build/shared-ghc/bin'
    for name, command in [('manager', bin_dir / 'mlfpkg'), ('compiler', bin_dir / 'emlf'),
                          ('clang', 'clang'), ('pkg-config', 'pkg-config')]:
        actual = shutil.which(str(command))
        recorded = report['toolchain'][name]
        require(actual and str(Path(actual).resolve()) == recorded['path']
                and sha(recorded['path']) == digest(recorded['sha256']), f'{name} differs from producer')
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
    manifest = {'format': FORMAT, 'context': context(), 'build_report': hashlib.sha256(raw_report).hexdigest(),
                'stamps': {}}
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


def restore(archive, expected, cache, producer_attempt=None):
    require(sha(archive) == digest(expected), 'transport digest mismatch')
    cache = canonical(cache)
    with zipfile.ZipFile(archive) as source:
        manifest = json.loads(source.read('manifest.json'))
        require(manifest['format'] == FORMAT and manifest['context'] == context(producer_attempt),
                'producer context differs')
        raw_report = source.read('build-report.json')
        require(hashlib.sha256(raw_report).hexdigest() == digest(manifest['build_report']), 'report digest mismatch')
        keys, publication = build_entries(json.loads(raw_report), cache)
        require(set(keys) == manifest['stamps'].keys(), 'cache entries differ from manager decisions')
        members = {'manifest.json', 'build-report.json'}
        cache.mkdir(exist_ok=True, parents=True)
        with tempfile.TemporaryDirectory(dir=cache) as tmp:
            stage = Path(tmp)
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
            imported = publish_entries(stage, cache, keys)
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
