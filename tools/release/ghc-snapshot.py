#!/usr/bin/env python3
"""Transport CI producer files without depending on ZIP mode or symlink semantics."""
import argparse
from collections import deque
from decimal import Decimal
from functools import cache
import hashlib
import json
import os
import re
from pathlib import Path
import runpy
import shutil
import subprocess
import sys
import tarfile
import tempfile
import time
import tomllib
import zipfile
import zlib

ROOT = Path(__file__).resolve().parents[2]
SHARED = ROOT / '.mlf-build/shared-ghc'
CLEANUP = ROOT / '.mlf-build/ghc-install-cleanup.json'
INSTALL = runpy.run_path(str(ROOT / 'tools/release/cleanup-ghc-install.py'))


@cache
def backend_suite():
    sys.path.insert(0, str(ROOT / 'tools/testing'))
    import backend_suite_cache
    return backend_suite_cache


def digest(path):
    with path.open('rb') as source:
        return hashlib.file_digest(source, 'sha256').hexdigest()


def require(condition, message):
    if not condition:
        raise ValueError(message)


def identity(kind, level):
    result = {'format': 1, 'kind': kind, 'repository': os.environ['GITHUB_REPOSITORY'],
              'os': os.environ['RUNNER_OS'], 'arch': os.environ['RUNNER_ARCH'],
              'prefix': str(Path(os.environ['RUNNER_TEMP']) / 'ghc'),
              'bindist': INSTALL['SHA256'], 'cleanup': digest(ROOT / 'tools/release/cleanup-ghc-install.py'),
              'recipe': digest(ROOT / '.github/actions/shared-ghc-install/action.yml')}
    if kind != 'prefix':
        result.update(optimization=level, workspace=str(ROOT))
    if kind == 'shared':
        result.update(run=os.environ['GITHUB_RUN_ID'], sha=os.environ['GITHUB_SHA'])
    return result


def check_install(receipt, prefix):
    require(receipt['status'] == 'complete' and receipt['preserved_prefix'] == str(prefix)
            and receipt['archive_sha256_actual'] == INSTALL['SHA256']
            and receipt['installed_after'] == INSTALL['installed_check'](prefix),
            'installed GHC does not match the verified bindist installation')


def authenticate(level, *, transferred=False, compare_install=False):
    sys.path.insert(0, str(ROOT / 'tools/shared'))
    from test_direct import (authenticate_build, authenticate_build_products,
                             package_records_sha256, verify_consumer_ghc_install)
    if transferred:
        p = authenticate_build_products(SHARED / 'receipt.json', SHARED / 'bin', ROOT)
    else:
        p = authenticate_build(SHARED / 'receipt.json', SHARED / 'bin', ROOT, allow_transferred=False)
    require(p['optimization'] == level, 'unexpected producer optimization')
    install_evidence = {}
    if compare_install:
        from build import package_records
        verify_consumer_ghc_install(p, identity('shared', level)['prefix'])
        ghc = Path(p['ghc']['path'])
        info = subprocess.check_output([ghc, '--info'])
        info_sha = hashlib.sha256(info).hexdigest()
        require(info_sha == p['ghc_info_sha256'], 'consumer GHC settings differ')
        dump = subprocess.check_output([ghc.with_name('ghc-pkg'), 'dump', '--global', '--no-user-package-db'])
        require(package_records(dump) == package_records((SHARED / 'packages.txt').read_bytes()),
                'consumer GHC package database differs')
        install_evidence = {
            'consumer_ghc_info_sha256': info_sha,
            'consumer_package_database_records_sha256': package_records_sha256(dump),
        }
    inventory = {str(path.relative_to(SHARED)): digest(path)
                 for path in (SHARED / 'objects').rglob('*') if path.is_file()}
    require(inventory and inventory == p['object_inputs'], 'producer object inventory mismatch')
    return {'producer': p, 'object_inputs': inventory, **install_evidence}


def payload(kind):
    if kind == 'prefix':
        return Path(os.environ['RUNNER_TEMP']) / 'ghc'
    if kind == 'objects':
        return Path(os.environ['RUNNER_TEMP']) / 'prior-objects'
    return SHARED


def archive_path(kind):
    return Path(os.environ['RUNNER_TEMP']) / ('suite.zip' if kind == 'suite' else kind + '.tar.gz')


def pack(kind, level):
    source = payload(kind) if kind == 'prefix' else SHARED
    metadata = identity(kind, level)
    if kind == 'prefix':
        original = json.loads(CLEANUP.read_text())
        check_install(original, source)
        metadata['install'] = original
    else:
        authenticate(level)
    path = archive_path(kind)
    with tempfile.TemporaryDirectory(dir=path.parent) as tmp:
        header = Path(tmp) / 'snapshot.json'
        header.write_text(json.dumps(metadata))
        packed = Path(tmp) / 'payload.tar.gz'
        with tarfile.open(packed, 'w:gz', compresslevel=1) as tar:
            tar.add(header, arcname='snapshot.json', recursive=False)
            for child in sorted(source.rglob('*')):
                relative = child.relative_to(source)
                if kind == 'shared':
                    require(relative != Path('transfer-receipt.json'), 'unexpected transfer receipt in producer directory')
                if kind == 'objects' and relative.parts[0] not in ('receipt.json', 'packages.txt', 'objects'):
                    continue
                info = tar.gettarinfo(str(child), 'files/' + str(relative))
                info.pax_headers['mtime'] = str(Decimal(child.lstat().st_mtime_ns).scaleb(-9))
                if info.islnk():
                    info.type, info.size, info.linkname = tarfile.REGTYPE, child.stat().st_size, ''
                if info.issym():
                    require(kind == 'prefix', 'unexpected producer symlink')
                    target = child.resolve(strict=True)
                    require(target.is_relative_to(source), 'external installed symlink')
                    if Path(info.linkname).is_absolute():
                        info.linkname = os.path.relpath(target, child.parent)
                require(info.isfile() or info.isdir() or info.issym(), 'unsupported archive member')
                if info.isfile():
                    with child.open('rb') as data:
                        tar.addfile(info, data)
                else:
                    tar.addfile(info)
        os.replace(packed, path)
    with open(os.environ['GITHUB_OUTPUT'], 'a') as outputs:
        print(f'{kind}_digest={digest(path)}', file=outputs)
    print(f'{kind}: {path.stat().st_size} compressed bytes')


def unpack(kind, level, path, expected, *, check_installed=False):
    require(isinstance(expected, str) and re.fullmatch(r'[0-9a-f]{64}', expected)
            and digest(path) == expected, 'transport digest mismatch')
    dest = payload(kind)
    dest.parent.mkdir(parents=True, exist_ok=True)
    require(not os.path.lexists(dest), 'restore destination already exists')
    with tempfile.TemporaryDirectory(dir=dest.parent) as tmp:
        stage = Path(tmp) / 'files'
        stage.mkdir()
        links = {}
        timestamps = []
        directory_modes = []
        seen = set()
        meta = None
        with tarfile.open(path, 'r|gz') as tar:
            for item in tar:
                require(item.name not in seen, 'duplicate archive member')
                seen.add(item.name)
                if item.name == 'snapshot.json':
                    require(item.isfile() and item.size < 4*1024**2, 'invalid snapshot identity')
                    meta = json.load(tar.extractfile(item))
                    continue
                relative = Path(item.name)
                require(relative.parts[:1] == ('files',) and len(relative.parts) > 1
                        and '..' not in relative.parts and str(relative) == item.name, 'invalid archive path')
                if kind == 'shared':
                    require(relative != Path('files/transfer-receipt.json'), 'forged transfer receipt in archive')
                out = Path(tmp) / relative
                out.parent.mkdir(parents=True, exist_ok=True)
                timestamp = int(Decimal(str(item.pax_headers.get('mtime', item.mtime))).scaleb(9))
                timestamps.append((out, timestamp))
                if item.isdir():
                    out.mkdir(exist_ok=True)
                    directory_modes.append((out, item.mode & 0o777))
                elif item.isfile():
                    with out.open('xb') as stream:
                        shutil.copyfileobj(tar.extractfile(item), stream)
                    out.chmod(item.mode & 0o777)
                else:
                    require(kind == 'prefix' and item.issym() and not Path(item.linkname).is_absolute(),
                            'unexpected archive link or special file')
                    links[out] = item.linkname
        for link, target in links.items():
            link.symlink_to(target)
        for link in links:
            require(link.resolve(strict=True).is_relative_to(stage), 'external archive symlink')
        # GHC checks package.cache against its database directory's mtime.
        # Restore directory times after all entries and links have been created.
        for out, timestamp in reversed(timestamps):
            os.utime(out, ns=(timestamp, timestamp), follow_symlinks=False)
        for directory, mode in reversed(directory_modes):
            directory.chmod(mode)
        require(isinstance(meta, dict), 'missing snapshot identity')
        original = meta.pop('install') if kind == 'prefix' else None
        require(meta == identity(kind, level), 'snapshot producer/context mismatch')
        stage.rename(dest)
        try:
            if kind == 'prefix':
                check_install(original, dest)
                CLEANUP.parent.mkdir(exist_ok=True)
                CLEANUP.write_text(json.dumps(original, indent=2) + '\n')
            if kind == 'shared':
                verified = authenticate(level, transferred=True, compare_install=check_installed)
                if isinstance(verified, dict) and 'producer' in verified:
                    transfer = {
                        'format': 1,
                        'kind': 'shared',
                        'optimization': level,
                        'archive_sha256': expected,
                        'identity': meta,
                        'snapshot_tool_sha256': digest(ROOT / 'tools/release/ghc-snapshot.py'),
                        'receipt_sha256': digest(SHARED / 'receipt.json'),
                        'outputs': {name: entry['sha256'] for name, entry in verified['producer']['outputs'].items()},
                        'object_inputs': verified['object_inputs'],
                        'check_installed': bool(check_installed),
                    }
                    if check_installed:
                        transfer['consumer_ghc_info_sha256'] = verified['consumer_ghc_info_sha256']
                        transfer['consumer_package_database_records_sha256'] = verified['consumer_package_database_records_sha256']
                    transfer_path = SHARED / 'transfer-receipt.json'
                    tmp_transfer = SHARED / 'transfer-receipt.json.new'
                    tmp_transfer.write_text(json.dumps(transfer, indent=2, sort_keys=True) + '\n')
                    tmp_transfer.replace(transfer_path)
        except BaseException:
            dest.rename(stage)
            raise


def api(route):
    return json.loads(subprocess.check_output(['gh', 'api', '--hostname', 'github.com', route], timeout=45))


def download(route, output):
    command = ['gh', 'api', '--hostname', 'github.com', route]
    # Newer gh versions can sanitize binary stdout, even when redirected.
    if '--allow-escape-sequences' in subprocess.check_output(['gh', 'api', '--help'], text=True, timeout=15):
        command.insert(2, '--allow-escape-sequences')
    subprocess.run(command, stdout=output, timeout=45, check=True)


def resolve_suite_backend(kind, backend=None, target=None):
    if target == '':
        target = None
    if kind != 'suite':
        require(backend in (None, '', 'llvm') and target is None,
                'backend and target apply only to suite cache')
        return 'llvm', None
    suite = backend_suite()
    backend = suite.env_backend() if backend is None else suite.normalize_backend(backend)
    target = suite.normalize_target(target)
    if backend == 'llvm':
        require(target is None, 'llvm suite cache does not accept target')
        return 'llvm', None
    return 'mlf-ncg', target or suite.default_mlf_ncg_target(os.environ['RUNNER_OS'], os.environ['RUNNER_ARCH'])


def variant(kind, level, *, backend=None, target=None):
    backend, resolved_target = resolve_suite_backend(kind, backend, target)
    if kind == 'suite':
        require(level in ('0', '2'), 'backend suite requires O0 or O2')
        if backend == 'llvm':
            return 'suite'
        return f'suite-{backend}-{resolved_target}'
    require(kind in ('objects', 'prefix'), 'unsupported cross-run cache')
    return 'prefix' if kind == 'prefix' else 'objects-O' + level


def producer(kind, level, *, backend=None, target=None):
    variant(kind, level, backend=backend, target=target)
    if kind == 'suite':
        return 'backends-suite', 'Prepare shared backend suite'
    name = variant(kind, level)
    if name == 'objects-O0':
        return 'ghc-o0', 'Prepare shared GHC O0'
    return 'ghc-o2', 'Prepare shared GHC O2'


def completed_producer(base, run, kind, level, *, backend=None, target=None):
    route = f"{base}/runs/{run['id']}/attempts/{run['run_attempt']}/jobs?per_page=100"
    listing = api(route)
    jobs = list(listing['jobs'])
    total = listing['total_count']
    for page in range(2, (total + 99) // 100 + 1):
        jobs.extend(api(f'{route}&page={page}')['jobs'])
    matches = [job for job in jobs if job['name'] == producer(kind, level, backend=backend, target=target)[1]]
    require(len(jobs) == total and len(matches) == 1, 'missing unique producer job')
    job = matches[0]
    require(job['run_id'] == run['id'] and job['run_attempt'] == run['run_attempt']
            and job['head_sha'] == run['head_sha'] and job['head_branch'] == 'main'
            and job['status'] == 'completed' and job['conclusion'] == 'success',
            'cache producer job did not succeed on this main attempt')
    return job


def verify_job_upload(log, artifact):
    # The artifact REST record identifies a run. The pinned upload action also
    # writes its ZIP digest, finalized name and immutable ID to the issuing job.
    expected = [
        'SHA256 digest of uploaded artifact zip is ' + artifact['digest'].removeprefix('sha256:'),
        'Finalizing artifact upload',
        f"Artifact {artifact['name']}.zip successfully finalized. Artifact ID {artifact['id']}",
    ]
    recent = deque(maxlen=len(expected))
    matches = 0
    with log.open(encoding='utf-8-sig', errors='replace') as stream:
        for line in stream:
            recent.append(line.partition(' ')[2].rstrip('\r\n'))
            if recent[-1] == expected[-1] and list(recent) == expected:
                matches += 1
    require(matches == 1, 'cache authority does not match this producer job upload')


def module_key():
    manifest = tomllib.loads((ROOT / 'shared-sources.toml').read_text(encoding='utf-8'))
    names = {'shared-sources.toml', 'mlf-shared.cabal', 'cabal.project',
             *(row['path'] for row in manifest['modules']), *manifest['host_only']}
    content = hashlib.sha256()
    for name in sorted(names):
        path = ROOT / name
        require(path == path.resolve(strict=True) and path.is_relative_to(ROOT), 'invalid cache input path')
        content.update(json.dumps([name, digest(path)]).encode() + b'\n')
    return content.hexdigest()


def cache_family(kind, level, *, backend=None, target=None):
    backend, resolved_target = resolve_suite_backend(kind, backend, target)
    if kind == 'suite':
        suite = backend_suite()
        fields = suite.context(backend=backend, target=resolved_target)
        for name in ('GITHUB_SHA', 'GITHUB_RUN_ID', 'GITHUB_RUN_ATTEMPT'):
            del fields[name]
        commands = dict(suite.tool_commands(), runner=suite.runner())
        fields['format'] = suite.FORMAT if backend == 'llvm' else suite.CLOSURE_FORMAT
        fields['optimization'] = level
        fields['tools'] = {name: suite.tool_identity(command) for name, command in commands.items()}
        fingerprint = hashlib.sha256(json.dumps(fields, sort_keys=True).encode()).hexdigest()
        if backend == 'llvm':
            return f'mlf-backends-suite-v1-{fingerprint}-'
        return f'mlf-backends-suite-v1-mlf-ncg-{resolved_target}-{fingerprint}-'
    fields = identity(kind, level)
    if kind == 'objects':
        fields['builder'] = digest(ROOT / 'tools/shared/build.py')
    fingerprint = hashlib.sha256(json.dumps(fields, sort_keys=True).encode()).hexdigest()
    return f'mlf-ghc-v2-{variant(kind, level)}-{fingerprint}-'


def cache_keys(kind, level, *, backend=None, target=None):
    family = cache_family(kind, level, backend=backend, target=target)
    if kind == 'suite':
        source_id = os.environ['GITHUB_SHA']
        require(re.fullmatch('[0-9a-f]{40}', source_id), 'invalid source SHA')
    else:
        source_id = module_key() if kind == 'objects' else 'bindist'
    source = family + source_id + '-'
    return family, source, source + os.environ['GITHUB_RUN_ID'] + '-' + os.environ['GITHUB_RUN_ATTEMPT']


def restore_receipt(kind):
    return ROOT / '.mlf-build' / ('ghc-cache-restore-' + kind + '.json')


def needs_save(kind, source):
    if kind == 'suite':
        return True  # Each issuing main run packs its own new manager report.
    hit = restore_receipt(kind)
    if not hit.is_file():
        return True
    if kind == 'prefix':
        return False
    cache = json.loads((SHARED / 'receipt.json').read_text()).get('object_cache', {})
    return not (json.loads(hit.read_text())['key'].startswith(source)
                and cache.get('status') == 'reused' and cache.get('recompiled') == [])


def verify_authority(kind, level, *, backend=None, target=None):
    # A cache in the pull request merge-ref scope can shadow a main cache.
    # Authenticate its bytes against the successful main producer, independently
    # of anything inside the restored path. Match the digest receipt to the
    # upload in the exact producer job before opening the cache.
    backend, resolved_target = resolve_suite_backend(kind, backend, target)
    key = os.environ['MATCHED_KEY']
    source = r'[0-9a-f]{40}' if kind == 'suite' else r'[a-z0-9]+'
    match = re.fullmatch(
        re.escape(cache_family(kind, level, backend=backend, target=resolved_target)) + source + r'-([1-9][0-9]*)-([1-9][0-9]*)',
        key,
    )
    require(match, 'unknown cache key')
    run_id, attempt = match.groups()
    repo = os.environ['GITHUB_REPOSITORY']
    base = f'repos/{repo}/actions'
    run = api(f'{base}/runs/{run_id}/attempts/{attempt}')
    require(str(run['id']) == run_id and str(run['run_attempt']) == attempt and
            run['event'] == 'push' and run['head_branch'] == 'main'
            and run['path'] == '.github/workflows/ci.yml'
            and run['repository']['full_name'] == run['head_repository']['full_name'] == repo,
            'cache producer is not main push CI')
    name = f'ghc-authority-{variant(kind, level, backend=backend, target=resolved_target)}-{attempt}'
    matches = [a for a in api(f'{base}/runs/{run_id}/artifacts?name={name}')['artifacts']
               if a['name'] == name and not a['expired']]
    require(len(matches) == 1, 'missing unique cache authority')
    artifact = matches[0]
    origin = artifact['workflow_run']
    require(origin['id'] == run['id'] and origin['head_sha'] == run['head_sha']
            and origin['repository_id'] == origin['head_repository_id'] == run['repository']['id']
            and run['head_repository']['id'] == run['repository']['id'], 'authority origin mismatch')
    job = completed_producer(base, run, kind, level, backend=backend, target=resolved_target)
    with tempfile.TemporaryDirectory(dir=os.environ['RUNNER_TEMP']) as tmp:
        log = Path(tmp) / 'publisher.log'
        with log.open('wb') as stream:
            download(f"{base}/jobs/{int(job['id'])}/logs", stream)
        verify_job_upload(log, artifact)
        zip_path = Path(tmp) / 'authority.zip'
        with zip_path.open('wb') as stream:
            download(f"{base}/artifacts/{int(artifact['id'])}/zip", stream)
        require('sha256:' + digest(zip_path) == artifact['digest'], 'authority artifact digest mismatch')
        with zipfile.ZipFile(zip_path) as outer:
            member = kind + '-authority.json'
            require(outer.namelist() == [member] and outer.getinfo(member).file_size < 4096,
                    'unexpected authority contents')
            record = json.loads(outer.read(member))
    require(record['key'] == key and record['sha'] == run['head_sha']
            and record['job'] == producer(kind, level, backend=backend, target=resolved_target)[0],
            'cache origin mismatch')
    receipt = dict(record, run_id=run_id, attempt=attempt, authority=artifact['id'], job_id=job['id'])
    if kind == 'suite':
        require(key.endswith(f"-{run['head_sha']}-{run_id}-{attempt}"), 'suite key source differs')
        if backend == 'llvm':
            require(record.get('backend', 'llvm') == 'llvm' and 'target' not in record and 'codegen' not in record,
                    'unexpected mlf-ncg fields in llvm suite authority')
        else:
            suite = backend_suite()
            require(record.get('backend') == 'mlf-ncg' and record.get('target') == resolved_target,
                    'mlf-ncg suite authority backend or target mismatch')
            suite.validate_codegen(record.get('codegen'), expected_target=resolved_target)
        receipt['authority_digest'] = artifact['digest']
    return receipt


def restore_prior(kind, level, *, backend=None, target=None):
    backend, resolved_target = resolve_suite_backend(kind, backend, target)
    record = verify_authority(kind, level, backend=backend, target=resolved_target)
    path = archive_path(kind)
    require(path.is_file() and not path.is_symlink(), 'missing regular cache payload')
    if kind == 'suite':
        result = backend_suite().restore(path, record['digest'], ROOT / '.mlf-build/cache',
                                         main_authority=record, backend=backend, target=resolved_target)
        print(json.dumps(dict(result, **record), sort_keys=True))
        return True
    hit = restore_receipt(kind)
    hit.parent.mkdir(exist_ok=True)
    with tempfile.NamedTemporaryFile(mode='w', dir=hit.parent, delete=False) as pending:
        pending.write(json.dumps(record) + '\n')
    marker = Path(pending.name)
    try:
        unpack(kind, level, path, record['digest'])
        try:
            os.replace(marker, hit)
        except OSError:
            shutil.rmtree(payload(kind))  # Only the destination this call just installed.
            if kind == 'prefix':
                CLEANUP.unlink(missing_ok=True)
            raise
    finally:
        marker.unlink(missing_ok=True)
    try:
        path.unlink()  # The verified extracted files and authority receipt suffice.
    except OSError as exc:
        print(f'Could not remove consumed cache archive: {exc}')
    print(f'Restored {kind} from main job {record["job_id"]}, run {record["run_id"]}/{record["attempt"]}, '
          f'{record["sha"]}, {record["key"]}')
    return True


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('action', choices=['pack', 'unpack', 'restore', 'keys', 'authorize'])
    parser.add_argument('kind', choices=['prefix', 'objects', 'shared', 'suite'])
    parser.add_argument('level', choices=['0', '2'])
    parser.add_argument('--check-installed', action='store_true', help='also authenticate the consumer SDK')
    parser.add_argument('--backend', choices=('llvm', 'mlf-ncg'), default=None)
    parser.add_argument('--target', default=None)
    args = parser.parse_args()
    started = time.monotonic()
    if args.kind != 'suite':
        require(args.backend in (None, 'llvm') and (args.target is None or args.target == ''),
                'backend and target apply only to suite cache')
    else:
        effective_backend = backend_suite().env_backend() if args.backend is None else args.backend
        if effective_backend == 'llvm':
            require(args.target is None or args.target == '', 'llvm suite cache does not accept target')
    if args.target:
        backend_suite().normalize_target(args.target)
    if args.kind == 'suite':
        require(args.level in ('0', '2') and args.action in ('restore', 'keys', 'authorize'),
                'use the current manager report and backend_suite_cache.py to pack the suite')
    if args.action == 'keys':
        try:
            family, source, key = cache_keys(args.kind, args.level, backend=args.backend, target=args.target)
        except (OSError, ValueError, KeyError, TypeError) as exc:
            if os.environ['OPERATION'] != 'restore':
                raise
            print(f'Cannot select optional {args.kind} cache: {exc}')
            return  # The normal builder reports missing or invalid sources.
        save = os.environ['OPERATION'] == 'save' and needs_save(args.kind, source)
        with open(os.environ['GITHUB_OUTPUT'], 'a') as outputs:
            for label, value in [('save', str(save).lower()), ('family', family), ('source', source), ('key', key),
                                 ('variant', variant(args.kind, args.level, backend=args.backend, target=args.target))]:
                print(f'{label}={value}', file=outputs)
    elif args.action == 'authorize':
        require(os.environ['GITHUB_EVENT_NAME'] == 'push' and os.environ['GITHUB_REF'] == 'refs/heads/main',
                'only main push CI may issue cache authority')
        logical_job = producer(args.kind, args.level, backend=args.backend, target=args.target)[0]
        require(os.environ['GITHUB_JOB'] == logical_job, 'unexpected cache publisher')
        key = os.environ['CACHE_KEY']
        path = archive_path(args.kind)
        seal = digest(path)
        record = {'sha': os.environ['GITHUB_SHA'], 'key': key, 'digest': seal, 'job': logical_job}
        if args.kind == 'suite':
            backend, resolved_target = resolve_suite_backend(args.kind, args.backend, args.target)
            repo = os.environ['GITHUB_REPOSITORY']
            require(os.environ['GITHUB_WORKFLOW_REF'] == f'{repo}/.github/workflows/ci.yml@refs/heads/main',
                    'only main CI may issue suite authority')
            require(key == cache_keys('suite', args.level, backend=backend, target=resolved_target)[2]
                    and seal == os.environ['EXPECTED_SHA256'],
                    'suite candidate differs from current run key or packed digest')
            with zipfile.ZipFile(path) as archive:
                manifest = json.loads(archive.read('manifest.json'))
            suite = backend_suite()
            if backend == 'llvm':
                require(manifest['format'] in (suite.FORMAT, suite.CLOSURE_FORMAT)
                        and manifest['context'] == suite.context()
                        and manifest.get('backend', 'llvm') == 'llvm'
                        and 'target' not in manifest and 'codegen' not in manifest,
                        'suite candidate was not issued by this run')
            else:
                require(manifest['format'] == suite.CLOSURE_FORMAT
                        and manifest['context'] == suite.context(backend='mlf-ncg', target=resolved_target),
                        'suite candidate was not issued by this run')
                require(manifest.get('backend') == 'mlf-ncg' and manifest.get('target') == resolved_target,
                        'suite candidate backend or target differs')
                codegen = suite.validate_codegen(manifest.get('codegen'), expected_target=resolved_target)
                record['backend'] = 'mlf-ncg'
                record['target'] = resolved_target
                record['codegen'] = codegen
        (path.parent / (args.kind + '-authority.json')).write_text(json.dumps(record) + '\n')
    elif args.action == 'pack':
        pack(args.kind, args.level)
    elif args.action == 'unpack':
        unpack(args.kind, args.level, archive_path(args.kind), os.environ['EXPECTED_SHA256'],
               check_installed=args.check_installed)
    else:
        require(args.kind in ('prefix','objects','suite'), 'shared executables must come from this run')
        try:
            hit = restore_prior(args.kind, args.level, backend=args.backend, target=args.target)
        except (OSError, ValueError, KeyError, TypeError, AttributeError, RuntimeError, EOFError,
                subprocess.SubprocessError, tarfile.TarError, zipfile.BadZipFile, zlib.error) as exc:
            print(f'Optional {args.kind} cache unavailable: {exc}')
            hit = False
        with open(os.environ['GITHUB_OUTPUT'], 'a') as outputs:
            print('hit=' + str(hit).lower(), file=outputs)
    if args.action in ('pack', 'unpack', 'restore'):
        print(f'{args.kind} {args.action} completed in {time.monotonic() - started:.3f}s')


if __name__ == '__main__':
    main()
