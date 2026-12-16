"""Test checkpoint transport using small, local control inputs, without releasing a candidate."""
from copy import deepcopy
import hashlib
import io
import json
import os
from pathlib import Path
import runpy
import shlex
import shutil
import subprocess
import sys
import tarfile
import tempfile
import unittest
from unittest import mock


ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / 'tools/release/bootstrap-checkpoint.py'
BUDGET = 5_500_000_000
CASES = ['bootstrap/macos/' + phase for phase in (
    'seed-toolchain', 'native-bridge', 'fresh-candidate', 'native-helper', 'resource-budget')]
GIT = ['git', '-c', 'user.name=Checkpoint Test', '-c', 'user.email=fixture@example.invalid',
       '-c', 'commit.gpgsign=false']


def write(path, value, executable=False):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(value)
    if executable:
        path.chmod(0o755)
    return path


def save(path, value):
    return write(path, json.dumps(value, indent=2) + '\n')


def identify(path):
    return {'path': str(path), 'sha256': hashlib.sha256(path.read_bytes()).hexdigest()}


def case_events(cases):
    return [event for name in cases for event in (
        {'start': name}, {'id': name, 'status': 'pass', 'observed_exit': 0})]


def events(path, rows):
    return write(path, ''.join(json.dumps(row) + '\n' for row in rows))


def measure(build, kind, argv, cwd, start, end):
    argv = list(map(str, argv))
    sample = build / 'timing/commands' / (kind + '.fixture')
    command = {'kind': kind, 'cwd': str(cwd), 'started_utc': '2026-01-01T00:00:' + start + 'Z',
               'phase': kind if kind != 'clang' else 'clang-query', 'argv': argv}
    save(sample / 'command.json', command)
    raw = {'wall_seconds': 1.0, 'user_seconds': 0.1, 'system_seconds': 0.2, 'peak_rss_bytes': 1024}
    row = dict(command, **raw, complete=True, exit_code=0, finished_utc='2026-01-01T00:00:' + end + 'Z')
    save(sample / 'result.json', row)
    write(sample / 'time.txt', 'real 1.00\nuser 0.10\nsys 0.20\n 1024 maximum resident set size\n')
    with (build / 'timing/events.log').open('a') as log:
        log.write(f"START {command['started_utc']} {kind} {json.dumps(argv)}\n")
        log.write(f'END {kind} 0 {json.dumps(dict(raw, argv=argv))}\n')
    return row


class CheckpointTests(unittest.TestCase):
    def setUp(self):
        work = tempfile.TemporaryDirectory(prefix='mlf-checkpoint-test-')
        self.addCleanup(work.cleanup)
        self.base = Path(work.name).resolve()
        self.repo = self.base / 'source'
        self.repo.mkdir()
        self.build = self.repo / '.mlf-build/bootstrap-stage1'
        self.transfer = self.base / 'transfer'
        self.destination = self.base / 'restored'
        self.env = {k: v for k, v in os.environ.items() if not k.startswith(('GITHUB_', 'MLF_', 'GC_'))}
        self.env.update(GITHUB_REPOSITORY='fixture/mlf', GITHUB_RUN_ID='1234', GITHUB_RUN_ATTEMPT='2',
                        GITHUB_WORKSPACE=str(self.repo), GC_FREE_SPACE_DIVISOR='1',
                        PATH=str(self.base / 'bin') + os.pathsep + self.env['PATH'])
        self.git('init', '-q')
        write(self.repo / '.gitignore', '.mlf-build/\n')
        self.suite = 'bootstrap-macos-native'
        self.spec = {'kind': 'events', 'command': ['bash', 'tools/release/timed-bootstrap.sh'], 'ids': CASES}
        save(self.repo / 'tools/release/test-suites.json', {self.suite: self.spec})
        self.git('add', '.')
        self.git('commit', '-qm', 'checkpoint test fixture')
        self.head = self.git('rev-parse', 'HEAD')
        self.env['GITHUB_SHA'] = self.head

    def git(self, *args):
        return subprocess.check_output([*GIT, *args], cwd=self.repo, env=self.env, text=True).strip()

    def checkpoint(self, action, stage, build=None, *, error=False, **env):
        child = subprocess.run([sys.executable, '-B', SCRIPT, action, stage, build or self.build, self.transfer],
                               cwd=self.repo, env={**self.env, **env}, text=True, capture_output=True, timeout=30)
        if error:
            self.assertNotEqual(child.returncode, 0, child.stdout)
        else:
            self.assertEqual(child.returncode, 0, child.stderr)
        return child

    def bridge(self):
        seed, manager = self.build / 'current-seed', self.build / 'manager-bootstrap'
        # The producer and consumer enforce the native bridge separately. These bytes
        # exercise only the transport boundary; none are compiler qualification evidence.
        for directory, names in [(seed, ('emlf', 'mlfpkg', 'mlf-build-runner')),
                                 (manager, ('mlfpkg', 'mlf-build-runner'))]:
            for name in names:
                write(directory / 'bin' / name, 'fixture tool ' + name + '\n', True)
            save(directory / 'bootstrap.json', {'complete': True, 'source': self.head})
            save(directory / 'build-report.json', {'complete': True})
        save(seed / 'stage0/receipt.json', {'complete': True, 'producer_host': 'GHC'})
        save(self.build / 'timing/context.json', {'commit': self.head, 'memory_budget_bytes': BUDGET})
        write(self.build / 'timing/host.txt', 'test producer\n')
        measure(self.build, 'manager-bootstrap', [self.repo / 'tools/release/bootstrap-manager.sh', manager],
                self.repo, '01', '09')
        events(self.build / 'bridge.events.jsonl', case_events(CASES[:2]))

    def add_native_library(self, name, dep_id=None):
        build = self.build
        dep = dep_id or f'pkg/{name}@0.3.0:library'
        lib_id = hashlib.sha256(('symbol:' + dep).encode()).hexdigest()
        lib_key = hashlib.sha256(('cache:' + dep).encode()).hexdigest()
        lib_dir = build / 'cache' / lib_key
        lib_dir.mkdir(parents=True, exist_ok=True)
        ir = ('; Generated from checked xMLF using the boxed crate object ABI.\n'
              'source_filename = "emlf-native-crate"\n'
              f'define ptr @mlf_crate_{lib_id}_get(i64 %index) {{\nentry:\n  ret ptr null\n}}\n')
        write(lib_dir / 'library.ll', ir)
        write(lib_dir / 'unit.o', 'fixture native object ' + name)
        save(lib_dir / 'contract.json', {
            'format': 'MLF-NATIVE-CRATE-1', 'export_abi': 'boxed-crate-v1',
            'runtime_abi': 'mlf_require_runtime_v7_abi', 'crate_id': dep,
            'identity': lib_id, 'status': 'eligible',
            'exports': [], 'imports': [], 'constructor_tags': []})
        contract_sha = identify(lib_dir / 'contract.json')['sha256']
        obj_sha = identify(lib_dir / 'unit.o')['sha256']
        save(lib_dir / 'native.json', {
            'format': 'MLF-NATIVE-ARTIFACT-1', 'status': 'eligible',
            'crate_id': dep, 'identity': lib_id,
            'contract_sha256': contract_sha, 'sha256': obj_sha})
        files = {p.name: identify(p)['sha256'] for p in lib_dir.iterdir()}
        save(lib_dir / 'artifact.json', {'key': lib_key, 'files': files})
        return {
            'key': lib_key,
            'dir': lib_dir,
            'row': {'dependency': dep, 'identity': lib_id, 'path': str(lib_dir / 'unit.o'),
                    'sha256': obj_sha, 'contract_sha256': contract_sha},
        }

    def root(self, with_libraries=True):
        build = self.build
        write(build / 'bin/mlf-build-runner', 'fixture helper', executable=True)
        dependency = write(build / 'cache/.queries/builtin-prelude/hash/unit.mlfci', 'fixture prelude')
        libs = {}
        builds = []
        if with_libraries:
            libs['shared'] = self.add_native_library('mlf-foundation')
            libs['emlf_only'] = self.add_native_library('mlf-llvm')
            for lib in libs.values():
                builds.append({'kind': 'native crate library', 'key': lib['key']})
        publications = []
        for tool in ('emlf', 'mlfpkg'):
            key = hashlib.sha256(tool.encode()).hexdigest()
            target = build / 'cache' / key
            program = write(build / 'bin' / tool, 'fixture ' + tool, executable=True)
            target.mkdir(parents=True)
            shutil.copy2(program, target / 'program')
            for member in ('unit.mlfci', 'unit.mlfco'):
                write(target / member, tool + ' ' + member)
            write(target / 'program.ll',
                  '; Generated from checked xMLF using the boxed crate object ABI.\n'
                  'source_filename = "emlf-native-crate"\n'
                  f'; fixture {tool}\n')
            tool_objects = []
            if with_libraries:
                tool_objects.append(libs['shared']['row'])
                if tool == 'emlf':
                    tool_objects.append(libs['emlf_only']['row'])
            save(target / 'native-dependencies.json', {'dependency_modes': [], 'objects': tool_objects})
            save(target / 'dependency-files.json', {str(dependency): identify(dependency)['sha256']})
            files = {p.name: identify(p)['sha256'] for p in target.iterdir()}
            save(target / 'artifact.json', {'key': key, 'files': files})
            publications.append({'name': tool, 'key': key, 'artifact': str(target),
                                 'binary': str(target / 'program'), 'files': files})
            builds.append({'kind': 'executable mlf-compiler:' + tool, 'key': key})
        save(build / 'build-report.json', {
            'complete': True, 'implementation': 'MLF', 'cache_directory': str(build / 'cache'),
            'pending-publications': publications, 'builds': builds})
        kinds = ('manager-bootstrap', 'package-manager', 'native-helper', 'mlf', 'clang')
        rows = [measure(build, k, [k], self.repo, '00', '04') for k in kinds]
        save(build / 'timing/context.json', {'commit': self.head, 'gc_environment': {'GC_FREE_SPACE_DIVISOR': '1'},
                                             'memory_budget_bytes': BUDGET})
        save(build / 'timing/summary.json', {'commands': rows, 'memory_budget': {
            'limit_bytes': BUDGET, 'passed': True, 'peak_process_rss_bytes': 1024}})
        self.framework = build.parent / 'mac-bootstrap-root-framework.json'
        stream = events(build.parent / 'framework.fixture.events.jsonl', case_events(CASES))
        save(self.framework, {
            'suite': self.suite, 'status': 'pass', 'complete': True, 'schema': 'mlf-external-test-run-v1',
            'platform': {'system': 'Darwin', 'machine': 'arm64'}, 'missing_ids': [], 'exit_code': 0,
            'producer': [*self.spec['command'], '.mlf-build/bootstrap-stage1', '--from-manager'],
            'results': case_events(CASES)[1::2], 'expected_ids': CASES, 'started_ids': CASES,
            'events': str(stream), 'events_sha256': identify(stream)['sha256'],
            'adapter_sha256': hashlib.sha256(json.dumps(self.spec, sort_keys=True, separators=(',', ':')).encode()).hexdigest()})
        return dependency, libs

    def test_root_round_trip_to_original_path(self):
        dependency, libs = self.root()
        expected_ir = {name: (lib['dir'] / 'library.ll').read_bytes() for name, lib in libs.items()}
        self.checkpoint('pack', 'root')
        with tarfile.open(self.transfer / 'state.tar.gz', 'r:gz') as bundle:
            names = bundle.getnames()
            for lib in libs.values():
                self.assertIn(f"cache/{lib['key']}/library.ll", names)
                self.assertIn(f"cache/{lib['key']}/contract.json", names)
                self.assertIn(f"cache/{lib['key']}/native.json", names)
                self.assertIn(f"cache/{lib['key']}/artifact.json", names)
                self.assertNotIn(f"cache/{lib['key']}/unit.o", names)
        self.checkpoint('restore', 'root', self.destination, error=True)
        shutil.rmtree(self.build)
        self.checkpoint('restore', 'root', GITHUB_RUN_ATTEMPT='3', MLF_BOOTSTRAP_PRODUCER_ATTEMPT='2')
        self.assertEqual(dependency.read_text(), 'fixture prelude')
        self.assertEqual((self.build / 'checkpoint-evidence/root-framework.json').read_bytes(), self.framework.read_bytes())
        for name, lib in libs.items():
            self.assertEqual((lib['dir'] / 'library.ll').read_bytes(), expected_ir[name])
            self.assertFalse((lib['dir'] / 'unit.o').exists())
        for name in ('emlf', 'mlfpkg', 'mlf-build-runner'):
            self.assertTrue(os.access(self.build / 'bin' / name, os.X_OK))

    def test_root_round_trip_without_native_libraries(self):
        dependency, libs = self.root(with_libraries=False)
        self.assertEqual(libs, {})
        self.checkpoint('pack', 'root')
        shutil.rmtree(self.build)
        self.checkpoint('restore', 'root', GITHUB_RUN_ATTEMPT='3', MLF_BOOTSTRAP_PRODUCER_ATTEMPT='2')
        self.assertEqual(dependency.read_text(), 'fixture prelude')

    def test_root_requires_checked_publication_bytes_and_complete_receipts(self):
        dependency, libs = self.root()
        shared_dir = libs['shared']['dir']
        for path, wrong, message in (
                (dependency, 'changed checked prelude', 'root content mismatch'),
                (self.build / 'bin/mlfpkg', 'other binary', 'root content mismatch'),
                (shared_dir / 'library.ll', 'tampered library IR\n', 'root content mismatch'),
                (shared_dir / 'unit.o', 'tampered mach-o object', 'root content mismatch'),
                (shared_dir / 'contract.json', '{"status":"unsupported"}\n', 'contract mismatch'),
                (shared_dir / 'native.json', '{"status":"unsupported"}\n', 'receipt mismatch'),
                (self.build / 'timing/commands/mlf.fixture/time.txt', ' 1025 maximum resident set size', 'raw RSS'),
                (self.framework, self.framework.read_text().replace('"pass"', '"fail"'), 'framework evidence'),
                (self.framework, self.framework.read_text().replace('.mlf-build/bootstrap-stage1', 'elsewhere'), 'another build')):
            with self.subTest(path=path, expected=message):
                good = path.read_bytes()
                path.write_text(wrong)
                self.assertIn(message, self.checkpoint('pack', 'root', error=True).stderr)
                self.assertFalse(self.transfer.exists())
                path.write_bytes(good)

    def test_root_rejects_library_symlink_traversal_and_unreported_library(self):
        _, libs = self.root()
        shared_dir = libs['shared']['dir']
        # Symlinked library.ll rejected during pack
        lib_ll = shared_dir / 'library.ll'
        real_bytes = lib_ll.read_bytes()
        external = write(self.base / 'outside.ll', real_bytes.decode())
        lib_ll.unlink()
        lib_ll.symlink_to(external)
        self.assertIn('missing or empty native library LLVM', self.checkpoint('pack', 'root', error=True).stderr)
        lib_ll.unlink()
        lib_ll.write_bytes(real_bytes)

        # Native library absent from build-report.json builds rejected
        report_path = self.build / 'build-report.json'
        good_report = report_path.read_bytes()
        report = json.loads(good_report)
        report['builds'] = [r for r in report['builds'] if r['key'] != libs['shared']['key']]
        save(report_path, report)
        self.assertIn('missing from build report', self.checkpoint('pack', 'root', error=True).stderr)
        report_path.write_bytes(good_report)

        # Path traversal in native-dependencies.json rejected
        emlf_key = hashlib.sha256(b'emlf').hexdigest()
        target = self.build / 'cache' / emlf_key
        nd_path = target / 'native-dependencies.json'
        nd = json.loads(nd_path.read_text())
        nd['objects'][0]['path'] = str(self.build / 'cache' / libs['shared']['key'] / '..' / libs['shared']['key'] / 'unit.o')
        save(nd_path, nd)
        artifact = json.loads((target / 'artifact.json').read_text())
        artifact['files']['native-dependencies.json'] = identify(nd_path)['sha256']
        save(target / 'artifact.json', artifact)
        report = json.loads(report_path.read_text())
        for pub in report['pending-publications']:
            if pub['name'] == 'emlf':
                pub['files'] = artifact['files']
        save(report_path, report)
        self.assertIn('outside cache', self.checkpoint('pack', 'root', error=True).stderr)

    def test_root_restore_rejects_tampered_library_even_with_updated_manifest(self):
        _, libs = self.root()
        self.checkpoint('pack', 'root')
        archive = self.transfer / 'state.tar.gz'
        original = archive.read_bytes()
        manifest = self.transfer / 'manifest.json'
        header = json.loads(manifest.read_text())
        member_name = f"cache/{libs['shared']['key']}/library.ll"
        with tarfile.open(fileobj=io.BytesIO(original), mode='r:gz') as before, tarfile.open(archive, 'w:gz') as after:
            for entry in before:
                if entry.name == member_name:
                    tampered = b'; tampered inside archive\n'
                    info = tarfile.TarInfo(entry.name)
                    info.size = len(tampered)
                    info.mode = 0o644
                    after.addfile(info, io.BytesIO(tampered))
                else:
                    after.addfile(entry, before.extractfile(entry) if entry.isfile() else None)
        save(manifest, dict(header, archive_sha256=identify(archive)['sha256']))
        shutil.rmtree(self.build)
        self.assertIn('root content mismatch', self.checkpoint('restore', 'root', error=True).stderr)
        self.assertFalse(self.build.exists())

    def test_manager_round_trip(self):
        self.bridge()
        # Producer-local intermediates from the prior stages are never inputs
        # for the next cold root build.
        write(self.build / 'current-seed/cache/fixture/program', 'obsolete seed cache\n')
        write(self.build / 'manager-bootstrap/cache/fixture/program', 'obsolete manager cache\n')
        self.checkpoint('pack', 'manager')
        manifest = json.loads((self.transfer / 'manifest.json').read_text())
        archive = self.transfer / 'state.tar.gz'
        expected = {'format': 1, 'stage': 'manager', 'repository': self.env['GITHUB_REPOSITORY'],
                    'run': '1234', 'attempt': '2', 'commit': self.head, 'tree': self.git('rev-parse', 'HEAD^{tree}'),
                    'build_path': str(self.build), 'archive_sha256': identify(archive)['sha256']}
        self.assertEqual({key: manifest[key] for key in expected}, expected)
        self.checkpoint('restore', 'manager', self.destination)
        for name in ['current-seed/bin/emlf', 'manager-bootstrap/bin/mlfpkg', 'bridge.events.jsonl',
                     'timing/events.log', 'current-seed/stage0/receipt.json', 'manager-bootstrap/build-report.json']:
            src, dst = self.build / name, self.destination / name
            self.assertEqual(dst.read_bytes(), src.read_bytes(), name)
            self.assertEqual(os.access(src, os.X_OK), os.access(dst, os.X_OK), name)
        self.assertFalse(any(p.name == 'cache' for p in self.destination.rglob('*')))

    def test_rejects_changed_archive(self):
        self.bridge()
        self.checkpoint('pack', 'manager')
        with (self.transfer / 'state.tar.gz').open('ab') as out:
            out.write(b'changed after manifest creation')
        self.checkpoint('restore', 'manager', self.destination, error=True)
        self.assertFalse(self.destination.exists())

    def test_rejects_unlisted_file_duplicate_and_link_even_with_matching_digest(self):
        self.bridge()
        self.checkpoint('pack', 'manager')
        archive = self.transfer / 'state.tar.gz'
        original = archive.read_bytes()
        manifest = self.transfer / 'manifest.json'
        header = json.loads(manifest.read_text())
        for name, kind in [('cache/stale', tarfile.REGTYPE), ('bridge.events.jsonl', tarfile.REGTYPE),
                           ('timing/linked-log', tarfile.SYMTYPE)]:
            with self.subTest(member=name):
                with tarfile.open(fileobj=io.BytesIO(original), mode='r:gz') as before, tarfile.open(archive, 'w:gz') as after:
                    for entry in before:
                        after.addfile(entry, before.extractfile(entry) if entry.isfile() else None)
                    extra = tarfile.TarInfo(name)
                    extra.type = kind
                    if kind == tarfile.SYMTYPE:
                        extra.linkname = 'events.log'
                    after.addfile(extra)
                save(manifest, dict(header, archive_sha256=identify(archive)['sha256']))
                self.checkpoint('restore', 'manager', self.destination, error=True)
                self.assertFalse(self.destination.exists())

    def test_other_source_run_attempt_and_stage(self):
        self.bridge()
        self.checkpoint('pack', 'manager')
        for changed in [{'GITHUB_REPOSITORY': 'fixture/other'}, {'GITHUB_RUN_ID': '1235'}, {'GITHUB_RUN_ATTEMPT': '3'}]:
            with self.subTest(changed=changed):
                self.checkpoint('restore', 'manager', self.destination, error=True, **changed)
                self.assertFalse(self.destination.exists())
        self.checkpoint('restore', 'root', self.destination, error=True)
        self.assertFalse(self.destination.exists())
        write(self.repo / 'other', 'different tree\n')
        self.git('add', 'other')
        self.git('commit', '-qm', 'different source')
        self.checkpoint('restore', 'manager', self.destination, error=True, GITHUB_SHA=self.git('rev-parse', 'HEAD'))
        self.assertFalse(self.destination.exists())

    def test_existing_restore_destination(self):
        self.bridge()
        self.checkpoint('pack', 'manager')
        sentinel = write(self.destination / 'keep', 'existing destination\n')
        self.checkpoint('restore', 'manager', self.destination, error=True)
        self.assertEqual(list(self.destination.iterdir()), [sentinel])
        self.assertEqual(sentinel.read_text(), 'existing destination\n')

    def test_manager_rejects_prior_root_and_missing_bridge_receipt(self):
        self.bridge()
        prior = self.build / 'cache'
        prior.mkdir()
        self.checkpoint('pack', 'manager', error=True)
        prior.rmdir()
        (self.build / 'current-seed/stage0/receipt.json').unlink()
        self.checkpoint('pack', 'manager', error=True)


class InstallCpuPreflightTests(unittest.TestCase):
    FULL_V3_FLAGS = (
        'cmov cx8 fpu fxsr lm mmx sse sse2 '
        'cx16 lahf_lm popcnt pni ssse3 sse4_1 sse4_2 '
        'abm avx avx2 bmi1 bmi2 f16c fma movbe xsave'
    )

    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.root = Path(self.temp.name).resolve()
        self.pkg = self.root / 'pkg'
        (self.pkg / 'bin').mkdir(parents=True)
        write(self.pkg / 'VERSION', '0.3.0\n')
        write(self.pkg / 'COMMIT', '0' * 40 + '\n')
        for tool in ('emlf', 'mlfpkg'):
            path = write(self.pkg / 'bin' / tool, '#!/bin/sh\nexit 0\n')
            path.chmod(0o755)
        installer = ROOT / 'tools/release/install.sh'
        target_installer = self.pkg / 'install.sh'
        shutil.copy2(installer, target_installer)
        target_installer.chmod(0o755)
        rows = []
        for path in sorted(p for p in self.pkg.rglob('*') if p.is_file()):
            rel = './' + path.relative_to(self.pkg).as_posix()
            digest = hashlib.sha256(path.read_bytes()).hexdigest()
            rows.append(f'{digest}  {rel}\n')
        write(self.pkg / 'CHECKSUMS', ''.join(rows))
        self.ldso_ok = write(
            self.root / 'ldso-ok',
            '#!/bin/sh\nprintf "  x86-64-v4\\n  x86-64-v3 (supported, searched)\\n  x86-64-v2 (supported, searched)\\n"\n',
            executable=True,
        )
        self.ldso_unsupported = write(
            self.root / 'ldso-no',
            '#!/bin/sh\nprintf "  x86-64-v4\\n  x86-64-v3\\n  x86-64-v2 (supported, searched)\\n"\n',
            executable=True,
        )
        self.no_ldso = self.root / 'missing-ldso'

    def tearDown(self):
        self.temp.cleanup()

    def run_install(self, prefix, **env_overrides):
        env = {**os.environ, **env_overrides}
        return subprocess.run(
            ['/bin/sh', str(self.pkg / 'install.sh'), str(prefix)],
            capture_output=True, text=True, env=env,
        )

    def test_linux_x86_64_v3_full_cpuinfo_and_ldso_passes(self):
        cpuinfo = write(
            self.root / 'cpuinfo-ok',
            f'processor\t: 0\nflags\t\t: {self.FULL_V3_FLAGS}\n\n'
            f'processor\t: 1\nflags\t\t: {self.FULL_V3_FLAGS}\n',
        )
        prefix = self.root / 'prefix-ok'
        res = self.run_install(
            prefix,
            MLF_UNAME_S='Linux', MLF_UNAME_M='x86_64',
            MLF_LDSO_PATH=str(self.ldso_ok), MLF_CPUINFO_PATH=str(cpuinfo),
        )
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertTrue((prefix / 'bin/emlf').is_file())
        self.assertTrue((prefix / 'bin/mlfpkg').is_file())

    def test_linux_x86_64_negative_controls_leave_prefix_untouched(self):
        def without(drop, extra=''):
            toks = [t for t in self.FULL_V3_FLAGS.split() if t not in drop]
            if extra:
                toks.extend(extra.split())
            return ' '.join(toks)

        full_block = f'processor\t: 0\nflags\t\t: {self.FULL_V3_FLAGS}\n'
        cases = [
            ('missing_f16c', self.ldso_ok,
             f'processor\t: 0\nflags\t\t: {without({"f16c"})}\n', ('f16c',)),
            ('missing_abm', self.ldso_ok,
             f'processor\t: 0\nflags\t\t: {without({"abm"})}\n', ('abm',)),
            ('empty_cpuinfo', self.ldso_ok, '', ('no CPU flags found',)),
            ('processor_without_flags', self.ldso_ok,
             'processor\t: 0\nmodel name\t: Fixture CPU\n', ('missing flags line',)),
            ('second_core_missing_bmi2', self.ldso_ok,
             full_block + f'\nprocessor\t: 1\nflags\t\t: {without({"bmi2"})}\n',
             ('processor 1', 'bmi2')),
            ('decoy_substrings_avx_fma4', self.ldso_ok,
             f'processor\t: 0\nflags\t\t: {without({"avx2", "fma"}, extra="avx fma4")}\n',
             ('avx2', 'fma')),
            ('ldso_unsupported_despite_full_cpuinfo', self.ldso_unsupported,
             full_block, ('x86-64-v3', 'XCR0')),
        ]
        for label, ldso_path, cpuinfo_text, expected_needles in cases:
            with self.subTest(case=label):
                cpuinfo = write(self.root / f'cpuinfo-{label}', cpuinfo_text)
                prefix = self.root / f'prefix-{label}'
                res = self.run_install(
                    prefix,
                    MLF_UNAME_S='Linux', MLF_UNAME_M='x86_64',
                    MLF_LDSO_PATH=str(ldso_path), MLF_CPUINFO_PATH=str(cpuinfo),
                )
                self.assertNotEqual(res.returncode, 0, f'{label} unexpectedly succeeded')
                for needle in expected_needles:
                    self.assertIn(needle, res.stderr)
                self.assertFalse(prefix.exists(), f'{label} created prefix directory on failure')

    def test_linux_x86_64_no_verification_source_rejected(self):
        prefix = self.root / 'prefix-unverifiable'
        res = self.run_install(
            prefix,
            MLF_UNAME_S='Linux', MLF_UNAME_M='x86_64',
            MLF_LDSO_PATH=str(self.no_ldso),
            MLF_CPUINFO_PATH=str(self.root / 'missing-cpuinfo'),
        )
        self.assertNotEqual(res.returncode, 0)
        self.assertIn('x86-64-v3', res.stderr)
        self.assertFalse(prefix.exists())

    def test_non_linux_or_non_x86_64_skips_cpuinfo_gate(self):
        cpuinfo = write(self.root / 'cpuinfo-empty', '')
        for os_name, arch in (('Darwin', 'arm64'), ('Linux', 'aarch64')):
            with self.subTest(os=os_name, arch=arch):
                prefix = self.root / f'prefix-{os_name}-{arch}'
                res = self.run_install(
                    prefix,
                    MLF_UNAME_S=os_name, MLF_UNAME_M=arch,
                    MLF_LDSO_PATH=str(self.ldso_unsupported),
                    MLF_CPUINFO_PATH=str(cpuinfo),
                )
                self.assertEqual(res.returncode, 0, res.stderr)
                self.assertTrue((prefix / 'bin/emlf').is_file())


class ManagerEvidenceTests(unittest.TestCase):
    """Exercise the bridge verifier separately from checkpoint ZIP transport."""

    def setUp(self):
        self.verify = runpy.run_path(str(ROOT / 'tools/release/verify-bootstrap-bridge.py'))
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.repo = Path(tmp.name).resolve()
        self.source = self.repo / 'producer'
        self.entry = 'package/MLF/Entry/Mlfpkg.hs'
        manifest = save(self.repo / 'mlf-package.json', {'executables': {'mlfpkg': {'main': self.entry}}})
        manager = write(self.repo / self.entry, 'manager')
        root = {'path': '.', 'name': 'mlf-compiler', 'manifest': identify(manifest)['sha256'],
                'sources': {self.entry: identify(manager)['sha256']}}
        header = write(self.repo / 'runtime/mlf_runtime.h', 'runtime header')
        runtime = write(self.repo / 'runtime/mlf_runtime.c', 'runtime source')
        self.pkg = write(self.repo / 'bin/pkg-config', 'producer pkg-config')
        self.include = self.repo / 'GMP prefix/include'
        self.libs = self.repo / 'GMP prefix/lib'
        self.gmp = write(self.include / 'gmp.h', 'GMP')
        self.gmpxx = write(self.include / 'gmpxx.h', 'GMP C++')
        self.library = write(self.libs / 'libgmp.dylib', 'dynamic')
        self.other = write(self.libs / 'libgmp.a', 'static')
        self.flags = ['-I' + str(self.include), '-L' + str(self.libs), '-lgmp']
        env = {k: '' for k in ['CPATH', 'SDKROOT', 'C_INCLUDE_PATH', 'LIBRARY_PATH', 'MACOSX_DEPLOYMENT_TARGET']}
        self.tc = {
            'implementation-identity': self.verify['NATIVE'], 'system': 'Darwin', 'machine': 'arm64',
            'native_environment': env, 'pkg-config': identify(self.pkg),
            'runtime-path': str(self.source / 'runtime/mlf_runtime.c'),
            'runtime': {str(self.source / 'runtime' / p.name): identify(p)['sha256'] for p in (runtime, header)},
            'gmp': {'flags': list(self.flags),
                    'headers': {str(h): identify(h)['sha256'] for h in (self.gmp, self.gmpxx)},
                    'libraries': {str(self.library): identify(self.library)['sha256']}},
        }
        self.report = {
            'format': 1, 'implementation': 'MLF', 'complete': True, 'tests': [],
            'packages': {'format': 1, 'packages': [root]}, 'toolchain': self.tc,
            'build_strategies': [{'target': 'mlfpkg'}], 'pending-publications': [{'name': 'mlfpkg'}],
        }
        self.seed = deepcopy(self.report)
        self.seed['toolchain']['implementation-identity'] = self.verify['GHC']
        self.seed['build_strategies'].append({'target': 'emlf'})
        self.seed['pending-publications'].append({'name': 'emlf'})
        for patcher in (mock.patch.dict(os.environ, env), mock.patch.object(shutil, 'which', return_value=str(self.pkg))):
            patcher.start()
            self.addCleanup(patcher.stop)

    def check(self):
        with mock.patch.object(subprocess, 'check_output', return_value=shlex.join(self.flags)) as query:
            self.verify['check_native_inputs'](self.report, self.seed, self.source, self.repo)
            query.assert_called_once_with([str(self.pkg), '--cflags', '--libs', 'gmp'], text=True, timeout=30)

    def test_build_only_manager_and_recorded_test_inputs(self):
        self.check()
        extra = write(self.repo / 'include/native-test.h', 'extra dependency')
        self.report['native_inputs'] = [{'headers': {str(extra): identify(extra)['sha256']}, 'libraries': {}}]
        self.check()
        extra.write_text('tampered')
        with self.assertRaisesRegex(ValueError, 'native dependency changed'):
            self.check()

    def test_no_missing_inventory_escape_for_wrong_producer_or_target(self):
        for changed in ({'tests': [{'id': 'active'}]}, {'complete': False}, {'format': True},
                        {'build_strategies': [{'target': 'emlf'}]},
                        {'pending-publications': [{'name': 'mlfpkg'}, {'name': 'emlf'}]}):
            with self.subTest(changed=changed), mock.patch.dict(self.report, changed), self.assertRaises(ValueError):
                self.check()
        with mock.patch.dict(self.tc, {'implementation-identity': self.verify['GHC']}), self.assertRaises(ValueError):
            self.check()
        del self.report['tests']
        with self.assertRaises(KeyError):
            self.check()

    def test_wrong_source_even_when_reports_agree(self):
        for path in (self.repo / 'mlf-package.json', self.repo / self.entry):
            actual = path.read_bytes()
            path.write_bytes(actual + b' ')
            with self.subTest(path=path), self.assertRaisesRegex(ValueError, 'wrong manager source'):
                self.check()
            path.write_bytes(actual)

    def test_present_invalid_inputs_are_not_absence(self):
        for bad in (None, {}, [], ['wrong'], [{}], [{'libraries': {}, 'headers': []}],
                    [{'libraries': {}, 'headers': {}}]):
            with self.subTest(value=bad), mock.patch.dict(self.report, {'native_inputs': bad}), self.assertRaises(ValueError):
                self.check()

    def test_bad_system_inputs_even_when_reports_agree(self):
        for bad in ('runtime', 'native_environment', 'gmp-headers', 'gmp-libraries', 'pkg-config'):
            with self.subTest(bad=bad), mock.patch.dict(self.tc, deepcopy(self.tc)):
                if bad == 'runtime':
                    self.tc['runtime'].pop(str(self.source / 'runtime/mlf_runtime.h'))
                elif bad == 'native_environment':
                    del self.tc['native_environment']['CPATH']
                elif bad == 'gmp-headers':
                    del self.tc['gmp']['headers'][str(self.gmpxx)]
                elif bad == 'gmp-libraries':
                    self.tc['gmp']['libraries'] = {str(self.other): identify(self.other)['sha256']}
                else:
                    self.tc['pkg-config'] = identify(write(self.repo / 'elsewhere/pkg-config', self.pkg.read_text()))
                with mock.patch.dict(self.seed['toolchain'], deepcopy({
                        k: v for k, v in self.tc.items() if k != 'implementation-identity'})):
                    with self.assertRaises(ValueError):
                        self.check()

    def test_wrong_same_named_files_and_changed_bytes(self):
        other = write(self.repo / 'other/include/gmp.h', self.gmp.read_text())
        with mock.patch.object(self, 'flags', ['-I' + str(other.parent)] + self.flags[1:]), self.assertRaises(ValueError):
            self.check()
        for path in (self.pkg, self.repo / 'runtime/mlf_runtime.c', self.gmp, self.library):
            actual = path.read_bytes()
            path.write_bytes(actual + b'!')
            with self.subTest(path=path), self.assertRaises(ValueError):
                self.check()
            path.write_bytes(actual)

    def test_manager_report_must_use_the_pinned_seed_compiler(self):
        seed = identify(write(self.repo / 'seed/bin/emlf', 'actual compiler'))
        other = identify(write(self.repo / 'elsewhere/emlf', 'actual compiler'))
        output = identify(write(self.repo / 'bin/mlfpkg', 'manager'))
        build = self.repo / 'manager-bootstrap'
        key = '1' * 64
        cache = build / 'cache'
        self.tc['compiler'] = seed
        self.report.update({
            'cache_directory': str(cache), 'scheduler': [{'helper': 'runner', 'invocation_id': 1}],
            'scheduler_results': [{'invocation_id': 1, 'complete': True, 'exit_code': 0}],
            'builds': [{'kind': 'executable mlf-compiler:mlfpkg', 'key': key}],
            'pending-publications': [{'name': 'mlfpkg', 'key': key, 'artifact': str(cache / key),
                                      'binary': str(cache / key / 'program'), 'files': {'program': output['sha256']}}],
        })
        def verify():
            save(build / 'build-report.json', self.report)
            return self.verify['check_report'](build, build, {'outputs': {'mlfpkg': output}, 'input_runner': 'runner'},
                                               {'compiler': seed}, False)
        self.assertEqual(verify(), self.report)
        for changed in (other, {**seed, 'sha256': '0' * 64}):
            with mock.patch.dict(self.tc, {'compiler': changed}), self.assertRaisesRegex(ValueError, 'incorrect build report'):
                verify()


if __name__ == '__main__':
    unittest.main()
