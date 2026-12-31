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
import struct
import subprocess
import sys
import tarfile
import tempfile
import unittest
from unittest import mock


ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / 'tools/shared'))
import manifest_toml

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
        write(self.repo / 'tools/release/test-suites.toml', manifest_toml.dumps({self.suite: self.spec}))
        self.git('add', '.')
        self.git('commit', '-qm', 'checkpoint test fixture')
        self.head = self.git('rev-parse', 'HEAD')
        self.env['GITHUB_SHA'] = self.head

    def git(self, *args):
        return subprocess.check_output([*GIT, *args], cwd=self.repo, env=self.env, text=True).strip()

    def checkpoint(self, action, stage, build=None, *, error=False, extra_args=(), **env):
        child = subprocess.run([sys.executable, '-B', SCRIPT, action, stage, *extra_args, build or self.build, self.transfer],
                               cwd=self.repo, env={**self.env, **env}, text=True, capture_output=True, timeout=30)
        if error:
            self.assertNotEqual(child.returncode, 0, child.stdout)
        else:
            self.assertEqual(child.returncode, 0, child.stderr)
        return child

    def bridge(self, backend='llvm'):
        seed, manager = self.build / 'current-seed', self.build / 'manager-bootstrap'
        # The producer and consumer enforce the native bridge separately. These bytes
        # exercise only the transport boundary; none are compiler qualification evidence.
        for directory, names in [(seed, ('emlf', 'mlfpkg', 'mlf-build-runner')),
                                 (manager, ('mlfpkg', 'mlf-build-runner'))]:
            for name in names:
                write(directory / 'bin' / name, 'fixture tool ' + name + '\n', True)
            save(directory / 'bootstrap.json', {'complete': True, 'source': self.head, 'backend': backend})
            save(directory / 'build-report.json', {'complete': True, 'toolchain': {'backend': backend}})
        save(seed / 'stage0/receipt.json', {'complete': True, 'producer_host': 'GHC'})
        save(self.build / 'timing/context.json', {'commit': self.head, 'backend': backend, 'memory_budget_bytes': BUDGET})
        write(self.build / 'timing/host.txt', 'test producer\n')
        measure(self.build, 'manager-bootstrap', [self.repo / 'tools/release/bootstrap-manager.sh', manager],
                self.repo, '01', '09')
        events(self.build / 'bridge.events.jsonl', case_events(CASES[:2]))

    def add_native_library(self, name, dep_id=None, *, backend='llvm'):
        build = self.build
        dep = dep_id or f'pkg/{name}@0.3.0:library'
        lib_id = hashlib.sha256(('symbol:' + dep).encode()).hexdigest()
        lib_key = hashlib.sha256(('cache:' + dep).encode()).hexdigest()
        lib_dir = build / 'cache' / lib_key
        lib_dir.mkdir(parents=True, exist_ok=True)
        if backend == 'llvm':
            ir = ('; Generated from checked xMLF using the boxed crate object ABI.\n'
                  'source_filename = "emlf-native-crate"\n'
                  f'define ptr @mlf_crate_{lib_id}_get(i64 %index) {{\nentry:\n  ret ptr null\n}}\n')
            write(lib_dir / 'library.ll', ir)
            write(lib_dir / 'unit.o', 'fixture native object ' + name)
        else:
            (lib_dir / 'unit.o').write_bytes(mach_o_arm64_object(b'lib-' + name.encode()))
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

    def root(self, with_libraries=True, *, backend='llvm'):
        build = self.build
        is_ncg = backend == 'mlf-ncg'
        write(build / 'bin/mlf-build-runner', 'fixture helper', executable=True)
        dependency = write(build / 'cache/.queries/builtin-prelude/hash/unit.mlfci', 'fixture prelude')
        query_dep = write(build / 'cache/.queries/builtin-prelude/hash/unit.queries', '{}')
        libs = {}
        builds = []
        if with_libraries:
            libs['shared'] = self.add_native_library('mlf-foundation', backend=backend)
            libs['emlf_only'] = self.add_native_library('mlf-llvm', backend=backend)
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
            if is_ncg:
                (target / 'program.o').write_bytes(mach_o_arm64_object(b'prog-' + tool.encode()))
            else:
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
            save(target / 'dependency-files.json', {
                str(dependency): identify(dependency)['sha256'],
                str(query_dep): identify(query_dep)['sha256'],
            })
            files = {p.name: identify(p)['sha256'] for p in target.iterdir()}
            save(target / 'artifact.json', {'key': key, 'files': files})
            publications.append({'name': tool, 'key': key, 'artifact': str(target),
                                 'binary': str(target / 'program'), 'files': files})
            builds.append({'kind': 'executable mlf-compiler:' + tool, 'key': key})
        save(build / 'build-report.json', {
            'complete': True, 'implementation': 'MLF', 'cache_directory': str(build / 'cache'),
            'toolchain': {'backend': backend},
            'pending-publications': publications, 'builds': builds})
        if is_ncg:
            cache = build / 'cache'
            compiler_path = str(build / 'bin/emlf')
            clang_path = '/clang'
            runtime_path = '/runtime.c'
            runtime_obj = str(cache / 'runtime.o')
            probe_src = cache / 'native-target.c'
            probe_src.write_bytes(b'')
            probe = {
                'cwd': str(build),
                'exit_code': 0,
                'argv': [clang_path, '-O2', '-Wno-override-module', '-mno-outline',
                         '-S', '-emit-llvm', '-x', 'c', str(probe_src), '-o', '-'],
                'stdout': str(probe_src.with_suffix('.txt')),
                'stderr': str(probe_src.with_suffix('.err')),
            }
            codegen_rows = []
            commands = []
            lib_items = list(libs.values())
            for lib in lib_items:
                lobj = lib['dir'] / 'unit.o'
                lsha = identify(lobj)['sha256']
                codegen_rows.append({
                    'backend': 'mlf-ncg',
                    'emitted_path': str(lobj),
                    'kind': 'library-object',
                    'object': {'path': str(lobj), 'sha256': lsha},
                    'crate_id': lib['row']['dependency'],
                    'key': lib['key'],
                    'producer': {'path': compiler_path, 'sha256': 'e' * 64},
                    'cached': False,
                    'codegen': {
                        'backend': 'mlf-ncg', 'codegen_id': 'mlf-ncg-darwin-arm64-v1',
                        'target': 'darwin-arm64', 'cpu': 'arm64-generic', 'layout': 'mach-o-64-le-mh-object-v1',
                    },
                    'runtime_abi': 'abi', 'export_abi': 'export', 'data_layout': 'layout',
                    'exports_sha256': lib['key'], 'imports_sha256': lib['key'], 'constructor_tags_sha256': lib['key'],
                })
                commands.append({
                    'cwd': str(build),
                    'exit_code': 0,
                    'argv': [compiler_path, 'build', '--emit', 'library-object', '--object', str(lobj),
                             '/lib.spec', '-o', '/lib'],
                })
            commands.append({
                'cwd': str(build),
                'exit_code': 0,
                'argv': [clang_path, '-O2', '-std=c11', '-c', runtime_path, '-o', runtime_obj],
            })
            for tool in ('emlf', 'mlfpkg'):
                key = hashlib.sha256(tool.encode()).hexdigest()
                pobj = cache / key / 'program.o'
                psha = identify(pobj)['sha256']
                codegen_rows.append({
                    'backend': 'mlf-ncg',
                    'emitted_path': str(pobj),
                    'kind': 'object',
                    'object': {'path': str(pobj), 'sha256': psha},
                    'crate_id': f'mlf-compiler/0.3.0/target-{tool}',
                    'key': key,
                    'producer': {'path': compiler_path, 'sha256': 'e' * 64},
                    'cached': False,
                    'codegen': {
                        'backend': 'mlf-ncg', 'codegen_id': 'mlf-ncg-darwin-arm64-v1',
                        'target': 'darwin-arm64', 'cpu': 'arm64-generic', 'layout': 'mach-o-64-le-mh-object-v1',
                    },
                    'runtime_abi': 'abi', 'export_abi': 'export', 'data_layout': 'layout',
                    'exports_sha256': key, 'imports_sha256': key, 'constructor_tags_sha256': key,
                    'queries': {
                        'backend': 'mlf-ncg', 'cache_source': 'retained-root',
                        'object_sha256': psha, 'input_reused': False,
                        'optimized_reused': False, 'outer_cached': False,
                    },
                })
                commands.append({
                    'cwd': str(build),
                    'exit_code': 0,
                    'argv': [compiler_path, 'build', '--emit', 'object', '--object', str(pobj),
                             '--object-context', key, f'/{tool}.spec', '-o', f'/{tool}'],
                })
                tool_libs = [str(libs['shared']['dir'] / 'unit.o')] if with_libraries else []
                if with_libraries and tool == 'emlf':
                    tool_libs.append(str(libs['emlf_only']['dir'] / 'unit.o'))
                commands.append({
                    'cwd': str(build),
                    'exit_code': 0,
                    'argv': [clang_path, '-O2', str(pobj), *tool_libs, runtime_obj, '-lgmp', '-o', str(cache / key / 'program')],
                })
            save(build / 'build-report.json', {
                'complete': True, 'implementation': 'MLF', 'cache_directory': str(cache),
                'toolchain': {
                    'backend': backend,
                    'compiler': {'path': compiler_path, 'sha256': 'e' * 64},
                    'clang': {'path': clang_path},
                    'runtime-path': runtime_path,
                    'machine': 'arm64',
                    'system': 'Darwin',
                },
                'scheduler': [{'jobs': [{'kind': 'library'} for _ in lib_items]}],
                'probes': [probe],
                'codegen': codegen_rows,
                'commands': commands,
                'pending-publications': publications,
                'builds': builds,
            })
        kinds = ('manager-bootstrap', 'package-manager', 'native-helper', 'mlf', 'clang')
        rows = [measure(build, k, [k], self.repo, '00', '04') for k in kinds]
        save(build / 'timing/context.json', {'commit': self.head, 'backend': backend,
                                             'gc_environment': {'GC_FREE_SPACE_DIVISOR': '1'},
                                             'memory_budget_bytes': BUDGET})
        save(build / 'timing/summary.json', {'commands': rows, 'memory_budget': {
            'limit_bytes': BUDGET, 'passed': True, 'peak_process_rss_bytes': 1024}})
        self.framework = build.parent / 'mac-bootstrap-root-framework.json'
        stream = events(build.parent / 'framework.fixture.events.jsonl', case_events(CASES))
        producer = [*self.spec['command'], *(['--backend=mlf-ncg'] if is_ncg else []),
                    '.mlf-build/bootstrap-stage1', '--from-manager']
        save(self.framework, {
            'suite': self.suite, 'status': 'pass', 'complete': True, 'schema': 'mlf-external-test-run-v1',
            'platform': {'system': 'Darwin', 'machine': 'arm64'}, 'missing_ids': [], 'exit_code': 0,
            'producer': producer,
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
        expected = {'format': 1, 'stage': 'manager', 'backend': 'llvm', 'repository': self.env['GITHUB_REPOSITORY'],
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

    def test_ncg_manager_round_trip_and_cross_backend_rejection(self):
        self.bridge(backend='mlf-ncg')
        self.checkpoint('pack', 'manager', extra_args=('--backend', 'mlf-ncg'))
        manifest = json.loads((self.transfer / 'manifest.json').read_text())
        self.assertEqual(manifest['backend'], 'mlf-ncg')
        self.checkpoint('restore', 'manager', self.destination, extra_args=('--backend', 'mlf-ncg'))
        shutil.rmtree(self.destination)
        self.checkpoint('restore', 'manager', self.destination, extra_args=('--backend', 'llvm'), error=True)
        self.assertFalse(self.destination.exists())

    def test_ncg_root_local_verify_export_and_tamper_rejection(self):
        _, libs = self.root(backend='mlf-ncg')
        # pack/restore root are rejected for mlf-ncg (no cross-job consumer).
        self.checkpoint('pack', 'root', extra_args=('--backend', 'mlf-ncg'), error=True)
        verify = subprocess.run(
            [sys.executable, '-B', SCRIPT, 'verify', 'root', '--backend', 'mlf-ncg', str(self.build)],
            cwd=self.repo, env=self.env, text=True, capture_output=True, timeout=30,
        )
        self.assertEqual(verify.returncode, 0, verify.stderr)

        # Leaked library.ll fails local verify even if untracked.
        leaked = libs['shared']['dir'] / 'library.ll'
        write(leaked, '; leaked ir\n')
        bad_verify = subprocess.run(
            [sys.executable, '-B', SCRIPT, 'verify', 'root', '--backend', 'mlf-ncg', str(self.build)],
            cwd=self.repo, env=self.env, text=True, capture_output=True, timeout=30,
        )
        self.assertNotEqual(bad_verify.returncode, 0)
        self.assertIn('forbidden library.ll', bad_verify.stderr)
        leaked.unlink()

        # export-candidate + verify-candidate with independent outputs.
        gh_out = self.base / 'gh_output.txt'
        exp = subprocess.run(
            [sys.executable, '-B', SCRIPT, 'export-candidate', 'root', '--backend', 'mlf-ncg',
             '--framework-report', str(self.framework), '--github-output', str(gh_out),
             str(self.build), str(self.transfer)],
            cwd=self.repo, env=self.env, text=True, capture_output=True, timeout=30,
        )
        self.assertEqual(exp.returncode, 0, exp.stderr)
        outputs = dict(line.split('=', 1) for line in gh_out.read_text().splitlines())
        extract_dir = self.base / 'extracted'
        base_args = [
            sys.executable, '-B', SCRIPT, 'verify-candidate', 'root', '--backend', 'mlf-ncg',
            '--expected-source', outputs['source'],
            '--expected-attempt', outputs['attempt'],
            '--expected-manifest-digest', outputs['manifest-digest'],
            '--expected-archive-digest', outputs['archive-digest'],
            '--expected-emlf-sha256', outputs['emlf-sha256'],
            '--expected-mlfpkg-sha256', outputs['mlfpkg-sha256'],
            str(self.transfer),
        ]
        ok = subprocess.run([*base_args, '--extract-to', str(extract_dir)],
                            cwd=self.repo, env=self.env, text=True, capture_output=True, timeout=30)
        self.assertEqual(ok.returncode, 0, ok.stderr)
        self.assertTrue((extract_dir / 'bin/emlf').is_file())
        self.assertTrue((extract_dir / 'bin/mlfpkg').is_file())
        self.assertTrue((extract_dir / 'bin/mlf-build-runner').is_file())

        # Independent binding rejects wrong emlf digest, empty digest, wrong attempt, manifest, archive, and source.
        for flag, replacement, expected_msg in (
            ('--expected-emlf-sha256', '0' * 64, 'emlf digest mismatch'),
            ('--expected-emlf-sha256', '', 'invalid or empty expected-emlf-sha256'),
            ('--expected-attempt', '99', 'attempt mismatch'),
            ('--expected-manifest-digest', '0' * 64, 'manifest digest mismatch'),
            ('--expected-archive-digest', '0' * 64, 'archive digest mismatch'),
            ('--expected-source', '0' * 40, 'checkout differs'),
        ):
            bad_args = list(base_args)
            bad_args[bad_args.index(flag) + 1] = replacement
            bad = subprocess.run(bad_args, cwd=self.repo, env=self.env, text=True, capture_output=True, timeout=30)
            self.assertNotEqual(bad.returncode, 0, f'accepted tampered {flag}={replacement!r}')
            self.assertIn(expected_msg, bad.stderr, f'unexpected stderr for {flag}={replacement!r}: {bad.stderr}')

        # Missing any of codegen/commands/probes in mlf-ncg build-report.json must fail verify (never skip pack_trace).
        report_path = self.build / 'build-report.json'
        good_report = report_path.read_text()
        for missing_key in ('codegen', 'commands', 'probes'):
            mutated = json.loads(good_report)
            del mutated[missing_key]
            report_path.write_text(json.dumps(mutated, indent=2) + '\n')
            bad_trace = subprocess.run(
                [sys.executable, '-B', SCRIPT, 'verify', 'root', '--backend', 'mlf-ncg', str(self.build)],
                cwd=self.repo, env=self.env, text=True, capture_output=True, timeout=30,
            )
            self.assertNotEqual(bad_trace.returncode, 0, f'accepted missing {missing_key}')
            self.assertIn(f'missing mlf-ncg trace section in build-report.json: {missing_key}', bad_trace.stderr)
        report_path.write_text(good_report)

        # Wrong backend in manifest or build report rejected.
        bad_backend = subprocess.run(
            [sys.executable, '-B', SCRIPT, 'verify-candidate', 'root', '--backend', 'llvm',
             *base_args[7:]],
            cwd=self.repo, env=self.env, text=True, capture_output=True, timeout=30,
        )
        self.assertNotEqual(bad_backend.returncode, 0)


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
        manifest = write(self.repo / 'mlf.toml', f'[executables.mlfpkg]\nmain = "{self.entry}"\n')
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
        for path in (self.repo / 'mlf.toml', self.repo / self.entry):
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

    def test_native_inputs_backend_consistency_and_legacy_absence(self):
        self.check()
        self.tc['backend'] = 'llvm'
        self.assertNotIn('backend', self.seed['toolchain'])
        self.check()
        self.seed['toolchain']['backend'] = 'mlf-ncg'
        with self.assertRaisesRegex(ValueError, 'different seed and manager backend'):
            self.check()
        self.tc['backend'] = 'mlf-ncg'
        self.check()
        for bad_tc in ({'ncg': {'path': '/tmp/ncg', 'sha256': '0' * 64}},
                       {'backend-crates': {'pkg': 'mlf-ncg'}},
                       {'backend': 'cpp-ncg'}):
            with self.subTest(bad_tc=bad_tc), mock.patch.dict(self.tc, bad_tc), self.assertRaises(ValueError):
                self.check()


def mach_o_arm64_object(payload=b''):
    cmds = struct.pack('<II', 0, 8) + payload
    return struct.pack('<8I', 0xfeedfacf, 0x100000c, 0, 1, 1, 8, 0, 0) + cmds


def bridge_measure(build, kind, argv, cwd, start, end):
    argv = list(map(str, argv))
    sample = build / 'timing/commands' / (kind + '.fixture')
    command = {'kind': kind, 'cwd': str(cwd), 'started_utc': '2026-01-01T00:00:' + start + 'Z',
               'phase': kind if kind != 'clang' else 'clang-query', 'argv': argv}
    save(sample / 'command.json', command)
    raw = {'wall_seconds': 1.0, 'user_seconds': 0.1, 'system_seconds': 0.2,
           'peak_rss_bytes': 1024, 'page_reclaims': 3, 'page_faults': 1, 'swaps': 0}
    row = dict(command, **raw, complete=True, exit_code=0, finished_utc='2026-01-01T00:00:' + end + 'Z')
    save(sample / 'result.json', row)
    write(sample / 'time.txt',
          'real 1.00\nuser 0.10\nsys 0.20\n'
          ' 1024 maximum resident set size\n'
          ' 3 page reclaims\n 1 page faults\n 0 swaps\n')
    payload = {k: row[k] for k in ('wall_seconds', 'user_seconds', 'system_seconds', 'peak_rss_bytes', 'argv')}
    with (build / 'timing/events.log').open('a') as log:
        log.write(f"START {command['started_utc']} {kind} {json.dumps(argv)}\n")
        log.write(f'END {kind} 0 {json.dumps(payload, sort_keys=True)}\n')
    return row


class BridgeVerifyTests(unittest.TestCase):
    """Exercise full verify() round-trips for llvm and mlf-ncg, including moved cache-free resume."""

    def setUp(self):
        self.verify = runpy.run_path(str(ROOT / 'tools/release/verify-bootstrap-bridge.py'))
        self.audit = self.verify['arm64_audit']
        tmp = tempfile.TemporaryDirectory(prefix='mlf-bridge-verify-')
        self.addCleanup(tmp.cleanup)
        self.base = Path(tmp.name).resolve()
        self.commit = 'a' * 40
        self.clang = write(self.base / 'host/bin/clang', '#!/bin/sh\nexit 0\n', executable=True)
        self.pkg = write(self.base / 'host/bin/pkg-config', '#!/bin/sh\nexit 0\n', executable=True)
        self.include = self.base / 'host/gmp/include'
        self.libdir = self.base / 'host/gmp/lib'
        self.gmp = write(self.include / 'gmp.h', 'GMP')
        self.library = write(self.libdir / 'libgmp.dylib', 'dynamic')
        self.flags = ['-I' + str(self.include), '-L' + str(self.libdir), '-lgmp']
        self.env = {k: '' for k in ('CPATH', 'SDKROOT', 'C_INCLUDE_PATH', 'LIBRARY_PATH',
                                    'MACOSX_DEPLOYMENT_TARGET', 'GC_INITIAL_HEAP_SIZE', 'GC_MAXIMUM_HEAP_SIZE')}
        self.env['GC_FREE_SPACE_DIVISOR'] = '1'
        self.env['MLF_BOOTSTRAP_MAX_RSS_BYTES'] = str(BUDGET)

    def _write_id_script(self, path, text):
        return write(path, f'#!/bin/sh\nprintf "{text}\\n"\n', executable=True)

    def _make_direct_stage(self, stage_dir, compiler_path, clang_path, runtime_source,
                           targets, lib_tag, runner_id, invocation_id):
        cache = stage_dir / 'cache'
        cache.mkdir(parents=True, exist_ok=True)
        probe_src = write(stage_dir / 'probe/native-target.c', '')
        probe_out = write(stage_dir / 'probe/native-target.txt', 'target\n')
        probe_err = write(stage_dir / 'probe/native-target.err', '')
        probes = [{
            'argv': [clang_path, '-O2', '-Wno-override-module', '-S', '-emit-llvm', '-x', 'c', str(probe_src), '-o', '-'],
            'stdout': str(probe_out), 'stderr': str(probe_err), 'exit_code': 0,
        }]
        runtime_obj = cache / 'runtime.o'
        runtime_obj.write_bytes(mach_o_arm64_object(b'rt-' + lib_tag.encode()))
        commands = [{
            'argv': [clang_path, '-O2', '-std=c11', '-c', runtime_source, '-o', str(runtime_obj)],
            'cwd': str(stage_dir), 'exit_code': 0,
        }]
        codegen_meta = {
            'backend': 'mlf-ncg',
            'codegen_id': 'mlf-ncg-darwin-arm64-v1',
            'target': 'darwin-arm64',
            'cpu': 'arm64-generic',
            'layout': 'mach-o-64-le-mh-object-v1',
        }
        common_meta = {
            'codegen': codegen_meta,
            'runtime_abi': 'mlf_require_runtime_v7_abi',
            'export_abi': 'boxed-crate-v1',
            'data_layout': 'e-m:o-i64:64',
            'exports_sha256': hashlib.sha256(b'exports').hexdigest(),
            'imports_sha256': hashlib.sha256(b'imports').hexdigest(),
            'constructor_tags_sha256': hashlib.sha256(b'tags').hexdigest(),
        }
        lib_key = hashlib.sha256(('lib-' + lib_tag).encode()).hexdigest()
        lib_obj = cache / lib_key / 'unit.o'
        lib_obj.parent.mkdir(parents=True, exist_ok=True)
        lib_obj.write_bytes(mach_o_arm64_object(b'lib-' + lib_tag.encode()))
        lib_id = identify(lib_obj)
        producer_id = identify(Path(compiler_path))
        codegen_rows = [{
            'backend': 'mlf-ncg', 'cached': False, 'producer': producer_id,
            'crate_id': f'pkg/lib-{lib_tag}@0.3.0:library', 'kind': 'library-object',
            'key': lib_key, 'object': lib_id, 'emitted_path': str(lib_obj), **common_meta,
        }]
        commands.append({
            'argv': [compiler_path, 'build', '--emit', 'library-object', '--object', str(lib_obj),
                     '-o', str(lib_obj.parent / 'library-out')],
            'cwd': str(stage_dir), 'exit_code': 0,
        })
        jobs = [{'kind': 'library', 'id': lib_tag}]
        for name in targets:
            key = hashlib.sha256((lib_tag + ':' + name).encode()).hexdigest()
            prog_obj = cache / key / 'program.o'
            prog_obj.parent.mkdir(parents=True, exist_ok=True)
            prog_obj.write_bytes(mach_o_arm64_object((lib_tag + ':' + name).encode()))
            prog_id = identify(prog_obj)
            binary = cache / key / 'program'
            codegen_rows.append({
                'backend': 'mlf-ncg', 'cached': False, 'producer': producer_id,
                'crate_id': f'mlf-compiler:{name}', 'kind': 'object',
                'key': key, 'object': prog_id, 'emitted_path': str(prog_obj),
                'queries': {
                    'backend': 'mlf-ncg', 'object_sha256': prog_id['sha256'],
                    'cache_source': 'retained-root',
                    'input_reused': False, 'optimized_reused': False, 'outer_cached': False,
                },
                **common_meta,
            })
            commands.append({
                'argv': [compiler_path, 'build', '--emit', 'object', '--object', str(prog_obj), '-o', str(binary)],
                'cwd': str(stage_dir), 'exit_code': 0,
            })
            commands.append({
                'argv': [clang_path, '-O2', '-lgmp', str(runtime_obj), str(lib_obj), str(prog_obj), '-o', str(binary)],
                'cwd': str(stage_dir), 'exit_code': 0,
            })
            jobs.append({'kind': 'executable', 'name': name})
        scheduler = [{'helper': runner_id, 'invocation_id': invocation_id, 'jobs': jobs}]
        return probes, codegen_rows, commands, scheduler

    def _build_fixture(self, backend='llvm', omit_llvm_toolchain_backend=False, name='case'):
        case = self.base / name
        repo = case / 'repo'
        build = repo / '.mlf-build/bootstrap-stage1'
        seed = build / 'current-seed'
        manager = build / 'manager-bootstrap'
        timing = build / 'timing'
        entry = 'package/MLF/Entry/Mlfpkg.hs'
        manifest = write(repo / 'mlf.toml', f'[executables.mlfpkg]\nmain = "{entry}"\n')
        entry_file = write(repo / entry, 'module Main where\n')
        shared_file = write(repo / 'src/Shared.hs', 'module Shared where\n')
        manifest_toml.write(repo / 'shared-sources.toml', {'modules': [{'module': 'Shared', 'path': 'src/Shared.hs'}]})
        write(repo / 'tools/shared/build.py', '# build.py\n')
        write(repo / 'tools/shared/build_native_seed.py', '# build_native_seed.py\n')
        write(repo / 'tools/shared/arm64_audit.py', '# arm64_audit.py\n')
        runtime_c = write(repo / 'runtime/mlf_runtime.c', '/* runtime */\n')
        runtime_h = write(repo / 'runtime/mlf_runtime.h', '/* header */\n')
        runner_c = write(repo / 'runtime/mlf_build_runner.c', '/* runner */\n')

        stage0_emlf = self._write_id_script(seed / 'stage0/bin/emlf', self.verify['GHC'])
        stage0_mlfpkg = self._write_id_script(seed / 'stage0/bin/mlfpkg', self.verify['GHC'])
        stage0_tests = self._write_id_script(seed / 'stage0/bin/compiler-tests', self.verify['GHC'])
        seed_emlf = self._write_id_script(seed / 'bin/emlf', self.verify['NATIVE'])
        seed_mlfpkg = self._write_id_script(seed / 'bin/mlfpkg', self.verify['NATIVE'])
        seed_runner = self._write_id_script(seed / 'bin/mlf-build-runner', '1')
        manager_mlfpkg = self._write_id_script(manager / 'bin/mlfpkg', self.verify['NATIVE'])
        manager_runner = self._write_id_script(manager / 'bin/mlf-build-runner', '1')
        timing_emlf = self._write_id_script(timing / 'bin/emlf', self.verify['NATIVE'])
        timing_clang = self._write_id_script(timing / 'bin/clang', 'wrapper')
        write(timing / 'host.txt', 'Darwin arm64 fixture\n')
        save(build / 'bridge.events.jsonl', {})  # replaced below
        events(build / 'bridge.events.jsonl', case_events(CASES[:2]))

        ghc_outputs = {'emlf': identify(stage0_emlf), 'mlfpkg': identify(stage0_mlfpkg),
                       'compiler-tests': identify(stage0_tests)}
        pair = {'emlf': identify(seed_emlf), 'mlfpkg': identify(seed_mlfpkg)}
        new_manager = identify(manager_mlfpkg)
        seed_runner_id = identify(seed_runner)
        s0_runner_id = {'path': str(seed / 'mlf-build-runner'), 'sha256': seed_runner_id['sha256']}
        clang_id = identify(self.clang)
        timing_clang_id = identify(timing_clang)
        runtime_source = str(runtime_c)

        pkg_snapshot = {'format': 1, 'packages': [{
            'path': '.', 'name': 'mlf-compiler', 'manifest': identify(manifest)['sha256'],
            'sources': {entry: identify(entry_file)['sha256']},
        }]}
        native_env = {k: '' for k in ('SDKROOT', 'MACOSX_DEPLOYMENT_TARGET', 'CPATH', 'C_INCLUDE_PATH', 'LIBRARY_PATH')}
        common_tc = {
            'system': 'Darwin', 'machine': 'arm64',
            'runtime-path': runtime_source,
            'runtime': {str(p): identify(p)['sha256'] for p in (runtime_c, runtime_h, runner_c)},
            'pkg-config': identify(self.pkg),
            'gmp': {'flags': list(self.flags),
                    'headers': {str(self.gmp): identify(self.gmp)['sha256']},
                    'libraries': {str(self.library): identify(self.library)['sha256']}},
            'native_environment': native_env,
        }
        if not (backend == 'llvm' and omit_llvm_toolchain_backend):
            common_tc['backend'] = backend

        def make_pubs(stage_dir, tools_map, kind_prefix='executable mlf-compiler:'):
            builds, pubs = [], []
            for tname, tid in tools_map.items():
                key = hashlib.sha256((str(stage_dir) + ':' + tname).encode()).hexdigest()
                art = stage_dir / 'cache' / key
                art.mkdir(parents=True, exist_ok=True)
                shutil.copy2(tid['path'], art / 'program')
                files = {'program': tid['sha256']}
                save(art / 'artifact.json', {'key': key, 'files': files})
                builds.append({'kind': kind_prefix + tname, 'key': key})
                pubs.append({'name': tname, 'key': key, 'artifact': str(art),
                             'binary': str(art / 'program'), 'files': files})
            return builds, pubs

        seed_builds, seed_pubs = make_pubs(seed, pair)
        manager_builds, manager_pubs = make_pubs(manager, {'mlfpkg': new_manager})
        seed_report = {
            'format': 1, 'implementation': 'MLF', 'complete': True, 'tests': [],
            'packages': pkg_snapshot,
            'cache_directory': str(seed / 'cache'),
            'toolchain': {**common_tc, 'implementation-identity': self.verify['GHC'],
                          'compiler': ghc_outputs['emlf'], 'manager': ghc_outputs['mlfpkg'], 'clang': clang_id},
            'build_strategies': [{'target': 'emlf'}, {'target': 'mlfpkg'}],
            'scheduler': [{'helper': s0_runner_id, 'invocation_id': 1, 'jobs': []}],
            'scheduler_results': [{'invocation_id': 1, 'complete': True, 'exit_code': 0}],
            'builds': seed_builds, 'pending-publications': seed_pubs,
        }
        manager_report = {
            'format': 1, 'implementation': 'MLF', 'complete': True, 'tests': [],
            'packages': pkg_snapshot,
            'cache_directory': str(manager / 'cache'),
            'toolchain': {**common_tc, 'implementation-identity': self.verify['NATIVE'],
                          'compiler': pair['emlf'], 'manager': pair['mlfpkg'], 'clang': timing_clang_id},
            'build_strategies': [{'target': 'mlfpkg'}],
            'scheduler': [{'helper': seed_runner_id, 'invocation_id': 2, 'jobs': []}],
            'scheduler_results': [{'invocation_id': 2, 'complete': True, 'exit_code': 0}],
            'builds': manager_builds, 'pending-publications': manager_pubs,
        }
        native_extra = {}
        bridge_extra = {}
        if backend == 'mlf-ncg':
            s_probes, s_codegen, s_cmds, s_sched = self._make_direct_stage(
                seed, ghc_outputs['emlf']['path'], clang_id['path'], runtime_source,
                ('emlf', 'mlfpkg'), 'seed', s0_runner_id, 1)
            seed_report.update(probes=s_probes, codegen=s_codegen, commands=s_cmds, scheduler=s_sched)
            native_extra['object_trace'] = self.audit.pack_trace(
                seed_report, ghc_outputs['emlf']['path'], clang_id['path'], runtime_source, libraries=1, programs=2)
            m_probes, m_codegen, m_cmds, m_sched = self._make_direct_stage(
                manager, pair['emlf']['path'], timing_clang_id['path'], runtime_source,
                ('mlfpkg',), 'manager', seed_runner_id, 2)
            manager_report.update(probes=m_probes, codegen=m_codegen, commands=m_cmds, scheduler=m_sched)
            bridge_extra['object_trace'] = self.audit.pack_trace(
                manager_report, pair['emlf']['path'], timing_clang_id['path'], runtime_source, libraries=1, programs=1)

        save(seed / 'build-report.json', seed_report)
        save(manager / 'build-report.json', manager_report)
        ghc_receipt = {
            'complete': True, 'typecheck_only': False, 'producer_host': 'GHC',
            'ghc': {'version': '9.14.1'}, 'implementation_identity': self.verify['GHC'],
            'build_driver': identify(repo / 'tools/shared/build.py'),
            'manifest_sha256': identify(repo / 'shared-sources.toml')['sha256'],
            'shared_inputs': {'Shared': identify(shared_file)},
            'outputs': ghc_outputs,
        }
        save(seed / 'stage0/receipt.json', ghc_receipt)
        native_receipt = {
            'format': 1, 'complete': True, 'source': self.commit, 'route': 'ghc-to-native', 'backend': backend,
            'commands': [{'argv': [sys.executable, '-B', str(repo / 'tools/shared/build.py'),
                                   '--bootstrap-only', '--optimization', '2', '--ghc-jobs', '4',
                                   '--build-dir', str(seed / 'stage0')],
                          'cwd': str(repo), 'exit_code': 0}],
            'inputs': [clang_id,
                       identify(repo / 'tools/shared/build_native_seed.py'),
                       identify(repo / 'runtime/mlf_build_runner.c'),
                       identify(repo / 'tools/shared/arm64_audit.py')],
            'stage0': {'identity': self.verify['GHC'], 'receipt': identify(seed / 'stage0/receipt.json'),
                       'tools': ghc_outputs, 'runner': s0_runner_id, 'runner_protocol': 1},
            'stage1': {'identity': self.verify['NATIVE'], 'report': identify(seed / 'build-report.json'),
                       'tools': pair, 'runner': seed_runner_id, 'runner_protocol': 1},
            **native_extra,
        }
        save(seed / 'bootstrap.json', native_receipt)
        bridge_receipt = {
            'complete': True, 'route': 'shared-aware-native', 'backend': backend,
            'compiler': pair['emlf']['path'], 'compiler_sha256': pair['emlf']['sha256'],
            'seed_manager_sha256': pair['mlfpkg']['sha256'], 'manager_sha256': new_manager['sha256'],
            'build_runner_sha256': identify(manager_runner)['sha256'], 'build_runner_protocol': 1,
            'build_report_sha256': identify(manager / 'build-report.json')['sha256'],
            **bridge_extra,
        }
        save(manager / 'bootstrap.json', bridge_receipt)
        ctx = {
            'commit': self.commit, 'backend': backend,
            'compiler': pair['emlf'], 'current_compiler': pair['emlf'],
            'seed_manager': pair['mlfpkg'], 'manager': new_manager,
            'clang': clang_id,
            'gc_environment': {'GC_FREE_SPACE_DIVISOR': '1', 'GC_INITIAL_HEAP_SIZE': '', 'GC_MAXIMUM_HEAP_SIZE': ''},
            'memory_budget_bytes': BUDGET, 'rss_units': 'bytes', 'time_resolution_seconds': 0.01,
        }
        save(timing / 'context.json', ctx)
        manager_argv = [repo / 'tools/release/bootstrap-manager.sh',
                        *(['--backend=mlf-ncg'] if backend == 'mlf-ncg' else []),
                        manager]
        bridge_measure(build, 'manager-bootstrap', manager_argv, repo, '01', '09')
        bridge_measure(build, 'mlf', [pair['emlf']['path'], '--emit-object'], repo, '02', '04')
        bridge_measure(build, 'clang', [clang_id['path'], '--version'], repo, '05', '06')
        return repo, build

    def _run_verify(self, repo, build, producer, expected_backend='llvm'):
        old_cwd = Path.cwd()
        which_map = {'clang': str(self.clang), 'pkg-config': str(self.pkg)}
        real_check_output = subprocess.check_output

        def fake_check_output(cmd, *args, **kwargs):
            if cmd == ['git', 'rev-parse', 'HEAD']:
                return self.commit + '\n'
            if cmd == [str(self.pkg), '--cflags', '--libs', 'gmp']:
                return shlex.join(self.flags)
            return real_check_output(cmd, *args, **kwargs)

        try:
            os.chdir(repo)
            with mock.patch.dict(os.environ, self.env), \
                 mock.patch.object(shutil, 'which', side_effect=lambda name: which_map.get(name)), \
                 mock.patch.object(subprocess, 'check_output', side_effect=fake_check_output):
                self.verify['verify'](build, producer, expected_backend)
        finally:
            os.chdir(old_cwd)

    def _move_for_resume(self, repo, build, tag):
        moved_repo = self.base / (tag + '-repo')
        moved_build = self.base / (tag + '-build')
        shutil.copytree(repo, moved_repo, ignore=shutil.ignore_patterns('.mlf-build'))
        shutil.copytree(build, moved_build)
        shutil.rmtree(moved_build / 'current-seed/cache')
        shutil.rmtree(moved_build / 'manager-bootstrap/cache')
        return moved_repo, moved_build

    def test_verify_round_trip_llvm_default_and_explicit(self):
        for omit_tc_backend in (True, False):
            with self.subTest(omit_tc_backend=omit_tc_backend):
                repo, build = self._build_fixture('llvm', omit_llvm_toolchain_backend=omit_tc_backend,
                                                  name=f'llvm-{omit_tc_backend}')
                self._run_verify(repo, build, True, 'llvm')
                moved_repo, moved_build = self._move_for_resume(repo, build, f'llvm-{omit_tc_backend}-moved')
                self._run_verify(moved_repo, moved_build, False, 'llvm')

    def test_verify_round_trip_mlf_ncg_producer_and_moved_resume(self):
        repo, build = self._build_fixture('mlf-ncg', name='ncg-ok')
        self._run_verify(repo, build, True, 'mlf-ncg')
        moved_repo, moved_build = self._move_for_resume(repo, build, 'ncg-moved')
        self._run_verify(moved_repo, moved_build, False, 'mlf-ncg')

    def test_verify_rejects_missing_or_tampered_arm64_audit_and_ncg(self):
        repo, build = self._build_fixture('llvm', name='audit-neg')
        native_path = build / 'current-seed/bootstrap.json'
        good_native = json.loads(native_path.read_text())

        # Missing 4th input (the old 3-item bug)
        short = deepcopy(good_native)
        short['inputs'] = short['inputs'][:3]
        save(native_path, short)
        with self.assertRaisesRegex(ValueError, 'current seed input bytes differ'):
            self._run_verify(repo, build, True, 'llvm')

        # Unexpected external ncg field
        with_ncg = deepcopy(good_native)
        with_ncg['ncg'] = {'path': '/tmp/ncg', 'sha256': '0' * 64}
        save(native_path, with_ncg)
        with self.assertRaisesRegex(ValueError, 'unexpected external ncg'):
            self._run_verify(repo, build, True, 'llvm')

        # Tampered arm64_audit.py bytes in repo
        save(native_path, good_native)
        audit_file = repo / 'tools/shared/arm64_audit.py'
        audit_file.write_text('# tampered\n')
        with self.assertRaisesRegex(ValueError, 'current seed input bytes differ'):
            self._run_verify(repo, build, True, 'llvm')

    def test_verify_cold_ghc_stage0_argv_validation(self):
        repo, build = self._build_fixture('llvm', name='stage0-argv')
        native_path = build / 'current-seed/bootstrap.json'
        good_native = json.loads(native_path.read_text())
        build_py = str(repo / 'tools/shared/build.py')
        stage0 = str(build / 'current-seed/stage0')

        for jobs in ('1', '2', '4'):
            ok_native = deepcopy(good_native)
            ok_native['commands'][0]['argv'] = [
                sys.executable, '-B', build_py, '--bootstrap-only',
                '--optimization', '2', '--ghc-jobs', jobs,
                '--build-dir', stage0,
            ]
            save(native_path, ok_native)
            with self.subTest(ghc_jobs=jobs):
                self._run_verify(repo, build, True, 'llvm')

        invalid_argvs = [
            ('legacy-5-arg', [sys.executable, '-B', build_py, '--bootstrap-only', '--build-dir', stage0]),
            ('optimization-0', [sys.executable, '-B', build_py, '--bootstrap-only', '--optimization', '0',
                                '--ghc-jobs', '4', '--build-dir', stage0]),
            ('missing-optimization', [sys.executable, '-B', build_py, '--bootstrap-only',
                                      '--ghc-jobs', '4', '--build-dir', stage0]),
            ('missing-ghc-jobs', [sys.executable, '-B', build_py, '--bootstrap-only',
                                  '--optimization', '2', '--build-dir', stage0]),
            ('ghc-jobs-3', [sys.executable, '-B', build_py, '--bootstrap-only', '--optimization', '2',
                            '--ghc-jobs', '3', '--build-dir', stage0]),
            ('ghc-jobs-0', [sys.executable, '-B', build_py, '--bootstrap-only', '--optimization', '2',
                            '--ghc-jobs', '0', '--build-dir', stage0]),
            ('ghc-jobs-8', [sys.executable, '-B', build_py, '--bootstrap-only', '--optimization', '2',
                            '--ghc-jobs', '8', '--build-dir', stage0]),
            ('ghc-jobs-int', [sys.executable, '-B', build_py, '--bootstrap-only', '--optimization', '2',
                              '--ghc-jobs', 4, '--build-dir', stage0]),
            ('extra-flag', [sys.executable, '-B', build_py, '--bootstrap-only', '--optimization', '2',
                            '--ghc-jobs', '4', '--build-dir', stage0, '--extra']),
            ('empty-argv0', ['', '-B', build_py, '--bootstrap-only', '--optimization', '2',
                             '--ghc-jobs', '4', '--build-dir', stage0]),
            ('non-list-argv', 'not-a-list'),
        ]
        for label, bad_argv in invalid_argvs:
            bad_native = deepcopy(good_native)
            bad_native['commands'][0]['argv'] = bad_argv
            save(native_path, bad_native)
            with self.subTest(case=label), self.assertRaisesRegex(ValueError, 'missing cold GHC invocation'):
                self._run_verify(repo, build, True, 'llvm')

        save(native_path, good_native)

    def test_verify_rejects_backend_mismatches(self):
        repo, build = self._build_fixture('llvm', name='mismatch-llvm')
        with self.assertRaisesRegex(ValueError, 'checkpoint backend context mismatch'):
            self._run_verify(repo, build, True, 'mlf-ncg')

        ncg_repo, ncg_build = self._build_fixture('mlf-ncg', name='mismatch-ncg')
        with self.assertRaisesRegex(ValueError, 'checkpoint backend context mismatch'):
            self._run_verify(ncg_repo, ncg_build, True, 'llvm')

        # Tamper individual backend fields while context matches
        for rel, key, value, pattern in (
                ('current-seed/bootstrap.json', 'backend', 'mlf-ncg', 'seed backend mismatch'),
                ('manager-bootstrap/bootstrap.json', 'backend', 'mlf-ncg', 'manager backend mismatch')):
            path = build / rel
            good = path.read_bytes()
            row = json.loads(good)
            row[key] = value
            save(path, row)
            with self.subTest(rel=rel), self.assertRaisesRegex(ValueError, pattern):
                self._run_verify(repo, build, True, 'llvm')
            path.write_bytes(good)

        # Seed vs manager toolchain backend mismatch (even with updated report hash)
        mreport_path = build / 'manager-bootstrap/build-report.json'
        mboot_path = build / 'manager-bootstrap/bootstrap.json'
        good_mr, good_mb = mreport_path.read_bytes(), mboot_path.read_bytes()
        mr = json.loads(good_mr)
        mr['toolchain']['backend'] = 'mlf-ncg'
        save(mreport_path, mr)
        mb = json.loads(good_mb)
        mb['build_report_sha256'] = identify(mreport_path)['sha256']
        save(mboot_path, mb)
        with self.assertRaisesRegex(ValueError, 'different seed and manager backend'):
            self._run_verify(repo, build, True, 'llvm')

        # Non-null backend-crates override rejected (even with updated report hash)
        mr = json.loads(good_mr)
        mr['toolchain']['backend-crates'] = {}
        save(mreport_path, mr)
        mb = json.loads(good_mb)
        mb['build_report_sha256'] = identify(mreport_path)['sha256']
        save(mboot_path, mb)
        with self.assertRaisesRegex(ValueError, 'backend-crates'):
            self._run_verify(repo, build, True, 'llvm')
        mreport_path.write_bytes(good_mr)
        mboot_path.write_bytes(good_mb)

        # Unexpected object_trace in llvm receipts rejected
        for rel, label in (('current-seed/bootstrap.json', 'seed bootstrap'),
                           ('manager-bootstrap/bootstrap.json', 'manager bootstrap')):
            path = build / rel
            good = path.read_bytes()
            row = json.loads(good)
            row['object_trace'] = {}
            save(path, row)
            with self.subTest(unexpected_trace=rel), self.assertRaisesRegex(ValueError, 'unexpected object_trace'):
                self._run_verify(repo, build, True, 'llvm')
            path.write_bytes(good)

    def test_verify_rejects_missing_and_tampered_object_trace_and_timing_argv(self):
        repo, build = self._build_fixture('mlf-ncg', name='ncg-neg')
        moved_repo, moved_build = self._move_for_resume(repo, build, 'ncg-neg-moved')

        # Missing object_trace
        for rel in ('current-seed/bootstrap.json', 'manager-bootstrap/bootstrap.json'):
            path = build / rel
            good = path.read_bytes()
            row = json.loads(good)
            del row['object_trace']
            save(path, row)
            with self.subTest(missing=rel), self.assertRaisesRegex(ValueError, 'missing object_trace'):
                self._run_verify(repo, build, True, 'mlf-ncg')
            path.write_bytes(good)

        # Tampered trace field on resume (cache stripped)
        seed_boot = moved_build / 'current-seed/bootstrap.json'
        good_sb = seed_boot.read_bytes()
        tampered = json.loads(good_sb)
        tampered['object_trace']['extra'] = True
        save(seed_boot, tampered)
        with self.assertRaisesRegex(ValueError, 'invalid object_trace'):
            self._run_verify(moved_repo, moved_build, False, 'mlf-ncg')
        tampered = json.loads(good_sb)
        tampered['object_trace']['commands'].pop()
        save(seed_boot, tampered)
        with self.assertRaises(ValueError):
            self._run_verify(moved_repo, moved_build, False, 'mlf-ncg')
        seed_boot.write_bytes(good_sb)

        # Tampered report codegen cached flag on resume (even with updated report hash)
        seed_rep = moved_build / 'current-seed/build-report.json'
        good_sr = seed_rep.read_bytes()
        sr = json.loads(good_sr)
        sr['codegen'][0]['cached'] = True
        save(seed_rep, sr)
        re_signed = json.loads(good_sb)
        re_signed['stage1']['report']['sha256'] = identify(seed_rep)['sha256']
        save(seed_boot, re_signed)
        with self.assertRaisesRegex(ValueError, 'cached row'):
            self._run_verify(moved_repo, moved_build, False, 'mlf-ncg')
        seed_rep.write_bytes(good_sr)
        seed_boot.write_bytes(good_sb)

        # Tampered on-disk object bytes caught on producer=True
        obj_path = Path(json.loads(good_sb)['object_trace']['units'][0]['object']['path'])
        good_obj = obj_path.read_bytes()
        obj_path.write_bytes(mach_o_arm64_object(b'tampered-object'))
        with self.assertRaisesRegex(ValueError, 'wrong published object digest'):
            self._run_verify(repo, build, True, 'mlf-ncg')
        obj_path.write_bytes(good_obj)

        # Wrong manager-bootstrap timing argv (missing --backend=mlf-ncg)
        cmd_path = build / 'timing/commands/manager-bootstrap.fixture/command.json'
        res_path = build / 'timing/commands/manager-bootstrap.fixture/result.json'
        good_cmd, good_res = cmd_path.read_bytes(), res_path.read_bytes()
        cmd = json.loads(good_cmd)
        res = json.loads(good_res)
        cmd['argv'] = [a for a in cmd['argv'] if a != '--backend=mlf-ncg']
        res['argv'] = cmd['argv']
        save(cmd_path, cmd)
        save(res_path, res)
        with self.assertRaisesRegex(ValueError, 'measurement identifies another manager build'):
            self._run_verify(repo, build, True, 'mlf-ncg')
        cmd_path.write_bytes(good_cmd)
        res_path.write_bytes(good_res)

        # CLI --backend validation
        cli = subprocess.run([sys.executable, '-B', str(ROOT / 'tools/release/verify-bootstrap-bridge.py'),
                              str(build), 'producer', '--backend', 'cpp-ncg'],
                             capture_output=True, text=True)
        self.assertNotEqual(cli.returncode, 0)
        self.assertIn('invalid choice', cli.stderr)


if __name__ == '__main__':
    unittest.main()
