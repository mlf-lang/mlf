"""Test checkpoint transport using small, local control inputs, without releasing a candidate."""
import hashlib
import io
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tarfile
import tempfile
import unittest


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

    def root(self):
        build = self.build
        write(build / 'bin/mlf-build-runner', 'fixture helper', executable=True)
        dependency = write(build / 'cache/.queries/builtin-prelude/hash/unit.mlfci', 'fixture prelude')
        publications = []
        for tool in ('emlf', 'mlfpkg'):
            key = hashlib.sha256(tool.encode()).hexdigest()
            target = build / 'cache' / key
            program = write(build / 'bin' / tool, 'fixture ' + tool, executable=True)
            target.mkdir(parents=True)
            shutil.copy2(program, target / 'program')
            for member in ('unit.mlfci', 'unit.mlfco', 'program.ll'):
                write(target / member, tool + ' ' + member)
            save(target / 'dependency-files.json', {str(dependency): identify(dependency)['sha256']})
            files = {p.name: identify(p)['sha256'] for p in target.iterdir()}
            save(target / 'artifact.json', {'key': key, 'files': files})
            publications.append({'name': tool, 'key': key, 'artifact': str(target),
                                 'binary': str(target / 'program'), 'files': files})
        save(build / 'build-report.json', {
            'complete': True, 'implementation': 'MLF', 'cache_directory': str(build / 'cache'),
            'pending-publications': publications,
            'builds': [{'kind': 'executable mlf-compiler:' + p['name'], 'key': p['key']} for p in publications]})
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
        return dependency

    def test_root_round_trip_to_original_path(self):
        dependency = self.root()
        self.checkpoint('pack', 'root')
        self.checkpoint('restore', 'root', self.destination, error=True)
        shutil.rmtree(self.build)
        self.checkpoint('restore', 'root', GITHUB_RUN_ATTEMPT='3', MLF_BOOTSTRAP_PRODUCER_ATTEMPT='2')
        self.assertEqual(dependency.read_text(), 'fixture prelude')
        self.assertEqual((self.build / 'checkpoint-evidence/root-framework.json').read_bytes(), self.framework.read_bytes())
        for name in ('emlf', 'mlfpkg', 'mlf-build-runner'):
            self.assertTrue(os.access(self.build / 'bin' / name, os.X_OK))

    def test_root_requires_checked_publication_bytes_and_complete_receipts(self):
        dependency = self.root()
        for path, wrong, message in (
                (dependency, 'changed checked prelude', 'root content mismatch'),
                (self.build / 'bin/mlfpkg', 'other binary', 'root content mismatch'),
                (self.build / 'timing/commands/mlf.fixture/time.txt', ' 1025 maximum resident set size', 'raw RSS'),
                (self.framework, self.framework.read_text().replace('"pass"', '"fail"'), 'framework evidence'),
                (self.framework, self.framework.read_text().replace('.mlf-build/bootstrap-stage1', 'elsewhere'), 'another build')):
            with self.subTest(path=path, expected=message):
                good = path.read_bytes()
                path.write_text(wrong)
                self.assertIn(message, self.checkpoint('pack', 'root', error=True).stderr)
                self.assertFalse(self.transfer.exists())
                path.write_bytes(good)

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


if __name__ == '__main__':
    unittest.main()
