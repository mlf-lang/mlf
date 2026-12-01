#!/usr/bin/env python3
"""Exercise the hosted suite handoff through its producer and consumer commands."""
import concurrent.futures
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest
import zipfile

import backend_suite_cache as suite


def checksum(data):
    return hashlib.sha256(data).hexdigest()


@unittest.skipUnless(os.name == 'posix', 'the hosted suite runs on POSIX')
class BackendSuiteCacheTests(unittest.TestCase):
    def setUp(self):
        self.root = Path(self.enterContext(tempfile.TemporaryDirectory())).resolve()
        self.cache = self.root / '.mlf-build/cache'
        self.archive = self.root / 'suite.zip'
        self.report = self.root / 'build/build-report.json'
        self.output = self.root / 'outputs'
        self.keys = [checksum(kind.encode()) for kind in ('checked', 'assembled')]
        tool_dir = self.root / '.mlf-build/shared-ghc/bin'
        tool_dir.mkdir(parents=True)
        toolchain = {}
        for kind, name in [('manager', 'mlfpkg'), ('compiler', 'emlf'), ('clang', 'clang'), ('pkg-config', 'pkg-config')]:
            tool = tool_dir / name
            tool.write_bytes(name.encode())
            tool.chmod(0o755)
            toolchain[kind] = dict(path=str(tool), sha256=checksum(tool.read_bytes()))
        self.env = dict(os.environ, PATH=str(tool_dir) + os.pathsep + os.environ['PATH'],
                        GITHUB_REPOSITORY='test/mlf', GITHUB_SHA='a'*40, GITHUB_RUN_ID='77',
                        GITHUB_RUN_ATTEMPT='1', RUNNER_OS='Linux', RUNNER_ARCH='X64', ImageVersion='test',
                        GITHUB_WORKSPACE=str(self.root), GITHUB_OUTPUT=str(self.output))
        entries = [{'unit.mlfci': b'checked'}, {'program': b'#!/bin/sh\necho suite-ok\n', 'program.ll': b'ir'}]
        decisions = []
        for key, contents, kind in zip(self.keys, entries, ('crate test/library', 'executable mlf-tests:backends')):
            entry = self.cache / key
            entry.mkdir(parents=True)
            files = {}
            for filename, payload in contents.items():
                (entry / filename).write_bytes(payload)
                files[filename] = checksum(payload)
            (entry / 'artifact.json').write_text(json.dumps(dict(key=key, inputs={}, files=files)))
            decisions.append(dict(key=key, kind=kind, cached=False))
        publication = dict(name='backends', key=key, artifact=str(entry), binary=str(entry/'program'), files=files)
        published = self.report.parent / 'bin/backends'
        published.parent.mkdir(parents=True)
        shutil.copyfile(entry/'program', published)
        self.build = dict(complete=True, implementation='MLF', format=1, cache_directory=str(self.cache),
                          toolchain=toolchain, builds=decisions, **{'pending-publications': [publication]})
        self.report.write_text(json.dumps(self.build))

    def cli(self, *args, error=None, env=None):
        python = [sys.executable, '-B']
        if sys.flags.optimize:
            python.append('-O')
        result = subprocess.run([*python, suite.__file__, *args], cwd=self.root, env=env or self.env,
                                capture_output=True, text=True)
        if error is not None:
            self.assertNotEqual(result.returncode, 0)
            self.assertIn(error, result.stderr)
            return
        self.assertEqual(result.returncode, 0, result.stderr)
        return json.loads(result.stdout)

    def handoff(self):
        saved = self.cli('pack', self.report, self.archive)
        self.assertEqual(saved['sha256'], checksum(self.archive.read_bytes()))
        self.assertEqual(self.output.read_text().splitlines(),
                         ['suite_digest=' + saved['sha256'], 'suite_attempt=' + self.env['GITHUB_RUN_ATTEMPT']])
        shutil.rmtree(self.cache)
        return saved['sha256']

    def test_independent_cache_repeated_and_concurrent_imports(self):
        seal = self.handoff()
        with zipfile.ZipFile(self.archive) as archive:
            self.assertEqual(archive.read('build-report.json'), self.report.read_bytes())
        with concurrent.futures.ThreadPoolExecutor(max_workers=2) as pool:
            receipts = list(pool.map(lambda _: self.cli('restore', self.archive, seal, self.cache), range(2)))
        self.assertEqual(sum(row['imported'] for row in receipts), 2)
        self.assertEqual(sum(row['existing'] for row in receipts), 2)
        program = self.cache / self.keys[1] / 'program'
        self.assertEqual(subprocess.check_output([program]), b'suite-ok\n')
        self.assertEqual((self.cache/self.keys[0]/'unit.mlfci').read_bytes(), b'checked')
        program.write_bytes(b'previous manager-owned entry')
        self.assertEqual(self.cli('restore', self.archive, seal, self.cache)['existing'], 2)
        self.assertEqual(program.read_bytes(), b'previous manager-owned entry')

    def test_incomplete_or_damaged_producer_never_publishes(self):
        self.build['complete'] = False
        self.report.write_text(json.dumps(self.build))
        self.cli('pack', self.report, self.archive, error='incomplete manager build')
        self.assertFalse(self.archive.exists())
        self.build['complete'] = True
        self.report.write_text(json.dumps(self.build))
        first = self.cache/self.keys[0]/'unit.mlfci'
        first.write_bytes(b'damage')
        self.cli('pack', self.report, self.archive, error='cache file digest mismatch')
        self.assertFalse(self.archive.exists())
        first.write_bytes(b'checked')
        seal = self.cli('pack', self.report, self.archive)['sha256']
        self.cli('pack', self.report, self.archive, error='archive already exists')
        self.assertEqual(seal, checksum(self.archive.read_bytes()))

    def test_missing_archive_transport_context_compiler_and_destination(self):
        seal = self.handoff()
        self.cli('restore', self.root/'missing', seal, self.cache, error='missing regular file')
        self.cli('restore', self.archive, '0'*64, self.cache, error='transport digest mismatch')
        for field in ('GITHUB_RUN_ID', 'GITHUB_SHA', 'GITHUB_REPOSITORY',
                      'RUNNER_ARCH', 'RUNNER_OS', 'ImageVersion'):
            with self.subTest(field=field):
                self.cli('restore', self.archive, seal, self.cache, error='producer context differs',
                         env=dict(self.env, **{field: 'other'}))
        self.cli('restore', self.archive, seal, self.root/'other-cache', error='manager cache path differs')
        Path(self.build['toolchain']['compiler']['path']).write_bytes(b'changed compiler')
        self.cli('restore', self.archive, seal, self.cache, error='compiler differs from producer')
        self.assertFalse(self.cache.exists())

    def test_rerun_uses_issuing_attempt_with_same_run_identity(self):
        self.env['GITHUB_RUN_ATTEMPT'] = '2'
        seal = self.handoff()
        rerun = dict(self.env, GITHUB_RUN_ATTEMPT='10')
        args = ('restore', self.archive, seal, self.cache)
        self.cli(*args, env=rerun, error='producer context differs')
        self.cli(*args, '--producer-attempt', '1', env=rerun, error='producer context differs')
        for value in ('0', '11', '-2', '2.0', '02', ''):
            with self.subTest(attempt=value):
                self.cli(*args, '--producer-attempt', value, env=rerun, error='invalid producer attempt')
        self.cli(*args, '--producer-attempt', '2', env=dict(rerun, GITHUB_RUN_ID='78'),
                 error='producer context differs')
        self.cli(*args, '--producer-attempt', '2', env=dict(rerun, GITHUB_RUN_ATTEMPT='invalid'),
                 error='invalid current run attempt')
        self.assertFalse(self.cache.exists())
        self.assertEqual(self.cli(*args, '--producer-attempt', '2', env=rerun)['imported'], 2)

    def test_damaged_member_stamp_report_and_unexpected_content_leave_no_entries(self):
        self.handoff()
        with zipfile.ZipFile(self.archive) as archive:
            original = {n: archive.read(n) for n in archive.namelist()}
        for name, error in [(self.keys[1]+'/program', 'cache file digest mismatch'),
                            (self.keys[0]+'/artifact.json', 'cache stamp digest mismatch'),
                            ('build-report.json', 'report digest mismatch'), ('extra', 'unexpected or duplicate')]:
            with self.subTest(name=name):
                entries = dict(original, **{name: b'changed'})
                with zipfile.ZipFile(self.archive, 'w') as archive:
                    for member, raw in entries.items():
                        archive.writestr(member, raw)
                self.cli('restore', self.archive, checksum(self.archive.read_bytes()), self.cache, error=error)
                self.assertFalse(any((self.cache/key).exists() for key in self.keys))

    def test_publication_must_match_stamped_program_and_manager_decision(self):
        publication, = self.build['pending-publications']
        publication['files']['program'] = '0'*64
        self.report.write_text(json.dumps(self.build))
        self.cli('pack', self.report, self.archive, error='published backends digest mismatch')
        self.build['builds'].pop()
        self.report.write_text(json.dumps(self.build))
        self.cli('pack', self.report, self.archive, error='missing backends build decision')


if __name__ == '__main__':
    unittest.main()
