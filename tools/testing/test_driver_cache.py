#!/usr/bin/env python3
"""Round-trip the preparation receipt, directory layout and downloaded file modes."""
import concurrent.futures
import copy
import hashlib
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

import driver_cache as cache


def write(path, value):
    path.write_text(json.dumps(value) + '\n')
    return hashlib.sha256(path.read_bytes()).hexdigest()


class DriverCacheTests(unittest.TestCase):
    def setUp(self):
        self.root = Path(self.enterContext(tempfile.TemporaryDirectory())).resolve()
        self.source = self.root / 'build-cache'
        self.snapshot = self.root / 'snapshot'
        self.dest = self.root / 'restored-cache'
        self.report = self.root / 'verification.json'
        self.build_report = self.root / 'build-report.json'
        self.source.mkdir()
        builds = []
        drivers = {}
        for name in ('RuntimeDriver', 'LLVMDriver'):
            stages = {}
            products = {'llvm': (f'crate {name} LLVM', 'program.ll'), 'object': ('LLVM object', 'program.o'),
                        'linked': ('test native link', 'program'), 'runtime': ('test driver C object', 'object.o')}
            if name == 'RuntimeDriver':
                products['trace'] = ('test driver C object', 'object.o')
            for stage, (kind, filename) in products.items():
                label = 'shared-runtime' if stage == 'runtime' else name + '-' + stage
                key = hashlib.sha256(label.encode()).hexdigest()
                directory = self.source / key
                directory.mkdir(exist_ok=True)
                product = directory / filename
                product.write_bytes(b'#!/bin/sh\necho driver-ok\n' if stage == 'linked' else label.encode())
                if stage == 'linked':
                    product.chmod(0o755)
                files = {filename: hashlib.sha256(product.read_bytes()).hexdigest()}
                stamp_hash = write(directory / 'artifact.json', {'key': key, 'inputs': {'label': label}, 'files': files})
                (directory / 'unrelated-file').write_text('exclude me')
                row = {'key': key, 'kind': kind, 'cached': any(b['key'] == key for b in builds)}
                builds.append(row)
                stages[stage] = dict(row, directory=str(directory), files=files, artifact_sha256=stamp_hash)
            drivers[name] = {'frontend': 'crate', 'artifacts': stages, 'sha256': stages['linked']['files']['program'],
                             'llvm_sha256': stages['llvm']['files']['program.ll']}
        build = {'implementation': 'MLF', 'complete': True, 'format': 1,
                 'cache_directory': str(self.source), 'builds': builds}
        self.prepared = {'complete': True, 'group': 'backend-prepare', 'scope': 'preparation', 'drivers': drivers,
                         'driver_build': {'path': str(self.build_report), 'sha256': write(self.build_report, build)}}
        write(self.report, self.prepared)
        self.linked = drivers['RuntimeDriver']['artifacts']['linked']['key']

    def cli(self, *args):
        result = subprocess.run([sys.executable, '-B', cache.__file__, *args], text=True, capture_output=True)
        self.assertEqual(result.returncode, 0, result.stderr)
        return json.loads(result.stdout)

    def test_round_trip_shared_stage_and_executable_after_download(self):
        self.assertEqual(self.cli('export', '--report', self.report, '--output', self.snapshot), {'exported': 8})
        (self.snapshot / self.linked / 'program').chmod(0o644)
        result = self.cli('import', '--snapshot', self.snapshot, '--cache', self.dest)
        self.assertEqual(result['misses'], [])
        self.assertEqual(set(result['imported']), {p.name for p in self.source.iterdir()})
        for key in result['imported']:
            before, after = self.source / key, self.dest / key
            self.assertEqual({p.name for p in after.iterdir()}, {p.name for p in before.iterdir()} - {'unrelated-file'})
            for p in after.iterdir():
                self.assertEqual(p.read_bytes(), (before / p.name).read_bytes())
        if os.name == 'posix':
            self.assertEqual(subprocess.check_output([self.dest / self.linked / 'program']), b'driver-ok\n')

    def test_concurrent_and_repeated_imports_preserve_existing_entries(self):
        cache.export(self.report, self.snapshot)
        with concurrent.futures.ThreadPoolExecutor(2) as pool:
            results = list(pool.map(lambda _: cache.restore(self.snapshot, self.dest), range(2)))
        self.assertEqual(sum(len(r['imported']) for r in results), 8)
        self.assertFalse(any(r['misses'] for r in results))
        binary = self.dest / self.linked / 'program'
        binary.write_text('existing entry for the builder to validate')
        again = cache.restore(self.snapshot, self.dest)
        self.assertEqual(len(again['existing']), 8)
        self.assertEqual(binary.read_text(), 'existing entry for the builder to validate')

    def test_damaged_entries_and_unavailable_snapshot_fall_back(self):
        self.assertTrue(cache.restore(self.snapshot, self.dest)['misses'])
        cache.export(self.report, self.snapshot)
        (self.snapshot / self.linked / 'program').write_bytes(b'corrupt')
        stamp_key = self.prepared['drivers']['LLVMDriver']['artifacts']['llvm']['key']
        (self.snapshot / stamp_key / 'artifact.json').write_text('{}')
        result = cache.restore(self.snapshot, self.dest)
        self.assertEqual(len(result['imported']), 6)
        self.assertEqual(len(result['misses']), 2)
        self.assertFalse((self.dest / self.linked).exists())
        self.assertFalse((self.dest / stamp_key).exists())

    def test_untrusted_names_and_links_do_not_escape_cache(self):
        cache.export(self.report, self.snapshot)
        manifest_path = self.snapshot / 'manifest.json'
        manifest = cache.read(manifest_path)
        key = self.linked
        witness = self.root / 'outside'
        witness.write_bytes(b'untouched')
        stamp = self.snapshot / key / 'artifact.json'
        saved = cache.read(stamp)
        saved['files'] = {'../../outside': hashlib.sha256(witness.read_bytes()).hexdigest()}
        manifest['artifacts'][key] = write(stamp, saved)
        manifest['artifacts']['../outside'] = 'a' * 64
        write(manifest_path, manifest)
        result = cache.restore(self.snapshot, self.dest)
        self.assertEqual(len(result['misses']), 2)
        self.assertFalse((self.dest / key).exists())
        self.assertEqual(witness.read_bytes(), b'untouched')

    @unittest.skipUnless(os.name == 'posix', 'symlink test needs unprivileged symlinks')
    def test_symlinked_file_and_directory_are_misses(self):
        cache.export(self.report, self.snapshot)
        before = self.source / self.linked
        after = self.snapshot / self.linked
        (after / 'program').unlink()
        (after / 'program').symlink_to(before / 'program')
        other = self.prepared['drivers']['LLVMDriver']['artifacts']['llvm']['key']
        (self.snapshot / other).rename(self.root / 'external-key')
        (self.snapshot / other).symlink_to(self.root / 'external-key', target_is_directory=True)
        result = cache.restore(self.snapshot, self.dest)
        self.assertEqual(len(result['misses']), 2)
        self.assertFalse((self.dest / self.linked).exists())
        self.assertFalse((self.dest / other).exists())

    def test_only_complete_preparation_can_export(self):
        for fields in ({'complete': False}, {'scope': 'full'}, {'group': 'backend-native'}):
            with self.subTest(fields=fields):
                write(self.report, {**self.prepared, **fields})
                with self.assertRaisesRegex(ValueError, 'completed backend-prepare preparation'):
                    cache.export(self.report, self.snapshot)
                self.assertFalse(self.snapshot.exists())
        build = cache.read(self.build_report)
        build['complete'] = False
        incomplete_hash = write(self.build_report, build)
        for expected_hash, message in ((self.prepared['driver_build']['sha256'], 'digest mismatch'),
                                       (incomplete_hash, 'completed manager driver build')):
            value = {**self.prepared, 'driver_build': {'path': str(self.build_report), 'sha256': expected_hash}}
            write(self.report, value)
            with self.assertRaisesRegex(ValueError, message):
                cache.export(self.report, self.snapshot)
            self.assertFalse(self.snapshot.exists())

    def test_frontend_must_match_the_recorded_llvm_build(self):
        for frontend in ('source', 'unknown'):
            with self.subTest(frontend=frontend):
                prepared = copy.deepcopy(self.prepared)
                prepared['drivers']['LLVMDriver']['frontend'] = frontend
                write(self.report, prepared)
                with self.assertRaises(ValueError):
                    cache.export(self.report, self.snapshot)
                self.assertFalse(self.snapshot.exists())

    def test_source_driver_receipts_still_round_trip(self):
        build = cache.read(self.build_report)
        for name, driver in self.prepared['drivers'].items():
            driver['frontend'] = 'source'
            llvm = driver['artifacts']['llvm']
            next(row for row in build['builds'] if row['key'] == llvm['key'])['kind'] = f'source {name} LLVM'
            llvm['kind'] = f'source {name} LLVM'
        self.prepared['driver_build']['sha256'] = write(self.build_report, build)
        write(self.report, self.prepared)
        self.assertEqual(cache.export(self.report, self.snapshot), {'exported': 8})
        self.assertFalse(cache.restore(self.snapshot, self.dest)['misses'])

    def test_mismatched_artifact_identity_or_bytes_cannot_publish(self):
        for field, change in [('directory', str(self.source)), ('key', '../escape'),
                              ('artifact_sha256', 'f' * 64), ('cached', True), ('files', {'unexpected': '0'*64})]:
            with self.subTest(field=field):
                value = copy.deepcopy(self.prepared)
                value['drivers']['RuntimeDriver']['artifacts']['linked'][field] = change
                write(self.report, value)
                with self.assertRaises(ValueError):
                    cache.export(self.report, self.snapshot)
                self.assertFalse(self.snapshot.exists())
        write(self.report, self.prepared)
        (self.source / self.linked / 'program').write_bytes(b'changed')
        with self.assertRaisesRegex(ValueError, 'artifact file digest mismatch'):
            cache.export(self.report, self.snapshot)
        self.assertFalse(self.snapshot.exists())


class DriverCacheKeyTests(unittest.TestCase):
    def setUp(self):
        self.root = Path(self.enterContext(tempfile.TemporaryDirectory())).resolve()
        self.repo = self.root / 'repo'
        self.toolset = self.root / 'toolset'
        self.host_bin = self.root / 'host-bin'
        self.gc_prefix = self.root / 'bdw-gc'
        self.sys_lib = self.root / 'sys-lib'
        for d in (self.repo, self.toolset, self.host_bin, self.gc_prefix / 'include/gc',
                  self.gc_prefix / 'lib', self.sys_lib):
            d.mkdir(parents=True)

        self.write_repo('bootstrap/RuntimeDriver.emlf', 'module RuntimeDriver where\nmain = return ()\n')
        self.write_repo('bootstrap/LLVMDriver.emlf', 'module LLVMDriver where\nmain = return ()\n')
        self.write_repo('bootstrap/mlf-package.json', json.dumps({
            'format': 1, 'name': 'mlf-backend-drivers', 'version': '0.3.0',
            'dependencies': {'mlf-foundation': {'path': '../libraries/mlf-foundation'}},
            'executables': {
                'runtime': {'main': 'RuntimeDriver.emlf', 'dependencies': ['mlf-foundation']},
                'llvm': {'main': 'LLVMDriver.emlf', 'dependencies': ['mlf-foundation']},
            },
        }) + '\n')
        self.write_repo('libraries/mlf-foundation/mlf-package.json', json.dumps({
            'format': 1, 'name': 'mlf-foundation', 'version': '0.3.0',
            'dependencies': {'mlf-leaf': {'path': '../mlf-leaf'}},
            'library': {'modules': {'Bootstrap.Base': 'Bootstrap/Base.hs'}},
        }) + '\n')
        self.write_repo('libraries/mlf-foundation/Bootstrap/Base.hs', 'module Bootstrap.Base where\n')
        self.write_repo('libraries/mlf-leaf/mlf-package.json', json.dumps({
            'format': 1, 'name': 'mlf-leaf', 'version': '0.3.0',
            'library': {'modules': {'Leaf': 'Leaf.hs'}},
        }) + '\n')
        self.write_repo('libraries/mlf-leaf/Leaf.hs', 'module Leaf where\n')
        self.write_repo('runtime/mlf_runtime.c', 'int mlf_runtime(void) { return 0; }\n')
        self.write_repo('runtime/mlf_runtime_core.c', 'int mlf_core(void) { return 0; }\n')
        self.write_repo('runtime/mlf_runtime_sys.c', 'int mlf_sys(void) { return 0; }\n')
        self.write_repo('runtime/mlf_runtime.h', '#define MLF_RT 1\n')
        self.write_repo('tests/native/native_trace.c', 'int mlf_trace(void) { return 0; }\n')
        self.write_repo('tools/release/native-environment.sh', '#!/bin/sh\n')
        self.write_repo('tools/testing/driver_cache.py', '# driver cache\n')
        self.write_repo('.github/actions/prepare-backend-drivers/action.yml', 'name: drivers\n')
        self.write_repo('docs/unrelated.md', 'unrelated documentation\n')

        for name in ('emlf', 'mlfpkg', 'compiler-tests', 'mlf-build-runner'):
            p = self.toolset / name
            p.write_text(f'#!/bin/sh\necho {name}\n')
            p.chmod(0o755)
        (self.sys_lib / 'libgmp.a').write_bytes(b'gmp-archive-v1')
        (self.sys_lib / 'libgc-real.a').write_bytes(b'gc-archive-v1')
        (self.gc_prefix / 'include/gc.h').write_text('#define GC_H 1\n')
        (self.gc_prefix / 'include/gc/gc_version.h').write_text('#define GC_VER 1\n')
        (self.gc_prefix / 'lib/libgc.a').symlink_to(self.sys_lib / 'libgc-real.a')

        clang = self.host_bin / 'clang'
        clang.write_text(
            '#!/bin/sh\n'
            f'if [ "$1" = "-print-file-name=libgmp.a" ]; then printf "%s\\n" "{self.sys_lib}/libgmp.a"; exit 0; fi\n'
            'printf "%s\\n" "${1#-print-file-name=}"\n'
        )
        clang.chmod(0o755)
        pkg_config = self.host_bin / 'pkg-config'
        pkg_config.write_text('#!/bin/sh\necho 1.0\n')
        pkg_config.chmod(0o755)

        self.env = {
            'PATH': str(self.host_bin) + os.pathsep + os.environ.get('PATH', ''),
            'RUNNER_OS': 'Linux',
            'RUNNER_ARCH': 'X64',
            'MLF_GC_PREFIX': str(self.gc_prefix),
            'GITHUB_SHA': 'a' * 40,
        }

    def write_repo(self, rel, text):
        p = self.repo / rel
        p.parent.mkdir(parents=True, exist_ok=True)
        p.write_text(text)
        return p

    def key(self, env_updates=None):
        env = dict(self.env, **(env_updates or {}))
        return cache.compute_key(self.repo, self.toolset, env=env)

    def test_key_reuses_across_different_commits_and_unrelated_edits(self):
        base = self.key()
        self.assertRegex(base['key'], r'^backend-drivers-v2-Linux-X64-[0-9a-f]{64}$')
        self.assertEqual(base['gc_headers'], 2)
        self.assertEqual(base['native_libraries'], 1)
        # Different GITHUB_SHA and unrelated repository edits keep the exact key.
        self.write_repo('docs/unrelated.md', 'edited docs only\n')
        self.write_repo('tests/Tests/BackendSuite.emlf', 'unrelated suite file\n')
        same = self.key({'GITHUB_SHA': 'b' * 40})
        self.assertEqual(same['key'], base['key'])

        gh_out = self.root / 'github_output.txt'
        proc = subprocess.run(
            [sys.executable, '-B', cache.__file__, 'key', '--root', str(self.repo),
             '--toolset', str(self.toolset), '--github-output', str(gh_out)],
            env=self.env, text=True, capture_output=True, check=True,
        )
        cli_result = json.loads(proc.stdout)
        self.assertEqual(cli_result['key'], base['key'])
        self.assertEqual(gh_out.read_text(), f"key={base['key']}\n")

    def test_any_driver_source_runtime_toolchain_or_env_change_invalidates_key(self):
        base = self.key()['key']
        mutations = [
            ('driver-main', lambda: self.write_repo('bootstrap/LLVMDriver.emlf', 'module LLVMDriver where\n-- edit\n')),
            ('direct-lib', lambda: self.write_repo('libraries/mlf-foundation/Bootstrap/Base.hs', '-- edit\n')),
            ('transitive-lib', lambda: self.write_repo('libraries/mlf-leaf/Leaf.hs', '-- edit\n')),
            ('manifest', lambda: self.write_repo('bootstrap/mlf-package.json',
                (self.repo / 'bootstrap/mlf-package.json').read_text() + '\n')),
            ('runtime-c', lambda: self.write_repo('runtime/mlf_runtime.c', 'int mlf_runtime(void) { return 1; }\n')),
            ('runtime-core-c', lambda: self.write_repo('runtime/mlf_runtime_core.c', 'int mlf_core(void) { return 1; }\n')),
            ('runtime-sys-c', lambda: self.write_repo('runtime/mlf_runtime_sys.c', 'int mlf_sys(void) { return 1; }\n')),
            ('runtime-h', lambda: self.write_repo('runtime/mlf_runtime.h', '#define MLF_RT 2\n')),
            ('trace-c', lambda: self.write_repo('tests/native/native_trace.c', 'int mlf_trace(void) { return 1; }\n')),
            ('env-script', lambda: self.write_repo('tools/release/native-environment.sh', '#!/bin/sh\n# edit\n')),
            ('cache-script', lambda: self.write_repo('tools/testing/driver_cache.py', '# edit\n')),
            ('action-yml', lambda: self.write_repo('.github/actions/prepare-backend-drivers/action.yml', 'name: v2\n')),
            ('emlf', lambda: (self.toolset / 'emlf').write_text('#!/bin/sh\necho emlf-v2\n')),
            ('compiler-tests', lambda: (self.toolset / 'compiler-tests').write_text('#!/bin/sh\necho ct-v2\n')),
            ('runner', lambda: (self.toolset / 'mlf-build-runner').write_text('#!/bin/sh\necho runner-v2\n')),
            ('clang', lambda: (self.host_bin / 'clang').write_text((self.host_bin / 'clang').read_text() + '# v2\n')),
            ('gc-header', lambda: (self.gc_prefix / 'include/gc/gc_version.h').write_text('#define GC_VER 2\n')),
            ('gc-archive', lambda: (self.sys_lib / 'libgc-real.a').write_bytes(b'gc-archive-v2')),
            ('libgmp', lambda: (self.sys_lib / 'libgmp.a').write_bytes(b'gmp-archive-v2')),
        ]
        for label, mutate in mutations:
            with self.subTest(mutation=label):
                self.setUp()
                before = self.key()['key']
                mutate()
                self.assertNotEqual(self.key()['key'], before, f'{label} did not invalidate driver cache key')

        self.setUp()
        before = self.key()['key']
        self.assertNotEqual(self.key({'CPATH': '/custom/include'})['key'], before)
        self.assertNotEqual(self.key({'RUNNER_ARCH': 'ARM64'})['key'], before)

    def test_missing_or_escaped_inputs_fail_closed(self):
        with self.assertRaisesRegex(ValueError, 'MLF_GC_PREFIX'):
            self.key({'MLF_GC_PREFIX': ''})
        (self.toolset / 'compiler-tests').unlink()
        with self.assertRaisesRegex(ValueError, 'missing regular file'):
            self.key()
        self.setUp()
        outside = self.root / 'outside.hs'
        outside.write_text('module Outside where\n')
        self.write_repo('libraries/mlf-leaf/mlf-package.json', json.dumps({
            'format': 1, 'name': 'mlf-leaf', 'version': '0.3.0',
            'library': {'modules': {'Leaf': '../../../outside.hs'}},
        }) + '\n')
        with self.assertRaisesRegex(ValueError, 'escapes repository root'):
            self.key()

    @unittest.skipUnless(os.name == 'posix', 'symlink test needs unprivileged symlinks')
    def test_symlinked_repo_driver_source_fails_closed(self):
        target = self.root / 'external.hs'
        target.write_text('module Leaf where\n')
        leaf = self.repo / 'libraries/mlf-leaf/Leaf.hs'
        leaf.unlink()
        leaf.symlink_to(target)
        with self.assertRaisesRegex(ValueError, 'noncanonical or symlinked'):
            self.key()

    def test_real_repository_driver_closure_resolves(self):
        repo_root = Path(__file__).resolve().parents[2]
        files = cache.driver_source_files(repo_root)
        self.assertIn('bootstrap/mlf-package.json', files)
        self.assertIn('bootstrap/RuntimeDriver.emlf', files)
        self.assertIn('bootstrap/LLVMDriver.emlf', files)
        self.assertIn('runtime/mlf_runtime.c', files)
        self.assertIn('tests/native/native_trace.c', files)
        self.assertIn('.github/actions/prepare-backend-drivers/action.yml', files)
        self.assertNotIn('tests/Tests/BackendSuite.emlf', files)
        self.assertNotIn('docs/ci.md', files)


if __name__ == '__main__':
    unittest.main()
