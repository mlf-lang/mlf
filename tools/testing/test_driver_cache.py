#!/usr/bin/env python3
"""Round-trip the preparation receipt, directory layout and downloaded file modes."""
import concurrent.futures
import copy
import hashlib
import json
import os
from pathlib import Path
import struct
import subprocess
import sys
import tempfile
import unittest
from unittest import mock

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / 'shared'))
import manifest_toml

import driver_cache as cache


def write(path, value):
    path.write_text(json.dumps(value) + '\n')
    return hashlib.sha256(path.read_bytes()).hexdigest()


class DriverCacheTests(unittest.TestCase):
    def setUp(self):
        patcher = mock.patch.dict(os.environ, {}, clear=False)
        patcher.start()
        self.addCleanup(patcher.stop)
        os.environ.pop('MLF_CI_BACKEND', None)
        os.environ.pop('MLF_BACKEND', None)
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

    def test_mlf_ncg_mixed_drivers_round_trip_and_isolation(self):
        def make_elf(e_machine):
            strtab = b'\x00.text\x00.symtab\x00.shstrtab\x00'
            ehdr = struct.pack('<16sHHIQQQIHHHHHH', b'\x7fELF\x02\x01\x01' + bytes(9),
                               1, e_machine, 1, 0, 0, 128, 0, 64, 0, 0, 64, 4, 3)
            body = b'\x00\x00\x00\x00' + bytes(4) + bytes(24) + strtab + bytes(7)
            sh0 = bytes(64)
            sh_text = struct.pack('<IIQQQQIIQQ', 1, 1, 6, 0, 64, 4, 0, 0, 4, 0)
            sh_sym = struct.pack('<IIQQQQIIQQ', 7, 2, 0, 0, 72, 24, 3, 1, 8, 24)
            sh_str = struct.pack('<IIQQQQIIQQ', 15, 3, 0, 0, 96, len(strtab), 0, 0, 1, 0)
            return ehdr + body + sh0 + sh_text + sh_sym + sh_str

        native_target = {'os': 'linux', 'arch': 'arm64', 'target_triple': 'aarch64-unknown-linux-gnu'}
        ncg_root = self.root / 'ncg'
        ncg_source = ncg_root / 'build-cache'
        ncg_snapshot = ncg_root / 'snapshot'
        ncg_dest = ncg_root / 'restored-cache'
        ncg_report = ncg_root / 'verification.json'
        ncg_build_report = ncg_root / 'build-report.json'
        ncg_source.mkdir(parents=True)

        builds = []
        drivers = {}
        for name in ('RuntimeDriver', 'LLVMDriver'):
            stages = {}
            if name == 'RuntimeDriver':
                products = {
                    'object': ('crate RuntimeDriver object', 'program.o'),
                    'linked': ('test native link', 'program'),
                    'runtime': ('test driver C object', 'object.o'),
                    'trace': ('test driver C object', 'object.o'),
                }
            else:
                products = {
                    'llvm': ('crate LLVMDriver LLVM', 'program.ll'),
                    'object': ('LLVM object', 'program.o'),
                    'linked': ('test native link', 'program'),
                    'runtime': ('test driver C object', 'object.o'),
                }
            for stage, (kind, filename) in products.items():
                label = 'ncg-shared-runtime' if stage == 'runtime' else f'ncg-{name}-{stage}'
                key = hashlib.sha256(label.encode()).hexdigest()
                directory = ncg_source / key
                directory.mkdir(exist_ok=True)
                product = directory / filename
                if name == 'RuntimeDriver' and stage == 'object':
                    payload = make_elf(183)
                elif stage == 'linked':
                    payload = b'#!/bin/sh\necho ncg-driver-ok\n'
                else:
                    payload = label.encode()
                product.write_bytes(payload)
                if stage == 'linked':
                    product.chmod(0o755)
                files = {filename: hashlib.sha256(product.read_bytes()).hexdigest()}
                inputs = {'label': label}
                if name == 'RuntimeDriver' and stage == 'object':
                    inputs.update({'backend': 'mlf-ncg', 'object-target': native_target})
                stamp_hash = write(directory / 'artifact.json', {'key': key, 'inputs': inputs, 'files': files})
                row = {'key': key, 'kind': kind, 'cached': any(b['key'] == key for b in builds)}
                builds.append(row)
                stages[stage] = dict(row, directory=str(directory), files=files, artifact_sha256=stamp_hash)
            if name == 'RuntimeDriver':
                drivers[name] = {
                    'frontend': 'crate', 'backend': 'mlf-ncg', 'artifacts': stages,
                    'sha256': stages['linked']['files']['program'],
                    'object_sha256': stages['object']['files']['program.o'],
                }
            else:
                drivers[name] = {
                    'frontend': 'crate', 'backend': 'llvm', 'artifacts': stages,
                    'sha256': stages['linked']['files']['program'],
                    'llvm_sha256': stages['llvm']['files']['program.ll'],
                }

        build = {
            'implementation': 'MLF', 'complete': True, 'format': 1,
            'cache_directory': str(ncg_source), 'builds': builds,
            'toolchain': {
                'backend': 'mlf-ncg',
                'backend-crates': {'mlf-backend-drivers/0.3.0/target-llvm': 'llvm'},
                'native-crate-target': native_target,
            },
        }
        prepared = {
            'complete': True, 'group': 'backend-prepare', 'scope': 'preparation',
            'backend': 'mlf-ncg', 'drivers': drivers,
            'driver_build': {'path': str(ncg_build_report), 'sha256': write(ncg_build_report, build)},
        }
        write(ncg_report, prepared)

        # Env fallback works for export/import when CLI flags are omitted.
        env_ncg = dict(os.environ, MLF_CI_BACKEND='mlf-ncg', RUNNER_OS='Linux', RUNNER_ARCH='ARM64')
        proc = subprocess.run(
            [sys.executable, '-B', cache.__file__, 'export', '--report', str(ncg_report), '--output', str(ncg_snapshot)],
            env=env_ncg, text=True, capture_output=True, check=True,
        )
        self.assertEqual(json.loads(proc.stdout), {'exported': 7})
        manifest = cache.read(ncg_snapshot / 'manifest.json')
        rt_obj_key = drivers['RuntimeDriver']['artifacts']['object']['key']
        self.assertEqual(manifest['backend'], 'mlf-ncg')
        self.assertEqual(manifest['target'], 'linux-arm64')
        self.assertEqual(manifest['codegen'], cache.AUDIT.OBJECT_FORMATS['linux-arm64'])
        self.assertEqual(manifest['object_target'], native_target)
        self.assertEqual(manifest['direct_keys'], [rt_obj_key])

        # P2-1: export refuses wrong requested target label or unsupported triple.
        with self.assertRaisesRegex(ValueError, 'driver cache target mismatch'):
            cache.export(ncg_report, ncg_root / 'wrong-target-label', backend='mlf-ncg', target='linux-x86_64')
        unsupported_build = copy.deepcopy(build)
        unsupported_build['toolchain']['native-crate-target'] = {
            'os': 'linux', 'arch': 'riscv64', 'target_triple': 'riscv64-unknown-linux-gnu',
        }
        unsupported_prepared = copy.deepcopy(prepared)
        unsupported_prepared['driver_build']['sha256'] = write(ncg_build_report, unsupported_build)
        write(ncg_report, unsupported_prepared)
        with self.assertRaisesRegex(ValueError, 'unsupported target_triple'):
            cache.export(ncg_report, ncg_root / 'unsupported-triple', backend='mlf-ncg', target='linux-arm64')
        write(ncg_build_report, build)
        write(ncg_report, prepared)

        # P2-1: export rejects wrong-arch RuntimeDriver program.o (EM_X86_64 for aarch64 triple).
        rt_obj_path = ncg_source / rt_obj_key / 'program.o'
        good_rt_bytes = rt_obj_path.read_bytes()
        bad_rt_bytes = make_elf(62)
        rt_obj_path.write_bytes(bad_rt_bytes)
        bad_rt_sha = hashlib.sha256(bad_rt_bytes).hexdigest()
        bad_obj_build = copy.deepcopy(build)
        bad_obj_prepared = copy.deepcopy(prepared)
        bad_obj_prepared['drivers']['RuntimeDriver']['object_sha256'] = bad_rt_sha
        bad_obj_prepared['drivers']['RuntimeDriver']['artifacts']['object']['files']['program.o'] = bad_rt_sha
        bad_rt_stamp_path = ncg_source / rt_obj_key / 'artifact.json'
        good_rt_stamp = bad_rt_stamp_path.read_bytes()
        bad_rt_stamp = json.loads(good_rt_stamp)
        bad_rt_stamp['files']['program.o'] = bad_rt_sha
        bad_obj_prepared['drivers']['RuntimeDriver']['artifacts']['object']['artifact_sha256'] = write(bad_rt_stamp_path, bad_rt_stamp)
        bad_obj_prepared['driver_build']['sha256'] = write(ncg_build_report, bad_obj_build)
        write(ncg_report, bad_obj_prepared)
        with self.assertRaisesRegex(ValueError, 'ELF64 ET_REL object'):
            cache.export(ncg_report, ncg_root / 'wrong-arch-obj', backend='mlf-ncg', target='linux-arm64')
        rt_obj_path.write_bytes(good_rt_bytes)
        bad_rt_stamp_path.write_bytes(good_rt_stamp)
        write(ncg_build_report, build)
        write(ncg_report, prepared)

        # Default llvm restore rejects mlf-ncg snapshot and mlf-ncg restore rejects wrong target.
        self.assertTrue(cache.restore(ncg_snapshot, ncg_dest, backend='llvm')['misses'])
        self.assertFalse(ncg_dest.exists() and any(ncg_dest.iterdir()))
        self.assertTrue(cache.restore(ncg_snapshot, ncg_dest, backend='mlf-ncg', target='darwin-arm64')['misses'])
        self.assertFalse(any(ncg_dest.iterdir()))

        # Env fallback import succeeds for matching target.
        proc = subprocess.run(
            [sys.executable, '-B', cache.__file__, 'import', '--snapshot', str(ncg_snapshot), '--cache', str(ncg_dest)],
            env=env_ncg, text=True, capture_output=True, check=True,
        )
        restored = json.loads(proc.stdout)
        self.assertEqual(restored['misses'], [])
        self.assertEqual(len(restored['imported']), 7)

        # mlf-ncg restore rejects an llvm snapshot.
        llvm_snap = self.root / 'llvm-snapshot'
        cache.export(self.report, llvm_snap, backend='llvm')
        llvm_dest = self.root / 'llvm-into-ncg'
        self.assertTrue(cache.restore(llvm_snap, llvm_dest, backend='mlf-ncg', target='linux-arm64')['misses'])
        self.assertFalse(any(llvm_dest.iterdir()))

        # Reject invalid backend-crates, external ncg, or RuntimeDriver llvm stage/object smuggling.
        bad_build = copy.deepcopy(build)
        bad_build['toolchain']['backend-crates'] = {'other:crate': 'llvm'}
        bad_prepared = copy.deepcopy(prepared)
        bad_prepared['driver_build']['sha256'] = write(ncg_build_report, bad_build)
        write(ncg_report, bad_prepared)
        with self.assertRaisesRegex(ValueError, 'pinned fixed-LLVM driver override'):
            cache.export(ncg_report, self.root / 'bad-snap-1', backend='mlf-ncg', target='linux-arm64')

        bad_build = copy.deepcopy(build)
        bad_build['toolchain']['ncg'] = '/path/to/external-ncg'
        bad_prepared = copy.deepcopy(prepared)
        bad_prepared['driver_build']['sha256'] = write(ncg_build_report, bad_build)
        write(ncg_report, bad_prepared)
        with self.assertRaisesRegex(ValueError, 'external ncg'):
            cache.export(ncg_report, self.root / 'bad-snap-2', backend='mlf-ncg', target='linux-arm64')

        bad_build = copy.deepcopy(build)
        write(ncg_build_report, bad_build)
        bad_prepared = copy.deepcopy(prepared)
        bad_prepared['driver_build']['sha256'] = cache.sha(ncg_build_report)
        bad_prepared['drivers']['RuntimeDriver']['llvm_sha256'] = '0' * 64
        write(ncg_report, bad_prepared)
        with self.assertRaisesRegex(ValueError, 'unexpected llvm stage'):
            cache.export(ncg_report, self.root / 'bad-snap-3', backend='mlf-ncg', target='linux-arm64')

        # Reject RuntimeDriver object stamp with mismatched object-target or missing backend on restore.
        bad_snap = ncg_root / 'bad-manifest-snap'
        write(ncg_report, prepared)
        cache.export(ncg_report, bad_snap, backend='mlf-ncg', target='linux-arm64')
        stamp_path = bad_snap / rt_obj_key / 'artifact.json'
        stamp = cache.read(stamp_path)
        stamp['inputs']['object-target'] = {'os': 'darwin', 'arch': 'arm64'}
        manifest_path = bad_snap / 'manifest.json'
        m = cache.read(manifest_path)
        m['artifacts'][rt_obj_key] = write(stamp_path, stamp)
        write(manifest_path, m)
        bad_dest = ncg_root / 'bad-dest'
        res = cache.restore(bad_snap, bad_dest, backend='mlf-ncg', target='linux-arm64')
        self.assertEqual(len(res['misses']), 1)
        self.assertIn(rt_obj_key, res['misses'][0])
        self.assertFalse((bad_dest / rt_obj_key).exists())

        # Reject LLVMDriver entry carrying mlf-ncg backend input.
        llvm_helper_key = drivers['LLVMDriver']['artifacts']['object']['key']
        h_stamp_path = bad_snap / llvm_helper_key / 'artifact.json'
        h_stamp = cache.read(h_stamp_path)
        h_stamp['inputs']['backend'] = 'mlf-ncg'
        m['artifacts'][llvm_helper_key] = write(h_stamp_path, h_stamp)
        write(manifest_path, m)
        bad_dest_2 = ncg_root / 'bad-dest-2'
        res2 = cache.restore(bad_snap, bad_dest_2, backend='mlf-ncg', target='linux-arm64')
        self.assertEqual(len(res2['misses']), 2)
        self.assertFalse((bad_dest_2 / llvm_helper_key).exists())

        # Reject llvm export when target is supplied.
        with self.assertRaisesRegex(ValueError, 'does not accept target'):
            cache.export(self.report, self.root / 'bad-llvm-target', backend='llvm', target='linux-arm64')

        # Reject swapping direct_keys onto LLVMDriver's object entry.
        swap_snap = ncg_root / 'swap-snap'
        cache.export(ncg_report, swap_snap, backend='mlf-ncg', target='linux-arm64')
        swap_manifest = cache.read(swap_snap / 'manifest.json')
        swap_manifest['direct_keys'] = [llvm_helper_key]
        write(swap_snap / 'manifest.json', swap_manifest)
        swap_dest = ncg_root / 'swap-dest'
        res3 = cache.restore(swap_snap, swap_dest, backend='mlf-ncg', target='linux-arm64')
        self.assertEqual(len(res3['misses']), 2)
        self.assertFalse((swap_dest / rt_obj_key).exists())
        self.assertFalse((swap_dest / llvm_helper_key).exists())

        # P2-1: restore rejects tampered manifest target/codegen/object_target and swapped-arch program.o.
        tamper_snap = ncg_root / 'tamper-snap'
        cache.export(ncg_report, tamper_snap, backend='mlf-ncg', target='linux-arm64')
        orig_manifest = cache.read(tamper_snap / 'manifest.json')
        for label, edit in (
                ('target', lambda d: d.update(target='linux-x86_64')),
                ('codegen', lambda d: d.update(codegen=cache.AUDIT.OBJECT_FORMATS['linux-x86_64'])),
                ('object_target', lambda d: d.update(object_target={'os': 'linux', 'arch': 'x86_64', 'target_triple': 'x86_64-unknown-linux-gnu'}))):
            bad_m = copy.deepcopy(orig_manifest)
            edit(bad_m)
            write(tamper_snap / 'manifest.json', bad_m)
            res_t = cache.restore(tamper_snap, ncg_root / f'tamper-dest-{label}', backend='mlf-ncg', target='linux-arm64')
            self.assertEqual(res_t['imported'], [])
            self.assertTrue(res_t['misses'], label)
        write(tamper_snap / 'manifest.json', orig_manifest)
        snap_rt_obj = tamper_snap / rt_obj_key / 'program.o'
        swapped = make_elf(62)
        snap_rt_obj.write_bytes(swapped)
        snap_stamp_path = tamper_snap / rt_obj_key / 'artifact.json'
        snap_stamp = cache.read(snap_stamp_path)
        snap_stamp['files']['program.o'] = hashlib.sha256(swapped).hexdigest()
        t_m = copy.deepcopy(orig_manifest)
        t_m['artifacts'][rt_obj_key] = write(snap_stamp_path, snap_stamp)
        write(tamper_snap / 'manifest.json', t_m)
        arch_dest = ncg_root / 'swapped-arch-dest'
        res_arch = cache.restore(tamper_snap, arch_dest, backend='mlf-ncg', target='linux-arm64')
        self.assertEqual(len(res_arch['misses']), 1)
        self.assertIn(rt_obj_key, res_arch['misses'][0])
        self.assertFalse((arch_dest / rt_obj_key).exists())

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
        patcher = mock.patch.dict(os.environ, {}, clear=False)
        patcher.start()
        self.addCleanup(patcher.stop)
        os.environ.pop('MLF_CI_BACKEND', None)
        os.environ.pop('MLF_BACKEND', None)
        self.root = Path(self.enterContext(tempfile.TemporaryDirectory())).resolve()
        self.repo = self.root / 'repo'
        self.toolset = self.root / 'toolset'
        self.host_bin = self.root / 'host-bin'
        self.sys_lib = self.root / 'sys-lib'
        for d in (self.repo, self.toolset, self.host_bin, self.sys_lib):
            d.mkdir(parents=True)

        self.write_repo('bootstrap/RuntimeDriver.emlf', 'module RuntimeDriver where\nmain = return ()\n')
        self.write_repo('bootstrap/LLVMDriver.emlf', 'module LLVMDriver where\nmain = return ()\n')
        self.write_repo('bootstrap/mlf.toml', manifest_toml.dumps({
            'format': 1, 'name': 'mlf-backend-drivers', 'version': '0.3.0',
            'dependencies': {'mlf-foundation': {'path': '../libraries/mlf-foundation'}},
            'executables': {
                'runtime': {'main': 'RuntimeDriver.emlf', 'dependencies': ['mlf-foundation']},
                'llvm': {'main': 'LLVMDriver.emlf', 'dependencies': ['mlf-foundation']},
            },
        }) + '\n')
        self.write_repo('libraries/mlf-foundation/mlf.toml', manifest_toml.dumps({
            'format': 1, 'name': 'mlf-foundation', 'version': '0.3.0',
            'dependencies': {'mlf-leaf': {'path': '../mlf-leaf'}},
            'library': {'modules': {'Bootstrap.Base': 'Bootstrap/Base.hs'}},
        }) + '\n')
        self.write_repo('libraries/mlf-foundation/Bootstrap/Base.hs', 'module Bootstrap.Base where\n')
        self.write_repo('libraries/mlf-leaf/mlf.toml', manifest_toml.dumps({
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
            ('manifest', lambda: self.write_repo('bootstrap/mlf.toml',
                (self.repo / 'bootstrap/mlf.toml').read_text() + '\n')),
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
        (self.toolset / 'compiler-tests').unlink()
        with self.assertRaisesRegex(ValueError, 'missing regular file'):
            self.key()
        self.setUp()
        outside = self.root / 'outside.hs'
        outside.write_text('module Outside where\n')
        self.write_repo('libraries/mlf-leaf/mlf.toml', manifest_toml.dumps({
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

    def test_dual_backend_keys_and_env_fallback(self):
        llvm = self.key()
        ncg = cache.compute_key(self.repo, self.toolset, env=self.env, backend='mlf-ncg')
        self.assertRegex(ncg['key'], r'^backend-drivers-v2-mlf-ncg-linux-x86_64-Linux-X64-[0-9a-f]{64}$')
        self.assertNotEqual(llvm['key'], ncg['key'])
        self.assertEqual(ncg['backend'], 'mlf-ncg')
        self.assertEqual(ncg['target'], 'linux-x86_64')

        ncg_arm = cache.compute_key(self.repo, self.toolset, env=dict(self.env, RUNNER_OS='macOS', RUNNER_ARCH='ARM64'), backend='mlf-ncg')
        self.assertRegex(ncg_arm['key'], r'^backend-drivers-v2-mlf-ncg-darwin-arm64-macOS-ARM64-[0-9a-f]{64}$')
        ncg_linux_arm = cache.compute_key(self.repo, self.toolset, env=dict(self.env, RUNNER_OS='Linux', RUNNER_ARCH='ARM64'), backend='mlf-ncg')
        self.assertRegex(ncg_linux_arm['key'], r'^backend-drivers-v2-mlf-ncg-linux-arm64-Linux-ARM64-[0-9a-f]{64}$')
        ncg_with_id = cache.compute_key(self.repo, self.toolset, env=self.env, backend='mlf-ncg', codegen_id='mlf-ncg-linux-x86_64-v1')
        self.assertNotEqual(ncg['key'], ncg_with_id['key'])

        # Environment fallback (MLF_CI_BACKEND / MLF_BACKEND) works without CLI flags.
        env_ci = dict(self.env, MLF_CI_BACKEND='mlf-ncg')
        self.assertEqual(cache.compute_key(self.repo, self.toolset, env=env_ci)['key'], ncg['key'])
        env_fallback = dict(self.env, MLF_BACKEND='mlf-ncg')
        self.assertEqual(cache.compute_key(self.repo, self.toolset, env=env_fallback)['key'], ncg['key'])
        proc = subprocess.run(
            [sys.executable, '-B', cache.__file__, 'key', '--root', str(self.repo), '--toolset', str(self.toolset)],
            env=env_ci, text=True, capture_output=True, check=True,
        )
        self.assertEqual(json.loads(proc.stdout)['key'], ncg['key'])

        # Explicit --backend llvm overrides env, and llvm rejects --target / --codegen-id.
        proc_llvm = subprocess.run(
            [sys.executable, '-B', cache.__file__, 'key', '--root', str(self.repo), '--toolset', str(self.toolset), '--backend', 'llvm'],
            env=env_ci, text=True, capture_output=True, check=True,
        )
        self.assertEqual(json.loads(proc_llvm.stdout)['key'], llvm['key'])
        with self.assertRaisesRegex(ValueError, 'does not accept target'):
            cache.compute_key(self.repo, self.toolset, env=self.env, backend='llvm', target='linux-arm64')
        with self.assertRaisesRegex(ValueError, 'conflicting MLF_CI_BACKEND'):
            cache.compute_key(self.repo, self.toolset, env=dict(self.env, MLF_CI_BACKEND='llvm', MLF_BACKEND='mlf-ncg'))

    def test_real_repository_driver_closure_resolves(self):
        repo_root = Path(__file__).resolve().parents[2]
        files = cache.driver_source_files(repo_root)
        self.assertIn('bootstrap/mlf.toml', files)
        self.assertIn('bootstrap/RuntimeDriver.emlf', files)
        self.assertIn('bootstrap/LLVMDriver.emlf', files)
        self.assertIn('runtime/mlf_runtime.c', files)
        self.assertIn('tests/native/native_trace.c', files)
        self.assertIn('.github/actions/prepare-backend-drivers/action.yml', files)
        self.assertNotIn('tests/Tests/BackendSuite.emlf', files)
        self.assertNotIn('docs/ci.md', files)


if __name__ == '__main__':
    unittest.main()
