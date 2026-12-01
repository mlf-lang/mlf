"""Exercise the immutable cache authority and same-run transport boundaries."""
import importlib.util
import io
import json
import os
from pathlib import Path
import tarfile
import tempfile
import unittest
from unittest import mock
import zipfile


def load(file):
    spec = importlib.util.spec_from_file_location('snapshot_fixture', file)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


snapshot = load(Path(__file__).with_name('ghc-snapshot.py'))


class SnapshotTests(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.root = Path(temporary.name).resolve()
        self.start(mock.patch.dict(os.environ, RUNNER_TEMP=str(self.root), GITHUB_RUN_ID='212',
                                  GITHUB_RUN_ATTEMPT='1', GITHUB_SHA='code', GITHUB_REPOSITORY='mlf-lang/mlf',
                                  RUNNER_OS='Linux', RUNNER_ARCH='X64', ImageVersion='pinned',
                                  GITHUB_OUTPUT=str(self.root / 'outputs')))
        self.start(mock.patch.object(snapshot, 'SHARED', self.root / 'shared'))
        self.start(mock.patch.object(snapshot, 'CLEANUP', self.root / 'cleanup.json'))
        self.start(mock.patch.object(snapshot, 'restore_receipt',
                                     side_effect=lambda kind: self.root / (kind + '-hit.json')))

    def start(self, patch):
        result = patch.start()
        self.addCleanup(patch.stop)
        return result

    def objects(self):
        tree = snapshot.SHARED / 'objects'
        tree.mkdir(parents=True)
        (tree / 'Core.o').write_bytes(b'module')
        (snapshot.SHARED / 'receipt.json').write_text('producer')
        with mock.patch.object(snapshot, 'authenticate') as verify:
            snapshot.pack('objects', '0')
        verify.assert_called_once_with('0')
        return snapshot.archive_path('objects')

    def test_same_run_requires_exact_digest_source_level_and_evidence(self):
        snapshot.SHARED.mkdir()
        (snapshot.SHARED / 'test').write_bytes(b'executable')
        with mock.patch.object(snapshot, 'authenticate') as verify:
            snapshot.pack('shared', '0')
            original = self.root / 'original'
            snapshot.SHARED.rename(original)
            payload = snapshot.archive_path('shared')
            for field in ['GITHUB_SHA', 'GITHUB_RUN_ID', 'ImageVersion']:
                with self.subTest(field=field), mock.patch.dict(os.environ, {field:'different'}), self.assertRaises(ValueError):
                    snapshot.unpack('shared', '0', payload, snapshot.digest(payload))
                self.assertFalse(snapshot.SHARED.exists())
            with self.assertRaises(ValueError):
                snapshot.unpack('shared', '2', payload, snapshot.digest(payload))
            with self.assertRaises(ValueError):
                snapshot.unpack('shared', '0', payload, '')
            verify.side_effect = ValueError('missing evidence')
            with self.assertRaisesRegex(ValueError, 'missing evidence'):
                snapshot.unpack('shared', '0', payload, snapshot.digest(payload))
            self.assertFalse(snapshot.SHARED.exists())

    def test_tar_preserves_mode_link_and_package_database_time(self):
        source = snapshot.payload('prefix')
        tools = source / 'bin'
        tools.mkdir(parents=True)
        exe = tools / 'ghc-9.14.1'
        exe.write_bytes(b'program')
        exe.chmod(0o750)
        tools.chmod(0o751)
        (tools / 'ghc').symlink_to('ghc-9.14.1')
        timestamp = 1555987654123456789
        os.utime(tools, ns=(timestamp, timestamp))
        timestamp = tools.stat().st_mtime_ns
        snapshot.CLEANUP.write_text('{"origin":"cold install"}')
        with mock.patch.object(snapshot, 'check_install') as validate:
            snapshot.pack('prefix', '0')
            source.rename(self.root / 'original')
            path = snapshot.archive_path('prefix')
            snapshot.unpack('prefix', '0', path, snapshot.digest(path))
        self.assertEqual(validate.call_count, 2)
        self.assertEqual(os.readlink(tools / 'ghc'), 'ghc-9.14.1')
        self.assertEqual(exe.stat().st_mode & 0o777, 0o750)
        self.assertEqual(tools.stat().st_mode & 0o777, 0o751)
        self.assertEqual(tools.stat().st_mtime_ns, timestamp)

    def test_forbidden_paths_links_and_duplicate_entries_are_rejected(self):
        outside = self.root / 'outside'
        outside.write_bytes(b'original')
        for name, link in [('files/../outside', None), ('/absolute', None),
                           ('files/tool','../../outside'), ('files/file', None)]:
            with self.subTest(name=name):
                path = self.root / 'invalid.tar.gz'
                with tarfile.open(path,'w:gz') as archive:
                    info = tarfile.TarInfo(name)
                    if link:
                        info.type, info.linkname = tarfile.SYMTYPE, link
                    archive.addfile(info)
                    if name == 'files/file':
                        archive.addfile(info)
                with self.assertRaises((OSError,ValueError)):
                    snapshot.unpack('prefix', '0', path, snapshot.digest(path))
                self.assertFalse(snapshot.payload('prefix').exists())
                self.assertEqual(outside.read_bytes(), b'original')

    def test_cache_levels_and_source_fallback_keys_are_distinct(self):
        prefix, o0, o2 = [snapshot.cache_keys(kind, level) for kind, level in
                          [('prefix','0'), ('objects','0'), ('objects','2')]]
        self.assertEqual(len({prefix[0],o0[0],o2[0]}),3)
        with mock.patch.object(snapshot,'module_key',return_value='cafe'):
            current = snapshot.cache_keys('objects','0')
        self.assertEqual(o0[0],current[0])
        self.assertNotEqual(o0[1],current[1])
        with mock.patch.dict(os.environ, ImageVersion='new'):
            self.assertNotEqual(snapshot.cache_keys('prefix','0')[0],prefix[0])

    def test_current_source_and_object_inventory_bound_reuse(self):
        builder = load(snapshot.ROOT / 'tools/shared/build.py')
        previous = {
            'complete': True, 'typecheck_only': False, 'producer_host': 'GHC',
            'optimization': '0', 'flags': ['-O0'], 'ghc': 'compiler', 'cc': 'cc',
            'toolchain': {}, 'ghc_settings': {}, 'ghc_info_sha256': 'info',
            'package_database_sha256': 'db', 'installed_dependencies': {}, 'build_driver': 'driver',
            'configuration_inputs': {}, 'prepared_verification': {}, 'primitive_abi': 'abi'}
        candidates = self.root / 'prior'
        (candidates / 'objects').mkdir(parents=True)
        sources = {'Leaf': {'path': '/src/Leaf.hs', 'sha256': 'current'}}
        hashes = {}
        for suffix in ('hi', 'o'):
            key = 'objects/Leaf.' + suffix
            (candidates / key).write_text(key)
            hashes[key] = snapshot.digest(candidates / key)
        def save(**changes):
            receipt = dict(previous, resolved_modules=sources, resolved_host_modules={}, object_inputs=hashes)
            (candidates / 'receipt.json').write_text(json.dumps({**receipt, **changes}))
        out = self.root / 'out'
        save()
        self.assertEqual(builder.restore_module_objects(candidates,previous,sources,out)['candidates'],['Leaf'])
        for changed in [{}, {'Added':sources['Leaf'], **sources},
                        {'Leaf': {**sources['Leaf'], 'path':'/src/Renamed.hs'}},
                        {'Leaf': {**sources['Leaf'], 'sha256':'changed'}}]:
            self.assertEqual(builder.restore_module_objects(candidates,previous,changed,out)['status'],'miss')
        for change in [dict(flags=['-O2']),dict(toolchain={'different':True})]:
            self.assertEqual(builder.restore_module_objects(candidates,{**previous,**change},sources,out)['status'],'miss')
        a = b'id: A\nabi: 001\n---\nid: B\nabi: 002\n\n'
        b = b'id: B\nabi: 002\n---\nid: A\nabi: 001\n\n'
        (candidates/'packages.txt').write_bytes(a)
        (out/'packages.txt').write_bytes(b)
        save(package_database_sha256=snapshot.digest(candidates/'packages.txt'))
        current = {**previous,'package_database_sha256':snapshot.digest(out/'packages.txt')}
        self.assertEqual(builder.restore_module_objects(candidates,current,sources,out)['status'],'reused')
        (out/'packages.txt').write_bytes(b.replace(b'002',b'003'))
        current['package_database_sha256'] = snapshot.digest(out/'packages.txt')
        self.assertEqual(builder.restore_module_objects(candidates,current,sources,out)['status'],'miss')
        save(object_inputs={})
        with self.assertRaises(KeyError):
            builder.restore_module_objects(candidates,previous,sources,out)
        save()
        (candidates/'objects/Leaf.o').write_bytes(b'broken')
        with self.assertRaisesRegex(ValueError,'invalid cached GHC object'):
            builder.restore_module_objects(candidates,previous,sources,out)

    def test_verify_main_authority_before_accepting_cache_bytes(self):
        path = self.objects()
        key = snapshot.cache_keys('objects','0')[2]
        repo = {'full_name':'mlf-lang/mlf','id':99}
        run = dict(id=212,run_attempt=1,status='completed',event='push',head_branch='main',conclusion='success',
                   path='.github/workflows/ci.yml',repository=repo,head_repository=repo,head_sha='source')
        record = {'sha':'source','digest':snapshot.digest(path),'key':key}
        raw = io.BytesIO()
        with zipfile.ZipFile(raw,'w') as archive:
            archive.writestr('objects-authority.json',json.dumps(record))
        authority = self.root / 'authority.zip'
        authority.write_bytes(raw.getvalue())
        artifact = {'id':41,'name':'ghc-authority-objects-O0-1','expired':False,
                    'digest':'sha256:'+snapshot.digest(authority),
                    'workflow_run':dict(id=212,head_sha='source',repository_id=99,head_repository_id=99)}
        self.start(mock.patch.dict(os.environ,MATCHED_KEY=key))
        get = self.start(mock.patch.object(snapshot, 'api'))
        def download(argv, *, stdout, **kwargs):
            self.assertTrue(argv[-1].endswith('/artifacts/41/zip'))
            stdout.write(authority.read_bytes())
        self.start(mock.patch.object(snapshot.subprocess, 'check_output', return_value='--allow-escape-sequences'))
        self.start(mock.patch.object(snapshot.subprocess, 'run', side_effect=download))
        for changed in [dict(event='pull_request'),dict(conclusion='failure'),dict(head_branch='topic'),
                        dict(head_repository={'full_name':'fork/mlf'}),dict(path='.github/workflows/other.yml')]:
            get.side_effect = [{**run,**changed}]
            with self.subTest(changed=changed), self.assertRaises(ValueError):
                snapshot.restore_prior('objects','0')
        for listing in [[],[artifact,artifact],[{**artifact,'expired':True}]]:
            get.side_effect = [run,{'artifacts':listing}]
            with self.assertRaises(ValueError):
                snapshot.restore_prior('objects','0')
        get.side_effect = [run,{'artifacts':[artifact]}]
        original = path.read_bytes()
        path.write_bytes(b'shadow cache')
        with self.assertRaisesRegex(ValueError,'digest mismatch'):
            snapshot.restore_prior('objects','0')
        self.assertFalse(snapshot.payload('objects').exists())
        path.write_bytes(original)
        get.side_effect = [run,{'artifacts':[artifact]}]
        self.assertTrue(snapshot.restore_prior('objects','0'))
        self.assertEqual((snapshot.payload('objects')/'objects/Core.o').read_bytes(),b'module')
        self.assertEqual(json.loads(snapshot.restore_receipt('objects').read_text())['key'],key)


if __name__ == '__main__':
    unittest.main()
