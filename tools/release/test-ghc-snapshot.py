"""Exercise the immutable cache authority and same-run transport boundaries."""
from contextlib import chdir
import importlib.util
import io
import json
import os
from pathlib import Path
import sys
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
        os.environ.pop('MLF_CI_BACKEND', None)
        os.environ.pop('MLF_BACKEND', None)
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
            for field in ['GITHUB_SHA', 'GITHUB_RUN_ID']:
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
            self.assertEqual(snapshot.cache_keys('prefix','0')[0],prefix[0])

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

    def test_cross_root_prepared_reuse_excludes_generated_registries_and_checks_inputs(self):
        builder = load(snapshot.ROOT / 'tools/shared/build.py')
        prev_root = (self.root / 'checkout').resolve()
        out = (self.root / 'stdlib-default').resolve()
        curr_root = out / 'sources'
        candidates = (self.root / 'shared-ghc').resolve()
        (candidates / 'objects/MLF').mkdir(parents=True)
        (out / 'objects').mkdir(parents=True)

        def mk_receipt(root_dir, obj_dir, prepared_kind, *, driver_sha='drv', cfg_sha='cfg', host_sha='hst',
                       manifest_sha='man', opt='2'):
            return {
                'complete': True, 'typecheck_only': False, 'producer_host': 'GHC',
                'optimization': opt, 'ghc_jobs': 4,
                'flags': ['-O' + opt, '-i', '-i' + str(root_dir / 'libraries/mlf-foundation'),
                          '-odir', str(obj_dir), '-hidir', str(obj_dir)],
                'ghc': 'compiler', 'cc': 'cc', 'toolchain': {}, 'ghc_settings': {},
                'ghc_info_sha256': 'info', 'package_database_sha256': 'db',
                'installed_dependencies': {}, 'primitive_abi': 'abi',
                'source_syntax': 'shared-haskell-v1', 'builtin_interface': 'bi',
                'frontend_semantics': 'fs', 'manifest_sha256': manifest_sha,
                'build_driver': {'path': str(root_dir / 'tools/shared/build.py'), 'sha256': driver_sha},
                'configuration_inputs': {'shared-sources.json': {'path': str(root_dir / 'shared-sources.json'), 'sha256': cfg_sha}},
                'host_inputs': {'host/ghc/MLF/Primitive.hs': {'path': str(root_dir / 'host/ghc/MLF/Primitive.hs'), 'sha256': host_sha}},
                'prepared_verification': {'kind': prepared_kind},
            }

        prev_sources = {
            'Leaf': {'path': str(prev_root / 'libraries/mlf-foundation/Leaf.hs'), 'sha256': 'leaf-sha'},
            'MLF.PreparedLibraryData': {'path': str(prev_root / 'bootstrap/MLF/PreparedLibraryData.hs'), 'sha256': 'same-sha'},
            'MLF.PreparedNativeData': {'path': str(prev_root / 'bootstrap/MLF/PreparedNativeData.hs'), 'sha256': 'same-sha'},
        }
        curr_sources = {
            'Leaf': {'path': str(curr_root / 'libraries/mlf-foundation/Leaf.hs'), 'sha256': 'leaf-sha'},
            'MLF.PreparedLibraryData': {'path': str(curr_root / 'bootstrap/MLF/PreparedLibraryData.hs'), 'sha256': 'same-sha'},
            'MLF.PreparedNativeData': {'path': str(curr_root / 'bootstrap/MLF/PreparedNativeData.hs'), 'sha256': 'same-sha'},
        }
        hashes = {}
        for mod, rel in [('Leaf', 'objects/Leaf'),
                         ('MLF.PreparedLibraryData', 'objects/MLF/PreparedLibraryData'),
                         ('MLF.PreparedNativeData', 'objects/MLF/PreparedNativeData')]:
            for suffix in ('.hi', '.o'):
                key = rel + suffix
                (candidates / key).write_text(mod + suffix)
                hashes[key] = snapshot.digest(candidates / key)

        previous = mk_receipt(prev_root, candidates / 'objects', 'empty')
        (candidates / 'receipt.json').write_text(json.dumps({
            **previous, 'resolved_modules': prev_sources, 'resolved_host_modules': {}, 'object_inputs': hashes,
        }))
        current = mk_receipt(curr_root, out / 'objects', 'prepared')

        with mock.patch.object(builder, 'ROOT', curr_root):
            res = builder.restore_module_objects(candidates, current, curr_sources, out)
            self.assertEqual(res, {'status': 'reused', 'candidates': ['Leaf']})
            self.assertTrue((out / 'objects/Leaf.o').is_file())
            self.assertFalse((out / 'objects/MLF/PreparedLibraryData.o').exists())
            self.assertFalse((out / 'objects/MLF/PreparedNativeData.o').exists())

            # Any mismatch in driver, flags, config, host inputs, manifest, or relative source path must miss.
            for bad in [
                mk_receipt(curr_root, out / 'objects', 'prepared', driver_sha='other'),
                mk_receipt(curr_root, out / 'objects', 'prepared', cfg_sha='other'),
                mk_receipt(curr_root, out / 'objects', 'prepared', host_sha='other'),
                mk_receipt(curr_root, out / 'objects', 'prepared', manifest_sha='other'),
                mk_receipt(curr_root, out / 'objects', 'prepared', opt='0'),
            ]:
                self.assertEqual(builder.restore_module_objects(candidates, bad, curr_sources, out)['status'], 'miss')

            moved = {**curr_sources, 'Leaf': {'path': str(curr_root / 'other/Leaf.hs'), 'sha256': 'leaf-sha'}}
            self.assertEqual(builder.restore_module_objects(candidates, current, moved, out)['status'], 'miss')

            (candidates / 'objects/Leaf.o').write_bytes(b'corrupt')
            with self.assertRaisesRegex(ValueError, 'invalid cached GHC object'):
                builder.restore_module_objects(candidates, current, curr_sources, out)

    def test_cross_root_empty_reuse_shares_unchanged_modules_and_fails_closed(self):
        builder = load(snapshot.ROOT / 'tools/shared/build.py')
        prev_root = (self.root / 'candidate-checkout').resolve()
        curr_root = (self.root / 'baseline-checkout').resolve()
        candidates = (self.root / 'shared-ghc').resolve()
        out = (self.root / 'baseline-producer').resolve()
        (candidates / 'objects/MLF').mkdir(parents=True)
        (out / 'objects').mkdir(parents=True)

        empty_prepared = {'format': 1, 'kind': 'empty', 'registry_sha256': 'empty-reg'}

        def mk_receipt(root_dir, obj_dir, *, driver_sha='drv', cfg_sha='cfg', host_sha='hst',
                       manifest_sha='man', prepared=None):
            return {
                'complete': True, 'typecheck_only': False, 'producer_host': 'GHC',
                'optimization': '2', 'ghc_jobs': 4,
                'flags': ['-O2', '-i', '-i' + str(root_dir / 'libraries/mlf-foundation'),
                          '-odir', str(obj_dir), '-hidir', str(obj_dir)],
                'ghc': 'compiler', 'cc': 'cc', 'toolchain': {}, 'ghc_settings': {},
                'ghc_info_sha256': 'info', 'package_database_sha256': 'db',
                'installed_dependencies': {}, 'primitive_abi': 'abi',
                'source_syntax': 'shared-haskell-v1', 'builtin_interface': 'bi',
                'frontend_semantics': 'fs', 'manifest_sha256': manifest_sha,
                'build_driver': {'path': str(root_dir / 'tools/shared/build.py'), 'sha256': driver_sha},
                'configuration_inputs': {'shared-sources.json': {'path': str(root_dir / 'shared-sources.json'), 'sha256': cfg_sha}},
                'host_inputs': {'host/ghc/MLF/Primitive.hs': {'path': str(root_dir / 'host/ghc/MLF/Primitive.hs'), 'sha256': host_sha}},
                'prepared_verification': empty_prepared if prepared is None else prepared,
            }

        prev_sources = {
            'Leaf': {'path': str(prev_root / 'libraries/mlf-foundation/Leaf.hs'), 'sha256': 'leaf-sha'},
            'Changed': {'path': str(prev_root / 'libraries/mlf-foundation/Changed.hs'), 'sha256': 'head-sha'},
            'MLF.PreparedLibraryData': {'path': str(prev_root / 'bootstrap/MLF/PreparedLibraryData.hs'), 'sha256': 'empty-sha'},
        }
        curr_sources = {
            'Leaf': {'path': str(curr_root / 'libraries/mlf-foundation/Leaf.hs'), 'sha256': 'leaf-sha'},
            'Changed': {'path': str(curr_root / 'libraries/mlf-foundation/Changed.hs'), 'sha256': 'base-sha'},
            'MLF.PreparedLibraryData': {'path': str(curr_root / 'bootstrap/MLF/PreparedLibraryData.hs'), 'sha256': 'empty-sha'},
        }
        hashes = {}
        for mod, rel in [('Leaf', 'objects/Leaf'),
                         ('Changed', 'objects/Changed'),
                         ('MLF.PreparedLibraryData', 'objects/MLF/PreparedLibraryData')]:
            for suffix in ('.hi', '.o'):
                key = rel + suffix
                (candidates / key).write_text(mod + suffix)
                hashes[key] = snapshot.digest(candidates / key)

        previous = mk_receipt(prev_root, candidates / 'objects')
        (candidates / 'receipt.json').write_text(json.dumps({
            **previous, 'resolved_modules': prev_sources, 'resolved_host_modules': {}, 'object_inputs': hashes,
        }))
        current = mk_receipt(curr_root, out / 'objects')

        with mock.patch.object(builder, 'ROOT', curr_root):
            res = builder.restore_module_objects(candidates, current, curr_sources, out)
            self.assertEqual(res, {'status': 'reused', 'candidates': ['Leaf', 'MLF.PreparedLibraryData']})
            self.assertTrue((out / 'objects/Leaf.o').is_file())
            self.assertTrue((out / 'objects/MLF/PreparedLibraryData.o').is_file())
            self.assertFalse((out / 'objects/Changed.o').exists())

            for bad in [
                mk_receipt(curr_root, out / 'objects', driver_sha='other'),
                mk_receipt(curr_root, out / 'objects', cfg_sha='other'),
                mk_receipt(curr_root, out / 'objects', host_sha='other'),
                mk_receipt(curr_root, out / 'objects', manifest_sha='other'),
                mk_receipt(curr_root, out / 'objects', prepared={'format': 1, 'kind': 'empty', 'registry_sha256': 'other'}),
            ]:
                self.assertEqual(builder.restore_module_objects(candidates, bad, curr_sources, out)['status'], 'miss')

            (candidates / 'objects/Leaf.o').write_bytes(b'tampered')
            with self.assertRaisesRegex(ValueError, 'invalid cached GHC object'):
                builder.restore_module_objects(candidates, current, curr_sources, out)

    def test_verify_main_authority_before_accepting_cache_bytes(self):
        path = self.objects()
        key = snapshot.cache_keys('objects','0')[2]
        repo = {'full_name':'mlf-lang/mlf','id':99}
        run = dict(id=212,run_attempt=1,status='completed',event='push',head_branch='main',conclusion='failure',
                   path='.github/workflows/ci.yml',repository=repo,head_repository=repo,head_sha='source')
        record = {'sha':'source','digest':snapshot.digest(path),'key':key,'job':'ghc-o0'}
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
        job = dict(id=81, run_id=212, run_attempt=1, head_branch='main', head_sha='source',
                   name='Prepare shared GHC O0', status='completed', conclusion='success')
        jobs = {'total_count': 1, 'jobs': [job]}
        job_log = ('2026-01-01T00:00:00Z SHA256 digest of uploaded artifact zip is ' + snapshot.digest(authority)
                   + '\n2026-01-01T00:00:00Z Finalizing artifact upload'
                   + '\n2026-01-01T00:00:00Z Artifact ghc-authority-objects-O0-1.zip successfully finalized. Artifact ID 41\n')
        def download(argv, *, stdout, **kwargs):
            if argv[-1].endswith('/jobs/81/logs'):
                stdout.write(job_log.encode())
                return
            self.assertTrue(argv[-1].endswith('/artifacts/41/zip'))
            stdout.write(authority.read_bytes())
        self.start(mock.patch.object(snapshot.subprocess, 'check_output', return_value='--allow-escape-sequences'))
        self.start(mock.patch.object(snapshot.subprocess, 'run', side_effect=download))
        for changed in [dict(event='pull_request'),dict(run_attempt=2),dict(id=213),dict(head_branch='topic'),
                        dict(head_repository={'full_name':'fork/mlf'}),dict(path='.github/workflows/other.yml')]:
            get.side_effect = [{**run,**changed}]
            with self.subTest(changed=changed), self.assertRaises(ValueError):
                snapshot.restore_prior('objects','0')
        for listing in [[],[artifact,artifact],[{**artifact,'expired':True}]]:
            get.side_effect = [run,{'artifacts':listing}]
            with self.assertRaises(ValueError):
                snapshot.restore_prior('objects','0')
        for changed in [dict(id=42),dict(digest='sha256:'+'0'*64)]:
            get.side_effect = [run,{'artifacts':[{**artifact,**changed}]},jobs]
            with self.subTest(changed=changed), self.assertRaisesRegex(ValueError, 'producer job upload'):
                snapshot.restore_prior('objects','0')
            self.assertFalse(snapshot.payload('objects').exists())
        get.side_effect = [run,{'artifacts':[artifact]},jobs]
        original = path.read_bytes()
        path.write_bytes(b'shadow cache')
        with self.assertRaisesRegex(ValueError,'digest mismatch'):
            snapshot.restore_prior('objects','0')
        self.assertFalse(snapshot.payload('objects').exists())
        path.write_bytes(original)
        get.side_effect = [run,{'artifacts':[artifact]},jobs]
        self.assertTrue(snapshot.restore_prior('objects','0'))
        self.assertEqual((snapshot.payload('objects')/'objects/Core.o').read_bytes(),b'module')
        hit = json.loads(snapshot.restore_receipt('objects').read_text())
        self.assertEqual((hit['key'],hit['job_id']),(key,81))

    def test_each_variant_requires_its_successful_producer_on_the_exact_attempt(self):
        run = dict(id=10,run_attempt=2,head_sha='source')
        for kind,level,name in [('objects','0','Prepare shared GHC O0'),
                                ('objects','2','Prepare shared GHC O2'),
                                ('suite','0','Prepare shared backend suite'),
                                ('suite','2','Prepare shared backend suite'),
                                ('prefix','0','Prepare shared GHC O2')]:
            job = dict(name=name,id=88,run_id=10,run_attempt=2,head_sha='source',head_branch='main',
                       status='completed',conclusion='success')
            other = {**job,'id':89,'name':'Other platform','conclusion':'failure'}
            for changes in [{},dict(conclusion='failure'),dict(conclusion='cancelled'),dict(conclusion='skipped'),
                            dict(status='in_progress'),dict(run_attempt=1),dict(run_id=11),dict(head_sha='other'),
                            dict(head_branch='topic'),dict(name='Different publisher')]:
                listing = {'jobs':[other,{**job,**changes}],'total_count':2}
                with self.subTest(kind=kind,level=level,changes=changes), mock.patch.object(snapshot,'api',return_value=listing) as get:
                    if changes:
                        with self.assertRaises(ValueError):
                            snapshot.completed_producer('api',run,kind,level)
                    else:
                        self.assertEqual(snapshot.completed_producer('api',run,kind,level),job)
                    get.assert_called_once_with('api/runs/10/attempts/2/jobs?per_page=100')
            with mock.patch.object(snapshot,'api',return_value={'jobs':[job,job],'total_count':2}), self.assertRaises(ValueError):
                snapshot.completed_producer('api',run,kind,level)

    def test_optional_suite_restore_rejects_pr_origin_and_bad_matched_key(self):
        repo = {'full_name': 'mlf-lang/mlf', 'id': 99}
        run = dict(id=77, run_attempt=2, head_sha='a'*40, repository=repo, head_repository=repo,
                   event='pull_request', head_branch='main', path='.github/workflows/ci.yml')
        family = 'mlf-backends-suite-v1-test-'
        with mock.patch.object(snapshot, 'cache_family', return_value=family), \
                mock.patch.object(snapshot, 'api', return_value=run) as lookup, \
                mock.patch.object(sys, 'argv', ['snapshot','restore','suite','0']):
            for key in (family+'a'*40+'-77-2', family+'bad-77-2'):
                with mock.patch.dict(os.environ, MATCHED_KEY=key):
                    snapshot.main()
            lookup.assert_called_once_with('repos/mlf-lang/mlf/actions/runs/77/attempts/2')
        self.assertEqual((self.root/'outputs').read_text().splitlines(), ['hit=false','hit=false'])

    @unittest.skipUnless(os.name == 'posix', 'hosted suite uses POSIX executables')
    def test_suite_authority_binds_key_digest_current_run_and_workflow(self):
        suite = snapshot.backend_suite()
        self.enterContext(chdir(self.root))
        tools = self.root / '.mlf-build/shared-ghc/bin'
        tools.mkdir(parents=True)
        for name in ('mlfpkg','emlf','mlf-build-runner','clang','pkg-config'):
            (tools/name).write_text(name)
            (tools/name).chmod(0o755)
        self.start(mock.patch.dict(os.environ, GITHUB_WORKSPACE=str(self.root), GITHUB_SHA='a'*40,
                                  PATH=str(tools) + os.pathsep + os.environ['PATH'], GITHUB_JOB='backends-suite',
                                  GITHUB_EVENT_NAME='push', GITHUB_REF='refs/heads/main',
                                  GITHUB_WORKFLOW_REF='mlf-lang/mlf/.github/workflows/ci.yml@refs/heads/main'))
        family, source, key = snapshot.cache_keys('suite','2')
        self.assertNotEqual(snapshot.cache_family('suite','0'), family)
        with mock.patch.dict(os.environ, GITHUB_SHA='b'*40):
            other = snapshot.cache_keys('suite','2')
            self.assertEqual(other[0], family)
            self.assertNotEqual(other[1], source)
        with mock.patch.dict(os.environ, ImageVersion='changed'):
            self.assertEqual(snapshot.cache_keys('suite','2'), (family, source, key))
        without_image = {name: value for name, value in os.environ.items() if name != 'ImageVersion'}
        with mock.patch.dict(os.environ, without_image, clear=True):
            self.assertEqual(snapshot.cache_keys('suite','2'), (family, source, key))
        helper = tools / 'mlf-build-runner'
        helper.write_text('different')
        self.assertNotEqual(snapshot.cache_family('suite','2'), family)
        helper.write_text(helper.name)

        path = snapshot.archive_path('suite')
        with zipfile.ZipFile(path,'w') as archive:
            archive.writestr('manifest.json',json.dumps(dict(format=suite.FORMAT, context=suite.context())))
        self.start(mock.patch.dict(os.environ, CACHE_KEY=key, EXPECTED_SHA256=snapshot.digest(path)))
        self.start(mock.patch.object(sys,'argv',['snapshot','authorize','suite','2']))
        authority = self.root / 'suite-authority.json'
        for change in (dict(GITHUB_JOB='optimizer'),dict(GITHUB_EVENT_NAME='pull_request'),
                       dict(GITHUB_REF='refs/heads/topic'),dict(GITHUB_WORKFLOW_REF='other workflow'),
                       dict(CACHE_KEY='bad'),dict(EXPECTED_SHA256='0'*64)):
            with self.subTest(change=change), mock.patch.dict(os.environ, change), self.assertRaises(ValueError):
                snapshot.main()
            self.assertFalse(authority.exists())
        with mock.patch.dict(os.environ, GITHUB_RUN_ID='99', CACHE_KEY=source+'99-1'):
            with self.assertRaisesRegex(ValueError, 'issued by this run'):
                snapshot.main()
        snapshot.main()
        self.assertEqual(json.loads(authority.read_text()),
                         dict(key=key, digest=snapshot.digest(path), sha='a'*40, job='backends-suite'))
        self.assertTrue(snapshot.needs_save('suite',source))

    @unittest.skipUnless(os.name == 'posix', 'hosted suite uses POSIX executables')
    def test_mlf_ncg_suite_variant_producer_family_authority_and_env_fallback(self):
        suite = snapshot.backend_suite()
        self.enterContext(chdir(self.root))
        tools = self.root / '.mlf-build/shared-ghc/bin'
        tools.mkdir(parents=True)
        for name in ('mlfpkg', 'emlf', 'mlf-build-runner', 'clang', 'pkg-config'):
            (tools / name).write_text(name)
            (tools / name).chmod(0o755)
        codegen = {
            'backend': 'mlf-ncg',
            'codegen_id': 'mlf-ncg-linux-arm64-v1',
            'target': 'linux-arm64',
            'cpu': 'generic',
            'layout': 'aarch64-linux-v1',
        }
        base_env = dict(
            GITHUB_WORKSPACE=str(self.root), GITHUB_SHA='a' * 40, RUNNER_OS='Linux', RUNNER_ARCH='ARM64',
            PATH=str(tools) + os.pathsep + os.environ['PATH'], GITHUB_JOB='backends-suite',
            GITHUB_EVENT_NAME='push', GITHUB_REF='refs/heads/main',
            GITHUB_WORKFLOW_REF='mlf-lang/mlf/.github/workflows/ci.yml@refs/heads/main',
        )
        with mock.patch.dict(os.environ, base_env):
            self.assertEqual(snapshot.variant('suite', '2'), 'suite')
            self.assertEqual(snapshot.variant('suite', '2', backend='mlf-ncg'), 'suite-mlf-ncg-linux-arm64')
            # Must NOT fall through to ghc-o2 for non-default suite variants!
            self.assertEqual(snapshot.producer('suite', '2', backend='mlf-ncg'),
                             ('backends-suite', 'Prepare shared backend suite'))
            llvm_family = snapshot.cache_family('suite', '2')
            ncg_family, ncg_source, ncg_key = snapshot.cache_keys('suite', '2', backend='mlf-ncg')
            self.assertTrue(llvm_family.startswith('mlf-backends-suite-v1-'))
            self.assertFalse(llvm_family.startswith('mlf-backends-suite-v1-mlf-ncg-'))
            self.assertTrue(ncg_family.startswith('mlf-backends-suite-v1-mlf-ncg-linux-arm64-'))
            self.assertNotEqual(ncg_family, llvm_family)

            # Reject backend/target on non-suite kinds and target on llvm suite.
            with self.assertRaisesRegex(ValueError, 'apply only to suite cache'):
                snapshot.variant('objects', '0', backend='mlf-ncg')
            with self.assertRaisesRegex(ValueError, 'apply only to suite cache'):
                snapshot.variant('prefix', '0', target='linux-arm64')
            with self.assertRaisesRegex(ValueError, 'does not accept target'):
                snapshot.variant('suite', '2', backend='llvm', target='linux-arm64')

            # Env fallback activates mlf-ncg for suite without affecting objects/prefix.
            with mock.patch.dict(os.environ, MLF_CI_BACKEND='mlf-ncg'):
                self.assertEqual(snapshot.cache_keys('suite', '2'), (ncg_family, ncg_source, ncg_key))
                self.assertEqual(snapshot.variant('suite', '2'), 'suite-mlf-ncg-linux-arm64')
                self.assertEqual(snapshot.variant('objects', '0'), 'objects-O0')
                self.assertEqual(snapshot.variant('prefix', '2'), 'prefix')

                path = snapshot.archive_path('suite')
                ncg_manifest = dict(
                    format=suite.CLOSURE_FORMAT,
                    context=suite.context(backend='mlf-ncg', target='linux-arm64'),
                    backend='mlf-ncg',
                    target='linux-arm64',
                    codegen=codegen,
                )
                with zipfile.ZipFile(path, 'w') as archive:
                    archive.writestr('manifest.json', json.dumps(ncg_manifest))
                authority = self.root / 'suite-authority.json'
                with mock.patch.dict(os.environ, CACHE_KEY=ncg_key, EXPECTED_SHA256=snapshot.digest(path)), \
                        mock.patch.object(sys, 'argv', ['snapshot', 'authorize', 'suite', '2']):
                    snapshot.main()
                record = json.loads(authority.read_text())
                self.assertEqual(record, dict(
                    sha='a' * 40, key=ncg_key, digest=snapshot.digest(path), job='backends-suite',
                    backend='mlf-ncg', target='linux-arm64', codegen=codegen,
                ))

                # verify_authority binds exact artifact name ghc-authority-suite-mlf-ncg-linux-arm64-1.
                repo = {'full_name': 'mlf-lang/mlf', 'id': 99}
                run = dict(id=212, run_attempt=1, status='completed', event='push', head_branch='main',
                           conclusion='success', path='.github/workflows/ci.yml',
                           repository=repo, head_repository=repo, head_sha='a' * 40)
                auth_buf = io.BytesIO()
                with zipfile.ZipFile(auth_buf, 'w') as z:
                    z.writestr('suite-authority.json', json.dumps(record))
                auth_zip = self.root / 'ncg-auth.zip'
                auth_zip.write_bytes(auth_buf.getvalue())
                artifact = {
                    'id': 51, 'name': 'ghc-authority-suite-mlf-ncg-linux-arm64-1', 'expired': False,
                    'digest': 'sha256:' + snapshot.digest(auth_zip),
                    'workflow_run': dict(id=212, head_sha='a' * 40, repository_id=99, head_repository_id=99),
                }
                job = dict(id=91, run_id=212, run_attempt=1, head_branch='main', head_sha='a' * 40,
                           name='Prepare shared backend suite', status='completed', conclusion='success')
                job_log = ('2026-01-01T00:00:00Z SHA256 digest of uploaded artifact zip is ' + snapshot.digest(auth_zip)
                           + '\n2026-01-01T00:00:00Z Finalizing artifact upload'
                           + '\n2026-01-01T00:00:00Z Artifact ghc-authority-suite-mlf-ncg-linux-arm64-1.zip successfully finalized. Artifact ID 51\n')
                def download(argv, *, stdout, **kwargs):
                    if argv[-1].endswith('/jobs/91/logs'):
                        stdout.write(job_log.encode())
                        return
                    self.assertTrue(argv[-1].endswith('/artifacts/51/zip'))
                    stdout.write(auth_zip.read_bytes())
                with mock.patch.dict(os.environ, MATCHED_KEY=ncg_key), \
                        mock.patch.object(snapshot, 'api', side_effect=[run, {'artifacts': [artifact]}, {'total_count': 1, 'jobs': [job]}]), \
                        mock.patch.object(snapshot.subprocess, 'check_output', return_value='--allow-escape-sequences'), \
                        mock.patch.object(snapshot.subprocess, 'run', side_effect=download):
                    receipt = snapshot.verify_authority('suite', '2')
                self.assertEqual(receipt['backend'], 'mlf-ncg')
                self.assertEqual(receipt['target'], 'linux-arm64')
                self.assertEqual(receipt['codegen'], codegen)
                self.assertEqual(receipt['authority_digest'], artifact['digest'])

                # LLVM key must be rejected when MLF_CI_BACKEND=mlf-ncg.
                with mock.patch.dict(os.environ, MATCHED_KEY=llvm_family + 'a' * 40 + '-212-1'):
                    with self.assertRaisesRegex(ValueError, 'unknown cache key'):
                        snapshot.verify_authority('suite', '2')

    def test_authority_issuance_is_restricted_to_the_named_main_job(self):
        for kind,level,job in [('objects','0','ghc-o0'),('objects','2','ghc-o2'),('prefix','0','ghc-o2')]:
            snapshot.archive_path(kind).write_bytes(b'payload')
            authority = self.root / (kind+'-authority.json')
            env = dict(GITHUB_EVENT_NAME='push',GITHUB_REF='refs/heads/main',GITHUB_JOB=job,CACHE_KEY='key')
            with mock.patch.object(sys,'argv',['snapshot','authorize',kind,level]):
                for change in [dict(GITHUB_JOB='native'),dict(GITHUB_EVENT_NAME='pull_request'),dict(GITHUB_REF='refs/heads/topic')]:
                    with mock.patch.dict(os.environ,{**env,**change}), self.assertRaises(ValueError):
                        snapshot.main()
                    self.assertFalse(authority.exists())
                with mock.patch.dict(os.environ,env):
                    snapshot.main()
                self.assertEqual(json.loads(authority.read_text())['job'],job)
                authority.unlink()


if __name__ == '__main__':
    unittest.main()
