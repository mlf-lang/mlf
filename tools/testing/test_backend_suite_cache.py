#!/usr/bin/env python3
"""Exercise the hosted suite handoff through its producer and consumer commands."""
import concurrent.futures
from contextlib import chdir
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest
from unittest import mock
import zipfile

import backend_suite_cache as suite


def checksum(data):
    return hashlib.sha256(data).hexdigest()


@unittest.skipUnless(os.name == 'posix', 'the hosted suite runs on POSIX')
class BackendSuiteCacheTests(unittest.TestCase):
    def setUp(self):
        env_patch = mock.patch.dict(os.environ, {}, clear=False)
        env_patch.start()
        self.addCleanup(env_patch.stop)
        os.environ.pop('MLF_CI_BACKEND', None)
        os.environ.pop('MLF_BACKEND', None)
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
        self.runner = tool_dir / 'mlf-build-runner'
        self.runner.write_bytes(b'native scheduler')
        self.runner.chmod(0o755)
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
                          toolchain=toolchain, builds=decisions, **{'pending-publications': [publication]},
                          scheduler=[{'helper': dict(path=str(self.runner), sha256=checksum(self.runner.read_bytes()))}])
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
                      'RUNNER_ARCH', 'RUNNER_OS'):
            with self.subTest(field=field):
                self.cli('restore', self.archive, seal, self.cache, error='producer context differs',
                         env=dict(self.env, **{field: 'other'}))
        self.cli('restore', self.archive, seal, self.root/'other-cache', error='manager cache path differs')
        Path(self.build['toolchain']['compiler']['path']).write_bytes(b'changed compiler')
        self.cli('restore', self.archive, seal, self.cache, error='compiler differs from producer')
        self.assertFalse(self.cache.exists())

    def test_restore_ignores_runner_image_version_changes(self):
        seal = self.handoff()
        with zipfile.ZipFile(self.archive) as archive:
            manifest = json.loads(archive.read('manifest.json'))
            self.assertNotIn('ImageVersion', manifest['context'])
        different_image = dict(self.env, ImageVersion='20261129.29.1')
        self.assertEqual(self.cli('restore', self.archive, seal, self.cache, env=different_image)['imported'], 2)
        shutil.rmtree(self.cache)
        without_image = {key: value for key, value in self.env.items() if key != 'ImageVersion'}
        self.assertEqual(self.cli('restore', self.archive, seal, self.cache, env=without_image)['imported'], 2)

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

    def test_main_seed_is_atomic_and_reissued_from_only_current_decisions(self):
        seal = self.handoff()
        authority = dict(sha=self.env['GITHUB_SHA'], run_id='77', attempt='1', job_id=11, authority=12)
        current = dict(self.env, GITHUB_SHA='b'*40, GITHUB_RUN_ID='78', ImageVersion='20261129.29.1')
        with chdir(self.root), mock.patch.dict(os.environ, current):
            for change in (dict(sha='f'*40), dict(run_id='80'), dict(attempt='7')):
                with self.subTest(change=change), self.assertRaisesRegex(ValueError, 'producer context differs'):
                    suite.restore(self.archive, seal, self.cache, main_authority={**authority, **change})
                self.assertFalse(self.cache.exists())

            self.runner.write_bytes(b'different scheduler')
            with self.assertRaisesRegex(ValueError, 'scheduler runner differs'):
                suite.restore(self.archive, seal, self.cache, main_authority=authority)
            self.runner.write_bytes(b'native scheduler')

            with zipfile.ZipFile(self.archive) as original:
                broken = self.root / 'broken.zip'
                with zipfile.ZipFile(broken, 'w') as output:
                    for member in original.namelist():
                        data = original.read(member)
                        output.writestr(member, b'corrupt' if member.endswith('/program') else data)
            with self.assertRaisesRegex(ValueError, 'cache file digest mismatch'):
                suite.restore(broken, checksum(broken.read_bytes()), self.cache, main_authority=authority)
            self.assertFalse(self.cache.exists())
            self.assertEqual(suite.restore(self.archive, seal, self.cache, main_authority=authority)['imported'], 2)
            receipt = json.loads((self.cache / 'main-suite-restore.json').read_bytes())
            self.assertEqual((receipt['authority'], receipt['entries']), (12, 2))
            with self.assertRaisesRegex(ValueError, 'fresh manager cache'):
                suite.restore(self.archive, seal, self.cache, main_authority=authority)

        checked, executable = self.build['builds']
        self.assertTrue((self.cache / checked['key']).is_dir())
        self.build['builds'] = [dict(executable, cached=True)]
        self.report.write_text(json.dumps(self.build))
        fresh = self.root / 'fresh.zip'
        self.cli('pack', self.report, fresh, env=current)
        with zipfile.ZipFile(fresh) as z:
            manifest = json.loads(z.read('manifest.json'))
            self.assertEqual(manifest['context']['GITHUB_RUN_ID'], '78')
            self.assertEqual(manifest['context']['GITHUB_SHA'], 'b'*40)
            self.assertEqual(list(manifest['stamps']), [executable['key']])
            self.assertEqual(z.read('build-report.json'), self.report.read_bytes())
            self.assertFalse(any(n.startswith(checked['key']) for n in z.namelist()))

    def test_pinned_native_closure_survives_warm_generations_and_old_formats(self):
        json_bytes = lambda value: json.dumps(value).encode()
        self.env['RUNNER_TEMP'] = str(self.root)
        target = self.build['toolchain']['native-crate-target'] = {'machine':'fixture'}
        decisions, native_keys, choices, selected = [], [], [], []

        def write_entry(label, kind, inputs, contents, key=None):
            key = key or checksum(label.encode())
            directory = self.cache / key
            directory.mkdir(exist_ok=True)
            files = {}
            for name, data in contents.items():
                (directory/name).write_bytes(data)
                files[name] = checksum(data)
            raw = json_bytes(dict(key=key, inputs=inputs, files=files))
            (directory/'artifact.json').write_bytes(raw)
            decisions.append(dict(key=key,kind=kind,cached=False))
            return key, files

        for i in range(14):
            name = f'crate-{i}/library'
            checked, cf = write_entry('check-'+name, 'crate '+name, {'crate':name}, {'unit.mlfco':name.encode()})
            check_pin = dict(path=str(self.cache/checked/'unit.mlfco'),sha256=cf['unit.mlfco'])
            inputs = dict(crate_id=name, target=target, checked_closure={check_pin['path']:check_pin['sha256']})
            identity = checksum(name.encode())
            obj = ('object-'+name).encode()
            contract = json_bytes(dict(identity=identity,crate_id=name))
            detail = dict(format='MLF-NATIVE-ARTIFACT-1',status='eligible',identity=identity,crate_id=name,
                          inputs=inputs,sha256=checksum(obj),contract_sha256=checksum(contract))
            key,nf = write_entry('native-'+name,'native crate library',inputs,
                                 {'unit.o':obj,'contract.json':contract,'native.json':json_bytes(detail),'library.ll':b'IR'})
            native_keys.append(key)
            obj_pin = dict(path=str(self.cache/key/'unit.o'),sha256=nf['unit.o'])
            contract_pin = dict(path=str(self.cache/key/'contract.json'),sha256=nf['contract.json'])
            pin = dict(crate_id=name,identity=identity,object=obj_pin,contract=contract_pin,checked=check_pin,interfaces=[])
            choices.append(dict(status='eligible',crate_id=name,identity=identity,path=obj_pin['path'],sha256=obj_pin['sha256'],
                                contract_sha256=nf['contract.json'],pinned=pin))
            if i < 10:
                selected.append(dict(dependency=name,identity=identity,path=obj_pin['path'],sha256=obj_pin['sha256'],
                                     contract_sha256=nf['contract.json']))
        target_bytes=json_bytes(target)
        plan=json_bytes(dict(format='MLF-PINNED-NATIVE-DEPENDENCIES-1',dependencies=[r['pinned'] for r in choices],
                             target_sha256=checksum(target_bytes)))
        inventory=json_bytes(dict(objects=selected,dependency_modes=[
            dict(dependency=r['crate_id'],mode='native' if i<10 else 'unused') for i,r in enumerate(choices)]))
        checked_files={'unit.mlfco':b'root checked object','unit.mlfci':b'root interface'}
        root, hashes=write_entry('checked-root','crate target',{'native-plan':choices},
                                 {**checked_files,'native-plan.json':plan})
        basis = {'crate-path':str(self.cache/root),'metadata':hashes['unit.mlfci'],'object':hashes['unit.mlfco']}
        emitted_files = {'program.ll':b'IR','native-dependencies.json':inventory}
        write_entry('emission','LLVM emission',{**basis,'dependency-artifacts':choices},
                    {**emitted_files,'native-plan.json':plan,'native-target.json':target_bytes})
        for name in ('runtime object','LLVM object','native link'):
            write_entry(name,name,{}, {'data': name.encode()})
        pub,=self.build['pending-publications']
        binary=(self.report.parent/'bin/backends').read_bytes()
        _,pub['files']=write_entry('publication','executable mlf-tests:backends',
                                   {**basis,'native-dependencies':checksum(inventory)},
                                   {**checked_files,**emitted_files,'program':binary},key=pub['key'])
        self.build['builds']=decisions
        self.report.write_text(json.dumps(self.build))
        self.assertEqual(len(decisions),34)
        self.cli('pack', self.report, self.root/'cold-v2.zip')
        # The previous producer wrote its original v1 envelope with only explicit decisions.
        def make_v1(path, source, keys):
            with zipfile.ZipFile(source) as old, zipfile.ZipFile(path,'w') as new:
                manifest=json.loads(old.read('manifest.json'))
                v1={k: manifest[k] for k in ('context','build_report','stamps')}
                v1.update(format=suite.FORMAT, stamps={k:v for k,v in v1['stamps'].items() if k in keys})
                for member in old.namelist():
                    if member=='build-report.json' or member.split('/')[0] in keys:
                        new.writestr(member, old.read(member))
                new.writestr('manifest.json',json_bytes(v1))
        make_v1(self.archive,self.root/'cold-v2.zip',{v['key'] for v in decisions})
        seal=checksum(self.archive.read_bytes())
        authority=dict(sha='a'*40,run_id='77',attempt='1',job_id=2,authority=3,job='backends-suite',
                       digest=seal,authority_digest='sha256:'+'c'*64,key='suite-'+'a'*40+'-77-1')
        shutil.rmtree(self.cache)
        current=dict(self.env,GITHUB_SHA='b'*40,GITHUB_RUN_ID='78')
        with chdir(self.root),mock.patch.dict(os.environ,current):
            self.assertEqual(suite.restore(self.archive,seal,self.cache,main_authority=authority)['imported'],34)
        self.build['builds']=[dict(r,cached=True) for r in decisions if r['key'] not in native_keys[1:]]
        self.report.write_text(json.dumps(self.build))
        warm = self.root/'current.zip'
        changed = self.cache/native_keys[3]/'library.ll'
        changed.write_bytes(b'tampered')
        self.cli('pack', self.report, warm, env=current, error='cache file digest mismatch')
        self.assertFalse(warm.exists())
        changed.write_bytes(b'IR')
        self.build['toolchain']['native-crate-target'] = {'machine': 'changed-target'}
        self.report.write_text(json.dumps(self.build))
        self.cli('pack', self.report, warm, env=current, error='emitted native plan differs')
        self.assertFalse(warm.exists())
        self.build['toolchain']['native-crate-target'] = target
        self.report.write_text(json.dumps(self.build))
        checked_pin=choices[3]['pinned']['checked']
        checked_stamp=Path(checked_pin['path']).with_name('artifact.json')
        original_checked=checked_stamp.read_bytes()
        changed_checked=json.loads(original_checked)
        changed_checked['files']['unit.mlfco']=checksum(b'changed checked source')
        checked_stamp.write_bytes(json_bytes(changed_checked))
        self.cli('pack', self.report, warm, env=current, error='checked crate pin differs')
        self.assertFalse(warm.exists())
        checked_stamp.write_bytes(original_checked)
        stamp = self.cache/native_keys[3]/'artifact.json'
        pristine = stamp.read_bytes()
        modified=json.loads(pristine)
        modified['new-field']='not authorized'
        stamp.write_bytes(json_bytes(modified))
        self.cli('pack', self.report, warm, env=current, error='native stamp differs from authorized main archive')
        self.assertFalse(warm.exists())
        stamp.write_bytes(pristine)
        unused=checksum(b'stale-source')
        (self.cache/unused).mkdir()
        saved=self.cli('pack', self.report, warm, env=current)
        self.assertEqual(saved['entries'],34)
        with zipfile.ZipFile(warm) as z:
            m=json.loads(z.read('manifest.json'))
            self.assertEqual(z.read('build-report.json'),self.report.read_bytes())
            self.assertEqual(len(json.loads(z.read('build-report.json'))['builds']),21)
            self.assertEqual(set(m['supplemental_stamps']),set(native_keys[1:]))
            self.assertEqual(m['main_source']['digest'],seal)
            self.assertNotIn(unused,m['stamps'])
        old_warm=self.root/'old-warm.zip'
        make_v1(old_warm,warm,{r['key'] for r in self.build['builds']})
        old_seal=checksum(old_warm.read_bytes())
        shutil.rmtree(self.cache)
        self.assertEqual(self.cli('restore',old_warm,old_seal,self.cache,env=current)['imported'],21)
        shutil.rmtree(self.cache)
        with chdir(self.root),mock.patch.dict(os.environ,self.env):
            other=dict(authority,sha='b'*40,run_id='78',digest=old_seal)
            with self.assertRaisesRegex(ValueError,'missing cache entry'):
                suite.restore(old_warm,old_seal,self.cache,main_authority=other)
            self.assertFalse(self.cache.exists())
        self.assertEqual(self.cli('restore',warm,saved['sha256'],self.cache,env=current)['imported'],34)

    def test_mlf_ncg_suite_closure_isolation_and_env_fallback(self):
        json_bytes = lambda value: json.dumps(value).encode()
        self.env['RUNNER_TEMP'] = str(self.root)
        self.env['RUNNER_OS'] = 'Linux'
        self.env['RUNNER_ARCH'] = 'ARM64'
        codegen = {
            'backend': 'mlf-ncg',
            'codegen_id': 'mlf-ncg-linux-arm64-v1',
            'target': 'linux-arm64',
            'cpu': 'generic',
            'layout': 'aarch64-linux-v1',
        }
        target = {'machine': 'linux-arm64-fixture'}
        self.build['toolchain']['backend'] = 'mlf-ncg'
        self.build['toolchain']['native-crate-target'] = target
        decisions, native_keys, choices, selected = [], [], [], []

        def write_entry(label, kind, inputs, contents, key=None):
            key = key or checksum(label.encode())
            directory = self.cache / key
            directory.mkdir(exist_ok=True)
            files = {}
            for name, data in contents.items():
                (directory / name).write_bytes(data)
                files[name] = checksum(data)
            raw = json_bytes(dict(key=key, inputs=inputs, files=files))
            (directory / 'artifact.json').write_bytes(raw)
            decisions.append(dict(key=key, kind=kind, cached=False))
            return key, files

        # Clear default llvm entries so only mlf-ncg entries live in cache.
        shutil.rmtree(self.cache)
        self.cache.mkdir(parents=True)
        for i in range(2):
            name = f'ncg-crate-{i}/library'
            checked, cf = write_entry('ncg-check-' + name, 'crate ' + name, {'crate': name}, {'unit.mlfco': name.encode()})
            check_pin = dict(path=str(self.cache / checked / 'unit.mlfco'), sha256=cf['unit.mlfco'])
            inputs = dict(crate_id=name, target=target, codegen=codegen,
                          checked_closure={check_pin['path']: check_pin['sha256']})
            identity = checksum(('ncg-' + name).encode())
            obj = ('ncg-object-' + name).encode()
            contract = json_bytes(dict(identity=identity, crate_id=name))
            detail = dict(format='MLF-NATIVE-ARTIFACT-1', status='eligible', identity=identity, crate_id=name,
                          inputs=inputs, sha256=checksum(obj), contract_sha256=checksum(contract), codegen=codegen)
            key, nf = write_entry('ncg-native-' + name, 'native crate library', inputs,
                                  {'unit.o': obj, 'contract.json': contract, 'native.json': json_bytes(detail)})
            native_keys.append(key)
            obj_pin = dict(path=str(self.cache / key / 'unit.o'), sha256=nf['unit.o'])
            contract_pin = dict(path=str(self.cache / key / 'contract.json'), sha256=nf['contract.json'])
            pin = dict(crate_id=name, identity=identity, object=obj_pin, contract=contract_pin, checked=check_pin, interfaces=[])
            choices.append(dict(status='eligible', crate_id=name, identity=identity, path=obj_pin['path'],
                                sha256=obj_pin['sha256'], contract_sha256=nf['contract.json'], pinned=pin))
            if i == 0:
                selected.append(dict(dependency=name, identity=identity, path=obj_pin['path'],
                                     sha256=obj_pin['sha256'], contract_sha256=nf['contract.json']))
        target_bytes = json_bytes(target)
        plan = json_bytes(dict(format='MLF-PINNED-NATIVE-DEPENDENCIES-1',
                               dependencies=[r['pinned'] for r in choices], target_sha256=checksum(target_bytes)))
        inventory = json_bytes(dict(objects=selected, dependency_modes=[
            dict(dependency=r['crate_id'], mode='native' if i == 0 else 'unused') for i, r in enumerate(choices)]))
        checked_files = {'unit.mlfco': b'ncg root checked object', 'unit.mlfci': b'ncg root interface'}
        root, hashes = write_entry('ncg-checked-root', 'crate target', {'native-plan': choices, 'codegen': codegen},
                                   {**checked_files, 'native-plan.json': plan})
        basis = {'crate-path': str(self.cache / root), 'metadata': hashes['unit.mlfci'], 'object': hashes['unit.mlfco']}
        prog_obj = b'ncg-program-object'
        query = json_bytes({'backend': 'mlf-ncg', 'object_sha256': checksum(prog_obj), 'codegen': codegen})
        emitted_files = {'program.o': prog_obj, 'native-dependencies.json': inventory}
        write_entry('ncg-emission', 'MLF object emission',
                    {**basis, 'dependency-artifacts': choices, 'codegen': codegen, 'object-target': target},
                    {**emitted_files, 'native-plan.json': plan, 'native-target.json': target_bytes, 'codegen-query.json': query})
        pub, = self.build['pending-publications']
        binary = (self.report.parent / 'bin/backends').read_bytes()
        _, pub['files'] = write_entry('ncg-publication', 'executable mlf-tests:backends',
                                      {**basis, 'native-dependencies': checksum(inventory), 'codegen': codegen,
                                       'object-target': target, 'program-object': checksum(prog_obj)},
                                      {**checked_files, **emitted_files, 'program': binary}, key=pub['key'])
        self.build['builds'] = decisions
        self.build['codegen'] = [{'backend': 'mlf-ncg', 'codegen': codegen}]
        self.report.write_text(json.dumps(self.build))

        env_ncg = dict(self.env, MLF_CI_BACKEND='mlf-ncg')
        ncg_zip = self.root / 'ncg-suite.zip'
        saved = self.cli('pack', self.report, ncg_zip, env=env_ncg)
        with zipfile.ZipFile(ncg_zip) as z:
            manifest = json.loads(z.read('manifest.json'))
            self.assertEqual(manifest['format'], suite.CLOSURE_FORMAT)
            self.assertEqual(manifest['backend'], 'mlf-ncg')
            self.assertEqual(manifest['target'], 'linux-arm64')
            self.assertEqual(manifest['codegen'], codegen)
            self.assertEqual(manifest['context']['backend'], 'mlf-ncg')
            self.assertEqual(manifest['context']['target'], 'linux-arm64')

        # Cross-backend and wrong-target restores fail closed.
        shutil.rmtree(self.cache)
        self.cli('restore', ncg_zip, saved['sha256'], self.cache, '--backend', 'llvm',
                 env=self.env, error='producer context differs')
        self.cli('restore', ncg_zip, saved['sha256'], self.cache, '--backend', 'mlf-ncg',
                 '--target', 'darwin-arm64', env=self.env, error='producer context differs')
        self.cli('restore', ncg_zip, saved['sha256'], self.cache, '--backend', 'llvm',
                 '--target', 'linux-arm64', env=self.env, error='does not accept target')
        self.assertFalse(self.cache.exists())

        # Env-driven restore succeeds.
        self.assertEqual(self.cli('restore', ncg_zip, saved['sha256'], self.cache, env=env_ncg)['imported'], len(decisions))

        # Main seed + supplemental second-generation pack validates backend/target/codegen/key prefix.
        shutil.rmtree(self.cache)
        shutil.copyfile(ncg_zip, self.root / 'suite.zip')
        bad_authority = dict(sha='a' * 40, run_id='77', attempt='1', job_id=2, authority=3, job='backends-suite',
                             digest=saved['sha256'], authority_digest='sha256:' + 'c' * 64,
                             key='mlf-backends-suite-v1-fp-' + 'a' * 40 + '-77-1',
                             backend='mlf-ncg', target='linux-arm64', codegen=codegen)
        current = dict(env_ncg, GITHUB_SHA='b' * 40, GITHUB_RUN_ID='78')
        with chdir(self.root), mock.patch.dict(os.environ, current):
            self.assertEqual(suite.restore(ncg_zip, saved['sha256'], self.cache, main_authority=bad_authority)['imported'], len(decisions))
        self.build['builds'] = [dict(r, cached=True) for r in decisions if r['key'] != native_keys[1]]
        self.report.write_text(json.dumps(self.build))
        self.cli('pack', self.report, self.root / 'bad-warm.zip', env=current,
                 error='invalid mlf-ncg supplemental main source')
        good_authority = dict(bad_authority,
                              key='mlf-backends-suite-v1-mlf-ncg-linux-arm64-fp-' + 'a' * 40 + '-77-1')
        shutil.rmtree(self.cache)
        with chdir(self.root), mock.patch.dict(os.environ, current):
            self.assertEqual(suite.restore(ncg_zip, saved['sha256'], self.cache, main_authority=good_authority)['imported'], len(decisions))
        warm_zip = self.root / 'good-warm.zip'
        warm = self.cli('pack', self.report, warm_zip, env=current)
        with zipfile.ZipFile(warm_zip) as z:
            wm = json.loads(z.read('manifest.json'))
            self.assertEqual(wm['main_source']['backend'], 'mlf-ncg')
            self.assertEqual(wm['main_source']['target'], 'linux-arm64')
            self.assertEqual(wm['main_source']['codegen'], codegen)
            self.assertEqual(set(wm['supplemental_stamps']), {native_keys[1]})
        shutil.rmtree(self.cache)
        self.assertEqual(self.cli('restore', warm_zip, warm['sha256'], self.cache, env=current)['imported'], len(decisions))

    def test_mlf_ncg_rejects_llvm_artifacts_and_legacy_toolchain_fields(self):
        self.build['toolchain']['ncg'] = '/external/ncg'
        self.report.write_text(json.dumps(self.build))
        self.cli('pack', self.report, self.root / 'bad-ncg.zip', error='unexpected legacy ncg toolchain fields')
        del self.build['toolchain']['ncg']
        self.build['toolchain']['backend-crates'] = {'x': 'llvm'}
        self.report.write_text(json.dumps(self.build))
        self.cli('pack', self.report, self.root / 'bad-bc.zip', error='unexpected legacy ncg toolchain fields')
        del self.build['toolchain']['backend-crates']
        self.build['toolchain']['backend'] = 'mlf-ncg'
        self.build['toolchain']['native-crate-target'] = {'machine': 'fixture'}
        self.report.write_text(json.dumps(self.build))
        self.cli('pack', self.report, self.root / 'bad-ll.zip', '--backend', 'mlf-ncg',
                 error='missing program.o in mlf-ncg suite publication')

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
