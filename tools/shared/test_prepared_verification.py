#!/usr/bin/env python3
"""Fast mismatch controls for prepared-library production evidence."""
import hashlib
import json
import subprocess
from pathlib import Path
import tempfile
import os
import runpy
from unittest.mock import patch
import tomllib
import types
import unittest

import manifest_toml

HERE = Path(__file__).resolve().parent

def load(name):
    path = HERE / name
    module = types.ModuleType(name)
    module.__file__ = str(path)
    exec(compile(path.read_bytes(), str(path), 'exec'), module.__dict__)
    return module

V = load('verify_prepared_libraries.py')
B = load('build_prepared.py')

def dump(path, value):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(value))

class VerificationTests(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.job = Path(self.tmp.name).resolve()
        self.root = self.job / 'sources'
        self.root.mkdir()
        self.data = self.root / V.DATA
        self.data.parent.mkdir(parents=True)
        self.data.write_bytes(b'generated registry')
        pool_helper = self.root / 'tools/shared/pool_generated_strings.py'
        pool_helper.parent.mkdir(parents=True)
        pool_helper.write_bytes((HERE / 'pool_generated_strings.py').read_bytes())
        manifest_toml.write(self.root / 'shared-sources.toml', {'primitive_abi': 'mlf-primitive-108-v5', 'frontend_semantics': 'semantics', 'builtin_interface': 'builtin', 'source_roots': ['libraries']})
        (self.root / 'library.hs').write_bytes(b'raw\r\nsource')
        pins = {}
        for path in sorted(self.root.rglob('*')):
            if path.is_file():
                name = path.relative_to(self.root).as_posix()
                pins[name] = {'path': '/original/' + name, 'snapshot': str(path), 'sha256': V.sha(path), 'bytes': path.stat().st_size, 'mode': path.stat().st_mode & 0o777}
        inventory = [{'module': 'Library', 'path': './lexical//library.hs', 'sha256': V.sha(self.root / 'library.hs')}]
        identity = {'format': 'MLF-PREPARED-LIBRARY-JOB-1', 'roots': ['Library'], 'source_root': './lexical/', 'source_package': 'main', 'mode': 'ImplicitPrelude', 'primitive_abi': 'mlf-primitive-108-v5', 'frontend_semantics': 'semantics', 'library_inventory': inventory,
                    'source_hashes': {n: p['sha256'] for n, p in pins.items() if n != V.DATA}}
        key = hashlib.sha256(json.dumps(identity, sort_keys=True, separators=(',', ':')).encode()).hexdigest()
        generated = self.job / 'generated/MLF/PreparedLibraryData.hs'
        generated.parent.mkdir(parents=True)
        generated.write_bytes(self.data.read_bytes())
        request = {k: v for k, v in identity.items() if k != 'source_hashes'}
        request.update(input_identity=key, library_identity='mlf:prepared-library:' + key, generated_source=str(generated), output_directory=str(self.job / 'artifacts'), library_inventory=[{**inventory[0], 'buffer_path': str(self.root / 'library.hs')}])
        product = {'generated_source': str(generated), 'generated_sha256': V.sha(generated), 'artifacts': []}
        generator = self.job / 'build/generate-prepared-libraries'
        generator.parent.mkdir()
        generator.write_bytes(b'generator')
        first = {'complete': True, 'immutable_inputs_verified_after': True, 'input_identity': key, 'tools': {}, 'generator': {'path': str(generator), 'sha256': V.sha(generator)}, 'generated_product': product, 'canonical_snapshot_registry': str(self.data), 'commands': [{'label': name, 'exit_code': 0} for name in ['build-generate-prepared-libraries', 'generate']]}
        fresh = self.job / 'regeneration/generate-prepared-libraries'
        fresh.parent.mkdir()
        fresh.write_bytes(b'fresh generator')
        backup = self.job / 'regeneration/first/data'
        backup.parent.mkdir()
        backup.write_bytes(generated.read_bytes())
        second_request = {**request, 'query_directory': str(self.job / 'regeneration/fresh-queries')}
        dump(self.job / 'regeneration/request.json', second_request)
        second = {'complete': True, 'immutable_inputs_verified_after': True, 'input_identity': key, 'commands': [{'label': name, 'exit_code': 0} for name in ['rebuild-host', 'rebuild-supervisor', 'rebuild-generator', 'regenerate']], 'first_outputs': {str(generated): {'path': str(backup), 'sha256': V.sha(generated)}}, 'comparisons': [{'path': str(generated), 'bytes_equal': True, 'first_sha256': V.sha(generated), 'second_sha256': V.sha(generated)}], 'inputs': {**{p['snapshot']: p['sha256'] for p in pins.values()}, str(generator): V.sha(generator)}, 'independent_generator': {'path': str(fresh), 'sha256': V.sha(fresh)}, 'query_directory': second_request['query_directory'], 'request_sha256': V.sha(self.job / 'regeneration/request.json')}
        product.update(format='MLF-PREPARED-LIBRARY-GENERATION-1', input_identity=key,
                       schema='mlf-prepared-libraries/1/semantics/builtin/108', source_package='main',
                       modules=['Library'], source_paths=[inventory[0]['path']], source_sha256=[inventory[0]['sha256']],
                       user_program_cache=False, native_object_reuse=False)
        for prefix in ['builtin', 'library']:
            artifact = {'identity': request['library_identity'] if prefix == 'library' else 'builtin'}
            for field, suffix in [('metadata', '.mlfci'), ('object', '.mlfco')]:
                target = self.job / 'artifacts' / (prefix + suffix)
                target.parent.mkdir(exist_ok=True)
                target.write_bytes((prefix + field).encode())
                artifact[field + '_path'] = str(target)
                artifact[field + '_sha256'] = V.sha(target)
                saved = backup.parent / target.name
                saved.write_bytes(target.read_bytes())
                second['first_outputs'][str(target)] = {'path': str(saved), 'sha256': V.sha(saved)}
                second['comparisons'].append({'path': str(target), 'bytes_equal': True, 'first_sha256': V.sha(target), 'second_sha256': V.sha(target)})
            product['artifacts'].append(artifact)
        ghc, cc = self.job / 'ghc', self.job / 'cc'
        for tool in [ghc, cc]:
            tool.write_bytes(tool.name.encode())
            first['tools'][str(tool)] = V.sha(tool)
            second['inputs'][str(tool)] = V.sha(tool)
        commands = V.producer_commands(self.root, self.job, tomllib.loads((self.root / 'shared-sources.toml').read_text(encoding='utf-8')), str(ghc), str(cc))
        first['commands'] = [{'label': label, 'argv': argv, 'exit_code': 0} for label, argv in commands.items()]
        second['commands'] = [{'label': label, 'argv': argv, 'exit_code': 0} for label, argv in V.regeneration_commands(self.job, commands).items()]
        for name, value in [('source-pins.json', pins), ('owned-source.json', {'format': 1, 'inventory': sorted(pins), 'input_identity': key}), ('identity-input.json', identity), ('request.json', request), ('build/receipt.json', first), ('artifacts/generation.json', product), ('regeneration/receipt.json', second)]:
            dump(self.job / name, value)

    def test_valid_and_authentication(self):
        record = V.verify(self.root)
        V.authenticate(record, self.root)
        with self.assertRaises(ValueError):
            V.authenticate(None, self.root)

    def install_pooled_fixture(self):
        pooler = load('pool_generated_strings.py')
        raw = pooler.PROFILE + pooler.MODULE + '\nlibraries = ["x", "x"];\n}\n'
        pooled, proof = pooler.pool(raw)
        first = V.read(self.job / 'build/receipt.json')
        product = first['generated_product']
        generated = Path(product['generated_source'])
        generated.write_bytes(raw.encode('utf-8'))
        self.data.write_bytes(pooled.encode('utf-8'))
        product['generated_sha256'] = V.sha(generated)
        first['canonical_string_pool'] = proof
        second = V.read(self.job / 'regeneration/receipt.json')
        second['inputs'][str(self.data)] = V.sha(self.data)
        backup = second['first_outputs'][str(generated)]
        Path(backup['path']).write_bytes(generated.read_bytes())
        backup['sha256'] = V.sha(generated)
        for row in second['comparisons']:
            if row['path'] == str(generated):
                row['first_sha256'] = row['second_sha256'] = V.sha(generated)
        for name, record in [('build/receipt.json', first), ('artifacts/generation.json', product),
                             ('regeneration/receipt.json', second)]:
            dump(self.job / name, record)
        return generated, Path(backup['path'])

    def test_pooled_registry_preserves_raw_regeneration_contract(self):
        generated, backup = self.install_pooled_fixture()
        V.verify(self.root)
        self.assertEqual(generated.read_bytes(), backup.read_bytes())
        self.assertNotEqual(generated.read_bytes(), self.data.read_bytes())
        backup.write_bytes(self.data.read_bytes())
        with self.assertRaises(ValueError):
            V.verify(self.root)

    def test_pooled_registry_and_proof_mutations_rejected(self):
        self.install_pooled_fixture()
        original = self.data.read_bytes()
        self.data.write_bytes(original.replace(b'= "x"', b'= "y"'))
        with self.assertRaises(ValueError):
            V.verify(self.root)
        self.data.write_bytes(original)
        path = self.job / 'build/receipt.json'
        first = V.read(path)
        first['canonical_string_pool']['references'] += 1
        dump(path, first)
        with self.assertRaises(ValueError):
            V.verify(self.root)

    def test_nongenerated_source_mutation(self):
        (self.root / 'library.hs').write_bytes(b'normalized\nsource')
        with self.assertRaises(ValueError):
            V.verify(self.root)

    def test_canonical_module_mutation(self):
        self.data.write_bytes(b'other generated registry')
        with self.assertRaises(ValueError):
            V.verify(self.root)

    def test_extra_source_rejected(self):
        (self.root / 'extra.hs').write_text('extra')
        with self.assertRaises(ValueError):
            V.verify(self.root)

    def test_modes_preserved(self):
        (self.root / 'library.hs').chmod(0o755)
        with self.assertRaises(ValueError):
            V.verify(self.root)

    def test_request_and_regeneration_mismatches(self):
        cases = [('request.json', 'roots', ['Other']), ('request.json', 'input_identity', 'bad'), ('regeneration/receipt.json', 'complete', False), ('regeneration/receipt.json', 'comparisons', []), ('identity-input.json', 'source_hashes', {})]
        for filename, field, value in cases:
            with self.subTest(filename=filename, field=field):
                path = self.job / filename
                original = path.read_bytes()
                data = json.loads(original)
                data[field] = value
                dump(path, data)
                with self.assertRaises(ValueError):
                    V.verify(self.root)
                path.write_bytes(original)

    def test_generation_identity_and_source_closure_mismatches(self):
        for field, value in [('input_identity', 'stale'), ('schema', 'wrong'), ('modules', ['Other']),
                             ('source_paths', ['/rebased/library.hs']), ('source_sha256', ['wrong'])]:
            with self.subTest(field=field):
                product_path = self.job / 'artifacts/generation.json'
                first_path = self.job / 'build/receipt.json'
                before_product, before_first = product_path.read_bytes(), first_path.read_bytes()
                product, first = json.loads(before_product), json.loads(before_first)
                product[field] = value
                first['generated_product'] = product
                dump(product_path, product)
                dump(first_path, first)
                with self.assertRaises(ValueError):
                    V.verify(self.root)
                product_path.write_bytes(before_product)
                first_path.write_bytes(before_first)

    def test_producer_source_and_roots_mismatches(self):
        path = self.job / 'build/receipt.json'
        before = path.read_bytes()
        for replacement in ['-i/shadow', '/alternative/Generate.hs']:
            first = json.loads(before)
            command = next(row for row in first['commands'] if row['label'] == 'build-generate-prepared-libraries')
            argv = command['argv']
            index = next(i for i, arg in enumerate(argv) if arg.startswith('-i/')) if replacement.startswith('-i') else next(i for i, arg in enumerate(argv) if arg.endswith('/Generate.hs'))
            argv[index] = replacement
            dump(path, first)
            with self.assertRaises(ValueError):
                V.verify(self.root)
        path.write_bytes(before)

    def test_parallelism_must_match_both_generator_builds(self):
        first = self.job / 'build/receipt.json'
        second = self.job / 'regeneration/receipt.json'
        record = V.read(first)
        record['ghc_jobs'] = 4
        dump(first, record)
        with self.assertRaisesRegex(ValueError, 'producer argv'):
            V.verify(self.root)
        for path in (first, second):
            record = V.read(path)
            argv = next(row['argv'] for row in record['commands'] if '-j1' in row['argv'])
            argv[argv.index('-j1')] = '-j4'
            dump(path, record)
            if path == first:
                with self.assertRaisesRegex(ValueError, 'regeneration argv'):
                    V.verify(self.root)
        V.verify(self.root)
        for jobs in (0, True, '4', 8):
            dump(first, dict(V.read(first), ghc_jobs=jobs))
            with self.assertRaisesRegex(ValueError, 'job count'):
                V.verify(self.root)

    def test_regeneration_argv_mismatch(self):
        path = self.job / 'regeneration/receipt.json'
        receipt = V.read(path)
        receipt['commands'][-1]['argv'][-1] = '/stale/request.json'
        dump(path, receipt)
        with self.assertRaises(ValueError):
            V.verify(self.root)

    def test_backup_mutation(self):
        (self.job / 'regeneration/first/data').write_bytes(b'tampered')
        with self.assertRaises(ValueError):
            V.verify(self.root)

    def test_empty_registry(self):
        self.data.write_bytes((HERE.parents[1] / V.DATA).read_bytes())
        self.assertEqual(V.verify(self.root)['kind'], 'empty')

    def test_empty_marker_cannot_authorize_parser_override(self):
        canonical = (HERE.parents[1] / V.DATA).read_text()
        self.assertIn('libraries = []', canonical)
        self.assertIn('parseLibrary = Parser.parseModule', canonical)
        self.data.write_text(canonical.replace('parseLibrary = Parser.parseModule',
                                               'parseLibrary path text = Right forged'))
        with self.assertRaises(ValueError):
            V.verify(self.root)

    def test_empty_marker_cannot_authorize_module_release(self):
        canonical = (HERE.parents[1] / V.DATA).read_text()
        self.assertIn('moduleLibrary = Nothing;', canonical)
        self.data.write_text(canonical.replace('moduleLibrary = Nothing;',
                                               'moduleLibrary = Just ("a", "b", [], []);'))
        with self.assertRaises(ValueError):
            V.verify(self.root)

    def test_unowned_populated_registry(self):
        (self.job / 'owned-source.json').unlink()
        with self.assertRaises(FileNotFoundError):
            V.verify(self.root)

class SnapshotTests(unittest.TestCase):
    def test_complete_inventory_preserves_bytes_and_modes(self):
        with tempfile.TemporaryDirectory() as directory:
            base = Path(directory).resolve()
            source, job = base / 'repo', base / 'job'
            source.mkdir()
            subprocess.run(['git', 'init', '-q', str(source)], check=True)
            (source / '.gitignore').write_text('.mlf-build/\n')
            (source / 'tracked').write_bytes(b'raw\r\nbytes')
            subprocess.run(['git', '-C', str(source), 'add', '.'], check=True)
            (source / 'untracked-tool').write_text('#!/bin/sh\n')
            (source / 'untracked-tool').chmod(0o755)
            (source / '.mlf-build').mkdir()
            (source / '.mlf-build/noise').write_text('ignored')
            names = B.inventory(source)
            self.assertEqual(names, ['.gitignore', 'tracked', 'untracked-tool'])
            job.mkdir()
            for name, value in [('source-pins.json', {}), ('identity-input.json', {}), ('request.json', {}), ('receipt.json', {})]:
                dump(job / name, value)
            B.complete_snapshot(source, job, names)
            self.assertEqual((job / 'sources/tracked').read_bytes(), b'raw\r\nbytes')
            self.assertEqual((job / 'sources/untracked-tool').stat().st_mode & 0o777, 0o755)
            self.assertEqual(set(json.loads((job / 'source-pins.json').read_text())), set(names))

class FreshLeg(unittest.TestCase):
    """Stub only external production; exercise both regeneration loops and backups."""

    def job(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        job = Path(tmp.name).resolve()
        for folder in ['build', 'artifacts', 'sources/bootstrap/MLF', 'generated/MLF']:
            (job / folder).mkdir(parents=True)
        commands = [(n, ['cc', '-o', str(job / 'build' / (n + '.o'))]) for n in ['host', 'supervisor']]
        commands += [('build-generate-prepared-libraries', ['ghc', '--make', '-odir', 'a', '-hidir', 'a', '-o', 'x']),
                     ('generate', ['x'])]
        first = {'commands': [dict(label=n, argv=a, exit_code=0) for n,a in commands],
                 'tools': {}, 'complete': True, 'immutable_inputs_verified_after': True}
        return job, first

    def prepared(self, omit, bad_path=False):
        script = HERE.parent / 'experimental/prepared-libraries/regenerate.py'
        main = runpy.run_path(str(script))['main']
        digest = main.__globals__['sha']
        job, first = self.job()
        directory = job / 'artifacts'
        generated = job / 'generated/MLF/PreparedLibraryData.hs'
        canonical = job / 'sources/bootstrap/MLF/PreparedLibraryData.hs'
        canonical.write_bytes(b'pooled')
        generated.write_bytes(b'raw')
        request = dict(input_identity='test', output_directory=str(directory), generated_source=str(generated))
        product = dict(generated_source=str(generated), generated_sha256=digest(generated), artifacts=[])
        for prefix in ['builtin', 'library']:
            artifact = {}
            for label, ext in [('metadata', '.mlfci'), ('object', '.mlfco')]:
                path = directory / (prefix + ext)
                path.write_text(path.name)
                artifact[label + '_path'] = str(path)
                artifact[label + '_sha256'] = digest(path)
            product['artifacts'].append(artifact)
        if bad_path:
            product['artifacts'][1].update(object_path=str(canonical), object_sha256=digest(canonical))
        (directory / 'generation.json').write_text(json.dumps(product))
        initial = {p:p.read_bytes() for p in [generated, *directory.iterdir()]}
        tool = job / 'build/generate-prepared-libraries'
        tool.write_bytes(b'first')
        first.update(generated_product=product, canonical_snapshot_registry=str(canonical),
                     canonical_string_pool=dict(pooled_sha256=digest(canonical)),
                     generator=dict(path=str(tool),sha256=digest(tool)))
        for name, data in [('source-pins.json',{}), ('request.json',request), ('build/receipt.json',first)]:
            (job / name).write_text(json.dumps(data))

        def run(argv, **kw):
            if '-o' in argv:
                Path(argv[argv.index('-o') + 1]).write_bytes(b'cold')
            else:
                self.assertEqual(argv[0],str(job / 'regeneration/generate-prepared-libraries'))
                self.assertEqual(json.loads(Path(argv[1]).read_text())['query_directory'],
                                 str(job / 'regeneration/fresh-queries'))
                for path, data in initial.items():
                    if omit not in ('all',path.name):
                        if omit == 'different-json' and path.name == 'generation.json':
                            data += b'\n'
                        path.write_bytes(data)
            return types.SimpleNamespace(returncode=0)

        def call():
            with patch.dict(main.__globals__, subprocess=types.SimpleNamespace(run=run), print=lambda *_: None), \
                    patch('sys.argv',[str(script),'--job',str(job)]):
                main()
        return job, call, initial

    def test_prepared_must_emit_every_file(self):
        for omit in [None, 'all', 'generation.json', 'different-json', 'builtin.mlfci',
                     'builtin.mlfco', 'library.mlfci', 'library.mlfco', 'PreparedLibraryData.hs']:
            with self.subTest(omit=omit):
                job, call, initial = self.prepared(omit)
                if omit == 'different-json':
                    with self.assertRaisesRegex(ValueError,'same-path regeneration changed generation.json'):
                        call()
                    regenerated = job / 'artifacts/generation.json'
                    self.assertEqual(json.loads(regenerated.read_bytes()),json.loads(initial[regenerated]))
                    self.assertNotEqual(regenerated.read_bytes(),initial[regenerated])
                elif omit:
                    with self.assertRaisesRegex(ValueError,'missing or aliased'):
                        call()
                else:
                    call()
                r = json.loads((job / 'regeneration/receipt.json').read_text())
                self.assertIs(r['complete'],omit is None)
                self.assertEqual(len(r['first_outputs']),5)
                self.assertEqual(r['commands'][-1]['exit_code'],0)
                self.assertEqual(len(r['comparisons']),0 if omit else 5)
                for path, data in initial.items():
                    backup = (job / 'regeneration/first/artifacts-generation.json'
                              if path.name == 'generation.json' else Path(r['first_outputs'][str(path)]['path']))
                    self.assertEqual(backup.read_bytes(),data)
                self.assertEqual((job / 'sources/bootstrap/MLF/PreparedLibraryData.hs').read_bytes(),b'pooled')

    def test_prepared_rejects_unowned_or_aliased_paths_before_moving_anything(self):
        for mode in ['registry', 'symlink', 'hardlink']:
            with self.subTest(mode=mode):
                job, call, initial = self.prepared(None,mode=='registry')
                if mode != 'registry':
                    src = job / 'artifacts/library.mlfco'
                    alias = job / 'unrelated'
                    src.rename(alias)
                    if mode=='hardlink':
                        os.link(alias,src)
                    else:
                        src.symlink_to(alias)
                with self.assertRaisesRegex(ValueError,'unexpected first artifact path|missing or aliased'):
                    call()
                self.assertEqual({p:p.read_bytes() for p in initial},initial)

    def test_refuse_stale_destination_and_changed_or_overlapping_backup(self):
        cls = runpy.run_path(str(HERE.parent / 'experimental/prepared-libraries/regenerate.py'))['FirstOutputs']
        for flaw in ['existing', 'stale', 'tampered', 'alias']:
            with self.subTest(flaw=flaw):
                job, _ = self.job()
                src, backup = job / 'src', job / 'backup'
                src.write_bytes(b'first')
                rows = [(src, backup, hashlib.sha256(b'first').hexdigest())]
                if flaw=='existing':
                    backup.write_bytes(b'other')
                    with self.assertRaisesRegex(ValueError,'unexpected backup path'):
                        cls(job,rows)
                    self.assertEqual(src.read_bytes(),b'first')
                    self.assertEqual(backup.read_bytes(),b'other')
                    continue
                saved = cls(job,rows)
                if flaw=='alias':
                    saved.before_generation()
                    os.link(backup,src)
                    with self.assertRaisesRegex(ValueError,'missing or aliased'):
                        saved.after_generation()
                else:
                    if flaw=='stale':
                        src.write_bytes(b'first')
                    else:
                        backup.chmod(0o644)
                        backup.write_bytes(b'other')
                    with self.assertRaisesRegex(ValueError,'stale output or changed first bytes'):
                        saved.before_generation()

    def native(self, omit):
        install = runpy.run_path(str(HERE / 'native_install.py'))['install']
        g = install.__globals__
        job, first = self.job()
        source, native = job / 'sources', job / 'native'
        (job / 'build/receipt.json').write_text(json.dumps(first))
        (source / 'shared-sources.toml').write_text('modules = []')
        (source / 'tools/shared').mkdir(parents=True)
        (source / 'tools/shared/native_install.py').write_bytes(b'fixture')
        helper = 'tools/experimental/prepared-libraries/regenerate.py'
        (source / helper).parent.mkdir(parents=True)
        (source / helper).write_bytes((HERE.parents[1] / helper).read_bytes())
        identity = {'source_hashes': {helper: g['sha'](source / helper)}}
        key = hashlib.sha256(json.dumps(identity, sort_keys=True, separators=(',', ':')).encode()).hexdigest()
        pin = dict(snapshot=str(source / helper), bytes=(source / helper).stat().st_size,
                   sha256=identity['source_hashes'][helper])
        for name, data in [('source-pins.json',{helper:pin}), ('identity-input.json',identity),
                           ('owned-source.json',dict(input_identity=key,inventory=[helper])),
                           ('request.json',dict(input_identity=key,library_identity='mlf:prepared-library:'+key))]:
            (job / name).write_text(json.dumps(data))
        (source / g['DATA']).write_bytes(b'disabled')
        clang, config = job / 'clang', job / 'native-config.json'
        clang.write_bytes(b'fixture')
        config.write_text(json.dumps(dict(clang=str(clang),runtime_flags=[],link_args=[])))
        abi = dict(export_abi='mlf-crate-boxed/2',runtime_abi='mlf_require_runtime_v10_abi')
        contract = dict(abi,format='MLF-NATIVE-CRATE-1',crate_id='main',identity='a'*64,
                        status='eligible',imports=[],exports=[],constructor_tags=[])
        meta = dict(abi,format='MLF-NATIVE-INSTALLATION-1',
                    providers=[dict(contract=contract,llvm='library-0.ll')])
        seen = []

        def run(argv, **kw):
            if argv[-2:]==['-o','-']:
                return types.SimpleNamespace(stdout=b'target triple = "test"\ntarget datalayout = "test"\n')
            if Path(argv[0]).name=='generate-native':
                seen.append(Path(argv[0]).parent.name)
                self.assertEqual(argv[1:],[str(native),str(native/'metadata.json')])
                outputs = {'metadata.json':json.dumps(meta),'library-0.ll':'IR'}
            else:
                dest = Path(argv[argv.index('-o')+1])
                if dest.parent!=native:
                    dest.write_bytes(b'cold')
                    return types.SimpleNamespace(returncode=0)
                outputs = {dest.name:dest.name}
                if '-MF' in argv:
                    outputs['runtime.d'] = 'runtime.o: shared-sources.toml'
            for name, data in outputs.items():
                if len(seen)!=2 or omit not in ('all',name):
                    (native / name).write_text(data)
            return types.SimpleNamespace(returncode=0)

        def call():
            with patch.dict(g, EMPTY_SHA256=g['sha'](source / g['DATA']),
                            subprocess=types.SimpleNamespace(run=run,PIPE=-1),
                            producer_closure=lambda *_: {}, native_tool_inputs=lambda _: {},
                            manifest_for=lambda *_: {}, runtime_contract=lambda _: {},
                            registry=lambda *_: b'installed',verify=lambda _: None):
                install(job, config)
        return job, call, seen

    def test_native_replay_helper_requires_staged_pin_and_request_identity(self):
        for fault in ['same-size', 'forged-pin', 'foreign-identity', 'wrong-snapshot']:
            with self.subTest(fault=fault):
                job, call, seen = self.native(None)
                helper = 'tools/experimental/prepared-libraries/regenerate.py'
                script = job / 'sources' / helper
                pins = job / 'source-pins.json'
                content = json.loads(pins.read_text())
                if fault == 'same-size':
                    script.write_bytes(b'#' * script.stat().st_size)
                elif fault == 'forged-pin':
                    script.write_bytes(script.read_bytes() + b'\n')
                    content[helper].update(bytes=script.stat().st_size,
                                           sha256=hashlib.sha256(script.read_bytes()).hexdigest())
                elif fault == 'foreign-identity':
                    target = job / 'identity-input.json'
                    target.write_text(json.dumps(dict(json.loads(target.read_text()),unexpected=True)))
                else:
                    content[helper]['snapshot'] = str(HERE.parents[1] / helper)
                pins.write_text(json.dumps(content))
                with self.assertRaisesRegex(ValueError, 'replay (helper|input identity)'):
                    call()
                self.assertEqual(seen,[])
                self.assertFalse((job / 'native/first').exists())
                self.assertEqual((job / 'sources/bootstrap/MLF/PreparedNativeData.hs').read_bytes(),b'disabled')

    def test_native_partial_and_total_noops_fail_before_installing(self):
        for omit in [None, 'all', 'metadata.json', 'target.ll', 'library-0.ll',
                     'library-0.o', 'runtime.d', 'runtime.o']:
            with self.subTest(omit=omit):
                job, call, seen = self.native(omit)
                if omit:
                    with self.assertRaises((ValueError, FileNotFoundError)):
                        call()
                else:
                    call()
                self.assertEqual(seen,['first','fresh'])
                r = json.loads((job / 'native/receipt.json').read_text())
                self.assertIs(r['complete'],omit is None)
                self.assertEqual(len(r['first_outputs']),9)
                self.assertTrue(all(row['exit_code']==0 for row in r['commands']))
                self.assertEqual(len(r['comparisons']),0 if omit else 9)
                for path, row in r['first_outputs'].items():
                    backup = job / 'native/first' / Path(path).name
                    self.assertEqual(Path(row['path']),backup)
                    self.assertTrue(backup.is_file())
                self.assertEqual((job / 'sources/bootstrap/MLF/PreparedNativeData.hs').read_bytes(),
                                 b'disabled' if omit else b'installed')


if __name__ == '__main__':
    unittest.main()
