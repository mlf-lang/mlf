"""Check the builtin mutation and same-job handoff without building a compiler."""
from pathlib import Path
import tempfile
import unittest
from unittest import mock

import context_controls as controls
from builtin_mutation import add_unit_constructor


class BuiltinMutation(unittest.TestCase):
    def test_live_unit_declaration(self):
        source = (controls.ROOT / 'libraries/mlf-language-core/Bootstrap/Data.hs').read_text()
        changed = add_unit_constructor(source)
        extra = ', ConstructorDecl "ExtraUnit" []'
        self.assertEqual(changed.count(extra), 1)
        self.assertEqual(changed.replace(extra, ''), source)

    def test_layout_and_invalid_targets(self):
        unit = 'unitDeclaration =\n  DataDecl "MLFLegacyUnit" []\n    [ ConstructorDecl "MLFLegacyUnit" [] ]'
        changed = add_unit_constructor(unit)
        self.assertIn('ConstructorDecl "MLFLegacyUnit" [], ConstructorDecl "ExtraUnit" []', changed)
        for source in ('', unit + '\n' + unit, changed, unit + '\nother = "ExtraUnit"'):
            with self.assertRaisesRegex(ValueError, 'unitDeclaration'):
                add_unit_constructor(source)


class ContextObjects(unittest.TestCase):
    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.root = Path(directory.name).resolve()
        self.destination = self.root / 'consumer'
        self.receipt = self.root / 'receipt.json'
        self.inputs = dict(inputs={'fixture.hs': 'source'}, ordinary_object_producer={'ghc': 'pinned'},
                           compilation={'flags': ['-i'], 'environment': {'GITHUB_RUN_ID': 'one'}})
        self.data = dict(self.inputs, complete=True, suite='datatype-context', module_pairs={},
                         checks=[{'optimization': '0'}, {'optimization': '2'}])
        for label in ('O0', 'O2'):
            objects = self.root / (label + '-objects')
            (objects / 'Foo').mkdir(parents=True)
            for module in ('Main', 'Foo/Bar'):
                for suffix in ('.hi', '.o'):
                    (objects / (module + suffix)).write_text(label)
            self.data['module_pairs'][label] = controls.module_pairs(objects)
        self.digest = self.save()

    def save(self):
        controls.guard.save(self.receipt, self.data)
        return controls.guard.sha(self.receipt)

    def stage(self):
        seed = controls.read_datatype(self.receipt, self.digest, self.inputs)
        return controls.import_pairs(*seed, 'O2', self.destination)

    def test_stages_only_independent_same_level_pairs(self):
        self.assertEqual(self.stage(), 1)
        self.assertEqual(sorted(p.name for p in self.destination.rglob('*') if p.is_file()),
                         ['Bar.hi', 'Bar.o'])
        for suffix in ('.hi', '.o'):
            path = self.destination / ('Foo/Bar' + suffix)
            self.assertEqual(path.read_text(), 'O2')
            self.assertFalse(path.samefile(self.root / 'O2-objects' / 'Foo' / path.name))

    def test_requires_matching_receipt_and_both_datatype_levels(self):
        self.receipt.write_bytes(self.receipt.read_bytes() + b' ')
        with self.assertRaisesRegex(RuntimeError, 'digest'):
            self.stage()
        for key, value in (('complete', False), ('suite', 'contract-context'),
                           ('checks', [{'optimization': '2'}])):
            with self.subTest(key=key):
                self.data[key], original = value, self.data[key]
                self.digest = self.save()
                with self.assertRaisesRegex(RuntimeError, 'completed datatype'):
                    self.stage()
                self.data[key] = original

    def test_failed_final_save_cannot_publish_success(self):
        save = controls.guard.save
        calls = []

        def fail_once(path, record):
            calls.append(record['complete'])
            if len(calls) == 2:
                raise OSError('final write')
            save(path, record)

        with mock.patch.object(controls.guard, 'save', fail_once), self.assertRaisesRegex(OSError, 'final write'):
            with controls.control_receipt(self.receipt, dict(self.data, complete=False)):
                pass
        self.assertEqual(calls, [False, True, False])
        failed = controls.guard.load(self.receipt)
        self.assertIs(failed['complete'], False)
        self.assertIn('final write', failed['error'])
        self.data['error'] = failed['error']
        self.digest = self.save()
        with self.assertRaisesRegex(RuntimeError, 'completed datatype'):
            self.stage()

    def test_requires_identical_inputs_producer_flags_and_job(self):
        for key in self.inputs:
            with self.subTest(key=key):
                changed = dict(self.inputs, **{key: {}})
                with self.assertRaisesRegex(RuntimeError, 'changed context'):
                    controls.read_datatype(self.receipt, self.digest, changed)

    def test_rejects_modified_object_or_swapped_levels(self):
        obj = self.root / 'O2-objects/Foo/Bar.o'
        obj.write_text('changed')
        with self.assertRaisesRegex(RuntimeError, 'objects changed'):
            self.stage()
        obj.write_text('O2')
        self.data['module_pairs']['O2'] = self.data['module_pairs']['O0']
        self.digest = self.save()
        with self.assertRaisesRegex(RuntimeError, 'objects changed'):
            self.stage()

    def test_rejects_partial_and_linked_modules(self):
        interface = self.root / 'O2-objects/Foo/Bar.hi'
        interface.unlink()
        with self.assertRaisesRegex(RuntimeError, 'incomplete'):
            self.stage()
        interface.symlink_to(self.root / 'O2-objects/Main.hi')
        with self.assertRaisesRegex(RuntimeError, 'linked'):
            self.stage()

    def test_default_ghc_jobs_stays_within_cpu_budget_and_choices(self):
        self.assertEqual(controls.default_ghc_jobs(1), 1)
        self.assertEqual(controls.default_ghc_jobs(2), 2)
        self.assertEqual(controls.default_ghc_jobs(3), 2)
        self.assertEqual(controls.default_ghc_jobs(4), 4)
        self.assertEqual(controls.default_ghc_jobs(16), 4)
        for cpus in (1, 2, 3, 4, 8):
            self.assertIn(controls.default_ghc_jobs(cpus), controls.GHC_JOBS_CHOICES)
        with mock.patch.object(controls.os, 'sched_getaffinity', return_value={0, 1}, create=True):
            self.assertEqual(controls.available_cpu_count(), 2)
            self.assertEqual(controls.default_ghc_jobs(), 2)
        with mock.patch.object(controls.os, 'sched_getaffinity', return_value={0}, create=True):
            self.assertEqual(controls.available_cpu_count(), 1)
            self.assertEqual(controls.default_ghc_jobs(), 1)

    def test_run_passes_ghc_jobs_in_argv_without_mutating_compilation_flags(self):
        # Execute context_controls.run() directly with mocked Runner and verify
        # -jN is passed in GHC argv while record['compilation']['flags'] stays
        # identical across worker counts so downstream reuse hashes match.
        receipts = {}
        observed_argvs = {}
        fake_auth = {'ghc': {'path': '/fake/ghc'}}
        for jobs in (1, 4):
            out = self.root / f'run-j{jobs}'
            producer = self.root / 'producer'
            producer.mkdir(exist_ok=True)
            argvs = []

            class FakeRunner:
                def __init__(self, _out, _limits):
                    pass

                def run(self, argv, _cwd, log_dir):
                    log_dir.mkdir(parents=True, exist_ok=True)
                    argvs.append(list(map(str, argv)))
                    if '--make' in argv:
                        odir = Path(argv[argv.index('-odir') + 1])
                        odir.mkdir(parents=True, exist_ok=True)
                        (odir / 'Mod.hi').write_text('hi')
                        (odir / 'Mod.o').write_text('o')
                        (log_dir / 'stdout').write_bytes(b'')
                        (log_dir / 'stderr').write_bytes(b'')
                    else:
                        (log_dir / 'stdout').write_bytes(b'PASS datatype context reuse: ok\n')
                        (log_dir / 'stderr').write_bytes(b'')

            fake_direct = mock.Mock()
            fake_direct.authenticate_build.return_value = fake_auth
            script = controls.HERE.parent / 'datatype-context' / 'run_controls.py'
            with mock.patch.object(controls.sys, 'argv', [
                str(script), '--producer', str(producer), '--output', str(out), '--ghc-jobs', str(jobs),
            ]), mock.patch.object(controls.guard, 'module', return_value=fake_direct), \
                mock.patch.object(controls.guard, 'Runner', FakeRunner), \
                mock.patch.object(controls.guard, 'SerialLock', mock.MagicMock()):
                controls.run(str(script), 'datatype-context', 'datatype context reuse', 'doc')
            receipts[jobs] = controls.guard.load(out / 'receipt.json')
            observed_argvs[jobs] = [a for a in argvs if '--make' in a]

        self.assertTrue(receipts[1]['complete'] and receipts[4]['complete'])
        self.assertEqual(receipts[1]['compilation'], receipts[4]['compilation'])
        for flag in receipts[4]['compilation']['flags']:
            self.assertFalse(flag.startswith('-j'), f'unexpected -j in compilation.flags: {flag}')
        self.assertTrue(all('-j1' in a for a in observed_argvs[1]))
        self.assertTrue(all('-j4' in a for a in observed_argvs[4]))


if __name__ == '__main__':
    unittest.main()
