#!/usr/bin/env python3
"""Focused fault controls for the static local manifest auditor only."""
import json
import tempfile
import subprocess
import sys
import tomllib
import unittest
from pathlib import Path
from check_manifest_snapshot import snapshot, source_imports, strict_object

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / 'shared'))
import manifest_toml


MARKER = '-- mlf:syntax shared-haskell-v1\n'
APPROVED = ('{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes, '
            'KindSignatures, FlexibleContexts, FlexibleInstances, MultiParamTypeClasses, OverloadedStrings #-}\n')
SHARED = MARKER + APPROVED


class SnapshotControls(unittest.TestCase):
    def setUp(self):
        self.work = tempfile.TemporaryDirectory()
        self.addCleanup(self.work.cleanup)
        self.root = Path(self.work.name)
        self.manifest = self.root / 'mlf.toml'
        (self.root / 'Main.emlf').write_text('module Main where\nimport MLF.Primitive\nmain = 1\n')
        self.value = {'format': 1, 'name': 'probe', 'version': '0.1.0',
                      'executables': {'probe': {'main': 'Main.emlf'}}}

    def save(self, value=None):
        manifest_toml.write(self.manifest, value if value is not None else self.value)
        return snapshot(self.manifest)

    def lock_cli(self, raw):
        (self.root / 'mlf.lock').write_text(raw)
        return subprocess.run(
            [sys.executable, '-B', str(Path(__file__).with_name('check_manifest_snapshot.py')),
             '--manifest', str(self.manifest)], capture_output=True, text=True)

    def test_generated_manifest_uses_utf8_and_literal_module_keys(self):
        value = {'library': {'modules': {'A.B': 'λ/𐐀.emlf'}},
                 'tests': {'hello': {'stdout': '"\\\n\t\x7f', 'dependencies': []}},
                 'allow-prelude-module': False, 'format': 1}
        manifest_toml.write(self.manifest, value)
        raw = self.manifest.read_bytes()
        self.assertEqual(raw, manifest_toml.encode_checked(value))
        self.assertIn('λ/𐐀.emlf'.encode('utf-8'), raw)
        self.assertEqual(tomllib.loads(raw.decode('utf-8')), value)

    def test_reject_json_and_duplicate_toml_keys(self):
        for text in (json.dumps(self.value), 'format = 1\nformat = 1\n'):
            with self.subTest(text=text):
                self.manifest.write_text(text, encoding='utf-8')
                with self.assertRaises(tomllib.TOMLDecodeError):
                    snapshot(self.manifest)

    def test_cli_compact_and_formatted_lock(self):
        self.save()
        value = {'format': 2, 'packages': []}
        for raw in [json.dumps(value, sort_keys=True, separators=(',', ':')) + '\n',
                    json.dumps(value, indent=2) + '\n']:
            with self.subTest(raw=raw[:20]):
                result = self.lock_cli(raw)
                self.assertEqual(result.returncode, 0, result.stderr)

    def test_cli_rejects_snapshot_as_lock(self):
        value = self.save()
        self.assertEqual(value['format'], 1)
        valid = json.dumps(value)
        value['packages'][0]['sources']['Main.emlf'] = '0' * 64
        for raw in [valid, json.dumps(value), '{"format":1,"packages":[]}']:
            with self.subTest(raw=raw):
                result = self.lock_cli(raw)
                self.assertNotEqual(result.returncode, 0)
                self.assertIn('lock differs', result.stderr)
                self.assertEqual((self.root / 'mlf.lock').read_text(), raw)

    def test_cli_rejects_noncanonical_local_lock_shapes(self):
        value = self.save()
        for saved in [dict(value, format=2), {'format': 2, 'packages': [], 'extra': False},
                      {'format': 2, 'packages': {}}, {'format': 2}, []]:
            with self.subTest(saved=saved):
                result = self.lock_cli(json.dumps(saved))
                self.assertNotEqual(result.returncode, 0)
                self.assertIn('lock differs', result.stderr)

    def test_cli_duplicate_lock_key_refused(self):
        self.save()
        result = self.lock_cli('{"format":2,"format":2,"packages":[]}')
        self.assertNotEqual(result.returncode, 0)
        self.assertIn('duplicate JSON key', result.stderr)

    def test_cli_boolean_format_refused(self):
        self.save()
        value = {'format': True, 'packages': []}
        result = self.lock_cli(json.dumps(value))
        self.assertNotEqual(result.returncode, 0)
        self.assertIn('lock differs', result.stderr)

    def test_cli_float_format_refused(self):
        self.save()
        value = {'format': 2.0, 'packages': []}
        result = self.lock_cli(json.dumps(value))
        self.assertNotEqual(result.returncode, 0)
        self.assertIn('lock differs', result.stderr)

    def test_plain_snapshot_and_source_change(self):
        first = self.save()
        (self.root / 'Main.emlf').write_text('module Main where\nmain = 2\n')
        self.assertNotEqual(first, self.save())

    def test_shared_builtin_import(self):
        self.value['executables']['probe']['main'] = 'Main.hs'
        (self.root / 'Main.hs').write_text(SHARED + 'module Main where\nimport MLF.Primitive\nmain = 1\n')
        self.save()

    def test_shared_marker_after_formatter_pragmas(self):
        self.value['executables']['probe']['main'] = 'Main.hs'
        split = '{-# LANGUAGE RankNTypes #-}\n' + MARKER + APPROVED.replace('RankNTypes, ', '')
        (self.root / 'Main.hs').write_text(split + 'module Main where\nimport MLF.Primitive\nmain = 1\n')
        self.save()

    def test_shared_marker_must_be_unique_and_before_module(self):
        self.value['executables']['probe']['main'] = 'Main.hs'
        marker = '-- mlf:syntax shared-haskell-v1\n'
        body = 'module Main where\nimport MLF.Primitive\nmain = 1\n'
        for source in [body + marker, marker + marker + body,
                       '-- mlf:syntax future-v2\n' + marker + body]:
            with self.subTest(source=source):
                (self.root / 'Main.hs').write_text(source)
                with self.assertRaisesRegex(ValueError, 'shared-haskell-v1 marker'):
                    self.save()

    def test_hs_filename_requires_explicit_syntax_marker(self):
        self.value['executables']['probe']['main'] = 'Main.hs'
        (self.root / 'Main.hs').write_text('module Main where\nimport MLF.Primitive\nmain = 1\n')
        with self.assertRaisesRegex(ValueError, 'shared-haskell-v1 marker'):
            self.save()

    def test_legacy_explicit_standard_class_import(self):
        (self.root / 'Main.emlf').write_text('module Main where\nimport MLF.Primitive (Monad, return, bind)\nmain = 1\n')
        self.save()

    def test_legacy_cannot_supply_reserved_builtins(self):
        for module in ['Prelude', 'MLF.Primitive']:
            with self.subTest(module=module):
                (self.root / 'Main.emlf').write_text('module '+module+' where\nmain = 1\n')
                with self.assertRaisesRegex(ValueError, 'reserved builtin'):
                    self.save()

    def test_legacy_builtin_import_does_not_authorize_other_modules(self):
        (self.root / 'Main.emlf').write_text('module Main where\nimport MLF.Primitive\nimport MLF.Missing\nmain = 1\n')
        with self.assertRaisesRegex(ValueError, 'undeclared direct imports'):
            self.save()

    def test_shared_cannot_supply_reserved_builtin(self):
        self.value['executables']['probe']['main'] = 'Main.hs'
        (self.root / 'Main.hs').write_text(SHARED + 'module MLF.Primitive where\nmain = 1\n')
        with self.assertRaisesRegex(ValueError, 'reserved builtin'):
            self.save()

    def test_shared_does_not_authorize_arbitrary_import(self):
        self.value['executables']['probe']['main'] = 'Main.hs'
        (self.root / 'Main.hs').write_text(SHARED + 'module Main where\nimport Missing\nmain = 1\n')
        with self.assertRaisesRegex(ValueError, 'undeclared direct imports'):
            self.save()

    def test_indented_and_inline_imports_are_not_invisible(self):
        self.value['executables']['probe']['main'] = 'Main.hs'
        for body in ['module Main where {\n  import Missing;\n  main = 1\n}',
                     'module Main where {\n  import qualified Missing as M;\n  main = 1\n}',
                     'module Main where { import Missing; main = 1 }']:
            with self.subTest(body=body):
                (self.root / 'Main.hs').write_text(SHARED + body + '\n')
                with self.assertRaisesRegex(ValueError, 'undeclared direct imports'):
                    self.save()

    def test_comments_and_literals_do_not_invent_imports(self):
        self.value['executables']['probe']['main'] = 'Main.hs'
        (self.root / 'Main.hs').write_text(SHARED + 'module Main where {\n'
            ' {- import Missing; {- import AlsoMissing; -} -}\n'
            ' import qualified MLF.Primitive as P; -- import Missing\n'
            ' text = "import Missing; \\"quoted\\""; main = 1\n}\n')
        self.save()

    def test_primed_identifier_is_not_import_keyword(self):
        (self.root / 'Main.emlf').write_text("module Main where\nimport' = 1\nmain = import'\n")
        self.save()

    def test_host_foreign_import_is_not_a_module_dependency(self):
        source = ('module Host where\nimport MLF.Host.Base\n'
                  'foreign import ccall safe "mlf_ghc_host" host :: IO ()\n'
                  'foreign {- FFI declaration -}\nimport ccall unsafe "getProgArgv" args :: IO ()\n'
                  'import qualified Data.Text as Text\n')
        self.assertEqual(source_imports(source), ['MLF.Host.Base', 'Data.Text'])

    def test_foreign_identifier_does_not_hide_malformed_module_import(self):
        for prefix in ('notforeign ', "foreign' ", 'foreign unrelated\n', 'foreign; '):
            with self.subTest(prefix=prefix), self.assertRaisesRegex(ValueError, 'malformed source import'):
                source_imports(prefix + 'import qualified;')

    def test_unterminated_lexical_regions_fail_closed(self):
        for fragment in ['{- unfinished', 'text = "unfinished']:
            with self.subTest(fragment=fragment):
                (self.root / 'Main.emlf').write_text('module Main where\n'+fragment)
                with self.assertRaisesRegex(ValueError, 'unterminated source'):
                    self.save()

    def test_malformed_import_heads_fail_closed(self):
        self.value['executables']['probe']['main'] = 'Main.hs'
        for declaration in ['import qualified;', 'import lower;', 'import Missing..Bad;', 'import "package" MLF.Primitive;']:
            with self.subTest(declaration=declaration):
                (self.root / 'Main.hs').write_text(SHARED + 'module Main where { '+declaration+' main = 1 }\n')
                with self.assertRaisesRegex(ValueError, 'malformed source import'):
                    self.save()

    def test_headless_target_uses_declared_library_through_real_header(self):
        library = "P'_1.Mod_B'"
        (self.root / 'Lib.emlf').write_text(
            "{- outer {-\nmodule Fake where\n-} -}\n-- module Decoy\n-- mlf:syntax mlf-haskell-v1\n"
            "module {- between tokens -} " + library + " where { n = 1 }")
        self.value['library'] = {'modules': {library: 'Lib.emlf'}}
        program = "import qualified " + library + " as L\nmain = L.n\n"
        for marker in ('', '-- mlf:syntax mlf-haskell-v1\n'):
            with self.subTest(marker=marker):
                (self.root / 'Main.emlf').write_text(marker + program)
                self.assertEqual(set(self.save()['packages'][0]['sources']), {'Main.emlf', 'Lib.emlf'})
        self.value['library']['modules'] = {'Fake': 'Lib.emlf'}
        with self.assertRaisesRegex(ValueError, 'module declaration mismatch'):
            self.save()

    def test_titlecase_declaration_and_import_rejected_in_mlf_package(self):
        self.value['library'] = {'modules': {'ǅ': 'Library.emlf'}}
        (self.root / 'Library.emlf').write_text('module ǅ where { value = 42 }\n')
        (self.root / 'Main.emlf').write_text('module App where { import qualified ǅ as D; main = D.value }\n')
        with self.assertRaisesRegex(ValueError, 'must be ASCII'):
            self.save()

    def test_headless_file_is_only_an_emlf_target(self):
        for section in ('library', 'private'):
            with self.subTest(section=section):
                mapping = {'Main': 'Lib.emlf'}
                value = {'format': 1, 'name': 'probe', 'version': '0.1.0'}
                if section == 'library':
                    value['library'] = {'modules': mapping}
                else:
                    (self.root / 'App.emlf').write_text('module App where { main = 1 }')
                    value['executables'] = {'probe': {'main': 'App.emlf', 'modules': mapping}}
                (self.root / 'Lib.emlf').write_text('-- mlf:syntax mlf-haskell-v1\nx = 1\n')
                with self.assertRaisesRegex(ValueError, 'missing source module name'):
                    self.save(value)
        self.value['executables']['probe']['main'] = 'Main.hs'
        (self.root / 'Main.hs').write_text(SHARED + 'main = 1\n')
        with self.assertRaisesRegex(ValueError, 'missing source module name'):
            self.save()

    def test_shared_inventory_checks_header_whitespace_and_real_shared_profile(self):
        self.value['executables']['probe']['main'] = 'Main.hs'
        for text, error in [
            (SHARED + 'module\vMain where {}', 'spaces-only whitespace'),
            (SHARED + 'module Good.False where {}', 'reserved word'),
            (MARKER + 'module Main where {}', 'LANGUAGE extension set'),
        ]:
            with self.subTest(text=text):
                (self.root / 'Main.hs').write_bytes(text.encode())
                with self.assertRaisesRegex(ValueError, error):
                    self.save()

    def test_base_does_not_extend_shared_imports(self):
        base = self.root / 'base'
        base.mkdir()
        (base / 'Prelude.emlf').write_text(
            'module Prelude (Int) where\nimport MLF.Primitive (Int)\n')
        child = {'format': 1, 'name': 'mlf-base', 'version': '1.2.3',
                 'allow-prelude-module': True,
                 'library': {'modules': {'Prelude': 'Prelude.emlf'}}}
        manifest_toml.write(base / 'mlf.toml', child)
        self.value.update(name='main', dependencies={'mlf-base': {'path': 'base'}})
        source = 'module Main where { import qualified Prelude as P; main = 1 }\n'
        (self.root / 'Main.emlf').write_text(source)
        self.assertEqual(len(self.save()['packages']), 2)
        (self.root / 'Main.emlf').write_text(SHARED + source)
        with self.assertRaisesRegex(ValueError, 'legacy Prelude is outside shared-haskell-v1'):
            self.save()
        (self.root / 'Main.emlf').write_text(source)
        for version in ('', '1', '1.2', '1.2.3/library', '1..3', '1.2.3a'):
            with self.subTest(version=version):
                manifest_toml.write(base / 'mlf.toml', dict(child, version=version))
                with self.assertRaisesRegex(ValueError, 'reserved for mlf-base'):
                    self.save()

    def test_base_permission_does_not_follow_target_entry(self):
        (self.root / 'Main.emlf').write_text(
            'module Prelude (Int) where\nimport MLF.Primitive (Int)\n')
        self.value.update(name='mlf-base', library={'modules': {'Prelude': 'Main.emlf'}})
        self.value['allow-prelude-module'] = True
        with self.assertRaisesRegex(ValueError, 'reserved builtin module'):
            self.save()

    def test_missing_source(self):
        self.value['executables']['probe']['main'] = 'Missing.emlf'
        with self.assertRaisesRegex(ValueError, 'missing source'):
            self.save()

    def test_path_escape(self):
        self.value['executables']['probe']['main'] = '../Escape.emlf'
        with self.assertRaisesRegex(ValueError, 'escaping'):
            self.save()

    def test_absolute_path(self):
        self.value['executables']['probe']['main'] = str(self.root / 'Main.emlf')
        with self.assertRaisesRegex(ValueError, 'relative'):
            self.save()

    def test_undeclared_import(self):
        (self.root / 'Main.emlf').write_text('module Main where\nimport Missing\nmain = 1\n')
        with self.assertRaisesRegex(ValueError, 'undeclared direct imports'):
            self.save()

    def test_dependency_cycle(self):
        self.value['dependencies'] = {'probe': {'path': '.'}}
        with self.assertRaisesRegex(ValueError, 'cycle'):
            self.save()

    def test_remote_not_invented(self):
        self.value['dependencies'] = {'remote': {'github': 'owner/repo'}}
        with self.assertRaisesRegex(ValueError, 'unsupported non-local'):
            self.save()

    def test_duplicate_json_keys(self):
        with self.assertRaisesRegex(ValueError, 'duplicate JSON key'):
            json.loads('{"name":"a","name":"b"}', object_pairs_hook=strict_object)

    def test_unknown_target_dependency(self):
        self.value['executables']['probe']['dependencies'] = ['missing']
        with self.assertRaisesRegex(ValueError, 'unknown direct target dependency'):
            self.save()

    def test_private_module_header_mismatch(self):
        self.value['executables']['probe']['modules'] = {'Wrong': 'Main.emlf'}
        with self.assertRaisesRegex(ValueError, 'module declaration mismatch'):
            self.save()


if __name__ == '__main__':
    unittest.main()
