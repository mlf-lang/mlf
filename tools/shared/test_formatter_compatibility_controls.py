#!/usr/bin/env python3
"""Failure-boundary tests for the formatter runner, without a compiler install."""
import tomllib
import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest import mock

import manifest_toml
import test_formatter_compatibility as runner


class RunnerControls(unittest.TestCase):
    def test_exact_recursive_corpus(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            expected = ['libraries/a/A.hs', 'libraries/b/deep/B.hs',
                        'tools/shared/fixtures/formatter/deep/C.hs']
            for name in expected + ['libraries/a/skip.txt', 'tests/Excluded.hs']:
                path = root / name
                path.parent.mkdir(parents=True, exist_ok=True)
                path.write_text('test')
            self.assertEqual([str(p.relative_to(root)) for p in runner.corpus_sources(root)], expected)
            added = root / 'libraries/b/New.hs'
            added.write_text('new')
            self.assertIn(added, runner.corpus_sources(root))

    def test_source_changes_invalidate_snapshot(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            for name in ['shared-sources.json', 'tools/shared/FormatterCompatibility.hs',
                         'tools/shared/test_formatter_compatibility.py', 'host/ghc/cbits/host.c',
                         'runtime/mlf_process_supervisor.c', 'libraries/a/A.hs']:
                path = root / name
                path.parent.mkdir(parents=True, exist_ok=True)
                path.write_text('before')
            before = runner.source_inputs(root, ['libraries/a'])
            source = root / 'libraries/a/A.hs'
            source.write_text('after')
            self.assertNotEqual(before, runner.source_inputs(root, ['libraries/a']))
            source.write_text('before')
            self.assertEqual(before, runner.source_inputs(root, ['libraries/a']))
            fixture = root / 'tools/shared/fixtures/formatter/New.hs'
            fixture.parent.mkdir(parents=True)
            fixture.write_text('new fixture')
            self.assertNotEqual(before, runner.source_inputs(root, ['libraries/a']))

    def test_safe_flags(self):
        self.assertEqual(runner.FORMAT_FLAGS,
                         ['--no-cabal', '--no-dot-ormolu', '--check-idempotence', '--color', 'never'])

    def test_pinned_tool_versions_accept_both_banner_forms(self):
        runner.require_tool_versions('9.14.1', 'ormolu 0.9.0.0\nusing ghc-lib-parser 9.14.1.20251220')
        runner.require_tool_versions('9.14.1', 'ormolu 0.9.0.0 development')
        for ghc, banner in [('9.14.2', 'ormolu 0.9.0.0'), ('9.14.1', 'ormolu 0.9.0.01')]:
            with self.subTest(ghc=ghc, banner=banner), self.assertRaises(RuntimeError):
                runner.require_tool_versions(ghc, banner)

    def test_missing_tool_leaves_incomplete_receipt(self):
        with tempfile.TemporaryDirectory() as tmp:
            output = Path(tmp) / 'run'
            result = subprocess.run([sys.executable, runner.__file__, '--ghc',
                                     str(Path(tmp) / 'absent'), '--output', str(output)], capture_output=True)
            self.assertNotEqual(result.returncode, 0)
            receipt = json.loads((output / 'receipt.json').read_text())
            self.assertFalse(receipt['completed'])
            self.assertEqual(receipt['passed_count'], 0)

    def test_output_reuse_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            sentinel = Path(tmp) / 'receipt.json'
            sentinel.write_text('preserve')
            result = subprocess.run([sys.executable, runner.__file__, '--output', tmp], capture_output=True)
            self.assertNotEqual(result.returncode, 0)
            self.assertEqual(sentinel.read_text(), 'preserve')

    def test_timeout_preserves_logs(self):
        with tempfile.TemporaryDirectory() as tmp:
            output = Path(tmp)
            (output / 'logs').mkdir()
            receipt = {'commands': []}
            with self.assertRaisesRegex(RuntimeError, 'timed out'):
                runner.run([sys.executable, '-c', 'import time; print("started", flush=True); time.sleep(10)'],
                           output, 'timeout', 1, receipt)
            self.assertTrue(receipt['commands'][0]['timed_out'])
            self.assertEqual((output / 'logs/timeout.stdout').read_text(), 'started\n')
            self.assertTrue((output / 'logs/timeout.stderr').exists())

    def test_nonzero_cannot_pass(self):
        with self.assertRaises(RuntimeError):
            runner.require_success((1, 'PASS', ''), 'fake')

    def test_emlf_discovery_skips_build_outputs(self):
        root = Path('project')
        source = root / 'Main.emlf'
        entries = [source, root / '.mlf-build/Copy.emlf', root / 'sub/.mlf-build/Copy.emlf']
        with mock.patch.object(Path, 'rglob', return_value=entries):
            self.assertEqual(runner._emlf_files(root), [source])

    def test_pure_emlf_corpus_uses_module_headers_and_auditable_exclusions(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            files = {
                'libraries/a/A.hs': 'module A where\nx = 1\n',
                'examples/Pure.emlf': (
                    '-- mlf:syntax mlf-haskell-v1\n'
                    '{- outer {- nested -} comment -}\n'
                    'module Pure (exists, bot) where\n'
                    'exists :: Int -> Int\n'
                    'exists bot = bot\n'
                    'f bot = [1 :: Int | bot]\n'
                    'g bot = (if True then 1 :: Int else bot)\n'
                ),
                'examples/ExplicitBrace.emlf': (
                    'module ExplicitBrace where { f ::\n'
                    '  exists a. a -> a; f x = x }\n'
                ),
                'examples/CtrlEscape.emlf': (
                    'module CtrlEscape where\n'
                    's = "\\^\\"\n'
                    'f :: exists a. a -> a\n'
                    'f x = x\n'
                ),
                'examples/DashOpExport.emlf': (
                    'module DashOpExport ((<-->)) where\n'
                    'x <--> y = x\n'
                ),
                'examples/ExcludedExt.emlf': 'module ExcludedExt where\nf :: forall (a >= Int). a -> a\nf x = x\n',
                'examples/Script.emlf': 'x = 1\n',
                'examples/CommentOnlyModule.emlf': '-- module Fake where\nx = 1\n',
            }
            for rel, content in files.items():
                path = root / rel
                path.parent.mkdir(parents=True, exist_ok=True)
                path.write_text(content, encoding='utf-8')
            exclusions = {'examples/ExcludedExt.emlf': 'bounded forall'}
            self.assertEqual(
                [str(p.relative_to(root)) for p in runner.corpus_sources(root)],
                ['libraries/a/A.hs'],
            )
            # Without an explicit exclusion entry, every named .emlf module (including
            # operator exports containing --, tricky pure Haskell forms, and unclassified
            # MLF-extension modules) is selected so nothing is silently skipped.
            self.assertEqual(
                [str(p.relative_to(root))
                 for p in runner.pure_emlf_sources(root, mlf_extension_modules=exclusions)],
                ['examples/CtrlEscape.emlf', 'examples/DashOpExport.emlf',
                 'examples/ExplicitBrace.emlf', 'examples/Pure.emlf'],
            )
            self.assertEqual(
                [str(p.relative_to(root))
                 for p in runner.corpus_sources(
                     root, include_pure_emlf=True, mlf_extension_modules=exclusions)],
                ['libraries/a/A.hs', 'examples/CtrlEscape.emlf', 'examples/DashOpExport.emlf',
                 'examples/ExplicitBrace.emlf', 'examples/Pure.emlf'],
            )
            # Stale exclusions (missing or losing their module header) must fail loudly.
            with self.assertRaisesRegex(RuntimeError, 'stale MLF extension'):
                runner.pure_emlf_sources(
                    root,
                    mlf_extension_modules={**exclusions, 'examples/Missing.emlf': 'stale'},
                )
            with self.assertRaisesRegex(RuntimeError, 'stale MLF extension'):
                runner.pure_emlf_sources(
                    root,
                    mlf_extension_modules={'examples/Script.emlf': 'headerless'},
                )

    def test_original_path_selects_one_package_context_for_both_parses(self):
        root = runner.ROOT
        sources = runner.corpus_sources(root, include_pure_emlf=True)
        inputs = runner.source_inputs(root, [], include_pure_emlf=True)
        manifest = root / 'libraries/mlf-base/mlf.toml'
        self.assertEqual(inputs[str(manifest.relative_to(root))], runner.sha(manifest))
        self.assertEqual(inputs[str(runner.PACKAGE_CHECK)], runner.sha(root / runner.PACKAGE_CHECK))
        spec = tomllib.loads(manifest.read_text(encoding='utf-8'))
        identity = f"mlf-base/{spec['version']}/library"
        modules = {manifest.parent / path for path in spec['library']['modules'].values()}
        prelude = manifest.parent / 'Prelude.emlf'
        fixture_dir = root / 'tests/fixtures/base-library'
        consumers = {fixture_dir / (name + '.emlf') for name in (
            'IOCases', 'EvalMain', 'StrictFold', 'ConstOnly', 'LinesMain', 'ContentsMain', 'LawMain',
            'PreludeMethods')}
        reexports = {fixture_dir / 'PrimitiveOnly.emlf', fixture_dir / 'ReexportMain.emlf'}
        fixtures = consumers | reexports
        self.assertIn(prelude, modules)
        self.assertEqual(set(fixture_dir.glob('*.emlf')), fixtures)
        outside = root / 'tests/fixtures/base-library-other'
        others = [outside / 'Prelude.emlf', outside / 'PrimitiveOnly.emlf']
        args = runner.package_arguments(root, [*sources, *others], inputs)
        self.assertEqual(set(args), modules | fixtures)
        self.assertTrue(set(args) <= set(sources))
        for original in sources:
            flags = []
            if original == prelude:
                flags = ['--base-prelude', identity]
            elif original in modules:
                flags = ['--package', identity]
            elif original in consumers:
                flags = ['--package', 'mlf-base-consumer']
            elif original in reexports:
                flags = ['--package', 'primitive-export']
            formatted = root / 'formatted' / original.name
            self.assertEqual(runner.comparison_command('host', original, formatted, args),
                             ['host', *flags, original, formatted])
        for other in others:
            self.assertEqual(runner.comparison_command('host', other, prelude, args),
                             ['host', other, prelude])

    def test_package_permission_requires_matching_manifest_and_planned_source(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp).resolve()
            manifest = root / runner.BASE_MANIFEST
            manifest.parent.mkdir(parents=True)
            source = manifest.parent / 'Prelude.emlf'
            source.write_text('module Prelude where\nx = 1\n')
            spec = {'format': 1, 'name': 'mlf-base', 'version': '1.2.3',
                    'allow-prelude-module': True, 'source-syntax': 'mlf-haskell-v1',
                    'library': {'modules': {'Prelude': source.name}}}

            def snapshot(value):
                manifest_toml.write(manifest, value)
                return {str(p.relative_to(root)): runner.sha(p) for p in (manifest, source)}

            for change in [{'name': 'other'}, {'allow-prelude-module': False},
                           {'version': '1.2'}, {'source-syntax': 'shared-haskell-v1'},
                           {'library': {'modules': {'Other': source.name}}},
                           {'library': {'modules': {'Prelude': '../Prelude.emlf'}}}]:
                with self.subTest(change=change), self.assertRaises(ValueError):
                    runner.package_arguments(root, [source], snapshot({**spec, **change}))
            inputs = snapshot(spec)
            self.assertEqual(runner.package_arguments(root, [source], inputs),
                             {source: ('--base-prelude', 'mlf-base/1.2.3/library')})
            with self.assertRaisesRegex(RuntimeError, 'missing or changed mlf-base source'):
                runner.package_arguments(root, [], inputs)
            source.write_text('module Prelude where\nx = 2\n')
            with self.assertRaisesRegex(RuntimeError, 'missing or changed mlf-base source'):
                runner.package_arguments(root, [source], inputs)
            snapshot({**spec, 'version': '1.2.4'})
            with self.assertRaisesRegex(RuntimeError, 'manifest changed'):
                runner.package_arguments(root, [source], inputs)

    def test_pure_emlf_source_inputs_and_plan_snapshot_binding(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            for name in ['shared-sources.json', 'tools/shared/FormatterCompatibility.hs',
                         'tools/shared/test_formatter_compatibility.py', 'host/ghc/cbits/host.c',
                         'runtime/mlf_process_supervisor.c', 'libraries/a/A.hs']:
                path = root / name
                path.parent.mkdir(parents=True, exist_ok=True)
                path.write_text('before', encoding='utf-8')
            pure = root / 'examples/Pure.emlf'
            pure.parent.mkdir(parents=True, exist_ok=True)
            pure.write_text('module Pure where\nx = 1\n', encoding='utf-8')
            ext = root / 'examples/Ext.emlf'
            ext.write_text('module Ext where\nf :: forall (a >= Int). a -> a\nf x = x\n', encoding='utf-8')
            script = root / 'examples/Script.emlf'
            script.write_text('x = 1\n', encoding='utf-8')
            out_dir = root / 'custom-output'
            exclusions = {'examples/Ext.emlf': 'bounded forall'}

            planned = runner.corpus_sources(
                root, include_pure_emlf=True, exclude_dir=out_dir, mlf_extension_modules=exclusions
            )
            planned_hashes = {str(p.relative_to(root)): runner.sha(p) for p in planned}
            before = runner.verify_plan_snapshot(
                root, ['libraries/a'], planned, planned_hashes,
                include_pure_emlf=True, exclude_dir=out_dir, mlf_extension_modules=exclusions,
            )
            self.assertIn('examples/Pure.emlf', before)
            self.assertIn('examples/Ext.emlf', before)
            self.assertIn('examples/Script.emlf', before)

            # Formatted copies and control .hs files inside the active output directory
            # (even when output sits under a scanned .hs source root) must not invalidate
            # the snapshot or corpus membership.
            hs_out_dir = root / 'libraries/a/format-out'
            hs_before = runner.verify_plan_snapshot(
                root, ['libraries/a'], planned, planned_hashes,
                include_pure_emlf=True, exclude_dir=hs_out_dir, mlf_extension_modules=exclusions,
            )
            control_hs = hs_out_dir / 'controls/Original.hs'
            control_hs.parent.mkdir(parents=True, exist_ok=True)
            control_hs.write_text('module Control where\nvalue = 1\n', encoding='utf-8')
            formatted_hs = hs_out_dir / 'formatted/libraries/a/A.hs'
            formatted_hs.parent.mkdir(parents=True, exist_ok=True)
            formatted_hs.write_text('module A where\nx = 1\n', encoding='utf-8')
            formatted_emlf = hs_out_dir / 'formatted/examples/Pure.emlf'
            formatted_emlf.parent.mkdir(parents=True, exist_ok=True)
            formatted_emlf.write_text('module Pure where\nx = 1\n', encoding='utf-8')
            self.assertEqual(
                hs_before,
                runner.verify_plan_snapshot(
                    root, ['libraries/a'], planned, planned_hashes,
                    include_pure_emlf=True, exclude_dir=hs_out_dir, mlf_extension_modules=exclusions,
                ),
            )
            # Clean up the hs_out_dir before subsequent checks using out_dir.
            control_hs.unlink()
            formatted_hs.unlink()
            formatted_emlf.unlink()

            formatted_copy = out_dir / 'formatted/examples/Pure.emlf'
            formatted_copy.parent.mkdir(parents=True, exist_ok=True)
            formatted_copy.write_text('module Pure where\nx = 1\n', encoding='utf-8')
            self.assertEqual(
                before,
                runner.verify_plan_snapshot(
                    root, ['libraries/a'], planned, planned_hashes,
                    include_pure_emlf=True, exclude_dir=out_dir, mlf_extension_modules=exclusions,
                ),
            )

            # Adding a new named module between plan publication and first snapshot must fail.
            added = root / 'examples/Added.emlf'
            added.write_text('module Added where\ny = 2\n', encoding='utf-8')
            with self.assertRaisesRegex(RuntimeError, 'changed after plan publication'):
                runner.verify_plan_snapshot(
                    root, ['libraries/a'], planned, planned_hashes,
                    include_pure_emlf=True, exclude_dir=out_dir, mlf_extension_modules=exclusions,
                )
            self.assertNotEqual(
                before,
                runner.source_inputs(root, ['libraries/a'], include_pure_emlf=True, exclude_dir=out_dir),
            )
            added.unlink()

            # Modifying a planned module between plan publication and first snapshot must fail.
            pure.write_text('module Pure where\nx = 2\n', encoding='utf-8')
            with self.assertRaisesRegex(RuntimeError, 'changed after plan publication'):
                runner.verify_plan_snapshot(
                    root, ['libraries/a'], planned, planned_hashes,
                    include_pure_emlf=True, exclude_dir=out_dir, mlf_extension_modules=exclusions,
                )
            pure.write_text('module Pure where\nx = 1\n', encoding='utf-8')

            # Promoting a headerless script into a named module must fail plan verification and snapshot.
            script.write_text('module Script where\nx = 1\n', encoding='utf-8')
            with self.assertRaisesRegex(RuntimeError, 'changed after plan publication'):
                runner.verify_plan_snapshot(
                    root, ['libraries/a'], planned, planned_hashes,
                    include_pure_emlf=True, exclude_dir=out_dir, mlf_extension_modules=exclusions,
                )
            self.assertNotEqual(
                before,
                runner.source_inputs(root, ['libraries/a'], include_pure_emlf=True, exclude_dir=out_dir),
            )
            script.write_text('x = 1\n', encoding='utf-8')

            # Modifying even an excluded .emlf file invalidates source_inputs.
            ext.write_text('module Ext where\nf :: Int -> Int\nf x = x\n', encoding='utf-8')
            self.assertNotEqual(
                before,
                runner.source_inputs(root, ['libraries/a'], include_pure_emlf=True, exclude_dir=out_dir),
            )
            ext.write_text('module Ext where\nf :: forall (a >= Int). a -> a\nf x = x\n', encoding='utf-8')

            # Deleting a selected pure .emlf invalidates source_inputs.
            pure.unlink()
            self.assertNotEqual(
                before,
                runner.source_inputs(root, ['libraries/a'], include_pure_emlf=True, exclude_dir=out_dir),
            )


if __name__ == '__main__':
    unittest.main()
