"""Exercise the full native comparison plan up to the first timed endpoint."""
import json
import os
from pathlib import Path
import sys
import tempfile
from types import SimpleNamespace
import unittest
from unittest.mock import patch

HERE = Path(__file__).resolve().parent
with patch.object(sys, 'path', [str(HERE.parent / 'llvm-memory'), *sys.path]):
    import compare_native as native

ARCHIVE = '12661950e73943b1272188d3e59683650ea42fb6'


class NativeComparisonTests(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name).resolve()
        self.target = self.root / 'archive'
        self.entry = self.file(self.target / 'src/MLF/Entry/Emlf.hs')
        self.leaf = self.file(self.target / 'lib/Leaf.hs')
        self.wrapper = self.file(self.target / 'host/ghc/app/emlf/Main.hs')
        self.historical = self.file(self.target / 'shared-sources.json', '{}')
        self.package = self.file(self.target / 'mlf-package.json', json.dumps(dict(
            name='root', version='1', dependencies={'lib': {'path': 'lib'}},
            executables={'emlf': {'main': 'src/MLF/Entry/Emlf.hs'}})))
        self.library = self.file(self.target / 'lib/mlf-package.json', json.dumps(dict(
            name='lib', version='1', library={'modules': {'Leaf': 'Leaf.hs'}})))
        self.workload = self.root / 'workload.json'
        native.save(self.workload, dict(
            baseline_ref=ARCHIVE, entry='Main', module_count=2,
            modules=[dict(module='Main', source=str(self.entry)), dict(module='Leaf', source=str(self.leaf))],
            input_files={str(p): native.sha(p) for p in (self.entry, self.leaf)}))

    @staticmethod
    def file(path, text='fixture'):
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
        return path

    def plan(self, manifest, revision, fused):
        source = manifest.parent
        main = self.file(source / 'host/ghc/app/emlf/Main.hs')
        base = self.file(source / 'host/ghc/MLF/Host/Base.hs')
        receipt = self.file(self.root / 'producer/receipt.json')
        digest = native.sha(manifest)
        native.save(receipt, dict(complete=True, manifest_sha256=digest,
                                  configuration_inputs={manifest.name: dict(path=str(manifest), sha256=digest)}))
        setup = self.file(self.root / 'setup/setup.json')
        runtime, clang, ghc, ci, co = [self.file(self.root / name) for name in
                                      ('runtime', 'clang', 'ghc', 'builtin.mlfci', 'builtin.mlfco')]
        native.save(setup, dict(complete=True, source=str(source), producer=str(receipt.parent),
                                endpoint='crate-plan-v1' if fused else 'crate-bootstrap-v1',
                                identity=dict(producer_receipt_sha256=native.sha(receipt)),
                                builtin=str(self.root / 'builtin'), runtime=str(runtime), clang=str(clang), ghc=str(ghc)))
        out = self.root / ('fused' if fused else 'ordinary')
        args = SimpleNamespace(output=out, producer_source=source, producer=receipt.parent, workload=self.workload,
                               setup=setup, oracle_setup=None, fused_plan=fused, reference_prefix=None, wall_seconds=10)
        with (patch.object(native, 'subprocess') as process,
              patch.object(os, 'sched_getaffinity', return_value={0}, create=True)):
            process.check_output.return_value = f'{source}\n{revision}\n'
            process.run.side_effect = RuntimeError('first timed endpoint')
            with self.assertRaisesRegex(RuntimeError, 'first timed endpoint'):
                native.compare(args)
            process.check_output.assert_called_once_with(
                ['git', '-C', source, 'rev-parse', '--show-toplevel', '--verify', 'HEAD^{commit}'], text=True)
            process.run.assert_called_once()
        paths = [self.entry, self.leaf, self.workload, setup, receipt, manifest, self.historical, main, base,
                 runtime, clang, ci, co, HERE / 'qualify.py', HERE / 'worker.py', Path(native.__file__),
                 HERE.parent / 'llvm-memory/check_native.py', HERE.parent / 'a1-private-index/helper.py',
                 HERE.parent / 'process-spawn/with_scope.py']
        if fused:
            paths.extend([self.package, self.library, self.wrapper, HERE / 'fused_plan.py', ghc])
        self.assertEqual(native.load(out / 'plan.json')['inputs'], {str(p): native.sha(p) for p in paths})

    def test_historical_producer_and_target(self):
        for fused in (False, True):
            with self.subTest(fused=fused):
                self.plan(self.historical, ARCHIVE, fused)

    def test_pinned_codegen_producer_with_other_archived_target(self):
        pinned = self.file(self.root / 'pinned/shared-sources.json', '{}')
        self.plan(pinned, 'b58dab38143101ee877f81bdeeb403514900e07a', True)

    def test_current_producer_with_historical_target(self):
        manifest = self.file(self.root / 'current/shared-sources.toml', 'modules = []')
        for fused in (False, True):
            with self.subTest(fused=fused):
                self.plan(manifest, 'a' * 40, fused)

    def test_current_producer_never_falls_back_to_json(self):
        legacy = self.file(self.root / 'current/shared-sources.json', '{}')
        with self.assertRaisesRegex(FileNotFoundError, 'shared-sources.toml'):
            self.plan(legacy, 'a' * 40, True)

    def test_producer_receipt_must_bind_the_selected_path_and_both_digests(self):
        path = self.historical
        digest = native.sha(path)
        entry = dict(path=str(path), sha256=digest)
        config = {path.name: entry}
        valid = dict(complete=True, manifest_sha256=digest, configuration_inputs=config)
        with patch.object(native.subprocess, 'check_output', return_value=f'{path.parent}\n{ARCHIVE}\n'):
            for change in [dict(complete=False), dict(manifest_sha256='0' * 64), dict(configuration_inputs={}),
                           dict(configuration_inputs={path.name: dict(entry, sha256='0' * 64)}),
                           dict(configuration_inputs={path.name: dict(entry, path=str(self.workload))}),
                           dict(configuration_inputs={**config, 'shared-sources.toml': entry})]:
                with self.subTest(change=change), self.assertRaisesRegex(ValueError, 'producer receipt'):
                    native.producer_manifest(path.parent, {**valid, **change})
