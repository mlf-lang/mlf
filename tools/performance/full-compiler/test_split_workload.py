import hashlib
import json
from pathlib import Path
import subprocess
import tempfile
import unittest

from split_run import report_evidence
from split_workload import prepare, source_roots


class FrozenWorkload(unittest.TestCase):
    def test_project_only_tracked_imports_through_their_packages(self):
        with tempfile.TemporaryDirectory() as temp:
            base = Path(temp).resolve()
            source = base / 'source'
            lib = source / 'lib'
            lib.mkdir(parents=True)
            entry = source / 'src/MLF/Entry/Emlf.hs'
            entry.parent.mkdir(parents=True)
            entry.write_text('module MLF.Entry.Emlf where\nimport qualified Leaf\n')
            leaf = lib / 'Leaf.hs'
            leaf.write_text('module Leaf where\nimport qualified MLF.Primitive\n-- \u2713\n',
                            encoding='utf-8', newline='\n')
            (lib / 'Extra.hs').write_text('module Extra where\n')
            library = dict(name='support', version='1', dependencies={},
                           library=dict(modules={'Leaf': 'Leaf.hs', 'Extra': 'Extra.hs'}))
            (lib / 'mlf-package.json').write_text(json.dumps(library))
            manifest = dict(name='root', version='1', dependencies={'support': {'path': 'lib'}},
                            executables={'emlf': dict(main='src/MLF/Entry/Emlf.hs', modules={})})
            (source / 'mlf-package.json').write_text(json.dumps(manifest))
            modules = [{'module': n, 'path': p} for n, p in
                       [('MLF.Entry.Emlf', 'src/MLF/Entry/Emlf.hs'), ('Leaf', 'lib/Leaf.hs'),
                        ('Extra', 'lib/Extra.hs')]]
            (source / 'shared-sources.json').write_text(json.dumps({'modules': modules}))

            def git(*args):
                return subprocess.check_output(['git', '-C', source, *args], text=True).strip()

            git('init', '-q')
            git('add', '.')
            git('-c', 'user.name=fixture', '-c', 'user.email=fixture@example.invalid',
                '-c', 'commit.gpgsign=false', 'commit', '-qm', 'fixture')
            ref = git('rev-parse', 'HEAD')
            out = base / 'projection'
            data = prepare(source, out, ref)
            self.assertEqual(data['module_count'], 2)
            for name in ('mlf-package.json', 'lib/mlf-package.json', 'workload.json'):
                encoded = (out / name).read_bytes()
                self.assertTrue(encoded.endswith(b'\n'))
                self.assertNotIn(b'\r', encoded)
            self.assertEqual(json.loads((out / 'mlf-package.json').read_bytes())['executables']['emlf']['main'],
                             'src/MLF/Entry/Emlf.hs')
            self.assertEqual(data['crates'][-1]['dependencies'], ['support/1/library'])
            self.assertFalse((out / 'lib/Extra.hs').exists())
            self.assertEqual(source_roots(out, data['modules']), [str(out / 'lib'), str(out / 'src')])
            self.assertEqual(hashlib.sha256((out / 'lib/Leaf.hs').read_bytes()).hexdigest(),
                             data['modules'][0]['sha256'])
            (out / 'lib/Leaf.hs').write_text('module Leaf where\n')
            with self.assertRaisesRegex(ValueError, 'changed frozen module'):
                source_roots(out, data['modules'])
            leaf.write_text('module Leaf where\nimport MLF.Primitive\n')
            with self.assertRaises(subprocess.CalledProcessError):
                prepare(source, base / 'dirty', ref)


class PackageReport(unittest.TestCase):
    def test_cold_run_rejects_cache_hits_or_changed_strategy(self):
        report = dict(build_strategies=[{'target': 'emlf', 'crate-layout': 'multi',
                                         'schedule': 'split', 'link-mode': 'native'}],
                      scheduler_results=[dict(jobs=1, maximum_parallel_jobs=1, complete=True,
                                              exit_code=0, tasks=[])],
                      scheduler=[{'helper': {'sha256': 'runner'}}], commands=[],
                      builds=[{'cached': False}], dependency_modes=[],
                      crates=[{'queries': dict(group_count=3, inferred_groups=3, reused_groups=0)}])
        self.assertEqual(report_evidence(report, ['emlf'], 'cold', 'runner')['queries']['inferred_groups'], 3)
        report['build_strategies'][0]['link-mode'] = 'ir'
        with self.assertRaisesRegex(ValueError, 'strategy'):
            report_evidence(report, ['emlf'], 'cold', 'runner')
        self.assertEqual(report_evidence(report, ['emlf'], 'cold', 'runner', 'ir')['queries']['inferred_groups'], 3)
        report['build_strategies'][0]['link-mode'] = 'native'
        with self.assertRaisesRegex(ValueError, 'strategy'):
            report_evidence(report, ['emlf'], 'cold', 'runner', 'ir')
        report['builds'][0]['cached'] = True
        with self.assertRaisesRegex(ValueError, 'cold build'):
            report_evidence(report, ['emlf'], 'cold', 'runner')
        report['build_strategies'][0]['schedule'] = 'fused'
        with self.assertRaisesRegex(ValueError, 'strategy'):
            report_evidence(report, ['emlf'], 'cold', 'runner')


if __name__ == '__main__':
    unittest.main()
