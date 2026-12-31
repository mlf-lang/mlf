import hashlib
from pathlib import Path
import subprocess
import tempfile
import tomllib
import unittest
import sys

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / 'shared'))
import manifest_toml

from crate_workload import HISTORICAL_REVISIONS, read_manifest, shared_sources_name
from split_run import report_evidence
from split_workload import partition, prepare, project, source_roots


class FrozenWorkload(unittest.TestCase):
    def test_shared_sources_format_is_bound_to_the_revision(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            current = {'baseline_ref': 'HEAD'}
            path = root / shared_sources_name(current)
            path.write_text('modules = ["current"]\n')
            for revision in HISTORICAL_REVISIONS:
                archive = {'baseline_ref': revision}
                historic = root / shared_sources_name(archive)
                historic.write_text('{"modules": ["archive"]}')
                self.assertEqual(read_manifest(historic, archive)['modules'], ['archive'])
            self.assertEqual(read_manifest(path, current)['modules'], ['current'])
            path.unlink()
            with self.assertRaises(FileNotFoundError):
                read_manifest(root / shared_sources_name(current), current)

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
            manifest_toml.write(lib / 'mlf.toml', library)
            manifest = dict(name='root', version='1', dependencies={'support': {'path': 'lib'}},
                            executables={'emlf': dict(main='src/MLF/Entry/Emlf.hs', modules={})})
            manifest_toml.write(source / 'mlf.toml', manifest)
            modules = [{'module': n, 'path': p} for n, p in
                       [('MLF.Entry.Emlf', 'src/MLF/Entry/Emlf.hs'), ('Leaf', 'lib/Leaf.hs'),
                        ('Extra', 'lib/Extra.hs')]]
            manifest_toml.write(source / 'shared-sources.toml', {'modules': modules})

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
            for name in ('mlf.toml', 'lib/mlf.toml', 'workload.json'):
                encoded = (out / name).read_bytes()
                self.assertTrue(encoded.endswith(b'\n'))
                self.assertNotIn(b'\r', encoded)
            self.assertEqual(tomllib.loads((out / 'mlf.toml').read_text('utf-8'))['executables']['emlf']['main'],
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

    def test_partition_and_project_accept_symlinked_roots(self):
        with tempfile.TemporaryDirectory() as temp:
            base = Path(temp).resolve()
            real_source = base / 'real-source'
            lib = real_source / 'lib'
            lib.mkdir(parents=True)
            entry = real_source / 'src/MLF/Entry/Emlf.hs'
            entry.parent.mkdir(parents=True)
            entry.write_text('module MLF.Entry.Emlf where\nimport qualified Leaf\n')
            leaf = lib / 'Leaf.hs'
            leaf.write_text('module Leaf where\nvalue = 42\n')
            manifest_toml.write(lib / 'mlf.toml', dict(
                name='support', version='1', dependencies={},
                library=dict(modules={'Leaf': 'Leaf.hs'}),
            ))
            manifest_toml.write(real_source / 'mlf.toml', dict(
                name='root', version='1', dependencies={'support': {'path': 'lib'}},
                executables={'emlf': dict(main='src/MLF/Entry/Emlf.hs', modules={})},
            ))
            link_source = base / 'link-source'
            link_source.symlink_to(real_source, target_is_directory=True)
            link_entry = link_source / 'src/MLF/Entry/Emlf.hs'
            link_leaf = link_source / 'lib/Leaf.hs'
            workload = {
                'baseline_ref': 'frozen', 'module_count': 2, 'entry': 'MLF.Entry.Emlf',
                'source_bytes': entry.stat().st_size + leaf.stat().st_size,
                'modules': [
                    {'module': name, 'source': str(path),
                     'relative': str(path.relative_to(link_source)),
                     'bytes': path.stat().st_size,
                     'sha256': hashlib.sha256(path.read_bytes()).hexdigest()}
                    for name, path in [('MLF.Entry.Emlf', link_entry), ('Leaf', link_leaf)]
                ],
            }
            rows, manifests = partition(link_source, workload)
            out = base / 'projection'
            identity = project(link_source, out, workload, rows, [
                link_source / 'mlf.toml', link_source / 'lib/mlf.toml',
            ])
            link_out = base / 'link-projection'
            link_out.symlink_to(out, target_is_directory=True)
            self.assertEqual(len(manifests), 2)
            self.assertEqual(identity['module_count'], 2)
            self.assertEqual(source_roots(link_out, identity['modules']),
                             [str(out / 'lib'), str(out / 'src')])


class PackageReport(unittest.TestCase):
    def sample(self):
        jobs = [{'id': 'library-x', 'kind': 'library'}, {'id': 'target-x', 'kind': 'target'}]
        tasks = [dict(id=job['id'], state='succeeded', exit_code=0, pid=0,
                      started_seconds=i, finished_seconds=i + 1, wall_seconds=1,
                      cpu_seconds=0, peak_rss_bytes=0, aggregate_peak_rss_bytes=0)
                 for i, job in enumerate(jobs)]
        identity = dict(invocation_id='abc', plan_digest='def')
        return dict(complete=True, build_strategies=[{'target': 'emlf', 'crate-layout': 'multi',
                                                      'schedule': 'split', 'link-mode': 'native'}],
                    scheduler_results=[dict(**identity, jobs=1, maximum_parallel_jobs=1, complete=True,
                                            exit_code=0, tasks=tasks, wall_seconds=2.25)],
                    scheduler=[dict(**identity, helper={'sha256': 'runner'}, jobs=jobs)], commands=[],
                    builds=[{'cached': False}], dependency_modes=[],
                    crates=[{'queries': dict(group_count=3, inferred_groups=3, reused_groups=0)}])

    def test_cold_run_rejects_cache_hits_or_changed_strategy(self):
        report = self.sample()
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

    def test_cpu_coverage_excludes_placeholders_and_missing_readings(self):
        for reading in ({}, {'cpu_seconds': None}, {'cpu_seconds': 0},
                        {'cpu_seconds': 0.5, 'cpu_available': False}):
            with self.subTest(reading=reading):
                report = self.sample()
                first, second = report['scheduler_results'][0]['tasks']
                del first['cpu_seconds']
                first.update(reading)
                second.update(pid=42, cpu_seconds=0.75, cpu_available=True,
                              cpu_source='wait4', cpu_scope='worker')
                evidence = report_evidence(report, ['emlf'], 'cold', 'runner',
                                           wall_seconds=3, cpu_seconds=2.5)
                self.assertEqual(evidence['scheduler_tasks'][1]['cpu_scope'], 'worker')
                self.assertEqual(evidence['scheduler_tasks'][1]['cpu_source'], 'wait4')
                costs = evidence['task_accounting']
                self.assertEqual(costs['cpu_task_count'], 1)
                self.assertEqual(costs['covered_cpu_seconds'], 0.75)
                self.assertEqual(costs['unattributed_cpu_seconds'], 1.75)
                self.assertEqual(costs['covered_wall_seconds'], 2)
                self.assertEqual(costs['unattributed_wall_seconds'], 1)
                self.assertEqual(costs['scheduler_gap_seconds'], 0.25)
                self.assertEqual(costs['outside_scheduler_seconds'], 0.75)

    def test_reject_foreign_or_overlapping_tasks(self):
        for change in [dict(id='library-x'), dict(state='failed'), dict(exit_code=1),
                       dict(started_seconds=0.5, finished_seconds=1.5), dict(finished_seconds=1.5),
                       dict(finished_seconds=2.5, wall_seconds=1.5), dict(cpu_seconds='unknown'),
                       dict(wall_seconds=True), dict(wall_seconds=float('inf'))]:
            with self.subTest(change=change):
                report = self.sample()
                report['scheduler_results'][0]['tasks'][1].update(change)
                with self.assertRaises(ValueError):
                    report_evidence(report, ['emlf'], 'cold', 'runner')
        for key in ('invocation_id', 'plan_digest'):
            report = self.sample()
            report['scheduler'][0][key] = 'different'
            with self.assertRaisesRegex(ValueError, 'scheduler plan'):
                report_evidence(report, ['emlf'], 'cold', 'runner')


if __name__ == '__main__':
    unittest.main()
