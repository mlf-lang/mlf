import json
from pathlib import Path
import tempfile
import unittest

import compiler_query_phases as phases


class QueryClocks(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.root = Path(temporary.name)
        self.cache = self.root / 'relocated'
        self.files = self.cache / 'entry'
        self.files.mkdir(parents=True)
        self.query = dict(crate='lib', semantic_fingerprint='s', reused_groups=1, inferred_groups=1,
                          groups=[dict(id='a', members=['A'], cached=False), dict(id='b', members=['B'], cached=True)])
        self.times = {name: n for n, name in enumerate(phases.CLOCKS)}
        self.write(self.files / 'unit.queries', self.query)
        self.write(self.files / 'unit.query-profile', self.times)
        self.job = dict(job_id='source', crate='lib', outer_cached=False, query_report='/saved/cache/entry/unit.queries',
                        queries=dict(crate='lib', semantic_fingerprint='s', group_count=2, inferred_groups=1, reused_groups=1, outer_cached=False))
        self.command = dict(job_id='source', exit_code=0, argv=['/bin/emlf', 'build', '--emit', 'llvm', 'crate.spec', '-o', 'unit'])
        self.report = dict(complete=True, cache_directory='/saved/cache', toolchain={'compiler': dict(path='/bin/emlf', sha256='c')},
                           crates=[self.job, dict(job_id='already-built', outer_cached=True,
                                                  queries=dict(outer_cached=True, group_count=3, inferred_groups=0, reused_groups=3))], commands=[self.command])
        self.receipt = dict(schedule='split', tool_sha256={'compiler': 'c'}, workload_sha256='w', products={'exe': 'p'}, cpu=5,
                            queries=dict(group_count=5, inferred_groups=1, reused_groups=4))

    @staticmethod
    def write(path, value):
        path.write_text(json.dumps(value), encoding='utf-8')

    def run_summary(self):
        report = self.root / 'report'
        self.write(report, self.report)
        self.receipt.setdefault('package_report_sha256', phases.digest(report))
        receipt = self.root / 'receipt'
        self.write(receipt, self.receipt)
        return phases.summary(receipt, report, self.cache)

    def test_actual_jobs_and_cached_jobs(self):
        self.report['commands'].extend([
            dict(self.command, argv=['clang', 'unit.ll']),
            dict(self.command, argv=['/bin/emlf', 'build', '--emit', 'llvm', '--interface', 'unit.mlfci'])])
        result = self.run_summary()
        self.assertEqual(result['totals_ms'], self.times)
        self.assertEqual(result['outer_cached_jobs'], ['already-built'])
        self.assertEqual(result['jobs']['source']['counts'], dict(group_count=2, inferred_groups=1, reused_groups=1))

    def test_fully_cached_build_ignores_preexisting_profiles(self):
        self.job['outer_cached'] = True
        self.job['queries'].update(outer_cached=True, inferred_groups=0, reused_groups=2)
        self.receipt['queries'].update(inferred_groups=0, reused_groups=5)
        self.report['commands'].clear()
        (self.files / 'unit.query-profile').unlink()
        result = self.run_summary()
        self.assertFalse(result['jobs'])
        self.assertEqual(sum(result['totals_ms'].values()), 0)

    def test_clock_must_exist_for_an_actual_compilation(self):
        (self.files / 'unit.query-profile').unlink()
        with self.assertRaises(FileNotFoundError):
            self.run_summary()

    def test_invalid_clock_fields_or_types(self):
        for key, val in [('graph_ms', -1), ('load_ms', False), ('output_ms', 3.5), ('unknown', 0)]:
            with self.subTest(key=key):
                self.write(self.files / 'unit.query-profile', dict(self.times, **{key: val}))
                with self.assertRaises(ValueError):
                    self.run_summary()

    def test_actual_group_cache_decisions_and_fingerprint(self):
        for patch in [dict(crate='wrong'), dict(semantic_fingerprint='x'), dict(inferred_groups=0),
                      dict(groups=[dict(id='a', members=[], cached=True), dict(id='b', members=[], cached=True)])]:
            self.write(self.files / 'unit.queries', dict(self.query, **patch))
            with self.assertRaises(ValueError):
                self.run_summary()

    def test_duplicate_compiler_and_wrong_job(self):
        self.report['commands'].append(self.command)
        with self.assertRaises(ValueError):
            self.run_summary()
        self.receipt.pop('package_report_sha256')
        self.report['commands'][-1] = dict(self.command, job_id='other')
        with self.assertRaises(ValueError):
            self.run_summary()

    def test_wrong_report(self):
        self.receipt['package_report_sha256'] = 'incorrect'
        with self.assertRaisesRegex(ValueError, 'package report'):
            self.run_summary()

    def test_missing_reported_crate(self):
        self.report['crates'].pop()
        with self.assertRaisesRegex(ValueError, 'job counts'):
            self.run_summary()

    def test_portable_cache_paths(self):
        self.report['cache_directory'] = r'C:\mlf\cache'
        self.job['query_report'] = r'C:\mlf\cache\entry\unit.queries'
        self.assertEqual(self.run_summary()['totals_ms'], self.times)
        self.receipt.pop('package_report_sha256')
        self.job['query_report'] = r'C:\mlf\cache\..\other\unit.queries'
        with self.assertRaises(ValueError):
            self.run_summary()


if __name__ == '__main__':
    unittest.main()
