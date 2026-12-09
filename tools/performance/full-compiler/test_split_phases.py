import importlib.util
import json
from pathlib import Path
import tempfile
import unittest

spec = importlib.util.spec_from_file_location('phase_summary', Path(__file__).with_name('summarize_split_phases.py'))
phase = importlib.util.module_from_spec(spec)
spec.loader.exec_module(phase)


class SplitPhases(unittest.TestCase):
    def test_intervals_are_disjoint_and_exhaust_the_wall_time(self):
        def row(t, names):
            processes = ';'.join(f'{i}:{name}:100' for i, name in enumerate(names, 1))
            return dict(elapsed_seconds=t, processes=processes)

        rows = [row(0.5, ['pkg']), row(1.5, ['pkg', 'emlf']), row(3.5, ['pkg', 'emlf', 'clang']),
                row(4.5, ['pkg', 'sh']), row(6.5, [])]
        result = phase.sampled_wall(rows, 7, 'emlf', 'pkg', {'clang'})
        self.assertEqual(result, dict(emlf=1.5, clang_or_linker=1.5, package_manager_only=1, unclassified=3))
        self.assertEqual(phase.sampled_wall([], 2, 'emlf', 'pkg', {'clang'})['unclassified'], 2)
        with self.assertRaises(ValueError):
            phase.sampled_wall(rows, 3, 'emlf', 'pkg', {'clang'})
        with self.assertRaises(ValueError):
            phase.sampled_wall(rows[::-1], 7, 'emlf', 'pkg', {'clang'})

    def test_serial_placeholders_and_real_measurements(self):
        task = dict(id='a', state='succeeded', exit_code=0, wall_seconds=3.1,
                    pid=0, cpu_seconds=0.0, peak_rss_bytes=0, aggregate_peak_rss_bytes=0)
        run = dict(jobs=1, maximum_parallel_jobs=1, complete=True, exit_code=0,
                   tasks=[task, dict(task, id='b', pid=99, peak_rss_bytes=4160)])
        a, b = phase.scheduler_tasks({'scheduler_results': [run]})
        self.assertEqual((a['wall_seconds'], a['cpu_seconds'], a['aggregate_peak_rss_bytes']), (3.1, None, None))
        self.assertEqual((b['wall_seconds'], b['cpu_seconds'], b['peak_rss_bytes']), (3.1, 0.0, 4160))
        with self.assertRaises(ValueError):
            phase.scheduler_tasks({'scheduler_results': [dict(run, jobs=2)]})

    def test_validates_retained_files_before_reporting(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp)

            def put(name, value):
                file = path / name
                file.parent.mkdir(parents=True, exist_ok=True)
                file.write_text(json.dumps(value))
                return phase.digest(file)

            tools = {'emlf': 'compiler', 'mlfpkg': 'manager', 'clang': 'clang'}
            put('context.json', dict(tools={k: {'sha256': v} for k, v in tools.items()}, sample_interval_seconds=0.2))
            result = put('result.json', dict(returncode=0, command_returncode=0, wall_seconds=0.1,
                                             process_tree_cpu_seconds=0.05, sampled_process_tree_peak_rss_bytes=80))
            package = put('reports/a.json', dict(complete=True, scheduler_results=[]))
            put('report-index.json', [dict(saved='reports/a.json', sha256=package)])
            put('split-receipt.json', dict(
                schedule='split', crate_layout='multi', wall_seconds=0.1, cpu_seconds=0.05,
                sampled_process_tree_peak_rss_bytes=80, sampled_peak_individual_rss_bytes=80,
                sampler_result_sha256=result, package_report_sha256=package,
                tool_sha256={v: v for v in tools.values()}, workload_sha256='example', cache_state='warm'))
            header = 'elapsed_seconds,tree_rss_bytes,processes\n'
            samples = path / 'samples.csv'
            samples.write_text(header + '0.03,80,22:clang-18:80\n')
            self.assertEqual(phase.summary(path)['sampled_wall_seconds_by_process']['clang_or_linker'], 0.1)
            samples.write_text(header + '0.03,81,22:clang-18:81\n')
            with self.assertRaisesRegex(ValueError, 'memory peaks'):
                phase.summary(path)
            put('reports/a.json', {'complete': False})
            with self.assertRaisesRegex(ValueError, 'snapshot'):
                phase.summary(path)


if __name__ == '__main__':
    unittest.main()
