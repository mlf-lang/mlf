"""Compiler-side file attribution controls for directory and archived strace input."""
import io
import tarfile
import tempfile
import unittest
from pathlib import Path

from compiler_file_reads import load_tasks, summarize


MANAGER = '/tools/mlfpkg'
COMPILER = '/tools/emlf'
CACHE = '/scratch/cache'
TARGET = '/frozen'
KEY_A = 'a' * 64
KEY_B = 'b' * 64
LIB = CACHE + '/' + KEY_A + '/unit.mlfco'
BUILTIN = CACHE + '/.queries/builtin-prelude/' + 'c' * 64 + '/unit.mlfci'
WORKLOAD = {
    'modules': [{'module': n, 'relative': n + '.hs'} for n in ['A', 'B']],
    'crates': [{'crate': n, 'modules': [n]} for n in ['A', 'B']],
}


def run_image(name):
    return f'execve("{name}", [...], ...) = 0\n'


def spawn(pid, thread=False):
    flags = 'CLONE_VM|CLONE_THREAD' if thread else 'SIGCHLD'
    return f'clone(child_stack=NULL, flags={flags}) = {pid}\n'


def opened(path, flags='O_RDONLY'):
    return f'openat(AT_FDCWD, "{path}", {flags}) = 3<{path}>\n'


def returned(path, size):
    return f'read(3<{path}>, ""..., 128) = {size}\n'


def crate(key, name):
    return opened(f'{CACHE}/{key}.work-123/crate.spec') + returned(TARGET + '/' + name + '.hs', 13)


class CompilerReadsTest(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.dir = Path(self.temp.name)
        self.traces = {
            1: run_image(MANAGER) + spawn(2) + spawn(3) + spawn(4, True) + returned(LIB, 50),
            2: returned(LIB, 15) + run_image(COMPILER) + crate(KEY_A, 'A') + spawn(5, True) + spawn(6)
               + opened(LIB) + returned(LIB, 5) + returned(LIB, 0) + returned(LIB, -1),
            3: run_image(COMPILER) + crate(KEY_B, 'B') + opened(LIB) + returned(LIB, 8)
               + returned(BUILTIN, 6) + returned(CACHE + '/' + KEY_B + '.work-r/unit.mlfco', 22)
               + opened(BUILTIN, 'O_WRONLY') + opened(BUILTIN, 'O_RDONLY|O_DIRECTORY'),
            4: returned(LIB, 60),
            5: returned(LIB, 4) + returned(BUILTIN, 2),
            6: run_image('/tools/clang') + returned(LIB, 70),
        }

    def run_trace(self, traces=None, archive=False, workload=WORKLOAD):
        traces = self.traces if traces is None else traces
        prefix = self.dir / 'cold'
        tar_path = None
        if archive:
            tar_path = self.dir / 'capture.tar.gz'
            with tarfile.open(tar_path, 'w:gz') as writer:
                for pid, text in traces.items():
                    blob = text.encode()
                    item = tarfile.TarInfo('cold.' + str(pid))
                    item.size = len(blob)
                    writer.addfile(item, io.BytesIO(blob))
        else:
            for pid, text in traces.items():
                (self.dir / ('cold.' + str(pid))).write_text(text, encoding='utf-8')
        tasks = load_tasks(prefix, tar_path, CACHE, TARGET)
        return summarize(tasks, MANAGER, COMPILER, workload)

    def test_attribute_compiler_threads_and_immutable_bytes(self):
        report = self.run_trace()
        self.assertEqual(self.run_trace(archive=True), report)
        self.assertEqual((report['compiler_processes'], report['compiler_tasks']), (2, 3))
        self.assertEqual(report['compiled_crates'], {KEY_A: 'A', KEY_B: 'B'})
        self.assertEqual(report['groups']['library-mlfco'], dict(
            paths=1, paths_with_multiple_readers=1, process_path_pairs=2, max_readers=2,
            bytes=17, bytes_beyond_largest_reader=8, positive_reads=3))
        self.assertEqual(report['files'][KEY_A + '/unit.mlfco']['readers']['A'],
                         dict(opens=1, reads=2, bytes=9))
        builtin = report['files'][BUILTIN[len(CACHE) + 1:]]
        self.assertEqual(builtin['owner'], 'builtin-prelude')
        self.assertEqual(builtin['readers']['B'], dict(opens=0, reads=1, bytes=6))

    def test_thread_spawned_before_exec_is_excluded(self):
        self.traces[2] = spawn(7, True) + self.traces[2]
        self.traces[7] = opened(LIB) + returned(LIB, 81)
        self.assertEqual(self.run_trace()['groups']['library-mlfco']['bytes'], 17)

    def test_warm_probe_reads_no_crate(self):
        result = self.run_trace({1: run_image(MANAGER) + spawn(2), 2: run_image(COMPILER)}, archive=True)
        self.assertEqual(result['compiler_processes'], 1)
        self.assertEqual(result['compiled_crates'], {})
        self.assertEqual(result['files'], {})

    def test_incomplete_or_ambiguous_captures_are_rejected(self):
        invalid = [
            {pid: data for pid, data in self.traces.items() if pid != 5},
            {**self.traces, 1: self.traces[1].replace(MANAGER, '/tools/other')},
            {**self.traces, 5: run_image('/tools/other') + self.traces[5]},
            {**self.traces, 6: self.traces[6] + spawn(3)},
            {**self.traces, 1: self.traces[1] + spawn(2)},
            {**self.traces, 7: spawn(8), 8: spawn(7)},
            {**self.traces, 3: self.traces[3].replace(KEY_B, KEY_A)},
            {**self.traces, 3: self.traces[3] + crate('e' * 64, 'B')},
            {**self.traces, 3: self.traces[3].replace('/B.hs', '/Other.hs')},
            {**self.traces, 3: self.traces[3] + 'read(3<bad>, unfinished ...\n'},
        ]
        for traces in invalid:
            with self.subTest(traces=traces), self.assertRaises(ValueError):
                self.run_trace(traces, archive=True)


if __name__ == '__main__':
    unittest.main()

