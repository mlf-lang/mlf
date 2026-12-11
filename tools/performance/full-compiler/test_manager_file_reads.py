"""Attribution controls for per-task Linux file-read traces."""
from pathlib import Path
import tempfile
import unittest
from manager_file_reads import summarize, unescape


class ManagerReadsTest(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.prefix = Path(temp.name)/'trace'
        self.manager = '/tools/mlfpkg'
        self.areas = {'project': '/work', 'cache': '/work/cache'}
        self.start = 'execve("/tools/mlfpkg", ["/tools/mlfpkg"], []) = 0'

    def task(self, pid, *lines):
        self.prefix.with_suffix('.'+str(pid)).write_text('\n'.join(lines)+'\n', encoding='utf-8')

    def read(self):
        return summarize(self.prefix, self.manager, self.areas)

    def test_processes_threads_and_root_exec(self):
        self.task(10, 'read(3</work/startup>, "", 40) = 36', self.start,
                  'clone(flags=CLONE_VM|CLONE_THREAD) = 11', 'vfork() = 20',
                  'openat(AT_FDCWD, "/work/cache/f.o", O_RDONLY) = 3</work/cache/f.o>',
                  'read(3</work/cache/f.o>, ""..., 65536) = 9',
                  'read(3</work/cache/f.o>, "", 65536) = 0')
        self.task(11, 'clone3({flags=CLONE_VM|CLONE_THREAD}, 88) = 12',
                  'openat2(AT_FDCWD, "/work/cache/f.o", {flags=O_RDWR}, 24) = 7</work/cache/f.o>',
                  'pread64(7</work/cache/f.o>, ""..., 55, 6) = 3')
        self.task(12, 'readv(3</work/local>, [{iov_base="", iov_len=8}], 1) = 2',
                  'preadv2(9<pipe:[45]>, [], 1, 0, 0) = 1')
        self.task(20, self.start, 'read(3</work/child>, ""..., 200) = 200')
        v = self.read()
        self.assertEqual((v['root_pid'], v['manager_tids'], v['traced_tasks']), (10, [10,11,12], 4))
        self.assertEqual((v['project_paths'], v['project_reopened_paths'], v['project_bytes']), (2,1,14))
        self.assertEqual((v['all_read_opens'], v['all_fd_reads'], v['all_returned_bytes']), (2,5,15))
        self.assertEqual(v['groups']['cache / .o'], {'paths':1, 'opens':2, 'reads':3, 'bytes':12})
        self.assertEqual(v['trace_manifest_sha256'], self.read()['trace_manifest_sha256'])

    def test_flag_position_encoding_and_boundaries(self):
        self.task(10, self.start,
                  'open("/work/O_RDONLY", O_WRONLY|O_CREAT, 0666) = 3</work/O_RDONLY>',
                  'openat(AT_FDCWD, "/work", O_RDONLY|O_DIRECTORY) = 9</work>',
                  'open("/work/flag", O_RDONLY|O_PATH) = 4</work/flag>',
                  'open("/work/f", O_RDONLY) = -1 ENOENT (No such file)',
                  'openat(AT_FDCWD, "/work/no", O_RDONLY) = 7</workspace/no>',
                  r'preadv(8</work/\344\270\255.hs>, [], 1, 0) = 4',
                  'read(8</work/no>, "", 6) = -1 EIO (Input/output error)',
                  'read(8, "", 4) = 1',
                  'read(8, "", 4) = ? ERESTARTSYS (To be restarted)')
        v = self.read()
        self.assertEqual((v['all_read_opens'],v['all_returned_bytes'],v['project_bytes']), (1,5,4))
        self.assertEqual(set(v['groups']), {'project / .hs'})
        self.assertEqual(unescape(r'\344\270\255\\\t'), '中\\\t')

    def test_zero_reads(self):
        self.task(10, self.start, '+++ exited with 0 +++')
        self.assertEqual(self.read()['project_paths'], 0)

    def test_reject_missing_or_ambiguous_root(self):
        with self.assertRaises(ValueError):
            self.read()
        self.task(10, self.start)
        self.task(20, self.start)
        with self.assertRaisesRegex(ValueError, 'one traced root'):
            self.read()

    def test_missing_thread_or_replacement(self):
        self.task(10,self.start,'clone(flags=CLONE_THREAD) = 12')
        with self.assertRaisesRegex(ValueError,'incomplete'):
            self.read()
        self.task(12,'execve("/bin/other", [], []) = 0')
        with self.assertRaisesRegex(ValueError,'new executable'):
            self.read()

    def test_unsupported_records_and_area_names(self):
        self.task(10,self.start,'read(3</work/f>, "" <unfinished ...>')
        with self.assertRaisesRegex(ValueError,'unsupported syscall'):
            self.read()
        with self.assertRaisesRegex(ValueError, 'area names'):
            summarize(self.prefix, self.manager, {'bad/name':'/root'})
        with self.assertRaisesRegex(ValueError, 'area names'):
            summarize(self.prefix, self.manager, {'relative':'foo'})

    def test_reject_wrapper(self):
        self.task(10,'execve("/usr/bin/env", [], []) = 0', self.start)
        with self.assertRaisesRegex(ValueError,'absolute manager directly'):
            self.read()


if __name__ == '__main__':
    unittest.main()
