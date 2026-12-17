"""Current Linux host requests, with unmodified C code and no historical build."""
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest


HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
RUNTIME = ROOT / 'runtime'


def command(name, *arguments, seconds='3', stdin='', stdout='', stderr=''):
    fields = (seconds, stdin, stdout, stderr, name, *arguments)
    return b''.join(str(field).encode('utf-8') + b'\0' for field in fields)


# Probe exit, host status and child result are separate. An empty payload
# leaves a trailing space before the newline, even for a nonzero child exit.
def result(number):
    return f'0 {number} 0 \n'.encode('ascii')


def failure(message):
    return f'1 0 {len(message)} {message.hex()}\n'.encode('ascii')


INVALID = failure(b'IO error: invalid process specification')
NUL_PATH = failure(b'file path contains NUL')
WRITE_ERROR = failure(b'IO error: file write failed')
CONTENTS = 'a\0λ𐀀\n'.encode('utf-8')


@unittest.skipUnless(sys.platform == 'linux', 'Linux host transport')
class LinuxTransportTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cc = shutil.which(os.environ.get('CC', 'cc'))
        if cc is None:
            raise RuntimeError('Linux host transport tests need a C compiler')
        directory = tempfile.TemporaryDirectory(prefix='mlf-linux-transport-')
        cls.addClassCleanup(directory.cleanup)
        cls.root = Path(directory.name).resolve()
        cls.probe = cls.root / 'probe'
        cls.env = dict(os.environ, LC_ALL='C.UTF-8')
        cls.env.pop('MLF_BUILD_SCOPE', None)
        cls.env.pop('MLF_WAIT_FAULT', None)
        cls.tree = cls.root / 'tree'
        # Both probes exercise the same freshly compiled host and supervisor.
        flags = [cc, '-std=c11', '-O2', '-pthread', '-I', RUNTIME]
        common = []
        for source in (ROOT / 'host/ghc/cbits/host.c', RUNTIME / 'mlf_process_supervisor.c'):
            obj = cls.root / (source.stem + '.o')
            subprocess.run([*flags, '-c', source, '-o', obj], cwd=cls.root,
                           env=cls.env, check=True, timeout=30)
            common.append(obj)
        for fixture, target in [('Probe.c', cls.probe), ('Tree.c', cls.tree)]:
            subprocess.run([*flags, HERE / 'fixtures' / fixture, *common, '-o', target],
                           cwd=cls.root, env=cls.env, check=True, timeout=30)

    def setUp(self):
        self.work = self.root / self._testMethodName
        self.work.mkdir()

    def exchange(self, operation, first, second, expected):
        a, b = self.work / 'a.bin', self.work / 'b.bin'
        a.write_bytes(first)
        b.write_bytes(second)
        probe = subprocess.run([self.probe, str(operation), a, b], cwd=self.work,
                               env=self.env, capture_output=True, timeout=10)
        # Keep diagnostics as evidence. The real commands can inherit stderr;
        # the transport contract covers the probe status and stdout bytes.
        print(json.dumps({
            'case': self._testMethodName, 'operation': operation, 'probe_exit': probe.returncode,
            'stdout_hex': probe.stdout.hex(), 'stderr_bytes': len(probe.stderr),
            'stderr_sha256': hashlib.sha256(probe.stderr).hexdigest(),
        }, sort_keys=True), flush=True)
        self.assertEqual(probe.returncode, 0, probe.stderr)
        self.assertEqual(probe.stdout, expected)

    def test_01_true(self):
        self.exchange(7, b'', command('/bin/true'), result(0))

    def test_02_exit7(self):
        self.exchange(7, b'', command('/bin/sh', '-c', 'exit 7'), result(7))

    def test_03_exit124(self):
        self.exchange(7, b'', command('/bin/sh', '-c', 'exit 124'), result(124))

    def test_04_signal_term(self):
        self.exchange(7, b'', command('/bin/sh', '-c', 'kill -TERM $$'), result(143))

    def test_05_exec_missing(self):
        self.exchange(7, b'', command(self.work / 'no-such-command'), result(127))

    def test_06_bad_cwd(self):
        cwd = str(self.work / 'no-dir').encode('utf-8')
        self.exchange(7, cwd, command('/bin/true'), result(126))

    def test_07_missing_stdin(self):
        request = command('/bin/true', stdin=self.work / 'missing-input')
        self.exchange(7, b'', request, result(126))

    def test_08_timeout(self):
        self.exchange(7, b'', command('/bin/sleep', '2', seconds='1'), result(124))

    def test_09_unterminated_spec(self):
        self.exchange(7, b'', b'3\0\0\0\0/bin/true', INVALID)

    def test_10_missing_fields(self):
        self.exchange(7, b'', b'3\0\0', INVALID)

    def test_11_zero_timeout(self):
        self.exchange(7, b'', command('/bin/true', seconds='0'), INVALID)

    def test_12_large_timeout(self):
        self.exchange(7, b'', command('/bin/true', seconds='2147483648'), INVALID)

    def test_13_bad_timeout(self):
        self.exchange(7, b'', command('/bin/true', seconds='x'), INVALID)

    def test_14_nul_cwd(self):
        self.exchange(7, b'a\0b', command('/bin/true'), NUL_PATH)

    def test_15_mkdir(self):
        path = self.work / 'nested dir/Unicode-λ'
        self.exchange(7, b'', command('/bin/mkdir', '-p', path), result(0))
        self.assertTrue(path.is_dir())

    def test_16_mv(self):
        source, target = self.work / 'move λ.new', self.work / 'move λ'
        source.write_bytes(b'new\0bytes')
        target.write_bytes(b'old')
        self.exchange(7, b'', command('/bin/mv', '-f', source, target), result(0))
        self.assertEqual(target.read_bytes(), b'new\0bytes')
        self.assertFalse(source.exists())

    def test_17_shared_redirection(self):
        target = self.work / 'shared λ.out'
        request = command('/bin/sh', '-c', 'printf OUT; printf ERR >&2',
                          stdout=target, stderr=target)
        self.exchange(7, b'', request, result(0))
        self.assertEqual(target.read_bytes(), b'OUTERR')

    def test_18_write_bytes(self):
        target = self.work / 'written λ'
        self.exchange(14, str(target).encode('utf-8'), CONTENTS, result(0))
        self.assertEqual(target.read_bytes(), CONTENTS)

    def test_19_write_bad_parent(self):
        target = self.work / 'no-parent/file'
        self.exchange(14, str(target).encode('utf-8'), CONTENTS, WRITE_ERROR)

    def test_20_write_nul_path(self):
        self.exchange(14, b'invalid\0name', CONTENTS, NUL_PATH)

    def check_descendants(self, mode):
        # Tree.c checks the inner host timeout, the supervisor's exit result,
        # and ESRCH for both published PIDs after joining the scope.
        # The ordinary test runner owns this adapter's session for cancellation.
        # Keep the Tree parent in that group; only the fixture supervises its workers.
        owner = os.getpid()
        self.assertEqual((os.getsid(0), os.getpgrp()), (owner, owner),
                         'descendant cleanup requires the ordinary isolated test adapter')
        leader = self.work / 'leader.pid'
        child = self.work / 'grandchild.pid'
        probe = subprocess.run([self.tree, 'parent', mode, leader, child],
                               cwd=self.work, env=self.env,
                               capture_output=True, timeout=15)
        self.assertEqual(probe.returncode, 0, (probe.stdout, probe.stderr))
        self.assertEqual(probe.stdout, f'PASS {mode} timeout descendant cleanup\n'.encode())
        self.assertEqual(probe.stderr, b'')
        pids = [int(path.read_text(encoding='ascii')) for path in (leader, child)]
        self.assertTrue(all(pid > 1 for pid in pids))
        self.assertNotEqual(*pids)
        print(json.dumps({'case': self._testMethodName, 'mode': mode,
                          'probe_exit': probe.returncode, 'distinct_pids': len(set(pids))},
                         sort_keys=True), flush=True)

    def test_21_supervised_descendant_cleanup(self):
        self.check_descendants('supervised')

    def test_22_unsupervised_descendant_cleanup(self):
        self.check_descendants('unsupervised')


if __name__ == '__main__':
    unittest.main()
