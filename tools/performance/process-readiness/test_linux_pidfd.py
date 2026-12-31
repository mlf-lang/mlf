"""Current Linux process-readiness tests. No historical checkout or producer.

The Linux/glibc fixture needs development headers declaring SYS_pidfd_open.
The missing-header case masks that definition only in the host under test.
"""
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
HOST = ROOT / 'host/ghc/cbits/host.c'
FIXTURES = HERE / 'fixtures'

# The probe prints the host result, child status and error byte count, then hex.
# Even when runProcess fails the probe itself must exit successfully.
EXIT7 = b'0 7 0 \n'
FAILURE = b'1 0 27 494f206572726f723a2072756e50726f63657373206661696c6564\n'
OPEN = 'fork,clock,sigaction,open,'
IMMEDIATE = OPEN + 'wait,close'
POLL = OPEN + 'wait,clock,poll,wait,close'
BAD_POLL = OPEN + 'wait,clock,poll,close,wait,clock,sleep,wait'
BAD_OPEN = OPEN + 'wait,clock,sleep,wait'
NO_OPEN = 'fork,clock,sigaction,wait,clock,sleep,wait'


@unittest.skipUnless(sys.platform == 'linux', 'Linux process readiness')
class LinuxPidfdTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cc = shutil.which(os.environ.get('CC', 'cc'))
        if cc is None:
            raise RuntimeError('Linux process-readiness tests need a C compiler')
        directory = tempfile.TemporaryDirectory(prefix='mlf-pidfd-')
        cls.addClassCleanup(directory.cleanup)
        cls.work = Path(directory.name)
        cls.env = dict(os.environ, LC_ALL='C')
        cls.env.pop('MLF_BUILD_SCOPE', None)
        cls.env.pop('MLF_WAIT_FAULT', None)

        def build(*args):
            subprocess.run([cc, '-std=c11', '-O2', '-pthread', *args],
                           cwd=cls.work, env=cls.env, check=True, timeout=30)

        # These objects are not interposed. The independent fixtures retain
        # the real system definitions, including the syscall number they check.
        build('-D_DEFAULT_SOURCE=1', '-c', FIXTURES / 'Probe.c', FIXTURES / 'Faults.c',
              HERE.parent / 'process-spawn/SpawnUnavailable.c',
              RUNTIME / 'mlf_process_supervisor.c')
        # A command-line -Dpoll renames glibc's fortified inline wrapper,
        # not its redirect to the real poll. Include the system declaration
        # with host.c's feature macros first, then redirect only call sites.
        (cls.work / 'mock-poll.h').write_text(
            '#if defined(__linux__) && !defined(_DEFAULT_SOURCE)\n'
            '#define _DEFAULT_SOURCE 1\n#endif\n'
            '#ifndef _XOPEN_SOURCE\n#define _XOPEN_SOURCE 700\n#endif\n'
            '#include <poll.h>\n'
            'extern int mlf_mock_poll(struct pollfd *, nfds_t, int);\n'
            '#define poll mlf_mock_poll\n')
        calls = ('fork', 'clock_gettime', 'syscall', 'waitpid',
                 'close', 'nanosleep', 'kill')
        mock = [f'-D{name}=mlf_mock_{name}' for name in calls]
        # On modern glibc, simulate ENOSYS at spawn to reach the existing
        # fork path with precisely the same process request, not a real child.
        mock += ['-Dsigaction(...)=mlf_mock_sigaction(__VA_ARGS__)',
                 '-Dposix_spawnp=mlf_spawn_unavailable', '-include', 'mock-poll.h']
        (cls.work / 'no-pidfd.h').write_text('#include <sys/syscall.h>\n#undef SYS_pidfd_open\n')
        missing = ['-D_DEFAULT_SOURCE=1', '-include', 'no-pidfd.h']

        def check_mock(obj):
            # The fixture returns a synthetic PID. Never let it reach a real
            # signal or process primitive if a macro stops interposing.
            table = subprocess.check_output(['nm', '-u', '-P', obj], cwd=cls.work,
                                            env=cls.env, text=True, timeout=30)
            names = {line.split()[0].partition('@')[0]
                     for line in table.splitlines() if line.split()}
            required = {'mlf_mock_fork', 'mlf_mock_waitpid', 'mlf_mock_kill'}
            if obj == 'mock.o':
                required.add('mlf_mock_poll')
            forbidden = {'fork', 'waitpid', 'kill', 'killpg', 'posix_spawnp', 'syscall',
                         'poll', '__poll', '__poll_alias', '__poll_chk', '__poll_chk_warn'}
            if required - names or forbidden & names:
                raise RuntimeError(f'unsafe process mock: {obj}')

        def probe(name, flags, hooks):
            build('-I', RUNTIME, *flags, '-c', HOST, '-o', name + '.o')
            if hooks:
                check_mock(name + '.o')
            build('Probe.o', name + '.o', 'mlf_process_supervisor.o', *hooks, '-o', name)

        hooks = ['Faults.o', 'SpawnUnavailable.o']
        probe('mock', mock, hooks)
        probe('missing', missing, [])
        probe('missing-mock', mock + missing, hooks)
        (cls.work / 'cwd').write_bytes(b'')
        (cls.work / 'spec').write_bytes(b'1\0\0\0\0/bin/true\0')

    def check_probe(self, program, mode, stdout, stderr):
        env = self.env.copy()
        if mode is not None:
            env['MLF_WAIT_FAULT'] = mode
        result = subprocess.run([self.work / program, '7', 'cwd', 'spec'],
                                cwd=self.work, env=env, capture_output=True, timeout=30)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout, stdout)
        self.assertEqual(result.stderr, stderr)

    def fault(self, mode, trace, stdout=EXIT7):
        self.check_probe('mock', mode, stdout, ('MOCK ' + trace + '\n').encode('ascii'))

    def test_01_immediate(self):
        self.fault('immediate', IMMEDIATE)

    def test_02_deadline_ready(self):
        self.fault('deadline-ready', IMMEDIATE)

    def test_03_ready(self):
        self.fault('ready', POLL)

    def test_04_poll_hup(self):
        self.fault('poll-hup', POLL)

    def test_05_poll_eintr(self):
        self.fault('poll-eintr', POLL)

    def test_06_close_eintr(self):
        self.fault('close-eintr', POLL)

    def test_07_timeout(self):
        self.fault('timeout', OPEN + 'wait,clock,close,kill-group,kill-child,reap', b'0 124 0 \n')

    def test_08_poll_error(self):
        self.fault('poll-error', BAD_POLL)

    def test_09_poll_nval(self):
        self.fault('poll-nval', BAD_POLL)

    def test_10_poll_err_event(self):
        self.fault('poll-err-event', BAD_POLL)

    def test_11_open_enosys(self):
        self.fault('open-enosys', BAD_OPEN)

    def test_12_open_emfile(self):
        self.fault('open-emfile', BAD_OPEN)

    def test_13_open_eperm(self):
        self.fault('open-eperm', BAD_OPEN)

    def test_14_sig_ignore(self):
        self.fault('sig-ignore', NO_OPEN)

    def test_15_sig_custom(self):
        self.fault('sig-custom', NO_OPEN)

    def test_16_sig_no_wait(self):
        self.fault('sig-no-wait', NO_OPEN)

    def test_17_sig_query_fail(self):
        self.fault('sig-query-fail', NO_OPEN)

    def test_18_wait_error(self):
        self.fault('wait-error', IMMEDIATE, FAILURE)

    def test_19_start_clock_fail(self):
        self.fault('start-clock-fail', 'fork,clock,kill-group,kill-child,reap', FAILURE)

    def test_20_fork_fail(self):
        self.fault('fork-fail', 'fork', FAILURE)

    def test_21_missing_sys_pidfd_open(self):
        # A real child preserves status and bytes. The deterministic second
        # check distinguishes a sleeping fallback from a successful pidfd.
        self.check_probe('missing', None, b'0 0 0 \n', b'')
        self.check_probe('missing-mock', 'ready', EXIT7,
                         b'MOCK fork,clock,wait,clock,sleep,wait\n')

    def test_22_positive_tail(self):
        self.fault('tail', POLL)
        self.fault('fallback-tail', BAD_OPEN)

    def test_23_eintr_remaining_budget(self):
        self.fault('retry', OPEN + 'wait,clock,poll,wait,clock,poll,wait,close')

    def test_24_clock_error_after_registration(self):
        self.fault('later-clock-fail', OPEN + 'wait,clock,close,kill-group,kill-child,reap', FAILURE)

    def test_25_long_finite_deadline(self):
        (self.work / 'spec').write_bytes(b'2147483647\0\0\0\0/bin/true\0')
        try:
            self.fault('long', POLL)
        finally:
            (self.work / 'spec').write_bytes(b'1\0\0\0\0/bin/true\0')


if __name__ == '__main__':
    unittest.main()
