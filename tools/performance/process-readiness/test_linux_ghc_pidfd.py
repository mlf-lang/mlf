"""Ordinary Linux pidfd eligibility and existing GHC-hosted emlf ABI controls."""
import hashlib
import json
import os
from pathlib import Path
import platform
import re
import shutil
import subprocess
import sys
import tempfile
import unittest


HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
FIXTURES = HERE / 'fixtures'
RUNTIME = ROOT / 'runtime'
ELIGIBILITY = re.compile(
    rb'\((\d+),(\d+),\[(\d+),(\d+),(\d+),(\d+),(\d+),(\d+)\]\)\n'
)
SYMBOL = re.compile(r'^\s*\d+:\s+\S+\s+\d+\s+\S+\s+\S+\s+\S+\s+(\S+)\s+(\S+)')


def sha(path):
    with path.open('rb') as contents:
        return hashlib.file_digest(contents, 'sha256').hexdigest()


def run(argv, directory, env, timeout):
    result = subprocess.run(argv, cwd=directory, env=env, check=False,
                            capture_output=True, timeout=timeout)
    if result.returncode:
        raise AssertionError(
            f'{Path(argv[0]).name} exit {result.returncode}: '
            f'{result.stdout[-4096:]!r} {result.stderr[-4096:]!r}'
        )
    return result


@unittest.skipUnless(sys.platform == 'linux' and platform.machine() == 'x86_64',
                     'Linux x86-64 GHC producer ABI')
class LinuxGhcPidfdTests(unittest.TestCase):
    def test_01_ghc_host_eligibility(self):
        # Use a small independent probe, never a substitute for the real emlf
        # below. GHC compiles four host modules plus fixture Main, not emlf.
        ghc = shutil.which(os.environ.get('GHC', 'ghc'))
        cc = shutil.which(os.environ.get('CC', 'cc'))
        self.assertIsNotNone(ghc, 'GHC toolchain required')
        self.assertIsNotNone(cc, 'host C compiler required')
        env = dict(os.environ, LC_ALL='C')
        env.pop('MLF_BUILD_SCOPE', None)
        env.pop('MLF_TEST_PIDFD_FD_FAILURE', None)
        with tempfile.TemporaryDirectory(prefix='mlf-linux-ghc-pidfd-') as tmp:
            work = Path(tmp).resolve()
            env['TMPDIR'] = str(work)
            objects = work / 'objects'
            objects.mkdir()
            # glibc can expose a fortified/aliased declaration of poll. Read
            # the real declaration first, then interpose only calls in host.c.
            poll_hook = work / 'poll-hook.h'
            poll_hook.write_text(
                '#ifndef _DEFAULT_SOURCE\n#define _DEFAULT_SOURCE 1\n#endif\n'
                '#ifndef _XOPEN_SOURCE\n#define _XOPEN_SOURCE 700\n#endif\n'
                '#include <poll.h>\n'
                'extern int mlf_wait_test_poll(struct pollfd *, nfds_t, int);\n'
                '#define poll mlf_wait_test_poll\n', encoding='ascii')
            host, supervisor, hooks = (work / name for name in
                                       ('host.o', 'supervisor.o', 'hooks.o'))
            cflags = [cc, '-std=c11', '-O2', '-pthread', '-I', RUNTIME]
            run([*cflags, '-include', poll_hook, '-Dsyscall=mlf_wait_test_syscall',
                 '-Dclose=mlf_wait_test_close', '-c', ROOT / 'host/ghc/cbits/host.c',
                 '-o', host], work, env, 30)
            run([*cflags, '-c', RUNTIME / 'mlf_process_supervisor.c', '-o', supervisor],
                work, env, 30)
            run([*cflags, '-c', FIXTURES / 'EligibilityStrict.c', '-o', hooks], work, env, 30)
            fixture = work / 'eligibility'
            packages = [flag for name in ('base', 'array', 'bytestring', 'text',
                                          'containers', 'directory')
                        for flag in ('-package', name)]
            run([ghc, '--make', '-j1', '-XHaskell2010', '-package-env', '-',
                 '-clear-package-db', '-global-package-db', '-no-user-package-db',
                 '-hide-all-packages', *packages, '-O2', '-flate-dmd-anal',
                 '-fstatic-argument-transformation', '-fpedantic-bottoms',
                 '-fno-state-hack', '-i', '-i' + str(ROOT / 'host/ghc'),
                 '-odir', objects, '-hidir', objects, '-stubdir', objects,
                 '-tmpdir', work, '-rtsopts=ignoreAll', FIXTURES / 'Eligibility.hs',
                 host, supervisor, hooks, '-o', fixture], work, env, 90)
            observed = run([fixture], work, env, 15)
            failed = {}
            for mode, operation in (('getfd', 'F_GETFD'), ('close', 'close')):
                negative = subprocess.run(
                    [fixture], cwd=work, env=dict(env, MLF_TEST_PIDFD_FD_FAILURE=mode),
                    capture_output=True, timeout=15)
                self.assertEqual(negative.returncode, 73, (negative.stdout, negative.stderr))
                self.assertEqual(negative.stdout, b'')
                self.assertEqual(negative.stderr, f'pidfd eligibility: {operation} failed\n'.encode())
                failed[mode] = negative.returncode
        self.assertEqual(observed.stderr, b'')
        match = ELIGIBILITY.fullmatch(observed.stdout)
        self.assertIsNotNone(match, observed.stdout)
        before, after, attempts, opened, closed, polls, cloexec, eligible = map(int, match.groups())
        self.assertGreater(before, 0)
        self.assertEqual(before, after)
        self.assertEqual((attempts, opened, closed, cloexec, eligible), (33, 33, 33, 33, 1))
        self.assertGreater(polls, 0)
        print(json.dumps({'case': self._testMethodName, 'fd_before': before, 'fd_after': after,
                          'attempts': attempts, 'opened': opened, 'closed': closed,
                          'polls': polls, 'cloexec': cloexec, 'eligible': eligible,
                          'expected_failure_exit': failed},
                         sort_keys=True), flush=True)

    def test_02_producer_emlf_syscall_abi(self):
        # CI supplies the current authenticated O2 producer from the same job;
        # check its live binary against its receipt, not a relinked fixture.
        producer = Path(os.environ['MLF_PIDFD_GHC_PRODUCER']).resolve(strict=True)
        receipt = json.loads((producer / 'receipt.json').read_text(encoding='utf-8'))
        self.assertEqual((receipt['format'], receipt['producer_host'], receipt['optimization']),
                         (1, 'GHC', '2'))
        self.assertIs(receipt['complete'], True)
        self.assertIs(receipt['typecheck_only'], False)
        binary = producer / 'bin/emlf'
        self.assertEqual(binary.resolve(strict=True), binary, 'emlf must not be a symlink')
        actual = sha(binary)
        self.assertEqual(actual, receipt['outputs']['emlf']['sha256'])
        readelf = shutil.which('readelf')
        self.assertIsNotNone(readelf, 'GNU readelf required')
        observed = run([readelf, '--dyn-syms', '--wide', binary], ROOT,
                       dict(os.environ, LC_ALL='C'), 15)
        self.assertEqual(observed.stderr, b'')
        entries = [m.groups() for line in observed.stdout.decode('ascii').splitlines()
                   if (m := SYMBOL.match(line))]
        names = {name.split('@', 1)[0] for _, name in entries}
        self.assertNotIn('pidfd_open', names)
        self.assertIn(('UND', 'syscall@GLIBC_2.2.5'), entries)
        print(json.dumps({'case': self._testMethodName, 'emlf_sha256': actual,
                          'producer_receipt_sha256': sha(producer / 'receipt.json'),
                          'pidfd_open_dynamic_symbol': False,
                          'syscall_import': 'syscall@GLIBC_2.2.5'},
                         sort_keys=True), flush=True)


if __name__ == '__main__':
    unittest.main()
