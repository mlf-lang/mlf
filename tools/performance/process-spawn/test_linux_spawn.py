"""Linux launch selection, observable child state and execvp fallback."""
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
CC = shutil.which(os.environ.get('CC', 'cc'))


@unittest.skipUnless(sys.platform == 'linux' and CC, 'requires Linux and a C compiler')
class LinuxSpawnTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        try:
            libc = os.confstr('CS_GNU_LIBC_VERSION')
        except (ValueError, OSError):
            libc = None
        if not libc or not libc.startswith('glibc '):
            raise unittest.SkipTest('requires glibc')
        cls.version = tuple(map(int, libc.split()[1].split('.')[:2]))
        if cls.version < (2, 24):
            raise unittest.SkipTest('requires glibc 2.24 or later')
        temp = tempfile.TemporaryDirectory()
        cls.addClassCleanup(temp.cleanup)
        cls.work = Path(temp.name)

        def build(*args):
            subprocess.run([CC, '-std=c11', '-O2', *args], cwd=cls.work, check=True, timeout=60)

        hooks = ['-Dfork=mlf_spawn_fork', '-Dposix_spawnp=mlf_spawn_call',
                 '-Dposix_spawnattr_init=mlf_spawn_init', '-Dposix_spawnattr_destroy=mlf_spawn_destroy']
        build('-I', RUNTIME, *hooks, '-c', ROOT / 'host/ghc/cbits/host.c', '-o', 'host.o')
        build('-Dmain=mlf_probe_main', '-c', HERE.parent / 'process-readiness/fixtures/Probe.c',
              '-o', 'probe.o')
        build('-D_DEFAULT_SOURCE', 'probe.o', 'host.o', HERE / 'SpawnHooks.c', HERE / 'LinuxProbe.c',
              RUNTIME / 'mlf_process_supervisor.c', '-pthread', '-o', 'probe')
        build('-D_DEFAULT_SOURCE', HERE / 'ChildState.c', '-o', 'child')
        build('host.o', HERE / 'SpawnHooks.c', HERE / 'InheritedState.c',
              RUNTIME / 'mlf_process_supervisor.c', '-pthread', '-o', 'inherited')

        build('-I', RUNTIME, HERE.parent / 'process-readiness/fixtures/Tree.c', 'host.o',
              HERE / 'SpawnHooks.c', RUNTIME / 'mlf_process_supervisor.c', '-pthread', '-o', 'tree')
        # Embedders can include a system header before the feature switches.
        build('-I', RUNTIME, '-D_DEFAULT_SOURCE', '-include', 'stdio.h', '-fsyntax-only',
              ROOT / 'host/ghc/cbits/host.c')

    def launch(self, file, *args, cwd='', status=0, via='spawn', scope='', redir=('', '', ''), seconds=3):
        fields = [str(seconds), *redir, file, *args]
        (self.work / 'cwd').write_bytes(os.fsencode(cwd))
        (self.work / 'spec').write_bytes(b''.join(os.fsencode(field) + b'\0' for field in fields))
        env = dict(os.environ, MLF_BUILD_SCOPE=scope, MLF_SPAWN_SENTINEL='inherited λ environment')
        result = subprocess.run([self.work / 'probe', '7', 'cwd', 'spec'], cwd=self.work, env=env,
                                capture_output=True, check=True, timeout=10)
        self.assertEqual(result.stdout, f'0 {status} 0 \n'.encode())
        # Actual kernel calls, successful spawns, forks, attribute ownership,
        # own or inherited process group, and explicit directory actions.
        attempt = int(via in ('spawn', 'fallback'))
        prepared = int(via != 'direct')
        success = int(via == 'spawn')
        inherit = int(scope == str(os.getpgrp()))
        self.assertEqual(list(map(int, result.stderr.split())),
                         [attempt, success, 1 - success, prepared, prepared, attempt * (1 - inherit),
                          attempt * inherit, attempt * bool(cwd)])

    def test_process_groups_and_environment(self):
        group = str(os.getpgrp())
        child = self.work / 'child'
        self.launch(child, 'own', group)
        self.launch(child, 'inherit', group, scope=group)
        self.launch(child, 'own', group, scope=str(os.getpgrp() + 1))

    def test_cwd_and_failures(self):
        child = self.work / 'subdirectory'
        child.mkdir()
        plain = child / 'ordinary-text'
        plain.write_text('exit 9\n')
        plain.chmod(0o700)
        enabled = self.version >= (2, 29)
        normal, failed = ('spawn', 'fallback') if enabled else ('fork', 'fork')
        plain_via = 'fallback' if self.version >= (2, 28) else 'spawn'
        self.launch('/bin/test', '-f', plain.name, cwd=child, via=normal)
        self.launch('/bin/true', cwd=child / 'missing', status=126, via=failed)
        self.launch(child / 'missing', status=127, via='fallback')
        self.launch(plain, status=9, via=plain_via)
        self.launch(plain, cwd=child, status=9, via=failed)
        self.launch('./ordinary-text', cwd=child, status=9, via='direct')

    def test_redirections_timeout_and_signal(self):
        target = self.work / 'joined'
        self.launch('/bin/sh', '-c', 'printf a; printf b >&2', redir=('', target, target), via='direct')
        self.assertEqual(target.read_bytes(), b'ab')
        self.launch('/bin/sleep', '5', seconds=1, status=124)
        self.launch('/bin/sh', '-c', 'kill -TERM $$', status=143)

    def test_descendant_cleanup(self):
        for mode in ('supervised', 'unsupervised'):
            with self.subTest(mode=mode), tempfile.TemporaryDirectory(dir=self.work) as tmp:
                result = subprocess.run([self.work / 'tree', 'parent', mode, Path(tmp) / 'leader',
                                         Path(tmp) / 'grandchild'], capture_output=True,
                                        timeout=20, check=True)
                self.assertEqual(result.stdout, f'PASS {mode} timeout descendant cleanup\n'.encode())
                self.assertEqual(result.stderr, b'')

    def test_inherited_descriptors_signals_and_path(self):
        for mode in range(11):
            with self.subTest(mode=mode), tempfile.TemporaryDirectory(dir=self.work) as cwd:
                result = subprocess.run([self.work / 'inherited', str(mode), cwd],
                                        env=dict(os.environ, MLF_BUILD_SCOPE=''),
                                        timeout=10, capture_output=True, check=True)
                self.assertEqual(result.stdout, f'PASS inherited state {mode}\n'.encode())
                self.assertEqual(result.stderr, b'')


if __name__ == '__main__':
    unittest.main()
