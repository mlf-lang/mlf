"""Direct-suite routing and real bounded descendant cleanup controls."""
from dataclasses import replace
import json
import os
from pathlib import Path
import signal
import subprocess
import sys
import tempfile
import threading
import time
import tomllib
import types
import unittest
from unittest import mock

import direct_managed as E
import run_direct


class DirectRuntime(unittest.TestCase):
    """Exercise the reader boundary independently of the real manager in full CI."""

    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.root = Path(directory.name).resolve()
        self.out = self.root / 'ordered-map'
        self.cache = self.root / 'runtime-objects'
        self.out.mkdir()
        self.cache.mkdir()
        self.source = self.root / 'runtime/mlf_runtime.c'
        self.source.parent.mkdir()
        self.source.write_bytes(b'#include "dep.h"\n')
        self.header = self.source.with_name('dep.h')
        self.header.write_bytes(b'#define V 1\n')
        self.driver = self.root / 'clang'
        self.driver.write_bytes(b'driver')
        self.receipt = self.root / 'producer/receipt.json'
        self.tool = self.receipt.parent / 'bin/compiler-tests'
        self.tool.parent.mkdir(parents=True)
        self.tool.write_bytes(b'tool')
        self.receipt.write_text(json.dumps({'outputs': {'compiler-tests': E.direct.identified(self.tool)}}))
        (self.root / 'receipt.json').write_text(json.dumps({'producer': E.direct.identified(self.receipt)}))
        self.argv = [str(self.driver), '-O2', '-std=c11', '-I' + str(self.source.parent),
                     '-c', str(self.source), '-o', str(self.out / 'runtime.o')]
        self.runner = types.SimpleNamespace(output=self.out, receipt={'commands': []}, run=mock.Mock())
        self.session = mock.patch.dict(os.environ, {E.direct.RUNTIME_SESSION: str(self.root)})
        self.session.start()
        self.addCleanup(self.session.stop)
        patcher = mock.patch.object(E.direct, 'ROOT', self.root)
        patcher.start()
        self.addCleanup(patcher.stop)

    def evidence(self, *, cached=True):
        work = self.out / 'compile.build'
        work.mkdir(exist_ok=True)
        key = 'a' * 64
        store = self.cache / key
        store.mkdir(exist_ok=True)
        (store / 'object.o').write_bytes(b'runtime')
        (work / 'runtime.o').write_bytes(b'runtime')
        (work / 'runtime.i').write_bytes(b'expanded')
        files = {'object.o': E.direct.sha(work / 'runtime.o')}
        variant = dict(target='triple', version='version', preprocessed_sha256=E.direct.sha(work / 'runtime.i'))
        deps = {str(p): E.direct.sha(p) for p in [self.source, self.header]}
        inputs = dict(clang=E.direct.identified(self.driver), flags=self.argv[1:4], source=str(self.source),
                      native={'direct-runtime-v1': variant}, compiler_dependencies=deps)
        stamp = store / 'artifact.json'
        stamp.write_text(json.dumps(dict(key=key, files=files, inputs=inputs)))
        build = dict(kind='test driver C object', cached=cached, key=key)
        obj = dict(build, directory=str(store), files=files, artifact_sha256=E.direct.sha(stamp))
        commands = []
        prefix = self.argv[:4]
        source = str(self.source)
        args = [[str(self.driver), '-dumpmachine'], [str(self.driver), '--version'],
                prefix + ['-E', '-dD', source], prefix + ['-M', '-MT', 'test-driver', source]]
        if not cached:
            args.append(self.argv[:-1] + [str(store / 'object.o')])
        for i, argv in enumerate(args):
            stdout, stderr = work / str(i), work / (str(i) + '.stderr')
            stdout.write_text(['triple\n', 'version', '', '', ''][i])
            stderr.write_bytes(b'')
            commands.append(dict(argv=argv, stdout=str(stdout), stderr=str(stderr), exit_code=0))
        report = work / 'build-report.json'
        report.write_text(json.dumps(dict(complete=True, cache_directory=str(self.cache), builds=[build],
                                          runtime_objects=[obj], commands=commands)))
        raw = work / 'progress'
        raw.write_bytes(b'' if cached else b'Building test driver C object\n')
        result = {'stderr_sha256': E.direct.sha(raw)}
        return report, result

    def test_checked_copy_and_real_miss_diagnostic(self):
        def prepare(name, command, **kwargs):
            self.assertEqual((name, kwargs), ('compile', dict(expected=b'', timeout=120)))
            self.assertEqual(command, [self.tool, 'prepare-direct-runtime', self.tool.parent / 'emlf',
                                       str(self.driver), self.cache, self.out / 'compile.build', '-O2'])
            report, result = self.evidence(cached=False)
            ctx = E.direct._RUNTIME_ATTEMPT_TLS.current
            self.assertIsNotNone(ctx)
            E.direct._write_reaped_token(ctx['reaped_token'], ctx['attempt_id'])
            self.runner.receipt['commands'].append(result)
            self.assertEqual(E.direct.command_diagnostics(command, E.direct.RUNTIME_PROGRESS), ([], b''))
            warning = E.direct.RUNTIME_PROGRESS + b'warning\n'
            self.assertEqual(E.direct.command_diagnostics(command, warning), ([], warning))

        self.runner.run.side_effect = prepare
        flock_ops = []
        real_flock = E.direct.fcntl.flock
        def record_flock(fh, op):
            flock_ops.append((os.fstat(fh.fileno()).st_ino, op))
            return real_flock(fh, op)
        with mock.patch.object(E.direct.fcntl, 'flock', side_effect=record_flock):
            E.direct.compile_runtime(self.runner, self.receipt, 'compile', self.argv, timeout=120)
        lock_ino = (self.root / '.direct-runtime.lock').stat().st_ino
        self.assertEqual(flock_ops, [
            (lock_ino, E.direct.fcntl.LOCK_EX),
            (lock_ino, E.direct.fcntl.LOCK_UN),
        ])
        self.assertFalse((self.cache / '.direct-runtime.lock').exists())
        self.assertEqual((self.out / 'runtime.o').read_bytes(), b'runtime')
        self.assertIs(self.runner.receipt['runtime_objects'][0]['cached'], False)
        with self.assertRaises(ValueError):
            E.direct.compile_runtime(self.runner, self.receipt, 'compile', self.argv, timeout=120)

    def test_compile_runtime_rejects_symlink_lock_file(self):
        target = self.root / 'outside-target'
        target.write_bytes(b'untouched')
        (self.root / '.direct-runtime.lock').symlink_to(target)
        with self.assertRaises(OSError):
            E.direct.compile_runtime(self.runner, self.receipt, 'compile', self.argv, timeout=120)
        self.runner.run.assert_not_called()
        self.assertEqual(target.read_bytes(), b'untouched')

    def test_standalone_and_instrumented_use_real_command(self):
        for argv in [self.argv[:2] + ['-DTRACE=1'] + self.argv[2:],
                     self.argv[:1] + ['-O3'] + self.argv[2:], self.argv]:
            if argv == self.argv:
                del os.environ[E.direct.RUNTIME_SESSION]
            E.direct.compile_runtime(self.runner, self.receipt, 'compile', argv, timeout=180)
            self.runner.run.assert_called_with('compile', argv, timeout=180)

    def test_o0_bypasses_the_active_session_before_any_lookup(self):
        argv = [self.argv[0], '-O0', *self.argv[2:]]
        missing = self.receipt.with_name('unused.json')
        name = 'compile-runtime-O0'
        with mock.patch.object(E.direct, 'verify_file', side_effect=AssertionError('service lookup')):
            E.direct.compile_runtime(self.runner, missing, name, argv, timeout=180)
        self.runner.run.assert_called_once_with(name, argv, timeout=180)
        self.assertNotIn('runtime_objects', self.runner.receipt)
        self.assertFalse((self.out / (name + '.build')).exists())
        self.assertEqual(list(self.cache.iterdir()), [])
        service = [self.tool, 'prepare-direct-runtime', self.tool.parent / 'emlf',
                   self.driver, self.cache, self.out, '-O0']
        progress = E.direct.RUNTIME_PROGRESS
        self.assertEqual(E.direct.command_diagnostics(service, progress), ([], progress))

    def test_reject_missing_and_changed_producer(self):
        self.receipt.write_text('{}')
        with self.assertRaises(ValueError):
            E.direct.compile_runtime(self.runner, self.receipt, 'compile', self.argv, timeout=120)
        self.runner.run.assert_not_called()

    def test_warm_requires_exact_identity_and_complete_diagnostics(self):
        report, result = self.evidence()
        read = E.direct.checked_runtime_evidence
        self.assertIs(read(report, self.cache, self.argv, result)['cached'], True)
        for change in [[self.argv[0], '-O0', *self.argv[2:]], self.argv[:2] + ['-DINSTRUMENT'] + self.argv[2:]]:
            with self.assertRaises(ValueError):
                read(report, self.cache, change, result)
        with self.assertRaises(ValueError):
            read(report, self.cache, self.argv, {'stderr_sha256': '0' * 64})
        for target in [self.source, self.header, self.driver, report.parent / '0', report.parent / '1',
                       report.parent / 'runtime.i', report.parent / '3.stderr', report.parent / 'runtime.o',
                       self.cache / ('a' * 64) / 'object.o', self.cache / ('a' * 64) / 'artifact.json']:
            old = target.read_bytes()
            try:
                target.write_bytes(old + b'x')
                with self.subTest(target=target), self.assertRaises(ValueError):
                    read(report, self.cache, self.argv, result)
            finally:
                target.write_bytes(old)


class FrontendGroups(unittest.TestCase):
    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.root = Path(directory.name)
        self.binary = self.root / 'shared-frontend'
        self.runner = E.ManagedRunner(self.root, self.root, {'commands': []}, lambda: None)
        self.target = self.root / 'shared-frontend-frontend.stdout'

    def fixture(self, behavior=''):
        # Every worker waits for its peers. A serial implementation cannot pass.
        self.binary.write_text(f'''#!/usr/bin/env python3
import os, signal, sys, time
from pathlib import Path
flag = sys.argv[1]
part = flag.removeprefix('--frontend-')
outputs = {dict(E.direct.FRONTEND_PARTS)!r}
Path(part + '.pid').write_text(str(os.getpid()))
while not all(Path(p + '.pid').exists() for p in outputs):
    time.sleep(.01)
data = outputs[part] + ('completed ' + flag + '\\n').encode()
{behavior}
sys.stdout.buffer.write(data)
''')
        self.binary.chmod(0o755)

    def test_concurrent_children_keep_one_ordered_case(self):
        self.fixture("if part == 'programs': time.sleep(.1)")
        run_direct.frontend_groups(self.runner, self.binary, 10)
        entry, = self.runner.receipt['commands']
        self.assertEqual(entry['name'], 'shared-frontend-frontend')
        self.assertEqual(entry['state'], 'passed')
        self.assertEqual(entry['timeout_seconds'], 10)
        self.assertEqual([p['name'] for p in entry['parts']], ['programs', 'declarations', 'grammar'])
        self.assertEqual([p['exit_code'] for p in entry['parts']], [0, 0, 0])
        self.assertEqual(self.target.read_bytes(), E.direct.FRONTEND_CASES[0][2])
        self.assertEqual(entry['stdout_sha256'], E.direct.sha(self.target))

    def test_unconfirmed_reap_fails_with_a_bounded_wait(self):
        child = mock.Mock(pid=123)
        child.wait.side_effect = subprocess.TimeoutExpired('fixture', run_direct.FRONTEND_REAP_TIMEOUT)
        with mock.patch.object(subprocess, 'Popen', return_value=child), \
             mock.patch('developer.process.wait_for_exit'), mock.patch('developer.process.signal_group'):
            with self.assertRaisesRegex(RuntimeError, 'could not confirm reaping'):
                run_direct.frontend_groups(self.runner, self.binary, 10)
        entry, = self.runner.receipt['commands']
        self.assertEqual(entry['state'], 'failed')
        self.assertGreater(run_direct.FRONTEND_REAP_TIMEOUT, 0)
        for part in entry['parts']:
            self.assertIs(part['reap_confirmed'], False)
            self.assertEqual(part['pid'], child.pid)
        child.wait.assert_called_with(timeout=run_direct.FRONTEND_REAP_TIMEOUT)
        self.assertFalse(self.target.exists())

    def test_partial_or_misattributed_output_never_passes(self):
        for problem in ["data = outputs[part]", "data += data", "data = outputs['grammar']",
                        "data = data.replace(b'--frontend-programs', b'--frontend-grammar')",
                        "print('unexpected', file=sys.stderr)", "sys.exit(3)"]:
            with self.subTest(problem=problem), tempfile.TemporaryDirectory() as directory:
                self.runner.output = self.runner.root = Path(directory)
                self.fixture("if part == 'programs': " + problem)
                with self.assertRaisesRegex(RuntimeError, 'programs frontend checks failed'):
                    run_direct.frontend_groups(self.runner, self.binary, 10)
                self.assertEqual(self.runner.receipt['commands'][-1]['state'], 'failed')
                self.assertFalse((self.runner.output / self.target.name).exists())

    def assert_stopped(self):
        self.assertEqual(self.runner.receipt['commands'][-1]['state'], 'failed')
        self.assertFalse(self.target.exists())
        for marker in self.root.glob('*.pid'):
            with self.assertRaises(ProcessLookupError):
                os.kill(int(marker.read_text()), 0)

    def test_timeout_reaps_workers(self):
        self.fixture("time.sleep(30)")
        with self.assertRaisesRegex(RuntimeError, 'exceeded'):
            run_direct.frontend_groups(self.runner, self.binary, .35)
        self.assertTrue(self.runner.receipt['commands'][-1]['timed_out'])
        self.assert_stopped()

    def test_cancel_reaps_workers_and_restores_handlers(self):
        before = signal.getsignal(signal.SIGTERM)
        self.fixture("if part == 'grammar': os.kill(os.getppid(), signal.SIGTERM)\ntime.sleep(30)")
        with self.assertRaisesRegex(KeyboardInterrupt, 'cancelled'):
            run_direct.frontend_groups(self.runner, self.binary, 10)
        self.assertEqual(signal.getsignal(signal.SIGTERM), before)
        self.assertEqual(len(list(self.root.glob('*.pid'))), 3)
        self.assert_stopped()

    def test_failed_part_cancels_blocked_peers(self):
        self.fixture("if part != 'grammar': time.sleep(30)\nsys.exit(1)")
        with self.assertRaisesRegex(RuntimeError, 'grammar frontend checks failed'):
            run_direct.frontend_groups(self.runner, self.binary, 10)
        self.assert_stopped()

    def test_small_host_preserves_serial_execution(self):
        with mock.patch.dict(os.environ, {'MLF_TEST_EXACT': ''}), \
                mock.patch.object(E.direct, 'main') as call:
            for n in [1, 2, 3, 8]:
                with mock.patch.object(os, 'sched_getaffinity', return_value=set(range(n)), create=True):
                    run_direct.main()
                self.assertIs(call.call_args.kwargs['frontend_groups'],
                              None if n < 3 else run_direct.frontend_groups)
                self.assertEqual(call.call_args.kwargs['jobs'], min(4, n))
            with mock.patch.object(os, 'sched_getaffinity', side_effect=OSError, create=True):
                run_direct.main()
            self.assertIsNone(call.call_args.kwargs['frontend_groups'])
            self.assertEqual(call.call_args.kwargs['jobs'], 1)


class EntryControls(unittest.TestCase):
    def fixture(self, suite, root=None):
        root = E.direct.ROOT if root is None else root
        runner = E.ManagedRunner(root, Path('/out'), {
            'producer': {'path': '/build/receipt.json', 'sha256': 'producer'},
            'inputs': {'/build/receipt.json': 'producer'}, 'commands': []}, lambda: None)
        argv = [sys.executable, '-B', str(E.HERE / suite.script), '--build-receipt',
                '/build/receipt.json', '--clang', 'clang', '--output', str(runner.output / suite.name)]
        return runner, argv

    def test_managed_routes_validate_every_operand_before_spawn(self):
        for suite in E.SUITES.values():
            runner, argv = self.fixture(suite)
            with mock.patch.object(E.direct, 'sha', return_value='producer'), \
                 mock.patch.object(E, 'snapshot', return_value={'source': 'current'}), \
                 mock.patch.object(E, 'managed', return_value='managed') as call:
                self.assertEqual(runner.run(suite.name, argv, timeout=600), 'managed')
                call.assert_called_once_with(runner, suite, {'source': 'current'}, argv)
                call.reset_mock()
                for index in (0, 1, 2, 3, 4, 5, 7, 8):
                    wrong = list(argv); wrong[index] = 'wrong'
                    with self.subTest(suite=suite.name, operand=index), self.assertRaises(RuntimeError):
                        runner.run(suite.name, wrong, timeout=600)
                for options in ({'timeout': 625}, {'timeout': 600, 'overrides': {'X': '1'}},
                                {'timeout': 600, 'status': False}, {'timeout': 600, 'expected': b''}):
                    with self.assertRaises(RuntimeError): runner.run(suite.name, argv, **options)
                runner.receipt['producer']['sha256'] = 'different'
                with self.assertRaises(RuntimeError): runner.run(suite.name, argv, timeout=600)
                call.assert_not_called()

    def test_unmanaged_commands_preserve_all_arguments(self):
        runner, _ = self.fixture(E.SUITES['bulk-crc'])
        with mock.patch.object(E.direct.CommandRunner, 'run', return_value='physical') as run:
            self.assertEqual(runner.run('other', ['cmd', Path('/input')], overrides={'X': '1'},
                                        status=7, expected=b'answer', timeout=13), 'physical')
            run.assert_called_once_with('other', ['cmd', Path('/input')], overrides={'X': '1'},
                                        status=7, expected=b'answer', timeout=13, expected_stderr=b'')

    def test_capability_and_source_drift_fail_before_spawn(self):
        suite = E.SUITES['bulk-crc']
        with tempfile.TemporaryDirectory() as directory:
            runner, argv = self.fixture(suite)
            runner.output = Path(directory)
            with mock.patch.object(E.subprocess, 'Popen') as spawn:
                with mock.patch.object(E, 'require_pidfd', side_effect=RuntimeError('no pidfd')):
                    with self.assertRaisesRegex(RuntimeError, 'no pidfd'):
                        E.managed(runner, suite, {}, argv)
                with mock.patch.object(E, 'require_pidfd'), mock.patch.object(E, 'snapshot', return_value={'new': 'input'}):
                    with self.assertRaisesRegex(RuntimeError, 'inputs changed'):
                        E.managed(runner, suite, {}, argv)
                spawn.assert_not_called()

    @staticmethod
    def terminal():
        guard = dict(phase='terminal', reason='target exited', complete=True, cleanup_complete=True,
                     target_exit_code=0, survivors=[], signals=[], cancel_signals=[],
                     command=['worker', 'exact'], work_seconds=600., cleanup_seconds=10.,
                     root_pid=123, reaped=[dict(pid=123, status=0)])
        worker = dict(complete=True, input_pins={'source': 'digest'},
                      producer_receipt_path='/receipt', producer_receipt_sha256='producer')
        binding = dict(worker_argv=['worker', 'exact'], pins={'source': 'digest'},
                       producer_path='/receipt', producer_sha='producer', work=600, cleanup=10)
        return guard, worker, binding

    def test_terminal_requires_real_exit_cleanup_and_input_identity(self):
        guard, worker, binding = self.terminal()
        E.validate_terminal(0, guard, worker, b'', **binding)
        for field in guard:
            wrong = dict(guard); wrong.pop(field)
            with self.subTest(missing=field), self.assertRaises(RuntimeError):
                E.validate_terminal(0, wrong, worker, b'', **binding)
        changes = {'error': None, 'cleanup_error': None, 'complete': False, 'cleanup_complete': False,
                   'target_exit_code': False, 'survivors': [456], 'signals': [15], 'cancel_signals': [2],
                   'command': ['another'], 'work_seconds': 625, 'cleanup_seconds': True, 'root_pid': True,
                   'reaped': [dict(pid=123, status=False)]}
        for field, value in changes.items():
            with self.subTest(field=field), self.assertRaises(RuntimeError):
                E.validate_terminal(0, dict(guard, **{field: value}), worker, b'', **binding)
        for wrong in ([], [dict(pid=124, status=0)], [dict(pid=True, status=0)],
                      [dict(pid=123, status=0)] * 2):
            with self.assertRaises(RuntimeError):
                E.validate_terminal(0, dict(guard, reaped=wrong), worker, b'', **binding)
        for field in worker:
            wrong = dict(worker); wrong.pop(field)
            with self.assertRaises(RuntimeError): E.validate_terminal(0, guard, wrong, b'', **binding)
        for status, stderr in ((False, b''), (1, b''), (0, b'error')):
            with self.assertRaises(RuntimeError): E.validate_terminal(status, guard, worker, stderr, **binding)

    def test_fresh_destinations_do_not_overwrite_receipts_or_links(self):
        for suite in E.SUITES.values():
            with tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                guard, receipt = E.fresh_destinations(root, suite)
                paths = (root / suite.name, guard, guard.with_suffix('.tmp'),
                         root / (suite.name + '.stdout'), root / (suite.name + '.stderr'))
                if suite.worker: paths += (receipt, receipt.with_suffix('.tmp'))
                for path in paths:
                    path.write_bytes(b'previous evidence')
                    with self.assertRaises(RuntimeError): E.fresh_destinations(root, suite)
                    self.assertEqual(path.read_bytes(), b'previous evidence')
                    path.unlink()
                (root / suite.name).symlink_to(root / 'absent')
                with self.assertRaises(RuntimeError): E.fresh_destinations(root, suite)

    def managed_mock(self, suite, failure=None):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory); out = root / 'out'; out.mkdir()
            runner, argv = self.fixture(suite, root)
            runner.output = out; argv[-1] = str(out / suite.name)
            pins = {'source': 'current'}
            before = {sig: signal.getsignal(sig) for sig in (signal.SIGTERM, signal.SIGINT)}
            calls = []
            def spawn(actual, **kwargs):
                calls.append(actual)
                guard, worker, _ = self.terminal()
                guard.update(command=actual[9:], work_seconds=float(suite.work), cleanup_seconds=float(suite.cleanup))
                (out / (suite.name + '-supervisor.json')).write_text(
                    '{malformed' if failure == 'malformed' else json.dumps(guard))
                if suite.worker:
                    worker.update(input_pins=pins, producer_receipt_path=argv[4])
                    path = out / (suite.name + '-batch-worker.json')
                else:
                    worker = dict(complete=True, producer_sha256='producer')
                    path = out / suite.name / 'receipt.json'; path.parent.mkdir()
                if failure == 'incomplete': worker['complete'] = False
                path.write_text(json.dumps(worker))
                return types.SimpleNamespace(pid=456, returncode=0,
                                             communicate=lambda timeout: (b'actual output\n', b''))
            original_write = Path.write_bytes
            def write(path, data):
                if failure == 'log' and path.name.endswith('.stdout'): raise OSError('injected log failure')
                return original_write(path, data)
            with mock.patch.object(E, 'HERE', root), mock.patch.object(E, 'snapshot', return_value=pins), \
                 mock.patch.object(E, 'require_pidfd'), mock.patch.object(E.direct, 'sha', return_value='producer'), \
                 mock.patch.object(E.subprocess, 'Popen', side_effect=spawn), \
                 mock.patch.object(E.os, 'pidfd_open', return_value=789, create=True), \
                 mock.patch.object(E.os, 'close') as close, mock.patch.object(Path, 'write_bytes', write):
                if failure:
                    with self.assertRaises((RuntimeError, ValueError, OSError)): E.managed(runner, suite, pins, argv)
                else:
                    self.assertEqual(E.managed(runner, suite, pins, argv).stdout, b'actual output\n')
                close.assert_called_once_with(789)
            for sig, handler in before.items(): self.assertEqual(signal.getsignal(sig), handler)
            entry = runner.receipt['commands'][0]
            self.assertEqual(entry['state'], 'failed' if failure else 'passed')
            self.assertEqual(entry['timeout_seconds'], suite.outer)
            self.assertEqual(calls[0][9:], [sys.executable, '-B', str(root / (suite.worker or suite.script)), *argv[3:]])
            if failure in ('log', 'malformed'): self.assertIn('evidence_error', entry)

    def test_all_suites_use_one_supervisor_with_their_real_budgets(self):
        for suite in E.SUITES.values():
            with self.subTest(suite=suite.name): self.managed_mock(suite)

    def test_evidence_failure_restores_handlers_and_closes_pidfd(self):
        for suite in E.SUITES.values():
            for failure in ('malformed', 'log', 'incomplete'):
                with self.subTest(suite=suite.name, failure=failure): self.managed_mock(suite, failure)


@unittest.skipUnless(sys.platform == 'linux', 'requires Linux pidfds and procfs')
class RealSyntheticControls(unittest.TestCase):
    """Exercise production cancellation against an escaped, TERM-ignoring child."""
    @classmethod
    def setUpClass(cls):
        cls.supervisor = (E.HERE / 'crc_process_supervisor.py').read_bytes()
        cls.evidence = None
        if os.environ.get('MLF_DIRECT_TEST_EVIDENCE'):
            cls.evidence = Path(os.environ['MLF_DIRECT_TEST_EVIDENCE']).resolve()
            cls.evidence.mkdir(parents=True, exist_ok=False)

    def case(self, name, work, outer, cancel=False):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory); out = root / 'out'; out.mkdir()
            (root / 'crc_process_supervisor.py').write_bytes(self.supervisor)
            (root / 'candidate_batch_worker.py').write_text('''import os,signal,time,json
from pathlib import Path
r,w=os.pipe()
pid=os.fork()
if pid==0:
    os.close(r);os.setsid();signal.signal(signal.SIGTERM,signal.SIG_IGN)
    os.write(w,b'R');os.close(w)
    while True:time.sleep(1)
os.close(w)
if os.read(r,1)!=b'R':raise RuntimeError('child readiness')
os.close(r)
Path(__file__).with_name('readiness.json').write_text(json.dumps({'root_pid':os.getpid(),'child_pid':pid}))
while True:time.sleep(1)
''')
            runner = types.SimpleNamespace(root=root, output=out,
                         receipt={'commands': [], 'producer': {'sha256': 'synthetic'}})
            runner.save = lambda: (out / 'outer.json').write_text(json.dumps(runner.receipt, indent=2) + '\n')
            suite = replace(E.SUITES['candidate-selection'], work=work, cleanup=2, margin=outer-work-2)
            argv = [sys.executable, '-B', str(root / suite.script), '--build-receipt', 'synthetic',
                    '--clang', 'clang', '--output', str(out / suite.name)]
            timer = None
            before = {sig: signal.getsignal(sig) for sig in (signal.SIGTERM, signal.SIGINT)}
            real_popen = subprocess.Popen
            def spawn(*args, **kwargs):
                nonlocal timer
                process = real_popen(*args, **kwargs)
                if cancel:
                    timer = threading.Timer(.7, lambda: os.kill(os.getpid(), signal.SIGTERM)); timer.start()
                return process
            try:
                # Keep a separate, sufficient cancellation grace while testing
                # an outer timeout shorter than the worker's deadline.
                with mock.patch.object(E, 'HERE', root), mock.patch.object(E, 'snapshot', return_value={}), \
                     mock.patch.object(E.Suite, 'cancel_grace', new_callable=mock.PropertyMock, return_value=4), \
                     mock.patch.object(E.subprocess, 'Popen', side_effect=spawn):
                    with self.assertRaises((RuntimeError, subprocess.TimeoutExpired, KeyboardInterrupt)):
                        E.managed(runner, suite, {}, argv)
                guard = json.loads((out / (suite.name + '-supervisor.json')).read_text())
                ready = json.loads((root / 'readiness.json').read_text())
                self.assertEqual(guard['root_pid'], ready['root_pid'])
                reaped = {row['pid']: row['status'] for row in guard['reaped']}
                self.assertIn(ready['root_pid'], reaped)
                self.assertEqual(reaped[ready['child_pid']], -signal.SIGKILL)
                sent = {(row['pid'], row['signal']) for row in guard['signals']}
                self.assertIn((ready['child_pid'], signal.SIGTERM), sent)
                self.assertIn((ready['child_pid'], signal.SIGKILL), sent)
                self.assertTrue(guard['cleanup_complete']); self.assertEqual(guard['survivors'], [])
                self.assertEqual(guard['phase'], 'terminal'); self.assertFalse(guard['complete'])
                entry = runner.receipt['commands'][0]
                self.assertEqual(entry['state'], 'failed'); self.assertNotIn('cleanup_unverified', entry)
                self.assertEqual(guard['reason'], 'work deadline' if name == 'work-deadline' else 'cancelled')
                if name == 'outer-timeout': self.assertTrue(entry['error'].startswith('TimeoutExpired('))
                if cancel:
                    self.assertTrue(entry['error'].startswith('KeyboardInterrupt('))
                    self.assertIn(signal.SIGTERM, guard['cancel_signals'])
            finally:
                if timer is not None: timer.cancel(); timer.join(timeout=1)
                for sig, handler in before.items(): self.assertEqual(signal.getsignal(sig), handler)
                if self.evidence is not None:
                    destination = self.evidence / name; destination.mkdir(exist_ok=False)
                    for path in out.iterdir():
                        if path.suffix in ('.json', '.stdout', '.stderr'):
                            (destination / path.name).write_bytes(path.read_bytes())
                    if (root / 'readiness.json').is_file():
                        (destination / 'readiness.json').write_bytes((root / 'readiness.json').read_bytes())

    def test_work_deadline_cleanup(self): self.case('work-deadline', .7, 5)
    def test_outer_timeout_cleanup(self): self.case('outer-timeout', 5, .7)
    def test_external_cancel_cleanup(self): self.case('external-cancel', 5, 6, True)

    def test_linux_managed_runner_supervises_query_json_nested_session_on_cancel(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory).resolve()
            out = root / 'out'
            out.mkdir()
            (root / 'crc_process_supervisor.py').write_bytes(self.supervisor)
            ready_file = root / 'nested_ready.json'
            # Fake test_query_json.py that spawns a 2nd-session SIGTERM-ignoring grandchild.
            fake_qj = root / 'test_query_json.py'
            fake_qj.write_text(f'''import json, os, pathlib, signal, subprocess, sys, time
r_fd, w_fd = os.pipe()
g_code = (
    'import os, signal, sys, time; '
    'signal.signal(signal.SIGTERM, signal.SIG_IGN); '
    'os.write(int(sys.argv[1]), b"R"); os.close(int(sys.argv[1])); time.sleep(60)'
)
grand = subprocess.Popen([sys.executable, '-c', g_code, str(w_fd)], pass_fds=(w_fd,), start_new_session=True)
os.close(w_fd)
if os.read(r_fd, 1) != b'R':
    raise SystemExit(2)
os.close(r_fd)
tmp = pathlib.Path({str(ready_file)!r}).with_suffix('.tmp')
tmp.write_text(json.dumps({{'sub': os.getpid(), 'grand': grand.pid}}))
os.replace(tmp, pathlib.Path({str(ready_file)!r}))
time.sleep(60)
''')
            runner = E.ManagedRunner(root, out, {'commands': []}, lambda: None)

            def fail_after_ready():
                deadline = time.monotonic() + 10.0
                while not ready_file.is_file() and time.monotonic() < deadline:
                    time.sleep(0.02)
                self.assertTrue(ready_file.is_file())
                raise RuntimeError('sibling cancel on linux subsuite')

            with mock.patch.object(E, 'HERE', root):
                with self.assertRaisesRegex(RuntimeError, 'sibling cancel on linux subsuite'):
                    E.direct.run_slot_pool([
                        {'name': 'query-json', 'order': 0, 'weight': 100, 'slots': 1,
                         'fn': lambda: runner.run('query-json', [sys.executable, '-B', str(fake_qj)], timeout=60)},
                        {'name': 'failer', 'order': 1, 'weight': 50, 'slots': 1, 'fn': fail_after_ready},
                    ], 2, runner)
            guard = json.loads((out / 'query-json-supervisor.json').read_text())
            pids = json.loads(ready_file.read_text())
            self.assertTrue(guard['cleanup_complete'])
            self.assertEqual(guard['survivors'], [])
            reaped_pids = {row['pid'] for row in guard['reaped']}
            self.assertIn(pids['sub'], reaped_pids)
            self.assertIn(pids['grand'], reaped_pids)


class ParallelDirectControls(unittest.TestCase):
    def test_jobs_bounds_and_cpu_affinity(self):
        for cpus, expected in ((1, 1), (2, 2), (3, 3), (4, 4), (10, 4)):
            self.assertEqual(E.direct.default_jobs(cpus), expected)
        for bad in (0, -1, True, '4'):
            with self.assertRaises(ValueError):
                E.direct.default_jobs(bad)
        for valid in (1, 2, 4, 8):
            self.assertEqual(E.direct.resolve_jobs(valid), valid)
        for bad in (0, -2, 9, True, False, '2'):
            with self.assertRaises(ValueError):
                E.direct.resolve_jobs(bad)

    def test_compile_runtime_serializes_concurrent_callers_outside_cache_dir(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory).resolve()
            cache = root / 'runtime-objects'
            cache.mkdir()
            source = root / 'runtime/mlf_runtime.c'
            source.parent.mkdir()
            source.write_bytes(b'#include "dep.h"\n')
            header = source.with_name('dep.h')
            header.write_bytes(b'#define V 1\n')
            driver = root / 'clang'
            driver.write_bytes(b'driver')
            receipt = root / 'producer/receipt.json'
            tool = receipt.parent / 'bin/compiler-tests'
            tool.parent.mkdir(parents=True)
            state_dir = root / 'state'
            state_dir.mkdir()
            # Fake compiler-tests executable that populates cache on miss and reuses on hit,
            # while failing immediately if two invocations overlap in the critical section.
            tool.write_text(f'''#!{sys.executable}
import hashlib, json, pathlib, sys, time
_, subcmd, _emlf, clang_s, cache_s, work_s, opt = sys.argv
cache = pathlib.Path(cache_s)
work = pathlib.Path(work_s)
state = pathlib.Path({str(state_dir)!r})
source = pathlib.Path({str(source)!r})
header = pathlib.Path({str(header)!r})
active = state / 'active'
try:
    fd = active.open('xb')
    fd.close()
except FileExistsError:
    raise SystemExit('concurrent compile_runtime overlap detected')
try:
    time.sleep(0.15)
    key = 'b' * 64
    store = cache / key
    cached = (store / 'object.o').is_file()
    if not cached:
        store.mkdir(parents=True, exist_ok=True)
        (store / 'object.o').write_bytes(b'compiled-runtime-bytes')
        sys.stderr.write('Building test driver C object\\n')
    (work / 'runtime.o').write_bytes((store / 'object.o').read_bytes())
    (work / 'runtime.i').write_bytes(b'expanded-ir')
    def h(p): return hashlib.sha256(pathlib.Path(p).read_bytes()).hexdigest()
    files = {{'object.o': h(work / 'runtime.o')}}
    variant = {{'target': 'triple', 'version': 'version', 'preprocessed_sha256': h(work / 'runtime.i')}}
    deps = {{str(source): h(source), str(header): h(header)}}
    flags = [opt, '-std=c11', '-I' + str(source.parent)]
    inputs = {{'clang': {{'path': str(pathlib.Path(clang_s).resolve()), 'sha256': h(clang_s)}},
               'flags': flags, 'source': str(source), 'native': {{'direct-runtime-v1': variant}},
               'compiler_dependencies': deps}}
    stamp = store / 'artifact.json'
    if not cached:
        stamp.write_text(json.dumps({{'key': key, 'files': files, 'inputs': inputs}}))
    build = {{'kind': 'test driver C object', 'cached': cached, 'key': key}}
    obj = dict(build, directory=str(store), files=files, artifact_sha256=h(stamp))
    probes = [[clang_s, '-dumpmachine'], [clang_s, '--version'],
              [clang_s, *flags, '-E', '-dD', str(source)],
              [clang_s, *flags, '-M', '-MT', 'test-driver', str(source)]]
    if not cached:
        probes.append([clang_s, *flags, '-c', str(source), '-o', str(store / 'object.o')])
    commands = []
    for i, cmd in enumerate(probes):
        so, se = work / str(i), work / (str(i) + '.stderr')
        so.write_text(['triple\\n', 'version', '', '', ''][i])
        se.write_bytes(b'')
        commands.append({{'argv': cmd, 'stdout': str(so), 'stderr': str(se), 'exit_code': 0}})
    (work / 'build-report.json').write_text(json.dumps({{
        'complete': True, 'cache_directory': str(cache), 'builds': [build],
        'runtime_objects': [obj], 'commands': commands,
    }}))
finally:
    active.unlink()
''')
            tool.chmod(0o755)
            receipt.write_text(json.dumps({'outputs': {'compiler-tests': E.direct.identified(tool)}}))
            (root / 'receipt.json').write_text(json.dumps({'producer': E.direct.identified(receipt)}))

            # Launch two real OS processes both calling actual test_direct.compile_runtime().
            worker_code = f'''
import json, os, pathlib, sys
sys.path.insert(0, {str(E.HERE)!r})
import test_direct as direct
root = pathlib.Path({str(root)!r})
direct.ROOT = root
os.environ[direct.RUNTIME_SESSION] = str(root)
out = root / sys.argv[1]
out.mkdir()
rec = {{'commands': []}}
runner = direct.CommandRunner(root, out, rec, lambda: None)
argv = [{str(driver)!r}, '-O2', '-std=c11', '-I' + str(root / 'runtime'), '-c', str(root / 'runtime/mlf_runtime.c'), '-o', str(out / 'runtime.o')]
direct.compile_runtime(runner, {str(receipt)!r} and pathlib.Path({str(receipt)!r}), 'compile-runtime', argv, timeout=30)
(out / 'result.json').write_text(json.dumps(rec['runtime_objects'][0]))
'''
            p1 = subprocess.Popen([sys.executable, '-B', '-c', worker_code, 'suite-a'])
            p2 = subprocess.Popen([sys.executable, '-B', '-c', worker_code, 'suite-b'])
            self.assertEqual(p1.wait(timeout=20), 0)
            self.assertEqual(p2.wait(timeout=20), 0)
            r_a = json.loads((root / 'suite-a/result.json').read_text())
            r_b = json.loads((root / 'suite-b/result.json').read_text())
            self.assertEqual(sorted([r_a['cached'], r_b['cached']]), [False, True])
            self.assertEqual(r_a['key'], r_b['key'])
            self.assertEqual(r_a['sha256'], r_b['sha256'])
            self.assertFalse((cache / '.direct-runtime.lock').exists())
            self.assertTrue((root / '.direct-runtime.lock').is_file())

    def test_slot_pool_overlaps_fourth_core_without_oversubscription(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            runner = E.direct.CommandRunner(root, root, {'commands': []}, lambda: None)
            lock = threading.Lock()
            used = 0
            peak_used = 0
            overlap_seen = threading.Event()
            fe_running = threading.Event()

            def run_frontend():
                nonlocal used, peak_used
                with lock:
                    used += 3
                    peak_used = max(peak_used, used)
                fe_running.set()
                overlap_seen.wait(timeout=3.0)
                with lock:
                    used -= 3

            def run_suite(wait_for_fe=False):
                nonlocal used, peak_used
                if wait_for_fe:
                    fe_running.wait(timeout=3.0)
                with lock:
                    used += 1
                    peak_used = max(peak_used, used)
                    if used == 4:
                        overlap_seen.set()
                time.sleep(0.05)
                with lock:
                    used -= 1

            tasks = [
                {'name': 'shared-frontend-frontend', 'order': 0, 'weight': 410, 'slots': 3, 'fn': run_frontend},
                {'name': 'query-json', 'order': 1, 'weight': 45, 'slots': 1, 'fn': lambda: run_suite(True)},
                {'name': 'ordered-map', 'order': 2, 'weight': 22, 'slots': 1, 'fn': run_suite},
                {'name': 'bulk-crc', 'order': 3, 'weight': 13, 'slots': 1, 'fn': run_suite},
            ]
            E.direct.run_slot_pool(tasks, 4, runner)
            self.assertTrue(overlap_seen.is_set(), '4th core should run sub-suite alongside 3-slot frontend')
            self.assertEqual(peak_used, 4)

            # On a 3-core host, 3-slot frontend must never overlap with a 1-slot suite.
            used = 0
            peak_used = 0
            tasks_3 = [
                {'name': 'shared-frontend-frontend', 'order': 0, 'weight': 410, 'slots': 3,
                 'fn': lambda: _bump(3, 0.05)},
                {'name': 'query-json', 'order': 1, 'weight': 45, 'slots': 1, 'fn': lambda: _bump(1, 0.05)},
                {'name': 'ordered-map', 'order': 2, 'weight': 22, 'slots': 1, 'fn': lambda: _bump(1, 0.05)},
            ]

            def _bump(n, delay):
                nonlocal used, peak_used
                with lock:
                    used += n
                    peak_used = max(peak_used, used)
                time.sleep(delay)
                with lock:
                    used -= n

            E.direct.run_slot_pool(tasks_3, 3, E.direct.CommandRunner(root, root, {'commands': []}, lambda: None))
            self.assertEqual(peak_used, 3)

    def test_parallel_receipt_preserves_canonical_order_under_inverted_delays(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            canonical = ['shared-frontend-frontend', 'shared-frontend-native-first', 'ordered-map', 'query-json', 'metadata-receipt']

            def run_once(jobs):
                out = root / f'run-j{jobs}'
                out.mkdir()
                receipt = {'commands': [{'name': 'build-receipts', 'state': 'passed'}]}
                lock = threading.RLock()

                def save():
                    with lock:
                        tmp = out / 'receipt.json.new'
                        tmp.write_text(json.dumps(receipt, indent=2) + '\n')
                        tmp.replace(out / 'receipt.json')

                runner = E.direct.CommandRunner(root, out, receipt, save, lock=lock)
                runner.set_canonical_order(canonical)
                delays = {'shared-frontend-frontend': 0.08, 'query-json': 0.06, 'ordered-map': 0.04,
                          'shared-frontend-native-first': 0.02, 'metadata-receipt': 0.0}
                tasks = [
                    {
                        'name': name,
                        'order': idx,
                        'weight': 410 if idx == 0 else (50 - idx * 5),
                        'slots': 3 if idx == 0 and jobs >= 3 else 1,
                        'fn': (lambda n=name, d=delays[name]: runner.run(
                            n, [sys.executable, '-c', f'import time; time.sleep({d}); print({n!r})'],
                            expected=(n + '\n').encode(), timeout=10,
                        )),
                    }
                    for idx, name in enumerate(canonical)
                ]
                E.direct.run_slot_pool(tasks, jobs, runner)
                return json.loads((out / 'receipt.json').read_text())

            r1 = run_once(1)
            r4 = run_once(4)
            self.assertEqual([c['name'] for c in r1['commands']], ['build-receipts', *canonical])
            self.assertEqual([c['name'] for c in r4['commands']], ['build-receipts', *canonical])
            for c1, c4 in zip(r1['commands'][1:], r4['commands'][1:]):
                self.assertEqual(c1['state'], 'passed')
                self.assertEqual(c4['state'], 'passed')
                self.assertEqual(c1['exit_code'], c4['exit_code'])
                self.assertEqual(c1['stdout_sha256'], c4['stdout_sha256'])
                self.assertEqual(c1['stderr_sha256'], c4['stderr_sha256'])

    def test_sibling_failure_reaps_unmanaged_group_and_worker_thread_frontend_groups(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            out = root / 'out'
            out.mkdir()
            pid_file = root / 'child_pids.json'
            binary = root / 'shared-frontend'
            binary.write_text(f'''#!/usr/bin/env python3
import os, sys, time
from pathlib import Path
part = sys.argv[1].removeprefix('--frontend-')
Path({str(root)!r}, 'fe-' + part + '.pid').write_text(str(os.getpid()))
time.sleep(30)
''')
            binary.chmod(0o755)

            sleeper_code = (
                "import json, os, pathlib, subprocess, sys, time\n"
                "grand = subprocess.Popen([sys.executable, '-c', 'import time; time.sleep(30)'])\n"
                "pathlib.Path(sys.argv[1]).write_text(json.dumps({'child': os.getpid(), 'grand': grand.pid}))\n"
                "time.sleep(30)\n"
            )
            receipt = {'commands': []}
            lock = threading.RLock()
            runner = E.direct.CommandRunner(root, out, receipt, lambda: None, lock=lock)

            def fail_once_ready():
                deadline = time.monotonic() + 5.0
                while time.monotonic() < deadline:
                    if pid_file.is_file() and len(list(root.glob('fe-*.pid'))) == 3:
                        break
                    time.sleep(0.02)
                self.assertTrue(pid_file.is_file())
                self.assertEqual(len(list(root.glob('fe-*.pid'))), 3)
                raise RuntimeError('injected sibling boom')

            tasks = [
                {'name': 'shared-frontend-frontend', 'order': 0, 'weight': 410, 'slots': 2,
                 'fn': lambda: run_direct.frontend_groups(runner, binary, 20)},
                {'name': 'slow-suite', 'order': 1, 'weight': 50, 'slots': 1,
                 'fn': lambda: runner.run('slow-suite', [sys.executable, '-c', sleeper_code, str(pid_file)], timeout=20)},
                {'name': 'boom-suite', 'order': 2, 'weight': 40, 'slots': 1, 'fn': fail_once_ready},
            ]
            with self.assertRaisesRegex(RuntimeError, 'injected sibling boom'):
                E.direct.run_slot_pool(tasks, 4, runner)

            pids = json.loads(pid_file.read_text())
            for marker in root.glob('fe-*.pid'):
                pids[marker.stem] = int(marker.read_text())
            deadline = time.monotonic() + 3.0
            for role, pid in pids.items():
                while time.monotonic() < deadline:
                    try:
                        os.kill(pid, 0)
                    except ProcessLookupError:
                        break
                    time.sleep(0.02)
                with self.assertRaises(ProcessLookupError, msg=f'{role} pid {pid} leaked after sibling failure'):
                    os.kill(pid, 0)

    def test_managed_runner_on_worker_thread_cancels_via_pidfd_without_signal_handlers(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            out = root / 'out'
            out.mkdir()
            suite = E.SUITES['bulk-crc']
            runner = E.ManagedRunner(root, out, {
                'producer': {'path': str(root / 'receipt.json'), 'sha256': 'producer'},
                'commands': [],
            }, lambda: None)
            argv = [sys.executable, '-B', str(root / suite.script), '--build-receipt',
                    str(root / 'receipt.json'), '--clang', 'clang', '--output', str(out / suite.name)]
            pins = {'source': 'current'}
            started = threading.Event()
            signaled = threading.Event()
            sent_signals: list[tuple[int, int]] = []

            class FakeProc:
                pid = 456
                returncode = None

                def communicate(self, timeout=None):
                    started.set()
                    signaled.wait(timeout=5.0)
                    self.returncode = -signal.SIGTERM
                    return b'', b''

            def fake_pidfd_send(fd, sig):
                sent_signals.append((fd, sig))
                signaled.set()

            def trigger_cancel():
                started.wait(timeout=5.0)
                raise RuntimeError('sibling trigger')

            with mock.patch.object(E, 'HERE', root), mock.patch.object(E, 'snapshot', return_value=pins), \
                 mock.patch.object(E, 'require_pidfd'), mock.patch.object(E.direct, 'sha', return_value='producer'), \
                 mock.patch.object(E.subprocess, 'Popen', return_value=FakeProc()), \
                 mock.patch.object(E.os, 'pidfd_open', return_value=789, create=True), \
                 mock.patch.object(E.signal, 'pidfd_send_signal', side_effect=fake_pidfd_send, create=True), \
                 mock.patch.object(E.os, 'close') as close_fd:
                with self.assertRaisesRegex(RuntimeError, 'sibling trigger'):
                    E.direct.run_slot_pool([
                        {'name': 'bulk-crc', 'order': 0, 'weight': 100, 'slots': 1,
                         'fn': lambda: E.managed(runner, suite, pins, argv)},
                        {'name': 'failer', 'order': 1, 'weight': 50, 'slots': 1, 'fn': trigger_cancel},
                    ], 2, runner)
                close_fd.assert_called_once_with(789)
            self.assertEqual(sent_signals, [(789, signal.SIGTERM)])
            self.assertEqual(runner.receipt['commands'][0]['state'], 'failed')

    def test_managed_runner_on_worker_thread_escalates_sigkill_when_supervisor_wedges(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            out = root / 'out'
            out.mkdir()
            suite = replace(E.SUITES['bulk-crc'], work=60, cleanup=0.1, margin=0.1)
            runner = E.ManagedRunner(root, out, {
                'producer': {'path': str(root / 'receipt.json'), 'sha256': 'producer'},
                'commands': [],
            }, lambda: None)
            argv = [sys.executable, '-B', str(root / suite.script), '--build-receipt',
                    str(root / 'receipt.json'), '--clang', 'clang', '--output', str(out / suite.name)]
            pins = {'source': 'current'}
            started = threading.Event()
            killed = threading.Event()
            sent_signals: list[tuple[int, int]] = []

            class WedgedProc:
                pid = 456
                returncode = None
                stdout = mock.Mock()
                stderr = mock.Mock()

                def communicate(self, timeout=None):
                    started.set()
                    if killed.wait(timeout=timeout):
                        self.returncode = -signal.SIGKILL
                        return b'', b''
                    raise subprocess.TimeoutExpired(argv, timeout or 0)

                def wait(self, timeout=None):
                    return self.returncode

            def fake_pidfd_send(fd, sig):
                sent_signals.append((fd, sig))
                if sig == signal.SIGKILL:
                    killed.set()

            def trigger_cancel():
                started.wait(timeout=5.0)
                raise RuntimeError('wedged sibling trigger')

            t0 = time.monotonic()
            with mock.patch.object(E, 'HERE', root), mock.patch.object(E, 'snapshot', return_value=pins), \
                 mock.patch.object(E, 'require_pidfd'), mock.patch.object(E.direct, 'sha', return_value='producer'), \
                 mock.patch.object(E.subprocess, 'Popen', return_value=WedgedProc()), \
                 mock.patch.object(E.os, 'pidfd_open', return_value=789, create=True), \
                 mock.patch.object(E.signal, 'pidfd_send_signal', side_effect=fake_pidfd_send, create=True), \
                 mock.patch.object(E.os, 'close') as close_fd:
                with self.assertRaisesRegex(RuntimeError, 'wedged sibling trigger'):
                    E.direct.run_slot_pool([
                        {'name': 'bulk-crc', 'order': 0, 'weight': 100, 'slots': 1,
                         'fn': lambda: E.managed(runner, suite, pins, argv)},
                        {'name': 'failer', 'order': 1, 'weight': 50, 'slots': 1, 'fn': trigger_cancel},
                    ], 2, runner)
                close_fd.assert_called_once_with(789)
            self.assertLess(time.monotonic() - t0, 5.0)
            self.assertEqual(sent_signals, [(789, signal.SIGTERM), (789, signal.SIGKILL)])
            entry = runner.receipt['commands'][0]
            self.assertEqual(entry['state'], 'failed')
            self.assertIn('cleanup_unverified', entry)

    @staticmethod
    def _term_ignoring_grandchild_code(*, close_stdio: bool, leader_exit_code: int | None) -> str:
        stdio_kw = ", stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL" if close_stdio else ""
        tail = f"raise SystemExit({leader_exit_code})\n" if leader_exit_code is not None else "time.sleep(60)\n"
        return (
            "import json, os, pathlib, signal, subprocess, sys, time\n"
            "r_fd, w_fd = os.pipe()\n"
            "grand_code = (\n"
            "    'import os, signal, sys, time; '\n"
            "    'signal.signal(signal.SIGTERM, signal.SIG_IGN); '\n"
            "    'os.write(int(sys.argv[1]), b\"R\"); '\n"
            "    'os.close(int(sys.argv[1])); '\n"
            "    'time.sleep(60)'\n"
            ")\n"
            f"grand = subprocess.Popen([sys.executable, '-c', grand_code, str(w_fd)], pass_fds=(w_fd,){stdio_kw})\n"
            "os.close(w_fd)\n"
            "ready = os.read(r_fd, 1)\n"
            "os.close(r_fd)\n"
            "if ready != b'R':\n"
            "    raise SystemExit(2)\n"
            "target = pathlib.Path(sys.argv[1])\n"
            "tmp = target.with_suffix('.tmp')\n"
            "tmp.write_text(json.dumps({'leader': os.getpid(), 'grand': grand.pid}), encoding='utf-8')\n"
            "os.replace(tmp, target)\n"
            + tail
        )

    def _assert_pids_gone(self, pids: dict[str, int]) -> None:
        deadline = time.monotonic() + 3.0
        for role, pid in pids.items():
            while time.monotonic() < deadline:
                try:
                    os.kill(pid, 0)
                except ProcessLookupError:
                    break
                time.sleep(0.02)
            with self.assertRaises(ProcessLookupError, msg=f'{role} pid {pid} survived cleanup'):
                os.kill(pid, 0)

    @unittest.skipUnless(os.name == 'posix', 'POSIX process group reaping test')
    def test_sibling_failure_reaps_term_ignoring_grandchild_holding_and_closing_pipes(self):
        for close_stdio in (False, True):
            with self.subTest(close_stdio=close_stdio), tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                out = root / 'out'
                out.mkdir()
                pid_file = root / 'pids.json'
                runner = E.direct.CommandRunner(root, out, {'commands': []}, lambda: None)
                script = self._term_ignoring_grandchild_code(close_stdio=close_stdio, leader_exit_code=None)

                def fail_after_ready():
                    deadline = time.monotonic() + 5.0
                    while not pid_file.is_file() and time.monotonic() < deadline:
                        time.sleep(0.02)
                    self.assertTrue(pid_file.is_file(), 'grandchild did not reach SIGTERM-ignoring ready state')
                    raise RuntimeError('sibling boom with stubborn grandchild')

                t0 = time.monotonic()
                with self.assertRaisesRegex(RuntimeError, 'sibling boom with stubborn grandchild'):
                    E.direct.run_slot_pool([
                        {'name': 'stubborn', 'order': 0, 'weight': 100, 'slots': 1,
                         'fn': lambda: runner.run('stubborn', [sys.executable, '-c', script, str(pid_file)], timeout=1200)},
                        {'name': 'boom', 'order': 1, 'weight': 50, 'slots': 1, 'fn': fail_after_ready},
                    ], 2, runner)
                self.assertLess(time.monotonic() - t0, 6.0)
                self._assert_pids_gone(json.loads(pid_file.read_text(encoding='utf-8')))

    @unittest.skipUnless(os.name == 'posix', 'POSIX process group reaping test')
    def test_failing_leader_early_exit_reaps_term_ignoring_pipe_holding_grandchild(self):
        for close_stdio in (False, True):
            with self.subTest(close_stdio=close_stdio), tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                out = root / 'out'
                out.mkdir()
                pid_file = root / 'pids.json'
                runner = E.direct.CommandRunner(root, out, {'commands': []}, lambda: None)
                script = self._term_ignoring_grandchild_code(close_stdio=close_stdio, leader_exit_code=7)

                t0 = time.monotonic()
                with self.assertRaisesRegex(RuntimeError, 'early-fail failed'):
                    E.direct.run_slot_pool([
                        {'name': 'early-fail', 'order': 0, 'weight': 100, 'slots': 1,
                         'fn': lambda: runner.run('early-fail', [sys.executable, '-c', script, str(pid_file)], timeout=1200)},
                    ], 2, runner)
                self.assertLess(time.monotonic() - t0, 6.0)
                self.assertEqual(runner.receipt['commands'][0]['exit_code'], 7)
                self._assert_pids_gone(json.loads(pid_file.read_text(encoding='utf-8')))

    @unittest.skipUnless(os.name == 'posix', 'POSIX process group reaping test')
    def test_sigterm_to_slot_pool_reaps_term_ignoring_pipe_holding_grandchild(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            out = root / 'out'
            out.mkdir()
            pid_file = root / 'pids.json'
            runner = E.direct.CommandRunner(root, out, {'commands': []}, lambda: None)
            script = self._term_ignoring_grandchild_code(close_stdio=False, leader_exit_code=None)
            before_term = signal.getsignal(signal.SIGTERM)

            def send_term():
                deadline = time.monotonic() + 5.0
                while not pid_file.is_file() and time.monotonic() < deadline:
                    time.sleep(0.02)
                if pid_file.is_file():
                    os.kill(os.getpid(), signal.SIGTERM)

            sender = threading.Thread(target=send_term, daemon=True)
            sender.start()
            t0 = time.monotonic()
            with self.assertRaisesRegex(KeyboardInterrupt, 'cancelled by signal'):
                E.direct.run_slot_pool([
                    {'name': 'stubborn', 'order': 0, 'weight': 100, 'slots': 1,
                     'fn': lambda: runner.run('stubborn', [sys.executable, '-c', script, str(pid_file)], timeout=1200)},
                ], 2, runner)
            sender.join(timeout=2.0)
            self.assertEqual(signal.getsignal(signal.SIGTERM), before_term)
            self.assertLess(time.monotonic() - t0, 6.0)
            self.assertTrue(pid_file.is_file())
            self._assert_pids_gone(json.loads(pid_file.read_text(encoding='utf-8')))

    def test_main_jobs_1_vs_4_produces_identical_adapter_verified_receipt(self):
        repo_root = E.HERE.parents[1]
        sys.path.insert(0, str(repo_root / 'tools/testing'))
        import receipt_adapter
        suite_spec = tomllib.loads((repo_root / 'tools/testing/language-suites.toml').read_text(encoding='utf-8'))['direct-candidate']
        expected_ids = ['direct-candidate/' + name for name in suite_spec['receipt']['inventory']]

        with tempfile.TemporaryDirectory() as directory:
            tmp = Path(directory).resolve()
            bins = tmp / 'bin'
            bins.mkdir()
            build_receipt = tmp / 'producer-receipt.json'
            build_receipt.write_text('{"complete": true}\n')
            fake_cc = tmp / 'cc'
            fake_cc.write_text('#!/bin/sh\nexit 0\n')
            fake_cc.chmod(0o755)
            for name in ('build-receipts', 'async-task', 'async-task-processes',
                         'async-task-wait-graph', 'async-process', 'async-process-panic',
                         'shared-frontend'):
                (bins / name).write_text('bin\n')

            def run_main(jobs):
                out = tmp / f'out-j{jobs}'

                class FakeRunner(E.direct.CommandRunner):
                    def run(self, name, command, *, overrides=None, status=0, expected=None,
                            timeout=180, stdin=None, expected_stderr=b''):
                        if jobs > 1:
                            # Invert sleep durations across the 9 sub-suites to scramble completion order.
                            delays = {'query-json': 0.05, 'ordered-map': 0.04, 'candidate-selection': 0.03,
                                      'utf8-length': 0.02, 'metadata-receipt': 0.0}
                            time.sleep(delays.get(name, 0.005))
                        entry = {'name': name, 'argv': list(map(str, command)), 'state': 'passed',
                                 'exit_code': status, 'stdout_sha256': '0' * 64, 'stderr_sha256': '0' * 64}
                        self.record_command(entry)
                        stderr = b'async-scope-panic\n' if name == 'async-process-panic' else expected_stderr
                        return subprocess.CompletedProcess(command, status, expected or b'', stderr)

                def fake_frontend_groups(runner, binary, timeout):
                    if jobs > 1:
                        time.sleep(0.06)
                    runner.record_command({'name': 'shared-frontend-frontend', 'state': 'passed',
                                           'exit_code': 0, 'parts': [{'name': p, 'exit_code': 0}
                                                                     for p, _ in E.direct.FRONTEND_PARTS]})

                argv = ['run_direct.py', '--bin-dir', str(bins), '--build-receipt', str(build_receipt),
                        '--output', str(out), '--cc', str(fake_cc), '--clang', str(fake_cc), '--jobs', str(jobs)]
                with mock.patch.object(sys, 'argv', argv), \
                     mock.patch.object(E.direct, 'authenticate_build',
                                       return_value={'producer_host': 'GHC', 'optimization': '2'}):
                    E.direct.main(runner_factory=FakeRunner,
                                  frontend_groups=fake_frontend_groups if jobs >= 3 else None,
                                  runtime_service=False, jobs=jobs)
                receipt_path = out / 'receipt.json'
                evidence = {'expected_ids': expected_ids, 'results': [], 'started_ids': [], 'prerequisite_results': []}
                ok = receipt_adapter.import_results(receipt_path, None, suite_spec, evidence, 0, set(expected_ids))
                self.assertTrue(ok)
                self.assertEqual(evidence['missing_ids'], [])
                return json.loads(receipt_path.read_text())

            r1 = run_main(1)
            r4 = run_main(4)
            self.assertTrue(r1['complete'] and r4['complete'])
            self.assertEqual([c['name'] for c in r1['commands']], [c['name'] for c in r4['commands']])
            self.assertEqual(len(r4['commands']), 21)

    def test_large_stdin_delayed_reader_completes_without_truncation(self):
        import hashlib
        payload = (b'0123456789abcdef' * 32768)  # 512 KiB (> OS pipe buffer)
        expected_digest = hashlib.sha256(payload).hexdigest()
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            runner = E.direct.CommandRunner(root, root, {'commands': []}, lambda: None)
            reader = (
                'import hashlib, sys, time\n'
                'time.sleep(0.25)\n'
                'data = sys.stdin.buffer.read()\n'
                'print(f"{len(data)}:{hashlib.sha256(data).hexdigest()}")\n'
            )
            res = runner.run('large-stdin', [sys.executable, '-c', reader],
                             stdin=payload, expected=f'{len(payload)}:{expected_digest}\n'.encode(), timeout=15)
            self.assertEqual(res.returncode, 0)
            self.assertEqual(runner.receipt['commands'][0]['state'], 'passed')

    def test_expected_nonzero_exit_preserves_streams_and_passes(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            runner = E.direct.CommandRunner(root, root, {'commands': []}, lambda: None)
            code = 'import sys; sys.stdout.write("out\\n"); sys.stderr.write("err\\n"); raise SystemExit(7)'
            res = runner.run('expected-nonzero', [sys.executable, '-c', code], status=7, expected=b'out\n', timeout=10)
            self.assertEqual(res.returncode, 7)
            self.assertEqual(res.stderr, b'err\n')
            self.assertEqual(runner.receipt['commands'][0]['state'], 'passed')

    @unittest.skipUnless(os.name == 'posix' and hasattr(E.direct.select, 'kqueue'), 'requires POSIX kqueue')
    def test_kqueue_fallback_without_waitid_reaps_early_exiting_leader_and_grandchild(self):
        for close_stdio in (False, True):
            with self.subTest(close_stdio=close_stdio), tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                out = root / 'out'
                out.mkdir()
                pid_file = root / 'pids.json'
                runner = E.direct.CommandRunner(root, out, {'commands': []}, lambda: None)
                script = (
                    "import sys\n"
                    "print('partial-out', flush=True)\n"
                    "print('partial-err', file=sys.stderr, flush=True)\n"
                    + self._term_ignoring_grandchild_code(close_stdio=close_stdio, leader_exit_code=7)
                )
                events: list[str] = []
                real_killpg = os.killpg
                real_wait = subprocess.Popen.wait

                def spy_killpg(pgid, sig):
                    events.append('killpg')
                    return real_killpg(pgid, sig)

                def spy_wait(self_p, *a, **kw):
                    events.append('wait')
                    return real_wait(self_p, *a, **kw)

                # Hide os.waitid only when the runtime provides it so the REAL
                # _LeaderWatcher.__init__ exercises the kqueue path on all Python versions.
                had_waitid = hasattr(os, 'waitid')
                saved_waitid = getattr(os, 'waitid', None)
                if had_waitid:
                    delattr(os, 'waitid')
                t0 = time.monotonic()
                try:
                    with mock.patch.object(os, 'killpg', side_effect=spy_killpg), \
                         mock.patch.object(subprocess.Popen, 'wait', spy_wait):
                        with self.assertRaisesRegex(RuntimeError, 'kqueue-early failed'):
                            runner.run('kqueue-early', [sys.executable, '-c', script, str(pid_file)], timeout=60)
                finally:
                    if had_waitid:
                        setattr(os, 'waitid', saved_waitid)
                self.assertLess(time.monotonic() - t0, 5.0)
                self.assertEqual(runner.receipt['commands'][0]['exit_code'], 7)
                self.assertEqual((out / 'kqueue-early.stdout').read_bytes(), b'partial-out\n')
                self.assertEqual((out / 'kqueue-early.stderr').read_bytes(), b'partial-err\n')
                self.assertIn('killpg', events)
                self.assertIn('wait', events)
                self.assertLess(max(i for i, e in enumerate(events) if e == 'killpg'),
                                events.index('wait'),
                                f'every killpg must precede wait(); saw {events}')
                self._assert_pids_gone(json.loads(pid_file.read_text(encoding='utf-8')))

    def test_validation_failure_preserves_original_captures_and_never_signals_after_wait(self):
        """Exit 0 with wrong stdout or unexpected stderr must keep raw bytes and never killpg after wait()."""
        cases = [
            ('wrong-stdout', "print('actual-out')", b'wanted-out\n', b'actual-out\n', b''),
            ('unexpected-stderr', "import sys; print('expected-out'); print('diagnostic', file=sys.stderr)", b'expected-out\n', b'expected-out\n', b'diagnostic\n'),
        ]
        for label, code, expected, raw_out, raw_err in cases:
            with self.subTest(label=label), tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                runner = E.direct.CommandRunner(root, root, {'commands': []}, lambda: None)
                events: list[str] = []
                real_killpg = os.killpg
                real_wait = subprocess.Popen.wait

                def spy_killpg(pgid, sig):
                    events.append('killpg')
                    return real_killpg(pgid, sig)

                def spy_wait(self_p, *a, **kw):
                    events.append('wait')
                    return real_wait(self_p, *a, **kw)

                with mock.patch.object(os, 'killpg', side_effect=spy_killpg), \
                     mock.patch.object(subprocess.Popen, 'wait', spy_wait):
                    with self.assertRaisesRegex(RuntimeError, f'{label} failed'):
                        runner.run(label, [sys.executable, '-c', code], expected=expected, timeout=10)
                entry = runner.receipt['commands'][0]
                self.assertEqual(entry['state'], 'failed')
                self.assertEqual(entry['exit_code'], 0)
                self.assertEqual((root / f'{label}.stdout').read_bytes(), raw_out)
                self.assertEqual((root / f'{label}.stderr').read_bytes(), raw_err)
                self.assertEqual(entry['stdout_sha256'], E.direct.sha(root / f'{label}.stdout'))
                self.assertEqual(entry['stderr_sha256'], E.direct.sha(root / f'{label}.stderr'))
                first_wait = events.index('wait')
                post_wait_kills = [e for e in events[first_wait + 1:] if e == 'killpg']
                self.assertEqual(post_wait_kills, [], f'unexpected post-wait killpg: {events}')

    @unittest.skipUnless(os.name == 'posix', 'POSIX same-group redirected grandchild cleanup test')
    def test_expected_exit_with_redirected_same_group_grandchild_reaped_before_wait(self):
        """Even on natural EOF + expected exit 0 (pass or content mismatch), same-PGID grandchild is killed before wait()."""
        for mode in ('pass', 'mismatch'):
            with self.subTest(mode=mode), tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                out = root / 'out'
                out.mkdir()
                pid_file = root / 'pids.json'
                runner = E.direct.CommandRunner(root, out, {'commands': []}, lambda: None)
                script = (
                    "import sys\n"
                    "print('partial', flush=True)\n"
                    "print('diagnostic', file=sys.stderr, flush=True)\n"
                    + self._term_ignoring_grandchild_code(close_stdio=True, leader_exit_code=0)
                )
                events: list[str] = []
                real_killpg = os.killpg
                real_wait = subprocess.Popen.wait

                def spy_killpg(pgid, sig):
                    events.append('killpg')
                    return real_killpg(pgid, sig)

                def spy_wait(self_p, *a, **kw):
                    events.append('wait')
                    return real_wait(self_p, *a, **kw)

                with mock.patch.object(os, 'killpg', side_effect=spy_killpg), \
                     mock.patch.object(subprocess.Popen, 'wait', spy_wait):
                    if mode == 'pass':
                        res = runner.run('redir-pass', [sys.executable, '-c', script, str(pid_file)],
                                         expected=b'partial\n', expected_stderr=b'diagnostic\n', timeout=10)
                        self.assertEqual(res.returncode, 0)
                        self.assertEqual(runner.receipt['commands'][0]['state'], 'passed')
                    else:
                        with self.assertRaisesRegex(RuntimeError, 'redir-mismatch failed'):
                            runner.run('redir-mismatch', [sys.executable, '-c', script, str(pid_file)],
                                       expected=b'different\n', expected_stderr=b'diagnostic\n', timeout=10)
                        self.assertEqual(runner.receipt['commands'][0]['state'], 'failed')
                label = 'redir-' + mode
                self.assertEqual((out / f'{label}.stdout').read_bytes(), b'partial\n')
                self.assertEqual((out / f'{label}.stderr').read_bytes(), b'diagnostic\n')
                self.assertIn('killpg', events)
                self.assertIn('wait', events)
                self.assertLess(max(i for i, e in enumerate(events) if e == 'killpg'),
                                events.index('wait'),
                                f'every killpg must precede wait(); saw {events}')
                self._assert_pids_gone(json.loads(pid_file.read_text(encoding='utf-8')))

    @unittest.skipUnless(os.name == 'posix', 'POSIX post-Popen init error cleanup test')
    def test_post_popen_init_error_still_reaps_pgid_before_unlock(self):
        """Pre-Popen DefaultSelector OSError spawns nothing; post-Popen _LeaderWatcher/register OSError still reaps PGID."""
        # 1. Pre-Popen DefaultSelector OSError never spawns a child process.
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory).resolve()
            out = root / 'out'
            out.mkdir()
            runner = E.direct.CommandRunner(root, out, {'commands': []}, lambda: None)
            with mock.patch.object(E.direct.subprocess, 'Popen') as spawn_mock, \
                 mock.patch.object(E.direct.selectors, 'DefaultSelector', side_effect=OSError('pre-popen selector')):
                with self.assertRaisesRegex(OSError, 'pre-popen selector'):
                    runner.run('pre-init-err', [sys.executable, '-c', 'import time; time.sleep(60)'], timeout=10)
            spawn_mock.assert_not_called()

        # 2. Post-Popen _LeaderWatcher / selector.register OSError kills & reaps PGID.
        for fail_target in ('_LeaderWatcher', 'selector_register'):
            with self.subTest(fail_target=fail_target), tempfile.TemporaryDirectory() as directory:
                root = Path(directory).resolve()
                out = root / 'out'
                out.mkdir()
                runner = E.direct.CommandRunner(root, out, {'commands': []}, lambda: None)
                spawned_pid = []
                real_popen = E.direct.subprocess.Popen
                real_sel_cls = E.direct.selectors.DefaultSelector

                def spy_popen(*a, **kw):
                    p = real_popen(*a, **kw)
                    spawned_pid.append(p.pid)
                    return p

                class FailingRegisterSelector:
                    def __init__(self):
                        self._inner = real_sel_cls()

                    def register(self, *a, **kw):
                        raise OSError('injected register error')

                    def get_map(self):
                        return self._inner.get_map()

                    def close(self):
                        self._inner.close()

                patch_ctx = (
                    mock.patch.object(E.direct, '_LeaderWatcher', side_effect=OSError('injected watcher error'))
                    if fail_target == '_LeaderWatcher'
                    else mock.patch.object(E.direct.selectors, 'DefaultSelector', FailingRegisterSelector)
                )
                with mock.patch.object(E.direct.subprocess, 'Popen', side_effect=spy_popen), patch_ctx:
                    with self.assertRaisesRegex(OSError, 'injected'):
                        runner.run('init-err', [sys.executable, '-c', 'import time; time.sleep(60)'], timeout=10)
                self.assertEqual(len(spawned_pid), 1)
                self._assert_pids_gone({'leader': spawned_pid[0]})
                entry = runner.receipt['commands'][0]
                self.assertEqual(entry['state'], 'failed')
                self.assertTrue(entry['cleanup']['leader_reaped'])
                if fail_target == '_LeaderWatcher':
                    self.assertFalse(entry['cleanup']['complete'])

    @unittest.skipUnless(os.name == 'posix', 'POSIX incomplete stream contract test')
    def test_leader_exit_with_escaped_or_same_group_pipe_holder_never_passes(self):
        """Even when leader exits 0 and captured prefix matches expected, incomplete EOF must fail."""
        for escaped in (True, False):
            with self.subTest(escaped=escaped), tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                marker = root / 'holder.pid'
                runner = E.direct.CommandRunner(root, root, {'commands': []}, lambda: None)
                child = (
                    'import os, signal, sys, time; from pathlib import Path; '
                    'signal.signal(signal.SIGTERM, signal.SIG_IGN); '
                    'Path(sys.argv[1]).write_text(str(os.getpid())); time.sleep(60)'
                )
                session = ', start_new_session=True' if escaped else ''
                parent = (
                    'import subprocess, sys, time; from pathlib import Path\n'
                    'marker = Path(sys.argv[1])\n'
                    f'subprocess.Popen([sys.executable, "-c", {child!r}, str(marker)]{session})\n'
                    'deadline = time.monotonic() + 5\n'
                    'while not marker.exists() and time.monotonic() < deadline:\n'
                    '    time.sleep(0.01)\n'
                    'print("partial", flush=True)\n'
                    'print("diagnostic", file=sys.stderr, flush=True)\n'
                )
                try:
                    with self.assertRaisesRegex(RuntimeError, 'natural stdio EOF'):
                        runner.run('incomplete-eof', [sys.executable, '-c', parent, str(marker)],
                                   expected=b'partial\n', expected_stderr=b'diagnostic\n', timeout=10)
                    entry = runner.receipt['commands'][0]
                    self.assertEqual(entry['state'], 'failed')
                    self.assertEqual(entry['exit_code'], 0)
                    self.assertEqual((root / 'incomplete-eof.stdout').read_bytes(), b'partial\n')
                    self.assertEqual((root / 'incomplete-eof.stderr').read_bytes(), b'diagnostic\n')
                    holder_pid = int(marker.read_text())
                    if escaped:
                        # Must preserve test_provenance contract: never signal an escaped session.
                        self.assertFalse(entry['cleanup']['capture_drained'])
                        self.assertFalse(entry['cleanup']['complete'])
                        self.assertEqual(os.getpgid(holder_pid), holder_pid)
                        os.kill(holder_pid, 0)
                    else:
                        self._assert_pids_gone({'same_group_holder': holder_pid})
                finally:
                    if marker.exists():
                        try:
                            os.kill(int(marker.read_text()), signal.SIGKILL)
                        except ProcessLookupError:
                            pass

    def test_pipe_read_error_is_recorded_and_never_passes(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            runner = E.direct.CommandRunner(root, root, {'commands': []}, lambda: None)
            real_read = os.read
            injected = [False]

            def failing_read(fd, n):
                if n == 65536 and not injected[0]:
                    injected[0] = True
                    raise OSError(5, 'injected EIO')
                return real_read(fd, n)

            with mock.patch.object(E.direct.os, 'read', side_effect=failing_read):
                with self.assertRaisesRegex(RuntimeError, 'pipe read error'):
                    runner.run('read-err', [sys.executable, '-c', 'print("hi")'], expected=b'hi\n', timeout=10)
            entry = runner.receipt['commands'][0]
            self.assertEqual(entry['state'], 'failed')
            self.assertTrue(entry.get('read_errors'))

    def test_cli_jobs_1_2_3_4_caps_frontend_splitting_and_query_json_ghc_jobs(self):
        with tempfile.TemporaryDirectory() as directory:
            tmp = Path(directory).resolve()
            bins = tmp / 'bin'
            bins.mkdir()
            build_receipt = tmp / 'producer-receipt.json'
            build_receipt.write_text('{"complete": true}\n')
            fake_cc = tmp / 'cc'
            fake_cc.write_text('#!/bin/sh\nexit 0\n')
            fake_cc.chmod(0o755)
            for name in ('build-receipts', 'async-task', 'async-task-processes',
                         'async-task-wait-graph', 'async-process', 'async-process-panic',
                         'shared-frontend'):
                (bins / name).write_text('bin\n')

            for jobs in (1, 2, 3, 4):
                with self.subTest(jobs=jobs):
                    out = tmp / f'cli-j{jobs}'
                    observed: dict[str, list[str]] = {}
                    fg_called = [False]
                    active = [0]
                    peak = [0]
                    a_lock = threading.Lock()

                    class RecordingRunner(E.direct.CommandRunner):
                        def run(self, name, command, *, overrides=None, status=0, expected=None,
                                timeout=180, stdin=None, expected_stderr=b''):
                            with a_lock:
                                active[0] += 1
                                peak[0] = max(peak[0], active[0])
                                observed[name] = list(map(str, command))
                            time.sleep(0.01)
                            with a_lock:
                                active[0] -= 1
                            entry = {'name': name, 'argv': list(map(str, command)), 'state': 'passed',
                                     'exit_code': status, 'stdout_sha256': '0' * 64, 'stderr_sha256': '0' * 64}
                            self.record_command(entry)
                            stderr = b'async-scope-panic\n' if name == 'async-process-panic' else expected_stderr
                            return subprocess.CompletedProcess(command, status, expected or b'', stderr)

                    def fake_fg(runner, binary, timeout):
                        fg_called[0] = True
                        with a_lock:
                            active[0] += 3
                            peak[0] = max(peak[0], active[0])
                        time.sleep(0.02)
                        with a_lock:
                            active[0] -= 3
                        runner.record_command({'name': 'shared-frontend-frontend', 'state': 'passed', 'exit_code': 0})

                    argv = ['run_direct.py', '--bin-dir', str(bins), '--build-receipt', str(build_receipt),
                            '--output', str(out), '--cc', str(fake_cc), '--clang', str(fake_cc), '--jobs', str(jobs)]
                    with mock.patch.dict(os.environ, {'MLF_TEST_EXACT': ''}), \
                         mock.patch.object(sys, 'argv', argv), \
                         mock.patch.object(os, 'sched_getaffinity', return_value={0, 1, 2, 3}, create=True), \
                         mock.patch.object(run_direct, 'ManagedRunner', RecordingRunner), \
                         mock.patch.object(run_direct, 'frontend_groups', fake_fg), \
                         mock.patch.object(E.direct, 'authenticate_build',
                                           return_value={'producer_host': 'GHC', 'optimization': '2'}):
                        run_direct.main()

                    self.assertEqual(fg_called[0], jobs >= 3, f'jobs={jobs} frontend split mismatch')
                    if jobs < 3:
                        self.assertIn('shared-frontend-frontend', observed)
                        self.assertIn('--frontend', observed['shared-frontend-frontend'])
                    self.assertIn('--ghc-jobs', observed['query-json'])
                    idx = observed['query-json'].index('--ghc-jobs')
                    self.assertEqual(observed['query-json'][idx + 1], '1')
                    self.assertLessEqual(peak[0], jobs, f'jobs={jobs} oversubscribed peak={peak[0]}')

    def test_query_json_ghc_jobs_cli_override_vs_standalone_default(self):
        import test_query_json
        for cli_extra, expected_j in (([], '-j4'), (['--ghc-jobs', '1'], '-j1')):
            with self.subTest(cli_extra=cli_extra), tempfile.TemporaryDirectory() as directory:
                tmp = Path(directory).resolve()
                build = tmp / 'build'
                (build / 'bin').mkdir(parents=True)
                (build / 'objects').mkdir()
                obj = build / 'objects/Mod.o'
                obj.write_bytes(b'obj')
                fake_ghc = tmp / 'ghc'
                fake_ghc.write_bytes(b'ghc')
                fake_cc = tmp / 'cc'
                fake_cc.write_bytes(b'cc')
                receipt = build / 'receipt.json'
                receipt.write_text('{}')
                out = tmp / 'out'
                make_cmds = []

                class StopAfterMake(Exception):
                    pass

                class SpyRunner:
                    def __init__(self, *args):
                        pass

                    def run(self, name, command, **kwargs):
                        cmd = list(map(str, command))
                        if name.startswith('compile-') and '-o' in cmd:
                            Path(cmd[cmd.index('-o') + 1]).write_bytes(b'o')
                        if name == 'build-host-O0':
                            make_cmds.append(cmd)
                            raise StopAfterMake()
                        if name.startswith('build-host-') and '-o' in cmd:
                            Path(cmd[cmd.index('-o') + 1]).write_bytes(b'probe')
                        return subprocess.CompletedProcess(cmd, 0, b'', b'')

                producer = {
                    'optimization': '2', 'ghc_jobs': 4,
                    'ghc': {'path': str(fake_ghc)}, 'cc': {'path': str(fake_cc)},
                    'object_inputs': {'objects/Mod.o': E.direct.sha(obj)},
                }
                argv = ['test_query_json.py', '--build-receipt', str(receipt),
                        '--output', str(out), '--clang', str(fake_cc), *cli_extra]
                with mock.patch.object(sys, 'argv', argv), \
                     mock.patch.object(test_query_json, 'CommandRunner', SpyRunner), \
                     mock.patch.object(test_query_json, 'authenticate_build', return_value=producer), \
                     mock.patch.object(test_query_json, 'configuration',
                                       return_value={'clang': str(fake_cc), 'link_args': [], 'runtime_flags': []}):
                    with self.assertRaises(StopAfterMake):
                        test_query_json.main()
                self.assertEqual(len(make_cmds), 1)
                self.assertIn(expected_j, make_cmds[0])

    @unittest.skipUnless(os.name == 'posix', 'POSIX nested session and flock cancellation test')
    def test_nested_command_runner_and_flock_cancel_under_wrapper_jobs_1_and_4(self):
        """Exercise real 2-level CommandRunner + flock + 0.5s wrapper grace across sibling fail and SIGTERM."""
        sys.path.insert(0, str(E.HERE.parents[1] / 'tools'))
        from developer.process import wait_for_group

        for mode in ('sibling-fail-j4', 'wrapper-sigterm-j4', 'wrapper-sigterm-j1'):
            with self.subTest(mode=mode), tempfile.TemporaryDirectory() as directory:
                root = Path(directory).resolve()
                lock_path = root / '.direct-runtime.lock'
                ready_file = root / 'nested_ready.json'
                waiter_report = root / 'waiter_report.json'
                coord_receipt = root / 'coord_receipt.json'

                # Inner tool in a 2nd new session that ignores SIGTERM and holds stdio open.
                inner_tool_code = (
                    "import json, os, pathlib, signal, sys, time\n"
                    "signal.signal(signal.SIGTERM, signal.SIG_IGN)\n"
                    "p = pathlib.Path(sys.argv[1])\n"
                    "t = p.with_suffix('.tmp')\n"
                    "t.write_text(json.dumps({'inner_tool': os.getpid()}))\n"
                    "os.replace(t, p)\n"
                    "time.sleep(60)\n"
                )
                # Intermediate sub-suite process holding flock while running inner CommandRunner.
                subsuite_script = root / 'subsuite.py'
                subsuite_script.write_text(f'''import fcntl, json, os, pathlib, sys
sys.path.insert(0, {str(E.HERE)!r})
import test_direct as direct
root = pathlib.Path({str(root)!r})
out = root / 'sub-out'
out.mkdir()
lock_fd = os.open({str(lock_path)!r}, os.O_CREAT | os.O_RDWR | getattr(os, 'O_NOFOLLOW', 0), 0o600)
lf = os.fdopen(lock_fd, 'r+b')
rec = {{'complete': False, 'commands': []}}
def save_sub():
    target = out / 'receipt.json'
    tmp = out / f'.receipt.json.{{os.getpid()}}.tmp'
    try:
        tmp.write_text(json.dumps(rec, indent=2) + '\\n')
        os.replace(tmp, target)
    except BaseException:
        tmp.unlink(missing_ok=True)
        raise
runner = direct.CommandRunner(root, out, rec, save_sub)
try:
    fcntl.flock(lf, fcntl.LOCK_EX)
    pid_tmp = root / f'.sub_pid.{{os.getpid()}}.tmp'
    pid_tmp.write_text(str(os.getpid()))
    os.replace(pid_tmp, root / 'sub_pid.txt')
    runner.run('inner-writer', [sys.executable, '-B', '-c', {inner_tool_code!r}, {str(ready_file)!r}], timeout=60)
    rec['complete'] = True
finally:
    try: fcntl.flock(lf, fcntl.LOCK_UN)
    finally: lf.close()
    save_sub()
''')
                # Concurrent waiter that blocks on flock until subsuite releases it,
                # then immediately checks whether inner_tool is ALREADY dead (no early lock handoff!).
                waiter_script = root / 'waiter.py'
                waiter_script.write_text(f'''import fcntl, json, os, pathlib, time
ready = pathlib.Path({str(ready_file)!r})
deadline = time.monotonic() + 10.0
while not ready.is_file() and time.monotonic() < deadline:
    time.sleep(0.01)
inner_pid = json.loads(ready.read_text())['inner_tool']
lf = open({str(lock_path)!r}, 'r+b')
try:
    fcntl.flock(lf, fcntl.LOCK_EX)
    # Immediately check (with zero delay) whether inner_tool is still alive right when the lock is acquired.
    try:
        os.kill(inner_pid, 0)
        alive = True
    except ProcessLookupError:
        alive = False
    pathlib.Path({str(waiter_report)!r}).write_text(json.dumps({{'inner_alive_at_lock': alive, 'inner_pid': inner_pid}}))
finally:
    try: fcntl.flock(lf, fcntl.LOCK_UN)
    finally: lf.close()
''')
                jobs = 1 if mode.endswith('j1') else 4
                fail_sibling = (mode == 'sibling-fail-j4')
                coord_script = root / 'coord.py'
                coord_script.write_text(f'''import json, os, pathlib, sys, time
sys.path.insert(0, {str(E.HERE)!r})
import test_direct as direct
root = pathlib.Path({str(root)!r})
out = root / 'coord-out'
out.mkdir()
rec = {{'complete': False, 'commands': []}}
def save():
    target = pathlib.Path({str(coord_receipt)!r})
    tmp = target.with_name(f'.{{target.name}}.{{os.getpid()}}.tmp')
    try:
        tmp.write_text(json.dumps(rec, indent=2) + '\\n')
        os.replace(tmp, target)
    except BaseException:
        tmp.unlink(missing_ok=True)
        raise
save()
runner = direct.CommandRunner(root, out, rec, save)
def fail_after_ready():
    ready = pathlib.Path({str(ready_file)!r})
    deadline = time.monotonic() + 10.0
    while not ready.is_file() and time.monotonic() < deadline:
        time.sleep(0.01)
    time.sleep(0.08)
    raise RuntimeError('sibling boom')
tasks = [
    {{'name': 'subsuite', 'order': 0, 'weight': 100, 'slots': 1,
      'fn': lambda: runner.run('subsuite', [sys.executable, '-B', {str(subsuite_script)!r}], timeout=60)}},
]
if {fail_sibling!r}:
    tasks.append({{'name': 'boom', 'order': 1, 'weight': 50, 'slots': 1, 'fn': fail_after_ready}})
try:
    with runner.signal_scope():
        direct.run_slot_pool(tasks, {jobs}, runner)
        rec['complete'] = True
finally:
    save()
''')
                waiter_proc = subprocess.Popen([sys.executable, '-B', str(waiter_script)])
                coord_proc = subprocess.Popen([sys.executable, '-B', str(coord_script)],
                                              stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                                              start_new_session=True)
                try:
                    deadline = time.monotonic() + 10.0
                    while not ready_file.is_file() and time.monotonic() < deadline:
                        if coord_proc.poll() is not None:
                            self.fail(f'coord exited early rc={coord_proc.returncode}: {coord_proc.stderr.read().decode(errors="replace")}')
                        time.sleep(0.01)
                    self.assertTrue(ready_file.is_file(), 'inner tool did not start')
                    inner_pid = json.loads(ready_file.read_text())['inner_tool']
                    sub_pid = int((root / 'sub_pid.txt').read_text())
                    time.sleep(0.05)  # let waiter block on flock

                    t0 = time.monotonic()
                    if fail_sibling:
                        rc = coord_proc.wait(timeout=5.0)
                    else:
                        # Mirror tools/testing/run.py:244-256 -> wait_for_group(..., cancellation_grace=0.5).
                        rc = wait_for_group(coord_proc, [signal.SIGTERM], cancellation_grace=0.5, reap_timeout=5.0)
                    elapsed = time.monotonic() - t0
                    self.assertNotEqual(rc, 0)
                    self.assertLess(elapsed, 5.0)
                    self.assertEqual(waiter_proc.wait(timeout=5.0), 0)
                    report = json.loads(waiter_report.read_text())
                    self.assertFalse(report['inner_alive_at_lock'],
                                     'flock was handed off while 2nd-session inner tool was still alive!')
                    self._assert_pids_gone({'subsuite': sub_pid, 'inner_tool': inner_pid})
                    self.assertFalse(json.loads(coord_receipt.read_text())['complete'])
                    sub_rec_path = root / 'sub-out/receipt.json'
                    if sub_rec_path.is_file():
                        self.assertFalse(json.loads(sub_rec_path.read_text())['complete'])
                finally:
                    if waiter_proc.poll() is None:
                        waiter_proc.kill()
                        waiter_proc.wait(timeout=2)
                    if coord_proc.poll() is None:
                        try: os.killpg(coord_proc.pid, signal.SIGKILL)
                        except ProcessLookupError: pass
                        coord_proc.wait(timeout=2)
                    for stream in (coord_proc.stdout, coord_proc.stderr):
                        if stream is not None:
                            stream.close()

    @unittest.skipUnless(os.name == 'posix', 'POSIX batch worker and prewarm flock handoff test')
    def test_batch_worker_prepare_direct_runtime_reaps_writer_before_flock_unlock_on_timeout_and_cancel(self):
        """Replicate runtime/mlf_system.h MLF_BUILD_SCOPE==getpgrp() + file redirection across prewarm & batch workers."""
        cases = [
            ('prewarm', 'timeout'),
            ('prewarm', 'sigterm'),
            ('prewarm', 'timeout-then-sigterm'),
            ('utf8_batch_worker', 'timeout'),
            ('utf8_batch_worker', 'sigterm'),
            ('candidate_batch_worker', 'timeout'),
            ('candidate_batch_worker', 'sigterm'),
            ('candidate_batch_worker', 'timeout-then-sigterm'),
        ]
        for worker_mod, trigger in cases:
            with self.subTest(worker=worker_mod, trigger=trigger), tempfile.TemporaryDirectory() as directory:
                root = Path(directory).resolve()
                cache = root / 'runtime-objects'
                cache.mkdir()
                source = root / 'runtime/mlf_runtime.c'
                source.parent.mkdir()
                source.write_bytes(b'#include "dep.h"\n')
                driver = root / 'clang'
                driver.write_bytes(b'driver')
                receipt = root / 'producer/receipt.json'
                tool = receipt.parent / 'bin/compiler-tests'
                tool.parent.mkdir(parents=True)
                ready_file = root / 'writer_pids.json'
                term_seen_file = root / 'timeout_term_seen.flag'
                waiter_blocked = root / 'waiter_blocked.flag'
                waiter_report = root / 'waiter_report.json'
                # Fake compiler-tests faithfully mirroring runtime/mlf_system.h:145-158,201-219:
                # only when MLF_BUILD_SCOPE == str(getpgrp()) does fake clang stay in the PGID;
                # otherwise it calls setpgid(0, 0) and detaches. Both streams redirect to files.
                # For timeout-then-sigterm, catch the first SIGTERM to emit a deterministic
                # synchronization event and stay alive until SIGKILL so the 2nd SIGTERM always lands.
                catch_term = (trigger == 'timeout-then-sigterm')
                tool.write_text(f'''#!{sys.executable}
import json, os, pathlib, signal, subprocess, sys, time
term_seen = [False]
if {catch_term!r}:
    def _on_term(_s, _f):
        term_seen[0] = True
    signal.signal(signal.SIGTERM, _on_term)
scope = os.environ.get('MLF_BUILD_SCOPE', '')
supervised = scope.isdigit() and int(scope) == os.getpgrp()
r_fd, w_fd = os.pipe()
clang_out = open({str(root / 'clang.stdout')!r}, 'wb')
clang_err = open({str(root / 'clang.stderr')!r}, 'wb')
clang_code = (
    'import os, signal, sys, time; '
    '(os.setpgid(0, 0) if sys.argv[2] == "detach" else None); '
    'signal.signal(signal.SIGTERM, signal.SIG_IGN); '
    'os.write(int(sys.argv[1]), b"R"); os.close(int(sys.argv[1])); time.sleep(60)'
)
clang = subprocess.Popen(
    [sys.executable, '-c', clang_code, str(w_fd), 'keep' if supervised else 'detach'],
    pass_fds=(w_fd,), stdout=clang_out, stderr=clang_err,
)
clang_out.close(); clang_err.close()
os.close(w_fd)
if os.read(r_fd, 1) != b'R':
    raise SystemExit(2)
os.close(r_fd)
tmp = pathlib.Path({str(ready_file)!r}).with_suffix('.tmp')
tmp.write_text(json.dumps({{'writer': os.getpid(), 'clang': clang.pid, 'supervised': supervised,
                            'writer_pgid': os.getpgrp(), 'clang_pgid': os.getpgid(clang.pid)}}))
os.replace(tmp, pathlib.Path({str(ready_file)!r}))
term_published = False
while True:
    if term_seen[0] and not term_published:
        tf = pathlib.Path({str(term_seen_file)!r})
        tt = tf.with_suffix('.tmp')
        tt.write_text('term')
        os.replace(tt, tf)
        term_published = True
    time.sleep(0.005)
''')
                tool.chmod(0o755)
                receipt.write_text(json.dumps({'outputs': {'compiler-tests': E.direct.identified(tool)}}))
                (root / 'receipt.json').write_text(json.dumps({'producer': E.direct.identified(receipt)}))

                timeout_val = 1.5 if trigger in ('timeout', 'timeout-then-sigterm') else 60.0
                driver_script = root / 'run_batch_holder.py'
                if worker_mod == 'prewarm':
                    driver_script.write_text(f'''import os, pathlib, sys
sys.path.insert(0, {str(E.HERE)!r})
import test_direct as direct
root = pathlib.Path({str(root)!r})
direct.ROOT = root
os.environ[direct.RUNTIME_SESSION] = str(root)
out = root / '.runtime-prewarm'
out.mkdir()
rec = {{'commands': []}}
r = direct.CommandRunner(root, out, rec, lambda: None)
argv = [{str(driver)!r}, '-O2', '-std=c11', '-I' + str(root / 'runtime'), '-c', str(root / 'runtime/mlf_runtime.c'), '-o', str(out / 'runtime.o')]
with r.signal_scope():
    direct.compile_runtime(r, pathlib.Path({str(receipt)!r}), 'prewarm-direct-runtime', argv, timeout={timeout_val})
''')
                else:
                    driver_script.write_text(f'''import os, pathlib, sys
sys.path.insert(0, {str(E.HERE)!r})
import test_direct as direct
import {worker_mod} as worker
root = pathlib.Path({str(root)!r})
direct.ROOT = root
os.environ[direct.RUNTIME_SESSION] = str(root)
out = root / 'holder-out'
out.mkdir()
def fake_suite_main(*, runner_factory, authenticate):
    rec = {{'commands': []}}
    r = runner_factory(root, out, rec, lambda: None)
    argv = [{str(driver)!r}, '-O2', '-std=c11', '-I' + str(root / 'runtime'), '-c', str(root / 'runtime/mlf_runtime.c'), '-o', str(out / 'runtime.o')]
    direct.compile_runtime(r, pathlib.Path({str(receipt)!r}), 'compile-runtime-O2', argv, timeout={timeout_val})
worker.suite.main = fake_suite_main
sys.argv = ['worker', '--build-receipt', {str(receipt)!r}, '--clang', {str(driver)!r}, '--output', str(out)]
worker.execute()
''')
                # Deterministic non-blocking flock contention handshake (no fixed sleep!).
                waiter_script = root / 'waiter.py'
                waiter_script.write_text(f'''import errno, fcntl, json, os, pathlib, subprocess, sys, time
ready = pathlib.Path({str(ready_file)!r})
deadline = time.monotonic() + 10.0
while not ready.is_file() and time.monotonic() < deadline:
    time.sleep(0.01)
pids = json.loads(ready.read_text())
lf = open({str(root / '.direct-runtime.lock')!r}, 'r+b')
try:
    contended = False
    try:
        fcntl.flock(lf, fcntl.LOCK_EX | fcntl.LOCK_NB)
    except OSError as exc:
        if exc.errno in (errno.EACCES, errno.EAGAIN, errno.EWOULDBLOCK):
            contended = True
        else:
            raise
    if contended:
        bf = pathlib.Path({str(waiter_blocked)!r})
        bt = bf.with_suffix('.tmp')
        bt.write_text('blocked')
        os.replace(bt, bf)
        fcntl.flock(lf, fcntl.LOCK_EX)
    else:
        bf = pathlib.Path({str(waiter_blocked)!r})
        bt = bf.with_suffix('.tmp')
        bt.write_text('uncontended')
        os.replace(bt, bf)
    tainted = os.path.lexists({str(root / '.direct-runtime.tainted')!r})
    states = {{}}
    for role in ('writer', 'clang'):
        pid = pids[role]
        if sys.platform == 'linux':
            proc_stat = pathlib.Path(f'/proc/{{pid}}/stat')
            try:
                raw = proc_stat.read_text()
                st = raw.rsplit(') ', 1)[1].split()[0]
                states[role] = 'zombie' if st == 'Z' else 'live:' + st
            except (FileNotFoundError, ProcessLookupError):
                states[role] = 'reaped'
        else:
            try:
                os.kill(pid, 0)
                ps_out = subprocess.run(['ps', '-o', 'state=', '-p', str(pid)], capture_output=True, text=True).stdout.strip()
                states[role] = 'zombie' if ps_out.startswith('Z') else ('reaped' if not ps_out else 'live:' + ps_out)
            except ProcessLookupError:
                states[role] = 'reaped'
    pathlib.Path({str(waiter_report)!r}).write_text(json.dumps({{
        'contended': contended, 'tainted': tainted, 'states': states, 'pids': pids,
    }}))
finally:
    try: fcntl.flock(lf, fcntl.LOCK_UN)
    finally: lf.close()
''')
                holder = subprocess.Popen([sys.executable, '-B', str(driver_script)],
                                          stdout=subprocess.PIPE, stderr=subprocess.PIPE, start_new_session=True)
                waiter = subprocess.Popen([sys.executable, '-B', str(waiter_script)])
                try:
                    deadline = time.monotonic() + 10.0
                    while not waiter_blocked.is_file() and time.monotonic() < deadline:
                        if holder.poll() is not None:
                            self.fail(f'holder exited early: {holder.stderr.read().decode(errors="replace")}')
                        time.sleep(0.01)
                    self.assertTrue(waiter_blocked.is_file(), 'waiter did not reach lock contention')
                    self.assertEqual(waiter_blocked.read_text(), 'blocked')
                    info = json.loads(ready_file.read_text())
                    self.assertTrue(info['supervised'], f'MLF_BUILD_SCOPE not bound to PGID: {info}')
                    self.assertEqual(info['writer_pgid'], info['clang_pgid'])
                    if trigger == 'sigterm':
                        os.kill(holder.pid, signal.SIGTERM)
                    elif trigger == 'timeout-then-sigterm':
                        # Synchronize deterministically on timeout's first SIGTERM reaching the writer;
                        # do NOT swallow ProcessLookupError when delivering the overlapping 2nd SIGTERM.
                        t_wait = time.monotonic() + 5.0
                        while not term_seen_file.is_file() and time.monotonic() < t_wait:
                            time.sleep(0.002)
                        self.assertTrue(term_seen_file.is_file(), 'timeout SIGTERM did not reach writer')
                        os.kill(holder.pid, signal.SIGTERM)
                    rc = holder.wait(timeout=5.0)
                    self.assertNotEqual(rc, 0)
                    self.assertEqual(waiter.wait(timeout=5.0), 0)
                    report = json.loads(waiter_report.read_text())
                    self.assertTrue(report['contended'])
                    self.assertFalse(report['tainted'], f'clean ECHILD handoff should clear taint: {report}')
                    if sys.platform == 'linux':
                        self.assertEqual(report['states'], {'writer': 'reaped', 'clang': 'reaped'},
                                         f'Linux subreaper must reap writer+clang before flock unlock: {report}')
                    else:
                        self.assertEqual(report['states']['writer'], 'reaped', f'writer not reaped: {report}')
                        self.assertNotRegex(report['states']['clang'], r'^live:', f'clang still live at unlock: {report}')
                        self._assert_pids_gone({'writer': info['writer'], 'clang': info['clang']})
                finally:
                    for p in (waiter, holder):
                        if p.poll() is None:
                            try: os.killpg(p.pid, signal.SIGKILL)
                            except ProcessLookupError: p.kill()
                            p.wait(timeout=2)
                    for s in (holder.stdout, holder.stderr):
                        if s is not None:
                            s.close()

    @unittest.skipUnless(os.name == 'posix', 'POSIX timeout-then-cancel grace shortening test')
    def test_ordinary_command_timeout_cleanup_shortens_grace_on_cancel(self):
        """For an ordinary command (timeout_grace=0.5s > cancel_grace=0.05s), overlapping cancel shortens grace."""
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory).resolve()
            out = root / 'out'
            out.mkdir()
            term_flag = root / 'term_seen.flag'
            runner = E.direct.CommandRunner(root, out, {'commands': []}, lambda: None)
            child_script = (
                "import pathlib, signal, sys, time\n"
                "def _on_term(_s, _f):\n"
                f"    pathlib.Path({str(term_flag)!r}).write_text('seen')\n"
                "signal.signal(signal.SIGTERM, _on_term)\n"
                "while True: time.sleep(1)\n"
            )
            term_at = [0.0]

            def cancel_when_term_arrives():
                deadline = time.monotonic() + 5.0
                while not term_flag.is_file() and time.monotonic() < deadline:
                    time.sleep(0.005)
                if term_flag.is_file():
                    term_at[0] = time.monotonic()
                    runner.cancel_all(signal.SIGTERM)

            t = threading.Thread(target=cancel_when_term_arrives, daemon=True)
            t.start()
            with self.assertRaisesRegex(RuntimeError, 'exceeded'):
                runner.run('shorten-grace', [sys.executable, '-c', child_script], timeout=0.25)
            finished_at = time.monotonic()
            t.join(timeout=2.0)
            self.assertTrue(term_flag.is_file(), 'timeout SIGTERM did not reach child')
            self.assertGreater(term_at[0], 0.0)
            # Without shortening, timeout_grace is 0.50s; with cancel_grace=0.05s, cleanup must finish well under 0.35s.
            self.assertLess(finished_at - term_at[0], 0.35,
                            f'cleanup took {finished_at - term_at[0]:.3f}s after cancel; expected < 0.35s (< 0.50s timeout_grace)')

    @unittest.skipUnless(os.name == 'posix', 'POSIX compile_runtime fail-closed taint tests')
    def test_compile_runtime_post_popen_init_error_after_writer_ready_taints_cache_and_rejects_waiter(self):
        """Init OSError occurring AFTER writer+clang are ready and waiter is blocked must leave cache tainted."""
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory).resolve()
            cache = root / 'runtime-objects'
            cache.mkdir()
            source = root / 'runtime/mlf_runtime.c'
            source.parent.mkdir()
            source.write_bytes(b'#include "dep.h"\n')
            driver = root / 'clang'
            driver.write_bytes(b'driver')
            receipt = root / 'producer/receipt.json'
            tool = receipt.parent / 'bin/compiler-tests'
            tool.parent.mkdir(parents=True)
            ready_file = root / 'writer_pids.json'
            waiter_blocked = root / 'waiter_blocked.flag'
            waiter_result = root / 'waiter_result.json'
            tool.write_text(f'''#!{sys.executable}
import json, os, pathlib, signal, subprocess, sys, time
r_fd, w_fd = os.pipe()
clang_out = open({str(root / 'clang.stdout')!r}, 'wb')
clang_err = open({str(root / 'clang.stderr')!r}, 'wb')
clang_code = (
    'import os, signal, sys, time; '
    'signal.signal(signal.SIGTERM, signal.SIG_IGN); '
    'os.write(int(sys.argv[1]), b"R"); os.close(int(sys.argv[1])); time.sleep(60)'
)
clang = subprocess.Popen([sys.executable, '-c', clang_code, str(w_fd)],
                         pass_fds=(w_fd,), stdout=clang_out, stderr=clang_err)
clang_out.close(); clang_err.close()
os.close(w_fd)
if os.read(r_fd, 1) != b'R':
    raise SystemExit(2)
os.close(r_fd)
tmp = pathlib.Path({str(ready_file)!r}).with_suffix('.tmp')
tmp.write_text(json.dumps({{'writer': os.getpid(), 'clang': clang.pid}}))
os.replace(tmp, pathlib.Path({str(ready_file)!r}))
time.sleep(60)
''')
            tool.chmod(0o755)
            receipt.write_text(json.dumps({'outputs': {'compiler-tests': E.direct.identified(tool)}}))
            (root / 'receipt.json').write_text(json.dumps({'producer': E.direct.identified(receipt)}))

            holder_script = root / 'holder.py'
            holder_script.write_text(f'''import os, pathlib, sys, time
sys.path.insert(0, {str(E.HERE)!r})
import test_direct as direct
root = pathlib.Path({str(root)!r})
direct.ROOT = root
os.environ[direct.RUNTIME_SESSION] = str(root)
out = root / 'holder-out'
out.mkdir()
ready = pathlib.Path({str(ready_file)!r})
blocked = pathlib.Path({str(waiter_blocked)!r})
class DelayedFailingWatcher:
    def __init__(self, pid):
        deadline = time.monotonic() + 10.0
        while (not ready.is_file() or not blocked.is_file()) and time.monotonic() < deadline:
            time.sleep(0.01)
        raise OSError('delayed post-Popen watcher error after writer ready')
direct._LeaderWatcher = DelayedFailingWatcher
rec = {{'commands': []}}
r = direct.CommandRunner(root, out, rec, lambda: None)
argv = [{str(driver)!r}, '-O2', '-std=c11', '-I' + str(root / 'runtime'), '-c', str(root / 'runtime/mlf_runtime.c'), '-o', str(out / 'runtime.o')]
direct.compile_runtime(r, pathlib.Path({str(receipt)!r}), 'compile-runtime', argv, timeout=30)
''')
            # Second process waits on flock (proving contention with LOCK_NB), then calls real compile_runtime().
            waiter_script = root / 'waiter.py'
            waiter_script.write_text(f'''import errno, fcntl, json, os, pathlib, sys, time
sys.path.insert(0, {str(E.HERE)!r})
import test_direct as direct
root = pathlib.Path({str(root)!r})
direct.ROOT = root
os.environ[direct.RUNTIME_SESSION] = str(root)
ready = pathlib.Path({str(ready_file)!r})
deadline = time.monotonic() + 10.0
while not ready.is_file() and time.monotonic() < deadline:
    time.sleep(0.01)
lf = open({str(root / '.direct-runtime.lock')!r}, 'r+b')
try:
    contended = False
    try:
        fcntl.flock(lf, fcntl.LOCK_EX | fcntl.LOCK_NB)
    except OSError as exc:
        if exc.errno in (errno.EACCES, errno.EAGAIN, errno.EWOULDBLOCK):
            contended = True
        else:
            raise
    if contended:
        pathlib.Path({str(waiter_blocked)!r}).write_text('blocked')
finally:
    lf.close()
out = root / 'waiter-out'
out.mkdir()
rec = {{'commands': []}}
r = direct.CommandRunner(root, out, rec, lambda: None)
argv = [{str(driver)!r}, '-O2', '-std=c11', '-I' + str(root / 'runtime'), '-c', str(root / 'runtime/mlf_runtime.c'), '-o', str(out / 'runtime.o')]
error_msg = None
try:
    direct.compile_runtime(r, pathlib.Path({str(receipt)!r}), 'compile-runtime', argv, timeout=30)
except BaseException as exc:
    error_msg = str(exc)
pathlib.Path({str(waiter_result)!r}).write_text(json.dumps({{
    'contended': contended, 'error': error_msg, 'commands_run': len(rec['commands']),
}}))
''')
            holder = subprocess.Popen([sys.executable, '-B', str(holder_script)],
                                      stdout=subprocess.PIPE, stderr=subprocess.PIPE, start_new_session=True)
            waiter = subprocess.Popen([sys.executable, '-B', str(waiter_script)])
            try:
                self.assertNotEqual(holder.wait(timeout=15.0), 0)
                self.assertEqual(waiter.wait(timeout=10.0), 0)
                res = json.loads(waiter_result.read_text())
                self.assertTrue(res['contended'])
                self.assertIn('tainted', res['error'] or '')
                self.assertEqual(res['commands_run'], 0, 'waiter must fail closed without spawning compiler-tests')
                self.assertTrue((root / '.direct-runtime.tainted').is_file(), 'taint marker must remain on disk')
            finally:
                if ready_file.is_file():
                    for pid in json.loads(ready_file.read_text()).values():
                        try: os.kill(pid, signal.SIGKILL)
                        except ProcessLookupError: pass
                for p in (waiter, holder):
                    if p.poll() is None:
                        try: os.killpg(p.pid, signal.SIGKILL)
                        except ProcessLookupError: p.kill()
                        p.wait(timeout=2)
                for s in (holder.stdout, holder.stderr):
                    if s is not None:
                        s.close()

    @unittest.skipUnless(os.name == 'posix', 'POSIX unconfirmed ECHILD fail-closed taint test')
    def test_compile_runtime_unconfirmed_echild_or_killed_launcher_taints_cache_and_rejects_waiter(self):
        """If launcher cannot confirm ECHILD (killed before token or /proc failure), cache stays tainted & waiter fails closed."""
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory).resolve()
            cache = root / 'runtime-objects'
            cache.mkdir()
            source = root / 'runtime/mlf_runtime.c'
            source.parent.mkdir()
            source.write_bytes(b'#include "dep.h"\n')
            driver = root / 'clang'
            driver.write_bytes(b'driver')
            receipt = root / 'producer/receipt.json'
            tool = receipt.parent / 'bin/compiler-tests'
            tool.parent.mkdir(parents=True)
            tool.write_text(f'#!{sys.executable}\nimport time; time.sleep(60)\n')
            tool.chmod(0o755)
            receipt.write_text(json.dumps({'outputs': {'compiler-tests': E.direct.identified(tool)}}))
            (root / 'receipt.json').write_text(json.dumps({'producer': E.direct.identified(receipt)}))

            out1 = root / 'suite-1'
            out1.mkdir()
            r1 = E.direct.CommandRunner(root, out1, {'commands': []}, lambda: None)
            argv1 = [str(driver), '-O2', '-std=c11', '-I' + str(root / 'runtime'),
                     '-c', str(source), '-o', str(out1 / 'runtime.o')]

            # Case 1: Launcher / cleanup exits without issuing reaped_token (e.g. killed past outer grace or /proc failure).
            with mock.patch.dict(os.environ, {E.direct.RUNTIME_SESSION: str(root)}), \
                 mock.patch.object(E.direct, 'ROOT', root), \
                 mock.patch.object(E.direct, '_write_reaped_token', side_effect=lambda *a, **kw: None), \
                 mock.patch.object(E.direct, '_LINUX_RUNTIME_SCOPE_EXEC', 'import signal, time; signal.signal(signal.SIGTERM, signal.SIG_IGN); time.sleep(60)'):
                with self.assertRaises(RuntimeError):
                    E.direct.compile_runtime(r1, receipt, 'compile-1', argv1, timeout=0.3)
            self.assertTrue((root / '.direct-runtime.tainted').is_file())

            # Subsequent waiter calling compile_runtime MUST fail closed without spawning compiler-tests.
            out2 = root / 'suite-2'
            out2.mkdir()
            r2 = E.direct.CommandRunner(root, out2, {'commands': []}, lambda: None)
            argv2 = [str(driver), '-O2', '-std=c11', '-I' + str(root / 'runtime'),
                     '-c', str(source), '-o', str(out2 / 'runtime.o')]
            with mock.patch.dict(os.environ, {E.direct.RUNTIME_SESSION: str(root)}), \
                 mock.patch.object(E.direct, 'ROOT', root):
                with self.assertRaisesRegex(RuntimeError, 'tainted'):
                    E.direct.compile_runtime(r2, receipt, 'compile-2', argv2, timeout=10)
            self.assertEqual(r2.receipt['commands'], [])
            self.assertTrue((root / '.direct-runtime.tainted').is_file())

            # Case 2 (Linux): Verify _LINUX_RUNTIME_SCOPE_EXEC refuses to exit 0 or write token on /proc error even when W exits 0.
            if sys.platform == 'linux':
                token = root / 'proc-err.token'
                broken_launcher = E.direct._LINUX_RUNTIME_SCOPE_EXEC.replace(
                    "f'/proc/self/task/{os.getpid()}/children'",
                    "'/nonexistent/proc/children'",
                )
                child_leaves_orphan = (
                    'import subprocess, sys; '
                    'subprocess.Popen([sys.executable, "-c", "import time; time.sleep(0.5)"]); '
                    'raise SystemExit(0)'
                )
                env = dict(os.environ, _MLF_RUNTIME_ATTEMPT_ID='abc123', _MLF_RUNTIME_REAPED_TOKEN=str(token))
                proc = subprocess.run(
                    [sys.executable, '-B', '-c', broken_launcher, sys.executable, '-c', child_leaves_orphan],
                    env=env, capture_output=True, timeout=10,
                )
                self.assertEqual(proc.returncode, 125)
                self.assertFalse(token.exists())

    def test_main_linux_prewarms_runtime_cache_before_parallel_pool(self):
        with tempfile.TemporaryDirectory() as directory:
            tmp = Path(directory).resolve()
            bins = tmp / 'bin'
            bins.mkdir()
            build_receipt = tmp / 'producer-receipt.json'
            build_receipt.write_text('{"complete": true}\n')
            fake_cc = tmp / 'cc'
            fake_cc.write_text('#!/bin/sh\nexit 0\n')
            fake_cc.chmod(0o755)
            for name in ('build-receipts', 'async-task', 'async-task-processes',
                         'async-task-wait-graph', 'async-process', 'async-process-panic',
                         'shared-frontend', 'compiler-tests'):
                (bins / name).write_text('bin\n')
            out = tmp / 'out-prewarm'
            order: list[str] = []

            class FakeRunner(E.direct.CommandRunner):
                def run(self, name, command, *, overrides=None, status=0, expected=None,
                        timeout=180, stdin=None, expected_stderr=b'', cleanup_on_exit=True):
                    if name == 'query-json':
                        order.append('pool:query-json')
                    entry = {'name': name, 'argv': list(map(str, command)), 'state': 'passed',
                             'exit_code': status, 'stdout_sha256': '0' * 64, 'stderr_sha256': '0' * 64}
                    self.record_command(entry)
                    stderr = b'async-scope-panic\n' if name == 'async-process-panic' else expected_stderr
                    return subprocess.CompletedProcess(command, status, expected or b'', stderr)

            def spy_compile_runtime(runner, producer, name, command, *, timeout):
                order.append('prewarm:' + name)

            argv = ['run_direct.py', '--bin-dir', str(bins), '--build-receipt', str(build_receipt),
                    '--output', str(out), '--cc', str(fake_cc), '--clang', str(fake_cc), '--jobs', '4']
            with mock.patch.object(sys, 'argv', argv), \
                 mock.patch.object(E.direct.sys, 'platform', 'linux'), \
                 mock.patch.object(E.direct, 'compile_runtime', side_effect=spy_compile_runtime), \
                 mock.patch.object(E.direct, 'authenticate_build',
                                   return_value={'producer_host': 'GHC', 'optimization': '2'}):
                E.direct.main(runner_factory=FakeRunner, frontend_groups=None, runtime_service=True, jobs=4)
            self.assertEqual(order, ['prewarm:prewarm-direct-runtime', 'pool:query-json'])
            receipt = json.loads((out / 'receipt.json').read_text())
            self.assertTrue(receipt['complete'])
            self.assertEqual(len(receipt['commands']), 21)
            self.assertNotIn('prewarm-direct-runtime', [c['name'] for c in receipt['commands']])

    def test_query_json_saves_receipt_atomically_without_truncating_prior_json(self):
        """Production test_query_json.py must write receipt.json via temp + replace (never in-place truncate)."""
        import test_query_json
        with tempfile.TemporaryDirectory() as directory:
            tmp = Path(directory).resolve()
            build = tmp / 'build'
            (build / 'bin').mkdir(parents=True)
            receipt = build / 'receipt.json'
            receipt.write_text('{}')
            out = tmp / 'out'
            orig_write_text = Path.write_text
            write_targets = []
            injected = [False]

            def hooked_write(self_path, data, *a, **kw):
                if self_path.parent == out:
                    write_targets.append(self_path.name)
                    # Simulate a mid-write crash on the 2nd save (after initial receipt.json exists).
                    if len(write_targets) == 2 and not injected[0]:
                        injected[0] = True
                        raise OSError('injected mid-write interruption')
                return orig_write_text(self_path, data, *a, **kw)

            argv = ['test_query_json.py', '--build-receipt', str(receipt),
                    '--output', str(out), '--clang', 'clang']
            with mock.patch.object(sys, 'argv', argv), \
                 mock.patch.object(Path, 'write_text', hooked_write), \
                 mock.patch.object(test_query_json, 'authenticate_build',
                                   side_effect=RuntimeError('stop after initial save')):
                with self.assertRaises(OSError):
                    test_query_json.main()
            self.assertTrue(injected[0], 'expected 2nd save to trigger mid-write injection')
            self.assertEqual(write_targets, ['receipt.json.new', 'receipt.json.new'])
            # Prior valid receipt.json must remain intact and parseable (never 0-byte) and temp cleaned up.
            parsed = json.loads((out / 'receipt.json').read_text())
            self.assertFalse(parsed['complete'])
            self.assertFalse((out / 'receipt.json.new').exists())

    def test_linux_subreaper_token_write_avoids_fsync_and_preserves_fail_closed_contract(self):
        """Verify ephemeral IPC reaped token avoids fsync stalls while preserving atomic os.replace."""
        import ast
        tree = ast.parse(E.direct._LINUX_RUNTIME_SCOPE_EXEC)
        attrs = {node.attr for node in ast.walk(tree) if isinstance(node, ast.Attribute)}
        names = {node.id for node in ast.walk(tree) if isinstance(node, ast.Name)}
        self.assertNotIn('fsync', attrs | names)
        self.assertIn('replace', attrs)
        with tempfile.TemporaryDirectory() as directory:
            token = Path(directory) / '.reaped-token'
            with mock.patch('os.fsync', side_effect=AssertionError('reaped token must not call os.fsync')):
                E.direct._write_reaped_token(token, 'attempt123')
            self.assertTrue(E.direct._has_valid_reaped_token(token, 'attempt123'))
            self.assertFalse(token.with_suffix('.tmp').exists())

    def test_write_reaped_token_short_write_zero_progress_and_replace_cleanup(self):
        """_write_reaped_token must handle short writes, reject zero-progress, and clean .tmp on failure."""
        orig_write = os.write
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            # 1. Short write (3 bytes per os.write) completes cleanly.
            token_ok = root / 'ok.token'
            write_calls = [0]

            def short_write(fd, data):
                write_calls[0] += 1
                return orig_write(fd, bytes(data)[:3])

            with mock.patch('os.write', side_effect=short_write):
                E.direct._write_reaped_token(token_ok, 'attempt_short_write')
            self.assertGreater(write_calls[0], 3)
            self.assertTrue(E.direct._has_valid_reaped_token(token_ok, 'attempt_short_write'))
            self.assertFalse(token_ok.with_suffix('.tmp').exists())

            # 2. Zero-progress os.write returning 0 raises OSError and unlinks .tmp.
            token_zero = root / 'zero.token'
            with mock.patch('os.write', return_value=0):
                with self.assertRaisesRegex(OSError, 'zero-progress'):
                    E.direct._write_reaped_token(token_zero, 'attempt_zero')
            self.assertFalse(token_zero.exists())
            self.assertFalse(token_zero.with_suffix('.tmp').exists())

            # 3. Partial write followed by OSError unlinks .tmp and leaves no token.
            token_part = root / 'part.token'
            part_calls = [0]

            def partial_then_fail(fd, data):
                part_calls[0] += 1
                if part_calls[0] == 1:
                    return orig_write(fd, bytes(data)[:4])
                raise OSError('injected partial write failure')

            with mock.patch('os.write', side_effect=partial_then_fail):
                with self.assertRaisesRegex(OSError, 'injected partial write failure'):
                    E.direct._write_reaped_token(token_part, 'attempt_partial')
            self.assertFalse(token_part.exists())
            self.assertFalse(token_part.with_suffix('.tmp').exists())

            # 4. os.replace failure after full write unlinks .tmp and leaves no token.
            token_rep = root / 'rep.token'
            with mock.patch('os.replace', side_effect=OSError('injected replace failure')):
                with self.assertRaisesRegex(OSError, 'injected replace failure'):
                    E.direct._write_reaped_token(token_rep, 'attempt_replace')
            self.assertFalse(token_rep.exists())
            self.assertFalse(token_rep.with_suffix('.tmp').exists())

    def test_linux_runtime_scope_exec_real_inline_token_write_faults(self):
        """Exercise the exact _LINUX_RUNTIME_SCOPE_EXEC inline write loop under short/zero/partial/replace faults."""
        if sys.platform != 'linux':
            return
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory).resolve()
            cases = [
                ('short', 0, True),
                ('zero', 125, False),
                ('partial-err', 125, False),
                ('replace-err', 125, False),
            ]
            for mode, expected_rc, expect_token in cases:
                with self.subTest(mode=mode):
                    token = root / f'{mode}.token'
                    harness = root / f'harness_{mode}.py'
                    harness.write_text(f'''import os, sys
mode = {mode!r}
orig_write = os.write
orig_replace = os.replace
calls = [0]
def patched_write(fd, data):
    calls[0] += 1
    if mode == 'short':
        return orig_write(fd, bytes(data)[:3])
    if mode == 'zero':
        return 0
    if mode == 'partial-err':
        if calls[0] == 1:
            return orig_write(fd, bytes(data)[:4])
        raise OSError('injected inline partial write failure')
    return orig_write(fd, data)
def patched_replace(src, dst):
    if mode == 'replace-err':
        raise OSError('injected inline replace failure')
    return orig_replace(src, dst)
os.write = patched_write
os.replace = patched_replace
sys.argv = ['inline', sys.executable, '-B', '-c', 'raise SystemExit(0)']
exec({E.direct._LINUX_RUNTIME_SCOPE_EXEC!r}, {{'__name__': '__main__'}})
''')
                    env = dict(os.environ, _MLF_RUNTIME_ATTEMPT_ID=f'inline_{mode}_id',
                               _MLF_RUNTIME_REAPED_TOKEN=str(token))
                    proc = subprocess.run([sys.executable, '-B', str(harness)], env=env,
                                          capture_output=True, timeout=10)
                    self.assertEqual(proc.returncode, expected_rc, proc.stderr.decode(errors='replace'))
                    self.assertFalse(token.with_suffix('.tmp').exists(), f'{mode} leaked .tmp file')
                    if expect_token:
                        self.assertTrue(E.direct._has_valid_reaped_token(token, f'inline_{mode}_id'))
                    else:
                        self.assertFalse(token.exists(), f'{mode} must not publish token')

    def test_crc_process_supervisor_nested_batch_worker_cancel_reaps_before_unlock(self):
        """Real crc_process_supervisor.py cancel must give batch worker time to reap writer+clang & clear taint."""
        import crc_process_supervisor as sup
        self.assertGreater(sup.TERM_ESCALATION_SECONDS, 0.35,
                           'supervisor TERM escalation must exceed test_direct Linux subreaper grace (0.35s)')
        if sys.platform != 'linux':
            return
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory).resolve()
            cache = root / 'runtime-objects'
            cache.mkdir()
            source = root / 'runtime/mlf_runtime.c'
            source.parent.mkdir()
            source.write_bytes(b'#include "dep.h"\n')
            driver = root / 'clang'
            driver.write_bytes(b'driver')
            receipt = root / 'producer/receipt.json'
            tool = receipt.parent / 'bin/compiler-tests'
            tool.parent.mkdir(parents=True)
            ready_file = root / 'writer_pids.json'
            waiter_blocked = root / 'waiter_blocked.flag'
            waiter_report = root / 'waiter_report.json'
            sup_receipt = root / 'supervisor-receipt.json'
            tool.write_text(f'''#!{sys.executable}
import json, os, pathlib, signal, subprocess, sys, time
scope = os.environ.get('MLF_BUILD_SCOPE', '')
supervised = scope.isdigit() and int(scope) == os.getpgrp()
r_fd, w_fd = os.pipe()
clang_out = open({str(root / 'clang.stdout')!r}, 'wb')
clang_err = open({str(root / 'clang.stderr')!r}, 'wb')
clang_code = (
    'import os, signal, sys, time; '
    '(os.setpgid(0, 0) if sys.argv[2] == "detach" else None); '
    'signal.signal(signal.SIGTERM, signal.SIG_IGN); '
    'os.write(int(sys.argv[1]), b"R"); os.close(int(sys.argv[1])); time.sleep(60)'
)
clang = subprocess.Popen(
    [sys.executable, '-c', clang_code, str(w_fd), 'keep' if supervised else 'detach'],
    pass_fds=(w_fd,), stdout=clang_out, stderr=clang_err,
)
clang_out.close(); clang_err.close()
os.close(w_fd)
if os.read(r_fd, 1) != b'R':
    raise SystemExit(2)
os.close(r_fd)
tmp = pathlib.Path({str(ready_file)!r}).with_suffix('.tmp')
tmp.write_text(json.dumps({{'writer': os.getpid(), 'clang': clang.pid, 'supervised': supervised}}))
os.replace(tmp, pathlib.Path({str(ready_file)!r}))
while True:
    time.sleep(1)
''')
            tool.chmod(0o755)
            receipt.write_text(json.dumps({'outputs': {'compiler-tests': E.direct.identified(tool)}}))
            (root / 'receipt.json').write_text(json.dumps({'producer': E.direct.identified(receipt)}))

            worker_script = root / 'supervised_worker.py'
            worker_script.write_text(f'''import os, pathlib, sys
sys.path.insert(0, {str(E.HERE)!r})
import test_direct as direct
import utf8_batch_worker as worker
root = pathlib.Path({str(root)!r})
direct.ROOT = root
os.environ[direct.RUNTIME_SESSION] = str(root)
out = root / 'holder-out'
out.mkdir()
def fake_suite_main(*, runner_factory, authenticate):
    rec = {{'commands': []}}
    r = runner_factory(root, out, rec, lambda: None)
    argv = [{str(driver)!r}, '-O2', '-std=c11', '-I' + str(root / 'runtime'), '-c', str(root / 'runtime/mlf_runtime.c'), '-o', str(out / 'runtime.o')]
    direct.compile_runtime(r, pathlib.Path({str(receipt)!r}), 'compile-runtime-O2', argv, timeout=60.0)
worker.suite.main = fake_suite_main
sys.argv = ['worker', '--build-receipt', {str(receipt)!r}, '--clang', {str(driver)!r}, '--output', str(out)]
worker.execute()
''')
            waiter_script = root / 'waiter.py'
            waiter_script.write_text(f'''import errno, fcntl, json, os, pathlib, time
ready = pathlib.Path({str(ready_file)!r})
deadline = time.monotonic() + 10.0
while not ready.is_file() and time.monotonic() < deadline:
    time.sleep(0.01)
pids = json.loads(ready.read_text())
lf = open({str(root / '.direct-runtime.lock')!r}, 'r+b')
try:
    contended = False
    try:
        fcntl.flock(lf, fcntl.LOCK_EX | fcntl.LOCK_NB)
    except OSError as exc:
        if exc.errno in (errno.EACCES, errno.EAGAIN, errno.EWOULDBLOCK):
            contended = True
        else:
            raise
    bf = pathlib.Path({str(waiter_blocked)!r})
    bt = bf.with_suffix('.tmp')
    bt.write_text('blocked' if contended else 'uncontended')
    os.replace(bt, bf)
    if contended:
        fcntl.flock(lf, fcntl.LOCK_EX)
    tainted = os.path.lexists({str(root / '.direct-runtime.tainted')!r})
    states = {{}}
    for role in ('writer', 'clang'):
        pid = pids[role]
        try:
            raw = pathlib.Path(f'/proc/{{pid}}/stat').read_text()
            st = raw.rsplit(') ', 1)[1].split()[0]
            states[role] = 'zombie' if st == 'Z' else 'live:' + st
        except (FileNotFoundError, ProcessLookupError):
            states[role] = 'reaped'
    pathlib.Path({str(waiter_report)!r}).write_text(json.dumps({{
        'contended': contended, 'tainted': tainted, 'states': states, 'pids': pids,
    }}))
finally:
    try: fcntl.flock(lf, fcntl.LOCK_UN)
    finally: lf.close()
''')
            supervisor = subprocess.Popen(
                [
                    sys.executable, '-B', str(E.HERE / 'crc_process_supervisor.py'),
                    '--receipt', str(sup_receipt), '--work-seconds', '30', '--cleanup-seconds', '5',
                    sys.executable, '-B', str(worker_script),
                ],
                stdout=subprocess.PIPE, stderr=subprocess.PIPE, start_new_session=True,
            )
            waiter = subprocess.Popen([sys.executable, '-B', str(waiter_script)])
            try:
                deadline = time.monotonic() + 10.0
                while not waiter_blocked.is_file() and time.monotonic() < deadline:
                    if supervisor.poll() is not None:
                        self.fail(f'supervisor exited early: {supervisor.stderr.read().decode(errors="replace")}')
                    time.sleep(0.01)
                self.assertTrue(waiter_blocked.is_file(), 'waiter did not reach lock contention')
                self.assertEqual(waiter_blocked.read_text(), 'blocked')
                os.kill(supervisor.pid, signal.SIGTERM)
                rc = supervisor.wait(timeout=10.0)
                self.assertNotEqual(rc, 0)
                self.assertEqual(waiter.wait(timeout=5.0), 0)
                sup_data = json.loads(sup_receipt.read_text())
                self.assertTrue(sup_data['cleanup_complete'], sup_data)
                self.assertEqual(sup_data['survivors'], [], sup_data)
                self.assertEqual(sup_data['reason'], 'cancelled', sup_data)
                report = json.loads(waiter_report.read_text())
                self.assertTrue(report['contended'], report)
                self.assertFalse(report['tainted'], f'real supervisor cancel should allow clean ECHILD handoff: {report}')
                self.assertEqual(report['states'], {'writer': 'reaped', 'clang': 'reaped'}, report)
            finally:
                for p in (waiter, supervisor):
                    if p.poll() is None:
                        try: os.killpg(p.pid, signal.SIGKILL)
                        except ProcessLookupError: p.kill()
                        p.wait(timeout=2)
                for s in (supervisor.stdout, supervisor.stderr):
                    if s is not None:
                        s.close()


if __name__ == '__main__':
    unittest.main()
