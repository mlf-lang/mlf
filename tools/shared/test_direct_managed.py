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
            self.runner.receipt['commands'].append(result)
            self.assertEqual(E.direct.command_diagnostics(command, E.direct.RUNTIME_PROGRESS), ([], b''))
            warning = E.direct.RUNTIME_PROGRESS + b'warning\n'
            self.assertEqual(E.direct.command_diagnostics(command, warning), ([], warning))

        self.runner.run.side_effect = prepare
        E.direct.compile_runtime(self.runner, self.receipt, 'compile', self.argv, timeout=120)
        self.assertEqual((self.out / 'runtime.o').read_bytes(), b'runtime')
        self.assertIs(self.runner.receipt['runtime_objects'][0]['cached'], False)
        with self.assertRaises(ValueError):
            E.direct.compile_runtime(self.runner, self.receipt, 'compile', self.argv, timeout=120)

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
            with mock.patch.object(os, 'sched_getaffinity', side_effect=OSError, create=True):
                run_direct.main()
            self.assertIsNone(call.call_args.kwargs['frontend_groups'])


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


if __name__ == '__main__':
    unittest.main()
