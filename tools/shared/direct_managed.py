#!/usr/bin/env python3
"""Run expensive direct suites with one bounded, owned-process-tree supervisor."""
import hashlib
import json
import os
from pathlib import Path
import signal
import subprocess
import sys
import threading
import time
from dataclasses import dataclass
import test_direct as direct
HERE=Path(__file__).resolve().parent
@dataclass(frozen=True)
class Suite:
    name: str
    script: str
    worker: str | None = None
    work: float = 600
    cleanup: float = 10
    margin: float = 15

    @property
    def outer(self):
        return self.work + self.cleanup + self.margin

    @property
    def cancel_grace(self):
        return self.cleanup + self.margin


SUITES = {
    'bulk-crc': Suite('bulk-crc', 'test_crc32.py', work=1800),
    'utf8-length': Suite('utf8-length', 'test_utf8_length.py', 'utf8_batch_worker.py'),
    'candidate-selection': Suite('candidate-selection', 'test_candidate_selection.py', 'candidate_batch_worker.py'),
}

# All remaining Python sub-suites also spawn nested CommandRunner sessions
# (GHC, Clang, prepare-direct-runtime). On Linux, run them under the same
# PR_SET_CHILD_SUBREAPER supervisor so process-tree cleanup does not depend on
# an intermediate Python process surviving cancellation.
SUBSUITE_SCRIPTS = {
    'ordered-map': 'test_ordered_map.py',
    'query-json': 'test_query_json.py',
    'byte-array-copy': 'test_byte_array_copy.py',
    'byte-array-equal': 'test_byte_array_equal.py',
    'parser-satisfy': 'test_parser_satisfy.py',
    'metadata-receipt': 'test_metadata_receipt.py',
}


def snapshot(suite):
    if suite.worker == 'candidate_batch_worker.py':
        import candidate_batch_worker
        return candidate_batch_worker.snapshot()[1]
    if suite.worker == 'utf8_batch_worker.py':
        import utf8_batch_worker
        return utf8_batch_worker.snapshot()[1]
    names = ('test_direct.py', 'test_crc32.py', 'direct_managed.py',
             'crc_process_supervisor.py', 'default_stdlib.py',
             'fixtures/ByteArrayCRC32.hs')
    return {name: direct.sha(HERE / name) for name in names}


def require_pidfd():
    if sys.platform != 'linux' or not hasattr(os, 'pidfd_open') or not hasattr(signal, 'pidfd_send_signal'):
        raise RuntimeError('Linux pidfd support required before supervisor spawn')
    fd = os.pidfd_open(os.getpid())
    os.close(fd)


def require(ok,message):
    if not ok: raise RuntimeError(message)
def validate_route(runner,suite,argv,overrides,status,expected,timeout):
    require(len(argv)==9 and argv[:4]==[sys.executable,'-B',str(HERE/suite.script),'--build-receipt'] and
            argv[5]=='--clang' and argv[7:]==['--output',str(runner.output/suite.name)] and
            type(timeout)is int and timeout==600 and not overrides and type(status)is int and status==0 and expected is None and runner.root==direct.ROOT,
            'unexpected '+suite.name+' invocation')
    producer=runner.receipt.get('producer',{})
    # The receipt records the producer path and its digest; an inputs map was
    # never written, so authenticate the file the command actually receives.
    require(bool(producer.get('path')) and bool(producer.get('sha256')) and
            Path(argv[4]).resolve()==Path(producer['path']).resolve() and
            direct.sha(Path(argv[4]))==producer['sha256'],'producer is not the authenticated instance')

def validate_terminal(status,guard,worker,stderr,*,worker_argv,pins,producer_path,producer_sha,work,cleanup):
    require(type(status)is int and status==0 and stderr==b'' and type(guard)is dict and
            guard.get('phase')=='terminal' and guard.get('reason')=='target exited' and
            guard.get('complete')is True and guard.get('cleanup_complete')is True and
            type(guard.get('target_exit_code'))is int and guard['target_exit_code']==0 and
            guard.get('survivors')==[] and guard.get('signals')==[] and guard.get('cancel_signals')==[] and
            'error' not in guard and 'cleanup_error' not in guard and (worker is None or type(worker)is dict and worker.get('complete')is True),
            'complete suite and owned-tree terminal evidence required')
    require(guard.get('command')==worker_argv and type(guard.get('command'))is list and
            type(guard.get('work_seconds'))in (int,float) and guard['work_seconds']==work and
            type(guard.get('cleanup_seconds'))in (int,float) and guard['cleanup_seconds']==cleanup,
            'exact executed worker command and budgets required')
    root=guard.get('root_pid')
    require(type(root)is int and root>0 and type(guard.get('reaped'))is list and
            len(guard['reaped'])==1 and type(guard['reaped'][0])is dict and
            type(guard['reaped'][0].get('pid'))is int and guard['reaped'][0]['pid']==root and
            type(guard['reaped'][0].get('status'))is int and guard['reaped'][0]['status']==0,
            'one actually reaped worker identity required')
    if worker is not None:
        require(worker.get('input_pins')==pins and type(worker.get('input_pins'))is dict and
                worker.get('producer_receipt_path')==producer_path and
                worker.get('producer_receipt_sha256')==producer_sha,
                'worker source and authenticated producer receipt binding required')

def fresh_destinations(output, suite):
    guard=output/(suite.name+'-supervisor.json')
    receipt=(output/(suite.name+'-batch-worker.json') if suite.worker
             else output/suite.name/'receipt.json')
    paths=(output/suite.name, guard, receipt, guard.with_suffix('.tmp'), receipt.with_suffix('.tmp'),
           output/(suite.name+'.stdout'), output/(suite.name+'.stderr'))
    for path in paths:
        require(not os.path.lexists(path),'fresh suite destination required: '+str(path))
    return guard,receipt

def _run_supervised(
    runner,
    *,
    name: str,
    argv: list[str],
    worker_argv: list[str],
    guard: Path,
    worker_receipt: Path | None,
    work_seconds: float,
    cleanup_seconds: float,
    outer_seconds: float,
    cancel_grace: float,
    entry: dict,
    on_success,
):
    """Shared pidfd + Linux subreaper supervision lifecycle for managed suites and sub-suites."""
    actual = [sys.executable, '-B', str(HERE / 'crc_process_supervisor.py'), '--receipt', str(guard),
              '--work-seconds', str(work_seconds), '--cleanup-seconds', str(cleanup_seconds),
              *worker_argv]
    entry['execution_argv'] = actual
    if hasattr(runner, 'record_command'):
        runner.record_command(entry)
    else:
        runner.receipt['commands'].append(entry)
        runner.save()
    cancel_event = getattr(runner, 'cancel_event', None)
    process = None; fd = None; fd_box = [None]; fd_lock = threading.Lock(); term_sent = [False]
    stdout = stderr = b''; old = {}; hook = None; started = time.monotonic()
    cpu_before = direct.child_cpu_sample()
    on_main = threading.current_thread() is threading.main_thread()
    outer_signals = bool(getattr(runner, 'signal_scope_active', False))
    install_local_signals = on_main and not outer_signals

    def _update(**fields):
        if hasattr(runner, 'update_entry'):
            runner.update_entry(entry, **fields)
        else:
            entry.update(fields)

    def cancel(sig, _frame):
        raise KeyboardInterrupt(name + ' cancelled: ' + str(sig))

    try:
        if install_local_signals:
            for sig in (signal.SIGINT, signal.SIGTERM):
                old[sig] = signal.signal(sig, cancel)
            mask = signal.pthread_sigmask(signal.SIG_BLOCK, {signal.SIGINT, signal.SIGTERM})
        else:
            mask = None
        try:
            if hasattr(runner, 'poll_pending_signal'):
                sig = runner.poll_pending_signal()
                if sig is not None:
                    raise KeyboardInterrupt(name + ' cancelled: ' + str(sig))
            if cancel_event is not None and cancel_event.is_set():
                raise direct._SuiteCancelled(name)
            process = subprocess.Popen(actual, cwd=runner.root, stdout=subprocess.PIPE,
                                       stderr=subprocess.PIPE, start_new_session=True)
            fd = os.pidfd_open(process.pid)
            with fd_lock:
                fd_box[0] = fd
        finally:
            if mask is not None:
                signal.pthread_sigmask(signal.SIG_SETMASK, mask)
        if not install_local_signals and hasattr(runner, 'register_cancel_hook'):
            def _cancel_managed(_sig):
                with fd_lock:
                    target_fd = fd_box[0]
                    if target_fd is None or term_sent[0]:
                        return
                    term_sent[0] = True
                    try:
                        signal.pidfd_send_signal(target_fd, signal.SIGTERM)
                    except (ProcessLookupError, OSError):
                        pass
            hook = runner.register_cancel_hook(_cancel_managed)
        if install_local_signals:
            stdout, stderr = process.communicate(timeout=outer_seconds)
        else:
            deadline = started + outer_seconds
            while True:
                if hasattr(runner, 'poll_pending_signal'):
                    sig = runner.poll_pending_signal()
                    if sig is not None:
                        raise KeyboardInterrupt(name + ' cancelled: ' + str(sig))
                if cancel_event is not None and cancel_event.is_set():
                    raise direct._SuiteCancelled(name)
                remaining = deadline - time.monotonic()
                if remaining <= 0:
                    raise subprocess.TimeoutExpired(actual, outer_seconds)
                try:
                    stdout, stderr = process.communicate(timeout=min(0.05, remaining))
                    break
                except subprocess.TimeoutExpired:
                    continue
        if cancel_event is not None and cancel_event.is_set() and process.returncode != 0:
            raise direct._SuiteCancelled(name)
        require(type(process.returncode) is int and process.returncode == 0,
                name + ' supervisor failed; see its receipt')
        on_success(process.returncode, stdout, stderr, _update)
        _update(state='passed')
        return subprocess.CompletedProcess(argv, process.returncode, stdout, stderr)
    except BaseException as error:
        _update(state='failed', error=repr(error))
        if process is not None and process.returncode is None:
            previous = {}
            try:
                if install_local_signals:
                    for sig in (signal.SIGINT, signal.SIGTERM):
                        previous[sig] = signal.signal(sig, lambda *_: None)
                if fd is None:
                    fd = os.pidfd_open(process.pid)
                    with fd_lock:
                        fd_box[0] = fd
                with fd_lock:
                    if not term_sent[0]:
                        term_sent[0] = True
                        try:
                            signal.pidfd_send_signal(fd, signal.SIGTERM)
                        except ProcessLookupError:
                            pass
                try:
                    stdout, stderr = process.communicate(timeout=cancel_grace)
                except subprocess.TimeoutExpired as capture:
                    _update(cleanup_unverified='supervisor cancel grace expired; forced kill cannot contain descendants')
                    try:
                        signal.pidfd_send_signal(fd, signal.SIGKILL)
                    except ProcessLookupError:
                        pass
                    try:
                        stdout, stderr = process.communicate(timeout=2)
                    except subprocess.TimeoutExpired:
                        stdout, stderr = capture.stdout or b'', capture.stderr or b''
                        if process.stdout is not None:
                            process.stdout.close()
                        if process.stderr is not None:
                            process.stderr.close()
                        try:
                            process.wait(timeout=2)
                        except subprocess.TimeoutExpired:
                            _update(leader_reap_unverified=True)
            finally:
                for sig, handler in previous.items():
                    signal.signal(sig, handler)
        raise
    finally:
        if hasattr(runner, 'unregister_cancel_hook'):
            runner.unregister_cancel_hook(hook)
        try:
            _update(exit_code=None if process is None else process.returncode)
            try:
                loaded = {}
                files = [('supervisor', guard)]
                if worker_receipt is not None:
                    files.append(('worker', worker_receipt))
                for label, path in files:
                    if path.is_file():
                        loaded[label] = json.loads(path.read_text())
                for label, raw in [('stdout', stdout), ('stderr', stderr)]:
                    path = runner.output / (name + '.' + label)
                    path.write_bytes(raw)
                    loaded[label + '_sha256'] = hashlib.sha256(raw).hexdigest()
                _update(**loaded)
            except BaseException as error:
                _update(state='failed', evidence_error=repr(error))
                raise
            finally:
                _update(seconds=time.monotonic() - started,
                        child_cpu=direct.child_cpu_interval(cpu_before, direct.child_cpu_sample()))
                if hasattr(runner, 'save_locked'):
                    runner.save_locked()
                else:
                    runner.save()
        finally:
            try:
                with fd_lock:
                    to_close = fd_box[0]
                    fd_box[0] = None
                if to_close is not None:
                    os.close(to_close)
            finally:
                for sig, handler in old.items():
                    signal.signal(sig, handler)


def managed(runner, suite, pins, argv):
    cancel_event = getattr(runner, 'cancel_event', None)
    if cancel_event is not None and cancel_event.is_set():
        raise direct._SuiteCancelled(suite.name)
    guard, worker_receipt = fresh_destinations(runner.output, suite)
    require_pidfd()
    require(snapshot(suite) == pins, 'suite inputs changed during execution')
    worker_argv = [sys.executable, '-B', str(HERE / (suite.worker or suite.script)), *argv[3:]]
    entry = dict(name=suite.name, argv=argv, cwd=str(runner.root), started=time.time(),
                 environment_overrides={}, input_pins=pins, state='running',
                 original_timeout_seconds=600, work_seconds=suite.work,
                 cleanup_seconds=suite.cleanup, timeout_seconds=suite.outer,
                 scope='real suite commands and explicit batch projections; supervisor owns descendant cleanup')

    def _validate(returncode, _stdout, stderr, update):
        guard_data = json.loads(guard.read_text())
        worker_data = json.loads(worker_receipt.read_text())
        update(supervisor=guard_data, worker=worker_data)
        validate_terminal(returncode, guard_data, worker_data if suite.worker else None, stderr,
                          worker_argv=worker_argv, pins=pins, producer_path=argv[4],
                          producer_sha=runner.receipt['producer']['sha256'], work=suite.work, cleanup=suite.cleanup)
        if not suite.worker:
            require(worker_data.get('complete') is True and
                    worker_data.get('producer_sha256') == runner.receipt['producer']['sha256'],
                    'complete CRC suite and producer binding required')
        require(snapshot(suite) == pins, 'suite source drift')
        require(direct.sha(Path(argv[4])) == runner.receipt['producer']['sha256'], 'producer receipt drift')

    return _run_supervised(
        runner, name=suite.name, argv=argv, worker_argv=worker_argv,
        guard=guard, worker_receipt=worker_receipt,
        work_seconds=suite.work, cleanup_seconds=suite.cleanup,
        outer_seconds=suite.outer, cancel_grace=suite.cancel_grace,
        entry=entry, on_success=_validate,
    )


def managed_subsuite(runner, name, argv, timeout):
    """Run a non-batch Python sub-suite under Linux crc_process_supervisor for tree ownership."""
    cancel_event = getattr(runner, 'cancel_event', None)
    if hasattr(runner, 'poll_pending_signal'):
        sig = runner.poll_pending_signal()
        if sig is not None:
            raise KeyboardInterrupt(name + ' cancelled: ' + str(sig))
    if cancel_event is not None and cancel_event.is_set():
        raise direct._SuiteCancelled(name)
    guard = runner.output / (name + '-supervisor.json')
    for path in (guard, guard.with_suffix('.tmp'), runner.output / (name + '.stdout'), runner.output / (name + '.stderr')):
        require(not os.path.lexists(path), 'fresh subsuite destination required: ' + str(path))
    require_pidfd()
    cleanup_seconds = 10
    margin_seconds = 15
    outer_seconds = timeout + cleanup_seconds + margin_seconds
    cancel_grace = cleanup_seconds + margin_seconds
    entry = dict(name=name, argv=argv, cwd=str(runner.root), started=time.time(),
                 environment_overrides={}, state='running',
                 original_timeout_seconds=timeout, work_seconds=timeout,
                 cleanup_seconds=cleanup_seconds, timeout_seconds=outer_seconds,
                 scope='subsuite under Linux subreaper; supervisor owns nested descendant cleanup')

    def _validate(returncode, _stdout, stderr, update):
        guard_data = json.loads(guard.read_text())
        update(supervisor=guard_data)
        validate_terminal(returncode, guard_data, None, stderr,
                          worker_argv=argv, pins=None, producer_path=None,
                          producer_sha=None, work=timeout, cleanup=cleanup_seconds)

    return _run_supervised(
        runner, name=name, argv=argv, worker_argv=argv,
        guard=guard, worker_receipt=None,
        work_seconds=timeout, cleanup_seconds=cleanup_seconds,
        outer_seconds=outer_seconds, cancel_grace=cancel_grace,
        entry=entry, on_success=_validate,
    )


class ManagedRunner(direct.CommandRunner):
    """Ordinary runner extension; no frozen loaders or successor composition."""
    def run(self,name,command,*,overrides=None,status=0,expected=None,timeout=180,expected_stderr=b'',cleanup_on_exit=True):
        suite=SUITES.get(name)
        if suite is not None:
            if expected_stderr:
                raise ValueError('managed suites require empty stderr')
            argv=list(map(str,command))
            validate_route(self,suite,argv,overrides,status,expected,timeout)
            return managed(self,suite,snapshot(suite),argv)
        sub_script=SUBSUITE_SCRIPTS.get(name)
        if (sub_script is not None and sys.platform=='linux' and not overrides
                and type(status) is int and status==0 and expected is None and not expected_stderr):
            argv=list(map(str,command))
            if len(argv)>=3 and argv[:2]==[sys.executable,'-B'] and Path(argv[2]).name==sub_script:
                return managed_subsuite(self,name,argv,timeout)
        kwargs=dict(overrides=overrides,status=status,expected=expected,timeout=timeout,expected_stderr=expected_stderr)
        if not cleanup_on_exit:
            kwargs['cleanup_on_exit']=False
        return super().run(name,command,**kwargs)
