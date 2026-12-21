#!/usr/bin/env python3
"""Local Linux/macOS process and pin transport for the A1 experimental reproduction.

No compiler implementation, source transformation or relaxed producer validator.
"""
from __future__ import annotations
import fcntl
import hashlib
import json
import os
from pathlib import Path
import platform
import resource
import select
import signal
import subprocess
import sys
import threading
import time
import types


def require(value, message):
    if not value:
        raise RuntimeError(message)


def sha(path):
    with Path(path).open('rb') as stream:
        return hashlib.file_digest(stream, 'sha256').hexdigest()


def load(path):
    def unique(pairs):
        out = {}
        for key, value in pairs:
            require(key not in out, 'duplicate JSON key: ' + key)
            out[key] = value
        return out
    return json.loads(Path(path).read_text(), object_pairs_hook=unique)


def save(path, value):
    path = Path(path)
    temporary = path.with_name(path.name + '.tmp')
    temporary.write_text(json.dumps(value, indent=2, sort_keys=True) + '\n')
    temporary.replace(path)


def env():
    result = {**os.environ, 'GHC_ENVIRONMENT': '-', 'GHCRTS': '', 'LC_ALL': 'C.UTF-8',
              'OMP_NUM_THREADS': '1', 'OPENBLAS_NUM_THREADS': '1', 'MAKEFLAGS': '-j1',
              'PYTHONDONTWRITEBYTECODE': '1'}
    for key in list(result):
        if key.startswith('MLF_DIAGNOSTIC_'):
            del result[key]
    return result


def regular(path):
    path = Path(path)
    require(not path.is_symlink() and path.is_file(), 'regular file required: ' + str(path))
    return path.resolve()


def below(root, relative, directory=False):
    root = Path(root).resolve()
    relative = Path(relative)
    require(not relative.is_absolute() and '..' not in relative.parts, 'unsafe relative path')
    path = root / relative
    require(not path.is_symlink(), 'fixture symlink forbidden: ' + str(path))
    resolved = path.resolve(strict=True)
    require(resolved.is_relative_to(root), 'fixture escaped root')
    require(resolved.is_dir() if directory else resolved.is_file(), 'missing fixture: ' + str(path))
    return resolved


def check_pins(pins):
    for path, digest in pins.items():
        require(sha(regular(path)) == digest, 'immutable input changed: ' + str(path))


def file_pins(root):
    return {str(regular(path)): sha(path) for path in sorted(Path(root).rglob('*')) if path.is_file()}


def module(path, name):
    path = regular(path)
    result = types.ModuleType(name)
    result.__file__ = str(path)
    exec(compile(path.read_bytes(), str(path), 'exec'), result.__dict__)
    return result


def authenticate(producer, source):
    producer, source = Path(producer).resolve(), Path(source).resolve()
    direct = module(source / 'tools/shared/test_direct.py', 'unaltered_direct_authentication')
    record = direct.authenticate_build(producer / 'receipt.json', producer / 'bin', root=source)
    require(record['optimization'] == '2' and '-O2' in record['flags'], 'ordinary O2 producer required')
    require(record['ghc']['version'] == '9.14.1', 'GHC 9.14.1 required')
    return record


def host():
    if sys.platform == 'darwin':
        return {'platform': platform.platform(), 'machine': platform.machine(),
                'node': platform.node(), 'affinity': 'not exposed by macOS',
                'cpu': subprocess.check_output(['sysctl', '-n', 'machdep.cpu.brand_string'], text=True).strip(),
                'logical_cpus': os.cpu_count(), 'python': sys.version, 'os_cache_flush': False,
                'qualification': 'macOS experimental; sampled RSS, no hard address-space limit'}
    require(sys.platform == 'linux', 'The unchanged official producer supports Linux only. '
            'On a Mac use a user-provided Linux VM/container with GHC 9.14.1, or stop and report '
            'that no supported environment is available. Native macOS qualification is NOT supplied.')
    return {'platform': platform.platform(), 'machine': platform.machine(),
            'node': platform.node(), 'affinity': sorted(os.sched_getaffinity(0)),
            'cpuinfo': Path('/proc/cpuinfo').read_text(),
            'meminfo': Path('/proc/meminfo').read_text(),
            'cgroup': Path('/proc/self/cgroup').read_text(),
            'python': sys.version, 'os_cache_flush': False}


def memory_available():
    if sys.platform == 'darwin':
        output = subprocess.check_output(['/usr/bin/vm_stat'], text=True)
        import re
        page = int(re.search(r'page size of (\d+) bytes', output).group(1))
        fields = {key: int(value) for key, value in re.findall(r'^Pages ([^:]+):\s*(\d+)\.', output, re.M)}
        require(all(key in fields for key in ('free', 'inactive', 'speculative')), 'vm_stat memory fields missing')
        # Approximation, not Linux MemAvailable: inactive includes reclaimable and anonymous pages.
        return page * sum(fields[key] for key in ('free', 'inactive', 'speculative'))
    for line in Path('/proc/meminfo').read_text().splitlines():
        if line.startswith('MemAvailable:'):
            return int(line.split()[1]) * 1024
    raise RuntimeError('MemAvailable is unavailable')


def process_group(group):
    rows = []
    if sys.platform == 'darwin':
        output = subprocess.check_output(['/bin/ps', '-axo', 'pid=,pgid=,state=,rss='], text=True)
        for line in output.splitlines():
            parts = line.split()
            require(len(parts) == 4, 'invalid ps process row')
            pid, pgid = map(int, parts[:2])
            if pgid != group:
                # Darwin ps reports a kernel pointer in sess, often as zero.
                # getsid also finds workers that created their own process group.
                try:
                    if os.getsid(pid) != group:
                        continue
                except (ProcessLookupError, PermissionError):
                    continue
            rows.append({'pid': pid, 'state': parts[2], 'rss': int(parts[3]) * 1024})
        return rows
    for entry in Path('/proc').iterdir():
        if not entry.name.isdigit():
            continue
        try:
            fields = (entry / 'stat').read_text().split(') ', 1)[1].split()
            # stat fields: state=3, ppid=4, pgrp=5, session=6, rss=24.
            if int(fields[2]) == group or int(fields[3]) == group:
                rows.append({'pid': int(entry.name), 'state': fields[0],
                             'rss': int(fields[21]) * os.sysconf('SC_PAGE_SIZE')})
        except (FileNotFoundError, ProcessLookupError, PermissionError, IndexError):
            continue
    return rows


def live_group_members(group, members, *, settle_exit=False):
    def snapshot():
        return [row for row in members(group) if not row['state'].startswith('Z')]

    live = snapshot()
    if settle_exit and sys.platform == 'darwin':
        # After exit starts, Darwin ps can briefly report "?E" with zero RSS.
        # Keep the row live until an independent inventory confirms it is gone
        # or a zombie. A stopped, runnable or persistently exiting member still
        # requires cleanup. Resource sampling never takes this grace period.
        for _ in range(3):
            if not live or not all(row['state'].startswith('?') and 'E' in row['state'][1:]
                                   and row.get('rss') == 0 for row in live):
                break
            time.sleep(0.05)
            live = snapshot()
    return live


def kill_darwin_session(session, members):
    group_denial, member_denial = None, None
    # Popen creates a session whose leader also leads the original group.
    # If that leader is gone, clean up by verified session membership instead.
    try:
        leader_enrolled = os.getsid(session) == session
    except ProcessLookupError:
        leader_enrolled = False
    except PermissionError as error:
        leader_enrolled, member_denial = False, error
    if leader_enrolled:
        try:
            os.killpg(session, signal.SIGKILL)
        except ProcessLookupError:
            pass
        except PermissionError as error:
            group_denial = error

    # A successful killpg (or a vanished PGID) says nothing about other groups
    # in the same session. Revalidate every PID rather than signaling a stale
    # ps row, and attempt all enrolled workers before reporting any denial.
    live = live_group_members(session, members, settle_exit=True)
    for row in live:
        pid = row['pid']
        try:
            if os.getsid(pid) == session:
                os.kill(pid, signal.SIGKILL)
        except ProcessLookupError:
            continue
        except PermissionError as error:
            if member_denial is None:
                member_denial = error
    # Darwin can report EPERM as its last members exit. Only a fresh empty
    # (or zombie-only) live inventory permits ignoring that group denial.
    if group_denial is not None and live:
        raise group_denial
    if member_denial is not None:
        raise member_denial


def kill_group(group, *, members=None):
    """Stop this group and, on Darwin, the rest of its enrolled session."""
    members = process_group if members is None else members
    if sys.platform == 'darwin':
        return kill_darwin_session(group, members)
    try:
        os.killpg(group, signal.SIGKILL)
    except ProcessLookupError:
        return
    except PermissionError:
        live = live_group_members(group, members, settle_exit=True)
        # A real denial is a supervision failure, even if individual signals are
        # permitted. Stop the remaining members where possible before reporting it.
        for row in live:
            pid = row['pid']
            try:
                if os.getpgid(pid) == group or os.getsid(pid) == group:
                    os.kill(pid, signal.SIGKILL)
            except (ProcessLookupError, PermissionError):
                continue
        raise


def tree_bytes(root):
    total = 0
    for path in Path(root).rglob('*'):
        try:
            if path.is_file():
                total += path.stat().st_size
        except FileNotFoundError:
            pass
    return total


class SerialLock:
    def __init__(self, work):
        self.path = Path(work) / '.reproduction.lock'
    def __enter__(self):
        self.path.parent.mkdir(parents=True, exist_ok=True)
        self.stream = self.path.open('a+')
        try:
            fcntl.flock(self.stream, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            self.stream.close()
            raise RuntimeError('another reproduction owns this work directory')
        return self
    def __exit__(self, *unused):
        fcntl.flock(self.stream, fcntl.LOCK_UN)
        self.stream.close()


def _wait_exit_without_reap(pid):
    if hasattr(os, 'waitid'):
        try:
            os.waitid(os.P_PID, pid, os.WEXITED | os.WNOWAIT)
        except ChildProcessError:
            return
        return
    kq = select.kqueue()
    try:
        ev = select.kevent(pid, filter=select.KQ_FILTER_PROC,
                           flags=select.KQ_EV_ADD, fflags=select.KQ_NOTE_EXIT)
        try:
            kq.control([ev], 0, 0)
        except ProcessLookupError:
            return
        while True:
            if kq.control(None, 1):
                return
    finally:
        kq.close()


def _wait_exit_bounded(pid, timeout):
    deadline = time.monotonic() + timeout
    if hasattr(os, 'waitid'):
        while True:
            try:
                if os.waitid(os.P_PID, pid, os.WEXITED | os.WNOHANG | os.WNOWAIT) is not None:
                    return True
            except ChildProcessError:
                return True
            if time.monotonic() >= deadline:
                return False
            time.sleep(0.01)
    kq = select.kqueue()
    try:
        ev = select.kevent(pid, filter=select.KQ_FILTER_PROC,
                           flags=select.KQ_EV_ADD, fflags=select.KQ_NOTE_EXIT)
        try:
            kq.control([ev], 0, 0)
        except ProcessLookupError:
            return True
        while True:
            remaining = deadline - time.monotonic()
            if remaining <= 0:
                return False
            if kq.control(None, 1, min(remaining, 0.05)):
                return True
    finally:
        kq.close()


class Runner:
    """Serial child launch with platform resource guards and exact-child wait4 usage.

    Compiler wall is measured immediately before Popen through wait4 completion;
    file copying, authentication, snapshots and semantic postchecks are excluded.
    The process-group guard is not a sandbox for deliberately escaped processes.
    """
    def __init__(self, work, limits):
        self.work, self.limits = Path(work), limits

    def run(self, argv, cwd, output, expected_exit=0, timed=False, *, env_overrides=None):
        output = Path(output)
        require(not output.exists(), 'fresh command output required: ' + str(output))
        output.mkdir(parents=True)
        argv = [str(value) for value in argv]
        limit = self.limits
        require(memory_available() >= limit['host_available_floor_bytes'], 'host memory floor before launch')
        require(__import__('shutil').disk_usage(self.work).free >= limit['disk_free_floor_bytes'], 'disk floor before launch')
        child_env = env()
        reported_env = {key: child_env[key] for key in (
            'GHC_ENVIRONMENT', 'GHCRTS', 'LC_ALL', 'OMP_NUM_THREADS', 'OPENBLAS_NUM_THREADS', 'MAKEFLAGS')}
        if env_overrides:
            child_env.update(env_overrides)
            reported_env.update(env_overrides)
        record = {'complete': False, 'argv': argv, 'cwd': str(Path(cwd).resolve()),
                  'timed_target_leg': timed, 'limits': limit, 'environment': reported_env,
                  'boundary': 'Popen launch through exact-child wait4 completion; setup/copy/auth/postchecks excluded',
                  'started_utc': time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime())}
        receipt = output / 'command.json'
        if sys.platform == 'darwin':
            record['resource_qualification'] = {'address_space_limit': 'not enforced: user accepted sampled RSS protection',
                'process_group_rss': 'ps RSS sampled every 100 ms; short peaks may be missed',
                'host_available': 'vm_stat free + inactive + speculative estimate; not Linux MemAvailable'}
        save(receipt, record)
        done, exited_at, waited, errors = threading.Event(), [], [], []
        def limits():
            maximum = limit['address_space_per_process_bytes']
            if sys.platform != 'darwin':
                resource.setrlimit(resource.RLIMIT_AS, (maximum, maximum))
        with (output / 'stdout').open('wb') as stdout, (output / 'stderr').open('wb') as stderr:
            begin = time.perf_counter_ns()
            reason, peak, next_disk = None, 0, time.monotonic()
            process = None
            thread = None
            thread_started = False
            try:
                process = subprocess.Popen(argv, cwd=cwd, env=child_env, stdin=subprocess.DEVNULL,
                                           stdout=stdout, stderr=stderr, start_new_session=True, preexec_fn=limits)
                # Background thread observes exit WITHOUT reaping (WNOWAIT/kqueue) so the
                # leader zombie keeps pinning PID/PGID until all cleanup finishes before wait4.
                def wait():
                    try:
                        _wait_exit_without_reap(process.pid)
                        exited_at.append(time.perf_counter_ns())
                    except BaseException as error:
                        errors.append(error)
                    finally:
                        done.set()
                thread = threading.Thread(target=wait, daemon=True)
                thread.start()
                thread_started = True
                while not done.wait(0.1):
                    rows = process_group(process.pid)
                    peak = max(peak, sum(row['rss'] for row in rows))
                    if peak > limit['process_tree_rss_bytes']:
                        reason = 'process-tree RSS limit'
                    elif memory_available() < limit['host_available_floor_bytes']:
                        reason = 'host available-memory floor'
                    elif (time.perf_counter_ns() - begin) / 1e9 > limit['wall_seconds']:
                        reason = 'wall limit'
                    if time.monotonic() >= next_disk:
                        next_disk = time.monotonic() + 2
                        if __import__('shutil').disk_usage(self.work).free < limit['disk_free_floor_bytes']:
                            reason = 'disk free floor'
                        elif tree_bytes(self.work) > limit['max_work_bytes']:
                            reason = 'work-directory size limit'
                    if reason:
                        break
            except BaseException as error:
                errors.append(error)
            finally:
                if process is None:
                    record['child_reaped'] = False
                    if errors:
                        record['supervision_errors'] = [repr(error) for error in errors]
                    record['complete'] = False
                    save(receipt, record)
                else:
                    # Single-owner lifecycle: all kill_group / live_group_members calls
                    # happen strictly BEFORE the sole os.wait4 reap point below.
                    record.update(pid=process.pid, process_group=process.pid, reason=reason,
                                  sampled_process_tree_peak_rss_bytes=peak)
                    def stop_worker_group():
                        try:
                            kill_group(process.pid)
                        except Exception as error:
                            errors.append(error)
                    if not thread_started:
                        try:
                            save(receipt, record)
                        except OSError as error:
                            errors.append(error)
                        finally:
                            stop_worker_group()
                        reaped_ready = _wait_exit_bounded(process.pid, 5.0)
                        if not reaped_ready:
                            errors.append(RuntimeError('worker did not exit within five seconds of cleanup'))
                    else:
                        if reason or errors:
                            # Preserve the observed guard before attempting termination.
                            try:
                                save(receipt, record)
                            except OSError as error:
                                errors.append(error)
                            finally:
                                stop_worker_group()
                        # A genuine permission failure must not wedge the recorder on
                        # join(). The daemon observer can finish if the child exits later.
                        reaped_ready = done.wait(5)
                        if not reaped_ready:
                            errors.append(RuntimeError('worker did not exit within five seconds of cleanup'))
                    try:
                        survivors = live_group_members(process.pid, process_group, settle_exit=True)
                        record['terminal_live_descendants'] = survivors
                        if survivors:
                            record['reason'] = reason or 'live descendants after leader completion'
                            stop_worker_group()
                            deadline = time.monotonic() + 5
                            while survivors and time.monotonic() < deadline:
                                survivors = live_group_members(process.pid, process_group)
                                if survivors:
                                    time.sleep(0.05)
                            record['remaining_live_after_cleanup'] = survivors
                            if survivors:
                                errors.append(RuntimeError('live group members remain after cleanup'))
                    except Exception as error:
                        errors.append(error)
                        # A failed inventory cannot establish that every child exited.
                        stop_worker_group()
                    can_reap = reaped_ready or (thread_started and done.wait(0))
                    if thread_started and can_reap:
                        thread.join()
                    if can_reap:
                        try:
                            _, status, usage = os.wait4(process.pid, 0)
                            end_ns = exited_at[0] if exited_at else time.perf_counter_ns()
                            waited.append((status, usage, end_ns))
                        except BaseException as error:
                            errors.append(error)
                    if waited:
                        status, usage, end = waited[0]
                        process.returncode = os.waitstatus_to_exitcode(status)
                        record.update(exit_code=process.returncode, wall_seconds=(end-begin)/1e9,
                                      child_user_seconds=usage.ru_utime, child_system_seconds=usage.ru_stime,
                                      max_individual_child_rss_bytes=usage.ru_maxrss if sys.platform == 'darwin' else usage.ru_maxrss*1024,
                                      voluntary_context_switches=usage.ru_nvcsw,
                                      involuntary_context_switches=usage.ru_nivcsw)
                    record['child_reaped'] = bool(waited)
                    if errors:
                        record['supervision_errors'] = [repr(error) for error in errors]
                    record['complete'] = bool(waited and not errors and not record['reason'] and process.returncode == expected_exit)
                    save(receipt, record)
        record['logs'] = {str(output/name): sha(output/name) for name in ['stdout','stderr']}
        save(receipt, record)
        if errors:
            raise errors[0]
        require(record['complete'], 'command failed/guarded: ' + str(receipt))
        return record
