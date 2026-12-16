#!/usr/bin/env python3
"""Run authenticated direct suites with bounded descendant cleanup."""
from concurrent.futures import FIRST_EXCEPTION, ThreadPoolExecutor, wait
import os
import signal
import subprocess
import sys
import time

import test_direct
from direct_managed import ManagedRunner

sys.path.insert(0, str(test_direct.ROOT / 'tools'))
from developer.process import wait_for_group

# Bound the final wait after SIGKILL separately from the shared work budget.
FRONTEND_REAP_TIMEOUT = 5


def frontend_groups(runner, binary, timeout):
    """Run disjoint parts as one case with one deadline and one receipt writer."""
    name = 'shared-frontend-frontend'
    parts = [{'name': part, 'argv': [str(binary), '--frontend-' + part]}
             for part, _ in test_direct.FRONTEND_PARTS]
    entry = dict(name=name, parts=parts, cwd=str(runner.root), started=time.time(),
                 timeout_seconds=timeout, state='running')
    runner.receipt['commands'].append(entry)
    runner.save()
    cancelled = []
    previous = {}
    started = time.monotonic()
    cpu = test_direct.child_cpu_sample()

    def cancel(signum, frame):
        cancelled.append(signum)

    def run_part(part, expected):
        out = runner.output / (name + '-' + part['name'] + '.stdout')
        err = out.with_suffix('.stderr')
        start = time.monotonic()
        with out.open('xb') as stdout, err.open('xb') as stderr:
            child = subprocess.Popen(part['argv'], cwd=runner.root, start_new_session=True,
                                     stdout=stdout, stderr=stderr)
            try:
                status = wait_for_group(child, cancelled, cancellation_grace=0,
                                        reap_timeout=FRONTEND_REAP_TIMEOUT)
            except subprocess.TimeoutExpired as error:
                part.update(seconds=time.monotonic() - start, pid=child.pid, reap_confirmed=False)
                raise RuntimeError(f"could not confirm reaping {part['name']} frontend checks") from error
        part.update(seconds=time.monotonic() - start, exit_code=status,
                    stdout_sha256=test_direct.sha(out), stderr_sha256=test_direct.sha(err))
        marker = ('completed ' + part['argv'][1] + '\n').encode()
        actual = out.read_bytes()
        if status or err.stat().st_size or actual != expected + marker:
            raise RuntimeError(f"{part['name']} frontend checks failed; see {out} and {err}")
        return actual[:-len(marker)]

    def execute():
        with ThreadPoolExecutor(max_workers=len(parts)) as pool:
            try:
                tasks = [pool.submit(run_part, part, expected)
                         for part, (_, expected) in zip(parts, test_direct.FRONTEND_PARTS)]
                done, pending = wait(tasks, timeout=max(0, timeout - (time.monotonic() - started)),
                                     return_when=FIRST_EXCEPTION)
                if cancelled:
                    raise KeyboardInterrupt('frontend checks cancelled')
                for task in done:
                    task.result()
                if pending or time.monotonic() - started > timeout:
                    entry['timed_out'] = True
                    raise RuntimeError(f'{name} exceeded {timeout} seconds')
                return b''.join(task.result() for task in tasks)
            except BaseException:
                # Workers use the same owned-session cleanup as the test adapter.
                # Stop siblings before joining them on failure or cancellation.
                cancelled.append(signal.SIGTERM)
                raise

    try:
        try:
            for sig in (signal.SIGINT, signal.SIGTERM):
                previous[sig] = signal.signal(sig, cancel)
            output = execute()
        finally:
            for sig, handler in previous.items():
                signal.signal(sig, handler)
        if cancelled:
            raise KeyboardInterrupt('frontend checks cancelled')
        stdout = runner.output / (name + '.stdout')
        stderr = runner.output / (name + '.stderr')
        stdout.write_bytes(output)
        stderr.write_bytes(b'')
        entry.update(state='passed', exit_code=0, stdout_sha256=test_direct.sha(stdout),
                     stderr_sha256=test_direct.sha(stderr))
    except BaseException as error:
        entry.update(state='failed', error=repr(error))
        raise
    finally:
        entry['seconds'] = time.monotonic() - started
        entry['child_cpu'] = test_direct.child_cpu_interval(cpu, test_direct.child_cpu_sample())
        runner.save()


def main():
    if os.environ.get('MLF_TEST_EXACT'):
        import direct_candidate_focus
        direct_candidate_focus.run(test_direct, direct_candidate_focus.selected_label(),
                                   runner_factory=ManagedRunner)
    else:
        try:
            cores = len(os.sched_getaffinity(0)) if hasattr(os, 'sched_getaffinity') else os.cpu_count()
        except OSError:
            cores = 1
        groups = frontend_groups if (cores or 1) >= len(test_direct.FRONTEND_PARTS) else None
        test_direct.main(runner_factory=ManagedRunner, frontend_groups=groups, runtime_service=True)


if __name__ == '__main__':
    main()
