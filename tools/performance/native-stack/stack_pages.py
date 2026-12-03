#!/usr/bin/env python3
"""Measure touched pages of the initial Linux x86-64 thread stack, up to exit.

Run: python3 stack_pages.py RECEIPT.json PROGRAM [ARG ...]
The executable and its standard streams are unchanged. Only exec, exit, and
signal delivery stop it. No polling, breakpoints, stack painting or injected
calls. Normal compiler/runtime workloads only: the initial thread must keep
its growing stack mapped and must not discard or explicitly prefault pages.
"""
import ctypes
import json
import os
from pathlib import Path
import platform
import resource
import signal
import sys

PAGE = os.sysconf('SC_PAGE_SIZE')
PTRACE_TRACEME, PTRACE_CONT, PTRACE_SETOPTIONS = 0, 7, 0x4200
TRACEEXIT, EXITKILL, EXIT_EVENT = 0x40, 0x100000, 6
libc = ctypes.CDLL(None, use_errno=True)
libc.ptrace.restype = ctypes.c_long


def trace(request, pid, value=0):
    if libc.ptrace(request, pid, None, ctypes.c_void_p(value)) == -1:
        error = ctypes.get_errno()
        raise OSError(error, os.strerror(error))


def snapshot(pid, initial_sp):
    proc = Path('/proc') / str(pid)
    stack, = (line for line in (proc / 'maps').read_text().splitlines()
              if line.endswith(' [stack]'))
    lo, hi = (int(value, 16) for value in stack.split()[0].split('-'))
    with (proc / 'pagemap').open('rb', buffering=0) as table:
        table.seek(lo // PAGE * 8)
        entries = table.read((hi - lo) // PAGE * 8)
    if len(entries) != (hi - lo) // PAGE * 8:
        raise ValueError('incomplete stack page table')
    # Bits 63 and 62 mean present and swapped. No PFNs or other VMAs needed.
    offset = next(i for i in range(0, len(entries), 8)
                  if int.from_bytes(entries[i:i + 8], 'little') >> 62)
    bottom = lo + offset // 8 * PAGE
    return {'mapping_bytes': hi - lo, 'stack_top_to_low_page': hi - bottom,
            'depth_from_initial_sp_lower': max(0, initial_sp - bottom - PAGE + 1),
            'depth_from_initial_sp_upper': max(0, initial_sp - bottom)}


def run(command):
    soft, hard = resource.getrlimit(resource.RLIMIT_STACK)
    pid = os.fork()
    if not pid:
        try:
            resource.setrlimit(resource.RLIMIT_CORE, (0, 0))
            trace(PTRACE_TRACEME, 0)
            os.execvp(command[0], command)
        except BaseException as error:
            os.write(2, (str(error) + '\n').encode())
            os._exit(127)
    reaped = False
    try:
        _, status = os.waitpid(pid, 0)
        reaped = os.WIFEXITED(status) or os.WIFSIGNALED(status)
        if not os.WIFSTOPPED(status) or os.WSTOPSIG(status) != signal.SIGTRAP:
            raise RuntimeError(f'exec trace stop missing: {status}')
        trace(PTRACE_SETOPTIONS, pid, TRACEEXIT | EXITKILL)
        # comm can include spaces and parentheses. startstack is field 28.
        stat = Path(f'/proc/{pid}/stat').read_text().rsplit(')', 1)[1].split()
        initial_sp = int(stat[25])
        if not initial_sp:
            raise RuntimeError('kernel did not expose the initial stack pointer')
        record = {'argv': command, 'kernel': platform.release(), 'page_bytes': PAGE,
                  'stack_soft_bytes': soft, 'stack_hard_bytes': hard,
                  'exec_stop': snapshot(pid, initial_sp), 'signals': []}
        deliver = 0
        while True:
            trace(PTRACE_CONT, pid, deliver)
            _, status = os.waitpid(pid, 0)
            if not os.WIFSTOPPED(status):
                reaped = True
                break
            deliver = 0
            if status >> 16 == EXIT_EVENT:
                record['exit_stop'] = snapshot(pid, initial_sp)
            else:
                deliver = os.WSTOPSIG(status)
                record['signals'].append(signal.Signals(deliver).name)
        record['returncode'] = os.waitstatus_to_exitcode(status)
        if 'exit_stop' not in record:
            raise RuntimeError('missing exit snapshot')
        return record
    finally:
        if not reaped:
            os.kill(pid, signal.SIGKILL)
            while os.WIFSTOPPED(os.waitpid(pid, 0)[1]):
                trace(PTRACE_CONT, pid, signal.SIGKILL)


if __name__ == '__main__':
    if platform.system() != 'Linux' or platform.machine() != 'x86_64' or len(sys.argv) < 3:
        sys.exit('usage on Linux x86-64: stack_pages.py RECEIPT.json PROGRAM [ARG ...]')
    result = run(sys.argv[2:])
    Path(sys.argv[1]).write_text(json.dumps(result, indent=2) + '\n')
    code = result['returncode']
    sys.exit(128 - code if code < 0 else code)
