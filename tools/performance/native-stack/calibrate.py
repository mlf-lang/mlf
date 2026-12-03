"""Calibrate the page-depth probe on the same binary with and without tracing."""
import argparse
import hashlib
import json
from pathlib import Path
import platform
import re
import resource
import signal
import subprocess
import sys

HERE = Path(__file__).resolve().parent


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', required=True, type=Path)
    parser.add_argument('--clang', default='clang')
    args = parser.parse_args()
    if resource.getrlimit(resource.RLIMIT_STACK)[0] != 8 * 1024 * 1024:
        parser.error('calibrate with an 8 MiB soft stack limit')
    out = args.output.resolve()
    out.mkdir(parents=True, exist_ok=False)
    rows = []
    for level in ('O0', 'O2'):
        exe = out / level
        subprocess.run([args.clang, '-' + level, HERE / 'calibrate.c', '-o', exe], check=True)
        sha = hashlib.sha256(exe.read_bytes()).hexdigest()
        for mode in ('shallow', 'recursive'):
            for n in (0, 1000, 4096, 1000000):
                name = f'{level}-{mode}-{n}'
                path = out / (name + '.json')
                command = [exe, mode, str(n)]
                plain = subprocess.run(command, capture_output=True, timeout=30,
                                       preexec_fn=lambda: resource.setrlimit(resource.RLIMIT_CORE, (0, 0)))
                traced = subprocess.run([sys.executable, HERE / 'stack_pages.py', path, *command],
                                        capture_output=True, timeout=30)
                trace = json.loads(path.read_text())
                upper = trace['exit_stop']['depth_from_initial_sp_upper']
                code = -signal.SIGSEGV if mode == 'recursive' and n == 1000000 else 0
                want = b'' if code else f'{(n+1)//2}\n'.encode()
                rsp = re.fullmatch(rb'rsp_depth=(\d+)\n', plain.stderr)
                matched = (trace['returncode'] == plain.returncode == code and
                           plain.stdout == traced.stdout == want and plain.stderr == traced.stderr and
                           (bool(rsp) if not code else plain.stderr == b''))
                depth = int(rsp[1]) if rsp else None
                if depth is not None:
                    matched &= depth <= upper + trace['page_bytes']
                # Thresholds deliberately leave headroom for the loader and ASLR.
                if mode == 'shallow':
                    matched &= upper < 64 * 1024
                elif n:
                    matched &= upper >= min(n * 256, 8 * 1024 * 1024 - 64 * 1024)
                rows.append({'case': name, 'binary_sha256': sha, 'depth_upper': upper,
                             'rsp_depth_from_main': depth, 'untraced_status': plain.returncode, 'stdout': plain.stdout.decode(),
                             'stderr': plain.stderr.decode(), 'trace_launcher_status': traced.returncode,
                             'matched': matched})
    (out / 'receipt.json').write_text(json.dumps(
        {'kernel': platform.release(), 'python': sys.version,
         'clang': subprocess.check_output([args.clang, '--version'], text=True), 'rows': rows}, indent=2) + '\n')
    return not all(row['matched'] for row in rows)


if __name__ == '__main__':
    sys.exit(main())
