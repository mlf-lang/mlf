#!/usr/bin/env python3
"""Fair same-runner comparison benchmark: AIHC vs GHC on frozen MLF compiler source.

Compares GHC 9.14.1 (-O0, -O2) and AIHC v0.3.4 (-O0, -O1, -O2), each at -j1 and -j4,
on the exact same pinned frozen MLF compiler closure (108 shared modules + Main.hs)
with pre-installed dependencies and fresh empty target output directories per cell.

Phase 1 (5x2 matrix): compile frozen MLF source -> runnable `emlf` executable.
Phase 2 (emlf runtime): each compiled `emlf` cold-compiles the same frozen MLF source
single-threaded (pinned to CPU 0), checking wall/CPU/RSS and SHA-256 equivalence of
builtin artifacts, crate interfaces, `program.ll`, and linked native `emlf`.

Fault-tolerant by design: every setup step and matrix cell is isolated so failures,
timeouts, crashes, or output mismatches are captured honestly with logs without
aborting remaining cells.
"""
from __future__ import annotations

import argparse
import datetime as dt
import difflib
import hashlib
import io
import json
import os
from pathlib import Path
import platform
import re
import resource
import shlex
import shutil
import signal
import subprocess
import sys
import tarfile
import time
import traceback
import types
from typing import Any

ROOT = Path(__file__).resolve().parents[3]
HERE = Path(__file__).resolve().parent
DEFAULT_CONFIG = HERE / 'config.json'

REPORT_SCHEMA = 'aihc-vs-ghc-fair-bench-v1'
FORBIDDEN_CACHE_NAMES = ('.mlf-build', '.queries', 'objects', 'crates', '.aihc-target', 'aihc-target')
FORBIDDEN_CACHE_SUFFIXES = ('.queries', '.mlfci', '.mlfco', '.o', '.hi')


def utc_now() -> str:
    return dt.datetime.now(dt.timezone.utc).isoformat()


def sha256_file(path: Path) -> str:
    with Path(path).open('rb') as stream:
        return hashlib.file_digest(stream, 'sha256').hexdigest()


def load_json(path: Path) -> Any:
    return json.loads(Path(path).read_text(encoding='utf-8'))


def save_json_atomic(path: Path, data: Any) -> None:
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    tmp = path.with_name(path.name + '.tmp')
    tmp.write_text(json.dumps(data, indent=2, sort_keys=True, allow_nan=False) + '\n', encoding='utf-8')
    tmp.replace(path)


def load_module(path: Path, name: str) -> types.ModuleType:
    path = Path(path).resolve(strict=True)
    mod = types.ModuleType(name)
    mod.__file__ = str(path)
    exec(compile(path.read_bytes(), str(path), 'exec'), mod.__dict__)
    return mod


def load_repo_modules() -> tuple[Any, Any, Any, Any]:
    full_compiler = ROOT / 'tools/performance/full-compiler'
    compiler_shapes = ROOT / 'tools/performance/compiler-shapes'
    for directory in (str(full_compiler), str(compiler_shapes)):
        if directory not in sys.path:
            sys.path.insert(0, directory)
    prepare_workload = load_module(full_compiler / 'prepare_workload.py', 'fair_bench_prepare_workload')
    fused_plan = load_module(full_compiler / 'fused_plan.py', 'fair_bench_fused_plan')
    crate_cli = load_module(compiler_shapes / 'crate_cli.py', 'fair_bench_crate_cli')
    prepare_shapes = load_module(compiler_shapes / 'prepare.py', 'fair_bench_prepare_shapes')
    return prepare_workload, fused_plan, crate_cli, prepare_shapes


def clean_env(extra: dict[str, str] | None = None) -> dict[str, str]:
    env = dict(os.environ)
    env.pop('GHCRTS', None)
    env.pop('AIHC_RTS_STATS', None)
    env.pop('AIHC_PROFILE', None)
    env['LC_ALL'] = 'C'
    env['LANG'] = 'C'
    if extra:
        env.update(extra)
    return env


def read_tail(path: Path, max_chars: int = 4000) -> str:
    if not path.is_file():
        return ''
    text = path.read_text(encoding='utf-8', errors='replace')
    return text[-max_chars:]


def _iter_linux_proc_stats(proc_root: Path = Path('/proc')):
    for entry in proc_root.iterdir():
        if not entry.name.isdigit():
            continue
        try:
            stat_text = (entry / 'stat').read_text(encoding='ascii', errors='replace')
        except OSError:
            continue
        rparen = stat_text.rfind(')')
        if rparen == -1:
            continue
        fields = stat_text[rparen + 2 :].split()
        if len(fields) < 22:
            continue
        try:
            pid = int(entry.name)
            state = fields[0]
            pgrp = int(fields[2])
            sid = int(fields[3])
            rss_pages = int(fields[21])
        except ValueError:
            continue
        yield pid, (state, pgrp, sid, rss_pages)


def proc_group_rss_bytes(pgid: int) -> int:
    if sys.platform != 'linux':
        return 0
    total = 0
    page_size = os.sysconf('SC_PAGE_SIZE')
    for _pid, (state, pgrp, sid, rss_pages) in _iter_linux_proc_stats():
        if state == 'Z':
            continue
        if pgrp == pgid or sid == pgid:
            total += rss_pages * page_size
    return total


def live_group_pids(pgid: int) -> list[int]:
    if sys.platform != 'linux':
        return []
    pids: list[int] = []
    for pid, (state, pgrp, sid, _) in _iter_linux_proc_stats():
        if state == 'Z':
            continue
        if pgrp == pgid or sid == pgid:
            pids.append(pid)
    return pids


def terminate_process_group(pgid: int, *, grace_seconds: float = 0.5) -> int:
    initial = live_group_pids(pgid)
    if not initial:
        return 0
    for sig in (signal.SIGTERM, signal.SIGKILL):
        try:
            os.killpg(pgid, sig)
        except (ProcessLookupError, PermissionError):
            pass
        for pid in live_group_pids(pgid):
            try:
                os.kill(pid, sig)
            except (ProcessLookupError, PermissionError):
                pass
        deadline = time.monotonic() + (grace_seconds if sig == signal.SIGTERM else 1.0)
        while time.monotonic() < deadline:
            if not live_group_pids(pgid):
                return len(initial)
            time.sleep(0.05)
    return len(initial)


def read_meminfo_bytes() -> tuple[int, int]:
    """Return (MemTotal_bytes, MemAvailable_bytes) from /proc/meminfo, or (0, 0)."""
    total = 0
    avail = 0
    if sys.platform != 'linux' or not Path('/proc/meminfo').is_file():
        return 0, 0
    try:
        for line in Path('/proc/meminfo').read_text(encoding='ascii', errors='replace').splitlines():
            if line.startswith('MemTotal:'):
                total = int(line.split()[1]) * 1024
            elif line.startswith('MemAvailable:'):
                avail = int(line.split()[1]) * 1024
    except (OSError, ValueError, IndexError):
        pass
    return total, avail


def log_sys_headroom(tag: str, path: Path) -> None:
    total, avail = read_meminfo_bytes()
    disk_free = shutil.disk_usage(path).free
    print(
        f'  [sys:{tag}] MemAvailable={avail / (1024**2):.0f}/{total / (1024**2):.0f} MiB, '
        f'disk_free={disk_free / (1024**3):.2f} GiB',
        flush=True,
    )


def run_measured(
    name: str,
    argv: list[str],
    *,
    cwd: Path,
    stdout_path: Path,
    stderr_path: Path,
    env: dict[str, str],
    wall_seconds: int,
    pin_cpu: int | None = None,
    disk_free_floor_bytes: int = 2 * 1024**3,
    process_tree_rss_limit_bytes: int | None = None,
    mem_available_floor_bytes: int = 2 * 1024**3,
) -> dict[str, Any]:
    """Run one command in its own session/process-group, measuring wall, CPU, and RSS."""
    argv_str = [str(x) for x in argv]
    mem_total, mem_avail_start = read_meminfo_bytes()
    if process_tree_rss_limit_bytes is None:
        if mem_total > 0:
            process_tree_rss_limit_bytes = min(int(11.5 * 1024**3), int(mem_total * 0.72))
        else:
            process_tree_rss_limit_bytes = int(11.5 * 1024**3)
    disk_free = shutil.disk_usage(cwd).free
    if disk_free < disk_free_floor_bytes:
        return {
            'name': name,
            'argv': argv_str,
            'exit_code': -1,
            'wall_seconds': 0.0,
            'user_seconds': 0.0,
            'system_seconds': 0.0,
            'cpu_seconds': 0.0,
            'max_rss_bytes': 0,
            'sampled_process_tree_peak_rss_bytes': 0,
            'watchdog_reason': f'disk free {disk_free} below floor {disk_free_floor_bytes}',
            'stdout': str(stdout_path),
            'stderr': str(stderr_path),
        }

    def preexec() -> None:
        os.setsid()
        if pin_cpu is not None and hasattr(os, 'sched_setaffinity'):
            os.sched_setaffinity(0, {pin_cpu})
        if sys.platform == 'linux':
            try:
                with open('/proc/self/oom_score_adj', 'w', encoding='ascii') as f:
                    f.write('500\n')
            except OSError:
                pass

    stdout_path.parent.mkdir(parents=True, exist_ok=True)
    stderr_path.parent.mkdir(parents=True, exist_ok=True)
    sampled_peak_rss = 0
    min_mem_avail = mem_avail_start
    reason: str | None = None
    start_ns = time.perf_counter_ns()
    usage = None
    returncode = -1
    cleaned_descendants = 0

    with stdout_path.open('wb') as out_f, stderr_path.open('wb') as err_f:
        proc = subprocess.Popen(
            argv_str,
            cwd=str(cwd),
            env=env,
            stdout=out_f,
            stderr=err_f,
            preexec_fn=preexec,
        )
        pgid = proc.pid
        try:
            while True:
                wpid, status, rusage = os.wait4(proc.pid, os.WNOHANG)
                if wpid == proc.pid:
                    returncode = os.waitstatus_to_exitcode(status)
                    proc.returncode = returncode
                    usage = rusage
                    break
                elapsed = (time.perf_counter_ns() - start_ns) / 1e9
                rss = proc_group_rss_bytes(pgid)
                if rss > sampled_peak_rss:
                    sampled_peak_rss = rss
                _mt, cur_avail = read_meminfo_bytes()
                if cur_avail > 0 and (min_mem_avail == 0 or cur_avail < min_mem_avail):
                    min_mem_avail = cur_avail
                if process_tree_rss_limit_bytes > 0 and rss > process_tree_rss_limit_bytes:
                    reason = (
                        f'process-tree RSS limit exceeded '
                        f'({rss / (1024**2):.1f} MiB > {process_tree_rss_limit_bytes / (1024**2):.1f} MiB)'
                    )
                    break
                if mem_available_floor_bytes > 0 and cur_avail > 0 and cur_avail < mem_available_floor_bytes:
                    reason = (
                        f'runner MemAvailable floor breached '
                        f'({cur_avail / (1024**2):.1f} MiB < {mem_available_floor_bytes / (1024**2):.1f} MiB, '
                        f'tree_rss={rss / (1024**2):.1f} MiB)'
                    )
                    break
                if wall_seconds > 0 and elapsed >= wall_seconds:
                    reason = f'wall-time limit exceeded ({elapsed:.1f}s >= {wall_seconds}s)'
                    break
                if shutil.disk_usage(cwd).free < disk_free_floor_bytes:
                    reason = 'disk free floor breached during execution'
                    break
                time.sleep(0.05)
            if reason is not None:
                cleaned_descendants = terminate_process_group(pgid, grace_seconds=0.2)
                try:
                    _, status, rusage = os.wait4(proc.pid, 0)
                    returncode = os.waitstatus_to_exitcode(status)
                    proc.returncode = returncode
                    usage = rusage
                except ChildProcessError:
                    proc.returncode = -signal.SIGKILL
                    returncode = -signal.SIGKILL
        except BaseException:
            terminate_process_group(pgid, grace_seconds=0.2)
            try:
                os.wait4(proc.pid, 0)
            except ChildProcessError:
                pass
            raise
        finally:
            cleaned_descendants += terminate_process_group(pgid, grace_seconds=0.2)

    wall_s = (time.perf_counter_ns() - start_ns) / 1e9
    user_s = usage.ru_utime if usage is not None else 0.0
    sys_s = usage.ru_stime if usage is not None else 0.0
    rss_scale = 1 if sys.platform == 'darwin' else 1024
    max_rss_bytes = int(usage.ru_maxrss * rss_scale) if usage is not None else 0

    return {
        'name': name,
        'argv': argv_str,
        'exit_code': returncode,
        'wall_seconds': round(wall_s, 6),
        'user_seconds': round(user_s, 6),
        'system_seconds': round(sys_s, 6),
        'cpu_seconds': round(user_s + sys_s, 6),
        'max_rss_bytes': max_rss_bytes,
        'sampled_process_tree_peak_rss_bytes': max(sampled_peak_rss, max_rss_bytes),
        'min_mem_available_bytes': min_mem_avail,
        'cleaned_descendants': cleaned_descendants,
        'watchdog_reason': reason,
        'stdout': str(stdout_path),
        'stderr': str(stderr_path),
    }


def collect_host_info(out_dir: Path, ghc: Path, aihc: Path, clang: Path) -> dict[str, Any]:
    def cmd_out(argv: list[str]) -> str:
        try:
            proc = subprocess.run(argv, capture_output=True, text=True, timeout=30)
            return (proc.stdout + proc.stderr).strip()
        except Exception as exc:
            return f'<error: {exc}>'

    lscpu_txt = cmd_out(['lscpu'])
    (out_dir / 'lscpu.txt').write_text(lscpu_txt + '\n', encoding='utf-8')

    cpu_model = ''
    for line in lscpu_txt.splitlines():
        if line.lower().startswith('model name:'):
            cpu_model = line.split(':', 1)[1].strip()
            break
    if not cpu_model and Path('/proc/cpuinfo').is_file():
        for line in Path('/proc/cpuinfo').read_text(encoding='utf-8', errors='replace').splitlines():
            if line.lower().startswith('model name'):
                cpu_model = line.split(':', 1)[1].strip()
                break

    meminfo = {}
    if Path('/proc/meminfo').is_file():
        for line in Path('/proc/meminfo').read_text(encoding='utf-8', errors='replace').splitlines():
            parts = line.split(':', 1)
            if len(parts) == 2 and parts[0] in ('MemTotal', 'MemAvailable', 'SwapTotal'):
                meminfo[parts[0]] = parts[1].strip()

    disk = shutil.disk_usage(out_dir)
    info = {
        'captured_at_utc': utc_now(),
        'platform': platform.platform(),
        'uname': cmd_out(['uname', '-a']),
        'cpu_model': cpu_model,
        'cpu_count_logical': os.cpu_count(),
        'lscpu': lscpu_txt,
        'meminfo': meminfo,
        'disk_total_bytes': disk.total,
        'disk_free_bytes': disk.free,
        'tools': {
            'ghc': {
                'path': str(ghc),
                'version': cmd_out([str(ghc), '--version']),
                'numeric_version': cmd_out([str(ghc), '--numeric-version']),
            },
            'aihc': {
                'path': str(aihc),
                'sha256': sha256_file(aihc),
                'bytes': aihc.stat().st_size,
            },
            'clang': {
                'path': str(clang),
                'version': cmd_out([str(clang), '--version']).splitlines()[0] if cmd_out([str(clang), '--version']) else '',
            },
            'hsc2hs': {
                'path': shutil.which('hsc2hs') or '',
                'version': cmd_out(['hsc2hs', '--version']) if shutil.which('hsc2hs') else '',
            },
            'bdw_gc_version': cmd_out(['pkg-config', '--modversion', 'bdw-gc']),
            'gmp_version': cmd_out(['pkg-config', '--modversion', 'gmp']),
        },
        'github': {
            key: os.environ.get(key, '')
            for key in (
                'GITHUB_REPOSITORY',
                'GITHUB_REF',
                'GITHUB_SHA',
                'GITHUB_RUN_ID',
                'GITHUB_RUN_ATTEMPT',
                'GITHUB_WORKFLOW',
                'RUNNER_NAME',
                'RUNNER_OS',
                'RUNNER_ARCH',
                'ImageOS',
                'ImageVersion',
            )
        },
    }
    save_json_atomic(out_dir / 'host-info.json', info)
    return info


def extract_git_commit(repo_root: Path, commit: str, dest: Path) -> Path:
    dest.mkdir(parents=True, exist_ok=False)
    proc = subprocess.run(['git', '-C', str(repo_root), 'archive', '--format=tar', commit], capture_output=True)
    if proc.returncode != 0:
        raise RuntimeError(
            f'git archive {commit} failed: {proc.stderr.decode("utf-8", errors="replace").strip()}'
        )
    with tarfile.open(fileobj=io.BytesIO(proc.stdout), mode='r:') as tf:
        tf.extractall(dest, filter='data')
    return dest.resolve(strict=True)


def compute_workload_tree_sha256(frozen_root: Path, workload: dict[str, Any], manifests: list[Path]) -> str:
    root = frozen_root.resolve(strict=True)
    entries: list[list[str]] = []
    seen: set[str] = set()

    def add(path: Path) -> None:
        resolved = Path(path).resolve(strict=True)
        rel = resolved.relative_to(root).as_posix()
        if rel in seen:
            return
        seen.add(rel)
        entries.append([rel, sha256_file(resolved)])

    for row in workload['modules']:
        add(Path(row['source']))
    add(root / 'shared-sources.json')
    add(root / 'host/ghc/app/emlf/Main.hs')
    for manifest in manifests:
        add(Path(manifest))
    entries.sort()
    payload = json.dumps(entries, separators=(',', ':')).encode('utf-8')
    return hashlib.sha256(payload).hexdigest()


def materialize_frozen_source(
    repo_root: Path,
    config: dict[str, Any],
    dest: Path,
    prepare_workload: Any,
    fused_plan: Any,
) -> tuple[Path, dict[str, Any], list[dict[str, Any]], str]:
    expected = config['frozen_source']
    commit = expected['commit']
    frozen_root = extract_git_commit(repo_root, commit, dest)
    workload = prepare_workload.freeze(frozen_root, commit)
    rows, manifests = fused_plan.partition(frozen_root, workload)
    tree_sha = compute_workload_tree_sha256(frozen_root, workload, manifests)
    assert workload['entry'] == expected['entry'], f"entry mismatch: {workload['entry']}"
    assert workload['module_count'] == expected['module_count'], f"module_count mismatch: {workload['module_count']}"
    assert workload['source_bytes'] == expected['source_bytes'], f"source_bytes mismatch: {workload['source_bytes']}"
    assert len(rows) == expected['crate_count'], f"crate_count mismatch: {len(rows)}"
    assert tree_sha == expected['workload_tree_sha256'], f"tree_sha mismatch: {tree_sha}"
    return frozen_root, workload, rows, tree_sha


def prepare_ghc_host_package(
    *,
    frozen_root: Path,
    ghc: Path,
    clang: Path,
    opt: str,
    setup_dir: Path,
) -> dict[str, Any]:
    """Build private mlf-shape-primitives-0.1 package DB at -O{opt} for GHC."""
    setup_dir.mkdir(parents=True, exist_ok=False)
    c_dir = setup_dir / 'c-objs'
    c_dir.mkdir()
    start = time.monotonic()
    for label, src in [
        ('host', frozen_root / 'host/ghc/cbits/host.c'),
        ('supervisor', frozen_root / 'runtime/mlf_process_supervisor.c'),
    ]:
        subprocess.run(
            [str(clang), f'-O{opt}', '-std=c11', f'-I{frozen_root / "runtime"}', '-c', str(src), '-o', str(c_dir / f'{label}.o')],
            cwd=str(setup_dir),
            env=clean_env(),
            check=True,
        )

    pkg = ghc.with_name('ghc-pkg')
    deps = setup_dir / 'deps'
    deps.mkdir()
    objects = deps / 'objects'
    objects.mkdir()
    db = deps / 'package-db'
    packages = ['base', 'array', 'bytestring', 'text', 'containers', 'directory']
    flags = ['-package-env', '-', '-clear-package-db', '-global-package-db', '-no-user-package-db', '-hide-all-packages']
    for name in packages:
        flags += ['-package', name]

    def run_step(step_name: str, argv: list[Any]) -> None:
        log = setup_dir / f'prep-{step_name}.log'
        with log.open('wb') as stream:
            res = subprocess.run([str(x) for x in argv], cwd=str(setup_dir), env=clean_env(), stdout=stream, stderr=subprocess.STDOUT)
        if res.returncode != 0:
            raise RuntimeError(f'GHC host prep {step_name} (-O{opt}) failed (rc={res.returncode}):\n{read_tail(log)}')

    run_step('build-host-package', [
        ghc, '--make', '-j1', '-no-link', f'-O{opt}', '-fpedantic-bottoms', '-fno-state-hack',
        '-this-unit-id', 'mlf-shape-primitives-0.1',
        *flags, '-i', '-i' + str(frozen_root / 'host/ghc'),
        '-odir', objects, '-hidir', objects,
        frozen_root / 'host/ghc/MLF/Primitive.hs',
    ])
    run_step('archive-host-package', [
        '/usr/bin/ar', 'rcs', deps / 'libHSmlf-shape-primitives-0.1.a',
        *sorted(objects.rglob('*.o')), c_dir / 'host.o', c_dir / 'supervisor.o',
    ])
    run_step('init-package-db', [pkg, 'init', db])
    ids = [
        subprocess.check_output([str(pkg), '--global', 'field', name, 'id', '--simple-output'], text=True).strip()
        for name in packages
    ]

    def quote(p: Path) -> str:
        return '"' + str(p).replace('\\', '\\\\').replace('"', '\\"') + '"'

    conf = deps / 'package.conf'
    conf.write_text(
        'name: mlf-shape-primitives\n'
        'version: 0.1\n'
        'id: mlf-shape-primitives-0.1\n'
        'key: mlf-shape-primitives-0.1\n'
        'exposed: True\n'
        'exposed-modules: MLF.Primitive MLF.Host.IO\n'
        'hidden-modules: MLF.Host.Base MLF.Host.Async\n'
        f'import-dirs: {quote(objects)}\n'
        f'library-dirs: {quote(deps)}\n'
        'hs-libraries: HSmlf-shape-primitives-0.1\n'
        'depends: ' + ' '.join(ids) + '\n',
        encoding='utf-8',
    )
    run_step('register-package', [pkg, '--package-db', db, 'register', conf])
    elapsed = round(time.monotonic() - start, 3)
    return {'ok': True, 'opt': opt, 'package_db': str(db), 'wall_seconds': elapsed}


def stage_aihc_host_package(frozen_root: Path, workspace_dir: Path) -> Path:
    """Create a standalone Cabal package for mlf-shape-primitives from frozen_root."""
    pkg_dir = workspace_dir / 'mlf-shape-primitives'
    pkg_dir.mkdir(parents=True, exist_ok=False)
    shutil.copytree(frozen_root / 'host/ghc/MLF', pkg_dir / 'host/ghc/MLF')
    (pkg_dir / 'host/ghc/cbits').mkdir(parents=True, exist_ok=True)
    shutil.copy2(frozen_root / 'host/ghc/cbits/host.c', pkg_dir / 'host/ghc/cbits/host.c')
    shutil.copytree(frozen_root / 'runtime', pkg_dir / 'runtime')
    cabal_text = """cabal-version: 3.0
name: mlf-shape-primitives
version: 0.1.0
build-type: Simple

library
  hs-source-dirs: host/ghc
  exposed-modules: MLF.Primitive, MLF.Host.IO
  other-modules: MLF.Host.Base, MLF.Host.Async
  build-depends: base >= 4.21 && < 4.23, array >= 0.5.8 && < 0.6, bytestring >= 0.12.2 && < 0.13, text >= 2.1.3 && < 2.2, containers >= 0.8 && < 0.9, directory >= 1.3.10 && < 1.4
  default-language: Haskell2010
  ghc-options: -fpedantic-bottoms -fno-state-hack
  c-sources: host/ghc/cbits/host.c, runtime/mlf_process_supervisor.c
  include-dirs: runtime
"""
    (pkg_dir / 'mlf-shape-primitives.cabal').write_text(cabal_text, encoding='utf-8')
    return pkg_dir


def prepare_aihc_host_package(
    *,
    aihc: Path,
    pkg_dir: Path,
    store_dir: Path,
    opt: str,
    prep_dir: Path,
    wall_limit: int,
) -> dict[str, Any]:
    """Pre-install Hackage/core deps + mlf-shape-primitives into AIHC store at -O{opt}."""
    prep_dir.mkdir(parents=True, exist_ok=False)
    build_root = prep_dir / 'build-root'
    argv = [
        str(aihc),
        '+RTS', '-N4', '-M10G', '-RTS',
        'install',
        str(pkg_dir),
        '--immutable',
        '--store', str(store_dir),
        '--build-root', str(build_root),
        f'-O{opt}',
        '--print-timings',
    ]
    rec = run_measured(
        f'setup-aihc-deps-O{opt}',
        argv,
        cwd=prep_dir,
        stdout_path=prep_dir / 'install.stdout',
        stderr_path=prep_dir / 'install.stderr',
        env=clean_env(),
        wall_seconds=wall_limit,
        pin_cpu=None,
    )
    ok = rec['exit_code'] == 0 and rec['watchdog_reason'] is None
    # Clean temporary build-root after installation into store to save disk space
    if build_root.exists():
        shutil.rmtree(build_root, ignore_errors=True)
    result = {
        'ok': ok,
        'opt': opt,
        'exit_code': rec['exit_code'],
        'wall_seconds': rec['wall_seconds'],
        'cpu_seconds': rec['cpu_seconds'],
        'max_rss_bytes': rec['max_rss_bytes'],
        'sampled_process_tree_peak_rss_bytes': rec['sampled_process_tree_peak_rss_bytes'],
        'watchdog_reason': rec['watchdog_reason'],
        'stdout': rec['stdout'],
        'stderr': rec['stderr'],
    }
    if not ok:
        result['error_tail'] = (read_tail(Path(rec['stderr']), 2500) + '\n' + read_tail(Path(rec['stdout']), 2500)).strip()
    return result


def verify_ghc_cold_log(log_text: str, workload: dict[str, Any], wrapper: Path, cold_dir: Path) -> dict[str, Any]:
    expected = {row['module']: str(Path(row['source']).resolve(strict=True)) for row in workload['modules']}
    expected['Main'] = str(wrapper.resolve(strict=True))
    compiled: list[tuple[str, str]] = []
    for name, raw_path in re.findall(r'Compiling\s+([\w.]+)\s+\(\s*([^,\n]+),', log_text):
        p = Path(raw_path.strip())
        if not p.is_absolute():
            p = cold_dir / p
        compiled.append((name, str(p.resolve())))
    skipped = re.findall(r'Skipping\s+([\w.]+)\s+\(', log_text)
    compiled_map = dict(compiled)
    missing = sorted(set(expected) - set(compiled_map))
    extra = sorted(set(compiled_map) - set(expected))
    path_mismatches = [k for k in expected if k in compiled_map and compiled_map[k] != expected[k]]
    ok = (not skipped) and len(compiled) == len(expected) and not missing and not extra and not path_mismatches
    return {
        'ok': ok,
        'expected_total': len(expected),
        'compiled_count': len(compiled),
        'skipped_count': len(skipped),
        'missing_sample': missing[:5],
        'extra_sample': extra[:5],
        'path_mismatch_sample': path_mismatches[:5],
    }


def parse_aihc_log(log_text: str, expected_workers: int) -> dict[str, Any]:
    store_pkgs = re.findall(r'^store\s+(\S+)', log_text, re.M)
    built_pkgs = re.findall(r'^build\s+(\S+)(.*)$', log_text, re.M)
    workers = [int(w) for w in re.findall(r'^Worker\s+(\d+)\s+\|', log_text, re.M)]
    timings: dict[str, str] = {}
    for key in (
        'Frontend time',
        'Compile time',
        'desugar total',
        'optimize total',
        'grin total',
        'native total',
        'other total',
    ):
        m = re.search(rf'^{re.escape(key)}:\s+(.+)$', log_text, re.M)
        if m:
            timings[key] = m.group(1).strip()
    m_link = re.search(r'^built\s+emlf\s+\(executable\)\s+in\s+(.+)$', log_text, re.M)
    if m_link:
        timings['link_and_build_emlf'] = m_link.group(1).strip()

    non_target_builds = [name for name, _rest in built_pkgs if name != 'emlf']
    emlf_mod_count = None
    for name, rest in built_pkgs:
        if name == 'emlf':
            m = re.search(r'\((\d+)\s+modules?\)', rest)
            if m:
                emlf_mod_count = int(m.group(1))
    prim_from_store = any(p.startswith('mlf-shape-primitives') for p in store_pkgs)
    worker_count = len(workers)
    ok = prim_from_store and not non_target_builds and emlf_mod_count is not None and worker_count == expected_workers
    return {
        'ok': ok,
        'prim_from_store': prim_from_store,
        'store_packages_count': len(store_pkgs),
        'non_target_builds': non_target_builds,
        'emlf_module_count': emlf_mod_count,
        'worker_count': worker_count,
        'expected_workers': expected_workers,
        'timings': timings,
    }


def run_emlf_smoke_checks(binary: Path, frozen_root: Path, cwd: Path, expected_identity: str) -> dict[str, Any]:
    checks: dict[str, Any] = {}
    all_ok = True
    cases = [
        ('version', [str(binary), '--version'], 'emlf 0.3.0'),
        ('identity', [str(binary), '--implementation-identity'], expected_identity),
        ('type_42', [str(binary), '--type', '--expr', '42'], 'Int'),
        ('run_modules', [str(binary), '--run', str(frozen_root / 'examples/modules/Main.emlf')], '25'),
    ]
    for label, argv, expected in cases:
        try:
            proc = subprocess.run(argv, cwd=str(cwd), env=clean_env(), capture_output=True, text=True, timeout=60)
            actual = proc.stdout.strip()
            passed = proc.returncode == 0 and actual == expected
            checks[label] = {
                'passed': passed,
                'exit_code': proc.returncode,
                'stdout': actual[:500],
                'stderr': proc.stderr.strip()[:500],
                'expected': expected,
            }
            if not passed:
                all_ok = False
        except Exception as exc:
            checks[label] = {'passed': False, 'error': str(exc), 'expected': expected}
            all_ok = False
    return {'all_passed': all_ok, 'cases': checks}


def run_phase1_cell(
    *,
    cell: dict[str, Any],
    frozen_root: Path,
    workload: dict[str, Any],
    source_roots: list[str],
    wrapper: Path,
    ghc: Path,
    aihc: Path,
    ghc_pkg_dbs: dict[str, Path],
    aihc_workspace: Path,
    aihc_store: Path,
    aihc_dep_ok: dict[str, bool],
    out_dir: Path,
    wall_limit: int,
) -> dict[str, Any]:
    cell_id = cell['id']
    compiler = cell['compiler']
    opt = cell['opt']
    jobs = cell['jobs']
    pin_cpu = 0 if jobs == 1 else None
    cold_dir = out_dir / 'phase1' / cell_id
    cold_dir.mkdir(parents=True, exist_ok=False)

    print(f'\n=== [Phase 1] {cell_id} (compiler={compiler}, -O{opt}, jobs={jobs}, pin_cpu={pin_cpu}) ===', flush=True)

    if compiler == 'aihc' and not aihc_dep_ok.get(opt, False):
        return {
            'id': cell_id,
            'compiler': compiler,
            'opt': opt,
            'jobs': jobs,
            'pin_cpu': pin_cpu,
            'status': 'skipped_setup_failed',
            'passed': False,
            'error': f'AIHC dependency installation for -O{opt} failed during setup',
        }

    binary = cold_dir / 'emlf'
    temp_dirs_to_clean: list[Path] = []

    if compiler == 'ghc':
        objects_dir = cold_dir / 'objects'
        objects_dir.mkdir(exist_ok=False)
        temp_dirs_to_clean.append(objects_dir)
        argv = [
            str(ghc),
            '--make',
            f'-j{jobs}',
            f'-O{opt}',
            '-fforce-recomp',
            '-fpedantic-bottoms',
            '-fno-state-hack',
            '-v',
            '-package-env', '-',
            '-clear-package-db',
            '-global-package-db',
            '-package-db', str(ghc_pkg_dbs[opt]),
            '-no-user-package-db',
            '-hide-all-packages',
            '-package', 'base',
            '-package', 'mlf-shape-primitives',
            '-i',
            *['-i' + r for r in source_roots],
            '-odir', str(objects_dir),
            '-hidir', str(objects_dir),
            '-rtsopts=ignoreAll',
            '-with-rtsopts=-F2 -A32m',
            '-o', str(binary),
            str(wrapper),
        ]
    else:
        build_root = cold_dir / 'aihc-target'
        temp_dirs_to_clean.append(build_root)
        argv = [
            str(aihc),
            '+RTS', f'-N{jobs}', '-M10G', '-RTS',
            'build',
            str(wrapper),
            *[arg for r in source_roots for arg in ('-i', r)],
            '-p', 'mlf-shape-primitives',
            '--workspace', str(aihc_workspace),
            '--store', str(aihc_store),
            '--build-root', str(build_root),
            f'-O{opt}',
            '--offline',
            '--print-timings',
            '-o', str(binary),
        ]

    rec = run_measured(
        f'phase1-{cell_id}',
        argv,
        cwd=cold_dir,
        stdout_path=cold_dir / 'build.stdout',
        stderr_path=cold_dir / 'build.stderr',
        env=clean_env(),
        wall_seconds=wall_limit,
        pin_cpu=pin_cpu,
    )

    stdout_text = Path(rec['stdout']).read_text(encoding='utf-8', errors='replace') if Path(rec['stdout']).is_file() else ''
    stderr_text = Path(rec['stderr']).read_text(encoding='utf-8', errors='replace') if Path(rec['stderr']).is_file() else ''

    if compiler == 'ghc':
        coldness = verify_ghc_cold_log(stdout_text + '\n' + stderr_text, workload, wrapper, cold_dir)
    else:
        coldness = parse_aihc_log(stdout_text + '\n' + stderr_text, expected_workers=jobs)

    bin_exists = binary.is_file() and binary.stat().st_size > 0
    artifact = None
    smoke = None
    if rec['exit_code'] == 0 and rec['watchdog_reason'] is None and bin_exists:
        artifact = {
            'path': str(binary),
            'bytes': binary.stat().st_size,
            'sha256': sha256_file(binary),
        }
        smoke = run_emlf_smoke_checks(binary, frozen_root, cold_dir, 'MLF/shared-haskell-v1 GHC')

    # Clean intermediate object / build-root dirs to conserve runner disk space
    for d in temp_dirs_to_clean:
        if d.exists():
            shutil.rmtree(d, ignore_errors=True)

    passed = (
        rec['exit_code'] == 0
        and rec['watchdog_reason'] is None
        and bin_exists
        and coldness.get('ok', False)
        and bool(smoke and smoke.get('all_passed'))
    )
    status = 'ok' if passed else (
        'timeout_or_watchdog' if rec['watchdog_reason'] else
        'compile_failed' if rec['exit_code'] != 0 or not bin_exists else
        'coldness_failed' if not coldness.get('ok') else
        'smoke_failed'
    )

    result: dict[str, Any] = {
        'id': cell_id,
        'compiler': compiler,
        'opt': opt,
        'jobs': jobs,
        'pin_cpu': pin_cpu,
        'status': status,
        'passed': passed,
        'exit_code': rec['exit_code'],
        'wall_seconds': rec['wall_seconds'],
        'user_seconds': rec['user_seconds'],
        'system_seconds': rec['system_seconds'],
        'cpu_seconds': rec['cpu_seconds'],
        'max_rss_bytes': rec['max_rss_bytes'],
        'sampled_process_tree_peak_rss_bytes': rec['sampled_process_tree_peak_rss_bytes'],
        'watchdog_reason': rec['watchdog_reason'],
        'argv': rec['argv'],
        'stdout': rec['stdout'],
        'stderr': rec['stderr'],
        'coldness': coldness,
        'artifact': artifact,
        'smoke': smoke,
    }
    if not passed:
        result['error_tail'] = (stderr_text[-2500:] + '\n' + stdout_text[-2500:]).strip()

    print(
        f"  -> {cell_id}: status={status}, wall={rec['wall_seconds']:.2f}s, "
        f"cpu={rec['cpu_seconds']:.2f}s, maxrss={rec['max_rss_bytes'] / (1024**2):.1f} MiB, "
        f"tree_rss={rec['sampled_process_tree_peak_rss_bytes'] / (1024**2):.1f} MiB, "
        f"bin={(artifact['bytes'] / (1024**2)):.2f} MiB" if artifact else
        f"  -> {cell_id}: status={status}, exit={rec['exit_code']}, wall={rec['wall_seconds']:.2f}s",
        flush=True,
    )
    return result


def run_phase2_cell(
    *,
    cell_id: str,
    emlf_bin: Path,
    ref_inspector_emlf: Path,
    frozen_root: Path,
    workload: dict[str, Any],
    crate_rows: list[dict[str, Any]],
    clang: Path,
    runtime_obj: Path,
    libs: list[str],
    out_dir: Path,
    fused_plan: Any,
    crate_cli: Any,
    prepare_shapes: Any,
    wall_limit_llvm: int,
    reference: dict[str, Any] | None,
    keep_program_ll: bool = False,
) -> dict[str, Any]:
    """Run one compiled `emlf` single-threaded (CPU 0) to cold-compile frozen MLF source."""
    leg_dir = out_dir / 'phase2' / cell_id
    leg_dir.mkdir(parents=True, exist_ok=False)
    print(f'\n=== [Phase 2] {cell_id} cold-compiling frozen MLF (pin_cpu=0) ===', flush=True)

    result: dict[str, Any] = {
        'id': cell_id,
        'emlf_path': str(emlf_bin),
        'emlf_sha256': sha256_file(emlf_bin),
        'pin_cpu': 0,
        'status': 'running',
        'passed': False,
    }

    try:
        protocol = crate_cli.detect(str(emlf_bin))
    except Exception as exc:
        result['status'] = 'crate_cli_detect_failed'
        result['error'] = str(exc)
        return result

    # Step A: Untimed builtin preparation by this exact emlf
    builtin_dir = leg_dir / 'builtin-prep'
    builtin_dir.mkdir()
    fixture = builtin_dir / 'Fixture.emlf'
    fixture.write_text('module Fixture where\nvalue = 42\n', encoding='utf-8')
    builtin_prefix = builtin_dir / 'builtin'
    queries_dir = builtin_dir / 'queries'
    queries_dir.mkdir()
    spec = builtin_dir / 'fixture.spec'
    spec.write_text(
        prepare_shapes.pack([
            'MLF-CRATE-1',
            'frozen-build/builtin',
            '',
            'false',
            prepare_shapes.pack([prepare_shapes.pack(['Fixture', str(fixture)])]),
            '',
            str(queries_dir),
            str(builtin_prefix),
        ]),
        encoding='utf-8',
    )
    prep_rec = run_measured(
        f'phase2-{cell_id}-builtin',
        [str(emlf_bin), *crate_cli.stage(protocol, 'checked'), str(spec), '-o', str(builtin_dir / 'fixture')],
        cwd=builtin_dir,
        stdout_path=builtin_dir / 'prep.stdout',
        stderr_path=builtin_dir / 'prep.stderr',
        env=clean_env(),
        wall_seconds=300,
        pin_cpu=0,
    )
    mlfci_path = Path(str(builtin_prefix) + '.mlfci')
    mlfco_path = Path(str(builtin_prefix) + '.mlfco')
    q_path = Path(str(builtin_dir / 'fixture') + '.queries')
    prep_ok = (
        prep_rec['exit_code'] == 0
        and prep_rec['watchdog_reason'] is None
        and mlfci_path.is_file()
        and mlfco_path.is_file()
        and q_path.is_file()
    )
    result['builtin_prep'] = {
        'ok': prep_ok,
        'exit_code': prep_rec['exit_code'],
        'wall_seconds': prep_rec['wall_seconds'],
        'cpu_seconds': prep_rec['cpu_seconds'],
        'max_rss_bytes': prep_rec['max_rss_bytes'],
        'watchdog_reason': prep_rec['watchdog_reason'],
        'mlfci_sha256': sha256_file(mlfci_path) if mlfci_path.is_file() else None,
        'mlfco_sha256': sha256_file(mlfco_path) if mlfco_path.is_file() else None,
        'stdout': prep_rec['stdout'],
        'stderr': prep_rec['stderr'],
    }
    if not prep_ok:
        result['status'] = 'builtin_prep_failed'
        result['error_tail'] = (read_tail(Path(prep_rec['stderr']), 2000) + '\n' + read_tail(Path(prep_rec['stdout']), 2000)).strip()
        return result

    # Step B: Timed cold compilation of 108 frozen modules (10 crates)
    cold_dir = leg_dir / 'cold'
    cold_dir.mkdir()
    crates, _specs = fused_plan.write_plan(cold_dir, crate_rows, workload['entry'], str(builtin_prefix))

    program_ll = cold_dir / 'program.ll'
    program_o = cold_dir / 'program.o'
    native_emlf = cold_dir / 'native-emlf'

    emlf_argv = [
        str(emlf_bin),
        *crate_cli.stage(protocol, 'planned'),
        str(cold_dir / 'build.plan'),
        str(cold_dir / 'crate.spec'),
        '-o',
        str(cold_dir / 'unit'),
    ]
    stage_llvm = run_measured(
        f'phase2-{cell_id}-source-to-llvm',
        emlf_argv,
        cwd=cold_dir,
        stdout_path=program_ll,
        stderr_path=cold_dir / 'source-to-llvm.stderr',
        env=clean_env(),
        wall_seconds=wall_limit_llvm,
        pin_cpu=0,
    )
    result['stage_source_to_llvm'] = {
        'exit_code': stage_llvm['exit_code'],
        'wall_seconds': stage_llvm['wall_seconds'],
        'user_seconds': stage_llvm['user_seconds'],
        'system_seconds': stage_llvm['system_seconds'],
        'cpu_seconds': stage_llvm['cpu_seconds'],
        'max_rss_bytes': stage_llvm['max_rss_bytes'],
        'sampled_process_tree_peak_rss_bytes': stage_llvm['sampled_process_tree_peak_rss_bytes'],
        'watchdog_reason': stage_llvm['watchdog_reason'],
        'stderr': stage_llvm['stderr'],
    }
    if stage_llvm['exit_code'] != 0 or stage_llvm['watchdog_reason'] is not None or not program_ll.is_file() or program_ll.stat().st_size == 0:
        result['status'] = 'source_to_llvm_timeout' if stage_llvm['watchdog_reason'] else 'source_to_llvm_failed'
        result['error_tail'] = read_tail(Path(stage_llvm['stderr']), 3000)
        return result

    program_ll_bytes = program_ll.stat().st_size
    program_ll_sha = sha256_file(program_ll)

    # Verify crate query reports and collect .mlfci SHA-256 digests
    crate_summaries: list[dict[str, Any]] = []
    fresh_groups = 0
    reused_groups = 0
    crate_checks_ok = True
    crate_check_error = None
    try:
        for index, crate in enumerate(crates):
            prefix = Path(crate['prefix'])
            mlfci = prefix.with_suffix('.mlfci')
            q_report = load_json(prefix.with_suffix('.queries'))
            inspect = subprocess.run(
                [str(ref_inspector_emlf), '--show-crate', str(mlfci)],
                cwd=str(cold_dir),
                env=clean_env(),
                capture_output=True,
                text=True,
                check=True,
                timeout=60,
            )
            groups = fused_plan.checked_crate(crate, q_report, inspect.stdout, executable=(index == len(crates) - 1))
            if q_report.get('reused_groups', 0) != 0 or any(g.get('cached') is not False for g in q_report.get('groups', [])):
                raise RuntimeError(f"crate {crate['id']} reused groups: {q_report.get('reused_groups')}")
            fresh_groups += len(groups)
            reused_groups += int(q_report['reused_groups'])
            crate_summaries.append({
                'id': crate['id'],
                'modules': len(crate['modules']),
                'fresh_groups': len(groups),
                'reused_groups': int(q_report['reused_groups']),
                'semantic_fingerprint': q_report.get('semantic_fingerprint'),
                'mlfci_sha256': sha256_file(mlfci),
                'mlfci_bytes': mlfci.stat().st_size,
            })
    except Exception as exc:
        crate_checks_ok = False
        crate_check_error = str(exc)

    result['crates'] = {
        'ok': crate_checks_ok,
        'error': crate_check_error,
        'fresh_groups': fresh_groups,
        'reused_groups': reused_groups,
        'summaries': crate_summaries,
    }

    # Stage 2: llvm-to-object
    stage_obj = run_measured(
        f'phase2-{cell_id}-llvm-to-object',
        [str(clang), '-O2', '-Wno-override-module', '-c', str(program_ll), '-o', str(program_o)],
        cwd=cold_dir,
        stdout_path=cold_dir / 'llvm-to-object.stdout',
        stderr_path=cold_dir / 'llvm-to-object.stderr',
        env=clean_env(),
        wall_seconds=600,
        pin_cpu=0,
    )
    result['stage_llvm_to_object'] = {
        'exit_code': stage_obj['exit_code'],
        'wall_seconds': stage_obj['wall_seconds'],
        'user_seconds': stage_obj['user_seconds'],
        'system_seconds': stage_obj['system_seconds'],
        'cpu_seconds': stage_obj['cpu_seconds'],
        'max_rss_bytes': stage_obj['max_rss_bytes'],
        'watchdog_reason': stage_obj['watchdog_reason'],
        'stderr': stage_obj['stderr'],
    }
    if stage_obj['exit_code'] != 0 or stage_obj['watchdog_reason'] is not None:
        result['status'] = 'llvm_to_object_failed'
        result['error_tail'] = read_tail(Path(stage_obj['stderr']), 2000)
        return result

    # Stage 3: native-link
    stage_link = run_measured(
        f'phase2-{cell_id}-native-link',
        [str(clang), '-O2', str(program_o), str(runtime_obj), *libs, '-lm', '-lpthread', '-ldl', '-o', str(native_emlf)],
        cwd=cold_dir,
        stdout_path=cold_dir / 'native-link.stdout',
        stderr_path=cold_dir / 'native-link.stderr',
        env=clean_env(),
        wall_seconds=300,
        pin_cpu=0,
    )
    result['stage_native_link'] = {
        'exit_code': stage_link['exit_code'],
        'wall_seconds': stage_link['wall_seconds'],
        'user_seconds': stage_link['user_seconds'],
        'system_seconds': stage_link['system_seconds'],
        'cpu_seconds': stage_link['cpu_seconds'],
        'max_rss_bytes': stage_link['max_rss_bytes'],
        'watchdog_reason': stage_link['watchdog_reason'],
        'stderr': stage_link['stderr'],
    }
    if stage_link['exit_code'] != 0 or stage_link['watchdog_reason'] is not None or not native_emlf.is_file():
        result['status'] = 'native_link_failed'
        result['error_tail'] = read_tail(Path(stage_link['stderr']), 2000)
        return result

    native_emlf_bytes = native_emlf.stat().st_size
    native_emlf_sha = sha256_file(native_emlf)
    native_smoke = run_emlf_smoke_checks(native_emlf, frozen_root, cold_dir, 'MLF/shared-haskell-v1 native-MLF')

    total_wall = round(stage_llvm['wall_seconds'] + stage_obj['wall_seconds'] + stage_link['wall_seconds'], 6)
    total_user = round(stage_llvm['user_seconds'] + stage_obj['user_seconds'] + stage_link['user_seconds'], 6)
    total_sys = round(stage_llvm['system_seconds'] + stage_obj['system_seconds'] + stage_link['system_seconds'], 6)
    peak_rss = max(stage_llvm['max_rss_bytes'], stage_obj['max_rss_bytes'], stage_link['max_rss_bytes'])
    sampled_peak_rss = max(
        stage_llvm['sampled_process_tree_peak_rss_bytes'],
        stage_obj['sampled_process_tree_peak_rss_bytes'],
        stage_link['sampled_process_tree_peak_rss_bytes'],
    )

    equivalence: dict[str, Any] = {'is_reference': reference is None}
    if reference is not None:
        ref_ll_sha = reference['artifacts']['program_ll']['sha256']
        ref_builtin = reference['builtin_prep']
        ref_crates = {c['id']: c['mlfci_sha256'] for c in reference['crates']['summaries']}
        cur_crates = {c['id']: c['mlfci_sha256'] for c in crate_summaries}
        mismatched_crates = [cid for cid, sha in ref_crates.items() if cur_crates.get(cid) != sha]
        equivalence.update({
            'reference_id': reference['id'],
            'builtin_mlfci_match': result['builtin_prep']['mlfci_sha256'] == ref_builtin['mlfci_sha256'],
            'builtin_mlfco_match': result['builtin_prep']['mlfco_sha256'] == ref_builtin['mlfco_sha256'],
            'all_crate_mlfci_match': len(mismatched_crates) == 0 and len(cur_crates) == len(ref_crates),
            'mismatched_crates': mismatched_crates,
            'program_ll_match': program_ll_sha == ref_ll_sha,
            'native_emlf_match': native_emlf_sha == reference['artifacts']['native_emlf']['sha256'],
        })
        if program_ll_sha != ref_ll_sha:
            ref_ll_path = Path(reference['artifacts']['program_ll']['path'])
            if ref_ll_path.is_file():
                diff_path = leg_dir / 'program_ll.diff'
                ref_lines = ref_ll_path.read_text(encoding='utf-8', errors='replace').splitlines()[:20000]
                cur_lines = program_ll.read_text(encoding='utf-8', errors='replace').splitlines()[:20000]
                diff_lines = list(difflib.unified_diff(ref_lines, cur_lines, fromfile=f'{reference["id"]}/program.ll', tofile=f'{cell_id}/program.ll', n=2))
                diff_path.write_text('\n'.join(diff_lines[:300]) + '\n', encoding='utf-8')
                equivalence['program_ll_diff_preview_path'] = str(diff_path)

    result.update({
        'total_wall_seconds': total_wall,
        'total_user_seconds': total_user,
        'total_system_seconds': total_sys,
        'total_cpu_seconds': round(total_user + total_sys, 6),
        'total_peak_rss_bytes': peak_rss,
        'total_sampled_process_tree_peak_rss_bytes': sampled_peak_rss,
        'artifacts': {
            'program_ll': {'path': str(program_ll), 'bytes': program_ll_bytes, 'sha256': program_ll_sha},
            'native_emlf': {'path': str(native_emlf), 'bytes': native_emlf_bytes, 'sha256': native_emlf_sha},
        },
        'native_smoke': native_smoke,
        'equivalence': equivalence,
    })

    passed = crate_checks_ok and native_smoke['all_passed']
    result['passed'] = passed
    result['status'] = 'ok' if passed else ('crate_check_failed' if not crate_checks_ok else 'native_smoke_failed')

    # Clean bulky binaries/objects while preserving logs, .queries, and (optionally) reference program.ll
    for p in (program_o, native_emlf):
        if p.exists():
            p.unlink(missing_ok=True)
    if not keep_program_ll and program_ll.exists():
        program_ll.unlink(missing_ok=True)
    crates_dir = cold_dir / 'crates'
    if crates_dir.exists():
        for ext in ('*.mlfco', '*.mlfci'):
            for f in crates_dir.rglob(ext):
                f.unlink(missing_ok=True)
    for f in cold_dir.glob('unit.mlfc*'):
        f.unlink(missing_ok=True)

    print(
        f"  -> [Phase 2] {cell_id}: status={result['status']}, "
        f"llvm_wall={stage_llvm['wall_seconds']:.2f}s, total_wall={total_wall:.2f}s, "
        f"llvm_rss={stage_llvm['max_rss_bytes'] / (1024**2):.1f} MiB, "
        f"program.ll_sha={program_ll_sha[:12]}, eq_ll={equivalence.get('program_ll_match', 'REF')}",
        flush=True,
    )
    return result


def fmt_mib(n: int | None) -> str:
    if not n:
        return '-'
    return f'{n / (1024**2):.1f}'


def fmt_sec(v: float | None) -> str:
    if v is None:
        return '-'
    return f'{v:.2f}'


def render_summary_md(report: dict[str, Any]) -> str:
    host = report['host']
    lines = [
        '# AIHC vs GHC Fair Benchmark Report',
        '',
        f"- **Frozen source**: `{report['frozen_source']['commit']}` ({report['frozen_source']['module_count']} shared modules + `Main.hs`, `{report['frozen_source']['source_bytes']}` bytes, tree SHA `{report['frozen_source']['workload_tree_sha256'][:16]}…`)",
        f"- **Runner CPU**: `{host.get('cpu_model', 'unknown')}` ({host.get('cpu_count_logical')} vCPU)",
        f"- **OS / Kernel**: `{host.get('uname', '')}`",
        f"- **Memory**: `{host.get('meminfo', {}).get('MemTotal', '')}`",
        f"- **GHC**: `{host['tools']['ghc']['version']}`",
        f"- **AIHC**: `v0.3.4` (SHA-256 `{host['tools']['aihc']['sha256'][:16]}…`)",
        f"- **Clang**: `{host['tools']['clang']['version']}`",
        '',
        '## Phase 1: Compiling Frozen MLF -> `emlf` (5x2 Matrix)',
        '',
        '| Cell | Status | Wall (s) | User (s) | Sys (s) | MaxRSS (MiB) | TreeRSS (MiB) | `emlf` (MiB) | `emlf` SHA-256 (12) | Cold OK |',
        '|---|---|---:|---:|---:|---:|---:|---:|---|---|',
    ]
    for c in report['phase1']:
        art = c.get('artifact') or {}
        sha12 = art.get('sha256', '')[:12] or '-'
        size_mib = fmt_mib(art.get('bytes'))
        cold_ok = str((c.get('coldness') or {}).get('ok', '-'))
        lines.append(
            f"| `{c['id']}` | `{c['status']}` | {fmt_sec(c.get('wall_seconds'))} | "
            f"{fmt_sec(c.get('user_seconds'))} | {fmt_sec(c.get('system_seconds'))} | "
            f"{fmt_mib(c.get('max_rss_bytes'))} | {fmt_mib(c.get('sampled_process_tree_peak_rss_bytes'))} | "
            f"{size_mib} | `{sha12}` | `{cold_ok}` |"
        )

    lines.extend([
        '',
        '## `-j1` vs `-j4` Binary Determinism',
        '',
        '| Pair | `-j1` SHA-256 | `-j4` SHA-256 | Byte-Identical |',
        '|---|---|---|---|',
    ])
    for pair_id, info in report.get('binary_determinism', {}).items():
        lines.append(
            f"| `{pair_id}` | `{(info.get('j1_sha256') or '-')[:16]}` | `{(info.get('j4_sha256') or '-')[:16]}` | `{info.get('byte_identical')}` |"
        )

    lines.extend([
        '',
        '## Phase 2: Compiled `emlf` Cold-Compiling Frozen MLF (Single-Threaded, CPU 0)',
        '',
        '| Producer `emlf` | Status | `emlf` Wall (s) | `emlf` CPU (s) | `emlf` MaxRSS (MiB) | End-to-End Wall (s) | `program.ll` SHA-256 (12) | Match Ref `ll` | Match Crates | Native Smoke |',
        '|---|---|---:|---:|---:|---:|---|---|---|---|',
    ])
    for r in report['phase2']:
        st = r.get('stage_source_to_llvm') or {}
        art = (r.get('artifacts') or {}).get('program_ll') or {}
        eq = r.get('equivalence') or {}
        smoke = r.get('native_smoke') or {}
        match_ll = 'REF' if eq.get('is_reference') else str(eq.get('program_ll_match', '-'))
        match_cr = 'REF' if eq.get('is_reference') else str(eq.get('all_crate_mlfci_match', '-'))
        lines.append(
            f"| `{r['id']}` | `{r['status']}` | {fmt_sec(st.get('wall_seconds'))} | "
            f"{fmt_sec(st.get('cpu_seconds'))} | {fmt_mib(st.get('max_rss_bytes'))} | "
            f"{fmt_sec(r.get('total_wall_seconds'))} | `{(art.get('sha256') or '-')[:12]}` | "
            f"`{match_ll}` | `{match_cr}` | `{smoke.get('all_passed', '-')}` |"
        )

    return '\n'.join(lines) + '\n'


def _update_binary_determinism(report: dict[str, Any]) -> None:
    phase1_by_id = {c['id']: c for c in report.get('phase1', [])}
    opt_levels = [
        ('ghc-O2', 'ghc-O2-j1', 'ghc-O2-j4'),
        ('ghc-O0', 'ghc-O0-j1', 'ghc-O0-j4'),
        ('aihc-O0', 'aihc-O0-j1', 'aihc-O0-j4'),
        ('aihc-O1', 'aihc-O1-j1', 'aihc-O1-j4'),
        ('aihc-O2', 'aihc-O2-j1', 'aihc-O2-j4'),
    ]
    det = {}
    for pair_id, j1_id, j4_id in opt_levels:
        j1_art = (phase1_by_id.get(j1_id) or {}).get('artifact') or {}
        j4_art = (phase1_by_id.get(j4_id) or {}).get('artifact') or {}
        j1_sha = j1_art.get('sha256')
        j4_sha = j4_art.get('sha256')
        det[pair_id] = {
            'j1_id': j1_id,
            'j4_id': j4_id,
            'j1_sha256': j1_sha,
            'j4_sha256': j4_sha,
            'j1_bytes': j1_art.get('bytes'),
            'j4_bytes': j4_art.get('bytes'),
            'byte_identical': (j1_sha is not None and j1_sha == j4_sha),
        }
    report['binary_determinism'] = det


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--config', type=Path, default=DEFAULT_CONFIG)
    parser.add_argument('--output', type=Path, required=True)
    parser.add_argument('--ghc', type=str, default='ghc')
    parser.add_argument('--aihc', type=str, required=True)
    parser.add_argument('--clang', type=str, default='clang')
    parser.add_argument('--stage', choices=('all', 'setup', 'phase1-core', 'phase1-aihc-o2', 'phase2'), default='all')
    parser.add_argument('--phase1-timeout', type=int, default=1800)
    parser.add_argument('--phase2-timeout', type=int, default=1800)
    parser.add_argument('--setup-timeout', type=int, default=1200)
    parser.add_argument('--step-summary', type=Path, default=None)
    args = parser.parse_args()

    out_dir = args.output.resolve()
    out_dir.mkdir(parents=True, exist_ok=True)
    report_path = out_dir / 'report.json'
    summary_path = out_dir / 'summary.md'

    ghc = Path(shutil.which(args.ghc) or args.ghc).resolve(strict=True)
    aihc = Path(shutil.which(args.aihc) or args.aihc).resolve(strict=True)
    clang = Path(shutil.which(args.clang) or args.clang).resolve(strict=True)

    config = load_json(args.config)
    prepare_workload, fused_plan, crate_cli, prepare_shapes = load_repo_modules()

    stage_start = time.monotonic()
    frozen_dir = out_dir / 'frozen-source'
    setup_dir = out_dir / 'setup'
    aihc_workspace = setup_dir / 'aihc-workspace'
    aihc_store = setup_dir / 'aihc-store'

    run_setup = args.stage in ('all', 'setup')
    run_p1_core = args.stage in ('all', 'phase1-core')
    run_p1_o2 = args.stage in ('all', 'phase1-aihc-o2')
    run_p2 = args.stage in ('all', 'phase2')

    if run_setup:
        host_info = collect_host_info(out_dir, ghc, aihc, clang)
        frozen_root, workload, crate_rows, tree_sha = materialize_frozen_source(
            ROOT, config, frozen_dir, prepare_workload, fused_plan
        )
        manifest = load_json(frozen_root / 'shared-sources.json')
        report: dict[str, Any] = {
            'schema': REPORT_SCHEMA,
            'started_at_utc': utc_now(),
            'started_monotonic': stage_start,
            'completed_at_utc': None,
            'complete': False,
            'host': host_info,
            'frozen_source': {
                'commit': config['frozen_source']['commit'],
                'entry': workload['entry'],
                'module_count': workload['module_count'],
                'source_bytes': workload['source_bytes'],
                'crate_count': len(crate_rows),
                'workload_tree_sha256': tree_sha,
                'source_roots': manifest['source_roots'],
            },
            'setup': {},
            'phase1': [],
            'binary_determinism': {},
            'phase2': [],
        }
        save_json_atomic(report_path, report)

        setup_dir.mkdir(parents=True, exist_ok=False)
        log_sys_headroom('setup-start', out_dir)

        print('=== [Setup] Compiling frozen native C runtime.o ===', flush=True)
        cflags = prepare_shapes.runtime_cflags()
        libs = shlex.split(subprocess.check_output(['pkg-config', '--libs', 'bdw-gc', 'gmp'], text=True))
        runtime_obj = setup_dir / 'runtime.o'
        subprocess.run(
            prepare_shapes.runtime_command(clang, frozen_root, cflags, runtime_obj),
            cwd=str(setup_dir),
            env=clean_env(),
            check=True,
        )
        report['setup']['runtime_obj'] = {'path': str(runtime_obj), 'sha256': sha256_file(runtime_obj), 'libs': libs}

        print('=== [Setup] Preparing GHC mlf-shape-primitives (-O0, -O2) ===', flush=True)
        report['setup']['ghc'] = {}
        for opt in ('0', '2'):
            info = prepare_ghc_host_package(
                frozen_root=frozen_root,
                ghc=ghc,
                clang=clang,
                opt=opt,
                setup_dir=setup_dir / f'ghc-deps-O{opt}',
            )
            report['setup']['ghc'][f'O{opt}'] = info
        save_json_atomic(report_path, report)

        print('=== [Setup] Preparing AIHC mlf-shape-primitives & Hackage deps (-O0, -O1, -O2) ===', flush=True)
        aihc_workspace.mkdir()
        aihc_store.mkdir()
        aihc_pkg_dir = stage_aihc_host_package(frozen_root, aihc_workspace)
        report['setup']['aihc'] = {}
        for opt in ('0', '1', '2'):
            log_sys_headroom(f'setup-aihc-O{opt}', out_dir)
            print(f'  -> Installing AIHC dependencies at -O{opt} ...', flush=True)
            info = prepare_aihc_host_package(
                aihc=aihc,
                pkg_dir=aihc_pkg_dir,
                store_dir=aihc_store,
                opt=opt,
                prep_dir=setup_dir / f'aihc-prep-O{opt}',
                wall_limit=args.setup_timeout,
            )
            report['setup']['aihc'][f'O{opt}'] = info
            print(
                f"  -> AIHC setup -O{opt}: ok={info['ok']}, wall={info['wall_seconds']:.1f}s, "
                f"maxrss={info['max_rss_bytes'] / (1024**2):.1f} MiB, "
                f"tree_rss={info['sampled_process_tree_peak_rss_bytes'] / (1024**2):.1f} MiB, "
                f"exit={info['exit_code']}, watchdog={info['watchdog_reason']}",
                flush=True,
            )
            save_json_atomic(report_path, report)
        summary_path.write_text(render_summary_md(report), encoding='utf-8')
    else:
        report = load_json(report_path)
        frozen_root = frozen_dir.resolve(strict=True)
        workload = prepare_workload.freeze(frozen_root, config['frozen_source']['commit'])
        crate_rows, _manifests = fused_plan.partition(frozen_root, workload)
        manifest = load_json(frozen_root / 'shared-sources.json')

    source_roots = [str((frozen_root / r).resolve(strict=True)) for r in manifest['source_roots'] if r != 'host/ghc']
    wrapper = (frozen_root / 'host/ghc/app/emlf/Main.hs').resolve(strict=True)
    ghc_pkg_dbs = {
        opt: Path(report['setup']['ghc'][f'O{opt}']['package_db'])
        for opt in ('0', '2')
        if report['setup'].get('ghc', {}).get(f'O{opt}', {}).get('ok')
    }
    aihc_dep_ok = {
        opt: bool(report['setup'].get('aihc', {}).get(f'O{opt}', {}).get('ok'))
        for opt in ('0', '1', '2')
    }
    runtime_obj = Path(report['setup']['runtime_obj']['path'])
    libs = list(report['setup']['runtime_obj']['libs'])

    # ---- PHASE 1 ----
    core_matrix = [
        {'id': 'ghc-O0-j1', 'compiler': 'ghc', 'opt': '0', 'jobs': 1},
        {'id': 'ghc-O0-j4', 'compiler': 'ghc', 'opt': '0', 'jobs': 4},
        {'id': 'ghc-O2-j1', 'compiler': 'ghc', 'opt': '2', 'jobs': 1},
        {'id': 'ghc-O2-j4', 'compiler': 'ghc', 'opt': '2', 'jobs': 4},
        {'id': 'aihc-O0-j1', 'compiler': 'aihc', 'opt': '0', 'jobs': 1},
        {'id': 'aihc-O0-j4', 'compiler': 'aihc', 'opt': '0', 'jobs': 4},
        {'id': 'aihc-O1-j1', 'compiler': 'aihc', 'opt': '1', 'jobs': 1},
        {'id': 'aihc-O1-j4', 'compiler': 'aihc', 'opt': '1', 'jobs': 4},
    ]
    o2_matrix = [
        {'id': 'aihc-O2-j1', 'compiler': 'aihc', 'opt': '2', 'jobs': 1},
        {'id': 'aihc-O2-j4', 'compiler': 'aihc', 'opt': '2', 'jobs': 4},
    ]
    cells_to_run: list[dict[str, Any]] = []
    if run_p1_core:
        cells_to_run.extend(core_matrix)
    if run_p1_o2:
        cells_to_run.extend(o2_matrix)

    for cell in cells_to_run:
        log_sys_headroom(f"before-{cell['id']}", out_dir)
        try:
            res = run_phase1_cell(
                cell=cell,
                frozen_root=frozen_root,
                workload=workload,
                source_roots=source_roots,
                wrapper=wrapper,
                ghc=ghc,
                aihc=aihc,
                ghc_pkg_dbs=ghc_pkg_dbs,
                aihc_workspace=aihc_workspace,
                aihc_store=aihc_store,
                aihc_dep_ok=aihc_dep_ok,
                out_dir=out_dir,
                wall_limit=args.phase1_timeout,
            )
        except Exception as exc:
            res = {
                'id': cell['id'],
                'compiler': cell['compiler'],
                'opt': cell['opt'],
                'jobs': cell['jobs'],
                'status': 'exception',
                'passed': False,
                'error': str(exc),
                'traceback': traceback.format_exc()[-3000:],
            }
        # Replace existing entry if re-run, otherwise append
        report['phase1'] = [x for x in report['phase1'] if x.get('id') != cell['id']] + [res]
        _update_binary_determinism(report)
        save_json_atomic(report_path, report)
        summary_path.write_text(render_summary_md(report), encoding='utf-8')
        log_sys_headroom(f"after-{cell['id']}", out_dir)

    if run_p2:
        phase1_by_id = {c['id']: c for c in report.get('phase1', [])}
        opt_levels = [
            ('ghc-O2', 'ghc-O2-j1', 'ghc-O2-j4'),
            ('ghc-O0', 'ghc-O0-j1', 'ghc-O0-j4'),
            ('aihc-O0', 'aihc-O0-j1', 'aihc-O0-j4'),
            ('aihc-O1', 'aihc-O1-j1', 'aihc-O1-j4'),
            ('aihc-O2', 'aihc-O2-j1', 'aihc-O2-j4'),
        ]
        _update_binary_determinism(report)

        ref_inspector: Path | None = None
        for cand_id in ('ghc-O2-j1', 'ghc-O2-j4', 'ghc-O0-j1', 'ghc-O0-j4'):
            c = phase1_by_id.get(cand_id)
            if c and (c.get('smoke') or {}).get('all_passed') and (c.get('artifact') or {}).get('path'):
                ref_inspector = Path(c['artifact']['path'])
                break

        primary_targets: list[tuple[str, str]] = []
        for pair_id, j1_id, j4_id in opt_levels:
            c1 = phase1_by_id.get(j1_id)
            c4 = phase1_by_id.get(j4_id)
            if c1 and (c1.get('smoke') or {}).get('all_passed') and (c1.get('artifact') or {}).get('path'):
                primary_targets.append((pair_id, j1_id))
            elif c4 and (c4.get('smoke') or {}).get('all_passed') and (c4.get('artifact') or {}).get('path'):
                primary_targets.append((pair_id, j4_id))

        reference_p2: dict[str, Any] | None = None
        p2_by_id: dict[str, dict[str, Any]] = {}
        started_at = dt.datetime.fromisoformat(report['started_at_utc'])
        if ref_inspector is not None:
            for idx, (_pair_id, cell_id) in enumerate(primary_targets):
                log_sys_headroom(f'before-p2-{cell_id}', out_dir)
                emlf_path = Path(phase1_by_id[cell_id]['artifact']['path'])
                is_ref = idx == 0
                try:
                    p2 = run_phase2_cell(
                        cell_id=cell_id,
                        emlf_bin=emlf_path,
                        ref_inspector_emlf=ref_inspector,
                        frozen_root=frozen_root,
                        workload=workload,
                        crate_rows=crate_rows,
                        clang=clang,
                        runtime_obj=runtime_obj,
                        libs=libs,
                        out_dir=out_dir,
                        fused_plan=fused_plan,
                        crate_cli=crate_cli,
                        prepare_shapes=prepare_shapes,
                        wall_limit_llvm=args.phase2_timeout,
                        reference=None if is_ref else reference_p2,
                        keep_program_ll=is_ref,
                    )
                except Exception as exc:
                    p2 = {
                        'id': cell_id,
                        'status': 'exception',
                        'passed': False,
                        'error': str(exc),
                        'traceback': traceback.format_exc()[-3000:],
                    }
                if is_ref and p2.get('passed'):
                    reference_p2 = p2
                report['phase2'].append(p2)
                p2_by_id[cell_id] = p2
                save_json_atomic(report_path, report)
                summary_path.write_text(render_summary_md(report), encoding='utf-8')
                log_sys_headroom(f'after-p2-{cell_id}', out_dir)

            # Secondary check: if -j4 binary differs from -j1 and job budget is ample (< 200 min elapsed),
            # also run -j4 on the full frozen cold-build if the -j1 leg finished in < 600s.
            for pair_id, j1_id, j4_id in opt_levels:
                det = report['binary_determinism'][pair_id]
                c4 = phase1_by_id.get(j4_id)
                p2_j1 = p2_by_id.get(j1_id)
                elapsed_min = (dt.datetime.now(dt.timezone.utc) - started_at).total_seconds() / 60.0
                if (
                    not det['byte_identical']
                    and j4_id not in p2_by_id
                    and c4 and (c4.get('smoke') or {}).get('all_passed') and (c4.get('artifact') or {}).get('path')
                    and p2_j1 and p2_j1.get('passed')
                    and (p2_j1.get('total_wall_seconds') or 9999) < 600
                    and elapsed_min < 200.0
                ):
                    log_sys_headroom(f'before-p2-{j4_id}', out_dir)
                    emlf_path = Path(c4['artifact']['path'])
                    try:
                        p2 = run_phase2_cell(
                            cell_id=j4_id,
                            emlf_bin=emlf_path,
                            ref_inspector_emlf=ref_inspector,
                            frozen_root=frozen_root,
                            workload=workload,
                            crate_rows=crate_rows,
                            clang=clang,
                            runtime_obj=runtime_obj,
                            libs=libs,
                            out_dir=out_dir,
                            fused_plan=fused_plan,
                            crate_cli=crate_cli,
                            prepare_shapes=prepare_shapes,
                            wall_limit_llvm=args.phase2_timeout,
                            reference=reference_p2,
                            keep_program_ll=False,
                        )
                    except Exception as exc:
                        p2 = {
                            'id': j4_id,
                            'status': 'exception',
                            'passed': False,
                            'error': str(exc),
                            'traceback': traceback.format_exc()[-3000:],
                        }
                    report['phase2'].append(p2)
                    p2_by_id[j4_id] = p2
                    save_json_atomic(report_path, report)
                    summary_path.write_text(render_summary_md(report), encoding='utf-8')
                    log_sys_headroom(f'after-p2-{j4_id}', out_dir)

        if reference_p2 is not None:
            ref_ll = Path((reference_p2.get('artifacts') or {}).get('program_ll', {}).get('path', ''))
            if ref_ll.is_file():
                ref_ll.unlink(missing_ok=True)

        report['completed_at_utc'] = utc_now()
        report['total_job_wall_seconds'] = round((dt.datetime.now(dt.timezone.utc) - started_at).total_seconds(), 3)
        report['complete'] = True
        save_json_atomic(report_path, report)

        summary_md = render_summary_md(report)
        summary_path.write_text(summary_md, encoding='utf-8')
        if args.step_summary is not None:
            with args.step_summary.open('a', encoding='utf-8') as f:
                f.write(summary_md)
        print('\n' + summary_md, flush=True)
    return 0


if __name__ == '__main__':
    sys.exit(main())
