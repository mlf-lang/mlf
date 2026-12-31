#!/usr/bin/env python3
"""Frozen cold build benchmark and deterministic gate.

Runs true cold builds of the pinned frozen MLF compiler source closure on the
same host with --jobs 1 (pinned CPU on Linux, system scheduling on Darwin), with
strict rejection of warm object/query/build cache contamination.

Modes:
  compare (PR / merge_group hard gate in ci.yml):
    1. Cold Build A (`ghc -O2`): cold-compile frozen MLF source from a fresh
       empty dir (no --object-cache, -fforce-recomp, -j1) as same-host reference.
    2. Cold Build B-base (`base` GHC-hosted -O2 emlf): live-build base/merge-base
       compiler and cold-compile frozen MLF from a fresh empty dir (--jobs 1).
    3. Cold Build B-head (`HEAD` GHC-hosted -O2 emlf): cold-compile frozen MLF
       from a fresh empty dir (--jobs 1) and enforce same-host hard gates vs base:
       - Any build, coldness, artifact, or native CLI contract failure -> FAIL
       - Deterministic GHC RTS total allocated bytes: head > base * 1.02 (+2%) -> FAIL
       - Kernel peak RSS (wait4 ru_maxrss): head > base * 1.08 (+8%) -> FAIL
       - Catastrophic wall-clock safety net: head > base * 1.20 (+20%) -> FAIL
       - Normal wall jitter (e.g. +5%..+10%) and hosted_mlf/ghc ratios -> OBSERVATIONAL

  trend (push to main / workflow_dispatch in frozen-build-benchmark.yml):
    1. Cold Build A (`ghc -O2`): cold-compile frozen MLF source.
    2. Cold Build B (`HEAD` GHC-hosted -O2 emlf): cold-compile frozen MLF source.
    3. With --include-native, Cold Build C (`HEAD` native emlf + mlfpkg):
       cold-compile the same frozen closure through the production split scheduler.
       Prepare the current checkout's native producer outside the timed window.
    Enforces build/coldness/contract checks and emits Markdown + JSON trends.

  --full-matrix adds both production split and direct planned builds for each
  producer on each requested revision. --repeats interleaves matched rounds.
"""
from __future__ import annotations

import argparse
import datetime as dt
import hashlib
import io
import json
import math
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
import types
from typing import Any

ROOT = Path(__file__).resolve().parents[3]
HERE = Path(__file__).resolve().parent
DEFAULT_CONFIG = HERE / 'config.json'

REPORT_SCHEMA = 'frozen-build-report-v1'
CONFIG_SCHEMA = 'frozen-build-config-v1'

FORBIDDEN_CACHE_NAMES = ('.mlf-build', '.queries', 'objects', 'crates')
FORBIDDEN_CACHE_SUFFIXES = ('.queries', '.mlfci', '.mlfco', '.o', '.hi')
HEX_COMMIT_RE = re.compile(r'^[0-9a-f]{40}(?:[0-9a-f]{24})?$')
SHA256_RE = re.compile(r'^[0-9a-f]{64}$')


class ColdnessError(RuntimeError):
    """Raised when a cold-build workspace or command is contaminated by cache."""


class WatchdogError(RuntimeError):
    """Raised when a bounded command exceeds wall/RSS/disk guard limits."""


class ContractError(RuntimeError):
    """Raised when build outputs, base SHA resolution, or provenance fail contracts."""


def sha256_file(path: Path) -> str:
    with Path(path).open('rb') as stream:
        return hashlib.file_digest(stream, 'sha256').hexdigest()


def load_json_unique(path: Path) -> Any:
    def unique(pairs):
        out = {}
        for key, value in pairs:
            if key in out:
                raise ValueError(f'duplicate JSON key: {key}')
            out[key] = value
        return out

    return json.loads(Path(path).read_text(encoding='utf-8'), object_pairs_hook=unique)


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


arm64 = load_module(ROOT / 'tools/shared/arm64_audit.py', 'mlf_arm64_audit')
matrix = load_module(HERE / 'matrix.py', 'mlf_frozen_matrix')
backend_matrix = load_module(HERE / 'backend_matrix.py', 'mlf_frozen_backend_matrix')
pinned_codegen = load_module(HERE / 'pinned_codegen.py', 'mlf_frozen_pinned_codegen')
round_archive = load_module(HERE / 'round_archive.py', 'mlf_frozen_round_archive')
split_run = load_module(HERE.parent / 'full-compiler' / 'split_run.py', 'frozen_native_split')


def load_repo_modules() -> tuple[Any, Any, Any, Any, Any]:
    full_compiler = ROOT / 'tools/performance/full-compiler'
    compiler_shapes = ROOT / 'tools/performance/compiler-shapes'
    for directory in (str(full_compiler), str(compiler_shapes)):
        if directory not in sys.path:
            sys.path.insert(0, directory)
    prepare_workload = load_module(full_compiler / 'prepare_workload.py', 'mlf_frozen_prepare_workload')
    fused_plan = load_module(full_compiler / 'fused_plan.py', 'mlf_frozen_fused_plan')
    crate_cli = load_module(compiler_shapes / 'crate_cli.py', 'mlf_frozen_crate_cli')
    prepare_shapes = load_module(compiler_shapes / 'prepare.py', 'mlf_frozen_prepare_shapes')
    helper = load_module(ROOT / 'tools/performance/a1-private-index/helper.py', 'mlf_frozen_helper')
    return prepare_workload, fused_plan, crate_cli, prepare_shapes, helper


def git_output(repo_root: Path, *args: str) -> str:
    proc = subprocess.run(['git', '-C', str(repo_root), *args], capture_output=True, text=True)
    if proc.returncode != 0:
        raise ContractError(f'git {" ".join(args)} failed: {proc.stderr.strip() or proc.stdout.strip()}')
    return proc.stdout.strip()


def validate_commit_sha(value: Any, label: str) -> str:
    if not isinstance(value, str) or not HEX_COMMIT_RE.fullmatch(value):
        raise ContractError(f'invalid commit SHA for {label}: {value!r}')
    return value


def resolve_base_sha(
    repo_root: Path,
    *,
    explicit_base_ref: str | None = None,
    event_name: str | None = None,
    event_path: Path | None = None,
) -> dict[str, str]:
    """Deterministically resolve the live base commit SHA across CI events and local runs."""
    head_sha = validate_commit_sha(git_output(repo_root, 'rev-parse', 'HEAD^{commit}'), 'HEAD')

    if explicit_base_ref:
        base_sha = validate_commit_sha(
            git_output(repo_root, 'rev-parse', f'{explicit_base_ref}^{{commit}}'),
            f'explicit --base-ref ({explicit_base_ref})',
        )
        return {'head_sha': head_sha, 'base_sha': base_sha, 'source': f'explicit:{explicit_base_ref}'}

    ev = event_name if event_name is not None else os.environ.get('GITHUB_EVENT_NAME', '')
    ev_path = event_path if event_path is not None else (
        Path(os.environ['GITHUB_EVENT_PATH']) if os.environ.get('GITHUB_EVENT_PATH') else None
    )

    if ev == 'pull_request':
        if ev_path is None or not ev_path.is_file():
            raise ContractError('pull_request event requires GITHUB_EVENT_PATH')
        payload = load_json_unique(ev_path)
        pr = payload.get('pull_request') or {}
        pr_base = validate_commit_sha((pr.get('base') or {}).get('sha'), 'pull_request.base.sha')
        pr_head = validate_commit_sha((pr.get('head') or {}).get('sha'), 'pull_request.head.sha')

        # GitHub Actions default checkout checks out refs/pull/<N>/merge, a synthetic
        # 2-parent merge commit M(P1=current_main, P2=pr_head). In that case HEAD
        # already incorporates P1, so P1 isolates the exact PR delta even when main
        # moved forward. When checked out directly at pr_head, use merge-base(base, HEAD).
        parents = git_output(repo_root, 'rev-list', '--parents', '-n', '1', 'HEAD').split()[1:]
        if head_sha != pr_head and len(parents) == 2 and parents[1] == pr_head:
            base_sha = validate_commit_sha(parents[0], 'pull_request.merge_first_parent')
            return {'head_sha': head_sha, 'base_sha': base_sha, 'source': 'pull_request:merge_first_parent'}
        base_sha = validate_commit_sha(
            git_output(repo_root, 'merge-base', pr_base, head_sha),
            'pull_request.merge_base',
        )
        return {'head_sha': head_sha, 'base_sha': base_sha, 'source': 'pull_request:merge_base'}

    if ev == 'merge_group':
        if ev_path is None or not ev_path.is_file():
            raise ContractError('merge_group event requires GITHUB_EVENT_PATH')
        payload = load_json_unique(ev_path)
        mg = payload.get('merge_group') or {}
        mg_base = validate_commit_sha(mg.get('base_sha'), 'merge_group.base_sha')
        resolved_base = validate_commit_sha(
            git_output(repo_root, 'rev-parse', f'{mg_base}^{{commit}}'),
            'merge_group.base_sha',
        )
        return {'head_sha': head_sha, 'base_sha': resolved_base, 'source': 'merge_group:base_sha'}

    if ev == 'push':
        if ev_path is None or not ev_path.is_file():
            raise ContractError('push event requires GITHUB_EVENT_PATH')
        payload = load_json_unique(ev_path)
        before = validate_commit_sha(payload.get('before'), 'push.before')
        if set(before) == {'0'}:
            parents = git_output(repo_root, 'rev-list', '--parents', '-n', '1', 'HEAD').split()[1:]
            if not parents:
                raise ContractError('push.before is all zeros and HEAD has no parent')
            base_sha = validate_commit_sha(parents[0], 'push.first_parent')
            return {'head_sha': head_sha, 'base_sha': base_sha, 'source': 'push:first_parent'}
        resolved_before = validate_commit_sha(
            git_output(repo_root, 'rev-parse', f'{before}^{{commit}}'),
            'push.before',
        )
        return {'head_sha': head_sha, 'base_sha': resolved_before, 'source': 'push:before'}

    # workflow_dispatch or local run fallback: merge-base with origin/main if distinct, else HEAD~1.
    for ref in ('origin/main', 'main'):
        check = subprocess.run(
            ['git', '-C', str(repo_root), 'rev-parse', '--verify', f'{ref}^{{commit}}'],
            capture_output=True,
            text=True,
        )
        if check.returncode == 0:
            mb = validate_commit_sha(git_output(repo_root, 'merge-base', ref, head_sha), f'merge-base({ref}, HEAD)')
            if mb != head_sha:
                return {'head_sha': head_sha, 'base_sha': mb, 'source': f'fallback:merge_base:{ref}'}
            break

    parents = git_output(repo_root, 'rev-list', '--parents', '-n', '1', 'HEAD').split()[1:]
    if not parents:
        raise ContractError('cannot resolve base commit: HEAD has no parent and no explicit --base-ref was given')
    base_sha = validate_commit_sha(parents[0], 'HEAD^1')
    return {'head_sha': head_sha, 'base_sha': base_sha, 'source': 'fallback:first_parent'}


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


def runtime_tree_sha256(runtime_dir: Path) -> str:
    """Compute a canonical SHA-256 across all split C runtime .c and .h files."""
    resolved_dir = Path(runtime_dir).resolve(strict=True)
    entries = sorted(
        [path.name, sha256_file(path)]
        for path in resolved_dir.iterdir()
        if path.is_file() and path.suffix in ('.c', '.h')
    )
    if not entries:
        raise ContractError(f'no runtime C/H files found under {resolved_dir}')
    payload = json.dumps(entries, separators=(',', ':')).encode('utf-8')
    return hashlib.sha256(payload).hexdigest()


def runtime_tree_sha256_from_inputs(runtime_entry: str, input_sha256: dict[str, Any]) -> str | None:
    """Recompute runtime_tree_sha256 offline from pinned input_sha256 siblings."""
    if not isinstance(runtime_entry, str) or not runtime_entry or not isinstance(input_sha256, dict):
        return None
    entry_path = Path(runtime_entry)
    if entry_path.name != 'mlf_runtime.c' or runtime_entry not in input_sha256:
        return None
    if not _is_sha256(input_sha256.get(runtime_entry)):
        return None
    runtime_dir = entry_path.parent
    entries = []
    for raw_path, digest in input_sha256.items():
        if not isinstance(raw_path, str):
            continue
        candidate = Path(raw_path)
        if candidate.parent == runtime_dir and candidate.suffix in ('.c', '.h'):
            if not _is_sha256(digest):
                return None
            entries.append([candidate.name, digest])
    if not entries:
        return None
    entries.sort()
    payload = json.dumps(entries, separators=(',', ':')).encode('utf-8')
    return hashlib.sha256(payload).hexdigest()


def ensure_cold_directory(path: Path, label: str) -> Path:
    """Create a brand-new empty directory and reject any pre-existing content."""
    target = Path(path)
    if target.exists():
        if not target.is_dir():
            raise ColdnessError(f'{label}: cold target path already exists and is not a directory: {target}')
        existing = list(target.iterdir())
        if existing:
            sample = ', '.join(sorted(p.name for p in existing)[:5])
            raise ColdnessError(f'{label}: cold directory is not empty (warm cache contamination): {target} [{sample}]')
        raise ColdnessError(f'{label}: cold directory must not pre-exist: {target}')
    target.mkdir(parents=True, exist_ok=False)
    return target.resolve()


def verify_cold_directory_clean(path: Path, label: str) -> None:
    """Reject any pre-existing cache artifacts anywhere under a cold build dir."""
    root = Path(path)
    if not root.is_dir():
        raise ColdnessError(f'{label}: expected cold directory to exist: {root}')
    contaminated: list[str] = []
    for entry in root.rglob('*'):
        rel = entry.relative_to(root)
        if entry.name in FORBIDDEN_CACHE_NAMES or entry.suffix in FORBIDDEN_CACHE_SUFFIXES:
            contaminated.append(rel.as_posix())
    if contaminated:
        raise ColdnessError(
            f'{label}: detected pre-existing cache artifacts before cold build: '
            + ', '.join(sorted(contaminated)[:8])
        )


def validate_cold_ghc_command(argv: list[str]) -> None:
    """Ensure Cold Build A invokes GHC truly cold without object cache reuse."""
    tokens = [str(x) for x in argv]
    for token in tokens:
        if token == '--object-cache' or token.startswith('--object-cache='):
            raise ColdnessError('Cold Build A forbids --object-cache')
    if '-fforce-recomp' not in tokens:
        raise ColdnessError('Cold Build A requires -fforce-recomp')
    if '-O2' not in tokens:
        raise ColdnessError('Cold Build A requires -O2')
    if '-j1' not in tokens:
        raise ColdnessError('Cold Build A requires fixed single-core -j1')


def validate_cold_mlf_command(argv: list[str], cold_dir: Path) -> None:
    """Ensure Cold Build B invokes emlf truly cold without external caches."""
    tokens = [str(x) for x in argv]
    if not tokens:
        raise ColdnessError('Cold Build B command is empty')
    cold_resolved = cold_dir.resolve()
    # tokens[0] is the compiler binary itself (which may reside under a parent
    # .mlf-build/.../setup directory). Inspect all arguments tokens[1:] strictly.
    for index, token in enumerate(tokens[1:], start=1):
        if token in ('--object-cache', '--codegen-cache', '--cache', '--cache-dir'):
            raise ColdnessError(f'Cold Build B forbids cache flag: {token}')
        if token.startswith(('--object-cache=', '--codegen-cache=', '--cache=', '--cache-dir=')):
            raise ColdnessError(f'Cold Build B forbids cache flag: {token}')
        if '.mlf-build' in token:
            candidate = Path(token)
            if not candidate.is_absolute():
                continue
            try:
                if not candidate.resolve().is_relative_to(cold_resolved):
                    raise ColdnessError(f'Cold Build B references external .mlf-build path: {token}')
            except OSError:
                raise ColdnessError(f'Cold Build B references external .mlf-build path: {token}')
        if token == '--steps' and index + 1 >= len(tokens):
            raise ColdnessError('Cold Build B --steps requires a build.plan path')


def parse_rts_machine_readable(text: str) -> dict[str, Any]:
    """Parse GHC `+RTS -t<file> --machine-readable` output."""
    if not text or not text.strip():
        raise ContractError('empty GHC RTS statistics output')
    pairs = re.findall(r'\("([^"]+)"\s*,\s*"([^"]*)"\)', text)
    if not pairs:
        raise ContractError('malformed GHC RTS machine-readable statistics: no key-value tuples found')
    raw: dict[str, str] = {}
    for key, value in pairs:
        raw[key.strip()] = value.strip()

    def req_int(*keys: str) -> int:
        for key in keys:
            if key in raw:
                return int(raw[key])
        raise ContractError(f'missing required integer RTS stat: {"/".join(keys)}')

    def opt_int(key: str, default: int = 0) -> int:
        return int(raw[key]) if key in raw else default

    def opt_float(key: str, default: float = 0.0) -> float:
        return float(raw[key]) if key in raw else default

    allocated = req_int('bytes allocated', 'allocated_bytes')
    if allocated <= 0:
        raise ContractError(f'invalid GHC RTS bytes allocated: {allocated}')

    return {
        'bytes_allocated': allocated,
        'max_live_bytes': opt_int('max_live_bytes', opt_int('max_bytes_used', 0)),
        'max_mem_in_use_bytes': opt_int('max_mem_in_use_bytes', 0),
        'peak_megabytes_allocated': opt_int('peak_megabytes_allocated', 0),
        'copied_bytes': opt_int('copied_bytes', 0),
        'num_gcs': opt_int('num_GCs', 0),
        'major_gcs': opt_int('major_gcs', 0),
        'mut_cpu_seconds': opt_float('mut_cpu_seconds', 0.0),
        'mut_wall_seconds': opt_float('mut_wall_seconds', 0.0),
        'gc_cpu_seconds': opt_float('GC_cpu_seconds', 0.0),
        'gc_wall_seconds': opt_float('GC_wall_seconds', 0.0),
        'total_cpu_seconds': opt_float('total_cpu_seconds', 0.0),
        'total_wall_seconds': opt_float('total_wall_seconds', 0.0),
        'productivity_cpu_percent': opt_float('productivity_cpu_percent', 0.0),
        'n_capabilities': opt_int('n_capabilities', 1),
    }


def aggregate_rts_stats(records: list[dict[str, Any]]) -> dict[str, Any]:
    """Aggregate GHC RTS statistics across one or more compiler invocations."""
    if not records:
        raise ContractError('cannot aggregate empty GHC RTS statistics list')
    return {
        'command_count': len(records),
        'bytes_allocated': sum(int(r['bytes_allocated']) for r in records),
        'max_live_bytes': max(int(r['max_live_bytes']) for r in records),
        'max_mem_in_use_bytes': max(int(r['max_mem_in_use_bytes']) for r in records),
        'peak_megabytes_allocated': max(int(r['peak_megabytes_allocated']) for r in records),
        'copied_bytes': sum(int(r['copied_bytes']) for r in records),
        'num_gcs': sum(int(r['num_gcs']) for r in records),
        'major_gcs': sum(int(r['major_gcs']) for r in records),
        'mut_cpu_seconds': round(sum(float(r['mut_cpu_seconds']) for r in records), 6),
        'mut_wall_seconds': round(sum(float(r['mut_wall_seconds']) for r in records), 6),
        'gc_cpu_seconds': round(sum(float(r['gc_cpu_seconds']) for r in records), 6),
        'gc_wall_seconds': round(sum(float(r['gc_wall_seconds']) for r in records), 6),
        'total_cpu_seconds': round(sum(float(r['total_cpu_seconds']) for r in records), 6),
        'total_wall_seconds': round(sum(float(r['total_wall_seconds']) for r in records), 6),
    }


def benchmark_env(extra: dict[str, str] | None = None) -> dict[str, str]:
    env = {
        **os.environ,
        'GHC_ENVIRONMENT': '-',
        'LC_ALL': 'C.UTF-8',
        'OMP_NUM_THREADS': '1',
        'OPENBLAS_NUM_THREADS': '1',
        'MAKEFLAGS': '-j1',
        'PYTHONDONTWRITEBYTECODE': '1',
    }
    env.pop('GHCRTS', None)
    for key in list(env):
        if key.startswith('MLF_DIAGNOSTIC_') or key in (
                'MLF_CRATE_PROFILE', 'MLF_QUERY_PROFILE', 'MLF_NCG_PHASES', 'MLF_NCG_PROFILE'):
            del env[key]
    if extra:
        env.update(extra)
    return env


def _parse_linux_proc_stat(stat_text: str) -> tuple[str, int, int, int] | None:
    """Parse Linux /proc/<pid>/stat -> (state, pgrp, sid, rss_pages)."""
    _, sep, tail = stat_text.rpartition(')')
    if not sep:
        return None
    fields = tail.split()
    if len(fields) < 22:
        return None
    try:
        return fields[0], int(fields[2]), int(fields[3]), int(fields[21])
    except ValueError:
        return None


def _iter_linux_proc_stats(proc_root: Path = Path('/proc')):
    """Yield (pid, (state, pgrp, sid, rss_pages)) from proc_root without UTF-8 assumptions."""
    for entry in proc_root.iterdir():
        if not entry.name.isdigit():
            continue
        try:
            raw = (entry / 'stat').read_bytes().decode('latin-1')
            parsed = _parse_linux_proc_stat(raw)
        except (OSError, ValueError, UnicodeError):
            continue
        if parsed is not None:
            yield int(entry.name), parsed


def _ps_group_rows(ps_output: str, pgid: int, *, getsid_fn: Any = None):
    """Parse POSIX `ps -axo pid=,pgid=,stat=` output for live non-zombie members of pgid/session."""
    for line in ps_output.splitlines():
        parts = line.split()
        if len(parts) < 3:
            continue
        try:
            pid, proc_pgid = int(parts[0]), int(parts[1])
        except ValueError:
            continue
        state = parts[2]
        # Exclude zombie (Z) and Darwin transient exiting (?E) processes.
        if 'Z' in state or (state.startswith('?') and 'E' in state):
            continue
        if proc_pgid == pgid:
            yield pid, parts
            continue
        if getsid_fn is not None:
            try:
                if getsid_fn(pid) == pgid:
                    yield pid, parts
            except (ProcessLookupError, PermissionError, OSError):
                continue


def _parse_ps_group_pids(ps_output: str, pgid: int, *, getsid_fn: Any = None) -> list[int]:
    return [pid for pid, _ in _ps_group_rows(ps_output, pgid, getsid_fn=getsid_fn)]


def _ps_group_rss_bytes(ps_output: str, pgid: int, *, getsid_fn: Any = None) -> int:
    # macOS ps reports KiB, unlike wait4's ru_maxrss in bytes. Count child
    # process groups in the same session, even after their leader has exited.
    total = 0
    for pid, fields in _ps_group_rows(ps_output, pgid, getsid_fn=getsid_fn):
        if len(fields) != 4 or not fields[3].isdigit():
            raise WatchdogError(f'invalid ps RSS for PID {pid}')
        total += int(fields[3]) * 1024
    return total


def darwin_arm64() -> bool:
    return sys.platform == 'darwin' and platform.machine() == 'arm64'


def direct_ncg_target() -> str | None:
    if darwin_arm64():
        return 'darwin-arm64'
    return arm64.host_target(platform.system(), platform.machine())


def supported_native_cpu(pin_cpu: int | None) -> bool:
    return ((sys.platform == 'linux' and _is_nonneg_int(pin_cpu))
            or (darwin_arm64() and pin_cpu is None))


def proc_group_rss_bytes(pgid: int, *, proc_root: Path | None = None) -> int:
    if proc_root is None and sys.platform == 'darwin':
        snapshot = subprocess.check_output(['/bin/ps', '-axo', 'pid=,pgid=,stat=,rss='], text=True)
        return _ps_group_rss_bytes(snapshot, pgid, getsid_fn=os.getsid)
    if proc_root is None and sys.platform != 'linux':
        return 0
    total = 0
    page_size = os.sysconf('SC_PAGE_SIZE')
    for _pid, (state, pgrp, sid, rss_pages) in _iter_linux_proc_stats(proc_root or Path('/proc')):
        if state == 'Z':
            continue
        if pgrp == pgid or sid == pgid:
            total += rss_pages * page_size
    return total


def live_group_pids(pgid: int, *, proc_root: Path | None = None) -> list[int]:
    """Return all live (non-zombie) PIDs belonging to process group or session pgid."""
    if proc_root is not None or sys.platform == 'linux':
        pids: list[int] = []
        for pid, (state, pgrp, sid, _) in _iter_linux_proc_stats(proc_root or Path('/proc')):
            if state == 'Z':
                continue
            if pgrp == pgid or sid == pgid:
                pids.append(pid)
        return pids
    if os.name != 'posix':
        return []
    ps_bin = '/bin/ps' if Path('/bin/ps').is_file() else (shutil.which('ps') or 'ps')
    res = subprocess.run([ps_bin, '-axo', 'pid=,pgid=,stat='], capture_output=True, text=True)
    if res.returncode != 0:
        return []
    return _parse_ps_group_pids(res.stdout, pgid, getsid_fn=getattr(os, 'getsid', None))


def terminate_process_group(pgid: int, *, grace_seconds: float = 0.5) -> int:
    """Clean up all remaining live processes in pgid/session (SIGTERM -> wait -> SIGKILL)."""
    initial = live_group_pids(pgid)
    if not initial:
        return 0
    try:
        os.killpg(pgid, signal.SIGTERM)
    except (ProcessLookupError, PermissionError):
        pass
    for pid in initial:
        try:
            os.kill(pid, signal.SIGTERM)
        except (ProcessLookupError, PermissionError):
            pass
    deadline = time.monotonic() + grace_seconds
    while time.monotonic() < deadline:
        if not live_group_pids(pgid):
            return len(initial)
        time.sleep(0.05)
    remaining = live_group_pids(pgid)
    if remaining:
        try:
            os.killpg(pgid, signal.SIGKILL)
        except (ProcessLookupError, PermissionError):
            pass
        for pid in remaining:
            try:
                os.kill(pid, signal.SIGKILL)
            except (ProcessLookupError, PermissionError):
                pass
        kill_deadline = time.monotonic() + 1.0
        while time.monotonic() < kill_deadline:
            if not live_group_pids(pgid):
                break
            time.sleep(0.05)
    still_alive = live_group_pids(pgid)
    if still_alive:
        raise WatchdogError(f'process group {pgid} still has live descendants after SIGKILL: {still_alive}')
    return len(initial)


def kill_process_group(pgid: int) -> int:
    return terminate_process_group(pgid)


def run_bounded_command(
    name: str,
    argv: list[str],
    *,
    cwd: Path,
    stdout_path: Path,
    stderr_path: Path,
    env: dict[str, str],
    wall_seconds: int,
    process_tree_rss_limit_bytes: int,
    address_space_limit_bytes: int,
    disk_free_floor_bytes: int,
    pin_cpu: int | None = None,
) -> dict[str, Any]:
    """Execute one command in an isolated process group with watchdog and wait4 stats."""
    argv_str = [str(x) for x in argv]
    disk_free = shutil.disk_usage(cwd).free
    if disk_free < disk_free_floor_bytes:
        raise WatchdogError(f'{name}: disk free {disk_free} below floor {disk_free_floor_bytes}')

    def preexec() -> None:
        os.setsid()
        if pin_cpu is not None and hasattr(os, 'sched_setaffinity'):
            os.sched_setaffinity(0, {pin_cpu})
        if sys.platform == 'linux':
            if address_space_limit_bytes > 0:
                resource.setrlimit(resource.RLIMIT_AS, (address_space_limit_bytes, address_space_limit_bytes))
            if wall_seconds > 0:
                cpu_limit = max(wall_seconds + 30, int(wall_seconds * 1.1))
                resource.setrlimit(resource.RLIMIT_CPU, (cpu_limit, cpu_limit))

    stdout_path.parent.mkdir(parents=True, exist_ok=True)
    stderr_path.parent.mkdir(parents=True, exist_ok=True)
    sampled_peak_rss = 0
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
                if elapsed >= wall_seconds:
                    reason = f'wall-time limit exceeded ({elapsed:.1f}s >= {wall_seconds}s)'
                    break
                if process_tree_rss_limit_bytes > 0 and rss > process_tree_rss_limit_bytes:
                    reason = f'process-tree RSS limit exceeded ({rss} > {process_tree_rss_limit_bytes})'
                    break
                if shutil.disk_usage(cwd).free < disk_free_floor_bytes:
                    reason = 'disk free floor breached during execution'
                    break
                time.sleep(0.1)
            if reason is not None:
                cleaned_descendants = terminate_process_group(pgid)
                try:
                    _, status, rusage = os.wait4(proc.pid, 0)
                    returncode = os.waitstatus_to_exitcode(status)
                    proc.returncode = returncode
                    usage = rusage
                except ChildProcessError:
                    proc.returncode = -signal.SIGKILL
        except BaseException:
            terminate_process_group(pgid)
            try:
                _, status, _ = os.wait4(proc.pid, 0)
                proc.returncode = os.waitstatus_to_exitcode(status)
            except ChildProcessError:
                proc.returncode = -signal.SIGKILL
            raise
        finally:
            # Always clean up the entire process group / session on normal exit too,
            # so background descendants cannot leak into subsequent cold-build legs.
            cleaned_descendants += terminate_process_group(pgid)

    wall_s = (time.perf_counter_ns() - start_ns) / 1e9
    user_s = usage.ru_utime if usage is not None else 0.0
    sys_s = usage.ru_stime if usage is not None else 0.0
    rss_scale = 1 if sys.platform == 'darwin' else 1024
    max_rss_bytes = int(usage.ru_maxrss * rss_scale) if usage is not None else 0

    record = {
        'name': name,
        'argv': argv_str,
        'exit_code': returncode,
        'wall_seconds': round(wall_s, 6),
        'user_seconds': round(user_s, 6),
        'system_seconds': round(sys_s, 6),
        'cpu_seconds': round(user_s + sys_s, 6),
        'max_rss_bytes': max_rss_bytes,
        'sampled_process_tree_peak_rss_bytes': max(sampled_peak_rss, max_rss_bytes),
        'cleaned_descendants': cleaned_descendants,
        'stdout': str(stdout_path),
        'stderr': str(stderr_path),
        'watchdog_reason': reason,
    }
    if reason is not None:
        raise WatchdogError(f'{name}: {reason}')
    return record


def extract_git_commit(repo_root: Path, commit: str, dest: Path) -> Path:
    dest.mkdir(parents=True, exist_ok=False)
    proc = subprocess.run(['git', '-C', str(repo_root), 'archive', '--format=tar', commit], capture_output=True)
    if proc.returncode != 0:
        raise ContractError(
            f'failed to archive commit {commit}: {proc.stderr.decode("utf-8", errors="replace").strip()}'
        )
    with tarfile.open(fileobj=io.BytesIO(proc.stdout), mode='r:') as tf:
        tf.extractall(dest, filter='data')
    return dest.resolve(strict=True)


def materialize_frozen_source(
    repo_root: Path,
    commit: str,
    dest: Path,
    *,
    prepare_workload: Any,
    fused_plan: Any,
    expected_frozen: dict[str, Any],
) -> tuple[Path, dict[str, Any], list[dict[str, Any]], str]:
    """Extract pinned frozen source via git archive and verify cryptographic identity."""
    resolved_dest = extract_git_commit(repo_root, commit, dest)
    workload = prepare_workload.freeze(resolved_dest, commit)
    rows, manifests = fused_plan.partition(resolved_dest, workload)
    tree_sha = compute_workload_tree_sha256(resolved_dest, workload, manifests)

    if workload['entry'] != expected_frozen['entry']:
        raise ContractError(f"frozen entry mismatch: {workload['entry']} != {expected_frozen['entry']}")
    if workload['module_count'] != expected_frozen['module_count']:
        raise ContractError(
            f"frozen module count mismatch: {workload['module_count']} != {expected_frozen['module_count']}"
        )
    if workload['source_bytes'] != expected_frozen['source_bytes']:
        raise ContractError(
            f"frozen source bytes mismatch: {workload['source_bytes']} != {expected_frozen['source_bytes']}"
        )
    if len(rows) != expected_frozen['crate_count']:
        raise ContractError(f"frozen crate count mismatch: {len(rows)} != {expected_frozen['crate_count']}")
    if tree_sha != expected_frozen['workload_tree_sha256']:
        raise ContractError(
            f"frozen workload tree SHA-256 mismatch: {tree_sha} != {expected_frozen['workload_tree_sha256']}"
        )
    return resolved_dest, workload, rows, tree_sha


def build_base_producer(
    *,
    base_sha: str,
    work_dir: Path,
    ghc: Path,
    cc: Path,
    helper: Any,
    base_source: Path,
    ghc_jobs: int = 1,
) -> tuple[Path, Path, dict[str, Any]]:
    """Build an authenticated O2 GHC-hosted producer from the selected base."""
    base_producer = work_dir / 'base-producer'
    log_path = work_dir / 'base-producer-build.log'
    cmd = [
        sys.executable,
        '-B',
        str(base_source / 'tools/shared/build.py'),
        '--bootstrap-only',
        '--optimization',
        '2',
        '--ghc',
        str(ghc),
        '--cc',
        str(cc),
        '--build-dir',
        str(base_producer),
    ]
    # Only prepare the live tool here. Older bases have a serial-only driver.
    if type(ghc_jobs) is not int or ghc_jobs not in (1, 2, 4):
        raise ContractError('invalid producer job count')
    if ghc_jobs != 1:
        help_text = subprocess.check_output(
            [*cmd[:3], '--help'], cwd=base_source, env=benchmark_env(), text=True, timeout=30,
        )
        if '--ghc-jobs' in help_text:
            cmd.extend(['--ghc-jobs', str(ghc_jobs)])
    print(f'+ building live base O2 producer at {base_sha[:12]} ...', flush=True)
    start = time.monotonic()
    with log_path.open('wb') as log_f:
        res = subprocess.run(cmd, cwd=str(base_source), env=benchmark_env(), stdout=log_f, stderr=subprocess.STDOUT)
    elapsed = time.monotonic() - start
    if res.returncode != 0:
        tail = log_path.read_text(encoding='utf-8', errors='replace')[-6000:]
        raise ContractError(f'live base producer build failed at {base_sha} (rc={res.returncode}):\n{tail}')
    print(f'live base O2 producer built in {elapsed:.1f}s ({base_sha[:12]})', flush=True)
    auth = helper.authenticate(base_producer, base_source)
    return base_source, base_producer.resolve(strict=True), auth


_GHC_DIR_FLAGS = ('-odir', '-hidir', '-outputdir', '-stubdir', '-hiedir', '-dumpdir', '-hpcdir')
_OMITTED_MAIN_OBJECTS = frozenset(('objects/Main.o', 'objects/Main.hi', 'objects/Main.hie'))


def _ghcrts_stats_env(stats_path: Path, cwd: Path) -> dict[str, str]:
    """Pass -t<relname> in GHCRTS so spaces in parent directory paths are never split by GHC RTS."""
    if stats_path.parent.resolve() != cwd.resolve():
        raise ContractError(f'RTS stats path {stats_path} must reside directly inside cwd {cwd}')
    if not stats_path.name or any(ch.isspace() for ch in stats_path.name):
        raise ContractError(f'RTS stats filename must be non-empty and whitespace-free: {stats_path.name!r}')
    return benchmark_env({'GHCRTS': f'-t{stats_path.name} --machine-readable'})


def _find_link_emlf_command(receipt: dict[str, Any]) -> tuple[list[str], str | None]:
    """Locate the exact `ghc --make ... -o .../emlf` command recorded in receipt['commands']."""
    for entry in receipt.get('commands') or []:
        if not isinstance(entry, dict):
            continue
        raw_argv = entry.get('argv')
        if not isinstance(raw_argv, list) or not raw_argv:
            continue
        argv = [str(x) for x in raw_argv]
        if '--make' not in argv:
            continue
        for idx, token in enumerate(argv):
            if token == '-o' and idx + 1 < len(argv) and Path(argv[idx + 1]).name == 'emlf':
                cwd = entry.get('cwd')
                return argv, str(cwd) if isinstance(cwd, str) and cwd else None
    raise ContractError("authenticated producer receipt is missing a '--make' link-emlf command")


def _rewrite_link_emlf_argv(orig_argv: list[str], rts_objects: Path, emlf_rts: Path) -> list[str]:
    """Replay link-emlf verbatim, redirecting only output dirs, -rtsopts=all, and -o."""
    rewritten: list[str] = []
    replaced_rtsopts = False
    replaced_output = False
    seen_dirs: set[str] = set()
    i = 0
    while i < len(orig_argv):
        token = orig_argv[i]
        if token in _GHC_DIR_FLAGS:
            if i + 1 >= len(orig_argv):
                raise ContractError(f'link-emlf command has dangling {token} flag')
            rewritten.extend([token, str(rts_objects)])
            seen_dirs.add(token)
            i += 2
            continue
        attached_dir = next((flag for flag in _GHC_DIR_FLAGS if token.startswith(flag) and len(token) > len(flag)), None)
        if attached_dir is not None:
            rewritten.append(f'{attached_dir}{rts_objects}')
            seen_dirs.add(attached_dir)
            i += 1
            continue
        if token in ('-rtsopts', '-no-rtsopts') or token.startswith('-rtsopts='):
            rewritten.append('-rtsopts=all')
            replaced_rtsopts = True
            i += 1
            continue
        if token == '-o':
            if i + 1 >= len(orig_argv):
                raise ContractError('link-emlf command has dangling -o flag')
            rewritten.extend(['-o', str(emlf_rts)])
            replaced_output = True
            i += 2
            continue
        rewritten.append(token)
        i += 1
    if not replaced_output:
        raise ContractError('link-emlf command is missing -o output target')
    if '-odir' not in seen_dirs and '-outputdir' not in seen_dirs:
        rewritten.extend(['-odir', str(rts_objects)])
    if '-hidir' not in seen_dirs and '-outputdir' not in seen_dirs:
        rewritten.extend(['-hidir', str(rts_objects)])
    if not replaced_rtsopts:
        rewritten.append('-rtsopts=all')
    return rewritten


def _mirror_producer_objects(producer: Path, receipt: dict[str, Any], dest: Path) -> None:
    """Copy verified producer objects into dest (preserving mtimes), excluding Main.{o,hi,hie}."""
    objects_dir = (producer / 'objects').resolve(strict=True)
    object_inputs = receipt.get('object_inputs')
    if not isinstance(object_inputs, dict) or not object_inputs:
        raise ContractError('authenticated producer receipt is missing object_inputs')
    dest_resolved = dest.resolve()
    dest_resolved.mkdir(parents=True, exist_ok=False)
    for rel_key in sorted(object_inputs):
        rel_path = Path(rel_key)
        if rel_path.is_absolute() or '..' in rel_path.parts or not rel_path.parts or rel_path.parts[0] != 'objects':
            raise ContractError(f'invalid producer object key: {rel_key}')
        norm_key = rel_path.as_posix()
        if norm_key in _OMITTED_MAIN_OBJECTS:
            continue
        src_path = (producer / rel_path).resolve(strict=True)
        if not src_path.is_relative_to(objects_dir):
            raise ContractError(f'producer object escapes objects directory: {rel_key}')
        if sha256_file(src_path) != object_inputs[rel_key]:
            raise ContractError(f'authenticated producer object mismatch: {rel_key}')
        logical_rel = rel_path.relative_to('objects')
        dst_path = (dest_resolved / logical_rel).resolve()
        if not dst_path.is_relative_to(dest_resolved):
            raise ContractError(f'mirrored object escapes destination directory: {rel_key}')
        dst_path.parent.mkdir(parents=True, exist_ok=True)
        shutil.copy2(src_path, dst_path)


def _verify_producer_unmodified(label: str, producer: Path, receipt_sha_before: str, receipt: dict[str, Any]) -> None:
    """Verify receipt.json, every recorded object_inputs digest, and absence of extra files in objects/."""
    if sha256_file(producer / 'receipt.json') != receipt_sha_before:
        raise ContractError(f'authenticated {label} producer receipt changed during benchmark')
    objects_dir = (producer / 'objects').resolve(strict=True)
    object_inputs = receipt.get('object_inputs')
    if not isinstance(object_inputs, dict) or not object_inputs:
        raise ContractError(f'authenticated {label} producer receipt is missing object_inputs')
    expected_keys: set[str] = set()
    for rel_key, expected_digest in object_inputs.items():
        rel_path = Path(rel_key)
        if rel_path.is_absolute() or '..' in rel_path.parts or not rel_path.parts or rel_path.parts[0] != 'objects':
            raise ContractError(f'invalid {label} producer object key: {rel_key}')
        obj_path = (producer / rel_path).resolve(strict=True)
        if not obj_path.is_relative_to(objects_dir):
            raise ContractError(f'{label} producer object escapes objects directory: {rel_key}')
        if sha256_file(obj_path) != expected_digest:
            raise ContractError(f'authenticated {label} producer object mutated during benchmark: {rel_key}')
        expected_keys.add(rel_path.as_posix())
    actual_keys = {
        str(p.relative_to(producer).as_posix())
        for p in objects_dir.rglob('*')
        if p.is_file()
    }
    extra = sorted(actual_keys - expected_keys)
    if extra:
        raise ContractError(f'authenticated {label} producer gained unexpected files in objects/: {extra[:5]}')


def build_rts_enabled_emlf(
    *,
    source_root: Path,
    producer: Path,
    receipt: dict[str, Any],
    setup_dir: Path,
) -> Path:
    """Re-link emlf with -rtsopts=all by replaying receipt's exact link-emlf command.

    Mirrors verified <producer>/objects into <setup_dir>/rts-objects (omitting Main.o/.hi)
    and replays the exact `ghc --make` link-emlf command from receipt['commands'] with ONLY
    output dirs, -rtsopts=all, and -o redirected. Never filters GHC flags, never scans .o
    dependencies manually, and never mutates <producer>.
    """
    source_resolved = source_root.resolve(strict=True)
    orig_argv, recorded_cwd = _find_link_emlf_command(receipt)

    rts_objects = (setup_dir / 'rts-objects').resolve()
    bin_dir = (setup_dir / 'bin').resolve()
    bin_dir.mkdir(parents=True, exist_ok=False)
    _mirror_producer_objects(producer, receipt, rts_objects)

    emlf_rts = bin_dir / 'emlf-rts'
    link_cmd = _rewrite_link_emlf_argv(orig_argv, rts_objects, emlf_rts)
    run_cwd = Path(recorded_cwd).resolve(strict=True) if (recorded_cwd and Path(recorded_cwd).is_dir()) else source_resolved
    subprocess.run(link_cmd, cwd=str(run_cwd), env=benchmark_env(), check=True)

    probe_stats = setup_dir / 'probe.rts.stats'
    probe = subprocess.run(
        [str(emlf_rts), '--implementation-identity'],
        cwd=str(setup_dir),
        env=_ghcrts_stats_env(probe_stats, setup_dir),
        capture_output=True,
        text=True,
        check=True,
    )
    if probe.stdout.strip() != 'MLF/shared-haskell-v1 GHC':
        raise ContractError(f'unexpected emlf-rts identity: {probe.stdout.strip()!r}')
    parse_rts_machine_readable(probe_stats.read_text(encoding='utf-8'))
    return emlf_rts


def prepare_frozen_host_package(
    *,
    frozen_root: Path,
    ghc: Path,
    cc: Path,
    setup_dir: Path,
    prepare_shapes: Any,
) -> Path:
    """Build private mlf-shape-primitives package DB from frozen_root for Cold Build A."""
    frozen_c = setup_dir / 'frozen-c'
    frozen_c.mkdir(parents=True, exist_ok=False)
    for label, source in [
        ('host', frozen_root / 'host/ghc/cbits/host.c'),
        ('supervisor', frozen_root / 'runtime/mlf_process_supervisor.c'),
    ]:
        subprocess.run(
            [str(cc), '-O2', '-std=c11', f'-I{frozen_root / "runtime"}', '-c', str(source), '-o', str(frozen_c / f'{label}.o')],
            cwd=str(setup_dir),
            env=benchmark_env(),
            check=True,
        )

    def run_prep(name: str, argv: list[Any]) -> None:
        log = setup_dir / f'prep-{name}.log'
        with log.open('wb') as stream:
            res = subprocess.run([str(x) for x in argv], cwd=str(setup_dir), env=benchmark_env(), stdout=stream, stderr=subprocess.STDOUT)
        if res.returncode != 0:
            tail = log.read_text(encoding='utf-8', errors='replace')[-4000:]
            raise ContractError(f'setup step {name} failed (rc={res.returncode}):\n{tail}')

    deps_dir = setup_dir / 'frozen-host-deps'
    return prepare_shapes.prepare_host_package(
        ghc, frozen_root, frozen_c, deps_dir, run_prep, expose_host_io=True
    )


def prepare_mlf_producer_setup(
    *,
    source_root: Path,
    producer: Path,
    receipt: dict[str, Any],
    setup_dir: Path,
    clang: Path,
    crate_cli: Any,
    prepare_shapes: Any,
) -> dict[str, Any]:
    """Prepare one producer's runtime.o, checked builtin pair, and emlf-rts binary."""
    setup_dir.mkdir(parents=True, exist_ok=False)

    def run_prep(name: str, argv: list[Any]) -> None:
        log = setup_dir / f'prep-{name}.log'
        with log.open('wb') as stream:
            res = subprocess.run([str(x) for x in argv], cwd=str(setup_dir), env=benchmark_env(), stdout=stream, stderr=subprocess.STDOUT)
        if res.returncode != 0:
            tail = log.read_text(encoding='utf-8', errors='replace')[-4000:]
            raise ContractError(f'setup step {name} failed (rc={res.returncode}):\n{tail}')

    cflags = prepare_shapes.runtime_cflags()
    libs = shlex.split(subprocess.check_output(['pkg-config', '--libs', 'gmp'], text=True))
    runtime_obj = setup_dir / 'runtime.o'
    run_prep('runtime', prepare_shapes.runtime_command(clang, source_root, cflags, runtime_obj))

    protocol = crate_cli.detect(producer / 'bin/emlf')
    builtin_work = setup_dir / 'builtin-work'
    builtin_work.mkdir(parents=True, exist_ok=False)
    fixture = builtin_work / 'Fixture.emlf'
    fixture.write_text('module Fixture where\nvalue = 42\n', encoding='utf-8')
    builtin_prefix = setup_dir / 'builtin'
    queries = builtin_work / 'queries'
    queries.mkdir()
    spec = builtin_work / 'fixture.spec'
    spec.write_text(
        prepare_shapes.pack([
            'MLF-CRATE-1',
            'frozen-build/builtin',
            '',
            'false',
            prepare_shapes.pack([prepare_shapes.pack(['Fixture', str(fixture)])]),
            '',
            str(queries),
            str(builtin_prefix),
        ]),
        encoding='utf-8',
    )
    run_prep(
        'prepare-builtin',
        [producer / 'bin/emlf', *crate_cli.stage(protocol, 'checked'), spec, '-o', builtin_work / 'fixture'],
    )
    report = load_json_unique(Path(str(builtin_work / 'fixture') + '.queries'))
    if (
        report.get('inferred_groups') != 1
        or report.get('reused_groups') != 0
        or any(g.get('cached') is not False for g in report.get('groups', []))
    ):
        raise ContractError('fixed builtin preparation did not infer exactly 1 fresh group')
    for suffix in ('.mlfci', '.mlfco'):
        if not Path(str(builtin_prefix) + suffix).is_file():
            raise ContractError(f'missing prepared builtin artifact: {builtin_prefix}{suffix}')

    emlf_rts = build_rts_enabled_emlf(
        source_root=source_root,
        producer=producer,
        receipt=receipt,
        setup_dir=setup_dir,
    )

    return {
        'clang': str(clang),
        'runtime_obj': str(runtime_obj),
        'libs': libs,
        'builtin_prefix': str(builtin_prefix),
        'crate_cli': protocol,
        'emlf_rts': str(emlf_rts),
        'emlf_rts_sha256': sha256_file(emlf_rts),
    }


def verify_ghc_cold_compilation_log(log_text: str, frozen_root: Path, workload: dict[str, Any], wrapper: Path, cold_dir: Path) -> tuple[int, int]:
    """Verify GHC freshly compiled every frozen shared module plus Main (0 reused)."""
    expected = {row['module']: str(Path(row['source']).resolve(strict=True)) for row in workload['modules']}
    expected['Main'] = str(wrapper.resolve(strict=True))
    compiled: list[tuple[str, str]] = []
    for name, raw_path in re.findall(r'Compiling\s+([\w.]+)\s+\(\s*([^,\n]+),', log_text):
        p = Path(raw_path.strip())
        if not p.is_absolute():
            p = cold_dir / p
        compiled.append((name, str(p.resolve())))
    skipped = re.findall(r'Skipping\s+([\w.]+)\s+\(', log_text)
    if skipped:
        raise ColdnessError(f'Cold Build A reused cached modules (GHC Skipping): {", ".join(skipped[:5])}')
    if len(compiled) != len(expected) or dict(compiled) != expected:
        missing = sorted(set(expected) - set(dict(compiled)))
        extra = sorted(set(dict(compiled)) - set(expected))
        raise ColdnessError(
            f'Cold Build A did not freshly compile exact frozen closure: '
            f'compiled={len(compiled)} expected={len(expected)} missing={missing[:5]} extra={extra[:5]}'
        )
    return len(workload['modules']), 0


def check_cli_contract(binary: Path, expected_identity: str, cwd: Path) -> dict[str, str]:
    ver = subprocess.run([str(binary), '--version'], cwd=str(cwd), env=benchmark_env(), capture_output=True, text=True, timeout=30)
    ident = subprocess.run([str(binary), '--implementation-identity'], cwd=str(cwd), env=benchmark_env(), capture_output=True, text=True, timeout=30)
    if ver.returncode != 0 or ver.stdout != 'emlf 0.3.0\n':
        raise ContractError(f'{binary}: --version failed (rc={ver.returncode}, out={ver.stdout!r})')
    if ident.returncode != 0 or ident.stdout != expected_identity + '\n':
        raise ContractError(f'{binary}: --implementation-identity mismatch (rc={ident.returncode}, out={ident.stdout!r})')
    return {'version': ver.stdout.strip(), 'implementation_identity': ident.stdout.strip()}


def run_cold_build_a_ghc(
    *,
    frozen_root: Path,
    workload: dict[str, Any],
    ghc: Path,
    package_db: Path,
    cold_dir: Path,
    gate_cfg: dict[str, Any],
    pin_cpu: int | None,
) -> dict[str, Any]:
    """Cold Build A: ghc -O2 compiling frozen MLF source from a fresh empty dir."""
    verify_cold_directory_clean(cold_dir, 'cold-a-ghc')
    objects_dir = cold_dir / 'objects'
    objects_dir.mkdir(exist_ok=False)

    manifest = load_json_unique(frozen_root / 'shared-sources.json')
    roots = [str((frozen_root / root).resolve(strict=True)) for root in manifest['source_roots'] if root != 'host/ghc']
    wrapper = (frozen_root / 'host/ghc/app/emlf/Main.hs').resolve(strict=True)
    binary = cold_dir / 'emlf'
    rts_stats_path = cold_dir / 'ghc.rts.stats'

    argv = [
        str(ghc),
        '--make',
        '-j1',
        '-O2',
        '-fforce-recomp',
        '-fpedantic-bottoms',
        '-fno-state-hack',
        '-v',
        '-package-env',
        '-',
        '-clear-package-db',
        '-global-package-db',
        '-package-db',
        str(package_db),
        '-no-user-package-db',
        '-hide-all-packages',
        '-package',
        'base',
        '-package',
        'mlf-shape-primitives',
        '-i',
        *['-i' + root for root in roots],
        '-odir',
        str(objects_dir),
        '-hidir',
        str(objects_dir),
        '-rtsopts=ignoreAll',
        '-o',
        str(binary),
        str(wrapper),
        '+RTS',
        f'-t{rts_stats_path.name}',
        '--machine-readable',
        '-RTS',
    ]
    validate_cold_ghc_command(argv)

    stage = run_bounded_command(
        'ghc-o2-cold',
        argv,
        cwd=cold_dir,
        stdout_path=cold_dir / 'ghc.stdout',
        stderr_path=cold_dir / 'ghc.stderr',
        env=benchmark_env(),
        wall_seconds=int(gate_cfg['wall_limit_seconds_per_leg']),
        process_tree_rss_limit_bytes=int(gate_cfg['process_tree_rss_limit_mib']) * 1024**2,
        address_space_limit_bytes=int(gate_cfg['address_space_limit_mib']) * 1024**2,
        disk_free_floor_bytes=int(gate_cfg['disk_free_floor_mib']) * 1024**2,
        pin_cpu=pin_cpu,
    )
    if stage['exit_code'] != 0:
        raise ContractError(f"Cold Build A (ghc -O2) failed with exit code {stage['exit_code']}")
    if not binary.is_file():
        raise ContractError('Cold Build A did not produce emlf binary')

    log_text = (cold_dir / 'ghc.stdout').read_text(encoding='utf-8', errors='replace') + '\n' + (
        cold_dir / 'ghc.stderr'
    ).read_text(encoding='utf-8', errors='replace')
    fresh_modules, reused_modules = verify_ghc_cold_compilation_log(log_text, frozen_root, workload, wrapper, cold_dir)
    cli = check_cli_contract(binary, 'MLF/shared-haskell-v1 GHC', cold_dir)
    rts = aggregate_rts_stats([parse_rts_machine_readable(rts_stats_path.read_text(encoding='utf-8'))])

    return {
        'passed': True,
        'cold_dir': str(cold_dir),
        'cpu_pinned': pin_cpu,
        'jobs': 1,
        'fresh_shared_modules': fresh_modules,
        'fresh_host_wrappers': 1,
        'reused_modules': reused_modules,
        'wall_seconds': stage['wall_seconds'],
        'user_seconds': stage['user_seconds'],
        'system_seconds': stage['system_seconds'],
        'cpu_seconds': stage['cpu_seconds'],
        'peak_rss_bytes': stage['max_rss_bytes'],
        'sampled_process_tree_peak_rss_bytes': stage['sampled_process_tree_peak_rss_bytes'],
        'rts': rts,
        'artifacts': {
            'emlf': {
                'path': str(binary),
                'bytes': binary.stat().st_size,
                'sha256': sha256_file(binary),
            }
        },
        'cli_checks': cli,
        'stages': [stage],
    }


def run_cold_build_direct_mlf(
    *,
    label: str,
    commit_sha: str,
    workload: dict[str, Any],
    crate_rows: list[dict[str, Any]],
    producer: Path,
    setup: dict[str, Any],
    cold_dir: Path,
    gate_cfg: dict[str, Any],
    pin_cpu: int | None,
    fused_plan: Any,
    crate_cli: Any,
    native_setup: dict[str, Any] | None = None,
) -> dict[str, Any]:
    """Direct plan for either producer. The hosted tool also reads back both lanes' interfaces."""
    verify_cold_directory_clean(cold_dir, label)
    crates, specs = fused_plan.write_plan(cold_dir, crate_rows, workload['entry'], setup['builtin_prefix'])

    wall_limit = int(gate_cfg['wall_limit_seconds_per_leg'])
    rss_limit = int(gate_cfg['process_tree_rss_limit_mib']) * 1024**2
    as_limit = int(gate_cfg['address_space_limit_mib']) * 1024**2
    disk_floor = int(gate_cfg['disk_free_floor_mib']) * 1024**2

    program_ll = cold_dir / 'program.ll'
    program_o = cold_dir / 'program.o'
    emlf_bin = cold_dir / 'emlf'

    if native_setup is None:
        compiler = setup['emlf_rts']
        producer_sha = setup['emlf_rts_sha256']
        protocol = setup['crate_cli']
        rts_stats_path = cold_dir / 'emlf.rts.stats'
        compiler_env = _ghcrts_stats_env(rts_stats_path, cold_dir)
    else:
        native = load_module(HERE / 'native.py', 'mlf_frozen_native')
        benchmark = sys.modules[__name__]
        tool = native_setup['tools']['emlf']
        compiler, producer_sha = tool['path'], tool['sha256']
        if ((pin_cpu is None and not darwin_arm64()) or native_setup['source_commit'] != commit_sha
                or native_setup['cpu_pinned'] != pin_cpu
                or native_setup['hosted_compiler'] != str((producer / 'bin/emlf').resolve())
                or native_setup['identity'] != native.NATIVE_IDENTITY
                or native_setup['input_sha256'].get(compiler) != producer_sha
                or native_setup['clang'] != setup['clang']):
            raise ContractError(f'{label} requires the pinned native producer for this commit')
        native._verify_pins(benchmark, native_setup['input_sha256'])
        compiler_env = native._native_env(benchmark, stats=True,
                                          divisor=int(gate_cfg['gc_free_space_divisor']))
        identity = subprocess.run([compiler, '--implementation-identity'], cwd=cold_dir,
                                  env=compiler_env, text=True, capture_output=True,
                                  check=True, timeout=30).stdout
        if identity.strip() != native.NATIVE_IDENTITY:
            raise ContractError(f'{label} direct plan did not select native emlf')
        protocol = crate_cli.detect(compiler)

    # Both producers consume the same immutable runtime, builtin and plan protocol.
    inputs = [*specs, Path(setup['runtime_obj']),
              *(Path(setup['builtin_prefix'] + ext) for ext in ('.mlfci', '.mlfco'))]
    pins = {str(path): sha256_file(path) for path in inputs}
    if sha256_file(Path(compiler)) != producer_sha:
        raise ContractError(f'{label} producer changed before measurement')
    pins[compiler] = producer_sha
    ncg = setup.get('ncg')
    backend = arm64.backend_name(setup.get('output_backend'), ncg)
    direct = backend == arm64.DIRECT
    target = direct_ncg_target() if direct else None
    if direct and target is None:
        raise ContractError('mlf-ncg requires a supported direct target')
    if ncg:
        pins[ncg['path']] = ncg['sha256']
        if sha256_file(ncg['path']) != ncg['sha256']:
            raise ContractError('IR compiler changed before measurement')

    emlf_argv = [
        compiler,
        *(['build', '--emit', 'object', '--object', str(program_o),
           *arm64.target_args(target), '--steps']
          if direct else crate_cli.stage(protocol, 'planned')),
        str(cold_dir / 'build.plan'),
        str(cold_dir / 'crate.spec'),
        '-o',
        str(cold_dir / 'unit'),
    ]
    validate_cold_mlf_command(emlf_argv, cold_dir)
    emission = 'source-to-object' if direct else 'source-to-llvm'
    stage_emit = run_bounded_command(
        f'{label}:{emission}',
        emlf_argv,
        cwd=cold_dir,
        stdout_path=cold_dir / 'source-to-object.stdout' if direct else program_ll,
        stderr_path=cold_dir / (emission + '.stderr'),
        env=compiler_env,
        wall_seconds=wall_limit,
        process_tree_rss_limit_bytes=rss_limit,
        address_space_limit_bytes=as_limit,
        disk_free_floor_bytes=disk_floor,
        pin_cpu=pin_cpu,
    )
    if stage_emit['exit_code'] != 0:
        raise ContractError(f"{label} {emission} failed with exit code {stage_emit['exit_code']}")
    stages = [stage_emit]
    if not direct:
        if not program_ll.is_file() or program_ll.stat().st_size == 0:
            raise ContractError(f'{label} produced missing or empty program.ll')

        codegen = [ncg['path']] if ncg else [setup['clang'], '-O2', '-Wno-override-module', '-c']
        stage_obj = run_bounded_command(
            f'{label}:llvm-to-object',
            [*codegen, str(program_ll), '-o', str(program_o)],
            cwd=cold_dir,
            stdout_path=cold_dir / 'llvm-to-object.stdout',
            stderr_path=cold_dir / 'llvm-to-object.stderr',
            env=benchmark_env(),
            wall_seconds=wall_limit,
            process_tree_rss_limit_bytes=rss_limit,
            address_space_limit_bytes=as_limit,
            disk_free_floor_bytes=disk_floor,
            pin_cpu=pin_cpu,
        )
        if stage_obj['exit_code'] != 0:
            raise ContractError(f"{label} llvm-to-object failed with exit code {stage_obj['exit_code']}")
        stages.append(stage_obj)
    if not program_o.is_file() or program_o.stat().st_size == 0:
        raise ContractError(f'{label} produced missing or empty program.o')

    stage_link = run_bounded_command(
        f'{label}:native-link',
        [setup['clang'], '-O2', str(program_o), setup['runtime_obj'], *setup['libs'], '-lm', '-lpthread', '-ldl', '-o', str(emlf_bin)],
        cwd=cold_dir,
        stdout_path=cold_dir / 'native-link.stdout',
        stderr_path=cold_dir / 'native-link.stderr',
        env=benchmark_env(),
        wall_seconds=wall_limit,
        process_tree_rss_limit_bytes=rss_limit,
        address_space_limit_bytes=as_limit,
        disk_free_floor_bytes=disk_floor,
        pin_cpu=pin_cpu,
    )
    if stage_link['exit_code'] != 0:
        raise ContractError(f"{label} native-link failed with exit code {stage_link['exit_code']}")
    if not emlf_bin.is_file() or emlf_bin.stat().st_size == 0:
        raise ContractError(f'{label} produced missing or empty emlf binary')

    fresh_groups = 0
    reused_groups = 0
    crate_summaries: list[dict[str, Any]] = []
    for index, crate in enumerate(crates):
        prefix = Path(crate['prefix'])
        inspect = subprocess.run(
            [str(producer / 'bin/emlf'), '--show-crate', str(prefix.with_suffix('.mlfci'))],
            cwd=str(cold_dir),
            env=benchmark_env(),
            capture_output=True,
            text=True,
            check=True,
            timeout=60,
        )
        q_report = load_json_unique(prefix.with_suffix('.queries'))
        if q_report.get('reused_groups', 0) != 0 or any(g.get('cached') is not False for g in q_report.get('groups', [])):
            raise ColdnessError(f"{label} reused cached groups in crate {crate['id']}: reused={q_report.get('reused_groups')}")
        groups = fused_plan.checked_crate(crate, q_report, inspect.stdout, executable=(index == len(crates) - 1))
        fresh_groups += len(groups)
        reused_groups += int(q_report['reused_groups'])
        crate_summaries.append({
            'id': crate['id'],
            'modules': len(crate['modules']),
            'fresh_groups': len(groups),
            'reused_groups': int(q_report['reused_groups']),
        })

    module_count = sum(crate['modules'] for crate in crate_summaries)
    if module_count != workload['module_count']:
        raise ContractError(f'{label} did not cover the frozen module inventory')
    cli = check_cli_contract(emlf_bin, 'MLF/shared-haskell-v1 native-MLF', cold_dir)
    for path, digest in pins.items():
        if sha256_file(Path(path)) != digest:
            raise ContractError(f'{label} direct plan input changed: {path}')
    if native_setup is None:
        rts = parse_rts_machine_readable(rts_stats_path.read_text(encoding='utf-8'))
        stats = {'rts': aggregate_rts_stats([rts])}
    else:
        native._verify_pins(benchmark, native_setup['input_sha256'])
        stats = {
            'gc_environment': {k: v for k, v in compiler_env.items() if k.startswith('GC_')},
            'gc': native.collect_gc_stats(benchmark, {'commands': [stage_emit]}, cold_dir,
                                          Path(stage_emit['stderr']), Path(compiler)),
        }

    stages.append(stage_link)
    if direct:
        if any(item.suffix in ('.ll', '.bc', '.s', '.S') for item in cold_dir.rglob('*')):
            raise ContractError('in-process compilation produced an intermediate file')
        unit = dict(kind='object', backend=backend, emitted_path=str(program_o),
                    object=arm64.object_file(program_o, target=target))
        arm64.validate_direct(stages, compiler, setup['clang'], [unit], libraries=0,
                              programs=1, runtime=setup['runtime_obj'], target=target)
    total_wall = round(sum(s['wall_seconds'] for s in stages), 6)
    total_user = round(sum(s['user_seconds'] for s in stages), 6)
    total_sys = round(sum(s['system_seconds'] for s in stages), 6)
    peak_rss = max(s['max_rss_bytes'] for s in stages)
    sampled_peak_rss = max(s['sampled_process_tree_peak_rss_bytes'] for s in stages)

    return {
        'label': label,
        'commit_sha': commit_sha,
        'passed': True,
        'endpoint': 'crate-plan-v1' if native_setup is None else 'crate-plan-native-v1',
        'producer_sha256': producer_sha,
        'runtime_object_sha256': pins[setup['runtime_obj']],
        'ncg': ncg, 'output_backend': backend,
        'producer_path': compiler, 'runtime_object': setup['runtime_obj'],
        'input_sha256': pins,
        'cold_dir': str(cold_dir),
        'cpu_pinned': pin_cpu,
        'jobs': 1,
        'module_count': module_count,
        'crate_count': len(crates),
        'crates': crate_summaries,
        'fresh_groups': fresh_groups,
        'reused_groups': reused_groups,
        'wall_seconds': total_wall,
        'user_seconds': total_user,
        'system_seconds': total_sys,
        'cpu_seconds': round(total_user + total_sys, 6),
        'peak_rss_bytes': peak_rss,
        'emlf_peak_rss_bytes': stage_emit['max_rss_bytes'],
        'sampled_process_tree_peak_rss_bytes': sampled_peak_rss,
        **stats,
        'artifacts': {
            **({} if direct else {'program_ll': {
                'path': str(program_ll),
                'bytes': program_ll.stat().st_size,
                'sha256': sha256_file(program_ll),
            }}),
            'program_o': {
                'path': str(program_o),
                'bytes': program_o.stat().st_size,
                'sha256': sha256_file(program_o),
            },
            'emlf': {
                'path': str(emlf_bin),
                'bytes': emlf_bin.stat().st_size,
                'sha256': sha256_file(emlf_bin),
            },
        },
        'cli_checks': cli,
        'stages': stages,
    }


def pct_delta(actual: float, baseline: float) -> float | None:
    if baseline <= 0:
        return None
    return round(((actual - baseline) / baseline) * 100.0, 4)


def _is_sha256(value: Any) -> bool:
    return isinstance(value, str) and bool(SHA256_RE.fullmatch(value))


def _is_strict_int(value: Any) -> bool:
    return isinstance(value, int) and not isinstance(value, bool)


def _is_pos_int(value: Any) -> bool:
    return _is_strict_int(value) and value > 0


def _is_nonneg_int(value: Any) -> bool:
    return _is_strict_int(value) and value >= 0


def _is_pos_number(value: Any) -> bool:
    return isinstance(value, (int, float)) and not isinstance(value, bool) and math.isfinite(value) and value > 0


def _artifact_ok(art: Any) -> bool:
    return isinstance(art, dict) and _is_pos_int(art.get('bytes')) and _is_sha256(art.get('sha256'))


def _cli_contract_ok(run: dict[str, Any], expected_identity: str) -> bool:
    cli = run.get('cli_checks')
    return (
        isinstance(cli, dict)
        and cli.get('version') == 'emlf 0.3.0'
        and cli.get('implementation_identity') == expected_identity
    )


def _ghc_contract_ok(run: dict[str, Any], expected_modules: int, require_zero_reused: bool) -> tuple[bool, str]:
    artifacts = run.get('artifacts') if isinstance(run.get('artifacts'), dict) else {}
    rts = run.get('rts') if isinstance(run.get('rts'), dict) else {}
    emlf_ok = _artifact_ok(artifacts.get('emlf'))
    cli_ok = _cli_contract_ok(run, 'MLF/shared-haskell-v1 GHC')
    metrics_ok = (
        _is_pos_number(run.get('wall_seconds'))
        and _is_pos_int(run.get('peak_rss_bytes'))
        and _is_pos_int(rts.get('bytes_allocated'))
    )
    modules_ok = (
        _is_pos_int(run.get('fresh_shared_modules'))
        and run['fresh_shared_modules'] == expected_modules
        and expected_modules > 0
    )
    reused_ok = (
        not require_zero_reused
        or (_is_nonneg_int(run.get('reused_modules')) and run['reused_modules'] == 0)
    )
    ok = run.get('passed') is True and modules_ok and reused_ok and emlf_ok and cli_ok and metrics_ok
    detail = (
        f"passed={run.get('passed')}, fresh_modules={run.get('fresh_shared_modules')}, "
        f"reused_modules={run.get('reused_modules')}, artifacts_ok={emlf_ok}, "
        f"cli_ok={cli_ok}, metrics_ok={metrics_ok}"
    )
    return ok, detail


def _mlf_contract_ok(run: dict[str, Any], require_zero_reused: bool) -> tuple[bool, str]:
    artifacts = run.get('artifacts') if isinstance(run.get('artifacts'), dict) else {}
    rts = run.get('rts') if isinstance(run.get('rts'), dict) else {}
    if run.get('output_backend') == arm64.DIRECT:
        emission_ok = 'program_ll' not in artifacts and _artifact_ok(artifacts.get('program_o'))
    else:
        emission_ok = _artifact_ok(artifacts.get('program_ll'))
    artifacts_ok = emission_ok and _artifact_ok(artifacts.get('emlf'))
    cli_ok = _cli_contract_ok(run, 'MLF/shared-haskell-v1 native-MLF')
    metrics_ok = (
        _is_pos_number(run.get('wall_seconds'))
        and _is_pos_int(run.get('peak_rss_bytes'))
        and _is_pos_int(rts.get('bytes_allocated'))
    )
    reused_ok = (
        not require_zero_reused
        or (_is_nonneg_int(run.get('reused_groups')) and run['reused_groups'] == 0)
    )
    ok = (
        run.get('passed') is True
        and _is_pos_int(run.get('fresh_groups'))
        and reused_ok
        and artifacts_ok
        and cli_ok
        and metrics_ok
    )
    detail = (
        f"passed={run.get('passed')}, fresh_groups={run.get('fresh_groups')}, "
        f"reused_groups={run.get('reused_groups')}, artifacts_ok={artifacts_ok}, "
        f"cli_ok={cli_ok}, metrics_ok={metrics_ok}"
    )
    return ok, detail


def _native_contract_ok(run: dict[str, Any], report: dict[str, Any], config: dict[str, Any]) -> tuple[bool, str]:
    """Native timing is observational, but missing evidence must fail closed."""
    artifacts = run.get('artifacts') if isinstance(run.get('artifacts'), dict) else {}
    kind = 'objects' if run.get('output_backend') == arm64.DIRECT else 'llvm'
    generated = artifacts.get(kind) if isinstance(artifacts.get(kind), dict) else {}
    gc = run.get('gc') if isinstance(run.get('gc'), dict) else {}
    producer = report.get('native_producer') if isinstance(report.get('native_producer'), dict) else {}
    identity_ok = (
        run.get('commit_sha') == report.get('head_sha')
        and producer.get('source_commit') == report.get('head_sha')
        and producer.get('identity') == 'MLF/shared-haskell-v1 native-MLF'
    )
    route_ok = (
        run.get('endpoint') == config.get('native', {}).get('endpoint') == 'production-split-native-v1'
        and run.get('schedule') == 'split'
        and run.get('crate_layout') == 'multi'
        and run.get('link_mode') == 'native'
        and run.get('jobs') == 1
        and isinstance(run.get('split_projection'), dict)
        and run['split_projection'].get('schema') == 'frozen-split-projection-v3'
        and run['split_projection'] == config.get('split_projection')
        and run.get('crate_count') == config['frozen_source']['crate_count']
    )
    cold_ok = (
        _is_pos_int(run.get('fresh_groups'))
        and _is_nonneg_int(run.get('reused_groups')) and run['reused_groups'] == 0
        and _is_nonneg_int(run.get('cache_hits')) and run['cache_hits'] == 0
    )
    artifacts_ok = _artifact_ok(artifacts.get('emlf')) and _artifact_ok(generated) and _is_pos_int(generated.get('count'))
    metrics_ok = (
        _is_pos_number(run.get('wall_seconds'))
        and _is_pos_number(run.get('cpu_seconds'))
        and _is_pos_int(run.get('peak_rss_bytes'))
    )
    gc_ok = (
        gc.get('measurement') == 'GC_PRINT_STATS'
        and gc.get('allocation_is_lower_bound') is True
        and _is_pos_int(gc.get('observed_allocated_bytes_at_collections'))
        and _is_pos_int(gc.get('collection_count'))
        and _is_pos_int(gc.get('stream_count'))
        and _is_pos_number(gc.get('complete_collection_seconds'))
        and _is_pos_number(gc.get('world_stopped_seconds'))
    )
    cli_ok = _cli_contract_ok(run, 'MLF/shared-haskell-v1 native-MLF')
    ok = run.get('passed') is True and all((identity_ok, route_ok, cold_ok, artifacts_ok, metrics_ok, gc_ok, cli_ok))
    detail = (
        f"passed={run.get('passed')}, identity_ok={identity_ok}, route_ok={route_ok}, "
        f"cold_ok={cold_ok}, artifacts_ok={artifacts_ok}, metrics_ok={metrics_ok}, "
        f"gc_ok={gc_ok}, cli_ok={cli_ok}"
    )
    return ok, detail


def evaluate_gate(report: dict[str, Any], config: dict[str, Any], *, mode: str | None = None) -> dict[str, Any]:
    """Deterministically evaluate hard gate rules for compare or trend mode."""
    if config.get('schema') != CONFIG_SCHEMA:
        raise ValueError(f'unsupported config schema: {config.get("schema")!r}')
    if report.get('schema') != REPORT_SCHEMA:
        raise ValueError(f'unsupported report schema: {report.get("schema")!r}')

    effective_mode = mode or report.get('mode') or 'compare'
    if effective_mode not in ('compare', 'trend'):
        raise ValueError(f'unsupported evaluation mode: {effective_mode!r}')

    gate_cfg = config['gate']
    expected_modules = int(config['frozen_source']['module_count'])
    require_zero_reused_groups = bool(gate_cfg.get('require_zero_reused_groups', True))
    require_zero_reused_ghc = bool(gate_cfg.get('require_zero_reused_ghc_modules', True))

    cold_a = report.get('cold_build_a_ghc') if isinstance(report.get('cold_build_a_ghc'), dict) else {}
    cold_head = report.get('cold_build_head_hosted_mlf') if isinstance(report.get('cold_build_head_hosted_mlf'), dict) else {}
    cold_base = report.get('cold_build_base_hosted_mlf') if isinstance(report.get('cold_build_base_hosted_mlf'), dict) else {}
    ratios = report.get('ratios') if isinstance(report.get('ratios'), dict) else {}

    failures: list[dict[str, Any]] = []
    checks: list[dict[str, Any]] = []

    # 0. Overall report completeness & error checks (never pass a broken/partial report)
    report_complete = report.get('complete') is True
    report_error = report.get('error')
    no_error = report_error is None or report_error == ''
    envelope_ok = report_complete and no_error
    checks.append({
        'name': 'report_envelope',
        'kind': 'hard_gate',
        'status': 'pass' if envelope_ok else 'fail',
        'detail': f'complete={report.get("complete")!r}, error={report_error!r}',
    })
    if not report_complete:
        failures.append({'code': 'report_incomplete', 'message': f'report.complete is not true ({report.get("complete")!r})'})
    if not no_error:
        failures.append({'code': 'report_has_error', 'message': f'report recorded error: {report_error}'})

    # 1. Cold Build A contract check (including GHC emlf artifact & CLI identity)
    a_ok, a_detail = _ghc_contract_ok(cold_a, expected_modules, require_zero_reused_ghc)
    checks.append({
        'name': 'cold_build_a_ghc_contract',
        'kind': 'hard_gate',
        'status': 'pass' if a_ok else 'fail',
        'detail': a_detail,
    })
    if not a_ok:
        failures.append({'code': 'cold_build_a_contract_failed', 'message': a_detail})

    # 2. Cold Build HEAD contract check (including program.ll, emlf & native CLI checks)
    head_ok, head_detail = _mlf_contract_ok(cold_head, require_zero_reused_groups)
    checks.append({
        'name': 'cold_build_head_contract',
        'kind': 'hard_gate',
        'status': 'pass' if head_ok else 'fail',
        'detail': head_detail,
    })
    if not head_ok:
        failures.append({'code': 'cold_build_head_contract_failed', 'message': head_detail})

    native_requested = report.get('native_requested', False)
    if not isinstance(native_requested, bool):
        failures.append({'code': 'invalid_native_requested', 'message': 'native_requested must be a boolean'})
    if native_requested or 'cold_build_head_native_mlf' in report:
        cold_native = report.get('cold_build_head_native_mlf')
        native_ok, native_detail = _native_contract_ok(
            cold_native if isinstance(cold_native, dict) else {}, report, config,
        )
        checks.append({
            'name': 'cold_build_native_contract', 'kind': 'hard_gate',
            'status': 'pass' if native_ok else 'fail', 'detail': native_detail,
        })
        if not native_ok:
            failures.append({'code': 'cold_build_native_contract_failed', 'message': native_detail})

    cross = report.get('backend_matrix_requested') or 'backend_matrix' in report
    if report.get('matrix_requested') or 'matrix' in report or cross:
        try:
            matrix.validate(sys.modules[__name__], report, config)
            if cross:
                backend_matrix.validate(sys.modules[__name__], report, config)
        except (KeyError, IndexError, ValueError, TypeError, AttributeError, ArithmeticError) as exc:
            failures.append({'code': 'matrix_contract_failed', 'message': str(exc)})
            checks.append({'name': 'matrix_contract', 'kind': 'hard_gate', 'status': 'fail', 'detail': str(exc)})
        else:
            checks.append({'name': 'matrix_contract', 'kind': 'hard_gate', 'status': 'pass',
                           'detail': 'Matched cold builds, identical producers across routes and final links'})

    # Required ratio keys check (completeness guard; ratio magnitudes stay observational)
    required_ratio_keys = [
        'head_hosted_mlf_over_ghc_wall',
        'head_hosted_mlf_over_ghc_cpu',
        'head_hosted_mlf_frontend_over_ghc_wall',
    ]
    if native_requested or 'cold_build_head_native_mlf' in report:
        required_ratio_keys.extend(['head_native_mlf_over_ghc_wall', 'head_native_mlf_over_ghc_cpu'])
    if effective_mode == 'compare':
        required_ratio_keys.extend([
            'base_hosted_mlf_over_ghc_wall',
            'base_hosted_mlf_over_ghc_cpu',
            'head_over_base_wall',
            'head_over_base_rts_allocated',
            'head_over_base_peak_rss',
        ])
    missing_ratios = [k for k in required_ratio_keys if not _is_pos_number(ratios.get(k))]
    ratios_ok = len(missing_ratios) == 0
    checks.append({
        'name': 'ratios_completeness',
        'kind': 'hard_gate',
        'status': 'pass' if ratios_ok else 'fail',
        'detail': 'all required ratios present' if ratios_ok else f'missing or invalid ratios: {", ".join(missing_ratios)}',
    })
    if not ratios_ok:
        failures.append({'code': 'missing_or_invalid_ratios', 'message': checks[-1]['detail']})

    if effective_mode == 'compare':
        # 3. Cold Build BASE contract check
        base_ok, base_detail = _mlf_contract_ok(cold_base, require_zero_reused_groups)
        checks.append({
            'name': 'cold_build_base_contract',
            'kind': 'hard_gate',
            'status': 'pass' if base_ok else 'fail',
            'detail': base_detail,
        })
        if not base_ok:
            failures.append({'code': 'cold_build_base_contract_failed', 'message': base_detail})

        max_rts_pct = float(gate_cfg['max_rts_allocated_regression_pct'])
        max_rss_pct = float(gate_cfg['max_peak_rss_regression_pct'])
        max_wall_pct = float(gate_cfg['max_wall_regression_pct'])

        raw_head_rts = (cold_head.get('rts') if isinstance(cold_head.get('rts'), dict) else {}).get('bytes_allocated')
        raw_base_rts = (cold_base.get('rts') if isinstance(cold_base.get('rts'), dict) else {}).get('bytes_allocated')
        raw_head_rss = cold_head.get('peak_rss_bytes')
        raw_base_rss = cold_base.get('peak_rss_bytes')
        raw_head_wall = cold_head.get('wall_seconds')
        raw_base_wall = cold_base.get('wall_seconds')

        head_rts = raw_head_rts if _is_pos_int(raw_head_rts) else 0
        base_rts = raw_base_rts if _is_pos_int(raw_base_rts) else 0
        head_rss = raw_head_rss if _is_pos_int(raw_head_rss) else 0
        base_rss = raw_base_rss if _is_pos_int(raw_base_rss) else 0
        head_wall = float(raw_head_wall) if _is_pos_number(raw_head_wall) else 0.0
        base_wall = float(raw_base_wall) if _is_pos_number(raw_base_wall) else 0.0

        # 4. Deterministic GHC RTS total allocated bytes: PR > main * (1 + max_rts_pct/100)
        if head_rts <= 0 or base_rts <= 0:
            rts_status = 'fail'
            rts_delta = None
            failures.append({'code': 'missing_rts_allocated_bytes', 'message': f'head_rts={raw_head_rts!r}, base_rts={raw_base_rts!r}'})
        else:
            rts_delta = pct_delta(head_rts, base_rts)
            if head_rts > base_rts * (1.0 + max_rts_pct / 100.0):
                rts_status = 'fail'
                failures.append({
                    'code': 'rts_allocated_regression',
                    'message': f'HEAD RTS allocated {head_rts:,} B exceeds live base {base_rts:,} B by +{rts_delta:.2f}% (limit +{max_rts_pct:.2f}%)',
                })
            else:
                rts_status = 'pass'
        checks.append({
            'name': 'hosted_mlf_rts_allocated_bytes',
            'kind': 'hard_gate',
            'status': rts_status,
            'head': head_rts,
            'base': base_rts,
            'delta_pct': rts_delta,
            'max_regression_pct': max_rts_pct,
        })

        # 5. Kernel peak RSS: PR > main * (1 + max_rss_pct/100)
        if head_rss <= 0 or base_rss <= 0:
            rss_status = 'fail'
            rss_delta = None
            failures.append({'code': 'missing_peak_rss_bytes', 'message': f'head_rss={raw_head_rss!r}, base_rss={raw_base_rss!r}'})
        else:
            rss_delta = pct_delta(head_rss, base_rss)
            if head_rss > base_rss * (1.0 + max_rss_pct / 100.0):
                rss_status = 'fail'
                failures.append({
                    'code': 'peak_rss_regression',
                    'message': f'HEAD peak RSS {head_rss:,} B exceeds live base {base_rss:,} B by +{rss_delta:.2f}% (limit +{max_rss_pct:.2f}%)',
                })
            else:
                rss_status = 'pass'
        checks.append({
            'name': 'hosted_mlf_peak_rss_bytes',
            'kind': 'hard_gate',
            'status': rss_status,
            'head': head_rss,
            'base': base_rss,
            'delta_pct': rss_delta,
            'max_regression_pct': max_rss_pct,
        })

        # 6. Catastrophic wall-clock safety net: PR > main * (1 + max_wall_pct/100)
        if head_wall <= 0.0 or base_wall <= 0.0:
            wall_status = 'fail'
            wall_delta = None
            failures.append({'code': 'missing_wall_seconds', 'message': f'head_wall={raw_head_wall!r}, base_wall={raw_base_wall!r}'})
        else:
            wall_delta = pct_delta(head_wall, base_wall)
            if head_wall > base_wall * (1.0 + max_wall_pct / 100.0):
                wall_status = 'fail'
                failures.append({
                    'code': 'catastrophic_wall_regression',
                    'message': f'HEAD wall {head_wall:.2f}s exceeds live base {base_wall:.2f}s by +{wall_delta:.2f}% (catastrophic limit +{max_wall_pct:.2f}%)',
                })
            else:
                wall_status = 'pass'
        checks.append({
            'name': 'hosted_mlf_wall_catastrophic_guard',
            'kind': 'hard_gate',
            'status': wall_status,
            'head': head_wall,
            'base': base_wall,
            'delta_pct': wall_delta,
            'max_regression_pct': max_wall_pct,
        })

        # 7. Observational ratio metrics (never fail the gate)
        raw_head_ratio = ratios.get('head_hosted_mlf_over_ghc_wall')
        raw_base_ratio = ratios.get('base_hosted_mlf_over_ghc_wall')
        head_ratio = float(raw_head_ratio) if _is_pos_number(raw_head_ratio) else 0.0
        base_ratio = float(raw_base_ratio) if _is_pos_number(raw_base_ratio) else 0.0
        checks.append({
            'name': 'head_hosted_mlf_over_ghc_wall_ratio',
            'kind': 'observational',
            'status': 'observed',
            'head': head_ratio,
            'base': base_ratio,
            'delta_pct': pct_delta(head_ratio, base_ratio),
        })
    else:
        # Trend mode observational summary rows
        raw_head_ratio = ratios.get('head_hosted_mlf_over_ghc_wall')
        head_ratio = float(raw_head_ratio) if _is_pos_number(raw_head_ratio) else 0.0
        checks.append({
            'name': 'head_hosted_mlf_over_ghc_wall_ratio',
            'kind': 'observational',
            'status': 'observed',
            'head': head_ratio,
        })

    passed = len(failures) == 0
    return {
        'mode': effective_mode,
        'passed': passed,
        'status': 'pass' if passed else 'fail',
        'checks': checks,
        'failures': failures,
    }


def _fmt_int(value: Any, suffix: str = '') -> str:
    if not _is_nonneg_int(value):
        return 'invalid'
    return f'{value:,}{suffix}'


def _fmt_num(value: Any, spec: str = '.2f', suffix: str = '') -> str:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(float(value)):
        return 'invalid'
    return f'{float(value):{spec}}{suffix}'


def fmt_gib(num_bytes: Any) -> str:
    if not _is_nonneg_int(num_bytes):
        return 'n/a'
    return f'{num_bytes / (1024**3):.3f} GiB'


def fmt_mib(num_bytes: Any) -> str:
    if not _is_nonneg_int(num_bytes):
        return 'n/a'
    return f'{num_bytes / (1024**2):.1f} MiB'


def fmt_delta(delta: float | None) -> str:
    if delta is None or isinstance(delta, bool) or not isinstance(delta, (int, float)) or not math.isfinite(float(delta)):
        return 'n/a'
    return f'{float(delta):+.2f}%'


def render_markdown_summary(report: dict[str, Any], config: dict[str, Any], evaluation: dict[str, Any]) -> str:
    frozen = report.get('frozen_source') if isinstance(report.get('frozen_source'), dict) else {}
    cold_a = report.get('cold_build_a_ghc') if isinstance(report.get('cold_build_a_ghc'), dict) else {}
    cold_base = report.get('cold_build_base_hosted_mlf') if isinstance(report.get('cold_build_base_hosted_mlf'), dict) else {}
    cold_head = report.get('cold_build_head_hosted_mlf') if isinstance(report.get('cold_build_head_hosted_mlf'), dict) else {}
    cold_native = report.get('cold_build_head_native_mlf') if isinstance(report.get('cold_build_head_native_mlf'), dict) else {}
    ratios = report.get('ratios') if isinstance(report.get('ratios'), dict) else {}
    gate_cfg = config.get('gate') if isinstance(config.get('gate'), dict) else {}
    mode = evaluation.get('mode', report.get('mode', 'compare'))
    checks_by_name = {c['name']: c for c in evaluation.get('checks', [])}

    a_rts = cold_a.get('rts') if isinstance(cold_a.get('rts'), dict) else {}
    head_rts = cold_head.get('rts') if isinstance(cold_head.get('rts'), dict) else {}
    base_rts = cold_base.get('rts') if isinstance(cold_base.get('rts'), dict) else {}
    head_artifacts = cold_head.get('artifacts') if isinstance(cold_head.get('artifacts'), dict) else {}
    base_artifacts = cold_base.get('artifacts') if isinstance(cold_base.get('artifacts'), dict) else {}
    a_artifacts = cold_a.get('artifacts') if isinstance(cold_a.get('artifacts'), dict) else {}
    direct = cold_head.get('output_backend') == arm64.DIRECT
    emitted = 'program_o' if direct else 'program_ll'
    head_output = head_artifacts.get(emitted) if isinstance(head_artifacts.get(emitted), dict) else {}
    head_bin = head_artifacts.get('emlf') if isinstance(head_artifacts.get('emlf'), dict) else {}
    base_ll = base_artifacts.get('program_ll') if isinstance(base_artifacts.get('program_ll'), dict) else {}
    base_bin = base_artifacts.get('emlf') if isinstance(base_artifacts.get('emlf'), dict) else {}
    a_bin = a_artifacts.get('emlf') if isinstance(a_artifacts.get('emlf'), dict) else {}

    badge = 'PASS' if evaluation['passed'] else 'FAIL'
    title_mode = 'Same-Machine Live Base vs HEAD Hard Gate' if mode == 'compare' else 'Main Cold Build Trend'

    lines = [
        f'## Frozen Cold Build Benchmark — **{badge}** ({title_mode})',
        '',
        f"- **Frozen MLF source**: `{str(frozen.get('commit', '?'))[:12]}` ({frozen.get('module_count', '?')} modules, {_fmt_int(frozen.get('source_bytes', 0))} bytes, {frozen.get('crate_count', '?')} crates)",
        f"- **HEAD**: `{str(report.get('head_sha', 'unknown'))[:12]}`"
        + (f" | **Live Base**: `{str(report.get('base_sha', 'unknown'))[:12]}` ({report.get('base_source', '?')})" if mode == 'compare' else '')
        + f" | **CPU**: `{cold_head.get('cpu_pinned') if cold_head.get('cpu_pinned') is not None else 'system scheduled'}` (`--jobs 1`)",
        '',
    ]

    if isinstance(cold_native.get('split_projection'), dict):
        if cold_head.get('output_backend'):
            producer = report.get('native_producer', {})
            lines.extend([f"Seed `{producer.get('seed_backend', '?')}` • "
                          f"Output `{cold_head['output_backend']}`", ''])
        projection = cold_native['split_projection']
        lines.extend([
            f"- **Split projection**: `{projection.get('schema')}` (`{projection.get('profile')}`); "
            f"projected root SHA-256 `{projection.get('unmodified_manifest_sha256')}` → "
            f"`{projection.get('manifest_sha256')}`. Compare split times only within this projection.",
            '',
        ])

    if isinstance(report.get('matrix'), dict):
        if 'backend_matrix' in report and checks_by_name.get('matrix_contract', {}).get('status') == 'pass':
            lines.extend(backend_matrix.summary(sys.modules[__name__], report))
        lines.extend(matrix.summary(sys.modules[__name__], report['matrix']))
    if isinstance(report.get('pinned_codegen'), dict):
        lines.extend(pinned_codegen.render_markdown_section(sys.modules[__name__], report['pinned_codegen']))

    if mode == 'compare':
        rts_c = checks_by_name.get('hosted_mlf_rts_allocated_bytes', {})
        rss_c = checks_by_name.get('hosted_mlf_peak_rss_bytes', {})
        wall_c = checks_by_name.get('hosted_mlf_wall_catastrophic_guard', {})
        ratio_c = checks_by_name.get('head_hosted_mlf_over_ghc_wall_ratio', {})
        lines.extend([
            '### Same-Machine Hard Gate (`HEAD` vs Live `base`)',
            '',
            '| Metric | Policy | Live Base | PR / HEAD | Delta | Hard Limit | Status |',
            '| --- | --- | ---: | ---: | ---: | ---: | --- |',
            f"| GHC RTS total allocated | **Hard Gate** | {fmt_gib(base_rts.get('bytes_allocated'))} (`{_fmt_int(base_rts.get('bytes_allocated'), ' B')}`) | {fmt_gib(head_rts.get('bytes_allocated'))} (`{_fmt_int(head_rts.get('bytes_allocated'), ' B')}`) | {fmt_delta(rts_c.get('delta_pct'))} | `+{_fmt_num(gate_cfg.get('max_rts_allocated_regression_pct', 0), '.1f', '%')}` | **{str(rts_c.get('status', '?')).upper()}** |",
            f"| Kernel Peak RSS (wait4) | **Hard Gate** | {fmt_mib(cold_base.get('peak_rss_bytes'))} (`{_fmt_int(cold_base.get('peak_rss_bytes'), ' B')}`) | {fmt_mib(cold_head.get('peak_rss_bytes'))} (`{_fmt_int(cold_head.get('peak_rss_bytes'), ' B')}`) | {fmt_delta(rss_c.get('delta_pct'))} | `+{_fmt_num(gate_cfg.get('max_peak_rss_regression_pct', 0), '.1f', '%')}` | **{str(rss_c.get('status', '?')).upper()}** |",
            f"| Cold build wall seconds | **Catastrophic Guard** | {_fmt_num(cold_base.get('wall_seconds'), '.2f', 's')} | {_fmt_num(cold_head.get('wall_seconds'), '.2f', 's')} | {fmt_delta(wall_c.get('delta_pct'))} | `+{_fmt_num(gate_cfg.get('max_wall_regression_pct', 0), '.1f', '%')}` | **{str(wall_c.get('status', '?')).upper()}** |",
            f"| Ratio (`hosted_mlf / ghc`) | Observational | {_fmt_num(ratios.get('base_hosted_mlf_over_ghc_wall'), '.3f', 'x')} | {_fmt_num(ratios.get('head_hosted_mlf_over_ghc_wall'), '.3f', 'x')} | {fmt_delta(ratio_c.get('delta_pct'))} | non-blocking | observed |",
            '',
            '### Three-Way Same-Machine Cold Build Details',
            '',
            '| Cold Build | Wall (s) | CPU (s) | Peak RSS | RTS Allocated | RTS Max Live | Ratio vs GHC | Fresh Work |',
            '| --- | ---: | ---: | ---: | ---: | ---: | ---: | --- |',
            f"| **1. `ghc -O2` (frozen)** | {_fmt_num(cold_a.get('wall_seconds'))} | {_fmt_num(cold_a.get('cpu_seconds'))} | {fmt_mib(cold_a.get('peak_rss_bytes'))} | {fmt_gib(a_rts.get('bytes_allocated'))} | {fmt_mib(a_rts.get('max_live_bytes'))} | 1.000x | {cold_a.get('fresh_shared_modules', 0)} modules + Main ({cold_a.get('reused_modules', 0)} reused) |",
            f"| **2. Live `base` hosted MLF** | {_fmt_num(cold_base.get('wall_seconds'))} | {_fmt_num(cold_base.get('cpu_seconds'))} | {fmt_mib(cold_base.get('peak_rss_bytes'))} | {fmt_gib(base_rts.get('bytes_allocated'))} | {fmt_mib(base_rts.get('max_live_bytes'))} | {_fmt_num(ratios.get('base_hosted_mlf_over_ghc_wall'), '.3f', 'x')} | {cold_base.get('fresh_groups', 0)} groups ({cold_base.get('reused_groups', 0)} reused) |",
            f"| **3. `HEAD` hosted MLF** | {_fmt_num(cold_head.get('wall_seconds'))} | {_fmt_num(cold_head.get('cpu_seconds'))} | {fmt_mib(cold_head.get('peak_rss_bytes'))} | {fmt_gib(head_rts.get('bytes_allocated'))} | {fmt_mib(head_rts.get('max_live_bytes'))} | {_fmt_num(ratios.get('head_hosted_mlf_over_ghc_wall'), '.3f', 'x')} | {cold_head.get('fresh_groups', 0)} groups ({cold_head.get('reused_groups', 0)} reused) |",
            '',
        ])
    else:
        lines.extend([
            '### Same-Machine Cold Build Trend (A: GHC, B: Hosted MLF)',
            '',
            '| Cold Build | Wall (s) | CPU (s) | Peak RSS | RTS Allocated | RTS Max Live | Ratio vs GHC | Fresh Work |',
            '| --- | ---: | ---: | ---: | ---: | ---: | ---: | --- |',
            f"| **A. `ghc -O2` (frozen)** | {_fmt_num(cold_a.get('wall_seconds'))} | {_fmt_num(cold_a.get('cpu_seconds'))} | {fmt_mib(cold_a.get('peak_rss_bytes'))} | {fmt_gib(a_rts.get('bytes_allocated'))} | {fmt_mib(a_rts.get('max_live_bytes'))} | 1.000x | {cold_a.get('fresh_shared_modules', 0)} modules + Main ({cold_a.get('reused_modules', 0)} reused) |",
            f"| **B. `main` hosted MLF** | {_fmt_num(cold_head.get('wall_seconds'))} | {_fmt_num(cold_head.get('cpu_seconds'))} | {fmt_mib(cold_head.get('peak_rss_bytes'))} | {fmt_gib(head_rts.get('bytes_allocated'))} | {fmt_mib(head_rts.get('max_live_bytes'))} | {_fmt_num(ratios.get('head_hosted_mlf_over_ghc_wall'), '.3f', 'x')} | {cold_head.get('fresh_groups', 0)} groups ({cold_head.get('reused_groups', 0)} reused) |",
            '',
        ])

    if report.get('native_requested') or cold_native:
        gc = cold_native.get('gc', {})
        native_artifacts = cold_native.get('artifacts', {})
        native_bin = native_artifacts.get('emlf', {})
        native_direct = cold_native.get('output_backend') == arm64.DIRECT
        native_payload = native_artifacts.get('objects' if native_direct else 'llvm', {})
        payload_label = 'Native objects' if native_direct else 'Unique LLVM'
        native_setup = report.get('native_producer', {})
        lines.extend([
            '### Cold Build C — Native MLF (production split)',
            '',
            'C uses the current checkout\'s native `emlf` and `mlfpkg` on the same frozen source, '
            'with `--schedule split --crate-layout multi --link-mode native --jobs 1`. '
            'Native producer preparation is excluded from C\'s time.',
            '',
            '| Wall (s) | CPU (s) | Kernel peak RSS | Native GC observed allocation | GC complete (s) | World-stop (s) | Ratio vs GHC |',
            '| ---: | ---: | ---: | ---: | ---: | ---: | ---: |',
            f"| {_fmt_num(cold_native.get('wall_seconds'))} | {_fmt_num(cold_native.get('cpu_seconds'))} | {fmt_mib(cold_native.get('peak_rss_bytes'))} | {fmt_gib(gc.get('observed_allocated_bytes_at_collections'))} | {_fmt_num(gc.get('complete_collection_seconds'))} | {_fmt_num(gc.get('world_stopped_seconds'))} | {_fmt_num(ratios.get('head_native_mlf_over_ghc_wall'), '.3f', 'x')} |",
            '',
            f"- **Coldness**: {cold_native.get('crate_count', '?')} crates, {cold_native.get('fresh_groups', '?')} fresh groups, {cold_native.get('reused_groups', '?')} reused groups, {cold_native.get('cache_hits', '?')} cache hits.",
            f"- **Native producer setup** (excluded): {_fmt_num(native_setup.get('setup_wall_seconds'), '.2f', 's')}, source `{str(native_setup.get('source_commit', '?'))[:12]}`.",
            f"- **{payload_label}**: {_fmt_int(native_payload.get('count'))} files / {_fmt_int(native_payload.get('bytes'))} bytes. **Published emlf**: {_fmt_int(native_bin.get('bytes'))} bytes, SHA-256 `{native_bin.get('sha256', '')}`.",
            '- **Allocation accounting** uses `GC_PRINT_STATS` at collection boundaries. The observed total is a lower bound that excludes allocation after the last collection in each process. Raw per-process logs are retained. GHC RTS and native GC allocation are different metrics.',
            '- **Memory accounting**: kernel `wait4` peak RSS is the headline metric. Sampled process-tree RSS is retained separately and can double-count shared pages after `fork()`.',
            '- **Comparability**: B uses the fused plan. C includes the production split package scheduler. Ratios describe these complete build routes. Native timings do not change the PR allocation/RSS/wall regression thresholds.',
            '',
        ])

    lines.extend([
        '### HEAD Stage Breakdown & Artifacts',
        '',
        '| Stage | Wall (s) | CPU (s) | Peak RSS |',
        '| --- | ---: | ---: | ---: |',
    ])
    for stage in cold_head.get('stages', []):
        if not isinstance(stage, dict):
            continue
        lines.append(
            f"| `{stage.get('name', '?')}` | {_fmt_num(stage.get('wall_seconds'))} | {_fmt_num(stage.get('cpu_seconds'))} | {fmt_mib(stage.get('max_rss_bytes'))} |"
        )

    ll_note = ''
    if mode == 'compare' and not direct and base_ll.get('sha256'):
        ll_note = ' (identical to base)' if head_output.get('sha256') == base_ll.get('sha256') else ' (differs from base)'
    lines.extend([
        '',
        f"- **HEAD `{emitted.replace('_', '.')}`**: `{_fmt_int(head_output.get('bytes'))}` bytes, SHA-256 `{head_output.get('sha256', '')}`{ll_note}",
        f"- **HEAD `emlf`**: `{_fmt_int(head_bin.get('bytes'))}` bytes, SHA-256 `{head_bin.get('sha256', '')}`",
    ])
    if mode == 'compare' and base_ll:
        lines.extend([
            f"- **Base `program.ll`**: `{_fmt_int(base_ll.get('bytes'))}` bytes, SHA-256 `{base_ll.get('sha256', '')}`",
            f"- **Base `emlf`**: `{_fmt_int(base_bin.get('bytes'))}` bytes, SHA-256 `{base_bin.get('sha256', '')}`",
        ])
    lines.append(f"- **GHC `emlf`**: `{_fmt_int(a_bin.get('bytes'))}` bytes, SHA-256 `{a_bin.get('sha256', '')}`")

    if evaluation.get('failures'):
        lines.extend(['', '### Gate Failures', ''])
        for failure in evaluation['failures']:
            lines.append(f"- `{failure['code']}`: {failure['message']}")
    lines.append('')
    return '\n'.join(lines)


def require_matrix_revisions(repo_root: Path, base: str, head: str) -> None:
    """Both native seeds must read the projected TOML packages."""
    schema = 'frozen-split-projection-v3'
    for side, revision in (('baseline', base), ('candidate', head)):
        message = (f'--full-matrix comparison requires mlf.toml and {schema} on both revisions; '
                   f'incompatible {side} {revision}')
        try:
            kind = git_output(repo_root, 'cat-file', '-t', f'{revision}:mlf.toml')
            raw = git_output(repo_root, 'show', f'{revision}:tools/performance/frozen-build/config.json')
            projection = json.loads(raw)['split_projection']['schema']
        except (ContractError, ValueError, KeyError, TypeError) as exc:
            raise ContractError(f'{message}: {exc}') from exc
        if kind != 'blob' or projection != schema:
            raise ContractError(message)


def cmd_run(args: argparse.Namespace) -> int:
    config_path = args.config.resolve(strict=True)
    config = load_json_unique(config_path)
    if config.get('schema') != CONFIG_SCHEMA:
        raise ValueError(f'unsupported config schema: {config.get("schema")!r}')

    backend_matrix.configure(args)
    if args.repeats != 1 and not args.full_matrix:
        raise ValueError('--repeats requires --full-matrix')
    if args.full_matrix:
        if not 1 <= args.repeats <= config['matrix']['max_repeats']:
            raise ValueError('matrix repeats outside the configured budget')
        args.include_native = True
    seed_backend = arm64.backend_name(args.seed_backend, args.seed_ncg)
    output_backend = arm64.backend_name(args.output_backend, args.ncg)
    selected_backends = (seed_backend, output_backend)
    if arm64.CPP in selected_backends and not (args.full_matrix and darwin_arm64()):
        raise ValueError('cpp-ncg selection requires a Darwin arm64 full matrix')
    if arm64.DIRECT in selected_backends and not (args.full_matrix and direct_ncg_target() is not None):
        raise ValueError('mlf-ncg selection requires a supported-target full matrix')
    seed_selected = args.seed_backend is not None or args.seed_ncg is not None
    output_selected = args.output_backend is not None or args.ncg is not None
    if (not args.backend_matrix
            and any(b != arm64.LLVM for b in selected_backends)
            and not (seed_selected and output_selected)):
        raise ValueError('non-LLVM selection requires both seed and output backends to be explicitly selected')
    if args.compare_llvm_seed and (
            args.mode != 'trend'
            or not args.full_matrix
            or args.backend_matrix
            or args.repeats != 1
            or seed_backend != arm64.DIRECT
            or output_backend != arm64.DIRECT):
        raise ValueError('--compare-llvm-seed requires --mode trend --full-matrix --repeats 1 '
                         '--seed-backend mlf-ncg --output-backend mlf-ncg')
    if args.pinned_codegen_benchmark and (
            args.mode != 'trend'
            or not args.full_matrix
            or args.backend_matrix
            or args.repeats != 1
            or seed_backend != arm64.DIRECT
            or output_backend != arm64.DIRECT):
        raise ValueError('--pinned-codegen-benchmark requires --mode trend --full-matrix --repeats 1 '
                         '--seed-backend mlf-ncg --output-backend mlf-ncg')
    repo_root = args.repo_root.resolve(strict=True)
    head_producer = args.producer.resolve(strict=True)
    output = ensure_cold_directory(args.output, 'benchmark-output')

    prepare_workload, fused_plan, crate_cli, prepare_shapes, helper = load_repo_modules()

    gate_cfg = dict(config['gate'])
    if args.wall_seconds is not None:
        gate_cfg['wall_limit_seconds_per_leg'] = args.wall_seconds

    pin_cpu = min(os.sched_getaffinity(0)) if hasattr(os, 'sched_getaffinity') else None
    clang = Path(shutil.which(args.clang) or args.clang).resolve(strict=True)

    head_sha = git_output(repo_root, 'rev-parse', 'HEAD^{commit}')
    base_info: dict[str, str] | None = None
    if args.mode == 'compare':
        base_info = resolve_base_sha(repo_root, explicit_base_ref=args.base_ref)

    report: dict[str, Any] = {
        'schema': REPORT_SCHEMA,
        'timestamp_utc': dt.datetime.now(dt.timezone.utc).isoformat(),
        'mode': args.mode,
        'native_requested': args.include_native,
        'head_sha': head_sha,
        'base_sha': base_info['base_sha'] if base_info else None,
        'base_source': base_info['source'] if base_info else None,
        'config_path': str(config_path),
        'config_sha256': sha256_file(config_path),
        'host': {
            'platform': platform.platform(),
            'os': sys.platform,
            'scheduling': ('linux-affinity' if pin_cpu is not None else 'system'),
            'machine': platform.machine(),
            'node': platform.node(),
            'python': sys.version.split()[0],
            'cpu_pinned': pin_cpu,
        },
        'complete': False,
        'error': None,
    }
    if args.backend_matrix:
        report['host']['cpu_model'] = subprocess.check_output(
            ['/usr/sbin/sysctl', '-n', 'machdep.cpu.brand_string'], text=True).strip()
    if args.full_matrix:
        report['matrix_requested'] = True
        report['matrix'] = matrix.plan(args.mode == 'compare', args.repeats)
        if args.backend_matrix:
            report['backend_matrix_requested'] = True
            report['backend_matrix'] = backend_matrix.plan(matrix, args.repeats)
            if args.archive_rounds:
                report['backend_matrix']['archives'] = []
    report_path = output / 'report.json'
    summary_path = output / 'summary.md'
    save_json_atomic(report_path, report)

    try:
        if args.full_matrix and base_info:
            require_matrix_revisions(repo_root, base_info['base_sha'], head_sha)
        # 1. Authenticate HEAD O2 producer (read-only).
        head_receipt_before = sha256_file(head_producer / 'receipt.json')
        head_auth = helper.authenticate(head_producer, repo_root)
        ghc = Path(head_auth['ghc']['path']).resolve(strict=True)
        cc = Path(head_auth['cc']['path']).resolve(strict=True)
        report['head_producer'] = {
            'path': str(head_producer),
            'receipt_sha256': head_receipt_before,
            'ghc_version': head_auth['ghc']['version'],
            'optimization': head_auth['optimization'],
            'emlf_sha256': sha256_file(head_producer / 'bin/emlf'),
            'emlf_bytes': (head_producer / 'bin/emlf').stat().st_size,
        }

        # 2. Materialize & cryptographically verify pinned frozen MLF source.
        expected_frozen = config['frozen_source']
        frozen_root, workload, crate_rows, tree_sha = materialize_frozen_source(
            repo_root,
            expected_frozen['commit'],
            output / 'frozen-source',
            prepare_workload=prepare_workload,
            fused_plan=fused_plan,
            expected_frozen=expected_frozen,
        )
        frozen_pins = {row['source']: row['sha256'] for row in workload['modules']}
        report['frozen_source'] = {
            'commit': expected_frozen['commit'],
            'entry': workload['entry'],
            'module_count': workload['module_count'],
            'source_bytes': workload['source_bytes'],
            'crate_count': len(crate_rows),
            'workload_tree_sha256': tree_sha,
        }
        save_json_atomic(report_path, report)

        # 3. Prepare fixed dependencies outside timed windows.
        setup_root = output / 'setup'
        setup_root.mkdir(exist_ok=False)
        package_db = prepare_frozen_host_package(
            frozen_root=frozen_root,
            ghc=ghc,
            cc=cc,
            setup_dir=setup_root / 'ghc-host',
            prepare_shapes=prepare_shapes,
        )
        head_setup = prepare_mlf_producer_setup(
            source_root=repo_root,
            producer=head_producer,
            receipt=head_auth,
            setup_dir=setup_root / 'head',
            clang=clang,
            crate_cli=crate_cli,
            prepare_shapes=prepare_shapes,
        )

        bench = sys.modules[__name__]
        base_producer: Path | None = None
        base_receipt_before: str | None = None
        base_auth: dict[str, Any] | None = None
        base_setup: dict[str, Any] | None = None
        if args.mode == 'compare':
            assert base_info is not None
            base_sha = base_info['base_sha']
            base_source = setup_root / 'base-source'
            if args.full_matrix:
                # build_native_seed authenticates git HEAD. An archive inside the
                # candidate checkout would silently resolve to the candidate SHA.
                git_output(repo_root, 'clone', '--local', '--no-checkout', str(repo_root), str(base_source))
                git_output(base_source, 'checkout', '--detach', base_sha)
            else:
                extract_git_commit(repo_root, base_sha, base_source)
            if args.base_producer is not None:
                base_producer = args.base_producer.resolve(strict=True)
                base_auth = helper.authenticate(base_producer, base_source)
            else:
                base_source, base_producer, base_auth = build_base_producer(
                    base_source=base_source,
                    ghc_jobs=head_auth.get('ghc_jobs', 1),
                    base_sha=base_info['base_sha'],
                    work_dir=setup_root,
                    ghc=ghc,
                    cc=cc,
                    helper=helper,
                )
            base_receipt_before = sha256_file(base_producer / 'receipt.json')
            report['base_producer'] = {
                'path': str(base_producer),
                'receipt_sha256': base_receipt_before,
                'ghc_version': base_auth['ghc']['version'],
                'optimization': base_auth['optimization'],
                'emlf_sha256': sha256_file(base_producer / 'bin/emlf'),
            }
            base_setup = prepare_mlf_producer_setup(
                source_root=base_source,
                producer=base_producer,
                receipt=base_auth,
                setup_dir=setup_root / 'base',
                clang=clang,
                crate_cli=crate_cli,
                prepare_shapes=prepare_shapes,
            )
        # 4. Prepare each revision once. The split and direct legs consume
        # byte-identical compilers, with separate target directories per run.
        producers = {'head': (repo_root, head_producer, head_setup)}
        if base_info:
            producers['base'] = (base_source, base_producer, base_setup)

        # Select the same output compiler for both producers of a revision.
        # Base stays on its original LLVM toolchain in an A/B comparison.
        def identify(path):
            path = path.resolve(strict=True)
            return {'path': str(path), 'sha256': sha256_file(path)}

        head_setup['output_backend'] = output_backend
        if args.ncg:
            head_setup['ncg'] = identify(args.ncg)
        seed_ncg = identify(args.seed_ncg) if args.seed_ncg else None
        seeds = {}
        hosted_split = {}
        if args.include_native:
            native_module = load_module(HERE / 'native.py', 'mlf_frozen_native')
            for side, (source, producer, setup) in producers.items():
                if side == 'base' and not args.full_matrix:
                    continue
                seed_dir = setup_root / ('native' if side == 'head' else 'base-native')
                try:
                    if (not supported_native_cpu(pin_cpu)
                            or not (source / 'tools/shared/build_native_seed.py').is_file()):
                        raise NotImplementedError(f'{side} needs Linux CPU affinity or Apple Silicon and native bootstrap support')
                    seeds[side] = native_module.prepare_native_producer(
                        bench, source, producer, seed_dir, clang, config, pin_cpu,
                        ncg=setup.get('ncg'), seed_ncg=seed_ncg if side == 'head' else None,
                        seed_backend=seed_backend if side == 'head' else arm64.LLVM,
                        output_backend=setup.get('output_backend', arm64.LLVM))
                except Exception as exc:
                    if args.full_matrix:
                        matrix.seed_failure(report['matrix'], side, exc)
                    raise
                report['native_producer' if side == 'head' else 'base_native_producer'] = seeds[side]
                save_json_atomic(report_path, report)
        if args.full_matrix:
            report['toolchain'] = {
                'clang': str(clang), 'clang_sha256': sha256_file(clang),
                'clang_version': subprocess.check_output([clang, '--version'], text=True).splitlines()[0],
                'ghc': str(ghc), 'ghc_sha256': sha256_file(ghc),
            }
            for side, (source, producer, setup) in producers.items():
                report[side + '_producer'].update(
                    ncg=setup.get('ncg'), emlf_rts_sha256=setup['emlf_rts_sha256'],
                    output_backend=setup.get('output_backend', arm64.LLVM),
                    emlf_rts=setup['emlf_rts'], runtime_object=setup['runtime_obj'],
                    runtime_object_sha256=sha256_file(Path(setup['runtime_obj'])))
                hosted_split[side] = native_module.prepare_hosted_split(
                    bench, source, producer, setup, seeds[side], report[side + '_sha'])
            if args.backend_matrix:
                second = native_module.prepare_native_producer(
                    bench, repo_root, head_producer, setup_root / 'native-direct', clang,
                    config, pin_cpu, ncg=head_setup['ncg'], seed_backend=arm64.DIRECT,
                    output_backend=arm64.CPP)
                report['backend_matrix']['direct_seed'] = second
                seeds['direct'] = second
                hosted_split['direct'] = native_module.prepare_hosted_split(
                    bench, repo_root, head_producer, head_setup, second, head_sha)
            if args.compare_llvm_seed:
                seeds['llvm_seed'] = native_module.prepare_native_producer(
                    bench, repo_root, head_producer, setup_root / 'native-llvm-seed', clang,
                    config, pin_cpu, ncg=None, seed_ncg=None,
                    seed_backend=arm64.LLVM, output_backend=arm64.DIRECT)
        save_json_atomic(report_path, report)

        def build(side, lane, label, cold_dir, *, cell='AA'):
            if not lane:
                return run_cold_build_a_ghc(
                    frozen_root=frozen_root, workload=workload, ghc=ghc, package_db=package_db,
                    cold_dir=cold_dir, gate_cfg=gate_cfg, pin_cpu=pin_cpu)
            source, producer, setup = producers[side]
            selected_seed = 'direct' if cell[0] == 'B' else side
            setup = backend_matrix.select(bench, setup, cell)
            sha = report[side + '_sha']
            if lane.endswith('_split'):
                split = seeds[selected_seed] if lane == 'native_split' else hosted_split[selected_seed]
                return native_module.run_cold_build_split_mlf(
                    benchmark=bench, repo_root=repo_root, head_sha=sha, label=label,
                    frozen_root=frozen_root, workload=workload, crate_rows=crate_rows,
                    split_setup=backend_matrix.select(bench, split, cell),
                    cold_dir=cold_dir, config=config, pin_cpu=pin_cpu)
            direct_cfg = gate_cfg
            if lane == 'native_fused':
                direct_cfg = {**config['native'],
                              'wall_limit_seconds_per_leg': config['native']['wall_limit_seconds']}
            run = run_cold_build_direct_mlf(
                label=label, commit_sha=sha, workload=workload, crate_rows=crate_rows,
                producer=producer, setup=setup, cold_dir=cold_dir, gate_cfg=direct_cfg,
                pin_cpu=pin_cpu, fused_plan=fused_plan, crate_cli=crate_cli,
                native_setup=backend_matrix.select(bench, seeds[selected_seed], cell)
                if lane == 'native_fused' else None)
            run['runtime_sha256'] = runtime_tree_sha256(source / 'runtime')
            return run

        driver = backend_matrix if args.backend_matrix else matrix
        driver.measure(bench, report, output, build, lambda: save_json_atomic(report_path, report))
        if args.compare_llvm_seed:
            llvm_seed = seeds['llvm_seed']
            cross_lanes: dict[str, Any] = {}
            ref_probe = report['cold_build_a_ghc']['type_probe']
            for lane_key, label, dirname in (
                ('native_fused', 'cold-e-head-llvm-seed', 'cold-e-head-llvm-seed-native-mlf'),
                ('native_split', 'cold-c-head-llvm-seed', 'cold-c-head-llvm-seed-native-mlf'),
            ):
                cold_dir = ensure_cold_directory(output / dirname, label)
                if lane_key == 'native_split':
                    run = native_module.run_cold_build_split_mlf(
                        benchmark=bench, repo_root=repo_root, head_sha=head_sha, label=label,
                        frozen_root=frozen_root, workload=workload, crate_rows=crate_rows,
                        split_setup=llvm_seed, cold_dir=cold_dir, config=config, pin_cpu=pin_cpu)
                else:
                    direct_cfg = {**config['native'],
                                  'wall_limit_seconds_per_leg': config['native']['wall_limit_seconds']}
                    run = run_cold_build_direct_mlf(
                        label=label, commit_sha=head_sha, workload=workload, crate_rows=crate_rows,
                        producer=head_producer, setup=head_setup, cold_dir=cold_dir, gate_cfg=direct_cfg,
                        pin_cpu=pin_cpu, fused_plan=fused_plan, crate_cli=crate_cli,
                        native_setup=llvm_seed)
                    run['runtime_sha256'] = runtime_tree_sha256(repo_root / 'runtime')
                run['type_probe'] = matrix.smoke(bench, run)
                if run['type_probe'] != ref_probe:
                    raise ValueError(f'llvm-seed {lane_key} type query differs from the GHC reference')
                run['status'] = 'passed'
                cross_lanes[lane_key] = run
                print(
                    f"Round 1 head.llvm_seed.{lane_key} wall={run['wall_seconds']:.2f}s "
                    f"cpu={run['cpu_seconds']:.2f}s peak={fmt_mib(run['peak_rss_bytes'])}",
                    flush=True,
                )
            ncg_head = report['matrix']['rounds'][0]['head']
            report['cross_seed_llvm'] = {
                'seed_backend': arm64.LLVM,
                'output_backend': arm64.DIRECT,
                'native_producer': llvm_seed,
                'lanes': cross_lanes,
                'ratios': {
                    'fused_ncg_seed_over_llvm_seed': round(
                        ncg_head['native_fused']['wall_seconds'] / cross_lanes['native_fused']['wall_seconds'], 6
                    ),
                    'split_ncg_seed_over_llvm_seed': round(
                        ncg_head['native_split']['wall_seconds'] / cross_lanes['native_split']['wall_seconds'], 6
                    ),
                },
            }
            save_json_atomic(report_path, report)
        if args.pinned_codegen_benchmark:
            head_runner_path = None
            if 'head' in seeds and isinstance(seeds['head'].get('tools'), dict):
                runner_info = seeds['head']['tools'].get('runner')
                if isinstance(runner_info, dict) and runner_info.get('path'):
                    head_runner_path = Path(runner_info['path'])
            report['pinned_codegen'] = pinned_codegen.run_pinned_codegen_benchmark(
                bench,
                native_module,
                repo_root=repo_root,
                head_sha=head_sha,
                head_producer=head_producer,
                head_runner=head_runner_path,
                pinned_ghc_producer=args.pinned_ghc_producer,
                ghc=ghc,
                cc=cc,
                ghc_jobs=head_auth.get('ghc_jobs', 1),
                clang=clang,
                workload=workload,
                crate_rows=crate_rows,
                ref_probe=report['cold_build_a_ghc']['type_probe'],
                output=output,
                setup_root=setup_root,
                config=config,
                pin_cpu=pin_cpu,
                fused_plan=fused_plan,
                crate_cli=crate_cli,
                prepare_shapes=prepare_shapes,
                helper=helper,
            )
            save_json_atomic(report_path, report)
        cold_a = report['cold_build_a_ghc']
        cold_base = report.get('cold_build_base_hosted_mlf')
        cold_head = report['cold_build_head_hosted_mlf']
        cold_native = report.get('cold_build_head_native_mlf')

        # The regular PR gate times direct builds only. Probe split input after
        # every timed leg, so a stale projected manifest cannot first fail on main.
        if args.mode == 'compare' and not args.include_native:
            print('Frozen split plan: checking HEAD mlfpkg after timing (not a split build)', flush=True)
            native_module = load_module(HERE / 'native.py', 'mlf_frozen_native')
            report['split_plan_check'] = native_module.check_split_plan(
                bench, repo_root, frozen_root, workload, crate_rows,
                ensure_cold_directory(setup_root / 'split-plan', 'frozen-split-plan'),
                head_producer, head_auth, config, pin_cpu)
            print('Frozen split plan passed:', report['split_plan_check'], flush=True)
            save_json_atomic(report_path, report)

        # 7. Verify frozen source and producers remained completely untouched.
        for path_str, expected_digest in frozen_pins.items():
            if sha256_file(Path(path_str)) != expected_digest:
                raise ContractError(f'frozen source mutated during benchmark: {path_str}')
        _verify_producer_unmodified('HEAD', head_producer, head_receipt_before, head_auth)
        if base_producer is not None:
            assert base_receipt_before is not None and base_auth is not None
            _verify_producer_unmodified('base', base_producer, base_receipt_before, base_auth)

        # 8. Compute same-machine ratios.
        ratios: dict[str, float] = {
            'head_hosted_mlf_over_ghc_wall': round(cold_head['wall_seconds'] / cold_a['wall_seconds'], 6),
            'head_hosted_mlf_over_ghc_cpu': round(cold_head['cpu_seconds'] / cold_a['cpu_seconds'], 6),
            'head_hosted_mlf_frontend_over_ghc_wall': round(cold_head['stages'][0]['wall_seconds'] / cold_a['wall_seconds'], 6),
        }
        if cold_native is not None:
            ratios.update({
                'head_native_mlf_over_ghc_wall': round(cold_native['wall_seconds'] / cold_a['wall_seconds'], 6),
                'head_native_mlf_over_ghc_cpu': round(cold_native['cpu_seconds'] / cold_a['cpu_seconds'], 6),
            })
        if cold_base is not None:
            ratios.update({
                'base_hosted_mlf_over_ghc_wall': round(cold_base['wall_seconds'] / cold_a['wall_seconds'], 6),
                'base_hosted_mlf_over_ghc_cpu': round(cold_base['cpu_seconds'] / cold_a['cpu_seconds'], 6),
                'head_over_base_wall': round(cold_head['wall_seconds'] / cold_base['wall_seconds'], 6),
                'head_over_base_rts_allocated': round(
                    cold_head['rts']['bytes_allocated'] / cold_base['rts']['bytes_allocated'], 6
                ),
                'head_over_base_peak_rss': round(cold_head['peak_rss_bytes'] / cold_base['peak_rss_bytes'], 6),
            })
        report['ratios'] = ratios
        report['complete'] = True
        print(
            f"COLD-B-HEAD hosted MLF ({head_sha[:12]}): wall={cold_head['wall_seconds']:.2f}s "
            f"cpu={cold_head['cpu_seconds']:.2f}s peak_rss={fmt_mib(cold_head['peak_rss_bytes'])} "
            f"rts_alloc={cold_head['rts']['bytes_allocated']:,} B "
            f"ratio_vs_ghc={ratios['head_hosted_mlf_over_ghc_wall']:.3f}x",
            flush=True,
        )

        # 9. Evaluate gate & write summary + JSON report.
        evaluation = evaluate_gate(report, config, mode=args.mode)
        report['evaluation'] = evaluation
        save_json_atomic(report_path, report)

        md = render_markdown_summary(report, config, evaluation)
        summary_path.write_text(md, encoding='utf-8')
        if args.step_summary:
            with Path(args.step_summary).open('a', encoding='utf-8') as stream:
                stream.write(md)
                if not md.endswith('\n'):
                    stream.write('\n')

        if not evaluation['passed']:
            for failure in evaluation['failures']:
                print(f"GATE FAIL [{failure['code']}]: {failure['message']}", file=sys.stderr, flush=True)
            return 1
        print(f"GATE PASS ({args.mode}): {report_path}", flush=True)
        return 0
    except BaseException as exc:
        report['error'] = f'{type(exc).__name__}: {exc}'
        save_json_atomic(report_path, report)
        failure_md = (
            f"## Frozen Cold Build Benchmark — **FAIL**\n\n"
            f"- **Error**: `{report['error']}`\n"
        )
        if args.full_matrix:
            failure_md += '\n' + '\n'.join(matrix.summary(sys.modules[__name__], report['matrix']))
        summary_path.write_text(failure_md, encoding='utf-8')
        if args.step_summary:
            with Path(args.step_summary).open('a', encoding='utf-8') as stream:
                stream.write(failure_md)
        print(f'frozen-build benchmark error: {report["error"]}', file=sys.stderr, flush=True)
        return 1


def cmd_evaluate(args: argparse.Namespace) -> int:
    report = load_json_unique(args.report)
    config = load_json_unique(args.config)
    evaluation = evaluate_gate(report, config, mode=args.mode)
    if args.summary_out:
        md = render_markdown_summary(report, config, evaluation)
        Path(args.summary_out).write_text(md, encoding='utf-8')
    if args.json_out:
        save_json_atomic(Path(args.json_out), evaluation)
    if not evaluation['passed']:
        for failure in evaluation['failures']:
            print(f"GATE FAIL [{failure['code']}]: {failure['message']}", file=sys.stderr)
        return 1
    return 0


def cmd_resolve_base(args: argparse.Namespace) -> int:
    info = resolve_base_sha(
        args.repo_root.resolve(strict=True),
        explicit_base_ref=args.base_ref,
        event_name=args.event_name,
        event_path=args.event_path,
    )
    print(json.dumps(info, sort_keys=True))
    return 0


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(description=__doc__)
    sub = parser.add_subparsers(dest='command', required=True)

    run_p = sub.add_parser('run', help='Execute same-machine cold builds and evaluate gate')
    run_p.add_argument('--mode', choices=('compare', 'trend'), default='compare')
    run_p.add_argument('--include-native', action='store_true',
                       help='Also measure HEAD native emlf/mlfpkg on the production split path (main trend)')
    run_p.add_argument('--full-matrix', action='store_true',
                       help='Both producers and routes for HEAD and, in compare mode, the live base')
    run_p.add_argument('--backend-matrix', action='store_true',
                       help='Darwin arm64 trend with --ncg TOOL. Rotate A/A, A/B, B/A and B/B using two seeds.')
    run_p.add_argument('--archive-rounds', action='store_true',
                       help='Replace each completed backend matrix round with a verified .tar.gz')
    run_p.add_argument('--repeats', type=int, default=1,
                       help='Fresh matched matrix rounds, reversing measurement order on alternate rounds')
    run_p.add_argument('--producer', type=Path, required=True, help='Authenticated HEAD GHC O2 producer directory')
    run_p.add_argument('--base-producer', type=Path, default=None, help='Optional pre-built authenticated base O2 producer')
    run_p.add_argument('--base-ref', default=None, help='Explicit base git ref/SHA (overrides CI event detection)')
    run_p.add_argument('--repo-root', type=Path, default=ROOT, help='Repository checkout root')
    run_p.add_argument('--config', type=Path, default=DEFAULT_CONFIG, help='Frozen source & gate config JSON path')
    run_p.add_argument('--output', type=Path, required=True, help='Fresh non-existent output directory')
    run_p.add_argument('--seed-backend', choices=arm64.BACKENDS,
                       help='Select HEAD seed generation independently. cpp-ncg requires --seed-ncg.')
    run_p.add_argument('--output-backend', choices=arm64.BACKENDS,
                       help='Select output generation for all HEAD lanes. cpp-ncg requires --ncg.')
    run_p.add_argument('--compare-llvm-seed', action='store_true',
                       help='In mlf-ncg trend mode, also build and time an LLVM-seeded native compiler '
                            'in the same round (output_backend=mlf-ncg) for apples-to-apples code quality.')
    run_p.add_argument('--pinned-codegen-benchmark', action='store_true',
                       help='In mlf-ncg trend mode, compile pinned mlf@PIN with GHC -O2, HEAD LLVM, and HEAD mlf-ncg '
                            'and time all three compiling frozen-108 via fused mlf-ncg (Chain A, #464).')
    run_p.add_argument('--pinned-ghc-producer', type=Path, default=None,
                       help='Optional pre-built authenticated GHC O2 producer for pinned_codegen_source.')
    run_p.add_argument('--ncg', type=Path, help='Compile MLF IR with this arm64 backend in all HEAD lanes')
    run_p.add_argument('--seed-ncg', type=Path, help='Also select the IR compiler building the HEAD native tools')
    run_p.add_argument('--clang', default=os.environ.get('CLANG', 'clang'), help='Clang executable')
    run_p.add_argument('--wall-seconds', type=int, default=None, help='Override per-leg wall timeout in seconds')
    run_p.add_argument('--step-summary', type=Path, default=None, help='Optional GITHUB_STEP_SUMMARY markdown file')

    eval_p = sub.add_parser('evaluate', help='Evaluate an existing report JSON against config thresholds')
    eval_p.add_argument('--report', type=Path, required=True)
    eval_p.add_argument('--config', type=Path, default=DEFAULT_CONFIG)
    eval_p.add_argument('--mode', choices=('compare', 'trend'), default=None)
    eval_p.add_argument('--summary-out', type=Path, default=None)
    eval_p.add_argument('--json-out', type=Path, default=None)

    base_p = sub.add_parser('resolve-base', help='Resolve live base commit SHA for the current git/CI context')
    base_p.add_argument('--repo-root', type=Path, default=ROOT)
    base_p.add_argument('--base-ref', default=None)
    base_p.add_argument('--event-name', default=None)
    base_p.add_argument('--event-path', type=Path, default=None)
    return parser


def main(argv: list[str] | None = None) -> int:
    args = build_parser().parse_args(argv)
    if args.command == 'run':
        return cmd_run(args)
    if args.command == 'evaluate':
        return cmd_evaluate(args)
    if args.command == 'resolve-base':
        return cmd_resolve_base(args)
    raise ValueError(f'unknown command: {args.command}')


if __name__ == '__main__':
    raise SystemExit(main())
