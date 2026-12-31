"""Pinned-MLF longitudinal runtime codegen benchmark (Chain A, #464).

Separates compiler-backend codegen + runtime quality from HEAD frontend/algorithm
changes by compiling a fixed, mlf-ncg-capable MLF source revision (`mlf@PIN`)
with three compilers in the same CI round:
  1. `ghc_seed`: GHC -O2 compiling `mlf@PIN` (constant reference ruler across commits)
  2. `llvm_seed`: HEAD hosted `emlf`/`mlfpkg` + HEAD `runtime/` with `--backend=llvm`
  3. `ncg_seed`: HEAD hosted `emlf`/`mlfpkg` + HEAD `runtime/` with `--backend=mlf-ncg`

All three compiled `emlf@PIN` binaries then execute the identical workload:
cold-building `frozen-108` via the direct `fused` plan with `output_backend=mlf-ncg`
(zero external Clang dilution), linking against `mlf@PIN`'s own runtime object so
the emitted ABI of `emlf@PIN` remains stable even as `HEAD/runtime` evolves.
"""
from __future__ import annotations

import hashlib
import json
from pathlib import Path
import shlex
import shutil
import subprocess
import time
from typing import Any
import sys

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / 'shared'))
import manifest_toml

SCHEMA = 'pinned-codegen-v1'
SOURCE_SCHEMA = 'pinned-codegen-source-v1'
SEEDS = ('ghc_seed', 'llvm_seed', 'ncg_seed')
NATIVE_SEEDS = ('llvm_seed', 'ncg_seed')
GHC_IDENTITY = 'MLF/shared-haskell-v1 GHC'
NATIVE_IDENTITY = 'MLF/shared-haskell-v1 native-MLF'


class PinnedCodegenCompatibilityError(RuntimeError):
    """Raised when HEAD cannot compile the pinned MLF source revision."""


def compute_pinned_source_inventory(pin_root: Path, benchmark: Any) -> dict[str, Any]:
    """Compute canonical file count, library count, and SHA-256 digests for mlf@PIN."""
    root = Path(pin_root).resolve(strict=True)
    manifest_path = (root / 'mlf-package.json').resolve(strict=True)
    manifest = benchmark.load_json_unique(manifest_path)
    emlf_deps = manifest['executables']['emlf']['dependencies']
    dep_dirs = [root / manifest['dependencies'][dep]['path'] for dep in emlf_deps]

    entries: list[list[str]] = []
    seen: set[str] = set()

    def add(path: Path) -> None:
        resolved = path.resolve(strict=True)
        rel = resolved.relative_to(root).as_posix()
        if rel in seen:
            return
        seen.add(rel)
        entries.append([rel, benchmark.sha256_file(resolved)])

    add(manifest_path)
    add(root / 'shared-sources.json')
    add(root / 'host/ghc/app/emlf/Main.hs')
    for base in (root / 'bootstrap', *dep_dirs):
        for candidate in sorted(base.rglob('*')):
            if candidate.is_file() and candidate.suffix in ('.hs', '.emlf', '.json'):
                add(candidate)

    entries.sort()
    payload = json.dumps(entries, separators=(',', ':')).encode('utf-8')
    return {
        'file_count': len(entries),
        'library_count': len(emlf_deps),
        'manifest_sha256': benchmark.sha256_file(manifest_path),
        'runtime_tree_sha256': benchmark.runtime_tree_sha256(root / 'runtime'),
        'source_tree_sha256': hashlib.sha256(payload).hexdigest(),
    }


def materialize_pinned_source(
    benchmark: Any,
    repo_root: Path,
    dest: Path,
    expected: dict[str, Any],
) -> tuple[Path, dict[str, Any]]:
    """Extract pinned mlf@PIN via git archive and verify every cryptographic digest."""
    if not isinstance(expected, dict) or expected.get('schema') != SOURCE_SCHEMA:
        raise benchmark.ContractError(
            f'unsupported pinned_codegen_source schema: {expected.get("schema") if isinstance(expected, dict) else expected!r}'
        )
    pin_root = benchmark.extract_git_commit(repo_root, expected['commit'], dest)
    inv = compute_pinned_source_inventory(pin_root, benchmark)
    for field in ('file_count', 'library_count', 'manifest_sha256', 'runtime_tree_sha256', 'source_tree_sha256'):
        if inv[field] != expected.get(field):
            raise benchmark.ContractError(
                f'pinned_codegen_source {field} mismatch at {expected["commit"][:12]}: '
                f'{inv[field]!r} != {expected.get(field)!r}'
            )
    return pin_root, inv


def prepare_pinned_ghc_producer(
    benchmark: Any,
    *,
    pin_commit: str,
    pin_root: Path,
    head_sha: str,
    head_producer: Path,
    pinned_ghc_producer: Path | None,
    setup_dir: Path,
    ghc: Path,
    cc: Path,
    ghc_jobs: int,
    helper: Any,
) -> tuple[Path, float]:
    """Obtain an authenticated GHC -O2 producer for mlf@PIN (reuses HEAD when HEAD==PIN)."""
    if head_sha == pin_commit:
        producer_dir = head_producer.resolve(strict=True)
        benchmark.check_cli_contract(producer_dir / 'bin/emlf', GHC_IDENTITY, setup_dir)
        return producer_dir, 0.0
    if pinned_ghc_producer is not None:
        producer_dir = pinned_ghc_producer.resolve(strict=True)
        helper.authenticate(producer_dir, pin_root)
        benchmark.check_cli_contract(producer_dir / 'bin/emlf', GHC_IDENTITY, setup_dir)
        return producer_dir, 0.0
    start = time.monotonic()
    _, producer_dir, _ = benchmark.build_base_producer(
        base_sha=pin_commit,
        work_dir=setup_dir,
        ghc=ghc,
        cc=cc,
        helper=helper,
        base_source=pin_root,
        ghc_jobs=ghc_jobs,
    )
    elapsed = round(time.monotonic() - start, 6)
    benchmark.check_cli_contract(producer_dir / 'bin/emlf', GHC_IDENTITY, setup_dir)
    return producer_dir, elapsed


def _build_head_runner(benchmark: Any, repo_root: Path, clang: Path, dest: Path) -> Path:
    dest.parent.mkdir(parents=True, exist_ok=True)
    res = subprocess.run(
        [str(clang), '-O2', '-std=c11', '-Wall', '-Wextra', '-Werror',
         str(repo_root / 'runtime/mlf_build_runner.c'), '-o', str(dest)],
        cwd=str(dest.parent),
        env=benchmark.benchmark_env(),
        capture_output=True,
        text=True,
    )
    if res.returncode != 0:
        raise benchmark.ContractError(f'failed to compile HEAD mlf-build-runner:\n{res.stderr[-4000:]}')
    ver = subprocess.run(
        [str(dest), '--protocol-version'],
        cwd=str(dest.parent),
        env=benchmark.benchmark_env(),
        capture_output=True,
        text=True,
        check=True,
        timeout=30,
    )
    if ver.stdout != '1\n':
        raise benchmark.ContractError(f'unexpected HEAD mlf-build-runner protocol: {ver.stdout!r}')
    return dest.resolve(strict=True)


def native_package_overlay(benchmark: Any, pin_root: Path, overlay: Path) -> Path:
    """Give the HEAD manager a private TOML tree without changing the GHC seed."""
    root = pin_root.resolve(strict=True)
    if overlay.resolve().is_relative_to(root):
        raise ValueError('pinned package overlay must be outside the source archive')
    historical = 'mlf-package.json'
    shutil.copytree(root, overlay, ignore=shutil.ignore_patterns(historical))
    # Manifest loading visits all declared dependencies before target selection.
    # At this pin two more packages are declared than the nine measured libraries.
    pending = [root]
    seen = set()
    while pending:
        directory = pending.pop()
        if directory in seen:
            continue
        seen.add(directory)
        dest = overlay / directory.relative_to(root) / 'mlf.toml'
        package = benchmark.load_json_unique(directory / historical)
        dest.write_bytes(manifest_toml.encode_checked(package))
        for dep in package.get('dependencies', {}).values():
            pending.append((directory / dep['path']).resolve(strict=True))
    return overlay / 'mlf.toml'


def prepare_pinned_native_compiler(
    benchmark: Any,
    native_mod: Any,
    *,
    repo_root: Path,
    pin_root: Path,
    pin_cfg: dict[str, Any],
    head_producer: Path,
    runner_path: Path,
    clang: Path,
    seed_backend: str,
    setup_dir: Path,
    config: dict[str, Any],
    pin_cpu: int | None,
) -> dict[str, Any]:
    """Compile mlf@PIN's `emlf` using HEAD hosted mlfpkg/emlf + HEAD runtime/."""
    audit = benchmark.arm64
    if seed_backend not in (audit.LLVM, audit.DIRECT):
        raise ValueError(f'unsupported pinned seed_backend: {seed_backend!r}')
    setup_dir = benchmark.ensure_cold_directory(setup_dir, f'pinned-codegen-{seed_backend}')
    cache = setup_dir / 'cache'
    head_emlf = (head_producer / 'bin/emlf').resolve(strict=True)
    head_mlfpkg = (head_producer / 'bin/mlfpkg').resolve(strict=True)
    head_runtime = (repo_root / 'runtime/mlf_runtime.c').resolve(strict=True)
    pin_manifest = native_package_overlay(benchmark, pin_root, setup_dir / 'overlay')

    cfg = config['native']
    env = native_mod._native_env(
        benchmark,
        stats=False,
        divisor=int(cfg['gc_free_space_divisor']),
        runner=str(runner_path),
    )
    env['CC'] = str(clang)
    argv = [
        str(head_mlfpkg),
        '--manifest', str(pin_manifest),
        '--compiler', str(head_emlf),
        '--runtime', str(head_runtime),
        '--clang', str(clang),
        *(['--backend=' + seed_backend] if seed_backend == audit.DIRECT else []),
        '--locked', '--jobs', '1', '--timeout', '21600',
        '--cache-dir', str(cache),
        '--build-dir', str(setup_dir),
        'build', '--target', pin_cfg.get('target', 'emlf'),
    ]
    record = benchmark.run_bounded_command(
        f'pinned-{seed_backend}-build',
        argv,
        cwd=pin_manifest.parent,
        stdout_path=setup_dir / f'pinned-{seed_backend}-build.stdout',
        stderr_path=setup_dir / f'pinned-{seed_backend}-build.stderr',
        env=env,
        wall_seconds=int(cfg['setup_wall_seconds']),
        process_tree_rss_limit_bytes=int(cfg['process_tree_rss_limit_mib']) * 1024**2,
        address_space_limit_bytes=int(cfg['address_space_limit_mib']) * 1024**2,
        disk_free_floor_bytes=int(cfg['disk_free_floor_mib']) * 1024**2,
        pin_cpu=pin_cpu,
    )
    benchmark.save_json_atomic(setup_dir / f'pinned-{seed_backend}-build.json', record)
    if record['exit_code'] != 0:
        tail = Path(record['stderr']).read_text(encoding='utf-8', errors='replace')[-4000:]
        raise PinnedCodegenCompatibilityError(
            f"pinned mlf@{pin_cfg['commit'][:12]} failed to compile under HEAD ({seed_backend}, rc={record['exit_code']}); "
            f"if HEAD intentionally changed language/manifest/runtime contracts, bump pinned_codegen_source as a "
            f"versioned cohort per #464.\n{tail}"
        )

    report_path = setup_dir / 'build-report.json'
    build_report = benchmark.load_json_unique(report_path)
    toolchain = build_report.get('toolchain') or {}
    head_emlf_sha = benchmark.sha256_file(head_emlf)
    head_mlfpkg_sha = benchmark.sha256_file(head_mlfpkg)
    clang_sha = benchmark.sha256_file(clang)
    runner_sha = benchmark.sha256_file(runner_path)
    if (build_report.get('complete') is not True
            or build_report.get('implementation') != 'MLF'
            or toolchain.get('implementation-identity') != GHC_IDENTITY
            or build_report.get('cache_directory') != str(cache)
            or (toolchain.get('compiler') or {}).get('sha256') != head_emlf_sha
            or (toolchain.get('manager') or {}).get('sha256') != head_mlfpkg_sha
            or (toolchain.get('clang') or {}).get('sha256') != clang_sha
            or not build_report.get('scheduler')
            or len(build_report.get('scheduler_results') or []) != len(build_report['scheduler'])
            or any(r.get('complete') is not True or r.get('exit_code') != 0 for r in build_report['scheduler_results'])
            or any((s.get('helper') or {}).get('sha256') != runner_sha for s in build_report['scheduler'])):
        raise benchmark.ContractError(f'pinned {seed_backend} build-report provenance verification failed')

    object_trace = None
    if seed_backend == audit.DIRECT:
        target = benchmark.direct_ncg_target()
        if target is None:
            raise benchmark.ContractError('pinned mlf-ncg seed requires a supported direct target')
        object_trace = audit.pack_trace(
            build_report,
            str(head_emlf),
            str(clang),
            str(head_runtime),
            libraries=int(pin_cfg['library_count']),
            programs=1,
            target=target,
        )
    elif toolchain.get('backend') == audit.DIRECT:
        raise benchmark.ContractError('pinned llvm seed unexpectedly used mlf-ncg backend')

    pubs = build_report.get('pending-publications') or []
    target_name = pin_cfg.get('target', 'emlf')
    if [p.get('name') for p in pubs] != [target_name]:
        raise benchmark.ContractError(f'unexpected pinned publication inventory: {pubs!r}')
    pub = pubs[0]
    emlf_bin = (setup_dir / 'bin' / target_name).resolve(strict=True)
    emlf_sha = benchmark.sha256_file(emlf_bin)
    if emlf_sha != (pub.get('files') or {}).get('program'):
        raise benchmark.ContractError(f'pinned {seed_backend} published emlf sha256 mismatch')
    benchmark.check_cli_contract(emlf_bin, NATIVE_IDENTITY, setup_dir)

    return {
        'seed_backend': seed_backend,
        'output_backend': audit.DIRECT,
        'compiler_path': str(emlf_bin),
        'compiler_sha256': emlf_sha,
        'compiler_bytes': emlf_bin.stat().st_size,
        'compiler_runtime_tree_sha256': benchmark.runtime_tree_sha256(repo_root / 'runtime'),
        'setup_wall_seconds': record['wall_seconds'],
        'object_trace': object_trace,
    }


def prepare_pinned_execution_setup(
    benchmark: Any,
    *,
    pin_root: Path,
    pin_ghc_emlf: Path,
    setup_dir: Path,
    clang: Path,
    crate_cli: Any,
    prepare_shapes: Any,
) -> dict[str, Any]:
    """Prepare mlf@PIN's own runtime.o and checked builtin pair for compiling frozen-108."""
    setup_dir = benchmark.ensure_cold_directory(setup_dir, 'pinned-exec-setup')

    def run_prep(name: str, argv: list[Any]) -> None:
        log = setup_dir / f'prep-{name}.log'
        with log.open('wb') as stream:
            res = subprocess.run(
                [str(x) for x in argv],
                cwd=str(setup_dir),
                env=benchmark.benchmark_env(),
                stdout=stream,
                stderr=subprocess.STDOUT,
            )
        if res.returncode != 0:
            tail = log.read_text(encoding='utf-8', errors='replace')[-4000:]
            raise benchmark.ContractError(f'pinned exec setup {name} failed (rc={res.returncode}):\n{tail}')

    cflags = prepare_shapes.runtime_cflags()
    libs = shlex.split(subprocess.check_output(['pkg-config', '--libs', 'gmp'], text=True))
    runtime_obj = setup_dir / 'pin-runtime.o'
    run_prep('pin-runtime', prepare_shapes.runtime_command(clang, pin_root, cflags, runtime_obj))

    protocol = crate_cli.detect(pin_ghc_emlf)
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
            'frozen-build/pinned-builtin',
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
        'pin-builtin',
        [pin_ghc_emlf, *crate_cli.stage(protocol, 'checked'), spec, '-o', builtin_work / 'fixture'],
    )
    qrep = benchmark.load_json_unique(Path(str(builtin_work / 'fixture') + '.queries'))
    if (qrep.get('inferred_groups') != 1
            or qrep.get('reused_groups') != 0
            or any(g.get('cached') is not False for g in qrep.get('groups', []))):
        raise benchmark.ContractError('pinned builtin preparation did not infer exactly 1 fresh group')
    for suffix in ('.mlfci', '.mlfco'):
        if not Path(str(builtin_prefix) + suffix).is_file():
            raise benchmark.ContractError(f'missing pinned builtin artifact: {builtin_prefix}{suffix}')

    return {
        'clang': str(clang),
        'runtime_obj': str(runtime_obj),
        'runtime_obj_sha256': benchmark.sha256_file(runtime_obj),
        'libs': libs,
        'builtin_prefix': str(builtin_prefix),
        'crate_cli': protocol,
        'inspect_emlf': str(pin_ghc_emlf),
    }


def run_pinned_fused_leg(
    benchmark: Any,
    native_mod: Any,
    *,
    seed_key: str,
    pin_commit: str,
    compiler_path: Path,
    compiler_sha256: str,
    is_native_compiler: bool,
    exec_setup: dict[str, Any],
    workload: dict[str, Any],
    crate_rows: list[dict[str, Any]],
    cold_dir: Path,
    config: dict[str, Any],
    pin_cpu: int | None,
    fused_plan: Any,
) -> dict[str, Any]:
    """Time one mlf@PIN compiler cold-building frozen-108 via fused mlf-ncg."""
    label = f'pinned-{seed_key.replace("_", "-")}'
    audit = benchmark.arm64
    target = benchmark.direct_ncg_target()
    if target is None:
        raise benchmark.ContractError('pinned codegen benchmark requires a supported direct target')

    benchmark.verify_cold_directory_clean(cold_dir, label)
    crates, specs = fused_plan.write_plan(cold_dir, crate_rows, workload['entry'], exec_setup['builtin_prefix'])

    cfg = config['native']
    wall_limit = int(cfg['wall_limit_seconds'])
    rss_limit = int(cfg['process_tree_rss_limit_mib']) * 1024**2
    as_limit = int(cfg['address_space_limit_mib']) * 1024**2
    disk_floor = int(cfg['disk_free_floor_mib']) * 1024**2

    compiler = str(compiler_path.resolve(strict=True))
    if benchmark.sha256_file(Path(compiler)) != compiler_sha256:
        raise benchmark.ContractError(f'{label} compiler changed before measurement')
    inputs = [
        *specs,
        Path(exec_setup['runtime_obj']),
        *(Path(exec_setup['builtin_prefix'] + ext) for ext in ('.mlfci', '.mlfco')),
    ]
    pins = {str(p): benchmark.sha256_file(p) for p in inputs}
    pins[compiler] = compiler_sha256

    compiler_env = (
        native_mod._native_env(benchmark, stats=True, divisor=int(cfg['gc_free_space_divisor']))
        if is_native_compiler
        else benchmark.benchmark_env()
    )
    program_o = cold_dir / 'program.o'
    emlf_bin = cold_dir / 'emlf'
    emlf_argv = [
        compiler,
        'build', '--emit', 'object', '--object', str(program_o),
        *audit.target_args(target),
        '--steps', str(cold_dir / 'build.plan'),
        str(cold_dir / 'crate.spec'),
        '-o', str(cold_dir / 'unit'),
    ]
    benchmark.validate_cold_mlf_command(emlf_argv, cold_dir)
    stage_emit = benchmark.run_bounded_command(
        f'{label}:source-to-object',
        emlf_argv,
        cwd=cold_dir,
        stdout_path=cold_dir / 'source-to-object.stdout',
        stderr_path=cold_dir / 'source-to-object.stderr',
        env=compiler_env,
        wall_seconds=wall_limit,
        process_tree_rss_limit_bytes=rss_limit,
        address_space_limit_bytes=as_limit,
        disk_free_floor_bytes=disk_floor,
        pin_cpu=pin_cpu,
    )
    if stage_emit['exit_code'] != 0:
        raise benchmark.ContractError(f"{label} source-to-object failed with exit code {stage_emit['exit_code']}")
    if not program_o.is_file() or program_o.stat().st_size == 0:
        raise benchmark.ContractError(f'{label} produced missing or empty program.o')

    stage_link = benchmark.run_bounded_command(
        f'{label}:native-link',
        [exec_setup['clang'], '-O2', str(program_o), exec_setup['runtime_obj'],
         *exec_setup['libs'], '-lm', '-lpthread', '-ldl', '-o', str(emlf_bin)],
        cwd=cold_dir,
        stdout_path=cold_dir / 'native-link.stdout',
        stderr_path=cold_dir / 'native-link.stderr',
        env=benchmark.benchmark_env(),
        wall_seconds=wall_limit,
        process_tree_rss_limit_bytes=rss_limit,
        address_space_limit_bytes=as_limit,
        disk_free_floor_bytes=disk_floor,
        pin_cpu=pin_cpu,
    )
    if stage_link['exit_code'] != 0:
        raise benchmark.ContractError(f"{label} native-link failed with exit code {stage_link['exit_code']}")
    if not emlf_bin.is_file() or emlf_bin.stat().st_size == 0:
        raise benchmark.ContractError(f'{label} produced missing or empty emlf binary')

    fresh_groups = 0
    reused_groups = 0
    crate_summaries: list[dict[str, Any]] = []
    for index, crate in enumerate(crates):
        prefix = Path(crate['prefix'])
        inspect = subprocess.run(
            [exec_setup['inspect_emlf'], '--show-crate', str(prefix.with_suffix('.mlfci'))],
            cwd=str(cold_dir),
            env=benchmark.benchmark_env(),
            capture_output=True,
            text=True,
            check=True,
            timeout=60,
        )
        q_report = benchmark.load_json_unique(prefix.with_suffix('.queries'))
        if q_report.get('reused_groups', 0) != 0 or any(g.get('cached') is not False for g in q_report.get('groups', [])):
            raise benchmark.ColdnessError(
                f"{label} reused cached groups in crate {crate['id']}: reused={q_report.get('reused_groups')}"
            )
        groups = fused_plan.checked_crate(crate, q_report, inspect.stdout, executable=(index == len(crates) - 1))
        fresh_groups += len(groups)
        reused_groups += int(q_report['reused_groups'])
        crate_summaries.append({
            'id': crate['id'],
            'modules': len(crate['modules']),
            'fresh_groups': len(groups),
            'reused_groups': int(q_report['reused_groups']),
        })

    module_count = sum(c['modules'] for c in crate_summaries)
    if module_count != workload['module_count']:
        raise benchmark.ContractError(f'{label} did not cover the frozen module inventory')
    cli = benchmark.check_cli_contract(emlf_bin, NATIVE_IDENTITY, cold_dir)
    for path, digest in pins.items():
        if benchmark.sha256_file(Path(path)) != digest:
            raise benchmark.ContractError(f'{label} input changed during measurement: {path}')

    stages = [stage_emit, stage_link]
    if any(item.suffix in ('.ll', '.bc', '.s', '.S') for item in cold_dir.rglob('*')):
        raise benchmark.ContractError(f'{label} in-process compilation produced an intermediate file')
    unit = dict(kind='object', backend=audit.DIRECT, emitted_path=str(program_o),
                object=audit.object_file(program_o, target=target))
    audit.validate_direct(stages, compiler, exec_setup['clang'], [unit], libraries=0,
                          programs=1, runtime=exec_setup['runtime_obj'], target=target)

    extra_stats: dict[str, Any] = {}
    if is_native_compiler:
        extra_stats['gc'] = native_mod.collect_gc_stats(
            benchmark,
            {'commands': [stage_emit]},
            cold_dir,
            Path(stage_emit['stderr']),
            Path(compiler),
        )

    total_wall = round(sum(s['wall_seconds'] for s in stages), 6)
    total_user = round(sum(s['user_seconds'] for s in stages), 6)
    total_sys = round(sum(s['system_seconds'] for s in stages), 6)
    peak_rss = max(s['max_rss_bytes'] for s in stages)
    sampled_peak_rss = max(s['sampled_process_tree_peak_rss_bytes'] for s in stages)

    return {
        'label': label,
        'status': 'passed',
        'passed': True,
        'commit_sha': pin_commit,
        'endpoint': 'crate-plan-native-v1' if is_native_compiler else 'crate-plan-v1',
        'output_backend': audit.DIRECT,
        'producer_sha256': compiler_sha256,
        'runtime_object_sha256': pins[exec_setup['runtime_obj']],
        'cold_dir': str(cold_dir),
        'cpu_pinned': pin_cpu,
        'jobs': 1,
        'module_count': module_count,
        'crate_count': len(crates),
        'fresh_groups': fresh_groups,
        'reused_groups': reused_groups,
        'wall_seconds': total_wall,
        'user_seconds': total_user,
        'system_seconds': total_sys,
        'cpu_seconds': round(total_user + total_sys, 6),
        'peak_rss_bytes': peak_rss,
        'emlf_peak_rss_bytes': stage_emit['max_rss_bytes'],
        'sampled_process_tree_peak_rss_bytes': sampled_peak_rss,
        'cli_checks': cli,
        'stages': stages,
        'artifacts': {
            'program_o': {
                'path': str(program_o),
                'bytes': program_o.stat().st_size,
                'sha256': benchmark.sha256_file(program_o),
            },
            'emlf': {
                'path': str(emlf_bin),
                'bytes': emlf_bin.stat().st_size,
                'sha256': benchmark.sha256_file(emlf_bin),
            },
        },
        **extra_stats,
    }


def run_pinned_codegen_benchmark(
    benchmark: Any,
    native_mod: Any,
    *,
    repo_root: Path,
    head_sha: str,
    head_producer: Path,
    head_runner: Path | None,
    pinned_ghc_producer: Path | None,
    ghc: Path,
    cc: Path,
    ghc_jobs: int,
    clang: Path,
    workload: dict[str, Any],
    crate_rows: list[dict[str, Any]],
    ref_probe: Any,
    output: Path,
    setup_root: Path,
    config: dict[str, Any],
    pin_cpu: int | None,
    fused_plan: Any,
    crate_cli: Any,
    prepare_shapes: Any,
    helper: Any,
) -> dict[str, Any]:
    """Run full Chain A benchmark: HEAD builds mlf@PIN via GHC/LLVM/NCG, then times frozen-108."""
    pin_cfg = config.get('pinned_codegen_source')
    if not isinstance(pin_cfg, dict):
        raise benchmark.ContractError('config.json is missing pinned_codegen_source section')
    pin_commit = pin_cfg['commit']
    audit = benchmark.arm64

    pin_root, inv = materialize_pinned_source(
        benchmark, repo_root, output / 'pinned-codegen-source', pin_cfg
    )
    pin_setup_root = benchmark.ensure_cold_directory(setup_root / 'pinned-codegen', 'pinned-codegen-setup')

    runner_path = head_runner
    if runner_path is None or not Path(runner_path).is_file():
        runner_path = _build_head_runner(benchmark, repo_root, clang, pin_setup_root / 'mlf-build-runner')

    ghc_setup_dir = benchmark.ensure_cold_directory(pin_setup_root / 'ghc-producer', 'pinned-ghc-producer')
    pin_ghc_dir, ghc_setup_s = prepare_pinned_ghc_producer(
        benchmark,
        pin_commit=pin_commit,
        pin_root=pin_root,
        head_sha=head_sha,
        head_producer=head_producer,
        pinned_ghc_producer=pinned_ghc_producer,
        setup_dir=ghc_setup_dir,
        ghc=ghc,
        cc=cc,
        ghc_jobs=ghc_jobs,
        helper=helper,
    )
    pin_ghc_emlf = (pin_ghc_dir / 'bin/emlf').resolve(strict=True)
    pin_ghc_emlf_sha = benchmark.sha256_file(pin_ghc_emlf)

    llvm_prod = prepare_pinned_native_compiler(
        benchmark, native_mod,
        repo_root=repo_root, pin_root=pin_root, pin_cfg=pin_cfg,
        head_producer=head_producer, runner_path=Path(runner_path), clang=clang,
        seed_backend=audit.LLVM, setup_dir=pin_setup_root / 'llvm-seed',
        config=config, pin_cpu=pin_cpu,
    )
    ncg_prod = prepare_pinned_native_compiler(
        benchmark, native_mod,
        repo_root=repo_root, pin_root=pin_root, pin_cfg=pin_cfg,
        head_producer=head_producer, runner_path=Path(runner_path), clang=clang,
        seed_backend=audit.DIRECT, setup_dir=pin_setup_root / 'ncg-seed',
        config=config, pin_cpu=pin_cpu,
    )

    exec_setup = prepare_pinned_execution_setup(
        benchmark,
        pin_root=pin_root,
        pin_ghc_emlf=pin_ghc_emlf,
        setup_dir=pin_setup_root / 'exec',
        clang=clang,
        crate_cli=crate_cli,
        prepare_shapes=prepare_shapes,
    )

    compilers = (
        ('ghc_seed', pin_ghc_emlf, pin_ghc_emlf_sha, False),
        ('llvm_seed', Path(llvm_prod['compiler_path']), llvm_prod['compiler_sha256'], True),
        ('ncg_seed', Path(ncg_prod['compiler_path']), ncg_prod['compiler_sha256'], True),
    )
    lanes: dict[str, Any] = {}
    for seed_key, comp_path, comp_sha, is_native in compilers:
        cold_dir = benchmark.ensure_cold_directory(
            output / f'cold-pinned-{seed_key.replace("_", "-")}-mlf',
            f'pinned-{seed_key}',
        )
        run = run_pinned_fused_leg(
            benchmark, native_mod,
            seed_key=seed_key,
            pin_commit=pin_commit,
            compiler_path=comp_path,
            compiler_sha256=comp_sha,
            is_native_compiler=is_native,
            exec_setup=exec_setup,
            workload=workload,
            crate_rows=crate_rows,
            cold_dir=cold_dir,
            config=config,
            pin_cpu=pin_cpu,
            fused_plan=fused_plan,
        )
        run['type_probe'] = benchmark.matrix.smoke(benchmark, run)
        if run['type_probe'] != ref_probe:
            raise ValueError(f'pinned_codegen {seed_key} type query differs from the GHC reference')
        lanes[seed_key] = run
        print(
            f"Pinned mlf@{pin_commit[:7]} {seed_key} wall={run['wall_seconds']:.2f}s "
            f"cpu={run['cpu_seconds']:.2f}s peak={benchmark.fmt_mib(run['peak_rss_bytes'])}",
            flush=True,
        )

    w_ghc = lanes['ghc_seed']['wall_seconds']
    w_llvm = lanes['llvm_seed']['wall_seconds']
    w_ncg = lanes['ncg_seed']['wall_seconds']
    return {
        'schema': SCHEMA,
        'pin_commit': pin_commit,
        'pin_source_tree_sha256': inv['source_tree_sha256'],
        'pin_runtime_tree_sha256': inv['runtime_tree_sha256'],
        'compiler_runtime_tree_sha256': benchmark.runtime_tree_sha256(repo_root / 'runtime'),
        'output_backend': audit.DIRECT,
        'setup_wall_seconds': {
            'ghc_seed': ghc_setup_s,
            'llvm_seed': llvm_prod['setup_wall_seconds'],
            'ncg_seed': ncg_prod['setup_wall_seconds'],
        },
        'producers': {
            'ghc_seed': {
                'seed_backend': 'ghc',
                'compiler_sha256': pin_ghc_emlf_sha,
                'compiler_bytes': pin_ghc_emlf.stat().st_size,
            },
            'llvm_seed': {
                'seed_backend': audit.LLVM,
                'compiler_sha256': llvm_prod['compiler_sha256'],
                'compiler_bytes': llvm_prod['compiler_bytes'],
            },
            'ncg_seed': {
                'seed_backend': audit.DIRECT,
                'compiler_sha256': ncg_prod['compiler_sha256'],
                'compiler_bytes': ncg_prod['compiler_bytes'],
            },
        },
        'lanes': lanes,
        'ratios': {
            'ncg_over_llvm_wall': round(w_ncg / w_llvm, 6),
            'ncg_over_ghc_wall': round(w_ncg / w_ghc, 6),
            'llvm_over_ghc_wall': round(w_llvm / w_ghc, 6),
        },
    }


def render_markdown_section(benchmark: Any, pinned: dict[str, Any]) -> list[str]:
    """Render a compact Markdown summary table for GITHUB_STEP_SUMMARY."""
    lanes = pinned.get('lanes') or {}
    ratios = pinned.get('ratios') or {}
    pin_short = str(pinned.get('pin_commit', '?'))[:12]
    lines = [
        f'### Pinned Codegen Quality (`mlf@{pin_short}` -> `frozen-108` via `mlf-ncg`)',
        '',
        'Measures pure `HEAD` backend codegen + `HEAD` runtime quality by compiling the exact same pinned '
        f'`mlf@{pin_short}` source with `GHC -O2`, `HEAD LLVM`, and `HEAD mlf-ncg`, then timing all three '
        'binaries on `frozen-108` (`fused`, `output_backend=mlf-ncg`, zero Clang dilution).',
        '',
        '| Compiler of `mlf@PIN` | Wall (s) | CPU (s) | Peak RSS | vs GHC-seed | vs LLVM-seed |',
        '| --- | ---: | ---: | ---: | ---: | ---: |',
    ]
    rows = (
        ('ghc_seed', 'GHC -O2 (constant ref)', '1.000x', '—'),
        ('llvm_seed', 'HEAD LLVM + Clang -O2',
         benchmark._fmt_num(ratios.get('llvm_over_ghc_wall'), '.3f', 'x'), '1.000x'),
        ('ncg_seed', 'HEAD mlf-ncg',
         benchmark._fmt_num(ratios.get('ncg_over_ghc_wall'), '.3f', 'x'),
         benchmark._fmt_num(ratios.get('ncg_over_llvm_wall'), '.3f', 'x')),
    )
    for key, label, vs_ghc, vs_llvm in rows:
        run = lanes.get(key) or {}
        lines.append(
            f"| **{label}** | {benchmark._fmt_num(run.get('wall_seconds'))} | "
            f"{benchmark._fmt_num(run.get('cpu_seconds'))} | "
            f"{benchmark.fmt_mib(run.get('peak_rss_bytes'))} | {vs_ghc} | {vs_llvm} |"
        )
    lines.append('')
    return lines
