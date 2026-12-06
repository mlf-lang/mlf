"""Native producer preparation and the frozen production split cold-build lane.

Producer construction is outside the measured target build. Collection logs
report allocations observed at collection boundaries, a lower bound that omits
each process's final allocation tail. Kernel wait4 RSS is the headline memory
metric; sampled process-tree RSS is only a watchdog/diagnostic and can count
fork-shared pages more than once.
"""
from __future__ import annotations

import hashlib
import json
import os
from pathlib import Path
import re
import resource
import shutil
import subprocess
import sys
from typing import Any

NATIVE_IDENTITY = 'MLF/shared-haskell-v1 native-MLF'
ENDPOINT = 'production-split-native-v1'
ALLOCATION_NOTE = (
    'Sum of allocations observed at collection boundaries in distinct stderr '
    'streams; a lower bound excluding allocations after the last collection '
    'and short probe processes whose stderr is not retained by the manager.'
)


def _require(ok: bool, message: str) -> None:
    if not ok:
        raise ValueError(message)


def _file(benchmark: Any, path: Path) -> dict[str, Any]:
    path = path.resolve(strict=True)
    return {'path': str(path), 'bytes': path.stat().st_size,
            'sha256': benchmark.sha256_file(path)}


def _native_env(benchmark: Any, prefix: str, *, stats: bool,
                divisor: int, runner: str | None = None) -> dict[str, str]:
    env = benchmark.benchmark_env()
    # A caller's collector/diagnostic tuning must not silently change this lane.
    for key in list(env):
        if key.startswith('GC_') or key in ('MLF_QUERY_PROFILE', 'MLF_NATIVE_GC_DIR'):
            del env[key]
    env.update(MLF_GC_PREFIX=prefix, GC_FREE_SPACE_DIVISOR=str(divisor), GC_MARKERS='1')
    if stats:
        env['GC_PRINT_STATS'] = '1'
    if runner:
        env['MLF_BUILD_RUNNER'] = runner
    else:
        env.pop('MLF_BUILD_RUNNER', None)
    return env


def _run(benchmark: Any, name: str, argv: list[Any], *, cwd: Path,
         log_dir: Path, env: dict[str, str], cfg: dict[str, Any],
         pin_cpu: int, setup: bool = False) -> dict[str, Any]:
    record = benchmark.run_bounded_command(
        name, [str(arg) for arg in argv], cwd=cwd,
        stdout_path=log_dir / (name + '.stdout'),
        stderr_path=log_dir / (name + '.stderr'), env=env,
        wall_seconds=int(cfg['setup_wall_seconds'] if setup else cfg['wall_limit_seconds']),
        process_tree_rss_limit_bytes=int(cfg['process_tree_rss_limit_mib']) * 1024**2,
        address_space_limit_bytes=int(cfg['address_space_limit_mib']) * 1024**2,
        disk_free_floor_bytes=int(cfg['disk_free_floor_mib']) * 1024**2,
        pin_cpu=pin_cpu,
    )
    benchmark.save_json_atomic(log_dir / (name + '.json'), record)
    _require(record['exit_code'] == 0, f'{name} failed; see {record["stderr"]}')
    return record


def _prepare_gc_prefix(setup_dir: Path) -> Path:
    """Expose the installed static collector with a stable, small include tree."""
    def variable(name: str) -> Path:
        value = subprocess.check_output(
            ['pkg-config', '--variable=' + name, 'bdw-gc'], text=True, timeout=30).strip()
        _require(bool(value), 'pkg-config returned an empty BDWGC ' + name)
        return Path(value).resolve(strict=True)

    include = variable('includedir')
    archive = variable('libdir') / 'libgc.a'
    _require((include / 'gc').is_dir() and (include / 'gc.h').is_file()
             and archive.is_file(), 'static BDWGC headers/archive are required')
    prefix = setup_dir / 'gc-prefix'
    (prefix / 'include').mkdir(parents=True)
    (prefix / 'lib').mkdir()
    shutil.copytree(include / 'gc', prefix / 'include/gc')
    shutil.copyfile(include / 'gc.h', prefix / 'include/gc.h')
    (prefix / 'lib/libgc.a').symlink_to(archive.resolve())
    return prefix


def _verify_pins(benchmark: Any, pins: dict[str, str]) -> None:
    for name, expected in pins.items():
        _require(benchmark.sha256_file(Path(name)) == expected,
                 'Native benchmark input changed: ' + name)


def prepare_native_producer(benchmark: Any, repo_root: Path, producer: Path,
                            setup_dir: Path, clang: Path, config: dict[str, Any],
                            pin_cpu: int | None) -> dict[str, Any]:
    """Build authenticated current-commit native emlf/mlfpkg before any timing."""
    cfg = config['native']
    _require(cfg['endpoint'] == ENDPOINT, 'unsupported Native benchmark endpoint')
    _require(sys.platform == 'linux' and pin_cpu is not None,
             'Native production split benchmark requires Linux CPU affinity')
    setup_dir = benchmark.ensure_cold_directory(setup_dir, 'native-producer-setup')
    prefix = _prepare_gc_prefix(setup_dir)
    head = benchmark.git_output(repo_root, 'rev-parse', 'HEAD^{commit}')
    runtime_inputs = [p for p in (repo_root / 'runtime').iterdir()
                      if p.is_file() and p.suffix in ('.c', '.h')]
    inputs = [producer / 'receipt.json', producer / 'bin/emlf', producer / 'bin/mlfpkg',
              clang, repo_root / 'tools/shared/build_native_seed.py', *runtime_inputs,
              *[p for p in (prefix / 'include').rglob('*') if p.is_file()],
              prefix / 'lib/libgc.a']
    pins = {str(p.resolve()): benchmark.sha256_file(p) for p in inputs}
    seed = setup_dir / 'seed'
    env = _native_env(benchmark, str(prefix), stats=False,
                      divisor=int(cfg['gc_free_space_divisor']))
    env['CC'] = str(clang)
    record = _run(
        benchmark, 'native-producer-build',
        [sys.executable, '-B', repo_root / 'tools/shared/build_native_seed.py', seed,
         '--ghc-build-dir', producer], cwd=repo_root, log_dir=setup_dir,
        env=env, cfg=cfg, pin_cpu=pin_cpu, setup=True)
    receipt_path = seed / 'bootstrap.json'
    receipt = benchmark.load_json_unique(receipt_path)
    _require(receipt.get('complete') is True and receipt.get('source') == head
             and receipt.get('route') == 'ghc-to-native',
             'Native producer is not a complete current-commit bootstrap')
    stage0, stage1 = receipt['stage0'], receipt['stage1']
    _require(stage0['receipt']['sha256'] == pins[str((producer / 'receipt.json').resolve())]
             and stage1['identity'] == NATIVE_IDENTITY,
             'Native producer does not descend from the selected hosted producer')
    tools = {name: _file(benchmark, seed / 'bin' / name) for name in ('emlf', 'mlfpkg')}
    tools['runner'] = _file(benchmark, seed / 'bin/mlf-build-runner')
    for name in ('emlf', 'mlfpkg'):
        _require(tools[name]['sha256'] == stage1['tools'][name]['sha256'],
                 'Native producer publication mismatch: ' + name)
    _require(tools['runner']['sha256'] == stage1['runner']['sha256'],
             'Native producer scheduler publication mismatch')
    _verify_pins(benchmark, pins)
    pins.update({tool['path']: tool['sha256'] for tool in tools.values()})
    pins[str(receipt_path)] = benchmark.sha256_file(receipt_path)
    pins[stage1['report']['path']] = stage1['report']['sha256']
    result = {
        'source_commit': head, 'identity': NATIVE_IDENTITY, 'tools': tools,
        'bootstrap_receipt': _file(benchmark, receipt_path),
        'hosted_compiler': str((producer / 'bin/emlf').resolve()),
        'clang': str(clang), 'runtime': str((repo_root / 'runtime/mlf_runtime.c').resolve()),
        'gc_prefix': str(prefix), 'collector_archive': _file(benchmark, prefix / 'lib/libgc.a'),
        'collector_version': subprocess.check_output(
            ['pkg-config', '--modversion', 'bdw-gc'], text=True, timeout=30).strip(),
        'setup_wall_seconds': record['wall_seconds'], 'setup_measurement': record,
        'cpu_pinned': pin_cpu, 'stack_rlimit_bytes': list(resource.getrlimit(resource.RLIMIT_STACK)),
        'gc_environment': {'GC_FREE_SPACE_DIVISOR': env['GC_FREE_SPACE_DIVISOR'],
                           'GC_MARKERS': env['GC_MARKERS']},
        'input_sha256': pins,
    }
    benchmark.save_json_atomic(setup_dir / 'native-producer.json', result)
    return result


def parse_gc_stats(text: str) -> dict[str, Any] | None:
    """Parse one process stream without treating incomplete allocation tails as total."""
    allocations = re.findall(r'^--> Marking for collection #(\d+) after (\d+) allocated bytes\s*$',
                             text, re.M)
    complete = re.findall(r'^Complete collection took (\d+) ms (\d+) ns\s*$', text, re.M)
    stopped = re.findall(r'^World-stopped marking took (\d+) ms (\d+) ns(?: \([^\n]*\))?\s*$',
                         text, re.M)
    if not allocations and not complete and not stopped:
        return None
    _require(bool(allocations), 'GC timings without allocation collection records')
    ids = [int(number) for number, _ in allocations]
    _require(ids == sorted(set(ids)),
             'duplicate or unordered GC collections; stderr may combine multiple processes')
    # This lane clears collector overrides and uses the runtime's default
    # non-incremental full collections. BDWGC prints one completed collection
    # and world-stop timing for each marking record; partial final records must
    # not silently produce apparently valid totals after an interrupted write.
    _require(len(complete) == len(allocations) == len(stopped),
             'incomplete BDWGC collection timing stream')
    heaps = [int(value) * 1024 for value in re.findall(
        r'^GC #\d+ freed -?\d+ bytes, heap (\d+) KiB\b', text, re.M)]
    seconds = lambda rows: round(sum(int(ms) / 1000 + int(ns) / 1_000_000_000
                                    for ms, ns in rows), 9)
    return {
        'observed_allocated_bytes_at_collections': sum(int(n) for _, n in allocations),
        'collection_count': len(allocations), 'complete_collection_count': len(complete),
        'complete_collection_seconds': seconds(complete),
        'world_stopped_seconds': seconds(stopped),
        'peak_heap_bytes': max(heaps, default=0),
    }


def collect_gc_stats(benchmark: Any, report: dict[str, Any], products: Path,
                     top_stderr: Path, compiler: Path) -> dict[str, Any]:
    compiler = compiler.resolve()
    compiler_logs = {Path(c['stderr']).resolve() for c in report['commands']
                     if c['argv'] and Path(c['argv'][0]).resolve() == compiler}
    required_logs = {Path(c['stderr']).resolve() for c in report['commands']
                     if c['argv'] and Path(c['argv'][0]).resolve() == compiler
                     and len(c['argv']) > 1 and c['argv'][1] == 'build'}
    # Package reports reference worker command streams too; read each physical
    # path once, not once per report mentioning it. Never deduplicate by content:
    # two distinct processes may legitimately print identical collection logs.
    paths = {top_stderr.resolve(), *[p.resolve() for p in products.rglob('*.stderr')]}
    _require(compiler_logs <= paths, 'missing compiler stderr evidence')
    streams = []
    for path in sorted(paths):
        stats = parse_gc_stats(path.read_text(encoding='utf-8', errors='replace'))
        if stats is None:
            _require(path not in required_logs, 'compiler did not emit GC collection statistics')
            continue
        role = ('compiler' if path in compiler_logs else 'manager'
                if path == top_stderr.resolve() or path.name == 'worker.stderr' else 'other')
        streams.append({'path': str(path), 'sha256': benchmark.sha256_file(path), 'role': role, **stats})
    _require(streams and any(s['role'] == 'compiler' for s in streams),
             'Native build has no compiler GC statistics')
    summed = ('observed_allocated_bytes_at_collections', 'collection_count',
              'complete_collection_count', 'complete_collection_seconds', 'world_stopped_seconds')
    totals = {key: sum(s[key] for s in streams) for key in summed}
    for key in ('complete_collection_seconds', 'world_stopped_seconds'):
        totals[key] = round(totals[key], 9)
    return {'measurement': 'GC_PRINT_STATS', 'allocation_is_lower_bound': True,
            'allocation_note': ALLOCATION_NOTE, **totals,
            'peak_heap_bytes': max(s['peak_heap_bytes'] for s in streams),
            'stream_count': len(streams),
            'compiler_stream_count': sum(s['role'] == 'compiler' for s in streams),
            'manager_stream_count': sum(s['role'] == 'manager' for s in streams),
            'streams': streams}


def _llvm_inventory(benchmark: Any, cache: Path, expected_count: int) -> dict[str, Any]:
    # Native emission can retain copies at several pipeline stages. Count each
    # distinct LLVM payload once and retain all paths for audit.
    unique: dict[str, dict[str, Any]] = {}
    for path in sorted(cache.rglob('*.ll')):
        row = _file(benchmark, path)
        _require(row['bytes'] > 0, 'empty Native LLVM artifact: ' + str(path))
        if row['sha256'] not in unique:
            unique[row['sha256']] = {**row, 'paths': [str(path)]}
        else:
            unique[row['sha256']]['paths'].append(str(path))
    _require(len(unique) == expected_count,
             f'expected {expected_count} distinct crate LLVM payloads, got {len(unique)}')
    entries = sorted(unique.values(), key=lambda r: r['sha256'])
    identity = [[r['sha256'], r['bytes']] for r in entries]
    return {'count': len(entries), 'bytes': sum(row['bytes'] for row in entries),
            'sha256': hashlib.sha256(json.dumps(identity, separators=(',', ':')).encode()).hexdigest(),
            'files': entries}


def run_cold_build_native_mlf(benchmark: Any, repo_root: Path, head_sha: str,
                              frozen_root: Path, workload: dict[str, Any],
                              crate_rows: list[dict[str, Any]], native_setup: dict[str, Any],
                              cold_dir: Path, config: dict[str, Any],
                              pin_cpu: int | None) -> dict[str, Any]:
    """Run current native tools on exactly the frozen source, with empty target caches."""
    cfg = config['native']
    _require(cfg['endpoint'] == ENDPOINT and pin_cpu is not None,
             'Native split endpoint requires an explicit CPU')
    _require(native_setup['source_commit'] == head_sha
             and native_setup['identity'] == NATIVE_IDENTITY,
             'Native producer has a different source/implementation identity')
    _verify_pins(benchmark, native_setup['input_sha256'])
    benchmark.verify_cold_directory_clean(cold_dir, 'cold-c-head-native-mlf')
    full_compiler = repo_root / 'tools/performance/full-compiler'
    if str(full_compiler) not in sys.path:
        sys.path.insert(0, str(full_compiler))
    split_workload = benchmark.load_module(full_compiler / 'split_workload.py', 'frozen_native_projection')
    split_run = benchmark.load_module(full_compiler / 'split_run.py', 'frozen_native_split')
    fused_plan = benchmark.load_module(full_compiler / 'fused_plan.py', 'frozen_native_crates')
    rows, manifests = split_workload.partition(frozen_root, workload)
    _require(rows == crate_rows, 'Native and hosted lanes selected different frozen crates')
    tree_hash = benchmark.compute_workload_tree_sha256(frozen_root, workload, manifests)
    _require(tree_hash == config['frozen_source']['workload_tree_sha256'],
             'Native projection input differs from the pinned frozen source')
    projection = cold_dir / 'source'
    identity = split_workload.project(frozen_root, projection, workload, rows, manifests)
    split_workload.source_roots(projection, identity['modules'])
    projection_pins = {str(p): benchmark.sha256_file(p) for p in projection.rglob('*') if p.is_file()}
    cache = benchmark.ensure_cold_directory(cold_dir / 'cache', 'native-target-cache')
    products = benchmark.ensure_cold_directory(cold_dir / 'products', 'native-target-products')
    tools = native_setup['tools']
    compiler, manager, runner = (Path(tools[name]['path']) for name in ('emlf', 'mlfpkg', 'runner'))
    env = _native_env(benchmark, native_setup['gc_prefix'], stats=True,
                      divisor=int(cfg['gc_free_space_divisor']), runner=str(runner))
    command = [manager, '--manifest', projection / 'mlf-package.json', '--compiler', compiler,
               '--runtime', native_setup['runtime'], '--clang', native_setup['clang'],
               '--gc-prefix', native_setup['gc_prefix'], '--locked', '--jobs', '1',
               '--timeout', str(cfg['wall_limit_seconds']), '--cache-dir', cache,
               '--build-dir', products, 'build', '--target', 'emlf',
               '--crate-layout', 'multi', '--schedule', 'split', '--link-mode', 'native']
    measured = _run(benchmark, 'native-cold-build', command, cwd=projection, log_dir=cold_dir,
                    env=env, cfg=cfg, pin_cpu=pin_cpu)
    report_path = products / 'build-report.json'
    report = benchmark.load_json_unique(report_path)
    _require(report.get('complete') is True and report.get('cache_directory') == str(cache),
             'Native cold build lacks a complete report for the empty target cache')
    chain = report['toolchain']
    _require(chain['implementation-identity'] == NATIVE_IDENTITY,
             'Native cold build used a hosted producer')
    for name, path in (('compiler', compiler), ('manager', manager), ('clang', Path(native_setup['clang']))):
        _require(chain[name]['path'] == str(path) and chain[name]['sha256'] == benchmark.sha256_file(path),
                 'Native cold build used a different ' + name)
    evidence = split_run.report_evidence(report, ['emlf'], 'cold', tools['runner']['sha256'], 'native')
    # The package report contains compact query summaries. Read full immutable
    # query reports and independently inspect interfaces for exact module coverage.
    expected = {r['id'].replace('/target-e-emlf', '/target-emlf'): r for r in rows}
    actual = report['crates']
    _require(len(actual) == len(expected) and {r['crate'] for r in actual} == set(expected),
             'Native cold build did not cover the exact frozen crate inventory')
    summaries = []
    for row in actual:
        crate = {**expected[row['crate']], 'id': row['crate']}
        inspect = subprocess.run([native_setup['hosted_compiler'], '--show-crate', row['metadata']],
                                 cwd=cold_dir, env=benchmark.benchmark_env(),
                                 capture_output=True, text=True, check=True, timeout=120)
        queries = benchmark.load_json_unique(Path(row['query_report']))
        groups = fused_plan.checked_crate(crate, queries, inspect.stdout,
                                          executable=row['crate'].endswith('/target-emlf'))
        summaries.append({'id': row['crate'], 'modules': len(crate['modules']),
                          'fresh_groups': len(groups), 'reused_groups': queries['reused_groups']})
    binary = products / 'bin/emlf'
    publications = report['pending-publications']
    _require(len(publications) == 1 and publications[0]['name'] == 'emlf'
             and publications[0]['files']['program'] == benchmark.sha256_file(binary),
             'Native published emlf differs from the admitted artifact')
    artifacts = {'emlf': _file(benchmark, binary), 'llvm': _llvm_inventory(benchmark, cache, len(rows))}
    gc = collect_gc_stats(benchmark, report, products, Path(measured['stderr']), compiler)
    cli = benchmark.check_cli_contract(binary, NATIVE_IDENTITY, cold_dir)
    _verify_pins(benchmark, native_setup['input_sha256'])
    _verify_pins(benchmark, projection_pins)
    _require(benchmark.compute_workload_tree_sha256(frozen_root, workload, manifests) == tree_hash,
             'Frozen source changed during Native measurement')
    return {
        'label': 'cold-c-head', 'commit_sha': head_sha, 'passed': True,
        'endpoint': ENDPOINT, 'schedule': 'split', 'crate_layout': 'multi', 'link_mode': 'native',
        'cold_dir': str(cold_dir), 'cpu_pinned': pin_cpu, 'jobs': 1,
        'crate_count': len(rows), 'crates': summaries, 'module_count': workload['module_count'],
        'fresh_groups': evidence['queries']['inferred_groups'],
        'reused_groups': evidence['queries']['reused_groups'], 'cache_hits': evidence['cache_hits'],
        'wall_seconds': measured['wall_seconds'], 'user_seconds': measured['user_seconds'],
        'system_seconds': measured['system_seconds'], 'cpu_seconds': measured['cpu_seconds'],
        'peak_rss_bytes': measured['max_rss_bytes'], 'rss_method': 'kernel wait4 ru_maxrss',
        'sampled_process_tree_peak_rss_bytes': measured['sampled_process_tree_peak_rss_bytes'],
        'sampled_rss_note': 'Diagnostic/watchdog only; sums can double-count fork-shared pages.',
        'stack_rlimit_bytes': list(resource.getrlimit(resource.RLIMIT_STACK)),
        'gc_environment': {k: env[k] for k in ('GC_PRINT_STATS', 'GC_FREE_SPACE_DIVISOR', 'GC_MARKERS')},
        'gc': gc, 'artifacts': artifacts, 'cli_checks': cli, 'stages': [measured],
        'build_report': _file(benchmark, report_path),
        'workload': _file(benchmark, projection / 'workload.json'),
        'package_evidence': evidence,
    }
