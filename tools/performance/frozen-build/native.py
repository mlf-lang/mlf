"""Native producer preparation and both frozen production split cold-build lanes.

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
import tomllib
from typing import Any

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / 'shared'))
import manifest_toml

NATIVE_IDENTITY = 'MLF/shared-haskell-v1 native-MLF'
HOSTED_IDENTITY = 'MLF/shared-haskell-v1 GHC'
ENDPOINT = 'production-split-native-v1'
HOSTED_ENDPOINT = 'production-split-hosted-v1'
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


def _native_env(benchmark: Any, *, stats: bool,
                divisor: int, runner: str | None = None) -> dict[str, str]:
    env = benchmark.benchmark_env()
    # A caller's collector/diagnostic tuning must not silently change this lane.
    for key in list(env):
        if key.startswith(('GC_', 'MLF_NURSERY')) or key in (
                'MLF_QUERY_PROFILE', 'MLF_NATIVE_GC_DIR', 'MLF_OLDGEN',
                'MLF_OLD_GC_CAP_MB', 'MLF_GC_STATS', 'MLF_GC_VERIFY', 'MLF_GC_PREFIX'):
            del env[key]
    env.update(GC_FREE_SPACE_DIVISOR=str(divisor), GC_MARKERS='1')
    if stats:
        env['GC_PRINT_STATS'] = '1'
    if runner:
        env['MLF_BUILD_RUNNER'] = runner
    else:
        env.pop('MLF_BUILD_RUNNER', None)
    return env


def _run(benchmark: Any, name: str, argv: list[Any], *, cwd: Path,
         log_dir: Path, env: dict[str, str], cfg: dict[str, Any],
         pin_cpu: int | None, setup: bool = False) -> dict[str, Any]:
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


def _verify_pins(benchmark: Any, pins: dict[str, str]) -> None:
    for name, expected in pins.items():
        _require(benchmark.sha256_file(Path(name)) == expected,
                 'Benchmark input changed: ' + name)


def seed_library_manifests(benchmark: Any, repo_root: Path,
                           targets: tuple[str, ...] = ('emlf', 'mlfpkg')) -> tuple[int, list[Path]]:
    """Derive the two-tool seed's shared library closure from repo_root/mlf.toml."""
    root = repo_root.resolve(strict=True)
    root_manifest = (root / 'mlf.toml').resolve(strict=True)
    _require(root_manifest.is_relative_to(root), 'Root manifest escapes repository root')
    data = tomllib.loads(root_manifest.read_text(encoding='utf-8'))
    declared = data.get('dependencies')
    executables = data.get('executables')
    _require(isinstance(declared, dict) and isinstance(executables, dict),
             'Invalid root mlf.toml schema for seed library closure')
    manifests: list[Path] = [root_manifest]
    seen: dict[Path, str] = {}
    stack: list[tuple[str, Path]] = []

    def enqueue(owner_dir: Path, dep_name: str, entry: Any) -> None:
        _require(isinstance(dep_name, str) and bool(dep_name)
                 and isinstance(entry, dict) and isinstance(entry.get('path'), str)
                 and not Path(entry['path']).is_absolute(),
                 f'Invalid seed dependency declaration: {dep_name!r}')
        dep_manifest = (owner_dir / entry['path'] / 'mlf.toml').resolve(strict=True)
        _require(dep_manifest.is_relative_to(root),
                 f'Seed dependency manifest escapes repository root: {dep_name}')
        if dep_manifest in seen:
            _require(seen[dep_manifest] == dep_name,
                     f'Conflicting seed dependency aliases for {dep_manifest}')
            return
        seen[dep_manifest] = dep_name
        stack.append((dep_name, dep_manifest))

    for target in targets:
        exe = executables.get(target)
        _require(isinstance(exe, dict) and isinstance(exe.get('dependencies'), list),
                 f'Missing executable dependency list for seed target: {target}')
        for dep_name in exe['dependencies']:
            _require(dep_name in declared, f'Undeclared seed dependency {dep_name!r} for {target}')
            enqueue(root, dep_name, declared[dep_name])

    while stack:
        dep_name, dep_manifest = stack.pop()
        manifests.append(dep_manifest)
        dep_data = tomllib.loads(dep_manifest.read_text(encoding='utf-8'))
        _require(dep_data.get('name') == dep_name and isinstance(dep_data.get('library'), dict),
                 f'Seed dependency {dep_name!r} is not a valid library manifest: {dep_manifest}')
        subdeps = dep_data.get('dependencies', {})
        _require(isinstance(subdeps, dict),
                 f'Invalid dependencies map in seed library {dep_name!r}: {dep_manifest}')
        for sub_name, sub_entry in subdeps.items():
            enqueue(dep_manifest.parent, sub_name, sub_entry)

    _require(bool(seen), 'Seed dependency closure must include at least one shared library')
    return len(seen), sorted(manifests)


def prepare_native_producer(benchmark: Any, repo_root: Path, producer: Path,
                            setup_dir: Path, clang: Path, config: dict[str, Any],
                            pin_cpu: int | None, *, ncg=None, seed_ncg=None,
                            seed_backend=None, output_backend=None) -> dict[str, Any]:
    """Build authenticated current-commit native emlf/mlfpkg before any timing."""
    cfg = config['native']
    audit = benchmark.arm64
    seed_backend = audit.backend_name(seed_backend, seed_ncg)
    output_backend = audit.backend_name(output_backend, ncg)
    _require(cfg['endpoint'] == ENDPOINT, 'unsupported Native benchmark endpoint')
    _require(benchmark.supported_native_cpu(pin_cpu),
             'Native benchmark requires Linux CPU affinity or Apple Silicon')
    setup_dir = benchmark.ensure_cold_directory(setup_dir, 'native-producer-setup')
    head = benchmark.git_output(repo_root, 'rev-parse', 'HEAD^{commit}')
    runtime_inputs = [p for p in (repo_root / 'runtime').iterdir()
                      if p.is_file() and p.suffix in ('.c', '.h')]
    runtime_sha = benchmark.runtime_tree_sha256(repo_root / 'runtime')
    inputs = [producer / 'receipt.json', producer / 'bin/emlf', producer / 'bin/mlfpkg',
              clang, repo_root / 'tools/shared/build_native_seed.py', *runtime_inputs]
    verifier = repo_root / 'tools/shared/arm64_audit.py'
    if verifier.is_file():
        inputs.append(verifier)
    seed_libs, seed_manifests = seed_library_manifests(benchmark, repo_root)
    inputs.extend(seed_manifests)
    pins = {str(p.resolve()): benchmark.sha256_file(p) for p in inputs}
    for selected in (ncg, seed_ncg):
        if selected:
            pins[selected['path']] = selected['sha256']
    _verify_pins(benchmark, pins)
    seed = setup_dir / 'seed'
    env = _native_env(benchmark, stats=False,
                      divisor=int(cfg['gc_free_space_divisor']))
    env['CC'] = str(clang)
    record = _run(
        benchmark, 'native-producer-build',
        [sys.executable, '-B', repo_root / 'tools/shared/build_native_seed.py', seed,
         '--ghc-build-dir', producer, *(['--ncg', seed_ncg['path']] if seed_ncg else []),
         *(['--backend=mlf-ncg'] if seed_backend == audit.DIRECT else [])], cwd=repo_root, log_dir=setup_dir,
        env=env, cfg=cfg, pin_cpu=pin_cpu, setup=True)
    receipt_path = seed / 'bootstrap.json'
    receipt = benchmark.load_json_unique(receipt_path)
    _require(receipt.get('complete') is True and receipt.get('source') == head
             and audit.backend_name(receipt.get('backend'), receipt.get('ncg')) == seed_backend
             and receipt.get('route') == 'ghc-to-native' and receipt.get('ncg') == seed_ncg,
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
    stage1_report = benchmark.load_json_unique(Path(stage1['report']['path']))
    scheduler = stage1_report.get('scheduler')
    _require(isinstance(scheduler, list) and bool(scheduler),
             'Native seed report lacks scheduler library inventory')
    scheduled_libs = sum(j.get('kind') == 'library' for s in scheduler for j in s.get('jobs', []))
    _require(scheduled_libs == seed_libs,
             f'Native seed scheduler library count mismatch: {scheduled_libs} != {seed_libs}')
    seed_actions = None
    if seed_backend == audit.DIRECT:
        target = benchmark.direct_ncg_target()
        _require(target is not None, 'mlf-ncg seed requires a supported direct target')
        seed_actions = audit.pack_trace(
            stage1_report, str(producer / 'bin/emlf'),
            str(clang), str(repo_root / 'runtime/mlf_runtime.c'),
            libraries=seed_libs, programs=2, target=target)
        _require(seed_actions == receipt['object_trace'], 'Native seed object trace mismatch')
    else:
        _verify_pins(benchmark, pins)
        seed_actions = benchmark.matrix.object_actions(
            stage1_report, seed_ncg, str(clang), 2, libraries=seed_libs)
    result = {
        'ncg': ncg, 'seed_ncg': seed_ncg, 'seed_object_actions': seed_actions,
        'seed_library_count': seed_libs,
        'seed_backend': seed_backend, 'output_backend': output_backend,
        'source_commit': head, 'identity': NATIVE_IDENTITY, 'tools': tools, 'endpoint': ENDPOINT,
        'bootstrap_receipt': _file(benchmark, receipt_path),
        'hosted_compiler': str((producer / 'bin/emlf').resolve()),
        'clang': str(clang), 'runtime': str((repo_root / 'runtime/mlf_runtime.c').resolve()),
        'runtime_sha256': runtime_sha,
        'setup_wall_seconds': record['wall_seconds'], 'setup_measurement': record,
        'cpu_pinned': pin_cpu, 'stack_rlimit_bytes': list(resource.getrlimit(resource.RLIMIT_STACK)),
        'gc_environment': {'GC_FREE_SPACE_DIVISOR': env['GC_FREE_SPACE_DIVISOR'],
                           'GC_MARKERS': env['GC_MARKERS']},
        'input_sha256': pins,
    }
    benchmark.save_json_atomic(setup_dir / 'native-producer.json', result)
    return result


def prepare_hosted_split(benchmark: Any, repo_root: Path, producer: Path,
                         setup: dict[str, Any], native_setup: dict[str, Any],
                         head_sha: str) -> dict[str, Any]:
    """Reuse the authenticated scheduler, runtime and GC prefix from this revision's seed."""
    _require(native_setup['source_commit'] == head_sha and native_setup['identity'] == NATIVE_IDENTITY
             and native_setup['hosted_compiler'] == str((producer / 'bin/emlf').resolve())
             and native_setup['runtime'] == str((repo_root / 'runtime/mlf_runtime.c').resolve())
             and native_setup['clang'] == setup['clang'],
             'Hosted split setup does not match the selected producer revision')
    # The direct plan uses this exact relink. Supplying GHCRTS to the package
    # manager would cause all subprocesses to write the same RTS stats file.
    compiler = _file(benchmark, Path(setup['emlf_rts']))
    manager = _file(benchmark, producer / 'bin/mlfpkg')
    pins = native_setup['input_sha256']
    _require(compiler['sha256'] == setup['emlf_rts_sha256']
             and manager['sha256'] == pins[manager['path']],
             'Hosted split producer differs from the authenticated tools')
    return {
        'source_commit': head_sha, 'identity': HOSTED_IDENTITY, 'endpoint': HOSTED_ENDPOINT,
        'cpu_pinned': native_setup['cpu_pinned'], 'ncg': native_setup.get('ncg'),
        'output_backend': native_setup.get('output_backend'),
        'tools': {'emlf': compiler, 'mlfpkg': manager, 'runner': native_setup['tools']['runner']},
        'hosted_compiler': native_setup['hosted_compiler'], 'clang': native_setup['clang'],
        'runtime': native_setup['runtime'],
        'runtime_sha256': native_setup['runtime_sha256'],
        'input_sha256': {**pins, compiler['path']: compiler['sha256']},
    }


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
    # Both precise old-gen and BDWGC emit one completion and one world-stop
    # timing per marking record. Reject partial streams after interruptions.
    _require(len(complete) == len(allocations) == len(stopped),
             'incomplete GC collection timing stream')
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


def _verify_split_tools(report: dict[str, Any], setup: dict[str, Any]) -> None:
    """Bind reported compiler, manager, runtime and actual commands to the chosen lane."""
    chain = report['toolchain']
    tools = setup['tools']
    pins = setup['input_sha256']
    runtime = setup['runtime']
    _require(chain['implementation-identity'] == setup['identity'],
             'Split cold build used a different producer identity')
    _require(chain['runtime-path'] == runtime and chain['runtime'][runtime] == pins[runtime],
             'Split cold build used a different runtime')
    compiler = tools['emlf']['path']
    for name, path in (('compiler', compiler), ('manager', tools['mlfpkg']['path']),
                       ('clang', setup['clang'])):
        _require(chain[name]['path'] == path and chain[name]['sha256'] == pins[path],
                 'Split cold build used a different ' + name)
    commands = [row['argv'] for row in report['commands']]
    ncg = setup.get('ncg')
    _require((chain.get('backend') == 'mlf-ncg') == (setup.get('output_backend') == 'mlf-ncg'),
             'Split build selected a different object backend')
    _require(chain.get('ncg') == ncg, 'Split build has a different IR compiler')
    if ncg:
        _require(pins[ncg['path']] == ncg['sha256'], 'Split IR compiler digest mismatch')
        calls = [argv for argv in commands if any(arg.endswith('.ll') for arg in argv) and '-o' in argv
                 and argv[-1].endswith('.o')]
        _require(calls and all(len(argv) == 4 and argv[0] == ncg['path'] and argv[2] == '-o'
                               for argv in calls), 'Split IR compiler missing or mixed with Clang')
    compilers = {argv[0] for argv in commands if argv[1:3] == ['build', '--emit']}
    _require(compilers == {compiler}, 'Split build command used a different or missing compiler')
    links = [argv for argv in commands if argv and argv[0] == setup['clang']
             and '-c' not in argv and '-o' in argv and '-O2' in argv]
    _require(any(any(arg.endswith('/program.o') for arg in argv) and
                 any(arg.endswith('/runtime.o') for arg in argv) for argv in links),
             'Split cold build lacks the final Clang -O2 link')


def derive_split_projection(bench, frozen_root: Path, projection: Path, expected: dict) -> dict:
    """Change one field on a verified benchmark copy, never on frozen source."""
    root = projection / 'mlf.toml'
    source = frozen_root / 'mlf-package.json'
    _require(not projection.resolve().is_relative_to(frozen_root.resolve())
             and not root.is_symlink() and root.stat().st_nlink == 1 and not root.samefile(source),
             'Split projection must be a private benchmark copy')
    original = bench.sha256_file(root)
    data = tomllib.loads(root.read_text(encoding='utf-8'))
    data['executables']['emlf']['profile'] = 'compact-gc'
    encoded = manifest_toml.encode_checked(data)
    digest = hashlib.sha256(encoded).hexdigest()
    # Pin both sides of the derivation, all projected package files, and
    # the ordered crate/module inventory. Unknown input is not normalized.
    files = sorted((path.relative_to(projection).as_posix(),
                    digest if path == root else bench.sha256_file(path))
                   for path in projection.rglob('mlf.toml'))
    receipt = {
        'schema': 'frozen-split-projection-v3', 'profile': 'compact-gc',
        'source_manifest_sha256': bench.sha256_file(source),
        'unmodified_manifest_sha256': original,
        'manifest_sha256': digest,
        'manifests_sha256': hashlib.sha256(json.dumps(files, separators=(',', ':')).encode()).hexdigest(),
        'workload_sha256': bench.sha256_file(projection / 'workload.json'),
    }
    _require(receipt == expected, 'Frozen split projection differs from the pinned derivation')
    root.write_bytes(encoded)
    _require(bench.sha256_file(root) == digest, 'Derived split manifest changed')
    return receipt


def _project_split(benchmark, repo_root, frozen_root, workload, crate_rows, cold_dir, config):
    full_compiler = repo_root / 'tools/performance/full-compiler'
    if str(full_compiler) not in sys.path:
        sys.path.insert(0, str(full_compiler))
    split_workload = benchmark.load_module(full_compiler / 'split_workload.py', 'frozen_native_projection')
    rows, manifests = split_workload.partition(frozen_root, workload)
    _require(rows == crate_rows, 'Split and direct lanes selected different frozen crates')
    tree_hash = benchmark.compute_workload_tree_sha256(frozen_root, workload, manifests)
    _require(tree_hash == config['frozen_source']['workload_tree_sha256'],
             'Split projection input differs from the pinned frozen source')
    projection = cold_dir / 'source'
    identity = split_workload.project(frozen_root, projection, workload, rows, manifests)
    split_workload.source_roots(projection, identity['modules'])
    derivation = derive_split_projection(benchmark, frozen_root, projection, config['split_projection'])
    projection_pins = {str(p): benchmark.sha256_file(p) for p in projection.rglob('*') if p.is_file()}

    def verify_inputs():
        _verify_pins(benchmark, projection_pins)
        _require(benchmark.compute_workload_tree_sha256(frozen_root, workload, manifests) == tree_hash,
                 'Frozen source changed during split measurement')

    return projection, derivation, verify_inputs


def verify_split_plan(plan, crate_rows, projection):
    """Compare all libraries AND the separate executable crate, not just plan.modules."""
    expected = [{
        'crate': row['id'].replace('/target-e-emlf', '/target-emlf'),
        'dependencies': row['dependencies'], 'modules': sorted(row['modules']),
        'entry': 'MLF.Entry.Emlf' if row['id'].endswith('/target-e-emlf') else '',
    } for row in crate_rows]
    _require(plan['crates'] == expected, 'Frozen split plan changed the crate graph or module inventory')
    options = plan['build_plan']['options']
    _require(options['locked'] is True and options['crate-layout'] == 'multi'
             and options['schedule'] == 'split' and options['link-mode'] == 'native',
             'Frozen split plan changed the requested route')
    roots = [p['manifest'] for p in plan['packages'] if p['path'] == '.']
    _require(roots == [projection['manifest_sha256']], 'Frozen split plan used a different root manifest')


def check_split_plan(bench, repo_root, frozen_root, workload, crate_rows, directory,
                     producer, receipt, config, pin_cpu):
    """Exercise the current package reader after the direct gate, without timing a build."""
    projection, derived, verify_inputs = _project_split(
        bench, repo_root, frozen_root, workload, crate_rows, directory, config)
    manager = producer / 'bin/mlfpkg'
    digest = receipt['outputs']['mlfpkg']['sha256']
    _verify_pins(bench, {str(manager): digest})
    command = [manager, '--manifest', projection / 'mlf.toml', '--locked', '--jobs', '1',
               '--crate-layout', 'multi', '--schedule', 'split', '--link-mode', 'native', 'plan']
    cfg = {**config['gate'], 'wall_limit_seconds': 60,
           'process_tree_rss_limit_mib': 768, 'address_space_limit_mib': 1024}
    run = _run(bench, 'frozen-split-plan', command, cwd=projection, log_dir=directory,
               env=bench.benchmark_env(), cfg=cfg, pin_cpu=pin_cpu)
    _verify_pins(bench, {str(manager): digest})
    verify_inputs()
    plan = bench.load_json_unique(Path(run['stdout']))
    verify_split_plan(plan, crate_rows, derived)
    return {'split_projection': derived, 'manager_sha256': digest,
            'plan_sha256': bench.sha256_file(Path(run['stdout'])),
            'crate_count': len(plan['crates']), 'module_count': sum(len(c['modules']) for c in plan['crates'])}


def run_cold_build_split_mlf(benchmark: Any, repo_root: Path, head_sha: str,
                              frozen_root: Path, workload: dict[str, Any],
                              crate_rows: list[dict[str, Any]], split_setup: dict[str, Any],
                              cold_dir: Path, config: dict[str, Any],
                              pin_cpu: int | None, label: str | None = None) -> dict[str, Any]:
    """Run the normal split DAG and native link using the selected producer."""
    endpoint = split_setup.get('endpoint', ENDPOINT)
    hosted = endpoint == HOSTED_ENDPOINT
    _require(endpoint in (ENDPOINT, HOSTED_ENDPOINT) and config['native']['endpoint'] == ENDPOINT
             and (pin_cpu is not None or benchmark.darwin_arm64())
             and split_setup['cpu_pinned'] == pin_cpu,
             'Split endpoint requires a supported route and the same CPU policy')
    _require(split_setup['source_commit'] == head_sha
             and split_setup['identity'] == (HOSTED_IDENTITY if hosted else NATIVE_IDENTITY),
             'Split producer has a different source/implementation identity')
    cfg = config['native']
    if hosted:
        cfg = {**config['gate'], 'wall_limit_seconds': config['gate']['wall_limit_seconds_per_leg']}
    label = label or ('cold-d-head' if hosted else 'cold-c-head')
    _verify_pins(benchmark, split_setup['input_sha256'])
    benchmark.verify_cold_directory_clean(cold_dir, label)
    projection, derivation, verify_inputs = _project_split(
        benchmark, repo_root, frozen_root, workload, crate_rows, cold_dir, config)
    fused_plan = benchmark.load_module(repo_root / 'tools/performance/full-compiler/fused_plan.py',
                                       'frozen_native_crates')
    cache = benchmark.ensure_cold_directory(cold_dir / 'cache', label + '-cache')
    products = benchmark.ensure_cold_directory(cold_dir / 'products', label + '-products')
    tools = split_setup['tools']
    compiler, manager, runner = (Path(tools[name]['path']) for name in ('emlf', 'mlfpkg', 'runner'))
    env = _native_env(benchmark, stats=not hosted,
                      divisor=int(config['native']['gc_free_space_divisor']), runner=str(runner))
    backend = benchmark.arm64.backend_name(split_setup.get('output_backend'), split_setup.get('ncg'))
    direct = backend == benchmark.arm64.DIRECT
    command = [manager, '--manifest', projection / 'mlf.toml', '--compiler', compiler,
               '--runtime', split_setup['runtime'], '--clang', split_setup['clang'],
               *(['--ncg', split_setup['ncg']['path']] if split_setup.get('ncg') else []),
               *(['--backend=mlf-ncg'] if direct else []),
               '--locked', '--jobs', '1',
               '--timeout', str(cfg['wall_limit_seconds']), '--cache-dir', cache,
               '--build-dir', products, 'build', '--target', 'emlf',
               '--crate-layout', 'multi', '--schedule', 'split', '--link-mode', 'native']
    name = 'hosted-cold-build' if hosted else 'native-cold-build'
    measured = _run(benchmark, name, command, cwd=projection, log_dir=cold_dir,
                    env=env, cfg=cfg, pin_cpu=pin_cpu)
    report_path = products / 'build-report.json'
    report = benchmark.load_json_unique(report_path)
    _require(report.get('complete') is True and report.get('cache_directory') == str(cache),
             'Split cold build lacks a complete report for the empty target cache')
    _verify_split_tools(report, split_setup)
    if direct:
        target = benchmark.direct_ncg_target()
        _require(target is not None, 'mlf-ncg split build requires a supported direct target')
        actions = benchmark.arm64.pack_trace(report, str(compiler), split_setup['clang'],
                                             split_setup['runtime'], libraries=len(crate_rows)-1, programs=1,
                                             target=target)
    else:
        actions = benchmark.matrix.object_actions(
            report, split_setup.get('ncg'), split_setup['clang'], 1,
            libraries=len(crate_rows) - 1)
    evidence = benchmark.split_run.report_evidence(
        report, ['emlf'], 'cold', tools['runner']['sha256'], 'native',
        wall_seconds=measured['wall_seconds'], cpu_seconds=measured['cpu_seconds'])
    _require(report['scheduler'] and evidence['scheduler_tasks'],
             'Split cold build lacks scheduler provenance or action costs')
    # The package report contains compact query summaries. Read full immutable
    # query reports and independently inspect interfaces for exact module coverage.
    expected = {r['id'].replace('/target-e-emlf', '/target-emlf'): r for r in crate_rows}
    actual = report['crates']
    _require(len(actual) == len(expected) and {r['crate'] for r in actual} == set(expected),
             'Split cold build did not cover the exact frozen crate inventory')
    summaries = []
    for row in actual:
        crate = {**expected[row['crate']], 'id': row['crate']}
        inspect = subprocess.run([split_setup['hosted_compiler'], '--show-crate', row['metadata']],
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
             'Split published emlf differs from the admitted artifact')
    artifacts = {'emlf': _file(benchmark, binary)}
    if direct:
        files = [_file(benchmark, Path(row['object']['path'])) for row in actions['units']]
        artifacts['objects'] = benchmark.arm64.object_summary(files, actions['units'])
    else:
        artifacts['llvm'] = _llvm_inventory(benchmark, cache, len(crate_rows))
    gc = {} if hosted else {
        'gc_environment': {k: env[k] for k in ('GC_PRINT_STATS', 'GC_FREE_SPACE_DIVISOR', 'GC_MARKERS')},
        'gc': collect_gc_stats(benchmark, report, products, Path(measured['stderr']), compiler),
    }
    cli = benchmark.check_cli_contract(binary, NATIVE_IDENTITY, cold_dir)
    _verify_pins(benchmark, split_setup['input_sha256'])
    verify_inputs()
    return {
        'label': label, 'commit_sha': head_sha, 'passed': True,
        'ncg': split_setup.get('ncg'), 'object_actions': actions,
        'output_backend': backend, 'producer_path': str(compiler),
        'endpoint': endpoint, 'schedule': 'split', 'crate_layout': 'multi', 'link_mode': 'native',
        'producer_sha256': tools['emlf']['sha256'], 'manager_sha256': tools['mlfpkg']['sha256'],
        'runtime_sha256': split_setup['runtime_sha256'],
        'cold_dir': str(cold_dir), 'cpu_pinned': pin_cpu, 'jobs': 1,
        'crate_count': len(crate_rows), 'crates': summaries, 'module_count': workload['module_count'],
        'fresh_groups': evidence['queries']['inferred_groups'],
        'reused_groups': evidence['queries']['reused_groups'], 'cache_hits': evidence['cache_hits'],
        'wall_seconds': measured['wall_seconds'], 'user_seconds': measured['user_seconds'],
        'system_seconds': measured['system_seconds'], 'cpu_seconds': measured['cpu_seconds'],
        'peak_rss_bytes': measured['max_rss_bytes'], 'rss_method': 'kernel wait4 ru_maxrss',
        'sampled_process_tree_peak_rss_bytes': measured['sampled_process_tree_peak_rss_bytes'],
        'sampled_rss_note': 'Diagnostic/watchdog only; sums can double-count fork-shared pages.',
        'stack_rlimit_bytes': list(resource.getrlimit(resource.RLIMIT_STACK)),
        **gc, 'artifacts': artifacts, 'cli_checks': cli, 'stages': [measured],
        'build_report': _file(benchmark, report_path),
        'workload': _file(benchmark, projection / 'workload.json'),
        'split_projection': derivation,
        'package_evidence': evidence,
    }
