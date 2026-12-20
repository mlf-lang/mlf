#!/usr/bin/env python3
"""Exercise the public plan/build contract with a real compiler, manager and linker."""
import argparse
import hashlib
import itertools
import json
import os
from pathlib import Path
import shlex
import shutil
import stat
import subprocess
import sys
import tempfile

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / 'testing'))
import events


def require(condition, message):
    if not condition:
        raise AssertionError(message)


def run(argv, directory, *, success=True, stdin=b'', env=None):
    result = subprocess.run(list(map(str, argv)), cwd=directory, input=stdin, env=env,
                            stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=300)
    if (result.returncode == 0) != success:
        raise AssertionError(f'{argv}: exit {result.returncode}\n'
                             + result.stdout[-1000:].decode(errors='replace') + '\n'
                             + result.stderr[-3000:].decode(errors='replace'))
    return result


def manifest(directory, name, **fields):
    directory.mkdir()
    path = directory / 'mlf-package.json'
    path.write_text(json.dumps(dict(format=1, name=name, version='0.1.0', **fields)))
    return path


def prepare(manager, work, external):
    holder = work / 'library' if external else work / 'package'
    library = {'modules': {'Numbers': 'Numbers.emlf'}}
    targets = {'hello': {'main': 'Main.emlf'}}
    if external:
        manifest(holder, 'numbers-lib', library=library)
        root = manifest(work / 'package', 'example', executables=targets,
                        dependencies={'numbers-lib': {'path': '../library'}})
    else:
        root = manifest(holder, 'example', library=library, executables=targets)
    (holder / 'Numbers.emlf').write_text('module Numbers (answer) where\nanswer n = addInt n 40\n')
    (root.parent / 'Main.emlf').write_text('module Main where\nimport Numbers (answer)\n'
                                           'main = printInt (answer 2)\n')
    common = [manager, '--manifest', root, '--offline']
    run([*common, 'lock'], work)
    plan = work / 'resolved.json'
    plan.write_bytes(run([*common, '--locked', 'plan'], work).stdout)
    require(json.loads(plan.read_bytes()).get('build_plan', {}).get('format') == 'mlf-build-plan-v1',
            'mlfpkg did not emit the versioned build plan')
    return plan


def compile_case(compiler, plan, layout, schedule, link, backend='llvm'):
    case = plan.parent / f'{layout}-{schedule}-{link}'
    case.mkdir()
    executable = case / 'hello'
    build = case / 'work'
    report = case / 'report.json'
    strategy = {'crate-layout': layout, 'schedule': schedule, 'link-mode': link}
    backend_args = [] if backend == 'llvm' else [f'--backend={backend}']
    argv = [compiler, 'build', *backend_args, '--plan', plan, '--target', 'hello',
            '--build-dir', build, '--cache-dir', case / 'cache',
            '--build-report', report, '-o', executable]
    for key, value in strategy.items():
        argv.extend(['--' + key, value])
    run(argv, case)
    program = run([executable], case)
    require((program.stdout, program.stderr) == (b'42\n', b''), f'{case}: incorrect native result')
    observed = json.loads(report.read_bytes())
    require(observed['complete'] and observed['strategy'] == strategy, f'{case}: strategy report')
    require(observed['target'] == 'hello' and Path(observed['output']) == executable,
            f'{case}: report names a different target/output')
    artifact = Path(observed['artifact'])
    require((artifact / 'unit.mlfci').is_file() and (artifact / 'unit.mlfco').is_file(),
            f'{case}: missing root checked artifacts')
    if layout == 'single':
        if backend == 'mlf-ncg':
            subprocess_stages = [row['argv'][1:4] for row in observed.get('commands', [])
                                 if 'argv' in row and not row.get('in_session')]
            in_session_stages = [row['argv'][1:4] for row in observed.get('commands', [])
                                 if 'argv' in row and row.get('in_session')]
            require((['build', '--emit', 'object'] in subprocess_stages) == (schedule == 'split'),
                    f'{case}: object emission process does not match the selected schedule')
            require((['build', '--emit', 'object'] in in_session_stages) == (schedule == 'fused'),
                    f'{case}: in-session object emission does not match the selected schedule')
            require(['build', '--emit', 'llvm'] not in subprocess_stages + in_session_stages,
                    f'{case}: unexpected LLVM emission process under mlf-ncg')
        else:
            stages = [row['argv'][1:4] for row in observed.get('commands', []) if 'argv' in row]
            require((['build', '--emit', 'checked'] in stages) == (schedule == 'split'),
                    f'{case}: checked artifact process does not match the selected schedule')
            require((['build', '--emit', 'llvm'] in stages) == (schedule == 'split'),
                    f'{case}: llvm emission process does not match the selected schedule')
    if layout == 'multi':
        library = build / 'libraries/numbers-lib/unit.mlfci'
        require(not library.exists(), f'{case}: multi-crate fused must use the shared outer cache, not private build/libraries')
        in_session_cmds = [row for row in observed.get('commands', []) if row.get('in_session')]
        require(bool(in_session_cmds) == (schedule == 'fused'),
                f'{case}: expected in-session unified DAG execution iff schedule == fused')
        require(any(case.rglob('native-plan.json')) == (link == 'native'),
                f'{case}: native dependency plan disagrees with requested link mode')
        if link == 'native':
            native_choices = []
            for path in case.rglob('*report.json'):
                data = json.loads(path.read_bytes())
                native_choices.extend(data.get('dependency_modes', []))
            require(any(row.get('mode') == 'native' and row.get('dependency') == 'numbers-lib/0.1.0/library'
                        for row in native_choices), f'{case}: the reachable native provider was not selected')



def check_rejections(compiler, manager, plans, output):
    # Test-target profiles use the same manifest check as executable profiles.
    target = {'main': 'Main.emlf', 'stdout': '42\n'}
    path = manifest(output / 'profiles', 'profiles', tests={'hello': target})
    (path.parent / 'Main.emlf').write_text('module Main where\nmain = printInt 42\n')
    command = [manager, '--manifest', path, '--offline', 'plan']
    document = json.loads(path.read_bytes())
    for profile in (None, 'compact-gc', 'compiler', 'unknown'):
        if profile is not None:
            document['tests']['hello']['profile'] = profile
            path.write_text(json.dumps(document))
        current = profile in (None, 'compact-gc')
        result = run(command, path.parent, success=current)
        if current:
            require(json.loads(result.stdout)['build_plan']['format'] == 'mlf-build-plan-v1',
                    f'no current test plan for profile {profile!r}')
        else:
            require(result.returncode == 1 and not result.stdout and
                    result.stderr.splitlines() == [b'mlfpkg: invalid runtime profile; expected compact-gc or omit profile'],
                    f'wrong test profile diagnostic for {profile!r}: {result.stderr!r}')

    # Neither spelling selects a build strategy. Reject the field itself,
    # before emitting a plan, including when a producer writes a JSON null.
    for kind in ('executables', 'tests'):
        row = {'main': 'Main.emlf'}
        if kind == 'tests':
            row['stdout'] = '42\n'
        doc = dict(format=1, name='profiles', version='0.1.0', **{kind: {'hello': row}})
        path.write_text(json.dumps(doc))
        current_plan = run(command, path.parent)
        require(json.loads(current_plan.stdout)['build_plan']['format'] == 'mlf-build-plan-v1',
                f'no current plan for {kind}')
        for legacy in ('source', 'separate', None):
            row['link'] = legacy
            path.write_text(json.dumps(doc))
            result = run(command, path.parent, success=False)
            require(result.returncode == 1 and not result.stdout and
                    result.stderr.splitlines() == [b'mlfpkg: target hello: unknown field link'],
                    f'wrong link rejection for {kind} and {legacy!r}: {result.stderr!r}')
        del row['link']
        path.write_text(json.dumps(doc))
        restored = run(command, path.parent)
        require(json.loads(restored.stdout)['build_plan']['format'] == 'mlf-build-plan-v1',
                f'current {kind} plan did not recover after removing link')

    external = plans['multi'].parent
    preserved = output / 'previous-program'
    preserved.write_bytes(b'previous successful output')
    for options in (['--crate-layout', 'single'], ['--schedule', 'invalid'],
                    ['--link-mode', 'invalid'], ['--target', 'missing']):
        selection = [] if '--target' in options else ['--target', 'hello']
        rejected = run([compiler, 'build', '--plan', plans['multi'], *selection, *options, '-o', preserved],
                       output, success=False)
        require(rejected.stderr and preserved.read_bytes() == b'previous successful output',
                f'failed build replaced its output: {options}')
    source = external / 'package/Main.emlf'
    original = source.read_bytes()
    run([compiler, 'build', '--plan', plans['multi'], '-o', source], output, success=False)
    run([compiler, 'build', '--plan', plans['multi'], '--build-report', source, '-o', preserved],
        output, success=False)
    require(source.read_bytes() == original, 'an output replaced a source file')
    invalid_output = output / 'would-be-file'
    run([compiler, 'build', '--plan', plans['multi'], '--build-report', invalid_output / 'receipt.json',
         '-o', invalid_output], output, success=False)
    require(not invalid_output.exists(), 'an overlapping report path created the executable as a directory')
    # A previous successful report cannot qualify a subsequent rejected run.
    prior = external / 'multi-fused-ir'
    executable = prior / 'hello'
    old_sha = hashlib.sha256(executable.read_bytes()).digest()
    forged = external / 'changed-graph.json'
    body = json.loads(plans['multi'].read_bytes())
    body['build_plan']['graph']['packages'][0]['data']['version'] = '9.0.0'
    forged.write_text(json.dumps(body))
    report = prior / 'report.json'
    run([compiler, 'build', '--plan', forged, '--target', 'hello', '--build-report', report,
         '-o', executable], output, success=False)
    require(not json.loads(report.read_bytes())['complete'] and
            hashlib.sha256(executable.read_bytes()).digest() == old_sha,
            'rejected graph left a stale successful report or replaced its previous executable')
    # The frozen plan names inputs whose digest must still match at execution.
    edited = external / 'library' / 'Numbers.emlf'
    prior_source = edited.read_bytes()
    try:
        edited.write_bytes(prior_source.replace(b'40', b'50'))
        run([compiler, 'build', '--plan', plans['multi'], '--target', 'hello', '-o', preserved],
            output, success=False)
    finally:
        edited.write_bytes(prior_source)
    require(preserved.read_bytes() == b'previous successful output', 'stale plan replaced the old executable')


def check_transport_receipts(manager, case, root, bundle, pins):
    # Retain a complete, correctly pinned extraction and change only the asset.
    # Neither the pre-binding receipt nor one for a different asset attests it.
    active = json.loads((bundle / 'files.json').read_bytes())
    require(active['format'] == 2 and active['manifest_sha256'] == pins['sha256'] and
            active['asset_sha256'] == pins['asset_sha256'], 'receipt is not bound to both release pins')
    stale = {'format': 1, 'manifest_sha256': pins['sha256'], 'files': active['files']}
    retired = json.loads((bundle / 'package.mlfr').read_bytes())
    require(retired['format'] == 2 and json.loads(retired['manifest'])['format'] == 1,
            'release transport and manifest formats are distinct')
    retired['format'] = 1
    raw = json.dumps(retired).encode()
    digest = hashlib.sha256(raw).hexdigest()
    copied = bundle.parent / digest
    shutil.copytree(bundle / 'bundle', copied / 'bundle')
    (copied / 'package.mlfr').write_bytes(raw)
    consumer = manifest(case / 'retired', 'consumer', dependencies={'numbers-lib': dict(pins, asset_sha256=digest)},
                        executables={'hello': {'main': 'Main.emlf'}})
    shutil.copyfile(root.parent / 'Main.emlf', consumer.parent / 'Main.emlf')
    for receipt in (stale, active):
        (copied / 'files.json').write_text(json.dumps(receipt))
        result = run([manager, '--offline', '--manifest', consumer, '--cache-dir', bundle.parent.parent, 'plan'],
                     case, success=False)
        require(result.returncode == 1 and not result.stdout and
                result.stderr.splitlines() == [b'mlfpkg: unsupported checked release asset format'],
                f'cached retired asset did not reach the transport check: {result.stderr!r}')

    # A retained format-2 asset can always repair a stale receipt offline.
    stamp = bundle / 'files.json'
    stamp.write_text(json.dumps(stale))
    run([manager, '--offline', '--manifest', root, '--build-dir', case / 'planner', '--locked', 'plan'], case)
    require(json.loads(stamp.read_bytes()) == active, 'offline receipt repair did not preserve the verified bundle')
    # An equivalent JSON encoding distinguishes a true warm hit from re-extraction.
    untouched = stamp.read_bytes() + b'\n'
    stamp.write_bytes(untouched)
    return untouched


def check_offline_release(compiler, manager, plans, output, backend='llvm'):
    backend_args = [] if backend == 'llvm' else [f'--backend={backend}']
    case = output / 'offline-release'
    case.mkdir()
    sources = plans['multi'].parent
    release, asset = case / 'release', case / 'numbers.mlfr'
    run([manager, '--offline', '--compiler', compiler, '--manifest', sources / 'library/mlf-package.json',
         *backend_args, '--build-dir', case / 'producer', 'release', release], case)
    run([manager, 'pack', release, asset], case)
    pins = {'sha256': hashlib.sha256((release / 'release.json').read_bytes()).hexdigest(),
            'asset_sha256': hashlib.sha256(asset.read_bytes()).hexdigest(),
            'github': {'repository': 'fixture/numbers', 'tag': 'v1', 'asset': 'numbers.mlfr'}}
    root = manifest(case / 'consumer', 'consumer', dependencies={'numbers-lib': pins},
                    executables={'hello': {'main': 'Main.emlf'}})
    shutil.copyfile(sources / 'package/Main.emlf', root.parent / 'Main.emlf')
    resolver = case / 'planner/cache'
    bundle = resolver / '.downloads' / pins['asset_sha256']
    bundle.mkdir(parents=True)
    shutil.copyfile(asset, bundle / 'package.mlfr')
    args = [manager, '--offline', '--manifest', root, '--build-dir', case / 'planner']
    run([*args, 'lock'], case)
    untouched = check_transport_receipts(manager, case, root, bundle, pins)
    plan = case / 'release-plan.json'
    plan.write_bytes(run([*args, '--locked', 'plan'], case).stdout)
    require((bundle / 'files.json').read_bytes() == untouched,
            'valid current receipt was rewritten instead of reusing the warm extraction')
    require(json.loads(plan.read_bytes())['build_plan']['resolver-cache'] == str(resolver),
            'plan did not record the effective resolver cache from --build-dir')
    new_cache, program = case / 'compiler-cache', case / 'hello'
    run([compiler, 'build', *backend_args, '--plan', plan, '--target', 'hello', '--cache-dir', new_cache,
         '--build-dir', case / 'execution', '-o', program], case)
    require(run([program], case).stdout == b'42\n', 'offline release output')
    require(not (new_cache / '.downloads').exists(), 'compiler re-resolved the release in its output cache')
    check_lock_snapshot(args, root, plan, remote=True)
    local = sources / 'package/mlf-package.json'
    check_lock_snapshot([manager, '--offline', '--manifest', local], local, plans['multi'], remote=False)


def check_lock_snapshot(args, manifest_path, plan, *, remote):
    work = plan.parent
    lock = manifest_path.parent / 'mlf.lock'
    result = json.loads(plan.read_bytes())
    rows = result['packages']
    require(result['format'] == 1 and len(rows) == 2 and
            sum('source' in row for row in rows) == int(remote), 'unexpected input snapshot')
    expected = {'format': 2, 'packages': [row for row in rows if 'source' in row]}
    require((json.loads(lock.read_bytes()) == expected) if remote else not lock.exists(),
            'initial dependency lock does not match the remote packages')

    # Even the exact live graph, including unchanged remote identities, is not a lock.
    retired = json.dumps({'format': result['format'], 'packages': rows}).encode()
    lock.write_bytes(retired)
    rejected = run([*args, '--locked', 'plan'], work, success=False)
    require(rejected.returncode == 1 and not rejected.stdout and
            rejected.stderr.splitlines() == [b'mlfpkg: mlf.lock is stale; run mlfpkg lock'] and
            lock.read_bytes() == retired, f'retired lock accepted, changed, or misdiagnosed: {rejected.stderr!r}')
    run([*args, 'lock'], work)
    require((json.loads(lock.read_bytes()) == expected) if remote else not lock.exists(),
            'offline lock did not restore the current remote-only resolution')
    renewed = json.loads(run([*args, '--locked', 'plan'], work).stdout)
    require(renewed['format'] == 1 and renewed['packages'] == rows, 'regeneration changed the input snapshot')


def check_unified_dag_fused(compiler, manager, output, backend='llvm'):
    """Verify multi-target shared-library dedup, warm cache reuse, split<->fused parity, and fail-closed controls."""
    backend_args = [] if backend == 'llvm' else [f'--backend={backend}']
    exe = '.exe' if sys.platform == 'win32' else ''
    case = output / 'unified-dag-fused'
    case.mkdir()
    lib_dir = case / 'library'
    pkg_dir = case / 'package'
    manifest(lib_dir, 'shared-lib', library={'modules': {'Shared': 'Shared.emlf'}})
    (lib_dir / 'Shared.emlf').write_text('module Shared (val) where\nval n = addInt n 40\n')
    root = manifest(pkg_dir, 'multi-app',
                    dependencies={'shared-lib': {'path': '../library'}},
                    executables={'one': {'main': 'One.emlf'}, 'two': {'main': 'Two.emlf'}})
    (pkg_dir / 'One.emlf').write_text('module Main where\nimport Shared (val)\nmain = printInt (val 1)\n')
    (pkg_dir / 'Two.emlf').write_text('module Main where\nimport Shared (val)\nmain = printInt (val 2)\n')
    llvm_common = [manager, '--manifest', root, '--compiler', compiler, '--offline', '--jobs', '1']
    common = [*llvm_common, *backend_args]
    run([*llvm_common, 'lock'], case)

    def build_key_map(report):
        builds = report.get('builds', [])
        require(bool(builds), 'build report recorded zero builds')
        primary = {}
        native_libs = {}
        for row in builds:
            target_map = native_libs if row.get('kind') == 'native crate library' else primary
            job_id = row['job_id']
            require(job_id not in target_map, f'duplicate build row for {job_id} ({row.get("kind")})')
            target_map[job_id] = row['key']
        return primary, native_libs

    def sched_job_ids(report):
        jobs = report['scheduler'][0]['jobs']
        require(bool(jobs), 'scheduler recorded zero jobs')
        return [j['id'] for j in jobs]

    cache = case / 'shared-cache'
    # 1. Cold 2-target --schedule fused --link-mode native builds shared-lib ONCE in-session
    b_cold = case / 'build-fused-cold'
    run([*common, '--locked', '--cache-dir', cache, '--build-dir', b_cold,
         'build', '--crate-layout', 'multi', '--schedule', 'fused', '--link-mode', 'native',
         '--target', 'one', '--target', 'two'], case)
    require(run([b_cold / f'bin/one{exe}'], case).stdout == b'41\n', 'unified fused target one output')
    require(run([b_cold / f'bin/two{exe}'], case).stdout == b'42\n', 'unified fused target two output')
    one_bytes = (b_cold / f'bin/one{exe}').read_bytes()
    two_bytes = (b_cold / f'bin/two{exe}').read_bytes()
    rep_cold = json.loads((b_cold / 'build-report.json').read_bytes())
    sched_jobs = rep_cold['scheduler'][0]['jobs']
    lib_jobs = [j for j in sched_jobs if j['kind'] == 'library']
    rt_jobs = [j for j in sched_jobs if j['kind'] == 'runtime']
    require(len(lib_jobs) == 1, f'shared library must appear ONCE in unified DAG, got {len(lib_jobs)}')
    require(len(rt_jobs) == 1, f'shared runtime must appear ONCE in unified DAG, got {len(rt_jobs)}')
    shared_root_ids = [lib_jobs[0]['id'], rt_jobs[0]['id']]
    require(any(c.get('in_session') for c in rep_cold.get('commands', [])),
            'cold unified fused build must execute compile actions in-session')
    cold_job_ids = sched_job_ids(rep_cold)
    expected_build_ids = {j['id'] for j in sched_jobs if backend != 'mlf-ncg' or j['kind'] != 'object'}
    cold_primary, cold_native = build_key_map(rep_cold)
    require(set(cold_primary) == expected_build_ids and set(cold_native) == {lib_jobs[0]['id']},
            f'cold builds keys {set(cold_primary)} != expected {expected_build_ids} or native_libs={cold_native}')
    cold_inv_dir = Path(rep_cold['scheduler'][0]['plan']).parent
    cold_dag_reports = json.loads((cold_inv_dir / 'dag-reports.json').read_bytes())
    require(set(cold_dag_reports) == set(cold_job_ids),
            f'dag-reports.json keys {set(cold_dag_reports)} != {set(cold_job_ids)}')
    for jid in cold_job_ids:
        bound = json.loads((cold_inv_dir / 'jobs' / jid / 'result.json').read_bytes())
        require(bound.get('complete') and bound.get('id') == jid and
                cold_dag_reports[jid] == bound.get('report'),
                f'dag-reports.json diverged from bound result.json.report for {jid}')

    # 2. Warm 2-target --schedule fused hits 100% outer cache (zero compile commands!)
    b_warm = case / 'build-fused-warm'
    run([*common, '--locked', '--cache-dir', cache, '--build-dir', b_warm,
         'build', '--crate-layout', 'multi', '--schedule', 'fused', '--link-mode', 'native',
         '--target', 'one', '--target', 'two'], case)
    rep_warm = json.loads((b_warm / 'build-report.json').read_bytes())
    warm_builds = rep_warm.get('builds', [])
    require(bool(warm_builds) and all(b.get('cached') for b in warm_builds),
            'warm unified fused build must reuse all cached artifacts')
    warm_primary, warm_native = build_key_map(rep_warm)
    expected_warm_native = cold_native if backend == 'mlf-ncg' else {}
    require(sched_job_ids(rep_warm) == cold_job_ids and set(warm_primary) == expected_build_ids and warm_primary == cold_primary and warm_native == expected_warm_native,
            f'warm unified fused job/key set diverged: {warm_primary} vs {cold_primary} (native={warm_native})')
    require(not any(c.get('in_session') for c in rep_warm.get('commands', [])),
            'warm unified fused build must run zero in-session compiler commands')
    require((b_warm / f'bin/one{exe}').read_bytes() == one_bytes and
            (b_warm / f'bin/two{exe}').read_bytes() == two_bytes,
            'warm unified fused outputs must be byte-identical for both targets')

    # 3. Cross-schedule reuse: --schedule split reuses the exact cache populated by --schedule fused!
    b_split = case / 'build-split-from-fused-cache'
    run([*common, '--locked', '--cache-dir', cache, '--build-dir', b_split,
         'build', '--crate-layout', 'multi', '--schedule', 'split', '--link-mode', 'native',
         '--target', 'one', '--target', 'two'], case)
    rep_split = json.loads((b_split / 'build-report.json').read_bytes())
    split_builds = rep_split.get('builds', [])
    require(bool(split_builds) and all(b.get('cached') for b in split_builds),
            'split build must reuse 100% of artifacts published by unified fused build')
    split_primary, split_native = build_key_map(rep_split)
    require(sched_job_ids(rep_split) == cold_job_ids and set(split_primary) == expected_build_ids and split_primary == cold_primary and split_native == expected_warm_native,
            f'split job/key set diverged from unified fused build (native={split_native})')
    require((b_split / f'bin/one{exe}').read_bytes() == one_bytes and
            (b_split / f'bin/two{exe}').read_bytes() == two_bytes,
            'unified fused and split executables must be byte-identical for both targets')

    # 4. Independent reverse cross-schedule: cold split -> warm fused on a fresh cache
    cache_split = case / 'split-first-cache'
    b_split_cold = case / 'build-split-cold'
    run([*common, '--locked', '--cache-dir', cache_split, '--build-dir', b_split_cold,
         'build', '--crate-layout', 'multi', '--schedule', 'split', '--link-mode', 'native',
         '--target', 'one', '--target', 'two'], case)
    rep_split_cold = json.loads((b_split_cold / 'build-report.json').read_bytes())
    sc_primary, sc_native = build_key_map(rep_split_cold)
    require(sched_job_ids(rep_split_cold) == cold_job_ids and
            set(sc_primary) == expected_build_ids and set(sc_native) == {lib_jobs[0]['id']} and
            all(sc_primary[jid] == cold_primary[jid] for jid in shared_root_ids),
            'independent cold split job/key set diverged from unified fused')
    require((b_split_cold / f'bin/one{exe}').read_bytes() == one_bytes and
            (b_split_cold / f'bin/two{exe}').read_bytes() == two_bytes,
            'independent cold split outputs diverged from unified fused')
    b_fused_from_split = case / 'build-fused-from-split-cache'
    run([*common, '--locked', '--cache-dir', cache_split, '--build-dir', b_fused_from_split,
         'build', '--crate-layout', 'multi', '--schedule', 'fused', '--link-mode', 'native',
         '--target', 'one', '--target', 'two'], case)
    rep_fused_from_split = json.loads((b_fused_from_split / 'build-report.json').read_bytes())
    ffs_builds = rep_fused_from_split.get('builds', [])
    require(bool(ffs_builds) and all(b.get('cached') for b in ffs_builds),
            'warm fused build must reuse 100% of artifacts published by cold split build')
    require(not any(c.get('in_session') for c in rep_fused_from_split.get('commands', [])),
            'warm fused build from split cache must run zero in-session compiler commands')
    ffs_primary, ffs_native = build_key_map(rep_fused_from_split)
    expected_ffs_native = sc_native if backend == 'mlf-ncg' else {}
    require(sched_job_ids(rep_fused_from_split) == cold_job_ids and
            set(ffs_primary) == expected_build_ids and ffs_primary == sc_primary and ffs_native == expected_ffs_native,
            f'warm fused from split cache keys diverged from cold split (native={ffs_native})')
    require((b_fused_from_split / f'bin/one{exe}').read_bytes() == one_bytes and
            (b_fused_from_split / f'bin/two{exe}').read_bytes() == two_bytes,
            'warm fused from split cache outputs diverged')

    # 5. Independent COLD parallel -j 2 --schedule fused on a fresh cache
    cache_j2 = case / 'j2-cold-cache'
    b_j2 = case / 'build-fused-j2-cold'
    run([manager, '--manifest', root, '--compiler', compiler, '--offline', '--jobs', '2',
         *backend_args, '--locked', '--cache-dir', cache_j2, '--build-dir', b_j2,
         'build', '--crate-layout', 'multi', '--schedule', 'fused', '--link-mode', 'native',
         '--target', 'one', '--target', 'two'], case)
    rep_j2 = json.loads((b_j2 / 'build-report.json').read_bytes())
    j2_primary, j2_native = build_key_map(rep_j2)
    require(sched_job_ids(rep_j2) == cold_job_ids and
            set(j2_primary) == expected_build_ids and set(j2_native) == {lib_jobs[0]['id']} and
            all(j2_primary[jid] == cold_primary[jid] for jid in shared_root_ids),
            'cold -j 2 fused job/key set diverged from -j 1 unified fused')
    require((b_j2 / f'bin/one{exe}').read_bytes() == one_bytes and
            (b_j2 / f'bin/two{exe}').read_bytes() == two_bytes,
            'cold -j 2 fused executables must match -j 1 unified fused for both targets')

    # 6. P1 #2: Direct emlf build --plan enforces explicit --link-mode native vs whole-program PGO
    pgo_plan = case / 'pgo-plan.json'
    pgo_plan.write_bytes(run([*llvm_common, '--locked', '--pgo-generate', 'one', 'plan'], case).stdout)
    for sched in ('fused', 'split'):
        pgo_rej = run([compiler, 'build', '--plan', pgo_plan, '--target', 'one',
                       '--crate-layout', 'multi', '--schedule', sched, '--link-mode', 'native',
                       '--build-dir', case / f'pgo-rej-{sched}', '--cache-dir', case / f'pgo-cache-{sched}',
                       '-o', case / f'pgo-out-{sched}{exe}'], case, success=False)
        require(b'native library linking is incompatible with whole-program PGO' in pgo_rej.stderr,
                f'direct multi/{sched}/native must reject whole-program PGO: {pgo_rej.stderr}')
    if backend == 'mlf-ncg':
        pgo_ncg = run([*common, '--locked', '--pgo-generate', 'one', 'plan'], case, success=False)
        require(b'mlf-ncg does not support LLVM PGO' in pgo_ncg.stderr,
                f'mlf-ncg --pgo-generate must fail with PGO diagnostic: {pgo_ncg.stderr}')

    # 7. P1 #1 & P1 #3 (POSIX): transparent --compiler wrapper, different-compiler plan, and per-action --timeout 1
    if sys.platform != 'win32':
        stamp = case / 'wrapper.log'
        wrapper = case / 'compiler-wrapper.sh'
        wrapper.write_text(
            f'#!/bin/sh\nprintf "%s\\n" "$*" >> {shlex.quote(str(stamp))}\n'
            f'exec {shlex.quote(str(compiler))} "$@"\n'
        )
        wrapper.chmod(wrapper.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)

        # 7a. mlfpkg --compiler wrapper.sh --schedule fused cleanly falls back (no image digest crash)
        b_wrap = case / 'build-fused-wrapper'
        run([manager, '--manifest', root, '--compiler', wrapper, '--offline', '--jobs', '1',
             *backend_args, '--locked', '--cache-dir', case / 'wrapper-cache', '--build-dir', b_wrap,
             'build', '--crate-layout', 'multi', '--schedule', 'fused', '--link-mode', 'ir',
             '--target', 'one', '--target', 'two'], case)
        require(run([b_wrap / f'bin/one{exe}'], case).stdout == b'41\n' and
                run([b_wrap / f'bin/two{exe}'], case).stdout == b'42\n',
                'transparent wrapper --schedule fused produced wrong output')
        require('build --emit' in stamp.read_text(),
                'transparent wrapper was not invoked externally for build actions')

        # 7b. Direct emlf (B) consuming a plan configured for wrapper (A) must invoke A, not B in-session
        plan_wrap = case / 'wrapper-plan.json'
        plan_wrap.write_bytes(
            run([manager, '--manifest', root, '--compiler', wrapper, '--offline', *backend_args, '--locked', 'plan'], case).stdout
        )
        stamp.write_text('')
        prog_wrap = case / 'plan-wrap-one'
        rep_wrap_path = case / 'plan-wrap-report.json'
        run([compiler, 'build', *backend_args, '--plan', plan_wrap, '--target', 'one',
             '--crate-layout', 'multi', '--schedule', 'fused', '--link-mode', 'ir',
             '--build-dir', case / 'plan-wrap-work', '--cache-dir', case / 'plan-wrap-cache',
             '--build-report', rep_wrap_path, '-o', prog_wrap], case)
        require(run([prog_wrap], case).stdout == b'41\n', 'different-compiler plan output')
        require('build --emit' in stamp.read_text(),
                'different-compiler plan bypassed configured compiler A instead of invoking it externally')
        rep_wrap = json.loads(rep_wrap_path.read_bytes())
        require(not any(c.get('in_session') for c in rep_wrap.get('commands', [])),
                'different-compiler plan must not execute B in-session under A identity')

        # 7c. Per-action --timeout 1 negative control: kills slow action (124), blocks downstream, keeps old binary
        b_timeout = case / 'build-fused-timeout'
        run([*common, '--locked', '--cache-dir', case / 'timeout-init-cache', '--build-dir', b_timeout,
             'build', '--crate-layout', 'multi', '--schedule', 'fused', '--link-mode', 'ir',
             '--target', 'one'], case)
        prior_one = (b_timeout / f'bin/one{exe}').read_bytes()
        require(run([b_timeout / f'bin/one{exe}'], case).stdout == b'41\n', 'initial timeout fixture output mismatch')
        slow_wrapper = case / 'slow-compiler.sh'
        slow_wrapper.write_text(
            '#!/bin/sh\n'
            'if [ "${1:-}" = "build" ]; then\n'
            '  exec /bin/sleep 3\n'
            'fi\n'
            f'exec {shlex.quote(str(compiler))} "$@"\n'
        )
        slow_wrapper.chmod(slow_wrapper.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
        timed = run([manager, '--manifest', root, '--compiler', slow_wrapper, '--offline',
                     '--jobs', '1', '--timeout', '1', *backend_args, '--locked',
                     '--cache-dir', case / 'timeout-cache', '--build-dir', b_timeout,
                     'build', '--crate-layout', 'multi', '--schedule', 'fused', '--link-mode', 'ir',
                     '--target', 'one'], case, success=False)
        require(timed.stderr, 'timed-out fused build produced empty stderr')
        rep_to = json.loads((b_timeout / 'build-report.json').read_bytes())
        require(not rep_to['complete'], 'timed-out fused build marked report complete')
        sched_to = rep_to['scheduler_results'][-1]
        tasks_to = {t['id']: t for t in sched_to['tasks']}
        require(sched_to['exit_code'] == 124,
                f'expected timeout scheduler exit_code 124, got {sched_to["exit_code"]}')
        require(any(t['state'] == 'failed' and t['exit_code'] == 124 for t in tasks_to.values()),
                f'expected a timed-out task with exit_code 124, got {tasks_to}')
        require(tasks_to['assemble-e-one']['state'] == 'blocked',
                f'downstream assemble-e-one must be blocked after timeout, got {tasks_to["assemble-e-one"]}')
        inv_dir = Path(rep_to['scheduler'][-1]['plan']).parent
        require(not (inv_dir / 'jobs/assemble-e-one/result.json').exists(),
                'blocked downstream job produced a result after timeout')
        require((b_timeout / f'bin/one{exe}').read_bytes() == prior_one,
                'timed-out fused build modified previously published binary')

        # 7d. P1 #4 runner-path negative controls: missing build-report, mismatched build-report,
        # and missing bound result.json.report on both --jobs 1 --timeout N and --jobs 2 fused paths.
        real_runner = Path(os.environ.get('MLF_BUILD_RUNNER') or str(manager.parent / f'mlf-build-runner{exe}'))
        require(real_runner.is_file(), f'missing mlf-build-runner beside manager: {real_runner}')
        for mode, jobs_arg, extra_args, expected_err in (
            ('missing-report', '1', ['--timeout', '60'], b'missing worker build-report'),
            ('mismatch-report', '2', [], b'worker build-report mismatch'),
            ('missing-bound-report', '2', [], b'missing worker report'),
        ):
            tamper_runner = case / f'tamper-runner-{mode}.sh'
            tamper_runner.write_text(
                '#!/bin/sh\n'
                f'REAL={shlex.quote(str(real_runner))}\n'
                'case "${1:-}" in\n'
                '  --protocol-version|--new-invocation-id)\n'
                '    exec "$REAL" "$@"\n'
                '    ;;\n'
                'esac\n'
                '"$REAL" "$@" || exit $?\n'
                f'{shlex.quote(sys.executable)} - "$1" {shlex.quote(mode)} <<\'PY\'\n'
                'import json, pathlib, sys\n'
                'inv = pathlib.Path(sys.argv[1]).parent\n'
                'mode = sys.argv[2]\n'
                'target = next(p for p in sorted((inv / "jobs").iterdir()) if p.name.startswith("runtime-"))\n'
                'if mode == "missing-report":\n'
                '    (target / "build-report.json").unlink()\n'
                'elif mode == "mismatch-report":\n'
                '    (target / "build-report.json").write_text(\'{"complete":false,"commands":[],"builds":[]}\\n\')\n'
                'elif mode == "missing-bound-report":\n'
                '    rp = target / "result.json"\n'
                '    data = json.loads(rp.read_text())\n'
                '    data.pop("report", None)\n'
                '    rp.write_text(json.dumps(data))\n'
                'PY\n'
            )
            tamper_runner.chmod(tamper_runner.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
            tamper_env = dict(os.environ, MLF_BUILD_RUNNER=str(tamper_runner))
            rej = run([manager, '--manifest', root, '--compiler', compiler, '--offline',
                       '--jobs', jobs_arg, *extra_args, *backend_args, '--locked',
                       '--cache-dir', case / f'tamper-cache-{mode}', '--build-dir', b_timeout,
                       'build', '--crate-layout', 'multi', '--schedule', 'fused', '--link-mode', 'native',
                       '--target', 'one'], case, success=False, env=tamper_env)
            require(expected_err in rej.stderr,
                    f'runner tamper {mode} must fail with {expected_err!r}, got: {rej.stderr}')
            require((b_timeout / f'bin/one{exe}').read_bytes() == prior_one,
                    f'runner tamper {mode} modified previously published binary')

    # Check the reported strategy and actual execution independently. Both serial
    # routes report PID zero. Only a retained compiler marks its emits in_session.
    require(b'default to --schedule split' in run([manager, '--help'], case).stdout,
            'package help must identify the default schedule')
    for label, flags, timeout, schedule, route in (
        ('default', [], False, 'split', 'commands'),
        ('layout-link', ['--crate-layout', 'multi', '--link-mode', 'native'], False, 'split', 'commands'),
        ('fused', ['--schedule', 'fused'], False, 'fused', 'session'),
        ('default-timeout', [], True, 'split', 'runner'),
        ('split-timeout', ['--schedule', 'split'], True, 'split', 'commands'),
        ('fused-timeout', ['--schedule', 'fused'], True, 'fused', 'runner'),
    ):
        directory = case / f'route-{label}'
        limit = ['--timeout', '60'] if timeout else []
        run([*common, '--locked', *limit, '--cache-dir', directory / 'cache',
             '--build-dir', directory, 'build', '--target', 'one', *flags], case)
        require(run([directory / f'bin/one{exe}'], case).stdout == b'41\n', f'{label}: wrong output')
        report = json.loads((directory / 'build-report.json').read_bytes())
        expected = {'target': 'one', 'crate-layout': 'multi', 'schedule': schedule, 'link-mode': 'native'}
        require(report['complete'] and report['build_strategies'] == [expected],
                f'{label}: unexpected reported strategy {report["build_strategies"]}')
        jobs = report['scheduler'][0]['jobs']
        compile_jobs = [j for j in jobs if j['kind'] in ('library', 'target', 'emit')]
        require(compile_jobs and all(j.get('link-mode') == ('native' if '--link-mode' in flags else None)
                                     for j in compile_jobs), f'{label}: unexpected link overrides')
        require(any(row['stage'] == 'link' and row['mode'] == 'native' and
                    row['dependency'] == 'shared-lib/0.1.0/library' for row in report['dependency_modes']),
                f'{label}: shared library was not linked natively')
        emits = [c for c in report['commands'] if c['argv'][1:3] == ['build', '--emit']]
        require(emits and all(c.get('in_session', False) == (route == 'session') for c in emits),
                f'{label}: unexpected compiler route')
        tasks = report['scheduler_results'][0]['tasks']
        require(tasks and all(t['pid'] > 0 if route == 'runner' else t['pid'] == 0 for t in tasks),
                f'{label}: unexpected worker PIDs {tasks}')

    # 8. Fail-closed: forged invocation digest passed to --execute-dag is rejected
    fake_ctx = case / 'fake-context.json'
    fake_ctx.write_text('{"format": 1}\n')
    forged = run([compiler, 'build', '--execute-dag', fake_ctx, '0' * 64,
                  case / 'bad-res.json', case / 'bad-rep.json'], case, success=False)
    require(b'worker context does not match invocation' in forged.stderr,
            f'forged --execute-dag context must fail closed: {forged.stderr}')

    # 9. Fail-closed: in-session compilation failure records failed task + durable stdout/stderr files
    broken_dir = case / 'broken'
    broken_root = manifest(broken_dir, 'broken-app',
                           dependencies={'shared-lib': {'path': '../library'}},
                           executables={'bad': {'main': 'Bad.emlf'}})
    (broken_dir / 'Bad.emlf').write_text('module Main where\nimport Shared (val)\nmain = printInt (val "oops")\n')
    broken_common = [manager, '--manifest', broken_root, '--compiler', compiler, '--offline', '--jobs', '1', *backend_args]
    run([*broken_common, 'lock'], case)
    b_fail = case / 'build-fused-fail'
    failed = run([*broken_common, '--locked', '--cache-dir', cache, '--build-dir', b_fail,
                  'build', '--crate-layout', 'multi', '--schedule', 'fused', '--link-mode', 'native',
                  '--target', 'bad'], case, success=False)
    require(failed.stderr and not (b_fail / f'bin/bad{exe}').exists(),
            'failed in-session fused build must not produce an executable')
    rep_fail = json.loads((b_fail / 'build-report.json').read_bytes())
    sched_fail = rep_fail['scheduler_results'][0]
    require(sched_fail['complete'] and sched_fail['exit_code'] != 0,
            'failed in-session fused build must write a complete failed scheduler result')
    fail_tasks = {t['id']: t for t in sched_fail['tasks']}
    require(any(t['state'] == 'failed' for t in fail_tasks.values()) and
            fail_tasks['assemble-e-bad']['state'] == 'blocked',
            f'failed in-session fused build did not record failed/blocked tasks: {fail_tasks}')
    failed_cmds = [c for c in rep_fail.get('commands', []) if c.get('in_session') and c.get('exit_code') != 0]
    require(bool(failed_cmds), 'failed in-session fused build must record the failing in_session command')
    for cmd in failed_cmds:
        out_path, err_path = Path(cmd['stdout']), Path(cmd['stderr'])
        require(out_path.is_file() and err_path.is_file(),
                f'failed in_session command lost durable stdout/stderr files: {out_path} / {err_path}')
        require(out_path.read_text() == '', f'failed in_session stdout should be empty: {out_path}')
        require(err_path.read_text().strip() != '', f'failed in_session stderr should be non-empty: {err_path}')


def check_case(identity, function, *args):
    events.start(identity)
    try:
        function(*args)
    except Exception as error:
        events.result(identity, 'fail', detail=str(error))
        raise
    events.result(identity, 'pass')
    print('PASS', identity, flush=True)


def exercise(manager, compiler, output, backend='llvm'):
    combinations = list(itertools.product(('single', 'multi'), ('split', 'fused'), ('ir', 'native')))
    ids = ['build-strategies/' + '-'.join(parts) for parts in combinations]
    plans = {}
    for layout, case in [('single', 'local'), ('multi', 'external')]:
        work = output / case
        work.mkdir()
        plans[layout] = prepare(manager, work, layout == 'multi')
    for identity, (layout, schedule, link) in zip(ids, combinations):
        check_case(identity, compile_case, compiler, plans[layout], layout, schedule, link, backend)
    check_case('build-strategies/unified-dag-fused', check_unified_dag_fused, compiler, manager, output, backend)
    check_case('build-strategies/offline-release-cache', check_offline_release, compiler, manager, plans, output, backend)
    check_case('build-strategies/rejected-inputs', check_rejections, compiler, manager, plans, output)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--compiler', type=Path, required=True)
    parser.add_argument('--manager', type=Path, required=True)
    parser.add_argument('--output', type=Path, help='fresh directory to retain plans, binaries and reports')
    parser.add_argument('--backend', choices=('llvm', 'mlf-ncg'), default=None,
                        help='Native backend to exercise (default: MLF_BACKEND or llvm)')
    args = parser.parse_args()
    backend = args.backend if args.backend is not None else (os.environ.get('MLF_BACKEND') or 'llvm')
    if backend not in ('llvm', 'mlf-ncg'):
        parser.error(f'unsupported backend: {backend}')
    compiler, manager = [path.resolve(strict=True) for path in (args.compiler, args.manager)]
    if args.output:
        output = args.output.resolve()
        output.mkdir(parents=True)
        exercise(manager, compiler, output, backend=backend)
    else:
        with tempfile.TemporaryDirectory(prefix='mlf-build-strategies-') as temp:
            exercise(manager, compiler, Path(temp), backend=backend)


if __name__ == '__main__':
    main()
