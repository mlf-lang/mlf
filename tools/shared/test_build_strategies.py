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


def check_inproc_concurrent(compiler, manager, output, backend='llvm'):
    """Exercise the PR-MP1 in-process concurrent scheduler route, explicit
    external-runner fallback boundaries, same-key/cross-process lock contention,
    fail-fast/cleanup/exit-code fidelity, tamper rejection, and cold/warm
    determinism across both routes."""
    import signal
    import time

    case = output / 'inproc-concurrent'
    case.mkdir()
    exe = '.exe' if sys.platform == 'win32' else ''
    backend_args = [] if backend == 'llvm' else [f'--backend={backend}']

    # Unset MLF_BUILD_RUNNER explicitly so CI environments that export it still
    # force execution through the new in-process concurrent scheduler.
    clean_env = dict(os.environ)
    clean_env.pop('MLF_BUILD_RUNNER', None)
    real_runner = Path(os.environ.get('MLF_BUILD_RUNNER') or str(manager.parent / f'mlf-build-runner{exe}'))
    require(real_runner.is_file(), f'missing mlf-build-runner beside manager: {real_runner}')
    explicit_runner_env = dict(os.environ, MLF_BUILD_RUNNER=str(real_runner))

    # Build a multi-library diamond workspace with two targets that share
    # identical Main.emlf (so their LLVM object cache keys collide under IR
    # mode, exercising local lock coalescing inside one coordinator).
    manifest(case / 'lib_a', 'lib-a', library={'modules': {'LibA': 'LibA.emlf'}})
    (case / 'lib_a' / 'LibA.emlf').write_text('module LibA (aVal) where\naVal = 19\n')
    manifest(case / 'lib_b', 'lib-b', library={'modules': {'LibB': 'LibB.emlf'}},
             dependencies={'lib-a': {'path': '../lib_a'}})
    (case / 'lib_b' / 'LibB.emlf').write_text('module LibB (bVal) where\nimport LibA (aVal)\nbVal = addInt aVal 1\n')
    manifest(case / 'lib_c', 'lib-c', library={'modules': {'LibC': 'LibC.emlf'}},
             dependencies={'lib-a': {'path': '../lib_a'}})
    (case / 'lib_c' / 'LibC.emlf').write_text('module LibC (cVal) where\nimport LibA (aVal)\ncVal = addInt aVal 3\n')
    root = manifest(
        case / 'app', 'concurrent-app',
        dependencies={'lib-b': {'path': '../lib_b'}, 'lib-c': {'path': '../lib_c'}},
        executables={
            'alpha': {'main': 'Main.emlf'},
            'beta': {'main': 'Main.emlf'},
            'gamma': {'main': 'Gamma.emlf'},
        },
        tests={
            'empty-cmd': {'command': [str(manager), '--version']},
        },
    )
    (case / 'app' / 'Main.emlf').write_text(
        'module Main where\nimport LibB (bVal)\nimport LibC (cVal)\nmain = printInt (addInt bVal cVal)\n'
    )
    (case / 'app' / 'Gamma.emlf').write_text(
        'module Main where\nimport LibB (bVal)\nimport LibC (cVal)\nmain = printInt (addInt bVal (addInt cVal 1))\n'
    )
    run([manager, '--manifest', root, '--compiler', compiler, '--offline', *backend_args, 'lock'], case, env=clean_env)

    def check_evidence_common(report, expected_jobs, expect_external_runner):
        require(report['complete'], 'build report must be complete')
        sched = report['scheduler'][-1]
        outcome = report['scheduler_results'][-1]
        inv_dir = Path(sched['plan']).parent
        require((inv_dir / 'runner.stdout').exists() == expect_external_runner,
                f'unexpected route: expect_external_runner={expect_external_runner}, '
                f'runner.stdout exists={(inv_dir / "runner.stdout").exists()}')
        expected_exec = (
            'external-runner' if expect_external_runner
            else ('in-process-serial' if expected_jobs == 1 else 'in-process-concurrent')
        )
        require(sched.get('execution') == expected_exec,
                f'expected scheduler execution={expected_exec}, got {sched.get("execution")!r}')
        require(sched.get('requested_schedule') in ('split', 'fused'),
                f'missing requested_schedule in scheduler entry: {sched}')
        require(not (inv_dir / 'dag-reports.json').exists(),
                'concurrent multi-job route must not forge dag-reports.json')
        require(not any(c.get('in_session') for c in report.get('commands', [])),
                'concurrent multi-job route must not forge in_session')
        ctx_sha = hashlib.sha256((inv_dir / 'context.json').read_bytes()).hexdigest()
        plan_sha = hashlib.sha256((inv_dir / 'plan.bin').read_bytes()).hexdigest()
        require(sched['invocation_id'] == ctx_sha and outcome['invocation_id'] == ctx_sha,
                'invocation_id must equal SHA256(context.json)')
        require(sched['plan_digest'] == plan_sha and outcome['plan_digest'] == plan_sha,
                'plan_digest must equal SHA256(plan.bin)')
        require(outcome['complete'] and outcome['exit_code'] == 0 and outcome['jobs'] == expected_jobs,
                f'unexpected scheduler outcome: {outcome}')
        tasks = outcome['tasks']
        plan_jobs = sched['jobs']
        require([t['id'] for t in tasks] == [j['id'] for j in plan_jobs],
                'scheduler tasks must preserve original plan order')
        for job in plan_jobs:
            jdir = inv_dir / 'jobs' / job['id']
            res_doc = json.loads((jdir / 'result.json').read_bytes())
            disk_rep = json.loads((jdir / 'build-report.json').read_bytes())
            require(res_doc.get('complete') is True and res_doc.get('report') == disk_rep,
                    f'result.json.report must match build-report.json for {job["id"]}')
        return inv_dir, outcome

    # 1. Cold determinism on the SAME wiped absolute cache path: j1 vs j4 (split & fused)
    #    PLUS bidirectional warm-hit cross-check (j1 -> j4 and j4 -> j1).
    shared_abs_cache = case / 'det-cache'
    cold_digests = {}
    for label, jobs_arg, extra_flags in (
        ('j1-split', 1, ['--schedule', 'split']),
        ('j4-split', 4, ['--schedule', 'split']),
        ('j4-fused', 4, ['--schedule', 'fused']),
    ):
        if shared_abs_cache.exists():
            shutil.rmtree(shared_abs_cache)
        bdir = case / f'det-{label}'
        run([manager, '--manifest', root, '--compiler', compiler, '--offline', '--locked',
             *backend_args, '--jobs', str(jobs_arg), '--cache-dir', shared_abs_cache,
             '--build-dir', bdir, 'build', *extra_flags], case, env=clean_env)
        rep = json.loads((bdir / 'build-report.json').read_bytes())
        _, outcome = check_evidence_common(rep, jobs_arg, expect_external_runner=False)
        require(0 < outcome['maximum_parallel_jobs'] <= jobs_arg,
                f'{label}: maximum_parallel_jobs out of range: {outcome}')
        if jobs_arg > 1:
            compiled_pids = [t['pid'] for t in outcome['tasks'] if t['pid'] > 0]
            require(bool(compiled_pids), f'{label}: compiled tasks must record nonzero child command PIDs')
        require(run([bdir / f'bin/alpha{exe}'], case).stdout == b'42\n', f'{label}: alpha output')
        require(run([bdir / f'bin/beta{exe}'], case).stdout == b'42\n', f'{label}: beta output')
        require(run([bdir / f'bin/gamma{exe}'], case).stdout == b'43\n', f'{label}: gamma output')
        cold_digests[label] = {
            name: hashlib.sha256((bdir / f'bin/{name}{exe}').read_bytes()).hexdigest()
            for name in ('alpha', 'beta', 'gamma')
        }
        require(cold_digests[label]['alpha'] == cold_digests[label]['beta'],
                f'{label}: identical targets alpha and beta must produce byte-identical binaries')
        # Bidirectional warm hit right after cold j1 or j4
        opp_jobs = 4 if jobs_arg == 1 else 1
        wbdir = case / f'warm-after-{label}-j{opp_jobs}'
        run([manager, '--manifest', root, '--compiler', compiler, '--offline', '--locked',
             *backend_args, '--jobs', str(opp_jobs), '--cache-dir', shared_abs_cache,
             '--build-dir', wbdir, 'build'], case, env=clean_env)
        wrep = json.loads((wbdir / 'build-report.json').read_bytes())
        _, wout = check_evidence_common(wrep, opp_jobs, expect_external_runner=False)
        require(all(row['cached'] for row in wrep['builds']),
                f'warm hit after {label} with j={opp_jobs} unexpectedly rebuilt an artifact')
        require(all(t['pid'] == 0 for t in wout['tasks']),
                f'pure warm hit on in-process route must report pid=0: {wout["tasks"]}')
        require(0 < wout['maximum_parallel_jobs'] <= opp_jobs,
                f'non-empty warm hit must report 0 < maximum_parallel_jobs <= {opp_jobs}: {wout}')
        for name in ('alpha', 'beta', 'gamma'):
            require(hashlib.sha256((wbdir / f'bin/{name}{exe}').read_bytes()).hexdigest() == cold_digests[label][name],
                    f'warm hit after {label} changed binary bytes for {name}')

    require(cold_digests['j1-split'] == cold_digests['j4-split'] == cold_digests['j4-fused'],
            f'cold determinism mismatch across j1/j4 split/fused: {cold_digests}')

    # 2. Empty plan with j=4 on in-process route: maximum_parallel_jobs == 0
    b_empty = case / 'empty-plan'
    run([manager, '--manifest', root, '--compiler', compiler, '--offline', '--locked',
         *backend_args, '--jobs', '4', '--cache-dir', case / 'empty-cache',
         '--build-dir', b_empty, 'test', '--target', 'empty-cmd'], case, env=clean_env)
    rep_empty = json.loads((b_empty / 'build-report.json').read_bytes())
    _, out_empty = check_evidence_common(rep_empty, 4, expect_external_runner=False)
    require(out_empty['maximum_parallel_jobs'] == 0 and out_empty['tasks'] == [],
            f'empty plan must report maximum_parallel_jobs=0 and empty tasks: {out_empty}')

    # 3. Same-key concurrent lock contention inside ONE coordinator (--link-mode ir,
    #    alpha & beta produce identical program.ll -> identical LLVM object key!)
    same_key_cache = case / 'same-key-cache'
    b_same = case / 'same-key-build'
    run([manager, '--manifest', root, '--compiler', compiler, '--offline', '--locked',
         '--jobs', '4', '--cache-dir', same_key_cache, '--build-dir', b_same,
         'build', '--link-mode', 'ir', '--target', 'alpha', '--target', 'beta'], case, env=clean_env)
    rep_same = json.loads((b_same / 'build-report.json').read_bytes())
    check_evidence_common(rep_same, 4, expect_external_runner=False)
    obj_rows = [r for r in rep_same['builds'] if r['kind'] == 'LLVM object']
    require(len(obj_rows) == 2 and obj_rows[0]['key'] == obj_rows[1]['key'],
            f'expected alpha and beta to collide on identical LLVM object key: {obj_rows}')
    require(sum(1 for r in obj_rows if not r['cached']) == 1,
            f'same-key local lock coalescing must build colliding object key exactly once: {obj_rows}')

    # 4. Cross-process reverse-order lock contention between two independent
    #    in-process concurrent coordinators sharing one cache (MLF_BUILD_RUNNER unset).
    xproc_cache = case / 'xproc-cache'
    b_x1, b_x2 = case / 'xproc-1', case / 'xproc-2'
    p1 = subprocess.Popen(
        [str(manager), '--manifest', str(root), '--compiler', str(compiler), '--offline', '--locked',
         *backend_args, '--jobs', '2', '--cache-dir', str(xproc_cache), '--build-dir', str(b_x1),
         'build', '--target', 'alpha', '--target', 'gamma'],
        cwd=case, env=clean_env, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
    )
    p2 = subprocess.Popen(
        [str(manager), '--manifest', str(root), '--compiler', str(compiler), '--offline', '--locked',
         *backend_args, '--jobs', '2', '--cache-dir', str(xproc_cache), '--build-dir', str(b_x2),
         'build', '--target', 'gamma', '--target', 'alpha'],
        cwd=case, env=clean_env, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
    )
    out1, err1 = p1.communicate(timeout=300)
    out2, err2 = p2.communicate(timeout=300)
    require(p1.returncode == 0 and p2.returncode == 0,
            f'cross-process reverse-order contention failed: rc=({p1.returncode},{p2.returncode})\n'
            f'{err1.decode(errors="replace")}\n{err2.decode(errors="replace")}')
    rx1 = json.loads((b_x1 / 'build-report.json').read_bytes())
    rx2 = json.loads((b_x2 / 'build-report.json').read_bytes())
    check_evidence_common(rx1, 2, expect_external_runner=False)
    check_evidence_common(rx2, 2, expect_external_runner=False)
    combined_builds = rx1['builds'] + rx2['builds']
    for key in {row['key'] for row in combined_builds}:
        producers = [row for row in combined_builds if row['key'] == key and not row['cached']]
        require(len(producers) == 1, f'cross-process lock race built key {key} {len(producers)} times')
    for name in ('alpha', 'gamma'):
        require((b_x1 / f'bin/{name}{exe}').read_bytes() == (b_x2 / f'bin/{name}{exe}').read_bytes(),
                f'cross-process concurrent coordinators differed on {name}')

    # 5. Explicit routing boundaries MUST still hit external mlf-build-runner:
    #    (a) explicit MLF_BUILD_RUNNER, (b) explicit --timeout on j>=2, (c) --crate-layout single on j>=2
    single_root = manifest(
        case / 'single_app', 'single-layout-app',
        library={'modules': {'Solo': 'Solo.emlf'}},
        executables={'solo': {'main': 'Main.emlf'}},
    )
    (case / 'single_app' / 'Solo.emlf').write_text('module Solo (v) where\nv = 42\n')
    (case / 'single_app' / 'Main.emlf').write_text('module Main where\nimport Solo (v)\nmain = printInt v\n')
    run([manager, '--manifest', single_root, '--compiler', compiler, '--offline', *backend_args, 'lock'], case, env=clean_env)
    for label, manifest_path, extra_args, env_used in (
        ('explicit-helper', root, ['--jobs', '2', 'build', '--target', 'alpha'], explicit_runner_env),
        ('explicit-timeout', root, ['--jobs', '2', '--timeout', '120', 'build', '--target', 'alpha'], clean_env),
        ('single-layout', single_root, ['--jobs', '2', 'build', '--crate-layout', 'single', '--target', 'solo'], clean_env),
    ):
        b_ext = case / f'route-ext-{label}'
        run([manager, '--manifest', manifest_path, '--compiler', compiler, '--offline', '--locked',
             *backend_args, '--cache-dir', case / f'ext-cache-{label}', '--build-dir', b_ext,
             *extra_args], case, env=env_used)
        rep_ext = json.loads((b_ext / 'build-report.json').read_bytes())
        check_evidence_common(rep_ext, 2, expect_external_runner=True)

    # 6. Post-schedule tamper rejection BEFORE finish (P0-1):
    #    (6a) disk build-report.json tampered alone
    #    (6b) BOTH result.json.report AND build-report.json overwritten to {} (only caught by immutable anchor!)
    #    (6c) runner-result.json deleted (leaving artifacts & job receipts intact!)
    tamper_script = case / 'tamper_disk_report.py'
    tamper_script.write_text(
        'import json, os, pathlib\n'
        'rep = json.loads(pathlib.Path(os.environ["MLF_BUILD_REPORT"]).read_text())\n'
        'inv = pathlib.Path(rep["scheduler"][-1]["plan"]).parent\n'
        'target = sorted((inv / "jobs").iterdir())[0] / "build-report.json"\n'
        'target.write_text(\'{"complete":false,"commands":[],"builds":[]}\\n\')\n'
    )
    tamper_both_script = case / 'tamper_both_reports.py'
    tamper_both_script.write_text(
        'import json, os, pathlib\n'
        'rep = json.loads(pathlib.Path(os.environ["MLF_BUILD_REPORT"]).read_text())\n'
        'inv = pathlib.Path(rep["scheduler"][-1]["plan"]).parent\n'
        'jdir = sorted((inv / "jobs").iterdir())[0]\n'
        'res_path = jdir / "result.json"\n'
        'res = json.loads(res_path.read_text())\n'
        'res["report"] = {}\n'
        'res_path.write_text(json.dumps(res) + "\\n")\n'
        '(jdir / "build-report.json").write_text("{}\\n")\n'
    )
    delete_rr_script = case / 'delete_runner_result.py'
    delete_rr_script.write_text(
        'import json, os, pathlib\n'
        'rep = json.loads(pathlib.Path(os.environ["MLF_BUILD_REPORT"]).read_text())\n'
        'inv = pathlib.Path(rep["scheduler"][-1]["plan"]).parent\n'
        '(inv / "runner-result.json").unlink()\n'
    )
    swap_pubs_script = case / 'swap_pending_pubs.py'
    swap_pubs_script.write_text(
        'import os, pathlib\n'
        'rp = pathlib.Path(os.environ["MLF_BUILD_REPORT"])\n'
        'raw = rp.read_text()\n'
        'key = "\\"pending-publications\\":" \n'
        'i = raw.index(key)\n'
        'head, tail = raw[:i], raw[i:]\n'
        'assert "\\"name\\":\\"ok\\"" in tail and "\\"name\\":\\"alt\\"" in tail\n'
        'tail = tail.replace("\\"name\\":\\"ok\\"", "\\"name\\":\\"__TMP__\\"", 1)\n'
        'tail = tail.replace("\\"name\\":\\"alt\\"", "\\"name\\":\\"ok\\"", 1)\n'
        'tail = tail.replace("\\"name\\":\\"__TMP__\\"", "\\"name\\":\\"alt\\"", 1)\n'
        'rp.write_text(head + tail)\n'
    )
    drop_pub_script = case / 'drop_pending_pub.py'
    drop_pub_script.write_text(
        'import json, os, pathlib\n'
        'rp = pathlib.Path(os.environ["MLF_BUILD_REPORT"])\n'
        'raw = rp.read_text()\n'
        'key = "\\"pending-publications\\":" \n'
        'i = raw.index(key) + len(key)\n'
        'dec = json.JSONDecoder()\n'
        'pubs, end = dec.raw_decode(raw, i)\n'
        'assert len(pubs) == 2\n'
        'rp.write_text(raw[:i] + json.dumps(pubs[:1], separators=(",", ":")) + raw[end:])\n'
    )
    tamper_sched_res_script = case / 'tamper_scheduler_results.py'
    tamper_sched_res_script.write_text(
        'import os, pathlib\n'
        'rp = pathlib.Path(os.environ["MLF_BUILD_REPORT"])\n'
        'raw = rp.read_text()\n'
        'key = "\\"scheduler_results\\":" \n'
        'i = raw.index(key)\n'
        'head, tail = raw[:i], raw[i:]\n'
        'assert "\\"exit_code\\":0" in tail\n'
        'tail = tail.replace("\\"exit_code\\":0", "\\"exit_code\\":7", 1)\n'
        'rp.write_text(head + tail)\n'
    )
    tamper_sched_exec_script = case / 'tamper_scheduler_execution.py'
    tamper_sched_exec_script.write_text(
        'import os, pathlib\n'
        'rp = pathlib.Path(os.environ["MLF_BUILD_REPORT"])\n'
        'raw = rp.read_text()\n'
        'key = "\\"scheduler\\":" \n'
        'i = raw.index(key)\n'
        'head, tail = raw[:i], raw[i:]\n'
        'assert "\\"execution\\":\\"in-process-concurrent\\"" in tail\n'
        'tail = tail.replace("\\"execution\\":\\"in-process-concurrent\\"", "\\"execution\\":\\"external-runner\\"", 1)\n'
        'rp.write_text(head + tail)\n'
    )
    tamper_sched_field_script = case / 'tamper_scheduler_field.py'
    tamper_sched_field_script.write_text(
        'import json, os, pathlib\n'
        'rp = pathlib.Path(os.environ["MLF_BUILD_REPORT"])\n'
        'rep = json.loads(rp.read_text())\n'
        'sched = rep["scheduler"][0]\n'
        'sched["requested_schedule"] = "fused" if sched.get("requested_schedule") != "fused" else "split"\n'
        'rp.write_text(json.dumps(rep, separators=(",", ":")) + "\\n")\n'
    )
    root_tamper = manifest(
        case / 'app_tamper', 'tamper-disk-app',
        dependencies={'lib-a': {'path': '../lib_a'}},
        executables={'ok': {'main': 'Ok.emlf'}, 'alt': {'main': 'Alt.emlf'}},
        tests={
            'tamper-disk': {'requires': ['ok'], 'command': [sys.executable, str(tamper_script)]},
            'tamper-both': {'requires': ['ok'], 'command': [sys.executable, str(tamper_both_script)]},
            'delete-runner-result': {'requires': ['ok'], 'command': [sys.executable, str(delete_rr_script)]},
            'swap-pubs': {'requires': ['ok', 'alt'], 'command': [sys.executable, str(swap_pubs_script)]},
            'drop-pub': {'requires': ['ok', 'alt'], 'command': [sys.executable, str(drop_pub_script)]},
            'tamper-sched-res': {'requires': ['ok', 'alt'], 'command': [sys.executable, str(tamper_sched_res_script)]},
            'tamper-sched-exec': {'requires': ['ok', 'alt'], 'command': [sys.executable, str(tamper_sched_exec_script)]},
            'tamper-sched-field': {'requires': ['ok', 'alt'], 'command': [sys.executable, str(tamper_sched_field_script)]},
        },
    )
    (case / 'app_tamper' / 'Ok.emlf').write_text('module Main where\nimport LibA (aVal)\nmain = printInt aVal\n')
    (case / 'app_tamper' / 'Alt.emlf').write_text('module Main where\nimport LibA (aVal)\nmain = printInt (aVal + 1)\n')
    run([manager, '--manifest', root_tamper, '--compiler', compiler, '--offline', *backend_args, 'lock'], case, env=clean_env)
    b_dt = case / 'disk-tamper-build'
    run([manager, '--manifest', root_tamper, '--compiler', compiler, '--offline', '--locked',
         *backend_args, '--jobs', '2', '--cache-dir', case / 'dt-cache', '--build-dir', b_dt,
         'build', '--target', 'ok', '--target', 'alt'], case, env=clean_env)
    prior_ok = (b_dt / f'bin/ok{exe}').read_bytes()
    prior_alt = (b_dt / f'bin/alt{exe}').read_bytes()
    require(prior_ok != prior_alt, 'ok and alt binaries should be distinct for swap test')
    dt_fail = run([manager, '--manifest', root_tamper, '--compiler', compiler, '--offline', '--locked',
                   *backend_args, '--jobs', '2', '--cache-dir', case / 'dt-cache', '--build-dir', b_dt,
                   'test', '--target', 'tamper-disk'], case, success=False, env=clean_env)
    require(b'worker build-report changed during build/test' in dt_fail.stderr,
            f'post-schedule build-report tamper not rejected: {dt_fail.stderr}')
    require((b_dt / f'bin/ok{exe}').read_bytes() == prior_ok,
            'post-schedule build-report tamper modified previously published binary')
    both_fail = run([manager, '--manifest', root_tamper, '--compiler', compiler, '--offline', '--locked',
                     *backend_args, '--jobs', '2', '--cache-dir', case / 'dt-cache', '--build-dir', b_dt,
                     'test', '--target', 'tamper-both'], case, success=False, env=clean_env)
    require(b'worker receipt changed during build/test' in both_fail.stderr
            or b'worker build-report changed during build/test' in both_fail.stderr,
            f'double-report {{}} tamper not rejected by immutable anchor: {both_fail.stderr}')
    require((b_dt / f'bin/ok{exe}').read_bytes() == prior_ok,
            'double-report tamper modified previously published binary')
    rr_fail = run([manager, '--manifest', root_tamper, '--compiler', compiler, '--offline', '--locked',
                   *backend_args, '--jobs', '2', '--cache-dir', case / 'dt-cache', '--build-dir', b_dt,
                   'test', '--target', 'delete-runner-result'], case, success=False, env=clean_env)
    require(b'runner result missing during build/test' in rr_fail.stderr,
            f'deleted runner-result.json not rejected by immutable anchor: {rr_fail.stderr}')
    require((b_dt / f'bin/ok{exe}').read_bytes() == prior_ok,
            'runner-result.json deletion modified previously published binary')
    # (6d) Swapping two target names in pending-publications must be rejected and preserve prior bin/
    swap_fail = run([manager, '--manifest', root_tamper, '--compiler', compiler, '--offline', '--locked',
                     *backend_args, '--jobs', '2', '--cache-dir', case / 'dt-cache', '--build-dir', b_dt,
                     'test', '--target', 'swap-pubs'], case, success=False, env=clean_env)
    require(b'pending-publications entry changed during build/test' in swap_fail.stderr,
            f'swapped pending-publications names not rejected: {swap_fail.stderr}')
    require((b_dt / f'bin/ok{exe}').read_bytes() == prior_ok and (b_dt / f'bin/alt{exe}').read_bytes() == prior_alt,
            'swapped pending-publications modified previously published binaries')
    # (6e) Deleting a pending-publications entry must be rejected and preserve prior bin/
    drop_fail = run([manager, '--manifest', root_tamper, '--compiler', compiler, '--offline', '--locked',
                     *backend_args, '--jobs', '2', '--cache-dir', case / 'dt-cache', '--build-dir', b_dt,
                     'test', '--target', 'drop-pub'], case, success=False, env=clean_env)
    require(b'pending-publications count changed during build/test' in drop_fail.stderr,
            f'dropped pending-publications row not rejected: {drop_fail.stderr}')
    require((b_dt / f'bin/ok{exe}').read_bytes() == prior_ok and (b_dt / f'bin/alt{exe}').read_bytes() == prior_alt,
            'dropped pending-publications modified previously published binaries')
    # (6f) Mutating top-level scheduler_results outcome must be rejected and preserve prior bin/
    sr_fail = run([manager, '--manifest', root_tamper, '--compiler', compiler, '--offline', '--locked',
                   *backend_args, '--jobs', '2', '--cache-dir', case / 'dt-cache', '--build-dir', b_dt,
                   'test', '--target', 'tamper-sched-res'], case, success=False, env=clean_env)
    require(b'scheduler_results changed during build/test' in sr_fail.stderr,
            f'tampered scheduler_results not rejected: {sr_fail.stderr}')
    require((b_dt / f'bin/ok{exe}').read_bytes() == prior_ok and (b_dt / f'bin/alt{exe}').read_bytes() == prior_alt,
            'tampered scheduler_results modified previously published binaries')
    # (6g) Mutating scheduler[0].execution single field must be rejected and preserve prior bin/
    se_fail = run([manager, '--manifest', root_tamper, '--compiler', compiler, '--offline', '--locked',
                   *backend_args, '--jobs', '2', '--cache-dir', case / 'dt-cache', '--build-dir', b_dt,
                   'test', '--target', 'tamper-sched-exec'], case, success=False, env=clean_env)
    require(b'scheduler entry changed during build/test' in se_fail.stderr,
            f'tampered scheduler execution field not rejected: {se_fail.stderr}')
    require((b_dt / f'bin/ok{exe}').read_bytes() == prior_ok and (b_dt / f'bin/alt{exe}').read_bytes() == prior_alt,
            'tampered scheduler execution field modified previously published binaries')
    # (6h) Mutating scheduler[0].requested_schedule single field must be rejected and preserve prior bin/
    sf_fail = run([manager, '--manifest', root_tamper, '--compiler', compiler, '--offline', '--locked',
                   *backend_args, '--jobs', '2', '--cache-dir', case / 'dt-cache', '--build-dir', b_dt,
                   'test', '--target', 'tamper-sched-field'], case, success=False, env=clean_env)
    require(b'scheduler entry changed during build/test' in sf_fail.stderr,
            f'tampered scheduler requested_schedule field not rejected: {sf_fail.stderr}')
    require((b_dt / f'bin/ok{exe}').read_bytes() == prior_ok and (b_dt / f'bin/alt{exe}').read_bytes() == prior_alt,
            'tampered scheduler requested_schedule modified previously published binaries')

    # 7. Fail-fast propagation, failure logs, zero leaked .work- dirs, old bin preserved,
    #    SIGKILL exit code 137 preservation, and killed-owner descendant cleanup.
    b_ff = case / 'fail-fast-build'
    ff_cache = case / 'ff-cache'
    run([manager, '--manifest', root, '--compiler', compiler, '--offline', '--locked',
         *backend_args, '--jobs', '4', '--cache-dir', ff_cache, '--build-dir', b_ff,
         'build'], case, env=clean_env)
    prior_alpha = (b_ff / f'bin/alpha{exe}').read_bytes()
    orig_lib_b = (case / 'lib_b' / 'LibB.emlf').read_text()
    try:
        (case / 'lib_b' / 'LibB.emlf').write_text(
            'module LibB (bVal) where\nimport LibA (aVal)\nbVal :: Int\nbVal = True\n'
        )
        ff_res = run([manager, '--manifest', root, '--compiler', compiler, '--offline', '--locked',
                      *backend_args, '--jobs', '4', '--cache-dir', ff_cache, '--build-dir', b_ff,
                      'build'], case, success=False, env=clean_env)
        require(ff_res.stderr, 'failed concurrent build must emit stderr')
        rep_ff = json.loads((b_ff / 'build-report.json').read_bytes())
        require(not rep_ff['complete'], 'failed concurrent build must not mark report complete')
        sched_ff = rep_ff['scheduler_results'][-1]
        inv_ff = Path(rep_ff['scheduler'][-1]['plan']).parent
        require(not (inv_ff / 'runner.stdout').exists(), 'fail-fast test must exercise in-process concurrent route')
        tasks_ff = {t['id']: t for t in sched_ff['tasks']}
        require(tasks_ff['library-prelude-lib-b']['state'] == 'failed',
                f'lib-b must be failed: {tasks_ff}')
        require(tasks_ff['assemble-e-alpha']['state'] == 'blocked',
                f'downstream assemble-e-alpha must be blocked: {tasks_ff}')
        require((inv_ff / 'jobs/library-prelude-lib-b/worker.stderr').read_text().strip() != '',
                'failed concurrent job must preserve worker.stderr')
        require((b_ff / f'bin/alpha{exe}').read_bytes() == prior_alpha,
                'failed concurrent build modified previously published binary')
        leaked_work = [p for p in ff_cache.iterdir() if '.work-' in p.name]
        require(not leaked_work, f'failed concurrent build leaked work dirs: {leaked_work}')
    finally:
        (case / 'lib_b' / 'LibB.emlf').write_text(orig_lib_b)

    if os.name != 'nt':
        # 7a. SIGKILL exit code 137 preservation on in-process concurrent route
        kill_wrapper = case / 'kill-compiler.sh'
        kill_wrapper.write_text(
            '#!/bin/sh\n'
            'if [ "${1:-}" = "build" ]; then\n'
            '  kill -9 $$\n'
            'fi\n'
            f'exec {shlex.quote(str(compiler))} "$@"\n'
        )
        kill_wrapper.chmod(kill_wrapper.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
        b_kill = case / 'sigkill-build'
        run([manager, '--manifest', root, '--compiler', kill_wrapper, '--offline', '--locked',
             *backend_args, '--jobs', '2', '--cache-dir', case / 'sigkill-cache',
             '--build-dir', b_kill, 'build', '--target', 'alpha'], case, success=False, env=clean_env)
        rep_kill = json.loads((b_kill / 'build-report.json').read_bytes())
        sched_kill = rep_kill['scheduler_results'][-1]
        inv_kill = Path(rep_kill['scheduler'][-1]['plan']).parent
        require(not (inv_kill / 'runner.stdout').exists(), 'SIGKILL test must hit in-process concurrent route')
        require(sched_kill['exit_code'] == 137 and any(
            t['state'] == 'failed' and t['exit_code'] == 137 for t in sched_kill['tasks']
        ), f'SIGKILL child must preserve exit_code 137: {sched_kill}')

        # 7b. Abrupt coordinator SIGKILL terminates active child AND grandchild via guardian
        gc_marker = case / 'grandchild.pid'
        owner_wrapper = case / 'owner-kill-compiler.sh'
        owner_wrapper.write_text(
            '#!/bin/sh\n'
            'if [ "${1:-}" = "build" ]; then\n'
            '  /bin/sleep 60 &\n'
            f'  printf "%s\\n" "$!" > {shlex.quote(str(gc_marker))}.tmp\n'
            f'  mv {shlex.quote(str(gc_marker))}.tmp {shlex.quote(str(gc_marker))}\n'
            '  exec /bin/sleep 60\n'
            'fi\n'
            f'exec {shlex.quote(str(compiler))} "$@"\n'
        )
        owner_wrapper.chmod(owner_wrapper.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
        owner_proc = subprocess.Popen(
            [str(manager), '--manifest', str(root), '--compiler', str(owner_wrapper), '--offline', '--locked',
             *backend_args, '--jobs', '2', '--cache-dir', str(case / 'owner-kill-cache'),
             '--build-dir', str(case / 'owner-kill-build'), 'build', '--target', 'alpha'],
            cwd=case, env=clean_env, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        )
        deadline = time.monotonic() + 20.0
        while not gc_marker.exists() and time.monotonic() < deadline:
            time.sleep(0.02)
        require(gc_marker.exists(), 'slow child did not publish grandchild PID marker')
        gc_pid = int(gc_marker.read_text().strip())
        owner_proc.send_signal(signal.SIGKILL)
        owner_proc.wait(timeout=15)
        stop_deadline = time.monotonic() + 10.0
        alive = True
        while time.monotonic() < stop_deadline:
            try:
                os.kill(gc_pid, 0)
                time.sleep(0.05)
            except ProcessLookupError:
                alive = False
                break
        require(not alive, f'grandchild PID {gc_pid} survived coordinator SIGKILL')

        # 7c. P1-3: True same-key local lock contention where holder fails while
        #     waiter is queued on the same lock key K. Waiter must retain real
        #     timestamps/cleanup and waiter's downstream dependents MUST be
        #     classified 'blocked' (never misclassified 'cancelled').
        sk_fail_cache = case / 'same-key-fail-cache'
        # Pre-warm lib-a, lib-b, runtime, and emit for alpha/beta in sk_fail_cache,
        # then remove ONLY the LLVM object cache entry so object-e-alpha and
        # object-e-beta race immediately on the identical LLVM object lock key.
        b_sk_warm = case / 'same-key-fail-warm'
        run([manager, '--manifest', root, '--compiler', compiler, '--offline', '--locked',
             '--jobs', '4', '--cache-dir', sk_fail_cache, '--build-dir', b_sk_warm,
             'build', '--link-mode', 'ir', '--target', 'alpha', '--target', 'beta'], case, env=clean_env)
        warm_rep = json.loads((b_sk_warm / 'build-report.json').read_bytes())
        obj_keys = {r['key'] for r in warm_rep['builds'] if r['kind'] == 'LLVM object'}
        require(len(obj_keys) == 1, f'expected single shared LLVM object key: {obj_keys}')
        shared_obj_key = next(iter(obj_keys))
        shutil.rmtree(sk_fail_cache / shared_obj_key)
        clang_real = shutil.which('clang')
        require(clang_real is not None, 'clang not found for same-key-fail test')
        clang_fail_wrapper = case / 'clang-same-key-fail.sh'
        clang_fail_wrapper.write_text(
            '#!/bin/sh\n'
            'for arg in "$@"; do\n'
            '  case "$arg" in\n'
            '    */program.o)\n'
            '      /bin/sleep 0.2\n'
            '      echo "simulated holder failure" >&2\n'
            '      exit 1\n'
            '      ;;\n'
            '  esac\n'
            'done\n'
            f'exec {shlex.quote(clang_real)} "$@"\n'
        )
        clang_fail_wrapper.chmod(clang_fail_wrapper.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
        b_sk_fail = case / 'same-key-fail-build'
        run([manager, '--manifest', root, '--compiler', compiler, '--clang', clang_fail_wrapper,
             '--offline', '--locked', '--jobs', '4', '--cache-dir', sk_fail_cache,
             '--build-dir', b_sk_fail, 'build', '--link-mode', 'ir',
             '--target', 'alpha', '--target', 'beta'], case, success=False, env=clean_env)
        rep_skf = json.loads((b_sk_fail / 'build-report.json').read_bytes())
        inv_skf = Path(rep_skf['scheduler'][-1]['plan']).parent
        require(not (inv_skf / 'runner.stdout').exists(), 'same-key-fail must hit in-process concurrent route')
        tasks_skf = {t['id']: t for t in rep_skf['scheduler_results'][-1]['tasks']}
        obj_a = tasks_skf['object-e-alpha']
        obj_b = tasks_skf['object-e-beta']
        states_pair = {obj_a['state'], obj_b['state']}
        require(states_pair == {'failed', 'cancelled'},
                f'expected one failed holder and one cancelled local-lock waiter: alpha={obj_a}, beta={obj_b}')
        waiter_task = obj_b if obj_a['state'] == 'failed' else obj_a
        waiter_name = 'beta' if obj_a['state'] == 'failed' else 'alpha'
        require(waiter_task['finished_seconds'] >= waiter_task['started_seconds'] and waiter_task['finished_seconds'] > 0,
                f'local-lock waiter must retain real timestamps when holder fails: {waiter_task}')
        require(tasks_skf[f'link-e-{waiter_name}']['state'] == 'blocked',
                f'downstream link of local-lock waiter must be blocked (not cancelled): {tasks_skf}')
        require(tasks_skf[f'assemble-e-{waiter_name}']['state'] == 'blocked',
                f'downstream assemble of local-lock waiter must be blocked (not cancelled): {tasks_skf}')
        leaked_skf = [p for p in sk_fail_cache.iterdir() if '.work-' in p.name]
        require(not leaked_skf, f'same-key local-lock failure leaked work dirs: {leaked_skf}')

        # 7d. P1-1: Deterministic A fails non-zero while B is actively running in-flight
        #     and C depends on B -> exact failed / cancelled (125) / blocked (125, pid=0).
        root_p11 = manifest(
            case / 'app_p11', 'p11-cancel-app',
            executables={
                'failapp': {'main': 'MainFail.emlf'},
                'slowapp': {'main': 'MainSlow.emlf'},
            },
        )
        (case / 'app_p11' / 'MainFail.emlf').write_text('module Main where\nmain = printInt 1\n')
        (case / 'app_p11' / 'MainSlow.emlf').write_text('module Main where\nmain = printInt 2\n')
        slow_ready = case / 'p11-slow.ready'
        p11_wrapper = case / 'p11-compiler.sh'
        p11_wrapper.write_text(
            '#!/bin/sh\n'
            'if [ "${P11_WARM:-0}" != "1" ]; then\n'
            '  is_fail=0\n'
            '  is_slow=0\n'
            '  for arg in "$@"; do\n'
            '    case "$arg" in\n'
            '      *MainFail.emlf) is_fail=1 ;;\n'
            '      *MainSlow.emlf) is_slow=1 ;;\n'
            '      *.spec)\n'
            '        if grep -q MainFail.emlf "$arg" 2>/dev/null; then is_fail=1; fi\n'
            '        if grep -q MainSlow.emlf "$arg" 2>/dev/null; then is_slow=1; fi\n'
            '        ;;\n'
            '    esac\n'
            '  done\n'
            '  if [ "$is_slow" = "1" ]; then\n'
            f'    printf "ready\\n" > {shlex.quote(str(slow_ready))}.tmp\n'
            f'    mv {shlex.quote(str(slow_ready))}.tmp {shlex.quote(str(slow_ready))}\n'
            '    exec /bin/sleep 60\n'
            '  fi\n'
            '  if [ "$is_fail" = "1" ]; then\n'
            '    i=0\n'
            f'    while [ ! -f {shlex.quote(str(slow_ready))} ] && [ "$i" -lt 300 ]; do\n'
            '      /bin/sleep 0.05\n'
            '      i=$((i + 1))\n'
            '    done\n'
            '    echo "deterministic P1-1 failure" >&2\n'
            '    exit 17\n'
            '  fi\n'
            'fi\n'
            f'exec {shlex.quote(str(compiler))} "$@"\n'
        )
        p11_wrapper.chmod(p11_wrapper.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
        warm_env = dict(clean_env)
        warm_env['P11_WARM'] = '1'
        run([manager, '--manifest', root_p11, '--compiler', p11_wrapper, '--offline', *backend_args, 'lock'], case, env=warm_env)
        p11_cache = case / 'p11-cache'
        # Pre-warm only the runtime object with p11_wrapper so target-e-failapp and
        # target-e-slowapp launch simultaneously under --jobs 2 without competing for runtime.
        b_p11_warm = case / 'p11-warm'
        run([manager, '--manifest', root_p11, '--compiler', p11_wrapper, '--offline', '--locked',
             *backend_args, '--jobs', '2', '--cache-dir', p11_cache, '--build-dir', b_p11_warm,
             'build', '--target', 'failapp'], case, env=warm_env)
        warm_p11_rep = json.loads((b_p11_warm / 'build-report.json').read_bytes())
        for row in warm_p11_rep['builds']:
            if row['kind'] != 'runtime':
                target_dir = p11_cache / row['key']
                if target_dir.exists():
                    shutil.rmtree(target_dir)
        b_p11 = case / 'p11-run'
        run([manager, '--manifest', root_p11, '--compiler', p11_wrapper, '--offline', '--locked',
             *backend_args, '--jobs', '2', '--cache-dir', p11_cache, '--build-dir', b_p11,
             'build', '--target', 'failapp', '--target', 'slowapp'], case, success=False, env=clean_env)
        rep_p11 = json.loads((b_p11 / 'build-report.json').read_bytes())
        inv_p11 = Path(rep_p11['scheduler'][-1]['plan']).parent
        require(not (inv_p11 / 'runner.stdout').exists(), 'P1-1 cancel test must hit in-process concurrent route')
        sched_p11 = rep_p11['scheduler_results'][-1]
        tasks_p11 = {t['id']: t for t in sched_p11['tasks']}
        require(sched_p11['exit_code'] == 17, f'expected P1-1 exit_code 17: {sched_p11}')
        require(tasks_p11['target-e-failapp']['state'] == 'failed' and tasks_p11['target-e-failapp']['exit_code'] == 17,
                f'A (target-e-failapp) must be failed/17: {tasks_p11}')
        slow_t = tasks_p11['target-e-slowapp']
        require(slow_t['state'] == 'cancelled' and slow_t['exit_code'] == 125 and slow_t['pid'] > 0,
                f'in-flight sibling B (target-e-slowapp) must be cancelled/125 (not failed): {slow_t}')
        for dep_id in ('emit-e-slowapp', 'object-e-slowapp', 'link-e-slowapp', 'assemble-e-slowapp'):
            dep_t = tasks_p11[dep_id]
            require(dep_t['state'] == 'blocked' and dep_t['exit_code'] == 125
                    and dep_t['pid'] == 0 and dep_t['started_seconds'] == 0 and dep_t['finished_seconds'] == 0,
                    f'dependent C ({dep_id}) of cancelled B must be blocked/125/unstarted: {dep_t}')

        # 7e. P1-2: Retained library scratch lives on the cache volume (explicit
        #     cross-mount st_dev inequality on Linux /dev/shm, direct proof from
        #     recorded compiler invocations that retained-library-* ran under
        #     cache/.scratch on cache_dev with zero fallback re-emissions, and
        #     zero leaked build/cache scratch directories).
        p12_build = case / 'p12-build'
        p12_cache = case / 'p12-cache'
        p12_cross_mount = False
        if os.name == 'posix' and Path('/dev/shm').is_dir() and os.access('/dev/shm', os.W_OK):
            cand = Path(tempfile.mkdtemp(prefix='mlf-p12-cache-', dir='/dev/shm'))
            if os.stat(cand).st_dev != os.stat(case).st_dev:
                p12_cache = cand
                p12_cross_mount = True
            else:
                shutil.rmtree(cand, ignore_errors=True)
        if sys.platform.startswith('linux'):
            require(p12_cross_mount, 'Linux 7e requires distinct st_dev mount (/dev/shm vs build dir)')
        try:
            run([manager, '--manifest', root, '--compiler', compiler, '--offline', '--locked',
                 *backend_args, '--jobs', '2', '--cache-dir', p12_cache, '--build-dir', p12_build,
                 'build', '--target', 'alpha'], case, env=clean_env)
            rep_p12 = json.loads((p12_build / 'build-report.json').read_bytes())
            check_evidence_common(rep_p12, 2, expect_external_runner=False)
            build_dev = os.stat(p12_build).st_dev
            cache_dev = os.stat(p12_cache).st_dev
            if p12_cross_mount:
                require(build_dev != cache_dev, f'expected distinct mounts: build_dev={build_dev}, cache_dev={cache_dev}')
            scratch_dir = p12_cache / '.scratch'
            require(scratch_dir.is_dir(), 'retained library build must create cache/.scratch')
            require(os.stat(scratch_dir).st_dev == cache_dev, 'cache/.scratch must live on cache mount')
            if p12_cross_mount:
                require(os.stat(scratch_dir).st_dev != build_dev, 'cache/.scratch must not share build mount')
            scratch_resolved = scratch_dir.resolve()
            retained_closure_dirs = []
            fallback_lib_emits = []
            for cmd in rep_p12.get('commands', []):
                argv = cmd.get('argv') or []
                closure_path = None
                for idx, arg in enumerate(argv):
                    if arg == '--closure-report' and idx + 1 < len(argv):
                        closure_path = Path(argv[idx + 1])
                        break
                if closure_path is not None:
                    sdir = closure_path.parent
                    require(sdir.parent.resolve() == scratch_resolved and sdir.name.startswith('retained-library-'),
                            f'retained scratch not under cache/.scratch/retained-library-*: {closure_path}')
                    retained_closure_dirs.append(sdir)
                elif '--library-symbol' in argv:
                    fallback_lib_emits.append(argv)
            require(len(retained_closure_dirs) >= 3,
                    f'expected >=3 retained library hits (lib-a, lib-b, lib-c): {retained_closure_dirs}')
            require(not fallback_lib_emits,
                    f'retained library build unexpectedly fell back to re-emission: {fallback_lib_emits}')
            native_lib_builds = [
                b for b in rep_p12.get('builds', [])
                if b.get('kind') == 'native crate library' and not b.get('cached', False)
            ]
            require(len(native_lib_builds) >= 3,
                    f'expected >=3 fresh native crate library builds via retained path: {native_lib_builds}')
            leaked_build_scratch = [p for p in p12_build.iterdir() if p.name.startswith('retained-library-')]
            require(not leaked_build_scratch, f'retained scratch leaked into build dir: {leaked_build_scratch}')
            leaked_cache_scratch = list(scratch_dir.iterdir())
            require(not leaked_cache_scratch, f'retained scratch leaked in cache/.scratch: {leaked_cache_scratch}')
        finally:
            if p12_cache != case / 'p12-cache' and p12_cache.exists():
                shutil.rmtree(p12_cache, ignore_errors=True)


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
    check_case('build-strategies/in-process-concurrent', check_inproc_concurrent, compiler, manager, output, backend)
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
