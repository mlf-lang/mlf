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


def compile_case(compiler, plan, layout, schedule, link):
    case = plan.parent / f'{layout}-{schedule}-{link}'
    case.mkdir()
    executable = case / 'hello'
    build = case / 'work'
    report = case / 'report.json'
    strategy = {'crate-layout': layout, 'schedule': schedule, 'link-mode': link}
    argv = [compiler, 'build', '--plan', plan, '--target', 'hello',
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
        stages = [row['argv'][1:4] for row in observed.get('commands', []) if 'argv' in row]
        require((['build', '--emit', 'checked'] in stages) == (schedule == 'split'),
                f'{case}: checked artifact process does not match the selected schedule')
        require((['build', '--emit', 'llvm'] in stages) == (schedule == 'split'),
                f'{case}: LLVM emission process does not match the selected schedule')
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



def check_rejections(compiler, plans, output):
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


def check_offline_release(compiler, manager, plans, output):
    case = output / 'offline-release'
    case.mkdir()
    sources = plans['multi'].parent
    release, asset = case / 'release', case / 'numbers.mlfr'
    run([manager, '--offline', '--compiler', compiler, '--manifest', sources / 'library/mlf-package.json',
         '--build-dir', case / 'producer', 'release', release], case)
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
    plan = case / 'release-plan.json'
    plan.write_bytes(run([*args, '--locked', 'plan'], case).stdout)
    require(json.loads(plan.read_bytes())['build_plan']['resolver-cache'] == str(resolver),
            'plan did not record the effective resolver cache from --build-dir')
    new_cache, program = case / 'compiler-cache', case / 'hello'
    run([compiler, 'build', '--plan', plan, '--target', 'hello', '--cache-dir', new_cache,
         '--build-dir', case / 'execution', '-o', program], case)
    require(run([program], case).stdout == b'42\n', 'offline release output')
    require(not (new_cache / '.downloads').exists(), 'compiler re-resolved the release in its output cache')


def check_unified_dag_fused(compiler, manager, output):
    """Verify multi-target shared-library dedup, warm cache reuse, split<->fused parity, and fail-closed controls."""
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
    common = [manager, '--manifest', root, '--compiler', compiler, '--offline', '--jobs', '1']
    run([*common, 'lock'], case)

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
    cold_primary, cold_native = build_key_map(rep_cold)
    require(set(cold_primary) == set(cold_job_ids) and set(cold_native) == {lib_jobs[0]['id']},
            f'cold builds keys {set(cold_primary)} != scheduler jobs {set(cold_job_ids)} or native_libs={cold_native}')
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
    require(sched_job_ids(rep_warm) == cold_job_ids and warm_primary == cold_primary and not warm_native,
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
    require(sched_job_ids(rep_split) == cold_job_ids and split_primary == cold_primary and not split_native,
            'split job/key set diverged from unified fused build')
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
            set(sc_primary) == set(cold_job_ids) and set(sc_native) == {lib_jobs[0]['id']} and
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
    require(sched_job_ids(rep_fused_from_split) == cold_job_ids and
            ffs_primary == sc_primary and not ffs_native,
            'warm fused from split cache keys diverged from cold split')
    require((b_fused_from_split / f'bin/one{exe}').read_bytes() == one_bytes and
            (b_fused_from_split / f'bin/two{exe}').read_bytes() == two_bytes,
            'warm fused from split cache outputs diverged')

    # 5. Independent COLD parallel -j 2 --schedule fused on a fresh cache
    cache_j2 = case / 'j2-cold-cache'
    b_j2 = case / 'build-fused-j2-cold'
    run([manager, '--manifest', root, '--compiler', compiler, '--offline', '--jobs', '2',
         '--locked', '--cache-dir', cache_j2, '--build-dir', b_j2,
         'build', '--crate-layout', 'multi', '--schedule', 'fused', '--link-mode', 'native',
         '--target', 'one', '--target', 'two'], case)
    rep_j2 = json.loads((b_j2 / 'build-report.json').read_bytes())
    j2_primary, j2_native = build_key_map(rep_j2)
    require(sched_job_ids(rep_j2) == cold_job_ids and
            set(j2_primary) == set(cold_job_ids) and set(j2_native) == {lib_jobs[0]['id']} and
            all(j2_primary[jid] == cold_primary[jid] for jid in shared_root_ids),
            'cold -j 2 fused job/key set diverged from -j 1 unified fused')
    require((b_j2 / f'bin/one{exe}').read_bytes() == one_bytes and
            (b_j2 / f'bin/two{exe}').read_bytes() == two_bytes,
            'cold -j 2 fused executables must match -j 1 unified fused for both targets')

    # 6. P1 #2: Direct emlf build --plan enforces explicit --link-mode native vs whole-program PGO
    pgo_plan = case / 'pgo-plan.json'
    pgo_plan.write_bytes(run([*common, '--locked', '--pgo-generate', 'one', 'plan'], case).stdout)
    for sched in ('fused', 'split'):
        pgo_rej = run([compiler, 'build', '--plan', pgo_plan, '--target', 'one',
                       '--crate-layout', 'multi', '--schedule', sched, '--link-mode', 'native',
                       '--build-dir', case / f'pgo-rej-{sched}', '--cache-dir', case / f'pgo-cache-{sched}',
                       '-o', case / f'pgo-out-{sched}{exe}'], case, success=False)
        require(b'native library linking is incompatible with whole-program PGO' in pgo_rej.stderr,
                f'direct multi/{sched}/native must reject whole-program PGO: {pgo_rej.stderr}')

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
             '--locked', '--cache-dir', case / 'wrapper-cache', '--build-dir', b_wrap,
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
            run([manager, '--manifest', root, '--compiler', wrapper, '--offline', '--locked', 'plan'], case).stdout
        )
        stamp.write_text('')
        prog_wrap = case / 'plan-wrap-one'
        rep_wrap_path = case / 'plan-wrap-report.json'
        run([compiler, 'build', '--plan', plan_wrap, '--target', 'one',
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
                     '--jobs', '1', '--timeout', '1', '--locked',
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
        # and missing bound result.json.report on the external runner path.
        real_runner = Path(os.environ.get('MLF_BUILD_RUNNER') or str(manager.parent / f'mlf-build-runner{exe}'))
        require(real_runner.is_file(), f'missing mlf-build-runner beside manager: {real_runner}')
        for mode, jobs_arg, extra_args, expected_err in (
            ('missing-report', '2', ['--timeout', '60'], b'missing worker build-report'),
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
                       '--jobs', jobs_arg, *extra_args, '--locked',
                       '--cache-dir', case / f'tamper-cache-{mode}', '--build-dir', b_timeout,
                       'build', '--crate-layout', 'multi', '--schedule', 'fused', '--link-mode', 'native',
                       '--target', 'one'], case, success=False, env=tamper_env)
            require(expected_err in rej.stderr,
                    f'runner tamper {mode} must fail with {expected_err!r}, got: {rej.stderr}')
            require((b_timeout / f'bin/one{exe}').read_bytes() == prior_one,
                    f'runner tamper {mode} modified previously published binary')

        # 7e. --jobs 1 --timeout 60 with the authentic compiler uses in-process fused DAG
        # (both explicit --schedule fused and default omitted --schedule).
        b_fused_to = case / 'build-fused-timeout-ok'
        run([manager, '--manifest', root, '--compiler', compiler, '--offline',
             '--jobs', '1', '--timeout', '60', '--locked',
             '--cache-dir', case / 'fused-timeout-cache', '--build-dir', b_fused_to,
             'build', '--target', 'one'], case)
        require(run([b_fused_to / f'bin/one{exe}'], case).stdout == b'41\n',
                'default-schedule --timeout 60 build produced wrong output')
        rep_fto = json.loads((b_fused_to / 'build-report.json').read_bytes())
        require(rep_fto['complete'], 'default-schedule --timeout 60 build report incomplete')
        require(rep_fto['build_strategies'][0]['schedule'] == 'fused',
                f'expected default schedule fused, got {rep_fto["build_strategies"]}')
        require(any(c.get('in_session') for c in rep_fto.get('commands', [])),
                'authentic compiler --jobs 1 --timeout 60 did not use in-session fused DAG')

        # 7f. Authentic compiler fused DAG supervision contrasts:
        # (1) parent watchdog kills slow clang under --timeout 1 (recording prior succeeded timing + exact victim timing),
        # (2) normal child exit 124 before deadline preserves runner-result.json and scheduler_results,
        # (3) borderline action finishing past 1s budget cannot succeed (worker acceptance gate),
        # (4) abnormal SIGKILL (137) without resultFile is NOT confused with 124 timeout.
        real_clang = shutil.which('clang')
        require(real_clang is not None, 'clang not found in PATH')
        hook_clang = case / 'clang-hook.sh'
        hook_clang.write_text(
            '#!/bin/sh\n'
            'is_rt=0\n'
            'for arg in "$@"; do\n'
            '  case "$arg" in\n'
            '    *mlf_runtime.c) is_rt=1 ;;\n'
            '  esac\n'
            'done\n'
            'if [ "$is_rt" = "1" ]; then\n'
            '  case "${MLF_TEST_CLANG_MODE:-pass}" in\n'
            '    sleep5) exec /bin/sleep 5 ;;\n'
            '    exit124) exit 124 ;;\n'
            '    sleep215) /bin/sleep 2.15 ;;\n'
            '    sigkill) kill -9 "$PPID"; exit 1 ;;\n'
            '  esac\n'
            'fi\n'
            f'exec {shlex.quote(real_clang)} "$@"\n'
        )
        hook_clang.chmod(hook_clang.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
        # Warm cache once using the exact hook_clang digest so library-prelude-shared-lib hits cache
        # deterministically across both -O0 and -O2 while runtime-* executes the hook mode.
        hook_warm_cache = case / 'fused-hook-warm-cache'
        b_hook_warm = case / 'build-hook-warm'
        run([manager, '--manifest', root, '--compiler', compiler, '--clang', hook_clang,
             '--offline', '--jobs', '1', '--timeout', '60', '--locked',
             '--cache-dir', hook_warm_cache, '--build-dir', b_hook_warm,
             'build', '--crate-layout', 'multi', '--schedule', 'fused', '--link-mode', 'native',
             '--target', 'one'], case)
        rep_hw = json.loads((b_hook_warm / 'build-report.json').read_bytes())
        rt_task_ids = [t['id'] for t in rep_hw['scheduler_results'][0]['tasks'] if t['id'].startswith('runtime-')]
        require(len(rt_task_ids) == 1, f'expected single runtime task in hook warm report: {rep_hw["scheduler_results"][0]["tasks"]}')
        rt_task_id = rt_task_ids[0]
        rt_build_keys = [row['key'] for row in rep_hw['builds'] if row['kind'] == 'runtime object']
        require(len(rt_build_keys) == 1, f'expected single runtime object build in hook warm report: {rep_hw["builds"]}')
        rt_build_key = rt_build_keys[0]

        def seeded_cache_without_runtime(name: str) -> Path:
            dst = case / name
            shutil.copytree(hook_warm_cache, dst)
            shutil.rmtree(dst / rt_build_key, ignore_errors=True)
            return dst

        def hook_env(mode: str):
            env = dict(os.environ)
            env['MLF_TEST_CLANG_MODE'] = mode
            return env

        # 7f-1: parent watchdog cancels slow clang (5s sleep under --timeout 2)
        timed_clang = run([manager, '--manifest', root, '--compiler', compiler, '--clang', hook_clang,
                           '--offline', '--jobs', '1', '--timeout', '2', '--locked',
                           '--cache-dir', seeded_cache_without_runtime('fused-clang-timeout-cache'),
                           '--build-dir', b_timeout,
                           'build', '--crate-layout', 'multi', '--schedule', 'fused', '--link-mode', 'native',
                           '--target', 'one'], case, success=False, env=hook_env('sleep5'))
        require(timed_clang.stderr, 'timed-out fused clang build produced empty stderr')
        rep_ct = json.loads((b_timeout / 'build-report.json').read_bytes())
        require(not rep_ct['complete'], 'timed-out fused clang build marked report complete')
        sched_ct = rep_ct['scheduler_results'][-1]
        tasks_ct = {t['id']: t for t in sched_ct['tasks']}
        require(sched_ct['exit_code'] == 124,
                f'expected fused clang timeout exit_code 124, got {sched_ct["exit_code"]}')
        require(tasks_ct['library-prelude-shared-lib']['state'] == 'succeeded',
                f'expected prior cached library task to succeed, got {tasks_ct["library-prelude-shared-lib"]}')
        require(tasks_ct['library-prelude-shared-lib']['finished_seconds'] > 0.0,
                f'expected prior succeeded task to preserve non-zero timing, got {tasks_ct["library-prelude-shared-lib"]}')
        failed_ct = [t for t in sched_ct['tasks'] if t['state'] == 'failed']
        require(len(failed_ct) == 1 and failed_ct[0]['id'] == rt_task_id and failed_ct[0]['exit_code'] == 124,
                f'expected {rt_task_id} to time out on clang -c, got {failed_ct}')
        require(failed_ct[0]['finished_seconds'] - failed_ct[0]['started_seconds'] >= 1.8,
                f'expected victim task wall >= 1.8s, got {failed_ct[0]}')
        require(tasks_ct['assemble-e-one']['state'] == 'blocked',
                f'downstream assemble-e-one must be blocked after fused clang timeout, got {tasks_ct["assemble-e-one"]}')
        require((b_timeout / f'bin/one{exe}').read_bytes() == prior_one,
                'timed-out fused clang build modified previously published binary')

        # 7f-2: normal child exit 124 well before --timeout 10 preserves scheduler_results
        exit124_run = run([manager, '--manifest', root, '--compiler', compiler, '--clang', hook_clang,
                           '--offline', '--jobs', '1', '--timeout', '10', '--locked',
                           '--cache-dir', seeded_cache_without_runtime('fused-exit124-cache'),
                           '--build-dir', b_timeout,
                           'build', '--crate-layout', 'multi', '--schedule', 'fused', '--link-mode', 'native',
                           '--target', 'one'], case, success=False, env=hook_env('exit124'))
        require(exit124_run.stderr, 'exit-124 fused clang build produced empty stderr')
        rep_e124 = json.loads((b_timeout / 'build-report.json').read_bytes())
        require(not rep_e124['complete'], 'exit-124 fused build marked report complete')
        sched_e124 = rep_e124['scheduler_results'][-1]
        tasks_e124 = {t['id']: t for t in sched_e124['tasks']}
        require(sched_e124['exit_code'] == 124,
                f'expected normal exit-124 scheduler exit_code 124, got {sched_e124["exit_code"]}')
        failed_e124 = [t for t in sched_e124['tasks'] if t['state'] == 'failed']
        require(len(failed_e124) == 1 and failed_e124[0]['id'] == rt_task_id
                and failed_e124[0]['exit_code'] == 124,
                f'expected {rt_task_id} normal exit 124, got {tasks_e124}')
        require(tasks_e124['assemble-e-one']['state'] == 'blocked',
                f'downstream assemble-e-one must be blocked after exit 124, got {tasks_e124["assemble-e-one"]}')
        require((b_timeout / f'bin/one{exe}').read_bytes() == prior_one,
                'exit-124 fused build modified previously published binary')

        # 7f-3: borderline action sleeping 2.15s then succeeding cannot pass under --timeout 2
        run([manager, '--manifest', root, '--compiler', compiler, '--clang', hook_clang,
             '--offline', '--jobs', '1', '--timeout', '2', '--locked',
             '--cache-dir', seeded_cache_without_runtime('fused-borderline-cache'),
             '--build-dir', b_timeout,
             'build', '--crate-layout', 'multi', '--schedule', 'fused', '--link-mode', 'native',
             '--target', 'one'], case, success=False, env=hook_env('sleep215'))
        rep_bl = json.loads((b_timeout / 'build-report.json').read_bytes())
        require(not rep_bl['complete'], 'over-budget fused action marked report complete')
        sched_bl = rep_bl['scheduler_results'][-1]
        failed_bl = [t for t in sched_bl['tasks'] if t['state'] == 'failed']
        require(sched_bl['exit_code'] == 124 and len(failed_bl) == 1 and failed_bl[0]['id'] == rt_task_id,
                f'expected over-budget {rt_task_id} exit_code 124, got {sched_bl}')
        require((b_timeout / f'bin/one{exe}').read_bytes() == prior_one,
                'over-budget fused action modified previously published binary')

        # 7f-4: abnormal SIGKILL (137) of emlf --execute-dag without resultFile is distinguished from 124
        sigkill_run = run([manager, '--manifest', root, '--compiler', compiler, '--clang', hook_clang,
                           '--offline', '--jobs', '1', '--timeout', '10', '--locked',
                           '--cache-dir', seeded_cache_without_runtime('fused-sigkill-cache'),
                           '--build-dir', b_timeout,
                           'build', '--crate-layout', 'multi', '--schedule', 'fused', '--link-mode', 'native',
                           '--target', 'one'], case, success=False, env=hook_env('sigkill'))
        require(b'exited abnormally (137)' in sigkill_run.stderr,
                f'expected abnormal 137 distinction (not 124), got: {sigkill_run.stderr}')
        require((b_timeout / f'bin/one{exe}').read_bytes() == prior_one,
                'SIGKILL fused build modified previously published binary')

        # 7g. Per-action watchdog kills a hung in-session lock wait inside emlf --execute-dag
        # at per-action --timeout 1 (well under whole-DAG ceiling) and records exact failed task + 124 + blocked.
        import time
        lock_cache = case / 'fused-lock-timeout-cache'
        (lock_cache / '.locks').mkdir(parents=True, exist_ok=True)
        # Hold the exact cache-entry lock for the first build artifact from 7e so emlf
        # blocks inside acquireFileLock (uninterruptible by child-command timeout alone).
        first_key = rep_fto['builds'][0]['key']
        lock_file = lock_cache / '.locks' / first_key
        lock_holder = subprocess.Popen(
            [sys.executable, '-c',
             'import fcntl, sys, time\n'
             'f = open(sys.argv[1], "wb")\n'
             'fcntl.lockf(f.fileno(), fcntl.LOCK_EX)\n'
             'sys.stdout.write("LOCKED\\n"); sys.stdout.flush()\n'
             'time.sleep(20)\n',
             str(lock_file)],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True,
        )
        try:
            ready_line = lock_holder.stdout.readline()
            require(ready_line.strip() == 'LOCKED', f'lock holder failed to start: {ready_line!r}')
            t_lock_start = time.monotonic()
            timed_lock = run([manager, '--manifest', root, '--compiler', compiler,
                              '--offline', '--jobs', '1', '--timeout', '1', '--locked',
                              '--cache-dir', lock_cache, '--build-dir', b_timeout,
                              'build', '--crate-layout', 'multi', '--schedule', 'fused', '--link-mode', 'native',
                              '--target', 'one'], case, success=False)
            t_lock_elapsed = time.monotonic() - t_lock_start
            require(t_lock_elapsed < 8.0,
                    f'fused per-action watchdog took too long ({t_lock_elapsed:.2f}s) on hung lock')
        finally:
            lock_holder.kill()
            lock_holder.wait()
        rep_lt = json.loads((b_timeout / 'build-report.json').read_bytes())
        require(not rep_lt['complete'], 'hung-lock fused build marked report complete')
        sched_lt = rep_lt['scheduler_results'][-1]
        tasks_lt = {t['id']: t for t in sched_lt['tasks']}
        require(sched_lt['exit_code'] == 124,
                f'expected hung-lock fused timeout exit_code 124, got {sched_lt["exit_code"]}')
        failed_lt = [t for t in sched_lt['tasks'] if t['state'] == 'failed']
        require(len(failed_lt) == 1 and failed_lt[0]['id'] == 'library-prelude-shared-lib'
                and failed_lt[0]['exit_code'] == 124,
                f'expected library-prelude-shared-lib hung-lock timeout 124, got {tasks_lt}')
        require(tasks_lt['assemble-e-one']['state'] == 'blocked',
                f'downstream assemble-e-one must be blocked after hung-lock timeout, got {tasks_lt["assemble-e-one"]}')
        require((b_timeout / f'bin/one{exe}').read_bytes() == prior_one,
                'hung-lock fused build modified previously published binary')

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
    broken_common = [manager, '--manifest', broken_root, '--compiler', compiler, '--offline', '--jobs', '1']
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


def exercise(manager, compiler, output):
    combinations = list(itertools.product(('single', 'multi'), ('split', 'fused'), ('ir', 'native')))
    ids = ['build-strategies/' + '-'.join(parts) for parts in combinations]
    plans = {}
    for layout, case in [('single', 'local'), ('multi', 'external')]:
        work = output / case
        work.mkdir()
        plans[layout] = prepare(manager, work, layout == 'multi')
    for identity, (layout, schedule, link) in zip(ids, combinations):
        check_case(identity, compile_case, compiler, plans[layout], layout, schedule, link)
    check_case('build-strategies/unified-dag-fused', check_unified_dag_fused, compiler, manager, output)
    check_case('build-strategies/offline-release-cache', check_offline_release, compiler, manager, plans, output)
    check_case('build-strategies/rejected-inputs', check_rejections, compiler, plans, output)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--compiler', type=Path, required=True)
    parser.add_argument('--manager', type=Path, required=True)
    parser.add_argument('--output', type=Path, help='fresh directory to retain plans, binaries and reports')
    args = parser.parse_args()
    compiler, manager = [path.resolve(strict=True) for path in (args.compiler, args.manager)]
    if args.output:
        output = args.output.resolve()
        output.mkdir(parents=True)
        exercise(manager, compiler, output)
    else:
        with tempfile.TemporaryDirectory(prefix='mlf-build-strategies-') as temp:
            exercise(manager, compiler, Path(temp))


if __name__ == '__main__':
    main()
