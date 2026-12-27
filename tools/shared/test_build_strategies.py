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


def base_env(*, drop=(), **overrides):
    env = {k: v for k, v in os.environ.items() if k != 'MLF_INCREMENTAL'}
    for key in drop:
        env.pop(key, None)
    env.update(overrides)
    return env


def run(argv, directory, *, success=True, stdin=b'', env=None):
    if env is None:
        env = base_env()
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
    check_artifact_locks(case / 'cache')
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



def check_rejections(compiler, manager, plans, output, backend='llvm'):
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

    # Full `--plan` + `--execute-dag` + `Package/Build.hs` end-to-end under `--no-incremental` and `MLF_INCREMENTAL=0`,
    # plus P1-1 (`--plan -o --no-incremental`), P1-3 (`--execute-dag` reserved flags in any position),
    # and P1-4 same-cache bidirectional mode switching (`--no-incremental` <-> default incremental).
    clean_env = base_env()
    env_noinc = base_env(MLF_INCREMENTAL='0')
    for bad_plan_argv, expect_err in (
        ([compiler, 'build', '--plan', plans['multi'], '--target', 'hello', '-o', '--no-incremental'],
         b'reserved build option value'),
        ([compiler, 'build', '--plan', plans['multi'], '--target', 'hello', '-o', '-Zincremental-verify-ich'],
         b'reserved build option value'),
        ([compiler, 'build', '--no-incremental', '--execute-dag', 'ctx.json', 'inv', 'res.json', 'rep.json'],
         b'not supported with --execute-dag'),
        ([compiler, 'build', '--execute-dag', '--no-incremental', 'inv', 'res.json', 'rep.json'],
         b'not supported with --execute-dag'),
        ([compiler, 'build', '--execute-dag', 'ctx.json', '--no-incremental', 'res.json', 'rep.json'],
         b'not supported with --execute-dag'),
        ([compiler, 'build', '--execute-dag', 'ctx.json', 'inv', '--no-incremental', 'rep.json'],
         b'not supported with --execute-dag'),
        ([compiler, 'build', '--execute-dag', 'ctx.json', 'inv', 'res.json', '--no-incremental'],
         b'not supported with --execute-dag'),
        ([compiler, 'build', '--execute-dag', 'ctx.json', 'inv', 'res.json', '-Zincremental-verify-ich'],
         b'not supported with --execute-dag'),
        ([compiler, 'build', '--execute-dag', 'ctx.json', 'inv', '-Zincremental-verify-ich', 'rep.json'],
         b'not supported with --execute-dag'),
    ):
        rej_p = run(bad_plan_argv, output, success=False, env=clean_env)
        require(expect_err in rej_p.stderr, f'expected {expect_err!r} for {bad_plan_argv}, got {rej_p.stderr!r}')
        require(not (output / '--no-incremental').exists() and not (output / '-Zincremental-verify-ich').exists(),
                f'rejected plan command created reserved-flag output: {bad_plan_argv}')

    for label, extra_args, env in (
        ('plan-cli-noinc', ['--no-incremental'], clean_env),
        ('plan-env-noinc', [], env_noinc),
    ):
        pcase = output / label
        pcase.mkdir()
        pexe = pcase / 'hello'
        pbuild = pcase / 'work'
        pcache = pcase / 'cache'
        preport = pcase / 'report.json'
        run([compiler, 'build', *extra_args, '--plan', plans['multi'], '--target', 'hello',
             '--crate-layout', 'multi', '--schedule', 'fused', '--link-mode', 'ir',
             '--build-dir', pbuild, '--cache-dir', pcache, '--build-report', preport, '-o', pexe],
            pcase, env=env)
        check_artifact_locks(pcache)
        prog = run([pexe], pcase, env=clean_env)
        require((prog.stdout, prog.stderr) == (b'42\n', b''), f'{label}: wrong executable output')
        obs = json.loads(preport.read_bytes())
        require(obs.get('complete') is True, f'{label}: build report not complete')
        require(not list(pcache.rglob('query-graph-v3')), f'{label}: unexpected query-graph-v3 created')
        require(not list(pcache.rglob('*.mlfqr')), f'{label}: unexpected .mlfqr created')
        require(not list(pcache.rglob('unit.queries')), f'{label}: unexpected unit.queries created')

    # P1-4: Same shared cache directory switching non-incremental -> default incremental -> non-incremental
    # under `--plan --schedule fused` (exercises library + fused root `crates` key isolation and `query_report`).
    shared_case = output / 'plan-shared-cache-switch'
    shared_case.mkdir()
    shared_cache = shared_case / 'shared-cache'
    for step_name, extra_args, link_mode, expect_queries in (
        ('step1-noinc-native', ['--no-incremental'], 'native', False),
        ('step2-inc-native', [], 'native', True),
        ('step3-inc-ir', [], 'ir', True),
        ('step4-noinc-ir', ['--no-incremental'], 'ir', False),
    ):
        s_exe = shared_case / f'{step_name}-hello'
        s_build = shared_case / f'{step_name}-work'
        s_rep = shared_case / f'{step_name}-report.json'
        run([compiler, 'build', *extra_args, '--plan', plans['multi'], '--target', 'hello',
             '--crate-layout', 'multi', '--schedule', 'fused', '--link-mode', link_mode,
             '--build-dir', s_build, '--cache-dir', shared_cache, '--build-report', s_rep, '-o', s_exe],
            shared_case, env=clean_env)
        require(run([s_exe], shared_case, env=clean_env).stdout == b'42\n', f'{step_name}: wrong output')
        check_artifact_locks(shared_cache)
        s_obs = json.loads(s_rep.read_bytes())
        require(s_obs.get('complete') is True, f'{step_name}: incomplete build report')
        crate_rows = s_obs.get('crates', [])
        require(bool(crate_rows), f'{step_name}: missing crates rows in build report')
        for row in crate_rows:
            qr = row.get('query_report', '')
            if expect_queries:
                require(bool(qr) and Path(qr).is_file(),
                        f'{step_name}: default incremental build must produce existing query_report, got {row!r}')
            else:
                require(qr == '',
                        f'{step_name}: non-incremental build must report empty query_report, got {row!r}')
                meta_parent = Path(row['metadata']).parent
                require(not (meta_parent / 'unit.queries').exists(),
                        f'{step_name}: non-incremental artifact must not contain unit.queries')

    # P2-1: Real `--schedule split` cold multi-module `target_checks` fixture under direct backend (`mlf-ncg`):
    # exercises `target_checks` emission, `target_checks` hit + root target object miss, and shared-cache
    # mode switching (`MLF_INCREMENTAL=0` -> default incremental) without cross-mode key collisions.
    if backend == 'mlf-ncg':
        tc_case = output / 'split-target-checks-switch'
        tc_case.mkdir()
        exe = '.exe' if sys.platform == 'win32' else ''
        manifest(tc_case / 'library', 'tc-lib', library={'modules': {'TcLib': 'TcLib.emlf'}})
        (tc_case / 'library' / 'TcLib.emlf').write_text('module TcLib (baseVal) where\nbaseVal = 40\n')
        tc_root = manifest(
            tc_case / 'app', 'tc-app',
            dependencies={'tc-lib': {'path': '../library'}},
            executables={'hello': {'main': 'Main.emlf', 'modules': {'Helper': 'Helper.emlf'}}},
        )
        (tc_case / 'app' / 'Helper.emlf').write_text('module Helper (bump) where\nbump x = addInt x 2\n')
        (tc_case / 'app' / 'Main.emlf').write_text(
            'module Main where\nimport TcLib (baseVal)\nimport Helper (bump)\nmain = printInt (bump baseVal)\n'
        )
        run([manager, '--manifest', tc_root, '--offline', 'lock'], tc_case, env=clean_env)
        tc_cache = tc_case / 'shared-cache'
        tc_common = [manager, '--manifest', tc_root, '--compiler', compiler, '--offline', '--jobs', '2',
                     '--backend=mlf-ncg', '--locked', '--cache-dir', tc_cache]
        tc_noinc_env = base_env(drop=('MLF_BUILD_RUNNER',), MLF_INCREMENTAL='0')
        tc_inc_env = base_env(drop=('MLF_BUILD_RUNNER',))

        # Step 1: Cold non-incremental split build triggers `pipelineColdTargets` and emits `target_checks`.
        b_tc1 = tc_case / 'build-noinc-cold'
        run([*tc_common, '--build-dir', b_tc1, 'build',
             '--crate-layout', 'multi', '--schedule', 'split', '--link-mode', 'native', '--target', 'hello'],
            tc_case, env=tc_noinc_env)
        require(run([b_tc1 / f'bin/hello{exe}'], tc_case, env=clean_env).stdout == b'42\n', 'split-tc step1 wrong output')
        rep_tc1 = json.loads((b_tc1 / 'build-report.json').read_bytes())
        require(rep_tc1['complete'] is True
                and rep_tc1['scheduler'][0].get('execution') == 'in-process-concurrent',
                f'split-tc step1 did not use in-process-concurrent: {rep_tc1.get("scheduler")}')
        check_artifact_locks(tc_cache)
        tcs1 = rep_tc1.get('target_checks', [])
        require(len(tcs1) == 1 and tcs1[0].get('outer_cached') is False and tcs1[0].get('query_report') == ''
                and tcs1[0].get('queries', {}).get('cache_source') == 'non-incremental',
                f'split-tc step1 expected cold non-incremental target_checks, got {tcs1!r}')
        tc1_dir = Path(tcs1[0]['metadata']).parent
        require(not (tc1_dir / 'unit.queries').exists(), 'split-tc step1 non-incremental target_check wrote unit.queries')

        # Step 2: Evict only the root target object entry (and `.queries` dir so cold speculation runs again)
        # while retaining the cached `target_checks` artifact -> `target_checks` HIT + root target MISS.
        root_rows1 = [r for r in rep_tc1.get('crates', []) if r.get('crate') == 'tc-app/0.1.0/target-hello']
        require(len(root_rows1) == 1, f'split-tc step1 missing root crate row: {rep_tc1.get("crates")}')
        root1_dir = Path(root_rows1[0]['metadata']).parent
        require(root1_dir != tc1_dir, 'split-tc target_check and target object must use distinct cache entries')
        shutil.rmtree(root1_dir)
        if (tc_cache / '.queries').exists():
            shutil.rmtree(tc_cache / '.queries')
        b_tc2 = tc_case / 'build-noinc-check-hit'
        run([*tc_common, '--build-dir', b_tc2, 'build',
             '--crate-layout', 'multi', '--schedule', 'split', '--link-mode', 'native', '--target', 'hello'],
            tc_case, env=tc_noinc_env)
        require(run([b_tc2 / f'bin/hello{exe}'], tc_case, env=clean_env).stdout == b'42\n', 'split-tc step2 wrong output')
        rep_tc2 = json.loads((b_tc2 / 'build-report.json').read_bytes())
        check_artifact_locks(tc_cache)
        tcs2 = rep_tc2.get('target_checks', [])
        root_rows2 = [r for r in rep_tc2.get('crates', []) if r.get('crate') == 'tc-app/0.1.0/target-hello']
        require(len(tcs2) == 1 and tcs2[0].get('outer_cached') is True and tcs2[0].get('query_report') == ''
                and tcs2[0].get('queries', {}).get('cache_source') == 'crate-artifact'
                and tcs2[0].get('queries', {}).get('incremental') is False
                and tcs2[0].get('queries', {}).get('query_tracking') == 'disabled',
                f'split-tc step2 expected cached non-incremental target_checks hit, got {tcs2!r}')
        require(len(root_rows2) == 1 and root_rows2[0].get('outer_cached') is False and root_rows2[0].get('query_report') == '',
                f'split-tc step2 expected root object miss after eviction, got {root_rows2!r}')

        # Step 3: Switch same shared cache to default incremental (removing `.queries` so `pipelineColdTargets` runs)
        # -> isolated key misses non-incremental `target_checks` and writes real `query_report` on disk.
        if (tc_cache / '.queries').exists():
            shutil.rmtree(tc_cache / '.queries')
        b_tc3 = tc_case / 'build-inc-after-noinc'
        run([*tc_common, '--build-dir', b_tc3, 'build',
             '--crate-layout', 'multi', '--schedule', 'split', '--link-mode', 'native', '--target', 'hello'],
            tc_case, env=tc_inc_env)
        require(run([b_tc3 / f'bin/hello{exe}'], tc_case, env=clean_env).stdout == b'42\n', 'split-tc step3 wrong output')
        rep_tc3 = json.loads((b_tc3 / 'build-report.json').read_bytes())
        check_artifact_locks(tc_cache)
        tcs3 = rep_tc3.get('target_checks', [])
        require(len(tcs3) == 1 and tcs3[0].get('outer_cached') is False
                and bool(tcs3[0].get('query_report')) and Path(tcs3[0]['query_report']).is_file(),
                f'split-tc step3 default incremental target_checks must miss non-incremental cache and write query_report, got {tcs3!r}')
        for row in rep_tc3.get('crates', []):
            qr = row.get('query_report', '')
            require(bool(qr) and Path(qr).is_file(),
                    f'split-tc step3 default incremental crate must have existing query_report, got {row!r}')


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


def reject_missing_provenance(manager, case, scheduler, producer, consumer, field, env=None):
    invocation = Path(scheduler['plan']).parent
    receipt = invocation / 'jobs' / producer / 'result.json'
    report = invocation / 'jobs' / consumer / 'build-report.json'
    original, original_report = receipt.read_bytes(), report.read_bytes()
    doc = json.loads(original)
    removed = doc['result'].pop(field)
    require(removed and removed == doc['report'][field], f'expected matching {field} on {producer}')
    try:
        receipt.write_text(json.dumps(doc, separators=(',', ':')) + '\n')
        bad = run([manager, '__build-worker', invocation / 'context.json', scheduler['invocation_id'], consumer],
                  case, success=False, env=env)
        require(f'invalid worker cached provenance: {producer}'.encode() in bad.stderr,
                f'missing {field} on {producer} was not rejected: {bad.stderr}')
    finally:
        receipt.write_bytes(original)
        report.write_bytes(original_report)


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
    # Checked releases take the external runner route. Replay the real target
    # against an otherwise unchanged release receipt missing only its rows.
    run([*args, '--compiler', compiler, '--locked', *backend_args, '--jobs', '2', 'build', '--target', 'hello'], case)
    scheduler = json.loads((case / 'planner/build-report.json').read_bytes())['scheduler'][-1]
    reject_missing_provenance(manager, case, scheduler, 'library-prelude-numbers-lib', 'target-e-hello', 'releases')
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

    # 5a. Independent COLD parallel -j 2 --schedule fused with MLF_BUILD_RUNNER unset
    #     -> deterministically hits pipelined in-process-concurrent (13 jobs: 12 + native-prelude-shared-lib).
    clean_fused_env = base_env(drop=('MLF_BUILD_RUNNER',))
    real_runner_fused = Path(os.environ.get('MLF_BUILD_RUNNER') or str(manager.parent / f'mlf-build-runner{exe}'))
    explicit_fused_env = base_env(MLF_BUILD_RUNNER=str(real_runner_fused))
    expected_native_id = 'native-' + lib_jobs[0]['id'][len('library-'):]
    expected_pipelined_ids = []
    for jid in cold_job_ids:
        expected_pipelined_ids.append(jid)
        if jid == lib_jobs[0]['id']:
            expected_pipelined_ids.append(expected_native_id)

    cache_j2 = case / 'j2-cold-cache'
    b_j2 = case / 'build-fused-j2-cold'
    run([manager, '--manifest', root, '--compiler', compiler, '--offline', '--jobs', '2',
         *backend_args, '--locked', '--cache-dir', cache_j2, '--build-dir', b_j2,
         'build', '--crate-layout', 'multi', '--schedule', 'fused', '--link-mode', 'native',
         '--target', 'one', '--target', 'two'], case, env=clean_fused_env)
    rep_j2 = json.loads((b_j2 / 'build-report.json').read_bytes())
    require(rep_j2['scheduler'][0].get('execution') == 'in-process-concurrent',
            f'cold -j 2 fused with clean env must hit in-process-concurrent: {rep_j2["scheduler"][0]}')
    j2_jobs = {j['id']: j for j in rep_j2['scheduler'][0]['jobs']}
    require(j2_jobs[lib_jobs[0]['id']].get('native-pipelined') is True
            and j2_jobs[expected_native_id]['kind'] == 'native'
            and j2_jobs[expected_native_id].get('library') == lib_jobs[0]['id']
            and j2_jobs[expected_native_id]['dependencies'] == [lib_jobs[0]['id']],
            f'cold -j 2 pipelined fused native split edges invalid: {j2_jobs}')
    for tid in ('target-e-one', 'target-e-two'):
        require(j2_jobs[tid].get('checked-dependencies') == [lib_jobs[0]['id']]
                and j2_jobs[tid]['dependencies'] == [lib_jobs[0]['id'], expected_native_id],
                f'cold -j 2 pipelined fused target {tid} deps invalid: {j2_jobs[tid]}')
    j2_primary, j2_native = build_key_map(rep_j2)
    require(sched_job_ids(rep_j2) == expected_pipelined_ids and
            set(j2_primary) == expected_build_ids and set(j2_native) == {expected_native_id} and
            all(j2_primary[jid] == cold_primary[jid] for jid in shared_root_ids),
            f'cold -j 2 pipelined fused job/key set diverged: ids={sched_job_ids(rep_j2)}, native={j2_native}')
    require((b_j2 / f'bin/one{exe}').read_bytes() == one_bytes and
            (b_j2 / f'bin/two{exe}').read_bytes() == two_bytes,
            'cold -j 2 pipelined fused executables must match -j 1 unified fused for both targets')

    # 5b. Independent COLD parallel -j 2 --schedule fused with explicit MLF_BUILD_RUNNER
    #     on the SAME wiped cache_j2 path -> deterministically falls back to external-runner
    #     with legacy 12-job graph, proving crate-mapped primary + native key parity.
    shutil.rmtree(cache_j2)
    b_j2_ext = case / 'build-fused-j2-ext-cold'
    run([manager, '--manifest', root, '--compiler', compiler, '--offline', '--jobs', '2',
         *backend_args, '--locked', '--cache-dir', cache_j2, '--build-dir', b_j2_ext,
         'build', '--crate-layout', 'multi', '--schedule', 'fused', '--link-mode', 'native',
         '--target', 'one', '--target', 'two'], case, env=explicit_fused_env)
    rep_j2_ext = json.loads((b_j2_ext / 'build-report.json').read_bytes())
    require(rep_j2_ext['scheduler'][0].get('execution') == 'external-runner',
            f'cold -j 2 fused with explicit MLF_BUILD_RUNNER must hit external-runner: {rep_j2_ext["scheduler"][0]}')
    j2_ext_primary, j2_ext_native = build_key_map(rep_j2_ext)
    require(sched_job_ids(rep_j2_ext) == cold_job_ids and
            set(j2_ext_primary) == expected_build_ids and set(j2_ext_native) == {lib_jobs[0]['id']} and
            all(j2_ext_primary[jid] == cold_primary[jid] for jid in shared_root_ids) and
            j2_ext_primary == j2_primary and
            j2_ext_native[lib_jobs[0]['id']] == j2_native[expected_native_id],
            f'cold -j 2 external-runner fused job/key set diverged: ext_nat={j2_ext_native}, pipe_nat={j2_native}')
    require((b_j2_ext / f'bin/one{exe}').read_bytes() == one_bytes and
            (b_j2_ext / f'bin/two{exe}').read_bytes() == two_bytes,
            'cold -j 2 external-runner fused executables must match -j 1 unified fused for both targets')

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
            ('missing-target-crates', '2', [], b'invalid worker cached provenance: target-e-one'),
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
                'elif mode == "missing-target-crates":\n'
                '    rp = inv / "jobs/target-e-one/result.json"\n'
                '    data = json.loads(rp.read_text())\n'
                '    del data["result"]["crates"]\n'
                '    rp.write_text(json.dumps(data))\n'
                'PY\n'
            )
            tamper_runner.chmod(tamper_runner.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
            tamper_env = base_env(MLF_BUILD_RUNNER=str(tamper_runner))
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

    # 10. Direct `emlf build --emit checked --steps PLAN SPEC -o PREFIX` parity & fail-closed controls.
    check_checked_plan_steps(compiler, case / 'checked-plan-steps')


def check_artifact_locks(cache):
    # The cache root also holds real scheduler and private query locks. Only
    # published artifact trees and their recursive stamps are lock-free.
    stamps = list(cache.rglob('artifact.json'))
    require(stamps, f'no artifact stamps under {cache}')
    for stamp in stamps:
        files = json.loads(stamp.read_bytes())['files']
        leaked = [name for name in files if name.endswith('.lock')]
        on_disk = list(stamp.parent.rglob('*.lock'))
        require(not leaked and not on_disk, f'{stamp}: lock in stamp {leaked} or on disk {on_disk}')


def check_reserved_outputs(compiler, work, root_spec, plan):
    """Use real emit grammars. Reject aliases before even the first step."""
    emit = [compiler, 'build', '--emit']
    output = work / 'result.o'
    request = work / 'native.json'
    spec = [root_spec, '-o', 'root']
    steps = ['--steps', plan, *spec]
    dep, root = work / 'dep.lock', work / 'root.lock'
    reports = ['--codegen-cache', 'cg', '--query-report']

    def rejected(*args, profile='', reason=b'reserved crate lock'):
        result = run([*emit, *args], work, success=False, env=base_env(MLF_CRATE_PROFILE=str(profile)))
        require(reason in result.stderr, f'{args}: unexpected diagnostic {result.stderr!r}')
        for path in (dep, root, output, work / '-o', work / 'dep.mlfci', work / 'root.mlfco'):
            require(not path.exists(), f'{args}: preflight wrote {path}')

    for target in (root, dep):
        for obj in (output, '-o'):
            rejected('object', '--object', obj, *steps, *reports, target)
        rejected('object', *steps, *reports, target, '--object', output)
        rejected('object', '--object', target, *steps)
        rejected('object', *steps, '--object', target)
        rejected('llvm', *steps, *reports, target)
        rejected('llvm', *steps, profile=target)
        request.write_text(json.dumps(dict(format='mlf-native-request-v1', kind='program',
                                           dependencies='deps', sha256='a' * 64, target='target',
                                           report=target.as_posix())))
        rejected('llvm', *steps, '--native-request', request)
        rejected('object', '--object', output, *steps, '--native-request', request)
    rejected('object', '--object', '-o', *spec, *reports, root)
    rejected('llvm', *spec, profile=root)
    rejected('llvm', *steps, profile='dep.mlfci')
    rejected('llvm', *steps, *reports, 'dep.mlfci')
    rejected('llvm', '--no-incremental', *steps, profile='root.queries')
    require(not (work / 'root.queries').exists(), 'direct preflight created a query report')
    for stage in (['library-object', '--object', output], ['library-llvm']):
        for field in ('contract', 'unfoldings', 'closure'):
            row = dict(format='mlf-native-request-v1', kind='library', identity='b' * 64,
                       contract='contract', unfoldings='table')
            flags = []
            if field == 'closure':
                flags = ['--closure-report', root]
            else:
                row[field] = root.as_posix()
            request.write_text(json.dumps(row))
            rejected(*stage, *spec, '--native-request', request, *flags)
    # No raw -o/--object scan may steal a syntax error from the parser.
    rejected('bogus', *spec, '--object', root, reason=b'Crate compilation')
    rejected('object', '--object', root, *spec, 'extra', reason=b'invalid direct object emission arguments')
    rejected('llvm', *spec, *reports, root, '--no-incremental', '--no-incremental',
             reason=b'Crate compilation')
    rejected('llvm', *spec, *reports, root, '--object', '-Zincremental-verify-ich',
             reason=b'Crate compilation')
    if os.name == 'nt':
        rejected('llvm', *spec, profile='ROOT.LOCK')
    else:
        raw = r'raw\name'
        rejected('llvm', root_spec, '-o', raw, *reports, work / (raw + '.lock'))
        require(not (work / (raw + '.lock')).exists(), 'cold POSIX alias reached checked writer')


def check_output_locks(compiler, work, write_spec, builtin, pack):
    """Compare quiescent publications against independent serial triples."""
    from contextlib import ExitStack, contextmanager
    import time

    work.mkdir()
    prefix = work / 'unit'
    lock = work / 'unit.lock'
    cache = work / 'q'
    private = cache / '.lock'
    checked = [compiler, 'build', '--emit', 'checked']

    def spec(tag, directory, value):
        source = work / f'{tag}.emlf'
        source.write_text(f'module {tag} where\nvalue{tag} :: Int\nvalue{tag} = {value}\n')
        path = work / f'{tag}.spec'
        write_spec(path, tag, '', [(tag, source)], [], directory, builtin)
        return path

    a, b, c = spec('Alpha', cache, 10), spec('Beta', cache, 20), spec('Gamma', work / 'q2', 30)
    plan = work / 'pair.plan'
    plan.write_text(pack(['MLF-CRATE-PLAN-1', pack([pack([a.as_posix(), 'dep'])])]))
    check_reserved_outputs(compiler, work, c, plan)

    def command(path, *options, dest=prefix):
        return [*checked, *options, path, '-o', dest]

    # A cache is known only after decoding its spec. Compare relative
    # spellings before even creating Q, then exercise the same warm cache.
    emit = [compiler, 'build', '--emit']
    names = ['q/.lock']
    if os.name == 'posix':
        (work / 'through').symlink_to(work, target_is_directory=True)
        names.append('through/q/.lock')
    for warm in (False, True):
        if warm:
            run(command(a, dest='seed'), work)
        for name in names:
            args = [a, '-o', 'reserved']
            for flags, profile in [(['llvm', *args], name),
                                   (['llvm', *args, '--codegen-cache', 'cg', '--query-report', name], ''),
                                   (['object', '--object', name, *args], '')]:
                error = run([*emit, *flags], work, success=False, env=base_env(MLF_CRATE_PROFILE=profile))
                require(b'cannot acquire query cache lock' in error.stderr and private.exists() == warm
                        and not (work / 'reserved.mlfco').exists() and not (work / 'reserved.mlfci').exists(),
                        f'published over a reserved cache lock: {flags} {error.stderr!r}')
                if warm:
                    require(not private.stat().st_size, 'modified warm lock')
    if os.name == 'posix':
        (work / 'through').unlink()

    # Do not compare checked publications against each other. Two steps
    # may re-use a cache and may even deliberately recompile one prefix.
    run(command(b, '--steps', plan, dest='shared'), work)
    run(command(b, '--steps', plan, dest='dep'), work)
    require((work / 'dep.mlfci').read_bytes() == (work / 'shared.mlfci').read_bytes(),
            'sequential recompile lost the second publication')
    existing = work / 'dep.mlfci'
    before = existing.read_bytes()
    for extra, profile in [([], 'dep.mlfci'), (['--codegen-cache', 'cg', '--query-report', 'dep.mlfci'], ''),
                           (['--no-incremental'], 'root.queries')]:
        result = run([*emit, 'llvm', '--steps', plan, c, '-o', 'root', *extra], work, success=False,
                     env=base_env(MLF_CRATE_PROFILE=profile))
        require(b'reserved crate lock' in result.stderr and existing.read_bytes() == before
                and not (work / 'root.queries').exists(), 'preflight changed a checked publication')
    if os.name == 'posix':
        for target in ('later', 'later.new'):
            alias = work / target
            os.link(existing, alias)
            result = run([*emit, 'llvm', '--steps', plan, c, '-o', 'root'], work, success=False,
                         env=base_env(MLF_CRATE_PROFILE='later'))
            require(b'reserved crate lock' in result.stderr and existing.read_bytes() == before
                    and existing.samefile(alias), 'post-compile alias of a checked file was accepted')
            alias.unlink()
        report = work / 'root.queries'
        os.link(private, report)
        result = run(command(c, '--steps', plan, dest='root'), work, success=False)
        require(b'cannot acquire query cache lock' in result.stderr and report.samefile(private)
                and not private.stat().st_size and existing.read_bytes() == before, 'missed cross-cache alias')
        report.unlink()
        for original, suffix in [(a, '.queries'), (work / 'Alpha.emlf', '.mlfco.new')]:
            target = work / ('unit' + suffix)
            original_bytes = original.read_bytes()
            os.link(original, target)
            for mode in ([], ['--no-incremental']):
                result = run(command(a, *mode), work, success=False)
                require(b'unsafe crate output path' in result.stderr and target.samefile(original)
                        and original.read_bytes() == original_bytes and not (work / 'unit.mlfci').exists(),
                        f'aliased input was modified: {original}')
            target.unlink()

    def triple():
        report = prefix.with_suffix('.queries')
        return (prefix.with_suffix('.mlfco').read_bytes(), prefix.with_suffix('.mlfci').read_bytes(),
                report.read_bytes() if report.exists() else None)

    def reference(argv):
        run(argv, work)
        cold = triple()
        run(argv, work)
        return {cold, triple()}

    first, second = command(a), command(b, dest='./unit')
    direct, other = command(b, '--no-incremental'), command(c)
    expected = [reference(cmd) for cmd in (first, second, direct, other)]
    require(all(len({next(iter(rows))[i] for rows in (expected[0], expected[1], expected[3])}) == 3
                for i in (0, 1)), 'writer references must distinguish both object and interface')
    require(expected[2] == {(co, ci, None) for co, ci, _ in expected[1]},
            'direct reference must drop the previous report')
    inode = lock.stat()

    @contextmanager
    def child(argv, rendezvous=False, env=None):
        # The parent releases both ready processes together through stdin.
        if rendezvous:
            argv = [sys.executable, '-c', 'import os,sys; print("ready",flush=True); '
                    'sys.stdin.read(1); os.execv(sys.argv[1],sys.argv[1:])', *argv]
        proc = subprocess.Popen(argv, env=base_env() if env is None else env, cwd=work, stdin=subprocess.PIPE,
                                stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        try:
            if rendezvous:
                require(proc.stdout.readline().rstrip(b'\r\n') == b'ready', f'writer barrier failed: {argv}')
            yield proc
        finally:
            if proc.poll() is None:
                proc.kill()
            if proc.stdout is not None and not proc.stdout.closed:
                proc.communicate()

    def finish(proc):
        stdout, stderr = proc.communicate(timeout=45)
        require(proc.returncode == 0, f'{proc.args}: {stdout!r} {stderr!r}')

    for i, rival in enumerate((second, direct, other), 1):
        with child(first, True) as left, child(rival, True) as right:
            for proc in (left, right):
                proc.stdin.write(b'x')
                proc.stdin.flush()
            finish(left)
            finish(right)
        require(triple() in expected[0] | expected[i], f'mixed final publication for writer {i}')
        require(os.path.samestat(lock.stat(), inode), 'prefix lock was replaced')

    (work / 'occupied').mkdir()
    for invalid in ('', 'missing/unit', '.', '..', 'occupied/', 'occupied/.', 'occupied/..'):
        run(command(a, dest=invalid), work, success=False)
    require(not (work / 'missing').exists() and not (work / 'occupied/.lock').exists(),
            'missing parent created or empty leaf accepted')
    # Bare PREFIX is never written by --emit checked: callers may place
    # PREFIX/inference-cache (existing directory) or --object PREFIX beside it.
    occupied_spec = spec('Occupied', work / 'occupied' / 'inference-cache', 77)
    run(command(occupied_spec, dest='occupied'), work)
    require((work / 'occupied.lock').is_file() and (work / 'occupied.mlfci').is_file()
            and (work / 'occupied.mlfco').is_file() and (work / 'occupied.queries').is_file()
            and (work / 'occupied' / 'inference-cache' / '.lock').is_file(),
            'existing directory at bare PREFIX must allow checked publication')
    bare_main_src = work / 'BareMain.emlf'
    bare_main_src.write_text('module Main where\nmain :: IO ()\nmain = putStrLn "42"\n')
    bare_main_spec = work / 'BareMain.spec'
    write_spec(bare_main_spec, 'BareMain', 'Main', [('Main', bare_main_src)], [], cache, builtin)
    run([compiler, 'build', '--emit', 'object', '--object', work / 'bare-obj',
         bare_main_spec, '-o', work / 'bare-obj'], work)
    require((work / 'bare-obj').is_file() and (work / 'bare-obj.lock').is_file()
            and (work / 'bare-obj.mlfci').is_file(), 'bare PREFIX object output was rejected')
    rejected = run([compiler, 'build', '--emit', 'object', '--object', lock, a, '-o', prefix],
                   work, success=False)
    require(b'native object output would replace' in rejected.stderr
            and os.path.samestat(lock.stat(), inode), 'did not protect P from object output')
    stale = work / 'blocked.queries'
    stale.write_bytes(b'previous')
    (work / 'blocked.mlfci').mkdir()
    run(command(a, '--no-incremental', dest='blocked'), work, success=False)
    require(stale.read_bytes() == b'previous', 'failed publication deleted a previous report')
    for name, path in [('public', work / 'public.lock'), ('private', work / 'private-q/.lock')]:
        path.parent.mkdir(exist_ok=True)
        path.write_bytes(b'not a lock')
        source = a if name == 'public' else spec('Private', path.parent, 9)
        run(command(source, dest=name), work, success=False)
        require(path.read_bytes() == b'not a lock' and not (work / (name + '.mlfco')).exists(),
                f'borrowed nonempty lock {path}')
    for name, source in [('manifest', a), ('source', work / 'Alpha.emlf')]:
        reserved = work / (name + '.lock')
        shutil.copyfile(source, reserved)
        path = reserved
        if name == 'source':
            path = work / 'source.spec'
            write_spec(path, 'Alpha', '', [('Alpha', reserved)], [], cache, builtin)
        run(command(path, dest=name), work, success=False)
        require(reserved.read_bytes() == source.read_bytes(), f'overwrote {reserved}')
    if os.name != 'posix':
        return

    import fcntl

    @contextmanager
    def held(path):
        with path.open('r+b') as handle:
            fcntl.lockf(handle, fcntl.LOCK_EX | fcntl.LOCK_NB)
            yield

    observe_wait = sys.platform.startswith('linux') and Path('/proc/locks').is_file()

    def waiting(proc, path):
        # Only an observed wait on this inode proves that the child has
        # advanced past preflight. A fixed sleep cannot establish that.
        st = path.stat()
        key = f'{os.major(st.st_dev):02x}:{os.minor(st.st_dev):02x}:{st.st_ino}'
        deadline = time.monotonic() + 30
        while time.monotonic() < deadline and proc.poll() is None:
            for line in Path('/proc/locks').read_text().splitlines():
                if line.split()[1:7] == ['->', 'POSIX', 'ADVISORY', 'WRITE', str(proc.pid), key]:
                    return line
            time.sleep(.01)
        raise AssertionError(f'{proc.pid} did not wait for {path}')

    root = work / 'root.lock'
    root.touch()
    dep = work / 'dep.lock'
    if observe_wait:
        # Observe explicit release before exit: block the same child on its
        # next P, then take both locks from the completed dependency step.
        with ExitStack() as children:
            with held(root):
                writer = children.enter_context(child(command(c, '--steps', plan, dest='root')))
                row = waiting(writer, root)
                require((work / 'dep.mlfci').is_file(), 'second step started before the first publication')
                with held(dep), held(private):
                    require(writer.poll() is None, 'cannot infer explicit release from process exit')
                    evidence = dict(wait=row, child=writer.pid, parent=os.getpid(),
                                    paths=[str(p) for p in (root, dep, private)],
                                    inodes=[p.stat().st_ino for p in (root, dep, private)])
                    evidence['held'] = [l for l in Path('/proc/locks').read_text().splitlines()
                                        if l.split()[1:5] == ['POSIX', 'ADVISORY', 'WRITE', str(os.getpid())]
                                        and int(l.split()[5].split(':')[-1]) in evidence['inodes']]
                    require(len(evidence['held']) == 3 and writer.poll() is None, 'missing live lock evidence')
                    (work / 'live-release.json').write_text(json.dumps(evidence, indent=2))
            finish(writer)

        # After the first Q was released, create a link while the next
        # step waits on P. Its independent cache must not hide the alias.
        late_report = work / 'root.queries'
        late_report.unlink()
        with ExitStack() as children:
            with held(root):
                writer = children.enter_context(child(command(c, '--steps', plan, dest='root')))
                waiting(writer, root)
                os.link(private, late_report)
            _, error = writer.communicate(timeout=45)
            require(writer.returncode and b'unsafe crate output path' in error and late_report.samefile(private)
                    and not private.stat().st_size, f'missed previously resolved Q: {error!r}')
        late_report.unlink()

        # Introduce an alias only after preflight and P acquisition. The
        # post-compile check must reject it before dispatching the next writer.
        late = work / 'later.json'
        root_q = work / 'q2/.lock'
        for source, target in ((dep, late), (dep, work / 'later.json.new'), (private, late), (existing, late),
                               (root_q, late)):
            with ExitStack() as children:
                with held(root_q):
                    writer = children.enter_context(child([compiler, 'build', '--emit', 'llvm', '--steps',
                                                           plan, c, '-o', 'root', '--codegen-cache', 'cg',
                                                           '--query-report', late]))
                    waiting(writer, root_q)
                    # Closing a second descriptor for root_q would release
                    # our POSIX lock before the alias has been installed.
                    saved = b'' if source == root_q else source.read_bytes()
                    os.link(source, target)
                _, error = writer.communicate(timeout=45)
                reason = b'cannot acquire query cache lock' if source == root_q else b'reserved crate lock'
                require(writer.returncode and reason in error and target.samefile(source)
                        and source.read_bytes() == saved, f'missed late alias: {error!r}')
            target.unlink()

    # The library contract can be written even when code generation is
    # unsupported. Guard it, the optional table and the closure proof,
    # including the temporary file of each atomic writer.
    native_request = work / 'library.json'
    native_request.write_text(json.dumps(dict(format='mlf-native-request-v1', kind='library',
                                              identity='c' * 64, contract='contract', unfoldings='table')))
    for path in ('contract.new', 'table.new', 'closure.new', 'library.o.new'):
        link = work / path
        os.link(root, link)
        result = run([compiler, 'build', '--emit', 'library-object', '--object', 'library.o',
                      a, '-o', 'root', '--native-request', native_request, '--closure-report', 'closure'],
                     work, success=False)
        require(b'reserved crate lock' in result.stderr and link.samefile(root)
                and not root.stat().st_size, f'library staging alias {link}: {result.stderr!r}')
        link.unlink()

    for suffix in ('.mlfco', '.mlfci', '.mlfco.new', '.mlfci.new', '.queries', '.query-profile'):
        target = work / ('q-alias' + suffix)
        os.link(private, target)
        result = run(command(a, dest='q-alias'), work, success=False)
        require(b'cannot acquire query cache lock' in result.stderr and target.samefile(private)
                and not private.stat().st_size, f'Q alias was not rejected: {suffix}')
        target.unlink()
    for fifo in (work / 'pipe.lock', work / 'pipe-q/.lock'):
        fifo.parent.mkdir(exist_ok=True)
        os.mkfifo(fifo)
        source = a if fifo.parent == work else spec('Pipe', fifo.parent, 42)
        run(command(source, dest='pipe' if source == a else 'pipe-private'), work, success=False)
        require(fifo.is_fifo(), 'borrowed a FIFO as lock')
    if observe_wait:
        alias = work / 'alias'
        alias.symlink_to(work, target_is_directory=True)
        with ExitStack() as children:
            with held(lock):
                writer = children.enter_context(child(command(a, dest=alias / 'unit')))
                waiting(writer, lock)
                with held(private), held(builtin.with_suffix('.lock')):
                    pass
            finish(writer)
        alias.unlink()
        with ExitStack() as children:
            with held(private):
                for cmd, env in [(direct, base_env()), (second, base_env(MLF_INCREMENTAL='0'))]:
                    bypass = children.enter_context(child(cmd, env=env))
                    finish(bypass)
                    require(triple() in expected[2], 'direct writer used Q or left queries')
                writer = children.enter_context(child(first))
                waiting(writer, private)
                with held(builtin.with_suffix('.lock')):
                    pass
                follower = children.enter_context(child(direct))
                waiting(follower, lock)
                require(triple() in expected[2], 'blocked writers modified the previous publication')
            finish(writer)
            finish(follower)
            require(triple() in expected[2], 'last direct writer did not clean up under P')
    with held(lock), held(private):
        pass
    run(first, work)
    require(triple() in expected[0] and os.path.samestat(inode, lock.stat()), 'cannot re-enter P')

    # The final component is never followed. Check both alias directions,
    # dangling entries, staging paths and a non-separator POSIX backslash.
    before = triple()
    for suffix in ('.lock', '.mlfco', '.mlfci', '.mlfco.new', '.mlfci.new', '.queries', '.query-profile'):
        stem = 'bad-' + suffix
        link = work / (stem + suffix)
        link.symlink_to(private if suffix == '.lock' else lock)
        run(command(a, dest=stem), work, success=False)
        require(link.is_symlink(), f'overwrote alias {link}')
        link.unlink()
    (work / 'dangling.lock').symlink_to(work / 'absent')
    run(command(a, dest='dangling'), work, success=False)
    require(not (work / 'absent').exists(), 'followed a dangling lock')
    linked = work / 'linked.lock'
    linked.touch()
    os.link(linked, work / 'linked.queries')
    run(command(a, dest='linked'), work, success=False)
    require(linked.read_bytes() == b'' and not (work / 'linked.mlfco').exists(),
            'hard-linked report was not rejected before publication')
    if os.geteuid() != 0:
        readonly = work / 'readonly'
        readonly.mkdir(mode=0o500)
        try:
            run(command(a, dest=readonly / 'unit'), work, success=False)
            require(not list(readonly.iterdir()), 'wrote into read-only output parent')
        finally:
            readonly.chmod(0o700)
    for hard in (False, True):
        q = work / ('hard' if hard else 'soft')
        q.mkdir()
        if hard:
            os.link(lock, q / '.lock')
        else:
            (q / '.lock').symlink_to(lock)
        run(command(spec(q.name.title(), q, 40)), work, success=False)
        require(triple() == before, 'P/Q alias mutated the live output')
    run(command(a, dest=r'raw\name'), work)
    require((work / r'raw\name.lock').is_file(), 'backslash split a POSIX leaf')


def check_checked_plan_steps(compiler, work):
    shared_dir = str(Path(__file__).resolve().parent)
    if shared_dir not in sys.path:
        sys.path.insert(0, shared_dir)
    from artifact_binary_reference import read_document, tree_document
    from artifact_binary_typed import list_values, l, n, s, text, unpack, value_node
    import query_generation

    work.mkdir()
    work = work.resolve()

    def pack(fields):
        return ''.join(f'{len(field)}:{field}' for field in fields)

    def posix(path):
        return Path(path).as_posix()

    def write_spec(spec_path, crate_id, entry, modules, deps, cache_dir, builtin_prefix):
        packed_mods = pack([pack([name, posix(path)]) for name, path in modules])
        packed_deps = pack([posix(dep) for dep in deps])
        spec_path.write_text(
            pack(['MLF-CRATE-1', crate_id, entry, 'false', packed_mods, packed_deps,
                  posix(cache_dir), posix(builtin_prefix)]),
            encoding='utf-8',
        )

    def digest_tree(paths, query_dirs):
        snap = {}
        for p in paths:
            snap[p.relative_to(work).as_posix()] = hashlib.sha256(p.read_bytes()).hexdigest()
        for qdir in query_dirs:
            qfiles = sorted(f for f in qdir.rglob('*.mlfqr') if f.is_file())
            require(bool(qfiles), f'expected non-empty .mlfqr inventory under {qdir}')
            for qf in qfiles:
                snap[qf.relative_to(work).as_posix()] = hashlib.sha256(qf.read_bytes()).hexdigest()
        return snap

    def repin_legacy_infer_scc(cache_dir):
        """Rewrite InferScc payloads to an alternate wire record tag accepted by
        the reader (445->400, 444->443, 400->445) and repin CURRENT so ordinary
        warm builds reuse them while ICH verification rejects them and forces
        re-inference."""
        qdir = query_generation.cache_directory(cache_dir)
        pointer = qdir / 'CURRENT'
        current = text(read_document(pointer.read_bytes(), 6).values()[0])
        gen_path = qdir / 'generations' / (current + '.mlfqg')
        wire = query_generation.Generation(gen_path.read_bytes(), expected_hash=current)
        repin_map = {}
        for key, entry in wire.nodes.items():
            if unpack(key)[0] != 'InferScc':
                continue
            payload = entry['payload']
            require(bool(payload), f'expected InferScc payload in {cache_dir}')
            res_path = qdir / 'results' / (payload + '.mlfqr')
            env_node = read_document(res_path.read_bytes(), 6).values()[0]
            refs, rec = value_node(env_node, 425, 2)
            require(rec[0] == 'node' and rec[1] in (400, 444, 445) and len(rec[2]) == 7,
                    f'expected InferScc 400/444/445 record in {cache_dir}, got {rec[1] if rec[0] == "node" else rec[0]}')
            stage, name, saved, ps, term, bs, uses = rec[2]
            if rec[1] in (444, 445):
                alt_tag = 443 if rec[1] == 444 else 400
                alt_ps = l(*(n(2, xn, value_node(xn, 31, 2)[1]) for xn in list_values(ps)))
            else:
                alt_tag = 445
                alt_ps = l(*(value_node(pair, 2, 2)[0] for pair in list_values(ps)))
            alt_env = n(425, refs, n(alt_tag, stage, name, saved, alt_ps, term, bs, uses))
            raw = tree_document([alt_env], schema=6)
            forged_hash = hashlib.sha256(raw).hexdigest()
            require(forged_hash != payload, f'alternate-tag repin did not change digest for {cache_dir}')
            (qdir / 'results' / (forged_hash + '.mlfqr')).write_bytes(raw)
            repin_map[key] = forged_hash
        require(bool(repin_map), f'no InferScc nodes found in {cache_dir}')
        rows = []
        for row in wire.rows:
            name, result, reads, location = value_node(row, 410, 4)
            edges = []
            for edge in list_values(reads):
                dep, observed = value_node(edge, 2, 2)
                dep_key = text(dep)
                edges.append(n(2, dep, s(repin_map[dep_key]) if dep_key in repin_map else observed))
            row_key = text(name)
            if row_key in repin_map:
                result = s(repin_map[row_key])
                location = n(5, result)
            rows.append(n(410, name, result, l(*edges), location))
        encoded = wire.encode_rows(rows)
        forged_gen = hashlib.sha256(encoded).hexdigest()
        (qdir / 'generations' / (forged_gen + '.mlfqg')).write_bytes(encoded)
        pointer.write_bytes(tree_document([s(forged_gen)], schema=6))

    # Help text advertises checked|llvm --steps.
    tools_help = run([compiler, '--help', 'tools'], work).stdout
    require(b'emlf build --emit checked|llvm --steps PLAN SPEC -o PREFIX' in tools_help,
            'emlf --help tools must document build --emit checked --steps')

    # Three-crate chain: base -> mid -> app (with entry Main).
    src = work / 'src'
    src.mkdir()
    base_src = src / 'Base.emlf'
    mid_src = src / 'Mid.emlf'
    app_src = src / 'Main.emlf'
    base_src.write_text('module Base (seed) where\nseed :: Int\nseed = 39\n', encoding='utf-8')
    mid_src.write_text('module Mid (bump) where\nimport Base (seed)\nbump :: Int -> Int\nbump x = seed + x\n', encoding='utf-8')
    app_src.write_text('module Main where\nimport Mid (bump)\nmain = printInt (bump 3)\n', encoding='utf-8')

    out = work / 'crates'
    out.mkdir()
    builtin_prefix = work / 'builtin/unit'
    base_dir, mid_dir, app_dir = out / 'base', out / 'mid', out / 'app'
    for d in (base_dir, mid_dir, app_dir):
        d.mkdir()
    base_q, mid_q, app_q = base_dir / 'queries', mid_dir / 'queries', app_dir / 'queries'
    base_pre, mid_pre, app_pre = base_dir / 'unit', mid_dir / 'unit', app_dir / 'unit'
    base_spec, mid_spec, app_spec = base_dir / 'crate.spec', mid_dir / 'crate.spec', app_dir / 'crate.spec'

    write_spec(base_spec, 'p0-base/0.1.0/library', '', [('Base', base_src)],
               [], base_q, builtin_prefix)
    write_spec(mid_spec, 'p0-mid/0.1.0/library', '', [('Mid', mid_src)],
               [f'{posix(base_pre)}.mlfci'], mid_q, builtin_prefix)
    write_spec(app_spec, 'p0-app/0.1.0/target-main', 'Main', [('Main', app_src)],
               [f'{posix(mid_pre)}.mlfci'], app_q, builtin_prefix)

    plan_file = out / 'build.plan'
    plan_file.write_text(
        pack(['MLF-CRATE-PLAN-1', pack([pack([posix(base_spec), posix(base_pre)]),
                                        pack([posix(mid_spec), posix(mid_pre)])])]),
        encoding='utf-8',
    )
    artifact_paths = [
        Path(f'{pre}{ext}')
        for pre in (base_pre, mid_pre, app_pre)
        for ext in ('.mlfci', '.mlfco', '.queries')
    ]
    query_dirs = [base_q, mid_q, app_q]

    def clean_outputs(clear_caches):
        for p in artifact_paths:
            if p.exists():
                p.unlink()
        if clear_caches:
            for qd in query_dirs:
                if qd.exists():
                    shutil.rmtree(qd)
            if (work / 'builtin').exists():
                shutil.rmtree(work / 'builtin')

    # 1. Standalone 3-process cold + warm baselines at identical paths.
    run([compiler, 'build', '--emit', 'checked', base_spec, '-o', base_pre], work)
    run([compiler, 'build', '--emit', 'checked', mid_spec, '-o', mid_pre], work)
    run([compiler, 'build', '--emit', 'checked', app_spec, '-o', app_pre], work)
    for pre in (base_pre, mid_pre, app_pre):
        rep = json.loads(Path(f'{pre}.queries').read_bytes())
        require(rep['inferred_groups'] > 0 and rep['reused_groups'] == 0,
                f'expected cold standalone queries for {pre}: {rep}')
    cold_standalone = digest_tree(artifact_paths, query_dirs)

    clean_outputs(clear_caches=False)
    run([compiler, 'build', '--emit', 'checked', base_spec, '-o', base_pre], work)
    run([compiler, 'build', '--emit', 'checked', mid_spec, '-o', mid_pre], work)
    run([compiler, 'build', '--emit', 'checked', app_spec, '-o', app_pre], work)
    for pre in (base_pre, mid_pre, app_pre):
        rep = json.loads(Path(f'{pre}.queries').read_bytes())
        require(rep['inferred_groups'] == 0 and rep['reused_groups'] > 0,
                f'expected warm standalone queries for {pre}: {rep}')
    warm_standalone = digest_tree(artifact_paths, query_dirs)

    # 2. Cold 1-process `--emit checked --steps`: 100% byte parity with cold standalone.
    clean_outputs(clear_caches=True)
    run([compiler, 'build', '--emit', 'checked', '--steps', plan_file, app_spec, '-o', app_pre], work)
    cold_planned = digest_tree(artifact_paths, query_dirs)
    require(cold_planned == cold_standalone,
            'cold `build --emit checked --steps` artifacts/queries differ from standalone `build --emit checked`')
    require(run([compiler, '--run-crate', f'{app_pre}.mlfci'], work).stdout == b'42\n',
            'planned checked root did not execute to 42')

    # 3. Warm 1-process `--emit checked --steps`: 100% byte parity (including .queries & .mlfqr) with warm standalone.
    clean_outputs(clear_caches=False)
    run([compiler, 'build', '--emit', 'checked', '--steps', plan_file, app_spec, '-o', app_pre], work)
    for pre in (base_pre, mid_pre, app_pre):
        rep = json.loads(Path(f'{pre}.queries').read_bytes())
        require(rep['inferred_groups'] == 0 and rep['reused_groups'] > 0,
                f'expected warm planned queries for {pre}: {rep}')
    warm_planned = digest_tree(artifact_paths, query_dirs)
    require(warm_planned == warm_standalone,
            'warm `build --emit checked --steps` artifacts/queries differ from warm standalone `build --emit checked`')

    # 4. `-Zincremental-verify-ich` observably verifies ICH on both plan steps and root
    #    across all three flag positions, while non-ICH warm runs reuse legacy 400/443 payloads.
    for qd in query_dirs:
        repin_legacy_infer_scc(qd)
    clean_outputs(clear_caches=False)
    run([compiler, 'build', '--emit', 'checked', '--steps', plan_file, app_spec, '-o', app_pre], work)
    for pre in (base_pre, mid_pre, app_pre):
        rep = json.loads(Path(f'{pre}.queries').read_bytes())
        require(rep['inferred_groups'] == 0 and rep['reused_groups'] > 0,
                f'ordinary warm planned build did not reuse legacy 400/443 payload for {pre}: {rep}')

    verify_argvs = (
        [compiler, '-Zincremental-verify-ich', 'build', '--emit', 'checked', '--steps', plan_file, app_spec, '-o', app_pre],
        [compiler, 'build', '--emit', 'checked', '-Zincremental-verify-ich', '--steps', plan_file, app_spec, '-o', app_pre],
        [compiler, 'build', '--emit', 'checked', '--steps', plan_file, app_spec, '-o', app_pre, '-Zincremental-verify-ich'],
    )
    for idx, argv in enumerate(verify_argvs):
        if idx > 0:
            for qd in query_dirs:
                repin_legacy_infer_scc(qd)
        clean_outputs(clear_caches=False)
        run(argv, work)
        for pre in (base_pre, mid_pre, app_pre):
            rep = json.loads(Path(f'{pre}.queries').read_bytes())
            require(rep['inferred_groups'] > 0 and rep['reused_groups'] == 0,
                    f'verify-ich did not reject legacy payload and re-infer {pre} for {argv}: {rep}')
            for ext in ('.mlfci', '.mlfco'):
                rel = Path(f'{pre}{ext}').relative_to(work).as_posix()
                require(hashlib.sha256(Path(f'{pre}{ext}').read_bytes()).hexdigest() == cold_standalone[rel],
                        f'verify-ich re-inferred {rel} diverged from baseline')
        require(run([compiler, '--run-crate', f'{app_pre}.mlfci'], work).stdout == b'42\n',
                f'verify-ich planned run failed: {argv}')

    # Restored canonical caches reuse cleanly under `-Zincremental-verify-ich`.
    clean_outputs(clear_caches=False)
    run(verify_argvs[0], work)
    for pre in (base_pre, mid_pre, app_pre):
        rep = json.loads(Path(f'{pre}.queries').read_bytes())
        require(rep['inferred_groups'] == 0 and rep['reused_groups'] > 0,
                f'verify-ich did not reuse canonical warm cache for {pre}: {rep}')
        for ext in ('.mlfci', '.mlfco', '.queries'):
            rel = Path(f'{pre}{ext}').relative_to(work).as_posix()
            require(hashlib.sha256(Path(f'{pre}{ext}').read_bytes()).hexdigest() == warm_standalone[rel],
                    f'canonical warm verify-ich {rel} diverged from warm standalone baseline')

    # 5. Empty plan (0 steps) compiles the root crate cleanly.
    empty_plan = out / 'empty.plan'
    empty_plan.write_text(pack(['MLF-CRATE-PLAN-1', pack([])]), encoding='utf-8')
    solo_dir = work / 'solo'
    solo_dir.mkdir()
    solo_spec = solo_dir / 'crate.spec'
    solo_pre = solo_dir / 'unit'
    write_spec(solo_spec, 'p0-solo/0.1.0/library', '', [('Base', base_src)],
               [], solo_dir / 'queries', builtin_prefix)
    run([compiler, 'build', '--emit', 'checked', '--steps', empty_plan, solo_spec, '-o', solo_pre], work)
    require(Path(f'{solo_pre}.mlfci').is_file() and Path(f'{solo_pre}.mlfco').is_file(),
            'empty plan did not emit checked artifacts for root spec')

    # 6. Fail-closed negative controls: malformed plan, bad CLI arity/flags/empty args,
    #    missing/directory plan, and failing step.
    bad_plan = out / 'bad.plan'
    for label, content, expect_err in (
        ('bad-framing', 'not-a-plan', b'malformed module artifact framing'),
        ('bad-header', pack(['WRONG-PLAN-HEADER', pack([])]), b'invalid crate plan'),
        ('bad-row', pack(['MLF-CRATE-PLAN-1', pack([pack([posix(base_spec)])])]), b'invalid crate plan row'),
        ('empty-field', pack(['MLF-CRATE-PLAN-1', pack([pack(['', posix(base_pre)])])]),
         b'empty crate plan specification or output'),
    ):
        bad_plan.write_text(content, encoding='utf-8')
        rej = run([compiler, 'build', '--emit', 'checked', '--steps', bad_plan, app_spec, '-o', app_pre],
                  work, success=False)
        require(expect_err in rej.stderr, f'{label}: expected {expect_err!r}, got {rej.stderr!r}')

    clean_outputs(clear_caches=False)
    for bad_argv in (
        [compiler, 'build', '--emit', 'checked', '--steps', plan_file],
        [compiler, 'build', '--emit', 'checked', '--steps', plan_file, app_spec],
        [compiler, '-Zincremental-verify-ich', 'build', '--emit', 'checked',
         '-Zincremental-verify-ich', '--steps', plan_file, app_spec, '-o', app_pre],
        [compiler, '-Zincremental-verify-ich', 'build', '--emit', 'checked',
         '--steps', plan_file, app_spec, '-o', app_pre, '-Zincremental-verify-ich'],
        [compiler, 'build', '--emit', 'checked', '--steps', plan_file, app_spec, '-o', '-Zincremental-verify-ich'],
        [compiler, '-Zincremental-verify-ich', 'build', '--emit', 'checked',
         '--steps', plan_file, app_spec, '-o', '-Zincremental-verify-ich'],
        [compiler, 'build', '--emit', 'checked', '-Zincremental-verify-ich',
         '--steps', plan_file, app_spec, '-o', '-Zincremental-verify-ich'],
        [compiler, 'build', '--emit', 'checked', '--steps', plan_file, app_spec, '-o', ''],
        [compiler, '-Zincremental-verify-ich', 'build', '--emit', 'checked',
         '--steps', plan_file, app_spec, '-o', ''],
        [compiler, 'build', '--emit', 'checked', '--steps', '', app_spec, '-o', app_pre],
        [compiler, 'build', '--emit', 'checked', '--steps', plan_file, '', '-o', app_pre],
        [compiler, 'build', '--emit', 'checked', '--steps', '-Zincremental-verify-ich', app_spec, '-o', app_pre],
        [compiler, 'build', '--emit', 'checked', '--steps', plan_file, '-Zincremental-verify-ich', '-o', app_pre],
        [compiler, 'build', '--emit', 'checked', '--steps', plan_file, app_spec, '-o', '--steps'],
    ):
        rej = run(bad_argv, work, success=False)
        require(b'Crate compilation' in rej.stderr, f'bad checked --steps args did not emit usage: {bad_argv}')
        require(not any(p.exists() for p in artifact_paths),
                f'bad checked --steps args must not start plan steps: {bad_argv}')
        require(not any((work / ext).exists() for ext in ('.mlfci', '.mlfco', '.queries')),
                f'bad checked --steps args wrote empty-prefix artifacts in cwd: {bad_argv}')

    missing_plan = out / 'missing.plan'
    for label, plan_arg in (('missing', missing_plan), ('directory', out)):
        rej_missing = run([compiler, 'build', '--emit', 'checked', '--steps', plan_arg, app_spec, '-o', app_pre],
                          work, success=False)
        require(b'crate plan does not exist:' in rej_missing.stderr,
                f'{label} plan gave wrong stderr: {rej_missing.stderr!r}')

    fail_dir = work / 'fail-step'
    fail_dir.mkdir()
    bad_src = fail_dir / 'Bad.emlf'
    bad_src.write_text('module Bad where\nbroken :: Int\nbroken = True\n', encoding='utf-8')
    bad_spec = fail_dir / 'bad.spec'
    bad_pre = fail_dir / 'bad'
    skipped_spec = fail_dir / 'skipped.spec'
    skipped_pre = fail_dir / 'skipped'
    root_fail_pre = fail_dir / 'root'
    write_spec(bad_spec, 'p0-bad/0.1.0/library', '', [('Bad', bad_src)],
               [], fail_dir / 'bad-q', builtin_prefix)
    write_spec(skipped_spec, 'p0-skip/0.1.0/library', '', [('Base', base_src)],
               [], fail_dir / 'skip-q', builtin_prefix)
    fail_plan = fail_dir / 'fail.plan'
    fail_plan.write_text(
        pack(['MLF-CRATE-PLAN-1', pack([pack([posix(bad_spec), posix(bad_pre)]),
                                        pack([posix(skipped_spec), posix(skipped_pre)])])]),
        encoding='utf-8',
    )
    rej_step = run([compiler, 'build', '--emit', 'checked', '--steps', fail_plan, base_spec, '-o', root_fail_pre],
                   work, success=False)
    require(bool(rej_step.stderr.strip())
            and not Path(f'{skipped_pre}.mlfci').exists()
            and not Path(f'{root_fail_pre}.mlfci').exists(),
            'failing step in checked plan did not abort before subsequent steps and root')

    # 7. Wave 2A `--no-incremental` / `MLF_INCREMENTAL=0`: exact `.mlfci`/`.mlfco` byte parity,
    #    zero `.queries` and zero query-graph directory/lock creation, CLI > env precedence,
    #    delete-source + delete-cache standalone `--run-crate` & `--emit object --interface`,
    #    and fail-closed conflict / duplicate / invalid-env controls.
    clean_env = base_env()
    env_noinc = base_env(MLF_INCREMENTAL='0')
    env_inc = base_env(MLF_INCREMENTAL='1')
    env_bad = base_env(MLF_INCREMENTAL='false')

    require(b'--no-incremental' in tools_help and b'MLF_INCREMENTAL=0' in tools_help,
            'emlf --help tools must document --no-incremental and MLF_INCREMENTAL=0')

    # Put regular files where query caches would live to prove --no-incremental never touches them.
    noinc_dir = work / 'noinc'
    noinc_dir.mkdir()
    nb_pre, nm_pre, na_pre = noinc_dir / 'base', noinc_dir / 'mid', noinc_dir / 'app'
    nb_blk, nm_blk, na_blk = noinc_dir / 'base-q-file', noinc_dir / 'mid-q-file', noinc_dir / 'app-q-file'
    for blk in (nb_blk, nm_blk, na_blk):
        blk.write_text('blocked-cache-sentinel', encoding='utf-8')
    nb_spec, nm_spec, na_spec = noinc_dir / 'base.spec', noinc_dir / 'mid.spec', noinc_dir / 'app.spec'
    write_spec(nb_spec, 'p0-base/0.1.0/library', '', [('Base', base_src)], [], nb_blk, builtin_prefix)
    write_spec(nm_spec, 'p0-mid/0.1.0/library', '', [('Mid', mid_src)], [f'{posix(nb_pre)}.mlfci'], nm_blk, builtin_prefix)
    write_spec(na_spec, 'p0-app/0.1.0/target-main', 'Main', [('Main', app_src)], [f'{posix(nm_pre)}.mlfci'], na_blk, builtin_prefix)
    noinc_plan = noinc_dir / 'build.plan'
    noinc_plan.write_text(
        pack(['MLF-CRATE-PLAN-1', pack([pack([posix(nb_spec), posix(nb_pre)]),
                                        pack([posix(nm_spec), posix(nm_pre)])])]),
        encoding='utf-8',
    )

    def clear_noinc():
        for pre in (nb_pre, nm_pre, na_pre):
            for ext in ('.mlfci', '.mlfco', '.queries', '.query-profile'):
                p = Path(f'{pre}{ext}')
                if p.exists():
                    p.unlink()

    def verify_noinc_outputs(label):
        pairs = ((base_pre, nb_pre), (mid_pre, nm_pre), (app_pre, na_pre))
        for ref_pre, got_pre in pairs:
            require(not Path(f'{got_pre}.queries').exists(),
                    f'{label}: unexpected .queries written at {got_pre}.queries')
            for ext in ('.mlfci', '.mlfco'):
                got_path = Path(f'{got_pre}{ext}')
                require(got_path.is_file(), f'{label}: missing {got_path}')
                ref_rel = Path(f'{ref_pre}{ext}').relative_to(work).as_posix()
                got_sha = hashlib.sha256(got_path.read_bytes()).hexdigest()
                # Note: mid/app embed upstream .mlfci path strings, so verify exact bytes on base
                # and verify at identical base_pre/mid_pre/app_pre paths below.
                if ref_pre == base_pre:
                    require(got_sha == cold_standalone[ref_rel], f'{label}: base {ext} hash mismatch')
        for blk in (nb_blk, nm_blk, na_blk):
            require(blk.is_file() and blk.read_text(encoding='utf-8') == 'blocked-cache-sentinel',
                    f'{label}: cache path was unexpectedly modified: {blk}')

    # 7a. Blocked cache paths prove zero QueryGraph/mkdir/lock touches across CLI + env variants.
    for label, argv, env in (
        ('steps --no-incremental prefix', [compiler, 'build', '--emit', 'checked', '--no-incremental', '--steps', noinc_plan, na_spec, '-o', na_pre], clean_env),
        ('steps --no-incremental mid', [compiler, 'build', '--emit', 'checked', '--steps', noinc_plan, '--no-incremental', na_spec, '-o', na_pre], clean_env),
        ('steps --no-incremental suffix', [compiler, 'build', '--emit', 'checked', '--steps', noinc_plan, na_spec, '-o', na_pre, '--no-incremental'], clean_env),
        ('build --no-incremental --emit', [compiler, 'build', '--no-incremental', '--emit', 'checked', '--steps', noinc_plan, na_spec, '-o', na_pre], clean_env),
        ('steps MLF_INCREMENTAL=0', [compiler, 'build', '--emit', 'checked', '--steps', noinc_plan, na_spec, '-o', na_pre], env_noinc),
        ('CLI --no-incremental overrides MLF_INCREMENTAL=1', [compiler, 'build', '--emit', 'checked', '--no-incremental', '--steps', noinc_plan, na_spec, '-o', na_pre], env_inc),
    ):
        clear_noinc()
        run(argv, work, env=env)
        verify_noinc_outputs(label)

    # 7b. Identical-path 6/6 `.mlfci`/`.mlfco` byte parity vs cold_standalone (standalone & --steps).
    for label, mode_cmds, env in (
        ('standalone --no-incremental',
         [[compiler, 'build', '--emit', 'checked', '--no-incremental', base_spec, '-o', base_pre],
          [compiler, 'build', '--emit', 'checked', mid_spec, '-o', mid_pre, '--no-incremental'],
          [compiler, 'build', '--no-incremental', '--emit', 'checked', app_spec, '-o', app_pre]],
         clean_env),
        ('steps --no-incremental identical paths',
         [[compiler, 'build', '--emit', 'checked', '--no-incremental', '--steps', plan_file, app_spec, '-o', app_pre]],
         clean_env),
        ('steps MLF_INCREMENTAL=0 identical paths',
         [[compiler, 'build', '--emit', 'checked', '--steps', plan_file, app_spec, '-o', app_pre]],
         env_noinc),
    ):
        clean_outputs(clear_caches=True)
        for cmd in mode_cmds:
            run(cmd, work, env=env)
        for qd in query_dirs:
            require(not qd.exists(), f'{label}: query cache directory must not be created: {qd}')
        for pre in (base_pre, mid_pre, app_pre):
            require(not Path(f'{pre}.queries').exists(), f'{label}: unexpected {pre}.queries')
            for ext in ('.mlfci', '.mlfco'):
                rel = Path(f'{pre}{ext}').relative_to(work).as_posix()
                got_sha = hashlib.sha256(Path(f'{pre}{ext}').read_bytes()).hexdigest()
                require(got_sha == cold_standalone[rel], f'{label}: {rel} bytes differ from incremental cold baseline')

    # 7c. CLI `-Zincremental-verify-ich` overrides `MLF_INCREMENTAL=0` and runs incremental mode.
    clean_outputs(clear_caches=True)
    run([compiler, '-Zincremental-verify-ich', 'build', '--emit', 'checked', '--steps', plan_file, app_spec, '-o', app_pre],
        work, env=env_noinc)
    for pre in (base_pre, mid_pre, app_pre):
        require(Path(f'{pre}.queries').is_file(), f'-Zincremental-verify-ich under MLF_INCREMENTAL=0 must emit {pre}.queries')
    for qd in query_dirs:
        require((qd / 'query-graph-v3' / 'CURRENT').is_file(),
                f'-Zincremental-verify-ich under MLF_INCREMENTAL=0 must publish query graph in {qd}')

    # 7d. Fail-closed negative controls: conflict with -Zincremental-verify-ich, duplicate, bad position, invalid env.
    clean_outputs(clear_caches=True)
    for bad_argv, env, expect_sub in (
        ([compiler, 'build', '--emit', 'checked', '--no-incremental', '-Zincremental-verify-ich', '--steps', plan_file, app_spec, '-o', app_pre],
         clean_env, b'cannot be combined'),
        ([compiler, '-Zincremental-verify-ich', 'build', '--emit', 'checked', '--no-incremental', '--steps', plan_file, app_spec, '-o', app_pre],
         clean_env, b'cannot be combined'),
        ([compiler, '-Zincremental-verify-ich', 'build', '--no-incremental', '--emit', 'checked', base_spec, '-o', base_pre],
         clean_env, b'cannot be combined'),
        ([compiler, 'build', '--no-incremental', '--emit', 'checked', '--no-incremental', base_spec, '-o', base_pre],
         clean_env, b'Crate compilation'),
        ([compiler, 'build', '--emit', 'checked', '--no-incremental', base_spec, '-o', base_pre, '--no-incremental'],
         clean_env, b'Crate compilation'),
        ([compiler, 'build', '--emit', 'checked', '--steps', '--no-incremental', app_spec, '-o', app_pre],
         clean_env, b'Crate compilation'),
        ([compiler, 'build', '--emit', 'llvm', base_spec, '-o', '--no-incremental'],
         clean_env, b'Crate compilation'),
        ([compiler, 'build', '--emit', 'llvm', '--steps', '--no-incremental', app_spec, '-o', app_pre],
         clean_env, b'Crate compilation'),
        ([compiler, 'build', '--emit', 'llvm', '--interface', f'{na_pre}.mlfci', '--no-incremental'],
         clean_env, b'Crate compilation'),
        ([compiler, 'build', '--emit', 'object', '--no-incremental', '--object', out / 'bad.o', '--interface', f'{na_pre}.mlfci'],
         clean_env, b'only valid when compiling from a crate spec'),
        ([compiler, 'build', '--emit', 'object', '--no-incremental', '--object', out / 'bad.o', '--steps', plan_file, '--interface', f'{na_pre}.mlfci'],
         clean_env, b'only valid when compiling from a crate spec'),
        ([compiler, 'build', '--emit', 'object', '--object', out / 'bad.o', '--steps', plan_file, '--interface', f'{na_pre}.mlfci'],
         clean_env, b'invalid direct object emission arguments'),
        ([compiler, 'build', '--no-incremental', '--emit', 'object', '--object', out / 'bad.o', base_spec, '-o', '-Zincremental-verify-ich'],
         clean_env, b'invalid option value'),
        ([compiler, 'build', '--emit', 'checked', '--steps', plan_file, '--no-incremental', '-o', app_pre],
         clean_env, b'Crate compilation'),
        ([compiler, 'build', '--emit', 'checked', '--steps', plan_file, app_spec, '-o', '--no-incremental'],
         clean_env, b'Crate compilation'),
        ([compiler, 'build', '--emit', 'checked', '--no-incremental', '-o', base_pre],
         clean_env, b'Crate compilation'),
        ([compiler, 'build', '--emit', 'checked', base_spec, '-o', '--no-incremental'],
         clean_env, b'Crate compilation'),
        ([compiler, 'build', '--emit', 'checked', '--steps', plan_file, app_spec, '-o', app_pre],
         env_bad, b'invalid MLF_INCREMENTAL'),
        ([compiler, 'build', '--emit', 'llvm', '--interface', f'{na_pre}.mlfci'],
         env_bad, b'invalid MLF_INCREMENTAL'),
        ([compiler, 'build', '--emit', 'object', '--object', out / 'bad-env.o', '--interface', f'{na_pre}.mlfci'],
         env_bad, b'invalid MLF_INCREMENTAL'),
    ):
        rej = run(bad_argv, work, success=False, env=env)
        require(expect_sub in rej.stderr, f'expected {expect_sub!r} for {bad_argv}, got {rej.stderr!r}')
        require(not any(p.exists() for p in artifact_paths), f'rejected command wrote artifacts: {bad_argv}')
        require(not (work / '--no-incremental.mlfci').exists()
                and not (work / '--no-incremental.queries').exists()
                and not (work / '-Zincremental-verify-ich.mlfci').exists(),
                f'rejected command wrote reserved-flag artifacts: {bad_argv}')

    # P2-1 & R2 P1-2: Overwriting an existing incremental prefix with --no-incremental without pre-cleaning
    # removes stale PREFIX.queries after publishing the updated .mlfci/.mlfco (including relative leading-dash
    # prefixes like `-unit`), and fails closed before publishing if PREFIX.queries is a directory.
    clean_outputs(clear_caches=True)
    run([compiler, 'build', '--emit', 'checked', base_spec, '-o', base_pre], work, env=clean_env)
    require(Path(f'{base_pre}.queries').is_file(), 'incremental baseline must write base.queries')
    run([compiler, 'build', '--emit', 'checked', '--no-incremental', base_spec, '-o', base_pre], work, env=clean_env)
    require(not Path(f'{base_pre}.queries').exists(),
            '--no-incremental overwrite of existing prefix must remove stale .queries')
    for ext in ('.mlfci', '.mlfco'):
        rel = Path(f'{base_pre}{ext}').relative_to(work).as_posix()
        require(hashlib.sha256(Path(f'{base_pre}{ext}').read_bytes()).hexdigest() == cold_standalone[rel],
                f'--no-incremental overwrite {rel} bytes differ from baseline')
    dash_dir = work / 'dash-prefix'
    dash_dir.mkdir()
    run([compiler, 'build', '--emit', 'checked', base_spec, '-o', '-unit'], dash_dir, env=clean_env)
    require((dash_dir / '-unit.queries').is_file(), 'incremental compile with relative -unit prefix must write -unit.queries')
    run([compiler, 'build', '--emit', 'checked', '--no-incremental', base_spec, '-o', '-unit'], dash_dir, env=clean_env)
    require(not (dash_dir / '-unit.queries').exists(),
            '--no-incremental overwrite of relative -unit prefix must remove stale -unit.queries')
    for ext in ('.mlfci', '.mlfco'):
        rel = Path(f'{base_pre}{ext}').relative_to(work).as_posix()
        require(hashlib.sha256((dash_dir / f'-unit{ext}').read_bytes()).hexdigest() == cold_standalone[rel],
                f'--no-incremental overwrite of -unit{ext} bytes differ from baseline')
    dir_q = dash_dir / 'dir-q.queries'
    dir_q.mkdir()
    rej_dir_q = run([compiler, 'build', '--emit', 'checked', '--no-incremental', base_spec, '-o', 'dir-q'],
                    dash_dir, success=False, env=clean_env)
    require(b'stale query report path is a directory' in rej_dir_q.stderr,
            f'expected directory-at-.queries failure, got {rej_dir_q.stderr!r}')
    require(dir_q.is_dir() and not (dash_dir / 'dir-q.mlfci').exists() and not (dash_dir / 'dir-q.mlfco').exists(),
            'directory at PREFIX.queries must stay intact and prevent artifact publication')

    require((dash_dir / '-unit.lock').is_file(), 'relative leading-dash lock was deleted')
    check_output_locks(compiler, work / 'prefix-locks', write_spec, builtin_prefix, pack)

    # 7e. Standalone execution, `--emit llvm --interface` under MLF_INCREMENTAL=0 (P1-5 positive),
    #     and `--emit object --interface` after deleting ALL sources & query caches.
    clean_outputs(clear_caches=True)
    run([compiler, 'build', '--emit', 'checked', '--no-incremental', '--steps', plan_file, app_spec, '-o', app_pre],
        work, env=clean_env)
    shutil.rmtree(src)
    for qd in query_dirs:
        require(not qd.exists(), f'unexpected query dir before delete-source check: {qd}')
    require(run([compiler, '--run-crate', f'{app_pre}.mlfci'], work, env=clean_env).stdout == b'42\n',
            'non-incremental checked artifacts failed --run-crate after deleting sources')
    llvm_env_res = run([compiler, 'build', '--emit', 'llvm', '--interface', f'{app_pre}.mlfci'], work, env=env_noinc)
    require(b'define ' in llvm_env_res.stdout, 'MLF_INCREMENTAL=0 must allow --emit llvm --interface')
    obj_out = work / 'noinc-app.o'
    run([compiler, 'build', '--emit', 'object', '--object', obj_out, '--interface', f'{app_pre}.mlfci'],
        work, env=clean_env)
    require(obj_out.is_file() and obj_out.stat().st_size > 0,
            'non-incremental checked artifacts failed --emit object --interface after deleting sources')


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
    clean_env = base_env(drop=('MLF_BUILD_RUNNER',))
    real_runner = Path(os.environ.get('MLF_BUILD_RUNNER') or str(manager.parent / f'mlf-build-runner{exe}'))
    require(real_runner.is_file(), f'missing mlf-build-runner beside manager: {real_runner}')
    explicit_runner_env = base_env(MLF_BUILD_RUNNER=str(real_runner))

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

    def single_slot(outcome):
        slots = outcome['admitted_slots']
        require(slots == min(outcome['jobs'], max(1, (outcome['memory_budget_mib'] - 1024) // 1792)),
                f'unexpected admission: {outcome}')
        require(int(bool(outcome['tasks'])) <= outcome['maximum_parallel_jobs'] <= slots,
                f'parallelism exceeded admission: {outcome}')
        return slots == 1

    def check_unstarted(inv, tasks, identities):
        # Only failures and already active cancellations seed blocking. On a
        # single slot the independent branch never starts, including its tail.
        for identity in identities:
            task = tasks[identity]
            directory = inv / 'jobs' / identity
            require(task['state'] == 'cancelled' and task['exit_code'] == 125 and task['pid'] == 0
                    and task['started_seconds'] == task['finished_seconds'] == 0
                    and not (directory / 'result.json').exists() and not (directory / 'build-report.json').exists(),
                    f'unstarted branch must be cancelled without worker receipts: {task}')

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
        if expected_exec == 'in-process-concurrent' and single_slot(outcome):
            spans = sorted((t['started_seconds'], t['finished_seconds']) for t in tasks)
            require(all(end <= start for (_, end), (start, _) in zip(spans, spans[1:])),
                    f'single-slot tasks overlapped: {spans}')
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
    #    PLUS bidirectional warm-hit cross-check (j1 -> j4 and j4 -> j1)
    #    PLUS P1-2/P2 raw byte-for-byte parity of library native artifact.json & files (zero native-request.json).
    shared_abs_cache = case / 'det-cache'
    cold_digests = {}
    cold_native_snapshots = {}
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
        check_artifact_locks(shared_abs_cache)
        _, outcome = check_evidence_common(rep, jobs_arg, expect_external_runner=False)
        require(0 < outcome['maximum_parallel_jobs'] <= jobs_arg,
                f'{label}: maximum_parallel_jobs out of range: {outcome}')
        if jobs_arg > 1:
            compiled_pids = [t['pid'] for t in outcome['tasks'] if t['pid'] > 0]
            require(bool(compiled_pids), f'{label}: compiled tasks must record nonzero child command PIDs')
            native_jobs = [j for j in rep['scheduler'][0]['jobs'] if j['kind'] == 'native']
            require(len(native_jobs) == 3, f'{label}: expected 3 pipelined native jobs (lib-a, lib-b, lib-c), got {native_jobs}')
        else:
            require(not any(j['kind'] == 'native' for j in rep['scheduler'][0]['jobs']),
                    f'{label}: j=1 must retain unsplit graph')
        # Snapshot every native crate library artifact directory (raw artifact.json + all files)
        native_rows = [r for r in rep['builds'] if r['kind'] == 'native crate library']
        require(len(native_rows) == 3, f'{label}: expected 3 native crate library builds, got {native_rows}')
        snap = {}
        for row in native_rows:
            k = row['key']
            adir = shared_abs_cache / k
            require(not (adir / 'native-request.json').exists(),
                    f'{label}: library cache dir {adir} must not contain native-request.json')
            file_map = {
                str(p.relative_to(adir)): p.read_bytes()
                for p in sorted(adir.rglob('*')) if p.is_file()
            }
            snap[k] = file_map
        cold_native_snapshots[label] = snap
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
        check_artifact_locks(shared_abs_cache)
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
    require(cold_native_snapshots['j1-split'] == cold_native_snapshots['j4-split'] == cold_native_snapshots['j4-fused'],
            'P1-2/P2 violation: native library cache artifacts (including raw artifact.json) differed between j1 retained and j4 pipelined')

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
        executables={'solo': {'main': 'Main.emlf'}, 'check-target-demo': {'main': 'Main.emlf'}},
    )
    (case / 'single_app' / 'Solo.emlf').write_text('module Solo (v) where\nv = 42\n')
    (case / 'single_app' / 'Main.emlf').write_text('module Main where\nimport Solo (v)\nmain = printInt v\n')
    run([manager, '--manifest', single_root, '--compiler', compiler, '--offline', *backend_args, 'lock'], case, env=clean_env)
    for label, manifest_path, extra_args, env_used in (
        ('explicit-helper', root, ['--jobs', '2', 'build', '--target', 'alpha'], explicit_runner_env),
        ('explicit-timeout', root, ['--jobs', '2', '--timeout', '120', 'build', '--target', 'alpha'], clean_env),
        ('single-layout', single_root, ['--jobs', '2', 'build', '--crate-layout', 'single', '--target', 'solo'], clean_env),
        ('single-prefix', single_root, ['--jobs', '2', 'build', '--crate-layout', 'single',
                                        '--schedule', 'split', '--target', 'check-target-demo'], clean_env),
    ):
        b_ext = case / f'route-ext-{label}'
        run([manager, '--manifest', manifest_path, '--compiler', compiler, '--offline', '--locked',
             *backend_args, '--cache-dir', case / f'ext-cache-{label}', '--build-dir', b_ext,
             *extra_args], case, env=env_used)
        rep_ext = json.loads((b_ext / 'build-report.json').read_bytes())
        check_evidence_common(rep_ext, 2, expect_external_runner=True)
        if label == 'single-prefix':
            require([row['crate'] for row in rep_ext['crates']] == ['single-layout-app/0.1.0/target-check-target-demo']
                    and not rep_ext.get('target_checks'), 'delegated target name was mistaken for a check job')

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
        if single_slot(rep_skf['scheduler_results'][-1]):
            check_unstarted(inv_skf, tasks_skf, [f'{kind}-e-{waiter_name}' for kind in ('object', 'link', 'assemble')])
        else:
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
        fail_witness = case / 'p11-fail.witness'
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
            f'    if [ -f {shlex.quote(str(slow_ready))} ]; then echo ready; else echo timeout; fi'
            f' > {shlex.quote(str(fail_witness))}\n'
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
        # Admission can change after warmup. Let this invocation record whether
        # the sibling arrived before the failing command stopped waiting.
        p11_env = dict(clean_env, P11_WARM='0')
        run([manager, '--manifest', root_p11, '--compiler', p11_wrapper, '--offline', '--locked',
             *backend_args, '--jobs', '2', '--cache-dir', p11_cache, '--build-dir', b_p11,
             'build', '--target', 'failapp', '--target', 'slowapp'], case, success=False, env=p11_env)
        rep_p11 = json.loads((b_p11 / 'build-report.json').read_bytes())
        inv_p11 = Path(rep_p11['scheduler'][-1]['plan']).parent
        require(not (inv_p11 / 'runner.stdout').exists(), 'P1-1 cancel test must hit in-process concurrent route')
        sched_p11 = rep_p11['scheduler_results'][-1]
        tasks_p11 = {t['id']: t for t in sched_p11['tasks']}
        require(sched_p11['exit_code'] == 17, f'expected P1-1 exit_code 17: {sched_p11}')
        fail_t = tasks_p11['target-e-failapp']
        require(fail_t['state'] == 'failed' and fail_t['exit_code'] == 17,
                f'A (target-e-failapp) must be failed/17: {tasks_p11}')
        slow_t = tasks_p11['target-e-slowapp']
        slow_deps = ('emit-e-slowapp', 'object-e-slowapp', 'link-e-slowapp', 'assemble-e-slowapp')
        if single_slot(sched_p11):
            require(fail_witness.read_text().strip() == 'timeout' and not slow_ready.exists(),
                    'single-slot failure unexpectedly met a sibling')
            check_unstarted(inv_p11, tasks_p11, ('target-e-slowapp', *slow_deps))
        else:
            require(fail_witness.read_text().strip() == 'ready' and slow_ready.is_file(),
                    'failing command did not observe the in-flight sibling')
            require(max(fail_t['started_seconds'], slow_t['started_seconds'])
                    < min(fail_t['finished_seconds'], slow_t['finished_seconds']),
                    f'failure and sibling did not overlap: {fail_t}, {slow_t}')
            require(slow_t['state'] == 'cancelled' and slow_t['exit_code'] == 125 and slow_t['pid'] > 0,
                    f'in-flight sibling B (target-e-slowapp) must be cancelled/125 (not failed): {slow_t}')
            for dep_id in slow_deps:
                dep_t = tasks_p11[dep_id]
                require(dep_t['state'] == 'blocked' and dep_t['exit_code'] == 125
                        and dep_t['pid'] == 0 and dep_t['started_seconds'] == 0 and dep_t['finished_seconds'] == 0,
                        f'dependent C ({dep_id}) of cancelled B must be blocked/125/unstarted: {dep_t}')

        # 7e. P1-2: Cross-mount verification for BOTH:
        #     (7e-1) --jobs 1 retained library scratch on cache/.scratch (explicit
        #            st_dev inequality on Linux /dev/shm, direct proof of retained
        #            closure hits, zero fallback re-emissions, zero leaks);
        #     (7e-2) --jobs 2 pipelined in-process-concurrent cross-mount (no retained
        #            scratch, private native-req-* dirs cleaned, zero leaks).
        p12_build_j1 = case / 'p12-build-j1'
        p12_build_j2 = case / 'p12-build-j2'
        p12_cache = case / 'p12-cache'
        p12_cache_j2 = case / 'p12-cache-j2'
        p12_cross_mount = False
        if os.name == 'posix' and Path('/dev/shm').is_dir() and os.access('/dev/shm', os.W_OK):
            cand = Path(tempfile.mkdtemp(prefix='mlf-p12-cache-', dir='/dev/shm'))
            if os.stat(cand).st_dev != os.stat(case).st_dev:
                p12_cache = cand
                p12_cache_j2 = Path(tempfile.mkdtemp(prefix='mlf-p12-j2-cache-', dir='/dev/shm'))
                p12_cross_mount = True
            else:
                shutil.rmtree(cand, ignore_errors=True)
        if sys.platform.startswith('linux'):
            require(p12_cross_mount, 'Linux 7e requires distinct st_dev mount (/dev/shm vs build dir)')
        try:
            # 7e-1: --jobs 1 retained path on cache/.scratch
            run([manager, '--manifest', root, '--compiler', compiler, '--offline', '--locked',
                 *backend_args, '--jobs', '1', '--cache-dir', p12_cache, '--build-dir', p12_build_j1,
                 'build', '--target', 'alpha'], case, env=clean_env)
            rep_p12_j1 = json.loads((p12_build_j1 / 'build-report.json').read_bytes())
            check_evidence_common(rep_p12_j1, 1, expect_external_runner=False)
            build_dev = os.stat(p12_build_j1).st_dev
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
            for cmd in rep_p12_j1.get('commands', []):
                argv = cmd.get('argv') or []
                closure_path = None
                for idx, arg in enumerate(argv):
                    if arg == '--closure-report' and idx + 1 < len(argv):
                        closure_path = Path(argv[idx + 1])
                        break
                has_lib_emit = any(
                    argv[i] == '--emit' and i + 1 < len(argv) and argv[i + 1] in ('library-llvm', 'library-object')
                    for i in range(len(argv))
                )
                if closure_path is not None:
                    sdir = closure_path.parent
                    require(sdir.parent.resolve() == scratch_resolved and sdir.name.startswith('retained-library-'),
                            f'retained scratch not under cache/.scratch/retained-library-*: {closure_path}')
                    retained_closure_dirs.append(sdir)
                elif has_lib_emit and '--native-request' in argv:
                    fallback_lib_emits.append(argv)
            require(len(retained_closure_dirs) >= 3,
                    f'expected >=3 retained library hits (lib-a, lib-b, lib-c): {retained_closure_dirs}')
            require(not fallback_lib_emits,
                    f'retained library build unexpectedly fell back to re-emission: {fallback_lib_emits}')
            native_lib_builds_j1 = [
                b for b in rep_p12_j1.get('builds', [])
                if b.get('kind') == 'native crate library' and not b.get('cached', False)
            ]
            require(len(native_lib_builds_j1) >= 3,
                    f'expected >=3 fresh native crate library builds via retained path: {native_lib_builds_j1}')
            leaked_build_scratch = [p for p in p12_build_j1.iterdir() if p.name.startswith('retained-library-')]
            require(not leaked_build_scratch, f'retained scratch leaked into build dir: {leaked_build_scratch}')
            leaked_cache_scratch = list(scratch_dir.iterdir())
            require(not leaked_cache_scratch, f'retained scratch leaked in cache/.scratch: {leaked_cache_scratch}')

            # 7e-2: --jobs 2 pipelined cross-mount (no retained scratch, native-req-* cleaned, zero leaks)
            run([manager, '--manifest', root, '--compiler', compiler, '--offline', '--locked',
                 *backend_args, '--jobs', '2', '--cache-dir', p12_cache_j2, '--build-dir', p12_build_j2,
                 'build', '--target', 'alpha'], case, env=clean_env)
            rep_p12_j2 = json.loads((p12_build_j2 / 'build-report.json').read_bytes())
            inv_p12_j2, _ = check_evidence_common(rep_p12_j2, 2, expect_external_runner=False)
            if p12_cross_mount:
                require(os.stat(p12_build_j2).st_dev != os.stat(p12_cache_j2).st_dev,
                        'expected distinct mounts for pipelined cross-mount test')
            p12_j2_natives = [j for j in rep_p12_j2['scheduler'][0]['jobs'] if j['kind'] == 'native']
            require(len(p12_j2_natives) == 3, f'expected 3 pipelined native jobs in 7e-2: {p12_j2_natives}')
            require(not (p12_cache_j2 / '.scratch').exists(),
                    'pipelined j=2 build must not create retained cache/.scratch')
            leaked_req_dirs = list((inv_p12_j2 / 'jobs').rglob('native-req-*'))
            require(not leaked_req_dirs, f'pipelined j=2 leaked native-req-* dirs: {leaked_req_dirs}')
            leaked_work_j2 = [p for p in p12_cache_j2.iterdir() if '.work-' in p.name]
            require(not leaked_work_j2, f'pipelined j=2 leaked .work- dirs: {leaked_work_j2}')
            require((p12_build_j1 / f'bin/alpha{exe}').read_bytes() == (p12_build_j2 / f'bin/alpha{exe}').read_bytes(),
                    'cross-mount j=1 retained vs j=2 pipelined binaries differed')
        finally:
            if p12_cache != case / 'p12-cache' and p12_cache.exists():
                shutil.rmtree(p12_cache, ignore_errors=True)
            if p12_cache_j2 != case / 'p12-cache-j2' and p12_cache_j2.exists():
                shutil.rmtree(p12_cache_j2, ignore_errors=True)

    # 8. PR-MP2a Pipelined Cross-Crate Compilation Suite:
    #    8a: Root package with own library + program target handoff preservation
    root_own = manifest(
        case / 'own_lib_app', 'own-lib-app',
        dependencies={'lib-a': {'path': '../lib_a'}},
        library={'modules': {'OwnLib': 'OwnLib.emlf'}},
        executables={'ownapp': {'main': 'Main.emlf'}},
    )
    (case / 'own_lib_app' / 'OwnLib.emlf').write_text(
        'module OwnLib (ownVal) where\nimport LibA (aVal)\nownVal = aVal + 1\n'
    )
    (case / 'own_lib_app' / 'Main.emlf').write_text(
        'module Main where\nimport OwnLib (ownVal)\nmain = printInt ownVal\n'
    )
    run([manager, '--manifest', root_own, '--compiler', compiler, '--offline', *backend_args, 'lock'], case, env=clean_env)
    own_cache = case / 'own-cache'
    b_own_j1 = case / 'own-j1'
    b_own_j4 = case / 'own-j4'
    run([manager, '--manifest', root_own, '--compiler', compiler, '--offline', '--locked',
         *backend_args, '--jobs', '1', '--cache-dir', own_cache, '--build-dir', b_own_j1,
         'build', '--target', 'ownapp'], case, env=clean_env)
    rep_own_j1 = json.loads((b_own_j1 / 'build-report.json').read_bytes())
    own_j1_nat = {
        r['key']: {str(p.relative_to(own_cache / r['key'])): p.read_bytes()
                   for p in sorted((own_cache / r['key']).rglob('*')) if p.is_file()}
        for r in rep_own_j1['builds'] if r['kind'] == 'native crate library'
    }
    shutil.rmtree(own_cache)
    run([manager, '--manifest', root_own, '--compiler', compiler, '--offline', '--locked',
         *backend_args, '--jobs', '4', '--cache-dir', own_cache, '--build-dir', b_own_j4,
         'build', '--target', 'ownapp'], case, env=clean_env)
    rep_own_j4 = json.loads((b_own_j4 / 'build-report.json').read_bytes())
    check_evidence_common(rep_own_j4, 4, expect_external_runner=False)
    own_jobs = {j['id']: j for j in rep_own_j4['scheduler'][0]['jobs']}
    require('native-prelude-lib-a' in own_jobs and 'native-prelude-own-lib-app' in own_jobs,
            f'root own library must be pipelined: {list(own_jobs)}')
    require(own_jobs['native-prelude-own-lib-app']['dependencies'] == ['library-prelude-own-lib-app', 'native-prelude-lib-a'],
            f'unexpected own-lib native deps: {own_jobs["native-prelude-own-lib-app"]}')
    require(own_jobs['target-e-ownapp'].get('checked-dependencies') == ['library-prelude-lib-a', 'library-prelude-own-lib-app'],
            f'unexpected target checked-dependencies: {own_jobs["target-e-ownapp"]}')
    require(own_jobs['target-e-ownapp']['dependencies'] == [
                'library-prelude-lib-a', 'library-prelude-own-lib-app',
                'native-prelude-lib-a', 'native-prelude-own-lib-app',
            ], f'unexpected target dependencies: {own_jobs["target-e-ownapp"]}')
    own_j4_nat = {
        r['key']: {str(p.relative_to(own_cache / r['key'])): p.read_bytes()
                   for p in sorted((own_cache / r['key']).rglob('*')) if p.is_file()}
        for r in rep_own_j4['builds'] if r['kind'] == 'native crate library'
    }
    require(own_j1_nat == own_j4_nat, 'root own-lib native artifacts differed between j=1 and j=4')
    require((b_own_j1 / f'bin/ownapp{exe}').read_bytes() == (b_own_j4 / f'bin/ownapp{exe}').read_bytes(),
            'root own-lib binary differed between j=1 and j=4')
    require(run([b_own_j4 / f'bin/ownapp{exe}'], case).stdout == b'20\n', 'ownapp output')
    # Verify program target handoff (native-request.json / native-plan.json) stays intact on target crate artifact
    target_own_row = next(r for r in rep_own_j4['builds'] if r['job_id'] == 'target-e-ownapp')
    target_own_dir = own_cache / target_own_row['key']
    require((target_own_dir / 'native-request.json').is_file() and (target_own_dir / 'native-plan.json').is_file(),
            f'program target handoff files missing from {target_own_dir}')

    if os.name != 'nt':
        clang_real = shutil.which('clang')
        require(clang_real is not None, 'clang required for PR-MP2a POSIX tests')

        # 8b: A's clang unlocks checked B, then waits for B to publish.
        # Always install both gates. Record a missed rendezvous and keep
        # compiling so this build's admission can decide what to assert.
        b_ov = case / 'mp2a-overlap-build'
        ov_witness = case / 'mp2a-overlap.witness'
        a_entered_clang = case / 'mp2a-a-entered-clang'
        b_released = case / 'mp2a-b-released'
        ov_driver = case / 'compiler-overlap-gate.sh'
        # Decorate execution only. Native plans authenticate the emlf image,
        # so --compiler must continue to fingerprint the real executable.
        ov_env = dict(clean_env, MLF_TIMING_COMPILER=str(compiler),
                      MLF_TIMING_DRIVER=str(ov_driver), MLF_TIMING_DIR=str(case))
        # Package.OS may prepend a Linux SDK stack adjustment. Inspect it
        # with function-local arguments so exec still runs the full command.
        sdk_stack = 'ulimit -S -s unlimited 2>/dev/null || true; exec "$@"'
        ov_driver.write_text(
            '#!/bin/sh\n'
            'shift 2\n'  # timing directory and tool label
            'is_checked_b() {\n'
            '  if [ "$1" = /bin/sh ] && [ "$2" = -c ] && [ "$4" = mlf-stack ] &&\n'
            f'     [ "$3" = {shlex.quote(sdk_stack)} ]; then shift 4; fi\n'
            '  [ "$2" = build ] && [ "$3" = --emit ] && [ "$4" = checked ] && '
            'grep -Fq "lib-b/0.1.0/library" "$5"\n'
            '}\n'
            'if is_checked_b "$@"; then\n'
            '  i=0\n'
            f'  while [ ! -f {shlex.quote(str(a_entered_clang))} ] && [ "$i" -lt 400 ]; do\n'
            '    /bin/sleep 0.05\n'
            '    i=$((i + 1))\n'
            '  done\n'
            f'  if [ -f {shlex.quote(str(a_entered_clang))} ]; then echo ready; else echo timeout; fi'
            f' > {shlex.quote(str(b_released))}\n'
            'fi\n'
            'exec "$@"\n'
        )
        ov_driver.chmod(ov_driver.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
        ov_clang = case / 'clang-overlap-gate.sh'
        ov_clang.write_text(
            '#!/bin/sh\n'
            'for arg in "$@"; do\n'
            '  case "$arg" in\n'
            '    */library.ll)\n'
            '      wdir=$(dirname "$arg")\n'
            '      if grep -q \'"crate_id":"lib-a/0.1.0/library"\' "$wdir/contract.json" 2>/dev/null; then\n'
            f'        for cand in {shlex.quote(str(b_ov))}/invocations/*/jobs/library-prelude-lib-b/result.json; do\n'
            f'          if [ -f "$cand" ]; then echo checked-first > {shlex.quote(str(ov_witness))}; fi\n'
            '        done\n'
            f'        : > {shlex.quote(str(a_entered_clang))}\n'
            f'        if [ -f {shlex.quote(str(ov_witness))} ]; then break; fi\n'
            '        i=0\n'
            '        lib_b_res=""\n'
            '        while [ "$i" -lt 400 ]; do\n'
            f'          for cand in {shlex.quote(str(b_ov))}/invocations/*/jobs/library-prelude-lib-b/result.json; do\n'
            '            if [ -f "$cand" ]; then lib_b_res="$cand"; break; fi\n'
            '          done\n'
            '          if [ -n "$lib_b_res" ]; then break; fi\n'
            '          /bin/sleep 0.05\n'
            '          i=$((i + 1))\n'
            '        done\n'
            f'        if [ -z "$lib_b_res" ]; then echo timeout > {shlex.quote(str(ov_witness))}; break; fi\n'
            '        inv_jobs=$(dirname "$(dirname "$lib_b_res")")\n'
            '        nat_b_cmd=0; nat_b_res=0; tgt_a_cmd=0; tgt_a_res=0\n'
            '        if [ -d "$inv_jobs/native-prelude-lib-b/commands" ]; then nat_b_cmd=1; fi\n'
            '        if [ -f "$inv_jobs/native-prelude-lib-b/result.json" ]; then nat_b_res=1; fi\n'
            '        if [ -d "$inv_jobs/target-e-alpha/commands" ]; then tgt_a_cmd=1; fi\n'
            '        if [ -f "$inv_jobs/target-e-alpha/result.json" ]; then tgt_a_res=1; fi\n'
            f'        printf "lib_b_res=%s nat_b_cmd=%s nat_b_res=%s tgt_a_cmd=%s tgt_a_res=%s\\n" "$([ -n "$lib_b_res" ] && echo 1 || echo 0)" "$nat_b_cmd" "$nat_b_res" "$tgt_a_cmd" "$tgt_a_res" > {shlex.quote(str(ov_witness))}\n'
            '        /bin/sleep 0.05\n'
            '      fi\n'
            '      ;;\n'
            '  esac\n'
            'done\n'
            f'exec {shlex.quote(clang_real)} "$@"\n'
        )
        ov_clang.chmod(ov_clang.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
        ov_backend_args = (
            [*backend_args, '--backend-crate', 'lib-a/0.1.0/library=llvm']
            if backend == 'mlf-ncg' else list(backend_args)
        )
        run([manager, '--manifest', root, '--compiler', compiler, '--clang', ov_clang,
             '--offline', '--locked', *ov_backend_args, '--jobs', '4',
             '--cache-dir', case / 'mp2a-overlap-cache', '--build-dir', b_ov,
             'build', '--target', 'alpha'], case, env=ov_env)
        rep_ov = json.loads((b_ov / 'build-report.json').read_bytes())
        _, out_ov = check_evidence_common(rep_ov, 4, expect_external_runner=False)
        tasks_ov = {t['id']: t for t in out_ov['tasks']}
        t_na = tasks_ov['native-prelude-lib-a']
        t_lb = tasks_ov['library-prelude-lib-b']
        t_nb = tasks_ov['native-prelude-lib-b']
        t_nc = tasks_ov['native-prelude-lib-c']
        t_ta = tasks_ov['target-e-alpha']
        require(t_na['finished_seconds'] > t_na['started_seconds'] and t_lb['finished_seconds'] > t_lb['started_seconds'],
                f'expected strictly positive durations: na={t_na}, lb={t_lb}')
        require(a_entered_clang.is_file() and b_released.is_file() and ov_witness.is_file(),
                'missing native A or checked B gate evidence')
        release = b_released.read_text().strip()
        witness = ov_witness.read_text().strip()
        if single_slot(out_ov):
            # Either serial order is valid. The first command must time out
            # at its gate before the other can run.
            require((release, witness) in (('timeout', 'checked-first'), ('ready', 'timeout')),
                    f'unexpected single-slot gate evidence: {release}, {witness}')
            require(run([b_ov / f'bin/alpha{exe}'], case).stdout == b'42\n', 'single-slot link output')
        else:
            require(release == 'ready' and witness == 'lib_b_res=1 nat_b_cmd=0 nat_b_res=0 tgt_a_cmd=0 tgt_a_res=0',
                    f'overlap gate witness failed: {release}, {witness}')
            require(max(t_na['started_seconds'], t_lb['started_seconds']) < min(t_na['finished_seconds'], t_lb['finished_seconds']),
                    f'native(lib-a) and library(lib-b) did not overlap in wall time: na={t_na}, lb={t_lb}')
        require(t_nb['started_seconds'] >= t_na['finished_seconds']
                and t_nb['started_seconds'] >= t_lb['finished_seconds'],
                f'native(lib-b) started before prerequisites finished: na={t_na}, lb={t_lb}, nb={t_nb}')
        require(t_ta['started_seconds'] >= t_na['finished_seconds']
                and t_ta['started_seconds'] >= t_nb['finished_seconds']
                and t_ta['started_seconds'] >= t_nc['finished_seconds'],
                f'target-e-alpha started before native libraries finished: na={t_na}, nb={t_nb}, nc={t_nc}, ta={t_ta}')

        # 8c: P0-1/P0-2 native(A) true clang failure (must fail, NOT downgrade to unsupported;
        #     downstream native(B)/target/emit/object/link/assemble MUST be blocked/125/pid=0/0-ts/no result.json).
        b_nf = case / 'mp2a-native-fail-build'
        nf_cache = case / 'mp2a-native-fail-cache'
        run([manager, '--manifest', root, '--compiler', compiler, '--offline', '--locked',
             *ov_backend_args, '--jobs', '4', '--cache-dir', nf_cache, '--build-dir', b_nf,
             'build', '--target', 'alpha'], case, env=clean_env)
        prior_nf_alpha = (b_nf / f'bin/alpha{exe}').read_bytes()
        rep_nf_warm = json.loads((b_nf / 'build-report.json').read_bytes())
        # Remove native-prelude-lib-a cache dir so only native-prelude-lib-a rebuilds and fails
        na_key = next(r['key'] for r in rep_nf_warm['builds'] if r['job_id'] == 'native-prelude-lib-a')
        shutil.rmtree(nf_cache / na_key)
        nf_clang = case / 'clang-native-fail.sh'
        nf_clang.write_text(
            '#!/bin/sh\n'
            'for arg in "$@"; do\n'
            '  case "$arg" in\n'
            '    */library.ll)\n'
            '      wdir=$(dirname "$arg")\n'
            '      if grep -q \'"crate_id":"lib-a/0.1.0/library"\' "$wdir/contract.json" 2>/dev/null; then\n'
            '        echo "simulated native(lib-a) clang failure" >&2\n'
            '        exit 19\n'
            '      fi\n'
            '      ;;\n'
            '  esac\n'
            'done\n'
            f'exec {shlex.quote(clang_real)} "$@"\n'
        )
        nf_clang.chmod(nf_clang.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
        run([manager, '--manifest', root, '--compiler', compiler, '--clang', nf_clang,
             '--offline', '--locked', *ov_backend_args, '--jobs', '4',
             '--cache-dir', nf_cache, '--build-dir', b_nf,
             'build', '--target', 'alpha'], case, success=False, env=clean_env)
        rep_nf = json.loads((b_nf / 'build-report.json').read_bytes())
        require(not rep_nf['complete'], 'failed native(A) build must not mark report complete')
        inv_nf = Path(rep_nf['scheduler'][-1]['plan']).parent
        tasks_nf = {t['id']: t for t in rep_nf['scheduler_results'][-1]['tasks']}
        require(tasks_nf['native-prelude-lib-a']['state'] == 'failed' and tasks_nf['native-prelude-lib-a']['exit_code'] == 19,
                f'native-prelude-lib-a must fail with exit 19 (not unsupported): {tasks_nf}')
        for blocked_id in (
            'native-prelude-lib-b', 'native-prelude-lib-c',
            'target-e-alpha', 'emit-e-alpha', 'object-e-alpha', 'link-e-alpha', 'assemble-e-alpha',
        ):
            bt = tasks_nf[blocked_id]
            require(bt['state'] == 'blocked' and bt['exit_code'] == 125 and bt['pid'] == 0
                    and bt['started_seconds'] == 0 and bt['finished_seconds'] == 0
                    and not (inv_nf / 'jobs' / blocked_id / 'result.json').exists()
                    and not (inv_nf / 'jobs' / blocked_id / 'build-report.json').exists()
                    and not any(c.get('job_id') == blocked_id for c in rep_nf.get('commands', [])),
                    f'downstream {blocked_id} of failed native-prelude-lib-a violated blocked invariants: {bt}')
        require((b_nf / f'bin/alpha{exe}').read_bytes() == prior_nf_alpha,
                'failed native(A) build modified previously published binary')
        require(not [p for p in nf_cache.iterdir() if '.work-' in p.name],
                'failed native(A) build leaked .work- dirs')
        require(not list((inv_nf / 'jobs').rglob('native-req-*')),
                'failed native(A) build leaked native-req-* dirs')

        # 8d: P0-2 Legal LLVM unsupported (type-only library crate with 0 value exports):
        #     native job succeeds with status=="unsupported", no unit.o/unfoldings.mlfu,
        #     downstream emit/link deterministically selects ir, warm rerun hits cached:true.
        manifest(case / 'type_only_lib', 'type-only-lib', library={'modules': {'TypeOnly': 'TypeOnly.emlf'}})
        (case / 'type_only_lib' / 'TypeOnly.emlf').write_text(
            'module TypeOnly (Marker(..)) where\ndata Marker = MkMarker Int\n'
        )
        root_unsup = manifest(
            case / 'unsup_app', 'unsup-app',
            dependencies={'type-only-lib': {'path': '../type_only_lib'}},
            executables={'uapp': {'main': 'Main.emlf'}},
        )
        (case / 'unsup_app' / 'Main.emlf').write_text(
            'module Main where\nimport TypeOnly (Marker(..))\n'
            'unpack :: Marker -> Int\nunpack (MkMarker x) = x\n'
            'main = printInt (unpack (MkMarker 77))\n'
        )
        run([manager, '--manifest', root_unsup, '--compiler', compiler, '--offline', 'lock'], case, env=clean_env)
        unsup_cache = case / 'unsup-cache'
        b_unsup = case / 'unsup-cold'
        run([manager, '--manifest', root_unsup, '--compiler', compiler, '--offline', '--locked',
             '--backend=llvm', '--jobs', '2', '--cache-dir', unsup_cache, '--build-dir', b_unsup,
             'build', '--target', 'uapp'], case, env=clean_env)
        rep_unsup = json.loads((b_unsup / 'build-report.json').read_bytes())
        inv_unsup, _ = check_evidence_common(rep_unsup, 2, expect_external_runner=False)
        unsup_res = json.loads((inv_unsup / 'jobs/native-prelude-type-only-lib/result.json').read_bytes())['result']
        require(unsup_res.get('status') == 'unsupported', f'expected unsupported native status: {unsup_res}')
        unsup_dir = Path(unsup_res['artifact'])
        require(not (unsup_dir / 'unit.o').exists() and not (unsup_dir / 'unfoldings.mlfu').exists(),
                f'unsupported native artifact must not contain unit.o or unfoldings.mlfu: {list(unsup_dir.iterdir())}')
        link_modes = [
            m for m in rep_unsup.get('dependency_modes', [])
            if m.get('stage') == 'link' and m.get('dependency') == 'type-only-lib/0.1.0/library'
        ]
        require(bool(link_modes) and all(m.get('mode') == 'ir' and 'no value exports' in m.get('reason', '') for m in link_modes),
                f'expected deterministic IR fallback for legal unsupported library: {link_modes}')
        require(run([b_unsup / f'bin/uapp{exe}'], case).stdout == b'77\n', 'uapp output')
        b_unsup_warm = case / 'unsup-warm'
        run([manager, '--manifest', root_unsup, '--compiler', compiler, '--offline', '--locked',
             '--backend=llvm', '--jobs', '2', '--cache-dir', unsup_cache, '--build-dir', b_unsup_warm,
             'build', '--target', 'uapp'], case, env=clean_env)
        rep_unsup_warm = json.loads((b_unsup_warm / 'build-report.json').read_bytes())
        check_evidence_common(rep_unsup_warm, 2, expect_external_runner=False)
        require(all(r['cached'] for r in rep_unsup_warm['builds']),
                f'warm rerun of legal unsupported library must hit cache: {rep_unsup_warm["builds"]}')

        # 8e: P0-3 Tampering ONLY artifact.json.inputs on a cached LLVM native artifact
        #     (keeping key, files, native.json intact) -> pipelined j=2 MUST reject & rebuild cleanly!
        b_tamp_in = case / 'mp2a-tamper-inputs-warm'
        tamp_in_cache = case / 'mp2a-tamper-inputs-cache'
        run([manager, '--manifest', root, '--compiler', compiler, '--offline', '--locked',
             '--backend=llvm', '--jobs', '2', '--cache-dir', tamp_in_cache, '--build-dir', b_tamp_in,
             'build', '--target', 'alpha'], case, env=clean_env)
        rep_ti = json.loads((b_tamp_in / 'build-report.json').read_bytes())
        ti_key = next(r['key'] for r in rep_ti['builds'] if r['job_id'] == 'native-prelude-lib-a')
        ti_stamp_path = tamp_in_cache / ti_key / 'artifact.json'
        ti_orig_bytes = ti_stamp_path.read_bytes()
        ti_doc = json.loads(ti_orig_bytes)
        ti_doc['inputs']['tampered_field'] = 'poison'
        ti_stamp_path.write_text(json.dumps(ti_doc, separators=(',', ':')) + '\n')
        b_tamp_rebuild = case / 'mp2a-tamper-inputs-rebuild'
        run([manager, '--manifest', root, '--compiler', compiler, '--offline', '--locked',
             '--backend=llvm', '--jobs', '2', '--cache-dir', tamp_in_cache, '--build-dir', b_tamp_rebuild,
             'build', '--target', 'alpha'], case, env=clean_env)
        rep_ti_reb = json.loads((b_tamp_rebuild / 'build-report.json').read_bytes())
        check_evidence_common(rep_ti_reb, 2, expect_external_runner=False)
        ti_reb_row = next(r for r in rep_ti_reb['builds'] if r['job_id'] == 'native-prelude-lib-a')
        require(not ti_reb_row['cached'],
                f'P0-3 failure: tampered artifact.json.inputs was reused instead of rebuilt: {ti_reb_row}')
        require('tampered_field' not in json.loads(ti_stamp_path.read_bytes())['inputs'],
                'rebuilt artifact.json.inputs still contained poison field')
        b_tamp_clean_warm = case / 'mp2a-tamper-inputs-clean-warm'
        run([manager, '--manifest', root, '--compiler', compiler, '--offline', '--locked',
             '--backend=llvm', '--jobs', '2', '--cache-dir', tamp_in_cache, '--build-dir', b_tamp_clean_warm,
             'build', '--target', 'alpha'], case, env=clean_env)
        rep_ti_cw = json.loads((b_tamp_clean_warm / 'build-report.json').read_bytes())
        require(all(r['cached'] for r in rep_ti_cw['builds']),
                'clean warm build after tampered-inputs rebuild unexpectedly rebuilt')

        # 8f: Post-schedule tamper of a native job's artifact BEFORE finish -> rejected, prior bin/ preserved
        tamper_native_script = case / 'tamper_native_artifact.py'
        tamper_native_script.write_text(
            'import json, os, pathlib\n'
            'rep = json.loads(pathlib.Path(os.environ["MLF_BUILD_REPORT"]).read_text())\n'
            'inv = pathlib.Path(rep["scheduler"][-1]["plan"]).parent\n'
            'res = json.loads((inv / "jobs/native-prelude-lib-a/result.json").read_text())["result"]\n'
            'stamp_path = pathlib.Path(res["artifact"]) / "artifact.json"\n'
            'doc = json.loads(stamp_path.read_text())\n'
            'doc["inputs"]["post_schedule_tamper"] = True\n'
            'stamp_path.write_text(json.dumps(doc, separators=(",", ":")) + "\\n")\n'
        )
        root_ntamp = manifest(
            case / 'app_ntamp', 'native-tamper-app',
            dependencies={'lib-a': {'path': '../lib_a'}},
            executables={'ok': {'main': 'Ok.emlf'}},
            tests={'tamper-native': {'requires': ['ok'], 'command': [sys.executable, str(tamper_native_script)]}},
        )
        (case / 'app_ntamp' / 'Ok.emlf').write_text('module Main where\nimport LibA (aVal)\nmain = printInt aVal\n')
        run([manager, '--manifest', root_ntamp, '--compiler', compiler, '--offline', *backend_args, 'lock'], case, env=clean_env)
        b_nt = case / 'ntamp-build'
        nt_cache = case / 'ntamp-cache'
        run([manager, '--manifest', root_ntamp, '--compiler', compiler, '--offline', '--locked',
             *backend_args, '--jobs', '2', '--cache-dir', nt_cache, '--build-dir', b_nt,
             'build', '--target', 'ok'], case, env=clean_env)
        prior_nt_ok = (b_nt / f'bin/ok{exe}').read_bytes()
        nt_fail = run([manager, '--manifest', root_ntamp, '--compiler', compiler, '--offline', '--locked',
                       *backend_args, '--jobs', '2', '--cache-dir', nt_cache, '--build-dir', b_nt,
                       'test', '--target', 'tamper-native'], case, success=False, env=clean_env)
        require(b'worker artifact changed during build/test' in nt_fail.stderr,
                f'post-schedule native artifact tamper not rejected: {nt_fail.stderr}')
        require((b_nt / f'bin/ok{exe}').read_bytes() == prior_nt_ok,
                'post-schedule native artifact tamper modified previously published binary')

        # 8g: P0-A Mixed PGO dependency chain and All-PGO under LLVM:
        #     Normal target plainapp depends on A (pgo-shared, split); PGO target
        #     pgoapp depends on B (pgo-only-lib, unsplit retained), where B imports A.
        #     B MUST wait on native-prelude-pgo-shared (while passing only ordered checked
        #     paths into compilation), produce byte-identical cache keys to j=1, and be
        #     blocked if native-prelude-pgo-shared fails. All-PGO does NOT split at all.
        manifest(case / 'pgo_shared', 'pgo-shared', library={'modules': {'PgoShared': 'PgoShared.emlf'}})
        (case / 'pgo_shared' / 'PgoShared.emlf').write_text('module PgoShared (sVal) where\nsVal = 10\n')
        manifest(
            case / 'pgo_only_lib', 'pgo-only-lib',
            dependencies={'pgo-shared': {'path': '../pgo_shared'}},
            library={'modules': {'PgoOnly': 'PgoOnly.emlf'}},
        )
        (case / 'pgo_only_lib' / 'PgoOnly.emlf').write_text(
            'module PgoOnly (pVal) where\nimport PgoShared (sVal)\npVal = sVal + 20\n'
        )
        manifest(case / 'plain_only_lib', 'plain-only-lib', library={'modules': {'PlainOnly': 'PlainOnly.emlf'}})
        (case / 'plain_only_lib' / 'PlainOnly.emlf').write_text('module PlainOnly (qVal) where\nqVal = 30\n')
        root_mpgo = manifest(
            case / 'mpgo_app', 'mpgo-app',
            dependencies={
                'pgo-shared': {'path': '../pgo_shared'},
                'pgo-only-lib': {'path': '../pgo_only_lib'},
                'plain-only-lib': {'path': '../plain_only_lib'},
            },
            executables={
                'pgoapp': {'main': 'PgoMain.emlf', 'dependencies': ['pgo-shared', 'pgo-only-lib']},
                'plainapp': {'main': 'PlainMain.emlf', 'dependencies': ['pgo-shared', 'plain-only-lib']},
            },
        )
        (case / 'mpgo_app' / 'PgoMain.emlf').write_text(
            'module Main where\nimport PgoShared (sVal)\nimport PgoOnly (pVal)\nmain = printInt (sVal + pVal)\n'
        )
        (case / 'mpgo_app' / 'PlainMain.emlf').write_text(
            'module Main where\nimport PgoShared (sVal)\nimport PlainOnly (qVal)\nmain = printInt (sVal + qVal)\n'
        )
        run([manager, '--manifest', root_mpgo, '--compiler', compiler, '--offline', 'lock'], case, env=clean_env)
        b_mpgo_j1 = case / 'mpgo-mixed-j1'
        mpgo_cache = case / 'mpgo-cache'
        run([manager, '--manifest', root_mpgo, '--compiler', compiler, '--offline', '--locked',
             '--backend=llvm', '--pgo-generate', 'pgoapp', '--jobs', '1',
             '--cache-dir', mpgo_cache, '--build-dir', b_mpgo_j1,
             'build', '--target', 'pgoapp', '--target', 'plainapp'], case, env=clean_env)
        rep_mpgo_j1 = json.loads((b_mpgo_j1 / 'build-report.json').read_bytes())
        mpgo_j1_nat_keys = {
            r['key'] for r in rep_mpgo_j1['builds'] if r['kind'] == 'native crate library'
        }
        shutil.rmtree(mpgo_cache)
        b_mpgo = case / 'mpgo-mixed'
        run([manager, '--manifest', root_mpgo, '--compiler', compiler, '--offline', '--locked',
             '--backend=llvm', '--pgo-generate', 'pgoapp', '--jobs', '4',
             '--cache-dir', mpgo_cache, '--build-dir', b_mpgo,
             'build', '--target', 'pgoapp', '--target', 'plainapp'], case, env=clean_env)
        rep_mpgo = json.loads((b_mpgo / 'build-report.json').read_bytes())
        _, out_mpgo = check_evidence_common(rep_mpgo, 4, expect_external_runner=False)
        mpgo_jobs = {j['id']: j for j in rep_mpgo['scheduler'][0]['jobs']}
        mpgo_tasks = {t['id']: t for t in out_mpgo['tasks']}
        require('native-prelude-pgo-shared' in mpgo_jobs and 'native-prelude-plain-only-lib' in mpgo_jobs,
                f'mixed PGO must pipeline non-PGO reachable libs: {list(mpgo_jobs)}')
        require('native-prelude-pgo-only-lib' not in mpgo_jobs,
                f'mixed PGO must NOT pipeline PGO-only lib: {list(mpgo_jobs)}')
        require(not mpgo_jobs['library-prelude-pgo-only-lib'].get('native-pipelined', False),
                'PGO-only library must not set native-pipelined')
        require(mpgo_jobs['library-prelude-pgo-only-lib'].get('checked-dependencies') == ['library-prelude-pgo-shared']
                and mpgo_jobs['library-prelude-pgo-only-lib']['dependencies'] == ['library-prelude-pgo-shared', 'native-prelude-pgo-shared'],
                f'P0-A: retained PGO-only lib B must wait on split provider native A: {mpgo_jobs["library-prelude-pgo-only-lib"]}')
        require(mpgo_tasks['library-prelude-pgo-only-lib']['started_seconds'] >= mpgo_tasks['native-prelude-pgo-shared']['finished_seconds'],
                f'P0-A: retained PGO-only lib B started before native A finished: {mpgo_tasks}')
        require('native-prelude-pgo-shared' not in mpgo_jobs['target-e-pgoapp']['dependencies']
                and 'checked-dependencies' not in mpgo_jobs['target-e-pgoapp'],
                f'PGO target must not wait on native-prelude-pgo-shared: {mpgo_jobs["target-e-pgoapp"]}')
        require('native-prelude-pgo-shared' in mpgo_jobs['target-e-plainapp']['dependencies']
                and 'native-prelude-plain-only-lib' in mpgo_jobs['target-e-plainapp']['dependencies'],
                f'non-PGO target must depend on native libs: {mpgo_jobs["target-e-plainapp"]}')
        mpgo_j4_nat_keys = {
            r['key'] for r in rep_mpgo['builds'] if r['kind'] == 'native crate library'
        }
        require(mpgo_j4_nat_keys == mpgo_j1_nat_keys,
                f'P0-A: mixed PGO native keys drifted vs j=1: j1={mpgo_j1_nat_keys}, j4={mpgo_j4_nat_keys}')
        require(run([b_mpgo / f'bin/pgoapp{exe}'], case).stdout == b'40\n', 'mixed PGO pgoapp output')
        require(run([b_mpgo / f'bin/plainapp{exe}'], case).stdout == b'40\n', 'mixed PGO plainapp output')
        # P0-A failure propagation: failing native-prelude-pgo-shared must block retained library-prelude-pgo-only-lib
        mpgo_fail_cache = case / 'mpgo-fail-cache'
        b_mpgo_fail = case / 'mpgo-fail-build'
        mpgo_fail_clang = case / 'clang-mpgo-fail.sh'
        mpgo_fail_clang.write_text(
            '#!/bin/sh\n'
            'for arg in "$@"; do\n'
            '  case "$arg" in\n'
            '    */library.ll)\n'
            '      wdir=$(dirname "$arg")\n'
            '      if grep -q \'"crate_id":"pgo-shared/0.1.0/library"\' "$wdir/contract.json" 2>/dev/null; then\n'
            '        echo "simulated native(pgo-shared) failure" >&2\n'
            '        exit 29\n'
            '      fi\n'
            '      ;;\n'
            '  esac\n'
            'done\n'
            f'exec {shlex.quote(clang_real)} "$@"\n'
        )
        mpgo_fail_clang.chmod(mpgo_fail_clang.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
        run([manager, '--manifest', root_mpgo, '--compiler', compiler, '--clang', mpgo_fail_clang,
             '--offline', '--locked', '--backend=llvm', '--pgo-generate', 'pgoapp', '--jobs', '4',
             '--cache-dir', mpgo_fail_cache, '--build-dir', b_mpgo_fail,
             'build', '--target', 'pgoapp', '--target', 'plainapp'], case, success=False, env=clean_env)
        rep_mpgo_fail = json.loads((b_mpgo_fail / 'build-report.json').read_bytes())
        tasks_mpgo_fail = {t['id']: t for t in rep_mpgo_fail['scheduler_results'][-1]['tasks']}
        require(tasks_mpgo_fail['native-prelude-pgo-shared']['state'] == 'failed'
                and tasks_mpgo_fail['native-prelude-pgo-shared']['exit_code'] == 29,
                f'expected native-prelude-pgo-shared exit 29: {tasks_mpgo_fail}')
        require(tasks_mpgo_fail['library-prelude-pgo-only-lib']['state'] == 'blocked'
                and tasks_mpgo_fail['library-prelude-pgo-only-lib']['exit_code'] == 125
                and tasks_mpgo_fail['library-prelude-pgo-only-lib']['pid'] == 0,
                f'P0-A: retained library-prelude-pgo-only-lib was not blocked by failed native-prelude-pgo-shared: {tasks_mpgo_fail["library-prelude-pgo-only-lib"]}')
        b_allpgo = case / 'mpgo-all'
        run([manager, '--manifest', root_mpgo, '--compiler', compiler, '--offline', '--locked',
             '--backend=llvm', '--pgo-generate', 'pgoapp', '--jobs', '2',
             '--cache-dir', case / 'mpgo-all-cache', '--build-dir', b_allpgo,
             'build', '--target', 'pgoapp'], case, env=clean_env)
        rep_allpgo = json.loads((b_allpgo / 'build-report.json').read_bytes())
        check_evidence_common(rep_allpgo, 2, expect_external_runner=False)
        require(not any(j['kind'] == 'native' for j in rep_allpgo['scheduler'][0]['jobs']),
                f'all-PGO build must not emit any native jobs: {rep_allpgo["scheduler"][0]["jobs"]}')

        # 8h: P1-3 Bidirectional mixed backends (llvm+mlf-ncg override AND mlf-ncg+llvm override)
        for mb_label, mb_flags in (
            ('llvm-plus-ncg', ['--backend=llvm', '--backend-crate', 'lib-a/0.1.0/library=mlf-ncg']),
            ('ncg-plus-llvm', ['--backend=mlf-ncg', '--backend-crate', 'lib-a/0.1.0/library=llvm']),
        ):
            mb_cache = case / f'mb-cache-{mb_label}'
            b_mb1 = case / f'mb-j1-{mb_label}'
            b_mb4 = case / f'mb-j4-{mb_label}'
            run([manager, '--manifest', root, '--compiler', compiler, '--offline', '--locked',
                 *mb_flags, '--jobs', '1', '--cache-dir', mb_cache, '--build-dir', b_mb1,
                 'build', '--target', 'alpha'], case, env=clean_env)
            shutil.rmtree(mb_cache)
            run([manager, '--manifest', root, '--compiler', compiler, '--offline', '--locked',
                 *mb_flags, '--jobs', '4', '--cache-dir', mb_cache, '--build-dir', b_mb4,
                 'build', '--target', 'alpha'], case, env=clean_env)
            rep_mb4 = json.loads((b_mb4 / 'build-report.json').read_bytes())
            check_evidence_common(rep_mb4, 4, expect_external_runner=False)
            cg_backends = {
                row.get('crate_id'): row.get('backend')
                for row in rep_mb4.get('codegen', [])
                if row.get('kind') in ('library-object', 'library-llvm')
            }
            exp_a = 'mlf-ncg' if mb_label == 'llvm-plus-ncg' else 'llvm'
            exp_b = 'llvm' if mb_label == 'llvm-plus-ncg' else 'mlf-ncg'
            require(cg_backends.get('lib-a/0.1.0/library') == exp_a and cg_backends.get('lib-b/0.1.0/library') == exp_b,
                    f'{mb_label}: expected bidirectional codegen proofs ({exp_a}/{exp_b}), got {cg_backends}')
            require((b_mb1 / f'bin/alpha{exe}').read_bytes() == (b_mb4 / f'bin/alpha{exe}').read_bytes(),
                    f'{mb_label}: j=1 vs j=4 mixed-backend binary differed')

        # 8i: P0-B / P1-C Real unmodified v1 mlf-build-runner replay of a pipelined plan.bin:
        #     exact ordered task, edge, plan/invocation digest, and full artifact parity,
        #     plus negative controls for cached-provenance mismatch, opposite-variant
        #     receipt substitution, wrong-target/cache-dir substitution, and cross-crate receipt substitution.
        def parse_plan_bin_tasks(plan_bytes):
            fields = plan_bytes.decode('utf-8').split('\0')[:-1]
            require(fields[0] == 'MLF_BUILD_PLAN' and fields[1] == '1', f'bad plan header: {fields[:5]}')
            count = int(fields[4])
            idx = 5
            parsed = []
            for _ in range(count):
                tid = fields[idx]
                dep_n = int(fields[idx + 2])
                deps = fields[idx + 3:idx + 3 + dep_n]
                idx += 3 + dep_n
                idx += 4  # cwd, stdin, stdout, stderr
                argc = int(fields[idx])
                idx += 1 + argc
                parsed.append((tid, deps))
            require(idx == len(fields), f'trailing fields in plan.bin: {idx} != {len(fields)}')
            return parsed

        b_rep = case / 'mp2a-v1-replay'
        rep_cache = case / 'mp2a-v1-replay-cache'
        run([manager, '--manifest', root, '--compiler', compiler, '--offline', '--locked',
             *backend_args, '--jobs', '4', '--cache-dir', rep_cache, '--build-dir', b_rep,
             'build', '--target', 'alpha'], case, env=clean_env)
        rep_src = json.loads((b_rep / 'build-report.json').read_bytes())
        inv_rep, orig_rep_out = check_evidence_common(rep_src, 4, expect_external_runner=False)
        sched_jobs_src = rep_src['scheduler'][0]['jobs']
        plan_edges = parse_plan_bin_tasks((inv_rep / 'plan.bin').read_bytes())
        require(plan_edges == [(j['id'], j['dependencies']) for j in sched_jobs_src],
                f'plan.bin task/edge order mismatch: {plan_edges}')
        orig_job_keys = {
            j['id']: (
                json.loads((inv_rep / 'jobs' / j['id'] / 'result.json').read_bytes())['result']['key'],
                json.loads((inv_rep / 'jobs' / j['id'] / 'result.json').read_bytes())['result']['files'],
            )
            for j in sched_jobs_src
        }
        orig_rep_nat = {
            row['key']: {
                str(p.relative_to(rep_cache / row['key'])): p.read_bytes()
                for p in sorted((rep_cache / row['key']).rglob('*')) if p.is_file()
            }
            for row in rep_src['builds'] if row['kind'] == 'native crate library'
        }
        # Clear job receipts and native cache entries so v1 mlf-build-runner truly re-executes __build-worker!
        for row in rep_src['builds']:
            if row['kind'] == 'native crate library':
                shutil.rmtree(rep_cache / row['key'], ignore_errors=True)
        for jdir in (inv_rep / 'jobs').iterdir():
            for fname in ('result.json', 'build-report.json'):
                fp = jdir / fname
                if fp.exists():
                    fp.unlink()
        replay_res_path = inv_rep / 'replay-result.json'
        run([real_runner, inv_rep / 'plan.bin', replay_res_path], case, env=clean_env)
        replay_out = json.loads(replay_res_path.read_bytes())
        require(replay_out.get('complete') is True and replay_out.get('exit_code') == 0,
                f'v1 mlf-build-runner replay of pipelined plan failed: {replay_out}')
        require(replay_out.get('invocation_id') == orig_rep_out.get('invocation_id')
                and replay_out.get('plan_digest') == orig_rep_out.get('plan_digest'),
                f'v1 replay invocation/plan digest mismatch: {replay_out}')
        require([t['id'] for t in replay_out['tasks']] == [t['id'] for t in orig_rep_out['tasks']]
                and [t['id'] for t in replay_out['tasks']] == [j['id'] for j in sched_jobs_src],
                'v1 replay ordered task list drifted from original schedule')
        require(all(t['state'] == 'succeeded' for t in replay_out['tasks']),
                f'v1 replay did not succeed all pipelined tasks: {replay_out}')
        replayed_job_keys = {
            j['id']: (
                json.loads((inv_rep / 'jobs' / j['id'] / 'result.json').read_bytes())['result']['key'],
                json.loads((inv_rep / 'jobs' / j['id'] / 'result.json').read_bytes())['result']['files'],
            )
            for j in sched_jobs_src
        }
        require(replayed_job_keys == orig_job_keys,
                f'v1 replay artifact keys/digests differed from original: {replayed_job_keys} != {orig_job_keys}')
        for nid in ('native-prelude-lib-a', 'native-prelude-lib-b', 'native-prelude-lib-c'):
            nres = json.loads((inv_rep / 'jobs' / nid / 'result.json').read_bytes())['result']
            require(not nres.get('cached', True) and nres.get('status') == 'eligible',
                    f'v1 replay did not freshly execute {nid} via __build-worker: {nres}')
        replayed_rep_nat = {
            row['key']: {
                str(p.relative_to(rep_cache / row['key'])): p.read_bytes()
                for p in sorted((rep_cache / row['key']).rglob('*')) if p.is_file()
            }
            for row in rep_src['builds'] if row['kind'] == 'native crate library'
        }
        require(replayed_rep_nat == orig_rep_nat,
                'v1 mlf-build-runner replay produced different native library artifacts than in-process-concurrent')
        inv_id_rep = rep_src['scheduler'][0]['invocation_id']
        nat_a_res_path = inv_rep / 'jobs/native-prelude-lib-a/result.json'
        nat_a_rep_path = inv_rep / 'jobs/native-prelude-lib-a/build-report.json'
        nat_a_orig_res = nat_a_res_path.read_bytes()
        nat_a_orig_rep = nat_a_rep_path.read_bytes()
        nat_b_res_path = inv_rep / 'jobs/native-prelude-lib-b/result.json'
        nat_b_rep_path = inv_rep / 'jobs/native-prelude-lib-b/build-report.json'
        nat_b_orig_res = nat_b_res_path.read_bytes()
        nat_b_orig_rep = nat_b_rep_path.read_bytes()
        # Negative 1: cached-provenance mismatch (flip cached in result.json while build-report.json disagrees)
        lib_a_res_path = inv_rep / 'jobs/library-prelude-lib-a/result.json'
        lib_a_orig_bytes = lib_a_res_path.read_bytes()
        lib_a_res_doc = json.loads(lib_a_orig_bytes)
        lib_a_res_doc['result']['cached'] = not lib_a_res_doc['result']['cached']
        lib_a_res_path.write_text(json.dumps(lib_a_res_doc, separators=(',', ':')) + '\n')
        bad_worker_cached = run([manager, '__build-worker', inv_rep / 'context.json',
                                 inv_id_rep, 'native-prelude-lib-a'],
                                case, success=False, env=clean_env)
        require(b'invalid worker cached provenance' in bad_worker_cached.stderr
                or b'invalid checked library receipt' in bad_worker_cached.stderr,
                f'mismatched cached provenance was not rejected: {bad_worker_cached.stderr}')
        lib_a_res_path.write_bytes(lib_a_orig_bytes)
        nat_a_rep_path.write_bytes(nat_a_orig_rep)

        # Negative 1b: the embedded reports still carry the exact original rows.
        reject_missing_provenance(manager, case, rep_src['scheduler'][0], 'library-prelude-lib-a',
                                  'native-prelude-lib-a', 'crates', clean_env)
        reject_missing_provenance(manager, case, rep_src['scheduler'][0], 'target-e-alpha',
                                  'emit-e-alpha', 'crates', clean_env)

        # Negative 2: wrong-cache-dir / wrong-target native receipt
        wrong_cache_dir = case / 'wrong-cache-shadow'
        wrong_cache_dir.mkdir()
        nat_a_doc = json.loads(nat_a_orig_res)
        nat_a_key = nat_a_doc['result']['key']
        shutil.copytree(rep_cache / nat_a_key, wrong_cache_dir / nat_a_key)
        nat_a_doc['result']['artifact'] = str(wrong_cache_dir / nat_a_key)
        nat_a_doc['result']['receipt'] = str(wrong_cache_dir / nat_a_key / 'artifact.json')
        nat_a_res_path.write_text(json.dumps(nat_a_doc, separators=(',', ':')) + '\n')
        bad_wrong_cache = run([manager, '__build-worker', inv_rep / 'context.json',
                               inv_id_rep, 'native-prelude-lib-b'],
                              case, success=False, env=clean_env)
        require(b'worker artifact failed validation' in bad_wrong_cache.stderr
                or b'native library receipt does not match' in bad_wrong_cache.stderr,
                f'wrong-cache-dir native receipt was not rejected: {bad_wrong_cache.stderr}')
        # Wrong-target mutation inside native receipt inputs
        nat_a_doc2 = json.loads(nat_a_orig_res)
        nat_a_doc2['result']['inputs']['target']['target_triple'] = 'wrong-target-triple'
        nat_a_res_path.write_text(json.dumps(nat_a_doc2, separators=(',', ':')) + '\n')
        bad_wrong_target = run([manager, '__build-worker', inv_rep / 'context.json',
                                inv_id_rep, 'native-prelude-lib-b'],
                               case, success=False, env=clean_env)
        require(b'worker artifact failed validation' in bad_wrong_target.stderr
                or b'native library receipt does not match' in bad_wrong_target.stderr,
                f'wrong-target native receipt was not rejected: {bad_wrong_target.stderr}')
        nat_a_res_path.write_bytes(nat_a_orig_res)
        nat_b_rep_path.write_bytes(nat_b_orig_rep)

        # Negative 3: substituted-receipt (native-prelude-lib-a substituted into native-prelude-lib-b)
        sub_doc = json.loads(nat_a_orig_res)
        sub_doc['id'] = 'native-prelude-lib-b'
        nat_b_res_path.write_text(json.dumps(sub_doc, separators=(',', ':')) + '\n')
        nat_b_rep_path.write_bytes(nat_a_orig_rep)
        bad_sub_worker = run([manager, '__build-worker', inv_rep / 'context.json',
                              inv_id_rep, 'target-e-alpha'],
                             case, success=False, env=clean_env)
        require(b'native library receipt does not match' in bad_sub_worker.stderr,
                f'substituted native receipt was not rejected by target consumer: {bad_sub_worker.stderr}')
        nat_b_res_path.write_bytes(nat_b_orig_res)
        nat_b_rep_path.write_bytes(nat_b_orig_rep)

        # Negative 4: P0-B opposite-variant native receipt substitution (no-prelude substituted into prelude)
        manifest(case / 'dual_base', 'dual-base', library={'modules': {'DualBase': 'DualBase.emlf'}})
        (case / 'dual_base' / 'DualBase.emlf').write_text(
            '-- mlf:syntax mlf-haskell-v1\nmodule DualBase (dVal) where\ndVal = 17\n'
        )
        manifest(
            case / 'dual_mid', 'dual-mid',
            dependencies={'dual-base': {'path': '../dual_base'}},
            library={'modules': {'DualMid': 'DualMid.emlf'}},
        )
        (case / 'dual_mid' / 'DualMid.emlf').write_text(
            '-- mlf:syntax mlf-haskell-v1\nmodule DualMid (mVal) where\nimport MLF.Primitive\nimport DualBase (dVal)\nmVal = addInt dVal 5\n'
        )
        root_dual = manifest(
            case / 'dual_app', 'dual-app',
            dependencies={'dual-mid': {'path': '../dual_mid'}, 'dual-base': {'path': '../dual_base'}},
            executables={
                'normal': {'main': 'Normal.emlf'},
                'bare': {'main': 'Bare.emlf', 'no-prelude': True},
            },
        )
        (case / 'dual_app' / 'Normal.emlf').write_text(
            '-- mlf:syntax mlf-haskell-v1\nmodule Main where\nimport MLF.Primitive\nimport DualMid (mVal)\nmain = printInt mVal\n'
        )
        (case / 'dual_app' / 'Bare.emlf').write_text(
            '-- mlf:syntax mlf-haskell-v1\nmodule Main where\nimport MLF.Primitive\nimport DualMid (mVal)\nmain = printInt mVal\n'
        )
        run([manager, '--manifest', root_dual, '--compiler', compiler, '--offline', *backend_args, 'lock'], case, env=clean_env)
        b_dual = case / 'dual-build'
        dual_cache = case / 'dual-cache'
        # Build an older valid pair for each of base and mid in this very cache.
        # Only base's source changes. Mid's own module and all tool inputs stay put.
        base_source = case / 'dual_base/DualBase.emlf'
        current_source = base_source.read_bytes()
        old_build = case / 'dual-old'
        try:
            base_source.write_bytes(current_source.replace(b'dVal = 17', b'dVal = 18'))
            run([manager, '--manifest', root_dual, '--compiler', compiler, '--offline', '--locked',
                 *backend_args, '--jobs', '4', '--cache-dir', dual_cache, '--build-dir', old_build,
                 'build', '--target', 'normal'], case, env=clean_env)
        finally:
            base_source.write_bytes(current_source)
        old_inv, _ = check_evidence_common(json.loads((old_build / 'build-report.json').read_bytes()), 4,
                                           expect_external_runner=False)
        run([manager, '--manifest', root_dual, '--compiler', compiler, '--offline', '--locked',
             *backend_args, '--jobs', '4', '--cache-dir', dual_cache, '--build-dir', b_dual,
             'build'], case, env=clean_env)
        rep_dual = json.loads((b_dual / 'build-report.json').read_bytes())
        inv_dual, _ = check_evidence_common(rep_dual, 4, expect_external_runner=False)
        inv_id_dual = rep_dual['scheduler'][0]['invocation_id']
        # Substitute both checked and native receipts, including their genuine
        # reports. Rebinding only the invocation envelope defeats a superficial
        # identity check without corrupting either content-addressed artifact.
        for package, changed in (('dual-base', 'sources'), ('dual-mid', 'dependencies')):
            target_report = inv_dual / 'jobs/target-e-normal/build-report.json'
            saved = {target_report: target_report.read_bytes()}
            try:
                for stage in ('library', 'native'):
                    identity = f'{stage}-prelude-{package}'
                    old_job = old_inv / 'jobs' / identity
                    job = inv_dual / 'jobs' / identity
                    res, rep = job / 'result.json', job / 'build-report.json'
                    saved[res], saved[rep] = res.read_bytes(), rep.read_bytes()
                    old = json.loads((old_job / 'result.json').read_bytes())
                    active = json.loads(saved[res])
                    require(old['result']['key'] != active['result']['key'], f'{identity} did not change')
                    if stage == 'library':
                        old_inputs = json.loads(Path(old['result']['receipt']).read_bytes())['inputs']
                        inputs = json.loads(Path(active['result']['receipt']).read_bytes())['inputs']
                        require(old_inputs.pop(changed) != inputs.pop(changed) and old_inputs == inputs,
                                f'{identity} must differ only in scheduled {changed}')
                    old['invocation_id'] = inv_id_dual
                    res.write_text(json.dumps(old, separators=(',', ':')) + '\n')
                    rep.write_bytes((old_job / 'build-report.json').read_bytes())
                bad_pair = run([manager, '__build-worker', inv_dual / 'context.json', inv_id_dual, 'target-e-normal'],
                               case, success=False, env=clean_env)
                expected = f'checked library artifact does not match scheduled inputs: {package}/0.1.0/library'
                require(expected.encode() in bad_pair.stderr,
                        f'stale pair {package} was not rejected for {changed}: {bad_pair.stderr}')
                if package == 'dual-base':
                    # A checkout rollback cannot replace the initial snapshot
                    # bound to context.json, even in an isolated replay worker.
                    base_source.write_bytes(current_source.replace(b'dVal = 17', b'dVal = 18'))
                    bad_snapshot = run([manager, '__build-worker', inv_dual / 'context.json',
                                        inv_id_dual, 'native-prelude-dual-base'], case, success=False, env=clean_env)
                    require(expected.encode() in bad_snapshot.stderr,
                            f'replay accepted a different source snapshot: {bad_snapshot.stderr}')
            finally:
                base_source.write_bytes(current_source)
                for path, data in saved.items():
                    path.write_bytes(data)

        bare_nat_res = json.loads((inv_dual / 'jobs/native-no-prelude-dual-base/result.json').read_bytes())
        bare_nat_rep = (inv_dual / 'jobs/native-no-prelude-dual-base/build-report.json').read_bytes()
        forged_pre = dict(bare_nat_res)
        forged_pre['id'] = 'native-prelude-dual-base'
        (inv_dual / 'jobs/native-prelude-dual-base/result.json').write_text(
            json.dumps(forged_pre, separators=(',', ':')) + '\n'
        )
        (inv_dual / 'jobs/native-prelude-dual-base/build-report.json').write_bytes(bare_nat_rep)
        dual_mid_rep_path = inv_dual / 'jobs/native-prelude-dual-mid/build-report.json'
        dual_mid_orig_rep = dual_mid_rep_path.read_bytes()
        bad_opp_nat = run([manager, '__build-worker', inv_dual / 'context.json',
                           inv_id_dual, 'native-prelude-dual-mid'],
                          case, success=False, env=clean_env)
        require(b'native library receipt does not match' in bad_opp_nat.stderr,
                f'P0-B: opposite-variant native receipt was NOT rejected by upstream native consumer: {bad_opp_nat.stderr}')
        dual_mid_rep_path.write_bytes(dual_mid_orig_rep)
        bad_opp_tgt = run([manager, '__build-worker', inv_dual / 'context.json',
                           inv_id_dual, 'target-e-normal'],
                          case, success=False, env=clean_env)
        require(b'native library receipt does not match' in bad_opp_tgt.stderr,
                f'P0-B: opposite-variant native receipt was NOT rejected by target consumer: {bad_opp_tgt.stderr}')

        # 8j: Fallback boundaries: --link-mode ir on j=2 (0 native jobs, in-process-concurrent)
        b_ir2 = case / 'mp2a-ir-j2'
        run([manager, '--manifest', root, '--compiler', compiler, '--offline', '--locked',
             '--jobs', '2', '--cache-dir', case / 'mp2a-ir-j2-cache', '--build-dir', b_ir2,
             'build', '--link-mode', 'ir', '--target', 'alpha'], case, env=clean_env)
        rep_ir2 = json.loads((b_ir2 / 'build-report.json').read_bytes())
        check_evidence_common(rep_ir2, 2, expect_external_runner=False)
        require(not any(j['kind'] == 'native' for j in rep_ir2['scheduler'][0]['jobs']),
                'ir link-mode must not emit native jobs')

        # 8k: P0-D / P1-C Malformed native receipts, exact disk/stamp inventory & non-string digest safety:
        #     (a) Stray unit.o dropped into legally unsupported LLVM native dir -> rejected & rebuilt cleanly
        (unsup_dir / 'unit.o').write_bytes(b'stray-object')
        b_unsup_stray = case / 'unsup-stray-rebuild'
        run([manager, '--manifest', root_unsup, '--compiler', compiler, '--offline', '--locked',
             '--backend=llvm', '--jobs', '2', '--cache-dir', unsup_cache, '--build-dir', b_unsup_stray,
             'build', '--target', 'uapp'], case, env=clean_env)
        rep_unsup_stray = json.loads((b_unsup_stray / 'build-report.json').read_bytes())
        check_evidence_common(rep_unsup_stray, 2, expect_external_runner=False)
        unsup_stray_row = next(r for r in rep_unsup_stray['builds'] if r['job_id'] == 'native-prelude-type-only-lib')
        require(not unsup_stray_row['cached'] and not (unsup_dir / 'unit.o').exists(),
                f'stray unit.o in unsupported native dir was not rejected & cleaned: {unsup_stray_row}')

        #     (b) Unlisted extra file in eligible native dir -> rejected by exact inventory & rebuilt
        mal_cache = case / 'mp2a-malformed-cache'
        b_mal_cold = case / 'mp2a-malformed-cold'
        run([manager, '--manifest', root, '--compiler', compiler, '--offline', '--locked',
             *backend_args, '--jobs', '2', '--cache-dir', mal_cache, '--build-dir', b_mal_cold,
             'build', '--target', 'alpha'], case, env=clean_env)
        rep_mal_cold = json.loads((b_mal_cold / 'build-report.json').read_bytes())
        mal_key = next(r['key'] for r in rep_mal_cold['builds'] if r['job_id'] == 'native-prelude-lib-a')
        mal_dir = mal_cache / mal_key
        (mal_dir / 'stray-extra.tmp').write_bytes(b'unlisted-file')
        b_mal_stray = case / 'mp2a-malformed-stray-rebuild'
        run([manager, '--manifest', root, '--compiler', compiler, '--offline', '--locked',
             *backend_args, '--jobs', '2', '--cache-dir', mal_cache, '--build-dir', b_mal_stray,
             'build', '--target', 'alpha'], case, env=clean_env)
        rep_mal_stray = json.loads((b_mal_stray / 'build-report.json').read_bytes())
        check_evidence_common(rep_mal_stray, 2, expect_external_runner=False)
        mal_stray_row = next(r for r in rep_mal_stray['builds'] if r['job_id'] == 'native-prelude-lib-a')
        require(not mal_stray_row['cached'] and not (mal_dir / 'stray-extra.tmp').exists(),
                f'P0-D: unlisted extra file in eligible native dir escaped validation: {mal_stray_row}')

        #     (c) P0-D LLVM counterexample: remove library.ll from disk AND from artifact.json.files -> rejected & rebuilt
        mal_llvm_cache = case / 'mp2a-malformed-llvm-cache'
        b_mal_llvm = case / 'mp2a-malformed-llvm-cold'
        run([manager, '--manifest', root, '--compiler', compiler, '--offline', '--locked',
             '--backend=llvm', '--jobs', '2', '--cache-dir', mal_llvm_cache, '--build-dir', b_mal_llvm,
             'build', '--target', 'alpha'], case, env=clean_env)
        rep_mal_llvm = json.loads((b_mal_llvm / 'build-report.json').read_bytes())
        mal_llvm_key = next(r['key'] for r in rep_mal_llvm['builds'] if r['job_id'] == 'native-prelude-lib-a')
        mal_llvm_dir = mal_llvm_cache / mal_llvm_key
        (mal_llvm_dir / 'library.ll').unlink()
        llvm_stamp_doc = json.loads((mal_llvm_dir / 'artifact.json').read_bytes())
        llvm_stamp_doc['files'].pop('library.ll', None)
        (mal_llvm_dir / 'artifact.json').write_text(json.dumps(llvm_stamp_doc, separators=(',', ':')) + '\n')
        b_mal_llvm_reb = case / 'mp2a-malformed-llvm-rebuild'
        run([manager, '--manifest', root, '--compiler', compiler, '--offline', '--locked',
             '--backend=llvm', '--jobs', '2', '--cache-dir', mal_llvm_cache, '--build-dir', b_mal_llvm_reb,
             'build', '--target', 'alpha'], case, env=clean_env)
        rep_mal_llvm_reb = json.loads((b_mal_llvm_reb / 'build-report.json').read_bytes())
        check_evidence_common(rep_mal_llvm_reb, 2, expect_external_runner=False)
        mal_llvm_row = next(r for r in rep_mal_llvm_reb['builds'] if r['job_id'] == 'native-prelude-lib-a')
        require(not mal_llvm_row['cached'] and (mal_llvm_dir / 'library.ll').is_file(),
                f'P0-D: missing LLVM library.ll escaped inventory validation: {mal_llvm_row}')

        #     (d) P0-D Non-string digest value in artifact.json.files -> rejected cleanly (no J.text panic!)
        bad_type_stamp = json.loads((mal_dir / 'artifact.json').read_bytes())
        bad_type_stamp['files']['contract.json'] = 12345
        (mal_dir / 'artifact.json').write_text(json.dumps(bad_type_stamp, separators=(',', ':')) + '\n')
        b_mal_type = case / 'mp2a-malformed-type-rebuild'
        run([manager, '--manifest', root, '--compiler', compiler, '--offline', '--locked',
             *backend_args, '--jobs', '2', '--cache-dir', mal_cache, '--build-dir', b_mal_type,
             'build', '--target', 'alpha'], case, env=clean_env)
        rep_mal_type = json.loads((b_mal_type / 'build-report.json').read_bytes())
        check_evidence_common(rep_mal_type, 2, expect_external_runner=False)
        mal_type_row = next(r for r in rep_mal_type['builds'] if r['job_id'] == 'native-prelude-lib-a')
        require(not mal_type_row['cached'],
                f'P0-D: non-string digest value was not rejected & rebuilt cleanly: {mal_type_row}')

        #     (e) P1-C Internally consistent malformed native.json (with matching updated artifact.json digest)
        #         exercises semantic admission validation rather than ordinary checksum mismatch.
        mal_nat_doc = json.loads((mal_dir / 'native.json').read_bytes())
        mal_nat_doc['status'] = 'unsupported'
        mal_nat_doc['reason'] = ''
        mal_nat_doc.pop('sha256', None)
        mal_nat_doc.pop('unfoldings_sha256', None)
        mal_nat_bytes = (json.dumps(mal_nat_doc, separators=(',', ':')) + '\n').encode('utf-8')
        (mal_dir / 'native.json').write_bytes(mal_nat_bytes)
        mal_stamp_consistent = json.loads((mal_dir / 'artifact.json').read_bytes())
        mal_stamp_consistent['files']['native.json'] = hashlib.sha256(mal_nat_bytes).hexdigest()
        (mal_dir / 'artifact.json').write_text(json.dumps(mal_stamp_consistent, separators=(',', ':')) + '\n')
        b_mal_reb = case / 'mp2a-malformed-rebuild'
        run([manager, '--manifest', root, '--compiler', compiler, '--offline', '--locked',
             *backend_args, '--jobs', '2', '--cache-dir', mal_cache, '--build-dir', b_mal_reb,
             'build', '--target', 'alpha'], case, env=clean_env)
        rep_mal_reb = json.loads((b_mal_reb / 'build-report.json').read_bytes())
        check_evidence_common(rep_mal_reb, 2, expect_external_runner=False)
        mal_reb_row = next(r for r in rep_mal_reb['builds'] if r['job_id'] == 'native-prelude-lib-a')
        require(not mal_reb_row['cached'] and (mal_dir / 'unit.o').is_file() and (mal_dir / 'unfoldings.mlfu').is_file(),
                f'internally consistent malformed native.json was not rejected & rebuilt cleanly: {mal_reb_row}')

        # 8l: P1-4 Near-limit 8 MiB stack (ulimit -s 8192) pipelined 24-crate chain:
        #     cold build, warm build, and late failure under 8 MiB native stack.
        chain_root_dir = case / 'stack8m_chain'
        chain_root_dir.mkdir()
        chain_len = 24
        for idx in range(chain_len):
            cname = f'chain-{idx:02d}'
            cdir = chain_root_dir / cname
            mod_name = f'Chain{idx:02d}'
            if idx == 0:
                manifest(cdir, cname, library={'modules': {mod_name: f'{mod_name}.emlf'}})
                (cdir / f'{mod_name}.emlf').write_text(
                    f'module {mod_name} (v{idx:02d}) where\nv{idx:02d} = 1\n'
                )
            else:
                prev_name = f'chain-{idx - 1:02d}'
                prev_mod = f'Chain{idx - 1:02d}'
                manifest(cdir, cname,
                         dependencies={prev_name: {'path': f'../{prev_name}'}},
                         library={'modules': {mod_name: f'{mod_name}.emlf'}})
                (cdir / f'{mod_name}.emlf').write_text(
                    f'module {mod_name} (v{idx:02d}) where\nimport {prev_mod} (v{idx - 1:02d})\n'
                    f'v{idx:02d} = v{idx - 1:02d} + 1\n'
                )
        last_name = f'chain-{chain_len - 1:02d}'
        last_mod = f'Chain{chain_len - 1:02d}'
        chain_app_manifest = manifest(
            chain_root_dir / 'chain_app', 'chain-app',
            dependencies={last_name: {'path': f'../{last_name}'}},
            executables={'capp': {'main': 'Main.emlf'}},
        )
        (chain_root_dir / 'chain_app' / 'Main.emlf').write_text(
            f'module Main where\nimport {last_mod} (v{chain_len - 1:02d})\n'
            f'main = printInt v{chain_len - 1:02d}\n'
        )
        run([manager, '--manifest', chain_app_manifest, '--compiler', compiler, '--offline',
             *backend_args, 'lock'], case, env=clean_env)
        chain_cache = case / 'stack8m-cache'
        b_chain = case / 'stack8m-build'
        run(['/bin/sh', '-c', 'ulimit -s 8192 && exec "$@"', '--',
             manager, '--manifest', chain_app_manifest, '--compiler', compiler, '--offline', '--locked',
             *backend_args, '--jobs', '4', '--cache-dir', chain_cache, '--build-dir', b_chain,
             'build', '--target', 'capp'], case, env=clean_env)
        rep_chain = json.loads((b_chain / 'build-report.json').read_bytes())
        check_evidence_common(rep_chain, 4, expect_external_runner=False)
        require(len(rep_chain['scheduler'][0]['jobs']) == chain_len * 2 + 6,
                f'expected {chain_len * 2 + 6} pipelined chain jobs, got {len(rep_chain["scheduler"][0]["jobs"])}')
        require(run([b_chain / f'bin/capp{exe}'], case).stdout == f'{chain_len}\n'.encode(), 'chain_app output')
        prior_capp = (b_chain / f'bin/capp{exe}').read_bytes()
        # Warm 8 MiB stack run hits 100% cache
        b_chain_warm = case / 'stack8m-warm'
        run(['/bin/sh', '-c', 'ulimit -s 8192 && exec "$@"', '--',
             manager, '--manifest', chain_app_manifest, '--compiler', compiler, '--offline', '--locked',
             *backend_args, '--jobs', '4', '--cache-dir', chain_cache, '--build-dir', b_chain_warm,
             'build', '--target', 'capp'], case, env=clean_env)
        rep_chain_warm = json.loads((b_chain_warm / 'build-report.json').read_bytes())
        check_evidence_common(rep_chain_warm, 4, expect_external_runner=False)
        require(all(r['cached'] for r in rep_chain_warm['builds']), '8 MiB warm chain unexpectedly rebuilt')
        # Late failure on the final library native job under 8 MiB stack
        last_nat_key = next(r['key'] for r in rep_chain['builds'] if r['job_id'] == f'native-prelude-{last_name}')
        shutil.rmtree(chain_cache / last_nat_key)
        late_clang = case / 'clang-chain-late-fail.sh'
        late_clang.write_text(
            '#!/bin/sh\n'
            'for arg in "$@"; do\n'
            '  case "$arg" in\n'
            '    */library.ll)\n'
            '      wdir=$(dirname "$arg")\n'
            f'      if grep -q \'"crate_id":"{last_name}/0.1.0/library"\' "$wdir/contract.json" 2>/dev/null; then\n'
            '        echo "simulated 8MiB late native failure" >&2\n'
            '        exit 23\n'
            '      fi\n'
            '      ;;\n'
            '  esac\n'
            'done\n'
            f'exec {shlex.quote(clang_real)} "$@"\n'
        )
        late_clang.chmod(late_clang.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
        late_backend_args = (
            [*backend_args, '--backend-crate', f'{last_name}/0.1.0/library=llvm']
            if backend == 'mlf-ncg' else list(backend_args)
        )
        run(['/bin/sh', '-c', 'ulimit -s 8192 && exec "$@"', '--',
             manager, '--manifest', chain_app_manifest, '--compiler', compiler, '--clang', late_clang,
             '--offline', '--locked', *late_backend_args, '--jobs', '4',
             '--cache-dir', chain_cache, '--build-dir', b_chain,
             'build', '--target', 'capp'], case, success=False, env=clean_env)
        rep_late = json.loads((b_chain / 'build-report.json').read_bytes())
        require(not rep_late['complete'], '8 MiB late failure must not mark report complete')
        inv_late = Path(rep_late['scheduler'][-1]['plan']).parent
        tasks_late = {t['id']: t for t in rep_late['scheduler_results'][-1]['tasks']}
        require(tasks_late[f'native-prelude-{last_name}']['state'] == 'failed'
                and tasks_late[f'native-prelude-{last_name}']['exit_code'] == 23,
                f'expected late native failure exit 23: {tasks_late[f"native-prelude-{last_name}"]}')
        for bid in ('target-e-capp', 'emit-e-capp', 'object-e-capp', 'link-e-capp', 'assemble-e-capp'):
            bt = tasks_late[bid]
            require(bt['state'] == 'blocked' and bt['exit_code'] == 125 and bt['pid'] == 0,
                    f'8 MiB late failure downstream {bid} not blocked: {bt}')
        require((b_chain / f'bin/capp{exe}').read_bytes() == prior_capp,
                '8 MiB late failure modified previously published binary')
        require(not [p for p in chain_cache.iterdir() if '.work-' in p.name],
                '8 MiB late failure leaked .work- dirs')
        require(not list((inv_late / 'jobs').rglob('native-req-*')),
                '8 MiB late failure leaked native-req-* dirs')

        # 8m: P1-C Genuine near-limit planning & split-to-unsplit deadline boundary (2,386 jobs)
        #     under 8 MiB stack (ulimit -s 8192):
        #     With default 1800s per-job timeout, floor((4294967 - 60) / 1800) == 2386 jobs.
        #     10 chained libraries + T executable targets yield:
        #       baseJobs  = 1 (runtime) + 10 (libs) + 5*T
        #       splitJobs = 1 (runtime) + 20 (libs+natives) + 5*T
        #     - T=473: splitJobs=2386 -> admitted as pipelined in-process-concurrent (10 native jobs)
        #     - T=475: baseJobs=2386, splitJobs=2396 > 2386 -> split-to-unsplit fallback (in-process-concurrent, 0 native jobs)
        #     - T=476: baseJobs=2391 > 2386 -> external-runner fallback (0 native jobs)
        lim_root = case / 'deadline_boundary_suite'
        lim_root.mkdir()
        lim_libs = 10
        for idx in range(lim_libs):
            lname = f'lim-{idx:02d}'
            ldir = lim_root / lname
            lmod = f'Lim{idx:02d}'
            if idx == 0:
                manifest(ldir, lname, library={'modules': {lmod: f'{lmod}.emlf'}})
                # Intentional type error so the 2386-job graph fails immediately on lim-00
                # and exercises full O(V+E) stack-safe planning + blocked propagation under 8 MiB stack.
                (ldir / f'{lmod}.emlf').write_text(f'module {lmod} (v00) where\nv00 :: Int\nv00 = True\n')
            else:
                prev = f'lim-{idx - 1:02d}'
                pmod = f'Lim{idx - 1:02d}'
                manifest(ldir, lname,
                         dependencies={prev: {'path': f'../{prev}'}},
                         library={'modules': {lmod: f'{lmod}.emlf'}})
                (ldir / f'{lmod}.emlf').write_text(
                    f'module {lmod} (v{idx:02d}) where\nimport {pmod} (v{idx - 1:02d})\nv{idx:02d} = v{idx - 1:02d} + 1\n'
                )
        lim_last = f'lim-{lim_libs - 1:02d}'
        lim_last_mod = f'Lim{lim_libs - 1:02d}'
        lim_cache = case / 'deadline-boundary-cache'
        for t_count, exp_exec, exp_jobs, exp_natives in (
            (473, 'in-process-concurrent', 2386, 10),
            (475, 'in-process-concurrent', 2386, 0),
            (476, 'external-runner', 2391, 0),
        ):
            app_dir = lim_root / f'lim_app_{t_count}'
            exes = {
                f't{i:03d}': {'main': 'Main.emlf', 'dependencies': [lim_last]}
                for i in range(t_count)
            }
            lim_manifest = manifest(
                app_dir, f'lim-app-{t_count}',
                dependencies={lim_last: {'path': f'../{lim_last}'}},
                executables=exes,
            )
            (app_dir / 'Main.emlf').write_text(
                f'module Main where\nimport {lim_last_mod} (v{lim_libs - 1:02d})\nmain = printInt v{lim_libs - 1:02d}\n'
            )
            run([manager, '--manifest', lim_manifest, '--compiler', compiler, '--offline',
                 *backend_args, 'lock'], case, env=clean_env)
            b_lim = case / f'lim-build-{t_count}'
            run(['/bin/sh', '-c', 'ulimit -s 8192 && exec "$@"', '--',
                 manager, '--manifest', lim_manifest, '--compiler', compiler, '--offline', '--locked',
                 *backend_args, '--jobs', '4', '--cache-dir', lim_cache, '--build-dir', b_lim,
                 'build'], case, success=False, env=clean_env)
            rep_lim = json.loads((b_lim / 'build-report.json').read_bytes())
            sched_lim = rep_lim['scheduler'][0]
            res_lim = rep_lim['scheduler_results'][0]
            require(sched_lim['execution'] == exp_exec,
                    f'P1-C boundary T={t_count}: expected execution={exp_exec}, got {sched_lim["execution"]}')
            require(len(sched_lim['jobs']) == exp_jobs,
                    f'P1-C boundary T={t_count}: expected {exp_jobs} jobs, got {len(sched_lim["jobs"])}')
            actual_natives = sum(1 for j in sched_lim['jobs'] if j['kind'] == 'native')
            require(actual_natives == exp_natives,
                    f'P1-C boundary T={t_count}: expected {exp_natives} native jobs, got {actual_natives}')
            lim_tasks = {t['id']: t for t in res_lim['tasks']}
            require(lim_tasks['library-prelude-lim-00']['state'] == 'failed',
                    f'P1-C boundary T={t_count}: expected lim-00 failed: {lim_tasks["library-prelude-lim-00"]}')
            blocked_cnt = sum(1 for t in res_lim['tasks'] if t['state'] == 'blocked')
            require(blocked_cnt == exp_jobs - 2,
                    f'P1-C boundary T={t_count}: expected {exp_jobs - 2} blocked tasks, got {blocked_cnt}')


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
    check_case('build-strategies/rejected-inputs', check_rejections, compiler, manager, plans, output, backend)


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
