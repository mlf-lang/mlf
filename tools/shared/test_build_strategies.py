#!/usr/bin/env python3
"""Exercise the public plan/build contract with a real compiler, manager and linker."""
import argparse
import hashlib
import itertools
import json
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / 'testing'))
import events


def require(condition, message):
    if not condition:
        raise AssertionError(message)


def run(argv, directory, *, success=True, stdin=b''):
    result = subprocess.run(list(map(str, argv)), cwd=directory, input=stdin,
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
        require(library.exists() == (schedule == 'fused'), f'{case}: dependency scheduling path')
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


def check_retired_options(compiler, plans, output):
    external = plans['multi'].parent
    work = plans['single'].parent / 'single-fused-ir' / 'work'
    spec = work / 'root/crate.spec'
    prefix = output / 'obsolete'
    interface = work / 'root/unit.mlfci'
    native = external / 'multi-fused-native' / 'work'
    plan = native / 'native-plan.json'
    old_commands = {
        '--compile-crate': [spec, '-o', prefix],
        '--compile-crate-to-llvm-gc': [spec, '-o', prefix],
        '--compile-crate-plan': [work / 'build.plan', spec, '-o', prefix],
        '--crate-to-llvm': [interface],
        '--crate-to-llvm-gc': [interface],
        '--crate-library-to-llvm': [native / 'libraries/numbers-lib/unit.mlfci',
                                    '--native-identity', 'a' * 64, '--native-contract', output / 'old.json'],
        '--crate-to-native-llvm': [native / 'root/unit.mlfci', '--native-dependencies', plan,
                                   '--native-plan-sha256', hashlib.sha256(plan.read_bytes()).hexdigest(),
                                   '--native-target', native / 'native-target.json',
                                   '--native-report', output / 'old-native.json'],
    }
    help_text = run([compiler, '--help', 'tools'], output).stdout.decode()
    for flag, args in old_commands.items():
        require(flag not in help_text.split(), f'{flag}: obsolete public entry still advertised')
        run([compiler, flag, *args], output, success=False)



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
    negative, retired = 'build-strategies/rejected-inputs', 'build-strategies/retired-stage-options'
    plans = {}
    for layout, case in [('single', 'local'), ('multi', 'external')]:
        work = output / case
        work.mkdir()
        plans[layout] = prepare(manager, work, layout == 'multi')
    for identity, (layout, schedule, link) in zip(ids, combinations):
        check_case(identity, compile_case, compiler, plans[layout], layout, schedule, link)
    check_case('build-strategies/offline-release-cache', check_offline_release, compiler, manager, plans, output)
    check_case(negative, check_rejections, compiler, plans, output)
    check_case(retired, check_retired_options, compiler, plans, output)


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
