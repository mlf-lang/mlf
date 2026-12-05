"""Exercise dependency preference through a real package build and native link."""
import base64
import hashlib
import json
import os
import re
import shutil
import zlib
from pathlib import Path

from test_direct import dependency_diagnostics, sha
from source_root_cli import UNIFIED_SOURCE


def check_package_dependencies(runner, tools, root, clang, gc):
    work = runner.root

    def manifest(name, **fields):
        directory = work / name
        directory.mkdir()
        data = dict(format=1, name=name, version='0.1.0', **fields)
        path = directory / 'mlf-package.json'
        path.write_text(json.dumps(data) + '\n')
        return path

    def check(condition, message):
        if not condition:
            raise ValueError(message)

    runner_path = work / 'mlf-build-runner'
    runner.run('package-runner', [clang, '-O2', '-std=c11', root / 'runtime/mlf_build_runner.c',
                                 '-o', runner_path])
    release = work / 'checked-release'
    shared = work / 'cache'
    exe = work / 'build/bin/mixed'
    compiler = tools / 'emlf'
    manager = tools / 'mlfpkg'

    def package(name, source, cache, directory, *action):
        result = runner.run(name, [manager, '--manifest', source, '--compiler', compiler, '--clang', clang,
                            '--gc-prefix', gc, '--runtime', root / 'runtime/mlf_runtime.c',
                            '--build-dir', directory, '--cache-dir', cache, '--jobs', '1', *action],
                            overrides={'MLF_BUILD_RUNNER': str(runner_path)}, timeout=300)
        check(b'dependency ' not in result.stdout, 'package command wrote dependency choices to stdout')
        return directory / 'build-report.json'

    sealed = manifest('sealed', library={'modules': {'Sealed': 'Sealed.emlf'}})
    (sealed.parent / 'Sealed.emlf').write_text('module Sealed (count) where\ncount n = addInt n 40\n')
    package('export-checked-release', sealed, work / 'release-cache', work / 'release-build', 'release', release)
    # The consumer gets only the checked release. Its store has never seen the producer.
    (sealed.parent / 'Sealed.emlf').unlink()
    fresh = manifest('fresh', library={'modules': {'Fresh': 'Fresh.emlf'}})
    implementation = fresh.parent / 'Fresh.emlf'
    implementation.write_text('module Fresh (count) where\ncount n = addInt n 5\n')
    composed = manifest('composed', library={'modules': {'Composed': 'Composed.emlf'}}, dependencies={
        'fresh': {'path': '../fresh'},
        'sealed': {'release': '../checked-release', 'sha256': sha(release / 'release.json')}})
    (composed.parent / 'Composed.emlf').write_text(
        'module Composed (total) where\nimport qualified Fresh\nimport qualified Sealed\n'
        'total n = addInt (Fresh.count n) (Sealed.count 1)\n')
    dormant = manifest('dormant', library={'modules': {'Dormant': 'Dormant.emlf'}})
    (dormant.parent / 'Dormant.emlf').write_text('module Dormant (Ticket(..), count) where\n'
                                                'data Ticket = Ticket Int\ncount n = addInt n 100\n')
    app = manifest('consumer', executables={'mixed': {'main': 'Main.emlf'}}, dependencies={
        'fresh': {'path': '../fresh'}, 'composed': {'path': '../composed'},
        'dormant': {'path': '../dormant'}, 'sealed': {'release': '../checked-release', 'sha256': sha(release / 'release.json')}})
    (app.parent / 'Main.emlf').write_text('module Main where\nimport qualified Fresh\nimport qualified Composed\n'
                                         'import qualified Dormant\n'
                                         'measure :: (Dormant.Ticket -> Dormant.Ticket) -> Int -> Int\n'
                                         'measure witness number = number\n'
                                         'main = printInt (measure (\\x -> x) (addInt (Composed.total 2) (Fresh.count 0)))\n')
    fresh_id = 'fresh/0.1.0/library'
    composed_id = 'composed/0.1.0/library'
    sealed_id = 'sealed/0.1.0/library'

    def build(name, chosen, expected):
        report_path = package(name, app, shared, work / 'build', 'build')
        report = json.loads(report_path.read_text())
        # Keep the evidence for this build before the next invocation replaces the report.
        (runner.output / (name + '.build-report.json')).write_bytes(report_path.read_bytes())
        check(report['complete'], name + ' left an incomplete build')
        raw = (runner.output / (name + '.stderr')).read_bytes()
        decisions, _ = dependency_diagnostics(raw)
        recorded = report['dependency_modes']
        for row in recorded:
            check({k: row[k] for k in ('dependency', 'mode', 'reason')} in decisions,
                  name + ' did not print the recorded decision')
        required = {(fresh_id, chosen), (composed_id, 'native'),
                    (sealed_id, 'ir'), ('dormant/0.1.0/library', 'unused')}
        check(required <= {(row['dependency'], row['mode']) for row in recorded if row['stage'] == 'link'},
              name + ' selected the wrong artifact for a direct dependency')
        check(len(report['codegen']) == 1, name + ' did not emit exactly one executable')
        folder = Path(report['codegen'][0]['query_report']).parent
        inventory = json.loads((folder / 'native-dependencies.json').read_text())
        check(required <= {(r['dependency'], r['mode']) for r in inventory['dependency_modes']},
              name + ' emitted different dependency modes')
        objects = {r['dependency']: r for r in inventory['objects']}
        check(len(objects) == len(inventory['objects']), name + ' linked one provider more than once')
        check(set(objects) == ({fresh_id, composed_id} if chosen == 'native' else {composed_id}),
              name + ' linked an object for a checked dependency or omitted a selected object')
        for row in objects.values():
            check(sha(row['path']) == row['sha256'], name + ' linked different object bytes')
        runner.run(name + '-executable', [exe], expected=expected)
        return objects, recorded

    # Composed consumes native Fresh and checked-only Sealed; the root also
    # consumes Fresh directly. (2 + 5) + (1 + 40) + (0 + 5) = 53.
    cold, cold_modes = build('package-cold', 'native', b'53\n')
    check(any(row['dependency'] == fresh_id and row['mode'] == 'source' and row['stage'] == 'check'
              for row in cold_modes), 'cold package omitted its source dependency')
    warm, _ = build('package-warm', 'native', b'53\n')
    check(cold[fresh_id] == warm[fresh_id], 'warm package used a different native object')
    Path(cold[fresh_id]['path']).write_bytes(b'damaged object in the isolated consumer cache\n')
    build('package-checked-fallback', 'ir', b'53\n')
    implementation.write_text('module Fresh (count) where\ncount n = addInt n 6\n')
    changed, _ = build('package-edited', 'native', b'55\n')
    check(changed[fresh_id]['sha256'] != cold[fresh_id]['sha256'],
          'editing a library reused its obsolete native object')

    report = json.loads((work / 'build/build-report.json').read_text())
    check_pinned_link(runner, compiler, fresh_id, report, changed, expected=b'55\n')
    common = manifest('unified', executables={'unified': {'main': 'Main.emlf'}})
    (common.parent / 'Main.emlf').write_text(UNIFIED_SOURCE)
    package('unified-package', common, shared, work / 'unified-build', 'build')
    runner.run('unified-package-execute', [work / 'unified-build/bin/unified'], expected=b'42\n')

    branch = manifest('branch', library={'modules': {'Branch': 'Branch.emlf'}})
    (branch.parent / 'Branch.emlf').write_text(
        'module Branch (choose) where\nchoose p x y = if p then x else y\n')
    walk = manifest('walk', library={'modules': {'Walk': 'Walk.emlf'}},
                    dependencies={'branch': {'path': '../branch'}})
    (walk.parent / 'Walk.emlf').write_text(
        'module Walk (walk) where\nimport Branch (choose)\n'
        'walk n = choose (ltInt 0 n) (walk (subInt n 1)) '
        '(choose (eqInt n 0) 13 (quotInt 1 n))\n')
    probe = manifest('tail-probe', executables={'probe': {'main': 'Main.emlf'}},
                     dependencies={'walk': {'path': '../walk'}})
    (probe.parent / 'Main.emlf').write_text(
        'module Main where\nimport Walk (walk)\nmain = printInt (walk 50000)\n')
    output = work / 'tail-build'
    result = json.loads(package('tail-wrapper-build', probe, shared, output, 'build').read_text())
    runner.run('tail-wrapper-execute', [output / 'bin/probe'], expected=b'13\n')
    # This tiny consumer owns one recursive function. A correct answer alone
    # can also be produced by a stack-growing indirect application.
    inventory = Path(result['codegen'][0]['query_report']).parent / 'native-plan.json'
    provider = next(dep for dep in json.loads(inventory.read_text())['dependencies']
                    if dep['crate_id'] == 'walk/0.1.0/library')
    llvm = Path(provider['object']['path']).with_name('library.ll').read_text()
    workers = re.findall(r'^define private ptr (@mlf\.worker\.\d+)\([^\n]*\{\n(.*?)^\}',
                         llvm, re.MULTILINE | re.DOTALL)
    check(any('musttail call ptr ' + name + '(' in body for name, body in workers),
          'cross-crate branch wrapper hid the recursive worker tail call')

    # Shared-Haskell-v1 native crates resolve (||) and (&&) to MLF.Primitive.
    # Verify chained recursive calls become O(1)-stack musttail workers while
    # preserving short-circuiting, shadowing, qualified operators and first-class uses.
    shared_hdr = ('-- mlf:syntax shared-haskell-v1\n'
                  '{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,\n'
                  '             KindSignatures, FlexibleContexts, FlexibleInstances,\n'
                  '             MultiParamTypeClasses, OverloadedStrings #-}\n')
    custom_bool = manifest('custom-bool', library={'modules': {'CustomBool': 'CustomBool.hs'}})
    (custom_bool.parent / 'CustomBool.hs').write_text(
        shared_hdr +
        'module CustomBool ((||), (&&), Res(..), bindRes) where {\n'
        '  import MLF.Primitive hiding ((||), (&&));\n'
        '  (||) :: Bool -> Bool -> Bool;\n'
        '  (||) x y = if x then False else y;\n'
        '  (&&) :: Bool -> Bool -> Bool;\n'
        '  (&&) x y = if x then y else True;\n'
        '  data Res e a = Err e | Ok a;\n'
        '  bindRes :: forall e a b. Res e a -> (a -> Res e b) -> Res e b;\n'
        '  bindRes value next = case value of { Err e -> Err e; Ok x -> next x };\n'
        '  instance forall e. Functor (Res e) where {\n'
        '    fmap f action = bindRes action (\\x -> Ok (f x))\n'
        '  };\n'
        '  instance forall e. Applicative (Res e) where {\n'
        '    pure = Ok;\n'
        '    (<*>) af ax = bindRes af (\\f -> bindRes ax (\\x -> Ok (f x)))\n'
        '  };\n'
        '  instance forall e. Monad (Res e) where {\n'
        '    (>>=) = bindRes\n'
        '  }\n'
        '}\n')
    bool_ops = manifest('bool-ops', library={'modules': {'BoolOps': 'BoolOps.hs'}},
                        dependencies={'custom-bool': {'path': '../custom-bool'}})
    (bool_ops.parent / 'BoolOps.hs').write_text(
        shared_hdr +
        'module BoolOps (scanOr, scanAnd, shortOr, shortAnd, qualShortOr,\n'
        '                shadowLocalOr, shadowLocalAnd, customOr, customAnd,\n'
        '                firstClassOr, firstClassAnd, partialOr, partialAnd, foldOr,\n'
        '                sumDown, cmpCheck, shadowLocalAdd, firstClassAdd, concatCheck,\n'
        '                bindLoop, doLoop, doLocalLoop, doExportedStep, doExportedLoop,\n'
        '                doMutLoop, doAliasLoop, runRes, doShortErr) where {\n'
        '  import MLF.Primitive;\n'
        '  import qualified CustomBool as Custom;\n'
        '  scanOr :: Int -> Bool;\n'
        '  scanOr n = if n <= 0 then False else (n == (-1)) || (n == (-2)) || scanOr (n - 1);\n'
        '  scanAnd :: Int -> Bool;\n'
        '  scanAnd n = if n <= 0 then True else (n > 0) && (n /= (-1)) && scanAnd (n - 1);\n'
        '  shortOr :: Bool -> Bool;\n'
        '  shortOr x = x || panic "rhs-or-evaluated";\n'
        '  shortAnd :: Bool -> Bool;\n'
        '  shortAnd x = x && panic "rhs-and-evaluated";\n'
        '  qualShortOr :: Bool -> Bool;\n'
        '  qualShortOr x = x MLF.Primitive.|| panic "qual-rhs-or-evaluated";\n'
        '  shadowLocalOr :: Bool -> Bool -> Bool;\n'
        '  shadowLocalOr a b = let { (||) x y = if x then False else y } in (||) a b;\n'
        '  shadowLocalAnd :: Bool -> Bool -> Bool;\n'
        '  shadowLocalAnd a b = let { (&&) x y = if x then y else True } in (&&) a b;\n'
        '  customOr :: Bool -> Bool -> Bool;\n'
        '  customOr a b = (Custom.||) a b;\n'
        '  customAnd :: Bool -> Bool -> Bool;\n'
        '  customAnd a b = (Custom.&&) a b;\n'
        '  applyPair :: (Bool -> Bool -> Bool) -> Bool -> Bool -> Bool;\n'
        '  applyPair f a b = f a b;\n'
        '  firstClassOr :: Bool;\n'
        '  firstClassOr = applyPair (||) True (panic "first-class-or-rhs");\n'
        '  firstClassAnd :: Bool;\n'
        '  firstClassAnd = applyPair (&&) False (panic "first-class-and-rhs");\n'
        '  partialOr :: Bool;\n'
        '  partialOr = let { f = (||) True } in f (panic "partial-or-rhs");\n'
        '  partialAnd :: Bool;\n'
        '  partialAnd = let { f = (&&) False } in f (panic "partial-and-rhs");\n'
        '  foldRight :: forall a b. (a -> b -> b) -> b -> [] a -> b;\n'
        '  foldRight f z xs = case xs of { [] -> z; (:) h t -> f h (foldRight f z t) };\n'
        '  foldOr :: Bool;\n'
        '  foldOr = foldRight (||) False ((:) False ((:) True ((:) (panic "fold-or-rhs") [])));\n'
        '  sumDown :: Int -> Int -> Int;\n'
        '  sumDown n acc = if n <= 0 then acc else sumDown (n - 1) (acc + 1);\n'
        '  cmpCheck :: Bool;\n'
        '  cmpCheck = (1 < 2) && (2 > 1) && (2 <= 2) && (2 >= 2) && (negate (3 * 4 / 2 - 1 % 2) == (-5));\n'
        '  shadowLocalAdd :: Int -> Int -> Int;\n'
        '  shadowLocalAdd a b = let { (+) x y = x - y } in (+) a b;\n'
        '  applyInt :: (Int -> Int -> Int) -> Int -> Int -> Int;\n'
        '  applyInt f a b = f a b;\n'
        '  firstClassAdd :: Int;\n'
        '  firstClassAdd = applyInt (+) 19 23;\n'
        '  concatCheck :: String;\n'
        '  concatCheck = "ok-" ++ "prim";\n'
        '  stepRes :: Int -> Custom.Res String Int;\n'
        '  stepRes x = if x < 0 then Custom.Err "neg" else Custom.Ok (x + 1);\n'
        '  bindLoop :: Int -> Int -> Int;\n'
        '  bindLoop n acc = let {\n'
        '    go k s = if k <= 0 then Custom.Ok s\n'
        '      else Custom.bindRes (stepRes s) (\\next -> go (k - 1) next)\n'
        '  } in case go n acc of { Custom.Err _ -> (-1); Custom.Ok v -> v };\n'
        '  doLoopStep :: Int -> Int -> Custom.Res String Int;\n'
        '  doLoopStep k s = if k <= 0 then Custom.Ok s else do {\n'
        '    a <- stepRes s;\n'
        '    b <- stepRes a;\n'
        '    doLoopStep (k - 1) b\n'
        '  };\n'
        '  doLoop :: Int -> Int -> Int;\n'
        '  doLoop n acc = case doLoopStep n acc of { Custom.Err _ -> (-1); Custom.Ok v -> v };\n'
        '  doLocalLoop :: Int -> Int -> Int;\n'
        '  doLocalLoop n acc = let {\n'
        '    go k s = if k <= 0 then Custom.Ok s else do {\n'
        '      a <- stepRes s;\n'
        '      go (k - 1) (a + 1)\n'
        '    }\n'
        '  } in case go n acc of { Custom.Err _ -> (-1); Custom.Ok v -> v };\n'
        '  doExportedStep k s = if k <= 0 then Custom.Ok s else do {\n'
        '    a <- stepRes s;\n'
        '    doExportedStep (k - 1) (a + 2)\n'
        '  };\n'
        '  runRes :: Custom.Res String Int -> Int;\n'
        '  runRes r = case r of { Custom.Err _ -> (-1); Custom.Ok v -> v };\n'
        '  doExportedLoop :: Int -> Int -> Int;\n'
        '  doExportedLoop n acc = runRes (doExportedStep n acc);\n'
        '  doMutA :: forall a. a -> Int -> Int -> Custom.Res String Int;\n'
        '  doMutA tag k s = if k <= 0 then Custom.Ok s else do {\n'
        '    a <- stepRes s;\n'
        '    doMutB tag (k - 1) a\n'
        '  };\n'
        '  doMutB :: forall a. a -> Int -> Int -> Custom.Res String Int;\n'
        '  doMutB tag k s = if k <= 0 then Custom.Ok s else do {\n'
        '    a <- stepRes s;\n'
        '    doMutA tag (k - 1) (a + 1)\n'
        '  };\n'
        '  doMutLoop :: Int -> Int -> Int;\n'
        '  doMutLoop n acc = runRes (doMutA True n acc);\n'
        '  doAliasStep :: Int -> Int -> Custom.Res String Int;\n'
        '  doAliasStep k s = let {\n'
        '    go = doAliasStep\n'
        '  } in if k <= 0 then Custom.Ok s else do {\n'
        '    a <- stepRes s;\n'
        '    go (k - 1) (a + 3)\n'
        '  };\n'
        '  doAliasLoop :: Int -> Int -> Int;\n'
        '  doAliasLoop n acc = runRes (doAliasStep n acc);\n'
        '  doShortErr :: String;\n'
        '  doShortErr = case (do { _ <- stepRes (-1); Custom.Ok (panic "do-err-rhs") }) of {\n'
        '    Custom.Err e -> e;\n'
        '    Custom.Ok _ -> "unexpected"\n'
        '  }\n'
        '}\n')
    bool_probe = manifest('bool-probe', executables={'bool-probe': {'main': 'Main.hs'}},
                          dependencies={'bool-ops': {'path': '../bool-ops'}})
    (bool_probe.parent / 'Main.hs').write_text(
        shared_hdr +
        'module Main where {\n'
        '  import MLF.Primitive;\n'
        '  import BoolOps;\n'
        '  showBool :: Bool -> String;\n'
        '  showBool b = if b then "True" else "False";\n'
        '  main :: IO ();\n'
        '  main = do {\n'
        '    putStrLn (showBool (scanOr 200000));\n'
        '    putStrLn (showBool (scanAnd 200000));\n'
        '    putStrLn (showBool (shortOr True));\n'
        '    putStrLn (showBool (shortAnd False));\n'
        '    putStrLn (showBool (qualShortOr True));\n'
        '    putStrLn (showBool (shadowLocalOr True True));\n'
        '    putStrLn (showBool (shadowLocalAnd False False));\n'
        '    putStrLn (showBool (customOr True True));\n'
        '    putStrLn (showBool (customAnd False False));\n'
        '    putStrLn (showBool firstClassOr);\n'
        '    putStrLn (showBool firstClassAnd);\n'
        '    putStrLn (showBool partialOr);\n'
        '    putStrLn (showBool partialAnd);\n'
        '    putStrLn (showBool foldOr);\n'
        '    printInt (sumDown 200000 0);\n'
        '    putStrLn (showBool cmpCheck);\n'
        '    printInt (shadowLocalAdd 10 3);\n'
        '    printInt firstClassAdd;\n'
        '    putStrLn concatCheck;\n'
        '    printInt (bindLoop 200000 0);\n'
        '    printInt (doLoop 200000 0);\n'
        '    printInt (doLocalLoop 200000 0);\n'
        '    printInt (doExportedLoop 200000 0);\n'
        '    printInt (runRes (doExportedStep 3 0));\n'
        '    printInt (doMutLoop 200000 0);\n'
        '    printInt (doAliasLoop 200000 0);\n'
        '    putStrLn doShortErr\n'
        '  }\n'
        '}\n')
    bool_out = work / 'bool-build'
    bool_result = json.loads(package('bool-shortcircuit-build', bool_probe, shared, bool_out, 'build').read_text())
    bool_folder = Path(bool_result['codegen'][0]['query_report']).parent
    bool_deps = json.loads((bool_folder / 'native-dependencies.json').read_text())
    bool_objs = verify_native_link_inventory(
        'bool-shortcircuit-build', bool_result, bool_deps,
        ('bool-ops/0.1.0/library', 'custom-bool/0.1.0/library'))
    expected_bool = (b'False\nTrue\nTrue\nFalse\nTrue\n'
                     b'False\nTrue\nFalse\nTrue\n'
                     b'True\nFalse\nTrue\nFalse\nTrue\n'
                     b'200000\nTrue\n7\n42\nok-prim\n'
                     b'200000\n400000\n400000\n600000\n9\n300000\n800000\nneg\n')
    runner.run('bool-shortcircuit-execute', [bool_out / 'bin/bool-probe'], expected=expected_bool)
    bool_plan = json.loads((bool_folder / 'native-plan.json').read_text())
    bool_dep_plan = next(d for d in bool_plan['dependencies'] if d['crate_id'] == 'bool-ops/0.1.0/library')
    bool_contract = json.loads(Path(bool_dep_plan['contract']['path']).read_text())
    bool_llvm = Path(bool_objs['bool-ops/0.1.0/library']['path']).with_name('library.ll').read_text()
    verify_named_hotspot_workers(bool_contract, bool_llvm)

    check_alpha_wrapper_artifacts(runner, compiler)
    check_shared_caf_no_duplication(runner, compiler, manager, root, clang, gc, runner_path)
    check_nontail_unfolding_and_small_pure(runner, compiler, manager, root, clang, gc, runner_path)
    check_static_crate_imports(runner, compiler, manager, root, clang, gc, runner_path)


def check_pinned_link(runner, compiler, dep, package, linked, expected):
    """Replay the exported compiler handoff with the dependency body physically absent."""
    work = runner.root
    root = Path(next(row['metadata'] for row in package['crates'] if row['crate'].endswith('/target-mixed')))
    body = Path(next(row['metadata'] for row in package['crates'] if row['crate'] == dep)).with_suffix('.mlfco')
    folder = Path(package['codegen'][0]['query_report']).parent
    plan = json.loads((folder / 'native-plan.json').read_text())
    target = folder / 'native-target.json'
    candidate = next(row for row in plan['dependencies'] if row['crate_id'] == dep)
    checked = candidate.pop('checked')
    if Path(checked['path']) != body or sha(body) != checked['sha256'] or sha(target) != plan['target_sha256']:
        raise ValueError('pinned inputs differ from the checked crate and target')
    command = next(row['argv'] for row in package['commands']
                   if linked[dep]['path'] in row['argv'] and any(Path(arg).name == 'runtime.o' for arg in row['argv']))
    # The edited build may reuse program.o. The cold build recorded its IR compiler flags.
    cold = json.loads((runner.output / 'package-cold.build-report.json').read_text())
    object_command = next(row['argv'] for row in cold['commands']
                          if '-c' in row['argv'] and Path(row['argv'][-1]).name == 'program.o')
    native_objects = {row['path'] for row in linked.values()}

    def emit(name, wanted=None):
        dependencies = work / (name + '.plan.json')
        dependencies.write_text(json.dumps(plan) + '\n')
        output = work / (name + '.report.json')
        request = work / (name + '.native-request.json')
        request.write_text(json.dumps({
            'format': 'mlf-native-request-v1', 'kind': 'program', 'dependencies': str(dependencies),
            'sha256': sha(dependencies), 'target': str(target), 'report': str(output),
        }) + '\n')
        result = runner.run(name, [compiler, 'build', '--emit', 'llvm', '--interface', root,
                            '--native-request', request],
                            status=0 if wanted else 1, expected=None if wanted else b'')
        if wanted is None:
            if dep.encode() not in result.stderr or output.exists():
                raise ValueError(name + ' must reject the unimplemented dependency before emission')
            return
        observed = json.loads(output.read_text())
        modes = {row['dependency']: row['mode'] for row in observed['dependency_modes']}
        if modes.get(dep) != wanted or ((dep in observed['selected']) != (wanted == 'native')):
            raise ValueError(name + ' selected the wrong dependency implementation')
        llvm = work / (name + '.ll')
        llvm.write_bytes(result.stdout)
        obj = work / (name + '.o')
        compile_args = [llvm if Path(arg).name == 'program.ll' else arg
                        for arg in object_command[:object_command.index('-o')]]
        runner.run(name + '-object', [*compile_args, '-o', obj])
        binary = work / (name + '.bin')
        argv = []
        for arg in command[:command.index('-o')]:
            if Path(arg).name == 'program.o':
                argv.extend([obj, *[row['path'] for row in observed['objects']]])
            elif arg not in native_objects:
                argv.append(arg)
        runner.run(name + '-link', [*argv, '-o', binary])
        runner.run(name + '-execute', [binary], expected=expected)

    saved = body.rename(work / 'withheld.mlfco')
    try:
        emit('pinned-object-only', 'native')
        candidate['object'] = {**candidate['object'], 'path': str(work / 'absent.o')}
        emit('pinned-without-implementation')
    finally:
        saved.rename(body)
    candidate['checked'] = checked
    emit('pinned-checked-fallback', 'ir')


_ALPHA_WRAPPER_FIXTURES = {
    ('distinct', 'mlfci'): 'eNrz9XFz8vTj5WJkgABmIA4A4htAzAZlhwOxIBAvB2IDIJYFYpD661CaFarv0VUdJ57E0pTMEqvijMSU/HLGNGbPvBLGPAaHFKNEU1PzFNMUMwtLY0tTw0SDZAsj0xTzpGQTy8Rkg2RjkxRDSxPTxNQkA0uLNCMLU9MU02QzM1ODFKOUJFMjy0cMDIvTBCUeijI6iQkIHNVVKDjByMTmuZvxABNTE5B3g5HprK78BQYnDsUWgUlR/AIAn04ttg==',
    ('distinct', 'mlfco'): 'eNo9UU1LlFEUft93mhzKaZMLcaOR0hi8zf3+eGkxJZqCo5PYDzj346BUU4xGy7CWEiS0cJnUomX9gymJNrVxFyG06ye0KrpidOHhOYfnnucczukuL9xcWmmey7PT10joJcwUWTb6Lx4kcTrxx8SQuJ2Q5OxyccpnE86c5L+PP010lxfK1d78Sjm3dmN9vmRtvxH93TgoaSeSwEDxGKgSABppFGCEMxKtRWJ1lBhRGe09FYo4xTSnGJyOHgxlgc8pUVnvKOUadABvgEaXJKk5D6iiAZfsLIueS86V8D6EKIRwwaMShAK3OseORikMV4FCGsNYUIwwLYW2EtAx5U1U0XGNzIAEbwlYlKmtN+kHeg95v4NRIBPWYeAkOmWTjwyOsEDMiYPQmhpPg7Qm1ROjAxoRuKeolGVW86tUVf8XdWtt9U6vpJRV8ChsbldbGxAePFYVrZBW/YuCM2aEULJUxkhhrSb1hzCA+7Wl/nbRmn16YI6Kogab5xvjn/OiPkhHObwwnu28aO1e+XPp3ejU/pNGZ6/aHb65Nzb1dfrV+mRz8WX9w2Sx//728NlhN/++WEz8vDbzY7bdDMe/joZbOyON69/2aiPPX7cO3mZfGn8Bex+Q2Q==',
    ('alias', 'mlfci'): 'eNrz9XFz8vTj5WJkgABmIA4A4htAzAZlhwOxIBAvB2IDIJYFYpD661CaFaqPa1ruDp7E0pTMEqvijMSU/HLGNGbPvBLGPAaHJFNjY4tkyzSDVPMkUwuzNBNDM4s00yRzQ+MkSxPTVKNEAyMTk0TLVOMkk7SUFCOTtCQjM4tU42RTcxPzxKRUi0cMDIvTBCUeijI6iQkIHNVVKDjByMTmuZvxABNTE5B3g5HprK78BQYnDsUWgUlR/AIAfbstvA==',
    ('alias', 'mlfco'): 'eNo9kUtrk0EUhpMvRtKLulEIuqhaxLQQOmcuZ2a+VWJtS+kt1Ap2JWdutKixxKhbdeNCF+I/EPwBrgQXQkFBcCEo7lUU3eYXiCMVDzy8B96Z9wxz1lYXLyyvHxmvVg6qkellzhWVyuS/fpjN6axvs17NOpfJdmW6ONDDmUMZPrX97eTa6mJ7o7ew3p7f7G4ttPmc34n+Why0oRNZ4IQiBkBJpBNESUY6o5K1iVkdVYoJjfYeJDKHXAtIwenoyQAPYh5lab0DEJp0IG8IosuW0kKEhNGQy3GWRy+UECi9DyFKKV3wCSUDElZXU0cnJY3AAJSfYSwhZ1wrqa2i5Dh6EzE6oRM3pMhbRjapPNabfCJ5T9V+J0WZuLQuBcGiQ5tzVHCMB2b+JkitwXgIypp8nxkdkpFBeEiIllstZgHL/x+1tLlxudcG4CXdDrvD8tYOhZt3sYQyQdk/AdIg5gzO2qCENcyixvoeDehGbbk/LFozD56ZT0VRo92JRvNdtagP8lreHG1W7j9pPTr/+8yLyZ9TxcTzD2dPz5yqXxRjrc9LtY9b3dHD/Xj9+Ojr3qV7+LTz8tXK2PD9Sq3567UcXflSLY7d+bHf/d4ab84+bvwBERiO7A==',
    ('dict-distinct', 'mlfci'): 'eNrz9XFz8vTj5WJkgABmIA4A4r9AzAFlZwGxBBDvAmInIFYDYpD6P1CaFarPWs7oNk9iaUpmiVVxRmJKfjmnS2ZySXxIanEJh2tZZkpqXnIqYxqzZ14JYx6Dg7lJYppFcpJZSqKRZZKZhUFSkmFqkoWZUZpRYqJFspGFZbJpmqGJoZFBommKoYmJqZGpsWVyqrmJpZm5aXKqoeUjBobF5wQkHjYwbDrWwPG0geFxmqCA4zmlBYe0mTJ1FRpmxDocWMvMcutyHXMDK8uFGIcDZ5lZMmLtFjC2CBzifHhAQ1ccABLOQNI=',
    ('dict-distinct', 'mlfco'): 'eNo9kElrlEEQhr/5sjBjzCCoECQkigRGYUhX9VY9p9E4CWKWMcSDIEivZBCjZFEvkiiIeBEFBQ8e4tGjeM5BFDx4cMEfIAqe8wvEDhEbHt6iunj7rZ6bnT57fn74QKXYP9VMN7NZFkX9X/0hXzayHsm9XlbM5LK4W+7rYKY/89XVNo/NzU43F7qd+ebU4pmlThMn/XL01+JqE9qRBbSKxwBKWKsTRGFJOJLJmMSMjjLFpEh7D0Ixp1BzSMHp6C0BBj6lRAuDMMybEJwykStuPJpgSBujNKikhQTriWIgEN5KSpo7oyQaIbRzIVVSO0jlVAo8xwFMIWULQh6sygPOeyWFEwyF1OT2fJSxDqyUFlgygjirrLRTFAmFcdmFxZwk7yGDYxgYOVReaA3kIUhD3jBGOiQSgXtIShk0mtfO9fz61aW4tt4mz5nMG/iIecoLYpFLRO281flpQdYnCYRG7vUBYw7oAoLVKIIGPA2q9f/PZxYXLnWbANiyG6G33lpbtuHGbdWCVoLWylFkiiEQJ9UEyUBwJIMDN+2qvV7t3OqFuOJj2Th1/xV9K8s+2xuqjnyslAM/Hw1VG58qlYPl+/pIce+JePx67ND2aLH7cItv/fhzonv5bbVxuK4HwvjwlReD78bLl28uFhOTE7tzJ2t3tneebdGO+PLg14W+79Njx9sbM/XR9lPx/Hf/59pfw/2myg==',
    ('dict-alias', 'mlfci'): 'eNrz9XFz8vTj5WJkgABmIA4A4r9AzAFlZwGxBBDvAmInIFYDYpD6P1CaFaqPefnDdJ7E0pTMEqvijMSU/HJOl8zkkviQ1OISDteyzJTUvORUxjRmz7wSxjwGB5OUNIMUc8tUCwvjtJS0RDMLI0uzxDRzi9Q0o2QDy1ST5CTTFBMzszRDU3NDIwsLI0NzU0tzC3ODpGQzsySTpJRHDAyLzwlIPGxg2HSsgeNpA8PjNEEBx3NKCw5pM2XqKjTMiHU4sJaZ5dblOuYGVpYLMQ4HzjKzZMTaLWBsETjE+fCAhq44AHv8QYU=',
    ('dict-alias', 'mlfco'): 'eNo9kLtrVEEUxu+9a8yNMSGoRRCxihjFZWfOvG/jxphEMbtZQqxlZs6Mu6gxJOsDEXwgBAtfhX0sLPwLtBRTiNpFFAtt/AtSWjoh4sCP73Dm8M13pjU/e+Z8e2Rfnu2eMtFJ3C2ybPRf/SFdHk96IPW6SSGRyuxOsat7E3sSp9+uTxxuzc/WFzoz7fr04tTSTB0avhv8lbBap81AEKxkAank1qpIA7eaOy2iMZEYFUQMUWrlPeWSOAmK0YhOBW81BWTTkleA3BBvEJ00gUlmPBg0WhkjFZVRcUGt1zqgptxboaNizkgBhnPlHMY8NlFIJyOyFIdCxJgsNDC0Mg0476XgjhPgQmm34yONddQKYSmJhmtG8uVmDDwCNy65kJCSpD0EOgJItAPpuVJUe4rCaG8I0Qqj5sg8jVIaMIoNne35/qWlsNZvas+ISBv4AGnKc00CEwDKeavS01xbHwXVYMROn0JIAR0CtQo4Kgonqaz+//nc4sLFTp1SqOwN7PWrta7F67dkRatIq+WDDBjTTApVV4axBFEDK3bVXitnbvYwLPtQTJ54+EpvFUXN9obL8Y95MfD78XA5+SXP9xebo+PZg+f86ZujYxtHsu31++zdvVJ/O1V8frTZyn/M1b6/nNpefx+vHmp+ujB0++u54tflxrGxdmNkZePPVvb6yWDZ+fmiNtiZaKHJnw39BSBLp04=',
}


def check_alpha_wrapper_artifacts(runner, compiler):
    """Alpha-equivalent checked wrapper artifacts whose lambda param ID aliases
    the enclosing non-recursive let binder ID must emit identical native LLVM."""
    work = runner.root / 'alpha-wrappers'
    work.mkdir()
    for (fixture, ext), payload in _ALPHA_WRAPPER_FIXTURES.items():
        (work / f'{fixture}.{ext}').write_bytes(zlib.decompress(base64.b64decode(payload)))
    outputs = {}
    contracts = {}
    for fixture in ('distinct', 'alias', 'dict-distinct', 'dict-alias'):
        req = work / f'{fixture}.request.json'
        contract = work / f'{fixture}.contract.json'
        req.write_text(json.dumps({
            'format': 'mlf-native-request-v1', 'kind': 'library',
            'identity': 'a' * 64, 'contract': str(contract),
        }) + '\n')
        res = runner.run(f'alpha-wrapper-{fixture}', [
            compiler, 'build', '--emit', 'library-llvm',
            work / f'{fixture}.mlfci', '--native-request', req,
        ])
        if not res.stdout or not contract.exists():
            raise ValueError(f'alpha-wrapper-{fixture} produced empty LLVM or missing contract')
        outputs[fixture] = res.stdout
        contracts[fixture] = contract.read_bytes()
    for base, aliased in (('distinct', 'alias'), ('dict-distinct', 'dict-alias')):
        if outputs[base] != outputs[aliased] or contracts[base] != contracts[aliased]:
            raise ValueError(f'alpha-equivalent wrapper artifacts diverged: {base} vs {aliased}')


def verify_native_link_inventory(build_name, report, inventory, required_deps):
    """Verify report completeness, native link modes, non-empty object inventory,
    final link command inputs, and on-disk SHA-256 for every required dependency."""
    if not report.get('complete'):
        raise ValueError(f'{build_name} left an incomplete build')
    required_pairs = {(dep, 'native') for dep in required_deps}
    link_modes = {(r['dependency'], r['mode']) for r in report.get('dependency_modes', []) if r.get('stage') == 'link'}
    inv_modes = {(r['dependency'], r['mode']) for r in inventory.get('dependency_modes', [])}
    if not (required_pairs <= link_modes and required_pairs <= inv_modes):
        raise ValueError(f'{build_name} did not link required dependencies as native: {sorted(required_deps)}')
    objects_list = inventory.get('objects') or []
    if not objects_list:
        raise ValueError(f'{build_name} reported an empty native objects inventory')
    objs_by_dep = {row['dependency']: row for row in objects_list}
    if len(objs_by_dep) != len(objects_list):
        raise ValueError(f'{build_name} listed duplicate native object entries')
    missing = set(required_deps) - set(objs_by_dep)
    if missing:
        raise ValueError(f'{build_name} omitted required native objects: {sorted(missing)}')
    link_commands = [
        cmd['argv'] for cmd in report.get('commands', [])
        if any(Path(str(arg)).name == 'runtime.o' for arg in cmd.get('argv', []))
        and '-o' in cmd.get('argv', [])
    ]
    if not link_commands:
        raise ValueError(f'{build_name} recorded no final native link command')
    final_link = link_commands[-1]
    for dep in required_deps:
        row = objs_by_dep[dep]
        if row['path'] not in final_link:
            raise ValueError(f'{build_name} final link command omitted native object for {dep}')
        if sha(row['path']) != row['sha256']:
            raise ValueError(f'{build_name} linked mismatched object sha256 for {dep}')
    return objs_by_dep


def verify_named_hotspot_workers(contract, llvm_text):
    """Trace each named BoolOps export slot through the library factory's export
    product tree and static reference graph to its reachable LLVM worker(s), then
    assert the required self- or mutual-musttail edges on those reachable workers."""
    defs = {
        m.group(1): m.group(2)
        for m in re.finditer(r'^define [^\n]*(@mlf\.[a-z]+\.\d+)\([^\n]*\{\n(.*?)^\}',
                             llvm_text, re.MULTILINE | re.DOTALL)
    }
    layouts = {
        m.group(1): m.group(2)
        for m in re.finditer(r'(@mlf\.curry\.layout\.\d+) = [^\n]*ptr (@mlf\.[a-z]+\.\d+)', llvm_text)
    }
    cur = '@mlf.code.1'
    factory = None
    for _ in range(512):
        body = defs.get(cur)
        if body is None:
            raise ValueError(f'failed to locate factory body from {cur}')
        layout_m = re.search(r'@mlf\.curry\.layout\.\d+', body)
        if layout_m:
            cur = layouts[layout_m.group(0)]
            continue
        closures = re.findall(r'call ptr @mlf_closure\(ptr (@mlf\.[a-z]+\.\d+)', body)
        if len(closures) == 1 and 'mlf.construct.2' not in body and 'mlf_constructor_allocate' not in body:
            cur = closures[0]
            continue
        factory = body
        break
    if factory is None:
        raise ValueError('failed to reach factory export product builder')

    # Parse SSA def-use and binary pair tree inside the factory body.
    pairs = {}
    ssa_deps = {}
    ssa_funcs = {}
    env_stores = {}
    ret_reg = None
    for line in factory.splitlines():
        s = line.strip()
        m_pair = re.match(r'^(%\S+) = call ptr @mlf\.construct\.2\(i64 4, ptr (%\S+|inttoptr \([^)]+\)), ptr (%\S+)\)$', s)
        if m_pair:
            pairs[m_pair.group(1)] = (m_pair.group(2), m_pair.group(3))
            continue
        m_gep = re.match(r'^(%\S+) = getelementptr i8, ptr (%\S+), i64 \d+$', s)
        if m_gep:
            ssa_deps[m_gep.group(1)] = {m_gep.group(2)}
            continue
        m_store = re.match(r'^store ptr (%\S+), ptr (%\S+),', s)
        if m_store:
            val, ptr = m_store.group(1), m_store.group(2)
            base = next(iter(ssa_deps.get(ptr, (ptr,))))
            env_stores.setdefault(base, set()).add(val)
            continue
        m_def = re.match(r'^(%\S+) = (.+)$', s)
        if m_def:
            lhs, rhs = m_def.group(1), m_def.group(2)
            ssa_funcs[lhs] = set(re.findall(r'@mlf\.[a-z]+\.\d+', rhs))
            for lref in re.findall(r'@mlf\.curry\.layout\.\d+', rhs):
                if lref in layouts:
                    ssa_funcs[lhs].add(layouts[lref])
            ssa_deps[lhs] = set(re.findall(r'%[A-Za-z0-9_.]+', rhs))
            continue
        m_ret = re.match(r'^ret ptr (%\S+)$', s)
        if m_ret:
            ret_reg = m_ret.group(1)

    if ret_reg not in pairs:
        raise ValueError(f'factory return {ret_reg} is not an export product pair')
    _, export_tree = pairs[ret_reg]

    leaves = []
    def collect_leaves(node):
        if node in pairs:
            left, right = pairs[node]
            collect_leaves(left)
            collect_leaves(right)
        else:
            leaves.append(node)
    collect_leaves(export_tree)

    exports = sorted(contract['exports'], key=lambda row: row['slot'])
    if len(leaves) != len(exports):
        raise ValueError(f'export tree leaf count {len(leaves)} != contract exports {len(exports)}')

    # Build static call/closure/thunk reference graph across all LLVM functions.
    fn_edges = {}
    for fn, body in defs.items():
        refs = set(re.findall(r'@mlf\.[a-z]+\.\d+', body))
        for lref in re.findall(r'@mlf\.curry\.layout\.\d+', body):
            if lref in layouts:
                refs.add(layouts[lref])
        refs.discard(fn)
        fn_edges[fn] = refs

    def reachable_workers_for_export(name):
        token = f'{len(name)}z3az{name}5z3azvalue'
        matches = [row['slot'] for row in exports if token in row['key']]
        if len(matches) != 1:
            raise ValueError(f'expected unique export slot for {name}, got {matches}')
        root_ssa = leaves[matches[0]]
        seen_ssa = set()
        seed_fns = set()
        stack = [root_ssa]
        while stack:
            reg = stack.pop()
            if reg in seen_ssa:
                continue
            seen_ssa.add(reg)
            seed_fns.update(ssa_funcs.get(reg, ()))
            for dep in ssa_deps.get(reg, ()):
                if dep not in seen_ssa:
                    stack.append(dep)
            for stored in env_stores.get(reg, ()):
                if stored not in seen_ssa:
                    stack.append(stored)
        seen_fns = set()
        fstack = list(seed_fns)
        while fstack:
            fn = fstack.pop()
            if fn in seen_fns or fn not in defs:
                continue
            seen_fns.add(fn)
            for nxt in fn_edges.get(fn, ()):
                if nxt not in seen_fns:
                    fstack.append(nxt)
        return {fn for fn in seen_fns if fn.startswith('@mlf.worker.')}

    def has_self_musttail(w):
        return f'musttail call ptr {w}(' in defs[w]

    required_self_tail = (
        'scanOr', 'scanAnd', 'sumDown',
        'bindLoop', 'doLoop', 'doLocalLoop',
        'doExportedLoop', 'doAliasLoop',
    )
    self_workers_by_export = {}
    for export_name in required_self_tail:
        workers = reachable_workers_for_export(export_name)
        self_workers = [w for w in workers if has_self_musttail(w)]
        if not self_workers:
            raise ValueError(
                f'named export {export_name!r} has no reachable self-musttail worker (reachable={sorted(workers)})')
        self_workers_by_export[export_name] = set(self_workers)
    if len(set().union(*self_workers_by_export.values())) < len(required_self_tail):
        raise ValueError(
            f'named self-tail exports did not resolve to distinct workers: {self_workers_by_export}')

    mut_workers = reachable_workers_for_export('doMutLoop')
    mut_cycle = []
    for w in mut_workers:
        targets = set(re.findall(r'musttail call ptr (@mlf\.worker\.\d+)\(', defs[w]))
        for t in targets:
            if t != w and t in mut_workers and f'musttail call ptr {w}(' in defs[t]:
                mut_cycle.append((w, t))
    if not mut_cycle:
        raise ValueError(f'named export doMutLoop has no reachable mutual-musttail cycle (reachable={sorted(mut_workers)})')


def check_shared_caf_no_duplication(runner, compiler, manager, root, clang, gc, runner_path):
    """Cross-crate unfolding must never duplicate non-value provider CAFs or
    cyclic user constructor rings."""
    work = runner.root / 'caf-sharing'
    work.mkdir()
    rt_dir = work / 'runtime'
    shutil.copytree(root / 'runtime', rt_dir)
    rt_c = rt_dir / 'mlf_runtime.c'
    rt_text = rt_c.read_text()
    read_marker = 'static MlfValue *read_integer(MlfValue *entry) {'
    show_marker = 'int length = snprintf(text, sizeof(text), "%" PRId64, n);'
    ctor_marker = '#define CONSTRUCTED(tag) mlf_bench_constructed_node(tag)'
    if rt_text.count(read_marker) != 1 or rt_text.count(show_marker) != 1 or rt_text.count(ctor_marker) != 1:
        raise ValueError('expected unique audit markers in mlf_runtime.c')
    rt_text = '#define MLF_ALLOCATION_AUDIT 1\n' + rt_text
    rt_text = rt_text.replace(
        ctor_marker,
        'static void mlf_audit_constructed_node(int64_t tag) { const char *p = getenv("MLF_AUDIT_LOG"); if (p) { FILE *f = fopen(p, "a"); if (f) { fprintf(f, "NODE:%lld\\n", (long long)tag); fclose(f); } } }\n'
        '#define CONSTRUCTED(tag) mlf_audit_constructed_node(tag)')
    rt_text = rt_text.replace(
        read_marker,
        read_marker + '\n    { const char *p = getenv("MLF_AUDIT_LOG"); if (p) { FILE *f = fopen(p, "a"); if (f) { fputs("AUDIT_READ_INT\\n", f); fclose(f); } } }')
    rt_text = rt_text.replace(
        show_marker,
        show_marker + '\n    { const char *p = getenv("MLF_AUDIT_LOG"); if (p) { FILE *f = fopen(p, "a"); if (f) { fprintf(f, "AUDIT_SHOW_INT %s\\n", text); fclose(f); } } }')
    rt_c.write_text(rt_text)

    def make_pkg(parent, name, **fields):
        directory = parent / name
        directory.mkdir(parents=True)
        path = directory / 'mlf-package.json'
        path.write_text(json.dumps(dict(format=1, name=name, version='0.1.0', **fields)) + '\n')
        return path

    def verify_probe(label, manifest_path, exe_name, expected_stdout, expected_markers,
                     ring_ctor_name=None, ring_expected_events=None):
        cell_tag = None
        for mode in ('native', 'ir'):
            bdir = work / f'{label}-{mode}-build'
            cdir = work / f'{label}-{mode}-cache'
            build_name = f'{label}-{mode}-build'
            runner.run(build_name, [
                manager, '--manifest', manifest_path, '--compiler', compiler, '--clang', clang,
                '--gc-prefix', gc, '--runtime', rt_c, '--build-dir', bdir, '--cache-dir', cdir,
                '--jobs', '1', 'build', '--link-mode', mode,
            ], overrides={'MLF_BUILD_RUNNER': str(runner_path)}, timeout=300)
            report = json.loads((bdir / 'build-report.json').read_text())
            if not report['complete']:
                raise ValueError(f'{build_name} left an incomplete build')
            if mode == 'native':
                folder = Path(report['codegen'][0]['query_report']).parent
                inventory = json.loads((folder / 'native-dependencies.json').read_text())
                verify_native_link_inventory(
                    build_name, report, inventory,
                    ('provider/0.1.0/library', 'consumer/0.1.0/library'))
                if ring_ctor_name is not None:
                    plan = json.loads((folder / 'native-plan.json').read_text())
                    p_dep = next(d for d in plan['dependencies'] if d['crate_id'] == 'provider/0.1.0/library')
                    p_contract = json.loads(Path(p_dep['contract']['path']).read_text())
                    matches = [t['tag'] for t in p_contract['constructor_tags'] if t['name'].endswith(ring_ctor_name)]
                    if len(matches) != 1:
                        raise ValueError(f'{build_name} could not resolve unique tag for {ring_ctor_name}: {matches}')
                    cell_tag = matches[0]
            elif ring_ctor_name is not None:
                folder = Path(report['codegen'][0]['query_report']).parent
                ir_text = (folder / 'program.ll').read_text()
                tags_a = set(re.findall(r'call ptr @mlf\.construct\.2\(i64 (\d+), ptr inttoptr \(i64 142469 to ptr\)', ir_text))
                tags_b = set(re.findall(r'call ptr @mlf\.construct\.2\(i64 (\d+), ptr inttoptr \(i64 162469 to ptr\)', ir_text))
                common = sorted(tags_a & tags_b)
                if len(common) != 1:
                    raise ValueError(f'{build_name} could not resolve unique IR tag for ring Cell: {tags_a} / {tags_b}')
                cell_tag = int(common[0])
            run_name = f'{label}-{mode}-execute'
            audit_log = runner.output / (run_name + '.caf-audit.log')
            if audit_log.exists():
                audit_log.unlink()
            runner.run(run_name, [bdir / 'bin' / exe_name], expected=expected_stdout,
                       overrides={'MLF_AUDIT_LOG': str(audit_log)})
            log_lines = audit_log.read_text().splitlines() if audit_log.exists() else []
            log_text = '\n'.join(log_lines) + '\n'
            for marker, count in expected_markers.items():
                observed = log_text.count(marker)
                if observed != count:
                    raise ValueError(f'{run_name} evaluated {marker!r} {observed} times (expected {count})')
            if ring_ctor_name is not None:
                node_marker = f'NODE:{cell_tag}'
                tracked = {node_marker, *ring_expected_events}
                observed_seq = [line for line in log_lines if line in tracked]
                expected_seq = [node_marker, node_marker, *ring_expected_events]
                if observed_seq != expected_seq:
                    raise ValueError(f'{run_name} ring allocation sequence {observed_seq} != expected {expected_seq}')

    probe_a = work / 'probe-read-int'
    p_a = make_pkg(probe_a, 'provider', library={'modules': {'Provider': 'Provider.emlf'}})
    (p_a.parent / 'Provider.emlf').write_text(
        'module Provider (publicForce, pick) where\n'
        'expensive = eqInt (readInt (showInt 123987)) 123987\n'
        'publicForce = if expensive then 1 else 0\n'
        'pick x y = if expensive then x else y\n')
    c_a = make_pkg(probe_a, 'consumer', library={'modules': {'Walk': 'Walk.emlf'}},
                   dependencies={'provider': {'path': '../provider'}})
    (c_a.parent / 'Walk.emlf').write_text(
        'module Walk (walk) where\n'
        'import Provider (pick)\n'
        'walk n = if ltInt n 1 then 42 else pick (walk (subInt n 1)) 9\n')
    a_a = make_pkg(probe_a, 'app', executables={'sharing': {'main': 'Main.emlf'}},
                   dependencies={'provider': {'path': '../provider'}, 'consumer': {'path': '../consumer'}})
    (a_a.parent / 'Main.emlf').write_text(
        'module Main where\n'
        'import Provider (publicForce)\n'
        'import Walk (walk)\n'
        'main = ioBind (printInt publicForce) (\\_ -> printInt (walk 7))\n')
    verify_probe('caf-read-int', a_a, 'sharing', b'1\n42\n',
                 {'AUDIT_READ_INT': 1, 'AUDIT_SHOW_INT 123987': 1})

    probe_b = work / 'probe-show-int'
    p_b = make_pkg(probe_b, 'provider', library={'modules': {'Provider': 'Provider.emlf'}})
    (p_b.parent / 'Provider.emlf').write_text(
        'module Provider (sharedText, pickText) where\n'
        'sharedText = showInt 43210\n'
        'pickText x y = if eqInt (stringLength sharedText) 5 then x else y\n')
    c_b = make_pkg(probe_b, 'consumer', library={'modules': {'Walk': 'Walk.emlf'}},
                   dependencies={'provider': {'path': '../provider'}})
    (c_b.parent / 'Walk.emlf').write_text(
        'module Walk (walk) where\n'
        'import Provider (pickText)\n'
        'walk n = if ltInt n 1 then 7 else pickText (walk (subInt n 1)) 99\n')
    a_b = make_pkg(probe_b, 'app', executables={'sharing-text': {'main': 'Main.emlf'}},
                   dependencies={'provider': {'path': '../provider'}, 'consumer': {'path': '../consumer'}})
    (a_b.parent / 'Main.emlf').write_text(
        'module Main where\n'
        'import Provider (sharedText)\n'
        'import Walk (walk)\n'
        'main = ioBind (putStrLn sharedText) (\\_ -> printInt (walk 7))\n')
    verify_probe('caf-show-int', a_b, 'sharing-text', b'43210\n7\n',
                 {'AUDIT_SHOW_INT 43210': 1})

    probe_c = work / 'probe-ring-cell'
    p_c = make_pkg(probe_c, 'provider', library={'modules': {'Provider': 'Provider.emlf'}})
    (p_c.parent / 'Provider.emlf').write_text(
        'module Provider (publicValue, pick) where\n'
        'data Ring = Cell Int Ring\n'
        'next x = case x of { Cell _ t -> t }\n'
        'hd x = case x of { Cell n _ -> n }\n'
        'ring = let rec { a : Ring; a = Cell 71234 b; b : Ring; b = Cell 81234 a } in a\n'
        'value = hd (next ring)\n'
        'publicValue = value\n'
        'pick x y = if eqInt value 81234 then x else y\n')
    c_c = make_pkg(probe_c, 'consumer', library={'modules': {'Walk': 'Walk.emlf'}},
                   dependencies={'provider': {'path': '../provider'}})
    (c_c.parent / 'Walk.emlf').write_text(
        'module Walk (loop) where\n'
        'import Provider (pick)\n'
        'loop n = if eqInt n 0 then 42 else pick (loop (subInt n 1)) 9\n')
    a_c = make_pkg(probe_c, 'app', executables={'sharing-ring': {'main': 'Main.emlf'}},
                   dependencies={'provider': {'path': '../provider'}, 'consumer': {'path': '../consumer'}})
    (a_c.parent / 'Main.emlf').write_text(
        'module Main where\n'
        'import Provider (publicValue)\n'
        'import Walk (loop)\n'
        'main = ioBind (printInt publicValue) (\\_ -> printInt (loop 7))\n')
    verify_probe('caf-ring-cell', a_c, 'sharing-ring', b'81234\n42\n',
                 {}, ring_ctor_name='4z3azCell11z3azconstructor4z3azRing',
                 ring_expected_events=['AUDIT_SHOW_INT 81234', 'AUDIT_SHOW_INT 42'])


def check_nontail_unfolding_and_small_pure(runner, compiler, manager, root, clang, gc, runner_path):
    """Verify non-tail dictionary/selector unfolding, UnfoldingSmallPure helpers,
    transitive builtin closure, emitMixed primitive lowering & dictionary replacement,
    laziness/shadowing/partial/first-class controls, and tampered .mlfco rejection."""
    work = runner.root / 'nontail-b1'
    work.mkdir()
    shared_hdr = ('-- mlf:syntax shared-haskell-v1\n'
                  '{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,\n'
                  '             KindSignatures, FlexibleContexts, FlexibleInstances,\n'
                  '             MultiParamTypeClasses, OverloadedStrings #-}\n')

    def make_pkg(name, **fields):
        directory = work / name
        directory.mkdir(parents=True)
        path = directory / 'mlf-package.json'
        path.write_text(json.dumps(dict(format=1, name=name, version='0.1.0', **fields)) + '\n')
        return path

    provider = make_pkg('b1-provider', library={'modules': {'B1Provider': 'B1Provider.hs'}})
    (provider.parent / 'B1Provider.hs').write_text(
        shared_hdr +
        'module B1Provider (Tag(..), isLeq, pickLeft, pairSum, eqTagNonTail) where {\n'
        '  import MLF.Primitive;\n'
        '  data Tag = TagA Int | TagB Int;\n'
        '  instance Eq Tag where {\n'
        '    (==) x y = case x of {\n'
        '      TagA a -> case y of { TagA b -> a == b; TagB _ -> False };\n'
        '      TagB a -> case y of { TagB b -> a == b; TagA _ -> False }\n'
        '    }\n'
        '  };\n'
        '  isLeq :: Int -> Int -> Bool;\n'
        '  isLeq a b = if a < b then True else a == b;\n'
        '  pickLeft :: forall a b. a -> b -> a;\n'
        '  pickLeft x _ = x;\n'
        '  pairSum :: (,) Int Int -> Int;\n'
        '  pairSum p = case p of { (,) a b -> a + b };\n'
        '  eqTagNonTail :: Tag -> Tag -> Bool;\n'
        '  eqTagNonTail a b = a == b\n'
        '}\n')

    # Transitive builtin closure: b1-transitive does NOT directly mention builtin (==)
    # or instance_Eq_Int, yet importing isLeq must still close and unfold isLeq via builtin.
    transitive = make_pkg('b1-transitive', library={'modules': {'B1Transitive': 'B1Transitive.emlf'}},
                          dependencies={'b1-provider': {'path': '../b1-provider'}})
    (transitive.parent / 'B1Transitive.emlf').write_text(
        'module B1Transitive (leqOnly) where\n'
        'import B1Provider (isLeq)\n'
        'leqOnly a b = isLeq a b\n')

    consumer = make_pkg('b1-consumer', library={'modules': {'B1Consumer': 'B1Consumer.hs'}},
                        dependencies={'b1-provider': {'path': '../b1-provider'}})
    (consumer.parent / 'B1Consumer.hs').write_text(
        shared_hdr +
        'module B1Consumer (nonTailEqSum, nonTailTagCheck, loopLeq, lazyPick,\n'
        '                   partialLeq, firstClassLeq, firstClassEq,\n'
        '                   shadowLeq, shadowEq) where {\n'
        '  import MLF.Primitive;\n'
        '  import B1Provider;\n'
        '  nonTailEqSum :: Int -> Int -> Int;\n'
        '  nonTailEqSum a b = (if a == b then 10 else 0) + (if a /= b then 1 else 2);\n'
        '  nonTailTagCheck :: Tag -> Tag -> Int;\n'
        '  nonTailTagCheck x y = (if x == y then 3 else 0) + (if eqTagNonTail x y then 4 else 0);\n'
        '  loopLeq :: Int -> Int -> Int;\n'
        '  loopLeq n acc = if n == 0 then acc\n'
        '    else if isLeq 1 n then loopLeq (n - 1) (acc + 1) else acc;\n'
        '  lazyPick :: Int;\n'
        '  lazyPick = pickLeft 42 (panic "b1-unused-rhs");\n'
        '  partialLeq :: Bool;\n'
        '  partialLeq = let { f = isLeq 5 } in f 5;\n'
        '  apply2 :: (Int -> Int -> Bool) -> Int -> Int -> Bool;\n'
        '  apply2 f a b = f a b;\n'
        '  firstClassLeq :: Bool;\n'
        '  firstClassLeq = apply2 isLeq 3 9;\n'
        '  firstClassEq :: Bool;\n'
        '  firstClassEq = apply2 (==) 7 7;\n'
        '  shadowLeq :: Int;\n'
        '  shadowLeq = let { isLeq a b = a - b } in isLeq 10 3;\n'
        '  shadowEq :: Bool;\n'
        '  shadowEq = let { (==) _ _ = False } in (5 == 5)\n'
        '}\n')

    app = make_pkg('b1-app', executables={'b1-probe': {'main': 'Main.hs'}},
                   dependencies={
                       'b1-provider': {'path': '../b1-provider'},
                       'b1-transitive': {'path': '../b1-transitive'},
                       'b1-consumer': {'path': '../b1-consumer'},
                   })
    (app.parent / 'Main.hs').write_text(
        shared_hdr +
        'module Main where {\n'
        '  import MLF.Primitive;\n'
        '  import B1Provider;\n'
        '  import B1Transitive;\n'
        '  import B1Consumer;\n'
        '  showBool :: Bool -> String;\n'
        '  showBool b = if b then "True" else "False";\n'
        '  mixedShortOr :: Bool;\n'
        '  mixedShortOr = True || panic "b1-mixed-or-rhs";\n'
        '  mixedShortAnd :: Bool;\n'
        '  mixedShortAnd = False && panic "b1-mixed-and-rhs";\n'
        '  mixedNonTailEq :: Int -> Int -> Int;\n'
        '  mixedNonTailEq x y = (if (x + 5) == y then 1 else 0) + (if isLeq x y then 10 else 0);\n'
        '  mixedShadowAdd :: Int -> Int -> Int;\n'
        '  mixedShadowAdd a b = let { (+) x y = x - y } in (+) a b;\n'
        '  main :: IO ();\n'
        '  main = do {\n'
        '    putStrLn (showBool (leqOnly 2 5));\n'
        '    putStrLn (showBool (leqOnly 5 5));\n'
        '    putStrLn (showBool (leqOnly 8 5));\n'
        '    printInt (nonTailEqSum 7 7);\n'
        '    printInt (nonTailEqSum 7 8);\n'
        '    printInt (nonTailTagCheck (TagA 9) (TagA 9));\n'
        '    printInt (nonTailTagCheck (TagA 9) (TagB 9));\n'
        '    printInt (pairSum ((,) 19 23));\n'
        '    printInt (loopLeq 200000 0);\n'
        '    printInt lazyPick;\n'
        '    putStrLn (showBool partialLeq);\n'
        '    putStrLn (showBool firstClassLeq);\n'
        '    putStrLn (showBool firstClassEq);\n'
        '    printInt shadowLeq;\n'
        '    putStrLn (showBool shadowEq);\n'
        '    putStrLn (showBool mixedShortOr);\n'
        '    putStrLn (showBool mixedShortAnd);\n'
        '    printInt (mixedNonTailEq (readInt (showInt 10)) 15);\n'
        '    printInt (pickLeft 99 (panic "b1-mixed-unused"));\n'
        '    printInt (mixedShadowAdd 20 7)\n'
        '  }\n'
        '}\n')

    bdir = work / 'build'
    cdir = work / 'cache'
    runner.run('b1-build', [
        manager, '--manifest', app, '--compiler', compiler, '--clang', clang,
        '--gc-prefix', gc, '--runtime', root / 'runtime/mlf_runtime.c',
        '--build-dir', bdir, '--cache-dir', cdir, '--jobs', '1', 'build',
    ], overrides={'MLF_BUILD_RUNNER': str(runner_path)}, timeout=300)
    report = json.loads((bdir / 'build-report.json').read_text())
    folder = Path(report['codegen'][0]['query_report']).parent
    deps = json.loads((folder / 'native-dependencies.json').read_text())
    objs = verify_native_link_inventory(
        'b1-build', report, deps,
        ('b1-provider/0.1.0/library', 'b1-transitive/0.1.0/library', 'b1-consumer/0.1.0/library'))

    expected = (
        b'True\nTrue\nFalse\n12\n1\n7\n0\n42\n200000\n42\nTrue\nTrue\nTrue\n7\nFalse\n'
        b'True\nFalse\n11\n99\n13\n'
    )
    runner.run('b1-execute', [bdir / 'bin/b1-probe'], expected=expected)

    # Verify transitive builtin close unfolded isLeq inside b1-transitive/library.ll.
    trans_ll = Path(objs['b1-transitive/0.1.0/library']['path']).with_name('library.ll').read_text()
    if 'icmp slt i64' not in trans_ll or 'icmp eq i64' not in trans_ll:
        raise ValueError('b1-transitive did not unfold isLeq via transitive builtin closure')
    if 'call ptr @mlf_application(' in trans_ll:
        raise ValueError('b1-transitive still emits @mlf_application after unfolding isLeq')

    # Verify b1-consumer unfolded non-tail (==) and isLeq into bare integer comparisons
    # and kept loopLeq as an application-free self-musttail worker with both icmp ops.
    cons_ll = Path(objs['b1-consumer/0.1.0/library']['path']).with_name('library.ll').read_text()
    if 'icmp eq i64' not in cons_ll or 'icmp slt i64' not in cons_ll:
        raise ValueError('b1-consumer did not unfold non-tail Eq / isLeq into raw icmp')
    cons_workers = re.findall(r'^define private ptr (@mlf\.worker\.\d+)\([^\n]*\{\n(.*?)^\}',
                              cons_ll, re.MULTILINE | re.DOTALL)
    loop_workers = [w for w, body in cons_workers
                    if f'musttail call ptr {w}(' in body
                    and '@mlf_application(' not in body
                    and 'icmp eq i64' in body
                    and 'icmp slt i64' in body]
    if not loop_workers:
        raise ValueError('b1-consumer loopLeq did not lower to an application-free icmp self-musttail worker')

    # Verify emitMixed lowered builtin primitives and non-tail (==) / isLeq in program.ll.
    prog_ll = (folder / 'program.ll').read_text()
    if 'icmp eq i64' not in prog_ll or 'icmp slt i64' not in prog_ll:
        raise ValueError('b1-app emitMixed did not unfold non-tail Eq / isLeq in program.ll')
    for dead_panic in ('b1-mixed-or-rhs', 'b1-mixed-and-rhs', 'b1-mixed-unused'):
        if dead_panic in prog_ll:
            raise ValueError(f'b1-app emitMixed failed to eliminate dead branch {dead_panic!r}')

    # Positive + negative control on published plan/target:
    # 1) Intact pinned provider .mlfco succeeds and writes the report.
    # 2) Mutating a pinned provider .mlfco in checked_unfoldings must fail with
    #    checked object SHA-256 mismatch for that provider and emit no LLVM or report.
    # 3) Withholding the required IR builtin .mlfco must still fail closed.
    root_mlfci = Path(next(row['metadata'] for row in report['crates']
                           if row['crate'].endswith('/target-b1-probe')))
    prov_mlfco = Path(next(row['metadata'] for row in report['crates']
                           if row['crate'] == 'b1-provider/0.1.0/library')).with_suffix('.mlfco')
    published_plan = folder / 'native-plan.json'
    published_target = folder / 'native-target.json'
    req_path = folder / 'native-request.json'
    req_data = json.loads(req_path.read_text())
    if str(prov_mlfco) not in req_data.get('checked_unfoldings', {}):
        raise ValueError('b1-app native-request.json did not pin b1-provider.mlfco in checked_unfoldings')
    if sha(published_plan) != req_data['sha256']:
        raise ValueError('b1-app published native-plan.json digest differs from native-request.json')
    base_req = {
        **req_data,
        'dependencies': str(published_plan),
        'target': str(published_target),
    }
    intact_report = work / 'intact.report.json'
    intact_req = work / 'intact.native-request.json'
    intact_req.write_text(json.dumps({**base_req, 'report': str(intact_report)}) + '\n')
    intact_res = runner.run('b1-pinned-intact', [
        compiler, 'build', '--emit', 'llvm', '--interface', root_mlfci,
        '--native-request', intact_req,
    ])
    if not intact_res.stdout or not intact_report.exists():
        raise ValueError('b1-pinned-intact positive control failed to emit LLVM or report')

    tamper_report = work / 'tamper.report.json'
    tamper_req = work / 'tamper.native-request.json'
    tamper_req.write_text(json.dumps({**base_req, 'report': str(tamper_report)}) + '\n')
    original_bytes = prov_mlfco.read_bytes()
    try:
        prov_mlfco.write_bytes(original_bytes + b'X')
        res = runner.run('b1-tampered-mlfco', [
            compiler, 'build', '--emit', 'llvm', '--interface', root_mlfci,
            '--native-request', tamper_req,
        ], status=1, expected=b'')
        if tamper_report.exists():
            raise ValueError('tampered .mlfco produced a report instead of failing')
        if b'checked object SHA-256 mismatch' not in res.stderr or str(prov_mlfco).encode() not in res.stderr:
            raise ValueError(f'tampered .mlfco did not report provider SHA mismatch: {res.stderr!r}')
    finally:
        prov_mlfco.write_bytes(original_bytes)

    builtin_mlfcos = list((cdir / '.queries/builtin-prelude').glob('*/unit.mlfco'))
    if len(builtin_mlfcos) != 1:
        raise ValueError(f'expected unique builtin unit.mlfco in {cdir}, got {builtin_mlfcos}')
    req_builtin = builtin_mlfcos[0]
    req_builtin_backup = work / 'withheld-required-builtin.mlfco'
    missing_builtin_report = work / 'missing-required-builtin.report.json'
    missing_builtin_req = work / 'missing-required-builtin.native-request.json'
    missing_builtin_req.write_text(json.dumps({**base_req, 'report': str(missing_builtin_report)}) + '\n')
    req_builtin.rename(req_builtin_backup)
    try:
        runner.run('b1-required-builtin-absent', [
            compiler, 'build', '--emit', 'llvm', '--interface', root_mlfci,
            '--native-request', missing_builtin_req,
        ], status=1, expected=b'')
        if missing_builtin_report.exists():
            raise ValueError('absent required builtin .mlfco produced a report')
    finally:
        req_builtin_backup.rename(req_builtin)

    # Compatibility control (docs/compiler-entry-unification.md):
    # A pinned program handoff where builtin is unused and not in checked_unfoldings
    # must succeed and emit byte-identical LLVM when the unused builtin .mlfco is absent.
    unused_work = work / 'unused-builtin'
    unused_work.mkdir()
    one_dir = unused_work / 'd5-one'
    one_dir.mkdir()
    one_manifest = one_dir / 'mlf-package.json'
    one_manifest.write_text(json.dumps(dict(
        format=1, name='d5-one', version='0.1.0', library={'modules': {'One': 'One.emlf'}},
    )) + '\n')
    (one_dir / 'One.emlf').write_text('module One (bump) where\nbump x = addInt x 1\n')
    main_dir = unused_work / 'd5-main'
    main_dir.mkdir()
    main_manifest = main_dir / 'mlf-package.json'
    main_manifest.write_text(json.dumps(dict(
        format=1, name='d5-main', version='0.1.0',
        executables={'d5-main': {'main': 'Main.emlf'}},
        dependencies={'d5-one': {'path': '../d5-one'}},
    )) + '\n')
    (main_dir / 'Main.emlf').write_text('module Main where\nimport One (bump)\nmain = printInt (bump 41)\n')
    u_bdir = unused_work / 'build'
    u_cdir = unused_work / 'cache'
    runner.run('b1-unused-builtin-build', [
        manager, '--manifest', main_manifest, '--compiler', compiler, '--clang', clang,
        '--gc-prefix', gc, '--runtime', root / 'runtime/mlf_runtime.c',
        '--build-dir', u_bdir, '--cache-dir', u_cdir, '--jobs', '1', 'build',
    ], overrides={'MLF_BUILD_RUNNER': str(runner_path)}, timeout=300)
    runner.run('b1-unused-builtin-execute', [u_bdir / 'bin/d5-main'], expected=b'42\n')
    u_rep = json.loads((u_bdir / 'build-report.json').read_text())
    u_folder = Path(u_rep['codegen'][0]['query_report']).parent
    u_iface = Path(next(row['metadata'] for row in u_rep['crates'] if row['crate'].endswith('/target-d5-main')))
    u_builtin_candidates = list((u_cdir / '.queries/builtin-prelude').glob('*/unit.mlfco'))
    if len(u_builtin_candidates) != 1:
        raise ValueError(f'expected unique unused builtin unit.mlfco, got {u_builtin_candidates}')
    u_builtin = u_builtin_candidates[0]
    u_req_data = json.loads((u_folder / 'native-request.json').read_text())
    if str(u_builtin) in u_req_data.get('checked_unfoldings', {}) or not u_req_data.get('checked_unfoldings'):
        raise ValueError('unexpected checked_unfoldings in unused-builtin fixture')
    u_base_req = {
        **u_req_data,
        'dependencies': str(u_folder / 'native-plan.json'),
        'target': str(u_folder / 'native-target.json'),
    }
    present_rep = unused_work / 'present.report.json'
    present_req = unused_work / 'present.request.json'
    present_req.write_text(json.dumps({**u_base_req, 'report': str(present_rep)}) + '\n')
    present_res = runner.run('b1-unused-builtin-present', [
        compiler, 'build', '--emit', 'llvm', '--interface', u_iface,
        '--native-request', present_req,
    ])
    present_modes = {r['dependency']: r['mode'] for r in json.loads(present_rep.read_text())['dependency_modes']}
    if present_modes.get('d5-one/0.1.0/library') != 'native' or not any(
            k.startswith('mlf:builtin-') and v == 'unused' for k, v in present_modes.items()):
        raise ValueError(f'unexpected modes for unused-builtin-present: {present_modes}')

    absent_rep = unused_work / 'absent.report.json'
    absent_req = unused_work / 'absent.request.json'
    absent_req.write_text(json.dumps({**u_base_req, 'report': str(absent_rep)}) + '\n')
    u_backup = unused_work / 'withheld-unused-builtin.mlfco'
    u_builtin.rename(u_backup)
    try:
        absent_res = runner.run('b1-unused-builtin-absent', [
            compiler, 'build', '--emit', 'llvm', '--interface', u_iface,
            '--native-request', absent_req,
        ])
    finally:
        u_backup.rename(u_builtin)
    if absent_res.stdout != present_res.stdout or not absent_rep.exists():
        raise ValueError('absent unused builtin .mlfco diverged from present handoff LLVM')
    absent_modes = {r['dependency']: r['mode'] for r in json.loads(absent_rep.read_text())['dependency_modes']}
    if absent_modes != present_modes:
        raise ValueError(f'unused-builtin modes diverged: {absent_modes} vs {present_modes}')

    # Short-symbol positive control: removing only d5-one's unfolding pin from
    # checked_unfoldings keeps identical dependency modes while changing the
    # emitted LLVM SHA-256, proving small providers actually unfold.
    u_mlfco = Path(next(row['metadata'] for row in u_rep['crates']
                        if row['crate'] == 'd5-one/0.1.0/library')).with_suffix('.mlfco')
    if str(u_mlfco) not in u_base_req.get('checked_unfoldings', {}):
        raise ValueError(f'expected d5-one pin in checked_unfoldings: {u_base_req.get("checked_unfoldings")}')
    u_unpinned_rep = unused_work / 'unpinned.report.json'
    u_unpinned_req = unused_work / 'unpinned.request.json'
    u_unpinned_req.write_text(json.dumps({
        **u_base_req,
        'checked_unfoldings': {
            k: v for k, v in u_base_req['checked_unfoldings'].items() if k != str(u_mlfco)
        },
        'report': str(u_unpinned_rep),
    }) + '\n')
    u_unpinned_res = runner.run('b1-short-provider-unpinned', [
        compiler, 'build', '--emit', 'llvm', '--interface', u_iface,
        '--native-request', u_unpinned_req,
    ])
    if not u_unpinned_rep.exists():
        raise ValueError('short-provider unpinned run did not write report')
    u_unpinned_modes = {
        r['dependency']: r['mode'] for r in json.loads(u_unpinned_rep.read_text())['dependency_modes']
    }
    if u_unpinned_modes != present_modes:
        raise ValueError(f'short-provider unpinned modes diverged: {u_unpinned_modes} vs {present_modes}')
    present_sha = hashlib.sha256(present_res.stdout).hexdigest()
    u_unpinned_sha = hashlib.sha256(u_unpinned_res.stdout).hexdigest()
    if present_sha == u_unpinned_sha:
        raise ValueError(f'short-symbol provider did not unfold when pinned (identical LLVM SHA {present_sha})')

    # Pre-decode symbol-size guard: an unused large ASCII string literal in a
    # pinned provider .mlfco must not trigger quadratic string escaping during
    # optional non-tail unfolding, while SHA-256 verification still fails closed.
    pad_work = work / 'padded-provider'
    pad_work.mkdir()
    pad_one = pad_work / 'pad-one'
    pad_one.mkdir()
    (pad_one / 'mlf-package.json').write_text(json.dumps(dict(
        format=1, name='pad-one', version='0.1.0', library={'modules': {'One': 'One.emlf'}},
    )) + '\n')
    (pad_one / 'One.emlf').write_text(
        'module One (bump, banner) where\nbump x = addInt x 1\nbanner = "' + 'a' * 65536 + '"\n')
    pad_main = pad_work / 'pad-main'
    pad_main.mkdir()
    pad_manifest = pad_main / 'mlf-package.json'
    pad_manifest.write_text(json.dumps(dict(
        format=1, name='pad-main', version='0.1.0',
        executables={'pad-main': {'main': 'Main.emlf'}},
        dependencies={'pad-one': {'path': '../pad-one'}},
    )) + '\n')
    (pad_main / 'Main.emlf').write_text('module Main where\nimport One (bump)\nmain = printInt (bump 41)\n')
    p_bdir = pad_work / 'build'
    p_cdir = pad_work / 'cache'
    runner.run('b1-padded-provider-build', [
        manager, '--manifest', pad_manifest, '--compiler', compiler, '--clang', clang,
        '--gc-prefix', gc, '--runtime', root / 'runtime/mlf_runtime.c',
        '--build-dir', p_bdir, '--cache-dir', p_cdir, '--jobs', '1', 'build',
    ], overrides={'MLF_BUILD_RUNNER': str(runner_path)}, timeout=120)
    runner.run('b1-padded-provider-execute', [p_bdir / 'bin/pad-main'], expected=b'42\n')
    p_rep = json.loads((p_bdir / 'build-report.json').read_text())
    p_folder = Path(p_rep['codegen'][0]['query_report']).parent
    p_iface = Path(next(row['metadata'] for row in p_rep['crates'] if row['crate'].endswith('/target-pad-main')))
    p_mlfco = Path(next(row['metadata'] for row in p_rep['crates']
                        if row['crate'] == 'pad-one/0.1.0/library')).with_suffix('.mlfco')
    p_req_data = json.loads((p_folder / 'native-request.json').read_text())
    p_base_req = {
        **p_req_data,
        'dependencies': str(p_folder / 'native-plan.json'),
        'target': str(p_folder / 'native-target.json'),
    }
    p_orig = p_mlfco.read_bytes()
    if len(p_orig) >= 524288:
        raise ValueError(f'padded provider .mlfco ({len(p_orig)} B) exceeded non-tail size cap')
    if str(p_mlfco) not in p_base_req.get('checked_unfoldings', {}):
        raise ValueError(f'expected pad-one pin in checked_unfoldings: {p_base_req.get("checked_unfoldings")}')

    # Long-symbol negative control: with a 65536 B unused literal (> 8192 B
    # symbol guard) inside a < 512 KiB .mlfco, removing only pad-one's pin must
    # emit bit-identical LLVM (same SHA-256), proving optional unfolding skipped
    # decoding the padded provider.
    p_pinned_rep = pad_work / 'pinned.report.json'
    p_pinned_req = pad_work / 'pinned.request.json'
    p_pinned_req.write_text(json.dumps({**p_base_req, 'report': str(p_pinned_rep)}) + '\n')
    p_pinned_res = runner.run('b1-padded-provider-pinned', [
        compiler, 'build', '--emit', 'llvm', '--interface', p_iface,
        '--native-request', p_pinned_req,
    ])
    if not p_pinned_rep.exists():
        raise ValueError('padded-provider pinned run did not write report')
    p_pinned_modes = {
        r['dependency']: r['mode'] for r in json.loads(p_pinned_rep.read_text())['dependency_modes']
    }
    if p_pinned_modes.get('pad-one/0.1.0/library') != 'native':
        raise ValueError(f'unexpected modes for padded-provider-pinned: {p_pinned_modes}')

    p_unpinned_rep = pad_work / 'unpinned.report.json'
    p_unpinned_req = pad_work / 'unpinned.request.json'
    p_unpinned_req.write_text(json.dumps({
        **p_base_req,
        'checked_unfoldings': {
            k: v for k, v in p_base_req['checked_unfoldings'].items() if k != str(p_mlfco)
        },
        'report': str(p_unpinned_rep),
    }) + '\n')
    p_unpinned_res = runner.run('b1-padded-provider-unpinned', [
        compiler, 'build', '--emit', 'llvm', '--interface', p_iface,
        '--native-request', p_unpinned_req,
    ])
    if not p_unpinned_rep.exists():
        raise ValueError('padded-provider unpinned run did not write report')
    p_unpinned_modes = {
        r['dependency']: r['mode'] for r in json.loads(p_unpinned_rep.read_text())['dependency_modes']
    }
    if p_unpinned_modes != p_pinned_modes:
        raise ValueError(f'padded-provider unpinned modes diverged: {p_unpinned_modes} vs {p_pinned_modes}')
    p_pinned_sha = hashlib.sha256(p_pinned_res.stdout).hexdigest()
    p_unpinned_sha = hashlib.sha256(p_unpinned_res.stdout).hexdigest()
    if p_pinned_sha != p_unpinned_sha or p_pinned_res.stdout != p_unpinned_res.stdout:
        raise ValueError(
            f'long-symbol provider unexpectedly unfolded when pinned '
            f'(pinned LLVM SHA {p_pinned_sha} != unpinned SHA {p_unpinned_sha})')

    p_tamper_rep = pad_work / 'tamper.report.json'
    p_tamper_req = pad_work / 'tamper.request.json'
    p_tamper_req.write_text(json.dumps({**p_base_req, 'report': str(p_tamper_rep)}) + '\n')
    try:
        p_mlfco.write_bytes(p_orig + b'X')
        p_res = runner.run('b1-padded-provider-tampered', [
            compiler, 'build', '--emit', 'llvm', '--interface', p_iface,
            '--native-request', p_tamper_req,
        ], status=1, expected=b'')
        if p_tamper_rep.exists() or b'checked object SHA-256 mismatch' not in p_res.stderr:
            raise ValueError(f'tampered padded provider did not fail SHA check: {p_res.stderr!r}')
    finally:
        p_mlfco.write_bytes(p_orig)


def check_static_crate_imports(runner, compiler, manager, root, clang, gc, runner_path):
    """Verify pure exact-live per-call crate import bundles (@mlf.import.build):
      1. K==0, K==1, and M==0 libraries take the original path without @mlf.import.build.
      2. K>=2 library with |L(C)|>=2 emits @mlf.import.build + .rodata tables,
         collapses worker import captures to 1 exact-live bundle pointer (loopHelper
         arity 3, no optnone), clears factory pool before return, and retains bundle
         creation and loads through clang -O2.
      3. Pure factory semantics (-O0 and -O2):
         - Real mlfpkg-built root entry invoked twice sequentially in one process
           prints the exact expected output twice and exits 0.
         - K=1 _get(0) called with two distinct lazy GC-heap arguments keeps both
           products simultaneously live across BDWGC stress and forces each thunk once.
         - K=3 _get(0) reuses one shared 2-arg PAP with differing 3rd lazy GC-heap
           arguments alongside an independent call, keeps all three products live
           across BDWGC stress, and evaluates each product and OptimizableWorker loop.
      4. Exact GC space safety (liveness) negative controls across published .o, -O0, -O2:
         - K=2 (leftAdd/rightAdd, M=0 fallback): 0/96 & 0/24 unselected, 24/24 selected, 0/24 discard.
         - K=3 overlapping ({a,b} vs {b,c}, bundled): 0/24 unselected both ways, 24/24 selected, 0/24 discard.
         - K=3 nested escaping closure ({a,b,c} -> {a,b} / {b,c}, DAG child slot): 0/24 unselected both ways, 24/24 selected.
         - K=64 (1-slot export vs 63-slot export, bundled): 0/96 (heavy slot 63), 0/24 (heavy slot 0), 24/24 selected, 0/24 discard.
    """
    si_work = runner.root / 'static-imports-controls'
    si_work.mkdir()

    def write_pkg(name, payload, files):
        pkg_dir = si_work / name
        pkg_dir.mkdir()
        (pkg_dir / 'mlf-package.json').write_text(json.dumps(
            dict(format=1, name=name, version='0.1.0', **payload),
        ) + '\n')
        for rel, content in files.items():
            dest = pkg_dir / rel
            dest.parent.mkdir(parents=True, exist_ok=True)
            dest.write_text(content)
        return pkg_dir / 'mlf-package.json'

    write_pkg(
        'si-dep-zero',
        {'library': {'modules': {'Si.Zero': 'src/Si/Zero.emlf'}}},
        {'src/Si/Zero.emlf': (
            'module Si.Zero (baseA, baseB, baseC) where\n'
            'baseA = 100003\n'
            'baseB = 200007\n'
            'baseC = 300011\n'
        )},
    )
    write_pkg(
        'si-mid-k1',
        {
            'dependencies': {'si-dep-zero': {'path': '../si-dep-zero'}},
            'library': {'modules': {'Si.K1': 'src/Si/K1.emlf'}},
        },
        {'src/Si/K1.emlf': (
            'module Si.K1 (k1Lazy, k1Add) where\n'
            'import Si.Zero (baseA)\n'
            'k1Lazy = addInt baseA 7\n'
            'k1Add x = addInt x baseA\n'
        )},
    )
    write_pkg(
        'si-mid-k3',
        {
            'dependencies': {'si-dep-zero': {'path': '../si-dep-zero'}},
            'library': {'modules': {'Si.K3': 'src/Si/K3.emlf'}},
        },
        {'src/Si/K3.emlf': (
            'module Si.K3 (lazyTotal, loopAccum) where\n'
            'import Si.Zero (baseA, baseB, baseC)\n'
            'lazyTotal = addInt (addInt baseA baseB) baseC\n'
            'loopHelper n acc = if eqInt n 0 then acc else '
            'let next = addInt acc (addInt baseA (subInt baseB baseC)) '
            'in seq next (loopHelper (subInt n 1) next)\n'
            'loopAccum n = loopHelper n 0\n'
        )},
    )
    app_manifest = write_pkg(
        'si-app',
        {
            'dependencies': {
                'si-dep-zero': {'path': '../si-dep-zero'},
                'si-mid-k1': {'path': '../si-mid-k1'},
                'si-mid-k3': {'path': '../si-mid-k3'},
            },
            'executables': {'si-app': {'main': 'src/Main.emlf'}},
        },
        {'src/Main.emlf': (
            'module Main (main) where\n'
            'import Si.K1 (k1Lazy, k1Add)\n'
            'import Si.K3 (lazyTotal, loopAccum)\n'
            'main = printInt (addInt (addInt k1Lazy (k1Add 1)) (addInt lazyTotal (loopAccum 100)))\n'
        )},
    )

    bdir = si_work / 'build'
    cdir = si_work / 'cache'
    runner.run('static-imports-build', [
        manager, '--manifest', app_manifest, '--compiler', compiler, '--clang', clang,
        '--gc-prefix', gc, '--runtime', root / 'runtime/mlf_runtime.c',
        '--build-dir', bdir, '--cache-dir', cdir, '--jobs', '1', 'build', '--link-mode', 'native',
    ], overrides={'MLF_BUILD_RUNNER': str(runner_path)}, timeout=180)
    # 100010 + 100004 + 600021 + 100 * (100003 + 200007 - 300011) = 799935
    runner.run('static-imports-app-execute', [bdir / 'bin/si-app'], expected=b'799935\n')

    report = json.loads((bdir / 'build-report.json').read_text())

    def find_crate(crate_prefix):
        for cpath in sorted(cdir.rglob('contract.json')):
            contract = json.loads(cpath.read_text())
            if contract.get('crate_id', '').startswith(crate_prefix + '/'):
                return cpath.with_name('library.ll'), contract
        raise ValueError(f'static-imports crate {crate_prefix} not found in {cdir}')

    dep_ll, dep_c = find_crate('si-dep-zero')
    k1_ll, k1_c = find_crate('si-mid-k1')
    k3_ll, k3_c = find_crate('si-mid-k3')

    # Control 1: K == 0 and K == 1 crates emit no @mlf.import.build or global import state.
    dep_text = dep_ll.read_text()
    k1_text = k1_ll.read_text()
    if dep_c.get('imports') or '@mlf.import.build' in dep_text or '_imports' in dep_text:
        raise ValueError('K==0 crate unexpectedly emitted import bundle')
    if len(k1_c.get('imports', [])) != 1 or '@mlf.import.build' in k1_text or '_imports' in k1_text:
        raise ValueError('K==1 crate unexpectedly emitted import bundle')

    # Control 2 (IR): K == 3 crate emits @mlf.import.build + .rodata tables, no mutable import globals,
    # volatile pool wipe in terminal, and OptimizableWorker loopHelper (no optnone) has arity 3.
    k3_text = k3_ll.read_text()
    k3_prefix = 'mlf_crate_' + k3_c['identity']
    k1_prefix = 'mlf_crate_' + k1_c['identity']
    if '_imports =' in k3_text or '_imports_state' in k3_text or '_bind_imports' in k3_text:
        raise ValueError('K==3 crate must not emit mutable global import state')
    if 'define private void @mlf.import.build(ptr %pool, ptr %parent, ptr %last) noinline' not in k3_text:
        raise ValueError('K==3 crate missing @mlf.import.build definition')
    if '@mlf.import.dests = private unnamed_addr constant' not in k3_text:
        raise ValueError('K==3 crate missing @mlf.import.dests constant table')
    term_m = re.search(r'^define private ptr @mlf\.code\.2\([^\n]*\{\n(.*?)^\}',
                       k3_text, re.MULTILINE | re.DOTALL)
    if (not term_m or 'call void @mlf.import.build(ptr %pool, ptr %env, ptr %arg)' not in term_m.group(1)
            or 'call void @llvm.memset.p0.i64(ptr align 8 %pool, i8 0,' not in term_m.group(1)):
        raise ValueError('mid-k3 terminal factory did not call @mlf.import.build and wipe %pool')

    opt_workers = []
    for m in re.finditer(r'^define private ptr (@mlf\.worker\.\d+)\(([^)]*)\)([^\n]*)\{\n(.*?)^\}',
                         k3_text, re.MULTILINE | re.DOTALL):
        wname, wargs, wattrs, wbody = m.group(1), m.group(2), m.group(3), m.group(4)
        arity = len([a for a in wargs.split(',') if a.strip()])
        if 'optnone' not in wattrs and 'getelementptr i8, ptr %a0, i64' in wbody:
            opt_workers.append((wname, arity))
    if not opt_workers or any(arity != 3 for _, arity in opt_workers):
        raise ValueError(f'expected arity-3 OptimizableWorker loading from bundle %a0, got {opt_workers}')

    k3_opt_ll = si_work / 'si-mid-k3-O2.ll'
    runner.run('static-imports-clang-O2-ir', [clang, '-O2', '-Wno-override-module', '-S', '-emit-llvm',
                                              k3_ll, '-o', k3_opt_ll], timeout=120)
    k3_opt_text = k3_opt_ll.read_text()
    if '@mlf.import.build' not in k3_opt_text:
        raise ValueError('clang -O2 unexpectedly eliminated @mlf.import.build')
    opt_wname = opt_workers[0][0]
    opt_wm = re.search(rf'^define (?:private|internal) .*@{re.escape(opt_wname[1:])}\([^\n]*\{{\n(.*?)^\}}',
                       k3_opt_text, re.MULTILINE | re.DOTALL)
    if not opt_wm or 'load ptr' not in opt_wm.group(1):
        raise ValueError(f'clang -O2 folded away bundle loads in OptimizableWorker {opt_wname}')

    # Extract platform-native C compile include flags and link tail from mlfpkg's own build report.
    rt_compile_argv = next(
        cmd['argv'] for cmd in report['commands']
        if '-c' in cmd['argv'] and any(Path(str(a)).name == 'mlf_runtime.c' for a in cmd['argv'])
    )
    rt_include_flags = [str(a) for a in rt_compile_argv if str(a).startswith('-I')]
    final_link_argv = [
        cmd['argv'] for cmd in report['commands']
        if any(Path(str(a)).name == 'runtime.o' for a in cmd['argv']) and '-o' in cmd['argv']
    ][-1]
    rt_idx = next(i for i, a in enumerate(final_link_argv) if Path(str(a)).name == 'runtime.o')
    out_idx = final_link_argv.index('-o')
    link_tail = [str(a) for a in final_link_argv[rt_idx + 1:out_idx]]
    dep_unit_objs = [str(a) for a in final_link_argv if Path(str(a)).name == 'unit.o']
    runtime_obj_real = str(final_link_argv[rt_idx])
    exe_suffix = '.exe' if os.name == 'nt' else ''

    # Control 3a: Invoke the real mlfpkg-built root entry TWICE sequentially in one process.
    prog_ll_candidates = sorted(cdir.rglob('retained.ll')) or sorted(cdir.rglob('program.ll'))
    if not prog_ll_candidates:
        raise ValueError('missing root program LLVM IR in static-imports cache')
    prog_ll_text = prog_ll_candidates[0].read_text()
    if 'define i32 @main(' not in prog_ll_text:
        raise ValueError('expected define i32 @main( in root program IR')
    renamed_root_ll = si_work / 'root-renamed.ll'
    renamed_root_ll.write_text(prog_ll_text.replace('define i32 @main(', 'define i32 @mlf_root_main(', 1))
    repeat_c = si_work / 'repeat_entry.c'
    repeat_c.write_text(
        'extern int mlf_root_main(int argc, char **argv);\n'
        'int main(int argc, char **argv) {\n'
        '    int r1 = mlf_root_main(argc, argv);\n'
        '    if (r1 != 0) return r1;\n'
        '    return mlf_root_main(argc, argv);\n'
        '}\n'
    )
    repeat_bin = si_work / f'static-imports-root-twice{exe_suffix}'
    runner.run('static-imports-root-twice-link', [
        clang, '-O2', '-Wno-override-module', repeat_c, renamed_root_ll,
        *dep_unit_objs, runtime_obj_real, *link_tail, '-o', repeat_bin,
    ], timeout=120)
    runner.run('static-imports-root-twice-run', [repeat_bin], expected=b'799935\n799935\n', timeout=60)

    # Control 3b & 3c: Direct _get(0) pure multi-instance, shared PAP, BDWGC stress, and OptimizableWorker
    # at BOTH -O0 and -O2.
    k3_exports = sorted(k3_c['exports'], key=lambda r: r['slot'])
    k1_exports = sorted(k1_c['exports'], key=lambda r: r['slot'])
    lazy_slot = next(r['slot'] for r in k3_exports if 'Total' in r['key'])
    loop_slot = next(r['slot'] for r in k3_exports if 'loopAccum' in r['key'])
    k1_lazy_slot = next(r['slot'] for r in k1_exports if 'k1Lazzy' in r['key'])
    k3_count, k1_count = len(k3_exports), len(k1_exports)

    harness_c = si_work / 'static_imports_harness.c'
    harness_c.write_text(f'''#include "mlf_runtime.h"
#include <gc/gc.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#if defined(_MSC_VER)
#define SI_NOINLINE __declspec(noinline)
#else
#define SI_NOINLINE __attribute__((noinline))
#endif

extern MlfValue *{k3_prefix}_get(uint64_t);
extern MlfValue *{k1_prefix}_get(uint64_t);

static MlfValue *project_slot(MlfValue *product, uint64_t size, uint64_t idx) {{
    MlfValue *node = mlf_field(product, 1);
    while (size > 1) {{
        uint64_t mid = size / 2;
        if (idx < mid) {{ node = mlf_field(node, 0); size = mid; }}
        else {{ node = mlf_field(node, 1); size = size - mid; idx = idx - mid; }}
    }}
    return node;
}}

typedef struct {{
    char *decimal;
    int *counter;
}} CountedBox;

static MlfValue *counted_payload_code(MlfEnv *env, MlfValue *arg) {{
    (void)arg;
    CountedBox *box = (CountedBox *)env;
    if (box->counter) *(box->counter) += 1;
    return mlf_integer(box->decimal);
}}

static MlfValue *make_counted_gc_int(const char *decimal, int *counter) {{
    CountedBox *box = (CountedBox *)GC_malloc(sizeof(CountedBox));
    size_t len = strlen(decimal) + 1;
    char *buf = (char *)GC_malloc(len);
    if (!box || !buf) exit(90);
    memcpy(buf, decimal, len);
    box->decimal = buf;
    box->counter = counter;
    return mlf_thunk(counted_payload_code, (MlfEnv *)box);
}}

static int g_force_k1_a = 0, g_force_k1_b = 0;
static int g_force_k3_shared0 = 0, g_force_k3_shared1 = 0;
static int g_force_k3_a2 = 0, g_force_k3_b2 = 0;

static MlfValue *g_k1_lazy_a = NULL, *g_k1_lazy_b = NULL;
static MlfValue *g_k3_lazy_a = NULL, *g_k3_loop_a = NULL;
static MlfValue *g_k3_lazy_b = NULL, *g_k3_loop_b = NULL;
static MlfValue *g_k3_lazy_c = NULL, *g_k3_loop_c = NULL;

SI_NOINLINE static void init_all_instances(void) {{
    /* K=1: two independent lazy thunks both yielding 31 must coexist cleanly */
    MlfValue *fac1 = {k1_prefix}_get(0);
    MlfValue *p1a = mlf_force(mlf_application(fac1, make_counted_gc_int("31", &g_force_k1_a)));
    MlfValue *p1b = mlf_force(mlf_application(fac1, make_counted_gc_int("31", &g_force_k1_b)));
    g_k1_lazy_a = project_slot(p1a, {k1_count}, {k1_lazy_slot});
    g_k1_lazy_b = project_slot(p1b, {k1_count}, {k1_lazy_slot});

    /* K=3: reuse one shared 2-arg PAP with two differing 3rd arguments, plus one independent call */
    MlfValue *fac3 = {k3_prefix}_get(0);
    MlfValue *shared_pap = mlf_application(
        mlf_application(fac3, make_counted_gc_int("111111", &g_force_k3_shared0)),
        make_counted_gc_int("222222", &g_force_k3_shared1));
    MlfValue *prod_a = mlf_force(mlf_application(shared_pap, make_counted_gc_int("333333", &g_force_k3_a2)));
    MlfValue *prod_b = mlf_force(mlf_application(shared_pap, make_counted_gc_int("333330", &g_force_k3_b2)));
    MlfValue *prod_c = mlf_force(mlf_application(
        mlf_application(mlf_application(fac3, make_counted_gc_int("10", NULL)),
                        make_counted_gc_int("20", NULL)),
        make_counted_gc_int("27", NULL)));

    g_k3_lazy_a = project_slot(prod_a, {k3_count}, {lazy_slot});
    g_k3_loop_a = project_slot(prod_a, {k3_count}, {loop_slot});
    g_k3_lazy_b = project_slot(prod_b, {k3_count}, {lazy_slot});
    g_k3_loop_b = project_slot(prod_b, {k3_count}, {loop_slot});
    g_k3_lazy_c = project_slot(prod_c, {k3_count}, {lazy_slot});
    g_k3_loop_c = project_slot(prod_c, {k3_count}, {loop_slot});
}}

SI_NOINLINE static void pressure(void) {{
    volatile uintptr_t scrub[32768];
    for (size_t i = 0; i < 32768; ++i) scrub[i] = i;
    for (int round = 0; round < 3; ++round) {{
        for (size_t i = 0; i < 4096; ++i) {{
            void *allocation = GC_malloc(1024);
            memset(allocation, 0xCC, 1024);
        }}
        GC_gcollect();
    }}
    if (scrub[32767] != 32767) exit(21);
}}

int main(int argc, char **argv) {{
    mlf_set_args(argc, argv);
    init_all_instances();
    /* None of the lazy arguments may have been forced by factory saturation. */
    if (g_force_k1_a != 0 || g_force_k1_b != 0 ||
        g_force_k3_shared0 != 0 || g_force_k3_shared1 != 0 ||
        g_force_k3_a2 != 0 || g_force_k3_b2 != 0) return 29;

    pressure();

    /* Force K=1 simultaneous instances */
    if ((int64_t)mlf_int_to_double(mlf_force(g_k1_lazy_a)) != 38) return 30;
    if ((int64_t)mlf_int_to_double(mlf_force(g_k1_lazy_b)) != 38) return 31;
    if (g_force_k1_a != 1 || g_force_k1_b != 1) return 32;

    /* Force K=3 simultaneous instances in interleaved order: B, C, A */
    if ((int64_t)mlf_int_to_double(mlf_force(g_k3_lazy_b)) != 666663) return 40;
    if ((int64_t)mlf_int_to_double(mlf_force(g_k3_lazy_c)) != 57) return 41;
    if ((int64_t)mlf_int_to_double(mlf_force(g_k3_lazy_a)) != 666666) return 42;
    /* Shared PAP args forced once each; distinct 3rd args forced once each */
    if (g_force_k3_shared0 != 1 || g_force_k3_shared1 != 1 ||
        g_force_k3_a2 != 1 || g_force_k3_b2 != 1) return 43;

    /* Run OptimizableWorker loops across all three live K=3 instances */
    if ((int64_t)mlf_int_to_double(mlf_force(mlf_application(g_k3_loop_a, mlf_integer("10000")))) != 0) return 50;
    if ((int64_t)mlf_int_to_double(mlf_force(mlf_application(g_k3_loop_b, mlf_integer("10000")))) != 30000) return 51;
    if ((int64_t)mlf_int_to_double(mlf_force(mlf_application(g_k3_loop_c, mlf_integer("10000")))) != 30000) return 52;

    puts("PASS pure-crate-imports-multi-instance");
    return 0;
}}
''')

    for opt in ('0', '2'):
        rt_o = si_work / f'runtime-O{opt}.o'
        k3_o = si_work / f'mid-k3-O{opt}.o'
        k1_o = si_work / f'mid-k1-O{opt}.o'
        binary = si_work / f'static-imports-harness-O{opt}{exe_suffix}'
        runner.run(f'static-imports-rt-O{opt}', [
            clang, f'-O{opt}', '-std=c11', *rt_include_flags, '-I' + str(root / 'runtime'),
            '-c', root / 'runtime/mlf_runtime.c', '-o', rt_o,
        ], timeout=120)
        runner.run(f'static-imports-k3-O{opt}', [clang, f'-O{opt}', '-Wno-override-module', '-c', k3_ll, '-o', k3_o],
                   timeout=120)
        runner.run(f'static-imports-k1-O{opt}', [clang, f'-O{opt}', '-Wno-override-module', '-c', k1_ll, '-o', k1_o],
                   timeout=120)
        runner.run(f'static-imports-link-O{opt}', [
            clang, f'-O{opt}', '-std=c11', *rt_include_flags, '-I' + str(root / 'runtime'),
            harness_c, k3_o, k1_o, rt_o, *link_tail, '-o', binary,
        ], timeout=120)
        runner.run(f'static-imports-pure-O{opt}', [binary],
                   expected=b'PASS pure-crate-imports-multi-instance\n', timeout=60)

    # Control 4: Exact GC space-safety (liveness) negative controls across 4 adversarial shapes:
    #   S1: K=2  disjoint (leftAdd uses {a}, rightAdd uses {b}; M=0 fallback -> no @mlf.import.build)
    #   S2: K=3  overlapping (leftAB uses {a,b}, rightBC uses {b,c}; @mlf.import.build active)
    #   S3: K=3  nested escaping closure (makeCloser uses {a,b,c}, returns inner using {a,b} or {b,c})
    #   S4: K=64 1-slot export vs 63-slot export (@mlf.import.build active)
    live_work = si_work / 'liveness-controls'
    live_work.mkdir()

    def write_live_pkg(name, payload, files):
        pkg_dir = live_work / name
        pkg_dir.mkdir()
        (pkg_dir / 'mlf-package.json').write_text(json.dumps(
            dict(format=1, name=name, version='0.1.0', **payload),
        ) + '\n')
        for rel, content in files.items():
            dest = pkg_dir / rel
            dest.parent.mkdir(parents=True, exist_ok=True)
            dest.write_text(content)
        return pkg_dir / 'mlf-package.json'

    vals64_names = [f'v{i:02d}' for i in range(64)]
    vals64_defs = '\n'.join(f'{n} = {i + 1}' for i, n in enumerate(vals64_names))
    write_live_pkg(
        'live-dep-vals',
        {'library': {'modules': {'Live.Vals': 'src/Live/Vals.emlf'}}},
        {'src/Live/Vals.emlf': (
            f'module Live.Vals (impA, impB, impC, {", ".join(vals64_names)}) where\n'
            'impA = 31\nimpB = 47\nimpC = 59\n'
            + vals64_defs + '\n'
        )},
    )
    write_live_pkg(
        'live-k2',
        {
            'dependencies': {'live-dep-vals': {'path': '../live-dep-vals'}},
            'library': {'modules': {'Live.K2': 'src/Live/K2.emlf'}},
        },
        {'src/Live/K2.emlf': (
            'module Live.K2 (leftAdd, rightAdd) where\n'
            'import Live.Vals (impA, impB)\n'
            'leftAdd n = addInt n impA\n'
            'rightAdd n = addInt n impB\n'
        )},
    )
    write_live_pkg(
        'live-k3-overlap',
        {
            'dependencies': {'live-dep-vals': {'path': '../live-dep-vals'}},
            'library': {'modules': {'Live.K3Overlap': 'src/Live/K3Overlap.emlf'}},
        },
        {'src/Live/K3Overlap.emlf': (
            'module Live.K3Overlap (leftAB, rightBC) where\n'
            'import Live.Vals (impA, impB, impC)\n'
            'leftAB n = addInt n (addInt impA impB)\n'
            'rightBC n = addInt n (addInt impB impC)\n'
        )},
    )
    write_live_pkg(
        'live-k3-nested',
        {
            'dependencies': {'live-dep-vals': {'path': '../live-dep-vals'}},
            'library': {'modules': {'Live.K3Nested': 'src/Live/K3Nested.emlf'}},
        },
        {'src/Live/K3Nested.emlf': (
            'module Live.K3Nested (makeCloser) where\n'
            'import Live.Vals (impA, impB, impC)\n'
            'makeCloser flag = if eqInt flag 0 then (\\n -> addInt n (addInt impA impB)) '
            'else (\\n -> addInt n (addInt impB impC))\n'
        )},
    )
    rest63_expr = 'v01'
    for vn in vals64_names[2:]:
        rest63_expr = f'addInt ({rest63_expr}) {vn}'
    write_live_pkg(
        'live-k64',
        {
            'dependencies': {'live-dep-vals': {'path': '../live-dep-vals'}},
            'library': {'modules': {'Live.K64': 'src/Live/K64.emlf'}},
        },
        {'src/Live/K64.emlf': (
            'module Live.K64 (onlyFirst, restSum) where\n'
            f'import Live.Vals ({", ".join(vals64_names)})\n'
            'onlyFirst n = addInt n v00\n'
            f'restSum n = addInt n ({rest63_expr})\n'
        )},
    )
    live_app_manifest = write_live_pkg(
        'live-app',
        {
            'dependencies': {
                'live-dep-vals': {'path': '../live-dep-vals'},
                'live-k2': {'path': '../live-k2'},
                'live-k3-overlap': {'path': '../live-k3-overlap'},
                'live-k3-nested': {'path': '../live-k3-nested'},
                'live-k64': {'path': '../live-k64'},
            },
            'executables': {'live-app': {'main': 'src/Main.emlf'}},
        },
        {'src/Main.emlf': (
            'module Main (main) where\n'
            'import Live.K2 (leftAdd, rightAdd)\n'
            'import Live.K3Overlap (leftAB, rightBC)\n'
            'import Live.K3Nested (makeCloser)\n'
            'import Live.K64 (onlyFirst, restSum)\n'
            'main = printInt (addInt (addInt (leftAdd 10) (rightAdd 10)) '
            '(addInt (addInt (leftAB 10) (rightBC 10)) '
            '(addInt (addInt (makeCloser 0 10) (makeCloser 1 10)) '
            '(addInt (onlyFirst 10) (restSum 10)))))\n'
        )},
    )

    live_bdir = live_work / 'build'
    live_cdir = live_work / 'cache'
    runner.run('static-imports-liveness-build', [
        manager, '--manifest', live_app_manifest, '--compiler', compiler, '--clang', clang,
        '--gc-prefix', gc, '--runtime', root / 'runtime/mlf_runtime.c',
        '--build-dir', live_bdir, '--cache-dir', live_cdir, '--jobs', '1', 'build', '--link-mode', 'native',
    ], overrides={'MLF_BUILD_RUNNER': str(runner_path)}, timeout=240)
    # (10+31)+(10+47) + (10+31+47)+(10+47+59) + (10+31+47)+(10+47+59) + (10+1)+(10+2079) = 2606
    runner.run('static-imports-liveness-app-execute', [live_bdir / 'bin/live-app'], expected=b'2606\n')

    live_report = json.loads((live_bdir / 'build-report.json').read_text())
    live_link_argv = [
        cmd['argv'] for cmd in live_report['commands']
        if any(Path(str(a)).name == 'runtime.o' for a in cmd['argv']) and '-o' in cmd['argv']
    ][-1]
    live_rt_idx = next(i for i, a in enumerate(live_link_argv) if Path(str(a)).name == 'runtime.o')
    live_rt_obj = str(live_link_argv[live_rt_idx])
    live_link_tail = [str(a) for a in live_link_argv[live_rt_idx + 1:live_link_argv.index('-o')]]
    if os.name != 'nt' and '-lpthread' not in live_link_tail and '-pthread' not in live_link_tail:
        live_link_tail = [*live_link_tail, '-lpthread']

    def find_live_crate(crate_prefix):
        for cpath in sorted(live_cdir.rglob('contract.json')):
            contract = json.loads(cpath.read_text())
            if contract.get('crate_id', '').startswith(crate_prefix + '/'):
                return cpath.with_name('library.ll'), cpath.with_name('unit.o'), contract
        raise ValueError(f'liveness crate {crate_prefix} not found in {live_cdir}')

    lk2_ll, lk2_o, lk2_c = find_live_crate('live-k2')
    lk3o_ll, lk3o_o, lk3o_c = find_live_crate('live-k3-overlap')
    lk3n_ll, lk3n_o, lk3n_c = find_live_crate('live-k3-nested')
    lk64_ll, lk64_o, lk64_c = find_live_crate('live-k64')

    if '@mlf.import.build' in lk2_ll.read_text():
        raise ValueError('K=2 M=0 disjoint crate unexpectedly emitted @mlf.import.build')
    for label, ll_path in (('K=3 overlap', lk3o_ll), ('K=3 nested', lk3n_ll), ('K=64', lk64_ll)):
        if 'define private void @mlf.import.build(' not in ll_path.read_text():
            raise ValueError(f'{label} crate missing @mlf.import.build')

    liveness_c = live_work / 'liveness_gc_harness.c'
    liveness_c.write_text('''#if !defined(_WIN32)
#define GC_THREADS
#include <pthread.h>
#endif
#include "mlf_runtime.h"
#include <gc/gc.h>
#include <assert.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

#if defined(_MSC_VER)
#define LIVE_NOINLINE __declspec(noinline)
#else
#define LIVE_NOINLINE __attribute__((noinline))
#endif

extern MlfValue *FACTORY_GET(uint64_t);

enum { max_objects = 256, payload_slots = 32768 };
static MlfValue *saved[max_objects];
static void **weak_links;
static unsigned g_k, g_n_exports, g_export_slot, g_nested_flag, g_heavy_slot, g_count;
static int g_discard, g_nested_mode;
static int64_t g_expected_val;
static unsigned g_forced;

static MlfValue *project_slot(MlfValue *product, uint64_t size, uint64_t idx) {
    MlfValue *node = mlf_force(mlf_field(product, 1));
    while (size > 1) {
        uint64_t mid = size / 2;
        if (idx < mid) { node = mlf_force(mlf_field(node, 0)); size = mid; }
        else { node = mlf_force(mlf_field(node, 1)); size = size - mid; idx = idx - mid; }
    }
    return node;
}

static MlfValue *heavy_lookup(MlfEnv *env, MlfValue *ignored) {
    (void)ignored;
    ++g_forced;
    return mlf_env_get(env, 0);
}

static MlfValue *make_int_val(unsigned slot) {
    char buf[32];
    if (g_k <= 3) {
        static const char *small_vals[3] = {"31", "47", "59"};
        return mlf_integer(small_vals[slot]);
    }
    snprintf(buf, sizeof(buf), "%u", slot + 1);
    return mlf_integer(buf);
}

LIVE_NOINLINE static void *prepare_instances(void *unused) {
    (void)unused;
    MlfValue *factory = FACTORY_GET(0);
    for (unsigned i = 0; i < g_count; ++i) {
        MlfEnv *payload = mlf_env_new(payload_slots);
        mlf_env_set(payload, 0, make_int_val(g_heavy_slot));
        weak_links[i] = payload;
        assert(GC_general_register_disappearing_link(&weak_links[i], GC_base(payload)) == GC_SUCCESS);
        MlfValue *deferred = mlf_thunk(heavy_lookup, payload);
        MlfValue *cur = factory;
        for (unsigned s = 0; s < g_k; ++s) {
            MlfValue *arg = (s == g_heavy_slot) ? deferred : make_int_val(s);
            cur = mlf_force(mlf_application(cur, arg));
        }
        MlfValue *selected = project_slot(cur, g_n_exports, g_export_slot);
        if (g_nested_mode) {
            char flag_buf[16];
            snprintf(flag_buf, sizeof(flag_buf), "%u", g_nested_flag);
            selected = mlf_force(mlf_application(selected, mlf_integer(flag_buf)));
        }
        saved[i] = g_discard ? NULL : selected;
    }
    return NULL;
}

LIVE_NOINLINE static void *consume_instances(void *unused) {
    (void)unused;
    if (g_discard) return NULL;
    for (unsigned i = 0; i < g_count; ++i) {
        for (unsigned pass = 0; pass < 2; ++pass) {
            MlfValue *v = mlf_force(mlf_application(saved[i], mlf_integer("10")));
            if ((int64_t)mlf_int_to_double(v) != g_expected_val) {
                fprintf(stderr, "eval mismatch: got %lld expected %lld\\n",
                        (long long)mlf_int_to_double(v), (long long)g_expected_val);
                exit(77);
            }
        }
        saved[i] = NULL;
    }
    return NULL;
}

#if defined(_WIN32)
LIVE_NOINLINE static void scrub_stack(void) {
    volatile uintptr_t buf[32768];
    for (size_t i = 0; i < 32768; ++i) buf[i] = i;
    if (buf[32767] != 32767) exit(78);
}
static void run_isolated(void *(*task)(void *)) {
    task(NULL);
    scrub_stack();
}
#else
static void run_isolated(void *(*task)(void *)) {
    pthread_t worker;
    assert(GC_pthread_create(&worker, NULL, task, NULL) == 0);
    assert(GC_pthread_join(worker, NULL) == 0);
}
#endif

static unsigned count_live(void) {
    for (int r = 0; r < 3; ++r) GC_gcollect();
    unsigned n = 0;
    for (unsigned i = 0; i < g_count; ++i) n += (weak_links[i] != NULL);
    return n;
}

/* argv: k n_exports export_slot nested_mode nested_flag heavy_slot count discard expected_val expect_live expect_force */
int main(int argc, char **argv) {
    assert(argc == 12);
    g_k = (unsigned)atoi(argv[1]);
    g_n_exports = (unsigned)atoi(argv[2]);
    g_export_slot = (unsigned)atoi(argv[3]);
    g_nested_mode = atoi(argv[4]);
    g_nested_flag = (unsigned)atoi(argv[5]);
    g_heavy_slot = (unsigned)atoi(argv[6]);
    g_count = (unsigned)atoi(argv[7]);
    g_discard = atoi(argv[8]);
    g_expected_val = strtoll(argv[9], NULL, 10);
    unsigned expect_live = (unsigned)atoi(argv[10]);
    unsigned expect_force = (unsigned)atoi(argv[11]);
    assert(g_count > 0 && g_count <= max_objects);

    mlf_set_args(argc, argv);
    GC_INIT();
    weak_links = (void **)GC_malloc_atomic(g_count * sizeof(*weak_links));
    assert(weak_links);

    run_isolated(prepare_instances);
    unsigned at_bind = g_forced;
    unsigned kept = count_live();
    run_isolated(consume_instances);
    unsigned after = count_live();

    int ok = (at_bind == 0 && g_forced == expect_force);
    if (expect_live == 0) {
        /* Conservative BDWGC can occasionally pin 1 unreferenced 256 KiB block via an interior
           false root (in which case it remains pinned in `after` as well). A real closure leak
           retains all `g_count` (24 or 96) blocks while `saved[]` is live and drops them after. */
        if (kept > 2 || kept > after + 1) ok = 0;
    } else {
        if (kept != expect_live || after > 2) ok = 0;
    }
    if (!ok) {
        fprintf(stderr, "LIVENESS FAIL k=%u exp=%u nested=%d/%u heavy=%u cnt=%u disc=%d: "
                "live=%u(exp %u) after=%u bind=%u forced=%u(exp %u)\\n",
                g_k, g_export_slot, g_nested_mode, g_nested_flag, g_heavy_slot, g_count, g_discard,
                kept, expect_live, after, at_bind, g_forced, expect_force);
        return 1;
    }
    return 0;
}
''')

    def slot_of(contract, substr):
        return next(r['slot'] for r in sorted(contract['exports'], key=lambda x: x['slot']) if substr in r['key'])

    def run_liveness_suite(tag, ll_path, pub_obj, contract, modes, cases):
        prefix = 'mlf_crate_' + contract['identity']
        k_val = len(contract['imports'])
        n_exp = len(contract['exports'])
        for mode in modes:
            bin_path = live_work / f'live-{tag}-{mode}{exe_suffix}'
            if mode == 'published':
                lib_input = pub_obj
                rt_input = live_rt_obj
                opt_flag = '-O2'
            else:
                opt_flag = f'-O{mode}'
                lib_input = live_work / f'live-{tag}-O{mode}.o'
                rt_input = live_work / f'live-rt-O{mode}.o'
                if not rt_input.exists():
                    runner.run(f'live-rt-O{mode}', [
                        clang, opt_flag, '-std=c11', *rt_include_flags, '-I' + str(root / 'runtime'),
                        '-c', root / 'runtime/mlf_runtime.c', '-o', rt_input,
                    ], timeout=120)
                runner.run(f'live-{tag}-compile-O{mode}', [
                    clang, opt_flag, '-Wno-override-module', '-c', ll_path, '-o', lib_input,
                ], timeout=120)
            runner.run(f'live-{tag}-link-{mode}', [
                clang, opt_flag, '-std=c11', *rt_include_flags, '-I' + str(root / 'runtime'),
                f'-DFACTORY_GET={prefix}_get', liveness_c, lib_input, rt_input, *live_link_tail,
                '-o', bin_path,
            ], timeout=120)
            for cname, exp_slot, nested_mode, nested_flag, heavy_slot, cnt, disc, eval_val, exp_live, exp_force in cases:
                runner.run(f'live-{tag}-{mode}-{cname}', [
                    bin_path, str(k_val), str(n_exp), str(exp_slot),
                    str(nested_mode), str(nested_flag), str(heavy_slot),
                    str(cnt), str(disc), str(eval_val), str(exp_live), str(exp_force),
                ], timeout=60)

    k2_left, k2_right = slot_of(lk2_c, 'leftAdd'), slot_of(lk2_c, 'rightAdd')
    run_liveness_suite('k2', lk2_ll, lk2_o, lk2_c, ('published', '0', '2'), [
        ('keep-left-heavy-b-96', k2_left, 0, 0, 1, 96, 0, 41, 0, 0),
        ('keep-right-heavy-a-24', k2_right, 0, 0, 0, 24, 0, 57, 0, 0),
        ('pos-left-heavy-a-24', k2_left, 0, 0, 0, 24, 0, 41, 24, 24),
        ('pos-right-heavy-b-24', k2_right, 0, 0, 1, 24, 0, 57, 24, 24),
        ('discard-all-24', k2_left, 0, 0, 1, 24, 1, 41, 0, 0),
    ])

    k3o_left, k3o_right = slot_of(lk3o_c, 'leftAB'), slot_of(lk3o_c, 'rightBC')
    run_liveness_suite('k3-overlap', lk3o_ll, lk3o_o, lk3o_c, ('published', '0', '2'), [
        ('keep-ab-heavy-c-24', k3o_left, 0, 0, 2, 24, 0, 88, 0, 0),
        ('keep-bc-heavy-a-24', k3o_right, 0, 0, 0, 24, 0, 116, 0, 0),
        ('pos-ab-heavy-a-24', k3o_left, 0, 0, 0, 24, 0, 88, 24, 24),
        ('pos-ab-heavy-b-24', k3o_left, 0, 0, 1, 24, 0, 88, 24, 24),
        ('discard-all-24', k3o_left, 0, 0, 2, 24, 1, 88, 0, 0),
    ])

    k3n_maker = slot_of(lk3n_c, 'makeCloser')
    run_liveness_suite('k3-nested', lk3n_ll, lk3n_o, lk3n_c, ('published', '0', '2'), [
        ('inner-ab-heavy-c-24', k3n_maker, 1, 0, 2, 24, 0, 88, 0, 0),
        ('inner-bc-heavy-a-24', k3n_maker, 1, 1, 0, 24, 0, 116, 0, 0),
        ('pos-inner-ab-heavy-a-24', k3n_maker, 1, 0, 0, 24, 0, 88, 24, 24),
        ('pos-inner-ab-heavy-b-24', k3n_maker, 1, 0, 1, 24, 0, 88, 24, 24),
        ('discard-inner-24', k3n_maker, 1, 0, 2, 24, 1, 88, 0, 0),
    ])

    k64_first, k64_rest = slot_of(lk64_c, 'onlyFirst'), slot_of(lk64_c, 'restSum')
    run_liveness_suite('k64', lk64_ll, lk64_o, lk64_c, ('published', '2'), [
        ('keep-first-heavy-63-96', k64_first, 0, 0, 63, 96, 0, 11, 0, 0),
        ('keep-rest-heavy-0-24', k64_rest, 0, 0, 0, 24, 0, 2089, 0, 0),
        ('pos-first-heavy-0-24', k64_first, 0, 0, 0, 24, 0, 11, 24, 24),
        ('pos-rest-heavy-63-24', k64_rest, 0, 0, 63, 24, 0, 2089, 24, 24),
        ('discard-all-24', k64_first, 0, 0, 63, 24, 1, 11, 0, 0),
    ])
