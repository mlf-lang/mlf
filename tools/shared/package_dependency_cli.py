"""Exercise dependency preference through a real package build and native link."""
import base64
import hashlib
import json
import os
import re
import shutil
import subprocess
import sys
import zlib
from pathlib import Path

from artifact_binary_reference import read_document
from artifact_binary_typed import pack, text, value_node
from test_direct import dependency_diagnostics, sha
from source_root_cli import UNIFIED_SOURCE


LLVM_SYM_END = r'(?![-A-Za-z$._0-9])'
PROMOTED_WORKER_SYM = r'@mlf_crate_[0-9a-f]+_w_\d+'
LLVM_FUNC_REF_RE = re.compile(rf'(?:@mlf\.[a-z]+\.\d+|{PROMOTED_WORKER_SYM}){LLVM_SYM_END}')
CURRY_DESC_REF_RE = re.compile(r'@mlf\.curry\.desc\.[^\s,)\]}"]+')


def find_worker_defs(llvm_text, *, allow_result=False):
    """Find LLVM worker definitions with strictly paired linkage and symbol kind:
    internal @mlf.worker.* / @mlf.result.* must be `define private`, while
    promoted direct-exported @mlf_crate_<hex>_w_<slot> must be public `define ptr`."""
    if allow_result:
        private_head = r'private (?:ptr|\{ i64, ptr \}) (@mlf\.(?:worker|result)\.\d+)'
    else:
        private_head = r'private ptr (@mlf\.worker\.\d+)'
    pattern = rf'^define (?:{private_head}|(?:dso_local )?ptr ({PROMOTED_WORKER_SYM}))\([^\n]*\{{\n(.*?)^\}}'
    return [
        (m.group(1) or m.group(2), m.group(3))
        for m in re.finditer(pattern, llvm_text, re.MULTILINE | re.DOTALL)
    ]


def find_worker_def_body(llvm_text, target_symbol):
    """Look up a worker definition body requiring paired linkage for its symbol class."""
    if target_symbol.startswith('@mlf.worker.'):
        linkage = 'private '
    elif re.fullmatch(PROMOTED_WORKER_SYM, target_symbol):
        linkage = '(?:dso_local )?'
    else:
        return None
    m = re.search(rf'^define {linkage}ptr {re.escape(target_symbol)}\([^\n]*\{{\n(.*?)^\}}',
                  llvm_text, re.MULTILINE | re.DOTALL)
    return m.group(1) if m else None


def check_worker_regex_controls():
    """Positive and negative controls for paired linkage and LLVM symbol boundaries."""
    ident = '4a' * 32
    promoted = lambda n: f'@mlf_crate_{ident}_w_{n}'
    worker = lambda n: f'@mlf.worker.{n}'

    def mk_fn(name, dst, private, must=True, inner_joinrec=False, local_joinrec=False, dso_local=False, mixed_self=False):
        linkage = 'private ' if private else ('dso_local ' if dso_local else '')
        if local_joinrec:
            body = (
                'entry:\n'
                '  br label %joinrec.42\n'
                'joinrec.42:\n'
                '  %acc = phi ptr [ %p, %entry ], [ %acc, %joinrec.42 ]\n'
                '  call void @llvm.sideeffect()\n'
                '  %c = icmp eq ptr %acc, null\n'
                '  br i1 %c, label %done, label %joinrec.42\n'
                'done:\n'
                '  ret ptr %acc\n'
            )
            return f'define {linkage}ptr {name}(ptr %p) {{\n{body}}}\n'
        prefix = ''
        if inner_joinrec:
            prefix = (
                '  br label %joinrec.510\n'
                'joinrec.510:\n'
                '  %k = phi ptr [ %p, %entry ], [ %k, %joinrec.510 ]\n'
                '  %kc = icmp eq ptr %k, null\n'
                '  br i1 %kc, label %after_inner, label %joinrec.510\n'
                'after_inner:\n'
            )
        if mixed_self and dst:
            prefix += f'  %bad = call ptr {dst}(ptr %p)\n'
        transfer = (f'  %v = {"musttail " if must else ""}call ptr {dst}(ptr %p)\n  ret ptr %v\n'
                    if dst else '  ret ptr %p\n')
        return f'define {linkage}ptr {name}(ptr %p) {{\nentry:\n  call void @llvm.sideeffect()\n{prefix}{transfer}}}\n'

    # 1) Paired linkage for walk/b1-consumer worker matching.
    for desc, ir, expected_count in (
        ('private workers', mk_fn(worker(0), worker(0), True) + mk_fn(worker(1), worker(1), True), 2),
        ('leaked public @mlf.worker.', mk_fn(worker(0), worker(0), False) + mk_fn(worker(1), worker(1), True), 1),
        ('leaked dso_local @mlf.worker.', mk_fn(worker(0), worker(0), False, dso_local=True) + mk_fn(worker(1), worker(1), True), 1),
        ('promoted public @_w_', mk_fn(promoted(0), promoted(0), False) + mk_fn(promoted(1), promoted(1), False), 2),
        ('promoted dso_local @_w_', mk_fn(promoted(0), promoted(0), False, dso_local=True) + mk_fn(promoted(1), promoted(1), False, dso_local=True), 2),
        ('hidden private @_w_', mk_fn(promoted(0), promoted(0), True) + mk_fn(promoted(1), promoted(1), False), 1),
        ('promoted .resume suffix ignored', mk_fn(promoted(0) + '.resume', promoted(0) + '.resume', False), 0),
    ):
        found = find_worker_defs(ir)
        if len(found) != expected_count:
            raise ValueError(f'find_worker_defs control {desc!r}: expected {expected_count}, got {len(found)}')

    # 2) Paired linkage for trampoline body lookup (HOF export_inner_callees).
    for desc, sym, private, dso_local, should_find in (
        ('private @mlf.worker.', worker(0), True, False, True),
        ('leaked public @mlf.worker.', worker(0), False, False, False),
        ('leaked dso_local @mlf.worker.', worker(0), False, True, False),
        ('public promoted @_w_', promoted(0), False, False, True),
        ('dso_local promoted @_w_', promoted(0), False, True, True),
        ('hidden private @_w_', promoted(0), True, False, False),
    ):
        ir = mk_fn(sym, worker(2), private, dso_local=dso_local)
        found = find_worker_def_body(ir, sym) is not None
        if found != should_find:
            raise ValueError(f'find_worker_def_body control {desc!r}: expected {should_find}, got {found}')

    # 3) LLVM symbol right-boundary negative controls on verify_named_hotspot_workers.
    names = 'scanOr scanAnd sumDown bindLoop doLoop doLocalLoop doExportedLoop doAliasLoop doMutLoop'.split()
    contract = {'identity': ident, 'exports': [{'slot': i, 'key': f'{len(s)}z3az{s}5z3azvalue'} for i, s in enumerate(names)]}

    def mk_graph(suffix='', lost=False, mut=True, hide_promoted=False,
                 inner_joinrec_idx=None, lost_non_musttail_idx=None, local_joinrec_idx=None,
                 shared_curry=False, extra_unused_desc_on_idx=None,
                 extra_unused_const_on_idx=None, mixed_self_idx=None, desc_suffix=''):
        ir = ('declare ptr @mlf.construct.2(i64,ptr,ptr)\n'
              'declare ptr @mlf_closure(ptr,ptr)\n'
              'declare ptr @mlf_env_new(i64)\n'
              'declare void @llvm.sideeffect()\n')
        if shared_curry:
            for i in range(9):
                s = promoted(i)
                target = s + (suffix if i == 0 else '')
                ir += (f'@mlf.curry.desc.{i} = private unnamed_addr constant {{ ptr, ptr, i64 }} '
                       f'{{ ptr {target}, ptr @mlf.curry.term.2.0_1, i64 2 }}, align 16\n')
                if desc_suffix and i == 0:
                    bad_sym = worker(11)
                    ir += (f'@mlf.curry.desc.{i}{desc_suffix} = private unnamed_addr constant {{ ptr, ptr, i64 }} '
                           f'{{ ptr {bad_sym}, ptr @mlf.curry.term.2.0_1, i64 2 }}, align 16\n')
                if i < 6:
                    dname = f'@mlf.curry.desc.{i}{desc_suffix if i == 0 else ""}'
                    ir += (f'@mlf.closure.const.{i} = private local_unnamed_addr constant {{ i32, i32, ptr, ptr, ptr }} '
                           f'{{ i32 41, i32 0, ptr @mlf.curry.step0.2, ptr {dname}, ptr @mlf.multi.desc.{i} }}, align 16\n')
            if extra_unused_desc_on_idx is not None or extra_unused_const_on_idx is not None:
                ir += (f'@mlf.curry.desc.10 = private unnamed_addr constant {{ ptr, ptr, i64 }} '
                       f'{{ ptr {worker(10)}, ptr @mlf.curry.term.2.0_1, i64 2 }}, align 16\n')
            if extra_unused_const_on_idx is not None:
                ir += ('@mlf.closure.const.10 = private local_unnamed_addr constant { i32, i32, ptr, ptr, ptr } '
                       '{ i32 41, i32 0, ptr @mlf.curry.step0.2, ptr @mlf.curry.desc.10, ptr @mlf.multi.desc.10 }, align 16\n')
        ir += 'define private ptr @mlf.code.0(ptr %x, ptr %y) {\nentry:\n'
        for i in range(9):
            if shared_curry and i < 6:
                ir += f'  %l{i} = bitcast ptr getelementptr inbounds (i8, ptr @mlf.closure.const.{i}, i64 8) to ptr\n'
            elif shared_curry and i == 6:
                ir += f'  %l{i} = call ptr @mlf.closure.capture.2(ptr @mlf.curry.term.2.0_1, ptr @mlf.curry.desc.{i}, ptr %x)\n'
            elif shared_curry and i == 7:
                ir += (f'  %e{i} = call ptr @mlf_env_new(i64 2)\n'
                       f'  %ep{i} = getelementptr i8, ptr %e{i}, i64 8\n'
                       f'  store ptr @mlf.curry.desc.{i}, ptr %ep{i}, align 8\n'
                       f'  %l{i} = call ptr @mlf_closure(ptr @mlf.curry.env.step, ptr %e{i})\n')
            else:
                ir += f'  %l{i} = call ptr @mlf_closure(ptr @mlf.curry.{i}, ptr null)\n'
        last = '%l8'
        for i in range(7, -1, -1):
            ir += f'  %p{i} = call ptr @mlf.construct.2(i64 4, ptr %l{i}, ptr {last})\n'
            last = f'%p{i}'
        ir += '  %root = call ptr @mlf.construct.2(i64 4, ptr inttoptr (i64 1 to ptr), ptr %p0)\n  ret ptr %root\n}\n'
        for i in range(9):
            s = promoted(i)
            target = s + (suffix if i == 0 else '')
            if shared_curry and i == 8:
                ir += (f'define private ptr @mlf.curry.{i}(ptr %env, ptr %x) {{\nentry:\n'
                       f'  %v = tail call ptr @mlf.closure.capture.3(ptr @mlf.curry.term.3.0_1_2, ptr @mlf.curry.desc.{i}, ptr %env, ptr %x)\n'
                       f'  ret ptr %v\n}}\n')
            elif not shared_curry:
                ir += f'define private ptr @mlf.curry.{i}(ptr %env, ptr %x) {{\nentry:\n  %v = call ptr {target}(ptr %x)\n  ret ptr %v\n}}\n'
            dst = None if lost and i == 0 else (worker(9) if i == 8 else s)
            must = i != lost_non_musttail_idx
            fn_ir = mk_fn(s, dst, hide_promoted and i == 0, must=must,
                          inner_joinrec=(i == inner_joinrec_idx),
                          local_joinrec=(i == local_joinrec_idx),
                          mixed_self=(i == mixed_self_idx))
            if extra_unused_desc_on_idx == i:
                fn_ir = fn_ir.replace(
                    '  call void @llvm.sideeffect()\n',
                    '  call void @llvm.sideeffect()\n'
                    '  %unused = call ptr @mlf.closure.capture.2(ptr @mlf.curry.term.2.0_1, ptr @mlf.curry.desc.10, ptr %p)\n',
                    1,
                )
            if extra_unused_const_on_idx == i:
                fn_ir = fn_ir.replace(
                    '  call void @llvm.sideeffect()\n',
                    '  call void @llvm.sideeffect()\n'
                    '  %unused = call ptr @mlf.construct.2(i64 4, ptr getelementptr inbounds (i8, ptr @mlf.closure.const.10, i64 8), ptr %p)\n',
                    1,
                )
            ir += fn_ir
            if target != s:
                ir += mk_fn(target, None, True)
        if shared_curry and (extra_unused_desc_on_idx is not None or extra_unused_const_on_idx is not None):
            ir += mk_fn(worker(10), worker(10), True, must=True)
        if shared_curry and desc_suffix:
            ir += mk_fn(worker(11), None, True, must=False)
        ir += mk_fn(worker(9), promoted(8) if mut else None, True)
        return ir

    positive_controls = (
        ('legacy baseline', {}),
        ('legacy local joinrec', {'local_joinrec_idx': 3}),
        ('shared curry baseline', {'shared_curry': True}),
        ('shared curry local joinrec', {'shared_curry': True, 'local_joinrec_idx': 3}),
    )
    for _, kwargs in positive_controls:
        verify_named_hotspot_workers(contract, mk_graph(**kwargs))
    negative_controls = (
        ('lost self tail', {'lost': True}, None),
        ('lost self tail with unrelated inner joinrec on top-level worker', {'lost': True, 'inner_joinrec_idx': 0}, None),
        ('non-musttail self call with unrelated inner joinrec on local-loop worker', {'lost_non_musttail_idx': 3, 'inner_joinrec_idx': 3}, None),
        ('lost mutual cycle', {'mut': False}, None),
        ('hidden private promoted export', {'hide_promoted': True}, None),
        ('suffix .other must not alias _w_0', {'suffix': '.other'}, None),
        ('suffix .resume must not alias _w_0', {'suffix': '.resume'}, None),
        ('suffix .application.resume must not alias _w_0', {'suffix': '.application.resume'}, None),
        ('shared curry desc lost self tail', {'shared_curry': True, 'lost': True}, 'scanOr'),
        ('shared curry desc non-musttail with unrelated inner joinrec', {'shared_curry': True, 'lost_non_musttail_idx': 3, 'inner_joinrec_idx': 3}, 'bindLoop'),
        ('shared curry desc lost mutual cycle', {'shared_curry': True, 'mut': False}, 'doMutLoop'),
        ('shared curry desc hidden private promoted export', {'shared_curry': True, 'hide_promoted': True}, 'scanOr'),
        ('shared curry desc suffix .other must not alias _w_0', {'shared_curry': True, 'suffix': '.other'}, 'scanOr'),
        ('shared curry desc suffix .resume must not alias _w_0', {'shared_curry': True, 'suffix': '.resume'}, 'scanOr'),
        ('shared curry unused captured desc inside broken non-musttail worker must not vouch for _w_0',
         {'shared_curry': True, 'lost_non_musttail_idx': 0, 'extra_unused_desc_on_idx': 0}, 'scanOr'),
        ('shared curry unused captured desc inside lost-tail worker must not vouch for _w_0',
         {'shared_curry': True, 'lost': True, 'extra_unused_desc_on_idx': 0}, 'scanOr'),
        ('shared curry unused static closure.const inside broken non-musttail worker must not vouch for _w_0',
         {'shared_curry': True, 'lost_non_musttail_idx': 0, 'extra_unused_const_on_idx': 0}, 'scanOr'),
        ('shared curry unused static closure.const inside lost-tail worker must not vouch for _w_0',
         {'shared_curry': True, 'lost': True, 'extra_unused_const_on_idx': 0}, 'scanOr'),
        ('shared curry mixed musttail and non-musttail self call inside _w_0 must fail',
         {'shared_curry': True, 'mixed_self_idx': 0}, 'scanOr'),
        ('shared curry desc.0.resume must not truncate to desc.0',
         {'shared_curry': True, 'desc_suffix': '.resume'}, 'scanOr'),
    )
    for desc, kwargs, expected_token in negative_controls:
        try:
            verify_named_hotspot_workers(contract, mk_graph(**kwargs))
        except ValueError as err:
            if expected_token and expected_token not in str(err):
                raise ValueError(f'negative control {desc!r} failed for unexpected reason: {err}') from err
            continue
        raise ValueError(f'verify_named_hotspot_workers failed to reject negative control: {desc}')
    return {'positive': len(positive_controls), 'negative': len(negative_controls)}


def check_package_dependencies(runner, tools, root, clang):
    check_worker_regex_controls()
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
                            '--runtime', root / 'runtime/mlf_runtime.c',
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
        'module Branch (choose, chooseLast, remainder) where\n'
        'choose p x y = if p then x else y\nchooseLast p x y = if p then y else x\n'
        'remainder = remInt\n')
    walk = manifest('walk', library={'modules': {'Walk': 'Walk.emlf'}},
                    dependencies={'branch': {'path': '../branch'}})
    (walk.parent / 'Walk.emlf').write_text(
        'module Walk (walk, nested, offset) where\nimport Branch (choose, chooseLast, remainder)\n'
        'offset n = remainder (subInt n 19) 7\n'
        'walk n = choose (ltInt 0 n) (walk (subInt n 1)) '
        '(choose (eqInt n 0) 13 (quotInt 1 n))\n'
        'nested n = choose (ltInt 0 n) '
        '(chooseLast (eqInt n 1) (nested (subInt n 1)) 29) (quotInt 1 n)\n')
    probe = manifest('tail-probe', executables={'probe': {'main': 'Main.emlf'}},
                     dependencies={'walk': {'path': '../walk'}})
    (probe.parent / 'Main.emlf').write_text(
        'module Main where\nimport Walk (walk, nested, offset)\n'
        'main = printInt (addInt (addInt (walk 50000) (nested 100000)) (offset 17))\n')
    output = work / 'tail-build'
    result = json.loads(package('tail-wrapper-build', probe, shared, output, 'build').read_text())
    runner.run('tail-wrapper-execute', [output / 'bin/probe'], expected=b'40\n')
    # Both recursive workers must compile to bounded native tail calls.
    inventory = Path(result['codegen'][0]['query_report']).parent / 'native-plan.json'
    provider = next(dep for dep in json.loads(inventory.read_text())['dependencies']
                    if dep['crate_id'] == 'walk/0.1.0/library')
    llvm = Path(provider['object']['path']).with_name('library.ll').read_text()
    workers = find_worker_defs(llvm)
    check(sum('musttail call ptr ' + name + '(' in body for name, body in workers) >= 2,
          'a cross-crate branch wrapper hid a recursive worker tail call')
    check('srem i64' in llvm, 'the imported remainder was left as an opaque factory argument')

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
        '  foldRight :: forall a b. (a -> b -> b) -> b -> [a] -> b;\n'
        '  foldRight f z xs = case xs of { [] -> z; h : t -> f h (foldRight f z t) };\n'
        '  foldOr :: Bool;\n'
        '  foldOr = foldRight (||) False [False, True, panic "fold-or-rhs"];\n'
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
    check_shared_caf_no_duplication(runner, compiler, manager, root, clang, runner_path)
    check_nontail_unfolding_and_small_pure(runner, compiler, manager, root, clang, runner_path)
    check_direct_workers(runner, compiler, manager, root, clang, runner_path)
    check_recursive_hof_specialization(runner, compiler, manager, root, clang, runner_path)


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


# Fixed schema-3/8 pairs. Keep the deliberately colliding binders, not
# the retired group spelling: these inputs must reach LLVM emission.
_ALPHA_WRAPPER_FIXTURES = {
    ('distinct', 'mlfci'): 'eNrz9XFz8vTj5WJkgABmIA4A4gdAzAZlhwOxEBAvB2ILIFYFYpD6+1CaFarvsHPXDZ7E0pTMEqvijMSU/HLGNGbPvBLGPAYHMzMTSzPDlOQ0EwszQ4NUIxNzA4tkozTDlDRLkzQDS0NTU0tTk7Tk1KREYwMLQxMzQxNTQyMLE7PUFAsLC6NE40cMDIvTBCUeijI6iQkIHNVVKDjByMTmuZvxABNTE5B3g5Hp7FnZAgEnDsWWp8wyDkBKwCnotaMgAA2nMDY=',
    ('distinct', 'mlfco'): 'eNo9kbtrVFEQxu/edc1FszZahDSJEHFTXPe8HxeL1ZCYQDZZQ7Sf8xgS1FU2kZSyWoaAAYvYGbSw1P9gJYWNFqYTEeysrezEI5Ec+PENzPk+hpnu8sLNpZXmuVp28opELyHyLBv/Xw9Tcybpl6SQtJ1I7YzlJ3o2cSbxcu/ur8nu8kK52ptfKefWbqzPl6ztN6K/Fwcl7UQSGCgeA1UCQCONAoxwRqK1SKyOEiMqo72nQhGnmOYUg9PRg6Es8DklKgbWoGBEAYTkohC1cEAVZRCFlsIhlYqmaIqMpRwSJA9IqQpRuxiwhh2NUhiuAoU0hrGgGGHJqa0EdEx5E1V0XCMzIMFbAhal9c6b9AO9h1q/g1EgE9Zh4CQ6ZVOODI6wQMy/BKE1NZ4GaU3yE6MDGhG4p6iUZVZzS1V1uqhba6t3eiWnrILHYXO72tqA8HCHkcpUvBrADq3wtOpfFJwxI4SSpTJGCms1aTyCATyoL/W389bs00NznOd12DxfTHys5Y1ButHRhYls+Ly1e/XP5Xfj0wdPis5+tTt6c//S9OeZV+tTzcUXjQ9T+cH726NnR93at8V88ue1Kz9m283w/ffxaGs4Vlz/ul8f23vdOnybfSr+AmQRlRI=',
    ('alias', 'mlfci'): 'eNrz9XFz8vTj5WJkgABmIA4A4gdAzAZlhwOxEBAvB2ILIFYFYpD6+1CaFaqvdfr5ezyJpSmZJVbFGYkp+eWMacyeeSWMeQwOySmJBmZpyUlmhkaJRqbmqaZmhqZpaeZpaYYpBsbmJibJ5kmpBokmhgYmqUlppsmppqnmFmZpKUmGKWlpZkbGBo8YGBanCUo8FGV0EhMQOKqrUHCCkYnNczfjASamJiDvBiPT2bOyBQJOHIotT5llHICUgFPQa0dBAAH2Mro=',
    ('alias', 'mlfco'): 'eNo9kUtrk1EQhpMvjaRt1I1C0IW3hakYeq5zzvlWibUtpbdQK7iTOZehRY0lRrv1snChC/EfCP4AV4ILoeBCcCF42Ssous0vEI9UeuDlHZjzPgwzqysLl5bWDk9VK/uvkdXPUkWl0vxfP8rNc9m/ZL+efTYrtyui2PdDWRNZ5cWJ5onVlYXOen9+rTO30duc74jZsJXCjTTs8G5iUSDIFDkoREM8KbTKW03OEXMmaUoE1oTAFTAPwkhO0ZsU0HIR5RyoUqCzpAQDxJhTHJNRHjlwgUkZrTxxDTyjOQmROSxqGYlziMn4FKlKXUNaWQmRYx7DOgTBRE4ap5G8gGATJC8NCYsag2PoSLvgg80/KASsDrqUFAnlPEXJkgeXOTp6JiKz/wjKGG4Dj9rZnGfWRLIqysAJwAlnpONQHixqcWP9ar8juSjxbtwelXe2MN7eFay0pSyHuMtLOqgGx7myABkpWIdr6SxzYKC+g0O8VVsajIr2zMMX9nNR1HB7utF6Xy3qw3yld0dalQfP2k/O/znzqvnrVDH98uPZ0zMn65flZPvrYu3TZm/8eC/dPDb+vnPlPjzvvn6zPDn6sFxr/X6rxte+VYuj937u9X60p1oXnjb+AnvkkmU=',
    ('dict-distinct', 'mlfci'): 'eNrz9XFz8vTj5WJkgABmIA4AYlagAAeUnQXEkkC8C4i9gFgPiEHqWRghNCtUH+cRZ0GexNKUzBKr4ozElPxyTpfM5JL4kNTiEg7XssyU1LzkVMY0Zs+8EsY8BgfDFDNTk7Rkc0PDNDMT4+Q04xQTQ0Njo2RTy7REQzNLo1Rzw6Qks2TjVEMj47SUREtjE2MDAzMLQ6C+VEuDVMNHDAyLzwlIPGxg2HSsgeNpA8PjNEEBx3NKCw5pM2XqKjTMiHU4sJaZ5dblOuYGVpYLMQ4HzjKzZMy1fqDQIuDEcZrdokHAyUJRRmLpXgkAFDRAKQ==',
    ('dict-distinct', 'mlfco'): 'eNo9kElrlEEQhme+LEyMGQQRgoRECYERHNJVvVV/p9GYCWKWMcSDIEivZBCjZDEeY1BEkKCg4MFDPHoUzxHEgwcPivoDRMFzfoHYEknDw/tSXdVdVXOz7fMX54eOVCsHp5bpZHaKSqX+33/Ll42s4znWzYqZbCuPiwPtz/Rm3p29v31ybrbdXOhMzzenFs8tTTdx0i9HfyOuNqEVWUCreAyghLU6QRSWhCOZjEnM6ChTTIq09yAUcwo1hxScjt4SYOBTSpQepDWJopEcOGhL3uUCAOIuKOSEnImgFdlgYhABYkpeAAomolBAsppaQSqnUuC5HcAUkvGYy4JV2jnnvZLCCYZCanIUAyljHVgpLbBkBHFWXWmlKBIK4/IrLDpl8hwyOIaBkUPlhdZAHoI05A1jpEMiEbiHpJRBo/nAha5fv74U19Zb5DmTISdGzFleEItcImrnrc5fC7I+SSA08l8cMOYGXUCwGvOggAZUebjzmcWFK50mByztRuiul2vLNtzaRFZSyctVuwllOnQrJ5AphnlzpJogGQiOZLDvtl21N2vTd7ohrvhYNM5sv6KvRdFju4O14Y/Vou/no8Fa41O1erT4UB+u3Hsidl6PHtsdqew/3OJbP/6c7lx9W2scr+u+MDZ07UX/+7Hi5ZvLlYnJif258YG7u3vPtmhPfHnw61LP9/boqdbGTH2k9VQ8/937eeAvUbmrkw==',
    ('dict-alias', 'mlfci'): 'eNrz9XFz8vTj5WJkgABmIA4AYlagAAeUnQXEkkC8C4i9gFgPiEHqWRghNCtU39+J/B94EktTMkusijMSU/LLOV0yk0viQ1KLSzhcyzJTUvOSUxnTmD3zShjzGBwskkyNzc0tjAySkpPSzI3NU0xNTQ0TzS1NUwwNUk2SUi3NTE0Tk8xM01LMU5KM05LMkyxNzRItDQxTk8yNU5LNHjEwLD4nIPGwgWHTsQaOpw0Mj9MEBRzPKS04pM2UqavQMCPW4cBaZpZbl+uYG1hZLsQ4HDjLzJIx1/qBQouAE8dpdosGAScLRRmJpXslAGVwQnk=',
    ('dict-alias', 'mlfco'): 'eNo9kE1LlVEQx+/zmHnNFKEWEhEERQpdPDPnbc6zumZqL169iK3jvObFuolatuuFQCR6W7S3RYu+QcvARVSrjKJFbfoELlt2wvDAj/+fOTNzZk5rdvrC5bnBI0Vt/9Qz7cyTslYb+u+/5MtzWU/n2FJWzGRb2yr39XDmUObKcnfsRGt2ujHfnpprTC5MLE41cNwvRb8cVxvQjCygVTwGUMJanSAKS8KRTMYkZnSUKSZF2nsQijmFmkMKTkdvCTDwSSUqD9KaRNFIDhy0Je9yAQBxFxRyQs5E0IpsMDGIADElLwAFE1EoIFmkZpDKqRR4HgcwhWQ85rJglXbOea+kcIKhkJocxUDKWAdWSgssGUGcFd1miiKhMC53YdEpk/eQwTEMjBwqL7QG8hCkIW8YIx0SicA9JKUMGs37L3b8+vXFuLbeJM+ZDDkxYs7ygljkElE7b3V+WpD1SQKhkf/igDEP6AKC1ZgXBTSgqoM/n1mYv9ZucMDK3gmd9WptyYbbG8gqqni1ajegSgeue4wj58SV1A1tOM8w3btiV+2t+tTdTohdH8vRsUevabcse2xnoD7yoSh7f28N1Ec/F8XRcmdopPbwhXj29tTw9sna3uYD/u5+nb6dLz893mkVP2Z6vr+a2Nt8n24eb3682n/v66Xy143xs8Nz44Mr2392a2+e9tXbP1/29LXPtIIpnvf/BWiWq40=',
}


def _check_alpha_wrapper_input(fixture, metadata, body):
    """Do not let equal outputs pass by accidentally comparing identical inputs."""
    interface, = read_document(metadata, 3).values()
    header, fragment = read_document(body, 8).values()
    fields = value_node(interface, 242, 14)
    owner, _, _, _, term, owned, _ = value_node(fragment, 401, 7)
    members = pack([pack(['raw', name]) for name in ('f', 'n')])
    if (text(fields[0]) != 'audit:shadow'
            or text(fields[11]) != hashlib.sha256(body).hexdigest()
            or value_node(header, 432, 6)[5] != ('int', 1)
            or text(owner) != pack(['MLF-OPEN-GROUP-3', 'audit:shadow', members])):
        raise ValueError(f'alpha-wrapper-{fixture}: wrong checked pair or owner')

    # let f = (\param -> ...) in let n = f ... in (). The parameter
    # shadows f's numeric ID only in the two alias controls.
    f, wrapper, continuation = value_node(term, 75, 3)
    param, argument_type, _ = value_node(wrapper, 71, 3)
    n, _, _ = value_node(continuation, 75, 3)
    param_id = 4 if fixture.endswith('distinct') else 1
    expected_type = 'Dict_Test' if fixture.startswith('dict-') else 'Int'
    if (value_node(f, 31, 2) != (('int', 1), ('text', 'f'))
            or value_node(n, 31, 2) != (('int', 2), ('text', 'n'))
            or value_node(owned, 1, 2) != (f, n)
            or value_node(param, 31, 2) != (('int', param_id), ('text', 'param'))
            or text(value_node(argument_type, 44, 2)[0]) != expected_type):
        raise ValueError(f'alpha-wrapper-{fixture}: wrong binding, parameter or type')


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
        _check_alpha_wrapper_input(fixture, (work / f'{fixture}.mlfci').read_bytes(),
                                   (work / f'{fixture}.mlfco').read_bytes())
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
        (m.group(1) or m.group(2)): m.group(3)
        for m in re.finditer(
            rf'^define (?:[^\n]*?(@mlf\.[a-z]+\.\d+)|(?:dso_local )?ptr ({PROMOTED_WORKER_SYM}))\([^\n]*\{{\n(.*?)^\}}',
            llvm_text, re.MULTILINE | re.DOTALL)
    }
    layouts = {
        m.group(1): m.group(2)
        for m in re.finditer(r'(@mlf\.curry\.layout\.\d+) = [^\n]*ptr (@mlf\.[a-z]+\.\d+)', llvm_text)
    }
    curry_descs = {
        m.group(1): m.group(2)
        for m in re.finditer(
            rf'^(@mlf\.curry\.desc\.\d+) = [^\n]*\{{ ptr (@mlf\.[a-z]+\.\d+|{PROMOTED_WORKER_SYM}), ptr ',
            llvm_text, re.MULTILINE)
    }
    const_closures = {}
    for m_cc in re.finditer(r'^(@mlf\.closure\.const\.\d+) = [^\n]+$', llvm_text, re.MULTILINE):
        cname, cline = m_cc.group(1), m_cc.group(0)
        targets = set(LLVM_FUNC_REF_RE.findall(cline))
        for dref in CURRY_DESC_REF_RE.findall(cline):
            if dref in curry_descs:
                targets.add(curry_descs[dref])
        if targets:
            const_closures[cname] = targets
    const_pairs = {}
    const_ctor_refs = {}
    for m_cp in re.finditer(
        r'^(@mlf\.ctor\.const\.\d+) = private local_unnamed_addr constant \{[^}\n]+\} (\{[^}\n]+\}), align 16$',
        llvm_text, re.MULTILINE):
        cname, cbody = m_cp.group(1), m_cp.group(2)
        const_ctor_refs[cname] = set(re.findall(r'@mlf\.(?:closure|ctor)\.const\.\d+', cbody))
        _op = r'(?:getelementptr inbounds \(i8, ptr [^)]+\)|inttoptr \([^)]+\)|@\S+|null)'
        # ABI v10 static binary Pair (tag=4, arity=2): 4*65536 + 2*256 + 12 = 262668.
        m_p2 = re.match(rf'^\{{ i64 262668, ptr ({_op}), ptr ({_op}), i64 0 \}}$', cbody)
        if m_p2:
            def _norm_c(tok):
                mc = re.search(r'@mlf\.(?:closure|ctor)\.const\.\d+', tok)
                return mc.group(0) if mc else tok
            const_pairs[cname] = (_norm_c(m_p2.group(1)), _norm_c(m_p2.group(2)))

    def expand_const_ctor_fns(root_sym):
        out = set()
        seen_c = set()
        stk = [root_sym]
        while stk:
            sym = stk.pop()
            if sym in seen_c:
                continue
            seen_c.add(sym)
            if sym in const_closures:
                out.update(const_closures[sym])
            for nxt in const_ctor_refs.get(sym, ()):
                if nxt not in seen_c:
                    stk.append(nxt)
        return out

    def has_pair_builder(body_text):
        if 'mlf.construct.2' in body_text or 'mlf_constructor_allocate' in body_text:
            return True
        return any(c in const_pairs for c in re.findall(r'@mlf\.ctor\.const\.\d+', body_text))

    init_entry = re.search(r'%root = call ptr (@mlf\.[a-z]+\.\d+)\(ptr null, ptr null\)', llvm_text)
    cur = init_entry.group(1) if init_entry else '@mlf.code.0'
    factory = None
    for _ in range(512):
        body = defs.get(cur)
        if body is None:
            raise ValueError(f'failed to locate factory body from {cur}')
        layout_m = re.search(r'@mlf\.curry\.layout\.\d+', body)
        if layout_m:
            cur = layouts[layout_m.group(0)]
            continue
        desc_refs = CURRY_DESC_REF_RE.findall(body)
        if len(desc_refs) == 1 and desc_refs[0] in curry_descs and not has_pair_builder(body):
            cur = curry_descs[desc_refs[0]]
            continue
        closures = re.findall(r'call ptr @(?:mlf_closure(?:_multi)?|mlf\.closure\.(?:inline|multi\.inline|capture\.\d+))\(ptr (@mlf\.[a-z]+\.\d+)', body)
        if len(closures) == 1 and not has_pair_builder(body):
            cur = closures[0]
            continue
        ret_const = re.findall(r'ret ptr (?:getelementptr inbounds \(i8, ptr )?(@mlf\.closure\.const\.\d+)', body)
        if len(ret_const) == 1 and len(const_closures.get(ret_const[0], ())) == 1 and not has_pair_builder(body):
            cur = next(iter(const_closures[ret_const[0]]))
            continue
        tails = re.findall(r'tail call ptr (@mlf\.[a-z]+\.\d+)\(', body)
        if len(tails) == 1 and not has_pair_builder(body):
            cur = tails[0]
            continue
        factory = body
        break
    if factory is None:
        raise ValueError('failed to reach factory export product builder')

    # Parse SSA def-use and binary pair tree inside the factory body.
    pairs = dict(const_pairs)
    ssa_deps = {}
    ssa_funcs = {}
    env_stores = {}
    ret_reg = None
    for line in factory.splitlines():
        s = line.strip()
        m_pair = re.match(
            r'^(%\S+) = call ptr @mlf\.construct\.2\(i64 4, ptr (%\S+|@mlf\.(?:closure|ctor)\.const\.\d+|getelementptr inbounds \(i8, ptr @mlf\.(?:closure|ctor)\.const\.\d+, i64 8\)|inttoptr \([^)]+\)), ptr (%\S+|@mlf\.(?:closure|ctor)\.const\.\d+|getelementptr inbounds \(i8, ptr @mlf\.(?:closure|ctor)\.const\.\d+, i64 8\)|inttoptr \([^)]+\))\)$',
            s)
        if m_pair:
            def norm_const(tok):
                mc = re.search(r'@mlf\.(?:closure|ctor)\.const\.\d+', tok)
                return mc.group(0) if mc else tok
            pairs[m_pair.group(1)] = (norm_const(m_pair.group(2)), norm_const(m_pair.group(3)))
            continue
        m_gep = re.match(r'^(%\S+) = getelementptr (?:inbounds )?i8, ptr (%\S+), i64 \d+$', s)
        if m_gep:
            ssa_deps[m_gep.group(1)] = {m_gep.group(2)}
            continue
        m_store = re.match(r'^store ptr (%\S+|@mlf\.curry\.desc\.[^\s,)\]}"]+|getelementptr inbounds \(i8, ptr @mlf\.(?:closure|ctor)\.const\.\d+, i64 8\)), ptr (%\S+),', s)
        if m_store:
            val, ptr = m_store.group(1), m_store.group(2)
            mc = re.search(r'@mlf\.(?:closure|ctor)\.const\.\d+', val)
            if mc:
                val = mc.group(0)
            base = next(iter(ssa_deps.get(ptr, (ptr,))))
            env_stores.setdefault(base, set()).add(val)
            continue
        m_def = re.match(r'^(%\S+) = (.+)$', s)
        if m_def:
            lhs, rhs = m_def.group(1), m_def.group(2)
            ssa_funcs[lhs] = set(LLVM_FUNC_REF_RE.findall(rhs))
            for lref in re.findall(r'@mlf\.curry\.layout\.\d+', rhs):
                if lref in layouts:
                    ssa_funcs[lhs].add(layouts[lref])
            for dref in CURRY_DESC_REF_RE.findall(rhs):
                if dref in curry_descs:
                    ssa_funcs[lhs].add(curry_descs[dref])
            for cref in re.findall(r'@mlf\.closure\.const\.\d+', rhs):
                if cref in const_closures:
                    ssa_funcs[lhs].update(const_closures[cref])
            for kref in re.findall(r'@mlf\.ctor\.const\.\d+', rhs):
                ssa_funcs[lhs].update(expand_const_ctor_fns(kref))
            ssa_deps[lhs] = set(re.findall(r'%[A-Za-z0-9_.]+', rhs))
            continue
        m_ret = re.match(r'^ret ptr (?:getelementptr inbounds \(i8, ptr (@mlf\.ctor\.const\.\d+), i64 8\)|(%\S+))$', s)
        if m_ret:
            ret_reg = m_ret.group(1) or m_ret.group(2)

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

    def is_worker_fn(sym):
        return (sym.startswith('@mlf.worker.') or sym.startswith('@mlf.result.')
                or bool(re.fullmatch(PROMOTED_WORKER_SYM, sym)))

    worker_direct_call_re = re.compile(
        rf'(?:musttail |tail )?call (?:ptr|\{{ i64, ptr \}}|\{{ ptr, ptr \}}) (@mlf\.[a-z]+\.\d+|{PROMOTED_WORKER_SYM})\('
    )

    # Build static call/closure/thunk reference graph across all LLVM functions.
    # For already-reached workers, follow ONLY direct call instructions; never
    # turn closure/constructor/descriptor/layout constants or bare function
    # addresses inside a worker into execution-reachable edges.
    fn_edges = {}
    for fn, body in defs.items():
        if is_worker_fn(fn):
            refs = set(worker_direct_call_re.findall(body))
        else:
            refs = set(LLVM_FUNC_REF_RE.findall(body))
            for lref in re.findall(r'@mlf\.curry\.layout\.\d+', body):
                if lref in layouts:
                    refs.add(layouts[lref])
            for dref in CURRY_DESC_REF_RE.findall(body):
                if dref in curry_descs:
                    refs.add(curry_descs[dref])
            for cref in re.findall(r'@mlf\.closure\.const\.\d+', body):
                if cref in const_closures:
                    refs.update(const_closures[cref])
            for kref in re.findall(r'@mlf\.ctor\.const\.\d+', body):
                refs.update(expand_const_ctor_fns(kref))
        refs.discard(fn)
        fn_edges[fn] = refs

    def reachable_workers_for_export(name, *, direct_entry_only=False):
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
            if reg in const_closures:
                seed_fns.update(const_closures[reg])
            if reg in curry_descs:
                seed_fns.add(curry_descs[reg])
            if reg in const_ctor_refs:
                seed_fns.update(expand_const_ctor_fns(reg))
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
            if direct_entry_only and is_worker_fn(fn):
                continue
            for nxt in fn_edges.get(fn, ()):
                if nxt not in seen_fns:
                    fstack.append(nxt)
        return {fn for fn in seen_fns if is_worker_fn(fn)}

    def has_non_musttail_self_call(w):
        return bool(re.search(rf'(?<!musttail )call (?:ptr|\{{ i64, ptr \}}|\{{ ptr, ptr \}}) {re.escape(w)}\(', defs[w]))

    def has_self_musttail(w):
        return (not has_non_musttail_self_call(w)) and bool(
            re.search(rf'musttail call (?:ptr|\{{ i64, ptr \}}|\{{ ptr, ptr \}}) {re.escape(w)}\(', defs[w]))

    def has_self_joinrec_loop(w):
        body = defs[w]
        # A recursive worker that makes a non-musttail self call has lost its own tail call
        # and must not be excused by an unrelated inner joinrec countdown loop.
        if has_non_musttail_self_call(w):
            return False
        blocks = {}
        succs = {}
        preds = {}
        cur_blk = None
        for raw_line in body.splitlines():
            line = raw_line.split(';', 1)[0]
            m_lbl = re.match(r'^([A-Za-z0-9_.]+):', line)
            if m_lbl:
                cur_blk = m_lbl.group(1)
                blocks[cur_blk] = []
                succs.setdefault(cur_blk, set())
                preds.setdefault(cur_blk, set())
            elif cur_blk is not None:
                blocks[cur_blk].append(line)
                for tgt in re.findall(r'\blabel %([A-Za-z0-9_.]+)', line):
                    succs[cur_blk].add(tgt)
                    preds.setdefault(tgt, set()).add(cur_blk)
        if not blocks:
            return False
        entry_lbl = next(iter(blocks))
        reachable = set()
        rq = [entry_lbl]
        while rq:
            b = rq.pop()
            if b in reachable:
                continue
            reachable.add(b)
            rq.extend(succs.get(b, ()))
        for hdr, body_lines in blocks.items():
            if hdr not in reachable or not re.fullmatch(r'joinrec\.\d+', hdr):
                continue
            # Collect all blocks reachable from hdr (non-empty path) and verify hdr is on a cycle.
            from_hdr = set()
            q = list(succs.get(hdr, ()))
            while q:
                b = q.pop()
                if b in from_hdr or b not in succs:
                    continue
                from_hdr.add(b)
                q.extend(succs[b])
            if hdr not in from_hdr:
                continue
            real_preds = preds.get(hdr, set())
            phi_preds = [
                re.findall(r'\[\s*[^,\]]+,\s*%([A-Za-z0-9_.]+)\s*\]', ln)
                for ln in body_lines
                if '= phi ptr ' in ln
            ]
            if phi_preds and all(
                len(in_preds) >= 2 and all(p in real_preds for p in in_preds) and any(p in from_hdr for p in in_preds)
                for in_preds in phi_preds
            ):
                return True
        return False

    direct_self_musttail = (
        'scanOr', 'scanAnd', 'sumDown',
    )
    required_musttail = direct_self_musttail + (
        'doLoop', 'doExportedLoop', 'doAliasLoop',
    )
    required_local_loop = (
        'bindLoop', 'doLocalLoop',
    )
    required_self_tail = required_musttail + required_local_loop
    self_workers_by_export = {}
    for export_name in required_self_tail:
        workers = reachable_workers_for_export(
            export_name,
            direct_entry_only=(export_name in direct_self_musttail),
        )
        if export_name in required_local_loop:
            self_workers = [w for w in workers if has_self_musttail(w) or has_self_joinrec_loop(w)]
        else:
            self_workers = [w for w in workers if has_self_musttail(w)]
        if not self_workers:
            kind = 'self-musttail or main joinrec loop' if export_name in required_local_loop else 'self-musttail'
            raise ValueError(
                f'named export {export_name!r} has no reachable {kind} worker (reachable={sorted(workers)})')
        self_workers_by_export[export_name] = set(self_workers)
    distinct_worker_ids = {w.rsplit('.', 1)[-1] for ws in self_workers_by_export.values() for w in ws}
    if len(distinct_worker_ids) < len(required_self_tail):
        raise ValueError(
            f'named self-tail exports did not resolve to distinct workers: {self_workers_by_export}')

    mut_workers = reachable_workers_for_export('doMutLoop')
    mut_cycle = []
    for w in mut_workers:
        targets = set(re.findall(rf'musttail call (?:ptr|\{{ i64, ptr \}}|\{{ ptr, ptr \}}) (@mlf\.(?:worker|result)\.\d+|{PROMOTED_WORKER_SYM})\(', defs[w]))
        for t in targets:
            if t != w and t in mut_workers and re.search(rf'musttail call (?:ptr|\{{ i64, ptr \}}|\{{ ptr, ptr \}}) {re.escape(w)}\(', defs[t]):
                mut_cycle.append((w, t))
    if not mut_cycle:
        raise ValueError(f'named export doMutLoop has no reachable mutual-musttail cycle (reachable={sorted(mut_workers)})')


def check_shared_caf_no_duplication(runner, compiler, manager, root, clang, runner_path):
    """Cross-crate unfolding must never duplicate non-value provider CAFs or
    cyclic user constructor rings."""
    work = runner.root / 'caf-sharing'
    work.mkdir()
    rt_dir = work / 'runtime'
    shutil.copytree(root / 'runtime', rt_dir)
    rt_c = rt_dir / 'mlf_runtime.c'
    rt_core = rt_dir / 'mlf_runtime_core.c'
    rt_target = rt_core if rt_core.exists() else rt_c
    rt_text = rt_target.read_text()
    read_marker = 'static MlfValue *read_integer(MlfValue *entry) {'
    show_marker = 'return decimal_int64(unbox_integer(entry));'
    ctor_marker = '#define CONSTRUCTED(tag) mlf_bench_constructed_node(tag)'
    if rt_text.count(read_marker) != 1 or rt_text.count(show_marker) != 1 or rt_text.count(ctor_marker) != 1:
        raise ValueError(f'expected unique audit markers in {rt_target.name}')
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
        'int64_t n = unbox_integer(entry);\n'
        '    { const char *p = getenv("MLF_AUDIT_LOG"); if (p) { FILE *f = fopen(p, "a"); if (f) { fprintf(f, "AUDIT_SHOW_INT %" PRId64 "\\n", n); fclose(f); } } }\n'
        '    return decimal_int64(n);')
    rt_target.write_text(rt_text)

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
                '--runtime', rt_c, '--build-dir', bdir, '--cache-dir', cdir,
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
        'ring = let { a :: Ring; a = Cell 71234 b; b :: Ring; b = Cell 81234 a } in a\n'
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


def check_nontail_unfolding_and_small_pure(runner, compiler, manager, root, clang, runner_path):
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
        '  pairSum :: (Int, Int) -> Int;\n'
        '  pairSum p = case p of { (a, b) -> a + b };\n'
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
        '    printInt (pairSum (19, 23));\n'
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
        '--runtime', root / 'runtime/mlf_runtime.c',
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
    if 'call ptr @mlf_application(' in trans_ll or 'call ptr @mlf.application.inline(' in trans_ll:
        raise ValueError('b1-transitive still emits @mlf_application after unfolding isLeq')

    # Verify b1-consumer unfolded non-tail (==) and isLeq into bare integer comparisons
    # and kept loopLeq as an application-free self-musttail worker with both icmp ops.
    cons_ll = Path(objs['b1-consumer/0.1.0/library']['path']).with_name('library.ll').read_text()
    if 'icmp eq i64' not in cons_ll or 'icmp slt i64' not in cons_ll:
        raise ValueError('b1-consumer did not unfold non-tail Eq / isLeq into raw icmp')
    cons_workers = find_worker_defs(cons_ll)
    loop_workers = [w for w, body in cons_workers
                    if f'musttail call ptr {w}(' in body
                    and '@mlf_application(' not in body
                    and '@mlf.application.inline(' not in body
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
    if 'b1-provider/0.1.0/library' not in req_data.get('unfolding_tables', {}):
        raise ValueError('b1-app native-request.json did not pin b1-provider in unfolding_tables')
    if sha(published_plan) != req_data['sha256']:
        raise ValueError('b1-app published native-plan.json digest differs from native-request.json')
    base_req = {
        **req_data,
        'dependencies': str(published_plan),
        'target': str(published_target),
    }
    legacy_base_req = {**base_req, 'unfolding_tables': {}}
    intact_report = work / 'intact.report.json'
    intact_req = work / 'intact.native-request.json'
    intact_req.write_text(json.dumps({**base_req, 'report': str(intact_report)}) + '\n')
    intact_res = runner.run('b1-pinned-intact', [
        compiler, 'build', '--emit', 'llvm', '--interface', root_mlfci,
        '--native-request', intact_req,
    ])
    if not intact_res.stdout or not intact_report.exists():
        raise ValueError('b1-pinned-intact positive control failed to emit LLVM or report')

    # Helper for crafting wire-format MLF-UNFOLDING-TABLE-1 payloads in tests.
    def pack_mlfu_fields(fields):
        return ''.join(f'{len(f)}:{f}' for f in fields)

    def make_mlfu_bytes(crate_id, iface_sha, raw_entries):
        return pack_mlfu_fields([
            'MLF-UNFOLDING-TABLE-1',
            crate_id,
            iface_sha,
            pack_mlfu_fields(raw_entries),
        ]).encode('utf-8')

    def with_rewritten_plan(tag, mutator):
        plan_obj = json.loads((folder / 'native-plan.json').read_text())
        mutator(plan_obj)
        plan_path = work / f'{tag}.native-plan.json'
        plan_bytes = (json.dumps(plan_obj) + '\n').encode('utf-8')
        plan_path.write_bytes(plan_bytes)
        return str(plan_path), hashlib.sha256(plan_bytes).hexdigest()

    # Fail-closed .mlfu controls:
    # (a) 1-byte tampered .mlfu fails with SHA-256 mismatch (no fallback to .mlfco).
    # (b) Missing pinned .mlfu fails closed even with intact .mlfco in checked_unfoldings.
    # (c) P1-1a: Swapping unfolding_tables in native-request.json (empty table or modified
    #     constant with valid recomputed .mlfu SHA-256) against intact native-plan.json fails closed.
    # (d) Truncated .mlfu with matching plan + request SHA-256 reaches decoder and fails framing.
    # (e) Mismatched .mlfu header interface_sha256 with matching plan + request SHA-256 fails closed.
    # (f) P1-1b: Cross-crate key hijack (entry key not exported by crate) fails closed.
    # (g) P1-4: Overflowing inner frame length (9223372036854775807:), unselected nodes=0,
    #     unselected UnfSmallPure non-rec nodes=97 (>96), and >256 deep XTypeApp chain all fail closed.
    prov_mlfu = Path(req_data['unfolding_tables']['b1-provider/0.1.0/library']['path'])
    prov_mlfu_orig = prov_mlfu.read_bytes()
    prov_iface_sha = req_data['unfolding_tables']['b1-provider/0.1.0/library']['interface_sha256']
    if not prov_mlfu_orig or len(prov_mlfu_orig) >= 65536:
        raise ValueError(f'unexpected b1-provider unfoldings.mlfu size: {len(prov_mlfu_orig)}')

    mlfu_tamper_report = work / 'mlfu-tamper.report.json'
    mlfu_tamper_req = work / 'mlfu-tamper.native-request.json'
    mlfu_tamper_req.write_text(json.dumps({**base_req, 'report': str(mlfu_tamper_report)}) + '\n')
    try:
        prov_mlfu.write_bytes(prov_mlfu_orig + b'X')
        res = runner.run('b1-tampered-mlfu', [
            compiler, 'build', '--emit', 'llvm', '--interface', root_mlfci,
            '--native-request', mlfu_tamper_req,
        ], status=1, expected=b'')
        if mlfu_tamper_report.exists():
            raise ValueError('tampered .mlfu produced a report instead of failing')
        if b'.mlfu SHA-256 digest mismatch' not in res.stderr:
            raise ValueError(f'tampered .mlfu did not report SHA-256 mismatch: {res.stderr!r}')
    finally:
        prov_mlfu.write_bytes(prov_mlfu_orig)

    mlfu_missing_report = work / 'mlfu-missing.report.json'
    mlfu_missing_req = work / 'mlfu-missing.native-request.json'
    mlfu_missing_req.write_text(json.dumps({**base_req, 'report': str(mlfu_missing_report)}) + '\n')
    prov_mlfu_backup = work / 'withheld-provider.mlfu'
    prov_mlfu.rename(prov_mlfu_backup)
    try:
        runner.run('b1-missing-pinned-mlfu', [
            compiler, 'build', '--emit', 'llvm', '--interface', root_mlfci,
            '--native-request', mlfu_missing_req,
        ], status=1, expected=b'')
        if mlfu_missing_report.exists():
            raise ValueError('missing pinned .mlfu silently fell back to .mlfco')
    finally:
        prov_mlfu_backup.rename(prov_mlfu)

    # P1-1a: Request swaps .mlfu to a valid empty table (and valid same-header alt table)
    # while keeping native-plan.json and its SHA-256 untouched -> must fail closed.
    empty_mlfu = work / 'forged-empty.mlfu'
    empty_mlfu_bytes = make_mlfu_bytes('b1-provider/0.1.0/library', prov_iface_sha, [])
    empty_mlfu.write_bytes(empty_mlfu_bytes)
    swap_report = work / 'mlfu-plan-swap.report.json'
    swap_req = work / 'mlfu-plan-swap.native-request.json'
    swap_tables = dict(base_req['unfolding_tables'])
    swap_tables['b1-provider/0.1.0/library'] = {
        **swap_tables['b1-provider/0.1.0/library'],
        'path': str(empty_mlfu),
        'sha256': hashlib.sha256(empty_mlfu_bytes).hexdigest(),
    }
    swap_req.write_text(json.dumps({**base_req, 'unfolding_tables': swap_tables, 'report': str(swap_report)}) + '\n')
    res = runner.run('b1-plan-request-mlfu-swap', [
        compiler, 'build', '--emit', 'llvm', '--interface', root_mlfci,
        '--native-request', swap_req,
    ], status=1, expected=b'')
    if swap_report.exists() or b'differs from verified native plan' not in res.stderr:
        raise ValueError(f'plan vs request .mlfu swap did not fail closed: {res.stderr!r}')

    # Truncated .mlfu with synchronized native-plan.json + plan SHA-256 reaches .mlfu decoder.
    trunc_mlfu = work / 'truncated.mlfu'
    trunc_bytes = prov_mlfu_orig[:-1]
    trunc_mlfu.write_bytes(trunc_bytes)
    trunc_sha = hashlib.sha256(trunc_bytes).hexdigest()
    trunc_plan_path, trunc_plan_sha = with_rewritten_plan(
        'trunc',
        lambda p: [
            d['unfoldings'].update({'path': str(trunc_mlfu), 'sha256': trunc_sha})
            for d in p['dependencies'] if d['crate_id'] == 'b1-provider/0.1.0/library'
        ],
    )
    trunc_report = work / 'mlfu-trunc.report.json'
    trunc_req = work / 'mlfu-trunc.native-request.json'
    trunc_tables = dict(base_req['unfolding_tables'])
    trunc_tables['b1-provider/0.1.0/library'] = {
        **trunc_tables['b1-provider/0.1.0/library'],
        'path': str(trunc_mlfu),
        'sha256': trunc_sha,
    }
    trunc_req.write_text(json.dumps({
        **base_req,
        'dependencies': trunc_plan_path,
        'sha256': trunc_plan_sha,
        'unfolding_tables': trunc_tables,
        'report': str(trunc_report),
    }) + '\n')
    res = runner.run('b1-truncated-mlfu', [
        compiler, 'build', '--emit', 'llvm', '--interface', root_mlfci,
        '--native-request', trunc_req,
    ], status=1, expected=b'')
    if trunc_report.exists() or b'truncated .mlfu frame payload' not in res.stderr:
        raise ValueError(f'truncated .mlfu did not fail decoding cleanly: {res.stderr!r}')

    # Mismatched .mlfu header interface_sha256 with synchronized plan + request SHA-256.
    flipped_iface = ('1' if prov_iface_sha[0] == '0' else '0') + prov_iface_sha[1:]
    bad_hdr_mlfu = work / 'bad-iface-hdr.mlfu'
    bad_hdr_bytes = make_mlfu_bytes('b1-provider/0.1.0/library', flipped_iface, [])
    bad_hdr_mlfu.write_bytes(bad_hdr_bytes)
    bad_hdr_sha = hashlib.sha256(bad_hdr_bytes).hexdigest()
    bad_hdr_plan_path, bad_hdr_plan_sha = with_rewritten_plan(
        'bad-iface-hdr',
        lambda p: [
            d['unfoldings'].update({'path': str(bad_hdr_mlfu), 'sha256': bad_hdr_sha})
            for d in p['dependencies'] if d['crate_id'] == 'b1-provider/0.1.0/library'
        ],
    )
    bad_iface_report = work / 'mlfu-bad-iface.report.json'
    bad_iface_req = work / 'mlfu-bad-iface.native-request.json'
    bad_iface_tables = dict(base_req['unfolding_tables'])
    bad_iface_tables['b1-provider/0.1.0/library'] = {
        **bad_iface_tables['b1-provider/0.1.0/library'],
        'path': str(bad_hdr_mlfu),
        'sha256': bad_hdr_sha,
    }
    bad_iface_req.write_text(json.dumps({
        **base_req,
        'dependencies': bad_hdr_plan_path,
        'sha256': bad_hdr_plan_sha,
        'unfolding_tables': bad_iface_tables,
        'report': str(bad_iface_report),
    }) + '\n')
    res = runner.run('b1-mismatched-mlfu-iface', [
        compiler, 'build', '--emit', 'llvm', '--interface', root_mlfci,
        '--native-request', bad_iface_req,
    ], status=1, expected=b'')
    if bad_iface_report.exists() or b'.mlfu interface SHA-256 mismatch' not in res.stderr:
        raise ValueError(f'mismatched .mlfu header interface_sha256 did not fail closed: {res.stderr!r}')

    # Helper to run a crafted .mlfu against synchronized plan + request and assert clean Either Left.
    def check_crafted_mlfu_rejected(tag, payload_bytes, expected_err):
        crafted_path = work / f'{tag}.mlfu'
        crafted_path.write_bytes(payload_bytes)
        crafted_sha = hashlib.sha256(payload_bytes).hexdigest()
        c_plan_path, c_plan_sha = with_rewritten_plan(
            tag,
            lambda p: [
                d['unfoldings'].update({'path': str(crafted_path), 'sha256': crafted_sha})
                for d in p['dependencies'] if d['crate_id'] == 'b1-provider/0.1.0/library'
            ],
        )
        c_rep = work / f'{tag}.report.json'
        c_req = work / f'{tag}.native-request.json'
        c_tables = dict(base_req['unfolding_tables'])
        c_tables['b1-provider/0.1.0/library'] = {
            **c_tables['b1-provider/0.1.0/library'],
            'path': str(crafted_path),
            'sha256': crafted_sha,
        }
        c_req.write_text(json.dumps({
            **base_req,
            'dependencies': c_plan_path,
            'sha256': c_plan_sha,
            'unfolding_tables': c_tables,
            'report': str(c_rep),
        }) + '\n')
        c_res = runner.run(f'b1-{tag}', [
            compiler, 'build', '--emit', 'llvm', '--interface', root_mlfci,
            '--native-request', c_req,
        ], status=1, expected=b'')
        if c_rep.exists() or expected_err not in c_res.stderr:
            raise ValueError(f'{tag} did not fail with {expected_err!r}: {c_res.stderr!r}')

    # P1-1b: Foreign key not exported by b1-provider must be rejected.
    hijack_entry = pack_mlfu_fields([
        'Other.hijacked', pack_mlfu_fields(['pure', '1']), '', '1', '0', '0',
        pack_mlfu_fields(['i', '1']),
    ])
    check_crafted_mlfu_rejected(
        'mlfu-foreign-key-hijack',
        make_mlfu_bytes('b1-provider/0.1.0/library', prov_iface_sha, [hijack_entry]),
        b'not exported by crate',
    )

    # Find an exported key of b1-provider that b1-consumer does NOT import (unselected entry)
    # and one that b1-consumer DOES import (selected entry) for P1-4 controls.
    prov_contract = json.loads((prov_mlfu.parent / 'contract.json').read_text())
    prov_export_keys = [e['key'] for e in prov_contract['exports']]
    unselected_key = next((k for k in prov_export_keys if 'eqTagNonTail' in k or 'unused' in k), prov_export_keys[0])
    selected_key = next((k for k in prov_export_keys if 'isLeq' in k), prov_export_keys[0])

    # P1-4a: Overflowing inner frame length 9223372036854775807: in kindText -> clean Left (no crash).
    overflow_entry = pack_mlfu_fields([
        unselected_key, '9223372036854775807:', '', '1', '0', '0', pack_mlfu_fields(['i', '1']),
    ])
    check_crafted_mlfu_rejected(
        'mlfu-inner-frame-overflow',
        make_mlfu_bytes('b1-provider/0.1.0/library', prov_iface_sha, [overflow_entry]),
        b'malformed .mlfu frame length header',
    )

    # P1-4b: Unselected entry claiming nodes=0 -> rejected before skipping body.
    zero_nodes_entry = pack_mlfu_fields([
        unselected_key, pack_mlfu_fields(['pure', '1']), '', '0', '0', '0', pack_mlfu_fields(['i', '1']),
    ])
    check_crafted_mlfu_rejected(
        'mlfu-unselected-zero-nodes',
        make_mlfu_bytes('b1-provider/0.1.0/library', prov_iface_sha, [zero_nodes_entry]),
        b'invalid unfolding node count',
    )

    # P1-4c: Unselected UnfSmallPure non-rec entry claiming nodes=97 (> bcMaxNonRecNodes 96) -> rejected.
    over_nonrec_entry = pack_mlfu_fields([
        unselected_key, pack_mlfu_fields(['pure', '1']), '', '97', '0', '0', pack_mlfu_fields(['i', '1']),
    ])
    check_crafted_mlfu_rejected(
        'mlfu-unselected-over-nonrec',
        make_mlfu_bytes('b1-provider/0.1.0/library', prov_iface_sha, [over_nonrec_entry]),
        b'invalid unfolding node count',
    )

    # P1-4d: Adversarial >256 nested XTypeApp syntax chain on selected key -> bounded depth Left.
    deep_term = pack_mlfu_fields(['i', '1'])
    refl_comp = pack_mlfu_fields(['r'])
    for _ in range(260):
        deep_term = pack_mlfu_fields(['A', deep_term, refl_comp])
    deep_entry = pack_mlfu_fields([
        selected_key, pack_mlfu_fields(['pure', '1']), '', '1', '0', '0', deep_term,
    ])
    check_crafted_mlfu_rejected(
        'mlfu-deep-syntax-nest',
        make_mlfu_bytes('b1-provider/0.1.0/library', prov_iface_sha, [deep_entry]),
        b'syntax nesting depth exceeds limit',
    )

    # R2 P1-2: Missing unit.o with intact non-empty unfolding_tables + pinned checked fallback
    # must still fall back lazily to checked IR (never abort early), while missing unit.o with
    # NO checked fallback in the plan must fail closed.
    prov_obj = Path(prov_mlfu.parent / 'unit.o')
    prov_obj_backup = work / 'withheld-provider-unit.o'
    prov_obj.rename(prov_obj_backup)
    try:
        fb_rep = work / 'mlfu-obj-fallback.report.json'
        fb_req = work / 'mlfu-obj-fallback.native-request.json'
        fb_req.write_text(json.dumps({**base_req, 'report': str(fb_rep)}) + '\n')
        fb_res = runner.run('b1-mlfu-missing-obj-checked-fallback', [
            compiler, 'build', '--emit', 'llvm', '--interface', root_mlfci,
            '--native-request', fb_req,
        ])
        if not fb_res.stdout or not fb_rep.exists():
            raise ValueError('missing unit.o with non-empty unfolding_tables failed to fall back to checked IR')
        fb_modes = {r['dependency']: r['mode'] for r in json.loads(fb_rep.read_text())['dependency_modes']}
        if fb_modes.get('b1-provider/0.1.0/library') != 'ir':
            raise ValueError(f'expected b1-provider to fall back to ir when unit.o is missing: {fb_modes}')

        no_chk_plan_path, no_chk_plan_sha = with_rewritten_plan(
            'no-checked-fallback',
            lambda p: [
                d.pop('checked', None)
                for d in p['dependencies'] if d['crate_id'] == 'b1-provider/0.1.0/library'
            ],
        )
        no_chk_rep = work / 'mlfu-obj-no-checked.report.json'
        no_chk_req = work / 'mlfu-obj-no-checked.native-request.json'
        no_chk_req.write_text(json.dumps({
            **base_req,
            'dependencies': no_chk_plan_path,
            'sha256': no_chk_plan_sha,
            'report': str(no_chk_rep),
        }) + '\n')
        no_chk_res = runner.run('b1-mlfu-missing-obj-no-checked', [
            compiler, 'build', '--emit', 'llvm', '--interface', root_mlfci,
            '--native-request', no_chk_req,
        ], status=1, expected=b'')
        if no_chk_rep.exists() or b'no checked fallback is pinned' not in no_chk_res.stderr:
            raise ValueError(f'missing unit.o without checked fallback did not fail closed: {no_chk_res.stderr!r}')
    finally:
        prov_obj_backup.rename(prov_obj)

    tamper_report = work / 'tamper.report.json'
    tamper_req = work / 'tamper.native-request.json'
    tamper_req.write_text(json.dumps({**legacy_base_req, 'report': str(tamper_report)}) + '\n')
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
    builtin_id, = [d['dependency'] for d in json.loads(intact_report.read_text())['dependency_modes']
                   if d['dependency'].startswith('mlf:builtin-') and d['mode'] == 'ir']
    if str(req_builtin) in base_req['checked_unfoldings']:
        raise ValueError('expected an unpinned IR builtin')
    emit = [compiler, 'build', '--emit', 'llvm', '--interface', root_mlfci,
            '--native-request', missing_builtin_req]
    req_builtin.rename(req_builtin_backup)
    try:
        for label, data, error in (
                ('absent', None, 'IO error: byte file read failed'),
                ('damaged', b'not a crate', 'binary magic mismatch'),
                ('incompatible', prov_mlfco.read_bytes(), '')):
            if data is not None:
                req_builtin.write_bytes(data)
            result = runner.run('b1-required-builtin-' + label, emit, status=1, expected=b'')
            diagnostic = f'{builtin_id}: reachable checked implementation required; {req_builtin}: {error}'
            if diagnostic.encode() not in result.stderr or missing_builtin_report.exists():
                raise ValueError(f'{label} builtin changed selection failure: {result.stderr!r}')
        if hasattr(os, 'mkfifo'):
            # Unlink after the reader opens, before sending any bytes. A second
            # open would fail deterministically even on a fast machine.
            req_builtin.unlink()
            os.mkfifo(req_builtin)
            writer = ('import os, sys, shutil\n'
                      'with open(sys.argv[1], "wb") as stream, open(sys.argv[2], "rb") as source:\n'
                      '    os.unlink(sys.argv[1])\n'
                      '    shutil.copyfileobj(source, stream)\n')
            with subprocess.Popen([sys.executable, '-c', writer, req_builtin, req_builtin_backup]) as feed:
                try:
                    runner.run('b1-builtin-once', emit, expected=intact_res.stdout)
                    if feed.wait(timeout=10) or missing_builtin_report.read_bytes() != intact_report.read_bytes():
                        raise ValueError('single-read builtin changed the dependency report')
                finally:
                    feed.kill()
    finally:
        req_builtin_backup.replace(req_builtin)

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
        '--runtime', root / 'runtime/mlf_runtime.c',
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
    if json.loads(absent_rep.read_text()) != json.loads(present_rep.read_text()):
        raise ValueError('absent unused builtin changed the dependency report')

    # Short-symbol positive controls:
    # 1) Legacy .mlfco-only mode (unfolding_tables: {}): switching ONLY d5-one's
    #    .mlfco pin changes LLVM SHA-256 while keeping identical dependency modes.
    # 2) Companion .mlfu mode (default): also unfolds cleanly vs unpinned.
    u_mlfco = Path(next(row['metadata'] for row in u_rep['crates']
                        if row['crate'] == 'd5-one/0.1.0/library')).with_suffix('.mlfco')
    if str(u_mlfco) not in u_base_req.get('checked_unfoldings', {}):
        raise ValueError(f'expected d5-one pin in checked_unfoldings: {u_base_req.get("checked_unfoldings")}')
    u_legacy_pinned_rep = unused_work / 'legacy-pinned.report.json'
    u_legacy_pinned_req = unused_work / 'legacy-pinned.request.json'
    u_legacy_pinned_req.write_text(json.dumps({
        **u_base_req,
        'unfolding_tables': {},
        'report': str(u_legacy_pinned_rep),
    }) + '\n')
    u_legacy_pinned_res = runner.run('b1-short-provider-legacy-pinned', [
        compiler, 'build', '--emit', 'llvm', '--interface', u_iface,
        '--native-request', u_legacy_pinned_req,
    ])
    u_unpinned_rep = unused_work / 'unpinned.report.json'
    u_unpinned_req = unused_work / 'unpinned.request.json'
    u_unpinned_req.write_text(json.dumps({
        **u_base_req,
        'checked_unfoldings': {
            k: v for k, v in u_base_req['checked_unfoldings'].items() if k != str(u_mlfco)
        },
        'unfolding_tables': {},
        'report': str(u_unpinned_rep),
    }) + '\n')
    u_unpinned_res = runner.run('b1-short-provider-unpinned', [
        compiler, 'build', '--emit', 'llvm', '--interface', u_iface,
        '--native-request', u_unpinned_req,
    ])
    if not u_unpinned_rep.exists() or not u_legacy_pinned_rep.exists():
        raise ValueError('short-provider control run did not write report')
    u_legacy_pinned_modes = {
        r['dependency']: r['mode'] for r in json.loads(u_legacy_pinned_rep.read_text())['dependency_modes']
    }
    if u_legacy_pinned_modes != present_modes:
        raise ValueError(f'short-provider legacy-pinned modes diverged: {u_legacy_pinned_modes} vs {present_modes}')
    u_unpinned_modes = {
        r['dependency']: r['mode'] for r in json.loads(u_unpinned_rep.read_text())['dependency_modes']
    }
    if u_unpinned_modes != present_modes:
        raise ValueError(f'short-provider unpinned modes diverged: {u_unpinned_modes} vs {present_modes}')
    present_sha = hashlib.sha256(present_res.stdout).hexdigest()
    u_legacy_pinned_sha = hashlib.sha256(u_legacy_pinned_res.stdout).hexdigest()
    u_unpinned_sha = hashlib.sha256(u_unpinned_res.stdout).hexdigest()
    if u_legacy_pinned_sha == u_unpinned_sha:
        raise ValueError(f'short-symbol provider did not unfold via legacy .mlfco (identical SHA {u_unpinned_sha})')
    if present_sha == u_unpinned_sha:
        raise ValueError(f'short-symbol provider did not unfold via .mlfu (identical LLVM SHA {present_sha})')

    # Pre-decode symbol-size guard + exact 1024/1025 UTF-8 byte boundary control (ASCII & multi-byte):
    # - keep1024 (1024 ASCII B) and keepUtf8 (512 x 2-byte 'é' = 1024 UTF-8 B) MUST enter .mlfu.
    # - drop1025 (1025 ASCII B) and dropUtf8 (512 x 'é' + 'a' = 1025 UTF-8 B, only 513 chars!) MUST NOT.
    # - banner (65536 B) tests the legacy 8192 B .mlfco symbol guard vs compact .mlfu.
    pad_work = work / 'padded-provider'
    pad_work.mkdir()
    pad_one = pad_work / 'pad-one'
    pad_one.mkdir()
    (pad_one / 'mlf-package.json').write_text(json.dumps(dict(
        format=1, name='pad-one', version='0.1.0', library={'modules': {'One': 'One.emlf'}},
    )) + '\n')
    (pad_one / 'One.emlf').write_text(
        'module One (bump, keep1024, drop1025, keepUtf8, dropUtf8, banner) where\n'
        'bump x = addInt x 1\n'
        'keep1024 _ = "' + 'k' * 1024 + '"\n'
        'drop1025 _ = "' + 'd' * 1025 + '"\n'
        'keepUtf8 _ = "' + '\u00e9' * 512 + '"\n'
        'dropUtf8 _ = "' + '\u00e9' * 512 + 'a"\n'
        'banner = "' + 'a' * 65536 + '"\n',
        encoding='utf-8')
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
        '--runtime', root / 'runtime/mlf_runtime.c',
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

    # Companion .mlfu vs legacy .mlfco symbol-size guard:
    # 1) With companion unfolding_tables (default), pad-one's compact .mlfu excludes
    #    the unused 65536 B string literal, so bump DOES unfold safely.
    # 2) In legacy .mlfco-only mode (unfolding_tables: {}), the 8192 B symbol guard
    #    skips decoding pad-one.mlfco (identical LLVM to unpinned), while SHA-256
    #    verification still fails closed.
    p_mlfu = Path(p_base_req['unfolding_tables']['pad-one/0.1.0/library']['path'])
    p_mlfu_text = p_mlfu.read_text(encoding='utf-8')
    if p_mlfu.stat().st_size >= 8192:
        raise ValueError(f'pad-one unfoldings.mlfu leaked unused literal ({p_mlfu.stat().st_size} B)')
    if ('keep1024' not in p_mlfu_text or 'drop1025' in p_mlfu_text or
            'keepUtf8' not in p_mlfu_text or 'dropUtf8' in p_mlfu_text):
        raise ValueError(
            f'pad-one .mlfu violated exact 1024/1025 UTF-8 byte boundary (size={len(p_mlfu_text)})')
    p_mlfu_rep = pad_work / 'mlfu.report.json'
    p_mlfu_req = pad_work / 'mlfu.request.json'
    p_mlfu_req.write_text(json.dumps({**p_base_req, 'report': str(p_mlfu_rep)}) + '\n')
    p_mlfu_res = runner.run('b1-padded-provider-mlfu', [
        compiler, 'build', '--emit', 'llvm', '--interface', p_iface,
        '--native-request', p_mlfu_req,
    ])
    if not p_mlfu_rep.exists():
        raise ValueError('padded-provider .mlfu run did not write report')

    p_legacy_base = {**p_base_req, 'unfolding_tables': {}}
    p_pinned_rep = pad_work / 'pinned.report.json'
    p_pinned_req = pad_work / 'pinned.request.json'
    p_pinned_req.write_text(json.dumps({**p_legacy_base, 'report': str(p_pinned_rep)}) + '\n')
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
        **p_legacy_base,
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
    p_mlfu_sha = hashlib.sha256(p_mlfu_res.stdout).hexdigest()
    p_pinned_sha = hashlib.sha256(p_pinned_res.stdout).hexdigest()
    p_unpinned_sha = hashlib.sha256(p_unpinned_res.stdout).hexdigest()
    if p_mlfu_sha == p_unpinned_sha:
        raise ValueError(
            f'padded provider did not unfold via compact .mlfu (identical LLVM SHA {p_mlfu_sha})')
    if p_pinned_sha != p_unpinned_sha or p_pinned_res.stdout != p_unpinned_res.stdout:
        raise ValueError(
            f'long-symbol provider unexpectedly unfolded in legacy .mlfco mode '
            f'(pinned LLVM SHA {p_pinned_sha} != unpinned SHA {p_unpinned_sha})')

    p_tamper_rep = pad_work / 'tamper.report.json'
    p_tamper_req = pad_work / 'tamper.request.json'
    p_tamper_req.write_text(json.dumps({**p_legacy_base, 'report': str(p_tamper_rep)}) + '\n')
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

    # Large-crate >524,288 B .mlfco wall breakthrough via compact .mlfu:
    # A provider whose .mlfco exceeds 524,288 B still emits a tiny .mlfu and
    # unfolds its small exported helper across the legacy 524 KiB wall.
    big_work = work / 'over512k-provider'
    big_work.mkdir()
    big_one = big_work / 'big-one'
    big_one.mkdir()
    (big_one / 'mlf-package.json').write_text(json.dumps(dict(
        format=1, name='big-one', version='0.1.0', library={'modules': {'BigOne': 'BigOne.emlf'}},
    )) + '\n')
    big_lines = ['module BigOne (bump) where', 'bump x = addInt x 1']
    for idx in range(96):
        big_lines.append(f'pad{idx} = "{idx:03d}' + chr(65 + (idx % 26)) * 6000 + '"')
    (big_one / 'BigOne.emlf').write_text('\n'.join(big_lines) + '\n')
    big_main = big_work / 'big-main'
    big_main.mkdir()
    big_manifest = big_main / 'mlf-package.json'
    big_manifest.write_text(json.dumps(dict(
        format=1, name='big-main', version='0.1.0',
        executables={'big-main': {'main': 'Main.emlf'}},
        dependencies={'big-one': {'path': '../big-one'}},
    )) + '\n')
    (big_main / 'Main.emlf').write_text('module Main where\nimport BigOne (bump)\nmain = printInt (bump 41)\n')
    big_bdir = big_work / 'build'
    big_cdir = big_work / 'cache'
    runner.run('b1-over512k-build', [
        manager, '--manifest', big_manifest, '--compiler', compiler, '--clang', clang,
        '--runtime', root / 'runtime/mlf_runtime.c',
        '--build-dir', big_bdir, '--cache-dir', big_cdir, '--jobs', '1', 'build',
    ], overrides={'MLF_BUILD_RUNNER': str(runner_path)}, timeout=180)
    runner.run('b1-over512k-execute', [big_bdir / 'bin/big-main'], expected=b'42\n')
    big_rep = json.loads((big_bdir / 'build-report.json').read_text())
    big_folder = Path(big_rep['codegen'][0]['query_report']).parent
    big_iface = Path(next(row['metadata'] for row in big_rep['crates'] if row['crate'].endswith('/target-big-main')))
    big_mlfco = Path(next(row['metadata'] for row in big_rep['crates']
                          if row['crate'] == 'big-one/0.1.0/library')).with_suffix('.mlfco')
    big_req_data = json.loads((big_folder / 'native-request.json').read_text())
    big_mlfco_size = big_mlfco.stat().st_size
    if big_mlfco_size <= 524288:
        raise ValueError(f'expected >524,288 B .mlfco for big-one, got {big_mlfco_size} B')
    big_mlfu = Path(big_req_data['unfolding_tables']['big-one/0.1.0/library']['path'])
    if big_mlfu.stat().st_size >= 8192:
        raise ValueError(f'big-one unfoldings.mlfu was not compact ({big_mlfu.stat().st_size} B)')
    big_base_req = {
        **big_req_data,
        'dependencies': str(big_folder / 'native-plan.json'),
        'target': str(big_folder / 'native-target.json'),
    }
    big_mlfu_rep = big_work / 'mlfu.report.json'
    big_mlfu_req = big_work / 'mlfu.request.json'
    big_mlfu_req.write_text(json.dumps({**big_base_req, 'report': str(big_mlfu_rep)}) + '\n')
    big_mlfu_res = runner.run('b1-over512k-mlfu', [
        compiler, 'build', '--emit', 'llvm', '--interface', big_iface,
        '--native-request', big_mlfu_req,
    ])
    big_legacy_rep = big_work / 'legacy.report.json'
    big_legacy_req = big_work / 'legacy.request.json'
    big_legacy_req.write_text(json.dumps({
        **big_base_req, 'unfolding_tables': {}, 'report': str(big_legacy_rep),
    }) + '\n')
    big_legacy_res = runner.run('b1-over512k-legacy', [
        compiler, 'build', '--emit', 'llvm', '--interface', big_iface,
        '--native-request', big_legacy_req,
    ])
    if hashlib.sha256(big_mlfu_res.stdout).hexdigest() == hashlib.sha256(big_legacy_res.stdout).hexdigest():
        raise ValueError('over-512KiB provider did not unfold via companion .mlfu across the 524,288 B wall')

    # P1-3, R2 P1-1, R2 P2-1 & R2 P2-2 controls:
    # 1) Mixed .mlfu (depth=1 entry in dep mix-b) + legacy .mlfco in BOTH actual lexicographic
    #    dependency orders:
    #    - mix-d-bc depends on mix-b (.mlfu, depth=1) and mix-c (legacy .mlfco): mix-b < mix-c
    #    - mix-d-cb depends on mix-a0 (legacy .mlfco) and mix-b (.mlfu, depth=1): mix-a0 < mix-b
    #    Both must preserve mix-b's depth=1 (verified directly in .mlfu metadata), filter out
    #    depth=2 wrapD, and emit identical depth=1 useC.
    # 2) R2 P1-1: Producer/decoder symmetry on exact maxDecodeDepth = 256 syntax height:
    #    - id256 (XAbs with 254 nested Box wrappers around Int -> total height 256) enters .mlfu
    #      and round-trips through consumer decoding cleanly;
    #    - id257 (255 nested Box wrappers -> total height 257) is pre-filtered by producer
    #      admitTemplate while normal sibling bump remains in .mlfu.
    # 3) R2 P2-2: Library request whose unfoldings output path collides with contract,
    #    contract.new, root .mlfci, or root .mlfco fails closed without altering root .mlfco.
    def unpack_mlfu(raw_text):
        out, pos, n = [], 0, len(raw_text)
        while pos < n:
            colon = raw_text.index(':', pos)
            ln = int(raw_text[pos:colon])
            out.append(raw_text[colon + 1:colon + 1 + ln])
            pos = colon + 1 + ln
        return out

    mix_work = work / 'mixed-depth-order'
    mix_work.mkdir()
    for pkg_name, deps, mod_name, src_text in [
        ('mix-a', {}, 'MixA', 'module MixA (baseVal) where\nbaseVal x = addInt x 1\n'),
        ('mix-a0', {}, 'MixLegacy', 'module MixLegacy (helperC) where\nhelperC x = addInt x 3\n'),
        ('mix-b', {'mix-a': {'path': '../mix-a'}}, 'MixB',
         'module MixB (wrapB) where\nimport MixA (baseVal)\nwrapB x = addInt (baseVal x) 2\n'),
        ('mix-c', {}, 'MixLegacy', 'module MixLegacy (helperC) where\nhelperC x = addInt x 3\n'),
        ('mix-d-bc', {'mix-b': {'path': '../mix-b'}, 'mix-c': {'path': '../mix-c'}}, 'MixD',
         'module MixD (wrapD, useC) where\nimport MixB (wrapB)\nimport MixLegacy (helperC)\n'
         'wrapD x = addInt (wrapB x) 4\nuseC x = addInt (helperC x) 5\n'),
        ('mix-d-cb', {'mix-a0': {'path': '../mix-a0'}, 'mix-b': {'path': '../mix-b'}}, 'MixD',
         'module MixD (wrapD, useC) where\nimport MixLegacy (helperC)\nimport MixB (wrapB)\n'
         'wrapD x = addInt (wrapB x) 4\nuseC x = addInt (helperC x) 5\n'),
    ]:
        pdir = mix_work / pkg_name
        pdir.mkdir()
        (pdir / 'mlf-package.json').write_text(json.dumps(dict(
            format=1, name=pkg_name, version='0.1.0',
            library={'modules': {mod_name: f'{mod_name}.emlf'}},
            **({'dependencies': deps} if deps else {}),
        )) + '\n')
        (pdir / f'{mod_name}.emlf').write_text(src_text)

    mix_bdir = mix_work / 'build'
    mix_cdir = mix_work / 'cache'
    emitted_d_mlfu = {}
    for d_pkg, legacy_dep, expect_b_before_legacy in [
        ('mix-d-bc', 'mix-c/0.1.0/library', True),
        ('mix-d-cb', 'mix-a0/0.1.0/library', False),
    ]:
        d_bdir = mix_bdir / d_pkg
        runner.run(f'b1-{d_pkg}-build', [
            manager, '--manifest', mix_work / d_pkg / 'mlf-package.json',
            '--compiler', compiler, '--clang', clang,
            '--runtime', root / 'runtime/mlf_runtime.c',
            '--build-dir', d_bdir, '--cache-dir', mix_cdir, '--jobs', '1', 'build',
        ], overrides={'MLF_BUILD_RUNNER': str(runner_path)}, timeout=180)
        d_rep = json.loads((d_bdir / 'build-report.json').read_text())
        # Verify the actual sorted crate order genuinely puts mix-b before/after legacy_dep.
        dep_order = [row['crate'] for row in d_rep['crates']
                     if row['crate'] in ('mix-b/0.1.0/library', legacy_dep)]
        expected_order = (['mix-b/0.1.0/library', legacy_dep] if expect_b_before_legacy
                          else [legacy_dep, 'mix-b/0.1.0/library'])
        if dep_order != expected_order:
            raise ValueError(f'{d_pkg}: expected dependency order {expected_order}, got {dep_order}')
        d_iface = Path(next(row['metadata'] for row in d_rep['crates'] if row['crate'] == f'{d_pkg}/0.1.0/library'))
        b_iface = Path(next(row['metadata'] for row in d_rep['crates'] if row['crate'] == 'mix-b/0.1.0/library'))
        c_iface = Path(next(row['metadata'] for row in d_rep['crates'] if row['crate'] == legacy_dep))
        c_mlfco = c_iface.with_suffix('.mlfco')
        b_mlfus = [p for p in mix_cdir.rglob('unfoldings.mlfu')
                   if (p.parent / 'contract.json').exists()
                   and json.loads((p.parent / 'contract.json').read_text()).get('crate_id') == 'mix-b/0.1.0/library']
        if not b_mlfus:
            raise ValueError('expected mix-b unfoldings.mlfu in cache')
        b_mlfu = b_mlfus[0]
        b_entries = {row[0]: row[1:] for row in (unpack_mlfu(e)[:6] for e in unpack_mlfu(unpack_mlfu(b_mlfu.read_text())[3]))}
        b_wrap_keys = [k for k in b_entries if 'wrapB' in k]
        if len(b_wrap_keys) != 1 or b_entries[b_wrap_keys[0]][4] != '1':
            raise ValueError(f'expected wrapB at exact depth=1 in mix-b unfoldings.mlfu, got {b_entries}')
        # Re-emit library-llvm for D with B via .mlfu (depth=1) and legacy_dep via .mlfco (omitted from unfolding_tables).
        d_out_mlfu = mix_work / f'{d_pkg}.mixed.mlfu'
        d_out_contract = mix_work / f'{d_pkg}.mixed.contract.json'
        d_lib_req = mix_work / f'{d_pkg}.mixed.request.json'
        d_lib_req.write_text(json.dumps({
            'format': 'mlf-native-request-v1',
            'kind': 'library',
            'identity': '0' * 64,
            'contract': str(d_out_contract),
            'unfoldings': str(d_out_mlfu),
            'checked_closure': {
                str(d_iface): hashlib.sha256(d_iface.read_bytes()).hexdigest(),
                str(b_iface): hashlib.sha256(b_iface.read_bytes()).hexdigest(),
                str(c_iface): hashlib.sha256(c_iface.read_bytes()).hexdigest(),
                str(c_mlfco): hashlib.sha256(c_mlfco.read_bytes()).hexdigest(),
            },
            'unfolding_tables': {
                'mix-b/0.1.0/library': {
                    'path': str(b_mlfu),
                    'sha256': hashlib.sha256(b_mlfu.read_bytes()).hexdigest(),
                    'interface_sha256': hashlib.sha256(b_iface.read_bytes()).hexdigest(),
                },
            },
        }) + '\n')
        runner.run(f'b1-{d_pkg}-mixed-emit', [
            compiler, 'build', '--emit', 'library-llvm', d_iface,
            '--native-request', d_lib_req,
        ])
        d_outer = unpack_mlfu(d_out_mlfu.read_text())
        d_entries = [unpack_mlfu(e)[:6] for e in unpack_mlfu(d_outer[3])]
        encoded_pkg = d_pkg.replace('-', 'z2dz')
        d_by_key = {row[0].replace(encoded_pkg, 'MIX_D'): row[1:] for row in d_entries}
        if any('wrapD' in k for k in d_by_key):
            raise ValueError(f'{d_pkg}: depth-2 export wrapD leaked past depth=1 budget after legacy .mlfco load: {d_by_key}')
        use_c_keys = [k for k in d_by_key if 'useC' in k]
        if len(use_c_keys) != 1 or d_by_key[use_c_keys[0]][4] != '1':
            raise ValueError(f'{d_pkg}: expected depth-1 export useC in mixed .mlfu output, got {d_by_key}')
        emitted_d_mlfu[d_pkg] = (d_by_key, d_iface, d_out_contract)

    # Both actual dependency load orders (mix-b<mix-c and mix-a0<mix-b) must match identically.
    if emitted_d_mlfu['mix-d-bc'][0] != emitted_d_mlfu['mix-d-cb'][0]:
        raise ValueError(
            f'mixed .mlfu + legacy .mlfco emission differed between load orders: '
            f'{emitted_d_mlfu["mix-d-bc"][0]} vs {emitted_d_mlfu["mix-d-cb"][0]}')

    # R2 P2-2: unfoldings colliding with contract, contract.new, root .mlfci, or root .mlfco fails closed.
    _, d_bc_iface, d_bc_contract = emitted_d_mlfu['mix-d-bc']
    d_bc_mlfco = d_bc_iface.with_suffix('.mlfco')
    d_bc_mlfco_sha_before = hashlib.sha256(d_bc_mlfco.read_bytes()).hexdigest()
    for col_tag, col_target in [
        ('collide-contract', d_bc_contract),
        ('collide-contract-new', Path(str(d_bc_contract) + '.new')),
        ('collide-iface', d_bc_iface),
        ('collide-mlfco', d_bc_mlfco),
    ]:
        col_req = mix_work / f'{col_tag}.request.json'
        col_req.write_text(json.dumps({
            'format': 'mlf-native-request-v1',
            'kind': 'library',
            'identity': '0' * 64,
            'contract': str(d_bc_contract),
            'unfoldings': str(col_target),
            'checked_closure': {},
            'unfolding_tables': {},
        }) + '\n')
        col_res = runner.run(f'b1-{col_tag}', [
            compiler, 'build', '--emit', 'library-llvm', d_bc_iface,
            '--native-request', col_req,
        ], status=1, expected=b'')
        if b'collides with interface, object or contract path' not in col_res.stderr:
            raise ValueError(f'{col_tag} did not reject colliding unfoldings output path: {col_res.stderr!r}')
    if hashlib.sha256(d_bc_mlfco.read_bytes()).hexdigest() != d_bc_mlfco_sha_before:
        raise ValueError('colliding unfoldings request modified root .mlfco')

    # R2 P1-1: Exact 256 / 257 syntax nesting height symmetry between producer admitTemplate and decoder.
    # A right-associative arrow chain of k arrows has XType height k + 1; wrapping it as the
    # parameter type of a closed 2-erased-node lambda `\_ -> 1` yields total XTerm+XType height k + 2.
    # - k = 254 -> total height 256: MUST enter .mlfu and round-trip through consumer decoding;
    # - k = 255 -> total height 257: MUST be filtered out by producer admitTemplate while siblings remain.
    depth_work = work / 'decode-depth-symmetry'
    depth_work.mkdir()
    depth_lib = depth_work / 'depth-lib'
    depth_lib.mkdir()
    def arrow_chain_type(arrows):
        return ' -> '.join(['Int'] * (arrows + 1))
    (depth_lib / 'mlf-package.json').write_text(json.dumps(dict(
        format=1, name='depth-lib', version='0.1.0', library={'modules': {'DepthLib': 'DepthLib.emlf'}},
    )) + '\n')
    (depth_lib / 'DepthLib.emlf').write_text(
        'module DepthLib (bump, id256, id257) where\n'
        'bump x = addInt x 1\n'
        f'id256 :: ({arrow_chain_type(254)}) -> Int\n'
        'id256 _ = 1\n'
        f'id257 :: ({arrow_chain_type(255)}) -> Int\n'
        'id257 _ = 2\n'
    )
    depth_main = depth_work / 'depth-main'
    depth_main.mkdir()
    depth_manifest = depth_main / 'mlf-package.json'
    depth_manifest.write_text(json.dumps(dict(
        format=1, name='depth-main', version='0.1.0',
        executables={'depth-main': {'main': 'Main.emlf'}},
        dependencies={'depth-lib': {'path': '../depth-lib'}},
    )) + '\n')
    (depth_main / 'Main.emlf').write_text(
        'module Main where\n'
        'import DepthLib (bump, id256, id257)\n'
        'keep256 f = f\n'
        'keep257 f = f\n'
        'main = seq (keep256 id256) (seq (keep257 id257) (printInt (bump 41)))\n'
    )
    depth_bdir = depth_work / 'build'
    depth_cdir = depth_work / 'cache'
    runner.run('b1-depth-symmetry-build', [
        manager, '--manifest', depth_manifest, '--compiler', compiler, '--clang', clang,
        '--runtime', root / 'runtime/mlf_runtime.c',
        '--build-dir', depth_bdir, '--cache-dir', depth_cdir, '--jobs', '1', 'build',
    ], overrides={'MLF_BUILD_RUNNER': str(runner_path)}, timeout=180)
    runner.run('b1-depth-symmetry-execute', [depth_bdir / 'bin/depth-main'], expected=b'42\n')
    depth_mlfus = [p for p in depth_cdir.rglob('unfoldings.mlfu')
                   if (p.parent / 'contract.json').exists()
                   and json.loads((p.parent / 'contract.json').read_text()).get('crate_id') == 'depth-lib/0.1.0/library']
    if not depth_mlfus:
        raise ValueError('expected depth-lib unfoldings.mlfu in cache')
    depth_keys = [unpack_mlfu(e)[0] for e in unpack_mlfu(unpack_mlfu(depth_mlfus[0].read_text())[3])]
    if not any('bump' in k for k in depth_keys):
        raise ValueError(f'depth-lib .mlfu dropped normal sibling bump: {depth_keys}')
    if not any('id256' in k for k in depth_keys):
        raise ValueError(f'depth-lib .mlfu did not admit exact height-256 id256: {depth_keys}')
    if any('id257' in k for k in depth_keys):
        raise ValueError(f'depth-lib .mlfu admitted height-257 id257 past maxDecodeDepth=256: {depth_keys}')


def check_direct_workers(runner, compiler, manager, root, clang, runner_path):
    """Exercise cross-crate direct multi-arg workers, Mode 1B strictOrder,
    anonymous XEAbs export lifting, saturated lazy thunks, oversaturated/HO
    fallback, on-demand declare, special-convention wrapper forwarding, and
    mixed IR-fallback stub bridging without recompiling consumers."""
    work = runner.root / 'direct-workers'
    work.mkdir()
    shared_hdr = ('-- mlf:syntax shared-haskell-v1\n'
                  '{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,\n'
                  '             KindSignatures, FlexibleContexts, FlexibleInstances,\n'
                  '             MultiParamTypeClasses, OverloadedStrings #-}\n')

    def write_pkg(name, body_files, deps=None, exe=None):
        pdir = work / name
        pdir.mkdir(parents=True, exist_ok=True)
        meta = dict(format=1, name=name, version='0.1.0')
        if exe:
            meta['executables'] = {exe: {'main': list(body_files.keys())[0]}}
        else:
            meta['library'] = {'modules': {k.rsplit('.', 1)[0]: k for k in body_files}}
        if deps:
            meta['dependencies'] = deps
        mpath = pdir / 'mlf-package.json'
        mpath.write_text(json.dumps(meta, indent=2) + '\n')
        for fname, src in body_files.items():
            (pdir / fname).write_text(src)
        return mpath

    write_pkg('dw-lib', {
        'DwLib.hs': shared_hdr + (
            'module DwLib (Opt(..), strictSecond, strictOrderRev, sumDown, makeAdder,\n'
            '              specialOpt, unusedWorker) where {\n'
            '  import MLF.Primitive;\n'
            '  data Opt a = NoneOpt | SomeOpt a;\n'
            '  -- Forces arg 1 first; arg 0 stays lazy when arg 1 <= 0.\n'
            '  strictSecond :: Int -> Int -> Int;\n'
            '  strictSecond x n = let {\n'
            '    go k acc = if k <= 0 then acc else go (k - 1) (acc + 1)\n'
            '  } in if n <= 0 then 42 else go n x;\n'
            '  -- Forces arg 1 strictly BEFORE arg 0.\n'
            '  strictOrderRev :: Int -> Int -> Int;\n'
            '  strictOrderRev a b = let {\n'
            '    step k s = if k <= 0 then s else step (k - 1) (s + 2);\n'
            '    total = b + a\n'
            '  } in if total == (0 - 999999) then 0 else step 6 (total + b);\n'
            '  -- Recursive 2-arg export exercising leaf lifting & lazy saturated thunk.\n'
            '  sumDown :: Int -> Int -> Int;\n'
            '  sumDown acc n = if n <= 0 then acc else sumDown (acc + n) (n - 1);\n'
            '  -- Arity-2 returning a closure for oversaturated + HO tests.\n'
            '  makeAdder :: Int -> Int -> Int -> Int;\n'
            '  makeAdder a b = let {\n'
            '    base = let { loop k s = if k <= 0 then s else loop (k - 1) (s + 1) } in loop a b\n'
            '  } in \\c -> base + c;\n'
            '  -- Result-plan candidate returning algebraic constructor.\n'
            '  specialOpt :: Int -> Int -> Opt Int;\n'
            '  specialOpt a b = let {\n'
            '    go k s = if k <= 0 then if s == 0 then NoneOpt else SomeOpt s else go (k - 1) (s + 1)\n'
            '  } in go a b;\n'
            '  unusedWorker :: Int -> Int -> Int;\n'
            '  unusedWorker x y = let {\n'
            '    go k s = if k <= 0 then s else go (k - 1) (s + 3)\n'
            '  } in go x y\n'
            '}\n'
        )
    })

    write_pkg('dw-mid', {
        'DwMid.hs': shared_hdr + (
            'module DwMid (runAll, runOrderPanic, runLazyArg0) where {\n'
            '  import MLF.Primitive;\n'
            '  import qualified DwLib as L;\n'
            '  apply2 :: (Int -> Int -> Int) -> Int -> Int -> Int;\n'
            '  apply2 f x y = f x y;\n'
            '  apply1 :: (Int -> Int) -> Int -> Int;\n'
            '  apply1 f x = f x;\n'
            '  unwrapOpt :: L.Opt Int -> Int;\n'
            '  unwrapOpt o = case o of { L.NoneOpt -> 0; L.SomeOpt v -> v };\n'
            '  runLazyArg0 :: Int;\n'
            '  runLazyArg0 = L.strictSecond (panic "arg0-should-stay-lazy") 0;\n'
            '  runOrderPanic :: Int;\n'
            '  runOrderPanic = L.strictOrderRev (panic "first-arg-boom") (panic "second-arg-boom");\n'
            '  runAll :: Int -> Int;\n'
            '  runAll k = let {\n'
            '    -- Saturated lazy thunk (cellOperands)\n'
            '    lazyPair = (L.sumDown 0 k, L.strictSecond (panic "unused-lazy") 0);\n'
            '    s1 = case lazyPair of { (a, b) -> a + b };\n'
            '    -- Oversaturated call (multiGenericApplication splitArity)\n'
            '    s2 = L.makeAdder 10 20 12;\n'
            '    -- Undersaturated partial + higher-order escape\n'
            '    partial = L.strictSecond 5;\n'
            '    s3 = apply1 partial 3 + apply2 L.sumDown 1 4;\n'
            '    -- Special-convention constructor-returning worker\n'
            '    s4 = unwrapOpt (L.specialOpt 3 4) + unwrapOpt (L.specialOpt 0 0);\n'
            '    -- Reverse strictOrder normal value\n'
            '    s5 = L.strictOrderRev 1 3\n'
            '  } in s1 + s2 + s3 + s4 + s5\n'
            '}\n'
        )
    }, deps={'dw-lib': {'path': '../dw-lib'}})

    app_m = write_pkg('dw-app', {
        'Main.hs': shared_hdr + (
            'module Main where {\n'
            '  import MLF.Primitive;\n'
            '  import qualified DwMid as M;\n'
            '  main :: IO ();\n'
            '  main = do {\n'
            '    n <- getArgCount;\n'
            '    if n == 0 then printInt (M.runAll 10)\n'
            '    else do {\n'
            '      mode <- getArg 0;\n'
            '      if eqString mode "lazy0" then printInt M.runLazyArg0\n'
            '      else printInt M.runOrderPanic\n'
            '    }\n'
            '  }\n'
            '}\n'
        )
    }, deps={'dw-mid': {'path': '../dw-mid'}, 'dw-lib': {'path': '../dw-lib'}}, exe='dw-app')

    cdir = work / 'cache'
    bdir = work / 'build'

    def run_build(label):
        runner.run(label, [
            manager, '--manifest', app_m, '--compiler', compiler, '--clang', clang,
            '--runtime', root / 'runtime/mlf_runtime.c',
            '--build-dir', bdir, '--cache-dir', cdir, '--jobs', '1', 'build',
        ], overrides={'MLF_BUILD_RUNNER': str(runner_path)}, timeout=240)
        return json.loads((bdir / 'build-report.json').read_text())

    def check_exe(label):
        exe = bdir / 'bin/dw-app'
        # s1 = (55 + 42) = 97; s2 = 42; s3 = 8 + 11 = 19; s4 = 7 + 0 = 7; s5 = 19 => 184
        runner.run(f'{label}-all', [exe], expected=b'184\n')
        runner.run(f'{label}-lazy0', [exe, 'lazy0'], expected=b'42\n')
        op = runner.run(f'{label}-order', [exe, 'order'], status=1, expected=b'')
        if b'second-arg-boom' not in op.stderr or b'first-arg-boom' in op.stderr:
            raise ValueError(f'{label}: strictOrder evaluation violated: {op.stderr!r}')

    rep = run_build('dw-all-native')
    folder = Path(rep['codegen'][0]['query_report']).parent
    inv = json.loads((folder / 'native-dependencies.json').read_text())
    objs = verify_native_link_inventory('dw-all-native', rep, inv, ('dw-lib/0.1.0/library', 'dw-mid/0.1.0/library'))

    lib_contract = json.loads(Path(objs['dw-lib/0.1.0/library']['path']).with_name('contract.json').read_text())
    mid_contract = json.loads(Path(objs['dw-mid/0.1.0/library']['path']).with_name('contract.json').read_text())
    mid_ll = Path(objs['dw-mid/0.1.0/library']['path']).with_name('library.ll').read_text()

    if lib_contract.get('export_abi') != 'mlf-crate-boxed/2':
        raise ValueError(f'direct workers changed export_abi: {lib_contract.get("export_abi")}')
    lib_slots = {e['slot']: e['key'] for e in lib_contract['exports']}
    lib_dw = {lib_slots[d['slot']]: d for d in lib_contract.get('direct_workers', [])}

    def find_dw(suffix):
        matches = [(k, v) for k, v in lib_dw.items() if suffix in k]
        if len(matches) != 1:
            raise ValueError(f'expected unique direct_worker matching {suffix}, got {matches}')
        return matches[0][1]

    ss = find_dw('strictSecond')
    sr = find_dw('strictOrderRev')
    sd = find_dw('sumDown')
    uw = find_dw('unusedWorker')
    if ss['arity'] != 2 or ss['strict_order'] != [1]:
        raise ValueError(f'unexpected strictSecond direct_worker metadata: {ss}')
    if sr['arity'] != 2 or sr['strict_order'] != [1, 0]:
        raise ValueError(f'unexpected strictOrderRev direct_worker metadata: {sr}')
    if sd['arity'] != 2 or sd['strict_order'] != [1]:
        raise ValueError(f'unexpected sumDown direct_worker metadata: {sd}')

    lib_prefix = 'mlf_crate_' + lib_contract['identity']
    mid_direct_imports = mid_contract.get('direct_imports', [])
    if not mid_direct_imports:
        raise ValueError('dw-mid recorded no direct_imports')
    di_by_slot = {d['slot']: d for d in mid_direct_imports if d['crate'] == 'dw-lib/0.1.0/library'}
    if di_by_slot.get(ss['slot'], {}).get('strict_order') != [1]:
        raise ValueError(f'dw-mid direct_imports missing strict_order [1] for strictSecond: {di_by_slot}')
    if di_by_slot.get(sr['slot'], {}).get('strict_order') != [1, 0]:
        raise ValueError(f'dw-mid direct_imports missing strict_order [1, 0] for strictOrderRev: {di_by_slot}')
    if f'declare dso_local ptr @{lib_prefix}_w_{ss["slot"]}(ptr, ptr)' not in mid_ll:
        raise ValueError('dw-mid did not declare called direct worker strictSecond')
    if f'call ptr @{lib_prefix}_w_{ss["slot"]}(' not in mid_ll:
        raise ValueError('dw-mid did not directly call strictSecond')
    if f'@{lib_prefix}_w_{uw["slot"]}(' in mid_ll:
        raise ValueError('dw-mid declared unused direct worker (violates on-demand declare)')

    check_exe('dw-all-native')

    # Explicit @mlf_direct_fallback bridge test: reuse dw-mid's cached native unit.o
    # (which directly calls dw-lib's workers) while dropping dw-lib from native-plan.json!
    import hashlib

    def file_sha256(p):
        return hashlib.sha256(Path(p).read_bytes()).hexdigest()

    orig_plan_path = folder / 'native-plan.json'
    orig_target_path = folder / 'native-target.json'
    orig_plan = json.loads(orig_plan_path.read_text())
    stub_dir = work / 'stub-bridge'
    stub_dir.mkdir()
    no_lib_plan = dict(orig_plan)
    no_lib_plan['dependencies'] = [d for d in orig_plan['dependencies'] if d['crate_id'] != 'dw-lib/0.1.0/library']
    no_lib_plan_path = stub_dir / 'native-plan.json'
    no_lib_plan_path.write_text(json.dumps(no_lib_plan) + '\n')
    no_lib_req_path = stub_dir / 'native-request.json'
    no_lib_req_path.write_text(json.dumps({
        'format': 'mlf-native-request-v1',
        'kind': 'program',
        'dependencies': str(no_lib_plan_path),
        'sha256': file_sha256(no_lib_plan_path),
        'target': str(orig_target_path),
        'report': str(stub_dir / 'native-dependencies.json'),
    }) + '\n')
    stub_ll = stub_dir / 'program.ll'
    emitted_stub = runner.run('dw-stub-emit', [
        compiler, 'build', '--emit', 'llvm', '--interface', rep['codegen'][0]['metadata'],
        '--native-request', no_lib_req_path,
    ], timeout=120)
    stub_ll.write_bytes(emitted_stub.stdout)
    stub_ll_text = stub_ll.read_text()
    if '@mlf_direct_fallback' not in stub_ll_text:
        raise ValueError('expected @mlf_direct_fallback bridge stubs when dw-lib falls back to IR')
    stub_obj = stub_dir / 'program.o'
    stub_exe = stub_dir / 'dw-app-stub'
    runner.run('dw-stub-compile', [clang, '-O2', '-Wno-override-module', '-c', stub_ll, '-o', stub_obj])
    link_cmd = next(c for c in rep['commands'] if c.get('job_id') == 'link-e-dw-app')
    lib_obj_resolved = str(Path(objs['dw-lib/0.1.0/library']['path']).resolve())
    stub_link_argv = []
    skip_next = False
    for tok in link_cmd['argv']:
        if skip_next:
            stub_link_argv.append(str(stub_exe))
            skip_next = False
        elif tok == '-o':
            stub_link_argv.append(tok)
            skip_next = True
        elif tok.endswith('/program.o'):
            stub_link_argv.append(str(stub_obj))
        elif Path(tok).exists() and str(Path(tok).resolve()) == lib_obj_resolved:
            continue
        else:
            stub_link_argv.append(tok)
    runner.run('dw-stub-link', stub_link_argv)
    runner.run('dw-stub-all', [stub_exe], expected=b'184\n')
    runner.run('dw-stub-lazy0', [stub_exe, 'lazy0'], expected=b'42\n')
    op_stub = runner.run('dw-stub-order', [stub_exe, 'order'], status=1, expected=b'')
    if b'second-arg-boom' not in op_stub.stderr or b'first-arg-boom' in op_stub.stderr:
        raise ValueError(f'dw-stub: strictOrder evaluation violated: {op_stub.stderr!r}')

    # Mixed IR fallback via mlfpkg: corrupt dw-lib unit.o -> dw-lib falls back to IR, dw-mid stays native.
    lib_obj = Path(objs['dw-lib/0.1.0/library']['path'])
    saved_obj = lib_obj.read_bytes()
    try:
        lib_obj.write_bytes(b'corrupted-dw-lib-for-direct-fallback-test\n')
        fb_rep = run_build('dw-ir-fallback')
        fb_modes = {r['dependency']: r['mode'] for r in fb_rep['dependency_modes'] if r['stage'] == 'link'}
        if fb_modes.get('dw-lib/0.1.0/library') != 'ir' or fb_modes.get('dw-mid/0.1.0/library') != 'native':
            raise ValueError(f'dw-ir-fallback unexpected modes: {fb_modes}')
        check_exe('dw-ir-fallback')
    finally:
        lib_obj.write_bytes(saved_obj)

    # 3-crate A -> B -> C cache-key invalidation + link-time ABI mismatch rejection test:
    # Build 1 (A=IR): B.callA derives strict_order=[], C caches against B_1.
    # Build 2 (A=native): B.callA derives strict_order=[1]; C must NOT hit stale B_1 cache.
    # Link rejection: hand-assembled plan pairing B_2 (strict_order=[1]) + stale C_1 ([]) must reject C_1 to IR.
    up_work = work / 'upgrade-abc'
    up_work.mkdir()

    def write_up(name, body_files, deps=None, exe=None):
        pdir = up_work / name
        pdir.mkdir(parents=True, exist_ok=True)
        meta = dict(format=1, name=name, version='0.1.0')
        if exe:
            meta['executables'] = {exe: {'main': list(body_files.keys())[0]}}
        else:
            meta['library'] = {'modules': {k.rsplit('.', 1)[0]: k for k in body_files}}
        if deps:
            meta['dependencies'] = deps
        mpath = pdir / 'mlf-package.json'
        mpath.write_text(json.dumps(meta, indent=2) + '\n')
        for fname, src in body_files.items():
            (pdir / fname).write_text(src)
        return mpath

    write_up('up-a', {
        'UpA.hs': shared_hdr + (
            'module UpA (strictA) where {\n'
            '  import MLF.Primitive;\n'
            '  strictA :: Int -> Int -> Int;\n'
            '  strictA x y = let {\n'
            '    go k s = if k <= 0 then s else go (k - 1) (s + 1)\n'
            '  } in if y <= 0 then 42 else go y x\n'
            '}\n'
        )
    })
    write_up('up-b', {
        'UpB.hs': shared_hdr + (
            'module UpB (callA) where {\n'
            '  import MLF.Primitive;\n'
            '  import qualified UpA as A;\n'
            '  callA :: Int -> Int -> Int;\n'
            '  callA a b = let {\n'
            '    r = A.strictA a b;\n'
            '    go k s = if k <= 0 then s else go (k - 1) (s + 1)\n'
            '  } in if r == (0 - 99999) then 0 else go 3 r\n'
            '}\n'
        )
    }, deps={'up-a': {'path': '../up-a'}})
    write_up('up-c', {
        'UpC.hs': shared_hdr + (
            'module UpC (runVal, runLazy, runOrder) where {\n'
            '  import MLF.Primitive;\n'
            '  import qualified UpB as B;\n'
            '  runVal :: Int -> Int -> Int;\n'
            '  runVal x y = let {\n'
            '    go k s = if k <= 0 then s else go (k - 1) (s + 1)\n'
            '  } in go 1 (B.callA x y);\n'
            '  runLazy :: Int;\n'
            '  runLazy = B.callA (panic "up-c-lazy0") 0;\n'
            '  runOrder :: Int;\n'
            '  runOrder = B.callA (panic "up-c-arg0") (panic "up-c-arg1")\n'
            '}\n'
        )
    }, deps={'up-b': {'path': '../up-b'}})
    up_app = write_up('up-app', {
        'Main.hs': shared_hdr + (
            'module Main where {\n'
            '  import MLF.Primitive;\n'
            '  import qualified UpC as C;\n'
            '  main :: IO ();\n'
            '  main = do {\n'
            '    n <- getArgCount;\n'
            '    if n == 0 then printInt (C.runVal 10 3)\n'
            '    else do {\n'
            '      mode <- getArg 0;\n'
            '      if eqString mode "lazy" then printInt C.runLazy\n'
            '      else printInt C.runOrder\n'
            '    }\n'
            '  }\n'
            '}\n'
        )
    }, deps={'up-a': {'path': '../up-a'}, 'up-b': {'path': '../up-b'}, 'up-c': {'path': '../up-c'}}, exe='up-app')

    up_cache = up_work / 'cache'
    up_build = up_work / 'build'

    def run_up(label):
        runner.run(label, [
            manager, '--manifest', up_app, '--compiler', compiler, '--clang', clang,
            '--runtime', root / 'runtime/mlf_runtime.c',
            '--build-dir', up_build, '--cache-dir', up_cache, '--jobs', '1', 'build',
        ], overrides={'MLF_BUILD_RUNNER': str(runner_path)}, timeout=240)
        return json.loads((up_build / 'build-report.json').read_text())

    def check_up_exe(label):
        exe = up_build / 'bin/up-app'
        # strictA 10 3 = 13 -> callA = 16 -> runVal = 17; runLazy = 42 + 3 = 45
        runner.run(f'{label}-val', [exe], expected=b'17\n')
        runner.run(f'{label}-lazy', [exe, 'lazy'], expected=b'45\n')
        op_u = runner.run(f'{label}-order', [exe, 'order'], status=1, expected=b'')
        if b'up-c-arg1' not in op_u.stderr or b'up-c-arg0' in op_u.stderr:
            raise ValueError(f'{label}: up-c strictOrder violated: {op_u.stderr!r}')

    # Seed up-a native cache, then corrupt up-a and clear up-b/up-c caches for Build 1 (A=IR).
    seed_rep = run_up('up-seed')
    seed_folder = Path(seed_rep['codegen'][0]['query_report']).parent
    seed_inv = json.loads((seed_folder / 'native-dependencies.json').read_text())
    seed_objs = verify_native_link_inventory('up-seed', seed_rep, seed_inv,
                                             ('up-a/0.1.0/library', 'up-b/0.1.0/library', 'up-c/0.1.0/library'))
    a_obj = Path(seed_objs['up-a/0.1.0/library']['path'])
    saved_a = a_obj.read_bytes()
    shutil.rmtree(Path(seed_objs['up-b/0.1.0/library']['path']).parent)
    shutil.rmtree(Path(seed_objs['up-c/0.1.0/library']['path']).parent)
    a_obj.write_bytes(b'corrupted-up-a-build1\n')

    # Build 1: A=IR -> B builds with callA strict_order=[], C caches against B_1.
    b1_rep = run_up('up-build1-a-ir')
    b1_modes = {r['dependency']: r['mode'] for r in b1_rep['dependency_modes'] if r['stage'] == 'link'}
    if b1_modes.get('up-a/0.1.0/library') != 'ir' or b1_modes.get('up-b/0.1.0/library') != 'native' or b1_modes.get('up-c/0.1.0/library') != 'native':
        raise ValueError(f'up-build1 unexpected modes: {b1_modes}')
    b1_folder = Path(b1_rep['codegen'][0]['query_report']).parent
    b1_plan = json.loads((b1_folder / 'native-plan.json').read_text())
    b1_inv = json.loads((b1_folder / 'native-dependencies.json').read_text())
    b1_objs = {r['dependency']: Path(r['path']) for r in b1_inv['objects']}
    b1_b_contract = json.loads(b1_objs['up-b/0.1.0/library'].with_name('contract.json').read_text())
    b1_c_contract = json.loads(b1_objs['up-c/0.1.0/library'].with_name('contract.json').read_text())
    b1_calla = b1_b_contract['direct_workers'][0]
    if b1_calla['strict_order'] != []:
        raise ValueError(f'up-build1 expected B.callA strict_order=[], got {b1_calla}')
    if b1_c_contract['direct_imports'][0]['strict_order'] != []:
        raise ValueError(f'up-build1 expected C direct_imports strict_order=[], got {b1_c_contract["direct_imports"]}')
    c1_pinned = next(d for d in b1_plan['dependencies'] if d['crate_id'] == 'up-c/0.1.0/library')
    check_up_exe('up-build1')

    # Build 2: restore A=native -> B rebuilds with strict_order=[1] and C MUST miss stale B_1 cache!
    a_obj.write_bytes(saved_a)
    b2_rep = run_up('up-build2-a-native')
    b2_modes = {r['dependency']: r['mode'] for r in b2_rep['dependency_modes'] if r['stage'] == 'link'}
    if any(b2_modes.get(k) != 'native' for k in ('up-a/0.1.0/library', 'up-b/0.1.0/library', 'up-c/0.1.0/library')):
        raise ValueError(f'up-build2 unexpected modes: {b2_modes}')
    b2_folder = Path(b2_rep['codegen'][0]['query_report']).parent
    b2_plan = json.loads((b2_folder / 'native-plan.json').read_text())
    b2_inv = json.loads((b2_folder / 'native-dependencies.json').read_text())
    b2_objs = {r['dependency']: Path(r['path']) for r in b2_inv['objects']}
    if b2_objs['up-c/0.1.0/library'] == b1_objs['up-c/0.1.0/library']:
        raise ValueError('up-build2 stale cache hit: C reused B_1 unit.o after B strict_order changed!')
    b2_b_contract = json.loads(b2_objs['up-b/0.1.0/library'].with_name('contract.json').read_text())
    b2_c_contract = json.loads(b2_objs['up-c/0.1.0/library'].with_name('contract.json').read_text())
    if b2_b_contract['direct_workers'][0]['strict_order'] != [1]:
        raise ValueError(f'up-build2 expected B.callA strict_order=[1], got {b2_b_contract["direct_workers"]}')
    if b2_c_contract['direct_imports'][0]['strict_order'] != [1]:
        raise ValueError(f'up-build2 expected C direct_imports strict_order=[1], got {b2_c_contract["direct_imports"]}')
    check_up_exe('up-build2')

    # Link-time ABI verification test: hand-assemble plan pairing B_2 (strict_order=[1]) + stale C_1 ([]).
    # NativeCrate must reject stale C_1 to Checked-IR while keeping A and B_2 native!
    mis_dir = up_work / 'mismatch-link'
    mis_dir.mkdir()
    mis_plan = dict(b2_plan)
    mis_plan['dependencies'] = [
        c1_pinned if d['crate_id'] == 'up-c/0.1.0/library' else d
        for d in b2_plan['dependencies']
    ]
    mis_plan_path = mis_dir / 'native-plan.json'
    mis_plan_path.write_text(json.dumps(mis_plan) + '\n')
    mis_report = mis_dir / 'native-dependencies.json'
    mis_req_path = mis_dir / 'native-request.json'
    mis_req_path.write_text(json.dumps({
        'format': 'mlf-native-request-v1',
        'kind': 'program',
        'dependencies': str(mis_plan_path),
        'sha256': file_sha256(mis_plan_path),
        'target': str(b2_folder / 'native-target.json'),
        'report': str(mis_report),
    }) + '\n')
    runner.run('up-mismatch-reject', [
        compiler, 'build', '--emit', 'llvm', '--interface', b2_rep['codegen'][0]['metadata'],
        '--native-request', mis_req_path,
    ], timeout=120)
    mis_inv = json.loads(mis_report.read_text())
    mis_modes = {r['dependency']: r['mode'] for r in mis_inv['dependency_modes']}
    mis_reasons = {r['dependency']: r.get('reason', '') for r in mis_inv['dependency_modes']}
    if mis_modes.get('up-a/0.1.0/library') != 'native' or mis_modes.get('up-b/0.1.0/library') != 'native':
        raise ValueError(f'up-mismatch-reject wrongly demoted provider A/B: {mis_modes}')
    if mis_modes.get('up-c/0.1.0/library') != 'ir' or 'direct worker ABI mismatch' not in mis_reasons.get('up-c/0.1.0/library', ''):
        raise ValueError(f'up-mismatch-reject failed to reject mismatched consumer C_1 to ir: {mis_modes} {mis_reasons}')


def check_recursive_hof_specialization(runner, compiler, manager, root, clang, runner_path):
    """Exercise Route 2b Mode A crate-level deduplicated cross-crate recursive HOF specialization."""
    work = runner.root / 'recursive-hof-spec'
    work.mkdir(parents=True, exist_ok=True)
    shared_hdr = (
        '-- mlf:syntax shared-haskell-v1\n'
        '{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,\n'
        '             KindSignatures, FlexibleContexts, FlexibleInstances,\n'
        '             MultiParamTypeClasses, OverloadedStrings #-}\n'
    )

    def make_pkg(name, **fields):
        directory = work / name
        directory.mkdir(parents=True, exist_ok=True)
        data = dict(format=1, name=name, version='0.1.0', **fields)
        data['source-syntax'] = 'shared-haskell-v1'
        path = directory / 'mlf-package.json'
        path.write_text(json.dumps(data, indent=2) + '\n')
        return path

    lib_m = make_pkg('hof-lib', library={'modules': {'HofLib': 'HofLib.hs'}})
    (lib_m.parent / 'HofLib.hs').write_text(
        shared_hdr +
        'module HofLib (HMap(..), HMaybe(..), myLookup, myMember, myMap, myFst, myCmpInt) where {\n'
        '  import MLF.Primitive;\n'
        '  data HMaybe a = HNothing | HJust a;\n'
        '  data HMap k v = HEmpty | HNode k v (HMap k v) (HMap k v);\n'
        '  isHJust :: forall a. HMaybe a -> Bool;\n'
        '  isHJust m = case m of { HNothing -> False; HJust _ -> True };\n'
        '  myLookup :: forall k v. (k -> k -> Int) -> k -> HMap k v -> HMaybe v;\n'
        '  myLookup cmp wanted tree = case tree of {\n'
        '    HEmpty -> HNothing;\n'
        '    HNode k v l r -> let { c = cmp wanted k } in\n'
        '      if c < 0 then myLookup cmp wanted l else if c > 0 then myLookup cmp wanted r else HJust v\n'
        '  };\n'
        '  myMember :: forall k v. (k -> k -> Int) -> k -> HMap k v -> Bool;\n'
        '  myMember cmp wanted tree = isHJust (myLookup cmp wanted tree);\n'
        '  myMap :: forall a b. (a -> b) -> [a] -> [b];\n'
        '  myMap f xs = case xs of { [] -> []; x : rest -> f x : myMap f rest };\n'
        '  myFst :: forall a b. (a, b) -> a;\n'
        '  myFst p = case p of { (a, _) -> a };\n'
        '  myCmpInt :: Int -> Int -> Int;\n'
        '  myCmpInt a b = if a < b then 0 - 1 else if a == b then 0 else 1\n'
        '}\n')

    cons_m = make_pkg('hof-cons', library={'modules': {'HofCons': 'HofCons.hs'}},
                      dependencies={'hof-lib': {'path': '../hof-lib'}})
    (cons_m.parent / 'HofCons.hs').write_text(
        shared_hdr +
        'module HofCons (lookupStrInt, lookupStrBool, memberStr, lookupIntVal,\n'
        '                mapFstNested, mapHJustA, mapHJustB, mapDynamic, mapCaptured, lookupLocalCmp) where {\n'
        '  import MLF.Primitive;\n'
        '  import HofLib;\n'
        '  lookupStrInt :: String -> HMap String Int -> Int;\n'
        '  lookupStrInt k m = case myLookup compareString k m of { HNothing -> 0 - 1; HJust v -> v };\n'
        '  lookupStrBool :: String -> HMap String Bool -> Bool;\n'
        '  lookupStrBool k m = case myLookup compareString k m of { HNothing -> False; HJust v -> v };\n'
        '  memberStr :: String -> HMap String Int -> Bool;\n'
        '  memberStr k m = myMember compareString k m;\n'
        '  lookupIntVal :: Int -> HMap Int Int -> Int;\n'
        '  lookupIntVal k m = case myLookup myCmpInt k m of { HNothing -> 0 - 1; HJust v -> v };\n'
        '  mapFstNested :: [((Int, Int), Int)] -> [Int];\n'
        '  mapFstNested xs = myMap myFst (myMap myFst xs);\n'
        '  mapHJustA :: [Int] -> [HMaybe Int];\n'
        '  mapHJustA xs = myMap HJust xs;\n'
        '  mapHJustB :: [String] -> [HMaybe String];\n'
        '  mapHJustB xs = myMap HJust xs;\n'
        '  mapDynamic :: (Int -> Int) -> [Int] -> [Int];\n'
        '  mapDynamic f xs = myMap f xs;\n'
        '  mapCaptured :: Int -> Int -> [Int] -> [Int];\n'
        '  mapCaptured scale delta xs = myMap (\\x -> addInt x delta) (myMap (\\x -> mulInt x scale) xs);\n'
        '  localCmp :: Int -> Int -> Int;\n'
        '  localCmp a b = if a < b then 0 - 1 else if a == b then 0 else 1;\n'
        '  lookupLocalCmp :: Int -> HMap Int Int -> Int;\n'
        '  lookupLocalCmp k m = case myLookup localCmp k m of { HNothing -> 0 - 1; HJust v -> v }\n'
        '}\n')

    app_m = make_pkg('hof-app', executables={'hof-probe': {'main': 'Main.hs'}},
                     dependencies={
                         'hof-lib': {'path': '../hof-lib'},
                         'hof-cons': {'path': '../hof-cons'},
                     })
    (app_m.parent / 'Main.hs').write_text(
        shared_hdr +
        'module Main where {\n'
        '  import MLF.Primitive;\n'
        '  import HofLib;\n'
        '  import HofCons;\n'
        '  showBool :: Bool -> String;\n'
        '  showBool b = if b then "True" else "False";\n'
        '  sumList :: [Int] -> Int;\n'
        '  sumList xs = case xs of { [] -> 0; x : rest -> x + sumList rest };\n'
        '  countJust :: forall a. [HMaybe a] -> Int;\n'
        '  countJust xs = case xs of { [] -> 0; m : rest -> (case m of { HNothing -> 0; HJust _ -> 1 }) + countJust rest };\n'
        '  main :: IO ();\n'
        '  main = let {\n'
        '    si = HNode "m" 20 (HNode "a" 10 HEmpty HEmpty) (HNode "z" 30 HEmpty HEmpty);\n'
        '    sb = HNode "m" True (HNode "a" False HEmpty HEmpty) (HNode "z" True HEmpty HEmpty);\n'
        '    im = HNode 5 50 (HNode 2 20 HEmpty HEmpty) (HNode 8 80 HEmpty HEmpty);\n'
        '    nested = [((3, 99), 77), ((4, 88), 66)]\n'
        '  } in do {\n'
        '    printInt (lookupStrInt "a" si);\n'
        '    printInt (lookupStrInt "x" si);\n'
        '    putStrLn (showBool (lookupStrBool "z" sb));\n'
        '    putStrLn (showBool (lookupStrBool "a" sb));\n'
        '    putStrLn (showBool (memberStr "m" si));\n'
        '    putStrLn (showBool (memberStr "q" si));\n'
        '    printInt (lookupIntVal 8 im);\n'
        '    printInt (sumList (mapFstNested nested));\n'
        '    printInt (countJust (mapHJustA [1, 2, 3]));\n'
        '    printInt (countJust (mapHJustB ["x", "y"]));\n'
        '    printInt (sumList (mapDynamic (\\n -> n + 1) [10, 20]));\n'
        '    printInt (sumList (mapCaptured 3 7 [2, 5]));\n'
        '    printInt (sumList (mapCaptured (quotInt 1 0) 2 []));\n'
        '    printInt (lookupLocalCmp 2 im)\n'
        '  }\n'
        '}\n')

    bdir = work / 'build'
    cdir = work / 'cache'
    runner.run('hof-spec-build', [
        manager, '--manifest', app_m, '--compiler', compiler, '--clang', clang,
        '--runtime', root / 'runtime/mlf_runtime.c',
        '--build-dir', bdir, '--cache-dir', cdir, '--jobs', '1', 'build',
    ], overrides={'MLF_BUILD_RUNNER': str(runner_path)}, timeout=300)
    report = json.loads((bdir / 'build-report.json').read_text())
    folder = Path(report['codegen'][0]['query_report']).parent
    deps = json.loads((folder / 'native-dependencies.json').read_text())
    objs = verify_native_link_inventory(
        'hof-spec-build', report, deps,
        ('hof-lib/0.1.0/library', 'hof-cons/0.1.0/library'))

    expected = b'10\n-1\nTrue\nFalse\nTrue\nFalse\n80\n7\n3\n2\n32\n35\n0\n20\n'
    runner.run('hof-spec-execute', [bdir / 'bin/hof-probe'], expected=expected)

    lib_contract = json.loads(Path(objs['hof-lib/0.1.0/library']['path']).with_name('contract.json').read_text())
    lib_id = lib_contract['identity']
    lib_slots = {e['key']: e['slot'] for e in lib_contract['exports']}
    cons_ll = Path(objs['hof-cons/0.1.0/library']['path']).with_name('library.ll').read_text()

    # Self-recursive workers (ordinary @mlf.worker.*, promoted @_w_*, or unboxed-result @mlf.result.*) inside hof-cons/library.ll.
    cons_workers = find_worker_defs(cons_ll, allow_result=True)
    self_rec = [(w, body) for w, body in cons_workers if f'call ptr {w}(' in body or f'call {{ i64, ptr }} {w}(' in body]

    # 1) myLookup compareString + myMember compareString specialize without @mlf_apply2, calling inline @mlf.compare.string.
    cmp_str_workers = [w for w, body in self_rec
                       if '@mlf.compare.string(' in body and '@mlf_apply2(' not in body]
    if not cmp_str_workers:
        raise ValueError(f'hof-cons missing compareString specialized lookup workers: {self_rec}')
    if 'call ptr @mlf_apply1(' in cons_ll or 'call ptr @mlf_apply2(' in cons_ll:
        raise ValueError('hof-cons still emits @mlf_apply1 or @mlf_apply2 after Mode A HOF specialization')

    # 2) myLookup myCmpInt specialized into an apply2-free worker calling hof-lib myCmpInt direct worker.
    cmp_int_key = next(k for k in lib_slots if 'myCmpInt' in k)
    cmp_int_sym = f'@mlf_crate_{lib_id}_w_{lib_slots[cmp_int_key]}'
    cmp_int_workers = [w for w, body in self_rec
                       if f'call ptr {cmp_int_sym}(' in body and '@mlf_apply2(' not in body]
    if not cmp_int_workers:
        raise ValueError(f'hof-cons did not specialize myLookup myCmpInt using {cmp_int_sym}')

    # 3) Verify per-crate Mode A sharing via each exported wrapper's inner callee:
    #    - lookupStrInt and lookupStrBool share the exact same specialized myLookup compareString worker;
    #    - mapHJustA and mapHJustB share the exact same specialized myMap HJust worker (P1 #1 regression guard);
    #    - mapFstNested calls the same specialized myMap myFst worker twice (nested contractCommonCalls + alphaEqErased).
    cons_contract = json.loads(Path(objs['hof-cons/0.1.0/library']['path']).with_name('contract.json').read_text())
    cons_id = cons_contract['identity']
    cons_slots = {e['key']: e['slot'] for e in cons_contract['exports']}
    def export_inner_callees(token):
        slot = cons_slots[next(k for k in cons_slots if token in k)]
        m = re.search(rf'^define (?:dso_local )?ptr @mlf_crate_{cons_id}_w_{slot}\([^\n]*\{{\n(.*?)^\}}',
                      cons_ll, re.MULTILINE | re.DOTALL)
        if not m:
            raise ValueError(f'hof-cons missing direct export for {token}')
        body = m.group(1)
        tramp = re.search(rf'musttail call ptr (@mlf\.worker\.\d+|{PROMOTED_WORKER_SYM})\(', body)
        if tramp and 'call void @llvm.sideeffect()' not in body:
            tramp_body = find_worker_def_body(cons_ll, tramp.group(1))
            if tramp_body is None:
                raise ValueError(f'hof-cons missing worker body for {tramp.group(1)}')
            body = tramp_body
        return re.findall(rf'call (?:ptr|\{{ i64, ptr \}}) (@mlf\.(?:worker|result)\.\d+|@mlf_crate_{cons_id}_w_\d+)\(', body)
    str_int_callees = export_inner_callees('lookupStrInt')
    str_bool_callees = export_inner_callees('lookupStrBool')
    if len(str_int_callees) != 1 or str_int_callees != str_bool_callees or str_int_callees[0] not in cmp_str_workers:
        raise ValueError(f'hof-cons did not share myLookup compareString across Int/Bool: {str_int_callees} vs {str_bool_callees}')
    just_a_callees = export_inner_callees('mapHJustA')
    just_b_callees = export_inner_callees('mapHJustB')
    if len(just_a_callees) != 1 or just_a_callees != just_b_callees:
        raise ValueError(f'hof-cons duplicated myMap HJust instead of sharing one worker: {just_a_callees} vs {just_b_callees}')
    fst_callees = export_inner_callees('mapFstNested')
    if len(fst_callees) != 2 or fst_callees[0] != fst_callees[1]:
        raise ValueError(f'hof-cons expected nested mapFstNested to call one shared worker twice, got {fst_callees}')

    # 4) Negative controls: mapDynamic keeps 1 direct call to myMap; lookupLocalCmp keeps 1 direct call to myLookup;
    #    myMember compareString leaves 0 direct calls to hof-lib myMember.
    my_map_key = next(k for k in lib_slots if 'myMap' in k)
    my_map_sym = f'@mlf_crate_{lib_id}_w_{lib_slots[my_map_key]}'
    my_map_calls = cons_ll.count(f'call ptr {my_map_sym}(')
    if my_map_calls != 1:
        raise ValueError(f'hof-cons expected exactly 1 direct call to {my_map_sym} (mapDynamic only), got {my_map_calls}')
    my_lookup_key = next(k for k in lib_slots if 'myLookup' in k)
    my_lookup_sym = f'@mlf_crate_{lib_id}_w_{lib_slots[my_lookup_key]}'
    my_lookup_calls = cons_ll.count(f'call ptr {my_lookup_sym}(')
    if my_lookup_calls != 1:
        raise ValueError(f'hof-cons expected exactly 1 direct call to {my_lookup_sym} (lookupLocalCmp only), got {my_lookup_calls}')
    my_member_key = next(k for k in lib_slots if 'myMember' in k)
    my_member_sym = f'@mlf_crate_{lib_id}_w_{lib_slots[my_member_key]}'
    if f'call ptr {my_member_sym}(' in cons_ll:
        raise ValueError(f'hof-cons did not specialize myMember compareString (still calls {my_member_sym})')


def check_stage1b_mixed_laziness(runner, tools, root, clang):
    """Exercise Stage 1B emitMixed (IR<->native) + Bomb 1 laziness, sibling panic & untaken branch."""
    work = runner.root

    def manifest(name, **fields):
        directory = work / name
        directory.mkdir(parents=True, exist_ok=True)
        data = dict(format=1, name=name, version='0.1.0', **fields)
        path = directory / 'mlf-package.json'
        path.write_text(json.dumps(data, indent=2) + '\n')
        return path

    def check(condition, message):
        if not condition:
            raise ValueError(message)

    runner_path = work / 'mlf-build-runner'
    runner.run('stage1b-mixed-runner', [clang, '-O2', '-std=c11', root / 'runtime/mlf_build_runner.c',
                                        '-o', runner_path])
    compiler = tools / 'emlf'
    manager = tools / 'mlfpkg'

    def mlfpkg(label, source, cache, directory, *action):
        return runner.run(
            label,
            [manager, '--manifest', source, '--compiler', compiler, '--clang', clang,
             '--runtime', root / 'runtime/mlf_runtime.c',
             '--build-dir', directory, '--cache-dir', cache, '--jobs', '1', *action],
            overrides={'MLF_BUILD_RUNNER': str(runner_path)},
            timeout=300,
        )

    base_m = manifest('base', library={'modules': {'Base': 'Base.emlf'}})
    (base_m.parent / 'Base.emlf').write_text(
        'module Base (baseVal, baseBoom, baseAdd) where\n'
        'baseVal :: Int\n'
        'baseVal = 10\n'
        'baseBoom :: Int\n'
        'baseBoom = panic "base-boom"\n'
        'baseAdd :: Int -> Int\n'
        'baseAdd x = addInt x 3\n'
    )
    mid_m = manifest('mid', library={'modules': {'Mid': 'Mid.emlf'}},
                     dependencies={'base': {'path': '../base'}})
    (mid_m.parent / 'Mid.emlf').write_text(
        'module Mid (midOk, midLazyAdd, midBoom) where\n'
        'import qualified Base\n'
        'midOk :: Int -> Int\n'
        'midOk x = Base.baseAdd (addInt x Base.baseVal)\n'
        'midLazyAdd :: Int\n'
        'midLazyAdd = addInt Base.baseBoom 1\n'
        'midBoom :: Int\n'
        'midBoom = panic "mid-boom"\n'
    )
    top_m = manifest('top', library={'modules': {'Top': 'Top.emlf'}},
                     dependencies={'mid': {'path': '../mid'}})
    (top_m.parent / 'Top.emlf').write_text(
        'module Top (topOk, topTriggerLazy, topBoom) where\n'
        'import qualified Mid\n'
        'topOk :: Int -> Int\n'
        'topOk x = addInt (Mid.midOk x) 7\n'
        'topTriggerLazy :: Int\n'
        'topTriggerLazy = Mid.midLazyAdd\n'
        'topBoom :: Int\n'
        'topBoom = panic "top-boom"\n'
    )
    cold_m = manifest('cold', library={'modules': {'Cold': 'Cold.emlf'}},
                      dependencies={'base': {'path': '../base'}})
    (cold_m.parent / 'Cold.emlf').write_text(
        'module Cold (coldVal, coldBoom) where\n'
        'import qualified Base\n'
        'coldVal :: Int\n'
        'coldVal = addInt Base.baseVal 90\n'
        'coldBoom :: Int\n'
        'coldBoom = panic "cold-boom"\n'
    )
    app_m = manifest('app', executables={'probe': {'main': 'Main.emlf'}},
                     dependencies={'base': {'path': '../base'}, 'mid': {'path': '../mid'},
                                   'top': {'path': '../top'}, 'cold': {'path': '../cold'}})
    (app_m.parent / 'Main.emlf').write_text(
        'module Main where\n'
        'import qualified Top\n'
        'import qualified Cold\n'
        'main = do\n'
        '  n <- getArgCount\n'
        '  if eqInt n 0\n'
        '    then printInt (Top.topOk 5)\n'
        '    else do\n'
        '      mode <- getArg 0\n'
        '      if eqString mode "cold"\n'
        '        then printInt Cold.coldVal\n'
        '        else if eqString mode "lazy-boom"\n'
        '          then printInt Top.topTriggerLazy\n'
        '          else printInt Top.topBoom\n'
    )

    cache = work / 'cache'
    build_dir = work / 'build'

    def verify(label, want):
        mlfpkg(f'stage1b-{label}-build', app_m, cache, build_dir, 'build')
        report = json.loads((build_dir / 'build-report.json').read_text())
        check(report['complete'], f'stage1b-{label}: build incomplete')
        modes = {r['dependency']: r['mode'] for r in report['dependency_modes'] if r['stage'] == 'link'}
        for dep, mode in want.items():
            check(modes.get(dep) == mode, f'stage1b-{label}: {dep} expected {mode}, got {modes}')
        folder = Path(report['codegen'][0]['query_report']).parent
        inventory = json.loads((folder / 'native-dependencies.json').read_text())
        objects = {r['dependency']: Path(r['path']) for r in inventory['objects']}

        exe = build_dir / 'bin/probe'
        runner.run(f'stage1b-{label}-ok', [exe], expected=b'25\n')
        runner.run(f'stage1b-{label}-cold', [exe, 'cold'], expected=b'100\n')
        lb = runner.run(f'stage1b-{label}-lazy-boom', [exe, 'lazy-boom'], status=1, expected=b'')
        check(b'base-boom' in lb.stderr, f'stage1b-{label}: lazy-boom stderr missing base-boom: {lb.stderr!r}')
        tb = runner.run(f'stage1b-{label}-top-boom', [exe, 'top-boom'], status=1, expected=b'')
        check(b'top-boom' in tb.stderr, f'stage1b-{label}: top-boom stderr missing top-boom: {tb.stderr!r}')
        return objects

    objs = verify('all-native', {
        'base/0.1.0/library': 'native',
        'mid/0.1.0/library': 'native',
        'top/0.1.0/library': 'native',
        'cold/0.1.0/library': 'native',
    })
    saved = {k: p.read_bytes() for k, p in objs.items()}

    # Verify v7 static global import slot shape in emitted library LLVM of mid & top.
    for dep in ('mid/0.1.0/library', 'top/0.1.0/library'):
        ll_path = objs[dep].with_name('library.ll')
        if ll_path.exists():
            ll_text = ll_path.read_text()
            check('_globals = private global ' in ll_text, f'{dep}: missing static _globals table')
            check('call void @mlf_register_roots(' in ll_text, f'{dep}: missing mlf_register_roots')
            check('_init(ptr %imports)' in ll_text, f'{dep}: missing v7 _init(ptr)')

    # IR -> Native -> Native
    objs['base/0.1.0/library'].write_bytes(b'forced-ir-fallback-base\n')
    ir_native_objs = verify('ir-to-native', {
        'base/0.1.0/library': 'ir',
        'mid/0.1.0/library': 'native',
        'top/0.1.0/library': 'native',
        'cold/0.1.0/library': 'native',
    })
    ir_native_mid = ir_native_objs['mid/0.1.0/library']
    saved_ir_mid = ir_native_mid.read_bytes() if ir_native_mid != objs['mid/0.1.0/library'] else None
    objs['base/0.1.0/library'].write_bytes(saved['base/0.1.0/library'])

    # Native -> IR -> Native
    objs['mid/0.1.0/library'].write_bytes(b'forced-ir-fallback-mid\n')
    verify('native-ir-native', {
        'base/0.1.0/library': 'native',
        'mid/0.1.0/library': 'ir',
        'top/0.1.0/library': 'native',
        'cold/0.1.0/library': 'native',
    })

    # IR -> IR -> Native
    objs['base/0.1.0/library'].write_bytes(b'forced-ir-fallback-base\n')
    if saved_ir_mid is not None:
        ir_native_mid.write_bytes(b'forced-ir-fallback-mid-ir-base\n')
    verify('ir-ir-native', {
        'base/0.1.0/library': 'ir',
        'mid/0.1.0/library': 'ir',
        'top/0.1.0/library': 'native',
        'cold/0.1.0/library': 'native',
    })
    objs['base/0.1.0/library'].write_bytes(saved['base/0.1.0/library'])
    objs['mid/0.1.0/library'].write_bytes(saved['mid/0.1.0/library'])
    if saved_ir_mid is not None:
        ir_native_mid.write_bytes(saved_ir_mid)

    # Native -> Native -> IR
    objs['top/0.1.0/library'].write_bytes(b'forced-ir-fallback-top\n')
    verify('native-native-ir', {
        'base/0.1.0/library': 'native',
        'mid/0.1.0/library': 'native',
        'top/0.1.0/library': 'ir',
        'cold/0.1.0/library': 'native',
    })
