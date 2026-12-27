#!/usr/bin/env python3
"""Black-box query-graph acceptance, with an independent wire/closure reader."""
from __future__ import annotations
import argparse
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
from concurrent.futures import ThreadPoolExecutor

ROOT = Path(__file__).resolve().parents[3]
sys.path.insert(0, str(ROOT / 'tools/shared'))
sys.path.insert(0, str(ROOT / 'tools/testing'))
from receipt_selection import identity, select

PREFIX = 'query-graph-acceptance/'
from artifact_binary_reference import read_document, tree_document, Invalid, require
from artifact_binary_typed import value_node as node, text, list_values as items, unpack, n, s, l
from query_generation import Generation, cache_directory
from finish_receipts import (check_receipts, forge_generation, wrong_template_stamp,
                             forge_template_generation, forge_direct_binding_generation)


def sha(data): return hashlib.sha256(data).hexdigest()
def frame(values): return ''.join(f'{len(v)}:{v}' for v in values)


def verifier_inputs():
    paths = [Path(__file__), Path(__file__).with_name('finish_receipts.py'),
             Path(__file__).with_name('template_receipts.py'), ROOT / 'tools/testing/receipt_selection.py']
    paths += [ROOT / 'tools/shared' / name for name in (
        'query_generation.py', 'artifact_binary_reference.py',
        'artifact_binary_typed.py', 'artifact_binary_open.py', 'artifact_structure_contract.json')]
    return {str(path.relative_to(ROOT)): sha(path.read_bytes()) for path in paths}


def require_current_run(record, binary_hash, inputs):
    require(not record['complete'] and record['binary_sha256'] == binary_hash,
            'resume requires the same unfinished compiler run')
    require(record.get('verifier_inputs') == inputs,
            'resume verifier inputs changed; use a fresh output directory')


def spec(source, cache, builtin, identity='query-acceptance'):
    return frame(['MLF-CRATE-1', identity, '', 'false',
                  frame([frame(['App', str(source)])]), '', str(cache), str(builtin / 'unit')])
def read(path, schema): return read_document(path.read_bytes(), schema).values()[0]
def pair(value): return node(value, 2, 2)


def replace_result(records, wanted, digest):
    """Repin a trusted result and all reads of it without changing read order."""
    require(wanted in records, 'fixture result key missing')
    return {
        key: {'sha': digest if key == wanted else entry['sha'],
              'reads': [(dependency, digest if dependency == wanted else expected)
                        for dependency, expected in entry['reads']],
              'payload': digest if key == wanted else entry['payload']}
        for key, entry in records.items()
    }


def dangling_generation(wire):
    """Break one read while retaining the generation's wire format."""
    rows = list(wire.rows)
    for index, row in enumerate(rows):
        key, result, reads, location = node(row, 410, 4)
        edges = list(items(reads))
        if edges:
            _, expected = pair(edges[0])
            edges[0] = n(2, s(frame(['Binding', 'absent-definition'])), expected)
            rows[index] = n(410, key, result, l(*edges), location)
            return wire.encode_rows(rows)
    raise Invalid('dangling fixture requires a dependency')


def repin_generation(wire, key, digest):
    """Repin the result, location and every incoming read in the original layout."""
    rows = []
    for row in wire.rows:
        name, result, reads, location = node(row, 410, 4)
        edges = [n(2, dep, s(digest) if text(dep) == key else observed)
                 for dep, observed in map(pair, items(reads))]
        if text(name) == key:
            result, location = s(digest), n(5, s(digest))
        rows.append(n(410, name, result, l(*edges), location))
    return wire.encode_rows(rows)


def graph(cache):
    directory = cache_directory(cache)
    current = text(read(directory / 'CURRENT', 6))
    raw = (directory / 'generations' / (current + '.mlfqg')).read_bytes()
    generation = Generation(raw, expected_hash=current)
    result = generation.nodes
    for entry in result.values():
        payload = entry['payload']
        if payload:
            raw = (directory / 'results' / (payload + '.mlfqr')).read_bytes()
            require(sha(raw) == payload == entry['sha'], 'query payload SHA256')
            require(tree_document(read_document(raw, 6).values(), schema=6) == raw,
                    'query payload canonical bytes')
    return current, result


def check_payload_recovery(report, original, payload):
    """One checked refill serves every owner of the damaged content address."""
    owners = {g['id'] for g in original['groups'] if g['query_key'] == payload}
    misses = [g['id'] for g in report['groups'] if g['cached'] is False]
    require(len(misses) == 1 and misses[0] in owners,
            'payload recovery must re-infer one owner of the damaged result')
    expected = dict(original, inferred_groups=1, reused_groups=len(original['groups']) - 1,
                    groups=[dict(g, cached=g['id'] != misses[0]) for g in original['groups']])
    require(report == expected,
            'payload recovery changed unrelated groups, contracts or reuse counts')


OUTPUT_SUFFIXES = ('.mlfci', '.mlfco')


def outputs(prefix):
    return tuple(prefix.with_suffix(ext).read_bytes() for ext in OUTPUT_SUFFIXES)


def check_outputs(expected, actual):
    for ext in OUTPUT_SUFFIXES:
        reference, path = expected.with_suffix(ext), actual.with_suffix(ext)
        require(path.read_bytes() == reference.read_bytes(), f'{path} differs from {reference}')


def check_query_keys(incremental, clean):
    require([g['query_key'] for g in incremental['groups']] == [g['query_key'] for g in clean['groups']],
            'incremental and clean query keys differ')


def execute(binary, argv, *, env=None, success=True):
    variables = dict(os.environ, GHCRTS='', GHC_ENVIRONMENT='-', LANG='C.UTF-8', LC_ALL='C.UTF-8', TZ='UTC')
    variables.update(env or {})
    result = subprocess.run([str(binary), *map(str, argv)], env=variables,
                            stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=300)
    if success:
        if result.returncode != 0 or result.stderr:
            raise Invalid(f'{argv}: exit {result.returncode}: {result.stderr.decode(errors="replace")}')
    else:
        require(result.returncode != 0, f'expected failure: {argv}')
    return result

HEADER = '-- mlf:syntax shared-haskell-v1\n{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes, KindSignatures, FlexibleContexts, FlexibleInstances, MultiParamTypeClasses, OverloadedStrings #-}\nmodule App where {\nimport MLF.Primitive;\n'
def source_text(body):
    return HEADER + ';\n'.join(line for line in body.strip().splitlines() if line.strip()) + '\n}\n'


def recursive_prefix(method='x', extra='', mutual=False, local=False):
    # Keep the recursive declarations at the same locations as the evidence names shift.
    peer = 'mate' if mutual else 'loop'
    signature = 'loop :: Int -> Int -> Int\n' if local else ''
    result = r'let { go = ((\y -> pass y) :: forall a. Pass a => a -> a) } in go x' if local else 'pass x'
    return ('class Pass a where { pass :: a -> a }\n'
            f'instance Pass Int where {{ pass x = {method} }}\n'
            f'class Extra a where {{ extra :: a -> a }}{extra}\n'
            f'{signature}loop n x = if eqInt n 0 then {result} else {peer} (subInt n 1) x\n'
            'untouched x = x\n'
            + ('mate n x = if eqInt n 0 then pass x else loop (subInt n 1) x\n' if mutual else ''))


def check_prefix_edit(case, report, cache, previous):
    def group_for(name):
        matches = [g for g in report['groups']
                   if any(m.endswith(f'z3az{name}5z3azvalue0z3az') for m in g['members'])]
        require(len(matches) == 1, f'{case}: expected one SCC for {name}')
        return matches[0]

    target = group_for('loop')
    untouched = group_for('untouched')
    if case == 'mutual-prefix':
        require(group_for('mate') == target, 'loop and mate must remain mutually recursive')
    # Inspect XAbs binders in this raw fragment. A reference or another
    # group's symbol table cannot establish that the evidence labels moved.
    payload = cache_directory(cache) / 'results' / (target['query_key'] + '.mlfqr')
    _, raw = node(read(payload, 6), 425, 2)
    pending = [node(raw, raw[1], 7)[4]]
    prefix = 'givenDictionary' if case == 'local-prefix' else 'wantedDictionary'
    labels = []
    while pending:
        term = pending.pop()
        if term[0] == 'node':
            if term[1] == 71:
                hint = text(node(node(term, 71, 3)[0], 31, 2)[1])
                if hint.startswith(prefix) and hint[len(prefix):].isdigit():
                    labels.append(hint)
            pending.extend(reversed(term[2]))
    require(labels, f'{case}: missing {prefix} binder')
    if previous is not None:
        owner, old_labels, old_key = previous
        require(target['id'] == owner and labels != old_labels, f'{case}: expected evidence label drift')
        require(target['cached'] is False, f'{case}: reused changed SCC')
        require(untouched['cached'] is True and untouched['query_key'] == old_key,
                f'{case}: lost reuse of untouched SCC')
    return target['id'], labels, untouched['query_key']


CASES = {
    'body': ['getName x = addInt x 1\ngreeting x = getName x\nuntouched x = x\n',
             'getName x = addInt x 2\ngreeting x = getName x\nuntouched x = x\n'],
    'type': ['getName :: Int -> Int\ngetName x = x\ngreeting x = getName x\nuntouched x = x\n',
             'getName :: Bool -> Bool\ngetName x = x\ngreeting x = getName x\nuntouched x = x\n'],
    'protection': ['getName :: forall a. a -> a\ngetName x = x\ngreeting x = getName x\nuntouched x = x\n',
                   'getName x = x\ngreeting x = getName x\nuntouched x = x\n'],
    'datatype': ['data User = User Int\nvalue = User 3\ngetName (User x) = x\ngreeting = getName value\nuntouched x = x\n',
                 'data User = User Bool\nvalue = User True\ngetName (User x) = x\ngreeting = getName value\nuntouched x = x\n'],
    'constructor-owner': ['data A = Mark\ndata B = Keep\nvalue = Mark\nuntouched x = x\n',
                          'data A = Keep\ndata B = Mark\nvalue = Mark\nuntouched x = x\n'],
    'scc': ['f x = g x\ng x = f x\nuntouched x = x\n',
            'f x = g x\ng x = x\nuntouched x = x\n',
            'f x = g x\ng x = f x\nuntouched x = x\n'],
    'scope': ['class Tag a where { tag :: a -> Int }\nf = tag True\nuntouched x = x\n',
              'class Tag a where { tag :: a -> Int }\ninstance Tag Bool where { tag x = 7 }\nf = tag True\nuntouched x = x\n',
              'class Tag a where { tag :: a -> Int }\nf = tag True\nuntouched x = x\n'],
    'scope-order': ['class Tag a where { tag :: a -> Int }\ninstance Tag Int where { tag x = x }\ninstance Tag Bool where { tag x = 7 }\nf = tag True\n',
                    'class Tag a where { tag :: a -> Int }\ninstance Tag Bool where { tag x = 7 }\ninstance Tag Int where { tag x = x }\nf = tag True\n'],
    'recursive-dictionary': ['class Tag a where { tag :: a -> Int }\ninstance Tag Int where { tag x = getName x }\ngetName :: Int -> Int\ngetName x = tag x\nuntouched x = x\n',
                         'class Tag a where { tag :: a -> Int }\ninstance Tag Int where { tag x = addInt (getName x) 1 }\ngetName :: Int -> Int\ngetName x = tag x\nuntouched x = x\n'],
    'recursive-prefix-body': [recursive_prefix(), recursive_prefix('addInt x 0')],
    'recursive-prefix-instance': [
        recursive_prefix(), recursive_prefix(extra='; instance Extra Bool where { extra x = x }')],
    'mutual-prefix': [recursive_prefix(mutual=True), recursive_prefix('addInt x 0', mutual=True)],
    'local-prefix': [recursive_prefix(local=True), recursive_prefix('addInt x 0', local=True)],
    'finish-receipts': [
        'f x = g x\ng x = f x\nh x = j x\nj x = h x\nuntouched x = x\n'],
    'signed-template-rebind': [
        'getName :: Int -> Int\ngetName x = x\nleft :: Int -> Int\nleft x = getName x\nright :: Int -> Int\nright x = getName x\n',
        'getName :: Int -> Int\ngetName x = x\nleft :: Int -> Int\nleft x = getName x\nrenamed :: Int -> Int\nrenamed x = getName x\n',
        'getName :: Bool -> Bool\ngetName x = x\nleft :: Bool -> Bool\nleft x = getName x\nrenamed :: Bool -> Bool\nrenamed x = getName x\n'],
    'template-rebind': [
        'getName :: forall a. a -> a\ngetName x = x\nleft x = getName x\nright x = getName x\n',
        'getName :: forall a. a -> a\ngetName x = x\nleft x = getName x\nrenamed x = getName x\n',
        'getName :: forall a. a -> a -> a\ngetName x y = x\nleft x = getName x\nrenamed x = getName x\n'],
}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('binary', type=Path, nargs='?')
    parser.add_argument('output', type=Path, nargs='?')
    parser.add_argument('--framework-list', action='store_true')
    parser.add_argument('--smoke', action='store_true')
    parser.add_argument('--case', choices=list(CASES), help='run a single named control')
    parser.add_argument('--resume', action='store_true', help='retain completed cases for the same binary and rerun incomplete cases in fresh directories')
    args = parser.parse_args()
    available = [name for name in CASES if (not args.smoke or name == 'body')
                 and (args.case is None or name == args.case)]
    if not available:
        parser.error('--smoke and --case must select at least one control')
    focused = select(PREFIX, available)
    selected = [focused] if focused is not None else available
    if args.framework_list:
        print(json.dumps([identity(PREFIX, name) for name in selected]))
        return
    if args.binary is None or args.output is None:
        parser.error('binary and output are required')
    binary, output = args.binary.resolve(strict=True), args.output.resolve()
    output.mkdir(parents=True, exist_ok=args.resume)
    builtin = output / 'builtin'
    inputs = verifier_inputs()
    binary_hash = sha(binary.read_bytes())
    record = json.loads((output / 'results.json').read_text()) if args.resume else {
        'binary_sha256': binary_hash, 'verifier_inputs': inputs, 'cases': [], 'complete': False}
    require_current_run(record, binary_hash, inputs)
    if args.resume:
        record.setdefault('resumptions', []).append(dict(script_sha256=sha(Path(__file__).read_bytes()),
            completed_cases=list(record.get('recovery', []))))
    record['selected_cases'] = selected
    def save():
        record['framework_cases'] = [name for name in record.get('recovery', []) if name in selected]
        temporary = output / 'results.json.new'
        temporary.write_text(json.dumps(record, indent=2) + '\n')
        temporary.replace(output / 'results.json')
    save()
    for name, versions in CASES.items():
        if name not in selected: continue
        if args.resume and name in record.get('recovery', []): continue
        folder = output / name
        if folder.exists():
            require(args.resume, f'{folder} already exists without --resume')
            previous = output / ('failed-' + name + '-' + str(len(list(output.glob('failed-' + name + '-*')))))
            folder.rename(previous)
            (previous / 'attempt-results.json').write_text(json.dumps(record,indent=2)+'\n')
            record['cases'] = [row for row in record['cases'] if row['case'] != name]
            record['template_stamp_rejected'] = [row for row in record.get('template_stamp_rejected', [])
                                                 if row['case'] != name]
            if name in ('template-rebind', 'signed-template-rebind'):
                record.get('template_rebinding', {}).pop(name, None)
                record.get('template_recovery', {}).pop(name, None)
        folder.mkdir()
        source = folder / 'App.hs'; cache = folder / 'cache'; specfile = folder / 'crate.spec'
        specfile.write_text(spec(source, cache, builtin))
        def compile(label, *, options=(), trailing=(), env=None, success=True):
            prefix = folder / label
            result = execute(binary, [*options, 'build', '--emit', 'checked', specfile, '-o', prefix, *trailing],
                             env=env, success=success)
            prefix.with_suffix('.stdout').write_bytes(result.stdout)
            prefix.with_suffix('.stderr').write_bytes(result.stderr)
            return prefix
        previous_prefix = None
        for version, body in enumerate(versions):
            source.write_text(source_text(body))
            inc = compile(f'{version}-incremental')
            report = json.loads(inc.with_suffix('.queries').read_text())
            current, nodes = graph(cache)
            receipts = check_receipts(inc, cache, nodes)
            if name in ('recursive-prefix-body', 'recursive-prefix-instance', 'mutual-prefix', 'local-prefix'):
                previous_prefix = check_prefix_edit(name, report, cache, previous_prefix)
            if name in ('template-rebind', 'signed-template-rebind'):
                template_hashes = [g['query_key'] for g in report['groups'] if g['id'] in receipts['template_groups']]
                require(len(template_hashes) == 2 and len(set(template_hashes)) == 1,
                        'distinct owners must share one canonical template payload')
                previous_templates = record.setdefault('template_rebinding', {}).setdefault(name, [])
                if previous_templates:
                    require((template_hashes[0] == previous_templates[-1]['raw_sha256']) == (version == 1),
                            'owner rename must retain template; dependency scheme edit must invalidate it')
                previous_templates.append(dict(version=version, raw_sha256=template_hashes[0],
                                               groups=receipts['template_groups']))
            if name == 'scope-order' and version == 1:
                require(receipts['rewritten'] > 0, 'expected a final evidence adapter')
            if name == 'recursive-dictionary':
                idx = cache_directory(cache) / 'generations' / (current + '.mlfqg')
                configuration = text(Generation(idx.read_bytes()).config)
                require(unpack(configuration)[-1] == 'source',
                        'pure dictionary recursion should retain the source plan')
            before = {str(p.relative_to(cache)): (sha(p.read_bytes()), p.stat().st_mtime_ns)
                      for p in cache.rglob('*') if p.is_file() and p.name != '.lock'}
            warm = compile(f'{version}-warm')
            warm_report = json.loads(warm.with_suffix('.queries').read_text())
            expected_warm = dict(report, inferred_groups=0, reused_groups=len(report['groups']),
                                 groups=[dict(g, cached=True) for g in report['groups']])
            require(warm_report == expected_warm, f'{name}/{version}: expected full warm reuse')
            check_outputs(inc, warm)
            after = {str(p.relative_to(cache)): (sha(p.read_bytes()), p.stat().st_mtime_ns)
                     for p in cache.rglob('*') if p.is_file() and p.name != '.lock'}
            require(before == after, f'{name}/{version}: unchanged generation was rewritten')
            ich = ['-Zincremental-verify-ich']
            if version == 0:
                strict = compile(f'{version}-ich', options=ich)
            else:
                strict = compile(f'{version}-ich', trailing=ich)
            strict_report = json.loads(strict.with_suffix('.queries').read_text())
            require(strict_report == expected_warm, f'{name}/{version}: ICH changed warm reuse')
            audit = compile(f'{version}-audit', env={'MLF_QUERY_SEMANTIC_AUDIT': '1'})
            check_outputs(inc, strict)
            check_outputs(inc, audit)
            require(json.loads(audit.with_suffix('.queries').read_text())['inferred_groups'] == 0,
                    f'{audit}: semantic audit missed cached groups')
            cache.rename(folder / f'{version}-retained-cache')
            clean = compile(f'{version}-clean')
            check_outputs(inc, clean)
            clean_report = json.loads(clean.with_suffix('.queries').read_text())
            require(clean_report['reused_groups'] == 0, f'{clean}: clean build reused cached groups')
            check_query_keys(report, clean_report)
            # No query cache can be consulted by a formal-object load/link.
            cache.rename(folder / f'{version}-clean-cache')
            linked = execute(binary, ['--link-crate', inc.with_suffix('.mlfci')])
            require(linked.stdout, 'empty linked program')
            audited_link = execute(binary, ['--link-crate', inc.with_suffix('.mlfci')], env={'MLF_QUERY_SEMANTIC_AUDIT': '1'})
            require(linked.stdout == audited_link.stdout, f'{inc}: semantic audit changed linked output')
            if receipts['template_groups']:
                forged_pair = wrong_template_stamp(outputs(inc), receipts['template_groups'][0])
                invalid = folder / f'{version}-wrong-template-stamp'
                for extension, payload in zip(OUTPUT_SUFFIXES, forged_pair):
                    invalid.with_suffix(extension).write_bytes(payload)
                for label, env in [('normal', {}), ('audit', {'MLF_QUERY_SEMANTIC_AUDIT': '1'})]:
                    rejected = execute(binary, ['--link-crate', invalid.with_suffix('.mlfci')], env=env, success=False)
                    invalid.with_name(invalid.name + '-' + label).with_suffix('.stderr').write_bytes(rejected.stderr)
                    require(b'open crate fragment fingerprint mismatch' in rejected.stderr,
                            'wrong template stamp did not reach actual content validation')
                record.setdefault('template_stamp_rejected', []).append(dict(case=name, version=version))
            shutil.rmtree(folder / f'{version}-clean-cache')
            (folder / f'{version}-retained-cache').rename(cache)
            if name in ('template-rebind', 'signed-template-rebind') and version == 0:
                target = next(g for g in report['groups'] if g['id'] in receipts['template_groups'])
                target_key = frame(['InferScc', frame(sorted(target['members']))])
                modes = ['owner', 'member', 'source-key', 'scheme-key']
                if name == 'signed-template-rebind': modes.append('signature-key')
                for mode in modes:
                    forged = forge_template_generation(cache, current, target_key, mode)
                    require(graph(cache)[0] == forged, 'template attack must retain valid checksums and graph closure')
                    repaired = compile('repair-template-' + mode)
                    require(graph(cache)[0] == current and outputs(repaired) == outputs(inc),
                            'template source admission did not restore original commitment')
                    require(json.loads(repaired.with_suffix('.queries').read_text())['inferred_groups'] == 1,
                            'template corruption should re-infer exactly its declaration')
                    check_receipts(repaired, cache, graph(cache)[1])
                record.setdefault('template_recovery', {})[name] = modes
            row = dict(case=name, version=version, inferred=report['inferred_groups'], reused=report['reused_groups'],
                       nodes=len(nodes), kinds=sorted({unpack(k)[0] for k in nodes}), generation=current,
                       artifact_sha256=[sha(x) for x in outputs(inc)])
            if name == 'body' and version == 1:
                require(report['inferred_groups'] == 1, 'body edit should reuse same-contract callers')
            record['cases'].append(row); save(); print('PASS', name, version, row['inferred'], row['reused'], flush=True)
        # A corrupt/missing result is repaired; final output remains exact.
        # Multiple owners can share one content address. The first miss queues
        # checked bytes in the current session, so later owners can reuse them
        # before publication instead of independently re-inferring the payload.
        current, nodes = graph(cache)
        raw_payloads = [n['payload'] for k, n in nodes.items() if unpack(k)[0] == 'InferScc']
        payload = max(raw_payloads, key=raw_payloads.count) if name in ('template-rebind', 'signed-template-rebind') else raw_payloads[0]
        affected = raw_payloads.count(payload)
        if name in ('template-rebind', 'signed-template-rebind'):
            require(affected == 2, 'shared-template corruption must target both actual owners')
        damaged = cache_directory(cache) / 'results' / (payload + '.mlfqr')
        original_payload = damaged.read_bytes()
        damaged.write_bytes(b'corrupt checked record')
        repaired = compile('repaired')
        check_payload_recovery(json.loads(repaired.with_suffix('.queries').read_text()), report, payload)
        require(outputs(repaired) == outputs(inc), 'corrupt payload repair changed formal outputs')
        require(graph(cache) == (current, nodes) and damaged.read_bytes() == original_payload,
                'corrupt payload repair did not restore the original graph and checked bytes')
        check_receipts(repaired, cache, nodes)
        damaged.unlink()
        missing = compile('missing')
        check_payload_recovery(json.loads(missing.with_suffix('.queries').read_text()), report, payload)
        require(outputs(missing) == outputs(inc), 'missing payload repair changed formal outputs')
        require(graph(cache) == (current, nodes) and damaged.read_bytes() == original_payload,
                'missing payload repair did not restore the original graph and checked bytes')
        check_receipts(missing, cache, nodes)
        if name in ('template-rebind', 'signed-template-rebind'):
            record.setdefault('shared_template_payload_recovery', {})[name] = dict(
                owners=affected, inferred_per_repair=1, reused_owners=affected - 1,
                corrupt=True, missing=True)
        # Failed source/output/publication cannot advance the generation pointer.
        pointer = cache_directory(cache) / 'CURRENT'; old = pointer.read_bytes()
        source.write_text(source_text(versions[-1] + '\ninvalid = missingDefinition\n'))
        compile('source-failure', success=False)
        require(pointer.read_bytes() == old, 'source failure advanced CURRENT')
        # Enough distinct new results to cross the bounded rename batch. A
        # partly moved publication must leave the old graph fully readable.
        added = ''.join(f'\nnewValue{i} x = addInt x {i}\n' for i in range(96)) if name == 'body' else '\nnewValue x = x\n'
        source.write_text(source_text(versions[-1] + added))
        (folder / 'output-failure.mlfco').mkdir()
        compile('output-failure', success=False)
        require('directory' in (folder / 'output-failure.stderr').read_text(),
                'failure did not reach formal output')
        require(pointer.read_bytes() == old, 'output failure advanced CURRENT')
        staged_before_move = None
        for point in ('before-results', 'after-result-staging', 'after-result-batch', 'before-index', 'before-current'):
            compile('failed-' + point, env={'MLF_QUERY_FAILPOINT': point}, success=False)
            require('query publication interrupted' in (folder / ('failed-' + point + '.stderr')).read_text(),
                    'failure did not reach publication')
            require(pointer.read_bytes() == old, f'{point}: interrupted publication advanced CURRENT')
            graph(cache)
            staged = set((cache_directory(cache) / 'staging').glob('*.mlfqr'))
            if point == 'after-result-staging':
                require(staged, 'failpoint did not reach staged results')
                staged_before_move = staged
            if point == 'after-result-batch' and name == 'body':
                require(staged < staged_before_move and staged,
                        'expected a partially moved multi-batch publication')
                record['partial_batch_preserves_previous_generation'] = True
        source.write_text(source_text(versions[-1]))
        resumed = compile('resumed')
        require(json.loads(resumed.with_suffix('.queries').read_text())['inferred_groups'] == 0,
                f'{resumed}: lost reuse after publication failure')
        check_outputs(inc, resumed)
        objectfile = resumed.with_suffix('.mlfco'); saved = objectfile.read_bytes()
        objectfile.write_bytes(saved[:-1] + bytes([saved[-1] ^ 1]))
        execute(binary, ['--link-crate', resumed.with_suffix('.mlfci')], success=False)
        objectfile.write_bytes(saved)
        # Broken, checksum-correct references reject the whole generation.
        valid_generation, _ = graph(cache)
        index = cache_directory(cache) / 'generations' / (valid_generation + '.mlfqg')
        wire = Generation(index.read_bytes())
        bad_bytes = dangling_generation(wire)
        try:
            Generation(bad_bytes, configuration=text(wire.config))
        except Invalid as error:
            require(str(error) == 'dangling query read', 'dangling fixture exact semantic rejection')
        else:
            raise Invalid('dangling fixture was admitted')
        bad_hash = sha(bad_bytes)
        (index.parent / (bad_hash + '.mlfqg')).write_bytes(bad_bytes)
        pointer.write_bytes(tree_document([('text',bad_hash)],schema=6))
        rebuilt = compile('dangling-generation')
        require(json.loads(rebuilt.with_suffix('.queries').read_text())['reused_groups'] == 0,
                f'{rebuilt}: reused groups from a dangling generation')
        check_outputs(inc, rebuilt)
        graph(cache)
        if name == 'body':
            # A valid old-format generation and its pointer must still miss.
            old_generation = tree_document([
                n(411, s('MLF-CRATE-QUERY-GRAPH-1'), wire.config, l(*wire.rows))
            ], schema=6)
            old_hash = sha(old_generation)
            old_index = index.parent / (old_hash + '.mlfqg')
            old_index.write_bytes(old_generation)
            pointer.write_bytes(tree_document([s(old_hash)], schema=6))
            replacement = compile('old-index-rebuild')
            old_report = json.loads(replacement.with_suffix('.queries').read_text())
            require(old_report['reused_groups'] == 0 and old_report['inferred_groups'] == len(old_report['groups']),
                    'old-format generation must miss every group')
            check_outputs(inc, replacement)
            require(graph(cache)[0] != old_hash, 'old-format generation remained active')
            require(old_index.read_bytes() == old_generation, 'old-format generation was overwritten')
            warm = compile('old-index-rebuilt-warm')
            warm_report = json.loads(warm.with_suffix('.queries').read_text())
            require(warm_report['inferred_groups'] == 0 and warm_report['reused_groups'] == len(warm_report['groups']),
                    'rebuilt generation did not give full warm reuse')
            check_outputs(replacement, warm)
            record['old_index_rejected_rebuilt_and_reused'] = True

            # Deliberately forge a *trusted* receipt with a valid byte SHA and
            # graph closure. This is an audit-policy test, not corruption: the
            # normal reader/ICH must not silently become a second typechecker.
            generation, nodes = graph(cache)
            index = cache_directory(cache) / 'generations' / (generation + '.mlfqg')
            wire = Generation(index.read_bytes())
            def replace_literal(value, changed):
                if value[0] != 'node': return value
                if value[1] == 77 and not changed[0]:
                    changed[0] = True
                    return ('node',79,(('node',7,()),))
                return ('node',value[1],tuple(replace_literal(v,changed) for v in value[2]))
            for key, entry in nodes.items():
                if unpack(key)[0] != 'InferScc': continue
                path = cache_directory(cache) / 'results' / (entry['payload']+'.mlfqr')
                changed = [False]
                forged = replace_literal(read(path, 6), changed)
                if changed[0]: break
            require(changed[0], 'no literal found for semantic audit fixture')
            raw = tree_document([forged],schema=6); forged_hash = sha(raw)
            (path.parent/(forged_hash+'.mlfqr')).write_bytes(raw)
            encoded = repin_generation(wire, key, forged_hash)
            checked = Generation(encoded, configuration=text(wire.config))
            require(checked.nodes == replace_result(wire.nodes, key, forged_hash),
                    'trusted fixture changed logical graph')
            forged_generation = sha(encoded)
            (index.parent/(forged_generation+'.mlfqg')).write_bytes(encoded)
            pointer.write_bytes(tree_document([('text',forged_generation)],schema=6))
            graph(cache)
            trusted = compile('trusted-receipt', options=['-Zincremental-verify-ich'])
            require(json.loads(trusted.with_suffix('.queries').read_text())['inferred_groups'] == 0,
                    'ordinary build did not reuse the repinned result')
            execute(binary, ['--link-crate',trusted.with_suffix('.mlfci')], success=False)
            audited = compile('semantic-audit-repair', env={'MLF_QUERY_SEMANTIC_AUDIT':'1'})
            require(json.loads(audited.with_suffix('.queries').read_text())['inferred_groups'] == 1,
                    'semantic audit should re-infer exactly one group')
            check_outputs(inc, audited)
            record['receipt_ich_semantic_audit_separated'] = True
        # Shared small results are reconstructed from current checked metadata;
        # stable evidence can be recomputed without invalidating raw inference.
        _, nodes = graph(cache)
        damaged_kinds = []
        for kind in ('Binding', 'Datatype', 'Evidence', 'FinishScc'):
            matches = [n['payload'] for k,n in nodes.items() if unpack(k)[0] == kind and n['payload']]
            if not matches: continue
            (cache_directory(cache) / 'results' / (matches[0] + '.mlfqr')).unlink()
            repaired = compile('repair-shared-' + kind)
            check_outputs(inc, repaired)
            require(json.loads(repaired.with_suffix('.queries').read_text())['inferred_groups'] == 0,
                    f'{repaired}: unexpected inference during repair')
            graph(cache); damaged_kinds.append(kind)
        record.setdefault('shared_repair', {})[name] = damaged_kinds
        if name == 'finish-receipts':
            generation, nodes = graph(cache)
            require(sum(unpack(k)[0] == 'FinishScc' for k in nodes) >= 2,
                    'multi-member fixture must retain two finish receipts')
            target = next(n for k,n in nodes.items() if unpack(k)[0] == 'FinishScc')
            require(target['payload'] is None, 'rebuilt finish receipt must not require a result file')
            modes = ('swapped', 'stale', 'reordered', 'payload-row-range', 'finish-as-raw', 'previous-format')
            for mode in modes:
                forged = forge_generation(cache, generation, mode)
                if mode != 'payload-row-range':
                    require(graph(cache)[0] == forged,
                            f'{mode}: invalid forged generation or dependency closure')
                repaired = compile('repair-finish-' + mode)
                require(graph(cache)[0] == generation, f'{mode}: did not restore finish generation')
                check_outputs(inc, repaired)
                report = json.loads(repaired.with_suffix('.queries').read_text())
                expected = len(report['groups']) if mode in ('payload-row-range', 'previous-format') else int(mode == 'finish-as-raw')
                require(report['inferred_groups'] == expected,
                        f'{mode}: expected {expected} inferred groups after repair')
            record['finish_receipt_recovery'] = ['reconstructed', *modes]
        if name == 'body':
            generation, nodes = graph(cache)
            for mode in ('swapped-result', 'reordered', 'missing-prepared'):
                forged = forge_direct_binding_generation(cache, generation, mode)
                require(graph(cache)[0] == forged, 'direct-binding attack closure')
                repaired = compile('repair-direct-binding-' + mode)
                require(graph(cache)[0] == generation and outputs(repaired) == outputs(inc),
                        'direct-binding reconstruction did not restore current graph/output')
                require(json.loads(repaired.with_suffix('.queries').read_text())['inferred_groups'] == 0,
                        'unused direct-binding attack must preserve raw reuse')
            record['direct_binding_recovery'] = ['swapped-result', 'reordered', 'missing-prepared']
            cache.rename(folder / 'before-concurrent-writers')
            with ThreadPoolExecutor(max_workers=2) as pool:
                writes = list(pool.map(compile, ['writer-a', 'writer-b']))
            reports = [json.loads(p.with_suffix('.queries').read_text()) for p in writes]
            counts = sorted((r['inferred_groups'], r['reused_groups']) for r in reports)
            require(counts == [(0, 3), (3, 0)], 'expected one cold writer and one warm writer')
            for writer in writes:
                check_outputs(inc, writer)
            graph(cache); record['serialized_writers'] = True
        record.setdefault('recovery', []).append(name); save()
    require(set(selected).issubset(record['recovery']), 'selected control did not finish')
    record['complete'] = True; save()
    print('PASS query graph acceptance', flush=True)

if __name__ == '__main__': main()
