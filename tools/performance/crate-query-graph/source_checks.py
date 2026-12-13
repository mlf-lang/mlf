#!/usr/bin/env python3
"""Build the source controls with an already qualified producer's exact flags."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import subprocess
import sys

ROOT = Path(__file__).resolve().parents[3]
sys.path.insert(0, str(ROOT / 'tools/testing'))
from receipt_selection import identity, select

PREFIX = 'source-query-api/'
BASE_LABELS = (
    'graph read order, red/green propagation, compiler/builtin namespace, and cycle handling',
    'source query raw reuse, evidence, protection, independent old contracts/bodies, and runtime oracle',
    *(f'source change {label} {version}' for label, count in (
        ('body', 2), ('type', 2), ('protection', 2), ('datatype', 2),
        ('scc', 3), ('scope', 3), ('scope-order', 2)) for version in range(count)),
    'actual copied-definition fallback, legacy parity, runtime result, and warm graph reuse',
    'actual Session same-process failure/retry, lock release, whole-crate publication and retained generation',
)
FORMAL_LABEL = 'cross-executable formal loading and prepared open-object literal compatibility'


def sha(path):
    return hashlib.sha256(Path(path).read_bytes()).hexdigest()


def snapshot_objects(old_objects):
    root = Path(old_objects).resolve(strict=True)
    entries = {}
    for path in sorted(root.rglob('*')):
        if path.is_symlink():
            raise ValueError('unexpected symlink in producer objects: ' + str(path))
        if path.is_file():
            entries[path.relative_to(root).as_posix()] = sha(path)
    return entries


def authenticate_producer_objects(old_objects, object_inputs):
    """Verify the producer's read-only object/interface directory in place."""
    if not isinstance(object_inputs, dict) or not object_inputs:
        raise ValueError('producer omitted object/interface inventory')
    root = Path(old_objects).resolve(strict=True)
    snapshot = snapshot_objects(root)
    ignored = {'objects/Main.o', 'objects/Main.hi'}
    actual_keys = {'objects/' + rel for rel in snapshot} - ignored
    expected_keys = set(object_inputs) - ignored
    if actual_keys != expected_keys:
        raise ValueError('producer object/interface path set differs from receipt')
    link_objects = []
    for rel, digest in snapshot.items():
        if rel in ('Main.o', 'Main.hi'):
            continue
        if digest != object_inputs['objects/' + rel]:
            raise ValueError('producer object changed: ' + str(root / rel))
        if rel.endswith('.o'):
            link_objects.append(root / rel)
    if not link_objects:
        raise ValueError('producer has no authenticated linkable objects')
    return link_objects, snapshot


def build_fixture_commands(emlf_command, fixture, out, link_objects):
    """Compile only SourceChecks.hs into out/objects and link read-only producer objects."""
    if not emlf_command:
        raise ValueError('empty emlf command in producer receipt')
    ghc = emlf_command[0]
    old_objects = None
    base_flags = []
    link_flags = []
    c_objects = []
    saw_main = False
    i = 1
    while i < len(emlf_command):
        arg = emlf_command[i]
        if arg == '--make' or arg.startswith('-j'):
            i += 1
        elif arg in ('-odir', '-hidir', '-o'):
            if i + 1 >= len(emlf_command):
                raise ValueError('missing value for flag: ' + arg)
            if arg == '-odir':
                old_objects = emlf_command[i + 1]
            i += 2
        elif arg == '-i' or arg.startswith('-i'):
            i += 1
        elif arg.endswith('/host/ghc/app/emlf/Main.hs'):
            saw_main = True
            i += 1
        elif arg.endswith('.o'):
            c_objects.append(arg)
            i += 1
        elif arg.startswith(('-rtsopts', '-with-rtsopts', '-optl')):
            link_flags.append(arg)
            i += 1
        elif arg in ('-package', '-package-env'):
            if i + 1 >= len(emlf_command):
                raise ValueError('missing value for flag: ' + arg)
            base_flags.extend([arg, emlf_command[i + 1]])
            i += 2
        else:
            base_flags.append(arg)
            i += 1
    if not old_objects or not saw_main:
        raise ValueError('unexpected emlf build command layout')
    objects = out / 'objects'
    fixture_obj = objects / 'SourceChecks.o'
    fixture_hi = objects / 'SourceChecks.hi'
    binary = out / 'source-checks'
    compile_command = [
        ghc, '-c', *base_flags, '-i', '-i' + old_objects,
        '-o', str(fixture_obj), '-ohi', str(fixture_hi), str(fixture),
    ]
    link_command = [
        ghc, *base_flags, *link_flags,
        str(fixture_obj), *[str(p) for p in link_objects], *c_objects,
        '-o', str(binary),
    ]
    return old_objects, compile_command, link_command


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('receipt', type=Path, nargs='?')
    parser.add_argument('output', type=Path, nargs='?')
    parser.add_argument('--framework-list', action='store_true')
    parser.add_argument('--interface', type=Path, help='CLI-produced object to load in this different executable')
    parser.add_argument('--resume-build', action='store_true',
                        help='reuse failed control-build objects; archive logs and start fresh test caches')
    args = parser.parse_args()
    available = [*BASE_LABELS, *([FORMAL_LABEL] if args.interface else [])]
    focused = select(PREFIX, available)
    selected = [focused] if focused is not None else available
    if args.framework_list:
        print(json.dumps([identity(PREFIX, label) for label in selected]))
        return
    if args.receipt is None or args.output is None:
        parser.error('receipt and output are required')
    producer = json.loads(args.receipt.read_text())
    if not producer['complete'] or producer['optimization'] != '2':
        parser.error('a complete -O2 producer is required')
    out = args.output.resolve()
    out.mkdir(parents=True, exist_ok=args.resume_build)
    receipt = out / 'receipt.json'
    if args.resume_build:
        if receipt.exists() and json.loads(receipt.read_text())['complete']:
            parser.error('do not overwrite completed controls')
        attempts = out / ('failed-attempt-' + str(len(list(out.glob('failed-attempt-*')))))
        attempts.mkdir()
        for name in ('build.log', 'checks.log', 'cache', 'receipt.json'):
            if (out / name).exists():
                (out / name).rename(attempts / name)
    for entry in producer['shared_inputs'].values():
        if sha(entry['path']) != entry['sha256']:
            raise ValueError('producer input changed: ' + entry['path'])
    emlf_command = next(c['argv'] for c in producer['commands'] if '-o' in c['argv'] and
                        c['argv'][c['argv'].index('-o') + 1].endswith('/bin/emlf')).copy()
    fixture = ROOT / 'tools/performance/crate-query-graph/SourceChecks.hs'
    objects = out / 'objects'
    objects.mkdir(exist_ok=args.resume_build)
    old_objects = emlf_command[emlf_command.index('-odir') + 1]
    link_objects, objects_before = authenticate_producer_objects(old_objects, producer.get('object_inputs'))
    _, compile_command, link_command = build_fixture_commands(emlf_command, fixture, out, link_objects)
    record = dict(complete=False, selected_cases=selected, command=link_command,
                  compile_command=compile_command, link_command=link_command,
                  producer_objects_readonly_verified=False,
                  producer_receipt_sha256=sha(args.receipt), fixture_sha256=sha(fixture),
                  selector_sha256=sha(ROOT / 'tools/testing/receipt_selection.py'))
    log_path = out / 'checks.log'
    try:
        with (out / 'build.log').open('w') as log:
            subprocess.run(compile_command, cwd=ROOT, stdout=log, stderr=subprocess.STDOUT, check=True)
            subprocess.run(link_command, cwd=ROOT, stdout=log, stderr=subprocess.STDOUT, check=True)
        if snapshot_objects(old_objects) != objects_before:
            raise ValueError('producer objects modified during build')
        record['producer_objects_readonly_verified'] = True
        record['binary_sha256'] = sha(out / 'source-checks')
        with log_path.open('w') as log:
            subprocess.run([out / 'source-checks', out / 'cache', *([args.interface.resolve()] if args.interface else [])],
                           env=dict(os.environ, MLF_SOURCE_QUERY_LABEL=focused or ''), cwd=ROOT,
                           stdout=log, stderr=subprocess.STDOUT, check=True, timeout=300)
        actual = [line.removeprefix('PASS ') for line in log_path.read_text().splitlines() if line.startswith('PASS ')]
        if actual != selected:
            raise ValueError('completed source checks differ from selected inventory')
        record['complete'] = True
    finally:
        if log_path.is_file():
            record['checks_log_sha256'] = sha(log_path)
        temporary = receipt.with_suffix('.json.new')
        temporary.write_text(json.dumps(record, indent=2) + '\n')
        temporary.replace(receipt)
    print(log_path.read_text(), end='')


if __name__ == '__main__':
    main()
