"""Current C4 file control runs and native public-reader evidence."""
from pathlib import Path
import gzip
import hashlib
import json
import os
import re

import open_file_comparison as Comparison
from file_cases import FIXTURE, load_cases, pack

HERE = Path(__file__).resolve().parent
SUFFIXES = ('.mlfci', '.mlfco')


def raw_files(prefix):
    return {suffix: Path(str(prefix) + suffix).read_bytes() for suffix in SUFFIXES}


def same_group_ownership(crate, expected, actual):
    """Compare full ordered memberships while validating each format's owner."""
    if len(expected) != len(actual):
        return False
    seen = set()
    for closed, opened in zip(expected, actual):
        members = closed['members']
        if not members or members != opened['members'] or len(set(members)) != len(members):
            return False
        # One current owner per complete member set; preserve the original order.
        owner = tuple(sorted(members))
        if not Comparison.match_group_identity(crate, closed['id'], opened['id'], members) or owner in seen:
            return False
        seen.add(owner)
    return True


def unpack(source):
    result = []
    while source:
        colon = source.find(':')
        if colon < 1 or not source[:colon].isdigit():
            raise ValueError('malformed retained crate spec')
        count = int(source[:colon])
        start = colon + 1
        if len(source) - start < count:
            raise ValueError('truncated retained crate spec')
        result.append(source[start:start + count])
        source = source[start + count:]
    return result


def verify_producer_objects(H, producer, auth):
    actual = {str(Path(path).relative_to(producer)): digest
              for path, digest in H.file_pins(producer / 'objects').items()}
    H.require(actual == auth['object_inputs'],
              'complete retained producer object inventory matches its receipt')
    return actual


def verify_c_support(H, output, source, producer, auth, folder, inputs, record, save, limits):
    """Reproduce the two support objects; old receipts do not pin their bytes."""
    checks = record.setdefault('reproducible_c_support', {})
    key = str(producer)
    if key in checks:
        H.require(checks[key]['complete'] and checks[key]['source'] == str(source),
                  'same previously verified C-support producer/source')
        H.check_pins(checks[key]['pins'])
        return
    result = {'complete': False, 'source': str(source), 'pins': {}, 'objects': [],
              'scope': 'Reproducible C-object verification, not receipt-hash authentication.'}
    checks[key] = result
    save()
    support = folder / 'support-verification'
    support.mkdir()
    for name, relative in [('host', 'host/ghc/cbits/host.c'),
                           ('supervisor', 'runtime/mlf_process_supervisor.c')]:
        original = producer / (name + '.o')
        expected = [auth['cc']['path'], '-O2', '-std=c11', '-I' + str(source / 'runtime'),
                    '-c', str(source / relative), '-o', str(original)]
        commands = [row for row in auth['commands']
                    if Path(row['log']).name == 'c-' + name + '.log']
        H.require(len(commands) == 1 and commands[0]['exit_code'] == 0 and
                  commands[0]['cwd'] == str(source) and commands[0]['argv'] == expected,
                  'one exact successful authenticated C compilation')
        command = commands[0]
        H.require(H.sha(command['log']) == command['log_sha256'],
                  'original C compilation log unchanged')
        inputs[str(Path(command['log']))] = command['log_sha256']
        original = H.regular(original)
        old_bytes = original.read_bytes()
        rebuilt = support / (name + '.o')
        argv = list(expected)
        argv[-1] = str(rebuilt)
        H.require(argv[:-1] == command['argv'][:-1], 'only the C output operand changes')
        log = support / ('compile-' + name)
        try:
            H.Runner(output, limits).run(argv, source, log)
        finally:
            if (log / 'command.json').exists():
                result['objects'].append(H.load(log / 'command.json'))
                save()
        H.require(rebuilt.read_bytes() == old_bytes == original.read_bytes(),
                  'entire reproduced C object equals unchanged retained object')
        for path in [original, rebuilt]:
            digest = H.sha(path)
            inputs[str(path)] = digest
            result['pins'][str(path)] = digest
        save()
    result['complete'] = True
    save()


def verify_compiled_controls(H, so, se, folder):
    compiled = re.findall(
        r'^\[\s*\d+ of\s*\d+\]\s+Compiling\s+(\S+)\s+\(\s*([^,\n]+),',
        (so + se).decode(), re.M)
    actual = [(name, str(Path(path.strip()).resolve())) for name, path in compiled]
    expected = {'FileControls': str((folder / 'FileControls.hs').resolve()),
                'Main': str((folder / 'Main.hs').resolve())}
    H.require(len(actual) == len(expected) and dict(actual) == expected,
              'exact FileControls/Main compilation origins only; no production recompilation')


def dependency_snapshots(H, views, count):
    paths = sorted(views.glob('dependency-*.mlfci'))
    H.require({path.name for path in paths} ==
              {'dependency-' + str(i) + '.mlfci' for i in range(count)},
              'exact complete dependency snapshots')
    return [path.read_bytes() for path in paths]


def native_negative_controls(H, output, folder, viewer, source, oracle, open_files,
                             run, record, save):
    results = []
    record['native_negative_controls'] = results
    cases = Comparison.make_current_negatives(open_files)
    H.require([case['name'] for case in cases] ==
              ['receipt-sha-recomputed', 'used-inventory-sha-recomputed', 'object-sha-disagrees'],
              'all three current native boundary controls')
    for case in cases:
        destination = folder / ('negative-' + case['name'])
        destination.mkdir()
        prefix = destination / 'unit'
        H.require(set(case['files']) == set(SUFFIXES), 'negative checked pair')
        for suffix, raw in case['files'].items():
            Path(str(prefix) + suffix).write_bytes(raw)
        views = destination / 'views'
        views.mkdir()
        row = {'name': case['name'], 'complete': False,
               'expected_helper_exit': case['expected_helper_exit'],
               'input_sha256': {suffix: H.sha(str(prefix) + suffix) for suffix in SUFFIXES}}
        results.append(row)
        save()
        so, se = run(str(destination.relative_to(output)) + '/command',
                     [viewer, prefix, views], source, expected_exit=case['expected_helper_exit'])
        H.require(raw_files(prefix) == case['files'], 'negative inputs remained byte-for-byte unchanged')
        row.update(stdout=so.decode(), stderr=se.decode(),
                   outputs={p.name: H.sha(p) for p in sorted(views.iterdir()) if p.is_file()})
        save()
        if case['expected_helper_exit'] != 0:
            H.require(case['required_error_fragment'].encode() in se,
                      'native failure is the intended admission/audit rejection')
        else:
            match = re.fullmatch(rb'PASS C4 public views ([0-9]+) ([0-9]+)\n', so)
            H.require(match is not None and se == b'', 'used-inventory native audit completed')
            audited = raw_files(views / 'audited-open')
            H.require(audited == open_files and audited != case['files'],
                      'returned audit reconstructs the complete original checked pair')
            try:
                Comparison.compare_frozen_file(oracle, case['files'],
                    dependency_snapshots(H, views, int(match[2])), audited,
                    (views / 'session.xt-v1.bin').read_bytes(), linked_format='xt-v1')
            except Comparison.ComparisonError as error:
                H.require('used-name inventory' in str(error),
                          'independent used-name rejection is the intended failure')
                row['comparison_rejection'] = str(error)
            else:
                H.require(False, 'corrupt used-name inventory passed the independent comparator')
        row['complete'] = True
        save()
    H.require(len(results) == 3 and all(row['complete'] for row in results),
              'all native corrupted-artifact controls completed')


def build_views(H, output, source, producer, auth, inputs, limits, run):
    folder = output / 'session'
    objects = folder / 'objects'
    helper = HERE / 'C4ArtifactViews.hs'
    inputs[str(helper)] = H.sha(helper)
    immutable = {path: digest for path, digest in H.file_pins(objects).items()
                 if Path(path).name not in ('Main.o', 'Main.hi')}
    flags = []
    for token in auth['flags']:
        flags.append(str(objects) if token == str(producer / 'objects') else token)
        if token == '-i':
            flags.append('-i' + str(HERE))
    binary = folder / 'artifact-views'
    so, se = run('session/build-artifact-views',
                 [auth['ghc']['path'], '--make', '-j1', *flags, helper,
                  producer / 'host.o', producer / 'supervisor.o', '-o', binary],
                 source)
    compiled = re.findall(
        r'^\[\s*\d+ of\s*\d+\]\s+Compiling\s+(\S+)\s+\(\s*([^,\n]+),',
        (so + se).decode(), re.M)
    H.require([(name, str(Path(path.strip()).resolve())) for name, path in compiled] ==
              [('Main', str(helper.resolve()))],
              'only the test helper compiled; no production recompilation')
    H.check_pins(immutable)
    inputs[str(binary)] = H.sha(binary)
    return binary, immutable


FROZEN = HERE / 'fixtures/c4-file-semantics.json.gz'
FROZEN_REVISION = 'd9b7b26e84f5a115b787e3f9c9509c178a47cfd2'
FROZEN_SHA256 = 'd6512d4124bd0cfe00bf23ac78e4740ad955da21a1489dcd0d27e6df26447b14'


def frozen_cases(authored):
    limit = 8 * 1024 * 1024
    with FROZEN.open('rb') as stream:
        if hashlib.sha256(stream.read(limit + 1)).hexdigest() != FROZEN_SHA256:
            raise ValueError('unexpected C4 semantic reference digest')
        stream.seek(0)
        with gzip.GzipFile(fileobj=stream) as payload:
            raw = payload.read(limit + 1)
    if len(raw) > limit:
        raise ValueError('frozen C4 oracle exceeds its fixed decompressed size bound')
    frozen = json.loads(raw)
    authored_key = hashlib.sha256(json.dumps(authored, sort_keys=True, ensure_ascii=True,
        separators=(',', ':')).encode('ascii')).hexdigest()
    if (frozen['format'] != 1 or frozen['revision'] != FROZEN_REVISION or
            frozen['capture']['authored_case_payload_sha256'] != authored_key or
            list(frozen['cases']) != [case['name'] for case in authored]):
        raise ValueError('frozen file oracle does not cover the exact authored source inventory')
    return frozen['cases']


def run_session_files(H, output, record, inputs, binary, producer, source,
                      auth, builtin, save, limits, *, selected=None):
    output = output.resolve()
    authored = load_cases()
    oracles = frozen_cases(authored)
    cases = [case for case in authored if selected is None or case['name'] == selected]
    H.require(cases, 'at least one authored case selected')
    reader_inputs = [Comparison.READER_DIRECTORY / name for name in
                     ('artifact_binary_reference.py', 'artifact_binary_typed.py', 'artifact_structure_contract.json')]
    for path in [*reader_inputs, Path(__file__), HERE / 'open_file_comparison.py', HERE / 'c4_typed.py',
                 HERE / 'file_cases.py', FIXTURE, FROZEN]:
        inputs[str(path)] = H.sha(path)
    rows = {'complete': False, 'scope': 'independent frozen semantics and diagnostics; '
            'exact current fresh/fresh, cold/warm and audit bytes',
            'frozen_reference_revision': FROZEN_REVISION, 'frozen_reference_sha256': inputs[str(FROZEN)],
            'file_cases': [], 'commands': []}
    record['routes']['session'] = rows
    rows['linked_view'] = 'xt-v1'
    rows['independent_dependency_schema'] = {
        'source_sha256': inputs[str(Comparison.READER_DIRECTORY / 'artifact_binary_typed.py')],
        'active_route': 'current_dependency_decoded',
        'fixed_primitive_abi': 'mlf-primitive-158-v14',
        'scope': 'dependency interfaces only; exact bidirectional Prelude identities 132..157, per-container uniqueness; own/linked reader remains 0..131',
        'primitive_identities': {str(code): list(identity) for code, identity in
                                 Comparison.CURRENT_DEPENDENCY_PRIMITIVES.items()}}
    save()

    def run(label, argv, cwd, expected_exit=0):
        log = output / label
        try:
            H.Runner(output, limits).run(argv, cwd, log, expected_exit=expected_exit)
        finally:
            if (log / 'command.json').exists():
                rows['commands'].append(H.load(log / 'command.json'))
                save()
        return (log / 'stdout').read_bytes(), (log / 'stderr').read_bytes()

    viewer, immutable = build_views(H, output, source, producer, auth, inputs, limits, run)
    comparison_root = output / 'compare-session'
    comparison_root.mkdir()
    for case in cases:
        expected = oracles[case['name']]
        folder = comparison_root / case['name']
        folder.mkdir()
        sources, missing = [], []
        for module, contents in sorted(case['modules'].items()):
            path = folder / 'src' / (module.replace('.', '/') + '.emlf')
            path.parent.mkdir(parents=True, exist_ok=True)
            if module not in case.get('missing_modules', []):
                path.write_text(contents, encoding='utf-8')
                inputs[str(path)] = H.sha(path)
            else:
                missing.append(path)
            sources.append((module, str(path)))
        identity = case.get('identity', 'session-control/' + case['name'])
        fields = ['MLF-CRATE-1', identity, 'Main', 'true',
                  pack([pack(pair) for pair in sources]), pack([]), '', str(builtin)]
        row = {'name': case['name'], 'complete': False, 'outcomes': []}
        rows['file_cases'].append(row)
        save()
        is_reject = case['expected_type'] == 'reject'
        cold_files = None
        for mode in (['cold'] if is_reject else ['cold', 'fresh-repeat', 'warm']):
            destination = folder / mode
            destination.mkdir()
            prefix = destination / 'unit'
            cache = folder / ('cold-cache' if mode == 'cold' else 'repeat-cache')
            H.require(cache.is_dir() if mode == 'warm' else not os.path.lexists(cache),
                      'warm reuses the second cache; both cold runs start empty')
            spec = destination / 'crate.spec'
            spec.write_text(pack([*fields[:6], str(cache), fields[7]]), encoding='utf-8')
            inputs[str(spec)] = H.sha(spec)
            H.require([value for i, value in enumerate(unpack(spec.read_text())) if i != 6] ==
                      [value for i, value in enumerate(fields) if i != 6],
                      'only query cache location changes between modes')
            so, se = run(str(destination.relative_to(output)) + '/command',
                         [binary, spec, prefix, case['expected_type']], destination)
            outcome = {'mode': mode, 'prefix': str(prefix), 'stdout': so.decode(),
                       'stderr': se.decode(), 'complete': False, 'artifacts': {}}
            row['outcomes'].append(outcome)
            for suffix in SUFFIXES:
                path = Path(str(prefix) + suffix)
                if path.exists():
                    outcome['artifacts'][suffix] = {'bytes': path.stat().st_size, 'sha256': H.sha(path)}
            save()
            frozen_stdout = expected['stdout']
            for module, path in sources:
                frozen_stdout = frozen_stdout.replace('{source:' + module + '}', path)
            H.require(so == frozen_stdout.encode() and se == b'',
                      'complete frozen diagnostics and handwritten status/type oracle')
            if is_reject:
                for fragment in case['required_error_fragments']:
                    H.require(fragment.encode() in so, 'authored rejection fragment')
                exact = case.get('exact_error', case.get('exact_error_template'))
                if exact is not None:
                    for module, path in sources:
                        exact = exact.replace('{source:' + module + '}', path)
                    H.require(so == ('REJECT ' + json.dumps(exact, ensure_ascii=False) + '\n').encode(),
                              'authored exact error')
                H.require(all(not os.path.lexists(str(prefix) + s) for s in [*SUFFIXES, '.queries']),
                          'rejection publishes neither artifacts nor a query receipt')
            else:
                H.require(so == ('PASS file checked ' + case['expected_type'] + '\n').encode(),
                          'authored exact type')
                report = H.load(str(prefix) + '.queries')
                outcome['query_report'] = report
                outcome['query_report_sha256'] = H.sha(str(prefix) + '.queries')
                save()
                groups = report['groups']
                inferred, reused = report['inferred_groups'], report['reused_groups']
                H.require(type(inferred) is int and type(reused) is int, 'integer query counts')
                if mode == 'warm':
                    H.require(inferred == 0 and reused > 0 and len(groups) == reused and
                              all(group['cached'] is True for group in groups), 'genuine complete warm reuse')
                else:
                    H.require(inferred > 0 and reused == 0 and len(groups) == inferred and
                              all(group['cached'] is False for group in groups), 'genuinely fresh inference')
                H.require(report['crate'] == identity and same_group_ownership(identity, expected['groups'], groups),
                          'exact original membership and current owners only')
                actual = raw_files(prefix)
                if mode == 'cold':
                    cold_files, cold_prefix = actual, prefix
                    # The portable oracle has no machine-specific path. Every
                    # positive case has exactly one direct, compiler-owned import.
                    Comparison.check_builtin_path(actual, builtin)
                    for suffix in SUFFIXES:
                        inputs[str(Path(str(prefix) + suffix))] = H.sha(str(prefix) + suffix)
                else:
                    H.require(actual == cold_files, 'complete same-format artifact bytes: ' + mode)
                    outcome['whole_artifact_bytes_equal'] = True
            outcome['complete'] = True
            save()
        if not is_reject:
            views = folder / 'views'
            views.mkdir()
            so, se = run(str(views.relative_to(output)) + '/command', [viewer, cold_prefix, views], source)
            row['public_view_stdout'], row['public_view_stderr'] = so.decode(), se.decode()
            row['view_files'] = {path.name: {'bytes': path.stat().st_size, 'sha256': H.sha(path)}
                                 for path in sorted(views.iterdir()) if path.is_file()}
            save()
            match = re.fullmatch(rb'PASS C4 public views ([0-9]+) ([0-9]+)\n', so)
            H.require(match is not None and se == b'', 'complete actual public reader/link/audit')
            fragments, count = map(int, match.groups())
            audited = raw_files(views / 'audited-open')
            H.require(audited == cold_files, 'actual audit rebuild preserves all open bytes')
            dependencies = dependency_snapshots(H, views, count)
            H.require(dependencies == [Path(str(builtin) + '.mlfci').read_bytes()],
                      'the actual dependency snapshot is the pinned builtin')
            row['comparison'] = Comparison.compare_frozen_file(expected, cold_files,
                dependencies, audited, (views / 'session.xt-v1.bin').read_bytes(), linked_format='xt-v1')
            H.require(row['comparison']['open_wire_schema'] == 8 and
                      row['comparison']['fragment_count'] == fragments,
                      'current schema-8 fixture and complete independent/public fragment inventory')
            row['same_format_fresh_fresh_and_warm_bytes_equal'] = True
            row['audited_open_complete_bytes_equal'] = True
            if case['name'] == authored[0]['name']:
                native_negative_controls(H, output, folder, viewer, source, expected, cold_files,
                                         run, rows, save)
        H.require(all(not os.path.lexists(path) for path in missing), 'missing-source fixtures stayed absent')
        H.check_pins(inputs)
        H.check_pins(immutable)
        row['complete'] = True
        save()
    H.require(len(rows['file_cases']) == len(cases) and all(row['complete'] for row in rows['file_cases']),
              'all planned current file cases completed')
    rows['complete'] = True
    save()
