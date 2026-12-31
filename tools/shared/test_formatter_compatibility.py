#!/usr/bin/env python3
"""Safe Ormolu/current-parser corpus check; never rewrites maintained sources.

This is syntax/AST compatibility evidence, not a native bootstrap, typechecking,
execution or fixed-point claim. Every invocation builds the host harness afresh.
"""
from __future__ import annotations

import argparse
import hashlib
import importlib.util
import json
import os
from pathlib import Path
import runpy
import shutil
import subprocess
import sys
import tempfile
import tomllib

ROOT = Path(__file__).resolve().parents[2]
BASE_MANIFEST = Path('libraries/mlf-base/mlf.toml')
BASE_FIXTURES = Path('tests/fixtures/base-library')
PACKAGE_CHECK = Path('tools/testing/check_manifest_snapshot.py')
FORMAT_FLAGS = ['--no-cabal', '--no-dot-ormolu', '--check-idempotence', '--color', 'never']
PACKAGES = ['base', 'array', 'bytestring', 'text', 'containers', 'directory']
CONTROL_NAMES = ('identity', 'literal', 'binding', 'import-selection', 'parser-rejection')
HARNESS_ID = 'formatter/toolchain-and-harness'
INPUTS_ID = 'formatter/unchanged-inputs'


def file_id(path):
    return 'formatter/file/' + path.relative_to(ROOT).as_posix()


def publish(event):
    if os.environ.get('MLF_TEST_SUITE') != 'formatter-compatibility':
        return
    path = os.environ.get('MLF_TEST_EVENTS')
    if path:
        with open(path, 'a', encoding='utf-8') as stream:
            stream.write(json.dumps(event) + '\n')


def observe(identity, passed, detail):
    publish({'id': identity, 'status': 'pass' if passed else 'fail', 'detail': detail})


def sha(path):
    with Path(path).open('rb') as stream:
        return hashlib.file_digest(stream, 'sha256').hexdigest()


def executable(value):
    found = shutil.which(value)
    if not found:
        raise RuntimeError('executable not found: ' + value)
    return Path(found).absolute()


def _load_shared_build():
    path = Path(__file__).resolve().with_name('build.py')
    spec = importlib.util.spec_from_file_location('_mlf_shared_build', path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


SHARED_BUILD = _load_shared_build()

# Auditable exclusion table for named .emlf modules that intentionally exercise
# MLF-only type extensions outside standard Haskell 2010 / Ormolu 0.9.0.0.
# Every other named .emlf module in the repository is included under
# --include-pure-emlf; renaming or deleting an entry here fails loudly so the
# classification cannot drift silently.
MLF_TYPE_EXTENSION_EMLF_MODULES = {
    'tests/indexvec/declaration-order/independent-left-first/Main.emlf':
        'existential annotation (exists a. a -> a)',
    'tests/indexvec/declaration-order/independent-right-first/Main.emlf':
        'existential annotation (exists a. a -> a)',
    'tools/experimental/prepared-libraries/fixtures/Fixed/Functions.emlf':
        'bounded universal quantifier (forall (a >= ...))',
}


def has_named_module_header(text):
    """Return True iff the source prologue is followed by the reserved `module` keyword.

    Valid headers with operator exports (such as `module M ((<-->)) where`) and
    malformed module headers stay in the named corpus for the real formatter
    and parser instead of being silently skipped as headerless scripts.
    """
    _, _, start = SHARED_BUILD.source_trivia(text, 0)
    return SHARED_BUILD.keyword_at(text, start, 'module')


def _has_valid_full_module_header(path, text):
    try:
        SHARED_BUILD.source_header(path, text)
        return True
    except ValueError:
        return False


def _is_relative_to(path, parent):
    try:
        path.resolve().relative_to(parent.resolve())
        return True
    except ValueError:
        return False


def _filtered_rglob(directory, pattern, exclude_resolved):
    if not directory.is_dir():
        return []
    return [
        path for path in sorted(directory.rglob(pattern))
        if exclude_resolved is None or not _is_relative_to(path, exclude_resolved)
    ]


def _filtered_glob(directory, pattern, exclude_resolved):
    if not directory.is_dir():
        return []
    return [
        path for path in sorted(directory.glob(pattern))
        if exclude_resolved is None or not _is_relative_to(path, exclude_resolved)
    ]


def _emlf_files(root, exclude_dir=None):
    root_path = Path(root)
    exclude_resolved = Path(exclude_dir).resolve() if exclude_dir is not None else None
    files = []
    for path in sorted(root_path.rglob('*.emlf')):
        if '.mlf-build' in path.relative_to(root_path).parts:
            continue
        if exclude_resolved is not None and _is_relative_to(path, exclude_resolved):
            continue
        files.append(path)
    return files


def pure_emlf_sources(root, exclude_dir=None, mlf_extension_modules=None):
    root_path = Path(root)
    if mlf_extension_modules is None:
        mlf_extension_modules = (
            MLF_TYPE_EXTENSION_EMLF_MODULES
            if root_path.resolve() == ROOT.resolve()
            else {}
        )
    excluded = set(mlf_extension_modules)
    seen_excluded = set()
    sources = []
    for path in _emlf_files(root_path, exclude_dir=exclude_dir):
        rel = path.relative_to(root_path).as_posix()
        text = path.read_text(encoding='utf-8')
        if rel in excluded:
            if _has_valid_full_module_header(path, text):
                seen_excluded.add(rel)
            continue
        if not has_named_module_header(text):
            continue
        sources.append(path)
    stale = sorted(excluded - seen_excluded)
    if stale:
        raise RuntimeError('stale MLF extension .emlf exclusions: ' + ', '.join(stale))
    return sources


def corpus_sources(root, include_pure_emlf=False, exclude_dir=None, mlf_extension_modules=None):
    root_path = Path(root)
    exclude_resolved = Path(exclude_dir).resolve() if exclude_dir is not None else None
    sources = (
        _filtered_rglob(root_path / 'libraries', '*.hs', exclude_resolved)
        + _filtered_rglob(root_path / 'tools/shared/fixtures/formatter', '*.hs', exclude_resolved)
    )
    if include_pure_emlf:
        sources.extend(
            pure_emlf_sources(
                root_path,
                exclude_dir=exclude_dir,
                mlf_extension_modules=mlf_extension_modules,
            )
        )
    return sources


def package_arguments(root, sources, inputs):
    """Bind package context to original sources in the verified formatter plan."""
    root = Path(root)
    manifest = root / BASE_MANIFEST
    data = manifest.read_bytes()
    digest = hashlib.sha256(data).hexdigest()
    if inputs.get(str(BASE_MANIFEST)) != digest:
        raise RuntimeError('mlf-base manifest changed after plan publication')

    # Reuse the package audit for version, relative paths, module headers,
    # direct imports and the restricted allow-prelude-module permission.
    audit = runpy.run_path(str(ROOT / PACKAGE_CHECK))
    spec = tomllib.loads(data.decode('utf-8'))
    if (spec.get('name') != 'mlf-base' or spec.get('source-syntax') != 'mlf-haskell-v1'
            or spec.get('allow-prelude-module') is not True):
        raise ValueError('expected the mlf-base library with Prelude permission')
    checked = audit['snapshot'](manifest)['packages'][-1]
    modules = spec['library']['modules']
    if checked['manifest'] != digest or 'Prelude' not in modules:
        raise ValueError('missing or changed mlf-base Prelude declaration')
    identity = f"mlf-base/{checked['version']}/library"
    # Tests.BaseLibrary stages primitiveReexportCase in a separate package.
    reexports = {'PrimitiveOnly.emlf', 'ReexportMain.emlf'}
    args = {p: ('--package', 'primitive-export' if p.name in reexports else 'mlf-base-consumer')
            for p in sources if p.parent == root / BASE_FIXTURES and p.suffix == '.emlf'}
    planned = set(sources)
    for module, filename in modules.items():
        path = manifest.parent / filename
        if (path not in planned or path.resolve() != path.absolute()
                or inputs.get(str(path.relative_to(root))) != checked['sources'][str(Path(filename))]):
            raise RuntimeError(f'missing or changed mlf-base source in formatter plan: {filename}')
        args[path] = ('--base-prelude' if module == 'Prelude' else '--package', identity)
    return args


def comparison_command(binary, original, formatted, package_args):
    return [binary, *package_args.get(original, ()), original, formatted]


def source_inputs(root, roots, include_pure_emlf=False, exclude_dir=None):
    root_path = Path(root)
    exclude_resolved = Path(exclude_dir).resolve() if exclude_dir is not None else None
    paths = {root_path / 'shared-sources.toml', root_path / 'tools/shared/FormatterCompatibility.hs',
             root_path / 'tools/shared/test_formatter_compatibility.py',
             root_path / 'host/ghc/cbits/host.c', root_path / 'runtime/mlf_process_supervisor.c'}
    for directory in roots:
        paths.update(_filtered_rglob(root_path / directory, '*.hs', exclude_resolved))
    paths.update(_filtered_glob(root_path / 'runtime', '*.h', exclude_resolved))
    paths.update(_filtered_rglob(root_path / 'host/ghc', '*.h', exclude_resolved))
    paths.update(_filtered_rglob(root_path / 'tools/shared/fixtures/formatter', '*.hs', exclude_resolved))
    if include_pure_emlf:
        for rel in ('tools/shared/build.py', PACKAGE_CHECK, BASE_MANIFEST):
            if (root_path / rel).is_file():
                paths.add(root_path / rel)
        paths.update(_emlf_files(root_path, exclude_dir=exclude_dir))
    return {str(path.relative_to(root_path)): sha(path) for path in sorted(paths)}


def verify_plan_snapshot(
    root,
    roots,
    planned_sources,
    planned_hashes,
    *,
    include_pure_emlf=False,
    exclude_dir=None,
    mlf_extension_modules=None,
):
    """Capture source_inputs and verify corpus membership/hashes still match the published plan."""
    snapshot = source_inputs(
        root, roots, include_pure_emlf=include_pure_emlf, exclude_dir=exclude_dir
    )
    current_sources = corpus_sources(
        root,
        include_pure_emlf=include_pure_emlf,
        exclude_dir=exclude_dir,
        mlf_extension_modules=mlf_extension_modules,
    )
    if current_sources != planned_sources or any(
        snapshot.get(rel) != digest for rel, digest in planned_hashes.items()
    ):
        raise RuntimeError('source inputs changed after plan publication')
    return snapshot


def run(command, output, label, timeout, receipt, stdout=None):
    command = list(map(str, command))
    out = stdout or output / 'logs' / (label + '.stdout')
    err = output / 'logs' / (label + '.stderr')
    event = {'command': command, 'stdout': str(out), 'stderr': str(err)}
    receipt['commands'].append(event)
    with out.open('wb') as fout, err.open('wb') as ferr:
        try:
            process = subprocess.run(command, cwd=ROOT, stdout=fout, stderr=ferr,
                                     timeout=timeout, check=False)
            event['returncode'] = process.returncode
        except subprocess.TimeoutExpired:
            event['timed_out'] = True
            raise RuntimeError('timed out: ' + label)
    return process.returncode, out.read_text(errors='replace'), err.read_text(errors='replace')


def require_success(result, label):
    if result[0] != 0:
        raise RuntimeError(label + ' failed; see command logs')
    return result[1].strip()


def require_tool_versions(ghc_version, formatter_version):
    banner = formatter_version.split('\n', 1)[0].split()
    if ghc_version != '9.14.1' or banner[:2] != ['ormolu', '0.9.0.0']:
        raise RuntimeError('requires GHC 9.14.1 and Ormolu 0.9.0.0')


def controls(binary, output, timeout, receipt, planned):
    folder = output / 'controls'
    folder.mkdir()
    prologue = ('-- mlf:syntax shared-haskell-v1\n'
                '{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,\n'
                'KindSignatures, FlexibleContexts, FlexibleInstances,\n'
                'MultiParamTypeClasses, OverloadedStrings #-}\n')
    baseline = prologue + 'module Control where\nimport MLF.Primitive (Int)\nvalue = 1\nother = 2\n'
    original = folder / 'Original.hs'
    original.write_text(baseline)
    cases = [('identity', baseline, None),
             ('literal', baseline.replace('value = 1', 'value = 3'), 'source AST changed'),
             ('binding', baseline.replace('other = 2\n', ''), 'source AST changed'),
             ('import-selection', baseline.replace('(Int)', '(Bool)'), 'import multiset changed'),
             ('parser-rejection', prologue + 'module Control where\nvalue = (\n', 'parse failed:')]
    for name, content, diagnostic in cases:
        identity = 'formatter/control/' + name
        if identity not in planned:
            continue
        altered = folder / (name + '.hs')
        altered.write_text(content)
        try:
            result = run([binary, original, altered], output, 'control-' + name, timeout, receipt)
        except (OSError, RuntimeError) as error:
            observe(identity, False, {'name': name, 'error': str(error)})
            raise
        passed = (result[0] == 0 if diagnostic is None else
                  result[0] == 1 and diagnostic in result[2])
        event = {'name': name, 'passed': passed,
                 'original_sha256': sha(original), 'altered_sha256': sha(altered)}
        receipt['controls'].append(event)
        observe(identity, passed, {**event, 'returncode': result[0]})
        if not passed:
            raise RuntimeError('harness control failed: ' + name)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--ghc', default='ghc')
    parser.add_argument('--ormolu', default='ormolu')
    parser.add_argument('--output', type=Path, help='must not already exist')
    parser.add_argument('--timeout', type=int, default=60, help='seconds per formatter/parser invocation')
    parser.add_argument('--compile-timeout', type=int, default=600)
    parser.add_argument('--include-pure-emlf', action='store_true',
                        help='also check named pure-Haskell .emlf modules without MLF-only type extensions')
    parser.add_argument('--framework-list', action='store_true', help=argparse.SUPPRESS)
    args = parser.parse_args()
    sources = corpus_sources(ROOT, include_pure_emlf=args.include_pure_emlf)
    if not sources:
        parser.error('empty corpus')
    all_ids = [HARNESS_ID, *('formatter/control/' + name for name in CONTROL_NAMES),
               *(file_id(path) for path in sources), INPUTS_ID]
    if args.framework_list:
        print(json.dumps(all_ids))
        return 0
    exact = os.environ.get('MLF_TEST_EXACT') if os.environ.get('MLF_TEST_SUITE') == 'formatter-compatibility' else None
    if exact and exact not in all_ids:
        parser.error('unknown formatter case: ' + exact)
    planned = {exact} if exact else set(all_ids)
    planned_hashes = {str(path.relative_to(ROOT)): sha(path) for path in sources}
    if args.include_pure_emlf:
        for rel in (BASE_MANIFEST, PACKAGE_CHECK):
            planned_hashes[str(rel)] = sha(ROOT / rel)
    publish({'plan': [identity for identity in all_ids if identity in planned]})
    if args.timeout <= 0 or args.compile_timeout <= 0:
        parser.error('timeouts must be positive')
    if args.output:
        output = args.output.absolute()
        output.mkdir(parents=True, exist_ok=False)
    else:
        output = Path(tempfile.mkdtemp(prefix='mlf-formatter-compat-'))
    (output / 'logs').mkdir()
    receipt = {'schema': 1, 'completed': False,
               'scope': 'selected host parser syntax/AST compatibility' if exact else 'host parser syntax/AST compatibility',
               'output': str(output), 'files': [], 'controls': [], 'commands': [],
               'formatted_count': 0, 'passed_count': 0}
    active = HARNESS_ID
    try:
        ghc, ormolu = executable(args.ghc), executable(args.ormolu)
        ghc_version = require_success(run([ghc, '--numeric-version'], output, 'ghc-version', args.timeout, receipt), 'GHC version')
        formatter_version = require_success(run([ormolu, '--version'], output, 'ormolu-version', args.timeout, receipt), 'Ormolu version')
        require_tool_versions(ghc_version, formatter_version)
        libdir = Path(require_success(run([ghc, '--print-libdir'], output, 'ghc-libdir', args.timeout, receipt), 'GHC libdir'))
        actual_ghc = libdir.parent / 'bin' / 'ghc-9.14.1'
        receipt['tools'] = {'ghc': {'path': str(ghc), 'sha256': sha(ghc), 'version': ghc_version,
                                    'actual_path': str(actual_ghc), 'actual_sha256': sha(actual_ghc)},
                            'ormolu': {'path': str(ormolu), 'sha256': sha(ormolu), 'version': formatter_version}}
        manifest = tomllib.loads((ROOT / 'shared-sources.toml').read_text(encoding='utf-8'))
        roots = manifest['source_roots']
        if ('host/ghc' not in roots or len(set(roots)) != len(roots)
                or any(Path(p).is_absolute() or '..' in Path(p).parts
                       or not (ROOT / p).is_dir() for p in roots)):
            raise RuntimeError('invalid source roots')
        receipt['source_sha256'] = verify_plan_snapshot(
            ROOT,
            roots,
            sources,
            planned_hashes,
            include_pure_emlf=args.include_pure_emlf,
            exclude_dir=output,
        )
        package_args = (package_arguments(ROOT, sources, receipt['source_sha256'])
                        if args.include_pure_emlf else {})
        selected_sources = [path for path in sources if file_id(path) in planned]
        receipt['files'] = [{'path': str(p.relative_to(ROOT)), 'original_sha256': sha(p), 'passed': False}
                            for p in selected_sources]
        objects = output / 'objects'
        objects.mkdir()
        binary = output / 'formatter-compatibility'
        flags = ['-XHaskell2010', '-package-env', '-', '-clear-package-db', '-global-package-db',
                 '-no-user-package-db', '-hide-all-packages', '-O1', '-fpedantic-bottoms',
                 '-fno-state-hack', '-Werror=incomplete-patterns', '-i',
                 *['-i' + str(ROOT / p) for p in roots], '-odir', objects, '-hidir', objects]
        for package in PACKAGES:
            flags.extend(['-package', package])
        require_success(run([ghc, '--make', '-j1', '-fforce-recomp', *flags,
                             ROOT / 'tools/shared/FormatterCompatibility.hs',
                             ROOT / 'host/ghc/cbits/host.c', ROOT / 'runtime/mlf_process_supervisor.c',
                             '-I' + str(ROOT / 'runtime'), '-o', binary], output, 'compile', args.compile_timeout, receipt), 'harness build')
        receipt['harness_sha256'] = sha(binary)
        if HARNESS_ID in planned:
            observe(HARNESS_ID, True, {'harness_sha256': receipt['harness_sha256'], 'tools': receipt['tools']})
        active = None
        controls(binary, output, args.timeout, receipt, planned)
        failures = []
        for index, (source, entry) in enumerate(zip(selected_sources, receipt['files'])):
            active = file_id(source)
            formatted = output / 'formatted' / entry['path']
            formatted.parent.mkdir(parents=True, exist_ok=True)
            entry['formatted_path'] = str(formatted)
            result = run([ormolu, *FORMAT_FLAGS, source], output, f'format-{index}', args.timeout, receipt, stdout=formatted)
            entry['formatted_sha256'] = sha(formatted)
            if result[0] != 0:
                failures.append(entry['path'] + ': formatter failed')
                observe(active, False, {**entry, 'stage': 'format', 'returncode': result[0]})
                active = None
                continue
            receipt['formatted_count'] += 1
            command = comparison_command(binary, source, formatted, package_args)
            result = run(command, output, f'compare-{index}', args.timeout, receipt)
            if result[0] != 0:
                failures.append(entry['path'] + ': parser comparison failed')
                observe(active, False, {**entry, 'stage': 'compare', 'returncode': result[0]})
                active = None
                continue
            entry['passed'] = True
            receipt['passed_count'] += 1
            observe(active, True, entry)
            active = None
        active = INPUTS_ID
        final_inputs = source_inputs(
            ROOT, roots, include_pure_emlf=args.include_pure_emlf, exclude_dir=output
        )
        final_sources = corpus_sources(
            ROOT, include_pure_emlf=args.include_pure_emlf, exclude_dir=output
        )
        unchanged = final_inputs == receipt['source_sha256'] and final_sources == sources
        if INPUTS_ID in planned:
            observe(INPUTS_ID, unchanged, {'source_count': len(receipt['source_sha256'])})
        active = None
        if not unchanged:
            failures.append('source inputs changed during run')
        if failures:
            receipt['failures'] = failures
            raise RuntimeError(f'{len(failures)} failures; see receipt and logs')
        receipt['completed'] = True
    except (OSError, ValueError, KeyError, RuntimeError) as error:
        receipt['error'] = str(error)
        if active in planned:
            observe(active, False, {'error': str(error)})
    finally:
        (output / 'receipt.json').write_text(json.dumps(receipt, indent=2) + '\n')
    print(str(output / 'receipt.json'))
    print(f"{receipt['passed_count']}/{len(receipt['files'])} file pairs passed")
    if not receipt['completed']:
        print(receipt.get('error', 'incomplete run'), file=sys.stderr)
    return 0 if receipt['completed'] else 1


if __name__ == '__main__':
    sys.exit(main())
