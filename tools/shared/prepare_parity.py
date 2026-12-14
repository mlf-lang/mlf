#!/usr/bin/env python3
"""Build the existing parity fixtures with an authenticated GHC O0 or O2 producer."""

from __future__ import annotations

import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import subprocess

from build import (DEMAND_FLAGS, OPERATORS, PACKAGES, STRING_ESCAPE,
                   block_end, inspect_source, keyword_at, package_records,
                   qualified_module_name, quoted_end, source_trivia)
from test_direct import (CommandRunner, authenticate_build, identified,
                         is_transferred_build, package_records_sha256,
                         verify_consumer_ghc_install, verify_file)

ROOT = Path(__file__).resolve().parents[2]
IDENTITY = 'MLF/shared-haskell-v1 GHC'

# Compile fixture modules in import order. Both programs expose the same
# guest entry interface, main :: IO (), to the GHC host wrapper.
CORPUS = ('Tests.Helpers', 'Tests.Map', 'Tests.Set', 'Tests.Figure12',
          'Tests.Oracle', 'Tests.Corpus', 'CorpusMain')

PRAGMA = ('{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes, '
          'FlexibleContexts, FlexibleInstances, MultiParamTypeClasses, OverloadedStrings, KindSignatures #-}\n')
MLF_HASKELL_PRAGMA = (
    '{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes, '
    'FlexibleContexts, FlexibleInstances, MultiParamTypeClasses, OverloadedStrings, '
    'KindSignatures, StarIsType #-}\n'
    '{-# OPTIONS_GHC -Wno-star-is-type #-}\n'
)
ALLOWED_PRIMITIVE_HIDING = {
    'Tests.Helpers': frozenset({'Eq', 'Ord', 'compare', 'Show', 'show', 'fail', 'fmap'}),
    'Tests.Oracle': frozenset({'fail'}),
}
LEGACY_RESERVED_WORDS = frozenset({'true', 'false', 'Unit', 'rec'})
MLF_HASKELL_SCAN = re.compile(
    r'"|\{-|'
    r"(?<![\w'])'(?:[^'\\\r\n]|\\(?:" + STRING_ESCAPE.pattern + r"))'|"
    r'[' + re.escape(OPERATORS) + r']+|'
    r"(?<![\w'])[A-Za-z_][A-Za-z0-9_']*(?![\w'])"
)
# Consume comments and strings whole before matching legacy boolean literals
# and type annotations. In particular, keep embedded guest programs intact.
TOKENS = re.compile(
    r'--[^\n]*|"(?:[^"\\]|\\.)*"|\b(?:true|false)\b|'
    r'(?P<recursive>\blet[ \t]+rec\b)|'
    r"\((?P<binder>[a-z][\w']*)[ \t]+:[ \t]+\*[ \t]*->[ \t]*\*\)|"
    r'(?:^[ ]*|(?<=[{;] ))[a-z][A-Za-z0-9_]* +:(?= +)',
    re.MULTILINE,
)


def host_token(match):
    token = match[0]
    if match.group('recursive'):
        return 'let'
    if match.group('binder'):
        return '(' + match.group('binder') + ' :: Type -> Type)'
    if token in ('true', 'false'):
        return token.capitalize()
    if token.endswith(':') and not token.startswith(('--', '"')):
        return token + ':'
    return token


def parse_import_spec(source, open_pos):
    """Consume a parenthesized import specification, skipping comments."""
    depth = 1
    cursor = open_pos + 1
    parts = []
    chunk_start = cursor
    while cursor < len(source):
        ch = source[cursor]
        if source.startswith('{-', cursor):
            parts.append(source[chunk_start:cursor])
            cursor = block_end(source, cursor)
            parts.append(' ')
            chunk_start = cursor
        elif source.startswith('--', cursor):
            run_end = cursor
            while run_end < len(source) and source[run_end] in OPERATORS:
                run_end += 1
            if set(source[cursor:run_end]) == {'-'}:
                parts.append(source[chunk_start:cursor])
                nl = source.find('\n', run_end)
                cursor = len(source) if nl < 0 else nl + 1
                parts.append(' ')
                chunk_start = cursor
            else:
                cursor = run_end
        elif ch == '(':
            depth += 1
            cursor += 1
        elif ch == ')':
            depth -= 1
            if depth == 0:
                parts.append(source[chunk_start:cursor])
                return ''.join(parts), cursor + 1
            cursor += 1
        else:
            cursor += 1
    raise ValueError('unterminated import specification')


def column_at(source, pos):
    return len(source[source.rfind('\n', 0, pos) + 1:pos].expandtabs(8))


def import_clause_trivia(source, cursor, layout_col):
    _, _, next_pos = source_trivia(source, cursor)
    if '\n' in source[cursor:next_pos] and column_at(source, next_pos) <= layout_col:
        return None
    return next_pos


def validate_mlf_haskell_parity_fixture(module, source, start):
    """Enforce read-only mlf-haskell-v1 parity host invariants before verbatim GHC compilation."""
    if start > 0 and source[start - 1] != '\n':
        raise ValueError('expected a single module declaration for ' + module)
    declaration = re.compile(r'^module[ \t]+' + re.escape(module) + r'[ \t]+where[ \t]*$', re.MULTILINE)
    if len(declaration.findall(source)) != 1:
        raise ValueError('expected a single module declaration for ' + module)
    header = re.match(r'module[ \t]+' + re.escape(module) + r'[ \t]+where[ \t]*\n', source[start:])
    if not header:
        raise ValueError('expected a single module declaration for ' + module)
    body_start = start + header.end()

    _, _, first_body = source_trivia(source, body_start)
    layout_col = column_at(source, first_body)
    allowed_hiding = ALLOWED_PRIMITIVE_HIDING.get(module, frozenset())
    has_direct_primitive = False
    cursor = body_start
    while cursor < len(source):
        while cursor < len(source):
            _, _, cursor = source_trivia(source, cursor)
            if source.startswith(';', cursor):
                cursor += 1
            else:
                break
        if not keyword_at(source, cursor, 'import'):
            break
        next_cursor = import_clause_trivia(source, cursor + len('import'), layout_col)
        if next_cursor is None:
            raise ValueError('expected module name after import')
        cursor = next_cursor
        qualified = False
        if keyword_at(source, cursor, 'qualified'):
            qualified = True
            next_cursor = import_clause_trivia(source, cursor + len('qualified'), layout_col)
            if next_cursor is None:
                raise ValueError('expected module name after import qualified')
            cursor = next_cursor
        imported, cursor = qualified_module_name(source, cursor, 'mlf-haskell-v1')
        after_mod = import_clause_trivia(source, cursor, layout_col)
        hiding = False
        spec = None
        if after_mod is not None:
            cursor = after_mod
            if keyword_at(source, cursor, 'as'):
                next_cursor = import_clause_trivia(source, cursor + len('as'), layout_col)
                if next_cursor is None:
                    raise ValueError('expected alias module name after as')
                _, cursor = qualified_module_name(source, next_cursor, 'mlf-haskell-v1')
                after_as = import_clause_trivia(source, cursor, layout_col)
            else:
                after_as = cursor
            if after_as is not None:
                cursor = after_as
                if keyword_at(source, cursor, 'hiding'):
                    hiding = True
                    next_cursor = import_clause_trivia(source, cursor + len('hiding'), layout_col)
                    if next_cursor is None or not source.startswith('(', next_cursor):
                        raise ValueError('expected import hiding list after hiding')
                    cursor = next_cursor
                if source.startswith('(', cursor):
                    spec, cursor = parse_import_spec(source, cursor)
        if imported == 'Prelude':
            raise ValueError('legacy Prelude is outside mlf-haskell-v1; use MLF.Primitive')
        if imported == 'MLF.Primitive':
            if hiding:
                entries = [item.strip() for item in spec.split(',')]
                if not entries or any(not item or item not in allowed_hiding for item in entries):
                    raise ValueError('disallowed MLF.Primitive hiding list for ' + module)
            if not qualified:
                if spec is not None and not hiding:
                    raise ValueError('mlf-haskell-v1 parity fixture requires direct import MLF.Primitive without import list')
                has_direct_primitive = True
    if not has_direct_primitive:
        raise ValueError('mlf-haskell-v1 parity fixture requires direct import MLF.Primitive')

    pos = body_start
    while match := MLF_HASKELL_SCAN.search(source, pos):
        token = match[0]
        if token == '"':
            pos = quoted_end(source, match.start())
        elif token == '{-':
            pos = block_end(source, match.start())
        elif token.startswith("'"):
            pos = match.end()
        elif token[0] in OPERATORS:
            if token.startswith('--') and set(token) == {'-'}:
                nl = source.find('\n', match.end())
                pos = len(source) if nl < 0 else nl + 1
            else:
                pos = match.end()
        else:
            if token in LEGACY_RESERVED_WORDS:
                raise ValueError('reserved legacy keyword in mlf-haskell-v1: ' + token)
            pos = match.end()


def host_source(module, source):
    profile, start = inspect_source(Path(*module.split('.')).with_suffix('.emlf'), source)
    if profile == 'mlf-haskell-v1':
        # Parity host fixtures in mlf-haskell-v1 declare their own MLF.Primitive
        # imports explicitly (matching shared-haskell-v1) and compile verbatim
        # under GHC without source rewriting or synthetic import injection.
        validate_mlf_haskell_parity_fixture(module, source, start)
        return MLF_HASKELL_PRAGMA + source
    if profile != 'legacy-emlf-v1':
        raise ValueError('unsupported parity fixture syntax profile: ' + profile)
    source = re.sub(r'^import Prelude hiding .*\n', '', source, flags=re.MULTILINE)
    hidden = {'Tests.Helpers': ' hiding (Eq, Ord, compare, Show, show, fail, fmap)', 'Tests.Oracle': ' hiding (fail)'}
    imports = 'import MLF.Primitive' + hidden.get(module, '') + '\n'
    if module == 'Tests.Helpers':
        imports += 'import Data.Kind (Type)\n'
    declaration = re.compile(r'^module[ \t]+' + re.escape(module) + r'[ \t]+where[ \t]*$', re.MULTILINE)
    source, count = declaration.subn(lambda match: match[0] + '\n' + imports, source)
    if count != 1:
        raise ValueError('expected a single module declaration for ' + module)
    return PRAGMA + TOKENS.sub(host_token, source)


def verify_local_ghc(build, producer):
    """Verify the consumer's local GHC installation used to compile and link parity fixtures."""
    verify_consumer_ghc_install(producer)
    ghc = Path(producer['ghc']['path']).resolve(strict=True)
    if not os.access(ghc, os.X_OK):
        raise ValueError('local GHC is not executable: ' + str(ghc))
    info = subprocess.check_output([ghc, '--info'])
    info_sha = hashlib.sha256(info).hexdigest()
    if info_sha != producer['ghc_info_sha256']:
        raise ValueError('local GHC --info differs from authenticated producer')
    package_tool = ghc.with_name('ghc-pkg')
    if not package_tool.is_file():
        found = shutil.which('ghc-pkg')
        if not found:
            raise ValueError('missing local ghc-pkg executable')
        package_tool = Path(found).resolve(strict=True)
    dump = subprocess.check_output([package_tool, 'dump', '--global', '--no-user-package-db'])
    if package_records(dump) != package_records((build / 'packages.txt').read_bytes()):
        raise ValueError('local GHC package database differs from authenticated producer')
    return {
        'ghc': identified(ghc),
        'actual_ghc': identified(producer['toolchain']['actual_ghc']['path']),
        'settings': identified(producer['ghc_settings']['path']),
        'info_sha256': info_sha,
        'package_database_records_sha256': package_records_sha256(dump),
    }


def resolve_local_cc(producer, *, transferred):
    """Resolve and identify the local C compiler used to compile C transport objects."""
    recorded = Path(producer['cc']['path'])
    if not transferred:
        verify_file(producer['cc'])
        candidate = recorded.resolve(strict=True)
    elif recorded.is_file() and os.access(recorded, os.X_OK):
        candidate = recorded.resolve(strict=True)
    else:
        found = shutil.which(os.environ.get('CC', 'cc'))
        if not found:
            raise ValueError('missing local C compiler for parity preparation')
        candidate = Path(found).resolve(strict=True)
    if not os.access(candidate, os.X_OK):
        raise ValueError('local C compiler is not executable: ' + str(candidate))
    return identified(candidate)


def verify_objects(build, objects):
    available = {
        str(path.relative_to(build)) for path in (build / 'objects').rglob('*') if path.is_file()
    }
    if not objects or set(objects) != available:
        raise ValueError('producer object inventory differs from the available objects and interfaces')
    for name, digest in objects.items():
        path = build / name
        verify_file({'path': str(path), 'sha256': digest})


def prepare(build_receipt, output):
    build_receipt = build_receipt.resolve(strict=True)
    build, output = build_receipt.parent, output.resolve()
    if output == ROOT or ROOT.is_relative_to(output) or output.is_relative_to(build):
        raise ValueError('parity fixtures require a separate fresh output directory')
    output.mkdir(parents=True, exist_ok=False)
    record = {
        'format': 1, 'complete': False, 'producer_host': 'GHC',
        'implementation_identity': IDENTITY, 'optimization': None, 'commands': [],
        'build_receipt': str(build_receipt), 'sources': {}, 'outputs': {},
    }

    def save():
        temporary = output / 'receipt.json.new'
        temporary.write_text(json.dumps(record, indent=2) + '\n')
        temporary.replace(output / 'receipt.json')

    save()
    runner = CommandRunner(ROOT, output, record, save)
    try:
        producer_identity = identified(build_receipt)
        record['build_receipt_sha256'] = producer_identity['sha256']
        transferred = is_transferred_build(build_receipt)
        producer = authenticate_build(build_receipt, build / 'bin')
        if producer['optimization'] not in ('0', '2'):
            raise ValueError('parity fixtures require an authenticated GHC O0 or O2 producer')
        record['optimization'] = producer['optimization']
        objects = producer.get('object_inputs', {})
        verify_objects(build, objects)
        record['object_inputs'] = objects
        record['checker_inputs'] = {
            name: producer['shared_inputs'][name] for name in ('Tests.IndependentCheck', 'Tests.IndependentType')
        }
        record['preparer'] = identified(__file__)
        record['local_ghc'] = verify_local_ghc(build, producer)
        record['local_cc'] = resolve_local_cc(producer, transferred=transferred)
        record['compiled_objects'] = []

        flags = ['-XHaskell2010', '-package-env', '-', '-clear-package-db', '-global-package-db',
                 '-no-user-package-db', '-hide-all-packages', '-O' + producer['optimization'], *DEMAND_FLAGS]
        for package in PACKAGES:
            flags.extend(['-package', package])
        ghc, cc = record['local_ghc']['ghc']['path'], record['local_cc']['path']
        modules = output / 'objects/modules'
        modules.mkdir(parents=True)
        binary_dir = output / 'bin'
        binary_dir.mkdir()

        def project(module):
            path = Path(*module.split('.'))
            relative = Path('tests') / path.with_suffix('.emlf')
            source = (ROOT / relative).read_bytes()
            target = (output / 'sources' / path).with_suffix('.hs')
            target.parent.mkdir(parents=True, exist_ok=True)
            target.write_text(host_source(module, source.decode('utf-8')), encoding='utf-8')
            record['sources'][str(relative)] = {
                'original': {'path': str(ROOT / relative), 'sha256': hashlib.sha256(source).hexdigest()},
                'projection': identified(target),
            }
            obj = (modules / path).with_suffix('.o')
            compile_module(module, target, obj)
            return obj

        def compile_module(label, source, target):
            target.parent.mkdir(parents=True, exist_ok=True)
            iface = target.with_suffix('.hi')
            runner.run('compile-' + label, [ghc, '-c', *flags, '-i', '-i' + str(modules),
                       '-i' + str(build / 'objects'), '-o', target, '-ohi', iface, source])
            if not target.is_file() or target.stat().st_size == 0 or not iface.is_file() or iface.stat().st_size == 0:
                raise ValueError('compiled Haskell object or interface is missing or empty: ' + label)
            record['compiled_objects'].append(identified(target))
            record['compiled_objects'].append(identified(iface))

        link_inputs = [build / name for name in sorted(objects)
                       if name.endswith('.o') and Path(name) != Path('objects/Main.o')]
        # The producer inventories Haskell objects. Rebuild the two small C
        # transports from the producer-authenticated sources and verified local C compiler.
        transports = []
        for label, relative in [('host', 'host/ghc/cbits/host.c'),
                                ('supervisor', 'runtime/mlf_process_supervisor.c')]:
            target = output / ('objects/' + label + '.o')
            runner.run('compile-' + label, [cc, '-O2', '-std=c11', '-I' + str(ROOT / 'runtime'),
                       '-c', ROOT / relative, '-o', target])
            if not target.is_file() or target.stat().st_size == 0:
                raise ValueError('compiled C transport object is missing or empty: ' + label)
            transports.append(identified(target))
            link_inputs.append(target)
        record['transports'] = transports

        entries = {}
        for name, module, dependencies in [('corpus', 'CorpusMain', CORPUS),
                                           ('check-target', 'CheckTarget', ('CheckTarget',))]:
            private = [project(dependency) for dependency in dependencies]
            entry = output / 'sources' / name / 'Main.hs'
            entry.parent.mkdir(parents=True, exist_ok=True)
            entry.write_text(f'module Main where\nimport MLF.Host.IO (runEntry)\n'
                             f'import qualified {module} as Entry\nmain :: IO ()\nmain = runEntry Entry.main\n')
            entries[name] = identified(entry)
            main = output / 'objects' / name / 'Main.o'
            compile_module(name, entry, main)
            binary = binary_dir / name
            runner.run('link-' + name, [ghc, *flags, '-rtsopts=ignoreAll', main, *private, *link_inputs, '-o', binary])
            if not binary.is_file() or binary.stat().st_size == 0 or not os.access(binary, os.X_OK):
                raise ValueError('linked parity executable is missing or not executable: ' + name)
            record['outputs'][name] = identified(binary)

        record['corpus_entry'] = entries['corpus']
        record['checker_entry'] = entries['check-target']
        authenticate_build(build_receipt, build / 'bin')
        verify_file(producer_identity)
        verify_objects(build, objects)
        verify_file(record['local_ghc']['ghc'])
        verify_file(record['local_ghc']['actual_ghc'])
        verify_file(record['local_ghc']['settings'])
        verify_file(record['local_cc'])
        for source in record['sources'].values():
            verify_file(source['original'])
            verify_file(source['projection'])
        for identity in [record['preparer'], *entries.values(), *transports, *record['compiled_objects'], *record['outputs'].values()]:
            verify_file(identity)
        record['complete'] = True
    except BaseException as error:
        record['error'] = f'{type(error).__name__}: {error}'
        raise
    finally:
        save()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--build-receipt', type=Path, required=True)
    parser.add_argument('--output', type=Path, required=True)
    args = parser.parse_args()
    prepare(args.build_receipt, args.output)


if __name__ == '__main__':
    main()
