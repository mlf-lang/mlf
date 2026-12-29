#!/usr/bin/env python3
"""Build an owned compiler with its fixed native standard library by default.

--bootstrap-only retains the explicit low-level shared-source GHC producer used
by installation workers and direct-source qualification.
"""
from __future__ import annotations
import argparse
from bisect import bisect_right
from functools import cache
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import shlex
import subprocess
import sys
import time
import types

ROOT = Path(__file__).resolve().parents[2]
GHC_VERSION = '9.14.1'
DEMAND_FLAGS = ['-fpedantic-bottoms', '-fno-state-hack']
# Audit only the forced implementation closure, never source programs it compiles.
EXHAUSTIVENESS_FLAGS = ['-Werror=incomplete-patterns', '-Werror=incomplete-uni-patterns']
# Preserve all user arguments, including literal +RTS/-RTS sequences.
LINK_FLAGS = ['-rtsopts=ignoreAll']
PACKAGES = ['base', 'array', 'bytestring', 'text', 'containers', 'directory']
# Audited closed-corpus exceptions: datatype declarations and a pure re-export.
# All other owned modules must produce actual value-scheme dump evidence.
SIGNATURELESS_MODULES = {'Bootstrap.Types', 'Async.Task.Internal'}
BUILTIN_VERIFICATION_HELPERS = ('tools/shared/builtin_prelude_identity.py',
                                'tools/shared/verify_builtin_prelude.py')


def optimization_flags(level):
    if level == '2':
        return ['-O2', '-flate-dmd-anal', '-fstatic-argument-transformation']
    return ['-O' + level]


def executable_link_flags(name, optimization):
    # Keep cold crate plans within the process memory budget during inference.
    if name == 'emlf':
        # The Darwin RTS joins its sleeping ticker at process exit.
        settings = '-F2 -A8m'
        if sys.platform == 'darwin':
            settings += ' -V0.002'
        flags = [*LINK_FLAGS, '-with-rtsopts=' + settings]
        # Each cold build hashes the compiler image for its cache identity.
        if sys.platform == 'darwin' and optimization == '2':
            flags.append('-optl-Wl,-x,-exported_symbol,_main')
        return flags
    if name == 'mlfpkg':
        return [*LINK_FLAGS, '-with-rtsopts=-F4']
    return list(LINK_FLAGS)


def prepared_verifier():
    path = Path(__file__).resolve().with_name('verify_prepared_libraries.py')
    module = types.ModuleType('verify_prepared_libraries')
    module.__file__ = str(path)
    exec(compile(path.read_bytes(), str(path), 'exec'), module.__dict__)
    return module


def builtin_verifier():
    path = Path(__file__).resolve().with_name('verify_builtin_prelude.py')
    module = types.ModuleType('verify_builtin_prelude')
    module.__file__ = str(path)
    exec(compile(path.read_bytes(), str(path), 'exec'), module.__dict__)
    return module


def sha(path):
    digest = hashlib.sha256()
    with Path(path).open('rb') as stream:
        for chunk in iter(lambda: stream.read(1024 * 1024), b''):
            digest.update(chunk)
    return digest.hexdigest()


def identified(path):
    resolved = Path(path).resolve(strict=True)
    return {'path': str(resolved), 'sha256': sha(resolved)}


def executable(name):
    found = shutil.which(str(name))
    if not found:
        raise RuntimeError('required installed tool is missing: ' + str(name))
    return Path(found).resolve()


# Bootstrap.Unicode.isSpace uses the pinned Data.Char table, including Zs
# but excluding e.g. U+001C, U+0085 and Unicode line/paragraph separators.
SOURCE_SPACE = '\t\n\v\f\r \xa0\u1680' + ''.join(map(chr, range(0x2000, 0x200b))) + '\u202f\u205f\u3000'
GAP_SPACE = '\t\n\v\f\r '
OPERATORS = r'!#$%&*+-./:<=>?@\^|~'
BODY_TOKEN = re.compile(r'"|\{-|[' + re.escape(OPERATORS) + r']+')
# The shared raw-text validator sees comment openers even inside an operator
# run. Outside comments, pragmas and strings, only space and LF are whitespace.
SHARED_BODY_TOKEN = re.compile(r'''"|\{-|--|(?<![A-Za-z0-9_'])'|[''' +
                               re.escape(SOURCE_SPACE.replace(' ', '').replace('\n', '')) + ']')
STRING_TOKEN = re.compile(r'["\\]|[^\x20-\x7e]')
STRING_ESCAPE = re.compile(
    r"""[abfnrtv\\"'&]|\^[@-_]|[0-9]+|o[0-7]+|x[0-9A-Fa-f]+|"""
    r'NUL|SOH|STX|ETX|EOT|ENQ|ACK|BEL|DLE|DC[1-4]|NAK|SYN|ETB|CAN|SUB|ESC|DEL|'
    r'BS|HT|LF|VT|FF|CR|SO|SI|EM|FS|GS|RS|US|SP'
)
BLOCK_DELIMITER = re.compile(r'\{-|-\}')
EXPORT_DELIMITER = re.compile(r'--|\{-|[()"]')


# Use the seed compiler's generated Unicode intervals. Python's Unicode
# version and its definition of uppercase can differ from GHC Data.Char.
UNICODE_SOURCE = ROOT / 'libraries/mlf-foundation/Bootstrap/Unicode.hs'


@cache
def unicode_intervals(name):
    source = UNICODE_SOURCE.read_text(encoding='ascii')
    ranges = re.search(r'\b' + name + r'Ranges\s*=\s*"((?:\\[0-9]+\\&)+)"', source)
    if ranges is None:
        raise ValueError('missing Bootstrap.Unicode table: ' + name)
    endpoints = [int(n) for n in re.findall(r'\\([0-9]+)\\&', ranges[1])]
    # Half-open endpoints let one binary search handle both ends of a range.
    return [value + i % 2 for i, value in enumerate(endpoints)]


def unicode_member(name, char):
    return bisect_right(unicode_intervals(name), ord(char)) % 2 == 1


def block_end(text, start):
    depth = 1
    for match in BLOCK_DELIMITER.finditer(text, start + 2):
        depth += 1 if match[0] == '{-' else -1
        if depth == 0:
            return match.end()
    raise ValueError('unterminated source block comment')


def quoted_end(text, start):
    i = start + 1
    while match := STRING_TOKEN.search(text, i):
        char = match[0]
        i = match.end()
        if char == '"':
            return i
        if char != '\\':
            if not unicode_member('isPrint', char):
                raise ValueError('unescaped non-printable character in source string')
        elif i < len(text) and text[i] in GAP_SPACE:
            while i < len(text) and text[i] in GAP_SPACE:
                i += 1
            if not text.startswith('\\', i):
                raise ValueError('source string gap must end with backslash')
            i += 1
        else:
            escape = STRING_ESCAPE.match(text, i)
            if escape is None:
                raise ValueError('invalid source string escape')
            token = escape[0]
            if token[0] in '0123456789ox':
                base = {'o': 8, 'x': 16}.get(token[0], 10)
                digits = token if base == 10 else token[1:]
                digits = digits.lstrip('0') or '0'
                if len(digits) > 8 or int(digits, base) > 0x10ffff:
                    raise ValueError('character escape out of range')
            i = escape.end()
    raise ValueError('unterminated source string')


def line_directive(text, start):
    end = text.find('\n', start + 2)
    if end == -1:
        end = len(text)
    comment = text[start + 2:end].strip(SOURCE_SPACE)
    marker = None
    if comment.startswith('mlf:syntax'):
        marker = comment[len('mlf:syntax'):].strip(SOURCE_SPACE)
    return end, marker


def validate_source_text(text, boundary, markers, *, module=False):
    shared = markers == ['shared-haskell-v1']
    token = SHARED_BODY_TOKEN if shared else BODY_TOKEN
    start = 0 if shared else boundary
    while match := token.search(text, start):
        i = match.start()
        if match[0] == '"':
            start = quoted_end(text, i)
        elif match[0] == '{-':
            if text.startswith('{-#', i):
                if i >= boundary:
                    raise ValueError('source pragma must occur in the prologue')
                end = text.find('#-}', i + 3)
                if end < 0:
                    raise ValueError('unterminated source pragma')
                start = end + 3
            else:
                start = block_end(text, i)
        elif match[0].startswith('--'):
            if shared and i + 2 < len(text) and text[i + 2] not in ' \n':
                raise ValueError('shared line comments require a space after --')
            start, marker = line_directive(text, i)
            if i >= boundary and marker is not None:
                raise ValueError('source syntax marker must occur in the prologue')
        elif match[0] == "'":
            # Apostrophes in identifiers are ordinary. A separate apostrophe
            # token (including a quoted Char) is outside the shared grammar.
            if module:
                raise ValueError("token is outside shared-haskell-v1: '")
            start = match.end()
        elif shared:
            raise ValueError('shared source requires LF and spaces-only whitespace')
        else:
            start = match.end()


def source_trivia(text, i):
    """Return real comment directives and the offset of the next source token."""
    markers, pragmas = [], []
    while i < len(text):
        if text[i] in SOURCE_SPACE:
            i += 1
        elif text.startswith('--', i):
            i, marker = line_directive(text, i)
            if marker is not None:
                markers.append(marker)
        elif text.startswith('{-', i):
            end = block_end(text, i)
            if text.startswith('{-#', i):
                pragmas.append(text[i:end])
            i = end
        else:
            break
    return markers, pragmas, i


def source_prologue_markers(text, *, strict=False):
    """Read leading directives. Receipt verification also rejects misplaced directives."""
    try:
        markers, _, start = source_trivia(text, 0)
    except ValueError:
        if strict:
            raise
        return []
    if strict:
        validate_source_text(text, start, markers)
    return markers


def identifier_char(char):
    return char in "_'" or (char.isalnum() if char.isascii() else unicode_member('isAlphaNum', char))


def keyword_at(text, start, word):
    end = start + len(word)
    return text.startswith(word, start) and (end == len(text) or not identifier_char(text[end]))


def qualified_module_name(text, start, profile):
    components = []
    while start < len(text):
        first = text[start]
        upper = 'A' <= first <= 'Z' if first.isascii() else unicode_member('isUpper', first)
        if not upper:
            break
        end = start + 1
        while end < len(text) and identifier_char(text[end]):
            end += 1
        name = text[start:end]
        if name in ('True', 'False'):
            raise ValueError('reserved word in source module name: ' + name)
        if not name.isascii():
            raise ValueError('source module name must be ASCII')
        components.append(name)
        _, _, dot = source_trivia(text, end)
        if not text.startswith('.', dot):
            return '.'.join(components), end
        _, _, start = source_trivia(text, dot + 1)
        if dot != end or start != dot + 1:
            raise ValueError('qualified names must not contain whitespace')
    raise ValueError('missing source module name')


APPROVED_EXTENSIONS = {
    'NoImplicitPrelude', 'NoMonomorphismRestriction', 'RankNTypes', 'KindSignatures',
    'FlexibleContexts', 'FlexibleInstances', 'MultiParamTypeClasses', 'OverloadedStrings',
}
OPTIONAL_APPROVED_EXTENSIONS = {'TupleSections'}
ALLOWED_EXTENSIONS = APPROVED_EXTENSIONS | OPTIONAL_APPROVED_EXTENSIONS


def pragma_extensions(pragma):
    if not pragma.endswith('#-}'):
        return ['']
    raw = pragma[3:-3].strip(SOURCE_SPACE)
    if raw.startswith(('LANGUAGE ', 'LANGUAGE\n')):
        return [name.strip(SOURCE_SPACE) for name in raw[8:].split(',')]
    return ['']


def inspect_source(path, text, *, module=False):
    markers, pragmas, start = source_trivia(text, 0)
    if str(path).endswith('.hs') and markers != ['shared-haskell-v1']:
        raise ValueError('.hs source requires a shared-haskell-v1 marker in the prologue')
    if len(markers) > 1:
        raise ValueError('duplicate source syntax marker')
    profile = markers[0] if markers else 'mlf-haskell-v1'
    if profile == 'legacy-emlf-v1':
        raise ValueError('legacy-emlf-v1 is retired; use mlf-haskell-v1 or shared-haskell-v1')
    if profile not in ('shared-haskell-v1', 'mlf-haskell-v1'):
        raise ValueError('unknown source syntax profile')
    extensions = [name for pragma in pragmas for name in pragma_extensions(pragma)]
    if profile == 'shared-haskell-v1':
        unique = set(extensions)
        if (len(extensions) != len(unique)
                or not APPROVED_EXTENSIONS.issubset(unique)
                or not unique.issubset(ALLOWED_EXTENSIONS)):
            raise ValueError('shared-haskell-v1 requires exactly the approved LANGUAGE extension set')
    else:
        if not all(name in ALLOWED_EXTENSIONS for name in extensions):
            raise ValueError('unsupported LANGUAGE pragma in mlf-haskell-v1')
        if any(extensions.count(name) > 1 for name in OPTIONAL_APPROVED_EXTENSIONS):
            raise ValueError('duplicate optional LANGUAGE pragma in mlf-haskell-v1')
    validate_source_text(text, start, markers, module=module)
    return profile, start


def after_export_list(text, start):
    # Export lists can contain nested constructor/member lists or operators.
    # The header must still reach its own closing parenthesis and where.
    depth = 1
    cursor = start + 1
    while token := EXPORT_DELIMITER.search(text, cursor):
        char = token[0]
        cursor = token.end()
        if char in ('--', '{-'):
            _, _, cursor = source_trivia(text, token.start())
        elif char == '(':
            depth += 1
        elif char == ')':
            depth -= 1
            if depth == 0:
                return source_trivia(text, cursor)[2]
        else:
            raise ValueError('unexpected string in source module export list')
    raise ValueError('unterminated source module export list')


def source_imports(text, profile='mlf-haskell-v1'):
    """Scan import keywords outside comments/literals, including braced layout.

    This is an inventory lexer, not a replacement for either compiler parser.
    Unsupported/malformed import heads fail closed instead of disappearing.
    """
    code = list(text)
    index = 0
    def blank(start, end):
        for at in range(start, end):
            if code[at] != '\n':
                code[at] = ' '
    while index < len(text):
        if text.startswith('--', index):
            end = text.find('\n', index)
            end = len(text) if end < 0 else end
            blank(index, end)
            index = end
        elif text.startswith('{-', index):
            end = block_end(text, index)
            blank(index, end)
            index = end
        elif text[index] == '"':
            end = quoted_end(text, index)
            blank(index, end)
            code[index] = '"'  # Keep package-string imports distinguishable.
            index = end
        else:
            index += 1
    cleaned = ''.join(code)
    imports = []
    for token in re.finditer(r"(?<![\w'])import(?![\w'])", cleaned):
        # GHC host modules also contain FFI declarations. A foreign import
        # names a linked symbol, not a Haskell module dependency.
        if re.search(r"(?<![\w'])foreign\s+$", cleaned[:token.start()]):
            continue
        _, _, start = source_trivia(cleaned, token.end())
        if keyword_at(cleaned, start, 'qualified'):
            _, _, start = source_trivia(cleaned, start + len('qualified'))
        try:
            name, end = qualified_module_name(cleaned, start, profile)
        except ValueError as exc:
            raise ValueError('unsupported or malformed source import') from exc
        if end < len(cleaned) and cleaned[end] not in SOURCE_SPACE + ';()}':
            raise ValueError('unsupported or malformed source import')
        imports.append(name)
    return imports


def source_header(path, text, *, entry=False, allow_prelude=False):
    profile, start = inspect_source(path, text, module=True)
    if not keyword_at(text, start, 'module'):
        if entry and profile != 'shared-haskell-v1':
            return 'Main', profile
        raise ValueError('missing source module name')
    _, _, start = source_trivia(text, start + len('module'))
    name, end = qualified_module_name(text, start, profile)
    if name == 'Prelude' and not (allow_prelude and not entry and profile == 'mlf-haskell-v1'):
        raise ValueError('reserved builtin module supplied by source: Prelude')
    _, _, tail = source_trivia(text, end)
    if text.startswith('(', tail):
        tail = after_export_list(text, tail)
    if not keyword_at(text, tail, 'where'):
        raise ValueError('expected where after source module name or export list')
    if profile == 'shared-haskell-v1' and 'Prelude' in source_imports(text, profile):
        raise ValueError('legacy Prelude is outside shared-haskell-v1')
    return name, profile


def load_manifest():
    manifest = json.loads((ROOT / 'shared-sources.json').read_text())
    if manifest['format'] != 1 or manifest['source_syntax'] != 'shared-haskell-v1':
        raise RuntimeError('unsupported shared source manifest')
    modules = manifest['modules']
    names, paths = set(), set()
    for item in modules:
        name, path = item['module'], Path(item['path'])
        if name in names or path in paths or path.is_absolute() or '..' in path.parts:
            raise RuntimeError('duplicate or invalid shared module: ' + str(item))
        names.add(name)
        paths.add(path)
        source = ROOT / path
        if not source.is_file() or source.suffix != '.hs':
            raise RuntimeError('missing raw shared implementation source: ' + str(path))
        text = source.read_bytes().decode('utf-8')
        try:
            declared, _ = source_header(path, text)
        except ValueError as exc:
            raise RuntimeError(f'invalid shared source {path}: {exc}') from exc
        if declared != name:
            raise RuntimeError('module identity mismatch: ' + str(path))
        if re.search(r'^\s*import\s+(?:qualified\s+)?MLF\.Host\.', text, re.M):
            raise RuntimeError('shared implementation imports host internals: ' + str(path))
        for forbidden in ['{-# OPTIONS_GHC', '{-# LANGUAGE CPP', '#include']:
            if forbidden in text:
                raise RuntimeError('source preprocessing is forbidden: ' + str(path))
    cabal = (ROOT / 'mlf-shared.cabal').read_text()
    exposed = re.search(r'^  exposed-modules: (.+)$', cabal, re.M)
    roots = re.search(r'^  hs-source-dirs: (.+)$', cabal, re.M)
    if not exposed or not roots:
        raise RuntimeError('missing static Cabal source inventory')
    cabal_names = [x.strip() for x in exposed.group(1).split(',')]
    if len(cabal_names) != len(set(cabal_names)) or set(cabal_names) != names | {'MLF.Host.IO'}:
        raise RuntimeError('Cabal/shared manifest module inventory disagrees')
    if set(x.strip() for x in roots.group(1).split(',')) != set(manifest['source_roots']):
        raise RuntimeError('Cabal/shared manifest source roots disagree')
    if set(re.findall(r'^executable (\S+)$', cabal, re.M)) != {x['name'] for x in manifest['executables']}:
        raise RuntimeError('Cabal/shared manifest executable inventory disagrees')
    # The static package and direct builder must select the same stable wrappers,
    # not merely happen to expose executables with the same names.
    source_roots = manifest['source_roots']
    if len(source_roots) != len(set(source_roots)) or any(
            Path(value).is_absolute() or '..' in Path(value).parts or not (ROOT / value).is_dir() for value in source_roots):
        raise RuntimeError('invalid or duplicate shared source root')
    if [x.strip() for x in roots.group(1).split(',')] != source_roots:
        raise RuntimeError('Cabal/shared source root order disagrees')
    executables = manifest['executables']
    executable_names = [item['name'] for item in executables]
    if len(executable_names) != len(set(executable_names)):
        raise RuntimeError('duplicate shared executable')
    if len(re.findall(r'^executable (\S+)$', cabal, re.M)) != len(executable_names):
        raise RuntimeError('duplicate Cabal executable')
    stanzas = dict(re.findall(r'^executable (\S+)\n(.*?)(?=^executable |\Z)', cabal, re.M | re.S))
    for item in executables:
        wrapper = Path(item['wrapper'])
        if item['module'] not in names or wrapper != Path('host/ghc/app') / item['name'] / 'Main.hs':
            raise RuntimeError('invalid stable shared executable: ' + item['name'])
        stanza = stanzas[item['name']]
        dirs = re.search(r'^  hs-source-dirs: (.+)$', stanza, re.M)
        main = re.search(r'^  main-is: (.+)$', stanza, re.M)
        if not dirs or not main or Path(dirs.group(1)) / main.group(1) != wrapper:
            raise RuntimeError('Cabal executable resolves a different wrapper: ' + item['name'])
        text = (ROOT / wrapper).read_bytes().decode('utf-8')
        if not re.search(r'^import qualified ' + re.escape(item['module']) + r' as Entry$', text, re.M) or not re.search(
                r'^main = runEntry Entry\.main$', text, re.M):
            raise RuntimeError('wrapper does not select the declared shared entry: ' + item['name'])
        if any(flag not in stanza for flag in [*DEMAND_FLAGS, *executable_link_flags(item['name'], '2')]):
            raise RuntimeError('Cabal executable is missing contract flags: ' + item['name'])
    host_files = {'host/ghc/MLF/Primitive.hs', 'host/ghc/MLF/Host/Base.hs', 'host/ghc/MLF/Host/IO.hs',
                  'host/ghc/MLF/Host/Async.hs', 'host/ghc/cbits/host.c', 'runtime/mlf_process_supervisor.c'}
    host_files.update(item['wrapper'] for item in executables)
    if len(manifest['host_only']) != len(set(manifest['host_only'])) or set(manifest['host_only']) != host_files:
        raise RuntimeError('shared host-only inventory disagrees with fixed adapters and wrappers')
    library = cabal.split('\nexecutable ', 1)[0]
    for field, expected in [('other-modules', {'MLF.Primitive', 'MLF.Host.Base', 'MLF.Host.Async'}),
                            ('c-sources', {'host/ghc/cbits/host.c', 'runtime/mlf_process_supervisor.c'})]:
        match = re.search(r'^  ' + field + r': (.+)$', library, re.M)
        if not match or {x.strip() for x in match.group(1).split(',')} != expected:
            raise RuntimeError('Cabal host inventory disagrees: ' + field)
    if any(flag not in library for flag in DEMAND_FLAGS):
        raise RuntimeError('Cabal library is missing demand-preserving flags')
    # Validate native module identities and source paths, including target-local
    # helper modules. Legacy guest fixtures remain outside the shared inventory.
    by_path = {(ROOT / item['path']).resolve(): item['module'] for item in modules}
    by_name = {item['module']: (ROOT / item['path']).resolve() for item in modules}
    native_paths, packages = set(), {}
    manifests = [*sorted(ROOT.glob('libraries/*/mlf-package.json')), ROOT / 'mlf-package.json',
                 ROOT / 'tests/mlf-package.json', ROOT / 'tests/shared/mlf-package.json', ROOT / 'testing/mlf-package.json', ROOT / 'testing/tools/mlf-package.json']
    for path in manifests:
        data = json.loads(path.read_text())
        packages[path.resolve()] = data
        maps = [data.get('library', {}).get('modules', {})]
        for target in data.get('executables', {}).values():
            maps.append(target.get('modules', {}))
            main = (path.parent / target['main']).resolve()
            if main.suffix == '.hs':
                if main not in by_path:
                    raise RuntimeError('native executable is outside shared inventory: ' + str(main))
                native_paths.add(main)
        for mapping in maps:
            for name, value in mapping.items():
                source = (path.parent / value).resolve()
                if source.suffix == '.hs':
                    if by_name.get(name) != source:
                        raise RuntimeError('native/shared module path disagrees: ' + name)
                    native_paths.add(source)
    if native_paths != set(by_path):
        raise RuntimeError('native/shared closed module inventories disagree')
    for item in executables:
        path = ROOT / ('tests/shared/mlf-package.json' if item.get('role') == 'direct-test' else 'mlf-package.json')
        target = packages[path.resolve()].get('executables', {}).get(item['name'])
        if target is None or (path.parent / target['main']).resolve() != by_name[item['module']]:
            raise RuntimeError('native/shared executable entry disagrees: ' + item['name'])
    def visible_modules(path, selected=None):
        # Match Package.Manifest.visible/visibleWith: imports can name this
        # package's library and selected DIRECT dependency libraries only.
        # Transitive packages participate in builds, not import visibility.
        data = packages[path]
        result = set(data.get('library', {}).get('modules', {}))
        for name, dependency in data.get('dependencies', {}).items():
            if selected is None or name in selected:
                child = (path.parent / dependency['path'] / 'mlf-package.json').resolve()
                if child not in packages:
                    raise RuntimeError('native shared dependency outside inventory: ' + str(child))
                result.update(packages[child].get('library', {}).get('modules', {}))
        return result
    for path, data in packages.items():
        own = data.get('library', {}).get('modules', {})
        checks = [(visible_modules(path), own)]
        for target in data.get('executables', {}).values():
            selected = target.get('dependencies', data.get('dependencies', {}))
            if len(selected) != len(set(selected)):
                raise RuntimeError('native target selects a duplicate dependency')
            if not set(selected).issubset(data.get('dependencies', {})):
                raise RuntimeError('native target selects an undeclared dependency')
            # The library was checked above against its own direct dependencies;
            # a target's narrower selection only constrains its private modules.
            local = dict(target.get('modules', {}))
            main = (path.parent / target['main']).resolve()
            if main in by_path:
                local[by_path[main]] = target['main']
            available = visible_modules(path, selected) | set(local)
            checks.append((available, local))
        for available, mapping in checks:
            for name, value in mapping.items():
                source = (path.parent / value).resolve()
                if source not in by_path:
                    continue
                imports = set(re.findall(r'^\s*import\s+(?:qualified\s+)?([A-Z][\w.]*)', source.read_bytes().decode('utf-8'), re.M))
                missing = imports - available - {'MLF.Primitive'}
                if missing:
                    raise RuntimeError('native direct dependency visibility omits imports for ' + name + ': ' + ', '.join(sorted(missing)))
    return manifest


def package_inputs(dump, package_names):
    """Bind the transitive installed binary/interface closure, not just versions."""
    records = {}
    for block in re.split(r'\n---\s*\n', dump):
        fields, active = {}, None
        for line in block.splitlines():
            match = re.match(r'^([\w-]+):\s*(.*)$', line)
            if match:
                active = match.group(1)
                fields[active] = match.group(2)
            elif active and line[:1].isspace():
                fields[active] += ' ' + line.strip()
        if fields.get('id'):
            records[fields['id']] = fields
    pending = []
    for name in package_names:
        matches = [identifier for identifier, record in records.items() if record.get('name') == name]
        if len(matches) != 1:
            raise RuntimeError('expected one global installed package: ' + name)
        pending += matches
    selected, files = {}, {}
    while pending:
        identifier = pending.pop()
        if identifier in selected:
            continue
        record = records.get(identifier)
        if record is None:
            raise RuntimeError('missing transitive installed dependency: ' + identifier)
        selected[identifier] = record
        roots = shlex.split(record.get('pkgroot', ''))
        if len(roots) != 1:
            raise RuntimeError('missing installed package root: ' + identifier)
        record = {key: value.replace('${pkgroot}', roots[0]) for key, value in record.items()}
        pending += shlex.split(record.get('depends', ''))
        for directory in shlex.split(record.get('import-dirs', '')):
            path = Path(directory)
            if not path.is_dir():
                raise RuntimeError('missing package interface directory: ' + directory)
            for suffix in ['*.hi', '*.dyn_hi']:
                for file in path.rglob(suffix):
                    files[str(file.resolve())] = sha(file)
        directories = set(shlex.split(record.get('library-dirs', '')) + shlex.split(record.get('dynamic-library-dirs', '')))
        for directory in directories:
            if not Path(directory).is_dir():
                raise RuntimeError('missing package library directory: ' + directory)
        for library in shlex.split(record.get('hs-libraries', '')):
            found = set()
            for directory in directories:
                found.update(file.resolve() for file in Path(directory).glob('lib' + library + '*') if file.is_file())
            if not found:
                raise RuntimeError('missing installed package library: ' + library)
            for file in found:
                files[str(file)] = sha(file)
    if not files:
        raise RuntimeError('installed package closure has no binary/interface inputs')
    return {'packages': sorted(selected), 'files': files}


def toolchain_inputs(ghc, libdir, ghc_info, cc):
    # Official bindists expose a shell launcher. Bind its actual compiler and
    # package-tool binaries as well, plus their loaded shared-library closure.
    private_bin = libdir.parent / 'bin'
    actual_ghc = private_bin / ('ghc-' + GHC_VERSION)
    if not actual_ghc.is_file():
        raise RuntimeError('cannot identify actual GHC bindist executable: ' + str(actual_ghc))
    paths = {ghc.resolve(), cc.resolve(), actual_ghc.resolve()}
    paths.update(p.resolve() for p in private_bin.iterdir() if p.is_file())
    for key, command in re.findall(r'\("([^"\n]*command)","([^"\n]*)"\)', ghc_info):
        # This driver uses GHC's native code generator, never the optional LLVM/JS tools.
        if key.startswith(('LLVM ', 'JavaScript ')) or (sys.platform == 'darwin' and key == 'windres command'):
            continue
        words = shlex.split(command)
        if words and not words[0].startswith('$'):
            paths.add(executable(words[0]))
    # GCC invokes these private subprograms rather than the driver itself.
    for program in ['cc1', 'as', 'ld', 'collect2']:
        value = subprocess.check_output([cc, '-print-prog-name=' + program], text=True).strip()
        if value and Path(value).is_file():
            paths.add(Path(value).resolve())
        elif value and shutil.which(value):
            paths.add(executable(value))
    if sys.platform == 'darwin':
        return darwin_toolchain_inputs(paths, actual_ghc, libdir)
    if sys.platform != 'linux':
        raise RuntimeError('this qualified direct build driver currently records Linux toolchains only')
    for path in list(paths):
        # ldd is used only on the installed trusted compiler/toolchain binaries.
        with path.open('rb') as stream:
            is_elf = stream.read(4) == b'\x7fELF'
        if not is_elf:
            continue
        result = subprocess.run(['ldd', str(path)], capture_output=True, text=True)
        if result.returncode and 'not a dynamic executable' not in result.stderr + result.stdout:
            raise RuntimeError('cannot identify dynamic toolchain dependencies: ' + str(path))
        if 'not found' in result.stdout:
            raise RuntimeError('missing dynamic toolchain dependency: ' + str(path))
        for match in re.findall(r'(?:=>\s+|^\s*)(/[^\s]+)', result.stdout, re.M):
            paths.add(Path(match).resolve(strict=True))
    return {'actual_ghc': identified(actual_ghc), 'files': {str(path): sha(path) for path in sorted(paths)}}



def darwin_load_commands(path, lipo):
    """Keep each compatible Mach-O slice's load commands and rpaths separate."""
    slices = subprocess.run([str(lipo), '-archs', str(path)], capture_output=True, text=True)
    if slices.returncode:
        raise RuntimeError('lipo failed: ' + str(path) + ': ' + slices.stderr.strip())
    reported = slices.stdout.split()
    if (not reported or len(set(reported)) != len(reported) or
            set(reported) - {'arm64', 'arm64e', 'x86_64', 'x86_64h', 'i386'}):
        raise RuntimeError('malformed or unsupported Mach-O slice list: ' + str(path))
    architectures = sorted(set(reported) & {'arm64', 'arm64e'})
    if not architectures:
        raise RuntimeError('no supported Darwin toolchain slice: ' + str(path))
    # cctools treats arm64 and arm64e as distinct, not as a family selector.
    # Hash the union of both native closures when present, without inspecting
    # Intel slices or mixing the native slices' local run-path search orders.
    commands = {}
    load_kinds = {'LC_LOAD_DYLIB', 'LC_LOAD_WEAK_DYLIB', 'LC_REEXPORT_DYLIB',
                  'LC_LOAD_UPWARD_DYLIB', 'LC_LAZY_LOAD_DYLIB'}
    for architecture in architectures:
        result = subprocess.run(['/usr/bin/otool', '-arch', architecture, '-l', str(path)],
                                capture_output=True, text=True)
        if result.returncode:
            raise RuntimeError('otool failed: ' + str(path) + ': ' + result.stderr.strip())
        dependencies, rpaths = [], []
        blocks = re.split(r'(?m)^Load command \d+\s*$', result.stdout)[1:]
        if not blocks:
            raise RuntimeError('malformed Mach-O load commands: ' + str(path))
        for block in blocks:
            command = re.search(r'(?m)^\s*cmd (\S+)\s*$', block)
            if not command:
                raise RuntimeError('malformed Mach-O load command: ' + str(path))
            kind = command.group(1)
            if kind == 'LC_DYLD_ENVIRONMENT':
                raise RuntimeError('unsupported Mach-O loader environment: ' + str(path))
            if kind == 'LC_RPATH' or kind in load_kinds:
                field = 'path' if kind == 'LC_RPATH' else 'name'
                value = re.search(r'(?m)^\s*' + field + r' (.+) \(offset \d+\)\s*$', block)
                if not value:
                    raise RuntimeError('malformed Mach-O ' + kind + ': ' + str(path))
                (rpaths if kind == 'LC_RPATH' else dependencies).append(value.group(1))
        commands[architecture] = dependencies, rpaths
    return commands


def darwin_loader_path(name, loader, executable):
    for token, directory in [('@loader_path', loader.parent),
                             ('@executable_path', executable.parent)]:
        if name == token:
            return directory
        if name.startswith(token + '/'):
            return directory / name[len(token) + 1:].lstrip('/')
    if name.startswith('/'):
        return Path(name)
    # Relative paths depend on the subprocess cwd; nested @rpath is unsupported.
    # Never substitute a unique basename from an unrelated GHC/CLT installation.
    raise RuntimeError('unsupported Mach-O path: ' + name + ' from ' + str(loader))


def darwin_toolchain_inputs(initial_paths, actual_ghc, libdir):
    """Record the real Mach-O dependency closure and dyld shared-cache bytes."""
    overrides = ('DYLD_LIBRARY_PATH', 'DYLD_FRAMEWORK_PATH', 'DYLD_FALLBACK_LIBRARY_PATH',
                 'DYLD_FALLBACK_FRAMEWORK_PATH', 'DYLD_VERSIONED_LIBRARY_PATH',
                 'DYLD_VERSIONED_FRAMEWORK_PATH', 'DYLD_INSERT_LIBRARIES',
                 'DYLD_ROOT_PATH', 'DYLD_IMAGE_SUFFIX', 'DYLD_SHARED_CACHE_DIR',
                 'DYLD_SHARED_REGION')
    for name in overrides:
        if os.environ.get(name):
            raise RuntimeError('unsupported Mach-O loader environment: ' + name)
    sdk = Path(subprocess.check_output(['xcrun', '--show-sdk-path'], text=True).strip()).resolve(strict=True)
    cache_dir = Path('/System/Volumes/Preboot/Cryptexes/OS/System/Library/dyld')
    cache_map = cache_dir / 'dyld_shared_cache_arm64e.map'
    if not cache_map.is_file():
        raise RuntimeError('cannot identify Darwin shared-cache map')
    # Apple's .map has one unindented install name per image, followed by
    # indented segment rows. A prefix/substring is not proof of that image.
    cache_images = {line for line in cache_map.read_text().splitlines() if line.startswith('/')}
    if not (cache_dir / 'dyld_shared_cache_arm64e').is_file():
        raise RuntimeError('missing primary dyld shared-cache file')
    caches = sorted(p for p in cache_dir.glob('dyld_shared_cache_arm64e*') if p.is_file())
    if not caches:
        raise RuntimeError('missing dyld shared-cache files')
    paths = set(initial_paths)
    tool_paths = {}
    for name in ['clang', 'ld', 'as', 'ar', 'ranlib', 'otool', 'install_name_tool', 'lipo']:
        value = subprocess.check_output(['xcrun', '--find', name], text=True).strip()
        tool_paths[name] = Path(value).resolve(strict=True)
        paths.add(tool_paths[name])
    paths.add((sdk / 'SDKSettings.json').resolve(strict=True))
    paths.update(p.resolve() for p in caches)
    # Each executable has its own run-path stack. Keep entries with their
    # declaring image, and evaluate them only when an @rpath search reaches
    # them. GHC helpers can carry inert ELF-style $ORIGIN entries on Darwin.
    pending = [(path, path, ()) for path in sorted(paths - set(caches))]
    visited, commands, system_names = set(), {}, set()
    while pending:
        path, executable, inherited = pending.pop()
        if path not in commands:
            kind = subprocess.check_output(['/usr/bin/file', '-b', str(path)], text=True)
            commands[path] = darwin_load_commands(path, tool_paths['lipo']) if 'Mach-O' in kind else None
        if commands[path] is None:
            if path != executable:
                raise RuntimeError('Mach-O dependency is not a Mach-O image: ' + str(path))
            continue
        for architecture, (dependencies, local_rpaths) in commands[path].items():
            rpaths = tuple(dict.fromkeys([
                *((path, name) for name in local_rpaths),
                *inherited]))
            # Include the context: the same dylib can resolve @executable_path or an
            # inherited @rpath differently when loaded by another tool. Deduplicated
            # stacks also ensure dependency cycles terminate without losing inputs.
            state = (path, executable, architecture, rpaths)
            if state in visited:
                continue
            visited.add(state)
            for name in dependencies:
                if name.startswith('/usr/lib/') or name.startswith('/System/Library/'):
                    if name not in cache_images:
                        raise RuntimeError('system dylib absent from dyld cache map: ' + name)
                    system_names.add(name)
                    continue
                if name.startswith('@rpath/'):
                    candidates, dependency = [], None
                    for loader, rpath in rpaths:
                        root = darwin_loader_path(rpath, loader, executable).resolve()
                        candidate = root / name[len('@rpath/'):].lstrip('/')
                        candidates.append(candidate)
                        if candidate.exists():
                            dependency = candidate
                            break
                    if dependency is None:
                        raise RuntimeError('cannot resolve Mach-O dependency: ' + name + ' from ' +
                                           str(path) + '; searched: ' + ', '.join(map(str, candidates)))
                else:
                    dependency = darwin_loader_path(name, path, executable)
                dependency = dependency.resolve(strict=True)
                if not dependency.is_file():
                    raise RuntimeError('Mach-O dependency is not a regular file: ' + str(dependency))
                paths.add(dependency)
                pending.append((dependency, executable, rpaths))
    return {'actual_ghc': identified(actual_ghc), 'files': {str(path): sha(path) for path in sorted(paths)},
            'platform_qualification': 'Darwin Mach-O and dyld cache; experimental',
            'sdk': str(sdk), 'system_dylibs': sorted(system_names)}


def audit_inferred_interfaces(log, inputs):
    """Inspect GHC's actual schemes for every owned module, under actual flags."""
    result = {}
    blocks = re.split(r'(?m)^\[\s*\d+ of \d+\] Compiling\s+', log)
    for block in blocks[1:]:
        name = block.split(None, 1)[0]
        if name not in inputs:
            continue
        marker = 'TYPE SIGNATURES\n'
        if 'Dependent modules:' not in block or not re.search(
                r'(?m)^!!! Renamer/typechecker \[' + re.escape(name) + r'\]: finished', block):
            raise RuntimeError('missing completed inferred-interface dump for ' + name)
        if marker not in block:
            if name not in SIGNATURELESS_MODULES:
                raise RuntimeError('missing value-scheme evidence for ' + name)
            signatures = ''
        else:
            signatures = block.split(marker, 1)[1]
            signatures = re.split(r'(?m)^(?:TYPE CONSTRUCTORS|DATA CONSTRUCTORS|CLASS INSTANCES|FAMILY INSTANCES|Dependent modules:|Dependent packages:|\*\*\*)', signatures, maxsplit=1)[0]
        if re.search(r'\b(?:Num|Fractional|IsString)\b', signatures):
            raise RuntimeError('unresolved host literal overloading in shared module ' + name)
        result[name] = {'sha256': hashlib.sha256(signatures.encode()).hexdigest(),
                        'signatures': signatures, 'unresolved_literal_constraints': False}
    if set(result) != set(inputs):
        raise RuntimeError('missing actual inferred-interface audit modules')
    return result


def package_records(dump):
    # Only the output terminator and whole-record order are incidental.
    return sorted(dump.rstrip(b'\n').split(b'\n---\n'))


PREPARED_REGISTRIES = frozenset({'MLF.PreparedLibraryData', 'MLF.PreparedNativeData'})


def _normalized_root_inventory(inventory, root):
    if not isinstance(inventory, dict):
        return None
    normalized = {}
    for relative, item in inventory.items():
        if not isinstance(item, dict) or 'path' not in item or 'sha256' not in item:
            return None
        if Path(item['path']).resolve() != (root / relative).resolve():
            return None
        normalized[relative] = item['sha256']
    return normalized


def _normalized_cross_root_flags(flags, root, obj_dir=None):
    if not isinstance(flags, list):
        return None
    expected_obj = obj_dir.resolve() if obj_dir is not None else None
    seen_obj = {}
    normalized = []
    index = 0
    while index < len(flags):
        token = flags[index]
        if token in ('-odir', '-hidir'):
            if index + 1 >= len(flags) or token in seen_obj:
                return None
            actual = Path(flags[index + 1]).resolve()
            if expected_obj is not None and actual != expected_obj:
                return None
            seen_obj[token] = actual
            normalized.extend([token, '<OBJECTS>'])
            index += 2
            continue
        if token.startswith('-i') and len(token) > 2:
            include_path = Path(token[2:]).resolve()
            if not include_path.is_relative_to(root):
                return None
            normalized.append('-i<ROOT>/' + include_path.relative_to(root).as_posix())
            index += 1
            continue
        normalized.append(token)
        index += 1
    if set(seen_obj) != {'-odir', '-hidir'} or seen_obj['-odir'] != seen_obj['-hidir']:
        return None
    return normalized


def _driver_root(driver):
    if not isinstance(driver, dict) or 'path' not in driver or 'sha256' not in driver:
        return None
    path = Path(driver['path']).resolve()
    if len(path.parts) < 4 or path.parts[-3:] != ('tools', 'shared', 'build.py'):
        return None
    return path.parents[2]


def restore_module_objects(cache, receipt, sources, output):
    """Import only byte-verified module pairs from a trusted producer snapshot.

    A fresh checkout may be newer (or older) than every restored object. Select
    candidates by content first, then let GHC check dependency ABI fingerprints.
    Never import Main, which is overwritten for each executable wrapper.
    """
    if not (cache / 'receipt.json').is_file():
        return {'status': 'miss', 'reason': 'no producer receipt'}
    previous = json.loads((cache / 'receipt.json').read_text())
    if not isinstance(previous, dict) or previous.get('complete') is not True or previous.get('typecheck_only') is not False:
        raise ValueError('incomplete cached producer')
    if previous.get('ghc_jobs', 1) != receipt.get('ghc_jobs', 1):
        return {'status': 'miss', 'reason': 'changed ghc_jobs'}
    curr_prepared = receipt.get('prepared_verification')
    prev_prepared = previous.get('prepared_verification')
    prev_root = _driver_root(previous.get('build_driver'))
    curr_root = _driver_root(receipt.get('build_driver'))
    cross_root_prepared = (
        isinstance(curr_prepared, dict) and curr_prepared.get('kind') == 'prepared'
        and isinstance(prev_prepared, dict) and prev_prepared.get('kind') == 'empty'
    )
    cross_root_empty = (
        not cross_root_prepared
        and isinstance(curr_prepared, dict) and curr_prepared.get('kind') == 'empty'
        and prev_prepared == curr_prepared
        and prev_root is not None and curr_root == ROOT and prev_root != curr_root
    )
    cross_root = cross_root_prepared or cross_root_empty
    if cross_root:
        if (prev_root is None or curr_root is None or curr_root != ROOT
                or previous['build_driver']['sha256'] != receipt['build_driver']['sha256']):
            return {'status': 'miss', 'reason': 'changed build_driver'}
        compatible = ('producer_host', 'optimization', 'ghc', 'cc', 'toolchain', 'ghc_settings',
                      'ghc_info_sha256', 'package_database_sha256', 'installed_dependencies',
                      'primitive_abi', 'source_syntax', 'builtin_interface', 'frontend_semantics',
                      'manifest_sha256')
    else:
        compatible = ('producer_host', 'optimization', 'flags', 'ghc', 'cc', 'toolchain', 'ghc_settings',
                      'ghc_info_sha256', 'package_database_sha256', 'installed_dependencies', 'build_driver',
                      'configuration_inputs', 'prepared_verification', 'primitive_abi')
    for field in compatible:
        if field == 'package_database_sha256' and previous.get(field) != receipt.get(field):
            # ghc-pkg can enumerate identical package records in a different
            # order after two independent installations of the pinned bindist.
            old_dump, current_dump = cache / 'packages.txt', output / 'packages.txt'
            if (old_dump.is_file() and current_dump.is_file()
                    and sha(old_dump) == previous.get(field) and sha(current_dump) == receipt.get(field)
                    and package_records(old_dump.read_bytes()) == package_records(current_dump.read_bytes())):
                continue
        if previous.get(field) != receipt.get(field):
            return {'status': 'miss', 'reason': 'changed ' + field}
    if cross_root:
        prev_flags = _normalized_cross_root_flags(previous.get('flags'), prev_root)
        curr_flags = _normalized_cross_root_flags(receipt.get('flags'), curr_root, output / 'objects')
        if prev_flags is None or prev_flags != curr_flags:
            return {'status': 'miss', 'reason': 'changed flags'}
        for field in ('configuration_inputs', 'host_inputs'):
            prev_inv = _normalized_root_inventory(previous.get(field), prev_root)
            curr_inv = _normalized_root_inventory(receipt.get(field), curr_root)
            if prev_inv is None or prev_inv != curr_inv:
                return {'status': 'miss', 'reason': 'changed ' + field}
    prior = {**previous['resolved_modules'], **previous['resolved_host_modules']}
    if prior.keys() != sources.keys():
        return {'status': 'miss', 'reason': 'changed module inventory or source path'}
    if cross_root:
        for name in sources:
            prev_path = Path(prior[name]['path']).resolve()
            curr_path = Path(sources[name]['path']).resolve()
            if (not prev_path.is_relative_to(prev_root) or not curr_path.is_relative_to(curr_root)
                    or prev_path.relative_to(prev_root) != curr_path.relative_to(curr_root)):
                return {'status': 'miss', 'reason': 'changed module inventory or source path'}
    elif any(prior[n]['path'] != sources[n]['path'] for n in sources):
        return {'status': 'miss', 'reason': 'changed module inventory or source path'}
    copies = []
    reused = []
    for name, item in sources.items():
        if cross_root_prepared and name in PREPARED_REGISTRIES:
            continue
        if prior[name]['sha256'] != item['sha256']:
            continue
        reused.append(name)
        for suffix in ('.hi', '.o'):
            relative = Path('objects', *name.split('.')).with_suffix(suffix)
            source = cache / relative
            if source.resolve(strict=True) != source or sha(source) != previous['object_inputs'][str(relative)]:
                raise ValueError('invalid cached GHC object: ' + str(relative))
            copies.append((source, output / relative))
    for source, destination in copies:
        destination.parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(source, destination)
    return {'status': 'reused' if reused else 'miss', 'candidates': sorted(reused)}


def compiled_modules(log, expected_resolution, *, restored=()):
    seen = {}
    for name, path in re.findall(r'Compiling\s+([\w.]+)\s+\(\s*([^,\n]+),', log):
        if name not in expected_resolution:
            raise RuntimeError('GHC compiled an unlisted source module: ' + name)
        if name in seen:
            raise RuntimeError('GHC compiled duplicate module identity: ' + name)
        resolved = Path(path.strip())
        if not resolved.is_absolute():
            resolved = ROOT / resolved
        if resolved.resolve() != expected_resolution[name].resolve():
            raise RuntimeError('GHC resolved an overlay for ' + name + ': ' + str(resolved))
        seen[name] = resolved
    # GHC may also recompile a restored module when an imported ABI changes.
    missing = expected_resolution.keys() - seen.keys() - set(restored)
    if missing:
        raise RuntimeError('GHC log lacks direct-input provenance: ' + ', '.join(sorted(missing)))
    return seen


def shared_compile_commands(ghc, flags, sources, mode, incremental, jobs=1):
    # Parallel GHC retains verbose per-module diagnostics until they can be
    # printed in order. Keep the full dump serial and use the same isolated
    # type audit as a cache hit before parallel code generation.
    audit = [ghc, '--make', '-j1', '-fforce-recomp', '-v', '-ddump-types']
    if not incremental and (jobs == 1 or mode == '-fno-code'):
        return [('shared-compile', [*audit, mode, *EXHAUSTIVENESS_FLAGS, *flags, *sources])]
    audit_flags = list(flags)
    audit_dir = Path(flags[flags.index('-odir') + 1]).parent / 'type-audit'
    for flag in ('-odir', '-hidir'):
        audit_flags[audit_flags.index(flag) + 1] = str(audit_dir)
    codegen = [ghc, '--make', f'-j{jobs}']
    if not incremental:
        codegen.append('-fforce-recomp')
    return [('shared-compile', [*audit, '-fno-code', *EXHAUSTIVENESS_FLAGS, *audit_flags, *sources]),
            ('shared-codegen', [*codegen, mode, *EXHAUSTIVENESS_FLAGS, *flags, *sources])]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--ghc', default='ghc')
    parser.add_argument('--ghc-jobs', type=int, choices=(1, 2, 4), default=1,
                        help='GHC module workers for compiler and library preparation (default: 1)')
    parser.add_argument('--cc', default=os.environ.get('CC', 'cc'))
    parser.add_argument('--optimization', choices=['0', '2'], default=None)
    parser.add_argument('--build-dir', type=Path, default=ROOT / '.mlf-build/shared-ghc')
    parser.add_argument('--typecheck-only', action='store_true')
    parser.add_argument('--object-cache', type=Path, help='trusted prior GHC snapshot for a fresh incremental output')
    parser.add_argument('--bootstrap-only', action='store_true', help='low-level shared producer without recursive standard-library installation')
    parser.add_argument('--native-config', type=Path, help='explicit fixed native toolchain configuration')
    parser.add_argument('--clang', default='clang', help='Clang used by default fixed native installation')
    options = parser.parse_args()
    if options.object_cache and options.typecheck_only:
        parser.error('--object-cache cannot be combined with --typecheck-only')
    if options.optimization is None:
        options.optimization = '0' if options.bootstrap_only or options.typecheck_only else '2'
    if not options.bootstrap_only and not options.typecheck_only:
        path = ROOT / 'tools/shared/default_stdlib.py'
        module = types.ModuleType('default_stdlib')
        module.__file__ = str(path)
        exec(compile(path.read_bytes(), str(path), 'exec'), module.__dict__)
        module.build(ROOT, options)
        return
    output = options.build_dir.resolve()
    prepared = None
    if output == ROOT or ROOT.is_relative_to(output):
        # The public installer owns exactly OUTPUT/sources and authenticates it
        # before allowing sibling compiler outputs. Arbitrary ancestors remain
        # forbidden, and an ordinary empty registry cannot claim this layout.
        if ROOT != output / 'sources':
            raise RuntimeError('build directory must not contain the source checkout')
        prepared = prepared_verifier().verify(ROOT)
        if prepared.get('kind') != 'prepared':
            raise RuntimeError('compiler-at-root requires an authenticated owned source snapshot')
    output.mkdir(parents=True, exist_ok=True)
    # A new attempt invalidates an earlier success before manifest/tool discovery.
    # Failure during any preflight must never leave a complete stale receipt.
    receipt_path = output / 'receipt.json'
    receipt_path.write_text(json.dumps({'format': 1, 'complete': False,
        'phase': 'preflight', 'started': time.time()}, indent=2) + '\n')
    if prepared is None:
        prepared = prepared_verifier().verify(ROOT)
    manifest = load_manifest()
    (output / 'objects').mkdir(exist_ok=True)
    (output / 'bin').mkdir(exist_ok=True)
    ghc = executable(options.ghc)
    cc = executable(options.cc)
    version = subprocess.check_output([ghc, '--numeric-version'], text=True).strip()
    if version != GHC_VERSION:
        raise RuntimeError('qualified GHC version is ' + GHC_VERSION + '; found ' + version)
    package_tool = ghc.with_name('ghc-pkg')
    if not package_tool.exists():
        package_tool = executable('ghc-pkg')
    package_dump = subprocess.check_output([package_tool, 'dump', '--global', '--no-user-package-db'], text=True)
    (output / 'packages.txt').write_text(package_dump)
    installed_inputs = package_inputs(package_dump, PACKAGES)
    ghc_info = subprocess.check_output([ghc, '--info'], text=True)
    (output / 'ghc-info.txt').write_text(ghc_info)
    libdir = Path(subprocess.check_output([ghc, '--print-libdir'], text=True).strip())
    settings = libdir / 'settings'
    if not settings.is_file():
        raise RuntimeError('GHC toolchain settings file is missing')
    toolchain = toolchain_inputs(ghc, libdir, ghc_info, cc)
    inputs = {item['module']: {**item, **identified(ROOT / item['path'])} for item in manifest['modules']}
    configuration_paths = [ROOT / 'cabal.project', ROOT / 'mlf-shared.cabal', ROOT / 'shared-sources.json',
        *sorted(ROOT.glob('libraries/*/mlf-package.json')), ROOT / 'mlf-package.json',
        ROOT / 'tests/mlf-package.json', ROOT / 'tests/shared/mlf-package.json',
        ROOT / 'testing/mlf-package.json', ROOT / 'testing/tools/mlf-package.json']
    host_paths = [*sorted((ROOT / 'host/ghc').rglob('*.hs')), *sorted((ROOT / 'host/ghc').rglob('*.c')),
                  ROOT / 'runtime/mlf_process_supervisor.c', *sorted((ROOT / 'runtime').glob('*.h'))]
    receipt = {'format': 1, 'complete': False, 'implementation_language': 'MLF/shared-haskell-v1',
               'producer_host': 'GHC', 'source_syntax': manifest['source_syntax'],
               'orchestrator': {**identified(sys.executable), 'version': sys.version},
               'build_driver': identified(__file__), 'cabal_manifest': identified(ROOT / 'mlf-shared.cabal'),
               'primitive_abi': manifest['primitive_abi'], 'builtin_interface': manifest['builtin_interface'],
               'frontend_semantics': manifest['frontend_semantics'], 'ghc': {**identified(ghc), 'version': version},
               'cc': identified(cc), 'toolchain': toolchain, 'ghc_info_sha256': sha(output / 'ghc-info.txt'),
               'ghc_settings': identified(settings), 'installed_dependencies': installed_inputs,
               'package_database_sha256': sha(output / 'packages.txt'),
               'manifest_sha256': sha(ROOT / 'shared-sources.json'), 'optimization': options.optimization,
               'shared_inputs': inputs, 'ghc_jobs': options.ghc_jobs,
               'configuration_inputs': {str(p.relative_to(ROOT)): identified(p) for p in configuration_paths},
               'host_inputs': {str(p.relative_to(ROOT)): identified(p) for p in host_paths},
               'builtin_verification_helpers': {path: identified(ROOT / path) for path in BUILTIN_VERIFICATION_HELPERS},
               'builtin_verification': None,
               'prepared_verification': prepared,
               'prepared_verification_helper': identified(ROOT / 'tools/shared/verify_prepared_libraries.py'),
               'commands': [], 'resolved_modules': {}, 'outputs': {}, 'typecheck_only': options.typecheck_only}

    def save():
        receipt_path.write_text(json.dumps(receipt, indent=2, sort_keys=True) + '\n')

    def run(args, label):
        args = list(map(str, args))
        log = output / (label + '.log')
        entry = {'argv': args, 'cwd': str(ROOT), 'log': str(log), 'started': time.time()}
        receipt['commands'].append(entry)
        save()
        print('+ ' + ' '.join(args), flush=True)
        with log.open('w') as stream:
            result = subprocess.run(args, cwd=ROOT, stdout=stream, stderr=subprocess.STDOUT,
                                    env={**os.environ, 'GHC_ENVIRONMENT': '-'})
        entry.update(exit_code=result.returncode, seconds=time.time()-entry['started'], log_sha256=sha(log))
        save()
        if result.returncode:
            print(log.read_text()[-12000:], flush=True)
            raise RuntimeError(label + ' failed; full log: ' + str(log))
        return log.read_text()

    roots = [str((ROOT / value).resolve()) for value in manifest['source_roots']]
    flags = ['-XHaskell2010', '-package-env', '-', '-clear-package-db', '-global-package-db',
             '-no-user-package-db', '-hide-all-packages', *optimization_flags(options.optimization),
             *DEMAND_FLAGS, '-i', *['-i' + root for root in roots],
             '-odir', output / 'objects', '-hidir', output / 'objects']
    for package in PACKAGES:
        flags.extend(['-package', package])
    receipt['flags'] = list(map(str, flags))
    mode = '-fno-code' if options.typecheck_only else '-no-link'
    # This comes from GHC's actual compilation progress, not just input hashing.
    # All units are forced above, so stale .hi files cannot supply this proof.
    expected_resolution = {name: Path(item['path']) for name, item in inputs.items()}
    expected_resolution.update({name: ROOT / path for name, path in {
        'MLF.Primitive': 'host/ghc/MLF/Primitive.hs',
        'MLF.Host.Base': 'host/ghc/MLF/Host/Base.hs',
        'MLF.Host.Async': 'host/ghc/MLF/Host/Async.hs',
        'MLF.Host.IO': 'host/ghc/MLF/Host/IO.hs'}.items()})
    if options.object_cache:
        if any((output / 'objects').iterdir()):
            raise RuntimeError('incremental bootstrap needs a fresh output object directory')
        try:
            receipt['object_cache'] = restore_module_objects(
                options.object_cache.resolve(), receipt,
                {name: identified(path) for name, path in expected_resolution.items()}, output)
        except (KeyError, ValueError, OSError, TypeError) as error:
            # Validation precedes copying. Discard any partial import after I/O failure.
            shutil.rmtree(output / 'objects')
            (output / 'objects').mkdir()
            receipt['object_cache'] = {'status': 'miss', 'reason': str(error)}
    incremental = receipt.get('object_cache', {}).get('status') == 'reused'
    commands = shared_compile_commands(ghc, flags, [ROOT / item['path'] for item in manifest['modules']],
                                       mode, incremental, options.ghc_jobs)
    label, argv = commands[0]
    log = run(argv, label)
    receipt['resolved_host_modules'] = {}
    for name, path in compiled_modules(log, expected_resolution).items():
        key = 'resolved_modules' if name in inputs else 'resolved_host_modules'
        receipt[key][name] = identified(path)
    receipt['inferred_shared_interfaces'] = audit_inferred_interfaces(log, inputs)
    if len(commands) == 2:
        label, argv = commands[1]
        restored = receipt['object_cache']['candidates'] if incremental else ()
        compiled = compiled_modules(run(argv, label), expected_resolution, restored=restored)
        if incremental:
            receipt['object_cache']['recompiled'] = sorted(compiled)
    save()
    if not options.typecheck_only:
        c_objects = []
        for label, source in [('host', ROOT / 'host/ghc/cbits/host.c'), ('supervisor', ROOT / 'runtime/mlf_process_supervisor.c')]:
            obj = output / (label + '.o')
            run([cc, '-O2', '-std=c11', '-I' + str(ROOT / 'runtime'), '-c', source, '-o', obj], 'c-' + label)
            c_objects.append(obj)
        for item in manifest['executables']:
            # Each stable wrapper has a distinct Main object; shared interfaces
            # and objects are reused without compiling an alternate source tree.
            destination = output / 'bin' / item['name']
            for suffix in ['.o', '.hi']:
                (output / 'objects' / ('Main' + suffix)).unlink(missing_ok=True)
            link_flags = executable_link_flags(item['name'], options.optimization)
            run([ghc, '--make', '-j1', *flags, *link_flags, ROOT / item['wrapper'], *c_objects, '-o', destination], 'link-' + item['name'])
            receipt['outputs'][item['name']] = identified(destination)
        emlf = output / 'bin/emlf'
        run([emlf, '--check-shared', *[ROOT / item['path'] for item in manifest['modules']]], 'shared-profile')
        identity = run([emlf, '--implementation-identity'], 'implementation-identity').strip()
        if identity != 'MLF/shared-haskell-v1 GHC':
            raise RuntimeError('unexpected implementation identity: ' + identity)
        receipt['implementation_identity'] = identity
        for item in receipt['builtin_verification_helpers'].values():
            if sha(item['path']) != item['sha256']:
                raise RuntimeError('builtin verification helper changed during build: ' + item['path'])
        # This gate only compares fresh generator stdout with the committed
        # literal. It never updates/recompiles source or trusts a previous run.
        verifier = builtin_verifier()
        verification = verifier.verify(ROOT, output / 'bin/emlf',
            output / 'bin/builtin-prelude', output / 'builtin-verification')
        receipt['builtin_verification'] = identified(verification)
        save()
    if sha(ROOT / 'shared-sources.json') != receipt['manifest_sha256']:
        raise RuntimeError('shared manifest changed during build')
    for item in inputs.values():
        if sha(item['path']) != item['sha256']:
            raise RuntimeError('shared source changed during build: ' + item['path'])
    for item in receipt['configuration_inputs'].values():
        if sha(item['path']) != item['sha256']:
            raise RuntimeError('build configuration changed during build: ' + item['path'])
    for item in receipt['host_inputs'].values():
        if sha(item['path']) != item['sha256']:
            raise RuntimeError('host source changed during build: ' + item['path'])
    for item in receipt['builtin_verification_helpers'].values():
        if sha(item['path']) != item['sha256']:
            raise RuntimeError('builtin verification helper changed during build: ' + item['path'])
    for item in receipt['outputs'].values():
        if sha(item['path']) != item['sha256']:
            raise RuntimeError('executable changed during build: ' + item['path'])
    for key in ['build_driver', 'cabal_manifest', 'orchestrator']:
        if sha(receipt[key]['path']) != receipt[key]['sha256']:
            raise RuntimeError(key + ' changed during build')
    for path, digest in toolchain['files'].items():
        if sha(path) != digest:
            raise RuntimeError('toolchain input changed during build: ' + path)
    for path, digest in installed_inputs['files'].items():
        if sha(path) != digest:
            raise RuntimeError('installed dependency changed during build: ' + path)
    if sha(settings) != receipt['ghc_settings']['sha256']:
        raise RuntimeError('GHC settings changed during build')
    receipt['object_inputs'] = {str(p.relative_to(output)): sha(p)
                              for p in sorted((output / 'objects').rglob('*')) if p.is_file()}
    if not options.typecheck_only:
        verifier.authenticate(receipt['builtin_verification'], ROOT,
            output / 'bin/emlf', output / 'bin/builtin-prelude')
    helper = receipt['prepared_verification_helper']
    if sha(helper['path']) != helper['sha256']:
        raise RuntimeError('prepared verification helper changed during build')
    prepared_verifier().authenticate(receipt['prepared_verification'], ROOT)
    receipt['complete'] = True
    save()
    print(receipt_path)


if __name__ == '__main__':
    main()
