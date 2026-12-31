#!/usr/bin/env python3
"""Static local-source snapshot audit, not a substitute for mlfpkg lock/plan.

Mirrors Package.Manifest.sourceFiles/snapshot for local source dependencies only.
Rejects unsupported remote/released dependencies instead of inventing identities.
--write removes the obsolete local lock; normal use audits without modifying files.
"""
from __future__ import annotations
import argparse
from functools import cache
import hashlib
import json
import re
import runpy
from pathlib import Path
import tomllib


# The same source reader is used for checked receipts, the shared build
# inventory, and this package graph. A target alone may have an unnamed entry.
_source_rules = runpy.run_path(str(Path(__file__).resolve().parents[1] / 'shared/build.py'))
source_prologue_markers = _source_rules['source_prologue_markers']
source_header = _source_rules['source_header']
BUILTINS = frozenset(('MLF.Primitive',))


def strict_object(pairs):
    result = {}
    for key, value in pairs:
        if key in result:
            raise ValueError(f'duplicate JSON key: {key}')
        result[key] = value
    return result


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def read(path):
    return json.loads(path.read_text(), object_pairs_hook=strict_object)


def local(root, name):
    if not name or Path(name).is_absolute() or re.match(r'^[A-Za-z]:', name):
        raise ValueError(f'source path must be relative: {name}')
    path = (root / name).resolve()
    if not path.is_relative_to(root):
        raise ValueError(f'escaping package source: {name}')
    if not path.is_file():
        raise ValueError(f'missing source: {path}')
    return path


source_imports = _source_rules['source_imports']


def source_builtins(source, text):
    _source_rules['inspect_source'](source, text)
    return BUILTINS


def snapshot(manifest):
    base = manifest.parent.resolve()
    done, visiting, names, rows, inputs = {}, set(), {}, [], {}
    module_owners = {}
    def visit(path):
        path = path.resolve()
        if path in visiting:
            raise ValueError(f'package dependency cycle: {path}')
        if path in done:
            return done[path]
        visiting.add(path)
        value = tomllib.loads(path.read_text(encoding='utf-8'))
        if value.get('format') != 1:
            raise ValueError(f'unsupported manifest format: {path}')
        name = value['name']
        if name in names and names[name] != path:
            raise ValueError(f'duplicate package identity: {name}')
        names[name] = path
        inputs[path] = digest(path)
        dependencies = value.get('dependencies', {})
        imported = set()
        for key, dep in sorted(dependencies.items()):
            if set(dep) != {'path'}:
                raise ValueError(f'unsupported non-local dependency: {key}')
            child = visit(path.parent / dep['path'] / 'mlf.toml')
            if child['name'] != key:
                raise ValueError(f'dependency identity mismatch: {key}')
            imported.update(child.get('library', {}).get('modules', {}))
        allow_prelude = False
        if 'allow-prelude-module' in value:
            flag = value['allow-prelude-module']
            if type(flag) is not bool:
                raise ValueError(f'allow-prelude-module must be boolean: {path}')
            if flag and (name != 'mlf-base' or 'library' not in value or
                         not re.fullmatch(r'[0-9]+\.[0-9]+\.[0-9]+', str(value.get('version', '')))):
                raise ValueError(f'allow-prelude-module is reserved for mlf-base: {path}')
            allow_prelude = flag
        root = path.parent
        library = value.get('library', {}).get('modules', {})
        for module in library:
            if module in module_owners:
                raise ValueError(f'module provided by multiple packages: {module}')
            module_owners[module] = name

        @cache
        def read_source(source, entry, allow_prelude_decl=False):
            full = local(root, source)
            data = full.read_bytes()
            hashed = hashlib.sha256(data).hexdigest()
            if inputs.setdefault(full, hashed) != hashed:
                raise ValueError('source changed during audit: ' + source)
            text = data.decode('utf-8')
            declared, profile = source_header(full, text, entry=entry, allow_prelude=allow_prelude_decl)
            return declared, profile, text

        groups = [(library, set(library) | imported, None)]
        sources = set(library.values())
        for section in ('executables', 'tests'):
            for target in value.get(section, {}).values():
                if 'main' not in target:
                    continue
                private = target.get('modules', {})
                if set(private) & set(library):
                    raise ValueError(f'private module shadows package library: {path}')
                selected = target.get('dependencies', list(dependencies))
                if not set(selected) <= set(dependencies):
                    raise ValueError(f'unknown direct target dependency: {path}')
                visible = set(library) | set(private)
                for dependency in selected:
                    child = done[(root / dependencies[dependency]['path'] / 'mlf.toml').resolve()]
                    visible.update(child.get('library', {}).get('modules', {}))
                main = target['main']
                declared, _, _ = read_source(main, True)
                if declared in private or declared in library:
                    raise ValueError(f'entry module repeated in private/library modules: {main}')
                groups.append(({**private, declared: main}, visible | {declared}, declared))
                sources.update(private.values())
                sources.add(target['main'])
        for modules, visible, entry in groups:
            is_library_group = entry is None
            for module, source in modules.items():
                permit_prelude = is_library_group and allow_prelude and module == 'Prelude'
                declared, profile, text = read_source(source, module == entry, permit_prelude)
                if module in BUILTINS or (module == 'Prelude' and not (permit_prelude and profile == 'mlf-haskell-v1')):
                    raise ValueError(f'reserved builtin module supplied by source: {source}')
                if declared != module:
                    raise ValueError(f'module declaration mismatch: {source}')
                imports = source_imports(text, profile)
                unavailable = set(imports) - visible - BUILTINS
                if unavailable:
                    raise ValueError(f'{name}:{module}: undeclared direct imports {sorted(unavailable)}')
        hashes = {}
        for source in sorted(sources):
            full = local(root, source)
            hashes[str(full.relative_to(root))] = inputs[full]
        import os
        rows.append({'name':name,'version':value['version'], 'path':os.path.relpath(root,base),
                     'manifest':inputs[path], 'sources':hashes})
        done[path] = value
        visiting.remove(path)
        return value
    visit(manifest)
    if any(digest(path) != expected for path, expected in inputs.items()):
        raise ValueError('manifest or source changed during audit')
    return {'format':1, 'packages':rows}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--manifest', type=Path, default=Path('mlf.toml'))
    parser.add_argument('--write', action='store_true')
    parser.add_argument('--graph-only', action='store_true')
    args = parser.parse_args()
    result = snapshot(args.manifest.resolve())
    encoded = json.dumps(result, sort_keys=True, separators=(',', ':'), ensure_ascii=False)+'\n'
    destination = args.manifest.resolve().parent / 'mlf.lock'
    # This auditor accepts local source graphs only. Their full snapshot
    # remains build evidence, while their remote dependency set is empty.
    if args.write:
        destination.unlink(missing_ok=True)
    elif not args.graph_only and destination.exists():
        saved = read(destination)
        # JSON floats and bools must not compare as integer lock versions.
        if (not isinstance(saved, dict) or type(saved.get('format')) is not int
                or saved != {'format': 2, 'packages': []}):
            raise ValueError('lock differs from local-only dependency graph')
    print(json.dumps({'static_only':True, 'packages':len(result['packages']),
                      'source_hashes':sum(len(p['sources']) for p in result['packages']),
                      'snapshot_sha256':hashlib.sha256(encoded.encode()).hexdigest(),
                      'lock_written':False, 'native_plan_verified':False},sort_keys=True))

if __name__ == '__main__':
    main()
