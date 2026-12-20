"""Select package owners and dependency edges for the frozen shared compiler closure."""
import json
from pathlib import Path


def partition(source, workload, *, production_target=False, executable='emlf'):
    """Preserve package ownership and direct edges while selecting only the GHC import closure."""
    source = Path(source).resolve(strict=True)
    manifests = {}
    libraries = {}
    root_manifest = source / 'mlf-package.json'
    owned = {}
    target = {row['module']: Path(row['source']).resolve(strict=True) for row in workload['modules']}

    def read(path):
        data = json.loads(path.read_text(encoding='utf-8'))
        manifests[path] = data
        return data

    def crate(data, kind, mapping, deps, directory):
        modules = {}
        for name, relative in sorted(mapping.items()):
            if name not in target:
                continue
            path = (directory / relative).resolve(strict=True)
            if target[name] != path or name in owned:
                raise ValueError('incorrect or duplicate package ownership: ' + name)
            owned[name] = data['name']
            modules[name] = str(path)
        return {'id': '/'.join([data['name'], data['version'], kind]), 'modules': modules,
                'dependencies': [c['id'] for c in deps if c['modules']]}

    def visit(path, expected):
        path = path.resolve(strict=True)
        if path in libraries:
            return libraries[path]
        if path in manifests or not path.is_relative_to(source):
            raise ValueError(f'cyclic or nonlocal package dependency: {path}')
        data = read(path)
        if data['name'] != expected:
            raise ValueError(f'package name mismatch at {path}')
        deps = dependencies(path, data, data.get('dependencies', {}))
        row = crate(data, 'library', data['library']['modules'], deps, path.parent)
        libraries[path] = row
        return row

    def dependencies(path, data, selected):
        return [visit(path.parent / data['dependencies'][name]['path'] / 'mlf-package.json', name)
                for name in sorted(selected)]

    data = read(root_manifest)
    entry = data['executables'][executable]
    deps = dependencies(root_manifest, data, entry.get('dependencies', data['dependencies']))
    mapping = {**entry.get('modules', {}), workload['entry']: entry['main']}
    root_kind = ('target-' if production_target else 'target-e-') + executable
    root = crate(data, root_kind, mapping, deps, source)
    if not root['modules'] or set(target) != set(owned):
        raise ValueError('package plan does not cover the entire frozen import closure')
    rows = [row for row in libraries.values() if row['modules']] + [root]
    if len(rows) < 2 or len({row['id'] for row in rows}) != len(rows):
        raise ValueError('expected multiple distinct compiler crates')
    return rows, list(manifests)
