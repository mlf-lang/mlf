"""Select package owners and dependency edges for the frozen shared compiler closure."""
import json
import tomllib
from pathlib import Path


# The two historical split endpoints in README.md and both frozen-build pins
# predate TOML. Select their input by exact revision, never by probing files.
HISTORICAL_REVISIONS = frozenset({
    '13751c08c807a64a5790381f4c14bb085f1da888',
    '67261eb15c88d3f88dc1d0906e71467cb5f3a9b3',
    '12661950e73943b1272188d3e59683650ea42fb6',
    'b58dab38143101ee877f81bdeeb403514900e07a',
})


def shared_sources_name(workload):
    return 'shared-sources.json' if workload.get('baseline_ref') in HISTORICAL_REVISIONS else 'shared-sources.toml'


def manifest_name(workload):
    return 'mlf-package.json' if workload.get('baseline_ref') in HISTORICAL_REVISIONS else 'mlf.toml'


def read_manifest(path, workload):
    with path.open('rb') as stream:
        return json.load(stream) if workload.get('baseline_ref') in HISTORICAL_REVISIONS else tomllib.load(stream)


def partition(source, workload, *, production_target=False, executable='emlf'):
    """Preserve package ownership and direct edges while selecting only the GHC import closure."""
    source = Path(source).resolve(strict=True)
    manifests = {}
    libraries = {}
    root_manifest = source / manifest_name(workload)
    owned = {}
    target = {row['module']: Path(row['source']).resolve(strict=True) for row in workload['modules']}

    def read(path):
        data = read_manifest(path, workload)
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
        return [visit(path.parent / data['dependencies'][name]['path'] / root_manifest.name, name)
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
