"""Build the complete frozen import closure using the compiler's crate-plan protocol."""
import json
from pathlib import Path


def pack(fields):
    return ''.join(str(len(field)) + ':' + field for field in fields)


def partition(source, workload):
    """Preserve package ownership and direct edges while selecting only the GHC import closure."""
    manifests = {}
    libraries = {}
    root_manifest = source / 'mlf-package.json'
    owned = {}
    target = {row['module']: Path(row['source']) for row in workload['modules']}

    def read(path):
        data = json.loads(path.read_text())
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
    entry = data['executables']['emlf']
    deps = dependencies(root_manifest, data, entry.get('dependencies', data['dependencies']))
    mapping = {**entry['modules'], workload['entry']: entry['main']}
    root = crate(data, 'target-e-emlf', mapping, deps, source)
    if not root['modules'] or set(target) != set(owned):
        raise ValueError('package plan does not cover the entire frozen import closure')
    rows = [row for row in libraries.values() if row['modules']] + [root]
    if len(rows) < 2 or len({row['id'] for row in rows}) != len(rows):
        raise ValueError('expected multiple distinct compiler crates')
    return rows, list(manifests)


def write_plan(out, rows, entry, builtin):
    inputs = []
    prefixes = {}
    steps = []
    crates = []
    for index, row in enumerate(rows):
        last = index == len(rows) - 1
        directory = out if last else out / 'crates' / str(index)
        (directory / 'queries').mkdir(parents=True)
        prefix = directory / 'unit'
        spec = directory / 'crate.spec'
        deps = [str(prefixes[dep]) + '.mlfci' for dep in row['dependencies']]
        modules = pack([pack([name, path]) for name, path in row['modules'].items()])
        spec.write_text(pack(['MLF-CRATE-1', row['id'], entry if last else '', 'false',
                              modules, pack([builtin + '.mlfci', *deps]),
                              str(directory / 'queries'), builtin]), encoding='utf-8')
        inputs.append(spec)
        prefixes[row['id']] = prefix
        crates.append({**row, 'prefix': str(prefix)})
        if not last:
            steps.append(pack([str(spec), str(prefix)]))
    path = out / 'build.plan'
    path.write_text(pack(['MLF-CRATE-PLAN-1', pack(steps)]), encoding='utf-8')
    return crates, [*inputs, path]


def checked_crate(crate, report, description, *, executable=False):
    """Check the independent artifact reader's module coverage and the compiler's fresh queries."""
    lines = description.splitlines()
    modules = [line.removeprefix('module ') for line in lines if line.startswith('module ')]
    if (lines[:2] != ['crate ' + crate['id'], 'interface ' + report['semantic_fingerprint']]
            or len(modules) != len(crate['modules']) or set(modules) != set(crate['modules'])):
        raise ValueError(f"published module inventory differs from planned crate {crate['id']}")
    groups = report['groups']
    if (report['format'] != 1 or report['crate'] != crate['id'] or report['reused_groups'] != 0
            or report['inferred_groups'] != len(groups) or (executable and not groups)
            or any(g['cached'] is not False or not g['members'] for g in groups)
            or len({g['id'] for g in groups}) != len(groups)):
        raise ValueError(f"incomplete fresh group inventory for {crate['id']}")
    return [{'id': group['id'], 'members': group['members']} for group in groups]
