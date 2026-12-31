"""Project a frozen emlf closure into package manifests for the production scheduler."""
import argparse
import hashlib
import json
from pathlib import Path
import shutil
import subprocess
import sys

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / 'shared'))
import manifest_toml

from crate_workload import partition, read_manifest, shared_sources_name
from prepare_workload import freeze


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def source_roots(workspace, modules):
    workspace = Path(workspace).resolve(strict=True)
    roots = set()
    for item in modules:
        path = (workspace / item['relative']).resolve(strict=True)
        suffix = Path(*item['module'].split('.')).with_suffix('.hs')
        if not path.is_relative_to(workspace) or path.parts[-len(suffix.parts):] != suffix.parts:
            raise ValueError(f'unexpected module location: {path}')
        if digest(path) != item['sha256']:
            raise ValueError(f'changed frozen module: {path}')
        roots.add(str(path.parents[len(suffix.parts) - 1]))
    return sorted(roots)


def prepare(source, output, revision):
    source = source.resolve(strict=True)
    output = output.resolve()
    if output.is_relative_to(source):
        raise ValueError('prepare the frozen package outside the source checkout')
    frozen = freeze(source, revision)
    rows, paths = partition(source, frozen)
    inputs = [str(p.relative_to(source)) for p in paths]
    inputs += [shared_sources_name(frozen), *[item['relative'] for item in frozen['modules']]]
    subprocess.run(['git', '-C', source, 'ls-files', '--error-unmatch', '--', *inputs],
                   stdout=subprocess.DEVNULL, check=True)
    subprocess.run(['git', '-C', source, 'diff', '--quiet', revision, '--', *inputs], check=True)
    return project(source, output, frozen, rows, paths)


def project(source, output, frozen, rows, paths):
    """Project an already authenticated closure, including a git-archive snapshot.

    The caller authenticates the manifest/source inventory before this operation;
    every selected source is checked again while copying. ``prepare`` retains
    its tracked-file and clean-revision checks for the standalone CLI.
    """
    source = Path(source).resolve(strict=True)
    output = Path(output).resolve()
    if output.is_relative_to(source):
        raise ValueError('prepare the frozen package outside the source checkout')
    manifests = {Path(path).resolve(strict=True): read_manifest(Path(path), frozen) for path in paths}
    ownership = {}
    for row in rows:
        package, version, kind = row['id'].split('/')
        matches = [path for path, data in manifests.items()
                   if (data['name'], data['version']) == (package, version)]
        if len(matches) != 1:
            raise ValueError(f'ambiguous manifest for {row["id"]}')
        ownership[row['id']] = matches[0]
    output.mkdir(parents=True, exist_ok=False)
    for item in frozen['modules']:
        original = Path(item['source']).resolve(strict=True)
        relative = original.relative_to(source)
        dest = output / relative
        dest.parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(original, dest)
        if digest(dest) != item['sha256']:
            raise ValueError(f'changed source {relative}')
    boundaries = []
    for row in rows:
        path = ownership[row['id']]
        data = manifests[path]
        manifest = {k: data[k] for k in ('format', 'name', 'version', 'source-syntax') if k in data}
        deps = [manifests[ownership[key]]['name'] for key in row['dependencies']]
        manifest['dependencies'] = {name: data['dependencies'][name] for name in deps}
        paths_by_module = {
            k: Path(v).resolve(strict=True).relative_to(path.parent).as_posix()
            for k, v in row['modules'].items()
        }
        if path.parent == source:
            executable = dict(data['executables']['emlf'])
            main = paths_by_module.pop(frozen['entry'])
            if main != Path(executable['main']).as_posix():
                raise ValueError('unexpected executable entry')
            executable.update(main=main, dependencies=deps, modules=paths_by_module)
            manifest['executables'] = {'emlf': executable}
        else:
            manifest['library'] = {**data['library'], 'modules': paths_by_module}
        dest = output / path.parent.relative_to(source) / 'mlf.toml'
        dest.write_bytes(manifest_toml.encode_checked(manifest))
        boundaries.append(dict(crate=row['id'], dependencies=row['dependencies'], modules=sorted(row['modules'])))
    identity = {k: frozen[k] for k in ('baseline_ref', 'module_count', 'source_bytes', 'entry')}
    identity['modules'] = [{k: m[k] for k in ('module', 'relative', 'sha256', 'bytes')}
                           for m in frozen['modules']]
    identity['crates'] = boundaries
    (output / 'workload.json').write_text(json.dumps(identity, indent=2) + '\n', encoding='utf-8', newline='\n')
    return identity


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--source', required=True, type=Path)
    parser.add_argument('--output', required=True, type=Path)
    args = parser.parse_args()
    commit = subprocess.check_output(['git', '-C', args.source, 'rev-parse', 'HEAD'], text=True).strip()
    result = prepare(args.source, args.output, commit)
    print(f'{result["module_count"]} modules in {len(result["crates"])} crates at {commit}')
