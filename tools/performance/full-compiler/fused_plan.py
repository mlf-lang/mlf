"""Build the complete frozen import closure using the compiler's crate-plan protocol."""

from crate_workload import partition


def pack(fields):
    return ''.join(str(len(field)) + ':' + field for field in fields)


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
