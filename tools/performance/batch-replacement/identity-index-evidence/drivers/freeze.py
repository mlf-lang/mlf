"""Build one frozen checked input per shape, plus the compiler's complete source closure."""
import hashlib
import json
import os
from pathlib import Path
import subprocess
import sys

src, out = (Path(arg).resolve() for arg in sys.argv[1:])
sys.path[:0] = [str(src / 'tools/performance' / name) for name in ('full-compiler', 'compiler-shapes')]
import fused_plan
import generate
import prepare_workload

compiler = os.environ.get('FREEZE_EMLF', 'emlf')
out.mkdir(exist_ok=True)
builtin = str(out / 'builtin')

def run_stage(spec, prefix):
    print('checking', spec, flush=True)
    with prefix.with_suffix('.log').open('w') as log:
        subprocess.run([compiler, 'build', '--emit', 'checked', spec, '-o', prefix],
                       stdout=log, stderr=subprocess.STDOUT, check=True)
    report = json.loads(prefix.with_suffix('.queries').read_text())
    assert report['reused_groups'] == 0, (prefix, report['reused_groups'])
    return report

def digest(path):
    with path.open('rb') as stream:
        return hashlib.file_digest(stream, 'sha256').hexdigest()

def paired(prefix):
    return {str(path): digest(path) for path in (prefix.with_suffix('.mlfci'), prefix.with_suffix('.mlfco'))}

pack = fused_plan.pack
setup = out / 'setup'
setup.mkdir()
(setup / 'queries').mkdir()
fixture = setup / 'Fixture.emlf'
fixture.write_text('module Fixture where\nvalue = 42\n')
spec = setup / 'crate.spec'
spec.write_text(pack(['MLF-CRATE-1', 'issue41/builtin', '', 'false',
                      pack([pack(['Fixture', str(fixture)])]), '', str(setup / 'queries'), builtin]))
run_stage(spec, setup / 'unit')
record = {'baseline': '0be9c85e83ab3b3b851b7d5d8094d9b8eee5303d',
          'freezer_identity': subprocess.check_output([compiler, '--implementation-identity'], text=True).strip(),
          'builtin': paired(Path(builtin)), 'workloads': {}}

def save():
    (out / 'inputs.json').write_text(json.dumps(record, indent=2) + '\n')

cases = generate.generate_cells(out / 'cases', [('dependency_chain', 512),
    ('queued_callback_let_chain', 128), ('wide_case', 96), ('recursive_ring', 64)])
for case in cases:
    case_dir = Path(case['source']).parent
    (case_dir / 'queries').mkdir()
    spec = case_dir / 'crate.spec'
    spec.write_text(pack(['MLF-CRATE-1', 'issue41/' + case['id'], 'Main', 'false',
                          pack([pack(['Main', case['source']])]), pack([builtin + '.mlfci']),
                          str(case_dir / 'queries'), builtin]))
    prefix = case_dir / 'unit'
    report = run_stage(spec, prefix)
    record['workloads'][case['id']] = {'interface': str(prefix) + '.mlfci', 'files': paired(prefix),
        'source_sha256': case['source_sha256'], 'fresh_groups': report['inferred_groups']}
    save()

full = out / 'full'
full.mkdir()
closure = prepare_workload.freeze(src, record['baseline'])
(full / 'closure.json').write_text(json.dumps(closure, indent=2) + '\n')
groups, _ = fused_plan.partition(src, closure)
crates, _ = fused_plan.write_plan(full, groups, closure['entry'], builtin)
files = {}
fresh = 0
for crate in crates:
    prefix = Path(crate['prefix'])
    report = run_stage(prefix.parent / 'crate.spec', prefix)
    fresh += report['inferred_groups']
    files.update(paired(prefix))
record['workloads']['full-compiler'] = {'interface': str(full / 'unit.mlfci'), 'files': files,
    'modules': closure['module_count'], 'source_bytes': closure['source_bytes'],
    'crates': len(crates), 'fresh_groups': fresh}
save()
print([(name, row['fresh_groups']) for name, row in record['workloads'].items()], flush=True)
