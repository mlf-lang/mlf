"""Check the native gate against the two actual LLVM files and executable files."""
import argparse
import hashlib
import json
from pathlib import Path
import tarfile


def read(path):
    return json.loads(path.read_bytes())


def digest(path):
    with path.open('rb') as stream:
        return hashlib.file_digest(stream, 'sha256').hexdigest()


parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument('source', type=Path)
parser.add_argument('hosted_producer', type=Path)
parser.add_argument('output', type=Path)
args = parser.parse_args()
source = args.source.resolve()
build = source / '.mlf-build'
native = build / 'issue41-native'
framework_file = build / 'issue41-selfhost.json'
verification_file = build / 'compiler-tests/self-host/verification.json'
gate_dir = verification_file.parent
events_file = gate_dir / 'self-host.events.jsonl'
next_dir = gate_dir / 'next-stage'
ids = read(source / 'tools/release/test-suites.json')['self-host-native']['ids']
framework = read(framework_file)
assert framework['complete'] and framework['status'] == 'pass'
assert framework['expected_ids'] == ids and not framework['missing_ids']
assert [r['id'] for r in framework['results']] == ids
assert all(r['status'] == 'pass' for r in framework['results'])

verification = read(verification_file)
assert digest(events_file) == verification['self_host_cases']['sha256']
events = [json.loads(line) for line in events_file.read_text().splitlines()]
cases = [row for row in events if 'id' in row]
assert [row['id'] for row in cases] == ids and all(row['status'] == 'pass' for row in cases)
first_file = native / 'build-report.json'
second_file = next_dir / 'build-report.json'
first = read(first_file)
second = read(second_file)
assert first['complete'] and second['complete']
assert digest(first_file) == digest(gate_dir / 'candidate-build-report.json')
assert digest(first_file) == verification['candidate_artifact']['build_report_sha256']

for key, name in [('compiler', 'emlf'), ('manager', 'mlfpkg')]:
    assert first['toolchain'][key]['sha256'] == digest(args.hosted_producer / 'bin' / name)
    assert second['toolchain'][key]['sha256'] == digest(native / 'bin' / name)
assert first['toolchain']['clang']['sha256'] == second['toolchain']['clang']['sha256']
product, = (row for row in second['builds'] if row['kind'] == 'executable mlf-compiler:emlf')
assert product['cached'] is False
old_ir = Path(verification['candidate_artifact']['directory']) / 'program.ll'
new_ir = Path(second['cache_directory']) / product['key'] / 'program.ll'
fixed = verification['fixed_point']
assert fixed['reused_candidate_build'] is False
assert digest(old_ir) == digest(new_ir) == fixed['llvm_sha256']
assert digest(native / 'bin/emlf') == digest(next_dir / 'bin/emlf') == fixed['next_compiler_sha256']

summary = {
    'ids': ids, 'llvm_sha256': fixed['llvm_sha256'], 'llvm_bytes': old_ir.stat().st_size,
    'native_compiler_sha256': fixed['next_compiler_sha256'], 'native_manager_sha256': digest(native / 'bin/mlfpkg'),
    'hosted_compiler_sha256': first['toolchain']['compiler']['sha256'],
    'candidate_package_report_sha256': digest(first_file), 'next_package_report_sha256': digest(second_file),
    'events_sha256': digest(events_file), 'fresh_rebuild': True,
}
args.output.mkdir(parents=True, exist_ok=True)
result = args.output / 'summary.json'
result.write_text(json.dumps(summary, indent=2) + '\n')
with tarfile.open(args.output / 'raw.tar.gz', 'w:gz') as archive:
    archive.add(result, arcname='summary.json')
    for path in [framework_file, verification_file, events_file, first_file, second_file]:
        archive.add(path, arcname=path.relative_to(build))
print(json.dumps(summary))
