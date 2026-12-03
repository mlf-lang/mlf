"""Compare the registered test results and observable bytes in two qualification archives."""
import argparse
import hashlib
import json
from pathlib import Path
import tarfile

parser = argparse.ArgumentParser()
parser.add_argument('baseline', type=Path)
parser.add_argument('candidate', type=Path)
args = parser.parse_args()
def read_archive(path):
    out = {}
    reports = {}
    with tarfile.open(path) as t:
        # The archived baseline keeps its setup attempt and its recorded O2 run.
        # Newly generated archives contain one run under the standard output names.
        historical = any('formal-native-a2' in Path(name).parts for name in t.getnames())
        native = 'formal-native-a2' if historical else 'issue41-final-io'
        batch = 'formal-a2' if historical else 'issue41-final-controls'
        suffix = '-report2.json' if historical else '-report.json'
        report_files = {suite + suffix: suite for suite in ('io', 'batch', 'graph')}
        for m in t:
            if not m.isfile():
                continue
            p = Path(m.name)
            key = None
            if native in p.parts:
                if p.parent.name == 'programs' and p.suffix in ('.ll','.xmlf'):
                    key = 'programs/' + p.name
                elif (p.name.startswith('run-') or p.name.startswith('shape-and-semantics.')) and p.suffix in ('.stdout','.stderr'):
                    key = p.name
            if batch in p.parts and p.parent.name == 'controls-1' and p.name in ('stdout','stderr'):
                key = 'batch-' + p.name
            if p.name in report_files:
                record = json.load(t.extractfile(m))
                assert record['complete'] and record['status']=='pass' and not record['missing_ids']
                assert all(row['status']=='pass' for row in record['results'])
                suite = report_files[p.name]
                assert suite not in reports
                reports[suite] = (record['expected_ids'],[r['id'] for r in record['results']])
            if key:
                assert key not in out, key
                out[key] = t.extractfile(m).read()
    assert {k:len(v[0]) for k,v in reports.items()} == {'io':37,'batch':12,'graph':10}
    for suffix in ('.ll','.xmlf'):
        assert len([k for k in out if k.startswith('programs/') and k.endswith(suffix)]) == 18
    for suffix in ('.stdout','.stderr'):
        assert len([k for k in out if k.startswith('run-') and k.endswith(suffix)]) == 18
    return out, reports

a,tests_a = read_archive(args.baseline)
b,tests_b = read_archive(args.candidate)
assert a.keys() == b.keys(), sorted(a.keys() ^ b.keys())
assert tests_a == tests_b
assert all(a[k] == b[k] for k in a), [k for k in a if a[k]!=b[k]]
def sha(data):
    return hashlib.sha256(data).hexdigest()
print(json.dumps({'complete':True,'baseline_archive_sha256':sha(args.baseline.read_bytes()),
                  'candidate_archive_sha256':sha(args.candidate.read_bytes()),
                  'tests':{k:v[0] for k,v in tests_a.items()},
                  'identical_files':{k:sha(v) for k,v in sorted(a.items())}},indent=2))
