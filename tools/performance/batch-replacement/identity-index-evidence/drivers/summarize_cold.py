"""Check cold-build cohorts and compare adjacent baseline and candidate legs."""
import argparse
import json
from pathlib import Path
from statistics import median

parser = argparse.ArgumentParser()
parser.add_argument('receipts', type=Path, nargs='+')
args = parser.parse_args()
reports = [json.loads(path.read_bytes()) for path in args.receipts]
orders = [r['schedule'] for r in reports]
assert set(orders) <= {'ABBA', 'BAAB'} and len(set(orders)) == len(orders)
for key in ('cpu', 'jobs', 'layout', 'link_mode', 'workload_sha256', 'manager_sha256', 'clang_sha256', 'runner_sha256'):
    assert len({report[key] for report in reports}) == 1, key
for report in reports:
    assert report['complete'] and report['schedule'] == ''.join(r['leg'] for r in report['samples'])
    assert [r['index'] for r in report['samples']] == list(range(4))
    assert report['cpu'] == 2 and report['jobs'] == 1 and report['layout'] == 'multi' and report['link_mode'] == 'native'
rows = [row for report in reports for row in report['samples']]
assert len({r['native_sha256'] for r in rows}) == 1
assert all(r['queries'] == {'inferred_groups': 7019, 'reused_groups': 0} and r['compiler_rts_processes'] == 21 for r in rows)
assert all(len({r['compiler_sha256'] for r in rows if r['leg'] == leg}) == 1 for leg in 'AB')
for row in rows:
    row['cpu_s'] = row['user_s'] + row['sys_s']
pairs = [{r['leg']: r for r in rows[i:i+2]} for i in range(0, len(rows), 2)]
result = {}
for field in ('wall_s', 'cpu_s', 'compiler_allocated_bytes', 'peak_individual_rss_kib', 'sampled_tree_peak_rss_bytes'):
    baseline, candidate = (median(row[field] for row in rows if row['leg'] == leg) for leg in 'AB')
    result[field] = {
        'median_a': baseline,
        'median_candidate': candidate,
        'median_change_pct': 100 * (candidate / baseline - 1),
        'adjacent_change_pct': [100 * (pair['B'][field] / pair['A'][field] - 1) for pair in pairs],
    }
print(json.dumps({'orders': orders, 'native_sha256': rows[0]['native_sha256'], 'statistics': result}, indent=2))
