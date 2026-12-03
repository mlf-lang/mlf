"""Summarize a measure.py paired receipt and preserve the within-pair time variation."""
import argparse
import csv
import json
from pathlib import Path
from statistics import median
import sys

parser = argparse.ArgumentParser()
parser.add_argument('receipt', type=Path)
args = parser.parse_args()
receipt = json.loads(args.receipt.read_text())
if not receipt.get('complete') or receipt.get('mode') != 'paired':
    raise ValueError('expected a complete paired emission receipt')

writer = csv.writer(sys.stdout, lineterminator='\n')
writer.writerow(['workload', 'metric', 'median_A', 'median_B', 'median_difference_percent',
                 'adjacent_B_over_A_percent'])
for name in dict.fromkeys(row['workload'] for row in receipt['samples']):
    rows = [row for row in receipt['samples'] if row['workload'] == name]
    if ''.join(row['leg'] for row in rows) != receipt['order']:
        raise ValueError(f'incomplete order for {name}')
    if len({row['llvm_sha256'] for row in rows}) != 1:
        raise ValueError(f'emitted LLVM differs for {name}')
    for row in rows:
        row['cpu_s'] = row['user_s'] + row['sys_s']
    for key in ['wall_s', 'cpu_s', 'allocated_bytes', 'peak_rss_kib']:
        a, b = [median(row[key] for row in rows if row['leg'] == lane) for lane in 'AB']
        changes = []
        for index in range(0, len(rows), 2):
            pair = {row['leg']: row[key] for row in rows[index:index + 2]}
            changes.append(100 * (pair['B'] / pair['A'] - 1))
        writer.writerow([name, key, a, b, round(100 * (b / a - 1), 6),
                         ' '.join(f'{delta:.6f}' for delta in changes)])
