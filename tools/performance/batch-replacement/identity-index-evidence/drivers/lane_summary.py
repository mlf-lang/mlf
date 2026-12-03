"""Summarize measured-process affinity and cumulative sampled CPU18 time by trial side."""
import argparse
import json
from pathlib import Path
from statistics import median
import tarfile

parser = argparse.ArgumentParser()
parser.add_argument('host', type=Path)
parser.add_argument('--candidate', default='meter-f')
parser.add_argument('--cold-receipt', type=Path, help='add host observations for each timed cold package build')
args = parser.parse_args()
rows = [json.loads(r) for r in args.host.read_text().splitlines()]
by_side = {'all': [], 'A': [], 'candidate': []}
windows = {}
if args.cold_receipt:
    record = json.loads(args.cold_receipt.read_bytes())
    with tarfile.open(args.cold_receipt.parent / 'raw.tar.gz') as raw:
        report_times = {Path(m.name).parts[-3]: m.mtime for m in raw if m.name.endswith('/build/build-report.json')}
    for sample in record['samples']:
        label = str(sample['index']) + sample['leg']
        end = report_times[label]
        windows[label] = (end - sample['wall_s'], end)
        by_side[label] = []
for first, last in zip(rows, rows[1:]):
    delta = [b-a for a,b in zip(first['cpu_ticks']['cpu18'], last['cpu_ticks']['cpu18'])]
    item = (delta, first['frequency_khz']['2'], first['load_1m_5m_15m'][0])
    by_side['all'].append(item)
    for label, (start, end) in windows.items():
        if start <= first['utc'] and last['utc'] <= end:
            by_side[label].append(item)
    for side, binary in [('A','meter-a'), ('candidate',args.candidate)]:
        masks = [key for key in first['local_compiler_masks'] if key.startswith(binary + '/emlf ')]
        if masks:
            assert masks == [binary + '/emlf [2]'], masks
            by_side[side].append(item)
summary = {}
for label, intervals in by_side.items():
    if not intervals:
        continue
    totals = [sum(d[i] for d,_,_ in intervals) for i in range(8)]
    ticks = sum(totals)
    summary[label] = {
        'intervals': len(intervals),
        'cpu18_nice_pct': 100*totals[1]/ticks,
        'cpu18_user_system_pct': 100*(totals[0]+totals[2])/ticks,
        'cpu18_busy_pct': 100*(1-(totals[3]+totals[4])/ticks),
        'cpu18_max_interval_nice_pct': max(100*d[1]/sum(d) for d,_,_ in intervals if sum(d)),
        'cpu2_median_khz': median(f for _,f,_ in intervals),
        'host_load1_median': median(load for _,_,load in intervals),
        'host_load1_range': [min(load for _,_,load in intervals), max(load for _,_,load in intervals)]}
print(json.dumps(summary,indent=2))
