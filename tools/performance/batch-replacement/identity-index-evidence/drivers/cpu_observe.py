"""Record the benchmark core, its SMT sibling and the measured children's inherited CPU mask."""
import argparse
import json
import os
from pathlib import Path
import time

parser = argparse.ArgumentParser()
parser.add_argument('output', type=Path)
parser.add_argument('--until', type=Path, required=True)
parser.add_argument('--seconds', type=int, default=1200)
args = parser.parse_args()
root = Path.cwd()
topology = Path('/sys/devices/system/cpu/cpu2/topology/thread_siblings_list').read_text().strip()
cpus = [int(k) for k in topology.split(',')]
deadline = time.monotonic() + args.seconds
with args.output.open('x') as out:
    while time.monotonic() < deadline and not args.until.exists():
        row = {'utc': time.time(), 'load_1m_5m_15m': os.getloadavg(), 'cpu_ticks': {},
               'frequency_khz': {}, 'local_compiler_masks': {}}
        for line in Path('/proc/stat').read_text().splitlines():
            fields = line.split()
            if fields[0] in ['cpu' + str(c) for c in cpus]:
                row['cpu_ticks'][fields[0]] = [int(n) for n in fields[1:9]]
        for cpu in cpus:
            freq = Path(f'/sys/devices/system/cpu/cpu{cpu}/cpufreq/scaling_cur_freq')
            if freq.is_file():
                row['frequency_khz'][cpu] = int(freq.read_text())
        for f in Path('/proc').glob('[0-9]*/exe'):
            try:
                exe = Path(os.readlink(f))
                if exe.is_relative_to(root) and exe.name in ['emlf', 'mlfpkg', 'mlf-build-runner']:
                    key = f'{exe.relative_to(root)} ' + str(sorted(os.sched_getaffinity(int(f.parent.name))))
                    masks = row['local_compiler_masks']
                    masks[key] = masks.get(key, 0) + 1
            except (PermissionError, ProcessLookupError, FileNotFoundError):
                continue
        print(json.dumps(row, separators=(',', ':')), file=out, flush=True)
        time.sleep(2)
