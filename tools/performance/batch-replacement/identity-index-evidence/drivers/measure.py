"""Measure demand or serial ordinary emissions, verifying every checked input and output digest."""
import argparse
import ast
import hashlib
import json
import os
from pathlib import Path
import subprocess
import time

parser = argparse.ArgumentParser()
parser.add_argument('mode', choices=['baseline', 'diagnostic', 'paired'])
parser.add_argument('output', type=Path)
parser.add_argument('--cpu', type=int, default=2)
parser.add_argument('--workload', action='append')
parser.add_argument('--a', type=Path, default=Path('meter-a/emlf'))
parser.add_argument('--b', type=Path, default=Path('meter-b/emlf'))
parser.add_argument('--diag', type=Path, default=Path('diag/emlf'))
parser.add_argument('--block', action='append', choices=['ABBA', 'BAAB'])
args = parser.parse_args()
out = args.output.resolve()
out.mkdir(parents=True, exist_ok=True)
record = json.loads(Path('frozen/inputs.json').read_text())
cases = record['workloads']
selected = args.workload or list(cases)
os.sched_setaffinity(0, {args.cpu})

def digest(path):
    with open(path, 'rb') as stream:
        return hashlib.file_digest(stream, 'sha256').hexdigest()

def run(cmd, output, errors):
    with open(output, 'wb') as stdout, open(errors, 'wb') as stderr:
        start = time.perf_counter_ns()
        with subprocess.Popen(list(map(str, cmd)), stdout=stdout, stderr=stderr) as child:
            _, status, usage = os.wait4(child.pid, 0)
            child.returncode = os.waitstatus_to_exitcode(status)
        wall = (time.perf_counter_ns() - start) / 1e9
    if child.returncode:
        raise RuntimeError((cmd, child.returncode, Path(errors).read_text()[-1600:]))
    return {'wall_s': wall, 'user_s': usage.ru_utime, 'sys_s': usage.ru_stime,
            'peak_rss_kib': usage.ru_maxrss}

def verify_inputs():
    pins = dict(record['builtin'])
    for name in selected:
        pins.update(cases[name]['files'])
    for path, wanted in pins.items():
        assert digest(path) == wanted, path

verify_inputs()
schedule = ''.join(args.block or ['ABBA','BAAB'])
programs = {'D':args.diag.resolve(), 'A':args.a.resolve(), 'B':args.b.resolve()}
lanes = 'D' if args.mode == 'diagnostic' else 'A' if args.mode == 'baseline' else schedule
receipt = {'mode': args.mode, 'cpu': args.cpu, 'order': lanes,
           'bin_sha256': {k:digest(programs[k]) for k in set(lanes)}, 'samples': []}
def save():
    (out / 'receipt.json').write_text(json.dumps(receipt, indent=2) + '\n')

for name in selected:
    interface = cases[name]['interface']
    reference = None
    for index, lane in enumerate(lanes):
        stem = out / (name + '.' + str(index) + lane)
        llvm = out / (name + '.ll')
        errors = Path(str(stem) + '.stderr')
        stats = Path(str(stem) + '.rts')
        argv = [programs[lane], 'build', '--emit', 'llvm', '--interface', interface]
        if args.mode != 'diagnostic':
            argv += ['+RTS', '-t' + str(stats), '--machine-readable', '-RTS']
        metric = run(argv, llvm, errors)
        checksum = digest(llvm)
        if reference and checksum != reference:
            raise ValueError((name, lane, checksum, reference))
        reference = checksum
        row = {'workload': name, 'leg': lane, 'index': index, 'llvm_sha256': checksum,
               'llvm_bytes': llvm.stat().st_size}
        if args.mode == 'diagnostic':
            row['events'] = json.loads(errors.read_text().splitlines()[-1])
        else:
            raw = stats.read_text()
            values = dict(ast.literal_eval(raw[raw.index('['):]))
            row.update(metric, allocated_bytes=int(values['bytes allocated']))
        receipt['samples'].append(row)
        save()
        print(name, lane, index, row, flush=True)
verify_inputs()
receipt['complete'] = True
save()
