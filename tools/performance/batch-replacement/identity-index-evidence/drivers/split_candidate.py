"""Cold multi-crate split/native build at jobs=1. Count the hosted compiler's allocations per invocation."""
import argparse
import ast
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import time

root = Path.cwd()
parser = argparse.ArgumentParser()
parser.add_argument('--output', type=Path, required=True)
parser.add_argument('--candidate', type=Path, required=True)
parser.add_argument('--order', choices=['ABBA', 'BAAB'], default='ABBA')
options = parser.parse_args()
out = options.output.resolve()
out.mkdir(parents=True, exist_ok=True)
cases = root / 'split-input'
cpu = 2
os.sched_setaffinity(0, {cpu})
manager = root / 'build-a/bin/mlfpkg'
clang = Path(shutil.which('clang')).resolve()
runner = root / 'mlf-build-runner'

def digest(p):
    with p.open('rb') as stream:
        return hashlib.file_digest(stream, 'sha256').hexdigest()

def rss_tree(pid):
    info = {}
    for f in Path('/proc').glob('[0-9]*/stat'):
        try:
            fields = f.read_bytes().rsplit(b') ', 1)[1].split()
            info[int(f.parent.name)] = (int(fields[1]), int(fields[21]))
        except (OSError, ValueError, IndexError):
            pass
    descendants = {pid}
    while True:
        added = {p for p,(parent,_) in info.items() if parent in descendants} - descendants
        if not added:
            break
        descendants.update(added)
    return sum(info.get(p,(0,0))[1] for p in descendants) * os.sysconf('SC_PAGE_SIZE')

def measure(argv, log, env):
    peak = 0
    with log.open('wb') as fp:
        t0 = time.monotonic_ns()
        with subprocess.Popen(list(map(str, argv)), env=env,cwd=cases,stdout=fp,stderr=subprocess.STDOUT) as proc:
            while True:
                pid, status, ru = os.wait4(proc.pid, os.WNOHANG)
                if pid:
                    proc.returncode = os.waitstatus_to_exitcode(status)
                    break
                peak = max(peak, rss_tree(proc.pid))
                time.sleep(.25)
        wall = (time.monotonic_ns()-t0)/1e9
    if proc.returncode:
        raise RuntimeError((argv, proc.returncode,log.read_text()[-1600:]))
    return dict(wall_s=wall,user_s=ru.ru_utime,sys_s=ru.ru_stime,
                peak_individual_rss_kib=ru.ru_maxrss,sampled_tree_peak_rss_bytes=peak)

record = {'schedule':options.order, 'cpu':cpu, 'jobs':1, 'layout':'multi', 'link_mode':'native',
          'workload_sha256':digest(cases/'workload.json'),'manager_sha256':digest(manager),
          'clang_sha256':digest(clang), 'runner_sha256':digest(runner), 'samples':[]}
product_hash = None
for idx,lane in enumerate(record['schedule']):
    folder=out/(str(idx)+lane)
    folder.mkdir()
    stats=folder/'alloc'
    stats.mkdir()
    lane_dir=root/'meter-a' if lane=='A' else options.candidate.resolve()
    executable=lane_dir/'emlf'
    wrapper=lane_dir/'measured-emlf'
    wrapper.write_text('#!/bin/sh\nexec "$(dirname "$0")/emlf" "$@" +RTS "-t$ISSUE41_STATS/$$.rts" --machine-readable -RTS\n')
    wrapper.chmod(0o755)
    env = {**os.environ,'MLF_BUILD_RUNNER':str(runner),'ISSUE41_STATS':str(stats)}
    command=[manager,'--manifest',cases/'mlf-package.json','--compiler',wrapper,'--runtime',root/'base/runtime/mlf_runtime.c',
          '--clang',clang,'--cache-dir',folder/'cache','--build-dir',folder/'build','--jobs','1','--timeout','21600',
          '--locked','build','--crate-layout','multi','--schedule','split','--link-mode','native','--target','emlf']
    row=measure(command,folder/'build.log',env)
    queries={'inferred_groups':0,'reused_groups':0}
    report=json.loads((folder/'build/build-report.json').read_text())
    assert report['complete']
    assert report['build_strategies'] == [{'target':'emlf','schedule':'split','crate-layout':'multi','link-mode':'native'}]
    assert all(row['complete'] and row['jobs']==1 and row['maximum_parallel_jobs']<=1 for row in report['scheduler_results'])
    assert all(not build['cached'] for build in report['builds'])
    for crate in report['crates']:
        for k in queries:
            queries[k]+=crate['queries'][k]
    assert queries == {'inferred_groups':7019,'reused_groups':0},queries
    files=list(stats.glob('*.rts'))
    totals=[]
    for f in files:
        raw=f.read_text()
        table=dict(ast.literal_eval(raw[raw.index('['):]))
        totals.append(int(table['bytes allocated']))
    assert totals, 'no instrumented compiler child'
    program=folder/'build/bin/emlf'
    for arguments,want in [(['--implementation-identity'],'MLF/shared-haskell-v1 native-MLF'),
                           (['--type','--expr','1 + 2'],'Int'), (['--run','--expr','printInt (40 + 2)'],'42')]:
        got=subprocess.check_output([program,*arguments],text=True).strip()
        assert got==want,(arguments,got)
    hash_now=digest(program)
    if product_hash and hash_now!=product_hash:
        raise ValueError(('native binary differs',lane,hash_now,product_hash))
    product_hash=hash_now
    row.update(index=idx,leg=lane,compiler_sha256=digest(executable),compiler_rts_processes=len(files),
               compiler_allocated_bytes=sum(totals),native_sha256=hash_now,queries=queries,
               package_report_sha256=digest(folder/'build/build-report.json'))
    record['samples'].append(row)
    (out/'receipt.json').write_text(json.dumps(record,indent=2)+'\n')
    print(row,flush=True)
record['complete']=True
(out/'receipt.json').write_text(json.dumps(record,indent=2)+'\n')
