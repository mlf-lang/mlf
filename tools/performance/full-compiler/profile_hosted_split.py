"""Collect or summarize user-mode CPU samples from an ordinary, single-job hosted or native split build on Linux."""
import argparse
from collections import Counter,defaultdict
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile
import time

def require(value,message):
    if not value:
        raise ValueError(message)

def read(p):
    return json.loads(p.read_bytes())

def digest(p):
    with p.open('rb') as handle:
        return hashlib.file_digest(handle,'sha256').hexdigest()

def save(p,data):
    tmp=p.with_suffix('.tmp')
    tmp.write_text(json.dumps(data,indent=2,sort_keys=True,allow_nan=False)+'\n',encoding='utf-8')
    tmp.replace(p)

def observations(lines):
    for row in lines:
        if not row.strip() or row.lstrip().startswith('#'):
            continue
        m=re.fullmatch(r'\s*(\d+)\s+[a-fA-F0-9]+\s+(.+?)\s+\(([^()]*)\)\s*',row)
        require(m is not None,'invalid perf event row '+row[:90])
        yield int(m[1]),m[2],m[3]

def action(argv):
    if '--emit' in argv:
        i=argv.index('--emit')
        require(i+1<len(argv),'missing emission mode')
        for p in argv[i+2:]:
            for component in Path(p).parts:
                if component.startswith(('library-prelude-','target-e-emlf')):
                    return argv[i+1]+'/'+component
        return argv[i+1]
    return 'package-build' if 'build' in argv[1:2] or '--manifest' in argv else ' '.join(argv[1:3])

PRODUCERS = {
    'hosted': 'MLF/shared-haskell-v1 GHC',
    'native': 'MLF/shared-haskell-v1 native-MLF',
}

def check_producer(receipt, lane):
    require(lane in PRODUCERS and receipt.get('producer') == PRODUCERS[lane],
            'reference or build does not match the selected producer')

def check_runs(ref,cold,report,tool_hashes,cpu,lane='hosted'):
    check_producer(ref, lane)
    for k in ('producer','crate_layout','source_commit','workload_sha256','tool_sha256','products','manifest_sha256','cache_hits','cache_lookups',
              'queries','dependency_modes','link_mode','schedule','targets'):
        require(k in ref and ref[k]==cold.get(k),'reference differs in '+k)
    require(ref['workload_sha256'] and ref['targets']==['emlf'] and ref['products'].get('emlf'),'expected a projected complete emlf target')
    require(cold['crate_layout']=='multi','expected a multi-crate producer')
    require(cold['schedule']=='split' and cold['link_mode']=='native' and ref.get('cache_state')==cold.get('cache_state')=='cold','expected native split cold builds')
    q=cold['queries']
    require(cold['cache_hits']==0 and cold['cache_lookups']>0 and q['reused_groups']==0 and q['inferred_groups']==q['group_count']>0,'expected an empty target cache')
    for n,k in [('emlf','compiler'),('mlfpkg','manager')]:
        require(cold['tool_sha256'][k]==tool_hashes[n],'incorrect '+n+' binary')
    require(ref.get('cpu')==cold.get('cpu')==cpu,'CPU differs between runs')
    sched=report['scheduler_results']
    require(report['complete'] and sched and all(r['complete'] and r['jobs']==r['maximum_parallel_jobs']==1 for r in sched),'missing complete single-job scheduler receipt')
    modes=Counter((r['stage'],r['mode']) for r in report['dependency_modes'])
    summary=Counter({(r['stage'],r['mode']):r['count'] for r in cold['dependency_modes']})
    require(modes==summary and modes['link','native']>0,'package dependency admissions differ')
    require(any(c['job_id']=='link-e-emlf' and c['exit_code']==0 for c in report['commands']),'missing successful emlf link')

def attribute(events,pids,paths,limit=40):
    require(len(set(paths.values()))==2 and set(paths)=={'emlf','mlfpkg'},'two distinct producer tools required')
    known={}
    for pid,seen in pids.items():
        key=int(pid);role=seen['tool']
        require(key>0 and key not in known and role in paths and seen['exe']==paths[role],'invalid observed identity')
        argv=seen['argv']
        require(bool(argv) and argv[0]==seen['exe'] and bool(seen['operation']) and action(argv)==seen['operation'],'unverified action for observed process')
        known[key]=(role,seen['operation'])
    totals=Counter();inside=Counter();aggr=defaultdict(Counter);by_action=defaultdict(Counter);groups=defaultdict(Counter);actions=Counter();missed=Counter();unobserved=Counter();outside=defaultdict(Counter);count=0
    for pid,sym,dso in events:
        count+=1
        if pid not in known:
            unobserved[dso]+=1
            if dso in paths.values():missed[dso]+=1
            continue
        role,op=known[pid]
        totals[role]+=1
        actions[role+'/'+op]+=1
        if dso!=paths[role]:
            outside[role][dso]+=1
            continue
        inside[role]+=1
        aggr[role][sym]+=1
        groups[role][sym.split('_',1)[0]]+=1
        by_action[role+'/'+op][sym]+=1
    require(all(inside[n]>0 for n in paths),'no executable samples for a producer')
    require(count==sum(totals.values())+sum(unobserved.values()),'unaccounted events')
    for role in paths:
        require(sum(aggr[role].values())==sum(groups[role].values())==inside[role] and totals[role]==inside[role]+sum(outside[role].values()),'unbalanced '+role+' counts')
    def top(counter):
        return sorted(counter.items(),key=lambda kv:(-kv[1],kv[0]))[:limit]
    return dict(total_events=count,observed_process_events=dict(totals),executable_events=dict(inside),unknown_in_executable={n:aggr[n]['[unknown]'] for n in paths},
        observed_image_without_pid=dict(missed),other_process_events=sum(unobserved.values()),other_process_images=top(unobserved),outside_executable={n:top(outside[n]) for n in paths},
        operations=dict(actions),symbols={k:top(v) for k,v in aggr.items()},symbol_prefixes={k:top(v) for k,v in groups.items()},symbols_by_operation={k:top(v) for k,v in by_action.items()})

def summarize(o):
    data,pid_file,cold_file,report_file=o.data,o.pids,o.cold,o.report
    ref,cold=read(o.reference),read(cold_file)
    paths={'emlf':str(o.compiler.resolve(strict=True)),'mlfpkg':str(o.manager.resolve(strict=True))}
    hashes={k:digest(Path(p)) for k,p in paths.items()}
    require(digest(report_file)==cold['package_report_sha256'],'package report hash differs')
    lane = getattr(o, 'producer', 'hosted')
    check_runs(ref,cold,read(report_file),hashes,o.cpu,lane)
    with tempfile.TemporaryFile(mode='w+t',encoding='utf-8') as f:
        subprocess.run([o.perf,'script','--no-demangle','-i',data,'-F','pid,ip,sym,dso'],stdout=f,check=True)
        f.seek(0)
        counts=attribute(observations(f),read(pid_file),paths)
    compiler_kind = 'GHC-hosted' if lane == 'hosted' else 'MLF-generated native'
    result={'scope':f'Sampled instruction pointers in unchanged {compiler_kind} emlf and mlfpkg executables. Unresolved symbols and samples in external images are retained separately. No inclusive caller time is inferred. Exclude the profiled run from timing comparisons.',
        'workload':cold['workload_sha256'],'products':cold['products'],'queries':cold['queries'],'dependency_modes':cold['dependency_modes'],'cpu':o.cpu,'jobs':1,
        'reference':digest(o.reference),'profiled_receipt':digest(cold_file),'package_report':digest(report_file),'observed_pids':digest(pid_file),
        'perf_data':digest(data),'perf':digest(o.perf),'tools':cold['tool_sha256'],'samples':counts}
    if lane == 'native':
        result['producer'] = PRODUCERS[lane]
    save(o.output,result)
    return result

def descendants(root):
    seen=set();todo=[root]
    while todo:
        pid=todo.pop()
        if pid in seen:continue
        seen.add(pid)
        try:todo.extend(int(v) for v in Path('/proc',str(pid),'task',str(pid),'children').read_text().split())
        except (FileNotFoundError,ProcessLookupError):pass
    return seen

def record(o):
    require(sys.platform.startswith('linux') and o.cpu in os.sched_getaffinity(0),'select an available Linux CPU')
    os.sched_setaffinity(0,{o.cpu})
    check_producer(read(o.reference), getattr(o, 'producer', 'hosted'))
    dest=o.output.resolve();dest.mkdir(parents=True,exist_ok=False)
    tools={p.resolve(strict=True):k for p,k in [(o.compiler,'emlf'),(o.manager,'mlfpkg')]}
    require(len(tools)==2,'compiler and manager must be distinct')
    pid_file=dest/'pids.json';data=dest/'cpu.data';pids={}
    driver=Path(__file__).with_name('split_run.py')
    with tempfile.TemporaryDirectory(prefix='mlf-'+getattr(o, 'producer', 'hosted')+'-samples-',dir=o.scratch) as folder:
        t=Path(folder);cache=t/'cache';products=t/'products';result=t/'result'
        command=[sys.executable,'-B',driver,'--manifest',o.manifest.resolve(strict=True),'--compiler',o.compiler.resolve(strict=True),'--manager',o.manager.resolve(strict=True),
            '--runner',o.runner.resolve(strict=True),'--clang',o.clang.resolve(strict=True),'--runtime',o.runtime.resolve(strict=True),'--cpu',str(o.cpu),'--cache',cache,'--build-dir',products,'--output',result,'--cache-state','cold','--target','emlf']
        record_cmd=[o.perf,'record','-m','64','-e','cpu-clock:u','-F','199','-o',data,'--',*command]
        with (dest/'record.log').open('wb') as log:
            with subprocess.Popen(record_cmd,stdout=log,stderr=subprocess.STDOUT) as proc:
                try:
                    while proc.poll() is None:
                        for pid in descendants(proc.pid):
                            p=Path('/proc',str(pid))
                            try:
                                executable=(p/'exe').readlink()
                                if executable not in tools or str(pid) in pids:continue
                                args=[os.fsdecode(v) for v in (p/'cmdline').read_bytes().split(b'\0') if v]
                                if args:
                                    require(os.sched_getaffinity(pid)=={o.cpu},'unexpected child CPU mask')
                                    pids[str(pid)]={'tool':tools[executable],'exe':str(executable),'argv':args,'operation':action(args)}
                            except (FileNotFoundError,ProcessLookupError,PermissionError):continue
                        time.sleep(.12)
                finally:
                    if proc.poll() is None:proc.terminate()
            require(proc.returncode==0,'profiled cold build failed. Inspect record.log')
        cold=dest/'split-receipt.json';report=dest/'build-report.json'
        shutil.copyfile(result/'split-receipt.json',cold);shutil.copyfile(products/'build-report.json',report);save(pid_file,pids)
    o.cold=cold;o.pids=pid_file;o.data=data;o.report=report;o.output=dest/'profile.json'
    return summarize(o)

def main():
    p=argparse.ArgumentParser(description=__doc__);sub=p.add_subparsers(dest='mode',required=True)
    for mode in ('record','summarize'):
        q=sub.add_parser(mode)
        for k in ('perf','compiler','manager','reference','output'):
            q.add_argument('--'+k,type=Path,required=True)
        q.add_argument('--cpu',type=int,required=True)
        q.add_argument('--producer', choices=tuple(PRODUCERS), default='hosted',
                       help='provenance of both compiler tools (default: hosted)')
        for k in (('manifest','runner','clang','runtime') if mode=='record' else ('data','pids','cold','report')):
            q.add_argument('--'+k,type=Path,required=True)
        if mode=='record':q.add_argument('--scratch',type=Path)
    opt=p.parse_args();result=record(opt) if opt.mode=='record' else summarize(opt)
    print('Sampled executable instruction pointers',result['samples']['executable_events'])
if __name__=='__main__':main()
