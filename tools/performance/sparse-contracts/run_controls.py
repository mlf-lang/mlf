#!/usr/bin/env python3
"""Sparse source contract selection against explicit named fixtures and the v7 query-key model."""
from pathlib import Path
import argparse, sys, types

ROOT=Path(__file__).resolve().parents[3]
HERE=Path(__file__).resolve().parent
sys.path.insert(0, str(ROOT / 'tools/testing'))
from receipt_selection import select


def main():
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('--producer',type=Path,required=True)
    p.add_argument('--source',type=Path,default=ROOT)
    p.add_argument('--output',type=Path,required=True)
    a=p.parse_args()
    options = ('0', '2')
    chosen = select('owned-source-context/', options)
    optimizations = options if chosen is None else (chosen,)
    out=a.output.resolve();out.mkdir(parents=True,exist_ok=False)
    hp=ROOT/'tools/performance/a1-private-index/helper.py'
    H=types.ModuleType('guard');H.__file__=str(hp);exec(compile(hp.read_bytes(),str(hp),'exec'),H.__dict__)
    direct_path=a.source.resolve()/'tools/shared/test_direct.py'
    direct=H.module(direct_path,'query_control_authentication')
    def authenticate():
        producer=a.producer.resolve()
        return direct.authenticate_build(producer/'receipt.json',producer/'bin',root=a.source.resolve())
    model_dir=HERE.parent/'source-key-builtins'
    manifest=H.load(ROOT/'shared-sources.json')
    files=[ROOT/x['path'] for x in manifest['modules']]+list((ROOT/'host/ghc').rglob('*.hs'))
    files+=[HERE/'Main.hs',Path(__file__),hp,direct_path]
    files += [model_dir/'NamedQueryControls.hs', model_dir/'NamedQueryModel.hs']
    pins={str(f):H.sha(f) for f in files}
    limits=dict(address_space_per_process_bytes=6*1024**3,disk_free_floor_bytes=5*1024**3,
        host_available_floor_bytes=3*1024**3,process_tree_rss_bytes=5*1024**3,max_work_bytes=2*1024**3,wall_seconds=600)
    record=dict(complete=False,performance_samples=0,inputs=pins,checks=[])
    save=lambda:H.save(out/'receipt.json',record)
    save()
    try:
        build_dir = ROOT / '.mlf-build'
        build_dir.mkdir(exist_ok=True)
        with H.SerialLock(build_dir):
            auth=authenticate()
            record['ordinary_object_producer']=auth;save()
            for rel in ['host/ghc/cbits/host.c','runtime/mlf_process_supervisor.c']:
                H.require(H.sha(ROOT/rel)==H.sha(a.source/rel),'unchanged borrowed C object input')
            for opt in optimizations:
                label='O'+opt;objects=out/(label+'-objects');binary=out/(label+'-binary')
                argv=[auth['ghc']['path'],'--make','-j1','-O'+opt,'-fpedantic-bottoms','-fno-state-hack',
                    '-Werror=incomplete-patterns','-Werror=incomplete-uni-patterns','-package-env','-',
                    '-i','-i'+str(HERE),'-i'+str(model_dir),*['-i'+str(ROOT/x) for x in manifest['source_roots']],
                    '-odir',objects,'-hidir',objects,HERE/'Main.hs',a.producer/'host.o',
                    a.producer/'supervisor.o','-o',binary]
                H.Runner(out,limits).run(argv,ROOT,out/(label+'-build'))
                H.Runner(out,limits).run([binary],ROOT,out/(label+'-run'))
                stdout=(out/(label+'-run/stdout')).read_text()
                H.require(stdout.startswith('PASS sparse contract selection: ') and not (out/(label+'-run/stderr')).read_bytes(),'complete independent control matrix')
                record['checks'].append({'optimization':opt,'stdout':stdout});save()
                print(stdout.strip(),flush=True)
            H.check_pins(pins);H.require(authenticate()==auth,'unchanged ordinary object producer')
            record['complete']=True;save()
    except BaseException as e:
        record['error']=repr(e);save();raise

if __name__=='__main__':main()
