#!/usr/bin/env python3
"""Exercise compiled Int64 Patricia operations against an independent dict/set model."""
from pathlib import Path
import argparse,json,os,random,shlex,shutil,signal,subprocess,sys,types
ROOT=Path(__file__).resolve().parents[3]
sys.path.insert(0, str(ROOT/'tools/testing'))
from receipt_selection import inventory_json, select

PREFIX = 'patricia-native/'

# Fixed semantic partitions: every legacy action remains in its original order.
# The large standalone entry point exhausted Linux's unchanged 6 GiB AS limit.
BATCH_NAMES = ('map-basic', 'map-bulk', 'map-sorted', 'map-rank',
               'set-basic', 'set-sorted', 'rank-views', 'lazy-payloads')

def modes(mode):
    return ('standalone', 'installed') if mode == 'both' else (mode,)

def case_labels(mode):
    return ['ghc-good-run', 'ghc-bad-run',
            *[f'{route}-{label}-run' for route in modes(mode) for label in (*BATCH_NAMES, 'bad')]]

def fixture(batch=None):
    minimum=-(1<<63);maximum=(1<<63)-1;rng=random.Random(20261031)
    keys=[minimum,minimum+1,minimum+63,minimum+64,maximum,maximum-1,maximum-63,maximum-64,-65,-64,-63,-1,0,1,2,63,64,65,1<<32,1<<62]
    keys+=list(range(-70,71))+[rng.randrange(minimum,maximum+1) for _ in range(48)]
    entries=list(zip(keys,range(len(keys))));other=list(zip(list(reversed(keys[::3]))+[7,12345,minimum+500],range(1000,1000+len(keys[::3])+3)))
    a=dict(entries);b=dict(other);queries=[minimum,maximum,-64,-1,0,64,7,12345,1234567]
    integer=lambda n:'(readInt "'+str(n)+'")'
    pairs=lambda xs:'['+','.join('((,) '+integer(k)+' '+str(v)+')' for k,v in xs)+']'
    numbers=lambda xs:'['+','.join(integer(x) for x in xs)+']'
    definitions=['a :: IntMap Int; a = M.fromList '+pairs(entries)+';', 'b :: IntMap Int; b = M.fromList '+pairs(other)+';', 'sa = S.fromList '+numbers(keys)+';', 'sb = S.fromList '+numbers(k for k,_ in other)+';']
    actions=[];expected=[];partitions=[]
    def mark(name, used_definitions):
        partitions.append((name,len(actions),len(expected),used_definitions))
    def map_case(label,expr,model):
        actions.append('dumpMap "'+label+'" ('+expr+')');expected.extend([label,str(len(model))])
        for k,v in sorted(model.items()):expected.extend([str(k),str(v)])
    def set_case(label,expr,model):
        actions.append('dumpSet "'+label+'" ('+expr+')');expected.extend([label,str(len(model)),*map(str,sorted(model))])
    union=dict(b);union.update(a)
    combined=dict(b);combined.update({k:v*1000+b[k] if k in b else v for k,v in a.items()})
    inserted=dict(a);inserted[minimum]=17*1000+a[minimum]
    deleted={k:v for k,v in a.items() if k not in [minimum,maximum,0,1234567]}
    mark('map-basic',(0,1))
    for index,row in enumerate([('map-A','a',a),('map-B','b',b),('map-union','M.union a b',union),('map-combine','M.unionWith (\\x y -> x * 1000 + y) a b',combined),('map-intersection','M.intersection a b',{k:v for k,v in a.items() if k in b}),('map-difference','M.difference a b',{k:v for k,v in a.items() if k not in b}),('map-insertWith','M.insertWith (\\x y -> x * 1000 + y) '+integer(minimum)+' 17 a',inserted),('map-deletes','M.delete '+integer(minimum)+' (M.delete '+integer(maximum)+' (M.delete 0 (M.delete 1234567 a)))',deleted),('map-sorted','M.fromDistinctAscList '+pairs(sorted(a.items())),a)]):
        if index==4:mark('map-bulk',(0,1))
        if index==8:mark('map-sorted',())
        map_case(*row)
    mark('map-rank',(0,))
    for k in queries:
        actions.append('dumpMaybe (M.lookup '+integer(k)+' a)');expected.append(str(a[k]) if k in a else 'none')
        actions.append('dumpMaybe (M.lookupIndex '+integer(k)+' a)');expected.append(str(sorted(a).index(k)) if k in a else 'none')
    for n in [-1,0,1,len(a)//2,len(a)-1,len(a),len(a)+1]:
        actions.append('dumpPairMaybe (M.elemAt '+integer(n)+' a)')
        if 0<=n<len(a):k=sorted(a)[n];expected.extend([str(k),str(a[k])])
        else:expected.append('none')
    sa=set(a);sb=set(b)
    mark('set-basic',(2,3))
    for index,row in enumerate([('set-A','sa',sa),('set-B','sb',sb),('set-union','S.union sa sb',sa|sb),('set-intersection','S.intersection sa sb',sa&sb),('set-difference','S.difference sa sb',sa-sb),('set-sorted','S.fromDistinctAscList '+numbers(sorted(sa)),sa),('set-delete','S.delete '+integer(minimum)+' (S.delete '+integer(maximum)+' sa)',sa-{minimum,maximum})]):
        if index==5:mark('set-sorted',(2,))
        set_case(*row)
    mark('rank-views',(0,2))
    for k in queries:actions.append('printInt (if S.member '+integer(k)+' sa then 1 else 0)');expected.append('1' if k in sa else '0')
    # Exercise the new view constructors and operations through both backends,
    # independently of the legacy collection entry points above.
    view_start=len(actions)
    for k in queries:
        actions.append('dumpMaybe (Rank.mapRank '+integer(k)+' 17 (Rank.indexMap a))')
        expected.append(str(sorted(a).index(k)+17) if k in a else 'none')
        actions.append('dumpMaybe (Rank.setRank '+integer(k)+' (Rank.indexSet sa))')
        expected.append(str(sorted(sa).index(k)) if k in sa else 'none')
    for n in [-1,0,1,len(a)//2,len(a)-1,len(a),len(a)+1]:
        for expr in ['Rank.mapSelect '+integer(n)+' (Rank.indexMap a)',
                     'Rank.setSelect '+integer(n)+' (Rank.indexSet sa)']:
            actions.append('dumpMaybe ('+expr+')')
            expected.append(str(sorted(a)[n]) if 0<=n<len(a) else 'none')
    mark('lazy-payloads',(0,4,5,6))
    actions.append('printInt (Rank.mapSize (Rank.indexMap lazyMap))');expected.append('2')
    actions.append('dumpMaybe (Rank.mapSelect 0 (Rank.indexMap lazyMap))');expected.append(str(minimum))
    actions.append('dumpMaybe (Rank.mapRank '+integer(minimum)+' 0 (Rank.indexMap lazyMap))');expected.append('0')
    view_checks=len(actions)-view_start
    definitions+=['lazyMap :: IntMap Int; lazyMap = M.fromList [((,) '+integer(minimum)+' (panic "unselected-payload")),((,) '+integer(maximum)+' 17)];', 'leftMap = M.singleton '+integer(minimum)+' 5;', 'rightMap :: IntMap Int; rightMap = M.singleton '+integer(minimum)+' (panic "unselected-right");']
    for expr,value in [('M.size lazyMap',2),('M.findWithDefault 0 '+integer(maximum)+' lazyMap',17),('M.findWithDefault 0 '+integer(minimum)+' (M.union leftMap rightMap)',5),('M.findWithDefault 0 '+integer(minimum)+' (M.intersection leftMap rightMap)',5),('M.size (M.difference leftMap rightMap)',0),('M.size (M.map (\\x -> panic "unselected-map") a)',len(a))]:actions.append('printInt ('+expr+')');expected.append(str(value))
    header='''-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes, KindSignatures, FlexibleContexts, FlexibleInstances, MultiParamTypeClasses, OverloadedStrings #-}
module Main (main) where {
import MLF.Primitive;
import Bootstrap.Types;
import qualified Bootstrap.IntMap as M;
import qualified Bootstrap.IntSet as S;
import qualified Bootstrap.IntRank as Rank;
runActions :: [] (IO ()) -> IO ();
runActions xs = case xs of { [] -> ioReturn (); (:) x rest -> ioBind x (\\_ -> runActions rest) };
printNumbers :: [] Int -> IO ();
printNumbers xs = case xs of { [] -> ioReturn (); (:) x rest -> ioBind (printInt x) (\\_ -> printNumbers rest) };
printPairs :: [] ((,) Int Int) -> IO ();
printPairs xs = case xs of { [] -> ioReturn (); (:) ((,) k v) rest -> ioBind (printInt k) (\\_ -> ioBind (printInt v) (\\_ -> printPairs rest)) };
dumpMap label tree = runActions [putStrLn label, printInt (M.size tree), printPairs (M.toList tree)];
dumpSet label tree = runActions [putStrLn label, printInt (S.size tree), printNumbers (S.toList tree)];
dumpMaybe value = case value of { Nothing -> putStrLn "none"; Just x -> printInt x };
dumpPairMaybe value = case value of { Nothing -> putStrLn "none"; Just ((,) k v) -> runActions [printInt k, printInt v] };
'''
    if tuple(row[0] for row in partitions)!=BATCH_NAMES:
        raise ValueError('native fixture partition inventory changed')
    if batch is not None:
        if batch not in BATCH_NAMES:raise ValueError('unknown native fixture batch: '+str(batch))
        position=BATCH_NAMES.index(batch)
        _,action_start,output_start,used=partitions[position]
        action_stop,output_stop=(partitions[position+1][1:3] if position+1<len(partitions) else (len(actions),len(expected)))
        actions=actions[action_start:action_stop];expected=expected[output_start:output_stop]
        definitions=[definitions[index] for index in used]
    good=header+'\n'.join(definitions)+'\nmain :: IO ();\nmain = runActions ['+','.join(actions)+'];\n}\n'
    bad=header+'main :: IO (); main = ioBind (putStrLn "before") (\\_ -> printInt (M.findWithDefault 0 '+integer(minimum)+' (M.singleton '+integer(minimum)+' (panic "selected-payload"))));\n}\n'
    return good,('\n'.join(expected)+'\n').encode(),bad,{'signed_keys':len(a),'output_lines':len(expected),'map_cases':9,'set_cases':7,'index_view_checks':view_checks,'lazy_payload_checks':9,'selected_payload_error_checks':1}

def runtime_build_command(clang,source,output,cflags,runtime_source=None):
    """An explicit C input may live beside, not inside, an immutable producer."""
    runtime_source=runtime_source if runtime_source is not None else source/'runtime/mlf_runtime.c'
    return [clang,'-O2','-std=c11',*cflags,'-I'+str(source/'runtime'),'-c',runtime_source,'-o',output]

def main():
    p=argparse.ArgumentParser(description=__doc__)
    listing = '--framework-list' in sys.argv[1:]
    p.add_argument('--framework-list', action='store_true')
    p.add_argument('--producer',type=Path,required=not listing);p.add_argument('--source',type=Path,default=ROOT);p.add_argument('--output',type=Path,required=not listing);p.add_argument('--mode',choices=['standalone','installed','both'],default='standalone');p.add_argument('--clang',default='/usr/bin/clang');p.add_argument('--runtime-source',type=Path,help='Exact runtime C source; defaults to SOURCE/runtime/mlf_runtime.c');p.add_argument('--lock-dir',type=Path,default=None)
    a=p.parse_args()
    labels = case_labels(a.mode)
    exact = select(PREFIX, labels)
    planned = [exact] if exact is not None else labels
    if a.framework_list:
        print(inventory_json(PREFIX, planned))
        return
    out=a.output.resolve();out.mkdir(parents=True,exist_ok=False);source=a.source.resolve();producer=a.producer.resolve()
    runtime_source=(a.runtime_source if a.runtime_source is not None else source/'runtime/mlf_runtime.c').resolve()
    h=ROOT/'tools/performance/a1-private-index/helper.py';H=types.ModuleType('guard');H.__file__=str(h);exec(compile(h.read_bytes(),str(h),'exec'),H.__dict__);auth=H.authenticate(producer,source)
    scope=ROOT/'tools/performance/process-spawn/with_scope.py';limits=dict(address_space_per_process_bytes=6*1024**3,disk_free_floor_bytes=5*1024**3,host_available_floor_bytes=3*1024**3,process_tree_rss_bytes=5*1024**3,max_work_bytes=2*1024**3,wall_seconds=600)
    good,expected,bad,inventory=fixture();(out/'Main.hs').write_text(good);(out/'Bad.hs').write_text(bad);(out/'expected').write_bytes(expected)
    batches=[]
    for label in BATCH_NAMES:
        if not any(f'{mode}-{label}-run' in planned for mode in modes(a.mode)):
            continue
        text,wanted,_,_=fixture(label);directory=out/label;directory.mkdir()
        entry=directory/'Main.hs';entry.write_text(text);(directory/'expected').write_bytes(wanted)
        batches.append((label,entry,wanted))
    if exact is None:
        H.require(b''.join(wanted for _,_,wanted in batches)==expected,'complete partitioned model output')
    needs_standalone = any(label.startswith('standalone-') for label in planned)
    runtime_inputs=([runtime_source,*sorted((source/'runtime').glob('*.h'))] if needs_standalone else [])
    pins={str(x):H.sha(x) for x in [*runtime_inputs,Path(__file__),h,scope,ROOT/'tools/testing/receipt_selection.py',out/'Main.hs',out/'Bad.hs',out/'expected',
          *[path for _,entry,_ in batches for path in (entry,entry.parent/'expected')]]}
    record={'complete':False,'purpose':'independent Python dict/set model and hand-authored demand probes, GHC and native LLVM execution','inputs':pins,'inventory':inventory,'checks':[],'planned_checks':planned,'mode':a.mode,'performance_samples':0,'limits':limits,'native_batches':[dict(name=label,output_lines=len(wanted.splitlines())) for label,_,wanted in batches]};save=lambda:H.save(out/'receipt.json',record)
    def run(label,argv,status=0):return H.Runner(out,limits).run(argv,source,out/label,expected_exit=status)
    def check(label,binary,failure,wanted=expected):
        run(label,[binary],1 if failure else 0);stdout=(out/label/'stdout').read_bytes();stderr=(out/label/'stderr').read_bytes()
        H.require(stdout==(b'before\n' if failure else wanted),'independent raw output '+label)
        H.require(b'selected-payload' in stderr and b'unselected' not in stderr if failure else not stderr,'payload demand '+label)
        record['checks'].append(label);save()
    save()
    def _handle_sigterm(signum, _frame):
        raise SystemExit(128 + int(signum))
    prev_sigterm = signal.signal(signal.SIGTERM, _handle_sigterm) if signal.getsignal(signal.SIGTERM) == signal.SIG_DFL else None
    if a.lock_dir is None:
        lock_dir = ROOT/'.mlf-build'
    else:
        token = os.environ.get('MLF_PATRICIA_SUITE_LOCK_TOKEN', '')
        owner_file = a.lock_dir.resolve().parent / '.suite-owner'
        if not token or not owner_file.is_file() or owner_file.read_text(encoding='utf-8').strip() != token:
            raise ValueError('--lock-dir is reserved for managed patricia/run_suite.py invocations')
        lock_dir = a.lock_dir.resolve()
    try:
        with H.SerialLock(lock_dir):
            if a.lock_dir is None and os.path.lexists(lock_dir / '.patricia-suite.tainted'):
                raise RuntimeError('Patricia workspace is tainted by an unconfirmed prior cleanup: ' + str(lock_dir / '.patricia-suite.tainted'))
            if any(label.startswith('ghc-') for label in planned):
                objects=out/'objects';shutil.copytree(producer/'objects',objects);flags=[]
                for token in auth['flags']:flags.append(str(objects) if token==str(producer/'objects') else token)
                for failure in [False,True]:
                    name='bad' if failure else 'good'
                    if 'ghc-'+name+'-run' not in planned:
                        continue
                    entry=out/('Bad.hs' if failure else 'Main.hs');binary=out/('ghc-'+name)
                    run('ghc-'+name+'-build',[auth['ghc']['path'],'--make','-j1',*flags,'-rtsopts=ignoreAll',entry,producer/'host.o',producer/'supervisor.o','-o',binary]);check('ghc-'+name+'-run',binary,failure)
            if needs_standalone:
                cflags=shlex.split(subprocess.check_output(['pkg-config','--cflags','gmp'],text=True));libs=shlex.split(subprocess.check_output(['pkg-config','--libs','gmp'],text=True));runtime=out/'runtime.o'
                run('runtime-build',runtime_build_command(a.clang,source,runtime,cflags,runtime_source))
            for mode in modes(a.mode):
                outputs=[]
                for label,entry,wanted in [*batches,('bad',out/'Bad.hs',b'before\n')]:
                    failure=label=='bad';name=mode+'-'+label;binary=out/name
                    if name+'-run' not in planned:
                        continue
                    if mode=='standalone':
                        run(name+'-emit',[producer/'bin/emlf','-i',source/'libraries/mlf-foundation','--emit-llvm',entry]);ir=out/(name+'.ll');ir.write_bytes((out/(name+'-emit')/'stdout').read_bytes())
                        run(name+'-build',[a.clang,'-O2','-Wno-override-module',ir,runtime,*libs,'-lm','-lpthread','-o',binary])
                    else:
                        build=out/(name+'-objects');run(name+'-build',[sys.executable,scope,producer/'bin/emlf','-i',source/'libraries/mlf-foundation',entry,'-o',binary,'--build-dir',build])
                        receipt=H.load(build/'receipt.json')
                        providers=receipt['native_providers'];owners=[row['dependency'] for row in providers]
                        decisions=receipt['dependency_modes'];selected=[row['dependency'] for row in decisions if row['mode']=='native' and row['dependency']!='runtime']
                        objects=[{'path':row['path'],'sha256':row['sha256']} for row in providers]
                        installed={row['contract']['crate_id']:row for row in receipt['installation']['providers']}
                        native_inputs=[*objects,receipt['installation']['runtime']]
                        H.require(receipt['format']=='MLF-NATIVE-PROGRAM-BUILD-3' and receipt['complete'] and receipt['fresh_user_compilation'] and receipt['llvm_jobs']==1 and receipt['runtime_reused'] and receipt['fallback_reason']=='' and owners and len(owners)==len(set(owners)) and sorted(owners)==sorted(selected),'installed generic standard-library reuse')
                        H.require(receipt['link_objects']==native_inputs and any(row['dependency']=='runtime' and row['mode']=='native' for row in decisions) and all(installed[row['dependency']]['object']==objects[index] and installed[row['dependency']]['contract']['export_abi']=='mlf-crate-boxed/2' for index,row in enumerate(providers)),'installed selected provider contracts')
                        link=next(row['command'] for row in receipt['commands'] if row['phase']=='link')
                        H.require(all(H.sha(row['path'])==row['sha256'] and link.count(row['path'])==1 for row in native_inputs),'installed actual native link inputs')
                    check(name+'-run',binary,failure,wanted)
                    if not failure:outputs.append((out/(name+'-run')/'stdout').read_bytes())
                if exact is None:
                    H.require(b''.join(outputs)==expected,'complete native output '+mode)
            H.check_pins(pins);H.require(H.authenticate(producer,source)==auth,'ordinary producer unchanged');record['complete']=True
    except BaseException as error:record['error']=repr(error);raise
    finally:
        if prev_sigterm is not None:
            signal.signal(signal.SIGTERM, prev_sigterm)
        save()
    print('PASS compiled Patricia signed keys, bulk/rank operations and lazy payloads: '+str(inventory),flush=True)
if __name__=='__main__':main()
