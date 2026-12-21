#!/usr/bin/env python3
"""Run the nine authored C4 file controls on the current file session."""
from pathlib import Path
import argparse,importlib.util,os,shutil,signal,sys
import file_cases as Files
import run_open_file_controls as OpenFiles
ROOT=Path(__file__).resolve().parents[3]
sys.path.insert(0, str(ROOT/'tools/testing'))
from receipt_selection import inventory_json, select

PREFIX = 'patricia-file-controls/'


def authenticate(H, producer, source):
 """Authenticate a normal correctness producer at either optimization level."""
 producer, source = Path(producer).resolve(), Path(source).resolve()
 direct = H.module(source/'tools/shared/test_direct.py', 'file_controls_authentication')
 return direct.authenticate_build(producer/'receipt.json', producer/'bin', root=source)

def main():
 p=argparse.ArgumentParser(description=__doc__)
 listing = '--framework-list' in sys.argv[1:]
 p.add_argument('--framework-list',action='store_true')
 for arg in ['producer','builtin-prefix','output']:
  p.add_argument('--'+arg,type=Path,required=not listing)
 p.add_argument('--source',type=Path,default=ROOT)
 p.add_argument('--lock-dir',type=Path,default=None)
 a=p.parse_args()
 case_names=[row['name'] for row in Files.load_cases()]
 exact=select(PREFIX,case_names)
 planned=[exact] if exact is not None else case_names
 if a.framework_list:
  print(inventory_json(PREFIX,planned))
  return
 out=a.output.resolve();out.mkdir(parents=True,exist_ok=False)
 hp=ROOT/'tools/performance/a1-private-index/helper.py'
 spec=importlib.util.spec_from_file_location('file_control_guard',hp)
 H=importlib.util.module_from_spec(spec);spec.loader.exec_module(H)
 fixture=Path(__file__).with_name('controls')/'files/FileControls.hs'
 inputs={str(x.resolve()):H.sha(x) for x in
         [Path(__file__),hp,Path(Files.__file__),fixture,Files.FIXTURE,ROOT/'tools/testing/receipt_selection.py']}
 for suffix in ['.mlfci','.mlfco']:
  q=Path(str(a.builtin_prefix.resolve())+suffix);inputs[str(q)]=H.sha(q)
 record={'complete':False,'scope':'current CrateSession file cases: exact frozen diagnostics and semantics, '
         'handwritten types and full fresh/warm open bytes','inputs':inputs,'routes':{},'checks':[],'planned_checks':planned}
 limits={'address_space_per_process_bytes':6*1024**3,'disk_free_floor_bytes':5*1024**3,'host_available_floor_bytes':3*1024**3,'max_work_bytes':2*1024**3,'process_tree_rss_bytes':5*1024**3,'wall_seconds':600}
 def save():
  session=record['routes'].get('session',{})
  record['checks']=[row['name'] for row in session.get('file_cases',[]) if row['complete']]
  H.save(out/'receipt.json',record)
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
   producer=a.producer.resolve();source=a.source.resolve()
   auth=authenticate(H,producer,source)
   inputs[str(producer/'receipt.json')]=H.sha(producer/'receipt.json')
   folder=out/'session';folder.mkdir()
   OpenFiles.verify_producer_objects(H,producer,auth)
   OpenFiles.verify_c_support(H,out,source,producer,auth,folder,inputs,record,save,limits)
   objects=folder/'objects';shutil.copytree(producer/'objects',objects);original=H.file_pins(objects)
   H.require({'objects/'+str(Path(path).relative_to(objects)):digest for path,digest in original.items()}
             ==auth['object_inputs'],'exact copied production object inventory')
   shutil.copyfile(fixture,folder/'FileControls.hs')
   H.require(H.sha(folder/'FileControls.hs')==inputs[str(fixture.resolve())], 'exact reviewed file control')
   inputs[str(folder/'FileControls.hs')]=H.sha(folder/'FileControls.hs')
   entry=folder/'Main.hs'
   entry.write_text('module Main where\nimport qualified FileControls as C\nmain=C.main\n')
   inputs[str(entry)]=H.sha(entry)
   flags=[]
   for token in auth['flags']:
    flags.append(str(objects) if token==str(producer/'objects') else token)
    if token=='-i':flags.append('-i'+str(folder))
   binary=folder/'probe'
   H.Runner(out,limits).run([auth['ghc']['path'],'--make','-j1',*flags,entry,
        producer/'host.o',producer/'supervisor.o','-o',binary],source,folder/'build')
   OpenFiles.verify_compiled_controls(H,(folder/'build/stdout').read_bytes(),
                                     (folder/'build/stderr').read_bytes(),folder)
   H.require(all(H.sha(path)==digest for path,digest in original.items() if Path(path).name not in ['Main.o','Main.hi']),
             'ordinary production objects unchanged')
   inputs[str(binary)]=H.sha(binary)
   OpenFiles.run_session_files(H,out,record,inputs,binary,producer,source,auth,
                             str(a.builtin_prefix.resolve()),save,limits,selected=exact)
   H.check_pins(inputs)
   H.require(authenticate(H,producer,source)==auth,'producer unchanged')
   OpenFiles.verify_producer_objects(H,producer,auth)
   H.require(record['checks']==planned,'all selected file checks in authored order')
   record['complete']=True;save()
 except BaseException as error:
  record['error']=repr(error);save();raise
 finally:
  if prev_sigterm is not None:
   signal.signal(signal.SIGTERM, prev_sigterm)
 print('PASS selected file case: '+exact if exact is not None else
       'PASS nine current file cases against frozen semantics and exact open bytes',flush=True)
if __name__=='__main__':main()
