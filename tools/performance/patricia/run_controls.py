#!/usr/bin/env python3
"""Focused current-source Patricia qualification, before ordinary producer build."""
from pathlib import Path
import argparse
import os
import signal
import sys
import tomllib
import types

ROOT=Path(__file__).resolve().parents[3]
HERE=Path(__file__).resolve().parent
sys.path.insert(0, str(ROOT/'tools/testing'))
from receipt_selection import inventory_json, select

PREFIX = 'patricia-focused/'
CONTROLS = [('containers', HERE/'Main.hs', 'library'),
            ('compiler', ROOT/'tools/performance/int64/CompilerControls.hs', 'compiler'),
            ('kind-routing', HERE/'KindRoutingControls.hs', 'integration')]
OPTIMIZATIONS = ('O0', 'O2')
TYPECHECK = 'full compiler source typecheck'
LABELS = [name+'-'+opt for opt in OPTIMIZATIONS for name, _, _ in CONTROLS] + [TYPECHECK]
PURPOSES = {name+'-'+opt: purpose for opt in OPTIMIZATIONS for name, _, purpose in CONTROLS}
PURPOSES[TYPECHECK] = 'compiler'

# Every executable declares Main. A generic PASS cannot distinguish these
# binaries or detect a collection driver that only ran one of its models.
EXPECTED = {
    'containers': (
        b'("PASS independent IntMap operations, lazy values, signed ordering, cached counts and rank/select",167)\n'
        b'("PASS independent IntSet operations, signed ordering, bitmap boundaries, rank/select and demand",167)\n'),
    'compiler': (
        b'PASS compiler Int64 controls: counter and ground-graft exhaustion, sparse spans, scope depth, '
        b'range termination, exact LLVM interval proofs, float formatting/negation, bounded identity parsing\n'),
    'kind-routing': b'PASS sorted invalid-prefix graph retains full kind traversal diagnostic\n',
}


def prepare_objects(out, opt):
    # Only this run's other builds at the same level use this directory.
    # GHC checks the dependency graph again. Always replace the entry point,
    # even when the new Main source file has an older timestamp.
    objects = out / (opt + '-objects')
    for suffix in ('.hi', '.o'):
        (objects / ('Main' + suffix)).unlink(missing_ok=True)
    return objects


def matches_output(name, logs):
    return (logs/'stdout').read_bytes() == EXPECTED[name] and not (logs/'stderr').read_bytes()


def labels_for(purpose):
    return [label for label in LABELS if purpose is None or PURPOSES[label] == purpose]


def main():
    p=argparse.ArgumentParser(description=__doc__)
    listing = '--framework-list' in sys.argv[1:]
    p.add_argument('--framework-list', action='store_true')
    p.add_argument('--purpose', choices=sorted(set(PURPOSES.values())))
    p.add_argument('--ghc-jobs', type=int, choices=(1, 2, 4), default=1)
    p.add_argument('--lock-dir', type=Path, default=None)
    p.add_argument('--reference-source',type=Path,required=not listing)
    p.add_argument('--reference-producer',type=Path,required=not listing)
    p.add_argument('--output',type=Path,required=not listing)
    a=p.parse_args()
    labels = labels_for(a.purpose)
    exact = select(PREFIX, labels)
    planned = [exact] if exact is not None else labels
    if a.framework_list:
        print(inventory_json(PREFIX, planned))
        return
    out=a.output.resolve();out.mkdir(parents=True,exist_ok=False)
    path=ROOT/'tools/performance/a1-private-index/helper.py'
    H=types.ModuleType('unchanged_guard');H.__file__=str(path);exec(compile(path.read_bytes(),str(path),'exec'),H.__dict__)
    reference=a.reference_producer.resolve();reference_source=a.reference_source.resolve()
    auth=H.authenticate(reference,reference_source)
    manifest=tomllib.loads((ROOT/'shared-sources.toml').read_text(encoding='utf-8'))
    paths=[ROOT/row['path'] for row in manifest['modules']]
    paths += list((ROOT/'host/ghc').rglob('*.hs'))+list(HERE.glob('*'))
    paths += [ROOT/'tools/performance/int64/CompilerControls.hs',ROOT/'shared-sources.toml',ROOT/'mlf-shared.cabal',path,
              ROOT/'tools/testing/receipt_selection.py']
    pins={str(f):H.sha(f) for f in paths if f.is_file()}
    for rel in ['host/ghc/cbits/host.c','runtime/mlf_process_supervisor.c']:
        H.require(H.sha(ROOT/rel)==H.sha(reference_source/rel),'borrowed C object source unchanged: '+rel)
    record=dict(complete=False,purpose='focused source correctness; candidate ordinary producer not yet built',
                performance_samples=0,inputs=pins,reference_producer=auth,checks=[],planned_checks=planned,
                ghc_jobs=a.ghc_jobs,command_seconds={})
    limits=dict(address_space_per_process_bytes=6*1024**3,disk_free_floor_bytes=5*1024**3,
                host_available_floor_bytes=3*1024**3,process_tree_rss_bytes=5*1024**3,
                max_work_bytes=2*1024**3,wall_seconds=600)
    def save():H.save(out/'receipt.json',record)
    def run(name,argv):return H.Runner(out,limits).run(argv,ROOT,out/name,timed=False)
    ghc=auth['ghc']['path']
    common=['-fpedantic-bottoms','-fno-state-hack','-Werror=incomplete-patterns','-Werror=incomplete-uni-patterns',
            '-package-env','-','-i','-i'+str(HERE),*['-i'+str(ROOT/x) for x in manifest['source_roots']]]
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
            for opt in OPTIMIZATIONS:
                for name,source,_ in CONTROLS:
                    label=name+'-'+opt
                    if label not in planned:
                        continue
                    objects=prepare_objects(out,opt)
                    binary=out/(label+'-binary')
                    build=run(label+'-build',[ghc,'--make',f'-j{a.ghc_jobs}','-'+opt,*common,'-odir',objects,'-hidir',objects,
                        source,reference/'host.o',reference/'supervisor.o','-o',binary])
                    result=run(label+'-run',[binary])
                    H.require(matches_output(name,out/(label+'-run')),
                              'complete focused controls: '+label)
                    record['command_seconds'][label]=build['wall_seconds']+result['wall_seconds']
                    record['checks'].append(label);save()
            if TYPECHECK in planned:
                entry=next(x for x in manifest['executables'] if x['name']=='emlf')
                result=run('compiler-typecheck',[ghc,'--make','-j1','-O0','-fno-code',*common,
                    '-odir',out/'typecheck-objects','-hidir',out/'typecheck-objects',ROOT/entry['wrapper']])
                record['command_seconds'][TYPECHECK]=result['wall_seconds']
                record['checks'].append(TYPECHECK)
            H.check_pins(pins);H.authenticate(reference,reference_source)
            record['complete']=True;save()
    except BaseException as error:
        record['error']=repr(error);save();raise
    finally:
        if prev_sigterm is not None:
            signal.signal(signal.SIGTERM, prev_sigterm)
    print('PASS Patricia focused qualification: '+', '.join(record['checks']),flush=True)

if __name__=='__main__':main()
