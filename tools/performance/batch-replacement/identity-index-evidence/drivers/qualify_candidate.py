"""Run independent public adapters against a source-matched O2 producer and preserve their observables."""
import argparse
import json
import os
from pathlib import Path
import subprocess
import tarfile

parser = argparse.ArgumentParser()
parser.add_argument('source', type=Path)
parser.add_argument('producer', type=Path)
parser.add_argument('archive', type=Path)
args = parser.parse_args()
source, producer, archive = [p.resolve() for p in (args.source, args.producer, args.archive)]
out=source/'.mlf-build'
evidence=out/'issue41-qualification'
evidence.mkdir(parents=True,exist_ok=False)
batch_dir=out/'batch-replacement-20261101/issue41-final-controls'
io_dir=out/'issue41-final-io'
graph_dir=out/'a1-integrated-controls'

def run(command,label):
    with (evidence/(label+'.stdout')).open('wb') as stdout, (evidence/(label+'.stderr')).open('wb') as stderr:
        subprocess.run(list(map(str,command)),cwd=source,stdout=stdout,stderr=stderr,check=True)

for suite,label,expected,arguments in [
    ('batch-replacement','batch',12,['--producer',producer,'--output',batch_dir]),
    ('io-action-sharing','io',37,['--build-receipt',producer/'receipt.json','--output',io_dir,'--clang','clang','--gc-prefix',os.environ['MLF_GC_PREFIX']]),
    ('patricia-integrated','graph',10,['--suite','graph','--producer',producer,'--output',graph_dir]),
]:
    report=evidence/(label+'-report.json')
    run(['python3','-B','tools/testing/run.py',suite,'--report',report,'--',*arguments],label)
    data=json.loads(report.read_text())
    assert data['complete'] and data['status']=='pass' and len(data['results'])==expected
    print(suite,expected,flush=True)

indexvec=evidence/'indexvec-build'
indexvec.mkdir()
roots=json.loads((source/'shared-sources.json').read_text())['source_roots']
run(['ghc','--make','-j1','-O0','-i',*['-i'+str(source/p) for p in roots],'-i'+str(source/'tests/indexvec'),'-outputdir',indexvec,
     'tests/indexvec/Graphs.hs',producer/'host.o',producer/'supervisor.o','-o',indexvec/'graphs'],'indexvec-build')
run([indexvec/'graphs'],'indexvec')
actual=(evidence/'indexvec.stdout').read_text()
assert '1032 ordered SCC and reach comparisons, query DAG and package controls passed' in actual and not (evidence/'indexvec.stderr').read_bytes()
print(actual.strip(),flush=True)

with tarfile.open(archive,'w:gz') as tar:
    for root in [evidence,batch_dir,io_dir,graph_dir]:
        for p in root.rglob('*'):
            if not p.is_file(): continue
            if p.suffix in ('.ll','.xmlf','.jsonl','.stdout','.stderr') or p.name in ('receipt.json','command.json','stdout','stderr') or p.name.endswith('-report.json'):
                tar.add(p,arcname=p.relative_to(source))
