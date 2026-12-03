"""Register the already built and authenticated baseline in compiler-shapes' reference cache."""
import argparse
import fcntl
from pathlib import Path
import sys

parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument('candidate_source', type=Path)
parser.add_argument('candidate_producer', type=Path)
parser.add_argument('baseline_source', type=Path)
parser.add_argument('baseline_producer', type=Path)
args = parser.parse_args()
source, producer = args.candidate_source.resolve(), args.candidate_producer.resolve()
baseline, original = args.baseline_source.resolve(), args.baseline_producer.resolve()
sys.path.insert(0, str(source / 'tools/performance/compiler-shapes'))
import command_runner
import compiler_reference

helper = command_runner.load_helper()
commit = compiler_reference.select_revision(source)['commit']
assert commit == '0be9c85e83ab3b3b851b7d5d8094d9b8eee5303d'
reference = {
    'commit': commit, 'source': str(baseline), 'producer': str(original),
    'emlf_sha256': helper.sha(original / 'bin/emlf'),
    'receipt_sha256': helper.sha(original / 'receipt.json'),
}
candidate = helper.authenticate(producer, source)
ordinary = compiler_reference.authenticate(reference, helper)
assert ordinary['ghc']['sha256'] == candidate['ghc']['sha256']
ghc = Path(candidate['ghc']['path']).resolve()
cache = source / '.mlf-build/compiler-shapes-head' / commit / helper.sha(ghc)
cache.mkdir(exist_ok=True, parents=True)
entry = cache / 'reference.json'
with (cache / 'prepare.lock').open('a') as lock:
    fcntl.flock(lock, fcntl.LOCK_EX)
    if entry.exists():
        if helper.load(entry) != reference:
            raise ValueError(f'Another baseline is registered in {entry}')
    else:
        helper.save(entry, reference)
