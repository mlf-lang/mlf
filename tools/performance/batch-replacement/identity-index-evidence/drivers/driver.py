"""Link a normal RTS-measurable emlf or an instrumented diagnostic at the checked production entry."""
import argparse
import hashlib
import json
from pathlib import Path
import shutil
import subprocess

p = argparse.ArgumentParser()
p.add_argument('source', type=Path)
p.add_argument('output', type=Path)
p.add_argument('--diagnostic', action='store_true')
p.add_argument('--producer', type=Path)
args = p.parse_args()
src, output = args.source.resolve(), args.output.resolve()
manifest = json.loads((src / 'shared-sources.json').read_text())
output.mkdir(exist_ok=True, parents=True)
obj, overlay = output / 'objects', output / 'overlay'
obj.mkdir(exist_ok=True)
overlay.mkdir(exist_ok=True)
if args.producer:
    prod = args.producer.resolve()
    config = json.loads((prod / 'receipt.json').read_text())
    assert config['complete'] and config['optimization'] == '2'
    subprocess.run(['cp', '-a', '--reflink=auto', str(prod / 'objects') + '/.', obj], check=True)
    for f in ['Main.o', 'Main.hi']:
        (obj / f).unlink(missing_ok=True)

path = Path('libraries/mlf-llvm/Bootstrap/LLVM/Optimize.hs')
optimizer = (src / path).read_text()

def replace(old, new):
    global optimizer
    assert optimizer.count(old) == 1, (old, optimizer.count(old))
    optimizer = optimizer.replace(old, new)

def tick(label, expr):
    return '(Profile.tick "' + label + '" 0 (' + expr + '))'

def wrap(label, open_marker, next_decl):
    global optimizer
    start = optimizer.index(open_marker) + len(open_marker)
    end = optimizer.index(';\n' + next_decl, start)
    optimizer = optimizer[:start] + tick(label, optimizer[start:end]) + optimizer[end:]

wrapper = src / next(item['wrapper'] for item in manifest['executables'] if item['name'] == 'emlf')
if args.diagnostic:
    assert hashlib.sha256(optimizer.encode()).hexdigest() == 'fe32bbc8e2a14a5e0ec25c66fb8fb4c12fd61643dc9da456ecc3b8e0bb0dd98d'
    replace('module Bootstrap.LLVM.Optimize', '{-# OPTIONS_GHC -fno-cse -fno-full-laziness #-}\nmodule Bootstrap.LLVM.Optimize')
    replace('  import MLF.Primitive;', '  import MLF.Primitive;\n  import qualified Counters as Profile;')
    wrap('useCounts.index_to_named', '  useCounts (IndexedUses _ counts _) = ', '  countIndex ::')
    wrap('countIndex.named_to_index', '  countIndex (UseTree _ counts _) = ', '  useCount ::')
    wrap('witness.full', '  negativeCalls tree = ', '  negativeCallsIn outer')
    wrap('witness.point_visit', '  negativeMemberUsing outer target tree =', '  -- Keep exact counts')
    wrap('counts.full_visit', '  limitedUses tree = ', '  -- The base skeleton')
    wrap('counts.merge', '  mergePendingUses a b = ', '  limitedUses tree')
    wrap('counts.bounded_root', '  checkedUseCount tree name = ', '  -- Existing counts')
    wrap('queue.admit', '  queueSubstitution name copies uses (PendingBody body replacements counts calls) =', '  delayOwnedLet ::')
    replace('M.insert compareName name copies replacements', tick('queue.insert', 'M.insert compareName name copies replacements'))
    replace('IM.member (nameId name) counts || found', tick('overlap.probe_replacement', 'IM.member (nameId name) counts') + ' || found')
    replace('M.member compareName name replacements || found', tick('overlap.probe_count', 'M.member compareName name replacements') + ' || found')
    wrap('overlap.check', '  shareMaterialized replacements tree = ', '  materializeBodyWith checked')
    replace('then (,) tree replacements else\n    case useChildren tree', 'then ' + tick('overlap.pruned', '(,) tree replacements') + ' else\n    case useChildren tree')
    replace('case M.lookup compareName name replacements of', 'case ' + tick('queue.lookup', 'M.lookup compareName name replacements') + ' of')
    dest = overlay / 'Bootstrap/LLVM/Optimize.hs'
    dest.parent.mkdir(parents=True, exist_ok=True)
    dest.write_text(optimizer)
    shutil.copy(src / 'tools/performance/inline-traversals/Counters.hs', overlay)
    code = wrapper.read_text().replace('import MLF.Host.IO', 'import Control.Exception (finally)\nimport System.IO (hPutStrLn, stderr)\nimport qualified Counters\nimport MLF.Host.IO')
    code = code.replace('main = runEntry Entry.main', 'main = runEntry Entry.main `finally` (Counters.snapshot >>= hPutStrLn stderr)')
    wrapper = overlay / 'Main.hs'
    wrapper.write_text(code)
    for f in ('Bootstrap/LLVM/Optimize.o', 'Bootstrap/LLVM/Optimize.hi'):
        (obj / f).unlink(missing_ok=True)

flags = ['-O2', '-flate-dmd-anal', '-fstatic-argument-transformation', '-fpedantic-bottoms', '-fno-state-hack',
         '-XHaskell2010', '-package-env', '-', '-clear-package-db', '-global-package-db', '-no-user-package-db',
         '-hide-all-packages']
for pkg in ('base', 'array', 'bytestring', 'text', 'containers', 'directory'):
    flags.extend(['-package', pkg])
flags += ['-i', '-i' + str(overlay), *['-i' + str(src / r) for r in manifest['source_roots']],
          '-hidir', str(obj), '-odir', str(obj)]
cobjs = []
for name, path in [('host', 'host/ghc/cbits/host.c'), ('supervisor', 'runtime/mlf_process_supervisor.c')]:
    target = output / (name + '.o')
    subprocess.run(['cc', '-O2', '-std=c11', '-I' + str(src / 'runtime'), '-c', src / path, '-o', target], check=True)
    cobjs.append(str(target))
cmd = ['ghc', '--make', '-j4', *flags, '-rtsopts', '-with-rtsopts=-F2 -A32m', str(wrapper), *cobjs, '-o', str(output / 'emlf')]
(output / 'command.json').write_text(json.dumps(cmd, indent=2) + '\n')
if __name__ == '__main__':
    subprocess.run(cmd, check=True)
