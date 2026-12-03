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
    assert hashlib.sha256(optimizer.encode()).hexdigest() == 'ec9628006a8023fc8df22a61617a75732ff70a6abb77abdca18903d0a44498f0'
    replace('module Bootstrap.LLVM.Optimize', '{-# OPTIONS_GHC -fno-cse -fno-full-laziness #-}\nmodule Bootstrap.LLVM.Optimize')
    replace('  import MLF.Primitive;', '  import MLF.Primitive;\n  import qualified Counters as Profile;')
    replace('M.insert compareName name copies replacements', tick('queue.named.insert','M.insert compareName name copies replacements'))
    replace('IM.insert (nameId name) copies)', tick('queue.int.insert','IM.insert (nameId name) copies') + ')')
    wrap('overlap.named', '  shareMaterialized replacements tree = ', '  materializeBodyWith checked')
    replace('IM.null queued || IM.disjoint queued (countIndex tree)', tick('overlap.int','IM.null queued || IM.disjoint queued (countIndex tree)'))
    replace('case IM.lookup key replacements of', 'case ' + tick('lookup.int','IM.lookup key replacements') + ' of')
    replace('case M.lookup compareName name replacements of', 'case ' + tick('lookup.named','M.lookup compareName name replacements') + ' of')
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
