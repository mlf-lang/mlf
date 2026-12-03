"""Run the reviewer's public demand probe against the original, failing and corrected revisions."""
import hashlib
import json
from pathlib import Path
import subprocess

root = Path.cwd()
out = root / 'results/partial-queue-pic'
out.mkdir(parents=True, exist_ok=True)
probe = root / 'PendingDemand.hs'
objects = []
for label, source in [('host', 'host/ghc/cbits/host.c'), ('supervisor', 'runtime/mlf_process_supervisor.c')]:
    obj = out / (label + '.o')
    subprocess.run(['cc', '-std=c11', '-O2', '-fPIC', '-I' + str(root / 'base/runtime'),
                    '-c', root / 'base' / source, '-o', obj], check=True)
    objects.append(str(obj))
rows = []
for name, source, passes in [('base', 'base', True), ('pre-fix', 'integrated-src', False),
                             ('reviewed', 'reviewed-src', True)]:
    tree = root / source
    roots = json.loads((tree / 'shared-sources.json').read_text())['source_roots']
    command = ['ghc', '-fbyte-code', '-fpedantic-bottoms', '-fno-state-hack',
               '-i', *['-i' + str(tree / p) for p in roots], str(probe),
               *objects, '-e', 'main']
    result = subprocess.run(command, cwd=tree, capture_output=True)
    (out / (name + '.stdout')).write_bytes(result.stdout)
    (out / (name + '.stderr')).write_bytes(result.stderr)
    code = tree / 'libraries/mlf-llvm/Bootstrap/LLVM/Optimize.hs'
    rows.append({'source': source, 'optimizer_sha256': hashlib.sha256(code.read_bytes()).hexdigest(),
                 'command': command, 'exit': result.returncode, 'stdout': result.stdout.decode(),
                 'stderr': result.stderr.decode()})
    (out / 'receipt.json').write_text(json.dumps({'samples': rows}, indent=2) + '\n')
    if passes:
        assert result.returncode == 0 and result.stdout == b'1\n', rows[-1]
    else:
        assert result.returncode != 0 and b'removed forced' in result.stderr, rows[-1]
    print(name, result.returncode, result.stdout.strip(), flush=True)
(out / 'receipt.json').write_text(json.dumps({'complete': True, 'samples': rows}, indent=2) + '\n')
