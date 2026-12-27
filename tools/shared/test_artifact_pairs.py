#!/usr/bin/env python3
"""Run the owner, re-export and value group controls under resource_watchdog.py.

python3 -B tools/testing/run.py --inherit-process-group artifact-pairs -- \
  --build-receipt .mlf-build/shared-ghc/receipt.json --output "$out"
"""
import argparse
import json
from pathlib import Path
import resource
import subprocess
import tempfile

import test_artifact_terms as tools
from test_direct import authenticate_build

ROOT = Path(__file__).resolve().parents[2]
FIXTURE = ROOT / 'tools/shared/fixtures/item4/ArtifactPairs.hs'

# The expected order is independent of the implementation's map traversal.
# Reject every unexpected success as well as a change to the first error.
EXPECTED = b"""namespaces
unknown-package unknown artifact package
empty-package empty artifact package
alias
alias
cycle
cross foreign artifact private slot
package foreign artifact private slot
transitive unavailable artifact symbol
fake-helper unavailable artifact symbol
missing missing artifact private slot
negative missing artifact private slot
unknown missing artifact scope
empty
ordered-support
no-instance unavailable artifact symbol
no-type unavailable artifact symbol
separate
constructor unavailable artifact symbol
method unavailable artifact symbol
layout unavailable artifact symbol
superclass unavailable artifact symbol
invalid invalid artifact owner
duplicate duplicate artifact block
absent missing artifact block
extra unexpected artifact block
scopes duplicate artifact scope
empty-name empty artifact private name
hole artifact private slot
repeat-slot artifact private slot
repeat-name duplicate artifact declaration
shadow duplicate artifact declaration
two-entries duplicate artifact entry
owner wrong artifact owner
invisible unadvertised artifact symbol
duplicate-symbol duplicate artifact symbol
namespace duplicate artifact port
repeat-grant duplicate artifact port
empty-alias invalid artifact port
parent invalid artifact port
nominal-value artifact contract kind
type-value artifact contract kind
promote unreachable artifact export
wrong-layout invalid artifact port
wrong-wrapper invalid artifact port
wrong-default invalid artifact port
wrong-super invalid artifact port
negative-super invalid artifact port
empty-key invalid artifact port
wrong-alias missing artifact port
other-package artifact import identity
other-role artifact import identity
wrong-parent artifact import identity
provider missing artifact provider
cycle unreachable artifact export
deep
interleaving
split artifact value group mismatch
merge artifact value group mismatch
backwards artifact value group mismatch
reorder artifact value group mismatch
loop artifact value group mismatch
tie artifact value group mismatch
incomplete artifact value group mismatch
extra-group artifact value group mismatch
missing-private artifact root coverage
duplicate-root duplicate artifact root
not-local foreign artifact root
missing-entry missing artifact entry
missing-body missing artifact body
duplicate-body duplicate artifact body
unexpected-body unexpected artifact body
private-use foreign artifact private slot
scope-and-first-use
spine-order artifact occurrence mismatch
rhs-order artifact occurrence mismatch
multiplicity artifact occurrence mismatch
hint artifact occurrence mismatch
order artifact parameter order
omitted missing artifact parameter
repeated unexpected artifact parameter
first-hint artifact parameter order
support-and-external
entry-owner artifact entry owner
layout-body artifact reference has no binding
ctor-body artifact reference has no binding
supply-ctor artifact reference has no binding
supply-layout artifact reference has no binding
private-dep foreign artifact private slot
large-groups
deep-binding
backlinks-8192
backlinks-32768
"""


def oracle(mask):
    """Use transitive closure, independently of the compiler's SCC algorithm."""
    nodes = range(3)
    reach = [{j for j in nodes if mask & (1 << (3 * i + j))} for i in nodes]
    for k in nodes:
        for row in reach:
            if k in row:
                row.update(reach[k])
    remaining = set(nodes)
    fields = [str(mask)]
    while remaining:
        for i in sorted(remaining):
            mutual = {j for j in reach[i] if i in reach[j]}
            if (reach[i] & remaining) <= mutual:
                members = mutual | {i}
                fields.append(('r' if mutual else 's') + ''.join(map(str, sorted(members))))
                remaining -= members
                break
        else:
            raise ValueError(f'no ready group for graph {mask}')
    return ' '.join(fields) + '\n'


EXPECTED += ''.join(oracle(mask) for mask in range(512)).encode('ascii')


def check(output, binary, name, stack):
    def limit():
        resource.setrlimit(resource.RLIMIT_STACK, (stack * 2**20, stack * 2**20))

    result = subprocess.run([binary], stdin=subprocess.DEVNULL, capture_output=True,
                            preexec_fn=limit, timeout=90)
    transcript = output / f'{name}-{stack}.stdout'
    transcript.write_bytes(result.stdout)
    tools.require(result.returncode == 0 and not result.stderr and result.stdout == EXPECTED,
                  f'{name} at {stack} MiB failed, exit {result.returncode}, '
                  f'{result.stderr[:512]!r}, see {transcript}')
    return dict(engine=name, stack_mib=stack, stdout=tools.sha(transcript))


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('--build-receipt', type=Path, required=True)
    parser.add_argument('--output', type=Path, required=True)
    args = parser.parse_args()
    receipt = args.build_receipt.resolve(strict=True)
    output = args.output.resolve()
    tools.require(not output.is_relative_to(receipt.parent), 'output overlaps producer')
    output.mkdir()
    files = (receipt, FIXTURE, Path(__file__), Path(tools.__file__), ROOT / 'runtime/mlf_runtime.c')
    inputs = {str(path): tools.sha(path) for path in files}
    producer = authenticate_build(receipt, receipt.parent / 'bin', ROOT)
    with tempfile.TemporaryDirectory(dir=output) as directory:
        binaries = tools.compile_fixtures(Path(directory), receipt, producer, FIXTURE)
        images = {name: tools.sha(path) for name, path in binaries.items()}
        tools.require(set(images) == {'ghc', 'llvm', 'mlf-ncg'}, 'missing owner fixture')
        runs = [check(output, path, name, stack)
                for name, path in binaries.items() for stack in (2, 8)]
        tools.require(images == {n: tools.sha(p) for n, p in binaries.items()}, 'changed fixture')
    authenticate_build(receipt, receipt.parent / 'bin', ROOT)
    tools.require(all(tools.sha(Path(p)) == h for p, h in inputs.items()), 'changed test input')
    record = dict(complete=True, inputs=inputs, binaries=images, runs=runs,
                  expected=EXPECTED.decode().splitlines())
    (output / 'receipt.json').write_text(json.dumps(record, indent=2) + '\n')
    print('PASS artifact-pairs/owners', len(runs), len(record['expected']))


if __name__ == '__main__':
    main()
