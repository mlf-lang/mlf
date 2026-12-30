#!/usr/bin/env python3
"""Independent wire, invalidation and SCC oracles for the CGU library.

python3 -B tools/testing/run.py cgu-workproduct -- \
  --build-receipt .mlf-build/shared-ghc/receipt.json --output "$out"
"""
import argparse
import hashlib
import json
from pathlib import Path
import resource
import struct
import subprocess
import tempfile

import test_artifact_terms as tools
from test_direct import authenticate_build

ROOT = Path(__file__).resolve().parents[2]
FIXTURE = ROOT / 'tools/shared/fixtures/item4/CguWorkProduct.hs'
D0, D1 = '0' * 64, '1' * 64
COUNT = 35000


def sha(data):
    return hashlib.sha256(data).hexdigest()


def frame(*items):
    # Only field lengths and counts are 32-bit. Constructor tags can exceed
    # 2**32. Each nested record gets its own count and byte length.
    def encode(x):
        if isinstance(x, bool):
            return bytes([x])
        if isinstance(x, int):
            return struct.pack('>Q', x)
        return x.encode() if isinstance(x, str) else x
    fields = map(encode, items)
    return struct.pack('>I', len(items)) + b''.join(struct.pack('>I', len(x)) + x for x in fields)


def unit(*owners):
    return sha(frame('mlf.cgu.id/v1', frame(*sorted(set(owners)))))


def symbol(n, role='value', parent='', detail='', space='term', package='P', module='A'):
    return frame('mlf.cgu.sym/v1', package, module, space, role, n, parent, detail)


def names():
    for key in [symbol('foo'), symbol('field', 'field', 'D'), symbol('method', 'method', 'K'),
                symbol('Mk', 'wrapper', 'D'), symbol('method', 'default', 'K'),
                *(symbol('K', 'superclass', '', i, 'type') for i in range(2)),
                symbol('foo', package='Q'), symbol('', 'dictionary', detail='P.K P.D', package='Q'),
                symbol('method', 'selector', 'K')]:
        yield 'mlf_g_' + sha(key)
    yield from """public-method unavailable artifact symbol
hidden-selector unavailable artifact symbol
private private CGU symbol
layout artifact reference has no binding
ctor artifact reference has no binding
primitive artifact reference has no binding
reserved reserved CGU entry
orphan-grant unavailable artifact symbol
collision CGU symbol collision
loop unreachable artifact export""".splitlines()
    h = sha(symbol('foo'))
    yield f'mlf_c_{h} mlf_w_{h}'
    yield 'glue entry requires root glue'
    yield 'wrong-root wrong CGU entry owner'
    yield 'mlf_g_' + sha(symbol('<crate-entry>', 'entry', space='root', module='C'))
    mixed = unit(frame('P', 'A'), frame('Q', 'A'), frame('aa', 'X'), frame('z', '长'))
    yield f'mlf_u_{mixed}_init'
    yield from """arity 1 0 1 3 4 0 4
internal-contract WP port signature
internal-order WP direct contract
missing missing CGU provider
duplicate duplicate CGU owner
init D A B root
init-cycle cyclic CGU dependencies
init-self cyclic CGU dependencies
init-missing missing CGU provider
init-root missing CGU entry
init-duplicate duplicate CGU owner""".splitlines()


def check_graph(mask, line):
    # All 2**9 graphs. Warshall gives both the equivalence classes and
    # a partial order, without imposing an arbitrary tie breaker on siblings.
    vertices = range(3)
    reach = [{i} | {j for j in vertices if mask & (1 << (3 * i + j))} for i in vertices]
    for k in vertices:
        for neighbors in reach:
            if k in neighbors:
                neighbors.update(reach[k])
    label, *groups = line.split()
    tools.require(label == str(mask) and sorted(''.join(groups)) == list('012'), line)
    seen = set()
    for group in groups:
        ids = list(map(int, group))
        i = ids[0]
        tools.require(ids == sorted(j for j in reach[i] if i in reach[j]), line)
        seen.update(ids)
        tools.require(reach[i] <= seen, line)


def record(*fields):
    """Tagged WP schema. CGU identities retain untagged, fixed-schema frames."""
    def value(x):
        if isinstance(x, bytes):
            return x
        return frame({bool: 'b', int: 'n', str: 's'}[type(x)], x)
    return frame('r', *map(value, fields))


def env(mode, helpers='local'):
    return record('1', 'image', 'checker', 'backend', 'x86_64-unknown-linux-gnu',
                 'elf', 'layout', 'le', record('aes', 'v2'), 'pic', record('O2'),
                 'v10', 'msm1', helpers, mode, 4)


def port(n, mode, *, scheme=D0, facts=(), order=(0, 1), partial=False, dual=False, protected=True):
    full = symbol(n)
    kind, call = {
        'M1': ('g', record('getter')),
        'M2': ('c', record('canonical', 2)),
        'M3': ('w', record('worker', True, 2, record(*order))),
    }[mode]
    if n == 'four':
        if mode == 'M2':
            call = record('canonical', 4)
        elif mode == 'M3':
            kind, call = 'g', record('worker', False, 0, record())
    targets = ['g', kind] if dual else ['g' if partial else kind]
    emitted = record(*(f'mlf_{t}_' + sha(full) for t in targets))
    return record(frame('e', full), emitted, scheme, protected, 'value', 'none', 'exposed',
                  record(frame('o', frame('P', 'A'))), record(record('P.A.T', '*')),
                  record(*facts), call)


def chunk(owner, body=D0, args=(), exports=(), facts=()):
    return record(frame('o', owner), record(record('single', 0)), body, record(*facts),
                 record(*(record(i, p) for i, p in enumerate(args))),
                 record(*(record(i, p, record(i)) for i, p in enumerate(exports))))


def wp(mode, module, body=D0, args=(), exports=(), facts=()):
    owner = frame('P', module)
    return sha(record('mlf.wp/v1', env(mode), unit(owner),
                     record(chunk(owner, body, args, exports, facts)), record(*sorted(set(args)))))


# P = producer, U = foo client, V = bar client, W = foo minus bar,
# T = client observing constructor layout. These are input keys only.
CHANGES = dict(base='', order='P', under='PU', signature='PUW', private='P', type='',
               eta='P', plus='P', swap='W', family='PT', hidden='P', strict='PT', caf4='PU')
BODIES = {'order': b'force 1 then 0', 'under': b'panic before lambda',
          'private': b'private helper changed', 'eta': b'eta-reduced rhs', 'caf4': b'four-argument CAF'}


def matrix(mode):
    for label, change in CHANGES.items():
        strict = label == 'strict'
        constructors = [record('Mk', 17, record(strict), record('gc'))]
        if label == 'family':
            constructors.append(record('More', 140737488355212, record(), record()))
        layout = record('P.A.T', record('complete', record(*constructors)), False, strict)
        opaque = record('P.A.Hidden', record('opaque'), False, False)
        foo = port('foo', mode, scheme=D1 if label == 'signature' else D0,
                   facts=[opaque], order=(1, 0) if label == 'order' else (0, 1))
        bar = port('bar', mode)
        match = port('bar', mode, facts=[layout])
        exports = [foo, match] + ([port('extra', mode)] if label == 'plus' else [])
        under = label == 'under'
        arg = port('foo', mode, facts=[opaque], partial=True) if under else foo
        if label == 'caf4':
            arg = port('four', mode)
            exports.append(arg)
        facts = [sha(b'newtype Hidden = Renamed Int')] if label == 'hidden' else []
        body = sha(BODIES[label]) if label in BODIES else D0
        producer = wp(mode, 'A', body, exports=exports, facts=facts)
        actual = [producer, wp(mode, 'C', D1 if label == 'caf4' else D0, [arg]),
                  wp(mode, 'C', args=[bar]),
                  wp(mode, 'C', args=[bar, foo] if label == 'swap' else [foo, bar]),
                  wp(mode, 'C', args=[match])]
        if label == 'base':
            base = actual
        red = ''.join(k for k, a, b in zip('PUVWT', actual, base) if a != b)
        expected = 'PUW' if label == 'order' and mode == 'M3' else change
        # The consumer body is fixed. Only M2 and M3 change targets.
        if label == 'under' and mode == 'M1':
            expected = 'P'
        tools.require(red == expected, f'{mode} {label} {red} vs {expected}')
        yield ' '.join([label, *actual])


def manifest():
    # Independent artifact codec for the producer. All counts, text lengths
    # and local name slots in this example fit in one ULEB byte.
    table = {}

    def name(s):
        if s in table:
            return bytes([table[s]])
        table[s] = len(table)
        data = s.encode()
        return bytes([table[s], len(data)]) + data

    key = wp('M2', 'A', exports=[port('foo', 'M2', dual=True)])
    fields = ['mlf.wp.manifest/v1', key, D1, sha(b'producer.o'), sha(env('M2'))]
    data = b''.join(map(name, fields))
    init = 'mlf_u_' + unit(frame('P', 'A')) + '_init'
    h = sha(symbol('foo'))
    # LowIR type codes for the transitive helper bodies from Native.Helpers.
    local = [('mlf.force', [0]), ('mlf.force.worker', [0]), ('mlf.force.deferred', [0]),
             ('mlf.force.enter', [0, 6, 1]), ('mlf.force.spine', [0])]
    data += bytes([3 + len(local)])
    for n, k in [(init, 0), ('mlf_g_' + h, 0), ('mlf_c_' + h, 2)]:
        data += name(n) + bytes([1, k]) + bytes(k) + bytes([1, 0])
    for n, params in local:
        data += name(n) + bytes([0, len(params), *params, 1, 0])
    data += bytes([0, 1]) + name('mlf.force') + bytes([1]) + name('mlf.force.worker')
    data += bytes([1]) + name('mlf_static_empty_env') + bytes([0, 1]) + name('P.A.T') + name('Mk')
    return data + struct.pack('<qqqB', 17, 1, 64, 1) + name(init)


def deep():
    previous = D0
    for i in range(COUNT, 0, -1):
        previous = sha((previous + wp('M1', str(i))).encode())
    yield previous
    owners = [frame('P', s) for s in sorted(map(str, range(1, COUNT + 1)))]
    ident = unit(*owners)
    yield 'mlf_u_' + ident + '_init'
    yield sha(record('mlf.wp/v1', env('M1'), ident, record(*map(chunk, owners)), record()))
    yield sha(' '.join(sorted(map(str, range(1, COUNT + 1))) + ['0']).encode())


def wide_family(last_rep):
    # Derive the canonical sequence directly, without calling the Haskell planner.
    rows = [record(f'Mk{100000 + i}', i, record(False), record(last_rep if i == COUNT else 'gc'))
            for i in range(1, COUNT + 1)]
    layout = record('P.A.T', record('complete', record(*rows)), False, False)
    return wp('M1', 'C', args=[port('foo', 'M1', facts=[layout])])


def checks():
    for mode in ('M1', 'M2', 'M3'):
        yield from matrix(mode)
    yield from """sysv-cap WP adapter cap
triple WP target triple
format WP object format
win-format WP object format
policy WP helper policy
cap WP adapter cap
win4 WP call contract
wrong-mode WP call contract
strict-leak WP call contract
arity WP call contract
hidden-leak opaque WP representation
worker-miss WP call contract
no-ctor empty WP family
erased-nullary WP erasure shape
erased-strict WP erasure shape
erased-two WP erasure shape
erased-fields WP erasure shape
erased-open WP erasure shape
tag-max WP constructor tag range
tag-negative WP constructor tag range
ordinal WP local ordinal
wrong-authority WP port authority""".splitlines()
    g = port('bar', 'M1')
    yield wp('M1', 'C', args=[g, g, port('foo', 'M1')])
    marked = port('foo', 'M2', dual=True)
    unmarked = port('foo', 'M2', dual=True, protected=False)
    direct = port('foo', 'M2')
    yield ' '.join(['protection', wp('M2', 'A', exports=[marked]), wp('M2', 'A', exports=[unmarked]),
                    wp('M2', 'C', args=[direct]), wp('M2', 'C', args=[port('foo', 'M2', protected=False)])])
    ports = (port('foo', 'M2', partial=True), direct, marked)
    yield 'targets ' + ' '.join(wp('M2', 'C', args=[p]) for p in ports)
    for op in ('depth', 'compare', 'order'):
        yield 'field-' + op + ' CGU field depth'
    yield 'matrix'
    wire = manifest()
    yield sha(wire)
    yield f'prefixes {len(wire)}'
    yield from """trailing binary section length/count mismatch
bad-visibility WP manifest tag
bad-type WP manifest tag
uleb-long noncanonical binary varint
uleb-overflow binary varint overflows 64 bits
absent missing WP object
empty empty WP object
damaged WP object digest
truncated WP object digest
digest WP object digest
stale WP stale key
cert WP input certificate
untrusted WP input certificate
pin WP manifest pin
data WP cross-unit data
call-data WP symbol coverage
arity-drift WP symbol signature
unknown WP symbol signature
lost-call WP symbol coverage
duplicate-export WP duplicate definition
helper WP helper root
stack WP stack maps
tiny WP stack maps
zero-sites WP stack maps
empty-section WP stack maps
excess-records WP stack maps
unaligned WP stack maps
too-long WP stack maps
tag-overflow WP tag identity
too-many WP stack maps
no-init WP init symbol
duplicate-owner WP duplicate owner
missing-symbol WP missing provider
object-order WP object order
backwards WP init order
edge WP init closure
tag WP constructor tag collision
tag-change WP constructor tag collision
signature WP port signature
protected WP port protection
visibility WP port protection
kind WP kind contract
stale-family WP family contract
worker-order WP direct contract
lost-direct WP symbol coverage
lost-getter WP symbol coverage
lost-direct WP symbol coverage
lost-getter WP symbol coverage
missing-getter WP missing function
m1-to-m2 WP environment mismatch
m2-to-m1 WP environment mismatch
mixed mixed WP environments
dead WP init order
non-win WP symbol coverage
family-universe WP nominal layout
family-rep WP nominal layout
family-strict WP nominal layout
family-erasure WP nominal layout
family-kind WP nominal kind
outside-family WP tag outside family
wrapper WP family contract
helper-absent WP helper closure
helper-dependency WP helper closure
helper-visibility WP helper visibility
helper-signature WP helper signature
helper-private WP helper closure
helper-shadow WP local reference
helper-extra WP helper closure
address-absent WP helper closure
shared-no-ref WP helper references
shared-bad-ref WP helper call signature
private-continuation WP private helper
address-dependency WP helper closure
shared-missing WP missing shared helpers
shared-records WP stack maps
shared-order WP object order
shared-local WP helper visibility
shared-type WP helper signature
shared-dependency WP helper closure
shared-extra WP shared imports
closure""".splitlines()
    provider, root = [unit(frame('P', name)) for name in ('A', 'C')]
    entry = 'mlf_g_' + sha(symbol('<crate-entry>', 'entry', space='root', module='C'))
    trace = record(*(f'mlf_u_{name}_init' for name in (provider, root)))
    yield sha(record('mlf.wp.glue/v1', sha(env('M2', 'hybrid')), entry, root, 'mlf_entry', D0, trace))
    yield from """glue-false-root wrong CGU entry owner
glue-unrelated WP glue owner
glue-body WP glue body
glue-false-init WP glue trace
glue-duplicate WP glue trace
glue-no-entry WP glue trace
glue-key WP stale key
glue-stale-trace WP stale key
glue-entry WP glue entry
glue-edge WP glue entry
glue-tag WP glue entry
glue-main WP glue ABI
glue-export WP glue ABI
glue-missing-ref WP symbol coverage
glue-ref-type WP symbol signature
glue-business WP symbol coverage
glue-pin WP manifest pin
glue-absent missing WP object
glue-object WP object digest
glue-mixed mixed WP environments
glue-local
glue-no-units empty WP closure
glue-digest-order WP object order
glue-collision WP glue collision
glue-order WP glue init order
glue-old-union WP shared imports
glue-extra-union WP shared imports
glue-no-shared WP missing shared helpers
glue-address-root WP shared imports
glue-unit-only WP shared imports
glue-closure""".splitlines()
    yield from deep()
    key = wide_family('gc')
    yield ' '.join(['family-keys', key, key, wide_family('raw')])
    yield 'wide-name duplicate WP constructor'
    yield 'wide-tag duplicate WP constructor'
    yield 'PASS'


def verify(data, before, after):
    lines = data.decode().splitlines()
    tools.require(len(lines) == len(before) + 512 + len(after), f'{len(lines)} lines')
    for actual, expected in zip(lines[:len(before)] + lines[-len(after):], before + after):
        tools.require(actual == expected, f'got {actual!r}, expected {expected!r}')
    for mask, row in enumerate(lines[len(before):-len(after)]):
        check_graph(mask, row)


def execute(output, binary, engine, stack, before, after):
    def limit():
        resource.setrlimit(resource.RLIMIT_STACK, (stack * 2**20, stack * 2**20))

    transcript = output / f'{engine}-{stack}.stdout'
    result = subprocess.run([binary], stdin=subprocess.DEVNULL, capture_output=True,
                            preexec_fn=limit, timeout=240)
    transcript.write_bytes(result.stdout)
    tools.require(not result.returncode and not result.stderr,
                  f'{transcript}: exit {result.returncode}, {result.stderr[:512]!r}')
    verify(result.stdout, before, after)
    return dict(engine=engine, stack_mib=stack, stdout=tools.sha(transcript))


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('--build-receipt', type=Path, required=True)
    parser.add_argument('--output', type=Path, required=True)
    args = parser.parse_args()
    receipt = args.build_receipt.resolve(strict=True)
    output = args.output.resolve()
    tools.require(not output.is_relative_to(receipt.parent), 'output overlaps producer')
    output.mkdir()
    files = (receipt, FIXTURE, Path(__file__), Path(tools.__file__), tools.RUNNER, ROOT / 'runtime/mlf_runtime.c')
    inputs = {str(path): tools.sha(path) for path in files}
    producer = authenticate_build(receipt, receipt.parent / 'bin', ROOT)
    before, after = list(names()), list(checks())
    (output / 'expected.manifest').write_bytes(manifest())
    with tempfile.TemporaryDirectory(dir=output) as directory:
        binaries = tools.compile_fixtures(Path(directory), receipt, producer, FIXTURE, ('mlf-sessions', 'mlf-llvm'))
        images = {name: tools.sha(path) for name, path in binaries.items()}
        tools.require(set(images) == {'ghc', 'llvm', 'mlf-ncg'}, 'missing CGU fixture')
        runs = [execute(output, binary, engine, stack, before, after)
                for engine, binary in binaries.items() for stack in tools.STACKS]
        tools.require(len({run['stdout'] for run in runs}) == 1, 'host or stack disagreement')
        tools.require(images == {n: tools.sha(p) for n, p in binaries.items()}, 'changed fixture')
    authenticate_build(receipt, receipt.parent / 'bin', ROOT)
    tools.require(all(tools.sha(Path(p)) == h for p, h in inputs.items()), 'changed test input')
    record = dict(complete=True, inputs=inputs, binaries=images, runs=runs,
                  optimization=producer['optimization'], graphs=512, depth=COUNT, star_edges=COUNT,
                  family_size=COUNT,
                  cases=list(CHANGES), manifest_sha256=sha(manifest()), prefixes=len(manifest()))
    (output / 'receipt.json').write_text(json.dumps(record, indent=2) + '\n')
    print('PASS cgu-workproduct/plan-and-admission', len(runs), runs[0]['stdout'])


if __name__ == '__main__':
    main()
