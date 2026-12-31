#!/usr/bin/env python3
"""Check owners, value groups and standalone file pairs under resource_watchdog.py.

python3 -B tools/testing/run.py --inherit-process-group artifact-pairs -- \
  --build-receipt .mlf-build/shared-ghc/receipt.json --output "$out"
"""
import argparse
import hashlib
import struct
import json
import os
from pathlib import Path
import resource
import shutil
import subprocess
import tempfile

from artifact_binary_open import compatibility_identity
import test_artifact_deps as deps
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



def var(n):
    return bytes([n]) if n < 128 else bytes([128 | (n & 127)]) + var(n >> 7)


def frame(data):
    return var(len(data)) + data


def op(*xs):
    return bytes(xs)


def fresh(slot, name):
    return var(slot) + frame(name)


def digest(data):
    return hashlib.sha256(data).hexdigest().encode()


def envelope(kind, blocks, index=0):
    header = (b'MLFCOB\r\n' if kind == 1 else b'MLFCIB\r\n') + struct.pack('<II', 1, kind)
    contents = bytearray(header)
    directory = bytearray(var(len(blocks)))
    for i, block in enumerate(blocks, index):
        directory += var(len(contents)) + var(len(block)) + frame(f'{i:08d}'.encode())
        directory += hashlib.sha256(b'MLF.BLOCK.1\n' + header + block).digest()
        contents += block
    locator = b'MLFEND\r\n' + struct.pack('<IIQQ', 1, kind, len(contents), len(directory))
    seal = hashlib.sha256(b'MLF.DIR.1\n' + header + locator + directory).digest()
    return bytes(contents + directory + locator + seal)


def blocks(blob, kind):
    offset = struct.unpack_from('<Q', blob, len(blob) - 48)[0]

    def number():
        nonlocal offset
        value = shift = 0
        while True:
            byte = blob[offset]
            offset += 1
            value |= (byte & 127) << shift
            if byte < 128:
                return value
            shift += 7

    result = []
    for _ in range(number()):
        start, length = number(), number()
        result.append(blob[start:start + length])
        width = number()
        offset += width + 32
    tools.require(envelope(kind, result) == blob, 'object control block boundaries')
    return result


def scheme(i):
    x = struct.pack('<q', i)
    return frame(b'TY\x01\x01' + op(41, 40) + x + op(40) + x + op(43, 46) + x + op(0))


def private_row(index, binder):
    # Rows contain no references to the enclosing text slots. Exchanging
    # these exact slices keeps both local zeroes and the value graph valid.
    x = struct.pack('<q', binder)
    xt = frame(b'XT\x01' + op(70, 0) + x + op(0, 0))
    return op(index, 0, 0, 0, 1) + x + op(0, 0, 0) + xt + op(1) + x + op(0)


def linked_row(index, source_slot, hint_slot, module, name):
    x = struct.pack('<q', 7)
    xt = frame(b'XT\x01' + op(70, 0) + x + op(1) + fresh(0, b'dep') + op(0))
    target = op(1, 0, 0) + fresh(hint_slot + 1, module) + fresh(hint_slot + 2, name) + var(180)
    return (op(index, 0, 1, 0, 0, 1, source_slot) + var(180) + op(1) +
            x + op(1) + fresh(hint_slot, b'dep') + target + xt + op(1) + x + op(1, hint_slot))


# Independent wire table, including exact symbol slots, schemes, hidden
# declarations, re-export, layout grant and a module with no bindings.
P = op(1) + fresh(0, b'P')
A, B, C = [P + fresh(1, n) for n in (b'A', b'B', b'C')]
Q = fresh(1, b'Q') + fresh(2, b'0123456789abcdef' * 4)
PATHS = op(1) + fresh(6, b'deps/Q.mlfci') + fresh(7, b'fedcba9876543210' * 4)
SCHEME = op(1) + scheme(70) + op(1)
DECL = op(26) + fresh(0, b'D') + op(0, 1) + fresh(1, b'Mk') + op(0)
PRIVATE = frame(b'DC\x02' + op(2) + DECL + op(26) + fresh(2, b'Hidden') + bytes(12))
PUBLIC = frame(b'DC\x02' + op(1) + DECL + bytes(10))
EMPTY = frame(b'DC\x02' + bytes(11))
VA = (A + op(2, 0) + fresh(2, b'f') + op(0, 1, 2) + var(180) + SCHEME +
      op(1, 0, 0, 1) + fresh(3, b'D') + var(181) + op(0) + PUBLIC)
VB = (B + op(2, 0) + fresh(2, b'g') + op(0, 1, 2) + var(180) + SCHEME +
      op(0) + fresh(3, b'alias') + op(0) + fresh(4, b'A') + fresh(5, b'f') + var(180) + SCHEME)
VIEWS = [VA, VB + EMPTY, C + op(0) + EMPTY]
A0, B0 = private_row(0, 11), private_row(3, 12)
A1, B1 = linked_row(1, 3, 5, b'B', b'g'), linked_row(2, 2, 4, b'A', b'f')
MA = (A + op(3, 1, 0, 0) + fresh(2, b'helper') + scheme(16) + op(0, 0, 0, 0, 1) +
      fresh(3, b'f') + var(180) + SCHEME + op(0, 1, 0, 0, 1) + fresh(4, b'D') + var(181) + op(0))
MB = (B + op(2, 0, 0, 0, 1) + fresh(2, b'g') + var(180) + SCHEME +
      op(1, 0, 0) + fresh(3, b'helper') + scheme(16) + op(0))
PARTS = [MA + PRIVATE + op(2) + A0 + A1, MB + EMPTY + op(2) + B0 + B1, C + op(0) + EMPTY + op(0)]
GROUPS = op(3, 1, 1, 0, 1, 2, 1, 2, 1, 1, 3)
COST = b'1965 59 785 311 387 1125 3115\n'


def fixture(views=VIEWS, parts=PARTS, groups=GROUPS, paths=PATHS, index=0, pin=None,
            object_logical=None, interface_logical=None):
    logical = P + op(1) + Q + var(len(views))
    logical += b''.join(fresh(i, digest(row)) for i, row in enumerate(views, 3))
    co = envelope(1, [(object_logical or logical) + groups, *parts], index)
    ci = envelope(2, [(interface_logical or logical) + paths + fresh(8, pin or digest(co)), *views])
    return ci, co


def edge_pair(stamp=b'direct', path=b'deps/Q.mlfci', version=3):
    # The header has its own text slots. Q is already in slot 1. The
    # interface has three extra slots for the dependency path and pins.
    def edges(start, tag):
        return (op(tag, 1, 1) + fresh(start, stamp) + op(3) +
                fresh(start + 1, b'A') + op(2) + fresh(start + 2, b'B') + op(1) +
                op(start + 2, 1, start + 1) + fresh(start + 3, b'C') + op(0, 0) +
                fresh(start + 4, compatibility_identity().encode()))

    logical = P + op(1) + Q + var(len(VIEWS))
    logical += b''.join(fresh(i, digest(row)) for i, row in enumerate(VIEWS, 3))
    co = envelope(1, [logical + GROUPS + edges(6, 3), *PARTS])
    header = logical + PATHS.replace(b'deps/Q.mlfci', path) + fresh(8, digest(co))
    return envelope(2, [header + edges(9, version), *VIEWS]), co


EDGES = b"""relocated
contract
stale artifact interface manifest
standalone binary section length/count mismatch
swapped artifact object pin
version artifact edges version
"""


def zero():
    logical = P + op(0, 0)
    co = envelope(1, [logical + op(0)])
    return envelope(2, [logical + op(0) + fresh(1, digest(co))]), co



def bad_pairs():
    ci, co = fixture()
    a, b, c = PARTS
    va, vb, vc = VIEWS
    # For each semantic rejection the directory, digests and full-file
    # object pin match the altered input. Never rely on a stale checksum.
    yield 'swap-private-zero', fixture(parts=[a.replace(A0, B0), b.replace(B0, A0), c]), 'pair artifact body owner'
    yield 'ordinal', fixture(parts=[a.replace(A0, op(4) + A0[1:]), b, c]), 'pair artifact definition index'
    yield 'parameter', fixture(parts=[a.replace(A0, private_row(0, 12)), b, c]), 'pair artifact parameter target'
    yield 'target', fixture(parts=[a.replace(A0, A0[:15] + op(1) + A0[16:]), b, c]), 'pair artifact parameter target'
    bad_name = A0[:-9] + struct.pack('<q', 99) + op(0)
    yield 'occurrence', fixture(parts=[a.replace(A0, bad_name), b, c]), 'pair artifact occurrence mismatch'
    yield 'missing-body', fixture(parts=[a, MB + EMPTY + op(1) + B1, c]), 'pair missing artifact body'
    yield 'repeat-body', fixture(parts=[a, MB + EMPTY + op(3) + B0 + B0 + B1, c]), 'pair duplicate artifact body'
    yield 'scope-order', fixture(parts=[b, a, c]), 'pair artifact module order'
    yield 'missing-module', fixture(parts=[a, b]), 'pair artifact module order'
    yield 'repeat-module', fixture(parts=[a, b, c, c]), 'pair artifact module order'
    yield 'scc-order', fixture(groups=GROUPS[:6] + op(2, 1) + GROUPS[8:]), 'pair artifact object manifest'
    yield 'logical', fixture(object_logical=P + op(0, 0)), 'pair artifact object manifest'
    yield 'path', fixture(paths=PATHS.replace(b'deps', b'else')), 'interface artifact interface manifest'
    yield 'prerequisite', fixture(paths=PATHS[:-1] + b'1'), 'interface artifact interface manifest'
    yield 'object-pin', fixture(pin=b'0' * 64), 'pair artifact object pin'
    yield 'pin-form', fixture(pin=b'A' * 64), 'interface artifact object pin'
    yield 'index', fixture(index=1), 'pair artifact block index'
    yield 'dc', fixture(parts=[a.replace(b'Mk', b'Mm'), b, c]), 'pair artifact interface projection'
    yield 'disclose', fixture(views=[va.replace(PUBLIC, PRIVATE), vb, vc]), 'interface artifact interface projection'
    yield 'alias', fixture(views=[va, vb.replace(b'alias', b'other'), vc]), 'interface artifact interface projection'
    yield 'reexport', fixture(views=[va, VB[:-len(SCHEME)] + op(1) + scheme(71) + op(1) + EMPTY, vc]), 'interface artifact interface projection'
    yield 'ty', fixture(parts=[a.replace(scheme(70), scheme(71)), b, c]), 'pair artifact interface projection'
    yield 'protection', fixture(parts=[a.replace(SCHEME, SCHEME[:-1] + op(0)), b, c]), 'pair artifact interface projection'
    yield 'version', fixture(parts=[op(2) + a[1:], b, c]), 'pair artifact payload version'
    yield 'flag', fixture(parts=[a.replace(SCHEME, SCHEME[:-1] + op(2)), b, c]), 'pair manifest tag'
    yield 'nested', fixture(parts=[a.replace(b'XT\x01', b'XT\x02'), b, c]), 'pair term version'
    yield 'length', fixture(parts=[a, b, c.replace(EMPTY, op(127) + EMPTY[1:])]), 'pair artifact section length'
    yield 'trailer', fixture(parts=[a, b, c + op(0)]), 'pair binary section length/count mismatch'
    yield 'no-manifest', (envelope(2, []), co), 'interface missing artifact manifest'
    yield 'wrong-kind', (co, ci), 'interface header magic'
    yield 'other-object', (ci, zero()[1]), 'pair artifact object pin'
    yield 'absent-object', (ci, None), 'pair cannot open byte reader'
    yield 'corrupt-directory', (ci, co[:-1] + op(co[-1] ^ 1)), 'pair directory digest'
    yield 'corrupt-block', (ci[:16] + op(2) + ci[17:], co), 'interface block digest'


def save(base, files):
    for ext, data in zip(('.mlfci', '.mlfco'), files):
        if data is not None:
            base.with_suffix(ext).write_bytes(data)


def bad_inputs(directory, cases):
    paths, errors = [], {}
    for name, files, error in cases:
        base = directory / name
        save(base, files)
        paths.append(str(base))
        errors[name] = error
    return paths, errors


def prefixes():
    ci, co = fixture()
    for kind, data in [('interface', ci), ('pair', co)]:
        for n in range(len(data)):
            files = (ci[:n], None) if kind == 'interface' else (ci, co[:n])
            error = 'short envelope' if n < 80 else 'footer magic'
            yield f'{kind}-{n}', files, kind + ' ' + error


def execute(output, binary, stack, label, lines, expected):
    def limit():
        resource.setrlimit(resource.RLIMIT_STACK, (stack * 2**20, stack * 2**20))

    request = ''.join(str(x) + '\n' for x in lines).encode()
    result = subprocess.run([binary], input=request, capture_output=True,
                            preexec_fn=limit, timeout=180)
    transcript = output / f'{label}-{stack}.stdout'
    transcript.write_bytes(result.stdout)
    if result.returncode or result.stderr or result.stdout != expected:
        n = next((i for i, (x, y) in enumerate(zip(result.stdout, expected)) if x != y),
                 min(len(result.stdout), len(expected)))
        raise ValueError(f'{label} at {stack} MiB failed, exit {result.returncode}, '
                         f'{result.stderr[:512]!r}, byte {n}, {result.stdout[n:n+80]!r} '
                         f'expected {expected[n:n+80]!r}, see {transcript}')
    return tools.sha(transcript)


def verify_pair(base, files):
    for ext, expected in zip(('.mlfci', '.mlfco'), files):
        path = base.with_suffix(ext)
        tools.require(path.read_bytes() == expected, 'different bytes ' + str(path))


# Keep the first error for each negative. In particular the projection
# and peer cases must pass structural reading before independent checking.
ADMISSION = b"""mutual
none
missing unknown artifact demand
whole
private-type artifact checking environment
protection artifact checking environment
modules artifact checking modules
cumulative type package work
orphan-interface artifact providers without local module
orphan-pair artifact providers without local module
elim-16
elim-alpha artifact checked type
closure
selected-invalid projection does not return one of its parameters
whole-invalid projection does not return one of its parameters
hidden-pattern artifact pattern permission
hidden-primitive artifact primitive permission
rights
layout artifact checking environment
update
update-binder artifact update binder
update-old artifact update binder
update-proof artifact update coverage
update-escape artifact update field
update-field artifact update field
update-ctor artifact update constructor
update-omit artifact update coverage
update-default artifact update default
peer artifact checked type
peer-whole artifact checked type
empty-module
hidden-constructor artifact constructor permission
nested artifact nested declarations
evidence Inst-Hyp unbound variable
kind invalid type constructor arity: a type of kind * cannot be applied
rebinding term binder already in scope
"""

# Explicit source declarations survive even if the new dependency graph
# splits the two recursive bindings into singleton components. Bytes must
# match the source group as well as the independently inferred result.
def verify_writes(prefix):
    for ext in ('.mlfci', '.mlfco'):
        def data(key):
            return Path(str(prefix) + key + ext)
        for before, after in [('-exact', '-new'), ('provider-16', 'provider-16-new'),
                              ('-control', '-new-edges'), ('-new-edges', '-identity')]:
            tools.require(data(before).read_bytes() == data(after).read_bytes(), 'source bytes ' + after)
        for key in ('provider-17-new', '-new-short', '-new-missing', '-new-extra', '-new-plain',
                    '-new-both', '-new-view', '-early', '-short-id'):
            tools.require(not data(key).exists(), 'rejected write ' + key)

    require_match = Path(str(prefix) + '-control.mlfco').read_bytes()
    tools.require(Path(str(prefix) + '-incomplete.mlfco').read_bytes() == require_match,
                  'incomplete object staging bytes')


FINAL = b"""declared-rhs
final-budget type package work
annotation final artifact recursive type
slot final artifact slot type
missing-last final artifact definition
extra-last final artifact coverage
plain artifact checked type
rhs final artifact body
equal-swap final artifact body
provider-16 accepted
provider-17 final artifact parameter type
ordinary-binder duplicate final artifact binder
extra-empty final artifact coverage
extra-one final artifact coverage
source-write
write-budget type package work
write-missing missing artifact body
write-extra artifact definition index
write-plain artifact checked type
write-both type package work
write-view artifact interface projection
write-edges
identity
identity-read-budget type package work
identity-write-budget type package work
identity-type artifact checked type
write-incomplete
"""


def pending_read(output, scratch, writer, reader, binary, stack):
    """Give a fresh process the writer's files and an independent source description."""
    prefix = scratch / f'{writer}-{stack}-final'
    live = scratch / f'{writer}-{reader}-{stack}.mlfci'

    def file(name, ext):
        return Path(f'{prefix}-{name}.{ext}')

    def pins(name):
        return b' '.join(digest(file(name, ext).read_bytes()) for ext in ('mlfci', 'mlfco'))

    # Both intact pairs must work with their own source. The reader
    # replaces the live CI after discovery and retries both pairings.
    live.write_bytes(file('entry', 'mlfci').read_bytes())
    for ext in ('mlfci', 'mlfco'):
        file('short', ext).write_bytes(file('entry', ext).read_bytes()[:79])
    file('version', 'mlfci').write_bytes(edge_pair(version=2)[0])
    before, after = pins('entry'), pins('changed')
    tools.require(all(x != y for x, y in zip(before.split(), after.split())), 'unchanged pair')
    expected = b"""recursive
recursive
exact
short type package work
unreachable artifact checked type
standalone truncated binary bitstream
%s
%s
new-old artifact object pin
old-new artifact object pin
literal final artifact body
-hint final artifact body
-moved artifact parameter target
dependency artifact interface manifest
provider artifact interface projection
edges artifact interface manifest
entry artifact interface manifest
import unavailable artifact symbol
parameter final artifact parameter type
scope artifact checking environment
primitive artifact primitive permission
layout mixed artifact layout scopes
short-ci short envelope
short-co short envelope
version artifact edges version
retained
""" % (before, after)
    transcript = execute(output, binary, stack, writer + '-pending-' + reader,
                         ['pending', prefix, live], expected)
    tools.require(live.read_bytes() == file('changed', 'mlfci').read_bytes(), 'CI not replaced')
    return transcript


def checked_artifacts(output, scratch, compiler, binaries):
    """Use the production plan driver, including a repeated output prefix."""
    work = scratch / 'plan'
    work.mkdir()
    builtin = work / 'builtin'
    prefixes = [work / name for name in ('a', 'b', 'c')]

    def pack(fields):
        return ''.join(f'{len(str(field))}:{field}' for field in fields)

    def write(name, text):
        path = work / name
        path.write_text(text, encoding='utf-8')
        return path

    def crate(name, tag, declarations, deps):
        source = write(tag + '.emlf', f'module {name} where\n{declarations}\n')
        return write(tag + '.spec', pack(['MLF-CRATE-1', f'fixture-{name.lower()}/0.1.0/library',
                                          '', 'false', pack([pack([name, source])]),
                                          pack(str(p) + '.mlfci' for p in deps),
                                          work / (tag + '-queries'), builtin]))

    a, b, c = prefixes
    original = crate('A', 'one', 'seed :: Int\nseed = 1', [])
    changed = crate('A', 'two', 'seed :: Int\nseed = 2', [])
    middle = crate('B', 'middle', 'import A (seed)\nanswer = seed', [a])
    good = crate('C', 'good', 'import B (answer)\nfinal = answer', [b])
    bad = crate('C', 'bad', 'import B (answer)\nfinal :: Bool\nfinal = answer', [b])
    broken = crate('C', 'broken', 'import B (answer)\nfinal =', [b])

    def plan(label, last):
        rows = [(original, a), (middle, b), (last, a)]
        return write(label, pack(['MLF-CRATE-PLAN-1', pack(pack(row) for row in rows)]))

    same = plan('same', original)
    stale = plan('stale', changed)
    command = [compiler, 'build', '--emit', 'checked-artifacts']
    mode = [*command, '--no-incremental']
    files = [p.with_suffix(ext) for p in prefixes for ext in ('.mlfci', '.mlfco')]

    def invoke(args, success):
        r = subprocess.run(args, cwd=work, capture_output=True, timeout=120)
        tools.require((r.returncode == 0) == success and (not success or not r.stderr),
                      f'unexpected status {r.returncode} for {args}: {r.stderr[:512]!r}')
        if not success:
            tools.require(r.returncode > 0 and r.stderr, 'missing ordinary compiler error')
        return r.stderr

    def build(args, steps, spec, success=True):
        return invoke([*args, '--steps', steps, spec, '-o', c], success)

    def clear():
        for path in files:
            path.unlink(missing_ok=True)

    def snapshot():
        tools.require(not list(work.rglob('*.mlfqr')) and not list(work.rglob('*.observed')),
                      'unexpected query or diagnostic publication')
        return [p.read_bytes() for p in files]

    tools.require(b'checked-artifacts requires --no-incremental' in build(command, same, good, False),
                  'missing explicit mode gate')
    tools.require(not any(p.exists() for p in files), 'wrote without --no-incremental')
    for args in ([good, '-o', '--target'], ['--steps', '--object-context', good, '-o', c],
                 [good, '-o', '--verify-artifacts']):
        tools.require(b'build --emit checked-artifacts' in invoke([*mode, *args], False),
                      'accepted an option as a plan path or prefix')
    build(mode, same, good)
    reference = snapshot()
    clear()
    build([*mode, '--verify-artifacts'], same, good)
    tools.require(snapshot() == reference, 'audited and direct artifacts disagree')

    # An explicit Prelude bypasses installation. A well-formed legacy
    # interface must still match the independent builtin, even when unused.
    explicit = crate('E', 'explicit', 'seed = 1', [builtin])
    invalid = crate('E', 'invalid', 'seed =', [builtin])
    verify = [*mode, '--verify-artifacts']
    invoke([*verify, explicit, '-o', c], True)
    syntax = invoke([*verify, invalid, '-o', c], False)
    tools.require(b'invalid.emlf' in syntax, 'explicit builtin syntax control')
    alternate = work / 'alternate'
    different = crate('E', 'different', 'seed = 1', [alternate])
    for engine, binary in binaries.items():
        for stack in tools.STACKS:
            for target in files[-2:]:
                target.unlink(missing_ok=True)
            path = alternate.with_suffix('.mlfci')
            execute(output, binary, stack, engine + '-builtin',
                    ['different-builtin', path], b'different-builtin\n')
            invalid = crate('E', 'invalid', 'seed =', [alternate])
            tools.require(invoke([*verify, invalid, '-o', c], False) == syntax, 'lost syntax priority')
            reason = invoke([*verify, different, '-o', c], False)
            tools.require(b'artifact builtin interface' in reason and bytes(path) in reason and
                          not any(p.exists() for p in files[-2:]), 'accepted different builtin')

    # An external CI cannot acquire authority from a previous process.
    for kind in ('checked-artifacts', 'checked'):
        for p in files[-2:]:
            p.unlink(missing_ok=True)
        reason = invoke([compiler, 'build', '--emit', kind, '--no-incremental',
                         good, '-o', c], False)
        tools.require(b'binary magic mismatch' in reason, 'unrelated external failure')
        tools.require(not any(p.exists() for p in files[-2:]), 'external metadata trusted')

    # The public signature remains Int, but B requires the original pin.
    syntax = build(mode, same, broken, False)
    tools.require(b'broken.emlf' in syntax and build(mode, stale, broken, False) == syntax, 'lost parse error priority')
    for spec in (good, bad):
        reason = build(mode, stale, spec, False)
        tools.require(b'changed artifact dependency' in reason and bytes(a.with_suffix('.mlfci')) in reason,
                      f'stale dependency reached C: {reason[:512]!r}')
        tools.require(not any(p.exists() for p in files[-2:]), 'published stale consumer')
        tools.require(files[0].read_bytes() != reference[0] and files[1].read_bytes() != reference[1]
                      and files[2].read_bytes() == reference[2], 'wrong repeated-prefix fixture')

    cases = []
    for engine, binary in binaries.items():
        for stack in tools.STACKS:
            clear()
            stdout = execute(output, binary, stack, engine + '-plan',
                             ['checked-plan', same, good, c, builtin.with_suffix('.mlfci')], b'checked-plan\n')
            tools.require(snapshot() == reference, 'plan changed across compilers or stack sizes')
            clear()
            changed = execute(output, binary, stack, engine + '-changed',
                                  ['changed-plan', stale, bad, c, builtin.with_suffix('.mlfci')],
                                  b'stale changed artifact dependency ' + bytes(files[0]) + b'\n')
            tools.require(not any(p.exists() for p in files[-2:]), 'wrote on stale graph')
            cases.append(dict(engine=engine, stack_mib=stack, stdout=stdout, stale=changed))
    return dict(runs=cases, pairs=[digest(b).decode() for b in reference])


GRAPH = b"""Y P
P Y
X X Y
repeat-path artifact graph location fixture-X/0.1.0/library
spoof artifact graph builtin
instance
dictionary artifact builtin symbol
same-package
same-package-denied artifact module selection
one owner
ambiguous artifact dependency module conflict
missing missing artifact package fixture-Y/0.1.0/library
duplicate artifact graph identity
role artifact graph path
noncanonical artifact graph noncanonical path
cycle cyclic artifact dependency fixture-X/0.1.0/library
order artifact provider location fixture-P/0.1.0/library -> fixture-Y/0.1.0/library
location artifact graph location fixture-X/0.1.0/library
interface-first artifact interface manifest
object artifact object pin
new Y
physical only
stale artifact provider pin fixture-P/0.1.0/library -> fixture-Y/0.1.0/library
answer
not-exported artifact direct visibility
protection artifact provider protection
not-selected artifact module selection
re-export
A.seed
"""


def module_frames(image):
    pos = 0
    for _ in range(6):
        start, size = pos, 0
        for shift in range(0, 35, 7):
            b = image[pos]
            pos += 1
            size |= (b & 127) << shift
            if b < 128:
                break
        tools.require(image[start:pos] == deps.varbytes(size) and pos + size <= len(image),
                      'bad module frame')
        yield image[pos:pos + size]
        pos += size
    tools.require(pos == len(image), 'extra module frame')


def check_cutoff_streams(work):
    """Read the private frames independently, including owners with no group."""
    modules, links, groups = [], [], 0
    for path in work.rglob('*.mlfgen'):
        _, _, co, tag, receipt, stream = module_frames(path.read_bytes())
        tools.require(tag == b'MLF-MODULES-3' and receipt, 'missing module receipt')
        rows = deps.parse_v2(stream)
        tools.require(rows['emission'] == hashlib.sha256(co).hexdigest(), 'wrong object pin')
        for owner, _, mode, guard, members, _, uses, _, _ in rows['groups']:
            who = rows['owners'][owner][1]
            if mode & 3 == 2:
                tools.require(mode & 4, f'missing module sentinel wildcard in {who}')
                modules.append(who)
                continue
            tools.require(not mode & 4 and not rows['class_insts'], f'spurious class reads in {who}')
            tools.require(guard and members, 'incomplete group proof')
            groups += 1
            for sym, facet in uses:
                supplier, name = rows['symbols'][sym][1:3]
                tools.require(rows['facets'][facet][0] == 10, 'wrong contract facet')
                links.append((who, rows['owners'][supplier][1], name))
    expected = [('OnlyFoo', 'Origin', 'foo'), ('OpenBoth', 'Origin', 'foo'),
                ('OnlyBar', 'Origin', 'bar'), ('Hidden', 'Origin', 'bar'),
                ('FarFoo', 'OnlyFoo', 'usingFoo'), ('FarBar', 'OnlyBar', 'usingBar')]
    sources = sorted(p.stem for p in work.glob('*.emlf'))
    tools.require(sorted(modules) == sources and groups == 11 and sorted(links) == sorted(expected),
                  f'wrong observed module dependencies: {modules}, {groups}, {links}')
    return sorted(links)


def symbol_cutoff(scratch, compiler):
    """Drive the real step planner. Each edit also runs a fresh artifact checker."""
    work = (scratch / 'cutoff').resolve()
    work.mkdir()
    store = work / 'store'
    store.mkdir(mode=0o700)
    env = {k: v for k, v in os.environ.items() if not k.startswith('MLF_')}
    env['MLF_CHECKED_STORE'] = str(store)

    def pack(fields):
        return ''.join(f'{len(str(f))}:{f}' for f in fields)

    def write(name, text):
        path = work / name
        path.write_text(text, encoding='utf-8')
        return path

    def source(name, text):
        return write(name + '.emlf', f'module {name} where\n{text}\n')

    def spec(name, rows, deps):
        members = pack(pack([who, source(who, body)]) for who, body in rows.items())
        return write(name + '.spec', pack(['MLF-CRATE-1', f'test-{name}/1.0.0/library', '', 'false',
                                           members, pack(deps), work / (name + '-cache'), work / 'builtin']))

    origin = 'foo = 5\nbar = 7'
    spare = 'seed = 8'
    a = spec('alpha', dict(Origin=origin, Spare=spare), [])
    b = spec('beta', dict(OnlyFoo='import Origin (foo)\nusingFoo = foo',
                          OnlyBar='import Origin (bar)\nusingBar = bar',
                          OpenBoth='import Origin\nimport Spare\nvisible = foo',
                          EmptyImport='import Origin ()\nunit = 19',
                          Hidden='import Origin hiding (foo)\nvisibleBar = bar',
                          Shadow='import Origin\nshadow foo = foo',
                          NoDecl=''), [work / 'alpha.mlfci'])
    c = spec('gamma', dict(FarFoo='import OnlyFoo (usingFoo)\nfarFoo = usingFoo',
                           FarBar='import OnlyBar (usingBar)\nfarBar = usingBar'), [work / 'beta.mlfci'])
    plan = write('steps', pack(['MLF-CRATE-PLAN-1', pack([pack([a, work / 'alpha']),
                                                          pack([b, work / 'beta'])])]))
    crates = ('alpha', 'beta', 'gamma')
    args = ['--steps', plan, c, '-o', work / 'gamma']

    def invoke(*flags, fresh=False, error=None, **extra):
        mode = (['checked-artifacts', '--no-incremental', '--verify-artifacts']
                if fresh else ['checked-modules'])
        result = subprocess.run([compiler, 'build', '--emit', *mode, *flags, *args], cwd=work,
                                capture_output=True, timeout=120, env={**env, **extra})
        tools.require(result.returncode == int(error is not None) and not result.stdout and
                      (error in result.stderr if error else not result.stderr),
                      f'cutoff {mode}: {result.returncode} {result.stderr[:512]!r}')
        return result.stderr

    def products(names=None):
        return {p.name: p.read_bytes() for name in (crates if names is None else names)
                for p in (work / f'{name}.mlfci', work / f'{name}.mlfco')}

    def reports():
        return [json.loads((work / (name + '.queries')).read_bytes()) for name in crates]

    comparisons = []

    def compare(**extra):
        invoke(**extra)
        pair, decisions = products(), reports()
        invoke(fresh=True)
        tools.require(products() == pair, f'cutoff changed fresh bytes: {decisions}')
        comparisons.append(dict(reports=decisions, sha256={file: hashlib.sha256(raw).hexdigest()
                                                         for file, raw in pair.items()}))
        return decisions

    def check(report, reason, dirty=(), calls=0, reused=0):
        actual = {r['module'] for r in report['modules'] if r['action'] == 'check'}
        tools.require(report['reason'] == reason and actual == set(dirty), f'{reason} {dirty}: {report}')
        if reason in ('exact', 'resealed'):
            tools.require(report['checked_modules'] == 0 and report['reused_modules'] == len(report['modules'])
                          and all(m['action'] == 'reuse' for m in report['modules']), report)
        if reason == 'partial':
            tools.require(report['work'] == dict(inference_calls=calls, accepted=calls, reused=reused,
                                                 rejected_trials=0) and not any(report['discarded'].values()),
                          f'wrong inference count: {report}')

    cold = compare()
    tools.require(all(r['reason'] == 'no-exact-generation' for r in cold), cold)
    baseline = products()
    links = check_cutoff_streams(work)
    for text in ('foo = 6\nbar = 7', origin, origin + '\nfresh = True', origin):
        source('Origin', text)
        upstream, middle, downstream = compare()
        check(upstream, 'partial', ['Origin'], len(text.splitlines()), 1)
        for r in (middle, downstream):
            check(r, 'resealed')
        if 'fresh' in text:
            for name, report, reused in [('beta', middle, 6), ('gamma', downstream, 2)]:
                tools.require(report['repinned'] and not any(report['discarded'].values()) and
                              report['work'] == dict(inference_calls=0, accepted=0,
                                                     reused=reused, rejected_trials=0), report)
                for suffix, kind in [('mlfci', 2), ('mlfco', 1)]:
                    file = f'{name}.{suffix}'
                    old, new = (blocks(raw[file], kind) for raw in (baseline, products()))
                    tools.require(old[0] != new[0] and old[1:] == new[1:], f'wrong reseal of {file}')
            invoke(MLF_DISK_AUDIT='1')
            for report in reports():
                check(report, 'exact')
        if text == origin:
            tools.require(products() == baseline, 'cutoff failed to reproduce the original pair')

    for text in ('foo = True\nbar = 7', origin):
        source('Origin', text)
        upstream, middle, downstream = compare(MLF_DISK_AUDIT='1')
        check(upstream, 'partial', ['Origin'], 2, 1)
        check(middle, 'partial', ['OnlyFoo', 'OpenBoth'], 2, 4)
        check(downstream, 'partial', ['FarFoo'], 1, 1)
        tools.require(middle['repinned'] and downstream['repinned'], 'missing transitive repin')
        invoke()
        for r in reports():
            check(r, 'exact')

    # Losing an upstream snapshot cuts off the old plan. A new verified
    # provider cannot stand in for the consumer's old provider.
    (work / 'alpha.mlfci').write_bytes(b'not a checked interface')
    source('Origin', 'foo = True\nbar = 7')
    lost = compare()
    tools.require([r['reason'] for r in lost] ==
                  ['damaged-generation', 'no-exact-generation', 'no-exact-generation'] and
                  [r['work']['inference_calls'] for r in lost] == [3, 6, 2], lost)
    source('Origin', origin)
    compare()
    tools.require(products() == baseline, 'bad plan recovery')

    # The other exported symbol has different readers, including a
    # hiding import. The lexical binder named foo is never an import.
    for text in ('foo = 5\nbar = True', origin):
        source('Origin', text)
        upstream, middle, downstream = compare()
        check(upstream, 'partial', ['Origin'], 2, 1)
        check(middle, 'partial', ['Hidden', 'OnlyBar'], 2, 4)
        check(downstream, 'partial', ['FarBar'], 1, 1)

    # A losing open import is absent from all previously selected symbols.
    # A new winner must still be diagnosed before entering group reuse.
    source('Spare', spare + '\nfoo = 1')
    before = products(crates[1:])
    diagnostic = b'OpenBoth.emlf: ambiguous name foo: Origin.foo, Spare.foo'
    actual = invoke(error=diagnostic)
    # Spare precedes Origin in the object schedule. Adding a group
    # shifts Origin's package ordinals without changing either body.
    check(json.loads((work / 'alpha.queries').read_bytes()), 'partial', ['Spare'], 2, 2)
    tools.require(products(crates[1:]) == before, 'published ambiguous consumers')
    tools.require(invoke(fresh=True, error=diagnostic) == actual, 'changed ambiguity diagnostic')
    source('Spare', spare)
    invoke(MLF_DISK_AUDIT='1')
    check(reports()[0], 'partial', ['Spare'], 1, 2)
    tools.require(products() == baseline, 'wrong recovery after ambiguity')
    for flags, extra in [(['--no-incremental'], {}), ([], {'MLF_INCREMENTAL': '0'})]:
        previous = {p: p.read_bytes() for p in store.iterdir() if p.is_file()}
        invoke(*flags, **extra)
        tools.require(products() == baseline and not list(work.glob('*.queries')) and
                      previous == {p: p.read_bytes() for p in store.iterdir() if p.is_file()},
                      'disabled cutoff changed an artifact or the store')
    # Within a group the ordered parameter list may run against the
    # stream's symbol numbering. Both orders must survive a round trip.
    source('OpenBoth', 'import Origin\nimport Spare\nvisible = (foo, bar)\nagain = (bar, foo)')
    compare(MLF_DISK_AUDIT='1')
    source('Origin', origin + '\nfresh = True')
    _, middle, downstream = compare(MLF_DISK_AUDIT='1')
    check(middle, 'resealed')
    check(downstream, 'resealed')
    original = comparisons
    comparisons = []

    # Change the saved term block, with and without a valid new directory.
    # Neither a valid outer seal nor the unchanged public CO is sufficient.
    for reseal in (False, True):
        saved = products()['beta.mlfco']
        hits = []
        for path in work.rglob('*.mlfgen'):
            fields = list(module_frames(path.read_bytes()))
            if fields[2] == saved:
                hits.append((path, fields))
        tools.require(len(hits) == 1, 'ambiguous private consumer generation')
        path, fields = hits[0]
        parts = blocks(saved, 1)
        i = max(range(2, len(parts)), key=lambda j: len(parts[j]))
        n = len(parts[i]) // 2
        parts[i] = parts[i][:n] + bytes([parts[i][n] ^ 1]) + parts[i][n + 1:]
        damaged = envelope(1, parts)
        if not reseal:
            end = 16 + sum(map(len, parts))
            damaged = damaged[:end] + saved[end:]
        tools.require(len(damaged) == len(saved) and damaged != saved, 'invalid payload control')
        fields[2] = damaged
        path.write_bytes(b''.join(map(frame, fields)))
        source('Origin', origin)
        _, middle, downstream = compare()
        tools.require(middle['reason'] == 'damaged-generation' and
                      downstream['reason'] == 'no-exact-generation', (middle, downstream))
        invoke(MLF_DISK_AUDIT='1')
        for report in reports():
            check(report, 'exact')
        source('Origin', origin + '\nfresh = True')
        compare()

    # A change in first-use order must update the remote index, even with
    # identical names, types and the same provider paths.
    source('Origin', origin)
    b = spec('beta', dict(Readers='import Origin\na = foo\nb = bar'), [work / 'alpha.mlfci'])
    short = write('short', pack(['MLF-CRATE-PLAN-1', pack([pack([a, work / 'alpha'])])]))
    crates = ('alpha', 'beta')
    args = ['--steps', short, b, '-o', work / 'beta']

    def order():
        _, consumer = compare()
        index = blocks(products()['beta.mlfco'], 1)[1]
        tools.require(index.count(b'foo') == index.count(b'bar') == 1, 'ambiguous index keys')
        return index.index(b'foo') < index.index(b'bar'), consumer

    first, _ = order()
    source('Readers', 'import Origin\na = bar\nb = foo')
    source('Origin', origin + '\nfresh = True')
    second, changed = order()
    tools.require(first != second and changed['checked_modules'] == 1 and
                  changed['work']['accepted'] == 2, changed)
    current, warm = order()
    tools.require(current == second, 'unstable index order')
    check(warm, 'exact')
    # The unsigned result is polymorphic. Its local evidence trial cannot
    # discharge the whole group. Replay that rejection before reusing it.
    source('Readers', 'import Origin\nclass Score a where { score :: a -> Int; score _ = 7 }\n'
                      'instance Score Int where {}\ncopy x = let n = score foo in (x, n)')
    _, before = compare()
    tools.require(before['work'] == dict(inference_calls=5, accepted=4,
                                         reused=0, rejected_trials=1), before)
    source('Origin', origin)
    _, replay = compare()
    check(replay, 'resealed')
    tools.require(replay['repinned'] and not any(replay['discarded'].values()) and
                  replay['work'] == dict(inference_calls=1, accepted=0,
                                         reused=4, rejected_trials=1), replay)
    pair = products()
    invoke('--verify-artifacts')
    tools.require(products() == pair and all(r['reason'] == 'unmanaged' for r in reports()),
                  'explicit verification reused a generation or changed the pair')
    for report in compare(MLF_DISK_AUDIT='1'):
        check(report, 'exact')

    # Add an instance of a class unused by this crate. Both readers of Alpha,
    # including the rejected local trial, must retain the same dependencies.
    controls, comparisons = comparisons, []
    declarations = ('class Alpha a where { alpha :: a -> Int; alpha _ = 1 }\n'
                    'class Beta a where { beta :: a -> Int; beta _ = 2 }\nseed = 3\n')
    first = 'instance Alpha Int where {}\n'
    other = 'instance Beta Bool where {}\n'
    same = 'instance Alpha Bool where {}\n'
    api = spec('provider', dict(Api=declarations + first), [])
    client = spec('user', dict(Client='import Api\nselected = alpha seed\nindependent = seed\n'
                                     'poly x = let n = alpha seed in (x,n)'), [work / 'provider.mlfci'])
    plan = write('instance-plan', pack(['MLF-CRATE-PLAN-1', pack([pack([api, work / 'provider'])])]))
    crates = ('provider', 'user')
    args = ['--steps', plan, client, '-o', work / 'user']

    def buckets():
        # The store can retain both generations. Select the current image
        # by both public products, independently of report or file order.
        pair = products(['user'])
        found = []
        for path in work.rglob('*.mlfgen'):
            _, ci, co, _, _, stream = module_frames(path.read_bytes())
            if (ci, co) != (pair['user.mlfci'], pair['user.mlfco']):
                continue
            rows = deps.parse_v2(stream)
            reads = []
            for owner, _, mode, _, members, _, _, _, queries in rows['groups']:
                if mode & 3 == 2:
                    continue
                tools.require(not mode & 4 and len(members) == 1, 'inexact instance test group')
                names = []
                for entry in queries:
                    consumer, symbol, pin = rows['class_insts'][entry]
                    tools.require(consumer == owner, 'wrong class query owner')
                    names.append((rows['symbols'][symbol][2], pin))
                reads.append((members[0], names))
            tools.require(sorted([n for n, _ in r] for _, r in reads) == [[], ['Alpha'], ['Alpha']],
                          f'unexpected class reads: {reads}')
            found.append(sorted(reads))
        tools.require(found and all(r == found[0] for r in found), 'missing or inconsistent instance trace')
        return found[0]

    compare(MLF_DISK_AUDIT='1')
    saved = buckets()
    for instances in (other + first, first):
        source('Api', declarations + instances)
        _, same_reads = compare(MLF_DISK_AUDIT='1')
        check(same_reads, 'resealed')
        tools.require(same_reads['repinned'] and not any(same_reads['discarded'].values()) and
                      same_reads['work'] == dict(inference_calls=1, accepted=0, reused=3, rejected_trials=1)
                      and buckets() == saved, same_reads)
    source('Api', declarations + first + same)
    _, changed_reads = compare(MLF_DISK_AUDIT='1')
    tools.require(changed_reads['checked_modules'] == 1 and changed_reads['work']['accepted'] > 0 and
                  buckets() != saved, changed_reads)
    # Make *both* classes active in the consumer. A suffix for Beta
    # leaves Alpha's evidence alone. A prefix changes its XName even
    # though its stable declaration, type and position within Alpha agree.
    beta_int = 'instance Beta Int where {}\n'
    active = first + beta_int
    source('Api', declarations + active)
    spec('user', dict(Client='import Api\nselected = alpha seed',
                      UseBeta='import Api\napply = beta seed',
                      Independent='import Api\nunused = seed'), [work / 'provider.mlfci'])
    compare(MLF_DISK_AUDIT='1')
    for instances, dirty in [(active + other, ['UseBeta']), (active, ['UseBeta']),
                             (other + active, ['Client', 'UseBeta']), (active, ['Client', 'UseBeta']),
                             (active + same, ['Client'])]:
        source('Api', declarations + instances)
        _, changed = compare(MLF_DISK_AUDIT='1')
        check(changed, 'partial', dirty, len(dirty), 3 - len(dirty))
    invoke(MLF_DISK_AUDIT='1')
    for report in reports():
        check(report, 'exact')

    # The public fingerprint sorts the instances. Swapping just the last
    # two still changes the position of the dictionary used by UseBeta.
    # Compare *before* any warm read could repair a stale consumer.
    initial = first + other + same + beta_int
    swapped = first + other + beta_int + same
    source('Api', declarations + initial)
    compare()
    for instances, options in [(swapped, {}), (initial, {'MLF_DISK_AUDIT': '1'})]:
        before = products()['user.mlfco']
        source('Api', declarations + instances)
        _, changed = compare(**options)
        tools.require(changed['checked_modules'] > 0 and products()['user.mlfco'] != before, changed)
        for report in compare(MLF_DISK_AUDIT='1'):
            check(report, 'exact')

    # Without a recoverable provider generation the consumer cannot
    # recover the old order from its dependency's semantic fingerprint.
    (work / 'provider.mlfco').write_bytes(b'damaged')
    source('Api', declarations + swapped)
    upstream, downstream = compare()
    tools.require(upstream['reason'] == 'damaged-generation' and
                  downstream['reason'] == 'no-exact-generation', (upstream, downstream))
    for report in compare(MLF_DISK_AUDIT='1'):
        check(report, 'exact')
    source('Api', declarations.replace('seed = 3', 'seed = 4') + swapped)
    _, stable = compare()
    check(stable, 'resealed')
    return dict(comparisons=original, controls=controls, links=links, class_edits=comparisons,
                ambiguity=actual.decode('utf-8'))


def stale_module_result(work, name, block):
    """Model a stale writer with consistent outer pins, including the private head."""
    prefix = work / name
    base = 'checked-' + digest(os.fsencode(prefix)).decode()
    commit = work / 'store' / (base + '.commit')
    record = commit.read_bytes()
    slot, = [p for p in work.rglob(base + '.*.mlfgen') if digest(p.read_bytes()) in record]
    old = slot.read_bytes()
    fields = list(module_frames(old))
    ci, co = fields[1:3]
    views, pieces = blocks(ci, 2), blocks(co, 1)
    if block == 0:
        # Still decodable, but the CO no longer binds the first CI surface.
        expected = digest(views[1])
        tools.require(pieces[0].count(expected) == 1, 'missing surface fingerprint')
        pieces[0] = pieces[0].replace(expected, digest(b'stale surface'))
    else:
        # The original SCC index and the final bodies have separate codecs.
        tools.require(pieces[block][0] == 1, 'missing result version')
        pieces[block] = b'\x02' + pieces[block][1:]
    fields[2] = envelope(1, pieces)
    tools.require(views[0].count(digest(co)) == 1, 'missing object pin')
    views[0] = views[0].replace(digest(co), digest(fields[2]))
    fields[1] = envelope(2, views)
    image = b''.join(map(frame, fields))
    tools.require(len(image) == len(old) and record.count(digest(old)) == 1, 'bad generation fixture')
    slot.write_bytes(image)
    record = record.replace(digest(old), digest(image))
    commit.write_bytes(record)
    commit.with_suffix('.intent').write_bytes(digest(record))
    for ext in ('.mlfci', '.mlfco'):
        prefix.with_suffix(ext).unlink()
    return fields[1:3]


def checked_modules(scratch, compiler):
    """Exercise package reuse, mirror recovery and dependency changes on the host."""
    work = (scratch / 'modules').resolve()
    work.mkdir()
    store = work / 'store'
    store.mkdir(mode=0o700)
    env = {k: v for k, v in os.environ.items() if not k.startswith('MLF_')}
    env['MLF_CHECKED_STORE'] = str(store)

    def pack(fields):
        return ''.join(f'{len(str(f))}:{f}' for f in fields)

    def write(name, text):
        path = work / name
        path.write_text(text, encoding='utf-8')
        return path

    def spec(name, sources, deps=()):
        entries = pack(pack([key, write(key + '.emlf', f'module {key} where\n{body}\n')])
                       for key, body in sources.items())
        return write(name + '.spec', pack(['MLF-CRATE-1', f'test-{name}/1.0.0/library', '', 'false',
                                           entries, pack(deps), work / (name + '-cache'), work / 'builtin']))

    def invoke(*args, emit='checked-modules', error=None, outer=()):
        result = subprocess.run([compiler, *outer, 'build', '--emit', emit, *args], cwd=work,
                                capture_output=True, timeout=120, env=env)
        tools.require(result.returncode == int(error is not None) and not result.stdout and
                      (error in result.stderr if error else not result.stderr),
                      f'{emit} {args}: {result.returncode} {result.stderr[:512]!r}')

    alpha = dict(A='import B ()\nseed :: Int\nseed = 42', B='import A (seed)\nrelay = seed',
                 Empty='', Self='import Self ()\nlocal = 5')
    a = spec('alpha', alpha)
    b = spec('beta', dict(Client='import B (relay)\nresult = relay'), [work / 'alpha.mlfci'])
    plan = write('steps', pack(['MLF-CRATE-PLAN-1', pack([pack([a, work / 'alpha'])])]))
    args = ['--steps', plan, b, '-o', work / 'beta']
    # The installer and the first step must preserve even a later, as yet unread spec.
    for path, error in [('builtin.mlfci', b'unsafe implicit Prelude path'),
                        ('alpha.queries', b'unsafe crate output path')]:
        target = write(path, b.read_text())
        invoke('--steps', plan, target, '-o', work / 'beta', error=error)
        tools.require(target.read_bytes() == b.read_bytes() and not (work / 'beta.mlfci').exists(), path)
        target.unlink()
    invoke('--no-incremental', 'missing.spec', '-o', '.', emit='checked-artifacts',
           error=b'crate specification does not exist')
    invoke('--no-incremental', '--verify-artifacts', *args, emit='checked-artifacts')
    pairs = {p: p.read_bytes() for name in ('alpha', 'beta')
             for p in [work / (name + '.mlfci'), work / (name + '.mlfco')]}
    reports = [work / (name + '.queries') for name in ('alpha', 'beta')]
    groups = [[('A', 'A', False), ('B', 'A', False), ('Empty', 'Empty', False), ('Self', 'Self', True)],
              [('Client', 'Client', False)]]

    def counts(inferred=0, reused=0):
        return dict(inference_calls=inferred, accepted=inferred, reused=reused, rejected_trials=0)

    def check(reasons, statuses, *flags, outer=(), suffix=()):
        invoke(*flags, *args, *suffix, outer=outer)
        for report, rows, reason, (ci, co) in zip(reports, groups, reasons, statuses, strict=True):
            exact = reason == 'exact'
            comparison = 'same' if exact else 'unknown'
            expected = dict(format='MLF-MODULE-REPORT-1', crate=f'test-{report.stem}/1.0.0/library',
                            reason=reason, interface_file=ci, object_file=co,
                            checked_modules=0 if exact else len(rows), reused_modules=len(rows) if exact else 0,
                            modules=[dict(module=m, component=c, self_import=s, action='reuse' if exact else 'check',
                                          interface=comparison, implementation=comparison) for m, c, s in rows])
            if not exact:
                expected.update(repinned=False, work=counts(3 if report.stem == 'alpha' else 1), discarded=counts())
            tools.require(json.loads(report.read_bytes()) == expected, f'wrong {reason} report for {report}')
        tools.require(all(p.read_bytes() == raw for p, raw in pairs.items()), 'typed pair changed')

    written = ('written', 'written')
    retained = ('retained', 'retained')
    check(['no-exact-generation'] * 2, [written] * 2)
    check(['exact'] * 2, [retained] * 2)
    (work / 'alpha.mlfci').unlink()
    (work / 'beta.mlfco').unlink()
    check(['exact'] * 2, [('restored', 'retained'), ('retained', 'restored')])
    for path in [*pairs, *reports]:
        path.unlink()
    check(['exact'] * 2, [('restored', 'restored')] * 2)
    (work / 'alpha.mlfco').write_bytes(b'wrong object')
    check(['damaged-generation', 'exact'], [written, retained])
    check(['unmanaged'] * 2, [written] * 2, '--verify-artifacts')
    invoke('--no-incremental', *args)
    tools.require(not any(p.exists() for p in reports), 'stale module report')
    check(['exact'] * 2, [retained] * 2)

    # Ordinary exact recovery trusts the committed pair. ICH must detect
    # a stale result in a plan step or the root and keep canonical hits.
    ich = '-Zincremental-verify-ich'
    for name, block, outer, flags, suffix in [('alpha', 0, [ich], [], []),
                                               ('beta', 1, [], [ich], []),
                                               ('alpha', 2, [], [], [ich])]:
        stale = stale_module_result(work, name, block)
        invoke(*(args if name == 'beta' else [a, '-o', work / name]))
        hit = json.loads((work / (name + '.queries')).read_bytes())
        tools.require(hit['reason'] == 'exact' and
                      [(work / (name + ext)).read_bytes() for ext in ('.mlfci', '.mlfco')] == stale,
                      'expected ordinary header-only recovery')
        reasons = ['damaged-generation' if r.stem == name else 'exact' for r in reports]
        statuses = [written if r.stem == name else retained for r in reports]
        check(reasons, statuses, *flags, outer=outer, suffix=suffix)
        check(['exact'] * 2, [retained] * 2, ich)
    env['MLF_INCREMENTAL'] = '0'
    check(['exact'] * 2, [retained] * 2, ich)
    del env['MLF_INCREMENTAL']
    check(['unmanaged'] * 2, [written] * 2, ich, '--verify-artifacts')
    invoke('--no-incremental', ich, *args, error=b'cannot be combined')
    invoke(ich, *args, outer=[ich], error=b'Crate compilation')
    invoke(*args[:-1], ich, error=b'Crate compilation')
    invoke('--no-incremental', ich, *args, emit='checked-artifacts', error=b'does not support')

    # Changing either member of the import cycle checks both. The self
    # edge in the other component must not turn into a package-wide miss.
    def edit(file, before, after, dirty, inferred, *flags):
        path = work / file
        original = path.read_text(encoding='utf-8')
        tools.require(original.count(before) == 1, file)
        for content in (original.replace(before, after), original):
            write(file, content)
            invoke(*flags, *args)
            report = json.loads(reports[0].read_bytes())
            changed = {r['module'] for r in report['modules'] if r['action'] == 'check'}
            tools.require(report['reason'] == 'partial' and changed == dirty and not report['repinned']
                          and report['work'] == counts(inferred, 3 - inferred) and report['discarded'] == counts(),
                          f'wrong cutoff after editing {file}: {report}')
            partial = {p: p.read_bytes() for p in pairs}
            invoke('--no-incremental', '--verify-artifacts', *args, emit='checked-artifacts')
            tools.require(all(p.read_bytes() == raw for p, raw in partial.items()), 'partial pair differs')
        check(['exact'] * 2, [retained] * 2)

    edit('A.emlf', 'seed = 42', 'seed = 43', {'A', 'B'}, 2)
    edit('Self.emlf', 'local = 5', 'local = 6', {'Self'}, 1)
    edit('A.emlf', 'seed = 42', 'seed = 43', {'A', 'B'}, 2, ich)

    # The inferred public type changes, but neither the other local
    # component nor the external consumer uses that symbol.
    edit('Self.emlf', 'local = 5', 'local = True', {'Self'}, 1)

    # Both modules need checking, but a trial has reused the independent
    # group in Reader. Discard the entire trial and count its work separately.
    trial = spec('trial', dict(Input='item = 5', Reader='import Input (item)\ncopy = item\nother = 3'))
    trial_args = [trial, '-o', work / 'trial']
    invoke(*trial_args)
    write('Input.emlf', 'module Input where\nitem = True\n')
    invoke(*trial_args)
    fallback = json.loads((work / 'trial.queries').read_bytes())
    tools.require(fallback['reason'] == 'full-fallback' and not fallback['repinned']
                  and fallback['checked_modules'] == 2 and fallback['reused_modules'] == 0
                  and fallback['work'] == counts(3) and fallback['discarded'] == counts(2, 1),
                  f'wrong abandoned trial: {fallback}')
    full = {path: path.read_bytes() for path in (work / 'trial.mlfci', work / 'trial.mlfco')}
    invoke('--no-incremental', '--verify-artifacts', *trial_args, emit='checked-artifacts')
    tools.require(all(path.read_bytes() == data for path, data in full.items()), 'fallback changed fresh bytes')
    invoke(*trial_args)
    hit = json.loads((work / 'trial.queries').read_bytes())
    tools.require(hit['reason'] == 'exact' and hit['reused_modules'] == 2 and hit['checked_modules'] == 0
                  and all(path.read_bytes() == data for path, data in full.items()), f'wrong trial recovery: {hit}')

    # A valid prior table with different members is a miss, even on shrink.
    renamed = {('Other' if key == 'Empty' else key): value for key, value in alpha.items()}
    for sources in (renamed, dict(alpha, Other=''), alpha):
        spec('alpha', sources)
        invoke(*args)
        report = json.loads(reports[0].read_bytes())
        tools.require(report['reason'] == 'no-exact-generation' and report['reused_modules'] == 0,
                      f'wrong module table miss: {report}')
    (work / 'Other.emlf').unlink()
    check(['exact'] * 2, [retained] * 2)

    # A saved consumer still needs this invocation's installed interface pins.
    builtin = work / 'builtin.mlfci'
    provider = work / 'alpha.mlfci'
    for path in [a, work / 'alpha.mlfco', work / 'builtin.mlfco',
                 *(work / (name + '.emlf') for name, _, _ in groups[0])]:
        path.unlink()

    def installed(pin):
        rows = pack([pack(['mlf:builtin-shared-haskell-v1:16', builtin, digest(builtin.read_bytes()).decode(), '', '']),
                     pack(['test-alpha/1.0.0/library', provider, pin, '', builtin])])
        return write('installed', pack(['MLF-CRATE-PLAN-2', rows, '']))

    steps = installed(digest(pairs[provider]).decode())
    client_args = ['--steps', steps, b, '-o', work / 'client']
    invoke(*client_args)
    for ext in ('.mlfci', '.mlfco'):
        (work / ('client' + ext)).unlink()
    installed('0' * 64)
    invoke(*client_args, error=b'installed artifact pin')
    tools.require(not (work / 'client.mlfci').exists() and not (work / 'client.mlfco').exists(),
                  'restored with a stale provider pin')
    installed(digest(pairs[provider]).decode())
    invoke(*client_args)
    report = json.loads((work / 'client.queries').read_bytes())
    tools.require(report['reason'] == 'exact' and report['reused_modules'] == 1 and
                  all((work / ('client' + ext)).read_bytes() == pairs[work / ('beta' + ext)]
                      for ext in ('.mlfci', '.mlfco')), 'installed consumer restoration')
    # A private edit in Origin changes two physical pins in Top's
    # postorder, even though Top imports only Relay.
    origin = spec('origin', dict(Origin='seed :: Int\nseed = 42'))
    relay = spec('relay', dict(Relay='import Origin (seed)\nforward = seed'), [work / 'origin.mlfci'])
    top = spec('top', dict(Top='import Relay (forward)\nvalue = forward'), [work / 'relay.mlfci'])
    chain = write('chain', pack(['MLF-CRATE-PLAN-1', pack([pack([origin, work / 'origin']),
                                                          pack([relay, work / 'relay'])])]))
    chain_args = ['--steps', chain, top, '-o', work / 'top']

    def products():
        return {name + ext: (work / (name + ext)).read_bytes()
                for name in ('origin', 'relay', 'top') for ext in ('.mlfci', '.mlfco')}

    def decision(name, reason):
        report = json.loads((work / (name + '.queries')).read_bytes())
        reuse = reason in ('exact', 'resealed')
        status = 'retained' if reason == 'exact' else 'written'
        tools.require(report['reason'] == reason and report['checked_modules'] == int(not reuse)
                      and report['reused_modules'] == int(reuse)
                      and report['interface_file'] == report['object_file'] == status,
                      f'{name} expected {reason}, got {report}')

    invoke(*chain_args)
    original = products()
    write('Origin.emlf', 'module Origin (seed) where\nhidden = 43\nseed :: Int\nseed = hidden\n')
    invoke(*chain_args)
    decision('origin', 'no-exact-generation')
    edited = products()
    for name in ('relay', 'top'):
        decision(name, 'resealed')
        tools.require(edited[name + '.mlfci'] != original[name + '.mlfci'] and
                      edited[name + '.mlfco'] == original[name + '.mlfco'], f'wrong reseal for {name}')
    invoke('--no-incremental', '--verify-artifacts', *chain_args, emit='checked-artifacts')
    tools.require(products() == edited, 'resealed output differs from full verification')
    invoke(*chain_args)
    for name in ('origin', 'relay', 'top'):
        decision(name, 'exact')
    write('Origin.emlf', 'module Origin where\nhidden = 43\nseed :: Int\nseed = hidden\n')
    invoke(*chain_args)
    decision('origin', 'no-exact-generation')
    for name in ('relay', 'top'):
        decision(name, 'resealed')
    edited = products()
    invoke('--no-incremental', '--verify-artifacts', *chain_args, emit='checked-artifacts')
    tools.require(products() == edited, 'symbol cutoff differs from full verification')

    # Revert the public edit under ICH. Verify the saved results even
    # when the downstream replay operates on encoded term blocks.
    write('Origin.emlf', 'module Origin (seed) where\nhidden = 43\nseed :: Int\nseed = hidden\n')
    invoke(ich, *chain_args)
    for name in ('relay', 'top'):
        decision(name, 'resealed')
    restored = products()
    invoke('--no-incremental', '--verify-artifacts', *chain_args, emit='checked-artifacts')
    tools.require(products() == restored, 'ICH relay differs from full verification')
    invoke(ich, *chain_args)
    for name in ('origin', 'relay', 'top'):
        decision(name, 'exact')

    # Bare deriving in the guest syntax uses the intrinsic class even
    # when the source import supplies only Int. The selector stays hidden.
    shown = spec('shown', dict(Shown='import MLF.Primitive (Int)\ndata Tag = T Int deriving Show'))
    args = [shown, '-o', work / 'shown']
    invoke('--no-incremental', '--verify-artifacts', *args, emit='checked-artifacts')
    reference = {work / ('shown' + ext) for ext in ('.mlfci', '.mlfco')}
    expected = {path: path.read_bytes() for path in reference}
    for reason in ('no-exact-generation', 'exact'):
        invoke(*args)
        decision('shown', reason)
        tools.require(all(p.read_bytes() == b for p, b in expected.items()), 'derived Show output')
    wide = spec('wide', dict(Wide='import MLF.Primitive\nrender = showsPrec 11 True []'))
    invoke('--no-incremental', '--verify-artifacts', wide, '-o', work / 'wide', emit='checked-artifacts')
    denied = spec('denied', dict(Denied='import MLF.Primitive hiding (showsPrec)\nbad = showsPrec'))
    invoke(denied, '-o', work / 'denied', error=b'name is not in scope: showsPrec\n')
    return {p.name: digest(raw).decode() for p, raw in pairs.items()}


def installed_links(scratch, compiler, producer):
    """The old reader supplies the code generation oracle for the same sources."""
    work = (scratch / 'installed').resolve()
    work.mkdir()

    def pack(fields):
        return ''.join(f'{len(str(f))}:{f}' for f in fields)

    def write(name, text):
        file = work / name
        file.write_text(text, encoding='utf-8')
        return file

    def command(*args, error=None):
        p = subprocess.run([compiler, *args], cwd=work,
                           capture_output=True, timeout=120)
        ok = (p.returncode == 0 and not p.stderr if error is None else
              p.returncode == 1 and not p.stdout and error in p.stderr)
        tools.require(ok, f'installed {args}: {p.returncode} {p.stderr[:512]!r}')
        return p.stdout

    def invoke(*args, error=None):
        return command('build', '--emit', *args, error=error)

    def package(name, body, deps, entry=''):
        exports = 'main' if entry else 'seed'
        source = write(name + '.emlf', f'module {name} ({exports}) where\n{body}\n')
        identity = f'sample-{name}/1.0.0/' + ('app' if entry else 'library')
        spec = write(name + '.spec', pack(['MLF-CRATE-1', identity, entry, 'false',
                                          pack([pack([name, source])]), pack(deps),
                                          work / (name + '-cache'), work / 'builtin']))
        return identity, source, spec

    def row(identity, key, deps=()):
        ci, co = [work / (key + ext) for ext in ('.mlfci', '.mlfco')]
        implicit = '' if key == 'builtin' else work / 'builtin.mlfci'
        installed = pack([identity, ci, tools.sha(ci), pack(deps), implicit])
        return pack([installed, co, tools.sha(co)])

    def program(label, *options):
        path = work / (label + '.o')
        ir = invoke('llvm', '--interface', main, *options)
        invoke('object', '--object', path, '--interface', main, *options)
        tools.require(ir and path.stat().st_size, 'missing program output')
        return digest(ir).decode(), tools.sha(path)

    api, main = work / 'Api.mlfci', work / 'Main.mlfci'
    lib, a, first = package('Api', 'hidden :: Int -> Int\nhidden x = x + 0\nseed :: Int\nseed = hidden 42', [])
    # Keep the projection and its use in different original groups.
    app, b, last = package('Main', '''import MLF.Primitive
import Api (seed)
choose a b c = b
value = choose 1 seed 3
main :: IO ()
main = printInt value''', [api], 'Main')
    steps = write('steps', pack(['MLF-CRATE-PLAN-1', pack([pack([first, work / 'Api'])])]))
    build = ['--steps', steps, last, '-o', work / 'Main']
    invoke('checked', '--no-incremental', *build)
    expected = program('old')
    invoke('checked-artifacts', '--no-incremental', '--verify-artifacts', *build)
    for path in (a, b, first, last, steps):
        path.unlink()
    tools.require(not list(work.glob('*.queries')), 'unexpected queries')
    rows = [row('mlf:builtin-shared-haskell-v1:16', 'builtin'), row(lib, 'Api'),
            row(app, 'Main', [api])]
    plan = write('link.plan', pack(['MLF-CRATE-LINK-1', pack(rows)]))
    tools.require(expected == program('new', '--installed', plan), 'installed program differs')
    invoke('llvm', '--interface', api, '--installed', plan, error=b'installed artifact root')
    bad = write('stale.plan', pack(['MLF-CRATE-LINK-1', pack([*rows[:-1], rows[-1][:-64] + '0' * 64])]))
    invoke('llvm', '--interface', main, '--installed', bad, error=b'installed object pin')

    library = write('lib.plan', pack(['MLF-CRATE-LINK-1', pack(rows[:-1])]))
    request = dict(format='mlf-native-request-v1', kind='library', identity='b' * 64,
                   contract='contract.json')
    args = ['library-llvm', api, '--installed', library, '--native-request']
    malformed = write('invalid.json', json.dumps(dict(request, checked_closure=[])))
    invoke(*args, malformed, error=b'expected installed proof object')
    valid = write('valid.json', json.dumps(request))
    before = tools.sha(api)
    alias = work / 'contract.json.new'
    alias.hardlink_to(api)
    invoke(*args, valid, error=b'installed output overlaps')
    tools.require(alias.samefile(api) and tools.sha(api) == before and not (work / 'contract.json').exists(),
                  'failed link modified a checked input or published a contract')
    alias.unlink()
    llvm = invoke(*args, valid)
    contract = json.loads((work / 'contract.json').read_bytes())
    tools.require(llvm and contract['status'] == 'eligible' and contract['crate_id'] == lib,
                  'missing installed provider contract')
    # The same resolver identity addresses distinct physical factories.
    # Neither the library nor the caller may use the private identity worker.
    def save(name, value):
        return write(name, json.dumps(value, default=str))

    def pin(path):
        return dict(path=path, sha256=tools.sha(path))

    isolated = write('isolated.plan', pack(['MLF-CRATE-LINK-2', pack(rows)]))
    provider = write('provider.plan', pack(['MLF-CRATE-LINK-2', pack(rows[:-1])]))
    for link in (plan, isolated):
        output = command('--run-crate', main, '--installed', link, '--', '--installed', 'ignored')
        tools.require(output in (b'42\n', b'42\r\n'), 'installed interpreter result differs')
        command('--run-crate', api, '--installed', link, error=b'installed artifact root')
    command('--run-crate', main, '--installed', bad, error=b'installed object pin')
    command('--run-crate', main, error=b'binary magic mismatch')
    invoke('llvm', '--interface', main, '--installed', isolated,
           error=b'isolated link requires a native request')
    args = ['library-llvm', api, '--installed', provider, '--native-request']
    invoke(*args, save('table.json', dict(request, unfoldings='table.mlfu')),
           error=b'cannot publish unfoldings')
    direct = [dict(crate_id=lib, identity=request['identity'], workers=[])]
    invoke(*args, save('direct.json', dict(request, direct_providers=direct)),
           error=b'cannot use direct providers')
    tools.require(not (work / 'table.mlfu').exists() and
                  json.loads((work / 'contract.json').read_bytes()) == contract,
                  'rejected request published output')
    target = 'x86_64-unknown-linux-gnu'
    obj = work / 'api.o'
    invoke('library-object', '--object', obj, '--target', target, *args[1:], valid)
    public = json.loads((work / 'contract.json').read_bytes())
    abi = 'mlf-crate-boxed/3'
    identity = digest((abi + '\n' + request['identity']).encode()).decode()
    seed = next(r for r in contract['exports'] if 'seed' in r['key'])
    tools.require(len(contract['exports']) == 2 and public['exports'] == [dict(seed, slot=0)]
                  and public['identity'] == identity and public['export_abi'] == abi
                  and 'direct_workers' not in public and 'direct_imports' not in public,
                  'unexpected isolated factory layout')

    clang = Path(shutil.which('clang')).resolve()
    probe = subprocess.check_output([clang, '--target=' + target, '-S', '-x', 'c', '-',
                                     '-emit-llvm', '-o', '-'], input=b'')
    layout = probe.split(b'target datalayout = "')[1].split(b'"')[0].decode()
    machine = save('target.json', dict(target_triple=target, data_layout=layout,
                   primitive_abi=producer['primitive_abi'], runtime_abi=public['runtime_abi'],
                   builtin_interface=producer['builtin_interface'], export_abi=abi,
                   clang=pin(clang), compiler=pin(compiler)))
    signatures = [dict(crate_id=key, sha256=tools.sha(path)) for key, path in
                  [('mlf:builtin-shared-haskell-v1:16', work / 'builtin.mlfci'), (lib, api)]]

    def consume(record, expected, error=None, wrong_object=False, **extra):
        dep = dict(crate_id=lib, identity=request['identity'], interfaces=signatures,
                   contract=pin(save('provider.json', record)), object=pin(obj),
                   checked=pin(api.with_suffix('.mlfco')), **extra)
        if wrong_object:
            dep['object']['sha256'] = '0' * 64
        plan = save('deps.json', dict(format='MLF-PINNED-NATIVE-DEPENDENCIES-1',
                    target_sha256=tools.sha(machine), dependencies=[dep]))
        report = work / 'modes.json'
        report.unlink(missing_ok=True)
        req = save('program.json', dict(format=request['format'], kind='program',
                   dependencies=plan, sha256=tools.sha(plan), target=machine, report=report))
        path = work / 'program.o'
        path.unlink(missing_ok=True)
        invoke('object', '--object', path, '--target', target, '--interface', main,
               '--installed', isolated, '--native-request', req, error=error)
        if error:
            tools.require(not path.exists() and not report.exists(), 'unexpected publication')
            return
        result = json.loads(report.read_bytes())
        tools.require(path.stat().st_size and not result['direct_references']
                      and result['selected'] == expected, 'wrong isolated provider selection')
        if wrong_object:
            rejected = [r for r in result['dependency_modes'] if r['dependency'] == lib]
            tools.require(public['imports'] and rejected == [dict(dependency=lib, mode='ir',
                          reason=f'native object SHA-256 mismatch: {obj}')],
                          'pin failure hidden by an import layout mismatch')
        return tools.sha(path)

    linked = consume(public, [lib])
    fallback = consume(contract, [])
    tools.require(consume(public, [], wrong_object=True) == fallback, 'wrong checked fallback')
    tools.require(consume(dict(public, direct_workers=[]), []) == fallback
                  and consume(dict(public, direct_imports=None), []) == fallback,
                  'direct metadata bypassed the isolated ABI')
    consume(public, [], b'cannot use unfoldings', unfoldings=None)
    return dict(llvm=expected[0], object=expected[1], library=digest(llvm).decode(),
                isolated=linked, fallback=fallback)


def graph_artifacts(output, scratch, compiler, binaries):
    """Feed real checked-artifacts pairs to fresh independent readers."""
    base = scratch / 'graph'
    base.mkdir()

    def pack(fields):
        return ''.join(f'{len(str(f))}:{f}' for f in fields)

    def write(name, text):
        path = base / name
        path.write_text(text, encoding='utf-8')
        return path

    def spec(name, tag, declarations, deps=(), exports='', others=(),
             identity=None, no_prelude='false', extra=()):
        source = write(tag + '.emlf', f'module {name}{exports} where\n{declarations}\n')
        modules = [(name, source), *others]
        return write(tag + '.spec', pack(['MLF-CRATE-1', identity or f'fixture-{name}/0.1.0/library',
                                          '', no_prelude, pack(map(pack, modules)),
                                          pack(base / (dep + '.mlfci') for dep in deps),
                                          base / (tag + '-queries'), base / 'builtin', *extra]))

    def build(prefix, root, steps=(), error=False, verify=True, installed=None):
        command = [compiler, 'build', '--emit', 'checked-artifacts', '--no-incremental']
        if verify:
            command.append('--verify-artifacts')
        if steps or installed is not None:
            rows = pack(pack([file, base / key]) for file, key in steps)
            plan = (pack(['MLF-CRATE-PLAN-1', rows]) if installed is None else
                    pack(['MLF-CRATE-PLAN-2', pack(installed), rows]))
            command.extend(['--steps', write(prefix + '.plan', plan)])
        result = subprocess.run([*command, root, '-o', base / prefix], cwd=base,
                                capture_output=True, timeout=120)
        if error:
            tools.require(result.returncode > 0 and result.stderr and
                          not any((base / (prefix + ext)).exists() for ext in extensions),
                          f'unexpected publication for {prefix}')
        else:
            tools.require(result.returncode == 0 and not result.stderr,
                          f'building {prefix}: {result.stderr[:512]!r}')
        return result.stderr

    extensions = ('.mlfci', '.mlfco')

    def images(name):
        return [(base / (name + ext)).read_bytes() for ext in extensions]

    def install(name, pair):
        for ext, blob in zip(extensions, pair):
            (base / (name + ext)).write_bytes(blob)

    # Field update, dictionary construction and method selection all need
    # slots absent from the source namespace. Exercise the actual plan in
    # both modes. A bad consumer must leave only its provider published.
    api = spec('Api', 'api', """newtype Age a = Age { years :: a }
data Row a = Row { public :: !(a -> a), secret :: Int }
           | Other { secret :: Int, public :: a -> a } | Empty
age x = Age x
row x = Row (\\z -> z) x
class Score a where { score :: a -> Int; score _ = 7 }
use :: forall a. Score a => a -> Int
use x = score x""", exports=' (Age(years), Row(public), age, row, Score, use)')
    imports = 'import Api\ninstance Score Int where {}\n'
    consumer = spec('Client', 'client', imports + """readAge = years ((age 1) { years = 9 })
readRow :: forall a. a -> a
readRow x = public ((row 2) { public = \\y -> y }) x
readDefault = use (3 :: Int)""", ['Api'])
    prerequisites = [(api, 'Api')]
    build('Client', consumer, prerequisites, verify=False)
    first = images('Api'), images('Client')
    build('Client', consumer, prerequisites)
    tools.require(first == (images('Api'), images('Client')), 'support bytes changed during audit')
    for i, (name, body) in enumerate((('Age', 'bad = Age 4'), ('Row', 'bad (Row x y) = y'),
                                      ('secret', 'bad = (row 2) { secret = 3 }'),
                                      ('score', 'bad = score (3 :: Int)'))):
        label = f'private{i}'
        denied = spec('Client', label, imports + body, ['Api'])
        reason = build(label, denied, prerequisites, error=True)
        tools.require(reason.endswith(f'name is not in scope: {name}\n'.encode()) and
                      images('Api') == first[0], f'unexpected support rejection {reason!r}')

    # A new process gets a pinned interface, never the producer's source,
    # object or slot inventory. Preserve even the empty import of an orphan.
    quiet = write('quiet.emlf', 'module Quiet where\nimport Api ()\nquiet = 1\n')
    relay = spec('Relay', 'relay', 'import Api (Score, age)\ninstance Score Int where {}',
                 ['Api'], ' (age)', [('Quiet', quiet)])
    top = spec('Top', 'top', 'import Api (use)\nimport Relay ()\nvalue = use (3 :: Int)',
               ['Api', 'Relay'])
    forward_age = spec('Forward', 'forward-age', 'import Relay (age)\ncopy x = age x', ['Relay'], ' (age, copy)')
    mid = spec('Mid', 'mid', 'value = 1', ['Relay'])
    upper = spec('Upper', 'upper', 'import Mid ()\nitem = 2', ['Mid'])
    both = [*prerequisites, (relay, 'Relay')]
    build('Top', top, both)
    build('Forward', forward_age, both)
    build('Upper', upper, [*both, (mid, 'Mid')])
    dormant = spec('Dormant', 'dormant', 'hidden :: Int\nhidden = 73\nanswer = 1', exports=' (answer)')
    build('Dormant', dormant)
    # Palette's derived instance may use showsPrec. Neither Plain's
    # explicit selection nor its intrinsic import supplies that selector.
    plain = write('plain.emlf', 'module Plain where\nimport MLF.Primitive (Show(show), Bool(..))\nimport Palette (color)\n'
                  'alpha = show True\nbeta = color\n')
    palette = spec('Palette', 'palette', 'import MLF.Primitive\ndata Color = Blue | White deriving Show\n'
                   'color = show Blue', others=[('Plain', plain)])
    build('Palette', palette)
    plain.unlink()
    # The derived dictionary has a constraint. Provider is in this package
    # but is unreachable from Flag, even though its class has a superclass.
    flag = write('flag.emlf', 'module Flag (Flag(..)) where\nimport MLF.Primitive (Eq(..), Bool(..))\n'
                 'data Flag a = On a deriving (Eq)\n')
    independent = spec('Provider', 'independent', 'import MLF.Primitive (Bool(..))\n'
                       'class Base a where\n  ok :: a -> Bool\n'
                       'class Base a => Derived a where\n  reset :: a -> a',
                       others=[('Flag', flag)], no_prelude='true')
    build('Provider', independent)
    flag.unlink()
    independent.unlink()
    (base / 'independent.emlf').unlink()
    quiet.unlink()
    # Client may use Provider.helper, but it cannot use Kernel.minus.
    # The candidate cycle includes bounce, which lowers to an earlier let.
    provider = write('layer-provider.emlf', """module Provider (R(..), helper) where
import MLF.Primitive (Bool(..))
import Kernel (K(..))
import Client (bounce)
helper :: Bool -> Bool
helper x = minus (bounce x)
class R a where
  readOne :: a -> Bool
  readTwo :: a -> Bool
  readTwo x = helper (readOne x)
""")
    client = write('layer-client.emlf', """module Client where
import MLF.Primitive (Bool(..))
import Provider (R(..), helper)
data Box = Box Bool
instance R Box where
  readOne (Box x) = helper x
bounce :: Bool -> Bool
bounce x = x
""")
    kernel = spec('Kernel', 'kernel', """import MLF.Primitive (Bool(..))
class K a where
  minus :: a -> a
instance K Bool where
  minus x = x""", exports=' (K(..))', others=[('Provider', provider), ('Client', client)])
    build('Kernel', kernel)
    for path in (provider, client, kernel, kernel.with_suffix('.emlf')):
        path.unlink()
    base_id = 'mlf-base/0.1.0/library'
    base_prelude = spec('Prelude', 'base-prelude', 'import MLF.Primitive (Int)', exports=' (Int)',
                        identity=base_id, no_prelude='true', extra=('allow-prelude-module=true',))
    base_private = spec('Scratch', 'base-private', 'import MLF.Primitive (Int)\nhidden :: Int\nhidden = 73',
                        exports=' ()', identity=base_id, no_prelude='true')
    build('BasePrelude', base_prelude)
    build('BasePrivate', base_private)
    old = {name: images(name) for name in ('Top', 'Forward', 'Client')}
    for source in ('api', 'relay', 'mid', 'upper', 'dormant', 'palette', 'base-prelude', 'base-private'):
        for ext in ('.emlf', '.spec'):
            (base / (source + ext)).unlink()
    (base / 'builtin.mlfco').unlink()

    def row(name, deps=(), implicit=True, pin=None, identity=None):
        path = (base / (name + '.mlfci')).resolve()
        pkg = identity or ('mlf:builtin-shared-haskell-v1:16' if name == 'builtin'
                           else f'fixture-{name}/0.1.0/library')
        return pack([pkg, path, pin or digest(path.read_bytes()).decode(),
                     pack((base / (d + '.mlfci')).resolve() for d in deps),
                     (base / 'builtin.mlfci').resolve() if implicit else ''])

    builtin = row('builtin', implicit=False)
    inputs = [builtin, row('Api')]
    chain = [*inputs, row('Relay', ['Api'])]
    # No provider source or builtin object remains. Give each new process
    # only the resolver rows, including a package with an unused private RHS.
    object_runs = []

    def objects(tag, rows, expected):
        request = pack(pack([request, (base / (n + '.mlfco')).resolve() if n else ''])
                       for n, request in [('', builtin), *rows])
        for engine, binary in binaries.items():
            for stack in tools.STACKS:
                transcript = execute(output, binary, stack, engine + '-objects-' + tag,
                                     ['objects', request], expected)
                object_runs.append(dict(engine=engine, stack_mib=stack, case=tag, stdout=transcript))

    objects('valid', [('Api', inputs[1]), ('Relay', chain[2]), ('Mid', row('Mid', ['Relay'])),
                      ('Upper', row('Upper', ['Mid'])), ('Dormant', row('Dormant'))],
            b'checked 0 10 2 1 1 2\n')

    # Use the block directory to edit only the intended block. Reconstruct
    # the complete envelope before editing to check every boundary.
    def edited(name, tag, block, before, after, reason):
        ci, co = images(name)
        parts = blocks(co, 1)
        views = blocks(ci, 2)
        tools.require(parts[block].count(before) == 1, f'{name} {tag} edit target')
        parts[block] = parts[block].replace(before, after)
        image = envelope(1, parts)
        # Re-pin at both levels so a stale digest cannot satisfy the test.
        tools.require(views[0].count(digest(co)) == 1, 'object reference')
        views[0] = views[0].replace(digest(co), digest(image))
        install(name, [envelope(2, views), image])
        try:
            objects(tag, [(name, row(name))], b'rejected ' + reason + b'\n')
        finally:
            install(name, [ci, co])

    edited('Dormant', 'binder', 1, b'hidden', b'absent', b'artifact original binder')
    integer = b'XT\x01' + op(77) + struct.pack('<q', 73)
    double = b'XT\x01' + op(78) + struct.pack('<q', 73)
    edited('Dormant', 'private', 2, integer, double, b'final artifact slot type')

    objects('disjoint-superclass', [('Provider', row('Provider'))], b'checked 0 4\n')
    objects('show', [('Palette', row('Palette'))], b'checked 0 4\n')
    # In Plain.alpha's two-parameter group, redirect show (20) to the
    # already indexed showsPrec (15). Keep the Bool instance and body.
    edited('Palette', 'selector', 1, op(0, 0, 2, 0, 20, 3, 4, 1, 1),
           op(0, 0, 2, 0, 15, 3, 4, 1, 1), b'artifact original parameter scope')

    objects('layers', [('Kernel', row('Kernel'))], b'checked 0 8\n')
    # A plain binder followed by three recursive peers. Reject redundant
    # single layers, empty tables and widths that cannot partition the group.
    layers = op(2, 2, 0, 3)
    for tag, widths in [('empty', []), ('single', [4]), ('short', [0, 2]), ('long', [0, 4])]:
        edited('Kernel', 'layers-' + tag, 1, layers, op(2, len(widths), *widths),
               b'artifact original layers')
    edited('Kernel', 'layers-varint', 1, layers, op(2, 130, 0, 0, 3),
           b'noncanonical binary varint')
    # The width sum alone is insufficient. Removing the recursive scope
    # leaves a forward reference to helper in the dictionary.
    edited('Kernel', 'layers-forward', 1, layers, op(2, 4, 0, 0, 0, 0),
           b'unbound term variable module_c1_fixturez2dzKernelz2fz0z2ez1z2ez0z2fzlibrary_'
           b'8z3azProvider6z3azhelper5z3azvalue0z3az')

    # An authorized empty Prelude facade passes source-free pair admission,
    # an ordinary module with a private binding passes, and a Prelude CO
    # carrying a private member must be rejected at shared object admission.
    objects('prelude-empty', [('BasePrelude', row('BasePrelude', identity=base_id))], b'checked 0 0\n')
    objects('ordinary-private', [('BasePrivate', row('BasePrivate', identity=base_id))], b'checked 0 1\n')
    pci, pco = images('BasePrivate')
    phead, pindex, pbody = blocks(pco, 1)
    pcihead, psurface = blocks(pci, 2)
    tools.require(b'Prelude' not in pci and b'Prelude' not in pco, 'BasePrivate block boundaries')
    forged_co = envelope(1, [phead.replace(b'Scratch', b'Prelude'),
                             pindex.replace(b'Scratch', b'Prelude'),
                             pbody.replace(b'Scratch', b'Prelude')])
    forged_surface = psurface.replace(b'Scratch', b'Prelude')
    forged_head = (pcihead.replace(b'Scratch', b'Prelude')
                   .replace(digest(psurface), digest(forged_surface))
                   .replace(digest(pco), digest(forged_co)))
    tools.require(digest(psurface) in pcihead and digest(pco) in pcihead and
                  b'Scratch' not in forged_head and b'Scratch' not in forged_surface and
                  b'Scratch' not in forged_co, 'BasePrivate Prelude rewrite')
    install('BasePrivate', [envelope(2, [forged_head, forged_surface]), forged_co])
    try:
        objects('prelude-private', [('BasePrivate', row('BasePrivate', identity=base_id))],
                b'rejected reserved artifact module\n')
    finally:
        install('BasePrivate', [pci, pco])
    for name in ('BasePrelude', 'BasePrivate'):
        for ext in extensions:
            (base / (name + ext)).unlink()

    for name in ('Api', 'Relay', 'Mid', 'Upper'):
        (base / (name + '.mlfco')).unlink()

    for name, root, providers in [('Client', consumer, inputs), ('Top', top, chain),
                                  ('Forward', forward_age, chain)]:
        for audit in (False, True):
            for ext in extensions:
                (base / (name + ext)).unlink()
            build(name, root, verify=audit, installed=providers)
            tools.require(images(name) == old[name], f'installed output changed for {name}')

    def rejected(tag, providers, expected, root=consumer):
        reason = build(tag, root, error=True, installed=providers)
        tools.require(expected in reason, f'{tag} admission: {reason!r}')

    rejected('unlisted', [builtin], b'unlisted artifact interface')
    rejected('backwards', inputs[::-1], b'missing earlier artifact interface')
    rejected('duplicate', [*inputs, row('Api')], b'duplicate installed package')
    rejected('missing-edge', [*inputs, row('Relay')], b'artifact provider coverage')
    wrong = [builtin, row('Api', pin='0' * 64)]
    rejected('bad-pin', wrong, b'installed artifact pin')
    rejected('parse-first', wrong, b'parse-free.emlf', spec('Bad', 'parse-free', 'bad = (', ['Api']))
    rejected('selector', inputs, b'name is not in scope: score', base / 'private3.spec')
    # No transitive provider or installed object to satisfy needsBuiltin.
    bare = spec('Bare', 'bare', 'value = 3')
    before = (base / 'builtin.mlfci').stat()
    rejected('missing-builtin', [], b'missing installed builtin', bare)
    build('Bare', bare, installed=[builtin])
    after = (base / 'builtin.mlfci').stat()
    tools.require((before.st_ino, before.st_mtime_ns) == (after.st_ino, after.st_mtime_ns) and
                  not (base / 'builtin.mlfco').exists(), 'installed builtin was rewritten')
    # Replace a single-module CI in place, reseal both its manifest and
    # its directory, then pin those exact bytes in a fresh caller plan.
    def changed(name, deps, providers, edit, expected):
        path = base / (name + '.mlfci')
        original = path.read_bytes()
        checker = compatibility_identity().encode()
        end = original.index(checker) + len(checker)
        directory = struct.unpack_from('<Q', original, len(original) - 48)[0]
        head, view = original[16:end], original[end:directory]
        tools.require(envelope(2, [head, view]) == original, f'unexpected {name} envelope')
        updated, surface = edit(head, view)
        sealed = updated.replace(digest(view), digest(surface))
        replacement = envelope(2, [sealed, surface])
        tools.require(replacement != original, f'unchanged {name} control')
        path.write_bytes(replacement)
        try:
            rejected('reject-' + name, [*providers, row(name, deps)], expected, bare)
        finally:
            path.write_bytes(original)

    changed('Api', [], [builtin], lambda h, v: (h[:-64] + b'0' * 64, v), b'artifact checker identity')
    # Keep the public selector but change the defining record's field.
    changed('Api', [], [builtin], lambda h, v: (h, b'other'.join(v.rsplit(b'years', 1))),
            b'artifact field declaration')
    # Quiet imports Api but only its sibling Relay forwards age.
    changed('Forward', ['Relay'], chain,
            lambda h, v: (h.replace(frame(b'Relay'), frame(b'Quiet')), v),
            b'artifact alias outside module reach')

    def add_orphan(head, view):
        # Mid lists Relay as a package dependency, but imports nothing.
        # The inserted names form a sorted, transitively closed reach row.
        slot = head.index(frame(b'Upper')) - 1
        i = head[slot]
        reach = (fresh(i, b'Upper') + op(5) + fresh(i+1, b'Api') + fresh(i+2, b'MLF.Primitive') +
                 fresh(i+3, b'Mid') + fresh(i+4, b'Relay') + op(i, 0, i+5))
        return head[:slot] + reach + frame(compatibility_identity().encode()), view

    changed('Upper', ['Mid'], [*chain, row('Mid', ['Relay'])], add_orphan,
            b'unreachable artifact dependency')
    tools.require(not any((base / (name + '.mlfco')).exists() for name in ('Api', 'Relay', 'Mid', 'Upper', 'builtin')),
                  'interface read restored an upstream object')

    x = spec('X', 'x', 'item = 1')
    y = spec('Y', 'y', 'item = 2')
    change = spec('Y', 'y2', 'item = 9')
    p = spec('P', 'p', 'import qualified X\nimport qualified Y\nitem = 3', ['X', 'Y'])
    imports = 'import qualified Y\nimport qualified P\n'
    r = spec('R', 'r', imports + 'item = 4', ['Y', 'P'])
    reverse = spec('R', 'other', imports + 'item = 4', ['P', 'Y'])
    steps = [(x, 'X'), (y, 'Y'), (p, 'P')]
    build('R', r, steps)
    original = [images(name) for name in ('X', 'Y', 'P')]
    build('reverse', reverse, steps)
    tools.require(original == [images(name) for name in ('X', 'Y', 'P')] and
                  images('R') != images('reverse'), 'dependency order control')
    twice = spec('P', 'twice', 'import qualified X\nimport qualified Y\nitem = 3', ['X', 'X', 'Y'])
    build('repeat', twice, steps[:2])
    tools.require(images('repeat') == original[2], 'repeat changed the pair')
    other = write('other-x.spec', pack(['MLF-CRATE-1', 'fixture-Other/0.1.0/library', '', 'false',
                                        pack([pack(['X', base / 'x.emlf'])]), '',
                                        base / 'other-x-queries', base / 'builtin']))
    build('Other', other)
    build('changed', change)
    tools.require(all(a != b for a, b in zip(images('Y'), images('changed'))), 'Y change')
    install('original', images('Y'))

    # In the plan driver, syntax retains priority over a stale child.
    # Do not count these failures as calls to the standalone graph reader.
    broken = spec('R', 'broken', imports + 'item =', ['Y', 'P'])
    bad = spec('R', 'bad', imports + 'item :: Bool\nitem = 4', ['Y', 'P'])
    stale = [*steps, (change, 'Y')]
    syntax = build('syntax', broken, steps, True)
    typing = build('typing', bad, steps, True)
    tools.require(b'broken.emlf' in syntax and syntax == build('syntax2', broken, stale, True),
                  'graph parse priority')
    gone = build('stale', r, stale, True)
    tools.require(b'bad.emlf' in typing and b'changed artifact dependency' in gone and
                  bytes(base / 'Y.mlfci') in gone and gone == build('stale2', bad, stale, True),
                  'graph dependency priority')
    install('Y', original[1])

    u = write('u.emlf', 'module U where\nseed :: Int\nseed = 1\n')
    v = write('v.emlf', 'module V where\nimport U (seed)\nresult = seed\n')
    uv = write('uv.spec', pack(['MLF-CRATE-1', 'fixture-UV/0.1.0/library', '', 'false',
                                pack([pack(['U', u]), pack(['V', v])]), '',
                                base / 'uv-queries', base / 'builtin']))
    build('UV', uv)

    a = spec('A', 'a', 'seed :: Int\nseed = 1')
    b = spec('B', 'b', 'import A (seed)\nanswer = seed', ['A'])
    forward = spec('B', 'both', 'import A (seed)\nanswer = seed', ['A'], ' (answer, seed)')
    c = spec('C', 'c', 'import B (answer)\nresult = answer', ['B'])
    using = spec('C', 'use', 'import B (seed)\nresult = seed', ['B'])
    omitted = spec('C', 'omit', 'import B (answer)\nresult = seed', ['B'])
    ordinary = [(a, 'A'), (b, 'B')]
    exports = [(a, 'A'), (forward, 'B')]
    build('C', c, ordinary)
    initial = images('B'), images('C')
    absent = build('absent', using, ordinary, True)
    hidden = build('hidden', omitted, exports, True)
    tools.require(absent == b'name is not in scope: seed\n' and
                  hidden == bytes(base / 'omit.emlf') + b': name is not in scope: seed\n', 'frontend selection controls')
    build('using', using, exports)
    install('forward', images('B'))
    install('B', initial[0])

    cases = []
    for engine, binary in binaries.items():
        for stack in tools.STACKS:
            transcript = execute(output, binary, stack, engine + '-graph', ['graph', base], GRAPH)
            tools.require(images('Y') == original[1] and images('P') == original[2] and
                          images('B') == images('forward') and images('C') == images('using'),
                          'graph snapshot replacement')
            install('B', initial[0])
            install('C', initial[1])
            cases.append(dict(engine=engine, stack_mib=stack, stdout=transcript))
    return dict(runs=cases, objects=object_runs, diagnostics=[digest(v).decode() for v in (syntax, typing, gone, absent, hidden)],
                pairs={k: [digest(b).decode() for b in images(k)]
                       for k in ('X', 'Y', 'changed', 'P', 'R', 'reverse', 'repeat', 'UV', 'Other', 'A', 'B', 'C', 'forward', 'using')})


def qualify(output, scratch, binaries):
    files = fixture()
    save(output / 'expected', files)
    failures = list(bad_pairs())
    paths, errors = bad_inputs(scratch, failures + list(prefixes()))
    rejection = ''.join(e + '\n' for e in errors.values()).encode()
    runs, writers, reads = [], [], []
    write = (b'exchange artifact body owner\ntargets artifact parameter target\n'
             b'alias-path artifact path collision\n' + b' '.join(map(digest, files)) + b'\n' + COST)
    for name, binary in binaries.items():
        for stack in tools.STACKS:
            def check(label, lines, expected):
                return execute(output, binary, stack, name + label, lines, expected)

            original = check('', ['owners'], EXPECTED)
            base = output / f'{name}-{stack}'
            generated = check('-write', ['write', base], write)
            verify_pair(base, files)
            for mode, golden in [('zero', zero()), ('limits', files)]:
                target = scratch / f'{name}-{stack}-{mode}'
                check('-' + mode, [mode, target], (mode + '\n').encode())
                verify_pair(target, golden)
            limited = scratch / f'{name}-{stack}-limits'
            partial = Path(str(limited) + '-partial.mlfco')
            tools.require(partial.read_bytes() == files[1], 'partial object before byte exhaustion')
            tools.require(not Path(str(limited) + '-denied.mlfci').exists(), 'unexpected interface')
            rejected = check('-bad', ['bad', *paths, 'end'], rejection)
            admitted = check('-admit', ['admit', scratch / f'{name}-{stack}-admit'], ADMISSION)
            ring = check('-ring', ['ring', scratch / f'{name}-{stack}-ring'], b'ring\n')
            final_prefix = scratch / f'{name}-{stack}-final'
            projected = check('-final', ['final', final_prefix], FINAL)
            verify_writes(final_prefix)
            root = output / f'{name}-{stack}-edges'
            Path(str(root) + '-version.mlfci').write_bytes(edge_pair(version=2)[0])
            edges = check('-edges', ['edges', root], EDGES)
            verify_pair(root, edge_pair())
            verify_pair(Path(str(root) + '-moved'), edge_pair(path=b'next/Q.mlfci'))
            verify_pair(Path(str(root) + '-edited'), edge_pair(stamp=b'edited'))
            runs.append(dict(engine=name, stack_mib=stack, stdout=original, edges=edges,
                             write=generated, bad=rejected, admit=admitted, ring=ring, final=projected))
            writers.append((name, stack, base))
    for writer, stack, base in writers:
        for reader, binary in binaries.items():
            if writer == reader:
                continue
            transcript = execute(output, binary, stack, writer + '-to-' + reader,
                                 ['read', base], b'surface\ngroups\nparts\n' + COST)
            pending = pending_read(output, scratch, writer, reader, binary, stack)
            reads.append(dict(writer=writer, reader=reader, stack_mib=stack, stdout=transcript,
                              pending=pending))
        verify_pair(base, files)
    return dict(runs=runs, reads=reads, golden=[digest(b).decode() for b in files],
                rejects={k: e for k, _, e in failures}, prefixes=len(errors) - len(failures),
                bad_stdout=hashlib.sha256(rejection).hexdigest())


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('--build-receipt', type=Path, required=True)
    parser.add_argument('--output', type=Path, required=True)
    args = parser.parse_args()
    receipt = args.build_receipt.resolve(strict=True)
    output = args.output.resolve()
    tools.require(not output.is_relative_to(receipt.parent), 'output overlaps producer')
    output.mkdir()
    files = (receipt, FIXTURE, Path(__file__), Path(deps.__file__), Path(tools.__file__),
             tools.RUNNER, ROOT / 'runtime/mlf_runtime.c')
    inputs = {str(path): tools.sha(path) for path in files}
    producer = authenticate_build(receipt, receipt.parent / 'bin', ROOT)
    with tempfile.TemporaryDirectory(dir=output) as directory:
        binaries = tools.compile_fixtures(Path(directory), receipt, producer, FIXTURE, ('mlf-sessions', 'mlf-xmlf'))
        images = {name: tools.sha(path) for name, path in binaries.items()}
        tools.require(set(images) == {'ghc', 'llvm', 'mlf-ncg'}, 'missing owner fixture')
        results = qualify(output, Path(directory), binaries)
        results['plan'] = checked_artifacts(output, Path(directory), receipt.parent / 'bin/emlf', binaries)
        results['cutoff'] = symbol_cutoff(Path(directory), receipt.parent / 'bin/emlf')
        results['modules'] = checked_modules(Path(directory), receipt.parent / 'bin/emlf')
        results['installed'] = installed_links(Path(directory), receipt.parent / 'bin/emlf', producer)
        results['graph'] = graph_artifacts(output, Path(directory), receipt.parent / 'bin/emlf', binaries)
        tools.require(images == {n: tools.sha(p) for n, p in binaries.items()}, 'changed fixture')
    authenticate_build(receipt, receipt.parent / 'bin', ROOT)
    tools.require(all(tools.sha(Path(p)) == h for p, h in inputs.items()), 'changed test input')
    record = dict(complete=True, inputs=inputs, binaries=images,
                  expected=EXPECTED.decode().splitlines(), **results)
    (output / 'receipt.json').write_text(json.dumps(record, indent=2) + '\n')
    print('PASS artifact-pairs/owners', len(record['runs']), len(record['expected']),
          len(record['reads']), len(record['rejects']), record['prefixes'])


if __name__ == '__main__':
    main()
