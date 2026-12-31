#!/usr/bin/env python3
"""Direct DP v1 cross-reader, admission and atomic publication controls.

python3 -B tools/shared/test_artifact_deps.py \
    --build-receipt .mlf-build/shared-ghc/receipt.json --output /tmp/new-dp
"""
import argparse
import hashlib
import json
import os
from pathlib import Path
import resource
import shutil
import struct
import subprocess
import tempfile
import zlib

import manifest_toml
from test_artifact_terms import ROOT, RUNNER, compile_host, require, run_compiler, sha
from test_direct import authenticate_build

FIXTURE = ROOT / 'tools/shared/fixtures/ArtifactDeps.hs'
HEADER = b'MLF-DP-STREAM\0\1\0'
HEADER_V2 = b'MLF-DP-STREAM\0\2\0'


def varbytes(n):
    assert n >= 0
    out = []
    while n > 127:
        out.append((n & 127) | 128)
        n >>= 7
    out.append(n)
    return bytes(out)


def seal_v2(body):
    return body + hashlib.sha256(body).digest()


PRIMITIVE_TYPE_NAMES = frozenset({
    'Char', 'IOError', 'AsyncScope', 'Completion', 'AsyncSubscription',
    'ST', 'STArray', 'Int', 'Integer', 'Double', 'Bool', 'String', 'IO',
    'IntArray', 'DoubleArray', 'ByteArray', 'IntTable', 'IOWorld',
})


def parse_v2(raw):
    require(172 <= len(raw) <= 268435456, 'v2 stream size')
    require(raw[:16] == HEADER_V2, 'v2 magic')
    body, digest = raw[:-32], raw[-32:]
    require(hashlib.sha256(body).digest() == digest, 'v2 digest')
    i = 16

    def u8():
        nonlocal i
        require(i < len(body), 'v2 u8')
        v = body[i]
        i += 1
        return v

    def u32():
        nonlocal i
        require(i + 4 <= len(body), 'v2 u32')
        v, = struct.unpack_from('<I', body, i)
        i += 4
        return v

    def raw32():
        nonlocal i
        require(i + 32 <= len(body), 'v2 raw32')
        v = body[i:i + 32]
        i += 32
        return v

    def nat():
        n = 0
        start = i
        for j in range(9):
            v = u8()
            require(j < 8 or v < 64, 'v2 varint overflow')
            n |= (v & 127) << (7 * j)
            if v < 128:
                require(body[start:i] == varbytes(n), 'v2 nonminimal varint')
                return n
        raise ValueError('v2 unterminated varint')

    def text(allow_empty=False):
        nonlocal i
        n = nat()
        require((n > 0 or allow_empty) and i + n <= len(body), 'v2 text')
        s = body[i:i + n].decode('utf-8')
        i += n
        return s

    def export_spec():
        t = u8()
        if t in (0, 1, 2, 4):
            return (t, text())
        if t == 3:
            return (3, text(), [text() for _ in range(nat())])
        raise ValueError(f'v2 export spec {t}')

    def selection():
        t = u8()
        if t == 0:
            return (0,)
        if t in (1, 2):
            return (t, [export_spec() for _ in range(nat())])
        raise ValueError(f'v2 selection {t}')

    def role():
        r = u8()
        require(0 <= r <= 10, 'v2 role')
        if r in (3, 4, 10):
            return (r, text())
        if r == 6:
            return (r, nat())
        if r == 7:
            b = u8()
            require(b <= 1, 'v2 bool role')
            return (r, b)
        return (r, None)

    pkg = text()
    epoch, relay, emission = raw32().hex(), raw32().hex(), raw32().hex()
    flags = u8()
    require(flags in (0, 1), 'v2 flags')
    owners, scopes, symbols, facets, class_insts, groups = [], [], [], [], [], []
    while True:
        tag = u8()
        if tag == 0:
            counts = tuple(u32() for _ in range(6))
            require(i == len(body), 'v2 trailing bytes')
            require(counts == (len(groups), len(owners), len(scopes), len(symbols), len(facets), len(class_insts)), 'v2 counts')
            break
        if tag == 1:
            op, om, hs = text(), text(), u8()
            require(hs in (0, 1), 'v2 hasSource')
            owners.append((op, om, raw32().hex() if hs == 1 else None))
        elif tag == 2:
            oid, sf = nat(), u8()
            require(oid < len(owners) and sf <= 7, 'v2 scope hdr')
            imps = []
            for _ in range(nat()):
                prov, q, al, sel = text(), u8(), text(True), selection()
                require(q in (0, 1), 'v2 import qual')
                imps.append((prov, q, al, sel))
            exps = []
            for _ in range(nat()):
                sp, nm, sid = u8(), text(), nat()
                require(sp in (0, 1) and sid < len(symbols), 'v2 scope export')
                exps.append((sp, nm, sid))
            shds = []
            for _ in range(nat()):
                sp, nm = u8(), text()
                require(sp in (0, 1), 'v2 scope shadow')
                shds.append((sp, nm))
            scopes.append((oid, sf, imps, exps, shds))
        elif tag == 3:
            st, oid = u8(), nat()
            require(oid < len(owners), 'v2 sym owner')
            if st == 5:
                symbols.append((5, oid, text()))
            else:
                require(st in (0, 1, 2, 3, 4, 6), 'v2 sym tag')
                sp, rl = text(), role()
                omod = owners[oid][1]
                if omod == 'Prelude':
                    require(not (rl[0] == 5 and sp in PRIMITIVE_TYPE_NAMES), 'v2 builtin type supplier')
                    require(not (rl == (7, 1) and sp == 'True'), 'v2 builtin bool supplier')
                    require(not (rl == (7, 0) and sp == 'False'), 'v2 builtin bool supplier')
                    require(not (rl == (6, 8) and sp == 'addInt'), 'v2 builtin prim supplier')
                extra = nat() if st == 4 else None
                symbols.append((st, oid, sp, rl, extra))
        elif tag == 4:
            at = u8()
            if at == 0:
                facets.append((0,))
            else:
                require(1 <= at <= 10, 'v2 aspect')
                d32, pr, cls = raw32().hex(), u8(), text(True)
                require(pr <= 1, 'v2 facet flag')
                facets.append((at, d32, pr, cls))
        elif tag == 6:
            oid, cid = nat(), nat()
            require(oid < len(owners) and cid < len(symbols), 'v2 classInst ref')
            class_insts.append((oid, cid, raw32().hex()))
        elif tag == 5:
            oid, sref, gfl = nat(), nat(), u8()
            require(oid < len(owners) and owners[oid][2] is not None and owners[oid][0] == pkg, 'v2 grp owner')
            require(sref <= len(scopes) and gfl < 16 and (gfl & 3) in (0, 1, 2), 'v2 grp hdr')
            ast = raw32().hex() if (gfl & 8) else None
            mems = [text() for _ in range(nat())]
            require((gfl & 3) == 2 or len(mems) > 0, 'v2 empty grp')
            prbs = []
            for _ in range(nat()):
                sc, code, sp, at = nat(), u8(), text(), u8()
                require(sc < len(scopes) and code <= 13, 'v2 prb hdr')
                if at in (0, 1):
                    ans = (at,)
                elif at == 2:
                    sy, fa = nat(), nat()
                    require(sy < len(symbols) and fa < len(facets), 'v2 prb hit')
                    ans = (2, sy, fa)
                elif at == 3:
                    sids = [nat() for _ in range(nat())]
                    rk = nat()
                    require(len(sids) >= 2 and rk <= len(sids), 'v2 prb mult')
                    require(all(y < len(symbols) for y in sids), 'v2 prb mult sym')
                    ans = (3, sids, rk)
                else:
                    raise ValueError(f'v2 prb ans {at}')
                prbs.append((sc, code, sp, ans))
            uses = []
            prev_u = (-1, -1)
            for _ in range(nat()):
                pair = (nat(), nat())
                require(pair > prev_u and pair[0] < len(symbols) and pair[1] < len(facets), 'v2 use order')
                prev_u = pair
                uses.append(pair)
            sites = []
            for _ in range(nat()):
                sk, ctx = text(), text()
                gs = [text() for _ in range(nat())]
                cs = []
                for _ in range(nat()):
                    cfl, csy, chk = u8(), nat(), text()
                    require(cfl < 16 and csy < len(symbols), 'v2 cand')
                    cs.append((cfl, csy, chk))
                st = u8()
                if st == 0:
                    sel = (0,)
                elif st == 1:
                    idx = nat()
                    require(idx < len(gs), 'v2 site given')
                    sel = (1, idx)
                elif st == 2:
                    idx = nat()
                    require(idx < len(cs) and (cs[idx][0] & 4) != 0 and (cs[idx][0] & 8) != 0, 'v2 site chosen')
                    sel = (2, idx)
                else:
                    raise ValueError(f'v2 site sel {st}')
                sites.append((sk, ctx, gs, cs, sel))
            qrys = []
            prev_q = -1
            for _ in range(nat()):
                c = nat()
                require(c > prev_q and c < len(class_insts), 'v2 queried order')
                prev_q = c
                qrys.append(c)
            groups.append((oid, sref, gfl, ast, mems, prbs, uses, sites, qrys))
        else:
            raise ValueError(f'v2 unknown tag {tag}')
    return dict(pkg=pkg, epoch=epoch, relay=relay, emission=emission, flags=flags,
                owners=owners, scopes=scopes, symbols=symbols, facets=facets,
                class_insts=class_insts, groups=groups)


def expected_v2_gold():
    d0 = '0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef'
    d1 = 'fedcba9876543210fedcba9876543210fedcba9876543210fedcba9876543210'
    d2 = '1111111111111111222222222222222233333333333333334444444444444444'
    return dict(
        pkg='test-v2/1.0/library',
        epoch=d0,
        relay=d1,
        emission=d2,
        flags=1,
        owners=[
            ('test-v2/1.0/library', 'Main', d0),
            ('ext/1.0/library', 'Ext', None),
            ('mlf-prelude/0.3.0/library', 'MLF.Primitive', None),
            ('mlf-prelude/0.3.0/library', 'Prelude', None),
        ],
        scopes=[
            (
                0,
                5,
                [
                    ('Ext', 0, '', (0,)),
                    ('Ext', 1, 'E', (1, [(0, 'x'), (1, 'Box'), (2, 'Eq'), (3, 'Rec', ['f1', 'f2']), (4, 'Sub')])),
                    ('Prelude', 0, '', (2, [(0, 'foo')])),
                ],
                [(0, 'foo', 0), (1, 'Eq', 2)],
                [(0, 'localShadow')],
            ),
        ],
        symbols=[
            (0, 0, 'foo', (0, None), None),
            (6, 0, 'eq', (4, 'Eq'), None),
            (0, 1, 'Eq', (2, None), None),
            (1, 1, 'Box', (1, None), None),
            (2, 1, 'MkBox', (3, 'Box'), None),
            (3, 1, 'neq', (4, 'Eq'), None),
            (4, 1, 'Eq', (2, None), 2),
            (4, 1, 'Eq', (2, None), 4611686018427387903),
            (5, 1, 'Eq Int'),
            (0, 1, 'unBox', (10, 'Box'), None),
            (0, 1, 'Int', (5, None), None),
            (0, 1, 'addInt', (6, 8), None),
            (0, 1, 'True', (7, 1), None),
            (0, 2, 'Int', (5, None), None),
            (0, 2, 'True', (7, 1), None),
            (0, 2, 'False', (7, 0), None),
            (0, 2, 'addInt', (6, 8), None),
            (0, 2, 'CallStack', (5, None), None),
            (0, 2, 'HasCallStack', (8, None), None),
            (0, 2, 'callStack', (0, None), None),
            (0, 3, 'Int', (0, None), None),
        ],
        facets=[
            (0,),
            (10, d1, 1, 'Eq'),
            (1, d2, 0, ''),
        ],
        class_insts=[(0, 2, d2)],
        groups=[
            (
                0,
                1,
                8,
                d1,
                ['foo', 'bar'],
                [
                    (0, 0, 'missing', (0,)),
                    (0, 2, 'localShadow', (1,)),
                    (0, 4, 'Ext.eq', (2, 1, 1)),
                    (0, 11, 'dup', (3, [0, 1, 0], 2)),
                ],
                [(1, 1), (3, 0), (4, 2), (5, 2), (6, 0), (8, 1)],
                [
                    ('foo#0', 'Eq Int', ['g0'], [(13, 8, 'Eq Int'), (7, 5, 'Eq Def')], (2, 0)),
                    ('foo#1', 'Show Int', ['g0', 'g1'], [], (1, 1)),
                    ('foo#2', 'Ord Int', [], [], (0,)),
                ],
                [0],
            ),
            (0, 0, 6, None, [], [], [], [], []),
        ],
    )


def synthetic_v2_base():
    d0 = bytes(range(32))
    hdr0 = HEADER_V2 + b'\x01p' + d0 + d0 + d0
    own_local = b'\x01\x01p\x01M\x01' + d0
    sym0 = b'\x03\x00\x00\x01x\x00'
    fac0 = b'\x04\x00'
    sc0 = b'\x02\x00\x00\x00\x00\x00'
    return d0, hdr0, own_local, sym0, fac0, sc0


def invalid_v2(raw):
    body = raw[:-32]

    def flip(data, idx):
        return data[:idx] + bytes([data[idx] ^ 1]) + data[idx + 1:]

    for idx in range(0, len(raw), max(1, len(raw) // 60)):
        yield f'v2-prefix-{idx}', raw[:idx]
    yield 'v2-truncated-1', raw[:-1]
    yield 'v2-append-byte', raw + b'\x00'
    yield 'v2-bad-magic', seal_v2(b'X' + body[1:])
    yield 'v2-version-v1', seal_v2(b'MLF-DP-STREAM\0\1\0' + body[16:])
    yield 'v2-version-v3', seal_v2(b'MLF-DP-STREAM\0\3\0' + body[16:])
    yield 'v2-version-minor', seal_v2(b'MLF-DP-STREAM\0\2\1' + body[16:])
    yield 'v2-bad-digest', flip(raw, len(raw) - 1)
    for off, label in ((24, 'group'), (20, 'owner'), (16, 'scope'), (12, 'sym'), (8, 'facet'), (4, 'classinst')):
        yield f'v2-bad-{label}-count', seal_v2(flip(body, len(body) - off))
    yield 'v2-trailing-zero', seal_v2(body + b'\x00')
    yield 'v2-unknown-tag', seal_v2(body[:-25] + b'\x7f' + body[-25:])
    # Targeted semantic/wire corruptions on minimal synthetic DP v2 streams
    d0, hdr0, own_local, sym0, fac0, sc0 = synthetic_v2_base()
    eof = lambda g, o, s, y, f, c: b'\x00' + struct.pack('<6I', g, o, s, y, f, c)
    yield 'v2-bad-stream-flags', seal_v2(hdr0 + b'\x02' + eof(0, 0, 0, 0, 0, 0))
    yield 'v2-nonminimal-pkg-len', seal_v2(HEADER_V2 + b'\x81\x00p' + d0 + d0 + d0 + b'\x00' + eof(0, 0, 0, 0, 0, 0))
    yield 'v2-overlong-utf8', seal_v2(HEADER_V2 + b'\x02\xc0\x80' + d0 + d0 + d0 + b'\x00' + eof(0, 0, 0, 0, 0, 0))
    yield 'v2-surrogate-utf8', seal_v2(HEADER_V2 + b'\x03\xed\xa0\x80' + d0 + d0 + d0 + b'\x00' + eof(0, 0, 0, 0, 0, 0))
    yield 'v2-varint-62bit-overflow', seal_v2(hdr0 + b'\x00\x01\x01p\x01M\x00\x03\x00' + b'\x80' * 8 + b'\x40' + eof(0, 1, 0, 1, 0, 0))
    # P1-2: Isolated Superclass slot = 2^62 overflow with valid owner/class/counts/seal
    yield 'v2-superclass-slot-overflow', seal_v2(hdr0 + b'\x00\x01\x01p\x01M\x00\x03\x04\x00\x01C\x02' + b'\x80' * 8 + b'\x40' + eof(0, 1, 0, 1, 0, 0))
    # P1-3: Forged builtin entities under owner Prelude instead of supplier MLF.Primitive
    yield 'v2-builtin-prelude-int', seal_v2(hdr0 + b'\x00\x01\x01p\x07Prelude\x00\x03\x00\x00\x03Int\x05' + eof(0, 1, 0, 1, 0, 0))
    yield 'v2-builtin-prelude-true', seal_v2(hdr0 + b'\x00\x01\x01p\x07Prelude\x00\x03\x00\x00\x04True\x07\x01' + eof(0, 1, 0, 1, 0, 0))
    yield 'v2-builtin-prelude-add', seal_v2(hdr0 + b'\x00\x01\x01p\x07Prelude\x00\x03\x00\x00\x06addInt\x06\x08' + eof(0, 1, 0, 1, 0, 0))
    yield 'v2-forward-sym-owner', seal_v2(hdr0 + b'\x00\x03\x00\x00\x01x\x00' + eof(0, 0, 0, 1, 0, 0))
    yield 'v2-grp-nosrc-owner', seal_v2(hdr0 + b'\x00\x01\x01p\x01M\x00\x05\x00\x00\x00\x01\x01x\x00\x00\x00\x00' + eof(1, 1, 0, 0, 0, 0))
    yield 'v2-grp-foreign-pkg', seal_v2(hdr0 + b'\x00\x01\x01q\x01M\x01' + d0 + b'\x05\x00\x00\x00\x01\x01x\x00\x00\x00\x00' + eof(1, 1, 0, 0, 0, 0))
    yield 'v2-grp-bad-flags', seal_v2(hdr0 + b'\x00' + own_local + b'\x05\x00\x00\x10\x01\x01x\x00\x00\x00\x00' + eof(1, 1, 0, 0, 0, 0))
    yield 'v2-grp-bad-body-mode', seal_v2(hdr0 + b'\x00' + own_local + b'\x05\x00\x00\x03\x01\x01x\x00\x00\x00\x00' + eof(1, 1, 0, 0, 0, 0))
    yield 'v2-grp-empty-keepraw', seal_v2(hdr0 + b'\x00' + own_local + b'\x05\x00\x00\x00\x00\x00\x00\x00\x00' + eof(1, 1, 0, 0, 0, 0))
    yield 'v2-use-dup-order', seal_v2(hdr0 + b'\x00' + own_local + sym0 + fac0 + b'\x05\x00\x00\x00\x01\x01a\x00\x02\x00\x00\x00\x00\x00\x00' + eof(1, 1, 0, 1, 1, 0))
    yield 'v2-queried-dup-order', seal_v2(hdr0 + b'\x00' + own_local + b'\x03\x00\x00\x01C\x02\x06\x00\x00' + d0 + b'\x05\x00\x00\x00\x01\x01a\x00\x00\x00\x02\x00\x00' + eof(1, 1, 0, 1, 0, 1))
    # P1-5 & P2-2: Scope, probe, candidate, and site single-fault negatives
    yield 'v2-scope-reserved-flags', seal_v2(hdr0 + b'\x00' + own_local + b'\x02\x00\x08\x00\x00\x00' + eof(0, 1, 1, 0, 0, 0))
    yield 'v2-scope-bad-qual', seal_v2(hdr0 + b'\x00' + own_local + b'\x02\x00\x00\x01\x01E\x02\x00\x00\x00\x00' + eof(0, 1, 1, 0, 0, 0))
    yield 'v2-scope-bad-exp-space', seal_v2(hdr0 + b'\x00' + own_local + sym0 + b'\x02\x00\x00\x00\x01\x02\x01x\x00\x00' + eof(0, 1, 1, 1, 0, 0))
    yield 'v2-scope-bad-exp-sym', seal_v2(hdr0 + b'\x00' + own_local + b'\x02\x00\x00\x00\x01\x00\x01x\x00\x00' + eof(0, 1, 1, 0, 0, 0))
    yield 'v2-scope-bad-shd-space', seal_v2(hdr0 + b'\x00' + own_local + b'\x02\x00\x00\x00\x00\x01\x02\x01x' + eof(0, 1, 1, 0, 0, 0))
    yield 'v2-probe-hit-bad-sym', seal_v2(hdr0 + b'\x00' + own_local + fac0 + sc0 + b'\x05\x00\x01\x00\x01\x01a\x01\x00\x00\x01x\x02\x00\x00\x00\x00\x00' + eof(1, 1, 1, 0, 1, 0))
    yield 'v2-probe-hit-bad-facet', seal_v2(hdr0 + b'\x00' + own_local + sym0 + sc0 + b'\x05\x00\x01\x00\x01\x01a\x01\x00\x00\x01x\x02\x00\x00\x00\x00\x00' + eof(1, 1, 1, 1, 0, 0))
    yield 'v2-probe-mult-bad-sym', seal_v2(hdr0 + b'\x00' + own_local + sym0 + sc0 + b'\x05\x00\x01\x00\x01\x01a\x01\x00\x00\x01x\x03\x02\x00\x01\x01\x00\x00\x00' + eof(1, 1, 1, 1, 0, 0))
    yield 'v2-cand-reserved-flags', seal_v2(hdr0 + b'\x00' + own_local + sym0 + b'\x05\x00\x00\x00\x01\x01a\x00\x00\x01\x01s\x01c\x00\x01\x10\x00\x01h\x00\x00' + eof(1, 1, 0, 1, 0, 0))
    yield 'v2-cand-bad-sym', seal_v2(hdr0 + b'\x00' + own_local + b'\x05\x00\x00\x00\x01\x01a\x00\x00\x01\x01s\x01c\x00\x01\x0c\x00\x01h\x00\x00' + eof(1, 1, 0, 0, 0, 0))
    yield 'v2-site-bad-given', seal_v2(hdr0 + b'\x00' + own_local + b'\x05\x00\x00\x00\x01\x01a\x00\x00\x01\x01s\x01c\x01\x01g\x00\x01\x01\x00' + eof(1, 1, 0, 0, 0, 0))
    yield 'v2-site-bad-chosen-oob', seal_v2(hdr0 + b'\x00' + own_local + sym0 + b'\x05\x00\x00\x00\x01\x01a\x00\x00\x01\x01s\x01c\x00\x01\x0c\x00\x01h\x02\x01\x00' + eof(1, 1, 0, 1, 0, 0))
    yield 'v2-site-chosen-unreachable', seal_v2(hdr0 + b'\x00' + own_local + sym0 + b'\x05\x00\x00\x00\x01\x01a\x00\x00\x01\x01s\x01c\x00\x01\x08\x00\x01h\x02\x00\x00' + eof(1, 1, 0, 1, 0, 0))
    yield 'v2-site-chosen-disabled', seal_v2(hdr0 + b'\x00' + own_local + sym0 + b'\x05\x00\x00\x00\x01\x01a\x00\x00\x01\x01s\x01c\x00\x01\x04\x00\x01h\x02\x00\x00' + eof(1, 1, 0, 1, 0, 0))


def v2_error_cases(v2_gold):
    d0, hdr0, own_local, sym0, _, _ = synthetic_v2_base()
    eof = lambda g, o, s, y, f, c: b'\x00' + struct.pack('<6I', g, o, s, y, f, c)
    # P1-5: Real empty v1 stream (88 B), real non-empty v1 GOLD, short unknown version (16 B),
    # full legacy/future versions, and all 4 reserved-bit fields -> exact "DP unsupported version".
    yield 'err-real-empty-v1', stream(), 'DP unsupported version'
    yield 'err-real-gold-v1', GOLD, 'DP unsupported version'
    yield 'err-short-v3-16b', b'MLF-DP-STREAM\x00\x03\x00', 'DP unsupported version'
    yield 'err-full-v1', seal_v2(b'MLF-DP-STREAM\x00\x01\x00' + v2_gold[16:-32]), 'DP unsupported version'
    yield 'err-full-v3', seal_v2(b'MLF-DP-STREAM\x00\x03\x00' + v2_gold[16:-32]), 'DP unsupported version'
    yield 'err-full-v2_1', seal_v2(b'MLF-DP-STREAM\x00\x02\x01' + v2_gold[16:-32]), 'DP unsupported version'
    yield 'err-res-stream-flags', seal_v2(hdr0 + b'\x02' + eof(0, 0, 0, 0, 0, 0)), 'DP unsupported version'
    yield 'err-res-scope-flags', seal_v2(hdr0 + b'\x00' + own_local + b'\x02\x00\x08\x00\x00\x00' + eof(0, 1, 1, 0, 0, 0)), 'DP unsupported version'
    yield 'err-res-group-flags', seal_v2(hdr0 + b'\x00' + own_local + b'\x05\x00\x00\x10\x01\x01x\x00\x00\x00\x00' + eof(1, 1, 0, 0, 0, 0)), 'DP unsupported version'
    yield 'err-res-cand-flags', seal_v2(hdr0 + b'\x00' + own_local + sym0 + b'\x05\x00\x00\x00\x01\x01a\x00\x00\x01\x01s\x01c\x00\x01\x10\x00\x01h\x00\x00' + eof(1, 1, 0, 1, 0, 0)), 'DP unsupported version'
    # Distinct non-version errors must stay distinct:
    yield 'err-short-bad-magic', b'XLF-DP-STREAM\x00\x02\x00', 'DP v2 stream header'
    yield 'err-full-bad-magic', seal_v2(b'X' + v2_gold[1:-32]), 'DP v2 stream header'
    yield 'err-short-v2-16b', HEADER_V2, 'DP v2 stream truncated'
    yield 'err-short-v2-100b', v2_gold[:100], 'DP v2 stream truncated'
    yield 'err-bad-body-mode', seal_v2(hdr0 + b'\x00' + own_local + b'\x05\x00\x00\x03\x01\x01x\x00\x00\x00\x00' + eof(1, 1, 0, 0, 0, 0)), 'DP v2 body mode'
    yield 'err-superclass-slot-2p62', seal_v2(hdr0 + b'\x00\x01\x01p\x01M\x00\x03\x04\x00\x01C\x02' + b'\x80' * 8 + b'\x40' + eof(0, 1, 0, 1, 0, 0)), 'DP v2 varint overflow'
    yield 'err-builtin-prelude-int', seal_v2(hdr0 + b'\x00\x01\x01p\x07Prelude\x00\x03\x00\x00\x03Int\x05' + eof(0, 1, 0, 1, 0, 0)), 'DP v2 symbol supplier mismatch'
    yield 'err-builtin-prelude-true', seal_v2(hdr0 + b'\x00\x01\x01p\x07Prelude\x00\x03\x00\x00\x04True\x07\x01' + eof(0, 1, 0, 1, 0, 0)), 'DP v2 symbol supplier mismatch'
    yield 'err-builtin-prelude-add', seal_v2(hdr0 + b'\x00\x01\x01p\x07Prelude\x00\x03\x00\x00\x06addInt\x06\x08' + eof(0, 1, 0, 1, 0, 0)), 'DP v2 symbol supplier mismatch'


def le(n):
    return struct.pack('<I', n)


def block(fields, magic=b'DP\1'):
    crc = zlib.crc32(magic + bytes(4) + fields)
    return magic + le(crc) + fields


def sealed(data):
    return data + hashlib.sha256(data).hexdigest().encode()


def stream(*blocks, header=HEADER, count=None):
    body = b''.join(le(len(b)) + b for b in blocks)
    return sealed(header + body + le(0) + le(len(blocks) if count is None else count))


# Independent golden bytes. All sample lengths fit in a single LEB128 digit.
OWNER = b'\1p\1M'
KEY = OWNER + b'\1x\0'
FACET = b'\1\3Int\1\0'
GUARD = OWNER + b'\1v\1s\1a\1r\1e\0'
HIT = b'\0\0\1x\1' + KEY + FACET
MISS = b'\1\2\1y\0'
USE = b'\0' + KEY + FACET
SITE = b'\1a\2\xce\xb4\1\1g\1\1\0' + KEY + b'\2eq\1\1\2\0'
RICH = block(GUARD + b'\2' + HIT + MISS + b'\1' + USE + b'\1' + SITE)
PLAIN = block(GUARD.replace(b'\1a', b'\1b') + bytes(3))
GOLD = stream(RICH, PLAIN)


def repeated():
    return stream(*(block(GUARD.replace(b'\1a', b'\7' + str(1000000 + i).encode()) + bytes(3))
                    for i in range(8192)))


def long_block(last):
    # Two LEB128 digits encode 4,097. Exercise the large-text path too.
    return block(GUARD.replace(b'\1v', b'\x81\x20' + b'x' * 4096 + last) + bytes(3))


def invalid():
    for i in range(len(GOLD)):
        yield f'prefix-{i}', GOLD[:i]
    yield 'digest', GOLD[:-1] + b'!'
    yield 'extra', GOLD + b'!'
    yield 'version', stream(RICH, header=HEADER[:-2] + b'\2\0')
    yield 'magic', stream(RICH, header=b'X' + HEADER[1:])
    yield 'count', stream(RICH, count=2)
    yield 'order', stream(PLAIN, RICH)
    yield 'duplicate', stream(RICH, RICH)
    yield 'length', sealed(HEADER + le(2**32 - 1) + bytes(8))
    yield 'early-end', sealed(HEADER + bytes(4) + GOLD[16:-64])
    yield 'inner-length', sealed(HEADER + le(len(RICH) + 1) + RICH + le(0) + le(1))
    yield 'overlong', stream(block(GUARD.replace(b'\1M', b'\2\xc0\x80') + bytes(3)))
    yield 'surrogate', stream(block(GUARD.replace(b'\1M', b'\3\xed\xa0\x80') + bytes(3)))
    yield 'long-utf8', stream(long_block(b'\xff'))
    yield 'crc', stream(RICH[:-1] + b'\xff')
    for m in (b'EP\1', b'DP\2'):
        yield 'inner-' + m.hex(), stream(block(GUARD + bytes(3), m))
    # Reseal both layers to reach the decoder, including nested budgets.
    for label, fields in (
        ('utf8', GUARD.replace(b'\1M', b'\1\xff') + bytes(3)),
        ('name', GUARD.replace(b'\1M', b'\0') + bytes(3)),
        ('flag', GUARD[:-1] + b'\2' + bytes(3)),
        ('nonminimal', GUARD + b'\x80\0\0\0'),
        ('count-budget', GUARD + b'\xff\xff\xff\x7f'),
        ('probe-order', GUARD + b'\2' + MISS + HIT + bytes(2)),
        ('use-order', GUARD + b'\0\2' + USE + USE + b'\0'),
        ('site-order', GUARD + b'\0\0\2' + SITE + SITE),
        ('chosen', GUARD + b'\0\0\1' + SITE[:-1] + b'\1'),
        ('disabled', GUARD + b'\0\0\1' + SITE[:-3] + b'\0\2\0'),
        ('tag', GUARD + b'\0\1\6\0'),
        ('padding', GUARD + bytes(4)),
    ):
        yield label, stream(block(fields))


def compile_native(work, receipt):
    # Keep a single native worker and install no tools into the checkout.
    runtime = ROOT / 'runtime'
    clang = Path(shutil.which('clang')).resolve()
    runner = work / 'mlf-build-runner'
    run_compiler(work, [clang, '-O2', '-std=c11', '-Wall', '-Wextra', '-Werror', RUNNER, '-o', runner])
    packages = ['mlf-artifacts', 'mlf-crates', 'mlf-foundation', 'mlf-frontend', 'mlf-language-core']
    project = {
        'format': 1, 'name': 'dependency-blocks', 'version': '0.1.0',
        'dependencies': {p: {'path': os.path.relpath(ROOT / 'libraries' / p, work)} for p in packages},
        'executables': {'deps': {'main': FIXTURE.name, 'profile': 'compact-gc',
                                  'dependencies': packages, 'source-syntax': 'shared-haskell-v1'}},
    }
    shutil.copyfile(FIXTURE, work / FIXTURE.name)
    manifest = work / 'mlf.toml'
    manifest_toml.write(manifest, project)
    tools = receipt.parent / 'bin'
    product = work / 'native'
    run_compiler(work, [tools / 'mlfpkg', '--offline', '--locked', '--manifest', manifest,
                        '--backend=mlf-ncg', '--compiler', tools / 'emlf',
                        '--runtime', runtime / 'mlf_runtime.c', '--clang', clang,
                        '--cache-dir', work / 'cache', '--build-dir', product, '--jobs', '1',
                        '--timeout', '1200', 'build', '--target', 'deps', '--crate-layout', 'multi',
                        '--link-mode', 'native'], env=dict(os.environ, MLF_BUILD_RUNNER=str(runner)))
    return product / 'bin/deps'


def qualify(out, binaries):
    paths = []
    for label, data in invalid():
        p = out / (label + '.bad')
        p.write_bytes(data)
        paths.append(p)
    frames = [out / 'a.dp', out / 'b.dp']
    for p, data in zip(frames, (RICH, PLAIN), strict=True):
        p.write_bytes(data)
    deep = repeated()
    large = out / 'large.dp'
    large.write_bytes(long_block(b'y'))
    # Give relative destinations real parents and old contents. On POSIX
    # a drive prefix is an ordinary directory, not an absolute path.
    cwd = out / 'paths'
    cwd.mkdir()
    invalid_paths = ['rel-out.dp', 'sub/rel-out.dp']
    if os.name == 'posix':
        invalid_paths.extend(['C:/tmp/out.dp', r'C:\tmp\out.dp', r'\out.dp'])
    for name in invalid_paths:
        target = cwd / name
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(b'old\0contents\xff')
    occupied = cwd / 'occupied'
    occupied.mkdir()
    invalid_paths.append(str(occupied) + '/')

    def snapshot():
        return {p.relative_to(cwd): None if p.is_dir() else p.read_bytes()
                for p in cwd.rglob('*')}

    original = snapshot()
    results = []
    for engine, binary in binaries.items():
        for stack in (2, 8):
            def limit():
                resource.setrlimit(resource.RLIMIT_STACK, (stack * 2**20,) * 2)

            def check(mode, path, expected, files=()):
                text = ''.join(str(f) + '\n' for f in files) + '\n'
                proc = subprocess.run([binary, mode, path], cwd=cwd, text=True, input=text,
                                      capture_output=True, preexec_fn=limit, timeout=120)
                require(proc.returncode == 0 and proc.stdout.strip() == expected and not proc.stderr,
                        (engine, stack, mode, path, proc.returncode, proc.stdout, proc.stderr))
                require(not list(out.glob('*.stage-*')), 'leaked staging directory')
                require(snapshot() == original, (engine, stack, mode, path, 'changed target or residue'))
                results.append([engine, stack, mode, proc.stdout.strip()])

            dest = out / f'{engine}-{stack}.ds'
            check('controls', dest, 'PASS controls')
            require(dest.read_bytes() == GOLD, 'publication changed after failed producer')
            check('site-limits', dest, 'PASS site limits')
            for name in invalid_paths:
                check('invalid-path', name, 'PASS invalid path')
            check('reject', dest, str(len(paths)), paths)
            check('publish-error', occupied, 'PASS publish error')
            require(occupied.is_dir(), 'replaced destination directory')
            check('stress', dest, '8192')
            require(dest.read_bytes() == deep, 'many-frame stream mismatch')
            check('copy', dest, '1', [large])
            require(dest.read_bytes() == stream(long_block(b'y')), 'long-text mismatch')
            check('copy', dest, '2', frames)
            require(dest.read_bytes() == GOLD, 'independent block/stream mismatch')

    # DP v2 cross-engine dual-stack checks: byte-identical rich/stress outputs,
    # independent Python ReaderV2 parsing, exact error diagnostics, poison/atomic
    # guarantees, version fallbacks, and corruptions.
    v2_gold = None
    v2_stress_bytes = None
    v2_paths = None
    v2_fallbacks = None
    v2_err_pairs = None
    for engine, binary in binaries.items():
        for stack in (2, 8):
            def limit():
                resource.setrlimit(resource.RLIMIT_STACK, (stack * 2**20,) * 2)

            def check_v2(mode, path, expected, lines=()):
                text = ''.join(str(x) + '\n' for x in lines) + '\n'
                proc = subprocess.run([binary, mode, path], cwd=cwd, text=True, input=text,
                                      capture_output=True, preexec_fn=limit, timeout=180)
                require(proc.returncode == 0 and proc.stdout.strip() == expected and not proc.stderr,
                        (engine, stack, mode, path, proc.returncode, proc.stdout, proc.stderr))
                require(not list(out.glob('*.stage-*')), 'leaked v2 staging directory')
                require(snapshot() == original, (engine, stack, mode, path, 'changed target or residue'))
                results.append([engine, stack, mode, proc.stdout.strip()])

            v2_dest = out / f'{engine}-{stack}.dp2'
            check_v2('v2-controls', v2_dest, 'PASS v2 controls')
            raw_v2 = v2_dest.read_bytes()
            if v2_gold is None:
                v2_gold = raw_v2
                parsed = parse_v2(v2_gold)
                require(parsed == expected_v2_gold(), ('v2 parsed golden mismatch', parsed))
                v2_paths = []
                for label, data in invalid_v2(v2_gold):
                    try:
                        parse_v2(data)
                    except (ValueError, UnicodeDecodeError, IndexError, struct.error):
                        pass
                    else:
                        raise AssertionError('Python parse_v2 unexpectedly accepted ' + label)
                    p = out / (label + '.bad2')
                    p.write_bytes(data)
                    v2_paths.append(p)
                v2_err_pairs = []
                v2_fallbacks = []
                for label, data, expected_err in v2_error_cases(v2_gold):
                    try:
                        parse_v2(data)
                    except (ValueError, UnicodeDecodeError, IndexError, struct.error):
                        pass
                    else:
                        raise AssertionError('Python parse_v2 unexpectedly accepted ' + label)
                    ep = out / (label + '.err2')
                    ep.write_bytes(data)
                    v2_err_pairs.append((ep, expected_err))
                    if expected_err == 'DP unsupported version':
                        v2_fallbacks.append(ep)
            else:
                require(raw_v2 == v2_gold, (engine, stack, 'v2 golden bytes mismatch'))
            for name in invalid_paths:
                check_v2('v2-invalid-path', name, 'PASS v2 invalid path')
            check_v2('v2-publish-error', occupied, 'PASS v2 publish error')
            require(occupied.is_dir(), 'v2 replaced destination directory')
            # P2-1: Swallowed-error and normal-throw body failures preserve existing target bytes & clean staging dir
            check_v2('v2-swallow-error', v2_dest, 'PASS v2 swallow error')
            require(v2_dest.read_bytes() == v2_gold, 'v2 swallowed error mutated destination')
            check_v2('v2-throw-error', v2_dest, 'PASS v2 throw error')
            require(v2_dest.read_bytes() == v2_gold, 'v2 thrown error mutated destination')
            for fp in v2_fallbacks:
                check_v2('v2-version-fallback', fp, 'PASS v2 version fallback')
            err_lines = []
            for ep, msg in v2_err_pairs:
                err_lines.append(str(ep))
                err_lines.append(msg)
            check_v2('v2-expect-error', v2_dest, str(len(v2_err_pairs)), err_lines)
            check_v2('v2-reject', v2_dest, str(len(v2_paths)), v2_paths)
            v2_stress_dest = out / f'{engine}-{stack}-stress.dp2'
            check_v2('v2-stress', v2_stress_dest, '8192')
            sbytes = v2_stress_dest.read_bytes()
            if v2_stress_bytes is None:
                v2_stress_bytes = sbytes
                sp = parse_v2(v2_stress_bytes)
                require(len(sp['groups']) == 8192 and sp['pkg'] == 'stress/1.0/lib', 'v2 stress parse')
            else:
                require(sbytes == v2_stress_bytes, (engine, stack, 'v2 stress bytes mismatch'))
    return dict(runs=results, rejected=len(paths), v2_rejected=len(v2_paths),
                v2_error_cases=len(v2_err_pairs), invalid_paths=invalid_paths,
                stress=hashlib.sha256(deep).hexdigest(),
                v2_stress=hashlib.sha256(v2_stress_bytes).hexdigest(),
                golden=hashlib.sha256(GOLD).hexdigest(),
                v2_golden=hashlib.sha256(v2_gold).hexdigest())


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('--build-receipt', type=Path, required=True)
    parser.add_argument('--output', type=Path, required=True)
    args = parser.parse_args()
    receipt = args.build_receipt.resolve(strict=True)
    out = args.output.resolve()
    require(not out.is_relative_to(receipt.parent), 'output overlaps producer')
    out.mkdir()
    files = [receipt, FIXTURE, Path(__file__), RUNNER, ROOT / 'runtime/mlf_runtime.c',
             Path(manifest_toml.__file__),
             ROOT / 'libraries/mlf-artifacts/Bootstrap/ArtifactDeps.hs',
             ROOT / 'libraries/mlf-artifacts/Bootstrap/ArtifactTypes.hs']
    inputs = {str(p): sha(p) for p in files}
    producer = authenticate_build(receipt, receipt.parent / 'bin', ROOT)
    with tempfile.TemporaryDirectory(dir=out) as tmp:
        work = Path(tmp)
        binaries = {'ghc': compile_host(work, receipt, producer, FIXTURE),
                    'mlf-ncg': compile_native(work, receipt)}
        images = {name: sha(path) for name, path in binaries.items()}
        results = qualify(out, binaries)
        require(images == {name: sha(path) for name, path in binaries.items()}, 'changed fixture')
    authenticate_build(receipt, receipt.parent / 'bin', ROOT)
    require(all(sha(Path(p)) == digest for p, digest in inputs.items()), 'changed test input')
    results.update(complete=True, inputs=inputs, binaries=images)
    (out / 'receipt.json').write_text(json.dumps(results, indent=2) + '\n')
    print('PASS artifact-deps/cross-engine-streams', results['rejected'], len(results['runs']))


if __name__ == '__main__':
    main()
