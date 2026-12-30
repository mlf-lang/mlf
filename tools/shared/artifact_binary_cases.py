#!/usr/bin/env python3
"""Finite, predeclared cross-language corpus; expected outcomes are specification-derived."""
from dataclasses import dataclass, replace
import struct
from artifact_binary_reference import Limits, Writer, explicit_document, repair_crc, tree_document, MIN_I, MAX_I

@dataclass(frozen=True)
class Case:
    name: str
    data: bytes
    accepts: bool
    schema: int = 7
    limits: Limits = Limits()
    roots: tuple = ()

SCALAR_ROOTS = tuple([('int', x) for x in (MIN_I, -65536, -129, -128, -1, 0, 1, 63, 64, 127, 128, 65535, MAX_I)] +
    [('bits', x) for x in (0, MIN_I, 1, 0x000fffffffffffff, 0x0010000000000000,
        0x3ff0000000000000, 0x7fefffffffffffff, 0x7ff0000000000000, -0x10000000000000,
        0x7ff8000000000001, 0x7ff0000000000001, -2251799813685247)] +
    [('text', x) for x in ('', '\0', 'ASCII', 'α😀', '\x7f\x80\u07ff\u0800\ud7ff\ue000\uffff\U00010000\U0010ffff', 'a\0b')])
SHARED_LEAF = ('node', 31, (('int', -7), ('text', 'same hint\0😀')))
SHARED_ROOTS = (('node', 70, (SHARED_LEAF,)), ('node', 72, (SHARED_LEAF, SHARED_LEAF)),
                ('node', 72, (SHARED_LEAF, SHARED_LEAF)), ('text', 'same hint\0😀'))

def word(raw, offset, value, crc=True):
    out = bytearray(raw); struct.pack_into('<I', out, offset, value)
    return repair_crc(out) if crc else bytes(out)

def sections(raw, *, symbols=None, nodes=None, roots=None):
    header = list(struct.unpack_from('<18I', raw, 8))
    old_s, old_n, old_r = header[6], header[9], header[13]
    s = raw[old_s:old_n] if symbols is None else symbols
    n = raw[old_n:old_r] if nodes is None else nodes
    r = raw[old_r:] if roots is None else roots
    header[4] = 80 + len(s+n+r); header[7] = len(s); header[9] = 80 + len(s)
    header[10] = len(n); header[13] = 80 + len(s+n); header[14] = len(r); header[17] = 0
    return repair_crc(raw[:8] + struct.pack('<18I', *header) + s+n+r)

def corpus():
    cases = []
    def good(name, roots, **kw):
        cases.append(Case(name, tree_document(roots), True, roots=tuple(roots), **kw))
    def bad(name, data, **kw): cases.append(Case(name, data, False, **kw))
    # Exercise the fused and checksum-first symbol paths with independently
    # authored bytes at both thresholds. All values remain within wire limits.
    multibyte = 'a' * 1025 + 'é中😀' + 'b' * 32
    good('scan-mixed-widths', (('text',''),('text',multibyte),('text','end')))
    good('scan-symbol-cap', (('text','a' * 65533),))       # 3-byte length = 65536
    good('scan-symbol-over-cap', (('text','a' * 65534),))
    for count in (1024,1025):
        good('scan-count-'+str(count), tuple(('text',str(i)) for i in range(count)))
    valid = tree_document((('text',multibyte),))
    location = valid.index('😀'.encode())
    for name, replacement in [('continuation',0x41),('overlong',0x80)]:
        mutated = bytearray(valid)
        mutated[location+1] = replacement
        bad('scan-invalid-'+name,repair_crc(mutated))
    for name,offset in [('symbol',location),('node',struct.unpack_from('<I',valid,44)[0]),('root',-1)]:
        mutated = bytearray(valid); mutated[offset] ^= 1
        bad('scan-crc-'+name,bytes(mutated))
    good('empty', ())
    good('int-zero', (('int', 0),))
    good('all-scalars', SCALAR_ROOTS)
    good('structural-sharing', SHARED_ROOTS)
    good('ordered-distinct-roots', (('int', 2), ('int', 1), ('int', 2)))
    good('same-id-different-hint', (('node', 31, (('int', 9), ('text', 'a'))),
                                    ('node', 31, (('int', 9), ('text', 'b')))))
    good('same-hint-different-id', (('node', 31, (('int', 9), ('text', 'a'))),
                                    ('node', 31, (('int', 10), ('text', 'a')))))
    # These have identical byte lengths to the decoder's optional text hint.
    # Cross the table-CRC threshold and cover mismatches at either end.
    run = 'A' * 1100
    for label, value in [('equal', run), ('first', 'B' + run[1:]),
                         ('last', run[:-1] + 'B'), ('unicode', run[:-2] + 'é')]:
        good('long-symbol-' + label, (('text', value),))
    valid = tree_document((('text', run),))
    for index, label in [(valid.index(run.encode()), 'first'), (valid.index(run.encode()) + len(run) - 1, 'last')]:
        raw = bytearray(valid)
        raw[index] = 255
        bad('long-symbol-invalid-' + label, repair_crc(raw))
    good('max-node-tag', (('node', 2147483647, ()),))
    base = tree_document((('int', 0),))
    empty = tree_document(())
    for n in (0, 1, 7, 8, 20, 76, 79, 80, len(base)-1): bad('truncated-' + str(n), base[:n])
    bad('magic-first-byte', b'X' + base[1:])
    for offset, value, label in [(8,0,'version-zero'), (8,2,'version-future'), (12,1,'flags'),
        (16,8,'schema'), (20,79,'header-length'), (24,len(base)-1,'total-short'),
        (24,len(base)+1,'total-long'), (28,1,'symbol-count'), (32,81,'symbol-offset'),
        (36,1,'symbol-length'), (40,0,'node-count'), (44,81,'node-offset'),
        (48,1,'node-length'), (52,1,'edge-count'), (56,0,'root-count'),
        (60,80,'root-offset'), (64,0,'root-length'), (68,2,'node-width'), (72,2,'symbol-width')]:
        bad('header-' + label, word(base, offset, value))
    for offset,label in [(28,'symbols'),(40,'nodes'),(52,'edges'),(56,'roots')]:
        bad('header-huge-'+label,word(base,offset,0xffffffff))
    for offset,label in [(68,'node'),(72,'symbol')]:
        for value in (0,33,0xffffffff):bad('header-width-'+label+'-'+str(value),word(base,offset,value))
    bad('crc-mismatch', word(base, 76, 0, crc=False))
    bad('payload-crc-mismatch', base[:-1] + bytes([base[-1] ^ 1]))
    bad('trailing-byte', base + b'\0')
    bad('empty-plus-node', explicit_document([], [(0,0)], []))
    bad('empty-plus-symbol', explicit_document(['unused'], [], []))
    bad('root-out-of-range', explicit_document([], [(0,0)], [1]))
    bad('child-self-cycle', explicit_document([], [(3,(0,(0,)))], [0]))
    bad('child-forward', explicit_document([], [(3,(0,(1,))), (0,0)], [0]))
    bad('duplicate-int-node', explicit_document([], [(0,0),(0,0)], [0,1]))
    bad('duplicate-bits-node', explicit_document([], [(1,1),(1,1)], [0,1]))
    bad('duplicate-text-node', explicit_document(['x'], [(2,0),(2,0)], [0,1]))
    bad('duplicate-structural-node', explicit_document([], [(0,0),(3,(9,(0,))),(3,(9,(0,)))], [1,2]))
    bad('duplicate-symbol', explicit_document(['x','x'], [(2,0),(2,1)], [0,1]))
    bad('unused-symbol', explicit_document(['x','y'], [(2,0)], [0]))
    bad('out-of-order-first-symbol', explicit_document(['x','y'], [(2,1),(2,0)], [0,1]))
    bad('text-symbol-out-of-range', explicit_document(['x'], [(2,1)], [0]))
    bad('unused-node', explicit_document([], [(0,0),(0,1)], [1]))
    bad('root-postorder', explicit_document([], [(0,0),(0,1)], [1,0]))
    bad('children-postorder', explicit_document([], [(0,0),(0,1),(3,(5,(1,0)))], [2]))
    bad('node-padding-byte', sections(base, nodes=base[80:82]+b'\0'))
    bad('root-padding-byte', sections(base, roots=base[-1:]+b'\0'))
    bad('node-padding-bits', sections(base, nodes=bytes([base[80], base[81] | 128])))
    bad('root-padding-bits', sections(base, roots=bytes([128])))
    bad('node-tag-too-large', explicit_document([], [(3,(2147483648,()))], [0]))
    for encoded, label in [(b'\x80\0','overlong-zero'), (b'\x81\0','overlong-one'),
        (b'\x80'*9+b'\2','overflow'), (b'\xff'*10,'continued-tenth'),
        (b'\x80'*10+b'\0','eleven-groups'), (b'\x80','truncated')]:
        bits = Writer(); bits.put(0,2)
        for b in encoded: bits.put(b,8)
        bad('int-varint-' + label, sections(base,nodes=bits.bytes()))
    for tag_bytes, count_bytes, label in [(b'\x80\0',b'\0','tag-overlong'),
        (b'\0',b'\x80\0','arity-overlong'),(b'\0',b'\xff'*9+b'\2','arity-overflow')]:
        bits=Writer();bits.put(3,2)
        for b in tag_bytes+count_bytes:bits.put(b,8)
        bad('node-varint-'+label,sections(base,nodes=bits.bytes()))
    text_base = tree_document((('text','x'),))
    bad('symbol-varint-overlong', sections(text_base,symbols=b'\x81\0x'))
    bad('symbol-section-trailing', sections(text_base,symbols=b'\1x\0'))
    bad('symbol-length-truncated', sections(text_base,symbols=b'\2x'))
    for data, label in [(b'\x80','continuation'),(b'\xc0\x80','overlong-nul'),
        (b'\xe0\x80\x80','overlong-three'),(b'\xf0\x80\x80\x80','overlong-four'),
        (b'\xed\xa0\x80','surrogate-first'),(b'\xed\xbf\xbf','surrogate-last'),
        (b'\xf4\x90\x80\x80','above-unicode'),(b'\xf5\x80\x80\x80','bad-lead'),
        (b'\xff','ff'),(b'\xe2\x82','truncated'),(b'\xc2x','bad-follow')]:
        bad('utf8-' + label, explicit_document([data],[(2,0)],[0]))
    limits = Limits()
    for field, value, raw, label in [
        ('bytes',80,base,'bytes'), ('symbols',0,text_base,'symbols'),
        ('symbol_bytes',0,text_base,'single-symbol'), ('total_symbol_bytes',0,text_base,'total-symbol'),
        ('nodes',0,base,'nodes'), ('edges',0,base,'roots')]:
        changes = {field:value}
        if field=='total_symbol_bytes': changes['symbol_bytes']=0
        if field=='bytes': changes.update(symbol_bytes=0,total_symbol_bytes=0)
        bad('limit-' + label, raw, limits=replace(limits, **changes))
    chain = [(0,0)] + [(3,(2,(i-1,))) for i in range(1,9)]
    chain_bytes = explicit_document([], chain, [8])
    bad('limit-depth',chain_bytes,limits=replace(limits,depth=8))
    cases.append(Case('depth-exact-boundary',chain_bytes,True,limits=replace(limits,depth=9)))
    bomb = [(0,0)] + [(3,(2,(i-1,i-1))) for i in range(1,16)]
    bad('limit-dag-expansion',explicit_document([],bomb,[15]),limits=replace(limits,work=65534))
    cases.append(Case('dag-work-exact-boundary',explicit_document([],bomb,[15]),True,
                      limits=replace(limits,work=65535)))
    bad('limit-root-work',explicit_document([],[(0,0)],[0,0]),limits=replace(limits,work=1))
    bad('limit-text-work-utf8-bytes',tree_document((('text','😀'),)),limits=replace(limits,work=4))
    bad('limit-edges',explicit_document([],[(0,0),(3,(0,(0,0)))],[1]),limits=replace(limits,edges=1))
    for field, value in [('bytes',79),('depth',0),('depth',65537),('work',-1),('nodes',2147483648)]:
        bad('invalid-limits-'+field+'-'+str(value),empty,limits=replace(limits,**{field:value}))
    bad('invalid-limits-single-total',empty,limits=replace(limits,symbol_bytes=9,total_symbol_bytes=8))
    bad('invalid-limits-total-file',empty,limits=replace(limits,total_symbol_bytes=limits.bytes+1))
    return tuple(cases)


def envelope_cases(directory):
    """Frame opaque blocks independently. Seal malformed directories too."""
    from hashlib import sha256

    def natural(value):
        writer = Writer()
        writer.varuint(value)
        return writer.bytes()

    def header(role):
        return (b'MLFCOB\r\n' if role == 1 else b'MLFCIB\r\n') + struct.pack('<II', 1, role)

    def seal(body, index, role=1, *, offset=None, length=None, version=1, tag=None):
        head = header(role)
        foot = b'MLFEND\r\n' + struct.pack('<IIQQ', version, role if tag is None else tag,
            len(head + body) if offset is None else offset, len(index) if length is None else length)
        return head + body + index + foot + sha256(b'MLF.DIR.1\n' + head + foot + index).digest()

    def frame(parts, role=1):
        body, index, rows = bytearray(), bytearray(natural(len(parts))), []
        for key, payload in parts:
            start = 16 + len(body)
            digest = sha256(b'MLF.BLOCK.1\n' + header(role) + payload).digest()
            index.extend(natural(start) + natural(len(payload)) + natural(len(key)) + key + digest)
            body.extend(payload)
            rows.append(f'BLOCK {sha256(key).hexdigest()} {start} {len(payload)} {digest.hex()}')
        return seal(body, index, role), rows

    requests, expected = [], []

    def case(label, data, result, *, role=1, width=1, budget=268435456, limits=Limits()):
        name = 'frame-' + label
        with (directory/name).open('xb') as stream:
            stream.write(data)
        requests.extend((name, role, width, budget, limits.bytes, limits.symbols, limits.symbol_bytes,
                         limits.total_symbol_bytes, limits.nodes, limits.edges, limits.depth, limits.work))
        if isinstance(result, str):
            expected.append(name + ' error ' + result)
        else:
            expected.append(name + ' ok')
            expected.extend(result)

    empty, _ = frame([])
    pair, rows = frame([(b'A', b'x'), (b'\xc2\xa2', b'y')], 2)
    if (sha256(empty).hexdigest() != '4dda74db5224cb58eadae18c957661f15d2a700d83a23e58ae6247b1697b447d'
            or sha256(pair).hexdigest() != 'ebf894a175fb36ae349aff4468c26914c39d37d886a777132b3bbf5d7c716252'):
        raise ValueError('independent zero and two-block golden bytes changed')
    case('empty', empty, [], limits=Limits(81, 0, 0, 0, 0, 0, 1, 0), budget=81)
    exact = Limits(156, 2, 2, 3, 2, 2, 1, 5)
    case('pair', pair, rows, role=2, limits=exact, budget=161)
    for field, error in [('bytes', 'byte file exceeds limit'), ('symbols', 'symbol count'),
                         ('symbol_bytes', 'key limit'), ('total_symbol_bytes', 'total key bytes'),
                         ('nodes', 'node count'), ('edges', 'edge count'),
                         ('depth', 'invalid reader limits'), ('work', 'expanded work')]:
        case(field, pair, error, role=2, limits=replace(exact, **{field: getattr(exact, field) - 1}))
    case('package', pair, 'package work', role=2, budget=160)
    case('physical', empty, 'package work', budget=80)
    case('rows', pair, 'package work', role=2, budget=157)
    case('package-cap', empty, 'invalid reader limits', budget=268435457)
    case('cap', empty, 'invalid reader limits', limits=replace(Limits(), bytes=268435457))
    case('zero-window', b'', 'invalid reader limits', width=0)
    case('large-window', b'', 'invalid reader limits', width=65537)

    text = 'A\0¢€😀\U0010ffff'.encode()
    wide, blocks = frame([(text, b'x'*127), (b'B'*128, b'y'*128), (b'C', b'z'*16384)])
    for width in (1, 2, 3, 7, 64, 65536):
        case('window-' + str(width), wide, blocks, width=width)
    # Check both sides of a 64 KiB payload refill and a second directory
    # window. Keep offsets unaligned and change the very last payload byte.
    parts = [(b'A', b'a' * 65535), (b'B', b'b' * 65536), (b'C', b'c' * 65537)]
    case('pinned-blocks', *frame(parts), width=65536)
    tail, _ = frame([parts[-1]])
    last = 16 + 65536
    case('pinned-tail', tail[:last] + b'!' + tail[last + 1:], 'block digest', width=65536)
    # The small interface pair suffices to test competing corruptions.
    both = pair[:17] + b'!' + pair[18:-1] + bytes([pair[-1] ^ 1])
    case('pinned-order', both, 'directory digest', role=2)
    case('pinned-directory', *frame([(bytes([k]) * 4096, b'x') for k in range(65, 81)]),
         width=65536)
    case('scalar-at-4095', *frame([(b'Q'*4095 + '😀'.encode(), b'x')]), width=4096)
    # Five directory bytes precede the key. Place the lead at refill offset
    # 4095, with the first continuation (or its replacement) in the next read.
    prefix = b'Q'*4090 + b'\xf0'
    case('refill-scalar', *frame([(prefix + b'\x9f\x98\x80', b'x')]), width=4096)
    case('refill-invalid', frame([(prefix + b'A\x98\x80', b'x')])[0], 'key UTF-8', width=4096)
    for i, key in enumerate([b'\x80', b'\xc0\x80', b'\xe0\x80\x80', b'\xed\xa0\x80',
                             b'\xf4\x90\x80\x80', b'\xf0\x90\x80', b'\xc2A']):
        case('utf8-' + str(i), frame([(key, b'x')])[0], 'key UTF-8')
    for label, a, b in [('duplicate', b'a', b'a'), ('unordered', b'b', b'a')]:
        case(label, frame([(a, b'x'), (b, b'y')])[0], 'key order')

    case('empty-file', b'', 'short envelope')
    case('short', empty[:79], 'short envelope')
    case('no-directory', seal(b'', b''), 'directory offset')
    case('truncated', empty[:-1], 'footer magic')
    case('appended', empty + b'!', 'footer magic')
    case('wrong-role', pair, 'header magic')
    case('version-before-kind', empty[:8] + struct.pack('<II', 2, 2) + empty[16:], 'header version')
    case('kind', empty[:12] + struct.pack('<I', 2) + empty[16:], 'header kind')
    case('footer-version', seal(b'', b'\0', version=2, tag=2), 'footer version')
    case('footer-kind', seal(b'', b'\0', tag=2), 'footer kind')
    for n in (0, 15, 17, 1 << 32, 1 << 63, (1 << 64) - 1):
        case('offset-' + str(n), seal(b'', b'\0', offset=n), 'directory offset')
        case('length-' + str(n), seal(b'', b'\0', length=n), 'directory length')
    case('empty-body-gap', seal(b'!', b'\0'), 'incomplete coverage')
    case('directory-junk', seal(b'', b'\0!'), 'directory trailing bytes')
    # The first row uses 36 bytes. Reseal to isolate adjacency, truncation
    # and cross-kind substitution from accidental directory corruption.
    index = pair[18:-64]
    for offset in (16, 18):
        altered = index[:37] + bytes([offset]) + index[38:]
        case('adjacent-' + str(offset), seal(b'xy', altered, 2), 'block offset', role=2)
    case('short-hash', seal(b'xy', index[:-1], 2), 'key length', role=2)
    case('swapped-domain', seal(b'xy', index), 'block digest')
    case('uncovered', seal(b'xyz', index, 2), 'incomplete coverage', role=2)
    case('unterminated', seal(b'', b'\x80'), 'truncated directory')
    case('max-count', seal(b'', natural(MAX_I)), 'directory count')
    case('overflow', seal(b'', natural(MAX_I + 1)), 'varint overflow')
    case('long-zero', seal(b'', b'\x80\0'), 'nonminimal varint')
    for label, prefix, error in [
            ('hole', b'\x11', 'block offset'), ('overlap', b'\x0f', 'block offset'),
            ('high-offset', natural(MAX_I), 'block offset'), ('empty-block', b'\x10\0', 'block length'),
            ('huge-block', b'\x10' + natural(MAX_I), 'block length'),
            ('empty-key', b'\x10\1\0', 'key length'),
            ('huge-key', b'\x10\1' + natural(MAX_I), 'key length'),
            ('long-offset', b'\x90\0', 'nonminimal varint'),
            ('long-size', b'\x10\x81\0', 'nonminimal varint'),
            ('long-key', b'\x10\1\x81\0', 'nonminimal varint')]:
        case(label, seal(b'x', b'\1' + prefix + bytes(36)), error)
    case('changed-body', pair[:17] + b'X' + pair[18:], 'block digest', role=2)
    case('dir-before-body', pair[:-65] + bytes([pair[-65] ^ 1]) + pair[-64:], 'directory digest', role=2)
    case('structure-before-dir', pair[:19] + b'\x11' + pair[20:], 'block offset', role=2)
    return '\n'.join(map(str, requests)) + '\nend\n', expected


def closed_type_cases():
    """Literal postorder programs. The decoder must preserve shadowing and signed IDs."""
    def ident(tag, value):
        return struct.pack('<Bq', tag, value)

    start = b'TY\x01'
    nil, stop = bytes([41]), bytes([0])
    leaf = bytes([44, 0, 0, 4]) + b'Tree'
    bounds = bytes([10, 10, 11, 42, 41])
    app = ident(40, MIN_I) + ident(40, MAX_I) + bytes([45])
    result = ident(40, MAX_I) + leaf + bytes([44, 2, 1, 8]) + 'P\0δ😀'.encode()
    nested = bounds + app + result + bytes([43]) + ident(46, MAX_I) + ident(46, MIN_I)
    shadow = nil + ident(40, -7)*2 + ident(46, -7)*2
    golden = start + b'\x03' + nested + stop + bytes([44, 0, 0, 0]) + shadow + stop
    one = start + b'\x01'
    # 4,099 bytes straddle a decoder chunk. In the second case the field
    # ends after two of the four bytes, even though more input follows.
    large = one + bytes([44, 0, 0]) + b'\x83\x20' + b'Q'*4095
    invalid = [
        (b'XT\x01\0', 'type magic'),
        (b'TY\x02\0', 'type version'),
        (start + b'\x80\0', 'noncanonical binary varint'),
        (start + b'\x02' + nil + stop, 'type root count'),
        (golden + stop, 'binary section length/count mismatch'),
        (one + b'\xff\0', 'type tag'),
        (one + nil*2 + stop, 'type root'),
        (one + bytes([10, 0]), 'type root'),
        (one + bytes([41, 10, 11, 42, 0]), 'kind operands'),
        (one + bytes([41, 42, 0]), 'bottom kind'),
        (one + bytes([10, 41, 43, 0]), 'type operands'),
        (one + bytes([44, 1, 0, 1, 65, 0]), 'type arguments'),
        (one + bytes([44, 0, 1, 0]), 'binary unsigned quantity exceeds its limit'),
        (one + bytes([44, 0, 0, 0, 0]), 'type symbol bytes'),
        (one + bytes([44, 0, 0, 3, 65, 0]), 'truncated type symbol'),
        (one + bytes([44, 0, 0, 3, 237, 160, 128, 0]), 'noncanonical binary UTF-8 scalar'),
        (large + b'\xf0A\x98\x80\0', 'invalid binary UTF-8 continuation'),
        (large + b'QQ\xf0\x9f\x98\x80\0', 'truncated binary UTF-8 scalar'),
        (one + leaf + bytes([44, 1, 1, 4]) + b'Tree\0', 'duplicate type symbol'),
        (one + bytes([44, 128, 0, 0]), 'noncanonical binary varint'),
        (one + ident(40, -7) + nil + ident(46, -7) + stop, 'free type variable'),
        (start + b'\x02' + shadow + stop + ident(40, -7) + stop, 'free type variable'),
        (one + nil*16385 + bytes([43])*16384 + stop, 'type depth'),
    ]
    return golden, invalid


def declaration_cases():
    """DC v2, fixed slots D a Mk z C P m inst n Ω T w. No production encoder."""
    start = b'DC\2'
    kind = bytes([10, 10, 11])
    field = kind + bytes([20, 1, 20, 3, 1]) + b'z' + bytes([20, 1, 22, 2, 0, 20, 3, 23, 21, 24, 3, 0])
    source = b'\1\x1a\0\1D\1\1\1a\1\2\2Mk\1' + field
    params = bytes([1, 1, 10, 0])
    pred = bytes([100, 1, 101, 0xaa, 1, 2, 5])
    context = b'\1' + pred + b'\0'
    body = bytes([100, 1, 101, 100, 3, 104, 2, 0, 100, 1, 105, 103])
    method = bytes([10, 102, 101]) + body + pred + bytes([107, 1, 108, 3, 106, 1, 0])
    classes = b'\1\4\1C' + params + b'\1' + pred + b'\1P\0\1\6\1m' + method
    con = bytes([100, 1, 104, 1, 0, 0])
    instances = b'\1\7\4inst' + params + context + b'\4\1' + con + b'\2\6\x08\1n'
    layout = b'\1\x1b\0' + params + bytes([1, 2, 1, 22, 0, 0, 0])
    roles = [(180, 1, 0), (181, 1, 19), (182, 1, 23), (183, 1, 0, 1), (184, 1, 4, 2),
             (185, 1, 3), (186, 1, 8, 4), (187, 1, 1, 5), (188, 1, 6), (190, 1, 7), (191, 1, 0, 8)]
    fixities = b'\x0b\t\2\xce\xa9\6' + bytes(roles[0]) + b''.join(b'\t\6'+bytes(r) for r in roles[1:])
    synonyms = b'\1\n\1T' + params + con
    frontend = b'\1\0\2\x0b\1w\1\0\2\2\x08\6\1\4\6\x08\1\2\2\1\0\x0b'
    # C is symbol 4 with one parameter. Only the empty determinant is needed.
    prefix = start + source + classes + instances + layout + fixities + synonyms + frontend
    dependency = bytes([1, 4, 1, 0, 1, 0])
    # Two zero-parameter declarations sharing symbol 0. Nine empty lists follow.
    duplicate_class = start + b'\0\2\0\1C' + bytes(3 + 4 + 9)
    golden = prefix + dependency
    field_start = start + b'\1\x1a\0\1D\0\1\1\1C\1'
    role_start = start + bytes(4) + b'\1\0\1A\1\1x'
    alias = start + bytes(5) + b'\1\0\1A\0'
    invalid = [
        (b'TY\1', 'declaration magic'),
        (b'DC\1' + bytes(10), 'declaration version'),
        (start + b'\x80\0', 'noncanonical binary varint'),
        (start + b'\x02\0', 'declaration count'),
        # A name list can exceed the node ceiling. Its physical minimum
        # still applies, and anything past the edge ceiling fails earlier.
        (start + b'\x01\x1a\0\1D\x81\x80\x80\x02', 'declaration count'),
        (start + b'\x01\x1a\0\1D\x81\x80\x80\x08', 'binary unsigned quantity exceeds its limit'),
        (start + b'\1\x19', 'declaration data'),
        (start + b'\1\x1a\1', 'binary unsigned quantity exceeds its limit'),
        (start + b'\1\x1a\0\1D\1\1\1D', 'duplicate type symbol'),
        (start + b'\1\x1b\0\1D\1\0\x65\0', 'declaration kind'),
        (field_start + b'\0', 'declaration root'),
        (field_start + bytes([10, 0]), 'declaration field'),
        (field_start + bytes([10, 20, 0, 21]), 'declaration operands'),
        (field_start + bytes([20, 0, 22, 2]), 'declaration arity'),
        (field_start + bytes([20, 0, 20, 1, 0]), 'declaration root'),
        (alias + bytes([10, 0]), 'declaration type'),
        (alias + bytes([101, 102]), 'declaration bottom kind'),
        (alias + bytes([101, 107, 1]), 'declaration predicate'),
        (alias + bytes([107, 0]), 'declaration qualified body'),
        (alias + bytes([101])*16385 + bytes([103])*16384 + b'\0', 'declaration depth'),
        (role_start + bytes([189, 1]), 'declaration role'),
        (role_start + bytes([186, 1, 255, 127]), 'declaration primitive'),
        (role_start + bytes([187, 1, 2]), 'declaration boolean'),
        (role_start + bytes([180, 1, 30]), 'declaration fixity'),
        (prefix[:-2] + b'\2\x0b' + dependency, 'declaration boolean'),
        (duplicate_class, 'duplicate class declaration'),
        (prefix + bytes([1, 0, 1, 0, 1, 0]), 'functional dependency for undeclared class'),
        (prefix + bytes([1, 4, 0]), 'invalid functional dependency order'),
        (prefix + bytes([1, 4, 1, 0, 0]), 'invalid functional dependency indices'),
        (prefix + bytes([1, 4, 1, 0, 1, 1]), 'invalid functional dependency indices'),
        (prefix + bytes([1, 4, 1, 0, 2, 0, 0]), 'invalid functional dependency indices'),
        (prefix + bytes([1, 4, 2, 0, 1, 0, 0, 1, 0]), 'invalid functional dependency order'),
        (prefix + b'\2' + dependency[1:] * 2, 'invalid functional dependency class order'),
        (prefix + dependency[:-1] + b'\x80\0', 'noncanonical binary varint'),
        (golden + b'\0', 'binary section length/count mismatch'),
    ]
    return golden, invalid
