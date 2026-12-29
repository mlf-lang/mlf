"""Independent controls for the standalone v1 pair, never link authority.

A full, independently authored expectation is mandatory. The comparison checks
manifest variables against it even if all supplied digests agree. Physical
identity is checked separately. No import of a production decoder, dependence
on build caches, or inference of an owner graph from an untrusted file.
"""
import hashlib
import re
import struct

from c4_typed import Reader, Meter, require


def digest(raw):
    return hashlib.sha256(raw).hexdigest()


def blocks(raw, kind, cost):
    require(type(raw) is bytes and len(raw) >= 80, 'short envelope')
    cost.physical(len(raw))
    header, locator = raw[:16], raw[-64:-32]
    magic = {1: b'MLFCOB\r\n', 2: b'MLFCIB\r\n'}[kind]
    stamp = struct.pack('<II', 1, kind)
    require(header == magic + stamp and locator[:16] == b'MLFEND\r\n' + stamp, 'file role')
    start, size = struct.unpack('<QQ', locator[16:])
    require(16 <= start and start + size == len(raw) - 64, 'directory span')
    directory = raw[start:-64]
    h = hashlib.sha256(b'MLF.DIR.1\n' + header + locator)
    h.update(directory)
    require(h.digest() == raw[-32:], 'directory digest')
    cursor = Reader(directory, cost, root=False)
    count = cursor.var(1048576)
    require(0 < count <= (size - cursor.pos) // 43, 'manifest count')
    pos, rows = 16, []
    for i in range(count):
        offset, n = cursor.var(len(raw)), cursor.var(len(raw))
        require(pos == offset and 0 < n <= start - pos, 'block span')
        require(cursor.var(8) == 8 and cursor.take(8) == f'{i:08d}'.encode(), 'block index')
        cost.visit()
        cost.symbol(8, True, key=True)
        row = raw[pos:pos+n]
        h = hashlib.sha256(b'MLF.BLOCK.1\n' + header)
        h.update(row)
        require(h.digest() == cursor.take(32), 'block digest')
        rows.append(row)
        pos += n
    require(pos == start, 'unclaimed payload')
    return cursor.finish(rows)


class Payload(Reader):
    # Extended primitives are allowed only in the separately selected
    # prerequisite interface, never in a part, scheme or linked XT.
    extensions = {}

    def entity(self):
        owner, name, role = self.symbol(), self.symbol(), self.word()
        code = None
        if role in (183, 184, 191):
            extra = self.symbol()
        elif role == 186:
            code = extra = self.word(157 if self.extensions else 131)
        elif role == 187:
            extra = self.flag()
        else:
            require(role in (180, 181, 182, 185, 188, 190), 'entity role')
            extra = None
        identity = owner, name
        if code in self.extensions:
            require(self.extensions[code] == identity, 'extended primitive identity')
        if identity in self.extensions.values():
            require(self.extensions.get(code) == identity, 'rebound extended primitive')
        return owner, name, role, extra

    def dc(self):
        self.header(b'DC\x02')
        names = lambda: self.many(self.symbol)
        triple = lambda: (self.symbol(), self.symbol(), self.symbol())
        params = lambda: self.many(lambda: (self.symbol(), self.program('K')))
        predicates = lambda: self.many(lambda: self.program('P'))
        typ = lambda: self.program('S')
        methods = lambda: self.many(lambda: (self.symbol(), typ()))
        ds = self.many(self.declaration)
        classes = self.many(lambda: (self.symbol(), params(), predicates(), methods()))
        instances = self.many(lambda: (self.symbol(), params(), predicates(), self.symbol(),
                                       self.many(typ), names()))
        layouts = self.many(self.declaration)
        meta = (self.many(lambda: (self.entity(), self.word(29))),
                self.many(lambda: (self.symbol(), params(), typ())),
                self.many(triple), self.many(lambda: (self.symbol(), self.symbol(), names())),
                self.many(triple), self.many(lambda: (self.symbol(), self.many(self.flag), self.symbol())),
                self.many(lambda: (self.symbol(), self.many(lambda: (self.many(self.word), self.many(self.word))))))
        return ds, classes, instances, layouts, meta

    def owner(self):
        return self.symbol(), self.symbol()

    def key(self):
        return self.symbol(), self.entity()

    def support(self):
        tag = self.word(4)
        if tag == 4:
            return tag, self.owner(), self.symbol()
        if tag == 3:
            return tag, self.key(), self.word()
        return tag, self.key()

    def link(self):
        return ('grant', self.support()) if self.flag() else ('exposed', self.key())

    def port(self):
        return ('grant', self.support()) if self.flag() else ('alias', self.symbol(), self.key())

    def binding(self):
        return self.section(lambda r: r.program('Y', scheme=True)), self.flag()

    def contract(self):
        return self.binding() if self.flag() else None

    def member(self):
        if not self.flag():
            return 'shared', self.link(), self.contract()
        if self.flag():
            return 'entry', self.binding()
        return 'private', self.word(), self.symbol(), self.binding()

    def body(self, owner):
        ref = lambda: self.link() if self.flag() else ('local', owner, self.word())
        binder = lambda: (self.fixed(), self.hint())
        ordinal = self.word()
        root = ('entry', self.owner()) if self.flag() else ref()
        params = self.many(lambda: (binder(), ref()))
        term = self.section(lambda r: r.program('X'))
        uses = self.many(binder)
        return ordinal, root, params, term, uses

    def part(self):
        owner = self.owner()
        return (owner, self.many(self.member), self.section(Payload.dc),
                self.many(lambda: self.body(owner)))

    def surface(self):
        owner = self.owner()
        exports = self.many(lambda: (self.port(), self.contract()))
        seen = set()
        for port, _ in exports:
            if port[0] == 'alias':
                identity = port[2][1][:2]
                if identity in self.extensions.values():
                    require(identity not in seen, 'duplicate extended primitive in container')
                    seen.add(identity)
        return owner, exports, self.section(Payload.dc)

    def pin(self):
        value = self.symbol()
        require(re.fullmatch('[0-9a-f]{64}', value), 'pin spelling')
        return value

    def logical(self):
        pkg = self.symbol()
        deps = self.many(lambda: (self.symbol(), self.pin()))
        require(len({pkg, *(d[0] for d in deps)}) == len(deps) + 1, 'dependency domain')
        return pkg, deps, self.many(self.pin)

    def interface(self):
        logical = self.logical()
        paths = self.many(lambda: (self.symbol(), self.pin()))
        require(len(paths) == len(logical[1]), 'dependency locations')
        return logical, paths, self.pin()

    def manifest(self):
        def group():
            if self.flag():
                ids = self.many(self.word)
                require(ids and all(x < y for x, y in zip(ids, ids[1:])), 'recursive group')
                return 'recursive', ids
            return 'single', (self.word(),)
        return self.logical(), self.many(group)


def decode(raw, kind, cost, codec=Payload):
    def read(block, field):
        cursor = codec(block, cost)
        require(cursor.word() == 1, 'manifest payload version')
        return cursor.finish(field(cursor))

    first, *rest = blocks(raw, kind, cost)
    if kind == 1:
        return read(first, codec.manifest), tuple(read(row, codec.part) for row in rest)
    head = read(first, codec.interface)
    pkg, _, fingerprints = head[0]
    require(fingerprints == tuple(map(digest, rest)), 'ordered surface digests')
    views = tuple(read(row, codec.surface) for row in rest)
    owners = [view[0] for view in views]
    require(len(owners) == len(set(owners)) and all(o[0] == pkg for o in owners), 'surface owners')
    return head, views


def compare_dependency(raw, *, expected, limits=None):
    from open_file_comparison import CURRENT_DEPENDENCY_PRIMITIVES

    class Prerequisite(Payload):
        extensions = CURRENT_DEPENDENCY_PRIMITIVES

    cost = Meter(limits)
    view = decode(raw, 2, cost, Prerequisite)
    require(type(expected) is bytes and raw == expected, 'independent prerequisite bytes')
    return view, cost.used


def structural(pair, limits=None):
    ci, co = pair
    cost = Meter(limits)
    (logical, paths, pin), views = decode(ci, 2, cost)
    require(type(co) is bytes and len(co) <= cost.cap['bytes'] - len(ci), 'object size')
    require(len(co) <= cost.cap['package'] - cost.used['package'], 'object work')
    require(digest(co) == pin, 'object pin')
    (logical2, groups), parts = decode(co, 1, cost)
    require(logical == logical2, 'logical manifest')
    require(tuple(v[0] for v in views) == tuple(p[0] for p in parts), 'ordered part owners')
    ids = [b[0] for part in parts for b in part[3]]
    schedule = [i for _, group in groups for i in group]
    require(sorted(ids) == sorted(schedule) == list(range(len(ids))), 'body and group coverage')
    return (logical, paths, views, parts, groups), cost.used


def identical(left, right):
    # A depth-16384 type must never consume Python recursion depth here.
    todo = [(left, right)]
    while todo:
        x, y = todo.pop()
        if type(x) is not type(y):
            return False
        if isinstance(x, tuple):
            if len(x) != len(y):
                return False
            todo.extend(zip(x, y))
        elif x != y:
            return False
    return True


def compare_pair(pair, *, expected, limits=None):
    # Compare the complete externally specified inventory, including hidden
    # definitions, targets, exact occurrences and SCC order. Never accept a
    # digest comparison or a lossy normalized rendering as a substitute.
    observed, used = structural(pair, limits)
    reference, _ = structural(expected, limits)
    for field, left, right in zip(('manifest', 'locations', 'surfaces', 'parts', 'groups'),
                                  observed, reference):
        require(identical(left, right), 'external ' + field)
    require(tuple(pair) == tuple(expected), 'physical bytes')
    return observed, used
