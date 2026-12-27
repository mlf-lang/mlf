"""Independent, bounded DC/TY/XT v1 reader for the C4 controls.

The only output shared with the frozen oracle is the semantic tuple vocabulary.
There is no compiler call, graph transcode, name interning across blocks or
guessing a wire version. The limits constrain these test fixtures only.
"""


class Invalid(ValueError):
    pass


def require(ok, reason):
    if not ok:
        raise Invalid(reason)


def node(tag, *xs):
    return ('node', tag, xs)


def seq(xs):
    return ('node', 1, tuple(xs))


def integer(i):
    return ('int', i)


def text(s):
    return ('text', s)


class Meter:
    fields = 'bytes symbols single pool nodes edges depth work package'.split()
    defaults = (268435456, 1048576, 16777216, 134217728, 4194304, 16777216,
                16384, 67108864, 268435456)

    def __init__(self, limits=None):
        self.cap = dict(zip(self.fields, self.defaults))
        if limits is not None:
            for k, n in limits.items():
                require(k in self.cap and type(n) is int and 0 <= n <= self.cap[k], 'invalid limits')
                self.cap[k] = n
        require(self.cap['bytes'] >= 80 and self.cap['depth'] >= 1 and
                self.cap['single'] <= self.cap['pool'] <= self.cap['bytes'], 'inconsistent limits')
        self.used = dict.fromkeys(self.fields, 0)

    def add(self, key, n):
        total = self.used[key] + n
        require(0 <= n and total <= self.cap[key], key)
        self.used[key] = total

    def peak(self, key, n):
        require(n <= self.cap[key], key)
        self.used[key] = max(n, self.used[key])

    def physical(self, n):
        self.add('bytes', n)
        self.add('package', n)

    def root(self):
        for k in ('nodes', 'edges', 'work'):
            require(self.used[k] < self.cap[k], k)
        self.add('package', 1)

    def visit(self):
        self.peak('depth', 1)
        for k in ('nodes', 'edges', 'work', 'package'):
            self.add(k, 1)

    def symbol(self, n, fresh, key=False):
        require(n > 0, 'empty name')
        self.peak('single', n)
        if fresh:
            self.add('symbols', 1)
            self.add('pool', n)
        if not key:
            self.add('edges', 1)
        self.add('work', n)
        self.add('package', n)


class Reader:
    def __init__(self, raw, meter, *, root=True):
        require(type(raw) is bytes, 'original bytes required')
        self.raw, self.pos, self.cost = raw, 0, meter
        self.symbols, self.ids = [], []
        self.seen, self.unique_ids = set(), set()
        self.nested = 0
        if root:
            self.cost.root()

    def take(self, n):
        i = self.pos
        require(0 <= n <= len(self.raw) - i, 'short block')
        self.pos += n
        return self.raw[i:self.pos]

    def finish(self, value):
        require(self.pos == len(self.raw), 'trailing bytes')
        return value

    def var(self, maximum=16777216):
        value = 0
        for shift in range(0, 35, 7):
            part = self.take(1)[0]
            value |= (part & 127) << shift
            if part < 128:
                require((shift == 0 or part != 0) and value <= maximum, 'word range or minimality')
                return value
        raise Invalid('word overflow')

    def word(self, maximum=16777216):
        self.cost.visit()
        return self.var(maximum)

    def fixed(self, signed=True):
        self.cost.visit()
        return int.from_bytes(self.take(8), 'little', signed=signed)

    def flag(self):
        return self.word(1)

    def symbol(self):
        i = self.var(len(self.symbols))
        if i == len(self.symbols):
            size = self.var(16777216)
            self.cost.symbol(size, True)
            raw = self.take(size)
            try:
                name = raw.decode('utf-8', errors='strict')
            except UnicodeError as exc:
                raise Invalid('invalid symbol UTF-8') from exc
            require(name not in self.seen, 'duplicate symbol')
            self.seen.add(name)
            self.symbols.append((name, size))
            return name
        name, size = self.symbols[i]
        self.cost.symbol(size, False)
        return name

    def name(self):
        return text(self.symbol())

    def hint(self):
        return self.name() if self.flag() else text('')

    def local(self):
        i = self.word(len(self.ids))
        if i == len(self.ids):
            key = self.fixed()
            require(key not in self.unique_ids, 'duplicate term identity')
            self.unique_ids.add(key)
            self.ids.append(key)
        return node(31, integer(self.ids[i]), self.hint())

    def tyvar(self):
        return node(30, integer(self.fixed()))

    def optional(self, decode):
        return node(5, decode()) if self.flag() else node(4)

    def many(self, decode):
        n = self.word()
        require(n <= len(self.raw) - self.pos, 'list arity')
        return tuple(decode() for _ in range(n))

    def header(self, magic):
        for byte in magic:
            require(self.word() == byte, 'payload kind or version')

    def section(self, read):
        size = self.word(268435456)
        require(size > 0, 'empty section')
        inner = type(self)(self.take(size), self.cost)
        return inner.finish(read(inner))

    def pattern(self):
        tag = self.word()
        one = lambda: self.optional(self.local)
        if tag == 90:
            return node(90, self.name(), seq(self.many(one)))
        require(tag == 91, 'pattern')
        return node(91, one())

    def declaration(self):
        tag = self.word()
        require(tag in (26, 27), 'declaration')
        name = self.name()
        parameter = self.name if tag == 26 else lambda: node(2, self.name(), self.program('K'))
        args = self.many(parameter)
        constructors = self.many(lambda: node(25, self.name(), seq(self.many(lambda: self.program('F')))))
        return node(tag, name, seq(args), seq(constructors))

    def program(self, root, scheme=False):
        # Postorder reductions. A forged count cannot preallocate operands.
        stack = []
        xt = root == 'X'
        if xt:
            self.header(b'XT\x01')
        if scheme:
            require(self.take(4) == b'TY\x01\x01', 'one closed scheme')
        while True:
            tag = self.take(1)[0] if scheme else self.word()
            if tag == 0:
                require(len(stack) == 1 and stack[0][0] == root, 'typed root')
                _, h, value = stack[0]
                self.nested = max(self.nested, h)
                if scheme:
                    closed_scheme(value)
                return value
            if scheme:
                self.cost.visit()
            height = 0

            def pop(kind):
                nonlocal height
                require(stack and stack[-1][0] == kind, 'typed operand')
                _, level, value = stack.pop()
                height = max(height, level)
                return value

            def args(kinds):
                return tuple(reversed([pop(k) for k in reversed(kinds)]))

            def rows(kind):
                n = self.var(4194304) if scheme else self.word()
                require(n <= len(stack), 'typed arity')
                return seq(reversed([pop(kind) for _ in range(n)]))

            def variable():
                if scheme:
                    return node(30, integer(int.from_bytes(self.take(8), 'little', signed=True)))
                return self.tyvar()

            if tag in (10, 11):
                family, v = 'K', node(tag, *args('KK' if tag == 11 else ''))
            elif (xt or scheme) and 40 <= tag <= 46:
                family = 'Y'
                if tag == 40:
                    v = node(tag, variable())
                elif tag == 44:
                    children = rows('Y')
                    v = node(tag, self.name(), children)
                elif tag == 46:
                    v = node(tag, variable(), *args('YY'))
                else:
                    v = node(tag, *args({41: '', 42: 'K', 43: 'YY', 45: 'YY'}[tag]))
            elif not (xt or scheme):
                # Source declarations have their own operand families.
                if tag in (20, 21, 22, 23, 24):
                    family = 'F'
                    if tag == 22:
                        fields = rows('F')
                        v = node(tag, self.name(), fields)
                    elif tag in (20, 24):
                        v = node(tag, self.name(), *args('KF' if tag == 24 else ''))
                    else:
                        v = node(tag, *args('FF'))
                elif tag in (100, 101, 102, 103, 105):
                    family = 'S'
                    v = node(tag, self.name()) if tag == 100 else node(tag, *args(
                        {101: '', 102: 'K', 103: 'SS', 105: 'SS'}[tag]))
                elif tag in (104, 170):
                    family = 'S' if tag == 104 else 'P'
                    children = rows('S')
                    v = node(tag, self.name(), children)
                elif tag in (106, 108):
                    family, v = 'S', node(tag, self.name(), *args('SS'))
                elif tag == 107:
                    family, v = 'S', node(tag, rows('P'), pop('S'))
                else:
                    raise Invalid('declaration opcode')
            elif not xt:
                raise Invalid('scheme opcode')
            elif 50 <= tag <= 58:
                family = 'E'
                ids = (self.tyvar(),) if tag in (52, 54, 56, 57) else ()
                v = node(tag, *ids, *args({51: 'Y', 53: 'E', 54: 'E', 57: 'K', 58: 'EE'}.get(tag, '')))
            elif tag in (70, 71, 72, 73, 74, 75):
                family = 'X'
                prefix = ((self.local(),) if tag in (70, 71, 75) else
                          (self.tyvar(),) if tag == 73 else ())
                v = node(tag, *prefix, *args({70: '', 71: 'YX', 72: 'XX', 73: 'YX', 74: 'XE', 75: 'XX'}[tag]))
            elif tag == 76:
                family, v = 'X', node(tag, rows('B'), pop('X'))
            elif 77 <= tag <= 80:
                field = {77: lambda: integer(self.fixed()), 78: lambda: ('bits', self.fixed(False)),
                         79: lambda: node(6 + self.flag()), 80: self.hint}[tag]()
                family, v = 'X', node(tag, field)
            elif tag in (81, 82):
                types = rows('Y')
                # Neither own terms nor linked terms may inherit the dependency ABI.
                identity = node(32, integer(self.word(131))) if tag == 81 else self.name()
                family, v = 'X', node(tag, identity, types)
            elif tag == 83:
                alts = rows('A')
                family, v = 'X', node(tag, *args('XY'), alts)
            elif tag == 84:
                self.nested = 0
                declarations = self.many(self.declaration)
                height = max(1, self.nested)
                family, v = 'X', node(tag, seq(declarations), pop('X'))
            elif tag == 92:
                family, v = 'A', node(tag, self.pattern(), pop('X'))
            elif tag == 94:
                ps = self.many(lambda: node(3, self.local(), self.tyvar(), self.optional(self.tyvar)))
                family, v = 'X', node(tag, seq(ps), self.local())
            elif tag == 95:
                rs = rows('R')
                family, v = 'X', node(tag, self.local(), rs)
            elif tag == 96:
                family, v = 'B', node(3, self.local(), *args('YX'))
            elif tag == 97:
                family, v = 'R', node(3, self.hint(), node(6 + self.flag()), pop('X'))
            else:
                raise Invalid('term opcode')
            self.cost.peak('depth', height + 1)
            stack.append((family, height + 1, v))


def closed_scheme(ty):
    # A forall variable scopes over its body only. Avoid recursive Python walks.
    bindings, todo = {}, [('visit', ty)]
    while todo:
        action, v = todo.pop()
        if action == 'enter':
            bindings[v] = bindings.get(v, 0) + 1
        elif action == 'leave':
            bindings[v] -= 1
        elif v[1] == 40:
            require(bindings.get(v[2][0], 0), 'free scheme variable')
        elif v[1] == 46:
            i, bound, body = v[2]
            todo.extend([('leave', i), ('visit', body), ('enter', i), ('visit', bound)])
        elif v[1] == 44:
            todo.extend(('visit', x) for x in v[2][1][2])
        elif v[1] in (43, 45):
            todo.extend(('visit', x) for x in v[2])


def linked(raw, limits=None):
    cost = Meter(limits)
    require(type(raw) is bytes, 'typed original bytes')
    cost.physical(len(raw))
    reader = Reader(raw, cost)
    return reader.finish(reader.program('X'))
