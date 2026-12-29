#!/usr/bin/env python3
"""Independent versioned open-pair inspection and explicit companion controls.

The independent wire and typed primitives validate complete raw syntax and
reference identities, not proof evidence. Actual public readers plus
retained Open.audit results and their complete rebuilt bytes supply the
separate production-checker evidence.
"""
import hashlib
from dataclasses import dataclass
from artifact_binary_reference import Invalid, Limits, read_document, tree_document, repair_crc
from artifact_binary_typed import (value_node as fields, list_values as items,
    text, validate_type, builtin_datatypes, pack, unpack)


class OpenPairError(ValueError):
    pass


def require(condition, message):
    if not condition:
        raise OpenPairError(message)


def node(tag, *children):
    return ('node', tag, tuple(children))

def string(value):
    return ('text', value)

def sequence(values):
    return node(1, *values)

def compact_name(value):
    """Independent c1 identifier component: ASCII alphanumerics and z escapes."""
    return ''.join(char if char.isascii() and char.isalnum() and char != 'z'
                   else 'zz' if char == 'z' else 'z' + format(ord(char), 'x') + 'z'
                   for char in value)


def compact_group_owner(crate, members):
    prefix = compact_name(crate) + '_'
    def member(name):
        for tag, start in [('value', 'module_c1_' + prefix), ('type', 'Module_c1_' + prefix)]:
            if name.startswith(start):
                return pack([tag, name[len(start):]])
        return pack(['raw', name])
    return pack(['MLF-OPEN-GROUP-3', crate, pack([member(n) for n in sorted(members)])])

def current_group_matches(crate, opened, members):
    return (bool(members) and len(set(members)) == len(members) and
            opened == compact_group_owner(crate, members))


def companion_group_matches(crate, closed, opened, members):
    if not current_group_matches(crate, opened, members):
        return False
    encoded = lambda value: ''.join(str(ord(char)) + '_' for char in value)
    return closed == 'Query_' + encoded(crate) + 'z_' + encoded(min(members))

def fingerprint(value):
    return hashlib.sha256(tree_document([value], 6)).hexdigest()

def decoded(raw, schema, family=None):
    require(isinstance(raw, bytes), 'comparison input must be original bytes')
    doc = read_document(raw, schema)
    require(len(doc.roots) == 1, 'exactly one root')
    if family:
        validate_type(doc, doc.roots[0], family)
    values = doc.values()
    require(tree_document(values, schema) == raw, 'canonical whole binary bytes')
    return values[0]

OPEN_ROOT_WORK = 64 * 1024**2
OPEN_PACKAGE_WORK = 256 * 1024**2
OPEN_FORMATS = {8: 'MLF-OPEN-CRATE-2/checker-1',
                9: 'MLF-OPEN-CRATE-3/checker-1', 10: 'MLF-OPEN-CRATE-4/checker-1',
                11: 'MLF-OPEN-CRATE-5/checker-1'}


def _pattern_fields(value, tag):
    require(value[:2] == ('node', tag), 'application pattern constructor')
    return value[2]


def _pattern_integer(value):
    require(value[0] == 'int', 'application pattern integer')
    return value[1]


@dataclass
class ApplicationPattern:
    entries: list
    runs: list
    root: int
    depth: int
    work: int


@dataclass(frozen=True)
class ApplicationRepeat:
    left: int
    right: int
    count: int


def _read_application_pattern(children, allow_ground=False, allow_spines=False):
    require(len(children) == 3, 'application pattern header')
    table = _pattern_fields(children[0], 1)
    root = _pattern_integer(children[2])
    require(1 < len(table) <= 512 and root == len(table) - 1, 'application pattern root')
    require(table[0] == ('node', 87, ()), 'application pattern first literal slot')
    shapes, geometry = [None], [(2, 2, 1)]
    keys = set()
    for index, entry in enumerate(table[1:], 1):
        require(entry[0] == 'node', 'application pattern entry')
        if entry[1] == 88:
            refs = _pattern_fields(entry, 88)
            require(len(refs) == 2 or (allow_spines and len(refs) == 3), 'application pattern arity')
            left, right = map(_pattern_integer, refs[:2])
            require(0 <= left < index and 0 <= right < index, 'application pattern forward reference')
            ld, lw, ln = geometry[left]
            rd, rw, rn = geometry[right]
            if len(refs) == 3:
                count = _pattern_integer(refs[2])
                require(2 <= count <= Limits().depth - max(ld, rd), 'application pattern repetition depth')
                value = ApplicationRepeat(left, right, count)
            else:
                count = 1
                value = (left, right)
            metrics = count + max(ld, rd), count * (1 + lw) + rw, count * ln + rn
        elif allow_spines and entry[1] == 82:
            args = _pattern_fields(entry, 82)
            require(len(args) == 2 and args[0][0] == 'text' and args[1] == ('node', 1, ()),
                    'application pattern constructor arguments')
            metrics = 2, 3 + len(args[0][1].encode('utf-8')), 0
            value = entry
        elif entry[1] == 85:
            require(allow_ground, 'application pattern atom version')
            args = _pattern_fields(entry, 85)
            require(len(args) == 3 and [arg[0] for arg in args] == ['int', 'text', 'text'],
                    'application pattern ground variable fields')
            identity, hint, constructor = args
            variable = node(70, node(31, identity, hint))
            evidence = node(58, node(53, node(51, node(44, constructor, sequence(())))), node(55))
            value = node(74, variable, evidence)
            metrics = 6, 12 + len(hint[1].encode('utf-8')) + len(constructor[1].encode('utf-8')), 0
        elif entry[1] == 70:
            args = _pattern_fields(entry, 70)
            require(len(args) == 1, 'application pattern variable arity')
            name = _pattern_fields(args[0], 31)
            require(len(name) == 2 and name[0][0] == 'int' and name[1][0] == 'text',
                    'application pattern variable identity and hint')
            metrics = 3, 4 + len(name[1][1].encode('utf-8')), 0
            value = entry
        else:
            args = _pattern_fields(entry, 81)
            require(len(args) == 2 and args[1] == ('node', 1, ()), 'application pattern primitive arity')
            code = _pattern_fields(args[0], 32)
            require(len(code) == 1 and code[0][0] == 'int', 'application pattern primitive code')
            metrics = 3, 4, 0
            value = entry
        depth, work, slots = metrics
        require(depth <= (Limits().depth if allow_spines else 130) and work <= 4194304 and slots <= 1048576, 'application pattern resource bound')
        require(value not in keys, 'duplicate application pattern entry')
        keys.add(value)
        shapes.append(value)
        geometry.append(metrics)

    seen = {0}

    def visit(index):
        if index in seen:
            return
        entry = shapes[index]
        if isinstance(entry, ApplicationRepeat):
            visit(entry.left)
            visit(entry.right)
        elif len(entry) == 2:
            visit(entry[0])
            visit(entry[1])
        require(index == len(seen), 'application pattern first-use order')
        seen.add(index)

    visit(root)
    require(len(seen) == len(table), 'unused application pattern entry')
    depth, work, slots = geometry[root]
    require(slots >= 8, 'application pattern minimum literal count')
    runs, remaining = [], slots
    for item in _pattern_fields(children[1], 1):
        if item[0] == 'int':
            count, start, step = 1, item[1], 0
        else:
            parts = _pattern_fields(item, 89)
            require(len(parts) == 3, 'application pattern arithmetic run arity')
            start, step, count = map(_pattern_integer, parts)
            require(count >= 3, 'application pattern minimum arithmetic run')
        require(count <= remaining, 'application pattern extra literals')
        runs.append((count, start, step))
        remaining -= count
    require(remaining == 0, 'application pattern missing literals')
    return ApplicationPattern(shapes, runs, root, depth, work)


def _restore_application_pattern(pattern):
    def integers():
        for count, start, step in pattern.runs:
            for index in range(count):
                yield (start + index * step + 2**63) % 2**64 - 2**63

    literals = integers()

    def walk(index):
        entry = pattern.entries[index]
        if entry is None:
            return ('node', 77, (('int', next(literals)),))
        if isinstance(entry, ApplicationRepeat):
            heads = [walk(entry.left) for _ in range(entry.count)]
            tail = walk(entry.right)
            for head in reversed(heads):
                tail = ('node', 72, (head, tail))
            return tail
        if len(entry) == 2:
            return ('node', 72, (walk(entry[0]), walk(entry[1])))
        return entry

    value = walk(pattern.root)
    require(next(literals, None) is None, 'application pattern unused literal')
    return value


def expand_application_document(document, aggregate, allow_ground=False, allow_spines=False):
    """Check aggregate expanded work before allocating reconstructed terms."""
    limits = Limits()
    geometry, patterns, wire = [], {}, []
    budget = min(limits.nodes - len(document.nodes), (limits.edges - document.edges) // 2,
                 (limits.bytes - document.raw_size) // 32)
    for index, n in enumerate(document.nodes):
        if n.kind == 3:
            tag, refs = n.data
            raw = ('node', tag, tuple(wire[i] for i in refs))
            if tag == 86:
                template = _read_application_pattern(raw[2], allow_ground, allow_spines)
                patterns[index] = template
                depth, work = template.depth, template.work
                budget -= work
                require(budget >= 0, 'application pattern allocation budget')
            else:
                depth = 1 + max((geometry[i][0] for i in refs), default=0)
                work = 1 + sum(geometry[i][1] for i in refs)
        elif n.kind == 2:
            raw = ('text', document.symbols[n.data])
            depth, work = 1, 1 + document.symbol_sizes[n.data]
        else:
            raw = ('int' if n.kind == 0 else 'bits', n.data)
            depth, work = 1, 1
        require(depth <= limits.depth and work <= limits.work, 'expanded application node geometry')
        geometry.append((depth, work))
        wire.append(raw)
    total = sum(geometry[i][1] for i in document.roots)
    require(total <= aggregate, 'expanded application package work')
    values = []
    for index, n in enumerate(document.nodes):
        if index in patterns:
            value = _restore_application_pattern(patterns[index])
        elif n.kind == 3:
            tag, refs = n.data
            value = ('node', tag, tuple(values[i] for i in refs))
        else:
            value = wire[index]
        values.append(value)
    return tuple(values[i] for i in document.roots), total


def checked_open_document(raw):
    """Read the public roots and charge both wire and reconstructed work."""
    require(isinstance(raw, bytes) and len(raw) >= 20, 'complete open binary header')
    schema = int.from_bytes(raw[16:20], 'little')
    require(schema in OPEN_FORMATS, 'unsupported open schema')
    document = read_document(raw, schema, Limits(work=OPEN_PACKAGE_WORK))
    require(all(work <= OPEN_ROOT_WORK for work in document.expanded_work),
            'open per-root expanded work cap')
    values = document.values()
    require(tree_document(values, schema) == raw, 'canonical whole open binary bytes')
    logical_work = 0
    if schema in (9, 10, 11):
        physical_work = sum(document.expanded_work[i] for i in document.roots)
        values, logical_work = expand_application_document(
            document, OPEN_PACKAGE_WORK - physical_work, allow_ground=schema >= 10, allow_spines=schema == 11)
    require(bool(values), 'open header root required')
    header = fields(values[0], 432, 6)
    require(header[5][0] == 'int' and header[5][1] == len(values) - 1,
            'open fragment count mismatch')
    for fragment in values[1:]:
        fields(fragment, 401, 7)
    opened = (*header[:5], sequence(values[1:]))
    return schema, document, opened, logical_work


def open_document(raw):
    return checked_open_document(raw)[:3]


def open_bytes(schema, opened, header_tag=None):
    """Fixture writer preserves the selected framing, including mutation cases."""
    require(schema in OPEN_FORMATS, 'unsupported fixture open schema')
    fragments = items(opened[5])
    header = node(432 if header_tag is None else header_tag,
                  *opened[:5], ('int', len(fragments)))
    return tree_document([header, *fragments], schema)


def syntax_equal(left, right):
    """Complete DAG syntax equality, without recursion or hash-only evidence."""
    pending, seen = [(left, right)], set()
    while pending:
        a, b = pending.pop()
        if type(a) is not type(b):
            return False
        if isinstance(a, tuple):
            key = id(a), id(b)
            if key in seen:
                continue
            seen.add(key)
            if len(a) != len(b):
                return False
            pending.extend(zip(a, b))
        elif a != b:
            return False
    return True


def compare_retained_audit(original, audited, dependency_interfaces):
    before = inspect_pair(original, dependency_interfaces)
    after = inspect_pair(audited, dependency_interfaces)
    require(after['schema'] in (8, 9, 10, 11), 'retained audit writer must emit a current open schema')
    left = fields(before['interface'], 242, 14)
    right = fields(after['interface'], 242, 14)
    require(all(syntax_equal(left[i], right[i]) for i in range(14) if i != 11),
            'retained audit changed complete interface semantics')
    # Re-selecting a current storage scheme can change only the family
    # marker and paired SHA. All ordered finals and reference hashes agree.
    require(syntax_equal(before['opened'][1:], after['opened'][1:]),
            'retained audit changed complete fragment semantics')
    exact = tuple(audited) == tuple(original)
    if before['schema'] == after['schema']:
        require(exact, 'retained same-schema audit rebuild changed original pair bytes')
    return {'retained_audit_rebuild_exact': exact,
            'retained_audit_semantics_exact': True,
            'retained_audit_schema_transition': [before['schema'], after['schema']]}


def keyed(values, label):
    result = {}
    for key, value in values:
        require(key not in result, 'duplicate ' + label + ': ' + key)
        result[key] = value
    return result

def name(value):
    identity, hint = fields(value, 31, 2)
    require(identity[0] == 'int', 'XName identity')
    return identity[1], text(hint)

def variable(value):
    identity, = fields(value, 30, 1)
    require(identity[0] == 'int', 'XTyVar identity')
    return identity[1]

def type_alpha(a, b, left=None, right=None, depth=0):
    """Only external parameter schemes use this binder-aware comparison."""
    left = {} if left is None else left
    right = {} if right is None else right
    require(a[0] == b[0] == 'node', 'external type syntax')
    if a[1] != b[1]:
        return False
    xs, ys = fields(a), fields(b)
    if len(xs) != len(ys):
        return False
    tag = a[1]
    if tag == 40:
        x, y = variable(xs[0]), variable(ys[0])
        return ((x in left) == (y in right) and
                (left[x] == right[y] if x in left else x == y))
    if tag == 46:
        x, y = variable(xs[0]), variable(ys[0])
        return (type_alpha(xs[1], ys[1], left, right, depth) and
                type_alpha(xs[2], ys[2], {**left, x: depth},
                           {**right, y: depth}, depth + 1))
    if tag in (43, 45):
        return all(type_alpha(x, y, left, right, depth) for x, y in zip(xs, ys))
    if tag == 44:
        ax, bx = items(xs[1]), items(ys[1])
        return xs[0] == ys[0] and len(ax) == len(bx) and all(
            type_alpha(x, y, left, right, depth) for x, y in zip(ax, bx))
    require(tag in (41, 42), 'unknown external type constructor')
    return a == b

def same_declaration(a, b):
    if a == b:
        return False
    require({a[1], b[1]} == {26, 27}, 'datatype structure changed')
    simple, explicit = (a, b) if a[1] == 26 else (b, a)
    sn, sp, sc = fields(simple, 26, 3)
    en, ep, ec = fields(explicit, 27, 3)
    pairs = [fields(p, 2, 2) for p in items(ep)]
    require(sn == en and sc == ec, 'datatype name/constructor/field changed')
    require(tuple(p[0] for p in pairs) == items(sp), 'datatype parameter spelling/order changed')
    require(all(p[1] == node(10) for p in pairs), 'non-Star datatype kind changed')
    return True

def declaration_hash_value(value):
    """The declared reference-hash format, NEVER a content equality transform."""
    key, parameters, constructors = fields(value, arity=3)
    require(value[1] in (26, 27), 'datatype reference syntax')
    binders = ([(text(p), node(10)) for p in items(parameters)] if value[1] == 26
               else [(text(p), k) for p, k in (fields(x, 2, 2) for x in items(parameters))])
    scope = {p: 'type:' + str(i) for i, (p, _) in enumerate(binders)}
    def field(v, env, depth):
        xs = fields(v)
        if v[1] == 20:
            return node(20, string(env.get(text(xs[0]), text(xs[0]))))
        if v[1] in (21, 23):
            a, b = (field(x, env, depth) for x in xs)
            if v[1] == 23 and a[1] == 22:
                return node(22, a[2][0], sequence([*items(a[2][1]), b]))
            return node(v[1], a, b)
        if v[1] == 22:
            return node(22, xs[0], sequence(field(x, env, depth) for x in items(xs[1])))
        require(v[1] == 24, 'unknown datatype field')
        fresh = 'type:' + str(depth)
        return node(24, string(fresh), xs[1],
                    field(xs[2], {**env, text(xs[0]): fresh}, depth + 1))
    return node(27, key,
        sequence(node(2, string('type:' + str(i)), k) for i, (_, k) in enumerate(binders)),
        sequence(node(25, fields(c, 25, 2)[0],
            sequence(field(x, scope, len(binders)) for x in items(fields(c, 25, 2)[1])))
            for c in items(constructors)))

def interface_association(iface):
    fs = list(fields(iface, 242, 14))
    fs[1] = sequence(node(3, fields(d, 3, 3)[0], string(''), fields(d, 3, 3)[2])
                     for d in items(fs[1]))
    fs[11] = string('open-object')
    return fingerprint(node(242, *fs))

def dependency_association(iface):
    """Project only the imported binding/protection rows used by the current writer.

    The owning root and the exact compiler-owned Prelude commit to every row.
    An ordinary dependency exports local values, methods, record selectors and
    front-end wrappers. Re-exports do not turn foreign values into local ones.
    """
    fs = list(fields(iface, 242, 14))
    crate = text(fs[0])
    if crate == 'mlf:builtin-shared-haskell-v1:16' or not (items(fs[9]) or items(fs[12])):
        return interface_association(iface)

    owners = {text(owner) for owner in items(fs[2])} | {'Prelude', 'MLF.Primitive'}

    def decimal(value):
        return ''.join(str(ord(c)) + '_' for c in value)

    prefix = 'module_c1_' + compact_name(crate) + '_'
    exported = set()
    roles = {180: 'value', 184: 'method', 191: 'field-selector'}
    for module in items(fs[3]):
        _, entities = fields(module, 2, 2)
        for entity in items(entities):
            owner, spelling, role = fields(entity, 189, 3)
            owner, spelling = text(owner), text(spelling)
            kind = roles.get(role[1])
            if not kind or owner not in owners:
                continue
            if owner == 'Prelude':
                exported.add('module_' + decimal(owner) + 'z_' + decimal(spelling))
            elif owner == 'MLF.Primitive' and kind == 'value' and spelling == 'callStack':
                exported.add('mlfCallStack')
            else:
                parent = '' if kind == 'value' else text(fields(role, arity=1)[0])
                exported.add(prefix + compact_name(pack([owner, spelling, kind, parent])))

    frontend = fields(fs[13], 220, 7)
    for wrappers in (frontend[2], frontend[4], frontend[5]):  # newtypes, defaults, strict fields
        exported.update(text(fields(row, 3, 3)[2]) for row in items(wrappers))
    for index in (9, 12):
        fs[index] = sequence(row for row in items(fs[index]) if text(fields(row, 2, 2)[0]) in exported)
    return interface_association(node(242, *fs))

def compatibility_identity():
    return fingerprint(node(431, string('MLF/shared-haskell-v1'),
        string('MLF-OPEN-CRATE-1/checker-1'), sequence(builtin_datatypes())))

def pattern_names(pattern):
    fs = fields(pattern)
    if pattern[1] == 90:
        possible = items(fs[1])
    else:
        require(pattern[1] == 91, 'unknown pattern')
        possible = [fs[0]]
    result = []
    for item in possible:
        require(item[1] in (4, 5), 'pattern Maybe')
        if item[1] == 5:
            value, = fields(item, 5, 1)
            name(value)
            result.append(value)
        else:
            fields(item, 4, 0)
    return result

def free_names(term):
    """Ordered, lexical free-name occurrences, then first-occurrence uniqueness."""
    def walk(value, bound):
        xs = fields(value)
        tag = value[1]
        if tag == 70:
            return [] if name(xs[0])[0] in bound else [xs[0]]
        if tag == 71:
            return walk(xs[2], bound | {name(xs[0])[0]})
        if tag == 72:
            return walk(xs[0], bound) + walk(xs[1], bound)
        if tag == 73:
            return walk(xs[2], bound)
        if tag == 74:
            return walk(xs[0], bound)
        if tag == 75:
            return walk(xs[1], bound) + walk(xs[2], bound | {name(xs[0])[0]})
        if tag == 76:
            bindings = [fields(x, 3, 3) for x in items(xs[0])]
            extended = bound | {name(x[0])[0] for x in bindings}
            return [n for _, _, body in bindings for n in walk(body, extended)] + walk(xs[1], extended)
        if tag == 83:
            result = walk(xs[0], bound)
            for alternative in items(xs[2]):
                pattern, body = fields(alternative, 92, 2)
                result += walk(body, bound | {name(n)[0] for n in pattern_names(pattern)})
            return result
        if tag == 84:
            return walk(xs[1], bound)
        require(tag in (77, 78, 79, 80, 81, 82), 'unknown term in free-name inventory')
        return []
    seen, result = set(), []
    for value in walk(term, set()):
        identity = name(value)[0]
        if identity not in seen:
            result.append(value)
            seen.add(identity)
    return result

def spine_names(term):
    result = []
    while term[1] in (75, 76):
        fs = fields(term)
        if term[1] == 75:
            result.append(fs[0])
            term = fs[2]
        else:
            result.extend(fields(x, 3, 3)[0] for x in items(fs[0]))
            term = fs[1]
    require(term == node(82, string('()'), sequence([])), 'unexpected declaration-spine tail')
    return result


def typed_value(value, family):
    raw = tree_document([value], 6)
    document = read_document(raw, 6)
    validate_type(document, document.roots[0], family)


def checked_stamp_syntax(value):
    """Canonical rolling-residue syntax only, NOT a content fingerprint check.

    Separate.fingerprint starts at (0, 1), reduces nonnegative Unicode scalar
    recurrences modulo these primes, then renders both with showInt.
    """
    parts = value.split('-')
    require(len(parts) == 2 and all(1 <= len(p) <= 10 and p.isascii() and
            p.isdecimal() and (p == '0' or not p.startswith('0')) for p in parts),
            'malformed open fragment stamp')
    residues = tuple(map(int, parts))
    require(residues[0] < 2147483647 and residues[1] < 2147483629,
            'malformed open fragment stamp')
    return residues


def different_content_stamp(value):
    first, second = checked_stamp_syntax(value)
    changed = str((first + 1) % 2147483647) + '-' + str(second)
    require(changed != value, 'distinct content-stamp mutation')
    checked_stamp_syntax(changed)
    return changed


def inspect_pair(pair, dependency_interfaces):
    """Inspect an original open pair and its exact complete dependency closure."""
    try:
        return _inspect_pair(pair, dependency_interfaces)
    except Invalid as error:
        raise OpenPairError(str(error)) from error


def _inspect_pair(pair, dependency_interfaces):
    require(type(pair) is tuple and len(pair) == 2, 'complete open artifact pair')
    interface = decoded(pair[0], 3, 'CrateInterfaceFields')
    header = fields(interface, 242, 14)
    schema, document, opened, logical_work = checked_open_document(pair[1])
    require(text(header[11]) == hashlib.sha256(pair[1]).hexdigest(), 'open object SHA mismatch')
    require(text(opened[0]) == OPEN_FORMATS[schema], 'wrong open package family')
    require(text(opened[1]) == compatibility_identity(), 'wrong open compatibility identity')
    dependencies = [decoded(raw, 3, 'CrateInterfaceFields') for raw in dependency_interfaces]
    by_name = keyed([(text(fields(value, 242, 14)[0]), value) for value in dependencies],
                    'dependency interface identity')
    root = text(header[0])
    require(root not in by_name, 'open root included among dependencies')
    reached, visiting = set(), set()
    def visit(identity):
        require(identity in by_name, 'missing dependency interface')
        require(identity not in visiting and identity != root, 'cyclic dependency interface')
        if identity in reached:
            return
        visiting.add(identity)
        for row in items(fields(by_name[identity], 242, 14)[1]):
            visit(text(fields(row, 3, 3)[0]))
        visiting.remove(identity)
        reached.add(identity)
    for row in items(header[1]):
        visit(text(fields(row, 3, 3)[0]))
    require(reached == set(by_name), 'extra dependency interface')
    expected_association = pack([interface_association(interface)] +
                               [dependency_association(by_name[key]) for key in sorted(by_name)])
    require(text(opened[2]) == expected_association, 'open interface association')
    interfaces = [interface, *dependencies]
    types = keyed([(text(key), value) for iface in interfaces for key, value in
                   (fields(row, 2, 2) for row in items(fields(iface, 242, 14)[9]))],
                  'binding ownership')
    declarations = keyed([(text(fields(value, arity=3)[0]), value) for iface in interfaces
                          for value in items(fields(iface, 242, 14)[8])], 'datatype ownership')
    wire_work = sum(document.expanded_work[index] for index in document.roots)
    wire_work += logical_work
    reference_work = 0
    def references(value, available, encode, label):
        nonlocal reference_work
        rows = [fields(row, 2, 2) for row in items(value)]
        keys = [text(row[0]) for row in rows]
        require(keys == sorted(set(keys)), label + ' reference order or duplicate')
        for key, digest in rows:
            key = text(key)
            require(key in available, label + ' reference out of scope')
            value = encode(available[key])
            raw = tree_document([value], 6)
            hashed = read_document(raw, 6)
            used = sum(hashed.expanded_work[index] for index in hashed.roots)
            require(used <= OPEN_PACKAGE_WORK - wire_work - reference_work,
                    'open combined reference and wire work cap')
            reference_work += used
            actual = hashlib.sha256(raw).hexdigest()
            require(text(digest) == actual, label + ' reference hash')
        return keys
    binding_refs = references(opened[3], types, lambda value: value, 'binding')
    data_refs = references(opened[4], declarations, declaration_hash_value, 'datatype')
    groups, used_bindings, used_data, exports = set(), set(), set(), []
    fragments = list(items(opened[5]))
    require(bool(fragments), 'nonempty seed fragment inventory')
    for fragment in fragments:
        group, receipt, data_names, parameters, body, owned, used = fields(fragment, 401, 7)
        group = text(group)
        require(group and group not in groups, 'duplicate or empty fragment group')
        groups.add(group)
        require(bool(text(receipt)), 'empty checked receipt')
        checked_stamp_syntax(text(receipt))
        typed_value(body, 'XTerm')
        for value in (*items(parameters), *items(owned), *items(used)):
            typed_value(value, 'XName')
            number, hint = name(value)
            require(number >= 0, 'negative fragment binder identity')
            require(hint and '\0' not in hint, 'empty or invalid fragment binder name')
        params, owners, uses = list(items(parameters)), list(items(owned)), list(items(used))
        require(len({name(value)[0] for value in params}) == len(params), 'duplicate parameter identity')
        require(len({name(value)[0] for value in owners}) == len(owners), 'duplicate owned identity')
        require(len({name(value)[1] for value in params}) == len(params), 'duplicate parameter binding')
        require(not ({name(value)[0] for value in params} & {name(value)[0] for value in owners}),
                'overlapping parameter and owned identities')
        require(owners == spine_names(body), 'complete ordered owned binder inventory')
        require(current_group_matches(root, group, [name(value)[1] for value in owners]),
                'open crate fragment owner mismatch')
        require(uses == free_names(body) and all(value in params for value in uses),
                'complete exact used-reference inventory')
        for value in params + owners:
            key = name(value)[1]
            require(key in types, 'missing fragment binding type')
            used_bindings.add(key)
        exports.extend((name(value)[1], types[name(value)[1]]) for value in owners)
        names = [text(value) for value in items(data_names)]
        require(len(names) == len(set(names)), 'duplicate fragment datatype')
        require(all(key in declarations for key in names), 'missing fragment datatype')
        used_data.update(names)
    require(binding_refs == sorted(used_bindings), 'complete binding reference inventory')
    require(data_refs == sorted(used_data), 'complete datatype reference inventory')
    ownership = keyed(exports, 'owned fragment binding')
    expected = keyed([(text(key), value) for key, value in
                      (fields(row, 2, 2) for row in items(header[9]))], 'interface binding')
    require(ownership == expected, 'complete crate ownership and type inventory')
    # Canonical owner tags sort members; the actual binding spine must not.
    require(tuple(ownership) == tuple(expected), 'ordered crate binding inventory')
    return {'schema': schema, 'interface': interface, 'opened': opened, 'types': types, 'declarations': declarations,
            'summary': {'identity': root,
                        'dependencies': [tuple(text(x) for x in fields(row, 3, 3)) for row in items(header[1])],
                        'modules': [text(value) for value in items(header[2])], 'entry': text(header[10])},
            'accounting': {'schema': schema, 'wire_expanded_work': wire_work,
                           'reference_hash_expanded_work': reference_work,
                           'combined_expanded_work': wire_work + reference_work,
                           'fragment_count': len(fragments), 'binding_references': len(binding_refs),
                           'datatype_references': len(data_refs),
                           'metadata_sha256': hashlib.sha256(pair[0]).hexdigest(),
                           'object_sha256': hashlib.sha256(pair[1]).hexdigest()}}



def legacy_fingerprint(source):
    """Separate.fingerprint's two residues over Unicode scalars, not UTF-8 bytes."""
    a, b = 0, 1
    for scalar in source:
        a = (a * 65599 + ord(scalar)) % 2147483647
        b = (b * 131 + ord(scalar)) % 2147483629
    return str(a) + '-' + str(b)


def legacy_fields(source, count=None):
    values = unpack(source)
    require(pack(values) == source, 'canonical legacy scalar framing')
    require(count is None or len(values) == count, 'complete legacy field count')
    return values


def legacy_fingerprint_values(legacy_pair):
    """Check framing and digests in a pure scalar witness, not a crate input.

    These fields are not a text-to-AST oracle. compare_companion separately
    binds both bytes to a shared codec projection of the decoded binary pair.
    """
    require(len(legacy_pair) == 2 and all(isinstance(raw, bytes) for raw in legacy_pair),
            'actual complete legacy pair bytes')
    metadata, object_text = (raw.decode('utf-8') for raw in legacy_pair)
    mf = legacy_fields(metadata, 15)
    require(mf[0] == 'MLFCI-7', 'genuine legacy metadata family')
    require(mf[14] == legacy_fingerprint(pack(mf[:14])), 'legacy metadata fingerprint mismatch')
    obj = legacy_fields(object_text, 4)
    require(obj[0] == 'MLFCO-2', 'genuine complete legacy pooled object family')
    require(obj[1] == mf[1], 'legacy object identity mismatch')
    require(obj[2] == legacy_fingerprint(metadata), 'legacy interface fingerprint mismatch')
    payload = obj[3]
    digest = legacy_fingerprint(payload)
    require(mf[11] == digest, 'legacy pooled fingerprint mismatch')
    declarations, record_text = legacy_fields(payload, 2)
    pool = legacy_fields(declarations)
    require(pool == sorted(set(pool)), 'canonical complete legacy datatype pool')
    referenced = set()
    def references(source):
        indices = []
        for index in legacy_fields(source):
            require(index.isascii() and index.isdecimal() and str(int(index)) == index,
                    'canonical legacy datatype index')
            number = int(index)
            require(number < len(pool), 'legacy datatype index range')
            indices.append(number)
            referenced.add(number)
        return indices
    units = []
    for record in legacy_fields(record_text):
        header_refs, body_refs, contents = legacy_fields(record, 3)
        header_indices, body_indices = references(header_refs), references(body_refs)
        family, header, body = legacy_fields(contents, 3)
        require(family == 'MLFF-2', 'genuine contextual legacy fragment family')
        hf = legacy_fields(header, 8)
        require(hf[0] == 'MLFI-4', 'genuine legacy unit metadata family')
        require(all(hf[i] == '' for i in (2, 3, 4, 5)),
                'unrepresented legacy companion metadata')
        for binding in legacy_fields(hf[6]):
            legacy_fields(binding, 2)
        require(hf[7] == legacy_fingerprint(body), 'legacy contextual body fingerprint mismatch')
        complete = ''.join(pool[i] + '\n' for i in body_indices) + body
        units.append({'name': hf[1], 'fingerprint': legacy_fingerprint(complete),
                      'header_data_count': len(header_indices), 'body_data_count': len(body_indices)})
    require(referenced == set(range(len(pool))), 'complete legacy datatype pool reference inventory')
    return {'identity': mf[1], 'crate_fingerprint': digest, 'units': units}


def resigned_scalar_metadata(legacy_pair):
    """Keep payload and all framing digests valid; change only frontend metadata."""
    mf = legacy_fields(legacy_pair[0].decode('utf-8'), 15)
    obj = legacy_fields(legacy_pair[1].decode('utf-8'), 4)
    alternate = pack(['', '', pack([pack(['Box', 'Box', 'wrap'])]), '', '', '', ''])
    mf[13] = alternate if mf[13] != alternate else pack([''] * 7)
    mf[14] = legacy_fingerprint(pack(mf[:14]))
    obj[2] = legacy_fingerprint(pack(mf))
    return pack(mf).encode('utf-8'), pack(obj).encode('utf-8')


def verify_scalar_projection(seed, projection):
    """Bind both codec witnesses, independently written by the shared fixture."""
    require(isinstance(projection, tuple) and len(projection) == 2 and
            all(isinstance(raw, bytes) for raw in projection), 'complete scalar projection')
    require(projection[0] == seed[0], 'scalar metadata differs from Session witness')
    require(projection[1] == seed[1], 'scalar object differs from Session witness')


def closed_fingerprint_mutations(closed_pair, legacy_pair):
    """Only stored checksum fields change; paired/embedded metadata and CRC agree."""
    ci = decoded(closed_pair[0], 3, 'CrateInterfaceFields')
    closed = fields(decoded(closed_pair[1], 4, 'CrateObjectFields'), 243, 3)
    require(closed[0] == node(6) and closed[1] == ci, 'ordinary paired closed mutation input')
    units = list(items(closed[2]))
    require(bool(units), 'nonempty closed unit fingerprint controls')
    expected = legacy_fingerprint_values(legacy_pair)
    digest = expected['crate_fingerprint']
    def changed_pair(changed_units, crate_digest):
        cf = list(fields(ci, 242, 14))
        cf[11] = string(crate_digest)
        metadata = node(242, *cf)
        return (tree_document([metadata], 3),
                tree_document([node(243, closed[0], metadata, sequence(changed_units))], 4))
    cases = [('closed-crate-fingerprint',
              changed_pair(units, '0-0' if digest != '0-0' else '0-1'),
              'closed crate fingerprint mismatch')]
    for index, unit in enumerate(units):
        header, term = fields(unit, 241, 2)
        hf = list(fields(header, 240, 8))
        hf[7] = string('0-0' if text(hf[7]) != '0-0' else '0-1')
        changed_units = list(units)
        changed_units[index] = node(241, node(240, *hf), term)
        # encodeContextualObject replaces stored hf[7] with the body digest.
        # Recomputing the canonical outer payload digest therefore leaves it
        # unchanged, so rejection must reach the separate unit-fingerprint check.
        recomputed = legacy_fingerprint_values(legacy_pair)['crate_fingerprint']
        cases.append(('closed-unit-fingerprint-' + str(index),
                      changed_pair(changed_units, recomputed),
                      'closed unit fingerprint mismatch: ' + str(index)))
    return cases


def legacy_fingerprint_mutations(legacy_pair):
    """Checksum-only text damage, with enclosing checksum/framing recomputation."""
    metadata, object_text = (raw.decode('utf-8') for raw in legacy_pair)
    original_mf, original_obj = legacy_fields(metadata, 15), legacy_fields(object_text, 4)
    def different(value):
        return '0-0' if value != '0-0' else '0-1'
    def rebuilt(mf, obj):
        return pack(mf).encode('utf-8'), pack(obj).encode('utf-8')
    mf, obj = list(original_mf), list(original_obj)
    mf[14] = different(mf[14])
    # Bind the object to the changed metadata so only its self-checksum fails.
    obj[2] = legacy_fingerprint(pack(mf))
    cases = [('legacy-metadata-fingerprint', rebuilt(mf, obj),
              'legacy metadata fingerprint mismatch')]
    obj = list(original_obj)
    obj[2] = different(obj[2])
    cases.append(('legacy-interface-fingerprint', rebuilt(original_mf, obj),
                  'legacy interface fingerprint mismatch'))
    mf, obj = list(original_mf), list(original_obj)
    mf[11] = different(mf[11])
    mf[14] = legacy_fingerprint(pack(mf[:14]))
    obj[2] = legacy_fingerprint(pack(mf))
    cases.append(('legacy-pooled-fingerprint', rebuilt(mf, obj),
                  'legacy pooled fingerprint mismatch'))
    pool, record_text = legacy_fields(original_obj[3], 2)
    records = legacy_fields(record_text)
    require(bool(records), 'nonempty legacy contextual fingerprint control')
    for index, record in enumerate(records):
        rf = legacy_fields(record, 3)
        fragment = legacy_fields(rf[2], 3)
        hf = legacy_fields(fragment[1], 8)
        hf[7] = different(hf[7])
        fragment[1] = pack(hf)
        rf[2] = pack(fragment)
        changed_records = list(records)
        changed_records[index] = pack(rf)
        mf, obj = list(original_mf), list(original_obj)
        obj[3] = pack([pool, pack(changed_records)])
        mf[11] = legacy_fingerprint(obj[3])
        mf[14] = legacy_fingerprint(pack(mf[:14]))
        obj[2] = legacy_fingerprint(pack(mf))
        cases.append(('legacy-contextual-body-fingerprint-' + str(index), rebuilt(mf, obj),
                      'legacy contextual body fingerprint mismatch'))
    return cases


def compare_companion(closed_pair, open_pair, dependency_interfaces, audited_pair,
                      legacy_pair, scalar_rebuilt_pair, scalar_projection):
    """Bind the decoded bodies, pure scalar witnesses and rebuilt binary pair."""
    observed = inspect_pair(open_pair, dependency_interfaces)
    ci = decoded(closed_pair[0], 3, 'CrateInterfaceFields')
    closed = fields(decoded(closed_pair[1], 4, 'CrateObjectFields'), 243, 3)
    cf, of = fields(ci, 242, 14), fields(observed['interface'], 242, 14)
    require(closed[0] == node(6), 'ordinary closed companion required')
    require(closed[1] == ci, 'closed embedded interface differs from paired interface')
    require(all(cf[index] == of[index] for index in range(14) if index != 11),
            'complete companion interface content changed')
    legacy = legacy_fingerprint_values(legacy_pair)
    require(legacy['identity'] == text(cf[0]), 'closed/legacy crate identity')
    require(text(cf[11]) == legacy['crate_fingerprint'], 'closed crate fingerprint mismatch')
    units, fragments = items(closed[2]), items(observed['opened'][5])
    require(len(units) == len(legacy['units']), 'complete legacy companion fragment count')
    require(len(units) == len(fragments), 'complete companion fragment count')
    for index, (unit, fragment, legacy_unit) in enumerate(zip(units, fragments, legacy['units'])):
        header, term = fields(unit, 241, 2)
        hf = fields(header, 240, 8)
        require(text(hf[0]) == legacy_unit['name'], 'ordered closed/legacy unit identity')
        require(text(hf[7]) == legacy_unit['fingerprint'],
                'closed unit fingerprint mismatch: ' + str(index))
        group, receipt, data_names, parameters, body, owned, used = fields(fragment, 401, 7)
        members = [name(value)[1] for value in items(owned)]
        require(companion_group_matches(text(cf[0]), text(hf[0]), text(group), members),
                'ordered companion fragment identity')
        require(all(hf[index] == sequence([]) for index in (1, 2, 4, 5)),
                'unrepresented closed fragment metadata')
        ds, term = fields(term, 84, 2)
        require(ds == hf[3], 'closed header and body datatype context')
        require(len(items(hf[3])) == legacy_unit['header_data_count'] and
                len(items(ds)) == legacy_unit['body_data_count'], 'complete legacy datatype context count')
        params = []
        while term[0] == 'node' and term[1] == 71:
            parameter, ty, term = fields(term, 71, 3)
            params.append((parameter, ty))
        require(term == body, 'complete original fragment body changed')
        require(list(items(parameters)) == [value for value, _ in params], 'ordered parameter names')
        for parameter, ty in params:
            require(type_alpha(ty, observed['types'][name(parameter)[1]]), 'external parameter scheme')
        exports = tuple(node(2, string(name(value)[1]), observed['types'][name(value)[1]])
                        for value in items(owned))
        require(exports == items(hf[6]), 'complete closed fragment export schemes')
        names = [text(value) for value in items(data_names)]
        require(names == [text(fields(value, arity=3)[0]) for value in items(ds)],
                'ordered datatype context')
        for key, declaration in zip(names, items(ds)):
            same_declaration(declaration, observed['declarations'][key])
    verify_scalar_projection(legacy_pair, scalar_projection)
    require(tuple(scalar_rebuilt_pair) == closed_pair,
            'scalar codec rebuild differs from complete closed pair')
    audit = compare_retained_audit(open_pair, audited_pair, dependency_interfaces)
    return {**observed['accounting'], 'complete_companion_content': True,
            **audit, 'scalar_projection_rebuild_exact': True,
            'closed_crate_fingerprint_exact': True, 'closed_unit_fingerprints_exact': len(units),
            'fingerprint_evidence': 'independent framed scalar digests, exact shared projection and binary rebuild'}


def repinned(pair, body):
    values = list(fields(decoded(pair[0], 3, 'CrateInterfaceFields'), 242, 14))
    values[11] = string(hashlib.sha256(body).hexdigest())
    return tree_document([node(242, *values)], 3), body


def content_stamp_mutation(pair):
    """Valid syntax, wrong content binding: only actual readers certify rejection."""
    schema, _, original = open_document(pair[1])
    opened = list(original)
    fragments = list(items(opened[5]))
    require(bool(fragments), 'nonempty content-stamp mutation')
    fragment = list(fields(fragments[0], 401, 7))
    fragment[1] = string(different_content_stamp(text(fragment[1])))
    fragments[0] = node(401, *fragment)
    opened[5] = sequence(fragments)
    label = ('' if schema == 8 else f'schema{schema}-') + 'wrong-open-fragment-content-stamp'
    return (label, repinned(pair, open_bytes(schema, opened)),
            'open crate fragment fingerprint mismatch')


def retired_group_owners(crate, members):
    """Negative fixtures only. V2 used decimal scalar escapes, not c1."""
    names = sorted(members)
    require(names and len(names) == len(set(names)), 'expected distinct nonempty owner inventory')
    encoded = lambda s: ''.join(str(ord(char)) + '_' for char in s)
    prefix = encoded(crate) + 'z_'

    def old_member(member):
        for tag, start in (('value', 'module_' + prefix), ('type', 'Module_' + prefix)):
            if member.startswith(start):
                return pack([tag, member[len(start):]])
        return pack(['raw', member])

    return (('open-retired-query-owner', 'Query_' + prefix + encoded(names[0])),
            ('open-retired-v1-owner', pack(['MLF-OPEN-GROUP-1', crate, pack(names)])),
            ('open-retired-v2-owner', pack(['MLF-OPEN-GROUP-2', crate, pack([old_member(n) for n in names])])))


def mutation_cases(pair):
    """Authored invalid variants. Expected public errors do not come from execution."""
    schema, document, original = open_document(pair[1])
    opened = list(original)
    def change(index, value):
        fields_ = list(opened)
        fields_[index] = value
        return open_bytes(schema, fields_)
    # Use a well-formed old envelope, not a damaged current one: the
    # independently repaired CRC and paired SHA must reach schema rejection.
    retired = tree_document([node(430, string('MLF-OPEN-CRATE-1/checker-1'), *opened[1:])], 7)
    cases = [('open-retired-schema7', repinned(pair, retired),
              'unsupported open crate schema; rebuild object')]
    wrong_format = change(0, string('MLF-OPEN-CRATE-999/checker-1'))
    cases.append(('wrong-open-family', repinned(pair, wrong_format),
                  'open crate checker/compiler version mismatch; rebuild object'))
    cases.append(('open-checksum-priority', (pair[0], wrong_format), 'open crate SHA mismatch'))
    bad_crc = bytearray(pair[1])
    bad_crc[76] ^= 1
    bad_crc = bytes(bad_crc)
    cases.append(('open-sha-before-crc', (pair[0], bad_crc), 'open crate SHA mismatch'))
    cases.append(('open-crc-with-matching-sha', repinned(pair, bad_crc), 'binary checksum mismatch'))
    cases.append(('wrong-open-compatibility', repinned(pair, change(1, string('0' * 64))),
                  'open crate checker/compiler version mismatch; rebuild object'))
    cases.append(('wrong-open-association', repinned(pair, change(2, string('wrong-association'))),
                  'open crate interface mismatch; rebuild object'))
    wrong_header = open_bytes(schema, opened, header_tag=429)
    cases.append(('wrong-open-header', repinned(pair, wrong_header), 'invalid open crate header'))
    version = bytearray(pair[1])
    version[8:12] = (2).to_bytes(4, 'little')
    version = repair_crc(version)
    cases.append(('wrong-open-wire-version', repinned(pair, version), 'unsupported binary format version'))
    rows = list(items(opened[3]))
    require(bool(rows), 'nonempty source binding reference mutation')
    key, _ = fields(rows[0], 2, 2)
    rows[0] = node(2, key, string('0' * 64))
    cases.append(('wrong-open-reference', repinned(pair, change(3, sequence(rows))),
                  'open crate dependency changed: ' + text(key)))
    # Recompute the object SHA and CRC so admission reaches the saved ICH,
    # rather than rejecting an unrelated outer integrity field first.
    fragments = list(items(opened[5]))
    require(bool(fragments), 'nonempty fragment fingerprint mutation')
    fragment = list(fields(fragments[0], 401, 7))
    # Change only the owner. The checked fragment and its content stamp are
    # untouched; repair the MLFBIN CRC and pair SHA so admission reaches the
    # owner check. The current producer must not itself emit a retired owner.
    identity = text(fields(decoded(pair[0], 3, 'CrateInterfaceFields'), 242, 14)[0])
    members = [name(value)[1] for value in items(fragment[5])]
    require(current_group_matches(identity, text(fragment[0]), members), 'expected current open group')
    for label, owner in retired_group_owners(identity, members):
        changed = node(401, string(owner), *fragment[1:])
        cases.append((label, repinned(pair, change(5, sequence([changed, *fragments[1:]]))),
                      'open crate fragment owner mismatch'))
    fragment[1] = string(text(fragment[1]) + '-forged')
    fragments[0] = node(401, *fragment)
    cases.append(('wrong-open-fragment-stamp',
                  repinned(pair, change(5, sequence(fragments))),
                  'open crate fragment fingerprint mismatch'))
    if schema == 8:
        roots = list(document.values())
        header = list(fields(roots[0], 432, 6))
        def new_header(count):
            return tree_document([node(432, *header[:5], count), *roots[1:]], 8)
        cases.append(('open-empty-roots', repinned(pair, tree_document([], 8)),
                      'open crate root count'))
        cases.append(('open-wrong-fragment-count',
                      repinned(pair, new_header(('int', len(roots)))),
                      'open crate fragment count mismatch'))
        cases.append(('open-noninteger-fragment-count',
                      repinned(pair, new_header(('bits', len(roots) - 1))),
                      'invalid open crate fragment count'))
        require(len(roots) > 1, 'nonempty root mutation seed')
        reordered = tree_document([roots[1], roots[0], *roots[2:]], 8)
        cases.append(('open-header-after-final', repinned(pair, reordered),
                      'invalid open crate header'))
        duplicate = list(opened)
        duplicate[5] = sequence([*items(opened[5]), items(opened[5])[0]])
        cases.append(('open-duplicate-final', repinned(pair, open_bytes(schema, duplicate)),
                      'duplicate open crate fragment'))
        invalid = list(opened)
        fragments = list(items(opened[5]))
        fragments[0] = node(400, *fields(fragments[0], 401, 7))
        invalid[5] = sequence(fragments)
        cases.append(('open-wrong-final-envelope', repinned(pair, open_bytes(schema, invalid)),
                      'invalid final open crate fragment'))
    return cases


def resource_mutation_cases(pair, dependency_interfaces):
    """Tiny physical DAGs exercise the actual reader's early resource gates.

    No expanded syntax is materialized and no production writer is called.
    Original finals, binding references, metadata and ownership are retained.
    Added finals have no exports, parameters or free references. Their datatype
    contexts and SHA references come from the authenticated dependency closure.
    """
    observed = inspect_pair(pair, dependency_interfaces)
    schema, document, opened = open_document(pair[1])
    require(schema == 8, 'resource controls require the actual schema8 seed')
    data_names = sorted(observed['declarations'])
    require(bool(data_names), 'authenticated seed closure needs datatype definitions')
    context = sequence([string(key) for key in data_names])
    context_work = 1 + sum(1 + len(key.encode('utf-8')) for key in data_names)
    augmented = list(opened)
    augmented[4] = sequence([
        node(2, string(key), string(fingerprint(declaration_hash_value(
            observed['declarations'][key])))) for key in data_names])
    opened = tuple(augmented)
    baseline_document = read_document(open_bytes(8, opened), 8)
    baseline = sum(baseline_document.expanded_work[index]
                   for index in baseline_document.roots)
    require(baseline < OPEN_ROOT_WORK, 'small resource-control seed required')
    bindings = list(items(opened[3]))
    declarations = list(items(opened[4]))
    require(bool(bindings) and bool(declarations),
            'resource seed must exercise both actual reference hash paths')
    def measured_hash(value):
        raw = tree_document([value], 6)
        hashed = read_document(raw, 6)
        return sum(hashed.expanded_work[index] for index in hashed.roots)
    binding_work = sum(measured_hash(observed['types'][text(fields(row, 2, 2)[0])])
                       for row in bindings)
    declaration_work = sum(measured_hash(declaration_hash_value(
        observed['declarations'][text(fields(row, 2, 2)[0])])) for row in declarations)
    first_binding = observed['types'][text(fields(bindings[0], 2, 2)[0])]
    first_declaration = declaration_hash_value(
        observed['declarations'][text(fields(declarations[0], 2, 2)[0])])
    # With remainder 1, a nonempty constructor reaches the bounded arity gate;
    # with remainder 0, even its one-root plan reaches the bounded count gate.
    require(first_binding[0] == first_declaration[0] == 'node' and
            bool(fields(first_binding)) and bool(fields(first_declaration)),
            'reference remainder diagnostics need nonempty constructor roots')

    memo = {}
    def term_with_work(work):
        require(work >= 2, 'minimum resource-control term work')
        if work not in memo:
            if work <= 4:
                memo[work] = node(80, string('x' * (work - 2)))
            else:
                left = (work - 1) // 2
                memo[work] = node(72, term_with_work(left),
                                  term_with_work(work - 1 - left))
        return memo[work]

    def final_with_work(index, work):
        name = 'resource-final-' + str(index)
        receipt = 'resource-rejection-before-audit'
        # 401, two texts, the real datatype context, three empty lists, then body.
        overhead = 6 + len(name.encode('utf-8')) + len(receipt.encode('utf-8')) + context_work
        return node(401, string(name), string(receipt), context, sequence([]),
                    term_with_work(work - overhead), sequence([]), sequence([]))

    cases, witnesses = [], {}
    def save(label, extra, expected, target):
        changed = list(opened)
        changed[5] = sequence([*items(opened[5]), *extra])
        raw = open_bytes(8, changed)
        # The explicit wider sum here measures a deliberately invalid fixture.
        # It does not alter any default reader or permit per-root overflows.
        measured = read_document(raw, 8, Limits(work=(1 << 31) - 1))
        root_work = [measured.expanded_work[index] for index in measured.roots]
        require(all(work <= OPEN_ROOT_WORK for work in measured.expanded_work),
                'resource negative accidentally exceeded a per-node/root cap')
        require(sum(root_work) == target, 'resource negative exact wire-work witness')
        require(len(raw) <= len(pair[1]) + 65536,
                'resource negative must remain a tiny physical DAG')
        require(changed[:5] == list(opened[:5]),
                'resource negative changed legitimate metadata/references')
        pinned = repinned(pair, raw)
        cases.append((label, pinned, expected))
        witnesses[label] = {
            'physical_bytes': len(raw), 'physical_nodes': len(measured.nodes),
            'wire_work': target, 'root_work': root_work,
            'actual_binding_hash_work': binding_work,
            'actual_declaration_hash_work': declaration_work,
            'remaining_before_references': OPEN_PACKAGE_WORK - target,
            'remaining_after_binding_hashes': OPEN_PACKAGE_WORK - target - binding_work,
            'metadata_and_binding_references_unchanged': True,
            'datatype_references_from_authenticated_interfaces': data_names,
            'original_finals_retained': True}

    def at_work(label, target, expected):
        remaining = target - baseline
        quotient, remainder = divmod(remaining, 4)
        weights = [quotient + (index < remainder) for index in range(4)]
        require(min(weights) > 128 and max(weights) <= OPEN_ROOT_WORK,
                'resource negative root distribution')
        save(label, [final_with_work(index, work) for index, work in enumerate(weights)],
             expected, target)

    at_work('open-aggregate-unique-finals', OPEN_PACKAGE_WORK + 1,
            'binary expanded root-work limit exceeded')
    repeated = final_with_work(0, OPEN_ROOT_WORK)
    save('open-aggregate-repeated-root', [repeated] * 4,
         'binary expanded root-work limit exceeded', baseline + 4 * OPEN_ROOT_WORK)
    for remaining in (1, 0):
        at_work('open-combined-binding-remainder-' + str(remaining),
                OPEN_PACKAGE_WORK - remaining, 'binary list count limit exceeded')
        at_work('open-combined-declaration-remainder-' + str(remaining),
                OPEN_PACKAGE_WORK - binding_work - remaining,
                'binary list count limit exceeded')
    return cases, witnesses


def independent_controls(pair, closed_pair, dependency_interfaces, audited_pair,
                         legacy_pair, scalar_rebuilt_pair, scalar_projection):
    """Run exact parser negatives against the real seed, without a target-derived oracle."""
    good = compare_companion(closed_pair, pair, dependency_interfaces, audited_pair,
                             legacy_pair, scalar_rebuilt_pair, scalar_projection)
    # Structural admission deliberately cannot authenticate the term's pretty
    # serialization fingerprint. Require the semantic forgery to remain readable
    # and report it separately; integration runs all three production readers.
    content_label, content_pair, _ = content_stamp_mutation(pair)
    inspect_pair(content_pair, dependency_interfaces)
    rejected = []
    for label, damaged, expected in closed_fingerprint_mutations(closed_pair, legacy_pair):
        try:
            compare_companion(damaged, pair, dependency_interfaces, audited_pair,
                              legacy_pair, scalar_rebuilt_pair, scalar_projection)
        except OpenPairError as error:
            require(str(error) == expected, 'closed fingerprint negative stopped at wrong check: ' + label)
            rejected.append(label)
        else:
            raise OpenPairError('closed fingerprint negative accepted: ' + label)
    for label, damaged, expected in legacy_fingerprint_mutations(legacy_pair):
        try:
            compare_companion(closed_pair, pair, dependency_interfaces, audited_pair,
                              damaged, scalar_rebuilt_pair, scalar_projection)
        except OpenPairError as error:
            require(str(error) == expected, 'legacy fingerprint negative stopped at wrong check: ' + label)
            rejected.append(label)
        else:
            raise OpenPairError('legacy fingerprint negative accepted: ' + label)
    resigned = resigned_scalar_metadata(legacy_pair)
    require(legacy_fingerprint_values(resigned) == legacy_fingerprint_values(legacy_pair),
            'resigned metadata changed contextual fingerprints')
    try:
        compare_companion(closed_pair, pair, dependency_interfaces, audited_pair,
                          resigned, scalar_rebuilt_pair, scalar_projection)
    except OpenPairError as error:
        require(str(error) == 'scalar metadata differs from Session witness',
                'resigned metadata stopped at wrong check')
        rejected.append('resigned-scalar-metadata')
    else:
        raise OpenPairError('resigned scalar metadata accepted')
    for label, damaged, _ in mutation_cases(pair):
        try:
            inspect_pair(damaged, dependency_interfaces)
        except (OpenPairError, Invalid):
            rejected.append(label)
        else:
            raise OpenPairError('independent open negative accepted: ' + label)
    # Shape/context negatives have no production error-string dependency.
    require(bool(dependency_interfaces), 'real seed must include its canonical builtin')
    extra_fields = list(fields(decoded(dependency_interfaces[0], 3, 'CrateInterfaceFields'), 242, 14))
    extra_fields[0] = string('independent-unreachable-crate')
    extra_fields[1] = sequence([])
    extra = tree_document([node(242, *extra_fields)], 3)
    variants = [('missing-dependencies', []),
                ('duplicate-dependencies', list(dependency_interfaces) * 2),
                ('root-as-dependency', [*dependency_interfaces, pair[0]]),
                ('unreachable-dependency', [*dependency_interfaces, extra])]
    for label, dependencies in variants:
        try:
            inspect_pair(pair, dependencies)
        except (OpenPairError, Invalid):
            rejected.append(label)
        else:
            raise OpenPairError('independent context negative accepted: ' + label)
    schema, _, original = open_document(pair[1])
    source = list(original)
    structural = []
    for label, index, value in (
            ('missing-binding-references', 3, sequence([])),
            ('duplicate-binding-reference', 3, sequence([*items(source[3]), items(source[3])[0]])),
            ('missing-fragments', 5, sequence([]))):
        changed = list(source)
        changed[index] = value
        structural.append((label, repinned(pair, open_bytes(schema, changed))))
    fragments = list(items(source[5]))
    fragment = list(fields(fragments[0], 401, 7))
    fragment[4] = ('bits', 0)
    fragments[0] = node(401, *fragment)
    changed = list(source)
    changed[5] = sequence(fragments)
    structural.append(('wrong-typed-body', repinned(pair, open_bytes(schema, changed))))
    for label, damaged in structural:
        try:
            inspect_pair(damaged, dependency_interfaces)
        except (OpenPairError, Invalid):
            rejected.append(label)
        else:
            raise OpenPairError('independent structure negative accepted: ' + label)
    wrong_audit = (audited_pair[0], audited_pair[1] + b'\0')
    try:
        compare_companion(closed_pair, pair, dependency_interfaces, wrong_audit,
                          legacy_pair, scalar_rebuilt_pair, scalar_projection)
    except OpenPairError:
        rejected.append('changed-audit-bytes')
    else:
        raise OpenPairError('changed audit output accepted')
    return {'positive': good, 'negative_cases': rejected,
            'structure_accepted_content_stamp_not_authenticated': [content_label]}

def audit_mutation_cases(pair, saved_stamp):
    """Structurally valid Int-owner/Bool-body forgery for explicit checker audit."""
    schema, document, original = open_document(pair[1])
    opened = list(original)
    fragments = list(items(opened[5]))
    require(len(fragments) == 1, 'audit seed requires one fragment')
    first = list(fields(fragments[0], 401, 7))
    owned = list(items(first[5]))
    require(len(owned) == 1, 'audit seed requires one owner')
    require(name(owned[0])[0] not in {name(p)[0] for p in items(first[3])},
            'audit owner is not a parameter')
    first[1] = string(saved_stamp)
    first[4] = node(75, owned[0], node(79, node(7)),
                    node(82, string('()'), sequence([])))
    first[6] = sequence([])
    fragments[0] = node(401, *first)
    opened[5] = sequence(fragments)
    changed = repinned(pair, open_bytes(schema, opened))
    return [('wrong-checked-receipt', changed, 'open fragment audit mismatch')]
