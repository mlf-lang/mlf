#!/usr/bin/env python3
"""Pure source/spec admission controls; never builds a compiler or native fixture."""
import tomllib
import argparse
import copy
import importlib.util
from pathlib import Path
import tempfile
import unittest

import manifest_toml


HERE = Path(__file__).resolve().parent
spec = importlib.util.spec_from_file_location('artifact_modular_actual', HERE / 'test_artifact_binary.py')
M = importlib.util.module_from_spec(spec)
spec.loader.exec_module(M)
parser = argparse.ArgumentParser()
parser.add_argument('--source-root', type=Path, default=HERE.parents[1])
args, rest = parser.parse_known_args()
SOURCE = args.source_root.resolve(strict=True)


def unpack(text):
    values = []
    while text:
        n, colon, text = text.partition(':')
        if not colon or not n.isdecimal() or len(text) < int(n):
            raise ValueError('bad independent length field')
        size = int(n)
        values.append(text[:size])
        text = text[size:]
    return values


class ModularControls(unittest.TestCase):
    def test_interface_instance_origins(self):
        import artifact_binary_reference as R
        import artifact_binary_typed as T
        def validate(value, family='InterfaceInstance'):
            doc = R.read_document(R.tree_document([value], 7), 7)
            T.validate_type(doc, doc.roots[0], family)
        self.assertIn([175, 'ViaInterfaceInstance'], T.CONTRACT['tags'])
        source = SOURCE / 'libraries/mlf-crates/Bootstrap/ArtifactStructure.hs'
        import hashlib
        self.assertEqual(T.CONTRACT['source_sha256'], hashlib.sha256(source.read_bytes()).hexdigest())
        self.assertEqual(T.CONTRACT['bytes'], source.stat().st_size)
        ty = T.n(100, T.s('a'))
        def instance(ctx, via=None):
            return T.interface_instance_sample(T.l(), ctx, T.s('C'), T.l(ty), T.l(), via)
        plain, adapter = instance(T.l()), instance(T.l(), ty)
        validate(plain)
        validate(adapter)
        for tag, value in [(173, adapter), (175, plain)]:
            with self.assertRaises(R.Invalid):
                validate(T.n(tag, *value[2]))
        with self.assertRaises(R.Invalid):
            validate(adapter, 'SPredicate')
        for internal in ('$MLF.DerivingVia', '$MLF.Derived'):
            bad = T.l(T.n(170, T.s(internal), T.l(ty)))
            validate(T.n(172, T.l(), bad, T.s('C'), T.l(ty), T.l()), 'SInstanceDecl')
            validate(bad[2][0], 'SPredicate')
            nested = T.n(107, bad, ty)
            for value in (instance(T.l(), nested),
                          instance(T.l(T.n(170, T.s('C'), T.l(nested))))):
                with self.assertRaises(R.Invalid):
                    validate(value)
            for via in (None, ty):
                with self.assertRaises(R.Invalid):
                    validate(instance(bad, via))

    def test_current_primitive_abi_is_append_only_and_closed(self):
        import artifact_binary_reference as R
        import artifact_binary_typed as T
        self.assertEqual([code for _, code in T.CONTRACT['primitive_codes']], list(range(159)))
        self.assertEqual(T.CONTRACT['primitive_codes'][137], ['PByteArrayEqual', 137])
        self.assertEqual(T.CONTRACT['primitive_codes'][157], ['PCopyByteArraySliceOrError', 157])
        self.assertEqual(T.CONTRACT['primitive_codes'][-1], ['PAsyncNextDelay', 158])
        for code in range(159):
            doc = R.read_document(R.tree_document([T.n(32, ('int', code))], 7), 7)
            T.validate_type(doc, doc.roots[0], 'Primitive')
            if code == 158:
                with self.assertRaises(R.Invalid):
                    T.validate_type(doc, doc.roots[0], 'Primitive', primitive_max=157)
            else:
                T.validate_type(doc, doc.roots[0], 'Primitive', primitive_max=157)
        for value in [('int', -1), ('int', 159), ('int', 2147483647), ('bits', 136)]:
            with self.subTest(value=value):
                doc = R.read_document(R.tree_document([T.n(32, value)], 7), 7)
                with self.assertRaises(R.Invalid):
                    T.validate_type(doc, doc.roots[0], 'Primitive')

    @classmethod
    def setUpClass(cls):
        cls.manifest = tomllib.loads((SOURCE / 'shared-sources.toml').read_text(encoding='utf-8'))
        cls.fixture = SOURCE / 'tools/shared/fixtures/item4/RawBinaryShared.hs'
        cls.rows = M.native_source_closure(SOURCE, cls.fixture, cls.manifest)

    def test_closed_companion_owner_checks_exact_crate_and_full_membership(self):
        import artifact_binary_open as O
        crate, members = 'crate/λ', ['a', 'bc']
        encoded = lambda value: ''.join(str(ord(c)) + '_' for c in value)
        legacy = 'Query_' + encoded(crate) + 'z_' + encoded(members[0])
        owner = O.pack(['MLF-OPEN-GROUP-3', crate,
                        O.pack([O.pack(['raw', member]) for member in sorted(members)])])
        self.assertTrue(O.companion_group_matches(crate, legacy, owner, members))
        self.assertFalse(O.companion_group_matches('other', legacy, owner, members))
        self.assertFalse(O.companion_group_matches(crate, legacy, owner, ['a']))
        self.assertFalse(O.companion_group_matches(crate, legacy, owner + 'x', members))
        self.assertFalse(O.companion_group_matches(crate, 'wrong', owner, members))

    def test_compact_owner_preserves_full_names_and_canonical_tags(self):
        import artifact_binary_open as O
        for crate in ('crate', 'crate/λ', '9:a\0😀'):
            encoded = lambda value: ''.join(str(ord(c)) + '_' for c in value)
            current = 'c1_' + O.compact_name(crate) + '_'
            for prefix in (current, encoded(crate) + 'z_'):
                members = ['module_' + prefix + 'a', 'Module_' + prefix + 'T', 'raw:λ']
                owner = O.compact_group_owner(crate, members)
                version, actual_crate, body = O.unpack(owner)
                self.assertEqual((version, actual_crate), ('MLF-OPEN-GROUP-3', crate))
                prefixes = {'raw': '', 'value': 'module_' + current, 'type': 'Module_' + current}
                parts = list(map(O.unpack, O.unpack(body)))
                self.assertEqual([prefixes[tag] + suffix for tag, suffix in parts], sorted(members))
                self.assertEqual([tag for tag, _ in parts],
                                 ['type', 'value', 'raw'] if prefix == current else ['raw'] * 3)
                closed = 'Query_' + encoded(crate) + 'z_' + encoded(min(members))
                self.assertTrue(O.companion_group_matches(crate, closed, owner, members[::-1]))
                for changed in ([], members[:-1], members + ['extra'], [*members, members[0]]):
                    self.assertFalse(O.companion_group_matches(crate, closed, owner, changed))
                self.assertFalse(O.companion_group_matches('other', closed, owner, members))
                self.assertFalse(O.companion_group_matches(crate, closed, owner + 'x', members))
                stale = dict(O.retired_group_owners(crate, members))
                self.assertEqual(stale['open-retired-query-owner'], closed)
                self.assertEqual(stale['open-retired-v1-owner'],
                                 O.pack(['MLF-OPEN-GROUP-1', crate, O.pack(sorted(members))]))
                old = O.unpack(stale['open-retired-v2-owner'])
                self.assertEqual(old[:2], ['MLF-OPEN-GROUP-2', crate])
                records = list(map(O.unpack, O.unpack(old[2])))
                self.assertEqual([tag for tag, _ in records],
                                 ['raw'] * 3 if prefix == current else ['type', 'value', 'raw'])
                for old in stale.values():
                    self.assertFalse(O.companion_group_matches(crate, closed, old, members))

    def test_ground_variable_preserves_evidence_and_utf8_work_at_each_use(self):
        import artifact_binary_open as O
        from artifact_binary_reference import read_document, tree_document
        integer = lambda x: ('int', x)
        hint, ty = O.string('xλ'), O.string('型')
        ground = O.node(85, integer(-4), hint, ty)
        join = lambda left, right: O.node(88, integer(left), integer(right))
        rows = [O.node(87), ground, join(1, 0), join(2, 2), join(3, 3), join(4, 4)]
        run = O.node(89, integer(-2), integer(1), integer(8))
        def pattern(entries):
            return O.node(86, O.sequence(entries), O.sequence([run]), integer(len(entries) - 1))
        raw = pattern(rows)
        doc = read_document(tree_document([raw, raw], 10), 10)
        logical_leaf = O.node(74, O.node(70, O.node(31, integer(-4), hint)),
                              O.node(58, O.node(53, O.node(51, O.node(44, ty, O.sequence([])))), O.node(55)))
        terms = [O.node(72, logical_leaf, O.node(77, integer(i))) for i in range(-2, 6)]
        while len(terms) > 1:
            terms = [O.node(72, *terms[i:i+2]) for i in range(0, len(terms), 2)]
        ordinary = read_document(tree_document(terms * 2, 8), 8)
        budget = sum(ordinary.expanded_work[i] for i in ordinary.roots)
        values, work = O.expand_application_document(doc, budget, allow_ground=True)
        self.assertEqual((values, work), (tuple(terms * 2), budget))
        with self.assertRaises(O.OpenPairError):
            O.expand_application_document(doc, budget)
        with self.assertRaises(O.OpenPairError):
            O.expand_application_document(doc, budget - 1, allow_ground=True)
        for broken in (O.node(85, integer(-4), hint), O.node(85, hint, integer(-4), ty),
                       O.node(85, integer(-4), hint, O.sequence([]))):
            with self.assertRaises(O.OpenPairError):
                O._read_application_pattern(pattern([rows[0], broken, *rows[2:]])[2], allow_ground=True)

    def test_application_pattern_restores_each_signed_literal_and_charges_each_root(self):
        import artifact_binary_open as O
        from artifact_binary_reference import Limits, read_document, tree_document
        value = lambda n: ('int', n)
        hole = O.node(87)
        join = lambda a, b: O.node(88, value(a), value(b))
        rows = [hole, join(0, 0), join(1, 1), join(2, 2)]

        def document(entries, count, root):
            run = O.node(89, value(2**63 - 1), value(1), value(count))
            pattern = O.node(86, O.sequence(entries), O.sequence([run]), value(root))
            return read_document(tree_document([pattern, pattern], 9), 9, Limits())

        graph = document(rows, 8, 3)
        logical, work = O.expand_application_document(graph, 46)
        literals = [O.node(77, value((2**63 - 1 + i + 2**63) % 2**64 - 2**63)) for i in range(8)]
        while len(literals) > 1:
            literals = [O.node(72, a, b) for a, b in zip(literals[::2], literals[1::2])]
        self.assertEqual((logical, work), ((literals[0], literals[0]), 46))
        with self.assertRaises(ValueError):
            O.expand_application_document(graph, 45)
        for entries, count, root in [(rows, 7, 3), (rows, 9, 3), ([hole, join(0, 1)], 8, 1),
                                     ([*rows, join(1, 1)], 8, 4)]:
            with self.subTest(count=count, root=root), self.assertRaises(ValueError):
                O.expand_application_document(document(entries, count, root), 1000)

    def test_repeated_application_heads_preserve_order_and_logical_limits(self):
        import artifact_binary_open as O
        from artifact_binary_reference import read_document, tree_document
        integer = lambda value: ('int', value)
        ctor = O.node(82, ('text', 'C:λ'), O.sequence([]))
        last = O.node(82, ('text', 'end'), O.sequence([]))
        tables = [O.node(87), ctor, O.node(88, integer(1), integer(0)), last]

        def graph(count):
            repeat = O.node(88, integer(2), integer(3), integer(count))
            run = O.node(89, integer(2**63 - 1), integer(1), integer(257))
            pattern = O.node(86, O.sequence([*tables, repeat]), O.sequence([run]), integer(4))
            return read_document(tree_document([pattern, pattern], 11), 11)

        expected = last
        for i in reversed(range(257)):
            value = (2**63 - 1 + i + 2**63) % 2**64 - 2**63
            expected = O.node(72, O.node(72, ctor, O.node(77, integer(value))), expected)
        canonical = tree_document([expected, expected], 8)
        old = read_document(canonical, 8)
        bound = sum(old.expanded_work[i] for i in old.roots)
        wire = graph(257)
        values, charged = O.expand_application_document(wire, bound, allow_ground=True, allow_spines=True)
        self.assertEqual((tree_document(values, 8), charged), (canonical, bound))
        with self.assertRaises(O.OpenPairError):
            O.expand_application_document(wire, bound, allow_ground=True)
        with self.assertRaises(O.OpenPairError):
            O.expand_application_document(wire, bound-1, allow_ground=True, allow_spines=True)
        for n in (-1, 0, 1, 256, 16384, 2**63 - 1):
            with self.subTest(n=n), self.assertRaises(O.OpenPairError):
                O.expand_application_document(graph(n), bound, allow_ground=True, allow_spines=True)

    def test_open_dependency_receipt_commits_to_public_contracts_only(self):
        import artifact_binary_open as O
        n, text, seq = O.node, O.string, O.sequence
        ty = n(44, text('Int'), seq([]))
        hidden = n(2, text('hidden'), ty)
        protected = n(2, text('hidden'), n(6))
        empty = n(220, *(seq([]) for _ in range(7)))

        def dep(identity, bindings, protections):
            return n(242, text(identity), seq([]), seq([text('D')]),
                     seq([]), seq([]), seq([]), seq([]), seq([]), seq([]),
                     seq(bindings), text(''), text('1' * 64), seq(protections), empty)

        name = n(31, ('int', 1), text('value'))
        body = n(75, name, n(77, ('int', 41)), n(82, text('()'), seq([])))
        owner = O.pack(['MLF-OPEN-GROUP-3', 'fixture', O.pack([O.pack(['raw', 'value'])])])
        fragment = n(401, text(owner), text('0-1'), seq([]), seq([]), body,
                     seq([name]), seq([]))
        # Independent wire fixture, not a claim that the synthetic stamp proves the body.
        for identity in ('ordinary', 'mlf:builtin-shared-haskell-v1:16'):
            full, public = dep(identity, [hidden], [protected]), dep(identity, [], [])
            root = list(O.fields(dep('fixture', [n(2, text('value'), ty)], []), 242, 14))
            root[1] = seq([n(3, text(identity), text('D.mlfci'), text('semantic'))])
            root = n(242, *root)
            root_hash = O.interface_association(root)
            full_hash, public_hash = map(O.interface_association, (full, public))
            self.assertNotEqual(full_hash, public_hash)
            current, wrong = ((public_hash, full_hash) if identity == 'ordinary'
                              else (full_hash, public_hash))

            def inspect(schema, dependency, digest):
                opened = [text(O.OPEN_FORMATS[schema]), text(O.compatibility_identity()),
                          text(O.pack([root_hash, digest])),
                          seq([n(2, text('value'), text(O.fingerprint(ty)))]),
                          seq([]), seq([fragment])]
                pair = O.repinned((O.tree_document([root], 3), b''), O.open_bytes(schema, opened))
                O.inspect_pair(pair, [O.tree_document([dependency], 3)])

            for schema in O.OPEN_FORMATS:
                with self.subTest(identity=identity, schema=schema):
                    inspect(schema, full, current)
                    with self.assertRaisesRegex(O.OpenPairError, 'interface association'):
                        inspect(schema, full, wrong)
                    # With no private rows the two digests are indistinguishable.
                    inspect(schema, public, public_hash)
                    if identity == 'ordinary':
                        changed = dep(identity, [n(2, text('hidden'), n(44, text('Bool'), seq([])))],
                                      [n(2, text('hidden'), n(7))])
                        inspect(schema, changed, current)

    def test_dependency_association_keeps_owned_exports_and_frontend_wrappers(self):
        import artifact_binary_open as O
        n, text, seq = O.node, O.string, O.sequence
        # Spell wire identities independently of the export projection under test.
        exported = ['module_c1_d_1z3azD2z3azzzz3bbz5z3azvalue0z3az',
                    'module_c1_d_1z3azD1z3azm6z3azmethod1z3azA',
                    'module_c1_d_1z3azD1z3azk14z3azfieldz2dzselector1z3azK',
                    'module_80_114_101_108_117_100_101_z_120_', 'mlfCallStack',
                    'newtype', 'default', 'strict']
        foreign = 'module_c1_d_1z3azF1z3azv5z3azvalue0z3az'
        entities = [n(189, text(owner), text(name), role) for owner, name, role in (
            ('D', 'zλ', n(180)), ('D', 'm', n(184, text('A'))),
            ('D', 'k', n(191, text('K'))), ('D', 'K', n(181)),
            ('Prelude', 'x', n(180)), ('MLF.Primitive', 'callStack', n(180)),
            ('F', 'v', n(180)))]
        frontend = n(220, seq([]), seq([]), seq([n(3, text('N'), text('N'), text('newtype'))]),
                     seq([]), seq([n(3, text('A'), text('m'), text('default'))]),
                     seq([n(3, text('K'), seq([n(7)]), text('strict'))]), seq([]))

        def iface(keys):
            bindings = seq(n(2, text(key), n(44, text('Int'), seq([]))) for key in keys)
            protections = seq(n(2, text(key), n(6)) for key in reversed(keys))
            return n(242, text('d'), seq([]), seq([text('D')]),
                     seq([n(2, text('D'), seq(entities))]), seq([]), seq([]), seq([]), seq([]),
                     seq([]), bindings, text(''), text('1' * 64), protections, frontend)
        complete = iface([foreign, *exported, 'hidden'])
        O.decoded(O.tree_document([complete], 3), 3, 'CrateInterfaceFields')
        expected = O.interface_association(iface(exported))
        self.assertEqual(O.dependency_association(complete), expected)
        self.assertEqual(O.dependency_association(iface(exported)), expected)
        self.assertNotEqual(O.interface_association(complete), expected)

    def test_flattened_binding_order_is_not_the_canonical_owner_order(self):
        import artifact_binary_open as O
        n, text, seq = O.node, O.string, O.sequence
        ty = n(44, text('Int'), seq([]))
        frontend = n(220, seq([]), seq([]), seq([]), seq([]), seq([]), seq([]), seq([]))
        names = {key: n(31, ('int', i), text(key)) for i, key in enumerate(('z', 'a'), 1)}

        def fragment(keys):
            body = n(82, text('()'), seq([]))
            for key in reversed(keys):
                body = n(75, names[key], n(77, ('int', 41)), body)
            # Canonical syntax only, not an authenticated native stamp.
            return n(401, text(O.compact_group_owner('fixture', keys)), text('0-1'),
                     seq([]), seq([]), body, seq(names[key] for key in keys), seq([]))

        def pair(schema, groups, order, stale=False):
            rows = seq(n(2, text(key), ty) for key in order)
            iface = n(242, text('fixture'), seq([]), seq([text('Main')]), seq([]), seq([]),
                      seq([]), seq([]), seq([]), seq([]), rows, text('z'), text(''), seq([]), frontend)
            refs = seq(n(2, text(key), text('0' * 64 if stale else O.fingerprint(ty)))
                       for key in sorted(names))
            opened = [text(O.OPEN_FORMATS[schema]), text(O.compatibility_identity()),
                      text(O.pack([O.interface_association(iface)])), refs, seq([]),
                      seq(fragment(group) for group in groups)]
            return O.repinned((O.tree_document([iface], 3), b''), O.open_bytes(schema, opened))

        for schema in (8, 9, 10, 11):
            for groups in (('z', 'a'), ('za',)):
                with self.subTest(schema=schema, groups=groups):
                    O.inspect_pair(pair(schema, groups, 'za'), [])
                    with self.assertRaisesRegex(O.OpenPairError, 'duplicate binding ownership: a'):
                        O.inspect_pair(pair(schema, groups, 'aaz'), [])
                    with self.assertRaisesRegex(O.OpenPairError, 'binding reference hash'):
                        O.inspect_pair(pair(schema, groups, 'az', stale=True), [])
                    with self.assertRaisesRegex(O.OpenPairError, 'ordered crate binding inventory'):
                        O.inspect_pair(pair(schema, groups, 'az'), [])

    def test_stamp_syntax_and_semantic_mutations_remain_distinct(self):
        import artifact_binary_open as O
        for value in ('0-0', '0-1', '2147483646-2147483628'):
            O.checked_stamp_syntax(value)
            changed = O.different_content_stamp(value)
            self.assertNotEqual(changed, value)
            O.checked_stamp_syntax(changed)
        for value in ('', '1', '-1-2', '+1-2', '01-2', '1-02', '1-2-forged',
                      '2147483647-0', '0-2147483629', '１-2', '1-2\n', '9' * 100 + '-0'):
            with self.subTest(value=value), self.assertRaises(O.OpenPairError):
                O.checked_stamp_syntax(value)
        n, text, seq = O.node, O.string, O.sequence
        ty = n(44, text('Int'), seq([]))
        name = n(31, ('int', 1), text('value'))
        empty_frontend = n(220, seq([]), seq([]), seq([]), seq([]), seq([]), seq([]), seq([]))
        interface = n(242, text('fixture'), seq([]), seq([text('Main')]),
                      seq([]), seq([]), seq([]), seq([]), seq([]), seq([]),
                      seq([n(2, text('value'), ty)]), text('value'), text(''), seq([]), empty_frontend)
        body = n(75, name, n(77, ('int', 41)), n(82, text('()'), seq([])))
        owner = O.pack(['MLF-OPEN-GROUP-3', 'fixture', O.pack([O.pack(['raw', 'value'])])])
        fragment = n(401, text(owner), text('0-1'), seq([]), seq([]), body,
                     seq([name]), seq([]))
        # Synthetic canonical syntax only: this stamp is not claimed to bind body.
        self.assertEqual(set(O.OPEN_FORMATS), {8, 9, 10, 11})
        for schema in (8, 9, 10, 11):
            opened = [text(O.OPEN_FORMATS[schema]), text(O.compatibility_identity()),
                      text(O.pack([O.interface_association(interface)])),
                      seq([n(2, text('value'), text(O.fingerprint(ty)))]), seq([]), seq([fragment])]
            pair = O.repinned((O.tree_document([interface], 3), b''), O.open_bytes(schema, opened))
            O.inspect_pair(pair, [])
            label, changed, diagnostic = O.content_stamp_mutation(pair)
            self.assertEqual(label, ('' if schema == 8 else f'schema{schema}-') + 'wrong-open-fragment-content-stamp')
            self.assertEqual(diagnostic, 'open crate fragment fingerprint mismatch')
            O.inspect_pair(changed, [])  # semantic authentication is NOT Python's claim
            _, _, changed_fields = O.open_document(changed[1])
            changed_fragment = list(O.fields(O.items(changed_fields[5])[0], 401, 7))
            self.assertEqual(O.text(changed_fragment[1]), '1-1')
            changed_fragment[1] = O.fields(fragment, 401, 7)[1]
            self.assertEqual(O.node(401, *changed_fragment), fragment)
            self.assertEqual(changed_fields[:5], tuple(opened[:5]))
            # Keep the current binder checks independent of the storage scheme.
            for keys, reason in [([n(31, ('int', 3), text(''))], 'invalid fragment binder name'),
                                 ([n(31, ('int', 1), text('value'))], 'overlapping parameter'),
                                 ([n(31, ('int', 3), text('value')), n(31, ('int', 4), text('value'))],
                                  'duplicate parameter binding')]:
                invalid = list(opened)
                broken = list(O.fields(fragment, 401, 7))
                broken[3] = seq(keys)
                invalid[5] = seq([n(401, *broken)])
                with self.assertRaisesRegex(O.OpenPairError, reason):
                    O.inspect_pair(O.repinned(pair, O.open_bytes(schema, invalid)), [])
            mutations = O.mutation_cases(pair)
            _, retired, why = next(row for row in mutations if row[0] == 'open-retired-schema7')
            self.assertEqual(why, 'unsupported open crate schema; rebuild object')
            self.assertEqual(retired, O.repinned(pair, O.tree_document(
                [n(430, text('MLF-OPEN-CRATE-1/checker-1'), *opened[1:])], 7)))
            with self.assertRaisesRegex(O.OpenPairError, '^unsupported open schema$'):
                O.inspect_pair(retired, [])
            with self.assertRaisesRegex(O.OpenPairError, '^unsupported fixture open schema$'):
                O.open_bytes(7, opened)
            stale = [(label, bad, reason) for label, bad, reason in mutations
                     if label.startswith('open-retired-') and label.endswith('-owner')]
            self.assertEqual({row[0] for row in stale},
                             {'open-retired-query-owner', 'open-retired-v1-owner', 'open-retired-v2-owner'})
            for label, bad, reason in stale:
                with self.subTest(schema=schema, label=label):
                    self.assertEqual(reason, 'open crate fragment owner mismatch')
                    with self.assertRaisesRegex(O.OpenPairError, '^open crate fragment owner mismatch$'):
                        O.inspect_pair(bad, [])
                    _, _, damaged = O.open_document(bad[1])
                    changed_owner = O.fields(O.items(damaged[5])[0], 401, 7)
                    self.assertNotEqual(changed_owner[0], O.fields(fragment, 401, 7)[0])
                    self.assertEqual(changed_owner[1:], O.fields(fragment, 401, 7)[1:])
                    self.assertEqual(damaged[:5], tuple(opened[:5]))
            malformed = next(row for row in mutations if row[0] == 'wrong-open-fragment-stamp')
            with self.assertRaisesRegex(O.OpenPairError, '^malformed open fragment stamp$'):
                O.inspect_pair(malformed[1], [])
            if schema == 8:
                altered_fields = list(O.fields(interface, 242, 14))
                altered_fields[13] = n(220, seq([]), seq([]),
                                       seq([n(3, text('Box'), text('Box'), text('wrap'))]),
                                       seq([]), seq([]), seq([]), seq([]))
                altered_iface = n(242, *altered_fields)
                altered_opened = list(opened)
                altered_opened[2] = text(O.pack([O.interface_association(altered_iface)]))
                altered_pair = O.repinned((O.tree_document([altered_iface], 3), b''),
                                          O.open_bytes(schema, altered_opened))
                with self.assertRaisesRegex(O.OpenPairError, 'retained audit changed complete interface semantics'):
                    O.compare_retained_audit(pair, altered_pair, [])
                closed_iface = n(242, *(list(O.fields(interface, 242, 14))[:11] +
                                        [text('closed-fp')] +
                                        list(O.fields(interface, 242, 14))[12:]))
                encoded = lambda s: ''.join(str(ord(c)) + '_' for c in s)
                unit_name = 'Query_' + encoded('fixture') + 'z_' + encoded('value')
                closed_unit = n(241, n(240, text(unit_name), seq([]), seq([]), seq([]), seq([]), seq([]),
                                       seq([n(2, text('value'), ty)]), text('unit-fp')),
                                n(84, seq([]), body))
                closed_pair = (O.tree_document([closed_iface], 3),
                               O.tree_document([n(243, n(6), closed_iface, seq([closed_unit]))], 4))
                with self.assertRaisesRegex(O.OpenPairError, 'complete companion interface content changed'):
                    O.compare_companion(closed_pair, altered_pair, [], altered_pair, (b'', b''),
                                        (b'', b''), (b'', b''))
                unit_body = 'let value = 41 in ()'
                unit_header = O.pack(['MLFI-4', unit_name, '', '', '', '', '', O.legacy_fingerprint(unit_body)])
                unit_record = O.pack(['', '', O.pack(['MLFF-2', unit_header, unit_body])])
                legacy_payload = O.pack(['', O.pack([unit_record])])
                legacy_mf = ['MLFCI-7', 'fixture', '', '', '', '', '', '', '', '', 'value',
                             O.legacy_fingerprint(legacy_payload), '', O.pack([''] * 7)]
                legacy_mf.append(O.legacy_fingerprint(O.pack(legacy_mf)))
                legacy_meta = O.pack(legacy_mf)
                legacy_obj = O.pack(['MLFCO-2', 'fixture', O.legacy_fingerprint(legacy_meta), legacy_payload])
                legacy_pair = (legacy_meta.encode('utf-8'), legacy_obj.encode('utf-8'))
                parsed_legacy = O.legacy_fingerprint_values(legacy_pair)
                self.assertEqual(parsed_legacy['identity'], 'fixture')
                self.assertEqual(len(parsed_legacy['units']), 1)
                O.verify_scalar_projection(legacy_pair, legacy_pair)
                changed_meta = O.resigned_scalar_metadata(legacy_pair)
                self.assertNotEqual(changed_meta[0], legacy_pair[0])
                self.assertNotEqual(changed_meta[1], legacy_pair[1])
                self.assertEqual(O.legacy_fingerprint_values(changed_meta), parsed_legacy)
                with self.assertRaisesRegex(O.OpenPairError, '^scalar metadata differs from Session witness$'):
                    O.verify_scalar_projection(changed_meta, legacy_pair)
                with self.assertRaisesRegex(O.OpenPairError, '^scalar object differs from Session witness$'):
                    O.verify_scalar_projection(legacy_pair, (legacy_pair[0], changed_meta[1]))
                mutated_legacy = O.legacy_fingerprint_mutations(legacy_pair)
                self.assertEqual(len(mutated_legacy), 4)
                for label, damaged_legacy, expected_err in mutated_legacy:
                    with self.subTest(legacy_mutation=label), self.assertRaisesRegex(O.OpenPairError, expected_err):
                        O.legacy_fingerprint_values(damaged_legacy)

    def test_retired_schemas_and_owners_require_all_three_actual_readers(self):
        expected = {backend + '-open-retired-' + variant
                    for backend in ('formal', 'shared-ghc', 'shared-native')
                    for variant in ('query-owner', 'v1-owner', 'v2-owner', 'schema7')}
        self.assertEqual({key for key in M.CONTROL_COMMANDS if '-open-retired-' in key}, expected)
        for name in expected:
            rows = self.complete_commands()
            with self.subTest(name=name), self.assertRaises(ValueError):
                M.require_control_commands([row for row in rows if row['name'] != name])
            next(row for row in rows if row['name'] == name)['exit_code'] = 1
            with self.subTest(name=name), self.assertRaises(ValueError):
                M.require_control_commands(rows)

    def test_both_stamp_schemas_require_all_three_actual_readers(self):
        expected = {backend + '-' + case
                    for backend in ('formal', 'shared-ghc', 'shared-native')
                    for case in ('wrong-open-fragment-stamp', 'wrong-open-fragment-content-stamp',
                                 'schema9-wrong-open-fragment-content-stamp', 'open-retired-schema7')}
        self.assertTrue(expected <= M.CONTROL_COMMANDS)
        for name in expected:
            rows = self.complete_commands()
            with self.subTest(name=name), self.assertRaises(ValueError):
                M.require_control_commands([row for row in rows if row['name'] != name])
            next(row for row in rows if row['name'] == name)['state'] = 'failed'
            with self.subTest(name=name), self.assertRaises(ValueError):
                M.require_control_commands(rows)

    def test_complete_source_closure(self):
        self.assertEqual(next(r['path'] for r in self.rows if r['module'] == 'Main'), str(self.fixture))
        for row in self.rows:
            self.assertEqual(row['sha256'], M.sha(Path(row['path'])))
            self.assertEqual(row['bytes'], Path(row['path']).stat().st_size)

    def test_specs_independent_decode(self):
        directory = Path('/fresh/binary gate/π😀')
        plan = M.native_crate_plan(self.rows, directory, SOURCE)
        names = ['mlf-foundation', 'mlf-language-core', 'mlf-frontend',
                 'mlf-xmlf', 'mlf-inference', 'mlf-crates', 'mlf-artifacts', 'fixture']
        self.assertEqual([p['name'] for p in plan], names)
        all_modules = [name for p in plan for name in p['modules']]
        self.assertEqual(sorted(all_modules), sorted(row['module'] for row in self.rows))
        self.assertEqual(len(all_modules), len(set(all_modules)))
        expected_dependencies = [[], names[:1], names[:2], names[:3], names[:4], names[:5],
                                 ['mlf-crates', 'mlf-foundation', 'mlf-frontend', 'mlf-language-core'],
                                 ['mlf-artifacts', 'mlf-crates', 'mlf-foundation', 'mlf-frontend', 'mlf-xmlf']]
        paths = {row['module']: row['path'] for row in self.rows}
        finished = {}
        for component, dependencies in zip(plan, expected_dependencies):
            name = component['name']
            prefix = directory / 'fixture' if name == 'fixture' else directory / name / 'unit'
            self.assertEqual(component['prefix'], str(prefix))
            fields = unpack(component['spec'])
            self.assertEqual(fields[:4], ['MLF-CRATE-1', 'artifact-binary-native-' + name,
                                         'Main' if name == 'fixture' else '', 'false'])
            self.assertEqual([unpack(x) for x in unpack(fields[4])],
                             [[module, paths[module]] for module in component['modules']])
            self.assertEqual(component['dependencies'], sorted(dependencies))
            self.assertEqual(unpack(fields[5]), [finished[dep] for dep in sorted(dependencies)])
            self.assertEqual(fields[6:], [str(directory / name / 'inference-cache'),
                                         str(directory / 'builtin/prelude')])
            finished[name] = str(prefix.with_suffix('.mlfci'))
        self.assertEqual(plan[-1]['modules'], ['Main'])
        self.assertEqual(paths['Main'], str(self.fixture))

    def test_specs_reject_wrong_owner(self):
        rows = copy.deepcopy(self.rows)
        row = next(r for r in rows if r['module'] == 'Bootstrap.ST')
        row['path'] = str(SOURCE / 'libraries/mlf-crates/Bootstrap/ST.hs')
        with self.assertRaisesRegex(ValueError, 'module declaration'):
            M.native_crate_plan(rows, Path('/fresh'), SOURCE)

    def test_specs_reject_unknown_import(self):
        rows = copy.deepcopy(self.rows)
        rows[0]['imports'].append('Missing.Module')
        with self.assertRaisesRegex(ValueError, 'outside authenticated closure'):
            M.native_crate_plan(rows, Path('/fresh'), SOURCE)

    def test_specs_reject_undeclared_dependency(self):
        rows = copy.deepcopy(self.rows)
        next(r for r in rows if r['module'] == 'Bootstrap.ST')['imports'].append('Bootstrap.CrateArtifact')
        with self.assertRaisesRegex(ValueError, 'undeclared native library dependency'):
            M.native_crate_plan(rows, Path('/fresh'), SOURCE)

    def manifest_mutation(self, mutate, expected):
        # Exercise the actual TOML/path admissions on a tiny owner-manifest tree.
        # Source hashes/headers are covered separately by the closure controls.
        with tempfile.TemporaryDirectory() as d:
            source = Path(d).resolve()
            manifests = {}
            for name in M.NATIVE_LIBRARIES:
                manifests[name] = tomllib.loads((SOURCE / 'libraries' / name / 'mlf.toml').read_text(encoding='utf-8'))
            rows = copy.deepcopy(self.rows)
            for row in rows:
                if row['module'] != 'Main':
                    row['path'] = str(source / Path(row['path']).relative_to(SOURCE))
            mutate(manifests, rows)
            for name, manifest in manifests.items():
                path = source / 'libraries' / name / 'mlf.toml'
                path.parent.mkdir(parents=True)
                manifest_toml.write(path, manifest)
            with self.assertRaisesRegex(ValueError, expected):
                M.native_crate_plan(rows, Path('/fresh'), source)

    def test_specs_reject_manifest_identity(self):
        def mutate(manifests, rows):
            manifests['mlf-crates']['name'] = 'different-owner'
        self.manifest_mutation(mutate, 'identity mismatch')

    def test_specs_reject_module_path(self):
        def mutate(manifests, rows):
            manifests['mlf-foundation']['library']['modules']['Bootstrap.ST'] = 'Bootstrap/Different.hs'
        self.manifest_mutation(mutate, 'module declaration')

    def test_specs_reject_external_dependency_path(self):
        def mutate(manifests, rows):
            manifests['mlf-crates']['dependencies']['mlf-foundation']['path'] = '/installed/mlf-foundation'
        self.manifest_mutation(mutate, 'local library owner')

    def test_specs_reject_dependency_cycle(self):
        def mutate(manifests, rows):
            manifests['mlf-foundation']['dependencies'] = {'mlf-crates': {'path': '../mlf-crates'}}
            next(r for r in rows if r['module'] == 'Bootstrap.ST')['imports'].append('Bootstrap.CrateArtifact')
        self.manifest_mutation(mutate, 'cyclic native library dependencies')

    def test_scalar_field_roundtrip(self):
        values = ['', 'a:b', 'π😀', 'space path']
        self.assertEqual(unpack(M.crate_fields(values)), values)

    def test_field_rejects_nul(self):
        with self.assertRaises(ValueError): M.crate_fields(['a\0b'])

    def test_field_rejects_surrogate(self):
        with self.assertRaises(ValueError): M.crate_fields(['\ud800'])

    def test_field_rejects_nonstring(self):
        with self.assertRaises(ValueError): M.crate_fields([1])

    def test_spec_rejects_omission(self):
        with self.assertRaises(ValueError): M.native_crate_plan(self.rows[:-1], Path('/fresh'), SOURCE)

    def test_spec_rejects_reordering(self):
        with self.assertRaises(ValueError): M.native_crate_plan(list(reversed(self.rows)), Path('/fresh'), SOURCE)

    def test_manifest_rejects_duplicate(self):
        m = copy.deepcopy(self.manifest); m['modules'].append(m['modules'][0])
        with self.assertRaises(ValueError): M.native_source_closure(SOURCE, self.fixture, m)

    def test_manifest_rejects_escape(self):
        m = copy.deepcopy(self.manifest); m['modules'][0]['path'] = '../outside.hs'
        with self.assertRaises(ValueError): M.native_source_closure(SOURCE, self.fixture, m)

    def test_manifest_rejects_absolute(self):
        m = copy.deepcopy(self.manifest); m['modules'][0]['path'] = '/outside.hs'
        with self.assertRaises(ValueError): M.native_source_closure(SOURCE, self.fixture, m)

    def test_manifest_rejects_missing_dependency(self):
        m = copy.deepcopy(self.manifest)
        m['modules'] = [r for r in m['modules'] if r['module'] != 'Bootstrap.CrateArtifact']
        with self.assertRaises(ValueError): M.native_source_closure(SOURCE, self.fixture, m)

    def bad_fixture(self, text):
        with tempfile.TemporaryDirectory() as d:
            p = Path(d) / 'Main.hs'; p.write_text(text)
            with self.assertRaises(ValueError): M.native_source_closure(SOURCE, p, self.manifest)

    def test_fixture_rejects_wrong_header(self):
        self.bad_fixture(self.fixture.read_text().replace('module Main where', 'module Wrong where', 1))

    def test_fixture_rejects_unknown_import(self):
        self.bad_fixture(self.fixture.read_text().replace('  import MLF.Primitive;', '  import Missing.Module;'))

    def test_fixture_rejects_reduced_scope(self):
        with tempfile.TemporaryDirectory() as d:
            fixture = Path(d).resolve() / 'Main.hs'
            fixture.write_text('module Main where {\n import MLF.Primitive;\n main = return ();\n}\n')
            rows = M.native_source_closure(SOURCE, fixture, self.manifest)
            self.assertEqual([row['module'] for row in rows], ['Main'])
            with self.assertRaisesRegex(ValueError, '^native library coverage mismatch$'):
                M.native_crate_plan(rows, fixture.parent, SOURCE)

    def complete_commands(self):
        return [{'name': name, 'state': 'passed',
                 'exit_code': 1 if name in M.CONTROL_REJECTIONS else 0}
                for name in sorted(M.CONTROL_COMMANDS)]

    def test_complete_control_inventory(self):
        self.assertEqual(len(M.CONTROL_COMMANDS), 176)
        self.assertEqual(len(M.CONTROL_REJECTIONS), 28)
        self.assertIn('shared-native-public-pair-closed', M.CONTROL_COMMANDS)
        self.assertIn('formal-corrupt-4', M.CONTROL_COMMANDS)
        self.assertEqual(len(M.require_control_commands(self.complete_commands())), 176)

    def test_retired_transports_require_negative_process_status(self):
        pairs = {f'distribution-retired-{phase}-{kind}'
                 for kind in ('all-text', 'text-text', 'text-binary', 'binary-text')
                 for phase in ('pack', 'unpack', 'formal')}
        self.assertTrue(pairs <= M.CONTROL_REJECTIONS)
        for name in sorted(pairs | {'distribution-retired-text-envelope', 'distribution-retired-envelope-current-payload',
                                    'distribution-retired-body-sha-priority'}):
            with self.subTest(name=name):
                row = {'name': name, 'state': 'passed', 'exit_code': 1}
                self.assertEqual(M.require_control_commands([row], name), [name])
                with self.assertRaisesRegex(ValueError, 'fixed exit-status oracle'):
                    M.require_control_commands([dict(row, exit_code=0)], name)

    def test_retired_pairs_reach_self_checked_refusals(self):
        for branch in ('formal', 'shared-ghc', 'shared-native'):
            for kind in ('text-text', 'text-binary', 'binary-text'):
                name = f'{branch}-retired-{kind}'
                with self.subTest(name=name):
                    row = {'name': name, 'state': 'passed', 'exit_code': 0}
                    self.assertEqual(M.require_control_commands([row], name), [name])
                    with self.assertRaisesRegex(ValueError, 'fixed exit-status oracle'):
                        M.require_control_commands([dict(row, exit_code=1)], name)

    def test_controls_reject_omitted_materialization(self):
        rows = [row for row in self.complete_commands() if row['name'] != 'release-materialize-warm']
        with self.assertRaises(ValueError): M.require_control_commands(rows)

    def test_controls_reject_duplicate(self):
        rows = self.complete_commands()
        with self.assertRaises(ValueError): M.require_control_commands(rows + rows[:1])

    def test_controls_reject_unknown_stage(self):
        rows = self.complete_commands(); rows[0]['name'] = 'unreviewed-stage'
        with self.assertRaises(ValueError): M.require_control_commands(rows)

    def test_controls_reject_unchecked_failure(self):
        rows = self.complete_commands(); rows[0]['state'] = 'failed'
        with self.assertRaises(ValueError): M.require_control_commands(rows)

    def test_controls_require_actual_negative_exit(self):
        rows = self.complete_commands()
        next(row for row in rows if row['name'] == 'release-forged-current')['exit_code'] = 0
        with self.assertRaises(ValueError): M.require_control_commands(rows)

    def test_controls_keep_self_checked_rejections_successful(self):
        rows = self.complete_commands()
        next(row for row in rows if row['name'] == 'formal-corrupt-4')['exit_code'] = 1
        with self.assertRaises(ValueError): M.require_control_commands(rows)

    def test_cold_query_accepts_fresh(self):
        M.require_cold_queries({'groups': [{'cached': False}], 'inferred_groups': 1, 'reused_groups': 0})

    def test_cold_query_rejects_empty(self):
        with self.assertRaises(ValueError): M.require_cold_queries({'groups': [], 'inferred_groups': 0, 'reused_groups': 0})

    def test_cold_query_rejects_reuse(self):
        with self.assertRaises(ValueError): M.require_cold_queries({'groups': [{'cached': True}], 'inferred_groups': 1, 'reused_groups': 0})

    def test_cold_query_rejects_bool_count(self):
        with self.assertRaises(ValueError): M.require_cold_queries({'groups': [{'cached': False}], 'inferred_groups': True, 'reused_groups': 0})

    def test_cold_query_rejects_missing_cached(self):
        with self.assertRaises(ValueError): M.require_cold_queries({'groups': [{}], 'inferred_groups': 1, 'reused_groups': 0})

    def test_cold_query_rejects_count_mismatch(self):
        with self.assertRaises(ValueError): M.require_cold_queries({'groups': [{'cached': False}], 'inferred_groups': 2, 'reused_groups': 0})


if __name__ == '__main__':
    unittest.main(argv=[__file__, *rest])
