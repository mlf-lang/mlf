#!/usr/bin/env python3
"""Small independent comparator controls. Native-proof failures also run in CI.

Synthetic checksums/receipts below stand for the required native-helper
precondition. They do not purport to be native-admitted artifacts.
"""
import copy
import hashlib
import unittest
import open_file_comparison as C

N, S, L = C.node, C.string, C.sequence
I = lambda value: ('int', value)
X = lambda identity, hint: N(31, I(identity), S(hint))
TY = N(44, S('Int'), L([]))
UNIT = N(82, S('()'), L([]))

def iface(checksum):
    data = N(26, S('Box'), L([S('a')]), L([N(25, S('Box'), L([N(20, S('a'))]))]))
    return N(242, S('fixture'), L([]), L([S('Main')]), L([]), L([]),
             L([]), L([]), L([]), L([data]),
             L([N(2, S('main'), TY), N(2, S('unused'), TY)]),
             S('main'), S(checksum), L([]),
             N(220, L([]), L([]), L([]), L([]), L([]), L([]), L([])))

def linked(one=101, two=102):
    return N(84, L([]), N(75, X(one, 'main'), N(77, I(7)),
                 N(75, X(two, 'unused'), N(70, X(one, 'main')), N(70, X(one, 'main')))))

def owner(member):
    return C.pack(['MLF-OPEN-GROUP-3', 'fixture', C.pack([C.pack(['raw', member])])])


def query(member):
    encode = lambda value: ''.join(str(ord(ch)) + '_' for ch in value)
    return 'Query_' + encode('fixture') + 'z_' + encode(member)


def fixture():
    ci = iface('native-vetted-closed-checksum')
    explicit = N(27, S('Box'), L([N(2, S('a'), N(10))]),
                 L([N(25, S('Box'), L([N(20, S('a'))]))]))
    units, fragments = [], []
    for member, own, value, params, uses in [
            ('main', X(1, 'main'), N(77, I(7)), [], []),
            ('unused', X(2, 'unused'), N(70, X(3, 'main')), [X(3, 'main')], [X(3, 'main')])]:
        body = N(75, own, value, UNIT)
        closed = body
        for parameter in reversed(params):
            closed = N(71, parameter, TY, closed)
        header = N(240, S(query(member)), L([]), L([]), L([explicit]), L([]), L([]),
                   L([N(2, C.fields(own, 31, 2)[1], TY)]), S('native-vetted-fragment-checksum'))
        units.append(N(241, header, N(84, L([explicit]), closed)))
        fragments.append(N(401, S(owner(member)), S('native-audited-receipt'), L([S('Box')]),
                           L(params), body, L([own]), L(uses)))
    simple = C.items(C.fields(ci, 242, 14)[8])[0]
    package = (S('MLF-OPEN-CRATE-2/checker-1'), S(C.compatibility_identity()),
        S(C.pack([C.interface_association(ci)])),
        L([N(2, S(key), S(C.fingerprint(TY))) for key in ['main', 'unused']]),
        L([N(2, S('Box'), S(C.fingerprint(C.declaration_hash_value(simple))))]), L(fragments))
    old = {'.mlfci': C.tree_document([ci], 3),
           '.mlfco': C.tree_document([N(243, N(6), ci, L(units))], 4)}
    opened = refresh(package)
    return {'closed_files': old, 'open_files': opened, 'dependency_interfaces': [],
            'audited_open_files': dict(opened),
            'closed_linked_bytes': C.tree_document([linked()], 6),
            'open_linked_bytes': C.tree_document([linked(111, 112)], 6)}

def refresh(fs, interface=None):
    # Independently authored current framing; the adapter is not the writer.
    fragments = C.items(fs[5])
    raw = C.tree_document([N(432, *fs[:5], I(len(fragments))), *fragments], 8)
    return paired(raw, interface)


def paired(raw, interface=None):
    interface = iface('') if interface is None else interface
    fields = list(C.fields(interface, 242, 14))
    fields[11] = S(hashlib.sha256(raw).hexdigest())
    return {'.mlfco': raw, '.mlfci': C.tree_document([N(242, *fields)], 3)}

def fixture_package(raw):
    roots = C.read_document(raw, 8).values()
    header = C.fields(roots[0], 432, 6)
    return (*header[:5], L(roots[1:]))


def retired_pair():
    package = fixture_package(fixture()['open_files']['.mlfco'])
    old = N(430, S('MLF-OPEN-CRATE-1/checker-1'), *package[1:])
    return paired(C.tree_document([old], 7))


def compare_current(closed_files, open_files, dependency_interfaces, audited_open_files,
                    closed_linked_bytes, open_linked_bytes, entry_selection=False):
    # Only this test synthesizes an explicit checked-closed companion.
    # The production gate always consumes a frozen semantic reference.
    try:
        C.require(set(closed_files) == {'.mlfci', '.mlfco'}, 'complete exact artifact file inventory')
        ci = C.decoded(closed_files['.mlfci'], 3, 'CrateInterfaceFields')
        closed = C.fields(C.decoded(closed_files['.mlfco'], 4, 'CrateObjectFields'), 243, 3)
        C.require(closed[0] == N(6), 'expected current closed family')
        C.require(closed[1] == ci, 'closed embedded/paired interface mismatch')
        semantic = C.portable_interface(ci)
        wanted = list(C.fields(ci))
        actual = list(C.fields(C.decoded(open_files['.mlfci'], 3)))
        C.require(wanted[:11] + wanted[12:] == actual[:11] + actual[12:],
                  'complete interface content changed')
        linked_term = C.decoded(closed_linked_bytes, 6, 'XTerm')
        return C.compare_semantics(semantic, C.items(closed[2]), linked_term, open_files,
                                   dependency_interfaces, audited_open_files, open_linked_bytes,
                                   entry_selection=entry_selection)
    except C.Invalid as error:
        raise C.ComparisonError(str(error)) from error

def mutate(data, callback, audit=True):
    result = copy.deepcopy(data)
    root = list(fixture_package(result['open_files']['.mlfco']))
    callback(root)
    result['open_files'] = refresh(root)
    if audit:
        result['audited_open_files'] = dict(result['open_files'])
    return result

class ComparatorControls(unittest.TestCase):
    def setUp(self):
        self.data = fixture()
    def rejects(self, data, message=None):
        with self.assertRaises(C.ComparisonError) as error:
            compare_current(**data)
        if message:
            self.assertIn(message, str(error.exception))
    def test_own_artifacts_reject_dependency_only_primitive_codes(self):
        self.assertEqual(C._typed.SCHEMAS['Primitive'], {32: ('PrimitiveCode',)})
        for code in (132, 133):
            raw = C.tree_document([N(81, N(32, I(code)), L([]))], 6)
            with self.assertRaisesRegex(C.Invalid, 'closed primitive ABI'):
                C.decoded(raw, 6, 'XTerm')
            data = copy.deepcopy(self.data)
            data['closed_linked_bytes'] = raw
            data['open_linked_bytes'] = raw
            with self.assertRaisesRegex(C.ComparisonError, 'closed primitive ABI'):
                compare_current(**data)
        allowed = C.tree_document([N(81, N(32, I(131)), L([]))], 6)
        C.decoded(allowed, 6, 'XTerm')


    def test_positive_complete_private_body_and_linked_alpha(self):
        result = compare_current(**self.data)
        self.assertEqual(result['fragment_count'], 2)
        self.assertEqual(result['open_wire_schema'], 8)
        self.assertEqual(result['comparison'], 'frozen-semantic-to-8')
        self.assertTrue(result['all_original_fragment_bodies_exact'])
        self.assertEqual(result['linked']['changed_identity_pairs'], [(101,111),(102,112)])
        self.assertEqual([g['all_star_representation_pairs'] for g in result['groups']], [1,1])

    def test_rejects_frontend_metadata_divergence(self):
        data = copy.deepcopy(self.data)
        package = fixture_package(data['open_files']['.mlfco'])
        altered_fields = list(C.fields(C.decoded(data['open_files']['.mlfci'], 3), 242, 14))
        altered_fields[13] = N(220, L([]), L([]), L([N(3, S('Box'), S('Box'), S('wrap'))]),
                               L([]), L([]), L([]), L([]))
        altered_iface = N(242, *altered_fields)
        package_fields = list(package)
        package_fields[2] = S(C.pack([C.interface_association(altered_iface)]))
        data['open_files'] = refresh(package_fields, altered_iface)
        data['audited_open_files'] = dict(data['open_files'])
        self.rejects(data, 'complete interface content changed')
    def test_positive_external_scheme_alpha_and_negative_capture(self):
        v = lambda x: N(30, I(x))
        a = N(46, v(4), N(41), N(43, N(40,v(4)), N(40,v(4))))
        b = N(46, v(0), N(41), N(43, N(40,v(0)), N(40,v(0))))
        self.assertTrue(C.type_alpha(a,b))
        bad = N(46, v(0), N(41), N(43, N(40,v(4)), N(40,v(0))))
        self.assertFalse(C.type_alpha(a,bad))
        # Forall's bound is outside the new binder scope.
        a = N(46,v(4),N(40,v(8)),N(40,v(4)))
        b = N(46,v(0),N(40,v(8)),N(40,v(0)))
        self.assertTrue(C.type_alpha(a,b))
        self.assertFalse(C.type_alpha(a,N(46,v(0),N(40,v(0)),N(40,v(0)))))
    def test_entry_selection_omits_only_unreachable_stored_group(self):
        data = copy.deepcopy(self.data)
        data['open_linked_bytes'] = C.tree_document([
            N(84, L([]), N(75, X(111, 'main'), N(77, I(7)), N(70, X(111, 'main'))))], 6)
        result = compare_current(**data, entry_selection=True)
        self.assertEqual(result['entry_selection']['selected_groups'], [owner('main')])
        self.assertEqual(result['entry_selection']['omitted_groups'], [owner('unused')])
        self.assertEqual(result['entry_selection']['omitted_declarations'], ['unused'])
        self.assertTrue(result['all_original_fragment_bodies_exact'])
        # Keeping the unreachable binding or dropping the required entry both fail.
        with self.assertRaises(C.ComparisonError):
            compare_current(**self.data, entry_selection=True)
        data['open_linked_bytes'] = C.tree_document([N(84, L([]), N(70, X(111, 'main')))], 6)
        with self.assertRaises(C.ComparisonError):
            compare_current(**data, entry_selection=True)

    def test_selection_live_dependency_and_swapped_owner_rejected(self):
        own, imported, other = X(1, 'main'), X(3, 'unused'), X(2, 'unused')
        main = N(401, S('g-main'), S('receipt'), L([]), L([imported]),
                 N(75, own, N(70, imported), UNIT), L([own]), L([imported]))
        dependency = N(401, S('g-unused'), S('receipt'), L([]), L([]),
                       N(75, other, N(77, I(7)), UNIT), L([other]), L([]))
        linked = N(75, X(102, 'unused'), N(77, I(7)),
                   N(75, X(101, 'main'), N(70, X(102, 'unused')), N(70, X(101, 'main'))))
        selected, report = C.select_original_linked(linked, [main, dependency], 'main')
        self.assertEqual(selected, linked)
        self.assertEqual(report['omitted_groups'], [])
        dropped = N(75, X(101, 'main'), N(70, X(102, 'unused')), N(70, X(101, 'main')))
        with self.assertRaises(C.ComparisonError):
            C.linked_equal(selected, dropped)
        fs = list(C.fields(dependency, 401, 7));fs[5] = L([own])
        with self.assertRaisesRegex(C.ComparisonError, 'owned binders'):
            C.select_original_linked(linked, [main, N(401, *fs)], 'main')
        fs = list(C.fields(main, 401, 7));fs[6] = L([])
        with self.assertRaisesRegex(C.ComparisonError, 'lexical used inventory'):
            C.select_original_linked(linked, [N(401, *fs), dependency], 'main')

    def test_selection_preserves_local_shadowing_and_rhs_structure(self):
        own, other, local = X(1, 'main'), X(2, 'unused'), X(3, 'unused')
        rhs = N(75, local, N(77, I(7)), N(70, local))
        main = N(401, S('g-main'), S('receipt'), L([]), L([]),
                 N(75, own, rhs, UNIT), L([own]), L([]))
        unused = N(401, S('g-unused'), S('receipt'), L([]), L([]),
                   N(75, other, N(77, I(9)), UNIT), L([other]), L([]))
        linked = N(75, X(101, 'main'), rhs,
                   N(75, X(102, 'unused'), N(77, I(9)), N(70, X(101, 'main'))))
        selected, report = C.select_original_linked(linked, [main, unused], 'main')
        self.assertEqual(selected, N(75, X(101, 'main'), rhs, N(70, X(101, 'main'))))
        self.assertEqual(report['omitted_groups'], ['g-unused'])
        wrong = N(75, X(101, 'main'), N(77, I(7)), N(70, X(101, 'main')))
        with self.assertRaises(C.ComparisonError):
            C.linked_equal(selected, wrong)
        with self.assertRaisesRegex(C.ComparisonError, 'actual declared entry'):
            C.select_original_linked(linked, [main, unused], 'unused')

    def test_wrong_binary_family(self):
        data = copy.deepcopy(self.data)
        roots = C.read_document(data['open_files']['.mlfco'], 8).values()
        data['open_files'] = paired(C.tree_document(roots, 4))
        data['audited_open_files'] = dict(data['open_files'])
        self.rejects(data)
    def test_wrong_declared_family(self):
        self.rejects(mutate(self.data,lambda root:root.__setitem__(0,S('wrong-family'))),'family')
    def test_wrong_compiler_identity(self):
        self.rejects(mutate(self.data,lambda root:root.__setitem__(1,S('0'*64))),'compatibility')
    def test_private_same_type_body_changed_even_with_matching_audit(self):
        def change(root):
            entries = list(C.items(root[5]))
            fragment = list(C.fields(entries[1],401,7))
            body = list(C.fields(fragment[4],75,3))
            body[1] = N(77,I(8))
            fragment[4] = N(75,*body)
            fragment[6] = L([])
            entries[1] = N(401,*fragment)
            root[5] = L(entries)
        self.rejects(mutate(self.data,change),'body changed')
    def test_interface_content_changed(self):
        data = copy.deepcopy(self.data)
        root = fixture_package(data['open_files']['.mlfco'])
        fields = list(C.fields(C.decoded(data['open_files']['.mlfci'],3),242,14))
        fields[2] = L([S('Other')])
        data['open_files'] = refresh(root, N(242, *fields))
        data['audited_open_files'] = dict(data['open_files'])
        self.rejects(data,'interface content')
    def test_ownership_changed(self):
        def change(root):
            entries=list(C.items(root[5])); fs=list(C.fields(entries[1],401,7))
            fs[5]=L([X(9,'unused')]);entries[1]=N(401,*fs);root[5]=L(entries)
        self.rejects(mutate(self.data,change),'owned binder')
    def test_duplicate_group(self):
        def change(root):
            es=list(C.items(root[5]));root[5]=L([es[0],es[0]])
        self.rejects(mutate(self.data,change))
    def test_reordered_groups(self):
        self.rejects(mutate(self.data,lambda root:root.__setitem__(5,L(reversed(C.items(root[5]))))),
                     'ordered fragment')
    def test_reordered_interface_rows_with_consistent_pairs(self):
        # Change both interfaces, their association and the paired object SHA,
        # leaving fragment exports and linked terms unchanged. Mirror the
        # rebuilt bytes in the synthetic audit so it cannot mask the order test.
        def reorder(duplicate=False, stale=False):
            data = copy.deepcopy(self.data)
            closed = data['closed_files']
            ci = C.decoded(closed['.mlfci'], 3, 'CrateInterfaceFields')
            fields = list(C.fields(ci, 242, 14))
            rows = list(reversed(C.items(fields[9])))
            fields[9] = L(rows[:1] + rows if duplicate else rows)
            changed = N(242, *fields)
            family, _, units = C.fields(C.decoded(closed['.mlfco'], 4, 'CrateObjectFields'), 243, 3)
            closed['.mlfci'] = C.tree_document([changed], 3)
            closed['.mlfco'] = C.tree_document([N(243, family, changed, units)], 4)
            package = list(fixture_package(data['open_files']['.mlfco']))
            package[2] = S(C.pack([C.interface_association(changed)]))
            if stale:
                refs = list(C.items(package[3]))
                refs[0] = N(2, C.fields(refs[0], 2, 2)[0], S('0' * 64))
                package[3] = L(refs)
            data['open_files'] = refresh(package, changed)
            data['audited_open_files'] = dict(data['open_files'])
            return data

        compare_current(**self.data)
        self.rejects(reorder(duplicate=True), 'duplicate binding ownership: unused')
        self.rejects(reorder(stale=True), 'binding reference hash mismatch')
        unaudited = reorder()
        unaudited['audited_open_files'] = self.data['audited_open_files']
        self.rejects(unaudited, 'native audited rebuild differs')
        self.rejects(reorder(), 'ordered crate binding inventory')

    def test_binding_reference_hash(self):
        def change(root):
            refs=list(C.items(root[3]));k,_=C.fields(refs[0],2,2);refs[0]=N(2,k,S('0'*64));root[3]=L(refs)
        self.rejects(mutate(self.data,change),'reference hash')
    def test_datatype_reference_hash(self):
        def change(root):
            refs=list(C.items(root[4]));k,_=C.fields(refs[0],2,2);refs[0]=N(2,k,S('0'*64));root[4]=L(refs)
        self.rejects(mutate(self.data,change),'reference hash')
    def test_reference_order_and_duplicate(self):
        for transform in [lambda xs:list(reversed(xs)),lambda xs:[xs[0],xs[0]]]:
            self.rejects(mutate(self.data,lambda root:root.__setitem__(3,L(transform(C.items(root[3]))))),
                         'reference order/duplicate')
    def test_interface_association(self):
        self.rejects(mutate(self.data,lambda root:root.__setitem__(2,S('changed'))),'association')
    def test_receipt_with_recomputed_outer_sha_requires_real_audit(self):
        negative = C.make_current_negatives(self.data['open_files'])[0]
        data = copy.deepcopy(self.data); data['open_files'] = negative['files']
        self.rejects(data,'audited rebuild')
        self.assertEqual(negative['expected_helper_exit'],1)
        self.assertEqual(negative['required_error_fragment'], 'open crate fragment fingerprint mismatch')
    def test_used_inventory_with_recomputed_sha_and_matching_audit(self):
        negative = C.make_current_negatives(self.data['open_files'])[1]
        data = copy.deepcopy(self.data); data['open_files'] = negative['files']
        data['audited_open_files']=dict(data['open_files'])
        self.rejects(data,'used-name inventory')
        self.assertEqual(negative['expected_helper_exit'],0)
    def test_checked_closed_companion_requires_current_mode_and_paired_metadata(self):
        ci = C.decoded(self.data['closed_files']['.mlfci'], 3)
        co = list(C.fields(C.decoded(self.data['closed_files']['.mlfco'], 4), 243, 3))
        self.assertEqual(co[1], ci)
        for index, value, reason in [(0, N(7), 'expected current closed family'),
                                     (1, iface('different'), 'embedded/paired interface mismatch')]:
            data = copy.deepcopy(self.data)
            updated = list(co)
            updated[index] = value
            data['closed_files']['.mlfco'] = C.tree_document([N(243, *updated)], 4)
            self.rejects(data, reason)
    def test_nonstar_declaration_is_not_erased(self):
        simple=C.items(C.fields(iface('x'),242,14)[8])[0]
        fs=list(C.fields(simple,26,3));fs[1]=L([N(2,S('a'),N(11,N(10),N(10)))])
        with self.assertRaises(C.ComparisonError):
            C.same_declaration(simple,N(27,*fs))
    def test_linked_capture_or_wrong_use(self):
        data=copy.deepcopy(self.data)
        wrong=N(84,L([]),N(75,X(111,'main'),N(77,I(7)),
                    N(75,X(112,'unused'),N(70,X(112,'main')),N(70,X(111,'main')))))
        data['open_linked_bytes']=C.tree_document([wrong],6)
        self.rejects(data)
    def test_linked_free_renaming_rejected(self):
        with self.assertRaises(C.ComparisonError):
            C.linked_equal(N(70,X(1,'free')),N(70,X(2,'free')))
    def test_linked_noninjective_rejected(self):
        data=copy.deepcopy(self.data);data['open_linked_bytes']=C.tree_document([linked(111,111)],6)
        self.rejects(data,'injective')
    def test_linked_type_or_computation_change_rejected(self):
        with self.assertRaises(C.ComparisonError):
            C.linked_equal(N(74,N(77,I(1)),N(58,N(50),N(55))),
                           N(74,N(77,I(1)),N(58,N(55),N(50))))
    def test_linked_bound_tyvar_alpha_renaming_accepted(self):
        TV = lambda v: N(30, I(v))
        V = lambda v: N(40, TV(v))
        BOT = N(41)
        def poly_term(outer_v, inner_v, name_base):
            x = X(name_base, 'x')
            f = X(name_base + 1, 'f')
            y = X(name_base + 2, 'y')
            alt = N(92, N(91, N(4)), N(70, x))
            body = N(
                76,
                L([N(3, f, N(43, V(outer_v), V(outer_v)),
                     N(74, N(70, f), N(58, N(53, N(51, V(outer_v))), N(52, TV(outer_v)))))]),
                N(83,
                  N(72, N(82, S('Box'), L([V(outer_v)])), N(70, x)),
                  V(outer_v),
                  L([alt])),
            )
            inner = N(73, TV(inner_v), V(outer_v),
                      N(71, y, N(46, TV(inner_v), BOT, N(43, V(outer_v), V(inner_v))),
                        N(70, y)))
            return N(73, TV(outer_v), BOT,
                     N(71, x, V(outer_v), N(72, inner, body)))
        res = C.linked_equal(poly_term(6, 7, 10), poly_term(0, 1, 20))
        self.assertTrue(res['all_other_typed_structure_exact'])
        self.assertTrue(res['lexical_binding_correspondence'])
        # Symmetric lexical inner shadowing of the same active XTyVar pair.
        shadow_l = N(73, TV(6), BOT, N(73, TV(6), BOT, N(71, X(1, 'x'), V(6), N(70, X(1, 'x')))))
        shadow_r = N(73, TV(0), BOT, N(73, TV(0), BOT, N(71, X(2, 'x'), V(0), N(70, X(2, 'x')))))
        C.linked_equal(shadow_l, shadow_r)
        # XOuter binds its own XTyVar inside its inner computation.
        outer_l = N(74, N(77, I(1)), N(54, TV(9), N(52, TV(9))))
        outer_r = N(74, N(77, I(1)), N(54, TV(2), N(52, TV(2))))
        C.linked_equal(outer_l, outer_r)
    def test_linked_tyvar_free_capture_collision_and_bound_rejected(self):
        TV = lambda v: N(30, I(v))
        V = lambda v: N(40, TV(v))
        BOT = N(41)
        # Free XTyVar renaming rejected.
        with self.assertRaises(C.ComparisonError):
            C.linked_equal(N(71, X(1, 'x'), V(6), N(70, X(1, 'x'))),
                           N(71, X(1, 'x'), V(0), N(70, X(1, 'x'))))
        # Free XTyVar captured by an in-scope bound XTyVar rejected.
        with self.assertRaises(C.ComparisonError):
            C.linked_equal(N(73, TV(6), BOT, N(71, X(1, 'x'), V(9), N(70, X(1, 'x')))),
                           N(73, TV(9), BOT, N(71, X(1, 'x'), V(9), N(70, X(1, 'x')))))
        # Two distinct outer active bindings colliding on one target XTyVar rejected.
        with self.assertRaises(C.ComparisonError):
            C.linked_equal(
                N(73, TV(6), BOT, N(73, TV(7), BOT, N(71, X(1, 'x'), V(7), N(70, X(1, 'x'))))),
                N(73, TV(0), BOT, N(73, TV(0), BOT, N(71, X(1, 'x'), V(0), N(70, X(1, 'x'))))),
            )
        # Bound of XTypeAbs evaluated in outer scope (must not see the binder it introduces).
        with self.assertRaises(C.ComparisonError):
            C.linked_equal(
                N(73, TV(6), V(6), N(77, I(1))),
                N(73, TV(0), V(0), N(77, I(1))),
            )
        # Bound mismatch rejected.
        with self.assertRaises(C.ComparisonError):
            C.linked_equal(
                N(73, TV(6), BOT, N(71, X(1, 'x'), V(6), N(70, X(1, 'x')))),
                N(73, TV(0), TY, N(71, X(1, 'x'), V(0), N(70, X(1, 'x')))),
            )
        # Non-XTyVar structural difference inside XTypeAbs rejected.
        with self.assertRaises(C.ComparisonError):
            C.linked_equal(
                N(73, TV(6), BOT, N(82, S('Box'), L([V(6)]))),
                N(73, TV(0), BOT, N(82, S('Cell'), L([V(0)]))),
            )
        # Unknown type/computation tags rejected rather than silently accepted.
        with self.assertRaises(C.ComparisonError):
            C.linked_equal(N(71, X(1, 'x'), N(49), N(70, X(1, 'x'))),
                           N(71, X(1, 'x'), N(49), N(70, X(1, 'x'))))
        with self.assertRaises(C.ComparisonError):
            C.linked_equal(N(74, N(77, I(1)), N(59)),
                           N(74, N(77, I(1)), N(59)))
    def test_linked_ieee_bits_exact(self):
        with self.assertRaises(C.ComparisonError):
            C.linked_equal(N(78,('bits',0)),N(78,('bits',1<<63)))
    def test_input_trailing_byte_rejected(self):
        data=copy.deepcopy(self.data);data['open_files']['.mlfco']+=b'x'
        self.rejects(data)
    def test_audit_interface_not_just_object_compared(self):
        data=copy.deepcopy(self.data);data['audited_open_files']['.mlfci']+=b'x'
        self.rejects(data,'audited rebuild')
    def test_extra_artifact_file_rejected(self):
        data=copy.deepcopy(self.data);data['open_files']['extra']=b''
        self.rejects(data,'file inventory')

    def changed_roots(self, callback, schema=8):
        data = copy.deepcopy(self.data)
        roots = list(C.read_document(data['open_files']['.mlfco'], 8).values())
        callback(roots)
        raw = C.tree_document(roots, schema)
        ci = list(C.fields(C.decoded(data['open_files']['.mlfci'], 3), 242, 14))
        ci[11] = S(hashlib.sha256(raw).hexdigest())
        data['open_files'] = {'.mlfco': raw, '.mlfci': C.tree_document([N(242, *ci)], 3)}
        data['audited_open_files'] = dict(data['open_files'])
        return data

    def test_header_root_missing_wrong_position_tag_or_arity(self):
        mutations = [
            lambda roots: roots.clear(),
            lambda roots: roots.pop(0),
            lambda roots: roots.reverse(),
            lambda roots: roots.__setitem__(0, N(430, *C.fields(roots[0]))),
            lambda roots: roots.__setitem__(0, N(432, *C.fields(roots[0])[:-1])),
            lambda roots: roots.__setitem__(0, N(432, *C.fields(roots[0]), I(0))),
        ]
        for index, mutation in enumerate(mutations):
            with self.subTest(index=index):
                self.rejects(self.changed_roots(mutation))

    def test_count_noninteger_negative_and_wrong(self):
        for count in [S('2'), I(-1), I(0), I(1), I(3)]:
            with self.subTest(count=count):
                def change(roots):
                    fs = list(C.fields(roots[0])); fs[5] = count
                    roots[0] = N(432, *fs)
                self.rejects(self.changed_roots(change), 'count mismatch')

    def test_missing_extra_reordered_duplicate_and_malformed_final_roots(self):
        def count_matches(roots):
            fs = list(C.fields(roots[0])); fs[5] = I(len(roots) - 1)
            roots[0] = N(432, *fs)
        def missing(roots):
            roots.pop(); count_matches(roots)
        def extra(roots):
            roots.append(roots[1]); count_matches(roots)
        mutations = [missing, extra,
            lambda roots: roots.__setitem__(slice(1, None), list(reversed(roots[1:]))),
            lambda roots: roots.__setitem__(2, roots[1]),
            lambda roots: roots.__setitem__(1, N(402, *C.fields(roots[1]))),
            lambda roots: roots.__setitem__(1, N(401, *C.fields(roots[1])[:-1]))]
        for index, mutation in enumerate(mutations):
            with self.subTest(index=index):
                self.rejects(self.changed_roots(mutation))

    def test_schema_dispatch_marker_cross_mismatch_and_no_fallback(self):
        self.rejects(self.changed_roots(lambda roots: None, schema=7), 'schema-8 writer')
        old = copy.deepcopy(self.data)
        old['open_files'] = retired_pair()
        old['audited_open_files'] = dict(old['open_files'])
        self.rejects(old, 'schema-8 writer')
        self.rejects(mutate(self.data, lambda fs: fs.__setitem__(0, S('MLF-OPEN-CRATE-1/checker-1'))), 'family')

    def test_complete_multi_root_roundtrip_retains_global_sharing(self):
        raw = self.data['open_files']['.mlfco']
        document = C.read_document(raw, 8)
        self.assertEqual(len(document.roots), 3)
        self.assertGreater(document.accounting()['shared_node_references'], 0)
        schema, opened = C.open_document(raw)
        self.assertEqual(C.open_bytes(schema, opened), raw)
        self.assertEqual(tuple(C.items(opened[5])), document.values()[1:])

    def test_original_frozen_summed_work_limit_is_unchanged(self):
        from unittest import mock
        R = C._reference
        real = C.read_document
        self.assertIs(real, R.read_document)
        calls = []
        def observed(raw, schema, *args, **kwargs):
            calls.append((schema, args, kwargs))
            return real(raw, schema, *args, **kwargs)
        with mock.patch.object(C, 'read_document', observed):
            C.open_document(self.data['open_files']['.mlfco'])
        self.assertEqual(calls, [(8, (), {})])
        self.assertEqual(R.Limits().work, 64 * 1024**2)

    def test_native_mutators_keep_all_unmodified_header_and_final_fields(self):
        original = C.read_document(self.data['open_files']['.mlfco'], 8).values()
        negatives = C.make_current_negatives(self.data['open_files'])
        self.assertEqual([case['expected_helper_exit'] for case in negatives], [1, 0, 1])
        for index, case in enumerate(negatives[:2]):
            files = case['files']
            document = C.read_document(files['.mlfco'], 8)
            roots = document.values()
            self.assertEqual(roots[0], original[0])
            self.assertEqual(len(roots), len(original))
            changed = []
            for group, (before, after) in enumerate(zip(original[1:], roots[1:])):
                aa, bb = C.fields(before, 401, 7), C.fields(after, 401, 7)
                changed.extend((group, field) for field in range(7) if aa[field] != bb[field])
            self.assertEqual(changed, [(0, 1)] if index == 0 else [(1, 6)])
            self.assertEqual(C.tree_document(roots, 8), files['.mlfco'])
            ci = C.fields(C.decoded(files['.mlfci'], 3), 242, 14)
            self.assertEqual(C.text(ci[11]), hashlib.sha256(files['.mlfco']).hexdigest())
        self.assertEqual(negatives[2]['files']['.mlfco'], self.data['open_files']['.mlfco'])

class FrozenSessionControls(unittest.TestCase):
    """The real runner consumes a semantic reference and current owners only."""

    def setUp(self):
        import json
        data = fixture()
        _, _, units = C.fields(C.decoded(data['closed_files']['.mlfco'], 4), 243, 3)
        expected = C.items(units)
        self.opened = data['open_files']
        self.fragments = C.items(fixture_package(self.opened['.mlfco'])[5])
        self.groups = [owner('main'), owner('unused')]
        self.reference = json.loads(json.dumps({'interface': iface(''), 'units': expected,
                                               'linked': linked()}))
        self.selected = C.tree_document([
            N(84, L([]), N(75, X(111, 'main'), N(77, I(7)), N(70, X(111, 'main'))))], 6)

    def compare(self, opened):
        return C.compare_frozen_file(self.reference, opened, [], opened, self.selected)

    def test_current_owners_and_complete_projected_link(self):
        report = self.compare(self.opened)
        self.assertEqual(report['comparison'], 'frozen-semantic-to-8')
        self.assertEqual(report['entry_selection']['selected_groups'], self.groups[:1])
        self.assertEqual(report['entry_selection']['omitted_declarations'], ['unused'])
        self.assertEqual(report['fragment_count'], 2)

    def test_current_corruption_matrix_preserves_fault_boundaries(self):
        cases = C.make_current_negatives(self.opened)
        self.assertEqual([row['expected_helper_exit'] for row in cases], [1, 0, 1])
        self.assertEqual([row['required_error_fragment'] for row in cases],
                         ['open crate fragment fingerprint mismatch', None, 'open crate SHA mismatch'])
        for row in cases[:2]:
            self.assertNotEqual(row['files']['.mlfco'], self.opened['.mlfco'])
            self.assertEqual(C.text(C.fields(C.decoded(row['files']['.mlfci'], 3))[11]),
                             hashlib.sha256(row['files']['.mlfco']).hexdigest())
        with self.assertRaisesRegex(C.ComparisonError, 'used-name inventory'):
            self.compare(cases[1]['files'])
        self.assertEqual(cases[2]['files']['.mlfco'], self.opened['.mlfco'])
        with self.assertRaisesRegex(C.ComparisonError, 'open object SHA mismatch'):
            self.compare(cases[2]['files'])

    def test_historical_owner_not_accepted_as_current(self):
        fs = list(fixture_package(self.opened['.mlfco']))
        old = C.fields(C.fields(C.independent_reference(self.reference['units'][0]))[0])[0]
        for invalid in [old, S(C.pack(['MLF-OPEN-GROUP-1', 'fixture', C.pack(['main'])]))]:
            fs[5] = L([N(401, invalid, *C.fields(self.fragments[0])[1:]), self.fragments[1]])
            with self.assertRaisesRegex(C.ComparisonError, 'ordered fragment identity changed'):
                self.compare(refresh(fs))

    def test_old_wire_is_not_a_current_semantic_positive(self):
        with self.assertRaisesRegex(C.ComparisonError, 'schema-8 writer'):
            self.compare(retired_pair())

    def test_builtin_fingerprint_projection_is_exact(self):
        import json
        def project(deps):
            fs = list(C.fields(iface('')))
            fs[1] = L(deps)
            return C.current_reference_interface(json.loads(json.dumps(N(242, *fs))))
        key = S('mlf:builtin-shared-haskell-v1:16')
        old = N(3, key, S(''), S('2068103862-2055615327'))
        new = N(3, key, S(''), S('756136476-1558328542'))
        self.assertEqual(C.fields(project([old]))[1], L([new]))
        for deps in ([old, old], [N(3, key, S(''), S('561929200-1275822825'))],
                     [N(3, S('other'), S(''), C.fields(old)[2])]):
            self.assertEqual(C.fields(project(deps))[1], L(deps))

    def test_wrong_builtin_stamp_is_rejected(self):
        import json
        fs = list(C.fields(C.decoded(self.opened['.mlfci'], 3)))
        key = S('mlf:builtin-shared-haskell-v1:16')
        frozen = L([N(3, key, S(''), S('2068103862-2055615327'))])
        self.reference['interface'][2][1] = json.loads(json.dumps(frozen))
        for stamp in ['2068103862-2055615327', '1865185170-1779423665', '1641408591-261252981', '756136476-1558328543']:
            fs[1] = L([N(3, key, S('path'), S(stamp))])
            with self.assertRaisesRegex(C.ComparisonError, 'complete interface content changed'):
                self.compare({**self.opened, '.mlfci': C.tree_document([N(242, *fs)], 3)})

    def test_dependency_location_only_exact_pinned_builtin(self):
        fs = list(C.fields(iface('')))
        fs[1] = L([N(3, S('builtin'), S('/p/Builtin.mlfci'), S('stamp'))])
        files = {'.mlfci': C.tree_document([N(242, *fs)], 3)}
        C.check_builtin_path(files, '/p/Builtin')
        with self.assertRaisesRegex(C.ComparisonError, 'pinned builtin path'):
            C.check_builtin_path(files, '/different/Builtin')
        with self.assertRaisesRegex(C.ComparisonError, 'pinned builtin path'):
            C.check_builtin_path(self.opened, '/p/Builtin')


class GroupIdentityControls(unittest.TestCase):
    def test_closed_and_open_owners_validate_full_ordered_membership(self):
        import run_open_file_controls as F
        crate = 'crate/λ'
        members = ['a', 'bc']
        encoded = lambda value: ''.join(str(ord(c)) + '_' for c in value)
        legacy = 'Query_' + encoded(crate) + 'z_' + encoded(members[0])
        owner = F.pack(['MLF-OPEN-GROUP-1', crate, F.pack(sorted(members))])
        expected = [{'id': legacy, 'members': members}]
        actual = [{'id': owner, 'members': members, 'cached': False}]
        self.assertFalse(F.same_group_ownership(crate, expected, actual))
        compact = [{'id': C.compact_group_owner(crate, members), 'members': members}]
        self.assertTrue(F.same_group_ownership(crate, expected, compact))
        self.assertFalse(F.same_group_ownership(crate, expected + expected, compact + compact))
        for bad in [
            [{'id': compact[0]['id'], 'members': ['a', 'changed']}],
            [{'id': compact[0]['id'], 'members': list(reversed(members))}],
            [{'id': F.pack(['MLF-OPEN-GROUP-1', 'other', F.pack(members)]), 'members': members}],
            [{'id': F.pack(['MLF-OPEN-GROUP-1', crate, F.pack(['a'])]), 'members': members}],
            [], actual + actual,
        ]:
            with self.subTest(bad=bad):
                self.assertFalse(F.same_group_ownership(crate, expected, bad))
        self.assertFalse(F.same_group_ownership(crate, [{'id': 'wrong', 'members': members}], compact))

    def test_artifact_group_identity_requires_exact_crate_and_members(self):
        crate, members = 'crate/λ', ['a', 'bc']
        encoded = lambda value: ''.join(str(ord(c)) + '_' for c in value)
        legacy = 'Query_' + encoded(crate) + 'z_' + encoded(members[0])
        owner = C.pack(['MLF-OPEN-GROUP-1', crate, C.pack(sorted(members))])
        v2 = C.pack(['MLF-OPEN-GROUP-2', crate, C.pack([C.pack(['raw', m]) for m in members])])
        for retired in [owner, v2, legacy]:
            self.assertFalse(C.match_group_identity(crate, legacy, retired, members))
        compact = C.compact_group_owner(crate, members)
        self.assertTrue(C.match_group_identity(crate, legacy, compact, members))
        self.assertFalse(C.match_group_identity(crate, legacy, compact, ['a']))
        self.assertFalse(C.match_group_identity('other', legacy, compact, members))
        self.assertFalse(C.match_group_identity('other', legacy, owner, members))
        self.assertFalse(C.match_group_identity(crate, legacy, owner, ['a']))
        self.assertFalse(C.match_group_identity(crate, legacy, owner + 'x', members))

    def test_fragment_identity_renaming_is_lexical_and_injective(self):
        old = N(75, X(9, 'out'), N(70, X(3, 'input')), UNIT)
        new = N(75, X(4, 'out'), N(70, X(0, 'input')), UNIT)
        C.fragment_equal([(X(3, 'input'), TY)], [X(0, 'input')], old, new)
        for bad in [N(75, X(4, 'out'), N(70, X(4, 'input')), UNIT),
                    N(75, X(4, 'out'), N(77, I(3)), UNIT),
                    N(75, X(4, 'changed'), N(70, X(0, 'input')), UNIT)]:
            with self.subTest(bad=bad), self.assertRaises(C.ComparisonError):
                C.fragment_equal([(X(3, 'input'), TY)], [X(0, 'input')], old, bad)


class CurrentDependencyV15Controls(unittest.TestCase):
    expected = {132: ('Prelude', 'freezeSTArray'), 133: ('Prelude', 'stToIO'),
                134: ('Prelude', 'byteArrayCRC32'), 135: ('Prelude', 'packStringFields'),
                136: ('Prelude', 'stringUtf8Length'), 137: ('Prelude', 'byteArrayEqual'),
                138: ('Prelude', 'openByteReaderOrError'),
                139: ('Prelude', 'readByteRangeOrError'),
                140: ('Prelude', 'openByteWriterOrError'),
                141: ('Prelude', 'writeByteSliceOrError'),
                142: ('Prelude', 'closeByteHandleOrError'),
                143: ('Prelude', 'sha256StartOrError'),
                144: ('Prelude', 'sha256FeedOrError'),
                145: ('Prelude', 'sha256FeedByteBufOrError'),
                146: ('Prelude', 'sha256FinishOrError'),
                147: ('Prelude', 'sha256Abort'),
                148: ('Prelude', 'newByteBufOrError'),
                149: ('Prelude', 'byteBufPutU8'),
                150: ('Prelude', 'byteBufPutVarInt'),
                151: ('Prelude', 'byteBufPutUtf8'),
                152: ('Prelude', 'byteBufPutSlice'),
                153: ('Prelude', 'byteBufLengthOrError'),
                154: ('Prelude', 'byteBufFinishOrError'),
                155: ('Prelude', 'byteBufAbort'),
                156: ('Prelude', 'writeByteBufOrError'),
                157: ('Prelude', 'copyByteArraySliceOrError'),
                158: ('Prelude', 'sinDouble'),
                159: ('Prelude', 'cosDouble'),
                160: ('Prelude', 'atan2Double'),
                161: ('Prelude', 'expDouble'),
                162: ('Prelude', 'gpuQuote'),
                163: ('Prelude', 'gpuDeviceNewOrError'),
                164: ('Prelude', 'gpuBufferOrError'),
                165: ('Prelude', 'gpuTextureOrError'),
                166: ('Prelude', 'gpuPipelineOrError'),
                167: ('Prelude', 'gpuSubmitGraphOrError'),
                168: ('Prelude', 'gpuReleaseOrError'),
                169: ('Prelude', 'decodeImageRgbaOrError'),
                }

    def entity(self, code, owner=None, spelling=None, role=None):
        correct = self.expected.get(code, ('Prelude', 'unknown'))
        return N(189, S(correct[0] if owner is None else owner),
                 S(correct[1] if spelling is None else spelling),
                 N(186, N(32, I(code))) if role is None else role)

    def dependency(self, rows):
        fs = list(C.fields(iface('metadata'), 242, 14))
        fs[3] = L([N(2, S(module), L(entities)) for module, entities in rows])
        return C.tree_document([N(242, *fs)], 3)

    def test_exact_literal_registry_and_legal_reexports(self):
        self.assertEqual(C.CURRENT_DEPENDENCY_PRIMITIVES, self.expected)
        entities = [self.entity(code) for code in self.expected]
        raw = self.dependency([('Prelude', entities), ('MLF.Primitive', entities)])
        self.assertEqual(C.tree_document([C.current_dependency_decoded(raw)], 3), raw)
        for code in self.expected:
            C.current_dependency_decoded(self.dependency([('Some.Reexport', [self.entity(code)])]))
        # Do not conflate legitimate type/constructor namespaces with the
        # newly admitted primitive identities.
        same_spelling = [N(189, S('User'), S('Box'), N(181)),
                         N(189, S('User'), S('Box'), N(183, S('Box')))]
        C.current_dependency_decoded(self.dependency([('User', same_spelling)]))

    def test_dependency_extension_does_not_widen_own_domains(self):
        for code in self.expected:
            raw = self.dependency([('MLF.Primitive', [self.entity(code)])])
            C.current_dependency_decoded(raw)
            if code >= 158:
                doc = C.read_document(raw, 3)
                with self.assertRaisesRegex(C.Invalid, 'closed primitive ABI'):
                    C._typed.validate_type(doc, doc.roots[0], 'CrateInterfaceFields', primitive_max=157)
            if code >= 138:
                doc = C.read_document(raw, 3)
                with self.assertRaisesRegex(C.Invalid, 'closed primitive ABI'):
                    C._typed.validate_type(doc, doc.roots[0], 'CrateInterfaceFields', primitive_max=137)
            with self.assertRaisesRegex(C.Invalid, 'closed primitive ABI'):
                C.decoded(raw, 3, 'CrateInterfaceFields')
            interface = C.decoded(raw, 3)
            own_object = C.tree_document([N(243, N(6), interface, L([]))], 4)
            with self.assertRaisesRegex(C.Invalid, 'closed primitive ABI'):
                C.decoded(own_object, 4, 'CrateObjectFields')
            term = C.tree_document([N(81, N(32, I(code)), L([]))], 6)
            with self.assertRaisesRegex(C.Invalid, 'closed primitive ABI'):
                C.decoded(term, 6, 'XTerm')

    def test_negative_unknown_and_huge_codes_remain_closed(self):
        for code in (-1, 170, 2147483647):
            with self.subTest(code=code), self.assertRaisesRegex(C.Invalid, 'closed primitive ABI'):
                C.current_dependency_decoded(self.dependency([('MLF.Primitive', [self.entity(code)])]))

    def test_170_is_rejected_by_every_layer(self):
        raw = self.dependency([('MLF.Primitive', [self.entity(170)])])
        with self.assertRaisesRegex(C.Invalid, 'closed primitive ABI'):
            C.current_dependency_decoded(raw)
        with self.assertRaisesRegex(C.Invalid, 'closed primitive ABI'):
            C.decoded(raw, 3, 'CrateInterfaceFields')
        root = C.decoded(raw, 3)
        with self.assertRaisesRegex(C.Invalid, 'closed primitive ABI'):
            C.decoded(C.tree_document([N(243, N(6), root, L([]))], 4), 4, 'CrateObjectFields')
        with self.assertRaisesRegex(C.Invalid, 'closed primitive ABI'):
            C.decoded(C.tree_document([N(81, N(32, I(170)), L([]))], 6), 6, 'XTerm')

    def test_every_forward_identity_owner_name_and_code_swap(self):
        for code in self.expected:
            wrong = [self.entity(code, owner='Other'), self.entity(code, spelling='other')]
            other = 132 if code != 132 else 136
            wrong.append(self.entity(code, spelling=self.expected[other][1]))
            for entity in wrong:
                with self.subTest(code=code, entity=entity), self.assertRaisesRegex(C.ComparisonError, 'primitive identity'):
                    C.current_dependency_decoded(self.dependency([('MLF.Primitive', [entity])]))

    def test_reverse_identity_cannot_bind_old_code_or_nonprimitive_role(self):
        for code, (owner, spelling) in self.expected.items():
            for bad in (self.entity(131, owner=owner, spelling=spelling),
                        self.entity(code, role=N(180)),
                        self.entity(code, role=N(185))):
                with self.subTest(code=code, bad=bad), self.assertRaisesRegex(C.ComparisonError, 'identity rebound'):
                    C.current_dependency_decoded(self.dependency([('MLF.Primitive', [bad])]))

    def test_same_container_duplicate_and_split_row_rebinding(self):
        for code in self.expected:
            entity = self.entity(code)
            cases = [[('MLF.Primitive', [entity, entity])],
                     [('MLF.Primitive', [entity]), ('MLF.Primitive', [entity])],
                     [('MLF.Primitive', [entity]),
                      ('MLF.Primitive', [self.entity(131, spelling=self.expected[code][1])])],
                     [('MLF.Primitive', [entity]),
                      ('MLF.Primitive', [self.entity(code, role=N(180))])]]
            for rows in cases:
                with self.subTest(code=code, rows=rows), self.assertRaises(C.ComparisonError):
                    C.current_dependency_decoded(self.dependency(rows))

    def test_unreviewed_primitive_domain_rejected(self):
        raw = self.dependency([('MLF.Primitive', [self.entity(136)])])
        document = C.read_document(raw, 3)
        for maximum in (133, 138, 158, 170, -1, 2147483647):
            with self.subTest(maximum=maximum), self.assertRaisesRegex(C.Invalid, 'supported primitive declaration domain'):
                C._typed.validate_type(document, document.roots[0], 'CrateInterfaceFields', primitive_max=maximum)

    def test_root_family_arity_and_trailing_bytes_stay_strict(self):
        raw = self.dependency([('MLF.Primitive', [self.entity(136)])])
        root = C.decoded(raw, 3)
        cases = [raw+b'x', C.tree_document([root], 4),
                 C.tree_document([root, root], 3),
                 C.tree_document([N(242, *C.fields(root)[:-1])], 3),
                 C.tree_document([N(243, *C.fields(root))], 3)]
        for changed in cases:
            with self.subTest(size=len(changed)), self.assertRaises((C.Invalid, C.ComparisonError)):
                C.current_dependency_decoded(changed)

    def test_actual_compare_dispatches_only_dependencies_to_current_layer(self):
        from unittest import mock
        data = fixture()
        data['dependency_interfaces'] = [self.dependency([('MLF.Primitive', [self.entity(136)])])]
        with mock.patch.object(C, 'current_dependency_decoded', side_effect=C.ComparisonError('current dependency route')) as current:
            with self.assertRaisesRegex(C.ComparisonError, 'current dependency route'):
                compare_current(**data)
        current.assert_called_once_with(data['dependency_interfaces'][0])

    def test_complete_synthetic_136_dependency_closure_and_association(self):
        # Synthetic native-helper preconditions only, not a native admission
        # claim. Exercise the entire comparator on the exact current framing.
        dep_fields = list(C.fields(C.decoded(self.dependency(
            [('MLF.Primitive', [self.entity(136)])]), 3), 242, 14))
        dep_fields[0] = S('primitive-dependency')
        dep_fields[2] = L([S('MLF.Primitive')])
        dep_fields[8] = L([])  # No duplicate ownership of the root's Box type.
        dep_fields[9] = L([])  # No duplicate ownership of main/unused bindings.
        dep_fields[10] = S('')
        dep = N(242, *dep_fields)
        dependency_bytes = C.tree_document([dep], 3)
        C.current_dependency_decoded(dependency_bytes)
        data = fixture()
        root_fields = list(C.fields(C.decoded(data['closed_files']['.mlfci'], 3), 242, 14))
        root_fields[1] = L([N(3, S('primitive-dependency'),
                                 S('synthetic-dependency-receipt'), S('synthetic-source-identity'))])
        root = N(242, *root_fields)
        closed = list(C.fields(C.decoded(data['closed_files']['.mlfco'], 4), 243, 3))
        closed[1] = root
        data['closed_files'] = {'.mlfci': C.tree_document([root], 3),
                                '.mlfco': C.tree_document([N(243, *closed)], 4)}
        package = fixture_package(data['open_files']['.mlfco'])
        package_fields = list(package)
        package_fields[2] = S(C.pack([C.interface_association(root), C.interface_association(dep)]))
        data['open_files'] = refresh(package_fields, root)
        data['audited_open_files'] = dict(data['open_files'])
        data['dependency_interfaces'] = [dependency_bytes]
        result = compare_current(**data)
        self.assertEqual(result['open_wire_schema'], 8)
        self.assertEqual(result['fragment_count'], 2)
        self.assertTrue(result['interface_content_exact'])
        self.assertTrue(result['all_original_fragment_bodies_exact'])
        self.assertTrue(result['audited_rebuild_original_bytes_equal'])
        missing = copy.deepcopy(data)
        missing['dependency_interfaces'] = []
        with self.assertRaisesRegex(C.ComparisonError, 'missing complete dependency'):
            compare_current(**missing)
        stale = copy.deepcopy(data)
        package_fields[2] = S(C.pack([C.interface_association(root)]))
        stale['open_files'] = refresh(package_fields, root)
        stale['audited_open_files'] = dict(stale['open_files'])
        with self.assertRaisesRegex(C.ComparisonError, 'complete interface association mismatch'):
            compare_current(**stale)


if __name__=='__main__':
    unittest.main()
