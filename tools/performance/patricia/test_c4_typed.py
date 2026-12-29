"""Run with python3 -B -m unittest test_c4_typed in tools/performance/patricia."""
from pathlib import Path
import struct
import sys
import unittest

import c4_pair as pair
import c4_typed as typed
import open_file_comparison as comparison

# All input bytes below come from hand-written tables. No production codec
# or serializer is called to determine what these controls should accept.
sys.path.insert(0, str(Path(__file__).resolve().parents[2] / 'shared'))
import test_artifact_pairs as pairs
import test_artifact_terms as terms


def prerequisite(code, identity, *, twice=False, role=186):
    """Single interface, two differently spelled aliases for a duplicate."""
    op, var, fresh = pairs.op, pairs.var, pairs.fresh
    owner, spelling = identity
    export = (op(0) + fresh(2, b'alias') + op(0) + fresh(3, owner.encode())
              + fresh(4, spelling.encode()) + var(role)
              + (var(code) if role == 186 else b'') + op(0))
    second = op(0) + fresh(5, b'second') + op(0, 3, 4) + var(186) + var(code) + op(0)
    row = pairs.A + op(1 + twice) + export + (second if twice else b'') + pairs.EMPTY
    manifest = (pairs.P + op(0, 1) + fresh(1, pairs.digest(row))
                + op(0) + fresh(2, b'a' * 64))
    return pairs.envelope(2, [manifest, row])


class TypedControls(unittest.TestCase):
    def test_exact_and_every_one_short(self):
        fields = typed.Meter.fields
        expected = pairs.fixture()
        limits = dict(zip(fields, (1965, 59, 64, 785, 311, 387, 3, 1125, 3115)))
        actual = tuple(bytes(bytearray(b)) for b in expected)
        (_, _, views, parts, groups), cost = pair.compare_pair(actual, expected=expected, limits=limits)
        self.assertEqual(cost, limits)
        self.assertEqual([r[0] for r in views], [('P', 'A'), ('P', 'B'), ('P', 'C')])
        self.assertEqual([b[0] for p in parts for b in p[3]], [0, 1, 3, 2])
        self.assertEqual([g[1] for g in groups], [(0,), (1, 2), (3,)])
        for key in fields:
            with self.subTest(key=key), self.assertRaises(typed.Invalid):
                pair.compare_pair(actual, expected=expected, limits={**limits, key: limits[key]-1})
        for overrides in ({'bytes': 79}, {'single': 786}, {'pool': 1966}, {'depth': 0},
                          {'package': -1}, {'nodes': 4194305}):
            with self.assertRaises(typed.Invalid):
                typed.Meter({**limits, **overrides})
        self.assertEqual(pair.structural(pairs.zero())[0][-1], ())

    def test_external_contract_and_all_prefixes(self):
        expected = pairs.fixture()
        for label, data, _ in pairs.bad_pairs():
            with self.subTest(label=label), self.assertRaises(typed.Invalid):
                pair.compare_pair(data, expected=expected)
        for label, data, _ in pairs.prefixes():
            with self.subTest(label=label), self.assertRaises(typed.Invalid):
                pair.structural(data)
        # This re-pinned pair is internally consistent. Only an independent
        # expectation can reject the replacement prerequisite location.
        changed = pairs.fixture(paths=pairs.PATHS.replace(b'deps', b'else'))
        pair.structural(changed)
        with self.assertRaisesRegex(typed.Invalid, 'external locations'):
            pair.compare_pair(changed, expected=expected)

    def test_literal_bits_and_term_budget(self):
        raw = terms.golden()
        limits = dict(zip(typed.Meter.fields, (311, 5, 7, 15, 143, 158, 10, 174, 486)))
        self.assertEqual(typed.linked(raw, limits)[1], 76)
        for key in limits:
            with self.subTest(key=key), self.assertRaises(typed.Invalid):
                typed.linked(raw, {**limits, key: limits[key]-1})
        for bits in (0, 1 << 63, 0x7ff8000000000001):
            blob = terms.HEADER + bytes([78]) + struct.pack('<Q', bits) + bytes(1)
            self.assertEqual(typed.linked(blob), typed.node(78, ('bits', bits)))
        for bad, reason in terms.bad_programs():
            with self.subTest(reason=reason), self.assertRaises(typed.Invalid):
                typed.linked(bad)
        for n in range(len(raw)):
            with self.assertRaises(typed.Invalid):
                typed.linked(raw[:n])

    def test_depth_and_route(self):
        def nested(depth):
            return terms.HEADER + bytes([79, 0, 55]) + bytes([53]) * (depth-2) + bytes([74, 0])
        self.assertTrue(pair.identical(typed.linked(nested(16384)), typed.linked(nested(16384))))
        with self.assertRaisesRegex(typed.Invalid, 'depth'):
            typed.linked(nested(16385))
        with self.assertRaises(comparison.ComparisonError):
            comparison.decode_linked(terms.golden(), 'auto')
        with self.assertRaises(ValueError):
            comparison.decode_linked(terms.golden(), 'schema6')
        with self.assertRaises(comparison.ComparisonError):
            comparison.decode_linked(b'MLFBIN\r\n', 'xt-v1')

    def test_dependency_abi_is_not_inherited(self):
        prim = lambda i: terms.HEADER + bytes([81, 0]) + pairs.var(i) + bytes([0])
        self.assertEqual(typed.linked(prim(131))[1], 81)
        table = comparison.CURRENT_DEPENDENCY_PRIMITIVES
        self.assertEqual(set(table), set(range(132, 158)))
        for n, identity in table.items():
            raw = prerequisite(n, identity)
            pair.compare_dependency(raw, expected=bytes(bytearray(raw)))
            with self.assertRaises(typed.Invalid):
                pair.decode(raw, 2, typed.Meter())
            with self.assertRaises(typed.Invalid):
                typed.linked(prim(n))
            for wrong in (prerequisite(n, ('Other', identity[1])),
                          prerequisite(n, identity, twice=True),
                          prerequisite(131, identity), prerequisite(n, identity, role=180)):
                with self.assertRaises(typed.Invalid):
                    pair.compare_dependency(wrong, expected=wrong)
        bad = prerequisite(158, ('Prelude', 'unreviewed'))
        with self.assertRaises(typed.Invalid):
            pair.compare_dependency(bad, expected=bad)


if __name__ == '__main__':
    unittest.main()
