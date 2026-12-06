"""Fixed-output mutation controls for the parameter-field projection graph runner."""

import unittest

import test_parameter_field_graph as graph


FIXED_ORACLE = b"""PASS rigid root-local quantifier is eligible
PASS authored copy map and full expected graph
PASS original nodes and captured skolem remain unchanged
PASS indexed materialization matches authored graph and rebuilt indexes
PASS sealed case and shared step evaluator agree
PASS flexible same-shape lower bound remains shared
PASS abstract rigid skolem remains shared
PASS inert constant-bound prefix remains shared
PASS nested-rank-only quantifier remains shared
PASS flexible bottom remains shared
PASS rigid bottom copies exactly its root
PASS missing non-Gen and replayed destinations reject
PASS internally captured nominal skolem is never copied
PASS invalid later descriptor rejects the whole case
PASS malformed binder cycle rejects before traversal
PASS high alias fresh-counter forgery rejects
PASS no-op case does not conceal malformed indexes
PASS higher-kinded local variables preserve kind and identity sharing
field projection graph: passed (18 authored checks)
"""


class ParameterFieldGraphControlsTests(unittest.TestCase):
    def test_complete_output_accepted(self):
        graph.verify_result(0, FIXED_ORACLE, b'')

    def test_stdout_mutations_rejected(self):
        lines = FIXED_ORACLE.splitlines(keepends=True)
        mutations = (
            ('missing-observation', b''.join(lines[:-2] + lines[-1:])),
            ('extra-observation', FIXED_ORACLE + b'PASS unauthorized observation\n'),
            ('duplicate-observation', b''.join(lines[:1] + lines)),
            ('reordered-observations', b''.join([lines[1], lines[0]] + lines[2:])),
            ('partial-output', lines[0]),
            ('missing-banner', b''.join(lines[:-1])),
            ('wrong-banner', FIXED_ORACLE.replace(b'18 authored checks', b'17 authored checks')),
            ('diagnostic-stdout', FIXED_ORACLE + b'warning: incomplete\n'),
            ('invalid-utf-8', b'\xff'),
            ('crlf-output', FIXED_ORACLE.replace(b'\n', b'\r\n')),
            ('missing-terminal-newline', FIXED_ORACLE[:-1]),
        )
        for label, changed in mutations:
            with self.subTest(label=label):
                with self.assertRaises(ValueError):
                    graph.verify_result(0, changed, b'')

    def test_exit_and_stderr_mutations_rejected(self):
        for label, status, stderr in (
            ('nonzero-exit', 1, b''),
            ('signal', -9, b''),
            ('stderr', 0, b'warning\n'),
        ):
            with self.subTest(label=label):
                with self.assertRaises(ValueError):
                    graph.verify_result(status, FIXED_ORACLE, stderr)

    def test_different_oracle_inventory_rejected(self):
        original = graph.EXPECTED_CHECKS[:]
        try:
            graph.EXPECTED_CHECKS.reverse()
            with self.assertRaises(ValueError):
                graph.verify_inventory(FIXED_ORACLE)
        finally:
            graph.EXPECTED_CHECKS[:] = original


if __name__ == '__main__':
    unittest.main()
