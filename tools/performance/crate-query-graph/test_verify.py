#!/usr/bin/env python3
"""Pure verifier adapters and attack fixtures; no compiler or production imports."""
from pathlib import Path
import copy
import re
import subprocess
import tempfile
import unittest
from unittest import mock

from test_template_receipts import TemplateReceiptTests
from test_finish_receipts_latest import LatestReceiptTests

import verify as v
from artifact_binary_reference import Invalid, read_document, tree_document
from artifact_binary_typed import l, n, pack, s
from query_generation import V3

H1, H2, H3 = 'a' * 64, 'b' * 64, 'c' * 64


def integer(value):
    return ('int', value)


class VerifierTests(unittest.TestCase):
    def test_output_comparison_rejects_one_bit_change_in_either_file(self):
        with tempfile.TemporaryDirectory() as folder:
            inc, warm = Path(folder) / 'incremental', Path(folder) / 'warm'
            for prefix in (inc, warm):
                prefix.with_suffix('.mlfci').write_bytes(b'interface')
                prefix.with_suffix('.mlfco').write_bytes(b'object')
            v.check_outputs(inc, warm)
            for ext in ('.mlfci', '.mlfco'):
                path = warm.with_suffix(ext)
                original = path.read_bytes()
                path.write_bytes(original[:-1] + bytes([original[-1] ^ 1]))
                with self.assertRaisesRegex(Invalid, re.escape(path.name)):
                    v.check_outputs(inc, warm)
                path.write_bytes(original)

    def test_clean_query_keys_must_match_in_order_and_count(self):
        def report(*keys):
            return dict(groups=[dict(query_key=key) for key in keys])

        inc = report(H1, H2)
        v.check_query_keys(inc, report(H1, H2))
        for clean in (report(H1), report(H1, H2, H3), report(H2, H1), report(H1, H3)):
            with self.assertRaisesRegex(Invalid, 'query keys differ'):
                v.check_query_keys(inc, clean)

    def test_execute_checks_status_and_unexpected_stderr(self):
        with mock.patch.object(v.subprocess, 'run') as run:
            run.return_value = subprocess.CompletedProcess(['compiler'], 0, b'ok', b'')
            v.execute('compiler', [])
            with self.assertRaisesRegex(Invalid, 'expected failure'):
                v.execute('compiler', [], success=False)
            run.return_value = subprocess.CompletedProcess(['compiler'], 0, b'ok', b'unexpected')
            with self.assertRaisesRegex(Invalid, 'unexpected'):
                v.execute('compiler', [])
            run.return_value = subprocess.CompletedProcess(['compiler'], 1, b'', b'')
            with self.assertRaisesRegex(Invalid, 'exit 1'):
                v.execute('compiler', [])
            v.execute('compiler', [], success=False)

    def test_payload_recovery_checks_owners_contracts_and_counts(self):
        groups = [dict(id=name, members=[name], cached=False, query_key=payload,
                       semantic_fingerprint=name + '-contract')
                  for name, payload in [('dependency', H1), ('left', H2), ('right', H2)]]
        original = dict(format=1, crate='fixture', semantic_fingerprint='crate-contract',
                        inferred_groups=3, reused_groups=0, groups=groups)

        def repaired(owner):
            return dict(original, inferred_groups=1, reused_groups=2,
                        groups=[dict(g, cached=g['id'] != owner) for g in groups])

        # Either template owner may be encountered first. The other owner and
        # the unrelated dependency must be hits with unchanged result metadata.
        for owner in ('left', 'right'):
            v.check_payload_recovery(repaired(owner), original, H2)
        v.check_payload_recovery(repaired('dependency'), original, H1)
        for bad in (repaired('dependency'), repaired('absent')):
            with self.assertRaisesRegex(Invalid, 'one owner of the damaged result'):
                v.check_payload_recovery(bad, original, H2)
        both = repaired('left')
        both['groups'][2]['cached'] = False
        with self.assertRaisesRegex(Invalid, 'one owner of the damaged result'):
            v.check_payload_recovery(both, original, H2)
        variants = [dict(repaired('left'), inferred_groups=2, reused_groups=1),
                    dict(repaired('left'), semantic_fingerprint='changed-contract')]
        for field, value in [('query_key', H3), ('members', ['wrong']),
                             ('semantic_fingerprint', 'changed')]:
            bad = copy.deepcopy(repaired('left'))
            bad['groups'][2][field] = value
            variants.append(bad)
        missing = repaired('left')
        missing['groups'].pop()
        variants.append(missing)
        for bad in variants:
            with self.assertRaisesRegex(Invalid, 'unrelated groups, contracts or reuse counts'):
                v.check_payload_recovery(bad, original, H2)

    def test_resume_requires_complete_current_verifier_input_identity(self):
        inputs = v.verifier_inputs()
        self.assertIn('tools/performance/crate-query-graph/template_receipts.py', inputs)
        self.assertIn('tools/shared/artifact_structure_contract.json', inputs)
        original = dict(complete=False, binary_sha256=H1, verifier_inputs=inputs,
                        recovery=['body', 'protection'])
        v.require_current_run(original, H1, inputs)
        variants = [dict(original, verifier_inputs={}),
                    {k: value for k, value in original.items() if k != 'verifier_inputs'},
                    dict(original, verifier_inputs={**inputs, 'tools/shared/artifact_binary_open.py': H2})]
        for record in variants:
            with self.assertRaisesRegex(Invalid, 'resume verifier inputs changed'):
                v.require_current_run(record, H1, inputs)
        for record in [dict(original, binary_sha256=H2), dict(original, complete=True)]:
            with self.assertRaisesRegex(Invalid, 'same unfinished compiler run'):
                v.require_current_run(record, H1, inputs)

    def encode(self, hashes, counts, targets, payloads=(), names=('leaf/α😀', 'root')):
        return tree_document([n(412, s(V3), s('cfg'), l(*map(s, names)),
            l(), l(), l(), l(*(integer(i) for i in range(len(names)))),
            l(*map(s, hashes)), l(*map(integer, counts)), l(*map(integer, targets)),
            l(*map(integer, payloads)))], schema=6)

    def cache(self, root, raw, payloads):
        directory = root / 'query-graph-v3'
        (directory / 'generations').mkdir(parents=True)
        (directory / 'results').mkdir()
        digest = v.sha(raw)
        (directory / 'CURRENT').write_bytes(tree_document([s(digest)], schema=6))
        (directory / 'generations' / (digest + '.mlfqg')).write_bytes(raw)
        for key, value in payloads.items():
            (directory / 'results' / (key + '.mlfqr')).write_bytes(value)
        return digest

    def test_graph_api_payload_and_canonical_roundtrip(self):
        payload = tree_document([n(77, integer(3))], schema=6)
        digest = v.sha(payload)
        names = ('leaf/α😀', 'root')
        leaf, root_key = (pack(['Binding', name]) for name in names)
        raw = self.encode((digest, H2), (0, 2), (0, 0), (0,), names)
        records = {leaf: dict(sha=digest, reads=[], payload=digest),
                   root_key: dict(sha=H2, reads=[(leaf, digest)] * 2, payload=None)}
        with tempfile.TemporaryDirectory() as temporary:
            cache = Path(temporary)
            generation = self.cache(cache, raw, {digest: payload})
            self.assertEqual(v.graph(cache), (generation, records))
        read = v.Generation(raw, configuration='cfg', expected_hash=generation)
        self.assertEqual(read.encode_rows(read.rows), raw)
        with self.assertRaises(Invalid):
            v.Generation(raw, expected_hash=H3)
        with self.assertRaises(Invalid):
            v.Generation(raw, configuration='other')

    def test_graph_rejects_bad_payload_sha_and_invalid_payload_wire(self):
        payload = tree_document([n(77, integer(3))], schema=6)
        digest = v.sha(payload)
        invalid = b'not a binary payload'
        cases = [
            (digest, payload[:-1] + bytes([payload[-1] ^ 1]), 'query payload SHA256'),
            (digest, tree_document([n(77, integer(4))], schema=6), 'query payload SHA256'),
            (v.sha(invalid), invalid, 'file length cap/header'),
        ]
        for expected, raw, reason in cases:
            with self.subTest(reason=reason), tempfile.TemporaryDirectory() as temporary:
                cache = Path(temporary)
                self.cache(cache, self.encode((expected,), (0,), (), (0,), names=('leaf',)), {expected: raw})
                with self.assertRaisesRegex(Invalid, '^' + re.escape(reason) + '$'):
                    v.graph(cache)

    def test_trusted_payload_changes_type_but_passes_structure(self):
        correct = tree_document([n(77, integer(3))], schema=6)
        wrong = tree_document([n(79, n(7))], schema=6)
        old, new = v.sha(correct), v.sha(wrong)
        infer, user = (pack(['Binding', name]) for name in ('infer', 'user'))
        original = {infer: dict(sha=old, reads=[], payload=old),
                    user: dict(sha=H1, reads=[(infer, old)] * 2, payload=None)}
        changed = v.replace_result(original, infer, new)
        with tempfile.TemporaryDirectory() as temporary:
            cache = Path(temporary)
            generation = self.cache(cache, self.encode((new, H1), (0, 2), (0, 0), (0,),
                                                       names=('infer', 'user')), {new: wrong})
            self.assertEqual(v.graph(cache), (generation, changed))
        # The live compiler case separately exercises ICH, linking and semantic repair.

    def test_verifier_mutations_preserve_current_columns_and_read_order(self):
        a, b = (pack(['Binding', name]) for name in ('A', 'B'))
        original = self.encode((H1, H2), (0, 2), (0, 0), (0,), names=('A', 'B'))
        generation = v.Generation(original, configuration='cfg')
        expected = {a: dict(sha=H3, reads=[], payload=H3),
                    b: dict(sha=H2, reads=[(a, H3)] * 2, payload=None)}
        repinned = v.repin_generation(generation, a, H3)
        self.assertEqual(v.Generation(repinned, configuration='cfg').nodes, expected)
        damaged = v.dangling_generation(generation)
        self.assertEqual(damaged, self.encode((H1, H2), (0, 2), (2, 0), (0,), names=('A', 'B')))
        with self.assertRaisesRegex(Invalid, '^dangling query read$'):
            v.Generation(damaged, configuration='cfg')
        original_root, = read_document(original, 6).values()
        for result in (damaged, repinned):
            root, = read_document(result, 6).values()
            self.assertEqual((root[1], len(root[2])), (412, 11))
            self.assertEqual(root[2][:6], original_root[2][:6])

    def test_finish_receipt_package_schema_dispatch(self):
        from finish_receipts import package_fragments
        from artifact_binary_open import OpenPairError
        from artifact_binary_typed import n, s, l
        final = n(401, s('group'), s(H1), l(), l(), n(77, integer(3)), l(), l())
        header7 = lambda finals: n(430, s('MLF-OPEN-CRATE-1/checker-1'),
                                  s('compiler'), s('metadata'), l(), l(), l(*finals))
        header8 = lambda count: n(432, s('MLF-OPEN-CRATE-2/checker-1'),
                                 s('compiler'), s('metadata'), l(), l(), integer(count))
        expected = {'group': final[2]}
        for schema in (8, 9, 10, 11):
            header = n(432, s('MLF-OPEN-CRATE-%d/checker-1' % (schema - 6)),
                       s('compiler'), s('metadata'), l(), l(), integer(1))
            roots = [header, final]
            raw = tree_document(roots, schema=schema)
            self.assertEqual(package_fragments(raw), expected)
            damaged = raw[:-1] + bytes([raw[-1] ^ 1])
            with self.assertRaises((Invalid, OpenPairError)):
                package_fragments(damaged)
        cases = [(7, [header7([final])], 'unsupported open schema'),
                 (7, [header7([final]), final], 'unsupported open schema'),
                 (8, [header8(0), final], 'open fragment count mismatch'),
                 (7, [header7([final, final])], 'unsupported open schema'),
                 (8, [header8(2), final, final], 'duplicate open package fragment'),
                 (6, [header7([final])], 'unsupported open schema')]
        for schema, roots, reason in cases:
            with self.assertRaisesRegex((Invalid, OpenPairError), '^' + re.escape(reason) + '$'):
                package_fragments(tree_document(roots, schema=schema))
        # A recognized schema must never retry the other layout.
        for schema, roots in [(7, [header8(1), final]), (8, [header7([final])])]:
            with self.assertRaises((Invalid, OpenPairError)):
                package_fragments(tree_document(roots, schema=schema))


class SourceChecksBuildTests(unittest.TestCase):
    def test_authenticate_and_build_commands_use_readonly_producer_objects(self):
        import source_checks as sc
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            old_objects = root / 'producer' / 'objects'
            (old_objects / 'Bootstrap').mkdir(parents=True)
            mod_o = old_objects / 'Bootstrap' / 'Foo.o'
            mod_hi = old_objects / 'Bootstrap' / 'Foo.hi'
            main_o = old_objects / 'Main.o'
            main_hi = old_objects / 'Main.hi'
            mod_o.write_bytes(b'obj-bytes')
            mod_hi.write_bytes(b'hi-bytes')
            main_o.write_bytes(b'main-obj')
            main_hi.write_bytes(b'main-hi')
            inventory = {
                'objects/Bootstrap/Foo.o': sc.sha(mod_o),
                'objects/Bootstrap/Foo.hi': sc.sha(mod_hi),
                'objects/Main.o': sc.sha(main_o),
                'objects/Main.hi': sc.sha(main_hi),
            }
            link_objects, before = sc.authenticate_producer_objects(old_objects, inventory)
            self.assertEqual(link_objects, [mod_o.resolve()])
            self.assertEqual(set(before), {'Bootstrap/Foo.o', 'Bootstrap/Foo.hi', 'Main.o', 'Main.hi'})

            emlf_argv = [
                '/opt/ghc/bin/ghc', '--make', '-j1',
                '-XHaskell2010', '-package-env', '-', '-clear-package-db', '-global-package-db',
                '-no-user-package-db', '-hide-all-packages',
                '-O2', '-flate-dmd-anal', '-fstatic-argument-transformation',
                '-fpedantic-bottoms', '-fno-state-hack',
                '-i', '-i/repo/libraries/mlf-crates', '-i/repo/host/ghc',
                '-odir', str(old_objects), '-hidir', str(old_objects),
                '-package', 'base', '-package', 'bytestring',
                '-rtsopts=ignoreAll', '-with-rtsopts=-F2 -A8m',
                '/repo/host/ghc/app/emlf/Main.hs',
                str(root / 'producer' / 'host.o'), str(root / 'producer' / 'supervisor.o'),
                '-o', str(root / 'producer' / 'bin' / 'emlf'),
            ]
            out = root / 'out'
            fixture = Path('/repo/tools/performance/crate-query-graph/SourceChecks.hs')
            resolved_old, compile_cmd, link_cmd = sc.build_fixture_commands(emlf_argv, fixture, out, link_objects)
            self.assertEqual(resolved_old, str(old_objects))
            self.assertEqual(compile_cmd[:2], ['/opt/ghc/bin/ghc', '-c'])
            self.assertNotIn('--make', compile_cmd)
            self.assertNotIn('-odir', compile_cmd)
            self.assertNotIn('-hidir', compile_cmd)
            self.assertNotIn('-i/repo/libraries/mlf-crates', compile_cmd)
            self.assertNotIn('-rtsopts=ignoreAll', compile_cmd)
            self.assertIn('-i', compile_cmd)
            self.assertIn('-i' + str(old_objects), compile_cmd)
            self.assertEqual(compile_cmd[-5:], [
                '-o', str(out / 'objects' / 'SourceChecks.o'),
                '-ohi', str(out / 'objects' / 'SourceChecks.hi'),
                str(fixture),
            ])
            self.assertEqual(link_cmd[0], '/opt/ghc/bin/ghc')
            self.assertNotIn('--make', link_cmd)
            self.assertNotIn('-c', link_cmd)
            self.assertIn('-rtsopts=ignoreAll', link_cmd)
            self.assertIn('-with-rtsopts=-F2 -A8m', link_cmd)
            self.assertEqual(link_cmd[-6:], [
                str(out / 'objects' / 'SourceChecks.o'),
                str(mod_o.resolve()),
                str(root / 'producer' / 'host.o'),
                str(root / 'producer' / 'supervisor.o'),
                '-o', str(out / 'source-checks'),
            ])

            # Negative controls: stray file, tampered object, missing object, symlink.
            stray = old_objects / 'Bootstrap' / 'Stray.hi'
            stray.write_bytes(b'stray')
            with self.assertRaisesRegex(ValueError, 'path set differs'):
                sc.authenticate_producer_objects(old_objects, inventory)
            stray.unlink()

            mod_o.write_bytes(b'tampered')
            with self.assertRaisesRegex(ValueError, 'producer object changed'):
                sc.authenticate_producer_objects(old_objects, inventory)
            mod_o.write_bytes(b'obj-bytes')

            mod_hi.unlink()
            with self.assertRaisesRegex(ValueError, 'path set differs'):
                sc.authenticate_producer_objects(old_objects, inventory)
            mod_hi.write_bytes(b'hi-bytes')

            link_path = old_objects / 'Bootstrap' / 'Alias.o'
            link_path.symlink_to(mod_o)
            with self.assertRaisesRegex(ValueError, 'unexpected symlink'):
                sc.authenticate_producer_objects(old_objects, inventory)
            link_path.unlink()

    def test_source_checks_cli_never_copies_producer_objects_and_detects_mutation(self):
        import json, os, stat, subprocess, sys
        import source_checks as sc
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            producer_dir = root / 'producer'
            old_objects = producer_dir / 'objects'
            (old_objects / 'Bootstrap').mkdir(parents=True)
            mod_o = old_objects / 'Bootstrap' / 'Mod.o'
            mod_hi = old_objects / 'Bootstrap' / 'Mod.hi'
            mod_o.write_bytes(b'producer-object-payload')
            mod_hi.write_bytes(b'producer-interface-payload')
            host_o = producer_dir / 'host.o'
            host_o.write_bytes(b'host-c-obj')
            shared_src = root / 'Shared.hs'
            shared_src.write_text('module Shared where\n')

            fake_ghc = root / 'fake-ghc.py'
            fake_ghc.write_text(
                '#!/usr/bin/env python3\n'
                'import os, stat, sys\n'
                'from pathlib import Path\n'
                'argv = sys.argv[1:]\n'
                'out = Path(argv[argv.index("-o") + 1])\n'
                'if "-c" in argv:\n'
                '    ohi = Path(argv[argv.index("-ohi") + 1])\n'
                '    out.write_bytes(b"fixture-o")\n'
                '    ohi.write_bytes(b"fixture-hi")\n'
                '    if os.environ.get("MUTATE_PRODUCER"):\n'
                '        Path(os.environ["MUTATE_PRODUCER"]).write_bytes(b"corrupted")\n'
                'else:\n'
                '    out.write_text("#!/usr/bin/env python3\\nimport os\\n"\n'
                '                   "print(\'PASS \' + os.environ[\'MLF_SOURCE_QUERY_LABEL\'])\\n")\n'
                '    out.chmod(out.stat().st_mode | stat.S_IXUSR)\n'
            )
            fake_ghc.chmod(fake_ghc.stat().st_mode | stat.S_IXUSR)

            receipt_path = producer_dir / 'receipt.json'
            receipt_data = {
                'complete': True,
                'optimization': '2',
                'shared_inputs': {'Shared': {'path': str(shared_src), 'sha256': sc.sha(shared_src)}},
                'object_inputs': {
                    'objects/Bootstrap/Mod.o': sc.sha(mod_o),
                    'objects/Bootstrap/Mod.hi': sc.sha(mod_hi),
                },
                'commands': [{
                    'argv': [
                        str(fake_ghc), '--make', '-j1', '-XHaskell2010', '-O2',
                        '-i', '-i/unused-source', '-odir', str(old_objects), '-hidir', str(old_objects),
                        '-package', 'base', '-rtsopts=ignoreAll',
                        '/repo/host/ghc/app/emlf/Main.hs', str(host_o),
                        '-o', str(producer_dir / 'bin' / 'emlf'),
                    ],
                }],
            }
            receipt_path.write_text(json.dumps(receipt_data))

            label = sc.BASE_LABELS[0]
            env = {
                **{k: v for k, v in os.environ.items() if not k.startswith('MLF_TEST_')},
                'MLF_TEST_SUITE': 'source-query-api',
                'MLF_TEST_ID_PREFIX': sc.PREFIX,
                'MLF_TEST_EXACT': sc.identity(sc.PREFIX, label),
            }
            out_dir = root / 'results'
            res = subprocess.run(
                [sys.executable, '-B', str(Path(sc.__file__)), str(receipt_path), str(out_dir)],
                env=env, capture_output=True, text=True,
            )
            self.assertEqual(res.returncode, 0, res.stderr)
            self.assertEqual(sorted(p.relative_to(out_dir / 'objects').as_posix()
                                    for p in (out_dir / 'objects').rglob('*') if p.is_file()),
                             ['SourceChecks.hi', 'SourceChecks.o'])
            rec = json.loads((out_dir / 'receipt.json').read_text())
            self.assertTrue(rec['complete'])
            self.assertTrue(rec['producer_objects_readonly_verified'])

            # Fail closed if compilation mutates producer objects.
            bad_out = root / 'results-mutated'
            bad = subprocess.run(
                [sys.executable, '-B', str(Path(sc.__file__)), str(receipt_path), str(bad_out)],
                env={**env, 'MUTATE_PRODUCER': str(mod_o)}, capture_output=True, text=True,
            )
            self.assertNotEqual(bad.returncode, 0)
            self.assertIn('producer objects modified during build', bad.stderr)
            self.assertFalse(json.loads((bad_out / 'receipt.json').read_text())['complete'])


if __name__ == '__main__':
    unittest.main()
