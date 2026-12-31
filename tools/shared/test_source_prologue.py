#!/usr/bin/env python3
"""Focused inventory-marker tests; not a replacement for the compiler lexer."""
import hashlib
import importlib.util
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

import manifest_toml

ROOT = Path(__file__).resolve().parents[2]


def load(name, path):
    spec = importlib.util.spec_from_file_location(name, ROOT / path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


BUILD = load('formatter_build_marker_tests', 'tools/shared/build.py')
SNAPSHOT = load('formatter_snapshot_marker_tests', 'tools/testing/check_manifest_snapshot.py')
NATIVE = load('native_source_profile_tests', 'tools/shared/bootstrap_ghc_native.py')
MARKER = '-- mlf:syntax shared-haskell-v1\n'
BODY = 'module Example where\nmain = 1\n'
APPROVED = ('{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes, '
            'KindSignatures, FlexibleContexts, FlexibleInstances, MultiParamTypeClasses, OverloadedStrings #-}\n')


class SourcePrologueTests(unittest.TestCase):
    def test_scanners_agree_with_independent_expected_markers(self):
        cases = [
            (MARKER + BODY, ['shared-haskell-v1']),
            ('{-# LANGUAGE RankNTypes #-}\n' + MARKER + BODY, ['shared-haskell-v1']),
            ('{- outer {- nested -} comment -}\n' + MARKER + BODY, ['shared-haskell-v1']),
            ('{-\n' + MARKER + '-}\n' + BODY, []),
            ('{- outer {-\n' + MARKER + '-} outer -}\n' + BODY, []),
            ('{-# LANGUAGE\n' + MARKER + '#-}\n' + BODY, []),
            (MARKER + '{-\n' + MARKER + '-}\n' + BODY, ['shared-haskell-v1']),
            (MARKER + MARKER + BODY, ['shared-haskell-v1', 'shared-haskell-v1']),
            ('-- mlf:syntax future-v2\n' + MARKER + BODY, ['future-v2', 'shared-haskell-v1']),
            ('-- mlf:syntax\n' + MARKER + BODY, ['', 'shared-haskell-v1']),
            ('-- mlf:syntax shared-haskell-v1 extra\n' + BODY, ['shared-haskell-v1 extra']),
            (BODY + MARKER, []),
            ('x = 1\n' + MARKER + BODY, []),
            ('x = "' + MARKER.rstrip() + '"\n' + BODY, []),
            (MARKER + '{- unterminated', []),
            ('{- outer {- inner -}\n' + MARKER, []),
            ('-- ordinary comment\n\t' + MARKER.replace('\n', '\r\n') + BODY,
             ['shared-haskell-v1']),
            ('-- mlf:syntax shared-haskell-v1', ['shared-haskell-v1']),
        ]
        for source, expected in cases:
            with self.subTest(source=source):
                self.assertEqual(BUILD.source_prologue_markers(source), expected)
                self.assertEqual(SNAPSHOT.source_prologue_markers(source), expected)
                if expected != ['shared-haskell-v1']:
                    with self.assertRaisesRegex(ValueError, 'shared-haskell-v1 marker|unterminated source block comment'):
                        SNAPSHOT.source_builtins('Example.hs', source)
                elif '\t' in source:
                    with self.assertRaisesRegex(ValueError, 'spaces-only whitespace'):
                        SNAPSHOT.source_builtins('Example.hs', APPROVED + source)
                else:
                    # Keep the independent marker inventory separate from the
                    # shared extension set required by a complete source.
                    pragmas = APPROVED.replace('RankNTypes, ', '') if source.startswith('{-# LANGUAGE RankNTypes') else APPROVED
                    self.assertIn('MLF.Primitive', SNAPSHOT.source_builtins('Example.hs', pragmas + source))

    def test_native_receipts_bind_the_actual_profile(self):
        mlf = '-- mlf:syntax mlf-haskell-v1\n'
        for path, source, profile in [
            ('M.hs', MARKER + APPROVED + BODY, 'shared-haskell-v1'),
            ('M.emlf', '{- {- nested -} -}\n' + mlf + BODY, 'mlf-haskell-v1'),
            ('M.emlf', APPROVED + MARKER + BODY, 'shared-haskell-v1'),
            ('M.emlf', '{- ' + mlf + '-}\n' + BODY, 'mlf-haskell-v1'),
            ('M.emlf', 'text = "' + mlf.rstrip() + '"', 'mlf-haskell-v1'),
        ]:
            with self.subTest(path=path, source=source):
                self.assertEqual(NATIVE.source_profile(path, source.encode()), profile)
        for path, source in [('M.hs', mlf + BODY), ('M.hs', BODY), ('M.emlf', mlf + MARKER + BODY),
                             ('M.emlf', '-- mlf:syntax legacy-emlf-v1\n' + BODY),
                             ('M.hs', MARKER + BODY), ('M.hs', MARKER + APPROVED * 2 + BODY),
                             ('M.emlf', mlf + '{-# LANGUAGE Unsupported #-}\n' + BODY),
                             ('M.emlf', '-- mlf:syntax internal-metadata-v2\n' + BODY),
                             ('M.emlf', mlf + '{- unterminated')]:
            with self.subTest(path=path, source=source), self.assertRaises(ValueError):
                NATIVE.source_profile(path, source.encode())

    def test_receipt_source_bytes_match_compiler_selection(self):
        new = b'-- mlf:syntax mlf-haskell-v1\n'
        shared = MARKER.encode()
        body = b'module M where {}\n'
        pragmas = APPROVED.encode()
        for name, source, expected in [
            ('M.emlf', b'-- ordinary\r' + new + body, 'mlf-haskell-v1'),
            ('M.hs', b'-- ordinary\r' + shared + pragmas + body, 'requires a shared'),
            ('M.emlf', b'--\x1cmlf:syntax mlf-haskell-v1\n' + body, 'mlf-haskell-v1'),
            ('M.emlf', body + new, 'occur in the prologue'),
            ('M.emlf', body + b'{- outer {- ' + new + b'-} -}', 'mlf-haskell-v1'),
            ('M.emlf', new + body + b'x = "\\"-- mlf:syntax late"', 'mlf-haskell-v1'),
            ('M.emlf', new + body + b'x = "gap\\\n\\\" -- mlf:syntax late', 'occur in the prologue'),
            ('M.emlf', new + body + b'-- mlf:syntax legacy-emlf-v1', 'occur in the prologue'),
            ('M.emlf', body + b'-- mlf:syntax legacy-emlf-v1', 'occur in the prologue'),
            ('M.emlf', b'-- mlf:syntax legacy-emlf-v1\n' + body, 'retired'),
            ('M.hs', shared + pragmas + body + new, 'occur in the prologue'),
        ]:
            with self.subTest(name=name, source=source), tempfile.TemporaryDirectory() as tmp:
                path = Path(tmp) / name
                path.write_bytes(source)
                digest = hashlib.sha256(source).hexdigest()
                if expected.endswith('-v1'):
                    self.assertEqual(NATIVE.read_crate_source(path, digest), ('M', expected))
                else:
                    with self.assertRaisesRegex(ValueError, expected):
                        NATIVE.read_crate_source(path, digest)

    def test_receipt_authenticates_the_header_in_the_same_read(self):
        marker = b'-- mlf:syntax mlf-haskell-v1\n'
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / 'Example.emlf'
            source = b'{- nested {- comment -}\nmodule Decoy where {}\n-}\n' + marker + b'module {- trivia -} Real.Name where {}'
            path.write_bytes(source)
            digest = hashlib.sha256(source).hexdigest()
            self.assertEqual(NATIVE.read_crate_source(path, digest), ('Real.Name', 'mlf-haskell-v1'))
            qualified = b'module Real {- trivia -} . Name where {}'
            path.write_bytes(qualified)
            with self.assertRaisesRegex(ValueError, 'qualified names must not contain whitespace'):
                NATIVE.read_crate_source(path, hashlib.sha256(qualified).hexdigest())
            path.write_bytes(marker + qualified)
            with self.assertRaisesRegex(ValueError, 'qualified names must not contain whitespace'):
                NATIVE.read_crate_source(path, hashlib.sha256(path.read_bytes()).hexdigest())
            path.write_bytes(marker + b'main = 7')
            with self.assertRaisesRegex(ValueError, 'changed during verification'):
                NATIVE.read_crate_source(path, digest)
            digest = hashlib.sha256(path.read_bytes()).hexdigest()
            with self.assertRaisesRegex(ValueError, 'missing source module name'):
                NATIVE.read_crate_source(path, digest)
            self.assertEqual(NATIVE.read_crate_source(path, digest, entry=True), ('Main', 'mlf-haskell-v1'))
            with self.assertRaisesRegex(ValueError, 'unterminated source block comment'):
                NATIVE.source_profile(path, marker + b'module Real where {}\n{- nested {- comment -}')

    def test_module_segments_use_the_compiler_unicode_and_reserved_words(self):
        for profile, name, valid in [
            ('mlf-haskell-v1', 'ǅ', False), ('mlf-haskell-v1', 'A\u0301', False),
            ('shared-haskell-v1', 'Aǅ', False),
            ('shared-haskell-v1', 'A.False.B', False), ('mlf-haskell-v1', 'False', False),
            ('mlf-haskell-v1', 'True', False), ('mlf-haskell-v1', 'Mk.Unit', True),
            ('shared-haskell-v1', 'Unit', True), ('mlf-haskell-v1', "True'.False_1", True),
        ]:
            with self.subTest(profile=profile, name=name), tempfile.TemporaryDirectory() as directory:
                shared = profile == 'shared-haskell-v1'
                path = Path(directory) / ('M.hs' if shared else 'M.emlf')
                prefix = (MARKER + APPROVED if shared else
                          '-- mlf:syntax mlf-haskell-v1\n' if profile == 'mlf-haskell-v1' else '')
                data = (prefix + f'module {name} where {{}}\n').encode()
                path.write_bytes(data)
                digest = hashlib.sha256(data).hexdigest()
                if valid:
                    self.assertEqual(NATIVE.read_crate_source(path, digest), (name, profile))
                else:
                    with self.assertRaises(ValueError):
                        NATIVE.read_crate_source(path, digest, entry=True)

    def test_shared_whitespace_throughout_source(self):
        for gap in ['\t', '\r', '\v', '\f', '\N{NO-BREAK SPACE}', '\N{EM SPACE}', '\u202f']:
            for text in [gap + MARKER + APPROVED + BODY, MARKER + APPROVED + BODY.replace(' Example', gap + 'Example'),
                         MARKER + APPROVED + BODY + gap, MARKER.replace('-- ', '--' + gap) + APPROVED + BODY]:
                with self.subTest(gap=repr(gap), text=text):
                    with self.assertRaisesRegex(ValueError, 'spaces-only whitespace|space after --'):
                        BUILD.source_header('Example.hs', text)
        # A CR after a pragma is outside it. A CR at the end of a line
        # comment is inside the comment (only LF terminates the comment).
        with self.assertRaisesRegex(ValueError, 'spaces-only whitespace'):
            BUILD.source_header('Example.hs', (MARKER + APPROVED + BODY).replace('\n', '\r\n'))
        allowed = MARKER.replace('\n', '\r\n') + APPROVED.replace(', ', ',\t') + BODY
        self.assertEqual(BUILD.source_header('Example.hs', allowed), ('Example', 'shared-haskell-v1'))

    def test_comments_strings_and_identifier_primes_keep_their_boundaries(self):
        prefix = MARKER + APPROVED
        for body in [
            'module {- outer\t{- x\r -}\v-} M where {} -- space first\t\r\n',
            'module M where { x\' = "tab\\t -- {- \\" \xa0\u2003" }',
            'module M where { x = "left\\\t\n\\right" }',
        ]:
            with self.subTest(body=body):
                self.assertEqual(BUILD.source_header('M.hs', prefix + body), ('M', 'shared-haskell-v1'))
        for expression in ['"raw\t"', '"line\nbreak"', '"left\\\xa0\\right"', "'\t'", r"'\t'", "' '"]:
            with self.subTest(expression=expression), self.assertRaises(ValueError):
                BUILD.source_header('M.hs', prefix + 'module M where { x = ' + expression + ' }')
        self.assertEqual(NATIVE.source_profile('M.hs', (prefix + "module M where { x = ' ' }").encode()),
                         'shared-haskell-v1')

    def test_export_list_must_reach_the_header_where(self):
        prefix = MARKER + APPROVED
        valid = "module M (T(..), f') {- ) -} where { data T = T; f' = 1 }"
        self.assertEqual(BUILD.source_header('M.hs', prefix + valid), ('M', 'shared-haskell-v1'))
        for header in ['module M (T(..)', 'module M (f) {- where -} main = 1']:
            with self.subTest(header=header), self.assertRaises(ValueError):
                BUILD.source_header('M.hs', prefix + header)

    def test_shared_build_inventory_cannot_claim_a_nested_comment_header(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            (root / 'shared-sources.toml').write_text(manifest_toml.dumps({
                'format': 1, 'source_syntax': 'shared-haskell-v1',
                'modules': [{'module': 'Fake', 'path': 'Example.hs'}],
            }))
            text = "{- outer {-\nmodule Fake where\n-} -}\n" + MARKER + APPROVED + "module {- head -} P'_1.Mod_B' where {}"
            (root / 'Example.hs').write_text(text)
            self.assertEqual(BUILD.source_header('Example.hs', text), ("P'_1.Mod_B'", 'shared-haskell-v1'))
            with patch.object(BUILD, 'ROOT', root), self.assertRaisesRegex(RuntimeError, 'module identity mismatch'):
                BUILD.load_manifest()

    def test_source_whitespace_matches_bootstrap_unicode(self):
        whitespace = {9, 10, 11, 12, 13, 32, 160, 5760, *range(8192, 8203), 8239, 8287, 12288}
        for cp in sorted(whitespace | {28, 29, 30, 31, 133, 8232, 8233}):
            text = chr(cp) + MARKER + BODY
            expected = ['shared-haskell-v1'] if cp in whitespace else []
            with self.subTest(codepoint=cp):
                self.assertEqual(BUILD.source_prologue_markers(text), expected)
                self.assertEqual(SNAPSHOT.source_prologue_markers(text), expected)

    def test_build_inventory_rejects_comment_only_marker(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            (root / 'shared-sources.toml').write_text(manifest_toml.dumps({
                'format': 1, 'source_syntax': 'shared-haskell-v1',
                'modules': [{'module': 'Example', 'path': 'Example.hs'}],
            }))
            (root / 'Example.hs').write_text('{-\n' + MARKER + '-}\n' + BODY)
            with patch.object(BUILD, 'ROOT', root):
                with self.assertRaisesRegex(RuntimeError, 'shared-haskell-v1 marker'):
                    BUILD.load_manifest()

    def test_tuple_sections_optional_extension_allowlist(self):
        tuple_sections = '{-# LANGUAGE TupleSections #-}\n'
        mlf = '-- mlf:syntax mlf-haskell-v1\n'
        split_with_ext = tuple_sections + MARKER + APPROVED
        combined = MARKER + APPROVED.replace('OverloadedStrings #-}', 'OverloadedStrings, TupleSections #-}')
        for source in (split_with_ext + BODY, combined + BODY):
            with self.subTest(source=source):
                self.assertEqual(BUILD.source_header('Example.hs', source), ('Example', 'shared-haskell-v1'))
                self.assertEqual(NATIVE.source_profile('Example.hs', source.encode()), 'shared-haskell-v1')
        self.assertEqual(
            NATIVE.source_profile('Example.emlf', (mlf + tuple_sections + BODY).encode()),
            'mlf-haskell-v1',
        )
        self.assertEqual(
            BUILD.source_header('Example.emlf', mlf + '{-# LANGUAGE RankNTypes, RankNTypes #-}\n' + BODY),
            ('Example', 'mlf-haskell-v1'),
        )
        self.assertEqual(
            NATIVE.source_profile('Example.emlf', (mlf + '{-# LANGUAGE RankNTypes, RankNTypes #-}\n' + BODY).encode()),
            'mlf-haskell-v1',
        )
        for bad in (
            split_with_ext + tuple_sections + BODY,
            MARKER + APPROVED.replace('RankNTypes, ', 'TupleSections, ') + BODY,
            split_with_ext + '{-# LANGUAGE GADTs #-}\n' + BODY,
            '{-# TupleSections #-}\n' + MARKER + APPROVED + BODY,
            '{-# RankNTypes #-}\n' + MARKER + APPROVED + BODY,
        ):
            with self.subTest(bad=bad):
                with self.assertRaisesRegex(ValueError, 'approved LANGUAGE extension set'):
                    BUILD.source_header('Example.hs', bad)
                with self.assertRaisesRegex(ValueError, 'approved LANGUAGE extension set'):
                    NATIVE.source_profile('Example.hs', bad.encode())
        for bad in (
            mlf + tuple_sections + '{-# LANGUAGE GADTs #-}\n' + BODY,
            mlf + '{-# TupleSections #-}\n' + BODY,
            mlf + '{-# RankNTypes #-}\n' + BODY,
        ):
            with self.subTest(bad=bad):
                with self.assertRaisesRegex(ValueError, 'unsupported LANGUAGE pragma in mlf-haskell-v1'):
                    BUILD.source_header('Example.emlf', bad)
                with self.assertRaisesRegex(ValueError, 'unsupported LANGUAGE pragma in mlf-haskell-v1'):
                    NATIVE.source_profile('Example.emlf', bad.encode())
        for bad in (
            mlf + '{-# LANGUAGE TupleSections, TupleSections #-}\n' + BODY,
            mlf + tuple_sections + tuple_sections + BODY,
            mlf + '{-# LANGUAGE RankNTypes, TupleSections #-}\n' + tuple_sections + BODY,
        ):
            with self.subTest(bad=bad):
                with self.assertRaisesRegex(ValueError, 'duplicate optional LANGUAGE pragma in mlf-haskell-v1'):
                    BUILD.source_header('Example.emlf', bad)
                with self.assertRaisesRegex(ValueError, 'duplicate optional LANGUAGE pragma in mlf-haskell-v1'):
                    NATIVE.source_profile('Example.emlf', bad.encode())


if __name__ == '__main__':
    unittest.main()
