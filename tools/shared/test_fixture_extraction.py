"""Check the layout boundaries used by the permission and binary writer controls."""
from pathlib import Path
import runpy
import sys
import unittest

import bitstream_fixture as wire

ROOT = Path(__file__).resolve().parents[2]
# The permission runner adds the test framework to its module search path.
saved_path = sys.path[:]
try:
    candidate_graph = runpy.run_path(str(ROOT / 'tools/performance/permission-view/run_controls.py'))['candidate_graph']
finally:
    sys.path[:] = saved_path


class FixtureExtraction(unittest.TestCase):
    def test_rename_only_the_module_header(self):
        graph = b'module Bootstrap.Graph where\n'
        codec = 'module Bootstrap.Bitstream\n  ( Value (..),\n    encode,\n  )\nwhere\n'
        prefix = '-- module Bootstrap.Graph where\n'
        body = 'import Bootstrap.Std\nprivate = 42\n'
        self.assertEqual(candidate_graph(prefix.encode() + graph + body.encode()),
                         (prefix + 'module CandidateGraph where\n' + body).encode())
        self.assertEqual(wire.candidate_wire(prefix + codec + body),
                         prefix + 'module CandidateWire where\n' + body)
        for source in (b'', graph * 2, graph + b'module Other where\n', graph.rstrip() + b' {\n'):
            with self.assertRaises(ValueError):
                candidate_graph(source)
        for source in ('', codec * 2, codec + 'module Other where\n', codec.replace('where', 'where {')):
            with self.assertRaises(ValueError):
                wire.candidate_wire(source)

    def test_writer_slices(self):
        source = ('putBits :: T\nputText :: T\npackedBits :: T\npackedByte bytes x = x\n'
                  'packedVar bytes x = x\npackWriterState :: T\npackedRefs :: T\n'
                  'packedFinish bytes x = x\nencodeTables :: T\nputOwnedSymbolSizes :: T\n'
                  'readByteBitsIO :: T\n')
        self.assertEqual(wire.packed_writers(source),
                         'packedBits :: T\npackedByte bytes x = x\npackedVar bytes x = x\n'
                         'packWriterState :: T\npackedFinish bytes x = x\n')
        self.assertEqual(wire.symbol_writers(source),
                         'putBits :: T\n\npackWriterState :: T\n\nputOwnedSymbolSizes :: T\n')

    def test_actual_symbol_writers(self):
        source = (ROOT / 'libraries/mlf-crates/Bootstrap/Bitstream.hs').read_text()
        writers = wire.symbol_writers(source)
        for name in ('putBits', 'packWriterState', 'putOwnedSymbolSizes', 'putOwnedSymbols'):
            self.assertIn(name + ' ::', writers)
        self.assertNotIn('readByteBitsIO', writers)

    def test_reject_missing_duplicate_and_reversed_boundaries(self):
        for extract, lines in [
                (wire.packed_writers, ['packedBits ::', 'packedByte bytes x', 'packedVar bytes y',
                                       'packedRefs ::', 'packedFinish bytes z', 'encodeTables ::']),
                (wire.symbol_writers, ['putBits ::', 'putText ::', 'packWriterState ::',
                                       'packedRefs ::', 'putOwnedSymbolSizes ::', 'readByteBitsIO ::'])]:
            for i, line in enumerate(lines):
                for replacement in ([], [line, line]):
                    with self.subTest(line=line, count=len(replacement)), self.assertRaises(ValueError):
                        extract('\n'.join(lines[:i] + replacement + lines[i+1:]))
                if i:
                    with self.subTest(reversed_at=line), self.assertRaises(ValueError):
                        extract('\n'.join(lines[:i-1] + [line, lines[i-1]] + lines[i+1:]))

    def test_require_a_single_standalone_marker(self):
        marker = '-- INSERT_ACTUAL_PACKED_WRITERS'
        self.assertEqual(wire.insert_writers(marker + '\nmain', marker, 'body'), 'body\nmain')
        for template in ('', marker + '\n' + marker, marker + '_EXTRA', '  ' + marker):
            with self.assertRaises(ValueError):
                wire.insert_writers(template, marker, 'body')


if __name__ == '__main__':
    unittest.main()
