import hashlib
from pathlib import Path
import tempfile
import unittest

import map_read_overlay as overlay


class MapReadOverlayTests(unittest.TestCase):
    def test_reads_only_code_and_preserves_locations(self):
        path = "libraries/mlf-test/Bootstrap/Example.hs"
        src = b'''module Bootstrap.Example where {
  import qualified Bootstrap.IntMap as Map;
  a = Map.lookup k m; b = Map.member k m; -- Map.get unused
  quoted = "Map.lookup"; {- Map.get
  {- Map.notMember -} " -} visible = Map.findWithDefault x k m;
  more = Map.lookup' k m; other = Example.Map.member k m;
}'''
        sites = []
        changed = overlay.instrument(path, src, sites).decode()
        self.assertEqual([(r["id"], r["line"], r["operation"]) for r in sites],
                         [(0, 3, "lookup"), (1, 3, "member"), (2, 5, "findWithDefault")])
        self.assertIn("MlfIntMapSites.at3 2 Map.findWithDefault", changed)
        self.assertIn('quoted = "Map.lookup"', changed)
        self.assertIn("Example.Map.member k m", changed)
        self.assertIn("Map.lookup' k m", changed)

    def test_optimizer_wrapper_and_its_nested_map_call_have_distinct_sites(self):
        path = "libraries/mlf-llvm/Bootstrap/LLVM/Optimize.hs"
        raw = b'''  import qualified Bootstrap.IntMap as IM;
  usesName :: Name -> Tree -> Bool;
  usesName name tree = case tree of {
    Indexed counts -> IM.member name counts };
  a = usesName n t; b = IM.member k m; c = Other.usesName n t;
'''
        sites = []
        output = overlay.instrument(path, raw, sites).decode()
        self.assertEqual([s["operation"] for s in sites], ["member", "usesName", "member"])
        self.assertIn("usesName name tree = case", output)
        self.assertIn("Other.usesName n t", output)
        self.assertEqual([s["line"] for s in sites], [4, 5, 5])
        sites = []
        self.assertIsNone(overlay.instrument(path, b"-- import qualified Bootstrap.IntMap as IM;\n", sites))
        with self.assertRaisesRegex(ValueError, "unterminated"):
            overlay.instrument(path, raw + b"{- not closed", sites)

    def test_preparation_is_reproducible_and_leaves_sources_intact(self):
        with tempfile.TemporaryDirectory() as tmp:
            folder = Path(tmp)
            source = folder / "repo/libraries/mlf-core/Bootstrap/X.hs"
            source.parent.mkdir(parents=True)
            contents = b"  import qualified Bootstrap.IntMap as M;\r\n  f = M.get;\r\n"
            source.write_bytes(contents)
            repo = folder / "repo"
            docs = [overlay.prepare(repo, folder / name) for name in ("one", "two")]
            self.assertEqual(docs[0], docs[1])
            self.assertEqual(source.read_bytes(), contents)
            module = docs[0]["modules"]["Bootstrap/X.hs"]
            file = folder / "one/overlay/Bootstrap/X.hs"
            self.assertEqual(module["source"], hashlib.sha256(contents).hexdigest())
            self.assertEqual(module["overlay"], hashlib.sha256(file.read_bytes()).hexdigest())
            self.assertIn(b"#define NSITES 1\n", (folder / "one/count.c").read_bytes())
            with self.assertRaises(FileExistsError):
                overlay.prepare(repo, folder / "one")

    def test_counter_shape_and_integer_range(self):
        sites = [dict(id=0, operation="member"), dict(id=1, operation="lookup")]
        self.assertEqual([s["evaluations"] for s in overlay.read_counts(sites, b"0\n18446744073709551615\n")],
                         [0, 2**64 - 1])
        for invalid in [b"", b"1", b"1\n2\n3", b"0\n-1", b"0\n1.0", b"0\n18446744073709551616"]:
            with self.subTest(invalid=invalid), self.assertRaises(ValueError):
                overlay.read_counts(sites, invalid)
        with self.assertRaises(ValueError):
            overlay.read_counts(sites[::-1], b"0\n1\n")


if __name__ == "__main__":
    unittest.main()
