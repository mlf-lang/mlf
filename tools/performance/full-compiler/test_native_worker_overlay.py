import hashlib
from pathlib import Path
import tempfile
import unittest

import native_worker_overlay as overlay


SOURCE = Path(__file__).resolve().parents[3]


class NativeWorkerOverlayTests(unittest.TestCase):
    def test_separate_overlay_and_original(self):
        original = SOURCE / "libraries/mlf-llvm/Bootstrap/LLVM"
        def hashes():
            return [hashlib.sha256((original / name).read_bytes()).digest()
                    for name in ("Codegen.hs", "Optimize.hs")]
        before = hashes()
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "case"
            overlay.write_overlay(SOURCE, out, ["mlf-foundation", "mlf-crates"])
            self.assertEqual(list((out / "names").iterdir()), [])
            code = (out / "overlay/Bootstrap/LLVM/Codegen.hs").read_text(encoding="utf-8")
            self.assertEqual(code.count("profileName name ("), 3)
            self.assertIn('["mlf-foundation", "mlf-crates"]', code)
            self.assertIn((out / "names").resolve().as_posix() + "/", code)
            with self.assertRaises(FileExistsError):
                overlay.write_overlay(SOURCE, out, ["mlf-crates"])
        self.assertEqual(before, hashes())

    def test_bad_crate_and_changed_anchor(self):
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "case"
            for names in ([], ["../other"], ["quote\""]):
                with self.assertRaises(ValueError):
                    overlay.write_overlay(SOURCE, out, names)
            self.assertFalse(out.exists())
        for text in ("nothing here", "anchor anchor"):
            with self.assertRaises(ValueError):
                overlay.replace(text, "anchor", "modified")


if __name__ == "__main__":
    unittest.main()
