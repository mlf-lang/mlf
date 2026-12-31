"""Black-box eligibility and failure controls for intra-install GHC reuse."""
import importlib.util
from pathlib import Path
import shutil
import tempfile
import unittest
from unittest import mock

import manifest_toml

HERE = Path(__file__).resolve().parent


def load(name):
    spec = importlib.util.spec_from_file_location(name, HERE / (name + ".py"))
    result = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(result)
    return result


G = load("generator_modules")
N = load("native_install")
V = load("verify_prepared_libraries")


class HandoffTests(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.job = Path(tmp.name).resolve()
        self.root = self.job / "sources"
        self.objects = self.job / "build/generate-prepared-libraries-objects"
        self.dest = self.job / "native/first/objects"
        self.dest.mkdir(parents=True)
        self.manifest = {"source_roots": ["libraries"],
                         "modules": [{"module": "Example.Pair", "path": "libraries/Example/Pair.hs"}]}
        self.write(self.root / "shared-sources.toml", manifest_toml.dumps(self.manifest))
        self.write(self.root / "libraries/Example/Pair.hs", "module Example.Pair where")
        self.write(self.root / "host/ghc/MLF/Primitive.hs", "module MLF.Primitive where")
        for name in ["Example/Pair", "MLF/Primitive", "Main"]:
            for suffix in [".o", ".hi"]:
                self.write(self.objects / (name + suffix), name + suffix)
        tool = self.root / "tools/shared/verify_prepared_libraries.py"
        tool.parent.mkdir(parents=True)
        shutil.copyfile(HERE / tool.name, tool)
        self.ghc, self.cc = self.job / "ghc", self.job / "cc"
        for path in [self.ghc, self.cc]:
            self.write(path, path.name)
        commands = V.producer_commands(self.root, self.job, self.manifest, str(self.ghc), str(self.cc), 4)
        self.first = {"complete": True, "immutable_inputs_verified_after": True, "ghc_jobs": 4,
                      "commands": [{"argv": a, "label": k, "exit_code": 0} for k, a in commands.items()],
                      "tools": {str(p): G.sha(p) for p in (self.ghc, self.cc)},
                      "native_module_seed": {"toolchain_sha256": "b" * 64, "modules": G.inventory(self.job)}}
        identity = mock.patch.object(G, "identity", return_value="b" * 64)
        self.identity = identity.start()
        self.addCleanup(identity.stop)

    @staticmethod
    def write(path, text):
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)

    def seed(self):
        return G.seed(self.job, self.first, self.dest, self.ghc, self.cc)

    def test_seed_copies_only_paired_objects_and_not_main(self):
        self.assertEqual(self.seed(), G.digest(self.first["native_module_seed"]))
        for name in ("Example/Pair.o", "Example/Pair.hi", "MLF/Primitive.o", "MLF/Primitive.hi"):
            self.assertEqual((self.dest / name).read_text(), name)
            self.assertFalse((self.dest / name).samefile(self.objects / name))
        self.assertFalse((self.dest / "Main.o").exists())
        self.assertFalse((self.dest / "Main.hi").exists())
        with self.assertRaises(ValueError):
            self.seed()

    def test_fresh_rebuild_has_no_handoff(self):
        def command(fresh):
            return N.commands(self.root, self.job, {}, self.first, fresh)["producer"]

        first, fresh = command(False), command(True)
        self.assertNotIn("-fforce-recomp", first)
        self.assertIn("-fforce-recomp", fresh)
        self.assertIn(str(self.dest), first)
        self.assertIn(str(self.job / "native/fresh/objects"), fresh)
        self.assertIn(str(self.root / "tools/experimental/prepared-libraries/GenerateNative.hs"), first)
        self.dest = self.job / "native/fresh/objects"
        self.dest.mkdir(parents=True)
        with self.assertRaises(ValueError):
            self.seed()
        self.first.pop("native_module_seed")
        self.assertEqual(command(True), fresh)
        self.assertEqual(command(False), first[:1] + ["-fforce-recomp"] + first[1:])

    def test_changed_dependency_or_object_is_not_imported(self):
        for path in [self.root / "libraries/Example/Pair.hs", self.objects / "Example/Pair.o",
                     self.objects / "Example/Pair.hi", self.ghc, self.cc]:
            old = path.read_bytes()
            path.write_bytes(old + b"x")
            with self.subTest(path=path), self.assertRaises(ValueError):
                self.seed()
            path.write_bytes(old)
            self.assertEqual(list(self.dest.iterdir()), [])

    def test_missing_pair_and_unexpected_generated_module(self):
        for name in ("MLF/PreparedLibraryData.hi", "MLF/PreparedNativeData.o", "Unexpected.hi"):
            path = self.objects / name
            self.write(path, "unexpected")
            with self.subTest(name=name), self.assertRaises(ValueError):
                self.seed()
            path.unlink()
        (self.objects / "Example/Pair.o").unlink()
        with self.assertRaises(ValueError):
            self.seed()

    def test_object_symlink_even_with_identical_bytes(self):
        path = self.objects / "Example/Pair.hi"
        path.rename(self.job / "copied")
        path.symlink_to(self.job / "copied")
        with self.assertRaises(ValueError):
            self.seed()

    def test_toolchain_or_package_mismatch(self):
        self.identity.return_value = "c" * 64
        with self.assertRaises(ValueError):
            self.seed()
        self.assertEqual(list(self.dest.iterdir()), [])

    def test_incomplete_or_noncanonical_producer(self):
        for key in ("complete", "immutable_inputs_verified_after"):
            self.first[key] = False
            with self.subTest(key=key), self.assertRaises(ValueError):
                self.seed()
            self.first[key] = True
        row, = [r for r in self.first["commands"] if r["label"] == "build-generate-prepared-libraries"]
        for changed in (["-O0"], ["-I/overlay"], ["-fno-code"]):
            row["argv"].extend(changed)
            with self.subTest(changed=changed), self.assertRaises(ValueError):
                self.seed()
            row["argv"].pop()
        row["argv"][0] = "/different/ghc"
        with self.assertRaises(ValueError):
            self.seed()
        self.identity.assert_not_called()


if __name__ == "__main__":
    unittest.main()
