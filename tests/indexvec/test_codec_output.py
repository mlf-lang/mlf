"""Check the native wire probe's acceptance, rejection output, and producer object reuse."""

import hashlib
from pathlib import Path
import tempfile
from types import SimpleNamespace
import unittest
from unittest import mock

import run as indexvec_run
from run import (
    DEFAULT_TIMEOUT,
    HERE,
    PRODUCER_PACKAGES,
    authenticate_producer_objects,
    check_codec_output,
    local_probe_modules,
    prepare_producer,
    probe_compile_command,
    probe_link_command,
    producer_ghc_flags,
    rejected_ghc_command,
    sha,
    verify_readonly_objects,
)
from artifact_binary_reference import explicit_document


class CodecOutputTests(unittest.TestCase):
    def setUp(self):
        self.case = SimpleNamespace(name="wire-case", data=b"wire bytes")

    def test_accepts_one_rejection_with_reason(self):
        check_codec_output(self.case, b"E invalid magic\n")

    def test_rejects_missing_or_malformed_rejection(self):
        for output in (
            b"", b"garbage\n", b"OK\n", b"E invalid magic", b"E\n", b"E \n", b"E \t\n",
            b"E invalid magic\r\n", b"E invalid magic\ngarbage\n", b"E invalid magic\n\n",
        ):
            with self.subTest(output=output), self.assertRaisesRegex(ValueError, "one rejection line"):
                check_codec_output(self.case, output)

    def test_acceptance_requires_exact_graph_and_sha(self):
        # One UTF-8 text node referenced twice by one root tests physical and
        # expanded accounting separately, including the encoded byte length.
        data = explicit_document(["λ"], [(2, 0), (3, (42, (0, 0)))], [1])
        case = SimpleNamespace(name="shared-text", data=data)
        digest = hashlib.sha256(data).hexdigest().encode() + b"\n"
        graph = f"2\n1\n1\n1\n2\nλ\n2\n3\n42\n2\n0\n0\n{len(data)}\n2\n2\n1\n2\n2\n2\n3\n4\n7\n".encode()
        check_codec_output(case, b"OK\n" + graph + digest)
        with self.assertRaisesRegex(ValueError, "acceptance differs"):
            check_codec_output(case, b"E invalid magic\n" + digest)
        with self.assertRaisesRegex(ValueError, "roundtrip exactly"):
            check_codec_output(case, b"OK\n" + graph + b"0" * 64 + b"\n")
        fields = graph.splitlines(keepends=True)
        for i in range(len(fields)):
            with self.subTest(field=i), self.assertRaisesRegex(ValueError, "graph differs"):
                changed = b"".join(fields[:i] + [b"99999\n"] + fields[i + 1:])
                check_codec_output(case, b"OK\n" + changed + digest)
        for changed in (b"", b"garbage\n", graph + b"extra\n"):
            with self.subTest(changed=changed), self.assertRaisesRegex(ValueError, "graph differs"):
                check_codec_output(case, b"OK\n" + changed + digest)


class ReferenceCompilerTests(unittest.TestCase):
    def test_relative_reference_builds_both_providers(self):
        with tempfile.TemporaryDirectory(dir=Path.cwd()) as tmp:
            root = Path(tmp)
            reference = root / "previous"
            reference.touch()
            candidate = root / "candidate"
            producers = {}

            def compile_or_run(argv, **kwargs):
                if "-o" in argv:
                    prefix = argv[-1]
                    producers[prefix.name] = argv[0]
                    for suffix in (".mlfci", ".mlfco", ".queries"):
                        prefix.with_suffix(suffix).touch()

            with mock.patch("crates.crate_cli.detect", return_value="build"):
                indexvec_run.check_crates(
                    compile_or_run, root / "checks", candidate, reference.relative_to(Path.cwd())
                )
            for name in ("qualified-library", "score-library"):
                self.assertEqual(producers[name], reference.resolve())
            for name in ("qualified-client", "score-client"):
                self.assertEqual(producers[name], candidate)


class ProducerReuseTests(unittest.TestCase):
    def _make_objects(self, root: Path):
        objects = root / "objects"
        (objects / "Bootstrap").mkdir(parents=True)
        files = {
            "objects/Bootstrap/Types.o": b"types-obj",
            "objects/Bootstrap/Types.hi": b"types-hi",
            "objects/Main.o": b"main-obj",
            "objects/Main.hi": b"main-hi",
        }
        inventory = {}
        for rel, body in files.items():
            path = root / rel
            path.write_bytes(body)
            inventory[rel] = sha(path)
        return objects, inventory

    def test_default_timeout_allows_slow_runner_margin(self):
        self.assertEqual(DEFAULT_TIMEOUT, 600)

    def test_authenticate_producer_objects_and_readonly_check(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp).resolve()
            objects, inventory = self._make_objects(root)
            link_objects, snapshot = authenticate_producer_objects(objects, inventory)
            self.assertEqual(link_objects, [objects / "Bootstrap/Types.o"])
            self.assertIn("Main.o", snapshot)
            self.assertIn("Main.hi", snapshot)
            verify_readonly_objects(objects, snapshot)

            # Mutating any file (including Main.hi) fails post-check.
            (objects / "Main.hi").write_bytes(b"mutated")
            with self.assertRaisesRegex(ValueError, "modified"):
                verify_readonly_objects(objects, snapshot)

    def test_authenticate_producer_objects_rejects_tampering_and_symlinks(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp).resolve()
            objects, inventory = self._make_objects(root)

            with self.assertRaisesRegex(ValueError, "omitted"):
                authenticate_producer_objects(objects, {})
            with self.assertRaisesRegex(ValueError, "omitted"):
                authenticate_producer_objects(objects, None)

            for bad_key in ("../escape.o", "/abs/Foo.o", "other/Foo.o"):
                with self.subTest(bad_key=bad_key), self.assertRaisesRegex(ValueError, "unsafe"):
                    authenticate_producer_objects(objects, {bad_key: "0" * 64})

            # Digest mismatch
            bad_digest = dict(inventory)
            bad_digest["objects/Bootstrap/Types.o"] = "0" * 64
            with self.assertRaisesRegex(ValueError, "changed"):
                authenticate_producer_objects(objects, bad_digest)

            # Missing listed file
            extra_listed = dict(inventory)
            extra_listed["objects/Bootstrap/Missing.o"] = "0" * 64
            with self.assertRaisesRegex(ValueError, "path set differs"):
                authenticate_producer_objects(objects, extra_listed)

            # Stray unlisted file
            stray = objects / "Bootstrap/Stray.hi"
            stray.write_bytes(b"stray")
            with self.assertRaisesRegex(ValueError, "path set differs"):
                authenticate_producer_objects(objects, inventory)
            stray.unlink()

            # Symlink inside objects
            link = objects / "Bootstrap/Link.o"
            link.symlink_to(objects / "Bootstrap/Types.o")
            with self.assertRaisesRegex(ValueError, "symlink"):
                authenticate_producer_objects(objects, inventory)
            link.unlink()

            # Symlinked objects directory itself
            sym_dir = root / "objects-link"
            sym_dir.symlink_to(objects)
            with self.assertRaisesRegex(ValueError, "symlink"):
                authenticate_producer_objects(sym_dir, inventory)

            # Only Main.{o,hi} leaves no linkable library objects
            only_main_root = root / "only-main"
            only_main_obj = only_main_root / "objects"
            only_main_obj.mkdir(parents=True)
            (only_main_obj / "Main.o").write_bytes(b"m")
            (only_main_obj / "Main.hi").write_bytes(b"h")
            only_main_inv = {
                "objects/Main.o": sha(only_main_obj / "Main.o"),
                "objects/Main.hi": sha(only_main_obj / "Main.hi"),
            }
            with self.assertRaisesRegex(ValueError, "no authenticated linkable"):
                authenticate_producer_objects(only_main_obj, only_main_inv)

    def test_producer_ghc_flags_and_commands(self):
        flags_o2 = producer_ghc_flags({"optimization": "2"})
        self.assertIn("-O0", flags_o2)
        self.assertNotIn("-O2", flags_o2)
        self.assertIn("-hide-all-packages", flags_o2)
        for pkg in PRODUCER_PACKAGES:
            self.assertIn(pkg, flags_o2)

        flags_o0 = producer_ghc_flags({"optimization": "0"})
        self.assertEqual(flags_o0, flags_o2)

        with self.assertRaisesRegex(ValueError, "unsupported producer optimization"):
            producer_ghc_flags({"optimization": "1"})

        ctx = {
            "ghc": "/opt/ghc/bin/ghc",
            "cc": "/usr/bin/cc",
            "old_objects": Path("/producer/objects"),
            "link_objects": [Path("/producer/objects/Bootstrap/Types.o")],
            "objects_before": {},
            "ghc_flags": flags_o2,
        }
        compile_cmd = probe_compile_command(ctx, HERE / "Graphs.hs", Path("/out/Graphs"))
        self.assertEqual(compile_cmd[:2], ["/opt/ghc/bin/ghc", "-c"])
        self.assertIn("-i/producer/objects", compile_cmd)
        self.assertIn("-i/out/Graphs", compile_cmd)
        self.assertEqual(
            compile_cmd[-5:],
            ["-o", "/out/Graphs/Graphs.o", "-ohi", "/out/Graphs/Graphs.hi", str(HERE / "Graphs.hs")],
        )

        graphs_modules = local_probe_modules("Graphs")
        self.assertEqual(graphs_modules[-1], HERE / "Graphs.hs")
        self.assertIn(HERE / "OptimizationLLVM.hs", graphs_modules[:-1])
        self.assertEqual(local_probe_modules("DeclQueryControls"), [HERE / "DeclQueryControls.hs"])

        with tempfile.TemporaryDirectory() as tmp:
            src_dir = Path(tmp)
            (src_dir / "Leaf.hs").write_text("module Leaf where\nimport Bootstrap.Types\n")
            (src_dir / "Mid.hs").write_text("module Mid where\nimport qualified Leaf as L\n")
            (src_dir / "Entry.hs").write_text("module Main where\nimport Mid\n")
            self.assertEqual(
                [p.stem for p in local_probe_modules("Entry", src_dir)],
                ["Leaf", "Mid", "Entry"],
            )
            (src_dir / "CycA.hs").write_text("module CycA where\nimport CycB\n")
            (src_dir / "CycB.hs").write_text("module CycB where\nimport CycA\n")
            with self.assertRaisesRegex(ValueError, "cyclic"):
                local_probe_modules("CycA", src_dir)
            with self.assertRaisesRegex(ValueError, "missing probe source"):
                local_probe_modules("NoSuchProbe", src_dir)

        link_cmd = probe_link_command(
            ctx,
            [Path("/out/Graphs/Graphs.o"), Path("/out/Graphs/OptimizationLLVM.o")],
            [Path("/out/host.o")],
            Path("/out/Graphs/probe"),
        )
        self.assertEqual(
            link_cmd[-6:],
            [
                "/out/Graphs/Graphs.o",
                "/out/Graphs/OptimizationLLVM.o",
                "/producer/objects/Bootstrap/Types.o",
                "/out/host.o",
                "-o",
                "/out/Graphs/probe",
            ],
        )

        reject_cmd = rejected_ghc_command(ctx, HERE / "DomainMismatch.hs")
        self.assertEqual(reject_cmd[:2], ["/opt/ghc/bin/ghc", "-c"])
        self.assertEqual(
            reject_cmd[-4:],
            ["-i", "-i/producer/objects", "-fno-code", str(HERE / "DomainMismatch.hs")],
        )

    def test_prepare_producer_checks_disjoint_output_symlink_and_compiler_match(self):
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp).resolve()
            producer_dir = base / "shared-ghc"
            objects, inventory = self._make_objects(producer_dir)
            (producer_dir / "bin").mkdir(parents=True)
            emlf = producer_dir / "bin/emlf"
            emlf.write_bytes(b"emlf")
            other_emlf = base / "other-emlf"
            other_emlf.write_bytes(b"other")
            receipt = producer_dir / "receipt.json"
            receipt.write_text("{}\n")
            sym_receipt = base / "receipt-link.json"
            sym_receipt.symlink_to(receipt)
            out = base / "indexvec-out"

            with self.assertRaisesRegex(ValueError, "real regular"):
                prepare_producer(sym_receipt, emlf, out)

            with self.assertRaisesRegex(ValueError, "disjoint"):
                prepare_producer(receipt, emlf, producer_dir / "inside")

            with self.assertRaisesRegex(ValueError, "disjoint"):
                prepare_producer(receipt, emlf, base)

            with self.assertRaisesRegex(ValueError, "does not match producer"):
                prepare_producer(receipt, other_emlf, out)

            fake_producer = {
                "optimization": "2",
                "ghc": {"path": "/opt/ghc/bin/ghc"},
                "cc": {"path": "/usr/bin/cc"},
                "object_inputs": inventory,
            }
            with mock.patch.object(indexvec_run, "authenticate_build", return_value=fake_producer) as auth:
                ctx = prepare_producer(receipt, emlf, out, root=base)
            auth.assert_called_once_with(receipt, producer_dir / "bin", root=base)
            self.assertEqual(ctx["old_objects"], objects)
            self.assertEqual(ctx["link_objects"], [objects / "Bootstrap/Types.o"])
            self.assertEqual(ctx["ghc"], "/opt/ghc/bin/ghc")
            self.assertEqual(ctx["cc"], "/usr/bin/cc")


if __name__ == "__main__":
    unittest.main()
