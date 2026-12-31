"""Offline acceptance controls. No Haskell build, downloaded sources or network."""
import io
import json
import os
import shutil
from pathlib import Path
import sys
import tarfile
import tempfile
import tomllib
from types import SimpleNamespace
import unittest
from unittest.mock import patch

if __package__:
    from . import test_hackage_mtl as gate
else:
    import test_hackage_mtl as gate


def family(prefix, names):
    return {prefix + name for name in names.split()}


TRANS = family("Control.Monad.Trans.", """
    Accum Class Cont Except Identity Maybe Reader RWS RWS.CPS RWS.Lazy RWS.Strict
    Select State State.Lazy State.Strict Writer Writer.CPS Writer.Lazy Writer.Strict
""") | {"Control.Applicative.Backwards", "Control.Applicative.Lift", "Control.Monad.Signatures",
       "Data.Functor.Constant", "Data.Functor.Reverse"}
MTL = family("Control.Monad.", """
    Cont Cont.Class Error.Class Except Identity RWS RWS.Class RWS.CPS RWS.Lazy RWS.Strict
    Reader Reader.Class State State.Class State.Lazy State.Strict Trans Writer Writer.Class
    Writer.CPS Writer.Lazy Writer.Strict Accum Select
""")


TOOLS = {tool: {"path": "/fixture/" + tool, "sha256": gate.digest(tool.encode())}
         for tool in ("compiler", "manager", "clang", "pkg-config", "runner")}


def synthetic_archive(pin, modules, bad_member=None):
    # Independent mini-packages exercise the real tar/Cabal reader. They do
    # not impersonate real pins outside the explicitly scoped test patch.
    pkg = pin.partition("-")[0]
    cabal = ("library\n  if impl(ghc<7.11)\n    exposed-modules:\n      Legacy.Only\n"
             "  exposed-modules:\n" + "".join(f"    {m}\n" for m in sorted(modules)))
    entries = {pkg + ".cabal": cabal}
    for mod in modules:
        edge = "import Control.Monad.Signatures ()\n" if pkg == "mtl" else ""
        if mod == "Control.Monad.Reader":
            edge = "import qualified Control.Monad.Reader.Class as R\n"
        if mod == "Control.Monad.Reader.Class":
            edge = "import Control.Monad.Trans.Reader (ReaderT)\n"
        cpp = "{-# LANGUAGE CPP #-}\n" if pkg == "transformers" or mod == "Control.Monad.Cont.Class" else ""
        entries[mod.replace(".", "/") + ".hs"] = f"{cpp}module {mod} where\n{edge}"
    data = io.BytesIO()
    with tarfile.open(fileobj=data, mode="w:gz") as tar:
        for name, text in entries.items():
            member = tarfile.TarInfo(pin + "/" + name)
            if name.endswith(".hs") and bad_member == "symlink":
                member.type = tarfile.SYMTYPE
                member.linkname = pkg + ".cabal"
                tar.addfile(member)
                continue
            raw = text.encode()
            member.size = len(raw)
            tar.addfile(member, io.BytesIO(raw))
            if name.endswith(".hs") and bad_member == "duplicate":
                tar.addfile(member, io.BytesIO(raw))
    return data.getvalue()


class Controls(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.work = Path(temp.name).resolve()
        (self.work / "mlf-base").symlink_to(gate.ROOT / "libraries/mlf-base", target_is_directory=True)
        self.specs = gate.templates()
        self.base = tomllib.loads((self.work / "mlf-base/mlf.toml").read_bytes().decode('utf-8'))
        self.base_id = f"mlf-base/{self.base['version']}/library"

    def unpack(self, *, omit=False, bad_member=None):
        pins = {}
        for pin in gate.PINS:
            names = TRANS if pin.startswith("transformers-") else MTL
            data = synthetic_archive(pin, names - ({"Control.Monad.Reader"} if omit else set()), bad_member)
            (self.work / (pin + ".tar.gz")).write_bytes(data)
            pins[pin] = gate.digest(data)
        with patch.dict(gate.PINS, pins):
            return gate.unpack(self.work, self.specs, self.work)

    def test_exact_manifests(self):
        for pkg, names, version in (("transformers", TRANS, "0.6.3.0"), ("mtl", MTL, "2.3.2")):
            doc = self.specs[pkg]
            self.assertEqual(set(doc["library"]["modules"]), names)
            self.assertEqual(doc["version"], version)
            deps = {"mlf-base": {"path": "../mlf-base"}}
            if pkg == "mtl":
                deps["transformers"] = {"path": "../transformers-0.6.3.0"}
            self.assertEqual(doc["dependencies"], deps)
            self.assertEqual(doc.get("cpp-defines"), {"__MHS__": "1"} if pkg == "mtl" else None)
        self.assertEqual(set(gate.module_paths(self.specs)), TRANS | MTL)
        self.assertFalse(list(gate.FIXTURES.rglob("*.hs")))

    def test_cabal_membership(self):
        with self.assertRaisesRegex(ValueError, "Cabal/module mismatch"):
            self.unpack(omit=True)

    def test_pins_reject_even_one_byte_before_tar_open(self):
        for name in gate.PINS:
            data = b"fixture"
            (self.work / (name + ".tar.gz")).write_bytes(data + b"!")
            with patch.dict(gate.PINS, {name: gate.digest(data)}):
                with self.assertRaisesRegex(ValueError, "SHA-256 mismatch"):
                    gate.read_archive(name, self.work)

    def test_archive_size_and_short_reads(self):
        class ShortReads(io.BytesIO):
            def read(self, size=-1):
                return super().read(min(3, size))

        pin = next(iter(gate.PINS))
        raw = b"exactly at limit"
        archive = self.work / (pin + ".tar.gz")
        with patch.object(gate, "MAX_ARCHIVE", len(raw)), patch.dict(gate.PINS, {pin: gate.digest(raw)}):
            archive.write_bytes(raw)
            self.assertEqual(gate.read_archive(pin, self.work), raw)
            with patch.object(gate, "urlopen", return_value=ShortReads(raw)):
                self.assertEqual(gate.read_archive(pin, None), raw)
            archive.write_bytes(raw + b"!")
            with self.assertRaisesRegex(ValueError, "exceeds"):
                gate.read_archive(pin, self.work)
            with patch.object(gate, "urlopen", return_value=ShortReads(raw + b"!")):
                with self.assertRaisesRegex(ValueError, "exceeds"):
                    gate.read_archive(pin, None)

    def test_duplicate_or_symlink_member(self):
        for bad in ("duplicate", "symlink"):
            with self.subTest(bad=bad), self.assertRaisesRegex(ValueError, "invalid member"):
                self.unpack(bad_member=bad)

    def test_source_inventory(self):
        before = self.unpack()
        self.assertEqual(len(before), 48)
        source = self.work / next(iter(before))
        original = source.read_bytes()
        source.write_bytes(b"X" + original[1:])
        with self.assertRaisesRegex(ValueError, "SHA-256 changed"):
            gate.verify_sources(self.work, before)
        source.unlink()
        with self.assertRaises(ValueError):
            gate.verify_sources(self.work, before)
        source.write_bytes(original)
        extra = source.with_name("Extra.hs")
        extra.write_bytes(b"")
        with self.assertRaises(ValueError):
            gate.verify_sources(self.work, before)
        extra.unlink()
        extra.symlink_to(source)
        report = {}
        with self.assertRaisesRegex(ValueError, "invalid source entry"):
            gate.verify_sources(self.work, before, report=report)
        self.assertFalse(report["unchanged"])
        self.assertEqual(report["changed"], [extra.relative_to(self.work).as_posix()])

    def test_final_snapshot_records_the_same_difference_it_rejects(self):
        receipt = self.work / "receipt.json"
        receipt.write_text("{}")
        args = SimpleNamespace(build_receipt=receipt, mode="probe", tarball_dir=self.work)
        work = self.work / "stage"
        work.mkdir()
        report = {}

        def change_source(work, *unused):
            (work / "changed.hs").write_bytes(b"B")
            return True

        before = {"changed.hs": gate.digest(b"A")}
        after = {"changed.hs": gate.digest(b"B")}
        with patch.object(gate, "authenticate_build"), patch.object(gate, "tool_inputs"), \
                patch.object(gate, "unpack", return_value=before), patch.object(gate, "probe", change_source), \
                patch.object(gate, "hashes", side_effect=[after]) as hashes:
            with self.assertRaisesRegex(ValueError, "SHA-256 changed"):
                gate.check(args, report, work, {})
        hashes.assert_called_once()
        self.assertEqual(report["changed"], ["changed.hs"])
        self.assertEqual(report["after"], after)
        self.assertFalse(report["unchanged"])

    def test_report_rejects_inputs_and_aliases_before_running(self):
        receipt = self.work / "receipt.json"
        pins = [self.work / (name + ".tar.gz") for name in gate.PINS]
        for path in [receipt, *pins]:
            path.write_bytes(b"input")
        alias = self.work / "alias"
        alias.symlink_to(pins[0])
        other = self.work / "other"
        os.link(receipt, other)
        args = SimpleNamespace(build_receipt=receipt, tarball_dir=self.work)
        for path in (receipt, *pins, alias, other, gate.FIXTURES / "mtl-core22-smoke/stdout.txt",
                     gate.FIXTURES / "mtl-2.3.2.mlf.toml"):
            args.report = path
            with self.subTest(path=path), self.assertRaisesRegex(ValueError, "overwrite"):
                gate.validate_report(args, {}, self.work / "stage")
        argv = ["gate", "--build-receipt", str(receipt), "--fetch", "--report", str(receipt)]
        with patch.object(sys, "argv", argv), patch.object(sys, "stderr", io.StringIO()), \
                patch.object(gate, "check") as check, patch.object(gate, "report_json") as write:
            with self.assertRaises(SystemExit) as rejected:
                gate.main()
        self.assertEqual(rejected.exception.code, 2)
        check.assert_not_called()
        write.assert_not_called()
        self.assertEqual(receipt.read_bytes(), b"input")

    def test_report_rejects_base_and_runtime_trees_and_external_aliases(self):
        args = SimpleNamespace(build_receipt=self.work / "producer/receipt.json", tarball_dir=None)
        for directory, files in (("libraries/mlf-base", ("mlf.toml", "Control/Monad.emlf")),
                                 ("runtime", ("mlf_runtime.c", "mlf_integer64.h"))):
            root = gate.ROOT / directory
            link = self.work / root.name
            if not link.exists():
                link.symlink_to(root, target_is_directory=True)
            for path in (root, *(root / name for name in files), link / files[0], link / "new.json"):
                args.report = path
                with self.subTest(path=path), self.assertRaisesRegex(ValueError, "directory|overwrite"):
                    gate.validate_report(args, {}, self.work / "stage")

        # A source may itself be a link outside its package tree.
        source = self.work / "external.emlf"
        source.write_text("module External where\n")
        base = self.work / "libraries/mlf-base"
        base.mkdir(parents=True)
        (base / "External.emlf").symlink_to(source)
        dangling = base / "Missing.emlf"
        dangling.symlink_to(self.work / "missing")
        alias = self.work / "hardlink"
        os.link(source, alias)
        with patch.object(gate, "ROOT", self.work):
            for path in (source, alias, dangling):
                args.report = path
                with self.subTest(path=path), self.assertRaisesRegex(ValueError, "overwrite"):
                    gate.validate_report(args, {}, self.work / "stage")
            args.report = self.work / "reports/smoke.json"
            gate.validate_report(args, {}, self.work / "stage")

    def test_report_rejects_producer_binaries_and_runner_override_before_check(self):
        producer = self.work / "producer"
        tools = producer / "bin"
        tools.mkdir(parents=True)
        receipt = producer / "receipt.json"
        receipt.write_text("{}")
        receipt_link = self.work / "receipt-link"
        receipt_link.symlink_to(receipt)
        compiler = self.work / "real-emlf"
        runner = self.work / "custom-runner"
        for p in (compiler, tools / "mlfpkg", tools / "mlf-build-runner", runner):
            p.write_bytes(b"fixture")
        runner.chmod(0o755)
        (tools / "emlf").symlink_to(compiler)
        alias = self.work / "manager-alias"
        os.link(tools / "mlfpkg", alias)
        env = {"PATH": str(self.work), "MLF_BUILD_RUNNER": runner.name}
        with patch.dict(os.environ, env), patch.object(gate, "check") as check, \
                patch.object(gate, "report_json") as write, patch.object(sys, "stderr", io.StringIO()):
            for path in (tools / "emlf", compiler, tools / "mlfpkg", alias, tools / "mlf-build-runner", runner):
                argv = ["gate", "--build-receipt", str(receipt_link), "--fetch", "--report", str(path)]
                with self.subTest(path=path), patch.object(sys, "argv", argv), self.assertRaises(SystemExit) as err:
                    gate.main()
                self.assertEqual(err.exception.code, 2)
                self.assertEqual(path.read_bytes(), b"fixture")
            check.assert_not_called()
            write.assert_not_called()

    def reject_report(self, receipt, path, *options):
        argv = ["gate", "--build-receipt", str(receipt), "--report", str(path), *options]
        with patch.object(sys, "argv", argv), patch.object(sys, "stderr", io.StringIO()) as errors, \
                patch.object(gate, "check") as check, patch.object(gate, "report_json") as write:
            with self.assertRaises(SystemExit) as caught:
                gate.main()
            self.assertEqual(caught.exception.code, 2)
            self.assertIn("overwrite", errors.getvalue())
            check.assert_not_called()
            write.assert_not_called()

    def test_transfer_receipt_is_reserved_even_before_it_exists(self):
        producer = self.work / "producer"
        producer.mkdir()
        receipt = producer / "receipt.json"
        receipt.write_text("{}")
        link = self.work / "receipt-link"
        link.symlink_to(receipt)
        transfer = producer / "transfer-receipt.json"
        alias = self.work / "transfer-link"
        alias.symlink_to(transfer)
        for name in (transfer, alias):
            with self.subTest(absent=name):
                self.reject_report(link, name, "--fetch")
        self.assertFalse(transfer.exists())
        transfer.write_bytes(b"snapshot")
        hard = self.work / "transfer-copy"
        os.link(transfer, hard)
        for name in (transfer, alias, hard):
            with self.subTest(existing=name):
                self.reject_report(link, name, "--fetch")
        self.assertEqual(transfer.read_bytes(), b"snapshot")

    def test_report_outside_input_and_temporary_trees(self):
        producer, archives, work = (self.work / d for d in ("producer", "pins", "work"))
        for root in (producer, archives, work):
            root.mkdir()
            (self.work / (root.name + "-alias")).symlink_to(root, target_is_directory=True)
        receipt = producer / "receipt.json"
        receipt.write_text("{}")
        with patch.object(gate.tempfile, "TemporaryDirectory") as temporary:
            temporary.return_value.__enter__.return_value = str(work)
            for directory in ("producer/logs", "producer-alias/bin", "pins", "pins-alias",
                              "work/llvm", "work-alias/app"):
                with self.subTest(directory=directory):
                    self.reject_report(receipt, self.work / directory / "new.json",
                                       "--tarball-dir", str(archives))

    def test_only_a_previous_gate_report_can_be_replaced(self):
        receipt = self.work / "producer/receipt.json"
        path = self.work / "report.json"
        for data in (b"input", b'{"complete":true}', b'[]'):
            path.write_bytes(data)
            self.reject_report(receipt, path, "--fetch")
            self.assertEqual(path.read_bytes(), data)
        gate.report_json({"mode": "probe", "tarballs": gate.PINS, "complete": False, "passed": False}, path)
        args = SimpleNamespace(report=path, build_receipt=receipt, tarball_dir=None)
        gate.validate_report(args, {}, self.work / "stage")

    def test_relative_tools_are_pinned_before_changing_directory(self):
        here = Path.cwd()
        self.addCleanup(os.chdir, here)
        os.chdir(self.work)
        producer, programs = Path("producer"), Path("bin")
        (producer / "bin").mkdir(parents=True)
        programs.mkdir()
        Path("archives").mkdir()
        self.unpack()
        pins = {}
        for pin in gate.PINS:
            source = Path(pin + ".tar.gz")
            pins[pin] = gate.sha(source)
            source.rename("archives/" + source.name)
        receipt = producer / "receipt.json"
        receipt.write_text("{}")
        names = {"compiler": producer / "bin/emlf", "manager": producer / "bin/mlfpkg",
                 "clang": programs / "my-cc", "runner": programs / "helper",
                 "pkg-config": programs / "pkg-config"}
        for path in names.values():
            path.write_text(path.name)
            path.chmod(0o755)
        commands = {key: str(path.resolve()) for key, path in names.items()}
        producer_info = {"implementation_identity": "test", "outputs": {
            "emlf": gate.identified(names["compiler"]), "mlfpkg": gate.identified(names["manager"])}}
        output = Path("reports/result.json")
        argv = ["gate", "--build-receipt", str(receipt), "--tarball-dir", "./archives",
                "--mode", "transformers", "--report", str(output),
                "--compiler", "./producer/bin/emlf", "--mlfpkg", "producer/bin/mlfpkg"]
        env = {"PATH": "bin:.:", "MLF_BUILD_RUNNER": "./bin/helper", "CC": "bin/my-cc"}
        with patch.dict(os.environ, env), patch.object(sys, "argv", argv), \
                patch.object(sys, "stderr", io.StringIO()), \
                patch.object(gate, "authenticate_build", return_value=producer_info), \
                patch.dict(gate.PINS, pins), patch.object(gate, "unpack", wraps=gate.unpack) as unpack, \
                patch.object(gate.subprocess, "Popen") as popen:
            child = popen.return_value.__enter__.return_value
            child.returncode = 1
            child.communicate.return_value = b"", b"stop after tool selection"
            self.assertEqual(gate.main(), 1)
            self.assertEqual(os.environ["PATH"], env["PATH"])
            for key, path in names.items():
                with self.subTest(tool=key):
                    self.reject_report(receipt, path, "--fetch")
        popen.assert_called_once()
        cmd = list(map(str, popen.call_args.args[0]))
        child_env = popen.call_args.kwargs["env"]
        self.assertEqual(child_env["MLF_BUILD_RUNNER"], commands["runner"])
        self.assertEqual(child_env["CC"], commands["clang"])
        self.assertTrue(all(os.path.isabs(p) for p in child_env["PATH"].split(os.pathsep)))
        self.assertEqual(unpack.call_args.args[-1], Path("archives").resolve())
        self.assertEqual(cmd[0], commands["manager"])
        for key in ("compiler", "clang", "pkg-config"):
            self.assertEqual(cmd[cmd.index("--" + key) + 1], commands[key])
        report = json.loads(output.read_bytes())
        for key, path in names.items():
            self.assertEqual(report["tools"][key], gate.identified(path))

    def test_relative_overrides_cannot_switch_producer(self):
        tools = self.work / "producer/bin"
        tools.mkdir(parents=True)
        receipt = tools.parent / "receipt.json"
        receipt.write_text("{}")
        alternative = self.work / "other"
        alternative.touch()
        for flag, name in (("--compiler", "emlf"), ("--mlfpkg", "mlfpkg")):
            (tools / name).touch()
            argv = ["gate", "--build-receipt", os.path.relpath(receipt), "--fetch", flag,
                    os.path.relpath(alternative), "--report", str(self.work / "new.json")]
            with self.subTest(flag=flag), patch.object(sys, "argv", argv), \
                    patch.object(sys, "stderr", io.StringIO()) as errors, patch.object(gate, "check") as check, \
                    patch.object(gate, "report_json") as write, self.assertRaises(SystemExit) as err:
                gate.main()
            self.assertEqual(err.exception.code, 2)
            self.assertIn("must match the build receipt", errors.getvalue())
            check.assert_not_called()
            write.assert_not_called()

    def test_atomic_report_preserves_previous_result(self):
        path = self.work / "reports/probe.json"
        gate.report_json({"pair": 1}, path)
        with patch.object(gate.os, "replace", side_effect=OSError("failed")) as replace:
            with self.assertRaises(OSError):
                gate.report_json({"pair": 2}, path)
        self.assertEqual(Path(replace.call_args.args[0]).parent, path.parent)
        self.assertEqual(list(path.parent.iterdir()), [path])
        self.assertEqual(json.loads(path.read_bytes()), {"pair": 1})
        gate.report_json({"pair": 3}, path)
        self.assertEqual(json.loads(path.read_bytes()), {"pair": 3})

    def test_smoke_layers(self):
        self.unpack()
        for mode, expected, lines in (
            ("transformers", TRANS, 19),
            ("mtl-core22", TRANS | (MTL - {"Control.Monad.Accum", "Control.Monad.Select"}), 9),
            ("mtl-full24", TRANS | MTL, 3),
        ):
            selected = gate.selection(self.specs, mode)
            self.assertEqual(selected, expected)
            manifests = gate.overlay(self.work, self.specs, selected)
            self.assertEqual(set(gate.module_paths({k: tomllib.loads(p.read_text(encoding='utf-8'))
                                                  for k, p in manifests.items()})), expected)
            fixture = gate.FIXTURES / (mode + "-smoke")
            app = tomllib.loads((fixture / "mlf.toml").read_text(encoding='utf-8'))
            self.assertEqual(app["format"], 1)
            self.assertEqual(app["name"], f"hackage-{mode}-smoke")
            self.assertEqual(app["source-syntax"], "mlf-haskell-v1")
            self.assertEqual(app["executables"], {"probe": {"main": "Main.emlf", "profile": "compact-gc"}})
            self.assertEqual(set(app["dependencies"]), {"mlf-base", *manifests})
            for dep, path in manifests.items():
                self.assertEqual(app["dependencies"][dep]["path"], "../" + path.parent.name)
            src = (fixture / "Main.emlf").read_text()
            self.assertTrue(src.startswith("module Main where"))
            self.assertIn("main :: IO ()", src)
            self.assertNotIn("if |", src)
            self.assertNotIn("mlf:syntax", src)
            oracle = (fixture / "stdout.txt").read_bytes()
            self.assertEqual(oracle.count(b"\n"), lines)
            self.assertTrue(oracle.endswith(b"\n"))
        core = gate.FIXTURES / "mtl-core22-smoke"
        self.assertEqual((core / "stdin.txt").read_bytes(), b"jump\nresumed\n")
        self.assertIn("[forall m. (MonadReader Int m, MonadState Int m) => m Int]",
                      (core / "Main.emlf").read_text())

    def test_effect_stacks_and_rws_oracles(self):
        trans = gate.FIXTURES / "transformers-smoke"
        core = gate.FIXTURES / "mtl-core22-smoke"
        for fixture in (trans, core):
            self.assertIn('printRWS (a, s, w) = putStrLn ("(" ++ show a ++ "," ++ show s ++ "," ++ show w ++ ")")',
                          (fixture / "Main.emlf").read_text())
        calls = [line.strip() for line in (trans / "Main.emlf").read_text().splitlines() if ".runRWS " in line]
        self.assertEqual(calls, ["printRWS (RL.runRWS lazyRws 3 4)", "printRWS (RS.runRWS strictRws 3 4)",
                                 "printRWS (RC.runRWS cpsRws 3 4)"])
        self.assertEqual((trans / "stdout.txt").read_text().splitlines()[10:13],
                         ['(7,7,"L")', '(12,12,"S")', '(6,7,"C")'])
        actions = (core / "Main.emlf").read_text().split("main = do\n")[1].splitlines()
        self.assertEqual(actions[3].strip(), "runRWST rwsCase 3 4 >>= printRWS")
        self.assertEqual([s.strip() for s in actions[-2:]],
                         ["runStateT (runReaderT readerFirst 3) 1 >>= print",
                          "runReaderT (runStateT stateFirst 2) 5 >>= print"])
        output = (core / "stdout.txt").read_text().splitlines()
        self.assertEqual(output[3], '("b",7,"ab[c]<d>")')
        self.assertEqual(output[-2:], ["(410,10)", "(717,17)"])

    def test_diagnostics(self):
        for category, text in (
            ("cpp", "CPP preprocessing failed"),
            ("pragma", "unsupported LANGUAGE extension"),
            ("syntax", "unexpected |; expected where"),
            ("syntax", "mlfpkg: Control/Monad/Cont/Class.hs:216:5: named modules contain declarations only; "
                       "define main for the entry point"),
            ("method-context", "only managed HasCallStack constraints are supported in class methods"),
            ("functional-dependency", "functional dependency coverage condition fails"),
            ("functional-dependency", "functional dependencies conflict between instance declarations"),
            ("nested-constraint", "class constraints must occur at the outside of a type scheme"),
            ("nested-constraint", "class constraints must be translated before kind checking"),
            ("name", "foldMap is not a visible member of Foldable"),
            ("instance-synonym", "type synonym is not allowed as outermost instance head: IOException"),
            ("instance", "instance method is not visible: showsPrec"),
            ("name", "unbound annotation type variable: m"),
            ("kind", "kind mismatch"),
            ("import", "missing module Control.Monad.Trans.Class"),
            ("inference", "cannot unify a with b"),
            ("unclassified", "other failure"),
        ):
            self.assertEqual(gate.classify(1, text), category)
        self.assertEqual(gate.classify(-9, "unexpected |"), "signal")
        self.assertEqual(gate.classify(None, ""), "timeout")
        self.assertEqual(gate.classify(0, "warning"), "ok")

    def test_probe_never_confuses_a_withheld_import_with_an_actual_failure(self):
        before = self.unpack()
        report = {"before": before}
        seen = []

        def fake(row, cmd, work, timeout, *, isolate=None, tools=None):
            doc = tomllib.loads(cmd[cmd.index("--manifest") + 1].read_text(encoding='utf-8'))
            if cmd[-1] == "plan":
                path = doc["executables"]["isolate"]["main"]
                seen.append(path)
                if path == "Control/Monad/Reader/Class.hs":
                    row.update(exit_code=0, category="ok", diagnostic="")
                    return
                dep = "Control.Monad.Reader.Class" if path == "Control/Monad/Reader.hs" else "Data.Gap"
                row.update(exit_code=1, category="import", diagnostic=(
                    f"mlfpkg: mtl:Control.Monad.Reader: import {dep} is not declared in this target "
                    "or a selected direct dependency\n"))
                gate.isolate_result(row, *isolate)
            else:
                build = cmd[cmd.index("--build-dir") + 1]
                for stale in (build / "bin/probe", build / "build-report.json"):
                    self.assertFalse(stale.exists())
                    stale.parent.mkdir(parents=True, exist_ok=True)
                    stale.touch()
                row.update(exit_code=1, category="syntax", diagnostic="unexpected |")
        args = SimpleNamespace(timeout=10, report=None)
        with patch.object(gate, "execute", fake):
            self.assertFalse(gate.probe(self.work, TOOLS, self.specs, args, report))
        self.assertEqual(len(set(seen)), 48)
        self.assertEqual(report["counts"]["single"], {"parsed-isolated": 1, "import": 46, "unexpected-plan": 1})
        self.assertEqual(report["counts"]["build"], {"syntax": 48})
        reader = next(r for r in report["modules"] if r["module"] == "Control.Monad.Reader")
        self.assertEqual(reader["closure"], ["Control.Monad.Reader", "Control.Monad.Reader.Class",
                                             "Control.Monad.Trans.Reader"])
        self.assertFalse(reader["passed"])

    def test_probe_uses_a_real_sibling_for_the_mtl_version_macro(self):
        self.unpack()
        mod = "Control.Monad.Cont.Class"
        roots = gate.overlay(self.work, self.specs, {mod}, single=mod)
        sibling = tomllib.loads(roots["transformers"].read_text(encoding='utf-8'))
        target = tomllib.loads(roots["mtl"].read_text(encoding='utf-8'))
        self.assertEqual(sibling["library"]["modules"],
                         {"Control.Monad.Signatures": "Control/Monad/Signatures.hs"})
        self.assertEqual(target["cpp-defines"], {"__MHS__": "1"})
        self.assertNotIn("library", target)
        self.assertEqual(target["executables"]["isolate"]["main"], "Control/Monad/Cont/Class.hs")
        reason = (f"mlfpkg: mtl:{mod}: import Control.Monad.Trans.Class is not declared "
                  "in this target or a selected direct dependency")
        for status, diagnostic, dep in (
            (2, reason, "Control.Monad.Trans.Class"),
            (1, reason.replace(mod, "Other"), "Control.Monad.Trans.Class"),
            (1, reason.replace("mtl:", "transformers:"), "Control.Monad.Trans.Class"),
            (1, reason, "Other"),
            (1, reason + " trailing", "Control.Monad.Trans.Class"),
            (1, reason + "\nother error", "Control.Monad.Trans.Class"),
            (1, "other error\n" + reason, "Control.Monad.Trans.Class"),
        ):
            row = {"exit_code": status, "category": "import", "diagnostic": diagnostic}
            gate.isolate_result(row, "mtl", mod, {dep})
            self.assertEqual(row["category"], "import")

    def test_isolation_uses_full_stderr_before_display_truncation(self):
        error = (b"mlfpkg: mtl:Control.Monad.Reader: import Control.Monad.Reader.Class is not declared "
                 b"in this target or a selected direct dependency\n")
        isolate = ("mtl", "Control.Monad.Reader", {"Control.Monad.Reader.Class"})
        extra = b"x" * 5000 + b"\n"
        for stdout, stderr, category in [(b"", error, "parsed-isolated"),
                                         (b"extra\n", error, "import"),
                                         (b"", b"another error\n" + extra + error, "import")]:
            row = {}
            with patch.object(gate.subprocess, "Popen") as popen:
                child = popen.return_value.__enter__.return_value
                child.returncode = 1
                child.communicate.return_value = stdout, stderr
                gate.execute(row, ["mlfpkg"], self.work, 10, isolate=isolate)
            self.assertEqual(row["category"], category)
            self.assertEqual(row["diagnostic"], stderr.decode()[-4000:])

    def test_truncation_cannot_hide_an_extra_diagnostic(self):
        prefix = "mlfpkg: mtl:M: import "
        suffix = " is not declared in this target or a selected direct dependency\n"
        dep = "D" * (4000 - len(prefix + suffix))
        diagnostic = prefix + dep + suffix
        row = {}
        with patch.object(gate.subprocess, "Popen") as popen:
            child = popen.return_value.__enter__.return_value
            child.returncode = 1
            child.communicate.return_value = b"", ("other error\n" + diagnostic).encode()
            gate.execute(row, ["mlfpkg"], self.work, 10, isolate=("mtl", "M", {dep}))
        self.assertEqual(row["diagnostic"], diagnostic)
        self.assertEqual(row["category"], "import")

    def test_incomplete_receipt_is_rejected(self):
        before = self.unpack()
        paths = gate.module_paths(self.specs)
        target = "Control.Monad.Trans.Identity"
        source = paths[target]
        file = source.split("/", 1)[1]
        interface = self.work / "cache/abc/unit.mlfci"
        interface.parent.mkdir(parents=True)
        interface.touch()
        pkg = {"name": "transformers", "version": "0.6.3.0", "sources": {file: before[source]}}
        base = {"name": "mlf-base", "version": "0.3.0"}
        doc = {"complete": True, "packages": {"packages": [pkg, base]}, "toolchain": {"backend": "llvm"},
               "crates": [{"crate": "mlf-base/0.3.0/library"}, {"crate": "transformers/0.6.3.0/library"}],
               "builds": [{"kind": "executable app:probe", "key": "abc"}]}
        path = self.work / "build-report.json"
        path.write_text(json.dumps(doc))
        with self.assertRaisesRegex(ValueError, "incomplete"):
            gate.checked_build(self.work, "llvm", {}, {})

    def build_fixture(self, backend, tools, *, work=None):
        """Produce separate checked libraries, target and executable on disk."""
        work = work or self.work
        app = work / "app"
        manifest = app / "mlf.toml"
        doc = tomllib.loads(manifest.read_bytes().decode('utf-8'))
        main = app / "Main.emlf"
        name = doc["name"]
        target = f"{name}/{doc['version']}/target-probe"
        directory = work / backend
        cache = directory / "cache"
        crate = cache / ("a" * 64)
        artifact = cache / ("b" * 64)
        binary = directory / "bin/probe"
        chain = {k: v for k, v in tools.items() if k != "runner"}
        chain["backend"] = backend
        packages = [{"name": name, "version": doc["version"], "path": ".", "manifest": gate.sha(manifest),
                     "sources": {"Main.emlf": gate.sha(main)}}]
        crates = [{"crate": target, "metadata": str(crate / "unit.mlfci")}]
        units = {"unit.mlfci": b"interface", "unit.mlfco": b"checked object"}
        program = b"binary for " + backend.encode()

        def stamp(root, inputs, files):
            root.mkdir(parents=True)
            for filename, data in files.items():
                (root / filename).write_bytes(data)
            hashes = {k: gate.digest(v) for k, v in files.items()}
            (root / "artifact.json").write_text(json.dumps({"key": root.name, "inputs": inputs, "files": hashes}))
            return hashes

        libraries = []
        imports = {}
        for dep, info in doc["dependencies"].items():
            root = (app / info["path"]).resolve()
            path = root / "mlf.toml"
            lib = tomllib.loads(path.read_bytes().decode('utf-8'))
            sources = {p: gate.sha(root / p) for p in lib["library"]["modules"].values()}
            packages.append({"name": dep, "version": lib["version"], "path": os.path.relpath(root, app),
                             "manifest": gate.sha(path), "sources": sources})
            identity = f"{dep}/{lib['version']}/library"
            library = cache / gate.digest(identity.encode())
            selected = {}
            for module, filename in lib["library"]["modules"].items():
                source = root / filename
                item = selected[module] = {"path": str(source), "sha256": sources[filename],
                                           "syntax": "mlf-haskell-v1"}
                if filename.endswith(".hs"):
                    item["guest_profile"] = lib["source-syntax"]
                if b"{-# LANGUAGE CPP #-}" in source.read_bytes():
                    defines = {"MIN_VERSION_base(a,b,c)": "base", "MIN_VERSION_mlf_base(a,b,c)": "mlf-base"}
                    if dep == "mtl":
                        defines.update({"MIN_VERSION_transformers(a,b,c)": "transformers", "__MHS__": "1"})
                    item["cpp"] = {"clang": tools["clang"], "defines": defines,
                                   "preprocessed_sha256": sources[filename]}
            hashes = stamp(library, {"crate": identity, "entry": "", "sources": selected,
                                     "compiler": tools["compiler"], "manager": tools["manager"]},
                           {k: v + identity.encode() for k, v in units.items()})
            metadata = str(library / "unit.mlfci")
            libraries.append({"kind": "crate " + identity, "key": library.name})
            crates.append({"crate": identity, "metadata": metadata})
            imports[dep] = {"path": metadata, "metadata": hashes["unit.mlfci"], "object": hashes["unit.mlfco"]}

        checked = stamp(crate, {"crate": target, "entry": "Main", "compiler": chain["compiler"],
                                "manager": chain["manager"], "dependencies": [imports[k] for k in sorted(imports)],
                                "sources": {"Main": {"path": str(main), "sha256": gate.sha(main)}}}, units)
        files = stamp(artifact, {"toolchain": chain, "target": doc["executables"]["probe"],
                                 "crate-path": str(crate), "metadata": checked["unit.mlfci"],
                                 "object": checked["unit.mlfco"], "binary": gate.digest(program)},
                      {**units, "program": program})
        binary.parent.mkdir()
        binary.write_bytes(program)
        report = {"format": 1, "complete": True, "implementation": "MLF", "cache_directory": str(cache),
                  "toolchain": chain, "scheduler": [{"helper": tools["runner"]}],
                  "scheduler_results": [{"complete": True, "exit_code": 0}],
                  "packages": {"format": 1, "packages": packages}, "crates": crates,
                  "build_strategies": [{"target": "probe", "crate-layout": "multi", "schedule": "split",
                                        "link-mode": "native"}],
                  "builds": [{"kind": "crate " + target, "key": crate.name},
                             {"kind": "executable " + name + ":probe", "key": artifact.name}, *libraries],
                  "pending-publications": [{"name": "probe", "key": artifact.name, "files": files,
                                            "artifact": str(artifact), "binary": str(artifact / "program")}]}
        (directory / "build-report.json").write_text(json.dumps(report))
        return directory, crate, artifact

    def receipt(self):
        before = self.unpack()
        selected = gate.selection(self.specs, "transformers")
        manifests = gate.overlay(self.work, self.specs, selected)
        app = self.work / "app"
        shutil.copytree(gate.FIXTURES / "transformers-smoke", app)
        inputs = gate.build_inputs(app / "mlf.toml", manifests, selected, gate.module_paths(self.specs), before)
        directory, crate, artifact = self.build_fixture("llvm", TOOLS)
        args = (directory, "llvm", inputs, TOOLS)
        interface, proof = gate.checked_build(*args)
        self.assertEqual(interface, artifact / "unit.mlfci")
        self.assertEqual(proof["entry_sha256"], gate.sha(app / "Main.emlf"))
        self.assertEqual(proof["published_sha256"], gate.sha(directory / "bin/probe"))
        self.assertEqual(set(proof["packages"]["mlf-base"]["sources"]), set(self.base["library"]["modules"].values()))
        self.assertEqual(list(proof["dependencies"]), [self.base_id, "transformers/0.6.3.0/library"])
        for dep in proof["dependencies"].values():
            self.assertEqual(dep["metadata"], gate.sha(Path(dep["path"])))
            self.assertEqual(dep["object"], gate.sha(Path(dep["path"]).with_name("unit.mlfco")))
        return args, crate, artifact

    def test_checked_library_must_use_the_selected_guest_sources(self):
        args, crate, _ = self.receipt()
        edge = json.loads((crate / "artifact.json").read_bytes())["inputs"]["dependencies"][1]
        stamp = Path(edge["path"]).with_name("artifact.json")
        original = stamp.read_bytes()
        for label, mutate in (("missing", lambda s: s.clear()),
                              ("profile", lambda s: s.update(guest_profile="shared-haskell-v1")),
                              ("hash", lambda s: s.update(sha256="0" * 64)),
                              ("cpp", lambda s: s.pop("cpp")),
                              ("macro", lambda s: s["cpp"]["defines"].update(__MHS__="1"))):
            doc = json.loads(original)
            mutate(doc["inputs"]["sources"]["Control.Monad.Signatures"])
            stamp.write_text(json.dumps(doc))
            with self.subTest(mutation=label), self.assertRaisesRegex(ValueError, "library source"):
                gate.checked_build(*args)

    def test_target_cannot_substitute_another_copy_of_the_same_library(self):
        args, crate, _ = self.receipt()
        path = crate / "artifact.json"
        stamp = json.loads(path.read_bytes())
        edge = stamp["inputs"]["dependencies"][1]
        original = Path(edge["path"]).parent
        other = original.with_name("e" * 64)
        shutil.copytree(original, other)
        copy = json.loads((other / "artifact.json").read_bytes())
        copy["key"] = other.name
        (other / "artifact.json").write_text(json.dumps(copy))
        # Same crate, metadata and object bytes. Only the selected cache path differs.
        edge["path"] = str(other / "unit.mlfci")
        path.write_text(json.dumps(stamp))
        with self.assertRaisesRegex(ValueError, "target dependencies"):
            gate.checked_build(*args)
        report = args[0] / "build-report.json"
        rows = json.loads(report.read_bytes())
        lib = next(r for r in rows["crates"] if r["crate"] == copy["inputs"]["crate"])
        lib["metadata"] = edge["path"]
        report.write_text(json.dumps(rows))
        with self.assertRaisesRegex(ValueError, "library receipt"):
            gate.checked_build(*args)

    def test_target_dependency_inventory_and_digests(self):
        args, crate, _ = self.receipt()
        path = crate / "artifact.json"
        stamp = json.loads(path.read_bytes())
        inputs = stamp["inputs"]
        base, trans = inputs.pop("dependencies")
        for invalid in (None, [], [base], [base, base], [trans, base], [base, trans, base],
                        [base, {**trans, "metadata": base["metadata"]}],
                        [{**base, "object": trans["object"]}, trans]):
            if invalid is not None:
                inputs["dependencies"] = invalid
            path.write_text(json.dumps(stamp))
            with self.subTest(edges=invalid), self.assertRaisesRegex(ValueError, "target dependencies"):
                gate.checked_build(*args)

    def test_library_cache_bytes_must_match_the_receipt(self):
        args, crate, _ = self.receipt()
        stamp = json.loads((crate / "artifact.json").read_bytes())
        for edge in stamp["inputs"]["dependencies"]:
            for filename in ("unit.mlfci", "unit.mlfco"):
                path = Path(edge["path"]).with_name(filename)
                data = path.read_bytes()
                path.write_bytes(data + b"!")
                with self.subTest(path=path), self.assertRaisesRegex(ValueError, "SHA-256 mismatch"):
                    gate.checked_build(*args)
                path.write_bytes(data)

    def test_switched_entry_or_manifest(self):
        args, crate, _ = self.receipt()
        app = self.work / "app"
        for path in (app / "Main.emlf", app / "mlf.toml", self.work / "transformers-0.6.3.0/mlf.toml"):
            original = path.read_bytes()
            path.write_bytes(original + b"\n")
            with self.subTest(path=path), self.assertRaisesRegex(ValueError, "SHA-256 mismatch"):
                gate.checked_build(*args)
            path.write_bytes(original)
        path = crate / "artifact.json"
        stamp = json.loads(path.read_bytes())
        stamp["inputs"]["sources"]["Main"]["path"] = str(app / "Other.emlf")
        path.write_text(json.dumps(stamp))
        with self.assertRaisesRegex(ValueError, "target entry"):
            gate.checked_build(*args)

    def test_missing_target_and_mismatched_receipt(self):
        args, _, _ = self.receipt()
        path = args[0] / "build-report.json"
        original = path.read_bytes()
        for error, mutate in (
            ("crate", lambda d: d["crates"].pop(0)),
            ("crate", lambda d: d["crates"].pop(1)),
            ("package", lambda d: d["packages"]["packages"].pop(0)),
            ("package", lambda d: d["packages"]["packages"].append(d["packages"]["packages"][0])),
            ("package", lambda d: d["packages"]["packages"][0]["sources"].update({"Main.emlf": "0" * 64})),
            ("package", lambda d: d["packages"]["packages"][1].update(version="0.0.0")),
            ("package", lambda d: d["packages"]["packages"][1]["sources"].clear()),
            ("package", lambda d: d["packages"]["packages"][2]["sources"].clear()),
            ("strategy", lambda d: d["build_strategies"][0].update({"link-mode": "ir"})),
            ("strategy", lambda d: d["build_strategies"][0].update({"crate-layout": "single"})),
            ("toolchain", lambda d: d["toolchain"].update(compiler={})),
            ("toolchain", lambda d: d["toolchain"].update(manager={})),
            ("runner", lambda d: d["scheduler"].clear()),
            ("artifact key", lambda d: d["builds"][1].update(key="../other")),
            ("publication", lambda d: d["pending-publications"][0].update(key="f" * 64)),
            ("publication", lambda d: d["pending-publications"][0]["files"].update(program="f" * 64)),
        ):
            report = json.loads(original)
            mutate(report)
            path.write_text(json.dumps(report))
            with self.subTest(error=error), self.assertRaisesRegex(ValueError, error):
                gate.checked_build(*args)

    def test_publication_and_cache_must_match(self):
        args, crate, artifact = self.receipt()
        for path in (args[0] / "bin/probe", artifact / "program", artifact / "unit.mlfci",
                     artifact / "unit.mlfco", crate / "unit.mlfci", crate / "unit.mlfco"):
            data = path.read_bytes()
            path.write_bytes(data + b"!")
            with self.subTest(path=path), self.assertRaisesRegex(ValueError, "SHA-256 mismatch"):
                gate.checked_build(*args)
            path.write_bytes(data)
        path = artifact / "artifact.json"
        stamp = json.loads(path.read_bytes())
        stamp["key"] = "c" * 64
        path.write_text(json.dumps(stamp))
        with self.assertRaisesRegex(ValueError, "artifact does not match"):
            gate.checked_build(*args)

    def test_tool_inputs_follow_the_driver_and_producer(self):
        producer = {"implementation_identity": "MLF/shared-haskell-v1 GHC",
                    "outputs": {"emlf": TOOLS["compiler"], "mlfpkg": TOOLS["manager"]}}
        for name in ("my-clang", "pkg-config", "helper"):
            (self.work / name).write_text(name)
            (self.work / name).chmod(0o755)
        env = {"CC": "my-clang", "MLF_CLANG": "ignore", "MLF_BUILD_RUNNER": "helper"}
        with patch.dict(os.environ, env), patch.object(gate.shutil, "which", lambda name: self.work / name):
            result = gate.tool_inputs(gate.tool_commands(self.work), producer)
        for k, name in (("clang", "my-clang"), ("pkg-config", "pkg-config"), ("runner", "helper")):
            self.assertEqual(result[k], {"path": str(self.work / name), "sha256": gate.digest(name.encode())})
        self.assertEqual(result["implementation-identity"], producer["implementation_identity"])
        self.assertEqual(result["compiler"], TOOLS["compiler"])
        self.assertEqual(result["manager"], TOOLS["manager"])
        self.assertEqual(result["runtime"][result["runtime-path"]], gate.sha(gate.ROOT / "runtime/mlf_runtime.c"))

    def test_backend_contract(self):
        report = {"before": self.unpack(), "tools": TOOLS}
        seen = []
        args = SimpleNamespace(mode="mtl-core22", timeout=60)
        golden = (gate.FIXTURES / "mtl-core22-smoke/stdout.txt").read_bytes()
        term = b"a complete single-line term\n"

        def fake(row, cmd, work, timeout, **kwargs):
            stage = row["stage"]
            row.update(exit_code=0, category="ok", diagnostic="")
            seen.append(stage)
            if stage.startswith("build-"):
                self.assertIn("--backend=" + stage[6:], cmd)
                self.assertIn("--locked", cmd)
                self.assertIn("--offline", cmd)
                self.build_fixture(stage[6:], TOOLS)
            elif stage == "link":
                self.assertEqual(cmd[1], "--link-crate")
                return term
            elif stage == "xmlf-check":
                self.assertEqual(cmd[1], "--check")
                self.assertEqual(cmd[-1].read_bytes(), term)
                self.assertEqual(kwargs["expected"], b"IO ()\n")
            else:
                self.assertEqual(kwargs["expected"], golden)
                self.assertEqual(kwargs["stdin"], b"jump\nresumed\n")
                if stage.startswith("run-"):
                    self.assertTrue(kwargs["native"])
                else:
                    self.assertEqual(cmd[1], "--run-crate" if stage == "interpreter" else "--run-xmlf")
        with patch.object(gate, "execute", fake):
            self.assertTrue(gate.smoke(self.work, TOOLS, self.specs, args, report))
        artifacts = report["artifacts"]
        self.assertEqual(set(artifacts), {"llvm", "mlf-ncg"})
        self.assertNotEqual(artifacts["llvm"]["published_sha256"], artifacts["mlf-ncg"]["published_sha256"])
        self.assertEqual(seen, ["build-llvm", "interpreter", "link", "xmlf-check", "xmlf-run",
                                "run-llvm", "build-mlf-ncg", "run-mlf-ncg"])
        self.assertEqual([r["stage"] for r in report["steps"]],
                         ["build-llvm", "receipt-llvm", "interpreter", "link", "xmlf-check", "xmlf-run",
                          "run-llvm", "build-mlf-ncg", "receipt-mlf-ncg", "run-mlf-ncg"])
        self.assertTrue(all(r["category"] == "ok" for r in report["steps"]))
        for proof in artifacts.values():
            self.assertEqual(list(proof["dependencies"]),
                             [self.base_id, "mtl/2.3.2/library", "transformers/0.6.3.0/library"])

    def test_smoke_records_receipt_rejection_after_successful_build(self):
        self.unpack()
        pins = {pin: gate.sha(self.work / (pin + ".tar.gz")) for pin in gate.PINS}
        receipt = self.work / "producer/receipt.json"
        receipt.parent.mkdir()
        receipt.write_text("{}")
        archives = self.work / "pins"
        archives.mkdir()
        for pin in pins:
            (self.work / (pin + ".tar.gz")).rename(archives / (pin + ".tar.gz"))
        output = self.work / "smoke.json"
        argv = ["gate", "--build-receipt", str(receipt), "--tarball-dir", str(archives),
                "--mode", "transformers", "--report", str(output)]

        def build(row, cmd, work, timeout, **kwargs):
            self.assertEqual(row["stage"], "build-llvm")
            directory, _, _ = self.build_fixture("llvm", TOOLS, work=work)
            (directory / "bin/probe").write_bytes(b"wrong publication")
            row.update(exit_code=0, category="ok", diagnostic="")

        with patch.dict(gate.PINS, pins), patch.object(gate, "authenticate_build"), \
                patch.object(gate, "tool_inputs", return_value=TOOLS), patch.object(gate, "execute", build), \
                patch.object(sys, "argv", argv), patch.object(sys, "stderr", io.StringIO()):
            self.assertEqual(gate.main(), 1)
        report = json.loads(output.read_bytes())
        self.assertFalse(report["passed"])
        self.assertFalse(report["complete"])
        self.assertTrue(report["unchanged"])
        self.assertEqual(report["artifacts"], {})
        command, validation = report["steps"]
        self.assertEqual(command, {"stage": "build-llvm", "exit_code": 0, "category": "ok", "diagnostic": ""})
        self.assertEqual(validation["stage"], "receipt-llvm")
        self.assertEqual(validation["category"], "receipt")
        self.assertNotIn("exit_code", validation)
        self.assertIn("SHA-256 mismatch", validation["diagnostic"])
        self.assertEqual(report["error"], "receipt-llvm: " + validation["diagnostic"])

    def test_exact_stdout_stack_and_native_gc(self):
        row = {}
        # A Python child suffices to inspect the actual process limits.
        command = [sys.executable, "-B", "-c",
                   "import os, resource; print(*resource.getrlimit(resource.RLIMIT_STACK), "
                   "os.environ['MLF_GC_VERIFY'])"]
        actual = gate.execute(row, command, self.work, 30, expected=b"wrong\n", native=True)
        self.assertEqual(actual, b"2097152 2097152 2\n")
        self.assertEqual(row["category"], "stdout-mismatch")


if __name__ == "__main__":
    unittest.main()
