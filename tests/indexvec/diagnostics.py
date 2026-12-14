"""Compare public source diagnostics across declaration table layouts."""
import json
from pathlib import Path
import subprocess

from crates import crate_cli, frame


def check_declaration_order(folder, compiler):
    folder.mkdir()
    checked = crate_cli.stage(crate_cli.detect(compiler), "checked")
    fixtures = Path(__file__).resolve().with_name("declaration-order")
    # Independent recursive definitions are checked in the same order after
    # a source permutation. A call from left to right changes which pattern
    # error is reported first.
    signature = "recursive definition Main.right requires an explicit closed signature"
    expected = {
        "independent-left-first": signature,
        "independent-right-first": signature,
        "reversed": "constructor pattern arity mismatch: Main.A",
        "nested": "constructor pattern arity mismatch: Main.B",
    }
    failures = []
    for case, message in expected.items():
        work = folder / case
        work.mkdir()
        source = fixtures / case / "Main.emlf"
        spec = work / "crate.spec"
        spec.write_text(frame(["MLF-CRATE-1", "inventory-order", "Main", "true",
                               frame([frame(["Main", str(source)])]), "",
                               str(work / "cache"), str(work / "builtin")]))
        result = subprocess.run([compiler, *checked, spec, "-o", work / "unit"],
                                capture_output=True, timeout=360)
        if (result.returncode, result.stdout, result.stderr) != (1, b"", (message + "\n").encode()):
            failures.append(f"{case}: exit {result.returncode}, stdout {result.stdout!r}, stderr {result.stderr!r}")
    if failures:
        raise ValueError(f"{compiler} declaration diagnostics:\n" + "\n".join(failures))
    return expected


def check_diagnostics(folder: Path, compiler: Path, reference: Path | None = None):
    from test_direct import dependency_diagnostics
    folder.mkdir()
    (folder / "A.emlf").write_text("module A (value) where\nvalue = 41\n")
    (folder / "B.emlf").write_text("module B (value) where\nimport MLF.Primitive (Bool(..))\nvalue = True\n")
    main = folder / "Test.emlf"
    mismatch_shadow = f"Inference: {main}:4:19: type constructor mismatch: Bool versus Int\n".encode()
    mismatch_dict = f"Inference: {main}: type constructor mismatch: Bool versus Int\n".encode()
    cases = [
        ("ambiguous imports", "import A\nimport B\nmain = value\n",
         f"ModuleResolution: {main}: ambiguous name value: A.value, B.value\n".encode()),
        ("local shadow", "import MLF.Primitive (addInt, Bool(..))\nimport qualified A as X\nmain = (\\value -> addInt (X.value) value) True\n", mismatch_shadow),
        ("generated dictionary", "import MLF.Primitive (Int, Bool(..))\nclass Tag a where { tag :: a -> Int }\n"
         "instance Tag Bool where { tag x = x }\nmain = tag True\n", mismatch_dict),
        ("unresolved spelling", "import qualified A as X\nmain = X.missing\n",
         f"ModuleResolution: {main}: name is not in scope: X.missing\n".encode()),
        ("source location", "main = (1 + ) +\n", f"Parsing: {main}:3:1: unexpected }}; expected False\n".encode()),
    ]
    results = {}
    def expect(path, label, expected):
        for exe in [compiler] if reference is None else [reference, compiler]:
            result = subprocess.run([exe, "--no-prelude", "--type", path], capture_output=True, timeout=360)
            if result.returncode != 1 or result.stdout or dependency_diagnostics(result.stderr)[1] != expected:
                raise ValueError(f"{exe}: {label}: {result.returncode}, {result.stdout!r}, {result.stderr!r}")
        results[label] = expected.decode().rstrip()

    for label, source, expected in cases:
        main.write_text("module Test where\n" + source)
        expect(main, label, expected)

    # The type fixed by the signature and the type found in the first bad
    # source arm must appear in their ordinary order, with original graph IDs.
    shared = folder / "GroundDispatch.hs"
    header = ("-- mlf:syntax shared-haskell-v1\n"
              "{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes, KindSignatures, FlexibleContexts, FlexibleInstances, MultiParamTypeClasses, OverloadedStrings #-}\n"
              "module GroundDispatch where { import MLF.Primitive;\n"
              "pick :: [] String -> Int; pick xs = case xs of {\n"
              '["a","first"] -> 1; ["b","second"] -> False; _ -> ')
    for label, fallback, expected in [
        ("ground pattern first mismatch", "False",
         f"Inference: {shared}:4:42: type constructor mismatch: Int versus Bool\n".encode()),
        ("ground pattern original graph IDs", r"\x -> x",
         f"Inference: {shared}:4:42: type constructor mismatch: Bool versus a -> a\n".encode()),
    ]:
        shared.write_text(header + fallback + " }; main = pick }\n")
        expect(shared, label, expected)
    if reference is not None:
        check_declaration_order(folder / "declaration-order-reference", reference)
    results.update(check_declaration_order(folder / "declaration-order", compiler))
    (folder / "diagnostics.json").write_text(json.dumps(results, indent=2) + "\n")
