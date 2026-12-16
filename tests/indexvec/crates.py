"""Check the declaration identity boundary between separately compiled crates."""

import hashlib
import itertools
import json
import shutil
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "tools/performance/compiler-shapes"))
import crate_cli


def frame(fields):
    return "".join(f"{len(field)}:{field}" for field in fields)


def check_crates(run, work, compiler, reference=None):
    work.mkdir()
    header = "-- mlf:syntax shared-haskell-v1\n{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes, KindSignatures, FlexibleContexts, FlexibleInstances, MultiParamTypeClasses, OverloadedStrings #-}\n"
    lib = work / "ZLib.hs"
    lib.write_text(header + "module ZLib (value) where {\nimport MLF.Primitive;\nvalue :: Int;\nvalue = 41\n}\n")
    app = work / "Client.hs"
    app.write_text(header + "module Client where {\nimport MLF.Primitive;\nimport qualified ZLib as L;\nmain = putStrLn (showInt (addInt L.value 1))\n}\n")
    products, cases = {}, []

    def compile_unit(exe, name, source, identity, entry, dependencies, *, no_prelude=False):
        prefix = work / name
        cache = work / (name + "-cache")
        if cache.exists():
            shutil.rmtree(cache)
        spec = prefix.with_suffix(".spec")
        spec.write_text(frame(["MLF-CRATE-1", identity, entry, "true" if no_prelude else "false",
            frame([frame([source.stem, str(source)])]), frame(dependencies),
            str(cache), str(work / "builtin/unit")]))
        run([exe, *commands[exe], spec, "-o", prefix])
        result = {ext: hashlib.sha256(prefix.with_suffix(ext).read_bytes()).hexdigest()
                  for ext in (".mlfci", ".mlfco", ".queries")}
        if products.setdefault(name, result) != result:
            raise AssertionError(f"{name} artifact changed with the producer/client combination")

    compilers = {"candidate": compiler}
    if reference is not None:
        reference = reference.resolve(strict=True)
        compilers = {"previous": reference, **compilers}
    commands = {binary: crate_cli.stage(crate_cli.detect(binary), "checked") for binary in compilers.values()}
    for producer, client in itertools.product(compilers, repeat=2):
        compile_unit(compilers[producer], "library", lib, "lib", "", [])
        compile_unit(compilers[client], "client", app, "client", "Client", [str(work / "library.mlfci")])
        for reader in compilers.values():
            run([reader, "--run-crate", work / "client.mlfci"], expected=b"42\n")
        cases.append({"library": producer, "client": client, "readers": list(compilers), "stdout": "42"})
    # The inferred provider type puts D's dictionary in a bounded result
    # variable beyond C's first argument. The client must pass both classes.
    provider = work / "Provider.emlf"
    provider.write_text("module Provider where\n"
                        "import MLF.Primitive (Bool)\n"
                        "class C a where { c :: a -> Bool }\n"
                        "class D a where { d :: a -> Bool }\n"
                        "run f g x = if c x then f (g x) else if d (g x) then g x else f (g x)\n")
    client = work / "Main.emlf"
    client.write_text("module Main where\nimport MLF.Primitive (Int, Bool(..), addInt, printInt)\nimport Provider\n"
                      "instance C Int where { c x = True }\ninstance D Int where { d x = True }\n"
                      "main = printInt (run (\\n -> n) (\\n -> addInt n 1) (41 :: Int))\n")
    compile_unit(reference or compiler, "qualified-library", provider, "provider", "", [], no_prelude=True)
    compile_unit(compiler, "qualified-client", client, "client", "Main", [str(work / "qualified-library.mlfci")],
                 no_prelude=True)
    run([compiler, "--run-crate", work / "qualified-client.mlfci"], expected=b"42\n")

    # A local graph can refer to the client's dictionary while the provider's
    # dictionary remains available for resolving another use of the same method.
    defs = work / "Defs.hs"
    defs.write_text(header + "module Defs (Score(..), Box(..)) where {\n"
                    "import MLF.Primitive;\n"
                    "data Box = Box Int;\n"
                    "class Score a where { score :: a -> Int };\n"
                    "instance Score Box where { score (Box n) = addInt n 10 }\n}\n")
    scoped = work / "Scoped.hs"
    scoped.write_text(header + "module Scoped (main) where {\n"
                      "import MLF.Primitive; import Defs;\n"
                      "data Local = Local Int;\n"
                      "instance Score Local where { score (Local n) = addInt n 20 };\n"
                      "fromProvider = score (Box 5); fromClient = score (Local 4);\n"
                      "main = putStrLn (showInt (addInt fromProvider fromClient))\n}\n")
    compile_unit(reference or compiler, "score-library", defs, "score-provider", "", [], no_prelude=True)
    compile_unit(compiler, "score-client", scoped, "score-client", "Scoped", [str(work / "score-library.mlfci")],
                 no_prelude=True)
    run([compiler, "--run-crate", work / "score-client.mlfci"], expected=b"39\n")
    (work / "checks.json").write_text(json.dumps({"products": products, "cases": cases}, indent=2) + "\n")
