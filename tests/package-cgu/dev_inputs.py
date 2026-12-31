"""Produce fresh checked inputs for the opt-in Darwin CGU experiment."""
import hashlib
import json
import os
from pathlib import Path
import platform
import subprocess
import sys
import time
import tomllib


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def pack(fields):
    return "".join(f"{len(f)}:{f}" for f in fields)


def limited(kib, argv):
    require(kib in (2048, 8192), "stack size")
    command = ('ulimit -s "$1" && test "$(ulimit -Ss)" = "$1" && '
               'test "$(ulimit -Hs)" = "$1" && shift && exec "$@"')
    return ["/bin/bash", "-c", command, "_", str(kib), *argv]


def require(ok, why):
    if not ok:
        raise ValueError(why)


# A library export, so that the validation root goes through exactly the
# same checked product and slot projection as any other consumer.
PROBE = """-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module CguProbe where

import MLF.Primitive
import qualified Bootstrap.BinaryCodec as Codec
import qualified Bootstrap.Separate as Separate

alias :: Int -> Int
alias = Codec.varBytes

unused :: Int
unused = panic "dev-lazy-bottom"

result :: IO ()
result = do
  argc <- getArgCount
  putStrLn (Separate.compactName "dev:probe")
  putStrLn (showInt (alias 128 + Codec.scalarBytes 65536))
  if argc == 0 then ioReturn () else putStrLn (showInt unused)
"""

ORIGINAL = "if schema == 11 then wireFormat11 else if schema == 10 then wireFormat10"
EDIT = "if schema == 10 then wireFormat10 else if schema == 11 then wireFormat11"


def generate(source, emlf, out, kib):
    out.mkdir()
    inputs = {}
    rows = {}

    def visit(name):
        if name not in rows:
            base = source / "libraries" / name
            manifest = base / "mlf.toml"
            doc = tomllib.loads(manifest.read_bytes().decode('utf-8'))
            inputs[manifest] = digest(manifest)
            deps = [visit(d) for d in sorted(doc.get("dependencies", {}))]
            mods = {m: base / f for m, f in sorted(doc["library"]["modules"].items())}
            inputs.update({p: digest(p) for p in mods.values()})
            rows[name] = (name + "/" + doc["version"] + "/library", mods, deps)
        return name

    visit("mlf-crates")
    require(len(rows) == 6 and len(rows["mlf-crates"][1]) == 17, rows.keys())
    original = rows["mlf-crates"][1]["Bootstrap.OpenFragment"].read_text()
    require(original.count(ORIGINAL) == 1, "private edit site changed")
    variant = out / "Edit.hs"
    variant.write_text(original.replace(ORIGINAL, EDIT))
    probe = out / "CguProbe.hs"
    probe.write_text(PROBE)
    builtin = out / "builtin"
    fixture = out / "Fixture.emlf"
    fixture.write_text("module Fixture where\nvalue = 42\n")
    env = {k: v for k, v in os.environ.items() if not k.startswith(("MLF_", "GHC"))}
    runs = []

    def spec(at, identity, mods, deps):
        (at / "queries").mkdir(parents=True)
        p = at / "crate.spec"
        p.write_text(pack(["MLF-CRATE-1", identity, "", "false",
                           pack(pack([m, str(f)]) for m, f in mods.items()),
                           pack(map(str, deps)), str(at / "queries"), str(builtin)]))
        return p

    def run(at, *args):
        argv = [str(emlf), "build", "--emit", *args, "crate.spec", "-o", "unit"]
        before = time.monotonic_ns()
        subprocess.run(limited(kib, argv), cwd=at, env=env, check=True)
        runs.append(dict(at=str(at), argv=argv, ns=time.monotonic_ns()-before))

    prep = out / "prep"
    spec(prep, "cgu-probe/builtin", {"Fixture": fixture}, [])
    run(prep, "checked")
    prelude = builtin.with_suffix(".mlfci")
    locations = {}
    steps = []
    for name, (identity, mods, deps) in rows.items():
        at = out / name
        direct = [prelude, *(locations[d] for d in deps)]
        s = spec(at, identity, mods, direct)
        locations[name] = at / "unit.mlfci"
        if name == "mlf-crates":
            spec(out / "edit", identity, dict(mods, **{"Bootstrap.OpenFragment": variant}), direct)
        else:
            steps.append(pack([str(s), str(at / "unit")]))
    cold = out / "mlf-crates"
    (cold / "build.plan").write_text(pack(["MLF-CRATE-PLAN-1", pack(steps)]))
    run(cold, "checked", "--no-incremental", "--steps", "build.plan")
    run(out / "edit", "checked", "--no-incremental")
    root = out / "probe"
    spec(root, "dev-probe/1/library", {"CguProbe": probe}, [prelude, locations["mlf-crates"]])
    run(root, "checked", "--no-incremental")
    edited_root = out / "probe-edit"
    spec(edited_root, "dev-probe/1/library", {"CguProbe": probe}, [prelude, out / "edit/unit.mlfci"])
    run(edited_root, "checked", "--no-incremental")
    objects = {}
    for ci in [prelude, *locations.values(), out / "edit/unit.mlfci", root / "unit.mlfci", edited_root / "unit.mlfci"]:
        for file in (ci, ci.with_suffix(".mlfco")):
            objects[str(file.relative_to(out))] = digest(file)
    require(objects["mlf-crates/unit.mlfco"] != objects["edit/unit.mlfco"], "unchanged checked object")
    require(all(digest(p) == h for p, h in inputs.items()), "source drift")
    summary = dict(producer=digest(emlf), source_root=str(source),
                   files={str(p.relative_to(source)): h for p, h in inputs.items()},
                   objects=objects, stack_kib=kib, runs=runs, probe=digest(probe), edit=digest(variant))
    (out / "inputs.json").write_text(json.dumps(summary, indent=2) + "\n")
    print("PASS checked inputs", kib, len(inputs), len(objects), digest(out / "inputs.json"), flush=True)


if __name__ == "__main__":
    require((platform.system(), platform.machine()) == ("Darwin", "arm64"), "requires Darwin arm64")
    src, compiler, directory, stack_kib = sys.argv[1:]
    generate(Path(src).resolve(strict=True), Path(compiler).resolve(strict=True),
             Path(directory).resolve(), int(stack_kib))
