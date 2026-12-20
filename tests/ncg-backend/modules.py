"""Check every Tests.Modules.modulePrograms entry via source-file object emission."""
from pathlib import Path
import json
import re
import subprocess

from replay import SETTINGS, checked, clean_env, digest

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]


def check_source(directory, label, entry, flags, expected, compiler, control, runtime, gmp, stdin=b""):
    env = dict(clean_env(), PATH=str(directory / "no-tools"))
    reference = subprocess.run([control, *flags, "--run", entry], cwd=directory, env=env,
                               input=stdin, capture_output=True, timeout=300)
    checked(reference.returncode == 0 and reference.stdout == expected,
            f"{label} interpreter {reference.returncode}: {reference.stdout!r} {reference.stderr[:200]!r}")
    return check_object(directory, label, entry, flags, expected, compiler, runtime, gmp, stdin)


def check_object(directory, label, entry, flags, expected, compiler, runtime, gmp, stdin=b""):
    env = dict(clean_env(), PATH=str(directory / "no-tools"))
    obj = directory / "program.o"
    if entry is not None:
        produced = subprocess.run([compiler, *flags, "--emit-object", "--object", obj, entry],
                                  cwd=directory, env=env, capture_output=True, timeout=300)
        (directory / "emit.err").write_bytes(produced.stderr)
        checked(produced.returncode == 0 and not produced.stdout,
                f"{label} object generation {produced.returncode}: {produced.stderr[:300]!r}")
    checked(obj.read_bytes().startswith(bytes.fromhex("cffaedfe")), "missing Mach-O header")
    checked(not any(p.suffix in {".ll", ".s", ".bc"} for p in directory.rglob("*")), "non-native output")
    binary = directory / "program"
    subprocess.run(["/usr/bin/clang", obj, runtime, gmp, "-lm", "-Wl,-stack_size,0x10000000",
                    "-o", binary], check=True)
    for name, extra in SETTINGS:
        result = subprocess.run([binary], cwd=directory, env=dict(env, **extra),
                                input=stdin, capture_output=True, timeout=120)
        (directory / f"{name}.stdout").write_bytes(result.stdout)
        (directory / f"{name}.stderr").write_bytes(result.stderr)
        checked(result.returncode == 0 and result.stdout == expected and not result.stderr,
                f"{label} {name} {result.returncode}: {result.stdout!r} {result.stderr[:150]!r}")
    return dict(label=label, sha256=digest(obj), outcome="passed")


def run_modules(compiler, control, runtime, gmp, search, out):
    out.mkdir()
    raw = out / "raw-family-shadow"
    raw.mkdir()
    fixtures = out / "fixtures.json"
    with fixtures.open("wb") as generated, (out / "fixtures.log").open("wb") as log:
        subprocess.run([compiler, *search, "--run", HERE / "Fixtures.emlf"], cwd=raw,
                       env=dict(clean_env(), PATH=str(raw / "no-tools")), stdout=generated,
                       stderr=log, timeout=1800, check=True)
    dataset = json.loads(fixtures.read_text())
    rows = [check_object(raw, raw.name, None, [], b"22\n", compiler, runtime, gmp)]
    unboxed = out / "unboxed-result-returns"
    unboxed.mkdir()
    source = unboxed / "Main.emlf"
    source.write_text(dataset["unboxed"])
    expected = b"50005\n50013\n41\n77\n50000\n109\n99\n"
    rows.append(check_object(unboxed, unboxed.name, source, [], expected, compiler, runtime, gmp))
    programs = dataset["modules"]
    for i, row in enumerate(programs):
        directory = out / f"case-{i}"
        directory.mkdir()
        entry = directory / "Main.emlf"
        entry.write_text(row["source"])
        for name, body in row["libraries"].items():
            checked(re.fullmatch(r"[A-Za-z0-9_]+(?:\.[A-Za-z0-9_]+)*", name), "invalid module name")
            path = directory.joinpath(*name.split(".")).with_suffix(".emlf")
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(body)
        flags = [] if row["prelude"] else ["--no-prelude"]
        rows.append(check_source(directory, row["label"], entry, flags, row["expected"].encode(),
                                 compiler, control, runtime, gmp))
    examples = [
        ("modules/Main.emlf", b"25\n", b""),
        ("io-hello.emlf", b"What is your name? Hello, Ada\n", b"Ada\n"),
        ("monad-io.emlf", b"Hello from Monad IO!\nHello from Monad IO!\n", b""),
    ]
    for path, output, stdin in examples:
        directory = out / Path(path).stem
        directory.mkdir()
        rows.append(check_source(directory, path, ROOT / "examples" / path, [], output,
                                 compiler, control, runtime, gmp, stdin))
    (out / "summary.json").write_text(json.dumps(rows, indent=2) + "\n")
    print(f"{len(programs)} module fixtures, {len(examples)} examples and 2 worker checks passed", flush=True)
