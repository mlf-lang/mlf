"""Exercise unedited Hackage transformers and mtl with the real Guest package loader.

Example (from the repository root):
  python3 -B tools/shared/test_hackage_mtl.py --build-receipt RECEIPT \
    --tarball-dir DIR --mode probe --report probe.json

--fetch downloads both pins into memory instead. The four modes require the
same two archives. A probe records all 48 results before returning nonzero on
blockers. See tests/fixtures/hackage-mtl/README.md for the acceptance matrix.
"""
from __future__ import annotations

import argparse
from collections import Counter
from copy import deepcopy
import hashlib
import io
import json
import os
from pathlib import Path
import re
import resource
import shutil
import signal
import subprocess
import sys
import tarfile
import tempfile
import time
import tomllib
from urllib.request import urlopen

if __package__:
    from . import manifest_toml
    from .test_direct import TRANSFER_RECEIPT, authenticate_build, identified, sha
else:
    import manifest_toml
    from test_direct import TRANSFER_RECEIPT, authenticate_build, identified, sha


ROOT = Path(__file__).resolve().parents[2]
FIXTURES = ROOT / "tests/fixtures/hackage-mtl"
PINS = {
    "transformers-0.6.3.0": "5168de8f2f07932968eb8349da1093b3c1f1e63fb7a5447b481618ea733ff683",
    "mtl-2.3.2": "3f9aa94facd3927a2a0f18968bfc3200b6a48ab5112ed0c7ec34c53785fd64b6",
}
EXTRA = {"Control.Monad.Accum", "Control.Monad.Select"}
MODES = ("transformers", "mtl-core22", "mtl-full24")
STACK = 2 << 20
MAX_ARCHIVE = 16 << 20
SIGNATURES = "Control.Monad.Signatures"
RECEIPT_ERRORS = (OSError, ValueError, KeyError, TypeError, RuntimeError)


def require(condition, message):
    if not condition:
        raise ValueError(message)


def digest(data):
    return hashlib.sha256(data).hexdigest()


def templates():
    result = {}
    for pin in PINS:
        doc = tomllib.loads((FIXTURES / (pin + ".mlf.toml")).read_text(encoding='utf-8'))
        name = doc["name"]
        require(f"{name}-{doc['version']}" == pin, f"wrong package identity for {pin}")
        require(doc["format"] == 1 and doc["source-syntax"] == "haskell2010", pin)
        # GHC is undefined. transformers needs no __MHS__: it would add 15
        # import lines, including Foldable(foldMap) and Traversable(traverse).
        # mtl needs both the monokinded ContT instance and the explicit
        # quantified premise of liftCallCC (Control/Monad/Cont/Class.hs).
        defines = {"__MHS__": "1"} if name == "mtl" else {}
        require(doc.get("cpp-defines", {}) == defines, f"unexpected CPP macros for {pin}")
        modules = doc["library"]["modules"]
        require(len(modules) == 24 and all(
            re.fullmatch(r"[A-Z]\w*(?:\.[A-Z]\w*)*", n) and path == n.replace(".", "/") + ".hs"
            for n, path in modules.items()
        ), f"invalid exposed module list for {pin}")
        result[name] = doc
    require(len(module_paths(result)) == 48, "duplicate module ownership")
    return result


def module_paths(specs):
    return {name: f"{pkg}-{doc['version']}/{path}" for pkg, doc in specs.items()
            for name, path in doc["library"]["modules"].items()}


def exposed(cabal):
    # Only the unconditional library stanza. The two more deeply indented
    # transformers stanzas supply pre-7.9 / pre-7.11 compatibility modules.
    blocks = re.findall(r"(?mi)^  exposed-modules:[ \t]*\n((?:    [\w.]+[ \t]*(?:\n|$))+)", cabal)
    require(len(blocks) == 1, "expected a single unconditional Cabal exposed-modules list")
    return blocks[0].split()


def read_archive(pin, directory):
    if directory is None:
        url = f"https://hackage-content.haskell.org/package/{pin}/{pin}.tar.gz"
        source = urlopen(url, timeout=60)
    else:
        source = (directory / (pin + ".tar.gz")).open("rb")
    data = bytearray()
    with source:
        while chunk := source.read(min(64 << 10, MAX_ARCHIVE + 1 - len(data))):
            data.extend(chunk)
            require(len(data) <= MAX_ARCHIVE, f"{pin}.tar.gz exceeds {MAX_ARCHIVE} bytes")
    require(digest(data) == PINS[pin], f"{pin}.tar.gz SHA-256 mismatch")
    return bytes(data)


def unpack(work, specs, directory):
    """Extract only the validated 48 paths, never links, setup scripts or legacy modules."""
    expected = {}
    for pin in PINS:
        pkg = pin.split("-")[0]
        modules = specs[pkg]["library"]["modules"]
        archive = read_archive(pin, directory)
        with tarfile.open(fileobj=io.BytesIO(archive), mode="r:gz") as tar:
            names = Counter(tar.getnames())

            def member(path):
                key = f"{pin}/{path}"
                require(names[key] == 1 and tar.getmember(key).isfile(), f"invalid member {key}")
                return tar.extractfile(key).read()

            names_in_cabal = exposed(member(pkg + ".cabal").decode("utf-8"))
            require(sorted(names_in_cabal) == sorted(modules), f"{pin}: Cabal/module mismatch")
            for path in modules.values():
                data = member(path)
                dest = work / pin / path
                dest.parent.mkdir(parents=True, exist_ok=True)
                with dest.open("xb") as stream:
                    stream.write(data)
                expected[f"{pin}/{path}"] = digest(data)
    require(len(expected) == 48, "incomplete archive inventory")
    verify_sources(work, expected)
    return expected


def hashes(work):
    result = {}
    for pin in PINS:
        root = work / pin
        # Record invalid entries without following links. The final report
        # must preserve the inventory difference even when validation fails.
        if not root.is_dir() or root.is_symlink():
            result[pin] = None
            continue
        for path in sorted(root.rglob("*.hs")):
            key = path.relative_to(work).as_posix()
            result[key] = sha(path) if not path.is_symlink() and path.is_file() else None
    return result


def verify_sources(work, expected, *, report=None):
    actual = hashes(work)
    changed = sorted(p for p in actual.keys() | expected.keys()
                     if p not in expected or actual.get(p) != expected[p])
    if report is not None:
        report.update(after=actual, unchanged=not changed, changed=changed)
    invalid = [p for p in changed if p in actual and actual[p] is None]
    require(not invalid, f"invalid source entry: {invalid}")
    require(not changed, f"upstream source inventory or SHA-256 changed: {changed}")
    return actual


def import_graph(work, paths):
    # For these two pinned packages all edges between exposed modules are
    # unconditional. Compared against both active CPP outputs. Version guards
    # around imports affect only external base/GHC modules. Leave CPP itself
    # (and the .hs bytes) entirely to the package manager.
    graph = {}
    for name, path in paths.items():
        code = re.sub(r"{-.*?-}", "", (work / path).read_text(encoding="utf-8"), flags=re.S)
        require(re.search(r"(?m)^module\s+" + re.escape(name) + r"\b", code), path)
        imports = re.findall(r"(?m)^import\s+(?:qualified\s+)?([A-Z][\w.]+)", code)
        graph[name] = sorted(set(imports) & paths.keys())
    return graph


def closure(graph, root):
    members = set()
    todo = [root]
    while todo:
        name = todo.pop()
        if name not in members:
            members.add(name)
            todo.extend(graph[name])
    return members


def selection(specs, mode):
    names = set(module_paths(specs))
    if mode == "transformers":
        return set(specs["transformers"]["library"]["modules"])
    if mode == "mtl-core22":
        return names - EXTRA
    require(mode == "mtl-full24", mode)
    return names


def manifest(directory, doc):
    path = directory / "mlf.toml"
    manifest_toml.write(path, doc)
    return path


def overlay(work, specs, selected, *, single=None):
    """Write manifests beside the pinned sources. A partial graph changes only membership."""
    selected = set(selected)
    if single in specs["mtl"]["library"]["modules"]:
        # Keep a real, import-free transformers dependency for its version
        # macro while isolating the mtl target from unrelated parse errors.
        selected.add(SIGNATURES)
    roots = {}
    for pkg, original in specs.items():
        doc = deepcopy(original)
        modules = doc["library"]["modules"]
        subset = {k: v for k, v in modules.items() if k in selected}
        if not subset:
            continue
        if single in subset:
            # The plan command fully parses a private target before testing
            # import visibility. Never try to link this module as a Main.
            del doc["library"]
            doc["executables"] = {"isolate": {"main": subset[single]}}
        else:
            doc["library"]["modules"] = subset
        roots[pkg] = manifest(work / f"{pkg}-{doc['version']}", doc)
    return roots


def limit_stack():
    resource.setrlimit(resource.RLIMIT_CORE, (0, 0))
    resource.setrlimit(resource.RLIMIT_STACK, (STACK, STACK))


def classify(status, diagnostic):
    """Classify observed diagnostics, without guessing a kernel ticket from the filename."""
    if status == 0:
        return "ok"
    if status is None:
        return "timeout"
    if status < 0:
        return "signal"
    for label, pattern in (
        ("cpp", r"CPP preprocessing|CPP output|cpp-defines|MIN_VERSION_|#include"),
        ("functional-dependency", r"functional dependenc(?:y|ies)\b"),
        ("pragma", r"LANGUAGE|pragma|unsupported extension|requires.*syntax"),
        ("instance-synonym", r"outermost instance head"),
        ("method-context", r"only managed HasCallStack|class methods require ordinary"),
        ("nested-constraint", r"outside of a type scheme|constraints must be translated before kind checking"),
        ("instance", r"instance method|instance context|instance head|overlapping instance|missing instance"),
        ("kind", r"kind mismatch|kind checking|kind of|type constructor arity|of kind"),
        ("syntax", r"named modules contain declarations only|unexpected |parse error|lexical|"
                   r"expected (?:identifier|type|token)|deriving supports"),
        ("import", r"is not declared in this|missing module|unknown module|import cycle|unknown import"),
        ("name", r"unknown (?:name|type|value)|not in scope|unbound |ambiguous name|not exported|not a visible member"),
        ("inference", r"Inference|cannot unify|type mismatch|no instance|unsatisfied|ambiguous constraint"),
        ("toolchain", r"toolchain|not found|no such file or directory|linker|unsupported target"),
    ):
        if re.search(pattern, diagnostic, re.I):
            return label
    return "unclassified"


def execute(row, cmd, work, timeout, *, stdin=b"", expected=None, native=False, isolate=None, tools=None):
    env = os.environ.copy()
    if tools:
        # A child changes directory. Keep even empty PATH entries anchored
        # to the caller, and execute the same tools as the receipt checks.
        env["PATH"] = os.pathsep.join(str(Path(p).absolute()) for p in os.get_exec_path())
        env.update(CC=tools["clang"]["path"], MLF_CLANG=tools["clang"]["path"],
                   MLF_BUILD_RUNNER=tools["runner"]["path"])
    if native:
        env.update(MLF_GC_VERIFY="2", MLF_NURSERY_MB="1")
    row.update(command=list(map(str, cmd)), stack_bytes=STACK)
    start = time.monotonic()
    with subprocess.Popen(cmd, cwd=work, stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                          stderr=subprocess.PIPE, env=env, preexec_fn=limit_stack,
                          start_new_session=True) as child:
        try:
            out, err = child.communicate(stdin, timeout=timeout)
            status = child.returncode
        except subprocess.TimeoutExpired:
            try:
                os.killpg(child.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            out, err = child.communicate()
            status = None
    diagnostic = (err or (out if status else b"")).decode("utf-8", "replace")
    row.update(exit_code=status, seconds=round(time.monotonic() - start, 3),
               category=classify(status, diagnostic), diagnostic=diagnostic,
               stdout_sha256=digest(out))
    if isolate and not out:
        isolate_result(row, *isolate)
    row["diagnostic"] = diagnostic[-4000:]
    if native:
        row["MLF_GC_VERIFY"] = 2
    if expected is not None:
        row.update(stdout=out[:2000].decode("utf-8", "replace"), expected_sha256=digest(expected))
        if status == 0 and out != expected:
            row["category"] = "stdout-mismatch"
    return out


def pkg_command(tools, root, manifest_path, backend, *, plan=False):
    cmd = [tools["manager"]["path"], "--offline", "--locked", "--manifest", manifest_path,
           "--compiler", tools["compiler"]["path"], "--clang", tools["clang"]["path"],
           "--pkg-config", tools["pkg-config"]["path"], "--runtime", ROOT / "runtime/mlf_runtime.c",
           "--cache-dir", root / backend / "cache", "--build-dir", root / backend,
           "--jobs", "1", "--backend=" + backend]
    if plan:
        return cmd + ["plan"]
    return cmd + ["build", "--target", "probe", "--crate-layout", "multi", "--link-mode", "native"]


def tool_commands(tools):
    """Resolve relative overrides and PATH lookups once, before any child chdir."""
    cc = os.environ.get("CC") or os.environ.get("MLF_CLANG") or "clang"
    runner = os.environ.get("MLF_BUILD_RUNNER") or str((tools / "mlfpkg").resolve().with_name("mlf-build-runner"))
    commands = {}
    for key, name in (("clang", cc), ("pkg-config", "pkg-config"), ("runner", runner)):
        path = name if os.path.dirname(name) else shutil.which(name)
        commands[key] = Path(path).resolve() if path else None
    return commands


def tool_inputs(commands, producer):
    """Resolve the same tools as Package.Command and Package.Scheduler before the first build."""
    runtime = ROOT / "runtime/mlf_runtime.c"
    result = {"implementation-identity": producer["implementation_identity"],
              "compiler": producer["outputs"]["emlf"], "manager": producer["outputs"]["mlfpkg"],
              "runtime-path": str(runtime), "runtime": {
                  str(p): sha(p) for p in runtime.parent.iterdir() if p.suffix in (".c", ".h")}}
    for key, path in commands.items():
        require(path and path.is_file() and os.access(path, os.X_OK), f"missing executable for {key}: {path}")
        result[key] = identified(path)
    return result


def build_inputs(app_manifest, manifests, selected, paths, before):
    """Snapshot the complete local package graph before handing it to mlfpkg."""
    app = app_manifest.parent
    libraries = {**manifests, "mlf-base": app.parent / "mlf-base/mlf.toml"}
    packages = {}
    modules = {}
    original = {}
    for name, path in libraries.items():
        raw = path.read_bytes()
        doc = tomllib.loads(raw.decode('utf-8'))
        require(doc["name"] == name, f"wrong manifest for {name}")
        modules[name] = doc["library"]["modules"]
        sources = {p: sha(path.parent / p) for p in modules[name].values()}
        packages[name] = {"name": name, "version": doc["version"], "manifest": digest(raw),
                          "path": os.path.relpath(path.parent.resolve(), app), "sources": sources}
        if name != "mlf-base":
            pin = f"{name}-{doc['version']}"
            require(pin in PINS, f"unknown library {pin}")
            original.update({f"{pin}/{p}": h for p, h in sources.items()})
    require(original == {paths[k]: before[paths[k]] for k in selected},
            "overlay does not cover the selected original source bytes")
    raw = app_manifest.read_bytes()
    doc = tomllib.loads(raw.decode('utf-8'))
    name = doc["name"]
    require(name not in libraries and set(doc["dependencies"]) == set(libraries),
            "unexpected application dependencies")
    require(doc["executables"] == {"probe": {"main": "Main.emlf", "profile": "compact-gc"}}
            and doc["source-syntax"] == "mlf-haskell-v1", "unexpected application entry")
    packages[name] = {"name": name, "version": doc["version"], "manifest": digest(raw),
                      "path": ".", "sources": {"Main.emlf": sha(app / "Main.emlf")}}
    return {"root": app, "app": name, "target": doc["executables"]["probe"],
            "packages": packages, "modules": modules}


def checked_file(path, expected):
    require(path.resolve(strict=True) == path and path.is_file() and sha(path) == expected,
            f"file or SHA-256 mismatch: {path}")
    return expected


def checked_artifact(builds, cache, kind):
    rows = [r for r in builds if r["kind"] == kind]
    require(len(rows) == 1, f"missing or duplicate {kind}")
    key = rows[0]["key"]
    require(re.fullmatch("[0-9a-f]{64}", key), f"invalid artifact key for {kind}")
    directory = cache / key
    path = directory / "artifact.json"
    require(path.resolve(strict=True) == path, f"invalid artifact path for {kind}")
    raw = path.read_bytes()
    stamp = json.loads(raw)
    require(stamp["key"] == key and rows[0].get("files", stamp["files"]) == stamp["files"],
            f"artifact does not match build for {kind}")
    return directory, stamp, digest(raw)


def check_library_sources(name, inputs, expected, tools):
    """The package snapshot alone does not say which inputs produced a cached library."""
    package = expected["packages"][name]
    root = (expected["root"] / package["path"]).resolve()
    modules = expected["modules"][name]
    sources = inputs["sources"]
    require(isinstance(sources, dict) and sources.keys() == modules.keys(), f"wrong library source inventory: {name}")
    for module, filename in modules.items():
        row = sources[module]
        error = f"wrong library source: {name}/{module}"
        require(isinstance(row, dict) and row.get("path") == str(root / filename)
                and row.get("sha256") == package["sources"][filename]
                and row.get("syntax") == "mlf-haskell-v1", error)
        if name == "mlf-base":
            continue
        # All 24 transformers modules and only Cont.Class in mtl declare CPP.
        cpp = name == "transformers" or module == "Control.Monad.Cont.Class"
        require(row.get("guest_profile") == "haskell2010" and ("cpp" in row) == cpp, error)
        if cpp:
            detail = row["cpp"]
            require(isinstance(detail, dict) and isinstance(detail.get("defines"), dict), error)
            defines = detail["defines"]
            keys = {"MIN_VERSION_base(a,b,c)", "MIN_VERSION_mlf_base(a,b,c)"}
            if name == "mtl":
                keys.update(("MIN_VERSION_transformers(a,b,c)", "__MHS__"))
                require(defines.get("__MHS__") == "1", error)
            require(set(defines) == keys and detail["clang"] == tools["clang"]
                    and re.fullmatch("[0-9a-f]{64}", detail["preprocessed_sha256"]), error)


def checked_dependencies(builds, cache, crates, metadata, expected, tools):
    # These applications declare every selected library directly and have no
    # library of their own. Manifest.directPackages orders edges by package name.
    dependencies = {}
    for name in sorted(crates.keys() - {expected["app"]}):
        identity = crates[name]
        directory, stamp, _ = checked_artifact(builds, cache, "crate " + identity)
        interface = directory / "unit.mlfci"
        inputs = stamp["inputs"]
        require(inputs["crate"] == identity and metadata[identity] == str(interface)
                and inputs["compiler"] == tools["compiler"] and inputs["manager"] == tools["manager"],
                f"library receipt does not match {identity}")
        check_library_sources(name, inputs, expected, tools)
        files = stamp["files"]
        dependencies[identity] = {
            "path": str(interface),
            "metadata": checked_file(interface, files["unit.mlfci"]),
            "object": checked_file(directory / "unit.mlfco", files["unit.mlfco"]),
        }
    return dependencies


def checked_build(directory, backend, expected, tools):
    """Bind the manifest snapshot, checked target, executable cache and published bytes."""
    raw = (directory / "build-report.json").read_bytes()
    report = json.loads(raw)
    cache = directory / "cache"
    require(isinstance(report, dict) and report.get("format") == 1 and report["complete"] is True
            and report["implementation"] == "MLF" and report["cache_directory"] == str(cache),
            f"incomplete or misplaced {backend} build")
    chain = report["toolchain"]
    require(chain["backend"] == backend and all(
        v is not None and chain[k] == v for k, v in tools.items() if k != "runner"
    ), f"wrong {backend} toolchain")
    schedules = report["scheduler"]
    outcomes = report["scheduler_results"]
    require(tools["runner"] and schedules and all(s["helper"] == tools["runner"] for s in schedules)
            and len(outcomes) == len(schedules)
            and all(s["complete"] is True and s["exit_code"] == 0 for s in outcomes),
            "unverified build runner")
    require(report["build_strategies"] == [{"target": "probe", "crate-layout": "multi",
                                             "schedule": "split", "link-mode": "native"}],
            "wrong build strategy")
    packages = expected["packages"]
    rows = report["packages"]["packages"]
    require(report["packages"]["format"] == 1 and len(rows) == len(packages)
            and {p["name"]: p for p in rows} == packages, "package manifest or source snapshot mismatch")
    app = expected["app"]
    crates = {}
    for name, package in packages.items():
        root = (expected["root"] / package["path"]).resolve()
        checked_file(root / "mlf.toml", package["manifest"])
        for filename, checksum in package["sources"].items():
            checked_file(root / filename, checksum)
        kind = "target-probe" if name == app else "library"
        crates[name] = f"{name}/{package['version']}/{kind}"
    require(Counter(r["crate"] for r in report["crates"]) == Counter(crates.values()),
            "missing, duplicate or unexpected crate")
    target = crates[app]
    crate, checked, crate_sha = checked_artifact(report["builds"], cache, "crate " + target)
    inputs = checked["inputs"]
    entry = packages[app]["sources"]["Main.emlf"]
    metadata = {r["crate"]: r.get("metadata") for r in report["crates"]}
    require(metadata[target] == str(crate / "unit.mlfci") and inputs["crate"] == target and inputs["entry"] == "Main"
            and inputs["compiler"] == tools["compiler"] and inputs["manager"] == tools["manager"]
            and set(inputs["sources"]) == {"Main"} and inputs["sources"]["Main"]["sha256"] == entry
            and inputs["sources"]["Main"]["path"] == str(expected["root"] / "Main.emlf"),
            "checked target entry does not match Main.emlf")
    dependencies = checked_dependencies(report["builds"], cache, crates, metadata, expected, tools)
    require(inputs.get("dependencies") == list(dependencies.values()),
            "checked target dependencies do not match the selected libraries")
    kind = f"executable {app}:probe"
    require([r["kind"] for r in report["builds"] if str(r["kind"]).startswith("executable ")] == [kind],
            "unexpected executable inventory")
    artifact, stamp, stamp_sha = checked_artifact(report["builds"], cache, kind)
    files = stamp["files"]
    binary = artifact / "program"
    pubs = report["pending-publications"]
    require(len(pubs) == 1 and pubs[0]["name"] == "probe" and pubs[0]["key"] == stamp["key"]
            and pubs[0]["files"] == files and pubs[0]["artifact"] == str(artifact)
            and pubs[0]["binary"] == str(binary), "publication differs from selected artifact")
    assembly = stamp["inputs"]
    require(assembly["toolchain"] == chain and assembly["target"] == expected["target"]
            and assembly["crate-path"] == str(crate) and assembly["binary"] == files["program"],
            "executable inputs do not match the checked target")
    for filename, field in (("unit.mlfci", "metadata"), ("unit.mlfco", "object")):
        require(checked["files"][filename] == assembly[field] == files[filename],
                f"checked target and executable disagree on {filename}")
        checked_file(crate / filename, files[filename])
        checked_file(artifact / filename, files[filename])
    checked_file(binary, files["program"])
    published = checked_file(directory / "bin/probe", files["program"])
    evidence = {"backend": backend, "target": target, "entry_sha256": entry, "packages": packages,
                "build_report_sha256": digest(raw), "crate_key": checked["key"],
                "crate_stamp_sha256": crate_sha, "key": stamp["key"], "artifact_sha256": stamp_sha,
                "files": {k: files[k] for k in ("unit.mlfci", "unit.mlfco", "program")},
                "published_sha256": published, "dependencies": dependencies}
    return artifact / "unit.mlfci", evidence


def smoke(work, tools, specs, args, report):
    mode = args.mode
    selected = selection(specs, mode)
    paths = module_paths(specs)
    report["selected"] = sorted(selected)
    manifests = overlay(work, specs, selected)
    app = work / "app"
    shutil.copytree(FIXTURES / (mode + "-smoke"), app)
    app_manifest = app / "mlf.toml"
    inputs = build_inputs(app_manifest, manifests, selected, paths, report["before"])
    artifacts = report["artifacts"] = {}
    stdin = (app / "stdin.txt").read_bytes() if (app / "stdin.txt").exists() else b""
    golden = (app / "stdout.txt").read_bytes()
    require(golden and golden.endswith(b"\n"), "empty or unterminated stdout oracle")
    steps = report["steps"] = []

    def run(stage, cmd, **kwargs):
        row = {"stage": stage}
        steps.append(row)
        out = execute(row, cmd, work, args.timeout, tools=tools, **kwargs)
        require(row["category"] == "ok", f"{stage}: {row['category']} {row['diagnostic']}")
        return out

    compiler = tools["compiler"]["path"]
    for backend in ("llvm", "mlf-ncg"):
        directory = work / backend
        run("build-" + backend, pkg_command(tools, work, app_manifest, backend))
        receipt = {"stage": "receipt-" + backend}
        steps.append(receipt)
        try:
            verify_sources(work, report["before"])
            interface, artifacts[backend] = checked_build(directory, backend, inputs, report["tools"])
        except RECEIPT_ERRORS as exc:
            receipt.update(category="receipt", diagnostic=str(exc))
            raise ValueError(f"{receipt['stage']}: {exc}") from exc
        receipt.update(category="ok", diagnostic="")
        if backend == "llvm":
            # --run-crate uses the same authorized mlf-base Prelude and Guest
            # CPP as the native build. --link-crate prints *only* the term.
            run("interpreter", [compiler, "--run-crate", interface], stdin=stdin, expected=golden)
            xmlf = work / "linked.xmlf"
            xmlf.write_bytes(run("link", [compiler, "--link-crate", interface]))
            run("xmlf-check", [compiler, "--check", xmlf], expected=b"IO ()\n")
            run("xmlf-run", [compiler, "--run-xmlf", xmlf], stdin=stdin, expected=golden)
        binary = directory / "bin/probe"
        checked_file(binary, artifacts[backend]["published_sha256"])
        run("run-" + backend, [binary], stdin=stdin, expected=golden, native=True)
    return True


def isolate_result(row, package, name, withheld):
    """A single missing direct edge is the only admissible isolation failure."""
    if row["exit_code"] != 1:
        return
    lines = row["diagnostic"].splitlines()
    for dep in withheld:
        expected = (f"mlfpkg: {package}:{name}: import {dep} is not declared "
                    "in this target or a selected direct dependency")
        if lines == [expected]:
            row.update(category="parsed-isolated", withheld=dep)
            return


def validate_report(args, commands, work):
    if not args.report:
        return
    # Replace the checked entry, never a link. A report can be published
    # even on failed authentication, so reserve absent inputs as well.
    path = args.report
    require(not path.is_symlink(), "report would overwrite a symbolic link")
    require(not path.is_dir(), "report path is a directory")
    if path.exists():
        require(path.is_file() and path.stat().st_nlink == 1, "report would overwrite a shared or special file")
    producer = args.build_receipt.parent
    roots = [FIXTURES, ROOT / "libraries/mlf-base", ROOT / "runtime", producer, work]
    if args.tarball_dir is not None:
        roots.append(args.tarball_dir)
    for root in roots:
        tree = root.resolve()
        # samefile also catches case aliases of an existing parent on macOS.
        inside = path.is_relative_to(tree) or (tree.exists() and any(
            p.exists() and p.samefile(tree) for p in path.parents))
        require(not inside, f"report would overwrite an input: {root}")
    # A producer tool, archive or fixture may itself point outside its tree.
    tools = producer / "bin"
    protected = [args.build_receipt, producer / TRANSFER_RECEIPT,
                 tools / "emlf", tools / "mlfpkg", tools / "mlf-build-runner"]
    protected.extend(p for p in commands.values() if p)
    for root in (FIXTURES, ROOT / "libraries/mlf-base", ROOT / "runtime"):
        protected.extend(p for p in root.rglob("*") if p.is_symlink())
    if args.tarball_dir is not None:
        protected.extend(args.tarball_dir / (pin + ".tar.gz") for pin in PINS)
    for source in protected:
        if path == source.resolve() or (path.exists() and source.exists() and path.samefile(source)):
            raise ValueError(f"report would overwrite an input: {source}")
    # Authentication can fail before listing every checkout or SDK input.
    # Only a report from this gate may be replaced, including a partial run.
    if path.exists():
        message = f"report would overwrite an unrelated file: {path}"
        try:
            old = json.loads(path.read_bytes())
        except ValueError as exc:
            raise ValueError(message) from exc
        require(isinstance(old, dict) and old.get("mode") in ("probe", *MODES)
                and old.get("tarballs") == PINS, message)


def report_json(report, path):
    if not path:
        return
    path.parent.mkdir(parents=True, exist_ok=True)
    tmp = tempfile.NamedTemporaryFile("w", dir=path.parent, encoding="utf-8", delete=False)
    try:
        with tmp:
            json.dump(report, tmp, indent=2, sort_keys=True)
            tmp.write("\n")
        os.replace(tmp.name, path)
    finally:
        Path(tmp.name).unlink(missing_ok=True)


def probe(work, tools, specs, args, report):
    paths = module_paths(specs)
    graph = import_graph(work, paths)
    app = work / "app"
    app.mkdir()
    rows = report["modules"] = []
    for name, path in paths.items():
        selected = closure(graph, name)
        package = path.partition("-")[0]
        row = {"module": name, "path": path, "imports": graph[name], "closure": sorted(selected),
               "single": {}, "build": {}}
        rows.append(row)
        roots = overlay(work, specs, {name}, single=name)
        withheld = set(graph[name])
        if package == "mtl":
            withheld.discard(SIGNATURES)
        execute(row["single"], pkg_command(tools, work, roots[package], "llvm", plan=True),
                work, args.timeout, tools=tools, isolate=(package, name, withheld))
        if withheld and row["single"]["exit_code"] == 0:
            row["single"].update(category="unexpected-plan", diagnostic="plan accepted a withheld import")
        manifests = overlay(work, specs, selected)
        # Import for instances so a re-export-only module is a real root too.
        (app / "Main.emlf").write_text(
            f"module Main where\nimport {name} ()\nmain :: IO ()\nmain = pure ()\n")
        doc = tomllib.loads((FIXTURES / "mtl-full24-smoke/mlf.toml").read_text(encoding='utf-8'))
        if package == "transformers":
            del doc["dependencies"]["mtl"]
        doc["name"] = "hackage-probe"
        target = manifest(app, doc)
        inputs = build_inputs(target, manifests, selected, paths, report["before"])
        directory = work / "llvm"
        # Reuse content-addressed dependencies, never the last root's publication.
        for old in (directory / "bin/probe", directory / "build-report.json"):
            old.unlink(missing_ok=True)
        execute(row["build"], pkg_command(tools, work, target, "llvm"), work, args.timeout, tools=tools)
        if row["build"]["category"] == "ok":
            try:
                _, evidence = checked_build(directory, "llvm", inputs, report["tools"])
                row["build"]["artifacts"] = evidence
            except RECEIPT_ERRORS as exc:
                row["build"].update(category="receipt", diagnostic=str(exc))
        row["passed"] = (row["single"]["category"] in ("ok", "parsed-isolated")
                         and row["build"]["category"] == "ok")
        verify_sources(work, report["before"])
        report["counts"] = {phase: dict(Counter(r[phase]["category"] for r in rows))
                            for phase in ("single", "build")}
        report_json(report, args.report)
    return len(rows) == 48 and all(row["passed"] for row in rows)


def check(args, report, work, commands):
    specs = templates()
    receipt = args.build_receipt
    producer = authenticate_build(receipt, receipt.parent / "bin", ROOT)
    tools = report["tools"] = tool_inputs(commands, producer)
    report["receipt_sha256"] = sha(receipt)
    before = report["before"] = unpack(work, specs, args.tarball_dir)
    (work / "mlf-base").symlink_to(ROOT / "libraries/mlf-base", target_is_directory=True)
    try:
        driver = probe if args.mode == "probe" else smoke
        passed = driver(work, tools, specs, args, report)
    finally:
        verify_sources(work, before, report=report)
    report.update(complete=True, passed=passed)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--build-receipt", required=True, type=Path)
    parser.add_argument("--compiler", type=Path, help="require this exact receipt bin/emlf")
    parser.add_argument("--mlfpkg", type=Path, help="require this exact receipt bin/mlfpkg")
    inputs = parser.add_mutually_exclusive_group(required=True)
    inputs.add_argument("--tarball-dir", type=Path)
    inputs.add_argument("--fetch", action="store_true")
    parser.add_argument("--mode", choices=("probe", *MODES), default="probe")
    parser.add_argument("--report", type=Path)
    parser.add_argument("--timeout", type=int, default=900, help="seconds per process")
    args = parser.parse_args()
    if args.timeout <= 0:
        parser.error("--timeout must be positive")
    with tempfile.TemporaryDirectory(prefix="hackage-mtl-") as tmp:
        return run_gate(parser, args, Path(tmp).resolve())


def run_gate(parser, args, work):
    try:
        args.build_receipt = args.build_receipt.resolve()
        tools = args.build_receipt.parent / "bin"
        for flag, value, name in (("--compiler", args.compiler, "emlf"), ("--mlfpkg", args.mlfpkg, "mlfpkg")):
            if value is not None:
                require(value.resolve(strict=True) == (tools / name).resolve(strict=True),
                        f"{flag} must match the build receipt's bin/{name}")
        if args.tarball_dir is not None:
            args.tarball_dir = args.tarball_dir.resolve()
        if args.report:
            args.report = args.report.parent.resolve() / args.report.name
        commands = tool_commands(tools)
        validate_report(args, commands, work)
    except (OSError, ValueError, RuntimeError) as exc:
        parser.error(str(exc))
    report = {"mode": args.mode, "tarballs": PINS, "complete": False, "passed": False}
    try:
        check(args, report, work, commands)
    except (OSError, ValueError, RuntimeError, KeyError, TypeError, tarfile.TarError, subprocess.SubprocessError) as exc:
        report["error"] = str(exc)
        print(f"FAIL {args.mode}: {exc}", file=sys.stderr)
    finally:
        report_json(report, args.report)
        if not args.report:
            print(json.dumps(report, indent=2, sort_keys=True))
    return 0 if report["passed"] else 1


if __name__ == "__main__":
    sys.exit(main())
