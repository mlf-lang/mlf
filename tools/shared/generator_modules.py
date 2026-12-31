"""Single-install GHC handoff from Generate.hs to the first GenerateNative.hs.

No external cache or pre-existing directory is an input. GHC --make still
checks dependency ABIs. Both independent rebuilds use fresh directories.
"""
import hashlib
import json
import os
from pathlib import Path
import platform
import runpy
import shutil
import subprocess
import tomllib


def require(condition, message):
    if not condition:
        raise ValueError("generator modules: " + message)


def digest(data):
    return hashlib.sha256(json.dumps(data, sort_keys=True, separators=(",", ":")).encode()).hexdigest()


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def identity(root, ghc, cc):
    """Use the normal builder's installed-package and actual binary closure."""
    driver = runpy.run_path(str(root / "tools/shared/build.py"))
    package_tool = ghc.with_name("ghc-pkg")
    if not package_tool.exists():
        package_tool = driver["executable"]("ghc-pkg")
    env = dict(os.environ, GHC_ENVIRONMENT="-", GHCRTS="", LC_ALL="C.UTF-8")

    def query(*args):
        return subprocess.check_output(args, cwd=root, env=env, text=True)

    dump = query(package_tool, "dump", "--global", "--no-user-package-db")
    info = query(ghc, "--info")
    libdir = Path(query(ghc, "--print-libdir").strip())
    # Keep configuration values local. In particular, do not serialize the
    # process environment in a CI artifact.
    names = ("PATH", "GHC_PACKAGE_PATH", "GHC_ENVIRONMENT", "GHCRTS", "LC_ALL",
             "GHC_CHARENC", "GHC_NO_UNICODE", "CPATH", "C_INCLUDE_PATH", "LIBRARY_PATH",
             "GCC_EXEC_PREFIX", "COMPILER_PATH", "LD_LIBRARY_PATH", "LD_PRELOAD")
    return digest({
        "root": str(root), "platform": [platform.system(), platform.machine()],
        "environment": {k: env.get(k) for k in names},
        "ghc": str(ghc), "cc": str(cc), "info": info, "settings": sha(libdir / "settings"),
        "tools": driver["toolchain_inputs"](ghc, libdir, info, cc),
        "package_tool": sha(package_tool), "database": sorted(dump.rstrip("\n").split("\n---\n")),
        "installed": driver["package_inputs"](dump, driver["PACKAGES"]),
    })


def inventory(job):
    """Enumerate a fresh compiler output, never a list of paths from a receipt."""
    root = job / "sources"
    base = job / "build/generate-prepared-libraries-objects"
    manifest = tomllib.loads((root / "shared-sources.toml").read_text(encoding='utf-8'))
    sources = {row["module"]: row["path"] for row in manifest["modules"]}
    for name in ("MLF.Primitive", "MLF.Host.IO", "MLF.Host.Base", "MLF.Host.Async"):
        sources[name] = "host/ghc/" + name.replace(".", "/") + ".hs"
    # A generated registry can change after Generate is linked. Do not
    # import a closure that included either one, even with identical mtimes.
    for name in ("Main", "MLF.PreparedLibraryData", "MLF.PreparedNativeData"):
        sources.pop(name, None)
    require(base.resolve(strict=True) == base, "unexpected object directory")
    pairs = {}
    for path in sorted(base.rglob("*")):
        require(not path.is_symlink(), "symbolic link in generator objects")
        if path.suffix not in (".hi", ".o") or (path.parent == base and path.stem == "Main"):
            continue
        name = ".".join(path.relative_to(base).with_suffix("").parts)
        require(name in sources and path.is_file(), "unknown or generated module: " + name)
        relative = Path(*name.split(".")).with_suffix(path.suffix)
        require(path == base / relative, "noncanonical module path")
        pairs.setdefault(name, {})[path.suffix] = sha(path)
    require(pairs and all(set(v) == {".hi", ".o"} for v in pairs.values()), "incomplete object pairs")
    for name, pair in pairs.items():
        source = root / sources[name]
        require(source.resolve(strict=True) == source and source.is_relative_to(root), "unexpected source")
        pair["source"] = sha(source)
    return pairs


def seed(job, first, destination, ghc, cc):
    """Only the current standard-library job may supply the first native build."""
    root = job / "sources"
    require(destination == job / "native/first/objects" and destination.resolve(strict=True) == destination
            and not any(destination.iterdir()), "not the empty first native directory")
    require(first["complete"] and first["immutable_inputs_verified_after"], "incomplete library build")
    seed = first["native_module_seed"]
    rows = first["commands"]
    argv = {row["label"]: row["argv"] for row in rows}
    # Compare the receipt to caller-selected tools before probing either executable.
    ghc, cc = ghc.resolve(strict=True), cc.resolve(strict=True)
    canonical = runpy.run_path(str(root / "tools/shared/verify_prepared_libraries.py"))
    expected = canonical["producer_commands"](root, job, tomllib.loads((root / "shared-sources.toml").read_text(encoding='utf-8')),
                                              str(ghc), str(cc), first["ghc_jobs"])
    require(len(rows) == len(expected) and argv == expected and all(r["exit_code"] == 0 for r in rows),
            "noncanonical producer")
    require(first["tools"] == {str(ghc): sha(ghc), str(cc): sha(cc)}, "compiler changed")
    pairs = inventory(job)
    require(seed == {"toolchain_sha256": identity(root, ghc, cc), "modules": pairs}, "inputs changed")
    for name, pair in pairs.items():
        for suffix in (".hi", ".o"):
            relative = Path(*name.split(".")).with_suffix(suffix)
            path = destination / relative
            path.parent.mkdir(parents=True, exist_ok=True)
            shutil.copyfile(job / "build/generate-prepared-libraries-objects" / relative, path)
            require(sha(path) == pair[suffix], "object changed while copying")
    return digest(seed)
