"""End-to-end manifest discovery, diagnostics and worker-plan fixtures."""

import json
import subprocess
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / 'tools/shared'))
import manifest_toml


def compare_managers(work, manager, reference=None):
    work.mkdir()

    def write(name, deps, modules):
        root = work / name
        root.mkdir(exist_ok=True)
        for mod, imports in modules.items():
            (root / (mod + ".emlf")).write_text(
                "module "
                + mod
                + " where\n"
                + "".join("import " + imp + "\n" for imp in imports)
                + "value"
                + mod
                + " = 1\n"
            )
        data = {
            "format": 1,
            "name": name,
            "version": "1.0.0",
            "dependencies": {k: {"path": "../" + k} for k in deps},
            "library": {"modules": {k: k + ".emlf" for k in modules}},
        }
        manifest_toml.write(root / "mlf.toml", data)

    def plan(binary):
        run = subprocess.run(
            [binary, "--manifest", work / "root/mlf.toml", "--offline", "plan"],
            capture_output=True,
            timeout=60,
        )
        return (run.returncode, run.stdout, run.stderr)

    def check(message=None):
        actual = plan(manager)
        code, out, err = actual
        if reference:
            old_code, old_out, old_err = plan(reference)
            if (code, err) != (old_code, old_err):
                raise ValueError("before/after package status or diagnostics differ: " + repr(actual))
            if code == 0:
                new, old = json.loads(out), json.loads(old_out)
                if "build_plan" not in old:
                    # The unified CLI adds an executable handoff to the original
                    # resolver response. Compare every historical field unchanged.
                    if new.pop("build_plan", {}).get("format") != "mlf-build-plan-v1" or new != old:
                        raise ValueError("before/after resolved package plans differ")
                elif out != old_out:
                    raise ValueError("before/after package plan output differs")
            elif out != old_out:
                raise ValueError("before/after failed plan output differs")
        if message:
            if code == 0 or message.encode() not in err:
                raise ValueError((code, out, err))
        else:
            if code != 0:
                raise ValueError(err)
            return json.loads(out)

    write("leaf", [], {"Leaf": []})
    write("left", ["leaf"], {"LeftArm": ["Leaf", "Leaf"]})
    write("right", ["leaf"], {"RightArm": ["Leaf"]})
    write("root", ["right", "left"], {"A": ["B", "RightArm"], "B": ["A", "LeftArm"]})
    good = check()
    rows = {row["crate"]: row["dependencies"] for row in good["crates"]}
    if rows != {
        "leaf/1.0.0/library": [],
        "left/1.0.0/library": ["leaf/1.0.0/library"],
        "right/1.0.0/library": ["leaf/1.0.0/library"],
        "root/1.0.0/library": ["left/1.0.0/library", "right/1.0.0/library"],
    }:
        raise ValueError("unexpected crate DAG: " + repr(rows))
    write("root", ["right", "left"], {"A": ["Leaf"]})
    check("root:A: import Leaf is not declared in this package or a direct dependency")
    write("root", ["right", "left"], {"Leaf": []})
    check("module is provided by multiple packages")
    write("root", ["left"], {"A": []})
    write("leaf", ["root"], {"Leaf": []})
    check("dependency cycle:")

    # Verify --help CLI contract: single --help and global-option + --help print
    # usage to stdout with exit 0; --help with extra arguments fails with usage on stderr.
    for help_args in (["--help"], ["--locked", "--help"]):
        res = subprocess.run([manager, *help_args], capture_output=True, timeout=60)
        if res.returncode != 0 or b"Usage: mlfpkg" not in res.stdout or res.stderr != b"":
            raise ValueError(f"unexpected {help_args} result: {(res.returncode, res.stdout, res.stderr)!r}")
        if reference:
            ref = subprocess.run([reference, *help_args], capture_output=True, timeout=60)
            if (res.returncode, res.stdout, res.stderr) != (ref.returncode, ref.stdout, ref.stderr):
                raise ValueError(f"before/after {help_args} output differs")
    bad_help = subprocess.run([manager, "--help", "extra"], capture_output=True, timeout=60)
    if bad_help.returncode == 0 or bad_help.stdout != b"" or b"Usage: mlfpkg" not in bad_help.stderr:
        raise ValueError(f"expected --help extra to fail with usage on stderr: {(bad_help.returncode, bad_help.stdout, bad_help.stderr)!r}")
    if reference:
        ref_bad = subprocess.run([reference, "--help", "extra"], capture_output=True, timeout=60)
        if (bad_help.returncode, bad_help.stdout, bad_help.stderr) != (ref_bad.returncode, ref_bad.stdout, ref_bad.stderr):
            raise ValueError("before/after --help extra behavior differs")
