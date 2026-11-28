"""End-to-end manifest discovery, diagnostics and worker-plan fixtures."""

import json
import subprocess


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
        (root / "mlf-package.json").write_text(json.dumps(data))

    def plan(binary):
        run = subprocess.run(
            [binary, "--manifest", work / "root/mlf-package.json", "--offline", "plan"],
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
