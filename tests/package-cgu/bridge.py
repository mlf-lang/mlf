"""Run the Darwin arm64 package CGU bridge against a matching host probe."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import platform
import re
import runpy
import shlex
import subprocess

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
NCG = runpy.run_path(str(HERE.parent / "ncg-cgu/run.py"))
stackmap = NCG["stackmap"]
require = NCG["require"]
digest = NCG["digest"]
CASES = {
    # Object order here is units, glue, helpers. The response puts helpers before glue.
    "prepared": ("N", ""),
    "cold": ("NNN", "17\n"),
    "warm": ("HHH", "17\n"),
    "add": ("HNNH", "23\n"),
    "edit": ("HNHH", "41\n"),
    "drop": ("HHH", "17\n"),
}


def output(*args):
    return subprocess.check_output(args, text=True).strip()


def tool(name):
    return Path(output("xcrun", "--find", name)).resolve(strict=True)


def verify_object(row, nm):
    state, file, sha, n, size, calls, addresses, public, imports, external = row
    obj = Path(file)
    require(state in ("hit", "new") and digest(obj) == sha, row)
    require(stackmap(obj, 3) == (int(n), int(size)), row)
    require((obj.parent / "manifest").stat().st_size > 0, row)
    symbols = {}
    for line in output(nm, "-P", obj).splitlines():
        if line.strip():
            name, kind, *_ = line.split()
            require(name.startswith("_"), (obj, name))
            symbols[name[1:]] = kind
    require(sorted(k for k, v in symbols.items() if v == "T") == public, row)
    require(sorted(k for k, v in symbols.items() if v == "U") == sorted(imports + external), row)
    require(all(symbols.get(x) == "t" for x in addresses), row)
    require(all(symbols.get(x) == "U" for x in calls), row)


def verify(directory, nm, runtime, log):
    groups = {label: [] for label in CASES}
    links = {}
    rejected = []
    checked = set()
    for line in log.splitlines():
        kind, label, *data = line.split("|")
        if kind == "reject":
            rejected.append(label)
        elif kind == "object":
            row = data[:5] + [s.split(",") if s else [] for s in data[5:]]
            if row[1] not in checked:
                require(row[0] == "new", row)
                verify_object(row, nm)
                checked.add(row[1])
            else:
                require(row[0] == "hit", row)
            groups[label].append(row)
        else:
            require(kind == "link" and label not in links, line)
            links[label] = data
    require(rejected == ["missing-port", "wrong-signature", "definitions", "entry",
                         "helper-roots", "init-order", "missing-helpers", "function-total"], rejected)
    require(list(links) == list(CASES), links)
    for label, (pattern, expected) in CASES.items():
        rows = groups[label]
        actual = "".join("H" if row[0] == "hit" else "N" for row in rows)
        require(actual == pattern, (label, actual))
        status, count, size = links[label]
        require(status == ("retained" if label == "warm" else "relinked"), (label, status))
        totals = (sum(int(row[3]) for row in rows), sum(int(row[4]) for row in rows))
        image = directory / (label + ".image")
        require(stackmap(image, 3, linked=True) == totals == (int(count), int(size)), label)
        paths = [row[1] for row in rows]
        rsp = shlex.split((directory / (label + ".rsp")).read_text())
        operands = paths if label == "prepared" else paths[:-2] + [paths[-1], paths[-2]]
        require(rsp == [*operands, str(runtime)], (label, rsp))
        require((directory / (label + ".out")).read_text() == expected, label)
        if label == "prepared":
            require(len(rows) == 1 and not rows[0][5], rows)
        else:
            helpers = rows[-1]
            roots = sorted({name for row in rows[:-1] for name in row[5]})
            require(helpers[7] == roots and not helpers[5] and not helpers[6], helpers)
            require(roots == ["mlf.force.deferred"], roots)
            require(all(r[6] == ["mlf.curry.step0.2"] for r in rows[:-2]), rows)
            stats = (directory / (label + ".err")).read_text()
            fields = {k: int(v) for k, v in re.findall(r"(\w+)=(\d+)", stats)}
            require(fields["active"] == 1 and fields["funcs"] == totals[0]
                    and fields["fallback_tails"] == 0 and fields["mlf_frames"] > 0
                    and fields["major_walks"] >= len(rows) - 2, stats)
        print("PASS", label, actual, status, totals, repr(expected), flush=True)
    # The hot and restored plans have identical receipts. An edit preserves
    # the first unit, the glue and the helpers, and changes real machine code.
    def records(case):
        return [r[1:] for r in groups[case]]
    require(records("cold") == records("warm") == records("drop"), "single-unit restoration")
    require(digest(directory / "cold.image") == digest(directory / "warm.image"), "retained program")
    before, after = records("add"), records("edit")
    require(before[0] == after[0] == records("cold")[0] and before[2:] == after[2:], "unaffected inputs")
    require(before[1][0] != after[1][0] and before[1][1] != after[1][1], "edited unit")
    require(before[-1] == records("cold")[-1], "unchanged helper set")
    print("PASS bridge", len(checked), "objects,", len(rejected), "negative controls")


def run(probe, directory):
    require((platform.system(), platform.machine()) == ("Darwin", "arm64"), "requires Darwin arm64")
    directory.mkdir()
    cc, nm = tool("clang"), tool("nm")
    sdk = output("xcrun", "--show-sdk-path")
    require(sdk.startswith("/"), "missing Darwin SDK path")
    sysroot = "-isysroot" + sdk
    runtime = directory / "runtime.o"
    cflags = shlex.split(output("pkg-config", "--cflags", "gmp"))
    libs = [sysroot, *shlex.split(output("pkg-config", "--libs", "gmp")), "-lm"]
    subprocess.run([cc, "-O2", "-std=c11", "-fno-omit-frame-pointer", sysroot, *cflags,
                    "-c", ROOT / "runtime/mlf_runtime.c", "-o", runtime], check=True)
    # The single process owns a fresh cache and uses one fixed SDK/toolchain.
    inputs = [str(cc), digest(cc), output(cc, "--version"), digest(tool("ld")),
              sdk, output("xcrun", "--show-sdk-version"),
              output("pkg-config", "--modversion", "gmp"), *libs]
    identity = json.dumps(inputs).encode()
    (directory / "driver.json").write_bytes(identity)
    args = [probe, directory, nm, digest(probe), cc, hashlib.sha256(identity).hexdigest(), runtime, *libs]
    env = dict(os.environ, MLF_GC_VERIFY="2", MLF_STACKMAP_STATS="1")
    log = directory / "events.log"
    with log.open("w") as stream:
        subprocess.run(args, cwd=directory, env=env, stdout=stream, check=True, timeout=900)
    verify(directory, nm, runtime, log.read_text())


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("probe", type=Path)
    parser.add_argument("directory", type=Path)
    args = parser.parse_args()
    run(args.probe.resolve(strict=True), args.directory.resolve())
