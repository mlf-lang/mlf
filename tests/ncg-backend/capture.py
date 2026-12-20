#!/usr/bin/env python3
"""Record invocation metadata and delegate unchanged to tests/native/host_support.c."""
import json
import os
from pathlib import Path
import re
import shutil
import sys

args = sys.argv[1:]
if len(args) >= 6 and args[0] == "measure":
    path = Path(args[2])
    if re.fullmatch(r"case-\d+-(interpreter|llvm)\.stdin", path.name):
        # withScratch removes its directories when the fixture action
        # returns. Retain just the input of this invocation for replay.
        if path.name.endswith("-llvm.stdin"):
            source = path.with_name(path.name.split("-llvm")[0] + ".xmlf").read_bytes()
            root = path.parent.parent / "scratch"
            for temp in root.glob("test.????????"):
                if str(temp).encode() in source and temp.is_dir() and not temp.is_symlink():
                    shutil.copytree(temp, path.with_suffix(".scratch") / temp.name, symlinks=True)
        path.with_suffix(".invocation.json").write_text(json.dumps({
            "cwd": os.getcwd(), "args": args[6:], "timeout": int(args[1]),
            "fail_write": os.environ.get("MLF_TEST_FAIL_WRITE", ""),
        }) + "\n")
host = os.environ["MLF_NCG_REAL_HOST"]
os.execv(host, [host, *args])
