#!/usr/bin/env python3
"""Measure ByteArray IO loops compiled by the direct Darwin object backend."""
import argparse
import json
import os
from pathlib import Path
import re
import struct
import subprocess
import tempfile

SOURCE = Path(__file__).resolve().with_name("Main.hs")


def measure(directory, mode, size, expected, env):
    result = subprocess.run(["/usr/bin/time", "-lp", "./bytes", mode, str(size)], check=True,
                            cwd=directory, env=env, text=True, capture_output=True)
    output = directory / "result.bin"
    if output.read_bytes() != expected or result.stdout:
        raise RuntimeError(f"incorrect output for {mode}")
    output.unlink()

    def field(pattern):
        return int(re.search(pattern, result.stderr)[1])

    print(json.dumps(dict(mode=mode, size=size,
                          nursery_alloc_bytes=field(r"nursery_alloc_bytes=(\d+)"),
                          max_rss_bytes=field(r"(\d+)  maximum resident set size"),
                          instructions=field(r"(\d+)  instructions retired"),
                          cycles=field(r"(\d+)  cycles elapsed"))))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("emlf", type=Path)
    parser.add_argument("runtime", type=Path)
    parser.add_argument("--gmp", type=Path, default=Path("/opt/homebrew/opt/gmp/lib/libgmp.a"))
    parser.add_argument("--size", type=int, default=1048576)
    parser.add_argument("--repeat", type=int, default=1)
    args = parser.parse_args()
    if not 0 < args.size <= 67108864 or args.size % 8 or args.repeat < 1:
        parser.error("expected 8-byte groups up to 64 MiB and a positive repeat count")
    with tempfile.TemporaryDirectory() as folder:
        directory = Path(folder)
        env = dict(os.environ, PATH=str(directory / "no-tools"))
        subprocess.run([args.emlf.resolve(), "--no-prelude", "--emit-object", "--object",
                        "bytes.o", SOURCE], check=True, cwd=directory, env=env)
        subprocess.run(["/usr/bin/clang", "bytes.o", args.runtime.resolve(), args.gmp.resolve(),
                        "-Wl,-stack_size,0x10000000", "-o", "bytes"], check=True, cwd=directory)
        env["MLF_GC_STATS"] = "1"
        pairs = bytearray(args.size)
        for i in range(8, args.size + 1, 8):
            struct.pack_into("<II", pairs, i - 8, i, 0xffffffff ^ i)
        copied = bytes([173]) * args.size
        for _ in range(args.repeat):
            measure(directory, "pairs", args.size, pairs, env)
            measure(directory, "copy", args.size, copied, env)


if __name__ == "__main__":
    main()
