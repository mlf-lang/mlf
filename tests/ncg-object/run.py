#!/usr/bin/env python3
"""Exercise the same physical AArch64 generator under GHC and seed emlf --run."""

import argparse
import hashlib
import os
from pathlib import Path
import struct
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]


def inspect(data):
    def unpack(fmt, offset):
        return struct.unpack_from("<" + fmt, data, offset)

    magic, cpu, subtype, kind, count, size, flags, _ = unpack("8I", 0)
    assert (magic, cpu, subtype, kind, count, flags) == (0xFEEDFACF, 0x100000C, 0, 1, 4, 0x2000)
    pos = 32
    cmds = {}
    for _ in range(count):
        cmd, length = unpack("II", pos)
        cmds[cmd] = pos
        pos += length
    assert pos == 32 + size and set(cmds) == {0x19, 0x32, 2, 11}
    seg = cmds[0x19]
    sections = {}
    for i in range(unpack("I", seg + 64)[0]):
        name, segment, addr, n, start, align, reloc, nr = unpack("16s16sQQIIII", seg + 72 + 80 * i)
        name = name.rstrip(b"\0")
        assert segment.rstrip(b"\0") == (b"__TEXT" if i == 0 else b"__DATA")
        assert addr % (1 << align) == 0 and start + n <= len(data)
        sections[name] = (start, n, reloc, nr)
    assert list(sections) == [b"__text", b"__const", b"__data"]
    sym, total, strings, length = unpack("4I", cmds[2] + 8)
    assert strings + length == len(data)
    first, nlocal, exports, nexport, imports, nimport = unpack("6I", cmds[11] + 8)
    assert (first, nlocal, exports, nexport, imports, nimport) == (0, 1, 1, 6, 7, 2)
    names = []
    for i in range(total):
        key, kind, section, _, _ = unpack("IBBHQ", sym + 16 * i)
        name = data[strings + key:data.index(b"\0", strings + key)]
        names.append(name)
        assert kind == (14 if i < exports else 15 if i < imports else 1)
        assert (section == 0) == (i >= imports)
    assert names == [b"_privatePair", b"_callHost", b"_checkedBranch", b"_message",
                     b"_metadata", b"_readPrivate", b"_state", b"_externalDatum", b"_externalFunction"]

    def relocations(section):
        _, n, pos, nr = sections[section]
        result = []
        for i in range(nr):
            address, info = unpack("II", pos + i * 8)
            assert address < n
            result.append((address, info >> 24, names[info & 0xffffff]))
        return result

    assert relocations(b"__text") == [
        (64, 0x4c, b"_privatePair"), (60, 0x3d, b"_privatePair"),
        (48, 0x2d, b"_externalFunction"), (36, 0x6c, b"_externalDatum"),
        (32, 0x5d, b"_externalDatum"),
    ]
    assert relocations(b"__const") == [
        (16, 0x0e, b"_checkedBranch"), (8, 0x0e, b"_externalFunction"), (0, 0x0e, b"_privatePair"),
    ]
    assert relocations(b"__data") == [(16, 0x0e, b"_externalDatum")]
    assert unpack("Q", sections[b"__const"][0]) == (8,)
    assert unpack("6I", sections[b"__text"][0]) == (
        0xf1001c1f, 0x5400006b, 0xd1000800, 0xd65f03c0, 0x91002400, 0xd65f03c0,
    )


def inspect_masks(data):
    # Decode N:immr:imms independently. Require each expected value in the
    # generator's order, so a valid encoding for the wrong mask also fails.
    start = struct.unpack_from("<I", data, 104 + 48)[0]
    words = struct.unpack_from("<6637I", data, start)
    index = 0
    for width in (32, 64):
        seen = set()
        size = width
        while size > 1:
            for ones in range(size - 1, 0, -1):
                for rotation in range(size - 1, -1, -1):
                    w = words[index]
                    index += 1
                    assert w & 0xff8003ff == (0x92000000 if width == 64 else 0x12000000)
                    n, r, s = w >> 22 & 1, w >> 16 & 63, w >> 10 & 63
                    length = ((n << 6) | (~s & 63)).bit_length() - 1
                    assert 1 << length == size
                    assert (s & (size - 1)) + 1 == ones and (r & (size - 1)) == rotation
                    assert w not in seen
                    seen.add(w)
            size //= 2
        assert len(seen) == (5334 if width == 64 else 1302)
    assert words[index] == 0xd65f03c0


def run(emlf, ghc, work):
    if not __debug__:
        raise SystemExit("run with Python assertions enabled")
    include = ["-i" + str(ROOT / "libraries" / package) for package in ("mlf-foundation", "mlf-llvm")]
    source = HERE / "Main.hs"
    build = work / "build"
    build.mkdir()
    host = build / "host-generator"
    subprocess.run([ghc, "--make", "-j1", "-O0", "-v0", "-Werror=incomplete-patterns",
                    "-Werror=incomplete-uni-patterns", "-Wno-deprecations", "-Wno-star-is-type",
                    "-i" + str(ROOT / "host/ghc"),
                    "-i" + str(HERE), *include,
                    "-outputdir", build, "-I" + str(ROOT / "runtime"), source,
                    ROOT / "host/ghc/cbits/host.c", ROOT / "runtime/mlf_process_supervisor.c",
                    "-o", host], cwd=build, check=True)
    seed = [emlf, "--no-prelude", "-i", ROOT / "libraries/mlf-foundation", "-i",
            ROOT / "libraries/mlf-llvm", "--run", source]
    objects = []
    for label, command in [("ghc", [host]), ("seed", seed)]:
        directory = work / label
        directory.mkdir()
        # Keep assemblers, C compilers and the external bridge off the
        # generation PATH. Only the C harness needs the system linker.
        env = dict(os.environ, PATH=str(work / "no-tools"))
        subprocess.run(command, cwd=directory, env=env, check=True)
        assert not (directory / "rejected.o").exists()
        outputs = [directory / name for name in ("generated.o", "instructions.o", "masks.o")]
        assert {p for p in directory.rglob("*") if p.suffix in (".o", ".ll", ".bc", ".s")} == set(outputs)
        objects.append([p.read_bytes() for p in outputs])
    assert objects[0] == objects[1], "GHC and seed emlf disagree"
    inspect(objects[0][0])
    inspect_masks(objects[0][2])
    for name, obj in [("caller", "generated.o"), ("instructions", "instructions.o")]:
        exe = work / name
        subprocess.run(["/usr/bin/clang", "-Wall", "-Wextra", "-Werror", "-O2",
                        HERE / (name + ".c"), work / "seed" / obj, "-o", exe], check=True)
        subprocess.run([exe], check=True)
    print("Passed physical code, rejected inputs, Mach-O layout and C ABI")
    for data in objects[0]:
        print(len(data), hashlib.sha256(data).hexdigest())


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("emlf", type=Path)
    parser.add_argument("--ghc", default="ghc")
    parser.add_argument("--output", type=Path, help="preserve artifacts in this new directory")
    args = parser.parse_args()
    if args.output:
        args.output.mkdir(parents=True)
        run(args.emlf.resolve(), args.ghc, args.output.resolve())
    else:
        with tempfile.TemporaryDirectory(prefix="ncg-object-") as tmp:
            run(args.emlf.resolve(), args.ghc, Path(tmp))
