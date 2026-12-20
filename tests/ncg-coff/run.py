#!/usr/bin/env python3
"""Exercise standalone PE/COFF64 object emission under GHC and seed emlf --run."""

import argparse
import hashlib
import os
from pathlib import Path
import platform
try:
    import resource
except ImportError:
    resource = None
import shutil
import struct
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
OUTPUT_NAMES = (
    "normal.obj",
    "reloc65534.obj",
    "overflow_text.obj",
    "overflow_rdata.obj",
    "stress_syms.obj",
    "empty.obj",
)


def find_llvm_tool(name):
    for cand in (name, *(f"{name}-{v}" for v in range(23, 15, -1))):
        found = shutil.which(cand)
        if found:
            return found
    for prefix in ("/opt/homebrew/opt/llvm/bin", "/usr/local/opt/llvm/bin"):
        candidate = Path(prefix) / name
        if candidate.is_file():
            return str(candidate)
    for candidate in sorted(Path("/usr/lib").glob(f"llvm-*/bin/{name}"), reverse=True):
        if candidate.is_file():
            return str(candidate)
    raise SystemExit(f"missing required LLVM tool: {name}")


def parse_coff(data, *, parse_relocs=True):
    machine, nsects, timestamp, sym_off, nsyms, opt_hdr, chars = struct.unpack_from("<HHIIIHH", data, 0)
    assert machine == 0x8664 and nsects == 3 and opt_hdr == 0 and chars == 0
    sections = {}
    for i in range(nsects):
        p = 20 + i * 40
        raw_name, vsize, vaddr, raw_size, raw_off, rela_off, line_off, nrel, nline, flags = struct.unpack_from("<8sIIIIIIHHI", data, p)
        name = raw_name.rstrip(b"\0").decode("ascii")
        assert vsize == 0 and vaddr == 0 and line_off == 0 and nline == 0
        ovfl = bool(flags & 0x01000000)
        sentinel = None
        relocs = None
        if ovfl:
            assert nrel == 0xffff
            sentinel = struct.unpack_from("<IIH", data, rela_off)
            actual_relocs = sentinel[0] - 1
            reloc_base = rela_off + 10
        else:
            actual_relocs = nrel
            reloc_base = rela_off
        if parse_relocs and actual_relocs > 0:
            relocs = [
                struct.unpack_from("<IIH", data, reloc_base + j * 10)
                for j in range(actual_relocs)
            ]
        sections[name] = {
            "raw_size": raw_size,
            "raw_off": raw_off,
            "rela_off": rela_off,
            "nrel": nrel,
            "actual_relocs": actual_relocs,
            "flags": flags,
            "sentinel": sentinel,
            "relocs": relocs,
        }
    assert list(sections) == [".text", ".rdata", ".data"]
    str_off = sym_off + nsyms * 18 if nsyms else 0
    str_size = 0
    symbols = []
    if nsyms:
        str_size = struct.unpack_from("<I", data, str_off)[0]
        assert str_off + str_size == len(data)
        for i in range(nsyms):
            p = sym_off + i * 18
            raw_name, value, sec_num, sym_type, sclass, naux = struct.unpack_from("<8sIHhBB", data, p)
            zero, offset = struct.unpack_from("<II", raw_name, 0)
            if zero == 0:
                end = data.index(b"\0", str_off + offset)
                name = data[str_off + offset:end].decode("utf-8")
                is_long = True
                str_offset = offset
            else:
                name = raw_name.rstrip(b"\0").decode("utf-8")
                is_long = False
                str_offset = None
            assert naux == 0
            symbols.append({
                "name": name,
                "raw_name": raw_name,
                "is_long": is_long,
                "str_offset": str_offset,
                "value": value,
                "sec_num": sec_num,
                "sym_type": sym_type,
                "sclass": sclass,
            })
    else:
        assert sym_off == 0
    return {
        "timestamp": timestamp,
        "sym_off": sym_off,
        "nsyms": nsyms,
        "str_off": str_off,
        "str_size": str_size,
        "sections": sections,
        "symbols": symbols,
    }


def check_normal(data):
    parsed = parse_coff(data, parse_relocs=True)
    assert parsed["timestamp"] == 0, parsed["timestamp"]
    assert parsed["nsyms"] == 10, parsed["nsyms"]
    assert parsed["str_size"] == 54, parsed["str_size"]
    sections = parsed["sections"]
    assert sections[".text"]["raw_size"] == 37
    assert sections[".rdata"]["raw_size"] == 16
    assert sections[".data"]["raw_size"] == 19
    assert sections[".text"]["flags"] == 0x60500020
    assert sections[".rdata"]["flags"] == 0x40400040
    assert sections[".data"]["flags"] == 0xc0500040
    assert sections[".text"]["nrel"] == 6
    assert sections[".rdata"]["nrel"] == 1
    assert sections[".data"]["nrel"] == 1

    u8_name = "u8_\u03bb\u96ea"
    u9_name = "u9_\u03bb\u96eaa"
    u8_bytes = u8_name.encode("utf-8")
    assert len(u8_bytes) == 8 and len(u8_name) == 5
    assert len(u9_name.encode("utf-8")) == 9 and len(u9_name) == 6

    expected_symbols = [
        ("localFn", False, b"localFn\0", None, 0, 1, 0x20, 3),
        ("metaRef", False, b"metaRef\0", None, 27, 1, 0x20, 3),
        ("rwData", False, b"rwData\0\0", None, 0, 3, 0x00, 3),
        (u9_name, True, struct.pack("<II", 0, 4), 4, 35, 1, 0x20, 3),
        ("exact8ch", False, b"exact8ch", None, 25, 1, 0x20, 2),
        ("exportedLongFunctionName", True, struct.pack("<II", 0, 14), 14, 13, 1, 0x20, 2),
        ("roData", False, b"roData\0\0", None, 0, 2, 0x00, 2),
        (u8_name, False, u8_bytes, None, 36, 1, 0x20, 2),
        ("extSymLongName", True, struct.pack("<II", 0, 39), 39, 0, 0, 0x00, 2),
        ("extTail", False, b"extTail\0", None, 0, 0, 0x00, 2),
    ]
    assert len(parsed["symbols"]) == len(expected_symbols)
    for idx, (sym, exp) in enumerate(zip(parsed["symbols"], expected_symbols)):
        actual = (
            sym["name"], sym["is_long"], sym["raw_name"], sym["str_offset"],
            sym["value"], sym["sec_num"], sym["sym_type"], sym["sclass"],
        )
        assert actual == exp, (idx, actual, exp)
        assert not sym["name"].startswith("_"), sym

    # Exact (offset, type, symIdx) triples across all 3 sections.
    text_triples = [(va, ty, sym) for va, sym, ty in sections[".text"]["relocs"]]
    rdata_triples = [(va, ty, sym) for va, sym, ty in sections[".rdata"]["relocs"]]
    data_triples = [(va, ty, sym) for va, sym, ty in sections[".data"]["relocs"]]
    assert text_triples == [
        (3, 4, 6),
        (8, 4, 5),
        (16, 4, 8),
        (21, 4, 9),
        (27, 3, 6),
        (31, 11, 2),
    ], text_triples
    assert rdata_triples == [(0, 1, 5)], rdata_triples
    assert data_triples == [(0, 1, 0)], data_triples

    # Verify raw zero bytes in all 4 REL32 slots and exact signed inline addends.
    text_off = sections[".text"]["raw_off"]
    for slot in (0x03, 0x08, 0x10, 0x15):
        assert data[text_off + slot:text_off + slot + 4] == b"\x00\x00\x00\x00", hex(slot)
    assert struct.unpack_from("<i", data, text_off + 0x1b)[0] == 0x1234
    assert struct.unpack_from("<i", data, text_off + 0x1f)[0] == -8
    assert struct.unpack_from("<q", data, sections[".rdata"]["raw_off"])[0] == -16
    assert struct.unpack_from("<q", data, sections[".data"]["raw_off"])[0] == 8


def check_overflow(data, sec_name, expected_count, expected_type, expect_ovfl):
    parsed = parse_coff(data, parse_relocs=False)
    assert parsed["timestamp"] == 0
    sec = parsed["sections"][sec_name]
    ovfl_set = bool(sec["flags"] & 0x01000000)
    assert ovfl_set == expect_ovfl, (sec_name, sec, expect_ovfl)
    if expect_ovfl:
        assert sec["nrel"] == 0xffff
        assert sec["sentinel"] == (expected_count + 1, 0, 0)
        first_va, _, first_ty = struct.unpack_from("<IIH", data, sec["rela_off"] + 10)
        last_va, _, last_ty = struct.unpack_from("<IIH", data, sec["rela_off"] + expected_count * 10)
    else:
        assert sec["nrel"] == expected_count
        first_va, _, first_ty = struct.unpack_from("<IIH", data, sec["rela_off"])
        last_va, _, last_ty = struct.unpack_from("<IIH", data, sec["rela_off"] + (expected_count - 1) * 10)
    assert first_ty == expected_type and last_ty == expected_type
    assert first_va < last_va


def check_stress_syms(data):
    parsed = parse_coff(data, parse_relocs=True)
    assert parsed["timestamp"] == 0
    assert parsed["nsyms"] == 12001, parsed["nsyms"]
    assert parsed["str_size"] == 239517, parsed["str_size"]
    sections = parsed["sections"]
    assert sections[".text"]["raw_size"] == 51000
    assert sections[".rdata"]["raw_size"] == 4000
    assert sections[".data"]["raw_size"] == 4000
    assert sections[".text"]["flags"] == 0x60500020
    assert sections[".rdata"]["flags"] == 0x40400040
    assert sections[".data"]["flags"] == 0xc0400040
    assert sections[".text"]["nrel"] == 10000
    assert sections[".rdata"]["nrel"] == 500
    assert sections[".data"]["nrel"] == 0

    syms = parsed["symbols"]
    # Check ordering, storage classes, section assignments, and monotonic string offsets.
    prev_str = 4
    long_count = 0
    for i, sym in enumerate(syms):
        if i < 1000:
            assert sym["sclass"] == 3 and sym["sec_num"] in (1, 3), (i, sym)
        elif i <= 2000:
            assert sym["sclass"] == 2 and sym["sec_num"] in (1, 2), (i, sym)
        else:
            assert sym["sclass"] == 2 and sym["sec_num"] == 0 and sym["value"] == 0, (i, sym)
        if sym["is_long"]:
            assert sym["str_offset"] == prev_str, (i, sym, prev_str)
            prev_str += len(sym["name"].encode("utf-8")) + 1
            long_count += 1
        else:
            assert len(sym["name"].encode("utf-8")) <= 8, (i, sym)
    assert long_count == 11001, long_count
    assert prev_str == parsed["str_size"] == 239517, (prev_str, parsed["str_size"])

    assert syms[0]["name"] == "lf_0000" and not syms[0]["is_long"]
    assert syms[499]["name"] == "lf_0499" and not syms[499]["is_long"]
    assert syms[500]["name"] == "local_long_fn_0000" and syms[500]["str_offset"] == 4
    assert syms[999]["name"] == "local_long_fn_0499" and syms[999]["str_offset"] == 9485
    assert syms[1000]["name"] == "ef_0000" and not syms[1000]["is_long"]
    assert syms[1499]["name"] == "ef_0499" and not syms[1499]["is_long"]
    assert syms[1500]["name"] == "export_long_fn_0000" and syms[1500]["str_offset"] == 9504
    assert syms[1999]["name"] == "export_long_fn_0499" and syms[1999]["str_offset"] == 19484
    assert syms[2000]["name"] == "stressDriver" and syms[2000]["str_offset"] == 19504 and syms[2000]["value"] == 1000
    assert syms[2001]["name"] == "import_long_sym_00000" and syms[2001]["str_offset"] == 19517
    assert syms[12000]["name"] == "import_long_sym_09999" and syms[12000]["str_offset"] == 239495

    text_relocs = sections[".text"]["relocs"]
    assert text_relocs[0] == (1001, 2001, 4), text_relocs[0]
    assert text_relocs[-1] == (50996, 12000, 4), text_relocs[-1]
    text_off = sections[".text"]["raw_off"]
    assert data[text_off + 1001:text_off + 1005] == b"\x00\x00\x00\x00"
    assert data[text_off + 50996:text_off + 51000] == b"\x00\x00\x00\x00"

    rdata_relocs = sections[".rdata"]["relocs"]
    assert rdata_relocs[0] == (0, 11981, 1), rdata_relocs[0]
    assert rdata_relocs[-1] == (3992, 2001, 1), rdata_relocs[-1]
    rdata_off = sections[".rdata"]["raw_off"]
    assert struct.unpack_from("<q", data, rdata_off + 0)[0] == 249
    assert struct.unpack_from("<q", data, rdata_off + 3992)[0] == -250


def sha256_file(path):
    return hashlib.sha256(Path(path).read_bytes()).hexdigest()


def run(emlf, ghc, work):
    if not __debug__:
        raise SystemExit("run with Python assertions enabled")
    readobj = find_llvm_tool("llvm-readobj")
    objdump = find_llvm_tool("llvm-objdump")
    include = ["-i" + str(ROOT / "libraries" / pkg) for pkg in ("mlf-foundation", "mlf-llvm")]
    source = HERE / "Main.hs"
    build = work / "build"
    build.mkdir()
    host = build / ("host-coff.exe" if platform.system() == "Windows" else "host-coff")
    subprocess.run([ghc, "--make", "-j1", "-O0", "-v0", "-Werror=incomplete-patterns",
                    "-Werror=incomplete-uni-patterns", "-Wno-deprecations", "-Wno-star-is-type",
                    "-i" + str(ROOT / "host/ghc"), "-i" + str(HERE), *include,
                    "-outputdir", build, "-I" + str(ROOT / "runtime"), source,
                    ROOT / "host/ghc/cbits/host.c", ROOT / "runtime/mlf_process_supervisor.c",
                    "-o", host], cwd=build, check=True)
    seed = [emlf, "--no-prelude", "-i", ROOT / "libraries/mlf-foundation", "-i",
            ROOT / "libraries/mlf-llvm", "--run", source]
    ghc_ver = subprocess.run([ghc, "--version"], capture_output=True, text=True, encoding="utf-8", check=True).stdout.strip()
    emlf_id = subprocess.run([emlf, "--implementation-identity"], capture_output=True, text=True, encoding="utf-8", check=True).stdout.strip()
    print(f"platform={platform.platform()}")
    if resource is not None:
        soft_stack, hard_stack = resource.getrlimit(resource.RLIMIT_STACK)
        print(f"rlimit_stack_bytes=({soft_stack}, {hard_stack})")
    else:
        print("windows_pe_stack=default")
    print(f"ghc={ghc} ({ghc_ver})")
    print(f"host_coff={host} sha256={sha256_file(host)}")
    print(f"emlf={emlf} identity={emlf_id} sha256={sha256_file(emlf)}")

    outputs = []
    for label, cmd in [("ghc", [host]), ("seed", seed)]:
        d = work / label
        d.mkdir()
        env = dict(os.environ, PATH=str(work / "no-tools"))
        subprocess.run(cmd, cwd=d, env=env, check=True)
        outputs.append([((d / name).read_bytes()) for name in OUTPUT_NAMES])
    assert outputs[0] == outputs[1], "GHC and seed emlf disagree on COFF64 outputs"
    blobs = dict(zip(OUTPUT_NAMES, outputs[0]))
    check_normal(blobs["normal.obj"])
    check_overflow(blobs["reloc65534.obj"], ".rdata", 65534, 1, False)
    check_overflow(blobs["overflow_text.obj"], ".text", 65535, 4, True)
    check_overflow(blobs["overflow_rdata.obj"], ".rdata", 65536, 1, True)
    check_stress_syms(blobs["stress_syms.obj"])
    empty_parsed = parse_coff(blobs["empty.obj"], parse_relocs=False)
    assert empty_parsed["timestamp"] == 0 and empty_parsed["nsyms"] == 0

    # Independent verification via llvm-readobj and llvm-objdump.
    seed_dir = work / "seed"
    normal_ro = subprocess.run([readobj, "--file-header", "--sections", "--relocations", "--symbols", seed_dir / "normal.obj"],
                               capture_output=True, text=True, encoding="utf-8", check=True).stdout
    (work / "normal.readobj.txt").write_text(normal_ro, encoding="utf-8")
    for token in ("IMAGE_FILE_MACHINE_AMD64", "SymbolCount: 10", "IMAGE_REL_AMD64_ADDR64", "IMAGE_REL_AMD64_REL32",
                  "IMAGE_REL_AMD64_ADDR32NB", "IMAGE_REL_AMD64_SECREL", "exact8ch",
                  "exportedLongFunctionName", "extSymLongName", "u8_\u03bb\u96ea", "u9_\u03bb\u96eaa"):
        assert token in normal_ro, f"missing {token} in llvm-readobj output"

    normal_od = subprocess.run([objdump, "-dr", seed_dir / "normal.obj"],
                               capture_output=True, text=True, encoding="utf-8", check=True)
    assert normal_od.stderr == "", normal_od.stderr
    (work / "normal.objdump.txt").write_text(normal_od.stdout, encoding="utf-8")
    for token in ("leaq", "callq", "retq", "movq", "jmp", "nop"):
        assert token in normal_od.stdout, f"missing {token} in llvm-objdump output"

    for fname, expected_cnt, expected_ty, expect_ovfl in (
        ("reloc65534.obj", 65534, "IMAGE_REL_AMD64_ADDR64", False),
        ("overflow_text.obj", 65535, "IMAGE_REL_AMD64_REL32", True),
        ("overflow_rdata.obj", 65536, "IMAGE_REL_AMD64_ADDR64", True),
    ):
        ro = subprocess.run([readobj, "--file-header", "--sections", "--relocations", seed_dir / fname],
                            capture_output=True, text=True, encoding="utf-8", check=True).stdout
        actual_cnt = ro.count(f" {expected_ty} ")
        assert actual_cnt == expected_cnt, (fname, expected_cnt, actual_cnt)
        assert ("IMAGE_SCN_LNK_NRELOC_OVFL" in ro) == expect_ovfl, (fname, expect_ovfl)
        (work / (fname.removesuffix(".obj") + ".readobj.head.txt")).write_text("\n".join(ro.splitlines()[:80]) + "\n", encoding="utf-8")

    od_ovfl = subprocess.run([objdump, "-dr", seed_dir / "overflow_text.obj"],
                             capture_output=True, text=True, encoding="utf-8", check=True)
    assert od_ovfl.stderr == "", od_ovfl.stderr
    assert od_ovfl.stdout.count("IMAGE_REL_AMD64_REL32") == 65535
    (work / "overflow_text.objdump.head.txt").write_text("\n".join(od_ovfl.stdout.splitlines()[:40]) + "\n", encoding="utf-8")

    stress_ro = subprocess.run([readobj, "--file-header", "--sections", "--relocations", "--symbols", seed_dir / "stress_syms.obj"],
                               capture_output=True, text=True, encoding="utf-8", check=True).stdout
    assert "IMAGE_FILE_MACHINE_AMD64" in stress_ro and "SymbolCount: 12001" in stress_ro
    assert stress_ro.count(" IMAGE_REL_AMD64_REL32 ") == 10000
    assert stress_ro.count(" IMAGE_REL_AMD64_ADDR64 ") == 500
    assert "import_long_sym_00000" in stress_ro and "import_long_sym_09999" in stress_ro
    stress_lines = stress_ro.splitlines()
    (work / "stress_syms.readobj.excerpt.txt").write_text(
        "\n".join(stress_lines[:90]) + "\n...\n" + "\n".join(stress_lines[-50:]) + "\n",
        encoding="utf-8",
    )

    empty_ro = subprocess.run([readobj, "--file-header", "--sections", seed_dir / "empty.obj"],
                              capture_output=True, text=True, encoding="utf-8", check=True).stdout
    assert "IMAGE_FILE_MACHINE_AMD64" in empty_ro and "SymbolCount: 0" in empty_ro
    (work / "empty.readobj.txt").write_text(empty_ro, encoding="utf-8")

    print("Passed COFF64 emitter, exact-8/long & UTF-8 8/9-byte symbols, exact reloc triples/inline addends, 65534/65535/65536 overflow, 12001-symbol stress fixture, and llvm-readobj/objdump checks")
    for name in OUTPUT_NAMES:
        data = blobs[name]
        print(f"{name} {len(data)} {hashlib.sha256(data).hexdigest()}")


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
        with tempfile.TemporaryDirectory(prefix="ncg-coff-") as tmp:
            run(args.emlf.resolve(), args.ghc, Path(tmp))
