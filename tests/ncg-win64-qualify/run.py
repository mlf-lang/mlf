#!/usr/bin/env python3
"""Cross-emit, audit, and natively link/execute Windows x86_64 COFF64 NCG bundles.

Two modes:
  --emit-bundle DIR   Run on macOS/Linux (or Windows) to cross-emit Win64 COFF64
                      objects for all 22 official bundle entries (6 M2 suites +
                      fused emlf.obj / mlfpkg.obj), validate PE/COFF64 structure
                      (including zero REL32 inline addends), audit every .text
                      byte/instruction/relocation via llvm-objdump/readobj/nm,
                      and write bundle/manifest.json + bundle/manifest.sha256.
  --run-windows DIR   Run natively on Windows x86_64 MSYS2 UCRT64 (e.g. windows-2025)
                      to verify the locked 22-object bundle manifest, link with
                      clang + lld + gmp, check AMD64 PE32+ imports, execute all
                      22 objects across all 7 suites (including interpreter parity
                      and full direct-package), and write windows-results.json.
"""

import argparse
import hashlib
import json
import os
from pathlib import Path
import platform
import re
import shlex
import shutil
import struct
import subprocess
import sys
import tempfile
import threading

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
WIN64_TRIPLE = "x86_64-pc-windows-gnu"
BUNDLE_FORMAT = "mlf-win64-qualify-bundle-v1"
GHC_EMLF_IDENTITY = "MLF/shared-haskell-v1 GHC"
NATIVE_MLF_IDENTITY = "MLF/shared-haskell-v1 native-MLF"
DIRECT_PACKAGE_FULL_PASS = (
    "PASS standalone, split, cross-schedule reuse, object repair, mixed links and source-free admission"
)

# Exact 10 Win64 GNU triples accepted by Bootstrap/NCG/Target.hs:229-239.
VALID_WIN64_TRIPLES = frozenset({
    "x86_64-pc-windows-gnu",
    "x86_64-w64-windows-gnu",
    "x86_64-w64-mingw32",
    "x86_64-unknown-windows-gnu",
    "x86_64-windows-gnu",
    "amd64-pc-windows-gnu",
    "amd64-w64-windows-gnu",
    "amd64-w64-mingw32",
    "amd64-unknown-windows-gnu",
    "amd64-windows-gnu",
})

OFFICIAL_22_OBJECTS = (
    "ncg-machine/generated.o",
    "ncg-runtime/runtime.o",
    "ncg-curry/workers.o",
    "ncg-entry/fused.o",
    "ncg-entry/provider.o",
    "ncg-entry/consumer.o",
    "ncg-entry/root.o",
    "ncg-effects/Main.o",
    "ncg-effects/Ordered.o",
    "ncg-effects/State.o",
    "ncg-effects/Repeat.o",
    "ncg-effects/Workers.o",
    "ncg-effects/Parts.o",
    "ncg-effects/StaticResults.o",
    "ncg-constants/Main.o",
    "ncg-constants/Wide.o",
    "ncg-constants/Lambda.o",
    "ncg-constants/Primitive.o",
    "ncg-constants/Delayed.o",
    "ncg-constants/Projection.o",
    "compiler/emlf.obj",
    "compiler/mlfpkg.obj",
)

OFFICIAL_7_SUITES = (
    "ncg-machine",
    "ncg-runtime",
    "ncg-curry",
    "ncg-entry",
    "ncg-effects",
    "ncg-constants",
    "compiler+direct-package",
)

# Exact x86-64-v2 mnemonic whitelist matching Bootstrap/NCG/X86_64/Encode.hs.
ALLOWED_V2_MNEMONICS = frozenset({
    "nop", "ud2", "ret", "push", "pop", "call", "jmp",
    "jo", "jno", "jb", "jae", "je", "jne", "jbe", "ja",
    "js", "jns", "jp", "jnp", "jl", "jge", "jle", "jg",
    "lea", "mov", "movabs", "movzx", "movsx", "movsxd",
    "add", "sub", "and", "or", "xor", "cmp", "test",
    "imul", "neg", "not", "cqo", "cdq", "idiv", "div",
    "shl", "shr", "sar",
    "seto", "setno", "setb", "setae", "sete", "setne", "setbe", "seta",
    "sets", "setns", "setp", "setnp", "setl", "setge", "setle", "setg",
    "cmovo", "cmovno", "cmovb", "cmovae", "cmove", "cmovne", "cmovbe", "cmova",
    "cmovs", "cmovns", "cmovp", "cmovnp", "cmovl", "cmovge", "cmovle", "cmovg",
    "bsr", "bsf", "popcnt", "bswap",
    "movsd", "addsd", "subsd", "mulsd", "divsd", "sqrtsd", "ucomisd", "xorpd",
    "cvtsi2sd", "cvttsd2si", "movq", "movd",
})

NONVOL_XMM_RE = re.compile(r"\bxmm(6|7|8|9|1[0-5])\b")
FILE_HDR_RE = re.compile(r"^.+:\tfile format coff-x86-64$")
SECT_HDR_RE = re.compile(r"^Disassembly of section (\S+):$")
FUNC_HDR_RE = re.compile(r"^([0-9a-f]+) <[^>]+>:$")
RELOC_RE = re.compile(r"^\s+([0-9a-f]+):\s+(IMAGE_REL_AMD64_\S+)\s+(.+)$")
INSN_RE = re.compile(r"^\s+([0-9a-f]+):\s+((?:[0-9a-f]{2}\s+)+)(\S+)(?:\s+(.*))?$")
HEX40_RE = re.compile(r"^[0-9a-f]{40}$")
HEX64_RE = re.compile(r"^[0-9a-f]{64}$")

COFF_RELOC_WIDTHS = {
    0: 0, 1: 8, 2: 4, 3: 4, 4: 4, 5: 4, 6: 4, 7: 4, 8: 4, 9: 4,
    10: 2, 11: 4, 12: 1, 13: 4, 14: 4, 15: 0, 16: 4,
}

# Shared test tables matching tests/ncg-effects/run.py and tests/ncg-runtime/run.py.
ORDERED_CASES = (
    (0, b"42\n", b""),
    (1, b"", b"Runtime: late-demand\n"),
    (2, b"", b"Runtime: first-demand\n"),
    (3, b"7\n", b""),
    (17, b"21\n", b""),
    (100, b"100\n", b""),
    (101, b"", b"Runtime: right-test\n"),
    (102, b"", b"Runtime: left-test\n"),
    (103, b"104\n", b""),
    (200, b"1\n", b""),
    (201, b"", b"Runtime: first-field\n"),
    (202, b"", b"Runtime: second-field\n"),
    (203, b"210\n", b""),
    (300, b"1\n", b""),
    (301, b"", b"Runtime: first-seq\n"),
    (302, b"", b"Runtime: second-seq\n"),
    (303, b"312\n", b""),
    (304, b"", b"Runtime: unrelated-seq\n"),
)

RUNTIME_ERROR_CASES = (
    "st-null-first", "st-null-second", "st-null-third", "st-index",
    "force-null", "force-hole", "force-busy",
    "cyclic-update", "partial", "uninitialized", "wrong-type", "bounds", "null-first", "null-second",
    "null-tail", "int-type", "quot-zero", "rem-zero", "quot-overflow", "negative-shift",
    "shared-div-zero", "shared-shift-negative", "null-thunk-code", "null-closure-code",
    "shared-partial", "shared-uninitialized", "shared-index",
    "branch-type", "text-negative", "text-upper", "text-big", "text-index-type", "text-type",
    "text-empty", "text-invalid", "bad-utf8", "bad-unicode",
)


def require(cond, msg):
    if not cond:
        raise AssertionError(msg)


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as fh:
        while chunk := fh.read(1 << 20):
            h.update(chunk)
    return h.hexdigest()


def git_head_commit() -> str:
    res = subprocess.run(
        ["git", "-C", str(ROOT), "rev-parse", "HEAD"],
        capture_output=True, text=True, encoding="utf-8", timeout=30, check=True,
    )
    sha = res.stdout.strip()
    require(bool(HEX40_RE.match(sha)), f"unexpected git HEAD SHA: {sha!r}")
    return sha


def paths_overlap(a: Path, b: Path) -> bool:
    return a == b or a in b.parents or b in a.parents


def prepare_fresh_dir(raw_path: Path, label: str, *, forbid_paths: tuple[Path, ...] = ()) -> Path:
    """Create or accept an empty output directory; NEVER recursively delete an existing user path."""
    path = raw_path.resolve()
    require(path != path.parent, f"{label} cannot be filesystem root: {path}")
    for forbidden in forbid_paths:
        f_res = forbidden.resolve()
        if paths_overlap(path, f_res):
            raise SystemExit(f"refusing {label} {path}: overlaps protected path {f_res}")
    if path.exists():
        if path.is_symlink() or not path.is_dir():
            raise SystemExit(f"refusing {label} {path}: exists and is not an empty directory")
        if any(path.iterdir()):
            raise SystemExit(f"refusing {label} {path}: directory already exists and is not empty")
        return path
    path.mkdir(parents=True, exist_ok=False)
    return path


def find_llvm_tool(name: str, override: str | None = None) -> str:
    if override:
        return override
    for cand in (name, *(f"{name}-{v}" for v in range(23, 15, -1))):
        found = shutil.which(cand)
        if found:
            return found
    for prefix in ("/opt/homebrew/opt/llvm/bin", "/usr/local/opt/llvm/bin"):
        p = Path(prefix) / name
        if p.is_file():
            return str(p)
    for p in sorted(Path("/usr/lib").glob(f"llvm-*/bin/{name}"), reverse=True):
        if p.is_file():
            return str(p)
    raise SystemExit(f"missing required LLVM tool: {name}")


def parse_coff64_symbols(data: bytes) -> list[tuple[str, int, int]]:
    """Return [(name, section_number, storage_class)] for every non-aux COFF64 symbol."""
    _machine, _nsects, _ts, sym_off, nsyms, _opt, _chars = struct.unpack_from("<HHIIIHH", data, 0)
    if nsyms == 0:
        return []
    str_off = sym_off + nsyms * 18
    str_size = struct.unpack_from("<I", data, str_off)[0]
    str_end = str_off + str_size
    out = []
    idx = 0
    while idx < nsyms:
        p = sym_off + idx * 18
        zero, name_off = struct.unpack_from("<II", data, p)
        sec_num = struct.unpack_from("<H", data, p + 12)[0]
        storage_class = data[p + 16]
        naux = data[p + 17]
        if zero == 0:
            nul = data.find(b"\0", str_off + name_off, str_end)
            require(nul != -1, f"unterminated COFF64 symbol string at {name_off}")
            sym_name = data[str_off + name_off : nul].decode("utf-8")
        else:
            sym_name = data[p : p + 8].rstrip(b"\0").decode("utf-8")
        out.append((sym_name, sec_num, storage_class))
        idx += 1 + naux
    return out


def check_fixture_symbols(rel: str, data: bytes) -> None:
    """Verify fixture-specific symbol and pool invariants directly on the COFF64 object."""
    syms = parse_coff64_symbols(data)
    defined_names = [name for name, sec, _cls in syms if 1 <= sec < 65534]
    if rel == "ncg-effects/State.o":
        require(b"mlf.st.worker." in data, f"{rel}: missing ST worker for nested bind")
    elif rel == "ncg-effects/Repeat.o":
        for sym in (b"mlf_native_io\0", b"mlf_native_io_value\0"):
            require(sym in data, f"{rel}: missing direct IO symbol {sym!r}")
    elif rel == "ncg-effects/Workers.o":
        require(b"mlf.io.worker." in data, f"{rel}: missing direct IO worker for recursive action")
    elif rel in ("ncg-effects/Parts.o", "ncg-effects/StaticResults.o"):
        min_parts = 3 if rel.endswith("Parts.o") else 1
        parts = [(n, sec, cls) for n, sec, cls in syms if n.startswith("mlf.parts.") and sec != 0]
        non_local = [(n, sec, cls) for n, sec, cls in parts if cls != 3 or sec != 1]
        require(not non_local, f"{rel}: mlf.parts.* must be local .text (storage_class=3, sec=1), got {non_local}")
        unique = {n for n, _, _ in parts}
        require(len(unique) >= min_parts, f"{rel}: expected >= {min_parts} unique local mlf.parts.*, got {sorted(unique)}")
    elif rel == "ncg-constants/Main.o":
        count = sum(1 for n in defined_names if "mlf.ctor.const." in n)
        require(32 <= count < 64, f"{rel}: unexpected constant pool size {count}")
    elif rel == "ncg-constants/Wide.o":
        require(any(re.search(r"mlf\.worker\.\d+\.partial", n) for n in defined_names),
                f"{rel}: missing final partial worker")
    elif rel == "ncg-constants/Lambda.o":
        for arity in (2, 3, 4):
            target = f"mlf.lambda.multi.{arity}.desc"
            cnt = sum(1 for n in defined_names if target in n)
            require(cnt == 1, f"{rel}: missing or duplicated descriptor {target}: {cnt}")
        require(any(re.search(r"mlf\.lambda\.\d+\.start", n) for n in defined_names),
                f"{rel}: missing captured lambda entry")
    elif rel == "ncg-constants/Primitive.o":
        codes = sorted(int(m.group(1)) for n in defined_names for m in [re.search(r"mlf\.primitive\.const\.(\d+)", n)] if m)
        ctor_cnt = sum(1 for n in defined_names if "mlf.ctor.const." in n)
        require(codes == [8, 9, 48] and ctor_cnt >= 2,
                f"{rel}: unexpected primitive dictionaries codes={codes} ctors={ctor_cnt}")
    elif rel == "ncg-constants/Projection.o":
        for off in (0, 16):
            target = f"mlf.project.{off}"
            cnt = sum(1 for n in defined_names if n == target)
            require(cnt == 1, f"{rel}: missing or duplicated field projection {target}: {cnt}")


def validate_coff64_structure(name: str, data: bytes, *, strict_ncg: bool = True) -> dict:
    """Mirror Bootstrap.NCG.COFF.validateCOFF64 in Python and verify NCG REL32 zero addends."""
    size = len(data)
    require(size >= 20, f"{name}: truncated COFF64 header ({size}B)")
    machine, nsects, timestamp, sym_off, nsyms, opt_hdr, chars = struct.unpack_from("<HHIIIHH", data, 0)
    require(machine == 0x8664, f"{name}: expected machine 0x8664, got {hex(machine)}")
    require(0 < nsects <= 65279 and opt_hdr == 0, f"{name}: bad COFF64 header ({nsects}, {opt_hdr})")
    require(timestamp == 0 and chars == 0, f"{name}: non-deterministic timestamp/chars ({timestamp}, {chars})")
    header_end = 20 + nsects * 40
    require(header_end <= size, f"{name}: section headers truncated")

    ranges = []
    if nsyms == 0:
        require(sym_off == 0, f"{name}: zero symbols with non-zero sym_off {sym_off}")
        str_off = 0
        str_size = 0
        str_end = 0
    else:
        require(header_end <= sym_off <= size and nsyms <= (size - sym_off) // 18, f"{name}: symtab OOB")
        str_off = sym_off + nsyms * 18
        require(str_off <= size - 4, f"{name}: string table truncated")
        str_size = struct.unpack_from("<I", data, str_off)[0]
        require(4 <= str_size <= size - str_off, f"{name}: invalid string table size {str_size}")
        str_end = str_off + str_size
        ranges.append((sym_off, str_end, "symtab+strtab"))

    sections = {}
    reloc_tasks = []
    for i in range(nsects):
        p = 20 + i * 40
        raw_name = data[p : p + 8]
        if raw_name[0:1] == b"/":
            digits = raw_name[1:].split(b"\0", 1)[0]
            require(digits.isdigit() and nsyms > 0, f"{name}: invalid section long name {raw_name!r}")
            off = int(digits.decode("ascii"))
            nul = data.find(b"\0", str_off + off, str_end) if 4 <= off < str_size else -1
            require(nul != -1, f"{name}: section long name OOB {off}")
            sec_name = data[str_off + off : nul].decode("utf-8")
        else:
            sec_name = raw_name.rstrip(b"\0").decode("ascii")
        vsize, vaddr, raw_size, raw_off, rela_off, line_off, nrel, nline, sflags = struct.unpack_from("<IIIIIIHHI", data, p + 8)
        require(vsize == 0 and vaddr == 0 and line_off == 0 and nline == 0, f"{name}/{sec_name}: non-zero vaddr/line")
        is_code = bool(sflags & 0x20)
        is_init = bool(sflags & 0x40)
        is_uninit = bool(sflags & 0x80)
        ovfl = bool(sflags & 0x01000000)
        require(not ((is_code or is_init) and is_uninit), f"{name}/{sec_name}: conflicting flags")
        if raw_size > 0 and not (is_uninit and raw_off == 0):
            require(header_end <= raw_off and raw_size <= size - raw_off, f"{name}/{sec_name}: raw OOB")
            ranges.append((raw_off, raw_off + raw_size, f"{sec_name}.raw"))
        if ovfl:
            require(nrel == 0xFFFF and header_end <= rela_off <= size - 10, f"{name}/{sec_name}: bad overflow header")
            s_cnt, s_sym, s_ty = struct.unpack_from("<IIH", data, rela_off)
            require(s_cnt > 65535 and s_sym == 0 and s_ty == 0 and s_cnt <= (size - rela_off) // 10,
                    f"{name}/{sec_name}: bad overflow sentinel {(s_cnt, s_sym, s_ty)}")
            ranges.append((rela_off, rela_off + s_cnt * 10, f"{sec_name}.relocs"))
            actual_relocs = s_cnt - 1
            reloc_tasks.append((sec_name, raw_off, raw_size, rela_off + 10, actual_relocs))
        elif nrel > 0:
            require(header_end <= rela_off and nrel <= (size - rela_off) // 10, f"{name}/{sec_name}: relocs OOB")
            ranges.append((rela_off, rela_off + nrel * 10, f"{sec_name}.relocs"))
            actual_relocs = nrel
            reloc_tasks.append((sec_name, raw_off, raw_size, rela_off, actual_relocs))
        else:
            require(rela_off == 0, f"{name}/{sec_name}: non-zero rela_off on 0 relocs")
            actual_relocs = 0
        sections[sec_name] = {
            "raw_size": raw_size,
            "relocs": actual_relocs,
            "overflow": ovfl,
            "reloc_types": {},
        }

    # Single O(R log R) non-overlap sweep BEFORE content scans.
    ranges.sort(key=lambda r: r[0])
    prev_end = header_end
    for start, end, label in ranges:
        require(prev_end <= start < end <= size, f"{name}: overlapping range {label} ({start}, {end}) vs {prev_end}")
        prev_end = end

    # Validate symbols & auxiliary slots using O(1)-slice data.find.
    aux_slots = set()
    idx = 0
    while idx < nsyms:
        p = sym_off + idx * 18
        zero, name_off = struct.unpack_from("<II", data, p)
        sec_num = struct.unpack_from("<H", data, p + 12)[0]
        naux = data[p + 17]
        require(sec_num <= nsects or sec_num in (65534, 65535), f"{name}: bad sym {idx} sec_num {sec_num}")
        require(idx + 1 + naux <= nsyms, f"{name}: sym {idx} aux overflow")
        if zero == 0:
            require(4 <= name_off < str_size and data.find(b"\0", str_off + name_off, str_end) != -1,
                    f"{name}: sym {idx} long name OOB {name_off}")
        for a in range(idx + 1, idx + 1 + naux):
            aux_slots.add(a)
        idx += 1 + naux

    # Validate every relocation entry (including field width <= rawSize - rVa and zero REL32 inline addend).
    total_relocs = 0
    rel32_zero_checked = 0
    for sec_name, raw_off, raw_size, base, count in reloc_tasks:
        require(raw_size > 0, f"{name}/{sec_name}: relocs on empty section")
        type_counts: dict[str, int] = {}
        for j in range(count):
            r_va, r_sym, r_ty = struct.unpack_from("<IIH", data, base + j * 10)
            require(r_ty in COFF_RELOC_WIDTHS, f"{name}/{sec_name}: unsupported reloc type {r_ty}")
            require(0 <= r_sym < nsyms and r_sym not in aux_slots, f"{name}/{sec_name}: bad reloc sym {r_sym}")
            w = COFF_RELOC_WIDTHS[r_ty]
            if w == 0:
                require(0 <= r_va <= raw_size, f"{name}/{sec_name}: zero-width reloc OOB {r_va}")
            else:
                require(0 <= r_va < raw_size and w <= raw_size - r_va,
                        f"{name}/{sec_name}: reloc field OOB va={r_va} width={w} raw={raw_size}")
            if strict_ncg:
                require(r_ty in (1, 4), f"{name}/{sec_name}: unexpected NCG COFF reloc type {r_ty}")
                if r_ty == 4:
                    inline = data[raw_off + r_va : raw_off + r_va + 4]
                    require(inline == b"\x00\x00\x00\x00",
                            f"{name}/{sec_name}: non-zero inline REL32 addend {inline.hex()} at va={r_va:#x}")
                    rel32_zero_checked += 1
            key = str(r_ty)
            type_counts[key] = type_counts.get(key, 0) + 1
        sections[sec_name]["reloc_types"] = type_counts
        total_relocs += count

    return {
        "bytes": size,
        "symbols": nsyms,
        "string_table_bytes": str_size,
        "total_relocs": total_relocs,
        "rel32_zero_checked": rel32_zero_checked,
        "sections": sections,
    }


def inspect_pe_imports(exe_path: Path) -> list[str]:
    """Mirror tools/release/windows-common.ps1:Get-PeImports: verify AMD64 PE32+ and forbid MSYS/Cygwin."""
    data = exe_path.read_bytes()
    require(len(data) > 128 and data[0:2] == b"MZ", f"Not a PE executable: {exe_path}")
    pe = struct.unpack_from("<I", data, 60)[0]
    require(pe + 24 <= len(data) and struct.unpack_from("<I", data, pe)[0] == 0x4550,
            f"Invalid PE signature: {exe_path}")
    machine, nsects = struct.unpack_from("<HH", data, pe + 4)
    require(machine == 0x8664, f"Expected Windows x64 PE (0x8664), got {hex(machine)}: {exe_path}")
    opt_size = struct.unpack_from("<H", data, pe + 20)[0]
    opt = pe + 24
    require(opt + 128 <= len(data) and struct.unpack_from("<H", data, opt)[0] == 0x20B,
            f"Expected PE32+ (0x20b): {exe_path}")
    import_rva = struct.unpack_from("<I", data, opt + 120)[0]
    sections = []
    for i in range(nsects):
        off = opt + opt_size + i * 40
        vsize, rva, raw_size, raw_off = struct.unpack_from("<IIII", data, off + 8)
        sections.append((rva, max(vsize, raw_size), raw_off))

    def convert_rva(rva: int) -> int:
        for sec_rva, sec_span, sec_raw in sections:
            if sec_rva <= rva < sec_rva + sec_span:
                return (rva - sec_rva) + sec_raw
        raise AssertionError(f"Unmapped PE RVA {hex(rva)} in {exe_path}")

    imports = []
    if import_rva:
        off = convert_rva(import_rva)
        while True:
            name_rva = struct.unpack_from("<I", data, off + 12)[0]
            if name_rva == 0:
                break
            name_off = convert_rva(name_rva)
            end = data.find(b"\0", name_off)
            require(end != -1, f"Unterminated PE import DLL name in {exe_path}")
            imports.append(data[name_off:end].decode("ascii"))
            off += 20
    forbidden = [dll for dll in imports if re.match(r"^(msys-|cygwin)", dll, re.IGNORECASE)]
    require(not forbidden, f"POSIX runtime DLL imported by {exe_path}: {forbidden}")
    return imports


def audit_coff64(
    rel: str,
    obj: Path,
    objdump: str,
    readobj: str,
    llvm_nm: str,
    *,
    expect_chkstk: bool = False,
    expect_local_parts: int = 0,
    save_disasm: Path | None = None,
) -> dict:
    data = obj.read_bytes()
    struct_stats = validate_coff64_structure(rel, data, strict_ncg=True)
    check_fixture_symbols(rel, data)

    ro = subprocess.run(
        [readobj, "--file-header", "--sections", str(obj)],
        capture_output=True, text=True, encoding="utf-8", timeout=120, check=True,
    ).stdout
    require("IMAGE_FILE_MACHINE_AMD64" in ro, f"{rel}: llvm-readobj missing AMD64")

    nm_out = subprocess.run(
        [llvm_nm, "-P", str(obj)],
        capture_output=True, text=True, encoding="utf-8", timeout=120, check=True,
    ).stdout
    parts_local = set()
    for line in nm_out.splitlines():
        cols = line.split()
        if len(cols) < 2:
            continue
        sym, kind = cols[0], cols[1]
        require(sym != "$x" and not sym.startswith("$x."), f"{rel}: forbidden $x mapping symbol {sym}")
        require(not sym.startswith("_mlf"), f"{rel}: unexpected Darwin underscore prefix on {sym}")
        if sym.startswith("mlf.parts.") and kind != "U":
            require(kind == "t", f"{rel}: mlf.parts symbol {sym} must be local (t), got {kind}")
            parts_local.add(sym)
    if expect_local_parts:
        require(len(parts_local) >= expect_local_parts,
                f"{rel}: expected >= {expect_local_parts} local mlf.parts.*, got {sorted(parts_local)}")

    # Stream llvm-objdump -dr -z line-by-line: require 100% contiguous .text byte coverage and zero unknown lines.
    # Send stderr to a temp file (avoids pipe deadlock) and enforce an independent watchdog timer so even silent hangs time out.
    saw_file_hdr = False
    saw_text_section = False
    in_text = False
    expected_addr = 0
    func_count = 0
    insn_count = 0
    rel32_count = 0
    addr64_count = 0
    chkstk_calls = 0
    timed_out = False
    with tempfile.TemporaryFile(mode="w+t", encoding="utf-8") as stderr_fh:
        proc = subprocess.Popen(
            [objdump, "-dr", "-z", "--x86-asm-syntax=intel", str(obj)],
            stdout=subprocess.PIPE, stderr=stderr_fh, text=True, encoding="utf-8",
        )

        def kill_on_timeout() -> None:
            nonlocal timed_out
            timed_out = True
            try:
                proc.kill()
            except OSError:
                pass

        timer = threading.Timer(300.0, kill_on_timeout)
        timer.daemon = True
        timer.start()
        disasm_fh = save_disasm.open("w", encoding="utf-8") if save_disasm else None
        rc = -1
        try:
            assert proc.stdout is not None
            for line in proc.stdout:
                if disasm_fh:
                    disasm_fh.write(line)
                s = line.rstrip("\r\n")
                if not s:
                    continue
                if FILE_HDR_RE.match(s):
                    saw_file_hdr = True
                    continue
                m_sec = SECT_HDR_RE.match(s)
                if m_sec:
                    sec_name = m_sec.group(1)
                    if sec_name == ".text":
                        require(not saw_text_section, f"{rel}: duplicate .text disassembly")
                        saw_text_section = True
                        in_text = True
                        expected_addr = 0
                    else:
                        in_text = False
                    continue
                if not in_text:
                    raise AssertionError(f"{rel}: unexpected non-.text disassembly line: {s!r}")
                m_fn = FUNC_HDR_RE.match(s)
                if m_fn:
                    fn_addr = int(m_fn.group(1), 16)
                    require(fn_addr == expected_addr,
                            f"{rel}: function header address gap {fn_addr:#x} != {expected_addr:#x} in {s!r}")
                    func_count += 1
                    continue
                m_rel = RELOC_RE.match(s)
                if m_rel:
                    rtype, target = m_rel.group(2), m_rel.group(3).strip()
                    require(rtype in ("IMAGE_REL_AMD64_REL32", "IMAGE_REL_AMD64_ADDR64"),
                            f"{rel}: unexpected COFF reloc {rtype}")
                    if rtype == "IMAGE_REL_AMD64_REL32":
                        rel32_count += 1
                        require(not target.endswith("-0x4"), f"{rel}: ELF -4 addend leaked into COFF REL32: {s}")
                        if target == "___chkstk_ms":
                            chkstk_calls += 1
                    else:
                        addr64_count += 1
                    continue
                m_insn = INSN_RE.match(s)
                if m_insn:
                    addr = int(m_insn.group(1), 16)
                    nbytes = len(m_insn.group(2).split())
                    mnem = m_insn.group(3)
                    ops = m_insn.group(4) or ""
                    require(addr == expected_addr,
                            f"{rel}: instruction address gap {addr:#x} != {expected_addr:#x} in {s!r}")
                    require("<unknown>" not in s and "(bad)" not in s, f"{rel}: invalid instruction: {s}")
                    require(mnem in ALLOWED_V2_MNEMONICS, f"{rel}: non-v2 mnemonic {mnem!r} in: {s}")
                    require(not NONVOL_XMM_RE.search(ops), f"{rel}: Win64 non-volatile XMM6..15 touched: {s}")
                    expected_addr += nbytes
                    insn_count += 1
                    continue
                raise AssertionError(f"{rel}: unrecognized disassembly line in .text: {s!r}")
            # Wait for normal process exit while the watchdog timer is still armed.
            rc = proc.wait()
        finally:
            timer.cancel()
            if disasm_fh:
                disasm_fh.close()
            if proc.poll() is None:
                try:
                    proc.kill()
                except OSError:
                    pass
                proc.wait(timeout=10)
        if timed_out:
            raise TimeoutError(f"{rel}: llvm-objdump exceeded 300s timeout")
        stderr_fh.seek(0)
        stderr_out = stderr_fh.read()
    require(rc == 0 and stderr_out == "", f"{rel}: llvm-objdump failed (rc={rc}): {stderr_out}")
    require(saw_file_hdr, f"{rel}: llvm-objdump missing coff-x86-64 file header")

    text_sec = struct_stats["sections"].get(".text")
    if text_sec and text_sec["raw_size"] > 0:
        require(saw_text_section and insn_count > 0, f"{rel}: non-empty .text decoded 0 instructions")
        require(expected_addr == text_sec["raw_size"],
                f"{rel}: decoded {expected_addr}B != .text raw_size {text_sec['raw_size']}B")
        require(rel32_count == text_sec["reloc_types"].get("4", 0),
                f"{rel}: objdump REL32 count {rel32_count} != COFF .text REL32 count {text_sec['reloc_types'].get('4', 0)}")
        require(addr64_count == text_sec["reloc_types"].get("1", 0),
                f"{rel}: objdump ADDR64 count {addr64_count} != COFF .text ADDR64 count {text_sec['reloc_types'].get('1', 0)}")
    if expect_chkstk:
        require(chkstk_calls >= 1, f"{rel}: expected ___chkstk_ms calls, got 0")

    entry = {
        "sha256": sha256_file(obj),
        "functions": func_count,
        "instructions": insn_count,
        "decoded_text_bytes": expected_addr,
        "rel32": rel32_count,
        "addr64": addr64_count,
        "chkstk_calls": chkstk_calls,
        "local_parts": len(parts_local),
        **struct_stats,
    }
    ovfl_tags = [k for k, v in struct_stats["sections"].items() if v["overflow"]]
    ovfl_note = f" OVFL={','.join(ovfl_tags)}" if ovfl_tags else ""
    print(
        f"PASS {rel:30s} bytes={entry['bytes']:9d} sha256={entry['sha256'][:16]} "
        f"funcs={func_count:5d} insns={insn_count:7d} syms={entry['symbols']:6d} "
        f"relocs={entry['total_relocs']:6d} chkstk={chkstk_calls:3d}{ovfl_note}"
    )
    return entry


def validate_bundle_manifest(
    bundle: Path,
    *,
    allow_partial: bool = False,
    local_commit: str | None = None,
    expected_commit: str | None = None,
    expected_manifest_sha256: str | None = None,
    expected_emlf_sha256: str | None = None,
    expected_emlf_identity: str | None = None,
    no_commit_check: bool = False,
) -> tuple[dict, str]:
    """Validate bundle manifest provenance, 3-way commit binding, exact 22-path lock, and every SHA-256."""
    # Reject empty strings passed from CI/shell variables rather than silently skipping checks.
    for flag_name, val in (
        ("--expected-commit", expected_commit),
        ("--expected-manifest-sha256", expected_manifest_sha256),
        ("--expected-emlf-sha256", expected_emlf_sha256),
        ("--expected-emlf-identity", expected_emlf_identity),
    ):
        require(val is None or bool(val.strip()), f"{flag_name} must be non-empty when provided")

    if not allow_partial:
        require(not no_commit_check, "--no-commit-check is only allowed with --allow-partial")
        require(local_commit is not None and bool(HEX40_RE.match(local_commit)),
                f"official qualification requires valid local git HEAD commit, got {local_commit!r}")
        require(expected_commit is not None and bool(HEX40_RE.match(expected_commit)),
                f"official qualification requires valid --expected-commit, got {expected_commit!r}")
        require(expected_manifest_sha256 is not None and bool(HEX64_RE.match(expected_manifest_sha256)),
                f"official qualification requires valid --expected-manifest-sha256, got {expected_manifest_sha256!r}")
        require(expected_emlf_sha256 is not None and bool(HEX64_RE.match(expected_emlf_sha256)),
                f"official qualification requires valid --expected-emlf-sha256, got {expected_emlf_sha256!r}")

    manifest_path = bundle / "manifest.json"
    require(manifest_path.is_file(), f"missing bundle manifest: {manifest_path}")
    actual_manifest_sha = sha256_file(manifest_path)
    sha_file = bundle / "manifest.sha256"
    if not allow_partial:
        require(sha_file.is_file(), f"official qualification requires manifest.sha256: {sha_file}")
    if sha_file.is_file():
        recorded = sha_file.read_text(encoding="utf-8").strip().split()[0]
        require(recorded == actual_manifest_sha,
                f"manifest.sha256 mismatch: recorded={recorded} actual={actual_manifest_sha}")
    if expected_manifest_sha256 is not None:
        require(bool(HEX64_RE.match(expected_manifest_sha256)),
                f"invalid --expected-manifest-sha256 format: {expected_manifest_sha256!r}")
        require(actual_manifest_sha == expected_manifest_sha256,
                f"expected manifest SHA-256 {expected_manifest_sha256}, got {actual_manifest_sha}")

    manifest = json.loads(manifest_path.read_text(encoding="utf-8"))
    require(manifest.get("format") == BUNDLE_FORMAT, f"unexpected bundle format: {manifest.get('format')!r}")
    require(manifest.get("target") == WIN64_TRIPLE, f"unexpected bundle target: {manifest.get('target')!r}")

    emlf_id = manifest.get("emlf_identity")
    require(isinstance(emlf_id, str) and bool(emlf_id.strip()), "missing emlf_identity in manifest")
    emlf_sha = manifest.get("emlf_sha256")
    require(isinstance(emlf_sha, str) and bool(HEX64_RE.match(emlf_sha)), "invalid emlf_sha256 in manifest")
    if expected_emlf_sha256 is not None:
        require(bool(HEX64_RE.match(expected_emlf_sha256)),
                f"invalid --expected-emlf-sha256 format: {expected_emlf_sha256!r}")
        require(emlf_sha == expected_emlf_sha256,
                f"bundle emlf_sha256 {emlf_sha} != expected {expected_emlf_sha256}")
    if not allow_partial:
        req_identity = expected_emlf_identity or GHC_EMLF_IDENTITY
        require(req_identity == GHC_EMLF_IDENTITY,
                f"official qualification requires certified GHC producer identity ({GHC_EMLF_IDENTITY!r}), got {req_identity!r}")
        require(emlf_id == GHC_EMLF_IDENTITY,
                f"bundle emlf_identity {emlf_id!r} != required producer identity {GHC_EMLF_IDENTITY!r}")
    elif expected_emlf_identity is not None:
        require(emlf_id == expected_emlf_identity,
                f"bundle emlf_identity {emlf_id!r} != expected {expected_emlf_identity!r}")

    commit = manifest.get("git_commit")
    require(isinstance(commit, str) and bool(HEX40_RE.match(commit)), f"invalid git_commit in manifest: {commit!r}")
    if not allow_partial:
        require(local_commit == commit == expected_commit,
                f"3-way commit mismatch: local={local_commit} manifest={commit} expected={expected_commit}")
    else:
        if expected_commit is not None:
            require(bool(HEX40_RE.match(expected_commit)), f"invalid --expected-commit: {expected_commit!r}")
            require(commit == expected_commit, f"bundle git_commit {commit} != expected {expected_commit}")
        if not no_commit_check and local_commit is not None:
            require(commit == local_commit, f"bundle git_commit {commit} != local HEAD {local_commit}")

    mode = manifest.get("mode")
    require(mode in ("full", "partial"), f"invalid manifest mode: {mode!r}")
    seed_parity = manifest.get("seed_parity")
    require(isinstance(seed_parity, bool), f"invalid seed_parity flag: {seed_parity!r}")

    objs = manifest.get("objects")
    require(isinstance(objs, dict) and len(objs) > 0, "bundle manifest objects must be non-empty")
    official_set = set(OFFICIAL_22_OBJECTS)
    unknown = sorted(set(objs.keys()) - official_set)
    require(not unknown, f"unexpected object paths in manifest: {unknown}")

    if not allow_partial:
        require(mode == "full", f"official qualification requires full bundle (got mode={mode!r}; pass --allow-partial for debug)")
        require(seed_parity is True, "official qualification requires seed_parity=true")
        missing = sorted(official_set - set(objs.keys()))
        require(not missing, f"official qualification missing {len(missing)} bundle objects: {missing}")

    for rel, info in objs.items():
        require(isinstance(info, dict) and isinstance(info.get("sha256"), str) and bool(HEX64_RE.match(info["sha256"])),
                f"invalid manifest entry for {rel}")
        obj_path = bundle / rel
        require(obj_path.is_file(), f"missing bundle object file: {obj_path}")
        actual = sha256_file(obj_path)
        require(actual == info["sha256"], f"bundle SHA-256 mismatch for {rel}: {actual} != {info['sha256']}")

    return manifest, actual_manifest_sha


def emit_bundle(args):
    if not __debug__:
        raise SystemExit("run with Python assertions enabled")

    # Validate arguments & inputs BEFORE creating any output directory.
    # Passing --allow-partial ALWAYS forces partial mode so PARTIAL is guaranteed by the flag contract.
    missing_official = (not args.with_compiler) or args.compiler_only or args.skip_seed_parity
    if missing_official and not args.allow_partial:
        reasons = []
        if not args.with_compiler:
            reasons.append("missing --with-compiler (official bundle requires all 22 objects)")
        if args.compiler_only:
            reasons.append("--compiler-only")
        if args.skip_seed_parity:
            reasons.append("--skip-seed-parity")
        raise SystemExit(
            f"refusing partial bundle in official mode ({', '.join(reasons)}); "
            "pass --allow-partial for local debug bundles"
        )
    is_partial = args.allow_partial or missing_official
    if args.expected_emlf_identity is not None:
        require(bool(args.expected_emlf_identity.strip()), "--expected-emlf-identity must be non-empty")

    emlf = args.emlf.resolve(strict=True)
    ghc = args.ghc
    objdump = find_llvm_tool("llvm-objdump", args.objdump)
    readobj = find_llvm_tool("llvm-readobj", args.readobj)
    llvm_nm = find_llvm_tool("llvm-nm", args.nm)
    commit_sha = git_head_commit()
    emlf_id = subprocess.run(
        [str(emlf), "--implementation-identity"],
        capture_output=True, text=True, encoding="utf-8", timeout=60, check=True,
    ).stdout.strip()
    require(bool(emlf_id), "empty emlf --implementation-identity")
    if not is_partial:
        req_id = args.expected_emlf_identity or GHC_EMLF_IDENTITY
        require(req_id == GHC_EMLF_IDENTITY,
                f"official bundle requires certified GHC producer identity ({GHC_EMLF_IDENTITY!r}), got {req_id!r}")
        require(emlf_id == GHC_EMLF_IDENTITY,
                f"official bundle producer identity {emlf_id!r} != required {GHC_EMLF_IDENTITY!r}")
    elif args.expected_emlf_identity is not None:
        require(emlf_id == args.expected_emlf_identity,
                f"producer identity {emlf_id!r} != expected {args.expected_emlf_identity!r}")

    bundle = prepare_fresh_dir(args.bundle, "--emit-bundle", forbid_paths=(ROOT,))
    libs = sorted((ROOT / "libraries").glob("mlf-*"))

    with tempfile.TemporaryDirectory(prefix="mlf-win64-emit-") as tmp_dir:
        work = Path(tmp_dir)
        # Explicitly drop any inherited MLF_NCG_PROFILE so normal emissions stay unprofiled.
        no_tools_env = dict(os.environ)
        no_tools_env.pop("MLF_NCG_PROFILE", None)
        no_tools_env["PATH"] = str(work / "no-tools")
        no_tools_env["MLF_SOURCE_CACHE_DIR"] = str(work / "queries")

        manifest = {
            "format": BUNDLE_FORMAT,
            "mode": "partial" if is_partial else "full",
            "target": WIN64_TRIPLE,
            "git_commit": commit_sha,
            "seed_parity": not args.skip_seed_parity,
            "host_platform": platform.platform(),
            "emlf_identity": emlf_id,
            "emlf_sha256": sha256_file(emlf),
            "objects": {},
        }

        def run_ghc_and_seed(label: str, hs_path: Path, includes: list[Path], out_files: list[str], dest_dir: Path):
            build = work / f"build-{label}"
            build.mkdir(parents=True)
            exe_ext = ".exe" if platform.system() == "Windows" else ""
            host = build / ("gen" + exe_ext)
            subprocess.run([
                ghc, "--make", "-j1", "-O0", "-v0", "-Wno-deprecations", "-Wno-star-is-type",
                "-Werror=incomplete-patterns", "-Werror=incomplete-uni-patterns",
                "-i" + str(ROOT / "host/ghc"), *("-i" + str(p) for p in includes),
                "-outputdir", str(build), "-I" + str(ROOT / "runtime"), str(hs_path),
                str(ROOT / "host/ghc/cbits/host.c"), str(ROOT / "runtime/mlf_process_supervisor.c"),
                "-o", str(host),
            ], cwd=build, timeout=300, check=True)
            ghc_dir = work / f"{label}-ghc"
            seed_dir = work / f"{label}-seed"
            ghc_dir.mkdir()
            seed_dir.mkdir()
            subprocess.run([str(host), WIN64_TRIPLE], cwd=ghc_dir, env=no_tools_env, timeout=180, check=True)
            if not args.skip_seed_parity:
                seed_cmd = [str(emlf), "--no-prelude", *[x for p in includes for x in ("-i", str(p))],
                            "--run", str(hs_path), "--", WIN64_TRIPLE]
                subprocess.run(seed_cmd, cwd=seed_dir, env=no_tools_env, timeout=900, check=True)
                for fname in out_files:
                    require((ghc_dir / fname).read_bytes() == (seed_dir / fname).read_bytes(),
                            f"{label}/{fname}: GHC and seed disagree")
            dest_dir.mkdir(parents=True, exist_ok=True)
            for fname in out_files:
                shutil.copyfile(ghc_dir / fname, dest_dir / fname)

        if not args.compiler_only:
            # 1. ncg-machine
            run_ghc_and_seed(
                "ncg-machine", ROOT / "tests/ncg-machine/Main.hs",
                [ROOT / "tests/ncg-machine", ROOT / "libraries/mlf-foundation", ROOT / "libraries/mlf-llvm"],
                ["generated.o"], bundle / "ncg-machine",
            )
            manifest["objects"]["ncg-machine/generated.o"] = audit_coff64(
                "ncg-machine/generated.o", bundle / "ncg-machine/generated.o", objdump, readobj, llvm_nm,
                expect_chkstk=True,
            )

            # 2. ncg-runtime
            run_ghc_and_seed(
                "ncg-runtime", ROOT / "tests/ncg-runtime/Emit.hs",
                [ROOT / "libraries/mlf-foundation", ROOT / "libraries/mlf-language-core", ROOT / "libraries/mlf-llvm"],
                ["runtime.o"], bundle / "ncg-runtime",
            )
            manifest["objects"]["ncg-runtime/runtime.o"] = audit_coff64(
                "ncg-runtime/runtime.o", bundle / "ncg-runtime/runtime.o", objdump, readobj, llvm_nm,
            )

            # 3. ncg-curry
            run_ghc_and_seed(
                "ncg-curry", ROOT / "tests/ncg-curry/Emit.hs", libs,
                ["workers.o"], bundle / "ncg-curry",
            )
            manifest["objects"]["ncg-curry/workers.o"] = audit_coff64(
                "ncg-curry/workers.o", bundle / "ncg-curry/workers.o", objdump, readobj, llvm_nm,
            )

            # 4. ncg-entry
            entry_files = ["fused.o", "provider.o", "consumer.o", "root.o"]
            run_ghc_and_seed("ncg-entry", ROOT / "tests/ncg-entry/Main.hs", libs, entry_files, bundle / "ncg-entry")
            for fname in entry_files:
                rel = f"ncg-entry/{fname}"
                manifest["objects"][rel] = audit_coff64(
                    rel, bundle / rel, objdump, readobj, llvm_nm,
                )

            # 5. ncg-effects (7 fixtures: clean normal == MLF_NCG_PROFILE=1 parity)
            effects_dir = bundle / "ncg-effects"
            effects_dir.mkdir(parents=True)
            for stem, min_parts in (
                ("Main", 0), ("Ordered", 0), ("State", 0), ("Repeat", 0), ("Workers", 0),
                ("Parts", 3), ("StaticResults", 1),
            ):
                src = ROOT / "tests/ncg-effects" / f"{stem}.hs"
                rel = f"ncg-effects/{stem}.o"
                out = bundle / rel
                prof_out = work / f"effects-{stem}.profile.o"
                norm = subprocess.run(
                    [str(emlf), "--no-prelude", "--emit-object", "--target", WIN64_TRIPLE, "--object", str(out), str(src)],
                    cwd=work, env=no_tools_env, capture_output=True, text=True, encoding="utf-8",
                    timeout=180, check=True,
                )
                norm_prof_lines = [
                    row for row in norm.stderr.splitlines()
                    if row.startswith(("MLF_NCG_PHASE ", "MLF_NCG_PROFILE "))
                ]
                require(not norm_prof_lines, f"{rel}: normal build emitted profiling counters: {norm_prof_lines}")
                prof = subprocess.run(
                    [str(emlf), "--no-prelude", "--emit-object", "--target", WIN64_TRIPLE, "--object", str(prof_out), str(src)],
                    cwd=work, env=dict(no_tools_env, MLF_NCG_PROFILE="1"),
                    capture_output=True, text=True, encoding="utf-8", timeout=180, check=True,
                )
                require(out.read_bytes() == prof_out.read_bytes(), f"{rel}: normal != profile bytes")
                phases = [
                    json.loads(row.split(" ", 1)[1])
                    for row in prof.stderr.splitlines()
                    if row.startswith(("MLF_NCG_PHASE ", "MLF_NCG_PROFILE "))
                ]
                require(len(phases) == 3 and "prepare_ms" in phases[0] and "write_ms" in phases[-1],
                        f"{rel}: unexpected profile rows: {phases}")
                if stem == "Main":
                    stats = phases[1]
                    req_keys = {
                        "force_prepared_ms", "workers_ms", "low_ms", "specialize_ms", "verify_ms",
                        "select_ms", "allocate_ms", "registers_ms", "encode_ms", "statics_ms", "object_ms",
                        "physical_ops", "low_ops", "blocks", "functions", "max_frame_bytes",
                        "spill_stores", "reloads", "statics", "object_bytes",
                    }
                    require(
                        req_keys.issubset(stats)
                        and stats["object_bytes"] == out.stat().st_size
                        and 0 < stats["functions"] <= stats["blocks"]
                        and all(type(n) is int and n >= 0 for row in phases for n in row.values()),
                        f"{rel}: invalid profile stats: {phases}",
                    )
                manifest["objects"][rel] = audit_coff64(
                    rel, out, objdump, readobj, llvm_nm, expect_local_parts=min_parts,
                )

            # 6. ncg-constants (6 fixtures: deterministic repeat)
            const_dir = bundle / "ncg-constants"
            const_dir.mkdir(parents=True)
            for stem in ("Main", "Wide", "Lambda", "Primitive", "Delayed", "Projection"):
                src = ROOT / "tests/ncg-constants" / f"{stem}.hs"
                rel = f"ncg-constants/{stem}.o"
                out = bundle / rel
                rep = work / f"constants-{stem}.repeat.o"
                for target_obj in (out, rep):
                    subprocess.run(
                        [str(emlf), "--no-prelude", "--emit-object", "--target", WIN64_TRIPLE,
                         "--object", str(target_obj), str(src)],
                        cwd=work, env=no_tools_env, timeout=180, check=True,
                    )
                require(out.read_bytes() == rep.read_bytes(), f"{rel}: non-deterministic output")
                manifest["objects"][rel] = audit_coff64(rel, out, objdump, readobj, llvm_nm)

        if args.with_compiler or args.compiler_only:
            comp_dir = bundle / "compiler"
            comp_dir.mkdir(parents=True)
            comp_includes = [*libs, ROOT / "bootstrap", ROOT / "package"]
            inc_args = [x for p in comp_includes for x in ("-i", str(p))]
            for cname, entry_rel in (
                ("emlf", "bootstrap/MLF/Entry/Emlf.hs"),
                ("mlfpkg", "package/MLF/Entry/Mlfpkg.hs"),
            ):
                src = ROOT / entry_rel
                rel = f"compiler/{cname}.obj"
                out = bundle / rel
                prof_out = work / f"{cname}.profile.obj"
                cmd_base = [str(emlf), "--no-prelude", *inc_args, "--emit-object", "--target", WIN64_TRIPLE]
                norm = subprocess.run(
                    [*cmd_base, "--object", str(out), str(src)],
                    cwd=work, env=no_tools_env, capture_output=True, text=True, encoding="utf-8",
                    timeout=3600, check=True,
                )
                norm_prof = [r for r in norm.stderr.splitlines() if r.startswith(("MLF_NCG_PHASE ", "MLF_NCG_PROFILE "))]
                require(not norm_prof, f"{rel}: normal build emitted profiling counters")
                prof = subprocess.run(
                    [*cmd_base, "--object", str(prof_out), str(src)],
                    cwd=work, env=dict(no_tools_env, MLF_NCG_PROFILE="1"),
                    capture_output=True, text=True, encoding="utf-8", timeout=3600, check=True,
                )
                require(out.read_bytes() == prof_out.read_bytes(), f"{rel}: normal != profile bytes")
                profile_rows = [
                    json.loads(line.split(" ", 1)[1])
                    for line in prof.stderr.splitlines()
                    if line.startswith(("MLF_NCG_PHASE ", "MLF_NCG_PROFILE "))
                ]
                require(len(profile_rows) >= 2, f"{rel}: missing profile rows")
                entry = audit_coff64(rel, out, objdump, readobj, llvm_nm)
                entry["profile"] = profile_rows
                manifest["objects"][rel] = entry

    if not is_partial:
        require(set(manifest["objects"].keys()) == set(OFFICIAL_22_OBJECTS),
                f"official bundle object set mismatch: got {len(manifest['objects'])}")

    manifest_path = bundle / "manifest.json"
    manifest_path.write_text(json.dumps(manifest, indent=2) + "\n", encoding="utf-8")
    manifest_sha = sha256_file(manifest_path)
    (bundle / "manifest.sha256").write_text(f"{manifest_sha}  manifest.json\n", encoding="utf-8")
    validate_bundle_manifest(
        bundle,
        allow_partial=is_partial,
        local_commit=commit_sha,
        expected_commit=commit_sha,
        expected_manifest_sha256=manifest_sha,
        expected_emlf_sha256=manifest["emlf_sha256"],
        expected_emlf_identity=emlf_id,
    )

    total_funcs = sum(v["functions"] for v in manifest["objects"].values())
    total_insns = sum(v["instructions"] for v in manifest["objects"].values())
    total_relocs = sum(v["total_relocs"] for v in manifest["objects"].values())
    total_chkstk = sum(v["chkstk_calls"] for v in manifest["objects"].values())
    tag = "BUNDLE_PARTIAL" if is_partial else "BUNDLE_READY"
    print(
        f"\n{tag} mode={manifest['mode']} objects={len(manifest['objects'])} funcs={total_funcs} "
        f"insns={total_insns} relocs={total_relocs} chkstk={total_chkstk} "
        f"git_commit={commit_sha} emlf_sha256={manifest['emlf_sha256']} "
        f"manifest_sha256={manifest_sha} manifest={manifest_path}"
    )


def resolve_windows_toolchain(args) -> tuple[str, str, str, str, list[str], list[str], list[str], dict[str, str]]:
    """Resolve Windows x86_64 Clang, GMP include/lib args (without POSIX shlex), and child env."""
    require(platform.system() == "Windows", "--run-windows must run natively on Windows x86_64")
    arch = platform.machine().lower()
    require(arch in ("amd64", "x86_64"), f"--run-windows requires AMD64/x86_64 host, got {platform.machine()!r}")

    raw_clang = args.clang or os.environ.get("MLF_CLANG") or shutil.which("clang")
    require(bool(raw_clang), "missing Clang: pass --clang or set MLF_CLANG")
    clang_found = str(Path(raw_clang).resolve()) if Path(raw_clang).is_file() else shutil.which(raw_clang)
    require(bool(clang_found), f"Clang executable not found: {raw_clang!r}")
    assert clang_found is not None
    clang = str(Path(clang_found).resolve())

    clang_ver = subprocess.run(
        [clang, "--version"], capture_output=True, text=True, encoding="utf-8", timeout=30, check=True,
    ).stdout.splitlines()[0]
    triple = subprocess.run(
        [clang, "-dumpmachine"], capture_output=True, text=True, encoding="utf-8", timeout=30, check=True,
    ).stdout.strip()
    require(triple in VALID_WIN64_TRIPLES,
            f"unsupported Windows Clang triple {triple!r}; expected one of {sorted(VALID_WIN64_TRIPLES)}")

    run_env = dict(os.environ)
    run_env["MLF_CLANG"] = clang
    path_prepend = [str(Path(clang).parent)]

    raw_prefix = args.native_prefix or os.environ.get("MLF_NATIVE_PREFIX")
    if raw_prefix:
        prefix = Path(raw_prefix).resolve(strict=True)
        inc_dir = prefix / "include"
        require(inc_dir.is_dir(), f"native prefix include dir missing: {inc_dir}")
        gmp_lib = prefix / "lib" / "libgmp.dll.a"
        if not gmp_lib.is_file():
            gmp_lib = prefix / "lib" / "libgmp.a"
        require(gmp_lib.is_file(), f"GMP library not found under {prefix / 'lib'}")
        gmp_cflags = [f"-I{inc_dir}"]
        gmp_libs = [str(gmp_lib)]
        run_env["MLF_NATIVE_PREFIX"] = str(prefix)
        bin_dir = prefix / "bin"
        if bin_dir.is_dir():
            path_prepend.insert(0, str(bin_dir))
        pkg_dir = prefix / "lib" / "pkgconfig"
        if pkg_dir.is_dir():
            prev_pkg = run_env.get("PKG_CONFIG_PATH", "")
            run_env["PKG_CONFIG_PATH"] = f"{pkg_dir}{os.pathsep}{prev_pkg}" if prev_pkg else str(pkg_dir)
    else:
        def split_win_flags(text: str) -> list[str]:
            return [tok.strip('"').strip("'") for tok in shlex.split(text, posix=False)]

        gmp_cflags = split_win_flags(
            subprocess.check_output(["pkg-config", "--cflags", "gmp"], text=True, encoding="utf-8", timeout=30)
        )
        gmp_libs = split_win_flags(
            subprocess.check_output(["pkg-config", "--libs", "gmp"], text=True, encoding="utf-8", timeout=30)
        )

    existing_path = run_env.get("PATH", "")
    run_env["PATH"] = os.pathsep.join([*path_prepend, *(p for p in [existing_path] if p)])

    ld_flags = []
    lld_path = shutil.which("ld.lld", path=run_env["PATH"]) or shutil.which("lld", path=run_env["PATH"])
    linker_ver = "default"
    if lld_path:
        ld_flags.append("-fuse-ld=lld")
        linker_ver = subprocess.run(
            [lld_path, "--version"], capture_output=True, text=True, encoding="utf-8", timeout=30, check=True,
        ).stdout.splitlines()[0]
    return clang, clang_ver, triple, linker_ver, gmp_cflags, gmp_libs, ld_flags, run_env


def run_windows(args):
    if not __debug__:
        raise SystemExit("run with Python assertions enabled")

    bundle = args.bundle.resolve(strict=True)
    if args.work:
        work = prepare_fresh_dir(args.work, "--work", forbid_paths=(ROOT, bundle))
    else:
        work = Path(tempfile.mkdtemp(prefix="mlf-win64-run-"))

    consumed_objects: set[str] = set()
    completed_suites: list[str] = []
    results: dict = {
        "status": "RUNNING",
        "mode": "partial" if args.allow_partial else "full",
        "host_platform": platform.platform(),
        "pe_imports": {},
        "suites": {},
        "consumed_objects": [],
    }
    results_path = work / "windows-results.json"

    def flush_results() -> None:
        results["consumed_objects"] = sorted(consumed_objects)
        results_path.write_text(json.dumps(results, indent=2) + "\n", encoding="utf-8")

    def check_exe(label: str, exe: Path) -> None:
        results["pe_imports"][label] = inspect_pe_imports(exe)

    try:
        clang, clang_ver, triple, linker_ver, gmp_cflags, gmp_libs, ld_flags, run_env = resolve_windows_toolchain(args)
        local_commit = None if (args.allow_partial and args.no_commit_check) else git_head_commit()
        manifest, manifest_sha = validate_bundle_manifest(
            bundle,
            allow_partial=args.allow_partial,
            local_commit=local_commit,
            expected_commit=args.expected_commit,
            expected_manifest_sha256=args.expected_manifest_sha256,
            expected_emlf_sha256=args.expected_emlf_sha256,
            expected_emlf_identity=args.expected_emlf_identity,
            no_commit_check=args.no_commit_check,
        )
        verified_objects = set(manifest["objects"].keys())

        def bundle_obj(rel: str) -> Path:
            require(rel in verified_objects, f"attempt to use unverified bundle object {rel}")
            consumed_objects.add(rel)
            return bundle / rel

        results.update({
            "clang": clang,
            "clang_version": clang_ver,
            "linker_version": linker_ver,
            "triple": triple,
            "manifest_sha256": manifest_sha,
            "local_commit": local_commit,
            "git_commit": manifest["git_commit"],
            "emlf_identity": manifest["emlf_identity"],
            "emlf_sha256": manifest["emlf_sha256"],
        })
        flush_results()

        link_common = ["-mno-incremental-linker-compatible", *ld_flags, "-lm", "-lshell32", "-Wl,--no-insert-timestamp"]
        runtime_dir = ROOT / "runtime"
        rt_obj = work / "mlf_runtime.o"
        subprocess.run(
            [
                clang, "-O2", "-mno-incremental-linker-compatible",
                "-I", str(runtime_dir), *gmp_cflags,
                "-c", str(runtime_dir / "mlf_runtime.c"), "-o", str(rt_obj),
            ],
            env=run_env, timeout=300, check=True,
        )

        # Link native-MLF emlf.exe early when present so M2 suites can also run native interpreter parity.
        emlf_exe: Path | None = None
        mlfpkg_exe: Path | None = None
        runner_exe: Path | None = None
        host_exe: Path | None = None
        comp_rels = ("compiler/emlf.obj", "compiler/mlfpkg.obj")
        if any(r in verified_objects for r in comp_rels):
            for r in comp_rels:
                require(r in verified_objects, f"incomplete compiler bundle: missing {r}")
            bin_dir = work / "bin"
            bin_dir.mkdir()
            emlf_exe = bin_dir / "emlf.exe"
            mlfpkg_exe = bin_dir / "mlfpkg.exe"
            runner_exe = bin_dir / "mlf-build-runner.exe"
            host_exe = bin_dir / "mlf-host.exe"
            for cname, rel, exe in (
                ("emlf", "compiler/emlf.obj", emlf_exe),
                ("mlfpkg", "compiler/mlfpkg.obj", mlfpkg_exe),
            ):
                subprocess.run(
                    [
                        clang, "-O2", *gmp_cflags, str(bundle_obj(rel)), str(rt_obj),
                        *gmp_libs, *link_common, "-Wl,--stack,268435456", "-o", str(exe),
                    ],
                    env=run_env, timeout=300, check=True,
                )
                check_exe(f"{cname}.exe", exe)
            # Match tools/release/test-windows-runtime.ps1:71,81,86 (-municode + -lpsapi for wmain helpers).
            subprocess.run(
                [
                    clang, "-O2", "-std=c11", "-Wall", "-Wextra", "-Werror",
                    "-municode", "-mno-incremental-linker-compatible",
                    *ld_flags, "-Wl,--no-insert-timestamp",
                    str(runtime_dir / "mlf_build_runner.c"), "-lpsapi", "-o", str(runner_exe),
                ],
                env=run_env, timeout=180, check=True,
            )
            check_exe("mlf-build-runner.exe", runner_exe)
            subprocess.run(
                [
                    clang, "-O2", "-std=c11", "-Wall", "-Wextra", "-Werror",
                    "-municode", "-mno-incremental-linker-compatible",
                    *ld_flags, "-Wl,--no-insert-timestamp",
                    str(runtime_dir / "mlf_windows_host.c"), "-o", str(host_exe),
                ],
                env=run_env, timeout=180, check=True,
            )
            check_exe("mlf-host.exe", host_exe)
            run_env["MLF_WINDOWS_HOST"] = str(host_exe)
            ident = subprocess.run(
                [str(emlf_exe), "--implementation-identity"],
                env=run_env, capture_output=True, text=True, encoding="utf-8", timeout=60, check=True,
            ).stdout.strip()
            require(ident == NATIVE_MLF_IDENTITY, f"unexpected emlf.exe identity: {ident!r}")
            flush_results()

        def link_rt_exe(rel: str, name: str) -> Path:
            exe = work / f"{name}.exe"
            subprocess.run(
                [clang, *gmp_cflags, str(bundle_obj(rel)), str(rt_obj), *gmp_libs, *link_common, "-o", str(exe)],
                env=run_env, timeout=180, check=True,
            )
            check_exe(exe.name, exe)
            return exe

        # 1. ncg-machine (1 object)
        if "ncg-machine/generated.o" in verified_objects:
            exe = work / "ncg-machine.exe"
            subprocess.run(
                [
                    clang, "-Wall", "-Wextra", "-Werror", "-O2",
                    str(ROOT / "tests/ncg-machine/caller.c"), str(ROOT / "tests/ncg-machine/integer.c"),
                    str(bundle_obj("ncg-machine/generated.o")), *link_common, "-o", str(exe),
                ],
                env=run_env, timeout=180, check=True,
            )
            check_exe("ncg-machine.exe", exe)
            out = subprocess.run(
                [str(exe)], env=run_env, capture_output=True, text=True, encoding="utf-8", timeout=60, check=True,
            ).stdout
            require("Machine-code execution passed" in out, out)
            results["suites"]["ncg-machine"] = {"status": "PASS", "objects": ["ncg-machine/generated.o"]}
            completed_suites.append("ncg-machine")
            flush_results()
            print("PASS windows ncg-machine (Win64 mixed args, >10KB ___chkstk_ms, XMM6..15 movups, integer_matrix)")

        # 2. ncg-runtime (1 object)
        if "ncg-runtime/runtime.o" in verified_objects:
            exe = work / "ncg-runtime.exe"
            subprocess.run(
                [
                    clang, "-Wall", "-Wextra", "-Werror", "-O2", "-I", str(runtime_dir),
                    str(ROOT / "tests/ncg-runtime/caller.c"), str(rt_obj),
                    str(bundle_obj("ncg-runtime/runtime.o")),
                    *gmp_libs, *link_common, "-Wl,--stack,2097152", "-o", str(exe),
                ],
                env=run_env, timeout=180, check=True,
            )
            check_exe("ncg-runtime.exe", exe)
            for enabled in (0, 1):
                env = dict(run_env, MLF_GC_VERIFY="2", MLF_NURSERY_MB="1",
                           MLF_NURSERY=str(enabled), MLF_NURSERY_DISABLE=str(1 - enabled))
                subprocess.run([str(exe), "spine"], env=env, check=True, timeout=60)
            error_codes: dict[str, int] = {}
            for case in RUNTIME_ERROR_CASES:
                oracle, direct = [
                    subprocess.run([str(exe), case, path], env=run_env, capture_output=True, timeout=30)
                    for path in ("oracle", "direct")
                ]
                # Require normal non-zero exit code (< 128) to reject Windows NTSTATUS crash codes (e.g. 0xC0000005).
                require(
                    0 < oracle.returncode < 128
                    and oracle.stderr
                    and (oracle.returncode, oracle.stdout, oracle.stderr)
                    == (direct.returncode, direct.stdout, direct.stderr),
                    f"ncg-runtime mismatch for {case}: {oracle} vs {direct}",
                )
                error_codes[case] = oracle.returncode
            gc_matrix = []
            for level, block in ((1, 0), (1, 2), (2, 0), (2, 1), (2, 2), (2, 4)):
                enabled = block > 0
                env = dict(run_env, MLF_GC_VERIFY=str(level), MLF_GC_STATS="1", MLF_NURSERY_MB="1",
                           MLF_NURSERY=str(int(enabled)), MLF_NURSERY_DISABLE=str(int(not enabled)),
                           MLF_NURSERY_BLOCK_KB=str(block or 2))
                res = subprocess.run(
                    [str(exe)], env=env, stderr=subprocess.PIPE, text=True, encoding="utf-8", timeout=60, check=True,
                )
                m_min = re.search(r"\bminor_gcs=(\d+)", res.stderr)
                m_maj = re.search(r"\bmajor_gcs=(\d+)", res.stderr)
                m_rem = re.search(r"\bremset_peak=(\d+)", res.stderr)
                require(bool(m_min and m_maj and m_rem), f"missing GC stats: {res.stderr}")
                assert m_min and m_maj and m_rem
                n, m, rem = int(m_min.group(1)), int(m_maj.group(1)), int(m_rem.group(1))
                require((n > 0) == enabled and (rem > 0) == enabled and m >= 11, res.stderr)
                gc_matrix.append({"verify": level, "block_kb": block, "minor_gcs": n, "major_gcs": m, "remset_peak": rem})
            results["suites"]["ncg-runtime"] = {
                "status": "PASS",
                "objects": ["ncg-runtime/runtime.o"],
                "error_case_count": len(error_codes),
                "error_codes": error_codes,
                "gc_matrix": gc_matrix,
            }
            completed_suites.append("ncg-runtime")
            flush_results()
            print("PASS windows ncg-runtime (2MiB stack spine, 37 oracle/direct failures, 6 GC matrices)")

        # 3. ncg-curry (1 object)
        if "ncg-curry/workers.o" in verified_objects:
            exe = work / "ncg-curry.exe"
            subprocess.run(
                [
                    clang, "-Wall", "-Wextra", "-Werror", "-O2", "-I", str(runtime_dir),
                    str(ROOT / "tests/ncg-curry/caller.c"), str(bundle_obj("ncg-curry/workers.o")), str(rt_obj),
                    *gmp_libs, *link_common, "-o", str(exe),
                ],
                env=run_env, timeout=180, check=True,
            )
            check_exe("ncg-curry.exe", exe)
            for size in (0, 1, 2, 4):
                env = dict(run_env, MLF_GC_VERIFY="2", MLF_GC_STATS="1", MLF_NURSERY_MB="1",
                           MLF_NURSERY_BLOCK_KB=str(size or 2), MLF_NURSERY=str(int(bool(size))),
                           MLF_NURSERY_DISABLE=str(int(not size)))
                res = subprocess.run(
                    [str(exe)], env=env, capture_output=True, text=True, encoding="utf-8", timeout=60, check=True,
                )
                require(res.stdout == "curried workers passed\n", res.stdout)
                if size:
                    require(bool(re.search(r"\bminor_gcs=[1-9]", res.stderr)), res.stderr)
            results["suites"]["ncg-curry"] = {"status": "PASS", "objects": ["ncg-curry/workers.o"]}
            completed_suites.append("ncg-curry")
            flush_results()
            print("PASS windows ncg-curry (nursery 0/1/2/4 KiB)")

        # 4. ncg-entry (4 objects: fused + split provider/consumer/root)
        entry_rels = ("ncg-entry/fused.o", "ncg-entry/provider.o", "ncg-entry/consumer.o", "ncg-entry/root.o")
        if any(r in verified_objects for r in entry_rels):
            for r in entry_rels:
                require(r in verified_objects, f"incomplete ncg-entry bundle: missing {r}")
            for label, flags, rels in (
                ("fused", ["-DFUSED"], ["ncg-entry/fused.o"]),
                ("split", [], ["ncg-entry/provider.o", "ncg-entry/consumer.o", "ncg-entry/root.o"]),
            ):
                exe = work / f"ncg-entry-{label}.exe"
                subprocess.run(
                    [
                        clang, "-Wall", "-Wextra", "-Werror", "-O2", *flags,
                        str(ROOT / "tests/ncg-entry/runtime.c"), *(str(bundle_obj(r)) for r in rels),
                        *link_common, "-o", str(exe),
                    ],
                    env=run_env, timeout=180, check=True,
                )
                check_exe(exe.name, exe)
                out = subprocess.run(
                    [str(exe), "normal"], env=run_env, stdout=subprocess.PIPE, timeout=30, check=True,
                ).stdout
                require(out == (label + "\n").encode(), f"ncg-entry/{label}: got {out!r}")
            for mode in ("unready", "missing", "cycle", "negative", "bounds"):
                rc = subprocess.run(
                    [str(work / "ncg-entry-split.exe"), mode], env=run_env, timeout=30,
                ).returncode
                require(rc == 77, f"ncg-entry trap {mode}: expected 77, got {rc}")
            results["suites"]["ncg-entry"] = {"status": "PASS", "objects": list(entry_rels)}
            completed_suites.append("ncg-entry")
            flush_results()
            print("PASS windows ncg-entry (fused/split exact LF + 5 traps == 77)")

        # 5. ncg-effects (ALL 7 objects: Main, Ordered, State, Repeat, Workers, Parts, StaticResults)
        effects_rels = (
            "ncg-effects/Main.o", "ncg-effects/Ordered.o", "ncg-effects/State.o",
            "ncg-effects/Repeat.o", "ncg-effects/Workers.o", "ncg-effects/Parts.o",
            "ncg-effects/StaticResults.o",
        )
        if any(r in verified_objects for r in effects_rels):
            for r in effects_rels:
                require(r in verified_objects, f"incomplete ncg-effects bundle: missing {r}")
                check_fixture_symbols(r, (bundle / r).read_bytes())

            eff_cases: dict[str, str] = {}

            # 5.1 Main
            loops = link_rt_exe("ncg-effects/Main.o", "effects-main")
            for n in (0, 1, 120000):
                r = subprocess.run(
                    [str(loops), str(n)], cwd=work, capture_output=True, timeout=60,
                    env=dict(run_env, MLF_NURSERY_MB="1", MLF_GC_VERIFY="2"), check=True,
                )
                require(r.stdout == f"{n + 6}\n{n + 10}\n".encode() and not r.stderr, (n, r))
            eff_cases["Main"] = "PASS"

            # 5.2 Ordered (18 cases x nursery 1/32 + interpreter parity)
            ordered_exe = link_rt_exe("ncg-effects/Ordered.o", "effects-ordered")
            ordered_src = ROOT / "tests/ncg-effects/Ordered.hs"
            for n, stdout, error in ORDERED_CASES:
                if emlf_exe is not None:
                    ref = subprocess.run(
                        [str(emlf_exe), "--no-prelude", "--run", str(ordered_src), "--", str(n)],
                        cwd=work, env=run_env, capture_output=True, timeout=60,
                    )
                    require(
                        ref.returncode == int(bool(error))
                        and ref.stdout == stdout
                        and (not error or ref.stderr.endswith(error)),
                        f"Ordered interpreter mismatch for {n}: {ref}",
                    )
                for nursery in ("1", "32"):
                    res = subprocess.run(
                        [str(ordered_exe), str(n)], cwd=work, capture_output=True, timeout=60,
                        env=dict(run_env, MLF_NURSERY_MB=nursery, MLF_GC_VERIFY="2"),
                    )
                    require(
                        (res.returncode, res.stdout, res.stderr) == (int(bool(error)), stdout, error),
                        f"Ordered object mismatch for n={n} nursery={nursery}: {res}",
                    )
            eff_cases["Ordered"] = f"PASS ({len(ORDERED_CASES)} cases x 2 nurseries)"

            # 5.3 State
            state_exe = link_rt_exe("ncg-effects/State.o", "effects-state")
            state_src = ROOT / "tests/ncg-effects/State.hs"
            for n in (-2, -1, 0, 2, 511, 512, 513, 30000):
                expected = f"{n + 44}\n".encode() if n >= 0 else b""
                error = b"Runtime: array index out of bounds\n" if n < 0 else b""
                if emlf_exe is not None and n < 10:
                    ref = subprocess.run(
                        [str(emlf_exe), "--no-prelude", "--run", str(state_src), "--", str(n)],
                        cwd=work, env=run_env, capture_output=True, timeout=60,
                    )
                    require(
                        ref.returncode == int(bool(error))
                        and ref.stdout == expected
                        and (not error or ref.stderr.endswith(error)),
                        f"State interpreter mismatch for {n}: {ref}",
                    )
                res = subprocess.run(
                    [str(state_exe), str(n)], cwd=work, capture_output=True, timeout=60,
                    env=dict(run_env, MLF_NURSERY_MB="1", MLF_GC_VERIFY="2"),
                )
                require(
                    (res.returncode, res.stdout, res.stderr) == (int(bool(error)), expected, error),
                    f"State object mismatch for {n}: {res}",
                )
            eff_cases["State"] = "PASS"

            # 5.4 Repeat
            repeat_exe = link_rt_exe("ncg-effects/Repeat.o", "effects-repeat")
            repeat_src = ROOT / "tests/ncg-effects/Repeat.hs"
            for n in (0, 3, 117):
                expected = f"{30 + 4 * n}\n99\n43\n".encode()
                if emlf_exe is not None:
                    ref = subprocess.run(
                        [str(emlf_exe), "--no-prelude", "--run", str(repeat_src), "--", str(n)],
                        cwd=work, env=run_env, capture_output=True, timeout=60,
                    )
                    require(ref.returncode == 0 and ref.stdout == expected, f"Repeat interpreter mismatch: {ref}")
                for nursery in ("1", "32"):
                    res = subprocess.run(
                        [str(repeat_exe), str(n)], cwd=work, capture_output=True, timeout=60,
                        env=dict(run_env, MLF_NURSERY_MB=nursery, MLF_GC_VERIFY="2"),
                    )
                    require((res.returncode, res.stdout, res.stderr) == (0, expected, b""),
                            f"Repeat object mismatch for n={n} nursery={nursery}: {res}")
            eff_cases["Repeat"] = "PASS"

            # 5.5 Workers
            workers_exe = link_rt_exe("ncg-effects/Workers.o", "effects-workers")
            workers_src = ROOT / "tests/ncg-effects/Workers.hs"
            for n in (0, 3, 120000):
                values = [8 + 2 * n, 5 + 3 * n, 7 + 3 * n, 7 + 4 * n, 7 + 5 * n]
                expected = "".join(f"{x}\n" for x in values).encode()
                if emlf_exe is not None and n < 10:
                    ref = subprocess.run(
                        [str(emlf_exe), "--no-prelude", "--run", str(workers_src), "--", str(n)],
                        cwd=work, env=run_env, capture_output=True, timeout=60,
                    )
                    require(ref.returncode == 0 and ref.stdout == expected, f"Workers interpreter mismatch: {ref}")
                res = subprocess.run(
                    [str(workers_exe), str(n)], cwd=work, capture_output=True, timeout=60,
                    env=dict(run_env, MLF_NURSERY_MB="1", MLF_GC_VERIFY="2"),
                )
                require((res.returncode, res.stdout, res.stderr) == (0, expected, b""),
                        f"Workers object mismatch for {n}: {res}")
            eff_cases["Workers"] = "PASS"

            # 5.6 Parts
            parts_exe = link_rt_exe("ncg-effects/Parts.o", "effects-parts")
            parts_src = ROOT / "tests/ncg-effects/Parts.hs"
            for x in (-10, -1, 0, 1, 9, 150000):
                ans = 2 * x - 9 if x < 0 else 3 * x + 16
                expected = f"{ans}\n{ans}\n".encode()
                if emlf_exe is not None and x < 150000:
                    ref = subprocess.run(
                        [str(emlf_exe), "--no-prelude", "--run", str(parts_src), "--", str(x)],
                        cwd=work, env=run_env, capture_output=True, timeout=60,
                    )
                    require(ref.returncode == 0 and ref.stdout == expected, f"Parts interpreter mismatch: {ref}")
                r = subprocess.run(
                    [str(parts_exe), str(x)], cwd=work, capture_output=True, timeout=60,
                    env=dict(run_env, MLF_NURSERY_MB="1", MLF_GC_VERIFY="2"), check=True,
                )
                require(r.stdout == expected and not r.stderr, (x, r))
            eff_cases["Parts"] = "PASS"

            # 5.7 StaticResults
            sres_exe = link_rt_exe("ncg-effects/StaticResults.o", "effects-static")
            sres_src = ROOT / "tests/ncg-effects/StaticResults.hs"
            for val in ("different", "", "old"):
                expected = f"3\n{len(val)}\n{len(val)}\n".encode()
                if emlf_exe is not None:
                    ref = subprocess.run(
                        [str(emlf_exe), "--no-prelude", "--run", str(sres_src), "--", val],
                        cwd=work, env=run_env, capture_output=True, timeout=60,
                    )
                    require(ref.returncode == 0 and ref.stdout == expected, f"StaticResults interpreter mismatch: {ref}")
                r = subprocess.run(
                    [str(sres_exe), val], cwd=work, capture_output=True, timeout=60,
                    env=dict(run_env, MLF_NURSERY_MB="1", MLF_GC_VERIFY="2"), check=True,
                )
                require(r.stdout == expected and not r.stderr, (val, r))
            eff_cases["StaticResults"] = "PASS"

            results["suites"]["ncg-effects"] = {"status": "PASS", "objects": list(effects_rels), "cases": eff_cases}
            completed_suites.append("ncg-effects")
            flush_results()
            print("PASS windows ncg-effects (7/7: Main, Ordered, State, Repeat, Workers, Parts, StaticResults)")

        # 6. ncg-constants (ALL 6 objects: Main, Wide, Lambda, Primitive, Delayed, Projection)
        const_rels = (
            "ncg-constants/Main.o", "ncg-constants/Wide.o", "ncg-constants/Lambda.o",
            "ncg-constants/Primitive.o", "ncg-constants/Delayed.o", "ncg-constants/Projection.o",
        )
        if any(r in verified_objects for r in const_rels):
            for r in const_rels:
                require(r in verified_objects, f"incomplete ncg-constants bundle: missing {r}")
                check_fixture_symbols(r, (bundle / r).read_bytes())

            def compare_const(exe: Path, src: Path, n: int, expected: bytes, *, stress: bool = False) -> None:
                if emlf_exe is not None:
                    ref = subprocess.run(
                        [str(emlf_exe), "--no-prelude", "--run", str(src), "--", str(n), *(["2"] if stress else [])],
                        cwd=work, env=run_env, capture_output=True, timeout=60,
                    )
                    require(ref.returncode == 0 and ref.stdout == expected,
                            f"ncg-constants/{src.stem} interpreter mismatch for {n}: {ref}")
                env = dict(run_env, MLF_GC_VERIFY="2", MLF_NURSERY_MB="1")
                if stress:
                    env["MLF_GC_STATS"] = "1"
                res = subprocess.run(
                    [str(exe), str(n), *(["50000"] if stress else [])],
                    cwd=work, env=env, capture_output=True, timeout=60,
                )
                stats_ok = bool(re.search(rb"\bminor_gcs=[1-9]", res.stderr)) if stress else not res.stderr
                require(res.returncode == 0 and res.stdout == expected and stats_ok,
                        f"ncg-constants/{src.stem} object mismatch for {n}: {res}")

            const_cases: dict[str, str] = {}

            # 6.1 Main
            exe = link_rt_exe("ncg-constants/Main.o", "const-main")
            src = ROOT / "tests/ncg-constants/Main.hs"
            for n in (0, 1, 2, 311):
                prefix = ("", "1234567890" * 3, "1234567890" * 3 + "1")[min(n, 2)]
                chars = sum(map(ord, prefix + "λ🧭"))
                compare_const(exe, src, n, f"{50 if n == 0 else 2 * n + 10}\n{chars}\n".encode())
            const_cases["Main"] = "PASS"

            # 6.2 Wide (50,000 stress + minor_gcs >= 1)
            exe = link_rt_exe("ncg-constants/Wide.o", "const-wide")
            src = ROOT / "tests/ncg-constants/Wide.hs"
            for n in (-7, 12):
                total = 8 * n + 36
                prefix7 = 7 * n + 28
                prefix6 = 6 * n + 21
                vals = [total + 19, total + 1, total + 11, prefix7 + 41 + 23, prefix6 + 43 + 47 + 29, prefix7 + 13 + 17]
                compare_const(exe, src, n, b"".join(f"{v}\n".encode() for v in vals), stress=True)
            const_cases["Wide"] = "PASS (50,000 stress + minor_gcs)"

            # 6.3 Lambda (50,000 stress + minor_gcs >= 1)
            exe = link_rt_exe("ncg-constants/Lambda.o", "const-lambda")
            src = ROOT / "tests/ncg-constants/Lambda.hs"
            for n in (0, 12):
                total = 1369 + n * 11100
                compare_const(exe, src, n, f"{total}\n{total}\n{(n or 1) + 2}\n".encode(), stress=True)
            const_cases["Lambda"] = "PASS (50,000 stress + minor_gcs)"

            # 6.4 Primitive
            exe = link_rt_exe("ncg-constants/Primitive.o", "const-primitive")
            src = ROOT / "tests/ncg-constants/Primitive.hs"
            compare_const(exe, src, 0, b"107\n46\nbc567\n")
            compare_const(exe, src, 2, b"95\n34\nbc567\n")
            const_cases["Primitive"] = "PASS"

            # 6.5 Delayed
            exe = link_rt_exe("ncg-constants/Delayed.o", "const-delayed")
            src = ROOT / "tests/ncg-constants/Delayed.hs"
            for n in (0, 1735, (1 << 62) + 1):
                exp = f"{n - 1}\n{(n >> 8) & 7}\n{n // 2}\n{n.bit_count()}\n".encode()
                compare_const(exe, src, n, exp * 2)
            const_cases["Delayed"] = "PASS"

            # 6.6 Projection
            exe = link_rt_exe("ncg-constants/Projection.o", "const-projection")
            src = ROOT / "tests/ncg-constants/Projection.hs"
            compare_const(exe, src, 0, b"0\n3\n7\n")
            compare_const(exe, src, 21, b"21\n24\n21\n")
            const_cases["Projection"] = "PASS"

            results["suites"]["ncg-constants"] = {"status": "PASS", "objects": list(const_rels), "cases": const_cases}
            completed_suites.append("ncg-constants")
            flush_results()
            print("PASS windows ncg-constants (6/6: Main, Wide, Lambda, Primitive, Delayed, Projection)")

        # 7. Full native-MLF compiler (emlf.exe + mlfpkg.exe) & full direct-package!
        if emlf_exe is not None and mlfpkg_exe is not None and runner_exe is not None and host_exe is not None:
            dp_env = dict(run_env, MLF_WINDOWS_HOST=str(host_exe))
            dp = subprocess.run(
                [
                    sys.executable, "-B", str(ROOT / "tests/direct-package/run.py"),
                    "--emlf", str(emlf_exe), "--mlfpkg", str(mlfpkg_exe),
                    "--runner", str(runner_exe), "--clang", clang,
                ],
                env=dp_env, capture_output=True, text=True, encoding="utf-8", timeout=600,
            )
            if dp.stdout:
                print(dp.stdout, end="")
            if dp.stderr:
                print(dp.stderr, end="", file=sys.stderr)
            require(dp.returncode == 0, f"direct-package failed (rc={dp.returncode})")
            require(DIRECT_PACKAGE_FULL_PASS in dp.stdout,
                    f"direct-package did not reach full Windows host pass marker: {dp.stdout!r}")
            results["suites"]["compiler+direct-package"] = {
                "status": "PASS",
                "identity": NATIVE_MLF_IDENTITY,
                "objects": ["compiler/emlf.obj", "compiler/mlfpkg.obj"],
                "direct_package_marker": DIRECT_PACKAGE_FULL_PASS,
            }
            completed_suites.append("compiler+direct-package")
            flush_results()
            print(f"PASS windows native-MLF emlf.exe + mlfpkg.exe + direct-package ({NATIVE_MLF_IDENTITY})")

        if not args.allow_partial:
            require(set(completed_suites) == set(OFFICIAL_7_SUITES),
                    f"official qualification incomplete suites: {completed_suites}")
            require(consumed_objects == set(OFFICIAL_22_OBJECTS),
                    f"official qualification consumed {len(consumed_objects)}/22 objects: "
                    f"missing={sorted(set(OFFICIAL_22_OBJECTS) - consumed_objects)}")
            results["status"] = "PASS"
            tag = "WINDOWS_QUALIFY_PASS"
        else:
            require(len(completed_suites) > 0 and len(consumed_objects) > 0,
                    "partial qualification ran 0 suites/objects")
            results["status"] = "PARTIAL"
            tag = "WINDOWS_QUALIFY_PARTIAL"
        flush_results()
        print(
            f"\n{tag} suites={len(completed_suites)}/{len(OFFICIAL_7_SUITES)} "
            f"objects={len(consumed_objects)}/{len(OFFICIAL_22_OBJECTS)} results={results_path}"
        )
    except BaseException as exc:
        results["status"] = "FAIL"
        results["error"] = f"{type(exc).__name__}: {exc}"
        flush_results()
        raise


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    mode = parser.add_mutually_exclusive_group(required=True)
    mode.add_argument("--emit-bundle", dest="bundle", type=Path, help="emit and audit Win64 COFF64 bundle")
    mode.add_argument("--run-windows", dest="run_bundle", type=Path, help="link and execute bundle natively on Windows")
    parser.add_argument("--emlf", type=Path, help="emlf compiler binary (required for --emit-bundle)")
    parser.add_argument("--ghc", default=shutil.which("ghc") or "ghc")
    parser.add_argument("--clang", default=None, help="Clang path (defaults to MLF_CLANG or PATH clang)")
    parser.add_argument("--native-prefix", type=Path, default=None,
                        help="Windows MSYS2 UCRT64 prefix (defaults to MLF_NATIVE_PREFIX)")
    parser.add_argument("--objdump", default=None)
    parser.add_argument("--readobj", default=None)
    parser.add_argument("--nm", default=None)
    parser.add_argument("--with-compiler", action="store_true", help="cross-emit fused emlf.obj and mlfpkg.obj")
    parser.add_argument("--compiler-only", action="store_true", help="partial debug mode: only emit compiler objects")
    parser.add_argument("--skip-seed-parity", action="store_true", help="partial debug mode: skip O0 seed re-run")
    parser.add_argument("--allow-partial", action="store_true",
                        help="explicitly allow partial bundle emit/run (prints PARTIAL, never PASS/READY)")
    parser.add_argument("--expected-commit", default=None, help="require 3-way commit match (required in official mode)")
    parser.add_argument("--no-commit-check", action="store_true", help="skip commit check (only allowed with --allow-partial)")
    parser.add_argument("--expected-manifest-sha256", default=None,
                        help="require manifest.json SHA-256 to match (required in official mode)")
    parser.add_argument("--expected-emlf-sha256", default=None,
                        help="require manifest emlf_sha256 to match certified producer (required in official mode)")
    parser.add_argument("--expected-emlf-identity", default=None,
                        help=f"require producer emlf identity (defaults to {GHC_EMLF_IDENTITY!r} in official mode)")
    parser.add_argument("--work", type=Path, help="fresh working directory for --run-windows")
    args = parser.parse_args()
    if args.bundle is not None:
        if not args.emlf:
            parser.error("--emit-bundle requires --emlf")
        emit_bundle(args)
    else:
        args.bundle = args.run_bundle
        run_windows(args)


if __name__ == "__main__":
    main()
