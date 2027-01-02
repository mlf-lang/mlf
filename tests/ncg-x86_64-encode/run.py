#!/usr/bin/env python3
"""M1 x86_64 encoder oracle: compiles & runs Main.hs, wraps output in ELF64
(EM_X86_64), disassembles with llvm-objdump -dr, and verifies every group."""

import argparse
import hashlib
import os
from pathlib import Path
import platform
import re
import shutil
import struct
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]


def find_objdump():
    for name in (
        "llvm-objdump",
        "llvm-objdump-23",
        "llvm-objdump-22",
        "llvm-objdump-21",
        "llvm-objdump-20",
        "llvm-objdump-19",
        "llvm-objdump-18",
        "llvm-objdump-17",
        "llvm-objdump-16",
    ):
        found = shutil.which(name)
        if found:
            return found
    for candidate in (
        Path("/opt/homebrew/opt/llvm/bin/llvm-objdump"),
        Path("/usr/local/opt/llvm/bin/llvm-objdump"),
    ):
        if candidate.is_file():
            return str(candidate)
    llvm_usr = sorted(Path("/usr/lib").glob("llvm-*/bin/llvm-objdump"), reverse=True)
    for candidate in llvm_usr:
        if candidate.is_file():
            return str(candidate)
    return "llvm-objdump"


DEFAULT_OBJDUMP = find_objdump()

R_X86_64_64 = 1
R_X86_64_PC32 = 2
R_X86_64_PLT32 = 4
R_X86_64_REX_GOTPCRELX = 42

# Explicit x86-64-v2 mnemonic whitelist matching Bootstrap/NCG/X86_64/Encode.hs.
# Any non-v2 instruction (AVX, BMI, BMI2, etc.) or unexpected opcode fails closed.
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
    "cvtsi2sd", "cvttsd2si", "movq",
})

RELOC_MAP = {
    "ABS64": (R_X86_64_64, 0),
    "PC32": (R_X86_64_PC32, -4),
    "PLT32": (R_X86_64_PLT32, -4),
    "GOTPCRELX": (R_X86_64_REX_GOTPCRELX, -4),
}


def build_elf64_object(groups):
    """Build a minimal valid ELF64 relocatable object (EM_X86_64=62) containing
    each test group as a global function symbol in .text plus .rela.text."""
    text = bytearray()
    func_syms = []
    relas = []
    ext_syms = []
    ext_index = {}

    for name, raw_bytes, fixups in groups:
        # 16-byte align each function with NOPs so llvm-objdump prints clean headers.
        pad = (-len(text)) % 16
        if pad:
            text.extend(b"\x90" * pad)
        base = len(text)
        text.extend(raw_bytes)
        func_syms.append((name, base, len(raw_bytes)))
        for off, kind, sym in fixups:
            if sym not in ext_index:
                ext_index[sym] = len(ext_syms)
                ext_syms.append(sym)
            relas.append((base + off, kind, sym))

    # Build .strtab and .symtab
    strtab = bytearray(b"\x00")
    def add_str(s):
        idx = len(strtab)
        strtab.extend(s.encode("utf-8") + b"\x00")
        return idx

    # Symbol 0: null, then defined globals (STT_FUNC=2, STB_GLOBAL=1 => info=0x12),
    # then undefined externals (STT_NOTYPE=0, STB_GLOBAL=1 => info=0x10).
    symtab = bytearray(24)  # null symbol
    for name, addr, size in func_syms:
        st_name = add_str(name)
        symtab.extend(struct.pack("<IBBHQQ", st_name, 0x12, 0, 1, addr, size))

    ext_sym_idx = {}
    for sym in ext_syms:
        ext_sym_idx[sym] = len(symtab) // 24
        st_name = add_str(sym)
        symtab.extend(struct.pack("<IBBHQQ", st_name, 0x10, 0, 0, 0, 0))

    # Build .rela.text
    rela_text = bytearray()
    for r_offset, kind, sym in relas:
        r_type, r_addend = RELOC_MAP[kind]
        r_info = (ext_sym_idx[sym] << 32) | r_type
        rela_text.extend(struct.pack("<QQq", r_offset, r_info, r_addend))

    # Build .shstrtab
    shstrtab = bytearray(b"\x00")
    def add_shstr(s):
        idx = len(shstrtab)
        shstrtab.extend(s.encode("utf-8") + b"\x00")
        return idx

    sh_text = add_shstr(".text")
    sh_rela = add_shstr(".rela.text")
    sh_symtab = add_shstr(".symtab")
    sh_strtab = add_shstr(".strtab")
    sh_shstrtab = add_shstr(".shstrtab")

    # Layout: ELF64 header (64 bytes), then sections aligned to 8 bytes, then section headers.
    out = bytearray(64)
    def append_section(data, align=8):
        pad = (-len(out)) % align
        if pad:
            out.extend(b"\x00" * pad)
        off = len(out)
        out.extend(data)
        return off

    off_text = append_section(text, 16)
    off_rela = append_section(rela_text, 8)
    off_symtab = append_section(symtab, 8)
    off_strtab = append_section(strtab, 1)
    off_shstrtab = append_section(shstrtab, 1)

    pad = (-len(out)) % 8
    if pad:
        out.extend(b"\x00" * pad)
    shoff = len(out)

    # Section headers (6 entries): null, .text, .rela.text, .symtab, .strtab, .shstrtab
    # Elf64_Shdr: <IIQQQQIIQQ
    shdrs = [
        struct.pack("<IIQQQQIIQQ", 0, 0, 0, 0, 0, 0, 0, 0, 0, 0),
        struct.pack("<IIQQQQIIQQ", sh_text, 1, 6, 0, off_text, len(text), 0, 0, 16, 0),
        struct.pack("<IIQQQQIIQQ", sh_rela, 4, 0x40, 0, off_rela, len(rela_text), 3, 1, 8, 24),
        struct.pack("<IIQQQQIIQQ", sh_symtab, 2, 0, 0, off_symtab, len(symtab), 4, 1, 8, 24),
        struct.pack("<IIQQQQIIQQ", sh_strtab, 3, 0, 0, off_strtab, len(strtab), 0, 0, 1, 0),
        struct.pack("<IIQQQQIIQQ", sh_shstrtab, 3, 0, 0, off_shstrtab, len(shstrtab), 0, 0, 1, 0),
    ]
    for s in shdrs:
        out.extend(s)

    # Patch ELF64 header: e_ident, ET_REL=1, EM_X86_64=62, EV_CURRENT=1
    ehdr = struct.pack(
        "<16sHHIQQQIHHHHHH",
        b"\x7fELF\x02\x01\x01" + b"\x00" * 9,
        1,        # ET_REL
        62,       # EM_X86_64
        1,        # EV_CURRENT
        0,        # e_entry
        0,        # e_phoff
        shoff,    # e_shoff
        0,        # e_flags
        64,       # e_ehsize
        0,        # e_phentsize
        0,        # e_phnum
        64,       # e_shentsize
        len(shdrs),
        5,        # e_shstrndx (.shstrtab)
    )
    out[:64] = ehdr
    return bytes(out)


EXPECTED_INTEL = {
    "control_basic": [
        "nop",
        "ud2",
        "call rax",
        "call r11",
        "jmp rcx",
        "jmp r15",
        "push rax",
        "push rbp",
        "push r12",
        "push r15",
        "pop r15",
        "pop r12",
        "pop rbp",
        "pop rax",
        "ret",
    ],
    "mov_imm_abs": [
        "mov rax, rbx",
        "mov r8, r15",
        "mov r12, rsp",
        "mov eax, ecx",
        "mov r8d, r15d",
        "mov eax, 0x0",
        "mov edi, 0x12345678",
        "mov r12d, 0xdeadbeef",
        "mov rax, 0x2a",
        "mov r11, -0x1",
        "mov r15, -0x80000000",
        "movabs rax, 0x123456789abcdef",
        "movabs r10, -0x8000000000000000",
        "movabs r15, 0x1122334455667788",
        "ret",
    ],
    "mem_sib_rbp_r13": [
        "mov rax, qword ptr [rbx]",
        "mov r8, qword ptr [r9 + 0x10]",
        "mov r10, qword ptr [r11 - 0x10]",
        "mov rax, qword ptr [rbx + 0x1000]",
        "mov r14, qword ptr [r15 - 0x1000]",
        "mov rax, qword ptr [rsp]",
        "mov r8, qword ptr [rsp + 0x18]",
        "mov r9, qword ptr [rsp - 0x8]",
        "mov r10, qword ptr [rsp + 0x200]",
        "mov r11, qword ptr [r12]",
        "mov r12, qword ptr [r12 + 0x20]",
        "mov r13, qword ptr [r12 - 0x80]",
        "mov r14, qword ptr [r12 - 0x81]",
        "mov rax, qword ptr [rbp]",
        "mov r8, qword ptr [rbp - 0x8]",
        "mov r9, qword ptr [rbp + 0x100]",
        "mov r10, qword ptr [r13]",
        "mov r11, qword ptr [r13 - 0x80]",
        "mov r15, qword ptr [r13 + 0x400]",
        "ret",
    ],
    "mem_widths_and_store_imm": [
        "mov eax, dword ptr [rsp]",
        "mov r9d, dword ptr [r12 + 0x8]",
        "movzx edx, word ptr [rbp]",
        "movzx r10d, word ptr [r13 - 0x4]",
        "movzx esp, byte ptr [rsp + 0x3]",
        "movzx r11d, byte ptr [r12 + 0x3e8]",
        "mov qword ptr [rsp], rax",
        "mov qword ptr [r12 - 0x18], r14",
        "mov dword ptr [rbp], ebx",
        "mov dword ptr [r13 + 0xc8], r12d",
        "mov word ptr [rsp + 0x10], bp",
        "mov word ptr [r12], r13w",
        "mov byte ptr [rax], al",
        "mov byte ptr [rax + 0x1], spl",
        "mov byte ptr [rbp], bpl",
        "mov byte ptr [rsp + 0x8], sil",
        "mov byte ptr [r12], dil",
        "mov byte ptr [r13], r14b",
        "mov qword ptr [rsp], 0x0",
        "mov qword ptr [r12 - 0x10], -0x1",
        "mov qword ptr [r13], 0x12345678",
        "mov dword ptr [rbp + 0x4], 0xdeadbeef",
        "mov word ptr [r8 + 0x2], 0x1234",
        "mov byte ptr [r12], -0x1",
        "ret",
    ],
    "lea_forms": [
        "lea rax, [rsp]",
        "lea r8, [rsp + 0x40]",
        "lea r9, [rsp + 0x1000]",
        "lea r10, [r12]",
        "lea r11, [r12 - 0x10]",
        "lea r12, [rbp]",
        "lea r13, [r13]",
        "lea r14, [r13 - 0xc8]",
        "lea rax, [rbx + rcx]",
        "lea r8, [rsp + 2*r9 + 0x10]",
        "lea r10, [r12 + 4*r12 - 0x8]",
        "lea r11, [rbp + 8*r15]",
        "lea r14, [r13 + 8*r12]",
        "lea r15, [r13 + 8*r8 + 0x200]",
        "ret",
    ],
    "alu_reg_and_imm": [
        "add rax, rcx",
        "add r8, r15",
        "add eax, ecx",
        "add r9d, r10d",
        "sub rdx, rsi",
        "sub r12, r13",
        "sub edx, esi",
        "and rdi, rbx",
        "and r8d, r11d",
        "or r10, r11",
        "or ebx, edi",
        "xor rax, rax",
        "xor r15, r15",
        "xor eax, eax",
        "cmp rax, rdx",
        "cmp r8, r9",
        "cmp r12d, r13d",
        "test rax, rax",
        "test r10, r11",
        "test r14d, r15d",
        "add rsp, 0x10",
        "add rsp, 0x1000",
        "sub rsp, 0x80",
        "sub rsp, -0x80",
        "sub r12, 0xc8",
        "and rax, 0x1",
        "and r8, 0xffff",
        "and r9d, 0x80000000",
        "or rcx, -0x1",
        "or r10, 0x1000",
        "xor rdx, 0x3f",
        "xor r11d, 0x12345678",
        "cmp rax, 0x0",
        "cmp r13, -0x81",
        "cmp edi, 0x7f",
        "test al, 0x7",
        "test al, 0x0",
        "test cl, 0x1",
        "test spl, 0x2",
        "test bpl, 0x4",
        "test sil, 0x8",
        "test dil, 0x10",
        "test r8b, 0x40",
        "test r15b, 0x7f",
        "test eax, 0x80",
        "test edi, 0xff",
        "test r13d, 0x7fffffff",
        "test rax, -0x1",
        "test eax, 0x80000000",
        "test r9, -0x80000000",
        "test r12d, 0xdeadbeef",
        "ret",
    ],
    "mul_div_shift_bits": [
        "imul rax, rbx",
        "imul r8, r15",
        "imul eax, r9d",
        "imul rax, rbx, 0x3",
        "imul r10, r11, -0x80",
        "imul r12, r13, 0x3e8",
        "imul r8d, r14d, 0x12345678",
        "neg rax",
        "neg r10",
        "neg r11d",
        "not rcx",
        "not r12",
        "not r13d",
        "cqo",
        "idiv rbx",
        "idiv r11",
        "cdq",
        "idiv r9d",
        "div r12",
        "div r10d",
        "shl rax, 0x1",
        "shl r8, 0x3f",
        "shl r9d, 0x1f",
        "shr rbx, 0x4",
        "shr r10, 0xa",
        "shr r11d, 0x10",
        "sar rcx, 0x3f",
        "sar r12, 0x1",
        "sar r13d, 0x1f",
        "shl rax, cl",
        "shl r14, cl",
        "shr rbx, cl",
        "shr r15d, cl",
        "sar rdx, cl",
        "sar r8, cl",
        "bsr rax, rbx",
        "bsr r8, r15",
        "bsr eax, r12d",
        "bsf rcx, rdx",
        "bsf r9, r14",
        "bsf ebx, r11d",
        "popcnt rax, rdi",
        "popcnt r10, r11",
        "popcnt r8d, r15d",
        "bswap rax",
        "bswap r12",
        "bswap eax",
        "bswap r15d",
        "ret",
    ],
    "cond_set_cmov_ext": [
        "seto al",
        "setno cl",
        "setb dl",
        "setae bl",
        "sete spl",
        "setne bpl",
        "setbe sil",
        "seta dil",
        "sets r8b",
        "setns r9b",
        "setp r10b",
        "setnp r11b",
        "setl r12b",
        "setge r13b",
        "setle r14b",
        "setg r15b",
        "cmove rax, rbx",
        "cmovne r8, r15",
        "cmovl eax, r9d",
        "cmovge r12, r13",
        "cmova r10, r11",
        "cmovo rax, rdx",
        "movzx eax, al",
        "movzx ecx, spl",
        "movzx edx, sil",
        "movzx rax, dil",
        "movzx r8, r15b",
        "movzx ebx, bp",
        "movzx r9, r12w",
        "movsx eax, spl",
        "movsx rax, sil",
        "movsx r10, r14b",
        "movsx ecx, di",
        "movsx r11, r13w",
        "movsxd rax, eax",
        "movsxd r12, r15d",
        "ret",
    ],
    "sse2_f64": [
        "movsd xmm0, xmm1",
        "movsd xmm8, xmm15",
        "addsd xmm0, xmm2",
        "addsd xmm9, xmm14",
        "subsd xmm1, xmm3",
        "subsd xmm10, xmm15",
        "mulsd xmm2, xmm4",
        "mulsd xmm11, xmm8",
        "divsd xmm3, xmm5",
        "divsd xmm12, xmm9",
        "sqrtsd xmm4, xmm6",
        "sqrtsd xmm13, xmm15",
        "ucomisd xmm0, xmm1",
        "ucomisd xmm14, xmm15",
        "xorpd xmm0, xmm0",
        "xorpd xmm15, xmm15",
        "movsd xmm0, qword ptr [rsp]",
        "movsd xmm15, qword ptr [r12 - 0x10]",
        "movsd qword ptr [rbp], xmm1",
        "movsd qword ptr [r13 + 0x100], xmm14",
        "addsd xmm0, qword ptr [rsp + 0x8]",
        "subsd xmm15, qword ptr [r12]",
        "mulsd xmm7, qword ptr [rbp]",
        "divsd xmm8, qword ptr [r13 - 0x20]",
        "ucomisd xmm15, qword ptr [rsp + 0x200]",
        "cvtsi2sd xmm0, rax",
        "cvtsi2sd xmm15, r12",
        "cvtsi2sd xmm3, r9d",
        "cvttsd2si rax, xmm0",
        "cvttsd2si r13, xmm15",
        "cvttsd2si r10d, xmm8",
        "movq xmm0, rax",
        "movq xmm15, r11",
        "movq rax, xmm0",
        "movq r12, xmm15",
        "ret",
    ],
    "pr_b3d1_rbp_mem_ops": [
        "lea rax, [rbx + 8*rbp]",
        "lea rbp, [rbp + 8*rbp]",
        "lea r10, [r13 + 4*rbp - 0x8]",
        "lea r12, [r12 + 8*rbp]",
        "lea r13, [r13 + 8*rbp + 0x10]",
        "lea rax, [r12 + 4*r13]",
        "movzx eax, bpl",
        "movzx ebp, bpl",
        "movzx rax, bpl",
        "movsx eax, bpl",
        "movsx rbp, bpl",
        "mov byte ptr [rbp], bpl",
        "sete bpl",
        "call rbp",
        "jmp rbp",
        "mov qword ptr [rbp], -0x80000000",
        "mov qword ptr [rbp + 0x8], 0x7fffffff",
        "mov qword ptr [r12], 0x2a",
        "mov qword ptr [r13], -0x1",
        "mov dword ptr [rbp], 0x80000000",
        "mov dword ptr [r12], 0x80000000",
        "mov word ptr [rbp], 0xffff",
        "mov word ptr [r13], 0xffff",
        "mov byte ptr [rbp], -0x1",
        "mov byte ptr [r12], -0x1",
        "mov byte ptr [r13], -0x1",
        "cmp r11, qword ptr [r10 + 0x8]",
        "cmp rax, qword ptr [rbp]",
        "cmp r12, qword ptr [r12]",
        "cmp r13, qword ptr [r13]",
        "cmp rbx, qword ptr [rsp + 0x10]",
        "cmp rbp, qword ptr [r12]",
        "cmp r12, qword ptr [r13 + 0x8]",
        "sub rcx, qword ptr [r10 + 0x10]",
        "sub rbp, qword ptr [rbp]",
        "sub r12, qword ptr [r12]",
        "sub r13, qword ptr [r13]",
        "sub rax, qword ptr [rsp + 0x8]",
        "sub r12, qword ptr [rbp]",
        "sub r13, qword ptr [r12 + 0x10]",
        "or qword ptr [r10], r11",
        "or qword ptr [rbp], rax",
        "or qword ptr [r12], r12",
        "or qword ptr [r13], r13",
        "or qword ptr [rsp + 0x10], rbx",
        "or qword ptr [r12 + 0x8], r13",
        "or qword ptr [r13], rbp",
        "or qword ptr [r10 + 8*rcx], r11",
        "or qword ptr [rbp + 8*rbx], rax",
        "or qword ptr [r13 + 8*r12], r14",
        "or qword ptr [r12 + 4*r13 + 0x10], r15",
        "or qword ptr [rsp + 2*rdx + 0x100], rdi",
        "or qword ptr [r8 + r9 - 0x8], rbp",
        "ret",
    ],
}


def parse_objdump(text):
    """Parse llvm-objdump -dr --x86-asm-syntax=intel output by function symbol,
    preserving exact hex offsets for both instructions and relocations."""
    sections = {}
    current = None
    for raw_line in text.splitlines():
        m_sym = re.match(r"^[0-9a-f]+ <([^>]+)>:$", raw_line.strip())
        if m_sym:
            current = m_sym.group(1)
            sections[current] = []
            continue
        if current is None:
            continue
        m_rel = re.match(r"^\s*([0-9a-f]+):\s+((?:R_X86_64_|IMAGE_REL_AMD64_)\S+)\s+(.+)$", raw_line)
        if m_rel:
            r_addr = int(m_rel.group(1), 16)
            r_type = m_rel.group(2)
            r_target = " ".join(m_rel.group(3).strip().split())
            sections[current].append(("reloc", (r_addr, r_type, r_target)))
        elif "\t" in raw_line:
            m_addr = re.match(r"^\s*([0-9a-f]+):", raw_line)
            if not m_addr:
                continue
            addr = int(m_addr.group(1), 16)
            parts = raw_line.split("\t")
            body = " ".join(parts[1:])
            if "#" in body:
                body = body.split("#", 1)[0]
            insn = " ".join(body.strip().split())
            if insn:
                sections[current].append(("insn", (addr, insn)))
    return sections


def parse_branch_target(insn):
    """Extract the exact numeric target address from an Intel branch/call insn."""
    m = re.match(r"^(?:j[a-z]+|call)\s+0x([0-9a-f]+)\b", insn)
    assert m, f"could not parse numeric branch target from {insn!r}"
    return int(m.group(1), 16)


def verify_disassembly(disasm_text):
    parsed = parse_objdump(disasm_text)
    total_insns = 0

    # Check every deterministic non-branch group instruction-for-instruction.
    for group, expected in EXPECTED_INTEL.items():
        assert group in parsed, f"missing symbol {group} in llvm-objdump output"
        actual = [val[1] for kind, val in parsed[group] if kind == "insn"]
        # Strip trailing alignment NOPs added between functions.
        while len(actual) > len(expected) and actual[-1] == "nop":
            actual.pop()
        if actual != expected:
            for idx, (a, e) in enumerate(zip(actual, expected)):
                if a != e:
                    raise AssertionError(
                        f"{group}[{idx}] mismatch:\n  actual:   {a!r}\n  expected: {e!r}"
                    )
            raise AssertionError(
                f"{group} length mismatch: actual={len(actual)} expected={len(expected)}\n"
                f"actual={actual}\nexpected={expected}"
            )
        total_insns += len(actual)

    # Check branches_and_relocs: exact numeric jump targets + exact relocation offsets/types/symbols/addends.
    assert "branches_and_relocs" in parsed
    b_entries = parsed["branches_and_relocs"]
    b_insns = [val for kind, val in b_entries if kind == "insn"]
    b_relocs = [val for kind, val in b_entries if kind == "reloc"]
    while len(b_insns) > 12 and b_insns[-1][1] == "nop":
        b_insns.pop()
    assert len(b_insns) == 12, f"unexpected branches_and_relocs count: {len(b_insns)}"

    assert b_insns[0][1] == "cmp rax, 0x0", b_insns[0]
    assert b_insns[1][1].startswith("je "), b_insns[1]
    assert b_insns[2][1].startswith("jl "), b_insns[2]
    assert b_insns[3][1].startswith("ja "), b_insns[3]
    assert b_insns[4][1] == "lea r10, [rip]", b_insns[4]
    assert b_insns[5][1] == "mov r11, qword ptr [rip]", b_insns[5]
    assert b_insns[6][1].startswith("call "), b_insns[6]
    assert b_insns[7][1].startswith("jmp "), b_insns[7]
    assert b_insns[8][1] == "sub rax, 0x1", b_insns[8]
    assert b_insns[9][1].startswith("jne "), b_insns[9]
    assert b_insns[10][1].startswith("jmp "), b_insns[10]
    assert b_insns[11][1] == "ret", b_insns[11]

    label0_addr = b_insns[0][0]
    label1_addr = b_insns[8][0]
    label2_addr = b_insns[11][0]
    assert parse_branch_target(b_insns[1][1]) == label2_addr, (b_insns[1], hex(label2_addr))
    assert parse_branch_target(b_insns[2][1]) == label1_addr, (b_insns[2], hex(label1_addr))
    assert parse_branch_target(b_insns[3][1]) == label2_addr, (b_insns[3], hex(label2_addr))
    assert parse_branch_target(b_insns[7][1]) == label2_addr, (b_insns[7], hex(label2_addr))
    assert parse_branch_target(b_insns[9][1]) == label0_addr, (b_insns[9], hex(label0_addr))

    # Assert exact numeric relocation offsets (inst_addr + disp_off), types, symbols, and addends.
    expected_relocs = [
        (b_insns[4][0] + 3, "R_X86_64_PC32", "mlf_nursery_fast-0x4"),
        (b_insns[5][0] + 3, "R_X86_64_REX_GOTPCRELX", "external_global-0x4"),
        (b_insns[6][0] + 1, "R_X86_64_PLT32", "external_callee-0x4"),
        (b_insns[10][0] + 1, "R_X86_64_PLT32", "tail_target-0x4"),
    ]
    assert b_relocs == expected_relocs, f"relocs mismatch:\n  actual:   {b_relocs}\n  expected: {expected_relocs}"
    total_insns += len(b_insns)

    # Ensure zero unknown/invalid decodings anywhere.
    assert "<unknown>" not in disasm_text and "(bad)" not in disasm_text
    return total_insns


def run(ghc, objdump, work):
    if not __debug__:
        raise SystemExit("run with Python assertions enabled")
    ver = subprocess.run([objdump, "--version"], capture_output=True, text=True, encoding="utf-8", check=True)
    ver_line = next((l.strip() for l in ver.stdout.splitlines() if l.strip()), objdump)
    print(f"Using objdump: {objdump} ({ver_line})")
    build = work / "build"
    build.mkdir()
    host = build / ("x86_64-encode-oracle.exe" if platform.system() == "Windows" else "x86_64-encode-oracle")
    include = [
        "-i" + str(ROOT / "libraries" / pkg)
        for pkg in ("mlf-foundation", "mlf-llvm")
    ]
    # Precompile C support objects into this private build dir so parallel GHC
    # runs never race on shared source-tree host.o(.tmp) / supervisor.o(.tmp).
    host_obj = build / "host.o"
    supervisor_obj = build / "mlf_process_supervisor.o"
    for c_src, c_obj in (
        (ROOT / "host/ghc/cbits/host.c", host_obj),
        (ROOT / "runtime/mlf_process_supervisor.c", supervisor_obj),
    ):
        subprocess.run(
            [ghc, "-c", "-I" + str(ROOT / "runtime"), str(c_src), "-o", str(c_obj)],
            cwd=build,
            check=True,
        )
    subprocess.run(
        [
            ghc,
            "--make",
            "-j1",
            "-O0",
            "-v0",
            "-Werror=incomplete-patterns",
            "-Werror=incomplete-uni-patterns",
            "-Wno-deprecations",
            "-Wno-star-is-type",
            "-i" + str(ROOT / "host/ghc"),
            "-i" + str(HERE),
            *include,
            "-outputdir",
            build,
            "-I" + str(ROOT / "runtime"),
            HERE / "Main.hs",
            host_obj,
            supervisor_obj,
            "-o",
            host,
        ],
        cwd=build,
        check=True,
    )

    out_dir = work / "out"
    out_dir.mkdir()
    subprocess.run([host], cwd=out_dir, check=True)

    def load_groups(path):
        loaded = []
        for line in path.read_text(encoding="utf-8").splitlines():
            if not line.strip():
                continue
            name, hex_bytes, reloc_str = line.split("|")
            raw_bytes = bytes.fromhex(hex_bytes)
            fixups = []
            if reloc_str:
                for item in reloc_str.split(","):
                    off_s, kind, sym = item.split(":")
                    fixups.append((int(off_s), kind, sym))
            loaded.append((name, raw_bytes, fixups))
        return loaded

    groups = load_groups(out_dir / "cases.txt")
    obj_path = out_dir / "x86_64_encode_oracle.o"
    obj_path.write_bytes(build_elf64_object(groups))

    res = subprocess.run(
        [objdump, "-dr", "--x86-asm-syntax=intel", str(obj_path)],
        capture_output=True,
        text=True,
        encoding="utf-8",
        check=True,
    )
    disasm_path = out_dir / "llvm-objdump.txt"
    disasm_path.write_text(res.stdout, encoding="utf-8")

    total = verify_disassembly(res.stdout)

    pipe_groups = load_groups(out_dir / "pipeline.txt")
    pipe_obj_path = out_dir / "x86_64_pipeline.o"
    pipe_obj_path.write_bytes(build_elf64_object(pipe_groups))
    pipe_res = subprocess.run(
        [objdump, "-dr", "--x86-asm-syntax=intel", str(pipe_obj_path)],
        capture_output=True,
        text=True,
        encoding="utf-8",
        check=True,
    )
    pipe_disasm_path = out_dir / "llvm-objdump-pipeline.txt"
    pipe_disasm_path.write_text(pipe_res.stdout, encoding="utf-8")
    assert "<unknown>" not in pipe_res.stdout and "(bad)" not in pipe_res.stdout
    pipe_parsed = parse_objdump(pipe_res.stdout)
    assert len(pipe_parsed) == len(pipe_groups)
    # Disassemble the emitted bytes independently of the positioning pass.
    # Exclude alignment NOPs and external jumps with a relocation.
    short_jumps = 0
    for sym, code, fixups in pipe_groups:
        instructions = [row for kind, row in pipe_parsed[sym] if kind == "insn"]
        start = instructions[0][0]
        offsets = {pc for pc, _ in instructions if pc < start + len(code)}
        relocated = {start + offset for offset, _, _ in fixups}
        for pc, insn in instructions:
            if not re.match(r"j[a-z]+ 0x", insn) or pc + 1 in relocated:
                continue
            target = parse_branch_target(insn)
            assert target in offsets, (sym, hex(pc), insn, "not a local instruction boundary")
            opcode = code[pc - start]
            if opcode == 0xeb or 0x70 <= opcode <= 0x7f:
                short_jumps += 1
                assert -128 <= target - (pc + 2) <= 127
    assert short_jumps, "no short jumps in the lowered pipeline"
    # Verify strict x86-64-v2 mnemonic whitelist (no AVX/BMI/BMI2) and Win64
    # non-volatile XMM6..XMM15 isolation across ALL lowered pipeline functions.
    win64_nonvol_xmm = re.compile(r"\bxmm(?:[6-9]|1[0-5])\b")
    pipe_insns = 0
    for sym, entries in pipe_parsed.items():
        for kind, val in entries:
            if kind == "insn":
                _, insn = val
                pipe_insns += 1
                mnem = insn.split()[0]
                assert mnem in ALLOWED_V2_MNEMONICS, f"non-v2 or unexpected instruction {insn!r} in {sym}"
                if sym.startswith("win64_"):
                    assert not win64_nonvol_xmm.search(insn), f"Win64 touched non-volatile XMM in {sym}: {insn!r}"

    # Spot-check independent LFOEq / LFOLt sequences and true tail jump.
    for prefix in ("sysv_", "win64_"):
        oeq_insns = [v[1] for k, v in pipe_parsed[prefix + "float_oeq"] if k == "insn"]
        assert any("ucomisd" in s for s in oeq_insns) and any("setnp" in s for s in oeq_insns) and any("sete" in s for s in oeq_insns), oeq_insns
        olt_insns = [v[1] for k, v in pipe_parsed[prefix + "float_olt"] if k == "insn"]
        assert any("ucomisd xmm1, xmm0" in s for s in olt_insns) and any("seta" in s for s in olt_insns), olt_insns
        tail_true_insns = [v[1] for k, v in pipe_parsed[prefix + "tail_stack_true"] if k == "insn"]
        assert any(s.startswith("jmp ") for s in tail_true_insns) and not any(s.startswith("call ") for s in tail_true_insns), tail_true_insns
        tail_fb_insns = [v[1] for k, v in pipe_parsed[prefix + "tail_stack_fallback"] if k == "insn"]
        assert any(s.startswith("call ") for s in tail_fb_insns), tail_fb_insns

    # Verify real ELF.hs EM_X86_64 object (P2-8 GOT MOV rewrite, zero $x, data relocs, v2-only).
    real_elf_path = out_dir / "elf_real.o"
    real_elf_bytes = real_elf_path.read_bytes()
    verify_real_elf(real_elf_bytes, real_elf_path, objdump, out_dir / "llvm-objdump-elf-real.txt")

    verify_elf_retention(out_dir)

    # Verify real COFF.hs AMD64 object (no GOT rewrite, no -4 addend, Win64 ___chkstk_ms probes, v2-only).
    real_coff_path = out_dir / "coff_real.obj"
    real_coff_bytes = real_coff_path.read_bytes()
    readobj = find_readobj(objdump)
    verify_real_coff(real_coff_bytes, real_coff_path, objdump, readobj, out_dir / "llvm-objdump-coff-real.txt")

    print(
        f"PASS: verified {len(groups)} oracle groups ({total} instructions + 4 relocations + layout + rejections), "
        f"{len(pipe_groups)} lowered pipeline functions ({pipe_insns} x86-64-v2 instructions + MachineVerify), "
        f"real ELF.hs EM_X86_64 object ({len(real_elf_bytes)} bytes, GOT rewrite + zero $x), "
        f"and real COFF.hs AMD64 object ({len(real_coff_bytes)} bytes, Win64 ___chkstk_ms + REL32/ADDR64) "
        f"against {objdump}"
    )
    print(f"Object: {obj_path}")
    print(f"Disassembly: {disasm_path}")
    print(f"Pipeline object: {pipe_obj_path}")
    print(f"Pipeline disassembly: {pipe_disasm_path}")
    print(f"Real ELF object: {real_elf_path}")
    print(f"Real ELF disassembly: {out_dir / 'llvm-objdump-elf-real.txt'}")
    print(f"Real COFF object: {real_coff_path}")
    print(f"Real COFF disassembly: {out_dir / 'llvm-objdump-coff-real.txt'}")


def expand_compact_regs(abi, compact):
    if compact == 0:
        return 0
    if abi == 1:  # MLF_SM_ABI_SYSV64
        bits = (3, 5, 12, 13, 14, 15)
        return sum((1 << bits[i]) for i in range(6) if (compact >> i) & 1)
    if abi == 2:  # MLF_SM_ABI_WIN64
        bits = (3, 5, 6, 7, 12, 13, 14, 15)
        return sum((1 << bits[i]) for i in range(8) if (compact >> i) & 1)
    return compact


def usable_frame_bytes(frame, saved, flags):
    count = bin(saved).count("1")
    if flags & 2:
        reserved = 16 * (1 + (count + 1) // 2)
    else:
        reserved = 8 * (1 + (flags & 1) + count)
    assert frame >= reserved
    return frame - reserved


def decode_msm1_stackmap(sm_bytes, fn_relocs, expected_abi, parsed_objdump):
    assert len(sm_bytes) >= 32 and len(sm_bytes) % 8 == 0, len(sm_bytes)
    magic, version, target_abi, fn_cnt, site_cnt, pool_bytes, unit_bytes, reserved = struct.unpack_from("<IHHIIIIQ", sm_bytes, 0)
    assert magic == 0x4D534D31, hex(magic)
    assert (version, target_abi) == (1, expected_abi), (version, target_abi, expected_abi)
    assert reserved == 0, reserved
    assert pool_bytes % 8 == 0 and unit_bytes == len(sm_bytes) and unit_bytes % 8 == 0
    assert unit_bytes == 32 + fn_cnt * 24 + site_cnt * 8 + pool_bytes

    sites_off = 32 + fn_cnt * 24
    pool_off = sites_off + site_cnt * 8
    decoded = {}
    for i in range(fn_cnt):
        pos = 32 + i * 24
        fn_addr, fn_size, frame_and_fl, saved_mask, scnt, site_first = struct.unpack_from("<QIIHHI", sm_bytes, pos)
        assert fn_addr == 0, fn_addr
        assert pos in fn_relocs, f"missing fn_addr relocation at offset {pos}"
        fname = fn_relocs[pos]
        fn_flags = (frame_and_fl >> 24) & 0xFF
        frame_bytes = frame_and_fl & 0x00FFFFFF
        sites = []
        prev_ret = 0
        for j in range(scnt):
            spos = sites_off + (site_first + j) * 8
            w0, w1 = struct.unpack_from("<II", sm_bytes, spos)
            ret_off = w0 & 0x00FFFFFF
            site_flags = (w0 >> 24) & 0xFF
            is_ov = bool(site_flags & 0x01)
            is_tr = bool(site_flags & 0x02)
            assert 0 < ret_off <= fn_size and ret_off > prev_ret, (fname, ret_off, prev_ret, fn_size)
            prev_ret = ret_off
            if is_ov:
                assert (w1 & 3) == 0 and w1 + 12 <= pool_bytes, (fname, w1, pool_bytes)
                p = pool_off + w1
                gc_rm, ptr_rm, gc_words, ptr_words, base_w = struct.unpack_from("<HHHHI", sm_bytes, p)
                cur = p + 12
                eff_frame, eff_saved, eff_flags = frame_bytes, saved_mask, fn_flags
                if is_tr:
                    tr_frame, tr_saved, tr_flags = struct.unpack_from("<IHH", sm_bytes, cur)
                    cur += 8
                    eff_frame, eff_saved, eff_flags = tr_frame, tr_saved, fn_flags | tr_flags
                assert eff_frame > 0 and eff_frame % 16 == 0, (fname, eff_frame)
                gc_bm = struct.unpack_from(f"<{gc_words}I", sm_bytes, cur)
                ptr_bm = struct.unpack_from(f"<{ptr_words}I", sm_bytes, cur + 4 * gc_words)
                gc_slots = [base_w + wi * 32 + b for wi, word in enumerate(gc_bm) for b in range(32) if (word >> b) & 1]
                ptr_slots = [base_w + wi * 32 + b for wi, word in enumerate(ptr_bm) for b in range(32) if (word >> b) & 1]
                usable = usable_frame_bytes(eff_frame, eff_saved, eff_flags)
                assert not (gc_rm & ptr_rm) and all(not (g & p) for g, p in zip(gc_bm, ptr_bm)), fname
                assert all(w * 8 < usable for w in gc_slots + ptr_slots), (fname, usable, gc_slots, ptr_slots)
                if ptr_rm != 0 or ptr_slots:
                    assert site_flags & 0x04, (fname, site_flags)
                sites.append((ret_off, eff_frame, eff_saved, is_tr, gc_rm, ptr_rm, gc_slots, ptr_slots))
            else:
                assert not is_tr and (site_flags & 0x04) == 0
                assert frame_bytes > 0 and frame_bytes % 16 == 0, (fname, frame_bytes)
                smask = w1 & 0xFFFF
                base_w = (w1 >> 16) & 0xFF
                gc_rm = expand_compact_regs(target_abi, (w1 >> 24) & 0xFF)
                gc_slots = [base_w + b for b in range(16) if (smask >> b) & 1]
                usable = usable_frame_bytes(frame_bytes, saved_mask, fn_flags)
                assert all(w * 8 < usable for w in gc_slots), (fname, usable, gc_slots)
                sites.append((ret_off, frame_bytes, saved_mask, False, gc_rm, 0, gc_slots, []))
        if target_abi == 2:
            assert saved_mask & ~0xF0C8 == 0, fname
            for _, frame, saved, _, gc, ptr, gc_slots, ptr_slots in sites:
                assert (saved | gc | ptr) & ~0xF0C8 == 0, fname
                assert usable_frame_bytes(frame, saved, 1) >= 32, fname
                assert all(slot >= 4 for slot in gc_slots + ptr_slots), fname
        decoded[fname] = (fn_size, fn_flags, frame_bytes, saved_mask, sites)

        # Cross-check every call site's ret_off 1:1 against llvm-objdump post-call PCs
        # (excluding Win64 prologue ___chkstk_ms probe calls).
        entries = parsed_objdump[fname]
        insns = [val for kind, val in entries if kind == "insn"]
        base_pc = insns[0][0]
        call_ret_offs = []
        for idx, (kind, val) in enumerate(entries):
            if kind == "insn" and val[1].split()[0] == "call":
                is_chkstk = (
                    idx + 1 < len(entries)
                    and entries[idx + 1][0] == "reloc"
                    and entries[idx + 1][1][2].startswith("___chkstk_ms")
                )
                if not is_chkstk:
                    next_pc = None
                    for k2, v2 in entries[idx + 1 :]:
                        if k2 == "insn":
                            next_pc = v2[0]
                            break
                    assert next_pc is not None, (fname, val)
                    call_ret_offs.append(next_pc - base_pc)
        assert [s[0] for s in sites] == call_ret_offs, (fname, [s[0] for s in sites], call_ret_offs)
    return decoded


def stackmap_elf_sections(data, machine):
    assert data[:8] == b"\x7fELF\x02\x01\x01\x03"  # ELFOSABI_GNU for SHF_GNU_RETAIN
    e_type, e_machine, e_version = struct.unpack_from("<HHI", data, 16)
    assert (e_type, e_machine, e_version) == (1, machine, 1), (e_type, e_machine, e_version)
    e_shoff = struct.unpack_from("<Q", data, 40)[0]
    e_shentsize, e_shnum, e_shstrndx = struct.unpack_from("<HHH", data, 58)
    assert (e_shentsize, e_shnum, e_shstrndx) == (64, 13, 10), (e_shentsize, e_shnum, e_shstrndx)

    shdrs = [struct.unpack_from("<IIQQQQIIQQ", data, e_shoff + i * 64) for i in range(e_shnum)]
    shstr_off, shstr_size = shdrs[e_shstrndx][4], shdrs[e_shstrndx][5]
    shstr = data[shstr_off : shstr_off + shstr_size]

    def sh_name(idx):
        off = shdrs[idx][0]
        return shstr[off : shstr.index(b"\0", off)].decode()

    names = [sh_name(i) for i in range(e_shnum)]
    assert names == [
        "", ".text", ".data.rel.ro", ".data", ".note.GNU-stack",
        ".rela.text", ".rela.data.rel.ro", ".rela.data",
        ".symtab", ".strtab", ".shstrtab",
        "mlf_stackmap", ".rela.mlf_stackmap",
    ], names
    assert shdrs[4][2] == 0 and shdrs[4][5] == 0, shdrs[4]
    # The stack map needs SHF_ALLOC | SHF_WRITE | SHF_GNU_RETAIN.
    assert shdrs[11][1] == 1 and shdrs[11][2] == 0x200003 and shdrs[11][8] == 8, shdrs[11]
    assert shdrs[12][1] == 4 and shdrs[12][6] == 8 and shdrs[12][7] == 11, shdrs[12]

    return shdrs


def verify_elf_retention(out_dir):
    # Digests from the pre-retain writers (a31a0344), for a single RET.
    plain = {
        "x86_64": (62, "a2e9d62f7808f4982ed25283879de71537feab02a0640c3a8545759b72101fdb"),
        "aarch64": (183, "87b6fe3fbcfb5fafcd2b547f2eb8e4b945bf59272aec2ed2d6190b99738f95dd"),
    }
    for arch, (machine, digest) in plain.items():
        leaf = (out_dir / f"plain-{arch}.o").read_bytes()
        assert leaf[7] == 0 and hashlib.sha256(leaf).hexdigest() == digest, arch
        obj = out_dir / f"retain-{arch}.o"
        data = obj.read_bytes()
        sections = stackmap_elf_sections(data, machine)
        start, size = sections[11][4:6]
        assert size >= 32 and struct.unpack_from("<I", data, start)[0] == 0x4D534D31

        if platform.system() != "Linux" or platform.machine() != arch:
            continue
        # Match the runtime's weak references. Disable implicit retention by
        # __start/__stop so a missing SHF_GNU_RETAIN also fails on GNU ld.
        probe = """
#include <stdint.h>
extern const char __start_mlf_stackmap[] __attribute__((weak));
extern const char __stop_mlf_stackmap[] __attribute__((weak));
int main(void) {
    uintptr_t lo = (uintptr_t)__start_mlf_stackmap;
    uintptr_t hi = (uintptr_t)__stop_mlf_stackmap;
    return !(lo && hi > lo && hi - lo == EXPECTED_BYTES);
}
"""
        cc = shutil.which("clang") or "cc"
        linkers = [ld for ld in ("bfd", "lld") if shutil.which("ld." + ld)]
        for ld in linkers or [None]:
            exe = out_dir / f"retain-{ld or 'default'}"
            select = [f"-fuse-ld={ld}"] if ld else []
            subprocess.run(
                [cc, *select, "-Wl,--gc-sections,-z,start-stop-gc", obj,
                 f"-DEXPECTED_BYTES={size}", "-x", "c", "-", "-o", exe],
                input=probe, text=True, check=True,
            )
            subprocess.run([exe], check=True)
            print(f"PASS {exe.name}: {size} bytes of mlf_stackmap after --gc-sections")


def verify_real_elf(data, path, objdump, disasm_out):
    shdrs = stackmap_elf_sections(data, 62)
    assert shdrs[1][8] == 16, shdrs[1]
    sym_off, sym_size, _, sym_info = shdrs[8][4], shdrs[8][5], shdrs[8][6], shdrs[8][7]
    str_off, str_size = shdrs[9][4], shdrs[9][5]
    strtab = data[str_off : str_off + str_size]
    syms = []
    for i in range(sym_size // 24):
        st_name, st_info, st_other, st_shndx, st_val, st_sz = struct.unpack_from("<IBBHQQ", data, sym_off + i * 24)
        sname = strtab[st_name : strtab.index(b"\0", st_name)].decode()
        syms.append((sname, st_info, st_shndx, st_val))
    # Zero AAELF64 "$x" mapping symbols on x86_64!
    assert all(s[0] != "$x" for s in syms), syms
    assert all(not s[0].startswith("_") for s in syms[1:]), syms
    # All STB_LOCAL symbols precede STB_GLOBAL, matching sh_info.
    for idx, (sname, st_info, _, _) in enumerate(syms):
        if idx == 0:
            assert sname == "" and st_info == 0
        elif idx < sym_info:
            assert (st_info >> 4) == 0, f"expected STB_LOCAL at {idx}: {sname}"
        else:
            assert (st_info >> 4) == 1, f"expected STB_GLOBAL at {idx}: {sname}"

    # Verify .data.rel.ro and .data pointer slots are zeroed and RELA carries signed addends.
    ro_off, ro_size = shdrs[2][4], shdrs[2][5]
    rw_off, rw_size = shdrs[3][4], shdrs[3][5]
    assert ro_size == 24 and data[ro_off : ro_off + 24] == b"\x00" * 24
    assert rw_size == 16 and data[rw_off : rw_off + 8] == b"\x00" * 8
    assert struct.unpack_from("<Q", data, rw_off + 8)[0] == 0x1122334455667788

    def read_relas(sh_idx):
        off, size = shdrs[sh_idx][4], shdrs[sh_idx][5]
        out = []
        for i in range(size // 24):
            r_off, r_info, r_add = struct.unpack_from("<QQq", data, off + i * 24)
            out.append((r_off, r_info & 0xFFFFFFFF, syms[r_info >> 32][0], r_add))
        return out

    ro_relas = set(read_relas(6))
    assert ro_relas == {
        (0, 1, "exported_fn", -16),
        (8, 1, "local_helper", 8),
        (16, 1, "ext_data", 0),
    }, ro_relas
    rw_relas = set(read_relas(7))
    assert rw_relas == {(0, 1, "local_ro", 0)}, rw_relas

    # Verify P2-8 opcode rewrite directly in .text bytes:
    # local_helper at +0:  48 8d 05 00000000 (lea rax, local_ro)
    #                 +7:  4c 8b 15 00000000 (MOV r10, ext_data@GOTPCREL -- rewritten from 8d -> 8b!)
    # exported_fn  at +20: 48 8d 3d 00000000 (lea rdi, exported_ro)
    #                 +27: 4c 8b 25 00000000 (MOV r12, ext_data_hi@GOTPCREL -- rewritten from 8d -> 8b!)
    text_off = shdrs[1][4]
    assert data[text_off : text_off + 7] == bytes.fromhex("488d0500000000")
    assert data[text_off + 7 : text_off + 14] == bytes.fromhex("4c8b1500000000")
    assert data[text_off + 20 : text_off + 27] == bytes.fromhex("488d3d00000000")
    assert data[text_off + 27 : text_off + 34] == bytes.fromhex("4c8b2500000000")

    # Disassemble with llvm-objdump -dr and assert exact mnemonics + relocations + v2-only!
    res = subprocess.run(
        [objdump, "-dr", "--x86-asm-syntax=intel", str(path)],
        capture_output=True,
        text=True,
        encoding="utf-8",
        check=True,
    )
    disasm_out.write_text(res.stdout, encoding="utf-8")
    assert "<unknown>" not in res.stdout and "(bad)" not in res.stdout
    parsed = parse_objdump(res.stdout)
    assert {"local_helper", "exported_fn", "mlf.parts.pair", "call_priv_dual", "mlf.parts.gc_f", "call_priv_dual_ff", "bump_batch", "rbp_got"} <= set(parsed)

    lh_insns = [v[1] for k, v in parsed["local_helper"] if k == "insn"]
    lh_relocs = [(v[1], v[2]) for k, v in parsed["local_helper"] if k == "reloc"]
    assert lh_insns[0].startswith("lea rax, [rip") and lh_insns[1].startswith("mov r10, qword ptr [rip"), lh_insns
    assert lh_relocs == [
        ("R_X86_64_PC32", "local_ro-0x4"),
        ("R_X86_64_REX_GOTPCRELX", "ext_data-0x4"),
        ("R_X86_64_PLT32", "exported_fn-0x4"),
    ], lh_relocs

    ef_insns = [v[1] for k, v in parsed["exported_fn"] if k == "insn"]
    ef_relocs = [(v[1], v[2]) for k, v in parsed["exported_fn"] if k == "reloc"]
    assert ef_insns[0].startswith("lea rdi, [rip") and ef_insns[1].startswith("mov r12, qword ptr [rip"), ef_insns
    assert ef_relocs == [
        ("R_X86_64_PC32", "exported_ro-0x4"),
        ("R_X86_64_REX_GOTPCRELX", "ext_data_hi-0x4"),
        ("R_X86_64_PLT32", "ext_tail-0x4"),
    ], ef_relocs

    bump_insns = [v[1] for k, v in parsed["bump_batch"] if k == "insn"]
    bump_relocs = [(v[1], v[2]) for k, v in parsed["bump_batch"] if k == "reloc"]
    assert any(s.startswith("mov r10, qword ptr [rip") for s in bump_insns), bump_insns
    assert ("R_X86_64_REX_GOTPCRELX", "mlf_nursery_fast-0x4") in bump_relocs, bump_relocs

    rbp_insns = [v[1] for k, v in parsed["rbp_got"] if k == "insn"]
    rbp_relocs = [(v[1], v[2]) for k, v in parsed["rbp_got"] if k == "reloc"]
    assert len(rbp_insns) == 2 and rbp_insns[0].startswith("mov rbp, qword ptr [rip") and rbp_insns[1] == "ret", rbp_insns
    assert rbp_relocs == [("R_X86_64_REX_GOTPCRELX", "ext_rbp_sym-0x4")], rbp_relocs

    for sym, entries in parsed.items():
        for kind, val in entries:
            if kind == "insn":
                mnem = val[1].split()[0]
                assert mnem in ALLOWED_V2_MNEMONICS, f"non-v2 or unexpected instruction {val[1]!r} in {sym}"

    # Verify MSM1 mlf_stackmap section against llvm-objdump call sites 1:1.
    sm_off, sm_size = shdrs[11][4], shdrs[11][5]
    sm_relas = read_relas(12)
    assert all(r_type == 1 and r_add == 0 for _, r_type, _, r_add in sm_relas), sm_relas
    sm_fn_relocs = {r_off: sname for r_off, _, sname, _ in sm_relas}
    decoded_elf_sm = decode_msm1_stackmap(data[sm_off : sm_off + sm_size], sm_fn_relocs, 1, parsed)
    assert {"call_priv_dual", "call_priv_dual_ff"} <= set(decoded_elf_sm), decoded_elf_sm
    # At the second call site (mlf_gc_collect) of call_priv_dual_ff, only LGc (not LF64) is a GC root.
    elf_ff_sites = decoded_elf_sm["call_priv_dual_ff"][4]
    assert len(elf_ff_sites) == 2, elf_ff_sites
    _, _, _, _, gc_rm, ptr_rm, gc_slots, ptr_slots = elf_ff_sites[1]
    assert bin(gc_rm).count("1") + len(gc_slots) == 1 and ptr_rm == 0 and not ptr_slots, elf_ff_sites[1]


def find_readobj(objdump):
    sibling = Path(objdump).with_name(Path(objdump).name.replace("objdump", "readobj"))
    if sibling.is_file():
        return str(sibling)
    for name in ("llvm-readobj", "llvm-readobj-18", "llvm-readobj-19", "llvm-readobj-20"):
        found = shutil.which(name)
        if found:
            return found
    return None


def verify_real_coff(data, path, objdump, readobj, disasm_out):
    machine, nsecs, _ts, sym_off, nsyms, opt_sz, _chars = struct.unpack_from("<HHIIIHH", data, 0)
    assert (machine, nsecs, opt_sz) == (0x8664, 4, 0), (hex(machine), nsecs, opt_sz)
    sec_names = []
    sec_info = {}
    for i in range(nsecs):
        p = 20 + i * 40
        sname = data[p : p + 8].split(b"\0", 1)[0].decode()
        raw_sz, raw_off, rel_off, _ln, nrel, _nln, schars = struct.unpack_from("<IIIIHHI", data, p + 16)
        sec_names.append(sname)
        sec_info[sname] = (raw_sz, raw_off, rel_off, nrel, schars)
    assert sec_names == [".text", ".rdata", ".data", ".mlfsm$m"], sec_names
    assert sec_info[".mlfsm$m"][4] == 0x40400040, hex(sec_info[".mlfsm$m"][4])

    # Verify .rdata and .data inline signed addends (-16, +8, 0) and Word64 literal.
    ro_sz, ro_off, _, ro_nrel, _ = sec_info[".rdata"]
    rw_sz, rw_off, _, rw_nrel, _ = sec_info[".data"]
    assert (ro_sz, ro_nrel) == (24, 3), sec_info[".rdata"]
    assert (rw_sz, rw_nrel) == (16, 1), sec_info[".data"]
    assert struct.unpack_from("<qqq", data, ro_off) == (-16, 8, 0)
    assert struct.unpack_from("<qQ", data, rw_off) == (0, 0x1122334455667788)

    # Verify NO ELF GOT rewrite on COFF64: both local & external LEA stay 0x8d with inline 0 disp32!
    text_off = sec_info[".text"][1]
    assert data[text_off : text_off + 7] == bytes.fromhex("488d0500000000")
    assert data[text_off + 7 : text_off + 14] == bytes.fromhex("4c8d1500000000")
    assert data[text_off + 20 : text_off + 27] == bytes.fromhex("488d0d00000000")
    assert data[text_off + 27 : text_off + 34] == bytes.fromhex("4c8d2500000000")

    res = subprocess.run(
        [objdump, "-dr", "--x86-asm-syntax=intel", str(path)],
        capture_output=True,
        text=True,
        encoding="utf-8",
        check=True,
    )
    disasm_out.write_text(res.stdout, encoding="utf-8")
    assert "<unknown>" not in res.stdout and "(bad)" not in res.stdout
    parsed = parse_objdump(res.stdout)
    expected_syms = {
        "local_helper",
        "exported_fn",
        "mlf.parts.pair",
        "call_priv_dual",
        "mlf.parts.gc_f",
        "call_priv_dual_ff",
        "bump_batch",
        "win64_frame_4088",
        "win64_frame_4096",
        "win64_frame_8200",
        "win64_frame_16392",
    }
    assert expected_syms <= set(parsed), sorted(parsed)

    # Verify COFF64 relocations have NO -4 addend and NO GOT rewrite.
    lh_insns = [v[1] for k, v in parsed["local_helper"] if k == "insn"]
    lh_relocs = [(v[1], v[2]) for k, v in parsed["local_helper"] if k == "reloc"]
    assert lh_insns[0].startswith("lea rax, [rip") and lh_insns[1].startswith("lea r10, [rip"), lh_insns
    assert lh_relocs == [
        ("IMAGE_REL_AMD64_REL32", "local_ro"),
        ("IMAGE_REL_AMD64_REL32", "ext_data"),
        ("IMAGE_REL_AMD64_REL32", "exported_fn"),
    ], lh_relocs

    bump_insns = [v[1] for k, v in parsed["bump_batch"] if k == "insn"]
    bump_relocs = [(v[1], v[2]) for k, v in parsed["bump_batch"] if k == "reloc"]
    assert any(s.startswith("lea r10, [rip") for s in bump_insns), bump_insns
    assert ("IMAGE_REL_AMD64_REL32", "mlf_nursery_fast") in bump_relocs, bump_relocs

    # Verify Win64 stack probe thresholds: 4088 has NO ___chkstk_ms; 4096/8200/16392 DO probe!
    f4088_relocs = [v[2] for k, v in parsed["win64_frame_4088"] if k == "reloc"]
    assert "___chkstk_ms" not in f4088_relocs, f4088_relocs
    f4088_insns = [v[1] for k, v in parsed["win64_frame_4088"] if k == "insn"]
    assert any(s == "sub rsp, 0xff8" or s == "sub rsp, 4088" for s in f4088_insns), f4088_insns

    for n, hx in ((4096, "0x1000"), (8200, "0x2008"), (16392, "0x4008")):
        fname = f"win64_frame_{n}"
        insns = [v[1] for k, v in parsed[fname] if k == "insn"]
        relocs = [(v[1], v[2]) for k, v in parsed[fname] if k == "reloc"]
        assert ("IMAGE_REL_AMD64_REL32", "___chkstk_ms") in relocs, (fname, relocs)
        assert any(s in (f"mov rax, {hx}", f"mov rax, {n}") for s in insns), (fname, insns)
        assert any(s in (f"sub rsp, {hx}", f"sub rsp, {n}") for s in insns), (fname, insns)

    # Strict v2-only + zero Win64 non-volatile XMM6..XMM15 writes across ALL COFF functions.
    win64_nonvol_xmm = re.compile(r"\bxmm(?:[6-9]|1[0-5])\b")
    for sym, entries in parsed.items():
        for kind, val in entries:
            if kind == "insn":
                mnem = val[1].split()[0]
                assert mnem in ALLOWED_V2_MNEMONICS, f"non-v2 or unexpected instruction {val[1]!r} in COFF {sym}"
                assert not win64_nonvol_xmm.search(val[1]), f"Win64 COFF touched non-volatile XMM in {sym}: {val[1]!r}"

    # Verify MSM1 .mlfsm$m section against llvm-objdump call sites 1:1 (incl. ___chkstk_ms exclusion!).
    strtab_off = sym_off + nsyms * 18
    coff_syms = []
    for i in range(nsyms):
        sp = sym_off + i * 18
        z, so = struct.unpack_from("<II", data, sp)
        if z == 0:
            sname = data[strtab_off + so : data.index(b"\0", strtab_off + so)].decode()
        else:
            sname = data[sp : sp + 8].split(b"\0", 1)[0].decode()
        coff_syms.append(sname)
    sm_sz, sm_off, sm_rel_off, sm_nrel, _ = sec_info[".mlfsm$m"]
    sm_fn_relocs = {}
    for i in range(sm_nrel):
        r_va, r_sym, r_type = struct.unpack_from("<IIH", data, sm_rel_off + i * 10)
        assert r_type == 1, r_type  # IMAGE_REL_AMD64_ADDR64
        sm_fn_relocs[r_va] = coff_syms[r_sym]
    decoded_coff_sm = decode_msm1_stackmap(data[sm_off : sm_off + sm_sz], sm_fn_relocs, 2, parsed)
    assert set(decoded_coff_sm) == {"call_priv_dual", "call_priv_dual_ff", "win64_frame_4096"}, sorted(decoded_coff_sm)
    coff_ff_sites = decoded_coff_sm["call_priv_dual_ff"][4]
    assert len(coff_ff_sites) == 2, coff_ff_sites
    _, _, _, _, c_gc_rm, c_ptr_rm, c_gc_slots, c_ptr_slots = coff_ff_sites[1]
    assert bin(c_gc_rm).count("1") + len(c_gc_slots) == 1 and c_ptr_rm == 0 and not c_ptr_slots, coff_ff_sites[1]
    assert len(decoded_coff_sm["win64_frame_4096"][4]) == 1 and len(decoded_coff_sm["win64_frame_4096"][4][0][7]) == 508

    if readobj:
        ro = subprocess.run(
            [readobj, "--file-header", "--sections", "--relocations", "--symbols", str(path)],
            capture_output=True,
            text=True,
            encoding="utf-8",
            check=True,
        )
        assert "IMAGE_FILE_MACHINE_AMD64" in ro.stdout
        assert "IMAGE_REL_AMD64_REL32" in ro.stdout
        assert "IMAGE_REL_AMD64_ADDR64" in ro.stdout
        assert "___chkstk_ms" in ro.stdout
        assert "Name: $x" not in ro.stdout


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--ghc", default="ghc")
    parser.add_argument("--objdump", default=DEFAULT_OBJDUMP)
    parser.add_argument("--output", type=Path, help="preserve output artifacts in this directory")
    args = parser.parse_args()
    if args.output:
        args.output.mkdir(parents=True, exist_ok=True)
        run(args.ghc, args.objdump, args.output.resolve())
    else:
        with tempfile.TemporaryDirectory(prefix="ncg-x86_64-encode-") as tmp:
            run(args.ghc, args.objdump, Path(tmp))
