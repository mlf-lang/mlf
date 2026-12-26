"""Check the compiler, object and link command inventory for direct-object targets.

The offline checks deliberately consume the recorded commands, including any
unexpected ones. Recording only the commands of the claimed producer would
hide an undeclared assembler or Clang fallback.
"""

import hashlib
from pathlib import Path, PurePosixPath, PureWindowsPath
import re
import struct

DIRECT = 'mlf-ncg'
CPP = 'cpp-ncg'
LLVM = 'llvm'
BACKENDS = (LLVM, CPP, DIRECT)
SUPPORTED_TARGETS = ('darwin-arm64', 'linux-arm64', 'linux-x86_64', 'windows-x86_64')
OBJECT_FORMATS = {
    'darwin-arm64': {
        'backend': DIRECT,
        'codegen_id': 'mlf-ncg-darwin-arm64-v1',
        'target': 'darwin-arm64',
        'cpu': 'arm64-generic',
        'layout': 'mach-o-64-le-mh-object-v1',
    },
    'linux-arm64': {
        'backend': DIRECT,
        'codegen_id': 'mlf-ncg-linux-arm64-v1',
        'target': 'linux-arm64',
        'cpu': 'arm64-generic',
        'layout': 'elf-64-le-et-rel-v1',
    },
    'linux-x86_64': {
        'backend': DIRECT,
        'codegen_id': 'mlf-ncg-linux-x86_64-v1',
        'target': 'linux-x86_64',
        'cpu': 'x86-64-v2',
        'layout': 'elf-64-le-et-rel-v1',
    },
    'windows-x86_64': {
        'backend': DIRECT,
        'codegen_id': 'mlf-ncg-windows-x86_64-v1',
        'target': 'windows-x86_64',
        'cpu': 'x86-64-v2',
        'layout': 'coff-64-le-amd64-v1',
    },
}
_TARGET_TRIPLES = {
    'darwin-arm64': 'arm64-apple-macos',
    'linux-arm64': 'aarch64-unknown-linux-gnu',
    'linux-x86_64': 'x86_64-unknown-linux-gnu',
    'windows-x86_64': 'x86_64-pc-windows-gnu',
}
DARWIN_ARM64_TRIPLE_RE = re.compile(
    r'^(arm64|aarch64)-apple-(darwin|macosx|macos)([0-9]+(\.[0-9]+)*)?$'
)
LINUX_ARM64_TRIPLES = frozenset((
    'aarch64-unknown-linux-gnu',
    'aarch64-linux-gnu',
    'aarch64-unknown-linux-musl',
    'aarch64-linux-musl',
    'arm64-unknown-linux-gnu',
    'arm64-linux-gnu',
    'arm64-unknown-linux-musl',
    'arm64-linux-musl',
))
LINUX_X86_64_TRIPLES = frozenset((
    'x86_64-unknown-linux-gnu',
    'x86_64-pc-linux-gnu',
    'x86_64-linux-gnu',
    'x86_64-unknown-linux-musl',
    'x86_64-pc-linux-musl',
    'x86_64-linux-musl',
    'amd64-unknown-linux-gnu',
    'amd64-pc-linux-gnu',
    'amd64-linux-gnu',
    'amd64-unknown-linux-musl',
    'amd64-pc-linux-musl',
    'amd64-linux-musl',
))
WINDOWS_X86_64_TRIPLES = frozenset((
    'x86_64-pc-windows-gnu',
    'x86_64-w64-windows-gnu',
    'x86_64-w64-mingw32',
    'x86_64-unknown-windows-gnu',
    'x86_64-windows-gnu',
    'amd64-pc-windows-gnu',
    'amd64-w64-windows-gnu',
    'amd64-w64-mingw32',
    'amd64-unknown-windows-gnu',
    'amd64-windows-gnu',
))
_ELF_MACHINES = {
    'linux-arm64': 183,
    'linux-x86_64': 62,
}
_COFF_RELOC_WIDTHS = {
    0: 0, 1: 8, 2: 4, 3: 4, 4: 4, 5: 4, 6: 4, 7: 4, 8: 4, 9: 4,
    10: 2, 11: 4, 12: 1, 13: 4, 14: 4, 15: 0, 16: 4,
}
_PROBE_FLAGS = {
    'darwin-arm64': ((), ('-mno-outline',)),
    'linux-arm64': ((),),
    'linux-x86_64': ((), ('-fno-plt', '-march=x86-64-v3')),
    'windows-x86_64': ((), ('-mno-incremental-linker-compatible',)),
}


def host_target(system, machine):
    """Normalize (system, machine) to a supported direct-object target or None."""
    if not isinstance(system, str) or not isinstance(machine, str):
        return None
    pair = (system.lower(), machine.lower())
    if pair in (('darwin', 'arm64'), ('darwin', 'aarch64')):
        return 'darwin-arm64'
    if pair in (('linux', 'aarch64'), ('linux', 'arm64')):
        return 'linux-arm64'
    if pair in (('linux', 'x86_64'), ('linux', 'amd64')):
        return 'linux-x86_64'
    if pair in (('windows', 'x86_64'), ('windows', 'amd64')):
        return 'windows-x86_64'
    return None


def parse_triple(triple):
    """Map an exact target triple (matching Target.hs) to a supported target or None."""
    if not isinstance(triple, str):
        return None
    if DARWIN_ARM64_TRIPLE_RE.match(triple):
        return 'darwin-arm64'
    if triple in LINUX_ARM64_TRIPLES:
        return 'linux-arm64'
    if triple in LINUX_X86_64_TRIPLES:
        return 'linux-x86_64'
    if triple in WINDOWS_X86_64_TRIPLES:
        return 'windows-x86_64'
    return None


def target_triple(target):
    """Return the canonical compiler triple for a supported direct-object target."""
    if target not in _TARGET_TRIPLES:
        raise ValueError(f'unsupported direct target: {target!r}')
    return _TARGET_TRIPLES[target]


def target_args(target):
    """Return the CLI --target flags required for non-default direct targets."""
    triple = target_triple(target)
    return [] if target == 'darwin-arm64' else ['--target', triple]


def backend_name(selected, ncg):
    """Resolve the legacy --ncg option while rejecting contradictory claims."""
    if selected is None:
        return CPP if ncg is not None else LLVM
    if selected not in BACKENDS or (ncg is not None) != (selected == CPP):
        raise ValueError('backend and external --ncg selection disagree')
    return selected


def _require_coff(cond, msg):
    if not cond:
        raise ValueError(msg)


def validate_coff64_structure(name, data, *, strict_ncg=True):
    """Validate PE/COFF64 x86_64 object headers, section bounds, symbols, and relocations."""
    size = len(data)
    _require_coff(size >= 20, f'{name}: truncated COFF header ({size} bytes)')
    machine, nsects, timestamp, sym_off, nsyms, opt_size, chars = struct.unpack_from('<HHIIIHH', data, 0)
    _require_coff(machine == 0x8664, f'{name}: expected AMD64 0x8664, got {machine:#x}')
    _require_coff(nsects > 0 and opt_size == 0, f'{name}: bad nsects={nsects} opt_size={opt_size}')
    if strict_ncg:
        _require_coff(timestamp == 0, f'{name}: non-zero TimeDateStamp {timestamp}')
        _require_coff(chars == 0, f'{name}: unexpected COFF characteristics {chars:#x}')
    header_end = 20 + nsects * 40
    _require_coff(header_end <= size, f'{name}: truncated section table')
    _require_coff(nsyms > 0 and header_end <= sym_off and nsyms <= (size - sym_off) // 18,
                  f'{name}: bad symbol table offset/count')
    str_off = sym_off + nsyms * 18
    _require_coff(size - str_off >= 4, f'{name}: truncated string table size')
    str_size = struct.unpack_from('<I', data, str_off)[0]
    _require_coff(4 <= str_size <= size - str_off, f'{name}: bad string table size {str_size}')
    str_end = str_off + str_size

    ranges = [(sym_off, str_end, 'symtab+strtab')]
    sections = {}
    reloc_tasks = []
    for i in range(nsects):
        off = 20 + i * 40
        raw_name = data[off : off + 8]
        vsize, vaddr, raw_size, raw_off, rela_off, line_off, nrel, nline, sflags = struct.unpack_from(
            '<IIIIIIHHI', data, off + 8
        )
        if raw_name.startswith(b'/'):
            soff_txt = raw_name.rstrip(b'\0')[1:].decode('ascii')
            if strict_ncg:
                _require_coff(bool(re.fullmatch(r'[0-9]+', soff_txt)),
                              f'{name}: non-decimal long section name offset {soff_txt!r}')
            soff = int(soff_txt)
            _require_coff(4 <= soff < str_size, f'{name}: section name offset OOB {soff}')
            nul = data.find(b'\0', str_off + soff, str_end)
            _require_coff(nul != -1, f'{name}: unterminated section name at {soff}')
            sec_name = data[str_off + soff : nul].decode('utf-8')
            if strict_ncg:
                _require_coff(len(sec_name) > 0, f'{name}: empty long section name at offset {soff}')
        else:
            sec_name = raw_name.rstrip(b'\0').decode('ascii')
        if strict_ncg:
            _require_coff(sec_name not in sections, f'{name}: duplicate section {sec_name}')
        sec_key = sec_name if sec_name not in sections else f'{sec_name}#{i + 1}'
        _require_coff(vsize == 0 and vaddr == 0 and line_off == 0 and nline == 0,
                      f'{name}/{sec_key}: non-zero vaddr/line')
        is_code = bool(sflags & 0x20)
        is_init = bool(sflags & 0x40)
        is_uninit = bool(sflags & 0x80)
        ovfl = bool(sflags & 0x01000000)
        _require_coff(not ((is_code or is_init) and is_uninit), f'{name}/{sec_key}: conflicting flags')
        if raw_size > 0 and not (is_uninit and raw_off == 0):
            _require_coff(header_end <= raw_off and raw_size <= size - raw_off,
                          f'{name}/{sec_key}: raw OOB')
            ranges.append((raw_off, raw_off + raw_size, f'{sec_key}.raw'))
        if ovfl:
            _require_coff(nrel == 0xFFFF and header_end <= rela_off <= size - 10,
                          f'{name}/{sec_key}: bad overflow header')
            s_cnt, s_sym, s_ty = struct.unpack_from('<IIH', data, rela_off)
            _require_coff(s_cnt > 65535 and s_sym == 0 and s_ty == 0 and s_cnt <= (size - rela_off) // 10,
                          f'{name}/{sec_key}: bad overflow sentinel {(s_cnt, s_sym, s_ty)}')
            ranges.append((rela_off, rela_off + s_cnt * 10, f'{sec_key}.relocs'))
            actual_relocs = s_cnt - 1
            reloc_tasks.append((sec_key, raw_off, raw_size, rela_off + 10, actual_relocs))
        elif nrel > 0:
            if strict_ncg:
                _require_coff(nrel < 0xFFFF, f'{name}/{sec_key}: 65535 relocations require IMAGE_SCN_LNK_NRELOC_OVFL')
            _require_coff(header_end <= rela_off and nrel <= (size - rela_off) // 10,
                          f'{name}/{sec_key}: relocs OOB')
            ranges.append((rela_off, rela_off + nrel * 10, f'{sec_key}.relocs'))
            actual_relocs = nrel
            reloc_tasks.append((sec_key, raw_off, raw_size, rela_off, actual_relocs))
        else:
            _require_coff(rela_off == 0, f'{name}/{sec_key}: non-zero rela_off on 0 relocs')
            actual_relocs = 0
        sections[sec_key] = {
            'raw_size': raw_size,
            'relocs': actual_relocs,
            'overflow': ovfl,
            'reloc_types': {},
        }

    ranges.sort(key=lambda r: r[0])
    prev_end = header_end
    for start, end, label in ranges:
        _require_coff(prev_end <= start < end <= size,
                      f'{name}: overlapping range {label} ({start}, {end}) vs {prev_end}')
        prev_end = end

    aux_slots = set()
    idx = 0
    while idx < nsyms:
        p = sym_off + idx * 18
        zero, name_off = struct.unpack_from('<II', data, p)
        sec_num = struct.unpack_from('<H', data, p + 12)[0]
        naux = data[p + 17]
        _require_coff(sec_num <= nsects or sec_num in (65534, 65535),
                      f'{name}: bad sym {idx} sec_num {sec_num}')
        _require_coff(idx + 1 + naux <= nsyms, f'{name}: sym {idx} aux overflow')
        if zero == 0:
            _require_coff(4 <= name_off < str_size and data.find(b'\0', str_off + name_off, str_end) != -1,
                          f'{name}: sym {idx} long name OOB {name_off}')
        for a in range(idx + 1, idx + 1 + naux):
            aux_slots.add(a)
        idx += 1 + naux

    total_relocs = 0
    rel32_zero_checked = 0
    for sec_name, raw_off, raw_size, base, count in reloc_tasks:
        _require_coff(raw_size > 0, f'{name}/{sec_name}: relocs on empty section')
        type_counts = {}
        for j in range(count):
            r_va, r_sym, r_ty = struct.unpack_from('<IIH', data, base + j * 10)
            _require_coff(r_ty in _COFF_RELOC_WIDTHS, f'{name}/{sec_name}: unsupported reloc type {r_ty}')
            _require_coff(0 <= r_sym < nsyms and r_sym not in aux_slots,
                          f'{name}/{sec_name}: bad reloc sym {r_sym}')
            w = _COFF_RELOC_WIDTHS[r_ty]
            if w == 0:
                _require_coff(0 <= r_va <= raw_size, f'{name}/{sec_name}: zero-width reloc OOB {r_va}')
            else:
                _require_coff(0 <= r_va < raw_size and w <= raw_size - r_va,
                              f'{name}/{sec_name}: reloc field OOB va={r_va} width={w} raw={raw_size}')
            if strict_ncg:
                _require_coff(r_ty in (1, 4), f'{name}/{sec_name}: unexpected NCG COFF reloc type {r_ty}')
                if r_ty == 4:
                    inline = data[raw_off + r_va : raw_off + r_va + 4]
                    _require_coff(inline == b'\x00\x00\x00\x00',
                                  f'{name}/{sec_name}: non-zero inline REL32 addend {inline.hex()} at va={r_va:#x}')
                    rel32_zero_checked += 1
            key = str(r_ty)
            type_counts[key] = type_counts.get(key, 0) + 1
        sections[sec_name]['reloc_types'] = type_counts
        total_relocs += count

    return {
        'bytes': size,
        'symbols': nsyms,
        'string_table_bytes': str_size,
        'total_relocs': total_relocs,
        'rel32_zero_checked': rel32_zero_checked,
        'sections': sections,
    }


def object_file(path, *, target='darwin-arm64', strict_ncg=True):
    """Require a newly produced object matching the selected target format."""
    target_triple(target)
    path = Path(path)
    if not path.is_file() or path.is_symlink():
        raise ValueError(f'missing or indirect object file: {path}')
    size = path.stat().st_size
    with path.open('rb') as stream:
        if target == 'windows-x86_64':
            data = stream.read()
            validate_coff64_structure(str(path), data, strict_ncg=strict_ncg)
            return {'path': str(path), 'sha256': hashlib.sha256(data).hexdigest()}
        if target == 'darwin-arm64':
            header = stream.read(32)
            if len(header) != 32:
                raise ValueError('truncated arm64 object header')
            magic, cpu, _, kind, ncmds, nbytes, _, _ = struct.unpack('<8I', header)
            if ((magic, cpu, kind) != (0xfeedfacf, 0x100000c, 1) or not ncmds
                    or nbytes < 8 * ncmds or nbytes + 32 > size):
                raise ValueError(f'expected an arm64 Mach-O MH_OBJECT: {path}')
            for _ in range(ncmds):
                command = stream.read(8)
                if len(command) != 8 or stream.tell() > nbytes + 32:
                    raise ValueError(f'truncated Mach-O load command: {path}')
                _, width = struct.unpack('<II', command)
                if width < 8 or width % 8 != 0 or stream.tell() + width - 8 > nbytes + 32:
                    raise ValueError(f'invalid Mach-O load command size: {path}')
                stream.seek(width - 8, 1)
            if stream.tell() != nbytes + 32:
                raise ValueError(f'incomplete Mach-O load commands: {path}')
        else:
            header = stream.read(64)
            if len(header) != 64:
                raise ValueError(f'truncated {target} ELF64 object header')
            (e_ident, e_type, e_machine, e_version, _e_entry, _e_phoff, e_shoff,
             _e_flags, e_ehsize, _e_phentsize, e_phnum, e_shentsize, e_shnum,
             e_shstrndx) = struct.unpack('<16sHHIQQQIHHHHHH', header)
            if (e_ident[:7] != b'\x7fELF\x02\x01\x01' or e_type != 1
                    or e_machine != _ELF_MACHINES[target] or e_version != 1
                    or e_ehsize != 64 or e_phnum != 0 or e_shentsize != 64 or e_shnum < 3
                    or not 0 < e_shstrndx < e_shnum or e_shoff < 64
                    or e_shoff % 8 != 0 or e_shoff + e_shnum * 64 > size):
                raise ValueError(f'expected a {target} ELF64 ET_REL object: {path}')
            sh_end = e_shoff + e_shnum * 64
            stream.seek(e_shoff)
            sh_table = stream.read(e_shnum * 64)
            if len(sh_table) != e_shnum * 64:
                raise ValueError(f'invalid {target} ELF64 section headers: {path}')
            sections = [
                struct.unpack('<IIQQQQIIQQ', sh_table[i * 64:(i + 1) * 64])
                for i in range(e_shnum)
            ]
            if sections[0][1] != 0:
                raise ValueError(f'invalid {target} ELF64 section headers: {path}')
            has_payload = False
            has_symtab = False
            ranges = []
            for idx, sec in enumerate(sections[1:], start=1):
                sh_type, sh_offset, sh_size, sh_link, sh_info, sh_entsize = (
                    sec[1], sec[4], sec[5], sec[6], sec[7], sec[9]
                )
                if sh_type != 8 and sh_size > 0:
                    if (sh_offset < 64 or sh_offset + sh_size > size
                            or not (sh_offset + sh_size <= e_shoff or sh_offset >= sh_end)):
                        raise ValueError(f'invalid or overlapping {target} ELF64 section: {path}')
                    ranges.append((sh_offset, sh_offset + sh_size))
                if sh_type in (1, 8):
                    has_payload = True
                elif sh_type == 2:
                    if (sh_entsize != 24 or sh_size < 24 or sh_size % 24 != 0
                            or not 1 <= sh_info <= sh_size // 24
                            or not 0 < sh_link < e_shnum
                            or sections[sh_link][1] != 3 or sections[sh_link][5] <= 0):
                        raise ValueError(f'invalid {target} ELF64 symbol table: {path}')
                    has_symtab = True
            ranges.sort()
            for (_, prev_end), (next_start, _) in zip(ranges, ranges[1:]):
                if next_start < prev_end:
                    raise ValueError(f'overlapping {target} ELF64 sections: {path}')
            shstr = sections[e_shstrndx]
            if shstr[1] != 3 or shstr[5] <= 0:
                raise ValueError(f'invalid {target} ELF64 section headers: {path}')
            stream.seek(shstr[4])
            shstr_bytes = stream.read(shstr[5])
            if (len(shstr_bytes) != shstr[5]
                    or not shstr_bytes.startswith(b'\x00') or not shstr_bytes.endswith(b'\x00')):
                raise ValueError(f'invalid {target} ELF64 section name table: {path}')
            if not has_payload or not has_symtab:
                raise ValueError(f'empty or incomplete {target} ELF64 object: {path}')
        stream.seek(0)
        return {'path': str(path), 'sha256': hashlib.file_digest(stream, 'sha256').hexdigest()}


def _path_cls(producer_os='posix'):
    return PureWindowsPath if producer_os == 'windows' else PurePosixPath


def _absolute(token, *, producer_os='posix'):
    cls = _path_cls(producer_os)
    path = cls(token)
    if not path.is_absolute() or '..' in path.parts:
        raise ValueError(f'noncanonical path: {token}')
    if producer_os == 'posix' and str(path) != token:
        raise ValueError(f'noncanonical path: {token}')
    return token


def _option(args, key):
    if args.count(key) != 1 or args[-1] == key:
        raise ValueError(f'missing or repeated {key}')
    return args[args.index(key) + 1]


def emitted_object(args, compiler, *, target='darwin-arm64', producer_os='posix'):
    """Return the object kind and explicit output of one emlf command."""
    expected_target = target_args(target)
    if (len(args) < 5 or args[0] != compiler
            or any(x.endswith(('.ll', '.bc', '.s', '.S')) or x.startswith(('--ncg', '--backend', '@'))
                   for x in args)):
        raise ValueError('unexpected direct code generator or intermediate file')
    if args[1:3] == ['--emit-object', '--object'] and len(args) == 5 + len(expected_target):
        if args[4:4 + len(expected_target)] != expected_target:
            raise ValueError(f'unexpected --target for {target} direct object emission')
        kind = 'probe'
        _absolute(args[-1], producer_os=producer_os)
    elif (args[1:3] == ['build', '--emit'] and args[3] in ('object', 'library-object')
          and args[4] == '--object' and args.count('--emit') == 1):
        kind = args[3]
        _absolute(_option(args, '-o'), producer_os=producer_os)
        if '--object-context' in args and not re.fullmatch('[0-9a-f]{64}', _option(args, '--object-context')):
            raise ValueError('invalid object context digest')
        if any(arg.startswith('-') and arg not in
               ('--emit', '--object', '--target', '-o', '--steps', '--native-request', '--interface',
                '--object-context', '--closure-report', '--codegen-report') for arg in args[2:]):
            raise ValueError('unexpected direct build option')
        if expected_target:
            if _option(args, '--target') != expected_target[1]:
                raise ValueError(f'unexpected --target for {target} direct object emission')
            if '--steps' in args and args.index('--target') > args.index('--steps'):
                raise ValueError('unexpected --target position')
        elif '--target' in args:
            raise ValueError('unexpected --target for darwin-arm64 direct object emission')
    else:
        raise ValueError('expected explicit in-process MLF object emission')
    path = _absolute(_option(args, '--object'), producer_os=producer_os)
    if not path.endswith('.o') or args.count(path) != 1 or any(a != path and a.endswith('.o') for a in args):
        raise ValueError('ambiguous direct output path')
    return kind, path


def _published(path, *, producer_os='posix'):
    # mlfpkg renames a .work directory after all producer checks pass.
    checked = _absolute(path, producer_os=producer_os)
    if producer_os == 'windows':
        return re.sub(r'([\\/])([0-9a-f]{64})\.work-[^\\/]+([\\/])', r'\g<1>\g<2>\g<3>', checked)
    return re.sub(r'/([0-9a-f]{64})\.work-[^/]+/', r'/\g<1>/', checked)


def _link_flag(arg, *, target='darwin-arm64', producer_os='posix'):
    target_triple(target)
    flags = {'-O2', '-Wno-override-module', '-lgmp', '-lm', '-lpthread', '-ldl'}
    if target == 'darwin-arm64':
        flags.add('-Wl,-stack_size,0x10000000')
    elif target == 'windows-x86_64':
        flags.update((
            '-mno-incremental-linker-compatible',
            '-Wl,--no-insert-timestamp',
            '-Wl,--stack,268435456',
            '-lshell32',
        ))
        if arg.endswith('libgmp.dll.a'):
            return True
    if arg in flags:
        return True
    if producer_os == 'windows':
        return (arg.startswith(('-I', '-L')) and len(arg) > 2
                and PureWindowsPath(arg[2:]).is_absolute() and ',' not in arg)
    return arg.startswith(('-I/', '-L/')) and ',' not in arg


def validate_direct(commands, compiler, clang, units, *, libraries, programs,
                    runtime=None, runtime_source=None, target='darwin-arm64', producer_os=None):
    """Validate fresh MLF generation, C-only runtime compilation, and every final link.

    Each unit pairs the file produced by emlf with the published object consumed
    by the linker. A prebuilt C runtime may be pinned instead of compiling one.
    """
    target_triple(target)
    if producer_os is None:
        producer_os = 'windows' if target == 'windows-x86_64' else 'posix'
    cls = _path_cls(producer_os)
    if not compiler or not clang or compiler == clang or bool(runtime) == bool(runtime_source):
        raise ValueError('expected separate compiler, linker and runtime inputs')
    runtime_flags = {'-O2', '-std=c11'}
    if target in ('linux-x86_64', 'linux-arm64'):
        runtime_flags.add('-fno-omit-frame-pointer')
    if target == 'linux-x86_64':
        runtime_flags.update(('-fno-plt', '-march=x86-64-v3'))
    elif target == 'windows-x86_64':
        runtime_flags.add('-mno-incremental-linker-compatible')
    expected, published = {}, set()
    for unit in units:
        source = _absolute(unit['emitted_path'], producer_os=producer_os)
        path = _absolute(unit['object']['path'], producer_os=producer_os)
        if (source in expected or path in published or not path.endswith('.o')
                or not re.fullmatch('[0-9a-f]{64}', unit['object']['sha256'])
                or unit.get('backend') != DIRECT):
            raise ValueError('invalid or duplicate direct unit')
        expected[source] = (unit['kind'], path)
        published.add(path)

    ready, linked, roots, outputs = set(), set(), set(), set()
    for command in commands:
        args = command['argv']
        if (not args or any(not isinstance(a, str) or not a for a in args)
                or type(command.get('exit_code')) is not int or command['exit_code'] != 0):
            raise ValueError('missing or unsuccessful direct command')
        if args[0] == compiler:
            kind, obj = emitted_object(args, compiler, target=target, producer_os=producer_os)
            record = expected.get(obj)
            if record is None or record[0] != kind or record[1] in ready:
                raise ValueError('unrecorded, mismatched, or repeated object emission')
            ready.add(record[1])
            if kind != 'library-object':
                roots.add(record[1])
        elif args[0] == clang and '-c' in args:
            valid_include = (
                (lambda a: a.startswith('-I') and len(a) > 2 and PureWindowsPath(a[2:]).is_absolute())
                if producer_os == 'windows'
                else (lambda a: a.startswith('-I/'))
            )
            if (runtime is not None or args[-4:-2] != ['-c', runtime_source]
                    or args[-2] != '-o' or cls(args[-1]).name != 'runtime.o'
                    or any(a not in runtime_flags and not valid_include(a)
                           for a in args[1:-4])):
                raise ValueError('Clang may compile only the declared C runtime')
            runtime = _published(args[-1], producer_os=producer_os)
        elif args[0] == clang:
            dest = _absolute(_option(args, '-o'), producer_os=producer_os)
            if args[-2:] != ['-o', dest] or dest in outputs or dest in published or dest == runtime:
                raise ValueError('unexpected direct link destination')
            inputs = []
            for arg in args[1:-2]:
                if arg.endswith('.o'):
                    inputs.append(_absolute(arg, producer_os=producer_os))
                elif not _link_flag(arg, target=target, producer_os=producer_os):
                    raise ValueError(f'unapproved linker input: {arg}')
            if len(inputs) != len(set(inputs)) or inputs.count(runtime) != 1:
                raise ValueError('expected one declared runtime and distinct linker inputs')
            inputs = set(inputs) - {runtime}
            if not inputs <= ready or len(inputs & roots) != 1 or inputs & roots & linked:
                raise ValueError('missing producer, foreign object, or repeated root')
            outputs.add(dest)
            linked.update(inputs)
        else:
            raise ValueError(f'undeclared code generator: {args[0]}')
    if (len(roots) != programs or len(ready - roots) != libraries or len(outputs) != programs
            or ready != published or linked != ready):
        raise ValueError('incomplete direct object or link inventory')


def validate_probe(probes, clang, *, target='darwin-arm64', producer_os=None):
    """Only the empty C translation unit may request a target-layout header."""
    target_triple(target)
    if producer_os is None:
        producer_os = 'windows' if target == 'windows-x86_64' else 'posix'
    cls = _path_cls(producer_os)
    if not isinstance(probes, list) or len(probes) != 1:
        raise ValueError('expected one C platform probe')
    probe = probes[0]
    args = probe['argv']
    source = cls(_absolute(args[-3], producer_os=producer_os))
    if (probe['exit_code'] != 0 or args[:3] != [clang, '-O2', '-Wno-override-module']
            or tuple(args[3:-7]) not in _PROBE_FLAGS[target]
            or args[-7:] != ['-S', '-emit-llvm', '-x', 'c', str(source), '-o', '-']
            or source.name != 'native-target.c'
            or probe['stdout'] != str(source.with_suffix('.txt'))
            or probe['stderr'] != str(source.with_suffix('.err'))):
        raise ValueError('invalid native target probe')
    return source


def _fresh_root(row):
    # A retained root is produced within the same cold scheduler invocation.
    # Query and outer cache reuse are independent of the unit's cached flag.
    queries = row.get('queries') or {}
    if (queries.get('backend') != DIRECT or queries.get('object_sha256') != row['object']['sha256']
            or queries.get('cache_source') not in ('retained-root', 'native-crates')
            or any(queries.get(k) is not False for k in ('input_reused', 'optimized_reused', 'outer_cached'))):
        raise ValueError('missing, reused, or mismatched root codegen queries')


def pack_trace(report, compiler, clang, runtime_source, *, libraries, programs, target=None):
    """Retain data for offline validation before a temporary cache is discarded."""
    chain = report['toolchain']
    inferred = host_target(chain.get('system'), chain.get('machine'))
    if target is not None:
        target_triple(target)
    if (inferred is None or (target is not None and inferred != target)
            or chain.get('backend') != DIRECT or chain.get('ncg') is not None
            or chain['compiler']['path'] != compiler or chain['clang']['path'] != clang
            or chain['runtime-path'] != runtime_source or report.get('complete') is not True):
        raise ValueError('wrong built-in code generator, target, or toolchain')
    trace = {'cache': report['cache_directory'], 'units': [], 'commands': [],
             'probes': report['probes'], 'producer': chain['compiler']}
    if Path(validate_probe(trace['probes'], clang, target=inferred)).read_bytes():
        raise ValueError('native target probe must use empty C input')
    for row in report['codegen']:
        if (row.get('backend') != DIRECT or row.get('cached') is not False
                or row.get('producer') != chain['compiler']):
            raise ValueError('unexpected backend in fresh direct codegen inventory')
        if row['kind'] == 'object':
            _fresh_root(row)
        trace['units'].append({k: row[k] for k in
                               ('backend', 'crate_id', 'kind', 'key', 'object', 'emitted_path', 'codegen',
                                'runtime_abi', 'export_abi', 'data_layout', 'exports_sha256',
                                'imports_sha256', 'constructor_tags_sha256')})
    for row in report['commands']:
        trace['commands'].append({k: row[k] for k in ('argv', 'cwd', 'exit_code')})
    validate_pack_trace(trace, compiler, clang, runtime_source,
                        libraries=libraries, programs=programs, target=inferred)
    cache = Path(trace['cache'])
    if any(path.suffix in ('.ll', '.bc', '.s', '.S') for path in cache.rglob('*')):
        raise ValueError('found a forbidden intermediate in the direct build cache')
    for row in trace['units']:
        expected = row['object']
        if object_file(expected['path'], target=inferred) != expected:
            raise ValueError(f"wrong published object digest for {row['crate_id']}")
    return trace


def validate_pack_trace(trace, compiler, clang, runtime_source, *, libraries, programs,
                        target='darwin-arm64'):
    target_triple(target)
    validate_probe(trace['probes'], clang, target=target)
    if (trace['producer']['path'] != compiler
            or not re.fullmatch('[0-9a-f]{64}', trace['producer']['sha256'])):
        raise ValueError('invalid direct compiler provenance')
    cache = PurePosixPath(_absolute(trace['cache']))
    crates = set()
    context = None
    for row in trace['units']:
        if row['kind'] == 'object' and 'queries' in row:
            _fresh_root(row)
        signature = [row[k] for k in ('codegen', 'runtime_abi', 'export_abi', 'data_layout')]
        context = context or signature
        if (signature != context or not all(signature)
                or row['codegen'] != OBJECT_FORMATS[target]
                or not all(re.fullmatch('[0-9a-f]{64}', row[k]) for k in
                           ('exports_sha256', 'imports_sha256', 'constructor_tags_sha256'))):
            raise ValueError('inconsistent direct target, ABI or contract evidence')
        name = 'unit.o' if row['kind'] == 'library-object' else 'program.o'
        if (not row['crate_id'] or row['crate_id'] in crates
                or row['kind'] not in ('object', 'library-object')
                or not re.fullmatch('[0-9a-f]{64}', row['key'])
                or str(cache / row['key'] / name) != row['object']['path']):
            raise ValueError('missing or duplicate crate identity or invalid object cache key')
        crates.add(row['crate_id'])
    validate_direct(trace['commands'], compiler, clang, trace['units'], libraries=libraries,
                    programs=programs, runtime_source=runtime_source, target=target)


def object_summary(files, units):
    by_path = {row['object']['path']: row['object']['sha256'] for row in units}
    if not by_path or len(by_path) != len(units) or len(files) != len(by_path):
        raise ValueError('incomplete generated object inventory')
    digest = hashlib.sha256()
    for row in sorted(files, key=lambda item: item['path']):
        if (type(row['bytes']) is not int or row['bytes'] <= 0
                or by_path.pop(row['path'], None) != row['sha256']):
            raise ValueError('generated object size or digest disagrees with producer')
        digest.update(bytes.fromhex(row['sha256']))
        digest.update(row['bytes'].to_bytes(8, 'little'))
    return {'count': len(files), 'bytes': sum(row['bytes'] for row in files),
            'sha256': digest.hexdigest(), 'files': files}
