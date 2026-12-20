"""Check the compiler, object and link command inventory for Darwin arm64.

The offline checks deliberately consume the recorded commands, including any
unexpected ones. Recording only the commands of the claimed producer would
hide an undeclared assembler or Clang fallback.
"""

import hashlib
from pathlib import Path, PurePosixPath
import re
import struct

DIRECT = 'mlf-ncg'
CPP = 'cpp-ncg'
LLVM = 'llvm'
BACKENDS = (LLVM, CPP, DIRECT)


def backend_name(selected, ncg):
    """Resolve the legacy --ncg option while rejecting contradictory claims."""
    if selected is None:
        return CPP if ncg is not None else LLVM
    if selected not in BACKENDS or (ncg is not None) != (selected == CPP):
        raise ValueError('backend and external --ncg selection disagree')
    return selected


def object_file(path):
    """Require a newly produced arm64 object. An ELF file renamed to .o is insufficient."""
    path = Path(path)
    if not path.is_file() or path.is_symlink():
        raise ValueError(f'missing or indirect object file: {path}')
    with path.open('rb') as stream:
        header = stream.read(32)
        if len(header) != 32:
            raise ValueError('truncated arm64 object header')
        magic, cpu, _, kind, ncmds, nbytes, _, _ = struct.unpack('<8I', header)
        if ((magic, cpu, kind) != (0xfeedfacf, 0x100000c, 1) or not ncmds
                or nbytes < 8*ncmds or nbytes + 32 > path.stat().st_size):
            raise ValueError(f'expected an arm64 Mach-O MH_OBJECT: {path}')
        stream.seek(0)
        return {'path': str(path), 'sha256': hashlib.file_digest(stream, 'sha256').hexdigest()}


def _absolute(token):
    path = PurePosixPath(token)
    if not path.is_absolute() or '..' in path.parts or str(path) != token:
        raise ValueError(f'noncanonical path: {token}')
    return token


def _option(args, key):
    if args.count(key) != 1 or args[-1] == key:
        raise ValueError(f'missing or repeated {key}')
    return args[args.index(key) + 1]


def emitted_object(args, compiler):
    """Return the object kind and explicit output of one emlf command."""
    if (len(args) < 5 or args[0] != compiler
            or any(x.endswith(('.ll', '.bc', '.s', '.S')) or x.startswith(('--ncg', '--backend', '@'))
                   for x in args)):
        raise ValueError('unexpected direct code generator or intermediate file')
    if args[1:3] == ['--emit-object', '--object'] and len(args) == 5:
        kind = 'probe'
        _absolute(args[4])
    elif (args[1:3] == ['build', '--emit'] and args[3] in ('object', 'library-object')
          and args[4] == '--object' and args.count('--emit') == 1):
        kind = args[3]
        _absolute(_option(args, '-o'))
        if '--object-context' in args and not re.fullmatch('[0-9a-f]{64}', _option(args, '--object-context')):
            raise ValueError('invalid object context digest')
        if any(arg.startswith('-') and arg not in
               ('--emit', '--object', '-o', '--steps', '--native-request', '--interface',
                '--object-context', '--closure-report', '--codegen-report') for arg in args[2:]):
            raise ValueError('unexpected direct build option')
    else:
        raise ValueError('expected explicit in-process MLF object emission')
    path = _absolute(_option(args, '--object'))
    if not path.endswith('.o') or args.count(path) != 1 or any(a != path and a.endswith('.o') for a in args):
        raise ValueError('ambiguous direct output path')
    return kind, path


def _published(path):
    # mlfpkg renames a .work directory after all producer checks pass.
    return re.sub(r'/([0-9a-f]{64})\.work-[^/]+/', r'/\g<1>/', _absolute(path))


def _link_flag(arg):
    return (arg in {'-O2', '-Wno-override-module', '-lgmp', '-lm', '-lpthread', '-ldl',
                    '-Wl,-stack_size,0x10000000'}
            or (arg.startswith(('-I/', '-L/')) and ',' not in arg))


def validate_direct(commands, compiler, clang, units, *, libraries, programs,
                    runtime=None, runtime_source=None):
    """Validate fresh MLF generation, C-only runtime compilation, and every final link.

    Each unit pairs the file produced by emlf with the published object consumed
    by the linker. A prebuilt C runtime may be pinned instead of compiling one.
    """
    if not compiler or not clang or compiler == clang or bool(runtime) == bool(runtime_source):
        raise ValueError('expected separate compiler, linker and runtime inputs')
    expected, published = {}, set()
    for unit in units:
        source = _absolute(unit['emitted_path'])
        path = _absolute(unit['object']['path'])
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
            kind, obj = emitted_object(args, compiler)
            record = expected.get(obj)
            if record is None or record[0] != kind or record[1] in ready:
                raise ValueError('unrecorded, mismatched, or repeated object emission')
            ready.add(record[1])
            if kind != 'library-object':
                roots.add(record[1])
        elif args[0] == clang and '-c' in args:
            if (runtime is not None or args[-4:-2] != ['-c', runtime_source]
                    or args[-2] != '-o' or PurePosixPath(args[-1]).name != 'runtime.o'
                    or any(a not in ('-O2', '-std=c11') and not a.startswith('-I/')
                           for a in args[1:-4])):
                raise ValueError('Clang may compile only the declared C runtime')
            runtime = _published(args[-1])
        elif args[0] == clang:
            target = _absolute(_option(args, '-o'))
            if args[-2:] != ['-o', target] or target in outputs or target in published or target == runtime:
                raise ValueError('unexpected direct link destination')
            inputs = []
            for arg in args[1:-2]:
                if arg.endswith('.o'):
                    inputs.append(_absolute(arg))
                elif not _link_flag(arg):
                    raise ValueError(f'unapproved linker input: {arg}')
            if len(inputs) != len(set(inputs)) or inputs.count(runtime) != 1:
                raise ValueError('expected one declared runtime and distinct linker inputs')
            inputs = set(inputs) - {runtime}
            if not inputs <= ready or len(inputs & roots) != 1 or inputs & roots & linked:
                raise ValueError('missing producer, foreign object, or repeated root')
            outputs.add(target)
            linked.update(inputs)
        else:
            raise ValueError(f'undeclared code generator: {args[0]}')
    if (len(roots) != programs or len(ready - roots) != libraries or len(outputs) != programs
            or ready != published or linked != ready):
        raise ValueError('incomplete direct object or link inventory')


def validate_probe(probes, clang):
    """Only the empty C translation unit may request a target-layout header."""
    if not isinstance(probes, list) or len(probes) != 1:
        raise ValueError('expected one C platform probe')
    probe = probes[0]
    args = probe['argv']
    source = PurePosixPath(_absolute(args[-3]))
    if (probe['exit_code'] != 0 or args[:3] != [clang, '-O2', '-Wno-override-module']
            or args[3:-7] not in ([], ['-mno-outline'])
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


def pack_trace(report, compiler, clang, runtime_source, *, libraries, programs):
    """Retain data for offline validation before a temporary cache is discarded."""
    chain = report['toolchain']
    if (chain.get('backend') != DIRECT or chain.get('ncg') is not None
            or chain['compiler']['path'] != compiler or chain['clang']['path'] != clang
            or chain['runtime-path'] != runtime_source or chain['system'] != 'Darwin'
            or chain['machine'] != 'arm64' or report.get('complete') is not True):
        raise ValueError('wrong built-in code generator, target, or toolchain')
    trace = {'cache': report['cache_directory'], 'units': [], 'commands': [],
             'probes': report['probes'], 'producer': chain['compiler']}
    if Path(validate_probe(trace['probes'], clang)).read_bytes():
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
    validate_pack_trace(trace, compiler, clang, runtime_source, libraries=libraries, programs=programs)
    cache = Path(trace['cache'])
    if any(path.suffix in ('.ll', '.bc', '.s', '.S') for path in cache.rglob('*')):
        raise ValueError('found a forbidden intermediate in the direct build cache')
    for row in trace['units']:
        expected = row['object']
        if object_file(expected['path']) != expected:
            raise ValueError(f"wrong published object digest for {row['crate_id']}")
    return trace


def validate_pack_trace(trace, compiler, clang, runtime_source, *, libraries, programs):
    validate_probe(trace['probes'], clang)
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
                or row['codegen'].get('backend') != DIRECT
                or row['codegen'].get('target') != 'darwin-arm64'
                or not all(row['codegen'].get(k) for k in ('cpu', 'layout', 'codegen_id'))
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
                    programs=programs, runtime_source=runtime_source)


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
