#!/usr/bin/env python3
"""Mutation controls for native installation verification.

The optional owned source tree must be idle: mutations are restored in finally.
No compiler or native build is run. Use only a disposable test installation.
"""
import argparse
import contextlib
import importlib.util
import json
import shutil
import struct
import subprocess
from pathlib import Path
import tempfile
from unittest import mock

HERE = Path(__file__).resolve().parent
spec = importlib.util.spec_from_file_location('native_install', HERE / 'native_install.py')
N = importlib.util.module_from_spec(spec)
spec.loader.exec_module(N)


def require(condition, message):
    if not condition:
        raise AssertionError(message)


def rejects(label, action):
    try:
        action()
    except (ValueError, FileNotFoundError, KeyError, json.JSONDecodeError):
        print('PASS ' + label)
        return
    raise AssertionError('accepted mutation: ' + label)


@contextlib.contextmanager
def changed(path, data):
    old = path.read_bytes()
    mode = path.stat().st_mode & 0o777
    path.chmod(mode | 0o200)
    try:
        path.write_bytes(data)
        yield
    finally:
        path.write_bytes(old)
        path.chmod(mode)


def mutate_json(path, edit):
    value = json.loads(path.read_text())
    edit(value)
    return changed(path, (json.dumps(value, indent=2) + '\n').encode())


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--disposable-idle-sources', type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix='mlf-native-verifier-') as tmp:
        root = Path(tmp)
        data = root / N.DATA
        data.parent.mkdir(parents=True)
        data.write_bytes((HERE.parent.parent / N.DATA).read_bytes())
        require(N.sha(data) == N.EMPTY_SHA256, 'disabled registry digest differs')
        require(N.verify(root)['kind'] == 'empty', 'expected an empty verified registry')
        print('PASS exact disabled registry')
        with changed(data, data.read_bytes() + b'\n'):
            rejects('changed disabled registry', lambda: N.verify(root))
        (root / 'shared-sources.json').write_text('{"modules": []}')
        producer = root / 'tools/experimental/prepared-libraries/GenerateNative.hs'
        producer.parent.mkdir(parents=True)
        producer.write_text('import MLF.PreparedNativeData\n')
        rejects('producer generated native dependency', lambda: N.producer_closure(root))
        fields = ['format', 'identity', 'target_triple', 'data_layout', 'primitive_abi', 'runtime_abi',
                  'export_abi', 'providers', 'runtime', 'objects', 'clang', 'link_args', 'link_inputs',
                  'source_roots']
        manifest = {field: {'sentinel': field} for field in fields}
        manifest.update(exports=['large schema'], declarations=['layout'], constructor_tags=['tags'])
        manifest['runtime_abi'] = 'mlf_require_runtime_v7_abi'
        rejects('prior runtime ABI', lambda: N.runtime_contract(manifest))
        manifest['runtime_abi'] = 'mlf_require_runtime_v10_abi'
        contract = N.runtime_contract(manifest)
        require(set(contract) == set(fields), 'unexpected compact contract fields')
        require(all(contract[field] == manifest[field] for field in fields), 'compact contract changed a field value')
        for field in fields:
            incomplete = dict(manifest)
            del incomplete[field]
            rejects('compact contract requires ' + field, lambda: N.runtime_contract(incomplete))
        print('PASS compact contract exact field projection')

        # A provider set may contain an unsupported crate between two eligible
        # crates. The inventory must retain that crate without inventing an
        # object, and preserve the producer's stable index for later providers.
        providers = []
        for index, owner in enumerate(('alpha', 'beta', 'gamma')):
            eligible = owner != 'beta'
            contract = {'format': 'MLF-NATIVE-CRATE-1', 'export_abi': 'mlf-crate-boxed/2',
                        'runtime_abi': 'mlf_require_runtime_v10_abi', 'crate_id': owner,
                        'identity': 'abc'[index] * 64,
                        'status': 'eligible' if eligible else 'unsupported'}
            if eligible:
                contract.update(imports=[], exports=[], constructor_tags=[])
            else:
                contract['reason'] = 'fixture requires checked IR'
            providers.append({'contract': contract, 'llvm': f'library-{index}.ll' if eligible else None})
        metadata = {'format': 'MLF-NATIVE-INSTALLATION-1', 'export_abi': 'mlf-crate-boxed/2',
                    'runtime_abi': 'mlf_require_runtime_v10_abi', 'providers': providers}
        require(N.provider_rows(metadata) == providers, 'provider rows or order changed')
        outputs = set(N.output_names(metadata))
        require({'library-0.ll', 'library-0.o', 'library-2.ll', 'library-2.o', 'runtime.o'} <= outputs, 'eligible provider outputs missing')
        require(not {'library-1.ll', 'library-1.o', 'library.o'}.intersection(outputs), 'unexpected object for unsupported provider')
        commands = N.native_commands(root / 'native', {'clang': {'path': '/fixture/clang'}, 'runtime_flags': []}, metadata)
        require(set(commands) == {'target', 'library-0', 'library-2', 'runtime'}, 'wrong native command inventory')
        require(commands['library-2'][-1] == str(root / 'native/library-2.o'), 'wrong object for provider 2')
        duplicate = {**metadata, 'providers': [providers[0], providers[0]]}
        rejects('duplicate provider owner', lambda: N.provider_rows(duplicate))
        unsupported_object = {**metadata, 'providers': [providers[0], {**providers[1], 'llvm': 'library-1.ll'}, providers[2]]}
        rejects('unsupported provider with LLVM', lambda: N.provider_rows(unsupported_object))
        print('PASS mixed provider inventory preserves stable indices')

        direct_rows = [{'contract': row['contract'], 'object': f'library-{index}.o' if row['llvm'] else None}
                       for index, row in enumerate(providers)]
        direct = {**metadata, 'backend': 'mlf-ncg', 'codegen': dict(N.OBJECT_FORMAT), 'providers': direct_rows}
        request = {'backend': 'mlf-ncg', 'clang': {'path': '/fixture/clang'}, 'runtime_flags': []}
        require(N.producer_name(request) == 'GenerateNativeObject.hs', 'wrong direct producer')
        require(N.producer_name({}) == 'GenerateNative.hs', 'default producer changed')
        direct_commands = N.native_commands(root / 'native', request, direct)
        require(set(direct_commands) == {'target', 'runtime'}, 'external object compilation on direct path')
        require(direct_commands['target'][-1].endswith('/target.txt'), 'wrong target probe')
        direct_outputs = N.output_names(direct)
        require({name for name in direct_outputs if name.endswith(('.ll', '.o'))} ==
                {'runtime.o', 'library-0.o', 'library-2.o'}, 'invalid direct output inventory')
        installed = N.runtime_contract({**manifest, 'backend': 'mlf-ncg', 'codegen': direct['codegen']})
        require(installed['codegen'] == direct['codegen'] and installed['backend'] == 'mlf-ncg',
                'sealed contract lost its producer')
        rejects('ambiguous direct provider', lambda: N.provider_rows({**direct, 'providers': providers}))
        rejects('direct producer using LLVM request', lambda: N.native_commands(root, {'clang': request['clang']}, direct))
        rejects('missing native codegen fields', lambda: N.provider_rows({**direct, 'codegen': {}}))
        rejects('unknown provider backend', lambda: N.provider_rows({**metadata, 'backend': 'other'}))
        rejects('direct provider aliases runtime', lambda: N.provider_rows(
            {**direct, 'providers': [{**direct_rows[0], 'object': 'runtime.o'}]}))
        obj = root / 'provider.o'
        for name, payload in [
                ('empty object', b''),
                ('LLVM text masquerading as object', b'define void @test() { ret void }'),
                ('executable instead of object', struct.pack('<8I', 0xfeedfacf, 0x100000c, 0, 2, 1, 8, 0, 0) + bytes(8)),
                ('invalid command width', struct.pack('<8I', 0xfeedfacf, 0x100000c, 0, 1, 1, 8, 0, 0) + bytes(8)),
                ('truncated load commands', struct.pack('<8I', 0xfeedfacf, 0x100000c, 0, 1, 1, 8, 0, 0))]:
            obj.write_bytes(payload)
            rejects(name, lambda: N.check_object(obj))

        # All three direct targets (darwin-arm64, linux-arm64, linux-x86_64),
        # unified header validation, cross-target guards, and --target forwarding.
        require(N.OBJECT_FORMATS['darwin-arm64'] == N.OBJECT_FORMAT, 'default OBJECT_FORMAT alias mismatch')
        require(N.OBJECT_FORMATS['linux-arm64']['layout'] == 'elf-64-le-et-rel-v1', 'wrong Linux arm64 layout')
        require(N.OBJECT_FORMATS['linux-x86_64'] == {
            'backend': 'mlf-ncg',
            'codegen_id': 'mlf-ncg-linux-x86_64-v1',
            'target': 'linux-x86_64',
            'cpu': 'x86-64-v2',
            'layout': 'elf-64-le-et-rel-v1',
        }, 'wrong Linux x86_64 format metadata')
        for system, machine, expected in (
                ('Darwin', 'arm64', 'darwin-arm64'),
                ('Linux', 'aarch64', 'linux-arm64'),
                ('Linux', 'x86_64', 'linux-x86_64'),
                ('Linux', 'amd64', 'linux-x86_64')):
            with mock.patch.object(N.platform, 'system', return_value=system), \
                 mock.patch.object(N.platform, 'machine', return_value=machine):
                require(N.direct_target_for_host() == expected, f'wrong host target for {system}/{machine}')
        with mock.patch.object(N.platform, 'system', return_value='Linux'), \
             mock.patch.object(N.platform, 'machine', return_value='riscv64'):
            rejects('unsupported host target', N.direct_target_for_host)
        for triple in ('arm64-apple-darwin25.0.0', 'arm64-apple-macosx14.0', 'aarch64-apple-macos'):
            require(N.direct_target_for_triple(triple) == 'darwin-arm64', f'Darwin triple parse failed: {triple}')
        for triple in (
                'aarch64-unknown-linux-gnu', 'aarch64-linux-gnu',
                'aarch64-unknown-linux-musl', 'aarch64-linux-musl',
                'arm64-unknown-linux-gnu', 'arm64-linux-gnu',
                'arm64-unknown-linux-musl', 'arm64-linux-musl'):
            require(N.direct_target_for_triple(triple) == 'linux-arm64', f'Linux arm64 triple parse failed: {triple}')
        for triple in (
                'x86_64-unknown-linux-gnu', 'x86_64-pc-linux-gnu', 'x86_64-linux-gnu',
                'x86_64-unknown-linux-musl', 'x86_64-pc-linux-musl', 'x86_64-linux-musl',
                'amd64-unknown-linux-gnu', 'amd64-pc-linux-gnu', 'amd64-linux-gnu',
                'amd64-unknown-linux-musl', 'amd64-pc-linux-musl', 'amd64-linux-musl'):
            require(N.direct_target_for_triple(triple) == 'linux-x86_64', f'Linux x86_64 triple parse failed: {triple}')
        for bad in ('aarch64-pc-linux-gnu', 'x86_64-apple-darwin', 'x86_64-redhat-linux-gnu',
                    'x86_64-pc-windows-msvc', 'riscv64-unknown-linux-gnu', 'x86_64-unknown-linux-gnu-extra'):
            rejects('unsupported target triple ' + bad, lambda b=bad: N.direct_target_for_triple(b))

        def make_macho():
            return struct.pack('<8I', 0xfeedfacf, 0x100000c, 0, 1, 1, 8, 0, 0) + struct.pack('<II', 0, 8)

        def make_elf(e_type=1, e_machine=183, e_phnum=0, e_shoff=128, e_shnum=4, e_shstrndx=3,
                     ident=b'\x7fELF\x02\x01\x01' + bytes(9), shstr_offset=96,
                     shstr_bytes=b'\x00.text\x00.symtab\x00.shstrtab\x00', shstr_size=None,
                     text_type=1, text_offset=64, sym_type=2, extra=None):
            strtab_size = len(shstr_bytes) if shstr_size is None else shstr_size
            tail = struct.pack('<HHIQQQIHHHHHH', e_type, e_machine, 1, 0, 0, e_shoff, 0, 64, 0, e_phnum, 64, e_shnum, e_shstrndx)
            if extra is not None:
                return ident + tail + extra
            body = b'\x00' * 4 + bytes(4) + bytes(24) + shstr_bytes + bytes(max(0, 32 - len(shstr_bytes)))
            sh0 = bytes(64)
            sh_text = struct.pack('<IIQQQQIIQQ', 1, text_type, 6, 0, text_offset, 4, 0, 0, 4, 0)
            sh_sym = struct.pack('<IIQQQQIIQQ', 7, sym_type, 0, 0, 72, 24, 3, 1, 8, 24)
            sh_str = struct.pack('<IIQQQQIIQQ', 15, 3, 0, 0, shstr_offset, strtab_size, 0, 0, 1, 0)
            return ident + tail + body + sh0 + sh_text + sh_sym + sh_str

        hollow_193 = (
            struct.pack('<16sHHIQQQIHHHHHH', b'\x7fELF\x02\x01\x01' + bytes(9),
                        1, 183, 1, 0, 0, 64, 0, 64, 0, 0, 64, 2, 1)
            + bytes(64)
            + struct.pack('<IIQQQQIIQQ', 0, 3, 0, 0, 192, 1, 0, 0, 0, 0)
            + b'\x00'
        )
        obj.write_bytes(make_elf(e_machine=183))
        N.check_object(obj, target='linux-arm64')
        rejects('swapped arm64 ELF rejected for linux-x86_64', lambda: N.check_object(obj, target='linux-x86_64'))
        obj.write_bytes(make_elf(e_machine=62))
        N.check_object(obj, target='linux-x86_64')
        rejects('swapped x86_64 ELF rejected for linux-arm64', lambda: N.check_object(obj, target='linux-arm64'))
        obj.write_bytes(make_macho())
        N.check_object(obj, target='darwin-arm64')
        rejects('Mach-O rejected for linux-arm64', lambda: N.check_object(obj, target='linux-arm64'))
        rejects('Mach-O rejected for linux-x86_64', lambda: N.check_object(obj, target='linux-x86_64'))
        for name, payload in [
                ('truncated ELF header', b'\x7fELF\x02\x01\x01' + bytes(16)),
                ('hollow 193B ELF shell', hollow_193),
                ('wrong ELF class', make_elf(ident=b'\x7fELF\x01\x01\x01' + bytes(9))),
                ('wrong ELF endianness', make_elf(ident=b'\x7fELF\x02\x02\x01' + bytes(9))),
                ('ELF executable instead of ET_REL', make_elf(e_type=2)),
                ('wrong ELF machine for linux-arm64', make_elf(e_machine=62)),
                ('ELF with program headers', make_elf(e_phnum=1)),
                ('hollow ELF single null section', make_elf(e_shnum=1, e_shstrndx=0, extra=bytes(64))),
                ('ELF invalid shstrndx', make_elf(e_shstrndx=4)),
                ('ELF out-of-bounds shstrtab', make_elf(shstr_size=400)),
                ('ELF overlapping shstrtab', make_elf(shstr_offset=128, shstr_size=1)),
                ('ELF overlapping text section', make_elf(text_offset=128)),
                ('ELF overlapping text and symtab sections', make_elf(text_offset=72)),
                ('ELF overlapping shstrtab and symtab sections', make_elf(shstr_offset=80)),
                ('ELF missing payload section', make_elf(text_type=0)),
                ('ELF missing symtab', make_elf(sym_type=0)),
                ('ELF low shstrtab offset', make_elf(shstr_offset=63)),
                ('ELF truncated section headers', make_elf(extra=bytes(16)))]:
            obj.write_bytes(payload)
            rejects(name, lambda: N.check_object(obj, target='linux-arm64'))
        rejects('unsupported check_object target', lambda: N.check_object(obj, target='windows-x86_64'))

        clang = shutil.which('clang')
        if clang:
            probe_c = root / 'probe.c'
            probe_c.write_text('int mlf_probe(void) { return 0; }\n')
            emitted = 0
            for target, triple in (
                    ('darwin-arm64', 'arm64-apple-macos'),
                    ('linux-arm64', 'aarch64-unknown-linux-gnu'),
                    ('linux-x86_64', 'x86_64-unknown-linux-gnu')):
                real_obj = root / f'real-{target}.o'
                res = subprocess.run([clang, '--target=' + triple, '-c', str(probe_c), '-o', str(real_obj)],
                                     capture_output=True)
                if res.returncode != 0:
                    continue
                emitted += 1
                N.check_object(real_obj, target=target)
                for wrong in ('darwin-arm64', 'linux-arm64', 'linux-x86_64'):
                    if wrong != target:
                        rejects(f'real {target} .o rejected as {wrong}',
                                lambda p=real_obj, w=wrong: N.check_object(p, target=w))
            require(emitted >= 1, 'clang produced no object for any supported target')
            print(f'PASS real clang object validation ({emitted} targets)')

        for target, triple in (
                ('darwin-arm64', 'arm64-apple-darwin25.0.0'),
                ('linux-arm64', 'aarch64-unknown-linux-gnu'),
                ('linux-x86_64', 'x86_64-pc-linux-gnu')):
            contract = N.runtime_contract({
                **manifest, 'target_triple': triple,
                'backend': 'mlf-ncg', 'codegen': dict(N.OBJECT_FORMATS[target]),
            })
            require(contract['codegen'] == N.OBJECT_FORMATS[target], f'{target} runtime contract lost codegen')
            for other in ('darwin-arm64', 'linux-arm64', 'linux-x86_64'):
                if other != target:
                    rejects(f'{other} codegen with {target} triple', lambda t=triple, o=other: N.runtime_contract({
                        **manifest, 'target_triple': t,
                        'backend': 'mlf-ncg', 'codegen': dict(N.OBJECT_FORMATS[o]),
                    }))

        # Three-target manifest_for + replay verification (including wrong-machine rejection).
        for target, triple, payload, wrong_payload in (
                ('darwin-arm64', 'arm64-apple-darwin25.0.0', make_macho(), make_elf(e_machine=62)),
                ('linux-arm64', 'aarch64-unknown-linux-gnu', make_elf(e_machine=183), make_elf(e_machine=62)),
                ('linux-x86_64', 'x86_64-pc-linux-gnu', make_elf(e_machine=62), make_elf(e_machine=183))):
            tjob = root / f'job-{target}'
            troot = tjob / 'sources'
            tnative = tjob / 'native'
            troot.mkdir(parents=True)
            tnative.mkdir(parents=True)
            (troot / 'shared-sources.json').write_text(json.dumps({'primitive_abi': 'mlf-primitive-108-v5'}))
            dump_req = {'input_identity': '0' * 64, 'source_root': 'libraries'}
            (tjob / 'request.json').write_text(json.dumps(dump_req))
            tmeta = {
                **direct,
                'identity': '0' * 64,
                'codegen': dict(N.OBJECT_FORMATS[target]),
            }
            (tnative / 'metadata.json').write_text(json.dumps(tmeta))
            layout = 'e-m:e-p:64:64'
            (tnative / 'target.txt').write_text(f'target datalayout = "{layout}"\ntarget triple = "{triple}"\n')
            (tnative / 'runtime.o').write_bytes(payload)
            (tnative / 'library-0.o').write_bytes(payload)
            (tnative / 'library-2.o').write_bytes(payload)
            treq = {
                'backend': 'mlf-ncg',
                'target_triple': triple,
                'data_layout': layout,
                'clang': {'path': '/fixture/clang', 'sha256': '1' * 64},
                'link_args': ['-lm'],
            }
            tmanifest = N.manifest_for(troot, tnative, treq)
            tcontract = N.runtime_contract(tmanifest)
            require(tcontract['codegen'] == N.OBJECT_FORMATS[target], f'{target} manifest replay codegen mismatch')
            tcontract_path = tnative / 'runtime-contract.json'
            tcontract_path.write_text(json.dumps(tcontract))
            reg = N.registry(tmanifest, tcontract_path)
            require(f'targetTriple = "{triple}"'.encode() in reg, f'{target} registry lost triple')
            (tnative / 'library-0.o').write_bytes(wrong_payload)
            rejects(f'{target} manifest replay rejects wrong-arch object', lambda tr=troot, tn=tnative, rq=treq: N.manifest_for(tr, tn, rq))
            (tnative / 'library-0.o').write_bytes(payload)
            (tnative / 'runtime.o').write_bytes(wrong_payload)
            rejects(f'{target} manifest replay rejects wrong-arch runtime.o', lambda tr=troot, tn=tnative, rq=treq: N.manifest_for(tr, tn, rq))

        job = root / 'job'
        generation = {'commands': [
            {'label': 'host', 'argv': ['clang', '-c', 'h.c', '-o', str(job / 'build/host.o')]},
            {'label': 'supervisor', 'argv': ['clang', '-c', 's.c', '-o', str(job / 'build/supervisor.o')]},
            {'label': 'build-generate-prepared-libraries', 'argv': [
                'ghc', str(root / 'tools/experimental/prepared-libraries/Generate.hs'),
                str(job / 'build/host.o'), str(job / 'build/supervisor.o'),
                '-odir', str(job / 'build/obj'), '-hidir', str(job / 'build/hi'),
                '-o', str(job / 'build/generate'),
            ]},
        ]}
        for triple in ('arm64-apple-darwin25.0.0', 'aarch64-unknown-linux-gnu', 'x86_64-pc-linux-gnu'):
            cmds = N.commands(root, job, {'backend': 'mlf-ncg', 'target_triple': triple}, generation, False)
            require(cmds['generate'][-2:] == ['--target', triple], f'commands() omitted --target for {triple}')
        llvm_cmds = N.commands(root, job, {'target_triple': 'aarch64-unknown-linux-gnu'}, generation, False)
        require('--target' not in llvm_cmds['generate'], 'LLVM commands() unexpectedly passed --target')
        print('PASS direct provider command, inventory and ABI isolation')
    if args.disposable_idle_sources is None:
        return
    root = args.disposable_idle_sources.resolve()
    require(N.verify(root)['kind'] == 'installed', 'expected an intact verified installation')
    native = root.parent / 'native'
    receipt = native / 'receipt.json'
    data = root / N.DATA
    manifest = native / 'manifest.json'
    providers = [row for row in N.read(manifest)['providers'] if row['object'] is not None]
    require(providers, 'fixture installation must provide a native crate')
    provider_object = Path(providers[0]['object']['path'])
    provider_backup = Path(N.read(receipt)['first_outputs'][str(provider_object)]['path'])
    # Installation provenance rejects mutated bytes even though a per-program
    # consumer may choose checked IR when an optional provider is unavailable.
    for label, path in [('object corruption', provider_object),
                        ('backup corruption', provider_backup),
                        ('generated module mutation', data),
                        ('runtime contract mutation', native / 'runtime-contract.json')]:
        with changed(path, path.read_bytes() + b'\n'):
            rejects(label, lambda: N.verify(root))
    edits = [
        ('command mutation', lambda r: r['commands'][0]['argv'].append('-DUNTRUSTED=1')),
        ('producer path mutation', lambda r: r['first_producer'].__setitem__('path', '/untrusted/producer')),
        ('input inventory mutation', lambda r: r['inputs'].pop(next(iter(r['inputs'])))),
    ]
    if 'module_seed_sha256' in N.read(receipt):
        def drop_force(record):
            fresh, = [r for r in record['commands'] if r['label'] == 'fresh-producer']
            fresh['argv'].remove('-fforce-recomp')

        edits += [
            ('missing generator handoff', lambda r: r.pop('module_seed_sha256')),
            ('changed generator handoff', lambda r: r.update(module_seed_sha256='0' * 64)),
            ('non-independent generator replay', drop_force),
        ]
    for label, edit in edits:
        with mutate_json(receipt, edit):
            rejects(label, lambda: N.verify(root))
    contract = native / 'runtime-contract.json'
    contract_edits = [
        ('target', lambda c: c.__setitem__('target_triple', 'forged-unknown-target')),
        ('source roots', lambda c: c.__setitem__('source_roots', ['/untrusted/stdlib'])),
        ('provider ABI', lambda c: c['providers'][0]['contract'].__setitem__('export_abi', 'forged')),
        ('provider inventory', lambda c: c['providers'].pop()),
    ]
    for label, edit in contract_edits:
        with mutate_json(contract, edit):
            with changed(data, N.registry(N.read(contract), contract)):
                rejects('compact ' + label + ' plus self-rehashed registry', lambda: N.verify(root))
    def rehash_provider(value):
        for row in value['objects']:
            if row['path'] == str(provider_object):
                row['sha256'] = N.sha(provider_object)
        for row in value['providers']:
            if row['object'] is not None and row['object']['path'] == str(provider_object):
                row['object']['sha256'] = N.sha(provider_object)

    with changed(provider_object, provider_object.read_bytes() + b'forged'):
        with mutate_json(manifest, rehash_provider):
            contract = native / 'runtime-contract.json'
            with changed(contract, (json.dumps(N.runtime_contract(N.read(manifest))) + '\n').encode()):
                with changed(data, N.registry(N.read(manifest), contract)):
                    rejects('object plus self-rehashed manifests and registry', lambda: N.verify(root))
    require(N.verify(root)['kind'] == 'installed', 'expected an intact verified installation')
    print('PASS original installation restored')


if __name__ == '__main__':
    main()
