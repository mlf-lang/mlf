#!/usr/bin/env python3
"""Mutation controls for native installation verification.

The optional owned source tree must be idle: mutations are restored in finally.
No compiler or native build is run. Use only a disposable test installation.
"""
import argparse
import contextlib
import importlib.util
import json
import struct
from pathlib import Path
import tempfile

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
