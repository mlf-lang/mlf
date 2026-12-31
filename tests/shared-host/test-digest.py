#!/usr/bin/env python3
"""Compare real host SHA paths against hashlib, including errors and chunk edges."""
import argparse, hashlib, random, subprocess, tempfile
from pathlib import Path


def check_probe(command, returncode, stdout=b'', stderr=b''):
    result = subprocess.run(command, capture_output=True)
    expected = (returncode, stdout, stderr)
    actual = (result.returncode, result.stdout, result.stderr)
    if actual != expected:
        raise AssertionError(f'{command}: expected (exit, stdout, stderr) {expected!r}, got {actual!r}')


root = Path(__file__).resolve().parents[2]
p = argparse.ArgumentParser(); p.add_argument('--cc', default='cc'); args = p.parse_args()
with tempfile.TemporaryDirectory(prefix='mlf-digest-') as tmp:
    out = Path(tmp)
    for variant, flags in [('native', []), ('portable', ['-DMLF_TEST_FORCE_PORTABLE_SHA256=1'])]:
        for source, name in [('DigestProbe.c', variant), ('ByteStreamProbe.c', variant + '-streams')]:
            subprocess.run([args.cc, '-O2', '-std=c11', '-Wall', '-Wextra', '-Werror', *flags,
                            '-I'+str(root/'runtime'), str(root/'tests/shared-host'/source),
                            str(root/'runtime/mlf_process_supervisor.c'), '-o', str(out/name)], check=True)
        check_probe([out/(variant + '-streams'), out/'new', out/'moved'], 0,
                    b'PASS byte streams: retirement, capacity, ULEB128, open identity, exact ranges\n')
    # Fixed SHA-256 answers also exercise padding over a second block and
    # repeated 64 KiB reads. Keep the other inputs independent via hashlib.
    known = {
        'nist-56': (b'abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq',
                    '248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1'),
        'nist-112': (b'abcdefghbcdefghicdefghijdefghijkefghijklfghijklmghijklmn'
                     b'hijklmnoijklmnopjklmnopqklmnopqrlmnopqrsmnopqrstnopqrstu',
                     'cf5b16a778af8380036ce59e7b0492370b249b11e8f07a51afac45037afee9d1'),
        'nist-million-a': (b'a' * 1_000_000,
                           'cdc76e5c9914fb9281a1c7e284d73e67f1809a48a497200e046d39ccc7112cd0'),
    }
    cases = {'empty': b'', 'abc': b'abc', 'allbytes': bytes(range(256))}
    cases.update((name, data) for name, (data, _) in known.items())
    rng = random.Random(94821)
    for size in [55, 56, 63, 64, 65, 1023, 1024, 1025, 65535, 65536, 65537, 131127, 131128, 131137, 1048579,
                 119, 120, 127, 128, 1088, 1151]:
        cases[str(size)] = bytes(rng.randrange(256) for _ in range(size))
    for name, data in cases.items():
        path = out/name
        path.write_bytes(data)
        digest = known[name][1] if name in known else hashlib.sha256(data).hexdigest()
        want = digest.encode('ascii') + b'\n'
        for variant in ['native', 'portable']:
            check_probe([out/(variant + '-streams'), path], 0, stdout=want)
            for mode in [[], ['--bytes']]:
                check_probe([out/variant, *mode, path], 0, stdout=want)
    for path, message in [(out/'missing', b'IO error: fileDigest failed\n'),
                          (out, b'IO error: fileDigest failed\n'),
                          ('--nul-test', b'file path contains NUL\n')]:
        for variant in ['native', 'portable']:
            check_probe([out/variant, path], 1, stderr=message)
print('file and byte-array digest native and portable controls passed')
print('incremental SHA-256 and private byte handle controls passed')
