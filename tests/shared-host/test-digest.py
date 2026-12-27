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
    cases = {'empty': b'', 'abc': b'abc', 'allbytes': bytes(range(256))}
    rng = random.Random(94821)
    for size in [55, 56, 63, 64, 65, 1023, 1024, 1025, 65535, 65536, 65537, 131127, 131128, 131137, 1048579]:
        cases[str(size)] = bytes(rng.randrange(256) for _ in range(size))
    for name, data in cases.items():
        path = out/name
        path.write_bytes(data)
        want = hashlib.sha256(data).hexdigest().encode('ascii') + b'\n'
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
