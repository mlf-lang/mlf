from hashlib import sha256
import io
import json
from pathlib import Path
import struct
import tarfile
import tempfile
import unittest

import artifact_replay as a
import benchmark as bench


def image(kind):
    return struct.pack('<8I', 0xfeedfacf, 0x100000c, 0, kind, 1, 8, 0, 0) + struct.pack('<II', 0, 8)


class ArtifactChecks(unittest.TestCase):
    def test_relocated_archive_stream(self):
        with tempfile.TemporaryDirectory() as temp:
            folder = Path(temp)
            roots = bench.round_archive.roots(0)
            for name in roots:
                (folder / name).mkdir()
                (folder / name / 'emlf').write_bytes(image(2))
            archive = []
            bench.round_archive.store(folder, 0, archive, lambda: None)
            path = folder / archive[0]['path']
            data = [(name, stream.read()) for name, _, stream in a.members(path, archive[0])]
            self.assertEqual(data, [(p / 'emlf', image(2)) for p in roots])
            path.write_bytes(path.read_bytes()[:-1])
            with self.assertRaisesRegex(ValueError, 'SHA-256'):
                list(a.members(path, archive[0]))

    def test_path_escape(self):
        with tempfile.TemporaryDirectory() as temp:
            path = Path(temp) / 'bad.tar.gz'
            with tarfile.open(path, 'w:gz') as archive:
                archive.addfile(tarfile.TarInfo('../outside'))
            receipt = dict(bytes=path.stat().st_size, sha256=bench.sha256_file(path))
            with self.assertRaisesRegex(ValueError, 'ambiguous'):
                list(a.members(path, receipt))

    def test_check_payload_and_fresh_queries_without_running_code(self):
        root = Path('/original/cold-b')
        executable = root / 'emlf'
        raw = image(2)
        run = dict(cold_dir=str(root), output_backend='mlf-ncg', crates=[dict(id='pkg', fresh_groups=1)],
                   artifacts=dict(emlf=dict(path=str(executable), sha256=sha256(raw).hexdigest(), bytes=len(raw))))
        products = a.Products([run], False)
        products.read(executable, len(raw), io.BytesIO(raw))
        for suffix in ('mlfci', 'mlfco'):
            products.read(root / ('unit.' + suffix), 1, io.BytesIO(b'x'))
        record = dict(format=1, inferred_groups=1, reused_groups=0, crate='pkg',
                      groups=[dict(id='1', members=['main'], cached=False)])
        products.read(root / 'unit.queries', 0, io.BytesIO(json.dumps(record).encode()))
        self.assertEqual(products.check(run, None), 1)
        record['groups'][0]['cached'] = True
        with self.assertRaisesRegex(ValueError, 'query'):
            a.queries(record)
        with self.assertRaisesRegex(ValueError, 'image'):
            products.read(executable, len(raw), io.BytesIO(image(1)))
        products.read(root / 'hidden.ll', 1, io.BytesIO(b'1'))
        with self.assertRaisesRegex(ValueError, 'assembly'):
            products.check(run, None)
        del products.files[root / 'hidden.ll']
        run['artifacts']['emlf']['sha256'] = 'a' * 64
        with self.assertRaisesRegex(ValueError, 'mismatched'):
            products.check(run, None)


if __name__ == '__main__':
    unittest.main()
