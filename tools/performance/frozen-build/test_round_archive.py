import copy
from pathlib import Path
import shutil
import tarfile
import tempfile
import unittest
from unittest import mock

import benchmark

storage = benchmark.round_archive


class StorageTests(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name).resolve()
        for index in (0, 1):
            for tree in storage.roots(index):
                data = self.root / tree / 'cold' / ('seed' * 40)
                data.mkdir(parents=True)
                (data / 'emlf').write_bytes(bytes(range(256)))
                (data / 'emlf').chmod(0o751)
        self.setup = self.root / 'setup'
        self.setup.mkdir()

    def test_recover_and_recheck_both_path_layouts(self):
        records = []
        for i in (0, 1):
            trees = storage.roots(i)
            before = storage.inventory(self.root, trees)
            checkpoint = mock.Mock()
            storage.store(self.root, i, records, checkpoint)
            checkpoint.assert_called_once()
            self.assertTrue(all(not (self.root / tree).exists() for tree in trees))
            self.assertTrue(self.setup.is_dir())
            path = self.root / records[i]['path']
            with path.open('rb') as f:
                self.assertEqual(storage.digest(f), records[i]['sha256'])
            with tarfile.open(path) as tar:
                tar.extractall(self.root, filter='data')
            self.assertEqual(storage.inventory(self.root, trees), before)
        with self.assertRaises(FileExistsError):
            storage.store(self.root, 1, records, lambda: None)
        storage.validate(records, 2)
        for invalid in ({'path': 'wrong'}, {'bytes': -1}, {'entries': False}, {'sha256': 'x' * 64}):
            broken = copy.deepcopy(records)
            broken[0].update(invalid)
            with self.assertRaises(ValueError):
                storage.validate(broken, 2)

    def test_failure_before_release_retains_every_input(self):
        for stage in ('verify', 'checkpoint'):
            before = storage.inventory(self.root, storage.roots(0))
            error = mock.Mock(side_effect=ValueError('injected failure'))
            checkpoint = error if stage == 'checkpoint' else mock.Mock()
            verify = error if stage == 'verify' else storage.verify
            with mock.patch.object(storage, 'verify', verify), self.assertRaises(ValueError):
                storage.store(self.root, 0, [], checkpoint)
            self.assertEqual(storage.inventory(self.root, storage.roots(0)), before)
            (self.root / 'cold-round-1.tar.gz').unlink()

    def test_no_archive_outside_generated_tree(self):
        path = self.root / 'AA'
        shutil.rmtree(path)
        path.symlink_to(self.setup, target_is_directory=True)
        with self.assertRaises(ValueError):
            storage.store(self.root, 0, [], lambda: None)
        self.assertTrue(self.setup.is_dir())
        self.assertFalse((self.root / 'cold-round-1.tar.gz').exists())


if __name__ == '__main__':
    unittest.main()
