"""Deterministic controls for the watchdog's actual output accounting."""

import errno
import os
from pathlib import Path
import tempfile
import unittest
from unittest import mock

from resource_watchdog import output_bytes


def injected(root, error, after=None, names=()):
    def walk(walk_root, **kwargs):
        yield str(walk_root), list(names), []
        if after:
            after()
        kwargs['onerror'](error)
    with mock.patch.object(os, 'walk', walk):
        return output_bytes(root)


class ResourceWatchdogOutputTests(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.basis = Path(temporary.name)
        self.root = self.basis / 'watched'
        self.root.mkdir()
        (self.root / 'a').write_bytes(b'abc')

    def test_regular_bytes_and_named_vanish(self):
        self.assertEqual(output_bytes(self.root), 3)
        child = self.root / 'child'
        gone = FileNotFoundError(errno.ENOENT, 'gone', str(child))
        self.assertEqual(injected(self.root, gone, names=['child']), 0)

    def test_injected_walk_errors_propagate(self):
        child = self.root / 'child'
        gone = FileNotFoundError(errno.ENOENT, 'gone', str(child))
        cases = (
            ('unlisted-vanish', gone, []),
            ('nested-path', FileNotFoundError(errno.ENOENT, 'gone', str(child / 'nested')), ['child']),
            ('root', FileNotFoundError(errno.ENOENT, 'gone', str(self.root)), []),
            ('outside', FileNotFoundError(errno.ENOENT, 'gone', str(self.basis / 'outside')), []),
            ('dotdot', FileNotFoundError(errno.ENOENT, 'gone', str(self.root / '..' / 'outside')), []),
            ('wrong-errno', FileNotFoundError(errno.EACCES, 'wrong errno', str(child)), ['child']),
            ('permission', PermissionError(errno.EACCES, 'denied', str(child)), ['child']),
            ('not-directory', NotADirectoryError(errno.ENOTDIR, 'not directory', str(child)), ['child']),
            ('io', OSError(errno.EIO, 'io', str(child)), ['child']),
            ('no-filename', FileNotFoundError('no filename'), []),
        )
        for label, error, names in cases:
            with self.subTest(label=label):
                with self.assertRaises(type(error)):
                    injected(self.root, error, names=names)

    def test_absent_and_regular_file_roots_rejected(self):
        with self.assertRaises(FileNotFoundError):
            output_bytes(self.basis / 'absent')
        regular = self.basis / 'file'
        regular.write_bytes(b'x')
        with self.assertRaises(NotADirectoryError):
            output_bytes(regular)

    def test_root_loss_and_replacement_during_walk_rejected(self):
        lost = self.basis / 'lost'
        lost.mkdir()
        loss = FileNotFoundError(errno.ENOENT, 'gone', str(lost / 'child'))
        with self.assertRaises(FileNotFoundError):
            injected(lost, loss, lost.rmdir, names=['child'])

        changed = self.basis / 'changed'
        changed.mkdir()

        def replace():
            changed.rmdir()
            changed.write_bytes(b'x')

        replacement = FileNotFoundError(errno.ENOENT, 'gone', str(changed / 'child'))
        with self.assertRaises(NotADirectoryError):
            injected(changed, replacement, replace, names=['child'])

    def test_rename_vanished_file_and_symlink_exclusion(self):
        race = self.basis / 'race'
        work = race / 'work'
        work.mkdir(parents=True)
        (work / 'data').write_bytes(b'payload')

        original_walk = os.walk

        def rename_walk(path, **kwargs):
            iterator = original_walk(path, **kwargs)
            yield next(iterator)
            work.rename(race / 'published')
            yield from iterator

        with mock.patch.object(os, 'walk', rename_walk):
            self.assertEqual(output_bytes(race), 0)
        self.assertEqual(output_bytes(race), 7)

        vanished = self.basis / 'vanished'
        vanished.mkdir()
        missing = vanished / 'gone'
        missing.write_bytes(b'x')

        def file_walk(path, **kwargs):
            missing.unlink()
            yield str(path), [], ['gone']

        with mock.patch.object(os, 'walk', file_walk):
            self.assertEqual(output_bytes(vanished), 0)

        (self.root / 'symlink').symlink_to(race, target_is_directory=True)
        self.assertEqual(output_bytes(self.root), 3)


if __name__ == '__main__':
    unittest.main()
