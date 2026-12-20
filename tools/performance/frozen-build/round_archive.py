"""Lossless post-round storage for a fresh backend matrix output tree."""

from hashlib import sha256
import os
from pathlib import Path
import shutil
import stat
import tarfile


def roots(index):
    parent = Path(f'round-{index + 1}') if index else Path()
    return [parent / name for name in ('cold-a-ghc', 'AA', 'AB', 'BA', 'BB')]


def digest(stream):
    result = sha256()
    for chunk in iter(lambda: stream.read(1024 * 1024), b''):
        result.update(chunk)
    return result.hexdigest()


def inventory(base, trees):
    expected = {}
    for name in trees:
        root = base / name
        if not root.is_dir() or root.resolve() != root:
            raise ValueError(f'not a cold directory: {root}')
        for path in (root, *sorted(root.rglob('*'))):
            st = path.lstat()
            if stat.S_ISREG(st.st_mode):
                with path.open('rb') as source:
                    data = (st.st_size, digest(source))
            elif stat.S_ISDIR(st.st_mode):
                data = (0, None)
            else:
                raise ValueError(f'unexpected file type: {path}')
            expected[path.relative_to(base).as_posix()] = (stat.S_IMODE(st.st_mode), *data)
    return expected


def verify(archive, expected):
    pending = expected.copy()
    with tarfile.open(archive, 'r:gz') as reader:
        for item in reader:
            if item.isfile():
                with reader.extractfile(item) as stream:
                    content = digest(stream)
            elif item.isdir():
                content = None
            else:
                raise ValueError(f'unexpected archive member: {item.name}')
            if pending.pop(item.name, None) != (item.mode, item.size, content):
                raise ValueError(f'archive does not reproduce {item.name}')
    if pending:
        raise ValueError(f'archive omitted {next(iter(pending))}')


def store(output, index, records, checkpoint):
    """Only release generated cold products after verified publication."""
    base = output.resolve(strict=True)
    trees = roots(index)
    name = f'cold-round-{index + 1}.tar.gz'
    archive = base / name
    print(f'Archiving {name} outside the measured builds', flush=True)
    expected = inventory(base, trees)
    with archive.open('xb') as stream:
        with tarfile.open(fileobj=stream, mode='w:gz', compresslevel=1, dereference=True) as writer:
            for rel in expected:
                writer.add(base / rel, arcname=rel, recursive=False)
        stream.flush()
        os.fsync(stream.fileno())
    verify(archive, expected)
    with archive.open('rb') as stream:
        identity = digest(stream)
    records.append(dict(path=name, sha256=identity, bytes=archive.stat().st_size,
                        original_bytes=sum(size for _, size, _ in expected.values()),
                        entries=len(expected)))
    checkpoint()
    for rel in trees:
        shutil.rmtree(base / rel)


def validate(records, repeats):
    if not isinstance(records, list) or len(records) != repeats:
        raise ValueError('missing cold round archive')
    for i, row in enumerate(records):
        if (row['path'] != f'cold-round-{i + 1}.tar.gz'
                or any(type(row[k]) is not int or row[k] < 1 for k in ('entries', 'bytes', 'original_bytes'))
                or not isinstance(row['sha256'], str) or len(row['sha256']) != 64
                or not all(c in '0123456789abcdef' for c in row['sha256'])):
            raise ValueError('bad cold round archive receipt')
