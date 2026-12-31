"""Write generated package fixtures using the string/int/bool TOML subset."""

import json
import tomllib


def _quote(text):
    # TOML basic strings share JSON's escapes except for escaped slash and
    # surrogate pairs. Emit Unicode directly and escape DEL explicitly.
    return json.dumps(text, ensure_ascii=False).replace('\x7f', '\\u007f')


def _fields(table):
    for name, value in table.items():
        if not isinstance(name, str):
            raise TypeError('manifest keys must be strings')
        yield f'{_quote(name)} = {_value(value)}'


def _value(value):
    if isinstance(value, dict):
        return '{' + ', '.join(_fields(value)) + '}'
    if isinstance(value, (list, tuple)):
        return '[' + ', '.join(map(_value, value)) + ']'
    if isinstance(value, (str, int)):
        return _quote(value)
    raise TypeError(f'unsupported manifest value: {value!r}')


def dumps(manifest):
    return '\n'.join(_fields(manifest))


def write(path, manifest):
    """Write a generated fixture with the same UTF-8 and LF on every host."""
    path.write_text(dumps(manifest) + '\n', encoding='utf-8', newline='\n')


def encode_checked(manifest):
    """Produce LF-terminated bytes for pinned benchmark projections."""
    text = dumps(manifest) + '\n'
    if tomllib.loads(text) != manifest:
        raise ValueError('package manifest changed during TOML conversion')
    return text.encode('utf-8')
