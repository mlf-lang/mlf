"""Expose the actual layout-form Bitstream declarations to the writer controls."""
import re


def candidate_wire(source):
    # The host controls need the private writers as well as the public exports.
    header = r'^module Bootstrap\.Bitstream\n  \( [^\n]+\n(?:    [^\n]+\n)*  \)\nwhere$'
    renamed, count = re.subn(header, 'module CandidateWire where', source, flags=re.M)
    if count != 1 or len(re.findall(r'^module\s', source, re.M)) != 1:
        raise ValueError('codec module boundary changed')
    return renamed


def _positions(source, *anchors):
    """Require unique top-level boundaries in source order, even across slices."""
    positions = []
    for anchor in anchors:
        matches = list(re.finditer('^' + re.escape(anchor), source, re.M))
        if len(matches) != 1 or (positions and matches[0].start() <= positions[-1]):
            raise ValueError('writer extraction boundary changed: ' + anchor)
        positions.append(matches[0].start())
    return positions


def packed_writers(source):
    bits, _, _, refs, finish, tables = _positions(
        source, 'packedBits ::', 'packedByte bytes ', 'packedVar bytes ',
        'packedRefs ::', 'packedFinish bytes ', 'encodeTables ::')
    return source[bits:refs] + source[finish:tables]


def symbol_writers(source):
    bits, text, state, refs, sizes, reader = _positions(
        source, 'putBits ::', 'putText ::', 'packWriterState ::',
        'packedRefs ::', 'putOwnedSymbolSizes ::', 'readByteBitsIO ::')
    return '\n'.join((source[bits:text], source[state:refs], source[sizes:reader]))


def insert_writers(template, marker, writers):
    if template.count(marker) != 1 or marker not in template.splitlines():
        raise ValueError('writer fixture insertion boundary changed: ' + marker)
    return template.replace(marker, writers)
