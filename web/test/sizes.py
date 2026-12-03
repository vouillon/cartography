#!/usr/bin/env python3
"""Download sizes of chunked maps (M6c): per tier, the bytes of the chunks (raw) and
of each chunk gzipped on its own (as a server compressing each range response would
send them, level 6), and the bytes of the fill sections (indices, coded triangles,
rings) inside them. Prints a markdown table.

    python3 web/test/sizes.py web/data/luxembourg.map web/data/luxembourg-coded.map ...
"""

import gzip
import os
import struct
import sys


def sections(buf, off=0):
    """The section table of a container at buf[off:]: {name: (dtype, offset, count)}."""
    n = struct.unpack_from('<I', buf, off + 12)[0]
    out = {}
    for k in range(n):
        e = off + 32 + 48 * k
        name = buf[e:e + 24].split(b'\0', 1)[0].decode()
        dtype, = struct.unpack_from('<I', buf, e + 24)
        offset, count = struct.unpack_from('<QQ', buf, e + 32)
        out[name] = (dtype, offset, count)
    return out


SIZE = {1: 1, 2: 2, 4: 4, 5: 4, 6: 4, 7: 8}


def f64s(buf, sec):
    _, offset, count = sec
    return struct.unpack_from(f'<{count}d', buf, offset)


def main(paths):
    print('| map | tier | chunks | raw MB | gzip MB | indices MB | coded MB | rings MB |')
    print('| :-- | --: | --: | --: | --: | --: | --: | --: |')
    for path in paths:
        man = open(path, 'rb').read()
        s = sections(man)
        data_name = man[s['data_file'][1]:s['data_file'][1] + s['data_file'][2]].decode()
        data = open(os.path.join(os.path.dirname(path), data_name), 'rb').read()
        tiers = f64s(man, s['tiers'])
        chunks = f64s(man, s['chunks'])
        totals = [0] * 6
        for t in range(len(tiers) // 8):
            first, count = int(tiers[8 * t + 4]), int(tiers[8 * t + 5])
            raw = gz = ind = cod = rng = 0
            for c in range(first, first + count):
                off, length = int(chunks[8 * c]), int(chunks[8 * c + 1])
                b = data[off:off + length]
                raw += length
                gz += len(gzip.compress(b, 6))
                cs = sections(b)
                size = lambda n: SIZE[cs[n][0]] * cs[n][2] if n in cs else 0
                ind += size('indices')
                cod += size('tri_topology') + size('tri_bits')
                rng += size('ring_first') + size('ring_count')
            row = [count, raw, gz, ind, cod, rng]
            totals = [a + b for a, b in zip(totals, row)]
            mb = lambda x: f'{x / 1048576:.2f}'
            print(f'| {os.path.basename(path)} | {t} | {count} | {mb(raw)} | {mb(gz)} | {mb(ind)} | {mb(cod)} | {mb(rng)} |')
        mb = lambda x: f'{x / 1048576:.2f}'
        print(f'| {os.path.basename(path)} | all | {totals[0]} | {mb(totals[1])} | {mb(totals[2])} | {mb(totals[3])} | '
              f'{mb(totals[4])} | {mb(totals[5])} |')


if __name__ == '__main__':
    main(sys.argv[1:])
