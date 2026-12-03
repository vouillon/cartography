#!/usr/bin/env python3
"""Download sizes of chunked maps (format version 3): per tier, the bytes of the chunks
(raw) and of each chunk gzipped on its own (as a server compressing each range response
would send them, level 6), the bytes of the points, coded triangles and feature
sections inside them; and the strokes of the stroke-only classes (lines, coastlines,
boundaries: classes with segment layers and no fill): features, points (break points
included), segments, and their bytes (points, plus 16 bytes of feature sections per
feature), raw and gzipped chunk by chunk; the label chunks (M9) per tier: chunks, labels, raw
and gzipped bytes, text and point bytes. Prints markdown tables.

    python3 web/test/sizes.py web/data/luxembourg.map web/data/luxembourg-unjoined.map ...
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
GROUP_INTS = 8
BREAK = 1e29


def f64s(buf, sec):
    _, offset, count = sec
    return struct.unpack_from(f'<{count}d', buf, offset)


def i32s(buf, sec):
    _, offset, count = sec
    return struct.unpack_from(f'<{count}i', buf, offset)


def f32s(buf, sec):
    _, offset, count = sec
    return struct.unpack_from(f'<{count}f', buf, offset)


def stroke_only(man, s):
    layers = i32s(man, s['layers'])
    kinds = {}
    for k in range(len(layers) // 8):
        kinds.setdefault(layers[8 * k], set()).add(layers[8 * k + 1])
    return {c for c, ks in kinds.items() if ks == {1}}


def mb(x):
    return f'{x / 1048576:.2f}'


def main(paths):
    rows = []
    label_rows = []
    for path in paths:
        man = open(path, 'rb').read()
        s = sections(man)
        version, = struct.unpack_from('<I', man, 8)
        if version != 3:
            sys.exit(f'{path}: format version {version}, not 3: rebuild it with osmq render-chunks')
        data_name = man[s['data_file'][1]:s['data_file'][1] + s['data_file'][2]].decode()
        data = open(os.path.join(os.path.dirname(path), data_name), 'rb').read()
        tiers = f64s(man, s['tiers'])
        chunks = f64s(man, s['chunks'])
        strokes = stroke_only(man, s)
        for t in range(len(tiers) // 8):
            first, count = int(tiers[8 * t + 4]), int(tiers[8 * t + 5])
            r = dict(map=os.path.basename(path), tier=t, chunks=count, raw=0, gz=0, points=0, coded=0, feats=0,
                     l_feats=0, l_points=0, l_segments=0, l_raw=0, l_gz=0)
            for c in range(first, first + count):
                off, length = int(chunks[8 * c]), int(chunks[8 * c + 1])
                b = data[off:off + length]
                r['raw'] += length
                r['gz'] += len(gzip.compress(b, 6))
                cs = sections(b)
                size = lambda n: SIZE[cs[n][0]] * cs[n][2] if n in cs else 0
                r['points'] += size('points')
                r['coded'] += size('tri_topology') + size('tri_bits')
                r['feats'] += cs['feat_point'][2]
                groups = i32s(b, cs['groups'])
                pts = f32s(b, cs['points'])
                _, poff, _ = cs['points']
                line_bytes = bytearray()
                for g in range(len(groups) // GROUP_INTS):
                    cls, _, p0, pc, _, _, f0, fc = groups[GROUP_INTS * g:GROUP_INTS * (g + 1)]
                    if cls not in strokes:
                        continue
                    breaks = sum(1 for q in range(p0, p0 + pc) if abs(pts[2 * q]) > BREAK)
                    r['l_feats'] += fc
                    r['l_points'] += pc
                    r['l_segments'] += pc - 2 * breaks
                    line_bytes += b[poff + 8 * p0:poff + 8 * (p0 + pc)]
                    for name, w in (('feat_point', 4), ('feat_info', 4), ('feat_id', 8)):
                        _, fo, _ = cs[name]
                        line_bytes += b[fo + w * f0:fo + w * (f0 + fc)]
                r['l_raw'] += len(line_bytes)
                if line_bytes:
                    r['l_gz'] += len(gzip.compress(bytes(line_bytes), 6))
            rows.append(r)
        lt = f64s(man, s['label_tiers'])
        for t in range(len(lt) // 4):
            first, count = int(lt[4 * t]), int(lt[4 * t + 1])
            r = dict(map=os.path.basename(path), tier=t, chunks=count, labels=0, raw=0, gz=0, text=0, points=0)
            for c in range(first, first + count):
                off, length = int(chunks[8 * c]), int(chunks[8 * c + 1])
                b = data[off:off + length]
                cs = sections(b)
                r['raw'] += length
                r['gz'] += len(gzip.compress(b, 6))
                r['labels'] += cs['labels'][2] // 8
                r['text'] += cs['text'][2]
                r['points'] += 4 * cs['points'][2]
            label_rows.append(r)
    print('| map | tier | chunks | raw MB | gzip MB | points MB | coded MB | features |')
    print('| :-- | --: | --: | --: | --: | --: | --: | --: |')
    for r in rows:
        print(f"| {r['map']} | {r['tier']} | {r['chunks']} | {mb(r['raw'])} | {mb(r['gz'])} | {mb(r['points'])} | "
              f"{mb(r['coded'])} | {r['feats']} |")
    print()
    print('Stroke-only classes (lines, coastlines, boundaries):')
    print()
    print('| map | tier | features | points | segments | raw MB | gzip MB |')
    print('| :-- | --: | --: | --: | --: | --: | --: |')
    for r in rows:
        print(f"| {r['map']} | {r['tier']} | {r['l_feats']} | {r['l_points']} | {r['l_segments']} | {mb(r['l_raw'])} | "
              f"{mb(r['l_gz'])} |")
    print()
    print('Label chunks:')
    print()
    print('| map | tier | chunks | labels | raw MB | gzip MB | text MB | points MB |')
    print('| :-- | --: | --: | --: | --: | --: | --: | --: |')
    for r in label_rows:
        print(f"| {r['map']} | {r['tier']} | {r['chunks']} | {r['labels']} | {mb(r['raw'])} | {mb(r['gz'])} | "
              f"{mb(r['text'])} | {mb(r['points'])} |")


if __name__ == '__main__':
    main(sys.argv[1:])
