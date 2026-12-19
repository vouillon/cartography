"""Surround the Liechtenstein browser fixture with alternating inline flat tiles."""
import struct
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from build import tile_id, write_archive


def expand(source, target):
    raw = Path(source).read_bytes()
    assert raw[:8] == b"DEMPACK2" and raw[8:10] == bytes([10, 12]) and raw[13] == 0
    leaves, start = struct.unpack_from("<QQ", raw, 24)
    records = {}
    for p in range(leaves, start, 36):
        first, run, ref = struct.unpack_from("<IIQ", raw, p)
        assert not ref >> 63
        pos = start + (ref & ((1 << 44)-1))
        for key in range(first, first+run):
            records[key] = raw[pos:pos+(ref >> 44)]
    for z in range(10, 13):
        scale = 1 << (12-z)
        for y in range(1376//scale, 1504//scale):
            for x in range(2076//scale, 2236//scale):
                key = tile_id(z, x, y)
                records.setdefault(key, struct.pack("<BB6xf8x", 0xd1, 0x41, key % 2))
    with open(target, "wb") as out:
        write_archive(out, records.items(), 10, 12)


if __name__ == "__main__":
    expand(*sys.argv[1:])
