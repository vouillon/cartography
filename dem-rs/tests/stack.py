"""Make the terrain stack browser fixtures from the wide Swiss pack."""
from pathlib import Path
import struct
import sys

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from dempack import archive, tile_id
from extract import extract


def fixtures(directory):
    source = directory / "swiss-wide.dempack"
    extract(source, directory / "swiss-base.dempack", (5.9, 45.8, 10.5, 47.9), hi=11)
    # Share column 2156. The Steg view crosses from 2156 to 2157.
    extract(source, directory / "swiss-west.dempack", (9.40, 47.035, 9.57, 47.29), lo=12)
    extract(source, directory / "swiss-east.dempack", (9.51, 47.035, 9.68, 47.29), lo=12)
    # Together with west, leave just the south-east quadrant at z11.
    extract(source, directory / "swiss-north.dempack", (9.51, 47.17, 9.68, 47.29), lo=12)
    # An inline height should hide the western part of the underlying layer.
    flat = struct.pack("<BB6xf8x", 0xd1, 0x41, 0.)
    (directory / "swiss-flat.dempack").write_bytes(archive([(tile_id(12, 2156, 1438), flat)], 12, 12))


if __name__ == "__main__":
    fixtures(Path(sys.argv[1]))
