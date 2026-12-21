#!/usr/bin/env python3
"""Split a DEMPACK2 archive at leaf/payload boundaries into Cloudflare-cacheable parts."""

import argparse
import hashlib
from pathlib import Path
import struct
import tempfile

from dempack import HEADER, part_end, part_path
from extract import Directory, read


def _copy_range(src, dst, length):
    rem = length
    while rem > 0:
        chunk = src.read(min(rem, 1 << 20))
        if not chunk:
            raise OSError("truncated DEMPACK2 source")
        dst.write(chunk)
        rem -= len(chunk)


def _plan_cuts(old_leaves, old_size, spans, max_bytes):
    """Compute greedy cut points accounting for the inserted 8 + 8*k table in part 0."""
    if max_bytes <= 0:
        raise ValueError("max_bytes must be positive")
    if old_size <= max_bytes:
        return []
    k_est = 1
    for _ in range(16):
        delta = 8 + 8 * k_est
        new_leaves = old_leaves + delta
        new_size = old_size + delta
        if new_leaves > max_bytes:
            raise ValueError(
                f"DEMPACK2 root ({new_leaves} B) exceeds max part size ({max_bytes} B)"
            )
        part_start = 0
        prev_end = new_leaves
        cuts = []
        for old_off, length in spans:
            off = old_off + delta
            if length > max_bytes:
                raise ValueError(f"DEM span of {length} B exceeds max part size ({max_bytes} B)")
            end = off + length
            if end - part_start > max_bytes:
                cut = off if off - part_start <= max_bytes else prev_end
                if cut <= part_start or cut < new_leaves or cut - part_start > max_bytes or end - cut > max_bytes:
                    raise ValueError(f"cannot cut DEMPACK2 before offset {off} within {max_bytes} B")
                cuts.append(cut)
                part_start = cut
            prev_end = end
        if new_size - part_start > max_bytes:
            if prev_end > part_start and new_size - prev_end <= max_bytes:
                cuts.append(prev_end)
            else:
                raise ValueError(f"trailing {new_size - part_start} B exceed {max_bytes} B")
        if len(cuts) == k_est:
            return cuts
        if not cuts:
            return []
        k_est = len(cuts)
    raise ValueError("cut-point planning did not converge")


def split_pack(source, target, *, max_bytes=480 * 1024 * 1024):
    """Split an unsplit DEMPACK2 file into part 0 (`target`) and overflow parts."""
    source = Path(source)
    target = Path(target)
    if target.exists() and source.samefile(target):
        raise ValueError("output must differ from the source pack")

    with source.open("rb") as f:
        d = Directory(f)
        if d.flags != 0:
            raise ValueError("source DEMPACK2 is already split")
        old_size = d.data + d.length

        # Collect indivisible leaf-page spans and unique payload spans in order,
        # verifying leaf checksums while scanning.
        leaf_spans = []
        payload_by_pos = {}
        for idx, (_, _, run_offset, run_count, page_key) in enumerate(
                struct.iter_unpack("<IIII16s", d.prefix)):
            page_off = d.leaves + run_offset * 36
            page_len = run_count * 36
            page = read(f, page_off, page_len)
            if hashlib.sha256(page).digest()[:16] != page_key:
                raise ValueError(f"DEM page {idx} checksum mismatch")
            leaf_spans.append((page_off, page_len))
            for _, _, ref, _, _ in struct.iter_unpack("<IIQI16s", page):
                if ref >> 63:
                    continue
                pos, size = ref & ((1 << 44) - 1), ref >> 44
                prev = payload_by_pos.get(pos)
                if prev is not None and prev != size:
                    raise ValueError(f"inconsistent DEM payload size at {pos}")
                payload_by_pos[pos] = size

        payload_spans = [(d.data + pos, size) for pos, size in sorted(payload_by_pos.items())]
        spans = leaf_spans + payload_spans
        cuts = _plan_cuts(d.leaves, old_size, spans, max_bytes)

        target.parent.mkdir(parents=True, exist_ok=True)
        with tempfile.TemporaryDirectory(dir=target.parent) as scratch:
            if not cuts:
                tmp = Path(scratch) / target.name
                f.seek(0)
                with tmp.open("wb") as out:
                    _copy_range(f, out, old_size)
                tmp.replace(target)
                return {
                    "parts": 1,
                    "cuts": [],
                    "part_sizes": [old_size],
                    "size": old_size,
                }

            delta = 8 + 8 * len(cuts)
            new_leaves = d.leaves + delta
            new_data = d.data + delta
            new_size = old_size + delta
            (_, lo, hi, pitch, gutter, _, page_size, pages, runs,
             _, _, length, count, unique, rect) = HEADER.unpack(read(f, 0, HEADER.size))
            new_header = HEADER.pack(
                b"DEMPACK2", lo, hi, pitch, gutter, 1, page_size,
                pages, runs, new_leaves, new_data, length, count, unique, rect,
            )
            cut_table = struct.pack(f"<Q{len(cuts)}Q", len(cuts), *cuts)

            n_parts = len(cuts) + 1
            part_sizes = []
            written = []
            f.seek(d.leaves)
            for p in range(n_parts):
                p_start = 0 if p == 0 else cuts[p - 1]
                p_stop = part_end(cuts, new_size, p)
                p_len = p_stop - p_start
                part_sizes.append(p_len)
                dst_path = part_path(target, p)
                tmp_path = Path(scratch) / dst_path.name
                with tmp_path.open("wb") as out:
                    if p == 0:
                        out.write(new_header)
                        out.write(d.prefix)
                        out.write(cut_table)
                        _copy_range(f, out, p_stop - new_leaves)
                    else:
                        _copy_range(f, out, p_len)
                if tmp_path.stat().st_size != p_len:
                    raise OSError(f"part {p} size mismatch")
                written.append((tmp_path, dst_path))

            for tmp_path, dst_path in written:
                tmp_path.replace(dst_path)

            return {
                "parts": n_parts,
                "cuts": cuts,
                "part_sizes": part_sizes,
                "size": new_size,
            }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("source", type=Path, help="unsplit DEMPACK2 file")
    parser.add_argument("--out", type=Path, required=True,
                        help="output path for part 0 (overflow parts get .001, .002, ...)")
    group = parser.add_mutually_exclusive_group()
    group.add_argument("--max-mb", type=int, default=480,
                       help="maximum part size in MiB (default: 480)")
    group.add_argument("--max-bytes", type=int,
                       help="exact maximum part size in bytes")
    args = parser.parse_args()
    max_bytes = args.max_bytes if args.max_bytes is not None else args.max_mb * 1024 * 1024
    try:
        info = split_pack(args.source, args.out, max_bytes=max_bytes)
    except (ValueError, OSError) as exc:
        parser.error(str(exc))
    print(
        f"wrote {info['parts']} part(s) of {args.out} "
        f"(total {info['size'] / 1048576:.2f} MiB, "
        f"max part {max(info['part_sizes']) / 1048576:.2f} MiB)"
    )


if __name__ == "__main__":
    main()
