#!/usr/bin/env python3
"""Validate, configure CORS, multipart-upload, and verify DEMPACK2 archives on Cloudflare R2."""

import argparse
import hashlib
import json
import os
from pathlib import Path
import shutil
import struct
import subprocess
import urllib.error
import urllib.request

from dempack import HEADER, part_end, part_of, part_path
from extract import Directory, read

IMMUTABLE_CACHE = "public, max-age=31536000, immutable"
INITIAL_PROBE = 262144


def cors_policy(origins):
    """Return the S3/R2 CORSConfiguration dict required for browser Range fetches."""
    return {
        "CORSRules": [
            {
                "AllowedOrigins": list(origins),
                "AllowedMethods": ["GET", "HEAD"],
                "AllowedHeaders": ["Range"],
                "ExposeHeaders": [
                    "Content-Range",
                    "Content-Length",
                    "Accept-Ranges",
                    "ETag",
                ],
                "MaxAgeSeconds": 86400,
            }
        ]
    }


def validate_pack(path, *, full=False):
    """Verify DEMPACK2 header, root directory, part sizes, and optionally all leaf/payload hashes."""
    path = Path(path)
    with path.open("rb") as f, Directory(f) as d:
        total = d.data + d.length
        n_parts = len(d.parts) + 1
        part_sizes = []
        for p in range(n_parts):
            p_path = part_path(path, p)
            if not p_path.exists():
                raise ValueError(f"missing DEMPACK2 part {p}: {p_path}")
            expected = part_end(d.parts, total, p) - (0 if p == 0 else d.parts[p - 1])
            actual = p_path.stat().st_size
            if actual != expected:
                raise ValueError(f"part {p} ({p_path}): {actual} bytes, expected {expected}")
            part_sizes.append(actual)
        cursor = 0
        low = d.low
        for idx, (first, stop, run_offset, run_count, page_key) in enumerate(
                struct.iter_unpack("<IIII16s", d.prefix)):
            if not (low <= first < stop <= d.high and run_offset == cursor):
                raise ValueError(f"invalid root record {idx}")
            if idx + 1 < d.pages:
                if run_count != d.page_size:
                    raise ValueError(f"non-canonical page {idx} run count")
            elif not 0 < run_count <= d.page_size:
                raise ValueError(f"invalid final page run count")
            low = stop
            cursor += run_count
            page_off = d.leaves + run_offset * 36
            page_len = run_count * 36
            if d.parts:
                p_idx, _ = part_of(d.parts, page_off)
                if page_off + page_len > part_end(d.parts, total, p_idx):
                    raise ValueError(f"page {idx} crosses part boundary")
            if full:
                page = read(d.reader, page_off, page_len)
                if hashlib.sha256(page).digest()[:16] != page_key:
                    raise ValueError(f"page {idx} checksum mismatch")
                checked = set()
                for _, _, ref, _, digest in struct.iter_unpack("<IIQI16s", page):
                    if ref >> 63:
                        continue
                    pos, size = ref & ((1 << 44) - 1), ref >> 44
                    if pos not in checked:
                        blob = read(d.reader, d.data + pos, size)
                        if hashlib.sha256(blob).digest()[:16] != digest:
                            raise ValueError(f"payload checksum mismatch at offset {pos}")
                        checked.add(pos)
        if cursor != d.runs:
            raise ValueError("root run total mismatch")
        return {
            "min_zoom": d.minimum,
            "max_zoom": d.maximum,
            "page_size": d.page_size,
            "pages": d.pages,
            "runs": d.runs,
            "count": d.count,
            "unique": d.unique,
            "root_bytes": d.leaves,
            "one_rtt_open": d.leaves <= INITIAL_PROBE,
            "size": total,
            "parts": n_parts,
            "part_sizes": part_sizes,
        }


def upload_command(pack, bucket, key, endpoint, *, cache_control=IMMUTABLE_CACHE,
                   chunk_mb=64, tool=None):
    """Build an S3 multipart upload CLI command for Cloudflare R2."""
    chosen = tool
    if chosen is None:
        if shutil.which("aws"):
            chosen = "aws"
        elif shutil.which("rclone"):
            chosen = "rclone"
        else:
            raise RuntimeError("install awscli, rclone, or boto3 to upload to R2")
    if chosen == "aws":
        return [
            "aws", "s3", "cp", str(pack), f"s3://{bucket}/{key}",
            "--endpoint-url", endpoint,
            "--content-type", "application/octet-stream",
            "--cache-control", cache_control,
            "--expected-size", str(Path(pack).stat().st_size),
        ]
    if chosen == "rclone":
        return [
            "rclone", "copyto", str(pack), f":s3,provider=Cloudflare,endpoint={endpoint}:{bucket}/{key}",
            "--header-upload", "Content-Type: application/octet-stream",
            "--header-upload", f"Cache-Control: {cache_control}",
            "--s3-chunk-size", f"{chunk_mb}M",
        ]
    raise ValueError(f"unsupported upload tool: {chosen}")


def upload_pack(pack, bucket, key, endpoint, *, cache_control=IMMUTABLE_CACHE,
                chunk_mb=64, dry_run=False, tool=None):
    """Validate a DEMPACK2 locally, then multipart-upload all part files to Cloudflare R2."""
    pack = Path(pack)
    info = validate_pack(pack)
    pairs = [(part_path(pack, p), part_path(key, p)) for p in range(info["parts"])]
    if tool is None:
        try:
            import boto3  # type: ignore
            from boto3.s3.transfer import TransferConfig  # type: ignore
        except ImportError:
            boto3 = None
        if boto3 is not None and not dry_run:
            client = boto3.client("s3", endpoint_url=endpoint, region_name="auto")
            cfg = TransferConfig(
                multipart_threshold=chunk_mb * 1024 * 1024,
                multipart_chunksize=chunk_mb * 1024 * 1024,
                max_concurrency=8,
            )
            uploaded = []
            for p_pack, p_key in pairs:
                client.upload_file(
                    str(p_pack), bucket, p_key,
                    ExtraArgs={
                        "ContentType": "application/octet-stream",
                        "CacheControl": cache_control,
                    },
                    Config=cfg,
                )
                uploaded.append(f"s3://{bucket}/{p_key}")
            return info, ["boto3.upload_file", *uploaded]
    cmds = [
        upload_command(p_pack, bucket, p_key, endpoint, cache_control=cache_control,
                       chunk_mb=chunk_mb, tool=tool)
        for p_pack, p_key in pairs
    ]
    if not dry_run:
        for cmd in cmds:
            subprocess.run(cmd, check=True)
    return info, (cmds[0] if len(cmds) == 1 else cmds)


def verify_remote(url, *, origin=None, timeout=30):
    """Verify HTTP Range, CORS headers, DEMPACK2 root, and leaf page 0 on a live URL."""
    headers = {"Range": f"bytes=0-{INITIAL_PROBE - 1}"}
    if origin:
        headers["Origin"] = origin
    req = urllib.request.Request(url, headers=headers)
    with urllib.request.urlopen(req, timeout=timeout) as resp:
        status = resp.status
        resp_headers = {k.lower(): v for k, v in resp.headers.items()}
        buf = resp.read()
    if status not in (200, 206):
        raise ValueError(f"expected HTTP 206 or 200, got {status}")
    if len(buf) < HEADER.size:
        raise ValueError("short DEMPACK2 header response")
    (magic, lo, hi, pitch, gutter, flags, page_size, pages, runs,
     leaves, data, length, count, unique, _) = HEADER.unpack_from(buf, 0)
    if magic != b"DEMPACK2" or pitch != 256 or gutter != 2 or flags not in (0, 1):
        raise ValueError("invalid DEMPACK2 header")
    root_end = HEADER.size + 32 * pages
    if flags == 0:
        if leaves != root_end or data != leaves + 36 * runs:
            raise ValueError("inconsistent DEMPACK2 directory offsets")
    else:
        if leaves < root_end + 16 or (leaves - root_end) % 8 != 0 or data != leaves + 36 * runs:
            raise ValueError("inconsistent split DEMPACK2 directory offsets")

    if origin:
        acao = resp_headers.get("access-control-allow-origin", "")
        if acao not in ("*", origin):
            raise ValueError(f"missing or mismatched Access-Control-Allow-Origin: {acao!r}")
        expose = {h.strip().lower() for h in resp_headers.get("access-control-expose-headers", "").split(",")}
        if "*" not in expose and "content-range" not in expose:
            raise ValueError("Access-Control-Expose-Headers does not expose Content-Range")

    # Fetch full root if larger than INITIAL_PROBE, then fetch and verify leaf page 0.
    if len(buf) < leaves:
        r2 = urllib.request.Request(url, headers={"Range": f"bytes=0-{leaves - 1}"})
        with urllib.request.urlopen(r2, timeout=timeout) as resp:
            buf = resp.read()
    parts = []
    if flags == 1:
        (part_count,) = struct.unpack_from("<Q", buf, root_end)
        if not (1 <= part_count <= 65535 and leaves == root_end + 8 + 8 * part_count):
            raise ValueError("invalid split DEMPACK2 cut table")
        parts = list(struct.unpack_from(f"<{part_count}Q", buf, root_end + 8))
    first, stop, run_offset, run_count, page_key = struct.unpack_from("<IIII16s", buf, HEADER.size)
    leaf_start = leaves + run_offset * 36
    leaf_len = run_count * 36
    p_idx, p_base = part_of(parts, leaf_start)
    if p_idx == 0 and len(buf) >= leaf_start + leaf_len:
        leaf = buf[leaf_start:leaf_start + leaf_len]
    else:
        leaf_url = part_path(url, p_idx)
        local_start = leaf_start - p_base
        r3 = urllib.request.Request(
            leaf_url,
            headers={"Range": f"bytes={local_start}-{local_start + leaf_len - 1}"},
        )
        with urllib.request.urlopen(r3, timeout=timeout) as resp:
            if resp.status not in (200, 206):
                raise ValueError(f"leaf fetch failed with HTTP {resp.status}")
            leaf = resp.read()
    if len(leaf) != leaf_len or hashlib.sha256(leaf).digest()[:16] != page_key:
        raise ValueError("leaf page 0 checksum mismatch")

    return {
        "status": status,
        "min_zoom": lo,
        "max_zoom": hi,
        "pages": pages,
        "runs": runs,
        "count": count,
        "unique": unique,
        "size": data + length,
        "parts": len(parts) + 1,
        "root_bytes": leaves,
        "one_rtt_open": leaves <= INITIAL_PROBE,
        "cache_control": resp_headers.get("cache-control"),
        "accept_ranges": resp_headers.get("accept-ranges"),
        "acao": resp_headers.get("access-control-allow-origin"),
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    sub = parser.add_subparsers(dest="cmd", required=True)

    p_val = sub.add_parser("validate", help="validate a local DEMPACK2 before upload")
    p_val.add_argument("pack", type=Path)
    p_val.add_argument("--full", action="store_true", help="verify every leaf and payload SHA-256")

    p_cors = sub.add_parser("cors", help="print (or apply) Cloudflare R2 CORS JSON for Range fetches")
    p_cors.add_argument("--origin", action="append", required=True, help="allowed web origin (repeatable)")
    p_cors.add_argument("--bucket", help="optional R2 bucket to apply via aws s3api")
    p_cors.add_argument("--endpoint", default=os.environ.get("R2_ENDPOINT"))

    p_up = sub.add_parser("upload", help="validate and multipart-upload a DEMPACK2 to Cloudflare R2")
    p_up.add_argument("pack", type=Path)
    p_up.add_argument("--bucket", required=True)
    p_up.add_argument("--key", help="object key (default: pack filename)")
    p_up.add_argument("--endpoint", default=os.environ.get("R2_ENDPOINT"),
                      help="R2 S3 endpoint URL (https://<account-id>.r2.cloudflarestorage.com)")
    p_up.add_argument("--cache-control", default=IMMUTABLE_CACHE)
    p_up.add_argument("--chunk-mb", type=int, default=64)
    p_up.add_argument("--tool", choices=("aws", "rclone"))
    p_up.add_argument("--dry-run", action="store_true")

    p_ver = sub.add_parser("verify", help="smoke-test HTTP Range, CORS, and DEMPACK2 leaf 0 on a live URL")
    p_ver.add_argument("url")
    p_ver.add_argument("--origin", help="Origin header to verify CORS response headers")

    args = parser.parse_args()
    try:
        if args.cmd == "validate":
            print(json.dumps(validate_pack(args.pack, full=args.full), indent=2))
        elif args.cmd == "cors":
            policy = cors_policy(args.origin)
            text = json.dumps(policy, indent=2)
            if args.bucket:
                if not args.endpoint:
                    parser.error("--endpoint (or R2_ENDPOINT) is required with --bucket")
                subprocess.run(
                    ["aws", "s3api", "put-bucket-cors", "--bucket", args.bucket,
                     "--endpoint-url", args.endpoint, "--cors-configuration", text],
                    check=True,
                )
            else:
                print(text)
        elif args.cmd == "upload":
            if not args.endpoint:
                parser.error("--endpoint (or R2_ENDPOINT) is required")
            key = args.key or args.pack.name
            info, cmd = upload_pack(args.pack, args.bucket, key, args.endpoint,
                                    cache_control=args.cache_control, chunk_mb=args.chunk_mb,
                                    dry_run=args.dry_run, tool=args.tool)
            print(json.dumps({"pack": info, "command": cmd}, indent=2))
        elif args.cmd == "verify":
            print(json.dumps(verify_remote(args.url, origin=args.origin), indent=2))
    except (ValueError, OSError, RuntimeError, urllib.error.URLError, subprocess.CalledProcessError) as exc:
        parser.error(str(exc))


if __name__ == "__main__":
    main()
