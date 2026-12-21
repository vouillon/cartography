"""Unit and local HTTP Range/CORS verification tests for dem-rs/r2.py."""

from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
import re
import struct
import tempfile
from threading import Thread
import unittest

from dempack import archive, part_of, part_path
import extract
import json
import merge
import r2
import split
import subprocess

RANGE_RE = re.compile(r"^bytes=(\d+)-(\d+)$")


class R2Helpers(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.pack = Path(self.tmp.name) / "world-2026a.dempack"
        a = bytes([0xd1, 0x40]) + bytes(30)
        flat = struct.pack("<BB6xf8x", 0xd1, 0x41, 0.0)
        self.pack.write_bytes(archive([(0, a), (1, flat), (2, a), (3, flat), (4, a)], 0, 1))

    def test_validate_and_cors_and_dry_run_upload(self):
        info = r2.validate_pack(self.pack, full=True)
        self.assertEqual((info["min_zoom"], info["max_zoom"], info["count"]), (0, 1, 5))
        self.assertTrue(info["one_rtt_open"])

        policy = r2.cors_policy(["https://map.example.com"])
        rule = policy["CORSRules"][0]
        self.assertIn("Range", rule["AllowedHeaders"])
        self.assertIn("Content-Range", rule["ExposeHeaders"])

        _, cmd = r2.upload_pack(
            self.pack, "my-dem", "world-2026a.dempack",
            "https://acct.r2.cloudflarestorage.com",
            dry_run=True, tool="aws",
        )
        self.assertEqual(cmd[:4], ["aws", "s3", "cp", str(self.pack)])
        self.assertIn(r2.IMMUTABLE_CACHE, cmd)

        # Corrupt payload is rejected before upload.
        bad = Path(self.tmp.name) / "bad.dempack"
        data = bytearray(self.pack.read_bytes())
        data[-1] ^= 1
        bad.write_bytes(data)
        with self.assertRaisesRegex(ValueError, "checksum"):
            r2.validate_pack(bad, full=True)

    def test_verify_remote_range_and_cors(self):
        raw = self.pack.read_bytes()
        origin = "https://map.example.com"

        class Handler(BaseHTTPRequestHandler):
            def log_message(self, *args):
                pass

            def do_GET(self):
                m = RANGE_RE.match(self.headers.get("Range", ""))
                first, last = (int(m.group(1)), min(len(raw) - 1, int(m.group(2)))) if m else (0, len(raw) - 1)
                body = raw[first:last + 1]
                self.send_response(206 if m else 200)
                self.send_header("Accept-Ranges", "bytes")
                self.send_header("Content-Range", f"bytes {first}-{last}/{len(raw)}")
                self.send_header("Content-Length", str(len(body)))
                self.send_header("Cache-Control", r2.IMMUTABLE_CACHE)
                if self.headers.get("Origin") == origin:
                    self.send_header("Access-Control-Allow-Origin", origin)
                    self.send_header("Access-Control-Expose-Headers", "Content-Range, Content-Length, Accept-Ranges")
                self.end_headers()
                self.wfile.write(body)

        server = ThreadingHTTPServer(("127.0.0.1", 0), Handler)
        port = server.server_address[1]
        thread = Thread(target=server.serve_forever, daemon=True)
        thread.start()
        self.addCleanup(server.shutdown)
        self.addCleanup(server.server_close)

        url = f"http://127.0.0.1:{port}/world-2026a.dempack"
        result = r2.verify_remote(url, origin=origin)
        self.assertEqual(result["status"], 206)
        self.assertEqual(result["count"], 5)
        self.assertTrue(result["one_rtt_open"])
        self.assertEqual(result["acao"], origin)
        with self.assertRaisesRegex(ValueError, "Access-Control-Allow-Origin"):
            r2.verify_remote(url, origin="https://other.example.com")

    def test_split_validate_extract_merge_upload_remote_and_worker(self):
        # Build a pack with distinct payloads spanning multiple parts when split small.
        blobs = []
        for idx in range(16):
            # Unique 64-byte D1-like payloads (valid length >= 20, flags bit 0 clear).
            payload = bytes([0xd1, 0x40]) + struct.pack("<I", idx) + bytes(58)
            blobs.append((5 + idx, payload))
        src = Path(self.tmp.name) / "multi.dempack"
        src.write_bytes(archive(blobs, 2, 2))

        dst = Path(self.tmp.name) / "split" / "multi.dempack"
        # Tiny max_bytes forces multiple payload parts (and tests part 0 + overflow parts).
        info = split.split_pack(src, dst, max_bytes=800)
        self.assertGreaterEqual(info["parts"], 3)
        self.assertTrue(all(s <= 800 for s in info["part_sizes"]))

        # Full validation verifies every part file size, leaf page hash, and payload hash.
        val = r2.validate_pack(dst, full=True)
        self.assertEqual(val["parts"], info["parts"])
        self.assertEqual(val["count"], 16)
        self.assertEqual(val["unique"], 16)

        # Missing or truncated part is rejected.
        p1 = part_path(dst, 1)
        saved_p1 = p1.read_bytes()
        p1.write_bytes(saved_p1[:-1])
        with self.assertRaisesRegex(ValueError, "part 1"):
            r2.validate_pack(dst, full=False)
        p1.write_bytes(saved_p1)

        # Extract and merge work transparently on the split pack.
        cropped = Path(self.tmp.name) / "crop.dempack"
        cnt, _ = extract.extract(dst, cropped, (-180.0, -85.0, 180.0, 85.0))
        self.assertEqual(cnt, 16)
        self.assertEqual(cropped.read_bytes(), src.read_bytes())

        merged = Path(self.tmp.name) / "merged.dempack"
        mcnt, muniq, _, _, _ = merge.merge([dst], merged)
        self.assertEqual((mcnt, muniq), (16, 16))
        self.assertEqual(merged.read_bytes(), src.read_bytes())

        # Dry-run R2 upload emits one command per part file.
        _, cmds = r2.upload_pack(
            dst, "my-dem", "multi.dempack",
            "https://acct.r2.cloudflarestorage.com",
            dry_run=True, tool="aws",
        )
        self.assertEqual(len(cmds), info["parts"])
        self.assertTrue(cmds[0][4].endswith("/multi.dempack"))
        self.assertTrue(cmds[1][4].endswith("/multi.001.dempack"))

        # Serve all parts over local HTTP Range server and run r2.verify_remote.
        part_dir = dst.parent

        class MultiHandler(BaseHTTPRequestHandler):
            def log_message(self, *args):
                pass

            def do_GET(self):
                target = part_dir / self.path.lstrip("/")
                if not target.exists():
                    self.send_response(404)
                    self.end_headers()
                    return
                raw = target.read_bytes()
                m = RANGE_RE.match(self.headers.get("Range", ""))
                first, last = (int(m.group(1)), min(len(raw) - 1, int(m.group(2)))) if m else (0, len(raw) - 1)
                body = raw[first:last + 1]
                self.send_response(206 if m else 200)
                self.send_header("Accept-Ranges", "bytes")
                self.send_header("Content-Range", f"bytes {first}-{last}/{len(raw)}")
                self.send_header("Content-Length", str(len(body)))
                self.send_header("Cache-Control", r2.IMMUTABLE_CACHE)
                self.end_headers()
                self.wfile.write(body)

        server = ThreadingHTTPServer(("127.0.0.1", 0), MultiHandler)
        port = server.server_address[1]
        thread = Thread(target=server.serve_forever, daemon=True)
        thread.start()
        self.addCleanup(server.shutdown)
        self.addCleanup(server.server_close)

        res = r2.verify_remote(f"http://127.0.0.1:{port}/multi.dempack")
        self.assertEqual(res["parts"], info["parts"])
        self.assertEqual(res["count"], 16)

        # Verify web/dem_worker.js pagedRoot + pager reads every tile and blob across parts.
        worker = Path(__file__).resolve().parent.parent / "web" / "dem_worker.js"
        script = f"""
const fs = require('node:fs');
const path = require('node:path');
const {{ pagedRoot, pager }} = require({json.dumps(str(worker))});
const base = {json.dumps(str(dst))};
function partFile(p) {{
  if (p === 0) return base;
  const ext = path.extname(base);
  return base.slice(0, -ext.length) + '.' + String(p).padStart(3, '0') + ext;
}}
function partOf(parts, off) {{
  let lo = 0, hi = parts.length;
  while (lo < hi) {{ const m = (lo + hi) >>> 1; if (parts[m] <= off) lo = m + 1; else hi = m; }}
  return [lo, lo === 0 ? 0 : parts[lo - 1]];
}}
const p0 = fs.readFileSync(base);
const root = pagedRoot(p0.buffer.slice(p0.byteOffset, p0.byteOffset + p0.byteLength));
const query = pager(root, async (page) => {{
  const [p, b] = partOf(root.parts, page.offset);
  const buf = fs.readFileSync(partFile(p));
  const loc = page.offset - b;
  return buf.buffer.slice(buf.byteOffset + loc, buf.byteOffset + loc + page.len);
}}, false);
query([{{ z: 2, left: 0, top: 0, right: 4, bottom: 4 }}], false, false).then(r => {{
  // Read each blob from its part and verify exact byte length & header.
  for (const bl of r.blobs) {{
    const [p, b] = partOf(root.parts, bl.offset);
    const buf = fs.readFileSync(partFile(p));
    const loc = bl.offset - b;
    if (buf[loc] !== 0xd1 || buf[loc + 1] !== 0x40) throw new Error('bad blob');
  }}
  console.log(JSON.stringify({{ parts: root.parts.length + 1, tiles: r.tiles.length, blobs: r.blobs.length }}));
}});
"""
        proc = subprocess.run(["node", "-e", script], capture_output=True, text=True, check=True)
        out = json.loads(proc.stdout)
        self.assertEqual(out, {"parts": info["parts"], "tiles": 16, "blobs": 16})


if __name__ == "__main__":
    unittest.main()
