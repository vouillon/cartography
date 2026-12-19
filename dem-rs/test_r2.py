"""Unit and local HTTP Range/CORS verification tests for dem-rs/r2.py."""

from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
import re
import struct
import tempfile
from threading import Thread
import unittest

from dempack import archive
import r2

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


if __name__ == "__main__":
    unittest.main()
