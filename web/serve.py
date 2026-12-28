#!/usr/bin/env python3
"""A static file server with HTTP range requests (the chunked maps of M6b are fetched
by range), threaded, for the viewer and its tests.

    python3 web/serve.py DIR [--port 8000] [--bind ADDR] [--latency MS] [--slow EXT] [--log FILE]
                          [--data DIR]...

A file of data/ is first looked for in each --data; without any, for a dune build of the
site (.../default/web), in web/data/ of the sources, which the build does not copy.

Serves DIR on 127.0.0.1 (--bind 0.0.0.0: on every interface, for a phone on the same
network; anyone who can reach the machine can then read DIR, so use it on a trusted
network only, and prefer `adb reverse` over USB). A request with "Range: bytes=a-b" (one range; "a-" and "-n"
too) gets 206 Partial Content with Content-Range, or 416 when out of the file; other
requests get the whole file. --latency delays every response (with --slow, those of the
files ending in EXT only) by MS milliseconds (to
test fallbacks and cancellation, which a local server is too fast to exercise).
--log appends one line per request: method, path, range, status, bytes sent, and
"aborted" when the client went away before the body was sent."""

import argparse
import os
import re
import sys
import threading
import time
from http.server import SimpleHTTPRequestHandler, ThreadingHTTPServer

RANGE = re.compile(r'^bytes=(\d*)-(\d*)$')


def make_handler(directory, latency, log, slow='', data=()):
    lock = threading.Lock()

    class Handler(SimpleHTTPRequestHandler):
        protocol_version = 'HTTP/1.1'

        def __init__(self, *a, **k):
            super().__init__(*a, directory=directory, **k)

        def translate_path(self, path):
            local = super().translate_path(path)
            rel = os.path.relpath(local, os.path.join(directory, 'data'))
            if rel != '.' and rel.split(os.sep)[0] != os.pardir:
                for d in data:
                    if os.path.isfile(os.path.join(d, rel)):
                        return os.path.join(d, rel)
            return local

        def log_message(self, fmt, *args):
            pass

        def record(self, rng, status, sent, note=''):
            if log:
                with lock, open(log, 'a') as f:
                    f.write(f'{self.command} {self.path} {rng or "-"} {status} {sent} {note}\n'.rstrip() + '\n')

        def end_headers(self):
            self.send_header('Accept-Ranges', 'bytes')
            self.send_header('Cache-Control', 'no-store')
            super().end_headers()

        def do_GET(self):
            if latency and self.path.split('?')[0].endswith(slow):
                time.sleep(latency / 1000)
            path = self.translate_path(self.path)
            rng = self.headers.get('Range')
            if os.path.isdir(path) or not rng:
                return self.plain()
            m = RANGE.match(rng.strip())
            try:
                size = os.path.getsize(path)
            except OSError:
                return self.plain()
            if not m or (m.group(1) == '' and m.group(2) == ''):
                return self.plain()
            if m.group(1) == '':
                first, last = max(0, size - int(m.group(2))), size - 1
            else:
                first = int(m.group(1))
                last = min(size - 1, int(m.group(2))) if m.group(2) else size - 1
            if first >= size or last < first:
                self.send_response(416)
                self.send_header('Content-Range', f'bytes */{size}')
                self.send_header('Content-Length', '0')
                self.end_headers()
                self.record(rng, 416, 0)
                return
            length = last - first + 1
            self.send_response(206)
            self.send_header('Content-Type', self.guess_type(path))
            self.send_header('Content-Range', f'bytes {first}-{last}/{size}')
            self.send_header('Content-Length', str(length))
            self.end_headers()
            sent = 0
            try:
                with open(path, 'rb') as f:
                    f.seek(first)
                    while sent < length:
                        block = f.read(min(1 << 16, length - sent))
                        if not block:
                            break
                        self.wfile.write(block)
                        sent += len(block)
                self.record(rng, 206, sent)
            except (BrokenPipeError, ConnectionResetError):
                self.record(rng, 206, sent, 'aborted')

        def plain(self):
            try:
                super().do_GET()
                self.record(None, 200, -1)
            except (BrokenPipeError, ConnectionResetError):
                self.record(None, 200, -1, 'aborted')

    return Handler


def main():
    p = argparse.ArgumentParser()
    p.add_argument('directory')
    p.add_argument('--port', type=int, default=8000)
    p.add_argument('--bind', default='127.0.0.1', help='address to listen on (default 127.0.0.1)')
    p.add_argument('--latency', type=float, default=0)
    p.add_argument('--slow', default='', metavar='EXT')
    p.add_argument('--log')
    p.add_argument('--data', action='append', metavar='DIR', help='where to look first for the files of data/')
    a = p.parse_args()
    # Absolute: relpath in translate_path takes the paths of http.server, which are.
    directory = os.path.abspath(a.directory)
    data = a.data
    if data is None:
        built = directory.endswith(os.path.join('default', 'web'))
        data = [os.path.join(os.path.dirname(os.path.abspath(__file__)), 'data')] if built else []
    server = ThreadingHTTPServer((a.bind, a.port), make_handler(directory, a.latency, a.log, a.slow, data))
    server.daemon_threads = True
    if a.bind != '127.0.0.1':
        print(f'WARNING: serving {a.directory} to every host that can reach {a.bind}:{a.port}', file=sys.stderr, flush=True)
    print(f'serving {a.directory} on http://{a.bind}:{a.port}/', file=sys.stderr, flush=True)
    server.serve_forever()


if __name__ == '__main__':
    main()
