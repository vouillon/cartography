#!/usr/bin/env python3
"""Prints a port free on 127.0.0.1, the next one free too (some suites have two servers):
with fixed ports, the suites of two worktrees would test each other's pages."""

import socket

while True:
    with socket.socket() as a, socket.socket() as b:
        a.bind(("127.0.0.1", 0))
        port = a.getsockname()[1]
        try:
            b.bind(("127.0.0.1", port + 1))
        except (OSError, OverflowError):
            continue
    print(port)
    break
