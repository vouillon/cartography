#!/usr/bin/env python3
"""Key histograms from osmium, for the base-table check.

Usage: osmium_keys.py OSMIUM FILE.osm.pbf

Prints, for each element type, the number of occurrences of each of the 20
most frequent tag keys (ties broken by key bytes), parsed from
`osmium cat -f opl`, as lines "<type>.key_count.<key>: <n>". Keys made of
characters other than letters, digits and ":_.-" are written "hex:<bytes>".
"""

import re
import subprocess
import sys

ESCAPE = re.compile(r"%([0-9a-fA-F]+)%")
SAFE = re.compile(rb"^[A-Za-z0-9:_.\-]+$")


def unescape(s):
    return ESCAPE.sub(lambda m: chr(int(m.group(1), 16)), s).encode("utf-8")


def show(key):
    return key.decode("ascii") if SAFE.match(key) else "hex:" + key.hex()


def main(osmium, path):
    counts = {"n": {}, "w": {}, "r": {}}
    proc = subprocess.Popen([osmium, "cat", "-f", "opl", path],
                            stdout=subprocess.PIPE, text=True, encoding="utf-8")
    for line in proc.stdout:
        fields = line.rstrip("\n").split(" ")
        c = counts[fields[0][0]]
        for f in fields[1:]:
            if f[0] == "T" and len(f) > 1:
                for kv in f[1:].split(","):
                    key = unescape(kv.partition("=")[0])
                    c[key] = c.get(key, 0) + 1
    if proc.wait() != 0:
        raise SystemExit("osmium cat failed")
    for t, name in (("n", "nodes"), ("w", "ways"), ("r", "relations")):
        top = sorted(counts[t].items(), key=lambda kv: (-kv[1], kv[0]))[:20]
        for key, n in top:
            print("%s.key_count.%s: %d" % (name, show(key), n))


if __name__ == "__main__":
    if len(sys.argv) != 3:
        sys.stderr.write(__doc__)
        sys.exit(2)
    main(sys.argv[1], sys.argv[2])
