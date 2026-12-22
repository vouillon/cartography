#!/usr/bin/env python3
"""Checks the French texts of the interface (web/tr.ml): each text given to Tr.s or Tr.f
has one, with as many values; and reports the texts of the interface not given to them.

    python3 web/test/translations.py"""

import pathlib
import re
import sys

web = pathlib.Path(__file__).resolve().parent.parent
STRING = r'"((?:[^"\\]|\\.|\\\n)*)"'


def text(s):
    return re.sub(r"\\\n\s*", "", s).replace('\\"', '"')


table = {
    text(k): text(v)
    for k, v in re.findall(
        r"\(\s*" + STRING + r"\s*,\s*" + STRING + r"\s*\)",
        (web / "tr.ml").read_text(),
    )
}
# A name, and a hidden control of the tests.
KEPT = {"© OpenStreetMap", "clear"}
bad = 0


def report(where, what):
    global bad
    bad += 1
    print(f"{where}: {what}")


for k, v in table.items():
    if k.count("%s") != v.count("%s"):
        report("tr.ml", f"not the same values: {k!r}, {v!r}")
used = set()
for p in sorted(web.glob("*.ml")):
    if p.name == "tr.ml":
        continue
    s = p.read_text()
    for m in re.finditer(r"Tr\.[sf]\s+" + STRING, s):
        k = text(m[1])
        used.add(k)
        if k not in table:
            report(p.name, f"no translation: {k!r}")
    # Texts put in the page as they are.
    for m in re.finditer(
        r'(?:textContent\s*:=\s*Js\.some\s*\(|title\s*:=\s*|"aria-label"\)?\s*\(?|'
        r"toast\s+|~label:|~title:)(?:Js\.string\s+)?" + STRING,
        s,
    ):
        if re.search(r"[A-Za-z]{2}", m[1]) and text(m[1]) not in KEPT:
            report(p.name, f"not translated: {text(m[1])!r}")
print(f"{len(used)} texts, {len(table)} translations, {bad} problems")
sys.exit(bad > 0)
