#!/usr/bin/env python3
"""Render the PNG PWA icons from web/icon.svg.

  python3 web/make_icons.py web/icon.svg OUT_DIR

Writes icon-192.png, icon-512.png (purpose "any"), icon-maskable-512.png (opaque
full-bleed square, artwork inside the 80% safe circle), and apple-touch-icon.png
(180x180 opaque square for iOS Home Screen).
"""

import shutil
import subprocess
import sys
import tempfile
from pathlib import Path


def render(svg_path, png_path, size):
    if shutil.which("rsvg-convert"):
        cmd = ["rsvg-convert", "-w", str(size), "-h", str(size), "-o", str(png_path), str(svg_path)]
    elif shutil.which("inkscape"):
        cmd = [
            "inkscape", str(svg_path),
            "--export-type=png",
            f"--export-filename={png_path}",
            f"--export-width={size}",
            f"--export-height={size}",
        ]
    elif shutil.which("magick"):
        cmd = ["magick", "-background", "none", str(svg_path), "-resize", f"{size}x{size}", str(png_path)]
    elif shutil.which("convert"):
        cmd = ["convert", "-background", "none", str(svg_path), "-resize", f"{size}x{size}", str(png_path)]
    else:
        sys.exit("make_icons.py: need rsvg-convert, inkscape, or ImageMagick (magick/convert)")
    subprocess.run(cmd, check=True)


def full_bleed(svg_text, scale):
    inner = "\n".join(
        line for line in svg_text.splitlines()
        if "<rect " not in line and "<svg" not in line and "</svg>" not in line
    )
    return (
        '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 512 512">\n'
        '  <rect width="512" height="512" fill="#f2efe9"/>\n'
        f'  <g transform="translate(256 256) scale({scale}) translate(-256 -256)">\n'
        f"{inner}\n"
        "  </g>\n"
        "</svg>\n"
    )


def main():
    if len(sys.argv) != 3:
        sys.exit(f"usage: {sys.argv[0]} ICON.svg OUT_DIR")
    src = Path(sys.argv[1])
    out = Path(sys.argv[2])
    out.mkdir(parents=True, exist_ok=True)
    svg_text = src.read_text()

    render(src, out / "icon-192.png", 192)
    render(src, out / "icon-512.png", 512)

    with tempfile.TemporaryDirectory(prefix="osm-ng-icons-") as td:
        td = Path(td)
        apple = td / "apple.svg"
        maskable = td / "maskable.svg"
        apple.write_text(full_bleed(svg_text, 0.92))
        maskable.write_text(full_bleed(svg_text, 0.80))
        render(apple, out / "apple-touch-icon.png", 180)
        render(maskable, out / "icon-maskable-512.png", 512)


if __name__ == "__main__":
    main()
