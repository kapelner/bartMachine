#!/usr/bin/env python3
"""Rewrites PNG figures in place as 256-colour palette PNGs, without dithering.

The vignette's figures are plots with a few thousand anti-aliasing shades; at 256 colours they look the same (a mean
difference of under 1/255 per pixel) and are less than half the size. That keeps the package tarball small, as each
figure is in it three times: as a file, in the PDF vignette and embedded in the HTML vignette.

    python3 scripts/vignette/quantize_png.py bartMachine/vignettes/*.png

Needs Pillow. Files that are already palette PNGs are left as they are.
"""
import os
import sys

from PIL import Image

for path in sys.argv[1:]:
    with Image.open(path) as im:
        if im.mode == "P":
            continue
        quantized = im.convert("RGB").quantize(colors=256, method=Image.Quantize.MEDIANCUT, dither=Image.Dither.NONE)
    before = os.path.getsize(path)
    quantized.save(path, optimize=True)
    print(f"{os.path.basename(path)}: {before} -> {os.path.getsize(path)} bytes")
