#!/usr/bin/env python3
"""Writes ../cpp/bart_font.h, the glyphs that the plot renderer draws text with: python3 make_font.py [DejaVuSans.ttf]

The glyphs of the printable ASCII characters of DejaVu Sans, rasterized with Pillow at a few pixel sizes, as 8-bit coverage. DejaVu's license (in
the generated header) allows this. Run it again only to change the sizes; commit what it writes."""
import sys
from pathlib import Path

from PIL import Image, ImageDraw, ImageFont

FONT = sys.argv[1] if len(sys.argv) > 1 else "/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf"
SIZES = [9, 11, 13, 16, 18, 22, 26, 32]  # pixels: tick labels, axis titles and titles at scale 1, and larger
OUT = Path(__file__).resolve().parent.parent / "cpp" / "bart_font.h"
LICENSE = """Fonts are (c) Bitstream (see below). DejaVu changes are in public domain.
Bitstream Vera Fonts Copyright: Copyright (c) 2003 by Bitstream, Inc. All Rights Reserved. Bitstream Vera is a trademark of Bitstream, Inc.
Permission is hereby granted, free of charge, to any person obtaining a copy of the fonts accompanying this license ("Fonts") and associated
documentation files (the "Font Software"), to reproduce and distribute the Font Software, including without limitation the rights to use, copy,
merge, publish, distribute, and/or sell copies of the Font Software, and to permit persons to whom the Font Software is furnished to do so, subject
to the following conditions: The above copyright and trademark notices and this permission notice shall be included in all copies of one or more of
the Font Software typefaces. The Font Software may be modified, altered, or added to, and in particular the designs of glyphs or characters in the
Fonts may be modified and additional glyphs or characters may be added to the Fonts, only if the fonts are renamed to names not containing either
the words "Bitstream" or the word "Vera". This License becomes null and void to the extent applicable to Fonts or Font Software that has been
modified and is distributed under the "Bitstream Vera" names. The Font Software may be sold as part of a larger software package but no copy of one
or more of the Font Software typefaces may be sold by itself. THE FONT SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO ANY WARRANTIES OF MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT OF COPYRIGHT, PATENT,
TRADEMARK, OR OTHER RIGHT. IN NO EVENT SHALL BITSTREAM OR THE GNOME FOUNDATION BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, INCLUDING ANY
GENERAL, SPECIAL, INDIRECT, INCIDENTAL, OR CONSEQUENTIAL DAMAGES, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF THE USE
OR INABILITY TO USE THE FONT SOFTWARE OR FROM OTHER DEALINGS IN THE FONT SOFTWARE."""


def main():
    pixels, sizes = [], []
    for size in SIZES:
        font = ImageFont.truetype(FONT, size)
        ascent, descent = font.getmetrics()
        glyphs = []
        for code in range(32, 127):
            ch = chr(code)
            advance = round(font.getlength(ch))
            left, top, right, bottom = font.getbbox(ch) if ch != " " else (0, 0, 0, 0)
            w, h = max(0, right - left), max(0, bottom - top)
            image = Image.new("L", (max(w, 1), max(h, 1)), 0)
            if w and h:
                ImageDraw.Draw(image).text((-left, -top), ch, font=font, fill=255)
            glyphs.append((advance, left, top, w, h, len(pixels)))
            if w and h:
                pixels.extend(image.tobytes())
        sizes.append((size, ascent, descent, glyphs))
    lines = ["// Made by bindings/plot/make_font.py from " + Path(FONT).name + ": do not edit.", "//"]
    lines += ["// " + line for line in LICENSE.splitlines()]
    lines += ["#ifndef BART_FONT_H", "#define BART_FONT_H", "", "#include <cstdint>", "", "namespace bart {", "namespace font {", "",
              "// a glyph: advance, the offsets of its box from the pen (left) and from the top of the line (top), its size, where its coverage starts",
              "struct Glyph {", "  std::int16_t advance, left, top, width, height;", "  std::int32_t offset;", "};",
              "struct Size {", "  int pixels, ascent, descent;", "  Glyph glyphs[95];  // characters 32, ..., 126", "};", "",
              f"constexpr int NUM_SIZES = {len(SIZES)};", "constexpr Size SIZES[NUM_SIZES] = {"]
    for size, ascent, descent, glyphs in sizes:
        body = ", ".join("{%d, %d, %d, %d, %d, %d}" % g for g in glyphs)
        lines.append(f"    {{{size}, {ascent}, {descent}, {{{body}}}}},")
    lines += ["};", "", f"constexpr std::uint8_t COVERAGE[{len(pixels)}] = {{"]
    for i in range(0, len(pixels), 40):
        lines.append("    " + ",".join(str(v) for v in pixels[i:i + 40]) + ",")
    lines += ["};", "", "}  // namespace font", "}  // namespace bart", "", "#endif", ""]
    OUT.write_text("\n".join(lines))
    print(f"{OUT}: {len(SIZES)} sizes, {len(pixels)} bytes of coverage")


if __name__ == "__main__":
    main()
