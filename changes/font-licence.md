# The license of the plotting font goes with every package

## NEWS: Other
* The packages for the other languages carry the license of DejaVu Sans, whose glyphs their plots draw text with.

## FINISHED: 2.3.0, Releasing the other languages
- [x] **The license of the plotting font.** `bindings/cpp/bart_font.h` holds bitmaps of the printable ASCII glyphs of DejaVu Sans 2.37, whose license
      (Bitstream Vera's, with Arev's) must be in every copy. Its text (the copy matplotlib ships, the same as in the font's name table) is in `bindings/plot/LICENSE_DEJAVU`;
      `make_font.py` writes it into the header (which had lacked its last paragraph and the Arev part) and `bindings/vendor.py` into `LICENSES`.
      `vendor.py` stops if a font is vendored without it. The jar, the NuGet package, the Stata package (as a help file that
      `scripts/place_stata_package.sh` adds), the Julia recipe and `cmake --install` of `bindings/c` ship it beside the library. `scripts/test_checks.py`
      (`scripts/dev/run checks`) tests that `vendor.py` stops, and that these five still name the file. The R package does not contain the font.

## ROADMAP
- 2.3.0, "Releasing the other languages: the work done once": the item proposed in `changes/matlab-toolbox-builds.md` (the font of
  `bindings/cpp/bart_font.h` in the `LICENSES` of `bindings/vendor.py`) is done: do not add it.
- Same section, new: the pull request to Yggdrasil must name a commit that has `bindings/plot/LICENSE_DEJAVU`; the one pinned now does not.
