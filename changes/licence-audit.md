# Every package ships the full licenses of what is in it

## NEWS: Other
* The packages for the other languages carry the full text of every license of the code in them: bartMachine's own, those of Eigen, Boost and the plotting font, and
  those of the runtime libraries in the compiled files. In Stata: `help bartmachine_licenses`.

## FINISHED: 2.3.0, Releasing the other languages
- [x] **The licenses of all packages.** `LICENSES` gave only web addresses for the MPL 2.0 (Eigen) and Boost's license, and left out the BSD licenses (Intel, F. Giesen)
      and the Apache License of files inside Eigen, and what the builds add: the MinGW-w64 runtime and winpthreads (Windows libraries of Java, C#, PHP, Stata),
      pybind11 (wheels), node-addon-api, node-gyp and LLVM's OpenMP library (Node prebuilds), Emscripten, musl and LLVM's libraries (WebAssembly). One file now
      has all the texts, `bindings/LICENSES`; `bindings/vendor.py` copies it into every engine, and the jar, the NuGet package, the Julia recipe,
      `cmake --install` of `bindings/c` and the Stata package (as `bartmachine_licenses.sthlp`, in place of the font's help file) take the same file.
      The Stata package had neither the MIT license nor the notices of Eigen and Boost. `bindings/LICENSES_WHEELS` (GPL 3, GCC Runtime Library Exception, where
      the sources are) goes into the Python packages, because auditwheel copies `libgomp`, and in the musllinux wheels `libstdc++` and `libgcc_s`, into wheels.
      `vendor.py` stops on a header whose license is not in `LICENSES`, and `scripts/test_checks.py` (`scripts/dev/run checks`) tests that, the texts
      (by hash) and that each package still names the file. The license fields of the packages that publish the sources of Eigen but said only MIT (Hex,
      Packagist, Octave) name the others too, and that of `bartmachine-sys` CC0.

## ROADMAP
- `changes/font-licence.md`: its NEWS bullet and FINISHED entry are superseded by these (LICENSES now has the font's license, `bartmachine_font_license.sthlp` is gone);
  the pull request to Yggdrasil must name a commit that has `bindings/LICENSES`.
- 2.3.0, "Releasing the other languages", new, for the maintainer to decide:
  - the Linux wheels carry `libgomp.so` (GPL 3 with the exception), so the GPL asks that its source stays available: keep the links of `LICENSES_WHEELS`, attach
    the source packages to the GitHub release, or link `libgomp` statically, so that no separate copy is shipped;
  - the license expressions leave out BSD-3-Clause, Apache-2.0 and the font (Python, npm, RubyGems, crates.io, Hex, Packagist), and Maven Central and NuGet
    say MIT alone for a jar and a package with compiled Eigen;
  - StataCorp's `stplugin.c`, compiled into the Stata plugins, states no license: ask StataCorp or keep relying on its page, which speaks of distributing plugins;
  - the sources and terms of the data sets of `benchmark_datasets`, whose help page says only "See vignette for details", and of `datasets/`.
