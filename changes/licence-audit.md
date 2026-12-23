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
- Done since (2026-12-23): the license fields of Python, npm, RubyGems, crates.io, Hex, Packagist and Octave name every license of the engine, Maven Central lists them, and NuGet takes the
  file `LICENSES`; and `release-python.yml` attaches the exact sources of the GCC libraries in the Linux wheels to every GitHub release of the Python package
  (`scripts/collect_gcc_sources.py`).
- Decided by the maintainer (2026-12-23), nothing left to do: `msvcp140.dll` and `vcomp140.dll` stay in the Windows wheels (the Visual Studio license allows to distribute them unmodified
  with an application whose users agree to terms that protect them; `LICENSES_WHEELS` says so); StataCorp's `stplugin.c` stays (it is not in the repository: the build downloads it
  from https://www.stata.com/plugins/, whose instructions are to compile it unchanged, and which says that compiled plugins may be distributed); the image of the MCP server has no MIT
  label any more, and `mcp/README.md` says which licenses it holds.
