# The MATLAB toolbox in two builds, one ready to run

## NEWS: Other
* The MATLAB toolbox comes in two files: `bartmachine-X.Y.Z-full.mltbx`, with the compiled MEX files for Windows, Linux and macOS inside, so that nothing
  needs compiling, and `bartmachine-X.Y.Z-sources-only.mltbx`, which is compiled with `make`.

## FINISHED: 2.3.0, Releasing the other languages
- [x] **The MATLAB toolbox in two builds.** `matlab/package_toolbox.m` makes `bartmachine-X.Y.Z-full.mltbx` (the MEX files of Linux, Windows, macOS on Apple
      silicon and Intel inside; it fails if one is missing) and `-sources-only.mltbx` (for File Exchange), with one toolbox identifier. `release-matlab.yml`
      builds both, installs the full one on the four platforms and tests it without compiling, and attaches both to the release instead of the zips of
      MEX files. A missing MEX file, or one that does not load, gives an error that says to run `make`. Checked: run 51159480750 on GitHub (R2023b) passes the 70
      tests with the installed full build, nothing compiled, on all four platforms, and with the sources-only one on Linux; R2026b on Linux passes
      them with the installed full build too (`matlab/TESTED.md`).
- [x] **Defects of the toolbox found on the way**: `make` failed in the read-only folder where R2026b installs a toolbox; the Linux MEX file built with
      R2023b asked for an executable stack, which glibc 2.41 and later refuse; the zip of the Windows MEX file lacked its folder;
      the Octave package was tested with the checkout's `.m` files in front of its own on the path, now with a copy of the tests alone.

## ROADMAP
- 2.3.0, "Releasing the other languages: the work done once": remove the item **MATLAB** (whether the toolbox gets its own repository): it does not
  (decided by the maintainer on 2026-12-22; `changes/matlab-julia-release-steps.md` of lang-parity records the decision).
- 2.3.0, same section, new: look at the next rehearsal of `release-matlab.yml`: it must pass the new check that the Linux MEX file asks for no executable
  stack, and the job of the Octave package (it failed in run 51159480750, because of the path of its tests).
- 2.3.0, same section, new: add the font of `bindings/cpp/bart_font.h` (Bitstream Vera licence) to the `LICENSES` that `bindings/vendor.py` writes.
