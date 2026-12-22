# The MATLAB toolbox in two builds, one ready to run

## NEWS: Other
* The MATLAB toolbox comes in two files: `bartmachine-X.Y.Z-full.mltbx`, with the compiled MEX files for Windows, Linux and macOS inside, so that nothing
  needs compiling, and `bartmachine-X.Y.Z-sources-only.mltbx`, which is compiled with `make`.

## FINISHED: 2.3.0, Releasing the other languages
@@FINISHED@@

## ROADMAP
- 2.3.0, "Releasing the other languages: the work done once": remove the item **MATLAB** (whether the toolbox gets its own repository): it does not
  (decided by the maintainer on 2026-12-22; `changes/matlab-julia-release-steps.md` of lang-parity records the decision).
- 2.3.0, same section, new: `release-matlab.yml` with the two builds has not run on GitHub: look at its first rehearsal, in particular the job `full`
  on Windows and macOS.
- 2.3.0, same section, new: add the font of `bindings/cpp/bart_font.h` (Bitstream Vera licence) to the `LICENSES` that `bindings/vendor.py` writes.
