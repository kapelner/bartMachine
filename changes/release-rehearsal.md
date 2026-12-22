# The first runs of the release workflows on GitHub (2.3.0)

Every release workflow now also runs as a rehearsal, on pushes to the version branches that touch it or what it builds from: everything but
publishing. Publishing steps run on the release tags only. (`workflow_dispatch` cannot start a workflow whose file is not on `master`.)

The passed runs and what is left of MATLAB and Julia are in FINISHED.md and ROADMAP.md already (2026-12-22). The entries below wait for a
passing run of `release-matlab.yml`.

## ROADMAP
"Releasing the other languages": the item **Julia** keeps only `julia-tagbot.yml` and the step in `pkgdown.yaml`, which run from `master`, and the commit
of the release in the Yggdrasil recipe: `julia-docs.yml` passes (run 51066540832 on `v2.3.0`, commit 207b577). In the same push the native
libraries, Python, JavaScript, Java, C#, PHP, Swift and Go passed again.

## FINISHED: 2.3.0, Releasing the other languages
- [x] **MATLAB, found by the first run with R2023b** (run 51035888817; only R2026b was tested before):
      - Tables, and columns and responses that are categorical, were refused, since `exist('istable', 'file')` is false in R2023b: `isa(X, 'table')`
        and so on everywhere, with a test of string and categorical responses.
      - Linux: the MEX file needed a newer libstdc++ than MATLAB brings: `make('static')`, which the release uses, links it statically.
      - Windows: MATLAB crashed, since `std::mutex` compiled by Visual Studio 2022 17.10 or later does not work with the older `MSVCP140.dll` that
        MATLAB loads: compiled with `_DISABLE_CONSTEXPR_MUTEX_CONSTRUCTOR`.
      - Intel Macs: three printed summaries had trailing zeros ("61.0000000000000"), since MATLAB runs the x87 unit at 53 bits of precision (control word
        0x127f): `text_scientific()` counts the digits without long double (328fb1c).
- [x] **Java: `theGarbageCollectorFreesModels` ran over its 120 s on a Windows runner** (run 51066541024), and `release-java.yml` runs it: it now makes 5 GB
      of models as measured in memory, not in the file, about a third of the copies (af0234c). A leak still shows: 1,630 copies take 6.4 GB when they
      are kept and 0.33 GB when they are freed, against the limit of 3 GB.

## NEWS
- MATLAB: `bartmachine` takes tables and categoricals in releases such as R2023b, and no longer crashes there on Windows.
