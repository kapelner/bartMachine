# The first runs of the release workflows on GitHub (2.3.0)

Every release workflow now also runs as a rehearsal, on pushes to the version branches that touch it or what it builds from: everything but
publishing. Publishing steps run on the release tags only. (`workflow_dispatch` cannot start a workflow whose file is not on `master`.)

The passed runs and what is left of MATLAB and Julia are in FINISHED.md and ROADMAP.md already (2026-12-22). The entries below wait for a
passing run of `release-matlab.yml`.

## FINISHED: 2.3.0, Releasing the other languages
- [x] **MATLAB, found by the first run with R2023b** (run 51035888817; only R2026b was tested before):
      - `toColumns.m` refused tables, since `exist('istable', 'file')` is false in R2023b: now `isa(X, 'table')`.
      - Linux: the MEX file needed a newer libstdc++ than MATLAB brings: `make('static')`, which the release uses, links it statically.
      - Windows: MATLAB crashed, since `std::mutex` compiled by Visual Studio 2022 17.10 or later does not work with the older `MSVCP140.dll` that
        MATLAB loads: compiled with `_DISABLE_CONSTEXPR_MUTEX_CONSTRUCTOR`.

## NEWS
- MATLAB: `bartmachine` takes tables in releases such as R2023b, and no longer crashes there on Windows.
