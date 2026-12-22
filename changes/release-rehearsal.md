# The first runs of the release workflows on GitHub (2.3.0)

Every release workflow now also runs as a rehearsal, on pushes to the version branches that touch it or what it builds from: everything but
publishing. Publishing steps run on the release tags only. (`workflow_dispatch` cannot start a workflow whose file is not on `master`.)

## ROADMAP
In "Releasing the other languages: the work done once", move to FINISHED (first runs of 2026-12-22, commit af98f0e, branch `release-rehearsal`):
- **One reusable workflow for the five native libraries**, **Python**, **JavaScript**, **Java and C#**, **PHP and Swift**, **Go**, **Rust and Erlang**.

Stay open:
- **MATLAB**: the toolbox and the Octave package pass; the four MEX jobs failed (below). Fixed and waiting for a run: Linux, Windows, tables. Open:
  three printed summaries on Intel Macs. The decision on a repository of the toolbox's own is the maintainer's (`v2.3.0-lang-publish.md`).
- **Julia**: the Yggdrasil recipe was run (below). `julia-docs.yml` failed only because the page compares its numbers with R's from before the engine
  change of `sample_k`. `julia/docs/src/vignette.md` now names the lines of the new `bindings/vignette/r_outputs.txt`; the manual builds with
  both here, and the workflow passes once both are pushed. `julia-tagbot.yml` and the step of `pkgdown.yaml` run only from `master`.

## FINISHED: 2.3.0, Releasing the other languages
- [x] **One reusable workflow for the five native libraries** (`native-libraries.yml`, run 51035888679): all five build and reproduce the 300 numbers of
      `predictions.csv` exactly on a runner of their own platform. Linux needs glibc 2.23 at most (limit 2.28); macOS is for 11.0 and later, one
      thread; `bart.dll` needs only Windows' own DLLs. `macos-14` is retired: `macos-15` and `macos-15-intel`, so no Rosetta.
- [x] **Python** (`release-python.yml`, run 51035888764): the sdist and 24 wheels (CPython 3.11 to 3.14; manylinux and musllinux on x86_64 and aarch64, macOS arm64
      and x86_64, Windows), each tested with the reference models. delvewheel puts `vcomp140.dll` and `msvcp140.dll` into the Windows wheels.
      The TestPyPI job ran on every push event; it now needs the tag (or the box ticked by hand).
- [x] **JavaScript** (`release-js.yml`, run 51035888691): five prebuilds, the wasm files, the tarball, installed with scripts off and checked on five platforms.
- [x] **Java and C#** (`release-java.yml`, run 51035888861; `release-csharp.yml`, run 51035888840): the jar and the NuGet package with the five libraries
      reproduce the reference model as a user gets them. Not run: signing and the two uploads, which need the maintainer's accounts.
- [x] **PHP and Swift** (`split-php-swift.yml`, run 51035888894): the split, the release commit and its tests. Not run: the pushes, which need the two
      repositories and their deploy keys.
- [x] **Go** (`release-go.yml`, run 51035888865): the release commit with the engine, `go vet`, `go test`, the local tag. Not run: the push of branch and tag.
- [x] **Rust and Erlang** (jobs `packaging` of `languages.yml`): `cargo publish --dry-run` of both crates and `rebar3 hex build` pass (runs 50873878467
      and 51035888686).
- [x] **The Yggdrasil recipe run with BinaryBuilder** 0.6.6 for x86_64-linux-gnu-cxx11, x86_64-linux-musl-cxx11, x86_64-w64-mingw32-cxx11 and aarch64-apple-darwin.
      The first library reproduces the reference numbers. Fixed: the dqrng tarball's URL was a 404 (now CRAN's Git mirror, by commit), and
      MinGW's import library was installed beside the DLL. The commit hash is one of the development of 2.3.0: put the released one before the
      pull request.
- [x] **MATLAB, found by the first run with R2023b** (run 51035888817; only R2026b was tested before):
      - `toColumns.m` refused tables, since `exist('istable', 'file')` is false in R2023b: now `isa(X, 'table')`.
      - Linux: the MEX file needed a newer libstdc++ than MATLAB brings: `make('static')`, which the release uses, links it statically.
      - Windows: MATLAB crashed, since `std::mutex` compiled by Visual Studio 2022 17.10 or later does not work with the older `MSVCP140.dll` that
        MATLAB loads: compiled with `_DISABLE_CONSTEXPR_MUTEX_CONSTRUCTOR`.

## NEWS
- MATLAB: `bartmachine` takes tables in releases such as R2023b, and no longer crashes there on Windows.
