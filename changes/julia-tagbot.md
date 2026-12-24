# Julia: TagBot may report a release it could not make, and what was tested of the steps that run from `master`

## FINISHED: 2.3.0, Releasing the other languages
- [x] **Julia: what can be tested before the release** (2026-12-23):
      - `julia-tagbot.yml` compared with TagBot 1.26.3's `example.yml` and README: it had `issues: read`, so TagBot could not have opened the issue in which it
        reports a release that it could not make; now `issues: write`. `foreign_language_releases/julia.md` says to register a commit that changes no workflow file.
      - The step of `pkgdown.yaml` that adds the Julia manual, run in a scratch repository: without a `gh-pages` branch and without `julia/` in it, it goes on
        ("no Julia manual yet"); with it, the manual is copied, the link `stable` included.
      - The Yggdrasil recipe, run again with BinaryBuilder on 84a3c1d, since the engine had changed: x86-64 Linux (glibc and musl), Windows and macOS arm64 build,
        each with `bart.h` and both licence files; the glibc library reproduces the 300 reference numbers exactly.
