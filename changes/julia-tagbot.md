# Julia: TagBot may report a release it could not make, and what was tested of the steps that run from `master`

## FINISHED: 2.3.0, Releasing the other languages
- [x] **Julia: what can be tested before the release** (2026-12-23):
      - `julia-tagbot.yml` compared with TagBot 1.26.3's `example.yml` and README: it had `issues: read`, so TagBot could not have opened the issue in which it
        reports a release that it could not make; now `issues: write`. `foreign_language_releases/julia.md` says to register a commit that changes no workflow file.
      - The step of `pkgdown.yaml` that adds the Julia manual, run in a scratch repository: without a `gh-pages` branch and without `julia/` in it, it goes on
        ("no Julia manual yet"); with it, the manual is copied, the link `stable` included.
