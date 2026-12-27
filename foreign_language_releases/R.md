# Releasing the R package `bartMachine` to CRAN

The release instructions of the other languages are in
[README.md](README.md) and the files next to it. This one follows their outline for the R package.

## Start here

```sh
foreign_language_releases/ready_releases.sh --check R
```

It leaves `temp_install/R/out/bartMachine_X.Y.Z.tar.gz` (`R CMD build` with `BARTMACHINE_PORTABLE=1` and `--compact-vignettes=gs+qpdf`, checked
for build products) and, with `--check`, the result of `R CMD check --as-cran` on it in `temp_install/R/out/bartMachine.Rcheck/`, followed by
`scripts/check_global_state_for_cran.R`. Run it on the release commit (see "Before the run" below) with a clean `git status`; every step below
assumes it ran cleanly there: 0 errors, 0 warnings, and every note explained in `cran-comments.md`.

## Release, step by step

1. **The checks the script does not run**, on the release commit: `scripts/dev/run checks`, `scripts/dev/run test-cpp`,
   `scripts/dev/run sanitize` and `scripts/dev/run sanitize thread`.
2. **Remote checks.** GitHub Actions `R-CMD-check` (Ubuntu R-devel, release and oldrel-1, macOS, Windows R-devel and release, and the job with
   hard dependencies only), and by hand `cpp-checks` (sanitizers, valgrind, fuzzing). All must pass on the release commit.
   **The vignette's links must be live**: its table of the other languages links each language's page on the site,
   `https://kapelner.github.io/bartMachine/<language>/`, which exists only once `pkgdown.yaml` has deployed from `master` with that
   language's vignette job passing (`language-vignettes.yml`; a failed language gets no page). Before submitting, after the merge to
   `master` and the site's deploy, `Rscript -e 'urlchecker::url_check("bartMachine")'` (or R CMD check's URL note) must report none of
   them; until then R CMD check lists them as broken, which is expected.
3. **win-builder and mac-builder:**

   ```sh
   scripts/release_tarball.sh --submit [commit]
   ```

   It builds its own tarball from `git archive` of the commit, runs the static checks, `scripts/sync_version.py --check` and the portability
   check of the default build (none of which `ready_releases.sh` does), runs `R CMD check --as-cran` again, and uploads that tarball to
   win-builder (R-devel, R-release, R-oldrelease) and mac-builder. The results come by e-mail within an hour or so.
4. **Reverse dependencies.** The maintainers of the seven packages that use bartMachine must have had the notes in `metadata/maintainer_notes/`
   (git-ignored) two weeks before the submission. Rerun, on the release commit:

   ```sh
   scripts/dev/run revdep-direct OUT.rds          # compare with scripts/revdep/compare_direct.R
   scripts/revdep/check_packages.sh <their tarballs> <library with 1.4.5> <library with the release>   # or the manual workflow revdep-check
   ```
5. **`bartMachine/cran-comments.md`**: fill in its TODOs: the remote test environments and their results (step 2, and win-builder
   and mac-builder from step 3), the reverse-dependency table of this version, and the date the maintainers were told. Keep the paragraph
   saying that bartMachineJARs can be archived after this version.
6. **Submit** at <https://cran.r-project.org/submit.html>: upload `temp_install/R/out/bartMachine_X.Y.Z.tar.gz`, paste `cran-comments.md` into
   the comments box, and click the link in the confirmation e-mail.
7. **If CRAN writes back**, reply to that e-mail, fix, raise the version only if asked, rerun the script and steps 1 to 3, and resubmit with a
   line in `cran-comments.md` saying what changed.
8. **After acceptance:**

   ```sh
   git tag -a vX.Y.Z -m "bartMachine X.Y.Z"
   git push origin vX.Y.Z
   ```

   Make a GitHub release of the tag with the NEWS section, and let `pkgdown` deploy the site. Merge the release branch into `master` if it has
   not been merged. Then raise the version in `DESCRIPTION` to the next development version and run `scripts/sync_version.py`.
9. **Announce** (see "Announcing" below).

## Explanations

### The package and the sources of this file

Notes for the maintainer. Package: `bartMachine/` in kapelner/bartMachine, version in `bartMachine/DESCRIPTION` (2.3.0 now; it is the one
place the version is written, `scripts/sync_version.py` copies it). This is drawn from the repository's own release tools and
`CONTRIBUTING.md`. CRAN's rules are summarized from its policies and its submission page, not re-read for this file: read
<https://cran.r-project.org/web/packages/policies.html> and <https://cran.r-project.org/submit.html> before a submission. Open items of the
release are in ROADMAP.md, "CRAN release of 2.3.0 or later".

### Before the run: the release commit

- **1.4.5 first.** CRAN must already have 1.4.5 (the last Java version, released from its own worktree, never from this checkout): users need
  its `bart_machine_export()` to convert their saved models, and the vignette sends them to the CRAN archive for it.
- **Documents.** `bartMachine/NEWS.md` has the release's heading and every user-visible change. The `changes/` entries are merged
  (`scripts/dev/merge_changes.sh`). The vignette is rebuilt and fresh (the workflow `vignette-freshness`), and `scripts/sync_version.py --check`
  passes.
- **Reverse dependencies.** Two weeks before submitting, send the notes in `metadata/maintainer_notes/` to the maintainers of the seven
  packages that use bartMachine. bartMan needs a new version (its `extractTreeData()` calls the Java object of 1.x), and bartXViz's `barps()`
  reads the old interval column names. `revdep-direct` calls every function of those packages that reaches bartMachine, since most of their
  own checks never do; `check_packages.sh` runs their `R CMD check` with each version.

### What the script does for R

`ready_releases.sh R` copies the package's files that git would commit (tracked and new, not ignored) from the working tree into
`temp_install/R/out/src/` and builds there, never in the working tree (where `configure` writes into `src/`; AGENTS.md). The copy keeps the
vignette, so the build and the check include it, as `scripts/dev/run check` does. It refuses a tarball with `.o`, `.so` or `.dll` files or
the generated `src/` files (`unity_*`, `Makevars`, `bartmachine_build_flags*`). With `--check` it runs `R CMD check --as-cran` with an empty
user `Makevars` (so the flags of `~/.R/Makevars` are not reported), `BARTMACHINE_PORTABLE=1` and `NOT_CRAN=true`, then
`scripts/check_global_state_for_cran.R` (no options, seeds or files left changed). It builds from the working tree, so it is the release
commit's tarball only with a clean `git status`.

`scripts/release_tarball.sh [commit]` (without `--submit`) is the older way to do the same: it builds from `git archive` of the commit (so
nothing uncommitted gets in), runs the static checks, checks that the default build is portable and that no build products are in the tarball,
runs `R CMD check --as-cran` without `~/.R/Makevars`, and prints the tarball's path. With `--submit` it also uploads that tarball (step 3).
Built from the same commit, its tarball and the script's hold the same sources.

### Accounts and one-time setup

- CRAN has no accounts. A submission is confirmed by a link e-mailed to the maintainer named in `DESCRIPTION` (`Maintainer` / the `cre` role
  of `Authors@R`). That address must work and must be the one CRAN already has for the package. A change of maintainer address is confirmed
  from the old address.
- Tools: R-devel and R-release, `qpdf` and Ghostscript (for `--compact-vignettes=gs+qpdf`), a TeX installation for the PDF vignette, and the
  packages of `Suggests` (the check runs everything they gate).
- `git config core.hooksPath scripts` once per clone (the pre-push hook runs the static checks and the tests).

### The name

`bartMachine` has been on CRAN since 2013. CRAN has 1.4.4. Nothing to reserve.

### Binaries

CRAN builds the Windows and macOS binaries itself from the source tarball. Nothing is uploaded but `bartMachine_X.Y.Z.tar.gz`. The tarball
must build with the portable flags: `BARTMACHINE_PORTABLE=1`, no `-march=native`, no build products inside. `scripts/release_tarball.sh` checks
both; `ready_releases.sh` checks the second and builds with the first.

### Tokens

None. The upload is the web form at <https://cran.r-project.org/submit.html> (or `devtools::submit_cran()`, which uses the same form), then the
confirmation link in the e-mail.

### Dry run

The script's `--check` run and step 3 are the dry run: the tarball CRAN would get, checked locally and on win-builder and mac-builder, without a
submission. R-hub (`rhub::rhub_check()`, run on GitHub Actions) adds more platforms if a note needs checking on one (not set up in this
repository).

### Review and automated checks

A submission first goes through CRAN's incoming checks (the same `--as-cran` checks, on Windows and Debian, and the reverse dependencies). A
note or a broken reverse dependency sends it to a person, who may ask for changes by e-mail (step 7). After acceptance CRAN keeps checking the
package on all its platforms every day (<https://cran.r-project.org/web/checks/check_results_bartMachine.html>). A failure there comes with a
deadline (usually two weeks) to fix it before the package is archived.

Things CRAN looks for in this package: no `-march=native` or other non-portable flags in the default build. Examples and tests use at most 2
cores (`OMP_THREAD_LIMIT`, and the package's own core count). Nothing writes outside `tempdir()`, and no options or seeds stay changed. A
tarball under CRAN's size limit (`--compact-vignettes`). The licence and copyright notices of the bundled code in `inst/COPYRIGHTS`.

### Tags

Plain `vX.Y.Z` tags are the R package's; the other languages tag `<folder>-vX.Y.Z` ([README.md](README.md)).

### Announcing

The NEWS section as the GitHub release. The README's install line already points at CRAN. Mention the release where the users are: the
package's GitHub page and the maintainers of the reverse dependencies. CRAN's own pages update by themselves.

### Later releases and withdrawing a bad one

- A version on CRAN cannot be replaced or deleted. A bad release is fixed by a new version (patch number up). CRAN asks for no more than one
  release every one to two months, except for fixes it asks for.
- A package can be archived on request or by CRAN after an unfixed failure. Its versions stay in the CRAN archive, where users install them with
  `remotes::install_version()`.
- The other languages follow the engine's major.minor (ROADMAP.md, "Versions"). An R release that changes existing results or the format
  of existing model files raises the minor version, and every language is released with it. One that only adds options or models may be a patch release (README.md, "Versions"). A fix to R's own layer alone is a patch release of R only.
