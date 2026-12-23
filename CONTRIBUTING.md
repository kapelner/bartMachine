# Contributing to bartMachine

Thanks for contributing, whether you are a person or an agent. This file is the *procedure*. [`AGENTS.md`](AGENTS.md) is the
*map*: the layout, the toolbox in `scripts/dev/`, the rules of the C++ engine and the invariants. Read it first.

The package is in `bartMachine/`: an R layer over a C++ engine (Rcpp, OpenMP). From 2.0.0 on there is no Java. The 1.4.x line,
the last one with the Java engine, gets only critical fixes. Make those in a worktree of its tag, not on the main line.

## 0. Setup

```sh
# the package's dependencies (Imports, Suggests, LinkingTo)
Rscript -e 'pak::local_install_deps("bartMachine", dependencies = TRUE, ask = FALSE)'
# tools for development, not needed to use the package
Rscript -e 'install.packages(c("testthat", "pkgdown", "remotes"))'
# roxygen2: the development version named in DESCRIPTION (Config/roxygen2/version); CRAN's rewrites the Rd files
Rscript -e 'remotes::install_github("r-lib/roxygen2")'
# the git hooks: static checks and tests before every push, reinstall after pulls that change the compiled code
git config core.hooksPath scripts
```

The C++ tests also need CMake. Sanitizers and fuzzing need clang. A compiler with OpenMP is needed for everything. The default
build is the portable one that CRAN and CI use. `BARTMACHINE_PORTABLE=0` gives a build tuned to your machine, for
benchmarks. See the top of `bartMachine/configure` for all the build variables.

## 1. Building: never in the working tree

`R CMD INSTALL bartMachine` compiles into `bartMachine/src/`, and agents or editors working in the same checkout then collide
with your objects. Always build from a copy into a private library:

```sh
scripts/dev/run install ~/R/bartMachine_mywork    # the working tree, uncommitted edits included
scripts/dev/run install /tmp/lib_1.4.4 v1.4.4      # any commit or tag
```

Then pass the library with `R_LIBS=...`. Don't install into the default library, and don't touch libraries you didn't make.
Heavy work (fits, builds, test runs) holds a machine-wide compute slot through `scripts/dev/compute_slot.sh`, which the
toolbox uses for you. If you share a machine with other agents, see "Sharing the machine" in AGENTS.md.

## 2. Before you start

Make sure the tree is green, so that anything you break is clearly yours.

1. **The R tests: zero failures.** `scripts/dev/run test`, or `scripts/dev/run test test-<name>.R` for one file. The helper
   turns every warning into an error.
2. **The engine:** `scripts/dev/run checks` and `scripts/dev/run test-cpp` (seconds).
3. **Read the plan.** Open work is in [`ROADMAP.md`](ROADMAP.md), done work and the evidence for it in
   [`FINISHED.md`](FINISHED.md). If your change implements a roadmap item, say which. If it is new and not small, propose it
   in an issue first.

## 3. Doing the work

- **Tests before fixes.** For a bug, first add a test that fails, then fix it.
- **New options are off by default, and with them off, seeded results don't change.** Check with
  `scripts/dev/run bit-identity HEAD tree`. If an option needs guarding, add a fit to `scripts/dev/bit_identity_fits.R`.
  Seeded results may change only for a correctness fix, listed in NEWS.md under the fixes that change results.
- **Engine changes (`bartMachine/src/`)** follow the rules in AGENTS.md: the core stays free of R, OpenMP appears only in
  `bart_parallel.h`, results don't depend on the thread count, and long calls can be interrupted. `scripts/dev/run checks`
  enforces them. A change to what the sampler does needs evidence that it still samples the right posterior:
  `calibration/stationarity/exact_check.R`, and for larger changes the calibration study.
- **Argument names** follow the scheme of 2.1.0 (the table at the top of `bartMachine/NEWS.md`). Arguments after `...` are
  matched by full name only. A rename keeps the old name working, with a warning, until the next major version
  (`RENAMED_ARGUMENTS` in `R/bart_package_builders.R`).
- **Documentation** is roxygen in `bartMachine/R/`. Regenerate with `roxygen2::roxygenise("bartMachine", roclets = "rd")`, and
  after changing an Rcpp export run `Rcpp::compileAttributes("bartMachine")`. Never edit `man/` or `RcppExports.*` by hand.
- **Every user-visible change** gets a bullet in `bartMachine/NEWS.md`. A finished roadmap item moves to FINISHED.md, with
  its evidence. When several agents work at once, write these as `changes/<topic>.md` instead (see `changes/README.md`).

## 4. Before you push

On the final state of your branch, in order:

1. `scripts/dev/run checks`: the static checks of the engine.
2. `scripts/dev/run test`: the R tests, zero failures.
3. `scripts/dev/run test-cpp`, and for engine changes `scripts/dev/run sanitize` and `scripts/dev/run sanitize thread`.
4. `scripts/dev/run check`: `R CMD check --as-cran` on a copy with the vignette. Zero errors and zero warnings, and any
   note must be explained in `bartMachine/cran-comments.md`.
5. If your change could affect speed, `scripts/speed/run_ab.sh <base library> <your library> timings.csv`. A slowdown must be
   explained or fixed.
6. If you changed roxygen comments, the regenerated `man/` files belong in the same commit.

The `pre-push` hook runs 1 and 2 for you.

## 5. Opening the pull request

- Open it against `master`. A push to a version branch (`v*`) that changes the R package runs `R-tests`, a light check on three
  systems. The full CI runs only for `master` and pull requests: `R-CMD-check` (the CRAN platforms, no-Suggests,
  incoming), `cpp-checks` (static checks, the engine with GCC and clang, sanitizers, fuzzing, macOS arm64), `parity` (`scripts/check_parity.py`, also when only a language changes), `test-coverage`,
  `speed-benchmark`, `pkgdown` and `vignette-freshness`. All must be green. If you think a red job is unrelated, say so in the
  pull request, with the link to the run.
- Keep it scoped: one feature or fix, with its tests, docs, NEWS bullet and roadmap update.
- Commit messages: an imperative subject, and a body explaining *why*. Commits and pull requests written by agents carry the
  attribution lines their tools add.
- The manual workflows (`calibration-study`, `revdep-check`, `cv-alpha-study`, `defaults-study`) are for the maintainer to run
  before a release or for a study. Ask if your change needs one.

## 6. Bugs, features, questions

Open an issue at <https://github.com/kapelner/bartMachine/issues>. For a bug, include the version
(`packageVersion("bartMachine")` and `bart_machine_build_info()`), a minimal reproducer with `seed` set, and what you expected.
A result that looks statistically wrong (coverage, bias, an R-hat that won't settle) is a bug: report it the same way. Security
problems go through [`SECURITY.md`](SECURITY.md), not a public issue.

By contributing you agree that your work is licensed under the repository's [MIT license](LICENSE).
