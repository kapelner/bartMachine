# Notes for agents working in this repository

Read this before changing anything. It is short on purpose and points to the documents that hold the details. The procedure for
a change, from setup to pull request, is in [`CONTRIBUTING.md`](CONTRIBUTING.md); security reports go through
[`SECURITY.md`](SECURITY.md).

## Before you start

- **Read the claims.** `scripts/dev/claims` lists which session works on which paths now (`.agents/claims/README.md`). Leave
  claimed paths alone, or message the claiming session first. Before a large piece of work, write your own claim.
- **One release line per checkout.** This checkout follows the line under development. Work on an older line (1.4.x, the last
  Java release) goes in its own worktree, from its tag or commit, never by switching this checkout.
- **Never stage, commit or revert files you did not change.** Stage by name, never `git add -A`. Commit or push only when asked; your own branch you may commit to and push, to test it on GitHub.
- **Merge locally.** A finished branch is merged into the release branch (such as `v2.4.0`) in the main checkout
  (`git -C <main checkout> merge <branch>`), one session at a time and with a clean working tree. Only that checkout pushes the
  release branch, and only when the maintainer asks. Worktrees push only their own branch, to test it on GitHub ("Tests" below), without asking.
- **Turn the hooks on once per clone**: `git config core.hooksPath scripts`. `pre-push` runs the static checks and the tests
  against a private install; `post-merge` and `post-rewrite` refresh the graft index after pulls. No hook reinstalls the package.

## Layout

| Path | What it is |
|---|---|
| `R/` | the R package |
| `R/R/` | the R layer: checks arguments, calls the engine, shapes results |
| `R/src/` | the C++ engine. Everything but `rcpp_bart.cpp`, `build_info.cpp` and `RcppExports.cpp` is free of R |
| `R/tests/testthat/` | the R tests |
| `R/inst/export_format.md` | the specification of the model file (`bart_machine_export` / `bart_machine_import`) |
| `bindings/` | the C and C++ interfaces (`c/bart.h`, `cpp/bart.hpp`), `CONTRACT.md` (what every binding does), `parity.csv` (R's exports and their names in every language), the shared `reference/` models, `vignette/` (the data and R outputs every language's vignette uses), `plot/` and `vendor.py`; the 13 language packages are in their own root folders (`python/`, `julia/`, ... `swift/`), released per `foreign_language_releases/` |
| `skills/bartmachine/` | the Agent Skill for agents that *use* bartMachine, with tested recipes (`scripts/dev/run skill-recipes`) |
| `mcp/` | the MCP server's README, tests (`scripts/dev/run mcp-test`), Dockerfile and registry entry; its code is `R/inst/mcp/`, started by `bartMachine::mcp_serve()` |
| `.claude-plugin/` | the Claude Code plugin and marketplace manifests (the skill plus the MCP server) |
| `cpp_tests/` | tests of the engine without R (Catch2, CMake), sanitizers, fuzzing, benchmarks: read `cpp_tests/README.md` |
| `calibration/` | the calibration study (`run_study.R`, `analyze_study.R`) and investigations |
| `scripts/` | static checks, hooks, release and benchmark scripts; `scripts/dev/` is the toolbox below |
| `ROADMAP.md` | open work only, by version |
| `FINISHED.md` | done work, with the evidence; checked roadmap items move here |
| `R/NEWS.md` | user-visible changes, one bullet each |

## The toolbox: `scripts/dev/`

Use these instead of calling `R CMD INSTALL`, `cmake` or `testthat` by hand. Each ends with one line
`RESULT <task> ok|fail <details>`; read that instead of the log.

| Command | What it does |
|---|---|
| `scripts/dev/run` | lists the tasks |
| `scripts/dev/run checks` | the static checks of the C++ sources (below), and the parity of the languages with R (`bindings/parity.csv`) |
| `scripts/dev/run build` | compile from a copy, for compiler errors |
| `scripts/dev/run install LIB [REF]` | install the working tree, or commit REF, into your private library LIB |
| `scripts/dev/run test [FILE...]` | R tests; with `R_LIBS=LIB` against that install, else a throw-away install of the working tree |
| `scripts/dev/run test-cpp` | `cpp_tests/` with CMake and ctest (seconds) |
| `scripts/dev/run sanitize [address\|thread]`, `fuzz [SECONDS]` | the engine under sanitizers, the fuzz harnesses (clang) |
| `scripts/dev/run check` | `R CMD check --as-cran` on a copy, vignette included |
| `scripts/dev/run bit-identity BEFORE AFTER` | same seeded fits in two versions (a commit, or `tree`), compared with `identical()` |
| `scripts/dev/run test-lang LANG\|all` | a language's package tests (or all 13) on this machine, from a copy; missing toolchains are skipped. Only for what GitHub does not run ("Tests" below) |
| `scripts/dev/run calibration-smoke`, `revdep-direct OUT.rds`, `bench`, `llms-txt DIR`, `skill-recipes`, `mcp-test` | as named |
| `scripts/dev/run vignettes LANG\|all` | every language's vignette end to end, as CI runs them, numbers compared with R's (`scripts/dev/vignettes.sh`) |
| `scripts/dev/run clean-tmp [--delete] [--hours N]` | list or delete idle folders with automatic temp names in `/tmp` (in memory here); never a folder that somebody named or that is in use |
| `scripts/dev/compute_slot.sh [--threads N] CMD...` | run CMD holding a machine-wide compute slot |
| `scripts/dev/run_copy.sh PARENT SCRIPT [ARGS]` | run a long job from a copy of its script, in a new run directory with its provenance |
| `scripts/dev/claims [PATH...]` | the current claims, or who claims PATH |
| `scripts/dev/merge_changes.sh` | the entries of `changes/`, ready to merge |

## Sharing the machine

- **Every model fit, build, test run, sanitizer or fuzz run holds a compute slot** (`compute_slot.sh`; the toolbox does it for
  you). There are 2 slots, each with cores / 2 threads. `pgrep` in a sandbox sees only your own processes, so you cannot judge
  the load yourself. The machine (WSL, 12 cores, 41 GB) has crashed with 7 heavy processes at once.
- **Never install into the default library or anyone else's.** Use a private library (`scripts/dev/run install LIB`), and pass
  it with `R_LIBS`. Libraries under `~/R/bartMachine_*` belong to other sessions. The default library is updated only by a person.
- **Never install from the working tree.** `R CMD INSTALL R` compiles into `R/src/` (objects, unity
  wrappers, `Makevars`, the build-flags header), where it collides with other agents' builds. The toolbox copies first with
  `scripts/copy_package.sh`. That copy leaves out the vignettes and drops `VignetteBuilder`, so an install or check of it says
  nothing about the vignette: use `scripts/dev/run check` for that.
- **Run long jobs from a copy** (`run_copy.sh`), so editing the script while it runs is harmless, and every result records its
  commit, library and build.
- **Parallel code changes go in worktrees** (`git worktree add ../bartMachine-<topic> -b <topic>`, removed with `git worktree
  remove`). Each has its own objects, `build/` directory and private library. ccache is installed: put
  `CXX17 = ccache g++` in `~/.R/Makevars` and pass `-DCMAKE_CXX_COMPILER_LAUNCHER=ccache` to CMake to keep the compiles cheap.

## Building

- `R/configure` reads `BARTMACHINE_*` variables (listed at its top): `PORTABLE` (1: the same flags everywhere, 0:
  tuned to this machine), `NATIVE_SPEED`, `NATIVE_LTO`, `DISABLE_VECTORIZATION`, `DEBUG_SYMBOLS`, `PGO` (`scripts/build_pgo.sh`)
  and `UNITY` (merged sources). Results do not depend on any of them.
- Generated files, never edited by hand: `R/R/RcppExports.R` and `R/src/RcppExports.cpp` (`Rcpp::compileAttributes("R")`),
  `R/man/*.Rd` (`roxygen2::roxygenise("R", roclets = "rd")`), and everything `configure` writes into `R/src/`.

## Rules of the C++ engine

`scripts/dev/run checks` enforces them; the docstring of each check explains its rule.

- The core is free of R. Only `rcpp_bart.cpp`, `build_info.cpp` and `RcppExports.cpp` use R or Rcpp
  (`check_core_no_rcpp.py`). Every `.cpp` includes `bart_core.h` first.
- OpenMP appears only in `bart_parallel.h`, whose loop catches every exception. No R inside parallel code, no raw
  `new` / `delete`, no `exit`, `abort` or printing (`check_cpp_safety.py`).
- The same seed gives the same result for any thread count, compiler and platform. Random numbers come only from `bart_rng.h`.
  Nothing depends on the thread number. No OpenMP reductions or atomics on doubles, no fast-math
  (`check_thread_determinism.py`).
- Ctrl+C must stop every long call from R into C++: each routine exported in `rcpp_bart.cpp` is listed in `check_interrupts.py`
  with where it checks for interrupts, or why it is always fast. The unity build must stay valid (`check_unity_build_safety.sh`).

## Tests

Full test runs belong on GitHub, not on this machine, whose two compute slots are needed for other work. Commit, push your own branch (you may, for testing; never the release
branch, tags or someone else's branch, and delete the branch on GitHub once it is merged), and start by hand what your change needs, with `gh workflow run FILE --ref BRANCH`; then
`gh run list --branch BRANCH`. Ask for no more than that, and give the numbers of the runs when you hand back.

| What | Workflow |
|---|---|
| R's whole test suite, on Linux, macOS and Windows | `R-tests.yml` |
| The same seeded fits at two commits | `R-tests.yml -f checks=bit-identity` (`-f before=COMMIT`, by default where the branch left `v*`) |
| The recipes of `skills/`: R's; the other languages' run with their tests (one file alone here: `scripts/dev/run_recipes.sh LANG`) | `languages.yml -f languages=r`, or `R-tests.yml -f checks=skill-recipes`; `languages.yml` |
| What R prints for its vignette (`bindings/vignette/r_outputs.txt`) | `R-tests.yml -f checks=vignette-outputs`, then `gh run download RUN -n r_outputs` |
| Whether the sampler draws from the right posterior | `R-tests.yml -f checks=exact-check` (`-f only=REGEX`) |
| The engine with gcc, clang and on a Mac, both sanitizers, fuzzing, the static checks | `cpp-checks.yaml` |
| The other languages and the C interface | `languages.yml` (`-f languages="python go"`: only these) |
| The languages' vignettes; Julia's, with its manual | `language-vignettes.yml`; `julia-docs.yml` |
| The MCP servers | `release-mcp.yml` (publishes on a tag only) |
| `R CMD check --as-cran`; the reverse dependencies, before a release | `R-CMD-check.yaml`; `revdep-check.yaml` |

Here, while you work: a syntax or type check, a compile, the test file of what you change, `scripts/dev/run test-cpp` (under a minute) and `checks`. Only here: real Stata, a GPU, and timings,
as GitHub's machines vary.

- R: `scripts/dev/run test test-foo.R` (without a file: all). The helper sets `options(warn = 2)`, so any warning
  fails a test. `NOT_CRAN=true` runs the full suite; `N_TEST`, `P_TEST`, `N_CLASS_TEST` and `P_CLASS_TEST` change the size of
  the test data.
- An engine change: `cpp-checks.yaml` (its sanitizers) before handing it back. It reaches all 13 packages: see "Engine changes and the bindings" below.

## Invariants

- Every new option is off by default, and with it off, results for a fixed seed are bit-identical. Check with
  `R-tests.yml -f checks=bit-identity` ("Tests"; here `scripts/dev/run bit-identity HEAD tree`), and add a fit to `scripts/dev/bit_identity_fits.R` when an option needs guarding.
- Seeded results may change only for documented correctness fixes, listed in NEWS.md. `test-fingerprints.R` compares seeded fits
  with stored results bit for bit; regenerate its fixture (`fixtures/make_fingerprints.R`) only together with that NEWS entry.
- **Parity**: every function that R's package exports has a counterpart in all 13 languages, or a row in `bindings/parity.csv` with the reason or, as `missing`, with an open
  item in ROADMAP.md; a kind of model or main argument that only some languages take has a row of its own. Every function has R's
  name in the language's case style, the same in all 13 (`bindings/CONTRACT.md`, "Names"), and the same behavior and defaults. A new export comes with its counterparts or with that row, in the same change (`bindings/CONTRACT.md`, "The rule"; `checks` fails otherwise). After a
  change to the manifest, `scripts/check_parity.py --write` renews the tables of `bindings/LANGUAGES.md`.
- A change to an exported function's arguments or results updates the skill's recipes and the MCP server too
  (`scripts/dev/run skill-recipes` and `mcp-test` catch what breaks).
- Argument names follow the 2.1.0 scheme (`num_samples`, `conf_level`, `num_permutations`, ...; the table is at the top of
  NEWS.md). Old names work with a warning until 4.0.0: never use them in new code, tests or docs. Arguments after `...` must
  be given by full name.

## Engine changes and the bindings

The 13 language packages compile the engine of `R/src` (`bindings/README.md`, `bindings/CONTRACT.md`). After a change
to the engine, the C or C++ interface or the model file:

- Never edit a vendored copy (`<language>/engine`, `go/internal/engine`, ...): `test-lang` vendors the engine afresh in its copy.
- A change to `bindings/c/bart.h` is copied to `php/resources/bart.h` and `swift/Sources/CBartSystem/bart.h` (a test in each fails
  until then).
- A change to seeded results or to the model file regenerates `bindings/reference/` with its `make_*.py` / `make_*.R` scripts (its
  README says which writes what) and renews `SHA256SUMS`; after `wrappers/` or `multiclass/`, also run
  `R/tests/testthat/fixtures/make_reference_kinds.R`, whose copies R's tests read.
- A change to the engine's version (`R/DESCRIPTION`) is copied to every manifest by `scripts/sync_version.py`
  (`checks` fails until then).
- Have all languages pass on GitHub (`gh workflow run languages.yml --ref BRANCH`) before handing the change back, and give the number of the run.

## Shared documents

- Several agents at once: don't edit ROADMAP.md, FINISHED.md or NEWS.md. Write `changes/<topic>.md` instead
  (`changes/README.md`), and the integration step merges them.
- Working alone: re-read the file right before a small, targeted edit.
- Checked roadmap items move to FINISHED.md. Every user-visible change gets a NEWS bullet.
- Never commit scratch output: results of local investigations stay in the git-ignored `calibration/investigate_*/`.

## Finding code

The repo is indexed by graft (`graft ask "<question>" --source`, `graft grep`, `graft callers`). After large changes,
`graft build` refreshes the index.
