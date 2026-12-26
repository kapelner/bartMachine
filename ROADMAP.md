# bartMachine Roadmap

Planned work, grouped by the release it is planned for. The items came from three sources: the 1.4.4 calibration
study (where bartMachine was slower or less accurate than the other packages), the BART-related packages on CRAN
that fit models or answer questions bartMachine cannot, and the BART methods literature since Chipman, George and
McCulloch (2010). Package descriptions come from their CRAN listings and published methods, not from reading their
code; literature descriptions come from the papers' abstracts and general knowledge of the methods, not from
reimplementing them. Full citations with DOIs are in [REFERENCES.md](REFERENCES.md).

The engine is in C++ since 2.0.0 and holds all computation since 2.1.0, so that every later feature is written once, in C++,
with R a thin wrapper. After that,
2.2.0 improves what the package already does, without new models. The new models follow, ordered by how much of the engine they touch:
first those that keep the engine's core assumption (2.3.0: wrappers on the existing fits, additions to the sampler, second forests), then changes
that break the assumption (2.3.1). The packages for the other languages are first released with 2.3.1 too. Last comes a GPU backend (2.5.0). (The numbers changed on December 17, 2026.
Local notes in `calibration/investigate_*/` still use the old ones: there 2.2.0 means the wrappers, 2.3.0 the linear part, DART, AFT, ordinal
responses and the sampling of hyperparameters, 2.4.0 the warm start, the proposals and the burn-in, 2.5.0 the second forests, 3.0.0 the changes that
break the assumption and categorical splits, 3.1.0 the GPU backend and 4.0.0 the other languages.) Class and file names below are
still the Java engine's; they mean their C++ counterparts in `bartMachine/src`. Version numbers are a plan, not a promise; an item
moves if its investigation says so. What was planned as 2.4.0 is 2.3.1 since December 27, 2026: the release for CRAN and for the registries of all
the other languages. Checked items (`- [x]`) move out of this file into FINISHED.md.

Effort and risk are rough estimates from reading the Java engine, not measurements. The main question for each item
is whether it keeps the engine's core assumption: every tree splits the data into separate leaves, and each leaf holds
one constant. Almost everything is built on that assumption: the leaf updates (`calcLeafPosteriorMean` / `Var` in
`bartMachine_f_gibbs_internal`), the grow/prune/change likelihood ratios (`bartMachine_g_mh`), the per-node row
indices and response-sum caches (`bartMachineTreeNode`), `SplitValueRanks`, missing-data routing, and prediction
(`evaluateBatch`). Every new model option is off by default, and with it off the results must
stay bit-identical to the previous release for a fixed seed on one core (the check used for the 1.4.4 performance
work).

| Version | Item | Keeps the core assumption? | Effort | Risk |
|---|---|---|---|---|
| 2.3.0 | Release on GitHub and R-universe, of the R package only, not on CRAN: the last studies, the tag and the GitHub release, the merge into `master` | Yes | Days | Low |
| 2.3.1 | CRAN release: the first 2.x version there (2.0.0 to 2.3.0 are not submitted), with notes to the maintainers; bartMachineJARs is archived afterwards | Yes | Days, plus two weeks of notice | Low |
| 2.3.1 | The R package's folder moves from `bartMachine/` to `R/`, before the other work of 2.3.1 | Yes, no engine change | Not estimated | Medium |
| 2.3.1 | The other languages get what only R has: quantile BART, nonparametric errors and the log-linear models (in R since 2.3.0) | Yes | Not estimated | Not assessed |
| 2.3.1 | First releases of the packages for the 13 other languages (not with 2.3.0, a release of the R package only; written and tested: FINISHED.md, 2.3.0 and 2.5.0) | Yes, no engine change | Not estimated; upkeep of each | Medium |
| 2.5.0 | GPU backend (in 2.3.0: FINISHED.md, 2.5.0), what is left: a run on an AMD GPU, publishing the prebuilt libraries; training only as a sampler of its own | Yes for prediction; training may need a depth limit and binned predictors | Days without training; training not estimated | Low without training |

"Not planned" at the end lists what was considered and left out, with the reason: smooth leaf functions, Voronoi
tessellations, monotone BART, generalized BART, density regression, multivariate responses,
changes to the ensemble structure, and the applications better served by their own packages.
Varying coefficients are still undecided.

bartMachine already has several literature extensions: missing data handled inside the trees (MIA; Kapelner &
Bleich 2015), permutation-based variable selection (Bleich et al. 2014), interaction constraints and user-given
split priors (`cov_prior_vec`).

## Release of 2.3.0 on GitHub

Decided on 2026-12-26: 2.3.0 is released on GitHub and R-universe, not on CRAN, and it is a release of the R package only. All checks and tests pass on its code
(acde8987), `R-CMD-check` on GitHub included. The tag `v1.4.5`, which users need to convert models of 1.x, is on GitHub.

- [ ] Wait for the studies on acde8987 (`calibration-study`, `calibration-extended`, `function-study`) and look at their results.
- [ ] Push the tag `v2.3.0` and make the GitHub release with the section of NEWS.md.
- [ ] Merge the branch into `master`, which has commits that this branch lacks (19 conflicts in a trial merge), on a branch of its own that is tested first. It publishes the website, without which
      13 links of the vignette find nothing, and R-universe then offers 2.3.0.
- [ ] Tell the maintainers of the packages that use bartMachine, above all of bartMan and bartXViz, which need the patches (see the next section): R-universe gives their users 2.3.0 from then on.

## CRAN release of 2.3.1

CRAN has 1.4.4, and gets 2.3.1 as the first 2.x version. Open are the steps that go outside the repository.

- [ ] win-builder and mac-builder (`scripts/release_tarball.sh --submit`, which uploads the tarball to both services; their results
      come by e-mail to the maintainer).
- [ ] Send the notes to the maintainers of the eight packages that use bartMachine, at least two weeks before the submission. They are updated to 2.3.0
      (`metadata/maintainer_notes/`, not in the repository), with patches for bartMan, whose `extractTreeData()` calls the Java object of 1.x, and
      bartXViz, whose `barps()` reads the old names of the interval columns. Then put the date into `bartMachine/cran-comments.md`.
- [ ] Repeat the reverse-dependency check on the final release code, outside the sandbox (the last one is of 6717f94, and the R code has changed since), and `R CMD check` of the
      patched bartMan and bartXViz. tidytreatment, the eighth reverse dependency (`Enhances`), has its part in `scripts/revdep/direct_checks.R` now; its results, with those of
      `epred_draws()`, `predicted_draws()` and `residual_draws()`, are not in `cran-comments.md` yet.
- [ ] Rewrite `bartMachine/cran-comments.md`, which presents 2.3.0, for 2.3.1 and fill in its TODOs (the date of the notes, the remote checks, the repeated reverse-dependency check), then submit.
      Decide before whether 1.4.5 goes to CRAN first: users need its `bart_machine_export()` to convert their saved models, for which the README and the vignette send them to the tag `v1.4.5`.
- [ ] The R vignette still says 2.4.0 ("Other kinds of trees", in `bartMachine.Rnw`): write 2.3.1 with the next build of its PDF and web page, whose checksums cover the source.

## 2.3.0: new models that keep the core assumption

The models are done: wrappers on the existing fits, additions to the sampler, and second forests (FINISHED.md, 2.3.0). Every tree still
splits the data into separate leaves that each hold one constant. What is left is below.

### Releasing the other languages: the work done once

The release workflows are written and have passed on GitHub, without publishing (FINISHED.md, 2.3.0); what
each needs from the maintainer (accounts, secrets, environments, the split repositories) is in `foreign_language_releases/README.md`, "What the maintainer sets up once".
`foreign_language_releases/` says how to release each language's package (one file per language). What it needs done once in the repository, before any first
release, is here; accounts, tokens and the first uploads stay the maintainer's (2.3.1). Every workflow runs on pushes that touch its folder,
`bindings/` or the engine, and the release workflows publish on their tags only (`<folder>-vX.Y.Z`). On pushes to the
version branches they run as a rehearsal, without publishing. All pass on 4ab55c4: the native libraries, Python, JavaScript, Java, C#, PHP, Swift,
Go, MATLAB, Stata, the MCP servers and Julia's manual.

What is left for Julia is in `foreign_language_releases/julia.md`, "To do for the first release".

### The other languages: what R does that they don't yet

Every function of R's has its counterpart, under R's name, in the 13 languages, or a reason why not (`bindings/parity.csv`; FINISHED.md, 2.3.0), but for the three
models that R got last. Every language compiles the engine that has them, and refuses their model files with a message until then.

`scripts/check_parity.py` (in `scripts/dev/run checks`, and `parity.yml` on GitHub) fails when a new function lacks both, unless an item here names it.

- [ ] (2.3.1) Quantile BART in every language: `bartMachine (quantile)` and `k_fold_cv (quantile)`. Needs the option in `bindings/c/bart.h` and `bindings/cpp`, the
      check loss, no prediction intervals, the default `k = 5` when a quantile is given (R sets it, the engine does not), model files of kind 37, reference
      models, and the MCP servers.
- [ ] (2.3.1) Nonparametric errors in every language: `bartMachine (nonparametric_errors)` with `error_prior`, and `get_error_density`. Needs model files of kind 38, the
      intervals (`response_intervals` in `bart_augment.h`) and the MCP servers.
- [ ] (2.3.1) The log-linear models in every language: `bart_machine_count`, `predict.bartMachineCount`, `print.bartMachineCount`, `summary.bartMachineCount` and `bartMachine` with
      `multiclass_method logit`. The engine has them (`fit_count` and `count_at` in `bart_wrappers.h`, `MulticlassMethod::logit`); the C and C++ interfaces, the packages
      (model files of kinds 15 and 23) and the MCP servers do not.

### The MCP server without R or a clone of the repository

The MCP server is in the R package (`bartMachine::mcp_serve()`), and in Python and JavaScript (`mcp/python`, `mcp/javascript`), so MCP clients
can have a one-line launch with nothing to set up (`uvx ...`, `npx ...`) once these are published (FINISHED.md, 2.3.0, "Agents").
How to publish them, and what they still lack, is in `mcp_releases/mcp_r.md`, `mcp_python.md` and `mcp_javascript.md`.

### After 2.3.1 is on CRAN: archive bartMachineJARs

- [ ] Once users have had time to convert their models, ask CRAN to archive bartMachineJARs. Its source is no
      longer in this branch; it stays in the tags `v1.4.4` and `v1.4.5`, for anyone pinned to 1.x.

## 2.3.1: new models that change the core assumption

Each changes what a leaf holds or how a split routes rows, so each touches the leaf updates, the likelihood ratios,
the caches and prediction. They wait until the earlier releases are done and a study shows the gain.

### First: the R package moves to `R/`

After the release of 2.3.0 and before the other work of 2.3.1.

Every other language has its package in a lowercase folder at the root of the repository (`python/`, `julia/`, ...); the R package moves from
`bartMachine/` to `R/`, capitalized as the R community writes it (R takes the package's name from `DESCRIPTION`, so `R CMD build R` still makes
`bartMachine_<version>.tar.gz`; its R code is then in `R/R/`).
Done when no other work is open in worktrees, since it touches every path of the engine.

- [ ] One commit that only moves the folder (`git mv bartMachine R`) and changes every reference: the CI workflows, `scripts/` (the toolbox,
      `copy_package.sh`, the hooks, the release and check scripts), `cmake/`, `cpp_tests/`, `bindings/` (`vendor.py`, the CMake files) and the
      packages of the other languages (`../bartMachine/src`), `calibration/`, `skills/`, `mcp/`, `.claude-plugin/`, AGENTS.md, CONTRIBUTING.md,
      README.md, CITATION.cff, codemeta.json, `.Rbuildignore`, the r-universe and pkgdown settings, and the graft index (`graft build`).
- [ ] Check it: `scripts/dev/run checks`, `test`, `test-cpp`, `check` (with the vignette), `skill-recipes`, `mcp-test` and every binding's tests pass,
      and CI on the pushed branch.
- [ ] Tell users in NEWS.md and the README that installing from GitHub now needs `subdir = "R"` (e.g. `remotes::install_github("kapelner/bartMachine",
      subdir = "R")`); tell the maintainers of the packages that depend on bartMachine if any of them install it that way.

### Predictions: keep the unpacked trees between calls

- [ ] A model keeps its trees compressed since 2.3.0 (1.5 MB instead of 4.2 MB for 1,000 rows, 50 trees and 1,000 draws), and every prediction call unpacks all of them first
      (`RForest` in `bartMachine/src/rcpp_bart.cpp`, `decode_forest()`). That is a fixed cost per call which grows with trees x draws, not with the rows: with 50 trees and 1,000
      draws about 10 ms more than 2.2.0 for `predict()` and 22 ms for `calc_credible_intervals()`; one row takes 13 to 15 ms instead of 3 ms, and with 200 trees 61 ms instead of 13 ms.
      At 20,000 rows it is lost in the noise. (One core, 2026-12-26, fb6f09ec against acde8987.) Keep the unpacked trees in memory between calls, which should remove most of the cost.
      To settle: when that memory is freed, and that saved models stay as small as now. Check with `bit-identity` and by timing `predict()` for one row.

### R CMD check on R-devel: the note about `forceSymbols`

- [ ] R-devel says "checking native routine registration ... NOTE: Please ensure forceSymbols = TRUE in 'bartMachine.so'" (R-CMD-check run 51983036021 of 2026-12-26, in the
      jobs "ubuntu-latest (devel)" and "CRAN extra check (nold)"; the other platforms have no note). Likely fix, not tried: one added line, `R_forceSymbols(dll, TRUE)`, in the
      package's startup function (`set_interrupt_check()`, the `[[Rcpp::init]]` function of `bartMachine/src/rcpp_bart.cpp`, whose `dll` argument has no name yet). It should be
      safe, since a search of the R code found no `.Call()` by name. Then the R tests, and `R-CMD-check` on R-devel without the note.

### Log-linear multinomial regression (Murray 2021): what is left

`multiclass_method = "logit"` and `bart_machine_count()` are in R since 2.3.0 (FINISHED.md, 2.3.0).

- [ ] Run `calibration/study_multiclass.R` at full size with `"logit"`, and decide whether `"probit_independent"` stays the default. A small run gives no verdict: a little
      worse in 7 simulations (log loss +0.004 to +0.009), better on 6 real datasets (-0.005 to -0.045).

### The posterior predicts worse than an early-stopped chain

With long chains (a burn-in of 20,000 instead of 250) today's default predicts worse on smooth simulated functions: the RMSE of f is 17% higher on
Friedman #1 at n = 1,000, and the coverage of the 95% prediction intervals falls from 0.958 to 0.937 over the well-specified simulations. It does not
predict worse on real regression data (test RMSE 0.928 of that at burn-in 250, SE 0.027, though coverage falls there too, from 0.952 to 0.938), nor in
classification (`calibration/stationary_prior/`). The older default lost accuracy on Friedman #1 too (`calibration/sigma_drift/`). The study found no
better default prior, so the prior and the burn-in of 250 stay (FINISHED.md, 2.3.1).

- [ ] (No version planned.) Before any change of the default to 200 trees with `alpha = 0.3`, the closest candidate of the study: confirm it on real data
      that the study did not use, with more data sources; run the components it left out (AFT, heteroskedastic forest, BCF, forest fires with a variance
      forest, multiclass, ordinal, random intercepts, linear part); and explain why the 95% intervals of individual causal effects cover only 0.80 to 0.84,
      against 0.93 to 0.95 with today's default. It also takes two to three times as long.

### Quantile BART: what is left

`quantile = p` and `nonparametric_errors = TRUE` are in R's `bartMachine()` since 2.3.0 (FINISHED.md, 2.3.0).

- [ ] The credible intervals of extreme quantiles cover too little (0.72 to 0.76 for the 0.95 quantile of right-skewed noise): the correction of Yang, Wang and He
      (2016; `calibration/quantile_bart/README.md`).
### The treatment and the sparse prior in `bart_machine_causal()`

- [ ] (Optional, no version planned.) Keep the sparse prior for the covariates but exempt the treatment from it (a fixed share of the splits, or a weight outside the
      Dirichlet distribution), which could have the accuracy of the sparse prior with many noise covariates without shrinking small average effects. To be compared
      with both settings by `calibration/causal/small_effects/run_study.R`.

### After 2.3.0 is tagged: small follow-ups on soft splits

- [ ] The reason in the row `bartMachine (soft_splits)` of `bindings/parity.csv` still says that the further development depends on the comparison on real data. Say that
      it is not planned (then `scripts/check_parity.py --write`).
- [ ] Add cases with only two-valued predictors to `calibration/stationarity/exact_check.R` with `sparse = TRUE`. They pass in a scratch copy (one tree, 6 records), and the
      check has none, though `Chain::sample_failed_picks` uses an approximation there.

### First releases of the packages for the other languages

Decided on 2026-12-26: 2.3.0 is a release of the R package only, and the 13 packages are first released with 2.3.1.

**Versions.** Every language's package carries the engine's major.minor version: the packages of 2.3.x hold the engine of 2.3, give the same
bits for the same seed and share its model file. A change to the engine or to the model file raises the minor version, and every package,
R's included, is released with it. The patch number is each package's own, so a fix to one language's layer alone is released in that
language only, without empty releases of the others (and of R on CRAN). The version is written once, in `bartMachine/DESCRIPTION`. The four
steps before the first release on a registry are done (FINISHED.md, 2.5.0).

The engine holds everything that is not about a language since 2.1.0, and has two interfaces (`bindings/README.md`): C++ (`bindings/cpp/bart.hpp`) and,
over it, C (`bindings/c/bart.h`), both tested. Every binding is a thin layer, as the R one is: it converts types and adds the language's usual
interface (fit, predict, posterior draws, intervals, variable inclusion, save and load), and contains no statistics of its own. With the same data,
settings and seed, every language must give the same trees.

The packages of thirteen languages are written and tested (FINISHED.md, 2.5.0), each in a folder at the root of the repository; how to release
them is in `foreign_language_releases/`. Each uses the route of this table:

| Language | Route |
|---|---|
| Python | C++, with pybind11 (and scikit-learn estimators) |
| Ruby | C++, with Rice |
| JavaScript | C++, with node-addon-api for Node and Emscripten for browsers |
| MATLAB, Octave | C++, in a MEX file of the classic C interface, which Octave runs too (not MATLAB's C++ MEX classes) |
| Java | C, through the Foreign Function and Memory API (JDK 22 or later) |
| C# | C, through P/Invoke (`LibraryImport`) |
| PHP | C, through ext-ffi |
| Swift | C, which Swift imports through a module map |
| Rust | C: a `-sys` crate with hand-written declarations, and a safe crate |
| Go | C, through cgo |
| Julia | C, through `ccall`, with a JLL package from Yggdrasil |
| Erlang | C, in a NIF on dirty schedulers; serves Elixir too |
| Stata | C, in a Stata plugin (Stata 14.1 or later); a beta from GitHub |

- [ ] The first releases with 2.3.1, as `foreign_language_releases/` says: Python first, then by demand. PHP and Swift need split repositories, Julia a
      Yggdrasil pull request and a manual merge in the General registry (a package in a subfolder), Stata a beta from GitHub.
- [ ] As each package is published, link its registry page in the vignette: its row of Table `tab:languages` in the introduction of
      `bartMachine.Rnw` (now registry names only, "None is published yet"), as the introduction links CRAN for R; and the same in the
      README.
- [ ] What could not be run here (each package's `TESTED.md` lists it): older versions of the languages (macOS and
      Windows run in `languages.yml` since run 50873878467), the browser page of the JavaScript package, Ctrl+C in MATLAB and Octave, drawing with Plots.jl in Julia, DocFX,
      phpDocumentor and ex_doc, PHP under a web server other than PHP's own.
- [ ] Once BartMachine.jl is in Julia's General registry: its model types in MLJ's model registry (`foreign_language_releases/julia.md`).

## 2.5.0: GPU backend

It adds no model and does not change what an R user gets by default.

### GPU backend: what is left

The GPU backend is in v2.3.0 (merged on 2026-12-24): what it does, the design and the times are in FINISHED.md, 2.5.0. It is off by default,
serves all 14 languages, and models are still fitted on the CPU.

- [ ] Run `test_gpu "[real]"` on an AMD GPU (`scripts/gpu/amd/`). The first kernels compile to AMD's machine code, but no AMD GPU was available to run them.
- [ ] Time the features on a GPU made for computing. The Quadro T2000 computes in double precision at 1/32 of its speed in single, so such a GPU should gain
      more. Causal effects and projection weights, which gain only 2x on the T2000, depend most on it.
- [ ] Publish the prebuilt GPU libraries (`gpu-libraries.yml`): the three packages pass on GitHub, and those for Linux and Windows on the T2000. Needs the maintainer: NVIDIA's
      license, the tag `gpu-v2.3.0` and the draft release. Name no download in the documents before that. Not run: a Mac that is not virtual.
- [ ] Stata's `net install` takes at most 100 files, and the package has 99, so one more command fits only without a help file of its own. Before the next command: a second package
      for the do-files and the vignette (3 files), or for a group of commands. `help bart_machine_gpu_status` and `help bart_machine_gpu_devices` find nothing now: they
      are described in `help set_bart_machine_gpu`.

#### Training on the GPU: only as a sampler of its own

Offloading the work per row was measured and ruled out (FINISHED.md, 2.5.0). What remains is running the whole chain on the GPU, as in Petrillo (2024,
arXiv:2410.23244; full entry in `REFERENCES.md`), who reports up to 200x over one Apple M1 Pro core on an Nvidia A100, the full gain only at n of about
1,000,000 or more. That means a second sampler to maintain and a slightly different model: a maximum tree depth (6 by default) and split values from a grid
of at most 255 cuts. Interaction constraints, missing data and the covariate prior would each need a GPU version.

- [ ] Benchmark Petrillo's implementation on the same data and GPU against the C++ engine on all cores. If it already serves users with very large n,
      pointing to it may be better than maintaining a second sampler.
- [ ] If a sampler is written: the CPU stays the default, the GPU is an explicit choice (draws for a given seed differ between the two), and it is
      validated in distribution, not draw by draw: the exact-posterior check of `calibration/sbc_leafcount/`, then the calibration study (RMSE, interval
      coverage, R-hat).

## Not planned

### Models

- **Smooth leaf functions (ridgeBART-style):** each leaf's constant becomes a small Bayesian linear regression on
  ridge functions. That means rewriting the leaf updates, every likelihood ratio (per-node matrix sufficient
  statistics and determinants), fitted-value storage and prediction. ridgeBART was the least accurate
  competitor in the calibration runs, so the payoff isn't demonstrated. Soft splits were tried instead and are
  not planned further either (next item).
- **Soft splits beyond the experimental option** (Linero & Yang 2018; as in bartisan): `soft_splits = TRUE` is in 2.3.0 for regression in R only.
  Classification, missing data, tree-based outputs, the model file and the other languages are not planned. On smooth simulated functions soft splits
  are clearly more accurate (RMSE of f about 35% to 46% lower on Friedman #1), but on 48 real data sources a version with a longer burn-in failed the go
  rule fixed in advance: test RMSE 0.924 of the default's, with coverage lower by 0.007, no clear gain over ordinary trees with the same burn-in (0.970,
  95% interval 0.931 to 1.010), and fits 20 to 80 times as long. The branch `soft-splits-2` has the study. Revisit if users of the option ask for it, or
  if fits become much faster.
- **Voronoi tessellations (AddiVortes-style):** a different weak learner (tessellation centres, birth/death moves,
  nearest-centre assignment). Only the backfitting loop, the sigma^2 draw and the R front end would carry over, and
  the tree-specific features would not. Users who want it can use the AddiVortes package.
- **Selection models, pattern-mixture models and sensitivity analyses for predictors missing not at random:** splits on missingness already
  make the fit a pattern-mixture model, which predicts correctly under any mechanism that stays the same in new data; the
  relation to the complete data is not identified without untestable assumptions (FINISHED.md, 2.2.0).

### Applications built on BART: better served by their own packages

These use BART as a component inside a method for a specific question or field. bartMachine's job is to be a good
BART engine; with the causal and survival models of 2.3.0 most of them could be built on it, but there is no reason
to re-implement them here.

- **Causal inference beyond the causal-effect wrapper (2.3.0):** bmabart (mediation analysis), borrowr (borrowing information
  between data sources), CIMTx (multiple treatments with a binary outcome), riAFTBART (multiple treatments with
  clustered survival outcomes), SAMTx (sensitivity to unmeasured confounding), PSPI (generalising trial results to
  a target population), cjbart (heterogeneous effects in conjoint experiments), BayesPocket (periodontal studies).
  tidytreatment provides tidy summaries for other packages' causal fits; bartMachine has its own `tidy()` since 2.3.0.
- **Varying-coefficient models:** VCBART and sparseVCBART model y as a sum of covariates times BART-estimated
  coefficient functions, which needs several forests whose leaves are slopes rather than constants. That builds on
  the linear part of 2.3.0, so it can be looked at again.
- **Distributed-lag models** (dlmtree), **count responses via transformation** (countSTAR) and **empirical-Bayes
  co-data split priors** (EBcoBART; bartMachine's fixed `cov_prior_vec` already lets users supply split
  probabilities, and `sparse = TRUE` learns them).

### Not BART features

- **bases** (basis expansions for regression) and **glossa** (a shiny app for species distribution models) matched
  the CRAN search only because they mention BART; there is nothing to add.

### From the methods literature
- **Generalized (exponential-family) BART** (Linero 2025, JASA; Saha 2023, arXiv:2304.12505): gamma,
  inverse-Gaussian and other non-conjugate responses. Leaves can no longer be integrated out, so every grow/prune
  ratio needs a Laplace approximation or reversible jump. The main uses, Poisson and multinomial, are covered by the
  log-linear models of 2.3.0.
- **Monotone BART** (Chipman, George, McCulloch & Shively 2022): monotone in chosen covariates. Leaf values become
  jointly constrained across neighbouring leaves, and proposals must be checked for feasibility, which breaks the
  independent per-leaf draws. Revisit if users ask for it (dose-response, economics).
- **Density and distribution regression** (Li, Linero & Murray 2023, JASA; DR-BART, Orlandi et al. 2021; DistBART,
  Linero, Bose & Murray 2026, arXiv:2603.06462): soft trees or latent inputs, so these are new models.
- **Smooth weak learners:** model trees with linear leaves (MOTR-BART; Prado, Moral & Parnell 2021), Gaussian-process
  leaves (GP-BART; Maia, Murphy & Parnell 2024), targeted smoothing (tsBART; Starling et al. 2020) and oblique splits
  (Nguyen, Yee & Deshpande 2025). These are the same trade-off as "smooth leaf functions" above and "soft splits" above.
  Oblique splits keep hard partitions but invalidate the precomputed `SplitValueRanks`.
- **Multivariate, multilabel and copula responses:** skewBART (Um et al. 2023), multilabel BART (Tian, Chipman &
  Loughin 2026, arXiv:2601.08964), BART copula processes (Wenkel, Smith & Klein 2026, arXiv:2601.04913) and
  conditional copulas (Basu et al., arXiv:2512.11427). The leaves become vectors or the likelihood stops factoring
  over rows.
- **Ensemble-structure changes:** infinite BART, which learns the number of trees (Battiston & Luo 2026), and
  ANOVA-BART, which splits main effects from interactions (Park, Kong & Kim 2025, arXiv:2509.03317).
  `interaction_constraints` already covers part of ANOVA-BART's use.
- **Variable selection via spike-and-forest / ABC Bayesian forests** (Liu, Rockova & Wang 2021): the permutation
  tests in bartMachine and `sparse = TRUE` cover this need.
- **Applications** that use BART inside a larger method, such as contextual bandits (BART Thompson sampling, Deng et al.
  2026, arXiv:2602.07767), instrumental variables and spatial or longitudinal models. These fall under "applications
  built on BART" above.

## References

Full citations with DOIs for every author-year citation in this file are in [REFERENCES.md](REFERENCES.md).
