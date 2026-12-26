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
that break the assumption (2.4.0). Last come a GPU backend and other languages (2.5.0). (The numbers changed on December 17, 2026.
Local notes in `calibration/investigate_*/` still use the old ones: there 2.2.0 means the wrappers, 2.3.0 the linear part, DART, AFT, ordinal
responses and the sampling of hyperparameters, 2.4.0 the warm start, the proposals and the burn-in, 2.5.0 the second forests, 3.0.0 the changes that
break the assumption and categorical splits, 3.1.0 the GPU backend and 4.0.0 the other languages.) Class and file names below are
still the Java engine's; they mean their C++ counterparts in `bartMachine/src`. Version numbers are a plan, not a promise; an item
moves if its investigation says so. Checked items (`- [x]`) move out of this file into FINISHED.md.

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
| 2.3.0 | CRAN release (1.4.5 is followed directly by 2.3.0 or later): CI on the pushed branch, notes to the maintainers, CRAN; bartMachineJARs is archived before 2.4.0 starts | Yes | Days, plus two weeks of notice | Low |
| 2.4.0 | The R package's folder moves from `bartMachine/` to `R/`, before the other work of 2.4.0 | Yes, no engine change | Not estimated | Medium |
| 2.4.0 | The other languages get what only R has: quantile BART, nonparametric errors and the log-linear models (in R since 2.3.0) | Yes | Not estimated | Not assessed |
| 2.4.0 | Soft splits (as in bartisan), research project behind an option | No, every row reaches every leaf | 2-4 months | High |
| 2.5.0 | GPU backend (in 2.3.0: FINISHED.md, 2.5.0), what is left: a run on an AMD GPU, prebuilt libraries; training only as a sampler of its own | Yes for prediction; training may need a depth limit and binned predictors | Days without training; training not estimated | Low without training |
| 2.5.0 | First releases of the packages for the 13 other languages (written and tested: FINISHED.md, 2.3.0 and 2.5.0) | Yes, no engine change | Not estimated; upkeep of each | Medium |

"Not planned" at the end lists what was considered and left out, with the reason: smooth leaf functions, Voronoi
tessellations, monotone BART, generalized BART, density regression, multivariate responses,
changes to the ensemble structure, and the applications better served by their own packages.
Varying coefficients are still undecided.

bartMachine already has several literature extensions: missing data handled inside the trees (MIA; Kapelner &
Bleich 2015), permutation-based variable selection (Bleich et al. 2014), interaction constraints and user-given
split priors (`cov_prior_vec`).

## CRAN release of 2.3.0 or later

2.0.0, 2.1.0 and 2.2.0 do not go to CRAN: CRAN gets 2.3.0 or a later version, straight after 1.4.5. Open are the steps that go
outside the repository. CRAN has 1.4.4, so the 1.4.5 precondition below still holds.

- [ ] Finish the remote checks on the release branch (the history: FINISHED.md, 2.3.0). Still open:
      - Push, and get every workflow to pass on the last commit. `languages.yml` and `release-matlab.yml` passed on 4250a57 (2026-12-24), so the MATLAB tests are fixed.
        `release-java.yml` failed on 55f4278 only because GitHub lost its network while storing a file, so run it again; `R-CMD-check` ran last on 2026-12-22 (it runs on `master` and by hand only).
      - win-builder and mac-builder (`scripts/release_tarball.sh --submit`, which uploads the tarball to both services; their results
        come by e-mail to the maintainer).
      Then merge the branch into `master`, which has commits that this branch lacks (workflows, badges, the presentation of 1.4.5).
- [ ] The R vignette's new text and prebuilt files are committed (ab89ff4). Open: check that it and its copy under docs/articles are rebuilt from the same outputs.
- [ ] Merge the entries of `changes/` (more than 70 files) into NEWS.md and FINISHED.md with `scripts/dev/merge_changes.sh`, once the branches still open are in;
      the "## ROADMAP" lines of the entries of 2026-12-24 are in this file already. `changes/licence-audit.md` replaces the entries of `changes/font-licence.md`, and the "Calibration to do" line of `changes/independence-tests.md` is done. Correct
      the text on BART::mbart2 in FINISHED.md, 2.3.0 (the table of the multiclass methods), as `changes/log-linear-bart.md` says: it is not Murray's model.
- [ ] Send the notes to the maintainers of the eight packages that use bartMachine, at least two weeks before the submission. They are updated to 2.3.0
      (`metadata/maintainer_notes/`, not in the repository), with patches for bartMan, whose `extractTreeData()` calls the Java object of 1.x, and
      bartXViz, whose `barps()` reads the old names of the interval columns. Then put the date into `bartMachine/cran-comments.md`.
- [ ] Repeat the reverse-dependency check on the final release code, outside the sandbox (the last one is of 6717f94, and the R code has changed since):
      with 1.4.5 as the old version of `scripts/revdep/check_packages.sh` (1.4.4 was used), and `R CMD check` of the patched bartMan and bartXViz.
      tidytreatment, the eighth reverse dependency (`Enhances`), has its part in `scripts/revdep/direct_checks.R` now; its results, with those of `epred_draws()`,
      `predicted_draws()` and `residual_draws()`, are not in `cran-comments.md` yet.
- [ ] Fill in the TODOs of `bartMachine/cran-comments.md` (the date of the notes, the remote checks, the repeated reverse-dependency check) and submit to CRAN, only
      once 1.4.5 is there: users need its `bart_machine_export()` to convert their saved models, and the vignette sends them to the
      CRAN archive for it.

## 2.3.0: new models that keep the core assumption

The models are done: wrappers on the existing fits, additions to the sampler, and second forests (FINISHED.md, 2.3.0). Every tree still
splits the data into separate leaves that each hold one constant. What is left is below.

### Releasing the other languages: the work done once

The release workflows are written and have passed on GitHub, without publishing (FINISHED.md, 2.3.0); what
each needs from the maintainer (accounts, secrets, environments, the split repositories) is in `changes/v2.3.0-lang-ci.md`,
`v2.3.0-lang-release.md` and `v2.3.0-lang-publish.md`.
`foreign_language_releases/` says how to release each language's package (one file per language). What it needs done once in the repository, before any first
release, is here; accounts, tokens and the first uploads stay the maintainer's (2.5.0). Every workflow runs on pushes that touch its folder,
`bindings/` or the engine, and the release workflows publish on their tags only (`<folder>-vX.Y.Z`). On pushes to the
version branches they run as a rehearsal, without publishing. All pass on 4ab55c4: the native libraries, Python, JavaScript, Java, C#, PHP, Swift,
Go, MATLAB, Stata, the MCP servers and Julia's manual.

What is left for Julia is in `foreign_language_releases/julia.md`, "To do for the first release".

### The other languages: what R does that they don't yet

Every function of R's has its counterpart, under R's name, in the 13 languages, or a reason why not (`bindings/parity.csv`; FINISHED.md, 2.3.0), but for the three
models that R got last. Every language compiles the engine that has them, and refuses their model files with a message until then.

`scripts/check_parity.py` (in `scripts/dev/run checks`, and `parity.yml` on GitHub) fails when a new function lacks both, unless an item here names it.

- [ ] (2.4.0) Quantile BART in every language: `bartMachine (quantile)` and `k_fold_cv (quantile)`. Needs the option in `bindings/c/bart.h` and `bindings/cpp`, the
      check loss, no prediction intervals, the default `k = 5` when a quantile is given (R sets it, the engine does not), model files of kind 37, reference
      models, and the MCP servers.
- [ ] (2.4.0) Nonparametric errors in every language: `bartMachine (nonparametric_errors)` with `error_prior`, and `get_error_density`. Needs model files of kind 38, the
      intervals (`response_intervals` in `bart_augment.h`) and the MCP servers.
- [ ] (2.4.0) The log-linear models in every language: `bart_machine_count`, `predict.bartMachineCount`, `print.bartMachineCount`, `summary.bartMachineCount` and `bartMachine` with
      `multiclass_method logit`. The engine has them (`fit_count` and `count_at` in `bart_wrappers.h`, `MulticlassMethod::logit`); the C and C++ interfaces, the packages
      (model files of kinds 15 and 23) and the MCP servers do not.

### The MCP server without R or a clone of the repository

The MCP server is in the R package (`bartMachine::mcp_serve()`), and in Python and JavaScript (`mcp/python`, `mcp/javascript`), so MCP clients
can have a one-line launch with nothing to set up (`uvx ...`, `npx ...`) once these are published (FINISHED.md, 2.3.0, "Agents").
How to publish them, and what they still lack, is in `mcp_releases/mcp_r.md`, `mcp_python.md` and `mcp_javascript.md`.

### Before starting 2.4.0: archive bartMachineJARs

- [ ] Once 2.x is on CRAN and users have had time to convert their models, ask CRAN to archive bartMachineJARs. Its source is no
      longer in this branch; it stays in the tag `v1.4.4`, for anyone pinned to 1.x.

## 2.4.0: new models that change the core assumption

Each changes what a leaf holds or how a split routes rows, so each touches the leaf updates, the likelihood ratios,
the caches and prediction. They wait until the earlier releases are done and a study shows the gain.

### First: the R package moves to `R/`

After the CRAN release of 2.3.0 and before the other work of 2.4.0.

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

### Log-linear multinomial regression (Murray 2021): what is left

`multiclass_method = "logit"` and `bart_machine_count()` are in R since 2.3.0 (`changes/log-linear-bart.md`).

- [ ] Run `calibration/study_multiclass.R` at full size with `"logit"`, and decide whether `"probit_independent"` stays the default. A small run gives no verdict: a little
      worse in 7 simulations (log loss +0.004 to +0.009), better on 6 real datasets (-0.005 to -0.045).

### The posterior predicts worse than an early-stopped chain

With long chains (a burn-in of 20,000 instead of 250) today's default predicts worse on smooth simulated functions: the RMSE of f is 17% higher on
Friedman #1 at n = 1,000, and the coverage of the 95% prediction intervals falls from 0.958 to 0.937 over the well-specified simulations. It does not
predict worse on real regression data (test RMSE 0.928 of that at burn-in 250, SE 0.027, though coverage falls there too, from 0.952 to 0.938), nor in
classification (`calibration/stationary_prior/`). The older default lost accuracy on Friedman #1 too (`calibration/sigma_drift/`). The study found no
better default prior, so the prior and the burn-in of 250 stay (FINISHED.md, 2.4.0).

- [ ] (No version planned.) Before any change of the default to 200 trees with `alpha = 0.3`, the closest candidate of the study: confirm it on real data
      that the study did not use, with more data sources; run the components it left out (AFT, heteroskedastic forest, BCF, forest fires with a variance
      forest, multiclass, ordinal, random intercepts, linear part); and explain why the 95% intervals of individual causal effects cover only 0.80 to 0.84,
      against 0.93 to 0.95 with today's default. It also takes two to three times as long.

### Quantile BART: what is left

`quantile = p` and `nonparametric_errors = TRUE` are in R's `bartMachine()` since 2.3.0 (`changes/quantile-bart.md`, `changes/dpm-errors.md`).

- [ ] The credible intervals of extreme quantiles cover too little (0.72 to 0.76 for the 0.95 quantile of right-skewed noise): the correction of Yang, Wang and He
      (2016; `calibration/quantile_bart/README.md`).
- [ ] Before the CRAN release, run what the change to `k = 5` for quantile models still lacks: `test-quantile.R` and the R suite, `test-cpp`, `sanitize`, `bit-identity 98d11ae tree`, `check`,
      `test-lang` for Ruby, Rust, Go, PHP, Erlang, Swift and Stata, and `calibration/quantile_bart/study.R forestfires`.

### Soft splits (bartisan-style), research project

Each internal node routes every row partly left and partly right through a logistic gate with a per-tree bandwidth,
so a tree's leaves overlap. This is the only item with a measured accuracy gain: in 40 paired replicates on
Friedman #1 (n = 250 and 1000), bartisan's RMSE against the true f was about 40% lower in every replicate, with no
loss on a step function and well-calibrated intervals. It was also 3-6x slower.

- [ ] Decide the scope: a second tree type behind an option (for example `soft_splits = TRUE`), sharing only the outer
      Gibbs loop, the sigma^2 draw and the R front end.
- [ ] Leaf update: a joint multivariate-normal draw over all of a tree's leaves (an L x L solve per tree per
      iteration) instead of independent per-leaf draws.
- [ ] Grow/prune/change moves: whole-tree marginal likelihood, O(n L + L^3), instead of the current per-node sums.
- [ ] Per-tree bandwidth: prior, plus its own Metropolis-Hastings move.
- [ ] Prediction: sum over all leaves weighted by gate probabilities. Rewrite `evaluateBatch`.
- [ ] Rethink what depends on hard partitions: split candidates (`SplitValueRanks`), missing-data routing
      (`sendMissingDataRight`), and the per-node caches.
- [ ] Redefine tree-based outputs for soft trees: variable inclusion counts, interaction detection, tree
      illustrations.
- [ ] Before committing to a full implementation, prototype on regression only and compare with bartisan in the
      calibration study (accuracy, coverage, time per fit).

## 2.5.0: GPU backend and other languages

Neither adds a model or changes what an R user gets by default. The two are independent and can be done in either order.

**Versions.** Every language's package carries the engine's major.minor version: the packages of 2.3.x hold the engine of 2.3, give the same
bits for the same seed and share its model file. A change to the engine or to the model file raises the minor version, and every package,
R's included, is released with it. The patch number is each package's own, so a fix to one language's layer alone is released in that
language only, without empty releases of the others (and of R on CRAN). The version is written once, in `bartMachine/DESCRIPTION`. The four
steps before the first release on a registry are done (FINISHED.md, 2.5.0).

### GPU backend: what is left

The GPU backend is in v2.3.0 (merged on 2026-12-24): what it does, the design and the times are in FINISHED.md, 2.5.0. It is off by default,
serves all 14 languages, and models are still fitted on the CPU.

- [ ] Run `test_gpu "[real]"` on an AMD GPU (`scripts/gpu/amd/`). The first kernels compile to AMD's machine code, but no AMD GPU was available to run them.
- [ ] Run all kernels in single precision on a Mac. Only the first prediction kernel ran there (a GitHub runner; largest difference from the CPU 6.4e-07).
      AdaptiveCpp still calls its Metal backend experimental.
- [ ] Time the features on a GPU made for computing. The Quadro T2000 computes in double precision at 1/32 of its speed in single, so such a GPU should gain
      more. Causal effects and projection weights, which gain only 2x on the T2000, depend most on it.
- [ ] Prebuilt GPU libraries for Linux (NVIDIA, Intel, AMD), macOS (Apple) and Windows (NVIDIA), as CRAN can build neither CUDA nor AdaptiveCpp. Under way on the branch `gpu-prebuilt`: the scripts and
      `gpu-libraries.yml`, which builds and tests the three on GitHub, are written. Linux's works on the T2000. Open: the workflow's first pass, the Windows package on a machine with an NVIDIA GPU, and
      publishing them.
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

### Bindings for the major languages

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

- [ ] The first releases, as `foreign_language_releases/` says: Python first, then by demand. PHP and Swift need split repositories, Julia a
      Yggdrasil pull request and a manual merge in the General registry (a package in a subfolder), Stata a beta from GitHub.
- [ ] As each package is published, link its registry page in the vignette: its row of Table `tab:languages` in the introduction of
      `bartMachine.Rnw` (now registry names only, "None is published yet"), as the introduction links CRAN for R; and the same in the
      README.
- [ ] What could not be run here (each package's `TESTED.md` lists it): older versions of the languages (macOS and
      Windows run in `languages.yml` since run 50873878467), the browser page of the JavaScript package, Ctrl+C in MATLAB and Octave, drawing with Plots.jl in Julia, DocFX,
      phpDocumentor and ex_doc, PHP under a web server other than PHP's own.
- [ ] Once BartMachine.jl is in Julia's General registry: its model types in MLJ's model registry (`foreign_language_releases/julia.md`).

## Not planned

### Models

- **Smooth leaf functions (ridgeBART-style):** each leaf's constant becomes a small Bayesian linear regression on
  ridge functions. That means rewriting the leaf updates, every likelihood ratio (per-node matrix sufficient
  statistics and determinants), fitted-value storage and prediction. ridgeBART was the least accurate
  competitor in the calibration runs, so the payoff isn't demonstrated. Revisit only if soft splits prove too costly.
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
  (Nguyen, Yee & Deshpande 2025). These are the same trade-off as "smooth leaf functions" above and "soft splits" (2.4.0).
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
