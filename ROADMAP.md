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
first those that keep the engine's core assumption (2.3.0: wrappers on the existing fits, additions to the sampler, second forests). Of the changes
that break it, soft splits are in 2.3.0 as an experiment, and no other is planned. The packages for the other languages are first released with 2.3.1 too. Last comes a GPU backend (2.5.0). (The numbers changed on December 17, 2026.
Local notes in `calibration/investigate_*/` still use the old ones: there 2.2.0 means the wrappers, 2.3.0 the linear part, DART, AFT, ordinal
responses and the sampling of hyperparameters, 2.4.0 the warm start, the proposals and the burn-in, 2.5.0 the second forests, 3.0.0 the changes that
break the assumption and categorical splits, 3.1.0 the GPU backend and 4.0.0 the other languages.) Class and file names below are
still the Java engine's; they mean their C++ counterparts in `R/src`. Version numbers are a plan, not a promise; an item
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
| 2.3.1 | CRAN release: the first 2.x version there (2.0.0 to 2.3.0 are not submitted), with notes to the maintainers; bartMachineJARs is archived afterwards | Yes | Days, plus two weeks of notice | Low |
| 2.3.1 | The other languages get what only R has: quantile BART, nonparametric errors and the log-linear models (in R since 2.3.0) | Yes | Not estimated | Not assessed |
| 2.3.1 | First releases of the packages for the 13 other languages (not with 2.3.0, a release of the R package only; written and tested: FINISHED.md, 2.3.0 and 2.5.0) | Yes, no engine change | Not estimated; upkeep of each | Medium |
| 2.3.1 or later | `bart_machine_update()`: a fitted model takes in new data without a full refit; the training data as an option of `bart_machine_export()` | Yes, the chains only start elsewhere | Not estimated | Medium: old trees can be slow to change |
| 2.5.0 | GPU backend (in 2.3.0: FINISHED.md, 2.5.0), what is left: a run on an AMD GPU, publishing the prebuilt libraries; training only as a sampler of its own | Yes for prediction; training may need a depth limit and binned predictors | Days without training; training not estimated | Low without training |

"Not planned" at the end lists what was considered and left out, with the reason: smooth leaf functions, Voronoi
tessellations, monotone BART, generalized BART, density regression, multivariate responses,
changes to the ensemble structure, and the applications better served by their own packages.
Varying coefficients are still undecided.

bartMachine already has several literature extensions: missing data handled inside the trees (MIA; Kapelner &
Bleich 2015), permutation-based variable selection (Bleich et al. 2014), interaction constraints and user-given
split priors (`cov_prior_vec`).

## CRAN release of 2.3.1

CRAN has 1.4.4, and gets 2.3.1 as the first 2.x version. Open are the steps that go outside the repository. 2.3.0 was released on GitHub on 2026-12-27
(FINISHED.md, 2.3.0). R-universe builds from `master`, so its users have the development version of 2.3.1 now, and with it the changes that break bartMan and bartXViz:
the notes to their maintainers are the most urgent of these steps.

- [ ] win-builder and mac-builder (`scripts/release_tarball.sh --submit`, which uploads the tarball to both services; their results
      come by e-mail to the maintainer).
- [ ] Send the notes to the maintainers of the eight packages that use bartMachine, at least two weeks before the submission. Say in them that installing it from GitHub
      needs `subdir = "R"` from 2.3.1 on, in case a package or its CI does that (not checked). They are updated to 2.3.0
      (`metadata/maintainer_notes/`, not in the repository), with patches for bartMan, whose `extractTreeData()` calls the Java object of 1.x, and
      bartXViz, whose `barps()` reads the old names of the interval columns. Then put the date into `R/cran-comments.md`.
- [ ] Repeat the reverse-dependency check on the final release code, outside the sandbox (the last one is of 6717f94, and the R code has changed since), and `R CMD check` of the
      patched bartMan and bartXViz. tidytreatment, the eighth reverse dependency (`Enhances`), has its part in `scripts/revdep/direct_checks.R` now; its results, with those of
      `epred_draws()`, `predicted_draws()` and `residual_draws()`, are not in `cran-comments.md` yet.
- [ ] Rewrite `R/cran-comments.md`, which presents 2.3.0, for 2.3.1 and fill in its TODOs (the date of the notes, the remote checks, the repeated reverse-dependency check), then submit.
      Decide before whether 1.4.5 goes to CRAN first: users need its `bart_machine_export()` to convert their saved models, for which the README and the vignette send them to the tag `v1.4.5`.

## 2.3.1: the other languages

### Releasing the other languages: the work done once

The release workflows are written and have passed on GitHub, without publishing (FINISHED.md, 2.3.0); what
each needs from the maintainer (accounts, secrets, environments, the split repositories) is in `foreign_language_releases/README.md`, "What the maintainer sets up once".
`foreign_language_releases/` says how to release each language's package (one file per language). What it needs done once in the repository, before any first
release, is here; accounts, tokens and the first uploads stay the maintainer's (2.3.1). Every workflow runs on pushes that touch its folder,
`bindings/` or the engine, and the release workflows publish on their tags only (`<folder>-vX.Y.Z`). On pushes to the
version branches they run as a rehearsal, without publishing. All pass on d0276498 (2026-12-28): the native libraries, Python, JavaScript, Java, C#, PHP, Swift,
Go, MATLAB, Stata, the MCP servers and Julia's manual.

What is left for Julia is in `foreign_language_releases/julia.md`, "To do for the first release".

### The other languages: what R does that they don't yet

Every function of R's has its counterpart, under R's name, in the 13 languages, or a reason why not (`bindings/parity.csv`; FINISHED.md, 2.3.0), but for the three
models that R got last. Every language compiles the engine that has them, and refuses their model files with a message until then.

`scripts/check_parity.py` (in `scripts/dev/run checks`, and `parity.yml` on GitHub) fails when a new function lacks both, unless an item here names it.

All three are written, on the branches `quantile-languages`, `dpm-languages` and `log-linear-languages`, which are combined and tested on `languages-231`. They stay open until that is merged into v2.3.1.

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

### First releases of the packages for the other languages

Decided on 2026-12-26: 2.3.0 is a release of the R package only, and the 13 packages are first released with 2.3.1.

**Versions.** Every language's package carries the engine's major.minor version: the packages of 2.3.x hold an engine of 2.3. Since
December 27, 2026 a 2.3.x may add options, models and kinds of model files, as long as what was there before gives the same bits for the same seed and the files of every
earlier 2.3.x can be read. A change of existing results or of the format of existing files raises the minor version, and every package, R's included, is released with it. The patch number is each package's own, so a fix to one language's layer alone is released in that
language only, without empty releases of the others (and of R on CRAN). The version is written once, in `R/DESCRIPTION`. The four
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

### After 2.3.1 is on CRAN: archive bartMachineJARs

- [ ] Once users have had time to convert their models, ask CRAN to archive bartMachineJARs. Its source is no
      longer in this branch; it stays in the tags `v1.4.4` and `v1.4.5`, for anyone pinned to 1.x.

## 2.3.1: the engine and the models

No new kind of model is planned. Soft splits, the one that would have changed the core assumption, stay an experiment (see "Not planned").

### Updating a fitted model with new data: `bart_machine_update()`

`bart_machine_update(bart_machine, X_new, y_new, num_burn_in = <set by the benchmark>, seed = NULL, ...)` returns a new, ordinary model fitted to the old and the new records together, without the
long burn-in of a fit from scratch. The model given is not changed, and the result can be updated again. No flag is needed when the first model is built: a fit in R keeps its training data.

- [x] **The update.** Every chain starts from the trees, sigma^2 (and k, if it is sampled) of its own last kept draw, with all records sent down these trees, then runs a short burn-in and draws as many samples as
      the model had. The number of chains and every other setting are the model's.
  - It has the same posterior as a refit on all the data. The scaling of `y` and the prior of sigma^2 are therefore computed from all the data, as in `bartMachine()`, and the starting leaf values are converted to the
    new scale so that the sum of the trees stays the same on the scale of `y`. The old trees decide only where the chain starts.
  - The columns of the model matrix are matched by name, so that new factor levels or new missingness columns do not shift the predictors of the old splits. What cannot be matched is an error that says to refit.
  - First version: regression and binary classification in R. Models with additions to the sampler, wrappers, multiclass and soft splits are refused with a clear error. `bindings/parity.csv` lists it as `missing` in the
    other 13 languages.
  - `bartMachine()` itself does not change: bit-identical results for a fixed seed. The same seed gives the same update for any number of threads.
- [x] **The training data in exported files.** `bart_machine_export(bart_machine, file, include_training_data = FALSE)`. With `TRUE` the file also holds `X` and `y`, and the model that `bart_machine_import()` reads from it
      can be updated. Without them the update stops with an error that names this option. The help page says that such a file holds the raw data. Files written without it stay as they are, and
      earlier readers still read both (`inst/export_format.md`). The files of `bart_machine_save()`, which all languages read, are not part of this.
- [ ] (No version planned.) `bart_machine_update` in every language: the engine has it (`chain_starts` in `bart_model.h`), but the languages' models do not keep their training data, which an update needs.
- [x] **The benchmark: fitted in chunks against fitted with all the data** (`calibration/model_update/`). Simulated and real data, regression and classification, several sizes and numbers of chunks, chunks in random order and
      with drift (sorted by a predictor), and several burn-ins of the update. Compared on held-out records: the full fit; the model updated chunk by chunk; the model of the first chunk only; and a fit from scratch with the
      update's short burn-in, which shows whether the old trees help at all. Measured: RMSE (or log loss and Brier score), coverage and width of the 95% intervals, R-hat and time.
  - Accuracy must not suffer: over the data sets, the 95% confidence interval of the mean ratio of the error (chunks / full fit, paired by replicate) must lie below 1.01, with no data set clearly worse, and the coverage
    within 0.01 of the full fit's. The default burn-in is the shortest that passes. If none passes in less time than the full fit, the function is not released.
  - Result: none passes, in the first run and in the repeat with the repaired update (20 data sets, 20 replicates). At the burn-in of 50 the mean ratio in random order is 0.990 and the median 1.001, no data set is clearly worse and the coverage is unchanged, but the
    upper end of the interval is 1.018. One data set makes it wide: `parkinsons` (0.77), where longer chains help. Without it, looked at afterwards, the ratio is 1.004 [1.0005, 1.007]. Against full fits with chains of equal length it is
    0.998 [0.989, 1.006], with `concrete` clearly worse (1.056). One update takes 0.62 to 0.79 of the time of a full fit with 4 chains, 0.84 to 0.94 with one (`calibration/model_update/README.md`).
- [x] **With the sparse prior an update starts from equal split probabilities** for the first 10 iterations of its burn-in. Those taken over from the old trees kept out a predictor that hardly varied in the old records and matters in the
      new ones: with few of 50 or more predictors that matter the error of f was 1.18 to 1.60 times the full fit's, 2.6 if the predictor was constant before. Now it is 1.01 to 1.08 in the same time (`calibration/model_update/drift/`).
- [x] **A stationary stream, and what an update costs** (run on GitHub Actions; `calibration/model_update/README.md`, "Is an update worth it?"). An update takes 0.60 to 0.76 of the time of a full fit at the defaults (4 chains), but as long as a fit from
      scratch with the same burn-in of 50 (0.96 to 1.10), with up to 1.38 times the peak memory, and on most of the 20 data sets it is no more accurate than that. It is where chains converge slowly (`parkinsons`: 0.65 of the short fit's error). With all rows
      iid, the error of f after 3, 15 and 60 updates is 1.06, 1.10 and 1.15 times a refit's on Friedman #1 and 0.89, 0.83 and 0.79 on a step function: mostly the effect of long chains, which fits of equal length have too.
- [x] **The monthly calibration on GitHub has updates too**: `sim-update` in `calibration-extended.yml` (`calibration/study_update.R`), with a gate against the loss under drift.
- [ ] **Decide whether `bart_machine_update()` is released** although it fails the rule above and saves nothing against a fit with the same short burn-in, and with which default burn-in (50 now, provisionally; 25 is as accurate).

### R CMD check on R-devel: the note about `forceSymbols`

- [ ] The fix is in (`R_forceSymbols()`, 5d720032; FINISHED.md, 2.3.1), but no `R CMD check` on a current R-devel has confirmed it. Start `R-CMD-check` on GitHub and see that the jobs "ubuntu-latest (devel)" and
      "CRAN extra check (nold)" have no note about `forceSymbols`.

### Builds without OpenMP say how many cores they used wrongly

- [ ] A build without OpenMP says "built in ... on 12 cores" though it uses one thread (seen in Stata for Windows; the macOS builds have no OpenMP either).

### Random intercepts: the interval of the variance between groups

- [ ] (No version planned.) With 20 groups the 95% interval of the variance between groups covers 0.82 at n = 500 and 0.77 at n = 2,000 (100 replicates, standard error 0.04; `sim-grouped` in `calibration/REPORT-extended.md`). Predictions
      and their intervals are as they should be. Find out whether it is the prior of the variance, slow mixing or the definition of the true value in the study.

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

### Quantile BART: intervals of extreme quantiles by the bootstrap

- [ ] (Optional, no version planned.) The 95% credible intervals of extreme quantiles cover too little: 0.73 to 0.82 for the 0.95 quantile with 1,000 draws. The correction of
      Yang, Wang and He (2016) does not repair that (`calibration/quantile_bart/interval_correction/`). Study the bootstrap instead: fit the model again to resampled records, and take the
      spread of these fits. It needs no covariances of posterior draws, which is where the correction fails, but many fits. With the true sampling variance the intervals would cover 0.83 to 0.93 there,
      so it cannot be expected to reach 0.95 everywhere: the rest is bias. Compare coverage, width and time with today's intervals at the 0.05, 0.5 and 0.95 quantiles, 500 and
      2,000 records. If it is worth its time, it becomes an option that is off by default.

### The treatment and the sparse prior in `bart_machine_causal()`

- [ ] (Optional, no version planned.) Keep the sparse prior for the covariates but exempt the treatment from it (a fixed share of the splits, or a weight outside the
      Dirichlet distribution), which could have the accuracy of the sparse prior with many noise covariates without shrinking small average effects. To be compared
      with both settings by `calibration/causal/small_effects/run_study.R`.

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
  95% interval 0.931 to 1.010), and fits 20 to 80 times as long. The tag `archive/soft-splits-2` has the study. Revisit if users of the option ask for it, or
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
