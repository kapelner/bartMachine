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
that break it, soft splits are in 2.3.0 as an experiment, and no other is planned. The packages for the other languages are first released with 2.4.0 too. Last comes a GPU backend (2.5.0). (The numbers changed on December 17, 2026.
Local notes in `calibration/investigate_*/` still use the old ones: there 2.2.0 means the wrappers, 2.3.0 the linear part, DART, AFT, ordinal
responses and the sampling of hyperparameters, 2.4.0 the warm start, the proposals and the burn-in, 2.5.0 the second forests, 3.0.0 the changes that
break the assumption and categorical splits, 3.1.0 the GPU backend and 4.0.0 the other languages.) Class and file names below are
still the Java engine's; they mean their C++ counterparts in `R/src`. Version numbers are a plan, not a promise; an item
moves if its investigation says so. The next release, for CRAN and for the registries of all the other languages, is 2.4.0 since December 28, 2026
(it was first planned as 2.4.0, and was called 2.3.1 from December 27 to 28, 2026; its branch v2.3.1 became v2.4.0). Checked items (`- [x]`) move out of this file into FINISHED.md.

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
| 2.4.0 | CRAN release: the first 2.x version there (2.0.0 to 2.3.0 are not submitted), with notes to the maintainers; bartMachineJARs is archived afterwards | Yes | Days, plus two weeks of notice | Low |
| 2.4.0 | First releases of the packages for the 13 other languages (not with 2.3.0, a release of the R package only; written and tested: FINISHED.md, 2.3.0 and 2.5.0) | Yes, no engine change | Not estimated; upkeep of each | Medium |
| 2.4.0 | `predict()` of a log response with a heteroskedastic model, whose mean can be astronomically large (below) | Yes | Not estimated | Low |
| 2.4.0 | The vignettes of the 13 other languages on quantiles, errors of any shape and counts (below; under way) | Yes, no engine change | Days | Low |
| 2.5.0 | GPU backend (in 2.3.0: FINISHED.md, 2.5.0), what is left: a run on an AMD GPU, publishing the prebuilt libraries; training only as a sampler of its own | Yes for prediction; training may need a depth limit and binned predictors | Days without training; training not estimated | Low without training |

"Not planned" at the end lists what was considered and left out, with the reason: smooth leaf functions, Voronoi
tessellations, monotone BART, generalized BART, density regression, multivariate responses,
changes to the ensemble structure, and the applications better served by their own packages.
Varying coefficients are still undecided.

bartMachine already has several literature extensions: missing data handled inside the trees (MIA; Kapelner &
Bleich 2015), permutation-based variable selection (Bleich et al. 2014), interaction constraints and user-given
split priors (`cov_prior_vec`).

## CRAN release of 2.4.0

CRAN has 1.4.4, then gets 1.4.5, and 2.4.0 as the first 2.x version. Open are the steps that go outside the repository. 2.3.0 was released on GitHub on 2026-12-27
(FINISHED.md, 2.3.0). R-universe builds from `master`, so its users have the C++ engine now (as 2.3.1, a development version of December 2026), and with it the changes that break bartMan and bartXViz:
the notes to their maintainers are the most urgent of these steps.

The order (the maintainer's decisions of 2026-12-28 and 29): 1.4.5 goes to CRAN first, as users need its `bart_machine_export()` to convert their saved models. 2.4.0 follows when the model diagnostics are in all 14 languages, which they are since 2026-12-30.

- [ ] Submit 1.4.5 (the tag `v1.4.5`, the last version with the Java engine). It is ready (the maintainer, 2026-12-29); bartMachineJARs 1.2.4, which it needs, is on CRAN.
- [ ] Once 1.4.5 is on CRAN: the README and the vignette send users who convert saved models to CRAN's 1.4.5 (then to its archive) instead of the tag on GitHub, and `R/cran-comments.md` compares 2.4.0 with 1.4.5.
- [ ] win-builder and mac-builder (`scripts/release_tarball.sh --submit`, which uploads the tarball to both services; their results
      come by e-mail to the maintainer).
- [ ] Write the notes to the maintainers of the eight packages that use bartMachine anew for 2.4.0: they still speak of 2.3.0 and its branch, and compare with 1.4.4 in places
      (`metadata/maintainer_notes/`, not in the repository). Say in them that installing bartMachine from GitHub needs `subdir = "R"` from 2.4.0 on, in case a package or its CI does that (not checked).
- [ ] Send them, at least two weeks before the submission, with patches for bartMan, whose `extractTreeData()` calls the Java object of 1.x, and
      bartXViz, whose `barps()` reads the old names of the interval columns. Then put the date into `R/cran-comments.md`.
- [ ] Repeat the reverse-dependency checks on the final release code, as the R code and the engine have changed since 6a0a6ba1 (2026-12-30, 1.4.5 against 2.4.0, all eight packages: only bartMan and bartXViz are affected,
      as with 2.3.0; `revdep-check.yaml` runs them on GitHub), and `R CMD check` of the patched bartMan and bartXViz.
- [ ] Fill in the TODOs of `R/cran-comments.md`, which presents 2.4.0 now (the date of the notes to the maintainers, the remote checks, the checks repeated on the final code), then submit.
- [ ] Release 2.4.0 on GitHub: merge `v2.4.0` into `master` (from which the website and R-universe are built), the tag `v2.4.0` and the GitHub release with the NEWS section, as for 2.3.0.

## 2.4.0: the other languages

### Releasing the other languages: the work done once

The release workflows are written and have passed on GitHub, without publishing (FINISHED.md, 2.3.0); what
each needs from the maintainer (accounts, secrets, environments, the split repositories) is in `foreign_language_releases/README.md`, "What the maintainer sets up once".
`foreign_language_releases/` says how to release each language's package (one file per language). What it needs done once in the repository, before any first
release, is here; accounts, tokens and the first uploads stay the maintainer's (2.4.0). Every workflow runs on pushes that touch its folder,
`bindings/` or the engine, and the release workflows publish on their tags only (`<folder>-vX.Y.Z`). On pushes to the
version branches they run as a rehearsal, without publishing. The last run of each passed (2026-12-31 and 2027-01-01): the native libraries, Python, JavaScript, Java, C#, PHP, Swift,
Go, MATLAB, Stata, the MCP servers and Julia's manual. Those of Ruby, Rust and Erlang run on their tags only, so they have not run on `v2.4.0`; `languages.yml` builds these packages.

What is left for Julia is in `foreign_language_releases/julia.md`, "To do for the first release".

### The other languages: what R does that they don't yet

Every function of R's has its counterpart, under R's name, in the 13 languages, or a reason why not (`bindings/parity.csv`; FINISHED.md, 2.3.0 and 2.4.0). Quantile BART,
nonparametric errors and the log-linear models, which R got last, are in every language since December 29, 2026.

`scripts/check_parity.py` (in `scripts/dev/run checks`, and `parity.yml` on GitHub) fails when a new function lacks both, unless an item here names it. Nothing is missing now.

- [ ] (2.4.0; under way on the branch `vignette-responses-languages`) The section of R's vignette on quantiles, errors of any shape and counts, and the example of `multiclass_method = "logit"`, in the vignettes of the 13 other languages.
      With it, the responses that R draws with `rexp()` are rounded, as their last bit depends on how R was compiled, and with it the numbers of the quantile example.
- [ ] (Optional, no version planned.) `check_survival_predictions()` for competing risks (a cause-specific Brier score and Aalen-Johansen curves).

### The MCP server without R or a clone of the repository

The MCP server is in the R package (`bartMachine::mcp_serve()`), and in Python and JavaScript (`mcp/python`, `mcp/javascript`), so MCP clients
can have a one-line launch with nothing to set up (`uvx ...`, `npx ...`) once these are published (FINISHED.md, 2.3.0, "Agents").
How to publish them, and what they still lack, is in `mcp_releases/mcp_r.md`, `mcp_python.md` and `mcp_javascript.md`.

- [ ] (2.4.0) Raise the servers' version from 0.2.0 and name 2.4.0 instead of 2.3.0 in `mcp/` and `mcp_releases/`; then publish them, after `bartmachine` is on PyPI.
- [ ] (2.4.0) Let agents without any knowledge of bartMachine try it in R, Python and one less common language, and with the MCP server alone (a causal and a survival model), from `llms.txt`, the recipes and the READMEs only;
      repair what misleads them. No such trial is recorded.
- [ ] (2.4.0) The Agent Skill: a recipe for a build in the background, in all 14 languages, and the description of the Claude Code plugin, which names four languages.

### First releases of the packages for the other languages

Decided on 2026-12-26: 2.3.0 is a release of the R package only, and the 13 packages are first released with 2.4.0.

**Versions.** Every language's package carries the engine's major.minor version: the packages of 2.4.x hold an engine of 2.4. Since
December 27, 2026 a 2.4.x may add options, models and kinds of model files, as long as what was there before gives the same bits for the same seed and the files of every
earlier 2.4.x can be read. A change of existing results or of the format of existing files raises the minor version, and every package, R's included, is released with it. The patch number is each package's own, so a fix to one language's layer alone is released in that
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

- [ ] The first releases with 2.4.0, as `foreign_language_releases/` says: Python first, then by demand. PHP and Swift need split repositories, Julia a
      Yggdrasil pull request and a manual merge in the General registry (a package in a subfolder), Stata a beta from GitHub.
- [ ] As each package is published, link its registry page in the vignette: its row of Table `tab:languages` in the introduction of
      `bartMachine.Rnw` (now registry names only), as the introduction links CRAN for R; and the same in the
      README.
- [ ] What could not be run here (each package's `TESTED.md` lists it): older versions of the languages (macOS and
      Windows run in `languages.yml` since run 50873878467), the browser page of the JavaScript package, Ctrl+C in MATLAB and Octave, drawing with Plots.jl in Julia, DocFX,
      phpDocumentor and ex_doc, PHP under a web server other than PHP's own.
- [ ] Stata's `net install` takes at most 100 files, and with `bart_machine_watch.ado` the package installs exactly 100 (98 `f` lines, the licenses and the plugin). Before the next command: a second package
      for the do-files and the vignette (3 files), or for a group of commands. `help bart_machine_gpu_status` and `help bart_machine_gpu_devices` find nothing now: they
      are described in `help set_bart_machine_gpu`.
- [ ] Once BartMachine.jl is in Julia's General registry: its model types in MLJ's model registry (`foreign_language_releases/julia.md`).

### After 2.4.0 is on CRAN: archive bartMachineJARs

- [ ] Once users have had time to convert their models, ask CRAN to archive bartMachineJARs. Its source is no
      longer in this branch; it stays in the tags `v1.4.4` and `v1.4.5`, for anyone pinned to 1.x.

## 2.4.0: the engine and the models

No new kind of model is planned. Soft splits, the one that would have changed the core assumption, stay an experiment (see "Not planned").

### Building models in the background

`bartMachine(..., wait = FALSE)` returns at once, and `bart_machine_progress()`, `bart_machine_stop()` and `bart_machine_wait()` follow the build, end it early and
return the model, as in YARF, for every kind of model and in all 14 languages (FINISHED.md, 2.4.0). Open is:

- [ ] (No version planned.) The C interface has no number of chains for multiclass, wrapper and BCF models, so after a stop that leaves a chain out, Stata's `e(num_chains)` of a multiclass model is the number asked for.

### Convergence: what a build shows, and the number of chains

- [ ] (No version planned.) The default number of chains stays one per core: by the rule fixed beforehand neither 8 nor 4 chains passed against one (`calibration/num_chains/`; error ratio 0.979, SE 0.013, and 0.983, SE 0.011, on 77 real data sets;
      regression gains 5 to 7%, classification nothing). To confirm on data that this study did not use: 4 chains with 2,000 draws in all, or 2 with 2,500, which had 3 to 4% less error on the real data sets for about twice the time, but were noticed after the results.

### Heteroskedastic models: a floor on the noise, and the error of the mean

- [ ] (2.4.0) `predict()` of a model with `response_transform = "log"` and `heteroskedastic = TRUE` gives the posterior mean of exp(f + s^2 / 2), which a few extreme draws of s can make astronomically large, without a sign of it
      (`calibration/hetero_auction/README.md`; the median stays sensible). Find a remedy or warn, in all languages.
- [ ] (After 2.4.0, no version planned.) An option for a floor of 0.01 of the prior estimate of sigma on s(x), off by default, in all languages. By a rule fixed beforehand, on data not used before, it leaves 35 instead of 377 of 1,920 fits with huge intervals or a CRPS over
      twice that of the constant variance where many responses are equal, and changes nothing elsewhere; not always on, as it harms where the noise is truly tiny or the prior estimate much too large. What it takes is in `calibration/hetero_noise_floor/README.md`.
- [ ] (No version planned; decided against on 2026-12-30.) New evidence for `constant_variance_share` (branch `hetero-mean-first`): on `auction_verification`, where short chains take a cliff of the mean for noise, it gives an RMSE of 0.70 instead of 2.68 times that of
      the constant variance at a burn-in of 2,500, and it was lower on 8 of 10 data sets (`calibration/hetero_auction/README.md`). The harm on r_cpu stands.

## 2.5.0: GPU backend

It adds no model and does not change what an R user gets by default.

### GPU backend: what is left

The GPU backend is in v2.3.0 (merged on 2026-12-24): what it does, the design and the times are in FINISHED.md, 2.5.0. It is off by default,
serves all 14 languages, and models are still fitted on the CPU.

- [ ] Run `test_gpu "[real]"` on an AMD GPU (`scripts/gpu/amd/`). The first kernels compile to AMD's machine code, but no AMD GPU was available to run them.
- [ ] Time the features on a GPU made for computing. The Quadro T2000 computes in double precision at 1/32 of its speed in single, so such a GPU should gain
      more. Causal effects and projection weights, which gain only 2x on the T2000, depend most on it.
- [ ] Publish the prebuilt GPU libraries (`gpu-libraries.yml`), once the engine of 2.4.0 is final: push the tag `gpu-v2.4.0`, which makes the draft release; run `test_gpu "[real]"` on the T2000
      with the draft's packages for Linux and Windows after `get_nvidia_files`; publish. The packages contain no file of NVIDIA's (FINISHED.md, 2.5.0). Name no download in the documents before that.
      Not run: a Mac that is not virtual.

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
- **Updating a fitted model with new data** (`bart_machine_update()`): each chain restarts from its last draw on the old and new rows together, with a short burn-in. Written
  and tested for regression and binary classification in R, then shelved on 2026-12-30: an update takes as long as a fit from scratch with the same burn-in of 50 (0.96 to 1.10 of
  the time), needs as much memory or more, and is no more accurate on nearly all of 20 data sets. It also failed the accuracy rule set in advance (error 0.990 of a full
  fit's, 95% interval 0.963 to 1.018, where the upper end had to be below 1.01), and after many updates it behaves like a very long chain (error of f 1.15 times a refit's and
  coverage 0.914 on Friedman #1 after 60). With new data, fit the model again. `bart_machine_export(include_training_data = TRUE)`, which only served updates, is shelved with
  it. The tag `archive/model-update` has the code and the studies; the reasons in full are in `calibration/model_update/REPORT.md`. Revisit with a method whose cost depends on
  the new rows only, or for data too large to go over again.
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

### A build that ends by itself (`fit_until_convergence`, as in YARF)

Studied in December 2026 and dropped: four rules for the end of the burn-in and one for the number of draws, each with its conditions fixed beforehand. Without new evidence, no more rules that only look at the draws.

- **Is the burn-in over? An equivalence test for every quantity** (`calibration/auto_burn_in/`): f(x) at 50 rows and sigma^2 must all have a drift below a share of a posterior standard deviation. With up to 16 chains it never stopped on Friedman #1 (it would take about 270 for
  0.1 standard deviations): the chains mix so slowly that their window means are too noisy. R-hat below 1.1 was not reached there either.
- **Is the burn-in over? One pooled drift of the mean prediction** (`calibration/auto_stop/`), in shares of the variance of `y`: it passed in 0, 0 and 38% of the runs on Friedman #1 with 4, 8 and 16 chains, and 0, 16 and 70% on a step function. The true drift is below the tolerance almost from the
  start, so it waits for the noise to fall; and the drift was only about 17% of the bias that was left.
- **Is the burn-in over? Chains from two starts that must agree, and a decay fitted to sigma^2 and the number of leaves** (`calibration/two_starts/`): all starts are off in the same direction, so agreement says little; the fitted decay levels off too soon and stopped too early in 13 to 29% of its stops. Left as
  research: coupled chains (Biswas, Jacob and Vanetti 2019), which bound the distance, and a start from the other side, which the engine does not have.
- **Are there enough draws?** (`calibration/auto_stop/`): the estimate is right (within about 6% of the true sampling error), but it does not see the bias of the burn-in: by the distance from the posterior 10, 23 and 49% of its stops were too early with 4, 8 and 16 chains. With 4 chains it cost 12 times the
  work of the default for 2% less error. So the number is shown, and decides nothing.
- A longer burn-in is no safe way out: on Friedman #1 16,000 iterations instead of 250 raised the RMSE by 16%, on the step function they lowered it by 9%. More chains did better than all rules there: 8 instead of 4, with the same draws, 4% less error for 1.5 times the work; on more real data the gain was smaller (`calibration/num_chains/`).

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
