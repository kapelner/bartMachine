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
| 2.4.0 | Log-linear multinomial and count regression (Murray 2021), if both multiclass methods of 2.3.0 disappoint | Leaf family changes (log-linear) | 1-2 months | Medium |
| 2.4.0 | A default prior that does not overfit in long chains | Yes, only defaults | Not estimated | Not assessed |
| 2.4.0 | Quantile BART and nonparametric errors, on the weights and offsets per record of 2.3.0 | Yes | Not estimated | Not assessed |
| 2.4.0 | Soft splits (as in bartisan), research project behind an option | No, every row reaches every leaf | 2-4 months | High |
| 2.5.0 | GPU backend (in 2.3.0: FINISHED.md, 2.5.0), what is left: a run on an AMD GPU, prebuilt libraries; training only as a sampler of its own | Yes for prediction; training may need a depth limit and binned predictors | Days without training; training not estimated | Low without training |
| 2.5.0 | First releases of the packages for the 13 other languages (written and tested: FINISHED.md, 2.3.0 and 2.5.0) | Yes, no engine change | Not estimated; upkeep of each | Medium |

"Not planned" at the end lists what was considered and left out, with the reason: smooth leaf functions, Voronoi
tessellations, monotone BART, generalized BART, density regression, multivariate responses,
changes to the ensemble structure, and the applications better served by their own packages.
Quantile BART is planned for 2.4.0 ("Quantile BART and nonparametric errors"), nonparametric errors too; varying coefficients are still undecided.

bartMachine already has several literature extensions: missing data handled inside the trees (MIA; Kapelner &
Bleich 2015), permutation-based variable selection (Bleich et al. 2014), interaction constraints and user-given
split priors (`cov_prior_vec`).

## CRAN release of 2.3.0 or later

2.0.0, 2.1.0 and 2.2.0 do not go to CRAN: CRAN gets 2.3.0 or a later version, straight after 1.4.5. Open are the steps that go
outside the repository. CRAN has 1.4.4, so the 1.4.5 precondition below still holds.

- [ ] Finish the remote checks on the release branch (the history: FINISHED.md, 2.3.0). Still open:
      - Fix the MATLAB tests, the only failure on a3b86a2 (2026-12-24; `languages.yml` run 51528406502 and `release-matlab.yml` run 51528406628):
        `testPlots.m` has a variable with the name of its own function `drawn`, so MATLAB does not load the file, and nothing from there on ran. Then push, and get
        these and `R-CMD-check` (last run on 0833557, 2026-12-22; it runs on `master` and by hand only) to pass on the last commit.
      - win-builder and mac-builder (`scripts/release_tarball.sh --submit`, which uploads the tarball to both services; their results
        come by e-mail to the maintainer).
      Then merge the branch into `master`, which has commits that this branch lacks (workflows, badges, the presentation of 1.4.5).
- [ ] The R vignette's new text and prebuilt files are committed (ab89ff4). Open: check that it and its copy under docs/articles are rebuilt from the same outputs.
- [ ] Merge the entries of `changes/` (more than 70 files) into NEWS.md and FINISHED.md with `scripts/dev/merge_changes.sh`, once the branches still open are in;
      `changes/licence-audit.md` replaces the entries of `changes/font-licence.md`, and the "Calibration to do" line of `changes/independence-tests.md` is done.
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

Nothing: every function of R's has its counterpart, under R's name, in the 13 languages, or a reason why not (`bindings/parity.csv`; FINISHED.md, 2.3.0).
`scripts/check_parity.py` (in `scripts/dev/run checks`, and `parity.yml` on GitHub) fails when a new function lacks both, unless an item here names it.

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

### Log-linear multinomial and count regression (Murray 2021)

Only if both multiclass methods of 2.3.0 (sequential binary and multinomial probit) disappoint. At full size (FINISHED.md, 2.3.0, CI run 50508582737) they match or beat BART::mbart everywhere (26 letters: log loss 1.07
against 1.24, at 1/40 of its time). BART::mbart2, a multinomial logit with Poisson trees (the approach of this item), is about 0.1 worse in log
loss on the simulations (classes from probit models) but the best on 4 of 6 real datasets, often by much (digit_rec 0.106 against 0.192,
glass 0.649 against 0.780, iris 0.098 against 0.168, vehicle 0.511 against 0.580; worse on waveform and wine_red), at about 200 times the
time, on 2 folds each. That favours this item on real data; still to decide, perhaps after a run of mbart2 on all 10 folds.

- [ ] Murray's (2021) log-linear multinomial logistic BART. It
      needs a log-gamma leaf prior with conjugate updates under data augmentation, which changes
      `calcLeafPosteriorMean` / `Var` and the grow/prune/change likelihood ratios. It still keeps per-leaf
      sufficient statistics, and the same machinery gives Poisson and negative-binomial count regression.

### The posterior predicts worse than an early-stopped chain

With the default prior, long chains reach a sigma^2 well below the truth and a higher held-out error (n = 200: coverage 0.96 -> 0.92; n = 1,000:
RMSE +13.5%; BART and dbarts alike; `calibration/sigma_drift/`). The default burn-in of 250 acts as early stopping.

- [ ] (Under way on the branch `stationary-prior`.) Study a default prior that does not overfit at stationarity: more trees (200 holds at n = 200 but not at 1,000), the sigma^2 prior (nu = 10,
      q = 0.75 holds coverage at n = 200), or a coarser set of split values. Needs the calibration study with long chains on every component.
- [ ] (Written on the branch `summary-rhat-f`, not merged.) The R-hat line of `summary()` / `print()` uses f(x) instead of sigma^2, whose large R-hat at default lengths is expected, and held-out
      error is reported (`bart_machine_convergence_diagnostics()` already reports the R-hat of f(x) at 50 rows).

### Quantile BART and nonparametric errors

The weights and offsets per record of `bart_augment.h` (2.3.0) are what both need, so each is now a small addition. The variance forest
left forest_fires under-covering (skewness, not variance), which argues for quantile BART first.

- [ ] Quantile BART: asymmetric-Laplace errors as a scale mixture of normals (a GIG draw of each record's weight), with an exact check of
      the latent-weight step.
- [ ] DPMBART-style errors: a Dirichlet-process mixture giving each record a cluster mean and variance, with an exact check.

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
- [ ] Prebuilt GPU libraries for Linux, Windows and macOS. CRAN can build neither CUDA nor AdaptiveCpp, so the library is built separately
      (`gpu/build.sh`), which does not work on Windows yet.
- [ ] The paragraph "GPUs of all major vendors" of the vignette says that there is no GPU support. Before the CRAN release of 2.3.0, with the languages' vignettes.
- [ ] Stata installs at most 108 files (found with StataNow 19.5), and the package has 108: the next command shares a help file, or the package is split.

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
- [ ] Class labels in the model file of a binary classification model (multiclass files hold them since 2.3.0); until then every package lets
      the user set them after loading.
- [ ] An MLJ interface for Julia: its model types must live in the package itself, not in an extension.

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
  ratio needs a Laplace approximation or reversible jump. If the log-linear item lands, Poisson and multinomial are
  already covered, which are the main uses.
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
