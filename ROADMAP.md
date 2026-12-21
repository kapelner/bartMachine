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
| 2.4.0 | Log-linear multinomial and count regression (Murray 2021), if both multiclass methods of 2.3.0 disappoint | Leaf family changes (log-linear) | 1-2 months | Medium |
| 2.4.0 | Soft splits (as in bartisan), research project behind an option | No, every row reaches every leaf | 2-4 months | High |
| 2.5.0 | GPU backend in CUDA, translated from the removed TornadoVM kernels (prediction first; training only if a feasibility test shows a gain at large n), with AdaptiveCpp tried for AMD and Intel GPUs | Yes for prediction; training may need a depth limit and binned predictors | 1-2 months for prediction; training not estimated | High |
| 2.5.0 | Bindings of the C++ core for other languages: Python, JavaScript, MATLAB, Julia, Java, Ruby, C#, Rust, Go, PHP, Stata, Erlang and Swift | Yes, no engine change | Weeks for the C interface and Python, then days to weeks per language; upkeep of each | Medium |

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

- [ ] Finish the remote checks on the release branch. On 2.1.0 (December 17) macOS, Windows, R-devel, the previous R and CRAN's
      incoming checks passed; on 2.2.0 (December 17) R-CMD-check failed on Windows (release and devel). First run on 2.3.0 (run
      50742152197, commit 1416a9d, 2026-12-21): every platform failed, for three reasons.
      - The fingerprint test's data used R's sin() and rnorm(), whose last bits depend on the platform's libm: every platform but this
        machine (fixed by the agent-friendliness session: data from runif(), sample() and + - * / only; not yet pushed).
      - macOS only: R parses decimal text with its R_strtod in long double, which on Apple's ARM processors is double, so 53 of the 799
        decimal fields of the reference data parse one unit in the last place off, and the fits, model-file bytes and predictions of
        test-reference-kinds.R and test-model-file.R differed (fixed: the tests read exact .rds copies, `fixtures/make_exact_copies.R`;
        not yet pushed). The other languages parse with a correctly rounded strtod and passed on macOS.
      - Windows: the R process crashes silently at the first `bartMachine()` (since 2.2.0 in the tests, since 2.3.0 in the examples),
        while the C interface's tests with MinGW's GCC, threaded fits included, pass; Julia's Windows tests (MSVC) also crash in a
        threaded test. Cause unknown: `.github/workflows/windows-crash.yml` fits under gdb with 1 and 2 threads on the next push.
      Rerun on e77097c (run 50866165826, 2026-12-21): the first two are fixed, macOS, every Ubuntu job and CRAN's extra check pass;
      Windows (release and devel) still fails. Open until R-CMD-check passes on every platform. Also open: the job without suggested packages (it lacked R.rsp, fixed in the
      workflow), `cpp-checks` (sanitizers, valgrind, fuzzing), which has not run on GitHub yet (it can only be started by hand once its
      workflow file is on `master`), and win-builder and mac-builder (`scripts/release_tarball.sh --submit`). Then merge the branch into
      `master`.
- [ ] Rerun the selection part of `calibration/inference/null_rates.R` with the new cutoffs of `var_selection_by_permute()`, and renew its two rows
      in `calibration/inference/README.md`.
- [ ] Update the notes to the maintainers of the seven packages that use bartMachine to the release version, and send them
      (written for 2.1.0, in `metadata/maintainer_notes/`, not in the repository), at least two weeks before the submission. bartMan needs a new version: its
      `extractTreeData()` calls the Java object of 1.x. bartXViz's `barps()` reads the old names of the interval columns.
- [ ] Fill in the TODOs of `bartMachine/cran-comments.md` (now for 2.3.0; its reverse-dependency table is still of 2.1.0) and submit to CRAN, only
      once 1.4.5 is there: users need its `bart_machine_export()` to convert their saved models, and the vignette sends them to the
      CRAN archive for it.
- [ ] After the GitHub release of 2.3.0, publish the MCP server's container image: run the `mcp-image` workflow by hand with
      `push = true` on the release tag (`gh workflow run mcp-image.yml --ref <tag> -f push=true`; its file must be on `master` first),
      make `ghcr.io/kapelner/bartmachine-mcp` public in the package's settings on GitHub (new packages start private), then run
      `mcp-publisher login github` and `mcp-publisher publish` in `mcp/` (MCP registry). Until then the workflow only builds and
      smoke-tests the image.


## 2.3.0: new models that keep the core assumption

Three groups, in the order to build them: wrappers on the existing fits, additions to the sampler, and second forests. Every tree still
splits the data into separate leaves that each hold one constant.

### Releasing the other languages: the work done once

Each workflow below is written and passes actionlint; what each needs from the maintainer (accounts, secrets, environments, the split
repositories) and what its first run must show are in `changes/v2.3.0-lang-ci.md`, `v2.3.0-lang-release.md` and `v2.3.0-lang-publish.md`.
`foreign_language_releases/` says how to release each language's package (one file per language). What it needs done once in the repository, before any first
release, is here; accounts, tokens and the first uploads stay the maintainer's (2.5.0). Every workflow runs on pushes that touch its folder,
`bindings/` or the engine, and the release workflows on their tags only (`<folder>-vX.Y.Z`).

- [ ] **One CI workflow that tests every language** on Linux, macOS and Windows: build each package against the engine of the commit
      (`bindings/vendor.py`) and run its tests, with the reference models compared exactly. A language whose toolchain a runner lacks
      (MATLAB needs `matlab-actions/setup-matlab`, Stata cannot run at all) says so in the job instead of passing silently.
      Workflow written, not yet run (`languages.yml`); open until its first run on GitHub passes.
- [ ] **One job that compares every language with the reference models** (`bindings/reference/`, `sha256sum -c SHA256SUMS` first) and
      fails on any difference in the last bit, so that an engine change that breaks one language shows at once.
      Workflow written, not yet run (the jobs `engine` and `reference` of `languages.yml`); open until its first run on GitHub passes.
- [ ] **One reusable workflow for the five native libraries** (`linux-x86_64`, `linux-aarch64`, `macos-aarch64`, `macos-x86_64`,
      `windows-x86_64`) that the Java jar, the C# package and the PHP split repository carry. Decide and test there, once for all three:
      Linux in a `manylinux` container (old glibc), OpenMP on macOS (ship `libomp` or build single-threaded), OpenMP on Windows (`vcomp140.dll`
      or MinGW with a static runtime). Only the Linux x86-64 library was ever built.
      Workflow written, not yet run (`native-libraries.yml`, with `scripts/build_native_library.sh`, `check_native_library.py` and `place_native_libraries.sh`); open until its first run on GitHub passes.
- [ ] **Python:** a wheel workflow with cibuildwheel (the platforms of `[tool.cibuildwheel]` in `python/pyproject.toml`; decide on musllinux),
      publishing to TestPyPI and then PyPI by trusted publishing from the environments `testpypi` and `pypi`.
      Workflow written, not yet run (`release-python.yml`); open until its first run on GitHub passes.
- [ ] **JavaScript:** a workflow that builds the Node prebuilds (`npm run prebuild` on five runners), merges `prebuilds/`, builds the wasm files
      (`npm run build:wasm`) and packs the tarball; publishing through trusted publishing after the first release by hand.
      Workflow written, not yet run (`release-js.yml`); open until its first run on GitHub passes.
- [ ] **MATLAB:** a workflow that builds the MEX files with `matlab-actions/setup-matlab` on Linux, Windows and macOS for the GitHub release;
      a packaging script for the `.mltbx` (`ToolboxOptions`, with a toolbox UUID generated once and never changed, `MinimumMatlabRelease`);
      decide whether the toolbox gets its own repository (`kapelner/bartmachine-matlab`), since File Exchange follows every release of the
      repository it is linked to.
      Workflow written, not yet run (`release-matlab.yml`, `matlab/package_toolbox.m`); open until its first run on GitHub passes.
- [ ] **Julia:** the TagBot workflow (`subdir: julia`), and a Documenter workflow that deploys `julia/docs` into a subfolder of `gh-pages`
      (`dirname = "julia"`) next to the pkgdown site, with its deploy key. The Yggdrasil recipe (`julia/yggdrasil/build_tarballs.jl`) still
      holds a zero commit hash and is not run: run it once locally with BinaryBuilder.
      Workflow written, not yet run (`julia-tagbot.yml`, `julia-docs.yml`, and a step in `pkgdown.yaml`); open until its first run on GitHub passes.
- [ ] **Java and C#:** release workflows that take the five libraries and build the jar (`mvn -Prelease`, signed with the GPG key from
      secrets) and the NuGet package (`dotnet pack -p:AllPlatforms=true`, trusted publishing).
      Workflow written, not yet run (`release-java.yml`, `release-csharp.yml`); open until its first run on GitHub passes.
- [ ] **PHP and Swift:** a workflow that keeps the split repositories (`kapelner/bartmachine-php`, `kapelner/bartMachine-swift`) up to date with
      `git subtree split`, and at a release commits what the main repository ignores (PHP: `lib/` with the five libraries and `engine/`; Swift:
      `Sources/CBartEngine` from `bindings/vendor.py`) before tagging `X.Y.Z` there. The two repositories are created by the maintainer.
      Workflow written, not yet run (`split-php-swift.yml`); open until its first run on GitHub passes.
- [ ] **Go:** a workflow that makes the release branch (never merged back) with the output of `go/vendor_engine.py` committed, and tags
      `go/vX.Y.Z` on it.
      Workflow written, not yet run (`release-go.yml`); open until its first run on GitHub passes.
- [ ] **Rust and Erlang:** a check that `cargo publish --dry-run` (both crates) and `rebar3 hex build` succeed, since they compile on users'
      machines and nothing else tests the packaged sources.
      Workflow written, not yet run (the job `packaging` of `languages.yml`); open until its first run on GitHub passes.

### The other languages: what R does that they don't yet

Found by a survey of R's exports against `bindings/c/bart.h` and the packages (December 2026). R's `summary()` / `print()` of a model is done
(`bart_summary()`, `changes/bindings-2.3.0-kinds.md`). Most of the rest is already in the engine and only needs the C interface and a wrapper
per language.

- [ ] **Printed summaries of the other model kinds** in the 13 languages: causal effects (`print.bartMachineCausal`), survival, competing
      risks, recurrent events and hurdle (`print.bartMachineSurvival`, `print.bartMachineHurdle`) and multiclass (`summary_multiclass`).
      The C functions exist: `bart_wrapper_summary_text()` and `bart_multiclass_summary()`, tested against R's text in
      `bindings/reference/{wrappers,multiclass}/summary_*.txt`; what is left is a `summary()` / `print` method per language that calls
      them and a test that compares with those files, as for `bart_summary()`.
- [ ] **Full convergence diagnostics in every language**: wrap `bart_convergence_diagnostics()` (R-hat, bulk / tail ESS and Geweke z of
      sigma^2, k, the number of leaves and f(x) at chosen rows, with the flags) and `bart_convergence_text()` (R's
      `print.bartMachine_convergence`, line for line) in the 13 packages, each tested against `bindings/reference/*/convergence_*`. Still
      R only: the multiclass model's diagnostics (the leaves of every forest and the class probabilities at the rows).
- [ ] **R's messages during a fit and its warnings**, which the other languages don't print. Examples: "Now building bartMachine for
      classification where "No" is considered the target level…" and "Missing data feature ON"; too few permutations for the chosen alpha;
      extra columns ignored, and rows dropped for missing values. Make them shared text from the options, shown behind a verbose flag.
- [ ] **Cross-validation that behaves the same everywhere**: C#, Swift and Stata pick the best grid point, but Python, Ruby, Julia and Rust
      only return the out-of-fold predictions. Every language should return R's `k_fold_cv` error metrics (rmse, L1, L2, pseudo R^2, or the
      confusion matrix), and `bartMachineCV`'s best point and refit.
- [ ] **`linearity_test` and the early stop of permutation tests (`stop_alpha`) in every language**: the C interface has them (2.3.0):
      `bart_ols_residuals()` (the residuals the test models), `bart_permutation_stop_after()` (R's `stop_alpha` to a count) and
      `bart_permutation_test_ex()` (`stop_after`, and the number of permuted fits made). Each language wraps them: `linearity_test(X, y,
      stop_alpha)` is `bart_ols_residuals()`, a model of those, then `bart_permutation_test_ex()` with no columns; reference
      `bindings/reference/nodes/linearity.txt`.
- [ ] **The node functions and `dummify_data` in every language**: the C interface has them (2.3.0): `bart_model_matrix()` (`dummify_data`),
      `bart_leaves()` and `bart_same_leaf()` (`node_prediction_training_data_indices`), `bart_projection_weights()` and `bart_node_table()`
      (`extract_raw_node_data`, a `bart_results` table). The language's model must hold on to its training table (or ask for it) to pass it.
      `regression_kludge` of `get_projection_weights` (a slope from R's `lm()`) is not in the C interface. Reference
      `bindings/reference/nodes/{regression,classification}.txt`.
- [ ] **Cross-validated hyperparameter search** (random, halving, Bayesian optimization) and **`var_selection_by_permute_cv`**: both
      already in the engine.
- [ ] **Smaller gaps found while writing the vignettes** (each vignette says where it leaves one out): inclusion counted by trees for a
      fitted model (`count_splits(..., true)`) and the split probabilities of the sparse prior.
- [ ] **Rewrite the Stata package as a native one**: a Stata C plugin calling the C library (`bindings/c/bart.h`) directly, so that it no
      longer needs Python, the `bartmachine` Python package or `python set exec`, the setup that most Stata users' questions would be about.
      One `net install` with a plugin per platform (`.pkg` platform lines; the five `libbart` builds of `native-libraries.yml` are the
      start), plotting with Stata's own graphs from the C interface's plot data, and the same commands and results as today (the
      real-Stata tests of `stata/tests/run_in_stata.py` and the reference models). Also works before Stata 16.
- [ ] **The largest pieces: Bayesian causal forests, then the sampler additions** (the engine saves them, model file code 30: a linear part
      and random intercepts, censored and ordinal responses, heteroskedastic BART). The vignettes leave their subsections out with a
      sentence each. Stata does not offer recurrent events or the competing risks' cumulative incidence.

### The MCP server without R or a clone of the repository

The MCP server (`mcp/`, 0.2.0) is one R script: today it needs R, bartMachine and the script from a clone. MCP clients expect a one-line
launch with nothing to set up (`uvx ...`, `npx ...`). From the smallest step to the largest:

- [ ] **The server inside the R package**: `mcp/bartmachine_mcp.R` moves to `inst/mcp/`, started by an exported `mcp_serve()`, so that
      `install.packages("bartMachine")` is the whole setup (`"command": "Rscript", "args": ["-e", "bartMachine::mcp_serve()"]`) and the
      server always matches the installed version. jsonlite in Suggests; `mcp-test`, the plugin manifest, `server.json`, the Dockerfile
      and `mcp/README.md` follow.
- [ ] **Publish the container image** `ghcr.io/kapelner/bartmachine-mcp` (the `mcp-image` workflow and `server.json` are written): no R
      and no clone, but Docker. Then publish to the MCP registry (`mcp-publisher publish` in `mcp/`).
- [ ] **A Python MCP server on the `bartmachine` package** (`uvx bartmachine-mcp`): the usual way MCP servers are installed, also as a
      one-click Claude Desktop extension (`.mcpb`) and in the MCP registry. The same tools and tool names as the R server, on the same
      engine, so model files pass between the two; `mcp/test_server.py` run against both. Needs the wheels on PyPI first (the Python
      item of "Releasing the other languages"). Missing or reduced until the Python package has them (see `bindings/LANGUAGES.md`):
      Bayesian causal forests, ordinal and censored models, `linearity_test`, the full convergence diagnostics.
- [ ] **A JavaScript MCP server on the `bartmachine` npm package** (`npx bartmachine-mcp`), on the WebAssembly build so that nothing
      compiles on the user's machine; the same tools and tests as the Python server. Needs the npm release first.

### Mixing of k with `sample_k = TRUE` (the default for binary classification)

The calibration study of 2.3.0 (run 50508582737) found binary classification mixing worse than in 2.2.0. On sim-friedman classification
(20 replicates, the study's settings) k itself has the largest R-hat in 159 of 160 fits with `sample_k = TRUE` (1.4-1.85; every other
quantity stays under about 1.1), and the median bulk ESS of f(x) falls from 445 to 270 (balanced, n 250) and from 216 to 68 (about 7%
positives), `sample_k` and `sparse` each costing part of it; accuracy and coverage of P(y = 1 | x) are unharmed. Script and results:
`calibration/investigate_samplek_mixing/` (local).

- [ ] Give k a better-mixing update (engine work): e.g. a joint move of k with the leaf values, or an update of k on a transformed scale,
      checked with `calibration/stationarity/exact_check.R` and kept only if the ESS of k and of f(x) rise at no cost to accuracy.
- [ ] For binary classification with `sample_k = TRUE`, a longer default burn-in or more draws, sized so that the ESS of f(x) is back near
      2.2.0's on the imbalanced simulations; documented in `bartMachine()` and NEWS.md.

### Last: the R package moves to `R/`

Every other language has its package in a lowercase folder at the root of the repository (`python/`, `julia/`, ...); the R package moves from
`bartMachine/` to `R/`, capitalized as the R community writes it (R takes the package's name from `DESCRIPTION`, so `R CMD build R` still makes
`bartMachine_<version>.tar.gz`; its R code is then in `R/R/`).
Done after all the 2.3.0 work in worktrees is merged, since it touches every path of the engine, and before the release.

- [ ] One commit that only moves the folder (`git mv bartMachine R`) and changes every reference: the CI workflows, `scripts/` (the toolbox,
      `copy_package.sh`, the hooks, the release and check scripts), `cmake/`, `cpp_tests/`, `bindings/` (`vendor.py`, the CMake files) and the
      packages of the other languages (`../bartMachine/src`), `calibration/`, `skills/`, `mcp/`, `.claude-plugin/`, AGENTS.md, CONTRIBUTING.md,
      README.md, CITATION.cff, codemeta.json, `.Rbuildignore`, the r-universe and pkgdown settings, and the graft index (`graft build`).
- [ ] Check it: `scripts/dev/run checks`, `test`, `test-cpp`, `check` (with the vignette), `skill-recipes`, `mcp-test` and every binding's tests pass,
      and CI on the pushed branch.
- [ ] Tell users in NEWS.md and the README that installing from GitHub now needs `subdir = "R"` (e.g. `remotes::install_github("kapelner/bartMachine",
      subdir = "R")`); tell the maintainers of the packages that depend on bartMachine if any of them install it that way.

### Before starting 2.4.0: archive bartMachineJARs

- [ ] Once 2.x is on CRAN and users have had time to convert their models, ask CRAN to archive bartMachineJARs. Keep its repository
      read-only for anyone pinned to 1.x.

## 2.4.0: new models that change the core assumption

Each changes what a leaf holds or how a split routes rows, so each touches the leaf updates, the likelihood ratios,
the caches and prediction. They wait until the earlier releases are done and a study shows the gain.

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

- [ ] Study a default prior that does not overfit at stationarity: more trees (200 holds at n = 200 but not at 1,000), the sigma^2 prior (nu = 10,
      q = 0.75 holds coverage at n = 200), or a coarser set of split values. Needs the calibration study with long chains on every component.
- [ ] The R-hat line of `summary()` / `print()` uses f(x) instead of sigma^2, whose large R-hat at default lengths is expected, and held-out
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
language only, without empty releases of the others (and of R on CRAN). The version is written once, in `bartMachine/DESCRIPTION`. To do
before the first release on a registry:
- [x] `scripts/sync_version.py` copies the version into every package's manifest (`pyproject.toml`, `package.json`, `pom.xml`, `Cargo.toml`,
  the `.csproj`, `Project.toml`, the gemspec, `composer.json`, `rebar.config`/`.app.src`, `Package.swift`, the Stata `.pkg`/`.ado`), and
  `--check` fails if the major.minor of one differs.
- [x] Every package goes from 0.1.0 to 2.3.0, and its `CHANGELOG.md` starts there.
- [x] Go's module path becomes `github.com/kapelner/bartMachine/go/v2` (Go requires the major version in the path from 2 on), before anyone
  installs it.
- [x] Review each binding's public API before it is released as 2.3.0: from then on it is kept until 3.0.

### GPU backend (CUDA, portable to AMD and Intel)

The GPU support is removed in the port (2.0.0). After 2.4.0, bring it back as CUDA: take the TornadoVM kernels from
commit 5173f8a, the last one that has them (`bartMachine/java/bartMachine/GpuForestPredictor.java` and
`GpuPredictorBridge.java`; the benchmarks are in `scripts/gpu/`) and translate them. They already use TornadoVM's `KernelContext` API, which has CUDA-style
explicit thread IDs, over flat arrays like those the C++ engine keeps, so the kernels translate almost directly. The
backend is optional at build time and at run time, with the CPU path as the fallback when no GPU is found.

Which GPUs: the goal is all major vendors, NVIDIA first, then AMD and Intel, then Apple. TornadoVM supports NVIDIA, AMD, Intel and Apple devices (bartMachine was tested on NVIDIA). The closest C++ counterpart is AdaptiveCpp
(https://github.com/AdaptiveCpp/AdaptiveCpp), which also compiles the kernels at run time. Its portable CUDA mode (PCUDA;
Alpay & Heuveline 2026) compiles CUDA code into one binary for CPUs and NVIDIA, AMD and Intel GPUs, so the kernels can be written once, in CUDA.
Alternatives considered: Kokkos and Intel's oneAPI (SYCL; no Apple GPUs, to be confirmed) and WebGPU (covers Apple, but has
no standard double precision and the kernels would have to be rewritten in its own shading language).

- [ ] Prediction first: translate `gpuPredictMeans` and `gpuPredictPosteriorSamples` (one thread per test row
      over the flat forest). Measure where it pays off against the multithreaded CPU path (the
      current threshold is 1,000 rows).
- [ ] Write the kernels in plain CUDA, with the number type as a template parameter (`double` now, `float` possible later).
- [ ] Build the same kernels with AdaptiveCpp's PCUDA and test them on an AMD and an Intel GPU. Keep it only if the results
      match and the speed is close to the native CUDA build on NVIDIA.
- [ ] Macs stay on the CPU for now. AdaptiveCpp's Metal backend is experimental (tested only on macOS 26 with Apple Silicon)
      and supports only SYCL, not PCUDA, and Apple GPUs have no double precision, so it needs `float` kernels and a
      looser tolerance. Look again when that backend matures.
- [ ] Then training, for large n only: see "Training on the GPU" below.
- [ ] Results must match the CPU path within floating-point tolerance (summation order differs on the GPU), checked
      by the comparison harness from 2.0.0. For reference, the TornadoVM path of 1.4.5 agrees with the CPU to about 1e-13
      for regression (with and without missing data) and 1e-7 for classification, whose GPU code approximates the normal
      cdf (Quadro T2000, 2026-12-17).
- [ ] Report which device is used. The TornadoVM path falls back to the CPU without a message, which hid setup errors.
- [ ] Packaging: CRAN can build neither CUDA nor AdaptiveCpp, so ship it as a separate build option or package, with
      installation instructions. Test on Linux and on Windows, including WSL2. (The GPU does work under WSL2: TornadoVM
      finds it when its options are read from `$TORNADO_SDK/tornado-argfile`, see the README. The earlier benchmark found no
      GPU, probably because those options were missing.)

#### Training on the GPU

Training is much harder to speed up than prediction, and for most datasets a GPU would make it slower. A chain updates one
tree at a time, each update needs the residuals of the one before, and each update is small. Measured on one core
(1.4.5, 50 trees, p = 10, 2026-12-17):

| n | time per tree update |
|---|---|
| 500 | 4 us |
| 5,000 | 33 us |
| 50,000 | 350 us |

Starting a GPU kernel and moving data typically costs tens of microseconds (not measured here), and a default fit makes
62,500 updates. So there is nothing to gain at n in the thousands, and possibly something from n of about 50,000 up.

It can be done with a sampler designed for it. Petrillo (2024, arXiv:2410.23244; full entry in `REFERENCES.md`) reports up
to 200x over one Apple M1 Pro core on an Nvidia A100, the full gain only at n of about 1,000,000 or more. That sampler stores
each tree as fixed-size arrays with a maximum depth (6 by default), replaces each predictor by its one-byte index in a
grid of at most 255 cuts, avoids branches, and is written as operations on whole matrices.

Two ways to do it:

- **Offload the per-row work** (residuals, per-leaf sums, the latent draws for classification) and keep the proposals on the
  CPU. The model stays the same, but every tree update still costs at least one round trip to the GPU.
- **Run the whole chain on the GPU**, as in Petrillo (2024). No round trips, but a second sampler to maintain, and the model
  changes slightly: a maximum tree depth and split values from a grid (as `num_cuts` does now). Interaction
  constraints, missing data and the covariate prior would each need a GPU version.

- [ ] Decide whether it is worth doing before writing a sampler. Measure the round-trip time of an empty kernel and of the
      per-leaf sums at n = 10,000, 100,000 and 1,000,000, and compare it with the C++ engine on all cores, not with one
      core. Stop here if the gain at n = 100,000 is below about 3x.
- [ ] Benchmark Petrillo's implementation on the same data and GPU. If it already serves users with very large n, pointing
      to it may be better than maintaining a second sampler.
- [ ] If it goes ahead, start with offloading the per-row work, with the residuals and the row-to-leaf assignments kept on
      the GPU between updates so that only the proposal and the leaf sums are exchanged.
- [ ] Keep the CPU as the default, use the GPU only above a threshold of n, and make it an explicit choice: draws for a given
      seed will differ between the two.
- [ ] Validate against the CPU sampler in distribution, not draw by draw: the exact-posterior check of
      `calibration/sbc_leafcount/`, then the calibration study (RMSE, interval coverage, R-hat).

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
| Stata | the Python package, through Stata's Python integration (16 or later); a beta from GitHub until it has run in Stata |

- [ ] The first releases, as `foreign_language_releases/` says: Python first, then by demand. PHP and Swift need split repositories, Julia a
      Yggdrasil pull request and a manual merge in the General registry (a package in a subfolder), Stata a beta from GitHub.
- [ ] **Every language's vignette run on every site build** (`language-vignettes.yml`, called by `pkgdown.yaml`): written, run locally only
      for Go and Rust; open until its first run on GitHub passes for all 12 languages (MATLAB's headless publish, Swift on the runner's own
      toolchain and Stata's 4-thread run are the least certain).
- [ ] As each package is published, link its registry page in the vignette: its row of Table `tab:languages` in the introduction of
      `bartMachine.Rnw` (now registry names only, "None is published yet"), as the introduction links CRAN for R; and the same in the
      README.
- [ ] What could not be run here (each package's `TESTED.md` lists it): every platform but Linux x86-64, older versions of the languages, the
      browser page of the JavaScript package, Ctrl+C in MATLAB and Octave, the Stata commands in Stata, drawing with Plots.jl in Julia, DocFX,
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
BART engine; if the causal and survival items land, most of them could be built on it, but there is no reason
to re-implement them here.

- **Causal inference beyond the causal-effect wrapper (2.3.0):** bmabart (mediation analysis), borrowr (borrowing information
  between data sources), CIMTx (multiple treatments with a binary outcome), riAFTBART (multiple treatments with
  clustered survival outcomes), SAMTx (sensitivity to unmeasured confounding), PSPI (generalising trial results to
  a target population), cjbart (heterogeneous effects in conjoint experiments), BayesPocket (periodontal studies).
  tidytreatment provides tidy summaries for other packages' causal fits; see the `tidy()` item in 2.3.0.
- **Varying-coefficient models:** VCBART and sparseVCBART model y as a sum of covariates times BART-estimated
  coefficient functions, which needs several forests whose leaves are slopes rather than constants. That builds on
  the linear-part item; revisit after it lands.
- **Distributed-lag models** (dlmtree), **count responses via transformation** (countSTAR) and **empirical-Bayes
  co-data split priors** (EBcoBART; bartMachine's fixed `cov_prior_vec` already lets users supply split
  probabilities, and the DART item would learn them).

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
  tests in bartMachine and the DART item cover this need.
- **Applications** that use BART inside a larger method, such as contextual bandits (BART Thompson sampling, Deng et al.
  2026, arXiv:2602.07767), instrumental variables and spatial or longitudinal models. These fall under "applications
  built on BART" below.

## References

Full citations with DOIs for every author-year citation in this file are in [REFERENCES.md](REFERENCES.md).
