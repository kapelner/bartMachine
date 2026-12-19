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
| 2.1.0 | Release: CI on the pushed branch, notes to the maintainers, CRAN, then archive bartMachineJARs | Yes | Days, plus two weeks of notice | Low |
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

## 2.1.0 release

2.1.0 goes to CRAN instead of 2.0.0, in which `linearity_test()` and the omnibus `cov_importance_test()` for regression reject always. The code is
done (FINISHED.md). Open are the steps that go outside the repository. Still to decide: whether CRAN gets 2.1.0 or a later version
(this checkout is at 2.3.0). CRAN has 1.4.4, so the 1.4.5 precondition below still holds.

- [ ] Finish the remote checks. Done on the branch on December 17 (started by hand): macOS, Windows, R-devel, the previous R and CRAN's incoming checks
      pass. Open: the job without suggested packages (it lacked R.rsp, fixed in the workflow), `cpp-checks` (sanitizers, valgrind, fuzzing), which has not run on
      GitHub yet, and win-builder and mac-builder (`scripts/release_tarball.sh --submit`). Then merge the branch into `master`.
- [ ] Rerun the selection part of `calibration/inference/null_rates.R` with the new cutoffs of `var_selection_by_permute()`, and renew its two rows
      in `calibration/inference/README.md`.
- [ ] Send the notes to the maintainers of the seven packages that use bartMachine
      (written, in `metadata/maintainer_notes/`, not in the repository), at least two weeks before the submission. bartMan needs a new version: its
      `extractTreeData()` calls the Java object of 1.x. bartXViz's `barps()` reads the old names of the interval columns.
- [ ] Fill in the TODOs of `bartMachine/cran-comments.md` and submit to CRAN, only once 1.4.5 is there: users need its `bart_machine_export()` to convert
      their saved models, and the vignette sends them to the CRAN archive for it.
- [ ] Once 2.1.0 is on CRAN and users have had time to convert their models, ask CRAN to archive bartMachineJARs. Keep its repository read-only for anyone pinned to 1.x.

## 2.2.0: upgrades of the current machinery

No new models: the same responses and questions as today, with better tuning, priors, sampling, burn-in, handling of missing values and of factors. What
changes the prior, the sampler or the split rules is an option that is off by default.

Nothing open: the calibration rerun with the final engine is done (FINISHED.md, 2.2.0).

## 2.3.0: new models that keep the core assumption

Three groups, in the order to build them: wrappers on the existing fits, additions to the sampler, and second forests. Every tree still
splits the data into separate leaves that each hold one constant.

### Defaults

`sparse = TRUE` and, for binary classification, `sample_k = TRUE` are the defaults, with the leaf-variance prior centred on `k` (FINISHED.md, 2.3.0).

### Wrappers on the existing fits, and multinomial probit

New response types and questions answered by wrapping the existing regression and classification fits, with no engine change. The one exception is
multinomial probit, which adds to the sampler; it is here so that both multiclass methods come out, and are compared, together. Following
2.1.0, the R side of each wrapper stays thin: data expansion and summaries that loop over many rows or draws go into
C++, and R keeps the interface and the plots.

#### Left from multiclass classification (done: FINISHED.md, 2.3.0)

Sequential binary, multinomial probit with Sigma = I and with a full Sigma are done, exactly checked, saved and documented.

- [ ] Rerun the 11 multiclass shards on CI (sim-multiclass-<setting>, bench-multiclass-<dataset>), to add the BART::mbart / mbart2
      comparison at full size; the default is decided (FINISHED.md). Open until those shards pass within the 6-hour limit.


### Releasing the other languages: the work done once

Each workflow below is written and passes actionlint; what each needs from the maintainer (accounts, secrets, environments, the split
repositories) and what its first run must show are in `changes/v2.3.0-lang-ci.md`, `v2.3.0-lang-release.md` and `v2.3.0-lang-publish.md`.
`foreign_language_release.md` says how to release each language's package. What it needs done once in the repository, before any first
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

## 2.4.0: new models that change the core assumption

Each changes what a leaf holds or how a split routes rows, so each touches the leaf updates, the likelihood ratios,
the caches and prediction. They wait until the earlier releases are done and a study shows the gain.

### Log-linear multinomial and count regression (Murray 2021)

Only if both multiclass methods of 2.3.0 (sequential binary and multinomial probit) disappoint. At full size (FINISHED.md, 2.3.0) they match or beat BART::mbart (26 letters: log loss 1.07 against 1.24, at 1/40 of its
time) and trail a ranger probability forest on 4 of 7 real datasets; the BART::mbart2 (multinomial logit) comparison comes with the CI
rerun of the multiclass shards. Still to decide whether that counts as disappointing.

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

**Versions.** A binding for another language is no reason to release the R package: each language's package has its own version number and
release dates, and records the version of the engine it contains. The R package gets a new version only when something in it changes: the engine's
sources, or an R function (the GPU option, or reading the models that other languages save).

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
them is in `foreign_language_release.md`. Each uses the route of this table:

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

- [ ] The first releases, as `foreign_language_release.md` says: Python first, then by demand. PHP and Swift need split repositories, Julia a
      Yggdrasil pull request and a manual merge in the General registry (a package in a subfolder), Stata a beta from GitHub.
- [ ] What could not be run here (each package's `TESTED.md` lists it): every platform but Linux x86-64, older versions of the languages, the
      browser page of the JavaScript package, Ctrl+C in MATLAB and Octave, the Stata commands in Stata, drawing with Plots.jl in Julia, DocFX,
      phpDocumentor and ex_doc, PHP under a web server other than PHP's own.
- [ ] Wrap the additions to the sampler of 2.3.0 (the engine saves them, model file code 30: a linear part and random intercepts, censored and ordinal
      responses, heteroskedastic BART, Bayesian causal forests); the vignettes leave their subsections out with a sentence each. Stata does not
      offer recurrent events or the competing risks' cumulative incidence.
- [ ] Class labels in the model file of a binary classification model (multiclass files hold them since 2.3.0); until then every package lets
      the user set them after loading.
- [ ] An MLJ interface for Julia: its model types must live in the package itself, not in an extension.
- [ ] What the bindings lack that R has, found while writing the vignettes (each vignette says where it leaves one out): the convergence
      diagnostics beyond those of sigma^2 (number of leaves, f(x) at rows, Geweke); the least-squares estimate of sigma^2 that sets the prior
      (`sig_sq_est` of the model summary); inclusion counted by trees for a fitted model (`count_splits(..., true)`); the split probabilities of
      the sparse prior; `var_selection_by_permute_cv`; `linearity_test` (it needs the residuals of a linear model); replicate fits with their
      seeds (`bartMachineArr`); and, in Ruby, JavaScript and MATLAB, `bart_shapiro_wilk()`, which only the plot title shows (3 decimals).
      Each is a few lines in `bindings/` over what the engine has, then a wrapper per language.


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
