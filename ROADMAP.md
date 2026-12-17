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
| 2.3.0 | Causal-effect wrapper (as in bartCause) | Yes, pure R on existing predictions | 1-2 weeks | Low |
| 2.3.0 | Multiclass classification, sequential binary wrapper (as in BART's `mbart`) | Yes, pure R | Days | Low |
| 2.3.0 | Multiclass classification, multinomial probit (MPBART; Kindo et al. 2016, Xu et al. 2025) | Yes; latent utilities, one forest per utility, an error covariance | 3-6 weeks | Medium |
| 2.3.0 | Discrete-time survival wrapper (Sparapani et al. 2016) | Yes, pure R | 1-2 weeks | Low |
| 2.3.0 | Competing risks and recurrent events (Sparapani et al.) | Yes, person-time expansion in R | 1-2 weeks after discrete-time survival | Low |
| 2.3.0 | Zero-inflated / semicontinuous / hurdle wrapper (Linero et al. 2020) | Yes, pure R | 1-2 weeks | Low |
| 2.3.0 | Linear / mixed-effects part (as in stan4bart) | Yes, the trees are untouched | 1-2 weeks | Low |
| 2.3.0 | AFT survival with censored responses | Yes, adds a data-augmentation step | 3-6 weeks | Medium |
| 2.3.0 | Ordinal responses (cumulative probit; Alam & Linero 2025) | Yes; latent variable plus cutpoints | 2-4 weeks | Low-medium |
| 2.3.0 | Heteroskedastic BART (Pratola et al. 2020) | Yes; adds a second, multiplicative forest | 1-2 months | Medium |
| 2.3.0 | Bayesian causal forests (Hahn, Murray & Carvalho 2020) | Yes; a second forest whose leaves multiply the treatment | 1-2 months | Medium |
| 2.4.0 | Log-linear multinomial and count regression (Murray 2021), if both multiclass methods of 2.3.0 disappoint | Leaf family changes (log-linear) | 1-2 months | Medium |
| 2.4.0 | Soft splits (as in bartisan), research project behind an option | No, every row reaches every leaf | 2-4 months | High |
| 2.5.0 | GPU backend in CUDA, translated from the removed TornadoVM kernels (prediction first; training only if a feasibility test shows a gain at large n), with AdaptiveCpp tried for AMD and Intel GPUs | Yes for prediction; training may need a depth limit and binned predictors | 1-2 months for prediction; training not estimated | High |
| 2.5.0 | Bindings of the C++ core for other languages: Python, JavaScript, MATLAB, Julia, Java, Ruby, C#, Rust, Go and PHP | Yes, no engine change | Weeks for the C interface and Python, then days to weeks per language; upkeep of each | Medium |

"Not planned" at the end lists what was considered and left out, with the reason: smooth leaf functions, Voronoi
tessellations, monotone BART, generalized BART, nonparametric errors, density regression, multivariate responses,
changes to the ensemble structure, and the applications better served by their own packages.
Quantile BART and varying coefficients are not planned for now; they become cheap after heteroskedastic BART and the
linear part, so they are decided then.

bartMachine already has several literature extensions: missing data handled inside the trees (MIA; Kapelner &
Bleich 2015), permutation-based variable selection (Bleich et al. 2014), interaction constraints and user-given
split priors (`cov_prior_vec`). Its classification handles binary responses only; `build_bart_machine` stops on a
factor with more than two levels.

## 2.1.0 release

2.1.0 goes to CRAN instead of 2.0.0, in which `linearity_test()` and the omnibus `cov_importance_test()` for regression reject always. The code is
done (FINISHED.md). Open are the steps that go outside the repository:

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

### Before the release

- [ ] Rerun the calibration study on GitHub Actions (`calibration-study.yml`) with the final engine: it needs the branch pushed. Another session has uncommitted changes to `run_study.R`, `competitors.R` and `analyze_study.R` (CPU and memory metrics), which should be finished first.

## 2.3.0: new models that keep the core assumption

Three groups, in the order to build them: wrappers on the existing fits, additions to the sampler, and second forests. Every tree still
splits the data into separate leaves that each hold one constant.

### Defaults

- [ ] Make `sparse = TRUE`, and for classification `sample_k = TRUE`, the defaults, if the calibration study confirms the local comparison of 2.2.0 (FINISHED.md, 2.2.0, "Which options should become defaults"). That changes every
      seeded result, so it waits for a version that may (2.2.0 keeps new options off), with a NEWS entry and the vignette rerun.

### Wrappers on the existing fits, and multinomial probit

New response types and questions answered by wrapping the existing regression and classification fits, with no engine change. The one exception is
multinomial probit, which adds to the sampler; it is here so that both multiclass methods come out, and are compared, together. Following
2.1.0, the R side of each wrapper stays thin: data expansion and summaries that loop over many rows or draws go into
C++, and R keeps the interface and the plots.

#### Causal-effect wrapper (bartCause-style)

bartMachine can already fit an outcome model with the treatment as a covariate and predict counterfactuals; what is
missing is the causal layer on top. This is the most common applied use of BART after prediction (Hill 2011).

- [ ] `bart_machine_causal(X, treatment, y, ...)` (name to decide): fit the response surface with the treatment as a
      covariate, predict every unit under treatment and control, and return posterior draws of the ATE, ATT, ATC and
      the individual (conditional) effects, with credible intervals.
- [ ] Optional propensity score: fit a classification model for the treatment and add its posterior mean as a
      covariate (the standard BART remedy for regularisation-induced confounding).
- [ ] Overlap diagnostics: flag units whose counterfactual posterior is much wider than their factual one (the
      common-support rules in bartCause), and report how many were flagged.
- [ ] Binary outcomes through classification, with effects on the probability scale.
- [ ] Calibration study: simulated data with a known treatment effect (coverage of the ATE interval, CATE RMSE),
      compared with bartCause on the same data.
- [ ] Consider `tidy()` / `augment()` methods so tidytreatment-style workflows can use bartMachine fits.

#### Multiclass classification: sequential binary and multinomial probit

This is the largest gap in response types: bartMachine stops with an error. BART fits multiclass models (`mbart`,
`mbart2`), and so do mpbart and GcompBART (multinomial probit). dbarts 0.9.34 and stochtree 0.4.5 do not (stochtree has
ordinal responses only).

Both methods below are built and stay available to users. Which one predicts better probably depends on the data, so the
comparison decides the default and the advice in the documentation, not which one to remove.

Shared interface:

- [ ] Accept factors with more than two levels in `build_bart_machine`, with an argument that chooses the method (name to
      decide), and return class-probability matrices from `predict` and `bart_machine_get_posterior`, in the same shape for
      both methods; check what `cov_importance_test`, `investigate_var_importance` and `plot_y_vs_yhat` should do with K
      classes.

Method 1, sequential binary (first, since it needs no engine change):

- [ ] A pure-R wrapper. Sequential conditional binary fits, as in BART's `mbart`:
      P(y = k | y >= k) for k = 1..K-1, fit with the existing probit classification. Combine the posterior draws
      into class probabilities that sum to one. Each draw of the combined probabilities is a valid posterior draw,
      unlike one-vs-rest, whose probabilities need renormalising.
- [ ] The model depends on the order of the classes: choose a default order, let the user set it, and document it.

Method 2, multinomial probit (MPBART; Kindo et al. 2016):

Each row has latent utilities W_i ~ N(G(x_i), Sigma), with one sum-of-trees function per utility, and its class is the one
with the largest utility. Given the other utilities and Sigma, each forest's update is ordinary Gaussian BART, so the leaf
prior and the grow/prune/change likelihood ratios stay as they are.

- [ ] Read Xu et al. (2025) and their package GcompBART before choosing the sampler: they report problems with the sampler of
      Kindo et al., and so does Murray (2021).
- [ ] First Sigma = I, with one forest per class: several forests in one chain and truncated-normal draws of the utilities. It has
      no reference class and no covariance to sample, and a class probability is a one-dimensional integral.
- [ ] Then a full Sigma, with K-1 utilities relative to a reference class: its prior, the constraint that fixes the scale, and the
      samplers of Xu et al. Class probabilities then need a simulated integral for each draw and row. Meant for few classes:
      with K = 26, Sigma is 25 x 25 and weakly identified. Document the choice of the reference class.
- [ ] Check the sampler against an exact posterior on a small example (as in `calibration/stationarity/exact_check.R`), and
      Sigma = I against a simulation with known class probabilities.
- [ ] Saving and reloading: extend the model file (`bartMachine/inst/export_format.md`) to several forests and Sigma.

The comparison:

- [ ] Simulated data that should favour each method: few and many classes, balanced and rare classes, independent and
      correlated utilities, classes with a natural sequence. Measure multiclass Brier score, log loss, accuracy, coverage of the
      true class probabilities, effective sample size and time.
- [ ] Measure how much the results change with the class order (sequential) and the reference class (full Sigma).
- [ ] Real data in the calibration study: several tasks with 3 to 10 classes, and the four letter-recognition tasks as one
      26-class task (sequential and Sigma = I only, if the full Sigma is too slow), compared with BART's `mbart` and `mbart2`,
      mpbart or GcompBART if they install, and ranger.
- [ ] Set the default method from the results, and say in the documentation when to use which.

#### Discrete-time survival

The BART package covers survival in two ways: an accelerated-failure-time (AFT) model with censored log-times, and a
discrete-time model that expands each subject into person-time records fit by probit BART (Sparapani et al. 2016).
nftbart adds nonparametric (Dirichlet-process) errors; ShrinkageTrees and uddbart are more specialised.

- [ ] Discrete-time survival first, as a pure-R wrapper: expand to person-time records, fit classification, and
      return survival curves and hazard ratios from the posterior draws. No engine change.
- [ ] Survival summaries: posterior survival curves, median survival time, restricted mean survival time.
- [ ] Calibration study: simulated censored data with known survival curves, compared with the BART package.

#### Competing risks and recurrent events

- [ ] Once discrete-time survival exists, competing risks and recurrent events (Sparapani and coauthors, implemented
      in the BART package) are further person-time expansions in R.

#### Zero-inflated, semicontinuous and hurdle responses

- [ ] A two-part R wrapper (classification for y = 0, regression on log y for y > 0) with combined posterior
      predictive draws, as in Linero, Sinha & Lipsitz (2020) and HOBZ-BART (Solano et al. 2025). Try it on
      ctr23_forest_fires.

### Additions to the sampler

Each adds one Gibbs step; the trees, their caches and prediction are unchanged.

#### Linear and mixed-effects part (stan4bart-style)

Model y = X beta + f(x) + e, optionally with random effects for grouped data (y = X beta + Z b + f(x) + e).

- [ ] Add a conjugate Gibbs step per iteration: draw beta given the residuals y - sum of trees, with a normal prior
      (no Stan needed). The trees then fit y - X beta. Lives in the backfitting loop of `bartMachine_e_gibbs_base`.
- [ ] Include X beta in the residuals used for the sigma^2 draw.
- [ ] Add X beta to every prediction path (posterior mean, posterior samples, credible and prediction intervals).
- [ ] Optional random intercepts per group, with one more conjugate step for their variance (inverse gamma).
- [ ] Classification: works through the existing latent-variable step (`bartMachineClassification.SampleZs`); verify.
- [ ] R interface: a `linear_covariates` argument (or a formula interface), plus extraction of the posterior draws
      of beta and the random effects.
- [ ] Verify that with the option off, results are bit-identical to the current release for a fixed seed on one
      core (the method used for the 1.4.4 performance work).
- [ ] Add to the calibration study: a simulation with a linear trend plus a nonlinear part, and grouped data.
- [ ] Check whether it fixes sim-linear's intervals: prediction intervals cover 0.943-0.944 (below 0.95) while
      credible intervals for f cover 0.997, because the trees approximate the linear signal by steps and sigma absorbs
      part of the error (see FINISHED.md, 1.4.5 Calibration).

#### AFT survival with censored responses

Builds on the discrete-time survival wrapper above, which provides the summaries and the calibration study.

- [ ] AFT with right censoring: a Gibbs step that imputes each censored log-time from a normal truncated at its
      censoring time, in the same place classification samples its latent variables
      (`bartMachineClassification.SampleZs`), before the trees are updated. Then interval censoring if cheap.
- [ ] Out of scope here: Dirichlet-process errors (nftbart), horseshoe-prior leaves (ShrinkageTrees), deep or
      dynamic variants (uddbart).

#### Ordinal responses

- [ ] A cumulative-probit model reuses `SampleZs` with truncation between cutpoints instead of at zero, plus a
      Metropolis or Gibbs step for the cutpoints. Alam & Linero (2025, arXiv) give a complementary log-log framework
      that also covers survival and density regression; read it before choosing the link.

### Second forests (variance, treatment effect)

Both add a second forest with its own leaf updates; they share the per-row weighting of the leaf sums, so build the
machinery once.

#### Heteroskedastic BART (Pratola, Chipman, George & McCulloch 2020)

Model y = f(x) + s(x) e, where s(x)^2 is a product of trees with inverse-gamma leaves. This is the extension most
relevant to the calibration results: the forest_fires item (a skewed, mostly-zero response) and the over-covering
prediction intervals on sim-highdim are both problems with a single, constant sigma^2. stochtree has a variance
forest, so it can be compared directly. Bleich & Kapelner (2014) proposed a simpler version with a linear model for the
variance. Check whether any of that code survives in the Java engine before starting.

- [ ] Mean forest: replace the unweighted per-node response sums and counts with sums weighted by 1 / s(x_i)^2 in the
      leaf updates and likelihood ratios. Partitions stay hard, so the change is to the caches in
      `bartMachineTreeNode` and the arithmetic in `bartMachine_f_gibbs_internal` / `bartMachine_g_mh`.
- [ ] Variance forest: a second set of trees with conjugate inverse-gamma leaves on the squared residuals, updated by
      backfitting on a multiplicative scale. It replaces the single sigma^2 draw when the option is on.
- [ ] Prediction: prediction intervals use s(x)^2 for each row; add a function that returns the posterior of s(x).
- [ ] Off by default and bit-identical when off (same check as the linear-part item).
- [ ] Calibration study: the interval coverage of a heteroskedastic simulation, ctr23_forest_fires and sim-highdim,
      against stochtree's variance forest.
- [ ] Once this exists, quantile BART (asymmetric-Laplace errors as a scale mixture of normals) and DPMBART-style
      nonparametric errors only need per-row weights and means, so they become cheap. Decide then.

#### Bayesian causal forests

- [ ] Once the causal wrapper exists, offer y = mu(x, pi_hat) + b(x) z + e, with a separate, more strongly shrunk
      forest for the treatment effect (Hahn, Murray & Carvalho 2020; accelerated BCF, Krantsevich, He & Hahn 2023).
      The second forest's leaf updates weight each row by its treatment indicator. Varying-coefficient models (as in
      VCBART) need the same machinery, so if they are ever built, build them on it.

## 2.4.0: new models that change the core assumption

Each changes what a leaf holds or how a split routes rows, so each touches the leaf updates, the likelihood ratios,
the caches and prediction. They wait until the earlier releases are done and a study shows the gain.

### Log-linear multinomial and count regression (Murray 2021)

Only if both multiclass methods of 2.3.0 (sequential binary and multinomial probit) disappoint.

- [ ] Murray's (2021) log-linear multinomial logistic BART. It
      needs a log-gamma leaf prior with conjugate updates under data augmentation, which changes
      `calcLeafPosteriorMean` / `Var` and the grow/prune/change likelihood ratios. It still keeps per-leaf
      sufficient statistics, and the same machinery gives Poisson and negative-binomial count regression.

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

**Decided (December 2026): each language uses the route in the column "Recommended".** It rests on the documentation of the tools; no binding has been
built yet. Going to C++ directly means a small C++ file compiled for every platform; C means loading one prebuilt library.

| Language | Directly to C++? | Recommended |
|---|---|---|
| Python, R | Yes | C++ (pybind11, Rcpp); settled. `cpp_tests/test_pybind.cpp` is a start for Python |
| Ruby | Yes, with Rice | C++ |
| MATLAB | Yes, with C++ MEX | C++; its ways of loading a plain library cannot take the progress callback |
| JavaScript (Node and browser) | Yes, with node-addon-api and Emscripten | C++ |
| Java | Yes, with JNI | C, through Java's Foreign Function and Memory API (JDK 22 or later), not JNI |
| Rust | Partly | C, with bindgen: a `-sys` crate and a safe one over it |
| Julia | Yes, with CxxWrap | C, with `ccall` and a JLL package |
| PHP | Yes, as an extension | C, through its FFI (restricted on web servers by default) |
| C# | Windows only | C required (P/Invoke) |
| Go | No | C required (cgo) |

- [ ] One set of reference models (data, settings, seed, expected trees and predictions) that the tests of every binding reproduce, and models
      saved by one language used in another (`BartModel::serialize()`); let R read and write that format too.
- [ ] A way to stop a fit without a callback (a flag), for Node, browsers and PHP.
- [ ] **Python** first: NumPy, a scikit-learn estimator, wheels on PyPI. EDI's CMake setup is the starting point. Then the order of demand.
- [ ] **JavaScript**, for Node and the browser. Browsers: start with one thread, as WebAssembly threads need special HTTP headers.
- [ ] Things to look out for: in Go, the pointers inside a table must be pinned and the task kept on its thread until the error is read; in Java, callbacks must
      not throw; a forked process (servers in Ruby, PHP and Python) uses one thread.
- [ ] CI that builds and tests every binding on Linux, macOS and Windows, and releases each with its own version
      number, next to the version of the engine it contains.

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
