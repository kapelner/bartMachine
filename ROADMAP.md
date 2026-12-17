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
wrappers on the existing fits (2.3.0), additions to the sampler that keep its core assumption (2.4.0), second forests (2.5.0), and changes
that break the assumption (3.0.0). Last come a GPU backend (3.1.0) and other languages (4.0.0). (Until December 17, 2026 the numbers were others, which FINISHED.md and the
studies in `calibration/` still use: the wrappers were 2.2.0; the linear part, DART, AFT, ordinal responses and the sampling of hyperparameters 2.3.0; the warm
start, the proposals and the burn-in 2.4.0; categorical splits 3.0.0.) Class and file names below are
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
| 2.2.0 | Smarter hyperparameter search for bartMachineCV: random search, successive halving / Hyperband, Bayesian optimization | Yes, only how settings are chosen | 1-2 weeks | Low |
| 2.2.0 | Open questions of the calibration study: tuning of classification, coverage after the sigma^2 fix, self-masking missingness | Yes | Ongoing; read from the next calibration run | Low |
| 2.2.0 | Methods aimed at missingness not at random: decide whether any belongs in the package | Yes, a wrapper on the existing fits if any | Not estimated | Low |
| 2.2.0 | Sparse Dirichlet (DART) split prior (Linero 2018; as used by bartcs) | Yes, changes only how split variables are drawn | 2-3 weeks | Low-medium |
| 2.2.0 | Sample the hyperparameters (k, nu, q; DART's alpha) instead of tuning them with bartMachineCV | Yes; extra Gibbs / slice / HMC steps | 3-6 weeks | Medium |
| 2.2.0 | Warm start / grow-from-root (XBART; He & Hahn 2023) | Yes; a new tree proposal | 3-6 weeks | Medium |
| 2.2.0 | Better MH moves: rotate, perturb (Pratola 2016) | Yes | 2-4 weeks | Low-medium |
| 2.2.0 | Particle Gibbs tree proposals (Lakshminarayanan, Roy & Teh 2015), after the two items above | Yes; a new whole-tree proposal | 1-2 months | Medium-high |
| 2.2.0 | A data-based default for the burn-in | Yes | Not estimated; needs the calibration study rerun | Low-medium |
| 2.2.0 | Categorical splits on level subsets (flexBART; Deshpande 2025) | Partitions stay hard; the split rule changes | 1-2 months | Medium-high |
| 2.2.0 | Algorithm improvements from the audit in metadata/algorithms: faster tuning, summaries and sweeps, better mixing | Yes | Hours to weeks each; benchmark first | Low to medium |
| 2.3.0 | Causal-effect wrapper (as in bartCause) | Yes, pure R on existing predictions | 1-2 weeks | Low |
| 2.3.0 | Multiclass classification, sequential binary wrapper (Kindo et al. 2016) | Yes, pure R | Days | Low |
| 2.3.0 | Discrete-time survival wrapper (Sparapani et al. 2016) | Yes, pure R | 1-2 weeks | Low |
| 2.3.0 | Competing risks and recurrent events (Sparapani et al.) | Yes, person-time expansion in R | 1-2 weeks after discrete-time survival | Low |
| 2.3.0 | Zero-inflated / semicontinuous / hurdle wrapper (Linero et al. 2020) | Yes, pure R | 1-2 weeks | Low |
| 2.4.0 | Linear / mixed-effects part (as in stan4bart) | Yes, the trees are untouched | 1-2 weeks | Low |
| 2.4.0 | AFT survival with censored responses | Yes, adds a data-augmentation step | 3-6 weeks | Medium |
| 2.4.0 | Ordinal responses (cumulative probit; Alam & Linero 2025) | Yes; latent variable plus cutpoints | 2-4 weeks | Low-medium |
| 2.5.0 | Heteroskedastic BART (Pratola et al. 2020) | Yes; adds a second, multiplicative forest | 1-2 months | Medium |
| 2.5.0 | Bayesian causal forests (Hahn, Murray & Carvalho 2020) | Yes; a second forest whose leaves multiply the treatment | 1-2 months | Medium |
| 3.0.0 | Log-linear multinomial and count regression (Murray 2021), if the multiclass wrapper disappoints | Leaf family changes (log-linear) | 1-2 months | Medium |
| 3.0.0 | Soft splits (as in bartisan), research project behind an option | No, every row reaches every leaf | 2-4 months | High |
| 3.1.0 | GPU backend in CUDA, translated from the removed TornadoVM kernels (prediction first; training only if a feasibility test shows a gain at large n), with AdaptiveCpp tried for AMD and Intel GPUs | Yes for prediction; training may need a depth limit and binned predictors | 1-2 months for prediction; training not estimated | High |
| 4.0.0 | Bindings of the C++ core for other languages: Python, JavaScript, MATLAB, Julia, Java, Ruby, C#, Rust, Go and PHP | Yes, no engine change | Weeks for the C interface and Python, then days to weeks per language; upkeep of each | Medium |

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

### Smarter hyperparameter search for bartMachineCV

bartMachineCV searches a fixed grid. Gradient descent does not fit this problem: the CV error has no gradient (it
comes through an MCMC run), it is noisy (MCMC and fold randomness, against differences of a few percent between
settings), the number of trees and the (nu, q) pairs are discrete, and k, alpha and the number of trees trade off
against each other, so the surface has many local minima. Search methods that handle noisy, gradient-free, mixed
objectives do fit. Add them as a `search` argument (`"grid"`, the default, `"random"`, `"halving"`, `"bayesopt"`) with
a budget of fits, over ranges rather than value lists. Benchmark each against the recorded wide grids of the 2.0.0 grid
study, which give the error of every setting on every calibration dataset, so a search's held-out loss against the
best grid point and its number of fits can be computed without refitting.

- [ ] **Random search.** Draw settings at random from the ranges. A simple baseline that often beats a grid when
      only a few parameters matter (Bergstra & Bengio 2012).
- [ ] **Successive halving / Hyperband.** Start many settings with short chains (few burn-in and kept draws, perhaps
      fewer folds) and keep only the best fraction at each round, up to the full chain length (Jamieson & Talwalkar
      2016; Li et al. 2018). This suits MCMC, whose cost grows with the chain length. Check that short-chain rankings
      predict full-chain rankings (on r_pole and r_treemodel_high_p the ranking changed with burn-in in 1.4.5).
- [ ] **Bayesian optimization.** Fit a surrogate model (usually a Gaussian process) to the CV errors seen so far and
      pick the next setting by an acquisition rule such as expected improvement. It handles noise and mixed parameter
      types, and typically needs 20-50 fits where a grid needs hundreds. In R, ParBayesianOptimization or mlrMBO do
      this (as Suggests, not Imports).
- [ ] All three: choose by the same loss as the grid (and the interval-aware score, if the 2.0.0 study adopts one),
      keep the record of every setting tried in the returned object, and make the search reproducible from `seed`.

### Tuning of classification (bartMachineCV)

bartMachineCV beats every package on regression (median RMSE ratio 0.93-0.97 in the simulations, 0.98-0.99 on real
data, better in 9-12 of 14 real datasets), but not on classification.

- [ ] **Cross-validation does not help classification:** in the simulations bartMachineCV's Brier score is 0.4%
      worse than untuned bartMachine (better in 3 of 32 cells), and on real data it is level (3 of 6). The
      classification grid has 15 fits and no `nu`/`q` choice, and at n = 250 the 5 folds have 50 points each, so the
      choice is noisy. Most likely, it picks the setting by out-of-fold misclassification rate
      (`bart_package_builders.R`, the `misclassification_error` comparison), which ignores how good the probabilities
      are and ties often. Done in 1.4.5: `loss_function` now defaults to `"Brier"` (`"Log"` and
      `"misclassification"` are the alternatives). It did not close the gap: in the study of commit 882978d (with the
      Brier default) bartMachineCV's Brier score against untuned bartMachine has median ratio 1.001 and is better in
      6 of 32 simulation cells, and 1.000 (better in 0 of 6) on real data. Next: a larger grid (k, and the probit
      offset or leaf scale), repeated folds, or both. The grid `k_cvs = c(2, 3, 5)` only goes the wrong way for
      classification: on the 6 real datasets Brier rises with k (k = 5 is 1.6x worse, k = 1 is 0.80 of k = 2;
      calibration/investigate_classification/). The offset does not help. Done in 1.4.5: the classification default
      is now `k_cvs = c(0.5, 1, 2)` (regression keeps c(2, 3, 5)). Check (`investigate_classification/kgrid_check.R`,
      3 held-out folds, 50 trees): held-out Brier ratio new/old 0.84 on c_ionosphere, 0.95 on c_letter_M_vs_rest,
      1.01 on c_letter_A_vs_rest, 1.00 on c_breastcancer (k = 2 chosen both times); better in 7 of 12 folds, worse in
      2, equal in 3 (median 0.97). The old grid chose k = 2 in all 12 folds, the new one 0.5 in 6. Next: read the next calibration
      run, where bartMachineCV against untuned bartMachine should now be below 1 on the real datasets.

The k = 5 coverage trade-off and `alpha = 0.3` in the CV grid are decided for 1.4.5 (defaults kept; see FINISHED.md
and the 2.0.0 "Empirical study of the bartMachineCV grids").

### Coverage after the sigma^2 fix

Every well-specified simulation passes the coverage gate; prediction intervals cover 0.943-0.957 except sim-highdim.

- [ ] **Rerun the calibration study after the sigma^2 fix** (see FINISHED.md, 1.4.5 Calibration): prediction intervals
      are 4-6% narrower now, so check that the gated coverage still holds (0.943-0.958 outside sim-highdim in the
      study of commit 882978d; sim-linear 0.943 and sim-step n = 250 0.944 are closest to the bound).

### Missing data: self-masking

On bench-missing every method is fit on mean-imputed data; bartMachine's own handling (`use_missing_data = TRUE`) is
measured separately. In the study of commit 882978d it was 7.0% more accurate than imputation on r_boston_MCAR (0.930)
and 4.7% on r_boston_MAR (0.953), with prediction-interval coverage 0.93-0.95. A local run of the extended
bench-missing (2026-12-16, working tree after cfc6d7c, all 10 folds, the study's settings; see FINISHED.md) found the
handling helps most where missingness carries information about y: 7.5% on r_boston_MNAR_y (0.925), 3.7% MCAR, 1.7%
MAR. Elsewhere it is level with mean imputation: 1-1.3% better on self-masking MNAR (r_boston, r_concretedata), 0.6%
worse on r_ozone_MNAR_self, and level on the real-missing datasets (r_airquality 0.991, r_pbc 1.006, r_imports85
1.034 ± 0.027, c_pima_tr2 Brier 0.981). Coverage 0.919-0.950, except r_airquality at 0.907 (n = 153; the imputed fit
covers 0.921 there).

- [ ] **Self-masking MNAR gains little over mean imputation**, where the native handling was expected to help most.
      A likely reason: trees on mean-imputed data can split off the imputed value itself, which acts as a missingness
      indicator. Test `use_missing_data_dummies_as_covars = TRUE` (the setting of the missing-data paper's MNAR
      simulations, not measured by the study) and a higher missing share, and confirm the numbers on the next CI
      calibration run.
    - Investigated on 2026-12-17 (`calibration/investigate_mnar_self/`). Setup: bench-missing's datasets, folds and
      settings; 10 folds x 3 missingness patterns, so 30 fold ratios against mean imputation per cell. Rep 0
      reproduces the study's 0.987 / 0.990 / 1.006.
        - The dummies setting doesn't help: `use_missing_data` alone 0.977 / 0.992 / 1.003 (r_boston /
          r_concretedata / r_ozone MNAR_self), with dummies 0.974 / 1.003 / 1.004.
        - A higher share doesn't help either: at 42-43% missing instead of 27%, 0.992 / 0.992 / 0.999.
        - The indicator hypothesis is supported:
            - Adding indicator columns by hand to mean-imputed data changes nothing (within 0.7%).
            - A hot-deck imputation, which can't be split off as one value, is 18% and 55% worse on r_boston and
              r_concretedata (7.5% under MCAR). Adding the indicators to it recovers most of that loss (1.016 / 1.060).
            - So mean imputation already gives the trees the missingness signal, and parity is expected.
        - Prediction-interval coverage is 0.92-0.95 for every method.
        - Recommendation: no model or default change, and no advice to use dummies for suspected MNAR. An optional
          sentence in `?bartMachine`'s `use_missing_data` entry, with proposed text in the README.
        - This answers the item except confirming the numbers on the next CI calibration run, which reports the
          same datasets and seeds.
        - Done in 1.4.5: `?bartMachine` (`use_missing_data`) says the native handling helps most when missingness
          carries information about y, and that under self-masking mean imputation does nearly as well (within about 2%),
          while imputations that fill in varying values (missForest) lose the signal and the native handling is better.
        - The calibration study now also measures the dummies setting on every bench-missing dataset, as a second
          variant next to `use_missing_data = TRUE` alone (`rel_rmse_missing_handling_dummies`,
          `cov_pi_y_missing_handling_dummies`, and the Brier / log-loss pair for classification; `run_study.R`,
          reported by `analyze_study.R`). Expected to help where missingness is informative (MNAR); the 1.4.5 local
          run found 0.936 vs 0.944 on r_boston MNAR_y and mixed results under self-masking. Read it in the next CI run.
        - Consistent with Kapelner and Bleich (2015): their NMAR comparisons (`missing_data_paper/sec_4_nmar.R`,
          `sec_5_nmar.R`) were against complete-case BART and missForest imputation, not mean imputation, and both
          lose the missingness signal (the hot-deck run here shows the same: 18-55% worse than mean imputation).

### Missing not at random (MNAR): what is and is not covered

From the 1.4.5 missing-data work (FINISHED.md and `calibration/investigate_mnar_self/`):

- Missingness that depends on y (r_boston MNAR_y) needs no investigation: the native handling
  (`use_missing_data = TRUE`) is clearly better than mean imputation there, 7.5% in the calibration study run and
  5.6% in the 1.4.5 investigation.
- Self-masking MNAR (missingness that depends on the value itself) is level with mean imputation, because the trees
  can split off the imputed mean, which acts as a missingness indicator; imputations that fill in varying values
  (missForest, hot-deck) lose that signal, and there the native handling is better (Kapelner and Bleich 2015;
  hot-deck was 18-55% worse in 1.4.5).
- [ ] Not yet considered: methods aimed at MNAR itself, such as selection models, pattern-mixture models or a
      sensitivity analysis (predictions and intervals under assumed departures from MAR). Nothing in the 1.4.5
      findings called for one; decide whether any belongs in the package (as a wrapper on the existing fits, like the
      items of 2.3.0) before planning work.



### Variable selection by permutation

Since 2.1.0 the Local and Global Max cutoffs of `var_selection_by_permute()` count the observed proportion among the null ones, which bounds
their error rates by `alpha`. The Global SE rule is not bounded: its means and standard deviations come from the permuted models alone, so these look
less extreme than the observed one. With simulated exchangeable proportions, no useful variable and `alpha = 0.05` it selects something in about
8% of the cases for 20 variables and 12% for 100 (100 permutations), and in about 26% with 19 permutations.

- [ ] **Test a fix of the Global SE rule: standardize each permuted model by the others** (leave-one-out means and standard deviations). It
      brought the rate to about 5% in the same simulations. Decide by:
    - [ ] The rate of selecting anything with 20, 100 and 500 useless variables and 19, 100 and 500 permutations, with and without
          dependence between the proportions (they sum to 1).
    - [ ] Variables that are split on in only one or a few permuted models: their leave-one-out standard deviation is 0 or tiny, so one
          permuted model can look infinitely extreme and leave nothing selectable. Try a floor for the standard deviation, or
          leaving such variables out of the constant.
    - [ ] Real fits: the null rates of `calibration/inference/null_rates.R`, and the power against Local and Global Max on the simulations
          of Bleich et al. (2014), as the averaging over `num_replicates` already makes the rule strict (at most 2.5% before 2.1.0).
    - [ ] Adopt it only if the null rate is at most `alpha` without a clear loss of power. It changes selections, so it needs a NEWS entry,
          the help page and the vignette. Otherwise keep the rule and its documented limit.

### Algorithm Improvements

From the first run of the algorithm audit (2026-12-17). The sources, trade-offs and suggested tests of each item are in
[metadata/algorithms/REPORT.md](metadata/algorithms/REPORT.md) under the id in backticks. The gains are the sources' claims or
counts of operations, **not measurements of bartMachine**: measure first what share of the time the step takes, and keep a change
only by the keep rule (FINISHED.md). What changes seeded results beyond the last bits is an option or goes into NEWS.md. Bold:
start with these.

**Correctness**

- [ ] **The same bits on every platform.** The random-number and classification code calls the system's `log`, `exp`, `pow` and
      `erfc`, which differ between C libraries and processors. Pin normal and gamma draws in `cpp_tests/test_rng.cpp` on all CI
      platforms; if they differ, bundle one `log` and `exp` or soften the promise in AGENTS.md.
      (`special-functions#local-20261217.3`, `random-numbers#local-20261217.3`)

**Tuning, selection and tests**

- [ ] **Fit each (k, number of trees, alpha, fold) once in bartMachineCV** and get the other (nu, q) pairs by reweighting the kept
      draws, as nu and q enter only through sigma^2's prior: 90 fits become 30 on the default regression grid. Check the effective
      sample size of the weights and how often the choice changes on `calibration/cv_grid_study`.
      (`hyperparameter-tuning#local-20261217.1`)
- [ ] **Shorter chains for the fits that only compare settings**, the final model at full length (about 2.8x fewer sweeps with 200
      kept draws instead of 1000). Simpler than successive halving, so try it first. (`hyperparameter-tuning#local-20261217.3`)
- [ ] Drop a grid point between folds when its error already exceeds a finished point's total (the choice stays the same); then
      the heuristic rule, as part of successive halving. (`hyperparameter-tuning#local-20261217.2`)
- [ ] Start the builds with the most trees first in `cross_validate()` and `rmse_by_num_trees()`, so that no core waits for a late
      200-tree fit. Same results. (`parallel-scheduling#local-20261217.2`)
- [ ] Optional early stopping of `cov_importance_test()` and `linearity_test()` once the decision at alpha cannot change.
      (`permutation-selection#local-20261217.1`)
- [ ] With DART (below): compare selection by about 10 DART fits (the VC-measure of Ye & Li 2025) with
      `var_selection_by_permute()`, which needs 110 fits. (`permutation-selection#local-20261217.3`)
- [ ] **Factor the predictors once for the variance estimate** and apply the factor to every permuted response, instead of a new
      QR decomposition for each; it matters when p is large. In the same change, compute each reflector's squared norm once (now
      again for every column). (`least-squares-variance#local-20261217.1`, `permutation-selection#local-20261217.2`,
      `least-squares-variance#local-20261217.3`)
- [ ] After that, if a profile at n = 100,000 and p = 100-500 shows the QR: append only the permuted columns, work in blocks of
      columns, and combine the folds' R factors. (`least-squares-variance#local-20261217.4`,
      `least-squares-variance#local-20261217.2`, `least-squares-variance#local-20261217.5`)

**The sampler, same posterior**

- [ ] **A node's sum as the sum of its daughters'** in `ln_likelihood_ratio_grow`: one pass over the node's records less per grow
      and prune step. A few lines; changes the last bits. (`node-statistics#local-20261217.2`)
- [ ] **Every leaf's sum in the pass that computes the residuals**, with 4 running totals per leaf. dbarts reports 1.4-1.5x at n
      of 1e5 and 1e6 on x86, less on ARM and a loss in one case, so time small n as well. In the same change, try one residual
      array that is updated in place. Both change the last bits: release them together. (`node-statistics#local-20261217.1`,
      `node-statistics#local-20261217.4`)
- [ ] **No tabulation of split values for predictors without ties**: the number of values is the node's n. First the variant with
      the same draws (only the largest code is needed), then the O(1) draw. (`split-candidates#local-20261217.1`)
- [ ] Stop the scan for split values when all values of the predictor have been seen (indicator columns, integers), and use the
      16-bit codes in `grid_range`. Same draws. (`split-candidates#local-20261217.2`, `split-candidates#local-20261217.5`)
- [ ] Decide whether a leaf can be grown at the first predictor that can split it, without the whole list; then draw the split
      predictor by rejection. Time it at p = 100 and 1000 with ties everywhere. (`split-candidates#local-20261217.3`)
- [ ] Derive the rank codes of folds, permuted columns and subsets from those of the full data instead of sorting again.
      (`split-candidates#local-20261217.6`)
- [ ] Latent responses of classification: half-normal proposals for small truncation points and Boost's ziggurat exponential for
      the others, instead of a `log`, an `exp` and a square root per proposal. Changes the draws.
      (`truncated-normal#local-20261217.1`, `truncated-normal#local-20261217.2`)
- [ ] A separate pass over contiguous data for proposals at the root, if they are a large share of the partitioned records.
      (`node-statistics#local-20261217.3`)
- [ ] Measure how long threads wait at the end of each 100 ms slice in `run_jobs()`; let them run on while only the calling thread
      looks for interrupts if that is more than a few percent. (`parallel-scheduling#local-20261217.1`)
- [ ] Chopin's (2011) table method for the truncated normals of classification, made for a truncation point that changes with every
      draw (up to 2x faster than the present kind of sampler in the author's timings). Time it against the half-normal and
      ziggurat exponential proposals above and keep the fastest. Changes the draws. (`truncated-normal#local-20261217.3`)
- [ ] Single-precision residuals, summed in double precision, as an option that is off by default: it changes results beyond the
      last bits. dbarts reports 1.1-1.3x at n = 1e6. After the leaf sums and the residual array above, which rewrite the same
      kernel; check it with `calibration/stationarity/exact_check.R`. (`node-statistics#local-20261217.5`)

**The sampler, better mixing (options, judged by effective draws per second)**

- [ ] **Choose the split value in proportion to its integrated likelihood**: one pass scores all cuts of the predictor, and the
      step stays an exact Metropolis-Hastings step. The ratio is the agent's derivation, so check it with
      `calibration/stationarity/exact_check.R`. Before particle Gibbs; it shares the scoring of cuts with the warm start.
      (`tree-ensemble-mcmc#local-20261217.1`)
- [ ] **Interweaving for the sampled leaf variance** (Yu & Meng 2011): redraw the scale with the standardized leaf values fixed.
      First thing to try for the poor mixing noted under "Sampling the hyperparameters". (`tree-ensemble-mcmc#local-20261217.2`)
- [ ] Warm start: a different grow-from-root forest for every chain, and cuts scored with histograms.
      (`tree-ensemble-mcmc#local-20261217.3`)
- [ ] Annealed burn-in (the likelihood's weight rises to 1 during burn-in) as an arm of the "Data-based burn-in" study.
      (`tree-ensemble-mcmc#local-20261217.4`)
- [ ] Classification with a rare class: measure R-hat and ESS at 1% and 0.1% positives; only if they are poor, add shift and scale
      moves for the latent responses. (`tree-ensemble-mcmc#local-20261217.5`)

**Prediction and summaries**

- [ ] **Partial dependence in one pass over the rows per tree** instead of one per plotted value (up to about 11x by operation
      count). Same numbers up to rounding. (`partial-dependence#local-20261217.1`)
- [ ] **Prediction intervals from the mixture's quantiles** (Newton's method with bisection on the average of the normal
      distribution functions) instead of 1000 simulated responses per row: no simulation error and no seed. Decide what happens to
      `num_draws_per_row`, and compare the time. (`posterior-intervals#local-20261217.1`)
- [ ] If the simulation stays: compute each draw's standard deviation once instead of a square root per simulated value. Same
      results. (`random-numbers#local-20261217.1`)
- [ ] **Use again what did not change between draws.** A tree whose proposal was rejected has the same splits in the next draw:
      keep the records' leaves in `ForestEvaluator`, and process runs of equal trees once in `projection_weights()`.
      (`forest-prediction#local-20261217.1`, `forest-summaries#local-20261217.1`)
- [ ] **Vectorized normal distribution function** for classification predictions, with the same bits from every kernel. First its
      share of `predict()`. (`special-functions#local-20261217.1`)
- [ ] Run `projection_weights()` on all cores, each thread with its own columns. (`forest-summaries#local-20261217.2`)
- [ ] The two quantiles of `credible_intervals()` from one selection, without the scan of the upper 97.5% for the lower one. Same
      results. (`posterior-intervals#local-20261217.2`)
- [ ] Branch-free search for the ranks in `ForestEvaluator::encode`, if it takes more than about 10% of the time.
      (`forest-prediction#local-20261217.2`)
- [ ] Only if a profile of `bart_machine_convergence_diagnostics()` shows them: normal scores computed once per number of draws
      (and one Halley step instead of three), one sort per quantity instead of three, and an FFT when many lags are needed.
      (`special-functions#local-20261217.2`, `mcmc-diagnostics#local-20261217.2`, `mcmc-diagnostics#local-20261217.3`,
      `mcmc-diagnostics#local-20261217.1`)
- [ ] Vectorized random numbers for prediction intervals: a fixed number of interleaved xoshiro256++ streams filled in blocks, the
      same on every processor. Only useful if the simulation stays, so after the mixture's quantiles are decided. Changes the
      draws. (`random-numbers#local-20261217.2`)
- [ ] Merge equal trees for posterior means; smaller marks or bitmaps for counting split values.
      (`forest-prediction#local-20261217.3`, `split-candidates#local-20261217.4`)
- [ ] Vectorized quantile selection for `credible_intervals()` (x86-simd-sort or Highway) instead of `std::nth_element`, if it is
      still a large share of the time after both quantiles come from one selection. (`posterior-intervals#local-20261217.3`)


### Sampling the hyperparameters

Today k (the leaf prior scale), nu and q (the sigma^2 prior) are fixed, and bartMachineCV picks them by cross-validation
over a grid, which refits the model many times. Putting hyperpriors on them and sampling them inside the MCMC would
give one fit that averages over them.

- [ ] k: put a prior on the leaf variance sigma_mu^2; given the leaf values it has a conditionally conjugate
      (inverse-gamma) update, so this is one Gibbs step per sweep. The grow/prune ratios already take sigma_mu^2 as
      an input, so they need no other change.
- [ ] **Classification first: sample the leaf variance every Gibbs iteration.** The 1.4.5 classification investigation
      (`calibration/investigate_classification/`) found this is why stochtree beats bartMachine on classification:
      stochtree samples the leaf variance (InvGamma(3, 1/m) prior), bartMachine fixes it at k = 2. Sampling it with
      stochtree's prior gave a median Brier ratio of 0.80 on the 6 real classification datasets (c_ionosphere 0.86,
      the letter tasks 0.70-0.83), beating stochtree on 5 of 6 instead of 1 of 6, at about 0.5% Brier cost in the
      smooth simulations. The draws correspond to k of about 1.2. A prototype of about 20 lines (`SampleLeafVariance`,
      the update InvGamma(a + L/2, b + sum mu^2 / 2) over all L leaves, behind an off-by-default debug switch) is in
      `calibration/investigate_classification/prototype.patch`. It changes the model's prior, hence an option. Before making it a
      default:
    - [ ] Choose the prior scale: b = 1/m (stochtree's) or 4.5/m (median Brier ratio 0.745 on the real datasets, not
          yet run in the simulations).
    - [ ] Check how well its draws mix: sigma_mu^2 m wanders between about 3 and 13 within a chain; report R-hat and
          ESS with `bart_machine_convergence_diagnostics()`.
    - [ ] Check credible-interval coverage and calibration of the probabilities.
    - [ ] Run it on the broader benchmarks: PMLB and all 32 simulation cells of the calibration study.
    - [ ] Check serialization and `bart_machine_export()` (the sampled leaf variance is part of the model state).
- [ ] **Regression too: sample the leaf variance.** The 1.4.5 smooth-signal investigation
      (`calibration/investigate_smooth_signals/`) found the same cause for stochtree's RMSE advantage on smooth
      signals. A regression prototype (`prototype_leafvar.patch`, stochtree's prior InvGamma(3, 0.5 var(y_trans) / m))
      matches stochtree in every smooth simulation (sim-linear 1.305 -> 0.996 of stochtree at n = 1000), is 5% better
      than k = 2 over 12 simulation cells (11 better) and neutral on 8 real datasets (median 1.002, worst 1.04). The
      draws correspond to k of 2.3-3.9 on smooth signals, 1.8-2.5 on sim-step, 1.2-3.6 on real data. Before making it
      a default:
    - [ ] Improve its mixing: R-hat of the draws 1.2-1.5 in the simulations and 1.4-2.0 on real data, bulk ESS 6-24 of
          1000 (4 chains), and a 2000 burn-in does not fix it; f's R-hat is unaffected. Try several draws per sweep or
          a joint update with the leaf values.
    - [ ] The prior: stochtree's b did a little better than a prior centred on k = 2 (median 0.948 vs 0.959 of k = 2).
    - [ ] Interval coverage and the SBC with it on; whether bartMachineCV should then stop tuning k.
- [ ] nu and lambda (the latter set from q): no conjugate update, so sample them on the log scale with a slice
      sampler or an HMC/NUTS step. These are the only places in the model where HMC fits, since the tree
      structure is discrete and the other continuous blocks already have exact Gibbs draws.
- [ ] DART's alpha: comes with the DART item above, which samples it with its usual hyperprior; use the same step machinery.
- [ ] Compare with bartMachineCV on the calibration datasets: accuracy, interval coverage and total time. Off by
      default; with it off the results must be unchanged.

### Warm start, rotate/perturb and particle Gibbs proposals

The theory now says the standard grow/prune sampler mixes slowly. Ronen et al. (2022) prove a mixing time that grows
exponentially in n for a simplified single-tree version. Tan et al. (2024) show that the hitting
time of the optimal tree structures grows with n, so the approximation gets worse for a fixed number of draws at
larger n, and they recommend more chains. In the calibration study, stochtree beats bartMachine on the letter tasks
and sim-linear, but the warm start is not why: the study ran stochtree with its warm start off, stochtree's own 5
grow-from-root sweeps change its RMSE by under 3% (`calibration/investigate_smooth_signals/`), and both gaps come from
stochtree sampling the leaf variance ("Sampling the hyperparameters" above). So the case for a warm start rests on mixing alone.

- [ ] Warm start: run a few grow-from-root sweeps (He, Yalov & Hahn 2019; He & Hahn 2023) to initialise the trees, then
      run the usual MCMC. Grow-from-root scores every candidate cutpoint of a node through the marginal likelihood
      and samples one; the per-node sums that bartMachine already caches make that cheap. Prototype it on
      regression and compare with stochtree's warm start on the datasets in the 1.4.5 accuracy investigation.
- [ ] Rotate and perturb proposals (Pratola 2016): perturb re-draws a split rule given the rest of the tree, and
      rotate swaps a node with its child. Check against the existing change step, using the sim-highdim and
      r_treemodel_high_p gaps, where split proposals with large p are already suspected.
      First result (calibration/investigate_high_p/): on r_treemodel_high_p, a change on any internal node (a
      simple perturb that re-draws the rule uniformly and re-partitions the subtree) closes the 6.6% gap to dbarts
      (7-8% with P(change) 0.6-0.8). dbarts' swap, the nearest thing to rotate, is worth only 1.4% there. Start
      from `change_any_node.patch`: check it against the exact posterior (`calibration/sbc_leafcount/db_check.R`
      with deeper trees), then run the study.
- [ ] Particle Gibbs tree proposals (Lakshminarayanan, Roy & Teh 2015): instead of local grow/prune/change edits,
      propose each whole tree with conditional sequential Monte Carlo, keeping the current tree as the reference
      particle. It mixes much better per iteration but costs a particle system per tree per sweep, so it is judged on
      effective samples per second, not per iteration. Start it only after the warm start and rotate/perturb results,
      and only if the mixing gaps they leave are large enough to justify the cost.

### Data-based burn-in

- [ ] **A data-based default for `num_burn_in`** (moved from 1.4.5, where the burn-in length was documented): investigate whether the
      burn-in can be chosen from X and y before fitting, e.g. from n, p, the number of distinct values per
      predictor, an estimate of sparsity (how few predictors matter) or of smoothness, instead of a fixed 250. Use
      the calibration datasets where 2000 burn-in iterations help (r_pole, r_treemodel_high_p), hurt (the smooth
      simulations at n = 1000) and make no difference (larger CTR23 datasets) to see which features separate them;
      R-hat does not (FINISHED.md, 1.4.5 "Length of the burn-in"). Alternatives: an adaptive burn-in that stops when a held-out or
      in-sample criterion stops improving. Any new default changes seeded results, so it needs the calibration
      study rerun before it replaces 250.
      The dispersed-starts study (`calibration/investigate_dispersed_starts/`) adds evidence: from 250 to 2000
      burn-in RMSE fell on r_pole (7.70 -> 6.13), r_treemodel_high_p (6.08 -> 4.26) and sim-highdim (1.33 -> 1.02)
      and rose on sim-friedman n = 1000 (0.597 -> 0.641), with either start; sigma^2 was still about 3x its final
      level at sweep 250 on r_pole and r_treemodel_high_p.

### Categorical splits on subsets of levels (flexBART-style)

- [ ] bartMachine dummifies factors, so a split isolates one level. flexBART (Deshpande 2025) splits on random
      subsets of levels, which is meant to help with high-cardinality factors (check the paper's results). That
      means a second split-rule type (set membership) in node routing, `SplitValueRanks` and missing-data routing. Decide after checking how bartMachine compares with flexBART on the factor-heavy calibration
      datasets.

### Sparse Dirichlet (DART) split prior

Split variables are currently drawn uniformly, or from a fixed user-given `cov_prior_vec`. Linero's (2018) DART prior
learns the split probabilities from the data (a Dirichlet prior updated from how often each variable is used), which
improves accuracy and variable selection when only a few of many predictors matter. bartcs builds its confounder
selection on a shared prior of this kind, and BART and flexBART offer it as `sparse = TRUE`.

- [ ] Add a Gibbs step after each iteration that draws the split probabilities from their Dirichlet posterior using
      the per-variable split counts the sampler already tracks, and use them where `cov_prior_vec` is used now
      (`bartMachine_i_prior_cov_spec`).
- [ ] Prior concentration with its usual hyperprior; an option such as `sparse = FALSE` (default, so current
      results are unchanged and bit-identical when off).
- [ ] Report the posterior split probabilities in `investigate_var_importance()` and the variable-selection
      functions.
- [ ] Note from the calibration study: flexBART's DART prior had not settled after 250 burn-in at p = 300, so
      document a longer default burn-in when `sparse = TRUE`, and test it in `sim-highdim`.
- [ ] Check whether DART, or a longer burn-in alone, fixes sim-highdim's over-covering prediction intervals (0.979 at
      n = 250 and 0.971 at n = 1000 in the study of commit 882978d, as for every package; see FINISHED.md, 1.4.5
      Calibration).      

## 2.3.0: new models as wrappers on the existing fits

New response types and questions answered by wrapping the existing regression and classification fits, with no engine change. Following
2.1.0, the R side of each wrapper stays thin: data expansion and summaries that loop over many rows or draws go into
C++, and R keeps the interface and the plots.

### Causal-effect wrapper (bartCause-style)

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

### Multiclass classification: sequential binary wrapper

This is the largest gap in response types. BART (`mbart`, `mbart2`), dbarts and stochtree fit multiclass models;
bartMachine stops with an error.

- [ ] First, a pure-R wrapper with no engine change. Sequential conditional binary fits, as in BART's `mbart`:
      P(y = k | y >= k) for k = 1..K-1, fit with the existing probit classification. Combine the posterior draws
      into class probabilities that sum to one. Each draw of the combined probabilities is a valid posterior draw,
      unlike one-vs-rest, whose probabilities need renormalising.
- [ ] Accept factors with more than two levels in `build_bart_machine`, and return class-probability matrices from
      `predict` and `bart_machine_get_posterior`; check what `cov_importance_test`, `investigate_var_importance` and
      `plot_y_vs_yhat` should do with K classes.
- [ ] Calibration study: add the four letter-recognition tasks as one 26-class task (multiclass Brier score and log
      loss), compared with BART's `mbart`, stochtree and ranger.

### Discrete-time survival

The BART package covers survival in two ways: an accelerated-failure-time (AFT) model with censored log-times, and a
discrete-time model that expands each subject into person-time records fit by probit BART (Sparapani et al. 2016).
nftbart adds nonparametric (Dirichlet-process) errors; ShrinkageTrees and uddbart are more specialised.

- [ ] Discrete-time survival first, as a pure-R wrapper: expand to person-time records, fit classification, and
      return survival curves and hazard ratios from the posterior draws. No engine change.
- [ ] Survival summaries: posterior survival curves, median survival time, restricted mean survival time.
- [ ] Calibration study: simulated censored data with known survival curves, compared with the BART package.

### Competing risks and recurrent events

- [ ] Once discrete-time survival exists, competing risks and recurrent events (Sparapani and coauthors, implemented
      in the BART package) are further person-time expansions in R.

### Zero-inflated, semicontinuous and hurdle responses

- [ ] A two-part R wrapper (classification for y = 0, regression on log y for y > 0) with combined posterior
      predictive draws, as in Linero, Sinha & Lipsitz (2020) and HOBZ-BART (Solano et al. 2025). Try it on
      ctr23_forest_fires.

## 2.4.0: new models by additions to the sampler

Each adds one Gibbs step; the trees, their caches and prediction are unchanged.

### Linear and mixed-effects part (stan4bart-style)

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

### AFT survival with censored responses

Builds on the discrete-time survival wrapper in 2.3.0, which provides the summaries and the calibration study.

- [ ] AFT with right censoring: a Gibbs step that imputes each censored log-time from a normal truncated at its
      censoring time, in the same place classification samples its latent variables
      (`bartMachineClassification.SampleZs`), before the trees are updated. Then interval censoring if cheap.
- [ ] Out of scope here: Dirichlet-process errors (nftbart), horseshoe-prior leaves (ShrinkageTrees), deep or
      dynamic variants (uddbart).

### Ordinal responses

- [ ] A cumulative-probit model reuses `SampleZs` with truncation between cutpoints instead of at zero, plus a
      Metropolis or Gibbs step for the cutpoints. Alam & Linero (2025, arXiv) give a complementary log-log framework
      that also covers survival and density regression; read it before choosing the link.

## 2.5.0: second forests (variance, treatment effect)

Both add a second forest with its own leaf updates; they share the per-row weighting of the leaf sums, so build the
machinery once.

### Heteroskedastic BART (Pratola, Chipman, George & McCulloch 2020)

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

### Bayesian causal forests

- [ ] Once the causal wrapper exists, offer y = mu(x, pi_hat) + b(x) z + e, with a separate, more strongly shrunk
      forest for the treatment effect (Hahn, Murray & Carvalho 2020; accelerated BCF, Krantsevich, He & Hahn 2023).
      The second forest's leaf updates weight each row by its treatment indicator. Varying-coefficient models (as in
      VCBART) need the same machinery, so if they are ever built, build them on it.

## 3.0.0: new models that change the core assumption

Each changes what a leaf holds or how a split routes rows, so each touches the leaf updates, the likelihood ratios,
the caches and prediction. They wait until the earlier releases are done and a study shows the gain.

### Log-linear multinomial and count regression (Murray 2021)

Only if the multiclass wrapper in 2.3.0 disappoints.

- [ ] Murray's (2021) log-linear multinomial logistic BART. It
      needs a log-gamma leaf prior with conjugate updates under data augmentation, which changes
      `calcLeafPosteriorMean` / `Var` and the grow/prune/change likelihood ratios. It still keeps per-leaf
      sufficient statistics, and the same machinery gives Poisson and negative-binomial count regression. Murray
      reports that Kindo et al.'s multinomial probit sampler was unstable. Xu et al. (2025)
      propose augmentation samplers that address this, so read them before ruling the probit route out.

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

## 3.1.0: GPU backend (CUDA, portable to AMD and Intel)

The GPU support is removed in the port (2.0.0). After 3.0.0, bring it back as CUDA: take the TornadoVM kernels from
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

### Training on the GPU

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

## 4.0.0: bindings for the major languages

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
- [ ] CI that builds and tests every binding on Linux, macOS and Windows, and releases them with one version number.

## Not planned

### Models

- **Smooth leaf functions (ridgeBART-style):** each leaf's constant becomes a small Bayesian linear regression on
  ridge functions. That means rewriting the leaf updates, every likelihood ratio (per-node matrix sufficient
  statistics and determinants), fitted-value storage and prediction. ridgeBART was the least accurate
  competitor in the calibration runs, so the payoff isn't demonstrated. Revisit only if soft splits prove too costly.
- **Voronoi tessellations (AddiVortes-style):** a different weak learner (tessellation centres, birth/death moves,
  nearest-centre assignment). Only the backfitting loop, the sigma^2 draw and the R front end would carry over, and
  the tree-specific features would not. Users who want it can use the AddiVortes package.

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
  (Nguyen, Yee & Deshpande 2025). These are the same trade-off as "smooth leaf functions" above and "soft splits" (3.0.0).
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
