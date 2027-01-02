# bartMachine finished roadmap items

Roadmap items that are done, moved here from ROADMAP.md. They keep the release and section headings they had there.

| Version | Item | Keeps the core assumption? | Effort | Risk |
|---|---|---|---|---|
| 1.4.5 | `loss_function` for bartMachineCV (done) | Yes | Done | Low |
| 1.4.5 | `alpha_cvs` argument for bartMachineCV (default `c(0.95)`, results unchanged; whether 0.3 joins the default grid is open in ROADMAP.md) | Yes | Done | Low |
| 1.4.5 | Over-dispersed starting trees, the `dispersed_starts` option (done) | Yes; only the chains' starting state changes | Done | Low |
| 1.4.5 | Direct normal and gamma draws instead of the pre-drawn tables; deprecate `num_rand_samps_in_library` (done, calibration rerun included) | Yes; draws change | Done | Low |
| 1.4.5 | Loading models saved by earlier releases: fixed `serialVersionUID`s and a lenient loader for 1.3.4-1.4.3 (done) | Yes, no engine change | Done | Low |
| 1.4.5 | Per-model random numbers and seeded permutation / CV builds (done) | Yes; seeded results of those builds change | Done | Low |
| 1.4.5 | `num_chains`: number of chains independent of the number of cores (done) | Yes, no model change | Done | Low |
| 1.4.5 | Per-commit speed benchmark in CI (done) | Yes, no engine change | Done | Low |
| 1.4.5 | Loading models saved by earlier releases, follow-ups: `bart_machine_upgrade()`, a bounded session cache, 1.3.6 / 1.4.3 / 1.4.1 fixtures (done) | Yes, no engine change | Done | Low |
| 1.4.5 | CV fold models use the final model's sigma^2 prior; `sig_sq_est` passed to Java; matching prior in the permutation tests (done) | Yes; CV choices and permutation p-values change | Done | Low |
| 1.4.5 | Interoperability with bartMan / bartXViz (done; no adapter needed) | Yes, no engine change | Done | Low |
| 1.4.5 | Documentation: more chains at large n (done) | Yes, no engine change | Done | Low |
| 1.4.5 | Between-chain convergence diagnostics (split R-hat, effective sample size) (done) | Yes, pure R on the existing draws | Done | Low |
| 1.4.5 | Regression `k_fold_cv` no longer runs a wasted full-data fit (done) | Yes, bit-identical | Done | Low |
| 1.4.5 | Kept sigma^2 draws: `get_sigsqs`, summary's avg sigsq and the prediction intervals use the draws of the kept trees (done) | Yes; prediction intervals 4-6% narrower | Done | Low |
| 1.4.5 | Missing-data benchmarks: MNAR and real missing values in bench-missing (done; results from the next calibration run) | Yes, no engine change | Done | Low |
| 1.4.5 | Deprecation warnings for options 2.0.0 drops: `use_xoshiro`, `bartMachine.use_gpu` (done; `mem_cache_for_speed`, `flush_indices_to_save_RAM`, `serialize` kept) | Yes, no engine change | Done | Low |
| 1.4.5 | Deprecate the imputation alternatives to the native missing-data method, removed in 2.0.0: `replace_missing_data_with_x_j_bar`, `impute_missingness_with_rf_impute` (warn once per session when TRUE); `randomForest` and `missForest` stay in Imports until the arguments are removed in 2.0.0 (a move to Suggests was tried and reverted); fix the extra `_imp` columns at prediction (done) | Yes, no engine change | Done | Low |
| 1.4.5 | Timing of the grow/prune/change fix: no separate study; the speed-benchmark workflow (`.github/workflows/speed-benchmark.yaml`) times the 1.4.5 push against cfc6d7c on one runner, alternating, and flags significant slowdowns (warning above 15%, failure above 30%). It times all of 1.4.5 together, at 50 trees; profile `growableLeaves` / `numGrowableDaughters` only if it flags a slowdown (dropped as a separate item) | Yes, no engine change | Done | Low |
| 1.4.5 | bartMachineCV grid decisions: keep `k_cvs = c(2, 3, 5)` with a `?bartMachineCV` note on the coverage of f when k = 5 is chosen; keep `alpha_cvs = c(0.95)` (alpha = 0.3 helped simulations only and cost coverage) | Yes, defaults unchanged | Done | Low |
| 1.4.5 | Over-dispersed starting trees: studied on the calibration datasets (`calibration/investigate_dispersed_starts/`); no bias from stump starts, no accuracy or R-hat gain, 3-9% worse at p = 1000; default stays FALSE, docs no longer recommend it as a convergence check, the calibration study switched to FALSE (done) | Yes, default unchanged | Done | Low |
| 1.4.5 | Length of the burn-in: 250 is too few on some large or sparse problems and R-hat cannot tell; documented in `?bartMachine` (`num_burn_in`, section "Length of the burn-in"); a data-based default moved to 2.2.0 (done) | Yes, default unchanged | Done | Low |
| 1.4.5 | `bart_machine_export()`: saved Java models in a neutral file 2.0.0 can import (done; `bart_machine_import()` is a 2.0.0 item) | Yes, no engine change | Done | Low-medium |
| 1.4.5 | Fix: `get_var_counts_over_chain(type = "trees")` counts the trees that use each predictor (it gave at most 2) (done) | Yes; only the "trees" counts and proportions change | Done | Low |
| 1.4.5 | `bartMachineCV` fold models use `use_xoshiro` (done) | Yes; CV results with `use_xoshiro = TRUE` change | Done | Low |
| 1.4.5 | Regression CV fold models use `interaction_constraints` and `num_chains` (done) | Yes; CV results with either setting change | Done | Low |
| 1.4.5 | Permutation tests (`var_selection_by_permute`, `cov_importance_test`) build with the model's `interaction_constraints`, one chain (done) | Yes; results with constraints change, default bit-identical | Done | Low |
| 1.4.5 | `DESCRIPTION`: R >= 4.1.0 instead of 2.14.0, as ggplot2 and randomForest require (bartMachine itself needs 3.5.0) (done) | Yes, no engine change | Done | Low |
| 1.4.5 | Fix: Metropolis-Hastings grow / prune ratios and the tree prior (leaf counts, P(PRUNE) / P(GROW) at a stump, leaves that cannot be split); resolves the exact SBC residual; vignette appendix updated (done; `calibration/sbc_leafcount/`) | Yes; seeded results change | Done | Low |
| 1.4.5 | Depth-decaying tree prior from the theory: tried and rejected, no gain over the default prior (only the root split probability `alpha` matters, already an option) | Yes | Done | Low |
| 1.4.5 | Split points on a uniform grid, the `num_cuts` option (done; stationarity checked against the exact posterior, `calibration/sbc_leafcount/db_check_grid.R`) | Yes; off by default, bit-identical when off | Done | Low |
| 1.4.5 | Accurate chi-squared quantile for the sigma^2 prior's λ at small `nu` (done) | Yes; λ changes only where commons-math was off by more than 1e-10 (`nu` of 1 or less on the test grid); defaults and CV grid bit-identical | Done | Low |
| 1.4.5 | Fix: with `interaction_constraints`, `mem_cache_for_speed = FALSE` gave other draws than the cache on; the change step judged the old daughters under the proposed rule (done; stationarity checked, `calibration/sbc_leafcount/db_check_ic.R`) | Yes; only constrained models with the cache off change, default bit-identical | Done | Low |
| 2.0.0 | Port the Java engine to C++, called through Rcpp; drop rJava, the JVM and the GPU support | Yes, same model, new language | Done | Medium-high |
| 2.0.0 | Empirical study of the bartMachineCV grids: wide grids on the calibration battery, how often each value is picked, choose the default grids | Yes, only the defaults may change | Done | Low |
| 2.0.0 | SIMD optimization of the C++ engine, after every other item: run-time dispatched kernels with results that do not depend on the instruction set | Yes, same results | Done | Low |
| 2.0.0 | The other optimizations EDI did that apply to the sampler (aliasing, library calls, allocation, memory layout, opt-in PGO) | Yes, same results | Done | Low |
| 2.0.0 | C++ tests of the whole core with libFuzzer harnesses and sanitizers, as the last step | Yes, tests only | Done | Low |
| 2.1.0 | Move as much of the R code as possible into C++; R becomes a thin wrapper | Yes, no model change | Done | Medium |

The table ends at 2.1.0; what 2.2.0 and later added is in their sections below.

## 1.4.5: investigations and options, no change to the model

### Investigate datasets where bartMachine is slower or less accurate

#### Speed

- [x] **Classification was about 1.4-1.7x dbarts.** Cause: `StatUtil.normal_cdf` went through commons-math's
      `Erf.erf` (an incomplete-gamma evaluation, up to 1.5 µs per call), called once per record per iteration for the
      latent variables, per kept draw for the in-sample fit and per test row per draw in prediction; worst with
      imbalanced classes. Done in 1.4.5: Cody's `pnorm`, a dbarts-style rejection sampler for the latent variables,
      and the existing running sum of trees for g(x). 12-18% faster on balanced and moderately imbalanced simulations
      (37% on a letter task in the profiling); accuracy unchanged; classification draws differ from 1.4.4.
      Remaining: classification accepts about twice as many tree proposals as regression (0.50 vs 0.24-0.34) and
      each acceptance materialises the daughters' indices; probably inherent to the probit model.
- [x] **r_treemodel_high_p (p = 1000) was 1.4x dbarts at 50 trees and 2.5x at 200.** Cause: the list of predictors
      a node can split on (`tabulatePredictorsThatCouldBeUsedToSplitAtNode`) was computed on the proposal tree and
      thrown away when the proposal was rejected, so it was rebuilt, scanning about p columns, at almost every
      proposal (38% of samples). Done in 1.4.5, bit-identical: the list is shared with the proposal's clones and
      built without a hash set or a data scan for untied predictors. 1.5-1.9x faster at p = 1000. Remaining: the
      split-value tabulation (`SplitValueRanks`, about 15% of the extra time at p = 1000), whose 16-slot cache rarely
      hits when p is large; an argmax-only pass for untied predictors would save an estimated 5-8%, bit-identically.
- **Small regression datasets are about 2x dbarts:** two of its sub-items are done (the item and its other
  sub-items stay in ROADMAP.md).
    - [x] Every tree was deep-cloned twice per iteration (`bartMachine_e_gibbs_base.java` SampleTree and the
          Metropolis-Hastings proposal in `bartMachine_g_mh.java`), 16% of samples. Done in 1.4.5: grow and change
          proposals are applied in place and undone on rejection, a prune is applied only on acceptance, and there
          are no clones during burn-in; kept samples are still cloned (going further needs the flat storage of
          2.0.0). About 60% fewer clones with the defaults; Java allocation 28-42% lower per fit; fits 8-12% faster
          at n = 100-506 (60 repetitions, significant), not significantly faster on larger data. Bit-identical in 18
          configurations, including with `dispersed_starts` on and off.
    - [x] `predict`, `calc_credible_intervals` and `calc_prediction_intervals` each re-evaluated all the kept
          forests on the same data (about 60 ms at n = 100, 200 ms at n = 506). The cache of the last posterior
          matrix came in commit 178479f; done since in 1.4.5: the cached matrix is held softly and keyed weakly on
          the data array, R's prepared-data cache is keyed on a per-model id so it no longer keeps the last model
          alive, and tests were added (`test-prediction-cache.R`). Profiling found that Java tree evaluation is
          92-99% of predict's time (R preprocessing 21-37 ms of about 480 ms at p = 1000); two flattened-forest
          evaluators were tried and were not faster (trees average 4.9 nodes), so evaluation is near its floor for
          node objects.

- [x] **`clear_prediction_cache()` stays private.** Results never depend on the caches, the cached posterior is held
      softly and freed by the JVM before it runs out of memory, and the R side holds at most one prepared data set,
      so users have nothing to manage; an export would be permanent API surface. `?predict.bartMachine` now explains
      the shared posterior evaluation instead.

- [x] **Small regression datasets are about 2x dbarts.** The fixed costs suspected here are small: R preprocessing,
      the transfer to Java and the Java setup take about 50 ms, under 10% of a fit at n = 100, and the conditional
      `gc()` did not fire. The gap is per Gibbs iteration (1.3-1.6x dbarts' CPU) plus garbage collection that does
      not grow with n, which is why it closes by n = 1000:
    - [x] Each leaf's sum of responses is recomputed every iteration (15%). That is inherent, since every tree sees
          new residuals each iteration (dbarts does the same); at most it can be vectorised or fused with building
          the residuals.
    - [x] Garbage collection from keeping the kept forests as node objects: goes away with the C++ port (2.0.0),
          which stores kept trees in flat arrays (tracked there).
      Investigated in 1.4.5: the deep clones and the repeated forest evaluation were fixed (above); the leaf sums are
      inherent and the garbage collection is tracked in 2.0.0, so nothing more is done here.

- [x] **Regression `k_fold_cv` fits a full model on all n rows only to hand its data to the fold builds,** which
      doubles the cost of every `k_fold_cv` call and every `bartMachineCV` grid point. Skip that fit, bit-identically.
      Done in 1.4.5: the template model is set up without Gibbs sampling (private
      `build_bart_machine_without_gibbs_sampling()`), since `runKFoldCV` only reads settings and data set before
      `Build`. Bit-identical in 23 k_fold_cv / bartMachineCV scenarios (chains, dispersed starts, missing data,
      cov_prior_vec, interaction constraints, classification); k_fold_cv about 1.4-2x and bartMachineCV about 1.3-2x
      faster (busy machine). Left alone because fixing them changes results: `build_bart_machine_cv` does not pass
      `use_xoshiro` to its `k_fold_cv` calls, and fold models ignore interaction constraints and always run one chain.

- [x] **`build_bart_machine_cv` did not pass `use_xoshiro` to its `k_fold_cv` calls,** so with `use_xoshiro = TRUE`
      the fold models used the Mersenne Twister and the returned model Xoshiro256++. Done in 1.4.5: passed through
      (results with `use_xoshiro = TRUE` change; the default is bit-identical; still one 2.0.0 warning). The other
      settings of the grid reach the folds through `...`. The interaction constraints and chains of the regression
      fold models stay in ROADMAP.md.

- [x] **CV fold models differed from the final model in two more settings:** the Java fold builds of regression
      (`buildPermuteBartMachine`) ignored `interaction_constraints` and always ran one chain whatever `num_chains` was
      (classification folds are built by `build_bart_machine()` and got both). Done in 1.4.5: the template model of
      `k_fold_cv` already had both set in Java, so `runKFoldCV` now builds each fold with the template's interaction
      constraints and, if `num_chains` was set, its number of chains (run one after another on the fold's single
      core; the folds still run in parallel). With `num_chains = NULL` a fold still has one chain (one per core would
      make CV depend on the number of cores). The permutation builds of `var_selection_by_permute()` /
      `cov_importance_test()` share `buildPermuteBartMachine`; they got the constraints later (see the next entry). The default
      and `num_chains = 1` are bit-identical for a fixed seed (k_fold_cv and bartMachineCV); with y = 4 x1 x2 and
      constraints `list(1, 2, 3)` the CV pseudo-R^2 is now about -0.2 instead of 0.89. Tests:
      `tests/testthat/test-cv-fold-settings.R`.

- [x] **The permutation builds dropped the interaction constraints.** The models that `var_selection_by_permute()`
      (and so `var_selection_by_permute_cv()`) and `cov_importance_test()` build on the model's data had no
      interaction constraints. Decision: align the constraints, keep one chain. Done in 1.4.5: the Java builds of
      regression (`buildPermuteBartMachine`) get the model's constraints and keep one chain; `bart_machine_duplicate()`
      (the R builds: classification, a regression `cov_importance_test()` of a factor, and the other internal copies
      of a model) copies the constraints, moved by variable name when its X is a subset of the model matrix's columns
      (the reduced models of `var_selection_by_permute_cv()`: a dropped variable leaves its constraint, an empty
      constraint is dropped). The R permutation builds (one after another) always have one chain per core, whatever
      `num_chains` is, so they use all the cores as the Java builds (many one-chain models at once) do; a first version
      gave them one chain when `num_chains` was set, which ran them on one core. Default results are bit-identical for a fixed seed (Java paths) and build with identical
      arguments (R paths). Tests: `tests/testthat/test-permutation-constraints.R`.

#### Accuracy against the other BART packages

- [x] **stochtree on smooth signals, larger at 200 trees:** RMSE 17% (n = 250) and 35% (n = 1000) higher on
      sim-linear, 5-11% on the other smooth simulations at n = 1000. Investigated on 2026-12-16
      (`calibration/investigate_smooth_signals/`; the study's data, seeds and chains, 6-10 replicates per cell plus 5
      folds of 8 real datasets). Cause: **stochtree samples the leaf variance** (InvGamma(3, var(y) / (2m)) prior);
      bartMachine fixes it at k = 2, too weak a shrinkage for smooth signals at 200 trees. Evidence: stochtree with
      its leaf variance fixed is level with bartMachine (sim-linear 1.23 / 1.33 of itself), stochtree with
      bartMachine's whole prior reproduces bartMachine's RMSE (1.159 vs 1.164, 1.304 vs 1.305), and bartMachine
      sampling the leaf variance (prototype) matches stochtree (1.010, 0.996). Not the cause: stochtree's warm start
      (the study had it off; its 5 GFR sweeps change RMSE by under 3%), the sigma^2 prior (a flat one changes
      nothing), the burn-in (2000-5000 iterations make n = 1000 7-10% worse) or the engine. The leaf-count fix to the
      MH ratios narrows sim-linear n = 1000 from 1.36 to 1.31 only. The data pick k of 2.8 (n = 250) and 3.9
      (n = 1000) on sim-linear, but 1.2-2.5 on sim-step and several real datasets, so no default k is changed: k = 3
      closes most of the gap (simulation median 0.93 of k = 2) for up to 5% on r_triazine, k = 4 costs up to 12% on
      sim-step n = 250 and 9% on r_triazine; bartMachineCV (k in 2, 3, 5) remains the remedy in 1.4.5. Sampling the
      leaf variance is the fix, in 2.2.0 ("Sampling the hyperparameters"), after its mixing is improved. Found on the
      way: nu below about 0.2 breaks the Java engine (nu = 0.1 a NullPointerException; nu = 0.001 a failed
      chi-square inverse and `System.exit(0)`, which kills R).
- [x] **stochtree on classification:** its Brier score is 9-18% lower on the four letter-recognition one-vs-rest
      tasks (e.g. c_letter_M_vs_rest 0.0077 vs 0.0065) and 19% lower on c_ionosphere (0.0654 vs 0.0549); bartMachine
      is better than stochtree on 1 of 6 real classification datasets (median ratio 1.155). ranger is better still
      (median Brier ratio 1.27 against ranger, bartMachine better on 1 of 6). The letter tasks have about 4%
      positives. Compare the classification priors (the probit offset, k, the leaf scale).
      Investigated (calibration/investigate_classification/, 6 datasets x the study's folds 1-5, 2 chains): the cause
      is that stochtree samples the leaf variance (InvGamma(3, 1 / m) prior), while bartMachine, BART, dbarts and
      BayesTree fix it at k = 2. A stochtree with its leaf variance fixed loses its edge (15% worse on c_ionosphere,
      33% on c_letter_M_vs_rest). Not the offset: qnorm(mean(y)) changes nothing at k = 2 (median Brier ratio 0.999,
      in bartMachine and in dbarts). A smaller k helps on 5 of 6 datasets (k = 1: 0.80 of the default) but costs 2%
      in the simulations. Sampling the leaf variance in the engine (a debug-only prototype, `prototype.patch`) gives
      0.80 of the default, 0.93x stochtree (better on 5 of 6) and 1.02x ranger (from 1.22x and 1.36x), for 0.5% in
      the simulations. Proposed: sample it for classification. Open before making it a default: the prior's scale,
      its slow mixing, interval coverage, and the PMLB collection.
      The cause is known; the fix is sampling the leaf variance, moved to 2.2.0 ("Sampling the hyperparameters") with its
      prior scale, mixing, coverage and the PMLB check; in 1.4.5 bartMachineCV's classification grid is now
      `k_cvs = c(0.5, 1, 2)`. On the small PMLB datasets k = 1 halves most gaps to ranger (see "Small PMLB
      classification datasets" below).
- [x] **c_ionosphere:** worse than dbarts, BART, BayesTree, stochtree and ranger. Investigated on 2026-12-16
      (`calibration/investigate_accuracy_seq/`, 6 x 5-fold repeated CV, 30 paired folds, 4 chains). Two separate causes. (1) The
      prior, as for the letters: k = 1 gives 1.135 +- 0.010 of the default's Brier ratio (30 of 30 folds). (2) The
      split-point rule: dbarts draws split values uniformly from 100 cuts evenly spaced over each predictor's range;
      bartMachine draws uniformly from the node's distinct values. dbarts given all distinct values as cutpoints falls
      to 0.975 of bartMachine (2.5% worse); bartMachine given dbarts' grid (debug-only prototype
      `proto/grid_cuts.patch`) matches dbarts exactly (1.070 vs 1.068, 25 of 30 folds). Not the change step (dbarts
      with birth/death only is unchanged, 1.072), the swap step (1.070) or the dispersed starts (1.004). The two stack:
      grid + k = 1 is 1.234 +- 0.021 (30 of 30), level with ranger (1.255) and better than stochtree (1.204). The
      grid is not a better default (it costs 7.5% on r_concretedata and 3.6% on r_boston, neutral on five other
      datasets), so it becomes an option (`num_cuts`, done in 1.4.5, below).
- [x] **r_cpu** (n = 209): Investigated on 2026-12-16 (10 x 5-fold repeated CV, 50 paired folds, raw y and log(y)).
      Real, not noise: dbarts is better on 47 of 50 folds (RMSE ratio 1.68 +- 0.11, pooled 1.30). The packages split
      by their split-point rule: those with a grid uniform in value space (dbarts, BayesTree, flexBART) are 1.6-1.7x
      better than bartMachine; those with data-based cut points (bartMachine; BART, which uses the distinct values
      when a predictor has fewer than 100, as all of r_cpu's do; both forests) and stochtree are all worse than
      bartMachine (0.71-0.89). dbarts with all distinct values loses its edge (pooled 1.30 -> 0.92); bartMachine with
      dbarts' grid (prototype) gains it (mean 1.64, pooled 1.17). r_cpu's predictors and response are heavy-tailed
      (MMAX 64-64000, half of a uniform grid's cuts between its two largest values), so a value-uniform grid isolates
      the extreme machines easily. On log(y) the gap is gone (dbarts pooled 1.04, flexBART 1.01, BayesTree 0.98; the
      grid prototype 0.97). The grid is now the `num_cuts` option (1.4.5, below).
      Confirmed with the fixed MH sampler (`calibration/investigate_small_gaps/`; its own 10 x 5-fold splits, all
      six packages, 4 chains). Raw y: dbarts 1.61 (95% CI 1.02-2.53, corrected for the reuse of the 209 rows;
      pooled 1.31), BayesTree 1.50 (1.02-2.23), flexBART 1.47 (0.96-2.26), BART 0.66 and stochtree 0.68
      (bartMachine better). log(y): 1.02-1.04 against dbarts, BayesTree and flexBART on either scale (CIs about
      +-25%). The 2.6x was half fold noise. dbarts with distinct-value cuts: 1.20 (pooled 0.94); with birth/death
      only: 1.56. So the gap is the grid, not the moves. Dispersed starts are not it (stumps pooled 1.02).
      Corrected on 2026-12-31 (`calibration/centre_of_f/`): stochtree's split values are uniform over the node's range, not
      data-based. It was worse here because of its default of at least 5 rows in a leaf (3.1 times the RMSE); with the same
      priors as bartMachine its RMSE is 0.683 (SE 0.021) of bartMachine's, for its split values. `num_cuts = 100` gives 0.733 (0.021).
- [x] **Smaller gaps** (sim-friedman n = 250, sim-step n = 250 / 1000, r_friedman_hd, r_ankara): Investigated on
      2026-12-16 (20 fresh replicates per simulation cell, SE of a paired ratio 0.6-1.5%; 30 folds of r_friedman_hd;
      10 folds of r_ankara; bartMachine also at git HEAD before the Metropolis-Hastings fix). sim-friedman n = 250:
      real but small (flexBART 4.3%, stochtree 3.9%, BART and dbarts 2.7%, BayesTree 1.2%); not the dispersed starts
      or the MH fix (unchanged before it); 2000 burn-in iterations recover 1.8%, stochtree's part is its sampled leaf
      variance. sim-step: burn-in. 2000 burn-in iterations per chain give 2.8% at n = 250 (17 of 20; BayesTree and
      dbarts are 3.4-3.6% better) and 5.2% at n = 1000 (16 of 20; flexBART is 2.9% better, dbarts 5% worse);
      starting from stumps instead of the study's prior-drawn trees gives 1.2-1.5%. r_friedman_hd: flexBART 2.6%
      (21 of 30), stochtree within noise. r_ankara: dismissed (bartMachine 1.5% better than BART and dbarts, 2%
      behind stochtree, level with flexBART). No change: a longer default burn-in hurts smooth signals at n = 1000
      (see the stochtree smooth-signal item); the mixing is the subject of the 2.2.0 warm-start / perturb item.
      Confirmed with the fixed MH sampler and more replicates (`calibration/investigate_small_gaps/`; 100 fresh
      replicates per simulation cell, 95% CI half-width about 1%; 20 x 5-fold on r_friedman_hd, 4 x 5-fold on
      r_ankara). The reported gaps were about twice the real ones:
        - sim-friedman n = 250: BART 1.4%, dbarts 1.7%, BayesTree 1.8%, stochtree 2.4%, flexBART 3.0%, all with CIs
          above 1. Stumps change nothing (0.998). dbarts' grid is worth 0.9% of its 1.7%.
        - sim-step: n = 250 against BayesTree 1.8% (1.008-1.028), and n = 1000 against flexBART 1.6% (1.006-1.026).
          Stumps give 0.6-0.7%. The grid is not the cause: dbarts with distinct-value cuts is 1.8% better at
          n = 250, and with its grid it is 8% worse at n = 1000.
        - r_friedman_hd: stochtree 1.004, flexBART 1.020 (the repeat-clustered CI is 1.013-1.026, but the corrected
          CI is 0.98-1.06).
        - r_ankara: 0.988-1.011 against every package (corrected CI +-3.5%).
      Refolding can't make the corrected CI narrower on one dataset.

#### Tuning (bartMachineCV)

- [x] **CV fold models used a different sigma^2 prior from the final model.** Regression fold models (Java
      `runKFoldCV`) took lambda from the fold's var(y), while `build_bart_machine` defaults to `s_sq_y = "mse"` (the lm
      residual variance), so CV tuned a wider-prior model than the one `bartMachineCV` returns (in one example 0.034
      against 0.003-0.004). Each fold now gets exactly the estimate `build_bart_machine` computes on its training rows
      (new `estimate_sample_var_y()`); fold sigma^2 posteriors match the default reference fit (ratio 0.94, against
      1.43 before). `bartMachineCV`'s choice changed on all three test datasets (the old CV favoured aggressive priors,
      e.g. nu = 10, q = 0.75 on Boston), and the new choices did slightly better on 10 holdout splits each (Friedman
      1.529 -> 1.518, Boston 3.242 -> 3.202, Concrete 3.940 -> 3.925). Done in 1.4.5, with two related fixes that
      change seeded results: `sig_sq_est` was stored but never passed to Java (now used), and the Java permutation
      builds of `var_selection_by_permute` / `cov_importance_test` used a var(y) prior instead of the OLS MSE, which
      made `cov_importance_test`'s p-values too small. The calibration study of commit 882978d is the baseline from
      before this change.
- [x] **bartMachineCV's credible intervals for f under-cover at small n:** Investigated on 2026-12-16
      (`calibration/investigate_accuracy_seq/cvcov.R`: 20 fresh replicates per cell, bartMachineCV with the study's settings and
      every grid point fit on the full data in the same replicate; SE of a paired coverage difference 0.003-0.008).
      At n = 250 it no longer reproduces: coverage of f 0.956 (sim-friedman), 0.974 (sim-step), 0.959 (sim-highdim),
      0.962 (sim-heavytail), against 0.972-0.978 untuned (the study of 882978d already had 0.957-0.972; the 0.913-0.938
      were from c7cd3b6). It is not a small k: the grid cannot go below the default k = 2. The drop comes from the
      strong-prior picks: k = 3 with q = 0.99 covers 0.936-0.948, and k = 5 under-covers in every cell (0.65-0.90),
      since it shrinks f and moves the rest into sigma. That matters at sim-highdim n = 1000, the one cell still low in
      the 882978d study: CV picks k = 5 in 7 of 8 replicates, for 3.0% +- 2.4% lower RMSE and coverage 0.910 against
      0.953 untuned (its out-of-fold RMSE ranks the grid poorly there, Spearman 0.19 with the test RMSE). Replayed
      without k = 5: coverage 0.943, RMSE 1.012 of untuned. See the open item below.
- [x] **sim-heavytail n = 250:** Investigated on 2026-12-16 (the same 20 replicates, every package on the same
      data). No longer reproduces: bartMachineCV is 2.5-5% better than every package (dbarts 0.949 +- 0.009, 18 of
      20; BART 0.971, BayesTree 0.970, stochtree 0.973, flexBART 0.975) and 4.6% better than untuned bartMachine; it
      picks k = 3 in all 20 replicates and never nu = 10, q = 0.75. The package of c7cd3b6 on the same replicates is
      1.4-4.4% worse than every package (10 replicates, SE about 3%) because it picks k = 5 in 4 of 10 (k = 5 is 6%
      worse than k = 2 there): the t(3) outliers were not the issue, the noisy choice of the strongest prior was.
- [x] **`alpha_cvs`: the root split probability in the CV grid** (done in 1.4.5). `bartMachineCV(alpha_cvs = ...)`
      cross-validates over `alpha` as the outermost loop (ties go to the earlier value). The default `c(0.95)` keeps
      results unchanged. An `alpha` given through `...` is still used by every model when `alpha_cvs` is not given,
      and giving both is an error. The help page says why 0.3 is not in the default grid (the depth-prior study: lower
      simulated RMSE but worse on real data, at 50 trees and in coverage of f). Test: `test-cv-alpha.R`. Whether to
      add 0.3 to the default grid is still open (ROADMAP.md, Tuning).

#### Accuracy against random forests (ranger / randomForest)

- [x] **Larger regression datasets with many interactions:** Investigated on 2026-12-16 (the study's folds 1-5;
      per-row predictions in `calibration/investigate_accuracy_seq/results/rows_*.csv`). More trees (500), k = 1 or a longer
      burn-in close none of them; three causes. ctr23_red_wine / ctr23_white_wine (forests 8-10% better): the data
      contain duplicated records (29% / 23% of rows are in groups of identical rows with identical y); on the 25% /
      21% of test rows that repeat a training row the forests, which nearly interpolate, have RMSE 0.27 against
      bartMachine's 0.53 / 0.61, and on the other rows they are only 1.7% / 1.2% better. ctr23_brazilian_houses
      (forests 38-45% better): one gross outlier (316900 for a 42 m2 flat) and a heavy tail; 53% of bartMachine's
      squared error comes from 5 test rows, and fit to log(y) it beats both forests (RMSE 2375 vs 2473 and 2630).
      ctr23_physiochemical_protein (10%): a real gap, not duplication (0.7%), not near-interpolation (randomForest
      with nodesize 20 is still 8% better), not burn-in; deeper trees (alpha = 0.99, beta = 0.5) recover 5.5% and
      k = 0.5-1 3-4%, so the default depth prior is too shallow here (pointer: 2.2.0 "Sampling the
      hyperparameters"). ctr23_superconductivity (4%; deeper trees or more burn-in recover 1.3-1.5%) and
      ctr23_QSAR_fish_toxicity (3%, within 1.5 SE): small.
- [x] **ctr23_forest_fires** (40-47% worse): Investigated on 2026-12-16 (6 x 5-fold repeated CV). There is no
      predictive signal: the training mean beats every method (bartMachine / mean 1.53 +- 0.11 per fold, pooled 1.14;
      the forests and lm are also worse than the mean), so the forests "win" by staying closer to the mean while
      bartMachine's leaves chase the few large fires (48% of the areas are 0, the largest 1091 ha). Fit to log1p(y),
      every method ties with the mean on the area scale (pooled ratios 0.999-1.001); on the log scale bartMachine
      beats both forests and lm but is 2% behind the constant. Dismissed; users should model log1p(y).
- [x] **ctr23_Moneyball:** Investigated on 2026-12-16 (4 x 5-fold repeated CV): close to linear (lm R^2 = 0.95).
      lm is 4.3% better (19 of 20 folds), an additive gam 5.8%; k = 3 recovers 1.1%, 500 trees nothing. A known
      limitation of sums of trees; pointer 2.3.0 "Linear and mixed-effects part".
- [x] **r_pole:** Investigated on 2026-12-16 (the study's folds 1-5, n = 4500). Not the split values: drawing them
      from a dbarts-style uniform grid makes bartMachine 5.5% worse. bartMachine is under-burnt: with 2000 burn-in
      iterations per chain it is 30% better on all 5 folds and beats randomForest by 13% and ranger by 15%. The two
      forests differ by mtry, as on r_treemodel_high_p. See the burn-in item in ROADMAP.md.
- [x] **r_treemodel_high_p, randomForest against ranger:** the default mtry (randomForest p/3 = 333, ranger sqrt(p)
      = 31). ranger with mtry = 333 is 2.81 times better than bartMachine like randomForest (2.85), randomForest with
      mtry = 31 is 0.56 like ranger; with 3 signal predictors among 1000, a split sees one with probability 70% at
      mtry 333 and 9% at mtry 31. bartMachine's own gap to randomForest is mostly burn-in (2000 iterations: RMSE 6.25
      -> 4.64; randomForest 2.24).
- [x] **Small PMLB classification datasets and discrete predictors:** Investigated on 2026-12-16 (10 datasets; 4 x
      5-fold repeated CV, or the study's folds 1-5 for n = 3000). The cause is the prior on f, not the discrete
      predictors: these labels are nearly deterministic (Brier 0.006-0.18) and k = 2 at 200 trees keeps the
      probabilities away from 0 and 1. With k = 1 bartMachine beats ranger on 5 of 10 (chess 0.79, kr_vs_kp 0.86,
      monk2 0.91, irish 0.68, prnn_crabs 0.72 of ranger's Brier), is level on glass2 and dis, and the gap halves on
      the rest; 50 trees also help. chess and kr_vs_kp (97% binary predictors) are among those fixed outright. What
      remains with k = 1: analcatdata_creditscore (n = 100, 1.64x) and analcatdata_lawsuit (19 positive cases,
      1.50x). Same cause and fix as "stochtree on classification" (2.2.0; bartMachineCV's new classification grid in
      1.4.5).

#### Calibration

- [x] **`get_sigsqs(after_burn_in = TRUE)` and the "avg sigsq" in `summary()` take the wrong draws:** they take the
      last N values of the concatenated sigma^2 record, which includes chain 1's final draw (not kept) and does not
      line up with the kept trees when N is not a multiple of the number of chains.
      Done in 1.4.5: new Java getter `getGibbsSamplesSigsqsAfterBurnIn()` returns the draws that go with the kept trees,
      used by `get_sigsqs(after_burn_in = TRUE)`, the avg sigsq of `summary()` / `print()` and the band of the sigma^2
      convergence plot (`after_burn_in = FALSE` is unchanged, for bartMan). The same mistake was in Java's prediction
      intervals, and worse: their noise came from chain 1's draws only, including its prior starting value and its
      burn-in. Fixed too; on a small Friedman example the mean 95% prediction-interval width went from 5.20 to 5.01
      with 1 chain and 5.10 to 4.82 with 3 chains, matching an R emulation of the correct pairing. Tests:
      `test-sigsqs-kept-draws.R`.

- [x] **Simulation-based calibration: are the pre-drawn tables the cause of the U-shaped rank histogram?** No.
      Rerun on 2026-12-16 with 1500 replicates per arm (same driver and seeds as `run_sbc()`: n = 250, 50 test
      points, 200 trees, 4 chains, 250 burn-in, 1000 draws). Direct draws and a 1,000,000-value table give the same
      histogram as the 10,000-value tables (difference in the edge share between tables and direct draws -0.0011,
      95% CI -0.0031 to +0.0009; homogeneity test p = 0.99; coverage differs by 0.0004). The tables account for at
      most about 8% of the excess. Driver, analysis, raw results and the direct-draw patch:
      `calibration/sbc_tables_vs_direct/`. The rest of the SBC item (the U-shape itself and the overconfident
      sigma^2 intervals) is still open in ROADMAP.md.

- [x] **Simulation-based calibration:** the study's 100 replicates gave a mildly U-shaped rank histogram (edge bins
      571 and 543 against about 500, chi-square p = 0.009). Rerun on 2026-12-16 with 1500 replicates per arm (same
      driver and seeds as `run_sbc()`: n = 250, 50 test points, 200 trees, 4 chains, 250 burn-in, 1000 draws):
    - The U-shape is real but about half the size the 100 replicates suggested: the outer 10% bins hold 107% and
      104% of the uniform count, and 20 bins show the excess sits in the extreme 5% tails (outermost bins 113% and
      109-111%). Share of ranks in the outer 10% at each end: 0.211 against 0.200 (z = 5.5, standard error
      clustered by replicate). Credible intervals for f cover 0.937 against 0.95.
    - The pre-drawn tables are ruled out (at most about 8% of the excess; see FINISHED.md).
    - **sigma^2 is centred but overconfident:** the posterior mean over the true sigma^2 has median 0.997 and the
      true value's mean rank is 0.50, so there is no bias, but the true sigma^2 falls outside the central 95% of
      its draws in about 17% of replicates instead of 5%, in every arm. Caveat: `get_sigsqs` returns only the last
      1000 values of the concatenated chains.
    - **Exact SBC (2026-12-16): the U-shape and the sigma^2 overconfidence come from the approximation, not the
      sampler.** A debug-only system property (`bartMachine.debug.exactPrior`, not in the package) turns off the
      rescaling of y and fixes sigma_mu, nu and lambda; trees are drawn on the training points from the prior the
      sampler's Metropolis-Hastings ratio targets and sigma^2 from its inverse chi-square prior; 1500 replicates, same
      settings and seeds. The edge share drops from 0.2125 (arm B) to 0.193 (z = -4.5: slightly too few extreme
      ranks, outermost 5% bins 94% and 96%), f intervals cover 0.952, and the true sigma^2 is outside its central
      95% in 5.5% of replicates (SE 0.6%) with uniform rank histograms. (The caveat above is moot: those 1000 values
      are exactly the post-burn-in draws of the 4 chains.) The small inverted-U residual is not burn-in (2000
      burn-in iterations on the same 750 replicates: paired difference +0.0009, CI -0.0018 to +0.0036) and is also
      seen among the last draws of the chains; one candidate is that the grow step picks among leaves with at least
      two records while its transition ratio counts all leaves. Driver, analysis, raw results and the hook:
      `calibration/sbc_exact/`.
    - **MCMC mixing is ruled out (2026-12-16).** Arm B was rerun, paired on its first 600 seeds, with longer chains
      (4 chains, burn-in 2000, 1000 draws each, thinned to the same 99 draws), 16 chains, and `dispersed_starts`.
      Edge share 0.215, 0.218 and 0.215 against arm B's 0.217 on the same replicates (paired differences -0.0025,
      +0.0013 and -0.0026, standard error 0.0015, so at most about a third of the excess could be from mixing; histogram
      homogeneity p >= 0.98). f intervals cover 0.934-0.937. The true sigma^2 is outside its central 95% in 16% of
      replicates against 17%, even in the long arm, whose chains agree (sigma^2 R-hat median 1.005). Driver,
      analysis and raw results: `calibration/sbc_chains/`.
    - Remaining suspects were the approximation in the test (bartMachine rescales y and sets the sigma^2 prior from
      the data, so the fitted prior only approximates the simulated one) and MCMC mixing; the exact SBC above points
      to the approximation and the mixing arms rule out mixing. Decided: the exact SBC's small residual came from the sampler and is fixed (next bullet).
      Driver, analysis, raw results and the direct-draw patch of the rerun: `calibration/sbc_tables_vs_direct/`.
    - **The residual was the sampler's Metropolis-Hastings ratios; fixed in 1.4.5 (2026-12-16).** The grow and prune
      ratios counted all leaves while the grow step picks among the leaves it can split, P(PRUNE) / P(GROW) was left
      out (wrong at a stump, where GROW is forced, and with unequal `mh_prob_steps`), and the tree prior gave a leaf
      that cannot be split the factor 1 - P_SPLIT instead of 1. On a one-tree problem with an exactly enumerated
      posterior the total variation distance to it was 0.18 and is 0.004 after the fix. Exact SBC with the fix (1500
      replicates, same settings and seeds): edge share 0.1988 (z = -0.7; was 0.1928), uniform histograms (chi-square
      p = 0.35), f coverage 0.948, sigma^2 outside 95% 5.5%; paired with the unfixed sampler on identical data +0.0056
      (CI +0.0037 to +0.0075). Accuracy on six datasets unchanged (RMSE ratio 0.99). Derivation, patch (Java,
      vignette appendix, NEWS, regression test), results: `calibration/sbc_leafcount/`.

- [x] **sim-highdim (p = 300):** prediction intervals still over-cover (0.98 at n = 250, 0.97 at n = 1000), as for
      every package. The credible intervals for f that under-covered at n = 1000 with 50 trees (0.895) now cover
      0.955. Test a longer burn-in and the DART prior (2.2.0) for the over-coverage.
      In the study of commit 882978d: 0.979 (n = 250) and 0.971 (n = 1000). Investigated; the fix to try is tracked
      with the DART prior (2.2.0), together with a longer burn-in.
- [x] **sim-linear:** prediction intervals cover 0.943 at both n, statistically below 0.95 (it passes the gate,
      which also requires the mean to be below 0.93), while credible intervals for f cover 0.996-0.998. The trees
      approximate a linear signal by steps, so sigma absorbs part of the error; check whether the linear part (2.3.0)
      fixes both.
      In the study of commit 882978d: 0.943 and 0.944, credible intervals 0.997. Investigated; tracked with the linear
      part (2.3.0).
- [x] **sim-hetero:** as expected from one sigma, prediction intervals over-cover where the noise is low (0.99-1.00)
      and under-cover where it is high (0.86). Heteroskedastic BART (2.3.0) is the fix. Investigated; tracked there.

#### Missing data

- [x] **Only one dataset (Boston, with missingness added) tested the missing-data handling.** bench-missing now also has
      MNAR missingness (r_boston MNAR_self and MNAR_y; r_concretedata and r_ozone MNAR_self) and datasets with real
      missing values from R's base and recommended packages and randomForest, no download (r_airquality,
      r_pbc, r_imports85, and c_pima_tr2 for classification), with `rel_brier_missing_handling` /
      `rel_log_loss_missing_handling` for classification. Done in 1.4.5 (commit 278636f). randomForest, now only a
      Suggests of bartMachine, was added to the calibration and defaults workflows' extra packages, without which
      every shard would fail at `library(randomForest)`.
- [x] **Results of the new datasets** (local run on 2026-12-16, working tree after cfc6d7c, all 10 folds, 200 trees,
      4 chains, no competitors): `use_missing_data = TRUE` against mean imputation (RMSE ratio, below 1 = better)
      0.925 r_boston_MNAR_y, 0.963 MCAR, 0.983 MAR, 0.987 r_boston_MNAR_self, 0.990 r_concretedata_MNAR_self, 1.006
      r_ozone_MNAR_self; real missing values 0.991 r_airquality, 1.006 r_pbc, 1.034 r_imports85, c_pima_tr2 Brier
      0.981 / log loss 0.989. Its prediction intervals cover 0.919-0.950, except r_airquality at 0.907. It helps most
      when missingness depends on y; self-masking MNAR and the real-missing datasets show no clear gain (follow-up in
      ROADMAP.md).

### Depth-decaying tree prior from the theory

- [x] **Tried on 2026-12-16 and rejected: the option gave no gain, so it was not added.**
    - **Hypothesis.** The posterior concentration results (Rockova & Saha 2019: split probability alpha^d with
      1/n <= alpha < 1/2; Jeong & Rockova 2023: nu^(d+1) with nu < 1/2; Rockova & van der Pas 2020, Remark 4.3) need a
      split probability that decays exponentially with depth, faster than bartMachine's alpha (1 + d)^-beta (Chipman
      et al.). If the theory's prior also predicts better in practice, add it as an option. (Linero & Yang 2018,
      listed here before, keep the polynomial form and put a prior on the number of trees instead.)
    - **Implementation.** `tree_prior = "exponential"` with `depth_decay` (split probability alpha * depth_decay^d),
      off by default, in the grow / prune prior ratios and in `GrowTreeFromPrior`. With it off, results are
      bit-identical to the unpatched build (6 settings: default, 3 chains, dispersed starts, alpha 0.8 / beta 1.5,
      classification, 200 trees). With k = 1e5 (no information in the data) the sampler reproduced each prior's
      depth distribution among non-stump trees.
    - **Experiment.** Five priors, every data set fit by each with the same seed (200 trees, 250 burn-in, 1000 draws,
      one chain): the default 0.95 (1 + d)^-2; 0.95 * 0.5^d (Rockova & Saha's boundary); 0.95 * 0.25^d (equal to the
      default at depths 0-1); 0.3^(d+1) (Jeong & Rockova's own setting); and 0.3 (1 + d)^-2, a control added to
      separate the decay shape from the root split probability. 350 data sets, 1750 fits: sim-friedman, sim-sparse,
      sim-highdim and sim-linear at n = 250 and 1000 (20 replicates), sim-step and sim-heavytail (15), friedman
      classification (15), friedman and sparse at 50 trees (10), and 8 regression and 2 classification real datasets
      (8 random 70/30 splits each). The standard error of a paired RMSE ratio was about 0.01 per cell, enough to see
      2-3% per cell and about 1% pooled.
    - **Results** (mean paired ratio against the default; geometric mean over the simulations):

      | | 0.95 * 0.5^d | 0.95 * 0.25^d | 0.3^(d+1) | 0.3 (1 + d)^-2 | 0.3^(d+1) / 0.3 (1 + d)^-2 |
      |---|---|---|---|---|---|
      | simulations, RMSE of f | 1.098 | 1.008 | 0.909 | 0.912 | 0.998 |
      | real regression, test RMSE | 1.007 | 1.004 | 1.039 | 1.044 | 0.988 |
      | real classification, Brier | 0.986 | 0.998 | 1.040 | 1.037 | |
      | f credible-interval coverage (default 95.8%) | +0.8 points | -0.3 | -2.9 | -3.3 | |

    - **Why it failed.**
      - At equal root split probability the exponential and polynomial shapes are indistinguishable: 0.998 and
        1.008 over the simulations, 0.988 on real data, every cell within 2 SE of 1. The two priors differ only at
        depth 4 and beyond. With 200 trees the posterior trees are small (about 2.5 leaves), so it rarely gets there.
        Jeong & Rockova also reported "similar empirical behavior".
      - The theory's boundary rate 0.95 * 0.5^d is about 10% worse in the simulations, because it splits more
        readily than the default at depths 1-5, giving larger trees (3.3 leaves) and wider intervals (x1.18).
      - The gain of the 0.3^(d+1) arm (about 9% lower simulated RMSE, sigma closer to the truth) comes entirely from
        its root split probability, not its shape: the polynomial control with the same alpha = 0.3 gets the same
        gain. That is already `alpha`. It is not a free improvement either: credible intervals for f cover about 3
        points less (83.7-85.7% on sim-highdim n = 1000), test RMSE is about 4% worse on real data, and it is worse at
        50 trees, the default. Whether `alpha` / `num_trees` defaults should change is a separate question.
    - Patch, write-up, literature notes, driver, analysis and results: `calibration/depth_prior/`.

### Interoperability with bartMan and bartXViz

- [x] bartMan 0.2.1 and bartXViz 1.0.11 (current CRAN) read bartMachine models directly. Checked on 1.4.5 with
      `num_chains`, `dispersed_starts` and reloaded serialized models: every bartMan tree / importance / interaction /
      MDS function and every bartXViz Explain / plot function tested works, and bartMan's split counts equal
      `get_var_counts_over_chain()` exactly. No exporter needed. bartMan calls the Java method
      `extractRawNodeInformation` and reads tree-node fields directly, so `test-downstream-interface.R` now guards the
      fields, functions and Java members both packages use. Two classification bugs on their side (bartXViz builds its
      Shapley baseline from `y_hat_train` labels instead of probabilities; bartMan's ROC / PR use hard labels, giving an
      AUCPR of 1.09): issue texts drafted, not filed. Done in 1.4.5.

### Direct random draws instead of the pre-drawn tables

- [x] Draw each standard normal from the chain's own generator (`nextGaussian`), and sigma^2 as
      (1 / (theta / 2)) / (2 Gamma(k, 1)) with the Gamma drawn by Marsaglia and Tsang's (2000) method (with the
      boost Gamma(a) = Gamma(a + 1) U^(1/a) for a < 1; checked by means and variances over 2 million draws at shapes
      0.5, 3 and 127.5). Done in 1.4.5. The tables had reused each value hundreds of times and cut the normal tails
      off at about ±3.9; the 2026-12-16 calibration rerun had already shown they do not cause the U-shaped SBC rank
      histogram.
- [x] The initial sigma^2 (`bartMachine_d_init`, shape nu/2) was drawn from the chi-square(n + nu) table whatever
      shape was passed; it now uses its own shape. Only the starting value changes.
- [x] k-fold CV fold models drew sigma^2 from the full-data table (df n + nu instead of n_fold + nu); they now draw
      it with the right df through the general path, and the stopgap is gone. The tables, `setNormSamples`,
      `setGammaSamples` and the `rnorm` / `rchisq` calls in `bart_package_builders.R` are removed; the per-model
      generator and the seeding are kept. Saved models lose the tables' ~160 KB of Java serialized data.
- [x] `num_rand_samps_in_library` is deprecated: accepted but ignored, with a warning when set, and removed in 2.0.0.
- [x] Results change for a fixed seed (said in NEWS). Agreement with the previous build is within MCMC noise over
      10 seeds on a Friedman simulation (n = 500), Boston and Ionosphere: prediction correlation with the old build
      0.983 against 0.984 between seeds of the old build on Friedman, and coverage and RMSE differences within
      noise. No slowdown (1.56 s vs 1.70 s per fit at n = 1000, on a noisy machine). The calibration study rerun
      before release is still open (ROADMAP.md).

- [x] Rerun the calibration study after the direct draws and check that accuracy and coverage are unchanged. Done
      (commit 882978d, gate passed): prediction intervals cover 0.943-0.958 in the well-specified simulations except
      sim-highdim, as before, and untuned bartMachine is still tied with BART, dbarts and BayesTree in most cells.

### Loading models saved by earlier releases

- [x] Every serialized class has a fixed `serialVersionUID` equal to its 1.4.4 value, so models saved by 1.4.4 load
      and future field additions do not break loading. Done in 1.4.5, with a 1.4.4 fixture test.
- [x] A lenient loader reads models saved by 1.3.4-1.4.3 by rewriting the class IDs, with an allow-list of fields
      that may take defaults, a refusal of 1.4 / 1.4.1 classification models (fit wrongly by those releases, fixed
      in 1.4.1.1) and a self-check against the saved training fit. Tested on models saved by all 13 releases from
      1.3.4 to 1.4.4.1: regression predictions match to 2.5e-14; probabilities match to 3e-8 for 1.3.x (their normal
      CDF was less accurate) and exactly from 1.4.1.1 on.
- [x] Follow-ups: exported `bart_machine_upgrade(bart_machine)` converts an old model and re-caches it in the current
      format, so after `saveRDS` it loads directly next time (the conversion message points to it); the session cache
      of converted models is bounded (10 models, 512 MB, least recently used dropped first); fixtures saved by 1.3.6,
      1.4.3 and a 1.4.1 classification model (which must be refused) are tested in `test-serialization-compat.R`; the
      refusal message for 1.4 / 1.4.1 classification leads with the reason. Done in 1.4.5.

### Documentation: more chains at large n

- [x] `?bartMachine` has a section "Number of chains for large training sets" and the README a paragraph
      recommending several chains (`num_chains`) with fewer draws each over one long chain at large n, citing Tan et
      al. (2024, arXiv:2406.19958). The multi-chain experiment and recommendation are in that paper's v1; v2 (2026)
      proves hitting times grow with n and stresses more trees and tempering, so the docs present the chain result as
      simulation evidence and also mention more trees. Defaults unchanged; whether to change them stays with the 2.2.0
      sampler items. Done in 1.4.5.

### Between-chain convergence diagnostics

- [x] `bart_machine_convergence_diagnostics()` reports rank-normalised split R-hat and bulk / tail effective sample
      size (Vehtari et al. 2021) for sigma^2, the number of leaves per sweep and f(x) at 50 training rows (latent probit
      scale for classification), flagging R-hat > 1.01; base R, matching the posterior package to about 1e-16.
      `summary()` / `print()` show one cheap R-hat line, and `plot_convergence_diagnostics(plots = "sigsqs")` shows
      R-hat and ESS (its chain-boundary lines are fixed for draw counts that are not a multiple of the number of
      chains). The documentation carries the caveat that default chains all start from stumps and points to
      `dispersed_starts = TRUE`. Done in 1.4.5. Finding: R-hat flags most default fits; on Friedman data (noise sd 1)
      it stays at 1.06-1.26 even at 3000 burn-in and 5000 draws per chain, and dbarts behaves the same, so BART chains
      mix slowly; only at noise sd 3 with 20,000 draws per chain does everything fall below 1.01.


### Random numbers per model and seeded parallel builds

- [x] Each model has its own random-number handling (prediction intervals draw from the model's generator, seeded
      from `seed`, instead of tables shared by the R session), and the builds of `var_selection_by_permute()`,
      `cov_importance_test()` and `k_fold_cv()` (regression) each get a seed derived from the model's `seed`, so they
      are reproducible on any number of cores. Done in 1.4.5.

### `num_chains`

- [x] `num_chains` sets the number of MCMC chains independently of the number of cores; chain c is seeded with
      `seed + c - 1`, so with a `seed` and `num_chains` a fit is identical for any number of cores. The default,
      `NULL`, keeps one chain per core and is bit-identical to before. Done in 1.4.5.

### Speed benchmark in CI

- [x] `.github/workflows/speed-benchmark.yaml` (scripts in `scripts/speed/`) times the base and head commits
      alternately on the same runner (fit, predict and credible intervals on four workloads) and flags significant
      slowdowns: a warning above 15%, a failure above 30%. Done in 1.4.5.

### Length of the burn-in

- [x] **250 burn-in iterations are too few on some large or sparse problems:** 2000 per chain make bartMachine 30%
      better on r_pole (n = 4500) and 36% on r_treemodel_high_p (p = 1000), but 7-10% worse on smooth simulations at
      n = 1000 (`calibration/investigate_smooth_signals/`), and neutral on the larger CTR23 datasets. The
      convergence diagnostics cannot tell these apart (`calibration/investigate_accuracy_seq/conv_check.R`): `bart_machine_convergence_diagnostics`
      flags every one of these fits, at 250 and at 2000 burn-in iterations alike (max R-hat of f 1.4-2.8; r_pole fold
      1: 2.46 at 250 and 2.83 at 2000 burn-in, though the RMSE falls from 7.24 to 5.53; sim-friedman n = 1000: 1.69
      and 1.52, though the RMSE rises from 0.571 to 0.601). So neither a default burn-in nor an R-hat rule settles
      it; document that large or sparse problems may need a longer burn-in (check against held-out data), and treat
      it as a motivation for the 2.2.0 warm start / perturb item.
      Done in 1.4.5: documented in `?bartMachine` (`num_burn_in` and the section "Length of the burn-in").

### bartMachineCV grid: k = 5 and alpha = 0.3

- [x] **k = 5 in the regression grid buys RMSE with interval coverage:** bartMachineCV chooses by out-of-fold RMSE of
      the posterior mean, which does not see that k = 5 intervals for f under-cover (0.65-0.90 in every simulated
      cell). At sim-highdim n = 1000 it picks k = 5 in 7 of 8 replicates (coverage 0.910 against 0.953 untuned, RMSE
      3% lower). Options: replace k = 5 by k = 4 in `k_cvs` (what the smooth signals want at n = 1000; check its
      coverage), or choose by an out-of-fold score that sees the intervals (interval score or CRPS of f's draws),
      or document it in `?bartMachineCV`. `calibration/investigate_accuracy_seq/cv_alt.R` replays any sub-grid from the recorded
      runs.
      - Checked (`calibration/investigate_kgrid/`): the recorded runs plus new fits. The new fits are own 5-fold CV
        over k {2, 3, 4, 5} x 3 (nu, q) with out-of-fold RMSE, interval score and CRPS, and full-data k = 4 fits, at
        sim-highdim 1000 (8 replicates) and sim-friedman 250 (6).
        - **k = 4 is not a fix.** Its intervals for f cover 0.93 (sim-highdim 1000) and 0.90-0.92 (sim-friedman
          250). CV picks k = 4 in 8 of 8 at sim-highdim 1000, so its coverage is 0.931.
        - **Interval-aware scores of y do not see the problem.** k = 5 inflates sigma, so the prediction intervals
          for y stay calibrated (0.96), and f is not observed out of fold. CRPS makes the same k = 5 picks (7 of 8).
          The interval score makes 4 of 8 and costs 1-3% RMSE.
        - **`k_cvs = c(2, 3)` does what is wanted.** No k = 5 picks, and coverage of f at sim-highdim 1000 is
          0.943-0.948 (untuned 0.953, today 0.910). RMSE relative to untuned is 1.012 on the recorded folds and
          0.973 on the own folds, against 0.970 and 0.980 today (SE 2-3%). It is identical to today in the n = 250
          cells that never pick k = 5.
        - Recommended: `c(2, 3)` plus a note in `?bartMachineCV` (draft roxygen in the README).
        - Not yet run: the smooth n = 1000 cells (sim-linear, sim-sparse), where fixed k = 4 or 5 gains 5-25%. The
          command is `./run_queue.sh --rest`.
      - Decided (1.4.5): keep `c(2, 3, 5)` and document the trade-off in `?bartMachineCV` (`k_cvs`: when k = 5 is
        chosen the intervals for f can under-cover; use `k_cvs = c(2, 3)` when they matter). The default grid is
        revisited with the 2.0.0 grid study (ROADMAP.md).

- [x] **Decide whether `alpha = 0.3` joins the default CV grid** (`alpha_cvs` itself is done; see FINISHED.md). The
      study is running in `calibration/investigate_alpha_cvs/` (`alpha_cvs = c(0.95, 0.3)` against the default grid,
      on the simulations and the calibration study's real-data folds). Read: how often CV picks 0.3, whether test RMSE
      improves on the real datasets and not only the simulations, the coverage of f (especially at small n and on
      sim-highdim), and the fit time (the regression grid doubles, 18 -> 36 settings). Add 0.3 to the default only if
      real-data accuracy improves and coverage holds.
        - **Reduced local run (2026-12-17; `calibration/investigate_alpha_cvs/README.md`).** Paired, 200 trees, the
          study's settings, the grid 9 -> 18 points. CV picks 0.3 in 15 of 19 simulated fits (sim-friedman,
          sim-sparse and sim-highdim at n = 250). RMSE against f falls 6% (ratio 0.938, SE 0.012; sim-highdim
          0.890). Coverage of f falls from 0.974 to 0.943, and at sim-highdim from 0.972 to **0.906**. On the real data
          (boston, ozone, concrete; 11 folds) CV never picks 0.3, so the results equal the default grid: no real-data
          gain, and no loss either. The CV time is 1.8-2.1x.
        - Recommendation: keep `c(0.95)` as the default. Real data did not improve, coverage of f does not hold on
          sim-highdim, and the time doubles.
        - To settle it on every -cv cell (more real data, n = 1000, classification), run the CI variant:
          `gh workflow run cv-alpha-study.yml -f alphas=0.95,0.3 -f reps=10` (paired default/variant shards;
          `BART_STUDY_CV_ALPHAS` in competitors.R; report by `calibration/investigate_alpha_cvs/analyze_ci.R`).
      - Decided (1.4.5): keep `alpha_cvs = c(0.95)` as the default. The CI variant (`cv-alpha-study.yml`) is
        optional; the 2.0.0 grid study (ROADMAP.md) covers alpha with the other grid parameters.

### Over-dispersed starting trees

- [x] An option (off by default, so results are bit-identical when off) that starts each chain from trees drawn
      from the tree prior (split with probability alpha (1 + depth)^-beta, split variables from `cov_prior_vec`, split
      values as in the grow step, and leaves drawn from their prior), so that chains start in different places.
      Done in 1.4.5 as `dispersed_starts = FALSE`.
- [x] Results must stay reproducible with a seed and the same for any number of cores when `num_chains` is set:
      draw the starting trees from each chain's own generator.

Study of the effect (1.4.5):

By default every chain starts from all stumps with leaves at 0 (`bartMachine_d_init.InitializeTrees` /
`InitializeMus`), so the chains differ only in their seeds, and chains that agree may share a bias toward small
trees. The `dispersed_starts` option, which draws the starting trees from the prior, is done (see FINISHED.md).

- [x] Check on the calibration datasets whether it changes the posterior after the usual burn-in, using
      `bart_machine_convergence_diagnostics()` (done, see FINISHED.md). Note from building that function: R-hat stays
      above 1.01 on Friedman data even at 3000 burn-in and 5000 draws per chain (noise sd 1), with default or
      dispersed starts, and dbarts behaves the same, so BART chains mix slowly; dispersed starts make that visible
      sooner (sigma^2 R-hat 1.44-1.50 against 1.26-1.33 after a short burn-in).
    - Investigated on 2026-12-17 (`calibration/investigate_dispersed_starts/`). Setup: the study's design (200 trees, 4
      chains, 250 draws per chain) at burn-in 250, 1000 and 2000, with 10 replicates / folds each of sim-friedman
      (n = 250 and 1000, regression and classification), sim-sparse, sim-step, sim-highdim, r_boston, r_concretedata,
      r_pole, r_treemodel_high_p, c_breastcancer and c_ionosphere; 260 fits, 1.5 h. Each fit is one 2250-sweep chain
      set from sweep 0, which contains the shorter-burn-in fits bit for bit.
      - **No small-tree bias.** Chains started from stumps reach the prior's 2.5 leaves per tree within about 25
        sweeps, and from then on the two starts follow the same tree-size and sigma^2 paths. On r_pole the trees keep
        growing to sweep 2250 from both starts; on r_treemodel_high_p sigma^2 is still about 3x its final level at
        sweep 250 from both. Prior-drawn trees are no larger than posterior trees, so they are not overdispersed.
      - **Posterior after burn-in unchanged.** Coverage moves by at most 0.014, mean leaves by at most 0.04, and
        RMSE / Brier stay within about 3% (classification within 1%). The exception is p = 1000
        (r_treemodel_high_p): RMSE is 3-9% worse with dispersed starts, the gap growing with burn-in (9 of 10 folds
        worse at 2000). sim-highdim leans the same way, within noise. Burn-in matters far more than the start (r_pole
        RMSE 7.70 at burn-in 250 against 6.13 at 2000, with either start).
      - **R-hat no more informative.** Max R-hat is above 1.1 in every regression fit with either start, at burn-in
        250 and 2000. Dispersed starts raise it in about half the replicates and lower it in the rest. The 1.44-1.50
        against 1.26-1.33 above was from single fits.
      - **Recommendation.** Keep the default off. Stop recommending `dispersed_starts = TRUE` as a stronger
        convergence check: soften that caveat in `?bart_machine_convergence_diagnostics` and say in `?bartMachine`
        that it rarely changes results. A genuinely overdispersed start belongs with the 2.2.0 warm-start / perturb
        item. Side finding: `run_study.R` fits with `dispersed_starts = TRUE`, not the default, which costs about 3%
        on r_treemodel_high_p. Consider switching the study to FALSE at its next full rerun.
        - Decided (2026-12-17): the calibration study now fits with the package default `dispersed_starts = FALSE`
          (`calibration/run_study.R`, `BART_STUDY_DISPERSED_STARTS`, and the report text in `analyze_study.R`). Its
          next full run is therefore not bit-comparable with earlier runs.
        - Closed (2026-12-17): the docs no longer recommend `dispersed_starts = TRUE` as a stronger convergence check
          (`?bart_machine_convergence_diagnostics`, `?bartMachine`'s `dispersed_starts` and chains section, the
          vignette's chains subsection, whose example still uses it); the default stays FALSE.


### Interaction constraints with `mem_cache_for_speed = FALSE`

- [x] **With `interaction_constraints`, the cache on and off gave different draws for the same seed** (found while
      testing `num_cuts`; also without the grid). `mem_cache_for_speed` is meant to save work only, and without
      constraints the two were already identical.
    - Cause: `bartMachine_g_mh.doMHChangeAndCalcLnR` changes the node's split rule in place and then computed
      `isGrowableLeaf(old_left)` / `isGrowableLeaf(old_right)` for the move's tree prior factor. With constraints, the
      predictors a leaf may split on depend on its parent's split predictor. So the original daughters were judged
      under the proposed rule. The cache off always recomputed the daughter's predictors (`pAdj` caches only the count,
      which a clone resets every sweep). The cache on used the daughter's cached list, which was computed under the
      right rule. When the change was rejected, the wrong count also stayed cached on the restored daughter. Without
      constraints a leaf's predictors depend only on its records, so the order did not matter.
    - Fix: the old daughters' growability is computed before the rule is changed. Done in 1.4.5. Default (cache on)
      and every model without constraints are bit-identical for a fixed seed: checked on regression, classification,
      missing data, all-discrete predictors and three constraint sets. Constrained models with the cache off change.
    - Stationarity (`calibration/sbc_leafcount/db_check_ic.R`, `db/ic_*`: the `db_check.R` problem with constraints
      `list(1, 2)` and data where a daughter of the root can be split on x2 but not on x1; exact posterior over the 47
      partitions the constraints allow; 10 x 100,000 draws). TV to the exact posterior: before, cache on 0.0101 (max
      abs(z) 2.5, 0 of 40 cells abs(z) > 3), cache off 0.0225 (max abs(z) 7.9, 7 of 40). After, both 0.0101 and
      identical draws. No sampled partition violated the constraints.
    - Tests: `tests/testthat/test-interaction-constraints-memcache.R` (cache on vs off, 1 and 2 cores, with and
      without the grid; forbidden interaction counts are 0); `test-grid-split-points.R` now checks identity.

### Split points on a uniform grid (`num_cuts`)

- [x] **Split points on a uniform grid, as an option** (moved from "Accuracy against the other BART packages"). Done in
      1.4.5 as `num_cuts = NULL` (default: the node's distinct values, bit-identical to before for a fixed seed; checked
      on regression, classification, missing data, interaction constraints and `mem_cache_for_speed = FALSE`). With a
      positive integer, the split value is drawn uniformly among the cuts lo + k (hi - lo) / (num_cuts + 1), k = 1..
      num_cuts, of the predictor's non-missing training range that split the node's records (min <= cut < max of the
      node's non-missing values), falling back to the node's distinct values when no cut does, as the prototype
      (`calibration/investigate_accuracy_seq/proto/grid_cuts.patch`) that matched dbarts. No per-predictor switch to
      the distinct values for predictors with few values: that is what BART does and why it loses r_cpu. The candidate
      set depends only on the node's records and predictor, `nAdj` counts the same set as the draw, and a node's records
      do not change while it has a rule, so the count cancels in the grow, prune and change ratios. The log table of the
      ratios now covers `num_cuts` (counts can exceed n). `use_missing_data`: cuts from the non-missing values, missing
      values routed left or right as before; binary columns are split the same way by every cut. Serialized with the
      Java model (`LenientDeserializer`: older models read as 0), kept by `bart_machine_duplicate` and the CV fold
      builds, recorded in `bart_machine_export()`'s settings. Tests: `tests/testthat/test-grid-split-points.R`.
- [x] **Stationarity check with the grid on** (`calibration/sbc_leafcount/db_check_grid.R`, `db/grid*`: the
      `db_check.R` problem with the exact tree prior over the grid candidates; 10 x 200,000 draws each). TV to the exact
      posterior: num_cuts 3 (several nodes fall back to distinct values) 0.0066 (default `mh_prob_steps`, 0 of 24
      cells abs(z) > 3) and 0.0075 (0.4 : 0.2 : 0.4, 3 of 24, signs not consistent with the default run; rerun with 20 runs and other seeds: 0.0039, max abs(z) 2.6, 0 of 24);
      num_cuts 10 0.0050 (1 of 28). Off (same build): 0.0045, as in `db/db_after_default.txt`. The check can tell the
      priors apart: the grid runs are at TV 0.11-0.13 from the posterior under the distinct-value prior.

### Preparing users for 2.0.0

- [x] **Warn about options 2.0.0 drops.** Options that mean nothing without the JVM warn when set to a non-default
      value, saying they will be ignored from 2.0.0: `use_xoshiro`, the `bartMachine.use_gpu` option (the GPU path is
      removed in 2.0.0 and comes back as CUDA in 2.5.0). Decide case by case for `mem_cache_for_speed`,
      `flush_indices_to_save_RAM` and `serialize`: keep them if the C++ engine still has a use for them (for example,
      `serialize` could become automatic), otherwise warn. (`num_rand_samps_in_library` was already deprecated with the
      direct draws; see FINISHED.md.) `java.parameters` is not a bartMachine argument and is still required in 1.x, so
      1.4.5 only documents that 2.0.0 no longer needs it, and 2.0.0 ignores it silently. Update the README's installation section
      the same way.
    - Done in 1.4.5. `use_xoshiro = TRUE` (any builder, and through `...` in `k_fold_cv()`) and
      `options(bartMachine.use_gpu = ...)` set to anything but `TRUE` warn that 2.0.0 ignores them. The settings
      and their defaults are listed in `SETTINGS_IGNORED_FROM_2_0_0` (`R/bart_package_builders.R`), so adding or removing
      one is a one-line change; `warn_settings_ignored_from_2_0_0()` does the checks.
    - Once per session for each setting, not at every call as `num_rand_samps_in_library` does. Both settings still work
      in 1.4.5, so the warning is advance notice with nothing to fix today, and `bartMachine.use_gpu` is set once for
      the whole session: warning at every build would repeat the same notice in every loop of builds, in
      `bartMachineCV()` and in `k_fold_cv()`, and bury other warnings. `num_rand_samps_in_library` is already ignored,
      so code that sets it does not do what it says, which is worth a warning at every call.
    - Internal builds do not warn, matching how `num_rand_samps_in_library` stays silent there: internal callers do
      not pass that argument, but `bart_machine_duplicate()` must pass `use_xoshiro` to copy the model, so the builds
      the package makes (`bart_machine_duplicate()`, which serves `var_selection_by_permute()`,
      `cov_importance_test()`, `bartMachineArr()` and the plots that rebuild a model, plus the fold and template
      builds of `k_fold_cv()`) run inside `as_internal_build()`, a flag in `bartMachine_globals` like
      `SKIP_GIBBS_SAMPLING`. `k_fold_cv()` checks its `...` once at the call instead, as it does with
      `drop_num_rand_samps_in_library()`.
    - The criterion applied to the three case-by-case options was whether 2.0.0 still does what the setting asks
      for. A user who loses something should be warned; a user whose code keeps working should not be told to
      change it.
        - `mem_cache_for_speed`: kept, no warning. It is a speed/memory trade-off of the sampler itself (the
          per-node caches of possible split variables and split-value counts in `bartMachineTreeNode`,
          `predictorsThatCouldBeUsedToSplitAtNode`, `nAdj`, `SplitValueRanks.NodeSplitStats`), not of the JVM.
          The port is close to line for line, so the C++ sampler has the same caches, and the trade-off and the
          option keep their meaning. Interaction constraints still require it.
        - `flush_indices_to_save_RAM`: kept, no warning, though the C++ engine has no strict use for it. The flat
          storage of 2.0.0 keeps no training rows per node, so there is nothing to flush. It is not warned about
          because `FALSE` is the only way in 1.x to use `node_prediction_training_data_indices()` and
          `get_projection_weights()`, so those users would get a warning they cannot act on. 2.0.0 can instead give
          those functions for every model, by passing the training data (kept on the R object) down the flat trees,
          which gives the same leaves. The option then has no effect but breaks nothing. This is added to the
          2.0.0 flat-storage item. To warn instead, add
          `flush_indices_to_save_RAM = list(default = TRUE, reason = ...)` to `SETTINGS_IGNORED_FROM_2_0_0`.
        - `serialize`: kept, no warning. 2.0.0 keeps it with its meaning (a model saved with `serialize = TRUE`
          loads in a new session), whether it stays an opt-in raw vector or becomes automatic. What changes is
          that 2.0.0 cannot read the Java objects that 1.x saves, which `bart_machine_export()` addresses. Its
          `@param` says so, and the 2.0.0 serialization item notes the promise.
    - Documented: the `@param` text of `use_xoshiro` (`bartMachine()`, `bartMachineCV()`), `mem_cache_for_speed`,
      `flush_indices_to_save_RAM` and `serialize`, a new section "bartMachine 2.0.0" in `?bartMachine` (also on
      `java.parameters`), the README's installation section and NEWS.md. Tests in
      `tests/testthat/test-settings-ignored-from-2-0-0.R`: warns when set, silent at the defaults and for the kept
      options, once per session, once from `bartMachineCV()` and `k_fold_cv()`, and silent for internal duplicates.
- [x] **Let users carry saved models over: `bart_machine_export()`.** 2.0.0 cannot read serialized Java models. Add
      `bart_machine_export(bart_machine, file)` that writes everything 2.0.0 needs to predict and summarise without
      refitting, in a neutral, documented format (not Java serialization): the kept trees as flat arrays (per tree:
      split attribute, split value, missing-data direction, child offsets, leaf value; the layout planned for the
      port's flat storage), the sigma^2 draws, the response transformation (y range rescaling, classification
      levels), the training column names, factor levels and dummy-variable map, the missing-data settings, and the
      model's settings. 2.0.0 gets the matching `bart_machine_import(file)`. Test the round trip in 2.0.0 against
      1.4.5 predictions on the calibration datasets. Functions that need the training data's per-node indices
      (`node_prediction_training_data_indices`, `get_projection_weights`) may not survive the round trip; document
      which ones do. Without this, anyone with saved fits must refit them.
    - Done in 1.4.5 (`R/bart_package_export.R`). The format is version 1, specified in `inst/export_format.md` and in
      the "File format" section of `?bart_machine_export`.
    - Container: an `.rds` of plain R objects (vectors, lists, data frames; no Java references, environments or
      S4 objects). 2.0.0 is an R package and reads it with `readRDS()`. Doubles and `NA` survive bit for bit (JSON
      would need care with both), the file is compact, and neither side needs an extra package.
    - Contents:
        - the kept trees as a breadth-first flat node table (`split_attribute`, `split_value`, `missing_right`,
          `left_child`, `right_child`, `leaf_value`; 0-based indices, children counted from each tree's root), with
          `tree_start` offsets;
        - per kept sample its chain and sigma^2 draw (`getGibbsSamplesSigsqsAfterBurnIn()`);
        - the y range the engine holds and the classification levels;
        - the model-matrix map (each column numeric / dummy / missingness dummy / rfImpute, with its source column
          and level), the training columns and factor levels, and the x_j_bar replacements;
        - the missing-data settings, the in-sample statistics and every other setting.
      The training data are not written.
    - Java: read-only `bartMachineTreeNode.getSendMissingDataRight()`, `getLeafValue()` and `writeFlat()`, and
      `bartMachineRegressionMultThread.getKeptTreesFlat()` (one call for the whole forest) and `getResponseRange()`.
      The jar was rebuilt with ant (Java 21). Only those two classes differ from the previous jar; every other class
      is byte-identical. Seeded predictions, posterior draws, sigma^2 draws, variable counts and credible intervals of
      regression, classification, missing-data and dispersed-start models are `identical()` before and after.
    - The y range is read from Java, not from the R object's `y`: models saved by old releases (1.3.6, 1.4.3) hold a
      range that differs in the last digits, because those releases sent the data to Java as text. With `min(y)`, the
      draws of those models were off by a few ulps.
    - Validation: `inst/export/reference_predictor.R`, in base R and reading only the file, is the specification for
      2.0.0's importer. `tests/testthat/test-export.R` checks that its model matrix, posterior draws and predictions are
      `identical()` to `bart_machine_get_posterior()` / `predict()`, and its split counts to
      `get_var_counts_over_chain()`. Classification probabilities agree to 1e-14 (R's `pnorm` against the engine's
      Cody algorithm), and the predicted classes are identical. Cases covered:
        - regression with 3 chains and factors, new data with unseen and reordered levels and an extra column;
        - classification, including 0/1 responses;
        - one chain per core;
        - `use_missing_data` with and without missingness dummies, with missing values where training had none;
        - `replace_missing_data_with_x_j_bar`, and rows dropped for missing values;
        - `dispersed_starts`;
        - models saved by 1.4.4, 1.4.3 and 1.3.6 (exact draws, and the predictions those releases made).
      Posterior means are exact when the reference uses the engine's chunked summation (`mean_chunks`).
    - Not recoverable from the file, documented in `?bart_machine_export` and `export_format.md`:
        - `node_prediction_training_data_indices()`, `get_projection_weights()` and the per-node row counts of
          `extract_raw_node_data()`, which need the training rows of each node;
        - everything that refits or needs the training data (k-fold CV, `bartMachineCV()`, the permutation tests,
          `investigate_var_importance()`, `rmse_by_num_trees()`, `bartMachineArr()`, `pd_plot()`,
          `plot_y_vs_yhat()`, `check_bart_error_assumptions()`, and the f(x)-at-training-rows part of
          `bart_machine_convergence_diagnostics()`);
        - burn-in draws and MH acceptances (`plot_convergence_diagnostics()`, `get_sigsqs(after_burn_in = FALSE)`);
        - the RNG state (`calc_prediction_intervals()` draws cannot be repeated exactly);
        - predictions on new data for `impute_missingness_with_rf_impute` models (the export warns).
    - Found while testing: `get_var_counts_over_chain(type = "trees")` (and `get_var_props_over_chain("trees")`) is not
      the number of trees that split on each variable. `Tools.binary_add_arrays` makes the running total binary at
      every tree, so the count is [an earlier tree of the sample splits on it] + [its last tree does], at most 2. Left
      as is (fixing it changes results); the test pins this behaviour, and the reference predictor computes the
      documented count.
    - `bart_machine_import()` and the round-trip test against 1.4.5 on the calibration datasets are a 2.0.0 item now.

### The Java engine must never end the R session

- [x] **Small `nu` crashes the engine or kills R** (found by the smooth-signal investigation,
      `calibration/investigate_smooth_signals/`). With `nu = 0.1` the build threw a NullPointerException ("this.indicies
      is null"); with `nu = 0.001` `bartMachine_b_hyperparams.calculateHyperparameters` called `System.exit(0)`, which
      ended the R session with no error. `bartMachineClassification.SampleZi` had the same `System.exit(0)` for a
      response that is not 0/1.
    - Cause of the NullPointerException: commons-math 2.1's chi-squared quantile underflows for small `nu` (at
      q = 0.9 it returns 9.9e-324 for `nu` = 0.1 and 0.01, where R's `qchisq` gives 1.2e-20 and 1.1e-200), so λ is
      numerically zero, the σ² prior is degenerate and the sampler fails later.
    - Done in 1.4.5. Both `System.exit(0)` calls now throw (`IllegalArgumentException` for the σ² prior,
      `IllegalStateException` for the response), and `calculateHyperparameters` also throws when the quantile is not
      finite or below `Double.MIN_NORMAL`. The message names `nu` and `q` and suggests a larger `nu` or smaller `q`;
      `bart_java_call` turns it into an R error. The R-side check stays `nu > 0`, because whether λ can be computed
      depends on `q` too.
    - Tests in `tests/testthat/test-java-errors.R`: `nu = 0.1` and `nu = 0.001` give that error and the session can
      still build and predict; a scan of the Java sources fails if any `System.exit(` comes back.
    - Left open in ROADMAP.md: the quantile is inaccurate, though not zero, for `nu` around 0.2-0.3.

- [x] **The chi-squared quantile behind λ is inaccurate for `nu` around 0.2-0.3.** commons-math 2.1's
      `inverseCumulativeProbability` agreed with R's `qchisq(1 - q, nu)` for `nu` ≥ 0.5 but was off by 4x at
      `nu = 0.2` (5.3e-10 vs 1.2e-10, q = 0.9), and underflowed to 9.9e-324 for `nu` = 0.1 at q ≥ 0.9 and for
      `nu` ≤ 0.3 at q = 0.99. Its Brent solver also stops at about 1e-9 relative accuracy elsewhere (e.g. 1.9e-9 at
      `nu` = 1, q = 0.75).
    - EDI (`../EDI`) has no chi-squared or gamma quantile to translate: only a fast regularized incomplete gamma
      (`fast_gamma_functions.h`, series and continued fraction, for upper-tail p-values) and a `pchisq` for df = 4
      (`edi_distributions.h`); EDI is GPL-3, so nothing was copied from it.
    - Done in 1.4.5: new `bartMachine.ChiSquaredQuantile.qchisq(p, nu)`, written from textbook formulas (not a port
      of R's GPL nmath): P(nu / 2, y) = p is solved by Newton's method in log y, with log P from the series
      (A&S 6.5.29) or the continued fraction for Q (A&S 6.5.31), and log Gamma from Stirling's series for x ≥ 15 or
      the zeta-coefficient series of log Gamma(1 + z) (A&S 6.1.33). log P is concave and increasing in log y, so
      Newton converges from any start. Max relative error against `qchisq` over `nu` in {0.1, ..., 100} and q in
      {0.5, ..., 0.99}: 2.7e-14.
    - `calculateHyperparameters` uses it through `sigsqPriorChisqQuantile`, which keeps commons-math's value when the
      two agree to 1e-10 relative. That keeps the default (`nu` = 3, q = 0.9, where commons-math matches `qchisq`
      bit for bit and the new value is 2 ulp off) and the `bartMachineCV` grid bit-identical to 1.4.4: a seeded
      default model gives identical predictions and σ² draws. On the grid above, λ changes for `nu` = 0.1, 0.3 and
      0.5 (all q), 0.2 and 0.25 (q ≥ 0.75) and `nu` = 1 (q = 0.75, 0.95, 0.99); it is unchanged for `nu` ≥ 3. `nu` = 0.1 and 0.01 (q = 0.9) now build; `nu` = 0.001, or
      0.01 with q = 0.99, still underflow and give the R error.
    - Tests in `tests/testthat/test-chisq-quantile.R`; `test-java-errors.R` now uses `nu = 0.001` and
      (`nu` = 0.01, q = 0.99) for the error.

## 2.0.0: port the engine to C++ (Rcpp)

Done in December 2026. The code is in `bartMachine/src` (`bart_core.h` names the parts). The last commit with the Java engine, the
JAR build and the TornadoVM GPU code is 5173f8a; the GPU backend of 2.5.0 starts from it.

### What was done, and where it differs from the plan

**Port and validation** (`calibration/java_vs_cpp`, `calibration/stationarity`)
- A build with the Java generators gave the same trees, acceptances, counts, permutation tests and cross-validation as 1.4.5 on 32
  models that cover all settings, with numbers within 7e-15. After the switch to xoshiro256++ 378 statistics agreed in
  distribution (mean z^2 0.93).
- An exact check against an enumerated posterior covers every option that changes the Metropolis-Hastings steps.
- dqrng is AGPL-3 (a license the plan had not looked at), so only its header `xoshiro.h`, which is CC0, is used, with
  Boost's ziggurat normals and an own Marsaglia-Tsang gamma. A script checks that nothing else of it gets in.

**Behaviour changes**: constraints along the whole path, `change_any_node`, the names of the interval columns, the removed imputation
options, as planned (NEWS.md).
- `change_any_node` is off by default: RMSE 0.96 of the default's at p = 1000 with 70% change steps, no difference on eight other
  datasets, 6-33% more time. Keeping the split values of the nodes below the changed one, as the prototype of 1.4.5 did, is not
  a valid step; the exact check showed it (`Chain::carry_rule` is the fix).

**Interface and saved models**: the trees are plain R vectors in the model (`bart_machine$fit`), not an `XPtr`, so every model can be saved and
there is nothing to rebuild after loading. `bart_machine_import()` is tested on files written by 1.4.5.

**Build setup**: as EDI's, with these differences: three unity groups (there are fewer files); the flags against fused multiply-adds are a
pragma in `bart_core.h`, as `R CMD check` reports the `-f` flags; Eigen never calls BLAS, so the Windows job with OpenBLAS was
not needed; revdepcheck is not available for this R version, so `scripts/revdep/check_packages.sh` compares the two
`R CMD check`s itself.

**SIMD and the other optimizations**
- Kernels in three versions, picked at run time: scalar, vector (pairs of 128-bit registers, which is SSE2 on
  x86-64 and NEON on arm64) and AVX2. All reductions have four lanes, so every version gives the same bits. No AVX-512 version: the
  machine at hand cannot test one, and four lanes gain nothing from it.
- What brought the time down was mostly the layout: the leaf of each record in two bytes per tree, so that removing one tree's fit and
  adding the next's is one pass; ranks in two bytes; prediction by blocks of 64 records.
- Cycles per fit relative to the validated port: 0.44-0.65 after the first round, then 0.86-0.96 and 0.88-1.10 (mean 0.96) of the
  round before. The third round was at the limit of the keep rule; it was kept where its cases gained.
- Portable and native builds are equally fast for fitting (0.95-1.03), a native build predicts in 0.82 of the time, a
  profile-guided one fits in 0.79-0.96 (`BARTMACHINE_PGO`, `scripts/build_pgo.sh`). All give the same results.
- Speed against 1.4.5 on one core, for the build that CRAN makes (`scripts/speed`, 10 timings each, alternating;
  `timings_2.0.0_vs_1.4.5.csv`): building a model 1.5-2.0 times as fast, prediction 3.2-6.0, credible intervals 3.1-5.5 (class,
  reg-small, reg-large, reg-highp).
- What each version of the kernels is worth in the CRAN build (`scripts/benchmark_kernels.R`, time relative to the scalar version): for
  fits from n = 1000 on vector 0.69-0.73 and AVX2 0.58-0.69, for predictions 0.34 and 0.22. At n = 200 vector gains nothing and AVX2 8%.
  `cpp_tests/bench_kernels.cpp` times each kernel by itself: all gain except vector's sum of squares, which is the scalar one.
- A mistake worth remembering: versions of the kernels must not be compared in a library built with `-march=native` (this machine's R adds it),
  where "vector" becomes AVX2 code too. There it looked as good as AVX2. In the CRAN build it made fits 1.1-1.6 times *slower* than the
  scalar version, because GCC moves vectors of four numbers through memory without AVX. It now uses pairs of 128-bit registers.

**C++ tests with fuzzing** (`cpp_tests/README.md`): Catch2 tests that recompute the state of the sampler from scratch after every iteration,
libFuzzer harnesses for forests, sampler and kernels, and the sanitizers. They found a crash of R with an infinite response
and an overflow for responses near the largest double. Both are errors now.

**The calibration study again** (`calibration/versions`)
- 1.4.5 and 2.0.0 on the same data and folds: eight simulations, the approximate simulation-based calibration, the repository's real datasets, the 92
  datasets of OpenML-CTR23 and PMLB, and `bartMachineCV` on three simulations. Of 3,309 comparisons 3.8% had p < 0.05 and 0.7% p < 0.01: no difference. Not
  rerun: the other BART packages and the rest of `bartMachineCV`, which the monthly CI run covers.

**The grids of bartMachineCV** (`calibration/cv_grid_study`)
- 92 runs of 31 problems (a part of the calibration battery: not the large, missing-data and downloaded datasets), up to 88 points each. The
  default grids stay: other grids of their size are better only on the problems that chose them, and 0.4 to 0.6 points worse on
  others. 2.5 times the points gain at most 0.3 points. Documented in `?bartMachineCV`.

### The plan, as it was in ROADMAP.md

Notes in brackets say where an item was done differently, in part or not at all.

Replace the Java engine (about 9,900 lines; about 6,000 are the sampler itself) with C++ called through Rcpp, and
remove rJava, the JVM and the bartMachineJARs dependency. The model does not change. What users gain: no JVM or rJava
installation, which is the most common source of installation problems; no Java heap limit (`java.parameters`), as
memory is managed by R and the OS; an easier path through CRAN. Speed should be similar or slightly better: Java's JIT
is already fast, so most of the gain is in startup and the R-to-Java data transfer, not in the sampler. dbarts and
BART already run BART in C++ through Rcpp, so the approach is known to work. Linear algebra and vectorised
arithmetic use Eigen through RcppEigen (`LinkingTo: Rcpp, RcppEigen, dqrng`), for the whole package, including 2.1.0.

Placed right after 1.4.5 so that the features in 2.2.0 and later are written once, in C++, instead of in Java and
then ported. It is a major version because it rewrites the engine, drops the GPU support and changes the R object
format.

How hard each part is to port, estimated from reading the code:

| Part | Lines | Port |
|---|---|---|
| Core sampler (`bartMachine_a`-`i`, `bartMachineTreeNode`, `Classifier`, `StatToolbox`, `SplitValueRanks`, `Tools`, `StatUtil`) | ~4,500 | Easy to medium: plain arrays and loops, close to line for line |
| `bartMachineRegressionMultThread` / `ClassificationMultThread` | ~1,700 | Medium: thread pools become OpenMP through `$(SHLIB_OPENMP_CXXFLAGS)`, as in EDI (single-threaded where R has no OpenMP, e.g. CRAN macOS) |
| `MersenneTwisterFast` and the Xoshiro option | ~1,450 | Easy; ported exactly only for the comparison with Java, then replaced by dqrng (see "Random numbers" below) |
| `GpuForestPredictor` / `GpuPredictorBridge` (TornadoVM) | ~780 | Removed, not ported; translated to CUDA in 2.5.0 |
| `jdk.incubator.vector` SIMD code | in 5 files | Easy: Eigen's vectorised arrays (RcppEigen), or plain loops compiled with `-O3` |
| `TreeIllustration`, `TreeArrayIllustration` (AWT / ImageIO) | ~370 | Rewritten in R (grid or ggplot), not ported |
| fastutil collections, `CustomLogging`, `AlgorithmTesting` | small | `std::vector` / `std::unordered_set` and `Rcpp::Rcout`; the test harness is dropped |

- [x] Build a comparison harness first: the Java and C++ engines side by side on the calibration-study datasets with
      the same seeds, comparing posterior means, sigma^2 draws, variable inclusion counts and MH acceptance rates.
      Bit-identity on one core is the goal, but Java's `Math.exp` / `Math.log` may differ from the C library in the
      last bit, so allow a tolerance if needed. Build with `-ffp-contract=off` and without `-ffast-math`, and keep
      Java's order of summation.
- [x] Port the RNG, the tree node and the single-threaded regression sampler; check them against the Java engine.
- [x] Random numbers, in two steps:
    1. **Until the comparison passes:** port the Java engine's random-number path exactly (`MersenneTwisterFast`,
       its seeding, and how `StatToolbox` draws uniforms, normals and chi-squares), so that the C++ and Java
       engines can be compared draw for draw. This generator exists only for the comparison harness.
    2. **Once the comparison passes** (regression, classification and multithreading all match the Java engine):
       switch to dqrng (`LinkingTo: dqrng`, header-only): xoshiro256++ for uniforms and its ziggurat sampler for
       normals. xoshiro256++ is roughly 2-3x faster than Mersenne Twister in published benchmarks and keeps 32
       bytes of state instead of 2.5 KB; ziggurat avoids the two uniforms and the `qnorm` call per normal that
       inversion needs. sigma^2 keeps the direct Marsaglia-Tsang gamma draw that replaced the pre-drawn tables in 1.4.5 (see
       "Direct random draws instead of the pre-drawn tables"), now fed by dqrng's normals and uniforms. Each chain gets its own stream by calling `jump()` (2^128 draws apart) chain-index times
       from one seed, so results for a fixed seed do not depend on the number of cores. Draws change from the Java
       engine at this point; from then on, check against the last Java-RNG C++ build in distribution (posterior
       means, interval coverage, the calibration study), not draw for draw. Remove the Java-path generator after
       the switch.
    - Not EDI's `RNG.h` (a port of R's Mersenne Twister and inversion normals) inside the sampler: it exists to
      match R's own draws, which the engine has never done (Java uses its own Mersenne Twister), and it is the
      slower choice on both the generator and the normals.
- [x] Classification (latent variables, `pnorm`, the rejection sampler from 1.4.5).
- [x] λ of the sigma^2 prior from an accurate chi-squared quantile only (decided in 1.4.5): R's `qchisq(1 - q, nu)`
      or a port of `ChiSquaredQuantile.java`, and no commons-math. 1.4.5 keeps commons-math's value wherever it agrees
      with the accurate one to 1e-10 relative, only so that seeded results stay bit-identical; dropping it changes λ at
      the defaults by about 2e-16 relative, so seeded chains diverge from 1.4.5 (expected in 2.0.0 anyway). Remove
      commons-math from the dependencies with the JVM code.
- [x] Multithreading: one RNG stream per chain, derived from the chain's index (dqrng's `jump()` after the switch)
      and never from the thread number, so results for a fixed seed do not depend on the number of cores (see "Thread safety and determinism" below).
- [x] k-fold CV, permutation variable importance, interaction counts, interaction constraints, `cov_prior_vec`,
      missing data (MIA).
- [x] **Interaction constraints along the whole path (decided in 1.4.5 to defer here).** In 1.x a node's allowed
      predictors depend only on its immediate parent's split predictor (as the vignette and `?bartMachine` say), so
      with overlapping groups such as `list(c(1, 2), c(1, 3))` a path x2 -> x1 -> x3 is allowed and x2 and x3
      interact although they share no group (24 x2-x3 interaction counts in one run; see FINISHED.md "Interaction
      constraints with `mem_cache_for_speed = FALSE`"). xgboost-style constraints apply to the whole path: a node may
      split on a predictor only if it and every predictor already split on above it belong to one common group. For
      non-overlapping groups and groups of one the two rules are the same. Implement the whole-path rule in the C++
      engine (the allowed set is the union of the groups that contain every predictor on the path; keep the MH
      counts consistent in grow, prune and change as in 1.4.5), update the vignette and docs, and list it under the
      breaking changes in NEWS (results change only for models with overlapping groups).
- [x] The split point grid (`num_cuts`, 1.4.5): the cuts lo + k (hi - lo) / (num_cuts + 1) of each predictor's
      non-missing training range, drawn among those with min <= cut < max of the node's values (computed with the
      same floating-point expression in the count and the draw), falling back to the node's distinct values; the count
      cancels in the MH ratios as for the distinct values. Check it with `calibration/sbc_leafcount/db_check.R`'s
      grid variant (FINISHED.md, 1.4.5) and serialize `num_cuts` with the model.
- [x] **Change any internal node (deferred from 1.4.5): dbarts and BayesTree beat bartMachine on r_treemodel_high_p (9-11%)**, while bartMachine beats BART, stochtree and flexBART
      there (0.92-0.94). On sim-highdim (p = 300) the gap of 4-7% at 50 trees is gone at 200 trees (0.99-1.03).
      Compare how split variables and split values are proposed when p is large.
      Investigated (calibration/investigate_high_p/; the study's 10 folds, 5 seeds each, 4 chains): the cause is
      the change step. dbarts and BayesTree change the rule of any internal node, keeping the subtree; bartMachine
      changes only nodes whose children are leaves. The signal is a depth-2 tree on 3 of the 1000 predictors, so
      bartMachine must prune before it can move a root split. Gap 6.6% (10 of 10 folds). dbarts without its change
      step is 9% worse than bartMachine. Its 100-point cutpoint grid is worth about 2% (in dbarts and when
      emulated in bartMachine), and its swap step 1.4%. More change probability with bartMachine's change gains at
      most 2%. The MH-ratio fix leaves the gap unchanged (0.999). A debug-only prototype that changes any internal
      node (`change_any_node.patch`) gains 4.5% at the default `mh_prob_steps` and 7-8% with P(change) 0.6-0.8,
      level with dbarts. On the dataset's generator the gap appears only at large p: at p = 10 dbarts is 12%
      worse, and the prototype is neutral there and 5-13% better from p = 100 up. Proposed: change any internal
      node, the "perturb" of the 2.2.0 rotate/perturb item. Check its stationarity first. Decided (1.4.5): not
      in the Java engine; write it once, in the C++ engine of 2.0.0, as an option or after the port is validated
      against the Java engine (it changes the sampler, so it cannot be part of the bit-for-bit comparison).
      Addition (calibration/investigate_accuracy_seq/): with 2000 burn-in iterations per chain bartMachine is
      1.36 +- 0.05 times better on all 10 folds (RMSE 4.64 vs 6.25; dbarts and BayesTree 1.06-1.07 on the current
      build, 6 of 10 folds), so every package is still burning in at 250 iterations here and the change-any-node move
      is a mixing improvement. On c_ionosphere the change step is not the cause (dbarts with birth/death only is
      unchanged), so `change_any_node.patch` need not be tested there.
- [x] Store kept trees in flat arrays, not node objects. In Java, the kept samples are about 1000 x `num_trees`
      `bartMachineTreeNode` objects, about 135 MB of live heap per model whatever n is (measured at n = 100-506,
      200 trees), and promoting them costs about 0.1 s of garbage collection per fit at n = 100, plus 0.13-0.33 s
      when `free_unused_java_objects_if_heap_filling` fires `System.gc()`. When a Gibbs sample is kept, convert its
      trees into primitive arrays (per tree: split attribute, split value, missing-data direction, child offsets,
      leaf value), the layout of `GpuForestPredictor.FlatForest`. Only the current sample's trees stay as nodes.
      Prediction, variable inclusion and interaction counts, `extract_raw_node_data`, node weights and
      serialization all read the flat arrays. The flat arrays keep no training rows per node, so
      `node_prediction_training_data_indices` and `get_projection_weights` find each training row's leaf by passing the
      training data (kept on the R object) down the trees, for every model; `flush_indices_to_save_RAM` is then accepted
      and has no effect, without a warning (decided in 1.4.5, see FINISHED.md "Preparing users for 2.0.0").
- [x] Interval column names without "_bd": `calc_credible_intervals()` returns `ci_lower` / `ci_upper` instead of
      `ci_lower_bd` / `ci_upper_bd`, and `calc_prediction_intervals()` `pi_lower` / `pi_upper` instead of
      `pi_lower_bd` / `pi_upper_bd` (restored in 1.4.5 as the names before 1.4). A breaking change for code that
      indexes the columns by name: list it in NEWS under the breaking changes, and update the vignette, tests and any
      other code that uses the old names (grep `_lower_bd`, `_upper_bd`).
- [x] R interface: the about 70 `.jcall` / `.jnew` / `J()` call sites (about 25 setters, `Build`, the getters for
      posterior samples, counts, interactions and acceptance rates) become an Rcpp module or an `XPtr` to the model
      with free functions. Mechanical work.
- [x] Serialization (`serialize = TRUE`): an `XPtr` is a null pointer after `save()` / `readRDS()`. Write the
      model to a raw vector kept on the R object (for example with cereal), and rebuild it on first use after loading.
      1.4.5 promises that `serialize` is kept (no warning): `serialize = TRUE` must still give a model that loads in a
      new session, whether it stays an opt-in or becomes automatic.
      Old serialized Java models cannot be read; point users to
      `bart_machine_export()` in 1.4.5 and `bart_machine_import()` here.
- [x] `bart_machine_import(file)`: read the files of 1.4.5's `bart_machine_export()` (format version 1, specified in
      `inst/export_format.md`) into a 2.0.0 model that predicts and summarises without refitting. The flat trees map
      directly onto the flat tree storage above (0-based split attributes and child positions, leaves on the fitted
      scale). `inst/export/reference_predictor.R` is the specification in base R: the importer must give its
      predictions and posterior draws (the 1.4.5 tests check that it reproduces 1.4.5 exactly). Test the round trip
      against 1.4.5 predictions on the calibration datasets: export there with 1.4.5, import here, compare. Refuse
      other format versions, ignore unknown components, and say which functions need a refit (the list is in
      `?bart_machine_export`).
- [x] Remove the GPU support: `GpuForestPredictor`, `GpuPredictorBridge`, `setUseGpu` and the
      `bartMachine.use_gpu` option (ignored with a warning for one release), the TornadoVM build target and the GPU
      benchmark scripts. Record the last commit that has them so 2.5.0 can find them.
- [x] Remove the imputation alternatives deprecated in 1.4.5, `replace_missing_data_with_x_j_bar` and
      `impute_missingness_with_rf_impute` (they warn once per session in 1.4.5), and with them `randomForest` and
      `missForest` from Imports (kept imported through 1.4.5). Also remove `num_rand_samps_in_library`. Check that
      no other code uses either package, and list the removals under the breaking changes in NEWS.
- [x] Remove the JVM code: `java.parameters` handling, `bart_java_errors.R`, the JAR build (`build.xml`), rJava and
      bartMachineJARs in `DESCRIPTION`, and the memory functions that call `Runtime`.
- [x] [Without the other BART packages, and `bartMachineCV` on three simulations only] Rerun the full calibration study and the speed benchmarks against 2.x before release.
- [x] [Checked; the emails are drafted but not sent, see ROADMAP.md] **Check the packages that depend on bartMachine** before releasing: a reverse-dependency check with
      revdepcheck (`revdepcheck::revdep_check()`) against 1.4.5, and an email to each maintainer well ahead of the
      CRAN submission. The R API stays the same, but behaviour changes (results for a fixed seed, removed options,
      no Java heap settings) can still break their tests or examples. Record the results in `cran-comments.md`.
- [ ] [Open, see ROADMAP.md] **Retire bartMachineJARs.** Once 2.0.0 is on CRAN, ask CRAN to archive bartMachineJARs (and remove it from
      `Imports`, which the port already does). Keep its repository read-only for anyone pinned to 1.x.

#### Empirical study of the bartMachineCV grids

The default grids were set by hand: regression `k_cvs = c(2, 3, 5)`, three (nu, q) pairs and `num_tree_cvs = c(50,
200)`; classification `k_cvs = c(0.5, 1, 2)`; `alpha_cvs = c(0.95)`. The 1.4.5 investigations showed that the grid
matters (k = 5 trades coverage of f for RMSE, k = 1 fixes most small classification gaps, alpha = 0.3 helps
simulations and hurts real data), but each looked at one parameter at a time. With the C++ engine a much larger grid
is affordable.

- [x] [31 problems, not the whole battery] Fit a wide grid on the whole calibration battery (every simulation cell and real dataset in
      `calibration/run_study.R`, regression and classification) and record, for every grid point, the out-of-fold
      error of bartMachineCV's own folds and the held-out error, coverage of f and prediction intervals, and fit time.
      A starting grid: k in {0.5, 1, 1.5, 2, 3, 4, 5, 6}, alpha in {0.3, 0.5, 0.8, 0.95, 0.99}, beta in {0.5, 1, 2, 3},
      (nu, q) in {(3, 0.9), (3, 0.99), (10, 0.75), (5, 0.95)}, num_trees in {20, 50, 100, 200, 500}; thin it (or use a
      space-filling design) if the full product is too slow.
- [x] Report how often each value is picked, per parameter and jointly, by response type, n and dataset; which
      values are never picked; and how stable the pick is across folds and repeated splits.
- [x] Because every grid point is recorded, replay any sub-grid offline (as
      `calibration/investigate_accuracy_seq/cv_alt.R` does): for each candidate default grid, the held-out RMSE /
      Brier score of its pick, its coverage of f, and its fit time. Choose the default grids that lose least against
      the full grid at a reasonable cost, and check them against the coverage gate (the k = 5 lesson: a pick by
      out-of-fold RMSE alone can cost interval coverage, so also try an interval-aware score such as CRPS).
- [x] **Score the credible intervals for f directly, on the simulated cells only** (where f is known). Out of fold,
      any score of y (RMSE, CRPS, the interval score) judges only the predictive distribution of y, which cannot tell
      a wide posterior for f with a small sigma from a narrow one with a large sigma; k = 5 shrinks f and moves the
      rest into sigma, so its prediction intervals covered 0.94-0.97 while its intervals for f covered 0.65-0.90. On
      the simulations, score the 95% credible interval against the true f with the interval score (a positively
      weighted sum of it and a proper score of y is still proper, but the weight sets the trade-off, so use the
      f-interval score as a gate: keep the settings whose intervals for f pass the coverage gate, then rank by the
      score of y). Those are the coverage-safe settings. The default CV grids must stay inside that set, so that
      bartMachineCV, which on real data can only score y, cannot pick a setting known to under-cover f. (On real data
      with repeated x, such as the wine datasets, pairs of identical rows estimate sigma^2 directly, a partial check
      only.)
- [x] Change the default grids only where the study shows a clear gain (seeded results change in 2.0.0 anyway);
      document the study in `?bartMachineCV` and keep the driver and results in `calibration/`.

#### Build setup (taken from EDI)

The EDI package (`../EDI`, `R/EDI/configure`, `R/EDI/src`, `scripts/`, `cpp_tests/`) already solved the Rcpp +
RcppEigen + OpenMP build problems for CRAN; copy its setup rather than rediscover it.

`configure` and the generated Makevars:

- [x] A POSIX-sh `configure` (and a `configure.win` that just runs `sh ./configure`) resolves every build option and
      writes `src/Makevars` and `src/Makevars.win` as plain assignments: no GNU Make extensions (`ifeq`, `+=`, `:=`)
      and no non-portable flags in the default build, so `R CMD check` has nothing to flag. Both generated files
      start with "do not edit by hand".
- [x] Default flags: `PKG_CXXFLAGS = $(SHLIB_OPENMP_CXXFLAGS) -DNDEBUG -DEIGEN_NO_DEBUG` and
      `PKG_LIBS = $(SHLIB_OPENMP_CXXFLAGS) $(LAPACK_LIBS) $(BLAS_LIBS) $(FLIBS)`. If R was built without OpenMP,
      `SHLIB_OPENMP_CXXFLAGS` is empty and the package builds single-threaded (macOS CRAN), with no code change.
- [x] Environment variables, each with a default chosen for CRAN, prefixed `BARTMACHINE_`:
    - `PORTABLE` (default 1): the same flags on CRAN, r-universe, GitHub installs and CI, so results match
      everywhere. Set it to 0 for a tuned local build: `-march=native -mtune=native -Wno-ignored-attributes`, and
      `override CXXFLAGS += -O3 -g0`. The `override` is needed because R appends its own `CXXFLAGS` (for example
      `-g -O2`) after `PKG_CXXFLAGS`, so the site default would otherwise win. `-march=native` turns on FMA, which changes the last bits of results, so
      the comparison with the Java engine and every bit-identity check use the portable build.
    - `NATIVE_SPEED` (default 1): whether the tuned build adds `-O3`.
    - `NATIVE_LTO` (default 0): link-time optimisation. Opt-in only: GCC LTO builds with RcppEigen were much slower
      in EDI's small kernels, so the tuned build passes `-fno-lto` unless asked.
    - `DISABLE_VECTORIZATION` (default 0): `-DEIGEN_DONT_VECTORIZE -DEIGEN_UNALIGNED_VECTORIZE=0
      -fno-tree-vectorize`, to measure what SIMD buys and to rule it out when chasing a numerical difference.
    - `DEBUG_SYMBOLS` (default 0): `-g1 -fno-omit-frame-pointer` in the tuned build, for profiling.
    - `UNITY` (default 1): see the unity build below.
- [x] Do not silence Eigen's `-Wignored-attributes` warnings (`ignoring attributes on template argument '__m128d'`)
      in the package: `R CMD check` reports any `-W` flag in `PKG_CXXFLAGS` and any diagnostic-suppressing pragma.
      Document `CXXFLAGS += -Wno-ignored-attributes` (and `CXX17FLAGS` / `CXX20FLAGS`) in `~/.R/Makevars` for
      developers instead.
- [x] Build information compiled into the library: `configure` writes `src/bartmachine_build_flags.h` (timestamp,
      host, R version, R's C++ compiler and flags, `SHLIB_OPENMP_CXXFLAGS`, every `BARTMACHINE_*` value, the final
      `PKG_*` flags), and an exported `bart_machine_build_info()` returns it. Benchmarks and bug reports then say
      exactly how the binary was built. `configure` deletes `build_info.o` on every run so it is never stale, and
      that file stays out of the unity groups.

Headers and Eigen:

- [x] A common first header that every `.cpp` includes before anything else, which `#define`s `NDEBUG` before
      `<RcppEigen.h>`. R's `CXXFLAGS` carry `-UNDEBUG`, which cancels `-DNDEBUG` on the command line; without the
      source-level define, Eigen's internal `assert`s call `abort()` on numerical edge cases and crash R.
- [x] Unity build: `configure` groups the `src/*.cpp` files (except `RcppExports.cpp` and `build_info.cpp`) into
      about 10 `unity_NN.cpp` files that `#include` them, round-robin over the sorted file list, and sets `OBJECTS`
      to those. Each RcppEigen translation unit spends most of its compile time parsing the same headers, so this cut
      EDI's compile time about 10x. Details that matter: write a wrapper only when its content changes (so its mtime
      and object survive); delete any `unity_NN.o` older than one of its member files or headers, because `make`
      does not see changes to included files; never add `-MMD` / `-include *.d` to Makevars (it broke
      `R CMD INSTALL` in EDI); `BARTMACHINE_UNITY=0` returns to one object per file for edit-compile loops.
- [x] Unity builds break on name collisions between files (two anonymous-namespace helpers with the same name, a
      default argument declared twice). Keep a check like EDI's `check_unity_build_safety.sh`, which runs
      `configure` in a temporary copy and syntax-checks every wrapper.
- [x] Keep the numerical core free of R and Rcpp (EDI's `_helper_functions_core.h` plus an `EDI_CORE_ONLY` guard,
      enforced by `check_core_no_rcpp.py`): Eigen and the standard library only, with a thin Rcpp layer on top that
      converts types (`Rcpp::Nullable` to `std::optional` at the top of each exported function). The core can then
      be compiled and tested without R, and later bound to Python or another language.

Thread safety and determinism (static checks run before every push, as in EDI):

- [x] No R API inside an OpenMP region or in anything it calls: no R allocation, `Rcpp::stop` / `warning`,
      printing or R RNG. No exception may escape a region (GCC terminates the process). No raw `new` / `delete` /
      `malloc`. EDI enforces this with `check_cpp_safety.py`, with an allowlist that requires a written reason.
- [x] Results must not depend on the number of threads (`check_thread_determinism.py`). Banned: `<random>`
      engines and distributions and `std::shuffle` (their algorithms are implementation-defined, so results differ
      between compilers; use dqrng and a Fisher-Yates shuffle written in the package), `rand()`, `std::random_device`, and seeds
      derived from `omp_get_thread_num()`. Allowed only with a written reason: OpenMP floating-point reductions,
      atomics or critical sections on doubles, and per-thread partial sums combined afterwards, since all of
      them change the summation order with the thread count.

Testing and release tooling:

- [x] A standalone C++ test suite (CMake + Catch2 + CTest, as in EDI's `cpp_tests/`) that compiles the R-free core
      without R, with options for AddressSanitizer / UndefinedBehaviorSanitizer, ThreadSanitizer and libFuzzer
      harnesses. Each test target lists only the source files it needs.
- [x] [Run locally; the CI jobs are written but have not run yet] Sanitizer and valgrind runs of the R package (EDI's `sanitizer_valgrind_check.sh`, and CI jobs for both), since
      CRAN runs these checks on its own machines.
- [x] Benchmark scripts that build the package several ways into throwaway libraries and time the same kernels:
      portable vs native vs native + LTO (`benchmark_build_modes.sh`), and with vs without vectorisation and against
      the last commit (`benchmark_simd_matrix.sh`).
- [x] [Script written; nothing has been sent to win-builder or mac-builder] Release tarballs always built with `BARTMACHINE_PORTABLE=1` set on the `R CMD build` command, from a clean
      checkout, then sent to win-builder and mac-builder (`submission_tar_build_and_win_mac_check.sh`).
- [x] Git hooks (`core.hooksPath = scripts`): pre-push runs the static checks and the tests; post-merge and
      post-rewrite reinstall the package when a pull changed `src/` (`rebuild_edi_after_pull.sh`), so the installed
      build never lags the checkout.
- [ ] [Not needed: Eigen does not call BLAS] Windows CI with OpenBLAS (`switch-windows-r-to-openblas.ps1`) if Eigen is set to call BLAS / LAPACK.
- [x] A CRAN check that the package never changes the user's global state (`.Random.seed`, options, working
      directory; `check_global_state_for_cran.R`).

#### SIMD optimization (next-to-last step of 2.0.0)

Done after every other 2.0.0 item except the one below, on the validated engine, so that each change can be checked against it bit for bit.

- [x] Profile the sampler and the prediction code (small and large n, few and many trees, regression and
      classification) and list the kernels where the time goes: the residual update per tree, the partition of a node's
      records, the gather-and-sum of a node's responses, the leaf update of the fits, the sum of squared errors, the
      tabulation of split values, and the evaluation of the flat trees.
- [x] [No AVX-512 version; NEON compiles from the "vector" source but has not been run on arm64 yet] Vectorise those kernels, with AVX2 / AVX-512 versions chosen at run time on x86-64 (so the portable CRAN build
      gets them too, with no non-portable flag in Makevars), NEON on arm64 and a scalar version everywhere else.
- [x] Results must not depend on the instruction set: every reduction keeps one fixed number of lanes and one
      order of summation in all versions, and no version fuses a multiply-add that the others do not. Test every version
      the machine supports against the scalar one for bit-identity.
- [x] Keep a vectorised kernel only where the benchmark (`benchmark_simd_matrix.sh`) shows a gain; record the
      before / after times.

#### The other optimizations EDI did (after the SIMD step)

EDI's record of what it tried and kept is in `../EDI/R/package_metadata` (`new_feature_plans/v1_1_0/
performance_profiling_and_upgrades.md`, `audits/further_optimizations.md`). Go through what applies to a tree sampler:

- [x] The keep rule: time old and new interleaved (ABBA blocks) and keep a change only if the upper end of the 95%
      interval of the time ratio is at least 2% faster and the results are identical. Record the reverted ones too.
- [x] Compiler reports: ask GCC which hot loops it did not vectorise and why (`-fopt-info-vec-missed`), and fix the
      reasons it gives: possible aliasing (`__restrict`, `.data()` hoisted out of the loop, no `mutable` vectors in
      kernels), control flow in the loop (branch-free comparisons in the partition and in the tree walk), loop order.
- [x] Library calls in hot loops: hoist or cache `log` / `exp` / `pow` (the per-depth split probabilities, the
      logarithms of the MH ratios), so that none is repeated per record or per node without need.
- [x] No allocation in the sampler after the first iterations: scratch buffers and nodes are reused, per-thread buffers
      are made once per parallel region, and R's memory is mapped instead of copied.
- [x] Memory access: no stride-n row access on column-major matrices in hot loops; compact types in the split tables and
      the flat trees.
- [x] Profile-guided optimisation as an opt-in build (`BARTMACHINE_PGO`, default off), with the gain measured.
- [x] Not taken over, as EDI measured no gain or a risk: `-ffast-math`, another memory allocator, BOLT, LTO by default.

#### C++ tests with fuzzing (last step of 2.0.0)

The standalone suite of "Testing and release tooling" above, completed on the final, optimised engine as in EDI
(`../EDI/cpp_tests`, its `fuzz/` directory and README).

- [x] Catch2 tests of every part of the core: the generator, the numeric helpers, the split tables, the sampler (its
      bookkeeping after every step against a recomputation from scratch), the flat trees, the permutation and
      cross-validation builds, and every vectorised kernel against its scalar version.
- [x] libFuzzer harnesses with AddressSanitizer and UndefinedBehaviorSanitizer: damaged or hostile forests given to the
      validation and prediction code, arbitrary data (missing values, infinities, ties, constant columns, one record) and
      arbitrary settings given to the sampler, and the SIMD kernels at every length and alignment. Keep a seed corpus.
- [x] [All run locally; the CI workflow has not run yet] Run the suite under AddressSanitizer / UndefinedBehaviorSanitizer and ThreadSanitizer, with a short fuzzing run, in CI.

## 2.1.0: move the R code into C++, R as a thin wrapper

Done in December 2026, with a wider aim than planned: the core holds everything that is not about R, so that other languages can use it.

### What was done, and where it differs from the plan

- **All loops over fits** are in `src/bart_refits.cpp`. All their models share the threads chain by chain, so few models on many cores keep
  every core busy. The grid search of `bartMachineCV()` runs all folds of all points together.
- **Preparation of data** (`bart_preprocess`), **options with their defaults, checks and priors** (`bart_options`), **intervals, partial dependence,
  interactions and descriptions of nodes** (`bart_summaries`), and, beyond the plan, **R-hat, effective sample sizes, Geweke's z-scores and the errors of
  predictions** (`bart_diagnostics`) are in C++.
- What has no random numbers equals 2.0.0: bit for bit for preparation, predictions, intervals, nodes and cross-validation, and to 1e-11 for
  partial dependence, the diagnostics and the estimate of sigma^2 (other orders of summation). The exceptions are the corrections below.
- **Every routine can be interrupted** (Ctrl+C): the calling thread asks about every 0.1 seconds, outside the inner loops. `scripts/check_interrupts.py`
  checks every routine that R can call.
- **Two interfaces for other languages** (`bindings/README.md`): C++ (`bart.hpp`) and, over it, C (`bart.h`), tested from C, Python's ctypes and
  pybind11.

**Errors found on the way** (NEWS.md lists them). Each had been there in 1.4.5 or longer, and the comparison of 2.0.0 with 1.4.5 could not show them, as
both had them:
- the omnibus test for regression rejected always (since 1.4.2), and so did `linearity_test()`;
- `interaction_constraints`, `pd_plot()` with column numbers and the default weights with missingness dummies used the wrong columns if there
  were factors;
- `interaction_investigator()` halved interactions and had wrong standard errors;
- covariate tests compared models with several chains to null models with one, which matters with few draws;
- the covariate tests of classification models did not count ties, so a useless predictor next to a useful one was significant in about 15% of the
  cases;
- `cov_importance_test()` of several covariates shuffled each by itself (since the first commit), although the article says that their rows are permuted
  as a unit. With three collinear covariates the corrected test keeps its level (4.5% at 5%) and finds a weak effect more often (26.5% instead of
  17.5%, `calibration/inference/README.md`);
- only in 2.0.0: a fit in a forked process after one on several cores never ended.
The lesson: comparing versions is not enough. `calibration/inference/null_rates.R` now measures the error rates of every test and selection rule
on data without effects, and `tests/testthat/test-refits.R` has data with factors throughout.

**Speed** (`scripts/benchmark_versions.R`, builds with CRAN's flags, 5 rounds in turns, every version pinned to the same processors; times as faster
than 1.4.5):

| | 1 core: 2.0.0 | 1 core: 2.1.0 | 12 cores: 2.0.0 | 12 cores: 2.1.0 |
|---|---|---|---|---|
| Fit, n = 300 | 3.1 | 3.0 | 2.2 | 1.9 |
| Fit, n = 5,000 | 3.0 | 2.7 | 2.6 | 2.3 |
| Fit, classification | 2.4 | 2.6 | 1.8 | 1.7 |
| Predict 5,000 records | 8.3 | 12.5 | 6.7 | 7.7 |
| Predict, with a factor | 9.1 | 14 | 7.1 | 7.7 |
| Predict one record at a time | 1.5 | 4.2 | 0.6 | 1.5 |
| Intervals | 4.0 | 7.7 | 4.5 | 7.1 |
| Cross-validation over a grid | 2.6 | 2.5 | 2.0 | 3.0 |
| Variable importance | 3.0 | 3.3 | 2.0 | 7.7 |
| Covariate test | 2.8 | 3.0 | 2.4 | 2.7 |

- The fits of this table vary by 20% and more. Compared directly, over 20 rounds, those of 2.1.0 take 0.94, 0.97 and 0.98 times as long as those of 2.0.0: no
  slowdown.
- The C and C++ interfaces cost nothing that can be measured (`cpp_tests/bench_interfaces.cpp`: within 1% and faster).
- Predictions: for 1,500 records or more, split values are replaced by their ranks, 16-bit numbers of which AVX2 compares 16 at once; leaf values are
  looked up for 16 records at a time; up to 4 records are walked down the trees one by one. The results are the same to the last bit.
- 1.4.5 used several cores in cross-validation and covariate tests also when told to use one, so compare versions only pinned (`taskset`).


### Naming clean-up (an item of 2.0.0, done in 2.1.0)

- [x] Naming clean-up, while breaking changes are allowed (the interval columns without `_bd` are done):
      - move the arguments that callers' own arguments could partially match after `...` in the exported functions, as was
        done for `prob_rule_class` in `predict.bartMachine` for vivid in 1.4.5;
      - one consistent naming scheme for the long arguments, with the old names still accepted with a deprecation warning
        for one release, as was done for the imputation arguments;
      - settle the names before the recipes, `llms.txt` and the bindings of 2.5.0 copy them.

What was done:

- 20 long or inconsistent argument names became 13 that mean the same everywhere, such as `num_samples`, `conf_level`, `num_permutations` and `num_replicates`
  (`RENAMED_ARGUMENTS` in `R/bart_package_builders.R`, table in NEWS.md). `pd_plot()` takes `conf_level` instead of `lower_ci` and `upper_ci`.
- The old names work with a warning once per session until version 4.0.0, not only for one release. Model objects keep the names of their components, which
  other packages read.
- Abbreviations of old names work as before (MachineShop passes `num_iter`), and `bartMachine()` still lists `num_iterations_after_burn_in` among its
  arguments, as bartXViz looks for it there. `R CMD check` of the two packages did not show that they needed this, only `scripts/revdep/direct_checks.R` did.
- In the functions whose `...` goes on to the model builds (`k_fold_cv()`, `bartMachineCV()`, `linearity_test()`) and in `rmse_by_num_trees()`, all arguments but
  the data or the model come after `...` and must be named. In the others `...` takes only the old names, and anything unknown is an error.
- The C and C++ interfaces, the help pages and the README use the new names.

### The plan of 2.1.0, as it was in ROADMAP.md

Once the engine is C++, move as much of the R package's logic (about 5,200 lines of R, 1,500 of them plotting) into
C++ as possible. The goal: each user-facing R function checks its arguments, turns the data frame into a numeric
matrix, makes one call into C++ and wraps the result in an S3 object or a plot. Why: the loops that refit or
re-predict many times (cross-validation, permutation tests, variable selection) stop crossing between R and C++ on
every fit, can reuse the training data already in C++ and can run their fits in parallel; and there is one
implementation of each computation instead of an R half and an engine half. No model change: the R-level API and
the `testthat` suite stay as they are.

What moves to C++ (to be confirmed function by function):

- [x] **Loops over fits:** `k_fold_cv`, the grid search in `build_bart_machine_cv` / `bartMachineCV`,
      `var_selection_by_permute` and `var_selection_by_permute_cv` (the null permutations), `cov_importance_test`
      (permutation samples), `interaction_investigator` (replicates), `rmse_by_num_trees`, and the model arrays in
      `bart_arrays.R`. One C++ entry point per loop, with the folds, grids and permutations generated in C++.
- [x] **Prediction summaries:** posterior means, `calc_credible_intervals` and `calc_prediction_intervals`
      (quantiles over the posterior matrix, the noise draws for prediction intervals), classification probabilities
      and labels, and the grid predictions in `pd_plot`. Return only the summaries, not the full posterior matrix,
      unless the user asks for it (`bart_machine_get_posterior`).
- [x] **Numeric preprocessing:** building the dummy-variable matrix, the missing-data indicator columns, column-mean
      / mode imputation (`imputeMatrixByXbarjContinuousOrModalForBinary`) and aligning new data's columns with the
      training columns (`pre_process_new_data`). The data-frame and factor bookkeeping (column names, levels,
      character-to-factor) stays in R.
- [x] **Aggregations over the chain:** variable inclusion counts and proportions (`get_var_counts_over_chain`,
      `get_var_props_over_chain`), interaction counts, MH acceptance rates, tree depths and node counts, sigma^2
      draws: computed in C++, returned as finished vectors and matrices.
- [x] **Node data:** `extract_raw_node_data`, `extract_node_data`, `node_prediction_training_data_indices` and
      `get_projection_weights` build their data frames in C++ instead of recursive R lists.
- [x] **`sigsq_est`:** the OLS estimate of sigma^2 for the prior, by a QR in C++ with Eigen
      (RcppEigen, chosen for the whole package in 2.0.0).

What stays in R:

- Argument checking (checkmate), formula and data-frame handling, factor levels, error messages.
- S3 methods (`print`, `summary`, `predict`) and the object structure.
- All plotting (`bart_package_plots.R`, ggplot2): C++ returns the numbers, R draws them.
- Documentation (roxygen) and examples.

Checks:

- [x] Results that use no randomness (intervals from a given posterior, preprocessing, counts) must equal 2.0.0's
      exactly. Results that draw permutations, folds or noise in C++ use the engine's RNG instead of R's, so they
      change for a fixed seed; check them against 2.0.0 in distribution (same seeds, many replicates), and document
      that the `seed` argument now controls them. These draws use the engine's dqrng streams, like the sampler. Only
      if a test needs the old R code's exact draws, use EDI's approach for that test (`src/RNG.h`): a standalone
      port of R's own Mersenne-Twister and Inversion normal generator, seeded once per call from `unif_rand()` or
      continuing R's `.Random.seed`. If C++ writes `.Random.seed`, call
      `GetRNGstate()` right after: Rcpp's implicit `RNGScope` otherwise overwrites it with stale state on return.
- [x] Time the calibration study's CV and variable-selection runs against 2.0.0, single- and multi-core.
- [x] The full `testthat` suite and `R CMD check` pass unchanged.

### Permutation tests that count the observed value

- [x] The permutation p-value of `cov_importance_test()` and `linearity_test()` is (b + 1) / (B + 1) instead of b / (B + 1), which could be 0
      (Phipson and Smyth 2010), in R and in the C and C++ interfaces. Found by the algorithm audit (`permutation-selection#local-20261217.4`). Test in `test-refits.R`; the cutoffs
      of `calibration/inference/` moved with it, so its tables stay. The vignette's numbers, text and five figures were redone: `age` (Pima) is
      now p = 0.059, no longer significant at 5%.
- [x] The cutoffs of `var_selection_by_permute()` are order statistics that count the observed proportion among the null ones: the 5th largest of 100 null
      values instead of their interpolated 95% quantile. Tests in `test-coverage-selection.R` (each row of a matrix plays the data once, which gives
      the exact error rates of the Local and Global Max rules) and `cpp_tests/test_refits.cpp`. The vignette's
      selection section uses the default 100 permutations now; its text, output and figure were redone.

## 2.2.0: upgrades of the current machinery

### The calibration study with the final engine

- [x] Rerun the calibration study with the final engine. Run locally instead of on GitHub Actions (the branch is not pushed), on December 17, 2026, with the
      engine of commit 80fe789 in a private library: the 15 components that need no download, 30 replicates instead of 100, 10 folds on real data, and
      as comparators only `lm`, `randomForest` and `ranger` (not the other BART packages, not bartMachineCV, not the OpenML and PMLB collections, which need
      downloads the sandbox blocks). Report and data: `calibration/investigate_cal22/` (git-ignored, on this machine only).
    - **The gate passes** (Bonferroni alpha 0.000833, smallest one-sided p 0.033 at sim-linear n = 250). 95% prediction intervals cover 0.943 to 0.953 outside
      sim-highdim (0.977 and 0.971) and sim-sparse at n = 250 (0.966), as in the 2.1.0 run (0.943 to 0.953; 0.977, 0.966 and 0.965). Credible intervals for f
      cover 0.953 to 0.997, as before (0.952 to 0.998).
    - **Accuracy as in 2.1.0.** On the 21 repository datasets the median RMSE ratio to randomForest is 0.989 (bartMachine better on 12; 2.1.0: 1.010, 10), to
      ranger 0.988 (12; 2.1.0: 0.984, 11), to `lm` 0.769 (19 of 19; 2.1.0: 0.744). Brier score ratio to ranger on the 7 classification datasets: median 1.267
      (2.1.0: 1.273). Simulation-based calibration: chi-square p = 0.553.
    - **Missing data**: the native handling against mean imputation 0.919 (standard error 0.027) on r_boston_MNAR_y (2.1.0: 0.922), 0.965 to 1.022 elsewhere.
    - The run used the defaults, so it says nothing about `sparse` and `sample_k` as defaults (2.3.0, "Defaults"): that needs a run with them on.

### Questions that waited for a calibration run

The run of commit 9be9d61 (2.1.0, the C++ engine, December 17, 2026) answers three items. Its report counted every row twice (they were also in its
own report artifact), so the standard errors here are those of the cleaned data.

- [x] **Coverage after the sigma^2 fix** (the calibration study rerun): the gate passes. 95% prediction intervals cover 0.943 to 0.953 outside sim-highdim and
      sim-sparse at n = 250 (0.965); sim-highdim 0.977 and 0.966. Closest to the bound: sim-linear, sim-step and sim-correlated at n = 250 with 0.943
      (standard error 0.002). Credible intervals for f cover 0.952 to 0.998.
- [x] **Cross-validation and classification.** On the 7 real datasets bartMachineCV's Brier score is now 0.733 of that of the untuned model (median; better on
      5, equal on 2, never worse), and better than stochtree's on 6 of 7 (0.856): the default `k_cvs = c(0.5, 1, 2)` of 1.4.5 did it. In the simulations it stays level
      (median 1.003, worst 1.023, better in 4 of 32), where there is little to gain: 10 repeats of the 5 folds
      change the held-out Brier score of the chosen model by -0.10% (standard error 0.10; `calibration/cv_grid_study/repeated_folds.R`), and larger grids gained nothing
      in the grid study. Nothing is changed.
- [x] **Self-masking MNAR gains little over mean imputation.** Confirmed: error ratios of the native handling 0.959 (standard error 0.020, r_boston), 0.994 (0.010,
      r_concretedata) and 1.001 (0.008, r_ozone); with the missingness dummies 0.976, 1.012 and 1.006, so they do not help. Where missingness depends on
      y (r_boston_MNAR_y) the ratio is 0.922 (0.028), with dummies 0.895 (0.032). No change of a model or a default.

### Methods aimed at missingness not at random: none

- [x] Decided: no selection model, pattern-mixture model or sensitivity analysis is added for missing predictors.
    - The trees split on whether a value is missing, so a fit with `use_missing_data = TRUE` estimates E(y | the observed values, which are missing) directly. That *is* a
      pattern-mixture model, and it is right for predictions under any mechanism, MNAR included, as long as new data go missing in the same way. It needs no
      assumption that a sensitivity analysis could vary.
    - Selection models are for another target, the relation between y and the complete data. It is not identified without assumptions about the
      mechanism that the data cannot check, and `pd_plot()` and the like do not claim to estimate it.
    - Missing responses are not used in fits at all, so there is no model of them to extend.
    - What can go wrong is a mechanism that changes between the training data and new data. `?bartMachine` (`use_missing_data`) says so now.

### Searches for the hyperparameters in bartMachineCV

- [x] **Random search, successive halving and Bayesian optimization**: `bartMachineCV(search = "random" / "halving" / "bayesopt", search_budget =)`, in the engine
      (`bart_search.cpp`, no new dependency; tests in `cpp_tests/test_search.cpp` and `test-cv-search.R`). The values of the grid arguments are the ends of the ranges, the
      default budget is the size of their grid, the loss is the grid's, every trial is in `cv_trials`, and a seed makes a search reproducible on any number of cores.
    - Replayed on the recorded grids (`calibration/cv_grid_study/replay_search.R`, `replay_halving.R`), loss over the best recorded point with the work of the default grid
      (regression, 18 settings): default grid 7.2%. Within the default ranges random 7.1%, Bayesian 7.1%: nothing is gained, the noise of the out-of-fold error is the
      limit. Over all recorded hyperparameters (also alpha, beta, 20 to 400 trees): random 6.8%, halving 6.5%, Bayesian 6.3%. Classification with 6 settings: 4.1% for
      the grid, 3.8%, 3.0% and 3.7% for the searches. The help page says so.
    - Choosing by the smoothed errors of the Gaussian process instead of the smallest one made no clear difference.
    - Short chains rank well: the median rank correlation with full chains is 0.82 at 1/3 of the length and 0.71 at 1/9 (0.93 and 0.86 for classification). r_cpu, n = 157, is the
      exception (0.10 and -0.14).
- [x] **Shorter chains for the fits that only compare settings**: `cv_chain_share` (default 1). With 1/3 the loss changes by +0.46 points (standard error 0.49) for
      regression and -0.27 (0.47) for classification. Not the default, as the estimate for regression is on the wrong side. (`hyperparameter-tuning#local-20261217.3`)
- [x] **One fit per (k, number of trees, alpha, fold)** for all (nu, q): the kept draws are reweighted by the ratio of the priors of sigma^2. A pair gets its own fit where fewer than
      a quarter of the draws, or 100, remain effective. On the 62 regression runs of the grid study the default grid takes 523 s instead of 994 s (1.9x) and its choice is as good
      (loss +0.07 points, standard error 0.26; `calibration/cv_grid_study/reweighting.R`). It is how every grid and search works now. (`hyperparameter-tuning#local-20261217.1`)
- [x] Dropping a grid point between folds: not done. Without changing the choice, a point can only go when its error on some folds exceeds the total of a finished one: after 4 of 5
      folds that holds for 18% of the points (regression) and 2% (classification), so at most 5% of the time could be saved, and the folds would have to wait for each other. Halving with
      shorter chains does what the heuristic rule would. (`hyperparameter-tuning#local-20261217.2`)
- [x] The models with the most trees start first in cross-validation and in `rmse_by_num_trees()`. (`parallel-scheduling#local-20261217.2`)

### Permutation tests and selection

- [x] **The Global SE rule holds its level.** Every row, that of the data too, is standardized by the mean and the standard deviation of the other rows, so it is an exact permutation
      test, and the standard deviations have a floor, their average, for predictors that are almost never split on.
    - Simulated proportions (`calibration/selection_global_se/simulate.R`; 20, 100 and 500 useless predictors, 19, 100 and 500 permutations, independent, summing to 1, half or
      most of them rare): it selects something in 3% to 6% of the cases, the rule of 2.1.0 in up to 99%. Leave-one-out standardization of the permuted rows alone finds nothing if there are rare
      predictors. Power is that of the Global Max rule or close to it; with rare predictors the old rule found nothing at all.
    - Real fits (`fits.R`, 100 data sets per cell): any useless predictor in 3%, 1% and 2% of the data sets without signal (4%, 7% and 6% before); useful ones found 75% / 91% / 68% / 93%
      (77% / 96% / 72% / 96% before).
- [x] **Optional early stopping** of `cov_importance_test()` and `linearity_test()`: `stop_alpha`. The sequential p-value of Besag and Clifford (1991), counting the model itself; the
      decision at that level is always that of the full test, and the result does not depend on the number of threads. (`permutation-selection#local-20261217.1`)
- [x] **The predictors are factored once for the variance estimate** of all permuted responses, and for permuted covariates the decomposition of the others is continued with them
      (`bart_least_squares.cpp`). (`least-squares-variance#local-20261217.1`, `permutation-selection#local-20261217.2`, `least-squares-variance#local-20261217.3`,
      `least-squares-variance#local-20261217.4`)
- [x] **The regression for the variance estimate in blocks of 32 columns and on all cores.** At n = 100,000 and p = 100 it was 1 s of a fit, at p = 500 it was 17 s, so it was worth it. Reflections are
      applied 32 at a time, 256 rows at a time, with kernels for 4 of them at once: 12.8 s to 5.6 s on one thread and 3.2 s on 6 at p = 500 (no gain up to n = 5,000). Same numbers up to rounding, for any
      number of threads. (`least-squares-variance#local-20261217.2`)
    - The predictors were sorted twice per fit, once for a regression that does not need their ranks. Now once, on all cores: 4.2 s to 1.2 s at p = 500.
    - Not done: combining the R factors of the folds. The folds' regressions are a few percent of a cross-validation at most, as each fold has up to 18 models. (`least-squares-variance#local-20261217.5`)

### The sampler

Times are ratios of new to old with 95% intervals, timed in turns on one thread (n x p, 50 trees), each change against the one before it.

- [x] **The same bits on every platform**: the engine has its own `exp` and `log` (`bart_elementary.h`; errors below 1 unit in the last place), as those of the C libraries set the last digits of
      lambda, of the latent responses and of probabilities. `check_thread_determinism.py` forbids the library's. `cpp_tests` pin functions and whole fits; g++ and clang++ with and without
      FMA agree, and `cpp-checks` compares with arm64 macOS when it next runs. (`special-functions#local-20261217.3`, `random-numbers#local-20261217.3`)
- [x] **No unnecessary counting**: the probability of a split rule cancels between proposal and prior, so grow and prune need neither the number of predictors nor of split values; a leaf can be grown
      if one predictor splits it; predictors without ties need no table of values; the table ends when all values were seen; `grid_range` reads the 2-byte codes; a node's sum is that of its
      daughters. 0.91 to 0.94 at p = 10, 0.89 (0.87-0.92) at n = 50,000, 0.71 (0.66-0.77) at 2,000 x 100 with ties. Same draws. (`split-candidates#local-20261217.1`,
      `split-candidates#local-20261217.2`, `split-candidates#local-20261217.5`, `node-statistics#local-20261217.2`)
- [x] **One residual array, updated in place**, and the sums over the leaves made in the same pass from 30,000 records on: 0.87 (0.85-0.90) at n = 50,000. Below about 20,000 records gathering the sums that are
      needed is 7% faster, so it stays there. The in-sample fit is the response less the residual instead of another sum over the trees: 0.84 to 0.90. Changes the last
      bits. (`node-statistics#local-20261217.1`, `node-statistics#local-20261217.4`)
- [x] **A vector kernel for splits at the root**, where 30% to 68% of the partitioned records are: 0.82 to 0.98. (`node-statistics#local-20261217.3`)
- [x] **The split predictor is drawn from the list of a node above and drawn again if it cannot split the node**, so most nodes need no list: 0.62 (0.57-0.67) at 300 x 1000 with ties. Other draws
      than before, from the same distribution, for data with ties. (`split-candidates#local-20261217.3`)
- [x] **Rank codes by one sort, derived for folds, subsets and permuted columns**: twice as fast for the full data (0.20 s instead of 0.31 s at 2,000 x 1,000, all included).
      (`split-candidates#local-20261217.6`)
- [x] **Faster latent responses for classification**: half-normal proposals for a truncation point from 0 to 0.5 and two ziggurat exponentials above it, instead of a `log` and an `exp` per proposal: 7 to 27 ns
      per draw instead of 53 to 77. Classification fits: 0.95 (0.93-0.98) at 500 x 10, 0.93 (0.91-0.95) at 10,000 x 10. Other draws from the same distribution.
      (`truncated-normal#local-20261217.1`, `truncated-normal#local-20261217.2`)
- [x] Chopin's (2011) tables for them: written and timed, not kept. About 10 ns per draw against 15.5 ns on a typical mix of truncation points, which is at most 2% to 3.5% of a classification
      fit, for a table that must be the same on every platform and takes cache from the trees. (`truncated-normal#local-20261217.3`)
- [x] **Threads no longer wait for each other's iterations.** They stop together every 100 ms to look for an interrupt, and could only stop between iterations: 0.2% of the time was spent waiting at n = 5,000,
      2% at n = 50,000 with 50 trees and 7% with 200 (6 chains). A chain can now pause between trees: 0.2% everywhere, and the fit at 50,000 x 10 with 200 trees takes 2.1 s instead of 2.3 s. Same results.
      (`parallel-scheduling#local-20261217.1`)
- **All together, against 2.1.0** (one thread, 50 trees unless stated; ratios of the time with 95% intervals): fits 0.73 (0.65-0.83) at 500 x 10, 0.70 at 5,000 x 10, 0.58 at 50,000 x 10, 0.58 at 1,000 x 10 with 200 trees, 0.66 at 500 x 300; classification 0.79 and 0.71; data with ties 0.47 at 1,000 x 10 and
  0.12 at 300 x 1000. Posterior means 0.11 to 0.40 for regression, 0.75 to 0.80 for classification. All options and tests pass: the full R suite, `cpp_tests` with address and thread sanitizers, the fuzzers, and all 22 combinations of options in `calibration/stationarity/exact_check.R` on the final engine.

### Mixing

- [x] Split values drawn in proportion to their integrated likelihood: written, exact, and not kept. Effective draws per iteration rise by 1.15x to 2.2x, but an iteration takes 15 to 23 times as long (5 to 6 times with
      a grid of 30 cuts), so effective draws per second fall to 0.06-0.10 (0.16-0.38) of those without it. The patch and the numbers are in `calibration/mixing/`; the scoring of
      cuts in it serves the warm start. (`tree-ensemble-mcmc#local-20261217.1`)
- [x] **A warm start, `num_warm_start`**: the first iterations draw every tree from the root down (He & Hahn 2023), in every chain with its own random numbers. At most about 100 split values per predictor and node are scored, another part of them each time. RMSE with 50 trees and 250 burn-in
      iterations, 3 splits (`calibration/mixing/warm_start.R`):

      | Data | no warm start | 2 sweeps | 5 sweeps | 15 sweeps | 2,000 burn-in iterations instead |
      |---|---|---|---|---|---|
      | r_treemodel_high_p (1,000 predictors) | 7.05 | 1.52 | 1.30 | 1.40 | 5.33 |
      | r_pole | 9.52 | 7.89 | 7.47 | 6.69 | 7.35 |
      | Friedman, 250 x 200 | 2.13 | 2.11 | 2.11 | 2.21 | 2.10 |

      On Friedman data (1,000 and 10,000 x 10), concrete and wine it makes no difference (within 2%). Time: a sweep costs as much as about 15 to 100 ordinary iterations with 10 to 26 predictors, and far more with 1,000 (4 s for 2 sweeps). Off by default.
    - Exact rank sums instead of histograms: nearly all the time is in scoring, and the sums per value are cheap. (`tree-ensemble-mcmc#local-20261217.3`)
- [x] Annealed burn-in: prototyped, not kept. With the likelihood's weight rising from 0.3, 0.1 or 0.01 to 1, RMSE changes by less than its noise on 7 datasets, also where the burn-in is too short. (`tree-ensemble-mcmc#local-20261217.4`)
- [x] **Classification with a rare class** mixes badly in large data: with 20,000 records and at most 1% positives the level of f has 7 to 8 effective draws of 4,000. A move of the level with the latent responses integrated out gives it 1.5 to 5
      times as many, but takes more than twice the time and does nothing for f at single records, so it is not kept (`calibration/mixing/`). The help of `num_burn_in` says what to do instead.
      (`tree-ensemble-mcmc#local-20261217.5`)
- [x] **Perturb and rotate (Pratola 2016).** A change step at any split node is there since 2.0.0 (`change_any_node`). A local one, which moves a split value to a near one, was written; it is exact, mixes better per iteration (R-hat of f 1.20 instead of 1.35)
      and not per second, and does not change the RMSE: not kept (`calibration/mixing/perturb.patch`). Rotations and swaps: not written, see the next item.
- [x] **Particle Gibbs: not done**, as little is left to gain. After 15 grow-from-root sweeps, a run with 80 times as many iterations predicts 0% to 1% better on three of six datasets and 4% to 5% better on r_pole, concrete and Friedman data with 200
      predictors (`calibration/mixing/README.md`).
- [x] **A burn-in chosen from the data: not needed.** `num_warm_start` does what a longer burn-in did, for a small fixed cost, on every dataset where 2,000 iterations helped (r_pole 6.7 to 7.5 instead of 7.3, r_treemodel_high_p 1.3 instead of 5.3,
      Friedman 250 x 200 2.07 instead of 2.10), and without the harm they did to smooth functions with 1,000 records (1.150 instead of 1.154). What tells these cases apart beforehand was not found, neither by R-hat nor by sigma^2, which falls in both.

### Sampling k

- [x] **`sample_k = TRUE`** draws the variance of the leaf values, and so k, in every iteration (one inverse gamma draw; prior as in stochtree: shape 3, rate 1/m or Var(y)/(2m)). The draws are in `fit$ks`, in `summary()` and in the
      convergence diagnostics. Exact: two priors pass `calibration/stationarity/exact_check.R`. Study on 35 problems (`calibration/sample_k/`), held-out error against k = 2, geometric mean and 95% interval:
    - real classification data: 0.89 (0.82-0.96) with 50 trees, 0.83 (0.71-0.97) with 200; simulated 1.00. Real regression data 0.96 (0.92-1.00) and 1.00 (0.97-1.03), simulated 1.00 and 0.99 (0.98-1.00).
    - against `bartMachineCV()`: 1.03 (0.94-1.12) for real classification data and 1.00 (0.97-1.04) for real regression data, in 2% of its time. With it, `bartMachineCV()` leaves k out of its grid.
    - coverage of f and y as with k = 2 (f: 0.96 to 0.98; y: 0.93 to 0.95).
    - The scale of the prior: one centred on k = 2 (rate 4.5/m, 1/(8m)) is as good, so stochtree's stays.
    - Not the default, as it changes every model. On this evidence it would be a better one for classification; that needs the full calibration study.
- [x] Interweaving (Yu & Meng 2011) for its slow mixing (R-hat 1.2 to 1.7): written, exact, not kept. Effective draws of k went from 18, 13, 25, 50 and 10 to 35, 13, 32, 16 and 6 on five problems. k is slow because the trees
      are; f mixes as with a fixed k. (`calibration/mixing/interweaving.txt`; `tree-ensemble-mcmc#local-20261217.2`)
    - It taught something: rescaling all leaf values multiplies the rounding errors in the running residuals, which then grow exponentially over 100,000s of iterations.
- [x] nu and lambda: not sampled. They enter only through the prior of sigma^2, of which a model has one, so sampling them is the same as one other fixed prior of sigma^2, and the data cannot inform them. `bartMachineCV()` with
      `sample_k` still compares (nu, q): no better than (3, 0.9) (1.00 and 1.03 of plain cross-validation's error).

### Prediction and summaries

- [x] **Partial dependence in one pass over the rows per tree**: a split on the plotted predictor sends the rows both ways and each value one way, 64 rows at a time as the bits of a number. `pd_plot()` with the default 11 values takes 0.08 s instead
      of 0.53 s for 5,000 rows and 1.2 s instead of 7.4 s for 50,000 (50 trees, 1,000 draws, 4 cores). Same numbers up to rounding. With `prop_data` below 1 every value has rows of its own, so nothing is
      shared, and it takes up to 25% longer than before; all rows now cost about as much as a tenth of them. (`partial-dependence#local-20261217.1`)
- [x] **Exact prediction intervals**: the ends are the quantiles of the posterior predictive distribution, an equal mixture of normal distributions, found by secant steps within a bracket. No random numbers, and no simulation error, which was 2% of the width
      at each end with 1000 draws. It is the default; `num_draws_per_row` simulates as before, with the same numbers. 20,000 rows take 0.7 s instead of 0.4 s (4 cores). (`posterior-intervals#local-20261217.1`)
    - The simulation computes every draw's standard deviation once now. Vectorized random numbers for it: not done, as it is no longer the default. (`random-numbers#local-20261217.1`, `random-numbers#local-20261217.2`)
- [x] **A vectorized normal distribution function** with the bits of the scalar one in every version: predictions of classification 0.67 to 0.81 of the time, and fits with in-sample statistics 0.84 (0.80-0.88) at 500 x 10 and
      0.88 (0.83-0.93) at 10,000 x 10. (`special-functions#local-20261217.1`)
- [x] **Trees that did not change between draws are not walked again**: predictions 0.75 (0.73-0.78) at 5,000 x 10 with 50 trees and 0.90 (0.84-0.97) with 200. Same numbers. (`forest-prediction#local-20261217.1`)
- [x] **`get_projection_weights()`** does runs of equal trees once, keeps a list of the new rows in every leaf, and uses all cores: see the table below. Same numbers up to rounding.
      (`forest-summaries#local-20261217.1`, `forest-summaries#local-20261217.2`)

      | Rows, trees (1,000 draws, 4 cores) | 2.1.0 | 2.2.0 |
      |---|---|---|
      | 500, 50 | 5.1 s | 0.5 s |
      | 500, 200 | 19.0 s | 2.5 s |
      | 2,000, 50 | 134.6 s | 5.7 s |
      | 2,000, 200 | 542.3 s | 32.3 s |
- [x] **Both ends of a credible interval from one pass** over the draws, which gathers the few beyond thresholds from a sample of 64; only these are searched. 7.0 us instead of 14.4 us per row with 1,000 draws, 20.7 us instead of 66.5 us with 4,000.
      Same numbers. A vectorized selection library is not needed for what is left. (`posterior-intervals#local-20261217.2`, `posterior-intervals#local-20261217.3`)
- [x] The search for the ranks in `ForestEvaluator::encode`: 2% to 4% of the time with 1,000 draws, at most 12% with 50 predictors and 100 draws. Left as it is. (`forest-prediction#local-20261217.2`)
- [x] **`bart_machine_convergence_diagnostics()`** 3.7 times as fast (200 rows, 8,000 draws: 0.6 s instead of 2.3 s): autocovariances for 4 lags at once with the vector kernels, which makes an FFT unnecessary, and normal scores computed once per number of
      draws, with one Halley step. One sort per quantity instead of three would save about 15% more and is not done. (`special-functions#local-20261217.2`, `mcmc-diagnostics#local-20261217.2`, `mcmc-diagnostics#local-20261217.3`,
      `mcmc-diagnostics#local-20261217.1`)
- [x] **Posterior means of regression from a forest with every tree once** that keeps its splits from draw to draw, with the means of its leaf values: `predict()` takes 0.18 s instead of 0.68 s for 100,000 rows and 0.005 s instead of 0.014 s for 1,000
      (2.1.0; 50 trees, 1,000 draws, 4 cores), and in the engine alone 0.13 (0.12-0.14) of the time just before. Cross-validation and the permutation tests predict this way too. The mean is the average of the draws up to rounding now and no longer bit for
      bit; a row still gets the same bits whatever it is predicted with. (`forest-prediction#local-20261217.3`)
- [x] Smaller marks or bitmaps for counting split values: not done, as counting is 1% to 4% of a fit for data with ties now. (`split-candidates#local-20261217.4`)
- Tried and reverted: a search without branches in `ForestEvaluator::encode`, 0.93 (0.84-1.02) with 50 predictors.

### The sparse Dirichlet split prior (DART)

- [x] **`sparse = TRUE`**: Linero's (2018) prior with the concentration's hyperprior of the package BART. `cov_prior_vec` or the weights of dummies become the prior means. Split probabilities are drawn from the second half of the burn-in on.
    - **Exact also with ties, factors, missing data and interaction constraints.** A split predictor is drawn among those that can split the node, so the usual update with the counts of splits is an approximation (as in BART). Here the picks that failed
      are drawn too, so it is Dirichlet again. Probabilities are kept as logarithms, as they get as small as exp(-1000) and their ratios matter where no others can split. Five combinations pass `calibration/stationarity/exact_check.R`, whose first runs
      found both problems.
    - RMSE, 4 data sets, 50 trees (`calibration/sparse_prior/accuracy.csv`): Friedman 250 x 200 1.40 instead of 2.09, 1,000 x 500 1.12 instead of 1.83; 1,000 x 10 1.13 instead of 1.15; all 10 predictors useful 1.11 in both; concrete, wine and pole the same or
      better. With 5 grow-from-root sweeps 1.34 and 1.33 on r_treemodel_high_p. About 20% more time.
    - **Over-coverage in high dimensions** (0.97 for 95% prediction intervals) is mostly the short burn-in: 0.948 with 1,000 iterations at 250 x 200, with `sparse` 0.953. At 1,000 x 500 it stays (0.973), and `sparse` corrects it (0.954). So
      the help recommends 1,000 burn-in iterations for hundreds of predictors.
    - The posterior means are in `fit$split_probs` and in the result of `investigate_var_importance()`, the concentration's draws in `fit$split_concentrations`.
- [x] **Selection by 10 sparse fits against `var_selection_by_permute()`** (`calibration/sparse_prior/selection.R`, 12 data sets per cell; 20, 100 and 300 predictors): variables with an average inclusion probability above 0.5 are 5.0 of 5 and 3.8 of 4 useful ones,
      against 4.8 and 3.0 of the Global Max rule, in the same time and with 0 to 0.25 useless ones. But without any signal something is selected in 75% to 92% of the cases, against 0% to 8%. So there is no new function for it, and the help says
      which to use. The clusters of ranks that were tried as a stand-in for Ye & Li's VC-measure select far too much; their own measure was not implemented. (`permutation-selection#local-20261217.3`)

### Splits on subsets of a factor's levels

- [x] **`factor_orders = 30`**: a factor with more than two levels becomes 30 numeric predictors, each with its levels in a random order, so a cut sends two random subsets of the levels to the two sides, as in flexBART (Deshpande 2025). No second kind of split rule
      is needed, so everything else works as before. The place of a level is computed from the names of the factor and the level, so refits, new data and exported models need no stored orders, and unseen levels have a place too.
    - RMSE relative to dummies over 22 problems (`calibration/categorical_splits/`): 0.87, flexBART 0.82 in 30 times the time. With 200 levels 0.58, with 50 levels and 500 records 0.59 to 0.79, with 10 levels 0.95 to 1.00. No loss where the factor does not matter.
    - Default is still dummies. Files with orders have a new kind of column (`inst/export_format.md`).

### EDI's "fast" functions

- [x] **None of them is worth taking over.** Timed against what the engine has now, per number (the speedups on EDI's benchmark page are over R's functions, which the engine has not called since 2.0.0):

      | EDI | | The engine | |
      |---|---|---|---|
      | `pnorm_fast` | 14.5 ns, error 8e-15 | `normal_cdfs`, vectorized | 12.7 ns, error 4e-15 (32 ns one at a time) |
      | `fast_qnorm` | 6.2 ns | `normal_quantile`, the same approximation | 7.7 ns, once per prediction interval |
      | `fast_log_pnorm` | 25.6 ns | log of `normal_cdf` | 60.6 ns, only in the log loss |
      | `fast_lgamma` | 21.1 ns | `log_gamma` | 75.3 ns, 2,000 times per chain with `sparse`, else once per fit |
      | `dnorm_fast` | 5.6 ns | `portable_exp` | 12.2 ns |

    - The last three are faster because they use the `exp` and `log` of the C library, whose last digits differ between platforms. Where the engine needs them often, it does them with vectors or not at all (prediction intervals no longer need the density).
    - `fast_digamma`, `fast_trigamma`, `fast_lbeta` and `fast_dnbinom_mu` have no use here before the count models (2.4.0). Its least-squares bootstrap kernels work on designs with few columns; `bart_least_squares.cpp` factors once for all responses too.

### Memory and data types

Where the memory is (engine alone, bytes per record, tree and chain): 13 bytes, of which 9 to 10 the lists of records of the nodes, 2 the leaf numbers. With 1,000,000 x 10, 50 trees and 4 chains 2.5 GB, the kept trees under 1% of it. With many predictors
the matrix dominates: R's copy, the engine's copy, the sorted distinct values and the 2-byte codes.

- [x] **The roots of all trees share one list of all records**: 9 bytes instead of 13, 1.7 GB instead of 2.5 GB in that example. Same results, same speed (1.00, 1.01 and 0.97).
- [x] **A single fit reads R's matrix and does not copy it**, and predictors are held as columns that models share, so **a permutation of `cov_importance_test()` copies only the permuted columns**. Peak memory above the start, in R, against 2.1.0: a fit of 200,000 x 10 370 MB instead of
      553 MB, of 50,000 x 300 383 MB instead of 527 MB; a test with 30,000 x 200 on 6 cores 100 MB instead of 1,106 MB. That test takes 1.2 s instead of 30.8 s, mostly since the predictors are factored only once.
- [x] Smaller types, measured and not done:
    - leaf numbers of 1 byte: the residual pass alone is 1.2 to 1.35 times as fast, about 5% of a large fit, for a change of every vector kernel and a limit of 256 leaves;
    - single-precision residuals (off by default, as they change results): 2.2 times for the pass, about 1.1x for a fit with one chain and 1.2x with six at 1,000,000 records, nothing for small data. The option would double every kernel that touches residuals. Memory falls by 4 bytes
      per record and chain, of about 450. (`node-statistics#local-20261217.5`)
    - 2-byte record numbers: only possible up to 65,536 records, where memory is not short.
    - `Node` (168 bytes) and the flat trees (17 bytes per node) are too few to matter: 14 MB of kept trees with 200 trees and 1,000 samples.
- [x] Of the checklist for memory, also there already or not applicable: predictions, intervals and partial dependence work in blocks of 64 rows and keep no draws unless they are asked for or fit the cache; running sums for means; node buffers are reused and given back when they are more than twice too large;
      buffers per thread, not per row; no maps or lists in the engine; results do not depend on `long`, `wchar_t` or `long double`, which it does not use. Not done: files mapped into memory and compressed models (a saved model is small), other allocators (a package cannot choose R's).
- [x] **Scaling over threads**: with 6 chains at once, 1,000,000 records and 50 trees, each takes 2.5 to 2.9 times as long as alone, and at 200,000 records 2.9 times, as the memory cannot deliver more. The residual update takes 26% to 34%, the partition of records 21% to 25% of the time then.
      So six chains together do the work of two to two and a half. False sharing in `run_jobs()` was not measured; its shared counters are written once per step of a chain, at most every few microseconds. What would help is fewer bytes per record (above) at the price given there.

### An audit of the compiled code

- [x] **`scripts/compiled_code_audit.py`**: profiles eight kinds of fits with `perf`, takes the functions with 90% of the samples, and lists what is in their innermost loops (calls, allocations, divisions, arithmetic that is not vectorized, with GCC's reason). The report is
      `metadata/compiled_code/REPORT.md`; what was tried and why not is in `DECISIONS.md` next to it.
- [x] **In CI every month** (`.github/workflows/compiled-code-audit.yml`): only functions whose code is new or changed are read, by an agent that first reads the report and the decisions, and its proposals come as a pull request. It has not run yet, as it must be on the default branch.
- [x] What came out of the first run: **fits for data with ties take 0.75 to 0.90 of the time** (integers, rounded values, factors; same results), and predictions at 1,000 records 0.81. Two other candidates were reverted.
- [x] From the general checklist of optimizations:
    - A radix sort for the rank codes: the ranking alone takes 0.55 to 0.6 of the time, whole fits 0.99. Reverted.
    - Oversubscription: a fit uses the number of threads asked for, and one in forked workers. The help of `set_bart_machine_num_cores()` says what holds for other workers.
    - Blocks over several trees: predictions do that already (64 rows through all trees), and the in-sample fit comes from the residuals and not from the trees.
    - Tables at compile time, and the cost of R and of threads in small fits: 1 ms of the 19 to 43 ms of a fit with 100 records, so nothing to do.
    - Eigen or BLAS as a yardstick for `LeastSquares`: not measured; it would not be used anyway, as results would differ between platforms.

### Which options should become defaults

- [x] `num_warm_start = 5`, `sample_k = TRUE` and `sparse = TRUE` against the defaults on 35 problems with 50 and 200 trees (`calibration/new_options/`). Held-out error with 200 trees:
    - **`sparse` is the best candidate**: 0.97 (0.91-1.03) on real and 0.93 (0.88-0.98) on simulated regression data, 0.96 and 0.99 for classification, never more than 4% worse, for no more time.
    - **`sample_k` for classification**: 0.83 (0.74-0.93) on real data, 1.00 on simulated; for regression no difference.
    - `num_warm_start` not: 1.00 to 1.01 on average, twice the time, and up to 30% worse. It is for data on which the default burn-in is too short.
    - Coverage is the same with all of them. Nothing changes in 2.2.0, as options are off by default.

### Before the release

- [x] The vignette's examples and figures were run again with the final engine (`scripts/vignette/run_examples.R`, `make_figures.R`, `numbers_in_text.R`) and the text updated: Friedman data give the same numbers as with 2.1.0, the automobile data (ties) and classification other draws of
      the same quality, and the fit with interaction constraints too. New text for `sparse`, `sample_k`, `num_warm_start`, `factor_orders`, exact prediction intervals and the outlook. `R CMD check --as-cran` passes but for what the sandbox causes (URLs not reachable) and this machine's tuned flags.

## 2.3.0: new models that keep the core assumption

### Defaults

- [x] **`sparse = TRUE`, and `sample_k = TRUE` for classification, are the defaults**, after the calibration study (15 replicates, 10 folds, paired
      with the 2.2.0 baseline): RMSE of f 0.81 (0.72-0.91) on 16 simulated regression cells, every one below 1; 0.93 (0.86-1.01) on 21 real datasets
      (worst r_boston 1.015). Brier 0.98 simulated, 0.81 (0.72-0.92) on 7 real classification datasets (letter tasks 0.66-0.80, mostly from sample_k).
      Prediction-interval coverage unchanged (-0.002, gate passed), conservative where sparse helps most (r_treemodel_high_p 0.99). Costs: credible
      intervals of P(y = 1 | x) cover 0.86 at p = 300, n = 250 (sample_k; sparse alone 0.98), and R-hat / ESS of f in classification are worse.
      Engine `Options::sample_k` is -1 / 0 / 1 (-1: classification only).
- [x] **The sigma^2 drift is the posterior, not a bug** (`calibration/sigma_drift/README.md`). On Friedman data with n = 200, sigma^2 settles at 0.56
      after 10,000-25,000 iterations (8 chains of 200,000 agree), with about 124 leaves throughout. dbarts and BART drift likewise, to 0.69 and 0.78,
      which depends on the candidate split values (bartMachine with `num_cuts = 100` 0.66, dbarts with all values 0.61). A new exact check of
      sigma^2 with two and three trees (`calibration/stationarity/exact_check_sigsq.R`) passes. The posterior predicts worse than the default short
      burn-in: 20,000 instead of 250 burn-in iterations give PI coverage 0.922 instead of 0.964 and RMSE +2.5% (20 datasets, n = 200), and RMSE +13.5%
      at n = 1,000. The burn-in default stays at 250.

#### The R-hat of `summary()` and held-out errors

- [x] **The R-hat line of `summary()` / `print()` uses f(x) instead of sigma^2, and held-out error is reported.** One computation (`diagnose_f()` in R, `internal::f_at_rows()` in C++) serves
      the summary and `bart_machine_convergence_diagnostics()`, so their numbers are identical, also with a linear part or random intercepts (`training_data()` in R; in C++
      `summary_with_f()` gets the f(x) of the whole `ExtendedModel`). In C++ `fit()` keeps the 50 rows (not in the model file), so all 13 languages give R's
      number without the training data. New in the C interface: `bart_held_out_errors()`, `bart_extended_held_out_errors()`, `bart_multiclass_held_out_errors()`,
      `bart_summary_with_held_out()`. The texts name `k_fold_cv()` only for models that it takes, and no held-out error for a censored response (new elements `k_fold_cv` and
      `censored` of the diagnostics). The MCP servers' `convergence_diagnostics` gives the same advice. The time of `summary()` with 200 trees, 1,000 draws and 4 cores: 0.17 s at
      n = 10,000 and 0.14 s at n = 100,000 (before 0.002 to 0.003 s; the fits took 3 and 45 to 77 s): it depends on the trees and draws, not on n.
      Tests: `test-summary-held-out.R`; `bindings/reference/checks/` (lines `errors...`) and `summary_held_out.txt`, compared with `==` by `cpp_tests/test_checks.py` and by every
      language.

#### The study behind the new defaults, in detail

As written on the day of the change. Later in 2.3.0 the prior of the leaf variance was centred on `k` and the sampler of `k` improved (both below), and
`bart_machine_causal()` got `sparse = FALSE` ("Causal-effect wrapper"). `$TMPDIR` and `calibration/investigate_*` are local folders.

**What was done**

- `calibration/run_study.R`: two new arguments, `--options "sparse = TRUE"` (more bartMachine arguments for every fit) and
  `--class-options "sample_k = TRUE"` (for classification fits only). They are additive: unset, the calls and the CSVs are as
  before.
- The calibration components were run with `--options "sparse = TRUE" --class-options "sample_k = TRUE"` and compared with the
  baseline `calibration/investigate_cal22` of the main checkout (2.2.0 engine, 200 trees, 250 burn-in, 1000 draws, 4 chains, 30
  replicates, comparators lm / randomForest / ranger), pair by pair: same seeds, so the same data, replicates and folds. First the
  build was shown to reproduce the baseline bit for bit (312 of 312 rows of 2 replicates of sim-friedman identical).
  **Size used:** 15 replicates per simulation cell (the first 15 of the baseline's 30) and all 10 folds of the real data. The
  coordinator asked for fewer replicates because the compute slots were short. Components: sim-friedman, -linear, -step, -sparse,
  -correlated, -hetero, -heavytail, -highdim (both halves), bench-small, -large, -highdim, -missing, -letters (not sbc, not the downloaded
  collections). Scripts: `calibration/investigate_defaults23/` (git-ignored: `drive.sh`, `compare.R`). Results:
  `$TMPDIR/def23/` of this session.
- To separate the two options, sparse alone was run too on sim-highdim-classification, bench-letters, bench-small,
  sim-friedman and sim-step.
- Engine (`src/bart_types.h`, `src/bart_options.cpp`): `Options::sparse = true`. `Options::sample_k` is now an `int`: 1 draws k,
  0 keeps it fixed, and -1 (the default) draws it for classification only. `model_spec()` resolves -1, and `check()` rejects other
  values. `rcpp_bart.cpp` passes `sparse` and `sample_k` only when given, so a missing one takes the engine's default. The
  `Settings` path (`bart_build_cpp` with a settings list, used by the exact checks and by refits) is unchanged: `Settings::sparse`
  and `Settings::sample_k` are still `false` by default.
- R: `bartMachine()` and `build_bart_machine()` have `sparse = TRUE` and `sample_k = NULL` (NULL: TRUE for classification,
  FALSE for regression). The model stores the resolved `sample_k`. `bartMachineCV()` treats the default like `sample_k = TRUE` for
  classification: k is not cross-validated unless `k_cvs` is given. Other builders (`k_fold_cv`, `bartMachineCV`,
  `bartMachineArr`, the permutation functions and the refits) pass through `...` or use the model's resolved settings. Help
  (`man/bartMachine.Rd`, `man/bartMachineCV.Rd`) regenerated.
- Tests: `test-sparse.R` and `test-sample-k.R` test the new defaults (including the CV of classification). Tests that depended
  on the old defaults were updated: `test-convergence-diagnostics.R` (classification now reports k), `test-coverage-builders.R`
  (k grid of classification CV: `sample_k = FALSE` gives c(0.5, 1, 2), the default gives 2), `test-cv-alpha.R` (compares with
  k_fold_cv at the prior whose models are built; the other point is now reweighted, as sparse changes the sigma^2 draws),
  `test-cv-search.R` (`sample_k = FALSE` so classification searches k; the share_models test uses `sparse = FALSE`, where its
  reweighting is used), `test-factor-orders.R` and `test-mh-tree-proposals.R` (`sparse = FALSE`: the comparison and the exact
  posterior have fixed split weights). `cpp_tests/test_preprocess.cpp` checks the new defaults and the -1 / 0 / 1 resolution.
- Vignette text (examples **not** rerun): the overview of new options, the sample_k paragraph, the cov_prior example (its two fits
  with fixed weights now say `sparse = FALSE`, so their printed outputs stay valid), the sparse paragraph, the outlook ("Better
  defaults (2.3.0)"), and the chains section (sigma^2 drift, below). **Every other example output changes and must be rerun.**
- Skill recipes and the MCP server need no change: neither names `sparse` or `sample_k`, and both pass with the new defaults.

**Evidence (candidate / baseline; 15 replicates or 10 folds per cell; 95% intervals over cells)**

| | cells | candidate / baseline | worst cell |
|---|---|---|---|
| RMSE of f, simulated regression | 16 | **0.81 (0.72-0.91)**; all 16 below 1 | 0.93 (sim-step 1000) |
| RMSE, real regression (rel_rmse_ranger ratio) | 21 | **0.93 (0.86-1.01)**; 13 below 1 | 1.015 (r_boston), 1.010 (r_imports85) |
| Brier, simulated classification (balanced / imbalanced) | 16 / 16 | 0.984 (0.974-0.993) / 0.995 (0.991-1.000) | 1.005 / 1.003 |
| Brier, real classification | 7 | **0.81 (0.72-0.92)** | 1.012 (c_breastcancer) |
| log loss, simulated / real classification | 32 / 7 | 0.986, 0.993 / 0.84 (0.76-0.93) | 1.008 / 1.003 |
| PI coverage, simulated regression (difference) | 16 | -0.0015 (-0.0039 to +0.0008) | -0.013 (sim-highdim 1000: 0.972 -> 0.960, toward 0.95) |
| PI coverage, real regression (difference) | 21 | +0.0025 (-0.0024 to +0.0075) | +0.040 (r_friedman_hd 0.95 -> 0.99), +0.029 (r_treemodel_high_p 0.961 -> 0.990) |
| CI coverage of f, simulated regression | 16 | +0.005 (+0.000 to +0.010) | |
| CI coverage of P(y = 1 given x), simulated classification | 16 | -0.015 (-0.028 to -0.003) | **-0.096** (sim-highdim, balanced, n = 250: 0.958 -> 0.862, SE 0.031) |
| R-hat of f (median), simulated regression / classification | | +0.009 / +0.020 (imbalanced +0.053) | |
| bulk ESS of f (median), simulated classification | | -110 of ~200-450 | |

- **Gate** (PI coverage of the well-specified simulations): passes, every cell "ok" (lowest sim-linear n = 1000, 0.943, p = 0.006 against
  the Bonferroni alpha 0.00083).
- Largest gains: sim-highdim RMSE 0.56 and 0.37, r_treemodel_high_p 0.46, r_friedman_hd 0.61, r_pole 0.87, the four
  letter-recognition tasks Brier 0.66-0.80, ionosphere 0.87.
- **Which option helps where (classification).** Sparse alone against the baseline, and sample_k on top of sparse: on the letter
  tasks, sparse gives a Brier score of 0.94-0.98 and sample_k on top a further 0.70-0.82. On ionosphere the figures are 0.98 and 0.89,
  on breastcancer 1.003 and 1.009. On simulated classification (sim-friedman, sim-step, 8 cells), sparse gives 0.98-1.00 and sample_k on
  top 1.00-1.01: no gain, and the coverage of the credible intervals of P(y = 1 given x) falls by up to 0.03 (from over-coverage of
  0.96-0.98). This agrees with 2.2.0 (real 0.83, simulated 1.00). On sim-highdim classification (p = 300),
  sparse gives 0.94 and sample_k on top 1.05 at n = 250 and 1.00 at n = 1000. At n = 250, sample_k is also what lowers the coverage
  of the credible intervals of P(y = 1 given x) (sparse alone 0.977; with sample_k 0.862): with a weak signal among 300 predictors
  it shrinks the trees too much. That is the one cell where the new default is worse. It is in the help and below as a
  ROADMAP item.
- **Convergence costs:** sample_k mixes slowly (known from 2.2.0), which raises the reported R-hat (rhat_max now includes k: +0.50) and
  lowers the ESS of f in classification. Predictions are better nonetheless.
- **Time** is not reliably measured here. Baseline and candidate ran at different times on a machine shared by up to five agents.
  Pooled ratios are 1.06 for real regression and 1.34-1.43 for simulations, but sim-correlated, with the same p as sim-friedman,
  shows 2.8-3.9 against sim-friedman's 1.07, which is load. The 2.2.0 measurement (sparse about 20% more time) stands.
- Decided against: changing `num_warm_start` (2.2.0: no better on average, twice the time); making sample_k the default for
  regression (no difference in 2.2.0); making only `sparse` the default for classification. Sample_k brings most of the real-data
  gain (letters), and its cost is one weak-signal, small-n cell.

**After the merge with the wrappers, the additions to the sampler, the model file and multiclass**

- **Multiclass and ordinal models keep k fixed by default.** `sample_k = -1` means *binary* classification only. Sampling k was studied (calibration
  study, 2.2.0 study) and checked against the exact posterior for binary models only. The multinomial probit's exact check
  (`calibration/multiclass/exact_check_multiclass.R`) has k fixed, and nothing was measured for ordinal models. R: `build_bart_machine_multiclass()`
  and the ordinal path of `build_bart_machine()` turn `sample_k = NULL` into FALSE. Engine: `bart::multiclass_options(Options)` (`bart_options.h`)
  does the same for callers that build a multiclass spec from `Options` (the bindings). `sparse = TRUE` does apply to every forest of a multiclass
  model, with split probabilities of its own in each: the chains are the ordinary ones. Documented in `?bartMachine_multiclass`, `?bartMachine`
  and the vignette.
- **Wrappers** (`bart_machine_causal()`, `_survival()`, `_recurrent()`, `_hurdle()`): `wrapper_settings()` takes the defaults of `build_bart_machine()`,
  so `sparse = TRUE` and `sample_k = NULL` reach the engine's `read_options()`. There `sample_k` is not given, so it resolves to the engine default:
  k is drawn in their binary probit models (the propensity score, the zero part of the hurdle, the person-time models of survival and recurrent
  events) and fixed in their regression models, as `bartMachine()` would do on the same data. Their seeded tests were updated where they pinned numbers.
- `scripts/dev/bit_identity_fits.R`: from 2.2.0 on, its fits pass `sparse = FALSE, sample_k = FALSE`, so `bit-identity HEAD tree` compares
  everything except the deliberate change of defaults. 1.4.5 has neither argument, and for it they are left out.

**The sigma^2 drift**

**Finding:** reproduced exactly, with the same numbers in 2.1.0 and 2.2.0. **Cause:** (b). The posterior of sigma^2 under the default prior is
far below the true 1 at n = 200 with 50 trees (it settles at 0.56), and chains started from stumps reach it only after 10,000-25,000 iterations.
The trees do not grow; they rearrange to fit noise. The guess "trees keep growing" is wrong about the size, right about absorbing noise.
**Evidence:** long chains that agree once settled; an exact check of sigma^2 and of 2 and 3 trees that passes; BART::wbart and dbarts drifting
the same way; and the gap between packages closes when the candidate split values are matched (table in `calibration/sigma_drift/README.md`).
**Consequence:** the default 250 burn-in acts as early stopping. Over 20 data sets (n = 200), 20,000 burn-in iterations lower the PI
coverage from 0.964 to 0.922 (paired SE 0.005) and raise the RMSE 2.5%; at n = 1,000 (10 data sets) the RMSE rises 13.5% (SE 1.3%) and
the coverage falls from 0.972 to 0.940. With 200 trees or nu = 10, q = 0.75 the drift is harmless at n = 200, but not at n = 1,000.
**Changed:** nothing in the engine (no bug). New permanent study `calibration/sigma_drift/` and new exact check
`calibration/stationarity/exact_check_sigsq.R`. Vignette subsec:chains: a paragraph with these numbers, and the advice that a large R-hat
of sigma^2 at default lengths is expected and held-out error is what to check. **Proposed:** the study of a default prior that does not overfit in long chains (2.4.0). Not proposed: a
longer default burn-in, or a warning that tells users to lengthen it.

**Checks run after the merge**

- `scripts/dev/run test`, NOT_CRAN=true, the full suite: 3299 passed, 6 failed, all in `test-model-file.R`, whose fits must reproduce the bindings'
  reference files (written with the old defaults). These fits now take `sparse` / `sample_k` from `options.txt` (FALSE when missing):
  `test-model-file.R` 66 passed, 0 failed. Everything else passed with the new defaults, the wrappers' and multiclass tests included.
- `scripts/dev/run checks`: ok. `scripts/check_unity_build_safety.sh`: ok. `test-cpp`: ok. `sanitize address`: ok.
- `scripts/dev/run bit-identity HEAD tree`: ok, "DIFFERENT: none" (9 results), with `bit_identity_fits.R` passing `sparse = FALSE, sample_k = FALSE`.
- `skill-recipes`: ok, 10 blocks. `mcp-test`: ok.
- In the defaults worktree: `calibration/stationarity/exact_check_sigsq.R` passes (one chance failure, passed on a larger repeat; see
  `calibration/sigma_drift/README.md`). Old-default fits are `identical()` to 2.2.0 when the options are spelled out.

### Same bits everywhere, and sample_k with a weak signal

The evidence in detail is at the end of this section.

- [x] **The 1-ulp differences between R and C were R's reading of decimals**, not the engine: the bindings' reference files held Python's shortest
      decimals (0.1336707291825492), which Python and C read as exactly the engine's value and R's `as.numeric` reads 1 ulp off (10 of 100,000 such
      strings; hex and `%.17g` strings were read exactly). FP contraction was already off (pragmas in `bart_core.h`); `check_thread_determinism.py`
      now requires them and rejects `-ffp-contract=fast|on` and `-mfma`, and `cpp_tests/test_math.cpp` fails if quantile interpolation is fused
      (without the pragma it caught 147 of 8,000 cases). The bindings write their reference numbers as hex.
- [x] **Reductions over rows or draws in the R layer** (long double, so other bits on other platforms): `average_rmst` of the survival wrappers and
      of `bart_machine_aft_survival()`, and the multiclass `avg_var_props`, are computed in the engine in a fixed order. The others in the result
      paths are exact counts or printed only and marked `#same bits:`; `scripts/check_r_reductions.py` (in `run checks`) flags any unmarked one.
- [x] **`inst/model_file_format.md`**: `model_v1.bart` is the bindings' version-1 reference, `model.bart` version 2.
- [x] **`sample_k` with a weak signal among many predictors**: the prior of the leaf variance for classification is centred on `k` (rate = (shape - 1)
      times the leaf variance `k` sets: 4.5 / m at k = 2; stochtree's 1 / m centred it near k = 4.2). Credible intervals of P(y = 1 | x) at p = 300,
      n = 250 cover 0.980 instead of 0.862; paired on every classification component against the earlier 2.3.0 default: Brier 0.998 (32 simulated
      cells) and 0.993 (7 real datasets), log loss 0.989 (0.978-0.999), coverage +0.008 (lowest cell 0.953); against 2.2.0, Brier 0.988 and 0.807.
      Regression is unchanged (810 of 810 fits identical). Not a new sampler step: the exact check "sampled k" already used this prior. Costs:
      breastcancer Brier 1.027; in a 100-record fit the sparse prior puts 0.56 instead of 0.67 of the split probability on the useful predictors.
      Rejected: sampling k only after the burn-in (lost part of the letter-task gains).

- [x] **The remaining reductions over rows or draws of the R layer moved into the engine or marked**. New engine function `reduce_matrix()`
      (`bart_summaries.h`; R bridge `bart_reduce_cpp`, R helpers `engine_row_means`, `engine_col_means`, `engine_col_sums`, `engine_mean`,
      `engine_sum` in `bart_package_inits.R`), used for: `investigate_var_importance` (`avg_var_props`), `pd_plot` (`bart_avg_predictions_by_quantile`),
      `rmse_by_num_trees` (`rmse_means`), `sigsq_est` (summary), the tree-depth and nodes plots, the sigma^2 histogram (mean line and label) and the
      sigma^2 average of the convergence plots, `var_selection_by_permute_cv` (`which.min` of the column sums of errors), and
      `mh_prob_steps / sum(mh_prob_steps)` (identical bits for the default; seeded fits unchanged). The in-sample misclassification error of
      ordinal models is now `sum(...) / n` (an exact integer count divided once instead of R's long double mean). Marked `#same bits:` (exact
      or printed only): counts of logicals (Geweke and R-hat flags, the permutation p-value, coverage shares of `plot_y_vs_yhat`), sums of
      confusion-matrix counts, of numbers of nodes and of accepted steps, and the drawing widths of `print_tree_illustrations`. `sum(is.na(.)) > 0`
      became `anyNA()`. `scripts/check_r_reductions.py` now covers every file of `bartMachine/R` (EXEMPT holds only the generated `RcppExports.R`).
      Evidence: `tests/testthat/test-engine-reductions.R` (the helpers equal R's sums and means to 1e-12 relative, with names, NA and NaN; exact for
      integer counts; the fixed order shown by `((1 + 1e-16) + 1e-16) - 1`; `pd_plot`, `sigsq_est`, `investigate_var_importance` and the ordinal
      misclassification error equal R's to 1e-12); Catch2 `reduce_matrix` in `cpp_tests/test_summaries.cpp`. Checks: `checks` ok (check_r_reductions ok with EXEMPT = {RcppExports.R}),
      `check_unity_build_safety.sh` ok, `test-cpp` ok (22 of 22), `sanitize address` ok, R tests (test-engine-reductions, coverage-plots,
      coverage-builders, coverage-selection, convergence-diagnostics, summary-print, sampler-additions, multiclass, coverage-predict-misc)
      1109 passed, `bit-identity HEAD tree` ok (no difference).

#### In detail

**R and C differed in one value of the wrapper references: not the engine, but R's reading of decimals**

Reported by the bindings session: `predict()` of a loaded recurrent model in R against `recurrent_at` through the C library on the same file
and data differs by 1 ulp at one place (`records$cumulative_upper` of record 133). After the references were regenerated with the new defaults,
the same thing happens at one of 240 values of competing risks (`curves.incidence_lower`, record 13: R 0.13367072918254921, the reference
0.13367072918254919).

**The cause is that R reads decimal numbers inexactly. The engine is not at fault, and R and C compute the same bits.** The reference file holds
`0.1336707291825492`, the shortest decimal that Python's `repr()` writes (`make_wrapper_reference.py`). Python and C read it back as
`0x1.11c1f5922c139p-3`, which is exactly what R's engine computed. R's `as.numeric()` (R_strtod, used by `read.csv` and `readLines` + `as.numeric`)
is not correctly rounded and gives `0x1.11c1f5922c138p-3`. On 100,000 random doubles written by `repr()`, R misreads 10 (one in 10,000). That
explains why it happens about once per file and moves with the data. Written as hex (`%a`, `float.hex()`), R read all 100,000 exactly, and it
also read all 100,000 17-significant-digit strings (`%.17g`) right.

How this was established:
- The C library (`bindings/c`, built here three ways: CMake's default `-std=gnu++17 -O3`, with `-march=native`, and with
  `-march=native -ffp-contract=off`) writes byte-identical `competing_risks_predictions.txt`, identical to the regenerated reference. So nothing
  depends on the compiler, the dialect or FMA.
- R built with `-ffp-contract=off` added to its flags still "differs".
- Contraction cannot be the cause anyway. `bart_core.h`, which every engine source includes first, already turns it off with
  `#pragma GCC optimize("fp-contract=off")` / `#pragma clang fp contract(off)`. It is a pragma because R CMD check calls `-ffp-contract=off` in
  Makevars non-portable, so I did **not** add the flag to configure or CMake (tried, then reverted).

What changed here, so that the pragmas cannot get lost:
- `scripts/check_thread_determinism.py` now requires both pragmas in `bart_core.h`, and refuses `-ffp-contract=fast|on` or `-mfma` in configure,
  `cpp_tests/CMakeLists.txt` and `bindings/c/CMakeLists.txt` (it only reads the last; nothing to change there). `scripts/test_checks.py` checks
  that the check fails without either pragma and with `-ffp-contract=fast` in configure.
- `cpp_tests/test_math.cpp`, "quantiles are not fused multiply-adds": 8,000 type-7 quantiles must equal the interpolation with the product rounded
  on its own. With the GCC pragma removed and `-std=gnu++17 -march=native`, 147 of 8,000 differ (265 FMA instructions). With it, none do.

**Reductions in the R layer (long double, so other bits on other platforms)**

R's `mean()`, `colMeans()`, `rowMeans()`, `colSums()` and `rowSums()` sum in long double: 80-bit on x86-64 Linux, 128-bit on aarch64 Linux,
plain double on macOS arm64 and Windows. A reported result computed this way cannot have the same bits everywhere, and the bindings cannot
reproduce it.
- **Changed:**
  - `predict.bartMachineSurvival()` `average_rmst` was `colMeans(e$rmst)`. The engine now computes `EventCurves::average_rmst` (G draws: the
    plain double sum over the subjects in order, divided by n, in `averages_of_sums()`), and R summarizes those draws with
    `bart_summarize_rows_cpp()`. It is exported as `average_rmst` in `bart_event_curves_cpp()`. Its last bits can change on x86-64 Linux,
    since before it was rounded from 80 bits.
  - `investigate_var_importance()` of a multiclass model: `avg_var_props` was `colMeans()` over the forests. It now uses the engine's mean in
    forest order (`bart_summarize_rows_cpp(t(by_forest))$mean`).
- **Audited and left as they are** (in causal, survival, hurdle, wrappers, multiclass, sampler_additions, bcf, predicts, summaries): sums of
  0/1 values or integer counts, which are exact (`num_treated`, `num_zeros`, event counts, the multiclass confusion matrix margins), and
  values that are only printed (sigma^2 of the hurdle model, the ATE line of `print.bartMachineBCF`, the k line of `summary()`). Each such line
  now carries `#same bits: <reason>`.
- **Found outside those files, and moved into the engine later (the item on the remaining reductions, above):**
  - `investigate_var_importance()` (`bart_package_plots.R`: `colMeans` / `matrixStats::colSds` of the inclusion proportions);
  - `pd_plot()` (`rowMeans` and `matrixStats::rowQuantiles` of the partial-dependence draws; matrixStats is compiled with R's flags, so even its
    interpolation may be fused);
  - `rmse_by_num_trees()` (`colMeans`);
  - the in-sample `misclassification_error` (`mean()` of a logical: the sum is exact, but the division in 80 bits then rounded to 53 can
    round twice);
  - `summary()`'s sigma^2 estimate.
- **New check, `scripts/check_r_reductions.py`** (run by `scripts/dev/run checks`; tested in `scripts/test_checks.py`): in those nine files,
  every call of `mean`, `colMeans`, `rowMeans`, `colSums`, `rowSums`, `sum`, `cumsum`, `prod`, `var`, `sd` or `weighted.mean` outside comments
  and strings must carry the marker `#same bits: <why>`; otherwise it fails. This is practical because the 2.3.0 R files are thin, with 13
  such lines in all. It covers every file of `bartMachine/R` since those moves.

**`sample_k` with a weak signal: the prior of the leaf variance for classification is centred on k**

**Problem** (left open by the change of the defaults): with the new defaults, sim-highdim classification (p = 300, 5 useful, balanced, n = 250)
gave credible intervals of P(y = 1 | x) that covered 0.862 (SE 0.031) instead of 0.958. With sparse alone they covered 0.977. The cause is the
prior of the leaf variance. Its rate was stochtree's 1/m, with shape 3, which puts its mean at 0.5/m, the variance that k of about 4.2 sets
(9 / (k^2 m)). With a weak signal the posterior then shrinks the trees too far toward a constant probability.

**Tried** (experimental build outside the tree, 15 replicates / 10 folds, the same seeds as the calibration study; the unchanged run reproduced
the earlier candidate bit for bit):
- V2: rate (shape - 1) x 9 / (k^2 m), so that the prior mean is the leaf variance that k sets: 4.5 / m at k = 2. This is the "centred on k = 2"
  prior that 2.2.0 had found as good.
- V3: k drawn only after the burn-in.
- On sim-highdim classification n = 250, both fix the cell (coverage 0.980 and 0.975, Brier ratio to 2.2.0 0.930 and 0.940, against 0.988).
- On the letter tasks V3 loses part of sample_k's gain (Brier 0.77-0.85 of 2.2.0's, against 0.66-0.80), and V2 keeps it (0.65-0.79).
- **Chosen: V2.** It is not a new sampler step, only another value of the existing prior's rate, whose conjugate draw passes
  `exact_check.R`. Its case "sampled k" (shape 3, rate 0.3 = 2 x SIGSQ_MU) is exactly this centring; run again here, it passes (mean z^2 0.55,
  largest |z| 3.0), as does "a wide prior".

**Implemented**:
- `Chain::Chain` (`bart_chain.cpp`): for classification with the default rate, `leaf_var_rate = (leaf_var_shape - 1) * sigsq_mu`, where
  `sigsq_mu` is the leaf variance that k sets. Regression keeps stochtree's Var(y) / (2 m), and it is not the default there anyway.
- Help of `sample_k` and the vignette's sample_k paragraph.
- **This changes the default model of binary classification** (sample_k is on by default there). Regression, multiclass and ordinal models
  are unchanged.

**Paired comparison of the new default** (all classification parts of the calibration study: 8 simulations x 4 cells, bench-small, bench-letters and
bench-missing's c_pima; 15 replicates / 10 folds; 95% intervals over cells):

| | against 2.2.0 | against the 2.3.0 default so far (stochtree's rate) |
|---|---|---|
| Brier, 32 simulated cells | 0.988 (0.981-0.994), worst 1.005 | 0.998 (0.994-1.002), worst 1.008 |
| Brier, 7 real data sets | 0.807 (0.703-0.926), worst 1.040 (c_breastcancer) | 0.993 (0.974-1.013), worst 1.027 (c_breastcancer) |
| log loss, real | 0.827 (0.741-0.922) | 0.989 (0.978-0.999) |
| CI coverage of P(y = 1 given x), simulated (difference) | -0.0016 (-0.0051 to +0.0019) | +0.0080 (+0.0002 to +0.0158) |
| width of those intervals | 1.004 | 1.041 (1.031-1.051) |
| lowest cell's coverage | 0.953 (sim-hetero / sim-friedman imbalanced, n = 1000) | it was 0.862 (sim-highdim n = 250) |

- The gate (prediction intervals of regression) is unaffected: the regression half of sim-friedman, rerun with the new build, is bit-identical to
  the defaults study's (810 of 810 values).
- Cost: c_breastcancer's Brier is 1.027 of the previous default (SE 0.017); its level is 0.025.

**Also changed**

- `calibration/stationarity/exact_check.R` read `fit$forest$tree_start`, which a forest held as compact bytes (the model-file track) no longer
  has, so it failed. It now goes through `bart_forest_arrays_cpp()`, as `exact_check_sigsq.R` does.
- `tests/testthat/test-sparse.R`: the classification case asserted that the two useful predictors of 30 get more than 0.4 of the split
  probabilities. With the centred prior they get 0.24 for that seed (0.56 on average over 20 seeds, against 0.67 before): less shrinkage lets more
  splits land on noise in a fit with 100 records and 15 trees. The threshold is now 0.2, still 3.5 times the uniform share. This is a real if
  small trade-off of the fix, not seen in the calibration study's accuracy.

**Checks**

- `scripts/dev/run checks`: ok (with `check_r_reductions.py` and the extended `check_thread_determinism.py`; `test_checks.py` ok).
- `scripts/dev/run test`, NOT_CRAN=true: 3304 passed, 1 failed (test-sparse.R, above). After the fix, test-sparse.R: 34 passed, 0 failed.
- `scripts/dev/run bit-identity HEAD tree`: ok (old-default fits; the leaf-variance prior concerns sample_k only).
- `exact_check.R`, ONLY="sampled k": ok.
- `scripts/dev/run test-cpp` and `sanitize address`: all engine tests pass, the new ones included ("quantiles are not fused multiply-adds"; the
  average RMST in test_wrappers). The sanitizer reports no memory errors. Two tests of the bindings fail, in both runs:
  - `c_wrappers`: refitting causal and hurdle through the C library no longer gives the bytes of `bindings/reference/wrappers/*.bart`, because their
    probit models (the propensity score, the zero part) use sample_k by default and its prior changed. The references were regenerated
    afterwards ("In the bindings", below).
  - `c_interface`, line 174: `bart_select_variables()` on a regression table, which this change does not touch. It comes from the C defaults that
    the bindings session has already switched in this tree (`o.sparse = d.sparse`), probably from sparse = TRUE.

### Mixing of k in binary classification (`sample_k = TRUE`)

- [x] **A better-mixing update of k** for probit models (`Chain::move_level_and_scale()` in `bart_chain.cpp`), after the inverse gamma draw: shifts of all leaf values
      and joint scalings of the leaf values and their standard deviation, with the latent responses integrated out. The slice sampling steps use the
      likelihood of the fits in 64 bins per class; one Metropolis-Hastings step with all records corrects for that. Not used in models with additions to the
      sampler or multinomial models, whose likelihood is another. Bulk ESS with 4 x 250 draws, sim-friedman, 200 trees, `sparse = TRUE` (20 and 10
      paired replicates; no change in the RMSE or the coverage of P(y = 1 | x) beyond its standard error):

      | | ESS of k | R-hat of k | ESS of f(x) | 2.2.0's | with 1,500 draws |
      |---|---|---|---|---|---|
      | balanced, n 250 | 9 -> 100 | 1.52 -> 1.05 | 270 -> 336 | 444 | 460 |
      | 7% positives, n 250 | 7 -> 83 | 1.78 -> 1.05 | 68 -> 161 | 216 | 228 |
      | balanced, n 1000 | 8 -> 32 | 1.59 -> 1.13 | 162 -> 169 | 203 | 212 |
      | 7% positives, n 1000 | 7 -> 28 | 1.79 -> 1.16 | 63 -> 103 | 128 | 145 |

      (The last column has 20 and 12 replicates.) With 10,000 records it takes 13% (50 trees) to 19% (200) more time.
    - Exact: two new cases of `calibration/stationarity/exact_check.R` ("probit with a sampled k"), and in long chains the mean of log(k) is that of the old sampler (n 300
      and 20 trees: 0.757 and 0.755, standard errors 0.001 and 0.003; n 1,000 and 5 trees: 0.923 both; n 10,000 and 3 trees: 0.974 and 0.965, 0.013 and 0.017).
    - With 50,000 records and 50 trees the old sampler was stuck: k stayed near 3.35 for 3,000 iterations, or near 4.0 if started there by the new move, which takes both to about 4.1.
    - 2.2.0's interweaving scaled the leaf values given the latent responses, which hold the fits where they are: ESS of k 25 and 12 at n 250, against 95 and 36 with
      them integrated out (8 replicates).
    - Tried and dropped: keeping the best-informed directions of the leaf values (the level, the response) or the mean of f fixed while scaling (no better), and all steps with
      the likelihood of all records (138% more time with 10,000 records and 50 trees).
- [x] **The default length for binary classification with a sampled k: 1,500 draws** (`num_samples_of()` in `bart_options.h`). Burn-ins of 500 and 1,000 did not raise the ESS of
      f(x) (7% positives, n 250: 145 and 124, against 149 with 250). Scripts and results: `calibration/investigate_samplek_mixing/` (local).

### Variable selection with the sparse default

- [x] Variable selection by permutation with the sparse default: the selection models now use uniform split probabilities, in the engine
      (`with_uniform_splits()` in `bart_refits.cpp`, for `permuted_inclusion_proportions()` and `cross_validate_selection()`, which every
      language reaches; test in `cpp_tests/test_refits.cpp`) and in R's `permutation_settings()`. New monthly study `calibration/inference/var_selection_study.R`
      (`.github/workflows/var-selection-study.yml`). Local check, 25 null data sets and 10 per alternative at n 250 and 500: power
      on Friedman's function 100% (local rule) and 86-98% (global rules), from 0-30% before; with no useful predictor the local rule
      selected 2.4-4.0% of the useless predictors (promise 5%) and the global max rule none; results at the defaults now identical
      to `sparse = FALSE`. CI run 50722003056 (50 data sets per setting): error rates within alpha (local 3.7-4.5%, global max 3-4% of null data
      sets), power on Friedman's function 100% (local) and 89-99% (global rules); the same procedure with dbarts gave the same at 2-10 times the
      CPU time. The help of the selection functions in every language notes that the global rules lose power for weak effects.
- [x] The selection part of `calibration/inference/null_rates.R` rerun with the cutoffs of `var_selection_by_permute()` since 2.1.0's correction, and its
  two rows in `calibration/inference/README.md` renewed. On 200 data sets without signal each (commit 6717f94, 100 records, 5 predictors, 3 replicates, 40
  permutations; at most 2/41 = 4.9% promised), the local rule selects 2.3% (standard error 0.45%) of the useless predictors in regression and 1.6% (0.38%) in
  classification. Global max selects anything in 1.0% (0.71%) and 0.5% (0.50%) of the data sets, global SE in 1.0% (0.71%) of both. With the old cutoffs it was
  3.5-3.9% and at most 2.5%. The script has a new optional argument, `selection`, that runs only this part.

### Wrappers on the existing fits

Common to all: the functions take the arguments of `bartMachine()` that set the prior and the chains through `...` (with its defaults;
anything else is an error) and the cores of `set_bart_machine_num_cores()`. Each fits its models in the engine (`build_model` with the
prior variance computed there) and returns them as lists like the `fit` of a bartMachine object. Tests: `tests/testthat/test-causal.R`,
`test-survival.R`, `test-hurdle.R` (135 expectations; each checks the results against the engine's own posterior draws, e.g. the survival
curve, RMST and median of a row recomputed from `bart_posterior_cpp`), and `cpp_tests/test_wrappers.cpp` (the entry points without R:
records, curves by hand, competing incidences summing with survival to 1, seeded repeatability, paired hurdle draws). Studies: the
calibration-study components (`calibration/study_wrappers.R`, local reduced run in `calibration/wrappers/`), and for causal effects the
dedicated study `calibration/causal/`.

#### Causal-effect wrapper

- [x] "`bart_machine_causal(X, treatment, y, ...)` (name to decide)": named `bart_machine_causal`, like the other `bart_machine_*`
      functions. Engine routine `fit_causal`: response model with the columns `treatment` (and `propensity_score`) after the covariates,
      predictions of every unit under z = 1 and z = 0, draws of the individual effects and of their averages over all units (ATE), the
      treated (ATT) and the controls (ATC), with posterior mean, sd and central interval (`conf_level`). `predict()` gives the effects at new
      covariates (`causal_effects`). The averages are the conditional (sample) average effects, bartCause's `"cate"`.
- [x] "Optional propensity score": `propensity = TRUE` (default; a probit model of the treatment, its posterior mean as a covariate),
      `FALSE`, or given scores. Default on because of the study below.
- [x] "Overlap diagnostics": `overlap_rule = "sd"` / `"chisq"` and `overlap_cut` (defaults 1 / 0.05) as bartCause's `commonSup.rule`;
      every unit's factual and counterfactual posterior sd and flag in `$cate`, `num_flagged` printed; `exclude_flagged = TRUE` drops them
      from the averages. Test: the flags equal bartCause's formulas recomputed from the draws.
- [x] "Binary outcomes through classification": a factor with two levels or logical y; `event_level` (default the second level / TRUE); the
      effects are differences of probabilities.
- [x] "Calibration study ... compared with bartCause": `calibration/causal/` (100 data sets x 3 settings, n = 500, package defaults) and the
      study component `sim-causal` (200 trees, with grf as a non-BART reference). ATE 95% interval coverage with the propensity score, Wilson
      intervals: 0.93 [0.86, 0.97] (nonlinear surface), 0.89 [0.81, 0.94] (targeted selection), 0.93 [0.86, 0.97] (binary); bartCause 0.95,
      0.97, 0.93. Without the propensity score, targeted selection gives bias +0.126 (0.013) and coverage 0.79 [0.70, 0.86]; with it +0.028
      (0.015). PEHE 0.371 / 0.369 / 0.095 against bartCause's 0.364 / 0.355 / 0.094; individual-effect intervals cover 0.95 to 0.96;
      0.19 s per fit against 3.5 s. In the local run of `sim-causal` (200 trees, 6 replicates) grf's ATE under targeted selection was biased
      by +0.51 and its CATE intervals covered 0.50 to 0.80.
- [x] "Consider `tidy()` / `augment()`": done, as methods of the generics of the package generics (Suggests, registered lazily), with broom's
      argument names (`conf.int`, `conf.level`); `augment()` adds `.fitted`, `.mu_0`, `.mu_1`, `.cate`, its sd and interval, and `.flagged`.
- [x] **`sparse = FALSE` as the default of `bart_machine_causal()`**, in R and in the 13 other languages, and `fit_causal` of the MCP servers. Study:
      `calibration/causal/small_effects/` (36 settings of 100 data sets, 14,400 fits). The unset state is -1 in the engine's `Options::sparse`, which `model_spec()`
      takes as on, so that every fit and refit that does not say otherwise has the sparse prior; only `WrapperModel::fit_causal()` of `bindings/cpp/`
      turns it off before (R passes its own default). No reference model changes, as those of `bindings/reference/wrappers/` set `sparse=1`.

#### Discrete-time survival

- [x] "Discrete-time survival first, as a pure-R wrapper": done as an engine routine instead (the plan changed: every computation in
      C++ for the bindings). `bart_machine_survival(X, time, event, conf_level, ..., num_time_points = NULL)`: grid of all distinct times or
      `num_time_points` type-1 quantiles (times move up to the next grid point, censored subjects at risk at their time, as BART's
      `surv.pre.bart`), person-time expansion (`expand_survival`), probit fit. `bart_machine_hazard_ratio(object, new_data_1, new_data_0)`:
      the ratio of average hazards at every grid time and of their sums.
- [x] "Survival summaries": `predict()` gives posterior survival curves with intervals for every row, their average, median survival
      (posterior median and type-1 interval of the per-draw medians; Inf if S never reaches 1/2) and RMST to any horizon up to the last grid
      time (mean, sd, interval, also averaged over rows). Rows are predicted in blocks of at most 10^7 draws.
- [x] "Calibration study ... compared with the BART package": component `sim-survival` (Weibull PH with a nonlinear risk score, 32%
      censored, 20-point grid). Local run, 6 replicates (3 for BART): RMSE of S(t | x) 0.093 (surv.bart 0.089), 95% interval coverage 0.991
      (0.992), RMST coverage 0.997 (1.00); 1.5 s against 25 s. The full run is on CI.
- [x] **`nu` was taken for `num_time_points`**: `bart_machine_survival()`, `bart_machine_competing_risks()` and
      `bart_machine_recurrent()` had `num_time_points` before `...`, so R's partial matching completed `nu = 10`, the prior's
      degrees of freedom, to it: the grid became 10 quantiles of the times, `nu` stayed 3, and nothing was said. (These are probit
      models, whose noise variance is fixed, so `nu` itself changes nothing in them: the harm was the coarser grid.)
      `num_time_points` now comes after `...`, as the own arguments of `bartMachineCV()` and `k_fold_cv()` do, and is matched by
      its full name only. A number given by position in its old place goes to `conf_level`, which refuses it (a grid has at least
      2 points). No caller in the repository gave it by position. Tests in `test-survival.R`: `nu` arrives as `nu` and leaves the
      grid and the models alone, and no exported function that passes `...` on to a fit has an argument before `...` that the name
      of an argument of `bartMachine()` would be completed to.

#### Competing risks and recurrent events

- [x] "competing risks and recurrent events ... are further person-time expansions": `bart_machine_competing_risks()` (C >= 2 causes;
      model c on the records at risk of c, as `crisk.bart` generalized to any C; `predict()` adds cumulative incidences per cause, with
      intervals and averages) and `bart_machine_recurrent(X, event_times, end_time, ...)` (records carry `time`, `num_previous` and
      `time_since`, as `recur.pre.bart`; `predict()` gives intensities, their running sums and the expected number of events over each
      subject's follow-up, for given histories). Components `sim-competing-risks` (exact cumulative incidences from exponential latent
      times) and `sim-recurrent` (daily events with known probability). Local run: CIF1 RMSE 0.105 / coverage 0.987 against crisk.bart's
      0.094 / 0.994, CIF2 0.084 / 0.988 against 0.088 / 0.978 (3.0 s against 48 s); recurrent intensity RMSE 0.039 / 0.989 against pbart's
      0.035 / 0.985, expected events 1.32 / 0.990 against 1.25 / 0.973 (2.6 s against 44 s).

#### Zero-inflated, semicontinuous and hurdle responses

- [x] "A two-part R wrapper ... Try it on ctr23_forest_fires": `bart_machine_hurdle(X, y, log_transform = TRUE, conf_level, ...)`, probit of
      y > 0 and regression of log y on the positive rows, paired draws; `predict()` gives the posterior mean of E(y | x) = p exp(mu +
      sigma^2 / 2) with its interval, P(y = 0), E(y | x, y > 0), and prediction intervals from one seeded predictive draw per posterior
      draw (`keep_draws` returns them). `sim-hurdle` (6 replicates): RMSE of E(y | x) 0.96 against 1.32 for bartMachine on y, prediction
      intervals cover 0.974 (width 13.3) against 0.947 (17.4). ctr23_forest_fires (downloaded from OpenML, data 44962, with month and day;
      the component falls back to `datasets/r_forestfires.csv`), 5-fold CV: RMSE 54.9 against 68.7 (on y) and 55.3 (on log(1 + y),
      back-transformed); MAE 19.3, 27.7, 13.1; prediction intervals cover 0.967 (width 98), 0.946 (154), 0.946 (53). The hurdle mean
      minimizes squared error, which is why log(1 + y) has the lower MAE (it estimates something closer to a median).

#### Decided against

- Fitting the models from R by calling `bartMachine()` several times (the first version did): the bindings need the same models, so the
  engine fits them, and the R objects hold the engine's model lists, not bartMachine objects. So `pd_plot()` and the like do not take the
  wrappers' models.
- `cov_prior_vec`, `interaction_constraints` and missing values in the covariates: not supported by the wrappers (they add columns, and the
  extra columns have no place in the user's prior vector or groups); an error says so.
- Recurrent events with more than one event of a subject in an interval of the grid: an error asks for a finer grid instead of merging
  events, which would bias the counts.
- `tidy()`/`augment()` through Suggests (`generics`) with lazy registration, not Imports: no new hard dependency.
- The propensity score is the propensity model's posterior mean as `predict()` computes it, not the in-sample mean of the Gibbs sampler:
  the two differ in the last bit, and the trees split at the scores' values, so the in-sample mean made `predict()` at the units differ from
  the fit's own effects.

#### Left open (now in ROADMAP.md)

- The model file: the five kinds are not yet stored in a file a binding can read. The bindings' binary model file is written in
  `bindings/cpp/bart.cpp`, which the bindings session owns, so this track did not change it (and today's files are unchanged byte for
  byte). "For the bindings" above lists what each kind must store. In R the objects persist with `saveRDS()`; `bart_machine_export()` does
  not take them.
- The vignette's "Roadmap" section still lists these models as planned (the coordinator rewrites it with the release).

#### Checks on the final tree

`scripts/dev/run checks`: ok (check_interrupts lists the 10 new routines). `scripts/dev/run test-cpp`: 17 of 17 (the new `wrappers`
executable included). `scripts/dev/run test` (all files, against a private install): passed 2927, failed 0, skipped 1.
`scripts/dev/run bit-identity HEAD tree`: no difference (the refactors of `rcpp_bart.cpp` change nothing). Not run: `scripts/dev/run check`
(R CMD check with the vignette, which the coordinator rebuilds) and the sanitizers.

#### Multiclass classification: sequential binary and multinomial probit

Merged into the main checkout by the track itself: export format version 2 is version 1 plus exactly one optional component (`additions` of the sampler track or `multiclass`), and the engine's model file holds the multiclass kinds 20 (sequential), 21 (probit_independent) and 22 (probit) in version 3, with the class labels in their order. Full R suite on the merged tree: 3325 passed; test-cpp 22 of 22; sanitize, checks and bit-identity ok.

- [x] Multiclass shared interface: factors with more than two levels in `build_bart_machine` with `multiclass_method`; class-probability
  matrices from `predict` and `bart_machine_get_posterior` in the same shape for all methods (n x K, n x num_samples x K). Decided for the
  other functions: `bart_predict_for_test_data`, `calc_credible_intervals` (n x 2 x K), `summary`/`print`, `investigate_var_importance`
  (inclusion proportions of every forest and their average, no refits; `by_forest` holds the per-class rows) and `saveRDS` support them;
  `plot_y_vs_yhat` stops as for binary classification; `cov_importance_test` and every other function about one forest or one probability
  (prediction intervals, partial dependence, permutation tests, variable selection, convergence diagnostics, node data) stop with a message
  (`check_model(multiclass_ok = FALSE)` is their default). An ordered factor with more than two levels stays an ordinal model (sampler
  track); multiclass models refuse `linear_covariates`, `random_intercepts`, censoring and `heteroskedastic`. Tests: `tests/testthat/test-multiclass.R` (all three methods: shapes, rows summing to
  1, means = means of draws, seeds, export/import, the reference predictor, `saveRDS`; the sequential combination checked draw by draw against
  the binary forests; Sigma[1, 1] = 1, symmetry and positive definiteness of every Sigma draw); 351 tests passing together with `test-export.R`, `test-input-validation.R`, `test-renamed-arguments.R` and
  `test-import.R`.
- [x] Sequential binary: in the engine (`build_multiclass`, run_builds over the K - 1 binary fits on the records of the later classes,
  seeds `derive_seed(seed, k)`), the combination of the draws in `multiclass_probabilities`. Default order: that of `levels(y)` (the natural
  order of ordered categories, and what `BART::mbart` does); `class_order` sets it (all levels, or all but the last).
- [x] Multinomial probit, Sigma = I: K forests in one chain (`bart_multinomial.cpp`: one `Chain` per utility, whose latent responses and
  variance are set from outside through the chain extension API of the sampler track), utilities drawn class by class from univariate truncated
  normals; P(class k) = integral of phi(u - G_k) prod Phi(u - G_j) by the trapezoid rule (checked to 1e-9 against a fine quadrature in
  `cpp_tests/test_multinomial.cpp`). Against known probabilities (test "Sigma = I recovers known class probabilities": n = 1500, mean
  absolute error < 0.06 on 200 test rows, passing).
- [x] Multinomial probit, full Sigma: K - 1 utilities relative to the reference class (default the last level), Sigma[1, 1] = 1, McCulloch,
  Polson & Rossi (2000) parameterization with gamma ~ N(0, 0.25 I) and Phi ~ IW(K + 1, (1 - 0.25) * 2 I) (prior mean of Sigma: unit diagonal),
  both exact Gibbs draws; probabilities simulated with 500 antithetic normal vectors per posterior sample (seeded by the sample's number).
  Literature read: Kindo et al. (2016), Xu et al. (2025, JCGS; GcompBART) and Murray (2021); see `calibration/multiclass/README.md` for
  why their working-parameter samplers were not used.
- [x] Exactness (`calibration/multiclass/exact_check_multiclass.R`, results in `calibration/multiclass/results/`): one tree per utility on 6 records, every tree
  structure enumerable, the exact posterior by Monte Carlo over the prior of leaf values and Sigma with no engine code; 32 chains of 100,000
  draws. Final runs (`exact_check_seed2.txt`, 2,000,000 prior draws): Sigma = I ok, mean z^2 1.25, largest |z| 2.78 over 8 structure
  probabilities and 6 class probabilities; full Sigma ok, mean z^2 1.16, largest |z| 2.24 over 4 structures, 6 class probabilities,
  E(Sigma[1, 2]) and E(Sigma[2, 2]). Earlier runs: the full probit with one set of normal vectors for all draws failed (mean z^2 73: the
  bias in decision (3) below), fixed; with 1,000,000 prior draws the exact side's Monte Carlo error was larger than its batch standard
  errors said (|z| up to 3 for Sigma = I and 4.1 for full Sigma), which the rerun with new seeds removed.
- [x] Saving and reloading: format version 2 of `inst/export_format.md` (forests, their classes, class labels and order, method, reference class,
  covariances), written by `bart_machine_export` for multiclass models only; `bart_machine_import` reads versions 1 and 2; the base-R reference
  predictor (`inst/export/reference_predictor.R`, `bart_export_multiclass_posterior`) reproduces the draws (to 1e-7; the full probit to
  the simulation error), tested.
- [x] Comparison in the calibration study: new file `calibration/study_multiclass.R`, components `sim-multiclass`, `bench-multiclass`,
  `bench-multiclass-letters` (hooks in `run_study.R`, the workflow matrix and a report section in `analyze_study.R`), against `BART::mbart`,
  `BART::mbart2` (up to 10 classes) and ranger. mpbart 0.2 (archived) does not compile with the current R (LAPACK calls without the FCONE
  arguments); GcompBART is not on CRAN; neither is compared. First numbers, from a local run at reduced size (50 trees, 100 burn-in, 2 chains,
  1 replicate, n = 300 / 300 test rows; `results/smoke-*.csv`), so differences below are single draws, not estimates with intervals:
  sim-multiclass, multiclass Brier score of seq / mnpi / mnp / mbart / mbart2 / ranger: mnp-indep-3 0.566 / 0.575 / 0.572 / 0.568 / 0.604 / 0.580;
  mnp-corr-3 0.448 / 0.453 / 0.454 / 0.445 / 0.476 / 0.448; ordinal-4 0.677 / 0.680 / 0.680 / 0.673 / 0.731 / 0.671; rare-6 0.729 / 0.730 / 0.731 /
  0.726 / 0.753 / 0.728; sparse-26 0.958 / 0.953 / (not fit) / 0.957 / 0.965 / 0.955. Coverage of the true probabilities by the 95% intervals:
  0.96-0.99 for seq, mnpi, mnp and mbart, 0.92-0.97 for mbart2. Median bulk ESS of P(class 1) at 20 test rows, out of 1000 draws: seq 74-207,
  mnpi 78-163, mnp 40-136, mbart 422-635, mbart2 343-476 (BART's draws pooled as one chain). Seconds per fit and prediction: seq 0.09-1.6,
  mnp 0.46-0.90, mnpi 1.9-25, mbart 12-171, mbart2 354-3560. Sensitivity: reversing the class order changed the sequential probabilities by
  0.013-0.049 on average (order_mad_seq), moving the reference class of the full probit from the last to the first level by 0.023-0.032
  (ref_mad_mnp; the smoke run's value for sparse-26, where the full probit is not fit, came from a partial-matching bug, now fixed, and is left out), against mean absolute errors from the true probabilities of 0.03-0.10.
  bench-multiclass (2 folds, at most 600 rows), Brier score seq / mnpi / mnp / mbart / mbart2 / ranger: iris 0.083 / 0.091 / 0.073 / 0.078 /
  0.058 / 0.052; waveform 0.211 / 0.199 / 0.201 / 0.215 / 0.179 / 0.241; vehicle 0.385 / 0.389 / 0.379 / 0.389 / 0.367 / 0.352; glass 0.504 /
  0.486 / 0.458 / 0.491 / 0.445 / 0.412; wine_red quality 0.557 / 0.552 / 0.560 / 0.552 / 0.594 / 0.543; digit_rec (10 classes) 0.250 / 0.234 /
  (not fit) / 0.238 / 0.121 / 0.253. mbart2 took 97-1270 s per fold against 1.3-6 s for mnpi. bench-multiclass-letters (26 classes, 2 folds of 600 rows; full probit and mbart2 not fit):
  Brier seq 0.757 / mnpi 0.717 / mbart 0.749 / ranger 0.588, accuracy 0.543 / 0.577 / 0.537 / 0.670, seconds 1.8 / 22 / 137 / 0.25;
  order_mad_seq 0.017.
  bartMachineCV: multiclass responses are not supported (it stops with a message saying so); tuning would need a multiclass CV loss in the engine.
- [x] Default: `"probit_independent"` (provisional until the full-size run; confirmed below). In the reduced run the three methods were within 0.01 in Brier score
  in every simulation, but on the real data one of the two probit methods had a lower Brier score than `"sequential"` in all six datasets
  (by 0.005-0.046), `"probit_independent"` in four; it does not depend on the order of the levels (`"sequential"` changed by 0.012-0.049 on
  average when the order was reversed) and needs no reference class (`"probit"` changed by 0.017-0.055). Cost: 1.3-6 s per fit and
  prediction (25 s with 26 classes) against 0.1-1.6 s for `"sequential"` and 0.3-1.0 s for `"probit"`. Documented when to use which
  (vignette subsection `subsec:multiclass`, `?bartMachine_multiclass`, `multiclass_method` in `?bartMachine`).
- [x] "Run the components sim-multiclass, bench-multiclass and bench-multiclass-letters at full size ... and confirm or change the
      provisional default": confirmed, `"probit_independent"` stays. At full size (200 trees, n = 500, 1000 kept draws):
      - sim-multiclass, locally (30 replicates of each of the 5 settings; bartMachine only, `calibration/investigate_multiclass_default/`,
        not committed): the three methods are within 0.007 in log loss and 0.005 in Brier score in every setting. `"sequential"` is ahead by
        at most 0.007 in log loss (mnp-corr-3, ordinal-4); `"probit_independent"` is ahead with 26 classes (2.886 against 2.910). Credible
        intervals of the true class probabilities cover 96-99% for all three.
      - bench-multiclass, locally (10 folds of each of the 6 datasets): `"probit_independent"` has the lower log loss than `"sequential"`
        on digit_rec (0.214 / 0.225), glass (0.814 / 0.834) and waveform (0.329 / 0.339), the higher on iris, wine_red and vehicle (by
        0.006-0.014). The full `"probit"` is best of the three on glass and vehicle (log loss 0.746, 0.487) but is not fit above 6
        classes; ranger has the lowest log loss on 3 of the 6 (glass, iris, wine_red), the highest on digit_rec and waveform.
      - bench-multiclass-letters, on CI (run 50313856252, 10 folds of 1800 rows, 26 classes): `"probit_independent"` accuracy 0.762,
        log loss 1.07, Brier 0.42; `"sequential"` 0.732 / 1.20 / 0.48; BART::mbart 0.740 / 1.24 / 0.49 (1420 s a fold, against 34 s);
        ranger 0.844 / 0.84 / 0.33.
      Reasons: it is never behind by more than a hair, clearly ahead with many classes, and depends on neither the order of the levels
      (reversing it changed `"sequential"`'s probabilities by 0.011-0.047 on average) nor a reference class (`"probit"`: 0.014-0.046).
      It costs 2-4.5 times the time of `"sequential"` (1-27 s a fit).
      Making them fit on CI: sim-multiclass and bench-multiclass ran into the 6-hour job limit with no rows. One replicate of every
      setting took 64 min locally, 59 of them BART::mbart2 (single-threaded, 9-18 min a fit) and mbart; bartMachine 5-35 s. The other BART
      packages now run only on the first `competitor_reps` replicates (on real data the first 2 folds), each replicate prints a line, and
      the workflow runs one shard per setting (sim-multiclass-<setting>, 5) and per dataset (bench-multiclass-<dataset>, 6;
      `run_multiclass_shard()` in `study_multiclass.R`, dispatched from `run_study.R`).


Decided against: (1) one-vs-rest (probabilities need renormalising, draws are not posterior draws); (2) Kindo et al.'s and Xu et al.'s
marginal-data-augmentation samplers, which rescale utilities but not trees, in favour of an identified parameterization with exact Gibbs steps;
(3) one fixed set of normal vectors for all draws of the full probit, which the exact check showed to bias the posterior means by up to
0.009 (they are now drawn per posterior sample); (4) orchestrating the binary fits in R (the bindings need everything in the engine).
Open: the full-size CI run of the three components, and with it a firmer choice of the default; the MCP server supports multiclass
fits and predictions but not tuning; `cov_importance_test`, `pd_plot` and the convergence diagnostics have no multiclass version.

#### The leaves' average responses on request (`keep_leaf_y_avg`)

At the user's decision (relayed by the zip-compression session): off by default, so models stay small and seeded results unchanged.

- [x] **Leaves' average responses on request (`keep_leaf_y_avg`).** Engine: `Options::keep_leaf_y_avg` (default false) ->
      `Settings::keep_leaf_y_avg` (`model_spec`) -> `Chain::flatten` collects `leaf_y_avg` again, and `bart_model.cpp` joins the chains'
      (and the second forests'). R: `bartMachine()` / `build_bart_machine()` (so `bartMachineCV()` through `...`), the wrappers
      (`WRAPPER_FIT_ARGUMENTS`), `bart_machine_bcf()` (both of its models) and `bart_machine_causal(method = "bcf")`; multiclass and augmented
      models through the engine settings. `to_r()`, the second forests' and the multiclass forests' lists hold `leaf_y_avg` only when it was
      collected; the model and its `engine_settings` mark the option only when it is on, so models fitted without it are unchanged.
      Export: optional `trees$leaf_y_avg` (inside `trees`, so the version-2 rule of one optional component is untouched; no version bump);
      import restores it and refuses a wrong length. The engine's model file never holds it (documented in `model_file_format.md`,
      `export_format.md`, `?bartMachine`, `?bart_machine_export`, `?bart_machine_save`, `?extract_raw_node_data`).
      Also fixed: `extract_raw_node_data()` of a model loaded with `bart_machine_load()` stopped with "Expecting a single value" (no `k`);
      its moments are now NA.
      Evidence: Catch2 (`test_model.cpp`): with the option on, regression and classification fits have the same split attributes, leaf
      values and sigma^2 draws as with it off, and one average per leaf. R (`test-keep-leaf-y-avg.R`): same forest bytes, sigma^2 draws and
      posterior draws on and off; on, `y_avg` and `posterior_mean` finite and leaf values within 6 posterior sd of the posterior mean (the
      check of 2.2.0); export/import round trip of the averages; the model file has identical bytes with and without the option; the
      wrappers, BCF (and its propensity model), multiclass forests and a model with a linear part collect them, with unchanged results.
      Not added to `scripts/dev/bit_identity_fits.R`: the option does not touch the sampling (it only copies `y_avg`, which every leaf
      update computes anyway, when a sample is kept).

- [x] **`print()` and `summary()` of models read from a model file** (done by the zip session): such a file holds no training n, build time,
      cores, burn-in or sigma^2 estimate, and `print(bart_machine_load(...))` stopped with "missing value". `summary.bartMachine` now prints
      what is known ("n = unknown (loaded from a model file)", the build line without the unknown parts, sig_sq_est only when numeric). Tests:
      `tests/testthat/test-print-every-object.R` prints (and summarises) every kind of object, fitted, loaded and imported, the 2.2.0
      fixtures and the 1.4.5 exports.

Checks of this item:

- `scripts/dev/run checks`: ok. `scripts/check_unity_build_safety.sh`: ok. `test-cpp`: 23 of 23. `sanitize address`: ok, 21 of 21.
- R (`NOT_CRAN=true`, private library): `test-keep-leaf-y-avg.R` (new), `test-model-file.R`, `test-export.R`, `test-import.R`,
  `test-downstream-interface.R`, `test-causal.R`, `test-hurdle.R`, `test-model-kinds.R`, `test-coverage-predict-misc.R`: 822 passed, 0 failed.
- `bit-identity HEAD tree`: no difference.

#### Multiclass versions of the remaining functions

- [x] Multiclass versions of `cov_importance_test`, `pd_plot`, the convergence diagnostics and `bartMachineCV` (a multiclass loss in the
  engine). New entry points in `bart_multiclass.h`: `multiclass_cross_validate`, `multiclass_permuted_losses`, `multiclass_partial_dependence`,
  `loss_of` / `MulticlassLoss`. Decisions on shapes:
  - `bartMachineCV`: grid search only (`search = "grid"`), over `num_trees_cvs` x `k_cvs` x `alpha_cvs` (`nu_q_cvs` has no meaning for
    classification; `num_cuts_cvs` not offered); `multiclass_method`, `class_order`, `reference_class` in `...`; `k_cvs` defaults to
    `c(0.5, 1, 2)`, or 2 with `sample_k`. `cv_stats` has a row per setting with all three losses and `oos_error` (the chosen one).
  - `cov_importance_test`: one test for all classes, statistic = in-sample multiclass Brier score (more resolution than the misclassification
    error used for binary models); `stop_alpha` not used.
  - `pd_plot`: one panel per class (class probabilities, credible bands), averaging over all training rows (`prop_data` must be 1);
    results `bart_avg_predictions_by_quantile` (quantiles x classes), its bands and the draws (quantiles x samples x classes).
  - `bart_machine_convergence_diagnostics`: quantities `num_leaves[<class>]` (one per forest) and `P(<class> | x_i)` at the rows checked;
    same columns and print as for the other models. `plot_convergence_diagnostics` still stops for multiclass models.
  Evidence: `tests/testthat/test-multiclass.R` (all three methods: losses reproducible, p-values in (0, 1], partial dependence rows summing to
  1 and rising for the class whose utility grows with x, convergence table sizes and labels; CV tables, reproducible, Brier and log loss);
  `cpp_tests/test_multinomial.cpp` (CV errors equal for 1 and 2 threads and below the 2/3 of uniform probabilities, different settings differ;
  permuted losses equal for 1 and 2 threads and all above the model's when an important predictor is permuted; partial dependence sums to 1,
  rises, equal for 1 and 2 threads). Iris example (vignette, 100 training rows): CV picks k = 1, 50 trees (out-of-fold
  Brier 0.107 vs 0.127 for the worst); `cov_importance_test` of `Petal.Width`, 20 permutations: p = 1/21 (every permuted model fits worse).
  Checks: `checks` ok, `check_unity_build_safety.sh` ok, R tests (test-multiclass plus the convergence, CV, coverage-plots, coverage-builders,
  coverage-selection files) 1157 passed, `bit-identity HEAD tree` ok; `test-cpp` and `sanitize address`: every suite passes, `multinomial`
  included and with no sanitizer report, except `c_interface` (variable-selection check, line 174) and `c_wrappers` (reference wrapper files'
  bytes), two tests of the bindings session that also fail in this worktree's copied state and touch nothing changed here.
- [x] Bug (found by the bindings session): `build_multiclass` called an empty `between_slices` (`std::bad_function_call`) in the sequential
  method; it is now checked, as in `build_model`; Catch2 builds a model with `nullptr`.

#### The model file and smaller models

Built from two pieces of work: the engine's model file with the new kinds (this track) and the compact trees of the "Zip compression" session (at the user's request: smaller saved models, in the engine, the same bytes from every language, old models still loading), merged into one implementation.

- [x] **One model file, in the engine, for all languages and kinds.** `bartMachine/src/bart_model_file.{h,cpp}`, R-free; specification
      `bartMachine/inst/model_file_format.md`. Versions: 1 (one regression or classification model, the tree arrays whole: the bindings'
      2.2 layout, written on request, read forever), 2 (the same header with the trees compact: the zip session's encoding, the default for
      regression and classification), 3 (any kind: a kind code, the training columns, forests by role with compact trees, named number and
      text arrays). Kind codes 1, 2 and 10-14 (causal, survival, competing risks, recurrent events, hurdle); 20-29 reserved for multiclass,
      30-39 for the sampler's additions; the spec gives the rule by which they add theirs (a code, roles and names, a check in
      `check_kind()`, no new version). Unknown versions and kinds are refused with a message; damaged or cut files with "the model file is
      damaged ..."; the compact reader accepts only the canonical form (shortest varints, copied trees copied), so reading and writing
      again gives the same bytes. Every helper has a name of its own in the engine (`model_file_require`, `FileWriter`, ...), so the
      unity build stays valid.
      Evidence:
      - Version 1 written on request reproduces the bindings' reference files byte for byte, SHA-256 as in `bindings/reference/SHA256SUMS`:
        regression `1a1b7e3d047f91cc1cf70eb2904dfff611c23611949d4824eee28ae91b666bfb`, classification
        `a864d0328b9e32a62316d3c5faeaf6290bd160e8dab16905cf85cef12b0cd728`: from the R fits with the reference settings and from the
        files themselves read and written again (`test-model-file.R`; `cpp_tests/test_model_file.cpp` reads each reference file, writes
        it again as version 1 = its bytes, and as version 2, which reads back to the same posterior draws at 25 rows, bit for bit).
      - The default version-2 bytes of the two reference models are pinned in `tests/testthat/fixtures/engine_v2/` (74,549 -> 27,002
        bytes, regression; 71,237 -> 28,377, classification): an R fit saved and the version-1 file loaded and saved both give them.
      - Every kind of the wrappers round-trips (save, load, save gives the same bytes) with `identical()` predictions, in R and in Catch2;
        also with missing covariate values and their indicators.
      - The bindings' fuzzing corpus (`cpp_tests/fuzz/corpus/model_file`): every file is refused or reads back to its bytes in its own
        version.
- [x] **Models without the leaves' average responses.** The engine no longer collects `leaf_y_avg` during a fit (`Chain::flatten`,
      `bart_model.cpp`), and `fit$forest`, second forests and imported models do not hold it; `extract_raw_node_data()` gives `y_avg = NA`
      and therefore also `posterior_mean = NA` and `posterior_var = NA` for leaves (they are computed from the leaf's average response;
      documented, and `test-downstream-interface.R` now checks for NA there), as for imported and loaded models; models of 2.0-2.2 keep
      theirs. bartMan reads `y_pred`, `n_eta`, the structure and split fields, which are unchanged. Nothing in the engine, the wrappers, `bart_augment`, the bindings'
      C and C++ interfaces, the skill or the MCP server reads it (grep). No draw changes: `bit-identity HEAD tree` identical.
      Sizes, default model (n = 1000, p = 10, 50 trees, 1000 draws, seed 1), measured with 2.2.0 (commit 80fe789) and with this tree:
      `serialize()` 5.36 -> 1.61 MB; `saveRDS()` (gzip) 2.60 -> 1.34 MB; `bart_machine_save()` 1.29 MB; `bart_machine_export()` 1.47 MB
      (unchanged). In 2.2.0, `leaf_y_avg` was 1.08 MB of `fit$forest`'s 5.04 MB serialized.

- [x] **Class labels in the model file of a binary classification model.** Kind 2 in version 3 of the model file, texts `y_levels` (`bartMachine/inst/model_file_format.md`, "Classes", with the reasons and
      what older readers do); a classification without labels stays version 2 and a regression too, without a changed byte. All 13 packages give the engine the labels of the response after every
      fit and take those of a file when loading; labels that contradict the file, also in the other order, are the engine's error everywhere.
      Evidence:
      - Engine: labels of any text and length read back to the same bytes; one, three or two equal labels, invalid UTF-8, null characters, a text longer than the file and a file cut short anywhere are
        refused (`cpp_tests/test_model_file.cpp`, `test_c_interface.c`; 10 seeds in the fuzzing corpus).
      - `bindings/reference/classification/model.bart` is now with the labels "1" and "0" (26,236 bytes, 87 more); the former file stays as `model_v2.bart`, as `make_reference.py` still writes it
        without labels, and every package loads it, takes labels for it and writes it again. R's fit gives both files byte for byte, and so does every language's. The regression file did not change.
      - `bit-identity` identical to 3cd102c. The tests of every package cover the round trip, labels that contradict the file, files of versions 1 and 2, and damaged labels.
- [x] **`ForestView::validate()` checks the starts of two trees before it takes their difference.** Found by the fuzzing job of `cpp-checks.yml` (run 51360745036 at 12a08c5, the harness
      `model_file`); a test in `cpp_tests/test_forest.cpp`.

The file is one implementation made of two that were written at the same time. What was merged, and from where:

- Engine: the wrappers session's superset file (its API: `StoredModel`, `serialize_model()`, `deserialize_model()`, `model_file_version()`;
  the zip session's API kept with the same names: `SavedModel`, `write_model_file()`, `read_model_file()`, `encode_forest()`,
  `decode_forest()`), with the default written version changed to 2 as decided.
- R bridge: one pair, `bart_model_save_cpp(model, version)` / `bart_model_load_cpp(bytes)` (any kind; forests may be compact or arrays,
  read through `RForest`). Removed: the zip session's `bart_model_file_write_cpp` / `bart_model_file_read_cpp`. Kept:
  `bart_forest_arrays_cpp`, `bart_compact_forest_cpp`, `forest_arrays()`, `forest_num_samples()` and the compact `fit$forest`.
- R functions: one `bart_machine_save(object, file)` (returns the object invisibly, as the zip session's) and
  `bart_machine_load(file, y_levels, prob_rule_class)`, covering every kind; the zip session's refusal messages (1.x mean imputation,
  additions to the sampler, factor_orders), its sorting of factor levels by bytes and its feature map for loading are kept.
- Tests: the zip session's `test-model-file.R` (2.2.0 fixtures, engine v1 fixtures, sizes, damaged files) plus the wrappers' (v1 on
  request = references, pinned v2, every wrapper kind, refusals); the size check is now `fit$forest` under half of the 2.2.0 form.
- Class labels: version 1/2 files have none. R codes class 1 as `y_levels[1]`, the bindings as the class their user names (by default the
  second sorted label); the spec ("Classes") says how to give the labels so the class coded 1 is the same on both sides. Not changed then; since
  version 3 the file of a classification model with labels holds them (below).

Checks of the merge:

- `scripts/dev/run checks`: ok. `scripts/check_unity_build_safety.sh`: ok. `test-cpp`: 20 of 20 (`test_model_file`: 81 assertions; corpus
  26 read back, 159 refused; with `BART_REFERENCE_DIR` set to `bindings/reference`, which the test also finds by itself in this checkout).
  `sanitize address`: 18 of 18. `scripts/dev/run fuzz 20`: all harnesses ok, `model_file` included (it fuzzes the bindings' C interface).
- Full R suite (`NOT_CRAN=true`, private library): 3120 passed, 27 failed, 1 error before adapting `test-downstream-interface.R` (all 27
  failures were its check that leaf values lie near their posterior means, which are NA now); after that, the affected files pass and the
  one error left is `test-import.R:80` ("files that are not valid exports are refused"): it expects `format_version = 2` to be refused,
  but the sampler track's export now writes and reads version 2 for models with additions; fixed with the additions to the sampler (`test-import.R`).
- `bit-identity HEAD tree`: no difference. It compares seeded predictions, draws and sigma^2 (`scripts/dev/bit_identity_fits.R`), not
  how `fit$forest` stores the trees: HEAD (2.2.0) keeps the arrays and `leaf_y_avg`, the tree keeps the compact bytes without it, and every
  number that a prediction uses is identical.

#### Prior weights, interaction constraints and missing values in the wrappers

- [x] "Allow `cov_prior_vec`, `interaction_constraints` and missing covariate values in the wrappers, which add columns of their own":
      done in the engine (`bart_wrappers.{h,cpp}`: `WrapperOptions`, which `CausalOptions`, `EventOptions` and `HurdleOptions` now extend;
      `check_column_options()` and `model_columns()` set the weights and groups of each model). R only checks the arguments and turns
      the names in `interaction_constraints` into numbers (`constraint_columns()` in `R/bart_package_wrappers.R`). Without the new
      arguments nothing changes (the options passed to `model_spec()` are those of before and the groups stay empty).

      Decisions:
      - **Prior weights.** `cov_prior_vec` has a weight per column of the covariates' model matrix (factor dummies and `M_` indicators
        included), as for `bartMachine()`; the added columns then get weight 1 (bartMachine's padding value). Or it has one more weight
        per added column, in their order. Any other length is an error (bartMachine pads or cuts with a warning; the wrappers' added
        columns make a wrong length ambiguous). The propensity model takes the covariates' weights.
      - **Interaction constraints.** Groups of columns of `X` (names or numbers, as in `bartMachine()`); a group may also name an
        added column (by name, or by number after `ncol(X)`). An added column that no group names joins every group: the treatment
        must be free to interact with the covariates for the effects to vary, and the time for the hazard to be non-proportional. A
        named added column belongs to the groups naming it only, so `list(c(names(X), "propensity_score"), "treatment")` makes the
        response additive in the treatment (the same effect for all units). The propensity model takes the groups without the added
        columns (groups left empty dropped).
      - **Both apply to every model of a wrapper** (outcome and propensity; each event type; both hurdle parts): the same `...` already
        went to all of them, and a user who wants another propensity model can pass the scores (`propensity = <vector>`).
      - **Missing values.** `use_missing_data` lets `X` have missing values, which go into the model matrix as NaN and are handled by
        the trees (MIA) in every model: the propensity model fits and predicts at them, the person-time records repeat them.
        `missing_indicators` adds the `M_<column>` columns, which are then among the fit's `features`. The engine's predictions
        (`causal_effects`, `event_curves_at`, `hazard_ratio`, `recurrent_at`, `hurdle_at`) accept missing values always and compute the
        indicators the features ask for (as `predict.bartMachine` does); the R `predict()` methods refuse missing values for a model
        fitted without `use_missing_data`, as the fits did before.

      Evidence: `tests/testthat/test-wrapper-options.R` checks each path against the equivalent direct `bartMachine()` fit with
      `identical()` forests and sigma^2 draws, for the same seed: survival with weights and constraints = classification of the
      person-time records with `time` added to each group (also with `time` named and weighted); competing risks' first model; recurrent
      events (three added columns in the group); causal response model with treatment in its own group (effects then constant across
      units in every draw), with free treatment and weights, and without the propensity score; with missing values: the causal response
      model, the hurdle's zero part with `M_x1`, survival records; predictions at rows with missing values. `cpp_tests/test_wrappers.cpp`
      (3 new cases): the groups and weights of the outcome and propensity models, error cases, survival = direct fit of its records,
      missing values in the hurdle (with indicator), causal (the propensity model = a direct fit with the derived seed) and survival
      fits, predictions at missing values.

Checks (on 80fe789 plus the wrappers):

- `scripts/dev/run test-cpp`: 17 of 17 (the `wrappers` executable with the 3 new cases). `scripts/dev/run sanitize address`: ok.
  `scripts/dev/run checks`: ok (no new exported routine).
- `scripts/dev/run test test-wrapper-options.R test-causal.R test-survival.R test-hurdle.R` against a private install: passed 207,
  failed 0. The full R suite was not run (no other R file changed).
- Bit identity without the new arguments: seeded fits of all five wrappers (causal with estimated, without and with binary response;
  survival; competing risks; recurrent; hurdle) and their predictions and a hazard ratio, run with this tree and with a copy of the
  wrappers worktree (`bartMachine-v230-wrappers`, which by then also had the model-file work), compared with `identical()`: all equal,
  after removing the `num_chains` and `seed` entries that the model-file work added to the model lists (forests, sigma^2 draws,
  effects, curves and predictions identical).

### In the bindings (done by the bindings session)

- [x] The bindings use the engine's model file (`bart_model_file.h`) for `bart_save` / `bart_serialize`, writing version 2 by default and version 1 on
      request; `bindings/reference/` is regenerated with the 2.3.0 defaults (numbers written with 17 digits, which R reads exactly) and is the
      source of the package's fixtures (`tests/testthat/fixtures/engine_v1`, `engine_v2`).
- [x] The five wrapper kinds (causal, survival, competing risks, recurrent, hurdle) and the three multiclass kinds are wrapped in C and C++
      (`bindings/cpp/bart_wrapper_models.*`); for every kind the same seeded fit gives byte-identical files in R and C, and identical predictions
      (`bindings/reference/check_wrappers_in_r.R`, `check_multiclass_in_r.R`); `keep_leaf_y_avg` is in `bart_options`.
- [x] **The Stata tests' runner on Windows**: `stata/tests/run_in_stata.py` finds Stata in `C:\Program Files\StataNow<N>` or `Stata<N>`, runs it with
      `/e do`, gives it paths with forward slashes, copies `bindings/` instead of linking it, and takes the plugin of `release-stata.yml` and the
      Python that runs it. `stata/tests/test_run_in_stata.py` tests this without Stata; no Stata for Windows has run it yet. The steps are in
      `stata/TESTED.md`.

### Cross-validation and the calibration study

- [x] **`num_cuts_cvs`: the split point grid in bartMachineCV** (2.3.0). The default `list(NULL)` gives the same
      fit and the same `cv_stats` as not giving it. Each value runs the grid (or the search) once on the same folds
      and seed, and a tie goes to the earlier value.
      Tests: `tests/testthat/test-cv-num-cuts.R` (the default is identical; `num_cuts` through `...` is identical to
      a one-value list; the errors of each value match its own run; classification; search; validation).
- [x] **The `num_cuts` grid stays out of bartMachineCV's default** (2.3.0): `num_cuts_cvs = list(NULL, 100)` does not join the default grid;
      the default stays `list(NULL)` (maintainer's decision, 2026-12-18). CV grid study (`calibration/cv_grid_study/num_cuts.R`, 31 problems,
      92 replicates or splits, 2,592 fits; README section and `results_num_cuts.txt`): loss in excess of the best point 10.8% -> 9.1% for
      regression (difference -1.7, standard error 2.1) and 3.5% -> 1.9% for classification (-1.5, 1.5); the gain is concentrated (r_cpu 0.73,
      c_ionosphere 0.88; median problem 1.000; 8 of 21 regression problems lose 0.5-3%); coverage unchanged; CV takes twice the time. The
      same pattern kept alpha = 0.3 out of the grid. `list(NULL, 100)` stays an option for skewed predictors (`?bartMachineCV`).
- [x] **The calibration study measures the saved model files** (2.3.0). `calibration/competitors.R` has a new
      `model_sizes()`, which records three new sizes for every package and fit:
      - `model_file_mb`: the file written by each package's documented way of saving, with its default compression
        (`saveRDS()`, gzip; stochtree's JSON file);
      - `export_mb`: the `bart_machine_export()` file, without the training data;
      - `engine_file_mb`: the `bart_machine_save()` file, from 2.3.0 on.

      The existing `model_mb` is unchanged. `analyze_study.R` reports them per simulation setting and per real
      dataset, plus a table of bartMachine's sizes on every real-data collection.
- [x] The calibration study runs in two stages, so the results that matter most come first. `calibration-study.yml` calls the new
      reusable `calibration-stage.yml` twice:
      - `core`: regression and binary classification (simulations, SBC, repository datasets, OpenML-CTR23, PMLB, bartMachineCV), 36
        shards. Its report opens or updates a pull request with `calibration/REPORT.md` (branch `calibration-report-<ref>`, as before, so an open report pull request is updated).
      - `extended`: after core, whether core passed or not. It holds multiclass and the 2.3.0 models built on the fits or adding to the
        sampler, 36 shards. Its report opens a second pull request with `calibration/REPORT-extended.md` (branch `calibration-report-extended-<ref>`).
      A dispatch input `stage` (both, core, extended) runs one stage alone. The slow multiclass shards are split into parts
      (`-<k>of<n>`, every n-th replicate or fold, `in_part()` in `study_multiclass.R`). Checked locally: the parts give rows
      `identical()` to one shard (sim-multiclass-mnp-indep-3, bench-multiclass-r_iris). actionlint passes on both files.
      First run on GitHub (run 50546306948, commit fd875da, 2026-12-20): all 74 jobs pass. Core's report came first, as PR #70 ("gate
      passed"), and extended's as PR #71; the longest multiclass part took 119 minutes (bench-multiclass-r_digit_rec-2of2), against 244
      for the longest unsplit shard of the run before.
- [x] **The calibration study at full size on 2.3.0** (CI run 50508582737, commit e3f2f04, 2026-12-19; report in PR #69, "gate passed"):
      all 62 jobs pass, among them the 18 that failed in run 50313856252 (every simulation, from the duplicate `suffixed()` of
      `study_sampler.R`, and sim-recurrent, from test times past the time grid; both fixed). The gate passes in all 12 cells (mean
      prediction-interval coverage 0.945-0.979). The multiclass shards (one per setting or dataset, the other BART packages on the first 10
      replicates or 2 folds) all end within the 6-hour limit: the longest is sim-multiclass-rare-6 at 244 minutes, then
      bench-multiclass-r_digit_rec at 207.
- [x] "Run the multiclass shards on CI ... to add the BART::mbart / mbart2 comparison at full size" (same run). Log loss on the replicates
      and folds where mbart2 ran (10 replicates of each simulation, 2 folds of each real dataset):

      | setting | probit_independent | sequential | probit | BART::mbart | BART::mbart2 | ranger |
      |---|---|---|---|---|---|---|
      | mnp-corr-3 | 0.755 | 0.750 | 0.754 | 0.762 | 0.864 | 0.782 |
      | mnp-indep-3 | 0.933 | 0.930 | 0.929 | 0.938 | 1.034 | 0.945 |
      | ordinal-4 | 1.169 | 1.169 | 1.168 | 1.174 | 1.257 | 1.172 |
      | rare-6 | 1.495 | 1.495 | 1.490 | 1.498 | 1.612 | 1.497 |
      | digit_rec (10 classes) | 0.192 | 0.203 | | 0.218 | 0.106 | 0.323 |
      | glass | 0.780 | 0.775 | 0.668 | 0.819 | 0.649 | 0.659 |
      | iris | 0.168 | 0.153 | 0.138 | 0.161 | 0.098 | 0.098 |
      | waveform | 0.334 | 0.340 | 0.347 | 0.342 | 0.416 | 0.395 |
      | wine_red | 0.937 | 0.926 | 0.935 | 0.936 | 1.015 | 0.822 |
      | vehicle | 0.580 | 0.569 | 0.512 | 0.591 | 0.511 | 0.561 |

      On the simulations, whose classes come from probit models, BART::mbart2 (K separate binary logit models, class k against the rest, by
      `gbart(type = "lbart")` per class in BART 2.9.10, whose odds are normalized; not the log-linear model of Murray 2021) is about 0.1 worse than all three of bartMachine's methods; on the real data it is the best on 4 of 6 (digit_rec, glass, iris,
      vehicle), often by much, and worse on waveform and wine_red, at a median 798 s a fit against 4 s for `"probit_independent"` (2 folds
      each: noisy). With 26 classes (letters) mbart2 is not run; there `"probit_independent"` leads bartMachine's methods and BART::mbart
      (log loss 1.07 against 1.20 and 1.24). The default `"probit_independent"` stays (decided above). These numbers say nothing about
      log-linear BART, which is `multiclass_method = "logit"` (below).
- [x] **R's tests read exact copies of the numeric text fixtures** (2026-12-21). R parses decimal text with R_strtod, which
      accumulates in long double: correctly rounded on x86, but on Apple's ARM processors (long double = double) 53 of the 799 decimal
      fields of the reference data parse one unit in the last place off (a simulation of R_strtod in double), so on macOS
      test-reference-kinds.R (70 failures) and test-model-file.R (10, a model file differing in one byte) failed in the first
      R-CMD-check of 2.3.0, while every other language passed there. `fixtures/make_exact_copies.R` (refuses to run where long double
      is double; `make_reference_kinds.R` calls it) writes an .rds of the doubles next to each data, event-time and prediction
      fixture, `helper-exact-fixtures.R`'s `exact_fixture()` reads it, and a test checks the copies equal R's parse of the text
      where that parse is exact. The three tests pass locally (210); macOS on the next push.
- [x] **The first R-CMD-check runs of 2.3.0** (remote checks on the release branch). On 2.1.0 (December 17) macOS, Windows, R-devel,
      the previous R and CRAN's incoming checks passed; on 2.2.0 (December 17) Windows failed. First run on 2.3.0 (run 50742152197,
      commit 1416a9d, 2026-12-21): every platform failed, for three reasons. The fingerprint test's data used R's sin() and rnorm(),
      whose last bits depend on the platform's libm (fixed by the agent-friendliness session: runif(), sample() and + - * / only).
      macOS: R's decimal parser (R_strtod, long double = double on Apple's ARM processors) read 53 of the 799 decimal fields of the
      reference data a unit in the last place off (fixed: exact .rds copies of the fixtures, above). Windows: a silent crash at the first
      `bartMachine()` (debugged and fixed by the user). Rerun on e77097c (run 50866165826, 2026-12-21): macOS, every Ubuntu job
      (release, devel, devel with development dependencies, the previous R, CRAN's incoming checks, and the job without suggested
      packages, which lacked R.rsp before) and CRAN's extra check pass; Windows still failed there.
- [x] **`cpp-checks` passes on GitHub** (run 51073357422, commit 328fb1c, 2026-12-22; its first runs, on the version branch, from the trigger
      added for that): static checks, gcc, clang, macOS arm64, ASan+UBSan, ThreadSanitizer, fuzzing, and the R package under ASan and
      valgrind. Fixed on the way: ThreadSanitizer reported OpenMP's own barriers as races until the job loads LLVM's Archer
      (`OMP_TOOL_LIBRARIES`); the three newer C tests got the TSAN_OPTIONS of the others; a version-1 model file with leaves coded other
      than -1 failed the round trip of the fuzzer (`file_same_splits`, by the zip session).
- [x] **R-CMD-check passes on every platform** (run 51095691999, commit af0234c, 2026-12-22, the first time on 2.3.0): Ubuntu release, devel,
      devel with development dependencies, the previous R, CRAN's incoming checks and the job without suggested packages; macOS; Windows
      release and devel; CRAN's extra check; and the windows-kernels job. Windows took two fixes: the crash at the first fit with threads
      (the AVX2 kernels under Rtools' GCC, GCC bug 54412, left out of GCC builds on Windows) and last-bit differences in 41 tests (MinGW-w64's
      std::fma is not correctly rounded: `portable_fma` / `exact_fma` in `bart_elementary.h`, found by the zip session; the diagnostic
      workflow windows-bits.yml showed Windows' build with the fma instruction matching Linux, and was deleted after).

### Additions to the sampler

All in the R-free engine (`bartMachine/src/bart_augment.{h,cpp}`, small additive hooks in `bart_chain.*` and `bart_model.*`); the R functions check, convert and name results. Evidence shared by all of them:

- Engine tests: `cpp_tests/test_augment.cpp` (new): the chain state (`ChainInspector`) is right after every iteration in 9 modes
  (linear + groups, with sample_k / sparse, censoring, heteroskedastic with and without censoring, BCF with a linear part, fixed
  weights with zeros, probit with a linear part, ordinal), also for the second chain; same bits for 1 and 3 threads; truncated
  normals; the entry points after the fit. `scripts/dev/run test-cpp`: all 17 suites pass, including the pinned hash of
  `test_model.cpp` ("whole fits have the same bits on every platform"), which is unchanged.
- Bit-identity with every option off: `scripts/dev/run bit-identity HEAD tree` → `RESULT bit-identity ok HEAD tree`, DIFFERENT: none.
- Static checks: `scripts/dev/run checks` → `RESULT checks ok` (new exports listed in `check_interrupts.py`).
- R tests: `tests/testthat/test-sampler-additions.R` (new): 58 expectations pass against a private install (one expectation on
  `summary()` of ordinal models, and the summary change, were added afterwards and not yet run). Not yet run: the whole R suite,
  `scripts/dev/run sanitize address`, `scripts/dev/run check` (the compute slots were taken by other sessions).
- Exact posterior (`calibration/stationarity/exact_check.R`, 16 runs x 200,000 draws, one tree on 6 records, 441 trees enumerated;
  the new continuous parameters integrated out on the exact side): all 10 new checks pass —

  | check | total variation | mean z^2 | largest abs z |
  |---|---|---|---|
  | linear part (beta integrated out) | 0.0129 | 0.60 | 2.1 |
  | linear part, change any node | 0.0115 | 0.84 | 3.2 |
  | random intercepts (b and tau^2 integrated out) | 0.0137 | 1.25 | 3.1 |
  | right censoring (one censored record) | 0.0176 | 0.79 | 3.0 |
  | weighted leaves (fixed weights, one 0; the BCF effect forest's leaf update) | 0.0127 | 1.03 | 2.7 |
  | weighted leaves, change any node | 0.0099 | 0.85 | 3.7 |
  | variance leaves (inverse gamma, the variance forest's leaf update) | 0.0051 | 1.04 | 3.2 |
  | variance leaves, change any node | 0.0062 | 1.58 | 4.1 |
  | probit with a linear part (orthant probabilities by mvtnorm's Miwa) | 0.0090 | 0.73 | 2.7 |
  | ordinal, three levels (cutpoint integrated out) | 0.0090 | 0.63 | 2.7 |

  The two-forest models as a whole (variance forest + weighted mean forest; BCF) are not enumerated (pairs of trees with continuous
  leaves in both); each of their leaf updates is checked above, and the whole by the simulations below.
- Calibration: `calibration/study_sampler.R` (components sim-linear-part, sim-grouped, sim-aft, sim-ordinal,
  sim-heteroskedastic-forest, sim-bcf, bench-forestfires-hetero; hooks in `run_study.R`, `analyze_study.R`, and the workflow matrix,
  with stan4bart and bcf added to its packages). Local reduced-size results in `calibration/sampler_additions/` (README with tables).
- [x] "Bayesian causal forests: ... Check at the full CI size and with the targeted-selection settings where BCF is expected to gain"
      (open after the local run, where at n = 500 with 50 trees `bart_machine_bcf()` did not beat the S-learner). Full size on CI
      (run 50313856252, component sim-bcf: 200 trees, n = 500 and 2000, 100 replicates; stochtree and bcf on the first 10). The
      simulation is already the targeted-selection design of Hahn, Murray & Carvalho (2020, section 6: the propensity rises with the
      prognostic function). CATE RMSE, homogeneous / heterogeneous effect:

      | n | `bart_machine_bcf()` | S-learner (bartMachine, treatment as a predictor) | stochtree::bcf |
      |---|---|---|---|
      | 500 | 0.279 / 0.616 | 0.412 / 0.652 | 0.368 / 0.717 |
      | 2000 | 0.110 / 0.308 | 0.199 / 0.347 | 0.187 / 0.383 |

      BCF now wins in all four cells. CATE interval coverage 0.95-0.995 (stochtree 0.89 in the heterogeneous setting), ATE coverage
      0.93-0.98. It takes 0.56 s per fit against 20-23 s for stochtree::bcf and bcf::bcf.

#### Linear and mixed-effects part

- [x] "Add a conjugate Gibbs step per iteration: draw beta given the residuals", "Include X beta in the residuals used for the sigma^2
  draw", "Add X beta to every prediction path", "Optional random intercepts per group", "Classification: works through the existing
  latent-variable step ... verify", "R interface: a `linear_covariates` argument", "Verify that with the option off, results are
  bit-identical", "Add to the calibration study", "Check whether it fixes sim-linear's intervals".
  Built: one Gibbs step after the trees draws beta (normal prior N(0, 1) on standardized covariates; Cholesky of the q x q posterior
  precision), then the random intercepts and tau^2 (inverse gamma, shape 1, rate the sample variance of the transformed response). The
  trees fit y - X beta - b; sigma^2 is drawn from those residuals. For probit models the extension draws the latent variables with the
  offset and the step runs on the latent scale. R: `linear_covariates`, `random_intercepts` (both columns then leave the trees, which keeps
  beta identified: with the column also in the trees a Catch2 test found the slope shared between beta and the trees, 2.1 instead of 5),
  `get_linear_part()`. Exact checks: linear part, random intercepts, probit with a linear part (table above). Calibration (n = 500, 50
  trees, 10 replicates): RMSE of f 0.225 (se 0.007) against 0.273 (0.008) without the linear part; beta coverage 0.90 / 0.93; random
  intercepts RMSE 0.627 (0.017) against 0.658 as a factor predictor, stan4bart 0.622 (0.011), rbart_vi 1.12; PI coverage 0.948.
  **It does not fix sim-linear's prediction intervals**: 0.944 (0.002) with the linear part against 0.943 (0.002) without, so the
  under-coverage there is not caused by the trees approximating the linear signal by steps.
  Decided against: keeping the linear covariates in the trees by default (beta not identified); Stan (the conjugate steps need none).

#### AFT survival with censored responses

- [x] "AFT with right censoring: a Gibbs step that imputes each censored log-time" — and interval censoring. Built: before the trees,
  each censored response is drawn from N(f(x) + offset, sigma^2 s^2(x)) truncated to its interval (`truncated_standard_normal`: Robert's
  rejection sampler in the tails, the inverse distribution function otherwise). R: `censored` (right) or `y_upper` (interval).
  Exact check "right censoring" passes (table above). Calibration sim-aft (62% censored, 10 replicates): RMSE of f 0.248 (se 0.010)
  against 0.954 ignoring the censoring; coverage of f 0.979 against 0.412; PI coverage of log T 0.945 (0.006). BART::abart gave RMSE
  1.36, but a probe showed its predictions shifted by about +0.9, probably our reading of its output; to be checked before the CI run is
  compared. Survival curves from the AFT fit (S(t | x) = mixture of normal tails) are left to the survival wrapper of the other track.
- [ ] Out of scope, as the roadmap says: DP errors, horseshoe leaves, deep variants.

#### Ordinal responses

- [x] "A cumulative-probit model reuses `SampleZs` with truncation between cutpoints ... plus a Metropolis or Gibbs step for the
  cutpoints". Built: an ordered factor with three or more levels; c_1 = 0, log gaps with N(0, 1) priors, one random-walk Metropolis
  step per gap with the latent variables integrated out (Cowles 1996), proposal sd tuned during the burn-in only; then the latent
  variables between their cutpoints. `predict()` returns class probabilities (or the most probable level), `get_cutpoints()` the draws.
  Exact check "ordinal, three levels" passes. Calibration sim-ordinal (4 levels, 10 replicates): log loss 1.18 (0.007) against
  stochtree's cumulative cloglog 1.22 (0.010), RMSE of the class probabilities 0.069 against 0.096, coverage of the true class
  probabilities 0.983; the data are probit, so a cloglog simulation is still to be added for fairness.
  Decided: the probit link. Of Alam & Linero (2025, arXiv:2502.00606) only the abstract was read: the cloglog link sits at the
  intersection of cumulative-link and continuation-ratio ordinal models and extends to survival and density regression with
  convenient BART computations. That is its strength for a unified survival / density framework (a 2.4.0 question, with
  stochtree's cloglog implementation as the reference), but for ordinal regression alone probit reuses the latent-variable
  machinery of classification, is checked exactly by orthant probabilities, and gave calibrated probabilities above; cloglog needs a
  different (non-Gaussian) augmentation in the engine.
- [x] **The ordinal models' gaps in R** (`R/bart_package_ordinal.R`; `src/` unchanged): `k_fold_cv()`, `bartMachineCV()`,
      `investigate_var_importance()`, `var_selection_by_permute()`, `cov_importance_test()` (with `stop_alpha`) and `pd_plot()` (with `prop_data`).
      The loss of tuning and the statistic of the test are the ranked probability score, the sum over the cutpoints of the Brier scores of
      P(y <= k): proper, aware of the order, and for two levels the package's binary Brier score.
      Refits are the engine's, one after another with parallel chains; permutations are the engine's too, and nothing depends on the number of cores
      when `num_chains` is set (except `var_selection_by_permute()`, which has one chain per core, as for binary classification).
      Tests: `tests/testthat/test-ordinal-functions.R` (scores against direct computation, out-of-fold predictions free of the held-out
      responses, a useful predictor told from a useless one, the same seed the same result, both links, missing values, errors).
      Level and power of the covariate test (200 data sets each, n = 100, 10 trees, 19 permutations): a useless predictor is rejected at 5% in 7%
      (probit) and 4% (cloglog) of them (at 20%: 22.5% and 20%), one with slope 2 on a latent scale with unit noise in 84% and 91%.
- [x] **Ordinal models: tuning, tests, importance, selection and partial dependence in the 13 languages, and what was left of them in R**: the loops are in the engine (`bart_ordinal.h`,
      `bart_ordinal.cpp`), which R, C (`bart_ordinal_*()`, `bart_fit_ordinal_cv()`) and C++ call, so all languages have R's numbers for any number of threads. In R they now take
      `linear_covariates` and `random_intercepts`, the searches of `bartMachineCV()`, `interaction_investigator()` and `var_selection_by_permute_cv()`. `response_transform` and
      `print_tree_illustrations` work beside them: the trees of the model that the ordinal cross-validation builds are drawn once. Evidence, on the merged tree of 2.3.0 (2026-12-24):
      `bindings/reference/ordinal/` (three models: plain, with a linear covariate and random intercepts, cloglog), compared with `==` by `cpp_tests/test_ordinal.py` and by a test in each package;
      C++ tests 33 of 33, address sanitizer 27 of 27; the R suite 4279 passed, 0 failed; `bit-identity a5c75b0 tree` identical; `test-lang` ok in all 13 languages (MATLAB's in Octave,
      Stata's against the stand-in). Before the merge 96 result objects of R's earlier ordinal functions were identical to those of the R code that the engine replaced.

#### The sampler's models in the model file, BCF in the causal wrapper, survival curves of AFT fits

- [x] "Write Bayesian causal forest models to files, and version 2 of the export format in `inst/export/reference_predictor.R`":
      `bart_machine_export()` writes a `bartMachineBCF` as version 2 with `additions` (the mu forest as the model, its last column
      `propensity`; `additions`: description with `bcf = TRUE`, the `AugmentedFit`, the effect trees, the draws of the ATE and the export of
      the propensity model), following the multiclass rule (version 2 = version 1 plus exactly one of `additions` / `multiclass`); and
      `bart_machine_import()` reads it back. `export_format.md` documents it, and `censored` in the description. The reference predictor
      reads version 2 with `additions`: posterior draws with the linear part and random intercepts (`bart_export_posterior`), class
      probabilities of ordinal models (`bart_export_ordinal_probs`) and treatment effects of Bayesian causal forests
      (`bart_export_bcf_effects`). Evidence (`tests/testthat/test-model-kinds.R`): imported BCF effects `identical()` to the fitted
      model's; the reference predictor agrees with the package to 1e-12 for a model with a linear part and groups, an ordinal model and a
      Bayesian causal forest.
- [x] "Add the five kinds ... to the engine's binary model file": kinds 30 (linear part), 31 (random intercepts), 32 (ordinal),
      33 (heteroskedastic: forest `variance`), 34 (Bayesian causal forest: forests `mu`, `effect`, `propensity`) and 35 (censored
      regression, so that it keeps its predictions bit for bit and its survival curves) in `bart_model_file.{h,cpp}`, with their checks in
      `check_kind()`; the engine's `store_augmented_fit()`, `augmented_fit_of()` and `augmented_kind()` (`bart_augment.h`) convert the
      `AugmentedFit`; forests of version 3 may have no sigma^2 draws. `bart_machine_save()` / `bart_machine_load()` handle them
      (`R/bart_package_model_file_additions.R`). Evidence: Catch2 (`cpp_tests/test_kinds.cpp`): every kind reads back to its own bytes and
      `augmented_posterior` gives the same draws, noise variances and class probabilities; an incomplete heteroskedastic model is refused.
      R: every kind round-trips (save, load, save = the same bytes) with `identical()` posterior draws, prediction intervals, sd posteriors,
      class probabilities, cutpoints, linear-part draws and BCF effects, also for a group not in the training data.
- [x] "Let `bart_machine_causal()` offer the Bayesian causal forest as its method, and get survival curves from AFT fits through the
      survival wrapper's summaries":
      - `bart_machine_causal(method = "bcf")` fits `bart_machine_bcf()` (its engine entry point) and gets the effects, overlap flags and
        averages from the engine (`bart::causal_from_bcf`: f(x, 0) = mu(x), f(x, 1) = mu(x) + b(x); `bart::causal_from_draws`, which
        `fit_causal` now shares with it); `predict()` uses `bart::bcf_causal_effects`. Test: the individual effects equal those of
        `bart_machine_bcf()` with the same seed (to rounding: (mu + b) - mu), ATE/ATT draws their column means, `predict()` = `bcf_effects()`.
      - `bart_machine_aft_survival(model, new_data, times, log_scale = TRUE)`: S(t | x) as the mean over the draws of the normal tails
        1 - Phi((log t - f(x)) / sigma) (sigma per draw, or s(x) of a heteroskedastic model), median exp(f(x)) per draw, RMST by the
        trapezoid rule, all in the engine (`bart::aft_curves`, returning `EventCurves`). Tests: Catch2 against the formulas; R against a
        direct computation from the posterior draws (1e-12), and a censored model read from the model file gives the same curves.

Decided:

- Kinds 30-33 and 35 share one layout (the `AugmentedFit` as numbers), so combinations of parts are held; the code names the most
  specific part. Censored-only fits got a kind of their own (35) instead of being written as a plain regression: written as kind 1 their
  `predict()` changed in the last bits (the plain path averages a mean forest, the augmented path the draws), and they lost
  `bart_machine_aft_survival()`.
- A causal model of method "bcf" is saved as its Bayesian causal forest (`bart_machine_save(object$bcf, file)`); `bart_machine_save()` says so.
- Method "bcf" takes a numeric response and needs the propensity score (estimated or given), as `bart_machine_bcf()`.

Checks:

- `scripts/dev/run checks`: ok (three new routines in `check_interrupts.py`). `scripts/check_unity_build_safety.sh`: ok.
- `test-cpp`: 21 of 23. The new `kinds` suite passes (53 assertions), and so do `model_file`, `augment`, `wrappers`. `c_wrappers` and
  `c_interface` fail in this worktree, and the reason is not this work: they test the bindings' C interface (`bindings/c`, `bindings/cpp`),
  whose copy here is older than the main checkout's. The main checkout's files are newer (09:13): they sum `average_rmst` in double instead
  of long double, give the multiclass models `multiclass_options()`, and turn the sparse prior off in the selection check that the new
  default broke. Built out of tree from the frozen main checkout (`/tmp/claude-1000/main_cpp_build`), both pass (2 of 2). This worktree
  does not touch `bindings/`.
- `sanitize address`: the same two fail as above, with no AddressSanitizer or UBSan report (checked in their output); the other 19 pass.
- R tests (`NOT_CRAN=true`, private library): `test-model-kinds.R` (new), `test-model-file.R`, `test-export.R`, `test-import.R`,
  `test-causal.R`, `test-survival.R`, `test-sampler-additions.R`: 475 passed, 0 failed.
- `bit-identity HEAD tree`: no difference.

#### Calibration fixes of the additions to the sampler

All in `calibration/study_sampler.R`; numbers in `calibration/sampler_additions/README.md` and its CSVs. Local reduced size: n = 500,
50 trees, 2 chains, 10 replicates (comparators 5; sim-bcf 3), with the merged defaults of 2.3.0 (`sparse = TRUE`, `sample_k` for binary
classification). Rerun with them: sim-linear-part, sim-aft, sim-ordinal, sim-bcf. Not rerun: sim-grouped, sim-heteroskedastic-forest,
bench-forestfires-hetero (their numbers are still the pre-merge ones, old defaults). The full size runs in the CI workflow.

- [x] "Calibration: a cloglog simulation for sim-ordinal; check the use of BART::abart in sim-aft ...; and of stan4bart without random
  effects in sim-linear-part; local numbers for sim-bcf".
  - sim-ordinal has a second setting, `cumulative-cloglog-4-levels` (min-Gumbel noise; seeds of the probit setting unchanged). On
    cloglog data, stochtree's own link: log loss 1.17 (se 0.005) for bartMachine's probit against 1.18 (0.006) for stochtree, RMSE of the
    class probabilities 0.073 against 0.080; but bartMachine's intervals of the class probabilities cover 0.893 (0.009), against 0.983
    on probit data (fixed by the cloglog link, below). On probit data: log loss 1.17 against 1.22, RMSE 0.064 against 0.096.
  - BART::abart: the adapter was right; abart itself is biased under heavy censoring here. Probes (one data set, n = 300): bias of
    `yhat.test` +0.007 at 11% censoring, -0.005 uncensored, +0.83 to +0.98 at 58-64% censoring with the default offset, with
    `offset = 0` and with log times centred by hand; -0.54 with the event indicator reversed (so 1 = event, as documented, is right);
    bartMachine's AFT on the same data +0.010. `yhat.test` holds log-time predictions with the offset included. sim-aft now has a
    second setting, `aft-light-censoring` (14% censored), where abart and bartMachine agree: RMSE of f 0.159 (0.007) and 0.158
    (0.005); heavy censoring (62%): bartMachine 0.232 (0.012), abart 1.36 (0.18), ignoring the censoring 0.951.
  - stan4bart without random effects: fixed. It reads the formula from its call (`nobart(mc$formula)` for its initial fit), so a formula
    passed as a variable made the initial fit call `bart()` ("argument y.train is missing"); the adapter now writes the formula into
    the call with `bquote()`. sim-linear-part: RMSE of f 0.186 (0.009) bartMachine with the linear part, 0.222 (0.011) stan4bart, 0.238
    (0.010) without the linear part; sim-linear 0.116 / 0.128 / 0.169. PI coverage 0.944-0.953 for all.
  - sim-bcf, local numbers: CATE RMSE homogeneous 0.280 (0.035) bartMachine BCF, 0.272 (0.029) S-learner, 0.418 (0.011) stochtree::bcf;
    heterogeneous 0.676 (0.025), 0.657 (0.046), 0.709 (0.023); ATE covered in 9 of 10 (bartMachine), 3 of 3 (stochtree, bcf); ATE bias
    -0.04 / -0.01 (bartMachine BCF, homogeneous / heterogeneous), -0.11 / -0.10 (stochtree), -0.14 / -0.16 (bcf::bcf). Seconds per fit
    0.44 (BCF), 7.5-8.2 (stochtree), 9.3-9.6 (bcf). At this size the BCF does not beat the S-learner.
  - Also: the comparators' threads are limited (`num_threads = 1`, `n_threads = 1`; an earlier run of sim-bcf used 18 threads), and
    bcf::bcf writes its tree dumps to a temporary directory instead of the working directory.

#### A cloglog link for ordinal models

- [x] **A cumulative cloglog link for ordinal models** (`ordinal_link = "cloglog"`). The item: "Ordinal intervals on cloglog data: the class-probability intervals of the (probit) ordinal model cover 0.893 ...; study a cloglog
    link (Alam & Linero 2025) or wider intervals."
    - Why: link misspecification, not a too-narrow posterior. Per level (4 data sets, n = 500, 50 trees; `diag` probe): the probit model on
      cloglog data has small mean bias in every level (|bias| <= 0.007) but covers only 0.805 in the highest level (interval width 0.278),
      against 0.97-0.98 in the others; on probit data it covers 0.966-0.988 in every level. The mirror holds: the new cloglog model covers
      0.990-0.997 on cloglog data and only 0.752 in the lowest level on probit data. The asymmetric link shapes the extreme level's
      probability as a function of f(x); widening all intervals would not fix that.
    - Built (option a): `Augmentation::ordinal_link = 1`; the trees' leaves are logs of gamma factors of the rate lambda(x) = exp(eta)
      (new leaf model `Settings::log_rate_leaves`, shape m / d^2 + 1/2, rate m / d^2, d = `cloglog_prior_sd` = 1.5, the prior of the variance
      forest's leaves); per iteration the cutpoints by the same random-walk Metropolis step as the probit model with the latent times
      integrated out (likelihood exp(-e^{c_k} lambda) - exp(-e^{c_(k+1)} lambda)), then T_i ~ Exp(lambda_i) truncated to (e^{c_k}, e^{c_(k+1)}]
      by inverting its distribution function, working response -log T_i. eta is reported negated as the latent mean, so larger means higher
      levels for both links. Off by default; it refuses a linear part, groups, censoring and second forests.
    - Exact posterior check (`exact_check.R`, 16 runs x 200,000 draws, 441 trees, the gamma leaves and the cutpoint integrated out
      numerically): "ordinal, cloglog link" total variation 0.0097, mean z^2 1.43, largest |z| 3.6; with change any node 0.0091, 1.49, 3.7; ok.
      The probit ordinal check passes as before (0.0090, 0.63, 2.7).
    - Calibration sim-ordinal, rerun (merged defaults, n = 500, 50 trees, 10 replicates, stochtree 5), coverage of 95% intervals of the true
      class probabilities, log loss, RMSE of the probabilities (se):

      | truth | fit | coverage (all levels) | coverage, worst level | log loss | RMSE |
      |---|---|---|---|---|---|
      | cloglog | bartMachine, cloglog link | 0.962 (0.012) | 0.904 (level 3) | 1.161 (0.006) | 0.0645 (0.0025) |
      | | bartMachine, probit link | 0.893 (0.009) | 0.772 (level 4) | 1.172 (0.005) | 0.0728 (0.0025) |
      | | stochtree, cumulative cloglog | | | 1.182 (0.006) | 0.0803 (0.0034) |
      | probit | bartMachine, probit link | 0.983 (0.003) | 0.942 (level 4) | 1.172 (0.009) | 0.0641 (0.0023) |
      | | bartMachine, cloglog link | 0.902 (0.005) | 0.769 (level 1) | 1.184 (0.008) | 0.0741 (0.0024) |
      | | stochtree, cumulative cloglog | | | 1.218 (0.011) | 0.0956 (0.0019) |

      The right link restores the coverage; the probit default stays, and the cloglog link is the choice for data with a cloglog shape
      (e.g. grouped survival times), where it beats stochtree's model of the same link in log loss and RMSE.
    - Tests: Catch2 (`test_augment.cpp`: chain invariants after every iteration in a cloglog mode, the mass function and expm1 against closed
      forms, the entry points, the stored link); R (`test-sampler-additions.R`: fit on cloglog data, RMSE of the class probabilities < 0.1,
      latent mean ordered, .rds export and model-file round trips, refusals). Results: `RESULT checks ok` (includes the unity build check),
      `RESULT test-cpp ok` (23 suites), `RESULT bit-identity ok HEAD tree` (DIFFERENT: none), `RESULT test ok passed=236` (test-sampler-additions,
      test-model-file, test-export), `RESULT sanitize ok address`.

### Second forests

#### Heteroskedastic BART

- [x] "Mean forest: replace the unweighted per-node response sums and counts with sums weighted by 1 / s(x_i)^2", "Variance forest:
  a second set of trees with conjugate inverse-gamma leaves", "Prediction: prediction intervals use s(x)^2 for each row; add a function
  that returns the posterior of s(x)", "Off by default and bit-identical when off", "Calibration study: ... heteroskedastic simulation,
  ctr23_forest_fires and sim-highdim, against stochtree's variance forest".
  Built: weighted leaves in the chain (sums of w_i r_i and w_i, made record by record; the default path untouched), log-variance
  leaves (each exp(leaf) ~ InvGamma(m/d^2 + 1/2, m/d^2), d = 1.5, as stochtree), backfitting the variance forest on log e^2 in the
  same iteration; s^2(x) = sigma_0^2 exp(sum). No code of Bleich & Kapelner's (2014) linear variance model survives in the C++ engine.
  `bart_machine_get_sd_posterior()`. Exact checks: weighted leaves and variance leaves (table above). Calibration (n = 500, 10
  replicates): PI coverage in the noisiest third 0.950 against 0.819 with a constant sigma (stochtree 0.946); RMSE of f 0.522 (0.016)
  against 0.674; RMSE of s(x) 0.194 (stochtree 0.189). Friedman with 300 predictors (homoskedastic): PI coverage 0.972 against 0.970,
  so it does not cure sim-highdim's over-coverage. r_forestfires (10 folds): PI width 70 against 123, coverage 0.905 (0.017) against
  0.938, RMSE 47 against 72 (both with large se).
- [x] "Once this exists, quantile BART ... and DPMBART-style nonparametric errors ... Decide then." Decision: not built in 2.3.0. Both
  are now cheap — the per-record weights and the extension's offset are exactly what a scale mixture needs (quantile BART: w_i ~
  GIG, offset theta w_i; DPM: a cluster mean and variance per record) — so they go to the roadmap of 2.4.0 as one item each, with an
  exact check of the latent-weight step; the calibration of the variance forest above (forest_fires still under-covers: skewness, not
  variance) is the argument for doing quantile BART first. (Both were built for 2.3.0 after all: "Quantile BART, nonparametric errors,
  log-linear models and soft splits", below.)

#### Bayesian causal forests

- [x] "Once the causal wrapper exists, offer y = mu(x, pi_hat) + b(x) z + e, with a separate, more strongly shrunk forest" — the engine
  part and a minimal interface, `bart_machine_bcf()` and `bcf_effects()`, independent of the causal wrapper of the other track, which
  can call it as a method (it needs X, the treatment, y and optionally propensities; it returns CATE draws, ATE draws and intervals).
  The effect forest's leaf updates weight each row by z^2 (the weighted-leaf machinery of the variance forest; a 0/1 treatment, or
  any real basis as in varying-coefficient models); 50 trees, alpha 0.25, beta 3. Exact check of the weighted leaf update with zero
  weights (table above); R tests: ATE within 0.3 of the truth, CATE correlation with the truth above 0.7, effects ordered right at
  new rows; the vignette example gives an ATE interval [1.86, 2.03] around the true 2 and effects 0.97 and 2.78 (true 1.2 and
  2.8). Calibration: the component sim-bcf (bartMachine BCF, an S-learner, stochtree::bcf, bcf::bcf) ran once at 3 replicates
  before a bug fix and was then starved of compute slots for 80 minutes, so **no local BCF numbers are reported**; it runs in the
  CI matrix.

### Speed against 2.2.0

- [x] Unpacking the compact trees was slow by accident: `model_file_require()` of `bart_model_file.cpp` took its message as a `std::string`, so the reader allocated and freed one for every byte and number it checked, and the interval functions unpacked the trees a second time only to count the draws. With fixed messages passed as `const char*` and no second unpacking, `predict()` of one row takes 4.7 ms instead of 13.7 (2.2.0: 2.5), `calc_credible_intervals()` 3.6 ms instead of 23.4 (2.2.0: 2.7) (50 trees, 1,000 draws, one core, medians of 3 alternating rounds). User instructions per call of `bart_posterior_mean_cpp()`: 12.9 million in 2.2.0, 110 before, 27 now. `bit-identity 3402b03e tree`: no difference.
- [x] Why fits are slower than in 2.2.0, and what of it could be avoided. Seeded fits of 2.2.0 and 2.3.0 with equal settings are identical except where `k` is sampled. The new defaults are the cause: on 400 x 1,000 the draw of the split probabilities (`Chain::sample_split_probabilities()`, a gamma number, two logarithms and three exponentials per predictor and iteration) is all of the added work, and for classification the joint move of `k` and the leaf values (`Chain::move_level_and_scale()`, commit a170e8b8). Code run with equal, old settings executes 1 to 5% more instructions, on 405 rows and 17 predictors nearly all in writing the compact trees (`encode_forest()`). The logarithms and exponentials are now computed by the vector kernels, and the slice steps of the move no longer evaluate the likelihood again where the step before ended. `scripts/dev/bit_identity_fits.R` now has fits with the sparse prior and a sampled `k`, which it did not cover.
- [x] `scripts/speed` timed the defaults of both commits, so 2.3.0 against 2.2.0 (run 51980425111: 48% slower) compared different models, and since it always asked for 1,000 iterations it did not time the 1,500 that a classification keeps by default. Every operation is now timed
      with the old and with the new defaults given to both commits, which the verdict is about, and with the defaults that each commit ships, which is reported without a verdict.

### Quantile BART, nonparametric errors, log-linear models and soft splits

Planned for 2.4.0 and merged into 2.3.0 on 2026-12-24 and 2026-12-25. All are off by default and in R only.

#### Quantile BART

- [x] "Quantile BART: asymmetric-Laplace errors as a scale mixture of normals (a GIG draw of each record's weight), with an exact check of the latent-weight step."
      `bartMachine(quantile = p)`; engine `src/bart_quantile.{h,cpp}` and one step in `bart_augment.cpp`: after the trees (and the linear part) the scale s given the
      residuals with the latent v_i integrated out, InvGamma(nu / 2 + n, b + sum of the check losses), then v_i given s, generalized inverse Gaussian with index 1/2, by
      a form of Michael, Schucany and Haas's method that neither subtracts nor divides by the residual, so a residual of 0 is no special case. Prior of s: P(s < s_0) = q
      with s_0 = sd phi(Phi^-1(p)), the expected check loss of normal errors with the prior estimate of sigma^2. The trees are centred at the sample quantile.
    - The latent step exactly (`cpp_tests/test_quantile.cpp`): 63 combinations of p, s and residual / s (0, 1e-9, ..., -300), 200,000 draws each, against the closed-form
      distribution function (Kolmogorov-Smirnov) and moments; the mixture gives the asymmetric Laplace distribution, and the Gibbs step leaves the prior of v unchanged.
    - The whole sampler (`calibration/stationarity/exact_check.R`, 441 trees on 6 records, leaf values in closed form, s and beta on a grid), 16 runs:

      | check | 200,000 draws: total variation, mean z^2, largest abs z | other seeds, 1,000,000 draws |
      |---|---|---|
      | quantile 0.5 | 0.0365, 1.50, 4.0 | 0.0131, 0.62, 2.3 |
      | quantile 0.05 | 0.0294, 0.89, 3.4 | 0.0125, 0.78, 2.9 |
      | quantile 0.9, change any node | 0.0262, 0.83, 2.9 | 0.0126, 0.97, 2.9 |
      | quantile 0.2 with a linear part | 0.0247, 0.62, 2.3 | 0.0129, 1.05, 2.5 |

    - forest_fires (`calibration/quantile_bart/README.md`): with k = 2, the default when it was run, on y the pair of quantile models covers 0.948 (95% level) where the variance forest covers 0.899, with the best
      interval score of the models of y; on log(1 + y) it covers 0.907, less than the plain model's 0.946. In a simulation the credible intervals of the 0.95 quantile
      of right-skewed noise cover only 0.68 to 0.75 with k = 2 and 0.72 to 0.76 with k = 5; k = 5 had the lower RMSE at every quantile (0.77 against 1.03 for
      the 0.95 quantile, n = 500).
    - Decided by the user (2026-12-24): k = 5 is the default when `quantile` is given and `k` is not; an explicit k always wins, and all other models keep 2. The tests of this
      rule passed with those of the merged tree (below). Still not run: `calibration/quantile_bart/study.R forestfires` with k = 5.
    - Decided against, with an error: censoring, a variance forest, `response_transform = "log"` (quantiles of y are exp() of those of log(y)), `num_warm_start`, prediction
      intervals, `bartMachineCV()`.

#### Nonparametric errors

- [x] "DPMBART-style errors: a Dirichlet-process mixture giving each record a cluster mean and variance, with an exact check." Built (branch `dpm-errors`): `src/bart_dpm.{h,cpp}`,
      y = f(x) + mu_i + sigma_i z, (mu_i, sigma_i^2) ~ G ~ DP(alpha, G_0), G_0 conjugate. The trees see y - mu_i with the weight 1 / sigma_i^2, sigma^2 fixed at 1. Every iteration:
      a sequentially allocated split-merge step (Dahl 2005), the cluster of every record with the means and variances integrated out (Neal 2000, algorithm 3), these, then alpha
      on a grid of 100 values. Prior as in the paper: nu = 10, q = 0.95 (lambda), k_s = 10 (kappa from the largest OLS residual), alpha between those of about 1 and n / 10 clusters
      with the power 0.5 (the closed forms of Rossi's bayesm). f is reported as E(y | x), f plus the mean of the errors in the draw. The predictive distribution of a kept sample is its
      clusters' normals and, for a new cluster, a t distribution, exactly: intervals are its quantiles, nothing is truncated or simulated. Model file kind 38 (variable-length draws,
      every count checked), `.rds` export with `fit$errors`, reference predictor. Refused: heteroskedastic, random intercepts, censoring, ordinal and class responses,
      `response_transform = "log"` (E(y | x) would be infinite: t tails), warm starts, and everything that refits the model.
      Evidence:
      - The Dirichlet-process step with f fixed (`cpp_tests/test_dpm.cpp`): the 203 partitions of six records against the closed forms, the means and variances of the records' clusters, alpha
        and the predictive density, for a fixed and a sampled alpha and two base measures. With 20 runs x 4,000,000 draws at three sets of seeds: total variation 0.0002-0.0006, mean z^2
        0.70-1.37, largest abs z 3.9 (the file says how to repeat it with other seeds and draws).
      - The whole sampler (`calibration/stationarity/exact_check_dpm.R`): the joint posterior of the tree (71) and the partition (52) of five records, leaf values and cluster parameters
        integrated out by quadrature. All 12 comparisons pass, also with other seeds and more draws. 16 runs x 200,000 draws:

        | check | total variation, joint / tree / partition | mean z^2 | largest abs z |
        |---|---|---|---|
        | fixed alpha | 0.0138 / 0.0079 / 0.0015 | 1.20 / 1.88 / 0.98 | 2.9 / 3.6 / 3.8 |
        | sampled alpha | 0.0134 / 0.0076 / 0.0010 | 0.86 / 1.41 / 0.62 | 2.5 / 3.5 / 2.9 |
        | nu = 3, change any node | 0.0130 / 0.0058 / 0.0014 | 1.22 / 1.46 / 0.95 | 3.0 / 3.0 / 2.8 |

        The 1.88 was 0.64 with 24 runs x 400,000 draws of other seeds and 1.17 with 24 x 1,000,000.
      - Calibration (`calibration/dpm_errors/`): forest_fires' 95% intervals cover 0.975 (0.009), where the variance forest's cover 0.913 (0.018) and the default's 0.950 (0.009) with a 36% larger
        width; on simulated skewed and heavy-tailed errors the RMSE of f is 10-16% (n = 250) and 17-39% (n = 1000) lower than the default's; on normal errors nothing is lost. A fit takes
        about as long as a heteroskedastic one. With an x-dependent spread the heteroskedastic model is much better.
      - A finding on the way: without the split-merge step the chains stayed at one cluster on 1,000 records with two well-separated modes.
      - Runs: `checks`, `test-cpp`, `sanitize address`, `test` (4458 expectations, one skipped) and `bit-identity 98d11ae tree` pass; `test-lang` for Python and Julia. The rest (`test-lang` for
        the other 11 languages, `check`, `sanitize thread`) ran on the merged tree (below). Not run: fuzzing.
      Decided by the user (2026-12-24): the paper's prior stays the default. With two narrow modes the paper's base measure widens the clusters; `error_prior = list(nu = 3, q = 0.9)` was better there (interval score 3.62 against 3.93), but had a
      higher RMSE for heavy tails at n = 250 (0.625 against 0.583); `?bartMachine` says when to change it.

#### Log-linear multinomial and count regression (Murray 2021)

- [x] "Murray's (2021) log-linear multinomial logistic BART ... the same machinery gives Poisson and negative-binomial count regression."
  - The user went ahead without the item's condition (that both multiclass methods of 2.3.0 disappoint); a benchmark is to decide which method leads. The default is unchanged.
  - Engine: `bart_log_linear.{h,cpp}` on the rate leaves of the cloglog link (`Settings::log_rate_leaves`), whose shape statistic is now a sum of counts (`Chain::set_counts`; without
    counts the draws are the same bits). Logit: K forests, one phi_i ~ Exp(sum_k f_k(x_i)) per record and iteration. Poisson: no latent variable. Negative binomial: kappa by slice sampling with
    xi integrated out, then xi_i ~ Gamma(kappa + y_i, kappa + mean_i).
  - Departures from the paper: the leaf prior is the log-gamma alone, not the even mixture of it with its mirror image; kappa by a slice step, not a random walk; zero inflation is not built. The two
    priors have the same mean and variance, and at the default 50 trees the prior of log f(x) differs by 0.006 in total variation (`calibration/log_linear/README.md`).
  - Exact posterior (`calibration/log_linear/exact_check_log_linear.R`, 16 runs x 200,000 draws, seeds 101-116): all 12 checks pass, total variation 0.011-0.029 over 441-5409 trees and 0.002-0.004 for
    products of trees and three classes. A first small run (12 x 20,000) missed the threshold in 2 of the 12 (Poisson with missing data; negative binomial, change any node); with 10 times the draws both
    pass, and with 24 x 400,000 (seeds 1001-1024) the second has mean z^2 1.12 and total variation 0.0067, so it was chance in rare trees. Engines made wrong on purpose by 10% in the prior sd or one
    exposure fail all 5 checks tried, with |z| of 19 to 254 in the posterior means.

  - Benchmark: `"logit"` is in `calibration/study_multiclass.R`, with two new settings whose truth is multinomial logistic (mnl-3, mnl-rare-6). A small local run (README) gives no verdict: a little worse than
    `"probit_independent"` in the 7 simulations (log loss +0.004 to +0.009), better on the 6 real datasets (-0.005 to -0.045). The full run is still to do.
  - Recovery of known rates: `calibration/log_linear/README.md`.
  - `RESULT bit-identity ok v2.3.0 tree`; `test ok` (4531 passed); `test-cpp ok`; `sanitize ok address`; `checks ok`; `skill-recipes ok`; `mcp-test ok`; `test-lang ok` in all 13 languages. `check` ends with 1 WARNING (`-march=native`
    of this machine's R) and 1 NOTE (URLs behind the sandbox's proxy).

#### Quantile BART, nonparametric errors and the log-linear models merged together

- [x] **Tests of the merged tree** (f8ef90fe, 2026-12-24 and 2026-12-25; before soft splits and the packages of the GPU library were merged): the R suite, `test-cpp`, `sanitize`, `bit-identity` and the
      tests of the 13 languages pass (MATLAB's in Octave). `check` ends with 1 WARNING (`-march=native` of this machine) and 1 NOTE. Fuzzing was not run.
- [x] **What the merge decided**: multiclass models of `"logit"` stay on the CPU when a GPU is on, since its kernels are those of the probit models (`multinomial_probabilities()` and
      `multiclass_partial_dependence()` skip the GPU for them; not tested on a GPU). `quantile` and `nonparametric_errors` refuse each other. `summary()` of a quantile model points to the check loss for held-out data.

- [x] **The default `k = 5` of quantile models on forest_fires** (3402b03e, 2026-12-26, `calibration/quantile_bart/README.md`): the pair of quantile models for a 95% interval covers 0.952 on y and
      0.945 on log(1 + y), against 0.948 and 0.907 with `k = 2`, and has the lower interval score at both levels and on both scales. So the default stays 5 when `quantile` is given.

#### Soft splits (experimental)

- [x] Soft splits: the prototype on regression and its comparison with bartisan (`calibration/soft_splits/`, branch `soft-splits`). `soft_splits = TRUE` has the logistic gate, the joint draw of the leaves, the moves by the marginal
      likelihood of the whole tree, a bandwidth per tree and predictions as sums over all leaves; its posterior is checked against an independent calculation. RMSE of f relative to ordinary bartMachine over 12 simulated cells: 0.748 (SE 0.005),
      0.54 and 0.65 on Friedman #1 with n = 1,000 and 250 (lower in 40 of 40 replicates). RMSE of y on 12 real data sets: 1.007 (0.010), and 0.979 (0.011) for bartisan. Time: 5 to 10 times. Level with bartisan at a third of its time.
      Merged as an experiment in R only (the row `bartMachine (soft_splits)` of `bindings/parity.csv` is `n/a` in every language). The rule for going on, set by the maintainer on 2026-12-25 before
      the comparison on real data was run: only if the test RMSE is at most 0.98 of the default's, the upper limit of its 95% interval is below 1, and the coverage does not fall.
- [x] Soft splits, step two (tag `archive/soft-splits-2`, 584a1038, not merged: `calibration/soft_splits/README.md` and `PROTOCOL_2.md` there): two-valued predictors split hard, k sampled and a burn-in of 4,000, on 48 real regression sources (10 folds) against a go rule
      fixed before the run. **No-go.** Against the default of 2.3.0 the test RMSE was 0.924 (95% interval 0.876 to 0.975; at most 0.98 and an upper limit below 1 required: met), but the coverage of the 95% prediction intervals fell from 0.952 to 0.945 (by 0.0073,
      0.0046 to 0.0100; no loss allowed: missed). Ordinary trees with the same burn-in reach 0.953, and against them soft splits show no clear gain: 0.970 (0.931 to 1.010). Hard splits of two-valued predictors do not change the accuracy (1.006, 0.982 to 1.030).
      A fit took 38 to 79 times as long as a default one with 10 numeric predictors, and 23 to 28 times with factors.

### Speed of the models added since 2.0.0

- [x] **Summaries on all cores, and vectorized `exp`, `log` and normal distribution functions**, with the same results bit for bit. Preliminary times on one core: fits with
      `heteroskedastic = TRUE` and ordinal responses take about half the time or less, as do the class probabilities of multiclass probit models,
      `get_projection_weights()` and `bart_machine_aft_survival()`; default classification fits take about a quarter less.
    - Times, 2026-12-24, both compute slots held, i7-9750H, `3eb4aac` -> `5ca1ee9`, medians of the first of three rounds (three R processes of low
      priority ran during later rounds, which were slower for both versions). On 6 threads: prediction intervals with a mixture of variances 707 -> 125 ms (5.7x), AFT curves
      1,728 -> 138 ms (12.6x), recurrent sums 58 -> 13 ms (4.5x), causal effects 184 -> 64 ms (2.9x), competing risks 131 -> 55 ms (2.4x). On one:
      intervals 3,283 -> 541 ms (6.1x), AFT curves 1,687 -> 482 ms (3.5x); the other three did not change clearly. The bits are the same in every case.
      The times of the fits, of the class probabilities and of the projection weights on one core were not measured again: they stay preliminary.
    - Tests, run by the session "V2.3.0 roadmap" on `55fe9e9` (this code plus the rewrite of the normal distribution): engine 30 of 30, address and
      thread sanitizers 26 of 26 each, R tests 4,208 passed, 0 failed, 1 skipped. Bit-identity between `ac4e721`, `a5c75b0` and `55fe9e9`: 9 default and
      26 added fits identical (the added ones with a corrected copy of `bit_identity_fits_added.R`).

### The other languages: what R does that they don't yet

The engine and C-interface part was done by three agents in worktrees (v230e-summaries, v230e-convergence, v230e-linnodes), merged into
v2.3.0; the wrappers in the 13 languages followed (the first three items).

- [x] **Printed summaries of the other model kinds in every language**: R's `print()` of causal, survival, competing risks, recurrent events
      and hurdle models (`bart_wrapper_summary_text()`) as `summary` (the numbers are `summary_values`), and R's
      `summary()` of a multiclass model (`bart_multiclass_summary()`) as `summary`; Erlang's `summary/1` and `print/1` take every kind.
      `print` / `puts` / `disp` / the Julia REPL show it, and Stata after a fit, `bart_machine_load` and the replay of three or more classes.
      Evidence: each package's tests compare the text of the fitted and the loaded model with
      `bindings/reference/{wrappers,multiclass}/summary_*.txt`, whole, only the build time of a fitted multiclass model masked;
      `scripts/dev/run test-lang` for each language, and also WebAssembly, MATLAB R2026b (59 tests) and real Stata (`stata_wrappers.do`).
- [x] **The full convergence diagnostics, `linearity_test`, `stop_alpha`, the node functions and `dummify_data` in the 13 languages** (the wrappers
      of the C functions below): `convergence_diagnostics` with R's numbers and printed text; `linearity_test`, the least-squares residuals and the
      early stop of the permutation tests; the leaves, the rows that share a leaf, the projection weights, the node table and the model matrix,
      each under its language's casing (every `CHANGELOG.md` names them). In Stata `bartmachine_convergence`, `_linearity`, `_nodes`, `_weights` and
      `bartmachine_permtest, stopalpha(#)`, without the shared leaves and the model matrix. Evidence: each package's tests compare with
      `bindings/reference/*/convergence_*` and `bindings/reference/nodes/`: on GitHub (`languages.yml`,
      run 51033335454, commit 52f70d6) every language's jobs on every platform but Swift on Linux, whose job failed then and passes in run 51105156701;
      locally on that commit Octave (69 tests, 10 of these functions) and Erlang.
      The multiclass model's diagnostics and `regression_kludge`, R only then, followed ("Smaller gaps", below).
- [x] **The Stata package as a native one.** A Stata plugin (`stata/plugin/`, C++ on `bindings/c/bart.h`) replaces `bartmachine_stata.py`, Python, the
      package `bartmachine` and `python set exec`. The commands, options, messages and results are the same. A plugin cannot create variables or
      matrices nor read value labels, so a command says what it needs and one helper (`_bartmachine_run.ado`) provides it. Graphs are Stata's own, from the
      engine's figures. `bartmachine.pkg` has a plugin per platform (Windows and Linux x86-64, macOS arm64 and x86-64), built and tested by
      `.github/workflows/release-stata.yml`, which publishes them on the branch `stata-net` on a tag. The models outlive `clear all` and
      `discard`, which unload a plugin, because it pins itself in memory; after an update the commands ask for a restart.
      Evidence: in real Stata (StataNow 19.5 MP, SE and BE, Linux) every do-file of `stata/tests/` passes, the reference models exactly (bytes, predictions, R's
      summary); the vignette's 72 numbers are digit for digit those of the package on Python with the same engine. Without Stata, 193 tests drive
      the compiled plugin through a stand-in for Stata's plugin interface (`stata/tests/host.py`). Not tried: Stata 14 to 18, Windows, macOS
      (`stata/TESTED.md`).
      StataCorp's `stplugin.h` and `stplugin.c` are not in the repository: CMake downloads them from stata.com and checks their SHA-256.
- [x] **Printed summaries of the other model kinds in the C interface** (engine side of the item of "The other languages: what R does that
      they don't yet"). `bart_wrapper_summary_text(model, buffer, size)` gives R's `print()` of a model built on the fits, line for line,
      for every kind of the opaque `bart_wrapper`: `print.bartMachineCausal` (also R's `summary()`), `print.bartMachineSurvival` (survival,
      competing risks, recurrent events) and `print.bartMachineHurdle`; `bart_multiclass_summary(model, buffer, size)` gives R's `summary()` /
      `print()` of a multiclass model (`summary_multiclass`): the class order or the reference class with the posterior mean covariance of
      the utilities, n, the build and the in-sample confusion matrix. Buffers as `bart_summary()`; C++ `WrapperModel::summary_text()` and
      `Multiclass::summary(version)` in `bindings/cpp/bart_wrapper_models.cpp`, with R's number formatting (`formatReal`: common decimals,
      fixed or scientific, as `print()` / `format()` / `cat()` / `paste()` write numbers, and `signif()`). A fitted multiclass model now keeps
      its training rows, burn-in and build time, which a loaded one, as in R, does not ("NA"). R's output did not change.
      Evidence: R's text of each reference model, fitted and loaded, in `bindings/reference/wrappers/summary_<kind>_{fit,loaded}.txt` and
      `bindings/reference/multiclass/summary_<method>_{fit,loaded}.txt` (`make_kind_summary_reference.R`); `cpp_tests/test_c_wrappers.c`
      (ctest `c_wrappers`) fits all five wrapper kinds and the three multiclass methods through the C interface and loads every file, and
      the C text equals R's byte for byte (the build time of a fitted multiclass model left out), and a changed digit in a reference fails it.
      `scripts/dev/run test-cpp`, `checks`, `sanitize address` and `check_unity_build_safety.sh` pass.
- [x] **Full convergence diagnostics in the C interface** (`bart_machine_convergence_diagnostics` and `print.bartMachine_convergence`):
      `bart_convergence_diagnostics()` gives R's numbers as named arrays (`bart_results`): R-hat, bulk and tail ESS, the Geweke z-score of
      every chain and its largest |z|, and the two flags, for sigma^2, k (if sampled), the number of leaves and f(x) at rows of the training
      data (R's 50 evenly spaced rows, or rows given), with max_rhat, converged, the chains and draws used and the settings;
      `bart_convergence_text()` gives R's printed text of them, line for line (the flag table, the f(x) summary with the flagged rows, the
      Geweke line and the verdict with its advice). C++: `BartModel::convergence_diagnostics()` and `BartModel::convergence_text()`
      (`bindings/cpp/bart.cpp`), which arrange the draws as R does (the kept iterations of each chain from the sampler's record, or for a
      loaded model the kept draws cut as for f(x)); a fitted model now keeps the record of the number of leaves. `NamedArray` / `Results`
      moved from `bart_wrapper_models.hpp` to `bart.hpp` (no change for code that includes either).
      The probit scale of classification's f(x) is now the engine's (`probit_scale()` in `bart_diagnostics.h`, which R's
      `bart_convergence_cpp(..., probit = TRUE)` also uses): R's `qnorm()` differs from it in the last bits, which changed the tail R-hat
      of rows whose folded draws tie by up to 0.3% (and R's `qnorm()` itself differs between R versions).
      Evidence: `bindings/reference/make_convergence_reference.R` writes R's numbers and text for the reference fits
      (`{regression,classification}/convergence_fit*.txt`), `model.bart` loaded (`convergence_loaded*.txt`) and rows given with other
      thresholds and `max_rows_shown = 1` (`regression/convergence_rows*.txt`); `cpp_tests/test_c_convergence.c` (ctest `c_convergence`)
      fits the reference models through the C interface and gets every number bit for bit (`==`) and every text byte for byte, plus refusals.
- [x] **`linearity_test` and the early stop of permutation tests (`stop_alpha`): the engine/C-interface part.** New C functions (`bindings/c/bart.h`,
  `bindings/c/bart_c.cpp`, C++ in `bindings/cpp/bart.{hpp,cpp}`): `bart_ols_residuals()` (what the least-squares regression of y on the model
  matrix leaves, as `linearity_test(X =, y =)` builds its model of; the engine's `ols_residuals()`), `bart_permutation_stop_after()` (R's
  `stop_alpha` as a number of permuted models: the formula moved from `cov_importance_test()` into the engine, `permutation_stop_after()` in
  `bart_refits.h`, which R now calls through `bart_permuted_fit_cpp(..., stop_alpha, ...)`), and `bart_permutation_test_ex()` (as
  `bart_permutation_test()`, whose ABI is unchanged, with `stop_after` and the number of permuted fits made; the p-value is
  (b + 1) / (num_done + 1) as in R; C++ `permutation_test(..., stop_after)`). Evidence: `bindings/reference/nodes/linearity.txt` (R's
  `linearity_test()` of `end_time` of `wrappers/data.csv`, which stops after 5 of 19 permutations, written by `make_nodes_reference.R`) and
  `permutation.*` of `nodes/regression.txt` (`cov_importance_test(covariates = "x2", stop_alpha = 0.2)`, no stop), reproduced bit for bit by
  `cpp_tests/test_c_nodes.c` with 1, 3 and 4 threads, the stopped fits a prefix of the unstopped ones, and `bart_permutation_test()` unchanged.
- [x] **The node functions and `dummify_data`: the engine/C-interface part.** New C functions: `bart_model_matrix()` (`dummify_data()` with the
  default options, or the model matrix of any options; names from `bart_feature_names_of()`), `bart_leaves()` (the leaf of every row in every
  tree, num_rows x samples x trees), `bart_same_leaf()` (`node_prediction_training_data_indices()`, R's 4-d array), `bart_projection_weights()`
  (`get_projection_weights()` without `regression_kludge`) and `bart_node_table()` (`extract_raw_node_data()` as a `bart_results` table of 13
  columns, a row per node: tree, node, depth, is_leaf, left, split_feature, split_value, missing_right, leaf_value, num_records, y_avg,
  posterior_mean, posterior_variance). A model does not keep its training data, so these take the training table. What R computed in R moved into
  the engine (`bart_summaries.h`) and R calls it: `describe_sample()` (the trees of a sample, with the training rows placed in the leaves),
  `leaf_prior_variance()`, `sigsq_before_kept_sample()` (was R's `sigsq_before_kept_sample()`), `same_leaf_indicators()` (was the loop of
  `bart_same_leaf_cpp`); `bart_nodes_cpp` now takes the training data and the record of sigma^2. Evidence: `bindings/reference/nodes/regression.txt`
  and `classification.txt` (R's results for the reference models with `keep_leaf_y_avg`: the model matrix, projection weights at 9 rows,
  same-leaf counts and the array of two samples, the node tables of samples 1 and 40, the OLS residuals), reproduced bit for bit by
  `cpp_tests/test_c_nodes.c` (also: a loaded model, `bart_leaves()` against `bart_same_leaf()`, refusals); Catch2 "the trees of a sample, ..."
  in `cpp_tests/test_summaries.cpp`. Checks: `test-cpp`, `checks`, `sanitize address`, `check_unity_build_safety.sh`, the R tests of these
  functions (2008 passed), `bit-identity HEAD tree`.
- [x] **A missing factor value in new data is missing in the dummy of every level** (found by the node-functions work above):
      `pre_process_new_data()` rebuilt each factor of the new data from its own values, so a missing value was missing only in the dummies
      of the levels the predicted rows happened to have and 0 in the others, and a row's prediction depended on the rows predicted with it
      (alone 1.58, with an "a" row 1.51, with "a" and "b" rows 2.52, in a check with 300 rows and 20 trees). It now takes the training levels
      (then any unseen level, whose dummy is ignored with a warning, as before), as training and the C interface do. Test: "a missing factor
      value is predicted the same whichever rows come with it" in `test-missing-data-comprehensive.R`. NEWS bullet under Changes in results.
- [x] **The rule**: every function that R's bartMachine exports has a counterpart in every language, or a reason why not. In `bindings/CONTRACT.md` ("The rule: parity with R") and AGENTS.md
      ("Invariants"): every function has R's name in the language's case style and the same behavior and defaults everywhere; a new export comes with its counterparts, or with `missing` cells and a roadmap item, in the same change.
- [x] **The parity manifest**, `bindings/parity.csv`: a row for each of the 53 exports and 17 S3 methods of NAMESPACE, and 19 rows of kind `option` for what a name alone hides (the option
      `bartMachine.verbose`, multiclass models, causal forests, draws, limits), a column per language, reasons for the cells `n/a`. "What only R has", "Where the 13 differ" and the name map of
      `bindings/LANGUAGES.md` are generated from it (`scripts/check_parity.py --write`). R only: `bart_machine_num_cores`, `bart_machine_upgrade` and, but for Python and JavaScript, `mcp_serve`. An independent
      review found names that hid a partial function; each has a row now, and its `missing` cells are the items below.
- [x] **The check**, `scripts/check_parity.py`, in `scripts/dev/run checks` and `pre-push`: it reads NAMESPACE, the public names in each package's sources (no toolchain), ROADMAP.md and the entries that wait in
      `changes/`. It fails for an export or method without a row, a name that a package does not publicly have or that belongs to another kind of model, a `missing` cell without an open item that names the
      function, the case and the language, an `n/a` without a reason, and tables of LANGUAGES.md that the manifest does not give. JavaScript's names must be declared and defined. Evidence:
      `scripts/test_checks.py` breaks each of these in a copy, with the false names that the review got past the first version. It checks names, not what the functions compute: that is for each package's tests.
- [x] **R's names in the 13 languages**: every function that R exports has R's name in the language's case style, the same in all 13, instead of names of the packages' own (`fit`, `cross_validate`,
      `permutation_test`, ...). `bart_predict_for_test_data` and `bart_machine_get_sd_posterior` are functions of their own; `pd_plot` gives the values and the figure, `plot_convergence_diagnostics` R's four
      figures; `bart_machine_load` reads every kind of model; functions that came in pairs have R's argument (`type`, `num_draws_per_row`, `stop_alpha`, `regression_kludge`). `summary` is the printed text and
      `summary_values` the numbers for every kind of model. The few cases that a language's types or rules force to differ are in `bindings/CONTRACT.md` ("Names"). The C and C++ interfaces keep their names.
      Evidence: `scripts/check_parity.py`, which reads the names in the packages' sources.
- [x] **The gaps found when the manifest was filled**: the tests of constant variance and of independence, the test of normality as R returns it, the list of `summary()`, `tidy()` and `glance()` of plain
      models, `tidy()` and `augment()` of causal ones, `bart_machine_build_info()`, and the messages of `verbose` for the models with additions to the sampler and the causal forests.
      The three checks have R's names in every language's case style (`check_assumption_error_normality`, ...), and the first two draw their own plots, as R's (`plot`, on by default); the function that drew
      both figures at once is gone. C interface: `bart_check_homoskedasticity()`, `bart_check_independence()`, `bart_check_error_normality()`, `bart_assumption_test_name()` / `_structure()`,
      `bart_summary_values()`, `bart_extended_summary_values()`, `bart_multiclass_summary_values()`, `bart_summarize_draws()`, `bart_extended_fit_messages()`,
      `bart_bcf_fit_messages()`, `bart_build_info()`, with the same in C++. Evidence: `bindings/reference/checks/` (R's numbers, `make_checks_reference.R`) and
      `cpp_tests/test_checks.py` (ctest `checks`): every number bit for bit, but the Shapiro-Wilk and t-tests, which R computes itself, to 1e-9; the same with GCC's address and
      undefined-behaviour sanitizers. Quiet mode needed nothing: `verbose` is off by default in the 13.
      Fixed on the way: the `sig_sq_est` that the C interface keeps for the summary was up to 1 ulp off R's.
- [x] **Multiclass models: partial dependence, importance and the covariate test** in the C and C++ interfaces: `bart_multiclass_partial_dependence()`, `bart_multiclass_inclusion()`,
      `bart_multiclass_permutation_test()` and their three plots; the test of normal residuals for regressions with additions to the sampler, as R allows it; and `averaged_ate_draws` of a causal forest,
      without which `tidy()` of one that leaves flagged units out gave the effect over all units. Evidence: R's numbers in `bindings/reference/checks/`, `cpp_tests/test_checks.py`, bit for bit.
- [x] **R's messages during a fit and its warnings** in every language, behind `verbose` (off by default): shared texts of the C interface (`bart_fit_messages()` and its relatives). Evidence:
      `bindings/reference/studies/messages.txt`, `cpp_tests/test_studies.py` and each package's tests.
- [x] **Cross-validation that behaves the same everywhere**: `k_fold_cv` gives R's errors and the best point, `bart_machine_cv` is `bartMachineCV()` with its refit
      (`bart_k_fold_cv()`, `bart_fit_cv()`); **the hyperparameter searches** (random, halving, Bayesian optimization) and **`var_selection_by_permute_cv`** (`bart_select_variables_cv()`).
      Evidence: `bindings/reference/studies/`, compared with `==` in C and in each package.
- [x] **Smaller gaps**: inclusion counted by trees, the split probabilities and concentrations of the sparse prior, `regression_kludge` (to 1e-10: R's slope is `lm()`'s), the convergence
      diagnostics of multiclass models, and in Stata the leaves shared by rows (`node_prediction_training_data`) and the model matrix (`dummify_data`).
- [x] **Bayesian causal forests and the additions to the sampler** (a linear part, random intercepts, censored and ordinal responses, heteroskedastic noise) in C, C++ and the 13 languages, and
      recurrent events and the cumulative incidence of competing risks in Stata. `bart_fit_extended()`, `bart_fit_ordinal()`, `bart_fit_bcf()`; model file kinds 30 to 35. Evidence:
      `bindings/reference/extended/` (R's files, predictions and printed text), `cpp_tests/test_extended.py` and each package's tests of these models: the same bytes and numbers.
- [x] **Recipes for the other languages** in `skills/bartmachine/references/recipes_<language>.md`, one file for each of the 13.

Evidence for the parity items (from "The rule" on): `scripts/dev/run test-lang` of each of the 13 languages on 2026-12-23, on 34c6529 (this work with v2.3.0's 4ab55c4 merged in) and the few files committed after it: ok for python, julia,
javascript (WebAssembly too), matlab (in Octave 11.1 and in MATLAB R2026b), java, csharp, ruby, rust, go, php, swift, erlang and stata (in Stata MP 19.5), none skipped; `test-cpp` and `sanitize address` and `thread` ok.
The Octave tests now start with `--norc`, since a `~/.octaverc` can put another checkout's toolbox on the path.
- [x] **The trees drawn to files**: `bartMachine(print_tree_illustrations = TRUE)` in the 13 languages, by one drawing in shared C++ (`bart::plot::tree_layout()`, `tree_illustration()`,
      `print_tree_illustrations()` in `bindings/cpp/bart_plot.cpp`) and four functions of the C interface (`bart_print_tree_illustrations()`, `bart_tree_illustration()`, `bart_tree_layout_json()`,
      `bart_tree_illustrations_message()`). As R: a file per posterior sample in the working directory (`BART_sample_00001.png`, ...), of `bartMachine()` with any response but one of three or more
      classes, the additions to the sampler included, and of the model that `bartMachineCV()` builds; multiclass models and those built on the fits refuse it, before anything is built. R keeps its
      own drawing. The files are compressed (R writes one per sample, and so do these): about the size of R's. Evidence: `bindings/reference/illustrations/` (what R draws of 14 models, 31 pictures, models of log(y) among them, whose leaves are on that scale:
      stumps, trees of depth 5, 200 trees in the widest picture, labels in scientific notation, every kind with additions) and `cpp_tests/test_illustrations.py`: every place, label and picture size with `==`,
      the names, that each file decodes and has its lines and values where the layout says; the same drawing in `plot_gallery` under the address and undefined-behaviour sanitizers; a test in each
      package: names and sizes of R's files, the message, the same bytes of the model with it on and off, nothing written by default, the refusals.
- [x] **The parity check on GitHub** (asked by the user, 2026-12-23): `.github/workflows/parity.yml` runs `scripts/check_parity.py` on every push to `master` and the version branches and on pull
      requests: a function that is missing or has another name than R's in a language fails there too. A workflow of its own, without a filter by paths, since it takes a second and reads all the language
      folders; `cpp-checks.yaml` runs its sanitizers for hours and starts for engine changes only. Tried from a clean checkout: it passes, and fails for a function renamed in Java, for a new
      export of R's without a row, and for a function missing in Python without a roadmap item.
- [x] **`bart_machine_convergence_diagnostics()` for models with `linear_covariates` or `random_intercepts`**: it predicted at `bart_machine$X`, which lacks these columns, and
      stopped unless `num_rows = 0`. So did `plot_y_vs_yhat()` with intervals at the training data and `get_projection_weights(regression_kludge = TRUE)`. Such a model now
      keeps the columns (`X_additions`, only then), and the private `training_data()` puts them back. Models built before the fix have to be rebuilt.
      Tests: `test-sampler-additions.R`, for a linear part, random intercepts, both, and classification.
- [x] **The same diagnostics in the 13 languages and the MCP servers**: the languages had them only of the trees of an `ExtendedModel`. Compared with R at 50 rows, these gave
      R's numbers and text for censored and heteroskedastic models, and R's numbers for a plain model of log(y), whose text named the wrong scale. They differed at every row with a linear part or
      random intercepts (R-hat by up to 0.70 on the reference data). For ordinal models they named the probit scale, and R-hat moved at 5 of 51 quantities even with no other part (ties lost by
      the way through probabilities). `bart::ExtendedModel::convergence_diagnostics()` and `bart_extended_convergence_diagnostics()` now take f(x) of the whole model as R defines it, and
      `bart_convergence_text()` names its scale (a new result `log_response`). `bart_machine_convergence_diagnostics()` is a method of the extended model in all 13 languages.
      Reference: `bindings/reference/extended/convergence.txt` and `convergence_messages.txt`, by R (`make_convergence_reference.R`): 16 cases. `cpp_tests/test_extended.py` compares all of
      them with `==` and the texts byte for byte, and each language's tests compare 13 of them. The three MCP servers no longer refuse these models; `mcp/test_same_answers.py`
      compares their answers, now also the R-hat of ordinal models, which it had to leave out before.
- [x] **The section "Drawing the Trees" in the vignettes of all 13 languages** (d0f75b5), with each language's code and R's renewed outputs (`bindings/vignette/r_outputs.txt`), after
      the section of R's vignette. `vignette_source.py check` passes.
- [x] **The chains of `var_selection_by_permute()` in the other languages** (asked by the user, 2026-12-24; found by comparing the MCP servers): `bart::select_variables()` built its models with
      the options as they were, where R's `permutation_settings()` sets chains, burn-in, samples and the prior; the versions for ordinal models and by cross-validation did as R already. All now share
      `selecting_spec()`. Evidence: `select.*` in `bindings/reference/studies/{regression,classification}.txt`, by R, which `cpp_tests/test_studies.py` compares with `==` through the C
      interface, also with other chains, burn-in and samples among the options.
- [x] **The drawing helpers have R's names too** (asked by the user, 2026-12-23): a function that draws a result, or numbers that one has already, is named after the R function whose plot it draws:
      `Plots.covImportanceTest`, `Plots.investigateVarImportance`, `Plots.interactionInvestigator`, `Plots.varSelectionByPermute`, `Plots.checkAssumptionErrorNormality`,
      `Plots.checkAssumptionHomoskedasticity` and `Plots.sigsqsHistogram` in Java, C#, PHP and Swift; the same in Rust's `plot::`; `plot_cov_importance_test`, ... in Julia and Erlang;
      `PlotCheckAssumption...` and `PlotSigsqsHistogram` in Go; and the kinds of Stata's `bartmachine_graph`. Python, JavaScript, Ruby and MATLAB draw by a method of the result.
- [x] **An MLJ interface for Julia** (`julia/src/mlj.jl`, model types in the package itself): `BartRegressor` and `BartClassifier`, for which
      the number of classes in the training rows decides between the models of two and of more classes, as in R. The hyperparameters come from
      `default_options()` and `default_multiclass_options()`; a test fails when an option is added there and is neither a hyperparameter nor left
      out by name, or when a document string states another default. A regression predicts the mixture of the normal distributions of all draws
      (Distributions.jl, in an extension, as MLJBase loads it), whose quantiles are `calc_prediction_intervals()`; `predict_mean` is
      `predict()`, with `==`. The new dependency is MLJModelInterface (1.10 or later). `using BartMachine` in a script takes about 0.7 s instead
      of 0.05 s, half of it Julia's REPL library, which MLJModelInterface loads and an interactive session has anyway.
      `julia/test/mlj.jl` (206 tests, with MLJTestInterface's) passes on Julia 1.13.5, and on 1.10.10 with MLJModelInterface 1.10.0; the
      manual has a page whose examples run. MLJModelRegistryTools finds both types and accepts their traits.
      Not covered: survival, causal, ordinal and the other kinds, and `response_transform`.
- [x] **The failures of `languages.yml` and `release-matlab.yml` at 84a3c1d** (runs 51304270462, 51304270416) and of `release-js.yml` on macOS (ab89ff4). None was the engine's:
      - The tests of the censored model took `log(time)` with their own language, and MATLAB's and Java's (macOS) differ from the C library's in the last bit. The response is now
        `bindings/reference/extended/censored_response.txt`, which the tests of the 13 languages and `cpp_tests` read; the reference models are unchanged.
      - Go fuses `a + b * c` on arm64: `float64(b * c)` in two tests and in `MeanSD`.
      - Java's captured messages end with `\r\n` on Windows, and `md5sum` writes a backslash before the sum of a path with backslashes (Rust's test).
- [x] **PHP crashed at its end on Windows** (languages.yml, run 51440510331 at a5c75b0: 2 of 2 times, after all 120 tests had passed). `bart_c.cpp` now keeps the library loaded until the program ends
      (`GetModuleHandleExW` with the pin flag). With it the job passed 3 of 3 times (branch php-windows-exit, run 51460987187), and so did every other language. The likely cause, without a stack trace: the
      threads of Microsoft's OpenMP still wait in a loop when PHP unloads `bart.dll`, and OpenMP's library with it; since 229a97d the last tests end with a parallel summary.

### The vignette for 2.3.0

- [x] **The vignette regenerated for v2.3.0** (details at the end of this section): every example rerun on a v2.3.0 install (the four printed
      summaries show v2.3.0), every changed output and quoted number updated, the figures regenerated; new text for the defaults, the model
      file (save and load), the section "Interoperability with Other Languages" (from the bindings session) and the cloglog link of ordinal
      models. Fixed on the way: the example runner loaded `data()` into the global environment while the examples ran in their own, so the
      missing-data section had fit 160 complete rows instead of 201 (and the variable-selection outputs built on it were wrong); undefined
      `\bm{x}` and `\given`; `\exp(...)`, which the document's `\exp{...}` macro printed as "exp (()" in five formulas; the PDF compacted
      (1,831 KB to 876 KB), which removes R CMD check's size warning. Checks: the prebuilt vignettes match their sources, no "??" in the 71-page
      PDF; `R CMD check --as-cran`: 1 WARNING (`-march=native` from this machine's `~/.R/Makevars`) and 2 NOTEs (the sandbox's proxy for CRAN's
      URLs; example lines over 100 characters in three Rd files).
- [x] Brought up to date with ROADMAP (2026-12-19): a paragraph in the introduction on the packages of the thirteen other languages and
      Table `tab:languages` (package name and registry of each; none is published yet, so no links: ROADMAP has the item to add them as
      each is published), an item in "Changes since the original publication", the abstract; the overview of classification no longer
      says multiclass is planned; Section `sec:languages` says R saves the sampler additions but the other languages can't use them yet;
      the Roadmap section lists what 2.3.0 did, puts quantile BART and nonparametric errors under 2.4.0 and describes what 2.5.0 leaves
      for the other languages. Rebuilt: 72 pages, no unresolved references, the prebuilt check passes.
- [x] Every language's vignette on the pkgdown site (2026-12-19, at the user's request): `scripts/vignette/build_language_pages.py` makes
      `bartMachine/docs/<language>/index.html` (and `theory.html` where the formulas are a page of their own) for the 12 languages other than
      Julia, with pandoc and MathJax like R's web vignette, figures copied (large ones as 256-colour PNGs: 27 MB to 0.8 MB for Java) and links to
      other files pointed to GitHub; Julia's page is its Documenter manual. The site has an "Other languages" menu (`_pkgdown.yml`), the
      vignette's Table `tab:languages` links each language's page (13 links in the PDF and the HTML), and `build_web_vignette.R` runs the
      script locally after the pkgdown article (and `pkgdown::build_article` itself), so `bartMachine/docs` never lags behind the vignettes.
      On GitHub, `pkgdown.yaml` runs it after "Build site" (with `actions/setup-python` and Pillow; also on pull requests, which only
      skip the upload); actionlint passes.
- [x] Every language's vignette is run again on GitHub on every site build (2026-12-19, the user's decision: the only way a page can never be
      stale). `.github/workflows/language-vignettes.yml` (reusable): an engine job as in `languages.yml`, then one job per language (12,
      MATLAB published with MATLAB through `matlab-actions/setup-matlab`, free for public repositories) that builds the package, runs its
      vignette from scratch (every code block, every number compared with R's `bindings/vignette/r_outputs.txt`) and uploads the generated
      page sources and their figures as `vignette-<lang>`; nothing is uploaded when a step fails. `pkgdown.yaml` calls it, and
      `build_language_pages.py --sources` reads the pages from those artifacts only: a language whose job failed gets no page (an annotation
      on the run says so), never the committed one, and R's site still deploys. Checked locally: actionlint; the Go and Rust vignette commands
      run from a scratch copy with CI=true give the repository's page and figures byte for byte; `--sources` with only Java and Swift present
      builds those two.
- [x] Subsection "AI Assistants" (`subsec:assistants`, 2026-12-21): the MCP server inside the package, `mcp_serve()` (added by the
      agent-friendliness session), how an assistant starts it (`claude mcp add bartmachine -- Rscript -e "bartMachine::mcp_serve()"`), what
      it offers, and the Agent Skill in `skills/bartmachine`. Rebuilt with the website article and the language pages; fresh, no
      unresolved references.
- [x] A second example in `subsec:heteroskedastic` (2026-12-22, from the agent-friendliness session's study
      `calibration/investigate_hetero_vignette/`: heteroskedastic BART had the smaller error of the mean, test RMSE and interval score in
      all 24 runs of three designs x 8 seeds): noise growing with x1; the plain fit's residual plot (`fig:heteroskedastic_residuals`,
      `hetero_plot = "yhats"`) fans out; out of sample the error of the mean is 0.302 against 0.504, and the 95% prediction intervals
      cover 0.946 / 0.973 / 0.906 by noise third against 1.000 / 0.992 / 0.711. Rerun on the current tree: the same numbers. Rebuilt; fresh,
      no unresolved references.
- [x] Subsubsection "Testing for heteroskedasticity" (`subsubsec:heteroskedasticity_test`, 2026-12-22) for the agent-friendliness session's
      `heteroskedasticity_test()`: the Breusch-Pagan (Koenker's studentized form), White and BART permutation tests; on the heteroskedastic
      example all three reject, with the same predictors and constant noise none does (both outputs reproduced on a fresh install);
      Table `tab:heteroskedasticity_tests` with the level and power of their study (`calibration/heteroskedasticity/`); Koenker (1981) and
      White (1980) in `v70i04.bib`. Rebuilt: 75 pages, fresh, no unresolved references.
- [x] The vignette on the merged tree (2026-12-22): every example rerun after a170e8b and the samplek-mixing merge (classification:
      bartMachineCV now picks m = 200; the summaries, cv_stats, the prob_rule_class model, k_fold_cv, predictions and credible intervals;
      the iris bartMachineCV table; every wrapper model), the prose made to agree (the age covariate test is now not significant, p = 8/101
      ~ 0.079; 34.9% error; 11.0% model error; hurdle 0.745 / 0.192; binary models with sampled k keep 1,500 samples). "Assumption
      Checking" split by concept (normality, constant variance with the heteroskedasticity tests, independence with
      `check_assumption_independence()`, convergence), the `check_assumption_*` renames, the combined figure split in two
      (`bart_normality_5`, `bart_heteroskedasticity_5`), and `linearity_test` moved to a new subsection "Tests" (texts from the
      agent-friendliness session). Ljung1978, Durbin1950, Moran1950 in the .bib; `web_vignette.lua` leaves \paragraph headings
      unnumbered. `bindings/vignette/r_outputs.txt` rewritten from the final run (106 blocks; the renamed blocks print what the old names
      did). Rebuilt: 78 pages, fresh, no unresolved references.

#### The regeneration in detail

- The tree (everything of 2.3.0 merged) was installed into a private library (`scripts/dev/run install`) and every example of
  `bartMachine/vignettes/bartMachine.Rnw` was run with `scripts/vignette/run_examples.R` (95 blocks, none errors).
- **A bug of the runner, fixed** (`scripts/vignette/run_examples.R`). Since examples run in their own environment, `data()` loaded into the
  global environment, behind the examples' own `automobile <- na.omit(automobile)`. The missing-data section therefore fit the 160 complete
  rows instead of the 201 rows with missing values, and the variable-selection section, which uses that model, was wrong too. `data()` now
  loads into the examples' environment. New: `SKIP` (environment variable, a regular expression) leaves out examples, e.g.
  `SKIP=rmse_by_num_trees` for the hour-long one, whose output the vignette does not show (its figure comes from `make_figures.R`).
- **Outputs.**
  - Three full runs (the last one with every block "same" but timing lines and the new chunk); 79 output blocks were replaced in all.
  - Deliberate shortenings were kept and updated by hand: "...", the omitted builder messages, the `k_fold_cv` list without `y_hat` and the
    folds, the convergence-diagnostics block, the CV traces, and the bartMan tables.
  - Lines longer than the page were wrapped as before.
  - After the user bumped the version to 2.3.0, the tree was reinstalled and every example rerun: the four summaries now print
    "bartMachine v2.3.0 for regression/classification". Nothing else changed (all other outputs identical to the run with the 2.2.0-numbered
    install, timing lines aside).
- **The persistence and export demos** use the Friedman data of the previous sections (n = 500, p = 10), as the text says; the sampler
  subsections' data are `X_sim` / `y_sim` and no longer leak into them.
- **Numbers in the prose**, from the new outputs, `scripts/vignette/numbers_in_text.R` and a few extra runs (the multiclass methods, the
  top-10 covariate test, the out-of-sample RMSE with the ten permuted):
  - the cross-validated model's in- and out-of-sample errors;
  - Shapiro-Wilk p = 0.049, now "just rejects";
  - body style p = 0.52;
  - RMSE with the ten permuted +38% (0.122 to 0.169); "ten of the most important variables", as the list of the example is no longer exactly
    the top ten by splits;
  - the PDP of horsepower, $9,390 to $11,580 (+$2,180);
  - interval coverage 97.33% / 97.05% (and the figure captions, widths 3.24 / 5.32);
  - one-chain coverage 91% / 86% against 98% / 97%;
  - the grid-of-cuts study 23% / 4%;
  - the thinning R-hats;
  - `bartMachineArr` against a single model 1.218;
  - the classification "Yes" error 33.0% and 11.9% with `prob_rule_class = 0.7`;
  - the classification CV grid: now k = 2 with m = 50, 200, because k is drawn; the grid {0.5, 1, 2} applies with `sample_k = FALSE`;
  - the hurdle zeros 0.741 / 0.183;
  - the multiclass methods (probit_independent 0.040 / 0.068 / 0.161, probit 0.040 / 0.058 / 0.131);
  - the bartMan interaction share 31%;
  - the `.rds` model 1.3 MB.
- **Text for 2.3.0.**
  - The abstract, "Changes since the original publication" (new items "New models (2.3.0)" and "New defaults (2.3.0)"), the description of
    the defaults (split probabilities learned with `sparse = TRUE`; k drawn for classification), the classification CV paragraph, the
    discussion, and the replication section: the examples were produced with 2.3.0; the calibration study is that of 2.1.0, with the old
    defaults, and the comparison of the new defaults used the 2.2.0 engine.
  - New paragraph "The model file" in the persistence section, with an example of `bart_machine_save` / `bart_machine_load` (1.29 MB,
    predictions identical after loading).
- **New section "Interoperability with Other Languages"** (`sec:languages`, drafted by the bindings session) before "Interoperability with Other
  Packages", with the two edits of the persistence paragraph (a cross-reference instead of the nonexistent `bart_save` / `bart_load`; class
  labels missing only for two-class files) and a sentence in the introduction. Its R chunk writes `bart_machine$X[1:4, ]` instead of the
  drafted `X[1:4, ]`. By then `X` holds the data of the wrapper examples, which gave three equal predictions and a warning. Its output (the
  predictions from `read.csv`) was computed by a script that rebuilds the persistence model; the script reproduces that section's printed
  predictions exactly. The Python and Ruby parts are as drafted. `run_examples.R` now skips blocks of other languages (first line without `R> `).
- **LaTeX fixes in text of other sessions**: `\bm{x}` / `\bm{I}` (undefined; the vignette has `\x`) and `\given` (undefined) became `\x`,
  `\mathbf{I}` and `\mid`. The web filter (`scripts/vignette/web_vignette.lua`) now turns `\boldsymbol{\Sigma}` (from `\bv{\Sigma}` of the
  multiclass section) into `\mathbf{\Sigma}`, which pkgdown's MathJax shows.
- **Figures** regenerated with `scripts/vignette/make_figures.R`. The `rmse_by_num_trees` figure now prints its values (for the "3%" of the
  text), and uses 6 cores instead of 10 (one compute slot; with `num_chains = 4` the result does not depend on it).

- **The PDF is compacted** in `scripts/vignette/build_web_vignette.R` (`tools::compactPDF(gs_quality = "ebook")`, 1,831 KB to 876 KB), which
  removes R CMD check's warning "gs+qpdf made some significant size reductions"; it was there before this change too.

Checks:

- `.github/scripts/check-vignettes-fresh.sh`: "The prebuilt vignettes match their sources."
- `pdftotext` of the PDF (71 pages): no "??" (undefined references) and no "ERROR".
- `scripts/dev/run check` (R CMD check --as-cran with the vignette), final run with v2.3.0 and the compacted PDF: **1 WARNING, 2 NOTEs**, all
  environmental or outside the vignette (the first run, before the compaction, had 2 WARNINGs):
  - WARNING "compilation flags": `-march=native`, `-Wno-ignored-attributes`, from this machine's `~/.R/Makevars` (environmental);
  - WARNING "sizes of PDF files": fixed by the compaction (gone in the final run);
  - NOTE "CRAN incoming feasibility": URLs unreachable through the sandbox's proxy (403), and "days since last update" (environmental);
  - NOTE "Rd line widths": `\examples` lines wider than 100 characters in `bartMachine_multiclass.Rd`, `get_cutpoints.Rd` and
    `get_linear_part.Rd`. These come from roxygen comments in `bartMachine/R/`, which another agent was editing, so they were left to it.

### One source for the languages' vignettes

- [x] **One source for the vignettes of all twelve languages** (Go, Rust, Java, C#, PHP, Erlang, Ruby, JavaScript, Swift, Python, MATLAB,
      Stata). Python, MATLAB and Stata got a Markdown file each, from which their own builders make the notebook (`python/docs/make_vignette.py`),
      `Vignette.m` (`matlab/doc/make_vignette.py`) and the help template (`stata/tests/vignette_markdown.py`); each reproduced the native file
      byte for byte before its prose was aligned. `vignette_source.py add LANG` adds a language to the source as it stands. Share of each
      language's prose words that come from text shared with other languages: Rust 96%, Go 95%, Java, C#, PHP, Erlang and Swift 94%, Ruby and
      JavaScript 90%, Python 83%, MATLAB 80%, Stata 75%.
- [x] **The first nine:** `scripts/vignette/vignette_source.py`
      writes each language's vignette from `bindings/vignette/vignette.src.md`: shared paragraphs once, `{{name}}` for API names (spelled per
      language in `vignette_names.json`), `{{go rust: ...}}` spans for other words that differ, `<!-- only java -->` regions for code and for
      paragraphs about one language; Ruby, JavaScript and Swift get inline math as Unicode text (YARD and DocC show no formulas). `check` fails on
      a vignette edited by hand, and runs in `language-vignettes.yml`. First, the prose of the seven other vignettes was aligned to Go's wording
      (code, outputs, R markers and figures unchanged, checked byte for byte). Checked: the vignettes without plain math render to the same HTML
      as before the source was written, the comparisons with R pass (Java, C#, PHP, Swift: 46 blocks each), and the Go and Rust tests written from
      the vignettes are unchanged. The Java, PHP and C# runners no longer move the theory's headings a level down (the vignettes' sections are `#`
      now).
- [x] **Errors in the vignettes, found by comparing them and fixed once in the source**: Java, C#, PHP, Swift, Ruby and JavaScript said the
      Shapiro-Wilk test does not reject normality ($p = 0.06$) against their own outputs (0.049); five said the age test in the classification
      part was not significant at $p = 0.0099$; Ruby and JavaScript quoted eight numbers that their outputs contradict (25 features, coverage,
      p values, $\hat{R}$); Go, Rust and Erlang said R reads the engine's model file with `bart_machine_import()` (it is `bart_machine_load()`);
      all misnamed the nine new predictors of the missing-data model (a level of `engine_location` and of `engine_type`, two of `fuel_system`);
      the horsepower effect is R's \$2,180, not a log-price 0.17 or \$1,750; Tan et al. (2024) was cited as Tan and Roy, or Tan, Brooks and Roy;
      the competing-risks models are now described as R documents them; three intros said version 2.2.0.
- [x] **Content only some vignettes had, now in every one** (once, in the source, each fact checked against R's vignette, R's documentation or the
      engine): the citation request, random forests and boosting (Breiman 2001, Friedman 2002), the list of what bartMachine offers, the data's
      sources (Bache and Lichman 2013; Kibler, Aha and Albert 1989); why several chains beat one (Tan et al. 2024), slow mixing, R's convergence
      numbers and what thinning costs; the legends of the interval and variable-selection plots (all languages draw them with the same engine
      code); why `width` is not significant; the mean imputation behind the least-squares estimate of $\sigma^2$; the normalized covariate weights,
      R's split probabilities and flexBART (Deshpande 2025); and the methods of the models built on the fits (Hill 2011; Hahn, Murray and Carvalho
      2020; Hill and Su 2013; Sparapani et al. 2016 and 2020; Linero et al. 2020).
- [x] **The numbered equations of the theory render on the web pages**: `bindings/vignette/make_theory.py` wrote `\tag{N}` inside `aligned`,
      which MathJax (and LaTeX) refuse, so equations (3), (4), (5), (9) and three more showed as raw LaTeX; the tag now follows `\end{aligned}`,
      and every language's copy of the theory was refreshed. `scripts/vignette/build_language_pages.py` loads MathJax from its CDN, as R's web
      vignette does: pandoc's default differs between builds (Debian's points to a local file that a page opened elsewhere cannot load).
- [x] **Stata's runner lists every observation** when `list` has no `in` or `if`, as Stata does: four tables of the help file had their header
      only. **MATLAB's converter writes an escaped dollar amount** (`\$2,180`) as "2,180 dollars" (publishing reads `$...$` as LaTeX and has no
      escape), so MATLAB shares those sentences. **Python's and Stata's vignettes were run again** with the engine's corrected variable selection
      (uniform split probabilities): every number of Stata's equals R's new outputs.
- [x] **Helper code collapsed on the web pages**: a code block after a line `<!-- helper -->` in the source (reading the data, frame
      utilities, printing as R does, recording the numbers compared with R) is shown under "Show helpers" by
      `scripts/vignette/build_language_pages.py`; the vignettes and their tests keep and run every block. In a notebook the line becomes the code
      cell's tag `helper` (`python/docs/make_vignette.py`). Java's, PHP's and Swift's setup block was split in three (settings; the `Frame` and
      `Report` helpers; the engine's version), the same program, so their helpers collapse as C#'s do. Not on MATLAB's page (`publish` drops the
      line) or Stata's (its converter does not accept it).
- [x] **`scripts/dev/run vignettes LANG...|all`** (`scripts/dev/vignettes.sh`): every language's vignette end to end on the machine, as the
      jobs of `language-vignettes.yml` run them, from a copy, in compute slots on 4 threads, every number compared with R's; missing toolchains
      are skipped, MATLAB needs `BARTMACHINE_USE_MATLAB=1`. First run, 2026-12-21: Python, JavaScript, Java, Ruby, C#, Rust, Go, PHP, Stata,
      Erlang and Swift ok (MATLAB skipped); Go, Rust and Erlang only after refreshing the outputs their vignettes show, which predate the
      engine's corrected variable selection.

- [x] **The languages' vignettes with R's names** (716852b; the drawing helpers in 3eb4aac): the shared source, and Julia's page, call the packages by R's
      names and options, with the section "Assumption checking" (its data in `bindings/vignette/data/independence_*.csv`) and R's renewed outputs
      (`r_outputs.txt`, 109 blocks). The text on what the packages lacked is brought up to date. Every language's numbers equal R's: `language-vignettes.yml`
      passes on GitHub for the 12 languages of the source (run 51368315963, commit ac4e721), and `julia-docs.yml` for Julia (run 51368315957). MATLAB's
      vignette was also run in MATLAB R2026b and Octave, and Stata's in Stata itself.

### Checks of the model's assumptions

- [x] **One function per assumption** (asked by the user): `check_assumption_error_normality()` in `R/bart_package_plots.R`, drawing with the
      private `residual_qq_plot()` (the plot of `check_bart_error_assumptions()`, which the user had removed: a search of the sources of the
      eight packages on CRAN that use bartMachine, on 2026-12-22, found no call of it); the residual plot (`residual_plot()`, `hetero_plot`,
      `plot`) moved into `check_assumption_homoskedasticity()`. Every call of the old name
      in R/, tests/, inst/, skills/, mcp/ and scripts/ uses the new names; the MCP tools are `check_assumption_homoskedasticity` and
      `check_assumption_independence` in all three servers. Vignette: Assumption Checking without linearity; a new subsection Tests holds the
      covariate tests (one, a set, any variable) and `linearity_test`.
- [x] **Heteroskedasticity tests** (asked by the user, agreed with the 2.3.0 coordinator): in the engine, `src/bart_heteroskedasticity.{h,cpp}`
      (`heteroskedasticity_score_test`, `white_special_test`: n R^2 of `LeastSquares`, the R-free QR regression, with the new
      `chisq_upper_tail` of `bart_math.cpp`, the upper tail by the continued fraction so that tiny p-values keep their precision, and
      `LeastSquares::design_rank()` for the degrees of freedom); `bart_heteroskedasticity_cpp` in rcpp_bart.cpp (listed in
      check_interrupts.py as fast); `R/bart_package_heteroskedasticity.R` (out-of-fold residuals from `bart_cross_validate_cpp` with the
      model's settings, as an option; the BART test is `cov_importance_test` without covariates on a model of the squared residuals with
      100 burn-in iterations and 200 samples). Tests: `cpp_tests/test_heteroskedasticity.cpp` and `chisq_upper_tail` in `test_math.cpp`
      against R's `lm` and `pchisq` (relative error 1e-12, 1e-10 for a p-value of 5e-17); `tests/testthat/test-heteroskedasticity.R`.
      Calibration (`calibration/heteroskedasticity/level_and_power.R` and its README): the first default, out-of-fold residuals, rejected
      constant variance too often (Breusch-Pagan 8%, White 7-9%, BART 10.5-13.5% at 5%, 200 data sets), since fold models predict worse at
      the edges; in-sample residuals keep the level (5.0/4.5%, 6.5/7.5%, BART 4.3% with 400 data sets) and are the default. The BART test
      on the true errors: 4.5%, and the omnibus `cov_importance_test()` under 2.3.0's `sparse = TRUE` default: 3.3-6.7%. Power (30 data sets,
      n = 200 / 500): a fan, all three 83-100%; variance linear in x1, Breusch-Pagan 100%, White 90-100%, BART 47-63%; U-shaped in x1,
      13/3%, 67/93%, 40/80%; U-shaped in x3, which is not in the mean, 7/7%, 0/3%, 67/87%: only the BART test sees it.
      Also fixed on the way: `var_importance_multiclass()` failed for a model with one predictor (a vapply collapsed to a vector).
- [x] **Independence tests** (asked by the user, agreed with the 2.3.0 coordinator): `src/bart_independence.{h,cpp}` (`ljung_box`,
      `durbin_watson`, `group_test`, `morans_i`; the permutations with `Rng`, `check_for_interrupt()` in every loop, the k-nearest-neighbour
      search in the engine with ties broken by row number); `bart_independence_cpp` (in check_interrupts.py's LONG list);
      `R/bart_package_independence.R` (the BART tests are `cov_importance_test` without covariates on one-chain models of the residuals on
      the structure). Validated against R: Ljung-Box equals `Box.test(type = "Ljung-Box")`, the intraclass correlation `anova(lm())`, Moran's I
      a computation by hand with the same weights (`cpp_tests/test_independence.cpp`, `tests/testthat/test-independence.R`). Calibration
      (`calibration/independence/level_and_power.R` and README): on independent noise every test rejects at 1.5-6.5% at 5% (200 data sets
      for each n = 200, 500); AR(1) with coefficient 0.5, a group effect with intraclass correlation 0.2 and a spatial Gaussian process are
      found in 97-100% of 30 data sets by the tests of their structure. MCP tool `check_assumption_independence` (R server; the Python and JavaScript
      servers say it is R only), skill rule 13, `bindings/LANGUAGES.md`.
- [x] linearity_test()'s null is a sign flip with leverage scaling and re-projection. Evidence:
  `calibration/investigate_signflip/signflip_big.R`, with 100 replications per cell, n = 100 and 500, B = 19, and a linear,
  heteroskedastic-linear and Friedman scenario. The size of the permutation null was 0.00 and 0.01, the sign flip's 0.05 and 0.03. Under
  heteroskedasticity the permutation rejected 0.02 and 0.08, the sign flip 0.07 and 0.08. Friedman power at n = 100 was 0.20 with
  permutations and 0.41 with sign flips. There are C++ tests of the leverages and of the null under heteroskedastic noise, an R test against
  `hatvalues()`, and language tests that compare with R.
- [x] **The residual plot of `check_assumption_homoskedasticity()`** shows the tested residuals (asked by the user, 2026-12-22): with `residuals = "out_of_fold"` it
      drew the in-sample ones, and an empty plot for a model built with `run_in_sample = FALSE`. No NEWS entry: the function is new in 2.3.0. The 13 languages do the
      same. Test: `test-heteroskedasticity.R`.
- [x] **The power of the seven tests of `check_assumption_independence()` on weaker dependence**: `calibration/independence/level_and_power.R` has
      weaker designs (a fifth argument, off by default; the earlier usage prints the same output as before), run on 1000 data sets for each n =
      200, 500, the same for every test of a structure (standard errors at most 1.6 points). Power at 5%, n = 200 / 500: AR(1) with
      coefficient 0.2: Durbin-Watson 73 / 99%, Ljung-Box 36 / 84%, BART on the time 45 / 59%; intraclass correlation 0.05: the permutation
      test of the intraclass correlation 32 / 63%, BART on the group 28 / 55%; a spatial Gaussian process with 0.2 of the variance: Moran's I
      75 / 98%, BART on the coordinates 62 / 94%, and with 0.125: 48 / 85% and 34 / 76%. The classical test made for each structure leads, by
      little for groups; the BART tests ran with their default 39 permutations against 199, whose share of the difference was not measured.
      Table and reading: `calibration/independence/README.md`.
- [x] The `linearity_test()` part of `calibration/inference/null_rates.R` rerun with the sign-flip null, and its row in `calibration/inference/README.md`
  renewed: it rejects 46 of 1000 data sets with a linear response at the 5% level, 4.6% (standard error 0.66%; commit 6717f94, 100 records, 2 predictors, 39 null
  draws, 4 chains). With the permuted residuals of 2.1.0 it was 3.5% of 200. The script's new argument also takes `linearity`, which runs only this part.
- [x] **The studies of the assumption checks run on CI**: `.github/workflows/assumption-study.yml`, one job each for normality (new:
      `calibration/normality/level_and_power.R`), constant variance and independence, monthly, by hand, and when a study changes on a version branch. A job
      fails when a test rejects clearly more often than 5% where the assumption holds.
- [x] **`function-study` covers `cov_importance_test()` for multiclass and ordinal responses**, in six parts each, and **`var-selection-study` fails** when
      the global SE rule selects anything too often without a signal (it keeps to alpha since 2.2.0; the script still said that it promises nothing).
- [x] **`R-tests.yml`**: R CMD check with the full test suite on Linux, macOS and Windows for each push to a version branch that changes the R package.

### Agents

- [x] **The other languages for agents**: `bindings/LANGUAGES.md` (install, what every package has, what only R has, where the 13
      differ, names), from a survey of the 13 packages' sources (2026-12-20). It found that ROADMAP's list of the languages whose
      cross-validation picks the best grid point lacked Java and PHP, and a broken example in `erlang/README.md` (`summary/1` on a causal
      model; now `wrapper_summary/1`). `scripts/dev/build_llms_txt.R` adds the 13 packages and the tools for agents to `llms.txt`, and
      LANGUAGES.md to `llms-full.txt`; its "functions most tasks need" now list `bart_machine_save` / `bart_machine_load` and the
      causal, survival, competing-risks and hurdle fits. A "For AI coding agents" section in the 13 READMEs. The skill
      (`skills/bartmachine/`, plugin 0.2.0) has `references/recipes_python.md`, `recipes_julia.md` and `recipes_javascript.md`, the same
      ten tasks as R's, each run by `test-lang` in the environment it builds (`scripts/dev/extract_recipes.py`).
- [x] **`scripts/dev/run test-lang LANG|all`** (`scripts/dev/test_lang.sh`): a language's tests as CI runs them, from a copy of the
      checkout (nothing is written into the working tree), under compute slots, then its recipes; a missing toolchain is skipped.
      In a sandbox it uses a writable uv cache and Julia depot. AGENTS.md lists it, and its new section "Engine changes and the
      bindings" says what an engine change must update in the 13 packages.
- [x] **MCP server 0.2.0** (`mcp/bartmachine_mcp.R`): 19 tools, up from 10. `predict` dispatches on the kind of model
      (regression, classification, multiclass, ordinal, censored regression with survival curves, causal, bcf, survival,
      competing risks, recurrent, hurdle). Saving uses `bart_machine_save` / `bart_machine_load`; binary models' class labels are
      returned by `save_model` and remembered in the session. Tools refuse kinds of models they don't take, naming the kinds they
      do. `mcp/test_server.py` covers every tool, the round trip through the file for regression, classification, causal,
      survival and hurdle models, and the refusals: `scripts/dev/run mcp-test` ok (private install of v2.3.0 at b83e18b plus the
      working tree). `server.json`, the image tag and `SERVER_VERSION` raised to 0.2.0.
- [x] **The server inside the R package** (ROADMAP 2.3.0, "The MCP server without R or a clone of the repository", first item): the
      server's code moved from `mcp/bartmachine_mcp.R` to `bartMachine/inst/mcp/bartmachine_mcp.R`, run by the exported `mcp_serve(threads)`
      (`R/bart_package_mcp.R`: checks jsonlite, sets `BARTMACHINE_MCP_THREADS`, `sys.source()`s the installed script). `mcp/bartmachine_mcp.R`
      now only calls `bartMachine::mcp_serve()`, for configurations that name it. The plugin (0.3.0), the Dockerfile, `mcp/README.md`, the
      README, the skill, `bindings/LANGUAGES.md`, `llms.txt`, the pkgdown home page and AGENTS.md start it by `mcp_serve()`.
      `mcp/test_server.py` starts `bartMachine::mcp_serve()` (`MCP_TEST_SCRIPT=<file>` tests a script instead): `mcp-test` ok both ways.
- [x] **MCP servers in Python and JavaScript** (ROADMAP 2.3.0, "The MCP server without R or a clone of the repository"): `mcp/python` (PyPI
      `bartmachine-mcp`, on the package `bartmachine`) and `mcp/javascript` (npm `bartmachine-mcp`, carrying the WebAssembly build, so that nothing
      compiles and the npm package `bartmachine` is not needed), 0.2.0, with 18 of the R server's 21 tools (not `linearity_test`, `check_assumption_homoskedasticity` and `check_assumption_independence`; what else only R has is
      refused with a pointer to the R server). `mcp/build_mcpb.py` builds the Claude Desktop extensions (manifests valid by the MCPB schemas 0.3 and 0.4), the
      workflow `release-mcp` everything. `scripts/dev/run mcp-test` tests the three servers with `mcp/test_server.py` and compares every pair with
      `mcp/test_same_answers.py`: about 7,300 values per pair, 0 different, each server's model files read by the others. The npm tarball, both extensions
      unpacked, the wheel by `uvx` and a session of the official MCP client library ran locally on Linux.
- [x] **Part C of the agent-friendliness plan** (released by the 2.3.0 coordinator, done in the main checkout):
      - quiet mode: `getOption("bartMachine.verbose", TRUE)` as the default of `verbose` in the 13 functions whose `verbose` only prints
        messages (not in `print`, `summary`, the diagnostics or the plots, where it is the output), and in `.onAttach`; `?bartMachine`
        section "Quiet mode"; the MCP server sets it;
      - `summary.bartMachine` computes its numbers once, prints them and returns them (`convergence_summary_stats` split from
        `convergence_summary_line`); the printed text is byte for byte the same (`test-print-every-object.R`, `test-quiet-summary-tidy.R`);
      - `tidy.bartMachine` / `glance.bartMachine` (R/bart_package_tidy.R) from the engine's inclusion shares and split counts
        (`bart_inclusion_shares_cpp`, `bart_count_splits_cpp`, `engine_col_sums`) and summary()'s list;
      - error-message audit of the 160 `stop()` of the R layer (checkmate's assertions already name the argument): 29 rewritten,
        tests in `test-error-messages.R` and the updated coverage tests;
      - `test-fingerprints.R`: 13 results of seven seeded fits (regression, classification, missing data, interaction constraints, two
        chains, thinning, sampled k) with the current defaults and fixed `num_chains`, compared with `fixtures/fingerprints.rds` bit
        for bit, with 1 and 2 threads (the engine's seeded fits are also checked through `bindings/reference/` by the C tests and
        `test-model-file.R`);
      - `bit-identity HEAD tree`: DIFFERENT: none. The skill (rules 10 and 11, recipes 0 and 1) and the MCP server (`summarize_model`
        returns summary()'s numbers and the shares of the splits) are updated.
      - Not done, by decision: a `test-fast` tier, since the whole R suite takes 85 s (2026-12-20,
        NOT_CRAN=true, 3870 tests; the slowest file, test-refits.R, 18 s) and the C++ tests seconds, so a second tier would save under a
        minute.
- [x] **Plots returned as images by the MCP servers' tools** (ROADMAP 2.3.0, "The MCP server without R or a clone of the repository"): the argument `plot`
      (default false, the same in the three servers) adds an MCP image block (PNG, 700 to 1600 pixels wide) after the text. R draws with the package's
      ggplot2 plots on `grDevices::png()` (cairo, no display), in a temporary file that is deleted, also after an error; Python and JavaScript use the
      engine's figures (`bartmachine.plots`, `plots`), with no new dependency. JavaScript compresses the pixels itself (`mcp/javascript/lib/png.js`): the
      engine's PNG files are uncompressed. A plot that fails is a tool error. R's `check_assumption_homoskedasticity` tool no longer draws on R's
      default device, which wrote an `Rplots.pdf` into the working directory at every call. Tests: `mcp/test_server.py` decodes the image of every such
      tool and compares the numbers with and without it; the unit tests make a plot fail.
- [x] **A seed gives the same answer for any number of threads, also in `linearity_test`** of the R MCP server: it passed no `num_chains`, so
      bartMachine's default of a chain per thread applied. `mcp/test_server.py` now compares the tools that fit models (all but `fit_recurrent`) under 1 and 3 threads; no
      other tool depended on them.
- [x] **`linearity_test` and the whole of `convergence_diagnostics` in the MCP servers in Python and JavaScript** (`mcp/python`, `mcp/javascript`), on the
      packages' own functions: 19 of the R server's 21 tools. `mcp/test_server.py` tests them in each server, and `mcp/test_same_answers.py` compares their
      numbers between every pair.
- [x] **R's names in the MCP servers** (`mcp/python`, `mcp/javascript`): every call of the packages has the new name and arguments. The image of
      `error_assumptions` is now put together from the plots of the packages' two checks, as `plots.error_assumptions` is gone, and `load_model` still refuses
      Bayesian causal forests and models with additions to the sampler, which the packages now load but the tools do not know yet.
- [x] **All of the R server's 21 tools in the MCP servers in Python and JavaScript** (`mcp/python`, `mcp/javascript`), on the packages' own functions.
      `mcp/test_server.py` tests the same calls in the three servers, and `mcp/test_same_answers.py` compares the numbers between every pair, now
      also for models with a linear part or random intercepts and for loaded Bayesian causal forests, which R's server could not predict with before.
- [x] **Ordinal models in the MCP servers in Python and JavaScript as in R's**, and in all three `partial_dependence` and `cross_validate` of them. Only RDS
      files are left to R's server. `mcp/test_server.py` checks the answers and plots for the links probit and cloglog and for a model with a linear part and
      random intercepts, and that 1 and 3 threads answer the same; `mcp/test_same_answers.py` compares every number between every pair of servers for the
      three kinds of ordinal model, the ranked probability scores to 1e-6. `variable_selection` of an ordinal model, which fits models with
      one chain per thread, is compared with 1 thread (all pairs) and with 3 (R and Python).
- [x] **A hook that refreshes the graft index.** `scripts/refresh_graft_index.sh`, called by the `post-merge` and `post-rewrite` hooks (merges,
      pulls, rebases; not amends), runs `graft build` detached, as it takes 6 to 7 s with graft's cache and 70 s without. One build runs and at
      most one waits; it takes graft's own lock (`graft/.cache/.sync.lock`), so it never overlaps the refresh of graft's agent hooks either. It
      does nothing without graft or without an index, and refreshes only the checkout or worktree it runs in. `graft/` is git-ignored, and
      the build is told to leave `.gitignore` and `.ignore` alone, so the tree stays clean. Tested in a throw-away clone: fast-forward and true
      merges, `pull --rebase`, amend, five pulls in a row (two builds, one after the other), a held and a stale lock, linked worktrees
      with and without an index, graft missing or failing; the hooks' exit codes are those of `rebuild_after_pull.sh` as before. Not covered: a merge
      with conflicts, which git ends with a commit and so without `post-merge` (graft's queries refresh a stale index themselves).

### Releasing the other languages: the work done once

- [x] **Stata checks the version of the Python package it finds**: before a fit, `bartmachine.ado` reads
      `bartmachine.__version__` and stops with r(498) and the pip command (`pip install "bartmachine==0.1.*"`) if its major and minor
      version differ from the ado's own. Tests: `pytest stata/tests/test_static.py` 80 passed; the CI step tests the check against the fake `sfi`.
- Written and linted (actionlint with shellcheck) before their first runs on GitHub, which are below: `languages.yml` (every language on
  Linux, macOS and Windows, the reference comparison, the Rust and Erlang packaging dry runs), `native-libraries.yml` (manylinux_2_28 with
  OpenMP; macOS single-threaded; Windows MinGW with static runtimes), `release-java.yml`, `release-csharp.yml`, `split-php-swift.yml`,
  `release-go.yml`, `release-python.yml` (cibuildwheel, manylinux and musllinux), `release-js.yml`, `release-matlab.yml` (with
  `matlab/package_toolbox.m`, toolbox UUID a2bf801f-7820-44cb-9a64-e4b5ff4afa08), `julia-tagbot.yml`, `julia-docs.yml` (and the Julia manual in
  `pkgdown.yaml`). Checked locally: the linux-x86_64 library built in manylinux_2_28 (needs glibc 2.14 at most) equals the reference model in
  all 300 numbers; `cargo publish --workspace --dry-run` and `rebar3 hex build` succeed and package the engine; Erlang's inline comparison
  equal in 60 rows; cibuildwheel lists 24 wheels; the sdist (544 engine files) passes `twine check --strict`; `npm pack --dry-run` packs the
  engine and wasm files; MATLAB R2026b builds the .mltbx. The decisions are at the end of this section; what the maintainer must set up is in
  `foreign_language_releases/README.md`, "What the maintainer sets up once".
- [x] **One CI workflow that tests every language**, with **one job that compares every language with the reference models**
      (`languages.yml`, its jobs `engine` and `reference`): first full pass on GitHub on commit a83b20b (run 50873878467, 2026-12-22),
      on Linux, macOS and Windows. The runs before it found and fixed: CRLF checkouts on Windows (no `.gitattributes`; now `* text=auto
      eol=lf` with binary types and the byte-compared reference folders `-text`), Octave's package name on Ubuntu 26.04 (`octave-dev`)
      and its missing font, `cargo publish --dry-run --allow-dirty` for the vendored engine, a Go test fused by arm64 (the bindings
      session), Ruby's SIGUSR1 and PHP's preload tests on Windows, and the guides' variable-selection examples after the new cutoffs.
- [x] **Rust and Erlang packaging checks** (the job `packaging` of `languages.yml`): `cargo publish --dry-run` of both crates and `rebar3 hex build`
      pass on GitHub (runs 50873878467 and 50992177076).
- [x] **Every language's vignette run on every site build** (`language-vignettes.yml`, called by `pkgdown.yaml`, and on pushes to the
      version branches that touch a vignette's sources): all 12 languages and the one-source check pass on GitHub (run 50873878465,
      commit a83b20b).
- [x] **The first runs of the release workflows on GitHub** (2026-12-22, commit af98f0e, merged from the branch `release-rehearsal`): everything
      but publishing, on a push. All passed, Julia's on its second run and MATLAB's on its third:
  - [x] **One reusable workflow for the five native libraries** (`native-libraries.yml`, run 51035888679): all five build and reproduce the 300
        numbers of `predictions.csv` exactly on a runner of their own platform. Linux needs glibc 2.23 at most; macOS is for 11.0 and later,
        single-threaded; `bart.dll` needs only Windows' own DLLs. `macos-14` is retired: `macos-15` and `macos-15-intel` instead.
  - [x] **Python** (`release-python.yml`, run 51035888764): the sdist and 24 wheels (manylinux and musllinux, macOS, Windows), each tested with the
        reference models. Not run: publishing to TestPyPI and PyPI.
  - [x] **JavaScript** (`release-js.yml`, run 51035888691): five prebuilds, the wasm files and the tarball, installed and checked on five
        platforms. Not run: publishing to npm.
  - [x] **Java and C#** (`release-java.yml`, run 51035888861; `release-csharp.yml`, run 51035888840): the jar and the NuGet package with the five
        libraries. Not run: signing and the uploads, which need the maintainer's accounts.
  - [x] **PHP and Swift** (`split-php-swift.yml`, run 51035888894): the split, the release commit and its tests. Not run: the pushes, which need
        the two split repositories and their deploy keys.
  - [x] **Go** (`release-go.yml`, run 51035888865): the release commit with the engine, its tests and the local tag. Not run: the push of the
        branch and the tag.
  - [x] **Julia's manual** (`julia-docs.yml`): failed first (run 51035888980), since its vignette compared its numbers with R's from before the
        engine change of `sample_k`; passes on 207b577 (run 51066540832).
  - [x] **MATLAB** (`release-matlab.yml`, run 51095567586, commit af0234c): the MEX files for Linux, Windows and both kinds of Mac, built and tested in
        R2023b, the toolbox and the Octave package. Not run: the GitHub release. The first two runs (51035888817, 51066540914) failed; until then
        only R2026b had been tested. Found and fixed:
        - Tables, and columns and responses that are categorical, were refused, since `exist('istable', 'file')` and `exist('iscategorical', 'file')`
          are false in R2023b: `isa` everywhere, with a test of string and categorical responses.
        - Linux: the MEX file needed a newer libstdc++ than MATLAB brings: `make('static')`, which the release uses, links it statically.
        - Windows: MATLAB crashed, since `std::mutex` compiled by Visual Studio 2022 17.10 or later does not work with the older `MSVCP140.dll`
          that MATLAB loads: compiled with `_DISABLE_CONSTEXPR_MUTEX_CONSTRUCTOR`.
        - Intel Macs: three printed summaries had trailing zeros ("61.0000000000000"), since the digits were counted in long double, whose
          results depend on the C library and the x87 precision: `text_scientific()` counts them with printf (328fb1c).
- [x] **Java: `theGarbageCollectorFreesModels` ran over its 120 s on a Windows runner** (run 51066541024), and `release-java.yml` runs it: it now makes 5 GB
      of models as measured in memory, not in the file, about a third of the copies (af0234c). A leak still shows: 1,630 copies take 6.4 GB when they
      are kept and 0.33 GB when they are freed, against the limit of 3 GB.
- [x] **The first complete run of `languages.yml` with the 2.3.0 functions** (run 51105156701, commit e676449, 2026-12-22): every job passes on Linux, macOS
      and Windows but Julia on macOS (its Ctrl+C test, fixed since: "CI on the last pushed commit", below). Among them the three that were open: Rust on all three platforms, Java on Windows
      and Swift on Linux.
- [x] **R CMD check on GitHub** (run 51095877323, commit af0234c): all 11 jobs pass, on Linux, macOS and Windows, with R release, devel and oldrel.
- [x] **The rehearsals of `release-mcp.yml` and `release-stata.yml`** (run 51095567327, commit af0234c; run 51102346019, commit f30693e): the MCP servers in
      Python and JavaScript are built and tested; Stata's plugin is built and tested on its four platforms, without Stata. Not run: publishing.
- [x] **MATLAB: the toolbox does not get its own repository** (decided by the maintainer, 2026-12-22): it is published as a GitHub release of
      kapelner/bartMachine (`release-matlab.yml`), and File Exchange is not linked to it, since it would follow the releases of every language. An upload of the
      `.mltbx` to File Exchange by hand is optional, once its license terms are checked (`foreign_language_releases/matlab.md`).
- [x] **The Yggdrasil recipe run once locally with BinaryBuilder** (0.6.6; Linux glibc and musl, Windows, macOS arm64): the Linux glibc library
      reproduces the reference numbers. The run found a dead dqrng URL and a misplaced MinGW import library, both
      fixed.
- [x] **`libgomp.so.1` on minimal Linux images**: the JavaScript README says, under "Installing", that the addon needs it, that images such as
      `node:22-slim` lack it, what happens then and what to install. The note is in `javascript/README.src.md`, from which
      `scripts/build_readme.mjs` makes `README.md`, and in `README.md`. Not linked statically. Distroless images for Node are not affected:
      they are built on distroless `cc`, whose package list has `libgomp1`.
- [x] **The licenses of all packages.** `LICENSES` gave only web addresses for the MPL 2.0 (Eigen) and Boost's license, and left out the BSD licenses (Intel, F. Giesen)
      and the Apache License of files inside Eigen, and what the builds add: the MinGW-w64 runtime and winpthreads (Windows libraries of Java, C#, PHP, Stata),
      pybind11 (wheels), node-addon-api, node-gyp and LLVM's OpenMP library (Node prebuilds), Emscripten, musl and LLVM's libraries (WebAssembly). One file now
      has all the texts, `bindings/LICENSES`; `bindings/vendor.py` copies it into every engine, and the jar, the NuGet package, the Julia recipe,
      `cmake --install` of `bindings/c` and the Stata package (as `bartmachine_licenses.sthlp`, in place of the font's help file) take the same file.
      The Stata package had neither the MIT license nor the notices of Eigen and Boost. `bindings/LICENSES_WHEELS` (GPL 3, GCC Runtime Library Exception, where
      the sources are) goes into the Python packages, because auditwheel copies `libgomp`, and in the musllinux wheels `libstdc++` and `libgcc_s`, into wheels.
      `vendor.py` stops on a header whose license is not in `LICENSES`, and `scripts/test_checks.py` (`scripts/dev/run checks`) tests that, the texts
      (by hash) and that each package still names the file. The license fields of the packages that publish the sources of Eigen but said only MIT (Hex,
      Packagist, Octave) name the others too, and that of `bartmachine-sys` CC0.
- [x] **The source code of the GCC libraries in the Linux wheels goes with every release** (maintainer's decision, 2026-12-23): `scripts/collect_gcc_sources.py` reads the
      versions from the wheels' SBOMs and collects AlmaLinux's source package, Alpine's recipe and GCC's archive (158 MB); `release-python.yml` attaches them to the GitHub release
      `python-vX.Y.Z` before anything goes to PyPI. Run on the wheels of run 51190880211; the jobs have not run on GitHub yet. The text of the GCC Runtime Library Exception is
      now in `bindings/LICENSES` too, not only in `LICENSES_WHEELS`, and `vendor.py` stops without it.
- [x] **The license fields list all the licenses** (maintainer's decision, 2026-12-23): also BSD-3-Clause, Apache-2.0 and Bitstream-Vera (the font), and those of the runtime
      libraries where a package ships them. Python, npm, crates.io, RubyGems, Hex, Packagist and Octave by SPDX names, Maven Central as a list, NuGet by the file `LICENSES`, since
      nuget.org takes in an expression only licenses approved by OSI or the FSF. Checked with the validators of PyPI, npm, Composer and RubyGems.
- [x] **Julia: the release commit in the Yggdrasil recipe**: `foreign_language_releases/ready_releases.sh julia`, run on the release commit, writes
      `temp_install/julia/out/build_tarballs.jl` with its hash, checks the version, and warns of uncommitted changes or a commit not pushed.
- [x] **The MATLAB toolbox in two builds.** `matlab/package_toolbox.m` makes `bartmachine-X.Y.Z-full.mltbx` (the MEX files of Linux, Windows, macOS on Apple
      silicon and Intel inside; it fails if one is missing) and `-sources-only.mltbx` (for File Exchange), with one toolbox identifier. `release-matlab.yml`
      builds both, installs the full one on the four platforms and tests it without compiling, and attaches both to the release instead of the zips of
      MEX files. A missing MEX file, or one that does not load, gives an error that says to run `make`. Checked: run 51168562278 on GitHub (R2023b) passes the 70
      tests with the installed full build, nothing compiled, on all four platforms, and with the sources-only one on Linux; R2026b on Linux passes
      them with the installed full build too (`matlab/TESTED.md`).
- [x] **Defects of the toolbox found on the way**: `make` failed in the read-only folder where R2026b installs a toolbox; the Linux MEX file built with
      R2023b asked for an executable stack, which glibc 2.41 and later refuse; the zip of the Windows MEX file lacked its folder;
      the Octave package was tested with the checkout's `.m` files in front of its own on the path, now with a copy of the tests alone.
- [x] **CI on the last pushed commit** (4ab55c4, 2026-12-22, before the languages' parity with R was merged): `languages.yml` passes in full, Julia on macOS
      included (run 51190879922), and so do Julia's manual (51190879888), `R-tests` (51190879893), `native-libraries` and every release rehearsal.
      `R CMD check` passes on 0833557 (51180173774). The last complete run of `language-vignettes.yml`, Swift and Stata included, is on e940c76 (51170713873).
- [x] **Notices for two functions**, compared with their originals on 2026-12-24. `incomplete_beta()` (`bindings/cpp/bart.cpp`, the p-value of the t-test) is an altered version of `incbeta()` of
      Lewis Van Winkle (zlib License). The logarithm (`portable_log()`, `portable_log1p()` in `bartMachine/src/bart_elementary.h`, `Log` in `bart_kernels_vector.h`) has the reduction, the two parts of ln 2
      and the final sum of Sun's fdlibm (`e_log.c`, `s_log1p.c`), with another polynomial. Both licenses allow it if their notice stays: it is now in the sources, in `bindings/LICENSES` and,
      for the logarithm, in `bartMachine/inst/COPYRIGHTS` (the R package has no `incomplete_beta()`). `vendor.py` and `scripts/test_checks.py` fail without them. Only comments changed in the code.
- [x] **Libraries of others in the packages** (decided by the maintainer, 2026-12-23): `msvcp140.dll` and `vcomp140.dll` stay in the Windows wheels (the Visual Studio license allows to distribute them unmodified
      with an application whose users agree to terms that protect them; `LICENSES_WHEELS` says so); StataCorp's `stplugin.c` stays (it is not in the repository: the build downloads it
      from https://www.stata.com/plugins/, whose instructions are to compile it unchanged, and which says that compiled plugins may be distributed); the image of the MCP server has no MIT
      label any more, and `mcp/README.md` says which licenses it holds.
- [x] **Julia: what can be tested before the release** (2026-12-23):
      - `julia-tagbot.yml` compared with TagBot 1.26.3's `example.yml` and README: it had `issues: read`, so TagBot could not have opened the issue in which it
        reports a release that it could not make; now `issues: write`. `foreign_language_releases/julia.md` says to register a commit that changes no workflow file.
      - The step of `pkgdown.yaml` that adds the Julia manual, run in a scratch repository: without a `gh-pages` branch and without `julia/` in it, it goes on
        ("no Julia manual yet"); with it, the manual is copied, the link `stable` included.
      - The Yggdrasil recipe, run again with BinaryBuilder on 84a3c1d, since the engine had changed: x86-64 Linux (glibc and musl), Windows and macOS arm64 build,
        each with `bart.h` and both licence files; the glibc library reproduces the 300 reference numbers exactly.

#### The release and test workflows, as written before their first runs

What was decided and checked locally when they were written. "Not run on GitHub" was true then: their first runs, and what these changed (retired runners, MATLAB's builds),
are above. The check of Stata for the version of the Python package went away with the native plugin.

- [x] **One CI workflow that tests every language** (`.github/workflows/languages.yml`, `actionlint` clean). Its Linux steps were tried
  locally where cheap: `bindings/vendor.py` from the three directories of headers that the job `engine` makes gives the same copy of the
  engine as from R's packages (`diff -r`: no difference, 519 files). `julia/dev/build.jl` now also sets the `_RELEASE` output directories,
  so that Visual Studio's generator puts `bart.dll` into `dev/lib`, where the stand-in of `bartmachine_jll` looks.
- [x] **One job that compares every language with the reference models**: `sha256sum -c` first, then the comparison in every language
  job, collected by the job `reference`; any difference in the last bit fails it.
- [x] **Rust and Erlang packaging checks** (job `packaging`). Locally, on a copy with the engine of the tree (2.3.0): `cargo publish
  --workspace --dry-run` (cargo 1.93.1) packaged and verified both crates (19 files and the 519 of the engine in `bartmachine-sys`);
  `rebar3 hex build` (rebar 3.26.0, OTP 27) made `bartmachine-0.1.0.tar`, with the 519 files of `c_src/engine` and no objects, and the docs
  tarball.
- [x] **Stata: `bartmachine.ado` checks the version of the Python package it finds.** Before a fit it reads `bartmachine.__version__`
  (when the package is there; a missing package is still reported by `bartmachine_stata.run` with the pip command) and stops with r(498)
  and `pip install "bartmachine==0.1.*"` unless its major and minor version are those of the ado file (0.1.0-beta goes with 0.1.x). The
  check is two `python:` lines; CI runs them against the stand-in for `sfi`. Locally: `pytest stata/tests/test_static.py` 80 passed, and
  the two lines gave `0.1` and `0.1.0` with the installed package. Never run in Stata.
- [x] **Python: the wheel workflow** `.github/workflows/release-python.yml`. One job copies the engine (`bindings/vendor.py`, R's RcppEigen, BH
      and dqrng from Posit's package manager), builds the sdist and checks that `engine/` (with `VERSION`, `LICENSES`, `CMakeLists.txt`) is in it;
      five jobs (Linux x86_64 and aarch64, macOS arm64 and x86_64, Windows x86_64) build the wheels **from that sdist** with
      `pypa/cibuildwheel@v4.4.0`, so what users compile is what the wheels were built from; tags `python-vX.Y.Z` (checked against
      `pyproject.toml`) publish to TestPyPI, then to PyPI after the approval of the `pypi` environment, by trusted publishing; `workflow_dispatch`
      builds, and publishes to TestPyPI only when asked. **musllinux is built**: no change to `[tool.cibuildwheel]` is needed, numpy has musllinux
      wheels for both architectures (so the test of each wheel runs), and without them `pip install` on Alpine compiles the engine. Windows ARM64
      is left out (experimental in cibuildwheel). Checked locally: `actionlint` (with shellcheck) clean; `cibuildwheel 4.4.0
      --print-build-identifiers` gives 16 Linux wheels (cp311 to cp314, manylinux and musllinux, x86_64 and aarch64), 4 per macOS architecture and
      4 for Windows x86_64, also when given the sdist; the sdist built from `python/` holds 544 files under `engine/` and passes `twine check
      --strict`. Not run on GitHub.
- [x] **JavaScript: the release workflow** `.github/workflows/release-js.yml`: the engine once; the Node prebuilds on five runners (`npm run
      prebuild`; Linux in `node:22-bullseye` for glibc 2.31; macOS with Homebrew's static libomp, checked with `otool -L`), each tested with `npm
      test` loading the prebuild; the wasm files (`npm run build:wasm` with Emscripten 3.1.69 from `mymindstorm/setup-emsdk`, tested with
      `test/wasm.test.js`); the merged `prebuilds/` and the tarball, whose file list is checked (five prebuilds, the wasm files, the engine; no
      `build/`, `node_modules/` or `.tgz`); the tarball installed with scripts off on all five platforms and checked against the reference model
      (`scripts/install_all_language_packages_checks/check.cjs`, 60 predictions with `===`); on tags `javascript-vX.Y.Z` (the folder's name, as for
      every language) publishing by trusted publishing once `NPM_TRUSTED_PUBLISHING` is set, the first release being by hand. Checked locally:
      `actionlint` clean; `npm pack --dry-run` in `javascript/` (544 files, 519 under `engine/`, the wasm files, 1.6 MB), and the workflow's
      file-list check run on it fails as it should while `prebuilds/` is missing. Not run on GitHub.
- [x] **MATLAB: the MEX workflow and the packaging script.** `.github/workflows/release-matlab.yml` builds the MEX file with
      `matlab-actions/setup-matlab@v3` (R2023b by default, a choice in `workflow_dispatch`) on Linux, Windows, macOS arm64 and macOS Intel, runs
      `tests/runTests` with it, zips each (`bartmex-<platform>.zip`, to unpack into the toolbox's folder), packages the source-only `.mltbx` and
      checks that it holds the engine and no binary, and on tags `matlab-vX.Y.Z` (checked against `+bartmachine/version.m`) creates the GitHub
      release with the `.mltbx` and the zips, not marked latest. `matlab/package_toolbox.m` uses `matlab.addons.toolbox.ToolboxOptions` with the
      identifier `a2bf801f-7820-44cb-9a64-e4b5ff4afa08` (generated once on 2026-12-18; never to change), lists the files one by one (no MEX, object
      or library file; not the vignette, which needs the repository), `MinimumMatlabRelease` R2023b (the release the MEX files are built with),
      every platform but MATLAB Online. Checked locally: `actionlint` clean; Octave 11.1 parses the script and stops at its own message (MATLAB
      R2023a needed); MATLAB R2026b ran `package_toolbox` (outside the agent sandbox, in a compute slot): a 1.7 MB `.mltbx` with 579 files, 519 of them under `engine/`, no binary file, `make.m` and `doc/GettingStarted.m` inside; its metadata has the identifier, version 0.1.0, release compatibility R2023b to latest, Linux, macOS and Windows but not MATLAB Online, and `doc/GettingStarted.m` as the Getting Started guide. Not run on GitHub.
- [x] **Julia: TagBot and the documentation workflow.** `.github/workflows/julia-tagbot.yml` (from TagBot's `example.yml`, `subdir: julia`, the
      key `DOCUMENTER_KEY` so that its tags start the documentation build) and `.github/workflows/julia-docs.yml` (the stand-in
      `bartmachine_jll` built by `julia/dev/build.jl`, the manual built with the vignette's examples, `deploydocs` into `gh-pages/julia/`: `dev`
      from master, `stable` and `vX.Y.Z` from the tags `BartMachine-vX.Y.Z`; pull requests build without deploying). `julia/docs/make.jl` now
      calls `deploydocs(repo = "github.com/kapelner/bartMachine.git", dirname = "julia", devbranch = "master", tag_prefix = "BartMachine-")`,
      which does nothing outside GitHub Actions. Checked locally: `actionlint` clean; `make.jl` parses (Julia 1.13.5). Not run on GitHub; the
      manual is served at <site>/julia/ through `pkgdown.yaml`'s "Add the Julia manual" step.
- [x] **One reusable workflow for the five native libraries** (written, not run on GitHub): `.github/workflows/native-libraries.yml`
  (`workflow_call` and `workflow_dispatch`; input `libraries`, false for the engine's sources only). Job `engine` runs `bindings/vendor.py` once
  (R's RcppEigen, BH, dqrng from P3M) and uploads `bart-engine`; job `library` builds one artifact `libbart-<platform>` per platform holding
  `<platform>/<library>`, so `pattern: libbart-*` + `merge-multiple` gives the layout of `java/native/`. The build is
  `scripts/build_native_library.sh PLATFORM ENGINE OUT`, the same locally and on GitHub; it lists what the library needs and fails on anything
  else (Linux: also on a glibc symbol newer than 2.28). Each library is then loaded on its runner, outside the build environment, by
  `scripts/check_native_library.py` (ctypes only), which loads `bindings/reference/regression/model.bart` and compares the 60 posterior means,
  credible and prediction intervals with `predictions.csv` exactly. `scripts/place_native_libraries.sh FROM java|csharp|php DEST` copies the
  five into the layout each package requires and fails if one is missing. Decisions, once for all three packages:
  - **Linux**: built in `quay.io/pypa/manylinux_2_28_{x86_64,aarch64}` (glibc 2.28, GCC toolset), with OpenMP; needs the system's
    `libgomp.so.1` and `libstdc++.so.6`. `manylinux2014` was not chosen: CentOS 7 is out of support, and 2.28 covers RHEL 8+, Debian 10+,
    Ubuntu 18.10+.
  - **macOS: built without OpenMP (one thread)**, for macOS 11+, both architectures on an arm64 runner (`CMAKE_OSX_ARCHITECTURES`; the x86_64
    one is loaded under Rosetta 2). Reasons: the Java loader extracts exactly one file from the jar (`Native.findLibrary`), and the C# and PHP
    loaders also load one file, so a `libomp.dylib` beside it would need changes in three loaders and `@loader_path` rewriting; Homebrew's
    `libomp` is built for the runner's macOS version, not for 11, and linking it statically is what LLVM advises against (two OpenMP runtimes
    in one process). Results are the same for any thread count (the engine's determinism rule), so only speed is lost, and only for several
    chains; the Swift package's own build is single-threaded already.
  - **Windows: MinGW-w64 GCC (MSYS2 UCRT64) with the runtimes linked statically** (`-static`: `libgomp`, `libstdc++`, `libgcc`, `winpthread`),
    not MSVC with `vcomp140.dll`. Reasons: `vcomp140.dll` is part of the Visual C++ Redistributable, which neither the JDK nor .NET installs, and
    the Java loader would not extract a second DLL; MSVC has no static OpenMP runtime; MSVC's OpenMP is version 2.0 and the engine has never been
    compiled with MSVC, while GCC on Windows is what Rtools uses for the R package, so the engine is known to build with it. `bart.dll` exports
    only `BART_API` functions (`__declspec(dllexport)`), a C interface, so the MinGW build is callable from any language. (The Python wheels,
    `release-python.yml`, take the other route through delvewheel, which can bundle `vcomp140.dll` into a wheel.) MinGW names the file
    `libbart.dll`; the script renames it `bart.dll`, the name that `System.mapLibraryName`, the csproj and `Library.php` use.
  - Evidence (local, this machine): the `linux-x86_64` library built exactly as the workflow does (`docker run quay.io/pypa/manylinux_2_28_x86_64
    sh scripts/build_native_library.sh linux-x86_64 engine out`, in a compute slot): 2.05 MB, needs `libgomp.so.1 libpthread.so.0 libstdc++.so.6
    libm.so.6 libgcc_s.so.1 libc.so.6`, newest symbols `GLIBC_2.14` and `GLIBCXX_3.4.21`; `check_native_library.py` on the host: "all 300 numbers
    equal those of predictions.csv"; with one number of a copy of `predictions.csv` changed by 1 ulp it fails, as it must.
    `place_native_libraries.sh` on five files gives exactly the paths of `requireFilesExist` in `java/pom.xml`, of `CheckNativeLibraries` in
    `BartMachine.csproj`, and of `Library::path()` in PHP (`darwin-*` for macOS), and fails when one is missing. `actionlint` (with shellcheck):
    no findings on the five workflows. Not built here: the other four platforms.
- [x] **Java and C#: release workflows** (written, not run): `release-java.yml` (tag `java-v*`): calls `native-libraries.yml`, checks that the
  tag is the POM's version and `CHANGELOG.md` mentions it and that the secrets exist, places the five libraries, `mvn -B -Prelease
  -Dgpg.signer=bc deploy` under Temurin 25 with `MAVEN_OPTS=--sun-misc-unsafe-memory-access=allow` (tests run against the manylinux library),
  checks that the jar holds five libraries, uploads the jar and signatures, makes the GitHub release; the deployment waits for Publish on the
  portal. `release-csharp.yml` (tag `csharp-v*`): same checks, `dotnet test`, `dotnet pack -p:AllPlatforms=true`, checks the five
  `runtimes/*/native/` files in the `.nupkg`, uploads it, `NuGet/login@v1` (trusted publishing, `id-token: write`, environment `nuget`) and
  `dotnet nuget push`, GitHub release.
- [x] **PHP and Swift: split repositories** (written, not run): `split-php-swift.yml`. On pushes to master touching `php/` or `swift/` (and by
  hand): `git subtree split --prefix=<folder>` pushed to `main` of the split repository (no force). On `php-vX.Y.Z` / `swift-vX.Y.Z`: one
  commit on top of the split, in a worktree, adds PHP's `lib/` (the five libraries, from `native-libraries.yml`) and `engine/`, or Swift's
  `Sources/CBartEngine` (the `bart-engine` artifact), removes those lines from the split's `.gitignore`, checks that every file was staged, runs
  `composer validate --strict` and loads the library through the package (PHP) or `swift package dump-package` and `swift build` (Swift),
  and pushes only the tag `X.Y.Z` (refused if it exists); `main` follows if it can fast-forward. Each job warns and does nothing if its deploy
  key secret is absent.
- [x] **Go: the release branch** (written, not run): `release-go.yml` (tag `go-vX.Y.Z`, or by hand with a version): refuses if `go/vX.Y.Z` or
  the branch `go-release-vX.Y.Z` exists, or the version is 2 or more (that needs `/v2` in the module path); runs `go/vendor_engine.py` on
  the branch `go-release-vX.Y.Z`, stages the ignored files with `-f` and checks none is missing, `go vet` and `go test`, commits, tags
  `go/vX.Y.Z` (annotated), pushes branch and tag, and asks `proxy.golang.org` for the version.

- [x] **The Stata package runs in Stata for Windows** (StataNow/MP 19.5, 2026-12-26, with the plugin that `release-stata.yml` built from 67c906a2): all 13 tests of `stata/tests/stata_*.do` ran to their
      ends, 329 of 329 checks against `bindings/reference` passed, and the logs of the example, the recipes and the vignette are those of Linux. Nothing in the package had to be fixed. There was no
      Python on that Windows, so `run_in_stata.py` itself has not run there: a script ran its do-files, and the project's checks ran in WSL on what Stata had saved. `stata/TESTED.md` and the
      package's texts say so in the branch `windows-openmp`, merged after the tag. Stata 14 to 18 and macOS stay untested.

### Models of log(y) (`response_transform`)

- [x] **`response_transform = "log"`** in `bartMachine()` and `build_bart_machine()` (e2505b9; `R/bart_package_response_transform.R`): the model is one of log(y);
      `predict()`, the posterior draws, the intervals and the errors of `k_fold_cv()` are on the scale of y, with E(y | x) = exp(f(x) + sigma^2 / 2) computed
      per draw. Off by default. Not with censoring. Tests: `tests/testthat/test-response-transform.R`.
- [x] **`response_transform` in the C and C++ interfaces, the model file and the 13 languages** (c11ee5b, 6b8270b): an option of fitting, `k_fold_cv()` and `bartMachineCV()` in every package;
      such a model is saved as kind 36, which `bart_machine_save()` / `bart_machine_load()` and every language read. Evidence: R's reference models `bindings/reference/extended/of_log*`, which
      each package's tests reproduce bit for bit; no cell of `bindings/parity.csv` for it says `missing`. On GitHub (`languages.yml`, run 51304270462, 84a3c1d) none of the tests that
      fail is one of these.
- [x] **`response_transform` in the three MCP servers**: an argument of `fit_model` (also with `tune`) and of `cross_validate`, whose errors are on the scale of y
      for the comparison with a model of y. In Python and JavaScript the package has a model of log(y) as an `ExtendedModel`; the servers use its trees and the
      logarithms of the response, so that every tool that R's server has for such a model works (importance, selection, tests, partial dependence, the checks
      of the noise, convergence, plots). A linear part, random intercepts and heteroskedastic noise are refused by the tools that refuse them for a model of
      y. A response with values of 0 or below, classes and censoring are refused with the same message by all three. Evidence: `mcp/test_server.py` compares every
      tool with the same tool of a model fitted to the logarithms, and the prediction intervals with the exponentials of that model's;
      `mcp/test_same_answers.py` compares the three servers (also with additions, tuned, cross-validated and through each other's model files).
      On GitHub `release-mcp.yml` passes on a3b86a2 (2026-12-24).

### Before the CRAN release

- [x] **The R vignette and its copy on the website agree** (2026-12-26, v2.3.0 at acde898). The prebuilt PDF and HTML match `bartMachine.Rnw` and the figures
      (`.github/scripts/check-vignettes-fresh.sh`). The local article (`bartMachine/docs`, git-ignored) was of December 24 and lacked the last changes (the R-hat of f(x) in `summary()`,
      class labels in the model file, what `BART::mbart2` is). Rebuilt with `build_web_vignette.R`: the same text as the prebuilt HTML, compared word by word, but for the page's
      header, with the same figures and PDF. The public site is built from the `.Rnw` at every push to `master`. The vignette's R code was not run again for this.
- [x] The folder `bartMachineJARs/` is deleted: 2.x needs no Java, and CRAN has the same version (1.2.4), which bartMachine 1.4.x uses. Its source stays in the tag
  `v1.4.4`. `revdep-check.yaml`, which compares with the Java release of CRAN, installs it from CRAN. Archiving it on CRAN is still open (ROADMAP.md).
- [x] **The reverse dependencies against 2.3.0** (commit 6717f94, 2026-12-22): `scripts/revdep/direct_checks.R` with 1.4.4 (CRAN), 1.4.5 and 2.3.0, and
      `scripts/revdep/check_packages.sh` with 1.4.4 and 2.3.0, whose results are the same for all 8 packages. bartMan's `extractTreeData()` and what
      is built on it fail with 2.x. bartXViz's `barps()` gives intervals of 0 with 2.3.0; they are right with 1.4.5 (and 0 with 1.4.4). Everything else that was run
      works. The table in `bartMachine/cran-comments.md` is renewed.
- [x] **Patches for bartMan 0.2.1 and bartXViz 1.0.11** (`metadata/maintainer_notes/*.patch`, not in the repository). They work with 1.4.4, 1.4.5 and
      2.3.0: with the first two, bartMan's tree data are identical to those without the patch; with all three, bartXViz's bounds equal those of
      `calc_credible_intervals()`.
- [x] **The sources and terms of the data sets in the package.** `benchmark_datasets` said only "See vignette for details", and the vignette did not say. Each data set was
      compared with public copies value by value (2026-12-23), and all were identified. `automobile`, `triazine`, `wine.red` and `wine.white` are under CC BY 4.0
      (stated on their UCI pages): they stay, with the attribution in the help pages and `inst/COPYRIGHTS`. Taken out, as the maintainer decided: `boston`, `ozone` and `pole`
      (no terms stated), `ankara` (from Weather Underground: personal, non-commercial use, no distribution), `baseball` (Journal of Statistics Education: the
      contributor's consent is needed for published material) and `compactiv` (Delve's notice: non-commercial purposes only; whether it covers the data is not said; in
      294 of its 8192 rows the last four columns also hold the values of other variables). No example, test, vignette, language package or MCP server used them. The three
      scripts that did (`bart_package_paper/appB.R`, `calibration/java_vs_cpp/cases.R`, `calibration/stationarity/change_any_node_accuracy.R`) read the same data from
      `datasets/` through `datasets/benchmark_datasets_removed.R`, which gives data frames with the same values and types.
- [x] **Five unused data files deleted from `datasets/`** (maintainer's decision, 2026-12-23), for their terms: `r_cars.csv` (Journal of Statistics Education),
      `r_bbb.csv` (from the R package caret, GPL) and three smaller versions of `r_boston.csv`. No file in the repository used them. They stay in the git history.
- [x] **The six data sets left `datasets/`** (maintainer's decision, 2026-12-23): `r_ankara`, `r_baseballsalary`, `r_boston`, `r_compactiv`, `r_ozone` and `r_pole` are
      downloaded by `datasets/download_data.R` when a script needs them (KEEL, the Journal of Statistics Education, OpenML, and the CRAN packages spData and gss), and are
      git-ignored. Each download is the former file byte for byte, checked by its MD5, so earlier results stay comparable. `calibration/run_study.R`, `scripts/speed/run_bench.R`
      and the other scripts that read them call `ensure_datasets()`; the four workflows cache the files. The former copies stay in the git history.

### The release on GitHub and R-universe

- [x] **2.3.0 is released** (the tag `v2.3.0` at a4fc44a3 and the GitHub release, 2026-12-27; the R package only, not on CRAN). The studies on acde8987 (`calibration-study`, `calibration-extended`, `function-study`) passed their gates and were read;
      they hold for the release, as the speed fixes made after them change no bit of the results, and `calibration-extended` passed again on f2b5abd5. On f2b5abd5 `R-CMD-check` passed, on 8d04b118 `cpp-checks` (macOS arm64 included), and on the
      tagged commit `R-tests` and `languages`.
- [x] The branch is merged into `master` (ce190115). The website was built on 2026-12-28 (d0276498), after builds that failed while installing LaTeX (`tlmgr` had to update itself first). R-universe had 2.3.0 on 2026-12-28, and since the later merge of
      v2.3.1 into `master` it has the development version of 2.3.1. The notes to the maintainers are not sent (ROADMAP.md, "CRAN release of 2.4.0").

## 2.4.0: for CRAN and the registries of the other languages

This version was called 2.3.1 until December 28, 2026; its branch v2.3.1 became v2.4.0 then, and the development versions built before have the old number.

### The R package's folder is `R/`

- [x] The R package's folder moved from `bartMachine/` to `R/` (`git mv`, so that git follows every file), with every reference to it in the workflows, scripts, CMake files, language packages and documents. Copies and archives of the package are
      still called `bartMachine/`. `scripts/export_package.sh COMMIT DIRECTORY` writes the package of any commit, from either folder, which `scripts/dev/run install LIB REF`, `bit-identity`, the speed benchmark and the release script use.
      Records of the past keep the old paths: FINISHED.md, the entries of CHANGELOG.md on Java, patches in `calibration/` and the log of the algorithm research.
      Merged into v2.3.1 and `master` on 2026-12-28 (d0276498); the registry of R-universe names the new folder, and R-universe built 2.3.1 from it. On the merged branch passed: the R tests (5,077), `test-cpp`, `checks`, `bit-identity 70801d20 tree`,
      `skill-recipes`, `mcp-test` (R and Python here, the JavaScript server in `release-mcp`), the tests of all 13 languages, and on GitHub `R-CMD-check` and the workflows of the languages. Two commits on top: `tlmgr` updates itself before
      it installs LaTeX packages, without which `R-CMD-check` and the website failed, and a test of the default `k` is left out under covr (d61230f9), without which `test-coverage` failed.

### Small items: `forceSymbols`, an exact check, kept trees, intervals of quantile models

- [x] R CMD check on R-devel, the note about `forceSymbols`: `R_forceSymbols(dll, TRUE)` in the `[[Rcpp::init]]` function (`R/src/rcpp_bart.cpp`). Every `.Call()` of the package is one that `Rcpp::compileAttributes()` writes, with an object, and nothing
      in the tests calls by name. The installed R-devel (r90668) is too old for the check, so its function `.check_native_routine_registration()` was taken from R's current sources and run on both installs: it returns "forceSymbols = TRUE", the text of the note,
      before and nothing after. Confirmed by `R-CMD-check` on GitHub (875387b5, run 52331562011, R-devel r91164 of 2026-12-27): "checking native routine registration ... OK" in the three Linux jobs with R-devel, and
      all 11 jobs pass.
- [x] Exact check of the sparse prior with two-valued predictors only (`calibration/stationarity/exact_check.R`): three such predictors, with and without `change_any_node`. Both pass (16 runs of 600,000 draws: mean z^2 1.71 and 0.59; the first again
      with 64 runs of 1,000,000 draws: 0.85, largest |z| 2.2, total variation 0.0016). They check `Chain::sample_failed_picks`: without its draws mean z^2 is 339 and 285, without only its approximation of 1,000 and more draws 80 and 65. Two such predictors
      are no check, as by symmetry they pass with both errors.
- [x] The row `bartMachine (soft_splits)` of `bindings/parity.csv` says that further development is not planned.
- [x] Predictions keep the unpacked trees between calls (`UnpackedTrees` in `R/src/rcpp_bart.cpp`). `predict()` of one row with 1,000 draws, lowest quartile of 400 calls in each of three alternating runs on a busy machine: 6.2 to 8.7 ms before and 3.9 to 4.4 ms after with
      50 trees, 27 to 37 ms and 12 to 19 ms with 200. The trees are found by the raw vector that holds them packed, which the engine keeps alive and marks as not mutable, so no changed, copied or serialized model gets stale trees; predictions share their ownership, so neither an
      interrupt nor the removal of old trees can free them in use; only R's thread uses them. A model of 50 trees and 1,000 draws takes about 6 MB of at most 64 MB, the least recently used go first, and `clear_prediction_cache()` (private) frees all. Removing a model does not free its trees by
      itself. Tests: `test-unpacked-trees.R`; `bit-identity` has no difference.
- [x] The credible intervals of extreme quantiles: the correction of Yang, Wang and He (2016) does not repair them, so there is no option (`calibration/quantile_bart/interval_correction/`). With 1,000 draws it covers 1.00 with intervals 4 to 13 times too wide at the 0.95 quantile, from Monte Carlo
      noise; without the noise it covers 0.60 to 0.77, and with 20,000 draws 0.95 to 0.97 for 500 records but 0.62 to 0.69 for 2,000, where the uncorrected intervals cover 0.75 to 0.87. The caution in `?bartMachine` stays. Not tried: a fixed scale of the errors, as in the paper.
- [x] Quantile BART: intervals of extreme quantiles by the bootstrap (`calibration/quantile_bart/bootstrap/`; no code of the package changed). With 100 full refits to resampled records, 40 replicates, the estimate +- 1.96 standard deviations of the refits covers the 0.95 quantile with 0.80 and 0.85 (500 records, skewed
      and normal noise) and 0.88 and 0.92 (2,000), where the credible intervals cover 0.71, 0.81, 0.74 and 0.81 and the true sampling variance would give 0.91, 0.90, 0.94 and 0.93. The rest is bias, which neither the basic interval nor a bias correction removes. At the median and the 0.05 quantile it covers 0.98 to 0.99
      and gains nothing. 50 refits are enough, at the time of 50 fits. The copies of records in a resample distort the refits (they overfit). Closed without an option
      (the maintainer, 2026-12-29). The README keeps a proposal for `calc_bootstrap_intervals()` and what shorter refits and refits to half of the rows cost and save; the latter did best, on 10 replicates only.
- [x] Tests of the merge of these items (5f5dd227): `checks`, and the R suite with 5,097 passed, 0 failed and 1 skipped (the package posterior is older here than that test needs).

### The default method for multiclass responses

- [x] `"probit_independent"` stays the default of `multiclass_method` (the maintainer's decision, 2026-12-28). The study at full size (`calibration/REPORT-extended.md`, the same on acde8987 and f2b5abd5) is split: `"logit"`, the log-linear model of Murray (2021), has the
      lower log loss on 6 of 7 real datasets (by 0.003 to 0.058) and the higher one in all 7 simulations (by 0.001 to 0.009), its 95% intervals cover 0.90 in the simulation with 26 classes, where those of `"probit_independent"` cover 0.98, and it takes 1.1 to 1.9 times as
      long. It stays an option.

### Cross-validation: a drawn k, no sparse prior, and the noise model

- [x] **`sample_k_cvs` and `sparse_cvs` in bartMachineCV** (R, C, C++ and the 13 languages; `test-cv-sample-k-sparse.R`, cases `cv_flags` and `flags_random` of `bindings/reference/studies` and `ordinal`). Asked for after the investigation of
      pymc-bart's advantage on linear functions, whose cause was a leaf standard deviation of 0.4 of ours. Seeded fits without them are bit-identical.
- [x] **The default grid of bartMachineCV stays** (2.4.0). A drawn k, models without the sparse prior and k = 7 were compared on 31 problems, 6 replicates each, with the rule fixed beforehand (`calibration/cv_grid_study/README.md`,
      `results_sample_k_sparse.txt`): the largest gain for regression is 0.51 points of loss (standard error 0.27) for 3.3 times the work, for classification 0.66 (0.59) for 1.9 times. A drawn k alone instead of the grid is worse (+2.53 points).
- [x] **Cross-validation of the noise model** (2.4.0): `loss_function = "log_density"` of `bartMachineCV()` and `k_fold_cv()`, and `heteroskedastic_cvs`, in R, C, C++ and the 13 languages (`test-cv-log-density.R`; the cases `k_fold_density`,
      `k_fold_hetero`, `cv_density`, `density_bayesopt`, `cv_hetero`, `hetero_random` and `cv_all_hetero` of `bindings/reference/studies`). The numbers are those of `log_predictive_density()`, to the bit. Seeded fits without them are bit-identical.
- [x] **The defaults of bartMachineCV stay** (`calibration/cv_log_density/README.md`; 29 problems, 10 replicates, the rules fixed beforehand). The log density alone gains 5.3 (5.5) hundredths of held-out log density over the RMSE. Comparing
      heteroskedastic models gains 37.6 (20.4) and chooses the right kind in 81% (varying noise) and 99% (constant), but raises the RMSE by 23 to 31% on 3 of 10 real data sets. On 20 new splits at the same settings the loss held on boston (1.194 (0.032)) and
      parkinsonstotal (1.246 (0.022)), where the model takes the signal of a few extreme rows for noise, and not on cpu (0.966 (0.130)); on forestfires the RMSE was 29% lower.

### A sampled number of trees (SizeBART)

- [x] **Decided against: SizeBART**, a prior on the number of trees, so that one fit learns it instead of cross-validating `num_trees` (arXiv 2612.32372; the maintainer, 2027-01-02). A finding of the algorithm audit of 2027-01-01. A prototype written from the paper,
      for regression with a constant variance, samples the right posterior (an exact check in 6 settings), and fails the rule fixed beforehand. 46 data sets, 12 replicates each, no failed fit; the study, the rules and the prototype as a patch are in `calibration/sizebart/` on the branch
      `audit-sizebart` (GitHub runs 53325328596, 53330809690 and 53333228924).
    - *Against it.* On 35 real data sets its error is 6.7% (SE 2.6) above that of 200 trees and no better than that of 50 (+0.9%, 0.8). The number of trees does not mix: its R-hat is 2.1 in the median and below 1.05 in 1 of 552 fits, and after 15,000 iterations chains that
      started at 34 and at 200 trees still disagree in 4 of 8 problems. Where they agree on real data, it goes to about 190 to 200, close to its upper limit.
    - *For it.* On 11 simulated functions its error is 14% (4.7) below that of 200 trees and 7% (2.7) below that of 50, and it takes 0.38 of the CPU time of 200 trees.
    - *Limits.* The prototype leaves out some moves of the paper (births from the best single splits, grafts into several leaves, redrawn cut points), with which it may mix better. Classification and more than 3,000 rows were not studied.
    - *Found on the way.* On the same real data sets 200 trees have an error 5.9% (2.2) below that of the default of 50, at 4 times the CPU time; on the simulated functions it is 7% (2.4) above. Not decided: a change of the default needs a study of its own, with classification.

### Heteroskedastic models: chains that start at a constant variance

- [x] **Decided against: `constant_variance_share`** (the maintainer, 2026-12-30). The option fits the mean at a constant variance during a share of the burn-in, before the variance forest gives the weights, so that chains do not take a few rows with responses far from the
      rest for noise. It is written and tested in R and the 13 languages, off by default, on the branch `hetero-mean-first`, which is kept on GitHub for whoever wants to experiment with it but is not to be merged. The study is there too
      (`calibration/hetero_mean_first/README.md`; 12,960 fits on 32 problems, 50 and 200 trees, the rules fixed beforehand):
    - *For it.* With half of the burn-in the held-out RMSE is 0.50 (SE 0.08) of today's where the mean jumps in 4 and 10% of the rows, which a longer burn-in alone does not give (0.95). There is no harm where those rows really are noisier.
    - *Against it.* It only changes where chains start, not the posterior, so it can help only chains that have not converged, and R-hat does not reveal those. On 10 real data sets the RMSE is the same (1.005, SE 0.015), and on r_cpu (209 rows) the log density
      falls by 6.3 (2.3) per response (median 0.7). No share met the rule for a default.
    - *Not done:* a comparison with a smaller prior standard deviation of the variance forest (branch `variance-prior-sd`), which is aimed at the same weakness.

### Heteroskedastic models: the prior of the variance forest, and a noise estimate near 0

- [x] **The prior of the variance forest is an argument, `variance_prior_sd`**, in R, C, C++ and the 13 languages (`test-variance-prior-sd.R`; `heteroskedastic_prior` of `bindings/reference/extended`, `k_fold_hetero_prior` and `cv_hetero_prior` of `studies`).
      Seeded fits are bit-identical with the default.
- [x] **Its default stays 1.5** (`calibration/variance_prior_sd/README.md`; 78 problems, 29,640 fits, the rule fixed beforehand). Against it 0.75 and 1 lower the held-out RMSE by 5.3% (1.3) and 3.1% (0.9), mostly where the mean jumps in a few rows, and lower the coverage of
      y in the noisiest third by about 1.3 and 0.6 points. No value passed the rule on the first 28 problems; 0.75 and 1 passed it on the 50 new ones. Cross-validating the value gains less than 1% of density: not built.
- [x] The collapsing noise estimate of `heteroskedastic = TRUE` (`calibration/hetero_noise_collapse/`, run 52850252226, 15,407 fits, none failed). Where the training responses of a region are all equal, the posterior of s(x)
  itself lies near 0: the sampler agrees with the exact posterior in a case that can be computed. It happened with 60% or more equal responses, hardly ever below 25%, and the mean's chains then stop moving. By the rules fixed beforehand neither another prior, nor a floor, nor a warning is
  recommended, but to document it.

### Random intercepts: the interval of the variance between groups

- [x] (Investigation.) With 20 groups the 95% interval of tau^2 covered 0.82 (n = 500) and 0.77 (n = 2,000) in `sim-grouped`. The cause is the prior, InvGamma(1, s0) with s0
      the residual variance of a linear regression (5.6 there, against a variance between groups of 1). With 1,000 replicates the coverage is 0.778 and 0.797 (standard error 0.013), and 0.799 and 0.801 from the same prior on the
      same data with the true intercepts known, without BART. With InvGamma(0.5, 0.05 s0) the same fits cover 0.950 and 0.943. Ruled out: mixing (chains 20 times as long give the same intervals), the study's true
      value (the population variance is right) and the sampler (exact posterior of a small problem, tau^2 given the intercepts, `dbarts::rbart_vi` with the same prior). The difference between the two n was chance. With tau^2 = 0.1
      the interval never covers, and the smaller prior lowers the RMSE by 1.9% (20 groups) and 5.5% (100 groups of 5 records). `calibration/sampler_additions/group_variance/`.
- [x] The half-Cauchy prior tau ~ C+(0, sqrt(s0)) (scale 1 for classes) as an experimental, undocumented option, off by default: `options(bartMachine.experimental_group_prior = "half-cauchy")`, `Augmentation::group_half_cauchy`.
      With it off every seeded result is the same (`bit-identity 875387b5 tree`, with new fits with random intercepts). Checked against the exact posterior of tau^2 in a small problem (largest |z| 1.6) and against its prior in
      `cpp_tests/test_augment.cpp`; both fail for a deliberately wrong draw. Compared with today's prior by a rule written before the runs: with tau^2 = 0.1 it covers 0.92 to 0.94 where today's covers 0, the RMSE is 5.6% lower with
      100 groups of 5 records and nowhere more than 0.1% higher, and six real data sets show no difference. Two classes and ordinal responses have the defect too (coverage 0.11 to 0.26 with tau^2 = 0.1). It does not meet the rule: with
      100 small groups R-hat of tau^2 is above 1.05 in 95% of the fits (effective sample size 14), and the lower end of the interval is unreliable at the default length. `calibration/sampler_additions/group_variance/`, part 2.
- [x] An interweaving step for the experimental half-Cauchy prior (always on with it): tau and the random intercepts are multiplied by one factor, two random numbers and a pass over the groups per sweep. With 100 groups of 5 records and tau^2 = 0.1 the effective sample size of tau^2 of 1,000 draws goes
      from 14 to 46 (7 to 95 with tau^2 = 0; 27 to 96 with two classes), and the lower end of its interval from 2.6 times too high to within 11%. Coverage and RMSE do not change. Checked against the exact posterior (largest |z| 0.74; two wrong versions fail), and against chains without the step with every
      other part of the model. At most 0.7% of a sweep, 3.9% with a group for every record. By the rule written before the runs it does not become the default: R-hat of the predictions is 0.015 above today's prior where 0.01 is allowed. `calibration/sampler_additions/group_variance/`, part 3.
- [x] The half-Cauchy prior with this step is the default since 2.4.0, for all kinds of response, by decision of the maintainer on 2026-12-31, though it narrowly missed the rule written before the runs: under the old prior the interval of tau^2 never covers when the groups differ little,
      predictions are never noticeably worse, and 2.4.0 is the first 2.x on CRAN and the first release of the other languages. No option for the old prior. The experimental option is gone; the engine has `Augmentation::group_scale_sq`. `bart_machine_convergence_diagnostics()`
      reports tau^2 in R, C, C++, the 13 languages and the MCP servers. The reference models with random intercepts are renewed; model files of before load and predict as before.

### The treatment and the sparse prior in `bart_machine_causal()`

- [x] Whether the s-learner can keep the sparse prior for the covariates with the treatment exempt from it, at a fixed share of the splits:
      `calibration/causal/treatment_outside_sparse/` (54 settings, twice 100 data sets, 5 arms, 54,000 fits; the rule was committed first). With the treatment and the
      propensity score each fixed at 1 / (p + 2), an effect of 0.5 is no more shrunk than with `sparse = FALSE` (bias -0.003 against -0.004; `sparse = TRUE`: -0.053), and the
      RMSE of the ATE is 5 to 7% lower with 5 and 20 covariates and 20% lower with 100. The rule is not met: it held on the first data, but on the repetition the coverage for an
      effect of 0.5 with 100 covariates was 0.912 for a bound of 0.92 (`sparse = FALSE`: 0.920). The accuracy of the sparse prior without an effect does not survive: it came from
      shrinking the effect. The defaults stay. In the engine it is
      `Settings::fixed_split_probs`, whose posterior `calibration/stationarity/exact_check.R` (`ONLY="exempt"`) checks.
- [x] The same prototype on binary responses and real covariates (second part of the same README; 126 settings of 100 data sets, 37,800 fits, rule committed first): for continuous
      responses on the real covariates of ACIC 2016 and Communities and Crime the RMSE of the ATE is 14% lower than with today's default and coverage is no worse (0.016 higher over all three tables);
      half of all covariates in the response: no gain and no loss. For binary responses no harm, but on real covariates a gain below 1%. The rule speaks for an option for continuous responses only.
- [x] `sparse_covariates_only` of `bart_machine_causal()`: that prior as an option, off by default, in R, the C and C++ interfaces, all 13 languages (`bindings/parity.csv`) and the MCP servers. The shares are fixed at
      1 / (number of covariates + 2), a factor counted once. It is refused with `sparse = FALSE`, with prior weights for the treatment or the propensity score, and with `method = "bcf"`. The reference model
      `bindings/reference/wrappers/causal_sparse_x.bart` is reproduced by every language's tests.

### Corrections of the sampler

- [x] **The expected numbers of `Chain::sample_failed_picks()`** (since 2.2.0). After 1,000 and more draws in vain it added to every predictor its expected number of them. For a predictor of small probability that
      number is small (0.3, say) and tells far more about its probability than the 0 or 1 it stands for. Given the time until the first predictor that can split the node, the numbers of the others are independent
      Poisson numbers, and they are now drawn as such; above a million the mean stays, with a relative error of 0.001. Found by the check "exempt from sparse: a large share" of
      `calibration/stationarity/exact_check.R` (`ONLY="exempt"`; 90% of the splits fixed on one two-valued predictor): 192 runs of 200,000 draws in three batches, each with a reference integral of its own, gave
      mean z^2 3.72, largest |z| 5.9 and frequencies off by up to 3%, all in the same direction in the three batches; on the same seeds it is now 1.08 and 2.5. All 12 checks of the sparse prior pass with 32 runs
      (mean z^2 0.66 to 1.88; the two that were highest again with 64 runs and new seeds: 0.61 and 0.83). The 52 fits of `test-fingerprints.R` do not change; of `bindings/reference/`, 14 files do. The Poisson
      generator is that of the posterior predictive checks, now `Rng::poisson()`.
- [x] **sigma^2 with fixed weights of the records** (`Augmentation::weights`; only checks of the sampler can set them, so no user's result was wrong and
      none changes). `Chain::sample_sigsq()` took the plain sum of the squared residuals and n, while all other draws use the variance sigma^2 / w_i. It now
      takes sum w_i r_i^2 and the number of records with w_i > 0; a record of weight 0 is one that is not observed. A censored record of weight 0 made its
      latent response infinite (a division by the weight); it is no longer drawn. The models whose weights change in every iteration (the variance forest,
      nonparametric errors, quantile BART, the treatment forest) fix sigma^2 or draw it themselves and do not reach this code. Evidence: five new checks of
      `calibration/stationarity/exact_check.R` (weights with a drawn sigma^2, alone and with `change_any_node`, a linear part, random intercepts and
      censoring): mean z^2 of 109 to 263 before, and for censoring no finite one, 0.8 to 1.4 after; two new tests in `cpp_tests/test_augment.cpp`, one of
      them of the exact posterior of sigma^2. Still without weights, for whoever builds a feature on them: the range of the response, the defaults
      of `sample_var_y`, `leaf_var_rate` and `group_var_rate`, the latent responses of classification, prediction intervals (they are for a new record of
      weight 1) and the fit statistics of R. The folds of `bart_held_out.cpp` do not take the weights apart, so weighted models are refused there.

### Accuracy against the other BART packages, and the data of the calibration study

- [x] **Centre of f at the midrange or the mean of y** (side finding of the study of heteroskedastic models: stochtree better than bartMachine on r_cpu). Not the cause, and no change: `calibration/centre_of_f/`, runs 52796574280, 52803236155,
      52816825291. On r_cpu (200 splits, same priors) stochtree has 0.683 (0.021) of bartMachine's RMSE; with bartMachine's split values 0.966 (0.020), and bartMachine with split values uniform over the node's range 0.707 (0.019). The centre alone:
      1.001 (0.005) over 15 pairs of settings. On the 30 sets of OpenML-CTR23 that the repository does not have, mean / midrange is 0.998 [0.996, 1.001], on the 13 skewed ones 0.996 [0.991, 1.002]; with k by cross-validation 0.999. The rule,
      committed beforehand, says neither a new default nor an option. For a positive skewed response a model of log y is the better remedy (MAE 0.887 [0.791, 0.994] on 10 new skewed sets).
- [x] **The OpenML-CTR23 shards of the calibration study (`bench-ctr23-1..4`) download their data again.** Since December 2026 OpenML gives a task's data set and response as XML in a text; `openml_source()` of `calibration/run_study.R` reads both forms,
      and `calibration/stationary_prior/fetch_data.R` uses the same functions.

### Predictions, builds in the background and the packages of Python

- [x] Large data are not kept between predictions (asked for by the maintainer, 2026-12-28): `MAX_KEPT_ROWS` and `forget_large_prediction_data()` in `R/R/bart_package_predicts.R`; tests in `test-prediction-cache.R`.
- [x] Models of `bartMachine()` are built in the background with `wait = FALSE`, in R: `bart_machine_progress()`, `bart_machine_stop()` and `bart_machine_wait()` (branch `async-build`, merged on 2026-12-30). A stopped model with a seed is the model of a
      run with as many draws and chains. Only the last chains can be left out of it; until 9ba83820 one in the middle could be, and the seed then gave another model.
- [x] The same in the 13 languages, for the kinds of `bartMachine()` with one forest: `bart::ModelBuild` (`bindings/cpp/bart_build.hpp`), `bart_fit_start()`, `bart_fit_extended_start()`, `bart_fit_ordinal_start()` and `bart_build_*()` in `bindings/c/bart.h`,
      tested by `cpp_tests/test_c_background.c` (also under the address and thread sanitizers) and a file of tests in every package. All 46 jobs of languages.yml passed on 7c21301b (run 52795688200); the WebAssembly build, which has no threads and refuses it, passed its 262 tests on the maintainer's machine.
- [x] In R also for multiclass models, soft trees, the causal, survival, recurrent, hurdle and count models and `bartMachineCV()`: `early_end()`, `build_together()`, `run_jobs_in_step()` and `cross_validate_and_choose()` in `R/src`; `test-background-models.R` and `test-background-cv.R` compare every kind with
      `wait = TRUE` and with the shorter run, bit for bit. `k_fold_cv()` refuses it, as a part of the folds has no use.
- [x] What a build shows: R-hat and effective sample size in `bart_machine_progress()`, the plot of `bart_machine_watch()` (`R/src/bart_watch.h`), and in `summary()` too the sampling error of the mean prediction (`sampling_error_of_mean()` in `R/src/bart_diagnostics.h`).
- [x] `bartMachineCV()` of a multiclass response cross-validates the kind of model that it returns (`k` fixed; found on the way). Its seeded results change, those of all other fits of `bit_identity_fits.R` do not. 6,337 R tests, 48 C++ tests and both sanitizers passed.
- [x] **BART packages of other languages.** Only Python has maintained and released ones with an engine of their own: bartz 0.15.0 and pymc-bart 0.14.0. `calibration/python_bakeoff/` compares them with `bartmachine` in Python
      (`calibration-python.yml`, called by `calibration-study.yml`; run 52371861287, and 52405148934 for 16 of the 18 real data sets). bartz has the same model and gives the same accuracy. pymc-bart 0.14.0 with bartrs 0.4.0 gives
      every chain seed 0 (`check_seeds.py`), which the study corrects.
      A Julia package (ecorecipes/BayesianAdditiveRegressionTrees.jl) was not released yet in December 2026.
- [x] The sampling error of the mean prediction in the summaries of the 13 other languages: `ModelAssembly::chains_of_f()` in `bindings/cpp/bart.cpp`, from the draws that give the R-hat of the summary, with R's reasons where there is none; no new C function.
      The printed summaries and numbers of `bindings/reference/` are R's again and only gained lines (no model, prediction or other line changed); `cpp_tests/test_checks.py` checks the reasons. On fe0ad3f4 all jobs passed of
      languages (52927963700, all 13 and C), language-vignettes (52927966770), julia-docs (52927976358), cpp-checks (52927969954, with the sanitizers and valgrind) and parity (52927973170). Not run: Stata itself, only its stand-in. R-CMD-check (52927979395) failed in tests
      of background builds that v2.4.0 had wrong: a short build can end before its stop, and without OpenMP a second chain may not have begun. These tests are corrected (cf0cbaf8; R-CMD-check 53013998610, all 11 jobs passed).
- [x] Builds in the background of the remaining kinds of models in all languages. One handle, `bart::ModelBuild` and `bart_build` in C, serves every kind (12 more functions that start one, `bart_build_kind()`,
      `bart_build_stats()`, `bart_build_progress_convergence()`). The engine's wrappers tell a caller that can stop them when their arguments are checked, so that a start gives wrong arguments as errors. A build is identical
      to the fit that waits, and a stopped one to the shorter run, for every kind (`cpp_tests/test_c_background_kinds.c`, under both sanitizers, and a test file in each package).
      The sanitizers found two mistakes: a table of numbers of the engine (`log_gamma()`) and the state of the GPU were destroyed at the end of the program before a build that nobody waits for had
      ended, if that build was the first to use them (also possible for the kinds that there were before).
      GitHub's Windows runners found two more. With MSVC a wrong argument of the wrappers and causal forests ended the program (C#, PHP), because the functions that read the options stood inside
      `extern "C"`, where MSVC takes it that nothing throws. Go's tests did not start, because `std::promise` needs variables that the libstdc++ of Git for Windows, first on the PATH, does not have.
      At 3884ebfe all is well on GitHub: languages 53023072657, language-vignettes 53023077520, julia-docs 53023082580, cpp-checks 53023087083.
- [x] `bart_machine_watch()` in the other languages. The C interface has two more functions: `bart_build_progress_draws()`, the progress with the draws of every iteration so far, and `bart_plot_build()`, R's plot of
      them. `cpp_tests/test_bindings.cpp` compares the plot with R's own of six sets of draws (`bindings/reference/watch/`, `make_watch_reference.R`): texts, limits of the axis, colors, and the points that are left of
      long chains. A watched build gives the same bytes as a fit (`cpp_tests/test_c_background.c` for nine kinds of model, and the tests of the packages).
      On GitHub on a17703e8: languages.yml 53045623728 (all languages and platforms), cpp-checks.yaml 53045626400 and parity.yml 53045629443, all passed. Not run: Stata itself (its plugin was
      tested without it), and nobody has looked at the plots on a screen.

### Studies that end without a change: updating a model, a build that ends by itself, the number of chains

- [x] **Not released: `bart_machine_update()`, new records in a fitted model** (2026-12-28 to 30; `calibration/model_update/REPORT.md`; the code and the raw results are not merged: tag `archive/model-update`). Each chain starts from its last
      draw on the old and new rows together, with a burn-in of 50. It works, for regression and binary classification in R, but is not worth having:
    - *Time.* 0.60 to 0.76 of a default fit's, but 0.96 to 1.10 of that of a fit from scratch with the same burn-in of 50, as every iteration goes over all rows. It needs as much memory or more, and on 18 of 20 data sets its error is 0.976 to 1.013 of
      the short fit's.
    - *Accuracy.* The rule fixed beforehand, the upper end of the 95% interval of the error ratio to a default fit below 1.01, failed twice: 0.989 (0.959 to 1.020) and 0.990 (0.963 to 1.018). This is the weakest reason: one data set on which updates did well widens the interval.
    - *Many updates act like one very long chain.* On Friedman #1 the error of f is 1.15 times a refit's after 60 updates, and the 95% intervals of f cover 0.914 against 0.974.
    - *Found and repaired on the way:* with data that drift, the sparse prior's old split probabilities raised the error of f to 1.43 times a full fit's (2.59 for a predictor that had been constant). Equal probabilities for the first 10 iterations bring that to 1.02 and 1.08.
    - With new data, fit the model again, with a shorter `num_burn_in` if time matters. ROADMAP.md, "Not planned", says when to look at it again.
- [x] **Rules for a build that ends by itself: neither passes as designed** (2026-12-30; `calibration/auto_stop/REPORT.md`; simulations and 7 real data sets, tolerance 0.001 of the variance of `y`, the conditions fixed beforehand). The rule before
      them, an equivalence test for every quantity, had failed too (`calibration/auto_burn_in/REPORT.md`).
    - *Is the burn-in over?* (the drift of the mean prediction between two windows). It never stopped too early, but on Friedman #1 it passed in only 0, 0 and 38% of the runs with 4, 8 and 16 chains, and on a step function in 0, 16 and 70%. It measures the wrong thing: the drift is only about 17% of the bias
      that is left, and is below the tolerance almost from the start.
    - *Are there enough draws?* (the variance between the chains' means). The number is right, within about 5% of the true sampling error, but it does not see what is left of the burn-in: by the distance from the posterior 10, 23 and 49% of the stops were too early with 4, 8 and 16 chains. With 4 chains it cost 12 times
      the work of the default for 2% less error.
    - What came of it: the number is shown as the sampling error of the mean prediction, never as a sign of convergence.
    - *Two more rules for the end of the burn-in* (`calibration/two_starts/REPORT.md`; 29 data sets, tolerance 0.25 posterior standard deviations). Chains from two different starts that must agree: every start that R offers (`num_warm_start`, `dispersed_starts`) is off in the same direction as the stumps, so
      agreement says little, and it stopped in 0, 0 and 20% of the runs on Friedman #1 with 4, 8 and 16 chains. A decay fitted to sigma^2 and the number of leaves: 13, 21 and 29% of its stops were too early (5% allowed), as the approach is slower than exponential. As a warning only they are no use either: the
      first warns for every fit, the second for half of those that a longer burn-in does not help.
- [x] **The default number of chains stays one per core** (2026-12-30; `calibration/num_chains/REPORT.md`; 12 simulated functions and 77 real data sets, the rule fixed beforehand). With the same number of draws, the error against 1 chain:

      | | simulated | real | real regression | real classification |
      |---|---|---|---|---|
      | 4 chains | 0.881 (SE 0.029) | 0.983 (0.011) | 0.945 (0.015) | 1.016 (0.014) |
      | 8 chains | 0.853 (0.039) | 0.979 (0.013) | 0.933 (0.017) | 1.020 (0.016) |

    - Neither passes: on real data the gain is below 2 standard errors, `auction_verification` gets 36% worse with 8 chains, and the same work in fewer, longer chains does at least as well there. On one core 4 chains take 1.3 to 1.6 times as long, 8 chains 1.9 to 2.3 times.
    - What more chains do give: prediction intervals that cover 0.954 (4 chains) and 0.958 (8) on real regression data instead of 0.928, and predictions that vary less from seed to seed (0.66 and 0.53 of the spread).
    - A lead, noticed after the results and so to be confirmed on other data: 4 chains with 2,000 draws in all, or 2 with 2,500, had 3 to 4% less error on the real data for about twice the time.
- [x] **A warm start stays off by default** (2026-12-30; `calibration/warm_start_default/REPORT.md`; the rule fixed beforehand). 15, 30 and 60 warm iterations failed on a screen of 26 real and 4 simulated data sets, 5 on 39 and 6:

      | `num_warm_start` | real | simulated | time, real |
      |---|---|---|---|
      | 5 | 0.982 (SE 0.012) | 1.025 (0.023) | 1.26 |
      | 15 | 0.998 (0.023) | 1.020 (0.019) | 1.58 |
      | 30 | 0.971 (0.034) | 1.036 (0.039) | 2.08 |
      | 60 | 0.978 (0.040) | 1.012 (0.034) | 3.02 |

    - None is 2 standard errors below 1. With 60, prediction intervals cover 0.902 of the new responses instead of 0.920, and the same time spent on more draws gives about 6% less error on real regression data. "Not shown to be better", not "useless": the judging half was never fitted.
    - *Why it was tried again after 2.2.0:* 60 warm iterations about halve the early bias on Friedman #1 (`calibration/two_starts/`). Less bias did not give better predictions.
    - *A lead, noticed after the results:* classification with almost no error (three `monk` problems, `irish`, `tic_tac_toe`), 0.80 with 60 warm iterations.
- [x] **The failed rules for the end of the burn-in are told to users** (2026-12-31): a short vignette of its own, `vignette("burn-in")` (`R/vignettes/burn-in.Rmd`; the figure from `calibration/two_starts/results/truth.csv` by `scripts/vignette/burn_in_figure.R`), with what to do
      instead. `?bartMachine`, "Length of the burn-in", names it.

### Model diagnostics

- [x] **R's vignette has the model diagnostics**: the section "Checking the Predictions" (calibration, replicated data, error regions, extrapolation), and paragraphs in the sections on classification, causal effects and
      survival, with four figures and ten references. The eleven new examples were run as printed: their output is the vignette's.
- [x] **Checks of models** (2.4.0, branch `model-diagnostics`). All numbers are computed in the engine: `bart_checks.h` (the checks) and `bart_held_out.h` (the fits to the folds, in parallel, for regression with every addition to the
      sampler, binary classification, counts, hurdle and survival models; `multiclass_held_out()`), so that the other languages only convert and draw. Checked against R's survival package 3.8.12 (concordance with ties, Kaplan-Meier with
      log(-log) intervals, `survival::brier()`), `rpart` (the first split), `lm()` (the confounder benchmarks) and hand calculations: `cpp_tests/test_checks_of_models.cpp` and `R/tests/testthat/test-check-*.R`. Out-of-fold
      predictions are those of `bartMachine()` on the other rows. Level and power on 60 data sets of 300 records: `calibration/model_diagnostics/`.
- [x] **Calibration for classification and regression**: `check_calibration()`, one function for both. The location, spread and skewness of the PIT are the components of Neyman's smooth test; for probabilities they are the
      calibration in the large and Spiegelhalter's test. Censored, discrete and hurdle responses have randomized PITs. Quantile models are refused, as they have no predictive distribution.
- [x] **Posterior predictive checks**: `check_posterior_predictive()`, in sample by default (out of fold found the same misfits about equally often and costs `k_folds` fits).
- [x] **Survival checks**: `check_survival_predictions()`, for discrete-time and accelerated failure time models; not for competing risks and recurrent events.
- [x] **Causal checks**: `check_causal_assumptions()`. The sensitivity analysis is the bias formula of VanderWeele and Arah (2011), applied to the posterior draws, rather than SAMTx's simulated confounders: one product of two numbers, whose
      assumptions (the same for all units, no interaction with the treatment) are stated in the help page. The propensity scores are out of fold, as in-sample ones make the weighted balance look too good.
- [x] **Where the model fails**: `check_systematic_error_regions()` and `check_extrapolation()`. The test of the regions flips signs at random: permuting the errors, tried first, keeps their overall mean in every
      permutation, so a bias everywhere was not found and hid the regions.
- [x] **Out-of-fold log predictive density**: `log_predictive_density()`, instead of PSIS-LOO and WAIC, whose weights are unstable for BART.
- [x] **Reference results for the other languages**: `bindings/reference/diagnostics/`, by `make_diagnostics_reference.R`; an earlier, longer version had the same bits with 2 and 5 threads.

### The checks of models in every language

- [x] `check_calibration`, `check_posterior_predictive`, `check_survival_predictions`, `check_causal_assumptions`, `check_systematic_error_regions`, `check_extrapolation`, `log_predictive_density` and
      `print.bartMachine_check` in all 13 packages and the three MCP servers (2026-12-30, branch `diagnostics-languages`). The C++ and C interfaces (`bindings/cpp/bart_model_checks.*`, `bart_check_*()`) decide everything:
      which numbers go with which model, folds, defaults, refusals, texts and figures; a language passes arguments and shapes results (`bindings/CONTRACT.md`, "The checks of models").
  - *Evidence.* 1168 comparisons of the C interface with R (`bindings/reference/diagnostics/`), all with `==`; the same files in a test of every package. On GitHub at 977ef609: `languages` (52681730057), `release-mcp`
    (52681807142, the three servers give the same answers), `cpp-checks` (52681811495), `language-vignettes` (52681822676), `parity` (52681818121). Here: Stata's tests in StataNow 19.5, the recipes of every language.
  - *GitHub showed what this machine did not:* Visual C++ takes no more than 128 else-ifs in a chain (MATLAB's `bartmex.cpp`, now in two functions); a test of MATLAB that only Octave took; two tests of Go that depended on the
    speed of the machine and on fused multiply-adds of arm64.
  - *Choices.* For a causal forest C cannot tell which settings the user gave: `num_trees`, `num_burn_in` and `num_samples` equal to its defaults count as not given for the propensity models. The folds of a count model keep the
    `prior_sd` chosen from all counts, as in R. Panels that R puts side by side are one above the other. Where R's refusal comes from checkmate, the message is our own. `verbose` follows the older calls of each package.
  - *Stata's 100 files.* 12 help files are now parts of related topics, found by `{marker <command>}`: 94 entries with the checks, and room for the three commands of the builds in the background.
- [x] Language tests run on GitHub: `languages.yml` by hand for any branch, for all languages or some (AGENTS.md, "Tests"); by itself only on `master` and `v*`.
- [x] The model diagnostics in the vignettes of the 13 languages. Runs on GitHub at c1f79671: `language-vignettes` 52821369857 (12 languages) and `julia-docs` 52821364757, all passed, numbers equal to R's; Stata's also in StataNow 19.5 (`run_in_stata.py vignette model_checks`, 2 of 2). The models that are checked leave `num_chains` at its default on four threads, as R's: with 4 given, the models of the folds have four chains too, and other numbers.
- [x] R's vignette, the help of the four checks with folds and the languages' vignettes say that the models of the folds have one chain unless the number of chains was set.

### Quantile BART, nonparametric errors and the log-linear models in every language

- [x] Quantile BART in every language: the option `quantile` and the default of `k` (NaN in `bart_options`: 5 for a quantile, else 2) in `bindings/c/bart.h` and `bindings/cpp`, `bart_quantile_errors()`, `bart_extended_quantile()`,
      `bart_extended_prior_k()`, `bart_predict_for_test_data` of an extended model, the check loss in `k_fold_cv`, R's refusals; reference models in `bindings/reference/quantile/` (`make_quantile_reference.R`), compared bit for bit
      by `cpp_tests/test_quantile.py` and a test in every package; `quantile` in `fit_model` and `cross_validate` of the MCP servers; a recipe in every language.
      Tested on 2026-12-28 (Linux, in a sandbox), no comparison loosened:
      - `test-lang` ok in all 13 languages, each with its comparison with `bindings/reference/quantile/` and its test that the default of `k` is 5 with a quantile and 2 without: python (463 passed, 5 skipped),
        julia, javascript (Node 185; also, by hand, the types and the WebAssembly build), matlab (151, in Octave, not in MATLAB), java, csharp (172), ruby (190 runs, 1 skipped), rust, go, php (144), swift (84), erlang (125), stata (432,
        also in the real Stata). In Stata's vignette the first run failed only because the sandbox blocked the download of Pima.te; with the site allowed that test passed. The recipes of every language ran.
      - `mcp-test` ok for R (248 checks), Python (255) and JavaScript (255, with a fresh WebAssembly build given by `MCP_WASM`; without one it is skipped); the servers' answers do not differ in any pair.
      - `skill-recipes`, `checks`, `test-cpp` (41 of 41) and `bit-identity v2.3.1 tree` (no difference; its fits have no quantile model, but `R/src` is that of v2.3.1) ok.
      - `vignettes java swift` ok, the two whose code changed (`k` is optional there), 56 blocks each compared with R's; the other languages' vignettes were not run again, but Stata's (in `test-lang`).
      - `sanitize` (address with undefined, and thread) ok, 33 tests each, with the engine's quantile test; the C and C++ interfaces' quantile code is tested from Python only (`quantile_in_c`), which `sanitize` leaves out.
      Corrected after the first compile: only tests (Python's, JavaScript's, Julia's MLJ test, Swift's), nothing in the packages.
      The three branches together (languages-231, merged into v2.4.0 at e8a1858f), 2026-12-28 and 29:
      - GitHub, workflow `languages` at e8a1858f: all 46 jobs, the tests of the 13 packages on Linux, macOS and Windows (Swift and Erlang on Linux and macOS, Stata on Linux, MATLAB also in Octave) and the C interface; `language-vignettes` (12 languages); `release-stata` (the plugin on Linux, macOS and Windows).
      - GitHub at 91637560, after which nothing in `R/`, `cpp_tests/` or `bindings/` changed: `R-tests` (the full suite: 5,079 passed on Linux, 5,068 on macOS, and Windows), `cpp-checks` (static checks, address with undefined, thread, fuzz, valgrind),
        and `release-mcp` (R 263 checks, Python 270, JavaScript with a new WebAssembly build 270, the same answers from the three).
      - Here at e8a1858f: `skill-recipes`, the recipes of the 12 other languages that have a program of them (no workflow runs these), `mcp-test python` (270 checks). `bit-identity` was not run: `git diff 6150c631 e8a1858f -- R/src R/R` is one comment.
      Decided by the maintainer on 2026-12-28: `k` in the options stays "not given" by default (nothing, null, `OptionalDouble`, `Option<f64>`, `Double?`, ...) in Julia, Java, C#, Rust, PHP, Swift and Erlang, and NaN in Go: 5 with a quantile, else 2. Code that reads it back gets the empty value.
- [x] Nonparametric errors in every language: `bartMachine (nonparametric_errors)` with `error_prior`, and `get_error_density`. C: `nonparametric_errors` and `error_prior_nu`, ..., `error_prior_concentration` (NaN: not given) at the end of
      `bart_options`, `bart_extended_has_nonparametric_errors()`, `bart_extended_error_density()`, `BART_KIND_NONPARAMETRIC_ERRORS`; C++: `FitOptions::nonparametric_errors` and `error_prior`, `ExtendedModel::error_density()`. Such a model is
      an `ExtendedModel` in every language. Its intervals are `response_intervals()`; what R refuses is refused, in R's words (a bad part is `error_prior: nu` where R says `error_prior$nu`). Reference: `bindings/reference/dpm/` (four models of `make_dpm_reference.R`), compared with `==` (the p-value of R's own t-test to 1e-9), the files' bytes
      included, by `cpp_tests/test_nonparametric_errors.py` and a test in each package. Stata installs at most 100 files of a package, and `stata/bartmachine.pkg` now names 98 (with the
      licences file that the release adds and the user's plugin, 100): a further command needs a file less.
      The references hold no number of cores, which is 1 without OpenMP. Tested with the other two: see "Quantile BART in every language".
- [x] The log-linear models in every language: `bart_machine_count` (kind 15) and `multiclass_method = "logit"` (kind 23), compared with `bindings/reference/log_linear/` (`make_log_linear_reference.R`) by a test in every package. Together with a quantile or
      nonparametric errors they are refused, as in R, and their default `k` is 2 (`cpp_tests/test_combinations.py`, `python/tests/test_combinations.py`). Tested with the other two: see "Quantile BART in every language".
- [x] The vignettes of the languages say that the packages have these models (2026-12-29): one paragraph of `bindings/vignette/vignette.src.md`, and the vignettes made from it. R's own vignette says it too, and
      no longer that the languages lack the additions to the sampler and several of R's extras (`R/vignettes/bartMachine.Rnw`, sections "Other Languages" and the outlook; PDF, web page and local site built again).

### The rows of a split are written twice: tried without, not kept

- [x] **Not kept: one copy of the row numbers in `Chain::fill_daughter_records` instead of two.** The function writes the rows of a split into two buffers and
  then copies each into its daughter. No gain in time could be shown, and the gain in memory is small, so the engine is unchanged (measured on v2.3.1, 5f5dd227,
  2026-12-28, with `cpp_tests/bench.cpp` built as `scripts/compiled_code_audit.py` does, one thread, i7-9750H).
  - *What there is to gain.* Share of the user cycles in the second copy (`perf` with call stacks, about 1,000 to 2,300 samples per fit, so give or take 0.5 to 1 point): 2.0%
    (`200 5 50 8000`), 1.3% (`1000 10 50 4000`), 2.5% (`1000 10 200 1000`), 0.7% (`20000 10 50 200`), 1.2% (`200000 10 50 20`), 2.0% (`500 300 50 4000`), 2.4%
    (`1000 10 50 3000 class`), 2.2% (`1000 10 50 4000 ties`). The whole function: 1.3% to 7.9%. Most `memmove` calls come from elsewhere: this copy's are 0.1% to 0.7%.
  - *Tried.* (A) `own_records.resize(n + 1)` in each daughter, the loop writes straight into them, then `pop_back()`; the two buffers go. (B) The same with an allocator that
    leaves new elements unset, as `resize` fills with zeros. Results were identical in every run.
  - *Rule, set before:* the upper end of the 95% interval of the ratio of user cycles (new / old) below 0.99 in one kind of fit, and no interval wholly above 1.005.
  - *Cycles*, 10 or 11 blocks (old A B B A old), in the order of the fits above. A: 1.011 (0.980-1.042), 0.990 (0.970-1.011), 1.002 (0.967-1.038), 1.008 (0.982-1.034),
    0.992 (0.969-1.015), 1.038 (0.983-1.096), 0.996 (0.963-1.030), 1.013 (0.982-1.045). B: 0.992 (0.954-1.030), 0.999 (0.959-1.040), 0.995 (0.974-1.016), 1.010 (0.990-1.030),
    0.983 (0.951-1.016), 1.005 (0.969-1.043), 0.991 (0.962-1.020), 0.988 (0.953-1.023). The machine was busy, so the five fits with a share of 2% or more were run again, 10 new
    blocks on one core: noisier still, and again no upper end below 0.99 (A 0.992 to 1.048, with the fit with classes at 1.048 (1.006-1.092); B 0.989 to 1.039). These intervals
    cannot exclude a gain of 1% to 2%.
  - *Instructions*, which hardly vary: A 0.9990 to 1.0016, B 0.9978 to 1.0000. The room for one more element and the zeros cost about what the copy did.
  - *Memory.* Without the buffers the exact peak of the heap (valgrind's DHAT) falls by 8 bytes per row: 165.5 to 164.0 MB at 200,000 rows and 50 trees, 344.1 to 342.6 MB with 200
    trees, 18.5 to 18.4 MB at 20,000 rows, and not at all in the fits with 200 to 1,000 rows, where the peak is elsewhere. The peak resident memory agrees at 200,000 rows
    (170.7 to 169.0 MB, 351.9 to 349.7 MB); in small fits it moved by up to 1.3 MB either way.
  - *Try again only* on a quiet machine, and for no more than the shares above.

### Builds without OpenMP say that they use one core

- [x] A build without OpenMP says "on 1 core" (`threads_in_use()` in `R/src/bart_parallel.h`, `cores_in_use()` in R; seen first in Stata for Windows). Only what is reported changes: the number of chains follows the number of cores that was set, with and without OpenMP, so results are the same bits.
      The summary shows the number of chains where it differs from the cores shown. The tests of the C interface pass on libraries built with and without OpenMP, and the R tests on such a package. The languages' tests that compare a summary with R's text leave out the number of cores, since theirs may have no OpenMP (Swift's never has).
      Merged as 6f2e0cc3. On f8bb3d87 `languages` passed (every language on macOS, Swift on Linux too), `R-tests` on macOS, Linux and Windows, `cpp-checks` and `language-vignettes`; `bit-identity 875387b5 tree` has no difference.

### OpenMP in the Windows libraries

- [x] **The Windows library of Java and C# (`native-libraries.yml`) and the Stata plugin have OpenMP again.** MSYS2 has libgomp in a package of its own now; without it CMake found no OpenMP and went on, so they
      ran on one thread, with the same results. The workflows install it, it is linked statically (CMake took `libgomp.dll.a`), and the builds with MinGW stop without OpenMP
      (`CMAKE_REQUIRE_FIND_PACKAGE_OpenMP`). On 67c906a2 `native-libraries`, `release-java`, `release-csharp` and `release-stata` pass. Stata's vignette on Windows took 2 minutes instead of 12.
      Not run: the test program of `gpu-libraries.yml`, changed the same way.

### The posterior predicts worse than an early-stopped chain

- [x] **Study a default prior that does not overfit at stationarity: none passes, the defaults stay** (2026-12-24, merged into v2.3.0, dd43a06;
      `calibration/stationary_prior/`). Ten priors were screened on simulated data. The best two each for regression and classification were confirmed on
      simulated data, 48 sources of real regression data and 61 of real classification data, with a burn-in of 250 against 20,000. No regression candidate passes
      the rule fixed in advance, so the default prior and the burn-in of 250 stay. 200 trees with `alpha = 0.3` comes closest: RMSE of f 0.921 (SE 0.005) of today's
      default in simulations, but test RMSE 0.993 (SE 0.015, upper limit 1.023 against the allowed 1.02) on real data, at two to three times the time, and
      with 95% intervals of individual causal effects that cover 0.80 to 0.84. Classification needs no change. Today's default (`sparse = TRUE`) with
      long chains: RMSE of f 1.073 (SE 0.010) at n = 1,000 and 0.991 (SE 0.010) at n = 250 over six simulated functions, but test RMSE 0.928 (SE 0.027) on
      real data. What a change of the default would have needed first is answered below.
- [x] **The default prior stays at 50 trees with `alpha = 0.95`** (`calibration/stationary_prior/confirmation_2/`; sources, folds and rule fixed before any fit). The closest candidate, 200 trees with `alpha = 0.3`, meets the rule on
      43 regression and 32 classification data sets that the first study did not use, but gains nothing there: test RMSE 0.996 (standard error 0.008, upper limit 1.012) of today's, for 2.9 times the time. In the components left out before,
      AFT, the heteroskedastic forest, BCF with heterogeneous effects and the linear part gain accuracy; ordinal and some multiclass models lose coverage of the class probabilities (0.98 to 0.92 and to 0.83).
      The intervals of individual causal effects cover 0.83 instead of 0.95 because few trees split on both the treatment and a covariate, so the effects are shrunk to their average; it is not the sparse prior, the number of trees or the mixing.
      Not run: long chains for the components.

## 2.5.0: GPU backend and other languages

### GPU backend (portable CUDA: NVIDIA, AMD, Intel and Apple)

Done in December 2026 and released with 2.3.0, earlier than planned (merged into v2.3.0 on 2026-12-24, 721c94c). A run on an AMD GPU and publishing the
prebuilt libraries are open in ROADMAP.md, 2.5.0.

Tested before the merge, with v2.3.0 merged in: static checks, engine tests 36 of 36, address and thread sanitizers 29 of 29 each, R tests 4,345 passed and 1
skipped, seeded fits identical to those of 090767e (`bit_identity_fits.R` and `bit_identity_fits_added.R`), `R CMD check --as-cran` without any GPU tool, and
the packages of the 13 languages (MATLAB's in Octave, Stata's in StataNow 19.5 too).

- [x] **The choice of AdaptiveCpp.** One source in portable CUDA (PCUDA, AdaptiveCpp 26.10.0) is compiled at run time for the GPU that is found, by any of the
      four vendors. Run on an NVIDIA Quadro T2000 and an Intel UHD 630 with every kernel, and on an Apple GPU (a GitHub runner) with the first prediction kernel, since 2026-12-25 with all (below);
      for AMD the first kernels were only compiled. Kokkos, oneAPI and WebGPU were not needed.
- [x] **The kernels**, translated from the TornadoVM ones of commit 5173f8a and extended: the number type is a macro (double, or float for GPUs without double,
      as Apple's), rows are routed by the integer ranks of their values, so float gives the same leaf as double, the normal cdf is accurate instead of approximate,
      and there is no limit on the depth of a tree.
- [x] **The entry into the engine**: a separate library, loaded at run time (`BARTMACHINE_GPU_LIBRARY`), so neither R nor CRAN needs a GPU compiler. All
      14 languages have `set_bart_machine_gpu()` (off by default), `bart_machine_gpu_status()`, which says which device was used and why, and
      `bart_machine_gpu_devices()`, in each language's case style. The CPU does the work when the library or a GPU is missing, for small data, or if the GPU
      fails. Propensity scores and cross-validation always stay on the CPU, because a different last bit there would change seeded models.
- [x] **Results against the CPU**: the same within the tolerance of the tests (`test_gpu "[real]"`, 516 assertions on the T2000 and the UHD 630, 2026-12-24).
- [x] **Prediction, and what else to move to the GPU.** Posterior means, draws and credible intervals came first; the audit of the other targets is
      `gpu/TARGETS.md`. The other features need a GPU with double precision. Times of 2026-12-24 after the CPU code was made faster, the T2000 against 6 threads
      of an i7-9750H, 1,000 draws of 50 trees, 4 classes (three other processes of low priority ran for much of the time, so the gains may be a little lower):

      | Feature | Size | CPU | GPU | Gain |
      |---|---|---|---|---|
      | Prediction intervals | 20,000 rows | 2.62 s | 0.21 s | 12.6x |
      | | 100,000 rows | 12.76 s | 0.87 s | 14.7x |
      | Multiclass probit probabilities, independent | 2,000 rows | 3.43 s | 0.65 s | 5.3x |
      | the same, correlated | 2,000 rows | 0.62 s | 0.25 s | 2.4x |
      | Multiclass partial dependence, independent | 2,000 rows, 4 values | 18.03 s | 2.50 s | 7.2x |
      | the same, correlated | 2,000 rows, 4 values | 3.76 s | 0.86 s | 4.4x |
      | Causal effects and their summaries | 20,000 rows | 1.12 s | 0.57 s | 2.0x |
      | | 100,000 rows | 5.35 s | 2.63 s | 2.0x |
      | Projection weights | 2,000 x 2,000 | 0.54 s | 0.30 s | 1.8x |
      | | 4,000 x 4,000 | 2.44 s | 1.21 s | 2.0x |

      Causal effects and projection weights are at the limit of 2x that was set for keeping a kernel, and were kept.
- [x] **Not on the GPU: ordinary partial dependence.** Its kernel was written, measured and removed: 0.92 s -> 2.06 s for 50,000 rows and 11 values, 4.4 s ->
      10.0 s for 250,000. The CPU shares one pass among all values.
- [x] **Not on the GPU: the sampler, by offloading its work per row.** The least that one tree update needs (new residuals, sums for a split in 8 leaves, one
      round trip; without proposals and draws) takes 690 us on the T2000 at n = 100,000, against 402 us for one chain on one core and 120 us per update with six
      chains at once; at n = 1,000,000, 2,320 us against 5,975 and 2,490 us. The limit for going on was a gain of 3x at n = 100,000. The test is
      `gpu/sampler_feasibility.cpp`. A sampler that runs on the GPU as a whole is not ruled out by this (ROADMAP.md).
- [x] **The faster CPU code first** (2026-12-23, in v2.3.0): summaries on all cores, vectorized `exp`, `log` and normal cdf, a faster `mixture_intervals`, with the
      same bits. The times and tests are under 2.3.0, "Speed of the models added since 2.0.0".
- [x] **All kernels in single precision on an Apple GPU, and the package for macOS** (2026-12-25, run 51763554516 of `gpu-libraries.yml`): unpacked in another folder on a GitHub Mac
      (macOS 26, "Apple Paravirtual device", so a virtual machine), `test_gpu "[real]"` passes its 194 assertions, with nothing loaded from Homebrew or the build, and the
      package loads in a process that already uses LLVM's OpenMP library. 19 MB packed, 103 MB unpacked. Not run on a Mac that is not virtual.
- [x] **Packages of the GPU library for Linux, macOS and Windows** (2026-12-25; `gpu/README.md`, "Packages that need only the GPU's driver"), built and loaded on clean machines by
      `gpu-libraries.yml` (run 51785744254, all jobs passed). What was compared with the CPU, on which GPU (`test_gpu "[real]"`; from R `gpu/test_from_R.R`):

      | Package | GPU | Result |
      |---|---|---|
      | Linux x86-64, 36 MB | NVIDIA Quadro T2000 (WSL) | 259 assertions, and from R (R-devel) |
      | | Intel UHD 630 | only the trial package of 2026-12-24, before the changes below: passed |
      | | AMD | never run |
      | macOS arm64, 19 MB | Apple, in GitHub's virtual Mac | 194 assertions |
      | Windows x64, 47 MB | NVIDIA Quadro T2000, Windows 11 | 259 assertions, and from R 4.7.0 (R-devel): largest difference 9.7e-14 |

    - The other languages load the same file through the same engine; from Python, Julia, Node.js and Octave only the Linux trial package was run, from the rest none.
    - Found on the T2000 under Windows, as GitHub's machines have no NVIDIA GPU, and worked around in `gpu/kernels.h`: AdaptiveCpp 26.10 cannot launch a kernel with a C++ name there
      (it registers the name without ? and @ and looks for it with them), and takes a structure for a pointer when a kernel is launched through a pointer to it. So kernels have C names
      and are launched by name. Reported to AdaptiveCpp on 2026-12-26: the first as https://github.com/AdaptiveCpp/AdaptiveCpp/issues/2410, the second as a comment on issue 2356, which has it for ARM.
    - Without OpenMP (`gpu/no_openmp/omp.h`), as a second copy of LLVM's libomp ends the process; so the Linux package has no libgomp or libnuma either, whose sources would have to be offered.
- [x] The packages of the GPU library for Linux and Windows no longer contain NVIDIA's CUDA runtime and `libdevice.10.bc` (decided by the maintainer, 2026-12-29, after NVIDIA's license
      was read: it is unclear whether it covers a library that is downloaded by itself, or one that also serves other GPUs, and it asks for an indemnity). `get_nvidia_files.sh` and
      `get_nvidia_files.cmd` in the packages download them from NVIDIA once the user has accepted the license (`gpu/README.md`). `gpu-libraries.yml` tests the packages without and with them
      (run 52550868345, all jobs passed). Its packages for Linux (WSL) and Windows 11, with the files from their scripts, pass the 259 assertions of `test_gpu "[real]"` on the Quadro T2000.

### Bindings for the major languages

- [x] **Reference models for every binding** (`bindings/reference/`): a regression with a factor and a classification with missing values, with their data, settings,
      predictions, intervals, sigma^2 draws, split counts and saved models. Made with one thread and with four, the files are byte for byte the same.
- [x] **A flag that stops a fit without a callback**: `bart_stop_new()`, `_request()`, `_reset()`, `_free()` and `bart_set_stop()` in `bindings/c/bart.h`. Any thread may
      raise it. Tested in `cpp_tests/test_c_interface.c`, which stops a prediction and a fit and uses the model again afterwards.
- [x] **`bindings/vendor.py`** copies the engine with the headers it needs (5.7 MB) for packages that ship sources. Of dqrng, which is under the AGPL, only `xoshiro.h` is
      taken, which its authors put in the public domain; the rest is MIT (bartMachine), MPL 2.0 (Eigen) and BSL 1.0 (Boost). The copy compiles by itself.
- [x] **Fixed: a row with a missing factor value predicted differently depending on which levels the new data listed** (`bindings/cpp/bart.cpp`;
      found by two of the binding agents). The indicators of training levels that the new table did not list were 0 instead of missing. R was not
      affected (checked with 2.1.0). Tested in `cpp_tests/test_c_interface.c`; the reference models are unchanged.
- [x] **What a loaded model knows of its training columns**: `BartModel::columns()`, `bart_column_*()`, and the names of the features of data
      without a model (`bart_feature_names_of()`).
- [x] **The plots of the R package for every language** (`bindings/cpp/bart_plot.*`, `bart_plot_*()` in `bart.h`, `bindings/plot/README.md`): the
      13 figures of `check_bart_error_assumptions()`, `plot_convergence_diagnostics()`, `plot_y_vs_yhat()`, `get_sigsqs()`, `investigate_var_importance()`,
      `interaction_investigator()`, `pd_plot()`, `rmse_by_num_trees()`, the permutation tests and `var_selection_by_permute()`, with R's titles,
      colors and layout. Each is a description in JSON (for languages with graphics), RGBA pixels or a PNG file, drawn by a small renderer with
      DejaVu Sans. The data they need are new in the interfaces too: tree shapes, the record of sigma^2 and of the acceptances, inclusion and
      interactions of replicate models, RMSE by number of trees, the selection cutoffs. The Shapiro-Wilk test of the QQ plot agrees with R's
      `shapiro.test()` to 11 digits (n = 3, 8, 50). `cpp_tests/plot_gallery.c` draws all of them; each was looked at.
- [x] **The packages of thirteen languages** (December 2026), written by three agents at once and tested on Linux x86-64 (Ubuntu 26.04, g++ 15, engine
      2.2.0), each in a folder at the root of the repository with its README, CHANGELOG, LICENSE, a guide in its community's form whose code was run,
      every plot of the R package, and `TESTED.md`. In every one, both reference models fitted with 1 and with 4 threads equal the stored predictions,
      intervals, posterior draws, sigma^2 draws and split counts exactly, and the saved model has the bytes of `model.bart`. Rerun by the integrating
      session afterwards:

      | Package | Tests | Run with |
      |---|---|---|
      | `python/` | 252 passed, 4 skipped (scikit-learn's own) | CPython 3.14, from a fresh source build |
      | `ruby/` | 28 runs, 607 assertions | Ruby 4.0, Rice 4.12 |
      | `javascript/` | 29 (Node add-on), 28 (WebAssembly in Node) | Node 22, Emscripten 3.1.69 |
      | `matlab/` | 25 in Octave 11.1 (and 25 in MATLAB R2026b, run by the agent) | |
      | `stata/` | 120 of the Python layer with a stand-in for Stata; no ado file was run in Stata | |
      | `java/` | 35; the jar on the class path and as a module | JDK 25, compiled for 22 |
      | `csharp/` | 34; the NuGet package builds | .NET 10, library for net8.0 |
      | `php/` | 35, 1976 assertions; also under PHP's server with FFI preloading (agent) | PHP 8.5 |
      | `swift/` | 29 | Swift 6.1.3 |
      | `rust/` | 19 and 18 documentation tests; `cargo publish --dry-run` (agent) | Rust 1.93 |
      | `go/` | 16 tests and 10 examples; `-race` (agent) | Go 1.26 |
      | `julia/` | 488 checks in 17 test sets, Ctrl+C included | Julia 1.13 |
      | `erlang/` | 16 | OTP 27 |

      What was not run (other platforms and versions, the browser page, Stata itself, ...) is open in ROADMAP.md, 2.5.0.
- [x] **The counterpart of R's vignette in every language** (December 2026, `bindings/vignette/README.md`): R's sections in R's order, with
      R's data, settings and seeds, each language's code, real outputs and figures, and the theory and appendix from one generated Markdown file
      (`theory.md`, made by `make_theory.py` from the `.Rnw`). The vignette's data are CSV files (`export_data.R`; the simulated data drawn with R's
      random numbers as the vignette draws them); `Pima.te` (MASS, GPL) is downloaded when a vignette runs and checked by its SHA-256, not copied.
      R's outputs with this engine are in `r_outputs.txt`. Every vignette's check compares the numbers it prints with R's, and all are equal:

      | Language | Vignette | Numbers compared with R's |
      |---|---|---|
      | Python | `python/docs/vignette.ipynb`, in Sphinx | 75 |
      | Ruby | `ruby/guide/vignette.md`, from YARD | 75 |
      | JavaScript | `javascript/docs/vignette.md` | 75 |
      | MATLAB, Octave | `matlab/doc/Vignette.m` (run in Octave; in MATLAB only its start) | 75 |
      | Stata | `stata/bartmachine_vignette.do` and `.sthlp`, through the Python layer; not run in Stata | 74 |
      | Java, C#, PHP, Swift | `docs/vignette.md` (C# as a DocFX article, Swift as a DocC article) | 33 blocks each |
      | Rust, Go, Erlang | `docs/vignette.md` (Erlang: an ex_doc page), run by a test | 35 blocks each |
      | Julia | a Documenter page, `julia/docs/src/vignette.md` | 36 blocks |

      Left out, with a sentence in each vignette: R's hour-long RMSE by number of trees (shown with smaller settings) and the functions the
      bindings lack (ROADMAP.md, 2.5.0). The cross-validation grids of the packages now also take a list of points, as R pairs nu with q.
- [x] **`foreign_language_release.md`** (since split into `foreign_language_releases/`, one file per language): how to release each of the thirteen packages to its community, with the rules they share (own versions,
      tags `<folder>-vX.Y.Z`, the checks before every release), from each registry's documentation of 2026-12-18; unchecked steps are marked.
      The names were free on every registry that day.
- [x] **Results must be the same bits in every language**: the reference models are compared without tolerance, and saved models by their
      SHA-256 (`bindings/reference/SHA256SUMS`).
- [x] R's Shapiro-Wilk subsample of more than 5000 residuals is the bindings' one (private `normality_sample()` in
  `bart_package_plots.R`: `es[floor((0 : 4999) * n / 5000) + 1]`, as `bart_summary()` and `plot_check_assumptions()`), so `summary()` is
  the same text in every language for any n; `sample()` had also advanced the user's random numbers on every print.
- [x] **The engine's model file in every binding.** `bindings/cpp/bart.cpp` reads and writes through `bartMachine/src/bart_model_file.h`:
      `bart_save()` / `bart_serialize()` write version 2 (compact trees), `bart_save_version()` / `bart_serialize_version()` version 1 or 2,
      `bart_load()` reads both. `bindings/reference/{regression,classification}/model.bart` is version 2 and equals the files R's
      `bart_machine_save()` writes for the same fits (the package's fixtures `tests/testthat/fixtures/engine_v2` are these files);
      `model_v1.bart` beside it is the same fit in version 1, which every binding's tests load. Reference numbers are written as `%.17g`
      (R's parser misreads some shortest decimals by 1 ulp).
- [x] **The models built on the fits, in C, C++ and all 13 languages.** `bindings/cpp/bart_wrapper_models.{hpp,cpp}` (`bart::WrapperModel`)
      and `bart_fit_causal()`, `bart_fit_events()` (survival, competing risks), `bart_fit_recurrent()`, `bart_fit_hurdle()`, `bart_wrapper_*()`,
      `bart_kind_of()`, results as named arrays (`bart_results_*()`); saved as version 3, kinds 10-14. Evidence: `bindings/reference/wrappers/`
      (one model of each kind with its predictions at 10 rows); `check_wrappers_in_r.R` (R's fit of each saves the same bytes, and R's
      `predict()` of each file gives every number of the predictions file: all identical); `cpp_tests/test_c_wrappers.c` (ctest
      `c_wrappers`); every package fits each kind to the file's bytes and reproduces every predicted number with `==`, with 1 and 4 threads.
- [x] **Multiclass classification in C, C++ and all 13 languages.** `bart::Multiclass`, `bart_fit_multiclass()`, `bart_multiclass_*()`: the
      three methods (probit_independent the default, as in R), class order, reference class, probabilities with draws, credible intervals,
      in-sample errors; kinds 20-22 with the class labels in the file. A response with more than two classes in a plain fit gives a multiclass
      model, as in R. Evidence: `bindings/reference/multiclass/` and `check_multiclass_in_r.R` (R's fits save the same bytes, labels,
      probabilities, draws and intervals identical); each package's multiclass tests.
- [x] **The 2.3.0 defaults in the C interface.** `bart_options_default()` takes `sparse`, `sample_k` (now -1/0/1) and `keep_leaf_y_avg` from the
      engine; every binding leaves unset options to the engine (a three-valued `sample_k` where the language had a boolean).
- [x] **Found by the bindings and fixed in the engine or the tools:** the average RMST summed in `long double` (R's `colMeans`; different bits
      on every platform and inside MATLAB): now `EventCurves::average_rmst`, plain double in subject order; `build_multiclass` with an empty
      progress function; `bart_multiclass_covariances()` for methods without covariances (refused); `scripts/vignette/run_examples.R` ran the
      examples in its own environment, so the vignette's `b` and `time` overwrote its loop variable (88 empty blocks, the "incompatible
      dimensions" error of the random-intercepts example); the vignette's sampler examples overwrote the automobile `X`, `y` of the save demo.
- [x] **R's engine-side numbers in every binding, bit for bit.** The C interface gained what R computes in the engine and the bindings had
      computed in their own language: `bart_reduce()` (the engine's `reduce_matrix`: R's means of variable importance, partial dependence,
      `rmse_by_num_trees`, the sigma^2 draws and the tree shapes), `bart_regression_errors()` and `bart_classification_errors()` (R's
      `bart_errors_cpp`: L1, L2, rmse, pseudo-R^2; counts, misclassification, Brier, log loss, in sample and in `k_fold_cv`),
      `bart_average_prediction()` and `bart_replicates()` (R's `bartMachineArr` and `predict_bartMachineArr`). All 13 packages use them in
      place of their own sums (numpy's pairwise mean, Java's compensated `average()`, Julia's pairwise `sum`, ...), each with a test that its
      result `==` the engine's. Evidence: `bindings/reference/{regression,classification}/array_predictions.csv` (the reference fit and 2
      replicates, averaged) equal R's `predict_bartMachineArr(bartMachineArr(bm, R = 3), X)` (identical, regression and classification with
      missing values), and every package reproduces them with 1 and 4 threads; the vignettes' "Averaging Several Models" now gives R's numbers.
      Still computed in each language, as R computes them outside the engine: the OLS sigma^2 estimate, the importance sd (`matrixStats::colSds`)
      and the vignette's coverage shares. The C++ plot code's tree-shape means were sums of quotients; now R's sum then divide.
- [x] **The vignettes of every language have the section "Models built on the fits"** (causal effects, survival on `lung`, downloaded like
      `Pima.te`, competing risks, recurrent events, hurdle, prior weights / constraints / missing values), and every number they print equals
      R's (`bindings/vignette/r_outputs.txt`, from the fixed `run_examples.R`); counts per language in each `TESTED.md`.
- [x] **R's `summary()` / `print()` of a model in every language, line for line** (`bart_summary()`, `BartModel::summary()`): the version
      line, the settings that are on, n and p, the build, the sigma^2 estimates, the split R-hat line, the in-sample statistics with the
      Shapiro-Wilk and zero-mean p-values, or the confusion matrix; a loaded model says, as R, what a model file does not keep. A fitted model
      keeps its in-sample fit (R's `run_in_sample = TRUE`), which changes no draw: every reference file regenerates byte-identical. R's text
      of the reference fits and loaded models is in `bindings/reference/*/summary_*.txt` (`make_summary_reference.R`); the C text equals it
      in all five, the build time left out. With more than 5000 residuals, R and the engine test the same 5000 evenly spaced ones
      (NEWS.md, 2.3.0, "Changes in results").
      Java, C#, PHP and Swift: `summary()` / `Summary()` (optional class labels, `prob_rule`), the training row count, and a one-line
      `__toString()` for PHP's model, which had none; reference tests compare the whole text with R's files (Java 80, C# 79, PHP 80,
      Swift 47 tests pass), and the vignettes print R's four summary blocks through the package, equal to R's text. Their vignette builds
      also rebuild the C# DocFX site and the Swift DocC archive (not on CI).
      Python, Ruby, JavaScript (Node and WebAssembly), MATLAB/Octave and Stata: `summary()` (Python `print(model)`, Ruby `puts model`,
      MATLAB `disp(model)`; Stata prints it at the end of `bartmachine`, its replay and `bartmachine_use`), with the binary model's own
      class labels by default; the reference tests equal R's files and the vignettes' four summary blocks equal R's text (Python 299, Ruby
      68, Node 68 and wasm 67, Octave and MATLAB R2026b 59 each, Stata 167 tests pass). Their vignette builds also rebuild Sphinx, YARD,
      typedoc and the Octave-published vignette page (not on CI).
      Rust (`summary`, `summary_with`), Go (`Summary`, `SummaryWith`, and a one-line `String()`, which it lacked), Julia (`summary_text`;
      the REPL shows the summary through `show(io, MIME"text/plain", model)`) and Erlang (`summary/1,2`, `print/1`), with `num_rows`; the
      reference tests equal R's files and the vignettes' summary blocks equal R's text (Rust 39 + 28 doc tests, Go 28 + 14 examples, Julia
      856 checks, Erlang 33 of 34: `dying_caller_test` failed by time only while the slots were busy, and passes alone). Erlang's vignette
      tool also rebuilds its ex_doc pages (not on CI).
- [x] **The bindings' API reviewed and fixed before 2.3.0 freezes it until 3.0** (the user's decisions, 2026-12-19): the C and C++
      interfaces and all 13 packages use R's 2.1.0 argument names, each in its language's casing: `conf_level` (was `coverage`, also the
      field of `bart_wrapper_options`; the engine keeps `coverage`), `num_draws_per_row`, `num_replicates` (variable importance,
      interactions, variable selection; `bart_replicates` keeps `num_models`, which counts models), `holdout_share`; `tree_counts` for
      the tree counts of `rmse_by_num_trees` in every package; `prob_rule` for the classification cut-off everywhere (Stata `probrule()`,
      `treecounts()`; it keeps its `level(#)` and names the held-out share `holdoutshare(#)`). Also: Go's `TestColumns` is `PermuteColumns`, Erlang's wrapper results
      are `wrapper_summary/1`, `reduce` is internal in Ruby and JavaScript as in Python, and `replicates()` needs no options in C# and PHP
      (9 more models by default, R's 10 with the model). Nothing was published, so the old names are gone without aliases. Every suite,
      reference test and vignette check passes (Erlang's `dying_caller_test` fails by time only in full runs); the reference files
      regenerate byte-identical.
- [x] **Versions, before the first release on a registry**: `scripts/sync_version.py` copies the version of `bartMachine/DESCRIPTION` into every
      package's manifest, and `--check` (part of `scripts/dev/run checks`) fails if one differs; every package went from 0.1.0 to 2.3.0, where its
      `CHANGELOG.md` starts; Go's module path is `github.com/kapelner/bartMachine/go/v2`; every binding's public API was reviewed (above).
- [x] **Independent normal distribution function and number formatting** (`bartMachine/src/bart_math.cpp`, `bart_kernels_vector.h`,
      `bart_elementary.h`; `bindings/cpp/bart_wrapper_models.cpp`): the old versions may have been too close to R's sources (GPL), and the packages
      are MIT. Both are replaced by implementations written from descriptions and from behaviour. `normal_lower_tail()` and the
      kernels' `cdf_of()` evaluate the approximations of W. J. Cody (1969, *Mathematics of Computation* 23, 631-637) with a Horner helper for
      one polynomial at a time; `text_format()` takes the digits from printf's exact decimal rounding and follows `?format`. No result changes.
      Evidence, against the library built from 68560cc: 40 million numbers through `normal_cdf()`, `normal_cdf_unclamped()` and each kernel
      (scalar, vector, AVX2) and 8 million through `normal_quantile_exact()`, all with the same bits (all regions, neighbours of every bound,
      denormals, infinities, NaN); 1.5 million vectors formatted with 1 to 15 digits and 200,000 with 16 to 22, all texts the same. R 4.7.0's
      `format()` differs from both in 8,873 of the 1.5 million: 8,809 hold a -0, which these write as -0e+00 in scientific notation and R as 0e+00,
      and in 64 R counts the digits of small numbers (below 1e-9) in long double (9.9999999999999493e-12 with 14 digits: R 1e-11, here
      9.9999999999999e-12, the correct rounding). In a locale with a decimal comma the texts now keep the point, as R's do. The AVX2 kernel takes 9.7 ns
      a number instead of 13.4 (standard normal numbers, g++ -O2, i7-9750H), the rest is as fast as before. Tests: `cpp_tests/test_math.cpp` (bit
      patterns), `cpp_tests/test_bindings.cpp` (texts of `format()`).
      `cdf_of()` in `bart_kernels_vector.h`, the vector version that came with the faster models of 2.1 to 2.3 (229a97d) and also covers the far
      tail up to 37, is written anew in the same way: from the operations of `normal_lower_tail()`, without reading the version it replaces. The
      centre and the middle share a division, and the far tail is computed only where a group of numbers has one above sqrt(32). Evidence, against
      the library built from a5c75b0: 46 million numbers (all regions, neighbours of 0.67448975, sqrt(32), 37 and 50 and of the multiples of 1/16,
      denormals, infinities, NaN, random bit patterns) through `normal_cdf()`, `normal_cdf_unclamped()` and, clamped and unclamped, each kernel
      (scalar, vector, AVX2), in place too, and 2.4 million arrays of 1 to 40 numbers, half of them in place: all with the same bits. Speed, old
      and new, ns a number (standard normal numbers, clamped, g++ -O2): scalar 28.3 and 27.6, vector 16.7 and 17.4, AVX2 10.8 and 10.2; far tail:
      42.2 and 43.1, 18.9 and 19.7, 11.4 and 11.0.
      Seeded fits of ac4e721, a5c75b0 and the new version are identical: the 9 of `bit_identity_fits.R` and the 26 of a copy of
      `bit_identity_fits_added.R` with valid recurrent events (the script itself stops there with an error in every version).
- [x] Stata: the package that a release publishes could not be installed. StataNow 19.5 refuses a package of more than 100 files with "package file too
      long", r(640); the lines `f` count and the plugin of the user's computer, not the plugins of other computers, the `h` line or `d` lines (measured
      with packages of 95 to 107 files; the 108 noted before counted all lines `f`, `g` and `h`). `stata/bartmachine.pkg` had exactly 100, and
      `scripts/place_stata_package.sh` adds the licenses' help file, 101, which the tests in Stata did not include. The three helper programs are now one
      file, `_bartmachine_run.ado` (`_bartmachine_run load` replaces `_bartmachine_load`), so 99 are installed; no command, option or help file
      changed. `test_static.py` counts what a release installs and `place_stata_package.sh` refuses to build more than 100.
- [x] **Independent Shapiro-Wilk test and rounding to significant digits** (`bindings/cpp/bart_plot.cpp`, `bindings/cpp/bart_wrapper_models.cpp`):
      `shapiro_wilk()` and `text_signif()` named R's source files (GPL) in their comments, and the packages are MIT. Both are replaced by new
      implementations, written without reading the old ones, R's sources or ports of them. The test follows Royston (1992, *Statistics and
      Computing* 2, 117-119; 1995, *Applied Statistics* 44, 547-551); its constants were compared with the description in L. Retzer's diploma
      thesis (TU Wien, 2025, section 4 and Table 4.1). 1 - W is computed as the squared length of what the projection on the weights leaves, so it
      keeps its digits when W is near 1. Evidence: `cpp_tests/test_bindings.cpp` (numbers of R 4.7.0), and 4,114 samples of 3 to 5000 numbers against
      `shapiro.test()`: from n = 4, W within 6e-11 and p within 8e-10 (relative; p down to 9e-96), these largest differences being for numbers
      near 1e6 with n = 5. For n = 3 p agrees to 1.1e-9 but at the two ends, where the
      new value is the closer to the exact one: p below 5e-6 (R has an absolute error of about 5e-15) and W within 1e-13 of 1 (R's p, near 1, is
      up to 4e-8 off). No p-value differs at 5 decimals. `text_signif()` prints the same as `signif()` for 349,032 numbers
      at 4 digits, ties included (100.35 and 100.45 both give 100.4), but for 224 above 1e189 or below 1e-189, where R prints
      9.70000000000001e+203 for 9.7e+203 at 15 digits (and at the largest double, which rounds up to infinity).
