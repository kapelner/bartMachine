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
      when a predictor has fewer than 100, as all of r_cpu's do; stochtree; both forests) are all worse than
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
