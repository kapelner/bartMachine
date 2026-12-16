# bartMachine finished roadmap items

Roadmap items that are done, moved here from ROADMAP.md. They keep the release and section headings they had there.

| Version | Item | Keeps the core assumption? | Effort | Risk |
|---|---|---|---|---|
| 1.4.5 | `loss_function` for bartMachineCV (done) | Yes | Done | Low |
| 1.4.5 | Over-dispersed starting trees, the `dispersed_starts` option (done) | Yes; only the chains' starting state changes | Done | Low |
| 1.4.5 | Direct normal and gamma draws instead of the pre-drawn tables; deprecate `num_rand_samps_in_library` (done; the calibration rerun is still open) | Yes; draws change | Done | Low |
| 1.4.5 | Loading models saved by earlier releases: fixed `serialVersionUID`s and a lenient loader for 1.3.4-1.4.3 (done) | Yes, no engine change | Done | Low |
| 1.4.5 | Per-model random numbers and seeded permutation / CV builds (done) | Yes; seeded results of those builds change | Done | Low |
| 1.4.5 | `num_chains`: number of chains independent of the number of cores (done) | Yes, no model change | Done | Low |
| 1.4.5 | Per-commit speed benchmark in CI (done) | Yes, no engine change | Done | Low |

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

#### Calibration

- [x] **Simulation-based calibration: are the pre-drawn tables the cause of the U-shaped rank histogram?** No.
      Rerun on 2026-12-16 with 1500 replicates per arm (same driver and seeds as `run_sbc()`: n = 250, 50 test
      points, 200 trees, 4 chains, 250 burn-in, 1000 draws). Direct draws and a 1,000,000-value table give the same
      histogram as the 10,000-value tables (difference in the edge share between tables and direct draws -0.0011,
      95% CI -0.0031 to +0.0009; homogeneity test p = 0.99; coverage differs by 0.0004). The tables account for at
      most about 8% of the excess. Driver, analysis, raw results and the direct-draw patch:
      `calibration/sbc_tables_vs_direct/`. The rest of the SBC item (the U-shape itself and the overconfident
      sigma^2 intervals) is still open in ROADMAP.md.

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

### Loading models saved by earlier releases

- [x] Every serialized class has a fixed `serialVersionUID` equal to its 1.4.4 value, so models saved by 1.4.4 load
      and future field additions do not break loading. Done in 1.4.5, with a 1.4.4 fixture test.
- [x] A lenient loader reads models saved by 1.3.4-1.4.3 by rewriting the class IDs, with an allow-list of fields
      that may take defaults, a refusal of 1.4 / 1.4.1 classification models (fit wrongly by those releases, fixed
      in 1.4.1.1) and a self-check against the saved training fit. Tested on models saved by all 13 releases from
      1.3.4 to 1.4.4.1: regression predictions match to 2.5e-14; probabilities match to 3e-8 for 1.3.x (their normal
      CDF was less accurate) and exactly from 1.4.1.1 on.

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

### Over-dispersed starting trees

- [x] An option (off by default, so results are bit-identical when off) that starts each chain from trees drawn
      from the tree prior (split with probability alpha (1 + depth)^-beta, split variables from `cov_prior_vec`, split
      values as in the grow step, and leaves drawn from their prior), so that chains start in different places.
      Done in 1.4.5 as `dispersed_starts = FALSE`.
- [x] Results must stay reproducible with a seed and the same for any number of cores when `num_chains` is set:
      draw the starting trees from each chain's own generator.
