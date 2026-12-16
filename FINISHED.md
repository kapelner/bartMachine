# bartMachine finished roadmap items

Roadmap items that are done, moved here from ROADMAP.md. They keep the release and section headings they had there.

| Version | Item | Keeps the core assumption? | Effort | Risk |
|---|---|---|---|---|
| 1.4.5 | `loss_function` for bartMachineCV (done) | Yes | Done | Low |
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

- [x] **sim-highdim (p = 300):** prediction intervals still over-cover (0.98 at n = 250, 0.97 at n = 1000), as for
      every package. The credible intervals for f that under-covered at n = 1000 with 50 trees (0.895) now cover
      0.955. Test a longer burn-in and the DART prior (2.3.0) for the over-coverage.
      In the study of commit 882978d: 0.979 (n = 250) and 0.971 (n = 1000). Investigated; the fix to try is tracked
      with the DART prior (2.3.0), together with a longer burn-in.
- [x] **sim-linear:** prediction intervals cover 0.943 at both n, statistically below 0.95 (it passes the gate,
      which also requires the mean to be below 0.93), while credible intervals for f cover 0.996-0.998. The trees
      approximate a linear signal by steps, so sigma absorbs part of the error; check whether the linear part (2.3.0)
      fixes both.
      In the study of commit 882978d: 0.943 and 0.944, credible intervals 0.997. Investigated; tracked with the linear
      part (2.3.0).
- [x] **sim-hetero:** as expected from one sigma, prediction intervals over-cover where the noise is low (0.99-1.00)
      and under-cover where it is high (0.86). Heteroskedastic BART (2.5.0) is the fix. Investigated; tracked there.

#### Missing data

- [x] **Only one dataset (Boston, with missingness added) tested the missing-data handling.** bench-missing now also has
      MNAR missingness (r_boston MNAR_self and MNAR_y; r_concretedata and r_ozone MNAR_self) and datasets with real
      missing values from R's base and recommended packages and a bartMachine import, no download (r_airquality,
      r_pbc, r_imports85, and c_pima_tr2 for classification), with `rel_brier_missing_handling` /
      `rel_log_loss_missing_handling` for classification. Done in 1.4.5 (commit 278636f); results come from the next
      calibration run.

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
      simulation evidence and also mention more trees. Defaults unchanged; whether to change them stays with the 2.4.0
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

### Over-dispersed starting trees

- [x] An option (off by default, so results are bit-identical when off) that starts each chain from trees drawn
      from the tree prior (split with probability alpha (1 + depth)^-beta, split variables from `cov_prior_vec`, split
      values as in the grow step, and leaves drawn from their prior), so that chains start in different places.
      Done in 1.4.5 as `dispersed_starts = FALSE`.
- [x] Results must stay reproducible with a seed and the same for any number of cores when `num_chains` is set:
      draw the starting trees from each chain's own generator.
