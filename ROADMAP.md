# bartMachine roadmap

Planned work, grouped by the release it is planned for. The items came from three sources: the 1.4.4 calibration
study (where bartMachine was slower or less accurate than the other packages), the BART-related packages on CRAN
that fit models or answer questions bartMachine cannot, and the BART methods literature since Chipman, George and
McCulloch (2010). Package descriptions come from their CRAN listings and published methods, not from reading their
code; literature descriptions come from the papers' abstracts and general knowledge of the methods, not from
reimplementing them. Full citations with DOIs are in "References" at the end of this file.

The engine is ported from Java to C++ (2.0.0) right after the 1.4.5 investigations, so that every later feature is
written once, in C++, and then most of the R code moves into C++ too (2.1.0), leaving R a thin wrapper. After that,
releases are ordered by how much of the engine they touch: pure-R wrappers, then additions to the sampler that keep
its core assumption, then the changes that break it, and last a CUDA backend (3.1.0). Class and file names below are
the Java engine's; from 2.0.0 on they mean their C++ counterparts. Version numbers are a plan, not a promise; an item
moves if its investigation says so.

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
| 1.4.5 | Investigate where bartMachine is slower or less accurate (calibration study) | Yes | Ongoing | Low |
| 1.4.5 | `loss_function` for bartMachineCV (done) | Yes | Done | Low |
| 1.4.5 | Interoperability with bartMan / bartXViz | Yes, no engine change | Days | Low |
| 1.4.5 | Depth-decaying tree prior from the theory (Rockova & Saha 2019), only if a study shows a gain | Yes | Days | Low |
| 1.4.5 | Direct normal and gamma draws instead of the pre-drawn tables; deprecate `num_rand_samps_in_library` | Yes; draws change | Days | Low |
| 1.4.5 | Deprecation warnings for options 2.0.0 drops | Yes, no engine change | Days | Low |
| 1.4.5 | `bart_machine_export()`: saved Java models in a neutral file 2.0.0 can import | Yes, no engine change | 1-2 weeks | Low-medium |
| 2.0.0 | Port the Java engine to C++, called through Rcpp; drop rJava, the JVM and the GPU support | Yes, same model, new language | 2-4 weeks of porting plus validation | Medium-high |
| 2.1.0 | Move as much of the R code as possible into C++; R becomes a thin wrapper | Yes, no model change | 3-6 weeks | Medium |
| 2.2.0 | Causal-effect wrapper (as in bartCause) | Yes, pure R on existing predictions | 1-2 weeks | Low |
| 2.2.0 | Multiclass classification, sequential binary wrapper (Kindo et al. 2016) | Yes, pure R | Days | Low |
| 2.2.0 | Discrete-time survival wrapper (Sparapani et al. 2016) | Yes, pure R | 1-2 weeks | Low |
| 2.2.0 | Zero-inflated / semicontinuous / hurdle wrapper (Linero et al. 2020) | Yes, pure R | 1-2 weeks | Low |
| 2.2.0 | Competing risks and recurrent events (Sparapani et al.) | Yes, person-time expansion in R | 1-2 weeks after discrete-time survival | Low |
| 2.3.0 | Linear / mixed-effects part (as in stan4bart) | Yes, the trees are untouched | 1-2 weeks | Low |
| 2.3.0 | Sparse Dirichlet (DART) split prior (Linero 2018; as used by bartcs) | Yes, changes only how split variables are drawn | 2-3 weeks | Low-medium |
| 2.3.0 | AFT survival with censored responses | Yes, adds a data-augmentation step | 3-6 weeks | Medium |
| 2.3.0 | Ordinal responses (cumulative probit; Alam & Linero 2025) | Yes; latent variable plus cutpoints | 2-4 weeks | Low-medium |
| 2.4.0 | Warm start / grow-from-root (XBART; He & Hahn 2023) | Yes; a new tree proposal | 3-6 weeks | Medium |
| 2.4.0 | Better MH moves: rotate, perturb (Pratola 2016) | Yes | 2-4 weeks | Low-medium |
| 2.5.0 | Heteroskedastic BART (Pratola et al. 2020) | Yes; adds a second, multiplicative forest | 1-2 months | Medium |
| 2.5.0 | Bayesian causal forests (Hahn, Murray & Carvalho 2020) | Yes; a second forest whose leaves multiply the treatment | 1-2 months | Medium |
| 3.0.0 | Log-linear multinomial and count regression (Murray 2021), if the multiclass wrapper disappoints | Leaf family changes (log-linear) | 1-2 months | Medium |
| 3.0.0 | Categorical splits on level subsets (flexBART; Deshpande 2025) | Partitions stay hard; the split rule changes | 1-2 months | Medium-high |
| 3.0.0 | Soft splits (as in bartisan), research project behind an option | No, every row reaches every leaf | 2-4 months | High |
| 3.1.0 | CUDA backend, translated from the removed TornadoVM kernels (prediction first, then the sampler's per-row work) | Yes | 1-2 months | High |
| later | Possibly: a Python package over the same C++ core (not a plan) | Yes, no engine change | Weeks, if the core stays R-free | Low-medium |

"Not planned" at the end lists what was considered and left out, with the reason: smooth leaf functions, Voronoi
tessellations, monotone BART, generalized BART, nonparametric errors, density regression, multivariate responses,
changes to the ensemble structure, particle Gibbs, and the applications better served by their own packages.
Quantile BART and varying coefficients are not planned for now; they become cheap after heteroskedastic BART and the
linear part, so they are decided then.

bartMachine already has several literature extensions: missing data handled inside the trees (MIA; Kapelner &
Bleich 2015), permutation-based variable selection (Bleich et al. 2014), interaction constraints and user-given
split priors (`cov_prior_vec`). Its classification handles binary responses only; `build_bart_machine` stops on a
factor with more than two levels.

## 1.4.5: investigations and options, no change to the model

The next release. It collects what the 1.4.4 calibration study found, plus small options that leave the model
unchanged. The development version already has the first of them: `bartMachineCV()`'s `loss_function`
(Brier score by default for classification).

### Investigate datasets where bartMachine is slower or less accurate

From the calibration study on commit c7cd3b6 (run 49665150322, 2026-12-16; report in `calibration/REPORT.md`).
The settings were like for like: 200 trees (the other packages' default), 4 chains, 250 burn-in and 1000 draws for
every BART package, and on bench-missing every method gets the same mean-imputed data. Ratios are bartMachine divided
by the other package, so above 1 means bartMachine is worse. Real-data numbers are means over 10-fold
cross-validation, and the competitors ran on the first folds only, so differences under about 3% are within noise.
Each item should first check whether the gap is real (more folds or replicates), then whether it comes from a
default (number of trees, prior, burn-in) or from the engine. Where the first study (commit 50ebf78, run
49591614553, 50 trees) gave a different number, it is noted.

#### Speed

At 200 trees, bartMachine is 4-50x faster than BART, BayesTree, stochtree and flexBART, and slower than dbarts only:

Investigated on 2026-12-16 by profiling each gap against dbarts (Java Flight Recorder, phase timers, alternating runs).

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
- [ ] **Small regression datasets are about 2x dbarts.** The fixed costs suspected here are small: R preprocessing,
      the transfer to Java and the Java setup take about 50 ms, under 10% of a fit at n = 100, and the conditional
      `gc()` did not fire. The gap is per Gibbs iteration (1.3-1.6x dbarts' CPU) plus garbage collection that does
      not grow with n, which is why it closes by n = 1000:
    - [ ] Every tree is deep-cloned twice per iteration (`bartMachine_e_gibbs_base.java` SampleTree and the
          Metropolis-Hastings proposal in `bartMachine_g_mh.java`), 16% of samples. Applying a proposal in place and
          undoing it on rejection is being prototyped (bit-identity required).
    - [ ] Each leaf's sum of responses is recomputed every iteration (15%). That is inherent, since every tree sees
          new residuals each iteration (dbarts does the same); at most it can be vectorised or fused with building
          the residuals.
    - [ ] `predict`, `calc_credible_intervals` and `calc_prediction_intervals` each re-evaluate all the kept
          forests on the same data (about 60 ms at n = 100, 200 ms at n = 506). Cache the last posterior matrix in
          Java, keyed on the new data; bit-identical. Being implemented.
    - [ ] Garbage collection from keeping the kept forests as node objects: goes away with the C++ port (2.0.0),
          which stores kept trees in flat arrays.

#### Accuracy against the other BART packages

Untuned bartMachine is tied with BART, dbarts and BayesTree in most cells (ratios 0.95-1.04).

- [ ] **stochtree on classification:** its Brier score is 9-18% lower on the four letter-recognition one-vs-rest
      tasks (e.g. c_letter_M_vs_rest 0.0077 vs 0.0065) and 19% lower on c_ionosphere (0.0654 vs 0.0549); bartMachine
      is better than stochtree on 1 of 6 real classification datasets (median ratio 1.155). ranger is better still
      (median Brier ratio 1.27 against ranger, bartMachine better on 1 of 6). The letter tasks have about 4%
      positives. Compare the classification priors (the probit offset, k, the leaf scale).
- [ ] **c_ionosphere:** worse than BART, dbarts, BayesTree and stochtree (0.065 vs 0.055-0.062) and than ranger by
      20%; only flexBART is worse. pmlb_ionosphere agrees (1.21 against ranger).
- [ ] **stochtree on smooth signals, larger at 200 trees:** RMSE 17% (n = 250) and 35% (n = 1000) higher on
      sim-linear (10-13% at 50 trees), 5-8% on sim-correlated, 10-11% on sim-heavytail and sim-sparse at n = 1000,
      8% on sim-friedman n = 1000. bartMachineCV closes most of it (it is 20-48% better than untuned bartMachine on
      sim-linear), so the default prior, not the engine, is the likely cause. Compare stochtree's default leaf scale
      and sigma^2 prior with bartMachine's k = 2 and q = 0.9.
- [ ] **dbarts and BayesTree on r_treemodel_high_p (9-11%)**, while bartMachine beats BART, stochtree and flexBART
      there (0.92-0.94). On sim-highdim (p = 300) the gap of 4-7% at 50 trees is gone at 200 trees (0.99-1.03).
      Compare how split variables and split values are proposed when p is large.
- [ ] **r_cpu** (n = 209): 2.6x dbarts' RMSE, 2.1-2.3x BayesTree's and flexBART's, level with BART and 0.67x
      stochtree's. Probably noise: about 21 test points per fold, a heavy-tailed response, every package's RMSE
      varying up to 10x across folds, and the competitors run on 5 folds only. Rerun with repeated
      cross-validation, and on log(y), before reading anything into it.
- [ ] Smaller gaps to confirm or dismiss: sim-friedman n = 250 vs every package (3-5%), sim-step n = 250 vs BayesTree
      (3%) and n = 1000 vs flexBART (7%), r_friedman_hd vs stochtree and flexBART (4%), r_ankara vs every package
      (1-3%). The gaps on r_triazine, r_baseballsalary and r_compactiv against stochtree closed at 200 trees.

#### Tuning (bartMachineCV)

bartMachineCV beats every package on regression (median RMSE ratio 0.93-0.97 in the simulations, 0.98-0.99 on real
data, better in 9-12 of 14 real datasets), but not on classification.

- [ ] **Cross-validation does not help classification:** in the simulations bartMachineCV's Brier score is 0.4%
      worse than untuned bartMachine (better in 3 of 32 cells), and on real data it is level (3 of 6). The
      classification grid has 15 fits and no `nu`/`q` choice, and at n = 250 the 5 folds have 50 points each, so the
      choice is noisy. Most likely, it picks the setting by out-of-fold misclassification rate
      (`bart_package_builders.R`, the `misclassification_error` comparison), which ignores how good the probabilities
      are and ties often. Done in 1.4.5: `loss_function` now defaults to `"Brier"` (`"Log"` and
      `"misclassification"` are the alternatives). Check in the next study whether that closes the gap; if not, try
      a larger grid or repeated folds.
- [ ] **bartMachineCV's credible intervals for f under-cover at small n:** 0.913-0.938 on sim-highdim, sim-friedman
      n = 250 and sim-step n = 250, against 0.96-0.98 untuned. Check whether CV picks a small k (a weak prior) too
      often; its prediction intervals stay at 0.94-0.97.
- [ ] **sim-heavytail n = 250:** bartMachineCV is 8-16% worse than every package, its worst cell. With t(3) noise
      the folds' RMSE is dominated by outliers; check the chosen k and nu, q.

#### Accuracy against random forests (ranger / randomForest)

At 200 trees bartMachine beats ranger on 25 of 35 CTR23 tasks (median RMSE ratio 0.867; 22 of 34 at 50 trees), and
on 35 of 57 PMLB tasks (median Brier ratio 0.987; 0.970 and 38 of 57 at 50 trees, so 200 trees did slightly worse on
classification).

- [ ] **Larger regression datasets with many interactions:** ctr23_brazilian_houses (22-27%, up from 3-7% at 50
      trees), ctr23_white_wine, ctr23_red_wine, r_wine_red and ctr23_physiochemical_protein (9%),
      ctr23_superconductivity (5-6%), ctr23_QSAR_fish_toxicity (2-3%). 200 trees did not close these. Check whether
      the forests win by fitting very deep trees (near-interpolation), and try a larger k or more trees.
- [ ] **ctr23_forest_fires** (40-47% worse): the response is burned area, mostly zeros with a heavy right tail.
      Compare against a log(1 + y) fit.
- [ ] **ctr23_Moneyball** (now loads): bartMachine beats both forests (0.83-0.92) but is 4% worse than `lm`. Check
      whether the signal is close to linear.
- [ ] **r_pole** (randomForest 20% better, ranger 5%): predictors take only a few discrete values. Check whether
      split-value proposals are the cause.
- [ ] **r_treemodel_high_p:** randomForest is 2.8x better while ranger is 0.57x worse than bartMachine. First find
      out why the two forests disagree so much (randomForest's regression mtry is p/3, ranger's sqrt(p)), since that
      undermines the comparison.
- [ ] **Small PMLB classification datasets and discrete predictors:** analcatdata_creditscore (n = 100, Brier 2.4x
      ranger), irish (1.67x), analcatdata_lawsuit (1.56x), spectf (1.41x), monk2 (1.30x), chess and kr_vs_kp (1.25x),
      glass2 and prnn_crabs (1.23x), dis (1.18x). In 22 of 57 PMLB tasks ranger has the lower Brier score. Look for a
      pattern: small n, many binary or discrete predictors (chess, kr_vs_kp, monk2, irish), strong class imbalance.

#### Calibration

Every well-specified simulation passes the coverage gate; prediction intervals cover 0.943-0.957 except sim-highdim.

- [ ] **sim-highdim (p = 300):** prediction intervals still over-cover (0.98 at n = 250, 0.97 at n = 1000), as for
      every package. The credible intervals for f that under-covered at n = 1000 with 50 trees (0.895) now cover
      0.955. Test a longer burn-in and the DART prior (2.3.0) for the over-coverage.
- [ ] **sim-linear:** prediction intervals cover 0.943 at both n, statistically below 0.95 (it passes the gate,
      which also requires the mean to be below 0.93), while credible intervals for f cover 0.996-0.998. The trees
      approximate a linear signal by steps, so sigma absorbs part of the error; check whether the linear part (2.3.0)
      fixes both.
- [ ] **Simulation-based calibration:** the study's 100 replicates gave a mildly U-shaped rank histogram (edge bins
      571 and 543 against about 500, chi-square p = 0.009). Rerun on 2026-12-16 with 1500 replicates per arm (same
      driver and seeds as `run_sbc()`: n = 250, 50 test points, 200 trees, 4 chains, 250 burn-in, 1000 draws):
    - The U-shape is real but about half the size the 100 replicates suggested: the outer 10% bins hold 107% and
      104% of the uniform count, and 20 bins show the excess sits in the extreme 5% tails (outermost bins 113% and
      109-111%). Share of ranks in the outer 10% at each end: 0.211 against 0.200 (z = 5.5, standard error
      clustered by replicate). Credible intervals for f cover 0.937 against 0.95.
    - **The pre-drawn tables are ruled out.** Direct draws and a 1,000,000-value table give the same histogram as
      the 10,000-value tables (difference in the edge share between tables and direct draws -0.0011, 95% CI
      -0.0031 to +0.0009; homogeneity test p = 0.99; coverage differs by 0.0004). The tables account for at most
      about 8% of the excess.
    - **sigma^2 is centred but overconfident:** the posterior mean over the true sigma^2 has median 0.997 and the
      true value's mean rank is 0.50, so there is no bias, but the true sigma^2 falls outside the central 95% of
      its draws in about 17% of replicates instead of 5%, in every arm. Caveat: `get_sigsqs` returns only the last
      1000 values of the concatenated chains.
    - Remaining suspects: the approximation in the test (bartMachine rescales y and sets the sigma^2 prior from
      the data, so the fitted prior only approximates the simulated one) and MCMC mixing. Next: rerun with the
      sigma^2 prior fixed to the simulated one and no rescaling (an exact SBC), and with longer chains or more
      chains, to separate the two. Driver, analysis, raw results and the direct-draw patch:
      `calibration/sbc_tables_vs_direct/`.
- [ ] **sim-hetero:** as expected from one sigma, prediction intervals over-cover where the noise is low (0.99-1.00)
      and under-cover where it is high (0.86). Heteroskedastic BART (2.5.0) is the fix.

#### Missing data

On bench-missing every method is fit on mean-imputed data; bartMachine's own handling (`use_missing_data = TRUE`) is
measured separately. It is 5.8% more accurate than imputation on r_boston_MCAR and level on r_boston_MAR (0.993),
with prediction-interval coverage 0.93-0.95.

- [ ] Only one dataset (Boston, with missingness added) tests this. Add datasets with real missing values, and MNAR
      missingness, where the handling should help most.

### Interoperability with bartMan and bartXViz

Both visualise fitted BART models: bartMan the tree structures, variable importance and interactions; bartXViz
SHAP-based explanations. bartMachine already has its own importance, interaction, partial-dependence and tree
illustration functions, so the question is only whether these packages can read bartMachine fits.

- [ ] Check which BART packages bartMan and bartXViz support, and whether they read bartMachine models today (and
      whether the 1.4.4 Java changes affect that, e.g. through `extract_raw_node_data()`).
- [ ] If they don't, decide between a small exporter of the trees in their expected format and pointing users to
      bartMachine's own functions in the documentation.

### Depth-decaying tree prior from the theory

- [ ] The posterior concentration results (Rockova & van der Pas 2020; Rockova & Saha 2019; Linero & Yang 2018;
      Jeong & Rockova 2023) use a split probability that decays faster with depth than alpha (1 + d)^-beta. That is
      a few lines in the prior. Add it as an option only if a calibration run shows a gain; otherwise mention it in
      the documentation.

### Direct random draws instead of the pre-drawn tables

The sampler draws normals and chi-squares by picking entries of two tables of 10,000 values drawn in R before the
build (`setNormSamples` / `setGammaSamples`, `num_rand_samps_in_library`). The 2026-12-16 calibration rerun showed
the tables do not cause the U-shaped rank histogram (see "Simulation-based calibration" above), but drawing directly
is still better: it costs nothing (1.27 s vs 1.28 s per fit in that run), the values are no longer reused hundreds of
times, the tails are no longer cut off at about ±3.9, and several table bugs disappear with the tables.

- [ ] Draw each standard normal from the chain's own generator (`nextGaussian`), and sigma^2 as
      (1 / (theta / 2)) / (2 Gamma(k, 1)) with the Gamma drawn by Marsaglia and Tsang's (2000) method (with the
      boost Gamma(a) = Gamma(a + 1) U^(1/a) for a < 1). The patch used in the calibration rerun does exactly this
      and its sampler was checked (means and variances over 2 million draws at shapes 0.5, 3 and 127.5).
- [ ] The initial sigma^2 (`bartMachine_d_init`, shape nu/2) was drawn from the chi-square(n + nu) table whatever
      shape was passed; with direct draws it uses the shape it is given. Only the starting value changes.
- [ ] Fixed along the way: k-fold CV fold models drew sigma^2 from the full-data table (df n + nu instead of
      n_fold + nu); the per-model tables added in 1.4.5 and the issue #63 fallback for reloaded models become
      unnecessary. Remove the tables, `setNormSamples`, `setGammaSamples` and the `rnorm` / `rchisq` calls in
      `bart_package_builders.R`; keep the per-model generator and the seeding.
- [ ] Deprecate `num_rand_samps_in_library`: accepted but ignored, with a warning when set, and removed in 2.0.0.
- [ ] Results change for a fixed seed (every draw that used a table is now a fresh draw); say so in NEWS. Rerun
      the calibration study before release and check that accuracy and coverage are unchanged.

### Preparing users for 2.0.0

1.4.5 is the last release before the C++ port, so it gives users one release of notice and a way to keep their
saved models.

- [ ] **Warn about options 2.0.0 drops.** Options that mean nothing without the JVM warn when set to a non-default
      value, saying they will be ignored from 2.0.0: `use_xoshiro`, the `bartMachine.use_gpu` option (the GPU path is
      removed in 2.0.0 and comes back as CUDA in 3.1.0). Decide case by case for `mem_cache_for_speed`,
      `flush_indices_to_save_RAM` and `serialize`: keep them if the C++ engine still has a use for them (for example,
      `serialize` could become automatic), otherwise warn. (`num_rand_samps_in_library` is already deprecated by the
      direct draws above.) `java.parameters` is not a bartMachine argument and is still required in 1.x, so 1.4.5 only
      documents that 2.0.0 no longer needs it, and 2.0.0 ignores it silently. Update the README's installation section
      the same way.
- [ ] **Let users carry saved models over: `bart_machine_export()`.** 2.0.0 cannot read serialized Java models. Add
      `bart_machine_export(bart_machine, file)` that writes everything 2.0.0 needs to predict and summarise without
      refitting, in a neutral, documented format (not Java serialization): the kept trees as flat arrays (per tree:
      split attribute, split value, missing-data direction, child offsets, leaf value; the layout planned for the
      port's flat storage), the sigma^2 draws, the response transformation (y range rescaling, classification
      levels), the training column names, factor levels and dummy-variable map, the missing-data settings, and the
      model's settings. 2.0.0 gets the matching `bart_machine_import(file)`. Test the round trip in 2.0.0 against
      1.4.5 predictions on the calibration datasets. Functions that need the training data's per-node indices
      (`node_prediction_training_data_indices`, `get_projection_weights`) may not survive the round trip; document
      which ones do. Without this, anyone with saved fits must refit them.

### Documentation: more chains at large n

- [ ] Tan et al. (2024) show that a fixed number of draws approximates the posterior worse as n grows, and recommend
      more chains. Suggest more chains (cores) over longer chains at large n in the documentation, and consider
      making that the default (see the sampler items in 2.4.0).

## 2.0.0: port the engine to C++ (Rcpp)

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
| `GpuForestPredictor` / `GpuPredictorBridge` (TornadoVM) | ~780 | Removed, not ported; translated to CUDA in 3.1.0 |
| `jdk.incubator.vector` SIMD code | in 5 files | Easy: Eigen's vectorised arrays (RcppEigen), or plain loops compiled with `-O3` |
| `TreeIllustration`, `TreeArrayIllustration` (AWT / ImageIO) | ~370 | Rewritten in R (grid or ggplot), not ported |
| fastutil collections, `CustomLogging`, `AlgorithmTesting` | small | `std::vector` / `std::unordered_set` and `Rcpp::Rcout`; the test harness is dropped |

- [ ] Build a comparison harness first: the Java and C++ engines side by side on the calibration-study datasets with
      the same seeds, comparing posterior means, sigma^2 draws, variable inclusion counts and MH acceptance rates.
      Bit-identity on one core is the goal, but Java's `Math.exp` / `Math.log` may differ from the C library in the
      last bit, so allow a tolerance if needed. Build with `-ffp-contract=off` and without `-ffast-math`, and keep
      Java's order of summation.
- [ ] Port the RNG, the tree node and the single-threaded regression sampler; check them against the Java engine.
- [ ] Random numbers, in two steps:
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
- [ ] Classification (latent variables, `pnorm`, the rejection sampler from 1.4.5).
- [ ] Multithreading: one RNG stream per chain, derived from the chain's index (dqrng's `jump()` after the switch)
      and never from the thread number, so results for a fixed seed do not depend on the number of cores (see "Thread safety and determinism" below).
- [ ] k-fold CV, permutation variable importance, interaction counts, interaction constraints, `cov_prior_vec`,
      missing data (MIA).
- [ ] Store kept trees in flat arrays, not node objects. In Java, the kept samples are about 1000 x `num_trees`
      `bartMachineTreeNode` objects, about 135 MB of live heap per model whatever n is (measured at n = 100-506,
      200 trees), and promoting them costs about 0.1 s of garbage collection per fit at n = 100, plus 0.13-0.33 s
      when `free_unused_java_objects_if_heap_filling` fires `System.gc()`. When a Gibbs sample is kept, convert its
      trees into primitive arrays (per tree: split attribute, split value, missing-data direction, child offsets,
      leaf value), the layout of `GpuForestPredictor.FlatForest`. Only the current sample's trees stay as nodes.
      Prediction, variable inclusion and interaction counts, `extract_raw_node_data`, node weights and
      serialization all read the flat arrays.
- [ ] R interface: the about 70 `.jcall` / `.jnew` / `J()` call sites (about 25 setters, `Build`, the getters for
      posterior samples, counts, interactions and acceptance rates) become an Rcpp module or an `XPtr` to the model
      with free functions. Mechanical work.
- [ ] Serialization (`serialize = TRUE`): an `XPtr` is a null pointer after `save()` / `readRDS()`. Write the
      model to a raw vector kept on the R object (for example with cereal), and rebuild it on first use after loading.
      Old serialized Java models cannot be read; point users to
      `bart_machine_export()` in 1.4.5 and `bart_machine_import()` here.
- [ ] Remove the GPU support: `GpuForestPredictor`, `GpuPredictorBridge`, `setUseGpu` and the
      `bartMachine.use_gpu` option (ignored with a warning for one release), the TornadoVM build target and the GPU
      benchmark scripts. Record the last commit that has them so 3.1.0 can find them.
- [ ] Remove the JVM code: `java.parameters` handling, `bart_java_errors.R`, the JAR build (`build.xml`), rJava and
      bartMachineJARs in `DESCRIPTION`, and the memory functions that call `Runtime`.
- [ ] Rerun the full calibration study and the speed benchmarks against 2.x before release.
- [ ] **Check the packages that depend on bartMachine** before releasing: a reverse-dependency check with
      revdepcheck (`revdepcheck::revdep_check()`) against 1.4.5, and an email to each maintainer well ahead of the
      CRAN submission. The R API stays the same, but behaviour changes (results for a fixed seed, removed options,
      no Java heap settings) can still break their tests or examples. Record the results in `cran-comments.md`.
- [ ] **Retire bartMachineJARs.** Once 2.0.0 is on CRAN, ask CRAN to archive bartMachineJARs (and remove it from
      `Imports`, which the port already does). Keep its repository read-only for anyone pinned to 1.x.

### Build setup (taken from EDI)

The EDI package (`../EDI`, `R/EDI/configure`, `R/EDI/src`, `scripts/`, `cpp_tests/`) already solved the Rcpp +
RcppEigen + OpenMP build problems for CRAN; copy its setup rather than rediscover it.

`configure` and the generated Makevars:

- [ ] A POSIX-sh `configure` (and a `configure.win` that just runs `sh ./configure`) resolves every build option and
      writes `src/Makevars` and `src/Makevars.win` as plain assignments: no GNU Make extensions (`ifeq`, `+=`, `:=`)
      and no non-portable flags in the default build, so `R CMD check` has nothing to flag. Both generated files
      start with "do not edit by hand".
- [ ] Default flags: `PKG_CXXFLAGS = $(SHLIB_OPENMP_CXXFLAGS) -DNDEBUG -DEIGEN_NO_DEBUG` and
      `PKG_LIBS = $(SHLIB_OPENMP_CXXFLAGS) $(LAPACK_LIBS) $(BLAS_LIBS) $(FLIBS)`. If R was built without OpenMP,
      `SHLIB_OPENMP_CXXFLAGS` is empty and the package builds single-threaded (macOS CRAN), with no code change.
- [ ] Environment variables, each with a default chosen for CRAN, prefixed `BARTMACHINE_`:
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
- [ ] Do not silence Eigen's `-Wignored-attributes` warnings (`ignoring attributes on template argument '__m128d'`)
      in the package: `R CMD check` reports any `-W` flag in `PKG_CXXFLAGS` and any diagnostic-suppressing pragma.
      Document `CXXFLAGS += -Wno-ignored-attributes` (and `CXX17FLAGS` / `CXX20FLAGS`) in `~/.R/Makevars` for
      developers instead.
- [ ] Build information compiled into the library: `configure` writes `src/bartmachine_build_flags.h` (timestamp,
      host, R version, R's C++ compiler and flags, `SHLIB_OPENMP_CXXFLAGS`, every `BARTMACHINE_*` value, the final
      `PKG_*` flags), and an exported `bart_machine_build_info()` returns it. Benchmarks and bug reports then say
      exactly how the binary was built. `configure` deletes `build_info.o` on every run so it is never stale, and
      that file stays out of the unity groups.

Headers and Eigen:

- [ ] A common first header that every `.cpp` includes before anything else, which `#define`s `NDEBUG` before
      `<RcppEigen.h>`. R's `CXXFLAGS` carry `-UNDEBUG`, which cancels `-DNDEBUG` on the command line; without the
      source-level define, Eigen's internal `assert`s call `abort()` on numerical edge cases and crash R.
- [ ] Unity build: `configure` groups the `src/*.cpp` files (except `RcppExports.cpp` and `build_info.cpp`) into
      about 10 `unity_NN.cpp` files that `#include` them, round-robin over the sorted file list, and sets `OBJECTS`
      to those. Each RcppEigen translation unit spends most of its compile time parsing the same headers, so this cut
      EDI's compile time about 10x. Details that matter: write a wrapper only when its content changes (so its mtime
      and object survive); delete any `unity_NN.o` older than one of its member files or headers, because `make`
      does not see changes to included files; never add `-MMD` / `-include *.d` to Makevars (it broke
      `R CMD INSTALL` in EDI); `BARTMACHINE_UNITY=0` returns to one object per file for edit-compile loops.
- [ ] Unity builds break on name collisions between files (two anonymous-namespace helpers with the same name, a
      default argument declared twice). Keep a check like EDI's `check_unity_build_safety.sh`, which runs
      `configure` in a temporary copy and syntax-checks every wrapper.
- [ ] Keep the numerical core free of R and Rcpp (EDI's `_helper_functions_core.h` plus an `EDI_CORE_ONLY` guard,
      enforced by `check_core_no_rcpp.py`): Eigen and the standard library only, with a thin Rcpp layer on top that
      converts types (`Rcpp::Nullable` to `std::optional` at the top of each exported function). The core can then
      be compiled and tested without R, and later bound to Python or another language.

Thread safety and determinism (static checks run before every push, as in EDI):

- [ ] No R API inside an OpenMP region or in anything it calls: no R allocation, `Rcpp::stop` / `warning`,
      printing or R RNG. No exception may escape a region (GCC terminates the process). No raw `new` / `delete` /
      `malloc`. EDI enforces this with `check_cpp_safety.py`, with an allowlist that requires a written reason.
- [ ] Results must not depend on the number of threads (`check_thread_determinism.py`). Banned: `<random>`
      engines and distributions and `std::shuffle` (their algorithms are implementation-defined, so results differ
      between compilers; use dqrng and a Fisher-Yates shuffle written in the package), `rand()`, `std::random_device`, and seeds
      derived from `omp_get_thread_num()`. Allowed only with a written reason: OpenMP floating-point reductions,
      atomics or critical sections on doubles, and per-thread partial sums combined afterwards, since all of
      them change the summation order with the thread count.

Testing and release tooling:

- [ ] A standalone C++ test suite (CMake + Catch2 + CTest, as in EDI's `cpp_tests/`) that compiles the R-free core
      without R, with options for AddressSanitizer / UndefinedBehaviorSanitizer, ThreadSanitizer and libFuzzer
      harnesses. Each test target lists only the source files it needs.
- [ ] Sanitizer and valgrind runs of the R package (EDI's `sanitizer_valgrind_check.sh`, and CI jobs for both), since
      CRAN runs these checks on its own machines.
- [ ] Benchmark scripts that build the package several ways into throwaway libraries and time the same kernels:
      portable vs native vs native + LTO (`benchmark_build_modes.sh`), and with vs without vectorisation and against
      the last commit (`benchmark_simd_matrix.sh`).
- [ ] Release tarballs always built with `BARTMACHINE_PORTABLE=1` set on the `R CMD build` command, from a clean
      checkout, then sent to win-builder and mac-builder (`submission_tar_build_and_win_mac_check.sh`).
- [ ] Git hooks (`core.hooksPath = scripts`): pre-push runs the static checks and the tests; post-merge and
      post-rewrite reinstall the package when a pull changed `src/` (`rebuild_edi_after_pull.sh`), so the installed
      build never lags the checkout.
- [ ] Windows CI with OpenBLAS (`switch-windows-r-to-openblas.ps1`) if Eigen is set to call BLAS / LAPACK.
- [ ] A CRAN check that the package never changes the user's global state (`.Random.seed`, options, working
      directory; `check_global_state_for_cran.R`).

## 2.1.0: move the R code into C++, R as a thin wrapper

Once the engine is C++, move as much of the R package's logic (about 5,200 lines of R, 1,500 of them plotting) into
C++ as possible. The goal: each user-facing R function checks its arguments, turns the data frame into a numeric
matrix, makes one call into C++ and wraps the result in an S3 object or a plot. Why: the loops that refit or
re-predict many times (cross-validation, permutation tests, variable selection) stop crossing between R and C++ on
every fit, can reuse the training data already in C++ and can run their fits in parallel; and there is one
implementation of each computation instead of an R half and an engine half. No model change: the R-level API and
the `testthat` suite stay as they are.

What moves to C++ (to be confirmed function by function):

- [ ] **Loops over fits:** `k_fold_cv`, the grid search in `build_bart_machine_cv` / `bartMachineCV`,
      `var_selection_by_permute` and `var_selection_by_permute_cv` (the null permutations), `cov_importance_test`
      (permutation samples), `interaction_investigator` (replicates), `rmse_by_num_trees`, and the model arrays in
      `bart_arrays.R`. One C++ entry point per loop, with the folds, grids and permutations generated in C++.
- [ ] **Prediction summaries:** posterior means, `calc_credible_intervals` and `calc_prediction_intervals`
      (quantiles over the posterior matrix, the noise draws for prediction intervals), classification probabilities
      and labels, and the grid predictions in `pd_plot`. Return only the summaries, not the full posterior matrix,
      unless the user asks for it (`bart_machine_get_posterior`).
- [ ] **Numeric preprocessing:** building the dummy-variable matrix, the missing-data indicator columns, column-mean
      / mode imputation (`imputeMatrixByXbarjContinuousOrModalForBinary`) and aligning new data's columns with the
      training columns (`pre_process_new_data`). The data-frame and factor bookkeeping (column names, levels,
      character-to-factor) stays in R.
- [ ] **Aggregations over the chain:** variable inclusion counts and proportions (`get_var_counts_over_chain`,
      `get_var_props_over_chain`), interaction counts, MH acceptance rates, tree depths and node counts, sigma^2
      draws: computed in C++, returned as finished vectors and matrices.
- [ ] **Node data:** `extract_raw_node_data`, `extract_node_data`, `node_prediction_training_data_indices` and
      `get_projection_weights` build their data frames in C++ instead of recursive R lists.
- [ ] **`sigsq_est`:** the OLS estimate of sigma^2 for the prior, by a QR in C++ with Eigen
      (RcppEigen, chosen for the whole package in 2.0.0).

What stays in R:

- Argument checking (checkmate), formula and data-frame handling, factor levels, error messages.
- S3 methods (`print`, `summary`, `predict`) and the object structure.
- All plotting (`bart_package_plots.R`, ggplot2): C++ returns the numbers, R draws them.
- Imputation through other packages (`missForest`, `randomForest`), unless a study shows the C++ mean imputation is
  enough.
- Documentation (roxygen) and examples.

Checks:

- [ ] Results that use no randomness (intervals from a given posterior, preprocessing, counts) must equal 2.0.0's
      exactly. Results that draw permutations, folds or noise in C++ use the engine's RNG instead of R's, so they
      change for a fixed seed; check them against 2.0.0 in distribution (same seeds, many replicates), and document
      that the `seed` argument now controls them. These draws use the engine's dqrng streams, like the sampler. Only
      if a test needs the old R code's exact draws, use EDI's approach for that test (`src/RNG.h`): a standalone
      port of R's own Mersenne-Twister and Inversion normal generator, seeded once per call from `unif_rand()` or
      continuing R's `.Random.seed`. If C++ writes `.Random.seed`, call
      `GetRNGstate()` right after: Rcpp's implicit `RNGScope` otherwise overwrites it with stale state on return.
- [ ] Time the calibration study's CV and variable-selection runs against 2.0.0, single- and multi-core.
- [ ] The full `testthat` suite and `R CMD check` pass unchanged.

## 2.2.0: wrappers on the existing fits, no engine change

New response types and questions answered by wrapping the existing regression and classification fits in R. Following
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

## 2.3.0: additions to the sampler that keep the core assumption

Each adds one Gibbs step or changes one prior; the trees, their caches and prediction are unchanged.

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

### AFT survival with censored responses

Builds on the discrete-time survival wrapper in 2.2.0, which provides the summaries and the calibration study.

- [ ] AFT with right censoring: a Gibbs step that imputes each censored log-time from a normal truncated at its
      censoring time, in the same place classification samples its latent variables
      (`bartMachineClassification.SampleZs`), before the trees are updated. Then interval censoring if cheap.
- [ ] Out of scope here: Dirichlet-process errors (nftbart), horseshoe-prior leaves (ShrinkageTrees), deep or
      dynamic variants (uddbart).

### Ordinal responses

- [ ] A cumulative-probit model reuses `SampleZs` with truncation between cutpoints instead of at zero, plus a
      Metropolis or Gibbs step for the cutpoints. Alam & Linero (2025, arXiv) give a complementary log-log framework
      that also covers survival and density regression; read it before choosing the link.

## 2.4.0: samplers that mix better

### Warm start and rotate/perturb proposals

The theory now says the standard grow/prune sampler mixes slowly. Ronen et al. (2022) prove a mixing time that grows
exponentially in n for a simplified single-tree version. Tan et al. (2024) show that the hitting
time of the optimal tree structures grows with n, so the approximation gets worse for a fixed number of draws at
larger n, and they recommend more chains. In the calibration study, stochtree beats bartMachine on the letter tasks
and sim-linear. stochtree starts its MCMC from grow-from-root (XBART) fits by default, so the warm start may account
for some of that gap.

- [ ] Warm start: run a few grow-from-root sweeps (He, Yalov & Hahn 2019; He & Hahn 2023) to initialise the trees, then
      run the usual MCMC. Grow-from-root scores every candidate cutpoint of a node through the marginal likelihood
      and samples one; the per-node sums that bartMachine already caches make that cheap. Prototype it on
      regression and compare with stochtree's warm start on the datasets in the 1.4.5 accuracy investigation.
- [ ] Rotate and perturb proposals (Pratola 2016): perturb re-draws a split rule given the rest of the tree, and
      rotate swaps a node with its child. Check against the existing change step, using the sim-highdim and
      r_treemodel_high_p gaps, where split proposals with large p are already suspected.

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

## 3.0.0: changes to the core assumption

Each changes what a leaf holds or how a split routes rows, so each touches the leaf updates, the likelihood ratios,
the caches and prediction. They wait until the earlier releases are done and a study shows the gain.

### Log-linear multinomial and count regression (Murray 2021)

Only if the multiclass wrapper in 2.2.0 disappoints.

- [ ] Murray's (2021) log-linear multinomial logistic BART. It
      needs a log-gamma leaf prior with conjugate updates under data augmentation, which changes
      `calcLeafPosteriorMean` / `Var` and the grow/prune/change likelihood ratios. It still keeps per-leaf
      sufficient statistics, and the same machinery gives Poisson and negative-binomial count regression. Murray
      reports that Kindo et al.'s multinomial probit sampler was unstable. Xu, Hogan, Daniels & Kantor (2024)
      propose augmentation samplers that address this, so read them before ruling the probit route out.

### Categorical splits on subsets of levels (flexBART-style)

- [ ] bartMachine dummifies factors, so a split isolates one level. flexBART (Deshpande 2025) splits on random
      subsets of levels, which is meant to help with high-cardinality factors (check the paper's results). That
      means a second split-rule type (set membership) in node routing, `SplitValueRanks` and missing-data routing
      (and the CUDA kernels, if 3.1.0 is done first). Decide after checking how bartMachine compares with flexBART on the factor-heavy calibration
      datasets.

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

## 3.1.0: CUDA backend

The GPU support is removed in the port (2.0.0). After 3.0.0, bring it back as CUDA: take the TornadoVM kernels from
the last 1.4.x release on GitHub (`bartMachine/java/bartMachine/GpuForestPredictor.java` and
`GpuPredictorBridge.java`) and translate them. They already use TornadoVM's `KernelContext` API, which has CUDA-style
explicit thread IDs, over flat arrays like those the C++ engine keeps, so the kernels translate almost directly. The
backend is optional at build time and at run time, with the CPU path as the fallback when no GPU is found.

- [ ] Prediction first: translate `gpuPredictMeans` and `gpuPredictPosteriorSamples` (one thread per test row
      over the flat forest). Measure where it pays off against the multithreaded CPU path (the
      current threshold is 1,000 rows).
- [ ] Then the sampler's per-row work, the costly parts of each Gibbs iteration: building residuals, the per-leaf
      sums of responses, the latent-variable draws for classification. The tree proposals stay on the CPU. Only
      worth it at large n; measure the transfer cost per iteration first.
- [ ] Results must match the CPU path within floating-point tolerance (summation order differs on the GPU), checked
      by the comparison harness from 2.0.0.
- [ ] Packaging: CRAN cannot build CUDA, so ship it as a separate build option or package, with installation
      instructions. Test on Linux and on Windows (including WSL2, where the current benchmark found no GPU).

## Possibly later: a Python package

Not a plan, only a possibility once the C++ engine (2.0.0) and its thin R layer (2.1.0) exist. If the numerical core
stays free of R and Rcpp, as the 2.0.0 build setup requires (EDI's `_helper_functions_core.h` pattern, checked by a
script like `check_core_no_rcpp.py`), the same sources can be compiled into a Python extension with pybind11
(as EDI does), with NumPy arrays in place of R matrices. EDI already builds a Python package from its R-free core
(`../EDI/python/`), so its CMake setup is the starting point. Decide after 3.1.0, depending on demand; until then
the only requirement is to keep the core R-free.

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

- **Causal inference beyond the causal-effect wrapper (2.2.0):** bmabart (mediation analysis), borrowr (borrowing information
  between data sources), CIMTx (multiple treatments with a binary outcome), riAFTBART (multiple treatments with
  clustered survival outcomes), SAMTx (sensitivity to unmeasured confounding), PSPI (generalising trial results to
  a target population), cjbart (heterogeneous effects in conjoint experiments), BayesPocket (periodontal studies).
  tidytreatment provides tidy summaries for other packages' causal fits; see the `tidy()` item in 2.2.0.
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
- **Generalized (exponential-family) BART** (Linero 2024, JASA; Saha 2023, arXiv:2304.12505): gamma,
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
  (Nguyen, Yee & Deshpande 2024). These are the same trade-off as "smooth leaf functions" above and "soft splits" (3.0.0).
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
- **Particle Gibbs tree proposals** (Lakshminarayanan, Roy & Teh 2015): mixes better but costs a particle system per
  tree. Try warm start and rotate/perturb first.
- **Applications** that use BART inside a larger method, such as contextual bandits (BART Thompson sampling, Deng et al.
  2026, arXiv:2602.07767), instrumental variables and spatial or longitudinal models. These fall under "applications
  built on BART" below.

## References

Author-year citations above refer to this list. DOIs were checked against Crossref, and preprint metadata against
arXiv, on 2026-12-16. Where a paper appeared online before its print issue, the year given is the print year.

- Alam, E. & Linero, A. R. (2025). A unified Bayesian nonparametric framework for ordinal, survival, and density
  regression using the complementary log-log link. arXiv:2502.00606. https://arxiv.org/abs/2502.00606
- Basu, T., Leisen, F., Villa, C. & Wilson, K. (2025). Conditional copula models using loss-based Bayesian additive
  regression trees. arXiv:2512.11427. https://arxiv.org/abs/2512.11427
- Battiston, M. & Luo, Y. (2026). An infinite BART model. *Statistics and Computing*.
  https://doi.org/10.1007/s11222-026-11006-4 (arXiv:2511.20087)
- Bleich, J. & Kapelner, A. (2014). Bayesian additive regression trees with parametric models of heteroskedasticity.
  arXiv:1402.5397. https://arxiv.org/abs/1402.5397
- Bleich, J., Kapelner, A., George, E. I. & Jensen, S. T. (2014). Variable selection for BART: an application to gene
  regulation. *Annals of Applied Statistics* 8(3). https://doi.org/10.1214/14-AOAS755
- Chipman, H. A., George, E. I. & McCulloch, R. E. (2010). BART: Bayesian additive regression trees. *Annals of
  Applied Statistics* 4(1). https://doi.org/10.1214/09-AOAS285
- Chipman, H. A., George, E. I., McCulloch, R. E. & Shively, T. S. (2022). mBART: multidimensional monotone BART.
  *Bayesian Analysis* 17(2). https://doi.org/10.1214/21-BA1259
- Deng, R., Chakraborty, B., Chen, R. & Tan, Y. S. (2026). BFTS: Thompson sampling with Bayesian additive regression
  trees. arXiv:2602.07767. https://arxiv.org/abs/2602.07767
- Deshpande, S. K. (2025). flexBART: flexible Bayesian regression trees with categorical predictors. *Journal of
  Computational and Graphical Statistics*. https://doi.org/10.1080/10618600.2024.2431072
- George, E., Laud, P., Logan, B., McCulloch, R. & Sparapani, R. (2019). Fully nonparametric Bayesian additive
  regression trees. In *Topics in Identification, Limited Dependent Variables, Partial Observability,
  Experimentation, and Flexible Modeling* (Advances in Econometrics 40B). https://doi.org/10.1108/S0731-90532019000040B006
- Hahn, P. R., Murray, J. S. & Carvalho, C. M. (2020). Bayesian regression tree models for causal inference:
  regularization, confounding, and heterogeneous effects. *Bayesian Analysis* 15(3).
  https://doi.org/10.1214/19-BA1195
- He, J. & Hahn, P. R. (2023). Stochastic tree ensembles for regularized nonlinear regression. *Journal of the
  American Statistical Association* 118(541). https://doi.org/10.1080/01621459.2021.1942012
- He, J., Yalov, S. & Hahn, P. R. (2019). XBART: accelerated Bayesian additive regression trees. *AISTATS 2019*.
  arXiv:1810.02215. https://arxiv.org/abs/1810.02215
- Hill, J. L. (2011). Bayesian nonparametric modeling for causal inference. *Journal of Computational and Graphical
  Statistics* 20(1). https://doi.org/10.1198/jcgs.2010.08162
- Jeong, S. & Rockova, V. (2023). The art of BART: minimax optimality over nonhomogeneous smoothness in high
  dimension. *Journal of Machine Learning Research* 24(337). https://jmlr.org/papers/v24/22-0382.html
  (arXiv:2008.06620)
- Kapelner, A. & Bleich, J. (2015). Prediction with missing data via Bayesian additive regression trees. *Canadian
  Journal of Statistics* 43(2). https://doi.org/10.1002/cjs.11248
- Kapelner, A. & Bleich, J. (2016). bartMachine: machine learning with Bayesian additive regression trees. *Journal
  of Statistical Software* 70(4). https://doi.org/10.18637/jss.v070.i04
- Kindo, B. P., Wang, H. & Peña, E. A. (2016). Multinomial probit Bayesian additive regression trees. *Stat* 5(1).
  https://doi.org/10.1002/sta4.110
- Kindo, B. P., Wang, H., Hanson, T. & Peña, E. A. (2016). Bayesian quantile additive regression trees.
  arXiv:1607.02676. https://arxiv.org/abs/1607.02676
- Krantsevich, N., He, J. & Hahn, P. R. (2023). Stochastic tree ensembles for estimating heterogeneous effects.
  *AISTATS 2023*, PMLR 206:6120-6131. https://proceedings.mlr.press/v206/krantsevich23a.html
- Lakshminarayanan, B., Roy, D. M. & Teh, Y. W. (2015). Particle Gibbs for Bayesian additive regression trees.
  *AISTATS 2015*, PMLR 38:553-561. https://proceedings.mlr.press/v38/lakshminarayanan15.html
- Li, Y., Linero, A. R. & Murray, J. S. (2023). Adaptive conditional distribution estimation with Bayesian decision
  tree ensembles. *Journal of the American Statistical Association* 118(543). https://doi.org/10.1080/01621459.2022.2037431
- Linero, A. R. (2018). Bayesian regression trees for high-dimensional prediction and variable selection. *Journal
  of the American Statistical Association* 113(522). https://doi.org/10.1080/01621459.2016.1264957
- Linero, A. R. (2024). Generalized Bayesian additive regression trees models: beyond conditional conjugacy.
  *Journal of the American Statistical Association*. https://doi.org/10.1080/01621459.2024.2337156
- Linero, A. R., Bose, S. & Murray, J. S. (2026). Bayesian additive distribution regression (DistBART).
  arXiv:2603.06462. https://arxiv.org/abs/2603.06462
- Linero, A. R., Sinha, D. & Lipsitz, S. R. (2020). Semiparametric mixed-scale models using shared Bayesian forests.
  *Biometrics* 76(1). https://doi.org/10.1111/biom.13107
- Linero, A. R. & Yang, Y. (2018). Bayesian regression tree ensembles that adapt to smoothness and sparsity. *Journal
  of the Royal Statistical Society, Series B* 80(5). https://doi.org/10.1111/rssb.12293
- Liu, Y., Rockova, V. & Wang, Y. (2021). Variable selection with ABC Bayesian forests. *Journal of the Royal
  Statistical Society, Series B* 83(3). https://doi.org/10.1111/rssb.12423
- Maia, M., Murphy, K. & Parnell, A. C. (2024). GP-BART: a novel Bayesian additive regression trees approach using
  Gaussian processes. *Computational Statistics & Data Analysis* 190. https://doi.org/10.1016/j.csda.2023.107858
- Marsaglia, G. & Tsang, W. W. (2000). A simple method for generating gamma variables. *ACM Transactions on
  Mathematical Software* 26(3). https://doi.org/10.1145/358407.358414 (DOI not yet checked against Crossref)
- Murray, J. S. (2021). Log-linear Bayesian additive regression trees for multinomial logistic and count regression
  models. *Journal of the American Statistical Association* 116(534). https://doi.org/10.1080/01621459.2020.1813587
- Nguyen, P.-H. V., Yee, R. & Deshpande, S. K. (2024). Oblique Bayesian additive regression trees. arXiv:2411.08849.
  https://arxiv.org/abs/2411.08849
- Orlandi, V., Murray, J. S., Linero, A. R. & Volfovsky, A. (2021). Density regression with Bayesian additive
  regression trees. arXiv:2112.12259. https://arxiv.org/abs/2112.12259
- Park, S., Kong, I. & Kim, Y. (2025). Bayesian additive regression trees for functional ANOVA model.
  arXiv:2509.03317. https://arxiv.org/abs/2509.03317
- Prado, E. B., Moral, R. A. & Parnell, A. C. (2021). Bayesian additive regression trees with model trees.
  *Statistics and Computing* 31. https://doi.org/10.1007/s11222-021-09997-3
- Pratola, M. T. (2016). Efficient Metropolis-Hastings proposal mechanisms for Bayesian regression tree models.
  *Bayesian Analysis* 11(3). https://doi.org/10.1214/16-BA999
- Pratola, M. T., Chipman, H. A., George, E. I. & McCulloch, R. E. (2020). Heteroscedastic BART via multiplicative
  regression trees. *Journal of Computational and Graphical Statistics* 29(2). https://doi.org/10.1080/10618600.2019.1677243
- Rockova, V. & Saha, E. (2019). On theory for BART. *AISTATS 2019*, PMLR 89:2839-2848.
  https://proceedings.mlr.press/v89/rockova19a.html
- Rockova, V. & van der Pas, S. (2020). Posterior concentration for Bayesian regression trees and forests. *Annals
  of Statistics* 48(4). https://doi.org/10.1214/19-AOS1879
- Ronen, O., Saarinen, T., Tan, Y. S., Duncan, J. & Yu, B. (2022). A mixing time lower bound for a simplified
  version of BART. arXiv:2210.09352. https://arxiv.org/abs/2210.09352
- Saha, E. (2023). Generalized Bayesian additive regression trees: theory and software. arXiv:2304.12505.
  https://arxiv.org/abs/2304.12505
- Solano, P., Van Horn, M. L., Walters, K., Besendorfer, P. & Kuhlemeier, A. (2025). A Bayesian additive regression
  trees model for zero and one inflated data for predicting individual treatment effects in alcohol use disorder
  trials (HOBZ-BART). arXiv:2507.19848. https://arxiv.org/abs/2507.19848
- Sparapani, R. A., Logan, B. R., McCulloch, R. E. & Laud, P. W. (2016). Nonparametric survival analysis using
  Bayesian additive regression trees (BART). *Statistics in Medicine* 35(16). https://doi.org/10.1002/sim.6893
- Sparapani, R. A., Logan, B. R., McCulloch, R. E. & Laud, P. W. (2020). Nonparametric competing risks analysis using
  Bayesian additive regression trees. *Statistical Methods in Medical Research* 29(1).
  https://doi.org/10.1177/0962280218822140
- Sparapani, R. A., Rein, L. E., Tarima, S. S., Jackson, T. A. & Meurer, J. R. (2020). Non-parametric recurrent events
  analysis with BART and an application to the hospital admissions of patients with diabetes. *Biostatistics*
  21(1). https://doi.org/10.1093/biostatistics/kxy032
- Starling, J. E., Murray, J. S., Carvalho, C. M., Bukowski, R. K. & Scott, J. G. (2020). BART with targeted
  smoothing: an analysis of patient-specific stillbirth risk. *Annals of Applied Statistics* 14(1).
  https://doi.org/10.1214/19-AOAS1268
- Tan, Y. S., Ronen, O., Saarinen, T. & Yu, B. (2024). On the computational efficiency of Bayesian additive
  regression trees: an asymptotic analysis. arXiv:2406.19958. https://arxiv.org/abs/2406.19958
- Tian, J., Chipman, H. & Loughin, T. (2026). MLCBART: multilabel classification with Bayesian additive regression
  trees. arXiv:2601.08964. https://arxiv.org/abs/2601.08964
- Um, S., Linero, A. R., Sinha, D. & Bandyopadhyay, D. (2023). Bayesian additive regression trees for multivariate
  skewed responses. *Statistics in Medicine* 42(3). https://doi.org/10.1002/sim.9613
- Wenkel, J. M., Smith, M. S. & Klein, N. (2026). Bayesian additive regression tree copula processes for scalable
  distributional prediction. arXiv:2601.04913. https://arxiv.org/abs/2601.04913
- Xu, Y., Hogan, J., Daniels, M. & Kantor, R. (2024). Augmentation samplers for multinomial probit Bayesian additive
  regression trees. *Journal of Computational and Graphical Statistics*. https://doi.org/10.1080/10618600.2024.2388605
- Yee, R., Ghosh, S. & Deshpande, S. K. (2024). Scalable piecewise smoothing with BART (ridgeBART). arXiv:2411.07984.
  https://arxiv.org/abs/2411.07984
