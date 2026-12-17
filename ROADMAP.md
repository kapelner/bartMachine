# bartMachine roadmap

Planned work, grouped by the release it is planned for. The items came from three sources: the 1.4.4 calibration
study (where bartMachine was slower or less accurate than the other packages), the BART-related packages on CRAN
that fit models or answer questions bartMachine cannot, and the BART methods literature since Chipman, George and
McCulloch (2010). Package descriptions come from their CRAN listings and published methods, not from reading their
code; literature descriptions come from the papers' abstracts and general knowledge of the methods, not from
reimplementing them. Full citations with DOIs are in [REFERENCES.md](REFERENCES.md).

The engine is ported from Java to C++ (2.0.0) right after the 1.4.5 investigations, so that every later feature is
written once, in C++, and then most of the R code moves into C++ too (2.1.0), leaving R a thin wrapper. After that,
releases are ordered by how much of the engine they touch: pure-R wrappers, then additions to the sampler that keep
its core assumption, then the changes that break it, and last a GPU backend (3.1.0). Class and file names below are
the Java engine's; from 2.0.0 on they mean their C++ counterparts. Version numbers are a plan, not a promise; an item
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
| 1.4.5 | Investigate where bartMachine is slower or less accurate (calibration study) | Yes | Ongoing | Low |
| 2.0.0 | Port the Java engine to C++, called through Rcpp; drop rJava, the JVM and the GPU support | Yes, same model, new language | 2-4 weeks of porting plus validation | Medium-high |
| 2.0.0 | Empirical study of the bartMachineCV grids: wide grids on the calibration battery, how often each value is picked, choose the default grids | Yes, only the defaults may change | Days of compute once the port is fast | Low |
| 2.1.0 | Move as much of the R code as possible into C++; R becomes a thin wrapper | Yes, no model change | 3-6 weeks | Medium |
| 2.2.0 | Causal-effect wrapper (as in bartCause) | Yes, pure R on existing predictions | 1-2 weeks | Low |
| 2.2.0 | Multiclass classification, sequential binary wrapper (Kindo et al. 2016) | Yes, pure R | Days | Low |
| 2.2.0 | Discrete-time survival wrapper (Sparapani et al. 2016) | Yes, pure R | 1-2 weeks | Low |
| 2.2.0 | Zero-inflated / semicontinuous / hurdle wrapper (Linero et al. 2020) | Yes, pure R | 1-2 weeks | Low |
| 2.2.0 | Competing risks and recurrent events (Sparapani et al.) | Yes, person-time expansion in R | 1-2 weeks after discrete-time survival | Low |
| 2.2.0 | Smarter hyperparameter search for bartMachineCV: random search, successive halving / Hyperband, Bayesian optimization | Yes, only how settings are chosen | 1-2 weeks | Low |
| 2.3.0 | Linear / mixed-effects part (as in stan4bart) | Yes, the trees are untouched | 1-2 weeks | Low |
| 2.3.0 | Sparse Dirichlet (DART) split prior (Linero 2018; as used by bartcs) | Yes, changes only how split variables are drawn | 2-3 weeks | Low-medium |
| 2.3.0 | AFT survival with censored responses | Yes, adds a data-augmentation step | 3-6 weeks | Medium |
| 2.3.0 | Ordinal responses (cumulative probit; Alam & Linero 2025) | Yes; latent variable plus cutpoints | 2-4 weeks | Low-medium |
| 2.3.0 | Sample the hyperparameters (k, nu, q; DART's alpha) instead of tuning them with bartMachineCV | Yes; extra Gibbs / slice / HMC steps | 3-6 weeks | Medium |
| 2.4.0 | Warm start / grow-from-root (XBART; He & Hahn 2023) | Yes; a new tree proposal | 3-6 weeks | Medium |
| 2.4.0 | Better MH moves: rotate, perturb (Pratola 2016) | Yes | 2-4 weeks | Low-medium |
| 2.4.0 | Particle Gibbs tree proposals (Lakshminarayanan, Roy & Teh 2015), after the two items above | Yes; a new whole-tree proposal | 1-2 months | Medium-high |
| 2.5.0 | Heteroskedastic BART (Pratola et al. 2020) | Yes; adds a second, multiplicative forest | 1-2 months | Medium |
| 2.5.0 | Bayesian causal forests (Hahn, Murray & Carvalho 2020) | Yes; a second forest whose leaves multiply the treatment | 1-2 months | Medium |
| 3.0.0 | Log-linear multinomial and count regression (Murray 2021), if the multiclass wrapper disappoints | Leaf family changes (log-linear) | 1-2 months | Medium |
| 3.0.0 | Categorical splits on level subsets (flexBART; Deshpande 2025) | Partitions stay hard; the split rule changes | 1-2 months | Medium-high |
| 3.0.0 | Soft splits (as in bartisan), research project behind an option | No, every row reaches every leaf | 2-4 months | High |
| 3.1.0 | GPU backend in CUDA, translated from the removed TornadoVM kernels (prediction first; training only if a feasibility test shows a gain at large n), with AdaptiveCpp tried for AMD and Intel GPUs | Yes for prediction; training may need a depth limit and binned predictors | 1-2 months for prediction; training not estimated | High |
| later | Possibly: a Python package over the same C++ core (not a plan) | Yes, no engine change | Weeks, if the core stays R-free | Low-medium |

"Not planned" at the end lists what was considered and left out, with the reason: smooth leaf functions, Voronoi
tessellations, monotone BART, generalized BART, nonparametric errors, density regression, multivariate responses,
changes to the ensemble structure, and the applications better served by their own packages.
Quantile BART and varying coefficients are not planned for now; they become cheap after heteroskedastic BART and the
linear part, so they are decided then.

bartMachine already has several literature extensions: missing data handled inside the trees (MIA; Kapelner &
Bleich 2015), permutation-based variable selection (Bleich et al. 2014), interaction constraints and user-given
split priors (`cov_prior_vec`). Its classification handles binary responses only; `build_bart_machine` stops on a
factor with more than two levels.

## 1.4.5: investigations and options, no change to the model

The next release. It collects what the 1.4.4 calibration study found, plus small options that leave the model
unchanged. The development version already has the first of them: `bartMachineCV()`'s `loss_function`
(Brier score by default for classification; see FINISHED.md).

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
The classification and r_treemodel_high_p gaps are fixed in 1.4.5 (see FINISHED.md, including what remains of them),
and so is what could be fixed of the small-dataset gap (see FINISHED.md: the deep clones and the repeated forest
evaluation in `predict` are fixed; the rest is inherent or goes away with the C++ port).

The timing of the grow/prune/change fix is left to the speed benchmark (see FINISHED.md).

#### Accuracy against the other BART packages

Untuned bartMachine is tied with BART, dbarts and BayesTree in most cells (ratios 0.95-1.04).

(The r_treemodel_high_p gap to dbarts and BayesTree, caused by the change step, is deferred to 2.0.0: see the
change-any-node item there.)
The burn-in length is documented in 1.4.5 (see FINISHED.md); a data-based default for `num_burn_in` is a 2.4.0 item.

#### Tuning (bartMachineCV)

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

#### Accuracy against random forests (ranger / randomForest)

At 200 trees bartMachine beats ranger on 25 of 35 CTR23 tasks (median RMSE ratio 0.867; 22 of 34 at 50 trees), and
on 35 of 57 PMLB tasks (median Brier ratio 0.987; 0.970 and 38 of 57 at 50 trees, so 200 trees did slightly worse on
classification).

Every item is investigated (see FINISHED.md); what is left is in the split-point and burn-in items above.

#### Calibration

Every well-specified simulation passes the coverage gate; prediction intervals cover 0.943-0.957 except sim-highdim.

- [ ] **Rerun the calibration study after the sigma^2 fix** (see FINISHED.md, 1.4.5 Calibration): prediction intervals
      are 4-6% narrower now, so check that the gated coverage still holds (0.943-0.958 outside sim-highdim in the
      study of commit 882978d; sim-linear 0.943 and sim-step n = 250 0.944 are closest to the bound).

#### Missing data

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

### Direct random draws instead of the pre-drawn tables

The direct draws are done, the tables removed and the calibration study rerun (see FINISHED.md).

### Preparing users for 2.0.0

1.4.5 is the last release before the C++ port, so it gives users one release of notice and a way to keep their
saved models. Both items are done: the warnings for the options 2.0.0 drops and `bart_machine_export()` (see
FINISHED.md); the matching `bart_machine_import()` is a 2.0.0 item.

### Over-dispersed starting trees

Studied and closed in 1.4.5 (see FINISHED.md); a truly over-dispersed start belongs with the 2.4.0 warm-start /
perturb item.

### The Java engine must never end the R session

The crash and `System.exit` calls are fixed, and λ's chi-squared quantile is accurate for small `nu` (see FINISHED.md).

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
- [ ] λ of the sigma^2 prior from an accurate chi-squared quantile only (decided in 1.4.5): R's `qchisq(1 - q, nu)`
      or a port of `ChiSquaredQuantile.java`, and no commons-math. 1.4.5 keeps commons-math's value wherever it agrees
      with the accurate one to 1e-10 relative, only so that seeded results stay bit-identical; dropping it changes λ at
      the defaults by about 2e-16 relative, so seeded chains diverge from 1.4.5 (expected in 2.0.0 anyway). Remove
      commons-math from the dependencies with the JVM code.
- [ ] Multithreading: one RNG stream per chain, derived from the chain's index (dqrng's `jump()` after the switch)
      and never from the thread number, so results for a fixed seed do not depend on the number of cores (see "Thread safety and determinism" below).
- [ ] k-fold CV, permutation variable importance, interaction counts, interaction constraints, `cov_prior_vec`,
      missing data (MIA).
- [ ] **Interaction constraints along the whole path (decided in 1.4.5 to defer here).** In 1.x a node's allowed
      predictors depend only on its immediate parent's split predictor (as the vignette and `?bartMachine` say), so
      with overlapping groups such as `list(c(1, 2), c(1, 3))` a path x2 -> x1 -> x3 is allowed and x2 and x3
      interact although they share no group (24 x2-x3 interaction counts in one run; see FINISHED.md "Interaction
      constraints with `mem_cache_for_speed = FALSE`"). xgboost-style constraints apply to the whole path: a node may
      split on a predictor only if it and every predictor already split on above it belong to one common group. For
      non-overlapping groups and groups of one the two rules are the same. Implement the whole-path rule in the C++
      engine (the allowed set is the union of the groups that contain every predictor on the path; keep the MH
      counts consistent in grow, prune and change as in 1.4.5), update the vignette and docs, and list it under the
      breaking changes in NEWS (results change only for models with overlapping groups).
- [ ] The split point grid (`num_cuts`, 1.4.5): the cuts lo + k (hi - lo) / (num_cuts + 1) of each predictor's
      non-missing training range, drawn among those with min <= cut < max of the node's values (computed with the
      same floating-point expression in the count and the draw), falling back to the node's distinct values; the count
      cancels in the MH ratios as for the distinct values. Check it with `calibration/sbc_leafcount/db_check.R`'s
      grid variant (FINISHED.md, 1.4.5) and serialize `num_cuts` with the model.
- [ ] **Change any internal node (deferred from 1.4.5): dbarts and BayesTree beat bartMachine on r_treemodel_high_p (9-11%)**, while bartMachine beats BART, stochtree and flexBART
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
      node, the "perturb" of the 2.4.0 rotate/perturb item. Check its stationarity first. Decided (1.4.5): not
      in the Java engine; write it once, in the C++ engine of 2.0.0, as an option or after the port is validated
      against the Java engine (it changes the sampler, so it cannot be part of the bit-for-bit comparison).
      Addition (calibration/investigate_accuracy_seq/): with 2000 burn-in iterations per chain bartMachine is
      1.36 +- 0.05 times better on all 10 folds (RMSE 4.64 vs 6.25; dbarts and BayesTree 1.06-1.07 on the current
      build, 6 of 10 folds), so every package is still burning in at 250 iterations here and the change-any-node move
      is a mixing improvement. On c_ionosphere the change step is not the cause (dbarts with birth/death only is
      unchanged), so `change_any_node.patch` need not be tested there.
- [ ] Store kept trees in flat arrays, not node objects. In Java, the kept samples are about 1000 x `num_trees`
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
- [ ] Interval column names without "_bd": `calc_credible_intervals()` returns `ci_lower` / `ci_upper` instead of
      `ci_lower_bd` / `ci_upper_bd`, and `calc_prediction_intervals()` `pi_lower` / `pi_upper` instead of
      `pi_lower_bd` / `pi_upper_bd` (restored in 1.4.5 as the names before 1.4). A breaking change for code that
      indexes the columns by name: list it in NEWS under the breaking changes, and update the vignette, tests and any
      other code that uses the old names (grep `_lower_bd`, `_upper_bd`).
- [ ] R interface: the about 70 `.jcall` / `.jnew` / `J()` call sites (about 25 setters, `Build`, the getters for
      posterior samples, counts, interactions and acceptance rates) become an Rcpp module or an `XPtr` to the model
      with free functions. Mechanical work.
- [ ] Serialization (`serialize = TRUE`): an `XPtr` is a null pointer after `save()` / `readRDS()`. Write the
      model to a raw vector kept on the R object (for example with cereal), and rebuild it on first use after loading.
      1.4.5 promises that `serialize` is kept (no warning): `serialize = TRUE` must still give a model that loads in a
      new session, whether it stays an opt-in or becomes automatic.
      Old serialized Java models cannot be read; point users to
      `bart_machine_export()` in 1.4.5 and `bart_machine_import()` here.
- [ ] `bart_machine_import(file)`: read the files of 1.4.5's `bart_machine_export()` (format version 1, specified in
      `inst/export_format.md`) into a 2.0.0 model that predicts and summarises without refitting. The flat trees map
      directly onto the flat tree storage above (0-based split attributes and child positions, leaves on the fitted
      scale). `inst/export/reference_predictor.R` is the specification in base R: the importer must give its
      predictions and posterior draws (the 1.4.5 tests check that it reproduces 1.4.5 exactly). Test the round trip
      against 1.4.5 predictions on the calibration datasets: export there with 1.4.5, import here, compare. Refuse
      other format versions, ignore unknown components, and say which functions need a refit (the list is in
      `?bart_machine_export`).
- [ ] Remove the GPU support: `GpuForestPredictor`, `GpuPredictorBridge`, `setUseGpu` and the
      `bartMachine.use_gpu` option (ignored with a warning for one release), the TornadoVM build target and the GPU
      benchmark scripts. Record the last commit that has them so 3.1.0 can find them.
- [ ] Remove the imputation alternatives deprecated in 1.4.5, `replace_missing_data_with_x_j_bar` and
      `impute_missingness_with_rf_impute` (they warn once per session in 1.4.5), and with them `randomForest` and
      `missForest` from Imports (kept imported through 1.4.5). Also remove `num_rand_samps_in_library`. Check that
      no other code uses either package, and list the removals under the breaking changes in NEWS.
- [ ] Remove the JVM code: `java.parameters` handling, `bart_java_errors.R`, the JAR build (`build.xml`), rJava and
      bartMachineJARs in `DESCRIPTION`, and the memory functions that call `Runtime`.
- [ ] Rerun the full calibration study and the speed benchmarks against 2.x before release.
- [ ] **Check the packages that depend on bartMachine** before releasing: a reverse-dependency check with
      revdepcheck (`revdepcheck::revdep_check()`) against 1.4.5, and an email to each maintainer well ahead of the
      CRAN submission. The R API stays the same, but behaviour changes (results for a fixed seed, removed options,
      no Java heap settings) can still break their tests or examples. Record the results in `cran-comments.md`.
- [ ] **Retire bartMachineJARs.** Once 2.0.0 is on CRAN, ask CRAN to archive bartMachineJARs (and remove it from
      `Imports`, which the port already does). Keep its repository read-only for anyone pinned to 1.x.

### Empirical study of the bartMachineCV grids

The default grids were set by hand: regression `k_cvs = c(2, 3, 5)`, three (nu, q) pairs and `num_tree_cvs = c(50,
200)`; classification `k_cvs = c(0.5, 1, 2)`; `alpha_cvs = c(0.95)`. The 1.4.5 investigations showed that the grid
matters (k = 5 trades coverage of f for RMSE, k = 1 fixes most small classification gaps, alpha = 0.3 helps
simulations and hurts real data), but each looked at one parameter at a time. With the C++ engine a much larger grid
is affordable.

- [ ] Fit a wide grid on the whole calibration battery (every simulation cell and real dataset in
      `calibration/run_study.R`, regression and classification) and record, for every grid point, the out-of-fold
      error of bartMachineCV's own folds and the held-out error, coverage of f and prediction intervals, and fit time.
      A starting grid: k in {0.5, 1, 1.5, 2, 3, 4, 5, 6}, alpha in {0.3, 0.5, 0.8, 0.95, 0.99}, beta in {0.5, 1, 2, 3},
      (nu, q) in {(3, 0.9), (3, 0.99), (10, 0.75), (5, 0.95)}, num_trees in {20, 50, 100, 200, 500}; thin it (or use a
      space-filling design) if the full product is too slow.
- [ ] Report how often each value is picked, per parameter and jointly, by response type, n and dataset; which
      values are never picked; and how stable the pick is across folds and repeated splits.
- [ ] Because every grid point is recorded, replay any sub-grid offline (as
      `calibration/investigate_accuracy_seq/cv_alt.R` does): for each candidate default grid, the held-out RMSE /
      Brier score of its pick, its coverage of f, and its fit time. Choose the default grids that lose least against
      the full grid at a reasonable cost, and check them against the coverage gate (the k = 5 lesson: a pick by
      out-of-fold RMSE alone can cost interval coverage, so also try an interval-aware score such as CRPS).
- [ ] **Score the credible intervals for f directly, on the simulated cells only** (where f is known). Out of fold,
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
- [ ] Change the default grids only where the study shows a clear gain (seeded results change in 2.0.0 anyway);
      document the study in `?bartMachineCV` and keep the driver and results in `calibration/`.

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
      other 2.2.0 items) before planning work.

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
- [ ] Check whether it fixes sim-linear's intervals: prediction intervals cover 0.943-0.944 (below 0.95) while
      credible intervals for f cover 0.997, because the trees approximate the linear signal by steps and sigma absorbs
      part of the error (see FINISHED.md, 1.4.5 Calibration).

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
      `calibration/investigate_classification/prototype.patch`. It changes the model, hence 2.3.0. Before making it a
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
- [ ] DART's alpha: the DART item above already samples it with its usual hyperprior; use the same step machinery.
- [ ] Compare with bartMachineCV on the calibration datasets: accuracy, interval coverage and total time. Off by
      default; with it off the results must be unchanged.

## 2.4.0: samplers that mix better

### Warm start, rotate/perturb and particle Gibbs proposals

The theory now says the standard grow/prune sampler mixes slowly. Ronen et al. (2022) prove a mixing time that grows
exponentially in n for a simplified single-tree version. Tan et al. (2024) show that the hitting
time of the optimal tree structures grows with n, so the approximation gets worse for a fixed number of draws at
larger n, and they recommend more chains. In the calibration study, stochtree beats bartMachine on the letter tasks
and sim-linear, but the warm start is not why: the study ran stochtree with its warm start off, stochtree's own 5
grow-from-root sweeps change its RMSE by under 3% (`calibration/investigate_smooth_signals/`), and both gaps come from
stochtree sampling the leaf variance (2.3.0). So the case for a warm start rests on mixing alone.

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
      reports that Kindo et al.'s multinomial probit sampler was unstable. Xu et al. (2025)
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

## 3.1.0: GPU backend (CUDA, portable to AMD and Intel)

The GPU support is removed in the port (2.0.0). After 3.0.0, bring it back as CUDA: take the TornadoVM kernels from
the last 1.4.x release on GitHub (`bartMachine/java/bartMachine/GpuForestPredictor.java` and
`GpuPredictorBridge.java`) and translate them. They already use TornadoVM's `KernelContext` API, which has CUDA-style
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
