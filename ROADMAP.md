# bartMachine roadmap

Features considered after the 1.4.4 calibration study compared bartMachine with the other BART-related packages on
CRAN: first the BART-like models that were removed from the study because they fit a different model class (see
`calibration/competitors.R`), then the packages that build applications on BART (causal inference, survival,
varying coefficients, visualisation). For each, the question is whether bartMachine lacks a capability that is worth
building here, or whether users are better served by that package. Package descriptions come from their CRAN
listings and published methods, not from reading their code; items that depend on a package's details say so.

Effort and risk are rough estimates from reading the Java engine, not measurements. The main question for each item
is whether it keeps the engine's core assumption: every tree splits the data into separate leaves, and each leaf holds
one constant. Almost everything is built on that assumption: the leaf updates (`calcLeafPosteriorMean` / `Var` in
`bartMachine_f_gibbs_internal`), the grow/prune/change likelihood ratios (`bartMachine_g_mh`), the per-node row
indices and response-sum caches (`bartMachineTreeNode`), `SplitValueRanks`, missing-data routing, and prediction
(`evaluateBatch`, `GpuForestPredictor`).

| Item | Keeps the core assumption? | Effort | Risk | Priority |
|---|---|---|---|---|
| Linear / mixed-effects part (as in stan4bart) | Yes, the trees are untouched | 1-2 weeks | Low | Recommended |
| Soft splits (as in bartisan) | No, every row reaches every leaf | 2-4 months | High | Research project, behind an option |
| Smooth leaf functions (as in ridgeBART) | Splits stay hard; the leaf model changes | 1-2 months | Medium | Not planned |
| Voronoi tessellations (as in AddiVortes) | No, not a tree model | A new model | Very high | Not planned |
| Causal-effect wrapper (as in bartCause) | Yes, pure R on existing predictions | 1-2 weeks | Low | Recommended |
| Sparse Dirichlet (DART) split prior (as used by bartcs) | Yes, changes only how split variables are drawn | 2-3 weeks | Low-medium | Recommended |
| Survival: censored responses (as in nftbart, BART's survival models) | Yes, adds a data-augmentation step | 3-6 weeks | Medium | Planned, after the two above |
| Interoperability with bartMan / bartXViz | Yes, no engine change | Days | Low | Check, then decide |
| Varying coefficients (as in VCBART) | Leaves become linear in one covariate | 1-2 months | Medium | Not planned until the linear part exists |

## TODO: linear and mixed-effects part (stan4bart-style)

Model y = X beta + f(x) + e, optionally with random effects for grouped data (y = X beta + Z b + f(x) + e).

- [ ] Add a conjugate Gibbs step per iteration: draw beta given the residuals y - sum of trees, with a normal prior
      (no Stan needed). The trees then fit y - X beta. Lives in the backfitting loop of `bartMachine_e_gibbs_base`.
- [ ] Include X beta in the residuals used for the sigma^2 draw.
- [ ] Add X beta to every prediction path (posterior mean, posterior samples, credible and prediction intervals,
      the GPU path).
- [ ] Optional random intercepts per group, with one more conjugate step for their variance (inverse gamma).
- [ ] Classification: works through the existing latent-variable step (`bartMachineClassification.SampleZs`); verify.
- [ ] R interface: a `linear_covariates` argument (or a formula interface), plus extraction of the posterior draws
      of beta and the random effects.
- [ ] Verify that with the option off, results are bit-identical to the current release for a fixed seed on one
      core (the method used for the 1.4.4 performance work).
- [ ] Add to the calibration study: a simulation with a linear trend plus a nonlinear part, and grouped data.

## TODO: causal-effect wrapper (bartCause-style)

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

## TODO: sparse Dirichlet (DART) split prior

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

## TODO: survival with censored responses

The BART package covers survival in two ways: an accelerated-failure-time (AFT) model with censored log-times, and a
discrete-time model that expands each subject into person-time records fit by probit BART (Sparapani et al. 2016).
nftbart adds nonparametric (Dirichlet-process) errors; ShrinkageTrees and uddbart are more specialised.

- [ ] Discrete-time survival first, as a pure-R wrapper: expand to person-time records, fit classification, and
      return survival curves and hazard ratios from the posterior draws. No engine change.
- [ ] AFT with right censoring: a Gibbs step that imputes each censored log-time from a normal truncated at its
      censoring time, in the same place classification samples its latent variables
      (`bartMachineClassification.SampleZs`), before the trees are updated. Then interval censoring if cheap.
- [ ] Survival summaries: posterior survival curves, median survival time, restricted mean survival time.
- [ ] Calibration study: simulated censored data with known survival curves, compared with the BART package.
- [ ] Out of scope here: Dirichlet-process errors (nftbart), horseshoe-prior leaves (ShrinkageTrees), deep or
      dynamic variants (uddbart).

## TODO: interoperability with bartMan and bartXViz

Both visualise fitted BART models: bartMan the tree structures, variable importance and interactions; bartXViz
SHAP-based explanations. bartMachine already has its own importance, interaction, partial-dependence and tree
illustration functions, so the question is only whether these packages can read bartMachine fits.

- [ ] Check which BART packages bartMan and bartXViz support, and whether they read bartMachine models today (and
      whether the 1.4.4 Java changes affect that, e.g. through `extract_raw_node_data()`).
- [ ] If they don't, decide between a small exporter of the trees in their expected format and pointing users to
      bartMachine's own functions in the documentation.

## TODO: soft splits (bartisan-style), research project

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
- [ ] Prediction: sum over all leaves weighted by gate probabilities. Rewrite `evaluateBatch`; rewrite or disable the
      GPU kernel for soft trees.
- [ ] Rethink what depends on hard partitions: split candidates (`SplitValueRanks`), missing-data routing
      (`sendMissingDataRight`), and the per-node caches.
- [ ] Redefine tree-based outputs for soft trees: variable inclusion counts, interaction detection, tree
      illustrations.
- [ ] Before committing to a full implementation, prototype on regression only and compare with bartisan in the
      calibration study (accuracy, coverage, time per fit).

## TODO: investigate datasets where bartMachine is slower or less accurate

From the calibration study on commit 50ebf78 (run 49591614553, 2026-12-15). The settings were like for like: 50
trees, 4 chains, 250 burn-in and 1000 draws for every BART package. Ratios are bartMachine divided by the other
package, so above 1 means bartMachine is worse. Real-data numbers are means over 10-fold cross-validation, and the
competitors ran on the first folds only, so differences under about 3% are within noise. Each item should first
check whether the gap is real (more folds or replicates), then whether it comes from a default (number of trees,
prior, burn-in) or from the engine.

### Speed

- [ ] **Classification is about 2x dbarts** on every real classification dataset: c_letter_*_vs_rest 0.84-1.07 s vs
      0.42-0.49 s, c_breastcancer 0.37 vs 0.18 s, c_ionosphere 0.24 vs 0.13 s. The simulations at n = 1000 show the
      same gap, worst for sim-highdim and sim-sparse (0.7-0.8 s vs 0.4-0.5 s, imbalanced classes included).
      Profile the latent-variable step (`bartMachineClassification.SampleZs`, truncated-normal draws) and the
      probability path in `bart_machine_get_posterior` against dbarts, the way the regression profile was done.
- [ ] **Small regression datasets are about 2x dbarts** (r_friedman_hd 0.26 vs 0.10 s, r_boston 0.42 vs 0.21 s,
      r_boston_MCAR 0.39 vs 0.20 s). At this size, fixed costs dominate: thread start-up per chain, the R-to-Java
      data transfer, model building in R, posterior extraction. Measure the time at n = 100-500 before any Gibbs
      iteration starts. From about n = 1000 the two packages are level (r_wine_red, r_compactiv, r_concretedata
      within 0-15%).
- [ ] **r_treemodel_high_p** is 1.38x dbarts (0.66 vs 0.48 s); check whether the high p makes split proposals or
      `SplitValueRanks` cost more.

### Accuracy against the other BART packages

- [ ] **stochtree on the letter-recognition tasks:** stochtree's Brier score is 7-18% lower on all four
      one-vs-rest tasks (e.g. c_letter_Z_vs_rest 0.0098 vs 0.0083), and ranger's is 10-25% lower. These have about
      4% positives. Compare the classification priors (the probit offset, k, the leaf scale) and try more trees.
- [ ] **c_ionosphere:** worse than BART, dbarts, BayesTree and stochtree (0.065 vs 0.056-0.062) and than ranger by
      20%; only flexBART is worse. pmlb_ionosphere agrees (1.17 against ranger).
- [ ] **stochtree on sim-linear (RMSE 10-13% higher) and sim-correlated (4-7%)**, and on sim-heavytail n = 1000
      (7%). Check whether stochtree's default leaf-scale or sigma^2 prior is what helps on smooth signals.
- [ ] **dbarts and BayesTree on sim-highdim (p = 300; 4-7%) and r_treemodel_high_p (14-20%)**, while bartMachine
      beats stochtree and flexBART there. Compare how split variables and split values are proposed when p is large.
- [ ] **r_cpu** (n = 209): 2.4x dbarts' RMSE and about 1.5x BayesTree's and flexBART's, yet 0.74x BART's. Probably
      noise: about 21 test points per fold, a heavy-tailed response, every package's RMSE varying up to 10x
      across folds, and the competitors run on 5 folds only. Rerun with repeated cross-validation, and on log(y),
      before reading anything into it.
- [ ] Smaller gaps to confirm or dismiss: sim-friedman n = 250 vs BART and stochtree (5%), sim-step n = 250 vs
      BayesTree (6%) and n = 1000 vs flexBART (5%), r_triazine, r_baseballsalary, r_compactiv and r_friedman_hd vs
      stochtree (2-3%).

### Accuracy against random forests (ranger / randomForest)

- [ ] **Larger regression datasets with many interactions:** ctr23_white_wine and ctr23_red_wine (9-10%),
      r_wine_red (10%), ctr23_physiochemical_protein (8%), ctr23_superconductivity (7-8%), ctr23_brazilian_houses
      (3-7%), ctr23_QSAR_fish_toxicity (4%). First try `num_trees = 200`; 50 trees may underfit at n = 3000.
- [ ] **ctr23_forest_fires** (34-41% worse): the response is burned area, mostly zeros with a heavy right tail.
      Compare against a log(1 + y) fit; also check its prediction-interval coverage.
- [ ] **r_pole** (randomForest 40% better, ranger 22%): predictors take only a few discrete values. Check whether
      split-value proposals are the cause.
- [ ] **r_treemodel_high_p:** randomForest is 3.3x better while ranger is 0.66x worse than bartMachine. First find
      out why the two forests disagree so much (mtry, or how the data are passed), since that undermines the
      comparison.
- [ ] **Small PMLB classification datasets:** analcatdata_creditscore (n = 100, Brier 1.58x ranger),
      analcatdata_lawsuit (1.44x), spectf (1.38x), glass2 and prnn_crabs (1.18x), monk2, dis, hypothyroid
      (1.06-1.09x). In 19 of 57 PMLB tasks ranger has the lower Brier score. Look for a pattern: small n, many
      binary or discrete predictors, strong class imbalance.

### Calibration

- [ ] **sim-highdim (p = 300):** prediction intervals over-cover (0.98) while credible intervals for f
      under-cover at n = 1000 (0.895). Every package does the same, so the cause is likely the prior's sigma^2 or
      the burn-in at p = 300, not bartMachine's engine. Test a longer burn-in and the DART item above.
- [ ] **Simulation-based calibration:** the rank histogram is mildly U-shaped (edge bins 570 and 589 against
      about 500), i.e. slightly too-narrow posterior intervals in the tails. Separate the approximation in the
      test (the fitted prior only approximates the simulated one) from real overconfidence.
- [ ] **ctr23 Moneyball** never ran because `foreign::read.arff` does not accept the ARFF `INTEGER` type. Fixed in
      `calibration/run_study.R` (`read_arff`); check its results in the next study.

## Not planned

### Models

- **Smooth leaf functions (ridgeBART-style):** each leaf's constant becomes a small Bayesian linear regression on
  ridge functions. That means rewriting the leaf updates, every likelihood ratio (per-node matrix sufficient
  statistics and determinants), fitted-value storage, prediction and the GPU kernel. ridgeBART was the least accurate
  competitor in the calibration runs, so the payoff isn't demonstrated. Revisit only if soft splits prove too costly.
- **Voronoi tessellations (AddiVortes-style):** a different weak learner (tessellation centres, birth/death moves,
  nearest-centre assignment). Only the backfitting loop, the sigma^2 draw and the R front end would carry over, and
  the tree-specific features would not. Users who want it can use the AddiVortes package.

### Applications built on BART: better served by their own packages

These use BART as a component inside a method for a specific question or field. bartMachine's job is to be a good
BART engine; if the causal and survival items above land, most of them could be built on it, but there is no reason
to re-implement them here.

- **Causal inference beyond the wrapper above:** bmabart (mediation analysis), borrowr (borrowing information
  between data sources), CIMTx (multiple treatments with a binary outcome), riAFTBART (multiple treatments with
  clustered survival outcomes), SAMTx (sensitivity to unmeasured confounding), PSPI (generalising trial results to
  a target population), cjbart (heterogeneous effects in conjoint experiments), BayesPocket (periodontal studies).
  tidytreatment provides tidy summaries for other packages' causal fits; see the `tidy()` item above.
- **Varying-coefficient models:** VCBART and sparseVCBART model y as a sum of covariates times BART-estimated
  coefficient functions, which needs several forests whose leaves are slopes rather than constants. That builds on
  the linear-part item; revisit after it lands.
- **Distributed-lag models** (dlmtree), **count responses via transformation** (countSTAR) and **empirical-Bayes
  co-data split priors** (EBcoBART; bartMachine's fixed `cov_prior_vec` already lets users supply split
  probabilities, and the DART item would learn them).

### Not BART features

- **bases** (basis expansions for regression) and **glossa** (a shiny app for species distribution models) matched
  the CRAN search only because they mention BART; there is nothing to add.
