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
| Survival: censored responses (as in nftbart, BART's survival models; Sparapani et al. 2016) | Yes, adds a data-augmentation step | 3-6 weeks | Medium | Planned, after the two above |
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
- [ ] Then competing risks and recurrent events, also as person-time expansions in R (see "Extensions in the
      methods literature").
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

The study now runs every BART package at 200 trees (the other packages' default) and adds bartMachineCV (tuned by
cross-validation, the `-cv` shards). Recheck each item below against the first study at those settings: several gaps
may close at 200 trees or with tuning.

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

## Extensions in the methods literature

The items above came from CRAN packages. This section covers the BART methods literature since Chipman, George and
McCulloch (2010): model extensions, priors, samplers and theory, whether or not they have a CRAN package. Each one
is judged by the same test as above, whether it keeps the core assumption (hard splits, one constant per leaf), and
by whether it addresses a gap that the calibration study found. Items already on this roadmap are only
cross-referenced. The descriptions come from the papers' abstracts and from general knowledge of the methods, not
from reimplementing them. Full citations with DOIs are in "References" at the end of this file.

bartMachine already has several literature extensions: missing data handled inside the trees (MIA; Kapelner &
Bleich 2015), permutation-based variable selection (Bleich et al. 2014), interaction constraints and user-given
split priors (`cov_prior_vec`). Its classification handles binary responses only; `build_bart_machine` stops on a
factor with more than two levels.

| Item | Keeps the core assumption? | Effort | Risk | Priority |
|---|---|---|---|---|
| Multiclass classification (Kindo et al. 2016; Murray 2021) | Yes (the wrapper); leaf family changes (log-linear) | Days (wrapper); 1-2 months (log-linear) | Low; medium | Recommended (the wrapper) |
| Heteroskedastic BART (Pratola et al. 2020) | Yes; adds a second, multiplicative forest | 1-2 months | Medium | Planned |
| Warm start / grow-from-root (XBART; He & Hahn 2023) | Yes; a new tree proposal | 3-6 weeks (warm start) | Medium | Investigate |
| Better MH moves: rotate, perturb (Pratola 2016) | Yes | 2-4 weeks | Low-medium | Investigate |
| Bayesian causal forests (Hahn, Murray & Carvalho 2020) | Yes; a second forest whose leaves multiply the treatment | 1-2 months | Medium | After the causal wrapper |
| Count responses: Poisson, negative binomial (Murray 2021) | Leaf family changes (log-linear) | With log-linear multiclass | Medium | With log-linear multiclass |
| Ordinal responses (cumulative probit; Alam & Linero 2025) | Yes; latent variable plus cutpoints | 2-4 weeks | Low-medium | Consider, after multiclass |
| Zero-inflated / semicontinuous / hurdle (Linero et al. 2020) | Yes (two-part wrapper) | 1-2 weeks | Low | Consider |
| Competing risks and recurrent events (Sparapani et al.) | Yes, person-time expansion in R | 1-2 weeks after discrete-time survival | Low | Add to the survival item |
| Categorical splits on level subsets (flexBART; Deshpande 2025) | Partitions stay hard; the split rule changes | 1-2 months | Medium-high | Consider |
| Monotone BART (Chipman et al. 2022) | Partitions stay hard; leaf values become constrained | 1-2 months | Medium-high | Not planned for now |
| Quantile BART (Kindo et al. 2016) | Yes; per-row weights, as in heteroskedastic BART | 2-3 weeks after heteroskedastic BART | Medium | Not planned for now |
| Depth-decaying tree prior from the theory (Rockova & Saha 2019) | Yes | Days | Low | Option only if a study shows a gain |
| Generalized / exponential-family BART (Linero 2024; Saha 2023) | No, leaves are not conjugate | 2-3 months | High | Not planned |
| Nonparametric errors (DPMBART; George et al. 2019) | Yes, but needs the per-row weights | 1 month after heteroskedastic BART | Medium | Not planned |
| Density / distribution regression (Li, Linero & Murray 2023; DistBART 2026) | No, soft trees or latent inputs | A new model | High | Not planned |
| Smooth weak learners: model trees, GP leaves, targeted smoothing, oblique splits | No, or not for every item | 1-4 months | High | Not planned (see "smooth leaf functions") |
| Multivariate, multilabel and copula responses | No, the leaves hold vectors | A new model | High | Not planned |
| Number of trees learned (infinite BART), ANOVA-BART | No, or it changes the ensemble | A new model | High | Not planned |
| Particle Gibbs (Lakshminarayanan et al. 2015) | Yes | 1-2 months | Medium | Not planned; try rotate/perturb first |

### TODO: multiclass classification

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
- [ ] Later, and only if the wrapper's accuracy disappoints: Murray's (2021) log-linear multinomial logistic BART. It
      needs a log-gamma leaf prior with conjugate updates under data augmentation, which changes
      `calcLeafPosteriorMean` / `Var` and the grow/prune/change likelihood ratios. It still keeps per-leaf
      sufficient statistics, and the same machinery gives Poisson and negative-binomial count regression. Murray
      reports that Kindo et al.'s multinomial probit sampler was unstable. Xu, Hogan, Daniels & Kantor (2024)
      propose augmentation samplers that address this, so read them before ruling the probit route out.

### TODO: heteroskedastic BART (Pratola, Chipman, George & McCulloch 2020)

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

### TODO: investigate samplers that mix better (warm start, rotate/perturb)

The theory now says the standard grow/prune sampler mixes slowly. Ronen et al. (2022) prove a mixing time that grows
exponentially in n for a simplified single-tree version. Tan et al. (2024) show that the hitting
time of the optimal tree structures grows with n, so the approximation gets worse for a fixed number of draws at
larger n, and they recommend more chains. In the calibration study, stochtree beats bartMachine on the letter tasks
and sim-linear. stochtree starts its MCMC from grow-from-root (XBART) fits by default, so the warm start may account
for some of that gap.

- [ ] Warm start: run a few grow-from-root sweeps (He, Yalov & Hahn 2019; He & Hahn 2023) to initialise the trees, then
      run the usual MCMC. Grow-from-root scores every candidate cutpoint of a node through the marginal likelihood
      and samples one; the per-node sums that bartMachine already caches make that cheap. Prototype it on
      regression and compare with stochtree's warm start on the datasets in the accuracy TODO above.
- [ ] Rotate and perturb proposals (Pratola 2016): perturb re-draws a split rule given the rest of the tree, and
      rotate swaps a node with its child. Check against the existing change step, using the sim-highdim and
      r_treemodel_high_p gaps, where split proposals with large p are already suspected.
- [ ] Use the computational-asymptotics result in the documentation: at large n, suggest more chains (cores) over
      longer chains, and consider making that the default.

### TODO: smaller additions from the literature

- [ ] **Bayesian causal forests** (Hahn, Murray & Carvalho 2020; accelerated BCF, Krantsevich, He & Hahn 2023): once
      the causal wrapper exists, offer y = mu(x, pi_hat) + b(x) z + e, with a separate, more strongly shrunk forest for
      the treatment effect. The second forest's leaf updates weight each row by its treatment indicator. The
      varying-coefficient item needs the same machinery, so build the two together.
- [ ] **Ordinal responses:** a cumulative-probit model reuses `SampleZs` with truncation between cutpoints instead of
      at zero, plus a Metropolis or Gibbs step for the cutpoints. Alam & Linero (2025, arXiv) give a complementary
      log-log framework that also covers survival and density regression; read it before choosing the link.
- [ ] **Zero-inflated, semicontinuous and hurdle responses** (Linero, Sinha & Lipsitz 2020; HOBZ-BART, Solano et al.
      2025): a two-part R wrapper (classification for y = 0, regression on log y for y > 0) with combined posterior
      predictive draws. Try it on ctr23_forest_fires.
- [ ] **Survival extensions:** once discrete-time survival exists, competing risks and recurrent events
      (Sparapani and coauthors, implemented in the BART package) are further person-time expansions in R.
- [ ] **Categorical predictors:** bartMachine dummifies factors, so a split isolates one level. flexBART
      (Deshpande 2025) splits on random subsets of levels, which is meant to help with high-cardinality factors
      (check the paper's results). That means a second split-rule type (set membership) in node routing,
      `SplitValueRanks`, missing-data routing and the GPU kernel. Decide after checking how bartMachine compares
      with flexBART on the factor-heavy calibration datasets.
- [ ] **Tree prior from the theory:** the posterior concentration results (Rockova & van der Pas 2020; Rockova & Saha
      2019; Linero & Yang 2018; Jeong & Rockova 2023) use a split probability that decays faster with depth than
      alpha (1 + d)^-beta. That is a few lines in the prior. Add it as an option only if a calibration run shows a gain;
      otherwise mention it in the documentation.

### Not planned from the literature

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
  (Nguyen, Yee & Deshpande 2024). These are the same trade-off as "smooth leaf functions" and "soft splits" above.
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
