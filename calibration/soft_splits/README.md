# Soft splits: a prototype, compared with bartisan and with ordinary bartMachine (2026-12-25)

The roadmap's 2.4.0 item "Soft splits (bartisan-style), research project" asks for a prototype on regression before anyone commits to 2-4 months of work. This is it.

**Answer: on smooth simulated functions soft splits are worth a lot, on twelve real data sets nothing on average. The full implementation is not justified by this yet.**

- *Simulations* (12 cells, 20 replicates each): RMSE of f 0.748 (SE 0.005) of ordinary bartMachine's. Friedman #1: 0.54 (0.02) at n = 1,000 and 0.65 (0.02) at n = 250, lower in all 40 replicates, so the roadmap's
  "about 40%" holds. Not smooth: 0.96 and 1.07 on the step function, 0.99 and 1.07 on a checkerboard.
- *Real data* (12 data sets, 2 x 5-fold cross-validation): RMSE of y 1.007 (0.010, over data sets) of ordinary bartMachine's, better on 6 of 12. bartisan itself gives 0.983 (0.010), or 0.979 (0.011) with its sparse prior.
- *Time:* 4.8 times ordinary bartMachine over the simulations, growing with n: 5, 7 and 10 times at n = 250, 1,000 and 5,000. bartisan with the same settings takes 3 to 4 times as long as the prototype.
- *Against bartisan:* level with it at the same kind of prior: 1.04 (`sparse = TRUE` in both) and 1.01 (uniform in both) of its RMSE of f; 1.03 on the real data in both cases.

Ratios are exp(mean log ratio) of paired fits on the same data; in parentheses is the standard error of the mean log ratio.

## The model and the priors, as implemented

`bartMachine(X, y, soft_splits = TRUE)`; the engine is `bartMachine/src/bart_soft.{h,cpp}`. On the transformed response (scaled to [-0.5, 0.5], as always):

    y_i = sum over trees m of sum over leaves l of w_ml(x_i) mu_ml + e_i,   e_i ~ N(0, sigma^2)

The weight w_ml(x) is the product over the splits above leaf l of logistic((c - u_j) / tau_m) for a step to the left, and one minus that for a step to the right. The weights of a tree add up to 1.

| | soft trees | ordinary bartMachine 2.3.0 | bartisan 0.1.0 |
|---|---|---|---|
| gate | logistic | step | `smoothstep` by default (a polynomial with bounded support); `logistic` is an option |
| scale of the predictors | u_j in [0, 1], piecewise linear between K = 2 n^(1/3) quantiles, constant beyond the data | ranks | [0, 1]: a smoothed distribution function (default), the empirical one, or the range |
| bandwidth tau_m, one per tree | exponential with mean 0.1 | - | exponential with mean 0.1 |
| cut | uniform on what the splits above leave of [0, 1] | uniform over the node's distinct values | uniform on the node's live range |
| predictor of a split | the sparse Dirichlet prior of 2.3.0 (default), or uniform, or `cov_prior_vec` | the same, among those that can split the node | uniform (default), or a Dirichlet prior (`sparsity = TRUE`) |
| factors | dummies, smoothed like any predictor | dummies | subsets of the levels, split hard |
| P(split) at depth d | 0.95 (1 + d)^-2; every leaf can be split | the same, where a split exists | the same |
| leaf values | N(0, (0.5 / (k sqrt(m)))^2), k = 2; `sample_k = TRUE` as for ordinary trees | the same | N(0, s_mu^2), with s_mu half-Cauchy, centred at 3 s / (2 sqrt(m)), s the scale of y, and **sampled** by default |
| sigma^2 | nu lambda / chi^2_nu, nu = 3, q = 0.9, from `lm` | the same | half-Cauchy on sigma |

bartisan's column comes from the functions and documentation of the installed package, its `prior_summary()`, and 1,000 thinned `prior_only` draws of the bandwidths, whose quantiles are
those of the exponential for both gates. Its compiled code was not read, so its moves are known only as its vignette states them: birth, death and change of a rule, and an adaptive random walk for the
bandwidth. **Licence:** bartisan is GPL-2 only and bartMachine GPL-3, so its code must not be copied. None was: the model is that of Linero and Yang (2018), and the algebra below was derived here.

One update of a tree, given the residuals r of the others (W its n x L weights):

1. Grow, prune or change (with weights 2.5, 2.5 and 4, as always), the leaf values integrated out: r ~ N(0, sigma^2 I + s_mu^2 W W'). With M = W'W + (sigma^2 / s_mu^2) I = R R',
   log p(r) = (L/2) log(sigma^2 / s_mu^2) - sum log diag(R) + |R^-1 W'r|^2 / (2 sigma^2) + constant. New rules come from their prior, which cancels in the ratio. W'W is kept with each tree: grow
   and change cost O(n L + L^3), prune O(L^3). The change step only takes splits above two leaves.
2. The bandwidth: a random walk on log(tau) with standard deviation 0.5, by the same marginal likelihood, O(n L^2 + L^3), as all weights change. A tree without splits draws it from the prior.
3. All leaf values together from N(M^-1 W'r, sigma^2 M^-1).

Then, once per iteration, the split probabilities, k if it is sampled, and sigma^2. In the ordinary trees the split probabilities need the draws that could not split a node too; here every predictor can split every node.

**Not in the prototype**, and stopped with an error: classification (binary, ordinal, multiclass), missing values, `interaction_constraints`, `num_cuts`, `change_any_node`, dispersed and warm starts, the additions to the sampler
(linear part, random intercepts, censoring, heteroskedastic noise), `response_transform`, cross-validation, and every function that takes a fitted model except the prediction functions, `get_sigsqs()`, `print()` and `summary()`.
That includes saving to the model file; `saveRDS()` works.

## Is the sampler right?

- `cpp_tests/test_soft.cpp`: the marginal likelihood and 200,000 draws of the leaves against dense normal distributions; the weights, W'W and residuals that the chain updates against a new calculation after each of 3,000
  iterations (within 1e-9); predictions against a recursion, one record at a time; with a bandwidth of 1e-9 the fit is that of ordinary trees with the same rules (within 1e-10); the same results at any number of threads.
- `exact_check.R`, in the spirit of `../stationarity/exact_check.R`: the posterior on 8 records from 2 million draws of the prior, weighted by a dense marginal likelihood in R code that shares nothing with the engine, against long
  chains, for 13 or 14 summaries (numbers of leaves, bandwidth, rule of the root, sigma^2, moments of f). All eight pass (`results/exact_check.txt`; mean z^2 should be about 1):

  | check | mean z^2 | largest absolute z |
  |---|---|---|
  | prior only (the ratios of the moves alone) | 1.64 | 2.08 |
  | one tree, sigma^2 fixed | 0.87 | 1.97 |
  | one tree | 0.64 | 1.51 |
  | one tree, small leaf variance | 0.36 | 1.09 |
  | two trees | 0.94 | 2.04 |
  | three trees | 0.91 | 1.75 |
  | two trees, sparse prior | 1.15 | 1.79 |
  | two trees, sampled k | 0.84 | 1.74 |

  A first, much shorter run gave 2.43 for "one tree" and 2.39 for "sampled k". Another run with other seeds and more draws gave 0.65 and 1.17, and the run above 0.64 and 0.84, so those were chance (the summaries are correlated).
- `soft_hardened` below: the soft sampler with a bandwidth of 1e-6 is as accurate as ordinary bartMachine, in the simulations and on the real data.

## The study

`study.R`: every method on the same data, 50 trees (the default of both packages), 4 chains of 250 burn-in and 250 kept iterations, one thread. `hard` is bartMachine's default, `soft` the same with `soft_splits = TRUE`; `*_uniform` has
`sparse = FALSE`. bartisan has its defaults apart from the lengths of the chains; `bartisan_sparse` has `sparsity = TRUE`, the counterpart of bartMachine's default. Ten uniform predictors, 500 test points. The functions are those of `../run_study.R`: friedman
(sd 1), step, correlated (Friedman #1 with correlated predictors), smooth (its sim-sparse, 5 x1 x2 + 3 cos(2 pi x3), sd 0.5); and two new ones: noisy (Friedman #1 with sd 5) and checker (3 [x1 > 0.5 xor x2 > 0.5] + 2 [|x3 - 0.5| < 0.2], sd 1).

### RMSE of f, relative to ordinary bartMachine (20 replicates per cell)

| | soft | bartisan_sparse | hard_uniform | soft_uniform | bartisan |
|---|---|---|---|---|---|
| friedman 250 | **0.652** (0.023) | 0.589 (0.021) | 1.134 (0.014) | 0.736 (0.020) | 0.694 (0.020) |
| friedman 1000 | **0.537** (0.016) | 0.518 (0.015) | 1.067 (0.011) | 0.566 (0.017) | 0.559 (0.020) |
| correlated 250 | **0.630** (0.020) | 0.595 (0.023) | 1.117 (0.014) | 0.714 (0.020) | 0.689 (0.015) |
| correlated 1000 | **0.529** (0.012) | 0.516 (0.014) | 1.036 (0.008) | 0.567 (0.014) | 0.557 (0.015) |
| smooth 250 | **0.636** (0.022) | 0.589 (0.023) | 1.129 (0.013) | 0.776 (0.024) | 0.745 (0.022) |
| smooth 1000 | **0.544** (0.015) | 0.524 (0.020) | 1.047 (0.012) | 0.628 (0.016) | 0.618 (0.022) |
| noisy 250 | **0.893** (0.012) | 0.900 (0.014) | 1.039 (0.007) | 0.935 (0.011) | 0.935 (0.013) |
| noisy 1000 | **0.774** (0.012) | 0.765 (0.017) | 1.095 (0.010) | 0.876 (0.017) | 0.881 (0.020) |
| step 250 | 0.961 (0.026) | 0.903 (0.027) | 1.074 (0.015) | 1.048 (0.018) | 1.047 (0.017) |
| step 1000 | 1.074 (0.024) | 0.996 (0.031) | 1.065 (0.016) | 1.193 (0.023) | 1.155 (0.025) |
| checker 250 | 0.986 (0.017) | 0.993 (0.030) | 1.181 (0.015) | 1.144 (0.018) | 1.190 (0.020) |
| checker 1000 | 1.072 (0.021) | 1.081 (0.038) | 1.195 (0.018) | 1.326 (0.018) | 1.321 (0.022) |
| all cells | **0.748** (0.005) | 0.719 (0.007) | 1.097 (0.004) | 0.842 (0.005) | 0.830 (0.006) |
| time | 4.8 | 19.0 | 0.76 | 4.4 | 15.6 |

In bold: `soft` is better than `hard` in all 20 replicates. `results/sim.txt` has everything, with levels and counts of replicates.

### 95% credible intervals for f: coverage and mean width

| | hard | soft | bartisan_sparse | bartisan |
|---|---|---|---|---|
| friedman 250 | 0.968, 4.20 | 0.959, 2.36 | 0.965, 2.22 | 0.963, 2.64 |
| friedman 1000 | 0.971, 2.49 | 0.958, 1.13 | 0.961, 1.09 | 0.969, 1.23 |
| correlated 250 | 0.972, 3.92 | 0.964, 2.17 | 0.964, 2.05 | 0.968, 2.44 |
| correlated 1000 | 0.971, 2.33 | 0.966, 1.11 | 0.960, 1.03 | 0.966, 1.18 |
| smooth 250 | 0.980, 1.54 | 0.972, 0.89 | 0.969, 0.81 | 0.982, 1.13 |
| smooth 1000 | 0.978, 0.92 | 0.971, 0.44 | 0.965, 0.41 | 0.978, 0.53 |
| noisy 250 | 0.983, 10.7 | 0.951, 7.67 | 0.946, 7.61 | 0.950, 8.08 |
| noisy 1000 | 0.985, 7.06 | 0.972, 4.63 | 0.970, 4.45 | 0.965, 5.05 |
| step 250 | 0.977, 2.54 | 0.942, 1.88 | 0.962, 1.94 | 0.963, 2.30 |
| step 1000 | 0.989, 1.42 | 0.957, 1.09 | 0.965, 1.07 | 0.960, 1.27 |
| checker 250 | 0.964, 2.28 | **0.900**, 1.71 | 0.946, 2.06 | 0.942, 2.49 |
| checker 1000 | 0.973, 1.39 | **0.926**, 1.05 | 0.953, 1.28 | 0.926, 1.40 |

Standard errors are 0.001 to 0.010. The intervals are about half as wide on the smooth functions and still cover. On the checkerboard they cover too little, 0.90 (0.01) at n = 250, where ordinary trees are fine.

### Real data: RMSE of y relative to ordinary bartMachine (2 x 5-fold cross-validation, data of installed packages)

| | n | soft | soft_k | soft_hardened | bartisan_sparse | bartisan |
|---|---|---|---|---|---|---|
| abalone (sample) | 1000 | 0.988 (0.004) | 0.989 | 1.002 | 0.990 | 0.990 |
| airquality | 111 | 1.002 (0.022) | 0.988 | 1.035 | 0.974 | 0.989 |
| auto (1 factor) | 392 | 0.988 (0.015) | 1.003 | 0.992 | 0.988 | 0.982 |
| boston | 506 | 0.972 (0.019) | 0.972 | 1.007 | 0.983 | 0.996 |
| concrete | 1030 | 1.032 (0.008) | 1.023 | 0.994 | 1.034 | 1.021 |
| cpus | 209 | 1.048 (0.077) | 0.973 | 1.059 | 0.961 | 0.923 |
| diamonds (sample) | 1000 | 0.945 (0.032) | 0.934 | 0.999 | 0.921 | 0.944 |
| fuel (4 factors) | 1107 | 1.050 (0.015) | 1.028 | 1.017 | 1.002 | 1.017 |
| hitters (3 factors) | 263 | 1.036 (0.012) | 1.002 | 0.970 | 1.007 | 1.020 |
| servo (4 factors, nothing else) | 167 | 1.044 (0.017) | 1.001 | 1.010 | 0.907 | 0.931 |
| triazine | 186 | 0.991 (0.013) | 0.979 | 0.982 | 0.989 | 0.985 |
| wine_red | 1599 | 0.998 (0.003) | 1.001 | 0.996 | 1.000 | 1.001 |
| mean over the data sets | | 1.007 | 0.991 | 1.005 | 0.979 | 0.983 |

The standard errors in the rows understate the uncertainty, since the folds share their records. With the data sets as the units, `soft` is 1.007 (0.010), `bartisan_sparse` 0.979 (0.011) and `bartisan` 0.983 (0.010). Most of
bartisan's advantage is on `servo` and `cpus`: without these two, 0.988 (0.009) and 0.994 (0.007), and `soft` 1.000 (0.010). The noise does not hide a gain here: on concrete the mean sigma is 3.5 and the RMSE 4.4, so an error of f 40% smaller
would lower the RMSE by about 12%. Coverage of y by the 95% prediction intervals is the same with every method (0.940 to 0.943 on average).

### What explains the differences (friedman, smooth and step, 10 replicates; `results/explain.txt`)

RMSE of f relative to `soft`, over the six cells:

- **The gain is the softness**, not another difference of the priors: `soft_hardened`, the same sampler and prior with a bandwidth of 1e-6, is at 1.381 (0.013), ordinary bartMachine at 1.406 (0.014).
- **The bandwidths have to be learned.** Fixed at 0.1, the smooth cells change little (0.94 to 1.05), but the step function is 2.0 to 2.5 times worse, and concrete 25%.
- **A sampled k helps a little**: 0.970 (0.012), and 0.984 on the real data (0.991 against 1.007), where it takes away the losses on cpus, hitters and servo. bartisan samples its leaf variance by default; `soft_uniform_k` is level with it (1.098 against 1.089).
  k = 3 instead of 2 is worse (1.046) and lowers the coverage.
- **The scale of the predictors matters little**: the range instead of quantiles gives 0.970 (0.010), but all the predictors here are uniform, which favours it.
- bartisan's `logistic` gate is no better than its default (1.116 against 1.089).

What is left between `soft` and `bartisan_sparse` at n = 250 (6% to 10% in favour of bartisan) is not explained. A guess: its sampled leaf variance, its prior of the split probabilities, or its adaptive steps.

### Longer chains (burn-in 2,000 instead of 250; the same cells; `results/long.txt`), relative to `hard` at 250

| | friedman 1000 | friedman 250 | smooth 1000 | smooth 250 | step 1000 | step 250 |
|---|---|---|---|---|---|---|
| hard, 2,000 | 1.085 (0.015) | 1.043 (0.018) | 1.108 (0.019) | 1.009 (0.021) | 0.893 (0.029) | 0.936 (0.022) |
| soft, 250 | 0.535 (0.025) | 0.649 (0.040) | 0.550 (0.025) | 0.642 (0.039) | 1.101 (0.024) | 0.958 (0.046) |
| soft, 2,000 | 0.534 (0.028) | 0.661 (0.034) | 0.549 (0.028) | 0.641 (0.031) | 0.832 (0.045) | 0.847 (0.033) |

The loss of soft trees on the step function is slow mixing, not the model: it is gone with a longer burn-in. And soft trees do not have the problem of the ordinary ones that long chains predict worse on smooth functions (`../stationary_prior/`).

### Time

One fit at a time, one thread, Friedman #1, 4 chains of 250 + 250, 3 replicates. The load of the machine from other sessions was 5 to 9 on 12 cores, so the seconds are rough; the ratios are of fits that ran one after the other.

| n | hard | soft | bartisan_sparse | bartisan, hard gate | soft / hard | bartisan_sparse / soft |
|---|---|---|---|---|---|---|
| 250 | 0.15 s | 0.80 s | 2.2 s | 1.0 s | 5.1 | 2.8 |
| 1,000 | 0.28 s | 1.97 s | 7.0 s | 2.2 s | 7.1 | 3.5 |
| 5,000 | 0.95 s | 9.96 s | 36 s | 9.6 s | 10.5 | 3.6 |

Predicting 500 rows takes about 5 times as long (0.45 s against 0.08 s). The roadmap's "3-6x slower" does not hold for bartisan against today's bartMachine, where it is 14 to 38 times. The bandwidth step is over half of the prototype's time (fixed bandwidths take
0.38 of it), and nothing was done yet to make it faster.

## Limitations

- Regression only, up to n = 5,000 and 10 predictors in the simulations. p > n was not tried.
- Twelve real data sets, none large, chosen because they come with installed packages. Two repeats of five folds.
- 50 trees. bartMachine's calibration study uses 200 to compare with other packages.
- Factors: the three data sets with several of them are among the four on which `soft` loses most to ordinary trees. That smoothing dummies is the reason is a guess; it was not tested. bartisan splits factors hard, by subsets of the levels, and does well on servo.
- bartisan was used with the lengths of chains given here, not its defaults (200 + 800).

## Proposal for the full implementation

**Scope: a second kind of tree with a sampler of its own, as in the prototype.** Nearly all of what makes the ordinary sampler fast rests on each record being in one leaf: the record lists of the nodes, the ranks of
the split values, the sums per node, the caches. None of it applies to soft trees, and a chain with both kinds would have a branch in every one of its steps. What is worth sharing is
shared already (the scaling of the response, the settings, the prior and draw of sigma^2, the jobs, the random numbers, all of R's front end). Two things are now written twice and should become common
functions once the branches that change `bart_chain.*` are merged: the sparse prior's draw of the concentration, and the draw of the leaf variance.

**What depends on hard partitions.**

- *Split candidates* (`SplitValueRanks` of the Java engine; now the ranks in `Predictors` and `SplitTabulator`). Not needed: a cut is a number on the unit scale and every predictor can split every node. The unit
  scale takes their place, and must be stored with the model. `num_cuts`, `change_any_node` and the warm start have no direct meaning; leave them out with an error.
- *Missing values* (`sendMissingDataRight`; now `Node::missing_right`). Give a missing value the weight 1 to one side, drawn with the rule with probability 1/2, as the ordinary trees do. This keeps the weights adding up to 1, so
  nothing else changes. The indicator columns of `missing_indicators` are ordinary two-valued predictors.
- *Factors and other two-valued predictors.* The prototype smooths them like any other: with u in {0, 1} a cut near 0 or 1 sends a record partly to both sides, which only shrinks the difference between two groups that have
  no values between them. Better: split such a column hard (cut 1/2, weights 0 and 1), and do not offer it again below. To be tested on data with many factors.
- *Caches.* W'W per tree is the one cache that matters. The weights take 8 n L bytes per tree and chain: about 1 MB per chain for n = 1,000 and 50 trees, but 100 MB for n = 100,000. For large n store the weights
  in single precision or compute them again.

**Outputs of the trees.**

- *Inclusion counts and proportions* keep their definition (splits per predictor, trees that use it), as rules are still discrete. But a split whose cut lies far in a tail relative to its bandwidth hardly divides
  the records. A weighted count (each split weighted by the variance of its gate over the training records, relative to 1/4) would discount these. Offer it only if the unweighted one misbehaves in `var_selection_by_permute`, whose null distribution has the same defect.
- *Interactions* (`interaction_investigator`): the definition, a split on one predictor below a split on the other, carries over unchanged.
- *Illustrations* (`print_tree_illustrations`): each split with its cut on the predictor's own scale and the interval in which between 5% and 95% goes left, cut +- 2.94 tau, mapped back through the unit scale; leaves with
  the sum of their weights instead of a number of records.
- *No counterpart:* `extract_raw_node_data`'s records per node, `node_prediction_training_data_indices`, the partition-based `get_projection_weights`. The last has a natural one: the rows of the smoother
  matrix, w(x)' M^-1 W'.

**The other models.** A weight per record (heteroskedastic noise, causal forests) enters only W'W and W'r, so these follow at the cost of computing W'DW again in every iteration, as D changes. Probit models (classification, ordinal,
multiclass) need nothing but the latent response. Censoring, the linear part and random intercepts act on the residuals. Variance forests and the log-linear leaves are not conjugate with overlapping leaves: they stay hard. The order should be:
classification, factors and missing values, the model file, then the summaries, then the rest.

**The model file and the languages.** A new kind with a bandwidth per tree and the unit scale per predictor, and a flag in the C interface; the prediction code is small (`predict_soft`). After that each of the 13 packages needs the option and an error for
what is not supported. That is a large part of the 2-4 months.

## Recommendation: conditional

Do not start the full implementation on this evidence. It would give users of real data nothing on average, for 4 to 10 times the time and a second kind of tree in the engine, the model file and 13 languages. But the prototype costs nothing while it is off, does
what bartisan does in a third of its time, and is large in value where the function is known to be smooth (dose-response curves, physical and engineering models, simulations). So:

1. Keep the prototype on its branch, or merge it as an experimental option for regression in R only.
2. Spend one to two weeks on what the study points to: hard splits for two-valued predictors, `sample_k = TRUE` as the default of soft models, and a longer burn-in (these change the prototype by few lines).
3. Then repeat the comparison on the 48 sources of real regression data of `../stationary_prior/`, with a rule fixed in advance, for example: go if the test RMSE is at most 0.98 of today's default, with an upper limit below 1, and coverage is no worse.
   Go on with the full implementation only then.

## Files

`study.R` (the runs; its header has the usage), `collect.R` (one file from a run), `analyze.R` and `compare.R` (the tables), `exact_check.R` (the posterior), `results/` (`sim`, `real`, `real_k`, `explain`, `explain2`, `long`, `time`: one row per replicate, method and metric). The runs used
commit 92483aef of the package, whose engine is that of this branch, bartisan 0.1.0 and R 4.7.0. bartisan and its data sources must be installed.
