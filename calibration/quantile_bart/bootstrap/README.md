# Bootstrap intervals for quantile BART

The 95% credible intervals of the 0.95 quantile cover 0.71 to 0.81 of the true quantiles in the simulation of [`../interval_correction/`](../interval_correction/README.md). Does the spread of refits to
resampled records give usable ones? **Better ones, but not 95% ones.** The estimate +- 1.96 standard deviations of 100 full refits covers 0.80 and 0.85 with 500 records and 0.88 and 0.92 with 2,000, at the
cost of as many fits. At the median and the 0.05 quantile, where the credible intervals were fine, it covers 0.98 to 0.99 and gains nothing. What is left at the 0.95 quantile is mostly
bias, which no resampling here removed. **Recommendation: no such option as a repair of the intervals; see the end for what it would look like if it is wanted anyway.**

## The study

The simulation, the test rows and the ordinary fit are those of the earlier study: 5 predictors, `E - 1` ("skewed") or N(0, 1) ("normal") as the noise, 50 trees, 250 burn-in iterations, 1,000 draws in 2 chains, k = 5. A refit gives its
point estimate at the 500 test rows and nothing else.

- *Default*: every refit is an ordinary fit to n records drawn with replacement, 100 refits (and 200 for the 0.95 quantile with 500 records), 40 replicates.
- *Shortcuts*: refits of one chain with 250 + 250 iterations, to n records with replacement or to n / 2 without; 100 resamples with two seeds each, 10 replicates, on the data of the first 10 replicates of the default.

The settings were chosen in a pilot with other seeds (`pilot.R`, 3 data sets). `study.R`, `analyze.R`, `copies.R` and `profile.R` have their usage in the header, and `results.csv` has every cell. The *ceiling* is the interval from the true variance of the estimate
over the replicates. Coverages are averages over the test rows; their standard errors over the replicates are 0.004 to 0.016 at the 0.95 quantile and at most 0.007 elsewhere.

## Coverage and width with full refits

| quantile, noise | n | credible | +- 1.96 SD | percentile | basic | noise taken out | ceiling | width: credible | +- 1.96 SD | ceiling |
|---|---|---|---|---|---|---|---|---|---|---|
| 0.95, skewed | 500 | 0.71 | **0.80** | 0.63 | 0.74 | 0.75 | 0.91 | 1.66 | 2.11 | 2.53 |
| 0.95, skewed | 2000 | 0.74 | **0.88** | 0.86 | 0.75 | 0.81 | 0.94 | 1.50 | 2.08 | 2.32 |
| 0.95, normal | 500 | 0.81 | **0.85** | 0.68 | 0.78 | 0.79 | 0.90 | 1.21 | 1.37 | 1.46 |
| 0.95, normal | 2000 | 0.81 | **0.92** | 0.88 | 0.78 | 0.83 | 0.93 | 0.95 | 1.23 | 1.25 |
| 0.5, skewed | 500 | 0.98 | 0.99 | 0.95 | 0.95 | 0.97 | 0.91 | 0.93 | 0.92 | 0.65 |
| 0.5, skewed | 2000 | 0.97 | 0.99 | 0.98 | 0.93 | 0.96 | 0.94 | 0.63 | 0.78 | 0.54 |
| 0.5, normal | 500 | 0.98 | 0.98 | 0.95 | 0.95 | 0.97 | 0.93 | 0.98 | 1.01 | 0.75 |
| 0.5, normal | 2000 | 0.97 | 0.99 | 0.99 | 0.96 | 0.98 | 0.95 | 0.73 | 0.92 | 0.61 |
| 0.05, skewed | 500 | 0.96 | 0.98 | 0.92 | 0.85 | 0.89 | 0.91 | 0.61 | 0.63 | 0.47 |
| 0.05, skewed | 2000 | 0.93 | 0.98 | 0.99 | 0.83 | 0.84 | 0.93 | 0.32 | 0.39 | 0.29 |

- **+- 1.96 SD is the best of the bootstrap intervals** at the 0.95 quantile, 0.04 to 0.14 above the credible ones and 0.01 to 0.11 below the ceiling. Averages hide the rows: the share of rows that are covered in fewer than 80% of the replicates falls
  from 0.71 to 0.43 (skewed, n = 500), 0.65 to 0.08 (skewed, 2,000), 0.41 to 0.20 and 0.38 to 0.01 (normal).
- **It is mostly the width.** Credible intervals stretched by one factor per cell (1.13 to 1.39 at the 0.95 quantile) to the same mean width cover the same: 0.81, 0.87, 0.86 and 0.90. The bootstrap finds that factor, which is not known without it, but tells
  little more about which rows need wider intervals. (This comparison was added after the results were seen.)
- **Percentile intervals** fail with 500 records, as the refits lie below the estimate, which is already too low (next section). **Basic** intervals and the **bias correction** (twice the estimate less the mean of the refits: 0.69 to 0.75 at
  the 0.95 quantile) are worse than the credible intervals or no better. The refits do lie below the estimate where the estimate lies below the truth, but over the rows the shift and the bias correlate by only 0.50 to 0.55, and much of
  the shift comes from the copies in the resamples (below), so subtracting it adds more error than it removes.
- **What remains is bias**: 0.07 to 0.19 of the true values lie above the interval at the 0.95 quantile and only 0.01 to 0.02 below.

## The noise of a refit

A full refit has about the Monte Carlo noise of the reported estimate, which belongs into the interval, since the estimate varies with its seed too. So a second refit per resample is not needed: the two chains of each refit already
give its noise, and the covariance of the chains' estimates over the resamples is the variance of the resampling alone. But a refit is noisier than the estimate, by a factor of 1.2 to 1.4 in the standard deviation at the 0.95 quantile and 2 at the median. With its noise replaced by
that of the estimate itself ("noise taken out") the coverage at the 0.95 quantile falls to 0.75 to 0.83. So the plain standard deviation does better partly for a wrong reason: too much noise makes up for a variance
that is too small (0.78 to 0.87 of the true standard deviation without it, 0.85 to 0.98 with it).

## What copies of a record do

`copies.R` (6 data sets, 30 resamples, skewed noise, full fits):

| quantile, n | the model's SD of the errors: data | new data | bootstrap | 0.632 n different records | leaves per tree: data | bootstrap | 0.632 n |
|---|---|---|---|---|---|---|---|
| 0.95, 500 | 2.05 | 2.03 | 1.35 | 2.05 | 2.95 | 3.30 | 2.80 |
| 0.95, 2000 | 2.35 | 2.35 | 1.87 | 2.22 | 3.49 | 4.06 | 3.31 |
| 0.5, 500 | 0.95 | 0.95 | 0.82 | 0.95 | 2.50 | 2.69 | 2.51 |
| 0.5, 2000 | 0.95 | 0.96 | 0.87 | 0.94 | 2.45 | 2.91 | 2.47 |

Copies do distort the refits. The likelihood counts a record that is there three times as three records that agree, so the trees fit such records: more leaves, a third less noise at the 0.95 quantile with 500 records, and estimates that lie lower
than the estimate from the data, by 0.43 and 0.26 (skewed) on average. Fits to as many *different* records show none of the first two with 500 records, and in the pilot a shift of at most 0.04 instead of 0.19 and 0.32, so it is the copies and not the smaller
number of different records. At the median the variance of the resampling is 1.6 to 1.8 times the true one (both without the Monte Carlo noise).

The Bayesian bootstrap (random weights) could not be run: the engine refuses weights for a quantile model, and R has no argument for them. It should not help: this likelihood is the same for w copies as for a weight of w, so bootstrap copies *are* random weights, and exponential weights have the same mean and
variance. That is an argument, not a test.

## How many refits, and the time

| refits | 25 | 50 | 100 | 200 |
|---|---|---|---|---|
| +- 1.96 SD, 0.95 skewed, n = 500 | 0.79 | 0.80 | 0.80 | 0.80 |
| +- 1.96 SD, 0.95 normal, n = 500 | 0.84 | 0.85 | 0.85 | 0.85 |
| percentile, 0.95 skewed, n = 500 | 0.57 | 0.60 | 0.63 | 0.64 |

50 refits do for the standard deviation; its random error at a row is then about 10%. Percentile intervals need 100 to 200. The time in processor time is that of as many ordinary fits: 50 times an ordinary fit. With 6 threads and one per refit, 50 refits and their predictions took about
6 s for 500 records and 15 s for 2,000 on the busy machine (0.71 and 1.79 s per refit and thread).

*What a refit could leave out* (`profile.R`):

| ms, one thread | setup (checks, model matrix, regression for the prior) | sampling | keeping the trees of the draws | prediction at 500 rows | in-sample statistics, if asked for |
|---|---|---|---|---|---|
| n = 500 | 4 | 233 | 8 | 39 | 35 |
| n = 2000 | 6 | 702 | 55 | 55 | 42 |

`run_in_sample = FALSE` already leaves out the statistics. The sampling is 82% to 86% of the rest and cannot be left out without another fit. A change of the engine could prepare the data once (about 1%) and add up the predictions during the sampling, so that no trees (1.7 to 1.9 MB
per refit) are kept, read back and evaluated afterwards: at most 14% to 18% together, as the predictions still have to be made. (Medians of 15 runs on a machine with other jobs, and differences between them: rough numbers.) So the wish for a lighter refit saves memory, but little time.

## The shortcuts

On the same 10 data sets; "SD" is +- 1.96 standard deviations. The standard errors are up to 0.03 (0.04 for the percentile intervals), and the comparison is one of several methods on few replicates.

| | time | 0.95 skewed, 500 | 0.95 skewed, 2000 | 0.95 normal, 500 | 0.95 normal, 2000 | 0.5 skewed, 500 | 0.5 skewed, 2000 |
|---|---|---|---|---|---|---|---|
| credible intervals | | 0.69 | 0.75 | 0.81 | 0.81 | 0.98 | 0.97 |
| full refits, SD | 1 | 0.79 (2.1) | 0.89 (2.1) | 0.86 (1.4) | 0.93 (1.2) | 0.98 (0.90) | 0.99 (0.77) |
| short refits, SD | 0.3 | 0.86 (2.5) | 0.94 (2.6) | 0.93 (1.6) | 0.97 (1.5) | 1.00 (1.06) | 1.00 (0.94) |
| short refits to half of the rows, SD | 0.15 to 0.2 | 0.79 (2.1) | 0.92 (2.3) | 0.84 (1.3) | 0.95 (1.3) | 0.90 (0.62) | 0.97 (0.58) |
| short refits to half of the rows, percentile | 0.15 to 0.2 | 0.86 (2.0) | 0.97 (2.2) | 0.87 (1.3) | 0.98 (1.3) | 0.89 (0.61) | 0.99 (0.57) |

(In brackets the mean width; the time per refit against a full one, both as measured in the runs.)

- **A shorter refit** (one chain, 250 + 250 iterations) saves about 70% and widens the intervals by a fifth to a quarter, from its own Monte Carlo noise. The higher coverage is that noise, not better information: at the median it covers 1.00. Below 250 burn-in iterations the
  refits estimate something else (pilot: with 50 + 50 or 100 + 100 iterations on the same data, estimates 0.18 or 0.12 away from the ordinary ones, root mean square, at the 0.95 quantile, and a smaller spread). The noise can be subtracted with a second seed, and coverage then falls to
  0.74 to 0.87.
- **Half of the rows** (without replacement; the spread needs no rescaling then, as m / (n - m) = 1) has no copies, so the refits are not shifted, and it saves another 40 to 50%. It was run only together with the short refits. Its percentile intervals had the best interval score of all
  methods at the 0.95 quantile, and coverages of 0.86 to 0.98. Against that stands 0.87 to 0.89 at the median with 500 records, where the credible intervals cover 0.98. The refits themselves are worse models, with half of the data, and are used for their spread
  only. This is the one result here that would deserve a run of its own with new data before anyone relies on it.
- **Starting from the trees of the original model** was not tested, as it needs a change of the engine: the chain would begin with the kept trees of the original fit's last draw (also its sigma^2 and latent weights), recomputed for the
  resampled rows, instead of single leaves, and could then have a short burn-in. The danger is that a chain that moves slowly stays near those trees; every refit then resembles the original and the spread, and so the interval, is too narrow. The test: refits to the same resamples from the
  original trees and from scratch, with growing burn-in; the variance over the resamples (the covariance of two seeds, without the noise) must agree, as must the means. A coverage study comes after that.

## Recommendation

**Not worth an option as a repair of the intervals of extreme quantiles.** Half of the shortfall or more remains with 500 records and 25 expected responses beyond the quantile, exactly where it is worst; elsewhere the credible intervals do as well or better for free. The gain with 2,000 records is real (0.74 to 0.88, 0.81 to 0.92) and costs 50 to 100 fits.
The caution in `?bartMachine` stays, and can add that the interval of an extreme quantile is too short and lies too low (for an upper quantile), so more responses beyond the quantile help more than any interval.

If the function is wanted anyway, a proposal (nothing of it is written):

```
calc_bootstrap_intervals(bart_machine, new_data, conf_level = 0.95, num_refits = 100, num_burn_in = NULL, num_samples = NULL, num_chains = NULL,
    prop_data = 1, start_from_model = FALSE, seed = NULL, verbose = ...)
```

- `NULL` takes the setting of the model. `num_burn_in`, `num_samples` and `num_chains` make a shorter refit. `prop_data = 1`: n rows with replacement; below 1: that share without replacement, and the spread is multiplied by sqrt(prop / (1 - prop)), which is 1 for a half. `start_from_model` only after the test above.
- It returns a matrix as `calc_credible_intervals()` does, `ci_lower` and `ci_upper`, with the estimates, the standard errors, the mean of the refits and their Monte Carlo noise as attributes. The interval is the estimate +- z standard deviations of the refits.
- Cores: no argument, as elsewhere in the package. The engine would build the refits in parallel as `k_fold_cv()` does its models, one thread per refit on the threads of `set_bart_machine_num_cores()`, each refit with a seed of its own drawn from `seed`, so the result does not depend on the number of threads. It keeps the sums of
  the predictions at `new_data` only, no trees. In R alone it would be a loop over refits with parallel chains, or forked processes, which Windows does not have.
- Kinds of models: only a point estimate at rows is needed, so also means, probabilities and other kinds could be asked for, but nothing here says that they need or would get better intervals. Not for models with random intercepts (whole groups would have to be resampled) nor for effects of treatments, without a study of their own.
- Warnings for the help page: the intervals of extreme quantiles covered 0.80 to 0.92 instead of 0.95; 0.80 to 0.85 with 25 expected responses beyond the quantile and 0.88 to 0.92 with 100; they are for the variance and not the bias; for quantiles near the middle they are wider than needed (0.98 to 0.99), and the credible
  intervals are better; the time is that of `num_refits` fits; what each shortcut does, as above.

## Literature

Looked up for this study. Of each paper the passages on the point named were read, not the whole:

- Chernozhukov, V., Fernandez-Val, I. and Kaji, T. Extremal quantile regression: an overview. arXiv:1612.06850. The ordinary bootstrap "is not consistent for extremal quantiles" (they cite Bickel and Freedman 1981); extreme-value instead of normal approximations are suggested if the expected number of responses beyond the quantile
  per coefficient is below about 15 to 20. With 500 records there are 25 in all here, and 100 with 2,000. This fits what was found but is a result about linear quantile regression.
- Athey, S., Tibshirani, J. and Wager, S. Generalized random forests. arXiv:1610.01271 (section 4.1). Half-sampling as a relative of the bootstrap, and the variance between groups less that within ("bootstrap of little bags"), as done here with two seeds.
- Wager, S., Hastie, T. and Efron, B. Confidence intervals for random forests: the jackknife and the infinitesimal jackknife. arXiv:1311.4555. Monte Carlo noise of too few replicates biases such variances upwards. Describes Sexton and Laake.
- Janitza, S., Binder, H. and Boulesteix, A.-L. Pitfalls of hypothesis tests and model selection on bootstrap samples. Technical report 163, University of Munich, 2014. Models that are tuned on bootstrap samples get too complex; subsampling without replacement as a remedy.
- He, X., Pan, X., Tan, K. M. and Zhou, W.-X. Smoothed quantile regression with large-scale inference. arXiv:2012.05187 (sections 2.3, 4 and 5.3). Bootstrap by random weights; weights of 0 and 2 are fits to about half of the records; percentile intervals did better than normal ones at the quantiles 0.05, 0.1, 0.9 and 0.95 of a linear model with 2,000 records.
- *Abstract only*: Sexton, J. and Laake, P. (2009). Standard errors for bagged and random forest estimators. *Computational Statistics & Data Analysis* 53(3), 801-811; Hall, P. and Horowitz, J. (2013). A simple bootstrap method for constructing nonparametric confidence bands for functions. *Annals of Statistics* 41(4): the
  bootstrap generally does not estimate the bias of a function estimate consistently, as seen here.
- *Not opened*: Chernozhukov and Fernandez-Val (2011) and Bickel and Freedman (1981), known here only from the overview. No study of the bootstrap for BART itself was found; arXiv:2509.24634 (read in part) puts bootstrap weights on the posterior draws of BART and does not refit it.

## Not tested

Other data, sizes, numbers of predictors, trees and values of k; levels other than 95%; a coverage of whole regions instead of single rows; half of the rows with full refits, or full rows with other lengths, for coverage; the Bayesian bootstrap; starting from the trees of the model; studentized or extreme-value versions.
