# Correcting the credible intervals of quantile BART: a negative result

The 95% credible intervals of the 0.95 quantile cover 0.73 to 0.76 of the true quantiles in the simulation of [`../README.md`](../README.md). Does the correction of the posterior
variance of Yang, Wang and He (2016) bring them near 0.95? **Not in a usable way, so bartMachine has no such option.** With the usual 1,000 draws the corrected intervals cover
nearly everything, because Monte Carlo noise makes them 4 to 13 times too wide at the 0.95 quantile. Without that noise they cover no better than the uncorrected ones; only
with 500 records and 5,000 to 20,000 draws did they cover 0.91 to 0.97.

## The method, and what of it carries over to BART

For a linear quantile model y = x'b with the asymmetric Laplace likelihood of fixed scale s and a flat prior, the posterior covariance V of b is not the sampling covariance of the
estimate. Yang, Wang and He replace it by p (1 - p) / s^2 V (sum of x_i x_i') V, which estimates that sampling covariance, and give the interval estimate +- 1.96 standard errors.

*Sources.* The full text of the paper could not be opened here, only its abstract. The formula was read in two papers that restate it and agree: Li and He, section 3 (arXiv 2111.00642, for s = 1;
He is an author of the original), and arXiv 2407.09772v3, equation 3. The second also says that s should not matter in large samples but does in small and moderate ones,
that for some s the standard errors are more than 50% too large, most of all at the quantiles 0.1 and 0.9, and that Yang, Wang and He recommend the maximum likelihood estimate of s at the median. Li and He
say that the correction is no longer valid as it stands with shrinkage priors.

*Carries over: the formula.* For the value f(x) = x'b it equals p (1 - p) / s^2 times the sum over the records i of Cov(f(x), f(x_i) | data)^2. That has no coefficients in it, so it can be
computed from the posterior draws of any f. `study.R` does so, with the posterior mean of s. This departs from the paper: bartMachine samples s for the quantile that is asked, and
cannot fix it at its value for the median, which is 3 to 5 times as large here. That variant was not tried; it needs a change of the engine.

*Does not carry over: the theory.* It needs a fixed number of coefficients, a flat (or vanishing) prior and a normal posterior. The trees of BART are neither of fixed dimension nor
normal, and their prior shrinks by design, more so with the k = 5 of quantile models. The formula describes only the variance of the estimate, not its bias, and drops what the prior contributes
to the posterior variance. Nothing here proves a coverage for BART: whether it works is an empirical question.

## The study

`study.R` (its header has the usage) and `analyze.R`: the simulation of `../study.R` with 5 predictors and the same fits (50 trees, 250 burn-in iterations, 2 chains, k = 5), with E - 1 ("skewed") and
also N(0, 1) ("normal") as the noise, at 500 fixed test rows. The coverage, averaged over the rows, of

- *posterior*: today's credible interval;
- *corrected*: the formula above, with sample covariances over all draws;
- *corrected, no noise*: the squares of estimated covariances are too large on average, by an amount that grows with the number of records and falls with the number of draws. The product of the
  estimates of two independent chains is not;
- *sampling*: the prediction +- 1.96 times its true standard deviation over the replicates, which is what a perfect correction of the variance would give.

In brackets the root mean variance divided by that true one, 1 being right. The infinitesimal jackknife (the same with the observed scores of the records, for which no scale has to be
right) and the larger of the posterior's and the corrected interval are in `results.csv`.

| n | quantile, noise | draws, replicates | posterior | corrected | corrected, no noise | sampling |
|---|---|---|---|---|---|---|
| 500 | 0.05, skewed | 1,000, 20 | 0.96 (1.3) | 1.00 (5.8) | 0.80 (1.5) | 0.91 |
| 500 | 0.25, skewed | 1,000, 20 | 0.98 (1.5) | 0.99 (2.0) | 0.89 (1.1) | 0.90 |
| 500 | 0.5, normal | 1,000, 20 | 0.98 (1.3) | 0.98 (1.4) | 0.93 (1.1) | 0.93 |
| 500 | 0.5, normal | 5,000, 10 | 0.99 (1.3) | 0.96 (1.2) | 0.95 (1.1) | 0.94 |
| 500 | 0.5, normal | 20,000, 10 | 0.99 (1.3) | 0.95 (1.1) | 0.95 (1.1) | 0.94 |
| 500 | 0.5, skewed | 1,000, 20 | 0.98 (1.5) | 0.99 (1.7) | 0.92 (1.1) | 0.91 |
| 500 | 0.5, skewed | 5,000, 10 | 0.99 (1.5) | 0.97 (1.3) | 0.95 (1.2) | 0.90 |
| 500 | 0.5, skewed | 20,000, 10 | 0.99 (1.5) | 0.97 (1.3) | 0.96 (1.3) | 0.90 |
| 500 | 0.75, normal | 1,000, 20 | 0.97 (1.2) | 0.99 (1.6) | 0.93 (1.1) | 0.93 |
| 500 | 0.75, skewed | 1,000, 20 | 0.97 (1.2) | 0.99 (1.7) | 0.93 (1.1) | 0.93 |
| 500 | 0.95, normal | 1,000, 20 | 0.77 (0.8) | 1.00 (4.3) | 0.74 (1.1) | 0.89 |
| 500 | 0.95, normal | 5,000, 10 | 0.79 (0.8) | 1.00 (2.8) | 0.92 (1.4) | 0.86 |
| 500 | 0.95, normal | 20,000, 10 | 0.81 (0.9) | 1.00 (2.2) | 0.97 (1.6) | 0.86 |
| 500 | 0.95, skewed | 1,000, 20 | 0.76 (0.7) | 1.00 (4.3) | 0.77 (1.2) | 0.93 |
| 500 | 0.95, skewed | 5,000, 10 | 0.78 (0.7) | 1.00 (3.3) | 0.91 (1.5) | 0.91 |
| 500 | 0.95, skewed | 20,000, 10 | 0.79 (0.7) | 1.00 (2.7) | 0.95 (1.7) | 0.91 |
| 2000 | 0.05, skewed | 1,000, 10 | 0.92 (1.2) | 1.00 (9.9) | 0.67 (0.9) | 0.92 |
| 2000 | 0.25, skewed | 1,000, 10 | 0.96 (1.3) | 1.00 (3.5) | 0.75 (0.9) | 0.93 |
| 2000 | 0.5, normal | 1,000, 10 | 0.98 (1.3) | 1.00 (2.5) | 0.85 (1.0) | 0.94 |
| 2000 | 0.5, normal | 20,000, 5 | 0.99 (1.4) | 0.99 (1.4) | 0.97 (1.2) | 0.93 |
| 2000 | 0.5, skewed | 1,000, 10 | 0.96 (1.2) | 1.00 (2.7) | 0.79 (0.8) | 0.95 |
| 2000 | 0.5, skewed | 20,000, 5 | 0.98 (1.2) | 0.98 (1.4) | 0.94 (1.1) | 0.94 |
| 2000 | 0.75, normal | 1,000, 10 | 0.95 (1.1) | 1.00 (3.0) | 0.82 (1.0) | 0.94 |
| 2000 | 0.75, skewed | 1,000, 10 | 0.93 (1.0) | 1.00 (3.5) | 0.76 (0.8) | 0.94 |
| 2000 | 0.95, normal | 1,000, 10 | 0.82 (0.9) | 1.00 (11.7) | 0.62 (1.0) | 0.92 |
| 2000 | 0.95, normal | 20,000, 5 | 0.87 (1.0) | 1.00 (10.9) | 0.69 (2.0) | 0.84 |
| 2000 | 0.95, skewed | 1,000, 10 | 0.73 (0.7) | 1.00 (13.3) | 0.60 (1.0) | 0.92 |
| 2000 | 0.95, skewed | 20,000, 5 | 0.75 (0.8) | 1.00 (14.7) | 0.62 (1.9) | 0.83 |

The standard error of a coverage in the table over the replicates is at most 0.027 (`results.csv` has each); with 5 or 10 replicates the true standard deviation is known only roughly, to about 35% or 25%.
The runs of 5,000 and 20,000 draws have two of the five quantiles only.

- **Extreme quantiles.** With 1,000 draws the corrected intervals cover 1.00 in every case, from noise alone: they are 4.3 to 13 times as wide as needed, and wider with more records. Without the noise the coverage
  is 0.60 to 0.77, no better than the posterior's 0.73 to 0.82. With 500 records it rises to 0.91 with 5,000 draws and 0.95 to 0.97 with 20,000. But with 2,000 records it is 0.62 to 0.69 even with 20,000 draws,
  lower than without the correction (0.75 to 0.87). The two chains still disagree about the covariances: in 28% to 33% of the rows the estimated variance is not even positive (it is then 0). The number of draws that would do is not known, and it grows with the data.
- **Where the coverage is fine already** (0.05 to 0.75, and the median of normal noise: 0.92 to 0.98 now), the correction does harm at 1,000 draws: with noise 0.98 to 1.00 with intervals up to 10 times as wide as
  needed, without noise down to 0.67. With 20,000 draws it is right at the median (0.94 to 0.99), where nothing had to be repaired.
- **The infinitesimal jackknife** looks right at n = 500 with 1,000 draws (0.94 to 0.98 everywhere), but only because its errors cancel: with 20,000 draws it covers 0.71 and 0.89 at the 0.95 quantile, and with 2,000 records and 1,000 draws 0.99 to 1.00.
- **The variance is the right thing to repair**: with the true sampling variance the intervals would cover 0.83 to 0.95, though the bias at the 0.95 quantile (root mean square 0.17 to 0.57) keeps some below 0.95. What fails is
  estimating that variance from the draws of one fit.

The bootstrap, or fits to parts of the data, would estimate it without posterior covariances, at the cost of many fits. That was not tried.

## References

- Yang, Y., Wang, H. J. and He, X. (2016). Posterior inference in Bayesian quantile regression with asymmetric Laplace likelihood. *International Statistical Review* 84(3), 327-344. doi:10.1111/insr.12114
- Li, Y. and He, X. Posterior inference for quantile regression: adaptation to sparsity. arXiv:2111.00642
- Ji, F., Lee, J. and Rabe-Hesketh, S. Valid standard errors for Bayesian quantile regression with clustered and independent data. arXiv:2407.09772v3
