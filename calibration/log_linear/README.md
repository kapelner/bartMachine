# Log-linear BART (Murray 2021): checks of the multinomial logistic, Poisson and negative binomial models

The models: `multiclass_method = "logit"` and `bart_machine_count()`; engine `bartMachine/src/bart_log_linear.{h,cpp}` on the rate leaves of
`bart_chain.{h,cpp}`. Reference: Murray, J. S. (2021), JASA 116, 756-769 (arXiv:1701.01503).

| Script | Question |
|---|---|
| `exact_check_log_linear.R LIB [RUNS] [DRAWS]` | Does the sampler draw from the exact posterior? One tree on 6 records with every tree enumerated; two trees whose product is the rate; three classes with a tree each. The exact side integrates numerically and shares no code or formula with the engine |
| `prior_shape.R` | How far is the log-gamma leaf prior from Murray's mixture? Needs no package |
| `compare_multiclass.R CSV ... [--reference=mnpi]` | Paired differences between the multiclass methods, with standard errors, from the rows of `calibration/study_multiclass.R` |
| `recovery_counts.R LIB` | Do the count models recover known rates, with calibrated intervals? |

Run them through `scripts/dev/compute_slot.sh`; results go to the git-ignored `calibration/investigate_log_linear/`.

## The leaf prior: log-gamma, not Murray's mixture

Both are conjugate and have the same mean 0 and variance `sd^2 / m` of a leaf value (proposition 4.1: `trigamma(shape) = sd^2 / m`, `rate = exp(digamma(shape))`,
solved exactly). Murray's prior, the even mixture of the gamma distribution and that of its reciprocal, is symmetric on the log scale; the gamma alone is not. But the
trees add up: the skewness of log f(x) is about -sd / m. `prior_shape.R`:

| sd of log f | trees | skewness of log f, log-gamma | total variation, log-gamma to mixture |
|---|---|---|---|
| 2.475 (the default of `"logit"`) | 1 | -1.60 | 0.18 |
| 2.475 | 5 | -0.46 | 0.057 |
| 2.475 | 10 | -0.24 | 0.030 |
| 2.475 | 50 (the default) | -0.05 | 0.006 |
| 2.475 | 200 | -0.01 | 0.002 |

At the default 50 trees the priors of f(x) are the same for practical purposes, and in the multinomial model the skewness also cancels in every log odds, a difference of two
independent forests with the same prior. The mixture would cost a Bessel function of real order per leaf and proposal and a generalized inverse Gaussian draw per leaf, both with the
same bits on every platform. With fewer than about 10 trees the asymmetry shows, as Murray says (section 4.1).

## Exact posterior checks

`exact_check_log_linear.R`, 16 runs x 200,000 draws, seeds 101-116: all 12 pass (threshold: mean z^2 below 2.5, no |z| above 6).

| Check | structures | total variation | mean z^2 | largest error of a posterior mean |
|---|---|---|---|---|
| Poisson, one tree | 441 | 0.0159 | 0.95 | 0.0025 |
| Poisson, unequal steps | 441 | 0.0140 | 0.89 | 0.0012 |
| Poisson, change any node | 441 | 0.0127 | 1.08 | 0.0012 |
| Poisson, missing data | 5409 | 0.0292 | 0.60 | 0.0012 |
| Poisson, two counts not 0 | 441 | 0.0128 | 0.98 | 0.0011 |
| negative binomial, one tree | 441 | 0.0106 | 0.77 | 0.0015 |
| negative binomial, change any node | 441 | 0.0118 | 1.00 | 0.0017 |
| Poisson, two trees | 25 | 0.0031 | 0.93 | 0.0001 |
| Poisson, two trees, change any node | 25 | 0.0028 | 0.79 | 0.0001 |
| negative binomial, two trees | 25 | 0.0024 | 1.05 | 0.0026 |
| multinomial logistic, three classes | 125 | 0.0037 | 1.08 | 0.0002 |
| multinomial logistic, change any node | 125 | 0.0038 | 0.88 | 0.0001 |

A first run with a tenth of the draws (12 x 20,000, seeds 1-12) failed two: Poisson with missing data (largest |z| 7.4) and negative binomial, change any node (6.3). With more draws the errors fall
as 1 / sqrt(draws) and stay noise (the second at 24 x 400,000: total variation 0.0067, mean z^2 1.12), as chance does and a wrong ratio does not. The check has the power to
see one: with the engine's prior sd or one exposure wrong by 10%, all 5 checks tried fail, |z| of the posterior means 19 to 254.

## Recovery of known rates

`recovery_counts.R`, 20 replicates, n = 500, 500 new rows, package defaults. RMSE of log(rate) and coverage of the 95% intervals:

| truth | overall rate | fit | RMSE (se) | RMSE, constant rate | RMSE, Poisson GLM | credible interval | prediction interval |
|---|---|---|---|---|---|---|---|
| Poisson | 0.5 | Poisson | 0.235 (0.007) | 0.450 | 0.234 | 0.985 | 0.992 |
| Poisson | 0.5 | negative binomial | 0.232 (0.007) | 0.450 | 0.234 | 0.987 | 0.994 |
| Poisson | 5 | Poisson | 0.139 (0.003) | 0.452 | 0.200 | 0.987 | 0.976 |
| Poisson | 5 | negative binomial | 0.135 (0.003) | 0.452 | 0.200 | 0.991 | 0.981 |
| negative binomial, kappa 2 | 0.5 | Poisson | 0.285 (0.008) | 0.462 | 0.260 | 0.976 | 0.973 |
| negative binomial, kappa 2 | 0.5 | negative binomial | 0.265 (0.008) | 0.462 | 0.260 | 0.987 | 0.984 |
| negative binomial, kappa 2 | 5 | Poisson | 0.430 (0.007) | 0.453 | 0.222 | 0.906 | 0.840 |
| negative binomial, kappa 2 | 5 | negative binomial | 0.231 (0.005) | 0.453 | 0.222 | 0.989 | 0.976 |

The Poisson model must not be used for overdispersed counts: it chases the noise. The interval of kappa held the true value in 35 of 40 negative binomial fits, below the
nominal 95%. The GLM has the easier task here, as the true log rate is close to linear. 0.2-0.3 s a fit (4 chains, 6 threads).

## Multiclass methods: a small first run, no verdict

`calibration/study_multiclass.R` with the harness's settings for every method (200 trees, 4 chains, 250 burn-in, 1,000 draws). `"logit"` ran at its defaults (k = 2), which were fixed before any of
these numbers. Simulations: 5 replicates (3 for sparse-26), n = 500; real data: 3 folds of at most 600 rows. Log loss, the paired difference from `"probit_independent"` (standard error):

| setting | probit_independent | logit | sequential | probit | ranger |
|---|---|---|---|---|---|
| mnl-3 (logistic truth) | 0.924 | +0.009 (0.002) | +0.002 (0.002) | +0.003 (0.003) | +0.004 (0.006) |
| mnl-rare-6 (logistic truth) | 1.573 | +0.004 (0.003) | -0.011 (0.003) | -0.014 (0.003) | -0.001 (0.003) |
| mnp-indep-3 | 0.933 | +0.009 (0.001) | -0.003 (0.002) | -0.005 (0.002) | +0.007 (0.005) |
| mnp-corr-3 | 0.763 | +0.007 (0.003) | -0.007 (0.003) | +0.002 (0.003) | +0.021 (0.004) |
| ordinal-4 | 1.183 | +0.009 (0.002) | -0.001 (0.003) | -0.006 (0.006) | +0.002 (0.005) |
| rare-6 | 1.487 | +0.008 (0.002) | +0.001 (0.002) | -0.003 (0.004) | -0.000 (0.007) |
| sparse-26 | 2.854 | +0.007 (0.005) | +0.028 (0.012) | | +0.169 (0.003) |
| iris | 0.190 | -0.019 (0.001) | -0.013 (0.010) | -0.029 (0.005) | -0.081 (0.005) |
| glass | 0.873 | -0.026 (0.012) | +0.007 (0.023) | -0.077 (0.011) | -0.156 (0.015) |
| vehicle | 0.671 | -0.033 (0.006) | -0.007 (0.003) | -0.051 (0.008) | -0.071 (0.003) |
| waveform | 0.325 | -0.005 (0.004) | +0.021 (0.001) | -0.003 (0.005) | +0.091 (0.005) |
| wine_red | 0.985 | -0.009 (0.004) | -0.008 (0.008) | -0.007 (0.005) | +0.102 (0.085) |
| digit_rec (10 classes) | 0.468 | -0.045 (0.003) | +0.034 (0.008) | | +0.077 (0.003) |

The folds of a data set share training rows, so their standard errors are too small, and 3 to 5 pairs give rough ones anyway. `"logit"` was a little worse in all 7 simulations, the two
with a logistic truth included, and better on all 6 real datasets. Coverage of the true probabilities by its 95% intervals: 0.989-0.995, but 0.949 in mnp-corr-3 and 0.899 in sparse-26 (`"probit_independent"`:
0.970 and 0.985). Seconds a fit: about those of `"probit_independent"` (3 classes 2.7-3.1 against 2.4-2.9; 26 classes 40 against 40).
BART::mbart took 28-370 s and BART::mbart2 1,012 s for one fit of mnl-3 (log loss 0.945 against 0.889 for `"probit_independent"` on that replicate).
