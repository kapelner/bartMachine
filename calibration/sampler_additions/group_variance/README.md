# Why the 95% interval of the variance between groups covers too little (sim-grouped)

`sim-grouped` in `calibration/REPORT-extended.md`: 20 groups, intercepts b_g ~ N(0, 1), noise variance 1; the interval of tau^2
covers 1 in 0.82 (n = 500) and 0.77 (n = 2,000) of 100 replicates (standard error 0.04), and the posterior mean of tau^2 is 1.59
and 1.60. Run on 2026-12-28 and 29 with commit 875387b5 (engine 2.3.1; the development line is now 2.4.0). No engine code and no default
was changed.

## Answer

**The prior of tau^2.** It is InvGamma(1, s0) with s0 = `sig_sq_est`, the residual variance of a linear regression: about 5.6 in this
study, where the variance between groups is 1. Given the intercepts, tau^2 is InvGamma(1 + G / 2, s0 + sum(b^2) / 2), so the prior adds
s0 / 10 = 0.56 to the posterior mean with 20 groups. Every miss is an interval that lies above 1. Not the mixing, not the study's
definition of the truth, and no error in the sampler. The difference between n = 500 and 2,000 was chance.

Coverage of tau^2 = 1 with 20 groups (standard error in brackets):

| analysis | n = 500 | n = 2,000 |
|---|---|---|
| bartMachine, 1,000 replicates | 0.778 (0.013) | 0.797 (0.013) |
| the same prior on the same data, **the true intercepts known, no BART** | 0.799 (0.013) | 0.801 (0.013) |
| bartMachine with InvGamma(0.5, 0.05 s0), 600 of these replicates | 0.950 (0.009) | 0.943 (0.009) |
| that less the default, on the same data | +0.180 (0.019) | +0.140 (0.017) |
| no BART, y - f known, 4,000 replicates: the package's prior | 0.803 (0.006) | 0.802 (0.006) |
| ... half-Cauchy(sqrt(s0)) on tau | 0.953 (0.003) | 0.952 (0.003) |
| ... InvGamma(0.01, 0.01) | 0.953 (0.003) | 0.953 (0.003) |

Of the missing coverage (0.172 and 0.153), 0.151 and 0.149 is there with the intercepts known, which only the prior can cause. What
BART adds is 0.021 (0.010) and 0.004 (0.007), and it is gone with the smaller prior (-0.003 (0.008) and -0.010 (0.006)): it is the
same prior acting on intercepts that are known less well.

## What was ruled out

* **Mixing.** At the study's settings the median R-hat of tau^2 is 1.007 and 1.006, the median effective sample size 664 and 852 of
  1,000 draws; R-hat is above 1.05 in 0.6% and 1.8% of the fits. Chains 20 times as long on the study's own data sets move the
  lower end of the interval, which decides the misses, by -0.3% (0.3%) and +0.6% (0.3%), and cover 0.83 against 0.82
  (n = 500, 100 data sets, paired difference 0.01 (0.01)) and 0.80 against 0.78 (n = 2,000, 60 data sets, 0.017 (0.029)).
  A few fits mix badly (smallest effective sample size 18), too few to matter for the coverage.
* **The definition of the truth.** The population variance is what tau^2 means in the model, so the study is right. The realized
  variance of the 20 intercepts is covered 0.82 and 0.88 with the package's prior, also too little, and 1.00 with the smaller one.
  An interval of tau^2 is not meant for it.
* **An error in the sampler.** (a) One tree, 6 records, 3 groups, every tree enumerated (`exact_tau.R`, `exact_tau.csv`): 32 chains of 200,000 draws put
  the exact 0.025 to 0.975 quantiles of tau^2 at the right place to within 0.0004, for two priors, among them the default's shape 1
  (largest |z| 2.3 of 14 correlated ones). A first run gave |z| up to 3.7; that was the coarse grid of the exact side, since refined.
  (b) In every fit, (rate + sum(b^2) / 2) / tau^2 of the same draw must follow Gamma(1 + G / 2, 1), which also checks the scale (the
  range of y) and the rate. A Kolmogorov-Smirnov test per fit rejects at 0.05 in 3.9% and 5.0% of the 1,000 default fits. The 1,000
  p-values at n = 2,000 were not quite uniform (p = 0.003, the smallest of 14 such tests, with too many *large* p-values); 400 new
  replicates gave p = 0.13. (c) `dbarts::rbart_vi` with the same prior, on the study's 100 data sets with n = 500: coverage 0.80
  against 0.80, posterior mean 1.583 against 1.586 (ratio 0.998, standard error 0.003).
* **Trees or the overall mean absorbing the intercepts.** The trees do not get the group. The mean of the intercepts trades off with
  the level of the trees (the error of the mean intercept has a standard deviation of 0.23, about sqrt(tau^2 / 20)), but with tau^2 = 1
  sum(b^2) is at most 6% too large with the package's prior and 0.2% with the smaller one.
* **Worse at n = 2,000?** No: 0.797 against 0.778 with 1,000 replicates each, a difference of 0.02 (0.02) the other way.

## The prior does more harm where groups differ less

tau^2 with other designs, n = 500, 200 replicates (`coverage.csv`), and the RMSE at 1,000 test rows (`predictions.csv`):

| groups, true tau^2 | coverage, package's prior | posterior mean | coverage, InvGamma(0.5, 0.05 s0) | posterior mean | RMSE of f + b, package's | change with the smaller prior |
|---|---|---|---|---|---|---|
| 20, 4 | 0.945 (0.016) | 4.84 | 0.945 (0.016) | 4.21 | 0.585 | -0.001 (0.001) |
| 20, 1 | 0.778 (0.013) | 1.62 | 0.950 (0.009) | 1.09 | 0.558 | -0.001 (0.001) |
| 100, 1 | 0.895 (0.022) | 1.16 | 0.965 (0.013) | 1.00 | 0.724 | -0.001 (0.001) |
| 20, 0.1 | **0.000** | 0.67 | 0.940 (0.017) | 0.15 | 0.543 | -0.010 (0.001), 1.9% |
| 100 (5 records each), 0.1 | **0.000** | 0.37 | 0.940 (0.017) | 0.13 | 0.607 | -0.033 (0.001), 5.5% |

So predictions are not always as they should be: with small differences between groups the package's prior shrinks the intercepts too
little. The coverage of the intervals of f + b and of the prediction intervals changes by at most 0.001 in every design. The median width of the interval of
tau^2 falls from 2.10 to 1.47 (n = 500, 20 groups, tau^2 = 1) and from 1.97 to 1.35 (n = 2,000).

## Proposal (the user's decision; nothing is changed)

Put a weak prior on the standard deviation: tau ~ half-Cauchy with scale sqrt(s0) (Gelman 2006). Without BART it covers 0.94 to 0.96 in
all ten designs of `reference.csv`, from 5 to 100 groups and tau^2 from 0.1 to 4, where the package's prior covers 0 to 0.94. It stays conjugate with
one more draw per sweep: tau^2 | a ~ InvGamma(1/2 + G / 2, 1 / a + sum(b^2) / 2), a | tau^2 ~ InvGamma(1, 1 / s0 + 1 / tau^2).
InvGamma(0.5, 0.05 s0) needs only two other numbers (`group_var_shape`, `group_var_rate`) and does nearly as well, but it still
covers only 0.91 with 5 groups and tau^2 = 0.1, and its 0.05 is arbitrary.

Either one changes the seeded results of every regression with random intercepts, so it needs a NEWS entry, new fingerprints where
they hold such a model, and the 13 languages' reference models with random intercepts.

## Doubts, and what was not run

* The half-Cauchy was not sampled inside the engine, which cannot do it today: its fits are the InvGamma(0.5, 0.05 s0) fits with
  importance weights. That is safe for tau^2 of 1 and 4 (coverage 0.935 to 0.965; effective size of the weights above 870 of 1,000).
  For tau^2 = 0.1 it fell to 2 to 7 in the worst fits, so those rows of `coverage.csv` are not evidence.
* A smaller prior lets tau^2 come close to 0, where this sampler mixes slowly: with 100 groups of 5 records and tau^2 = 0.1,
  R-hat is above 1.05 in 73% of the fits with InvGamma(0.5, 0.05 s0) (4.5% with the package's prior; median effective sample size 54 against 256). With
  1 instead of 0.1 it is 18% against 6.5%. A change of the prior should come with a look at that, such as a redundant
  parameter (Gelman 2006) or drawing tau^2 with the intercepts integrated out.
* One function f, equal noise, groups of about equal size and normal intercepts. Not run: classification and ordinal models, where the
  rate is 1 on the probit scale, which has the same defect when the groups differ little.
* The long chains at n = 2,000 cover 60 of the study's 100 data sets.

## Files

| file | what |
|---|---|
| `reference.R`, `reference.csv` | the analyses without BART |
| `fits.R` | bartMachine's fits; the prior is set through the two numbers that the engine already reads |
| `exact_tau.R`, `exact_tau.csv` | the exact posterior of tau^2 in the small problem |
| `rbart.R`, `rbart_vi.csv` | dbarts::rbart_vi with the same prior |
| `analyze.R`, `coverage.csv`, `fits.csv`, `predictions.csv` | the tables: coverage, diagnostics, paired differences of the predictions |

All of them run with `R_LIBS=<library> scripts/dev/compute_slot.sh --threads 6 Rscript ...`. The fits took about 0.75 hours on 6 cores.

Gelman, A. (2006). Prior distributions for variance parameters in hierarchical models. Bayesian Analysis 1(3), 515-534.

## Predictions, written before anything was run

What was known when they were written: the code, and the numbers above. The prior is tau^2 ~ InvGamma(1, s0), where s0 is
`sig_sq_est`, the residual variance of a linear regression (`R/src/bart_augment.cpp`, `group_rate_`), and not a variance between groups.
The study compares with the population variance, 1, which is what the parameter tau^2 of the model means.

| cause | what each step should show if it were the reason |
|---|---|
| **prior** | Given the intercepts, tau^2 is InvGamma(11, s0 + sum(b^2) / 2), with mean s0 / 10 + sum(b^2) / 20. A mean of 1.59 needs s0 = 5.9. The interval then covers 1 when Gamma(10, 1) < 18.39 - 5.9, about 0.80, **without any BART**, at both n. Misses are all on one side (interval above 1). A flat prior on the scale covers about 0.95 in the same data, and the same fits with a small rate do too |
| **mixing** | The reference without BART covers 0.95 with the package's prior; R-hat of tau^2 well above 1.01, effective sample size below 100; chains 20 times as long cover clearly more |
| **definition of the truth** | Coverage of the realized variance mean(b^2) is near 0.95 and that of 1 is not, *also with a flat prior*. (With the prior as the cause, the realized variance is covered more often than 1 too, as it varies with the data, so this comparison alone decides nothing.) |
| **error in the sampler** | rate + sum(b^2) / 2 over tau^2 of the same draw is not Gamma(shape + 10, 1); in a problem of 6 records the draws of tau^2 differ from the exact posterior; rbart_vi with the same prior gives another tau^2 |
| **trees or the mean absorb the intercepts** | sum(b^2) of the draws is off from the true one plus its posterior variance; tau^2 differs from the reference on the same data |
| **n = 2,000 against 500** | If the prior is the cause, s0 hardly depends on n, so the difference (0.05, standard error 0.06) is chance: with 1,000 replicates each the two agree within 0.03 |

My bet: the prior explains nearly all of it, and the difference between the two n is noise.

Added after a smoke run of the scripts (12 replicates) and before the full runs: s0 is about 5.3, not 5.9, so the prior should give a
coverage near 0.82 to 0.84 and a mean of 1.53. If the prior is the cause, the defect grows as the groups differ less: with tau^2 = 0.1
the interval should never cover, and the intercepts be shrunk too little, which costs accuracy where groups are small (100 groups of
5 records), but hardly any with 25 or more records per group.

---

# Part 2: the half-Cauchy prior in the engine

Built as an experimental option, off by default: `options(bartMachine.experimental_group_prior = "half-cauchy")` when the model is built
(in the engine `Augmentation::group_half_cauchy`). tau ~ half-Cauchy(0, A) by one more draw per sweep: aux | tau^2 ~ InvGamma(1, 1 / A^2 +
1 / tau^2), then tau^2 | aux, b ~ InvGamma((1 + G) / 2, 1 / aux + sum(b^2) / 2) (Wand et al. 2011). A = sqrt(s0) for a regression, the
rate of today's prior. For two classes and ordinal responses A = 1, also from today's rate: the noise of the latent variable
has the standard deviation 1 there, so A is the same thing in both, the scale of the noise.

## The rule, written before the runs

Compared on the same data: P, InvGamma(1, s0), today's; S, InvGamma(0.5, 0.05 s0); H, the half-Cauchy. H is good enough to become the
default if all of these hold:

1. **tau^2, regression:** in every design with tau^2 > 0 the coverage of the 95% interval plus 2 standard errors is at least 0.93, and no coverage is below 0.90.
2. **Predictions, simulated regression:** in no design is the RMSE more than 1% above P's (point estimate of the paired difference); the coverage of the prediction intervals is within
   0.01 of P's; the coverage of the credible intervals of f + b is at least 0.93, or not more than 0.01 below P's.
3. **Mixing:** where R-hat of tau^2 is above 1.05 in more than 10% of the fits, it must be harmless: the median over the fits of the largest R-hat among 100
   predictions is at most 0.01 above P's, and chains 20 times as long change the RMSE by less than 1% and the coverage of tau^2 by less than 0.05
   or 2 standard errors of the paired difference. A bad R-hat of tau^2 that passes this is a matter for the documentation and not for the prior.
4. **Two classes and ordinal responses:** the RMSE of the probabilities is at most 1% above P's in every design, and the coverage of tau^2 is not
   more than 0.03 below P's.
5. **Real data:** on no data set is the RMSE or the log loss worse than P's by more than 1% and by more than 2 standard errors of the paired difference.

If only 3 fails, it is an option at most. If 1 or 2 fails, neither. If S meets the rule and H does not, S is what to propose.

## Predictions, written before the runs

* Regression: H covers 0.93 to 0.96 everywhere, also with tau^2 = 0.1; P covers 0 with 0.1 and about 0.40 to 0.60 with 5 groups and tau^2 = 1; S about 0.91 with 5 groups and 0.1. RMSE of
  H as S: 5% below P's with 100 groups of 5 and tau^2 = 0.1, no difference with tau^2 of 1 and 4. With no differences at all (tau^2 = 0) H is best.
* Mixing: H is as slow as S or slower with 100 groups of 5 and tau^2 = 0.1: R-hat of tau^2 above 1.05 in 70 to 90% of the fits, ESS about 40. I expect it
  to be harmless for the predictions (their R-hat as with P), as the likelihood hardly tells such values of tau^2 apart. This is the least certain of the predictions.
* Two classes and ordinal: P has the defect too, less than in regression as its rate is 1: with 20 groups and tau^2 = 0.1 coverage of 0.3 to 0.7, with 0.5 about 0.93. H about 0.95. Accuracy the same within 2%.
* Real data: no visible difference, except perhaps in the data with few records per group (Wages, ohio), either way below 1%.

**Rule 3 amended before the main runs, after a trial of the scripts** (12 replicates of 4 designs, 6 of the long chains, one round of cross-validation; none of it enters the results). Long
chains lower the RMSE by 1.8% with *today's* prior too: that is the slow mixing of the trees after a burn-in of 250, not that of tau^2. As first written, the rule
would fail every prior. It now asks that the change of the RMSE with chains 20 times as long differs from P's change by less than 1 percentage point. The trial also
showed what to expect of H's R-hat of tau^2 with 100 groups of 5 and tau^2 = 0.1: above 1.05 in 12 of 12 fits, effective sample size about 17.
